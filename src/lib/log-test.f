\ log-test.f - LOG's lines as fd 2 receives them. A case writes under
\ STDERR:CAPTURE into a file in a private temp directory and reads it back, or
\ points fd 2 at a pipe a reader task drains. A threshold case, read once per
\ process, runs a child engine with HABU_LOG_LEVEL set or unset and reads its
\ fd 2.
\ Run: bin/hb --load src/lib/log-test.f

require src/lib/error.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/date.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/test/wait.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/adt/option.f
require src/lib/adt/result.f
require src/lib/reason.f
require src/lib/log.f
require src/lib/test/stderr.f
require src/lib/codegen.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/num-types.f
require src/lib/time.f

\ LOG's line buffer, made if it is not, and whether it is made, read to show a
\ task's release disposed it.
package LOG
: LOG-TEST:BUF ( -- ^VEC:vector<u8> ) BUF-VEC ;
: LOG-TEST:BUF? ( -- bool )
   BUF @ MATCH nullable none OF false ENDOF some OF drop true ENDOF ;MATCH ;
;package

package LOG-TEST

private
CAST: N>PTR ( n -- ^u8 )
public

-9672 s" the log test's code" ERROR:CODE E-LOG-CODE
-9678 constant UNDECLARED
$A constant LF
$100000 constant BIG-U              \ 1 MiB of text in one line
$10000 constant PAD-U               \ a pipe line's padding, far past PIPE_BUF
$10000 constant CHUNK-U
64 constant TASK-LINES
86400 constant DAY-SECONDS
$4000000000000 constant HUGE-U      \ 2^50: a vector admits it, a 47- or 48-bit address space cannot map it
$800000000000 constant SPACE-U      \ 2^47, the first span FILL tries
$1000 constant PAGE-MIN             \ the smallest page any target maps
$400 constant BLOCK-MIN             \ the smallest heap block FILL takes
256 constant HOLDS-CAP
$1000 constant CHILD-CAP

create PATH-BUF PATH-CAP allot      \ the capture file's path
variable PATH-U
TYPED-VARIABLE FILE-B ^VEC:vector<u8>  \ the capture file's bytes, read back
TYPED-VARIABLE BIG-B ^VEC:vector<u8>
TYPED-VARIABLE PIPE-B ^VEC:vector<u8>  \ what the reader drained from the pipe
create CHUNK CHUNK-U allot
variable PIPE-R
variable PIPE-W
variable SAVED-ERR
variable BUF-LIVE                   \ whether a task's buffer was made at its end
variable T0                         \ epoch seconds before a case's first line
variable T1                         \ and after its last
variable CODE-A
variable CODE-B
variable START
variable LINES
variable BAD
2 TYPED-BUFFER NEXTS n               \ each writer's next line number, a then b
variable READY
HOLDS-CAP TYPED-BUFFER HOLD-ATS n    \ each reserved span's address
HOLDS-CAP TYPED-BUFFER HOLD-US n     \ and its bytes
variable HOLDS
HOLDS-CAP TYPED-BUFFER BLOCKS ^u8    \ each heap block FILL took
variable BLOCKS-N
CODEGEN:BUFFER CHILD                \ the threshold cases' child program
create CHILD-OUT CHILD-CAP allot
create CHILD-ERR CHILD-CAP allot

TASK:MIN-STACK TASK:TASK WRITER-A
TASK:MIN-STACK TASK:TASK WRITER-B
TASK:MIN-STACK TASK:TASK READER
\ RELEASE-CASE's own task: LOG's release must register after BUF-PROBE, and a
\ registration serves later activations.
TASK:MIN-STACK TASK:TASK RELEASER

: NEW-BYTES ( -- ^VEC:vector<u8> )  HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: PATH$ ( -- str )  PATH-BUF PATH-U @ >str ;


: PATH-MAKE ( -- )
   s" log-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" log.txt" PATH-BUF FS:JOIN-PATH PATH-U ! ;


\ The whole file, valid until the next read.
: FILE$ ( -- str )
   PATH$ FS:FILE-SIZE {: size:n :}
   FILE-B @ size VEC:RESIZE-N
   FILE-B @ VEC:BYTES {: buf:str :}
   PATH$ buf STR:DATA buf STR:LEN FS:READ-ALL size T=
   buf ;


: CAPTURED ( [ -- ] -- )
   epoch-seconds T0 !
   PATH$ STDERR:CAPTURE
   [: STDERR:;CAPTURE ;] finally
   epoch-seconds T1 ! ;


\ '0' in the shape stands for any digit.
: SHAPE-AT? ( ^u8 n -- bool )
   {: at:^ i:n :}
   s" 0000-00-00T00:00:00Z" STR:DATA i + c@ {: want:n :}
   at i + c@ {: got:n :}
   want STR:ZERO <> if got want = exit then
   got STR:ZERO >= got STR:ZERO 9 + <= and ;


: SHAPE? ( ^u8 -- bool )
   {: at:^ :}
   true DATE:TIME-LEN 0 ?do at i SHAPE-AT? and loop ;


: DIGITS ( str -- n )
   {: at:str :}
   0 at STR:LEN 0 ?do 10 * at STR:DATA i + c@ STR:ZERO - + loop ;


\ The stamp's epoch seconds, -1 for a date PARSE-YMD rejects.
: STAMP-SECONDS ( ^u8 -- n )
   {: at:^ :}
   at DATE:LEN >str DATE:PARSE-YMD MATCH option
      none OF -1 exit ENDOF
      some OF DAY-SECONDS * ENDOF
   ;MATCH
   at 11 + 2 >str DIGITS 3600 * +
   at 14 + 2 >str DIGITS 60 * +
   at 17 + 2 >str DIGITS + ;


: STAMP-OK ( ^u8 -- )
   {: at:^ :}
   at SHAPE? TTRUE
   at STAMP-SECONDS {: s:n :}
   s T0 @ >= s T1 @ <= and TTRUE ;


\ The file holds exactly a stamp followed by the rest, for each rest in turn.
: LINE-OK ( str str -- str )
   {: at:str rest:str :}
   at STR:DATA STAMP-OK
   at STR:DATA DATE:TIME-LEN + rest STR:LEN >str rest T$=
   DATE:TIME-LEN rest STR:LEN + {: used:n :}
   at STR:DATA used + at STR:LEN used - >str ;


: LEVEL-LINES ( -- )
   LOG:ERROR s" model" LOG:LINE s" rejected " LOG:TEXT+ -42 LOG:INT+ LOG:;LINE
   LOG:WARN s" crew" LOG:LINE s" min " LOG:TEXT+ STR:MIN-I64 LOG:INT+ LOG:;LINE
   LOG:INFO s" mcp" LOG:LINE s" ping" LOG:TEXT+ LOG:;LINE ;


: MODEL-REST$ ( -- str )  S\"  error model: rejected -42\n" ;
: MIN-REST$ ( -- str )  S\"  warn crew: min -9223372036854775808\n" ;
: PING-REST$ ( -- str )  S\"  info mcp: ping\n" ;


: LEVELS-CASE ( -- )
   s" error, warn and info lines, text and numbers" T-LABEL
   [: LEVEL-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 3 * MODEL-REST$ STR:LEN +
   MIN-REST$ STR:LEN + PING-REST$ STR:LEN + T=
   at MODEL-REST$ LINE-OK
   MIN-REST$ LINE-OK PING-REST$ LINE-OK STR:LEN 0 T= ;


: BIG-MAKE ( -- )
   HEAP:ALLOCATOR BIG-U [type] u8 VEC:NEW BIG-B !
   BIG-B @ VEC:BYTES {: at:str :}
   at STR:LEN 0 ?do i 26 mod [char] a + >U8 at STR:DATA i + c! loop ;


: BIG$ ( -- str )  BIG-B @ VEC:BYTES ;
: BIG-HEAD$ ( -- str )  s"  error big: " ;


: BIG-LINE ( -- )
   LOG:ERROR s" big" LOG:LINE BIG$ LOG:TEXT+ LOG:;LINE ;


: BIG-OK ( str -- )
   {: at:str :}
   at STR:LEN DATE:TIME-LEN BIG-HEAD$ STR:LEN + BIG-U + 1 + T=
   at STR:DATA STAMP-OK
   at STR:DATA DATE:TIME-LEN + {: tail:^ :}
   tail BIG-HEAD$ STR:LEN >str BIG-HEAD$ T$=
   tail BIG-HEAD$ STR:LEN + BIG-U >str BIG$ T$=
   at STR:DATA at STR:LEN + 1- c@ LF T= ;


: BIG-CASE ( -- )
   s" a 1 MiB text arrives whole in one line" T-LABEL
   [: BIG-LINE ;] CAPTURED
   FILE$ BIG-OK ;


: SHED-CASE ( -- )
   s" a line past START-CAP leaves its buffer released" T-LABEL
   [: BIG-LINE ;] CAPTURED
   LOG-TEST:BUF? TFALSE ;


\ The stray words find no line open: the big line's ;LINE closed it.
: STRAY-LINES ( -- )
   BIG-LINE
   [: s" stray" LOG:TEXT+ ;] catch CODE-A !
   [: 7 LOG:INT+ ;] catch CODE-B ! ;


: STRAY-CASE ( -- )
   s" a stray TEXT+ or INT+ after a 1 MiB line neither writes nor throws" T-LABEL
   [: STRAY-LINES ;] CAPTURED
   FILE$ BIG-OK
   CODE-A @ 0 T=
   CODE-B @ 0 T= ;


: ABANDON ( -- )
   LOG:ERROR s" t" LOG:LINE s" lost" LOG:TEXT+ E-FS-IO throw ;


: KEPT-LINE ( -- )
   LOG:WARN s" t" LOG:LINE s" kept" LOG:TEXT+ LOG:;LINE ;


: ABANDON-THEN-LINE ( -- )
   [: ABANDON ;] catch CODE-A !
   [: KEPT-LINE ;] catch CODE-B ! ;


: KEPT-REST$ ( -- str )  S\"  warn t: kept\n" ;


: ABANDON-CASE ( -- )
   s" a line a throw abandoned is never written" T-LABEL
   [: ABANDON-THEN-LINE ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN KEPT-REST$ STR:LEN + T=
   at KEPT-REST$ LINE-OK STR:LEN 0 T=
   CODE-A @ E-FS-IO T=
   CODE-B @ 0 T= ;


: UNPAIRED-LINES ( -- )  KEPT-LINE LOG:;LINE ;


: UNPAIRED-CASE ( -- )
   s" a ;LINE with no line open writes nothing" T-LABEL
   [: UNPAIRED-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN KEPT-REST$ STR:LEN + T=
   at KEPT-REST$ LINE-OK STR:LEN 0 T= ;


\ The callee's line opens while this one is open, so this one is abandoned and
\ the words after the call find no line open.
: OUTER-LINE ( [ -- ] -- )
   LOG:ERROR s" outer" LOG:LINE s" head" LOG:TEXT+
   execute
   s" tail" LOG:TEXT+ 7 LOG:INT+ E-LOG-CODE LOG:CODE+ LOG:;LINE ;


: SHORT-IN-LINE ( -- )  [: [: KEPT-LINE ;] OUTER-LINE ;] catch CODE-A ! ;
: BIG-IN-LINE ( -- )  [: [: BIG-LINE ;] OUTER-LINE ;] catch CODE-A ! ;


: LINE-IN-LINE-CASE ( -- )
   s" a line inside an open line is written once, the open one never" T-LABEL
   [: SHORT-IN-LINE ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN KEPT-REST$ STR:LEN + T=
   at KEPT-REST$ LINE-OK STR:LEN 0 T=
   CODE-A @ 0 T=
   [: BIG-IN-LINE ;] CAPTURED
   FILE$ BIG-OK
   CODE-A @ 0 T= ;


: CONTROL-LINE ( -- )
   LOG:ERROR s" t" LOG:LINE S\" a\nb\x1b\x7f\\x0a" LOG:TEXT+ LOG:;LINE ;


: CONTROL-REST$ ( -- str )  S\"  error t: a\\x0ab\\x1b\\x7f\\x5cx0a\n" ;


: CONTROL-CASE ( -- )
   s" control bytes and a backslash in a text are escaped" T-LABEL
   [: CONTROL-LINE ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN CONTROL-REST$ STR:LEN + T=
   at CONTROL-REST$ LINE-OK STR:LEN 0 T= ;


\ A JSON text with each of its escapes, a raw $7F and $01 inside a string, and
\ a LF and a TAB between tokens.
: JSON$ ( -- str )  S\" {\"a\":\"b\\\"c\\\\d\\u0001\x7f\x01\",\n\"e\":\t1}" ;


: JSON-LINES ( -- )
   LOG:ERROR s" t" LOG:LINE JSON$ LOG:JSON+ LOG:;LINE
   LOG:ERROR s" t" LOG:LINE JSON$ LOG:TEXT+ LOG:;LINE ;


: JSON-REST$ ( -- str )
   S\"  error t: {\"a\":\"b\\\"c\\\\d\\u0001\\u007f\\u0001\", \"e\": 1}\n" ;
: JSON-TEXT-REST$ ( -- str )
   S\"  error t: {\"a\":\"b\\x5c\"c\\x5c\\x5cd\\x5cu0001\\x7f\\x01\",\\x0a\"e\":\\x091}\n" ;


: JSON-CASE ( -- )
   s" JSON+ writes a JSON text as the same JSON in printable bytes" T-LABEL
   [: JSON-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * JSON-REST$ STR:LEN + JSON-TEXT-REST$ STR:LEN + T=
   at JSON-REST$ LINE-OK JSON-TEXT-REST$ LINE-OK STR:LEN 0 T= ;


\ The text's span is HUGE-U bytes from a one-byte string, so this case relies on
\ TEXT+ growing the buffer before it reads a byte of the text.
: LOST-LINES ( -- )
   [: LOG:ERROR s" t" LOG:LINE s" x" STR:DATA HUGE-U >str LOG:TEXT+
      LOG:;LINE ;] catch CODE-A !
   [: KEPT-LINE ;] catch CODE-B ! ;


: NOTICE-REST$ ( -- str )  S\"  error log: out of memory, a line was lost\n" ;


: NOTICE-THEN-KEPT ( -- )
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * NOTICE-REST$ STR:LEN +
   KEPT-REST$ STR:LEN + T=
   at NOTICE-REST$ LINE-OK
   KEPT-REST$ LINE-OK STR:LEN 0 T= ;


: LOST-CASE ( -- )
   s" a line no mapping can hold is written as the notice" T-LABEL
   [: LOST-LINES ;] CAPTURED
   NOTICE-THEN-KEPT
   CODE-A @ 0 T=
   CODE-B @ 0 T= ;


: JOIN-CODE ( result<n,n> -- n )
   MATCH result ok OF drop 0 ENDOF err OF ENDOF ;MATCH ;


\ Runs after LOG's release, which the task registers later: the exit chain runs
\ newest first. The released buffer's cell is none, and the rest of the line the
\ release closed writes nothing.
: BUF-PROBE ( -- )
   LOG-TEST:BUF? bool>n BUF-LIVE !
   [: s" late" LOG:TEXT+ LOG:;LINE ;] catch CODE-A ! ;


: ABANDON-TASK ( -- )
   [: BUF-PROBE ;] TASK:SELF TASK:AT-EXIT
   ABANDON ;


: RELEASE-TASK ( -- )
   [: ABANDON-TASK ;] RELEASER TASK:ACTIVATE
   RELEASER TASK:JOIN JOIN-CODE E-FS-IO T= ;


: RELEASE-CASE ( -- )
   s" a task that abandons a line releases its buffer and closes the line" T-LABEL
   1 BUF-LIVE !  -1 CODE-A !
   [: RELEASE-TASK ;] CAPTURED
   BUF-LIVE @ 0 T=
   CODE-A @ 0 T=
   PATH$ FS:FILE-SIZE 0 T= ;


\ Windows has no word that reserves address space without committing it.
HB-TARGET-WINDOWS? 0= [if]
\ Reserves an inaccessible span of n bytes for EMPTY; false when none is left.
: HOLD ( n -- bool )
   {: u:n :}
   MEM-ADDR-ANY u MEM-PROT-NONE MEM-MAP-PRIVATE-ANON MEM-ANON-FD MEM-OFF-ZERO mmap
   {: at:n :}
   at 0 < if false exit then
   at HOLDS @ HOLD-ATS !
   u HOLDS @ HOLD-US !
   1 HOLDS +!
   true ;


\ Takes a heap block of n bytes for EMPTY; false when the heap rejects it.
: TAKE-BLOCK ( n -- bool )
   {: u:n :}
   [: HEAP:ALLOCATOR u ALLOC:BYTES drop BLOCKS-N @ BLOCKS ! ;] catch {: code:n :}
   code 0= if 1 BLOCKS-N +! true exit then
   code E-MEM-MAP <> if code throw then
   false ;


\ Reserves spans, largest first, until the kernel has no page left, so every
\ mapping the process asks for is rejected until EMPTY; then takes the heap's
\ free blocks the same way, so a heap request of BLOCK-MIN or more is rejected.
: FILL ( -- )
   0 HOLDS !
   SPACE-U
   begin dup PAGE-MIN >= HOLDS @ HOLDS-CAP < and while
      dup HOLD 0= if 2 / then
   repeat drop
   HOLDS @ HOLDS-CAP < TTRUE
   0 BLOCKS-N !
   SPACE-U
   begin dup BLOCK-MIN >= BLOCKS-N @ HOLDS-CAP < and while
      dup TAKE-BLOCK 0= if 2 / then
   repeat drop
   BLOCKS-N @ HOLDS-CAP < TTRUE ;


: EMPTY ( -- )
   BLOCKS-N @ 0 ?do HEAP:ALLOCATOR i BLOCKS @ ALLOC:FREE loop
   0 BLOCKS-N !
   HOLDS @ 0 ?do
      i HOLD-ATS @ N>PTR i HOLD-US @ munmap 0 T=
   loop
   0 HOLDS ! ;


: FULL ( [ -- ] -- )
   FILL
   [: EMPTY ;] finally ;


\ Appends n bytes of BIG$; more than BIG-U fails here.
: BIG-TEXT+ ( n -- ) {: u:n :}
   u BIG-U <= TTRUE
   BIG$ STR:DATA u BIG-U min >str LOG:TEXT+ ;


: BUF-LEN ( -- n )  LOG-TEST:BUF VEC:COUNT ;


\ The buffer fills its block, so the LF ;LINE appends asks the heap for twice
\ the block, more than the buffer and any free block below BLOCK-MIN next to it
\ hold.
: BUF-FILL ( -- )
   LOG-TEST:BUF VEC:CAP BUF-LEN - BIG-TEXT+ ;


: FINISH-LOST ( -- )
   LOG:ERROR s" t" LOG:LINE BUF-FILL
   [: LOG:;LINE ;] FULL ;


: FINISH-LINES ( -- )
   [: FINISH-LOST ;] catch CODE-A !
   [: KEPT-LINE ;] catch CODE-B ! ;


: FINISH-CASE ( -- )
   s" a line whose LF ;LINE cannot map is written as the notice" T-LABEL
   [: FINISH-LINES ;] CAPTURED
   NOTICE-THEN-KEPT
   CODE-A @ 0 T=
   CODE-B @ 0 T= ;
[then]
HB-TARGET-WINDOWS? [if]
: FINISH-CASE ( -- ) ;
[then]


: NEXT ( n -- ^n )  [char] a - NEXTS ;


: PAD$ ( -- str )  BIG$ STR:DATA PAD-U >str ;


\ Each writer's lines arrive whole and in its own order: `<stamp> warn a: line
\ <k> <pad>` with k counting from 0.
: TASK-LINE-OK ( str -- )
   {: at:str :}
   1 LINES +!
   at STR:LEN DATE:TIME-LEN 8 + < if 1 BAD +! exit then
   at STR:DATA SHAPE? 0= if 1 BAD +! exit then
   at STR:DATA DATE:TIME-LEN + 6 + c@ {: tag:n :}
   tag [char] a <> tag [char] b <> and if 1 BAD +! exit then
   SB-RESET s"  warn " SB-APPEND tag SB-APPEND-C s" : line " SB-APPEND
   tag NEXT @ FMT:SB-INT s"  " SB-APPEND
   SB$ {: head:str :}  head STR:LEN {: hu:n :}
   at STR:DATA DATE:TIME-LEN + {: rest:^ :}
   at STR:LEN DATE:TIME-LEN - hu PAD-U + <> if 1 BAD +! exit then
   rest hu >str head STR:= 0= if 1 BAD +! exit then
   rest hu + PAD-U >str PAD$ STR:= 0= if 1 BAD +! exit then
   1 tag NEXT +! ;


: TASK-LINES-OK ( str -- )
   {: at:str :}
   0 START !  0 LINES !  0 BAD !  0 0 NEXTS !  0 1 NEXTS !
   at STR:LEN 0 ?do
      at STR:DATA i + c@ LF = if
         at STR:DATA START @ + i START @ - >str TASK-LINE-OK
         i 1+ START !
      then
   loop
   START @ at STR:LEN <> if 1 BAD +! then ;


: WRITE-LINES ( str -- )
   {: tag:str :}
   1 READY atomic-add drop
   [: READY atomic@ 1 > ;] TEST-WAIT:POLL
   TASK-LINES 0 ?do
      LOG:WARN tag LOG:LINE s" line " LOG:TEXT+ i LOG:INT+
      s"  " LOG:TEXT+ PAD$ LOG:TEXT+ LOG:;LINE
   loop
   0 TASK:RETURN ;


: TWO-WRITERS ( -- )
   0 READY !
   [: s" a" WRITE-LINES ;] WRITER-A TASK:ACTIVATE
   [: s" b" WRITE-LINES ;] WRITER-B TASK:ACTIVATE
   WRITER-A TASK:JOIN JOIN-CODE CODE-A !
   WRITER-B TASK:JOIN JOIN-CODE CODE-B ! ;


\ fd 2 becomes the descriptor; the process's own stderr waits in SAVED-ERR.
: ERR-TO ( n -- )
   {: f:n :}
   FD:STDERR FD:DUPLICATE FD>N SAVED-ERR !
   f >FD FD:STDERR! ;


: ERR-BACK ( -- )
   SAVED-ERR @ >FD FD:STDERR!
   SAVED-ERR @ OS-FILE:CLOSE ;


: PIPE-OPEN ( -- )
   OS-FILE:PIPE {: r:n w:n rc:n :}
   rc 0 T=
   r PIPE-R !
   w PIPE-W !
   w ERR-TO ;


\ With fd 2 and the write end closed, the reader meets the end of the pipe.
: PIPE-BACK ( -- )
   ERR-BACK
   PIPE-W @ OS-FILE:CLOSE ;


: DRAIN-ONE ( -- bool )
   PIPE-R @ CHUNK CHUNK-U SPAN:MAKE OS-FILE:READ {: got:n :}
   got 0 < if E-FS-IO throw then
   CHUNK got >str PIPE-B @ VEC:APPEND
   got 0 > ;


: DRAIN ( -- )
   begin DRAIN-ONE 0= until
   0 TASK:RETURN ;


\ A line past PIPE_BUF can reach the pipe in pieces, so only LOG's lock keeps
\ the two writers' lines whole.
: PIPE-CASE ( -- )
   s" two tasks' 64 KiB lines stay whole on a pipe" T-LABEL
   NEW-BYTES PIPE-B !
   PIPE-OPEN
   [: DRAIN ;] READER TASK:ACTIVATE
   TWO-WRITERS
   PIPE-BACK
   READER TASK:JOIN JOIN-CODE {: drained:n :}
   PIPE-R @ OS-FILE:CLOSE
   PIPE-B @ VEC:BYTES TASK-LINES-OK
   LINES @ TASK-LINES 2 * T=
   BAD @ 0 T=
   0 NEXTS @ TASK-LINES T=
   1 NEXTS @ TASK-LINES T=
   drained 0 T=
   CODE-A @ 0 T=
   CODE-B @ 0 T=
   PIPE-B @ VEC:DELETE ;


\ A pipe's read end rejects writes. A rejected line leaves fd 2's last line
\ whole, so no mending LF comes before the next one.
: REJECTED-CASE ( -- )
   s" a line fd 2 rejects is lost without a throw" T-LABEL
   OS-FILE:PIPE {: r:n w:n rc:n :}
   rc 0 T=
   r ERR-TO
   [: KEPT-LINE ;] catch CODE-A !
   ERR-BACK
   [: KEPT-LINE ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN KEPT-REST$ STR:LEN + T=
   at KEPT-REST$ LINE-OK STR:LEN 0 T=
   r OS-FILE:CLOSE
   w OS-FILE:CLOSE
   CODE-A @ 0 T= ;


\ A write to a pipe whose reader has gone raises SIGPIPE, which ends the process
\ with status 141 unless LOG holds it off.
: BROKEN-CASE ( -- )
   s" a line to a pipe with no reader is lost without a throw" T-LABEL
   OS-FILE:PIPE {: r:n w:n rc:n :}
   rc 0 T=
   r OS-FILE:CLOSE
   w ERR-TO
   [: KEPT-LINE ;] catch CODE-A !
   ERR-BACK
   w OS-FILE:CLOSE
   CODE-A @ 0 T= ;


: TAKE-ONE ( -- bool )
   PIPE-R @ CHUNK CHUNK-U SPAN:MAKE OS-FILE:READ {: got:n :}
   got 0 > if CHUNK got >str PIPE-B @ VEC:APPEND then
   got 0 > ;


\ Reads what the non-blocking pipe holds into PIPE-B, until a read finds none.
: TAKE ( -- )
   PIPE-B @ 0 VEC:RESIZE
   begin TAKE-ONE 0= until ;


: CUT-LINES ( -- )
   [: BIG-LINE ;] catch CODE-A !
   TAKE
   [: KEPT-LINE ;] catch CODE-B ! ;


\ A non-blocking pipe nobody drains takes part of a line longer than it holds,
\ then rejects the rest and the LF that ends the cut line at once.
: CUT-CASE ( -- )
   s" a line fd 2 takes in part is ended before the next line" T-LABEL
   NEW-BYTES PIPE-B !
   PIPE-OPEN
   PIPE-R @ >FD FD:NONBLOCK!
   PIPE-W @ >FD FD:NONBLOCK!
   epoch-seconds T0 !
   CUT-LINES
   TAKE
   epoch-seconds T1 !
   PIPE-BACK
   PIPE-R @ OS-FILE:CLOSE
   PIPE-B @ VEC:BYTES {: at:str :}
   at STR:LEN 1 DATE:TIME-LEN + KEPT-REST$ STR:LEN + T=
   at STR:DATA c@ LF T=
   at STR:DATA 1+ at STR:LEN 1- >str KEPT-REST$ LINE-OK STR:LEN 0 T=
   CODE-A @ 0 T=
   CODE-B @ 0 T=
   PIPE-B @ VEC:DELETE ;


: CODE-LINES ( -- )
   LOG:ERROR s" t" LOG:LINE E-LOG-CODE LOG:CODE+ LOG:;LINE
   LOG:ERROR s" t" LOG:LINE UNDECLARED LOG:CODE+ LOG:;LINE ;


: CODE-REST$ ( -- str )  S\"  error t: -9672 LOG-TEST:E-LOG-CODE: the log test's code\n" ;
: BARE-REST$ ( -- str )  S\"  error t: -9678\n" ;


: CODE-CASE ( -- )
   s" a declared code is written with its name and text, another alone" T-LABEL
   [: CODE-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * CODE-REST$ STR:LEN +
   BARE-REST$ STR:LEN + T=
   at CODE-REST$ LINE-OK
   BARE-REST$ LINE-OK STR:LEN 0 T= ;


\ The stated throw is the task's newest when its line is logged; the plain
\ throw after it states no text.
: STATED-LINES ( -- )
   [: s" at byte 7" E-LOG-CODE REASON:THROW ;] catch {: stated:n :}
   LOG:ERROR s" t" LOG:LINE stated LOG:CODE+ LOG:;LINE
   [: E-LOG-CODE throw ;] catch {: plain:n :}
   LOG:ERROR s" t" LOG:LINE plain LOG:CODE+ LOG:;LINE ;


: STATED-REST$ ( -- str )  S\"  error t: -9672 LOG-TEST:E-LOG-CODE: at byte 7\n" ;


: STATED-CASE ( -- )
   s" a caught code is written with the text its throw stated, else the declared one" T-LABEL
   [: STATED-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * STATED-REST$ STR:LEN +
   CODE-REST$ STR:LEN + T=
   at STATED-REST$ LINE-OK
   CODE-REST$ LINE-OK STR:LEN 0 T= ;


\ A later stated throw replaces the caught text; each line gives its own.
: KEPT-LINES ( -- )
   [: s" at byte 9" E-LOG-CODE REASON:THROW ;] catch {: code:n :}
   LOG:ERROR s" t" LOG:LINE code s" at byte 7" LOG:CODE-TEXT+ LOG:;LINE
   LOG:ERROR s" t" LOG:LINE code s" " LOG:CODE-TEXT+ LOG:;LINE ;


: KEPT-CASE ( -- )
   s" a code is written with the text given, else the declared one" T-LABEL
   [: KEPT-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * STATED-REST$ STR:LEN +
   CODE-REST$ STR:LEN + T=
   at STATED-REST$ LINE-OK
   CODE-REST$ LINE-OK STR:LEN 0 T= ;


: SECRET$ ( -- str )  s" secret" ;


\ Appends the text with each `secret` written as `{s}`.
: SECRET-MASK ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s STR:LEN 0= if exit then
   SECRET$ STR:LEN {: k:n :}
   s SECRET$ STR:STARTS-WITH? if
      s" {s}" v VEC:APPEND
      s STR:DATA k + s STR:LEN k - >str v RECURSE exit
   then
   s STR:DATA 1 >str v VEC:APPEND
   s STR:DATA 1+ s STR:LEN 1- >str v RECURSE ;


: THROWING-MASK ( str ^VEC:vector<u8> -- )  drop drop E-LOG-CODE throw ;


: MASK-LINES ( -- )
   [: SECRET-MASK ;] OPTION:SOME LOG:MASK!
   s" k=secret"
   [: LOG:ERROR s" t" LOG:LINE s" a secret b" LOG:TEXT+ LOG:;LINE ;] LOG:WITH
   LOG:ERROR s" t" LOG:LINE S\" {\"k\":\"secret\"}" LOG:JSON+ LOG:;LINE
   OPTION:NONE LOG:MASK!
   LOG:ERROR s" t" LOG:LINE s" a secret b" LOG:TEXT+ LOG:;LINE ;


: MASKED-REST$ ( -- str )  S\"  error t: a {s} b k={s}\n" ;
: MASKED-JSON-REST$ ( -- str )  S\"  error t: {\"k\":\"{s}\"}\n" ;
: UNMASKED-REST$ ( -- str )  S\"  error t: a secret b\n" ;


: MASK-CASE ( -- )
   s" a task's mask replaces its secrets in TEXT+, JSON+ and contexts until cleared" T-LABEL
   [: MASK-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 3 * MASKED-REST$ STR:LEN +
   MASKED-JSON-REST$ STR:LEN + UNMASKED-REST$ STR:LEN + T=
   at MASKED-REST$ LINE-OK MASKED-JSON-REST$ LINE-OK
   UNMASKED-REST$ LINE-OK STR:LEN 0 T= ;


: THROWN-LINE ( -- )
   [: THROWING-MASK ;] OPTION:SOME LOG:MASK!
   [: LOG:ERROR s" t" LOG:LINE s" a secret b" LOG:TEXT+ LOG:;LINE ;]
   [: OPTION:NONE LOG:MASK! ;] finally ;


: THROWN-LINES ( -- )
   [: THROWN-LINE ;] catch CODE-A !
   [: KEPT-LINE ;] catch CODE-B ! ;


: MASK-THROW-CASE ( -- )
   s" a mask's throw loses the line, written as the notice" T-LABEL
   [: THROWN-LINES ;] CAPTURED
   NOTICE-THEN-KEPT
   CODE-A @ 0 T=
   CODE-B @ 0 T= ;


: C+ ( str -- )
   CHILD CODEGEN:APPEND-STRING
   LF CHILD CODEGEN:APPEND-BYTE ;


\ The child's lines have tag t and the level's rank as text: debug first, so
\ the process's first LINE may be above the threshold, then one at each level,
\ then an info line left open, which the last debug LINE abandons.
: CHILD-MAKE ( -- )
   CHILD CODEGEN:RESET
   s" require src/lib/log.f" C+
   s" : GO ( -- )" C+
   S\"    LOG:DEBUG s\" t\" LOG:LINE s\" 4\" LOG:TEXT+ LOG:;LINE" C+
   S\"    LOG:ERROR s\" t\" LOG:LINE s\" 1\" LOG:TEXT+ LOG:;LINE" C+
   S\"    LOG:WARN s\" t\" LOG:LINE s\" 2\" LOG:TEXT+ LOG:;LINE" C+
   S\"    LOG:INFO s\" t\" LOG:LINE s\" 3\" LOG:TEXT+ LOG:;LINE" C+
   S\"    LOG:INFO s\" t\" LOG:LINE s\" 3\" LOG:TEXT+" C+
   S\"    LOG:DEBUG s\" t\" LOG:LINE s\" 4\" LOG:TEXT+ LOG:;LINE ;" C+
   s" GO" C+ ;


\ LEVEL! before the first LINE, then again after it.
: LEVEL-CHILD-MAKE ( -- )
   CHILD CODEGEN:RESET
   s" require src/lib/log.f" C+
   s" : GO ( -- )" C+
   S\"    LOG:DEBUG LOG:LEVEL!" C+
   S\"    LOG:DEBUG s\" t\" LOG:LINE s\" 4\" LOG:TEXT+ LOG:;LINE" C+
   S\"    LOG:WARN LOG:LEVEL!" C+
   S\"    LOG:INFO s\" t\" LOG:LINE s\" 3\" LOG:TEXT+ LOG:;LINE" C+
   S\"    LOG:WARN s\" t\" LOG:LINE s\" 2\" LOG:TEXT+ LOG:;LINE ;" C+
   s" GO" C+ ;


\ The child's fd 2. Its environment is only what was staged since
\ PROC-ARGV-ENV-RESET, so this process's HABU_LOG_LEVEL never reaches it.
: CHILD-ERR$ ( -- str )
   epoch-seconds T0 !
   ENGINE-CANDIDATE:PATH$ CHILD CODEGEN:CONTENTS
   CHILD-OUT CHILD-CAP >LEN CHILD-ERR CHILD-CAP >LEN TIME:FOREVER
   RUN-ARGV-ENV-STDIN-CAPTURE-OUTCOME PROCESS:ENDING>RC RC>N
   {: outu:len erru:len rc:n :}
   epoch-seconds T1 !
   rc 0 T=
   CHILD-ERR erru LEN>N >str ;


: LEVEL-SET ( str -- )
   {: v:str :}
   PROC-ARGV-ENV-RESET
   s" HABU_LOG_LEVEL" v PROC-ENV+ ;


: ERROR-REST$ ( -- str )  S\"  error t: 1\n" ;
: WARN-REST$ ( -- str )  S\"  warn t: 2\n" ;
: INFO-REST$ ( -- str )  S\"  info t: 3\n" ;
: DEBUG-REST$ ( -- str )  S\"  debug t: 4\n" ;
: LOUD-REST$ ( -- str )
   S\"  warn log: HABU_LOG_LEVEL is loud, not error, warn, info or debug: using info\n" ;


: TO-WARN-OK ( str -- str )
   ERROR-REST$ LINE-OK WARN-REST$ LINE-OK ;


: TO-INFO-OK ( str -- )
   {: at:str :}
   at STR:LEN DATE:TIME-LEN 3 * ERROR-REST$ STR:LEN +
   WARN-REST$ STR:LEN + INFO-REST$ STR:LEN + T=
   at TO-WARN-OK INFO-REST$ LINE-OK STR:LEN 0 T= ;


: UNSET-CASE ( -- )
   s" HABU_LOG_LEVEL unset writes error, warn and info, not debug" T-LABEL
   PROC-ARGV-ENV-RESET
   CHILD-ERR$ TO-INFO-OK ;


: EMPTY-CASE ( -- )
   s" HABU_LOG_LEVEL empty writes error, warn and info, not debug" T-LABEL
   s" " LEVEL-SET
   CHILD-ERR$ TO-INFO-OK ;


: DEBUG-CASE ( -- )
   s" HABU_LOG_LEVEL debug writes all four levels" T-LABEL
   s" debug" LEVEL-SET
   CHILD-ERR$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 5 * ERROR-REST$ STR:LEN + WARN-REST$ STR:LEN +
   INFO-REST$ STR:LEN + DEBUG-REST$ STR:LEN 2 * + T=
   at DEBUG-REST$ LINE-OK TO-WARN-OK INFO-REST$ LINE-OK DEBUG-REST$ LINE-OK
   STR:LEN 0 T= ;


: WARN-CASE ( -- )
   s" HABU_LOG_LEVEL warn writes error and warn only" T-LABEL
   s" warn" LEVEL-SET
   CHILD-ERR$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * ERROR-REST$ STR:LEN + WARN-REST$ STR:LEN + T=
   at TO-WARN-OK STR:LEN 0 T= ;


: LOUD-CASE ( -- )
   s" a bad HABU_LOG_LEVEL is one warn line naming it, then reads as info" T-LABEL
   s" loud" LEVEL-SET
   CHILD-ERR$ LOUD-REST$ LINE-OK TO-INFO-OK ;


: LEVEL-CASE ( -- )
   s" LEVEL! sets the threshold over HABU_LOG_LEVEL, before and after a LINE" T-LABEL
   LEVEL-CHILD-MAKE
   s" error" LEVEL-SET
   CHILD-ERR$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 2 * DEBUG-REST$ STR:LEN + WARN-REST$ STR:LEN + T=
   at DEBUG-REST$ LINE-OK WARN-REST$ LINE-OK STR:LEN 0 T= ;


: CTX-LINE ( str -- )
   {: s:str :}
   LOG:WARN s" t" LOG:LINE s LOG:TEXT+ LOG:;LINE ;


: INNER-WITH ( -- )
   s" in" CTX-LINE
   E-LOG-CODE throw ;


\ The inner WITH's throw restores the outer context alone.
: OUTER-WITH ( -- )
   s" mid" CTX-LINE
   [: S\" body=a\n" [: INNER-WITH ;] LOG:WITH ;] catch CODE-A !
   s" back" CTX-LINE ;


\ A WITH passes 5 to its quotation and its 5 10 back, kept as 510.
: WITH-LINES ( -- )
   s" before" CTX-LINE
   s" job=7" [: OUTER-WITH ;] LOG:WITH
   s" after" CTX-LINE
   5 s" n=1" [: dup s" pass" CTX-LINE 2 * ;] LOG:WITH
   swap 100 * + CODE-B ! ;


: BEFORE-REST$ ( -- str )  S\"  warn t: before\n" ;
: MID-REST$ ( -- str )  S\"  warn t: mid job=7\n" ;
: IN-REST$ ( -- str )  S\"  warn t: in job=7 body=a\\x0a\n" ;
: BACK-REST$ ( -- str )  S\"  warn t: back job=7\n" ;
: AFTER-REST$ ( -- str )  S\"  warn t: after\n" ;
: PASS-REST$ ( -- str )  S\"  warn t: pass n=1\n" ;


: WITH-CASE ( -- )
   s" WITH lines end with their contexts until xt ends or throws; values pass through" T-LABEL
   -1 CODE-A !  -1 CODE-B !
   [: WITH-LINES ;] CAPTURED
   FILE$ {: at:str :}
   at STR:LEN DATE:TIME-LEN 6 * BEFORE-REST$ STR:LEN + MID-REST$ STR:LEN +
   IN-REST$ STR:LEN + BACK-REST$ STR:LEN + AFTER-REST$ STR:LEN +
   PASS-REST$ STR:LEN + T=
   at BEFORE-REST$ LINE-OK MID-REST$ LINE-OK IN-REST$ LINE-OK
   BACK-REST$ LINE-OK AFTER-REST$ LINE-OK PASS-REST$ LINE-OK STR:LEN 0 T=
   CODE-A @ E-LOG-CODE T=
   CODE-B @ 510 T= ;


: THRESHOLD-CASES ( -- )
   CHILD-MAKE
   UNSET-CASE EMPTY-CASE DEBUG-CASE WARN-CASE LOUD-CASE
   LEVEL-CASE ;


: LOG-RUN ( -- )
   PATH-MAKE
   NEW-BYTES FILE-B !
   BIG-MAKE
   LEVELS-CASE
   BIG-CASE
   SHED-CASE
   STRAY-CASE
   CONTROL-CASE
   JSON-CASE
   ABANDON-CASE
   UNPAIRED-CASE
   LINE-IN-LINE-CASE
   LOST-CASE
   FINISH-CASE
   RELEASE-CASE
   PIPE-CASE
   REJECTED-CASE
   BROKEN-CASE
   CUT-CASE
   CODE-CASE
   STATED-CASE
   KEPT-CASE
   MASK-CASE
   MASK-THROW-CASE
   WITH-CASE
   THRESHOLD-CASES
   BIG-B @ VEC:DELETE
   FILE-B @ VEC:DELETE ;

LOG-RUN
T-REPORT

;package
