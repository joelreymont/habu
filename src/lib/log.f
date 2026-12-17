\ log.f - lines on fd 2 that say why a program failed, and, at info, what a
\ service did, and, at debug, what it was given, package LOG. A failure caused
\ outside the program (a provider, the network, the OS) is logged once, with
\ its text, by the library that saw it, just before it throws; one its callers
\ catch to go on is stated on the throw with REASON:STOP and not logged.
\ The threshold is the last level written, in the order error, warn, info,
\ debug: the environment variable HABU_LOG_LEVEL, one of those names, at the
\ process's start, info when it is unset or empty. The first LINE reads it, and
\ the process keeps that answer. Any other value is written as one warn line,
\ tag log, and reads as info. LEVEL! sets the threshold from the program, before
\ or after that read, and no later LINE reads HABU_LOG_LEVEL over it. A LINE
\ above the threshold writes nothing.
\ LINE opens a line, TEXT+, JSON+, INT+, CODE+ and CODE-TEXT+ append to it,
\ CODE-TEXT+ a code with a text its caller kept, CODE+ with the text it caught;
\ ;LINE writes it as `<YYYY-MM-DDTHH:MM:SSZ> <level> <tag>: <text>` and LF, the
\ stamp UTC.
\ The tag is the caller's package name in lower case; LOG does not check it.
\ TEXT+ writes a byte below $20, $7F and `\` as `\xHH`, so a line stays one
\ line and reads one way. JSON+ keeps a valid JSON text the same JSON: it
\ writes a TAB, LF or CR, which such a text holds only between tokens, as a
\ space; $7F, which it holds raw only inside a string, as `\u007f`; and any
\ other byte below $20, which it never holds raw, as `\u00HH`, visible in an
\ invalid text. `\` and every other byte pass as written.
\ MASK! sets the calling task's mask, a word that appends a text to a vector
\ with each secret replaced; OPTION:NONE clears it, and none is set at first.
\ TEXT+ and JSON+, and so INT+, CODE+ and CODE-TEXT+, pass each text through it,
\ in the caller's task outside LOCK, and escape what it appended. The mask sees
\ one text at a time: a value split across two TEXT+ or JSON+ calls is not
\ masked. The stamp, level and tag, and the warn line for a bad HABU_LOG_LEVEL,
\ are not masked. A throw from the mask loses the line, as a rejected
\ allocation does; the unmasked text is never written. A mask that logs
\ abandons the open line, and its own TEXT+ and JSON+ run the mask again. A
\ stated throw in the mask, even one it catches, ends the bytes of the
\ REASON:TEXT$ that CODE+ is writing.
\ WITH ( R str [ R -- S ] -- S ) runs xt with a context, a text its caller
\ keeps until xt ends, and passes xt the values below the text and xt's
\ results back: each line the calling task closes with ;LINE while xt runs
\ ends with a space and the context, as TEXT+ writes it. A WITH inside another appends both, outer first.
\ xt's end, or its throw, rethrown, restores the contexts held before WITH. A
\ context whose allocation is rejected loses each line closed while xt runs,
\ which ;LINE replaces with NOTICE. NOTICE and the warn line for a bad
\ HABU_LOG_LEVEL carry no context.
\ A line fd 2 takes only in part is cut: a lone LF ends it, at once or before
\ the next line, which is lost while fd 2 rejects that LF.
\ A log call never throws for LOG's own failure: a line fd 2 rejects is lost,
\ and a rejected allocation loses the line, which ;LINE replaces with NOTICE. A
\ LINE while a line is open abandons that line, as a throw does: once the new
\ line is closed, the abandoned line's remaining TEXT+ and ;LINE write nothing.
\ STORAGE CLASS. TASK-LOCAL: the line, a per-task vector kept across lines and
\ released once a line grows it past START-CAP; MASK, the task's mask;
\ SCRATCH, the vector the mask writes, kept and released as the line's is;
\ CTX, the task's contexts, innermost last, kept until the task ends; DROPPED,
\ how many running WITHs hold no context; ARMED, set once this run has run
\ REGISTER; PHASE, whether a line is closed, open or lost. A line logged, or a
\ WITH run, from a TASK:AT-EXIT cleanup releases its vectors too: the release
\ LINE or WITH registers then runs in the same ending.
\ PROCESS-WIDE: LOCK, held for each line's write, which keeps this process's
\ lines whole (another process writing the same fd can still split a line
\ longer than PIPE_BUF); NOTICE, written under it; TAIL, whether fd 2's last
\ line is whole or cut, read and written under it; and THRESHOLD, written
\ under it. TAIL and THRESHOLD are scratch: a saved program starts WHOLE and
\ UNREAD.

require src/lib/error.f
require src/lib/reason.f
require src/lib/prelude.f
require src/lib/type/deftype.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/span.f
require src/lib/date.f
require src/lib/fmt.f
require src/lib/fd.f
require src/os/env-base.f

package LOG

public

\ What ERROR, WARN, INFO and DEBUG answer and LINE takes.
DEFTYPE LEVEL

private

0 constant ERROR-N
1 constant WARN-N
2 constant INFO-N
3 constant DEBUG-N
$9 constant TAB-B
$A constant LF
$D constant CR-B
\ The buffer's starting capacity, and the most bytes the buffer and SCRATCH
\ each keep between lines.
$1000 constant START-CAP
$20 constant SPACE-B
$7F constant DEL-B
$5C constant BACKSLASH

\ None until a line makes the buffer, and again once it is released.
TASK:+USER BUF nullable<VEC:vector<u8>>
TASK:+USER MASK option<[ str ^VEC:vector<u8> -- ]>
\ None until a masked text makes it, while the mask writes it, and once it is
\ released.
TASK:+USER SCRATCH nullable<VEC:vector<u8>>
\ None until a WITH makes it, and again once it is released.
TASK:+USER CTX nullable<VEC:vector<str>>
TASK:+USER DROPPED n
TASK:+USER ARMED n
TASK:+USER PHASE n
TASK:FACILITY LOCK
LOCK TASK:FACILITY-INIT

\ TAIL, fd 2's last line, and its machine; each input comes under LOCK.
\ | state | a line's write: all | none             | part                   | the mending LF: moved | rejected              |
\ | WHOLE | WHOLE               | WHOLE, line lost | CUT, then mend at once | -                     | -                     |
\ | CUT   | (a line is written only once whole)                              | WHOLE                 | CUT, the line is lost |
0 constant WHOLE
1 constant CUT
TYPED-VARIABLE TAIL n SCRATCH-ONLY

\ THRESHOLD, how many levels from ERROR-N are written, and its machine; a
\ LINE that finds UNREAD reads it under LOCK.
\ | state  | a LINE                                                  | LEVEL! |
\ | UNREAD | reads HABU_LOG_LEVEL, writes the warn line if bad: READ | READ   |
\ | READ   | -                                                       | READ   |
\ READ is any count from 1 to DEBUG-N + 1, so one cell holds the machine.
0 constant UNREAD
TYPED-VARIABLE THRESHOLD n SCRATCH-ONLY

\ PHASE's states; a fresh task's is CLOSED. Each input in each state, and the
\ state it leaves:
\   state    LINE              LINE above the threshold  TEXT+ INT+ CODE+  ;LINE             rejected block, mask throw
\   CLOSED   opens: OPENED     CLOSED                    nothing           nothing: CLOSED   -
\   OPENED   abandons: OPENED  abandons: CLOSED          appends           writes: CLOSED    LOST
\   LOST     abandons: OPENED  abandons: CLOSED          nothing           NOTICE: CLOSED    LOST
\ LINE leaves LOST when the buffer's block is rejected; ;LINE writes NOTICE
\ for an OPENED line while DROPPED is not 0, and leaves CLOSED also when its
\ write throws. An abandoned line is never written. The buffer's release
\ leaves CLOSED.
0 constant CLOSED
1 constant OPENED
2 constant LOST


\ The line written for a lost one: a stamp, then the text.
: NOTICE-TEXT$ ( -- str )  S\"  error log: out of memory, a line was lost\n" ;
DATE:TIME-LEN NOTICE-TEXT$ STR:LEN + constant NOTICE-U
NOTICE-U BUFFER: NOTICE
NOTICE-TEXT$ STR:DATA NOTICE DATE:TIME-LEN +
NOTICE-TEXT$ STR:LEN BYTE-COPY


: VEC-FREE ( ^nullable<VEC:vector<t>> -- )
   {: at:^ :}
   at @  NULLABLE:NONE at !
   MATCH nullable none OF ENDOF some OF VEC:DELETE ENDOF ;MATCH ;


: BUF-RELEASE ( -- )
   0 ARMED !
   CLOSED PHASE !
   BUF VEC-FREE
   SCRATCH VEC-FREE
   CTX VEC-FREE ;


\ A task's buffer is released at its exit; the main task has no exit chain, and
\ its buffer lives as long as the process.
: REGISTER ( -- )
   TASK:SELF-N 0= if exit then
   [: BUF-RELEASE ;] TASK:SELF TASK:AT-EXIT ;


\ ARMED is set only after REGISTER completes, so a rejected one is retried.
: ARM ( -- )
   ARMED @ 0<> if exit then
   REGISTER
   1 ARMED ! ;


: MAP-REJECTED ( n -- )
   {: code:n :}
   code 0= if exit then
   code E-MEM-MAP = if LOST PHASE ! exit then
   code throw ;


\ The task's buffer, made at its first read.
: BUF-VEC ( -- ^VEC:vector<u8> )
   BUF @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v NULLABLE:SOME BUF !
   v START-CAP VEC:RESERVE
   v ;


: BUF-READY ( -- )  BUF-VEC 0 VEC:RESIZE ;


: STAMP ( -- )
   BUF-VEC {: v:^ :}
   v VEC:COUNT {: old:n :}
   v old DATE:TIME-LEN + VEC:ENSURE-N
   v VEC:SPAN old SPAN:SKIP SPAN:$ {: s:str :}
   epoch-seconds s STR:DATA s STR:LEN DATE:FORMAT-EPOCH-UTC drop ;


: OPEN ( -- )
   ARM
   BUF-READY
   STAMP ;


: LEVEL$ ( level -- str )
   LEVEL>N {: n:n :}
   n ERROR-N = if s" error" exit then
   n WARN-N = if s" warn" exit then
   n INFO-N = if s" info" exit then
   s" debug" ;


\ JSON+'s escape test: a control byte.
: CONTROL? ( n -- bool )
   {: b:n :}
   b SPACE-B < b DEL-B = or ;


\ TEXT+'s escape test: a control byte or `\`.
: ESCAPE? ( n -- bool )
   {: b:n :}
   b CONTROL? b BACKSLASH = or ;


: WHITESPACE? ( n -- bool )
   {: b:n :}
   b TAB-B = b LF = or b CR-B = or ;


: BYTE+ ( u8 -- )  BUF-VEC VEC:PUSH c! ;


: HEX+ ( n -- )  s" 0123456789abcdef" STR:DATA + c@ BYTE+ ;


: HEXES+ ( n -- )
   {: b:n :}
   b 4 rshift HEX+
   b $F and HEX+ ;


: ESCAPE+ ( n -- )
   S\" \\x" BUF-VEC VEC:APPEND
   HEXES+ ;


: JSON-ESCAPE+ ( n -- )
   {: b:n :}
   b WHITESPACE? if SPACE-B BYTE+ exit then
   S\" \\u00" BUF-VEC VEC:APPEND
   b HEXES+ ;


\ Appends at[from, to).
: RUN+ ( ^u8 n n -- )
   {: at:^ from:n to:n :}
   at from + to from - >str BUF-VEC VEC:APPEND ;


\ Appends the text, writing each byte the test answers true for by the escape.
\ TEXT+'s contract: the buffer's first growth, to hold the text unescaped, comes
\ before any byte of the text is read. The text must not lie in the buffer: that
\ growth and each escape's can move the block before the text is read.
: ESCAPED+ ( str [ n -- bool ] [ n -- ] -- )
   {: at:str test escape :}
   BUF-VEC dup VEC:COUNT at STR:LEN + VEC:RESERVE-N
   0 at STR:LEN 0 ?do
      at STR:DATA i + c@ test execute if
         at STR:DATA over i RUN+
         at STR:DATA i + c@ escape execute
         drop i 1+
      then
   loop
   at STR:DATA swap at STR:LEN RUN+ ;


: LF$ ( -- str )  S\" \n" ;


\ One lone LF to fd 2, under the caller's SIGPIPE hold. A one-byte write that
\ answers `part` counted past its byte, so the byte moved.
: MEND ( -- )
   FD:STDERR LF$ FD:TRY-WRITE-FULL MATCH FD:wrote
      all OF WHOLE TAIL ! ENDOF
      none OF ENDOF
      part OF WHOLE TAIL ! ENDOF
   ;MATCH ;


\ Mends a cut line first; true when the next line may be written.
: MENDED? ( -- bool )
   TAIL @ CUT = if MEND then
   TAIL @ WHOLE = ;


: WROTE ( FD:wrote -- )
   MATCH FD:wrote
      all OF ENDOF
      none OF ENDOF
      part OF CUT TAIL ! MEND ENDOF
   ;MATCH ;


: BUF-OUT ( -- )
   FD:STDERR
   [: MENDED? if FD:STDERR BUF-VEC VEC:BYTES FD:TRY-WRITE-FULL WROTE then ;]
   FD:WITH-NOSIGPIPE ;


: NOTICE-OUT ( -- )
   epoch-seconds NOTICE DATE:TIME-LEN DATE:FORMAT-EPOCH-UTC drop
   FD:STDERR [: MENDED? if FD:STDERR NOTICE NOTICE-U >str FD:TRY-WRITE-FULL WROTE then ;]
   FD:WITH-NOSIGPIPE ;


\ A line is lost when fd 2's SIGPIPE hold is rejected; a write fd 2 rejects is
\ answered by TAIL's machine (WROTE, MEND). The flag is held only for the
\ write: other processes share fd 2's file description and its flag, and a hold
\ of theirs that overlaps this one can undo it.
: OUT ( [ -- ] -- )
   catch {: code:n :}
   code 0= code E-PROC-OUTPUT = or if exit then
   code throw ;


: RUN ( [ -- ] -- )  execute ;


: LOCKED ( [ -- ] -- )
   LOCK TASK:GET
   [: RUN ;] [: LOCK TASK:RELEASE ;] finally ;


\ The line, or NOTICE for a lost one; the caller holds LOCK.
: SENT ( -- )
   PHASE @ OPENED = if [: LF BUF-VEC VEC:PUSH c! ;] catch MAP-REJECTED then
   PHASE @ LOST = if [: NOTICE-OUT ;] OUT exit then
   [: BUF-OUT ;] OUT ;


: FINISH ( -- )
   PHASE @ CLOSED = if exit then
   [: SENT ;] LOCKED ;


: VEC-SHED ( ^nullable<VEC:vector<u8>> -- )
   {: at:^ :}
   at @ MATCH nullable
      none OF ENDOF
      some OF VEC:CAP START-CAP > if at VEC-FREE then ENDOF
   ;MATCH ;


: SHED ( -- )
   BUF VEC-SHED
   SCRATCH VEC-SHED ;


\ TEXT+ without the mask.
: PLAIN+ ( str -- )
   {: s:str :}
   PHASE @ OPENED <> if exit then
   [: s [: ESCAPE? ;] [: ESCAPE+ ;] ESCAPED+ ;] catch MAP-REJECTED ;


\ JSON+ without the mask.
: JSON-PLAIN+ ( str -- )
   {: s:str :}
   PHASE @ OPENED <> if exit then
   [: s [: CONTROL? ;] [: JSON-ESCAPE+ ;] ESCAPED+ ;] catch MAP-REJECTED ;


\ A mask that logs gets its own SCRATCH, so neither its masking nor its line's
\ SHED empties or frees the one this answers.
: SCRATCH-TAKE ( -- ^VEC:vector<u8> )
   SCRATCH @  NULLABLE:NONE SCRATCH !
   MATCH nullable
      none OF HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ENDOF
      some OF dup 0 VEC:RESIZE ENDOF
   ;MATCH ;


: SCRATCH-PUT ( ^VEC:vector<u8> -- )
   SCRATCH VEC-FREE
   NULLABLE:SOME SCRATCH ! ;


: MASK-INTO ( [ str ^VEC:vector<u8> -- ] str ^VEC:vector<u8> -- )
   {: mask s:str v:^ :}
   [: s v mask execute ;] catch 0<> if LOST PHASE ! then ;


: MASKED-IN ( [ str ^VEC:vector<u8> -- ] str [ str -- ] -- )
   {: mask s:str add :}
   SCRATCH-TAKE {: v:^ :}
   [: mask s v MASK-INTO  v VEC:BYTES add execute ;]
   [: v SCRATCH-PUT ;] finally ;


: MASKED-WITH ( [ str ^VEC:vector<u8> -- ] str [ str -- ] -- )
   {: mask s:str add :}
   [: mask s add MASKED-IN ;] catch MAP-REJECTED ;


\ The task's contexts, made at a WITH's first push.
: CTX-VEC ( -- ^VEC:vector<str> )
   CTX @ MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR 0 [type] str VEC:NEW {: v:^ :}
   v NULLABLE:SOME CTX !
   v ;


: CTX-COUNT ( -- n )
   CTX @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH ;


\ Pushes the context; false, with DROPPED counting it, when its allocation is
\ rejected.
: HELD? ( str -- bool )
   {: s:str :}
   [: ARM  s CTX-VEC VEC:PUSH ! ;] catch {: code:n :}
   code 0= if true exit then
   code E-MEM-MAP <> if code throw then
   1 DROPPED +!
   false ;


\ Back to the n contexts held before a WITH.
: RESTORE ( n bool -- )
   {: n:n held:bool :}
   held 0= if -1 DROPPED +! exit then
   CTX @ MATCH nullable
      none OF ENDOF
      some OF n VEC:RESIZE-N ENDOF
   ;MATCH ;


\ The text appended by add, through the task's mask when one is set.
: MASKED+ ( str [ str -- ] -- )
   {: s:str add :}
   PHASE @ OPENED <> if exit then
   MASK @ MATCH option
      none OF s add execute ENDOF
      some OF s add MASKED-WITH ENDOF
   ;MATCH ;

\ Runs WITH's xt on the values below it.
: WITH-RUN ( R [ R -- S ] -- S )  execute ;

public

: ERROR ( -- level )  ERROR-N >LEVEL ;
: WARN ( -- level )  WARN-N >LEVEL ;
: INFO ( -- level )  INFO-N >LEVEL ;
: DEBUG ( -- level )  DEBUG-N >LEVEL ;


: MASK! ( option<[ str &^VEC:vector<u8> -- ]> -- )  MASK ! ;


: TEXT+ ( str -- )  [: PLAIN+ ;] MASKED+ ;


\ Appends a JSON text on one line of printable bytes.
: JSON+ ( str -- )  [: JSON-PLAIN+ ;] MASKED+ ;


: INT+ ( n -- )  FMT:INT$ TEXT+ ;


: WITH ( R str [ R -- S ] -- S )
   {: s:str run :}
   CTX-COUNT {: n:n :}
   s HELD? {: held:bool :}
   run [: WITH-RUN ;] [: n held RESTORE ;] finally ;


\ A code, its declared name and the given text, else its declared text:
\ `-9701 MODEL:E-KEY: the provider rejected the key`, the number alone when
\ unnamed. The text may be one REASON:KEEP kept, logged after later throws.
: CODE-TEXT+ ( n str -- ) {: code:n s:str :}
   code INT+
   code ERROR:NAME$ {: name:str :}
   name STR:LEN 0= if exit then
   s"  " TEXT+ name TEXT+ s" : " TEXT+
   s STR:LEN 0= if code ERROR:TEXT$ TEXT+ exit then
   s TEXT+ ;


\ CODE-TEXT+ with the text code n's throw stated, read as REASON:TEXT$ is.
: CODE+ ( n -- )  dup REASON:TEXT$ CODE-TEXT+ ;


private

\ Opens the buffer: the stamp, the level and the tag.
: HEAD ( level str -- )
   {: level:level tag:str :}
   [: OPEN  OPENED PHASE ! ;] catch MAP-REJECTED
   s"  " PLAIN+  level LEVEL$ PLAIN+  s"  " PLAIN+
   tag PLAIN+  s" : " PLAIN+ ;


\ Each context, outer first, on an open line; a context not held loses it.
: CONTEXTS+ ( -- )
   PHASE @ OPENED <> if exit then
   DROPPED @ 0<> if LOST PHASE ! exit then
   CTX @ MATCH nullable
      none OF ENDOF
      some OF {: v:^ :}
         v VEC:COUNT 0 ?do s"  " PLAIN+  v i VEC:AT @ TEXT+ loop
      ENDOF
   ;MATCH ;


\ The setting's count of levels written; UNREAD for a bad one.
: SETTING>COUNT ( str -- n )
   {: v:str :}
   v STR:LEN 0= if INFO-N 1+ exit then
   DEBUG-N 1+ 0 ?do
      v i >LEVEL LEVEL$ STR:= if i 1+ unloop exit then
   loop UNREAD ;


\ Under LOCK, so it must not take LOCK again, nor run the mask.
: BAD-SETTING ( str -- )
   {: v:str :}
   WARN-N >LEVEL s" log" HEAD
   s" HABU_LOG_LEVEL is " PLAIN+  v PLAIN+
   s" , not error, warn, info or debug: using info" PLAIN+
   SENT
   CLOSED PHASE ! ;


\ THRESHOLD's UNREAD input, under LOCK: another task may have read it first.
: READ-SETTING ( -- )
   THRESHOLD atomic@ UNREAD <> if exit then
   s" HABU_LOG_LEVEL" ENV-INPUT:CURRENT$ drop {: v:str :}
   v SETTING>COUNT {: count:n :}
   count UNREAD <> if count THRESHOLD atomic! exit then
   INFO-N 1+ THRESHOLD atomic!
   v BAD-SETTING ;


: WRITTEN? ( level -- bool )
   {: level:level :}
   THRESHOLD atomic@ UNREAD = if [: READ-SETTING ;] LOCKED then
   level LEVEL>N THRESHOLD atomic@ < ;

public

: LEVEL! ( level -- )
   LEVEL>N 1+
   LOCK TASK:GET  THRESHOLD atomic!  LOCK TASK:RELEASE ;


: LINE ( level str -- )
   {: level:level tag:str :}
   CLOSED PHASE !
   level WRITTEN? 0= if exit then
   level tag HEAD ;


: ;LINE ( -- )
   [: CONTEXTS+  FINISH ;] [: CLOSED PHASE !  SHED ;] finally ;

;package
