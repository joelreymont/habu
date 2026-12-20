\ fd-test.f - close-on-exec pipes, exact reads and full writes over real pipes,
\ a write with SIGPIPE held off, how far a tried write got, one write that never
\ waits; a temp file cut back and appended to, a directory synced, and a temp
\ file's mode changed and read from an offset; a rejected call's errno; a
\ bounded wait for a readable pipe; a poll's window; a copied descriptor, and
\ standard output and error sent to a pipe and given back; printing to a full
\ device, to a pipe with no reader, with no standard output and through short
\ writes; a profiler report to a full device; a full device's errno stated on
\ WRITE-FULL's throw; a pty's slave or a console a terminal, a pipe and a file
\ not.
\ Run: bin/hb --load src/lib/fd-test.f
\ A pipe holds far less than PAYLOAD, so one read answers short and READ-EXACT
\ loops; a blocking write answers short only when a caught signal lands after
\ some bytes moved, so write cases run under the engine's 1 kHz SIGALRM profiler.
\ Each loop case proves its premise with one raw call first.

require src/lib/error.f
require src/lib/test/assert.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/process.f
require src/lib/time.f
require src/lib/spawn.f
require src/lib/fmt.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/test/ending.f
require src/lib/fd.f
require src/lib/fs-mutate.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/ffi-abi.f
require src/lib/test/fd-limit.f
require src/lib/os-file.f
require src/lib/adt/result.f
require src/lib/fd-fixture.f
require src/lib/reason.f
\ Windows' engine builds in no profiler, and PTY loads only on macOS and Linux.
HB-TARGET-WINDOWS? 0= [if]
require src/habu/profiler.f
require src/lib/pty.f
[then]

package FD-TEST
using FD
using SPAN
using MEM
using FD-FIXTURE

\ Windows has no process-wide symbols.
HB-TARGET-WINDOWS? 0= [if]
PROCESS-SYMBOLS
FUNCTION: KQUEUE-CALL kqueue ( -- i32 ) ;FUNCTION
[then]

$10000 constant PIECE             \ WRITER's writes
1000000 constant STORM-LIMIT      \ profiler samples allowed; no case comes near it
-1 constant FULL-MARK             \ OUTCOME's answer for `full`
29 constant ESPIPE                \ the same number on Linux and macOS
1 constant O-WRONLY               \ the same number on Linux and macOS
32 constant EPIPE                 \ the same number on Linux and macOS

TYPED-VARIABLE SRC SPAN:span<u8>
TYPED-VARIABLE DST SPAN:span<u8>
16 SPAN-BUFFER: SMALL
TASK:MIN-STACK TASK:TASK PEER     \ the task at a pipe's other end
variable PEER-FD                  \ the end PEER works on and closes
variable ERR-FD                   \ the descriptor a word run under catch uses
variable PRINT-CODE               \ the throw code of a print run with stdout moved
variable PRINT-CAUSE              \ and FS:ERRNO after it
variable UNTIL-AT                 \ deadline used by caught bounded-write cases
variable FLAG-IN                  \ the SIGPIPE flag WITH-NOSIGPIPE's quotation read
variable WROTE-IN                 \ WROTE>N of a write WITH-NOSIGPIPE's quotation tried
$40 constant SOFT-LIMIT           \ the descriptor limit the exhaustion case sets
0 constant F-DUPFD                \ the same number on Linux and macOS
1 constant F-GETFD                \ the same number on Linux and macOS
SOFT-LIMIT TYPED-BUFFER FILLER n
variable FILLED                   \ FILLER's descriptors still open

: OUTCOME ( FD:fill -- n )        \ FULL-MARK, or the bytes before end of file
   MATCH FD:fill
      full OF FULL-MARK ENDOF
      eof OF ENDOF
   ;MATCH ;

\ Starts PEER on a pipe end it closes when it ends, however it does.
: PEER-START ( fd [ -- ] -- )
   {: f:fd body :}
   f FD>N PEER-FD !
   body PEER TASK:ACTIVATE ;

: PEER-CLOSE ( -- )
   PEER-FD @ close ;

\ 0 once PEER's part went as it should, else its answer or what it threw.
: PEER-JOIN ( -- n )
   PEER TASK:JOIN MATCH result
      ok OF ENDOF
      err OF ENDOF
   ;MATCH ;

\ One write of PAYLOAD would leave a host free to hand a single read all of it.
: WRITE-PIECES ( -- )
   SRC @ $ STR:DATA {: data:^ :}
   PAYLOAD 0 ?do
      PEER-FD @ >FD data i + PIECE >str WRITE-FULL
   PIECE +loop ;

: WRITER ( -- )
   [: WRITE-PIECES ;] [: PEER-CLOSE ;] finally
   0 TASK:RETURN ;

: SLOW-READER ( -- )
   [: PEER-FD @ >FD DST @ DELIVERED? ;] [: PEER-CLOSE ;] finally
   if 0 else 1 then TASK:RETURN ;

\ This engine running a case of fd-fixture.f.
: FIXTURE ( str -- PROCESS:request )
   {: name:str :}
   PROCESS:OWN-PATH PROCESS:NEW
   s" --load" PROCESS:ARG
   s" src/lib/fd-fixture.f" PROCESS:ARG
   s" --" PROCESS:ARG
   name PROCESS:ARG ;

\ The request spawned with the pipe's read end as its stdin, closed here.
: SPAWN-READER ( PROCESS:request fd -- pid )
   {: r:fd :}
   FD:STDIN r PROCESS:FD PROCESS:SPAWN
   r FD>N close ;

\ Reaps a held-back reader and answers its outcome. Its writer holds off
\ SIGPIPE, closes its end and reaps the reader before it acts on its write, so
\ a write into the pipe a failed reader left fails rather than ending the test
\ before the reader's exit is read back.
: REAP-READER ( pid -- PROCESS:ending )
   PROCESS:WAIT PROCESS:STATUS>ENDING ;

\ Windows has no fcntl to read a descriptor's status flags.
HB-TARGET-WINDOWS? 0= [if]
: FD-FLAGS ( fd -- n )
   FD>N 3 0 fcntl dup 0 < if E-FS-IO throw then ;

: UNTIL-WRITE ( -- )
   ERR-FD @ >FD SRC @ $ UNTIL-AT @ WRITE-FULL-UNTIL ;

: FULL-WRITE ( -- )
   ERR-FD @ >FD SRC @ $ WRITE-FULL ;

: UNTIL-BROKEN ( -- )
   ERR-FD @ >FD s" broken" UNTIL-AT @ WRITE-FULL-UNTIL ;

: UNTIL-NEGATIVE ( -- )
   ERR-FD @ >FD s" x" STR:DATA -1 >str UNTIL-AT @ WRITE-FULL-UNTIL ;

: UNTIL-EXPIRED ( -- )
   ERR-FD @ >FD s" x" UNTIL-AT @ WRITE-FULL-UNTIL ;

\ A descriptor already nonblocking remains nonblocking. An expired request
\ still tries its write; an empty request has no transfer to time out.
: BOUNDED-EDGES ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD-FLAGS {: flags:n :}
   w FD>N 4 flags FD:O-NONBLOCK or fcntl 0 T=
   w s" abc" MEM-MAX-N WRITE-FULL-UNTIL
   w FD-FLAGS FD:O-NONBLOCK and FD:O-NONBLOCK T=
   r SMALL 3 TAKE READ-EXACT OUTCOME FULL-MARK T=
   SMALL $ STR:DATA 3 >str s" abc" T$=
   w FD>N ERR-FD !
   mono-ns 1- UNTIL-AT !
   [: UNTIL-EXPIRED ;] 0 TTHROWSQ
   [: UNTIL-NEGATIVE ;] E-SPAN-LENGTH TTHROWSQ
   w s" " UNTIL-AT @ WRITE-FULL-UNTIL
   w FD>N 4 flags fcntl 0 T=
   w FD>N close
   r SMALL 1 TAKE READ-EXACT OUTCOME FULL-MARK T=
   SMALL $ STR:DATA 1 >str s" x" T$=
   r FD>N close ;
[then]
HB-TARGET-WINDOWS? [if]
: BOUNDED-EDGES ( -- ) ;
[then]

: NONBLOCK-BROKEN ( -- )
   ERR-FD @ >FD s" x" FD:TRY-WRITE drop ;

: NONBLOCK-NEGATIVE ( -- )
   ERR-FD @ >FD s" x" STR:DATA -1 >str FD:TRY-WRITE drop ;

\ One write to a full non-blocking pipe answers 0 rather than waiting, and
\ moves bytes again once the reader has taken what was there.
: NONBLOCK-WRITE ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w NONBLOCK!
   SRC @ $ {: src:str :}
   w src FD:TRY-WRITE {: k:n :}
   k 0 > TTRUE
   k src STR:LEN < TTRUE
   w src STR:DATA k + src STR:LEN k - >str FD:TRY-WRITE 0 T=
   r DST @ k TAKE READ-EXACT OUTCOME FULL-MARK T=
   w src STR:DATA k + src STR:LEN k - >str FD:TRY-WRITE 0 > TTRUE
   r FD>N close
   w FD>N ERR-FD !
   w [: [: NONBLOCK-BROKEN ;] E-FS-IO TTHROWSQ ;] WITH-NOSIGPIPE
   [: NONBLOCK-NEGATIVE ;] E-SPAN-LENGTH TTHROWSQ
   w FD>N close ;

\ Windows has no fcntl to read a descriptor's status flags.
HB-TARGET-WINDOWS? 0= [if]
\ A bounded write empties its whole payload into a slow reader in order. The
\ pipe is made nonblocking inside WRITE-FULL-UNTIL and returns to its original
\ status flags afterwards, including after the short writes in this case. Once
\ the reader is joined, a throw from the write is rethrown.
: BOUNDED-SUCCESS ( -- )
   0 DST @ FILL
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD-FLAGS {: flags:n :}
   w FD:FD-NOSIGPIPE!
   r [: SLOW-READER ;] PEER-START
   w FD>N ERR-FD !
   MEM-MAX-N UNTIL-AT !    \ the largest deadline: the reader sets the pace
   [: UNTIL-WRITE ;] catch {: code:n :}
   w FD-FLAGS {: after:n :}
   w FD>N close
   PEER-JOIN {: read:n :}
   code 0<> if code throw then
   after FD:O-NONBLOCK and flags FD:O-NONBLOCK and T=
   read 0 T= ;

\ The child keeps the read end open and never reads, until it is killed. The
\ deadline must stop a large write after filling the pipe, with the original
\ descriptor flags put back even as the operation throws.
: BOUNDED-TIMEOUT ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD-FLAGS {: flags:n :}
   s" /bin/sleep" PROCESS:NEW s" 60" PROCESS:ARG
   r SPAWN-READER {: pid:pid :}
   w FD>N ERR-FD !
   mono-ns 30 1000000 * + UNTIL-AT !
   [: UNTIL-WRITE ;] E-FS-TIMEOUT TTHROWSQ
   w FD-FLAGS FD:O-NONBLOCK and flags FD:O-NONBLOCK and T=
   w FD>N close
   pid PROCESS:SIGKILL PROCESS:KILL-RAW drop
   s" nonreading child" s" " s" "
   pid PROCESS:WAIT PROCESS:STATUS>ENDING PROCESS:SIGKILL T-ENDING-SIGNALED= ;

: BOUNDED-BROKEN ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD:FD-NOSIGPIPE!
   w FD-FLAGS {: flags:n :}
   r FD>N close
   w FD>N ERR-FD !
   MEM-MAX-N UNTIL-AT !
   [: UNTIL-BROKEN ;] E-FS-IO TTHROWSQ
   w FD-FLAGS FD:O-NONBLOCK and flags FD:O-NONBLOCK and T=
   w FD>N close ;
[then]
HB-TARGET-WINDOWS? [if]
: BOUNDED-SUCCESS ( -- ) ;
: BOUNDED-TIMEOUT ( -- ) ;
: BOUNDED-BROKEN ( -- ) ;
[then]

HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: EVENTFD-CALL eventfd ( n n -- i32 ) ;FUNCTION
variable EVENT-ADD                \ the 8 bytes an eventfd write adds to its count

\ An eventfd at 1 polls writable yet never takes 2^64-2, so every wait finds
\ room: past the deadline the first one looks and the second ends the write.
: BOUNDED-READY ( -- )
   1 0 EVENTFD-CALL {: e:n :}
   e 0 >= TTRUE
   -2 EVENT-ADD !
   [: e >FD EVENT-ADD BYTE-VIEW 8 >str mono-ns 1- WRITE-FULL-UNTIL ;]
   E-FS-TIMEOUT TTHROWSQ
   e close ;

17 constant TRACE-DETACH          \ PTRACE_DETACH
24 constant TRACE-SYSCALL         \ PTRACE_SYSCALL
$4200 constant TRACE-OPTIONS      \ PTRACE_SETOPTIONS
1 constant MARK-SYSCALLS          \ PTRACE_O_TRACESYSGOOD, without which TRACE-INFO names no call
$420E constant TRACE-INFO         \ PTRACE_GET_SYSCALL_INFO
-11 constant REJECTED-FULL        \ the kernel's answer for EAGAIN
88 constant CALL-INFO-BYTES       \ a struct ptrace_syscall_info
CALL-INFO-BYTES BUFFER: CALL-INFO

\ Runs the stopped child to its next system call's entry or exit: whether that
\ is the exit of one that answered EAGAIN. An entry has the call's number there.
: FULL-STOP? ( pid -- bool ) {: p:pid :}
   TRACE-SYSCALL p 0 0 TRACE
   p PROCESS:WAIT drop
   TRACE-INFO p CALL-INFO-BYTES CALL-INFO PTR>N TRACE
   CALL-INFO 24 + CELL-VIEW @ REJECTED-FULL = ;

\ The pipe is full when the child first writes and emptied before its next
\ system call, so the one poll a passed deadline allows finds room.
: BOUNDED-LATE-ROOM ( n -- ) {: ms:n :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N 4 w FD-FLAGS FD:O-NONBLOCK or fcntl 0 T=
   w SRC @ $ FD:TRY-WRITE {: filled:n :}
   s" late-writer" FIXTURE
   ms FMT:INT$ PROCESS:ARG
   FD:STDOUT w PROCESS:FD PROCESS:SPAWN {: p:pid :}
   w FD>N close
   p PROCESS:WAIT drop
   TRACE-OPTIONS p 0 MARK-SYSCALLS TRACE
   begin p FULL-STOP? until
   r DST @ filled TAKE READ-EXACT OUTCOME FULL-MARK T=
   TRACE-DETACH p 0 0 TRACE
   s" late-room writer" s" " s" "
   p PROCESS:WAIT PROCESS:STATUS>ENDING 0 T-ENDING-EXITED=
   r SMALL 4 TAKE READ-EXACT OUTCOME FULL-MARK T=
   SMALL $ STR:DATA 4 >str s" late" T$=
   r FD>N close ;
[then]
HB-TARGET-LINUX? 0= [if]
: BOUNDED-READY ( -- ) ;
: BOUNDED-LATE-ROOM ( n -- ) drop ;
[then]

\ An empty span is full before any read, so it cannot mistake read's zero for
\ end of file or block on a pipe with nothing in it; an empty write writes
\ nothing.
: EMPTY-REQUEST ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r SMALL 0 TAKE READ-EXACT OUTCOME FULL-MARK T=
   w s" " WRITE-FULL
   r 0 >MS PROCESS:POLL-IN COUNT>N 0 T=
   r FD>N close
   w FD>N close ;

\ End of file inside an exact read is an answer, not an error: it carries the
\ count that did arrive, and those bytes are in the span. At a boundary it is
\ `eof` after zero bytes.
: EOF-INSIDE ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD>N s" abc" write 3 T=
   w FD>N close
   r SMALL 8 TAKE READ-EXACT OUTCOME 3 T=
   SMALL $ STR:DATA 3 >str s" abc" T$=
   r SMALL READ-EXACT OUTCOME 0 T=
   r FD>N close ;

\ An empty pipe is not readable within 20 ms; a byte makes it readable at
\ once, and so does end of file once the writer has closed and the byte is read.
: READABLE-WAIT ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r 20 FD:READABLE-WITHIN TFALSE
   w FD>N s" x" write 1 T=
   r 0 FD:READABLE-WITHIN TTRUE
   w FD>N close
   r SMALL 1 TAKE READ-EXACT OUTCOME FULL-MARK T=
   r 0 FD:READABLE-WITHIN TTRUE
   r FD>N close ;

TASK:MIN-STACK TASK:TASK LATE-WRITER
variable LATE-FD                  \ the pipe end LATE-WRITER writes a byte to
100 constant LATE-MS              \ how long LATE-WRITER waits before it writes
TYPED-VARIABLE PFD pollfd

\ One OS-FILE:POLL of fd for POLLIN within n ms: its count.
: POLL-FOR ( fd n -- n )
   {: r:fd ms:n :}
   r POLLIN >POLLFD PFD !
   PFD BYTE-VIEW 1 ms OS-FILE:POLL ;

: WRITE-LATE ( -- )
   LATE-MS >MS TASK:SLEEP
   LATE-FD @ s" x" write drop
   0 TASK:RETURN ;

\ A poll of the read end within n ms while LATE-WRITER writes to the write end
\ LATE-MS in: its count, once the writer is joined and its byte read.
: POLL-LATE ( fd fd n -- n )
   {: r:fd w:fd ms:n :}
   w FD>N LATE-FD !
   ['] WRITE-LATE LATE-WRITER TASK:ACTIVATE
   r ms POLL-FOR {: count:n :}
   LATE-WRITER TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF throw ENDOF
   ;MATCH
   r SMALL 1 TAKE READ-EXACT OUTCOME FULL-MARK T=
   count ;

\ A window past MAX-POLL-MS, 2^32 ms, which Darwin's poll(2) int reads as 0,
\ and TIME:FOREVER wait for a byte written later. A window of 0 or less checks
\ once: an empty pipe answers 0, one holding a byte 1.
: POLL-WINDOWS ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r w OS-FILE:MAX-POLL-MS 1+ 2 * POLL-LATE 1 T=
   r w TIME:FOREVER MS>N POLL-LATE 1 T=
   r -1 POLL-FOR 0 T=
   r 0 POLL-FOR 0 T=
   w FD>N s" x" write 1 T=
   r -1 POLL-FOR 1 T=
   r 0 POLL-FOR 1 T=
   w FD>N close
   r FD>N close ;

\ The copy reads the same pipe after the original end closes.
: DUPLICATE-READS ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD:DUPLICATE {: d:fd :}
   r FD>N close
   w s" xy" WRITE-FULL
   d SMALL 2 TAKE READ-EXACT OUTCOME FULL-MARK T=
   SMALL $ STR:DATA 2 >str s" xy" T$=
   w FD>N close
   d FD>N close ;

\ Restoring the saved copy closes the pipe's last write end; a copy left open
\ fails the check for end of file instead of hanging the read.
: REDIRECTED ( fd [ fd -- ] -- )
   {: s:fd move :}
   s FD:DUPLICATE {: saved:fd :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   [: w move execute  s move execute  w FD>N close  s s" out" WRITE-FULL ;]
   [: saved move execute  saved FD>N close ;] finally
   r SMALL 3 TAKE READ-EXACT OUTCOME FULL-MARK T=
   SMALL $ STR:DATA 3 >str s" out" T$=
   r 0 FD:READABLE-WITHIN {: ended:bool :}
   ended TTRUE
   ended if r SMALL 1 TAKE READ-EXACT OUTCOME 0 T= then
   r FD>N close ;

: STDOUT-MOVED ( -- ) FD:STDOUT [: FD:STDOUT! ;] REDIRECTED ;

: STDERR-MOVED ( -- ) FD:STDERR [: FD:STDERR! ;] REDIRECTED ;

\ PEER writes PAYLOAD bytes and closes its end. One raw read comes back short -
\ the premise - and READ-EXACT fills the rest across many more short reads; the
\ end of file then lands on the boundary.
: EXACT-OVER-SHORT-READS ( -- )
   0 DST @ FILL
   FD:PIPE-PAIR {: r:fd w:fd :}
   w FD:FD-NOSIGPIPE!
   w [: WRITER ;] PEER-START
   r FD>N DST @ OS-FILE:READ {: got:n :}
   got 0 > TTRUE
   got PAYLOAD < TTRUE
   r DST @ got SKIP READ-EXACT OUTCOME FULL-MARK T=
   DST @ PATTERN? TTRUE
   r SMALL READ-EXACT OUTCOME 0 T=
   r FD>N close
   PEER-JOIN 0 T= ;

\ Windows' engine builds in no profiler.
HB-TARGET-WINDOWS? 0= [if]
\ A reader that takes one byte, which the writer's first bytes bring, leaves the
\ writer blocked for 200 ms, then drains the pipe.
: DRAINER ( -- PROCESS:request )
   s" /bin/sh" PROCESS:NEW
   s" -c" PROCESS:ARG
   s" exec >/dev/null; dd bs=1 count=1 2>/dev/null; sleep 0.2; exec cat"
   PROCESS:ARG ;

\ The premise of WRITE-FULL's case: with the storm landing on a write blocked by
\ a full pipe, one raw write of PAYLOAD comes back short.
: SHORT-WRITE-PREMISE ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   DRAINER r SPAWN-READER {: pid:pid :}
   w FD:FD-NOSIGPIPE!
   STORM-LIMIT prof-on
   w FD>N SRC @ $ write {: wrote:n :}
   prof-off
   w FD>N close
   pid REAP-READER {: oc :}
   wrote 0 > TTRUE
   wrote PAYLOAD < TTRUE
   s" storm reader" s" " s" " oc 0 T-ENDING-EXITED= ;

\ Runs the body with standard output on fd's file, then puts the old one back.
: WITH-STDOUT ( fd [ -- ] -- )
   {: f:fd body :}
   FD:STDOUT FD:DUPLICATE {: saved:fd :}
   [: f FD:STDOUT!  body execute ;]
   [: saved FD:STDOUT!  saved FD>N close ;] finally ;

: PRINT-SRC ( -- )
   ERR-FD @ >FD [: SRC @ $ type ;] WITH-STDOUT ;

\ The same storm and a reader that holds back as long: the write of SRC to
\ ERR-FD meets the short writes the premise proved, and the reader gets every
\ byte in order, then the end of file.
: WHOLE-UNDER-STORM ( [ -- ] -- )
   {: put :}
   FD:PIPE-PAIR {: r:fd w:fd :}
   s" slow-reader" FIXTURE r SPAWN-READER {: pid:pid :}
   w FD:FD-NOSIGPIPE!
   w FD>N ERR-FD !
   STORM-LIMIT prof-on
   put catch {: code:n :}
   prof-off
   w FD>N close
   pid REAP-READER {: oc :}
   code 0<> if code throw then
   s" storm reader" s" " s" " oc 0 T-ENDING-EXITED= ;

: FULL-WRITE-UNDER-STORM ( -- )
   [: FULL-WRITE ;] WHOLE-UNDER-STORM ;

: PRINT-UNDER-STORM ( -- )
   [: PRINT-SRC ;] WHOLE-UNDER-STORM ;

: PRINT-HELD ( [ -- ] -- )
   FS:CAUSE-CLEAR
   catch PRINT-CODE !
   FS:ERRNO PRINT-CAUSE ! ;

\ Judged once standard output is back: a failed assertion prints.
: PRINT-NO-READER ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N close
   w [: FD:STDOUT [: [: s" lost" type ;] PRINT-HELD ;] WITH-NOSIGPIPE ;] WITH-STDOUT
   PRINT-CODE @ E-FS-IO T=
   PRINT-CAUSE @ EPIPE T=
   w FD>N close ;

: PRINT-LINES$ ( -- str ) s" test/fixtures/print-lines.f" ;

\ A child started with no standard output prints nothing into its own file.
: PRINT-CLOSED ( -- )
   s" fd-test" FS:MKTEMP {: path:str made:fd :}
   made FD>N close
   s" print-beside" FIXTURE path PROCESS:ARG
   1 >FD PROCESS:CLOSED
   PROCESS:SPAWN PROCESS:WAIT PROCESS:STATUS>ENDING {: oc :}
   s" print-beside" s" " s" " oc 0 T-ENDING-EXITED=
   path SMALL $ dup STR:DATA swap STR:LEN FS:READ-ALL {: len:n :}
   SMALL $ STR:DATA len >str s" kept" T$=
   path FS:REMOVE-FILE ;

: FULL-RUN ( CMD:command -- CMD:command )
   s" --load" CMD:ARG+  PRINT-LINES$ CMD:ARG+
   1 >FD ERR-FD @ >FD CMD:FD+
   ENGINE-CANDIDATE:PATH$ TIME:FOREVER EXIT-STATUS:UNCAUGHT T-RUN-EXITED=
   CMD:ERR$ s" error[E-FS-IO]: " STR:CONTAINS? TTRUE ;

\ Runs the body with ERR-FD /dev/full, which only Linux has and whose every
\ write is ENOSPC.
: WITH-FULL ( [ -- ] -- )
   {: body :}
   HB-TARGET-LINUX? 0= if exit then
   S\" /dev/full\z" STR:DATA O-WRONLY 0 open ERR-FD !
   ERR-FD @ 0 >= TTRUE
   body execute
   ERR-FD @ close ;

: PRINT-FULL ( -- )
   [: [: FULL-RUN ;] CMD:WITH-COMMAND ;] WITH-FULL ;

\ prof-off takes the lock the report held, so it hangs if the throw kept it.
: REPORT-LOST ( -- )
   ERR-FD @ >FD [: [: prof-json ;] PRINT-HELD ;] WITH-STDOUT
   prof-off
   PRINT-CODE @ E-FS-IO T=
   PRINT-CAUSE @ FS:ENOSPC T= ;

: REPORT-FULL ( -- )
   [: REPORT-LOST ;] WITH-FULL ;

: WRITE-FULL-STATED ( -- )
   [: [: FULL-WRITE ;] E-FS-IO TTHROWSQ
      E-FS-IO REASON:TEXT$ s" No space left on device (errno 28)" T$= ;]
   WITH-FULL ;
[then]
HB-TARGET-WINDOWS? [if]
: SHORT-WRITE-PREMISE ( -- ) ;
: FULL-WRITE-UNDER-STORM ( -- ) ;
: PRINT-UNDER-STORM ( -- ) ;
: PRINT-NO-READER ( -- ) ;
: PRINT-CLOSED ( -- ) ;
: PRINT-FULL ( -- ) ;
: REPORT-FULL ( -- ) ;
: WRITE-FULL-STATED ( -- ) ;
[then]

\ An append descriptor writes the next part at the end RESIZE leaves, once the
\ part written after the kept one is cut away.
: CUT-THEN-APPEND ( -- )
   s" fd-test" FS:MKTEMP {: path:str made:fd :}
   made FD>N close
   path FS:OPEN-APPEND-FD >FD {: f:fd :}
   f s" part-one" WRITE-FULL
   f s" partial" WRITE-FULL
   f 8 RESIZE
   f s" part-two" WRITE-FULL
   f SYNC
   f FD>N close
   path SMALL $ dup STR:DATA swap STR:LEN FS:READ-ALL 16 T=
   SMALL $ s" part-onepart-two" T$=
   path FS:REMOVE-FILE ;

\ CHMOD's bits read back through the descriptor's stat, and a read after SEEK
\ starts at the offset.
: MODE-THEN-SEEK ( -- )
   s" fd-test" FS:MKTEMP {: path:str f:fd :}
   f 292 MODE!                       \ 0444, where mkstemp made 0600, Windows 0666
   f FS:FD-STAT
   FS:STAT-MODE@ $FFF and 292 T=
   f s" 0123456789" WRITE-FULL
   f 4 SEEK
   f SMALL READ-EXACT OUTCOME 6 T=
   SMALL $ STR:DATA 6 >str s" 456789" T$=
   f FD>N close
   path FS:REMOVE-FILE ;

: MTIME-PAST-SECOND ( -- )
   ERR-FD @ >FD 0 1000000000 MTIME! ;

\ MTIME!'s seconds and nanoseconds read back through the descriptor's stat;
\ a nanosecond count of a whole second is rejected before the call.
: MTIME-READ-BACK ( -- )
   s" fd-test" FS:MKTEMP {: path:str f:fd :}
   f 1000000000 123456700 MTIME!
   f FS:FD-STAT
   FS:STAT-MTIME-SEC@ 1000000000 T=
   FS:STAT-MTIME-NS@ 123456700 T=
   f FD>N ERR-FD !
   [: MTIME-PAST-SECOND ;] E-FS-IO TTHROWSQ
   f FD>N close
   path FS:REMOVE-FILE ;

: DIR-SYNC ( -- )
   s" fd-test" FS:MKTEMP-DIR {: path:str :}
   path FS:OPEN-DIR-READ {: d:n :}
   d >FD SYNC
   d FS:CLOSE-FD 0 T=
   path FS:REMOVE-DIR ;

: READ-CLOSED ( -- )
   ERR-FD @ >FD SMALL READ-EXACT OUTCOME drop ;

: SYNC-CLOSED ( -- )
   ERR-FD @ >FD SYNC ;

: NONBLOCK-ERR ( -- )
   ERR-FD @ >FD NONBLOCK! ;

: WRITE-NO-READER ( -- )
   ERR-FD @ >FD s" data" WRITE-FULL ;

: WRITE-NEGATIVE ( -- )
   ERR-FD @ >FD s" x" STR:DATA -1 >str WRITE-FULL ;

: RESIZE-PIPE ( -- )
   ERR-FD @ >FD 0 RESIZE ;

: RESIZE-NEGATIVE ( -- )
   ERR-FD @ >FD -1 RESIZE ;

\ Windows has no fcntl to read a descriptor's flags.
HB-TARGET-WINDOWS? 0= [if]
: CLOSES-ON-EXEC ( fd -- )
   FD>N F-GETFD 0 fcntl FD-CLOEXEC and FD-CLOEXEC T= ;

\ The marks are read, not a child's descriptors: a spawned child closes every
\ one its request does not place, marked or not.
: PIPE-CLOSES-ON-EXEC ( -- )
   FD:PIPE {: r:fd w:fd :}
   w FD:DUPLICATE {: copy:fd :}
   r CLOSES-ON-EXEC
   w CLOSES-ON-EXEC
   copy CLOSES-ON-EXEC
   r FD>N close
   w FD>N close
   copy FD>N close ;
[then]
HB-TARGET-WINDOWS? [if]
: PIPE-CLOSES-ON-EXEC ( -- ) ;
[then]

\ A closed descriptor, a pipe with no reader (SIGPIPE held off, as a server's
\ must be), a resized pipe and a negative length are each rejected by name.
: ERRORS ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N close
   r FD>N ERR-FD !
   [: READ-CLOSED ;] E-FS-IO TTHROWSQ
   [: SYNC-CLOSED ;] E-FS-IO TTHROWSQ
   w FD:FD-NOSIGPIPE!
   w FD>N ERR-FD !
   [: WRITE-NO-READER ;] E-FS-IO TTHROWSQ
   [: WRITE-NEGATIVE ;] E-SPAN-LENGTH TTHROWSQ
   [: RESIZE-PIPE ;] E-FS-IO TTHROWSQ
   [: RESIZE-NEGATIVE ;] E-SPAN-LENGTH TTHROWSQ
   w FD>N close ;

: SEEK-PIPE ( -- )
   ERR-FD @ >FD 0 SEEK ;

: CLOEXEC-ERR ( -- )
   ERR-FD @ >FD FD-CLOEXEC! ;

: NOSIGPIPE-ERR ( -- )
   ERR-FD @ >FD FD-NOSIGPIPE! ;

: HOLD-ERR ( -- )
   ERR-FD @ >FD [: ;] WITH-NOSIGPIPE ;

: DUPLICATE-ERR ( -- )
   ERR-FD @ >FD FD:DUPLICATE FD>N close ;

: STDOUT-ERR ( -- )
   ERR-FD @ >FD FD:STDOUT! ;

: CAUSE-LEFT ( [ -- ] n n -- )
   {: want:n :}
   FS:CAUSE-CLEAR TTHROWSQ
   FS:ERRNO want T= ;

: EBADF-LEFT ( [ -- ] n -- )
   FS:EBADF CAUSE-LEFT ;

\ The E-PROC-OUTPUT words rejected a closed descriptor leave EBADF too;
\ Linux's SIGPIPE hold is process-wide and rejects no descriptor.
: PROC-ERRNO ( -- )
   [: CLOEXEC-ERR ;] E-PROC-OUTPUT EBADF-LEFT
   [: DUPLICATE-ERR ;] E-PROC-OUTPUT EBADF-LEFT
   [: STDOUT-ERR ;] E-PROC-OUTPUT EBADF-LEFT
   HB-TARGET-MACOS? 0= if exit then
   [: NOSIGPIPE-ERR ;] E-PROC-OUTPUT EBADF-LEFT
   [: HOLD-ERR ;] E-PROC-OUTPUT EBADF-LEFT ;

: MODE-CLOSED ( -- )
   ERR-FD @ >FD 416 MODE! ;

\ A rejected seek on a pipe, and a rejected mode change or flags read on a
\ closed descriptor, leave the call's errno in FS:ERRNO.
: ERRNO-LEFT ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N ERR-FD !
   FS:CAUSE-CLEAR
   [: SEEK-PIPE ;] E-FS-IO TTHROWSQ
   FS:ERRNO ESPIPE T=
   r FD>N close
   w FD>N close
   [: MODE-CLOSED ;] E-FS-IO EBADF-LEFT
   [: NONBLOCK-ERR ;] E-FS-IO EBADF-LEFT
   PROC-ERRNO ;


\ Windows has no fcntl to read a descriptor's SIGPIPE flag.
HB-TARGET-WINDOWS? 0= [if]
\ fd's SIGPIPE flag: macOS keeps one per open file description, Linux none.
: NOSIGPIPE@ ( fd -- n )  FD>N F-GETNOSIGPIPE 0 fcntl ;


: HELD-FLAG ( -- )
   HB-TARGET-MACOS? if ERR-FD @ >FD NOSIGPIPE@ FLAG-IN ! then ;


: HELD-RETURN ( -- )
   ERR-FD @ >FD [: HELD-FLAG ;] WITH-NOSIGPIPE ;


: HELD-NO-READER ( -- )
   ERR-FD @ >FD [: HELD-FLAG WRITE-NO-READER ;] WITH-NOSIGPIPE ;


\ On macOS the flag was set inside the quotation and is clear again after it.
: HELD= ( fd -- )
   {: f:fd :}
   HB-TARGET-MACOS? 0= if exit then
   FLAG-IN @ 1 T=
   f NOSIGPIPE@ 0 T= ;


\ A write to a pipe with no reader inside WITH-NOSIGPIPE is E-FS-IO, not the
\ process's death, and the flag it found goes back on a return and on a throw.
: HELD-WRITE ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N close
   w FD>N ERR-FD !
   HB-TARGET-MACOS? if w NOSIGPIPE@ 0 T= then
   -1 FLAG-IN !
   HELD-RETURN
   w HELD=
   -1 FLAG-IN !
   [: HELD-NO-READER ;] E-FS-IO TTHROWSQ
   w HELD=
   w FD-NOSIGPIPE!
   HELD-RETURN
   HB-TARGET-MACOS? if w NOSIGPIPE@ 1 T= then
   w FD>N close ;
[then]
HB-TARGET-WINDOWS? [if]
: HELD-WRITE ( -- ) ;
[then]


0 constant ALL-MARK
1 constant NONE-MARK
2 constant PART-MARK

: WROTE>N ( FD:wrote -- n )
   MATCH FD:wrote all OF ALL-MARK ENDOF none OF NONE-MARK ENDOF part OF PART-MARK ENDOF ;MATCH ;


: TRY-NO-READER ( -- )
   ERR-FD @ >FD s" data" TRY-WRITE-FULL WROTE>N WROTE-IN ! ;


\ TRY-WRITE-FULL answers `all` on an ordinary write, `part` once a full
\ non-blocking pipe rejects after taking bytes, and `none` once the reader is gone.
: FULL-WRITE-OUTCOMES ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   w s" abc" TRY-WRITE-FULL WROTE>N ALL-MARK T=
   r SMALL 3 TAKE READ-EXACT OUTCOME FULL-MARK T=
   SMALL $ STR:DATA 3 >str s" abc" T$=
   w NONBLOCK!
   w SRC @ $ TRY-WRITE-FULL WROTE>N PART-MARK T=
   r 0 >MS PROCESS:POLL-IN COUNT>N 1 T=
   r FD>N close
   w FD>N ERR-FD !
   -1 WROTE-IN !
   w [: TRY-NO-READER ;] WITH-NOSIGPIPE
   WROTE-IN @ NONE-MARK T=
   w FD>N close ;


\ Windows has no kqueue and no fcntl.
HB-TARGET-WINDOWS? 0= [if]
\ XNU stores the flags before a kqueue rejects FIONBIO, so the rejected mark
\ must put them back, and it leaves the rejection's errno in FS:ERRNO.
: REJECTED-MARK ( -- )
   HB-TARGET-MACOS? 0= if exit then
   KQUEUE-CALL {: kq:n :}
   kq >FD FD-FLAGS {: before:n :}
   kq ERR-FD !
   FS:CAUSE-CLEAR
   [: NONBLOCK-ERR ;] E-FS-IO TTHROWSQ
   FS:ERRNO 0<> TTRUE
   kq >FD FD-FLAGS before T=
   kq close ;
[then]
HB-TARGET-WINDOWS? [if]
: REJECTED-MARK ( -- ) ;
[then]

\ Windows has no descriptor limit to starve.
HB-TARGET-WINDOWS? 0= [if]
\ Duplicates stdin until the limit rejects one: true when it did.
: FILL ( -- bool )
   0 FILLED !
   begin
      FILLED @ SOFT-LIMIT < while
      0 F-DUPFD 0 fcntl {: fd:n :}
      fd 0 < if true exit then
      fd FILLED @ FILLER !
      1 FILLED +!
   repeat
   false ;

: CLOSE-FILLERS ( -- )
   begin FILLED @ 0 > while
      -1 FILLED +!
      FILLED @ FILLER @ close
   repeat ;

: PAIR-STARVED ( -- )
   FD:PIPE-PAIR FD>N close FD>N close ;

: PIPE-STARVED ( -- )
   FD:PIPE FD>N close FD>N close ;

\ With the descriptor table full, PIPE-PAIR and PIPE are rejected with EMFILE
\ in FS:ERRNO.
: PIPES-STARVED ( -- )
   FD-LIMIT:SOFT {: saved:n :}
   SOFT-LIMIT FD-LIMIT:SOFT!
   FILL TTRUE
   [: PAIR-STARVED ;] E-PROC-OUTPUT FS:EMFILE CAUSE-LEFT
   [: PIPE-STARVED ;] E-FS-IO FS:EMFILE CAUSE-LEFT
   CLOSE-FILLERS
   saved FD-LIMIT:SOFT! ;
[then]
HB-TARGET-WINDOWS? [if]
: PIPES-STARVED ( -- ) ;
[then]

\ A suite run's standard descriptors are no terminal, so the terminal is a
\ pty's slave, or on Windows the console hb.exe gets unless started detached.
HB-TARGET-WINDOWS? 0= [if]
create PTY-SLAVE PTY:SLAVE-PATH-CAP allot

: A-TERMINAL ( -- )
   PTY-SLAVE PTY:SLAVE-PATH-CAP PTY:OPEN drop {: m:PTY:master :}
   PTY-SLAVE PTY:PTY-OPEN-FLAGS 0 open {: s:n :}
   s 0 >= TTRUE
   s >FD TERMINAL? TTRUE
   s close
   m PTY:CLOSE ;
[then]
HB-TARGET-WINDOWS? [if]
: A-TERMINAL ( -- )
   s" \\.\CONOUT$" FS:>PATHZ FS:O-RDWR 0 OS-FILE:OPEN {: h:n :}
   h 0 >= TTRUE
   h >FD TERMINAL? TTRUE
   h OS-FILE:CLOSE ;
[then]

: TERMINALS ( -- )
   A-TERMINAL
   FD:PIPE-PAIR {: r:fd w:fd :}
   r TERMINAL? TFALSE
   r FD>N close
   w FD>N close
   OS-FILE:NULL-PATH STR:DATA FS:O-RDWR 0 OS-FILE:OPEN {: d:n :}
   d 0 >= TTRUE
   d >FD TERMINAL? TFALSE
   d OS-FILE:CLOSE
   s" fd-test" FS:MKTEMP {: path:str f:fd :}
   f TERMINAL? TFALSE
   f FD>N close
   path FS:REMOVE-FILE ;

: MAIN ( -- )
   T-RESET
   PAYLOAD BYTES-ALLOC-LEN ALLOC-SPAN SRC !
   PAYLOAD BYTES-ALLOC-LEN ALLOC-SPAN DST !
   SRC @ PATTERN!
   EMPTY-REQUEST
   EOF-INSIDE
   READABLE-WAIT
   POLL-WINDOWS
   DUPLICATE-READS
   STDOUT-MOVED
   STDERR-MOVED
   PIPE-CLOSES-ON-EXEC
   EXACT-OVER-SHORT-READS
   SHORT-WRITE-PREMISE
   FULL-WRITE-UNDER-STORM
   PRINT-UNDER-STORM
   PRINT-NO-READER
   PRINT-CLOSED
   PRINT-FULL
   REPORT-FULL
   WRITE-FULL-STATED
   BOUNDED-EDGES
   NONBLOCK-WRITE
   BOUNDED-SUCCESS
   BOUNDED-TIMEOUT
   BOUNDED-BROKEN
   BOUNDED-READY
   0 BOUNDED-LATE-ROOM
   -1 BOUNDED-LATE-ROOM
   CUT-THEN-APPEND
   DIR-SYNC
   MODE-THEN-SEEK
   MTIME-READ-BACK
   ERRORS
   ERRNO-LEFT
   PIPES-STARVED
   HELD-WRITE
   FULL-WRITE-OUTCOMES
   REJECTED-MARK
   TERMINALS
   SRC @ FREE-SPAN
   DST @ FREE-SPAN
   T-REPORT
   s" fd-test: ok" type cr ;

MAIN

;using
;using
;using
;using
;package
