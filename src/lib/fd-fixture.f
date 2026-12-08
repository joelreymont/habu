\ fd-fixture.f - the Habu processes at the other end of src/lib/fd-test.f's
\ pipes, one case per run, and the words the test shares with them.
\ `slow-reader` reads PAYLOAD bytes of the pattern from stdin as DELIVERED? does
\ and exits 1 unless it got them all, then end of file. `late-writer n` stops
\ until its parent traces it, then writes `late` to stdout with a deadline n ms
\ from then. `print-beside path` writes `kept` to the file at path and prints
\ while it is open. A load with no argument runs no case.
\ Run: bin/hb --load src/lib/fd-fixture.f -- <case>

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/process.f
require src/lib/task.f
require src/lib/time.f
require src/lib/ffi-abi.f

package FD-FIXTURE
private

251 constant PATTERN-MOD          \ prime, so no power-of-two chunk realigns the pattern
200 constant DELAY-MS             \ how long DELIVERED? leaves its writer blocked
1 SPAN-BUFFER: EXTRA

public

$400000 constant PAYLOAD          \ 4 MiB: past any default pipe and Linux's pipe-max-size

: PATTERN! ( SPAN:span<u8> -- )
   SPAN:$ {: s:str :}
   s STR:LEN 0 ?do i PATTERN-MOD mod >U8 s STR:DATA i + c! loop ;

: PATTERN? ( SPAN:span<u8> -- bool )
   SPAN:$ {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ i PATTERN-MOD mod <> if false unloop exit then loop
   true ;

private

: FULL? ( FD:fill -- bool )
   MATCH FD:fill
      full OF true ENDOF
      eof OF drop false ENDOF
   ;MATCH ;

\ The first bytes show the writer is about to block on a full pipe.
: HOLD-BACK ( fd -- )
   TIME:FOREVER PROCESS:POLL-IN-OR-TIMEOUT drop
   DELAY-MS >MS TASK:SLEEP ;

public

\ Holds back, then whether the pipe gives the span's length of the pattern and
\ ends there.
: DELIVERED? ( fd SPAN:span<u8> -- bool )
   {: r:fd dst :}
   r HOLD-BACK
   r dst FD:READ-EXACT FULL? 0= if false exit then
   dst PATTERN? 0= if false exit then
   r EXTRA FD:READ-EXACT FULL? 0= ;

private

: USAGE ( -- )
   s" fd-fixture: unknown case" EXIT-STATUS:USAGE die ;

: SLOW-READER ( -- )
   PAYLOAD MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: dst :}
   FD:STDIN dst DELIVERED? if exit then
   s" fd-fixture: stdin is not the pattern" EXIT-STATUS:FAILURE die ;

HB-TARGET-LINUX? [if]
PROCESS-SYMBOLS
FUNCTION: PTRACE-CALL ptrace ( n n n n -- n )
   1 VARIADIC
;FUNCTION
0 constant TRACE-ME               \ PTRACE_TRACEME
19 constant SIGSTOP

public

: TRACE ( n pid n n -- )
   {: request:n p:pid addr:n data:n :}
   request p PID>N addr data PTRACE-CALL 0 < if E-PROC-WAIT throw then ;

private

\ Stops this process here, traced by its parent.
: TRACED ( -- )
   TRACE-ME 0 >PID 0 0 TRACE
   getpid >PID SIGSTOP PROCESS:KILL-RAW drop ;

: WRITE-LATE ( n -- )
   {: ms:n :}
   TRACED
   FD:STDOUT s" late" ms >MS TIME:DEADLINE FD:WRITE-FULL-UNTIL ;

: LATE-WRITER ( -- )
   1 SCRIPT-ARGV$ STR:>NUMBER? MATCH option
      none OF USAGE ENDOF
      some OF WRITE-LATE ENDOF
   ;MATCH ;
[then]
HB-TARGET-LINUX? 0= [if]
: LATE-WRITER ( -- ) USAGE ;
[then]

\ The file is the first this process opens and keeps.
: PRINT-BESIDE ( -- )
   1 SCRIPT-ARGV$ FS:OPEN-APPEND-FD >FD {: f:fd :}
   f s" kept" FD:WRITE-FULL
   s" printed" type cr
   f FD>N close ;

: CASE? ( str -- bool )
   0 SCRIPT-ARGV$ STR:= ;

public

: RUN ( -- )
   SCRIPT-ARGC 0= if exit then
   s" slow-reader" CASE? if SLOW-READER exit then
   s" print-beside" CASE? if PRINT-BESIDE exit then
   s" late-writer" CASE? if LATE-WRITER else USAGE then ;

;package

FD-FIXTURE:RUN
