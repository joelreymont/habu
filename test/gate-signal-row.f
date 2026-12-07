\ The suite test/gate-signal-test.f puts under a gate. With no script argument it
\ is the TOP: it reports its pid and runs the LEAF, this file with argument
\ `leaf`. Every spawn makes a process group of its own, the shape of a suite
\ building an engine: two spawns deep and, during the burst, between two spawns.

require src/core/exit-status.f
require src/lib/error.f
require src/lib/string.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/test/fifo.f
require src/lib/fd.f
require src/lib/adt/result.f

package GATE-SIGNAL-ROW

24 constant BURST-N
15 constant BURST-GAP-MS             \ the burst outlasts the test's reaction to the second report

create WRITERS BURST-N cells allot
create REPORT 1 cells allot
create PAUSE-PFD 8 allot
create SINK 64 allot
variable HELPER
variable HOLD                        \ the FIFO's write end

\ Each engine's first act opens the write end of the FIFO GATE_SIGNAL_FIFO names
\ (src/lib/test/fifo.f) and reports its pid there. The leaf maps that end into
\ the helper and every writer; the helper's writer inherits it from the helper.
\ Nothing closes it: the test reads its end of file as "no process under the suite
\ is left".
: OPEN-HOLD ( -- )
   s" GATE_SIGNAL_FIFO" TEST-FIFO:WRITER FD>N HOLD ! ;

: REPORT-PID ( -- )
   getpid REPORT !
   HOLD @ REPORT 1 cells >str write 1 cells <> if
      s" gate-signal-row: report rejected" EXIT-STATUS:IOERR die
   then ;

: PAUSE ( n -- ) {: ms:n :}
   PAUSE-PFD 0 ms poll drop ;

\ The writer lives 20 s: longer than the test waits for it to be ended, and
\ short enough that a run which fails to end it still leaves nothing behind.
: WRITER$ ( -- str )
   s\" mkdir -p \"$TMPDIR/use\" && : > \"$TMPDIR/use/$$\" && exec sleep 20" ;

: START-WRITER ( n -- ) {: i:n :}
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   WRITER$ PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   s" /bin/sh" -1 >FD -1 >FD -1 >FD HOLD @ >FD TEST-FIFO:SPAWN PID>N
   i cells WRITERS + ! ;

\ The helper's writer sends its output to /dev/null, so the pipe the helper
\ writes to reaches its end when the helper has exited: a zombie, since nothing
\ reaps it.
: HELPER$ ( -- str )
   s\" { mkdir -p \"$TMPDIR/use\" && : > \"$TMPDIR/use/$$\" && exec sleep 20; } >/dev/null & exit" ;

: START-HELPER ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD:FD-CLOEXEC!
   w FD:FD-CLOEXEC!
   PROC-ARGV-ENV-RESET
   s" -c" PROC-ARGV+
   HELPER$ PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   s" /bin/sh" -1 >FD w -1 >FD HOLD @ >FD TEST-FIFO:SPAWN PID>N HELPER !
   w FD>N close
   begin r FD>N SINK 64 SPAN:MAKE read dup 0 > while drop repeat
   r FD>N close
   0< if
      s" gate-signal-row: the helper's pipe rejected a read" EXIT-STATUS:IOERR die
   then ;

\ Starts the HELPER, reports its pid and starts BURST-N writers one after
\ another. Each writer is a /bin/sh that makes a file under TMPDIR and becomes
\ `sleep`, so it holds the suite's scratch and outlives everything above it unless
\ something ends it. The helper starts one more writer in the background and
\ exits at once, unreaped: a zombie under the leaf leading the group its writer
\ keeps while init adopts the writer, so the only link from the tree to that
\ writer is its group id, the zombie's pid. That is a suite whose child forked and
\ exited while what it forked holds the suite's capture pipe.
: LEAF ( -- )
   OPEN-HOLD
   START-HELPER
   REPORT-PID
   BURST-N 0 ?do
      i START-WRITER
      BURST-GAP-MS PAUSE
   loop
   BURST-N 0 ?do
      i cells WRITERS + @ >PID PROCESS:WAIT drop
   loop
   HELPER @ >PID PROCESS:WAIT drop ;

: TOP ( -- )
   OPEN-HOLD
   REPORT-PID
   PROC-ARGV-ENV-RESET
   s" --load" PROC-ARGV+
   s" test/gate-signal-row.f" PROC-ARGV+
   s" --" PROC-ARGV+
   s" leaf" PROC-ARGV+
   PROC-ENV-INHERIT-MISSING
   ENGINE-CANDIDATE:PATH$ -1 >FD -1 >FD -1 >FD PROC-RUN-ARGV-ENV-IO-RC
   MATCH result
      ok OF drop ENDOF
      err OF s" gate-signal-row: the leaf failed" swap die ENDOF
   ;MATCH ;

public

: MAIN ( -- )
   SCRIPT-ARGC 0= if TOP exit then
   0 SCRIPT-ARGV$ s" leaf" STR:= if LEAF exit then
   s" gate-signal-row: unknown mode" EXIT-STATUS:USAGE die ;

;package

GATE-SIGNAL-ROW:MAIN
