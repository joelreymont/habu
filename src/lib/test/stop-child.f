\ stop-child.f - a test's child that answers SIGTERM through PROCESS:STOP:
\ START runs the argv the caller built with PROC-ARGV+ on the candidate
\ engine, captured, and reads its `ready`; SEND sends SIGTERM and waits
\ BOUND-MS for its ending, SEND-ENDS waits up to HANG-MS; END reaps it whatever
\ the ending; SHOW prints its capture for a failed case.
\ STORAGE CLASS. PROCESS-WIDE: static buffers and the argv and environment
\ tables a spawn stages; TASK-LOCAL: PROCESS's capture. One child at a time,
\ started, sent, shown and ended on one task.
require src/lib/span.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/process-env.f
require src/lib/engine-candidate.f
require src/lib/signal.f
require src/lib/time.f
require src/lib/test/assert.f

package TEST-STOP-CHILD

5 constant READY-U                       \ the child's `ready`
READY-U BUFFER: READY-BUF
4096 constant SHOW-CAP
SHOW-CAP BUFFER: SHOW-BUF

\ What the child wrote on the capture descriptor so far.
: SHOW-FD ( n -- ) {: fd:n :}
   fd >FD 0 >MS PROCESS:POLL-IN COUNT>N 1 <> if exit then
   fd SHOW-BUF SHOW-CAP SPAN:MAKE read {: got:n :}
   got 0 > if SHOW-BUF got >str type then ;

\ The child's one variable, the parent's LD_LIBRARY_PATH when it is set: a
\ host may keep a library the child loads (libcurl-impersonate) only there.
: LOADER-PATH ( -- )
   PROC-ENV-RESET
   s" LD_LIBRARY_PATH" GETENV {: path:str set:bool :}
   set if s" LD_LIBRARY_PATH" path PROC-ENV-SET then ;

\ SIGTERM to the parked child, asserted sent.
: TERM-SENT ( -- )
   PROCESS:PID @ >PID SIGNAL:SIGTERM PROCESS:KILL-RAW RC>N
   s" SIGTERM reaches the child" T-LABEL  0 T= ;

public

\ How long SEND watches a child that must not end of SIGTERM: a window for an
\ ending that does not come, which load cannot make come sooner.
1000 constant BOUND-MS

\ A hang deadline, not a speed: a case that asserts how its child ended, not
\ when, waits this long. Its child's shutdown after the checks (an HTTP
\ server's 200 ms linger, the exit) took up to 2.3 s at load 100 to 170; 30 s is
\ far past that and still ends a child that never answers.
30000 constant HANG-MS

: START ( -- )
   LOADER-PATH
   ENGINE-CANDIDATE:PATH$ PROC-ARGV-PREPARE {: pathz:^ argv:^ :}
   PROC-ENV-PREPARE {: envp:^ :}
   TIME:FOREVER PROCESS:CAPTURE-BEGIN
   pathz argv envp PROC-SPAWN-ARGV-ENV-CAPTURE
   PROCESS:OUT-R @ >FD TIME:FOREVER PROCESS:POLL-IN COUNT>N {: ready:n :}
   ready 1 = if PROCESS:OUT-R @ READY-BUF READY-U SPAN:MAKE read else -1 then
   s" the stop child is ready" T-LABEL
   READY-U T= ;

\ SIGTERM to the parked child, and how it ended within BOUND-MS.
: SEND ( -- PROCESS:ending )
   TERM-SENT
   PROCESS:PID @ >PID BOUND-MS >MS PROCESS:WAIT-BOUNDED ;

\ SIGTERM to the parked child, and how it ended, timeout only past HANG-MS.
: SEND-ENDS ( -- PROCESS:ending )
   TERM-SENT
   PROCESS:PID @ >PID HANG-MS >MS PROCESS:WAIT-BOUNDED ;

\ The child, still running past the bound, killed by its pid and reaped.
: END ( PROCESS:ending -- )
   MATCH PROCESS:ending
      exited OF drop ENDOF
      signaled OF drop ENDOF
      timeout OF
         PROCESS:PID @ >PID PROCESS:SIGKILL PROCESS:KILL-RAW drop
         PROCESS:PID @ >PID PROCESS:WAIT drop
      ENDOF
   ;MATCH
   PROCESS:CLOSE-ALL-CAPTURE-FDS ;

: SIGNAL-OF ( PROCESS:ending -- n )
   MATCH PROCESS:ending
      exited OF drop -1 ENDOF
      signaled OF ENDOF
      timeout OF -1 ENDOF
   ;MATCH ;

: EXIT-OF ( PROCESS:ending -- n )
   MATCH PROCESS:ending
      exited OF ENDOF
      signaled OF drop -1 ENDOF
      timeout OF -1 ENDOF
   ;MATCH ;

: TIMED-OUT? ( PROCESS:ending -- bool )
   MATCH PROCESS:ending
      exited OF drop false ENDOF
      signaled OF drop false ENDOF
      timeout OF true ENDOF
   ;MATCH ;

\ A failed case shows what the child wrote.
: SHOW ( bool -- )
   if exit then
   PROCESS:OUT-R @ SHOW-FD  PROCESS:ERR-R @ SHOW-FD ;
;package
