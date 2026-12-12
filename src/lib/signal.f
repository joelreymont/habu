\ signal.f - process signals delivered to a program on a self-pipe.
\ No Forth word is async-signal-safe: the handler is the engine's stub, a
\ signal handler on POSIX and a console control handler on Windows, which
\ writes the four-byte signal number to the descriptor the process-wide fd
\ word holds.
\ PROCESS-WIDE: one pipe, one caught set and one armed fd word, owned by the task
\ that ran INIT (NEED-OWNER); the staging span WAIT and TAKE read into is per task.
\ The facility's cells are scratch: a built program starts unarmed and runs INIT.
\
\ THE MACHINE. The facility is OFF (READY 0: no pipe, the fd word 0, both sets
\ empty) or ON (READY 1). Within ON each signal is DEFAULT (no bit), STUBBED
\ (its CAUGHT and STUBBED bits) or IGNORED (its CAUGHT bit only).
\   OFF  INIT      -> ON         the pipe opened, then the fd word armed
\   ON   CATCH n   -> n STUBBED  the STUBBED bit set, then the stub installed
\   ON   IGNORE n  -> n IGNORED  the ignore installed, then the STUBBED bit cleared
\   ON   CATCH-STOPS -> ON       SIGTERM, SIGINT and SIGHUP each STUBBED unless
\                                IGNORED
\   OFF  CATCH-STOPS -> ON       INIT, then as ON CATCH-STOPS
\   ON   RELEASE   -> OFF        defaults back, fd word 0, stubs waited out, pipe
\                                drained and closed: a number written before
\                                DISARM is drained, a later signal reaches its
\                                default, and no stub writes after the close
\   ON   fork      -> child OFF  CHILD-RESET: in-flight count 0, stubs back to
\                                default, fd word 0, pipe closed; ignores kept
\   OFF  fork      -> child OFF  CHILD-RESET: in-flight count 0
\ Any other input is E-SIGNAL-STATE: INIT when ON, every other word when OFF.
\ The stub runs in either state, on any thread, between a +1 and a -1 of the
\ in-flight count. Each transition keeps one invariant: while the stub is a
\ signal's disposition, its STUBBED bit is set and the fd word is nonzero, since
\ a stub that finds either clear passes the signal on: the POSIX stub sends it
\ back to itself, the Windows one declines it and Windows' default runs.

s" src/lib/error.f" required
s" src/lib/process.f" required                \ PROCESS:NO-FD
s" src/lib/fd.f" required                     \ FD:PIPE, the close-on-exec self-pipe, FD:NONBLOCK! and FD:POLLIN
s" src/lib/aio.f" required                    \ the WAIT window's POLL and AWAIT
s" src/lib/task.f" required                   \ TASK:+USER carries the staging span, TASK:SELF-N the owner
require src/lib/time.f                        \ the deadline of a WAIT
require src/lib/os-file.f
require src/lib/fs.f
require src/lib/os-process.f                 \ the host's signal calls
require src/habu/layout.f                 \ package SIGNAL-ABI publishes the two cells
require src/lib/fork-child.f                 \ CHILD-RESET, registered below
require src/lib/at-exit.f                    \ AT-EXIT:RUN-NOW, which DIE-OF runs

package SIGNAL
public

\ What one WAIT window answered: the number of a signal the stub delivered, or
\ that the window closed with nothing on the descriptor.
SUMTYPE signal-result
   VARIANT signal n ;VARIANT
   VARIANT timeout ;VARIANT
;SUMTYPE

\ SIGHUP, SIGINT and SIGTERM carry the same number on both hosts. SIGUSR1,
\ SIGUSR2, SIGSTOP and SIGCONT do not, so they are words with an arm per target:
\ one constant would name another signal on the other host, as Linux's SIGUSR1
\ is macOS's SIGBUS and Linux's SIGSTOP is macOS's SIGCONT.
1 constant SIGHUP
2 constant SIGINT
15 constant SIGTERM

: SIGUSR1 ( -- n )
   HB-TARGET-LINUX? if 10 else 30 then ;

: SIGUSR2 ( -- n )
   HB-TARGET-LINUX? if 12 else 31 then ;

: SIGSTOP ( -- n )
   HB-TARGET-LINUX? if 19 else 17 then ;

: SIGCONT ( -- n )
   HB-TARGET-LINUX? if 18 else 19 then ;

private

4 constant SIGNO-BYTES             \ the width the stub writes, and under PIPE_BUF
1 constant SIG-MIN

\ The range Linux installs; macOS's install rejects 32 to 64, which pass here:
\ E-SIGNAL-INSTALL rather than E-SIGNAL-NUMBER.
64 constant SIG-MAX

\ The two values kept from the main task's region, and the pipe they arm.
\ FD-WORD-A holds a POINTER and is declared as one: a raw `variable` read through
\ `0 ptr-field` is a raw base the pointer rule rejects, and PTR-VARIABLE gives
\ the slot the pointer type outright, for the cost of a bare cell load.
SCRATCH-VARIABLE STUB-A            \ the stub's runtime address
PTR-VARIABLE FD-WORD-A             \ the ADDRESS of the process-wide fd word
SCRATCH-VARIABLE CAUGHT            \ bit (sig-1) per signal RELEASE restores
SCRATCH-VARIABLE READ-FD-CELL
SCRATCH-VARIABLE WRITE-FD-CELL
SCRATCH-VARIABLE OWNER             \ TASK:SELF-N at INIT; read only while READY
SCRATCH-VARIABLE READY             \ 1 from INIT to RELEASE, else 0

\ One staging span per task: WAIT reads the number into its own slot.
8 TASK:+USERS SIGNO-STORAGE u8

: ZERO-BYTES ( ^u8 n -- ) {: a:^ u :}
   0 begin dup u < while
      0 over a + c!
      1+
   repeat drop ;

: SIGNO-BUF ( -- ^u8 )
   0 SIGNO-STORAGE ;

: FD-WORD ( -- ^n )
   FD-WORD-A @ ;

\ Bit (sig-1) per signal CHILD-RESET resets: set before the stub goes in and
\ cleared after it is replaced. A rejected CATCH's reset is rejected too.
: STUBBED ( -- ^n )
   FD-WORD 1 cells + ;

\ The count of stubs running, on any thread.
: FLIGHT ( -- ^n )
   FD-WORD 2 cells + ;

: ARM ( n -- )
   FD-WORD ! ;

: DISARM ( -- )
   0 ARM ;

\ Both cells are read before either is dereferenced: a spawned task, and an
\ engine that bakes no stub, read zero in both.
: KEEP-ABI ( -- )
   SIGNAL-ABI:STUB 0= if E-SIGNAL-ABI throw then
   SIGNAL-ABI:FD NULL-PTR = if E-SIGNAL-ABI throw then
   SIGNAL-ABI:STUB STUB-A !
   SIGNAL-ABI:FD FD-WORD-A ! ;

: SIG-BIT ( n -- n ) {: sig:n :}
   1 sig 1 - lshift ;

: IN-SET? ( n n -- bool ) {: sig:n set:n :}
   sig SIG-BIT set and 0 <> ;

: CAUGHT+ ( n -- ) {: sig:n :}
   sig SIG-BIT CAUGHT @ or CAUGHT ! ;

: STUBBED+ ( n -- ) {: sig:n :}
   sig SIG-BIT STUBBED @ or STUBBED ! ;

: STUBBED- ( n -- ) {: sig:n :}
   sig SIG-BIT invert STUBBED @ and STUBBED ! ;

: SIG-CHECK ( n -- ) {: sig:n :}
   sig SIG-MIN < if E-SIGNAL-NUMBER throw then
   sig SIG-MAX > if E-SIGNAL-NUMBER throw then ;

: NEED-INSTALLED ( n -- )
   0 <> if E-SIGNAL-INSTALL throw then ;

: EACH-IN ( n [ n -- ] -- ) {: set:n q :}
   SIG-MAX 1+ SIG-MIN ?do
      i set IN-SET? if i q execute then
   loop ;

: RESTORE-ALL ( -- )
   CAUGHT @ [: OS-PROCESS:DEFAULT-SIGNAL NEED-INSTALLED ;] EACH-IN
   0 CAUGHT !
   0 STUBBED ! ;

: READ-FD ( -- fd )
   READ-FD-CELL @ >FD ;

: MARK-PIPE ( fd fd -- fd fd )
   over FD:NONBLOCK! dup FD:NONBLOCK! ;

\ Non-blocking ends: a read that lost its bytes to another task is rejected, and
\ so is a write to a full pipe.
: OPEN-PIPE ( -- )
   FD:PIPE {: r:fd w:fd :}
   r w [: MARK-PIPE ;] catch {: code:n :}
   2drop
   code 0<> if r FD>N OS-FILE:CLOSE w FD>N OS-FILE:CLOSE code throw then
   r FD>N READ-FD-CELL !
   w FD>N WRITE-FD-CELL ! ;

: FORGET-FDS ( -- )
   PROCESS:NO-FD READ-FD-CELL !
   PROCESS:NO-FD WRITE-FD-CELL ! ;

\ A forked child keeps the stubs, the three words and both pipe ends, so it
\ would write a stop signal into the parent's pipe and live on through it. Its
\ count can hold a stub another thread was running at the fork, released or not.
\ The stubs go before DISARM: a signal between them would find its bit set and
\ the fd word 0 and send itself back to the stub.
: CHILD-RESET ( -- )
   FD-WORD-A @ NULL-PTR <> if 0 FLIGHT ! then
   READY @ 0= if exit then
   STUBBED @ [: OS-PROCESS:DEFAULT-SIGNAL drop ;] EACH-IN
   0 STUBBED !
   DISARM
   READ-FD-CELL @ OS-FILE:CLOSE
   WRITE-FD-CELL @ OS-FILE:CLOSE
   FORGET-FDS
   0 CAUGHT !
   0 READY ! ;

: REGISTER-RESET ( -- )
   [: CHILD-RESET ;] FORK-CHILD:REGISTER ;
REGISTER-RESET

\ Both ends are closed whatever either close answers, so a rejected close never
\ leaks the other end: E-SIGNAL-CLOSE when either was rejected, else 0.
: CLOSE-PIPE ( n n -- n ) {: r:n w:n :}
   r OS-FILE:CLOSE-ERRNO {: rrc:n :}
   w OS-FILE:CLOSE-ERRNO {: wrc:n :}
   rrc 0 <> wrc 0 <> or if E-SIGNAL-CLOSE else 0 then ;

\ One window of the read end, waited out in the task's own AIO queue: a POLL
\ with ms as its own deadline, and an AWAIT. A signal does not cut the window
\ short, so there is no -EINTR to restart.
\
\ A rejected read is only ever the lost race when POLLIN put the bytes there in
\ the first place, so the answered bits are read and not just counted: a ready
\ answer without POLLIN (POLLHUP, every write end closed) and a rejected POLL
\ (EBADF, the read end closed) would otherwise be re-read against the deadline
\ forever, so both name the poll.
: READABLE-WITHIN? ( ms -- bool ) {: window:ms :}
   READ-FD AIO:READABLE window AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF FD:POLLIN and 0= if E-SIGNAL-POLL throw then true ENDOF
      timed-out OF false ENDOF
      rejected OF drop E-SIGNAL-POLL throw ENDOF
   ;MATCH ;

\ Four bytes is under PIPE_BUF, and a Windows pipe moved only in fours has room
\ in fours, so the number lands whole or not at all: a short read is torn.
\
\ EAGAIN is an empty pipe; under WAIT, the bytes poll saw went to another task.
-1 constant SIGNO-REJECTED

: SIGNO@ ( -- n )
   SIGNO-BUF CELL ZERO-BYTES
   READ-FD FD>N SIGNO-BUF SIGNO-BYTES SPAN:MAKE OS-FILE:READ
   {: got:n :}
   got 0 < if FS:ERRNO OS-FILE:EAGAIN = if SIGNO-REJECTED exit then E-SIGNAL-READ throw then
   got SIGNO-BYTES <> if E-SIGNAL-READ throw then
   SIGNO-BUF cell-view @ ;

\ The last number left on the read end, else n when it holds none.
: DRAIN ( n -- n )
   begin SIGNO@ dup SIGNO-REJECTED <> while nip repeat drop ;

: NEED-READY ( -- )
   READY @ 0= if E-SIGNAL-STATE throw then ;

\ CATCH, IGNORE, IGNORED?, RELEASE and DIE-OF share the host's signal scratch and
\ the caught set, so only INIT's task runs them; FD, PENDING?, WAIT and TAKE, any.
: NEED-OWNER ( -- )
   TASK:SELF-N OWNER @ <> if E-SIGNAL-STATE throw then ;

\ Ends the process as signal n whatever q threw, and throws that on only when
\ the end returns. A bare `catch` after `public : CATCH` is SIGNAL:CATCH.
: END-AFTER ( [ -- ] n -- ) {: q sig:n :}
   q catch {: code:n :}
   sig OS-PROCESS:DEFAULT-SIGNAL drop
   sig OS-PROCESS:END-AS
   code 0<> if code throw then ;

\ RELEASE's end: the last number on the read end (0 for none), the pipe closed
\ and the state OFF; then a drain read's failure is thrown, else a close's.
: CLOSE-DRAINED ( -- n )
   0 [: DRAIN ;] catch {: held:n :}
   held 0<> if drop 0 then {: last:n :}
   READ-FD-CELL @ WRITE-FD-CELL @ {: r:n w:n :}
   FORGET-FDS
   0 READY !
   r w CLOSE-PIPE {: closed:n :}
   held 0<> if held throw then
   closed 0<> if closed throw then
   last ;

public

\ From the MAIN task: the two published cells are read once here and kept.
\ The fd word is armed last, once the pipe it names is whole.
: INIT ( -- )
   READY @ 0<> if E-SIGNAL-STATE throw then
   KEEP-ABI
   OPEN-PIPE
   0 CAUGHT !
   TASK:SELF-N OWNER !
   1 READY !
   WRITE-FD-CELL @ ARM ;

\ Deliver signal n to the descriptor instead of its default disposition. A
\ signal the process was started with blocked is delivered too.
: CATCH ( n -- ) {: sig:n :}
   NEED-READY
   NEED-OWNER
   sig SIG-CHECK
   sig STUBBED+
   sig STUB-A @ OS-PROCESS:CATCH-SIGNAL NEED-INSTALLED
   sig CAUGHT+ ;

\ Discard signal n: the kernel drops it and nothing reaches the descriptor. A
\ later CATCH replaces the ignore, and RELEASE restores the default as it does
\ for a caught signal. Unlike a caught signal, which exec resets to its
\ default, an ignored one stays ignored in a child the process starts.
: IGNORE ( n -- ) {: sig:n :}
   NEED-READY
   NEED-OWNER
   sig SIG-CHECK
   sig OS-PROCESS:IGNORE-SIGNAL NEED-INSTALLED
   sig STUBBED-
   sig CAUGHT+ ;

\ TRUE when signal n is ignored; off Windows an inherited ignore counts, and a
\ CATCH over it undoes it, so a program that honours it asks first.
: IGNORED? ( n -- bool ) {: sig:n :}
   NEED-READY
   NEED-OWNER
   sig SIG-CHECK
   sig OS-PROCESS:SIGNAL-IGNORED? {: got:n :}
   got 0 < if E-SIGNAL-INSTALL throw then
   got 1 = ;

\ The read end, for a program that polls it beside its sockets.
: FD ( -- fd )
   NEED-READY
   READ-FD ;

\ The next delivered signal, or `timeout` at once when none is waiting. This
\ is the read for a program that waits in a loop of its own - FD in its poll
\ set, or a poll that a signal interrupts - and so needs no AIO.
: TAKE ( -- signal-result )
   NEED-READY
   SIGNO@ dup SIGNO-REJECTED = if
      drop SIGNAL-SIGNAL--RESULT:TIMEOUT exit
   then
   SIGNAL-SIGNAL--RESULT:SIGNAL ;

\ Readable now, without consuming: a zero-length window, which the kernel serves
\ inline for a descriptor that is already ready. "Ready" is not "readable": a
\ read end that is gone is the rejection READABLE-WITHIN? names, never a true that
\ would send a caller into the WAIT that names it.
: PENDING? ( -- bool )
   NEED-READY
   0 >MS READABLE-WITHIN? ;

\ The next signal number, or `timeout` once ms has passed; an ms of 0 or less
\ checks once, and TIME:FOREVER waits without end.
: WAIT ( ms -- signal-result )
   {: window:ms :}
   NEED-READY
   window TIME:DEADLINE {: deadline :}
   begin
      deadline TIME:LEFT
      READABLE-WITHIN? 0= if SIGNAL-SIGNAL--RESULT:TIMEOUT exit then
      SIGNO@ dup SIGNO-REJECTED <> if SIGNAL-SIGNAL--RESULT:SIGNAL exit then
      drop
      deadline mono-ns <= if SIGNAL-SIGNAL--RESULT:TIMEOUT exit then
   again ;

\ No stub that may write runs once this returns. The fence orders DISARM before the reads of
\ the count, as the stub's locked add orders its reads after its count.
: AWAIT-STUBS ( -- )
   fence
   begin FLIGHT atomic@ 0<> while TASK:PAUSE repeat ;

\ The last caught signal not yet taken, or 0. A failure before DISARM leaves it ON;
\ after it, RELEASE ends OFF, then throws a drain read's failure, else a close's.
\ A halt waits from DISARM to OFF: served at AWAIT-STUBS' PAUSE it would leave ON
\ disarmed with the pipe open, a state the machine does not list.
: RELEASE ( -- n )
   NEED-READY
   NEED-OWNER
   RESTORE-ALL
   TASK:DEFER-ENTER
   [: DISARM AWAIT-STUBS CLOSE-DRAINED ;] [: TASK:DEFER-LEAVE ;] finally ;

\ SIGTERM, SIGINT and SIGHUP ask a process to stop. Under the default action a
\ program that runs children or makes scratch ends where it stands, and what it
\ started and made outlives it: a spawned child that is not REAPED leads a
\ process group of its own (src/lib/process.f) and runs on under init, and
\ nothing removes the scratch. Such a program calls CATCH-STOPS before it
\ starts either, asks TAKE wherever it waits (a capture and the main thread's
\ CURL and MODEL waits ask through src/lib/process.f's STOP hook), and answers
\ a signal by ending what it started, then DIE-OF, which runs the exit actions
\ and so removes the paths registered for removal (src/lib/fs-mutate.f). The
\ gate root (test/gate-pool.f), the pg harness (test/db/pg-cluster.f) and
\ check.f (tools/check-core.f) answer so.
\
\ CATCH-STOPS leaves a signal the process was started with ignored as it is
\ (IGNORED?).

private

: CATCH-STOP ( n -- ) {: sig:n :}
   sig IGNORED? if exit then
   sig CATCH ;

public

: CATCH-STOPS ( -- )
   READY @ 0= if INIT then
   SIGTERM CATCH-STOP
   SIGINT CATCH-STOP
   SIGHUP CATCH-STOP ;

\ The end of an answer: the exit actions run while the stub still absorbs a
\ second signal, then the process dies OF the signal, as an uncaught one ends it.
: DIE-OF ( str n -- ) {: msg:str sig:n :}
   AT-EXIT:RUN-NOW
   [: RELEASE drop ;] sig END-AFTER
   \ The signal did not end the process here: a shell's status for it.
   msg 128 sig + die ;

;package
