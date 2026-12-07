\ process-pty-io-smoke.f - the checked PTY process supervisor
\ (src/lib/process-pty-io.f) through its public PROCESS-PTY:* lifecycle.

require src/core/exit-status.f
require src/lib/process-pty-io.f
require src/lib/process-pty-handle.f
require src/lib/prelude.f
require src/lib/process-fork.f
require src/lib/test/assert.f
require src/lib/test/fd-limit.f
require src/lib/test/wait.f
require src/lib/task.f
require src/lib/fd.f
require src/lib/heap.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/os-process.f
require src/lib/vector.f
require src/habu/profiler.f
require src/lib/adt/result.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/time.f

package PTY-IO-SMOKE

0 constant SIG-PROBE               \ the null signal: probe existence, deliver nothing
3 constant ESRCH#                  \ "no such process" (POSIX, identical Linux/macOS)
40 constant DEPTH                  \ nested targets held live at once
1024 constant FD-SCAN              \ descriptors below this are counted
-7001 constant BODY-THROW          \ a scope body's own throw code, no library's

create WAIT-BYTE 1 allot
$200 constant FDS-CAP              \ room for one `ls /dev/fd` listing
create FDS-BASE FDS-CAP allot      \ the listing with no target alive
create FDS-SEEN FDS-CAP allot      \ the listing while a target is gated
create FDS-ERR FDS-CAP allot
variable FDS-BASE-U
TYPED-VARIABLE SIGNAL-BYTES ^VEC:vector<u8>   \ SIGNAL-OUTPUT's
TYPED-VARIABLE HIGH-BYTES ^VEC:vector<u8>     \ HIGH-FD-CLOSED's
variable TGT-PID
DEPTH TYPED-BUFFER NEST-PIDS n           \ each nested target's pid
variable NEST-LEVEL                      \ nested scopes entered so far
variable ALIVE-R   variable ALIVE-W       \ alive-pipe: child holds write end, closes on exit
variable IN-SCOPE                         \ set by the halted task's body once its target is up
TASK:MIN-STACK TASK:TASK HALTEE

\ A real short-lived executable available on both OSes.
: TRUE-PATH ( -- str )
   s" /usr/bin/true" ;

: SAVE-TGT ( pid -- )
   PID>N TGT-PID ! ;

: CLOSE-OK ( fd -- ) {: f:fd :}
   f FD>N 0 < if exit then
   f FD>N close ;

\ ---- full supervised lifecycle ----------------------------------------------
\ Teardown reaps: the target's pid then answers the null signal with -ESRCH
\ (gone), which the supervisor tells apart from -EPERM.
: LIFECYCLE ( -- )
   TRUE-PATH [:
      PROCESS-PTY:ALIVE? TTRUE
      PROCESS-PTY:LAUNCH
      TIME:FOREVER MS>N PROCESS-PTY:AWAIT TTRUE
      PROCESS-PTY:TARGET SAVE-TGT
   ;] PROCESS-PTY:WITH-TARGET
   TGT-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ ---- nested scopes, each with its own live target ---------------------------
\ DEPTH gated targets are alive at once, each scope inside the last; the
\ outermost scope's end leaves every target reaped and no descriptor open.
: OPEN-FD? ( n -- bool )
   1 0 fcntl 0 >= ;

: CENSUS-STEP ( n n n -- n n ) {: count:n high:n fd:n :}
   fd OPEN-FD? 0= if count high exit then
   count 1+ fd ;

\ The count of open descriptors below FD-SCAN and the highest of them.
: FD-CENSUS ( -- n n )
   0 -1 FD-SCAN 0 ?do i CENSUS-STEP loop ;

: PROBE ( n -- n )
   NEST-PIDS @ SIG-PROBE kill-errno ;

: ALL-LIVE ( -- )
   DEPTH 0 ?do i PROBE 0 T= loop ;

: ALL-REAPED ( -- )
   DEPTH 0 ?do i PROBE ESRCH# negate T= loop ;

defer NEST ( process-pty-handle -- process-pty-handle )

: NEST-STEP ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:ALIVE? TTRUE
   PROCESS-PTY:TARGET PID>N NEST-LEVEL @ NEST-PIDS !
   1 NEST-LEVEL +!
   NEST-LEVEL @ DEPTH < if
      TRUE-PATH [: NEST ;] PROCESS-PTY:WITH-TARGET exit
   then
   ALL-LIVE ;

: NESTED ( -- )
   ['] NEST-STEP is NEST
   FD-CENSUS {: open:n high:n :}
   0 NEST-LEVEL !
   TRUE-PATH [: NEST ;] PROCESS-PTY:WITH-TARGET
   s" every nested scope ran" T-LABEL
   NEST-LEVEL @ DEPTH T=
   ALL-REAPED
   s" the scopes leave no descriptor open" T-LABEL
   FD-CENSUS high T= open T= ;

\ ---- a throwing body ---------------------------------------------------------
\ The body throws with its target still gated, before LAUNCH. The scope passes
\ the throw on, and by then has reaped the target.
: THROW-BODY ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET SAVE-TGT
   BODY-THROW throw ;

: THROWN ( -- )
   [: TRUE-PATH [: THROW-BODY ;] PROCESS-PTY:WITH-TARGET ;] BODY-THROW TTHROWSQ
   TGT-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ ---- a task halted inside the scope ----------------------------------------
\ TASK:KILL halts the task parked at TASK:PAUSE with its target still gated;
\ the unwind runs the scope's cleanup, which must reap the target.
: PARK-BODY ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET SAVE-TGT
   1 IN-SCOPE atomic!
   begin TASK:PAUSE again ;

: PARKED ( -- )
   TRUE-PATH [: PARK-BODY ;] PROCESS-PTY:WITH-TARGET ;

: HALTED ( -- )
   0 IN-SCOPE atomic!
   ['] PARKED HALTEE TASK:ACTIVATE
   [: IN-SCOPE atomic@ 0<> HALTEE TASK:DONE? or ;] TEST-WAIT:POLL
   HALTEE TASK:KILL
   HALTEE TASK:THROW@ 0 T=
   TGT-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ ---- static double-teardown rejection ---------------------------------------
\ The handle and teardown tokens are linear (noncopyable); duplicating either is a
\ checker rejection, so a second teardown of the same token cannot be written.
: STATIC ( -- )
   s" PIS-DUP-HANDLE ( process-pty-handle -- process-pty-handle process-pty-handle ) dup"
   CHECK-QUIET-CANDIDATE! 0 T=
   s" PIS-DUP-TEARDOWN ( process-pty-teardown -- process-pty-teardown process-pty-teardown ) dup"
   CHECK-QUIET-CANDIDATE! 0 T= ;

\ ---- OS-divergent watch-open-on-dead (the reason spawn gates) ---------------
\ Opening a lifetime watch on an exited process diverges by backend, so the
\ supervisor opens it while the target is still gated and alive.
: DEAD-CHILD ( -- )
   ALIVE-R @ >FD CLOSE-OK             \ child drops the read end; holds only the write end
   s" " EXIT-STATUS:SUCCESS die ;      \ exit closes the write end -> parent read EOFs

: FORK-DEAD ( -- pid )
   PROC-FORK:CHECKED dup PID>N 0= if drop DEAD-CHILD then ;

: DEAD-WATCH ( -- )
   FD:PIPE-PAIR ALIVE-W ! ALIVE-R !
   FORK-DEAD {: cpid:pid :}
   ALIVE-W @ >FD CLOSE-OK
   ALIVE-R @ >FD FD>N WAIT-BYTE 1 SPAN:MAKE read 0 T=       \ block until the child has exited (EOF)
   ALIVE-R @ >FD CLOSE-OK
   cpid PID>N proc-watch-open {: wfd:n :}
   HB-TARGET-LINUX? if
      wfd 0 >= TTRUE                               \ Linux pidfd_open opens on the surviving zombie
      wfd 0 >= if wfd close then
   else
      wfd 0 < TTRUE                                \ macOS kqueue cannot register on the exited process
   then
   cpid PROCESS:WAIT drop ;                           \ reap the zombie

\ A gated target stays alive beyond the 100 ms deadline. A 1 kHz profiler storms
\ the process while its watch waits in its task's AIO queue; the wait must
\ neither throw nor shorten, and one each tick renewed never ends.
: SIGNAL-WATCH-BODY ( process-pty-handle -- process-pty-handle )
   1000 prof-rate 0 prof-on
   mono-ns {: started:n :}
   100 PROCESS-PTY:AWAIT {: ready:bool :}
   mono-ns started - {: elapsed:n :}
   prof-off
   ready TFALSE
   elapsed 90000000 >= TTRUE ;

: SIGNAL-WATCH ( -- )
   PROC-ARGV-RESET
   TRUE-PATH [: SIGNAL-WATCH-BODY ;] PROCESS-PTY:WITH-TARGET ;

\ Drive the same storm through the terminal's data descriptor, first a quiet
\ deadline while the target is still gated, so nothing can arrive in it, then
\ real bytes once it is launched. No input is written to echo back.
: SIGNAL-OUTPUT-BODY ( process-pty-handle -- process-pty-handle )
   1000 prof-rate 0 prof-on
   mono-ns {: started:n :}
   SIGNAL-BYTES @ 64 100 PROCESS-PTY:AWAIT-BYTES {: quiet:n :}
   mono-ns started - {: elapsed:n :}
   PROCESS-PTY:LAUNCH
   \ An endless window: POLL waits through signals.
   SIGNAL-BYTES @ 64 TIME:FOREVER MS>N PROCESS-PTY:AWAIT-BYTES drop
   prof-off
   quiet 0 T=
   elapsed 90000000 >= TTRUE
   SIGNAL-BYTES @ VEC:BYTES s" habu-pty-eintr" T$= ;

: SIGNAL-OUTPUT ( -- )
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s" sleep 0.3; printf %s habu-pty-eintr" PROC-ARGV+
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SIGNAL-BYTES !
   s" /bin/sh" [: SIGNAL-OUTPUT-BODY ;] PROCESS-PTY:WITH-TTY-TARGET
   SIGNAL-BYTES @ VEC:DELETE ;

\ ---- no other spawn inherits the target's descriptors -------------------------
\ `ls /dev/fd` lists its open descriptors, its own directory's among them. While
\ a target is gated, its listing is compared with a baseline listing taken with
\ no target alive: any pipe or terminal end the scope opened and the probe
\ inherited would be an extra entry.
: OPEN-FDS ( ^u8 -- n ) {: buf:^ :}
   PROC-ARGV-RESET
   s" /dev/fd" PROC-ARGV+
   s" /bin/ls" buf FDS-CAP >LEN FDS-ERR FDS-CAP >LEN
   TIME:FOREVER RUN-ARGV-CAPTURE
   MATCH result
      ok OF PCAP-CAPTURED:UNMAKE drop LEN>N ENDOF
      err OF PCAP-FAILED:UNMAKE {: outu:len erru:len rc:rc :}
         s" ls /dev/fd exits cleanly" T-LABEL
         rc RC>N 0 T=
         outu LEN>N
      ENDOF
   ;MATCH ;

: NO-LEAK-BODY ( process-pty-handle -- process-pty-handle )
   FDS-SEEN OPEN-FDS {: n:n :}
   s" a spawn beside a gated target inherits none of its descriptors" T-LABEL
   FDS-SEEN n >str FDS-BASE FDS-BASE-U @ >str T$= ;

: NO-LEAK ( -- )
   FDS-BASE OPEN-FDS FDS-BASE-U !
   TRUE-PATH [: NO-LEAK-BODY ;] PROCESS-PTY:WITH-TARGET
   TRUE-PATH [: NO-LEAK-BODY ;] PROCESS-PTY:WITH-TTY-TARGET ;

\ ---- a high descriptor without close-on-exec does not reach the target -------
\ dup2 leaves close-on-exec off, so only the target child's own close keeps
\ descriptor 1500 out of the target's `ls /dev/fd` listing.
1500 constant HIGH-FD

: HIGH-FD-BODY ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:LAUNCH
   begin HIGH-BYTES @ 64 TIME:FOREVER MS>N PROCESS-PTY:AWAIT-BYTES 0 < until ;

: HIGH-FD-CLOSED ( -- )
   s" dup2 copies standard output to descriptor 1500" T-LABEL
   1 HIGH-FD dup2 HIGH-FD T=
   PROC-ARGV-RESET
   s" /dev/fd" PROC-ARGV+
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW HIGH-BYTES !
   s" /bin/ls" [: HIGH-FD-BODY ;] PROCESS-PTY:WITH-TARGET
   HIGH-FD close
   s" ls /dev/fd lists the target's descriptors" T-LABEL
   HIGH-BYTES @ VEC:BYTES s" 0" STR:STARTS-WITH? TTRUE
   s" the target does not inherit descriptor 1500" T-LABEL
   HIGH-BYTES @ VEC:BYTES s" 1500" STR:CONTAINS? TFALSE
   HIGH-BYTES @ VEC:DELETE ;

\ ---- a target whose exec fails in its child ---------------------------------
\ The child of an empty path exits after LAUNCH without unwinding into the
\ test: no copy of it writes output, stops the outer target or returns.
TYPED-VARIABLE EMPTY-BYTES ^VEC:vector<u8>
variable OUTER-PID   variable INNER-PID

: EMPTY-INNER ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET PID>N INNER-PID !
   PROCESS-PTY:LAUNCH
   begin EMPTY-BYTES @ 64 TIME:FOREVER MS>N PROCESS-PTY:AWAIT-BYTES 0 < until ;

: EMPTY-OUTER ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET PID>N OUTER-PID !
   [: s" " [: EMPTY-INNER ;] PROCESS-PTY:WITH-TARGET ;] catch 0 T=
   s" the outer target outlives the inner scope" T-LABEL
   OUTER-PID @ SIG-PROBE kill-errno 0 T=
   0 PROCESS-PTY:AWAIT TFALSE ;

: EMPTY-PATH ( -- )
   PROC-ARGV-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW EMPTY-BYTES !
   TRUE-PATH [: EMPTY-OUTER ;] PROCESS-PTY:WITH-TARGET
   s" the failed exec's child wrote nothing" T-LABEL
   EMPTY-BYTES @ VEC:COUNT 0 T=
   EMPTY-BYTES @ VEC:DELETE
   OUTER-PID @ SIG-PROBE kill-errno ESRCH# negate T=
   INNER-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ ---- a body that hands back another scope's handle --------------------------
\ The inner body returns the outer handle: the inner scope rejects it, and
\ both scopes still retire their own targets and descriptors.
: SWAP-INNER ( process-pty-handle process-pty-handle --
      process-pty-handle process-pty-handle )
   PROCESS-PTY:TARGET PID>N INNER-PID !
   swap ;

: SWAP-OUTER ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET PID>N OUTER-PID !
   TRUE-PATH [: SWAP-INNER ;] PROCESS-PTY:WITH-TARGET ;

: FOREIGN-HANDLE ( -- )
   FD-CENSUS {: open:n high:n :}
   [: TRUE-PATH [: SWAP-OUTER ;] PROCESS-PTY:WITH-TARGET ;]
   E-PROC-PTY-HANDLE TTHROWSQ
   OUTER-PID @ SIG-PROBE kill-errno ESRCH# negate T=
   INNER-PID @ SIG-PROBE kill-errno ESRCH# negate T=
   s" the rejected scopes leave no descriptor open" T-LABEL
   FD-CENSUS high T= open T= ;

\ ---- a spawn whose build throws ----------------------------------------------
\ A limit one above the sixth free descriptor admits the build's pipe ends,
\ not the watch: the spawn throws after the fork; the child dies at its lift.
10 constant ECHILD#                \ "no child processes" (POSIX, identical Linux/macOS)
create WAIT-RAW 1 cells allot
create WAIT-USE OS-PROCESS:USAGE-CAP allot

: KEEP ( process-pty-handle -- process-pty-handle ) ;

: NEXT-FREE ( n -- n )
   begin dup OPEN-FD? while 1+ repeat 1+ ;

: ABOVE-SIX-FREE ( -- n )
   0 6 0 ?do NEXT-FREE loop ;

: FAILED-SPAWN ( -- )
   FD-CENSUS {: open:n high:n :}
   FD-LIMIT:SOFT {: saved:n :}
   ABOVE-SIX-FREE FD-LIMIT:SOFT!
   [: TRUE-PATH [: KEEP ;] PROCESS-PTY:WITH-TARGET ;] catch {: code:n :}
   saved FD-LIMIT:SOFT!
   code E-PROC-OUTPUT T=
   s" the failed spawn left no child" T-LABEL
   -1 WAIT-RAW WAIT-USE OS-PROCESS:TRY-STATUS ECHILD# negate T=
   s" the failed spawn leaves no descriptor open" T-LABEL
   FD-CENSUS high T= open T=
   LIFECYCLE ;

: RUN ( -- )
   T-RESET
   LIFECYCLE
   NESTED
   THROWN
   HALTED
   STATIC
   DEAD-WATCH
   SIGNAL-WATCH
   SIGNAL-OUTPUT
   NO-LEAK
   HIGH-FD-CLOSED
   EMPTY-PATH
   FOREIGN-HANDLE
   FAILED-SPAWN
   T-REPORT
   s" process-pty-io-smoke: ok" type cr ;

RUN

;package
