\ process-pty-io-smoke.f - the checked PTY process supervisor
\ (src/lib/process-pty-io.f) through its public PROCESS-PTY:* lifecycle.

require src/lib/process-pty-io.f
require src/lib/process-pty-handle.f
require src/lib/prelude.f
require src/lib/test/assert.f
require src/lib/test/fd-limit.f
require src/lib/test/wait.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/spawn.f
require src/lib/os-file.f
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

$200 constant FDS-CAP              \ room for one `ls /dev/fd` listing
create FDS-BASE FDS-CAP allot      \ the listing with no target alive
create FDS-SEEN FDS-CAP allot      \ the listing while a target is alive
create FDS-ERR FDS-CAP allot
variable FDS-BASE-U
TYPED-VARIABLE SIGNAL-BYTES ^VEC:vector<u8>   \ SIGNAL-OUTPUT's
TYPED-VARIABLE HIGH-BYTES ^VEC:vector<u8>     \ HIGH-FD-CLOSED's
variable TGT-PID
DEPTH TYPED-BUFFER NEST-PIDS n           \ each nested target's pid
variable NEST-LEVEL                      \ nested scopes entered so far
variable IN-SCOPE                         \ set by the halted task's body once its target is up
TASK:MIN-STACK TASK:TASK HALTEE

\ A real short-lived executable available on both OSes.
: TRUE-PATH ( -- str )
   s" /usr/bin/true" ;

\ Lives until its input ends.
: CAT-PATH ( -- str )
   s" /bin/cat" ;

: SAVE-TGT ( pid -- )
   PID>N TGT-PID ! ;

\ ---- full supervised lifecycle ----------------------------------------------
\ Teardown reaps: the target's pid then answers the null signal with -ESRCH
\ (gone), which the supervisor tells apart from -EPERM.
: LIFECYCLE ( -- )
   CAT-PATH [:
      PROCESS-PTY:ALIVE? TTRUE
      PROCESS-PTY:END-INPUT
      TIME:FOREVER MS>N PROCESS-PTY:AWAIT TTRUE
      PROCESS-PTY:TARGET SAVE-TGT
   ;] PROCESS-PTY:WITH-TARGET
   TGT-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ ---- nested scopes, each with its own live target ---------------------------
\ DEPTH targets are alive at once, each scope inside the last; the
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
      CAT-PATH [: NEST ;] PROCESS-PTY:WITH-TARGET exit
   then
   ALL-LIVE ;

: NESTED ( -- )
   ['] NEST-STEP is NEST
   FD-CENSUS {: open:n high:n :}
   0 NEST-LEVEL !
   CAT-PATH [: NEST ;] PROCESS-PTY:WITH-TARGET
   s" every nested scope ran" T-LABEL
   NEST-LEVEL @ DEPTH T=
   ALL-REAPED
   s" the scopes leave no descriptor open" T-LABEL
   FD-CENSUS high T= open T= ;

\ ---- a throwing body ---------------------------------------------------------
\ The body throws with its target alive. The scope passes the throw on, and by
\ then has reaped the target.
: THROW-BODY ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET SAVE-TGT
   BODY-THROW throw ;

: THROWN ( -- )
   [: CAT-PATH [: THROW-BODY ;] PROCESS-PTY:WITH-TARGET ;] BODY-THROW TTHROWSQ
   TGT-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ ---- a task halted inside the scope ----------------------------------------
\ TASK:KILL halts the task parked at TASK:PAUSE with its target alive;
\ the unwind runs the scope's cleanup, which must reap the target.
: PARK-BODY ( process-pty-handle -- process-pty-handle )
   PROCESS-PTY:TARGET SAVE-TGT
   1 IN-SCOPE atomic!
   begin TASK:PAUSE again ;

: PARKED ( -- )
   CAT-PATH [: PARK-BODY ;] PROCESS-PTY:WITH-TARGET ;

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

\ ---- a target that exits at once is heard -----------------------------------
\ The target may exit before its watch opens.
: EXITS-AT-ONCE ( -- )
   PROC-ARGV-RESET
   s" a target that exits at once is heard" T-LABEL
   TRUE-PATH [:
      TIME:FOREVER MS>N PROCESS-PTY:AWAIT TTRUE
      PROCESS-PTY:TARGET SAVE-TGT
   ;] PROCESS-PTY:WITH-TARGET
   TGT-PID @ SIG-PROBE kill-errno ESRCH# negate T= ;

\ A 1 kHz profiler interrupts the wait on a live target's watch: the wait must
\ not throw or end early, and a tick must not renew it.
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
   CAT-PATH [: SIGNAL-WATCH-BODY ;] PROCESS-PTY:WITH-TARGET ;

\ The same storm on the terminal's data: a quiet deadline while the target waits
\ for a line, then the line's echo and the target's bytes.
: SIGNAL-OUTPUT-BODY ( process-pty-handle -- process-pty-handle )
   1000 prof-rate 0 prof-on
   mono-ns {: started:n :}
   SIGNAL-BYTES @ 64 100 PROCESS-PTY:AWAIT-BYTES {: quiet:n :}
   mono-ns started - {: elapsed:n :}
   s" " PROCESS-PTY:WRITE-LINE
   \ An endless window: POLL waits through signals.
   begin SIGNAL-BYTES @ 64 TIME:FOREVER MS>N PROCESS-PTY:AWAIT-BYTES 0 < until
   prof-off
   quiet 0 T=
   elapsed 90000000 >= TTRUE
   SIGNAL-BYTES @ VEC:BYTES S\" \r\nhabu-pty-eintr" T$= ;

: SIGNAL-OUTPUT ( -- )
   PROC-ARGV-RESET
   s" -c" PROC-ARGV+
   s" read line; sleep 0.3; printf %s habu-pty-eintr" PROC-ARGV+
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW SIGNAL-BYTES !
   s" /bin/sh" [: SIGNAL-OUTPUT-BODY ;] PROCESS-PTY:WITH-TTY-TARGET
   SIGNAL-BYTES @ VEC:DELETE ;

\ ---- no other spawn inherits the target's descriptors -------------------------
\ Beside a live target `ls /dev/fd` must list what it lists with none: an end the
\ scope opened and ls inherited would be an extra entry.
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
   s" a spawn beside a live target inherits none of its descriptors" T-LABEL
   FDS-SEEN n >str FDS-BASE FDS-BASE-U @ >str T$= ;

: NO-LEAK ( -- )
   FDS-BASE OPEN-FDS FDS-BASE-U !
   CAT-PATH [: NO-LEAK-BODY ;] PROCESS-PTY:WITH-TARGET
   CAT-PATH [: NO-LEAK-BODY ;] PROCESS-PTY:WITH-TTY-TARGET ;

\ ---- a high descriptor without close-on-exec does not reach the target -------
\ dup2 leaves close-on-exec off, so only the spawn's own close keeps
\ descriptor 1500 out of the target's `ls /dev/fd` listing.
1500 constant HIGH-FD

: HIGH-FD-BODY ( process-pty-handle -- process-pty-handle )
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

\ ---- a path that cannot be executed -----------------------------------------
: KEEP ( process-pty-handle -- process-pty-handle ) ;

\ The failed spawn's cleanup must not touch the target of the scope around it.
: MISSING-PATH-BODY ( process-pty-handle -- process-pty-handle )
   s" a missing path throws at entry with its errno" T-LABEL
   [: s" /nonexistent/habu-pty" [: KEEP ;] PROCESS-PTY:WITH-TARGET ;]
   E-PROC-SPAWN TTHROWSQ
   PROCESS:ERRNO OS-FILE:ENOENT T=
   s" the outer target outlives the failed spawn" T-LABEL
   0 PROCESS-PTY:AWAIT TFALSE ;

: MISSING-PATH ( -- )
   FD-CENSUS {: open:n high:n :}
   CAT-PATH [: MISSING-PATH-BODY ;] PROCESS-PTY:WITH-TARGET
   s" the failed exec leaves no descriptor open" T-LABEL
   FD-CENSUS high T= open T= ;

variable OUTER-PID   variable INNER-PID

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

\ ---- a spawn whose second pipe is rejected -----------------------------------
\ A limit one above the second free descriptor admits the build's first pipe,
\ not its second.
: NEXT-FREE ( n -- n )
   begin dup OPEN-FD? while 1+ repeat 1+ ;

: ABOVE-TWO-FREE ( -- n )
   0 NEXT-FREE NEXT-FREE ;

: HALF-BUILT ( -- )
   FD-CENSUS {: open:n high:n :}
   FD-LIMIT:SOFT {: saved:n :}
   ABOVE-TWO-FREE FD-LIMIT:SOFT!
   [: TRUE-PATH [: KEEP ;] PROCESS-PTY:WITH-TARGET ;] catch {: code:n :}
   saved FD-LIMIT:SOFT!
   s" a rejected pipe throws at entry" T-LABEL
   code E-FS-IO T=
   s" the half-made build leaves no descriptor open" T-LABEL
   FD-CENSUS high T= open T=
   LIFECYCLE ;

: RUN ( -- )
   T-RESET
   LIFECYCLE
   NESTED
   THROWN
   HALTED
   STATIC
   EXITS-AT-ONCE
   SIGNAL-WATCH
   SIGNAL-OUTPUT
   NO-LEAK
   HIGH-FD-CLOSED
   MISSING-PATH
   FOREIGN-HANDLE
   HALF-BUILT
   T-REPORT
   s" process-pty-io-smoke: ok" type cr ;

RUN

;package
