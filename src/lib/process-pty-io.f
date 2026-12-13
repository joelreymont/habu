\ process-pty-io.f - checked process supervisor over the linear PTY handles.
\ Reopens package PROCESS-PTY (src/lib/process-pty-handle.f): the handle
\ words are private, so the supervisor lives in the package and exports its
\ lifecycle words. Scopes nest as a stack through each record's `outer`
\ (spec/PtyTarget.tla).
\ STORAGE CLASS. PROCESS-WIDE: the spawn staging is one set of cells, so one
\ task spawns at a time. TASK-LOCAL: IO-SCOPE, the innermost scope's record.

require src/lib/process-pty-handle.f
require src/lib/process-argv.f
require src/lib/process.f
require src/lib/fd-lock.f
require src/lib/fd.f
require src/lib/pty.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/aio.f
require src/lib/task.f
require src/lib/prelude.f

package PROCESS-PTY

10 constant IO-LF

create IO-PTY-NAME PTY:SLAVE-PATH-CAP SCRATCH-ALLOT \ slave path (NUL-terminated)
create IO-LFBYTE 1 SCRATCH-ALLOT        \ the line terminator WRITE-LINE appends

\ What a failed build's cleanup closes and reaps: every cell holds -1 until the
\ build assigns it.
SCRATCH-VARIABLE IO-T-PID                        \ target pid
SCRATCH-VARIABLE IO-MASTER   SCRATCH-VARIABLE IO-DONE \ owner-kept stdout/stdin ends
SCRATCH-VARIABLE IO-SOUT-W   SCRATCH-VARIABLE IO-SIN-R \ child-side stdout/stdin ends

: IO-CLOSE-FD ( fd -- ) {: f:fd :}
   f FD>N 0 < if exit then
   f FD>N close ;

\ Never throws: a throw would strand the teardown token and leak the record.
\ Kills the pid with every process it started, which would hold its pipe open.
: IO-KILL-REAP ( pid -- ) {: p:pid :}
   p PID>N 0 <= if exit then
   p PROCESS:KILL-TREE
   p PID>N wait-status drop ;

\ True only when the descriptor reports a clean readable exit; a POLLERR revent
\ means the descriptor is broken and must not masquerade as an exit.
: IO-WATCH-EVENT? ( n -- bool ) {: ev:n :}
   ev FD:POLLERR and 0 <> if E-PROC-OUTPUT throw then
   ev FD:POLLIN and 0 <> ;

: IO-READ-SPAN ( fd SPAN:span<u8> -- n ) {: m:fd s :}
   m FD>N s read ;

\ What the master had to give once the wait answered: the bytes appended, or -1
\ for a hang-up or an end of file.
: IO-READ-READY ( n fd ^VEC:vector<u8> n -- n )
   {: ev:n m:fd v:^ cap:n :}
   ev FD:POLLIN and 0= if -1 exit then
   v VEC:COUNT {: old:n :}
   m v cap VEC:EXTEND-N IO-READ-SPAN {: got:n :}
   v old got 0 max + VEC:RESIZE-N
   got 0 > if got exit then
   -1 ;

\ One POLL for the milliseconds the caller named, and one AWAIT; the deadline
\ is the poll's own, so a signal cannot cut the watch short and there is
\ nothing to restart.
: IO-POLL-READY? ( fd n -- bool ) {: wfd:fd ms:n :}
   wfd AIO:READABLE ms >MS AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF IO-WATCH-EVENT? ENDOF
      timed-out OF false ENDOF
      rejected OF drop E-PROC-OUTPUT throw ENDOF
   ;MATCH ;

: IO-RESET-STX ( -- )
   -1 IO-T-PID !
   -1 IO-MASTER !  -1 IO-DONE !
   -1 IO-SOUT-W !  -1 IO-SIN-R ! ;

: IO-MK-STDIO ( -- )
   FD:PIPE IO-SOUT-W ! IO-MASTER !   \ stdout: owner reads master, child writes
   FD:PIPE-TO-CHILD IO-DONE ! IO-SIN-R ! ;   \ stdin: owner writes done, child reads

: IO-OPEN-CK ( n -- n ) {: f:n :}
   f 0 < if E-PROC-OUTPUT throw then f ;

\ The slave opens here with O_NOCTTY: a session-leading supervisor without a
\ terminal would adopt it. All three ends close on exec, marked under FD-LOCK.
: IO-MK-TTY-HELD ( -- )
   IO-PTY-NAME PTY:SLAVE-PATH-CAP PTY:OPEN drop PTY:MASTER>N >FD IO-MASTER !
   IO-MASTER @ >FD FD:FD-CLOEXEC!
   IO-PTY-NAME PTY:PTY-OPEN-FLAGS 0 open IO-OPEN-CK >FD IO-SIN-R !
   IO-SIN-R @ >FD FD:FD-CLOEXEC!
   IO-MASTER @ >FD FD>N FD:F-DUPFD-CLOEXEC 3 fcntl IO-OPEN-CK >FD IO-DONE ! ;

: IO-MK-TTY ( -- )
   [: IO-MK-TTY-HELD ;] FD-LOCK:WITH ;

\ Under WITH-TTY-TARGET the slave is the child's output and diagnostics too.
: IO-SPAWN ( str bool -- ) {: path:str tty:bool :}
   IO-SIN-R @ >FD {: in:fd :}
   tty if in else IO-SOUT-W @ >FD then {: out:fd :}
   path in out out PROC-SPAWN-ARGV-IO IO-T-PID ! ;

\ ESRCH: the target has already exited.
: IO-WATCH ( -- fd )
   IO-T-PID @ proc-watch-open {: w:n :}
   w PROCESS:ESRCH# negate = if -1 >FD exit then
   w 0 < if E-PROC-OUTPUT throw then
   w >FD ;

: IO-CLOSE-CHILD-ENDS ( -- )
   IO-SOUT-W @ >FD IO-CLOSE-FD
   IO-SIN-R @ >FD IO-CLOSE-FD ;

\ Nothing after the watch opens may throw: the cleanup would close the child's
\ ends again and miss the watch.
: IO-BUILD ( str bool ^pty-target -- ) {: path:str tty:bool rec:^ :}
   tty if IO-MK-TTY else IO-MK-STDIO then
   path tty IO-SPAWN
   IO-WATCH {: watch:fd :}
   IO-CLOSE-CHILD-ENDS
   rec IO-T-PID @ >PID IO-MASTER @ >FD IO-DONE @ >FD watch COMMIT ;

\ Runs only when the build threw, before the record held any of these.
\ The tree kill opens /proc, so a build out of descriptors frees its own first.
: IO-SPAWN-CLEAN ( -- )
   IO-MASTER @ >FD IO-CLOSE-FD
   IO-DONE @ >FD IO-CLOSE-FD
   IO-CLOSE-CHILD-ENDS
   IO-T-PID @ >PID IO-KILL-REAP ;

: IO-SPAWN-MODE ( str bool -- process-pty-handle ) {: path:str tty:bool :}
   IO-RESET-STX
   RESERVE {: rec:^pty-target :}
   [: path tty rec IO-BUILD ;] catch dup 0 <> if
      IO-SPAWN-CLEAN
      rec CANCEL throw
   then
   drop
   rec >HANDLE ;

\ The innermost scope's record, null for none. Its cleanup reads it here, the
\ handle being lost to a throw, and puts back the `outer` IO-ENTER saved.
TASK:+USER IO-SCOPE ^pty-target

: IO-ENTER ( process-pty-handle -- process-pty-handle )
   HANDLE> {: rec:^ :}
   IO-SCOPE @ rec PTY-TARGET-OUTER !
   rec IO-SCOPE !
   rec >HANDLE ;

\ Close the target watch before reaping, then retire every remaining descriptor
\ and free the record.
: IO-RETIRE ( process-pty-teardown -- )
   TEARDOWN-TARGET@ {: tgt:pid :}
   TEARDOWN-WATCH-TAKE IO-CLOSE-FD
   tgt IO-KILL-REAP
   TEARDOWN-MASTER-TAKE IO-CLOSE-FD
   TEARDOWN-DONE-TAKE IO-CLOSE-FD
   TEARDOWN-DONE ;

: IO-LEAVE ( -- )
   IO-SCOPE @ {: rec:^ :}
   rec PTY-TARGET-OUTER @ IO-SCOPE !
   rec TAKE-RAW IO-RETIRE ;

\ The body hands back the handle it was given; any other is rejected.
: IO-RUN-BODY ( R process-pty-handle [ R process-pty-handle -- S process-pty-handle ] -- S )
   execute HANDLE> IO-SCOPE @ <> if E-PROC-PTY-HANDLE throw then ;

: IO-WITH ( R str [ R process-pty-handle -- S process-pty-handle ] bool -- S )
   {: path:str body tty:bool :}
   path tty IO-SPAWN-MODE IO-ENTER
   body [: IO-RUN-BODY ;] [: IO-LEAVE ;] finally ;

public

\ Spawns path with the staged arguments, which the spawn uses up, and no environment.
\ The body's return, throw or halt reaps the target and closes every descriptor.
: WITH-TARGET ( R str [ R process-pty-handle -- S process-pty-handle ] -- S )
   false IO-WITH ;

\ The same scope with the target's standard descriptors on the slave side of a
\ fresh pseudo-terminal (PTY:OPEN), so a child engine sees a terminal on fd 0,
\ installs its line editor and recovers from a rejected definition instead of
\ stopping at it. The handle's `master` is the PTY master and `done` a duplicate
\ of it. Nobody acquires the terminal as controlling (TIOCSCTTY is an unencoded
\ request the engine's ioctl guard rejects), so there is no job control.
: WITH-TTY-TARGET ( R str [ R process-pty-handle -- S process-pty-handle ] -- S )
   true IO-WITH ;

\ Send one line to the target's input: the bytes then a line feed. A short write
\ is an error, never a silent truncation.
: WRITE-LINE ( process-pty-handle str -- process-pty-handle ) {: s:str :}
   HANDLE-REC PTY-TARGET-DONE @ {: w:fd :}
   s STR:LEN 0 > if w FD>N s write s STR:LEN <> if E-PROC-OUTPUT throw then then
   IO-LF IO-LFBYTE c!
   w FD>N IO-LFBYTE 1 >str write 1 <> if E-PROC-OUTPUT throw then ;

\ Closes the target's input: a batch reader sees end of file. A terminal has
\ none to give, so under WITH-TTY-TARGET send the child's own convention.
: END-INPUT ( process-pty-handle -- process-pty-handle )
   HANDLE-REC PTY-TARGET-DONE FD-TAKE IO-CLOSE-FD ;

\ Appends at most n bytes the target writes within ms: the count, 0 when none
\ came in time, -1 once its side is gone. One read, never a whole reply.
: AWAIT-BYTES ( process-pty-handle ^VEC:vector<u8> n n -- process-pty-handle n )
   {: v:^ cap:n ms:n :}
   cap 0 <= if E-PROC-OUTPUT throw then
   HANDLE-MASTER@ {: m:fd :}
   m AIO:READABLE ms >MS AIO:WAIT-READY
   MATCH AIO:readiness
      ready OF m v cap IO-READ-READY ENDOF
      timed-out OF 0 ENDOF
      rejected OF drop E-PROC-OUTPUT throw ENDOF
   ;MATCH ;

: ALIVE? ( process-pty-handle -- process-pty-handle bool )
   HANDLE-TARGET@ PROCESS:ALIVE? ;

: TARGET ( process-pty-handle -- process-pty-handle pid )
   HANDLE-TARGET@ ;

\ Waits up to ms for the target's exit, once at 0 or less, without end at
\ TIME:FOREVER; true once it has exited.
: AWAIT ( process-pty-handle n -- process-pty-handle bool ) {: ms:n :}
   HANDLE-REC PTY-TARGET-WATCH @ {: watch:fd :}
   watch FD>N 0 < if true exit then
   watch ms IO-POLL-READY? ;

;package
