\ process-reaper.f - a pool's reaper: the pool's own program, started with
\ MARK$ as argv[0], which leads a process group of its own and holds the read
\ end of a pipe whose write end only the pool keeps. A child spawned REAPED is
\ in that group from its first instruction. When the write end closes, by
\ REAPER-STOP or by the pool's death, SIGKILL included, the reaper reads end of
\ file and kills every other process in its group, each with its tree.
\ A child that leaves the group, by setsid or setpgid, is out of reach. A child
\ the pool forks without exec holds the write end, so while it lives the pool's
\ death goes unseen.
\ On Windows the reaper is a kill-on-close job the pool alone holds, so the
\ pool's end by any means ends its members.

require src/lib/error.f
require src/lib/spawn.f
require src/lib/process.f

HB-TARGET-WINDOWS? 0= [if]
require src/core/exit-status.f
require src/lib/vector.f
require src/lib/fd.f
require src/lib/fs.f
require src/lib/process-tree.f

package PROCESS
public

\ A reaper's pipe write end and pid; plain data, not linear.
STRUCTURE reaper OPAQUE
   FIELD writer fd
   FIELD leader pid
;STRUCTURE

private

1 constant HUP-BIT                       \ SIGHUP's bit, signal 1 on both hosts
$300000 constant TTY-BITS                \ SIGTTIN's and SIGTTOU's, 21 and 22 on both

\ SIGTSTP's bit, signal 20 on Linux and 18 on macOS.
: TSTP-BIT ( -- n )
   HB-TARGET-LINUX? if $80000 else $20000 then ;

$4006 constant END-BITS                  \ SIGINT's, SIGQUIT's and SIGTERM's: 2, 3, 15

\ SIGUSR1's and SIGUSR2's bits, 10 and 12 on Linux, 30 and 31 on macOS.
: USR-BITS ( -- n )
   HB-TARGET-LINUX? if $A00 else $60000000 then ;

3 constant WATCH-FD
64 constant CHUNK
CHUNK SCRATCH-BUFFER: SINK

\ A reaper's argv[0], which a program never reads as an argument.
: MARK$ ( -- str ) s" habu-reaper" ;

: DRAIN ( -- )
   begin WATCH-FD SINK CHUNK SPAN:MAKE read 0 > while repeat ;

: REAP ( -- )
   DRAIN
   PROC-TREE:KILL-PEERS ;

: ADD-MARK ( ^n -- ^n )
   {: h:^ :}
   MARK$ h CHUNK-ZCOPY h ARGS @ VEC:PUSH !
   h ;

\ MARK$ as the request's argv[0], in place of its path; call it before any ARG.
: MARKED ( PROCESS:request -- PROCESS:request )
   ERASE {: h:^ :}
   h [: ADD-MARK ;] catch {: rc :} drop
   rc h SETTLE
   h MINT ;

: BLOCK-BITS ( PROCESS:request n -- PROCESS:request )
   {: bits:n :}
   ERASE {: h:^ :}
   h BLOCKED-CELL @ bits or h BLOCKED-CELL !
   h MINT ;

\ The pool's death orphans the reaper's group, which the kernel then sends
\ SIGHUP if a member is stopped; the child starts with SIGHUP blocked.
: BLOCK-HUP ( PROCESS:request -- PROCESS:request )
   HUP-BIT BLOCK-BITS ;

\ A member that uses the terminal gets its whole group stopped, and a stopped
\ reaper reads no end of file.
: BLOCK-STOPS ( PROCESS:request -- PROCESS:request )
   TTY-BITS TSTP-BIT or BLOCK-BITS ;

\ A member's kill of its whole group (kill 0, a shell's `trap 'kill 0' EXIT`)
\ with one of these would end the reaper before it walks the group.
: BLOCK-ENDS ( PROCESS:request -- PROCESS:request )
   END-BITS USR-BITS or BLOCK-BITS ;

\ This program as a reaper, the pipe's read end its fd 3, fds 0 and 1 closed.
: REAPER-REQUEST ( fd -- PROCESS:request )
   {: r:fd :}
   OWN-PATH NEW MARKED BLOCK-HUP BLOCK-STOPS BLOCK-ENDS
   WATCH-FD >FD r FD
   0 >FD CLOSED
   1 >FD CLOSED ;

\ The top cell, a placeholder, carries the pid out, so catch keeps the depth.
: REAPER-SPAWN ( fd n -- fd n )
   drop {: r:fd :}
   r
   r REAPER-REQUEST SPAWN PID>N ;

\ The placeholders carry the ends out, so catch keeps the depth.
: LIFELINE ( n n -- n n )
   2drop FD:PIPE {: r:fd w:fd :}
   r FD>N w FD>N ;

public

\ An entry calls this first: with MARK$ as argv[0] it runs the reaper and exits,
\ 0 once its group is killed; with any other argv[0] it returns.
: REAPER-ENTRY ( -- )
   ARGC 1 < if exit then
   0 ARGV$ MARK$ STR:= 0= if exit then
   [: REAP ;] ERROR:TOP-LEVEL
   s" " EXIT-STATUS:SUCCESS die ;

\ Spawns this program as a reaper on a fresh pipe and keeps the write end; a
\ pipe that cannot be made throws E-PROC-SPAWN with its errno.
: REAPER-START ( -- PROCESS:reaper )
   0 0 [: LIFELINE ;] catch {: code:n :}
   code 0<> if 2drop s" open a reaper's pipe" FS:ERRNO STEP-STOP then
   >FD swap >FD swap {: r:fd w:fd :}
   r 0 [: REAPER-SPAWN ;] catch {: rc :}
   r FD>N close
   rc 0<> if drop drop w FD>N close rc throw then
   >PID {: pid:pid :} drop
   w pid REAPER-MAKE ;

\ The child joins the reaper's group before it execs, so the reaper's kill at
\ end of file reaches it.
: REAPED ( PROCESS:request PROCESS:reaper -- PROCESS:request )
   REAPER-UNMAKE nip {: pid:pid :}
   ERASE {: h:^ :}
   h pid [: SET-GROUP ;] catch {: rc :} drop drop
   rc h SETTLE
   h MINT BLOCK-HUP ;

\ Closes the write end and waits for the reaper, which kills its group first.
\ A reaper that ended other than by exit 0 throws E-PROC-WAIT after the wait.
: REAPER-STOP ( PROCESS:reaper -- )
   REAPER-UNMAKE {: w:fd pid:pid :}
   w FD>N close
   pid WAIT STATUS>RC RC>N 0<> if E-PROC-WAIT throw then ;

;package
[then]

HB-TARGET-WINDOWS? [if]
require src/lib/os-process.f

package PROCESS
public

STRUCTURE reaper OPAQUE FIELD job n ;STRUCTURE

\ A job object reaps here, so no process is a reaper: it returns.
: REAPER-ENTRY ( -- ) ;

\ A kill-on-close job; one that cannot be made throws E-PROC-SPAWN.
: REAPER-START ( -- PROCESS:reaper )
   OS-PROCESS:NEW-REAPER {: job :}
   job 0 < if s" make a kill-on-close job" job negate STEP-STOP then
   job REAPER-MAKE ;

\ The child joins the reaper's job before it runs.
: REAPED ( PROCESS:request PROCESS:reaper -- PROCESS:request )
   REAPER-UNMAKE {: job :}
   ERASE {: h:^ :}
   job h PGROUP-CELL !
   h MINT ;

\ Ends every member and closes the job; a failed end throws E-PROC-WAIT
\ after the close, which still ends every member.
: REAPER-STOP ( PROCESS:reaper -- )
   REAPER-UNMAKE OS-PROCESS:END-REAPER 0<> if E-PROC-WAIT throw then ;

;package
[then]
