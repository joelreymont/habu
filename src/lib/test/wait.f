\ wait.f - a test's own waits; none has a deadline, so a hang shows as the
\ test's WAIT line. EXPIRED names a library call's own timeout no case expects:
\ it throws E-PROC-TIMEOUT, so the test ends as a timeout and not as a FAIL.
\
\ STORAGE CLASS. PROCESS-WIDE: the path and text buffers EPOLL-BLOCKED and
\ the MAIN- words share and EPOLL-BLOCKED's count, so one task at a time reads.

require src/lib/error.f
require src/lib/task.f
HB-TARGET-LINUX? [if]
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-list.f
require src/lib/string-option.f
[then]

package TEST-WAIT

public

\ No assertion counter and no test label is read or changed.
: EXPIRED ( str -- )
   type s" : a deadline expired" type cr
   E-PROC-TIMEOUT throw ;

private

\ A wait yields for its first millisecond, so a quick hand-off costs no sleep,
\ then parks 1 ms between asks, so a long one holds no CPU.
1000000 constant YIELD-NS

public

\ Asks the predicate until it answers true. The predicate's own throws pass
\ through untouched.
: POLL ( R [ R -- R bool ] -- R )
   {: q :}
   mono-ns {: start:n :}
   begin
      q execute 0= while
      \ Either branch serves a pending TASK:HALT: PAUSE does it itself.
      mono-ns start - YIELD-NS < if
         TASK:PAUSE
      else
         0 TASK:HALT-UNWIND  1 >MS TASK:SLEEP
      then
   repeat ;

private

: ENDED-THROW ( bool ^n -- )
   swap if
      TASK:THROW@ dup 0= if drop E-TASK-NO-RESULT then
      throw
   then
   drop ;

: CELL-REACHED? ( ^n n ^n -- ^n n ^n bool )
   {: cell:^ want:n tcb:^ :}
   cell want tcb
   tcb TASK:DONE?
   cell atomic@ want < 0= if drop true exit then
   tcb ENDED-THROW false ;

public

\ Waits until the cell holds at least want. The task is the cell's setter. DONE?
\ is read before the cell, so a store it made before ending is seen; ending
\ without it throws the task's code here.
: FOR-CELL ( ^n n ^n -- )
   ['] CELL-REACHED? POLL drop 2drop ;

HB-TARGET-LINUX? [if]
private

\ A thread's syscall file holds "running", or the number of the syscall the
\ thread is blocked in and that call's arguments in hex.
$100 constant SYSCALL-CAP
PATH-CAP BUFFER: TID-DIR-BUF
PATH-CAP BUFFER: SYSCALL-PATH-BUF
SYSCALL-CAP BUFFER: SYSCALL-BUF
variable BLOCKED-N

\ The syscall epoll_wait(3) enters: arm64 has only epoll_pwait.
: EPOLL-NR ( -- n )
   HB-TARGET-X86-64? if 232 else 22 then ;

: SYSCALL-PATH ( str -- str ) {: tid:str :}
   s" /proc/self/task" tid TID-DIR-BUF FS:JOIN-PATH {: n:n :}
   TID-DIR-BUF n >str s" syscall" SYSCALL-PATH-BUF FS:JOIN-PATH {: m:n :}
   SYSCALL-PATH-BUF m >str ;

: IN-EPOLL? ( str -- bool )
   STR:SPACE 0 STR:SPLIT-NEXT drop drop
   STR:>NUMBER? MATCH option
      some OF EPOLL-NR = ENDOF
      none OF false ENDOF
   ;MATCH ;

: TID-COUNT ( str -- )
   SYSCALL-PATH SYSCALL-BUF SYSCALL-CAP FS:READ-ALL {: len:n :}
   SYSCALL-BUF len >str IN-EPOLL? if 1 BLOCKED-N +! then ;

\ A thread that ended after the listing has no syscall file to open or read.
: TID-SEEN ( str -- ) {: tid:str :}
   [: tid TID-COUNT ;] catch {: rc:n :}
   rc 0= rc E-FS-OPEN = or rc E-FS-IO = or if exit then
   rc throw ;

public

\ How many of the process's threads are blocked in epoll_wait(3).
: EPOLL-BLOCKED ( -- n )
   0 BLOCKED-N !
   s" /proc/self/task" [: TID-SEEN ;] FS-LIST:EACH
   BLOCKED-N @ ;

private

: EPOLL-REACHED? ( n ^n -- n ^n bool )
   {: want:n tcb:^ :}
   want tcb
   tcb TASK:DONE?
   EPOLL-BLOCKED want < 0= if drop true exit then
   tcb ENDED-THROW false ;

public

\ Waits until at least n threads, one the task's, are blocked in epoll_wait(3).
\ DONE? is read first: a task that ends throws its code here, or E-TASK-NO-RESULT.
: FOR-EPOLL ( n ^n -- )
   ['] EPOLL-REACHED? POLL 2drop ;

private

\ How a syscall file starts for a thread blocked in futex(2).
: FUTEX$ ( -- str )
   HB-TARGET-X86-64? if s" 202 " else s" 98 " then ;

\ The same for clock_nanosleep(2), which nanosleep(3) enters.
: SLEEP$ ( -- str )
   HB-TARGET-X86-64? if s" 230 " else s" 115 " then ;

\ The same for poll(3); arm64 has only ppoll.
: POLL$ ( -- str )
   HB-TARGET-X86-64? if s" 7 " else s" 73 " then ;

\ Whether the main thread's syscall file, its tid the pid, starts with the string.
: MAIN-IN? ( str -- bool )
   {: call:str :}
   getpid FMT:INT$ SYSCALL-PATH SYSCALL-BUF SYSCALL-CAP FS:READ-ALL {: len:n :}
   SYSCALL-BUF len >str call STR:STARTS-WITH? ;

public

: MAIN-PARKED? ( -- bool ) FUTEX$ MAIN-IN? ;

\ Whether the main thread is inside a TASK:SLEEP.
: MAIN-ASLEEP? ( -- bool ) SLEEP$ MAIN-IN? ;

: MAIN-POLLING? ( -- bool ) POLL$ MAIN-IN? ;
[then]

\ Returns, in a task, once the main thread is parked in its wait; a wake posted
\ sooner stays pending, so the park still takes it.
HB-TARGET-LINUX? [if]
public
: MAIN-PARKS ( -- )
   [: MAIN-PARKED? ;] POLL ;
[then]
HB-TARGET-LINUX? 0= [if]
private
\ No reader of the call a thread is blocked in: a sleep stands in for it.
800 constant WAKE-MS
public
: MAIN-PARKS ( -- )
   WAKE-MS >MS TASK:SLEEP ;
[then]

;package
