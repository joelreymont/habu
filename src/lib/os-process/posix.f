\ os-process/posix.f - OS-PROCESS on macOS and Linux: the process primitives,
\ libc's process calls and src/lib/process-tree.f's walks.
\ STORAGE CLASS. PROCESS-WIDE: SA-ACT, SA-OLD and MASK-SET, scratch each signal
\ call fills. TASK-LOCAL: ERRNO-BUF, the errno STARTED reads.

HB-TARGET-MACOS? HB-TARGET-LINUX? or ?TARGET
require src/lib/ffi-abi.f
require src/lib/span.f
require src/lib/le.f
require src/lib/task.f
require src/lib/fs.f
require src/lib/os-file.f
require src/lib/process-tree.f
require src/habu/spawn-abi.f

package OS-PROCESS

public
\ Linux answers for the executable mapping: its pathname now, after a rename
\ too, with " (deleted)" appended once the file is unlinked.
create PROC-SELF-EXE
   char / c, char p c, char r c, char o c, char c c, char / c,
   char s c, char e c, char l c, char f c, char / c,
   char e c, char x c, char e c, 0 c,

private
\ wait4's flags, the same on Linux and macOS.
1 constant WNOHANG
0 constant BLOCKING

\ struct rusage, the same on Linux and macOS: ru_utime at 0 and ru_stime at 16,
\ each seconds in a cell then microseconds (a 4-byte int on macOS), and
\ ru_maxrss at 32, KiB on Linux and bytes on macOS.
0 constant RU-UTIME
16 constant RU-STIME
32 constant RU-MAXRSS

PROCESS-SYMBOLS
FUNCTION: WAIT4 wait4 ( n ^u8 n ^u8 -- i32 ) ;FUNCTION
FUNCTION: SELF-PATH proc_pidpath ( n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: SIGACTION-CALL sigaction ( n nullable<u8> ^u8 -- i32 ) ;FUNCTION
FUNCTION: SIGMASK-CALL pthread_sigmask ( n ^u8 nullable<u8> -- i32 ) ;FUNCTION
FUNCTION: GETPGRP getpgrp ( -- i32 ) ;FUNCTION

: PGROUP-CELL ( ^n -- ^n ) SPAWN-ABI:PGROUP + ;
: REPORT-CELL ( ^n -- ^n ) SPAWN-ABI:REPORT + ;

public
PROCESS-SYMBOLS
\ dyld image 0 is the first inserted library when DYLD_INSERT_LIBRARIES names one.
FUNCTION: MAIN-HEADER _NSGetMachExecuteHeader ( -- n ) ;FUNCTION
FUNCTION: MAPPED-INFO proc_pidinfo ( n n n ^u8 n -- i32 ) ;FUNCTION
FUNCTION: OPENED-INFO proc_pidfdinfo ( n n n ^u8 n -- i32 ) ;FUNCTION

\ The primitive spawn-fds over a SPAWN-ABI request, this process's group given to a
\ CALLER-GROUP one whose PGROUP is 0: the pid, or the negated errno.
: SPAWN ( ^n -- n ) {: req:^ :}
   req SPAWN-ABI:PLACE + @ SPAWN-ABI:CALLER-GROUP =
   req PGROUP-CELL @ 0= and if GETPGRP req PGROUP-CELL ! then
   req spawn-fds ;

\ The primitive wait-status: the child's wait status, negative on failure.
: WAIT-STATUS ( n -- n ) wait-status ;

private
TASK:+USER ERRNO-BUF n

\ One read of the error pipe's read end into ERRNO-BUF, one a signal
\ interrupted retried: 0 at end of file, the bytes read, or -errno.
: REPORT-READ ( n -- n ) {: fd :}
   0 ERRNO-BUF !
   begin
      fd ERRNO-BUF BYTE-VIEW SPAWN-ABI:ERRNO-BYTES SPAN:MAKE OS-FILE:READ
      dup 0< FS:ERRNO OS-FILE:EINTR = and
   while drop repeat
   dup 0< if drop FS:ERRNO negate then ;

\ The pid when the read end reaches end of file, an exec that worked; else the
\ child reaped and -errno answered, the child's or the failed read's.
: REPORTED ( n n -- n ) {: pid fd :}
   fd REPORT-READ {: got :}
   got 0= if pid exit then
   pid WAIT-STATUS drop
   got 0< if got exit then
   ERRNO-BUF BYTE-VIEW LE:U32@ negate ;

public
\ SPAWN's answer once the child reached its exec: the answer where negative or
\ REPORT is -1, as this tree's engines leave it; else, from an older engine that
\ handed back its error pipe (a seed running tools/seed.f), the pid or -errno
\ REPORT's pipe tells, and REPORT closed.
: STARTED ( ^n n -- n ) {: req:^ pid :}
   pid 0< if pid exit then
   req REPORT-CELL @ {: fd :}
   fd 0< if pid exit then
   pid fd REPORTED
   fd OS-FILE:CLOSE ;

private
: REAPED ( n ^u8 ^u8 n -- n ) {: pid buf:^ use:^ flags :}
   pid buf flags use WAIT4 {: got :}
   got 0< if FFI:ERRNO negate exit then
   got ;

: TIMEVAL-NS ( ^u8 -- n ) {: tv:^ :}
   tv LE:U64@ 1000000000 *  tv CELL + LE:U32@ 1000 * + ;

public
144 constant USAGE-CAP   \ bytes of the usage record TRY-STATUS and REAP-STATUS write

\ wait4(pid, status, WNOHANG, usage): the pid once it ended, its wait status in
\ the four bytes at the first buffer and its usage at the second; 0 while it
\ runs; or the cause negated.
: TRY-STATUS ( n ^u8 ^u8 -- n ) WNOHANG REAPED ;

\ TRY-STATUS that waits for the child to end.
: REAP-STATUS ( n ^u8 ^u8 -- n ) BLOCKING REAPED ;

\ The user and system CPU time, in ns, of a usage record a reap wrote.
: USAGE-CPU ( ^u8 -- n ) {: use:^ :}
   use RU-UTIME + TIMEVAL-NS  use RU-STIME + TIMEVAL-NS + ;

\ The peak resident memory, in bytes, of a usage record a reap wrote. At exec
\ Linux records the replaced memory's high-water resident size in the child's
\ maxrss, and spawn-fds's child, cloned with CLONE_VM | CLONE_VFORK, replaces
\ this process's memory: `sh -c :` reads 13,893,632 under a parent whose VmHWM
\ is 14,096 kB, and a child touching 50 MiB reads 52,428,800, some 100 to 560
\ KiB below its own /proc VmHWM. macOS's posix_spawn makes a new task, so there
\ it is the program's own peak by Apple's documentation; no run has checked it.
: USAGE-PEAK ( ^u8 -- n ) {: use:^ :}
   use RU-MAXRSS + LE:U64@
   HB-TARGET-MACOS? 0= if 1024 * then ;

\ The primitive kill: pid, signal.
: KILL ( n n -- n ) kill ;

\ The primitive kill-errno with signal 0: 0 while the pid names a process, else the
\ negated errno.
: ALIVE? ( n -- n ) 0 kill-errno ;

\ The primitive proc-watch-open: a descriptor that reads ready once the pid ends, or
\ the negated errno.
: WATCH ( n -- n ) proc-watch-open ;

\ PROC-TREE:KILL-TREE of the pid: 0, or the code its walk threw.
: KILL-TREE ( n -- n )
   >PID [: dup PROC-TREE:KILL-TREE ;] catch nip ;

\ PROC-TREE:CATCHES?: whether the pid runs a handler for the signal.
: CATCHES? ( n n -- bool )
   {: pid sig :}
   pid >PID sig PROC-TREE:CATCHES? ;

\ The kernel's byte count for the running program's pathname in the buffer of
\ the given capacity; zero or negative when it rejects.
: OWN-PATH ( ^u8 n -- n ) {: buf:^ cap :}
   HB-TARGET-MACOS? if getpid buf cap SELF-PATH exit then
   PROC-SELF-EXE buf cap SPAN:MAKE readlink ;

private
\ struct sigaction: the handler at 0, sa_flags at $88 of $98 bytes on glibc and
\ at $0C of $10 on macOS; a cell written there ends before glibc's sa_restorer.
$98 constant SA-LINUX-BYTES
$88 constant SA-LINUX-FLAGS-OFF
$10 constant SA-MACOS-BYTES
$0C constant SA-MACOS-FLAGS-OFF
SA-LINUX-BYTES SA-MACOS-BYTES max constant SA-BUF-BYTES

: SA-FLAGS-OFF ( -- n )
   HB-TARGET-LINUX? if
      SA-LINUX-FLAGS-OFF
   else
      SA-MACOS-FLAGS-OFF
   then ;

\ The same flag, spelled differently: a Linux $10000000 installed on macOS is
\ SA_SIGINFO|SA_NOCLDWAIT|SA_NODEFER and not SA_RESTART at all.
: SA-RESTART ( -- n )
   HB-TARGET-LINUX? if $10000000 else 2 then ;

0 constant SA-NO-FLAGS
0 constant SIG-DFL
1 constant SIG-IGN
13 constant SIGPIPE

create SA-ACT SA-BUF-BYTES allot
create SA-OLD SA-BUF-BYTES allot   \ sigaction fills this; its prior content is dead

: SA-CLEAR ( -- )
   0 SA-ACT SA-BUF-BYTES SPAN:MAKE SPAN:FILL ;

: SA-HANDLER! ( n -- )
   SA-ACT cell-view ! ;

: SA-FLAGS! ( n -- )
   SA-ACT SA-FLAGS-OFF + cell-view ! ;

: SET-ACTION ( n -- n )
   SA-ACT NULLABLE:SOME SA-OLD SIGACTION-CALL ;

: SIGACTION ( n -- n ) {: sig :}
   sig SIGPIPE <> if sig SET-ACTION exit then
   [: SIGPIPE SET-ACTION ;]
   SA-ACT cell-view @ SIG-DFL = OS-FILE:CHANGE-SIGPIPE ;

\ SIG-DFL or SIG-IGN: an action the kernel takes itself, so no flags.
: ACTION! ( n -- )
   SA-CLEAR
   SA-HANDLER!
   SA-NO-FLAGS SA-FLAGS! ;

\ sigset_t is 128 bytes on glibc and 4 on macOS, signal n at bit n-1 of both.
128 constant MASK-BYTES
create MASK-SET MASK-BYTES allot

: SIG-UNBLOCK ( -- n )
   HB-TARGET-LINUX? if 1 else 2 then ;

: MASK-SET! ( n -- ) {: sig :}
   0 MASK-SET MASK-BYTES SPAN:MAKE SPAN:FILL
   1 sig 1 - lshift MASK-SET cell-view ! ;

\ pthread_sigmask answers an errno, not -1: 0 or -1.
: UNBLOCK-SIGNAL ( n -- n )
   MASK-SET!
   SIG-UNBLOCK MASK-SET NULLABLE:NONE SIGMASK-CALL
   0 <> if -1 else 0 then ;

public
\ sigaction of the signal to the handler at the address, with SA_RESTART so a
\ read, write or wait a program is blocked in resumes after it: 0 or -1. It
\ then unblocks the signal in the calling thread, since exec keeps a blocked one.
: CATCH-SIGNAL ( n n -- n ) {: sig stub :}
   SA-CLEAR
   stub SA-HANDLER!
   SA-RESTART SA-FLAGS!
   sig SIGACTION 0 <> if -1 exit then
   sig UNBLOCK-SIGNAL ;

\ sigaction of the signal to SIG_IGN: 0, else -1 or a negated errno.
: IGNORE-SIGNAL ( n -- n )
   SIG-IGN ACTION! SIGACTION ;

\ sigaction of the signal to SIG_DFL: 0, else -1 or a negated errno.
: DEFAULT-SIGNAL ( n -- n )
   SIG-DFL ACTION! SIGACTION ;

\ sigaction with no new action: 1 when the signal is ignored, 0 when not, -1
\ when the call failed.
: SIGNAL-IGNORED? ( n -- n )
   NULLABLE:NONE SA-OLD SIGACTION-CALL 0 <> if -1 exit then
   SA-OLD cell-view @ SIG-IGN = if 1 else 0 then ;

\ kill(getpid(), signal), which returns when the signal is ignored or caught, or
\ another thread took it.
: END-AS ( n -- )
   getpid swap kill drop ;

;package
