\ sys.f — the darwin-arm64 OS seam: syscall numbers + the SVC emitter.
\ Engine emitters say
\ `NR-WRITE SYS,`; porting to another OS/arch swaps this file.

HB-TARGET-MACOS? HB-TARGET-IOS? or HB-TARGET-ARM64? and ?TARGET
require src/core/exit-status.f
require src/habu/prof-abi.f
require src/arch/arm64/asm.f
require src/arch/arm64/mnem.f
require src/arch/arm64/icode.f
require src/os/macos/macho.f
require src/os/ios-aarch64/libc.f
using A64ICODE
package SYSCALL
public
$1002 constant MAP-ANON-PRIVATE
$1012 constant MAP-ANON-PRIVATE-FIXED

\ MAP-DATA-RESERVE maps the DATA window: Darwin's MAP_ANON|MAP_PRIVATE|MAP_FIXED
\ is already lazy, charged only for touched pages.
$1012 constant MAP-DATA-RESERVE
$1001 constant MAP-ANON-SHARED
$1011 constant MAP-ANON-SHARED-FIXED

private
$1   constant NR-EXIT
public
$2   constant NR-FORK
$3   constant NR-READ
$4   constant NR-WRITE
$21  constant NR-ACCESS
$A   constant NR-UNLINK
$F   constant NR-CHMOD
$36  constant NR-IOCTL
$B8  constant NR-SIGRETURN
$5   constant NR-OPEN
$6   constant NR-CLOSE
$25  constant NR-KILL
$52  constant NR-SETPGID
$93  constant NR-SETSID
$14  constant NR-GETPID
private
$148 constant NR-PTHREAD-KILL  \ __pthread_kill(thread port, sig) — BSD syscall 328
$149 constant NR-PTHREAD-SIGMASK  \ __pthread_sigmask(how, set, oset) — BSD syscall 329
\ Mach trap numbers from XNU osfmk/kern/syscall_sw.c: trap -n is svc $80 with
\ x16 = ~(n - 1).
26   constant MACH-THREAD-SELF      \ thread_self_trap, Mach trap -27
27   constant MACH-TASK-SELF        \ task_self_trap, Mach trap -28
17   constant MACH-PORT-DEALLOCATE  \ _kernelrpc_mach_port_deallocate_trap, -18
public
NR-PTHREAD-SIGMASK constant NR-RT-SIGPROCMASK  \ the calling thread's mask, as Linux's
$16A constant NR-KQUEUE
$171 constant NR-KEVENT64
$FFFB constant EVFILT-PROC-U16     \ EVFILT_PROC as an unsigned 16-bit filter (-5)
$15  constant EV-PROC-FLAGS        \ EV_ADD | EV_ONESHOT
$80000000 constant NOTE-EXIT       \ fflags: signal on process exit
$2A  constant NR-PIPE
$2E  constant NR-SIGACTION
$4A  constant NR-MPROTECT
$49  constant NR-MUNMAP
$5A  constant NR-DUP2
$5C  constant NR-FCNTL
$53  constant NR-SETITIMER
2    constant RLIMIT-DATA
8    constant RLIMIT-NOFILE
3    constant RLIMIT-STACK
$7FFFFFFFFFFFFFFF constant RLIM-INFINITY
$59  constant NR-GETDTABLESIZE
$35  constant NR-SIGALTSTACK
$74  constant NR-GETTIMEOFDAY
$C5  constant NR-MMAP
$E6  constant NR-POLL
$F4  constant NR-SPAWN     \ posix_spawn(&pid, path, 0, 0, argv, envp)
$80  constant NR-RENAME
$88  constant NR-MKDIR
$89  constant NR-RMDIR
$152 constant NR-STAT64
$154 constant NR-LSTAT64
$158 constant NR-GETDIRENTRIES64
$1D9 constant NR-READLINKAT
$1DA constant NR-SYMLINKAT
$7   constant NR-WAIT4     \ wait4(pid, &status, 0, 0)
$3B  constant NR-EXECVE    \ execve(path, argv, envp) — BSD syscall 59
$C   constant NR-CHDIR     \ chdir(path) — BSD syscall 12
$1   constant NR-EXIT-GROUP

\ A Linux-only call has no Darwin number: its constant is -1 and SYS, rejects
\ every negative number, so a macOS arm that reaches one dies at engine build
\ instead of reaching the kernel. 0 cannot mark an absent call: Darwin syscall
\ 0 is the indirect `syscall` entry, which dispatches on x0.
-1   constant NR-CLOSE-RANGE
-1   constant NR-MREMAP
-1   constant NR-CLOCK-GETTIME
-1   constant NR-PRLIMIT64
\ Linux's CLOCK_REALTIME and mremap flags, which only the Linux emitters name.
0    constant CLOCK-REALTIME
$1   constant MREMAP-MAYMOVE
$3   constant MREMAP-MOVE-FIXED

private
-2 constant AT-FDCWD
public
$20 constant AT-SYMLINK-NOFOLLOW   \ sys/fcntl.h AT_SYMLINK_NOFOLLOW

private
\ The device uses documented libc entry points. Raw Darwin system-call
\ conventions remain in the desktop path only. Operations not implemented
\ by the device runtime are rejected when their retaining code is linked.
: IOS-UNAVAILABLE, ( str -- )
   MACHO:IOS-IMPORT-SLOT UNAVAILABLE, ;

: IOS-SYS, ( n -- )
   case
      NR-READ of s" read" IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS-LIBC:CALL, endof
      NR-WRITE of s" write" IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS-LIBC:CALL, endof
      NR-OPEN of s" open" IOS--LIBC-CALL--SHAPE:VARIADIC-INT IOS-LIBC:CALL, endof
      NR-CLOSE of s" close" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-ACCESS of s" access" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-UNLINK of s" unlink" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-CHMOD of s" chmod" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-IOCTL of s" ioctl" IOS--LIBC-CALL--SHAPE:VARIADIC-INT IOS-LIBC:CALL, endof
      NR-FCNTL of s" fcntl" IOS--LIBC-CALL--SHAPE:VARIADIC-INT IOS-LIBC:CALL, endof
      NR-DUP2 of s" dup2" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-PIPE of s" pipe" IOS--LIBC-CALL--SHAPE:PIPE-RESULT IOS-LIBC:CALL, endof
      NR-MMAP of s" mmap" IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS-LIBC:CALL, endof
      NR-MUNMAP of s" munmap" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-MPROTECT of s" mprotect" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-POLL of s" poll" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-GETPID of s" getpid" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-GETTIMEOFDAY of s" gettimeofday" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-RENAME of s" rename" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-MKDIR of s" mkdir" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-RMDIR of s" rmdir" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-STAT64 of s" stat" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-LSTAT64 of s" lstat" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-READLINKAT of s" readlinkat" IOS--LIBC-CALL--SHAPE:WIDE-RESULT IOS-LIBC:CALL, endof
      NR-SYMLINKAT of s" symlinkat" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-CHDIR of s" chdir" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-KILL of s" kill" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-SIGALTSTACK of s" sigaltstack" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-SETITIMER of s" setitimer" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-GETDTABLESIZE of s" getdtablesize" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-FORK of s" fork" IOS-UNAVAILABLE, endof
      NR-SPAWN of s" spawn" IOS-UNAVAILABLE, endof
      NR-EXECVE of s" execve" IOS-UNAVAILABLE, endof
      NR-SIGACTION of s" sigaction" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-PTHREAD-SIGMASK of s" sigprocmask" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, endof
      NR-SIGRETURN of s" signal return" IOS-UNAVAILABLE, endof
      NR-GETDIRENTRIES64 of s" directory enumeration" IOS-UNAVAILABLE, endof
      SB-RESET s" Darwin operation " SB-APPEND dup IDEC$ SB-APPEND
      SB$ IOS-UNAVAILABLE,
   endcase ;

: SYS-CALL, ( n -- )
   dup 0 < if s" hb: sys: a Linux-only syscall number" EXIT-STATUS:INTERNAL die then
   16 swap MOVZ,  $80 SVC, ;

\ Darwin sets the carry flag on an error itself.
: SYS-CARRY, ( -- ) ;
public

: SYS, ( n -- )  HB-TARGET-IOS? if IOS-SYS, exit then SYS-CALL, SYS-CARRY, ;

\ Ends the process with status x0. Never returns: the brk tells a link's reach
\ walk that control ends there.
: OS-EXIT, ( -- )
   HB-TARGET-IOS? if
      16 s" _exit" MACHO:IOS-IMPORT-SLOT IMPORT-ADDRESS, 16 FOREIGN-BLR, BRK, exit
   then
   NR-EXIT-GROUP SYS-CALL, BRK, ;

: OS-OPEN-RD ( n -- )
   0 swap 0 ADDI,  1 0 MOVZ,  2 0 MOVZ,  NR-OPEN SYS, ;

\ x(n) = this thread's Mach thread port. The trap adds a user reference to the
\ port on every call; the caller gives it back with OS-THREAD-RELEASE.
\ Clobbers x0 and x16.
: OS-THREAD-HANDLE ( n -- )
   {: reg :}
   HB-TARGET-IOS? if s" thread port" IOS-UNAVAILABLE, exit then
   16 MACH-THREAD-SELF MOVN,  $80 SVC,  reg 0 0 ADDI, ;

\ x16 = the named import's address, read from the GOT each run (an image saves
\ none), from x16 = this run's __text base. Clobbers x15, x17.
: SLOT-AT, ( str -- ) {: name:str :}
   HB-TARGET-IOS? if 16 name MACHO:IOS-IMPORT-SLOT IMPORT-ADDRESS, exit then
   15 CODE-OFF LIT64,  16 16 15 SUB,
   17 16 IMAGE-TEXT-SIZE-OFF LDR,
   15 CODE-OFF LIT64,  17 17 15 ADD,  15 $3FFF LIT64,
   17 17 15 ADD,  15 $3FFF invert LIT64,  17 17 15 AND,
   16 16 17 ADD,  16 16 name MACHO:IMPORT-SLOT MACHO:SLOT-OFF LDR, ;

private
: CNTVCT>R ( n -- ) $D53BE040 or EMITW ;   \ mrs xn, CNTVCT_EL0
: CNTFRQ>R ( n -- ) $D53BE000 or EMITW ;   \ mrs xn, CNTFRQ_EL0
public

\ x(n) = the clock setitimer's ITIMER_REAL expires on, mach absolute time.
\ Clobbers only x(n).
: OS-TIMER-NOW ( n -- ) CNTVCT>R ;

\ x(n) = OS-TIMER-NOW's ticks per second. Clobbers only x(n).
: OS-TIMER-HZ ( n -- ) CNTFRQ>R ;

\ __pthread_kill(the port in x(t), the signal in x(s)); s is not x16.
\ Clobbers x0, x1 and x16.
: OS-SIGNAL-THREAD ( n n -- )
   {: sigreg treg :}
   16 treg 0 ADDI,  1 sigreg 0 ADDI,  0 16 0 ADDI,  NR-PTHREAD-KILL SYS, ;

\ mach_port_deallocate(mach_task_self(), the port in x(n)), then the same for
\ the reference task_self_trap adds to the task port. Each is the deallocate
\ trap: libSystem's mach_port_deallocate falls back to a MIG message on the
\ thread's reply port, which is not async-signal-safe: the interrupted code may
\ be in an exchange on that port. Clobbers x0-x2 and x16.
: OS-THREAD-RELEASE ( n -- )
   {: reg :}
   HB-TARGET-IOS? if s" thread port release" IOS-UNAVAILABLE, exit then
   1 reg 0 ADDI,
   16 MACH-TASK-SELF MOVN,  $80 SVC,  2 0 0 ADDI,
   16 MACH-PORT-DEALLOCATE MOVN,  $80 SVC,
   0 2 0 ADDI,  1 2 0 ADDI,  16 MACH-PORT-DEALLOCATE MOVN,  $80 SVC, ;

\ Darwin has no thread-directed timer: the clock is setitimer's ITIMER_REAL,
\ which x(n) = 0 names and signal sig, SIGALRM, already is. Clobbers only x(n).
: OS-TIMER-AIM ( n n -- ) nip 0 MOVZ, ;

\ setitimer(ITIMER_REAL) once, x(n) ns ahead rounded up to whole us, 0 disarms;
\ x(t) is unread; it fails only past macOS's 10^8 s. Clobbers x0-x2, x9-x12, x16.
: OS-TIMER-ARM ( n n -- )
   drop {: nsreg :}
   9 nsreg 999 ADDI,
   10 1000 MOVZ,  9 9 10 UDIV,
   10 PROF-ABI:USEC-PER-SEC LIT64,  11 9 10 UDIV,
   12 11 10 MUL,  9 9 12 SUB,
   10 0 MOVZ,  SP SP 32 SUBI,
   10 SP 0 STR,  10 SP 8 STR,  11 SP 16 STR,  9 SP 24 STR,
   0 0 MOVZ,  1 SP 0 ADDI,  2 0 MOVZ,  NR-SETITIMER SYS,
   SP SP 32 ADDI, ;

\ ITIMER_REAL is the process's own: nothing to delete.
: OS-TIMER-DROP ( n -- ) drop ;

\ Clobbers x0-x2 and x16, none of which holds the signal.
: OS-RAISE-SELF ( n -- )
   {: sigreg :}
   HB-TARGET-IOS? if
      0 sigreg 0 ADDI, s" raise" IOS--LIBC-CALL--SHAPE:INT-RESULT IOS-LIBC:CALL, exit
   then
   2 OS-THREAD-HANDLE  sigreg 2 OS-SIGNAL-THREAD  2 OS-THREAD-RELEASE ;

\ __pthread_sigmask(SIG_BLOCK, set, NULL) on this thread, the 4-byte set in a
\ frame on sp that it gives back. Clobbers x0, x1, x2, x10 and x16.
: OS-BLOCK-SELF ( n -- )
   {: sigreg :}
   10 1 MOVZ,  1 sigreg 1 SUBI,  10 10 1 LSLV,     \ bit sig - 1
   SP SP $10 SUBI,  10 SP 0 STRW,
   0 1 MOVZ,  1 SP 0 ADDI,  2 0 MOVZ,  NR-PTHREAD-SIGMASK SYS,
   SP SP $10 ADDI, ;

: OS-OPEN-FLAGS ( -- ) ;

: OS-MMAP-FLAGS ( -- ) ;

\ Darwin has no mremap: x0 = a fresh x2-byte mapping with min(x1,x2) bytes of x0's
\ copied, zero cells unstored, x0's unmapped; fail keeps it. Clobbers x0-x5, x10-x16.
: OS-MREMAP ( label -- ) {: fail:label :}
   LBL LBL LBL LBL LBL {: whole:label skip:label tail:label copied:label done:label :}
   10 0 0 ADDI,  11 1 0 ADDI,  12 2 0 ADDI,
   0 0 MOVZ,  1 12 0 ADDI,  2 3 MOVZ,  3 MAP-ANON-PRIVATE LIT64,
   4 0 MOVN,  5 0 MOVZ,  NR-MMAP SYS,  A64ASM:C-CS fail BCOND,
   13 0 0 ADDI,  14 10 0 ADDI,  15 13 0 ADDI,
   11 12 CMP,  2 11 12 A64ASM:C-LS CSEL,
   whole LBL,
      2 8 CMPI,  A64ASM:C-LT tail BCOND,
      3 14 0 LDR,  3 skip CBZ,  3 15 0 STR,
      skip LBL,
      14 14 8 ADDI,  15 15 8 ADDI,  2 2 8 SUBI,  whole B,
   tail LBL,
      2 copied CBZ,
      3 14 0 LDRB,  3 15 0 STRB,
      14 14 1 ADDI,  15 15 1 ADDI,  2 2 1 SUBI,  tail B,
   copied LBL,
   0 10 0 ADDI,  1 11 0 ADDI,  NR-MUNMAP SYS,  A64ASM:C-CC done BCOND,
      0 13 0 ADDI,  1 12 0 ADDI,  NR-MUNMAP SYS,  fail B,
   done LBL,
   0 13 0 ADDI, ;
;package
;using
