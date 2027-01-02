\ sys.f -- linux-x86-64 OS seam: syscall numbers and kernel argument constants.
\
\ The numbers are the x86_64 table, chosen against the argument shapes the
\ engine's primitives already build (src/habu/habu1.f BACCESS, BUNLINK, BRENAME,
\ BCHMOD, BSTAT64, BLSTAT64 and src/os/<target>/sys.f OS-OPEN-RD): each of those
\ loads AT_FDCWD and a flags register, so this seam names the *at* family -
\ faccessat, unlinkat, renameat, fchmodat, newfstatat, openat, mkdirat - exactly
\ as the aarch64 seam does, and never the legacy open/stat/access numbers that
\ take a different argument list. unlinkat serves both unlink and rmdir (with
\ AT_REMOVEDIR) and newfstatat serves both stat and lstat (with
\ AT_SYMLINK_NOFOLLOW), which is why one number appears twice in each pair.
\
\ THE INSTRUCTION EMITTERS BELOW ARE WRITTEN AGAINST TWO LAYERS AND ONE NAME.
\
\ ASM-SINK ( -- ^VEC:vector<u8> ) is the vector the code stream being emitted
\ appends into, package X64CODE's (src/arch/x86-64/icode.f). An x86_64
\ instruction has no value representation, so every X64ASM encoder takes that
\ sink as its last operand instead of returning a word the way the ARM64
\ encoders do.
\
\ THE SYSCALL ARGUMENT REGISTERS are rdi, rsi, rdx, r10, r8 and r9, and the
\ number and the result are rax; the engine's x0..x5 order maps onto them in that
\ sequence. G-POP and G-PUSH therefore name x86_64 register numbers here.

HB-TARGET-LINUX? HB-TARGET-X86-64? and ?TARGET
require src/os/linux-flags.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f

using X64ASM
using X64CODE

0 constant PROT-NONE
3 constant PROT-RW                    \ PROT_READ|PROT_WRITE
5 constant PROT-RX                    \ PROT_READ|PROT_EXEC
$22 constant MAP-ANON-PRIVATE
$32 constant MAP-ANON-PRIVATE-FIXED
\ The code region's pages, which both its views map: MAP_SHARED $01 |
\ MAP_ANONYMOUS $20 | MAP_NORESERVE $4000, charged as they are touched, and
\ with MAP_FIXED $10 at an exact address.
$4021 constant MAP-ANON-SHARED
$4031 constant MAP-ANON-SHARED-FIXED

\ MAP-DATA-RESERVE maps the DATA window: MAP_PRIVATE $02 | MAP_ANONYMOUS $20 |
\ MAP_NORESERVE $4000 | MAP_FIXED_NOREPLACE $100000. MAP_NORESERVE is Linux's
\ lazy anonymous memory under overcommit modes 0 and 1: the window is charged
\ only for touched pages, neither at mmap nor again at fork. NOREPLACE makes
\ "DATA-VA is free" a checked fact: an occupied range fails with EEXIST instead
\ of being replaced, which is why MAP_FIXED $10 (it overrides NOREPLACE) is not
\ in the set. A kernel before 4.17 treats NOREPLACE as a hint and may map
\ elsewhere; the boot's compare of the result with DATA-VA rejects that too.
$104022 constant MAP-DATA-RESERVE
\ MREMAP-MOVE-FIXED moves a mapping to an exact address, replacing what is
\ mapped there: MREMAP_MAYMOVE 1 | MREMAP_FIXED 2.
$3 constant MREMAP-MOVE-FIXED
\ MREMAP-MAYMOVE lets the kernel place the result anywhere: MREMAP_MAYMOVE 1.
$1 constant MREMAP-MAYMOVE

60  constant NR-EXIT
0   constant NR-READ
1   constant NR-WRITE
269 constant NR-ACCESS            \ faccessat(dirfd, path, mode, flags)
263 constant NR-UNLINK            \ unlinkat(dirfd, path, 0)
268 constant NR-CHMOD             \ fchmodat(dirfd, path, mode, flags)
16  constant NR-IOCTL
15  constant NR-SIGRETURN         \ rt_sigreturn
257 constant NR-OPEN              \ openat(dirfd, path, flags, mode)
3   constant NR-CLOSE
62  constant NR-KILL
109 constant NR-SETPGID
112 constant NR-SETSID
39  constant NR-GETPID
186 constant NR-GETTID
234 constant NR-TGKILL
434 constant NR-PIDFD-OPEN
436 constant NR-CLOSE-RANGE
293 constant NR-PIPE              \ pipe2(fds, flags)
13  constant NR-SIGACTION         \ rt_sigaction
14  constant NR-RT-SIGPROCMASK
10  constant NR-MPROTECT
11  constant NR-MUNMAP
25  constant NR-MREMAP
292 constant NR-DUP2              \ dup3(old, new, flags)
72  constant NR-FCNTL
222 constant NR-TIMER-CREATE
223 constant NR-TIMER-SETTIME
226 constant NR-TIMER-DELETE
302 constant NR-PRLIMIT64
2   constant RLIMIT-DATA
7   constant RLIMIT-NOFILE
131 constant NR-SIGALTSTACK
96  constant NR-GETTIMEOFDAY
228 constant NR-CLOCK-GETTIME
9   constant NR-MMAP
271 constant NR-POLL              \ ppoll(fds, n, timespec, sigmask, sigsetsize)
56  constant NR-SPAWN
56  constant NR-FORK              \ clone(SIGCHLD, 0, 0, 0, 0)
264 constant NR-RENAME            \ renameat(olddirfd, old, newdirfd, new)
258 constant NR-MKDIR             \ mkdirat(dirfd, path, mode)
263 constant NR-RMDIR             \ unlinkat(dirfd, path, AT_REMOVEDIR)
262 constant NR-STAT64            \ newfstatat(dirfd, path, statbuf, flags)
262 constant NR-LSTAT64           \ the same, with AT_SYMLINK_NOFOLLOW
5   constant NR-FSTAT64           \ fstat(fd, statbuf)
217 constant NR-GETDIRENTRIES64   \ getdents64
267 constant NR-READLINKAT
266 constant NR-SYMLINKAT
61  constant NR-WAIT4
59  constant NR-EXECVE
80  constant NR-CHDIR
231 constant NR-EXIT-GROUP

-100 constant AT-FDCWD
$100 constant AT-SYMLINK-NOFOLLOW
$200 constant AT-REMOVEDIR
0 constant CLOCK-REALTIME
1 constant CLOCK-MONOTONIC
4 constant SIGEV-THREAD-ID
1000000000 constant NSEC-PER-SEC   \ timer_settime rejects a tv_nsec at or above it
3 constant RLIMIT-STACK
-1 constant RLIM-INFINITY

\ ---- the trap ----------------------------------------------------------------
\ THE CARRY POLARITY IS CHOSEN, NOT TRANSLITERATED. Linux returns -errno in the
\ result register on both architectures, and the engine reconciles that into the
\ carry flag so SYS-PUSH and the process primitives can read one bit. The aarch64
\ seam spells the reconciliation `cmp x0, #-4095`, and ARM sets C on NO borrow,
\ so there C means "x0 is at or above -4095 unsigned", which is the error range.
\ x86 sets CF on BORROW, so `cmp rax, -4095` would set CF exactly when the call
\ SUCCEEDED and every C-CS consumer would read the flag upside down. Reversing
\ the operands restores the aarch64 predicate: with rcx = -4096,
\ `cmp rcx, rax` sets CF when rax is above -4096 unsigned, i.e. when rax is in
\ [-4095, -1], which is the error range again. CF set means error.
\
\ rcx is free for the comparison constant: `syscall` architecturally clobbers rcx
\ (it holds the return rip) and r11 (the saved rflags), so nothing live can be
\ sitting in either one after the trap.
: SYS-CALL, ( n -- )
   RAX swap IMM32,                               \ mov eax, #NR (zero-extends into rax)
   ASM-SINK ENC-SYSCALL ;                        \ syscall

: SYS-CARRY, ( -- )
   RCX -4096 >IMM32 ASM-SINK ENC-MOV-RI32        \ mov rcx, -4096
   RCX RAX ASM-SINK ENC-CMP-RR ;                 \ cmp rcx, rax -> CF = error

: SYS, ( n -- )  SYS-CALL,  SYS-CARRY, ;

\ ---- the runtime's OS calls ----------------------------------------------------
\ write(2): rdi the descriptor, rsi the address, rdx the length; rax and CF
\ answer as SYS, leaves them.
: OS-WRITE, ( -- )  NR-WRITE SYS, ;

\ Ends the process with status rdi: exit_group, so every thread ends with it.
\ Never returns: the ud2 tells a link's reach walk that control ends there.
: OS-EXIT, ( -- )  NR-EXIT-GROUP SYS-CALL,  UD2, ;

\ Blocks the calling thread for good: a ppoll of no descriptors and no timeout,
\ entered again whenever a signal handler returns. Clobbers rax, rcx, rdx, rsi,
\ rdi, r8, r10 and r11.
: OS-PARK, ( -- )
   LBL {: wait:label :}
   wait LBL,
   RDI ZERO-REG,  RSI ZERO-REG,  RDX ZERO-REG,  R10 ZERO-REG,  R8 ZERO-REG,
   NR-POLL SYS,  wait JMP, ;

\ rsi bytes in; rax their fresh read-write address, carry on failure.
: MAP-ANON, ( -- )
   RDI ZERO-REG,  RDX PROT-RW IMM32,
   R10 MAP-ANON-PRIVATE IMM32,
   R8 -1 >IMM32 ASM-SINK ENC-MOV-RI32  R9 ZERO-REG,
   NR-MMAP SYS, ;

\ n bytes no access may touch; rax their address, carry on failure.
: MAP-RESERVE, ( n -- ) {: len:n :}
   RDI ZERO-REG,
   RSI len IMM32,
   RDX 0 IMM32,
   R10 MAP-ANON-PRIVATE IMM32,
   R8 -1 >IMM32 ASM-SINK ENC-MOV-RI32  R9 ZERO-REG,
   NR-MMAP SYS, ;

\ rdi the address in; the n bytes there become read-write; rax the address,
\ carry on failure.
: MAP-COMMIT, ( n -- ) {: len:n :}
   RSI len IMM32,
   RDX PROT-RW IMM32,
   R10 MAP-ANON-PRIVATE-FIXED IMM32,
   R8 -1 >IMM32 ASM-SINK ENC-MOV-RI32  R9 ZERO-REG,
   NR-MMAP SYS, ;

\ rdi the address and rsi the length in: releases those bytes; rax 0, carry on
\ failure.
: UNMAP, ( -- )  NR-MUNMAP SYS, ;

\ rdi the address, rsi its bytes and rdx the new length in; rax the mapping's
\ address, perhaps moved, its first min(rsi, rdx) bytes kept, carry on failure.
: REMAP, ( -- )  R10 MREMAP-MAYMOVE IMM32,  NR-MREMAP SYS, ;

\ r(n) = this thread's tid. Clobbers rax, rcx and r11.
: OS-THREAD-HANDLE ( n -- ) {: reg:n :}
   NR-GETTID SYS,  reg >R64 RAX ASM-SINK ENC-MOV-RR ;

\ tgkill(getpid(), the tid in r(t), the signal in r(s)); s is not rsi.
\ Clobbers rax, rcx, rdx, rsi, rdi and r11.
: OS-SIGNAL-THREAD ( n n -- ) {: sigreg:n treg:n :}
   RSI treg >R64 ASM-SINK ENC-MOV-RR
   RDX sigreg >R64 ASM-SINK ENC-MOV-RR
   NR-GETPID SYS,  RDI RAX ASM-SINK ENC-MOV-RR
   NR-TGKILL SYS, ;

\ A tid holds no reference: nothing to give back.
: OS-THREAD-RELEASE ( n -- ) drop ;

: FRAME!, ( r64 n -- ) RSP swap MEM-OFF ASM-SINK ENC-MOV-MR ;

\ r(n) = a CLOCK_MONOTONIC timer that sends sig to this thread alone, or -errno;
\ its 4-byte id lands in a zeroed cell. Clobbers rax, rcx, rdx, rsi, rdi, r11.
: OS-TIMER-AIM ( n n -- ) {: sig:n reg:n :}
   NR-GETTID SYS,
   RSP 80 >IMM8 ASM-SINK ENC-SUB-RI8  RCX ZERO-REG,
   RCX 0 FRAME!,  RCX 64 FRAME!,  RAX 16 FRAME!,
   RCX SIGEV-THREAD-ID 32 lshift sig or IMM64,  RCX 8 FRAME!,
   RDI CLOCK-MONOTONIC IMM32,  RSI RSP ASM-SINK ENC-MOV-RR
   RDX RSP ASM-SINK ENC-MOV-RR  RDX 64 >IMM8 ASM-SINK ENC-ADD-RI8
   NR-TIMER-CREATE SYS,
   RCX RSP 64 MEM-OFF ASM-SINK ENC-MOV-RM  RCX RAX ASM-SINK ENC-OR-RR
   reg >R64 RCX ASM-SINK ENC-MOV-RR
   RSP 80 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ timer_settime(the timer in r(t), 0, one expiry ns in r(n) from now, NULL);
\ 0 disarms. n is not rdi. Clobbers rax, rcx, rdx, rsi, rdi, r10 and r11.
: OS-TIMER-ARM ( n n -- ) {: nsreg:n idreg:n :}
   RDI idreg >R64 ASM-SINK ENC-MOV-RR  RAX nsreg >R64 ASM-SINK ENC-MOV-RR
   RDX ZERO-REG,  RCX NSEC-PER-SEC IMM32,  RCX ASM-SINK ENC-DIV
   RSP 32 >IMM8 ASM-SINK ENC-SUB-RI8  RCX ZERO-REG,
   RCX 0 FRAME!,  RCX 8 FRAME!,  RAX 16 FRAME!,  RDX 24 FRAME!,
   RSI ZERO-REG,  RDX RSP ASM-SINK ENC-MOV-RR  R10 ZERO-REG,
   NR-TIMER-SETTIME SYS,
   RSP 32 >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ timer_delete(the timer in r(n)). Clobbers rax, rcx, rdi and r11.
: OS-TIMER-DROP ( n -- ) {: reg:n :}
   RDI reg >R64 ASM-SINK ENC-MOV-RR  NR-TIMER-DELETE SYS, ;

\ ---- the kernel-argument translators -----------------------------------------
\ openat(AT_FDCWD, path, O_CLOEXEC, 0): read-only and close-on-exec, so no
\ program a child execs holds it (O_CLOEXEC $80000, Linux
\ include/uapi/asm-generic/fcntl.h). The path register is set before AT_FDCWD
\ so a caller may name rdi itself.
: OS-OPEN-RD ( n -- ) {: pathreg:n :}
   RSI pathreg >R64 ASM-SINK ENC-MOV-RR         \ mov rsi, path
   RDI AT-FDCWD >IMM32 ASM-SINK ENC-MOV-RI32    \ mov rdi, AT_FDCWD
   RDX $80000 >IMM32 ASM-SINK ENC-MOV-RI32      \ flags O_CLOEXEC
   R10 ZERO-REG,                                 \ mode 0
   NR-OPEN SYS, ;

\ rax takes the Linux bit when src holds the BSD bit, with no branch. Clobbers
\ rcx and r11, which hold no VM register or syscall argument.
: OS-FLAG-BIT, ( r64 n n -- ) {: src:r64 srcbit:n dstbit:n :}
   RCX ZERO-REG,
   R11 dstbit >IMM32 ASM-SINK ENC-MOV-RI32      \ mov r11, the Linux bit
   src srcbit >IMM32 ASM-SINK ENC-TEST-RI32     \ test src, the BSD bit
   C-NE RCX R11 ASM-SINK ENC-CMOVCC             \ cmovne rcx, r11
   RAX RCX ASM-SINK ENC-OR-RR ;                 \ or rax, rcx

\ rsi's BSD-shaped open flags into rdx: the access mode as it is, each flag to
\ its Linux bit. Clobbers rax, rcx and r11, so stage other arguments first.
: OS-OPEN-FLAGS ( -- )
   RAX RSI ASM-SINK ENC-MOV-RR
   RAX LINUX-FLAGS:OPEN-KEPT >IMM8 ASM-SINK ENC-AND-RI8
   [: RSI -rot OS-FLAG-BIT, ;] LINUX-FLAGS:OPEN-PAIRS
   RDX RAX ASM-SINK ENC-MOV-RR ;

\ r10 carries mmap's flags both ways: the kept bits as they are, each flag to
\ its Linux bit. Clobbers rax, rcx and r11.
: OS-MMAP-FLAGS ( -- )
   RAX R10 ASM-SINK ENC-MOV-RR
   RAX LINUX-FLAGS:MMAP-KEPT >IMM8 ASM-SINK ENC-AND-RI8
   [: R10 -rot OS-FLAG-BIT, ;] LINUX-FLAGS:MMAP-PAIRS
   R10 RAX ASM-SINK ENC-MOV-RR ;

;using
;using
