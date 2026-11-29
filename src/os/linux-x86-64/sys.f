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
\ encoders do. Both packages are loaded before this file, which imports them
\ unrequired exactly as src/os/linux/sys.f names MOVZ, and SVC, from
\ src/arch/arm64/mnem.f; test/x86-64-emit.f reads every byte emitted here back
\ from that sink on an aarch64 host.
\
\ THE SYSCALL ARGUMENT REGISTERS are rdi, rsi, rdx, r10, r8 and r9, and the
\ number and the result are rax; the engine's x0..x5 order maps onto them in that
\ sequence. G-POP and G-PUSH therefore name x86_64 register numbers here.

require src/os/linux-flags.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f

using X64ASM
using X64CODE

$22 constant MAP-ANON-PRIVATE
$32 constant MAP-ANON-PRIVATE-FIXED
$21 constant MAP-ANON-SHARED          \ MAP_SHARED | MAP_ANONYMOUS
$31 constant MAP-ANON-SHARED-FIXED    \ the same | MAP_FIXED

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
38  constant NR-SETITIMER
97  constant NR-GETRLIMIT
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
1 constant CLOCK-MONOTONIC
3 constant RLIMIT-STACK
-1 constant RLIM-INFINITY

\ The longest interval in us setitimer arms as given: a tv_sec of 9223372036
\ or more saturates.
9223372035999999 constant OS-TIMER-MAX-USEC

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
: SYS, ( n -- )
   0 >R32 swap >IMM32 ASM-SINK ENC-MOV32-RI32   \ mov eax, #NR (zero-extends into rax)
   ASM-SINK ENC-SYSCALL                          \ syscall
   RCX -4096 >IMM32 ASM-SINK ENC-MOV-RI32        \ mov rcx, -4096
   RCX RAX ASM-SINK ENC-CMP-RR ;                 \ cmp rcx, rax -> CF = error

\ Zero a register with the two-byte 32-bit xor, which clears all 64 bits because
\ a 32-bit result zero-extends.
: ZERO-REG, ( r64 -- ) {: r:r64 :}
   r R64>N {: n:n :}
   n >R32 n >R32 ASM-SINK ENC-XOR32-RR ;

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

\ ---- runtime-emit syscall stencils -------------------------------------------
\ The MATCH bad-tag die is EMITTED into the user word, so its write+exit syscall
\ steps are baked here at engine-build time rather than assembled by SYS, at
\ build time. The die never inspects the write return, so the -errno
\ reconciliation SYS, adds is not needed.
\
\ A STENCIL IS A BYTE STRING because an x86_64 instruction is one to fifteen
\ bytes: `mov eax, imm32` is five and `syscall` is two, where every ARM64 stencil
\ is a single four-byte word. The bytes are written out here, as the aarch64
\ seam writes its instruction words out, and test/x86-64-emit.f pins each one
\ against both X64ASM's encoders and llvm-mc.
5 constant SYS-NR-STENCIL-BYTES          \ mov eax, imm32
2 constant SYS-SVC-STENCIL-BYTES         \ syscall

create SYS-WRITE-STENCIL SYS-NR-STENCIL-BYTES allot
create SYS-EXIT-STENCIL SYS-NR-STENCIL-BYTES allot
create SYS-SVC-STENCIL SYS-SVC-STENCIL-BYTES allot

: SYS-NR-STENCIL! ( n ^u8 -- )        \ B8 id, the immediate little-endian
   $B8 over c!
   over $FF and over 1 + c!
   over 8 rshift $FF and over 2 + c!
   over 16 rshift $FF and over 3 + c!
   swap 24 rshift $FF and swap 4 + c! ;

NR-WRITE SYS-WRITE-STENCIL SYS-NR-STENCIL!        \ llvm-mc: movl $1, %eax
NR-EXIT-GROUP SYS-EXIT-STENCIL SYS-NR-STENCIL!    \ llvm-mc: movl $231, %eax
$0F SYS-SVC-STENCIL c!                             \ llvm-mc: syscall
$05 SYS-SVC-STENCIL 1 + c!

: SYS-EMIT-WRITE ( -- str )  SYS-WRITE-STENCIL SYS-NR-STENCIL-BYTES >str ;
: SYS-EMIT-EXIT ( -- str )   SYS-EXIT-STENCIL SYS-NR-STENCIL-BYTES >str ;
: SYS-EMIT-SVC ( -- str )    SYS-SVC-STENCIL SYS-SVC-STENCIL-BYTES >str ;

\ ---- the kernel-argument translators -----------------------------------------
\ openat(AT_FDCWD, path, 0, 0). The path register is set before AT_FDCWD so a
\ caller may name rdi itself.
: OS-OPEN-RD ( n -- ) {: pathreg:n :}
   RSI pathreg >R64 ASM-SINK ENC-MOV-RR         \ mov rsi, path
   RDI AT-FDCWD >IMM32 ASM-SINK ENC-MOV-RI32    \ mov rdi, AT_FDCWD
   RDX ZERO-REG,                                 \ flags 0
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
