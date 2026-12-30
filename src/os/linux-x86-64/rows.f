\ rows.f - the linux-x86-64 seam's system-call, FFI, task and profiler rows,
\ package X64KERNEL: SYSCALLS,, FFI,, TASK, and PROFILER, the emitters only
\ they call, and PRIMS-COMPLETE. The Windows seam gives these rows its own forms.
\
\ spawn-fds's child, which shares this process's memory until it execs, puts
\ every caught signal and SIGPIPE back to its default and takes the parent's
\ mask with BLOCKED's signals added, then setpgid(0, PGROUP) puts it in the
\ request's group, or setsid() in a session of its own where PGROUP is 0 and
\ PLACE is DETACHED. Each source is lifted to a fresh fd at or above the floor
\ in the cell past the request, in a scratch array on its stack's mapping,
\ before any slot is placed, dup3 with no flags places each one, a -1 slot is
\ closed, and then every fd at or above NFDS: the child closes what it does not
\ place before execve, for the reason habu1.f's note on spawn-fds's Linux child
\ gives. Then a DATA-LIMIT other than 0 becomes its
\ RLIMIT_DATA, soft and hard, through the frame's SPN-LIMIT pair. Then an
\ OPEN-FILES other than 0, at most the hard RLIMIT_NOFILE read and kept,
\ unsigned, becomes its soft one. Then, where LISTEN-PID is not 0, getpid's
\ decimal digits and a NUL are written there.
HB-TARGET-LINUX? HB-TARGET-X86-64? and ?TARGET
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/wl.f
require src/habu/spawn-abi.f
require src/habu/stack-abi.f
require src/habu/task-abi.f
require src/habu/prof-abi.f
require src/habu/fault-record.f
require src/habu/primitive-registry.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/linux-x86-64/sys.f
require src/os/linux-x86-64/proc-watch.f
require src/os/linux-x86-64/proc-control.f
require src/os/linux-x86-64/boot.f
require src/os/linux-x86-64/fault-frame.f
require src/habu/kernel-x64.f

package X64KERNEL
using X64ASM
using X64CODE
using X64RT

\ The twins of habu1.f's file, memory, time and identity bodies. A row pops its
\ arguments into the syscall registers, rdi rsi rdx r10 r8 r9 (the order
\ src/os/linux-x86-64/sys.f maps x0..x5 onto), stages the *at* family's
\ AT_FDCWD and flags, traps through SYS, and pushes through X64RT:SYS-PUSH: the
\ result, or -1 when the call failed.

1000000000 constant NS-PER-S

: AT-FDCWD, ( r64 -- ) AT-FDCWD >IMM32 ASM-SINK ENC-MOV-RI32 ;
: SYS-PUSH, ( n -- ) SYS, SYS-PUSH ;
: FS-SYS-PUSH, ( n -- ) SYS, FS-SYS-PUSH ;

: OPEN-ROW ( -- )                   \ ( path flags mode -- fd|-1 )
   R10 POP,  RSI POP,  RDI POP,
   OS-OPEN-FLAGS                    \ rsi's BSD-shaped flags into rdx
   RSI RDI ASM-SINK ENC-MOV-RR  RDI AT-FDCWD,
   NR-OPEN FS-SYS-PUSH, ;

\ ( addr len prot flags fd off -- addr|-1 ).
: MMAP-ROW ( -- )
   R9 POP,  R8 POP,  R10 POP,  RDX POP,  RSI POP,  RDI POP,
   OS-MMAP-FLAGS
   NR-MMAP SYS-PUSH, ;

\ Bit 0 of each byte of rax, gathered into its low byte, byte k's at bit k,
\ by the multiplier in r9; rcx is lost.
: RESIDENT-BITS, ( -- )
   RCX $0101010101010101 IMM64,  RAX RCX ASM-SINK ENC-AND-RR
   RAX R9 ASM-SINK ENC-IMUL-RR  RAX 56 >IMM8 ASM-SINK ENC-SHR-RI8 ;

\ ( addr len -- bits|-1 ): mincore is syscall 27
\ (arch/x86/entry/syscalls/syscall_64.tbl).
: MINCORE-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   RSI POP,  RDI POP,
   RSP 64 >IMM8 ASM-SINK ENC-SUB-RI8  RAX ZERO-REG,
   8 0 ?do RAX RSP i CELL * MEM-OFF ASM-SINK ENC-MOV-MR loop
   RDX RSP ASM-SINK ENC-MOV-RR
   27 SYS,  C-B failed JCC,
   R8 ZERO-REG,  R9 $0102040810204080 IMM64,
   8 0 ?do
      RAX RSP i CELL * MEM-OFF ASM-SINK ENC-MOV-RM  RESIDENT-BITS,
      i 0<> if RAX i 8 * >IMM8 ASM-SINK ENC-SHL-RI8 then
      R8 RAX ASM-SINK ENC-OR-RR
   loop
   RAX R8 ASM-SINK ENC-MOV-RR  done JMP,
   failed X64CODE:LBL,  RAX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   RSP 64 >IMM8 ASM-SINK ENC-ADD-RI8  0 G-PUSH ;

\ newfstatat writes the x86-64 struct stat, whose st_mode sits at 24 behind
\ three u64s where aarch64's sits at 16; the size and the two times sit where
\ aarch64's do. The fix rewrites the layout src/lib/fs.f reads, as habu1.f
\ LINUX-STAT-FIX does: the mode at 4, the modification time at 48 and 56, the
\ change time at 64 and 72 and the size at 96. Every field is loaded before
\ one is stored, since the size and the modification time trade places.
: STAT-FIX, ( r64 -- ) {: buf:r64 :}
   1 >R32 buf 24 MEM-OFF ASM-SINK ENC-MOV32-RM
   1 >R32 buf 4 MEM-OFF ASM-SINK ENC-MOV32-MR
   RSI buf 48 MEM-OFF ASM-SINK ENC-MOV-RM
   RDI buf 88 MEM-OFF ASM-SINK ENC-MOV-RM
   R8 buf 96 MEM-OFF ASM-SINK ENC-MOV-RM
   R9 buf 104 MEM-OFF ASM-SINK ENC-MOV-RM
   R10 buf 112 MEM-OFF ASM-SINK ENC-MOV-RM
   RSI buf 96 MEM-OFF ASM-SINK ENC-MOV-MR
   RDI buf 48 MEM-OFF ASM-SINK ENC-MOV-MR
   R8 buf 56 MEM-OFF ASM-SINK ENC-MOV-MR
   R9 buf 64 MEM-OFF ASM-SINK ENC-MOV-MR
   R10 buf 72 MEM-OFF ASM-SINK ENC-MOV-MR ;

\ ( path buf -- 0|-1 ) through newfstatat with the flags n. The buffer is still
\ in rdx after the trap, and the fix runs only when the row pushed 0.
: STAT-ROW ( n n -- ) {: nr:n flags:n :}
   X64CODE:LBL {: done:label :}
   RDX POP,  RSI POP,  RDI AT-FDCWD,  R10 flags IMM32,
   nr FS-SYS-PUSH,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RDX STAT-FIX,
   done X64CODE:LBL, ;

\ ( path -- fd|-1 ) openat(AT_FDCWD, path, flags, 0), read-only with the flags.
: OPEN-AT-ROW ( n -- ) {: flags:n :}
   RSI POP,  RDI AT-FDCWD,  RDX flags IMM32,  R10 ZERO-REG,
   NR-OPEN FS-SYS-PUSH, ;

\ ( fd buf -- 0|-1 ) through fstat, the fix as STAT-ROW's, from the buffer
\ still in rsi after the trap.
: FSTAT-ROW ( -- )
   X64CODE:LBL {: done:label :}
   RSI POP,  RDI POP,
   NR-FSTAT64 FS-SYS-PUSH,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE done JCC,
   RDX RSI ASM-SINK ENC-MOV-RR  RDX STAT-FIX,
   done X64CODE:LBL, ;

: GTOD ( n -- mem ) {: off:n :} DATA-REG GTOD-SCRATCH off + MEM-OFF ;

\ A time call cannot fail with the arguments these rows give it. One that does
\ stops on ud2, as habu1.f's twins stop on brk.
: TIME-CHECK, ( -- )
   X64CODE:LBL {: ok:label :}
   RAX RAX ASM-SINK ENC-TEST-RR  C-E ok JCC,
   UD2,
   ok X64CODE:LBL, ;

: EPOCH-ROW ( -- )                  \ ( -- seconds ) gettimeofday's seconds
   RDI 0 GTOD ASM-SINK ENC-LEA  RSI ZERO-REG,
   NR-GETTIMEOFDAY SYS,  TIME-CHECK,
   RAX 0 GTOD ASM-SINK ENC-MOV-RM  0 G-PUSH ;

16 constant TIMESPEC-BYTES           \ seconds, then nanoseconds

\ ( -- ns ) libc's clock_gettime, the vDSO. With r13 zeroed in the profiler's
\ sampler, the GOT comes through the main DATA and the timespec is on the stack.
: CLOCK-ROW ( n -- ) {: clock:n :}
   RAX SHARED-DATA,  RAX RAX RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   s" clock_gettime" GOT-ENTRY,
   RSP TIMESPEC-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RDI clock IMM32,  RSI RSP ASM-SINK ENC-MOV-RR
   C-CALL,
   RAX R64>N >R32 RAX R64>N >R32 ASM-SINK ENC-MOV32-RR  TIME-CHECK, \ an int: eax alone
   RAX RSP 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX NS-PER-S >IMM32 ASM-SINK ENC-IMUL-RRI32
   RAX RSP CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RSP TIMESPEC-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   0 G-PUSH ;

\ ( -- ns ) CLOCK_MONOTONIC, the timers' clock.
: MONO-ROW ( -- ) CLOCK-MONOTONIC CLOCK-ROW ;

\ ( -- ns )
: EPOCH-NS-ROW ( -- ) CLOCK-REALTIME CLOCK-ROW ;

\ 4096 is Linux's PATH_MAX: the most realpath writes at RP-BUF, its NUL included.
0 constant RP-DST
8 constant RP-CAP
16 constant RP-BUF
RP-BUF 4096 + constant RP-FRAME

: RP ( n -- mem ) RSP swap MEM-OFF ;

\ ( pathz dst capacity -- length | -1 | -2 )
: REALPATH-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: short:label failed:label done:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: count:label counted:label copy:label :}
   RDX POP,  RSI POP,  RDI POP,
   RSP $1000 >IMM32 ASM-SINK ENC-SUB-RI32
   \ x86-64 glibc guards a task's stack with one 4 KiB page: the store touches
   \ it before the frame reaches past it.
   RDI 0 RP ASM-SINK ENC-MOV-MR
   RSP RP-FRAME $1000 - >IMM32 ASM-SINK ENC-SUB-RI32
   RSI RP-DST RP ASM-SINK ENC-MOV-MR
   RDX RP-CAP RP ASM-SINK ENC-MOV-MR
   RDX RDX ASM-SINK ENC-TEST-RR  C-LE short JCC,
   s" realpath" LIBC-ENTRY,
   RSI RP-BUF RP ASM-SINK ENC-LEA  C-CALL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E failed JCC,
   RCX RP-BUF RP ASM-SINK ENC-LEA  RDX ZERO-REG,
   count X64CODE:LBL,
   R8 RCX MEM-AT ASM-SINK ENC-MOVZX-8-RM
   R8 R8 ASM-SINK ENC-TEST-RR  C-E counted JCC,
   RCX ASM-SINK ENC-INC  RDX ASM-SINK ENC-INC  count JMP,
   counted X64CODE:LBL,
   RDX RP-CAP RP ASM-SINK ENC-CMP-RM  C-AE short JCC,
   RSI RP-BUF RP ASM-SINK ENC-LEA
   RDI RP-DST RP ASM-SINK ENC-MOV-RM
   RCX RDX ASM-SINK ENC-MOV-RR  RCX ASM-SINK ENC-INC
   copy X64CODE:LBL,
   R8 RSI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   8 >R8 RDI MEM-AT ASM-SINK ENC-MOV8-MR
   RSI ASM-SINK ENC-INC  RDI ASM-SINK ENC-INC
   RCX ASM-SINK ENC-DEC  C-NE copy JCC,
   RAX RDX ASM-SINK ENC-MOV-RR  done JMP,
   short X64CODE:LBL,
   RAX -2 >IMM32 ASM-SINK ENC-MOV-RI32  done JMP,
   failed X64CODE:LBL,
   RAX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   RSP RP-FRAME >IMM32 ASM-SINK ENC-ADD-RI32
   0 G-PUSH ;

: CALLOC-ROW ( -- )
   RSI POP,  RDI POP,  s" calloc" LIBC-ENTRY,  C-CALL,  RAX PUSH, ;

: REALLOC-ROW ( -- )
   RSI POP,  RDI POP,  s" realloc" LIBC-ENTRY,  C-CALL,  RAX PUSH, ;

: FREE-ROW ( -- )   RDI POP,  s" free" LIBC-ENTRY,  C-CALL, ;

\ ( -- ^u32 ) glibc's errno location for the calling thread.
: ERRNO-CELL-ROW ( -- )   s" __errno_location" LIBC-ENTRY,  C-CALL,  RAX PUSH, ;

\ ( n ^u8 n -- n ) glibc's XSI strerror_r; its int result widened to a cell.
: STRERROR-R-ROW ( -- )
   RDX POP,  RSI POP,  RDI POP,  s" __xpg_strerror_r" LIBC-ENTRY,  C-CALL,
   RAX RAX R64>N >R32 ASM-SINK ENC-MOVSXD-RR  RAX PUSH, ;

\ The twins of habu1.f's Linux process bodies. A failure answers -1, except
\ pipe's, fcntl's, poll's and spawn-fds's -errno.

17 constant CLONE-SIGCHLD           \ SIGCHLD at exit, nothing shared
$80000 constant PIPE-CLOEXEC        \ O_CLOEXEC
1030 constant F-DUPFD-CLOEXEC
2 constant F-SETFD
3 constant SPAWN-MIN-FD             \ the lowest the pipe's write end may sit
13 constant SIGPIPE
0 constant SIG-DFL
8 constant SIGSET-BYTES
1000 constant MS-PER-S
1000000 constant NS-PER-MS

\ The spawn frame on the machine stack: SPAWN,'s seven arguments, -1 in the
\ directory or a descriptor cell for none, or spawn-fds's request.
0 constant SPN-PATH
8 constant SPN-ARGV
16 constant SPN-ENV
24 constant SPN-CWD
32 constant SPN-IN
40 constant SPN-OUT
48 constant SPN-ERR
SPAWN-ABI:BYTES CELL + constant SPN-PIPE-R  \ past spawn-fds's lift floor cell
SPN-PIPE-R 4 + constant SPN-PIPE-W          \ pipe2's two u32 descriptors
SPN-PIPE-R CELL + constant SPN-BYTE         \ the child's failure byte
SPN-BYTE CELL + constant SPN-PID
SPN-PID CELL + constant SPN-STATUS          \ wait4's u32 status
SPN-STATUS CELL + constant SPN-ARGV0        \ the default argv: the path, then 0
SPN-ARGV0 2 CELL * + constant SPN-ENVP0     \ the default envp: 0
SPN-ENVP0 CELL + constant SPN-LIMIT         \ spawn-fds's child's struct rlimit
SPN-LIMIT 2 CELL * + constant SPN-STACK     \ spawn-fds's child's stack mapping
SPN-STACK CELL + constant SPN-MASK          \ the parent's signal mask
SPN-MASK CELL + constant SPN-ACTION         \ the child's struct sigaction
SPN-ACTION 4 CELL * + 15 + -16 and constant SPN-FRAME

: FRAME@, ( r64 n -- ) RP ASM-SINK ENC-MOV-RM ;
: FRAME32@, ( r64 n -- ) {: r:r64 off:n :} r R64>N >R32 off RP ASM-SINK ENC-MOV32-RM ;
: FRAME32!, ( r64 n -- ) {: r:r64 off:n :} r R64>N >R32 off RP ASM-SINK ENC-MOV32-MR ;
: FRAME-AT, ( r64 n -- ) RP ASM-SINK ENC-LEA ;
: MINUS-1, ( r64 -- ) -1 >IMM32 ASM-SINK ENC-MOV-RI32 ;

\ clone(SIGCHLD, 0, 0, 0, 0): x86-64's order puts child_tid before tls where
\ aarch64's puts tls first, and both are 0.
: CLONE-ARGS, ( -- )
   RDI CLONE-SIGCHLD IMM32,  RSI ZERO-REG,  RDX ZERO-REG,  R10 ZERO-REG,  R8 ZERO-REG, ;

\ Copy the used region into the fresh region's RW view before clone: the
\ pending record, retired records and code above CP they name, by main's high-water.
: FORK-COPY, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: scan:label next:label span:label scanned:label :}
   X64ASM:R10 SHARED-DATA,
   X64ASM:RCX X64ASM:R10 NDICT-HW-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RAX NDICT-REG 1 X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:RCX X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-B X64ASM:RCX X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-CMOVCC
   X64ASM:RAX DICT-CAP IMM32,
   X64ASM:RCX X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-A X64ASM:RCX X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-CMOVCC
   X64ASM:RCX X64ASM:RCX DREC X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-IMUL-RRI8
   X64ASM:RSI DBASE@,  X64ASM:RDI 0 FRAME@,
   X64CODE:ASM-SINK X64ASM:ENC-REP-MOVSB
   X64ASM:R9 CP-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:R10 X64ASM:R10 NDICT-HW-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R10 NDICT-REG X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-B X64ASM:R10 NDICT-REG X64CODE:ASM-SINK X64ASM:ENC-CMOVCC
   X64ASM:RCX ZERO-REG,
   scan X64CODE:LBL,
   RCX R10 ASM-SINK ENC-CMP-RR  C-AE scanned JCC,
   R8 RCX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   R8 DBASE-AT ASM-SINK ENC-ADD-RM
   RDX R8 REC-WID MEM-OFF ASM-SINK ENC-MOV-RM
   RDX WL:RETIRED >IMM8 ASM-SINK ENC-CMP-RI8  C-E span JCC,
   RDX RDX ASM-SINK ENC-TEST-RR  C-S next JCC,
   span X64CODE:LBL,
   RAX R8 REC-CODE MEM-OFF ASM-SINK ENC-MOV-RM
   RDX R8 REC-CODE CELL + MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDX ASM-SINK ENC-ADD-RR
   R9 RAX ASM-SINK ENC-CMP-RR  C-B R9 RAX ASM-SINK ENC-CMOVCC
   next X64CODE:LBL,
   RCX ASM-SINK ENC-INC  scan JMP,
   scanned X64CODE:LBL,
   X64ASM:R9 7 X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-ADD-RI8
   X64ASM:R9 -8 X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-AND-RI8
   X64ASM:RSI DBASE@,  X64ASM:RSI X64ASM:RSI CFSTK-OFF X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:RCX X64ASM:R9 X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  X64ASM:RCX X64ASM:RSI X64CODE:ASM-SINK X64ASM:ENC-SUB-RR
   X64ASM:RDI 0 FRAME@,  X64ASM:RDI CFSTK-OFF X64ASM:>IMM32 X64CODE:ASM-SINK X64ASM:ENC-ADD-RI32
   X64CODE:ASM-SINK X64ASM:ENC-REP-MOVSB ;

\ The parent fills a fresh shared region before clone and unmaps it after;
\ the child moves its RW view to the alias and its RX view over its own.
: FORK, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: unmap:label failed:label parent:label dead:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: plain:label done:label out:label :}
   RSP 16 >IMM8 ASM-SINK ENC-SUB-RI8            \ [0] the RW view, [8] the RX view
   RAX REGION-ALIAS:DELTA-CELL CELL@,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E plain JCC,
   RDI ZERO-REG,  MAP-ANON-SHARED failed X64BOOT:REGION-PAIR,
   RDI 0 FRAME!,  R8 8 FRAME!,
   FORK-COPY,
   CLONE-ARGS,  NR-FORK SYS,  C-B unmap JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE parent JCC,
   RDI 0 FRAME@,  RSI REGION IMM32,  RDX REGION IMM32,  R10 MREMAP-MOVE-FIXED IMM32,
   R8 DBASE@,  R8 WRITE-ALIAS,
   NR-MREMAP SYS,  C-B dead JCC,
   RDI 8 FRAME@,  R8 DBASE@,
   NR-MREMAP SYS,  C-B dead JCC,
   RAX ZERO-REG,  done JMP,
   dead X64CODE:LBL,
   S\" hb: fork: cannot map the child's own region\n" EXIT-STATUS:SYSTEM STDERR-EXIT,
   unmap X64CODE:LBL,
   RAX MINUS-1,
   parent X64CODE:LBL,
   R10 RAX ASM-SINK ENC-MOV-RR
   RDI 0 FRAME@,  RSI REGION IMM32,  NR-MUNMAP SYS,
   RDI 8 FRAME@,  NR-MUNMAP SYS,
   RAX R10 ASM-SINK ENC-MOV-RR  done JMP,
   plain X64CODE:LBL,
   CLONE-ARGS,  NR-FORK SYS,  C-AE done JCC,
   failed X64CODE:LBL,
   RAX MINUS-1,
   done X64CODE:LBL,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE out JCC,
   RDX SHARED-DATA,
   RAX RDX EXIT-OWNER-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   out X64CODE:LBL,
   RSP 16 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX PUSH, ;

: CLOSE-SLOT, ( n -- ) {: off:n :}  RDI off FRAME32@,  NR-CLOSE SYS, ;

\ Move the pipe's write end to the fd in rdx or above, as LINUX-SPAWN-LIFT-W
\ does, so no descriptor the child places can replace it. syscall keeps r8.
: SPAWN-LIFT-W, ( label -- ) {: fail:label :}
   X64CODE:LBL {: high:label :}
   RDI SPN-PIPE-W FRAME32@,
   RDI RDX ASM-SINK ENC-CMP-RR  C-GE high JCC,
   RSI F-DUPFD-CLOEXEC IMM32,  NR-FCNTL SYS,  C-B fail JCC,
   R8 RAX ASM-SINK ENC-MOV-RR
   SPN-PIPE-W CLOSE-SLOT,
   R8 SPN-PIPE-W FRAME32!,
   high X64CODE:LBL, ;

\ The four stdio spawns lift it above the three stdio descriptors.
: SPAWN-PREP-W, ( label -- )  RDX SPAWN-MIN-FD IMM32,  SPAWN-LIFT-W, ;

\ Put the descriptor in the frame cell on fd n, as LINUX-DUP2-FD: dup3 it
\ there, or, when it is n itself, clear the close-on-exec flag a dup3 would
\ have cleared. A negative descriptor leaves n alone.
: CHILD-DUP, ( n n label -- ) {: off:n fd:n fail:label :}
   X64CODE:LBL X64CODE:LBL {: skip:label keep:label :}
   RDI off FRAME@,
   RDI RDI ASM-SINK ENC-TEST-RR  C-S skip JCC,
   RDI fd >IMM8 ASM-SINK ENC-CMP-RI8  C-E keep JCC,
   RSI fd IMM32,  RDX ZERO-REG,  NR-DUP2 SYS,  C-B fail JCC,
   skip JMP,
   keep X64CODE:LBL,
   RSI F-SETFD IMM32,  RDX ZERO-REG,  NR-FCNTL SYS,  C-B fail JCC,
   skip X64CODE:LBL, ;

\ Close every fd above 2 but the exec-failure pipe's write end, at
\ SPAWN-MIN-FD or above, the stdio sources among them, for the reason habu1.f's
\ LINUX-SPAWN-CLOSE-REST gives.
: CLOSE-REST, ( label -- ) {: fail:label :}
   X64CODE:LBL {: done:label :}
   RDI SPN-PIPE-W FRAME32@,  RDI ASM-SINK ENC-INC  RSI MINUS-1,  RDX ZERO-REG,
   NR-CLOSE-RANGE SYS,  C-B fail JCC,
   RSI SPN-PIPE-W FRAME32@,  RSI SPAWN-MIN-FD >IMM8 ASM-SINK ENC-CMP-RI8  C-E done JCC,
   RDI SPAWN-MIN-FD IMM32,  RSI ASM-SINK ENC-DEC  RDX ZERO-REG,
   NR-CLOSE-RANGE SYS,  C-B fail JCC,
   done X64CODE:LBL, ;

\ SIGPIPE's disposition becomes its default, by a struct sigaction on the stack.
\ CF answers as SYS, leaves it: the lea that frees the stack keeps it.
: SIGPIPE-DEFAULT, ( -- )
   RAX ZERO-REG,
   RAX ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH
   RAX SIG-DFL IMM32,  RAX ASM-SINK ENC-PUSH
   RDI SIGPIPE IMM32,  RSI RSP ASM-SINK ENC-MOV-RR  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM32,
   NR-SIGACTION SYS,
   RSP 4 CELL * FRAME-AT, ;

\ An ignored disposition survives execve, so a child sets SIGPIPE's default.
: CHILD-SIGPIPE, ( label -- ) {: fail:label :}
   SIGPIPE-DEFAULT,  C-B fail JCC, ;

\ A failed step, execve included, writes one byte to the pipe and exits
\ EXIT-STATUS:EXEC; the pipe is O_CLOEXEC, so an execve that works writes none.
: SPAWN-CHILD, ( -- )
   X64CODE:LBL X64CODE:LBL {: fail:label nocwd:label :}
   SPN-PIPE-R CLOSE-SLOT,
   fail CHILD-SIGPIPE,
   RDI ZERO-REG,  RSI ZERO-REG,  NR-SETPGID SYS,  C-B fail JCC,
   RDI SPN-CWD FRAME@,  RDI RDI ASM-SINK ENC-TEST-RR  C-S nocwd JCC,
   NR-CHDIR SYS,  C-B fail JCC,
   nocwd X64CODE:LBL,
   SPN-IN 0 fail CHILD-DUP,  SPN-OUT 1 fail CHILD-DUP,  SPN-ERR 2 fail CHILD-DUP,
   fail CLOSE-REST,
   RDI SPN-PATH FRAME@,  RSI SPN-ARGV FRAME@,  RDX SPN-ENV FRAME@,
   NR-EXECVE SYS,
   fail X64CODE:LBL,
   RAX 1 IMM32,  RAX SPN-BYTE FRAME!,
   RDI SPN-PIPE-W FRAME32@,  RSI SPN-BYTE FRAME-AT,  RDX 1 IMM32,  NR-WRITE SYS,
   EXIT-STATUS:EXEC EXIT-GROUP, ;

\ LINUX-SPAWN-PARENT, with the child's pid in rax: read the pipe once. End of
\ file is an execve that worked, and rax becomes the pid; a byte or a failed
\ read is a child that failed, which is reaped, and rax becomes -1.
: SPAWN-PARENT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: failed:label ok:label done:label :}
   RAX SPN-PID FRAME!,
   SPN-PIPE-W CLOSE-SLOT,
   RDI SPN-PIPE-R FRAME32@,  RSI SPN-BYTE FRAME-AT,  RDX 1 IMM32,  NR-READ SYS,
   C-B failed JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E ok JCC,
   failed X64CODE:LBL,
   SPN-PIPE-R CLOSE-SLOT,
   RDI SPN-PID FRAME@,  RSI SPN-STATUS FRAME-AT,  RDX ZERO-REG,  R10 ZERO-REG,
   NR-WAIT4 SYS,
   RAX MINUS-1,  done JMP,
   ok X64CODE:LBL,
   SPN-PIPE-R CLOSE-SLOT,
   RAX SPN-PID FRAME@,
   done X64CODE:LBL, ;

\ The twin of habu1.f LINUX-SPAWN over the frame at rsp: rax becomes the
\ child's pid, or -1 when the pipe, the clone or any step of the child failed.
: SPAWN, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: child:label closefail:label fail:label done:label :}
   RDI SPN-PIPE-R FRAME-AT,  RSI PIPE-CLOEXEC IMM32,  NR-PIPE SYS,  C-B fail JCC,
   closefail SPAWN-PREP-W,
   CLONE-ARGS,  NR-SPAWN SYS,  C-B closefail JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E child JCC,
   SPAWN-PARENT,  done JMP,
   child X64CODE:LBL,
   SPAWN-CHILD,
   closefail X64CODE:LBL,
   SPN-PIPE-R CLOSE-SLOT,  SPN-PIPE-W CLOSE-SLOT,
   fail X64CODE:LBL,
   RAX MINUS-1,
   done X64CODE:LBL, ;

\ close_range takes 32-bit numbers, so a number above the largest becomes ~0U.
: CLOSE-RANGE-ROW ( -- )
   RSI POP,  RDI POP,
   RCX $FFFFFFFF IMM64,  RSI RCX ASM-SINK ENC-CMP-RR
   C-A RSI RCX ASM-SINK ENC-CMOVCC
   RDI RCX ASM-SINK ENC-CMP-RR  C-A RDI RCX ASM-SINK ENC-CMOVCC
   RDX ZERO-REG,  NR-CLOSE-RANGE FS-SYS-PUSH, ;

\ spawn-fds over the same frame: the child stores its errno in its copy of
\ SPN-BYTE's cell. The child shares this process's memory, as habu1.f's note
\ "spawn-fds on Linux" says, after glibc's posix_spawn
\ (sysdeps/unix/sysv/linux/spawni.c): the frame is copied to the top of a
\ stack of its own, its lifted descriptors' array sits on the same mapping
\ above the frame, and the parent's thread has every signal blocked from
\ before the clone until the child has exec'd or exited.
22 constant SPAWN-EINVAL
2 constant SIG-SETMASK
1 constant SIG-IGN
64 constant SIG-LAST
$20000 constant MAP-STACK
$4111 constant CLONE-VFORK              \ CLONE_VM | CLONE_VFORK | SIGCHLD
\ The child's stack: the frame at its top, at most 32 bytes below it, and no
\ handler ever runs on it.
4096 constant SPAWN-STACK-BYTES

: NFDS@, ( r64 -- ) SPAWN-ABI:NFDS FRAME@, ;

\ rsi the child's stack mapping's length: SPAWN-STACK-BYTES, then NFDS cells.
: SPAWN-STACK-LEN, ( -- )
   RSI NFDS@,  RSI 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RSI SPAWN-STACK-BYTES >IMM32 ASM-SINK ENC-ADD-RI32 ;

\ Maps the child's stack, kept at SPN-STACK; rax and CF answer as SYS,.
: SPAWN-MAP-STACK, ( -- )
   SPAWN-STACK-LEN,
   RDI ZERO-REG,  RDX PROT-RW IMM32,  R10 MAP-ANON-PRIVATE MAP-STACK or IMM32,
   R8 MINUS-1,  R9 ZERO-REG,  NR-MMAP SYS,
   RAX SPN-STACK FRAME!, ;

: SPAWN-UNMAP-STACK, ( -- )
   RDI SPN-STACK FRAME@,  SPAWN-STACK-LEN,  NR-MUNMAP SYS, ;

\ Blocks every signal on this thread, its mask kept at SPN-MASK, the full set
\ staged in SPN-ACTION's first cell; rax and CF answer as SYS,.
: SPAWN-BLOCK-ALL, ( -- )
   RAX MINUS-1,  RAX SPN-ACTION FRAME!,
   RDI SIG-SETMASK IMM32,  RSI SPN-ACTION FRAME-AT,  RDX SPN-MASK FRAME-AT,
   R10 SIGSET-BYTES IMM32,  NR-RT-SIGPROCMASK SYS, ;

\ The thread's mask becomes the one at SPN-MASK; rax and CF answer as SYS,.
: SPAWN-SET-MASK, ( -- )
   RDI SIG-SETMASK IMM32,  RSI SPN-MASK FRAME-AT,  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM32,  NR-RT-SIGPROCMASK SYS, ;

\ Copies the frame to the top of the child's stack and clones the child onto
\ it: clone(CLONE_VM | CLONE_VFORK | SIGCHLD, its sp, 0, 0, 0).
: SPAWN-CLONE, ( -- )
   RDI SPN-STACK FRAME@,
   RDI SPAWN-STACK-BYTES SPN-FRAME - >IMM32 ASM-SINK ENC-ADD-RI32
   R8 RDI ASM-SINK ENC-MOV-RR
   RSI RSP ASM-SINK ENC-MOV-RR  RCX SPN-FRAME IMM32,
   ASM-SINK ENC-REP-MOVSB
   RDI CLONE-VFORK IMM32,  RSI R8 ASM-SINK ENC-MOV-RR
   RDX ZERO-REG,  R10 ZERO-REG,  R8 ZERO-REG,
   NR-SPAWN SYS, ;

\ Every caught signal's disposition becomes its default, read and written
\ through SPN-ACTION; an ignored or default one stays. syscall keeps r8.
: SPAWN-DEFAULTS, ( label -- ) {: fail:label :}
   X64CODE:LBL X64CODE:LBL {: top:label next:label :}
   R8 1 IMM32,
   top X64CODE:LBL,
   RDI R8 ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  RDX SPN-ACTION FRAME-AT,
   R10 SIGSET-BYTES IMM32,  NR-SIGACTION SYS,  C-B fail JCC,
   RAX SPN-ACTION FRAME@,
   RAX SIG-IGN >IMM8 ASM-SINK ENC-CMP-RI8  C-BE next JCC,
   RAX SIG-DFL IMM32,  RAX SPN-ACTION FRAME!,
   RDI R8 ASM-SINK ENC-MOV-RR  RSI SPN-ACTION FRAME-AT,  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM32,  NR-SIGACTION SYS,  C-B fail JCC,
   next X64CODE:LBL,
   R8 ASM-SINK ENC-INC
   R8 SIG-LAST >IMM8 ASM-SINK ENC-CMP-RI8  C-BE top JCC, ;

\ The parent's mask, BLOCKED's signals added, becomes the child's.
: SPAWN-CHILD-MASK, ( label -- ) {: fail:label :}
   RAX SPN-MASK FRAME@,  RAX SPAWN-ABI:BLOCKED RP ASM-SINK ENC-OR-RM
   RAX SPN-MASK FRAME!,
   SPAWN-SET-MASK,  C-B fail JCC, ;

\ rax's decimal digits and a NUL, written at LISTEN-PID: counted first, then
\ written from the last. Clobbers rax rcx rdx rsi r8.
: SPAWN-PID-DIGITS, ( -- )
   X64CODE:LBL {: count:label :}
   R8 RAX ASM-SINK ENC-MOV-RR  RSI SPAWN-ABI:LISTEN-PID FRAME@,  RCX 10 IMM32,
   count X64CODE:LBL,
   RDX ZERO-REG,  RCX ASM-SINK ENC-DIV  RSI ASM-SINK ENC-INC
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE count JCC,
   RDX ZERO-REG,  RDX R64>N >R8 RSI MEM-AT ASM-SINK ENC-MOV8-MR
   RAX R8 ASM-SINK ENC-MOV-RR  DIGITS, ;

\ spawn-fds's child, through the header's steps. A failing step stores its
\ errno at SPN-BYTE, on the stack's mapping the parent reads, and exits
\ EXIT-STATUS:EXEC.
: SPAWN-FDS-CHILD, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: fail:label nocwd:label lift:label keep:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: lifted:label place:label shut:label placed:label :}
   X64CODE:LBL {: next:label :}
   X64CODE:LBL X64CODE:LBL {: unlimited:label nofiles:label :}
   X64CODE:LBL X64CODE:LBL {: group:label joined:label :}
   X64CODE:LBL {: nopid:label :}
   fail SPAWN-DEFAULTS,
   fail CHILD-SIGPIPE,
   fail SPAWN-CHILD-MASK,
   RSI SPAWN-ABI:PGROUP FRAME@,  RSI RSI ASM-SINK ENC-TEST-RR  C-NE group JCC,
   RAX SPAWN-ABI:PLACE FRAME@,
   RAX SPAWN-ABI:DETACHED >IMM8 ASM-SINK ENC-CMP-RI8  C-NE group JCC,
   NR-SETSID SYS,  C-B fail JCC,  joined JMP,
   group X64CODE:LBL,
   RDI ZERO-REG,  NR-SETPGID SYS,  C-B fail JCC,
   joined X64CODE:LBL,
   RDI SPAWN-ABI:CWD FRAME@,  RDI RDI ASM-SINK ENC-TEST-RR  C-E nocwd JCC,
   NR-CHDIR SYS,  C-B fail JCC,
   nocwd X64CODE:LBL,
   R9 SPN-FRAME FRAME-AT,  R8 SPAWN-ABI:FDS FRAME@,  R10 NFDS@,
   lift X64CODE:LBL,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E lifted JCC,
   RDI R8 MEM-AT ASM-SINK ENC-MOV-RM
   RDI RDI ASM-SINK ENC-TEST-RR  C-S keep JCC,
   RSI F-DUPFD-CLOEXEC IMM32,  RDX SPAWN-ABI:BYTES FRAME@,  NR-FCNTL SYS,  C-B fail JCC,
   RDI RAX ASM-SINK ENC-MOV-RR
   keep X64CODE:LBL,
   RDI R9 MEM-AT ASM-SINK ENC-MOV-MR
   R8 CELL >IMM8 ASM-SINK ENC-ADD-RI8  R9 CELL >IMM8 ASM-SINK ENC-ADD-RI8
   R10 ASM-SINK ENC-DEC  lift JMP,
   lifted X64CODE:LBL,
   R9 SPN-FRAME FRAME-AT,  R10 ZERO-REG,
   place X64CODE:LBL,
   R10 SPAWN-ABI:NFDS RP ASM-SINK ENC-CMP-RM  C-GE placed JCC,
   RDI R9 MEM-AT ASM-SINK ENC-MOV-RM
   RDI RDI ASM-SINK ENC-TEST-RR  C-S shut JCC,
   RSI R10 ASM-SINK ENC-MOV-RR  RDX ZERO-REG,  NR-DUP2 SYS,  C-B fail JCC,
   next JMP,
   shut X64CODE:LBL,
   RDI R10 ASM-SINK ENC-MOV-RR  RSI R10 ASM-SINK ENC-MOV-RR  RDX ZERO-REG,
   NR-CLOSE-RANGE SYS,  C-B fail JCC,
   next X64CODE:LBL,
   R9 CELL >IMM8 ASM-SINK ENC-ADD-RI8  R10 ASM-SINK ENC-INC  place JMP,
   placed X64CODE:LBL,
   RDI NFDS@,  RSI MINUS-1,  RDX ZERO-REG,  NR-CLOSE-RANGE SYS,  C-B fail JCC,
   RSI SPAWN-ABI:DATA-LIMIT FRAME@,  RSI RSI ASM-SINK ENC-TEST-RR  C-E unlimited JCC,
   RSI SPN-LIMIT FRAME!,  RSI SPN-LIMIT CELL + FRAME!,
   RDI ZERO-REG,  RSI RLIMIT-DATA IMM32,  RDX SPN-LIMIT FRAME-AT,  R10 ZERO-REG,
   NR-PRLIMIT64 SYS,  C-B fail JCC,
   unlimited X64CODE:LBL,
   RSI SPAWN-ABI:OPEN-FILES FRAME@,  RSI RSI ASM-SINK ENC-TEST-RR  C-E nofiles JCC,
   RDI ZERO-REG,  RSI RLIMIT-NOFILE IMM32,  RDX ZERO-REG,  R10 SPN-LIMIT FRAME-AT,
   NR-PRLIMIT64 SYS,  C-B fail JCC,
   RSI SPAWN-ABI:OPEN-FILES FRAME@,  RDX SPN-LIMIT CELL + FRAME@,
   RSI RDX ASM-SINK ENC-CMP-RR  C-A RSI RDX ASM-SINK ENC-CMOVCC
   RSI SPN-LIMIT FRAME!,
   RDI ZERO-REG,  RSI RLIMIT-NOFILE IMM32,  RDX SPN-LIMIT FRAME-AT,  R10 ZERO-REG,
   NR-PRLIMIT64 SYS,  C-B fail JCC,
   nofiles X64CODE:LBL,
   RAX SPAWN-ABI:LISTEN-PID FRAME@,  RAX RAX ASM-SINK ENC-TEST-RR  C-E nopid JCC,
   NR-GETPID SYS,  SPAWN-PID-DIGITS,
   nopid X64CODE:LBL,
   RDI SPAWN-ABI:PATH FRAME@,  RSI SPAWN-ABI:ARGV FRAME@,  RDX SPAWN-ABI:ENVP FRAME@,
   NR-EXECVE SYS,
   fail X64CODE:LBL,
   RAX ASM-SINK ENC-NEG  RAX SPN-BYTE FRAME32!,
   EXIT-STATUS:EXEC EXIT-GROUP, ;

\ The twin of habu1.f LINUX-SPAWN-FDS-REPORTED: rax the pid; a child that
\ stored an errno on its stack's mapping is reaped and rax becomes -errno.
: SPAWN-FDS-REPORTED, ( -- )
   X64CODE:LBL {: done:label :}
   RCX SPN-STACK FRAME@,
   R8 R64>N >R32  RCX SPAWN-STACK-BYTES SPN-FRAME - SPN-BYTE + MEM-OFF
   ASM-SINK ENC-MOV32-RM
   R8 R8 ASM-SINK ENC-TEST-RR  C-E done JCC,
   RDI RAX ASM-SINK ENC-MOV-RR  RSI SPN-STATUS FRAME-AT,
   RDX ZERO-REG,  R10 ZERO-REG,  NR-WAIT4 SYS,
   RAX R8 ASM-SINK ENC-MOV-RR  RAX ASM-SINK ENC-NEG
   done X64CODE:LBL, ;

\ The twin of habu1.f LINUX-SPAWN-FDS over the frame at rsp: rax becomes the pid
\ or the mapping's, mask's, clone's or child's -errno.
: SPAWN-FDS, ( -- )
   X64CODE:LBL X64CODE:LBL {: child:label done:label :}
   X64CODE:LBL X64CODE:LBL {: resume:label unmap:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: top:label below:label topped:label :}
   RDX NFDS@,  R10 NFDS@,  R8 SPAWN-ABI:FDS FRAME@,
   top X64CODE:LBL,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E topped JCC,
   RCX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RCX RDX ASM-SINK ENC-CMP-RR  C-L below JCC,
   RDX RCX ASM-SINK ENC-MOV-RR  RDX ASM-SINK ENC-INC
   below X64CODE:LBL,
   R8 CELL >IMM8 ASM-SINK ENC-ADD-RI8  R10 ASM-SINK ENC-DEC  top JMP,
   topped X64CODE:LBL,
   RDX SPAWN-ABI:BYTES FRAME!,
   SPAWN-MAP-STACK,  C-B done JCC,
   SPAWN-BLOCK-ALL,  C-B unmap JCC,
   RAX ZERO-REG,  RAX SPN-BYTE FRAME!,
   SPAWN-CLONE,  RAX SPN-PID FRAME!,  C-B resume JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E child JCC,
   resume X64CODE:LBL,
   SPAWN-SET-MASK,
   RAX SPN-PID FRAME@,  RAX RAX ASM-SINK ENC-TEST-RR  C-S unmap JCC,
   SPAWN-FDS-REPORTED,
   unmap X64CODE:LBL,
   RAX SPN-PID FRAME!,  SPAWN-UNMAP-STACK,  RAX SPN-PID FRAME@,
   done JMP,
   child X64CODE:LBL,
   SPAWN-FDS-CHILD,
   done X64CODE:LBL, ;

: SPAWN-OPEN, ( -- ) RSP SPN-FRAME >IMM32 ASM-SINK ENC-SUB-RI32 ;
: SPAWN-CLOSE, ( -- ) RSP SPN-FRAME >IMM32 ASM-SINK ENC-ADD-RI32  RAX PUSH, ;
: POP-SLOT, ( n -- ) {: off:n :}  RAX POP,  RAX off FRAME!, ;
: NONE-SLOT, ( n -- ) {: off:n :}  RAX MINUS-1,  RAX off FRAME!, ;
: STDIO-SLOTS, ( -- ) SPN-ERR POP-SLOT,  SPN-OUT POP-SLOT,  SPN-IN POP-SLOT, ;

\ argv = { path, 0 }.
: DEFAULT-ARGV, ( -- )
   RAX SPN-PATH FRAME@,  RAX SPN-ARGV0 FRAME!,
   RAX ZERO-REG,  RAX SPN-ARGV0 CELL + FRAME!,
   RAX SPN-ARGV0 FRAME-AT,  RAX SPN-ARGV FRAME!, ;

: DEFAULT-ENV, ( -- )
   RAX ZERO-REG,  RAX SPN-ENVP0 FRAME!,
   RAX SPN-ENVP0 FRAME-AT,  RAX SPN-ENV FRAME!, ;

: SPAWN-IO-ROW ( -- )               \ ( path in out err -- pid|-1 )
   SPAWN-OPEN,  STDIO-SLOTS,  SPN-PATH POP-SLOT,
   SPN-CWD NONE-SLOT,  DEFAULT-ARGV,  DEFAULT-ENV,
   SPAWN,  SPAWN-CLOSE, ;

: SPAWN-ARGV-IO-ROW ( -- )          \ ( path argv in out err -- pid|-1 )
   SPAWN-OPEN,  STDIO-SLOTS,  SPN-ARGV POP-SLOT,  SPN-PATH POP-SLOT,
   SPN-CWD NONE-SLOT,  DEFAULT-ENV,
   SPAWN,  SPAWN-CLOSE, ;

: SPAWN-ENV-IO-ROW ( -- )           \ ( path argv envp in out err -- pid|-1 )
   SPAWN-OPEN,  STDIO-SLOTS,  SPN-ENV POP-SLOT,  SPN-ARGV POP-SLOT,
   SPN-PATH POP-SLOT,  SPN-CWD NONE-SLOT,
   SPAWN,  SPAWN-CLOSE, ;

: SPAWN-CWD-IO-ROW ( -- )           \ ( path argv envp cwd in out err -- pid|-1 )
   SPAWN-OPEN,  STDIO-SLOTS,  SPN-CWD POP-SLOT,  SPN-ENV POP-SLOT,
   SPN-ARGV POP-SLOT,  SPN-PATH POP-SLOT,
   SPAWN,  SPAWN-CLOSE, ;

\ ( request -- pid|-errno ): src/habu/spawn-abi.f lays out the request, as
\ habu1.f BSPAWNFDS reads it. A negative NFDS is -EINVAL.
: SPAWN-FDS-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: valid:label done:label :}
   RAX POP,
   RCX MINUS-1,  RCX RAX SPAWN-ABI:REPORT MEM-OFF ASM-SINK ENC-MOV-MR
   RCX RAX SPAWN-ABI:NFDS MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-NS valid JCC,
   RAX SPAWN-EINVAL negate >IMM32 ASM-SINK ENC-MOV-RI32  done JMP,
   valid X64CODE:LBL,
   SPAWN-OPEN,
   SPAWN-ABI:BYTES 0 ?do
      RCX RAX i MEM-OFF ASM-SINK ENC-MOV-RM  RCX i FRAME!,
   CELL +loop
   SPAWN-FDS,
   RSP SPN-FRAME >IMM32 ASM-SINK ENC-ADD-RI32
   done X64CODE:LBL,
   RAX PUSH, ;

\ ( pid -- status|-1 ): wait4's raw u32 status, as BWAITSTATUS. The load
\ leaves the carry SYS, set for SYS-PUSH.
: WAIT-STATUS-ROW ( -- )
   RDI POP,
   RSP CELL >IMM8 ASM-SINK ENC-SUB-RI8
   RSI RSP ASM-SINK ENC-MOV-RR  RDX ZERO-REG,  R10 ZERO-REG,  NR-WAIT4 SYS,
   RAX 0 FRAME32@,  SYS-PUSH
   RSP CELL >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ ( -- rfd wfd 0 | -errno thrice ): pipe2(fds, 0).
: PIPE-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   RSP CELL >IMM8 ASM-SINK ENC-SUB-RI8
   RDI RSP ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  NR-PIPE SYS,  C-B failed JCC,
   RAX 0 FRAME32@,  RAX PUSH,  RAX 4 FRAME32@,  RAX PUSH,
   RAX ZERO-REG,  RAX PUSH,  done JMP,
   failed X64CODE:LBL,
   RAX PUSH,  RAX PUSH,  RAX PUSH,
   done X64CODE:LBL,
   RSP CELL >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ ( fd cmd arg -- rc|-errno ): fcntl.
: FCNTL-ROW ( -- )
   RDX POP,  RSI POP,  RDI POP,
   NR-FCNTL SYS,
   RAX PUSH, ;

\ ( fds nfds ms -- n|0|-errno ): ppoll, as BPOLL. ms becomes a timespec, and a negative ms none, which waits
\ without end. rax is pushed raw: poll alone is not restarted after a signal,
\ so its caller needs -EINTR (habu1.f's errno rule).
: POLL-ROW ( -- )
   X64CODE:LBL {: call:label :}
   RAX POP,  RSI POP,  RDI POP,
   RSP 2 CELL * >IMM8 ASM-SINK ENC-SUB-RI8
   RDX ZERO-REG,
   RAX RAX ASM-SINK ENC-TEST-RR  C-S call JCC,
   RCX MS-PER-S IMM32,  RCX ASM-SINK ENC-DIV
   RDX RDX NS-PER-MS >IMM32 ASM-SINK ENC-IMUL-RRI32
   RAX 0 FRAME!,  RDX CELL FRAME!,
   RDX RSP ASM-SINK ENC-MOV-RR
   call X64CODE:LBL,
   R10 ZERO-REG,  R8 ZERO-REG,  NR-POLL SYS,
   RSP 2 CELL * >IMM8 ASM-SINK ENC-ADD-RI8
   RAX PUSH, ;

\ ( entry query -- n ): env-match, comparing bytes; an empty query matches
\ no entry.
: ENV-MATCH-ROW ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: scan:label tail:label miss:label done:label :}
   RDX POP,  RSI POP,  RDI POP,
   RDX RDX ASM-SINK ENC-TEST-RR  C-LE miss JCC,
   RCX ZERO-REG,
   scan X64CODE:LBL,
   RCX RDX ASM-SINK ENC-CMP-RR  C-GE tail JCC,
   RAX RDI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   R8 RSI RCX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX R8 ASM-SINK ENC-CMP-RR  C-NE miss JCC,
   RCX ASM-SINK ENC-INC  scan JMP,
   tail X64CODE:LBL,
   RAX RDI RDX 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
   RAX $3D >IMM8 ASM-SINK ENC-CMP-RI8  C-NE miss JCC,
   RDX ASM-SINK ENC-INC  done JMP,
   miss X64CODE:LBL,
   RDX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   RDX PUSH, ;

\ rdx = the answer of a memory row whose body just ran, its arguments in the
\ frame HOOKED keeps at rsp; a failed call jumps to skip.
: MEM-ANSWER ( n label -- ) {: kind:n skip:label :}
   X64CODE:LBL {: hooked:label :}
   kind PROVIDED-XT:MEM-FREE =  kind PROVIDED-XT:MEM-BLOCK = or if
      RDX ZERO-REG,  exit
   then
   kind PROVIDED-XT:MEM-MAP-ANON =  kind PROVIDED-XT:MEM-MREMAP = or if
      RCX 0 PEEK,  RCX RCX ASM-SINK ENC-TEST-RR  C-NE skip JCC,  RDX 1 PEEK,  exit
   then
   RDX 0 PEEK,
   kind PROVIDED-XT:MEM-CALLOC = if
      RDX RDX ASM-SINK ENC-TEST-RR  C-E skip JCC,  exit
   then
   kind PROVIDED-XT:MEM-REALLOC = if
      RDX RDX ASM-SINK ENC-TEST-RR  C-NE hooked JCC,
      RCX RSP CELL MOV-LOAD,  RCX RCX ASM-SINK ENC-TEST-RR  C-NE skip JCC,
      hooked X64CODE:LBL,  exit
   then
   RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   RDX RCX ASM-SINK ENC-CMP-RR  C-E skip JCC, ;

\ habu1.f HOOKED's twin. The row opens a frame record at entry, closed on both
\ paths: the slow one calls the word, and a libc body calls C. The record's
\ cells are the return address into the calling word and that word's own
\ record, the hook's ret and fp.
: HOOKED ( [ -- ] n n -- ) {: body nargs:n kind:n :}
   X64CODE:LBL X64CODE:LBL {: slow:label skip:label :}
   RECORD-OPEN,
   RAX SHARED-DATA,  RAX RAX PROVIDED-XT:MEMORY-CELL MOV-LOAD,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE slow JCC,
   body execute
   RECORD-CLOSE,  RET,
   slow X64CODE:LBL,
   RSP 64 >IMM32 ASM-SINK ENC-SUB-RI32               \ [0..40] the arguments, [48] the word
   RAX RSP 48 MOV-STORE,
   nargs 0 ?do
      RCX DSP i nargs - CELL * MEM-OFF ASM-SINK ENC-MOV-RM  RCX RSP i CELL * MOV-STORE,
   loop
   body execute
   kind skip MEM-ANSWER
   RCX kind IMM32,  RCX PUSH,
   6 0 ?do
      i nargs < if RCX RSP i CELL * MOV-LOAD, else RCX ZERO-REG, then  RCX PUSH,
   loop
   RDX PUSH,
   RCX FRAME-REG CELL MOV-LOAD,  RCX PUSH,            \ the return address
   RCX FRAME-REG 0 MOV-LOAD,  RCX PUSH,               \ the calling word's record
   RAX RSP 48 MOV-LOAD,  RAX ASM-SINK ENC-CALL-REG
   skip X64CODE:LBL,
   RSP 64 >IMM32 ASM-SINK ENC-ADD-RI32
   RECORD-CLOSE, ;

public

: SYSCALLS, ( -- )
   s" open" [: OPEN-ROW ;] PRIM
   s" read" [: RDX POP, RSI POP, RDI POP,  NR-READ FS-SYS-PUSH, ;] PRIM
   s" write" [: RDX POP, RSI POP, RDI POP,  NR-WRITE FS-SYS-PUSH, ;] PRIM
   s" close" [: RDI POP,  NR-CLOSE SYS, ;] PRIM
   s" close-rc" [: RDI POP,  NR-CLOSE SYS-PUSH, ;] PRIM
   s" ioctl" [: RDX POP, RSI POP, RDI POP,  NR-IOCTL FS-SYS-PUSH, ;] PRIM
   s" map-anon" [: ['] MAP-ANON-ROW 1 PROVIDED-XT:MEM-MAP-ANON HOOKED ;] PRIM
   s" map-align" [: RAX 4096 IMM32,  RAX PUSH, ;] PRIM
   s" mmap" [: ['] MMAP-ROW 6 PROVIDED-XT:MEM-MMAP HOOKED ;] PRIM
   s" munmap" [: ['] MUNMAP-ROW 2 PROVIDED-XT:MEM-MUNMAP HOOKED ;] PRIM
   s" mremap" [: ['] MREMAP-ROW 3 PROVIDED-XT:MEM-MREMAP HOOKED ;] PRIM
   s" env-match" [: ENV-MATCH-ROW ;] PRIM
   s" open-rd" [: RDI POP,  RDI R64>N OS-OPEN-RD  FS-SYS-PUSH ;] PRIM
   \ O_DIRECTORY $10000|O_CLOEXEC $80000 (include/uapi/asm-generic/fcntl.h).
   s" open-dir" [: $90000 OPEN-AT-ROW ;] PRIM
   \ O_NONBLOCK $800|O_NOCTTY $100|O_CLOEXEC: no FIFO wait, no controlling tty.
   s" open-nowait" [: $80900 OPEN-AT-ROW ;] PRIM
   s" access" [: RDX POP, RSI POP, RDI AT-FDCWD, R10 ZERO-REG,  NR-ACCESS FS-SYS-PUSH, ;] PRIM
   s" unlink" [: RSI POP, RDI AT-FDCWD, RDX ZERO-REG,  NR-UNLINK FS-SYS-PUSH, ;] PRIM
   s" rename" [: R10 POP, RSI POP, RDI AT-FDCWD, RDX AT-FDCWD,  NR-RENAME FS-SYS-PUSH, ;] PRIM
   s" chmod" [: RDX POP, RSI POP, RDI AT-FDCWD, R10 ZERO-REG,  NR-CHMOD FS-SYS-PUSH, ;] PRIM
   s" symlink" [: RDX POP, RDI POP, RSI AT-FDCWD,  NR-SYMLINKAT FS-SYS-PUSH, ;] PRIM
   s" readlink" [: R10 POP, RDX POP, RSI POP, RDI AT-FDCWD,  NR-READLINKAT FS-SYS-PUSH, ;] PRIM
   s" realpath" [: REALPATH-ROW ;] FPRIM
   s" errno-cell" [: ERRNO-CELL-ROW ;] FPRIM
   s" strerror-r" [: STRERROR-R-ROW ;] FPRIM
   s" calloc" [: ['] CALLOC-ROW 2 PROVIDED-XT:MEM-CALLOC HOOKED ;] PRIM
   s" realloc" [: ['] REALLOC-ROW 2 PROVIDED-XT:MEM-REALLOC HOOKED ;] PRIM
   s" free" [: ['] FREE-ROW 1 PROVIDED-XT:MEM-FREE HOOKED ;] PRIM
   \ madvise is syscall 28 (arch/x86/entry/syscalls/syscall_64.tbl).
   s" madvise" [: RDX POP, RSI POP, RDI POP,  28 SYS-PUSH, ;] PRIM
   s" mincore" [: MINCORE-ROW ;] FPRIM
   s" block-note" [: [: DSP 2 CELL * >IMM8 ASM-SINK ENC-SUB-RI8 ;] 2 PROVIDED-XT:MEM-BLOCK HOOKED ;] PRIM
   s" mkdir" [: RDX POP, RSI POP, RDI AT-FDCWD,  NR-MKDIR FS-SYS-PUSH, ;] PRIM
   s" rmdir" [: RSI POP, RDI AT-FDCWD, RDX AT-REMOVEDIR IMM32,  NR-RMDIR FS-SYS-PUSH, ;] PRIM
   s" stat64" [: NR-STAT64 0 STAT-ROW ;] PRIM
   s" lstat64" [: NR-LSTAT64 AT-SYMLINK-NOFOLLOW STAT-ROW ;] PRIM
   s" fstat64" [: FSTAT-ROW ;] PRIM
   \ getdents64 keeps no base cookie: the pointer is dropped.
   s" getdirentries64" [: DROP,  RDX POP, RSI POP, RDI POP,  NR-GETDIRENTRIES64 FS-SYS-PUSH, ;] PRIM
   s" epoch-seconds" [: EPOCH-ROW ;] PRIM
   s" epoch-ns" [: EPOCH-NS-ROW ;] FPRIM
   s" mono-ns" [: MONO-ROW ;] FPRIM
   s" getpid" [: NR-GETPID SYS-PUSH, ;] PRIM
   s" pipe" [: PIPE-ROW ;] FPRIM
   s" dup2" [: RSI POP, RDI POP, RDX ZERO-REG,  NR-DUP2 SYS-PUSH, ;] PRIM
   s" close-range" [: CLOSE-RANGE-ROW ;] PRIM
   s" fcntl" [: FCNTL-ROW ;] PRIM
   s" poll" [: POLL-ROW ;] FPRIM
   s" kill" [: RSI POP, RDI POP,  NR-KILL SYS-PUSH, ;] PRIM
   s" setpgid" [: RSI POP, RDI POP,  NR-SETPGID SYS-PUSH, ;] PRIM
   s" proc-watch-open" [: BPROCWATCHOPEN ;] PRIM
   s" kill-errno" [: BKILLERRNO ;] PRIM
   s" execve" [: BEXECVE ;] PRIM
   s" fork" [: FORK, ;] FPRIM
   s" wait-status" [: WAIT-STATUS-ROW ;] FPRIM
   s" spawn-io" [: SPAWN-IO-ROW ;] FPRIM
   s" spawn-argv-io" [: SPAWN-ARGV-IO-ROW ;] FPRIM
   s" spawn-argv-env-io" [: SPAWN-ENV-IO-ROW ;] FPRIM
   s" spawn-argv-env-cwd-io" [: SPAWN-CWD-IO-ROW ;] FPRIM
   s" spawn-fds" [: SPAWN-FDS-ROW ;] FPRIM ;

\ ffi-call and ffi-call-n: integer SysV calls through SYSV-CALL,. argbuf holds
\ eight cells, the contract ARM64's unconditional load of x0..x7 sets; SysV
\ takes six in registers, so the other two go on the stack.
\
\ ffi-call-abi(-r) and ffi-call-struct, the rows src/lib/ffi-abi.f
\ plans a call for: the integer arguments in argbuf, the doubles in fpbuf and
\ the stack arguments prepacked in stackbuf. rdi..r9 take argbuf[0..6),
\ xmm0..7 always take fpbuf[0..8), and the stack takes max(nstack, 0)
\ stackbuf cells and nothing else. argbuf[6..9) pass nowhere. No argument
\ carries a count of doubles, so al is VEC-REGS, the bound SysV admits.

private

6 constant REG-CELLS                    \ rdi rsi rdx rcx r8 r9
8 constant BUF-CELLS                    \ x0..x7
8 constant VEC-REGS                     \ xmm0..7

\ Outbound C calls publish a per-thread VM frame for callback-entry. A thread
\ pointer cannot name the free (0) or mover-busy (1) callback-row states.
0 constant CBO-ARG
8 constant CBO-COUNT
16 constant CBO-FN
24 constant CBO-CLAIM
32 constant CBO-XDS
40 constant CBO-NDICT
48 constant CBO-CP
56 constant CBO-BYTES

\ The owner is claimed before any cursor is published. A nested outbound call
\ on the same thread retains the claim; another thread dies 106 with the region
\ untouched. Its record's `in` is the word at the primitive's return address,
\ in the row's frame record, and r13, DATA, and r14, which the record never
\ writes, still name the records.
: CB-ENTER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: held:label busy:label done:label :}
   X64ASM:RSP CBO-BYTES X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-SUB-RI8
   X64ASM:RAX X64ASM:RSP CBO-ARG X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R10 X64ASM:RSP CBO-COUNT X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R11 X64ASM:RSP CBO-FN X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64BOOT:CB-SELF,
   X64ASM:R9 X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:R8 DATA-REG CB-OWNER X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:RCX X64ASM:R8 X64ASM:MEM-AT X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RCX X64ASM:R9 X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-E held X64CODE:JCC,
   X64ASM:RCX X64ASM:RCX X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-NE busy X64CODE:JCC,
   X64ASM:RAX ZERO-REG,
   X64ASM:R9 X64ASM:R8 X64ASM:MEM-AT X64CODE:ASM-SINK X64ASM:ENC-LOCK-CMPXCHG-MR
   X64ASM:RAX X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-NE busy X64CODE:JCC,
   X64ASM:RCX 1 IMM32,  done X64CODE:JMP,
   held X64CODE:LBL,  X64ASM:RCX ZERO-REG,
   done X64CODE:LBL,
   RCX RSP CBO-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
   RCX DATA-REG CB-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP CBO-XDS MEM-OFF ASM-SINK ENC-MOV-MR
   RCX DATA-REG CB-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP CBO-NDICT MEM-OFF ASM-SINK ENC-MOV-MR
   RCX DATA-REG CB-CP MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP CBO-CP MEM-OFF ASM-SINK ENC-MOV-MR
   DSP DATA-REG CB-XDS MEM-OFF ASM-SINK ENC-MOV-MR
   NDICT-REG DATA-REG CB-NDICT MEM-OFF ASM-SINK ENC-MOV-MR
   CP-REG DATA-REG CB-CP MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RSP CBO-ARG MEM-OFF ASM-SINK ENC-MOV-RM
   R10 RSP CBO-COUNT MEM-OFF ASM-SINK ENC-MOV-RM
   R11 RSP CBO-FN MEM-OFF ASM-SINK ENC-MOV-RM
   X64CODE:LBL {: past:label :}
   past JMP,
   busy X64CODE:LBL,
   s" E-CALLBACK" FAULT-RECORD:CB-CONTEXT-BUSY$ X64CRASH:FAULT-OPEN,
   RDI FRAME-REG CELL MEM-OFF ASM-SINK ENC-MOV-RM  RSI DBASE@,
   RDX NDICT-REG ASM-SINK ENC-MOV-RR  X64CRASH:FAULT-IN,
   FAULT-RECORD:CB-CONTEXT-BUSY-HELP$ EXIT-STATUS:CALLBACK X64CRASH:FAULT-STOP,
   past X64CODE:LBL, ;

\ Restore the previous frame before releasing a claim. x86 TSO stores give
\ the release ordering that ARM's STLR supplies in BCB-LEAVE.
: CB-LEAVE, ( -- )
   X64CODE:LBL {: kept:label :}
   R8 RSP CBO-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   R8 DATA-REG CB-XDS MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBO-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   R8 DATA-REG CB-NDICT MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBO-CP MEM-OFF ASM-SINK ENC-MOV-RM
   R8 DATA-REG CB-CP MEM-OFF ASM-SINK ENC-MOV-MR
   R8 RSP CBO-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   RSP CBO-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   R8 R8 ASM-SINK ENC-TEST-RR  C-E kept JCC,
   R8 ZERO-REG,
   R8 DATA-REG CB-OWNER MEM-OFF ASM-SINK ENC-MOV-MR
   kept X64CODE:LBL, ;

\ Load rdi rsi rdx rcx r8 r9 from the six cells a register points at, rcx
\ last, so the register may be rcx.
: REG-ARGS, ( r64 -- ) {: base:r64 :}
   RDI base 0 MOV-LOAD,  RSI base CELL MOV-LOAD,  RDX base 2 CELL * MOV-LOAD,
   R8 base 4 CELL * MOV-LOAD,  R9 base 5 CELL * MOV-LOAD,
   RCX base 3 CELL * MOV-LOAD, ;

\ With rax = argbuf, r10 = the stack cells and r11 = the function: load the
\ register arguments, point rax at the first stack cell, call, push the answer.
: BUF-CALL, ( -- )
   CB-ENTER,
   RAX REG-ARGS,
   RAX REG-CELLS CELL * >IMM8 ASM-SINK ENC-ADD-RI8
   0 SYSV-CALL,
   CB-LEAVE,
   RAX PUSH, ;

\ ffi-call ( argbuf nargs fn -- ret ): eight cells, whatever nargs is.
: FFI-CALL-BODY ( -- )
   R11 POP,  DROP,  RAX POP,
   R10 BUF-CELLS REG-CELLS - IMM32,
   BUF-CALL, ;

\ The SysV register of integer argument n, 0 to 5.
: ARG-REG ( n -- r64 )
   dup 0 = if drop RDI exit then
   dup 1 = if drop RSI exit then
   dup 2 = if drop RDX exit then
   dup 3 = if drop RCX exit then
   4 = if R8 exit then
   R9 ;

\ The body of ffi-call-k ( x1 .. xk fn -- n ), k from 0 to 8: x1..x6, x1
\ the deepest cell, go to rdi..r9, and x7 and x8 to the machine stack
\ through SYSV-CALL,'s copy from rax. CB-ENTER, uses rcx, r8 and r9, so
\ the loads follow it; the frame it publishes holds the stack without the
\ cells, and every one is read before the call can call back.
: FFI-CALL-K-BODY ( n -- ) {: k:n :}
   R11 POP,
   k 0 > if  DSP k CELL * >IMM8 ASM-SINK ENC-SUB-RI8  then
   k REG-CELLS > if
      R10 k REG-CELLS - IMM32,
      RAX DSP REG-CELLS CELL * MEM-OFF ASM-SINK ENC-LEA
   else
      R10 ZERO-REG,
   then
   CB-ENTER,
   k REG-CELLS min 0 ?do  i ARG-REG DSP i CELL * MOV-LOAD,  loop
   0 SYSV-CALL,
   CB-LEAVE,
   RAX PUSH, ;

\ With r11 = the function, r10 = nstack and argbuf fpbuf stackbuf the top three
\ cells: pop them, load xmm0..7 from fpbuf and rdi..r9 from argbuf, and call
\ with the stackbuf cells. nstack is the caller's data, and SYSV-CALL, copies
\ r10 cells, so a negative count copies none, as BFFI-COPY-ABI-STACK skips.
: ABI-CALL, ( -- )
   X64CODE:LBL {: counted:label :}
   R10 R10 ASM-SINK ENC-TEST-RR  C-GE counted JCC,
   R10 ZERO-REG,
   counted X64CODE:LBL,
   RAX POP,
   RCX POP,
   R9 POP,
   RCX ASM-SINK ENC-PUSH
   R9 ASM-SINK ENC-PUSH
   CB-ENTER,
   RCX RSP CBO-BYTES CELL + MEM-OFF ASM-SINK ENC-MOV-RM
   VEC-REGS 0 ?do  i >XMM RCX i CELL * MEM-OFF ASM-SINK ENC-MOVSD-RM  loop
   RCX RSP CBO-BYTES MEM-OFF ASM-SINK ENC-MOV-RM
   RCX REG-ARGS,
   VEC-REGS SYSV-CALL,
   CB-LEAVE,
   RSP 2 CELL * >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ ffi-call-abi(-r) ( argbuf fpbuf stackbuf nstack fn -- n|r ).
: FFI-CALL-ABI-BODY ( -- )
   R11 POP,  R10 POP,
   ABI-CALL, ;

\ The -r rows' answer: xmm0's bits.
: XMM0-PUSH, ( -- ) RAX XMM0 ASM-SINK ENC-MOVQ-RX  RAX PUSH, ;

public

: FFI, ( -- )
   s" dlopen-entry" [: s" dlopen" LIBC-ENTRY, RAX PUSH, ;] PRIM
   s" dlsym-entry" [: s" dlsym" LIBC-ENTRY, RAX PUSH, ;] PRIM
   s" ffi-call" [: FFI-CALL-BODY ;] FPRIM
   s" ffi-call-n" [: FFI-CALL-BODY ;] FPRIM
   s" ffi-call-0" [: 0 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-1" [: 1 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-2" [: 2 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-3" [: 3 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-4" [: 4 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-5" [: 5 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-6" [: 6 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-7" [: 7 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-8" [: 8 FFI-CALL-K-BODY ;] FPRIM
   s" ffi-call-abi" [: FFI-CALL-ABI-BODY  RAX PUSH, ;] FPRIM
   s" ffi-call-abi-r" [: FFI-CALL-ABI-BODY  XMM0-PUSH, ;] FPRIM
   \ SysV records have no indirect copies. Drop the relocation bitmap's
   \ address; preserve both integer return registers for the result store.
   s" ffi-call-struct"
      [: R11 POP, DROP, R11 PUSH, FFI-CALL-ABI-BODY RAX PUSH, RDX PUSH, ;] FPRIM ;

\ The twin of habu1.f BTASK-ENTRY. `task-entry` answers an immutable pthread
\ entry, not a Habu execution token: a SysV function whose one argument, in
\ rdi, is the TASK-ABI descriptor, and which enters that task's VM state. It
\ saves rbx rbp r12-r15, the SysV callee-saved set, which is exactly the VM's
\ registers (docs/xcomp.md "Machine model"), so no vector register needs
\ BTASK-ENTRY's d8..d15 save. The thread's alternate signal stack is registered
\ below the pushes before the body and disabled and given back after it
\ (X64BOOT:SIGNAL-STACK,). It writes two cells of the task's own: the TCB
\ address into the task's region, and DONE into the status once the body
\ returns. It never writes RUNNING: src/lib/task.f ACTIVATE stores that before
\ pthread_create, and a store here could put RUNNING back over the HALT-REQ a
\ TASK:HALT in the create window leaves. DONE is the last write the task makes
\ to anything another thread reads, so it is published with atomic!'s xchg,
\ the release BTASK-ENTRY gets from STLR.

private

\ r13 is 0 from before the first push, C's r13 reaching its cell through r11,
\ so an overflow at a push reads as other code (fault.f HABU-CODE,).
: SAVE-VM, ( -- )
   R11 DATA-REG ASM-SINK ENC-MOV-RR  DATA-REG ZERO-REG,
   INDEX-REG ASM-SINK ENC-PUSH  RBP ASM-SINK ENC-PUSH  DSP ASM-SINK ENC-PUSH
   R11 ASM-SINK ENC-PUSH  NDICT-REG ASM-SINK ENC-PUSH  CP-REG ASM-SINK ENC-PUSH ;
: RESTORE-VM, ( -- )
   CP-REG ASM-SINK ENC-POP  NDICT-REG ASM-SINK ENC-POP  DATA-REG ASM-SINK ENC-POP
   DSP ASM-SINK ENC-POP  RBP ASM-SINK ENC-POP  INDEX-REG ASM-SINK ENC-POP ;

\ SAVE-VM,'s six cells for the callback thunk, r13 cleared as there, rbp's
\ first as a frame record opened just after that clearing, so its pop, the
\ last, closes it just before the ret. The clearing's bytes are DATA-CLEARS
\ in profiler.f, memory-profiler.f and test/x86-64-frame-census.f.
: CB-SAVE-VM, ( -- )
   R11 DATA-REG ASM-SINK ENC-MOV-RR  DATA-REG ZERO-REG,
   RECORD-OPEN,  INDEX-REG ASM-SINK ENC-PUSH  DSP ASM-SINK ENC-PUSH
   R11 ASM-SINK ENC-PUSH  NDICT-REG ASM-SINK ENC-PUSH  CP-REG ASM-SINK ENC-PUSH ;
: CB-RESTORE-VM, ( -- )
   CP-REG ASM-SINK ENC-POP  NDICT-REG ASM-SINK ENC-POP  DATA-REG ASM-SINK ENC-POP
   DSP ASM-SINK ENC-POP  INDEX-REG ASM-SINK ENC-POP  RECORD-CLOSE, ;

\ The entry. The xt is called as execute calls one, and the body keeps r13, so
\ the TCB is read back through the region. A pad cell after the six pushes
\ aligns that call, as a compiled body's prologue expects; the frame record
\ chain starts there, at rbp 0.
: TASK-ENTRY, ( -- )
   SAVE-VM,  RSP CELL >IMM8 ASM-SINK ENC-SUB-RI8
   INDEX-REG RDI ASM-SINK ENC-MOV-RR           \ the descriptor across the registration
   X64BOOT:SIGNAL-STACK,                       \ this thread's own, below the pushes
   RDI INDEX-REG ASM-SINK ENC-MOV-RR
   DATA-REG RDI TASK-ABI:REGION-OFF MOV-LOAD,
   DSP RDI TASK-ABI:STACK-OFF MOV-LOAD,
   NDICT-REG RDI TASK-ABI:NDICT-OFF MOV-LOAD,
   CP-REG RDI TASK-ABI:CP-OFF MOV-LOAD,
   RDI DATA-REG TASK-TCB-CELL MOV-STORE,
   RAX RDI TASK-ABI:XT-OFF MOV-LOAD,
   FRAME-REG ZERO-REG,
   ASM-SINK ENC-CODE-SYNC  RAX ASM-SINK ENC-CALL-REG
   X64BOOT:SIGNAL-STACK-OFF,
   RSP STACK-ABI:SIGNAL-BYTES >IMM32 ASM-SINK ENC-ADD-RI32      \ the band back
   RCX DATA-REG TASK-TCB-CELL MOV-LOAD,
   RAX TASK-ABI:DONE IMM32,
   RAX RCX TASK-ABI:STATUS-OFF MEM-OFF ASM-SINK ENC-XCHG-MR
   RAX ZERO-REG,
   RSP CELL >IMM8 ASM-SINK ENC-ADD-RI8
   RESTORE-VM,
   RET, ;

\ task-entry ( -- n ): push the entry's address and jump over it, so the entry
\ lies inside the row's record, as BTASK-ENTRY's does.
: TASK-ENTRY-BODY ( -- )
   X64CODE:LBL X64CODE:LBL {: entry:label done:label :}
   RAX entry MOVABS,  RAX PUSH,  done JMP,
   entry X64CODE:LBL,  TASK-ENTRY,
   done X64CODE:LBL, ;

\ A C entry saves the marshal band, then keeps only stack-resident state across
\ checked code; SAVE-VM, saves the six SysV callee-saved registers the VM uses.
0 constant CBT-INTEGER
$40 constant CBT-FLOATS
CB-FRAME-STACK constant CBT-STACK
$88 constant CBT-SLOT
$90 constant CBT-ROW
$98 constant CBT-REGION
$A0 constant CBT-ROW-CLAIM
$A8 constant CBT-OWNER-CLAIM
$B0 constant CBT-OUTER
$B8 constant CBT-SELF
$C0 constant CBT-HANDLER            \ the HND-CELL this entry replaced
$C8 constant CBT-BYTES              \ entry rsp becomes 16-byte aligned
CBT-BYTES 6 cells + constant CBT-LR  \ above the six saved VM registers
16 constant CBT-STUB-BYTES

\ A callback rejection at the label, rsp at the thunk's frame: its record with
\ the slot and C's return address, which no word owns, then exit
\ EXIT-STATUS:CALLBACK. FAULT-OPEN, moves rsp, so rbx and r12, which the
\ record never writes, carry both.
: CB-DIE, ( str str label -- ) {: msg:str help:str at:label :}
   at X64CODE:LBL,
   X64ASM:RBX X64ASM:RSP CBT-SLOT X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R12 X64ASM:RSP CBT-LR X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   s" E-CALLBACK" msg X64CRASH:FAULT-OPEN,
   s" slot" X64ASM:RBX X64CRASH:FAULT-NUMBER,
   s" caller" X64ASM:R12 X64CRASH:FAULT-ADDRESS,
   help EXIT-STATUS:CALLBACK X64CRASH:FAULT-STOP, ;

\ The twin of crash.f C-SIGNAL-STACK-ABSENT>R12: rax is nonzero when this
\ thread has no alternate stack registered, as sigaltstack(NULL, old) answers
\ SS_DISABLE in old's int flags. A query cannot be rejected: its one error is
\ an unwritable buffer, and the buffer is this frame. It clobbers rax rcx rdi
\ rsi r11.
: SIGNAL-STACK-ABSENT, ( -- )
   RSP X64BOOT:SS-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RDI ZERO-REG,  RSI RSP ASM-SINK ENC-MOV-RR  NR-SIGALTSTACK SYS,
   RAX R64>N >R32 RSP X64BOOT:SS-FLAGS MEM-OFF ASM-SINK ENC-MOV32-RM
   RAX X64BOOT:SS-DISABLE >IMM8 ASM-SINK ENC-AND-RI8
   RSP X64BOOT:SS-BYTES >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ ZF is set when rax holds a caller row's owner. It clobbers rcx.
: CALLER-OWNER?, ( -- )
   RCX RAX ASM-SINK ENC-MOV-RR
   RCX 3 >IMM8 ASM-SINK ENC-AND-RI8
   RCX CB-BINDING-CALLER >IMM8 ASM-SINK ENC-CMP-RI8 ;

\ The alternate signal stack is handled as at habu1.f BCALLBACK-THUNK: carved
\ by X64BOOT:SIGNAL-STACK, and recorded in a 16-byte cell at the call's rsp.
\ A caller row is entered by adding 4 to its owner, claim 2, and left by
\ subtracting 4; its region is this thread's own, which CB-TLS-GET answers.
\ HND-CELL holds 0 from before DATA loads, and the way out puts the caller's
\ back, as at habu1.f BCALLBACK-THUNK.
: CB-THUNK, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: row-read:label row-wait:label row-held:label owner-held:label
      owner-kept:label row-kept:label no-table:label row-busy:label
      unbound:label owner-busy:label no-frame:label no-xt:label
      defined:label done:label row-claimed:label signal-had:label
      signal-kept:label caller-row:label region-found:label
      caller-leave:label no-region:label :}
   CB-SAVE-VM,
   X64ASM:RSP CBT-BYTES X64ASM:>IMM32 X64CODE:ASM-SINK X64ASM:ENC-SUB-RI32
   X64ASM:RDI X64ASM:RSP CBT-INTEGER X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:RSI X64ASM:RSP CBT-INTEGER CELL + X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:RDX X64ASM:RSP CBT-INTEGER 2 CELL * + X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:RCX X64ASM:RSP CBT-INTEGER 3 CELL * + X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R8 X64ASM:RSP CBT-INTEGER 4 CELL * + X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R9 X64ASM:RSP CBT-INTEGER 5 CELL * + X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   VEC-REGS 0 ?do  i X64ASM:>XMM X64ASM:RSP CBT-FLOATS i CELL * + X64ASM:MEM-OFF
      X64CODE:ASM-SINK X64ASM:ENC-MOVSD-MR  loop
   \ C's stack arguments start past its return address.
   X64ASM:RAX X64ASM:RSP CBT-LR CELL + X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:RAX X64ASM:RSP CBT-STACK X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R10 X64ASM:RSP CBT-SLOT X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64BOOT:CB-SELF,
   X64ASM:RAX X64ASM:RSP CBT-SELF X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R11 SHARED-DATA,
   X64ASM:R11 X64ASM:R11 CB-BINDINGS X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R11 X64ASM:R11 X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-E no-table X64CODE:JCC,
   X64ASM:R10 X64ASM:RSP CBT-SLOT X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R10 X64ASM:R10 CB-BINDING-BYTES X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-IMUL-RRI8
   X64ASM:R11 X64ASM:R10 X64CODE:ASM-SINK X64ASM:ENC-ADD-RR
   X64ASM:R11 X64ASM:RSP CBT-ROW X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-MR
   X64ASM:R8 X64ASM:R11 CB-BINDING-OWNER X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
   X64ASM:R9 X64ASM:RSP CBT-SELF X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   row-read X64CODE:LBL,
   RAX R8 MEM-AT ASM-SINK ENC-MOV-RM
   CALLER-OWNER?,  C-E caller-row JCC,
   RAX R9 ASM-SINK ENC-CMP-RR  C-E row-held JCC,
   RAX CB-BINDING-BUSY >IMM8 ASM-SINK ENC-CMP-RI8  C-E row-wait JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE row-busy JCC,
   R9 R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
   CALLER-OWNER?,  C-E row-read JCC,
   RAX CB-BINDING-BUSY >IMM8 ASM-SINK ENC-CMP-RI8  C-E row-wait JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE row-busy JCC,
   R10 1 IMM32,  row-claimed JMP,
   row-held X64CODE:LBL,  R10 ZERO-REG,
   row-claimed X64CODE:LBL,
   R10 RSP CBT-ROW-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
   R11 RSP CBT-ROW MEM-OFF ASM-SINK ENC-MOV-RM
   R11 R11 MEM-AT ASM-SINK ENC-MOV-RM
   R11 R11 ASM-SINK ENC-TEST-RR  C-E unbound JCC,
   region-found X64CODE:LBL,
   R11 RSP CBT-REGION MEM-OFF ASM-SINK ENC-MOV-MR
   R8 R11 CB-OWNER MEM-OFF ASM-SINK ENC-LEA
   RAX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RAX R9 ASM-SINK ENC-CMP-RR  C-E owner-held JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE owner-busy JCC,
   R9 R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE owner-busy JCC,
   R10 1 IMM32,  done JMP,
   owner-held X64CODE:LBL,  R10 ZERO-REG,
   done X64CODE:LBL,
   R10 RSP CBT-OWNER-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
   R10 R11 CB-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E no-frame JCC,
   R8 SHARED-DATA,
   R8 R8 CB-XTS MEM-OFF ASM-SINK ENC-MOV-RM
   R8 R8 ASM-SINK ENC-TEST-RR  C-E no-xt JCC,
   R10 RSP CBT-SLOT MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 5 CELL * >IMM8 ASM-SINK ENC-IMUL-RRI8     \ five cells per descriptor
   R8 R8 R10 1 0 MEM-IDX ASM-SINK ENC-MOV-RM
   R8 R8 ASM-SINK ENC-TEST-RR  C-E no-xt JCC,
   R10 R11 CB-FRAME MEM-OFF ASM-SINK ENC-MOV-RM
   R10 RSP CBT-OUTER MEM-OFF ASM-SINK ENC-MOV-MR
   RSP R11 CB-FRAME MEM-OFF ASM-SINK ENC-MOV-MR
   R10 R11 HND-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   R10 RSP CBT-HANDLER MEM-OFF ASM-SINK ENC-MOV-MR
   R10 ZERO-REG,  R10 R11 HND-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   DSP R11 CB-XDS MEM-OFF ASM-SINK ENC-MOV-RM
   DATA-REG R11 ASM-SINK ENC-MOV-RR
   NDICT-REG R11 CB-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   CP-REG R11 CB-CP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX ZERO-REG,
   R10 RSP CBT-OWNER-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E signal-had JCC,
   SIGNAL-STACK-ABSENT,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E signal-had JCC,
   X64BOOT:SIGNAL-STACK-IN-RECORD,
   RAX 1 IMM32,
   signal-had X64CODE:LBL,
   RSP 16 >IMM8 ASM-SINK ENC-SUB-RI8  RAX RSP MEM-AT ASM-SINK ENC-MOV-MR
   FRAME-REG ZERO-REG,                               \ the frame record chain starts here
   ASM-SINK ENC-CODE-SYNC  R8 ASM-SINK ENC-CALL-REG
   RAX RSP MEM-AT ASM-SINK ENC-MOV-RM  RSP 16 >IMM8 ASM-SINK ENC-ADD-RI8
   RAX RAX ASM-SINK ENC-TEST-RR  C-E signal-kept JCC,
   X64BOOT:SIGNAL-STACK-OFF,
   RSP STACK-ABI:SIGNAL-BYTES >IMM32 ASM-SINK ENC-ADD-RI32      \ the band back
   signal-kept X64CODE:LBL,
   R11 RSP CBT-REGION MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 CB-NDICT MEM-OFF ASM-SINK ENC-MOV-RM
   R10 NDICT-REG ASM-SINK ENC-CMP-RR  C-NE defined JCC,
   R10 R11 CB-CP MEM-OFF ASM-SINK ENC-MOV-RM
   R10 CP-REG ASM-SINK ENC-CMP-RR  C-NE defined JCC,
   R10 RSP CBT-OUTER MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 CB-FRAME MEM-OFF ASM-SINK ENC-MOV-MR
   R10 RSP CBT-HANDLER MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R11 HND-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   R10 RSP CBT-OWNER-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E owner-kept JCC,
   R10 ZERO-REG,
   R10 R11 CB-OWNER MEM-OFF ASM-SINK ENC-MOV-MR
   owner-kept X64CODE:LBL,
   R10 RSP CBT-ROW-CLAIM MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R10 ASM-SINK ENC-TEST-RR  C-E row-kept JCC,
   R11 RSP CBT-ROW MEM-OFF ASM-SINK ENC-MOV-RM
   R10 1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE caller-leave JCC,
   R10 ZERO-REG,
   R10 R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-MOV-MR
   row-kept X64CODE:LBL,
   RAX RSP CBT-INTEGER MEM-OFF ASM-SINK ENC-MOV-RM
   XMM0 RSP CBT-FLOATS MEM-OFF ASM-SINK ENC-MOVSD-RM
   RSP CBT-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   CB-RESTORE-VM,
   RET,
   \ rax is the owner read, r8 its cell; rsp is 16-byte aligned for the C call.
   caller-row X64CODE:LBL,
      RCX RAX 4 MEM-OFF ASM-SINK ENC-LEA
      RCX R8 MEM-AT ASM-SINK ENC-LOCK-CMPXCHG-MR  C-NE row-read JCC,
      R10 2 IMM32,  R10 RSP CBT-ROW-CLAIM MEM-OFF ASM-SINK ENC-MOV-MR
      R11 SHARED-DATA,
      RAX R11 CB-TLS-GET MEM-OFF ASM-SINK ENC-MOV-RM
      RAX RAX ASM-SINK ENC-TEST-RR  C-E unbound JCC,
      RDI R11 CB-TLS-KEY MEM-OFF ASM-SINK ENC-MOV-RM
      RAX FOREIGN-CALL,                             \ C: rcx rdx rsi rdi r8-r11 are lost
      RAX RAX ASM-SINK ENC-TEST-RR  C-E no-region JCC,
      R11 RAX ASM-SINK ENC-MOV-RR
      R9 RSP CBT-SELF MEM-OFF ASM-SINK ENC-MOV-RM
      region-found JMP,
   \ r11 is the row.
   caller-leave X64CODE:LBL,
      RAX R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-MOV-RM
      RCX RAX -4 MEM-OFF ASM-SINK ENC-LEA
      RCX R11 CB-BINDING-OWNER MEM-OFF ASM-SINK ENC-LOCK-CMPXCHG-MR  C-NE caller-leave JCC,
      row-kept JMP,
   row-wait X64CODE:LBL,  ASM-SINK ENC-NOP  row-read JMP,
   FAULT-RECORD:CB-NO-TABLE$ FAULT-RECORD:CB-NO-TABLE-HELP$ no-table CB-DIE,
   FAULT-RECORD:CB-BUSY$ FAULT-RECORD:CB-BUSY-HELP$ row-busy CB-DIE,
   FAULT-RECORD:CB-UNBOUND$ FAULT-RECORD:CB-UNBOUND-HELP$ unbound CB-DIE,
   FAULT-RECORD:CB-NO-REGION$ FAULT-RECORD:CB-NO-REGION-HELP$ no-region CB-DIE,
   FAULT-RECORD:CB-OWNER-BUSY$ FAULT-RECORD:CB-OWNER-BUSY-HELP$
      owner-busy CB-DIE,
   FAULT-RECORD:CB-NO-FRAME$ FAULT-RECORD:CB-NO-FRAME-HELP$ no-frame CB-DIE,
   FAULT-RECORD:CB-NO-XT$ FAULT-RECORD:CB-NO-XT-HELP$ no-xt CB-DIE,
   FAULT-RECORD:CB-DEFINED$ FAULT-RECORD:CB-DEFINED-HELP$ defined CB-DIE, ;

variable CB-THUNK-CELL
: CB-THUNK-LBL ( -- label ) CB-THUNK-CELL @ >LABEL ;

\ Answers the shared thunk; every callback stub is compiler-owned.
: CALLBACK-ENTRY-BODY ( -- )
   RAX CB-THUNK-LBL MOVABS,  RAX PUSH, ;

\ Saved callback stubs name this exact kernel entry. Its record follows the
\ public primitive's completed record, so their code spans are disjoint.
: CB-THUNK-HELPER, ( -- )
   X64CODE:LBL {: end:label :}
   s" (CALLBACK-THUNK)" CB-THUNK-LBL LABEL>N end LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   CB-THUNK-LBL X64CODE:LBL,  CB-THUNK,
   end X64CODE:LBL,  X64CODE:DATA-AFTER, ;

public

: TASK, ( -- )
   s" task-entry" [: TASK-ENTRY-BODY ;] PRIM
   s" write-entry" [: RAX ZERO-REG,  RAX PUSH, ;] PRIM
   s" close-entry" [: RAX ZERO-REG,  RAX PUSH, ;] PRIM
   X64CODE:LBL CB-THUNK-CELL !
   s" callback-entry" [: CALLBACK-ENTRY-BODY ;] PRIM
   CB-THUNK-HELPER, ;

\ The SIGALRM entry and its restorer, which HELPERS, emits through this seam's
\ boot.f, are records of their own; the restorer keeps no frame.
: PROFILER, ( -- )
   s" (SAMPLE-ENTRY)" SAMPLE-ENTRY-LBL LABEL>N SAMPLE-RESTORER-LBL LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   s" (SAMPLE-RESTORER)" SAMPLE-RESTORER-LBL LABEL>N SAMPLE-END-LBL LABEL>N
      ENGINE-PRIMS:HELPER-REGISTER
   s" sample-signal" [:
      PROF-ABI:SIGALRM PROF-ABI:LINUX-SA-PROF-FLAGS SAMPLE-ENTRY-LBL SAMPLE-RESTORER-LBL
      X64BOOT:SIGACTION, ;] FPRIM
   s" thread-self" [: X64BOOT:CB-SELF,  RAX PUSH, ;] PRIM
   s" thread-handle" [: RAX R64>N OS-THREAD-HANDLE  RAX PUSH, ;] PRIM
   s" thread-signal" [: R8 POP,  R9 POP,
      R8 R64>N R9 R64>N OS-SIGNAL-THREAD ;] PRIM
   s" thread-release" [: RAX POP,  RAX R64>N OS-THREAD-RELEASE ;] PRIM
   s" timer-aim" [: PROF-ABI:SIGALRM RAX R64>N OS-TIMER-AIM  RAX PUSH, ;] FPRIM
   s" timer-set" [: RDI POP,  RAX POP,  RAX R64>N RDI R64>N OS-TIMER-ARM ;] FPRIM
   s" timer-drop" [: RDI POP,  RDI R64>N OS-TIMER-DROP ;] PRIM ;

\ This seam gives every prims.f row a body.
: PRIMS-COMPLETE ( -- ) ENGINE-PRIMS:COMPLETE ;

;using
;using
;using
;package
