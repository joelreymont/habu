\ rows.f - the linux-x86-64 seam's system-call rows, package X64KERNEL:
\ SYSCALLS, and the emitters only it calls. The Windows seam gives these rows
\ its own forms.
\
\ spawn-fds's child blocks BLOCKED's signals, then setpgid(0, PGROUP) puts it in
\ the request's group. Every descriptor is marked close-on-exec, each source is
\ lifted to a fresh fd at or above the floor in the cell past the request, in a
\ mapped scratch array, before any slot is placed, and dup3 with no flags
\ places each one.
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/wl.f
require src/habu/spawn-abi.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/rt.f
require src/os/linux-x86-64/sys.f
require src/os/linux-x86-64/proc-watch.f
require src/os/linux-x86-64/proc-control.f
require src/os/linux-x86-64/boot.f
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

\ Fresh anonymous storage: ( bytes -- ptr ior ), a null pointer and -1 for a
\ length that is not positive or a mapping that fails.
: MAP-ANON-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: failed:label done:label :}
   RSI POP,
   RSI RSI ASM-SINK ENC-TEST-RR  C-LE failed JCC,
   MAP-ANON,  C-B failed JCC,
   RCX ZERO-REG,  done JMP,
   failed X64CODE:LBL,
   RAX ZERO-REG,  RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done X64CODE:LBL,
   0 G-PUSH  1 G-PUSH ;

\ ( addr len prot flags fd off -- addr|-1 ).
: MMAP-ROW ( -- )
   R9 POP,  R8 POP,  R10 POP,  RDX POP,  RSI POP,  RDI POP,
   OS-MMAP-FLAGS
   NR-MMAP SYS-PUSH, ;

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

\ ( -- ns ) CLOCK_MONOTONIC, the timers' clock, by libc's clock_gettime, which
\ reads the vDSO, no system call. It answers an int, so eax alone is tested.
\ No rbp: the profiler's sampler runs it with rbp zeroed, so the GOT comes
\ through the main DATA and the timespec sits on the machine stack.
: MONO-ROW ( -- )
   RAX SHARED-DATA,  RAX RAX RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   s" clock_gettime" GOT-ENTRY,
   RSP TIMESPEC-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RDI CLOCK-MONOTONIC IMM32,  RSI RSP ASM-SINK ENC-MOV-RR
   C-CALL,
   RAX R64>N >R32 RAX R64>N >R32 ASM-SINK ENC-MOV32-RR  TIME-CHECK,
   RAX RSP 0 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX NS-PER-S >IMM32 ASM-SINK ENC-IMUL-RRI32
   RAX RSP CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RSP TIMESPEC-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   0 G-PUSH ;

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

\ The twins of habu1.f's Linux process bodies. A failure answers -1, except
\ pipe's, fcntl's, poll's and spawn-fds's -errno.

17 constant CLONE-SIGCHLD           \ SIGCHLD at exit, nothing shared
$80000 constant PIPE-CLOEXEC        \ O_CLOEXEC
1030 constant F-DUPFD-CLOEXEC
2 constant F-SETFD
3 constant SPAWN-MIN-FD             \ the lowest the pipe's write end may sit
73 constant FCNTL-NOSIGPIPE         \ src/lib/fd.f FD:F-SETNOSIGPIPE
13 constant SIGPIPE
1 constant SIG-IGN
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
SPN-ENVP0 CELL + constant SPN-FRAME

: FRAME@, ( r64 n -- ) RP ASM-SINK ENC-MOV-RM ;
: FRAME!, ( r64 n -- ) RP ASM-SINK ENC-MOV-MR ;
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
   X64ASM:RSI DBASE-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  X64ASM:RDI 0 FRAME@,
   X64CODE:ASM-SINK X64ASM:ENC-REP-MOVSB
   X64ASM:R9 CP-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:R10 X64ASM:R10 NDICT-HW-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R10 NDICT-REG X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-B X64ASM:R10 NDICT-REG X64CODE:ASM-SINK X64ASM:ENC-CMOVCC
   X64ASM:RCX ZERO-REG,
   scan X64CODE:LBL,
   RCX R10 ASM-SINK ENC-CMP-RR  C-AE scanned JCC,
   R8 RCX DREC >IMM8 ASM-SINK ENC-IMUL-RRI8
   R8 DBASE-REG ASM-SINK ENC-ADD-RR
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
   X64ASM:RSI DBASE-REG CFSTK-OFF X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-LEA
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
   R8 DBASE-REG ASM-SINK ENC-MOV-RR  R8 WRITE-ALIAS,
   NR-MREMAP SYS,  C-B dead JCC,
   RDI 8 FRAME@,  R8 DBASE-REG ASM-SINK ENC-MOV-RR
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

\ Close the child's copy of the source in the stdio cell at off once all three
\ are on 0, 1 and 2, as LINUX-CLOSE-SOURCE: not at or below 2, not when an
\ earlier stdio cell holds it, and never the exec-failure pipe.
: CLOSE-SOURCE, ( n label -- ) {: off:n fail:label :}
   X64CODE:LBL {: skip:label :}
   RDI off FRAME@,
   RDI 2 >IMM8 ASM-SINK ENC-CMP-RI8  C-LE skip JCC,
   off SPN-IN ?do
      RAX i FRAME@,  RDI RAX ASM-SINK ENC-CMP-RR  C-E skip JCC,
   CELL +loop
   RAX SPN-PIPE-W FRAME32@,  RDI RAX ASM-SINK ENC-CMP-RR  C-E skip JCC,
   NR-CLOSE SYS,  C-B fail JCC,
   skip X64CODE:LBL, ;

\ LINUX-SPAWN-CHILD: its own process group, the directory, the three
\ descriptors and their sources' close, then execve. A step that fails, execve
\ included, writes one byte to the pipe and exits EXIT-STATUS:EXEC; the pipe is
\ O_CLOEXEC, so a successful execve closes it with nothing written.
: SPAWN-CHILD, ( -- )
   X64CODE:LBL X64CODE:LBL {: fail:label nocwd:label :}
   SPN-PIPE-R CLOSE-SLOT,
   RDI ZERO-REG,  RSI ZERO-REG,  NR-SETPGID SYS,  C-B fail JCC,
   RDI SPN-CWD FRAME@,  RDI RDI ASM-SINK ENC-TEST-RR  C-S nocwd JCC,
   NR-CHDIR SYS,  C-B fail JCC,
   nocwd X64CODE:LBL,
   SPN-IN 0 fail CHILD-DUP,  SPN-OUT 1 fail CHILD-DUP,  SPN-ERR 2 fail CHILD-DUP,
   SPN-IN fail CLOSE-SOURCE,  SPN-OUT fail CLOSE-SOURCE,  SPN-ERR fail CLOSE-SOURCE,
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

\ spawn-fds over the same frame: SPN-BYTE's cell holds the child's errno (four
\ bytes), SPN-ARGV0 the address of its mapped array of lifted descriptors.
4 constant CLOSE-RANGE-CLOEXEC
4 constant SPAWN-EINTR
22 constant SPAWN-EINVAL
4 constant SPAWN-ERRNO-BYTES
SPN-ARGV0 constant SPN-LIFTED

: NFDS@, ( r64 -- ) SPAWN-ABI:NFDS FRAME@, ;

\ spawn-fds's child, through the header's steps. A failing step writes its
\ errno to the pipe and exits EXIT-STATUS:EXEC.
: SPAWN-FDS-CHILD, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: fail:label nocwd:label lift:label keep:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: lifted:label place:label skip:label placed:label :}
   X64CODE:LBL {: unmasked:label :}
   SPN-PIPE-R CLOSE-SLOT,
   RAX SPAWN-ABI:BLOCKED FRAME@,  RAX RAX ASM-SINK ENC-TEST-RR  C-E unmasked JCC,
   RDI ZERO-REG,  RSI SPAWN-ABI:BLOCKED FRAME-AT,  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM32,  NR-RT-SIGPROCMASK SYS,  C-B fail JCC,
   unmasked X64CODE:LBL,
   RDI ZERO-REG,  RSI SPAWN-ABI:PGROUP FRAME@,  NR-SETPGID SYS,  C-B fail JCC,
   RDI SPAWN-ABI:CWD FRAME@,  RDI RDI ASM-SINK ENC-TEST-RR  C-E nocwd JCC,
   NR-CHDIR SYS,  C-B fail JCC,
   nocwd X64CODE:LBL,
   RDI ZERO-REG,  RSI MINUS-1,  RDX CLOSE-RANGE-CLOEXEC IMM32,
   NR-CLOSE-RANGE SYS,  C-B fail JCC,
   RSI NFDS@,  RSI 3 >IMM8 ASM-SINK ENC-SHL-RI8
   RSI CELL >IMM8 ASM-SINK ENC-ADD-RI8
   MAP-ANON,  C-B fail JCC,
   RAX SPN-LIFTED FRAME!,
   R9 RAX ASM-SINK ENC-MOV-RR  R8 SPAWN-ABI:FDS FRAME@,  R10 NFDS@,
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
   R9 SPN-LIFTED FRAME@,  R10 ZERO-REG,
   place X64CODE:LBL,
   R10 SPAWN-ABI:NFDS RP ASM-SINK ENC-CMP-RM  C-GE placed JCC,
   RDI R9 MEM-AT ASM-SINK ENC-MOV-RM
   RDI RDI ASM-SINK ENC-TEST-RR  C-S skip JCC,
   RSI R10 ASM-SINK ENC-MOV-RR  RDX ZERO-REG,  NR-DUP2 SYS,  C-B fail JCC,
   skip X64CODE:LBL,
   R9 CELL >IMM8 ASM-SINK ENC-ADD-RI8  R10 ASM-SINK ENC-INC  place JMP,
   placed X64CODE:LBL,
   RDI SPAWN-ABI:PATH FRAME@,  RSI SPAWN-ABI:ARGV FRAME@,  RDX SPAWN-ABI:ENVP FRAME@,
   NR-EXECVE SYS,
   fail X64CODE:LBL,
   RAX ASM-SINK ENC-NEG  RAX SPN-BYTE FRAME32!,
   RDI SPN-PIPE-W FRAME32@,  RSI SPN-BYTE FRAME-AT,  RDX SPAWN-ERRNO-BYTES IMM32,
   NR-WRITE SYS,
   EXIT-STATUS:EXEC EXIT-GROUP, ;

\ The twin of habu1.f LINUX-SPAWN-FDS-PARENT, with the child's pid in rax:
\ end of file leaves the pid in rax; the child's errno makes rax -errno and
\ reaps it. An interrupted read is retried; any other failed read is its
\ -errno, and the child is reaped.
: SPAWN-FDS-PARENT, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: retry:label got:label reap:label done:label :}
   RAX SPN-PID FRAME!,
   SPN-PIPE-W CLOSE-SLOT,
   RAX ZERO-REG,  RAX SPN-BYTE FRAME32!,
   retry X64CODE:LBL,
   RDI SPN-PIPE-R FRAME32@,  RSI SPN-BYTE FRAME-AT,  RDX SPAWN-ERRNO-BYTES IMM32,
   NR-READ SYS,  C-AE got JCC,
   RAX SPAWN-EINTR negate >IMM8 ASM-SINK ENC-CMP-RI8  C-E retry JCC,
   R8 RAX ASM-SINK ENC-MOV-RR  reap JMP,
   got X64CODE:LBL,
   R8 SPN-PID FRAME@,  RAX RAX ASM-SINK ENC-TEST-RR  C-E done JCC,
   R8 SPN-BYTE FRAME32@,  R8 ASM-SINK ENC-NEG
   reap X64CODE:LBL,
   RDI SPN-PID FRAME@,  RSI SPN-STATUS FRAME-AT,  RDX ZERO-REG,  R10 ZERO-REG,
   NR-WAIT4 SYS,
   done X64CODE:LBL,
   SPN-PIPE-R CLOSE-SLOT,
   RAX R8 ASM-SINK ENC-MOV-RR ;

\ The twin of habu1.f LINUX-SPAWN-FDS over the frame at rsp: rax becomes the
\ child's pid or -errno. The floor, max(NFDS, highest source + 1), goes in the
\ cell past the request, and the pipe's write end is lifted to it or above, so
\ no slot targets it and no source names it.
: SPAWN-FDS, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: child:label closefail:label done:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: top:label below:label topped:label :}
   RDI SPN-PIPE-R FRAME-AT,  RSI PIPE-CLOEXEC IMM32,  NR-PIPE SYS,  C-B done JCC,
   RDX NFDS@,  R10 NFDS@,  R8 SPAWN-ABI:FDS FRAME@,
   top X64CODE:LBL,
   R10 R10 ASM-SINK ENC-TEST-RR  C-E topped JCC,
   RCX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RCX RDX ASM-SINK ENC-CMP-RR  C-L below JCC,
   RDX RCX ASM-SINK ENC-MOV-RR  RDX ASM-SINK ENC-INC
   below X64CODE:LBL,
   R8 CELL >IMM8 ASM-SINK ENC-ADD-RI8  R10 ASM-SINK ENC-DEC  top JMP,
   topped X64CODE:LBL,
   RDX SPAWN-ABI:BYTES FRAME!,  closefail SPAWN-LIFT-W,
   CLONE-ARGS,  NR-SPAWN SYS,  C-B closefail JCC,
   RAX RAX ASM-SINK ENC-TEST-RR  C-E child JCC,
   SPAWN-FDS-PARENT,  done JMP,
   child X64CODE:LBL,
   SPAWN-FDS-CHILD,
   closefail X64CODE:LBL,
   R8 RAX ASM-SINK ENC-MOV-RR
   SPN-PIPE-R CLOSE-SLOT,  SPN-PIPE-W CLOSE-SLOT,
   RAX R8 ASM-SINK ENC-MOV-RR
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

\ ( fd cmd arg -- rc|-errno ): fcntl. FCNTL-NOSIGPIPE, macOS's F_SETNOSIGPIPE,
\ has no Linux command, so it ignores SIGPIPE process-wide via rt_sigaction.
: FCNTL-ROW ( -- )
   X64CODE:LBL X64CODE:LBL {: real:label done:label :}
   RDX POP,  RSI POP,  RDI POP,
   RSI FCNTL-NOSIGPIPE >IMM8 ASM-SINK ENC-CMP-RI8  C-NE real JCC,
   RAX ZERO-REG,
   \ The kernel's struct sigaction: SIG_IGN, zero flags, restorer and mask.
   RAX ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH  RAX ASM-SINK ENC-PUSH
   RAX SIG-IGN IMM32,  RAX ASM-SINK ENC-PUSH
   RDI SIGPIPE IMM32,  RSI RSP ASM-SINK ENC-MOV-RR  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM32,
   NR-SIGACTION SYS,
   RSP 4 CELL * FRAME-AT,  done JMP,
   real X64CODE:LBL,
   NR-FCNTL SYS,
   done X64CODE:LBL,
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

public

: SYSCALLS, ( -- )
   s" open" [: OPEN-ROW ;] PRIM
   s" read" [: RDX POP, RSI POP, RDI POP,  NR-READ FS-SYS-PUSH, ;] PRIM
   s" write" [: RDX POP, RSI POP, RDI POP,  NR-WRITE FS-SYS-PUSH, ;] PRIM
   s" close" [: RDI POP,  NR-CLOSE SYS, ;] PRIM
   s" close-rc" [: RDI POP,  NR-CLOSE SYS-PUSH, ;] PRIM
   s" ioctl" [: RDX POP, RSI POP, RDI POP,  NR-IOCTL SYS-PUSH, ;] PRIM
   s" map-anon" [: MAP-ANON-ROW ;] PRIM
   s" mmap" [: MMAP-ROW ;] PRIM
   s" munmap" [: RSI POP, RDI POP,  NR-MUNMAP SYS-PUSH, ;] PRIM
   s" open-rd" [: RDI POP,  RDI R64>N OS-OPEN-RD  FS-SYS-PUSH ;] PRIM
   s" access" [: RDX POP, RSI POP, RDI AT-FDCWD, R10 ZERO-REG,  NR-ACCESS FS-SYS-PUSH, ;] PRIM
   s" unlink" [: RSI POP, RDI AT-FDCWD, RDX ZERO-REG,  NR-UNLINK FS-SYS-PUSH, ;] PRIM
   s" rename" [: R10 POP, RSI POP, RDI AT-FDCWD, RDX AT-FDCWD,  NR-RENAME FS-SYS-PUSH, ;] PRIM
   s" chmod" [: RDX POP, RSI POP, RDI AT-FDCWD, R10 ZERO-REG,  NR-CHMOD FS-SYS-PUSH, ;] PRIM
   s" symlink" [: RDX POP, RDI POP, RSI AT-FDCWD,  NR-SYMLINKAT FS-SYS-PUSH, ;] PRIM
   s" readlink" [: R10 POP, RDX POP, RSI POP, RDI AT-FDCWD,  NR-READLINKAT FS-SYS-PUSH, ;] PRIM
   s" realpath" [: REALPATH-ROW ;] PRIM
   s" mkdir" [: RDX POP, RSI POP, RDI AT-FDCWD,  NR-MKDIR FS-SYS-PUSH, ;] PRIM
   s" rmdir" [: RSI POP, RDI AT-FDCWD, RDX AT-REMOVEDIR IMM32,  NR-RMDIR FS-SYS-PUSH, ;] PRIM
   s" stat64" [: NR-STAT64 0 STAT-ROW ;] PRIM
   s" lstat64" [: NR-LSTAT64 AT-SYMLINK-NOFOLLOW STAT-ROW ;] PRIM
   \ getdents64 keeps no base cookie: the pointer is dropped.
   s" getdirentries64" [: DROP,  RDX POP, RSI POP, RDI POP,  NR-GETDIRENTRIES64 FS-SYS-PUSH, ;] PRIM
   s" epoch-seconds" [: EPOCH-ROW ;] PRIM
   s" mono-ns" [: MONO-ROW ;] PRIM
   s" getpid" [: NR-GETPID SYS-PUSH, ;] PRIM
   s" pipe" [: PIPE-ROW ;] PRIM
   s" dup2" [: RSI POP, RDI POP, RDX ZERO-REG,  NR-DUP2 SYS-PUSH, ;] PRIM
   s" fcntl" [: FCNTL-ROW ;] PRIM
   s" poll" [: POLL-ROW ;] PRIM
   s" kill" [: RSI POP, RDI POP,  NR-KILL SYS-PUSH, ;] PRIM
   s" setpgid" [: RSI POP, RDI POP,  NR-SETPGID SYS-PUSH, ;] PRIM
   s" proc-watch-open" [: BPROCWATCHOPEN ;] PRIM
   s" kill-errno" [: BKILLERRNO ;] PRIM
   s" execve" [: BEXECVE ;] PRIM
   s" fork" [: FORK, ;] PRIM
   s" wait-status" [: WAIT-STATUS-ROW ;] PRIM
   s" spawn-io" [: SPAWN-IO-ROW ;] PRIM
   s" spawn-argv-io" [: SPAWN-ARGV-IO-ROW ;] PRIM
   s" spawn-argv-env-io" [: SPAWN-ENV-IO-ROW ;] PRIM
   s" spawn-argv-env-cwd-io" [: SPAWN-CWD-IO-ROW ;] PRIM
   s" spawn-fds" [: SPAWN-FDS-ROW ;] PRIM ;

;using
;using
;using
;package
