\ boot.f - the linux-x86-64 seam's boot words, package X64BOOT: the boot's
\ mappings (VM stacks, the code region and its alias, the DATA window), the DATA
\ fill from the ELF carrier, the text size and argument vector reads, and the
\ signal machinery: the signal stack, the crash handler's install, the breakpoint handler, the signal stub and the
\ profiler's sample entry. The signal and crash words are the x86-64 side of
\ src/habu/crash.f. The Windows seam gives the same words its own forms.
HB-TARGET-LINUX? HB-TARGET-X86-64? and ?TARGET
require src/core/exit-status.f
require src/lib/string.f
require src/core/cell.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/habu/fault-record.f
require src/habu/crash-x64.f
require src/habu/primitive-registry.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/os/linux-x86-64/sys.f
require src/os/fixed-layout.f
require src/os/linux/elf.f
require src/habu/boot-x64.f
require src/os/linux-x86-64/fault-frame.f
require src/arch/x86-64/fault.f

package X64BOOT
using X64ASM
using X64CODE
using FIXED-LAYOUT   \ the guard
EXPORT ELF:HEAP-PAD-BYTES

\ mmap(rdi, len, prot, flags, -1, 0) with the address already in rdi, which the
\ syscall keeps. SYS, leaves CF set when the call failed.
: MMAP, ( n n n -- ) {: len:n prot:n flags:n :}
   RSI len IMM64,  RDX prot IMM64,  R10 flags IMM64,  R8 -1 IMM64,  R9 ZERO-REG,
   NR-MMAP SYS, ;

\ Map `len` read/write bytes exactly at rdi with `flags`. A failure returns
\ -errno (NOREPLACE's EEXIST among them) and a moved mapping another address,
\ so one comparison catches both.
: MAP-FIXED, ( n n label -- ) {: len:n flags:n bad:label :}
   len PROT-RW flags MMAP,
   RAX RDI ASM-SINK ENC-CMP-RR
   C-NE bad JCC, ;

16 constant DONTDUMP         \ MADV_DONTDUMP, include/uapi/asm-generic/mman-common.h

public

\ r8 = rsi bytes shared anonymous RX at rdi by `flags`, rdi = their RW alias;
\ a failure unmaps what it mapped, jumps to `bad`. Keeps rsi, in r9 past the
\ mmap, at `bad` too. A core leaves both views out, since writing one fills
\ every page of a shared mapping, but for the code fault-frame.f KEEP-CODE,
\ marks; mremap's copy keeps the mark. madvise is syscall 28. Clobbers rax, rcx, rdx, r9-r11.
: REGION-PAIR, ( n label -- ) {: flags:n bad:label :}
   X64CODE:LBL X64CODE:LBL {: unview:label done:label :}
   RDX PROT-RX IMM64,  R10 flags IMM64,  R8 -1 IMM64,  R9 ZERO-REG,
   NR-MMAP SYS,  C-B bad JCC,
   R9 RSI ASM-SINK ENC-MOV-RR
   RDI RAX ASM-SINK ENC-MOV-RR  RDX DONTDUMP IMM64,  28 SYS,
   RSI ZERO-REG,  RDX R9 ASM-SINK ENC-MOV-RR  R10 MREMAP-MAYMOVE IMM64,
   NR-MREMAP SYS,  C-B unview JCC,
   R8 RDI ASM-SINK ENC-MOV-RR
   RDI RAX ASM-SINK ENC-MOV-RR  RSI R9 ASM-SINK ENC-MOV-RR  RDX PROT-RW IMM64,
   NR-MPROTECT SYS,  C-AE done JCC,
   NR-MUNMAP SYS,
   RDI R8 ASM-SINK ENC-MOV-RR
   unview X64CODE:LBL,  RSI R9 ASM-SINK ENC-MOV-RR  NR-MUNMAP SYS,  bad JMP,
   done X64CODE:LBL, ;

private

\ The twin of STACK-GUARD:EMIT-MAP (src/habu/rt.f): map one guarded VM stack of
\ `cap` bytes and leave its base in `dst`. The first mapping reserves cap plus
\ three guard pages PROT_NONE; the second reopens cap bytes read/write at the
\ first PAGE-BYTES boundary at least one page in, so at least one inaccessible
\ page lies below the base and one above base + cap, and a push past the
\ capacity faults. Either failure reaches `bad` with rsi = cap plus the three
\ pages, the size its line prints: the syscall keeps the first call's rsi, and
\ the mov before the second jump leaves the flags alone.
: MAP-STACK, ( n r64 label -- ) {: cap:n dst:r64 bad:label :}
   cap STACK-ABI:PAGE-BYTES 3 * + {: span:n :}
   RDI ZERO-REG,
   span PROT-NONE MAP-ANON-PRIVATE MMAP,
   C-B bad JCC,
   RDI RAX STACK-ABI:PAGE-BYTES 2 * 1- MEM-OFF ASM-SINK ENC-LEA
   RDI STACK-ABI:PAGE-BYTES negate >IMM32 ASM-SINK ENC-AND-RI32
   cap PROT-RW MAP-ANON-PRIVATE-FIXED MMAP,
   RAX RDI ASM-SINK ENC-CMP-RR
   RSI span IMM64,
   C-NE bad JCC,
   dst RDI ASM-SINK ENC-MOV-RR ;

\ r15 = the region, shared anonymous RX where the image's region header says;
\ r12 = its RW alias (mremap of old size 0) - r15; r14 = 0. A failure reaches
\ REGION-BAD with rsi = the region's bytes, the size its line prints.
: CODE-REGION, ( -- )
   ENGINE-GPR:X64-CP >R64 {: cp:r64 :}
   cp RBASE-REG FIXED-LAYOUT:IMAGE-REGION-VA-OFF FIXED-LAYOUT:CODE-OFF - MEM-OFF ASM-SINK ENC-MOV-RM
   RSI RBASE-REG FIXED-LAYOUT:IMAGE-REGION-SIZE-OFF FIXED-LAYOUT:CODE-OFF - MEM-OFF ASM-SINK ENC-MOV-RM
   RDI cp ASM-SINK ENC-MOV-RR
   MAP-ANON-SHARED-FIXED REGION-BAD @ >LABEL REGION-PAIR,
   DELTA-REG RDI ASM-SINK ENC-MOV-RR
   DELTA-REG cp ASM-SINK ENC-SUB-RR
   ENGINE-GPR:X64-NDICT >R64 ZERO-REG, ;

\ The code area's end, r15 its start, by the image's region header; stored
\ after DATA-INIT,. Clobbers rax.
: REGION-END, ( -- )
   RAX RBASE-REG RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX FIXED-LAYOUT:IMAGE-REGION-SIZE-OFF FIXED-LAYOUT:CODE-OFF - MEM-OFF ASM-SINK ENC-MOV-RM
   RAX ENGINE-GPR:X64-CP >R64 ASM-SINK ENC-ADD-RR
   RAX END-CELL CELL! ;

\ The failure lines of MAP-STACK,, DATA-REGION, and CODE-REGION,, each followed
\ by the size the mapping asked for.
: STACK-BAD$ ( -- str )
   s" hb: mapping a guarded VM stack failed; raise the address-space limit (ulimit -v) above its size in bytes:" ;
: DATA-BAD$ ( -- str )
   s" hb: mapping the fixed data region failed; raise the address-space limit (ulimit -v) above its size in bytes:" ;
: REGION-BAD$ ( -- str )
   s" hb: mapping the code region failed; raise the address-space limit (ulimit -v) above its size in bytes:" ;

\ rax = rdi = DATA, the DATA-SIZE reservation at DATA-VA, as
\ EM-MMAP-DATA-REGION maps it.
: DATA-REGION, ( -- )
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   FIXED-LAYOUT:DATA-SIZE MAP-DATA-RESERVE DATA-BAD @ >LABEL MAP-FIXED, ;

\ TEXT-SIZE-CELL = the text content's size, read from the headers of the ELF
\ image the text base lies in. Clobbers rax.
: TEXT-SIZE, ( -- )
   RAX RBASE-REG RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX FIXED-LAYOUT:CODE-OFF >IMM32 ASM-SINK ENC-SUB-RI32
   RAX RAX FIXED-LAYOUT:IMAGE-TEXT-SIZE-OFF MEM-OFF ASM-SINK ENC-MOV-RM
   RAX FIXED-LAYOUT:IMAGE-TEXT-CONTENT-ADJ >IMM32 ASM-SINK ENC-SUB-RI32
   RAX TEXT-SIZE-CELL CELL! ;

\ mallopt(option, value) through the GOT; rax holds the function. It answers 1
\ for a known option, so its answer is dropped.
: MALLOPT, ( n n -- )
   {: option:n value:n :}
   s" mallopt" ELF:IMPORT-SLOT ELF:SLOT-OFF {: slot:n :}
   RAX TEXT-BASE,
   RAX FIXED-LAYOUT:CODE-OFF >IMM32 ASM-SINK ENC-SUB-RI32
   RAX RAX FIXED-LAYOUT:IMAGE-TAIL-VA-OFF MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX slot MEM-OFF ASM-SINK ENC-MOV-RM
   RDI option IMM64,  RSI value IMM64,
   RAX FOREIGN-CALL, ;

\ The twin of src/arch/arm64/boot.f HEAP-TRIM,: glibc's trim threshold and top
\ pad (elf.f says why), the process's first act, before any thread allocates.
\ rsp is the initial one, 16-byte aligned, and the registers a C call clobbers
\ (rax, rcx, rdx, rsi, rdi, r8-r11) hold nothing yet.
: HEAP-TRIM, ( -- )
   -1 ELF:HEAP-TRIM-BYTES MALLOPT,          \ M_TRIM_THRESHOLD
   -2 HEAP-PAD-BYTES MALLOPT, ;             \ M_TOP_PAD

\ The argument vector off the initial stack: [rsp] = argc, argv at rsp + 8,
\ envp past argv's null. Clobbers rax and rcx.
: ARGS, ( -- )
   RAX RSP MEM-AT ASM-SINK ENC-MOV-RM  RAX ARGC-CELL CELL!
   RCX RSP CELL MEM-OFF ASM-SINK ENC-LEA  RCX ARGV-CELL CELL!
   RCX RCX RAX CELL CELL MEM-IDX ASM-SINK ENC-LEA  RCX ENVP-CELL CELL! ;

\ Linux backs DATA's pages as they are touched: nothing to commit.
: DATA-COMMIT, ( -- ) ;

\ The cell runs the table's last record [from][to] names are stored before any
\ page run moves, since a move takes their pages; the syscall keeps rdi, rsi, r9.
: DATA-FILL, ( label label -- )
   {: first:label last:label :}
   LBL LBL LBL {: more:label bad:label done:label :}
   R9 last MOVABS,
   R8 R9 -16 MEM-OFF ASM-SINK ENC-MOV-RM
   RSI R9 -8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX FIXED-LAYOUT:CARRIER-VA IMM64,
   R8 RAX ASM-SINK ENC-ADD-RR
   RSI RAX ASM-SINK ENC-ADD-RR
   STORE-RUNS,
   RDI FIXED-LAYOUT:CARRIER-VA IMM64,
   R9 first MOVABS,
   more LBL,
   RAX last MOVABS,
   RAX 16 >IMM8 ASM-SINK ENC-SUB-RI8
   R9 RAX ASM-SINK ENC-CMP-RR C-AE done JCC,
   R8 R9 MEM-AT ASM-SINK ENC-MOV-RM
   RSI R9 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX FIXED-LAYOUT:DATA-VA IMM64,
   R8 RAX ASM-SINK ENC-ADD-RR
   RDX RSI ASM-SINK ENC-MOV-RR
   R10 MREMAP-MOVE-FIXED IMM64,
   NR-MREMAP SYS,
   RAX R8 ASM-SINK ENC-CMP-RR C-NE bad JCC,
   RDI RSI ASM-SINK ENC-ADD-RR
   R9 16 >IMM8 ASM-SINK ENC-ADD-RI8
   more JMP,
   bad LBL,
   s" hb: moving the image's data into the fixed data region failed; mremap answered:"
   EXIT-STATUS:SYSTEM RAX X64CRASH:DIE-LINE-VALUE,
   done LBL, ;

\ Bind the signal stub at the label. It is a `void (int)` sa_handler, so the
\ number arrives in edi; its four low bytes, pushed, are what the fd receives in
\ one write whose result it ignores. It reads the three words by their absolute
\ address, never through r13, which is the interrupted thread's own DATA; the
\ locked add orders the loads after it. It costs rax rcx rdx rsi r11, the flags
\ and a cell below its own rsp, all of which rt_sigreturn restores. Its `ret`,
\ at the second label, enters the restorer the installer named: libc sigaction
\ supplies one.
: SIGNAL-STUB, ( label label -- ) {: at:label last:label :}
   at X64CODE:LBL,
   X64CODE:LBL X64CODE:LBL {: resend:label done:label :}
   X64ASM:RDI X64CODE:ASM-SINK X64ASM:ENC-PUSH
   1 FLIGHT-ADD,
   X64ASM:RAX SIGNAL-ABI:STUBBED-CELL ABI-WORD-VA IMM64,
   X64ASM:RSI X64ASM:RAX X64ASM:MEM-AT X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RCX X64ASM:RDI X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  X64ASM:RCX X64CODE:ASM-SINK X64ASM:ENC-DEC
   X64ASM:RSI X64CODE:ASM-SINK X64ASM:ENC-SHR-CL
   X64ASM:RSI 1 X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-AND-RI8
   X64ASM:C-E resend X64CODE:JCC,
   X64ASM:RAX FD-WORD-VA IMM64,
   X64ASM:RDX X64ASM:RAX X64ASM:MEM-AT X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RDX X64ASM:RDX X64CODE:ASM-SINK X64ASM:ENC-TEST-RR
   X64ASM:C-E resend X64CODE:JCC,
   X64ASM:RDI X64ASM:RDX X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:RSI X64ASM:RSP X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:RDX SIGNO-BYTES X64CODE:IMM32,
   X64ASM:RAX NR-WRITE X64CODE:IMM32,
   X64CODE:ASM-SINK X64ASM:ENC-SYSCALL
   done X64CODE:JMP,
   resend X64CODE:LBL,
   X64ASM:RAX NR-GETPID X64CODE:IMM32,
   X64CODE:ASM-SINK X64ASM:ENC-SYSCALL
   X64ASM:RSI X64ASM:RDI X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:RDI X64ASM:RAX X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:RAX NR-KILL X64CODE:IMM32,
   X64CODE:ASM-SINK X64ASM:ENC-SYSCALL
   done X64CODE:LBL,
   -1 FLIGHT-ADD,
   X64ASM:RDI X64CODE:ASM-SINK X64ASM:ENC-POP
   last X64CODE:LBL,  X64CODE:RET, ;

\ The sample entry's frame: the ucontext's address, then the data stack the
\ sampler and the limit word run on: 64 cells, the return address right above.
\ The kernel enters 8 bytes past a 16-byte boundary, so the frame aligns the
\ call.
512 constant SAMPLE-DS
SAMPLE-DS CELL + constant SAMPLE-FRAME
public

\ Bind the profiler's SIGALRM entry at the first label, its restorer at the
\ second. It passes the sampler the interrupted rip, rsp, no link register and
\ rbp, the frame records' chain, but in a throw's switch the staged rip and
\ rbp. r13 is zero under the sampler, so a DATA read faults; its true must
\ mean the saved r13 is DATA, for the limit word. The dictionary base it passes
\ is the main DATA's DBASE-CELL, every thread's.
: SAMPLE-ENTRY, ( label label -- ) {: at:label rest:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: leave:label limit:label kept:label :}
   at X64CODE:LBL,
   RSP SAMPLE-FRAME >IMM32 ASM-SINK ENC-SUB-RI32
   RDX RSP MEM-AT ASM-SINK ENC-MOV-MR
   RAX RDX UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 2 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ZERO-REG,  RAX RSP 3 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX RBP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 4 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 5 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX DBASE-CELL ABI-WORD-VA IMM64,  RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RAX RSP 6 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RSP CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX LSWITCH @ >LABEL MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B kept JCC,
   RCX LSWITCHED @ >LABEL MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-AE kept JCC,
   RAX RDX SWITCH-PC UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX SWITCH-FP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 4 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   kept X64CODE:LBL,
   DSTACK-REG RSP 7 CELL * MEM-OFF ASM-SINK ENC-LEA
   RBASE-REG ZERO-REG,
   RAX PROVIDED-XT:SAMPLE-CELL ABI-WORD-VA IMM64,  RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E leave JCC,
   RAX ASM-SINK ENC-CALL-REG
   RAX DSTACK-REG CELL negate MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE limit JCC,
   leave X64CODE:LBL,
   RSP SAMPLE-FRAME >IMM32 ASM-SINK ENC-ADD-RI32
   RET,
   limit X64CODE:LBL,
   RDX RSP MEM-AT ASM-SINK ENC-MOV-RM
   RBASE-REG RDX RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX PROVIDED-XT:LIMIT-CELL ABI-WORD-VA IMM64,  RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-CALL-REG  ASM-SINK ENC-UD2
   rest RESTORER, ;

\ The twin of crash.f C-SIGNAL-STACK: rsp drops STACK-ABI:SIGNAL-BYTES and the
\ band above it is registered, so the crash handler, installed SA_ONSTACK, has
\ a stack when a machine-stack overflow has left rsp in the kernel's guard. It
\ clobbers rax rcx rdi rsi r11.
: SIGNAL-BAND, ( bool -- )
   X64CODE:LBL {: recorded:bool ok:label :}
   RSP STACK-ABI:SIGNAL-BYTES >IMM32 ASM-SINK ENC-SUB-RI32
   RAX RSP ASM-SINK ENC-MOV-RR                                   \ the band's base
   RSP SS-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RAX RSP SS-SP MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ZERO-REG,  RAX RSP SS-FLAGS MEM-OFF ASM-SINK ENC-MOV-MR
   RAX STACK-ABI:SIGNAL-BYTES IMM64,  RAX RSP SS-SIZE MEM-OFF ASM-SINK ENC-MOV-MR
   RDI RSP ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  NR-SIGALTSTACK SYS,
   RSP RSP SS-BYTES MEM-OFF ASM-SINK ENC-LEA                     \ the frame back, CF kept
   C-AE ok JCC,
   s" hb: registering the signal stack failed (sigaltstack)" EXIT-STATUS:SYSTEM
   recorded if X64CRASH:DIE-LINE-LEAVE, else X64CRASH:DIE-LINE, then
   ok X64CODE:LBL, ;

: SIGNAL-STACK, ( -- ) false SIGNAL-BAND, ;

\ SIGNAL-STACK, inside a frame record, which its die line closes first.
: SIGNAL-STACK-IN-RECORD, ( -- ) true SIGNAL-BAND, ;

\ The way out of the code that registered: SS_DISABLE, then the caller gives
\ the band back. Its result goes unchecked because it cannot fail off the
\ alternate stack: the one failure of a well-formed disable is a thread running
\ on its alternate stack, and rsp is below the band. It clobbers rax rcx rdi
\ rsi r11.
: SIGNAL-STACK-OFF, ( -- )
   RSP SS-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RAX SS-DISABLE IMM64,  RAX RSP SS-FLAGS MEM-OFF ASM-SINK ENC-MOV-MR
   RDI RSP ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  NR-SIGALTSTACK SYS,
   RSP SS-BYTES >IMM8 ASM-SINK ENC-ADD-RI8 ;


private

\ The breakpoint handler, the twin of src/habu/habu2.f EMIT-TRAPH, entered on
\ SIGTRAP with rdi = the signal, rsi = the siginfo and rdx = the ucontext; int3
\ leaves the saved rip one past itself. A trap outside the code area, where
\ the saved r13 is not DATA, or at an address no BPTAB slot holds, is no
\ breakpoint: it jumps to the crash handler with rdi, rsi and rdx as the kernel
\ gave them. A hit adds one to the slot's hits and, past its skip, writes
\ habu-bp: and the address, the data stack's top, habu-bp-lr: and the cell at
\ the saved rsp, the caller's return address at a word's entry, habu-bp-stack:
\ and the stack from its base, then habu-bp-watch: and each watch cell's
\ address and value when the watch table holds any. A persistent slot resumes
\ at its trampoline; a one-shot one gives the entry its first byte back
\ through the region's RW alias, empties the slot and resumes on the entry.
\ From the hit on it keeps the ucontext in rbx, the slot in r12, DATA in r13
\ and the entry in r14, which neither the printer nor `syscall` writes; its
\ `ret` enters the restorer.
32 constant BP-SLOT                     \ address, saved word, hits, ctrl
5 constant BP-SLOT-SHIFT
8 constant BP-WORD
16 constant BP-HITS
24 constant BP-CTRL                     \ skip << 1 | persistent

: BP-HEAD$ ( -- str ) S\" habu-bp:\n" ;
: BP-CONT$ ( -- str ) S\" habu-bp-cont:\n" ;
: BP-LR$ ( -- str ) S\" habu-bp-lr:\n" ;
: BP-STACK$ ( -- str ) S\" habu-bp-stack:\n" ;
: BP-WATCH$ ( -- str ) S\" habu-bp-watch:\n" ;

\ One line from the text at the label, n bytes, to fd 2.
: BP-LINE, ( label n -- ) {: at:label u:n :}
   RDI STDERR IMM64,  RSI at MOVABS,  RDX u IMM64,  NR-WRITE SYS, ;

: BP-HEX, ( -- ) HEX-AT @ >LABEL VALUE-ORDER PRINT, ;

\ r10 = the slot holding the address in rax, else on to `miss`.
: BP-SCAN, ( label -- ) {: miss:label :}
   X64CODE:LBL X64CODE:LBL {: scan:label hit:label :}
   R9 RDX RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   R10 R9 BPTAB-OFF MEM-OFF ASM-SINK ENC-LEA
   R11 R10 BREAKPOINT:SLOTS BP-SLOT * MEM-OFF ASM-SINK ENC-LEA
   scan X64CODE:LBL,
      R10 R11 ASM-SINK ENC-CMP-RR  C-AE miss JCC,
      RCX R10 MEM-AT ASM-SINK ENC-MOV-RM
      RCX RAX ASM-SINK ENC-CMP-RR  C-E hit JCC,
      R10 BP-SLOT >IMM8 ASM-SINK ENC-ADD-RI8
      scan JMP,
   hit X64CODE:LBL,
   RBX RDX ASM-SINK ENC-MOV-RR  R12 R10 ASM-SINK ENC-MOV-RR
   R13 R9 ASM-SINK ENC-MOV-RR  R14 RAX ASM-SINK ENC-MOV-RR ;

\ The address, the stack's top when the stack holds one, and the return address.
: BP-PRINT-HIT, ( label label -- ) {: head:label lr:label :}
   X64CODE:LBL {: empty:label :}
   head BP-HEAD$ STR:LEN BP-LINE,
   X64ASM:RAX X64ASM:R14 X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  BP-HEX,
   X64ASM:R15 X64ASM:R13 STACK-ABI:BASE-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RCX X64ASM:RBX DSTACK-REG UC-GREG X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RCX X64ASM:R15 X64CODE:ASM-SINK X64ASM:ENC-CMP-RR  X64ASM:C-BE empty X64CODE:JCC,
   X64ASM:RAX X64ASM:RCX CELL negate X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM  BP-HEX,
   empty X64CODE:LBL,
   lr BP-LR$ STR:LEN BP-LINE,
   X64ASM:RCX X64ASM:RBX X64ASM:RSP UC-GREG X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RAX X64ASM:RCX X64ASM:MEM-AT X64CODE:ASM-SINK X64ASM:ENC-MOV-RM  BP-HEX, ;

: BP-PRINT-CONT, ( label -- ) {: cont:label :}
   cont BP-CONT$ STR:LEN BP-LINE,
   NR-GETTID SYS, BP-HEX,
   RAX RBX RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM BP-HEX, ;

\ The data stack from its base, r15, up to the saved stack pointer.
: BP-PRINT-STACK, ( label -- ) {: head:label :}
   X64CODE:LBL X64CODE:LBL {: next:label done:label :}
   head BP-STACK$ STR:LEN BP-LINE,
   next X64CODE:LBL,
      RCX RBX DSTACK-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
      R15 RCX ASM-SINK ENC-CMP-RR  C-AE done JCC,
      RAX R15 MEM-AT ASM-SINK ENC-MOV-RM  BP-HEX,
      R15 CELL >IMM8 ASM-SINK ENC-ADD-RI8
      next JMP,
   done X64CODE:LBL, ;

\ Each watch cell's address and value, r15 walking the table to r9.
: BP-PRINT-WATCH, ( label -- ) {: head:label :}
   X64CODE:LBL X64CODE:LBL {: next:label done:label :}
   X64ASM:RCX X64ASM:R13 BPWN-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RCX X64ASM:RCX X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-E done X64CODE:JCC,
   X64ASM:R15 X64ASM:R13 BPWBASE-CELL X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:R15 X64ASM:R15 X64CODE:ASM-SINK X64ASM:ENC-TEST-RR  X64ASM:C-E done X64CODE:JCC,
   X64ASM:R9 X64ASM:R15 X64ASM:RCX CELL 0 X64ASM:MEM-IDX X64CODE:ASM-SINK X64ASM:ENC-LEA
   head BP-WATCH$ STR:LEN BP-LINE,
   next X64CODE:LBL,
      R15 R9 ASM-SINK ENC-CMP-RR  C-AE done JCC,
      R10 R15 MEM-AT ASM-SINK ENC-MOV-RM
      RAX R10 ASM-SINK ENC-MOV-RR  BP-HEX,
      RAX R10 MEM-AT ASM-SINK ENC-MOV-RM  BP-HEX,
      R15 CELL >IMM8 ASM-SINK ENC-ADD-RI8
      next JMP,
   done X64CODE:LBL, ;

: BP-RESUME, ( -- )
   X64CODE:LBL X64CODE:LBL {: tramp:label done:label :}
   RAX R12 BP-CTRL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX 1 >IMM32 ASM-SINK ENC-TEST-RI32  C-NE tramp JCC,
   RAX R12 BP-WORD MEM-OFF ASM-SINK ENC-MOV-RM
   RCX R14 ASM-SINK ENC-MOV-RR  RCX R13 REGION-ALIAS:DELTA-CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RAX R64>N >R8 RCX MEM-AT ASM-SINK ENC-MOV8-MR
   RAX ZERO-REG,  RAX R12 MEM-AT ASM-SINK ENC-MOV-MR
   R14 RBX UC-RIP MEM-OFF ASM-SINK ENC-MOV-MR
   done JMP,
   tramp X64CODE:LBL,
   RAX R12 ASM-SINK ENC-MOV-RR  RAX R13 ASM-SINK ENC-SUB-RR
   RAX BPTAB-OFF >IMM32 ASM-SINK ENC-SUB-RI32
   RAX BP-SLOT-SHIFT >IMM8 ASM-SINK ENC-SHR-RI8
   RAX RAX BREAKPOINT:TRAMP >IMM8 ASM-SINK ENC-IMUL-RRI8
   RAX R13 BPTRAMP-CELL MEM-OFF ASM-SINK ENC-ADD-RM
   RAX RBX UC-RIP MEM-OFF ASM-SINK ENC-MOV-MR
   done X64CODE:LBL, ;

\ Bind the handler at the first label; the second is the crash handler's. A C
\ entry, it opens no frame record.
: BP-HANDLER, ( label label -- ) {: at:label crash:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: resume:label head:label lr:label stack:label watch:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: cont:label normal:label stack-dump:label :}
   X64CODE:LBL {: end:label :}
   s" (BP-HANDLER)" at LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   at X64CODE:LBL,
   RAX RDX UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  RAX ASM-SINK ENC-DEC
   R8 FIXED-LAYOUT:DATA-VA IMM64,
   RAX R8 START-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-B crash JCC,
   RAX R8 END-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-AE crash JCC,
   crash BP-SCAN,
   RAX R12 BP-HITS MEM-OFF ASM-SINK ENC-MOV-RM  RAX ASM-SINK ENC-INC
   RAX R12 BP-HITS MEM-OFF ASM-SINK ENC-MOV-MR
   RCX R12 BP-CTRL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX 2 >IMM32 ASM-SINK ENC-CMP-RI32 C-NE normal JCC,
   head BP-HEAD$ STR:LEN BP-LINE,
   RAX R14 ASM-SINK ENC-MOV-RR BP-HEX,
   cont BP-PRINT-CONT,
   R15 R13 STACK-ABI:BASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   stack-dump JMP,
   normal X64CODE:LBL,
   RCX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   RAX RCX ASM-SINK ENC-CMP-RR  C-BE resume JCC,      \ hits <= skip: silent
   head lr BP-PRINT-HIT,
   stack-dump X64CODE:LBL,
   stack BP-PRINT-STACK,
   watch BP-PRINT-WATCH,
   resume X64CODE:LBL,
   BP-RESUME,
   X64CODE:RET,
   end X64CODE:LBL,
   head BP-HEAD$ X64CODE:DATA-AFTER  lr BP-LR$ X64CODE:DATA-AFTER
   cont BP-CONT$ X64CODE:DATA-AFTER
   stack BP-STACK$ X64CODE:DATA-AFTER  watch BP-WATCH$ X64CODE:DATA-AFTER
   X64CODE:DATA-AFTER, ;

\ Install the handler at a label for crash.f's signals, each returning through
\ the restorer at the other, on the alternate stack SIGNAL-STACK, registered,
\ with the profiler's tick held.
\ Unchecked, as crash.f's install is: a rejected install leaves that signal's
\ default action.
: INSTALL-CRASH, ( label label -- ) {: at:label rest:label :}
   SA-SIGINFO SA-ONSTACK or {: flags:n :}
   SIGILL flags at rest SIGACTION-TICK-HELD,
   SIGTRAP flags at rest SIGACTION-TICK-HELD,
   SIGBUS flags at rest SIGACTION-TICK-HELD,
   SIGFPE flags at rest SIGACTION-TICK-HELD,
   SIGSEGV flags at rest SIGACTION-TICK-HELD, ;

\ SIGTRAP repointed from the crash handler at the breakpoint handler at the
\ first label; an engine's only (a program has no breakpoints).
: TRAP, ( label label -- ) {: trap:label rest:label :}
   SIGTRAP SA-SIGINFO SA-ONSTACK or trap rest SIGACTION-TICK-HELD, ;

\ Bind the crash handler at crash, its restorer at rest and the signal stub at
\ stub, laid out together and ending at last, so GUARDS, tells them by one band.
\ Each is a record of its own, the crash handler's printer too; of them only
\ the printer, which is called, opens a frame record.
: FAULT-STUBS, ( label label label label -- ) {: crash:label rest:label stub:label last:label :}
   X64CODE:LBL {: end:label :}
   crash rest last CRASH-HANDLER,
   rest RESTORER,
   stub last SIGNAL-STUB,
   end X64CODE:LBL,
   s" (CRASH-HANDLER)" crash LABEL>N HEX-AT @ ENGINE-PRIMS:HELPER-REGISTER
   s" (CRASH-HEX)" HEX-AT @ rest LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (CRASH-RESTORER)" rest LABEL>N stub LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   s" (SIGNAL-STUB)" stub LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER ;

public

\ rax = this thread's pointer: glibc's fs:0 is the value pthread_self answers.
: CB-SELF, ( -- )
   X64ASM:RAX 0 X64CODE:ASM-SINK X64ASM:ENC-MOV-FS ;

\ Nothing: a system call reads or writes an untouched page of DATA as code does.
: ALLOT-COMMIT, ( -- ) ;

;using   \ FIXED-LAYOUT
;using
;using
;package
