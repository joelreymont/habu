\ boot.f - the linux-x86-64 seam's boot words, package X64BOOT: the boot's
\ mappings (VM stacks, the code region and its alias, the DATA window, the
\ occurrence table), the DATA fill from the ELF carrier, the text size and
\ argument vector reads, and the signal machinery: the signal stack, the
\ actions, the crash and breakpoint handlers, the signal stub and the
\ profiler's sample entry. The signal and crash words are the x86-64 side of
\ src/habu/crash.f. The Windows seam gives the same words its own forms.
require src/core/exit-status.f
require src/lib/string.f
require src/core/cell.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/habu/fault-record.f
require src/habu/crash-x64.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/os/linux-x86-64/sys.f
require src/os/fixed-layout.f
require src/habu/boot-x64.f

package X64BOOT
using X64ASM
using X64CODE
using FIXED-LAYOUT   \ the guard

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

public

\ r8 = REGION bytes shared anonymous RX at rdi by `flags`, rdi = their RW alias;
\ a failure unmaps what it mapped, jumps to `bad`. Clobbers rax, rcx, rdx, rsi, r9-r11.
: REGION-PAIR, ( n label -- ) {: flags:n bad:label :}
   X64CODE:LBL X64CODE:LBL {: unview:label done:label :}
   REGION PROT-RX flags MMAP,  C-B bad JCC,
   RDI RAX ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  RDX REGION IMM64,  R10 MREMAP-MAYMOVE IMM64,
   NR-MREMAP SYS,  C-B unview JCC,
   R8 RDI ASM-SINK ENC-MOV-RR
   RDI RAX ASM-SINK ENC-MOV-RR  RSI REGION IMM64,  RDX PROT-RW IMM64,
   NR-MPROTECT SYS,  C-AE done JCC,
   NR-MUNMAP SYS,
   RDI R8 ASM-SINK ENC-MOV-RR
   unview X64CODE:LBL,  RSI REGION IMM64,  NR-MUNMAP SYS,  bad JMP,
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

\ r13 = the region, shared anonymous RX at image base + REGION-OFF; r12 = its
\ RW alias (mremap of old size 0) - r13; r15 = past its records; r14 = 0.
: CODE-REGION, ( -- )
   DBASE-REG RBASE-REG REGION-OFF FIXED-LAYOUT:CODE-OFF - MEM-OFF ASM-SINK ENC-LEA
   RDI DBASE-REG ASM-SINK ENC-MOV-RR
   MAP-ANON-SHARED-FIXED REGION-BAD @ >LABEL REGION-PAIR,
   DELTA-REG RDI ASM-SINK ENC-MOV-RR
   DELTA-REG DBASE-REG ASM-SINK ENC-SUB-RR
   ENGINE-GPR:X64-CP >R64 DBASE-REG DICT-SIZE MEM-OFF ASM-SINK ENC-LEA
   ENGINE-GPR:X64-NDICT >R64 ZERO-REG, ;

\ The failure lines of MAP-STACK,, DATA-REGION,, OCC-INIT, and CODE-REGION,,
\ each followed by the size the mapping asked for.
: STACK-BAD$ ( -- str )
   s" hb: mapping a guarded VM stack failed; raise the address-space limit (ulimit -v) above its size in bytes:" ;
: DATA-BAD$ ( -- str )
   s" hb: mapping the fixed data region failed; raise the address-space limit (ulimit -v) above its size in bytes:" ;
: OCC-BAD$ ( -- str )
   s" hb: mapping the definition occurrence table failed; raise the address-space limit (ulimit -v) above its size in bytes:" ;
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

\ The argument vector off the initial stack: [rsp] = argc, argv at rsp + 8,
\ envp past argv's null. Clobbers rax and rcx.
: ARGS, ( -- )
   RAX RSP MEM-AT ASM-SINK ENC-MOV-RM  RAX ARGC-CELL CELL!
   RCX RSP CELL MEM-OFF ASM-SINK ENC-LEA  RCX ARGV-CELL CELL!
   RCX RCX RAX CELL CELL MEM-IDX ASM-SINK ENC-LEA  RCX ENVP-CELL CELL! ;

: OCC-INIT, ( -- )
   RDI ZERO-REG,
   DEF-OCC:STATE-BYTES PROT-RW MAP-ANON-PRIVATE MMAP,
   C-B OCC-BAD @ >LABEL JCC,
   OCC-FILL, ;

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
\ address, never through rbp, which is the interrupted thread's own DATA; the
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

\ The kernel's own struct sigaction on x86-64, which is not glibc's: the
\ handler, the flags, the restorer, then the blocked mask, SIGSET-BYTES wide,
\ the size rt_sigaction also takes as its fourth argument.
0 constant SA-HANDLER
8 constant SA-FLAGS
$10 constant SA-RESTORER-AT
$18 constant SA-MASK
$20 constant SA-BYTES
8 constant SIGSET-BYTES

\ The action names its restorer. x86-64 has no default one: the kernel will not
\ build a handler's frame for an action without it and kills the process with
\ SIGSEGV instead.
$04000000 constant SA-RESTORER

\ struct sigcontext's slot for each register, by register number: rax rcx rdx
\ rbx rsp rbp rsi rdi, then r8-r15. The kernel lays the slots out r8-r15, rdi,
\ rsi, rbp, rbx, rdx, rax, rcx, rsp, and rip after them.
create GREG-SLOTS
   13 c, 14 c, 12 c, 11 c, 15 c, 10 c, 9 c, 8 c,
   0 c, 1 c, 2 c, 3 c, 4 c, 5 c, 6 c, 7 c,

\ The ucontext's struct sigcontext: where its first slot, r8's, lies, and where
\ rip's lies past the sixteen general registers.
$28 constant UC-GREGS
UC-GREGS 16 CELL * + constant UC-RIP

\ The ucontext offset of the slot that holds a register as the signal
\ interrupted it. The kernel restores every register from its slot when the
\ handler returns, so writing a slot changes the context that resumes.
: UC-GREG ( r64 -- n ) R64>N GREG-SLOTS + c@ CELL * UC-GREGS + ;

public

\ The flag that enters a handler with the signal number in rdi, the siginfo in
\ rsi and the ucontext in rdx, and has the kernel fill the siginfo.
4 constant SA-SIGINFO

\ Bind the restorer at the label: rt_sigreturn, which resumes the interrupted
\ context from the ucontext and never returns. A handler's `ret` enters it, so
\ it goes where no other control falls in.
: RESTORER, ( label -- )
   X64CODE:LBL,
   RAX NR-SIGRETURN IMM32,
   ASM-SINK ENC-SYSCALL ;

\ Install the handler whose address a register holds for signal n with the
\ given flags, returning through the restorer bound at the label; SA-RESTORER
\ joins the flags. The action is built on the machine stack and rsp comes back
\ where it was. The handler is stored before anything is clobbered, so any
\ register but rsp, and rdi under SIGACTION-AT,, may hold it. It clobbers rax
\ rcx rdx rsi rdi r10 r11 and leaves CF set when the call failed, as SYS,
\ does: the lea that gives the frame back keeps the flags. SIGACTION-RDI,
\ installs it for the signal rdi holds.
: SIGACTION-RDI, ( n r64 label -- ) {: flags:n handler:r64 rest:label :}
   RSP SA-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   handler RSP SA-HANDLER MEM-OFF ASM-SINK ENC-MOV-MR
   RAX flags SA-RESTORER or IMM64,  RAX RSP SA-FLAGS MEM-OFF ASM-SINK ENC-MOV-MR
   RAX rest MOVABS,  RAX RSP SA-RESTORER-AT MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ZERO-REG,  RAX RSP SA-MASK MEM-OFF ASM-SINK ENC-MOV-MR
   RSI RSP ASM-SINK ENC-MOV-RR  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM64,
   NR-SIGACTION SYS,
   RSP RSP SA-BYTES MEM-OFF ASM-SINK ENC-LEA ;

: SIGACTION-AT, ( n n r64 label -- ) {: sig:n flags:n handler:r64 rest:label :}
   RDI sig IMM64,  flags handler rest SIGACTION-RDI, ;

\ The same for the handler at a label, through rax.
: SIGACTION, ( n n label label -- ) {: sig:n flags:n handler:label rest:label :}
   RAX handler MOVABS,
   sig flags RAX rest SIGACTION-AT, ;

private
\ The sample entry's frame: the ucontext's address, then the data stack the
\ sampler and the limit word run on: 64 cells, the return address right above.
\ The kernel enters 8 bytes past a 16-byte boundary, so the frame aligns the
\ call.
512 constant SAMPLE-DS
SAMPLE-DS CELL + constant SAMPLE-FRAME
public

\ Bind the profiler's SIGALRM entry at the first label, its restorer at the
\ second. rbp is zero under the sampler, so a DATA read faults; its true must
\ mean the saved rbp is DATA, for the limit word.
: SAMPLE-ENTRY, ( label label -- ) {: at:label rest:label :}
   X64CODE:LBL X64CODE:LBL {: leave:label limit:label :}
   at X64CODE:LBL,
   RSP SAMPLE-FRAME >IMM32 ASM-SINK ENC-SUB-RI32
   RDX RSP MEM-AT ASM-SINK ENC-MOV-MR
   RAX RDX UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 2 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ZERO-REG,  RAX RSP 3 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RSP 4 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX RBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 5 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
   RAX RDX DBASE-REG UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  RAX RSP 6 CELL * MEM-OFF ASM-SINK ENC-MOV-MR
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

$08000000 constant SA-ONSTACK

\ The kernel's stack_t, which sigaltstack reads and writes: the base, the int
\ flags, the size; and the flag that ends a registration.
0 constant SS-SP
8 constant SS-FLAGS
16 constant SS-SIZE
24 constant SS-BYTES
2 constant SS-DISABLE

\ The twin of crash.f C-SIGNAL-STACK: rsp drops STACK-ABI:SIGNAL-BYTES and the
\ band above it is registered, so the crash handler, installed SA_ONSTACK, has
\ a stack when a machine-stack overflow has left rsp in the kernel's guard. It
\ clobbers rax rcx rdi rsi r11.
: SIGNAL-STACK, ( -- )
   X64CODE:LBL {: ok:label :}
   RSP STACK-ABI:SIGNAL-BYTES >IMM32 ASM-SINK ENC-SUB-RI32
   RAX RSP ASM-SINK ENC-MOV-RR                                   \ the band's base
   RSP SS-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RAX RSP SS-SP MEM-OFF ASM-SINK ENC-MOV-MR
   RAX ZERO-REG,  RAX RSP SS-FLAGS MEM-OFF ASM-SINK ENC-MOV-MR
   RAX STACK-ABI:SIGNAL-BYTES IMM64,  RAX RSP SS-SIZE MEM-OFF ASM-SINK ENC-MOV-MR
   RDI RSP ASM-SINK ENC-MOV-RR  RSI ZERO-REG,  NR-SIGALTSTACK SYS,
   RSP RSP SS-BYTES MEM-OFF ASM-SINK ENC-LEA                     \ the frame back, CF kept
   C-AE ok JCC,
   s" hb: registering the signal stack failed (sigaltstack)"
   EXIT-STATUS:SYSTEM X64CRASH:DIE-LINE,
   ok X64CODE:LBL, ;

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

\ The twin of crash.f EMIT-CRASH-HANDLER. The kernel enters it with rdi = the
\ signal, rsi = the siginfo and rdx = the ucontext. It returns only through
\ the restorer, to resume the thread at another rip, so it owns every
\ register: it keeps those three and the text base where neither the printer
\ nor `syscall` writes.
\
\ It gives a signal the first of crash.f's rows that holds, rows 1 to 6 only to
\ a SIGSEGV or SIGBUS:
\ 0. a saved rip in the crash handler's own code: death by the signal, no dump;
\ 1. not a fetch (rip = fault address), and the fault address within
\    STACK-ABI:MACHINE-REACH of the saved rsp, either side, whatever code
\    faulted: crash.f's machine-stack record, `at` the saved rip, and exit
\    EXIT-STATUS:STACK-BOUNDS;
\ 2. not Habu code -- a saved rbp of 0, code interrupted on this thread's
\    signal stack, or a code pc in the signal handlers FAULT-STUBS, lays out
\    or outside the image's text and the code region's code, or a fetch from
\    a call to foreign code, whose return point holds its FOREIGN-MARK: the
\    dump, read through no saved register but [saved rsp] and the mark, which
\    MARK, bounds. The code pc is the saved rip, or for a fetch the call that
\    jumped, at the return point less 1 it left at [saved rsp], read with no
\    bound: a fetch leaves rsp where the jumping code's stack was, as a call
\    wrote [rsp] and a jmp or ret left rsp in the stack, and a fault reading
\    it is row 0's;
\ 3. FAULT-MARK-CELL set in the saved rbp's DATA, a fault while one is
\    delivered: the dump;
\ 4. the data stack's low guard page and FLOORREC-CELL set: the thread resumes
\    at FLOORREC-CELL's entry, the underdepth throw;
\ 5. the page below a data, return or loop stack's base or the page at its
\    capacity: that stack's record, `in` the word at the saved rip, and exit
\    EXIT-STATUS:STACK-BOUNDS; a base that is zero or not PAGE-BYTES aligned
\    is no stack;
\ 6. anything else, a fetch included: it sets FAULT-MARK-CELL, writes the
\    E-MEMORY-FAULT record, a jump's for a fetch or for a #GP an exec call
\    raised, as a target that is not canonical does, with the target as its
\    address, `in` the word at the code pc, or at the caller's return point
\    less 1 when the jumping call's return point holds EXEC-MARK, a
\    primitive's call of a passed execution token (execute, catch, c2-invoke
\    ...), and resumes the thread at LFAULTREC with rax =
\    EXIT-STATUS:MEMORY-FAULT and every other register as it faulted, so rbp
\    is DATA, where the kernel's THROW, throws the code.
\
\ The dump, which every other signal takes too, writes to fd 2, one write per
\ line: HEAD$, then sixteen lowercase hex digits per line for the signal, the
\ sixteen registers by number and rip, then the 24 bytes from rip - 8 as three
\ cells in memory order, each 0 unless its eight bytes lie in the code region.
\ The region lies a fixed distance past the text, so its base comes
\ rip-relative, never from the saved r13, and the handler reads no address it
\ cannot prove mapped. Then the process dies by the signal itself, as crash.f
\ C-CRASH-RERAISE does and as row 0 does without the dump: SIG_DFL for it,
\ tgkill to this thread, where it stays pending while its handler runs, and
\ rt_sigreturn, which restores the interrupted context and mask, so it is
\ delivered at the faulting rip.
4 constant SIGILL
5 constant SIGTRAP
7 constant SIGBUS
8 constant SIGFPE
11 constant SIGSEGV
$10 constant SI-ADDR                    \ siginfo_t._sifields._sigfault.si_addr
REGION-OFF FIXED-LAYOUT:CODE-OFF - constant REGION-FROM-TEXT

\ Where the handler keeps the signal, the siginfo, the ucontext, the text base
\ and the code region's base.
: SIG-REG ( -- r64 ) R12 ;
: INFO-REG ( -- r64 ) R13 ;
: UC-REG ( -- r64 ) RBX ;
: TEXT-REG ( -- r64 ) R14 ;
: REGION-REG ( -- r64 ) R15 ;

\ A line is sixteen digits and a newline, built in LINE-FRAME bytes below rsp.
\ Digit n takes the value's nibble n, counted from the least significant, to
\ place n xor the order mask: VALUE-ORDER puts the most significant nibble
\ first, MEMORY-ORDER each byte's two digits in address order.
16 constant DIGITS
DIGITS 1+ constant LINE-BYTES
3 CELL * constant LINE-FRAME
15 constant VALUE-ORDER
1 constant MEMORY-ORDER
$F constant NIBBLE

: HEX$ ( -- str ) s" 0123456789abcdef" ;
: HEAD$ ( -- str )
   S\" habu-crash regs [sig rax rcx rdx rbx rsp rbp rsi rdi r8..r15 rip] code [rip-8 rip rip+8], hex one-per-line:\n" ;

\ Bind the printer at the label: called with rax = the value and rdx = the
\ order mask, it writes one line to fd 2 in one write. It clobbers rax rcx rdx
\ rsi rdi r8 r11.
: HEX-LINE, ( label -- ) {: at:label :}
   X64CODE:LBL X64CODE:LBL {: digits:label next:label :}
   RDI R64>N >R8 {: low:r8 :}
   at X64CODE:LBL,
   RSP LINE-FRAME >IMM8 ASM-SINK ENC-SUB-RI8
   R8 digits MOVABS,
   RCX ZERO-REG,
   next X64CODE:LBL,
      RSI RCX ASM-SINK ENC-MOV-RR  RSI RDX ASM-SINK ENC-XOR-RR
      RDI RAX ASM-SINK ENC-MOV-RR  RDI NIBBLE >IMM8 ASM-SINK ENC-AND-RI8
      RDI R8 RDI 1 0 MEM-IDX ASM-SINK ENC-MOVZX-8-RM
      low RSP RSI 1 0 MEM-IDX ASM-SINK ENC-MOV8-MR
      RAX 4 >IMM8 ASM-SINK ENC-SHR-RI8
      RCX ASM-SINK ENC-INC
      RCX DIGITS >IMM8 ASM-SINK ENC-CMP-RI8  C-NE next JCC,
   RDI STR:LF IMM64,  low RSP DIGITS MEM-OFF ASM-SINK ENC-MOV8-MR
   RDI STDERR IMM64,  RSI RSP ASM-SINK ENC-MOV-RR  RDX LINE-BYTES IMM64,
   NR-WRITE SYS,
   X64ASM:RSP LINE-FRAME X64ASM:>IMM8 X64CODE:ASM-SINK X64ASM:ENC-ADD-RI8
   X64CODE:RET,
   digits HEX$ X64CODE:DATA-AFTER ;

: PRINT, ( label n -- ) {: hex:label order:n :}
   RDX order IMM64,  hex CALL, ;

\ One VM stack's guard case, with rdi = DATA and rsi = the fault address: rax
\ = its base from the DATA cell `base`, skipped when that is zero or not
\ PAGE-BYTES aligned; a fault in the page below the base branches to `hit`,
\ then what the quotation emits adds the capacity to rax and a fault in the
\ page there branches to `hit` too. It clobbers rax and rcx.
: GUARD-CASE, ( [ -- ] n label -- ) {: base:n hit:label :}
   X64CODE:LBL {: next:label :}
   RAX RDI base MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E next JCC,
   RAX STACK-ABI:PAGE-BYTES 1- >IMM32 ASM-SINK ENC-TEST-RI32  C-NE next JCC,
   RCX RSI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-SUB-RR
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-CMP-RI32  C-B hit JCC,
   execute
   RCX RSI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-SUB-RR
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-CMP-RI32  C-B hit JCC,
   next X64CODE:LBL, ;

\ Row 4, rdi = DATA and rsi = the fault address: a fault in the page below the
\ data stack's base, FLOORREC-CELL set, resumes the thread at that entry, the
\ kernel's underdepth throw.
: DATA-RECOVER, ( -- )
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: next:label resume:label done:label :}
   RCX RDI FLOORREC-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RCX ASM-SINK ENC-TEST-RR  C-E next JCC,
   RAX RDI STACK-ABI:BASE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E next JCC,
   RAX STACK-ABI:PAGE-BYTES 1- >IMM32 ASM-SINK ENC-TEST-RI32  C-NE next JCC,
   RCX RSI ASM-SINK ENC-MOV-RR  RCX RAX ASM-SINK ENC-SUB-RR
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-ADD-RI32
   RCX STACK-ABI:PAGE-BYTES >IMM32 ASM-SINK ENC-CMP-RI32  C-B resume JCC,
   next X64CODE:LBL,  done JMP,
   resume X64CODE:LBL,
   RAX RDI FLOORREC-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-MR
   RET,
   done X64CODE:LBL, ;

\ Row 5: the three guarded VM stacks of the DATA at rdi, in crash.f's order.
: STACK-GUARDS, ( label label label -- ) {: dhit:label rhit:label lhit:label :}
   [: RAX RDI STACK-ABI:CAP-CELL MEM-OFF ASM-SINK ENC-ADD-RM ;]
   STACK-ABI:BASE-CELL dhit GUARD-CASE,
   [: RAX STACK-ABI:RETURN-BYTES >IMM32 ASM-SINK ENC-ADD-RI32 ;]
   STACK-ABI:RETURN-BASE-CELL rhit GUARD-CASE,
   [: RAX STACK-ABI:LOOP-BYTES >IMM32 ASM-SINK ENC-ADD-RI32 ;]
   STACK-ABI:LOOP-BASE-CELL lhit GUARD-CASE, ;

\ The dictionary base a stack record reads: the code region's when Habu code
\ faulted, 0 otherwise. The interrupted rbp stays in the ucontext.
: DICT-REG ( -- r64 ) RBP ;

\ A VM stack's record's entry at the label: Habu code faulted, so DICT-REG is
\ the code region's.
: HIT, ( label -- )
   X64CODE:LBL,  DICT-REG REGION-REG ASM-SINK ENC-MOV-RR ;

\ A stack's overflow record: `in` the word at the saved rip, read from the
\ records at DICT-REG, which the saved r14 counts; `at` the rip when DICT-REG
\ is 0 or no word holds it.
: STACK-RECORD, ( str -- ) {: t:str :}
   s" E-STACK-BOUNDS" t X64CRASH:FAULT-OPEN,
   X64ASM:RDI UC-REG UC-RIP X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64ASM:RSI DICT-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR
   X64ASM:RDX UC-REG ENGINE-GPR:X64-NDICT X64ASM:>R64 UC-GREG X64ASM:MEM-OFF X64CODE:ASM-SINK X64ASM:ENC-MOV-RM
   X64CRASH:FAULT-IN,
   FAULT-RECORD:CRS-HELP$ EXIT-STATUS:STACK-BOUNDS X64CRASH:FAULT-STOP, ;

\ rax = the code pc of row 2. It clobbers nothing else.
: CODE-PC, ( -- )
   X64CODE:LBL {: run:label :}
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-NE run JCC,
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-DEC
   run X64CODE:LBL, ;

\ The routine at the label: rcx = the disp32 of the mark at the return point
\ in rax when its seven bytes lie in the image's text or the code region's
\ code, 0 otherwise. It keeps rax and clobbers rdx.
: MARK, ( label -- ) {: at:label :}
   X64CODE:LBL X64CODE:LBL {: in:label none:label :}
   at X64CODE:LBL,
   RCX R64>N >R32 {: ecx:r32 :}
   RCX RAX ASM-SINK ENC-MOV-RR  RCX TEXT-REG ASM-SINK ENC-SUB-RR
   RDX FIXED-LAYOUT:DATA-VA IMM64,
   RDX RDX TEXT-SIZE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RDX MARK-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RCX RDX ASM-SINK ENC-CMP-RR  C-BE in JCC,
   RCX RAX ASM-SINK ENC-MOV-RR  RCX REGION-REG ASM-SINK ENC-SUB-RR
   RCX DICT-SIZE >IMM32 ASM-SINK ENC-SUB-RI32
   RCX REGION DICT-SIZE - MARK-BYTES - >IMM32 ASM-SINK ENC-CMP-RI32  C-A none JCC,
   in X64CODE:LBL,
   ecx RAX MEM-AT ASM-SINK ENC-MOV32-RM
   RCX $FFFFFF >IMM32 ASM-SINK ENC-AND-RI32
   RCX MARK-NOP >IMM32 ASM-SINK ENC-CMP-RI32  C-NE none JCC,
   ecx RAX 3 MEM-OFF ASM-SINK ENC-MOV32-RM
   RET,
   none X64CODE:LBL,  RCX ZERO-REG,  RET, ;

\ rax = the code pc, rsi = the address, rcx = 0 for a jump. A fetch's call
\ pushed its return point, the cell at the saved rsp; a #GP's, ff d0 at rip,
\ pushed none: the call's sp is the saved rsp, 8 above it for a fetch.
: OWNER-PC, ( label -- ) {: marks:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: call:label mark:label own:label done:label :}
   RDI UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RSI INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RDI RSI ASM-SINK ENC-CMP-RR  C-NE call JCC,
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   RDI RAX ASM-SINK ENC-MOV-RR  RDI ASM-SINK ENC-DEC
   RBP CELL IMM32,
   mark JMP,
   call X64CODE:LBL,
   RSI RSI ASM-SINK ENC-TEST-RR  C-NE own JCC,                    \ a #GP has no fault address
   RCX RDI MEM-AT ASM-SINK ENC-MOVZX-8-RM
   RCX $FF >IMM32 ASM-SINK ENC-CMP-RI32  C-NE own JCC,            \ ff takes a modrm byte
   RCX RDI 1 MEM-OFF ASM-SINK ENC-MOVZX-8-RM
   RCX $D0 >IMM32 ASM-SINK ENC-CMP-RI32  C-NE own JCC,
   RSI UC-REG RAX UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDI 2 MEM-OFF ASM-SINK ENC-LEA
   RBP ZERO-REG,
   mark X64CODE:LBL,
   marks CALL,
   RDX RCX ASM-SINK ENC-MOV-RR  RDX 16 >IMM8 ASM-SINK ENC-SHR-RI8
   RDX EXEC-MARK >IMM32 ASM-SINK ENC-CMP-RI32  C-NE own JCC,
   RCX $FFFF >IMM32 ASM-SINK ENC-AND-RI32  RCX RBP ASM-SINK ENC-ADD-RR
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX RCX 1 0 MEM-IDX ASM-SINK ENC-MOV-RM
   RAX ASM-SINK ENC-DEC
   RCX ZERO-REG,
   done JMP,
   own X64CODE:LBL,
   RAX RDI ASM-SINK ENC-MOV-RR
   RSI INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RCX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  RCX RSI ASM-SINK ENC-SUB-RR
   done X64CODE:LBL, ;

\ Row 6, rdi = DATA and rsp at the handler's entry: the mark, the record, then
\ the saved rax = the code and the saved rip = LFAULTREC, and a `ret` into the
\ restorer resumes the thread there. MARK,'s routine is at the label.
: FAULT-THROW, ( label -- ) {: marks:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: rw:label jump:label put:label :}
   s" a read or write faulted" {: rw-text:str :}
   s" a jump to an address holding no code" {: jump-text:str :}
   rw rw-text X64CODE:DATA-AFTER  jump jump-text X64CODE:DATA-AFTER
   RAX 1 IMM64,  RAX RDI FAULT-MARK-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   s" E-MEMORY-FAULT" s" " X64CRASH:FAULT-OPEN,
   marks OWNER-PC,  RAX ASM-SINK ENC-PUSH  RSI ASM-SINK ENC-PUSH
   RSI rw MOVABS,  RDX rw-text STR:LEN IMM32,
   RCX RCX ASM-SINK ENC-TEST-RR  C-NE put JCC,
   RSI jump MOVABS,  RDX jump-text STR:LEN IMM32,
   put X64CODE:LBL,  X64CRASH:FAULT-PUT,
   RSI ASM-SINK ENC-POP  s" address" RSI X64CRASH:FAULT-ADDRESS,
   RDI ASM-SINK ENC-POP
   RSI REGION-REG ASM-SINK ENC-MOV-RR
   RDX UC-REG ENGINE-GPR:X64-NDICT >R64 UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   X64CRASH:FAULT-IN,
   s" " X64CRASH:FAULT-KEEP,
   RAX EXIT-STATUS:MEMORY-FAULT IMM64,
   RAX UC-REG RAX UC-GREG MEM-OFF ASM-SINK ENC-MOV-MR
   RAX LFAULTREC @ >LABEL MOVABS,
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-MR
   RET,
   marks MARK, ;

\ Branch to the label when the saved rsp lies in the signal stack this thread
\ registered, as sigaltstack(NULL, old) answers it; a disabled one holds none.
\ The twin of crash.f C-CRASH-ONSTACK>R9, which says why not the ucontext's
\ flags. Only bit SS-DISABLE of the flags' cell is read, so the bytes past the
\ int are never looked at. rsp comes back where it was; it clobbers rax rcx rdx
\ rdi rsi r11.
: ON-SIGNAL-STACK, ( label -- ) {: hit:label :}
   X64CODE:LBL {: off:label :}
   RSP SS-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RDI ZERO-REG,  RSI RSP ASM-SINK ENC-MOV-RR  NR-SIGALTSTACK SYS,
   RAX RSP SS-FLAGS MEM-OFF ASM-SINK ENC-MOV-RM
   RCX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RCX RSP SS-SP MEM-OFF ASM-SINK ENC-SUB-RM
   RCX ASM-SINK ENC-DEC                                          \ rsp - 1 - ss_sp, unsigned
   RDX RSP SS-SIZE MEM-OFF ASM-SINK ENC-MOV-RM
   RSP SS-BYTES >IMM8 ASM-SINK ENC-ADD-RI8
   RAX SS-DISABLE >IMM32 ASM-SINK ENC-TEST-RI32  C-NE off JCC,
   RCX RDX ASM-SINK ENC-CMP-RR  C-B hit JCC,
   off X64CODE:LBL, ;

\ Rows 0 to 6 of the handler's list. The crash handler's own code is [at,
\ rest) and the signal handlers FAULT-STUBS, lays out run from at to the
\ instruction at last; only a fault that passes row 2 has the saved rbp read,
\ as its DATA.
: GUARDS, ( label label label label label -- )
   {: dump:label raise:label at:label rest:label last:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: other:label fault:label text:label region:label owned:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: dhit:label rhit:label lhit:label mhit:label throw:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL {: code:label kept:label marks:label :}
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RCX at MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B other JCC,
   RCX rest MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B raise JCC,
   other X64CODE:LBL,
   SIG-REG SIGSEGV >IMM8 ASM-SINK ENC-CMP-RI8  C-E fault JCC,
   SIG-REG SIGBUS >IMM8 ASM-SINK ENC-CMP-RI8  C-NE dump JCC,
   fault X64CODE:LBL,
   \ The machine stack by the saved rsp alone: it needs no DATA. A fetch is
   \ no stack's.
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-E code JCC,
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-SUB-RM
   RAX STACK-ABI:MACHINE-REACH >IMM32 ASM-SINK ENC-ADD-RI32       \ fault - rsp + reach
   RAX STACK-ABI:MACHINE-REACH 2 * >IMM32 ASM-SINK ENC-CMP-RI32  C-B mhit JCC,
   code X64CODE:LBL,
   dump ON-SIGNAL-STACK,
   RAX UC-REG RBP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-E dump JCC,
   CODE-PC,
   RCX at MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-B text JCC,
   RCX last MOVABS,  RAX RCX ASM-SINK ENC-CMP-RR  C-BE dump JCC,
   text X64CODE:LBL,
   RAX TEXT-REG ASM-SINK ENC-CMP-RR  C-B region JCC,
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   RCX RDI TEXT-SIZE-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RCX TEXT-REG ASM-SINK ENC-ADD-RR
   RAX RCX ASM-SINK ENC-CMP-RR  C-B owned JCC,
   region X64CODE:LBL,
   RCX REGION-REG DICT-SIZE MEM-OFF ASM-SINK ENC-LEA
   RAX RCX ASM-SINK ENC-CMP-RR  C-B dump JCC,
   RCX REGION-REG REGION MEM-OFF ASM-SINK ENC-LEA
   RAX RCX ASM-SINK ENC-CMP-RR  C-AE dump JCC,
   owned X64CODE:LBL,
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-CMP-RM  C-NE kept JCC,
   RAX UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX MEM-AT ASM-SINK ENC-MOV-RM
   marks CALL,  RCX 16 >IMM8 ASM-SINK ENC-SHR-RI8
   RCX FOREIGN-MARK >IMM32 ASM-SINK ENC-CMP-RI32  C-E dump JCC,
   kept X64CODE:LBL,
   RDI UC-REG RBP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RDI FAULT-MARK-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE dump JCC,
   RSI INFO-REG SI-ADDR MEM-OFF ASM-SINK ENC-MOV-RM
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RAX RSI ASM-SINK ENC-CMP-RR  C-E throw JCC,       \ a fetch is no stack's
   DATA-RECOVER,
   dhit rhit lhit STACK-GUARDS,
   throw X64CODE:LBL,
   marks FAULT-THROW,
   dhit HIT,  FAULT-RECORD:CRS-DATA$ STACK-RECORD,
   rhit HIT,  FAULT-RECORD:CRS-RET$ STACK-RECORD,
   lhit HIT,  FAULT-RECORD:CRS-LOOP$ STACK-RECORD,
   mhit X64CODE:LBL,  DICT-REG ZERO-REG,  FAULT-RECORD:CRS-MACHINE$ STACK-RECORD, ;

\ One code line: the cell at the saved rip plus `off`, in memory order, when
\ all eight of its bytes lie in the code region at REGION-REG; 0 otherwise.
: CODE-LINE, ( n label -- ) {: off:n hex:label :}
   X64CODE:LBL {: print:label :}
   RSI UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM
   RSI RSI off MEM-OFF ASM-SINK ENC-LEA
   RCX RSI ASM-SINK ENC-MOV-RR  RCX REGION-REG ASM-SINK ENC-SUB-RR
   RAX ZERO-REG,
   RCX REGION CELL - >IMM32 ASM-SINK ENC-CMP-RI32  C-A print JCC,
   RAX RSI MEM-AT ASM-SINK ENC-MOV-RM
   print X64CODE:LBL,
   hex MEMORY-ORDER PRINT, ;

\ The dump: HEAD$ from the label, the signal, the registers, rip and the three
\ code lines, then, from the raise label, the signal re-raised, returning
\ through the restorer label for the default action's frame.
: DUMP, ( label label label label -- ) {: head:label hex:label rest:label raise:label :}
   X64ASM:RDI STDERR IMM64,  X64ASM:RSI head X64CODE:MOVABS,  X64ASM:RDX HEAD$ STR:LEN IMM64,  NR-WRITE SYS,
   X64ASM:RAX SIG-REG X64CODE:ASM-SINK X64ASM:ENC-MOV-RR  hex VALUE-ORDER PRINT,
   16 0 ?do
      RAX UC-REG i >R64 UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM  hex VALUE-ORDER PRINT,
   loop
   RAX UC-REG UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  hex VALUE-ORDER PRINT,
   REGION-REG TEXT-REG REGION-FROM-TEXT MEM-OFF ASM-SINK ENC-LEA
   CELL negate hex CODE-LINE,  0 hex CODE-LINE,  CELL hex CODE-LINE,
   raise X64CODE:LBL,
   RDI SIG-REG ASM-SINK ENC-MOV-RR  R8 ZERO-REG,  0 R8 rest SIGACTION-RDI,
   NR-GETPID SYS,  RDI RAX ASM-SINK ENC-MOV-RR
   NR-GETTID SYS,  RSI RAX ASM-SINK ENC-MOV-RR
   RDX SIG-REG ASM-SINK ENC-MOV-RR  NR-TGKILL SYS,
   \ rsp is back at entry, at the restorer address the kernel pushed; the
   \ restorer's own `ret` would pop it, so rt_sigreturn finds its frame at
   \ rsp + 8.
   RSP CELL >IMM8 ASM-SINK ENC-ADD-RI8  NR-SIGRETURN SYS,
   \ Reached only if rt_sigreturn fails.
   RDI EXIT-STATUS:SYSTEM IMM64,  NR-EXIT-GROUP SYS, ;

\ The crash handler's printer, which the breakpoint handler calls too.
variable HEX-AT

\ Bind the handler at the first label, then the printer. The second label is
\ the restorer's, the third the last instruction of the handlers FAULT-STUBS,
\ lays out.
: CRASH-HANDLER, ( label label label -- ) {: at:label rest:label last:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
      {: dump:label raise:label hex:label head:label :}
   hex HEX-AT !
   at X64CODE:LBL,
   SIG-REG RDI ASM-SINK ENC-MOV-RR
   INFO-REG RSI ASM-SINK ENC-MOV-RR
   UC-REG RDX ASM-SINK ENC-MOV-RR
   TEXT-REG TEXT-BASE,
   REGION-REG TEXT-REG REGION-FROM-TEXT MEM-OFF ASM-SINK ENC-LEA
   dump raise at rest last GUARDS,
   dump X64CODE:LBL,
   head hex rest raise DUMP,
   hex HEX-LINE,
   head HEAD$ X64CODE:DATA-AFTER ;

\ The breakpoint handler, the twin of src/habu/habu2.f EMIT-TRAPH, entered on
\ SIGTRAP with rdi = the signal, rsi = the siginfo and rdx = the ucontext; int3
\ leaves the saved rip one past itself. A trap outside the code region, where
\ the saved rbp is not DATA, or at an address no BPTAB slot holds, is no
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

\ Bind the handler at the first label; the second is the crash handler's.
: BP-HANDLER, ( label label -- ) {: at:label crash:label :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: resume:label head:label lr:label stack:label watch:label :}
   at X64CODE:LBL,
   RAX RDX UC-RIP MEM-OFF ASM-SINK ENC-MOV-RM  RAX ASM-SINK ENC-DEC
   R8 TEXT-BASE,  R8 R8 REGION-FROM-TEXT MEM-OFF ASM-SINK ENC-LEA
   RCX RAX ASM-SINK ENC-MOV-RR  RCX R8 ASM-SINK ENC-SUB-RR
   RCX REGION >IMM32 ASM-SINK ENC-CMP-RI32  C-AE crash JCC,
   crash BP-SCAN,
   RAX R12 BP-HITS MEM-OFF ASM-SINK ENC-MOV-RM  RAX ASM-SINK ENC-INC
   RAX R12 BP-HITS MEM-OFF ASM-SINK ENC-MOV-MR
   RCX R12 BP-CTRL MEM-OFF ASM-SINK ENC-MOV-RM  RCX 1 >IMM8 ASM-SINK ENC-SHR-RI8
   RAX RCX ASM-SINK ENC-CMP-RR  C-BE resume JCC,      \ hits <= skip: silent
   head lr BP-PRINT-HIT,
   stack BP-PRINT-STACK,
   watch BP-PRINT-WATCH,
   resume X64CODE:LBL,
   BP-RESUME,
   X64CODE:RET,
   head BP-HEAD$ X64CODE:DATA-AFTER  lr BP-LR$ X64CODE:DATA-AFTER
   stack BP-STACK$ X64CODE:DATA-AFTER  watch BP-WATCH$ X64CODE:DATA-AFTER
   X64CODE:DATA-AFTER, ;

\ Install the handler at a label for crash.f's signals, each returning through
\ the restorer at the other, on the alternate stack SIGNAL-STACK, registered.
\ Unchecked, as crash.f's install is: a rejected install leaves that signal's
\ default action.
: INSTALL-CRASH, ( label label -- ) {: at:label rest:label :}
   SA-SIGINFO SA-ONSTACK or {: flags:n :}
   SIGILL flags at rest SIGACTION,
   SIGTRAP flags at rest SIGACTION,
   SIGBUS flags at rest SIGACTION,
   SIGFPE flags at rest SIGACTION,
   SIGSEGV flags at rest SIGACTION, ;

\ SIGTRAP repointed from the crash handler at the breakpoint handler at the
\ first label; an engine's only (a program has no breakpoints).
: TRAP, ( label label -- ) {: trap:label rest:label :}
   SIGTRAP SA-SIGINFO SA-ONSTACK or trap rest SIGACTION, ;

\ Bind the crash handler at crash, its restorer at rest and the signal stub at
\ stub, laid out together and ending at last, so GUARDS, tells them by one band.
: FAULT-STUBS, ( label label label label -- ) {: crash:label rest:label stub:label last:label :}
   crash rest last CRASH-HANDLER,
   rest RESTORER,
   stub last SIGNAL-STUB, ;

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
