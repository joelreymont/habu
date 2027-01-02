\ fault-frame.f - the linux-x86-64 facts the crash handler reads, package
\ X64BOOT: the kernel's struct sigaction and the words that install an action,
\ the ucontext's register slots, the siginfo's fault address, the signal
\ numbers, the kernel's stack_t and the signal-stack test, and the handler's
\ entry, its fault-kind and no-address tests, its resume, its death and where a
\ fault that is not Habu code's goes.
HB-TARGET-LINUX? HB-TARGET-X86-64? and ?TARGET
require src/core/exit-status.f
require src/core/cell.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/os/linux-x86-64/sys.f
require src/habu/boot-x64.f
require src/habu/prof-abi.f

package X64BOOT
using X64ASM
using X64CODE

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
: SIGACTION-MASK-RDI, ( n n r64 label -- ) {: flags:n mask:n handler:r64 rest:label :}
   RSP SA-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   handler RSP SA-HANDLER MEM-OFF ASM-SINK ENC-MOV-MR
   RAX flags SA-RESTORER or IMM64,  RAX RSP SA-FLAGS MEM-OFF ASM-SINK ENC-MOV-MR
   RAX rest MOVABS,  RAX RSP SA-RESTORER-AT MEM-OFF ASM-SINK ENC-MOV-MR
   RAX mask IMM64,  RAX RSP SA-MASK MEM-OFF ASM-SINK ENC-MOV-MR
   RSI RSP ASM-SINK ENC-MOV-RR  RDX ZERO-REG,
   R10 SIGSET-BYTES IMM64,
   NR-SIGACTION SYS,
   RSP RSP SA-BYTES MEM-OFF ASM-SINK ENC-LEA ;

: SIGACTION-RDI, ( n r64 label -- ) {: flags:n handler:r64 rest:label :}
   flags 0 handler rest SIGACTION-MASK-RDI, ;

: SIGACTION-AT, ( n n r64 label -- ) {: sig:n flags:n handler:r64 rest:label :}
   RDI sig IMM64,  flags handler rest SIGACTION-RDI, ;

\ The same for the handler at a label, through rax.
: SIGACTION, ( n n label label -- ) {: sig:n flags:n handler:label rest:label :}
   RAX handler MOVABS,
   sig flags RAX rest SIGACTION-AT, ;

\ SIGACTION, for a crash or trap handler: the profiler's SIGALRM stays blocked
\ while it runs, so a tick lands where the thread resumes.
: SIGACTION-TICK-HELD, ( n n label label -- ) {: sig:n flags:n handler:label rest:label :}
   RAX handler MOVABS,  RDI sig IMM64,
   flags  1 PROF-ABI:SIGALRM 1- lshift  RAX rest SIGACTION-MASK-RDI, ;

$08000000 constant SA-ONSTACK

\ The kernel's stack_t, which sigaltstack reads and writes: the base, the int
\ flags, the size; and the flag that ends a registration.
0 constant SS-SP
8 constant SS-FLAGS
16 constant SS-SIZE
24 constant SS-BYTES
2 constant SS-DISABLE

private

4 constant SIGILL
5 constant SIGTRAP
7 constant SIGBUS
8 constant SIGFPE
11 constant SIGSEGV
$10 constant SI-ADDR                    \ siginfo_t._sifields._sigfault.si_addr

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

\ When gettimeofday cannot write the 16 bytes below the saved rsp, move r8 past
\ its entry's record opening and branch to the label. It clobbers rax rcx rdi
\ rsi r11.
: NO-ROOM, ( label -- ) {: at:label :}
   X64CODE:LBL {: room:label :}
   RDI UC-REG RSP UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RDI 16 >IMM8 ASM-SINK ENC-SUB-RI8
   RSI ZERO-REG,
   NR-GETTIMEOFDAY SYS,
   C-AE room JCC,
   R8 ENTRY-OPEN-BYTES >IMM8 ASM-SINK ENC-ADD-RI8  at JMP,
   room X64CODE:LBL, ;

\ The kernel enters the crash handler with rdi = the signal, rsi = the siginfo
\ and rdx = the ucontext; the handler keeps them in its own registers.
: FAULT-ENTRY, ( -- )
   SIG-REG RDI ASM-SINK ENC-MOV-RR
   INFO-REG RSI ASM-SINK ENC-MOV-RR
   UC-REG RDX ASM-SINK ENC-MOV-RR ;

\ Branch to `fault` for a memory fault, SIGSEGV or SIGBUS, and to `other` for
\ any other signal.
: FAULT-KIND, ( label label -- ) {: other:label fault:label :}
   SIG-REG SIGSEGV >IMM8 ASM-SINK ENC-CMP-RI8  C-E fault JCC,
   SIG-REG SIGBUS >IMM8 ASM-SINK ENC-CMP-RI8  C-NE other JCC, ;

\ Branch to the label when rsi, the siginfo's fault address, holds one: a #GP
\ has none, and its si_addr is 0.
: HAS-ADDRESS, ( label -- ) {: own:label :}
   RSI RSI ASM-SINK ENC-TEST-RR  C-NE own JCC, ;

\ Resume the thread from the ucontext as the handler left it: the handler's
\ `ret` enters the restorer, rt_sigreturn.
: FAULT-RESUME, ( -- ) RET, ;

17 constant DODUMP           \ MADV_DODUMP, include/uapi/asm-generic/mman-common.h

\ A core takes in the code compiled so far, as crash.f C-CRASH-KEEP-CODE says.
\ madvise is syscall 28. It clobbers rax rcx rdx rdi rsi r11.
: KEEP-CODE, ( -- )
   X64CODE:LBL {: none:label :}
   RSI UC-REG ENGINE-GPR:X64-CP >R64 UC-GREG MEM-OFF ASM-SINK ENC-MOV-RM
   RDI FIXED-LAYOUT:DATA-VA IMM64,
   RSI RDI END-CELL MEM-OFF ASM-SINK ENC-CMP-RM  C-AE none JCC,
   RDI RDI START-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   RSI RDI ASM-SINK ENC-SUB-RR  C-B none JCC,
   RDX DODUMP IMM64,  28 SYS,
   none X64CODE:LBL, ;

\ Die by the signal itself, as crash.f C-CRASH-RERAISE does: SIG_DFL for it,
\ tgkill to this thread, where it stays pending while its handler runs, and
\ rt_sigreturn, which restores the interrupted context and mask, so it is
\ delivered at the faulting rip. The label is the restorer's.
: FAULT-DIE, ( label -- ) {: rest:label :}
   RDI SIG-REG ASM-SINK ENC-MOV-RR  R8 ZERO-REG,  0 R8 rest SIGACTION-RDI,
   NR-GETPID SYS,  RDI RAX ASM-SINK ENC-MOV-RR
   NR-GETTID SYS,  RSI RAX ASM-SINK ENC-MOV-RR
   RDX SIG-REG ASM-SINK ENC-MOV-RR  NR-TGKILL SYS,
   \ rsp is back at entry, at the restorer address the kernel pushed; the
   \ restorer's own `ret` would pop it, so rt_sigreturn finds its frame at
   \ rsp + 8.
   RSP CELL >IMM8 ASM-SINK ENC-ADD-RI8  NR-SIGRETURN SYS,
   \ Reached only if rt_sigreturn fails.
   RDI EXIT-STATUS:SYSTEM IMM64,  OS-EXIT, ;

\ A signal that is not a memory fault, a fault not Habu code's, or one while a
\ fault is delivered, takes the dump.
: NOT-OURS ( label label -- label ) drop ;

;using
;using
;package
