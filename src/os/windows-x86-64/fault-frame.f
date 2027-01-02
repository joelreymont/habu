\ fault-frame.f - the windows-x86-64 facts the crash handler reads, package
\ X64BOOT: the exception codes it answers, the EXCEPTION_RECORD's fault kind
\ and address, the CONTEXT's register slots, and the vectored handler's entry,
\ its fault-kind and no-address tests, its resume, its death and where a fault
\ that is not Habu code's goes.
\
\ The crash handler is a vectored exception handler: Windows calls it on the
\ faulting thread's own stack with rcx = EXCEPTION_POINTERS, and resumes the
\ thread from the CONTEXT when it answers EXCEPTION_CONTINUE_EXECUTION (-1), or
\ passes the exception on to the next handler when it answers
\ EXCEPTION_CONTINUE_SEARCH (0). An exception no handler takes ends the process
\ with its code.
HB-TARGET-WINDOWS? HB-TARGET-X86-64? and ?TARGET
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
require src/os/windows-x86-64/sys.f
require src/habu/boot-x64.f

package X64BOOT
using X64ASM
using X64CODE

\ The memory faults' codes; ExceptionInformation[0], the access kind (0 read,
\ 1 write, 8 DEP), and [1], the faulting address, as EXCEPTION_RECORD offsets.
$C0000005 constant ACCESS-VIOLATION
$C0000006 constant IN-PAGE-ERROR
$C00000FD constant STACK-OVERFLOW
32 constant FAULT-KIND-AT
40 constant FAULT-ADDRESS-AT
FAULT-ADDRESS-AT constant SI-ADDR

\ The CONTEXT's Rax..R15 lie in register-number order from UC-GREGS, Rip after
\ them; Windows resumes from the slots when the handler answers -1.
$78 constant UC-GREGS
UC-GREGS 16 CELL * + constant UC-RIP
: UC-GREG ( r64 -- n ) R64>N CELL * UC-GREGS + ;

\ A vectored handler runs on the faulting stack: no signal stack to test.
: ON-SIGNAL-STACK, ( label -- ) drop ;

\ A vectored handler runs below the saved rsp, so the 16 bytes there are mapped.
: NO-ROOM, ( label -- ) drop ;

\ The Win64 callee-saved registers the handler uses; WIN-CALL, aligns rsp for
\ each call the rows make.
: FRAME-PUSH, ( -- )
   RBX ASM-SINK ENC-PUSH  RBP ASM-SINK ENC-PUSH
   RSI ASM-SINK ENC-PUSH  RDI ASM-SINK ENC-PUSH
   R12 ASM-SINK ENC-PUSH  R13 ASM-SINK ENC-PUSH
   R14 ASM-SINK ENC-PUSH  R15 ASM-SINK ENC-PUSH ;

: FRAME-POP, ( -- )
   R15 ASM-SINK ENC-POP  R14 ASM-SINK ENC-POP
   R13 ASM-SINK ENC-POP  R12 ASM-SINK ENC-POP
   RDI ASM-SINK ENC-POP  RSI ASM-SINK ENC-POP
   RBP ASM-SINK ENC-POP  RBX ASM-SINK ENC-POP ;

\ rcx = EXCEPTION_POINTERS: the EXCEPTION_RECORD, then the CONTEXT. The
\ exception code is a DWORD, zero-extended.
: FAULT-ENTRY, ( -- )
   FRAME-PUSH,
   INFO-REG RCX MEM-AT ASM-SINK ENC-MOV-RM
   UC-REG RCX CELL MEM-OFF ASM-SINK ENC-MOV-RM
   SIG-REG R64>N >R32 INFO-REG MEM-AT ASM-SINK ENC-MOV32-RM ;

\ Branch to `fault` for a memory fault and to `other` for any other exception.
\ It clobbers rax.
: FAULT-KIND, ( label label -- ) {: other:label fault:label :}
   RAX ACCESS-VIOLATION IMM64,  SIG-REG RAX ASM-SINK ENC-CMP-RR  C-E fault JCC,
   RAX IN-PAGE-ERROR IMM64,  SIG-REG RAX ASM-SINK ENC-CMP-RR  C-E fault JCC,
   RAX STACK-OVERFLOW IMM64,  SIG-REG RAX ASM-SINK ENC-CMP-RR  C-NE other JCC, ;

\ Branch to the label when rsi, ExceptionInformation[1], holds an address: a
\ #GP has none, and Windows gives it -1.
: HAS-ADDRESS, ( label -- ) {: own:label :}
   RSI -1 >IMM8 ASM-SINK ENC-CMP-RI8  C-NE own JCC, ;

: FAULT-RESUME, ( -- )
   FRAME-POP,  RAX -1 IMM64,  RET, ;

\ What a dump of a Windows process holds is its writer's choice.
: KEEP-CODE, ( -- ) ;

\ Pass the exception on: the process ends with its code unless a later
\ handler takes it. No restorer: the label is unused.
: FAULT-DIE, ( label -- )
   drop  FRAME-POP,  RAX ZERO-REG,  RET, ;

\ An exception that is not a memory fault, a fault not Habu code's, or one while
\ a fault is delivered, is passed on, so a DLL's own handler gets its own faults.
: NOT-OURS ( label label -- label ) nip ;

;using
;using
;package
