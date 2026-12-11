\ rt.f - X64RT, x86-64 runtime emitters appending to X64CODE's ASM-SINK: twins
\ of src/habu/rt.f G-PUSH, G-POP, G-OUT, G-PRINT9, G-PRINTU9 and G-EMITC, and
\ habu1.f SYS-PUSH. Moves
\ take x86-64 register numbers, as the seam files
\ proc-watch.f and proc-control.f name them. On a Linux target the seam loads
\ globally here, so a file loading it into a private wordlist
\ (test/x86-64-peer-harness.f) follows.

require src/lib/vector.f
require src/lib/string.f
require src/core/cell.f
require src/core/engine-error.f
require src/habu/layout.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/icode.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/sys.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/sys.f
[then]

package X64RT
using X64ASM
using X64CODE

: DSP ( -- r64 )  ENGINE-GPR:X64-DSTACK >R64 ;
: DATA-REG ( -- r64 )  ENGINE-GPR:X64-RBASE >R64 ;
: FRAME-REG ( -- r64 )  ENGINE-GPR:X64-FRAME >R64 ;

: PUT-BYTE, ( r64 -- ) {: r:r64 :}
   RSI ASM-SINK ENC-DEC
   r R64>N >R8 RSI MEM-AT ASM-SINK ENC-MOV8-MR ;

\ The printers' frame: 32 bytes of machine stack, written downward from its
\ top, which holds any cell's digits with its sign and the newline.
32 constant PRINT-BYTES

public

\ The stack pointer stands just past the top cell and the stack grows upward,
\ as XDS does on ARM64: a push stores at the pointer and then advances it, a
\ pop retreats it and then loads. x86-64 has no write-back addressing, so each
\ is two instructions where ARM64's is one.
: G-PUSH ( n -- ) {: r:n :}
   r >R64  DSP MEM-AT  ASM-SINK ENC-MOV-MR
   DSP  CELL >IMM8  ASM-SINK ENC-ADD-RI8 ;

: G-POP ( n -- ) {: r:n :}
   DSP  CELL >IMM8  ASM-SINK ENC-SUB-RI8
   r >R64  DSP MEM-AT  ASM-SINK ENC-MOV-RM ;

\ A frame record is the caller's rbp then the return address, rbp pointing at
\ it. Opened where
\ [rsp] is the return address, at a primitive's entry, it moves rsp down a cell.
: RECORD-OPEN, ( -- )
   FRAME-REG ASM-SINK ENC-PUSH  FRAME-REG RSP ASM-SINK ENC-MOV-RR ;

: RECORD-CLOSE, ( -- )  FRAME-REG ASM-SINK ENC-POP ;

\ The label of the output routine (GENIO-OUT), the twin of habu2.f's LGENIOOUT;
\ X64KERNEL:HELPERS, makes it and emits the routine (src/habu/kernel-x64.f).
\ Entered with rdi the OUT-CELL handle, rsi the span and rdx its length.
variable LGENIOOUT

\ Write the whole span rsi, rdx to the current output device or throw: the twin
\ of G-OUT. It clobbers rax rcx rdx rsi rdi r8-r11 and no VM register, since a
\ device's write is a compiled xt.
: G-OUT ( -- )
   RDI DATA-REG GENIO-ABI:OUT-CELL MEM-OFF ASM-SINK ENC-MOV-RM
   LGENIOOUT @ >LABEL CALL, ;

\ Write rax's unsigned decimal digits downward from rsi, leaving rsi at the
\ first. Zero writes "0": the loop divides once before its test. It clobbers
\ rax rcx rdx.
: DIGITS, ( -- )
   LBL {: loop:label :}
   RCX 10 IMM32,
   loop LBL,
   RDX ZERO-REG,  RCX ASM-SINK ENC-DIV
   RDX [char] 0 >IMM8 ASM-SINK ENC-ADD-RI8  RDX PUT-BYTE,
   RAX RAX ASM-SINK ENC-TEST-RR  C-NE loop JCC, ;

private

\ Open the printers' frame with rsi at its top and the newline below it.
: PRINT-OPEN, ( -- )
   RSP PRINT-BYTES >IMM8 ASM-SINK ENC-SUB-RI8
   RSI RSP PRINT-BYTES MEM-OFF ASM-SINK ENC-LEA
   RCX STR:LF IMM32,  RCX PUT-BYTE, ;

\ Write the frame from rsi to its top and close it.
: PRINT-CLOSE, ( -- )
   RDX RSP PRINT-BYTES MEM-OFF ASM-SINK ENC-LEA
   RDX RSI ASM-SINK ENC-SUB-RR
   G-OUT
   RSP PRINT-BYTES >IMM8 ASM-SINK ENC-ADD-RI8 ;

public

\ Print rax as signed decimal and a newline: the twin of G-PRINT9. THE DIGIT
\ LOOP DIVIDES UNSIGNED, so MIN-N, whose negation is MIN-N again, reads as
\ its magnitude 2^63. It clobbers rax rcx rdx rsi rdi r8-r11.
: G-PRINT9 ( -- )
   LBL LBL {: pos:label done:label :}
   PRINT-OPEN,
   R8 ZERO-REG,
   RAX RAX ASM-SINK ENC-TEST-RR  C-GE pos JCC,
   R8 1 IMM32,  RAX ASM-SINK ENC-NEG
   pos LBL,
   DIGITS,
   R8 R8 ASM-SINK ENC-TEST-RR  C-E done JCC,
   RCX [char] - IMM32,  RCX PUT-BYTE,
   done LBL,
   PRINT-CLOSE, ;

\ Print rax as unsigned decimal and a newline: the twin of G-PRINTU9.
: G-PRINTU9 ( -- )
   PRINT-OPEN,  DIGITS,  PRINT-CLOSE, ;

\ Write the byte in al to the output device: the twin of G-EMITC. The byte
\ goes to the machine stack first, because a device takes a span.
: G-EMITC ( -- )
   RSP CELL 2 * >IMM8 ASM-SINK ENC-SUB-RI8
   0 >R8 RSP MEM-AT ASM-SINK ENC-MOV8-MR
   RSI RSP ASM-SINK ENC-MOV-RR  RDX 1 IMM32,
   G-OUT
   RSP CELL 2 * >IMM8 ASM-SINK ENC-ADD-RI8 ;

\ Push rax, or -1 when the carry is set: the twin of habu1.f SYS-PUSH, which
\ pushes x0 or -1. It follows src/os/linux-x86-64/sys.f SYS,, which leaves CF
\ set on error. A mov leaves the flags alone, so the -1 is staged in rcx after
\ the compare and selected without a branch; rcx is free, since `syscall`
\ clobbers it.
: SYS-PUSH ( -- )
   RCX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   C-B RAX RCX ASM-SINK ENC-CMOVCC
   0 G-PUSH ;

\ Only filesystem calls update the running task's cause. SYS, leaves CF set for
\ Linux's negative errno; the pushed result is still -1 on error.
: FS-SYS-PUSH ( -- )
   LBL LBL {: failed:label done:label :}
   C-B failed JCC,
   RCX ZERO-REG,  done JMP,
   failed LBL,
   RCX RAX ASM-SINK ENC-MOV-RR
   RCX ASM-SINK ENC-NEG
   RAX -1 >IMM32 ASM-SINK ENC-MOV-RI32
   done LBL,
   RCX DATA-REG FS-ABI:ERRNO-OFF MEM-OFF ASM-SINK ENC-MOV-MR
   0 G-PUSH ;

;using
;using
;package
