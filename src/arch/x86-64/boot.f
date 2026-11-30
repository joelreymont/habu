\ Startup for the current linker's DATA runs and record image.
require src/core/exit-status.f
require src/habu/layout.f
require src/os/linux/layout.f
require src/habu/boot-x64.f
require src/habu/crash-x64.f
require src/os/linux-x86-64/sys.f
require src/arch/x86-64/icode.f
require src/arch/x86-64/asm.f

package X64BOOT
private
using X64ASM
using X64CODE

\ Store each cell run [off][n][n cells] in [r8, rsi) at DATA-VA + off, rdi the
\ target and rcx the cells left.
: STORE-RUNS, ( -- )
   LBL LBL LBL {: more:label each:label done:label :}
   more LBL,
   R8 RSI ASM-SINK ENC-CMP-RR C-AE done JCC,
   RDI R8 MEM-AT ASM-SINK ENC-MOV-RM
   RCX R8 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX LINUX-LAYOUT:DATA-VA VA>N IMM,
   RDI RAX ASM-SINK ENC-ADD-RR
   R8 16 >IMM8 ASM-SINK ENC-ADD-RI8
   each LBL,
   RCX RCX ASM-SINK ENC-TEST-RR C-E more JCC,
   RAX R8 MEM-AT ASM-SINK ENC-MOV-RM
   RAX RDI MEM-AT ASM-SINK ENC-MOV-MR
   R8 8 >IMM8 ASM-SINK ENC-ADD-RI8
   RDI 8 >IMM8 ASM-SINK ENC-ADD-RI8
   RCX ASM-SINK ENC-DEC
   each JMP,
   done LBL, ;

\ The table [first, last) ends in the record [from][to] that names the cell
\ runs as offsets from CARRIER-VA, which are stored first, since a move takes
\ their pages away. Then each page run [off][bytes] in [r9, last - 16) moves
\ from the carrier, rdi at its bytes, to DATA-VA + off; the syscall keeps rdi,
\ rsi and r9. A failed move dies.
: MOVE-RUNS, ( label label -- )
   {: first:label last:label :}
   LBL LBL LBL {: more:label bad:label done:label :}
   R9 last MOVABS,
   R8 R9 -16 MEM-OFF ASM-SINK ENC-MOV-RM
   RSI R9 -8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX LINUX-LAYOUT:CARRIER-VA VA>N IMM,
   R8 RAX ASM-SINK ENC-ADD-RR
   RSI RAX ASM-SINK ENC-ADD-RR
   STORE-RUNS,
   RDI LINUX-LAYOUT:CARRIER-VA VA>N IMM,
   R9 first MOVABS,
   more LBL,
   RAX last MOVABS,
   RAX 16 >IMM8 ASM-SINK ENC-SUB-RI8
   R9 RAX ASM-SINK ENC-CMP-RR C-AE done JCC,
   R8 R9 MEM-AT ASM-SINK ENC-MOV-RM
   RSI R9 8 MEM-OFF ASM-SINK ENC-MOV-RM
   RAX LINUX-LAYOUT:DATA-VA VA>N IMM,
   R8 RAX ASM-SINK ENC-ADD-RR
   RDX RSI ASM-SINK ENC-MOV-RR
   R10 MREMAP-MOVE-FIXED IMM,
   NR-MREMAP SYS,
   RAX R8 ASM-SINK ENC-CMP-RR C-NE bad JCC,
   RDI RSI ASM-SINK ENC-ADD-RR
   R9 16 >IMM8 ASM-SINK ENC-ADD-RI8
   more JMP,
   bad LBL,
   s" hb: moving the image's data into the fixed data region failed; mremap answered:"
   EXIT-STATUS:SYSTEM RAX X64CRASH:DIE-LINE-VALUE,
   done LBL, ;

: COPY-RECORDS, ( label label -- )
   {: first:label last:label :}
   LBL LBL {: more:label done:label :}
   R8 first MOVABS, R9 last MOVABS,
   R10 DBASE-REG ASM-SINK ENC-MOV-RR  R10 DELTA-REG ASM-SINK ENC-ADD-RR
   more LBL,
   R8 R9 ASM-SINK ENC-CMP-RR C-AE done JCC,
   DREC 0 ?do
      RAX R8 i MEM-OFF ASM-SINK ENC-MOV-RM
      RAX R10 i MEM-OFF ASM-SINK ENC-MOV-MR
   CELL +loop
   R8 DREC >IMM8 ASM-SINK ENC-ADD-RI8
   R10 DREC >IMM8 ASM-SINK ENC-ADD-RI8
   ENGINE-GPR:X64-NDICT >R64 ASM-SINK ENC-INC
   more JMP,
   done LBL, ;

public

\ Both images use fixed ELF addresses. The linker has already relocated
\ their code cells. The returned entry is bound after the kernel is emitted.
: LINK-START, ( bool label label label label -- label label )
   {: engine:bool image:label end:label records:label records-end:label :}
   LBL LBL LBL LBL LBL {: go:label crash:label rest:label stub:label trap:label :}
   OPEN,  engine if CODE-REGION, then  DATA-REGION,
   image end MOVE-RUNS,
   engine if records records-end COPY-RECORDS, then
   RAX LINUX-LAYOUT:DATA-VA VA>N IMM,
   false DATA-INIT,  engine 0= if NO-CODE-REGION, then  ALIAS-DELTA,
   crash rest stub engine SETTLE,
   engine if TRAMPOLINES, trap rest TRAP, then
   go JMP,
   crash rest stub engine STUBS,
   engine if trap crash BP-HANDLER, then
   go stub ;

;using
;using
;package
