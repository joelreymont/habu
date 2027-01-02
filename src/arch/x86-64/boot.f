\ Startup for the current linker's DATA runs and record image, LINK-START,. It
\ emits `_start` up to its first run-time state, then jumps to the entry label
\ it returns; HANDLERS, emits the fault handlers after the kernel. Whatever
\ moves rsp before DATA-INIT, gives it back: the Linux seam's ARGS, reads the
\ process's initial stack.
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/boot-cells.f
require src/habu/wl.f
require src/habu/stack-abi.f
require src/habu/address-cells.f
require src/habu/primitive-registry.f
require src/os/fixed-layout.f
require src/habu/boot-x64.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/boot.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/boot.f
[then]
require src/habu/crash-x64.f
HB-TARGET-LINUX? [if]
   require src/os/linux-x86-64/sys.f
[then]
HB-TARGET-WINDOWS? [if]
   require src/os/windows-x86-64/sys.f
[then]
require src/arch/x86-64/icode.f
require src/arch/x86-64/asm.f

package X64BOOT
private
using X64ASM
using X64CODE
EXPORT BOOT:OCC-AT

\ The twin of EM-DATA-INIT: publish the text base, then r13 becomes DATA; then
\ the global and package wid cells, the data stack's extent and the argument
\ vector.
: DATA-INIT, ( -- )
   RBASE-REG RAX RBASE-CELL MEM-OFF ASM-SINK ENC-MOV-MR
   RBASE-REG RAX ASM-SINK ENC-MOV-RR
   \ Every entry passes here.
   TEXT-SIZE,
   \ A saved image carries DATA, but no process owns its old mutex or index.
   RAX ZERO-REG,
   RAX ADDRESS-CELLS:LOCK-CELL CELL!
   RAX ADDRESS-CELLS:INDEX-CELL CELL!
   \ The lookups' wids, 0 and WL:NAMESPACE at every boot.
   RAX BOOT:GLOBAL-WL-CELL CELL!
   RAX WL:NAMESPACE IMM64,  RAX BOOT:NAMESPACE-WL-CELL CELL!
   DSTACK-REG STACK-ABI:BASE-CELL CELL!
   RAX STACK-ABI:BOOT-BYTES IMM64,  RAX STACK-ABI:CAP-CELL CELL!
   ARGS,
   \ Every process starts with no definition open, whatever DATA carried.
   RAX ZERO-REG,
   RAX NCOMP-DISPATCH:COMP-LATCH-CELL CELL! ;

\ The twin of EM-FRAME-STACKS: the return and DO/LOOP frame stacks, published
\ in their DATA cells.
: FRAME-STACKS, ( -- )
   STACK-ABI:RETURN-BYTES RAX STACK-BAD @ >LABEL MAP-STACK,
   RAX STACK-ABI:RETURN-BASE-CELL CELL!
   STACK-ABI:LOOP-BYTES RAX STACK-BAD @ >LABEL MAP-STACK,
   RAX STACK-ABI:LOOP-BASE-CELL CELL!
   RAX LOOPSP-CELL CELL! ;

: OPEN, ( -- )
   X64CODE:LBL TEXT0 !  TEXT0 @ >LABEL X64CODE:LBL,
   X64CODE:LBL STACK-BAD !  X64CODE:LBL REGION-BAD !  X64CODE:LBL DATA-BAD !
   X64CRASH:LABELS
   X64CODE:LBL LFAULTREC !  X64CODE:LBL LSWITCH !  X64CODE:LBL LSWITCHED !
   HEAP-TRIM,
   RBASE-REG TEXT-BASE,
   STACK-ABI:BOOT-BYTES DSTACK-REG STACK-BAD @ >LABEL MAP-STACK, ;

\ An engine's occurrence numbers (layout.f DEF-OCC), which no stripped program
\ reads, at their place in the dictionary's range. The records already counted,
\ [0,NDICT), take the first numbers in order, as ARM64's EM-DEF-OCC LINIT issues
\ them: slot i+1 holds i+1, and the first cell, the last number issued, holds
\ NDICT. Without them a linked record has no selectable occurrence. Clobbers
\ rax, rcx, rsi, rdi and r11.
: OCC-FILL, ( -- )
   X64CODE:LBL X64CODE:LBL {: issue:label issued:label :}
   RDI FIXED-LAYOUT:DATA-VA FIXED-LAYOUT:DATA-SIZE OCC-AT + IMM64,
   RSI ZERO-REG,  RSI RSI ENGINE-GPR:X64-NDICT >R64 CELL CELL MEM-IDX ASM-SINK ENC-LEA
   DATA-COMMIT,
   RDI DEF-OCC:PTR-CELL CELL!
   RCX ZERO-REG,
   issue X64CODE:LBL,
      RCX ENGINE-GPR:X64-NDICT >R64 ASM-SINK ENC-CMP-RR  C-AE issued JCC,
      RCX ASM-SINK ENC-INC
      RCX RDI RCX CELL 0 MEM-IDX ASM-SINK ENC-MOV-MR
      issue JMP,
   issued X64CODE:LBL,
   RCX RDI MEM-AT ASM-SINK ENC-MOV-MR ;

: SETTLE, ( label label label bool -- ) {: crash:label rest:label stub:label engine:bool :}
   SIGNAL-STACK,                 \ once Linux's ARGS, has read rsp
   engine if OCC-FILL, then
   stub PUBLISH-STUB,
   FRAME-STACKS,
   crash rest INSTALL-CRASH, ;

\ Places the label where a boot failure's die line starts, a record of its own
\ up to the end label the caller places: the boot jumps there and it opens no
\ frame record.
: BAD-LINE, ( str label label -- ) {: name:str start:label end:label :}
   name start LABEL>N end LABEL>N ENGINE-PRIMS:HELPER-REGISTER
   start X64CODE:LBL, ;

\ The fault record and the boot's failure lines, then the seam's fault stubs,
\ after the routines Habu code calls.
: STUBS, ( label label label bool -- )
   {: crash:label rest:label stub:label engine:bool :}
   \ Made before the fault record's labels: the kernel object numbers them in
   \ the order they are made.
   X64CODE:LBL {: last:label :}
   X64CRASH:EMIT-FAULT-RECORD
   X64CODE:LBL X64CODE:LBL X64CODE:LBL
   {: stack-end:label data-end:label region-end:label :}
   s" (STACK-BAD)" STACK-BAD @ >LABEL stack-end BAD-LINE,
   STACK-BAD$ EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
   stack-end X64CODE:LBL,
   s" (DATA-BAD)" DATA-BAD @ >LABEL data-end BAD-LINE,
   X64ASM:RSI FIXED-LAYOUT:DATA-SIZE IMM64,
   DATA-BAD$ EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
   data-end X64CODE:LBL,
   engine if
      s" (REGION-BAD)" REGION-BAD @ >LABEL region-end BAD-LINE,
      X64ASM:RSI REGION IMM64,
      REGION-BAD$ EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
      region-end X64CODE:LBL,
   then
   crash rest stub last FAULT-STUBS,
   X64CODE:DATA-AFTER, ;

\ The record image [first, last) to the dictionary's range, r14 counting its
\ records.
: COPY-RECORDS, ( label label -- )
   {: first:label last:label :}
   LBL LBL {: more:label done:label :}
   RDI FIXED-LAYOUT:DATA-VA FIXED-LAYOUT:DATA-SIZE DICT-AT + IMM64,
   RSI last MOVABS,  R8 first MOVABS,  RSI R8 ASM-SINK ENC-SUB-RR
   DATA-COMMIT,
   R8 first MOVABS, R9 last MOVABS,
   R10 RDI ASM-SINK ENC-MOV-RR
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
\ their code cells. It returns HANDLERS,'s crash, rest and trap, the entry,
\ bound after the kernel is emitted, and the stub.
: LINK-START, ( bool label label label label -- label label label label label )
   {: engine:bool image:label end:label records:label records-end:label :}
   LBL LBL LBL LBL LBL {: go:label crash:label rest:label stub:label trap:label :}
   OPEN,  engine if CODE-REGION, then  DATA-REGION,
   image end DATA-FILL,
   engine if records records-end COPY-RECORDS, then
   RAX FIXED-LAYOUT:DATA-VA IMM64,
   DATA-INIT,  engine if REGION-DBASE, else NO-CODE-REGION, then  ALIAS-DELTA,
   crash rest stub engine SETTLE,
   engine if TRAMPOLINES, trap rest TRAP, then
   go JMP,
   crash rest trap go stub ;

\ After the kernel, where its cut drops what of them an image never reaches.
: HANDLERS, ( label label label label bool -- )
   {: crash:label rest:label stub:label trap:label engine:bool :}
   crash rest stub engine STUBS,
   engine if trap crash BP-HANDLER, then ;

;using
;using
;package
