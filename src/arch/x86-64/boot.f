\ Startup for the current linker's DATA runs and record image, and START,, the
\ test harnesses' boot. Each emits `_start` up to its first run-time state and
\ falls through into whatever the stream emits next. It is straight-line code
\ that never calls or pushes, and whatever moves rsp before DATA-INIT, gives it
\ back: the seam's ARGS, reads the process's initial stack.
require src/core/exit-status.f
require src/habu/layout.f
require src/habu/boot-cells.f
require src/habu/wl.f
require src/habu/stack-abi.f
require src/habu/address-cells.f
require src/os/linux/layout.f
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

\ The twin of EM-DATA-INIT: publish the text base, then rbp becomes DATA; then
\ the global and package wid cells, the data stack's extent, the argument
\ vector and the heap floor with the DP that starts at it.
: DATA-INIT, ( bool -- ) {: heap:bool :}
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
   heap if
      RAX DATA-START IMM64,  RAX BOOT:HEAP-START-CELL CELL!
      RAX RBASE-REG DATA-START MEM-OFF ASM-SINK ENC-LEA  RAX DP-CELL CELL!
   then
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
   X64CODE:LBL STACK-BAD !  X64CODE:LBL REGION-BAD !  X64CODE:LBL DATA-BAD !  X64CODE:LBL OCC-BAD !
   X64CRASH:LABELS
   X64CODE:LBL LFAULTREC !
   RBASE-REG TEXT-BASE,
   STACK-ABI:BOOT-BYTES DSTACK-REG STACK-BAD @ >LABEL MAP-STACK, ;

: SETTLE, ( label label label bool -- ) {: crash:label rest:label stub:label engine:bool :}
   SIGNAL-STACK,                 \ once DATA-INIT, has read argc and argv off rsp
   engine if OCC-INIT, then
   stub PUBLISH-STUB,
   FRAME-STACKS,
   crash rest INSTALL-CRASH, ;

\ The fault record and the boot's failure lines, then the seam's fault stubs,
\ after the routines Habu code calls.
: STUBS, ( label label label bool -- )
   {: crash:label rest:label stub:label engine:bool :}
   \ Made before the fault record's labels: the kernel object numbers them in
   \ the order they are made.
   X64CODE:LBL {: last:label :}
   X64CRASH:EMIT-FAULT-RECORD
   STACK-BAD @ >LABEL X64CODE:LBL,
   s" hb: mapping a guarded VM stack failed; raise the address-space limit (ulimit -v) above its size in bytes:"
   EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
   engine if
      OCC-BAD @ >LABEL X64CODE:LBL,  X64ASM:RSI DEF-OCC:STATE-BYTES IMM64,
      s" hb: mapping the definition occurrence table failed; raise the address-space limit (ulimit -v) above its size in bytes:"
      EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
   then
   DATA-BAD @ >LABEL X64CODE:LBL,  X64ASM:RSI LINUX-LAYOUT:DATA-SIZE IMM64,
   s" hb: mapping the fixed data region failed; raise the address-space limit (ulimit -v) above its size in bytes:"
   EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
   engine if
      REGION-BAD @ >LABEL X64CODE:LBL,  X64ASM:RSI REGION IMM64,
      s" hb: mapping the code region failed; raise the address-space limit (ulimit -v) above its size in bytes:"
      EXIT-STATUS:SYSTEM X64ASM:RSI X64CRASH:DIE-LINE-VALUE,
   then
   crash rest stub last FAULT-STUBS,
   X64CODE:DATA-AFTER, ;

: CLOSE, ( label label label label -- ) {: booted:label crash:label rest:label stub:label :}
   crash rest stub true STUBS,
   booted X64CODE:LBL, ;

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
   image end DATA-FILL,
   engine if records records-end COPY-RECORDS, then
   RAX LINUX-LAYOUT:DATA-VA VA>N IMM64,
   false DATA-INIT,  engine 0= if NO-CODE-REGION, then  ALIAS-DELTA,
   crash rest stub engine SETTLE,
   engine if TRAMPOLINES, trap rest TRAP, then
   go JMP,
   crash rest stub engine STUBS,
   engine if trap crash BP-HANDLER, then
   go stub ;

\ kernel is true when the caller emits X64KERNEL:KERNEL, after it, which
\ binds the fault entry.
: START, ( label label bool -- ) {: floor:label code-end:label kernel:bool :}
   X64CODE:LBL X64CODE:LBL X64CODE:LBL X64CODE:LBL {: booted:label crash:label rest:label stub:label :}
   OPEN,
   CODE-REGION,
   DATA-REGION,
   true DATA-INIT,  ALIAS-DELTA,
   floor PUBLISH-FLOOR,
   RAX code-end MOVABS,  RAX CODE-END-CELL CELL!
   crash rest stub true SETTLE,
   booted JMP,
   kernel 0= if
      \ No kernel follows to throw from: FAULT-THROW, has written the record, so
      \ exit as an uncaught memory fault.
      LFAULTREC @ >LABEL X64CODE:LBL,  RDI EXIT-STATUS:MEMORY-FAULT IMM64,  OS-EXIT,
   then
   booted crash rest stub CLOSE, ;

;using
;using
;package
