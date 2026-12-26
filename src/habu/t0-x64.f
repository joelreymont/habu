\ t0-x64.f - the x86-64 emitter of the tier 0 compiler, part X86-64 of package
\ COMP.
\
\ Implements the EMIT- operations src/habu/t0-emit.f states for every target;
\ this file holds only x86-64 encodings and register choices. FILL-SLOT
\ stores its words into the EMIT- and src/habu/t0-label.f (LABEL) cells for
\ CTARGET-ARCH:X86-64.
\
\ PLACE (src/habu/t0-place.f) places the units, and a `ret` and a tail `jmp`
\ take an epilogue. THE FRAME-RECORD RULE holds for every x86-64 unit, emitted
\ here or written by hand: one that moves rsp or calls opens a frame record at
\ its first instruction, push rbp then mov rbp, rsp, and closes it, leave or
\ pop rbp, directly before each ret or jump that leaves it; under SysV one
\ without a record never moves rsp, so its return address stays at [rsp]. A C
\ or signal entry starts the chain at rbp 0. So a debugger, the profilers and
\ `perf --call-graph fp` follow every caller exactly, for about 3% of the Zen
\ load's CPU on x86-64; arm64's records cost it nothing new. A leaf's frame
\ lies in the SysV red zone, the 128 bytes below rsp that no signal frame
\ writes, when it fits there; a larger one is made below a record, and a
\ Windows x64 leaf's, which has no red zone, by `sub rsp` alone. The cells are
\ addressed from rsp, and whether a unit calls is known only at its close, so
\ each access whose offset could be a red-zone one keeps a disp8, even of 0;
\ HEAD rewrites it, or drops a 0 the unit's form keeps above rsp. The
\ record's cell and the frame, rounded to 16, keep rsp 16-byte aligned at a
\ call when the body was entered by an aligned call.
\
\ FLAGS says whether the condition codes hold a compare no word has read yet.
\ CMP and CMP-LIT set it; FWD-CC and BACK-CC, which read the codes, clear it,
\ and so does a unit's start. A word that reads its own compare's codes leaves
\ it alone. While it is clear a zero is loaded by an xor, which writes the
\ codes; while it is set, by a mov, which does not.
\
\ r12 holds the innermost open loop's index wherever its level is open, and
\ every body preserves r12: LOOP-PUSH saves the r12 it finds in the frame it
\ pushes, beside the limit, and LOOP-POP loads it back. So a call in a loop
\ body leaves the index in r12, `j` reads the saved r12 of the innermost
\ frame, and catch saves r12 for a throw to restore.
\
\ AHEAD says by how many cells the data stack's top lies above rbx, negative
\ below: x86-64 has no writeback, so a push or pop moves AHEAD and SETTLE emits
\ the sum as one lea, which keeps the codes, where rbx must be exact: a call, a
\ return, a loop head, a backward branch and `?do`'s entry, whose head follows.
\ A forward branch carries its AHEAD to its label (BR-AHEAD): code falling into
\ the label moves rbx to it, and code after a jump or return (GONE) adopts it,
\ so every arrival at a label has one AHEAD. CMP and CMP-LIT settle before their
\ compare, since the branch that reads it may be a backward one and the CPU
\ fuses the two only when they are adjacent.
\
\ A byte displacement reaches 16 cells below rbx to 15 above; an access past it
\ first moves rbx by the whole reach toward it, by a lea too, when the access
\ is then within reach: a disp32 costs three bytes more at each access, the lea
\ four once, and a run's accesses lie near one another. A copy between cells
\ too far apart for one reach would move rbx back and forth, so the access
\ after one that moved it does not.
\ Cells above rbx may hold live values until SETTLE, so nothing asynchronous may
\ write there.
\
\ A literal divisor v from 3 to 2^31 - 1, no power of two, divides by a multiply
\ (Granlund and Montgomery, "Division by invariant integers using
\ multiplication", 1994). With m = floor(2^(64+s) / v) + 1, the quotient of x is
\ floor(x m / 2^(64+s)), plus 1 when x is negative, for every cell x when
\ m v - 2^(64+s) is at most 2^(s+1). RECIPROCAL answers the m of the least such
\ s; some s below 31 is one, and its m is below 2^64.

require src/lib/error.f
require src/lib/vector.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/arch/x86-64/asm.f
require src/arch/x86-64/float.f
require src/compiler/target.f
require src/compiler/native/emission.f
require src/compiler/native/callback-stub.f
require src/habu/t0-emit.f
require src/habu/t0-label.f
require src/habu/t0-place.f
require src/compiler/native/relax.f

package COMP
package X86-64
using X64ASM
using PLACE

8 constant NVREG
15 constant NFREG                     \ float vregs NVREG .., xmm1 to xmm15
1 constant FBASE                      \ the xmm register of float vreg NVREG

\ An immediate is a sign-extended imm32.
: IMM? ( n -- bool ) {: v:n :}
   v -2147483648 >= v 2147483647 <= and ;

\ A sign-extended imm8.
: SHORT? ( n -- bool ) {: v:n :}
   v -128 >= v 127 <= and ;

: COND ( cc -- condition )
   {: c:cc :}
   c CC>N {: k:n :}
   k 0 = if C-E exit then
   k 1 = if C-NE exit then
   k 2 = if C-L exit then
   k 3 = if C-GE exit then
   k 4 = if C-LE exit then
   k 5 = if C-G exit then
   E-OPERAND throw ;

variable FLAGS                        \ nonzero while the condition codes are held
variable AHEAD
variable STEPPED                      \ nonzero when the last access moved rbx
variable GONE                         \ nonzero while the code emitted next is unreachable
variable LINKED                       \ nonzero once this unit calls
variable RECORDED                     \ nonzero when this unit keeps a frame record
variable RED                          \ nonzero when this leaf's frame lies in the red zone
variable NFRAME
DYNAMIC-BUFFER FRAME-AT n             \ each frame access's disp8, at its raw offset,
DYNAMIC-BUFFER FRAME-CUT n            \ the cut that can drop a disp8 of 0, else -1,
DYNAMIC-BUFFER FRAME-STORE n          \ and the slot a store writes, else -1
DYNAMIC-BUFFER BR-AHEAD n             \ the AHEAD each forward branch carries

0 constant FORM-JMP
1 constant FORM-JCC

: SINK ( -- ^VEC:vector<u8> ) RAW ;

\ A body's contract: r13 is DATA, rbx the data stack pointer, r12 the loop
\ index, rbp the frame record link and r14 and r15 the other engine registers;
\ compiled code writes rbx as the stack, r12 as the loop words do and rbp as
\ its record does, and none of the others. The integer vregs are rcx rdx rsi
\ rdi r8-r11 and the float vregs xmm1-xmm15; rax is this file's temporary, and
\ xmm0 its float one, and neither holds a value between two of its words. A
\ body is entered by `call` and leaves by `ret`; its frame on the machine stack
\ is its own cells rounded to 16, below its record when it has one and in the
\ red zone when a leaf's lies there.
: DSP ( -- r64 ) ENGINE-GPR:X64-DSTACK >R64 ;
: DATA-REG ( -- r64 ) ENGINE-GPR:X64-RBASE >R64 ;
: IDX ( -- r64 ) ENGINE-GPR:X64-INDEX >R64 ;
: FRAME-REG ( -- r64 ) ENGINE-GPR:X64-FRAME >R64 ;

: REG ( vreg -- r64 )
   {: v:vreg :}
   v VREG>N {: k:n :}
   k 0 < k NVREG >= or if E-OPERAND throw then
   k 0 = if RCX exit then
   k 1 = if RDX exit then
   k 2 = if RSI exit then
   k 3 = if RDI exit then
   k 4 + >R64 ;

\ The xmm register of a float vreg, xmm1-xmm15; xmm0 is tier 0's temporary.
\ Every call spills the virtual stack first, since a callee may write any xmm.
: XREG ( vreg -- xmm ) VREG>N NVREG - FBASE + >XMM ;

\ One cell moved between vreg v, of either class, and m.
: VXFER ( vreg mem bool -- ) {: v:vreg m:mem st:bool :}
   v FLOAT? if
      v XREG m SINK  st if ENC-MOVSD-MR exit then  ENC-MOVSD-RM exit
   then
   v REG m SINK  st if ENC-MOV-MR exit then  ENC-MOV-RM ;

\ The low k bytes of v into OUT at off.
: PUT ( n n n -- ) {: v:n off:n k:n :}
   OUT off VEC:AT {: p:^ :}
   k 0 ?do v i 8 * rshift >U8 p i + c! loop ;

: REL32! ( n n -- )
   {: d:n off:n :}
   d -2147483648 < d 2147483647 > or if E-X64EMIT-REACH throw then
   d off 4 PUT ;

\ Load the constant n into r with the shortest form that holds it and keeps
\ held condition codes.
: LIT-IN ( n r64 ^VEC:vector<u8> -- ) {: v:n r:r64 buf:^ :}
   r R64>N >R32 {: r4:r32 :}
   v 0 =  FLAGS @ 0=  and if r4 r4 buf ENC-XOR32-RR exit then
   v 0 >= v $FFFFFFFF <= and if r4 v >IMM32 buf ENC-MOV32-RI32 exit then
   v IMM? if r v >IMM32 buf ENC-MOV-RI32 exit then
   r v >IMM64 buf ENC-MOV-RI64 ;

: LIT-R ( n r64 -- ) SINK LIT-IN ;

\ The site loads 0 until its value is written; a code address, or a low data
\ address, fits `mov r32, imm32`.
: ADDR ( n vreg n -- )
   {: v:n d:vreg kind:n :}
   PLACE:HERE-OFF kind v PLACE:PEND+
   kind NEMIT:ADDR-CODE =  v EMIT-LOW-DATA?  or if
      d REG X64ASM:R64>N X64ASM:>R32 0 X64ASM:>IMM32 SINK X64ASM:ENC-MOV32-RI32 exit
   then
   d REG 0 X64ASM:>IMM64 SINK X64ASM:ENC-MOV-RI64 ;

\ r, holding the return stack depth, becomes the address one cell past its top.
: RTOP ( r64 -- ) {: r:r64 :}
   r 3 >IMM8 SINK ENC-SHL-RI8
   r DATA-REG STACK-ABI:RETURN-BASE-CELL MEM-OFF SINK ENC-ADD-RM ;

: RDEPTH ( r64 -- ) {: r:r64 :}
   r DATA-REG RSP-CELL MEM-OFF SINK ENC-MOV-RM ;

: RDEPTH! ( r64 -- ) {: r:r64 :}
   r DATA-REG RSP-CELL MEM-OFF SINK ENC-MOV-MR ;

\ ---- the data stack pointer --------------------------------------------------
\ Move rbx up k cells; the stack's top stays.
: RBX+ ( n -- ) {: k:n :}
   k 0 = if exit then
   DSP DSP k CELL * MEM-OFF SINK ENC-LEA
   k negate AHEAD +! ;

: SETTLE ( -- ) AHEAD @ RBX+ ;

: DSP+ ( n -- ) AHEAD +! ;

\ The cells above rbx a byte displacement reaches.
-16 constant REACH-LOW
15 constant REACH-HIGH

: REACHED? ( n -- bool ) {: k:n :}
   k REACH-LOW >= k REACH-HIGH <= and ;

\ Whether an access that is past reach moves rbx by s to the cell k above it.
: STEP? ( n n -- bool ) {: k:n s:n :}
   k s - REACHED?  STEPPED @ 0=  and ;

\ Bring the cell k cells above rbx in reach where that pays.
: REACH ( n -- ) {: k:n :}
   k REACHED? if 0 STEPPED ! exit then
   k 0 < if REACH-LOW else REACH-HIGH then {: s:n :}
   k s STEP? if s RBX+ 1 else 0 then STEPPED ! ;

\ The cell k cells above the stack's top.
: TOP-MEM ( n -- mem ) {: k:n :}
   AHEAD @ k + REACH
   DSP AHEAD @ k + CELL * MEM-OFF ;

\ ---- the frame ---------------------------------------------------------------
128 constant RED-ZONE-BYTES

: RED-ZONE? ( -- bool ) EMIT-ABI CTARGET-ABI:SYSV-AMD64 CTARGET-ABI:EQ ;

\ The frame cell at byte offset n from the frame's base. An offset below the
\ red zone's size keeps a disp8, whose raw offset FRAMED files.
: FRAME-MEM ( n -- mem ) {: off:n :}
   off RED-ZONE-BYTES < if RSP off MEM-OFF8 exit then
   RSP off MEM-OFF ;

\ After the access FRAME-MEM spelled for offset n, a store of slot k or -1: its
\ disp8 is the instruction's last byte, after the ModRM and the SIB byte rsp
\ needs.
: FRAMED ( n n -- ) {: off:n k:n :}
   off RED-ZONE-BYTES < 0= if exit then
   NFRAME @ {: i:n :}
   i 1 + FRAME-AT-RESERVE  i 1 + FRAME-CUT-RESERVE  i 1 + FRAME-STORE-RESERVE
   HERE-OFF 1 - i FRAME-AT !
   off 0= if HERE-OFF RELAX:CUT+ else -1 then i FRAME-CUT !
   k i FRAME-STORE !
   i 1 + NFRAME ! ;

\ A red-zone frame's base is rsp less its n bytes.
: RED-PATCH ( n -- ) {: bytes:n :}
   NFRAME @ 0 ?do
      RAW i FRAME-AT @ VEC:AT {: p:^ :}
      p c@ bytes - >U8 p c!
   loop ;

\ A frame above rsp: each disp8 of 0 goes, and its ModRM's mod becomes 00. A
\ store CLOSE cuts goes whole, its disp8 with it.
: ZERO-CUT ( -- )
   NFRAME @ 0 ?do
      i FRAME-CUT @ {: c:n :}
      i FRAME-STORE @ {: k:n :}
      c 0 >=  k 0< if true else k READ? then  and if
         RAW i FRAME-AT @ 2 - VEC:AT {: p:^ :}
         p c@ $BF and >U8 p c!
         1 c RELAX:CUT!
      then
   loop ;

\ ---- PLACE's hooks -----------------------------------------------------------
: UNIT-RESET ( -- )
   0 FLAGS !  0 AHEAD !  0 STEPPED !  0 GONE !  0 LINKED !  0 NFRAME ! ;

\ The unit's form: a record when it calls or its frame is past the red zone, a
\ red-zone frame when a SysV leaf's fits there, else `sub rsp` alone.
: HEAD ( n ^VEC:vector<u8> -- ) drop {: bytes:n :}
   RED-ZONE? {: red:bool :}
   LINKED @ 0<>  bytes RED-ZONE-BYTES > red and  or  if 1 else 0 then RECORDED !
   RECORDED @ 0=  red and  if 1 else 0 then RED !
   RED @ if bytes RED-PATCH exit then
   ZERO-CUT ;

: PROLOGUE ( n ^VEC:vector<u8> -- ) {: bytes:n buf:^ :}
   RED @ if exit then
   RECORDED @ if  FRAME-REG buf ENC-PUSH  FRAME-REG RSP buf ENC-MOV-RR  then
   bytes 0= if exit then
   bytes SHORT? if RSP bytes >IMM8 buf ENC-SUB-RI8 exit then
   RSP bytes >IMM32 buf ENC-SUB-RI32 ;

\ A record's `leave` drops the frame with it.
: EPILOGUE ( n ^VEC:vector<u8> -- ) {: bytes:n buf:^ :}
   RED @ if exit then
   RECORDED @ if  bytes 0= if FRAME-REG buf ENC-POP exit then  buf ENC-LEAVE exit  then
   bytes 0= if exit then
   bytes SHORT? if RSP bytes >IMM8 buf ENC-ADD-RI8 exit then
   RSP bytes >IMM32 buf ENC-ADD-RI32 ;

\ The call is E8 rel32 and the tail branch E9 rel32, and the address lea its REX,
\ opcode, ModRM and disp32.
: UNIT-PUT ( n n bool -- ) drop {: at:n to:n :}  to at 5 + -  at 1 + REL32! ;

: ADR-PUT ( n n -- ) {: at:n to:n :}  to at 7 + -  at 3 + REL32! ;

\ Branch k's rel8 opcode.
: OPCODE ( n -- n ) {: k:n :}
   k BR-FORM @ FORM-JMP = if $EB exit then
   $70 k BR-ARG @ + ;

: BRANCH-LEN ( n n -- n ) {: k:n d:n :}  k OPCODE d BRANCH-GROWTH ;

: BRANCH-PUT ( n n n -- ) {: k:n at:n to:n :}
   k RELAX:BR-LEN @ {: growth:n :}
   OUT at VEC:AT  k OPCODE  growth  to at - BRANCH-HOLE - growth -
   X64ASM:BRANCH-PUT ;

\ ---- the body ----------------------------------------------------------------
\ A reading quotation receives its record in rdi.
\
\ The sites (t0-emit.f "THE SITES"): a call or tail site is E8 or E9 rel32, zero
\ until PATCH measures it from its placed end; an address site is a mov r,
\ imm whose first byte is at the row's offset (ADDR). A quotation's
\ RIP-relative lea names its unit inside the emission and needs no row.
: RETURN ( -- ) SETTLE EPI+  SINK ENC-RET  1 GONE ! ;

\ The return is the kernel's does> patch slot, `jmp rel32` and the `ret` it
\ falls through to, filed at the jump's offset.
: SLOT-CLOSE ( -- )
   SETTLE EPI+
   0 >REL SINK ENC-JMP-REL32
   SINK ENC-RET
   PLACE:CLOSE
   OUT-OFF 6 - EMIT-PATCH-SLOT! ;

\ The stub after the last unit, answering its offset: r10 its slot, rax the
\ thunk, which writes rax first.
: CB-STUB ( -- n )
   OUT-OFF {: at:n :}
   NCBSTUB:SLOT@ R10 OUT LIT-IN
   NCBSTUB:THUNK@ {: thunk:n :}
   PLACE:OUT-OFF NEMIT:ADDR-CODE thunk EMIT-ADDR-SITE+
   X64ASM:RAX X64ASM:R64>N X64ASM:>R32 0 X64ASM:>IMM32 PLACE:OUT X64ASM:ENC-MOV32-RI32
   X64ASM:RAX PLACE:OUT X64ASM:ENC-JMP-REG
   at ;

\ A call's rel32 is measured from the end of its five bytes, placed at.
: PATCH-CALL ( n n n -- ) {: at:n off:n to:n :}
   to at off + 5 + - off 1+ REL32! ;

: PATCH ( n -- ) {: at:n :}
   EMIT-CALL-SITES 0 ?do
      i EMIT-CALL-SITE {: off:n kind:n to:n :}
      at off to PATCH-CALL
   loop
   EMIT-ADDR-SITES 0 ?do
      i EMIT-ADDR-SITE {: off:n kind:n to:n :}
      to  PLACE:OUT off VEC:AT  X64ASM:MOV-IMM!
   loop ;

\ ---- values ------------------------------------------------------------------
\ A float vreg takes the bits through rax, or a zero by xorpd.
: LIT ( n vreg -- ) {: v:n d:vreg :}
   d FLOAT? 0= if v d REG LIT-R exit then
   v 0= if d XREG d XREG SINK ENC-XORPD-RR exit then
   v RAX LIT-R
   d XREG RAX SINK ENC-MOVQ-XR ;

: ADDR-DATA ( n vreg -- ) NEMIT:ADDR-DATA ADDR ;

: ADDR-CODE ( n vreg -- ) NEMIT:ADDR-CODE ADDR ;

\ `lea r, [rip]` until ADR-PUT writes the distance to unit n.
: ADDR-QUOT ( n vreg -- )
   {: n:n d:vreg :}
   HERE-OFF ADDR-QUOT-KIND n PEND+
   d REG 0 MEM-RIP SINK ENC-LEA ;

: PUSH ( vreg n -- ) {: s:vreg k:n :}
   s 0 TOP-MEM true VXFER
   k DSP+ ;

\ Store the constant n at m, keeping held condition codes.
: LIT-M ( n mem -- ) {: v:n m:mem :}
   v IMM? if v >IMM32 m SINK ENC-MOV-MI32 exit then
   v RAX LIT-R
   RAX m SINK ENC-MOV-MR ;

: PUSH-LIT ( n n -- ) {: v:n k:n :}
   v 0 TOP-MEM LIT-M
   k DSP+ ;

: POP ( vreg n -- ) {: d:vreg k:n :}
   k negate DSP+
   d 0 TOP-MEM false VXFER ;

: SPILL ( vreg n -- )
   {: s:vreg k:n :}
   s k TOP-MEM true VXFER ;

: SPILL-LIT ( n n -- ) {: v:n k:n :}
   v k TOP-MEM LIT-M ;

: FILL ( vreg n -- )
   {: d:vreg k:n :}
   d k TOP-MEM false VXFER ;

\ A register move by number, each side integer (false) or xmm (true); across
\ the files it is movq.
: MOVE-R ( n bool n bool -- ) {: rd:n dfl:bool rs:n sfl:bool :}
   dfl sfl and if rd >XMM rs >XMM SINK ENC-MOVSD-RR exit then
   dfl if rd >XMM rs >R64 SINK ENC-MOVQ-XR exit then
   sfl if rd >R64 rs >XMM SINK ENC-MOVQ-RX exit then
   rd >R64 rs >R64 SINK ENC-MOV-RR ;

\ A vreg's register number and class.
: R+ ( vreg -- n bool ) {: v:vreg :}
   v FLOAT? if v XREG XMM>N true exit then
   v REG R64>N false ;

: MOV ( vreg vreg -- )
   {: d:vreg s:vreg :}
   d R+ s R+ MOVE-R ;

: BASE ( vreg -- ) REG DATA-REG SINK ENC-MOV-RR ;
: REGION-BASE ( vreg -- ) REG DATA-REG DBASE-CELL MEM-OFF SINK ENC-MOV-RM ;

\ Two integer vregs swap by xchg; otherwise a goes through rax, or xmm0 for a
\ float vreg.
: EXCHANGE ( vreg vreg -- )
   {: a:vreg b:vreg :}
   a FLOAT? {: afl:bool :}
   afl b FLOAT? or 0= if a REG b REG SINK ENC-XCHG-RR exit then
   afl if XMM0 XMM>N else RAX R64>N then {: t:n :}
   t afl a R+ MOVE-R
   a R+ b R+ MOVE-R
   b R+ t afl MOVE-R ;

: SLOT-STORE ( vreg n -- )
   {: s:vreg k:n :}
   HERE-OFF {: at:n :}
   k SLOT-OFF {: off:n :}
   s off FRAME-MEM true VXFER  off k FRAMED
   k at STORE-SITE ;

: SLOT-LOAD ( vreg n -- )
   {: d:vreg k:n :}
   k LOAD-SITE
   k SLOT-OFF {: off:n :}
   d off FRAME-MEM false VXFER  off -1 FRAMED ;

: ENV-OPEN ( -- )
   BODY-EMPTY 1 ENV !
   RDI 0 FRAME-MEM SINK ENC-MOV-MR  0 -1 FRAMED ;

: REC-STORE ( vreg n -- )
   {: s:vreg n:n :}
   n REC-OFF {: off:n :}
   s off FRAME-MEM true VXFER  off -1 FRAMED ;

: REC-QUOT ( n vreg -- )
   {: n:n d:vreg :}
   n REC-OFF {: off:n :}
   d REG off FRAME-MEM SINK ENC-LEA  off -1 FRAMED
   $8000000000000000 RAX LIT-R
   d REG RAX SINK ENC-OR-RR ;

\ An xmm register is no base: a float vreg's record address goes through rax.
: ENV-LOAD ( vreg n -- )
   {: d:vreg n:n :}
   ENV @ 0= if E-T0-UNIT throw then
   d FLOAT? if RAX else d REG then {: r:r64 :}
   r 0 FRAME-MEM SINK ENC-MOV-RM  0 -1 FRAMED
   d r n CELL * MEM-OFF false VXFER ;

\ ---- arithmetic --------------------------------------------------------------
: OP ( vreg vreg alu -- )
   {: d:vreg s:vreg o:alu :}
   d REG {: dr:r64 :}  s REG {: sr:r64 :}  o ALU>N {: k:n :}
   k 0 = if dr sr SINK ENC-ADD-RR exit then
   k 1 = if dr sr SINK ENC-SUB-RR exit then
   k 2 = if dr sr SINK ENC-AND-RR exit then
   k 3 = if dr sr SINK ENC-OR-RR exit then
   k 4 = if dr sr SINK ENC-XOR-RR exit then
   E-OPERAND throw ;

: OP-RI8 ( r64 imm8 alu -- )
   {: dr:r64 iv:imm8 o:alu :}
   o ALU>N {: k:n :}
   k 0 = if dr iv SINK ENC-ADD-RI8 exit then
   k 1 = if dr iv SINK ENC-SUB-RI8 exit then
   k 2 = if dr iv SINK ENC-AND-RI8 exit then
   k 3 = if dr iv SINK ENC-OR-RI8 exit then
   k 4 = if dr iv SINK ENC-XOR-RI8 exit then
   E-OPERAND throw ;

: OP-RI32 ( r64 imm32 alu -- )
   {: dr:r64 iv:imm32 o:alu :}
   o ALU>N {: k:n :}
   k 0 = if dr iv SINK ENC-ADD-RI32 exit then
   k 1 = if dr iv SINK ENC-SUB-RI32 exit then
   k 2 = if dr iv SINK ENC-AND-RI32 exit then
   k 3 = if dr iv SINK ENC-OR-RI32 exit then
   k 4 = if dr iv SINK ENC-XOR-RI32 exit then
   E-OPERAND throw ;

: OP-LIT ( vreg n alu -- )
   {: d:vreg v:n o:alu :}
   v SHORT? if d REG v >IMM8 o OP-RI8 exit then
   d REG v >IMM32 o OP-RI32 ;

\ A lea keeps the condition codes.
: ADD-LIT ( vreg vreg n -- )
   {: d:vreg a:vreg v:n :}
   d REG a REG v MEM-OFF SINK ENC-LEA ;

\ A shift by a register takes its count in cl, and cl is vreg 0's low byte;
\ the hardware masks the count to six bits. SHIFT-LIT masks its count here.
: SHIFT-CL ( r64 shifter -- )
   {: r:r64 o:shifter :}
   o SHIFTER>N 0 = if r SINK ENC-SHL-CL exit then
   r SINK ENC-SHR-CL ;

: SHIFT ( vreg vreg shifter -- )
   {: d:vreg s:vreg o:shifter :}
   s VREG>N 0 = if d REG o SHIFT-CL exit then
   RAX RCX SINK ENC-MOV-RR
   RCX s REG SINK ENC-MOV-RR
   d VREG>N 0 = if
      RAX o SHIFT-CL
      RCX RAX SINK ENC-MOV-RR exit
   then
   d REG o SHIFT-CL
   RCX RAX SINK ENC-MOV-RR ;

: SHIFT-LIT ( vreg n shifter -- )
   {: d:vreg v:n o:shifter :}
   v 63 and >IMM8 {: c:imm8 :}
   o SHIFTER>N 0 = if d REG c SINK ENC-SHL-RI8 exit then
   d REG c SINK ENC-SHR-RI8 ;

: MULX ( vreg vreg -- )
   {: d:vreg s:vreg :}
   d REG s REG SINK ENC-IMUL-RR ;

: MUL-R ( r64 n -- )
   {: r:r64 v:n :}
   v SHORT? if r r v >IMM8 SINK ENC-IMUL-RRI8 exit then
   r r v >IMM32 SINK ENC-IMUL-RRI32 ;

: MUL-LIT ( vreg n -- )
   {: d:vreg v:n :}
   d REG v MUL-R ;

\ idiv and the one-operand imul write rax and rdx, and rdx is a vreg, so it is
\ kept in xmm0, the float temporary, unless d is rdx; then rcx stands in for d
\ and is kept instead. The kept register is the only one restored, so every
\ vreg but d keeps its value, and rsp never moves.
: IN-RDX? ( r64 -- bool ) R64>N RDX R64>N = ;
: STAND-IN ( r64 -- r64 ) dup IN-RDX? if drop RCX then ;
: SAVED ( r64 -- r64 ) IN-RDX? if RCX else RDX then ;

: MOV-R ( r64 r64 -- )
   {: d:r64 s:r64 :}
   d R64>N s R64>N <> if d s SINK ENC-MOV-RR then ;

\ The divisor goes into d or its stand-in, which cqo does not write, once the
\ dividend is in rax.
: DIVIDE ( r64 n bool -- )
   {: r:r64 v:n rem:bool :}
   r STAND-IN {: w:r64 :}
   XMM0 r SAVED SINK ENC-MOVQ-XR
   RAX r SINK ENC-MOV-RR
   v w LIT-R
   SINK ENC-CQO
   w SINK ENC-IDIV
   r rem if RDX else RAX then MOV-R
   r SAVED XMM0 SINK ENC-MOVQ-RX ;

\ rax becomes what makes dropping the low k bits of r + rax round toward zero,
\ 2^k - 1 when r is negative, else 0, and is added to r; k is 1 to 62.
: BIAS ( r64 n -- )
   {: r:r64 k:n :}
   RAX r SINK ENC-MOV-RR
   k 1 > if RAX 63 >IMM8 SINK ENC-SAR-RI8 then
   RAX 64 k - >IMM8 SINK ENC-SHR-RI8
   r RAX SINK ENC-ADD-RR ;

: LOW-BITS ( vreg n -- )
   {: d:vreg k:n :}
   1 k lshift 1- {: mask:n :}
   mask IMM? if d mask OP-AND OP-LIT exit then
   d 64 k - SH-LEFT SHIFT-LIT
   d 64 k - SH-RIGHT SHIFT-LIT ;

: DIV-POW2 ( vreg n -- )
   {: d:vreg k:n :}
   k 0= if exit then
   d REG k BIAS
   d REG k >IMM8 SINK ENC-SAR-RI8 ;

: MOD-POW2 ( vreg n -- )
   {: d:vreg k:n :}
   k 0= if 0 d LIT exit then
   d REG k BIAS
   d k LOW-BITS
   d REG RAX SINK ENC-SUB-RR ;

: RECIP? ( n -- bool ) {: v:n :}  v 0 > v $80000000 < and ;

\ The quotient and remainder of 2^(64+s) by v, which is above 2^s, in two digits
\ of 32 bits: no dividend here passes 2^63.
: POW-DIV ( n n -- n n )
   {: s:n v:n :}
   1 s 32 + lshift v /mod {: r:n hi:n :}
   r 32 lshift v /mod {: rem:n lo:n :}
   hi 32 lshift lo or rem ;

: RECIPROCAL ( n -- n n ) {: v:n :}
   31 0 ?do
      i v POW-DIV v swap - 2 i lshift <= if 1+ i unloop exit then
      drop
   loop
   E-OPERAND throw ;

\ rdx becomes floor(r m / 2^(64+s)); imul reads an m past 2^63 as m - 2^64, so
\ r is added back.
: HIGH-MUL ( r64 n n -- )
   {: r:r64 m:n s:n :}
   m RAX LIT-R
   r SINK ENC-IMUL1
   m 0 < if RDX r SINK ENC-ADD-RR then
   s 0 > if RDX s >IMM8 SINK ENC-SAR-RI8 then ;

\ r becomes the quotient, rdx plus r's sign bit.
: RECIP-QUOT ( r64 -- ) {: r:r64 :}
   r 63 >IMM8 SINK ENC-SHR-RI8
   r RDX SINK ENC-ADD-RR ;

: RECIP-DIV ( r64 n bool -- )
   {: r:r64 v:n rem:bool :}
   r STAND-IN {: w:r64 :}
   XMM0 r SAVED SINK ENC-MOVQ-XR
   w r MOV-R
   w v RECIPROCAL HIGH-MUL
   rem if
      RAX w SINK ENC-MOV-RR
      RAX RECIP-QUOT
      RAX v MUL-R
      w RAX SINK ENC-SUB-RR
   else
      w RECIP-QUOT
   then
   r w MOV-R
   r SAVED XMM0 SINK ENC-MOVQ-RX ;

: DIVIDE-LIT ( vreg n bool -- )
   {: d:vreg v:n rem:bool :}
   v POW2-EXP {: k:n :}
   k 0 >= if d k rem if MOD-POW2 else DIV-POW2 then exit then
   d REG v rem v RECIP? if RECIP-DIV else DIVIDE then ;

: DIV-LIT ( vreg n -- ) false DIVIDE-LIT ;
: MOD-LIT ( vreg n -- ) true DIVIDE-LIT ;

: NEG ( vreg -- ) REG SINK ENC-NEG ;
: NOT ( vreg -- ) REG SINK ENC-NOT ;

: CLZ ( vreg -- ) REG {: r:r64 :}
   RAX 127 >IMM32 SINK ENC-MOV-RI32
   r r SINK ENC-BSR  C-E r RAX SINK ENC-CMOVCC  r 63 >IMM8 SINK ENC-XOR-RI8 ;

: CTZ ( vreg -- ) REG {: r:r64 :}
   RAX 64 >IMM32 SINK ENC-MOV-RI32
   r r SINK ENC-BSF  C-E r RAX SINK ENC-CMOVCC ;

\ cmov takes s where the condition fails.
: MINMAX ( vreg vreg cc -- ) {: d:vreg s:vreg c:cc :}
   d REG s REG SINK ENC-CMP-RR
   c CC-NOT COND d REG s REG SINK ENC-CMOVCC ;

: CMP ( vreg vreg -- )
   {: a:vreg b:vreg :}
   SETTLE
   1 FLAGS !
   a REG b REG SINK ENC-CMP-RR ;

\ `test r, r` sets every signed condition as `cmp r, 0` does.
: CMP-R ( r64 n -- )
   {: r:r64 v:n :}
   v 0 = if r r SINK ENC-TEST-RR exit then
   v SHORT? if r v >IMM8 SINK ENC-CMP-RI8 exit then
   r v >IMM32 SINK ENC-CMP-RI32 ;

: CMP-LIT ( vreg n -- )
   {: a:vreg v:n :}
   SETTLE
   1 FLAGS !
   a REG v CMP-R ;

: SAME? ( vreg vreg -- bool ) VREG>N swap VREG>N = ;

: ZERO ( vreg -- ) REG R64>N >R32 dup SINK ENC-XOR32-RR ;

\ -1 in d when the codes hold a borrow, else 0.
: BORROW ( vreg -- ) REG dup SINK ENC-SBB-RR ;

\ Zeroes, before the compare, the register FLAG-END sets a byte of: d, or rax
\ when via, since d is then an operand of the compare.
: FLAG-START ( vreg bool -- )
   {: d:vreg via:bool :}
   via if X64ASM:RAX else d REG then
   X64ASM:R64>N X64ASM:>R32 dup SINK X64ASM:ENC-XOR32-RR ;

\ d's flag from the codes of a compare after FLAG-START. Through rax the byte
\ is 1 when c fails, so rax - 1 is the flag.
: FLAG-END ( vreg cc bool -- )
   {: d:vreg c:cc via:bool :}
   d REG {: r:r64 :}
   via if
      c CC-NOT COND 0 X64ASM:>R8 SINK X64ASM:ENC-SETCC
      r X64ASM:RAX -1 X64ASM:MEM-OFF SINK X64ASM:ENC-LEA exit
   then
   c COND r X64ASM:R64>N X64ASM:>R8 SINK X64ASM:ENC-SETCC
   r SINK X64ASM:ENC-NEG ;

: FLAG ( vreg vreg vreg cc -- )
   {: d:vreg a:vreg b:vreg c:cc :}
   d a SAME? d b SAME? or {: via:bool :}
   d via FLAG-START
   a REG b REG SINK X64ASM:ENC-CMP-RR
   d c via FLAG-END ;

\ -1 in d when a is negative, else 0.
: SIGN ( vreg vreg -- )
   {: d:vreg a:vreg :}
   d a SAME? 0= if d a MOV then
   d REG 63 >IMM8 SINK ENC-SAR-RI8 ;

\ An unsigned compare with 1, or of 0 with a, borrows only when the flag holds.
: ZERO-EQ ( vreg vreg -- )
   {: d:vreg a:vreg :}
   a REG 1 >IMM8 SINK ENC-CMP-RI8  d BORROW ;

: ZERO-NE ( vreg vreg -- )
   {: d:vreg a:vreg :}
   d a SAME? if d NEG else d ZERO  d REG a REG SINK ENC-CMP-RR then
   d BORROW ;

: FLAG-LIT ( vreg vreg n cc -- )
   {: d:vreg a:vreg v:n c:cc :}
   v 0= if
      c CC>N {: k:n :}
      k CC-LT CC>N = if d a SIGN exit then
      k CC-GE CC>N = if d a SIGN  d NOT exit then
      k CC-EQ CC>N = if d a ZERO-EQ exit then
      k CC-NE CC>N = if d a ZERO-NE exit then
   then
   d a SAME? {: via:bool :}
   d via FLAG-START
   a REG v CMP-R
   d c via FLAG-END ;

\ ---- floats ------------------------------------------------------------------
\ A float vreg is an xmm register (XREG); a NaN is the bare SSE or FMA3
\ instruction's (docs/xcomp.md).

\ SSE has no sign instruction: neg and abs xor or and x with a sign mask built
\ in xmm0 through rax, touching only the sign bit, NaNs included.
: FOP ( vreg vreg fop -- ) {: d:vreg s:vreg o:fop :}
   d XREG {: x:xmm :}  s XREG {: y:xmm :}
   o MATCH fop
      add OF x y SINK ENC-ADDSD-RR ENDOF
      sub OF x y SINK ENC-SUBSD-RR ENDOF
      mul OF x y SINK ENC-MULSD-RR ENDOF
      div OF x y SINK ENC-DIVSD-RR ENDOF
      sqrt OF x x SINK ENC-SQRTSD-RR ENDOF
      neg OF
         $8000000000000000 RAX LIT-R  XMM0 RAX SINK ENC-MOVQ-XR
         x XMM0 SINK ENC-XORPD-RR ENDOF
      abs OF
         $7FFFFFFFFFFFFFFF RAX LIT-R  XMM0 RAX SINK ENC-MOVQ-XR
         x XMM0 SINK ENC-ANDPD-RR ENDOF
   ;MATCH ;

\ FMA3 is required: a CPU without it faults on the instruction.
: FMUL-ADD ( vreg vreg vreg -- ) {: d:vreg a:vreg z:vreg :}
   d XREG a XREG z XREG SINK ENC-VFMADD213SD-RR ;

\ cvtsi2sd writes only d's low lane; zeroing d ends its wait on d's last writer.
: INT>FLOAT ( vreg vreg -- ) {: d:vreg s:vreg :}
   d XREG d XREG SINK ENC-XORPD-RR
   d XREG s REG SINK ENC-CVTSI2SD-RR ;

: FLOAT>INT ( vreg vreg -- ) {: d:vreg s:vreg :}
   d REG s XREG RAX XMM0 SINK X64FLOAT:ENC-FLOAT>INT ;

\ F32's widen and narrow. cvtss2sd and cvtsd2ss keep the rest of their
\ destination: widen converts d onto itself after movq has written all of it;
\ narrow converts into a zeroed xmm0, which also ends its wait on xmm0's last
\ writer and makes the cell's upper 32 bits zero.
: F32>FLOAT ( vreg vreg -- ) {: d:vreg s:vreg :}
   d XREG s REG SINK ENC-MOVQ-XR  d XREG d XREG SINK ENC-CVTSS2SD-RR ;
: FLOAT>F32 ( vreg vreg -- ) {: d:vreg s:vreg :}
   XMM0 XMM0 SINK ENC-XORPD-RR  XMM0 s XREG SINK ENC-CVTSD2SS-RR
   d REG XMM0 SINK ENC-MOVQ-RX ;

\ d's low byte where c holds for ucomisd x, y. An unordered pair sets ZF, PF
\ and CF, so A and AE are false when either is a NaN.
: FSET ( xmm xmm condition vreg -- ) {: x:xmm y:xmm c:condition d:vreg :}
   x y SINK ENC-UCOMISD-RR  c d REG R64>N >R8 SINK ENC-SETCC ;

\ d is an integer vreg, a and b float ones, so d is zeroed first; = also needs
\ PF clear, so rax's zero replaces d's byte when the pair is unordered.
: FFLAG ( vreg vreg vreg fcc -- ) {: d:vreg a:vreg b:vreg c:fcc :}
   a XREG {: x:xmm :}  b XREG {: y:xmm :}
   d ZERO
   c MATCH fcc
      lt OF y x C-A d FSET ENDOF
      gt OF x y C-A d FSET ENDOF
      le OF y x C-AE d FSET ENDOF
      ge OF x y C-AE d FSET ENDOF
      eq OF
         RAX R64>N >R32 dup SINK ENC-XOR32-RR
         x y C-E d FSET  C-P d REG RAX SINK ENC-CMOVCC ENDOF
   ;MATCH
   d REG SINK ENC-NEG ;

\ ---- memory ------------------------------------------------------------------
: DISP? ( n width -- bool ) drop IMM? ;

: LOAD ( vreg vreg n width -- )
   {: d:vreg a:vreg off:n w:width :}
   a REG off MEM-OFF {: m:mem :}
   w WIDTH>N {: n:n :}
   n 1 = if d REG m SINK ENC-MOVZX-8-RM exit then
   n 2 = if d REG m SINK ENC-MOVZX-16-RM exit then
   n 4 = if d REG R64>N >R32 m SINK ENC-MOV32-RM exit then
   d FLOAT? if d XREG m SINK ENC-MOVSD-RM exit then
   d REG m SINK ENC-MOV-RM ;

: STORE ( vreg vreg n width -- )
   {: s:vreg a:vreg off:n w:width :}
   a REG off MEM-OFF {: m:mem :}
   w WIDTH>N {: n:n :}
   n 8 = s FLOAT? and if s XREG m SINK ENC-MOVSD-MR exit then
   s REG {: r:r64 :}
   n 1 = if r R64>N >R8 m SINK ENC-MOV8-MR exit then
   n 2 = if r R64>N >R16 m SINK ENC-MOV16-MR exit then
   n 4 = if r R64>N >R32 m SINK ENC-MOV32-MR exit then
   r m SINK ENC-MOV-MR ;

\ The atomics, as the kernel's primitive bodies: a load is a plain mov, and a
\ store an xchg, which leaves the cell's old value in rax, so s keeps its own.
: ATOMIC-FETCH ( vreg vreg -- ) {: d:vreg a:vreg :}
   d REG a REG MEM-AT SINK ENC-MOV-RM ;

: ATOMIC-FETCH32 ( vreg vreg -- ) {: d:vreg a:vreg :}
   d REG R64>N >R32 a REG MEM-AT SINK ENC-MOV32-RM ;

: ATOMIC-STORE ( vreg vreg -- ) {: s:vreg a:vreg :}
   RAX s REG SINK ENC-MOV-RR  RAX a REG MEM-AT SINK ENC-XCHG-MR ;

: ATOMIC-STORE32 ( vreg vreg -- ) {: s:vreg a:vreg :}
   RAX s REG SINK ENC-MOV-RR
   RAX R64>N >R32 a REG MEM-AT SINK ENC-XCHG32-MR ;

: ATOMIC-ADD ( vreg vreg -- ) {: n:vreg a:vreg :}
   n REG a REG MEM-AT SINK ENC-LOCK-XADD-MR ;

\ cmpxchg compares with rax and leaves the cell's value there.
: ATOMIC-CAS ( vreg vreg vreg -- ) {: e:vreg w:vreg a:vreg :}
   RAX e REG SINK ENC-MOV-RR
   w REG a REG MEM-AT SINK ENC-LOCK-CMPXCHG-MR
   e REG RAX SINK ENC-MOV-RR ;

: BARRIER ( -- ) SINK ENC-MFENCE ;

\ ---- calls -------------------------------------------------------------------
: CALL ( n n -- ) {: to:n loc:n :}
   SETTLE
   1 LINKED !
   HERE-OFF NEMIT:CALL to loc PCALL+
   0 >REL SINK ENC-CALL-REL32 ;

: TAIL ( n n -- ) {: to:n loc:n :}
   SETTLE EPI+
   HERE-OFF NEMIT:TAIL to loc PCALL+
   0 >REL SINK ENC-JMP-REL32
   1 GONE ! ;

: CALL-UNIT ( n -- ) {: u:n :}
   SETTLE
   1 LINKED !
   HERE-OFF u false UNIT+
   0 >REL SINK ENC-CALL-REL32 ;

: TAIL-UNIT ( n -- ) {: u:n :}
   SETTLE EPI+
   HERE-OFF u true UNIT+
   0 >REL SINK ENC-JMP-REL32
   1 GONE ! ;

\ A jcc rel8 over the code emitted until FWD8-LAND, whose distance it writes;
\ that code is fixed bytes, which placement never splits.
: FWD8 ( condition -- n ) 0 >REL SINK ENC-JCC-REL8  HERE-OFF ;
: FWD8-LAND ( n -- ) {: at:n :}  HERE-OFF at - >U8  SINK at 1- VEC:AT c! ;

\ Bit 63 set: the record to rdi and its cell 0, the code, to rax; at or above CP (r15) a
\ serialize. No mark: a fetch's return point, or a #GP's ff d0 at `call rax`, names this word.
: XT-CALL ( vreg -- ) {: x:vreg :}
   1 LINKED !
   RAX x REG SINK ENC-MOV-RR
   RAX RAX SINK ENC-TEST-RR
   C-NS FWD8 {: plain:n :}
      RDI $7FFFFFFFFFFFFFFF >IMM64 SINK ENC-MOV-RI64
      RDI RAX SINK ENC-AND-RR
      RAX RDI MEM-AT SINK ENC-MOV-RM
   plain FWD8-LAND
   RAX ENGINE-GPR:X64-CP >R64 SINK ENC-CMP-RR
   C-B FWD8 {: old:n :}
      SINK ENC-CODE-SYNC
   old FWD8-LAND
   SETTLE
   RAX SINK ENC-CALL-REG ;

\ ---- control -----------------------------------------------------------------
\ The branch primitives LABEL emits through. A forward branch is its number
\ in the open unit's list, and a head the label PLACE:MARK files.

\ A branch of the form, with its condition or 0, to a head or -1.
: BRANCH ( n n n -- LABEL:branch ) {: form:n arg:n to:n :}
   to 0 >= if SETTLE then
   form arg to BRANCH-HOLE BR+ {: b:LABEL:branch :}
   b LABEL:BRANCH>N {: k:n :}
   k 1 + BR-AHEAD-RESERVE
   AHEAD @ k BR-AHEAD !
   b ;

: RESOLVE ( LABEL:branch -- ) {: b:LABEL:branch :}
   b LABEL:BRANCH>N {: k:n :}
   k BR-AHEAD @ {: a:n :}
   GONE @ if a AHEAD ! else AHEAD @ a - RBX+ then
   0 GONE !
   b PLACE:RESOLVE ;

: MARK ( -- LABEL:head )
   GONE @ if 0 AHEAD ! else SETTLE then
   0 GONE !  PLACE:MARK ;

: FWD-JUMP ( -- LABEL:branch ) FORM-JMP 0 -1 BRANCH  1 GONE ! ;

: FWD-JCC ( condition -- LABEL:branch ) {: c:condition :}
   FORM-JCC c CONDITION>N -1 BRANCH ;

: TEST ( vreg -- )
   {: c:vreg :}
   c REG c REG SINK ENC-TEST-RR ;

: FWD-ZERO ( vreg -- LABEL:branch ) TEST C-E FWD-JCC ;

: FWD-NE ( vreg vreg -- LABEL:branch )
   {: sel:vreg v:vreg :}
   sel REG v REG SINK ENC-CMP-RR
   C-NE FWD-JCC ;

: FWD-NE-LIT ( vreg n -- LABEL:branch )
   {: sel:vreg v:n :}
   sel REG v CMP-R
   C-NE FWD-JCC ;

: FWD-GE ( vreg vreg -- LABEL:branch )
   {: s:vreg l:vreg :}
   SETTLE
   s REG l REG SINK ENC-CMP-RR
   C-GE FWD-JCC ;

: FWD-CC ( cc -- LABEL:branch )
   0 FLAGS !
   COND FWD-JCC ;

\ The branch becomes je.
: ENTRY-EQ ( LABEL:branch -- ) LABEL:BRANCH>N {: k:n :}
   C-E CONDITION>N k BR-ARG ! ;

: BACK-JUMP ( LABEL:head -- ) LABEL:HEAD>N FORM-JMP 0 rot BRANCH drop  1 GONE ! ;

: BACK-JCC ( condition LABEL:head -- )
   LABEL:HEAD>N {: c:condition m:n :}
   FORM-JCC c CONDITION>N m BRANCH drop ;

: BACK-ZERO ( vreg LABEL:head -- )
   {: c:vreg m:LABEL:head :}
   SETTLE c TEST C-E m BACK-JCC ;

: BACK-CC ( cc LABEL:head -- )
   {: c:cc m:LABEL:head :}
   0 FLAGS !
   c COND m BACK-JCC ;

\ ---- the return stack --------------------------------------------------------
\ Each goes through rax. Vreg i of p moved to or from the slot off bytes above
\ rax.
: RS-XFER ( ^vreg n n bool -- ) {: p:^ i:n off:n st:bool :}
   p i VREG-AT REG RAX off MEM-OFF SINK
   st if ENC-MOV-MR exit then ENC-MOV-RM ;

: RDEPTH+ ( n -- ) {: k:n :} RAX RAX k MEM-OFF SINK ENC-LEA ;

: TOR ( ^vreg n -- ) {: p:^ n:n :}
   RAX RDEPTH
   n RDEPTH+
   RAX RDEPTH!
   RAX RTOP
   n 0 ?do p i i n - CELL * true RS-XFER loop ;

: RFROM ( ^vreg n -- ) {: p:^ n:n :}
   RAX RDEPTH
   n negate RDEPTH+
   RAX RDEPTH!
   RAX RTOP
   n 0 ?do p i i CELL * false RS-XFER loop ;

: RFETCH ( ^vreg n n -- ) {: p:^ n:n k:n :}
   RAX RDEPTH
   RAX RTOP
   n 0 ?do p i i n - k - CELL * false RS-XFER loop ;


\ ---- loops ---------------------------------------------------------------------
: LTOP ( r64 -- ) {: r:r64 :}
   r DATA-REG LOOPSP-CELL MEM-OFF SINK ENC-MOV-RM ;

: LTOP! ( r64 -- ) {: r:r64 :}
   r DATA-REG LOOPSP-CELL MEM-OFF SINK ENC-MOV-MR ;

\ The saved r12 and the limit of the innermost frame, below LTOP's address.
-16 constant LSAVED-OFF
-8 constant LLIM-OFF

: LOOP-J ( vreg -- )
   {: d:vreg :}
   RAX LTOP
   d REG RAX LSAVED-OFF MEM-OFF SINK ENC-MOV-RM ;

: LOOP-PUSH ( vreg vreg -- )
   {: s:vreg l:vreg :}
   RAX LTOP
   RAX STACK-ABI:LOOP-FRAME-BYTES >IMM8 SINK ENC-ADD-RI8
   RAX LTOP!
   IDX RAX LSAVED-OFF MEM-OFF SINK ENC-MOV-MR
   l REG RAX LLIM-OFF MEM-OFF SINK ENC-MOV-MR
   IDX s REG SINK ENC-MOV-RR ;

: LOOP-POP ( -- )
   RAX LTOP
   IDX RAX LSAVED-OFF MEM-OFF SINK ENC-MOV-RM
   DATA-REG LOOPSP-CELL MEM-OFF
   STACK-ABI:LOOP-FRAME-BYTES negate >IMM8 SINK ENC-ADD-MI8 ;

: LOOP-I ( vreg -- ) REG IDX SINK ENC-MOV-RR ;

\ The step is r12's, so this target leaves the free vreg alone.
: LOOP-NEXT ( vreg LABEL:head -- )
   nip {: m:LABEL:head :}
   SETTLE
   IDX SINK ENC-INC
   RAX LTOP
   IDX RAX LLIM-OFF MEM-OFF SINK ENC-CMP-RM
   C-L m BACK-JCC ;

\ With old = index - limit before the step, the index crossed the boundary
\ when (old xor old + s) and (old xor s) is negative.
: LOOP-STEP ( vreg vreg LABEL:head -- )
   {: s:vreg t:vreg m:LABEL:head :}
   s REG {: sr:r64 :}  t REG {: r:r64 :}
   SETTLE
   RAX LTOP
   r IDX SINK ENC-MOV-RR
   r RAX LLIM-OFF MEM-OFF SINK ENC-SUB-RM
   IDX sr SINK ENC-ADD-RR
   RAX r SINK ENC-MOV-RR
   RAX sr SINK ENC-ADD-RR
   RAX r SINK ENC-XOR-RR
   sr r SINK ENC-XOR-RR
   RAX sr SINK ENC-AND-RR
   C-NS m BACK-JCC ;

\ ---- the seam ----------------------------------------------------------------
\ Make this file's words, and LABEL's over its branch primitives, the ones the
\ EMIT- operations run at slot k.
: FILL-SLOT ( n -- )
   {: k:n :}
   NVREG NFREG + k EMIT-VREGS-N !
   NVREG k EMIT-IREGS-N !
   0 k EMIT-PASS-N !
   ['] PLACE:OPEN k EMIT-OPEN-XT !
   ['] PLACE:QUOT-OPEN k EMIT-QUOT-OPEN-XT !
   ['] PLACE:UNIT-OPEN k EMIT-UNIT-OPEN-XT !
   ['] RETURN k EMIT-RETURN-XT !
   ['] PLACE:CLOSE k EMIT-CLOSE-XT !
   ['] SLOT-CLOSE k EMIT-SLOT-CLOSE-XT !
   ['] CB-STUB k EMIT-CB-STUB-XT !
   ['] PLACE:BYTES k EMIT-BYTES-XT !
   ['] PATCH k EMIT-PATCH-XT !
   ['] LIT k EMIT-LIT-XT !
   ['] ADDR-DATA k EMIT-ADDR-DATA-XT !
   ['] ADDR-CODE k EMIT-ADDR-CODE-XT !
   ['] ADDR-QUOT k EMIT-ADDR-QUOT-XT !
   ['] PUSH k EMIT-PUSH-XT !
   ['] PUSH-LIT k EMIT-PUSH-LIT-XT !
   ['] POP k EMIT-POP-XT !
   ['] SPILL k EMIT-SPILL-XT !
   ['] SPILL-LIT k EMIT-SPILL-LIT-XT !
   ['] FILL k EMIT-FILL-XT !
   ['] DSP+ k EMIT-DSP+-XT !
   ['] MOV k EMIT-MOV-XT !
   ['] BASE k EMIT-BASE-XT !
   ['] REGION-BASE k EMIT-DBASE-XT !
   ['] EXCHANGE k EMIT-EXCHANGE-XT !
   ['] PLACE:SLOTS k EMIT-SLOTS-XT !
   ['] SLOT-STORE k EMIT-SLOT-STORE-XT !
   ['] SLOT-LOAD k EMIT-SLOT-LOAD-XT !
   ['] PLACE:REC-CELLS! k EMIT-REC-CELLS-XT !
   ['] ENV-OPEN k EMIT-ENV-OPEN-XT !
   ['] REC-STORE k EMIT-REC-STORE-XT !
   ['] REC-QUOT k EMIT-REC-QUOT-XT !
   ['] ENV-LOAD k EMIT-ENV-LOAD-XT !
   ['] OP k EMIT-OP-XT !
   ['] OP k EMIT-OP-LAST-XT !
   ['] OP-LIT k EMIT-OP-LIT-XT !
   ['] ADD-LIT k EMIT-ADD-XT !
   ['] SHIFT k EMIT-SHIFT-XT !
   ['] SHIFT-LIT k EMIT-SHIFT-LIT-XT !
   ['] MULX k EMIT-MULX-XT !
   ['] MUL-LIT k EMIT-MUL-LIT-XT !
   ['] DIV-LIT k EMIT-DIV-LIT-XT !
   ['] MOD-LIT k EMIT-MOD-LIT-XT !
   ['] NEG k EMIT-NEG-XT !
   ['] NOT k EMIT-NOT-XT !
   ['] CLZ k EMIT-CLZ-XT !
   ['] CTZ k EMIT-CTZ-XT !
   ['] MINMAX k EMIT-MINMAX-XT !
   ['] ATOMIC-FETCH k EMIT-ATOMIC-FETCH-XT !
   ['] ATOMIC-FETCH32 k EMIT-ATOMIC-FETCH32-XT !
   ['] ATOMIC-STORE k EMIT-ATOMIC-STORE-XT !
   ['] ATOMIC-STORE32 k EMIT-ATOMIC-STORE32-XT !
   ['] ATOMIC-ADD k EMIT-ATOMIC-ADD-XT !
   ['] ATOMIC-CAS k EMIT-ATOMIC-CAS-XT !
   ['] BARRIER k EMIT-FENCE-XT !
   ['] CMP k EMIT-CMP-XT !
   ['] CMP-LIT k EMIT-CMP-LIT-XT !
   ['] FLAG k EMIT-FLAG-XT !
   ['] FLAG-LIT k EMIT-FLAG-LIT-XT !
   ['] FOP k EMIT-FOP-XT !
   ['] FFLAG k EMIT-FFLAG-XT !
   ['] FMUL-ADD k EMIT-FMA-XT !
   ['] INT>FLOAT k EMIT-S>F-XT !
   ['] FLOAT>INT k EMIT-F>S-XT !
   ['] F32>FLOAT k EMIT-WIDEN-XT !
   ['] FLOAT>F32 k EMIT-NARROW-XT !
   ['] DISP? k EMIT-DISP?-XT !
   ['] LOAD k EMIT-LOAD-XT !
   ['] STORE k EMIT-STORE-XT !
   ['] STORE k EMIT-STORE-LAST-XT !
   ['] CALL k EMIT-CALL-XT !
   ['] TAIL k EMIT-TAIL-XT !
   ['] CALL-UNIT k EMIT-CALL-UNIT-XT !
   ['] TAIL-UNIT k EMIT-TAIL-UNIT-XT !
   ['] XT-CALL k EMIT-EXECUTE-XT !
   ['] LABEL:IF, k EMIT-IF,-XT !
   ['] LABEL:ELSE, k EMIT-ELSE,-XT !
   ['] LABEL:THEN, k EMIT-THEN,-XT !
   ['] LABEL:BEGIN, k EMIT-BEGIN,-XT !
   ['] LABEL:WHILE, k EMIT-WHILE,-XT !
   ['] LABEL:REPEAT, k EMIT-REPEAT,-XT !
   ['] LABEL:UNTIL, k EMIT-UNTIL,-XT !
   ['] LABEL:IF-CC, k EMIT-IF-CC,-XT !
   ['] LABEL:WHILE-CC, k EMIT-WHILE-CC,-XT !
   ['] LABEL:UNTIL-CC, k EMIT-UNTIL-CC,-XT !
   ['] LABEL:AGAIN, k EMIT-AGAIN,-XT !
   ['] LABEL:CASE, k EMIT-CASE,-XT !
   ['] LABEL:OF, k EMIT-OF,-XT !
   ['] LABEL:OF-LIT k EMIT-OF-LIT-XT !
   ['] LABEL:ENDOF, k EMIT-ENDOF,-XT !
   ['] LABEL:ENDCASE, k EMIT-ENDCASE,-XT !
   ['] TOR k EMIT-TOR-XT !
   ['] RFROM k EMIT-RFROM-XT !
   ['] RFETCH k EMIT-RFETCH-XT !
   ['] LOOP-PUSH k EMIT-LOOP-PUSH-XT !
   ['] LOOP-POP k EMIT-LOOP-POP-XT !
   ['] LOOP-I k EMIT-LOOP-I-XT !
   ['] LOOP-J k EMIT-LOOP-J-XT !
   ['] LABEL:LOOP-OPEN k EMIT-LOOP-OPEN-XT !
   ['] LABEL:LEAVE, k EMIT-LEAVE,-XT !
   ['] LABEL:LOOP-NEXT k EMIT-LOOP-NEXT-XT !
   ['] LABEL:LOOP-STEP k EMIT-LOOP-STEP-XT !
   ['] LABEL:LOOP-CLOSE k EMIT-LOOP-CLOSE-XT !
   ['] IMM? k EMIT-IMM?-XT !
   ['] MARK k LABEL:MARK-XT !
   ['] FWD-JUMP k LABEL:FWD-JUMP-XT !
   ['] FWD-ZERO k LABEL:FWD-ZERO-XT !
   ['] FWD-NE k LABEL:FWD-NE-XT !
   ['] FWD-NE-LIT k LABEL:FWD-NE-LIT-XT !
   ['] FWD-GE k LABEL:FWD-GE-XT !
   ['] FWD-CC k LABEL:FWD-CC-XT !
   ['] BACK-JUMP k LABEL:BACK-JUMP-XT !
   ['] BACK-ZERO k LABEL:BACK-ZERO-XT !
   ['] BACK-CC k LABEL:BACK-CC-XT !
   ['] RESOLVE k LABEL:RESOLVE-XT !
   ['] ENTRY-EQ k LABEL:ENTRY-EQ-XT !
   ['] LOOP-NEXT k LABEL:LOOP-NEXT-XT !
   ['] LOOP-STEP k LABEL:LOOP-STEP-XT !
   ['] UNIT-RESET k PLACE:UNIT-RESET-XT !
   ['] HEAD k PLACE:HEAD-XT !
   ['] PROLOGUE k PLACE:PROLOGUE-XT !
   ['] EPILOGUE k PLACE:EPILOGUE-XT !
   ['] UNIT-PUT k PLACE:UNIT-PUT-XT !
   ['] ADR-PUT k PLACE:ADR-PUT-XT !
   ['] BRANCH-LEN k PLACE:BRANCH-LEN-XT !
   ['] BRANCH-PUT k PLACE:BRANCH-PUT-XT ! ;

CTARGET-ARCH:X86-64 ' FILL-SLOT EMIT-PROVIDE

;using
;using
;package
;package
