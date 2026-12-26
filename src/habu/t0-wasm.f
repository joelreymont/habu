\ t0-wasm.f - the Wasm generator of the tier 0 compiler, part WASM of package
\ COMP.
\
\ Implements the straight-line, control, return-stack and loop EMIT- operations;
\ this file holds only Wasm encodings and local choices. The callback stub and
\ fused multiply-add cells stay unset.
\
\ THE SITES. A call or tail site is `call` and a padded five-byte u32 function
\ index, zero here; an address site is `i64.const` and a padded ten-byte s64
\ holding the host value, zero for a quotation's; each field starts one byte
\ past the site's offset. A Wasm body is never placed at a host address, so a
\ site naming a function of its own emission, a quotation's address or a self
\ call, names it by its offset from byte 0; no host address is that small. The
\ does> patch slot is six bytes: `drop; i32.const 0; nop; nop; nop` (no clause,
\ status 0), or `call` and a padded five-byte function index.
\
\ CONTROL. A Wasm branch names an enclosing block by depth, so every open source
\ structure is one open block of the empty type, an entry in CF-KIND; a
\ branch's depth is the count of entries above its target. A `begin` is a
\ `loop` and a `while` an `if` inside it: `begin A while B repeat` is
\ `loop A <flag> if B br 1 end end`, and `begin A while B while C repeat D then`
\ is `loop A <flag> if B <flag> if C br 2 end D end end`. A back branch makes
\ its LOOP a LOOP-DONE, whose `end` CLOSE-DONE writes once it is innermost.
\ A DO level is a `block` around a `loop`: `leave` and the `?do` entry branch to
\ the block, and LOOP-CLOSE pops the frame after both ends.
\
\ RECORDS. A unit's frame slots are Wasm locals with no address, so its reading
\ quotations' records take cells on the return stack at the unit's entry, and
\ each return gives them back; a throw does not, and catch restores the depth.

require src/lib/error.f
require src/lib/heap.f
require src/lib/span.f
require src/lib/vector.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/arch/wasm/leb.f
require src/arch/wasm/profile.f
require src/arch/wasm/code.f
require src/compiler/target.f
require src/compiler/native/emission.f
require src/habu/t0-emit.f
require src/habu/t0-place.f

package COMP
package WASM
using WCODE
using PLACE

15 constant NVREG                    \ integer vregs, i64 locals
16 constant NFREG                    \ float vregs, f64 locals

\ ---- the Wasm bytes ------------------------------------------------------------
8 constant CELL-BYTES

\ Locals: ctx (the unit's parameter), SP (the data stack pointer), AT (a return
\ or loop word's address), ENV (the record a reading quotation was called with),
\ REC (this unit's records), the integer vregs, CA and CB (the last compare),
\ frame slot k, then float vregs 0 .. NFLOAT - 1, the unit's own count of them,
\ none in a unit that names no float vreg. A frame slot is an i64 whatever class
\ stored it. The float locals follow the frame, which is final only once CLOSE
\ has cut the unread stores, so each float local's index is a padded five-byte
\ field HEAD writes.
0 constant L-CTX
1 constant L-SP
2 constant L-AT
3 constant L-ENV
4 constant L-REC
5 constant L-VREG
20 constant L-CA
21 constant L-CB
22 constant L-SLOT
17 constant FIXED-I64                \ the i64 locals before the frame

\ ---- the sink ------------------------------------------------------------------
variable NFLOAT                       \ the unit's float vregs named: highest + 1
DYNAMIC-BUFFER FSITE-AT n             \ each float local index field's offset
variable NFSITE
DYNAMIC-BUFFER CF-KIND n              \ the open blocks' kinds, innermost last
DYNAMIC-BUFFER CF-ENTRY n             \ at a DO-HEAD: its `?do` compare's offset, or -1
variable CF-N

10 constant LEB-MOST
LEB-MOST BUFFER: LEB-ROOM             \ a shortest LEB before it is appended

: SINK ( -- ^VEC:vector<u8> ) RAW ;

\ An encoder X+ appends to the buffer it is given, X, to SINK.
: B+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :} v >U8 buf VEC:PUSH c! ;
: B, ( n -- ) SINK B+ ;

: SCRATCH ( -- SPAN:span<u8> ) LEB-ROOM LEB-MOST SPAN:MAKE ;

: LEB+ ( n ^VEC:vector<u8> -- ) {: u:n buf:^ :}
   LEB-ROOM u >str buf VEC:APPEND ;
: LEB, ( n -- ) SINK LEB+ ;

: U32+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :} v SCRATCH WLEB:U32! buf LEB+ ;
: S32+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :} v SCRATCH WLEB:S32! buf LEB+ ;
: S64+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :} v SCRATCH WLEB:S64! buf LEB+ ;
: U32, ( n -- ) SINK U32+ ;
: S32, ( n -- ) SINK S32+ ;
: S64, ( n -- ) SINK S64+ ;

\ n bytes appended to SINK, zero.
: GROW ( n -- SPAN:span<u8> ) {: k:n :}
   HERE-OFF {: at:n :}
   SINK at k + VEC:ENSURE-N
   SINK VEC:SPAN at SPAN:SKIP ;

: PAD32, ( n -- ) 5 GROW WLEB:U32-PAD! drop ;
: PAD64, ( n -- ) 10 GROW WLEB:S64-PAD! drop ;

: GET+ ( n ^VEC:vector<u8> -- ) {: k:n buf:^ :} OP-LOCAL-GET buf B+  k buf U32+ ;
: SET+ ( n ^VEC:vector<u8> -- ) {: k:n buf:^ :} OP-LOCAL-SET buf B+  k buf U32+ ;
: I32+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :} OP-I32-CONST buf B+  v buf S32+ ;
: I64+ ( n ^VEC:vector<u8> -- ) {: v:n buf:^ :} OP-I64-CONST buf B+  v buf S64+ ;
: GET, ( n -- ) SINK GET+ ;
: SET, ( n -- ) SINK SET+ ;
: I32, ( n -- ) SINK I32+ ;
: I64, ( n -- ) SINK I64+ ;
: OPENER, ( n -- ) B, EMPTY-TYPE B, ;
: END, ( -- ) OP-END B, ;

\ A load or a store: the opcode, its alignment's exponent, its offset.
: MEM+ ( n n n ^VEC:vector<u8> -- ) {: o:n al:n off:n buf:^ :}
   o buf B+  al buf U32+  off buf U32+ ;
: MEM, ( n n n -- ) SINK MEM+ ;

\ f64.const's operand: the eight bytes, low first.
: F64, ( n -- ) {: v:n :}
   8 0 ?do  v i 8 * rshift $FF and B,  loop ;

\ An integer vreg's local.
: REG ( vreg -- n )
   VREG>N {: k:n :}
   k 0 < k NVREG >= or if E-T0-OPERAND throw then
   k L-VREG + ;

\ A float vreg's number among the float vregs.
: FREG ( vreg -- n )
   VREG>N NVREG - {: k:n :}
   k 0 < k NFREG >= or if E-T0-OPERAND throw then
   k ;

: GET-REG ( vreg -- ) REG GET, ;
: SET-REG ( vreg -- ) REG SET, ;

\ Float vreg k's local index field, holding k until HEAD adds the first float
\ local's index.
: FSITE, ( n -- ) {: k:n :}
   NFSITE @ {: j:n :}
   j 1 + FSITE-AT-RESERVE
   HERE-OFF j FSITE-AT !  j 1 + NFSITE !
   k 1 + NFLOAT @ max NFLOAT !
   k PAD32, ;

: FGET, ( vreg -- ) FREG  OP-LOCAL-GET B,  FSITE, ;
: FSET, ( vreg -- ) FREG  OP-LOCAL-SET B,  FSITE, ;

\ A vreg of either class (the seam's THE CLASSES).
: GET-V ( vreg -- ) dup FLOAT? if FGET, exit then GET-REG ;
: SET-V ( vreg -- ) dup FLOAT? if FSET, exit then SET-REG ;

\ The operand stack's top, of class sfl, becomes the same bits in class dfl.
: RECLASS ( bool bool -- ) {: sfl:bool dfl:bool :}
   sfl dfl xor 0= if exit then
   sfl if OP-I64-REINTERPRET-F64 else OP-F64-REINTERPRET-I64 then B, ;

\ SP, the offset of the data stack's top cell in its region, is loaded from the
\ context at a unit's start and after each call; SYNC alone writes the context's top.
: SP@+ ( ^VEC:vector<u8> -- ) {: buf:^ :}
   L-CTX buf GET+  OP-I32-LOAD ALIGN-32 WPROF:CTX-STACK-TOP buf MEM+  L-SP buf SET+ ;
: SP@, ( -- ) SINK SP@+ ;

: SYNC ( -- )
   L-CTX GET,  L-SP GET,  OP-I32-STORE ALIGN-32 WPROF:CTX-STACK-TOP MEM, ;

\ Cell k is t0.f's, cell -1 the top, at SP + 8(-1-k). CELL-AT, answers the memarg
\ offset; a memarg offset is unsigned, so for k >= 0 it subtracts 8(k+1) from SP.
: CELL-AT, ( n -- n ) {: k:n :}
   L-SP GET,
   k 0< if  k 1 + negate CELL-BYTES *  WPROF:STACK-BASE +  exit then
   k 1 + CELL-BYTES * I32,  OP-I32-SUB B,  WPROF:STACK-BASE ;

: LD64+ ( n ^VEC:vector<u8> -- ) {: off:n buf:^ :} OP-I64-LOAD ALIGN-64 off buf MEM+ ;
: ST64+ ( n ^VEC:vector<u8> -- ) {: off:n buf:^ :} OP-I64-STORE ALIGN-64 off buf MEM+ ;
: LD64, ( n -- ) SINK LD64+ ;
: ST64, ( n -- ) SINK ST64+ ;

\ A stack's top is an i64 in the DATA cell c native code keeps it in; for the
\ return and loop stacks, the offset in its region of the top cell or frame.
: TOP@+ ( n ^VEC:vector<u8> -- ) {: c:n buf:^ :} c buf I32+  0 buf LD64+ ;
: TOP@, ( n -- ) SINK TOP@+ ;

: TOP+!+ ( n n ^VEC:vector<u8> -- ) {: c:n k:n buf:^ :}
   c buf I32+  c buf TOP@+  k buf I64+  OP-I64-ADD buf B+  0 buf ST64+ ;
: TOP+!, ( n n -- ) SINK TOP+!+ ;

\ A cell's load or store at memarg offset off, as an f64 when fl, else an i64.
: LD-AS ( bool n -- ) {: fl:bool off:n :}
   fl if OP-F64-LOAD else OP-I64-LOAD then ALIGN-64 off MEM, ;
: ST-AS ( bool n -- ) {: fl:bool off:n :}
   fl if OP-F64-STORE else OP-I64-STORE then ALIGN-64 off MEM, ;

\ ---- the body ----------------------------------------------------------------
: REC-RELEASE ( -- )
   REC-CELLS @ 0= if exit then
   RTOP-AT REC-CELLS @ CELL-BYTES * TOP+!, ;

\ Status 0 is a return.
: RETURN ( -- )
   REC-RELEASE  SYNC  0 I32,  OP-RETURN B, ;

\ Every path of a unit leaves by RETURN or TAIL, so the closing `unreachable`
\ makes the fall-through valid whatever precedes it.
: END-UNIT ( -- ) OP-UNREACHABLE B,  END,  PLACE:CLOSE ;

\ The return is the does> patch slot over the context: the link writes a call of
\ the clause there, which runs with it, and its status is the unit's. Nothing after
\ the slot is cut or inserted, so it ends as far before OUT's end as before RAW's.
: SLOT-CLOSE ( -- )
   REC-RELEASE  SYNC  L-CTX GET,
   HERE-OFF {: at:n :}
   OP-DROP B,  0 I32,  OP-NOP B,  OP-NOP B,  OP-NOP B,
   OP-RETURN B,
   END-UNIT
   OUT-OFF  HERE-OFF at -  -  EMIT-PATCH-SLOT! ;

\ A Wasm body is never placed at a host address.
: PATCH ( n -- ) drop E-COMP-STATE throw ;

: IMM? ( n -- bool ) drop true ;

\ ---- values ------------------------------------------------------------------
: LIT ( n vreg -- ) {: v:n d:vreg :}
   d FLOAT? if OP-F64-CONST B,  v F64, else v I64, then
   d SET-V ;

: ADDR ( n vreg n -- ) {: v:n d:vreg kind:n :}
   HERE-OFF kind v PEND+
   OP-I64-CONST B,  v PAD64,  d SET-REG ;

: ADDR-DATA ( n vreg -- ) NEMIT:ADDR-DATA ADDR ;

: ADDR-CODE ( n vreg -- ) NEMIT:ADDR-CODE ADDR ;

\ ADR-PUT files the site once unit n's offset is known.
: ADDR-QUOT ( n vreg -- ) {: n:n d:vreg :}
   HERE-OFF ADDR-QUOT-KIND n PEND+
   OP-I64-CONST B,  0 PAD64,  d SET-REG ;

: SPILL ( vreg n -- ) {: s:vreg k:n :}
   k CELL-AT, {: off:n :}  s GET-V  s FLOAT? off ST-AS ;

: SPILL-LIT ( n n -- ) {: v:n k:n :}
   k CELL-AT, {: off:n :}  v I64,  off ST64, ;

: FILL ( vreg n -- ) {: d:vreg k:n :}
   k CELL-AT, {: off:n :}  d FLOAT? off LD-AS  d SET-V ;

\ The top moves k cells up: SP falls 8k bytes.
: DSP+ ( n -- ) {: k:n :}
   k 0= if exit then
   L-SP GET,  k CELL-BYTES * negate I32,  OP-I32-ADD B,  L-SP SET, ;

\ The move comes first, so the cell stored lies at or past SP and needs no
\ subtraction.
: PUSH ( vreg n -- ) {: s:vreg k:n :}
   k DSP+  s k negate SPILL ;

: PUSH-LIT ( n n -- ) {: v:n k:n :}
   k DSP+  v k negate SPILL-LIT ;

\ The load comes first, for the same reason.
: POP ( vreg n -- ) {: d:vreg k:n :}
   d k negate FILL  k negate DSP+ ;

\ A copy across the classes is a reinterpret, which keeps every bit.
: MOV ( vreg vreg -- ) {: d:vreg s:vreg :}
   s GET-V  s FLOAT? d FLOAT? RECLASS  d SET-V ;

: BASE ( vreg -- ) WPROF:DATA-VA I64,  SET-REG ;

\ Through the operand stack; across the classes each value is reinterpreted.
: EXCHANGE ( vreg vreg -- ) {: a:vreg b:vreg :}
   a FLOAT? {: afl:bool :}  b FLOAT? {: bfl:bool :}
   a GET-V  afl bfl RECLASS  b GET-V  bfl afl RECLASS  a SET-V  b SET-V ;

\ The store takes the operand stack back to where it began, so CLOSE may cut it.
: SLOT-STORE ( vreg n -- ) {: s:vreg k:n :}
   HERE-OFF {: at:n :}
   s GET-V  s FLOAT? false RECLASS  k L-SLOT + SET,
   k at STORE-SITE ;

: SLOT-LOAD ( vreg n -- ) {: d:vreg k:n :}
   k LOAD-SITE
   k L-SLOT + GET,  false d FLOAT? RECLASS  d SET-V ;

\ ---- arithmetic --------------------------------------------------------------
: ALU-OP ( alu -- n )
   ALU>N {: k:n :}
   k 0 = if OP-I64-ADD exit then
   k 1 = if OP-I64-SUB exit then
   k 2 = if OP-I64-AND exit then
   k 3 = if OP-I64-OR exit then
   k 4 = if OP-I64-XOR exit then
   E-T0-OPERAND throw ;

\ Wasm masks a shift count to six bits.
: SHIFT-OP ( shifter -- n )
   SHIFTER>N {: k:n :}
   k 0 = if OP-I64-SHL exit then
   k 1 = if OP-I64-SHR-U exit then
   E-T0-OPERAND throw ;

: COND ( cc -- n )
   CC>N {: k:n :}
   k 0 = if OP-I64-EQ exit then
   k 1 = if OP-I64-NE exit then
   k 2 = if OP-I64-LT-S exit then
   k 3 = if OP-I64-GE-S exit then
   k 4 = if OP-I64-LE-S exit then
   k 5 = if OP-I64-GT-S exit then
   E-T0-OPERAND throw ;

: REG-OP ( vreg vreg n -- ) {: d:vreg s:vreg o:n :}
   d GET-REG  s GET-REG  o B,  d SET-REG ;

: LIT-OP ( vreg n n -- ) {: d:vreg v:n o:n :}
   d GET-REG  v I64,  o B,  d SET-REG ;

: OP ( vreg vreg alu -- ) ALU-OP REG-OP ;
: OP-LIT ( vreg n alu -- ) ALU-OP LIT-OP ;
: SHIFT ( vreg vreg shifter -- ) SHIFT-OP REG-OP ;

: ADD-LIT ( vreg vreg n -- ) {: d:vreg a:vreg v:n :}
   a GET-REG  v I64,  OP-I64-ADD B,  d SET-REG ;

: SHIFT-LIT ( vreg n shifter -- ) {: d:vreg v:n o:shifter :}
   d  v 63 and  o SHIFT-OP LIT-OP ;

: MULX ( vreg vreg -- ) OP-I64-MUL REG-OP ;
: MUL-LIT ( vreg n -- ) OP-I64-MUL LIT-OP ;

\ v is neither 0 nor -1, so neither traps; both truncate toward zero.
: DIV-LIT ( vreg n -- ) OP-I64-DIV-S LIT-OP ;
: MOD-LIT ( vreg n -- ) OP-I64-REM-S LIT-OP ;

: NEG ( vreg -- ) {: d:vreg :}
   0 I64,  d GET-REG  OP-I64-SUB B,  d SET-REG ;

: NOT ( vreg -- ) -1 OP-I64-XOR LIT-OP ;
: CLZ ( vreg -- ) {: d:vreg :}  d GET-REG  OP-I64-CLZ B,  d SET-REG ;
: CTZ ( vreg -- ) {: d:vreg :}  d GET-REG  OP-I64-CTZ B,  d SET-REG ;

\ select answers d where the condition holds, else s.
: MINMAX ( vreg vreg cc -- ) {: d:vreg s:vreg c:cc :}
   d GET-REG  s GET-REG
   d GET-REG  s GET-REG  c COND B,
   OP-SELECT B,  d SET-REG ;

\ The compare copies its operands into CA and CB: the moves before its reader
\ may overwrite the vregs, and none of them writes CA or CB.
: CMP ( vreg vreg -- ) {: a:vreg b:vreg :}
   a GET-REG  L-CA SET,  b GET-REG  L-CB SET, ;

: CMP-LIT ( vreg n -- ) {: a:vreg v:n :}
   a GET-REG  L-CA SET,  v I64,  L-CB SET, ;

\ Over 0, a and b on the Wasm stack: 0 minus the zero-extended i32 condition
\ compare op answers, -1 when it holds, else 0.
: FLAG-END ( vreg n -- ) {: d:vreg op:n :}
   op B,  OP-I64-EXTEND-I32-U B,  OP-I64-SUB B,  d SET-REG ;

: FLAG ( vreg vreg vreg cc -- ) {: d:vreg a:vreg b:vreg c:cc :}
   0 I64,  a GET-REG  b GET-REG  d c COND FLAG-END ;

: FLAG-LIT ( vreg vreg n cc -- ) {: d:vreg a:vreg v:n c:cc :}
   0 I64,  a GET-REG  v I64,  d c COND FLAG-END ;

\ ---- floats --------------------------------------------------------------------
\ The operands are float vregs, f64 locals the operation reads straight.

: FCC-CODE ( fcc -- n )
   MATCH fcc
      lt OF OP-F64-LT ENDOF
      gt OF OP-F64-GT ENDOF
      eq OF OP-F64-EQ ENDOF
      le OF OP-F64-LE ENDOF
      ge OF OP-F64-GE ENDOF
   ;MATCH ;

\ The bare Wasm operation: a NaN it makes or passes is the engine's (docs/xcomp.md
\ "The NaN an operation makes").
: FOP ( vreg vreg fop -- ) {: d:vreg s:vreg o:fop :}
   d FGET,
   o MATCH fop
      add OF s FGET,  OP-F64-ADD B, ENDOF
      sub OF s FGET,  OP-F64-SUB B, ENDOF
      mul OF s FGET,  OP-F64-MUL B, ENDOF
      div OF s FGET,  OP-F64-DIV B, ENDOF
      sqrt OF OP-F64-SQRT B, ENDOF
      neg OF OP-F64-NEG B, ENDOF
      abs OF OP-F64-ABS B, ENDOF
   ;MATCH
   d FSET, ;

\ The flag d is an integer vreg.
: FFLAG ( vreg vreg vreg fcc -- ) {: d:vreg a:vreg b:vreg c:fcc :}
   0 I64,  a FGET,  b FGET,  d c FCC-CODE FLAG-END ;

: INT>FLOAT ( vreg vreg -- ) {: d:vreg s:vreg :}
   s GET-REG  OP-F64-CONVERT-I64-S B,  d FSET, ;

\ The truncation saturates at both ends and answers 0 for a NaN.
: FLOAT>INT ( vreg vreg -- ) {: d:vreg s:vreg :}
   s FGET,  OP-MISC B,  MISC-I64-TRUNC-SAT-F64-S U32,  d SET-REG ;

\ F32's widen and narrow; a NaN's sign and payload are the engine's.
: F32>FLOAT ( vreg vreg -- ) {: d:vreg s:vreg :}
   s GET-REG  OP-I32-WRAP-I64 B,  OP-F32-REINTERPRET-I32 B,
   OP-F64-PROMOTE-F32 B,  d FSET, ;
: FLOAT>F32 ( vreg vreg -- ) {: d:vreg s:vreg :}
   s FGET,  OP-F32-DEMOTE-F64 B,  OP-I32-REINTERPRET-F32 B,
   OP-I64-EXTEND-I32-U B,  d SET-REG ;

\ ---- memory ------------------------------------------------------------------
\ A load or store adds its offset to the base without wrapping at 32 bits, so a
\ negative base would trap. Nothing lives below CTX-BASE, so a valid address less
\ an offset under CTX-BASE is above 0.
: DISP? ( n width -- bool ) drop {: off:n :}
   off 0 >= off WPROF:CTX-BASE < and ;

\ A cell's value vreg is of either class; a narrower one's is integer.
: LOAD ( vreg vreg n width -- ) {: d:vreg a:vreg off:n w:width :}
   a GET-REG  OP-I32-WRAP-I64 B,
   w WIDTH>N {: n:n :}
   n 8 = if d FLOAT? off LD-AS  d SET-V exit then
   n 1 = if OP-I64-LOAD8-U ALIGN-8 off MEM, then
   n 2 = if OP-I64-LOAD16-U ALIGN-8 off MEM, then
   n 4 = if OP-I64-LOAD32-U ALIGN-8 off MEM, then
   d SET-REG ;

: STORE ( vreg vreg n width -- ) {: s:vreg a:vreg off:n w:width :}
   a GET-REG  OP-I32-WRAP-I64 B,
   w WIDTH>N {: n:n :}
   n 8 = if s GET-V  s FLOAT? off ST-AS exit then
   s GET-REG
   n 1 = if OP-I64-STORE8 ALIGN-8 off MEM, then
   n 2 = if OP-I64-STORE16 ALIGN-8 off MEM, then
   n 4 = if OP-I64-STORE32 ALIGN-8 off MEM, then ;

\ A module runs one task: each atomic is the plain access, and a barrier is
\ none.
: ADDR, ( vreg -- ) GET-REG  OP-I32-WRAP-I64 B, ;

: ATOMIC-FETCH ( vreg vreg -- ) {: d:vreg a:vreg :}
   a ADDR,  OP-I64-LOAD ALIGN-64 0 MEM,  d SET-REG ;

: ATOMIC-FETCH32 ( vreg vreg -- ) {: d:vreg a:vreg :}
   a ADDR,  OP-I64-LOAD32-U ALIGN-32 0 MEM,  d SET-REG ;

: ATOMIC-STORE ( vreg vreg -- ) {: s:vreg a:vreg :}
   a ADDR,  s GET-REG  OP-I64-STORE ALIGN-64 0 MEM, ;

: ATOMIC-STORE32 ( vreg vreg -- ) {: s:vreg a:vreg :}
   a ADDR,  s GET-REG  OP-I64-STORE32 ALIGN-32 0 MEM, ;

: ATOMIC-ADD ( vreg vreg -- ) {: n:vreg a:vreg :}
   a ADDR,  n GET-REG
   a ADDR,  OP-I64-LOAD ALIGN-64 0 MEM,  OP-LOCAL-TEE B,  n REG U32,
   OP-I64-ADD B,  OP-I64-STORE ALIGN-64 0 MEM, ;

: ATOMIC-CAS ( vreg vreg vreg -- ) {: e:vreg w:vreg a:vreg :}
   e GET-REG
   a ADDR,  OP-I64-LOAD ALIGN-64 0 MEM,  OP-LOCAL-TEE B,  e REG U32,
   OP-I64-EQ B,  OP-IF OPENER,
      a ADDR,  w GET-REG  OP-I64-STORE ALIGN-64 0 MEM,
   END, ;

: BARRIER ( -- ) ;

\ ---- calls -------------------------------------------------------------------
: CALL-SITE ( n n n -- ) {: kind:n to:n loc:n :}
   SYNC  L-CTX GET,
   HERE-OFF kind to loc PCALL+
   OP-CALL B,  0 PAD32, ;

\ A nonzero status propagates the throw with the context's top where the
\ throw left it.
: RETURNED ( -- )
   OP-IF OPENER,  1 I32,  OP-RETURN B,  END,
   SP@, ;

: CALL ( n n -- ) {: to:n loc:n :}
   NEMIT:CALL to loc CALL-SITE  RETURNED ;

\ A unit of this emission is called at its function's offset; PLACE files a
\ site to a unit not yet begun once it begins (UNIT-PUT). A begun unit's site
\ is filed in order with the unit's other calls, which an object holds ascending.
: UNIT-SITE ( n bool -- ) {: u:n tail:bool :}
   u N-UNITS @ < if
      tail if NEMIT:TAIL else NEMIT:CALL then  u EMIT-UNIT  0 CALL-SITE exit
   then
   SYNC  L-CTX GET,
   HERE-OFF u tail UNIT+
   OP-CALL B,  0 PAD32, ;

: CALL-UNIT ( n -- ) false UNIT-SITE  RETURNED ;

: TAIL-UNIT ( n -- ) true UNIT-SITE  OP-RETURN B, ;

\ x's upper half, an i32.
: HIGH, ( vreg -- ) GET-REG  32 I64,  OP-I64-SHR-U B,  OP-I32-WRAP-I64 B, ;

\ x's lower half is a table slot when its upper half is 0; at $80000000 it is a reading
\ quotation's record, which goes to ctx's env, its cell 0 the slot; any other traps.
: XT-CALL ( vreg -- ) {: x:vreg :}
   SYNC  L-CTX GET,
   x HIGH,  OP-IF B,  I32 B,
      x HIGH,  -2147483648 I32,  OP-I32-NE B,          \ $80000000 as i32.const's signed operand
      OP-IF OPENER,  OP-UNREACHABLE B,  END,
      L-CTX GET,  x ADDR,  OP-I32-STORE ALIGN-32 WPROF:CTX-ENV MEM,
      x ADDR,  OP-I32-LOAD ALIGN-32 0 MEM,
   OP-ELSE B,
      x ADDR,
   END,
   OP-CALL-INDIRECT B,  INDIRECT-TYPE U32,  TABLE0 B,
   OP-IF OPENER,  1 I32,  OP-RETURN B,  END,
   SP@, ;

\ The callee's status is this unit's.
: TAIL ( n n -- ) {: to:n loc:n :}
   NEMIT:TAIL to loc CALL-SITE
   OP-RETURN B, ;

\ ---- control -----------------------------------------------------------------
0 constant CF-IF
1 constant CF-LOOP
2 constant CF-LOOP-DONE
3 constant CF-CASE
4 constant CF-DO
5 constant CF-DO-HEAD

: CF-PUSH ( n -- ) {: kind:n :}
   CF-N @ {: k:n :}
   k 1 + CF-KIND-RESERVE
   kind k CF-KIND !
   k 1 + CF-N ! ;

: CF-POP ( -- ) CF-N @ 1 - CF-N ! ;

\ The index of the innermost open entry of kind.
: CF-FIND ( n -- n ) {: kind:n :}
   CF-N @ 1 -
   begin dup 0 >= if dup CF-KIND @ kind <> else false then while 1 - repeat
   dup 0 < if E-T0-OPERAND throw then ;

: DEPTH-OF ( n -- n ) CF-FIND  CF-N @ 1 -  swap - ;

: MARK-DONE ( -- ) CF-LOOP CF-FIND {: k:n :}  CF-LOOP-DONE k CF-KIND ! ;

: CLOSE-DONE ( -- )
   begin CF-N @ 0 > if CF-N @ 1 - CF-KIND @ CF-LOOP-DONE = else false then
   while END, CF-POP repeat ;

: BR, ( n -- ) OP-BR B, U32, ;
: BR-IF, ( n -- ) OP-BR-IF B, U32, ;
: ARM, ( -- ) OP-IF OPENER,  CF-IF CF-PUSH ;

\ Condition c of the last compare, as an i32.
: TEST, ( cc -- ) {: c:cc :}
   L-CA GET,  L-CB GET,  c COND B, ;

: IF, ( vreg -- ) GET-REG  OP-I64-EQZ B,  OP-I32-EQZ B,  ARM, ;
: IF-CC, ( cc -- ) TEST,  ARM, ;
\ Structured control needs the `else` even after a dead first arm.
: ELSE, ( bool -- ) drop  OP-ELSE B, ;
: THEN, ( -- ) END,  CF-POP  CLOSE-DONE ;
: BEGIN, ( -- ) OP-LOOP OPENER,  CF-LOOP CF-PUSH ;

: REPEAT, ( -- )
   CF-LOOP DEPTH-OF BR,  END,  CF-POP  MARK-DONE  CLOSE-DONE ;

: UNTIL, ( vreg -- )
   GET-REG  OP-I64-EQZ B,  CF-LOOP DEPTH-OF BR-IF,  MARK-DONE  CLOSE-DONE ;

: UNTIL-CC, ( cc -- )
   CC-NOT TEST,  CF-LOOP DEPTH-OF BR-IF,  MARK-DONE  CLOSE-DONE ;

: AGAIN, ( -- ) CF-LOOP DEPTH-OF BR,  MARK-DONE  CLOSE-DONE ;
: CASE, ( -- ) OP-BLOCK OPENER,  CF-CASE CF-PUSH ;

: OF, ( vreg vreg -- ) {: s:vreg v:vreg :}
   s GET-REG  v GET-REG  OP-I64-EQ B,  ARM, ;

: OF-LIT ( vreg n -- ) {: s:vreg v:n :}
   s GET-REG  v I64,  OP-I64-EQ B,  ARM, ;

: ENDOF, ( bool -- )
   if CF-CASE DEPTH-OF BR, then
   END,  CF-POP  CLOSE-DONE ;
: ENDCASE, ( -- ) END,  CF-POP  CLOSE-DONE ;

\ ---- the return stack ----------------------------------------------------------
\ One task: the stacks are WPROF's fixed regions.

\ AT becomes the return stack's top, the offset of its top cell.
: RTOP+ ( ^VEC:vector<u8> -- ) {: buf:^ :}
   RTOP-AT buf TOP@+  OP-I32-WRAP-I64 buf B+  L-AT buf SET+ ;
: RTOP ( -- ) SINK RTOP+ ;

\ AT moves down k bytes, wrapping below 0.
: AT-+ ( n ^VEC:vector<u8> -- ) {: k:n buf:^ :}
   L-AT buf GET+  k buf I32+  OP-I32-SUB buf B+  L-AT buf SET+ ;
: AT-, ( n -- ) SINK AT-+ ;

: AT-STORE ( vreg n -- ) {: s:vreg off:n :}
   L-AT GET,  s GET-REG  OP-I64-STORE ALIGN-64 off MEM, ;

: AT-LOAD ( vreg n -- ) {: d:vreg off:n :}
   L-AT GET,  OP-I64-LOAD ALIGN-64 off MEM,  d SET-REG ;

\ The memory offset of the cell k cells above AT on the return stack.
: RCELL ( n -- n ) CELL-BYTES *  WPROF:RETURN-BASE + ;

: TOR ( ^vreg n -- ) {: p:^ n:n :}
   RTOP  n CELL-BYTES * AT-,
   n 0 ?do  p i VREG-AT  n 1 - i - RCELL AT-STORE  loop
   RTOP-AT n CELL-BYTES * negate TOP+!, ;

: RFROM ( ^vreg n -- ) {: p:^ n:n :}
   RTOP
   n 0 ?do  p i VREG-AT  n 1 - i - RCELL AT-LOAD  loop
   RTOP-AT n CELL-BYTES * TOP+!, ;

: RFETCH ( ^vreg n n -- ) {: p:^ n:n k:n :}
   RTOP
   n 0 ?do  p i VREG-AT  n k + 1 - i - RCELL AT-LOAD  loop ;

\ ---- records -------------------------------------------------------------------
\ TOR's entry: REC is the offset of the n cells taken. Its first cell is stored
\ at once: a recursion before the record's stores would run the offset past its
\ base.
: TAKE+ ( n ^VEC:vector<u8> -- ) {: n:n buf:^ :}
   buf RTOP+  n CELL-BYTES * buf AT-+
   L-AT buf GET+  0 buf I64+  OP-I64-STORE ALIGN-64 0 RCELL buf MEM+
   L-AT buf GET+  L-REC buf SET+
   RTOP-AT n CELL-BYTES * negate buf TOP+!+ ;

\ ctx's env holds the record only until the unit's first call.
: ENV-OPEN ( -- )
   BODY-EMPTY  1 ENV !
   L-CTX GET,  OP-I32-LOAD ALIGN-32 WPROF:CTX-ENV MEM,  L-ENV SET, ;

: REC-STORE ( vreg n -- ) {: s:vreg n:n :}
   L-REC GET,  s GET-V  s FLOAT? n RCELL ST-AS ;

\ The record's address in the lower half, $80000000 in the upper.
: REC-QUOT ( n vreg -- ) {: n:n d:vreg :}
   L-REC GET,  OP-I64-EXTEND-I32-U B,
   $8000000000000000 n RCELL + I64,  OP-I64-ADD B,  d SET-REG ;

: ENV-LOAD ( vreg n -- ) {: d:vreg n:n :}
   ENV @ 0= if E-T0-UNIT throw then
   L-ENV GET,  d FLOAT? n CELL-BYTES * LD-AS  d SET-V ;

\ ---- loops ---------------------------------------------------------------------
0 constant INDEX-OFF
8 constant LIMIT-OFF

\ AT becomes the loop stack's top, the offset of the innermost frame.
: LTOP ( -- ) LTOP-AT TOP@,  OP-I32-WRAP-I64 B,  L-AT SET, ;

\ AT becomes the loop top; answers the memory offset of field off of the frame
\ k levels out of the innermost.
: FRAME ( n n -- n ) {: k:n off:n :}
   LTOP  k STACK-ABI:LOOP-FRAME-BYTES *  off +  WPROF:LOOP-BASE + ;

: LIMIT, ( -- ) L-AT GET,  OP-I64-LOAD ALIGN-64 WPROF:LOOP-BASE LIMIT-OFF + MEM, ;

: LOOP-PUSH ( vreg vreg -- ) {: s:vreg l:vreg :}
   LTOP  STACK-ABI:LOOP-FRAME-BYTES AT-,
   s WPROF:LOOP-BASE INDEX-OFF + AT-STORE  l WPROF:LOOP-BASE LIMIT-OFF + AT-STORE
   LTOP-AT STACK-ABI:LOOP-FRAME-BYTES negate TOP+!, ;

: LOOP-POP ( -- ) LTOP-AT STACK-ABI:LOOP-FRAME-BYTES TOP+!, ;
: LOOP-I ( vreg -- ) 0 INDEX-OFF FRAME AT-LOAD ;
: LOOP-J ( vreg -- ) 1 INDEX-OFF FRAME AT-LOAD ;

: HEAD-PUSH ( n -- ) {: at:n :}
   CF-N @ {: k:n :}
   k 1 + CF-ENTRY-RESERVE
   at k CF-ENTRY !
   OP-LOOP OPENER,  CF-DO-HEAD CF-PUSH ;

: LOOP-OPEN ( vreg vreg bool -- ) {: s:vreg l:vreg entry:bool :}
   OP-BLOCK OPENER,  CF-DO CF-PUSH
   entry if
      s GET-REG  l GET-REG  HERE-OFF  OP-I64-GE-S B,  0 BR-IF,
   else -1 then
   HEAD-PUSH ;

: LEAVE, ( -- ) CF-DO DEPTH-OF BR, ;

: LOOP-NEXT ( vreg -- ) {: t:vreg :}
   0 INDEX-OFF FRAME {: at:n :}
   t at AT-LOAD  t 1 OP-I64-ADD LIT-OP  t at AT-STORE
   t GET-REG  LIMIT,  OP-I64-LT-S B,  CF-DO-HEAD DEPTH-OF BR-IF, ;

\ `+loop` skips equal bounds only: its `?do` compare becomes i64.eq.
: ENTRY-EQ ( -- )
   CF-DO-HEAD CF-FIND CF-ENTRY @ {: at:n :}
   at 0 < if exit then
   OP-I64-EQ  SINK at VEC:AT c! ;

\ With t = index - limit before the step, the index crossed the boundary when
\ (t xor t + s) and (t xor s) is negative.
: LOOP-STEP ( vreg vreg -- ) {: s:vreg t:vreg :}
   0 INDEX-OFF FRAME {: at:n :}
   t at AT-LOAD  t GET-REG  LIMIT,  OP-I64-SUB B,  t SET-REG
   L-AT GET,  L-AT GET,  OP-I64-LOAD ALIGN-64 at MEM,  s GET-REG  OP-I64-ADD B,
   OP-I64-STORE ALIGN-64 at MEM,
   t GET-REG  t GET-REG  s GET-REG  OP-I64-ADD B,  OP-I64-XOR B,
   t GET-REG  s GET-REG  OP-I64-XOR B,  OP-I64-AND B,
   0 I64,  OP-I64-GE-S B,  CF-DO-HEAD DEPTH-OF BR-IF,
   ENTRY-EQ ;

: LOOP-CLOSE ( -- ) END,  CF-POP  END,  CF-POP  LOOP-POP  CLOSE-DONE ;

\ ---- PLACE's hooks -----------------------------------------------------------
: UNIT-RESET ( -- ) 0 NFLOAT !  0 NFSITE !  0 CF-N ! ;

: FLOAT-FIELDS ( -- )
   L-SLOT FRAME-CELLS @ + {: f0:n :}
   NFSITE @ 0 ?do
      RAW VEC:BYTES  i FSITE-AT @  WLEB:U32-PAD@ f0 +
      RAW VEC:SPAN  i FSITE-AT @  WLEB:U32-PATCH
   loop ;

\ A unit is a function (i32 ctx) -> (i32 status).
: LOCALS+ ( ^VEC:vector<u8> -- ) {: buf:^ :}
   NFLOAT @ 0 > if 3 else 2 then buf U32+
   4 buf U32+  I32 buf B+
   FIXED-I64 FRAME-CELLS @ + buf U32+  I64 buf B+
   NFLOAT @ 0 > if NFLOAT @ buf U32+  F64 buf B+ then ;

\ A Wasm unit has no machine frame: its head declares the locals, loads SP and
\ takes the records, and REC-RELEASE gives them back at each return.
: HEAD ( n ^VEC:vector<u8> -- ) nip {: buf:^ :}
   FLOAT-FIELDS
   buf LOCALS+  buf SP@+
   REC-CELLS @ 0 > if REC-CELLS @ buf TAKE+ then ;

: PROLOGUE ( n ^VEC:vector<u8> -- ) 2drop ;
: EPILOGUE ( n ^VEC:vector<u8> -- ) 2drop ;

\ The link writes the field: a quotation's address is its function's table slot.
: ADR-PUT ( n n -- ) {: at:n to:n :}  at NEMIT:ADDR-CODE to EMIT-ADDR-SITE+ ;

: UNIT-PUT ( n n bool -- ) {: at:n to:n tail:bool :}
   at  tail if NEMIT:TAIL else NEMIT:CALL then  to 0 EMIT-CALL-SITE+ ;

\ ---- the seam ----------------------------------------------------------------
: FILL-SLOT ( n -- )
   {: k:n :}
   NVREG NFREG + k EMIT-VREGS-N !
   NVREG k EMIT-IREGS-N !
   0 k EMIT-PASS-N !
   ['] PLACE:OPEN k EMIT-OPEN-XT !
   ['] PLACE:QUOT-OPEN k EMIT-QUOT-OPEN-XT !
   ['] PLACE:UNIT-OPEN k EMIT-UNIT-OPEN-XT !
   ['] ADDR-QUOT k EMIT-ADDR-QUOT-XT !
   ['] CALL-UNIT k EMIT-CALL-UNIT-XT !
   ['] TAIL-UNIT k EMIT-TAIL-UNIT-XT !
   ['] RETURN k EMIT-RETURN-XT !
   ['] END-UNIT k EMIT-CLOSE-XT !
   ['] SLOT-CLOSE k EMIT-SLOT-CLOSE-XT !
   ['] PLACE:BYTES k EMIT-BYTES-XT !
   ['] PATCH k EMIT-PATCH-XT !
   ['] LIT k EMIT-LIT-XT !
   ['] ADDR-DATA k EMIT-ADDR-DATA-XT !
   ['] ADDR-CODE k EMIT-ADDR-CODE-XT !
   ['] PUSH k EMIT-PUSH-XT !
   ['] PUSH-LIT k EMIT-PUSH-LIT-XT !
   ['] POP k EMIT-POP-XT !
   ['] SPILL k EMIT-SPILL-XT !
   ['] SPILL-LIT k EMIT-SPILL-LIT-XT !
   ['] FILL k EMIT-FILL-XT !
   ['] DSP+ k EMIT-DSP+-XT !
   ['] MOV k EMIT-MOV-XT !
   ['] BASE k EMIT-BASE-XT !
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
   ['] IMM? k EMIT-IMM?-XT !
   ['] FOP k EMIT-FOP-XT !
   ['] FFLAG k EMIT-FFLAG-XT !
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
   ['] XT-CALL k EMIT-EXECUTE-XT !
   ['] IF, k EMIT-IF,-XT !
   ['] ELSE, k EMIT-ELSE,-XT !
   ['] THEN, k EMIT-THEN,-XT !
   ['] BEGIN, k EMIT-BEGIN,-XT !
   ['] IF, k EMIT-WHILE,-XT !
   ['] REPEAT, k EMIT-REPEAT,-XT !
   ['] UNTIL, k EMIT-UNTIL,-XT !
   ['] IF-CC, k EMIT-IF-CC,-XT !
   ['] IF-CC, k EMIT-WHILE-CC,-XT !
   ['] UNTIL-CC, k EMIT-UNTIL-CC,-XT !
   ['] AGAIN, k EMIT-AGAIN,-XT !
   ['] CASE, k EMIT-CASE,-XT !
   ['] OF, k EMIT-OF,-XT !
   ['] OF-LIT k EMIT-OF-LIT-XT !
   ['] ENDOF, k EMIT-ENDOF,-XT !
   ['] ENDCASE, k EMIT-ENDCASE,-XT !
   ['] TOR k EMIT-TOR-XT !
   ['] RFROM k EMIT-RFROM-XT !
   ['] RFETCH k EMIT-RFETCH-XT !
   ['] LOOP-PUSH k EMIT-LOOP-PUSH-XT !
   ['] LOOP-POP k EMIT-LOOP-POP-XT !
   ['] LOOP-I k EMIT-LOOP-I-XT !
   ['] LOOP-J k EMIT-LOOP-J-XT !
   ['] LOOP-OPEN k EMIT-LOOP-OPEN-XT !
   ['] LEAVE, k EMIT-LEAVE,-XT !
   ['] LOOP-NEXT k EMIT-LOOP-NEXT-XT !
   ['] LOOP-STEP k EMIT-LOOP-STEP-XT !
   ['] LOOP-CLOSE k EMIT-LOOP-CLOSE-XT !
   ['] UNIT-RESET k PLACE:UNIT-RESET-XT !
   ['] HEAD k PLACE:HEAD-XT !
   ['] PROLOGUE k PLACE:PROLOGUE-XT !
   ['] EPILOGUE k PLACE:EPILOGUE-XT !
   ['] ADR-PUT k PLACE:ADR-PUT-XT !
   ['] UNIT-PUT k PLACE:UNIT-PUT-XT ! ;

CTARGET-ARCH:WASM ' FILL-SLOT EMIT-PROVIDE

;using
;using
;package
;package
