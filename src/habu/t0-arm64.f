\ t0-arm64.f - the arm64 emitter of the tier 0 compiler, part ARM64 of package
\ COMP.
\
\ Implements the EMIT- operations src/habu/t0-emit.f states for every target;
\ this file holds the arm64 encodings, register choices and the peephole.
\ FILL-SLOT stores its words into the EMIT- and src/habu/t0-label.f (LABEL)
\ cells for CTARGET-ARCH:AARCH64.
\
\ THE PEEPHOLE. The last words COPY, ADD-RR, an `and` of one run of ones, or a
\ run of SHIFT-LITs, which extends such an `and` just before it, are described
\ from PEEP-AT to the end of RAW while nothing follows them, and the next word
\ that overwrites their result rewrites them: an operation on a copy reads the
\ copy's source instead (SRC), the mask and shifts of one register become the
\ bitfield move FIELD-OUT writes, a left shift under an add becomes the add's
\ shifted operand, and a load into an add's sum takes the add's operands as base
\ and index. OP-LAST and STORE-LAST, after which no word reads their s or a,
\ rewrite them too: an add takes a left shift of its other operand as its
\ shifted operand, and a store to an add's sum takes the add's operands as base
\ and index. A head or a landing, where a path that did not run the words joins,
\ and a new unit forget them.
\
\ PLACE (src/habu/t0-place.f) places the units. A unit that calls (LINKED) or
\ binds a home keeps the standard frame record while it calls, so a debugger or
\ `perf --call-graph fp` follows the chain. The frame is made only on the paths
\ that use it (src/habu/t0-emit.f THE FRAME): FRAME inserts the prologue or an
\ epilogue, and a `ret` or tail `b` takes an epilogue where the frame is made.
\ A sample or a stop where a word holds no frame (before it makes it or after a
\ join ends it) finds its return address in x30 and its caller's record in
\ x29, as in a leaf.
\ The record is the frame's bottom LINK-BYTES, under PLACE's cells, so one `stp`
\ makes a frame of at most PAIR-MAX bytes and one `ldp` ends it; a unit that
\ keeps cells but has no record leaves those bytes unused. The homes the unit
\ binds are saved in pairs above PLACE's cells (HOME-PAIRS). A branch never
\ leaves its unit, so EMIT-PATCH leaves it alone; one its field cannot reach
\ throws E-A64EMIT-REACH.
\
\ A data address is two words, `movz lsl16`, `movk`, when the emission's ABI is
\ AAPCS64 Linux and its offset from data-base is in [0, FIXED-LAYOUT:DATA-LOW),
\ else three, `movz lsl32`, `movk lsl16`, `movk`; every one is emitted so the
\ publisher can rewrite it in place. A code address is `adrp`
\ and `add` relative to where the code runs, `adrp d, 0; add d, d, 0` until
\ PATCH writes it for a placed emission or the link for any other. A
\ quotation's address is an `adr` relative to its own site, and a call or tail
\ branch to a unit of the same emission (CALL-UNIT, TAIL-UNIT: `recurse`, an
\ entry unit's to its body) a `bl` or `b` to it: neither files a site.
\
\ x25 holds the innermost open loop's index wherever its level is open, and
\ every body preserves x25: LOOP-PUSH saves the x25 it finds in the frame it
\ pushes, beside the limit, and LOOP-POP loads it back. So a call in a loop
\ body leaves the index in x25, `j` reads the saved x25 of the innermost
\ frame, and catch saves x25 for a throw to restore.

require src/lib/error.f
require src/lib/le.f
require src/lib/vector.f
require src/habu/layout.f
require src/habu/stack-abi.f
require src/arch/arm64/asm.f
require src/compiler/target.f
require src/compiler/native/emission.f
require src/compiler/native/callback-stub.f
require src/habu/t0-emit.f
require src/habu/t0-label.f
require src/habu/t0-place.f

package COMP
package ARM64
using A64ASM
using PLACE

18 constant NVREG
16 constant NFREG                     \ float vregs NVREG .., d16 to d31
ENGINE-FPR:A64-FPASS0 constant FBASE  \ the d register of float vreg NVREG
16 constant TMP
17 constant ADR
30 constant LR
ENGINE-GPR:A64-INDEX constant IDX
9 constant CB-ID                      \ x9, the stub's slot for its thunk
4 constant INSN                       \ the bytes of one instruction word
31 constant SP                        \ as a base or an add/sub operand
31 constant XZR                       \ as a store's data register
4 constant REC-ARG                    \ x4, a reading quotation's record on entry
0 constant FA                         \ d0, a float exchange's temporary

\ Registers. x19 is the data stack and grows up. x19, x20 (XREG-RBASE), x26, x27
\ and x28 are the engine's; compiled code writes none of them except x19 as
\ the stack. x18 is Darwin's. x25 is the innermost loop index. x29 is the link
\ of the frame record a unit keeps (RECORDED?). x16 and x17 are this file's
\ temporaries, a literal and an address, and hold no value between two of its
\ words; d0 is its float temporary likewise. x4 carries a reading quotation's
\ record into its body. x21 to x24 are the homes, vregs 14 to 17 (t0-emit.f THE
\ HOMES). The float vregs are d16 to d31. A body is entered by `bl` or `blr`
\ and leaves by `ret` through x30; x9 to x15, vregs 0 to 6, carry the top
\ cells a call of a word's body passes and the results it gives back, a float
\ cell in d16 to d22 instead (t0.f THE PASS LAYOUT).
\
\ The machine register of each integer vreg; an index past it, a float vreg,
\ throws E-LAYOUT-BOUNDS.
NVREG TYPED-BUFFER REGS n
 9 0 REGS !  10 1 REGS !  11 2 REGS !  12 3 REGS !  13 4 REGS !
14 5 REGS !  15 6 REGS !   0 7 REGS !   1 8 REGS !   2 9 REGS !
 3 10 REGS !  6 11 REGS !  7 12 REGS !  8 13 REGS !
21 14 REGS ! 22 15 REGS ! 23 16 REGS ! 24 17 REGS !

: REG ( vreg -- n ) VREG>N REGS @ ;

\ The d register of a float vreg. d16 to d31 are caller-saved and carry no
\ argument under AAPCS64, so no entry, thunk or foreign call saves them, and
\ every call spills the virtual stack first, but the cells it passes in
\ registers.
: DREG ( vreg -- n ) VREG>N NVREG - FBASE + ;

6 TYPED-BUFFER CONDS n
C-EQ CC-EQ CC>N CONDS !
C-NE CC-NE CC>N CONDS !
C-LT CC-LT CC>N CONDS !
C-GE CC-GE CC>N CONDS !
C-LE CC-LE CC>N CONDS !
C-GT CC-GT CC>N CONDS !

\ The register form of each ALU operation but add, which ADD-RR emits, and the
\ bitmask-immediate form of the logical ones, OP-AND first.
5 TYPED-BUFFER ALU-RR [ n n n -- n ]
' ENC-SUB OP-SUB ALU>N ALU-RR !
' ENC-AND OP-AND ALU>N ALU-RR !
' ENC-ORR OP-OR ALU>N ALU-RR !
' ENC-EOR OP-XOR ALU>N ALU-RR !

3 TYPED-BUFFER ALU-LOGI [ n n n -- n ]
' ENC-ANDI 0 ALU-LOGI !
' ENC-ORRI 1 ALU-LOGI !
' ENC-EORI 2 ALU-LOGI !

2 TYPED-BUFFER SH-RR [ n n n -- n ]
' ENC-LSLV SH-LEFT SHIFTER>N SH-RR !
' ENC-LSRV SH-RIGHT SHIFTER>N SH-RR !

variable LINKED                       \ nonzero once this unit calls

0 constant FORM-B
1 constant FORM-BCOND
2 constant FORM-CBZ

4095 constant ADJ-MAX                 \ the widest add/sub immediate
504 constant PAIR-MAX                 \ the widest frame both an stp and an ldp move sp by
16 constant LINK-BYTES                \ the frame record's

: W32+ ( n ^VEC:vector<u8> -- ) {: w:n v:^ :}
   v VEC:COUNT {: at:n :}
   v at INSN + VEC:ENSURE-N
   w  v at VEC:AT  LE:U32! ;

: W ( n -- ) RAW W32+ ;

: W32! ( n n -- ) {: w:n at:n :}
   w  OUT at VEC:AT  LE:U32! ;

: HALF ( n n -- n ) 16 * rshift $FFFF and ;

: HALVES ( n n -- n ) {: v:n h:n :}
   0 4 0 ?do v i HALF h = if 1 + then loop ;

: LANE ( bool n n n bool ^VEC:vector<u8> -- bool )
   {: first:bool h:n hw:n r:n inv:bool buf:^ :}
   first 0= if r h hw MOVKHW buf W32+ false exit then
   inv if r h $FFFF xor hw MOVNHW buf W32+ false exit then
   r h hw MOVZHW buf W32+ false ;

\ Load the constant v into r with the shortest move-wide chain.
: LIT-IN ( n n ^VEC:vector<u8> -- ) {: v:n r:n buf:^ :}
   v $FFFF HALVES v 0 HALVES > {: inv:bool :}
   inv if $FFFF else 0 then {: fill:n :}
   true 4 0 ?do v i HALF fill <> if v i HALF i r inv buf LANE then loop
   0= if exit then
   inv if r 0 0 MOVNHW buf W32+ exit then
   r 0 0 MOVZHW buf W32+ ;

: LIT-R ( n n -- ) RAW LIT-IN ;

: PAGES? ( n -- bool ) {: v:n :}
   v 0 > v $FFF and 0= and v 12 rshift IMM12-LIM < and ;

\ rd becomes rn + v, in the fewest words: an immediate, its negation, a page
\ count, a page count then an immediate, else v in x16. sp as rn is copied first
\ there, since a register add reads 31 as the zero register.
: ADD-IMM ( n n n -- ) {: rd:n rn:n v:n :}
   v 0 = if rd rn = if exit then rd rn 0 ENC-ADDI W exit then
   v 0 > v IMM12-LIM < and if rd rn v ENC-ADDI W exit then
   v negate {: nv:n :}
   nv 0 > nv IMM12-LIM < and if rd rn nv ENC-SUBI W exit then
   v PAGES? if rd rn v 12 rshift ENC-ADDI-LSL12 W exit then
   nv PAGES? if rd rn nv 12 rshift ENC-SUBI-LSL12 W exit then
   v 0 > if v else nv then {: mag:n :}
   mag 12 rshift IMM12-LIM < if
      v 0 > if
         rd rn mag 12 rshift ENC-ADDI-LSL12 W  rd rd mag $FFF and ENC-ADDI W exit
      then
      rd rn mag 12 rshift ENC-SUBI-LSL12 W  rd rd mag $FFF and ENC-SUBI W exit
   then
   rn SP = if rd SP 0 ENC-ADDI W rd else rn then {: src:n :}
   v TMP LIT-R
   rd src TMP ENC-ADD W ;

\ Whether a cell access reaches base + off as a scaled unsigned offset.
: SCALED? ( n -- bool ) {: off:n :}
   off 0 >= off 7 and 0= and off 3 rshift IMM12-LIM < and ;

: SIMM9? ( n -- bool ) {: off:n :} off -256 >= off 255 <= and ;

\ Whether a cell access reaches base + off in one word: a scaled unsigned
\ offset, or an unscaled signed nine-bit one.
: FITS? ( n -- bool ) {: off:n :} off SCALED? off SIMM9? or ;

\ The base and offset one access reaches base + off by: x17 when it does not fit.
: ADDRESS ( n n -- n n ) {: base:n off:n :}
   off FITS? if base off exit then
   ADR base off ADD-IMM  ADR 0 ;

\ One cell access at base + off, which FITS? answered true for.
: ACCESS ( n n n bool -- ) {: rt:n base:n off:n st:bool :}
   off SCALED? if
      rt base off st if ENC-STR else ENC-LDR then W exit
   then
   rt base off st if ENC-STUR else ENC-LDUR then W ;

: XFER ( n n n bool -- ) {: rt:n base:n off:n st:bool :}
   base off ADDRESS {: b:n o:n :}
   rt b o st ACCESS ;

\ ACCESS for d register rt.
: DACCESS ( n n n bool -- ) {: rt:n base:n off:n st:bool :}
   off SCALED? if
      rt base off st if ENC-STRD else ENC-LDRD then W exit
   then
   rt base off st if ENC-STURD else ENC-LDURD then W ;

\ One cell moved between vreg v, of either class, and base + off.
: VXFER ( vreg n n bool -- ) {: v:vreg base:n off:n st:bool :}
   base off ADDRESS {: b:n o:n :}
   v FLOAT? if v DREG b o st DACCESS exit then
   v REG b o st ACCESS ;

: DSP ( -- n ) ENGINE-GPR:A64-DSTACK ;

: SP-PAGES ( n bool -- n )
   if SP SP rot ENC-ADDI-LSL12 exit then
   SP SP rot ENC-SUBI-LSL12 ;

: SP-ADJ ( n bool ^VEC:vector<u8> -- ) {: bytes:n add:bool buf:^ :}
   bytes 12 rshift
   begin dup 0 > while
      dup ADJ-MAX min dup add SP-PAGES buf W32+ -
   repeat drop
   bytes ADJ-MAX and {: lo:n :}
   lo 0= if exit then
   add if SP SP lo ENC-ADDI buf W32+ exit then
   SP SP lo ENC-SUBI buf W32+ ;

\ Every data address a target holds is below 2^48: DATA, a build's space included,
\ is 2^38 bytes at $80000000 on Linux and 2^40 at $44000000000 on macOS.
: DATA-CHAIN ( n n -- ) {: v:n r:n :}
   r v 2 HALF 2 MOVZHW W
   r v 1 HALF 1 MOVKHW W
   r v 0 HALF 0 MOVKHW W ;

: LOW-CHAIN ( n n -- ) {: v:n r:n :}
   r v 1 HALF 1 MOVZHW W
   r v 0 HALF 0 MOVKHW W ;

: LOW-DATA? ( n -- bool ) {: v:n :}
   EMIT-ABI CTARGET-ABI:AAPCS64-LINUX CTARGET-ABI:EQ 0= if false exit then
   v EMIT-LOW-DATA? ;

\ The return stack: x16 its depth, x17 the address of slot x16.
: RDEPTH ( -- ) TMP XREG-RBASE RSP-CELL ENC-LDR W ;
: RDEPTH! ( -- ) TMP XREG-RBASE RSP-CELL ENC-STR W ;

: RSLOT ( -- )
   ADR XREG-RBASE STACK-ABI:RETURN-BASE-CELL ENC-LDR W
   ADR ADR TMP 3 ENC-ADD-LSL W ;

\ ---- the peephole ------------------------------------------------------------
0 constant PK-NONE
1 constant PK-MOV                     \ mov rd, rn
2 constant PK-FIELD                   \ rd = bits lo .. lo+w-1 of rn placed at bit p
3 constant PK-ADD                     \ add rd, rn, rm, lsl #p
variable PEEP-KIND
variable PEEP-AT
variable PEEP-END
variable PEEP-RD
variable PEEP-RN
variable PEEP-RM
variable PEEP-LO
variable PEEP-W
variable PEEP-P

: PEEP-OFF ( -- ) PK-NONE PEEP-KIND ! ;

\ Whether the last words are a k description of register rd.
: PEEP? ( n n -- bool ) {: k:n rd:n :}
   PEEP-KIND @ k =  PEEP-RD @ rd = and  PEEP-END @ HERE-OFF = and ;

\ The words from raw offset at to here described as kind k.
: PEEP! ( n n n n n -- ) {: k:n at:n rd:n rn:n rm:n :}
   k PEEP-KIND !  at PEEP-AT !  HERE-OFF PEEP-END !
   rd PEEP-RD !  rn PEEP-RN !  rm PEEP-RM !  0 PEEP-P ! ;

: UNDO ( -- ) RAW PEEP-AT @ VEC:RESIZE  PEEP-OFF ;

\ The register an operation about to overwrite rd reads rd's value from: a
\ copy's source, the copy then cut.
: SRC ( n -- n ) {: rd:n :}
   PK-MOV rd PEEP? 0= if rd exit then
   PEEP-RN @  UNDO ;

\ mov rd, rs, which SRC may cut.
: COPY ( n n -- ) {: rd:n rs:n :}
   HERE-OFF {: at:n :}
   rd rs ENC-MOV W
   PK-MOV at rd rs 0 PEEP! ;

\ rd becomes bits lo .. lo+w-1 of rn at bit p (lo + w, p + w at most 64), or 0
\ when w is not above 0; two words only when lo and p differ and neither is 0.
: FIELD-OUT ( n n n n n -- ) {: rd:n rn:n lo:n w:n p:n :}
   w 0 <= if rd XZR ENC-MOV W exit then
   w 64 = if rd rn <> if rd rn ENC-MOV W then exit then
   lo p = if rd rn  1 w lshift 1- p lshift >LIMM ENC-ANDI W exit then
   lo 0 = if rd rn  64 p - 63 and  w 1- ENC-UBFM W exit then
   p 0 = if rd rn lo  lo w + 1- ENC-UBFM W exit then
   rd rn lo  lo w + 1- ENC-UBFM W
   rd rd p ENC-LSLI W ;

\ rd described as bits lo .. lo+w-1 of rn at bit p, from here.
: FIELD-OPEN ( n n n n n -- ) {: rd:n rn:n lo:n w:n p:n :}
   PK-FIELD HERE-OFF rd rn 0 PEEP!  lo PEEP-LO !  w PEEP-W !  p PEEP-P ! ;

\ The field's words rewritten from PEEP-AT.
: FIELD-EMIT ( n -- ) {: rd:n :}
   RAW PEEP-AT @ VEC:RESIZE
   rd PEEP-RN @ PEEP-LO @ PEEP-W @ PEEP-P @ FIELD-OUT
   HERE-OFF PEEP-END ! ;

\ The field moved right by a: the bits that pass bit 0 leave it.
: FIELD>> ( n -- ) {: a:n :}
   PEEP-P @ a - {: p:n :}
   p 0< if
      PEEP-LO @ p - PEEP-LO !  PEEP-W @ p + PEEP-W !  0 PEEP-P ! exit
   then
   p PEEP-P ! ;

\ The field moved left by b: the bits that pass bit 63 leave it.
: FIELD<< ( n -- ) {: b:n :}
   PEEP-P @ b + {: p:n :}
   p PEEP-P !  PEEP-W @ 64 p - min PEEP-W ! ;

\ Whether the last words are a lone left shift of r.
: LSL? ( n -- bool ) {: r:n :}
   PK-FIELD r PEEP?  PEEP-LO @ 0= and
   PEEP-W @ 0 > and  PEEP-W @ PEEP-P @ + 64 = and ;

\ rd becomes rn + x shifted left by k, the shift of x's register just
\ emitted cut.
: ADD-SHIFTED ( n n -- ) {: rd:n rn:n :}
   PEEP-AT @ PEEP-RN @ PEEP-P @ {: at:n x:n k:n :}
   UNDO
   rd rn x k ENC-ADD-LSL W
   PK-ADD at rd rn x PEEP!  k PEEP-P ! ;

\ rd becomes rn + rm; a lone left shift of rd just emitted, rm another
\ register, becomes the add's shifted operand, and so does one of rm when
\ last says no later word reads rm.
: ADD-RR ( n n n bool -- ) {: rd:n rn:n rm:n last:bool :}
   rd LSL?  rm rd <> and if rd rm ADD-SHIFTED exit then
   last  rm LSL? and  if rd rn ADD-SHIFTED exit then
   HERE-OFF {: at:n :}
   rd rn rm ENC-ADD W
   PK-ADD at rd rn rm PEEP! ;

\ Whether an n-byte load into rd may read the add that left rd: its shift,
\ if any, scales the index by n.
: INDEXED? ( n n -- bool ) {: rd:n n:n :}
   PK-ADD rd PEEP? 0= if false exit then
   PEEP-P @ 0=  n 1 > PEEP-P @ n POW2-EXP = and  or ;

\ The add's base, index and whether it shifts the index, the add cut.
: ADD-PARTS ( -- n n bool )
   PEEP-RN @ PEEP-RM @ PEEP-P @ 0<>  UNDO ;

\ An n-byte load into rt at the add's base and index, the add cut.
: LOAD-RR ( n n -- ) {: rt:n n:n :}
   ADD-PARTS {: b:n x:n s:bool :}
   n 1 = if rt b x ENC-LDRB-RR W exit then
   n 2 = if rt b x s ENC-LDRH-RR W exit then
   n 4 = if rt b x s ENC-LDRW-RR W exit then
   rt b x s ENC-LDR-RR W ;

\ An n-byte store of rt at the add's base and index, the add cut.
: STORE-RR ( n n -- ) {: rt:n n:n :}
   ADD-PARTS {: b:n x:n s:bool :}
   n 1 = if rt b x ENC-STRB-RR W exit then
   n 2 = if rt b x s ENC-STRH-RR W exit then
   n 4 = if rt b x s ENC-STRW-RR W exit then
   rt b x s ENC-STR-RR W ;

\ A head or a landing here.
: JOIN-MARK ( -- LABEL:head ) PEEP-OFF PLACE:MARK ;
: JOIN-RESOLVE ( LABEL:branch -- ) PEEP-OFF PLACE:RESOLVE ;

\ ---- PLACE's hooks -----------------------------------------------------------
: UNIT-RESET ( -- ) 0 LINKED !  PEEP-OFF ;

: FP ( -- n ) ENGINE-GPR:A64-FRAME ;

\ Whether the unit keeps a frame record: it calls or binds a home.
: RECORDED? ( -- bool ) LINKED @ 0<>  HOMES @ 0<>  or ;

\ The bytes of the pairs of homes the unit saves.
: HOME-BYTES ( -- n ) HOMES @ 1+ 2 / 16 * ;

\ The frame's bytes for PLACE's bytes: the record's too unless the unit has
\ none and keeps no cell, and the home pairs'.
: FRAME-SIZE ( n -- n ) {: bytes:n :}
   bytes 0=  RECORDED? 0=  and if 0 exit then
   bytes LINK-BYTES + HOME-BYTES + ;

\ The base and offset of the home pairs at sp + at: x17 when the last pair's
\ offset is past an `stp`'s reach, made by one `add` while at fits its field.
: HOME-BASE ( n ^VEC:vector<u8> -- n n ) {: at:n buf:^ :}
   at HOME-BYTES + 16 - PAIR-MAX <= if SP at exit then
   at IMM12-LIM < if  ADR SP at ENC-ADDI buf W32+  ADR 0 exit then
   ADR SP 0 ENC-ADDI buf W32+
   at TMP buf LIT-IN
   ADR ADR TMP ENC-ADD buf W32+
   ADR 0 ;

\ The homes the unit binds stored at sp + at, or loaded when ld, in pairs.
: HOME-PAIRS ( n bool ^VEC:vector<u8> -- ) {: at:n ld:bool buf:^ :}
   HOMES @ 0= if exit then
   at buf HOME-BASE {: b:n o:n :}
   HOMES @ 1+ 2 / 0 ?do
      ENGINE-GPR:A64-HOME0 i 2 * + {: r:n :}
      r r 1+ b o i 16 * +  ld if ENC-LDP else ENC-STP then buf W32+
   loop ;

: HEAD ( n ^VEC:vector<u8> -- ) 2drop ;

: PROLOGUE ( n ^VEC:vector<u8> -- ) {: bytes:n buf:^ :}
   bytes FRAME-SIZE {: f:n :}
   RECORDED? 0= if f false buf SP-ADJ exit then
   f PAIR-MAX <= if
      FP LR SP f negate ENC-STPPRE buf W32+
   else
      f LINK-BYTES - false buf SP-ADJ
      FP LR SP LINK-BYTES negate ENC-STPPRE buf W32+
   then
   FP SP 0 ENC-ADDI buf W32+
   bytes LINK-BYTES + false buf HOME-PAIRS ;

: EPILOGUE ( n ^VEC:vector<u8> -- ) {: bytes:n buf:^ :}
   bytes FRAME-SIZE {: f:n :}
   RECORDED? 0= if f true buf SP-ADJ exit then
   bytes LINK-BYTES + true buf HOME-PAIRS
   f PAIR-MAX <= if FP LR SP f ENC-LDPPOST buf W32+ exit then
   FP LR SP LINK-BYTES ENC-LDPPOST buf W32+
   f LINK-BYTES - true buf SP-ADJ ;

: UNIT-PUT ( n n bool -- ) {: at:n to:n tail:bool :}
   to at -  tail if ENC-B else ENC-BL then  at W32! ;

\ The `adr` in OUT holds its register in its first byte.
: ADR-PUT ( n n -- ) {: at:n to:n :}
   OUT at VEC:AT c@ 31 and  to at - ENC-ADR  at W32! ;

\ Branch k's word, for its site at and target to in OUT.
: BR-WORD ( n n n -- n )
   {: k:n at:n to:n :}
   k BR-FORM @ {: form:n :}
   to at - {: d:n :}
   form FORM-B = if d ENC-B exit then
   form FORM-BCOND = if d k BR-ARG @ ENC-BCOND exit then
   k BR-ARG @ d ENC-CBZ ;

\ Every form is the placeholder's one word.
: BRANCH-LEN ( n n -- n ) 2drop 0 ;

: BRANCH-PUT ( n n n -- ) {: k:n at:n to:n :}
   k at to BR-WORD  at W32! ;

\ ---- the body ----------------------------------------------------------------
: RETURN ( -- ) FRAME-MADE @ if EPI+ then  ENC-RET W ;

\ The frame made or ended here; the insertion splits the peephole's words.
: FRAME ( bool -- ) PEEP-OFF  if PRO+ else EPI+ then ;

: NOP ( ^VEC:vector<u8> -- ) ENC-NOP swap W32+ ;

: SLOT-CLOSE ( -- )
   RETURN PLACE:CLOSE
   OUT-OFF INSN - EMIT-PATCH-SLOT! ;

\ The callback stub is appended after the last unit so each unit's
\ code is the same armed or not. Answers where it starts.
\ Fixed C-ABI entries for Apple blocks that must run on a foreign thread.
\ The capture layout is target, selector, objc_msgSend, Block_object_assign,
\ Block_object_dispose, starting at byte 32 of the ARM64 block literal.
\ All four are leaf/tail entries, with no Habu task or stack register access.
: NATIVE-BLOCK-STUB ( -- )
   NCBSTUB:SLOT@ {: shape:n :}
   shape NCBSTUB:BLOCK-NOOP = if ENC-RET OUT W32+ exit then
   shape NCBSTUB:BLOCK-FORWARD = if
      2 1 ENC-MOV OUT W32+
      16 0 48 ENC-LDR OUT W32+  1 0 40 ENC-LDR OUT W32+  0 0 32 ENC-LDR OUT W32+
      16 ENC-BR OUT W32+ exit
   then
   shape NCBSTUB:BLOCK-COPY = if
      16 1 56 ENC-LDR OUT W32+  1 1 32 ENC-LDR OUT W32+  0 0 32 ENC-ADDI OUT W32+
      3 2 OUT LIT-IN  16 ENC-BR OUT W32+ exit
   then
   shape NCBSTUB:BLOCK-DISPOSE = if
      16 0 64 ENC-LDR OUT W32+  0 0 32 ENC-LDR OUT W32+
      3 1 OUT LIT-IN  16 ENC-BR OUT W32+ exit
   then
   E-COMP-STATE throw ;

: CB-STUB ( -- n )
   OUT-OFF {: at:n :}
   NCBSTUB:THUNK@ 0= if NATIVE-BLOCK-STUB at exit then
   NCBSTUB:SLOT@ CB-ID OUT LIT-IN
   NCBSTUB:THUNK@ {: thunk:n :}
   OUT-OFF NEMIT:ADDR-CODE thunk EMIT-ADDR-SITE+
   TMP 0 ENC-ADRP OUT W32+  TMP TMP 0 ENC-ADDI OUT W32+
   TMP ENC-BR OUT W32+
   at ;

\ Every call site's `bl` or `b`, and every code address site's `adrp` and `add`
\ in the site's register, from its site placed at place to its target.
: PATCH ( n -- )
   {: place:n :}
   EMIT-CALL-SITES 0 ?do
      i EMIT-CALL-SITE {: at:n kind:n to:n :}
      to place at + -  kind NEMIT:CALL = if ENC-BL else ENC-B then  at W32!
   loop
   EMIT-ADDR-SITES 0 ?do
      i EMIT-ADDR-SITE {: at:n kind:n to:n :}
      kind NEMIT:ADDR-CODE = if
         OUT at VEC:AT c@ 31 and  to  place at +  ENC-ADRP-ADD
         at INSN + W32!  at W32!
      then
   loop ;

\ ---- values ------------------------------------------------------------------
\ A float vreg takes the bits through x16, or from xzr for 0.
: LIT ( n vreg -- ) {: v:n d:vreg :}
   d FLOAT? 0= if v d REG LIT-R exit then
   v 0= if d DREG XZR ENC-FMOVXD W exit then
   v TMP LIT-R
   d DREG TMP ENC-FMOVXD W ;

: ADDR-DATA ( n vreg -- )
   {: v:n d:vreg :}
   HERE-OFF NEMIT:ADDR-DATA v PEND+
   v LOW-DATA? if v d REG LOW-CHAIN exit then
   v d REG DATA-CHAIN ;

: ADDR-CODE ( n vreg -- )
   {: v:n d:vreg :}
   HERE-OFF NEMIT:ADDR-CODE v PEND+
   d REG 0 ENC-ADRP W  d REG d REG 0 ENC-ADDI W ;

\ `adr rd, 0` until ADR-PUT writes the distance to unit n.
: ADDR-QUOT ( n vreg -- )
   {: n:n d:vreg :}
   HERE-OFF ADDR-QUOT-KIND n PEND+
   d REG 0 ENC-ADR W ;

: DSP+ ( n -- ) {: k:n :}  DSP DSP k CELL * ADD-IMM ;

\ A push moves at most the virtual stack's 15 cells, within the offset's
\ reach.
: PUSH-R ( n n -- ) {: r:n k:n :}  r DSP k CELL * ENC-STRPOST W ;

: PUSH ( vreg n -- ) {: s:vreg k:n :}
   s FLOAT? if s DREG DSP k CELL * ENC-STRDPOST W exit then
   s REG k PUSH-R ;

\ A literal goes through x16, or from xzr for 0.
: LIT-SRC ( n -- n ) {: v:n :}
   v 0= if XZR exit then
   v TMP LIT-R  TMP ;

: PUSH-LIT ( n n -- ) {: v:n k:n :}  v LIT-SRC k PUSH-R ;

\ The stack pointer moved down k cells, then the cell there loaded: one
\ pre-index `ldr` while the move fits its offset.
: POP ( vreg n -- ) {: d:vreg k:n :}
   k CELL * negate {: off:n :}
   off SIMM9? if
      d FLOAT? if d DREG DSP off ENC-LDRDPRE W exit then
      d REG DSP off ENC-LDRPRE W exit
   then
   k negate DSP+
   d DSP 0 false VXFER ;

: SPILL ( vreg n -- )
   {: s:vreg k:n :}
   s DSP k CELL * true VXFER ;

\ The address first, since its fallback uses x16 too, then the value.
: SPILL-LIT ( n n -- ) {: v:n k:n :}
   DSP k CELL * ADDRESS {: b:n o:n :}
   v LIT-SRC b o true ACCESS ;

: FILL ( vreg n -- )
   {: d:vreg k:n :}
   d DSP k CELL * false VXFER ;

\ A register move by machine number, each side integer (false) or d (true);
\ across the files it is the one cross-class copy, fmov.
: MOVE-R ( n bool n bool -- ) {: rd:n dfl:bool rs:n sfl:bool :}
   dfl sfl and if rd rs ENC-FMOVDD W exit then
   dfl if rd rs ENC-FMOVXD W exit then
   sfl if rd rs ENC-FMOVDX W exit then
   rd rs ENC-MOV W ;

\ A vreg's machine number and class.
: R+ ( vreg -- n bool ) {: v:vreg :}
   v FLOAT? if v DREG true exit then
   v REG false ;

: MOV ( vreg vreg -- )
   {: d:vreg s:vreg :}
   d FLOAT? s FLOAT? or if d R+ s R+ MOVE-R exit then
   d REG s REG COPY ;

: BASE ( vreg -- ) REG XREG-RBASE COPY ;
: REGION-BASE ( vreg -- ) REG DBASE COPY ;

\ a goes through x16, or d0 for a float vreg.
: EXCHANGE ( vreg vreg -- )
   {: a:vreg b:vreg :}
   a FLOAT? {: afl:bool :}
   afl if FA else TMP then {: t:n :}
   t afl a R+ MOVE-R
   a R+ b R+ MOVE-R
   b R+ t afl MOVE-R ;

: SLOT-STORE ( vreg n -- )
   {: s:vreg k:n :}
   HERE-OFF {: at:n :}
   s SP k SLOT-OFF LINK-BYTES + true VXFER
   k at STORE-SITE ;

: SLOT-LOAD ( vreg n -- )
   {: d:vreg k:n :}
   k LOAD-SITE
   d SP k SLOT-OFF LINK-BYTES + false VXFER ;

: ENV-OPEN ( -- )
   BODY-EMPTY
   1 ENV !
   REC-ARG SP LINK-BYTES ENC-STR W ;

: REC-STORE ( vreg n -- )
   {: s:vreg n:n :}
   s SP n REC-OFF LINK-BYTES + true VXFER ;

: REC-QUOT ( n vreg -- )
   {: n:n d:vreg :}
   d REG {: r:n :}
   r SP n REC-OFF LINK-BYTES + ADD-IMM
   r r $8000000000000000 >LIMM ENC-ORRI W ;

\ A d register is no base: a float vreg's record address goes through x17.
: ENV-LOAD ( vreg n -- )
   {: d:vreg n:n :}
   ENV @ 0= if E-T0-UNIT throw then
   d FLOAT? if ADR else d REG then {: r:n :}
   r SP LINK-BYTES false ACCESS
   d r n CELL * false VXFER ;

\ ---- arithmetic --------------------------------------------------------------
\ OP, and OP-LAST, whose s no later word reads.
: OP-AS ( vreg vreg alu bool -- )
   {: d:vreg s:vreg o:alu last:bool :}
   d REG s REG {: rd:n rs:n :}
   rd SRC {: rn:n :}
   rs rd = if rn else rs then {: rm:n :}
   o ALU>N OP-ADD ALU>N = if rd rn rm last ADD-RR exit then
   rd rn rm o ALU>N ALU-RR @ execute W ;

: OP ( vreg vreg alu -- ) false OP-AS ;
: OP-LAST ( vreg vreg alu -- ) true OP-AS ;

\ The lowest bit of v and how many ones run from it, or a width of 0 when v
\ is 0, all ones or more than one run.
: ONES ( n -- n n ) {: v:n :}
   v 0= v -1 = or if 0 0 exit then
   v trailing-zeros {: lo:n :}
   v lo rshift {: m:n :}
   m 1+ m and 0<> if 0 0 exit then
   lo  64 m leading-zeros - ;

: OP-LIT ( vreg n alu -- )
   {: d:vreg v:n o:alu :}
   d REG {: r:n :}  o ALU>N {: k:n :}
   r SRC {: s:n :}
   k OP-ADD ALU>N = if r s v ADD-IMM exit then
   k OP-SUB ALU>N = if r s v negate ADD-IMM exit then
   k OP-AND ALU>N = if
      v ONES {: lo:n w:n :}
      w 0 > if r s lo w lo FIELD-OPEN  r FIELD-EMIT exit then
   then
   v LIMM? if
      r s v >LIMM  k OP-AND ALU>N - ALU-LOGI @ execute W exit
   then
   v TMP LIT-R
   r s TMP k ALU-RR @ execute W ;

: ADD-LIT ( vreg vreg n -- )
   {: d:vreg a:vreg v:n :}
   d REG a REG {: rd:n ra:n :}
   rd  ra rd = if rd SRC else ra then  v ADD-IMM ;

\ The hardware masks a register count to six bits; SHIFT-LIT masks its own.
: SHIFT ( vreg vreg shifter -- )
   {: d:vreg s:vreg o:shifter :}
   d REG s REG {: rd:n rs:n :}
   rd SRC {: rn:n :}
   rd rn  rs rd = if rn else rs then  o SHIFTER>N SH-RR @ execute W ;

\ A run of shifts on rd is the field of its source they keep, which the run's
\ words are rewritten to after each.
: SHIFT-LIT ( vreg n shifter -- )
   {: d:vreg v:n o:shifter :}
   d REG {: rd:n :}
   PK-FIELD rd PEEP? 0= if  rd  rd SRC  0 64 0 FIELD-OPEN  then
   v 63 and  o SHIFTER>N SH-LEFT SHIFTER>N = if FIELD<< else FIELD>> then
   rd FIELD-EMIT ;

: MULX ( vreg vreg -- )
   {: d:vreg s:vreg :}
   d REG s REG {: rd:n rs:n :}
   rd SRC {: rn:n :}
   rd rn  rs rd = if rn else rs then  ENC-MUL W ;

\ arm64 multiplies registers only.
: MUL-LIT ( vreg n -- )
   {: d:vreg v:n :}
   d REG {: rd:n :}
   rd SRC {: rn:n :}
   v TMP LIT-R
   rd rn TMP ENC-MUL W ;

\ rd becomes rn, plus 2^k - 1 when rn is negative, so that dropping its low k
\ bits rounds toward zero; k is 1 to 62.
: ROUNDED ( n n n -- )
   {: rd:n rn:n k:n :}
   k 1 = if rd rn rn 63 ENC-ADD-LSR W exit then
   TMP rn 63 ENC-ASRI W
   rd rn TMP 64 k - ENC-ADD-LSR W ;

\ r less r rounded toward zero to a multiple of 2^k.
: MOD-POW2 ( n n -- )
   {: r:n k:n :}
   k 0= if 0 r LIT-R exit then
   ADR r k ROUNDED
   ADR ADR 1 k lshift negate >LIMM ENC-ANDI W
   r r ADR ENC-SUB W ;

: DIV-POW2 ( n n -- )
   {: r:n k:n :}
   k 0= if exit then
   r r k ROUNDED
   r r k ENC-ASRI W ;

\ `sdiv` appears only here and in MOD-LIT, whose divisor is never 0 or -1:
\ the hardware answers 0 for a zero divisor.
: DIV-LIT ( vreg n -- )
   {: d:vreg v:n :}
   v POW2-EXP {: k:n :}
   k 0 >= if d REG k DIV-POW2 exit then
   v TMP LIT-R
   d REG d REG TMP ENC-SDIV W ;

: MOD-LIT ( vreg n -- )
   {: d:vreg v:n :}
   d REG {: r:n :}
   v POW2-EXP {: k:n :}
   k 0 >= if r k MOD-POW2 exit then
   v TMP LIT-R
   ADR r TMP ENC-SDIV W
   r ADR TMP r ENC-MSUB W ;

: NEG ( vreg -- ) REG dup SRC ENC-NEG W ;
: NOT ( vreg -- ) REG dup SRC ENC-MVN W ;
: CLZ ( vreg -- ) REG dup SRC ENC-CLZ W ;
: CTZ ( vreg -- ) REG {: r:n :}  r r SRC ENC-RBIT W  r r ENC-CLZ W ;

\ csel keeps d where the compare's condition holds.
: MINMAX ( vreg vreg cc -- ) {: d:vreg s:vreg c:cc :}
   d REG s REG ENC-CMP W
   d REG d REG s REG c CC>N CONDS @ ENC-CSEL W ;

: CMP ( vreg vreg -- )
   {: a:vreg b:vreg :}
   a REG b REG ENC-CMP W ;

: CMP-LIT ( vreg n -- )
   {: a:vreg v:n :}
   a REG v negate {: r:n nv:n :}
   v 0 >= v IMM12-LIM < and if r v ENC-CMPI W exit then
   nv 0 > nv IMM12-LIM < and if r nv ENC-CMNI W exit then
   v TMP LIT-R
   r TMP ENC-CMP W ;

\ csetm makes the full-cell flag of the condition.
: FLAG-CC ( vreg cc -- )
   {: d:vreg c:cc :}
   d REG c CC>N CONDS @ ENC-CSETM W ;

: FLAG ( vreg vreg vreg cc -- )
   {: d:vreg a:vreg b:vreg c:cc :}
   a b CMP  d c FLAG-CC ;

\ A cell's sign fills the flag of < 0, and inverted that of >= 0.
: FLAG-LIT ( vreg vreg n cc -- )
   {: d:vreg a:vreg v:n c:cc :}
   v 0= if
      c CC>N {: k:n :}
      k CC-LT CC>N = if d REG a REG 63 ENC-ASRI W exit then
      k CC-GE CC>N = if d REG a REG 63 ENC-MVN-ASR W exit then
   then
   a v CMP-LIT  d c FLAG-CC ;

\ Every literal is admitted: OP-LIT, ADD-LIT, MUL-LIT, CMP-LIT, FLAG-LIT and OF-LIT
\ load one no immediate field holds into x16.
: IMM? ( n -- bool ) drop true ;

\ ---- floats ------------------------------------------------------------------
\ The operands are float vregs, and the operation is one instruction on them.
: FOP ( vreg vreg fop -- )
   {: d:vreg s:vreg o:fop :}
   d DREG {: r:n :}  s DREG {: q:n :}
   o MATCH fop
      add OF r r q ENC-FADD W ENDOF
      sub OF r r q ENC-FSUB W ENDOF
      mul OF r r q ENC-FMUL W ENDOF
      div OF r r q ENC-FDIV W ENDOF
      sqrt OF r r ENC-FSQRT W ENDOF
      neg OF r r ENC-FNEG W ENDOF
      abs OF r r ENC-FABS W ENDOF
   ;MATCH ;

: FMUL-ADD ( vreg vreg vreg -- ) {: d:vreg a:vreg z:vreg :}
   d DREG d DREG a DREG z DREG ENC-FMADD W ;

\ scvtf rounds to nearest, ties to even; fcvtzs truncates, saturates at both
\ ends and answers 0 for a NaN.
: INT>FLOAT ( vreg vreg -- ) {: d:vreg s:vreg :}  d DREG s REG ENC-SCVTF W ;
: FLOAT>INT ( vreg vreg -- ) {: d:vreg s:vreg :}  d REG s DREG ENC-FCVTZS W ;

\ Each condition is false on fcmp's unordered flags, NZCV 0011.
: FCC-COND ( fcc -- n )
   MATCH fcc
      lt OF C-MI ENDOF
      gt OF C-GT ENDOF
      eq OF C-EQ ENDOF
      le OF C-LS ENDOF
      ge OF C-GE ENDOF
   ;MATCH ;

: FFLAG ( vreg vreg vreg fcc -- )
   {: d:vreg a:vreg b:vreg c:fcc :}
   a DREG b DREG ENC-FCMP W
   d REG c FCC-COND ENC-CSETM W ;

\ ---- memory ------------------------------------------------------------------
\ The offset field counts widths, unsigned.
: DISP? ( n width -- bool ) WIDTH>N {: off:n w:n :}
   off 0 >=  off w 1- and 0= and  off w IMM12-LIM * < and ;

\ The low twelve bits of off when they are a w-byte displacement and the rest is
\ one page count ADD-IMM adds in one word; else 0.
: DISP-SPLIT ( n width -- n ) {: off:n w:width :}
   off $FFF and {: lo:n :}
   off lo - {: hi:n :}
   hi PAGES?  hi negate PAGES? or  lo w DISP? and if lo exit then
   0 ;

\ A load into the register that holds its address reads that register's
\ value where the peephole holds it: an add's base and index, a copy's source.
: LOAD ( vreg vreg n width -- )
   {: d:vreg a:vreg off:n w:width :}
   w WIDTH>N {: n:n :}
   n 8 = d FLOAT? and if d DREG a REG off ENC-LDRD W exit then
   d REG a REG {: rt:n ra:n :}
   rt ra = off 0= and if rt n INDEXED? if rt n LOAD-RR exit then then
   rt ra = if ra SRC else ra then {: rb:n :}
   n 1 = if rt rb off ENC-LDRB W exit then
   n 2 = if rt rb off ENC-LDRH W exit then
   n 4 = if rt rb off ENC-LDRW W exit then
   rt rb off ENC-LDR W ;

\ An n-byte store of register rt at a plus off.
: STORE-AT ( n vreg n n -- ) {: rt:n a:vreg off:n n:n :}
   a REG {: ra:n :}
   n 1 = if rt ra off ENC-STRB W exit then
   n 2 = if rt ra off ENC-STRH W exit then
   n 4 = if rt ra off ENC-STRW W exit then
   rt ra off ENC-STR W ;

: STORE ( vreg vreg n width -- )
   {: s:vreg a:vreg off:n w:width :}
   w WIDTH>N {: n:n :}
   n 8 = s FLOAT? and if s DREG a REG off ENC-STRD W exit then
   s REG a off n STORE-AT ;

\ STORE-AT where no later word reads a: at the base and index of the add just
\ emitted that made a, the add cut.
: STORE-LAST-AT ( n vreg n n -- ) {: rt:n a:vreg off:n n:n :}
   a REG {: ra:n :}
   off 0= if
      rt ra <>  ra n INDEXED? and if rt n STORE-RR exit then
   then
   rt a off n STORE-AT ;

: STORE-LAST ( vreg vreg n width -- )
   {: s:vreg a:vreg off:n w:width :}
   s FLOAT? if s a off w STORE exit then
   s REG a off w WIDTH>N STORE-LAST-AT ;

: STORE-ZERO ( vreg n width bool -- ) {: a:vreg off:n w:width last:bool :}
   last if XZR a off w WIDTH>N STORE-LAST-AT exit then
   XZR a off w WIDTH>N STORE-AT ;

: ATOMIC-FETCH ( vreg vreg -- ) {: d:vreg a:vreg :}  d REG a REG ENC-LDAR W ;
: ATOMIC-FETCH32 ( vreg vreg -- ) {: d:vreg a:vreg :}  d REG a REG ENC-LDARW W ;
: ATOMIC-STORE ( vreg vreg -- ) {: s:vreg a:vreg :}  s REG a REG ENC-STLR W ;
: ATOMIC-STORE32 ( vreg vreg -- ) {: s:vreg a:vreg :}  s REG a REG ENC-STLRW W ;
: ATOMIC-ADD ( vreg vreg -- ) {: n:vreg a:vreg :}
   n REG n REG a REG ENC-LDADDAL W ;

: ATOMIC-CAS ( vreg vreg vreg -- ) {: e:vreg w:vreg a:vreg :}
   e REG w REG a REG ENC-CASAL W ;

: BARRIER ( -- ) ENC-DMB-ISH W ;

\ ---- the return stack --------------------------------------------------------
\ RSP-CELL cells deep from STACK-ABI:RETURN-BASE-CELL; slot d is base + 8d.
\ Vreg i of p moved to or from the slot at x17 + off.
: RS-XFER ( ^vreg n n bool -- ) {: p:^ i:n off:n st:bool :}
   p i VREG-AT REG ADR off st ACCESS ;

: TOR ( ^vreg n -- ) {: p:^ n:n :}
   RDEPTH RSLOT
   n 0 ?do p i i CELL * true RS-XFER loop
   TMP TMP n ENC-ADDI W
   RDEPTH! ;

: RFROM ( ^vreg n -- ) {: p:^ n:n :}
   RDEPTH
   TMP TMP n ENC-SUBI W
   RDEPTH! RSLOT
   n 0 ?do p i i CELL * false RS-XFER loop ;

\ Unscaled offsets under x17, the slot past the top, while the lowest fits nine
\ bits; otherwise x17 moves down to the lowest slot first.
: RFETCH ( ^vreg n n -- ) {: p:^ n:n k:n :}
   RDEPTH RSLOT
   n k + CELL * negate {: lo:n :}
   lo SIMM9? if lo else ADR ADR lo ADD-IMM 0 then {: at:n :}
   n 0 ?do p i at i CELL * + false RS-XFER loop ;

\ ---- calls -------------------------------------------------------------------
: CALL ( n n -- )
   {: to:n loc:n :}
   1 LINKED !
   HERE-OFF NEMIT:CALL to loc PCALL+
   0 ENC-BL W ;


: TAIL ( n n -- )
   {: to:n loc:n :}
   FRAME-MADE @ if EPI+ then
   HERE-OFF NEMIT:TAIL to loc PCALL+
   0 ENC-B W ;


: CALL-UNIT ( n -- ) {: u:n :}
   1 LINKED !
   HERE-OFF u false UNIT+
   0 ENC-BL W ;

: TAIL-UNIT ( n -- ) {: u:n :}
   FRAME-MADE @ if EPI+ then
   HERE-OFF u true UNIT+
   0 ENC-B W ;

\ Bit 63 set: the record to x4 and its cell 0, the code, to x; at or above CP an isb.
\ No mark: a fetch fault's lr - 4 is this blr, which names this word.
: XT-CALL ( vreg -- )
   REG {: x:n :}
   1 LINKED !
   x 0 ENC-CMPI W
   INSN 3 * C-PL ENC-BCOND W
   REC-ARG x $7FFFFFFFFFFFFFFF >LIMM ENC-ANDI W
   x REC-ARG 0 ENC-LDR W
   x CP ENC-CMP W
   INSN 2 * C-CC ENC-BCOND W
   ENC-ISB W
   x ENC-BLR W ;

\ ---- control -----------------------------------------------------------------
\ The branch primitives LABEL emits through. A forward branch is its number
\ in the open unit's list, and a head the label PLACE:MARK files.

\ A branch of the form, with its condition or register, to a head or -1.
: BRANCH ( n n n -- LABEL:branch )
   INSN BR+ ;

: FWD-JUMP ( -- LABEL:branch ) FORM-B 0 -1 BRANCH ;
: FWD-BCOND ( n -- LABEL:branch ) FORM-BCOND swap -1 BRANCH ;
: FWD-ZERO ( vreg -- LABEL:branch ) REG FORM-CBZ swap -1 BRANCH ;

: FWD-NE ( vreg vreg -- LABEL:branch )
   {: sel:vreg v:vreg :}
   sel REG v REG ENC-CMP W
   C-NE FWD-BCOND ;

: FWD-NE-LIT ( vreg n -- LABEL:branch )
   {: sel:vreg v:n :}
   sel v CMP-LIT
   C-NE FWD-BCOND ;

: FWD-GE ( vreg vreg -- LABEL:branch )
   {: s:vreg l:vreg :}
   s REG l REG ENC-CMP W
   C-GE FWD-BCOND ;

: FWD-CC ( cc -- LABEL:branch ) CC>N CONDS @ FWD-BCOND ;

\ The b.cond branch becomes b.eq.
: ENTRY-EQ ( LABEL:branch -- ) LABEL:BRANCH>N {: k:n :}  C-EQ k BR-ARG ! ;

: BACK-JUMP ( LABEL:head -- ) LABEL:HEAD>N FORM-B 0 rot BRANCH drop ;

: BACK-BCOND ( n LABEL:head -- )
   LABEL:HEAD>N {: c:n m:n :}
   FORM-BCOND c m BRANCH drop ;

: BACK-ZERO ( vreg LABEL:head -- )
   LABEL:HEAD>N {: c:vreg m:n :}
   FORM-CBZ c REG m BRANCH drop ;

: BACK-CC ( cc LABEL:head -- )
   {: c:cc m:LABEL:head :}
   c CC>N CONDS @ m BACK-BCOND ;

\ ---- loops -------------------------------------------------------------------
\ x17 holds the address one frame past the innermost.
: LTOP ( -- ) ADR XREG-RBASE LOOPSP-CELL ENC-LDR W ;
: LTOP! ( -- ) ADR XREG-RBASE LOOPSP-CELL ENC-STR W ;

\ The saved x25 and the limit of the innermost frame, below LTOP's address.
-16 constant LSAVED-OFF
-8 constant LLIM-OFF

: LOOP-J ( vreg -- )
   {: d:vreg :}
   LTOP
   d REG ADR LSAVED-OFF false XFER ;

: LOOP-PUSH ( vreg vreg -- )
   {: s:vreg l:vreg :}
   LTOP
   ADR ADR STACK-ABI:LOOP-FRAME-BYTES ENC-ADDI W
   LTOP!
   IDX l REG ADR LSAVED-OFF ENC-STP W
   IDX s REG ENC-MOV W ;

: LOOP-POP ( -- )
   LTOP
   IDX ADR LSAVED-OFF false XFER
   ADR ADR STACK-ABI:LOOP-FRAME-BYTES ENC-SUBI W
   LTOP! ;

: LOOP-I ( vreg -- ) REG IDX COPY ;

: LOOP-LIMIT ( vreg -- ) {: d:vreg :}
   LTOP
   d REG ADR LLIM-OFF false XFER ;

\ The register holding the innermost frame's limit: the vreg that holds it,
\ else TMP loaded from the frame.
: LIMIT-REG ( -- n )
   LIMIT-KEY KEY-VREG {: v:n :}
   v 0 >= if v >VREG REG exit then
   LTOP
   TMP ADR LLIM-OFF false XFER
   TMP ;

\ The step is x25's, so this target leaves the free vreg alone.
: LOOP-NEXT ( vreg LABEL:head -- )
   nip {: m:LABEL:head :}
   IDX IDX 1 ENC-ADDI W
   IDX LIMIT-REG ENC-CMP W
   C-LT m BACK-BCOND ;

\ With old = index - limit before the step, the index crossed the boundary
\ when (old xor old + s) and (old xor s) is negative.
: LOOP-STEP ( vreg vreg LABEL:head -- )
   {: s:vreg t:vreg m:LABEL:head :}
   s REG {: sr:n :}  t REG {: r:n :}
   LIMIT-REG {: l:n :}
   r IDX l ENC-SUB W
   IDX IDX sr ENC-ADD W
   TMP r sr ENC-ADD W
   TMP TMP r ENC-EOR W
   sr sr r ENC-EOR W
   TMP TMP sr ENC-AND W
   TMP 0 ENC-CMPI W
   C-GE m BACK-BCOND ;

\ ---- the seam ----------------------------------------------------------------
: FILL-SLOT ( n -- )
   {: k:n :}
   NVREG NFREG + k EMIT-VREGS-N !
   NVREG k EMIT-IREGS-N !
   ENGINE-GPR:A64-HOMES k EMIT-HOMES-N !
   ENGINE-GPR:A64-PASS k EMIT-PASS-N !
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
   true k KEEPS-ADDR !                \ an address costs two or three words here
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
   ['] OP-LAST k EMIT-OP-LAST-XT !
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
   ['] FRAME k EMIT-FRAME-XT !
   ['] INT>FLOAT k EMIT-S>F-XT !
   ['] FLOAT>INT k EMIT-F>S-XT !
   ['] DISP? k EMIT-DISP?-XT !
   ['] DISP-SPLIT k EMIT-DISP-SPLIT-XT !
   ['] LOAD k EMIT-LOAD-XT !
   ['] STORE k EMIT-STORE-XT !
   ['] STORE-LAST k EMIT-STORE-LAST-XT !
   ['] STORE-ZERO k EMIT-STORE-ZERO-XT !
   ['] TOR k EMIT-TOR-XT !
   ['] RFROM k EMIT-RFROM-XT !
   ['] RFETCH k EMIT-RFETCH-XT !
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
   ['] LOOP-PUSH k EMIT-LOOP-PUSH-XT !
   ['] LOOP-POP k EMIT-LOOP-POP-XT !
   ['] LOOP-I k EMIT-LOOP-I-XT !
   ['] LOOP-J k EMIT-LOOP-J-XT !
   ['] LABEL:LOOP-OPEN k EMIT-LOOP-OPEN-XT !
   ['] LABEL:LEAVE, k EMIT-LEAVE,-XT !
   ['] LABEL:LOOP-NEXT k EMIT-LOOP-NEXT-XT !
   ['] LABEL:LOOP-STEP k EMIT-LOOP-STEP-XT !
   ['] LABEL:LOOP-CLOSE k EMIT-LOOP-CLOSE-XT !
   ['] LOOP-LIMIT k EMIT-LOOP-LIMIT-XT !  \ the frame's limit costs two words a turn here
   ['] IMM? k EMIT-IMM?-XT !
   ['] JOIN-MARK k LABEL:MARK-XT !
   ['] FWD-JUMP k LABEL:FWD-JUMP-XT !
   ['] FWD-ZERO k LABEL:FWD-ZERO-XT !
   ['] FWD-NE k LABEL:FWD-NE-XT !
   ['] FWD-NE-LIT k LABEL:FWD-NE-LIT-XT !
   ['] FWD-GE k LABEL:FWD-GE-XT !
   ['] FWD-CC k LABEL:FWD-CC-XT !
   ['] BACK-JUMP k LABEL:BACK-JUMP-XT !
   ['] BACK-ZERO k LABEL:BACK-ZERO-XT !
   ['] BACK-CC k LABEL:BACK-CC-XT !
   ['] JOIN-RESOLVE k LABEL:RESOLVE-XT !
   ['] ENTRY-EQ k LABEL:ENTRY-EQ-XT !
   ['] LOOP-NEXT k LABEL:LOOP-NEXT-XT !
   ['] LOOP-STEP k LABEL:LOOP-STEP-XT !
   ['] UNIT-RESET k PLACE:UNIT-RESET-XT !
   ['] HEAD k PLACE:HEAD-XT !
   ['] PROLOGUE k PLACE:PROLOGUE-XT !
   ['] EPILOGUE k PLACE:EPILOGUE-XT !
   ['] NOP k PLACE:NOP-XT !
   ['] UNIT-PUT k PLACE:UNIT-PUT-XT !
   ['] ADR-PUT k PLACE:ADR-PUT-XT !
   ['] BRANCH-LEN k PLACE:BRANCH-LEN-XT !
   ['] BRANCH-PUT k PLACE:BRANCH-PUT-XT ! ;

CTARGET-ARCH:AARCH64 ' FILL-SLOT EMIT-PROVIDE

;using
;using
;package
;package
