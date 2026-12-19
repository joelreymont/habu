\ dict.f - what the running engine's dictionary says a spelling denotes, and
\ what the chain may do with that record. The binding is the one `scope-find`
\ answers. A `create`d or `constant` word's value is in no record slot and its
\ body may not be decoded, so the word is entered, and only while its flags
\ still carry its definer's stamp.

require src/lib/prelude.f
require src/lib/error.f
require src/habu/layout.f
require src/habu/wl.f
require src/compiler/fixed-body.f
require src/core/checker.f
require src/compiler/native/checker-owner.f
require src/compiler/workspace.f
require src/lib/le.f
require src/arch/wasm/leb.f

package NDICT
EXPORT BOOT:data-base

public

\ ---- the scope every question below is asked in ------------------------------
\ Published because WHICH scope is open is a fact a caller may need to hold on
\ to. A zero private cell is the engine's own test for no package open.
: OPEN-PRI ( -- n )
   data-base PKG-PRI-CELL + @ ;

: OPEN-PUB ( -- n )
   data-base PKG-PUB-CELL + @ ;

private

\ ---- which record a spelling denotes -----------------------------------------

1 constant SCOPE-SEEDED              \ LSCOPEREC flag: the bound record is a seeded primitive

: VISIBLE-RECORD? ( ^n -- bool )
   {: rec:^ :}
   rec XREF-WORDLIST OWNER-API-PRI-WID <>
   rec XREF-START 0<> and ;

public

\ A tick rejects a scope entry in every body, as interpreter.f
\ SCOPE-ENTRY-GUARD does.
: TICK-REJECTED? ( ^n -- bool )
   {: rec:^ :}
   rec XREF-START CHECK:SCOPE-CODE-KIND 0<> ;

\ The bound record whatever its flags, or none. Two used publics that both
\ export the tail, with nothing earlier binding it, are the ambiguity the engine
\ rejects.
: SCOPE-REC ( str -- nullable<n> )
   scope-find {: rec:nullable<n> used:nullable<n> used2:nullable<n> flags:n :}
   rec MATCH nullable
      none OF flags SCOPE-FIND-AMBIGUOUS and 0<> if E-USING-AMBIGUOUS throw then ENDOF
      some OF drop ENDOF
   ;MATCH
   rec ;

\ Whether a bare reference to the spelling is a using rejection, so that it binds
\ no word: two used publics export the tail and nothing earlier binds it, or a
\ used public also exports the tail a global binds (E-USING-SHADOW-GLOBAL, or
\ E-USING-AMBIGUOUS when a second used public exports it too). The engine's
\ lookup and the checker's binder reject the same two shapes.
: USING-REJECTED? ( str -- bool )
   scope-find {: rec:nullable<n> used:nullable<n> used2:nullable<n> flags:n :}
   rec MATCH nullable
      none OF flags SCOPE-FIND-AMBIGUOUS and 0<> exit ENDOF
      some OF XREF-WORDLIST WL:GLOBAL? 0= if false exit then ENDOF
   ;MATCH
   used MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Whether the spelling's primitive operator may stand for it: the lookup binds
\ the seeded primitive of that spelling, or nothing at all (a keyword such as
\ `>r` has no record). A package word, an EXPORT alias and a redefinition after
\ `undefine` each bind a record of their own, and the call path reaches it.
: SPELL-PRIM? ( str -- bool )
   scope-find {: rec:nullable<n> used:nullable<n> used2:nullable<n> flags:n :}
   flags SCOPE-FIND-AMBIGUOUS and 0<> if false exit then
   rec MATCH nullable
      none OF true exit ENDOF
      some OF drop ENDOF
   ;MATCH
   flags SCOPE-SEEDED and 0<> ;

private

\ The record a compilation may name other than by a call: tick, enter or read.
\ One it may not is rejected where it binds, so the spelling is never handed on
\ to a later scope.
: SPELL-REC ( str -- nullable<n> )
   SCOPE-REC dup MATCH nullable
      none OF ENDOF
      some OF VISIBLE-RECORD? 0= if drop NULLABLE:NONE then ENDOF
   ;MATCH ;

public

: SPELL-START ( ^u8 n -- n )
   {: a u:n :}
   a u >str SPELL-REC MATCH nullable
      none OF 0 ENDOF
      some OF XREF-START ENDOF
   ;MATCH ;

\ ---- which definer made the record a spelling denotes -------------------------
\ The stamp is the definer's own: COMP-BODY:VALUE for `constant`,
\ COMP-BODY:ADDRESS for `create`/`variable`, and COMP-BODY:COMPILED when a
\ mention of the name folds to nothing.
private

\ Which definer stamped a record, retired or not: `undefine` removes a name,
\ while the record's storage and the code compiled against it stay.
: STAMP-FIXED ( ^n -- COMP:body )
   {: rec:^ :}
   rec XREF-START 0= if COMP-BODY:COMPILED exit then
   rec XREF-FLAGS DKIND:MASK and {: kind:n :}
   kind DKIND:VAL = if COMP-BODY:VALUE exit then
   kind DKIND:ADDR = if COMP-BODY:ADDRESS exit then
   COMP-BODY:COMPILED ;

\ A caller already holding the record asks here instead of SPELL-FIXED.
: REC-FIXED ( nullable<n> -- COMP:body )
   MATCH nullable
      none OF COMP-BODY:COMPILED ENDOF
      some OF
         dup XREF-RETIRED? if drop COMP-BODY:COMPILED exit then
         STAMP-FIXED
      ENDOF
   ;MATCH ;

public

: SPELL-FIXED ( str -- COMP:body )
   {: s:str :}
   s SPELL-REC REC-FIXED ;

\ ---- one walk answers both the record and its start --------------------------
\ The engine returned the record and its start together. Readers retain that
\ record only for this operation; later source may mutate its binding or slot.
private
EXPORT CHECKER-RESOLVE:CK-ENTRY-VALUE

: FIXED-ENTRY ( nullable<n> -- n )
   {: found:nullable<n> :}
   found MATCH nullable
      none OF E-NDICT-NAME throw ENDOF
      some OF ENDOF
   ;MATCH XREF-START {: start:n :}
   start 0= if E-NDICT-NAME throw then
   found REC-FIXED COMP-BODY:COMPILED COMP-BODY:EQ if E-NDICT-KIND throw then
   start ;

public

\ A record no definer stamped is rejected before the word is entered: the
\ depth count settles the arity, never the type.
: REC-VALUE ( nullable<n> -- n )
   FIXED-ENTRY CK-ENTRY-VALUE ;

: FIXED-VALUE ( ^u8 n -- n ) >str SPELL-REC REC-VALUE ;

\ A fixed DATA literal keeps the exact declaration that produced its address.
\ -1 means the fixed value is a scalar and has no DATA owner.
: FIXED-OWNER ( str -- n )
   SPELL-REC {: found:nullable<n> :}
   found REC-FIXED COMP-BODY:ADDRESS COMP-BODY:EQ 0= if -1 exit then
   found MATCH nullable
      none OF -1 ENDOF
      some OF XREF-A>U8 PTR>N dbase@ - DREC / ENDOF
   ;MATCH ;

\ Enter the exact fixed implementation the scan selected. The caller checked
\ its captured definer stamp; no spelling is resolved again here.
: BOUND-VALUE ( n COMP:body -- n ) {: entry:n kind:COMP:body :}
   entry 0< entry 0= or if E-NDICT-NAME throw then
   kind MATCH COMP:body
      compiled OF E-NDICT-KIND throw ENDOF
      value OF ENDOF
      address OF ENDOF
      deferred OF E-NDICT-KIND throw ENDOF
      cast OF E-NDICT-KIND throw ENDOF
      offset OF E-NDICT-KIND throw ENDOF
      index OF E-NDICT-KIND throw ENDOF
      routine OF E-NDICT-KIND throw ENDOF
      getter OF E-NDICT-KIND throw ENDOF
      setter OF E-NDICT-KIND throw ENDOF
      bytes OF E-NDICT-KIND throw ENDOF
      element OF E-NDICT-KIND throw ENDOF
      movable OF E-NDICT-KIND throw ENDOF
      user OF E-NDICT-KIND throw ENDOF
      users OF E-NDICT-KIND throw ENDOF
   ;MATCH
   entry CK-ENTRY-VALUE ;

private
EXPORT CHECK:EFFECT-DIN-CELLS
EXPORT CHECK:EFFECT-DOUT-CELLS
EXPORT CHECK:EFFECT-FIELD-SPAN
EXPORT CHECK:EFFECT-INIT-LAYOUT
EXPORT CHECK:EFFECT-MATCH-CELLS
EXPORT CHECK:EFFECT-MEMBER-OFFSET
EXPORT CHECK:EFFECT-MEMBER-SPAN
EXPORT CHECK:EFFECT-MEMBER-STRIDE
EXPORT CHECK:PENDING-QUERY
EXPORT CHECK:EFFQ-DIN
EXPORT CHECK:EFFQ-DOUT
EXPORT CHECK:EFF-ROW-SHAPE
public
\ ---- and how many cells a call to it moves --------------------------------
\ CELLS and not terms: `^u8 n` is two terms and two cells, while one term of
\ a three-cell family is one term and three cells. The checker publishes cells.
: EFF-CELLS ( str -- n n )
   PENDING-QUERY if EFFECT-DIN-CELLS EFFECT-DOUT-CELLS else -1 -1 then ;

private
\ The entry a bound record offers a compiled reference and its definer kind, or
\ 0 0. A RETIRED record's start is code nothing can reach. An IMMEDIATE word
\ runs at compile time, so a CALL may not branch to it; a code-address literal
\ (a tick) may still name it without running it (CALLABLE false).
: REC-CODE ( ^n bool -- n n )
   {: rec:^ callable:bool :}
   rec XREF-START {: start:n :}
   start 0= if 0 0 exit then
   rec XREF-RETIRED? if 0 0 exit then
   rec XREF-FLAGS {: f:n :}
   callable f DNAME-IMM and 0<> and if 0 0 exit then
   start f DKIND:MASK and ;

: REC-BINDING ( ^n -- n n )
   true REC-CODE ;

\ Where a compiled CALL to the bound record may branch, or zero when there is
\ none or it is not visible.
: REC-CALL ( nullable<n> -- n n )
   MATCH nullable
      none OF 0 0 ENDOF
      some OF
         dup VISIBLE-RECORD? 0= if drop 0 0 exit then
         REC-BINDING
      ENDOF
   ;MATCH ;

\ A `PACKAGE:WORD` spelling's record among the publics of the top-level package
\ BOOT:NAMESPACE-WL holds, whatever its visibility, which REC-CALL checks; any
\ other spelling binds none.
: TOP-REC ( str -- nullable<n> )
   {: s:str :}
   s XREF-QUAL-INDEX {: q:n :}
   q 0 < if NULLABLE:NONE exit then
   s STR:DATA q >str BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: pkg:^ :}
   s STR:DATA q 1+ +  s STR:LEN q - 1-  >str
   pkg XREF-PKG-PUBLIC CHECKER-RESOLVE:WL-PROBE ;

public

: CALL-BINDING ( str -- n n ) SCOPE-REC REC-CALL ;

\ A caller that needs definer semantics captures them with the same resolved
\ entry. Most call sites only need the target address.
: CALL-TARGET ( str -- n ) CALL-BINDING drop ;

\ CALL-TARGET for a runtime word the compiler itself calls: bound at the top
\ level, so no part or using of the code being compiled can stand in for it.
: TOP-TARGET ( str -- n ) TOP-REC REC-CALL drop ;

\ Where a compiled `[']` may take its xt from, or zero. An xt runs wherever it
\ is handed, so a tick binds no record TICK-REJECTED? rejects, owned or not.
: TICK-TARGET ( str -- n )
   SPELL-REC MATCH nullable
      none OF 0 ENDOF
      some OF
         dup TICK-REJECTED? if drop 0 exit then
         false REC-CODE drop
      ENDOF
   ;MATCH ;

-1 constant ARITY-NONE

\ Absent is tested as "not a count", not as a particular number: a width is a
\ count of cells and never negative, whichever vocabulary spelled the absence.
: SPELL-ARITY ( str -- n n )
   EFF-CELLS {: din:n dout:n :}
   din 0 < if ARITY-NONE ARITY-NONE exit then
   dout 0 < if ARITY-NONE ARITY-NONE exit then
   din dout ;

\ ---- and how many cells a layout token really moves ---------------------------
-1 constant MATCH-NONE               \ no dispatch cell count was proved for that token

: MATCH-CELLS ( n -- n )
   EFFECT-MATCH-CELLS {: w:n :}
   w 0 < if MATCH-NONE exit then
   w ;

\ ---- and how many cells a construction's instantiation ADDS -------------------
\ Absent is ZERO here rather than a rejection: this reader is asked about every
\ call, so absence is the ordinary case and means "adds nothing".
: CON-PADS ( n -- n )
   EFFECT-MATCH-CELLS {: w:n :}
   w 0 < if 0 exit then
   w ;

\ ---- and the number a generic member call adds for its receiver's instance --
\ Each is -1 when the checker did not know the instance: the call runs the word.
: MEMBER-OFFSET ( n -- n ) EFFECT-MEMBER-OFFSET ;
: MEMBER-SPAN ( n -- n n ) EFFECT-MEMBER-SPAN ;
: MEMBER-STRIDE ( n -- n ) EFFECT-MEMBER-STRIDE ;

\ ---- and the literal inputs a call takes on top of its checked site inputs ---
\ Tier 0 pushes them, deepest first, just before the call.
: CALL-EXTRAS ( n -- n ) {: ix:n :}
   ix EFFECT-INIT-LAYOUT 2drop 0 >= if 3 exit then
   ix EFFECT-FIELD-SPAN drop 0 >= if 2 exit then
   ix CON-PADS ;

: CALL-EXTRA ( n n -- n ) {: ix:n k:n :}
   ix EFFECT-INIT-LAYOUT {: width:n bytes:n align:n :}
   width 0 >= if
      k 0= if width exit then
      k 1 = if bytes exit then
      align exit
   then
   ix EFFECT-FIELD-SPAN {: off:n extent:n :}
   off 0 >= if
      k 0= if off exit then
      extent exit
   then
   0 ;

private

\ ---- and which cell a deferred word dispatches through ------------------------
\ The trailer is recognised by DEFER-MAGIC and never by its shape, because an
\ ordinary integer may hold any value.
CAST: >TRAILER-CELL ( n -- ^n )
: TRAILER@ ( n -- n ) >TRAILER-CELL @ ;

public

\ A deferred word's code record carries the trailer's exact location, retired
\ or not: retirement leaves the cell and the code that dispatches through it.
\ A data word cannot qualify by putting the magic in its body, and a record
\ with no code bytes, a package record live or retired, has no trailer.
: TRAILER-CELL ( ^n -- n )
   {: rec:^ :}
   rec XREF-START 0= if 0 exit then
   rec XREF-CODE-BYTES 0= if 0 exit then
   rec XREF-FLAGS DKIND:MASK DNAME-COPY or and 0<> if 0 exit then
   rec XREF-START  rec XREF-LEN +  {: meta:n :}
   meta TRAILER@ DEFER-MAGIC <> if 0 exit then
   meta 8 + TRAILER@ ;

\ The selected live record's dispatch cell: a retired one no spelling names.
: REC-DEFER-CELL ( ^n -- n )
   {: rec:^ :}
   rec XREF-RETIRED? if 0 exit then
   rec TRAILER-CELL ;

\ ---- and the steps a copy word's mention lowers -------------------------------
\ An immediate word runs where it is mentioned, so it is none.
: COPY? ( ^n -- bool ) XREF-FLAGS DNAME-COPY DNAME-IMM or and DNAME-COPY = ;

\ A copy word's trailer: its steps' byte count, the steps, then zero bytes to a
\ whole instruction.
: COPY-TRAILER ( ^n -- str ) {: rec:^ :}
   rec XREF-START  rec XREF-LEN +  >TRAILER-CELL BYTE-VIEW {: at:^ :}
   at  at c@ 4 + -4 and >str ;

private
\ Trailer t's steps, after its count byte; none for an empty t.
: TRAILER-STEPS ( str -- str ) {: t:str :}
   t STR:LEN 0= if t exit then
   t STR:DATA 1+  t STR:DATA c@  >str ;
public

: COPY-STEPS ( ^n -- str ) COPY-TRAILER TRAILER-STEPS ;

\ ---- and where a record's units start ------------------------------------------
\ A DNAME-UNITS record's code, with its defer or copy trailer if it has one, is
\ followed at the next code slot U by a u32 count word, then k u32 distances
\ back from U to each one's start, in code order, then a u32 shape word. The
\ count word holds k, the units past the first; the shape word holds the word's
\ register shape as two pass values (PASS-VALUE): the stack cells it takes in
\ registers in bits 0-15, the results it gives back in them in bits 16-31. A
\ `does>` definer and its clause's companion end at the same U and share the
\ trailer. UNITS-AT answers U, 0 for a record with one unit.
: UNITS-AT ( ^n -- n ) {: rec:^ :}
   rec XREF-FLAGS DNAME-UNITS and 0= if 0 exit then
   rec XREF-START  rec XREF-LEN +
   rec TRAILER-CELL 0<> if 2 cells + then
   rec XREF-FLAGS DNAME-COPY and 0<> if rec COPY-TRAILER STR:LEN + then
   CODE-SPACE:SLOTS ;

private
: U32-AT ( n -- n ) >TRAILER-CELL BYTE-VIEW LE:U32@ ;
public

\ The count of units after the first whose starts trailer U holds.
: UNITS-MORE ( n -- n ) U32-AT ;

\ The bytes a units trailer for k units past the first takes.
: UNITS-SIZE ( n -- n ) 2 + 4 * ;

\ A shape word for the in and out pass values.
: SHAPE-WORD ( n n -- n ) {: in:n out:n :} out 16 lshift in or ;

\ Trailer U's register shape, the in and out pass values; 0 0 for U = 0.
: UNIT-SHAPE ( n -- n n ) {: u:n :}
   u 0= if 0 0 exit then
   u  u UNITS-MORE 1+ 4 * +  U32-AT {: w:n :}
   w $FFFF and  w 16 rshift $FFFF and ;

\ Where unit j + 1 starts, j from 0, by trailer U.
: UNIT-START ( n n -- n ) {: u:n j:n :}  u  u 4 + j 4 * + U32-AT - ;

\ A step is its code, then its value: none for an operation (1 up to STEP-IF) or a branch step (STEP-IF, STEP-ELSE, STEP-THEN); 8 bytes, low first, relocated in place, for STEP-ADDR's
\ address and STEP-CALL's entry, then its in and out pass values as UNIT-SHAPE's, a u16 each, low first (CALL-BYTES!); else a signed LEB128. No version: a new meaning for a value needs a stage.
0 constant STEP-LIT
248 constant STEP-IF
249 constant STEP-ELSE
250 constant STEP-THEN
251 constant STEP-CALL
252 constant STEP-OPEN
253 constant STEP-LOCAL
254 constant STEP-BIND
255 constant STEP-ADDR

\ The STEP-BIND value of n locals and their float mask: bit i set when the
\ group's cell i, counted from the deepest, is a float bind's, then bit n, so
\ n is the value's bit length less one.
: BIND-VALUE ( n n -- n ) {: n:n mask:n :} 1 n lshift mask or ;

\ A STEP-BIND value's count n and float mask.
: BIND-SPLIT ( n -- n n ) {: v:n :}
   0 begin v over 1+ rshift 0<> while 1+ repeat {: n:n :}
   n  v  1 n lshift 1- and ;

\ The most cells a pass value carries, one per pass register; its count field's
\ mask, the field 3 bits wide.
7 constant PASS-REGS

\ A pass value, the cells one direction of a call carries in registers: their
\ count n, at most PASS-REGS, in bits 0-2, and their float mask above, bit 3 + i
\ set when cell i, counted from the deepest, is a float; 0 for none. Every call
\ a word compiles reads two counts, so a count is one `and`.
: PASS-VALUE ( n n -- n ) {: n:n mask:n :} mask 3 lshift n or ;

\ The cells pass value v carries.
: PASS-CELLS ( n -- n ) PASS-REGS and ;

\ A pass value's count n and float mask.
: PASS-SPLIT ( n -- n n ) {: v:n :} v PASS-REGS and  v 3 rshift ;

\ Pass value v cut to its top k cells, the mask shifted with it.
: PASS-TOP ( n n -- n ) {: v:n k:n :}
   v PASS-SPLIT {: n:n mask:n :}
   n k <= if v exit then
   k  mask n k - rshift  PASS-VALUE ;

\ The low n bits of mask t in reverse order.
: LOW-REVERSED ( n n -- n ) {: n:n t:n :}
   0  n 0 ?do  t n 1- i - rshift 1 and  i lshift or  loop ;

\ The pass value of a row's top cells, at most PASS-REGS, from its width and
\ its float mask counted from the top (CHECK:EFF-ROW-SHAPE).
: TOP-PASS ( n n -- n ) {: cells:n top:n :}
   cells PASS-REGS min {: n:n :}
   \ The common case's short path: no float cell.
   top 0= if n exit then
   top  1 n lshift 1-  and {: t:n :}
   n  n t LOW-REVERSED  PASS-VALUE ;

\ The pass values of the top cells a call of the definition spelled s takes and
\ gives back; 0 0 when din and dout are not fixed cells over one row tail.
: SPELL-PASSES ( str -- n n )
   PENDING-QUERY 0= if 0 0 exit then
   EFFQ-DIN @ EFF-ROW-SHAPE {: i:n imask:n itail:n :}
   i 0 < if 0 0 exit then
   i imask TOP-PASS {: in:n :}
   EFFQ-DOUT @ EFF-ROW-SHAPE {: o:n omask:n otail:n :}
   o 0 <  itail otail <> or if 0 0 exit then
   in  o omask TOP-PASS ;

\ A STEP-OPEN value: output operand q, counted from the top, above the six
\ bits of k, the next step's name in its group of at most 62, 0 for a `@`.
: OPEN-VALUE ( n n -- n ) {: q:n k:n :} q 6 lshift k or ;

\ A STEP-OPEN value's q and k.
: OPEN-SPLIT ( n -- n n ) {: v:n :} v 6 rshift  v 63 and ;

\ A STEP-CALL value: the entered address to above the out and in pass values,
\ ten bits each, so to must stay below 2^44, as every target's code region does.
: CALL-VALUE ( n n n -- n ) {: to:n in:n out:n :} to 20 lshift  out 10 lshift or  in or ;

\ A STEP-CALL value's entered address and register shape, the in and out pass values.
: CALL-SPLIT ( n -- n n n ) {: v:n :} v 20 rshift  v $3FF and  v 10 rshift $3FF and ;

\ The bytes of a STEP-CALL step: its code, the address, then the in and out
\ pass values as CALL-VALUE packs them, 3 bytes, low first.
12 constant CALL-STEP-BYTES

\ STEP-CALL value v's bytes at a, after the code: the address, then the in and
\ out pass values.
: CALL-BYTES! ( n ^u8 -- ) {: v:n a:^ :}
   v 20 rshift a LE:U64!
   v $FFFF and  a 8 + LE:U16!  v 16 rshift $F and >U8  a 10 + c! ;

\ Whether step code op carries a LEB128 value.
: STEP-LEB? ( n -- bool ) {: op:n :}
   op STEP-LIT =  op STEP-LOCAL = or  op STEP-BIND = or  op STEP-OPEN = or ;

\ The step at offset at of steps s: its code, its value, 0 for an operation,
\ and the next step's offset.
: STEP-NEXT ( str n -- n n n ) {: s:str at:n :}
   s STR:DATA at + c@ {: op:n :}
   s STR:DATA at 1+ + {: a:^ :}
   op STEP-LEB? if
      a  s STR:LEN at 1+ -  >str WLEB:S64@ {: v:n len:n :}
      op v  at 1+ len + exit
   then
   op STEP-ADDR = if  op  a LE:U64@  at 9 + exit  then
   op STEP-CALL = if
      op  a LE:U64@ 20 lshift  a 8 + LE:U16@ or  a 10 + c@ 16 lshift or  at CALL-STEP-BYTES + exit
   then
   op 0  at 1+ ;

\ Q runs on each STEP-ADDR and STEP-CALL step of trailer t in order, given the
\ offset of its 8 bytes from t's start, its code and its address.
: EACH-ADDR-STEP ( R str [ R n n n -- R ] -- R )
   {: t:str q :}
   t TRAILER-STEPS {: s:str :}
   0 begin dup s STR:LEN < while
      {: at:n :}
      s at STEP-NEXT {: op:n v:n next:n :}
      op STEP-ADDR = if  at 2 + op v q execute  then
      op STEP-CALL = if  at 2 + op v CALL-SPLIT 2drop q execute  then
      next
   repeat drop ;

\ ---- and the engine word a does> body leaves through --------------------------
private
CAST: PATCH>N ( [ n str -- ] -- n )

public
\ The engine's own, whatever the compiled source's package scope.
: DOES-PATCH-ENTRY ( -- n ) ['] does-patch PATCH>N ;

seal-package

;package
