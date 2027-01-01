\ t0.f - the tier 0 compiler's front end, package COMP.
\
\ Compiles one definition's body text (layout.f BODY-TEXT's block at `;`,
\ src/habu/interpreter.f DEF-COMPILE) from the tape the checker's scan reports,
\ through the step every native compiler shares
\ (src/compiler/native/definition.f), and emits through
\ src/habu/t0-emit.f's EMIT- words to the selected emitter. A name, a tick's
\ operand and `is`'s operand lower from the record the checker bound; spelling
\ is looked up only by IMM-TOKEN.
\ COMPILE-FIXED builds the body of a `constant`, `create`, `defer` or child,
\ which has no text, through the same step.

require src/core/exit-status.f
require src/lib/prelude.f
require src/lib/error.f
require src/core/bytes.f
require src/core/checker.f
require src/compiler/native/checker-owner.f
require src/compiler/fixed-body.f
require src/compiler/native/dict.f
require src/core/prefix-boundary.f
require src/core/type-family.f
require src/habu/intern.f
require src/compiler/target.f
require src/compiler/binding.f
require src/compiler/native/abi.f
require src/compiler/native/publish.f
require src/compiler/native/definition.f
require src/compiler/native/callback-stub.f
require src/compiler/native/shadow.f
require src/habu/t0-emit.f
require src/compiler/native/emission.f
require src/lib/span.f
require src/arch/wasm/leb.f

package COMP

EXPORT BODY-ITEMS:EFFECT-CELL
EXPORT BOOT:xt!
EXPORT CHECK:BODY-ARM
EXPORT CHECK:DISARMER
EXPORT CHECK:IMM-HELP
EXPORT CHECK:IMM-MESSAGE
EXPORT CHECK:UNDEFINED-RECORD
EXPORT XREF:XREF-PRIVATE-WL

\ ---- the tape ----------------------------------------------------------------
\ THE ORDINALS. The checker files what it proved about a token under that
\ token's ordinal (src/core/checker.f SCAN-REPORT), and the tape holds one entry
\ per ordinal: the name is 0, the signature reports nothing, a string literal
\ with its opener is one, `[char]` with its operand is one, and a
\ tick's or `is`'s operand is one after its keyword. A quotation's first
\ ordinal is recorded where it is skipped; the does> clause's follows its
\ `does>`.
\
\ THE TAPE. Entry k is the token the checker's scan reported as ordinal k (the
\ runtime compiler's observer lays it): its span, an offset and a length in
\ the definition's text, and the event the checker filed for it, a kind of
\ CHECKER-TAPE's and its two arguments. A string token keeps its body's length,
\ and an escaped one a copy of its decoded body in BODIES, since the checker's
\ buffer outlives no token.
TYPED-VARIABLE TXT str SCRATCH-ONLY
DYNAMIC-BUFFER TOKEN-OFF n
DYNAMIC-BUFFER TOKEN-LEN n
DYNAMIC-BUFFER TOKEN-KIND n
DYNAMIC-BUFFER TOKEN-A0 n
DYNAMIC-BUFFER TOKEN-A1 n
DYNAMIC-BUFFER TOKEN-U n               \ a string's body length
DYNAMIC-BUFFER TOKEN-AT n              \ where an escaped string's body starts in BODIES, else -1
DYNAMIC-BUFFER TOKEN-LOST n            \ the family of a width its token lost (-1 for none), or NO-LOSS
DYNAMIC-BUFFER BODIES u8
variable BODIES-N
variable TOKENS                        \ the tokens laid
\ The tokens each TOKEN- array has room for. Scratch, as the arrays' capacity
\ is, so a written image or program holds 0 and reserves again.
SCRATCH-VARIABLE TOKEN-CAP
variable SPLIT                       \ a does> definer's `does>` token, or -1
-1 constant K-NONE                   \ a token the checker filed no event for: the `does>`
-2 constant NO-LOSS                  \ a token that lost no width
0 constant CF-QUOT-OPEN              \ a K-CONTROL token's a0 for `[:` (src/core/checker.f CF-CODE)
1 constant CF-QUOT-CLOSE             \ and for `;]`
2 constant CF-IF                     \ `if`, and so on in the checker's list
3 constant CF-ELSE
4 constant CF-THEN
5 constant CF-CASE
6 constant CF-OF
7 constant CF-ENDOF
8 constant CF-ENDCASE
10 constant CF-BEGIN
11 constant CF-UNTIL
12 constant CF-AGAIN
13 constant CF-WHILE
14 constant CF-REPEAT
15 constant CF-DO
16 constant CF-?DO
17 constant CF-LOOP
18 constant CF-+LOOP
19 constant CF-I
20 constant CF-J
21 constant CF-EXIT
22 constant CF-LEAVE
23 constant CF-UNLOOP
24 constant CF-RECURSE
25 constant CF-TOR                   \ `>r`, then `r>` and `r@` (RS-KEYWORD)
26 constant CF-RFROM
27 constant CF-RFETCH
variable ORD                         \ the ordinal of the token the walk reads next
variable CUT                         \ the byte just past `does> `, or 0

: TXT$ ( -- ^u8 ) TXT @ STR:DATA ;

\ Token k's span, empty past the tape.
: TOKEN$ ( n -- str ) {: k:n :}
   k TOKENS @ >= if TXT$ 0 >str exit then
   TXT$ k TOKEN-OFF @ +  k TOKEN-LEN @ >str ;

\ The token the walk reads next, which it then passes.
: NEXT$ ( -- str )
   ORD @ TOKEN$
   ORD @ TOKENS @ < if 1 ORD +! then ;

EXPORT CHECKER-TAPE:K-CONTROL

: QUOT-END? ( n -- bool ) {: k:n :}
   k TOKEN-KIND @ K-CONTROL =  k TOKEN-A0 @ CF-QUOT-CLOSE =  and ;

\ Whether the unit ends at token k: the tape does, or a quotation's `;]`.
: END-AT? ( n -- bool ) {: k:n :}
   k TOKENS @ >= if true exit then
   k QUOT-END? ;

\ ---- rejections --------------------------------------------------------------
\ Each word prints one rejection at the token it is given and throws the
\ reject status; a body token places while the body's source is armed (RUN).
: SAY ( str -- ) REJECTION:EMIT-STR ;

\ Code in a rejection's text sits in backticks.
: TICKS ( str -- ) {: s:str :}
   96 REJECTION:EMIT1  s SAY  96 REJECTION:EMIT1 ;

: REJECT ( -- ) EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A closer, a `;]` or an arm word with no structure of its kind open.
: STRAY ( str -- ) {: s:str :}
   s" E-T0-CONTROL" REJECTION:OPEN
   s TICKS  s"  does not close or continue a structure open here" SAY
   s REJECTION:AT  s" no matching structure is open" SAY
   REJECTION:HELP  s" open the structure " SAY  s TICKS
   s"  belongs to before it, and close the structures inside that one first" SAY
   REJECT ;

: CONTROL-FAULT ( -- ) ORD @ 1- TOKEN$ STRAY ;

\ A loop word outside the loops it reads.
: NO-LOOP ( str -- ) {: s:str :}
   s" E-T0-CONTROL" REJECTION:OPEN
   s TICKS  s"  is outside the loops it needs" SAY
   s REJECTION:AT  s" not inside enough loops" SAY
   REJECTION:HELP  s" use " SAY  s TICKS
   s"  inside a `do` ... `loop`; `j` needs two nested loops" SAY
   REJECT ;

\ The token that ended a unit with a structure still open.
: UNCLOSED ( str -- ) {: s:str :}
   s" E-T0-CONTROL" REJECTION:OPEN
   s" a control structure is still open at " SAY  s TICKS
   s REJECTION:AT  s" the structure must close before this" SAY
   REJECTION:HELP
   s" close each `if`, `begin`, `do`, `case`, `MATCH` and `[:` before " SAY  s TICKS
   REJECT ;

\ A `does>` the head's walk does not end at.
: SPLIT-AWAY ( str -- ) {: s:str :}
   s" E-T0-CONTROL" REJECTION:OPEN
   s TICKS  s"  is not at the top level of the definer's body" SAY
   s REJECTION:AT  s" inside a nested unit" SAY
   REJECTION:HELP
   s" write `does>` in the definer's own body, outside every `[:` ... `;]`" SAY
   REJECT ;

\ A record with no compiled reference: retired, or never given code.
: NO-CODE ( str -- ) {: s:str :}
   s" E-T0-UNSUPPORTED" REJECTION:OPEN
   s TICKS  s"  has no compiled code to call" SAY
   s REJECTION:AT  s" no compiled code" SAY
   REJECTION:HELP  s" define " SAY  s TICKS
   s"  before this point: a word `undefine` retired has no code" SAY
   REJECT ;

: NO-LOCAL ( str -- ) {: s:str :}
   s" E-T0-UNSUPPORTED" REJECTION:OPEN
   s" the quotation cannot reach the local read at " SAY  s TICKS
   s REJECTION:AT  s" not in the quotation's record" SAY
   REJECTION:HELP
   s" pass the local's value to the quotation on the stack" SAY
   REJECT ;

\ A token whose event the walk has no case for.
: NO-EVENT ( str -- ) {: s:str :}
   s" E-T0-UNSUPPORTED" REJECTION:OPEN
   s" the compiler has no code for " SAY  s TICKS
   s REJECTION:AT  s" not compiled" SAY
   REJECTION:HELP  s" write " SAY  s TICKS
   s"  as a call, a literal or a control word" SAY
   REJECT ;

\ A name bound to no record, even in an unchecked body, called in the body of
\ d du, empty for a tick's operand.
: NOT-FOUND ( str str -- ) {: s:str d:str :}
   s d UNDEFINED-RECORD REJECT ;

\ Rejects a tick of an engine-internal record or a scope entry.
: NO-TICK ( str -- ) {: s:str :}
   s" E-UNDEFINED" REJECTION:OPEN
   s" compiled code cannot call " SAY  s TICKS
   s REJECTION:AT  s" no tick of this word" SAY
   REJECTION:HELP  s" call " SAY  s TICKS  s"  directly instead of ticking it" SAY
   REJECT ;

\ `is` with no operand before the body's end.
: IS-ALONE ( str -- ) {: s:str :}
   s" E-T0-DEFER" REJECTION:OPEN
   s TICKS  s"  names no deferred word" SAY
   s REJECTION:AT  s" no operand follows" SAY
   REJECTION:HELP  s" name the deferred word after it, as `[: IMPL ;] is W`" SAY
   REJECT ;

: NO-DEFER ( str -- ) {: s:str :}
   s" E-T0-DEFER" REJECTION:OPEN
   s" cannot find deferred word " SAY  s TICKS
   s REJECTION:AT  s" not found" SAY
   REJECTION:HELP  s" define " SAY  s TICKS
   s"  with `defer` before this point, or check its spelling" SAY
   REJECT ;

: NOT-DEFER ( str -- ) {: s:str :}
   s" E-T0-DEFER" REJECTION:OPEN
   s TICKS  s"  is not a deferred word" SAY
   s REJECTION:AT  s" `is` needs a deferred word" SAY
   REJECTION:HELP  s" declare it with `defer " SAY  s SAY
   s"  ( effect )`, or name a deferred word after `is`" SAY
   REJECT ;

\ A MATCH or construct token whose facts are missing or disagree.
: NO-FACTS ( str -- ) {: s:str :}
   s" E-T0-MATCH" REJECTION:OPEN
   s" the compiler has no family facts for " SAY  s TICKS
   s REJECTION:AT  s" no proved family or variant" SAY
   REJECTION:HELP
   s" name a declared family and its variants, as `MATCH fam v OF ... ENDOF ;MATCH` or `construct fam v`" SAY
   REJECT ;

\ A catch the checker filed no cell counts for: the throw path's depth is
\ unknown.
: NO-DEPTH ( str -- ) {: s:str :}
   s" E-T0-UNSUPPORTED" REJECTION:OPEN
   s" the compiler has no depth facts for " SAY  s TICKS
   s REJECTION:AT  s" the caught body's cells are not proved" SAY
   REJECTION:HELP
   s" catch a quotation or a ticked word whose effect is declared" SAY
   REJECT ;

\ The token in place of a MATCH arm's `of`.
: NO-OF ( str -- ) {: s:str :}
   s" E-T0-MATCH" REJECTION:OPEN
   s" a `MATCH` arm's variant is not followed by `of` at " SAY  s TICKS
   s REJECTION:AT  s" `of` expected here" SAY
   REJECTION:HELP  s" write each arm as `variant OF ... ENDOF`" SAY
   REJECT ;

: UNMODELED ( str -- ) {: s:str :}
   s" E-UNMODELED-IMMEDIATE" REJECTION:OPEN
   s IMM-MESSAGE
   s REJECTION:AT  s" immediate, not modeled" SAY
   REJECTION:HELP s IMM-HELP REJECT ;

\ ---- the control stack -------------------------------------------------------
\ THE CONTROL STACK holds each open structure's kind with the locals' frame
\ slots in scope where its block opened. `while` goes under its `begin`, as
\ Forth's orig/dest order has it, so `begin ... while ... while ... repeat
\ then` closes. A structure that does not close, or a loop word outside the
\ loops it needs, is E-T0-CONTROL, rejected before the emitter is called: the
\ EMIT- structured words trust this nesting. The rejection names the closer,
\ or the token that ended a unit with a structure still open: the stack keeps
\ no opener's token.
0 constant CS-IF
1 constant CS-ELSE
2 constant CS-BEGIN
3 constant CS-WHILE
4 constant CS-DO
5 constant CS-CASE
6 constant CS-OF
7 constant CS-ENDOF
8 constant CS-MATCH
9 constant CS-LAST                   \ a MATCH's last arm, which compares no tag
10 constant CS-NICHE

DYNAMIC-BUFFER CS-KIND n
DYNAMIC-BUFFER CS-LOC n              \ the locals' slots in scope where the block opened
DYNAMIC-BUFFER CS-HOME n             \ and the homes they held (HOME-USE)
DYNAMIC-BUFFER CS-FRAME bool         \ and whether the path held the frame (FRAME-MADE)
DYNAMIC-BUFFER CS-ARRIVED bool       \ a case or MATCH: whether a live arm's end reached its close
DYNAMIC-BUFFER CS-WID n              \ a MATCH's cells under its tag, all a niche's
DYNAMIC-BUFFER CS-LAY n              \ layout k's vregs from k*EMIT-VREGS, bottom first
DYNAMIC-BUFFER CS-LAY-N n            \ layout k's count, -1 unrecorded
DYNAMIC-BUFFER CS-KEPT n             \ nonzero: a loop head whose entry holds its kept facts
variable CS-N
variable DEAD                        \ nonzero: the fallthrough is unreachable

: LAY-ROOM ( n -- ) {: k:n :}
   k 1+ EMIT-VREGS * CS-LAY-RESERVE  k 1+ CS-LAY-N-RESERVE  k CACHE-ROOM ;

: LAY@ ( n n -- n ) {: k:n j:n :} k EMIT-VREGS * j + CS-LAY @ ;
: LAY! ( n n n -- ) {: v:n k:n j:n :} v k EMIT-VREGS * j + CS-LAY ! ;

\ The innermost open structure with a recorded layout, or -1.
: STEERING ( -- n )
   CS-N @ 1- begin dup 0 >= if dup CS-LAY-N @ 0< else false then while 1- repeat ;

\ ---- the virtual stack -------------------------------------------------------
\ THE VIRTUAL STACK. The top of the data stack lives in at most VS-MAX
\ entries, each a vreg plus an offset or a constant, and one more for DO-LOCAL's
\ stand-in until the next token drops it; below them it is in memory. Paths that
\ meet at an `else` or `then`, a `begin` loop's head and exits and a counted
\ loop's head and exit keep their values in registers: the opener records a
\ layout (SNAPSHOT, every entry in a vreg of its own) and each joining path
\ reconciles to it (RECONCILE); a loop whose body calls nothing keeps the cells
\ of the locals it reads and the data addresses it mentions in vregs across its
\ head too (THE LOOP HEADS). Every call that returns spills the virtual stack
\ but the cells its callee takes in registers (THE PASS LAYOUT), and every `case`
\ and MATCH join spills it whole, so those paths meet with it empty.
\ Entries may share a vreg (`dup`, `over`, a wide move's cell), and a vreg is
\ free only once no entry holds it (RELEASE). An operation that writes in place
\ takes the entry through OWN, which copies a shared vreg first; a whole overwrite
\ takes it through WRITE-TARGET, which may relabel it to a fresh vreg. A comparison
\ followed by `if`, `while` or `until` leaves its condition in the flags; otherwise
\ it pushes its flag into a free vreg.
\
\ THE OFFSETS. Adding a literal to an entry in a vreg changes its offset and
\ emits nothing, and a shuffle carries the offset. A fetch or store puts as much
\ of its address's offset in the instruction as the target encodes and adds the
\ rest first (MAT-ADDR); every other use of the entry, a join's layout included,
\ adds it first (ADD-OFF). Only an integer vreg has an offset other than 0.
\
\ A local's read takes the vreg that holds its cell, sharing one an entry
\ holds, and loads only when none does.
\
\ THE CLASSES (t0-emit.f). An entry's vreg is of the class its consumer wants:
\ a float operation's operands are float vregs, an `@` of a cell the checker
\ filed as a float (FLOAT-CELL?) loads into one, the words that move a whole
\ cell (a shuffle, a spill, a local's bind and read, a store's value) take the
\ class the entry has, `s>f` and `widen` answer a float vreg and `f>s` and
\ `narrow` take one, and every other operation wants integer. A wrong guess
\ costs EMIT-MOVs, never a wrong value: one, or two each turn in a loop whose
\ head keeps the cell (HEAD-RESTORE). A fill from memory goes to the class the
\ consumer wants, and a moving word's to integer, except that a fill landing in
\ a float vreg of the open structure's layout keeps it (STEER), and a float
\ bind's fill goes to float (BIND-CELLS).
\ A real literal's constant (K-FCONST) settles at a join in a float vreg. A target
\ with no float vreg answers integer to every want (CLASS). The stack holds at
\ most VS-MAX entries, no more than either class has vregs, so each argument
\ below that a free vreg exists holds within one class.
0 constant K-REG
1 constant K-CONST
2 constant K-FCONST                 \ a constant from a real literal

DYNAMIC-BUFFER VS-KIND n            \ reserved to EMIT-VREGS 1+ by RESET-STATE
DYNAMIC-BUFFER VS-VAL n
DYNAMIC-BUFFER VS-OFF n             \ 0 for a constant
variable VS-N
variable FREE                       \ bit k set: no entry holds vreg k

\ The integer vregs an entry is allocated, every one but the homes (THE HOMES).
: POOL ( -- n ) EMIT-IREGS EMIT-HOMES - ;

: HOME-MASK ( -- n ) 1 EMIT-IREGS lshift  1 POOL lshift - ;

: ALL-FREE ( -- n ) 1 EMIT-VREGS lshift 1-  HOME-MASK xor ;

\ The class a want of class fl gets: float only where the target has float
\ vregs.
: CLASS ( bool -- bool ) EMIT-IREGS EMIT-VREGS < and ;

: INT-MASK ( -- n ) 1 POOL lshift 1- ;

\ The vregs of class fl.
: CLASS-MASK ( bool -- n ) if ALL-FREE INT-MASK xor else INT-MASK then ;

: VS-MAX ( -- n )
   EMIT-VREGS EMIT-IREGS - {: f:n :}
   f 0= if POOL exit then
   POOL f min ;

: TOP ( -- n ) VS-N @ 1- ;

: REG? ( n -- bool ) VS-KIND @ K-REG = ;

: VREG@ ( n -- vreg ) VS-VAL @ >VREG ;

-1 constant NO-ENTRY                \ an entry index HOLDERS skips none for

\ How many entries other than entry x hold vreg v.
: HOLDERS ( n n -- n ) {: v:n x:n :}
   0 VS-N @ 0 ?do i x <> i REG? and i VS-VAL @ v = and if 1+ then loop ;

\ The bit of vreg v its RELEASE frees, 0 for a home or a vreg an entry holds.
: FREED ( vreg -- n ) {: v:vreg :}
   v HOME? if 0 exit then
   v VREG>N {: n:n :}
   n NO-ENTRY HOLDERS 0<> if 0 exit then
   1 n lshift ;

\ Free a vreg once no entry holds it; one an entry still holds stays allocated.
\ A home is never allocated.
: RELEASE ( vreg -- ) FREED FREE @ or FREE ! ;

: ENTRY! ( n n n -- ) {: kind:n val:n k:n :}
   kind k VS-KIND !  val k VS-VAL !  0 k VS-OFF ! ;

: COPY-ENTRY ( n n -- ) {: from:n to:n :}
   from VS-KIND @ from VS-VAL @ to ENTRY!
   from VS-OFF @ to VS-OFF ! ;

: REMOVE ( n -- ) {: k:n :}
   k REG? k VS-VAL @ {: reg:bool v:n :}
   VS-N @ k 1+ ?do i i 1- COPY-ENTRY loop
   VS-N @ 1- VS-N !
   reg if v >VREG RELEASE then ;

\ Vreg n, which no entry holds, allocated.
: CLAIM ( n -- vreg ) {: n:n :}
   1 n lshift invert FREE @ and FREE !
   n >VREG ;

\ The vregs of mask n that hold no cell or address.
: SPARE ( n -- n ) CACHED @ invert and ;

\ The bit of the lowest vreg of mask m, which is not 0, one that holds no cell
\ or address first: the vreg LOWEST claims.
: CLAIM-BIT ( n -- n ) {: m:n :}
   m SPARE dup 0= if drop m then  dup negate and ;

\ The vreg of mask m that CLAIM-BIT names, claimed.
: LOWEST ( n -- vreg ) CLAIM-BIT trailing-zeros CLAIM ;

\ The highest vreg of mask m, which is not 0, one that holds no cell or address
\ first.
: HIGHEST ( n -- vreg ) {: m:n :}
   m SPARE dup 0= if drop m then {: pick:n :}
   EMIT-VREGS 1- begin 1 over lshift pick and 0= while 1- repeat CLAIM ;

\ The vreg holding the cell or address of key k, claimed when free, or -1.
: KEY-HELD ( n -- n ) {: k:n :}
   k KEY-VREG {: v:n :}
   v 0< if -1 exit then
   1 v lshift FREE @ and 0<> if v CLAIM drop then
   v ;

\ Whether r holds a cell or address, which a local's last read or an address
\ built for one mention forgets, and a free vreg of r's class holds none.
: KEEP-CELL? ( vreg -- bool ) {: r:vreg :}
   1 r VREG>N lshift CACHED @ and 0= if false exit then
   FREE @ r FLOAT? CLASS-MASK and SPARE 0<> ;

\ Whether no later word reads r: no entry holds it and it holds no cell or
\ address. A vreg TAKE handed out may be free yet read, so none is held when
\ this is asked.
: SPENT? ( vreg -- bool ) {: r:vreg :}
   1 r VREG>N lshift  FREE @ CACHED @ invert and  and 0<> ;

\ How many entries hold vreg v at offset off.
: AT-OFF ( n n -- n ) {: v:n off:n :}
   0 VS-N @ 0 ?do
      i REG? i VS-VAL @ v = and i VS-OFF @ off = and if 1+ then
   loop ;

\ The entries holding vreg v at offset off moved to vreg d at offset 0.
: REBASE ( n n n -- ) {: v:n off:n d:n :}
   VS-N @ 0 ?do
      i REG? i VS-VAL @ v = and i VS-OFF @ off = and if K-REG d i ENTRY! then
   loop ;

\ Entry k's offset added, for it and the entries of the same vreg and offset: in
\ place, or in another vreg when an entry holds the vreg at another offset,
\ KEEP-CELL? keeps its cell or it is a home. An integer vreg is then free:
\ KEEP-CELL? saw one, or k's vreg is a home or shared while the entries and
\ taken vregs are at most VS-MAX. So nothing is evicted and k stays put.
: ADD-OFF ( n -- ) {: k:n :}
   k VS-OFF @ {: off:n :}
   off 0= if exit then
   k VREG@ {: a:vreg :}
   a VREG>N {: v:n :}
   v NO-ENTRY HOLDERS  v off AT-OFF  <>  a KEEP-CELL? or  a HOME? or
   if FREE @ INT-MASK and LOWEST else a then {: d:vreg :}
   d a off EMIT-ADD
   v off d VREG>N REBASE
   a RELEASE ;

: ADD-OFFS ( -- ) VS-N @ 0 ?do i ADD-OFF loop ;

: SPILL-ENTRY ( n -- ) {: k:n :}
   k ADD-OFF
   k REG? if k VREG@ k EMIT-SPILL exit then
   k VS-VAL @ k EMIT-SPILL-LIT ;

: PUSH-ENTRY ( n -- ) {: n:n :}
   0 ADD-OFF
   0 REG? if 0 VREG@ n EMIT-PUSH exit then
   0 VS-VAL @ n EMIT-PUSH-LIT ;

: EVICT ( -- )
   1 PUSH-ENTRY
   0 REMOVE ;

: ROOM ( -- )
   VS-N @ VS-MAX = if EVICT then ;

\ A vreg of class fl (CLASS) no entry or TAKE holds. A caller holding a taken
\ vreg ALLOCs only for an entry with none, at most VS-MAX - 1 entries being
\ left, so a vreg is free; with none taken, entries holding every vreg of the
\ class hold one each, so EVICT from the bottom frees one.
: ALLOC ( bool -- vreg )
   CLASS CLASS-MASK {: m:n :}
   begin FREE @ m and 0= while EVICT repeat
   FREE @ m and LOWEST ;

\ ALLOC of an integer vreg, the highest: an address kept there leaves the lower
\ ones to the values fetched through it.
: ALLOC-HIGH ( -- vreg )
   begin FREE @ INT-MASK and 0= while EVICT repeat
   FREE @ INT-MASK and HIGHEST ;

: PUSH-REG ( vreg -- ) {: r:vreg :}
   K-REG r VREG>N VS-N @ ENTRY!
   VS-N @ 1+ VS-N ! ;

\ Key gone from the facts the open structures opened without the frame keep, the
\ outermost ones: past a local's last read no join of theirs puts its cell back.
: KEPT-FORGET ( n -- ) {: key:n :}
   CS-N @ 0 ?do
      i {: k:n :}
      k CS-FRAME @ if leave then
      k CACHE-MASK @ NO-ARRIVAL <> if
         k CACHE-MASK @  dup begin dup 0<> while
            dup trailing-zeros {: v:n :}
            k v KEPT-KEY @ key = if  swap 1 v lshift invert and swap  then
            dup 1- and
         repeat drop
         k CACHE-MASK !
      then
   loop ;

\ Vreg r pushed for a read of key's cell, key being the local's, not r's fact's
\ (SLOT-PUT); unknown and forgotten (KEPT-FORGET) unless the local is read again.
: PUSH-READ ( vreg n bool -- ) {: r:vreg key:n again:bool :}
   r PUSH-REG
   again if exit then
   key KEPT-FORGET
   r CACHE-DROP ;

: PUSH-KIND ( n n -- ) {: kind:n v:n :}
   ROOM
   kind v VS-N @ ENTRY!
   VS-N @ 1+ VS-N ! ;

: PUSH-CONST ( n -- ) K-CONST swap PUSH-KIND ;

: SPILL-ALL ( -- )
   VS-N @ {: n:n :}
   n 1 ?do n i - SPILL-ENTRY loop
   n 0 > if n PUSH-ENTRY then
   0 VS-N !
   ALL-FREE FREE ! ;

\ The vreg layout s names for entry j, counted from the bottom, or -1 for none
\ or an entry above it.
: AIM ( n n -- n ) {: s:n j:n :}
   s 0< if -1 exit then
   j s CS-LAY-N @ >= if -1 exit then
   s j LAY@ ;

\ The vregs layout s names for entries 0 .. j-1.
: HELD-BACK ( n n -- n ) {: s:n j:n :}
   0 j 0 ?do s i AIM dup 0< if drop else 1 swap lshift or then loop ;

\ Steers a fill of class fl: a value filled after a call inside a loop or an
\ `if` lands in the vreg the back edge or `then` needs, when it is of that
\ class. A layout's float vreg makes the fill float whatever fl is, since the
\ value is on its way there. ENSURE asks for at most VS-MAX entries, so with
\ the held-back vregs aside one of the class is free for LOWEST and nothing is
\ evicted.
: STEER ( n n bool -- vreg ) {: s:n j:n fl:bool :}
   s j AIM {: g:n :}
   g 0< if fl else g >VREG FLOAT? fl or then CLASS CLASS-MASK {: m:n :}
   g 0< if false else 1 g lshift FREE @ m and and 0<> then if g CLAIM exit then
   s j HELD-BACK invert FREE @ and m and LOWEST ;

: FILL-ENTRY ( n n n bool -- ) {: s:n k:n m:n fl:bool :}
   s k fl STEER {: r:vreg :}
   k 0= if r m EMIT-POP else r k m - EMIT-FILL then
   K-REG r VREG>N k ENTRY! ;

\ At least k entries, those filled from memory in vregs of class fl.
: ENSURE-AS ( n bool -- ) {: k:n fl:bool :}
   VS-N @ k >= if exit then
   k VS-N @ - {: m:n :}
   VS-N @ 0 ?do VS-N @ 1- i - dup m + COPY-ENTRY loop
   STEERING {: s:n :}
   m 0 ?do s m 1- i - m fl FILL-ENTRY loop
   VS-N @ m + VS-N ! ;

: ENSURE ( n -- ) false ENSURE-AS ;

\ THE SLOT CLASSES. A local's slot is reloaded (KEY-CELL) in the class of the
\ vreg last stored to it (SLOT-PUT), which for a float bind filled from memory
\ is float (BIND-CELLS), or that a read or a loop's head last copied it into
\ (CROSS, HEAD-CROSS, HEAD-UNCROSS); a slot with none is integer. Paths that
\ meet keep whichever came last in the text, which is only a guess.
DYNAMIC-BUFFER SLOT-FL n             \ by slot: nonzero for float
variable SLOT-FL-N                   \ the slots SLOT-FL holds

: SLOT-FL! ( bool n -- ) {: fl:bool k:n :}
   k SLOT-FL-N @ >= if
      k 1+ SLOT-FL-RESERVE
      k 1+ SLOT-FL-N @ ?do 0 i SLOT-FL ! loop
      k 1+ SLOT-FL-N !
   then
   fl bool>n k SLOT-FL ! ;

\ Key k's class; a record cell's (k < 0) is integer.
: SLOT-FL? ( n -- bool ) {: k:n :}
   k 0<  k SLOT-FL-N @ >=  or if false exit then
   k SLOT-FL @ 0<> ;

\ Entry k and those holding its vreg at offset 0 moved to a copy in a vreg of class
\ fl, which ALLOC finds free; the copy takes a cell not HELD, a slot's reloading in fl.
: CROSS ( n bool -- vreg ) {: k:n fl:bool :}
   k VS-VAL @ {: rn:n :}
   fl ALLOC {: d:vreg :}
   rn >VREG HELD? {: held:bool :}
   d rn >VREG EMIT-MOV
   1 rn lshift CACHED @ and 0<>  held 0= and  if
      rn CACHE-KEY @ {: key:n :}
      key LIMIT-KEY < if
         d key CACHE-FILE
         key SLOT-KEY? if fl key SLOT-FL! then
      then
   then
   rn 0 d VREG>N REBASE
   rn >VREG RELEASE
   d ;

\ Entry k in a vreg of class fl (CLASS): a constant built there, an entry of
\ the other class copied (CROSS). A constant entry means a vreg is free, so
\ ALLOC evicts nothing and k stays put.
: MAT-AS ( n bool -- vreg ) {: k:n fl:bool :}
   fl CLASS {: c:bool :}
   k ADD-OFF
   k REG? if
      k VREG@ FLOAT? c xor 0= if k VREG@ exit then
      k c CROSS exit
   then
   c ALLOC {: r:vreg :}
   k VS-VAL @ r EMIT-LIT
   K-REG r VREG>N k ENTRY!
   r ;

: MAT ( n -- vreg ) false MAT-AS ;

\ Entry k in a vreg of the class it has, a constant in an integer one, for a
\ word that moves the whole cell.
: MAT-ANY ( n -- vreg ) {: k:n :}
   k ADD-OFF
   k REG? if k VREG@ exit then
   k MAT ;

\ Entry k, an address, as a base vreg and the offset a w-byte access encodes; the
\ entry then holds the base. An offset another entry holds the vreg at too is
\ added whole, so both share the sum.
: MAT-ADDR ( n width -- vreg n ) {: k:n w:width :}
   k VS-OFF @ {: off:n :}
   off w EMIT-DISP? if 0 k VS-OFF !  k MAT off exit then
   k VS-VAL @ off AT-OFF 1 = if off w EMIT-DISP-PART else 0 then {: disp:n :}
   off disp - k VS-OFF !
   k MAT disp ;

\ The offset of every entry that holds vreg r added.
: ADD-HELD ( vreg -- ) VREG>N {: v:n :}
   VS-N @ 0 ?do i REG? i VS-VAL @ v = and if i ADD-OFF then loop ;

\ The top entry's vreg, off the stack, held at no offset. Entries below may share
\ it, and REMOVE of the last frees it; the caller writes it only once none does.
: TAKE ( -- vreg )
   1 ENSURE
   TOP MAT {: r:vreg :}
   r ADD-HELD
   VS-N @ 1- VS-N !
   r ;

: SHARED? ( n n -- bool ) {: k:n x:n :} k VS-VAL @ x HOLDERS 1 > ;

\ Entry k moved to a fresh vreg of class fl. A vreg of the class is free, as
\ one is while k's is shared, KEEP-CELL? holds, k's is a home or of the other
\ class, so ALLOC evicts nothing and k stays put.
: RELABEL ( n bool -- vreg ) {: k:n fl:bool :}
   fl ALLOC {: d:vreg :}
   K-REG d VREG>N k ENTRY!
   d ;

\ Whether entry k, written in place while entry x is consumed, is in a vreg
\ shared with a third entry, one whose cell KEEP-CELL? keeps or a home.
: COPIES? ( n n -- bool ) {: k:n x:n :}
   k REG? 0= if false exit then
   k x SHARED?  k VREG@ KEEP-CELL? or  k VREG@ HOME? or ;

\ Entry k in a vreg of class fl no entry other than k and x holds, for an
\ operation that writes it in place (d op= s) and consumes entry x, NO-ENTRY
\ when it consumes none: a vreg COPIES? names is copied into a fresh one
\ first.
: OWN-AS ( n n bool -- vreg ) {: k:n x:n fl:bool :}
   k fl MAT-AS {: r:vreg :}
   k x COPIES? 0= if r exit then
   k r FLOAT? RELABEL {: d:vreg :}
   d r EMIT-MOV
   r RELEASE
   d ;

: OWN ( n n -- vreg ) false OWN-AS ;

\ Entry k's vreg for an operation that overwrites it whole and reads the old
\ value only as an input register: an entry that shares its vreg, or whose vreg
\ KEEP-CELL? keeps or is a home, gets a fresh one, and nothing is copied into
\ it. The old vreg may be free, so the caller emits before it allocates again.
: WRITE-TARGET ( n -- vreg ) {: k:n :}
   k MAT {: r:vreg :}
   k NO-ENTRY SHARED?  r KEEP-CELL? or  r HOME? or  0= if r exit then
   k false RELABEL
   r RELEASE ;

\ ---- inline operations -------------------------------------------------------
: CONST? ( n -- bool ) VS-KIND @ K-REG <> ;

: ENTRY-IMM? ( n -- bool ) {: k:n :}
   k CONST? if k VS-VAL @ EMIT-IMM? exit then
   false ;

\ A local cannot hold a quotation, so the folding words take theirs on the
\ stack, under the rest.
: FOLD2 ( [ n n -- n ] -- )
   TOP 1- VS-VAL @  TOP VS-VAL @  rot execute {: v:n :}
   VS-N @ 2 - VS-N !
   v PUSH-CONST ;

: CONST2? ( -- bool ) TOP 1- CONST? TOP CONST? and ;

: SWAP-AT ( n n -- ) {: a:n b:n :}
   a VS-KIND @ a VS-VAL @ a VS-OFF @ {: ka:n va:n oa:n :}
   b a COPY-ENTRY
   ka va b ENTRY!
   oa b VS-OFF ! ;

\ The second entry, in a vreg no entry but the top one holds, holds the result;
\ the top entry, which may share that vreg (`dup *`), goes.
: INTO-SECOND ( -- vreg vreg )
   TOP 1- TOP OWN  TOP MAT ;

\ INTO-SECOND for an operation that commutes: the top entry holds the result
\ when the second's vreg would be copied and the top's, a vreg, would not.
: INTO-EITHER ( -- vreg vreg )
   TOP 1- TOP COPIES?  TOP REG? and
   TOP TOP 1- COPIES? 0= and if
      TOP 1- TOP SWAP-AT
   then
   INTO-SECOND ;

\ Entry k, in a vreg, plus v as an offset: false, and k unchanged, when the sum is
\ no immediate of the target.
: OFF+? ( n n -- bool ) {: k:n v:n :}
   k VS-OFF @ v + {: off:n :}
   off EMIT-IMM? 0= if false exit then
   k VREG@ FLOAT? if k MAT drop then
   off k VS-OFF !
   true ;

\ Whether o is a `+` or `-` of a literal that became an offset (THE OFFSETS).
: LIT-OFF? ( alu -- bool ) {: o:alu :}
   o OP-ADD =  TOP 1- CONST? and if
      TOP  TOP 1- VS-VAL @  OFF+? dup if TOP 1- REMOVE then exit
   then
   TOP CONST?  o OP-ADD = o OP-SUB = or  and 0= if false exit then
   TOP VS-VAL @  o OP-SUB = if negate then {: v:n :}
   TOP 1- v OFF+? dup if TOP REMOVE then ;

: ALU2 ( [ n n -- n ] alu bool -- ) {: o:alu comm:bool :}
   2 ENSURE
   CONST2? if FOLD2 exit then
   drop
   o LIT-OFF? if exit then
   TOP ENTRY-IMM? if
      TOP 1- NO-ENTRY OWN TOP VS-VAL @ o EMIT-OP-LIT
      TOP REMOVE exit
   then
   comm TOP 1- ENTRY-IMM? and if
      TOP NO-ENTRY OWN TOP 1- VS-VAL @ o EMIT-OP-LIT
      TOP 1- REMOVE exit
   then
   comm if INTO-EITHER else INTO-SECOND then {: d:vreg s:vreg :}
   TOP REMOVE
   s SPENT? if d s o EMIT-OP-LAST else d s o EMIT-OP then ;

: DIVISOR? ( -- bool )
   VS-N @ 0= if false exit then
   TOP CONST? 0= if false exit then
   TOP VS-VAL @ {: v:n :}
   v 0 <> v -1 <> and ;

\ The flag: whether a literal divisor other than 0 and -1 claimed the token
\ (t0-emit.f DIVISION); any other divisor stays a kernel call. The
\ fold runs the engine's own `/` or `mod`, which truncates toward zero as every
\ kernel's primitives do.
: DIV2 ( [ n n -- n ] [ vreg n -- ] -- bool )
   DIVISOR? 0= if 2drop false exit then
   2 ENSURE
   CONST2? if drop FOLD2 true exit then
   nip TOP 1- NO-ENTRY OWN TOP VS-VAL @ rot execute
   TOP REMOVE true ;

: SHIFT2 ( [ n n -- n ] shifter -- ) {: o:shifter :}
   2 ENSURE
   CONST2? if FOLD2 exit then
   drop
   TOP CONST? if
      TOP 1- NO-ENTRY OWN TOP VS-VAL @ o EMIT-SHIFT-LIT
      TOP REMOVE exit
   then
   INTO-SECOND {: d:vreg s:vreg :}
   d s o EMIT-SHIFT
   TOP REMOVE ;

\ A constant operand goes on top, since `*` commutes; 2^k there is a shift by k.
: MUL2 ( -- )
   2 ENSURE
   CONST2? if [: * ;] FOLD2 exit then
   TOP 1- CONST? if TOP 1- TOP SWAP-AT then
   TOP CONST? if TOP VS-VAL @ POW2-EXP else -1 then {: k:n :}
   k 0= if TOP REMOVE exit then
   k 0 > if k TOP VS-VAL !  [: lshift ;] SH-LEFT SHIFT2 exit then
   TOP ENTRY-IMM? if
      TOP 1- NO-ENTRY OWN TOP VS-VAL @ EMIT-MUL-LIT
      TOP REMOVE exit
   then
   INTO-EITHER {: d:vreg s:vreg :}
   d s EMIT-MULX
   TOP REMOVE ;

\ A cell is 8 bytes on every T0 target.
3 constant CELL-SHIFT

: CELLS-OP ( -- ) CELL-SHIFT PUSH-CONST [: lshift ;] SH-LEFT SHIFT2 ;

: REMOVE2 ( -- ) TOP REMOVE TOP REMOVE ;

: FOLD1 ( [ n -- n ] -- ) TOP VS-VAL @ swap execute TOP VS-VAL ! ;

: UNARY ( [ n -- n ] [ vreg -- ] -- )
   1 ENSURE
   TOP CONST? if drop FOLD1 exit then
   nip TOP NO-ENTRY OWN swap execute ;

\ The w bytes at the top's address, into a float vreg when fl (CLASS).
: FETCH ( width bool -- ) {: w:width fl:bool :}
   1 ENSURE
   TOP w MAT-ADDR {: a:vreg off:n :}
   fl CLASS if TOP true RELABEL  a RELEASE else TOP WRITE-TARGET then {: d:vreg :}
   d a off w EMIT-LOAD ;

\ Whether entry k is a literal whose bits are 0 (0.0 too, never -0.0) and the target stores it from a zero register.
: ZERO-STORE? ( n -- bool ) {: k:n :}
   k CONST?  k VS-VAL @ 0=  and  EMIT-STORE-ZERO? and ;

\ STORE of the literal 0 the second entry holds (ZERO-STORE?).
: STORE-ZERO ( width -- ) {: w:width :}
   TOP w MAT-ADDR {: a:vreg off:n :}
   REMOVE2
   a off w  a SPENT?  EMIT-STORE-ZERO ;

\ A whole cell's value stores from the class it is in.
: STORE ( width -- ) {: w:width :}
   2 ENSURE
   TOP 1- ZERO-STORE? if w STORE-ZERO exit then
   w WIDTH>N CELL = if TOP 1- MAT-ANY else TOP 1- MAT then
   TOP w MAT-ADDR {: s:vreg a:vreg off:n :}
   REMOVE2
   a SPENT? if s a off w EMIT-STORE-LAST else s a off w EMIT-STORE then ;

\ An atomic load by q ( d a -- ) from the top's address.
: ATOMIC-LOAD ( [ vreg vreg -- ] -- )
   1 ENSURE
   TOP MAT  TOP WRITE-TARGET  swap rot execute ;

\ An atomic store by q ( s a -- ) of the second entry at the top's address.
: ATOMIC-PUT ( [ vreg vreg -- ] -- )
   2 ENSURE
   TOP 1- MAT  TOP MAT  rot execute
   REMOVE2 ;

\ `atomic-add`: the delta's entry, in a vreg no other entry holds, takes the
\ value the cell held.
: FETCH-ADD2 ( -- )
   2 ENSURE
   TOP 1- NO-ENTRY OWN  TOP MAT EMIT-ATOMIC-ADD
   TOP REMOVE ;

\ `atomic-cas`: the expected value's entry, in a vreg no other entry holds,
\ takes the value the cell held.
: CAS3 ( -- )
   3 ENSURE
   TOP 2 - NO-ENTRY OWN  TOP 1- MAT  TOP MAT EMIT-ATOMIC-CAS
   REMOVE2 ;

\ ---- the stack shuffles ------------------------------------------------------
: PICK-ENTRY ( n -- ) {: k:n :}
   k CONST? if k VS-KIND @ k VS-VAL @ PUSH-KIND exit then
   VS-N @ VS-MAX = if EVICT k 1- else k then {: j:n :}
   j VREG@ PUSH-REG
   j VS-OFF @ TOP VS-OFF ! ;

: DUP1 ( -- ) 1 ENSURE TOP PICK-ENTRY ;
: OVER1 ( -- ) 2 ENSURE TOP 1- PICK-ENTRY ;
: NIP1 ( -- ) 2 ENSURE TOP 1- REMOVE ;
: SWAP1 ( -- ) 2 ENSURE TOP 1- TOP SWAP-AT ;
: ROT1 ( -- ) 3 ENSURE TOP 2 - TOP 1- SWAP-AT TOP 1- TOP SWAP-AT ;
: TUCK1 ( -- ) SWAP1 OVER1 ;

: DROP1 ( -- )
   VS-N @ 0= if -1 EMIT-DSP+ exit then
   TOP REMOVE ;

\ While a copy word's steps are lowered, how many follow the one being lowered,
\ else -1 (COPY WORDS).
variable STEPS-LEFT
\ While a copy word's step is lowered, whether the next is its `if` step.
TYPED-VARIABLE IF-NEXT bool

: REPLAYING? ( -- bool ) STEPS-LEFT @ 0 >= ;

\ ---- the scans' measures -----------------------------------------------------
\ A stack word moves whole values, by the cells the checker measured for each
\ operand at the token (position 0 the top; r> r@ 2r> 2r@ from the return row).
\ An unmeasured operand is one cell: the checker files only layout values and
\ sub-cell pointees. `>r` moves a value's cells as one cell each would, so they
\ sit reversed on the return stack and `r>` restores their order. `@` and `!`
\ move the measured cells, each at its place, `!` once per cell. Any other
\ inlined operation over a width other than one cell, and `@` or `!` under one
\ cell, is E-T0-BUNDLE.
\
\ ON-DONE keeps each scan's measures because a does> definer's clause scan
\ replaces the head's facts before the walk. An entry: the token's offset in the
\ whole text, the operand position, its cells. Binds: the head's or the body's
\ first, then the clause's.
DYNAMIC-BUFFER MEASURE-AT n
DYNAMIC-BUFFER MEASURE-POS n
DYNAMIC-BUFFER MEASURE-CELLS n
DYNAMIC-BUFFER MEASURE-FAM n         \ the family or class the checker filed
DYNAMIC-BUFFER MEASURE-PLACES n      \ the first of its cells' places, -1 for none
variable MEASURES
\ A place: a memory operand's cell by byte offset, width and whether it is a bool
\ (its byte reads as a flag). Cell i of an operand with none is at i x CELL.
DYNAMIC-BUFFER PLACE-OFF n
DYNAMIC-BUFFER PLACE-BYTES n
DYNAMIC-BUFFER PLACE-FLAG bool
variable PLACES
DYNAMIC-BUFFER BIND-WIDTHS n
DYNAMIC-BUFFER BIND-CLASS n          \ beside BIND-WIDTHS: the bind's class
variable BIND-COUNT
variable HEAD-BINDS                  \ the binds of the scan at the text's start

\ The measure filed for the operand, -1 for none.
: MEASURE-OF ( n n -- n ) {: at:n pos:n :}
   MEASURES @ 0 ?do
      i MEASURE-AT @ at =  i MEASURE-POS @ pos =  and if i unloop exit then
   loop
   -1 ;

: OPERAND-CELLS ( n n -- n )
   MEASURE-OF {: m:n :}
   m 0< if 1 else m MEASURE-CELLS @ then ;

: OPERAND-PLACES ( n n -- n )
   MEASURE-OF {: m:n :}
   m 0< if -1 else m MEASURE-PLACES @ then ;

\ Cell i of an operand whose first place is p: its byte offset, width and
\ whether it is a bool.
: CELL-PLACE ( n n -- n width bool ) {: p:n i:n :}
   p 0< if i cells CELL-W false exit then
   p i + PLACE-OFF @  p i + PLACE-BYTES @ >WIDTH  p i + PLACE-FLAG @ ;

\ The family filed for the operand, -1 for none.
: OPERAND-FAM ( n n -- n ) {: at:n pos:n :}
   MEASURES @ 0 ?do
      i MEASURE-AT @ at =  i MEASURE-POS @ pos =  and if i MEASURE-FAM @ unloop exit then
   loop
   -1 ;

EXPORT CHECK:WF-FAM-R
EXPORT CHECK:WF-FAM-OPEN

\ Whether the `@` at a reads a float. A replayed step has no token:
\ FETCH-STEP+ records a float `@` as code 72.
: FLOAT-CELL? ( ^u8 -- bool ) {: a:^ :}
   REPLAYING? if false exit then
   a TXT$ - 0 OPERAND-FAM WF-FAM-R = ;

: SPLIT-BINDS ( n -- n n ) {: at:n :}
   CUT @ 0<>  at CUT @ >=  and if HEAD-BINDS @  BIND-COUNT @ HEAD-BINDS @ -  exit then
   0 HEAD-BINDS @ ;

\ ---- whole-width moves -------------------------------------------------------
DYNAMIC-BUFFER WS n                  \ the operands' cells, position 0 the top
DYNAMIC-BUFFER WP n                  \ beside WS: the operand's first place
variable WS-K                        \ operands the word moves

\ A replayed step's operands are one cell each at no place, whatever the
\ caller's token measured.
: WIDTHS ( ^u8 n -- ) {: a:^ k:n :}
   a TXT$ - {: at:n :}
   k WS-RESERVE  k WP-RESERVE
   k 0 ?do
      REPLAYING? if 1 else at i OPERAND-CELLS then  i WS !
      REPLAYING? if -1 else at i OPERAND-PLACES then  i WP !
   loop
   k WS-K ! ;

: WIDE? ( -- bool )
   false WS-K @ 0 ?do i WS @ 1 > or loop ;

: DEPTH ( n -- n ) 0 swap 0 ?do i WS @ + loop ;

: WS-SWAP ( -- ) 0 WS @ 1 WS @ 0 WS ! 1 WS ! ;

: DEEP ( n -- ) {: d:n :}
   ROOM
   d VS-N @ < if TOP d - PICK-ENTRY exit then
   false ALLOC {: r:vreg :}
   r d VS-N @ - 1+ negate EMIT-FILL
   r PUSH-REG ;

\ Push every cell of operand k, with p cells pushed above the operands so far.
: PUT-OP ( n n -- n ) {: p:n k:n :}
   p k DEPTH + k WS @ + 1- {: d:n :}
   k WS @ 0 ?do d DEEP loop
   p k WS @ + ;

\ Remove the c cells under the top o.
: NIP-CELLS ( n n -- ) {: o:n c:n :}
   c 0= if exit then
   o VS-N @ <= if
      VS-N @ o - c min {: v:n :}
      v 0 ?do TOP o - REMOVE loop
      c v > if v c - EMIT-DSP+ then
      exit
   then
   SPILL-ALL
   o 0 ?do
      false ALLOC {: r:vreg :}
      r i o - EMIT-FILL
      r i o - c - EMIT-SPILL
      r RELEASE
   loop
   c negate EMIT-DSP+ ;

\ How many leading outputs are the bottom operands in their order.
: KEPT ( str -- n ) {: outs:str :}
   WS-K @ outs STR:LEN min {: m:n :}
   m 0 ?do outs STR:DATA i + c@ $30 -  WS-K @ 1- i -  <> if i unloop exit then loop
   m ;

\ The WS-K operands replaced by outs, the operand positions of the outputs
\ from the bottom as digits: the kept bottom ones stay, the rest are copied.
: MOVE-WIDE ( str -- ) {: outs:str :}
   outs KEPT {: j:n :}
   WS-K @ j - DEPTH {: c:n :}
   0 outs STR:LEN j ?do outs STR:DATA i + c@ $30 - PUT-OP loop {: o:n :}
   o c NIP-CELLS ;

\ A shuffle with its entry move over one-cell operands.
: SHUFFLE ( [ -- ] ^u8 n str -- ) {: a:^ k:n outs:str :}
   a k WIDTHS
   WIDE? if drop outs MOVE-WIDE exit then
   execute ;

: SWAP-OP ( -- ) WIDE? if s" 01" MOVE-WIDE exit then SWAP1 ;

\ ---- the locals --------------------------------------------------------------
\ Each `{: ... :}` group binds its names once, left to right from the deepest
\ cell, into slots of the body's machine-stack frame; a local holds the cells
\ the checker measured for its bind, and T0 never reads a type annotation:
\ a bind's class, float, open or neither, comes from the checker too. A
\ bind past the scan's count, or a body that binds fewer than it counts, is
\ E-T0-BINDS; a body that binds nothing reads none and
\ is not checked. A local is in scope from its group to the closer of the
\ structure it binds in, as the checker's CF-LOC-REST ends it; `while` keeps
\ the loop's names. A dead local's slots go to the
\ next group. A local is its bind sequence, the checker's number for it in the
\ unit's scan: a K-LOCAL-DECL token names the next one, a K-LOCAL-REF token the
\ one it reads. The locals' slots follow the throw counts the unit keeps (THE
\ THROW ON). A local may live in homes instead (THE HOMES).
DYNAMIC-BUFFER L-SLOT n              \ by sequence: its first cell's key, a slot or HOME-KEY0 plus a home
variable L-N                         \ the frame slots the locals in scope hold
variable G-CELLS                     \ the cells the open group's names hold so far
DYNAMIC-BUFFER G-CLASS n             \ by cell of the open group: its bind's class
variable G-FIRST                     \ the open group's first sequence
variable BINDS                       \ binds so far: the next one's sequence
variable CLAUSE                      \ a does> definer's clause unit, else -1
DYNAMIC-BUFFER G-KEY n               \ by cell of the group being bound: its key
variable HOME-USE                    \ the homes the locals in scope hold

: DECLARE ( n n -- ) {: seq:n at:n :}
   at SPLIT-BINDS {: first:n count:n :}
   seq count >= if E-T0-BINDS throw then
   first seq + BIND-WIDTHS @ {: w:n :}
   first seq + BIND-CLASS @ {: cls:n :}
   G-CELLS @ 0= if seq G-FIRST ! then
   seq 1+ BINDS !
   seq 1+ L-SLOT-RESERVE
   L-N @ G-CELLS @ +  seq L-SLOT !
   G-CELLS @ w + G-CLASS-RESERVE
   w 0 ?do cls  G-CELLS @ i +  G-CLASS ! loop
   w G-CELLS +! ;

\ Vreg v stored into slot k, which reloads in v's class (THE SLOT CLASSES).
: SLOT-PUT ( vreg n -- ) {: v:vreg k:n :}
   v FLOAT? k SLOT-FL!
   v k EMIT-SLOT-STORE ;

\ Entry k bound into home h, the one write of it (t0-emit.f THE HOMES), or
\ HELD in a vreg where the path is NOT-MADE (EMIT-HOME-PUT).
: HOME-PUT ( n vreg -- ) {: k:n h:vreg :}
   FRAME-MADE @ 0= if  k MAT-ANY h EMIT-HOME-PUT  exit then
   k CONST? if  h HOME-BIND  k VS-VAL @ h EMIT-LIT  exit then
   k VREG@  k VS-OFF @ {: r:vreg off:n :}
   off 0= if  r h EMIT-HOME-PUT  exit then
   h HOME-BIND  h r off EMIT-ADD ;

\ The key of a replay cell bound nowhere: a constant its reads rebuild, a local
\ no step reads or one borrowing a key (PLACE-REPLAYED); BIND-CELLS drops it.
-1 1 rshift invert constant DROPPED

\ Pop c cells to the keys G-KEY names, the top cell to the last: a slot or a
\ home, or none for DROPPED. A cell in a vreg stays in its class. A cell filled
\ from memory whose place in the group, counted from the deepest, has a float
\ class in G-CLASS goes to a float vreg, so its slot reloads in float (THE SLOT
\ CLASSES); every other fill goes to integer.
: BIND-CELLS ( n -- ) {: c:n :}
   VS-N @ c min {: v:n :}
   v 0 ?do
      c 1- i - G-KEY @ {: k:n :}
      k HOME-AT {: h:n :}
      k DROPPED <> if
         h 0< if TOP MAT-ANY k SLOT-PUT else TOP h >VREG HOME-PUT then
      then
      TOP REMOVE
   loop
   c v ?do
      c 1- i - {: j:n :}
      j G-KEY @ {: k:n :}
      i v - 1+ {: d:n :}
      k DROPPED = if
         i c 1- = if d negate EMIT-DSP+ then
      else
         k HOME-AT {: h:n :}
         h 0< if  j G-CLASS @ WF-FAM-R = ALLOC
         else  FRAME-MADE @ if h >VREG dup HOME-BIND else false ALLOC then  then
         {: r:vreg :}
         i c 1- = if r d EMIT-POP else r d negate EMIT-FILL then
         h 0< if  r k SLOT-PUT  r RELEASE  then
         h 0 >=  r HOME? 0=  and if  r h >VREG EMIT-HOME-PUT  r RELEASE  then
      then
   loop ;

\ The cells of bind sequence seq in the scan that holds text offset at.
: LOCAL-CELLS ( n n -- n ) {: seq:n at:n :}
   at SPLIT-BINDS drop seq + BIND-WIDTHS @ ;

DYNAMIC-BUFFER QR-AT n              \ each quotation's first entry in READS
DYNAMIC-BUFFER QR-N n               \ each quotation's locals read, 0 for a plain one
DYNAMIC-BUFFER READS n              \ the quotations' read lists end to end, by sequence
variable READER                     \ the unit being compiled if it reads locals, else -1

\ The cell of READER's record that holds the first cell of local seq, at a text
\ offset in its scan; -1 when READER reads no such local.
: ENV-CELL ( n n -- n ) {: seq:n at:n :}
   READER @ {: q:n :}
   1  q QR-AT @ dup q QR-N @ + swap ?do
      i READS @ seq = if unloop exit then
      i READS @ at LOCAL-CELLS +
   loop
   drop -1 ;

-1 constant NO-KEY                  \ record cell 0, the unit's address: no local's

\ The key of cell i of local seq at text offset at: its frame slot's, or in a
\ reading quotation its record cell's, NO-KEY when the record lacks it.
: LOCAL-KEY ( n n n -- n ) {: seq:n i:n at:n :}
   READER @ 0< if seq L-SLOT @ i + exit then
   seq at ENV-CELL {: c:n :}
   c 0< if NO-KEY exit then
   c i + invert ;

\ ---- comparisons -------------------------------------------------------------
\ The operands' entries are removed, so ALLOC emits nothing and may answer an
\ operand's vreg.
: PUSH-FLAG ( vreg vreg cc -- ) {: a:vreg b:vreg c:cc :}
   false ALLOC {: d:vreg :}
   d a b c EMIT-FLAG
   d PUSH-REG ;

: PUSH-FLAG-LIT ( vreg n cc -- ) {: a:vreg v:n c:cc :}
   false ALLOC {: d:vreg :}
   d a v c EMIT-FLAG-LIT
   d PUSH-REG ;

\ One more than the condition (CC>N) of a compare still in the condition codes,
\ 0 none. Its setter's next call is DO-IF, DO-WHILE or DO-UNTIL, which takes it;
\ of a replay's steps only the last or one before an `if` step may set it.
variable PENDING

: BRANCH-NEXT? ( -- bool )
   STEPS-LEFT @ 0 > if IF-NEXT @ exit then
   ORD @ {: k:n :}
   k TOKENS @ >= if false exit then
   k TOKEN-KIND @ K-CONTROL <> if false exit then
   k TOKEN-A0 @ {: code:n :}
   code CF-IF =  code CF-WHILE = or  code CF-UNTIL = or ;

: PEND ( cc -- ) CC>N 1+ PENDING ! ;

: COMPARE ( vreg vreg cc -- ) {: a:vreg b:vreg c:cc :}
   BRANCH-NEXT? if a b EMIT-CMP c PEND exit then
   a b c PUSH-FLAG ;

: COMPARE-LIT ( vreg n cc -- ) {: a:vreg v:n c:cc :}
   BRANCH-NEXT? if a v EMIT-CMP-LIT c PEND exit then
   a v c PUSH-FLAG-LIT ;

: CMP2 ( [ n n -- n ] cc -- ) {: c:cc :}
   2 ENSURE
   CONST2? if FOLD2 exit then
   drop
   TOP ENTRY-IMM? if
      TOP 1- MAT TOP VS-VAL @  REMOVE2  c COMPARE-LIT exit
   then
   TOP 1- ENTRY-IMM? if
      TOP MAT TOP 1- VS-VAL @  REMOVE2  c CC-SWAP COMPARE-LIT exit
   then
   TOP 1- MAT TOP MAT  REMOVE2  c COMPARE ;

: CMP0 ( [ n -- n ] cc -- ) {: c:cc :}
   1 ENSURE
   TOP CONST? if FOLD1 exit then
   drop
   TOP MAT  TOP REMOVE  0 c COMPARE-LIT ;

\ A literal operand takes a vreg: arm64's csel and x86-64's cmov read two registers.
: MINMAX2 ( [ n n -- n ] cc -- ) {: c:cc :}
   2 ENSURE
   CONST2? if FOLD2 exit then
   drop
   INTO-SECOND {: d:vreg s:vreg :}
   d s c EMIT-MINMAX
   TOP REMOVE ;

\ Whether the innermost recorded layout (STEERING) names vreg r.
: LAID? ( vreg -- bool ) {: r:vreg :}
   STEERING {: s:n :}
   s 0< if false exit then
   1 r VREG>N lshift  s s CS-LAY-N @ HELD-BACK  and 0<> ;

\ Whether entry k's vreg, consumed with entry x, takes a float result in place
\ and is one the layout names (LAID?): MAT-AS crosses a vreg of the other
\ class, OWN-AS copies one a third entry holds, and the write drops the cell
\ (a local's) one holds.
: TAKES? ( n n -- bool ) {: k:n x:n :}
   k REG? 0= if false exit then
   k VREG@ {: r:vreg :}
   r FLOAT? true CLASS xor 0=  k x SHARED? 0= and  r LAID? and
   1 r VREG>N lshift CACHED @ and 0= and ;

\ Whether the top's vreg alone of the two TAKES?.
: TOP-TAKES? ( -- bool )
   TOP TOP 1- TAKES?  TOP 1- TOP TAKES? 0= and ;

\ A float operation's operands and result are float vregs (THE CLASSES). The
\ result goes over the second entry's vreg, or, when o commutes (comm), the
\ top's if only the top TAKES?, guessing it spares the join a copy; a later
\ shuffle can turn that into an exchange. The swap may pass the other of two
\ NaN operands (docs/xcomp.md "The NaN an operation makes").
: FOP2 ( fop bool -- ) {: o:fop comm:bool :}
   2 true ENSURE-AS
   comm if TOP-TAKES? if TOP 1- TOP SWAP-AT then then
   TOP 1- TOP true OWN-AS  TOP true MAT-AS {: d:vreg s:vreg :}
   d s o EMIT-FOP
   TOP REMOVE ;

: FOP1 ( fop -- ) {: o:fop :}
   1 true ENSURE-AS  TOP NO-ENTRY true OWN-AS dup o EMIT-FOP ;

\ `fma` on float vregs (THE CLASSES): x's entry, in a vreg no entry but y's
\ holds, takes the result. False when the emitter has none: the name is a call.
: FMA3 ( -- bool )
   EMIT-FMA? 0= if false exit then
   3 true ENSURE-AS
   TOP 2 - TOP 1- true OWN-AS  TOP 1- true MAT-AS  TOP true MAT-AS
   {: d:vreg a:vreg z:vreg :}
   d a z EMIT-FMA
   REMOVE2 true ;

\ The flag goes to an integer vreg.
: FCMP2 ( fcc -- ) {: c:fcc :}
   2 true ENSURE-AS
   TOP 1- true MAT-AS TOP true MAT-AS  REMOVE2 {: a:vreg b:vreg :}
   false ALLOC {: d:vreg :}
   d a b c EMIT-FFLAG
   d PUSH-REG ;

\ Against +0.0, whose bits are zero: -0.0 equals it and is not below it.
: FCMP0 ( fcc -- ) 0 PUSH-CONST FCMP2 ;

\ By q ( d s ): `s>f` and `widen` (fl true) take an integer vreg to a float one,
\ `f>s` and `narrow` a float vreg to an integer one (THE CLASSES).
: CONVERT ( [ vreg vreg -- ] bool -- ) {: fl:bool :}
   1 fl 0= ENSURE-AS
   TOP fl 0= MAT-AS  TOP REMOVE {: s:vreg :}
   fl ALLOC {: d:vreg :}
   d s rot execute
   d PUSH-REG ;

\ ---- opening and closing structures ------------------------------------------
: CS-PUSH ( n n -- ) {: kind:n loc:n :}
   CS-N @ {: k:n :}
   k 1+ CS-KIND-RESERVE  k 1+ CS-LOC-RESERVE  k 1+ CS-HOME-RESERVE
   k 1+ CS-FRAME-RESERVE  k 1+ CS-ARRIVED-RESERVE  k 1+ CS-KEPT-RESERVE  k LAY-ROOM
   kind k CS-KIND !  loc k CS-LOC !  HOME-USE @ k CS-HOME !
   FRAME-MADE @ k CS-FRAME !  false k CS-ARRIVED !
   -1 k CS-LAY-N !  k CACHE-VOID  0 k CS-KEPT !
   k 1+ CS-N ! ;

: CS-POP2 ( n n -- ) {: a:n b:n :}
   CS-N @ 0= if CONTROL-FAULT then
   CS-N @ 1- {: k:n :}
   k CS-KIND @ {: kind:n :}
   kind a <> kind b <> and if CONTROL-FAULT then
   k CS-N ! ;

: CS-POP ( n -- ) dup CS-POP2 ;

: CS-TOP-KIND ( -- n )
   CS-N @ 0= if CONTROL-FAULT then
   CS-N @ 1- CS-KIND @ ;

\ Valid only after a pop: the popped structure's slot sits at CS-N.
: CS-LOC@ ( -- n ) CS-N @ CS-LOC @ ;

\ The facts of HELD cells out of scope dropped: a slot's at or past L-N, a
\ home's outside HOME-USE.
: HELD-SCOPE ( -- )
   FRAME-MADE @ if exit then
   CACHED @ begin dup 0<> while
      dup trailing-zeros {: v:n :}
      v CACHE-KEY @ {: key:n :}
      key SLOT-KEY? if  key L-N @ >= if v >VREG CACHE-DROP then  then
      key HOME-KEY? if  1 key HOME-AT lshift HOME-USE @ and 0= if v >VREG CACHE-DROP then  then
      dup 1- and
   repeat drop ;

: SCOPE-END ( -- ) CS-LOC@ L-N !  CS-N @ CS-HOME @ HOME-USE !  HELD-SCOPE ;

: CC? ( -- bool ) PENDING @ 0<> ;

: CC-TAKE ( -- cc )
   PENDING @ 1- >CC
   0 PENDING ! ;

\ A spilling landing: the emptied virtual stack agrees with every arrival. A
\ dead fallthrough stores nothing.
: LAND ( -- )
   DEAD @ if 0 VS-N !  ALL-FREE FREE ! else SPILL-ALL then
   0 DEAD ! ;

\ ---- joins -------------------------------------------------------------------
\ A layout is the virtual stack as registers alone: count n and n distinct
\ vregs, the top n cells of the data stack bottom first, the rest in memory.
\ `if` records the layout its skipped path carries, `begin` its loop head's,
\ `while` its exit's and `do` its level's; the paths that meet there
\ reconcile to the layout recorded first.

: HELD-BELOW? ( n -- bool ) {: k:n :}
   k VS-VAL @ {: v:n :}
   false k 0 ?do i REG? i VS-VAL @ v = and or loop ;

\ Whether SETTLE gives entry i a new vreg: a constant, or an entry in a vreg an
\ entry below holds, a home or a vreg of mask avoid.
: MOVES? ( n n -- bool ) {: i:n avoid:n :}
   i CONST? if true exit then
   i HELD-BELOW?  i VREG@ HOME? or  1 i VS-VAL @ lshift avoid and 0<> or ;

\ Whether the free vregs of class fl outside mask avoid are fewer than the
\ entries SETTLE gives a new vreg of that class.
: SHORT? ( n bool -- bool ) {: avoid:n fl:bool :}
   fl CLASS {: c:bool :}
   0  VS-N @ 0 ?do
      i avoid MOVES? if
         i CONST? if i VS-KIND @ K-FCONST = CLASS else i VREG@ FLOAT? then
         c xor 0= if 1+ then
      then
   loop {: want:n :}
   0  FREE @ avoid invert and  c CLASS-MASK and
   begin dup 0<> while  dup 1- and  swap 1+ swap  repeat drop
   want < ;

\ The entries made a layout: distinct vregs, no home and none in mask avoid, spilled
\ from the bottom until ALLOC evicts nothing; no move or spill touches the flags.
: SETTLE ( n -- ) {: avoid:n :}
   ADD-OFFS
   avoid 0<> if
      begin  VS-N @ 0 >  avoid false SHORT?  avoid true SHORT? or  and while  EVICT  repeat
   then
   FREE @ avoid and {: kept:n :}
   FREE @ avoid invert and FREE !
   VS-N @ 0 ?do
      i avoid MOVES? if
         i CONST? if i  i VS-KIND @ K-FCONST =  MAT-AS drop else
            i VREG@ {: s:vreg :}
            i s FLOAT? RELABEL s EMIT-MOV
         then
      then
   loop
   FREE @ kept or FREE ! ;

\ Vreg v made to hold the cell, data address or limit of key: copied from a
\ vreg holding it or from a home's cell's home, else loaded or built.
: RESTORE ( n vreg -- ) {: key:n v:vreg :}
   key KEY-VREG {: h:n :}
   h v VREG>N = if exit then
   h 0 >= if  v h >VREG EMIT-MOV  v key CACHE-FILE  exit then
   key LIMIT-KEY = if v EMIT-LOOP-LIMIT exit then
   key KEY-ADDR dup 0 >= if v EMIT-ADDR-DATA exit then drop
   key 0< if v key invert EMIT-ENV-LOAD exit then
   key HOME-AT dup 0 >= if  v swap >VREG EMIT-MOV  exit then drop
   v key EMIT-SLOT-LOAD ;

\ The vregs of the facts entry k keeps whose cells are a slot's or a home's.
: KEPT-HELD ( n -- n ) {: k:n :}
   k CACHE-MASK @ {: m:n :}
   m NO-ARRIVAL = if 0 exit then
   0  EMIT-VREGS 0 ?do
      1 i lshift m and 0<> if  k i KEPT-KEY @ HELD-KEY? if 1 i lshift or then  then
   loop ;

\ Each vreg of mask m made to hold the cell, data address or limit entry k keeps
\ in it (RESTORE).
: KEPT-RESTORE ( n n -- ) {: m:n k:n :}
   EMIT-VREGS 0 ?do
      1 i lshift m and 0<> if  k i KEPT-KEY @  i >VREG RESTORE  then
   loop ;

\ Each arrival at entry k's join brought to the frame state its opener left; one
\ that ends the frame first puts each cell k keeps HELD back in its holder.
: FRAME-JOIN ( bool n -- ) {: live:bool k:n :}
   k CS-FRAME @ {: made:bool :}
   live 0= if made FRAME-MADE ! exit then
   FRAME-MADE @  made 0= and if
      k KEPT-HELD {: m:n :}
      m SETTLE  m k KEPT-RESTORE  false EMIT-FRAME
      EMIT-VREGS 0 ?do
         1 i lshift m and 0<> if  i >VREG  k i KEPT-KEY @  CACHE-FILE  then
      loop
      exit
   then
   made EMIT-FRAME ;

: RECORD ( n -- ) {: k:n :}
   VS-N @ k CS-LAY-N !
   VS-N @ 0 ?do i VS-VAL @ k i LAY! loop
   k CACHE-KEEP ;

: SNAPSHOT ( n -- ) HELD SETTLE RECORD ;

: LAY-COPY ( n n -- ) {: from:n to:n :}
   from CS-LAY-N @ to CS-LAY-N !
   EMIT-VREGS 0 ?do from i LAY@ to i LAY! loop
   from to CACHE-COPY ;

\ FREE is rebuilt from the layout alone, so it is exactly the vregs no entry
\ holds, whatever the entries it replaces or RECONCILE's moves left allocated.
: ADOPT ( n -- ) {: k:n :}
   k CS-LAY-N @ VS-N !
   ALL-FREE FREE !
   VS-N @ 0 ?do
      k i LAY@ {: v:n :}
      K-REG v i ENTRY!
      1 v lshift invert FREE @ and FREE !
   loop
   0 DEAD ! ;

\ The entries match the layout's top cells.
: GOAL ( n n -- n ) {: k:n j:n :}
   k  k CS-LAY-N @ VS-N @ - j +  LAY@ ;

: AWAY? ( n n -- bool ) {: k:n j:n :}
   j REG? 0=  j VS-VAL @ k j GOAL <>  or ;

: AWAY-HOLDS? ( n n -- bool ) {: k:n v:n :}
   false VS-N @ 0 ?do i REG? i VS-VAL @ v = and k i AWAY? and or loop ;

: FIRST-AWAY ( n -- n ) {: k:n :}
   -1 VS-N @ 0 ?do dup 0< k i AWAY? and if drop i then loop ;

: READY ( n -- n ) {: k:n :}
   -1 VS-N @ 0 ?do
      dup 0< k i AWAY? and if
         k  k i GOAL  AWAY-HOLDS? 0= if drop i then
      then
   loop ;

: MOVE-TO ( n n -- ) {: k:n j:n :}
   k j GOAL {: t:n :}
   j REG? if t >VREG j VREG@ EMIT-MOV
   else j VS-VAL @ t >VREG EMIT-LIT then
   K-REG t j ENTRY! ;

: RENAME ( n n -- ) {: a:n b:n :}
   VS-N @ 0 ?do
      i REG? if
         i VS-VAL @ a = if b i VS-VAL ! else
            i VS-VAL @ b = if a i VS-VAL ! then
         then
      then
   loop ;

\ No entry is ready only when the waiting entries hold their goals and nothing
\ else, one vreg each, a permutation of them: an exchange then places entry j.
: CYCLE ( n n -- ) {: k:n j:n :}
   k j GOAL  j VS-VAL @ {: t:n v:n :}
   t >VREG v >VREG EMIT-EXCHANGE
   t v RENAME ;

: SINK-ENTRIES ( n -- ) {: d:n :}
   d 1 ?do d i - SPILL-ENTRY loop
   d PUSH-ENTRY
   d 0 ?do 0 REMOVE loop ;

: RAISE ( n n -- ) {: k:n d:n :}
   d 0 ?do
      d 1- i - {: e:n :}
      k e LAY@ >VREG {: r:vreg :}
      e 0= if r d EMIT-POP else r e d - EMIT-FILL then
   loop ;

\ An exact layout emits nothing; an unreachable fallthrough emits nothing and
\ takes the layout. The offsets are added first, so every move is of a whole vreg.
\ Besides the layout's own vregs only ADD-OFF's are written, so a taken vreg
\ outside the layout keeps its value across it (TAKE).
: RECONCILE ( n -- ) {: k:n :}
   DEAD @ if k ADOPT exit then
   ADD-OFFS
   VS-N @ k CS-LAY-N @ - {: d:n :}
   d 0 > if d SINK-ENTRIES then
   begin k FIRST-AWAY 0 >= while
      k READY {: j:n :}
      j 0 >= if k j MOVE-TO else k k FIRST-AWAY CYCLE then
   repeat
   d 0 < if k d negate RAISE then
   k ADOPT ;

\ THE PASS LAYOUT. T0 code calls a word past its xt when its unit 0 is an entry
\ unit, which enters its body, unit 1: a colon definition with no `does>`, not
\ TRUSTED:, whose effect has fixed cells over one row tail, not ( -- ). The test
\ is the same on every target, so a cross build's two walks emit the same units.
\ A call to a word's body passes the top c cells, the deepest first, cell j in
\ integer vreg j or, when the pass value (NDICT:PASS-VALUE) marks it a float,
\ in float vreg EMIT-IREGS + j; the body gives its results back the same way.
\ Caller and callee read the marks from the callee's record, so they agree.
\ The layout of pass value v's cells, in the slot past the open structures.
: PASS-LAY ( n -- n ) {: v:n :}
   v NDICT:PASS-SPLIT {: c:n mask:n :}
   CS-N @ {: s:n :}
   s LAY-ROOM
   c s CS-LAY-N !
   s EMIT-VREGS * {: at:n :}
   \ The common case's short path: no float cell.
   mask 0= if  c 0 ?do  i  at i + CS-LAY !  loop  s exit  then
   c 0 ?do
      i  mask i rshift 1 and 0<> if EMIT-IREGS + then  at i + CS-LAY !
   loop
   s ;

\ The virtual stack moved into the layout of pass value v, the rest sunk; for
\ no cells it is spilled.
: TO-PASS ( n -- ) {: v:n :}
   v 0= if SPILL-ALL exit then
   DEAD @  v PASS-LAY RECONCILE  DEAD ! ;

\ The virtual stack, emptied by a call or unit entry, holds the cells pass value
\ v passes in the layout; the fallthrough stays as live as it was.
: FROM-PASS ( n -- ) {: v:n :}
   0 VS-N !  ALL-FREE FREE !
   v 0= if exit then
   DEAD @  v PASS-LAY ADOPT  DEAD ! ;

\ The facts where entry k's branches land: its facts alone when the code before
\ is dead, else those it shares with the current ones.
: ARRIVE ( bool n -- ) swap if CACHE-TAKE else CACHE-MEET then ;

\ The skip leaves in the state its branch does: TAKE and SNAPSHOT may make the frame (WRITES).
: DO-IF ( -- )
   CS-N @ {: k:n :}
   CS-IF L-N @ CS-PUSH
   CC? if
      CC-TAKE {: c:cc :}
      k SNAPSHOT
      FRAME-MADE @ k CS-FRAME !
      c EMIT-IF-CC, exit
   then
   TAKE {: f:vreg :}
   k SNAPSHOT
   FRAME-MADE @ k CS-FRAME !
   f EMIT-IF,
   f RELEASE ;

\ `then` reconciles to the first arm's end, brought to the `if`'s frame state. After a
\ dead first arm the `else` keeps the `if`'s facts while a cell is HELD, for `then`.
: DO-ELSE ( -- )
   CS-IF CS-POP
   SCOPE-END
   CS-N @ {: k:n :}
   k 1+ LAY-ROOM
   DEAD @ 0= {: live:bool :}
   live if HELD SETTLE then
   live k FRAME-JOIN
   live if k 1+ RECORD then
   live EMIT-ELSE,
   k ADOPT  k CACHE-TAKE
   CS-ELSE L-N @ CS-PUSH
   live if k 1+ k LAY-COPY else  HELD 0<> if k CACHE-KEEP then  then ;

\ `then` reconciles to the layout its opener recorded: a `while`'s exit, or
\ an `if` or `else` path, and with none recorded every other arrival was
\ dead, so the virtual stack continues.
: DO-THEN ( -- )
   CS-TOP-KIND CS-WHILE = if CS-WHILE else CS-IF then
   CS-ELSE CS-POP2
   SCOPE-END
   CS-N @ {: k:n :}
   DEAD @ 0<>
   DEAD @ 0= {: live:bool :}
   k CS-LAY-N @ 0 >= if k RECONCILE then
   live k FRAME-JOIN
   EMIT-THEN,
   k ARRIVE ;

\ ---- the inlined operations --------------------------------------------------
EXPORT CHECKER-TAPE:K-LOCAL-REF
EXPORT CHECKER-TAPE:K-CALL
EXPORT CHECKER-TAPE:K-NAME
EXPORT CHECKER-TAPE:K-INT
EXPORT CHECKER-TAPE:K-REAL
EXPORT CHECKER-TAPE:K-CHAR

\ The compiled reference code record rec offers, 0 for a retired record.
: REC-START ( ^n -- n ) {: rec:^ :}
   rec XREF-RETIRED? if 0 exit then
   rec XREF-START ;

\ Where the running engine's `execute` starts once OPS-MAP ran, else 0.
SCRATCH-VARIABLE EXEC-START

\ Whether record r is a `CAST:` word's, whose call compiles nothing.
: CAST-REC? ( n -- bool ) XREF-REC XREF-FLAGS DKIND:MASK and DKIND:CAST = ;

: CAST-TOKEN? ( n -- bool ) {: k:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL =  or 0= if false exit then
   k TOKEN-A0 @ {: r:n :}
   r 0< if false exit then
   r CAST-REC? ;

DYNAMIC-BUFFER STR-BUF u8           \ a decoded or counted body before interning

\ THE INLINED OPERATIONS. Each operation T0 inlines is one of the engine's
\ seeded primitives, a record below the source prefix's first
\ (CORE-PREFIX:FIRST-RECORD). OP-OF maps a record's dictionary index to the
\ operation's code in INLINE, 0 for none: a seeded record by its name, any
\ other by its code start, which an EXPORT of a primitive shares, so a
\ package's own word of an operation's name is a call. The indices belong to
\ the running engine: seeded records order differently on each target, and a
\ cross-build loads T0 on its host. So OPS-MAP maps the seeded records from
\ the running dictionary at the first T0 compile in each process, and OP-CODE
\ decides any other record once per index and code start: a dictionary rewound
\ by `ndict!` gives an index to another record. OP-MAPPED is a scratch cell,
\ which a written image or program holds 0, so each process maps again.
variable OP-N                        \ the seeded records, once mapped
SCRATCH-VARIABLE OP-MAPPED
DYNAMIC-BUFFER OP-OF n
DYNAMIC-BUFFER OP-AT n               \ above the boundary: the start decided
variable OP-HI                       \ the highest operation code
DYNAMIC-BUFFER OP-START n            \ by operation code: its primitive's start

\ End the process: a u, a word T0 lowers itself, names no seeded primitive.
: OP-DIE ( str -- )
   {: s:str :}
   s" : T0: a word it lowers itself names no seeded primitive" {: m:str :}
   s STR:LEN m STR:LEN + STR-BUF-RESERVE
   s STR:DATA 0 STR-BUF s STR:LEN BYTE-COPY
   m STR:DATA s STR:LEN STR-BUF m STR:LEN BYTE-COPY
   0 STR-BUF s STR:LEN m STR:LEN + >str EXIT-STATUS:INTERNAL die ;

\ A wordlist the kernel lays a seed record in: a package-owned primitive's is
\ OWNER-API-PRI-WID.
: SEED-WL? ( n -- bool ) {: w:n :}
   w WL:PRIMITIVES =  w OWNER-API-PRI-WID =  or  w WL:RETIRED =  or ;

\ The index of the kernel's record named a u, retired or not: the boot lays the
\ kernel's records first, so it is the lowest of that name below OP-N.
: SEEDED ( str -- n )
   {: s:str :}
   OP-N @ 0 ?do
      i XREF-REC dup XREF-WORDLIST SEED-WL?
      swap s XREF-MATCH?  and if i unloop exit then
   loop
   s OP-DIE ;

: OP-MAP ( str n -- )
   {: s:str code:n :}
   s SEEDED {: r:n :}
   code r OP-OF !
   code 1+ OP-START-RESERVE  code OP-HI @ max OP-HI !
   r XREF-REC XREF-START code OP-START ! ;

variable CATCH-REC                   \ catch's
variable THROW-REC                   \ throw's

: OPS-MAP ( -- )
   CORE-PREFIX:FIRST-RECORD {: n:n :}
   n OP-OF-RESERVE  1 OP-MAPPED !  n OP-N !
   s" +" 1 OP-MAP  s" -" 2 OP-MAP  s" *" 3 OP-MAP  s" /" 4 OP-MAP
   s" @" 5 OP-MAP  s" !" 6 OP-MAP  s" =" 7 OP-MAP  s" <" 8 OP-MAP
   s" >" 9 OP-MAP  s" or" 10 OP-MAP  s" 1+" 11 OP-MAP  s" 1-" 12 OP-MAP
   s" c@" 13 OP-MAP  s" 0=" 14 OP-MAP  s" 0<" 15 OP-MAP  s" <>" 16 OP-MAP
   s" <=" 17 OP-MAP  s" >=" 18 OP-MAP  s" dup" 19 OP-MAP  s" rot" 20 OP-MAP
   s" nip" 21 OP-MAP  s" 2>r" 22 OP-MAP  s" 2r>" 23 OP-MAP  s" 2r@" 24 OP-MAP
   s" and" 25 OP-MAP  s" mod" 26 OP-MAP  s" xor" 27 OP-MAP  s" drop" 28 OP-MAP
   s" swap" 29 OP-MAP  s" over" 30 OP-MAP  s" tuck" 31 OP-MAP
   s" -rot" 32 OP-MAP  s" 2dup" 33 OP-MAP  s" 2drop" 34 OP-MAP
   s" 2swap" 35 OP-MAP  s" 2over" 36 OP-MAP  s" cells" 37 OP-MAP
   s" cell+" 38 OP-MAP  s" negate" 39 OP-MAP  s" invert" 40 OP-MAP
   s" lshift" 41 OP-MAP  s" rshift" 42 OP-MAP  s" ptr-field" 43 OP-MAP
   s" >str" 44 OP-MAP  s" data" 45 OP-MAP  s" len" 46 OP-MAP
   s" c!" 47 OP-MAP  s" byte-view" 48 OP-MAP  s" cell-view" 49 OP-MAP
   s" PTR>N" 50 OP-MAP  s" str>" 51 OP-MAP  s" chars" 52 OP-MAP
   s" NULL-PTR" 53 OP-MAP  s" u16@" 54 OP-MAP  s" u32@" 55 OP-MAP
   s" u16!" 56 OP-MAP  s" u32!" 57 OP-MAP  s" data-base" 58 OP-MAP
   s" f+" 59 OP-MAP  s" f-" 60 OP-MAP  s" f*" 61 OP-MAP  s" f/" 62 OP-MAP
   s" f<" 63 OP-MAP  s" f>" 64 OP-MAP  s" f=" 65 OP-MAP  s" f<=" 66 OP-MAP
   s" f>=" 67 OP-MAP  s" f0<" 68 OP-MAP  s" f0=" 69 OP-MAP  s" fsqrt" 70 OP-MAP
   s" fma" 71 OP-MAP  s" leading-zeros" 73 OP-MAP  s" trailing-zeros" 74 OP-MAP
   s" span>" 75 OP-MAP  s" >span" 76 OP-MAP  s" atomic@" 77 OP-MAP
   s" atomic!" 78 OP-MAP  s" atomic-u32@" 79 OP-MAP  s" atomic-u32!" 80 OP-MAP
   s" atomic-add" 81 OP-MAP  s" atomic-cas" 82 OP-MAP  s" fence" 83 OP-MAP
   s" s>f" 84 OP-MAP  s" f>s" 85 OP-MAP  s" +!" 86 OP-MAP  s" 0<>" 87 OP-MAP
   s" max" 88 OP-MAP  s" min" 89 OP-MAP  s" dbase@" 90 OP-MAP  s" abs" 91 OP-MAP
   s" fnegate" 92 OP-MAP  s" fabs" 93 OP-MAP  s" widen" 94 OP-MAP
   s" narrow" 95 OP-MAP
   s" catch" SEEDED CATCH-REC !  s" throw" SEEDED THROW-REC !
   s" execute" SEEDED XREF-REC XREF-START EXEC-START ! ;

: MAP-OPS ( -- ) OP-MAPPED @ 0= if OPS-MAP then ;

\ The operation whose primitive's code starts at to, or 0; a record with no
\ code is none.
: START-OP ( n -- n ) {: to:n :}
   to 0= if 0 exit then
   OP-HI @ 1+ 1 ?do i OP-START @ to = if i unloop exit then loop
   0 ;

: DECIDE ( n -- ) {: r:n :}
   r 1+ OP-OF-RESERVE  r 1+ OP-AT-RESERVE
   r XREF-REC REC-START {: to:n :}
   r OP-AT @ to = if exit then
   to START-OP r OP-OF ARENA-CELL!  to r OP-AT ! ;

: OP-CODE ( n -- n )
   {: r:n :}
   MAP-OPS
   r OP-N @ >= if r DECIDE then
   r OP-OF @ ;

\ Whether operation code is a cast, which keeps its cells as its empty body
\ does: `>str`, the views, `PTR>N`, `str>`, `chars`, `span>`, `>span`.
: CAST-OP? ( n -- bool ) {: code:n :}
   code 44 =  code 48 >= code 52 <= and or  code 75 = or  code 76 = or ;

\ ---- the given steps -----------------------------------------------------------
\ A mentioned copy word's steps (READ-STEPS). BINDS-FLOAT? overwrites them at a
\ loop head, where no replay is open: a copy word records no loop.
variable GIVEN-N                     \ the steps of the word mentioned
DYNAMIC-BUFFER GIVEN-OP n
DYNAMIC-BUFFER GIVEN-VAL n

\ The steps of copy word rec, into GIVEN-OP and GIVEN-VAL. Each step takes at
\ least a byte, so the trailer's byte count u bounds them, whatever COPY-MAX
\ wrote the record.
: READ-STEPS ( ^n -- )
   NDICT:COPY-STEPS {: s:str :}
   s STR:LEN GIVEN-OP-RESERVE  s STR:LEN GIVEN-VAL-RESERVE
   0 GIVEN-N !
   0 begin dup s STR:LEN < while
      {: at:n :}
      s at NDICT:STEP-NEXT {: op:n v:n next:n :}
      GIVEN-N @ {: k:n :}
      op k GIVEN-OP !  v k GIVEN-VAL !
      k 1+ GIVEN-N !
      next
   repeat drop ;

variable FLOAT-NEXT          \ SETTLE-OPEN: bit k for a float name k of the next step

\ Non-prefix step op with value v as FLOAT-NEXT settles it: a `@` whose cell
\ is a float loads one, a bind's float names join its mask.
: SETTLED ( n n -- n n ) {: op:n v:n :}
   FLOAT-NEXT @ {: fl:n :}
   op 5 =  fl 1 and 0<>  and if 72 v exit then
   op NDICT:STEP-BIND <> if op v exit then
   v NDICT:BIND-SPLIT {: n:n mask:n :}
   op  n mask fl or NDICT:BIND-VALUE ;

\ Given step i as the mention at text offset at settles it, kept at j: the
\ count kept after it. A STEP-OPEN stays only where the mention's class is open.
: SETTLE-OPEN-STEP ( n n n -- n ) {: at:n i:n j:n :}
   i GIVEN-OP @ {: op:n :}  i GIVEN-VAL @ {: v:n :}
   op NDICT:STEP-OPEN <> if
      op v SETTLED  j GIVEN-VAL !  j GIVEN-OP !
      0 FLOAT-NEXT !  j 1+ exit
   then
   v NDICT:OPEN-SPLIT {: q:n k:n :}
   at q OPERAND-FAM {: fam:n :}
   fam WF-FAM-R = if 1 k lshift FLOAT-NEXT @ or FLOAT-NEXT ! j exit then
   fam WF-FAM-OPEN > if j exit then
   op j GIVEN-OP !  WF-FAM-OPEN fam - k NDICT:OPEN-VALUE j GIVEN-VAL !
   j 1+ ;

\ The given steps as the mention at text offset at lowers them.
: SETTLE-OPEN ( n -- ) {: at:n :}
   0 FLOAT-NEXT !
   0  GIVEN-N @ 0 ?do  at i rot SETTLE-OPEN-STEP  loop
   GIVEN-N ! ;

\ ---- loop heads ----------------------------------------------------------------
\ THE LOOP HEADS. A loop's head is reached by its entry and its back edges only.
\ When no token before its closer becomes a call (LEAF-CLOSER), the head keeps
\ the facts of the cells of locals the loop reads and of the data addresses its
\ tokens mention (MENTIONS?) that are in integer vregs outside its layout, at a
\ `do` head leaving two such vregs for the closer's step and scratch. The head
\ also keeps the facts of the cells the loop reads in float vregs outside its
\ layout, while two other float vregs stay free (HEAD-FLOATS), a float local's
\ cell that a read feeds to a float operation first copied or loaded into one
\ (HEAD-CROSS), and one in a float vreg that every read feeds to an integer
\ operation first copied into an integer vreg (HEAD-UNCROSS). Where the target
\ keeps addresses, the entry also builds each data address the loop's own
\ tokens mention that no vreg holds into a free vreg, while two others stay
\ free for the body (HEAD-ADDR).
\ A `do` head where the target reads the limit from a vreg (EMIT-LOOP-LIMIT?)
\ keeps the limit too, before those addresses, in the vreg holding it or one it
\ is copied or loaded into, on the same terms (HEAD-LIMIT). CACHED is cut to
\ them and the head's structure keeps them (HEAD-FACTS). Each live back edge,
\ after RECONCILE, makes each that no longer holds hold again, writing only its
\ vreg (HEAD-RESTORE), so both arrivals bring them; after a call CALLS? missed
\ that is every one, which costs loads and builds, never a value. A read of a
\ kept cell is no last read (READ-AGAIN?, LOWER-LOCAL): the back edge would load
\ it again.
\ Any other loop keeps no facts at its head.
: KEPT-MASK ( n -- n ) {: k:n :}
   k CS-KEPT @ 0= if 0 exit then
   k CACHE-MASK @ ;

\ The bit of the vreg holding the cell of key, 0 for none.
: KEY-BIT ( n -- n ) {: key:n :}
   key NO-KEY = if 0 exit then
   key KEY-VREG {: v:n :}
   v 0< if 0 exit then
   1 v lshift ;

\ Q runs on each data address token t pushes: a variable's name's, or each one
\ a copy word's steps build.
: EACH-MENTION ( R n [ R n -- R ] -- R ) {: t:n q :}
   t TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL = or 0= if exit then
   t TOKEN-A0 @ {: r:n :}
   r 0< if exit then
   r XREF-REC {: rec:^ :}
   rec XREF-FLAGS DKIND:MASK and DKIND:ADDR = if
      rec REC-START COMP-BODY:ADDRESS NDICT:BOUND-VALUE q execute exit
   then
   rec NDICT:COPY? 0= if exit then
   rec NDICT:COPY-TRAILER
   [: rot drop swap NDICT:STEP-ADDR = if q execute else drop then ;] NDICT:EACH-ADDR-STEP ;

\ Whether token t pushes data address v.
: MENTIONS? ( n n -- bool ) {: t:n v:n :}
   false  t [: v = or ;] EACH-MENTION ;

\ The vregs holding a data address token j mentions.
: ADDR-BITS ( n -- n ) {: j:n :}
   0  EMIT-VREGS 0 ?do
      1 i lshift CACHED @ and 0<>  i CACHE-KEY @ KEY-ADDR 0 >=  and if
         j  i CACHE-KEY @ KEY-ADDR  MENTIONS? if 1 i lshift or then
      then
   loop ;

\ The vregs holding a cell token j, a local's read, takes, or a data address it
\ mentions; a local not yet bound holds none.
: READ-BITS ( n -- n ) {: j:n :}
   j TOKEN-KIND @ K-LOCAL-REF <> if j ADDR-BITS exit then
   j TOKEN-A0 @ {: seq:n :}
   READER @ 0<  seq BINDS @ >= and if 0 exit then
   j TOKEN-OFF @ {: at:n :}
   0  seq at LOCAL-CELLS 0 ?do  seq i at LOCAL-KEY KEY-BIT or  loop ;

\ READ-BITS of tokens from .. to-1, a quotation's included: its `[:` reads its
\ locals' cells into its record.
: READ-MASK ( n n -- n ) {: from:n to:n :}
   0  to from ?do i READ-BITS or loop ;

\ 1 at a `[:`, -1 at a `;]`, else 0.
: TOKEN-NEST ( n -- n ) {: k:n :}
   k TOKEN-KIND @ K-CONTROL <> if 0 exit then
   k TOKEN-A0 @ CF-QUOT-OPEN = if 1 exit then
   k QUOT-END? if -1 exit then
   0 ;

\ The ordinal of the `;]` closing the quotation whose body starts at token lo.
: SPAN-END ( n -- n )
   1 swap begin over 0 >  over TOKENS @ <  and while
      dup TOKEN-NEST rot + swap 1+
   repeat nip 1- ;

\ The unit's token after its token j, past a quotation that opens there.
: NEXT-OWN ( n -- n ) {: j:n :}
   j TOKEN-NEST 1 = if j 1+ SPAN-END 1+ exit then
   j 1+ ;

\ The c lowest bits m sets.
: LOWEST-BITS ( n n -- n ) {: m:n c:n :}
   0 0  EMIT-VREGS 0 ?do
      1 i lshift m and 0<>  over c < and if 1+ swap 1 i lshift or swap then
   loop drop ;

\ Facts m with the highest free integer vreg outside m and x made to hold what
\ key keys (RESTORE), while two others stay free.
: HEAD-BUILD ( n n n n -- n n ) {: m:n x:n key:n took:n :}
   INT-MASK  m x or invert and {: out:n :}
   FREE @ out and {: a:n :}
   -1  EMIT-VREGS 0 ?do  1 i lshift a and 0<> if drop i then  loop {: r:n :}
   r 0< if m x exit then
   a took or out and  1 r lshift invert and {: b:n :}
   b  b 1- and 0= if m x exit then
   key r >VREG RESTORE
   m 1 r lshift or  x ;

\ HEAD-BUILD of data address v where no vreg holds it.
: HEAD-ADDR ( n n n n -- n n ) {: m:n x:n v:n took:n :}
   v ADDR-KEY KEY-VREG 0 >= if m x exit then
   m x  v ADDR-KEY  took HEAD-BUILD ;

\ Facts m with the innermost level's limit kept: the vreg holding it where that
\ is an integer vreg outside m and x and two others stay free, else HEAD-BUILD.
: HEAD-LIMIT ( n n n -- n n ) {: m:n x:n took:n :}
   LIMIT-KEY KEY-VREG {: v:n :}
   INT-MASK  m x or invert and {: out:n :}
   v 0 >= if
      1 v lshift out and {: bit:n :}
      FREE @ took or out and  bit invert and {: b:n :}
      bit 0<>  b b 1- and 0<>  and if  m bit or  x exit then
   then
   m x LIMIT-KEY took HEAD-BUILD ;

\ HEAD-ADDR of each data address the unit's tokens after token j and before
\ token end mention, took the vregs the loop's opener frees once it opens.
: HEAD-ADDRS ( n n n n n -- n ) {: m:n x:n j:n end:n took:n :}
   m x  j NEXT-OWN begin dup end < while
      {: t:n :}
      t [: took HEAD-ADDR ;] EACH-MENTION
      t NEXT-OWN
   repeat drop  drop ;

\ The lowest float vregs of m a head keeps, while two other float vregs of out
\ stay free.
: FLOAT-KEEP ( n n -- n ) {: m:n out:n :}
   0  EMIT-VREGS EMIT-IREGS ?do  1 i lshift out and 0<> if 1+ then  loop
   {: free:n :}
   m  free 2 - 0 max  LOWEST-BITS ;

\ The float vregs of read outside held a head keeps: those holding a cell, a
\ frame slot's or a record's, which RESTORE loads in either class, two others
\ left free.
: HEAD-FLOATS ( n n -- n ) {: read:n held:n :}
   read EMIT-IREGS rshift 0= if 0 exit then
   true CLASS-MASK  held invert and {: out:n :}
   out read and CACHED @ and  out FLOAT-KEEP ;

\ The key of the cell the float local token t reads, a frame slot's or a
\ record's (LOCAL-KEY), NO-KEY for any other token, a local not yet bound, one
\ the record lacks or a cell in a home.
: FLOAT-KEY ( n -- n ) {: t:n :}
   t TOKEN-KIND @ K-LOCAL-REF <> if NO-KEY exit then
   t TOKEN-A0 @  t TOKEN-OFF @ {: seq:n at:n :}
   seq BINDS @ >= if NO-KEY exit then
   at SPLIT-BINDS drop seq + BIND-CLASS @ WF-FAM-R <> if NO-KEY exit then
   seq 0 at LOCAL-KEY {: key:n :}
   key HOME-AT 0 >= if NO-KEY exit then
   key ;

\ The operation code of name or call token k (OP-CODE), 0 for any other token.
: TOKEN-OP ( n -- n ) {: k:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL =  or 0= if 0 exit then
   k TOKEN-A0 @ {: r:n :}
   r 0< if 0 exit then
   r OP-CODE ;

\ The operand count and output layout of shuffle code (INLINE), 0 and empty for
\ any other code: the outputs deepest first, each its input's depth, 0 on top.
: SHUFFLE-SPEC ( n -- n str ) {: code:n :}
   code 19 = if 1 s" 00" exit then
   code 20 = if 3 s" 102" exit then
   code 21 = if 2 s" 0" exit then
   code 28 = if 1 s" " exit then
   code 29 = if 2 s" 01" exit then
   code 30 = if 2 s" 101" exit then
   code 31 = if 2 s" 010" exit then
   code 32 = if 3 s" 021" exit then
   code 33 = if 2 s" 1010" exit then
   code 34 = if 2 s" " exit then
   code 35 = if 4 s" 1032" exit then
   code 36 = if 4 s" 321032" exit then
   0 s" " ;

\ Whether token k compiles nothing or only pushes, moves or drops whole cells:
\ a cast, a local's read, a literal, or a shuffle.
: CELL-MOVER? ( n -- bool ) {: k:n :}
   k TOKENS @ >= if false exit then
   k TOKEN-KIND @ {: kind:n :}
   kind K-LOCAL-REF =  kind K-INT = or  kind K-REAL = or  kind K-CHAR = or
   if true exit then
   k CAST-TOKEN? if true exit then
   k TOKEN-OP {: code:n :}
   code CAST-OP? if true exit then
   code SHUFFLE-SPEC drop 0<> ;

\ The cells float operation code takes (INLINE), 0 for any other code.
: FLOAT-ARITY ( n -- n ) {: code:n :}
   code 71 = if 3 exit then
   code 59 >= code 67 <= and if 2 exit then
   code 68 >= code 70 <= and  code 85 = or  code 92 = or  code 93 = or
   code 95 = or  if 1 exit then
   0 ;

\ The cells of shuffle token k's outputs in layout outs past position m.
: CELLS-PAST ( n str n -- n ) {: k:n outs:str m:n :}
   k TOKEN-OFF @ {: at:n :}
   0  outs STR:LEN m 1+ ?do  at  outs STR:DATA i + c@ $30 -  OPERAND-CELLS +  loop ;

\ The cells above a read after CELL-MOVER? token k, d before it, or -1 when k
\ drops the read; a shuffle moves its operands whole, and the topmost copy of
\ the operand holding the read is the one counted.
: CELLS-AFTER ( n n -- n ) {: k:n d:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-LOCAL-REF = if  k TOKEN-A0 @ k TOKEN-OFF @ LOCAL-CELLS d +  exit then
   kind K-INT =  kind K-REAL = or  kind K-CHAR = or if d 1+ exit then
   k TOKEN-OP {: code:n :}
   k CAST-TOKEN?  code CAST-OP? or if d exit then
   code SHUFFLE-SPEC {: n:n outs:str :}
   d  n 0 ?do  {: rest:n :}
      i {: op:n :}
      k TOKEN-OFF @ op OPERAND-CELLS {: w:n :}
      rest w < if
         -1  outs STR:LEN 0 ?do  outs STR:DATA i + c@ $30 - op = if drop i then  loop
         {: m:n :}
         m 0< if -1 else  k outs m CELLS-PAST rest +  then  unloop exit
      then
      rest w -
   loop
   k outs -1 CELLS-PAST + ;

\ Whether copy word token k's replay, as SETTLE-OPEN settles it at k, binds
\ the cell d deep to a float local in its first step.
: BINDS-FLOAT? ( n n -- bool ) {: k:n d:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL = or 0= if false exit then
   k TOKEN-A0 @ {: r:n :}
   r 0< if false exit then
   r XREF-REC {: rec:^ :}
   rec NDICT:COPY? 0= if false exit then
   rec READ-STEPS  k TOKEN-OFF @ SETTLE-OPEN
   GIVEN-N @ 0= if false exit then
   0 GIVEN-OP @ NDICT:STEP-BIND <> if false exit then
   0 GIVEN-VAL @ NDICT:BIND-SPLIT {: n:n mask:n :}
   d n >= if false exit then
   mask  n 1- d -  rshift  1 and 0<> ;

\ The integer cells operation code takes (INLINE), each giving back one cell,
\ 0 for any other code.
: INT-ARITY ( n -- n ) {: code:n :}
   code 1 >= code 4 <= and  code 7 >= code 10 <= and or
   code 16 >= code 18 <= and or  code 25 >= code 27 <= and or
   code 41 = or  code 42 = or  code 88 = or  code 89 = or  if 2 exit then
   code 11 = code 12 = or  code 14 = or  code 15 = or
   code 37 >= code 40 <= and or  code 73 = or  code 74 = or
   code 84 = or  code 87 = or  code 91 = or  code 94 = or  if 1 exit then
   0 ;

\ Whether the read at token t feeds an operation (INLINE) of class fl: one
\ taking more cells than lie above the read, past CELL-MOVER? tokens and the
\ operations of either class that take only cells above it; for a float, a
\ replayed copy word binding it to a float local (BINDS-FLOAT?) too.
: FEEDS? ( n bool -- bool ) {: t:n fl:bool :}
   0  TOKENS @ t 1+ ?do  {: d:n :}
      i TOKEN-OP {: code:n :}
      code FLOAT-ARITY  code INT-ARITY
      fl 0= if swap then {: a:n o:n :}
      a 0<> if
         d a < if true unloop exit then
         d a - 1+
      else o 0<> if
         d o < if false unloop exit then
         d o - 1+
      else
         i CELL-MOVER? 0= if  fl if i d BINDS-FLOAT? else false then  unloop exit  then
         i d CELLS-AFTER
         dup 0< if drop false unloop exit then
      then then
   loop
   drop false ;

: FEEDS-FLOAT? ( n -- bool ) true FEEDS? ;

: FEEDS-INT? ( n -- bool ) false FEEDS? ;

\ Whether a local bound before token j is a float bind.
: FLOAT-BINDS? ( n -- bool ) {: j:n :}
   j TOKEN-OFF @ SPLIT-BINDS {: first:n count:n :}
   false  first count + first ?do  i BIND-CLASS @ WF-FAM-R = or  loop ;

\ Each float local a read in the loop feeds a float operation (FEEDS-FLOAT?): in
\ a free integer vreg outside held, copied as CROSS does, or in no vreg, loaded
\ from its slot or record cell, into a float vreg the head keeps (FLOAT-KEEP).
: HEAD-CROSS ( n n n -- ) {: j:n end:n held:n :}
   true CLASS-MASK  held invert and {: out:n :}
   INT-MASK  held invert and {: ints:n :}
   end j 1+ ?do
      i FLOAT-KEY {: key:n :}
      key NO-KEY <> if  i FEEDS-FLOAT?  else false then {: feeds:bool :}
      feeds if  key KEY-VREG  else -1 then {: v:n :}
      v 0 >= if  1 v lshift ints and FREE @ and 0<>  else feeds then if
         out  j 1+ end READ-MASK and  CACHED @ and {: kept:n :}
         FREE @ out and  kept invert and {: spare:n :}
         spare  spare negate and  kept or {: more:n :}
         spare 0<>  more out FLOAT-KEEP more =  and if
            spare LOWEST {: d:vreg :}
            key d RESTORE
            key 0 >= if  true key SLOT-FL!  then
            d RELEASE
         then
      then
   loop ;

\ Whether every read in tokens j+1 .. end-1 of the float local of key feeds
\ an integer operation (FEEDS-INT?).
: INT-READS? ( n n n -- bool ) {: key:n j:n end:n :}
   end j 1+ ?do
      i FLOAT-KEY key = if  i FEEDS-INT? 0= if false unloop exit then  then
   loop
   true ;

\ HEAD-CROSS's mirror: each float local in a float vreg outside held that the
\ loop reads only into integer operations (INT-READS?) is copied, as CROSS
\ does, into a free integer vreg the head keeps: one the facts' cut to their
\ lowest c integer vregs keeps beside those the loop reads.
: HEAD-UNCROSS ( n n n n -- ) {: j:n end:n held:n c:n :}
   INT-MASK  held invert and {: out:n :}
   end j 1+ ?do
      i FLOAT-KEY {: key:n :}
      key NO-KEY <> if key KEY-VREG else -1 then {: v:n :}
      v 0 >= if  1 v lshift held and 0=  v >VREG FLOAT?  and  else false then
      if  key j end INT-READS?  else false then if
         out  j 1+ end READ-MASK and  CACHED @ and {: kept:n :}
         FREE @ out and  kept invert and {: spare:n :}
         spare 0<> if  spare CLAIM-BIT kept or  else 0 then {: more:n :}
         spare 0<>  more c LOWEST-BITS more =  and if
            spare LOWEST {: d:vreg :}
            key d RESTORE
            key 0 >= if  false key SLOT-FL!  then
            d RELEASE
         then
      then
   loop ;

\ At entry k of a loop whose opener is token j and closer token end, -1 when
\ the loop may call, the facts its head keeps; took as HEAD-ADDRS takes it.
: HEAD-FACTS ( n n n n -- ) {: k:n j:n end:n took:n :}
   end 0< if CACHE-CLEAR exit then
   k CS-LAY-N @ {: n:n :}
   k n HELD-BACK {: held:n :}
   k CS-KIND @ CS-DO = {: counted:bool :}
   counted if  POOL n - 2 - 0 max  else EMIT-VREGS then {: cut:n :}
   j FLOAT-BINDS? if  j end held HEAD-CROSS  j end held cut HEAD-UNCROSS  then
   j 1+ end READ-MASK  CACHED @ and  held invert and {: read:n :}
   read INT-MASK and
   counted if  cut LOWEST-BITS  then
   read held HEAD-FLOATS or
   held  k 0 ?do i KEPT-MASK or loop
   counted EMIT-LOOP-LIMIT? and if took HEAD-LIMIT then
   EMIT-KEEPS-ADDR? if j end took HEAD-ADDRS else drop then
   CACHED !
   k CACHE-KEEP  1 k CS-KEPT ! ;

: HEAD-RESTORE ( n -- ) {: k:n :} k KEPT-MASK k KEPT-RESTORE ;

\ Whether HEAD-RESTORE of head k writes vreg r.
: RESTORES? ( n vreg -- bool ) {: k:n r:vreg :}
   r VREG>N {: v:n :}
   1 v lshift k KEPT-MASK and 0= if false exit then
   k v KEPT-KEY @ KEY-VREG v <> ;

\ A back edge: the layout of entry k, then head h's facts; a dead one emits nothing.
: BACK-EDGE ( n n -- ) {: k:n h:n :}
   DEAD @ 0= {: live:bool :}
   k RECONCILE
   live if h HEAD-RESTORE then
   live h FRAME-JOIN ;

\ A free integer vreg outside the facts head k keeps, which HEAD-FACTS leaves.
: SCRATCH ( n -- vreg ) {: k:n :}
   FREE @ INT-MASK and  k KEPT-MASK invert and  LOWEST ;

\ Whether head k keeps the cell of key.
: KEEPS? ( n n -- bool ) {: k:n key:n :}
   k KEPT-MASK {: m:n :}
   m 0= if false exit then
   false  EMIT-VREGS 0 ?do  1 i lshift m and 0<>  k i KEPT-KEY @ key =  and or  loop ;

: KEPT-OPEN? ( -- bool ) false  CS-N @ 0 ?do  i CS-KEPT @ 0<> or  loop ;

\ Whether an open loop's head keeps the cell of key.
: KEPT-CELL? ( n -- bool ) {: key:n :}
   KEPT-OPEN? 0= if false exit then
   false  CS-N @ 0 ?do  i key KEEPS? or  loop ;

\ Whether an open loop's head keeps a cell of local seq, read at text offset at.
: KEPT-LOCAL? ( n n -- bool ) {: seq:n at:n :}
   KEPT-OPEN? 0= if false exit then
   false  seq at LOCAL-CELLS 0 ?do  seq i at LOCAL-KEY KEPT-CELL? or  loop ;

: DO-BEGIN ( n -- ) {: end:n :}
   CS-N @ {: k:n :}
   CS-BEGIN L-N @ CS-PUSH  k SNAPSHOT
   k ORD @ 1- end 0 HEAD-FACTS
   EMIT-BEGIN, ;

\ The exit's layout is recorded under the head's, which moves up a slot with
\ its kept facts; the body continues in the exit's. Both end the scope where
\ the `begin` began it.
: DO-WHILE ( -- )
   CS-BEGIN CS-POP
   CS-LOC@ {: loc:n :}
   CS-N @ {: k:n :}
   k CS-HOME @ {: homes:n :}
   k CS-FRAME @ {: frame:bool :}
   k CS-LAY-N @ {: head:n :}
   k CACHE-MASK @  k CS-KEPT @ {: facts:n kept:n :}
   k 1+ LAY-ROOM  k k 1+ LAY-COPY
   CS-WHILE loc CS-PUSH
   CS-BEGIN loc CS-PUSH  head k 1+ CS-LAY-N !
   homes k CS-HOME !  homes k 1+ CS-HOME !  frame k 1+ CS-FRAME !
   facts k 1+ CACHE-MASK !  kept k 1+ CS-KEPT !
   CC? if
      CC-TAKE {: c:cc :}
      k SNAPSHOT
      c EMIT-WHILE-CC, exit
   then
   TAKE {: f:vreg :}
   k SNAPSHOT
   f EMIT-WHILE,
   f RELEASE ;

: DO-REPEAT ( -- )
   CS-BEGIN CS-POP
   CS-N @ dup BACK-EDGE
   CS-WHILE CS-POP
   SCOPE-END
   EMIT-REPEAT,
   CS-N @ CS-FRAME @ FRAME-MADE !
   CS-N @ ADOPT  CS-N @ CACHE-TAKE  HELD-SCOPE ;

: LAY-HOLDS? ( n vreg -- bool ) {: k:n r:vreg :}
   r VREG>N {: v:n :}
   false k CS-LAY-N @ 0 ?do k i LAY@ v = or loop ;

\ The back edge keeps the condition codes, so a pending compare's branch follows
\ it. A flag in a vreg the head holds, one HEAD-RESTORE writes or a home under
\ a head that holds no frame, which an epilogue the back edge files restores, is
\ compared before the back edge can overwrite it, and the loop goes back while
\ it is zero, the compare's NE failing. A flag in any other vreg keeps its value across the back edge and is
\ tested after.
: DO-UNTIL ( -- )
   CS-BEGIN CS-POP
   SCOPE-END
   CS-N @ {: k:n :}
   CC? if
      CC-TAKE {: c:cc :}
      k k BACK-EDGE
      c EMIT-UNTIL-CC, exit
   then
   TAKE {: f:vreg :}
   k f LAY-HOLDS?  k f RESTORES? or  f HOME? k CS-FRAME @ 0= and  or if
      f 0 EMIT-CMP-LIT
      k k BACK-EDGE
      CC-NE EMIT-UNTIL-CC, exit
   then
   k k BACK-EDGE
   f EMIT-UNTIL, ;

: DO-AGAIN ( -- )
   CS-BEGIN CS-POP
   SCOPE-END
   CS-N @ dup BACK-EDGE
   EMIT-AGAIN,
   1 DEAD ! ;

\ ---- loops -------------------------------------------------------------------
\ EMIT-LOOP-PUSH makes the level's runtime frame. EMIT-LOOP-CLOSE lands the
\ `leave` exits and the `?do` entry on the frame's pop, so every way out leaves
\ through that pop in the level's layout.
\ A `do` level's layout L is the virtual stack under the start and limit, so it
\ holds at most VS-MAX - 2 entries: the closer's step and scratch vregs lie
\ outside it and the head's kept facts (THE LOOP HEADS), and the emitter's loop
\ words touch no other vreg.
variable DO-N                       \ the open levels

: LEVELS ( n -- ) DO-N @ > if ORD @ 1- TOKEN$ NO-LOOP then ;

\ The body, the back edge, the `?do` entry's skip and every `leave` meet in the
\ level's layout.
: OPEN-LEVEL ( n bool -- ) {: end:n entry:bool :}
   TAKE {: s:vreg :}
   TAKE {: l:vreg :}
   s l EMIT-LOOP-PUSH
   CS-N @ {: k:n :}
   CS-DO L-N @ CS-PUSH  k SNAPSHOT
   k ORD @ 1- end  s FREED l FREED or  HEAD-FACTS
   s l entry EMIT-LOOP-OPEN
   s RELEASE  l RELEASE
   DO-N @ 1+ DO-N ! ;

: DO-DO ( n -- ) false OPEN-LEVEL ;

: DO-?DO ( n -- ) true OPEN-LEVEL ;

: CLOSING ( -- ) CS-DO CS-POP SCOPE-END ;

: CLOSE-LEVEL ( -- )
   DO-N @ 1- DO-N !
   EMIT-LOOP-CLOSE
   CS-N @ CS-FRAME @ FRAME-MADE ! ;

: DO-LOOP ( -- )
   CLOSING
   CS-N @ {: k:n :}
   k k BACK-EDGE
   k SCRATCH {: t:vreg :}
   t EMIT-LOOP-NEXT
   t RELEASE
   CLOSE-LEVEL ;

\ Whether layout k or the facts its head keeps hold vreg v.
: HEAD-HOLDS? ( n n -- bool ) {: k:n v:n :}
   k v >VREG LAY-HOLDS?  1 v lshift k KEPT-MASK and 0<>  or ;

: OUTSIDE ( n -- vreg ) {: k:n :}
   0 begin k over HEAD-HOLDS? while 1+ repeat
   >VREG ;

: STEP-LAYOUT ( n -- ) {: k:n :}
   k 1+ LAY-ROOM  k k 1+ LAY-COPY
   k CS-LAY-N @ {: n:n :}
   k OUTSIDE VREG>N  k 1+ n LAY!
   n 1+ k 1+ CS-LAY-N ! ;

\ The step reconciles with the layout as a vreg above it, so the layout's moves
\ leave it whole and EMIT-LOOP-STEP may clobber it.
: DO-+LOOP ( -- )
   CLOSING
   CS-N @ {: k:n :}
   k STEP-LAYOUT
   k 1+ k BACK-EDGE
   TAKE {: s:vreg :}
   k SCRATCH {: t:vreg :}
   s t EMIT-LOOP-STEP
   s RELEASE  t RELEASE
   CLOSE-LEVEL ;

: INNER-DO ( -- n )
   CS-N @ 1- begin dup CS-KIND @ CS-DO <> while 1- repeat ;

: DO-LEAVE ( -- )
   1 LEVELS
   DEAD @ 0= {: live:bool :}
   INNER-DO RECONCILE
   live INNER-DO FRAME-JOIN
   EMIT-LEAVE,
   1 DEAD ! ;

: DO-UNLOOP ( -- ) 1 LEVELS EMIT-LOOP-POP ;

: DO-INDEX ( [ vreg -- ] n -- ) {: k:n :}
   k LEVELS
   ROOM false ALLOC {: r:vreg :}
   r swap execute
   r PUSH-REG ;

\ ---- case --------------------------------------------------------------------
\ `of` compares the selector under the top with the top, which it drops; the
\ match drops the selector too, the mismatch branches past `endof` keeping it.
: OF-IMM ( -- )
   TOP VS-VAL @ {: v:n :}
   TOP REMOVE
   TOP MAT {: s:vreg :}
   SPILL-ALL
   s v EMIT-OF-LIT ;

: OF-REG ( -- )
   TAKE {: v:vreg :}
   TOP MAT {: s:vreg :}
   SPILL-ALL
   s v EMIT-OF, ;

: DO-CASE ( -- )
   EMIT-CASE,
   CS-CASE L-N @ CS-PUSH ;

\ The case or MATCH whose arms the `endof`s on top close.
: ARMS-AT ( -- n )
   CS-N @ 1- begin dup 0 >= if dup CS-KIND @ CS-ENDOF = else false then while 1- repeat
   dup 0 < if CONTROL-FAULT then ;

: OF-TEST ( -- )
   2 ENSURE
   TOP ENTRY-IMM? if OF-IMM else OF-REG then
   DROP1
   CS-OF L-N @ CS-PUSH
   CS-N @ 1- CACHE-KEEP ;

: DO-OF ( -- )
   ARMS-AT CS-KIND @ CS-CASE <> if CONTROL-FAULT then
   OF-TEST ;

\ The facts every live arm so far shares, in the entry of the case or MATCH,
\ which notes that a live arm reaches its close.
: ARM-END ( bool -- ) {: live:bool :}
   live 0= if exit then
   ARMS-AT {: k:n :}
   k CACHE-MEET  k CACHE-KEEP  true k CS-ARRIVED ! ;

\ Past the close of entry k's case or MATCH the fallthrough is dead when neither
\ its default arm (live) nor any arm's end arrives live, as past a `then` both
\ of whose arms are dead.
: CLOSE-ARMS ( bool n -- ) {: live:bool k:n :}
   live  k CS-ARRIVED @ or  if exit then
   1 DEAD ! ;

\ The next arm starts with this arm's mismatch facts (a MATCH's last arm has none); a dead
\ arm's end jumps nowhere. An arm's facts are recorded where it leaves, after LAND's writes.
: DO-ENDOF ( -- )
   CS-TOP-KIND {: kind:n :}
   CS-OF CS-LAST CS-POP2
   SCOPE-END
   DEAD @ 0= {: live:bool :}
   LAND
   live ARMS-AT FRAME-JOIN
   live ARM-END
   kind CS-OF = if
      live EMIT-ENDOF,  CS-N @ CACHE-TAKE  CS-N @ CS-FRAME @ FRAME-MADE !
   then
   CS-ENDOF L-N @ CS-PUSH ;

\ The default arm drops the selector, and every `endof` lands after the drop.
: DO-ENDCASE ( -- )
   DEAD @ 0= if DROP1 then
   DEAD @ 0<>
   DEAD @ 0= {: live:bool :}
   LAND
   begin CS-TOP-KIND CS-ENDOF = while CS-ENDOF CS-POP repeat
   CS-CASE CS-POP
   live CS-N @ FRAME-JOIN
   EMIT-ENDCASE,
   CS-N @ ARRIVE
   live CS-N @ CLOSE-ARMS
   SCOPE-END ;

\ ---- the rest of the keywords ------------------------------------------------
variable REC-NEXT                    \ the open unit's next free record cell
\ 1 while unit 0 is an entry unit (ENTRY-UNIT) and the body is unit 1, else 0;
\ quotation k is unit k + UNIT0.
variable UNIT0
variable UNIT-M                      \ the pass value of the results the open unit gives back in registers
variable SELF-N                      \ the pass value of the cells the definition's body takes in registers
variable SELF-M                      \ and of those it gives back in them

: QUNIT ( n -- n ) UNIT0 @ + ;

\ Every return of a unit gives back its UNIT-M results in registers; an
\ unreachable `exit`, as one after a tail call, emits nothing.
: DO-EXIT ( -- )
   DEAD @ if exit then
   HELD-DROP  UNIT-M @ TO-PASS EMIT-RETURN 1 DEAD ! ;

\ A call of unit u, which takes the cells of pass value in in registers and
\ gives back those of out.
: UNIT-CALL ( n n n -- ) {: u:n in:n out:n :}
   in TO-PASS  u EMIT-CALL-UNIT  out FROM-PASS ;

: DO-RECURSE ( -- ) UNIT0 @ SELF-N @ SELF-M @ UNIT-CALL ;

DYNAMIC-BUFFER RS-V vreg     \ reserved to EMIT-VREGS by RESET-STATE: one
                                     \ return-stack move's vregs, the deepest
                                     \ slot first

: RS-PART ( n -- n ) VS-MAX min ;

\ The top cell goes into the deepest slot.
: TOR-PART ( n -- ) {: c:n :}
   c 0 ?do TAKE i RS-V ! loop
   0 RS-V c EMIT-TOR
   c 0 ?do i RS-V @ RELEASE loop ;

\ c free vregs in RS-V, with room for an entry each.
: RS-ALLOC ( n -- ) {: c:n :}
   begin VS-N @ c + VS-MAX > while EVICT repeat
   c 0 ?do false ALLOC i RS-V ! loop ;

\ RS-V's c vregs pushed in the order `r>` leaves cells: the top slot's deepest.
: RS-PUSH ( n -- ) {: c:n :}
   c 0 ?do c 1- i - RS-V @ PUSH-REG loop ;

: RFROM-PART ( n -- ) {: c:n :}
   c RS-ALLOC  0 RS-V c EMIT-RFROM  c RS-PUSH ;

\ The c cells k under the top, copied as RFROM-PART would pop them.
: RFETCH-PART ( n n -- ) {: c:n k:n :}
   c RS-ALLOC  0 RS-V c k EMIT-RFETCH  c RS-PUSH ;

: TOR-CELLS ( n -- )
   begin dup 0 > while dup RS-PART dup TOR-PART - repeat drop ;

: RFROM-CELLS ( n -- )
   begin dup 0 > while dup RS-PART dup RFROM-PART - repeat drop ;

: RFETCH-CELLS ( n -- ) {: n:n :}
   0 begin dup n < while dup n swap - RS-PART  2dup swap RFETCH-PART  + repeat drop ;

: PAIR-CELLS ( -- n ) 0 WS @ 1 WS @ + ;

\ `2>r` is `swap >r >r`, `2r>` is `r> r> swap`, `2r@` is `2r> 2dup 2>r`: over
\ one-cell operands one move, the deeper operand in the deeper slot, as the
\ primitives order them (habu1.f B2TOR).
: 2TOR ( -- ) SWAP-OP PAIR-CELLS TOR-CELLS ;
: 2RFROM ( -- ) PAIR-CELLS RFROM-CELLS  WS-SWAP SWAP-OP WS-SWAP ;
: 2RFETCH ( -- ) PAIR-CELLS RFETCH-CELLS  WS-SWAP SWAP-OP WS-SWAP ;

: DO-TICK ( n -- ) {: r:n :}
   ORD @ TOKEN$ {: tok:str :}
   r XREF-REC {: rec:^ :}
   rec NDICT:TICK-REJECTED? if tok NO-TICK then
   rec REC-START {: xt:n :}
   xt 0= if tok NO-CODE then
   ROOM false ALLOC {: r:vreg :}
   xt r EMIT-ADDR-CODE
   r PUSH-REG ;

\ Character token k: its operand's one byte, the token's a0; a longer operand
\ never reaches tier 0, since the checker refuses it.
: DO-CHAR ( n -- ) {: k:n :}
   k TOKEN-A0 @ PUSH-CONST ;

\ The xt's vreg is written, so a home's is copied first.
: DO-EXECUTE ( -- )
   TAKE {: x:vreg :}
   SPILL-ALL
   x HOME? 0= if x EMIT-EXECUTE exit then
   false ALLOC {: d:vreg :}
   d x EMIT-MOV  d EMIT-EXECUTE  d RELEASE ;

\ ---- tail position -----------------------------------------------------------
EXPORT CHECKER-TAPE:K-MATCH
EXPORT CHECKER-TAPE:K-MATCH-END
EXPORT CHECKER-TAPE:K-MATCH-OF
EXPORT CHECKER-TAPE:K-OPERAND

\ Whether token j belongs to the unit being opened: short of the tape's end, the
\ split's `does>` and the unit's `;]`.
: UNIT-TOKEN? ( n -- bool ) {: j:n :}
   j TOKENS @ >= if false exit then
   j SPLIT @ <>  j QUOT-END? 0=  and ;

: LOOP-OPENER? ( n -- bool ) {: c:n :} c CF-BEGIN =  c CF-DO = or  c CF-?DO = or ;

: LOOP-CLOSER? ( n -- bool ) {: c:n :}
   c CF-UNTIL =  c CF-AGAIN = or  c CF-REPEAT = or  c CF-LOOP = or  c CF-+LOOP = or ;

\ Token t's change to the depth of the structures open.
: FW-DEPTH ( n -- n ) {: t:n :}
   t TOKEN-KIND @ {: kind:n :}
   kind K-MATCH =  kind K-MATCH-OF = or if 1 exit then
   kind K-MATCH-END = if -1 exit then
   kind K-CONTROL <> if 0 exit then
   t TOKEN-A0 @ {: c:n :}
   c CF-IF =  c CF-CASE = or  c CF-OF = or  c CF-WHILE = or  c LOOP-OPENER? or if 1 exit then
   c CF-REPEAT = if -2 exit then
   c CF-THEN =  c CF-ENDOF = or  c CF-ENDCASE = or  c LOOP-CLOSER? or if -1 exit then
   0 ;

\ The `then`, `endcase` or `;MATCH` a path leaving an arm by `else` or
\ `endof` lands past.
: CLOSER? ( n -- bool ) {: j:n :}
   j TOKEN-KIND @ K-MATCH-END = if true exit then
   j TOKEN-KIND @ K-CONTROL <> if false exit then
   j TOKEN-A0 @ {: c:n :}
   c CF-THEN =  c CF-ENDCASE = or ;

\ From token j, after an `else` or `endof`, the token past the closer of the
\ structure the arm belongs to; -1 when the unit ends first.
: PAST-CLOSER ( n -- n )
   0 swap begin dup UNIT-TOKEN? while
      over 0= if  dup CLOSER? if nip 1+ exit then  then
      dup FW-DEPTH rot + swap NEXT-OWN
   repeat 2drop -1 ;

\ The token a path reaches after token j when j emits nothing on it, the
\ tape's end past an `exit`; -1 when j emits. A dead arm's `else` or `endof`
\ jumps nowhere, and a `then` it reaches joins nothing.
: QUIET-NEXT ( n -- n ) {: j:n :}
   j CAST-TOKEN?  j TOKEN-KIND @ K-OPERAND =  or if j 1+ exit then
   j TOKEN-KIND @ K-CONTROL <> if -1 exit then
   j TOKEN-A0 @ {: c:n :}
   c CF-EXIT = if TOKENS @ exit then
   c CF-THEN = if j 1+ exit then
   c CF-ELSE =  c CF-ENDOF = or if j 1+ PAST-CLOSER exit then
   -1 ;

\ Whether every token after token t on its path to the unit's end emits
\ nothing.
: LAST? ( n -- bool )
   1+ begin dup END-AT? 0= while
      QUIET-NEXT  dup 0< if drop false exit then
   repeat drop true ;

\ A call to `to`, whose callee takes the cells of pass value in and gives back
\ those of out in registers, moves the virtual stack into its pass layout
\ first. A call nothing follows on its path (LAST?) tail-calls a callee in the
\ code region that gives back the unit's pass value, a replay's call step only
\ as its last step, and leaves its path dead as `exit` does; a unit that built
\ a record calls instead, since a tail call would free the record's frame.
\ `execute` is no call: DO-EXECUTE runs its xt in place. A kernel callee
\ stays a call: a jump there saves about 1 KB of 2.4 MB of code.
\ Whether a call to `to` giving back the results of pass value out is a tail
\ branch, last when nothing follows it on its path: the unit gives back the
\ same pass value, so each result is in the register its caller reads.
: TAIL? ( n n bool -- bool ) {: to:n out:n last:bool :}
   last to NPUB:IN-REGION? and REC-NEXT @ 0= and  out UNIT-M @ = and ;

: DO-CALL ( n n n n -- ) {: to:n in:n out:n loc:n :}
   to EXEC-START @ = if DO-EXECUTE exit then
   to out  ORD @ 1- LAST?  STEPS-LEFT @ 0 > 0= and  TAIL? {: tail:bool :}
   tail if HELD-DROP then
   in TO-PASS
   tail if  to loc EMIT-TAIL  1 DEAD ! exit  then
   to loc EMIT-CALL
   out FROM-PASS ;

: MOVE-OP ( ^u8 n str -- ) {: a:^ k:n outs:str :}
   a k WIDTHS  outs MOVE-WIDE ;

\ ---- whole-width memory ------------------------------------------------------
: CELLS0 ( ^u8 -- n ) {: a:^ :} a 1 WIDTHS 0 WS @ ;

\ Adds k bytes to the top.
: ADDR+ ( n -- ) {: k:n :}
   k 0= if exit then
   k PUSH-CONST [: + ;] OP-ADD true ALU2 ;

\ Data address v pushed: the vreg holding it, else one it is built in; when a
\ later mention may take it (again), the highest free one, which keeps it.
: PUSH-ADDR ( n bool -- ) {: v:n again:bool :}
   ROOM
   v ADDR-KEY KEY-HELD {: h:n :}
   h 0 >= if h >VREG PUSH-REG exit then
   again if ALLOC-HIGH else false ALLOC then {: r:vreg :}
   v r EMIT-ADDR-DATA
   r PUSH-REG
   again 0= if r CACHE-DROP then ;

: PUSH-BASE ( -- ) ROOM false ALLOC {: r:vreg :}  r EMIT-BASE  r PUSH-REG ;

\ `dbase@`: false when the emitter has none, so the name is a call.
: PUSH-DBASE ( -- bool )
   EMIT-DBASE? 0= if false exit then
   ROOM false ALLOC {: r:vreg :}  r EMIT-DBASE  r PUSH-REG  true ;

\ A bool's fetched byte as the flag step 87 makes of it; the compare may pend.
: BOOL-FLAG ( -- ) [: 0<> bool>n ;] CC-NE CMP0 ;

\ A bool's fetched byte as a flag on the stack, never a pending compare.
: BOOL-VALUE ( -- ) 1 ENSURE  TOP MAT  TOP REMOVE  0 CC-NE PUSH-FLAG-LIT ;

\ The top as the truth a bool's byte stores, so true is $FF.
: BOOL-TRUTH ( -- ) 1 ENSURE  TOP CONST? if [: 0<> bool>n ;] FOLD1 exit then  BOOL-VALUE ;

\ The top address in a vreg no entry holds, and how far past the address it is;
\ a home, or a vreg an entry shares (that entry's REMOVE or EVICT frees it), is
\ copied.
: TAKE-BASE ( -- vreg n )
   1 ENSURE
   TOP VS-OFF @ {: off:n :}
   0 TOP VS-OFF !
   TAKE {: r:vreg :}
   r VREG>N NO-ENTRY HOLDERS 0=  r HOME? 0= and  if r off negate exit then
   false ALLOC {: d:vreg :}
   d r off EMIT-ADD
   d 0 ;

\ a's new b and the displacement of a w-byte access at off, a being b bytes
\ past the address: a moves by the part of off - b the access cannot encode.
: REACH ( n vreg n width -- n n ) {: b:n a:vreg off:n w:width :}
   off b - w EMIT-DISP-PART {: disp:n :}
   off b - disp - {: rest:n :}
   rest 0= if b disp exit then
   a a rest EMIT-ADD
   b rest + disp ;

\ A wide value's address leaves the stack first: it is read once, no cell moves
\ down over it, and a bool cell is a value, not a compare a branch takes.
: DO-FETCH ( ^u8 -- ) {: a:^ :}
   a CELLS0 {: w:n :}  0 WP @ {: p:n :}
   w 1 < if E-T0-BUNDLE throw then
   w 1 = if p 0 CELL-PLACE rot ADDR+ swap a FLOAT-CELL? FETCH if BOOL-FLAG then exit then
   TAKE-BASE {: r:vreg b:n :}
   b w 0 ?do
      p i CELL-PLACE {: off:n cw:width flag:bool :}
      r off cw REACH {: disp:n :}
      \ The base counts as an entry: EVICT's ADD-OFF may need a free vreg beside it.
      VS-N @ 1+ VS-MAX >= if EVICT then
      false ALLOC {: d:vreg :}
      d r disp cw EMIT-LOAD
      d PUSH-REG
      flag if BOOL-VALUE then
   loop drop
   r RELEASE ;

\ A wide value's cells store top down from where each stands, under the address
\ taken first, so each cell and the address are read once.
: DO-STORE ( ^u8 -- ) {: a:^ :}
   a CELLS0 {: w:n :}  0 WP @ {: p:n :}
   w 1 < if E-T0-BUNDLE throw then
   w 1 = if p 0 CELL-PLACE if SWAP1 BOOL-TRUTH SWAP1 then swap ADDR+ STORE exit then
   TAKE-BASE {: r:vreg b:n :}
   b w 0 ?do
      p w 1- i - CELL-PLACE {: off:n cw:width flag:bool :}
      1 ENSURE
      flag if BOOL-TRUTH then
      TOP ZERO-STORE? if
         r off cw REACH {: disp:n :}
         r disp cw false EMIT-STORE-ZERO
      else
         cw WIDTH>N CELL = if TOP MAT-ANY else TOP MAT then {: s:vreg :}
         r off cw REACH {: disp:n :}
         s r disp cw EMIT-STORE
      then
      TOP REMOVE
   loop drop
   r RELEASE ;

\ ---- strings -----------------------------------------------------------------
\ A string is one token whose span is the payload; the checker reports its body,
\ decoded for an escaped literal (src/core/checker.f CHECKER-TAPE:STRING), and
\ the tape copies it. Bytes are interned (INTERN:STRING), so equal bodies
\ share an address.

EXPORT CHECKER-TAPE:K-COUNTED-STRING
EXPORT CHECKER-TAPE:K-STRING
EXPORT CHECKER-TAPE:K-PRINTED-STRING

: STRING-KIND? ( n -- bool ) {: kind:n :}
   kind K-STRING =  kind K-COUNTED-STRING = or
   kind K-PRINTED-STRING = or ;

\ String token k's interned address and its length.
: INTERN-BODY ( n bool -- n n ) {: k:n counted:bool :}
   TXT$ k TOKEN-OFF @ + {: s:^ :}
   k TOKEN-AT @ {: body:n :}
   k TOKEN-U @ {: u:n :}
   body 0< u 0= or counted 0= and if s u >str INTERN:STRING u exit then
   counted if 1 else 0 then {: at:n :}
   at u + STR-BUF-RESERVE
   body 0< if s at STR-BUF u BYTE-COPY else body BODIES at STR-BUF u BYTE-COPY then
   counted if u >U8 0 STR-BUF c! then
   0 STR-BUF at u + >str INTERN:STRING u ;

\ `."` and `is` call the engine's `type` and `xt!` whatever the source's
\ package scope.
CAST: XT>N ( xt -- n )

\ ---- is ----------------------------------------------------------------------
\ `is W` pushes W's cell (NDICT:REC-DEFER-CELL) and calls `xt!`; a W that is missing or no deferred word is E-T0-DEFER.

: DO-IS ( n n -- ) {: r:n loc:n :}
   ORD @ TOKENS @ >= if ORD @ 1- TOKEN$ IS-ALONE then
   ORD @ TOKEN$ {: tok:str :}        \ the operand
   r 0< if tok NO-DEFER then
   r XREF-REC NDICT:REC-DEFER-CELL {: cell:n :}
   cell 0= if tok NOT-DEFER then
   cell false PUSH-ADDR
   ['] xt! CALLABLE>N 0 0 loc DO-CALL ;

\ ---- quotations --------------------------------------------------------------
\ A quotation is a unit of its own in the same emission (src/habu/t0-emit.f
\ THE UNITS). At `[:` the body pushes the unit's address and skips the tokens
\ through the matching `;]`; once the definition is compiled each quotation is
\ compiled from its first token (QORD), in the order the `[:` tokens were met,
\ nested ones after their parent. Each unit starts with an empty virtual
\ stack, no structure, loop level or local, as the checker reads a quotation.
\
\ A reading quotation's `[:` builds its record in the frame of the unit it is written in
\ (MAKE-RECORD): the unit's address, then the cells of each local read, in first-read order.
variable NQ                         \ units met so far, the definition's included
DYNAMIC-BUFFER QORD n               \ each quotation's first ordinal
variable NESTED                     \ the `[:` tokens skipped inside quotations so far
DYNAMIC-BUFFER QACTS n              \ each quotation's `;]` a1: nonzero when it acts
variable READS-N                    \ the entries READS holds

\ Whether token j is the first read of its local in tokens lo .. j.
: FIRST-READ? ( n n -- bool ) {: lo:n j:n :}
   j TOKEN-KIND @ K-LOCAL-REF <> if false exit then
   j lo ?do
      i TOKEN-KIND @ K-LOCAL-REF =  i TOKEN-A0 @ j TOKEN-A0 @ =  and if
         false unloop exit
      then
   loop
   true ;

\ How many locals the quotation whose body starts at token lo reads, and their
\ cells.
: READS-OF ( n -- n n ) {: lo:n :}
   lo 1- TOKEN-OFF @ {: at:n :}
   0 0  lo SPAN-END lo ?do
      lo i FIRST-READ? if  swap 1+ swap  i TOKEN-A0 @ at LOCAL-CELLS +  then
   loop ;

\ The open unit's record cells, its tokens starting at from: for each reading
\ quotation written directly in it, its address and its locals' cells. The
\ frame is made at the start: these cells live across joins, which end a frame
\ made in an arm.
: OPEN-RECORD ( n -- )
   0 swap begin dup UNIT-TOKEN? while
      dup TOKEN-NEST 1 = if
         1+ dup READS-OF swap 0 > if 1+ rot + swap else drop then
         SPAN-END
      then
      1+
   repeat drop
   dup 0 > if EMIT-REC-CELLS  true EMIT-FRAME else drop then ;

\ Append the reads of the quotation whose body starts at token lo to READS: how
\ many.
: KEEP-READS ( n -- n ) {: lo:n :}
   READS-N @ {: at:n :}
   lo SPAN-END lo ?do
      lo i FIRST-READ? if
         READS-N @ 1+ READS-RESERVE
         i TOKEN-A0 @ READS-N @ READS !
         1 READS-N +!
      then
   loop
   READS-N @ at - ;

\ A vreg holding the cell of key k: one the facts name, a HELD cell's holder
\ included, else its home, else loaded in the class SLOT-FL? names.
: KEY-CELL ( n -- vreg ) {: k:n :}
   k KEY-HELD {: v:n :}
   v 0 >= if v >VREG exit then
   k HOME-AT {: h:n :}
   h 0 >= if h >VREG exit then
   k SLOT-FL? ALLOC {: r:vreg :}
   r k  k 0< if invert EMIT-ENV-LOAD else EMIT-SLOT-LOAD then
   r ;

\ A vreg holding cell i of local seq. A local the record lacks is rejected at the
\ token before the cursor.
: LOCAL-CELL ( n n n -- vreg ) {: seq:n i:n at:n :}
   seq i at LOCAL-KEY {: key:n :}
   key NO-KEY = if ORD @ 1- TOKEN$ NO-LOCAL then
   key KEY-CELL ;

: SKIP-TOKEN ( n -- n ) {: k:n :}
   k TOKENS @ >= if NDEFINITION:CLOSE$ UNCLOSED then
   k TOKEN-KIND @ K-CONTROL <> if 0 exit then
   k TOKEN-A0 @ CF-QUOT-OPEN = if 1 NESTED +! 1 exit then
   k QUOT-END? if -1 exit then
   0 ;

: SKIP-QUOT ( -- )
   1 begin dup 0 > while ORD @ SKIP-TOKEN +  1 ORD +! repeat drop ;

: PUSH-UNIT ( n -- ) {: k:n :}
   ROOM false ALLOC {: r:vreg :}
   k r EMIT-ADDR-QUOT
   r PUSH-REG ;

\ At the open unit's next free record cell, the record of reading quotation k,
\ whose body starts at token lo; its value pushed.
: MAKE-RECORD ( n n -- ) {: k:n lo:n :}
   lo 1- TOKEN-OFF @ {: at:n :}
   REC-NEXT @ {: base:n :}
   false ALLOC {: r:vreg :}
   k QUNIT r EMIT-ADDR-QUOT  r base EMIT-REC-STORE  r RELEASE
   base 1+  k QR-AT @ dup k QR-N @ + swap ?do
      i READS @ {: seq:n :}
      seq at LOCAL-CELLS 0 ?do
         seq i at LOCAL-CELL {: v:vreg :}
         dup v swap EMIT-REC-STORE  v RELEASE  1+
      loop
   loop
   REC-NEXT !
   ROOM false ALLOC {: q:vreg :}
   base q EMIT-REC-QUOT
   q PUSH-REG ;

: DO-QUOT ( -- )
   NQ @ {: k:n :}
   k 1+ QORD-RESERVE  k 1+ QR-AT-RESERVE  k 1+ QR-N-RESERVE  k 1+ QACTS-RESERVE
   ORD @ k QORD !
   k 1+ NQ !
   READS-N @ k QR-AT !
   ORD @ KEEP-READS k QR-N !
   k QR-N @ 0= if SKIP-QUOT  ORD @ 1- TOKEN-A1 @ k QACTS !  k QUNIT PUSH-UNIT exit then
   k ORD @ MAKE-RECORD
   SKIP-QUOT  ORD @ 1- TOKEN-A1 @ k QACTS ! ;

\ ---- the does> split ---------------------------------------------------------
\ A `does>` definer is one text split at M-DOES, just past its `does> `, which
\ NDEFINITION:CHECK-DOES-HEAD checks. The parent is unit 0 up to the `does>`
\ token, where it calls `does-patch` with the clause's address (0 for an empty
\ clause) and its made words' interned facts text, then returns. The clause is the
\ unit after every quotation of the parent text, nested ones included; its own quotations follow it, and an empty clause's unit is still
\ built. The clause binds locals of its own, whose cells its own scan measured.
variable EMPTY-CLAUSE               \ whether the clause compiles nothing
variable CLAUSE-ORD                 \ the checker's ordinal of the clause's first token

\ A clause of `CAST:` words only counts as empty: it compiles nothing.
: CLAUSE-EMPTY? ( -- bool )
   TOKENS @ CLAUSE-ORD @ ?do  i CAST-TOKEN? 0= if false unloop exit then  loop
   true ;

\ The clause's patch.
: DOES-TAIL ( -- )
   NQ @ NESTED @ + CLAUSE !
   EMPTY-CLAUSE @ if 0 PUSH-CONST else CLAUSE @ QUNIT PUSH-UNIT then
   NDEFINITION:DOES-TEXT {: s:str :}
   s INTERN:STRING false PUSH-ADDR
   s STR:LEN PUSH-CONST
   SPILL-ALL
   NDICT:DOES-PATCH-ENTRY CUT @ NDEFINITION:DOES-SPAN - EMIT-CALL ;

\ ---- MATCH and construct -----------------------------------------------------
\ `MATCH fam` reads its value as the cells the checker proved at the family
\ token, tag on top, and opens a case over the tag; each arm drops the tag and
\ the pads proved at its `of`. A niche family's MATCH has no tag: it is an `if`
\ on its one cell, zero for the empty variant. The checker proved the arms
\ exhaustive, so the last arm compares no tag and falls through to `;MATCH`.
\ `construct fam v` pushes the variant's pads as zeros, then its tag, which a
\ niche family omits. A call
\ first pushes, as zeros, the pads the checker proved the call's instantiation
\ adds (NDICT:CON-PADS):
\ OPTION:NONE at option<pt>. A form whose facts are missing or disagree is
\ E-T0-MATCH: MATCH-CK names the token
\ being compiled, a family or variant that resolves nothing or a MATCH with no
\ cells proved under its tag; DO-ARM names the token in place of a missing `of`.
\ The facts are the checker's, filed under the ordinal of the token that holds
\ them.
: MATCH-CK ( bool -- ) 0= if ORD @ 1- TOKEN$ NO-FACTS then ;

\ The niche MATCH whose arm is open on top, or -1: before its first arm, in it
\ (`if`) or in its last (`else`).
: NICHE-AT ( -- n )
   CS-N @ 1- {: t:n :}
   t 0< if -1 exit then
   t CS-KIND @ CS-NICHE = if t exit then
   t 1 < if -1 exit then
   t CS-KIND @ {: kind:n :}
   kind CS-IF =  kind CS-ELSE = or  t 1- CS-KIND @ CS-NICHE = and if t 1- exit then
   -1 ;

\ The last arm falls through to `;MATCH` and every other `endof` lands here;
\ a MATCH not on a niche holds in its entry the facts its arms share. A niche
\ MATCH closes as its `then`, dead when both arms end dead.
: CLOSE-MATCH ( -- )
   NICHE-AT 0 >= if
      CS-TOP-KIND CS-ELSE = MATCH-CK
      DO-THEN  CS-NICHE CS-POP  SCOPE-END exit
   then
   CS-TOP-KIND CS-MATCH <> MATCH-CK
   begin CS-TOP-KIND CS-ENDOF = while CS-ENDOF CS-POP repeat
   CS-MATCH CS-POP
   EMIT-ENDCASE,  CS-N @ CACHE-TAKE
   false CS-N @ CLOSE-ARMS
   SCOPE-END ;

\ Token j's change to the MATCH nesting depth d.
: NEST ( n n -- n ) {: d:n j:n :}
   j TOKEN-KIND @ K-MATCH = if d 1+ exit then
   j TOKEN-KIND @ K-MATCH-END = if d 1- exit then
   d ;

EXPORT CHECKER-TAPE:K-MATCH-ARM

\ Whether the arm whose `of` is token k is its MATCH's last: its `;MATCH` comes
\ before another arm of its own.
: LAST-ARM? ( n -- bool ) {: k:n :}
   0  TOKENS @ k 1+ ?do
      dup 0= if
         i TOKEN-KIND @ K-MATCH-ARM = if drop false unloop exit then
         i TOKEN-KIND @ K-MATCH-END = if drop true unloop exit then
      then
      i NEST
   loop
   drop false ;

\ The last arm drops the tag and its variant's literal.
: LAST-TEST ( -- )
   DROP1 DROP1
   CS-LAST L-N @ CS-PUSH ;

\ A niche MATCH's first arm opens an `if` on the cell, which the empty
\ variant's arm drops as its one pad.
: NICHE-OF ( n -- ) {: at:n :}
   TOP CONST? MATCH-CK
   TOP VS-VAL @ {: tag:n :}
   DROP1
   at LAST-ARM? if
      CS-TOP-KIND CS-ELSE = MATCH-CK
   else
      CS-TOP-KIND CS-NICHE = MATCH-CK
      1 ENSURE  TOP MAT 0 EMIT-CMP-LIT
      tag 0= if CC-EQ else CC-NE then PEND
      DO-IF
   then ;

\ The mismatch keeps the value for the next arm.
: ARM-OF ( n -- ) {: at:n :}
   NICHE-AT {: j:n :}
   j 0 >= if j else ARMS-AT dup CS-KIND @ CS-MATCH = MATCH-CK then {: k:n :}
   at NDICT:MATCH-CELLS {: pads:n :}
   pads NDICT:MATCH-NONE <> MATCH-CK
   k CS-WID @ pads - {: pay:n :}
   pay 0 >= MATCH-CK
   at CHECKER-OWNER:MATCH-PAYLOAD drop pay = MATCH-CK
   j 0 >= if at NICHE-OF else at LAST-ARM? if LAST-TEST else OF-TEST then then
   pads 0 ?do DROP1 loop ;

\ A niche MATCH's first arm's `endof` is an `else`, and its last arm's waits
\ for `;MATCH`.
: ARM-ENDOF ( -- )
   NICHE-AT 0< if DO-ENDOF exit then
   CS-TOP-KIND CS-IF = if DO-ELSE then ;

EXPORT TFAM:TFAM-NICHE?
EXPORT TFAM:TFAM-SLOTS@
EXPORT TFAM:TFL-CON-FAM?

: DO-MATCH ( n n -- ) {: fam:n at:n :}
   fam 0 >= MATCH-CK
   at NDICT:MATCH-CELLS {: w:n :}
   w NDICT:MATCH-NONE <> MATCH-CK
   fam TFAM-NICHE? {: niche:bool :}
   niche if w else w 1- then {: wid:n :}
   wid fam TFAM-SLOTS@ >= MATCH-CK
   niche if CS-NICHE else EMIT-CASE, CS-MATCH then {: kind:n :}
   CS-N @ {: k:n :}
   kind L-N @ CS-PUSH
   k 1+ CS-WID-RESERVE
   wid k CS-WID ! ;

\ A variant's tag; the checker files K-MATCH-OF only for an `of`, which a body
\ ending here lacks.
: DO-ARM ( n -- ) {: tag:n :}
   tag 0 >= MATCH-CK
   ORD @ TOKENS @ >= if NDEFINITION:CLOSE$ NO-OF then
   ORD @ TOKEN-KIND @ K-MATCH-OF <> if ORD @ TOKEN$ NO-OF then
   tag PUSH-CONST ;

\ The family is the token before the variant. A niche
\ value is the bundle without its tag.
: DO-CONSTRUCT ( n n n -- ) {: tag:n pads:n at:n :}
   tag 0 >= MATCH-CK
   at CHECKER-OWNER:CALL-CELLS drop 0 >= MATCH-CK
   at 1- TOKEN$ TFL-CON-FAM? MATCH-CK {: fam:n :}
   pads at NDICT:CON-PADS +  0 ?do 0 PUSH-CONST loop
   fam TFAM-NICHE? if exit then
   tag PUSH-CONST ;

\ ---- local reads -------------------------------------------------------------
\ The cell of a str that token j's `data` (0) or `len` (1) keeps, else -1.
: STR-HALF ( n -- n ) {: j:n :}
   j TOKENS @ >= if -1 exit then  j TOKEN-OP {: code:n :}
   code 45 = if 0 exit then
   code 46 = if 1 exit then
   -1 ;

\ The open unit's span end, -1 until READ-AGAIN? first walks it: every token it
\ is given is the open unit's, outside its quotations, and all of those end there.
variable UNIT-END

\ Whether a read of local seq follows token j in the text of j's unit, inside a
\ quotation there too, or an open loop's head keeps a cell of it (THE LOOP
\ HEADS); the unit ends at its `;]`, the split or its last token.
: READ-AGAIN? ( n n -- bool ) {: seq:n j:n :}
   seq j TOKEN-OFF @ KEPT-LOCAL? if true exit then
   UNIT-END @ 0< if j 1+ SPAN-END UNIT-END ! then
   UNIT-END @  j SPLIT @ < if SPLIT @ min then {: end:n :}
   end 1+ j 1+ ?do
      i TOKEN-KIND @ K-LOCAL-REF =  i TOKEN-A0 @ seq =  and if
         true unloop exit
      then
   loop
   false ;

\ A two-cell local before `data` or `len` loads only the cell the token keeps; a
\ constant stands for the other, which the token's DROP1 or NIP1 removes. That
\ entry holds no register and lives only until then.
: DO-LOCAL ( n -- ) {: k:n :}
   ORD @ 1- {: j:n :}
   j TOKEN-OFF @ {: at:n :}
   k at LOCAL-CELLS {: c:n :}
   k j READ-AGAIN? {: again:bool :}
   c 2 = if ORD @ STR-HALF else -1 then {: h:n :}
   h 0< if
      c 0 ?do ROOM k i at LOCAL-CELL  k i at LOCAL-KEY  again PUSH-READ loop exit
   then
   ROOM
   2 0 ?do
      i h = if k i at LOCAL-CELL  k i at LOCAL-KEY  again PUSH-READ
      else K-CONST 0 VS-N @ ENTRY!  1 VS-N +! then
   loop ;

\ ---- the throw on -------------------------------------------------------------
\ THE THROW ON. A rejection's record is carried while its throw is the newest
\ this thread began, as THROWS-CELL counts them and STAMP-CELL names it; a
\ stated text likewise while TEXT-STAMP-CELL names its throw, and the call
\ chain of a `throw` while PLACE-STAMP-CELL does. Every cell is read through
\ `data-base`, the running task's region. The machine, per task: cells THROWS,
\ STAMP, TEXT-STAMP and PLACE-STAMP, PLACE-STAMP's place, where its chain
\ restarts, and the hold depth (REASON-ABI's HOLDS-CELL); per counted catch a
\ kept count, and a kept code when a hop call names it; per `finally` frame a
\ held text, or none. Inputs and transitions:
\   a throw begins       THROWS := THROWS + 1, in the kernel; at `throw`, unless
\                        PLACE-STAMP is THROWS, PLACE-STAMP := THROWS and
\                        its place := the `throw` call, its chain empty;
\   a throw reaches      in the kernel, while PLACE-STAMP is THROWS and the
\   a catch              place is not none, the chain gains the records it
\                        unwound, while the place holds;
\   a record is kept     STAMP, or TEXT-STAMP for a stated text, := the
\                        number of the throw that carries it;
\   a catch lands        kept count := THROWS, or -1, which no stamp holds,
\                        when it answered 0; kept code := its code;
\   a throw on           each stamp equal to the kept count := THROWS + 1,
\                        the throw it begins; with a kept count of -1 (a
\                        caught 0) the site's `throw` keeps the place, else,
\                        unless PLACE-STAMP is then THROWS + 1,
\                        PLACE-STAMP := THROWS + 1 and its place := none, as
\                        the place it went on from is lost;
\   `finally` holds      in the kernel, at its body's throw landing, when
\                        TEXT-STAMP is THROWS and the stated code is the
\                        landing's: the frame keeps the text cells, the
\                        FAULT- cells with them, and the hold depth :=
\                        depth + 1;
\   `finally` goes on    in the kernel, a frame that holds puts the text
\                        and FAULT- cells back, TEXT-STAMP := the kept
\                        count, and the hold depth := depth - 1; then each
\                        stamp equal to the kept count := THROWS + 1; a
\                        PLACE-STAMP it does not move stays behind THROWS,
\                        which reads as none;
\   a hop call lands     with the code d that left the call, its count
\                        THROWS: when d is the kept code, each stamp equal
\                        to the kept count := THROWS + 1 and a PLACE-STAMP
\                        of THROWS := 0, the callee's own `throw` being no
\                        place of d's; each stamp equal
\                        to the landing's count := THROWS + 1; the place
\                        as a throw on's; d is thrown on.
\ A throw on and a landing each call REJECTION's private word for it, then
\ their own `throw`, so the throw's place stays the site. Nothing a landing
\ runs before that call begins a throw, so no slot keeps the landing's count.
\ A reader reads a stamp only while it equals THROWS. So a cleanup's plain
\ throws, caught between, leave the record and the text carried, and a
\ rejection or text kept since stays. A text the cleanup states replaces the
\ text cells, and a fault in it the FAULT- cells too, which the holding
\ `finally` gives back. `c2-invoke` holds and gives back as `finally` does,
\ giving back before its finisher. arm64, x86-64 and Wasm agree, but that Wasm
\ delivers no fault as a throw and has no `c2-invoke`.
\ The checker files on a `throw` token the catch whose code it throws, and on a
\ hop call the catch whose code it pops: a call of a word that may throw, with
\ the caught cell among its inputs. A catch either names is a counted catch.
\ A `throw` or hop call in a quotation of a code its parent caught is a plain
\ one.

\ By token: on a counted catch and on each `throw` or hop call of its code, the
\ slot of the catch's count, else -1.
DYNAMIC-BUFFER COUNT-SLOT n

\ By token: on a counted catch a hop call names, the slot of the code it kept,
\ else -1.
DYNAMIC-BUFFER HOP-SLOT n

\ Whether token c is a token of the unit whose tokens start at lo.
: OWN-TOKEN? ( n n -- bool ) {: lo:n c:n :}
   lo begin dup UNIT-TOKEN? over c < and while NEXT-OWN repeat
   dup UNIT-TOKEN? swap c = and ;

\ Whether token k, which names a catch, is a hop call rather than a `throw`.
: HOP-TOKEN? ( n -- bool ) MAP-OPS  TOKEN-A0 @ THROW-REC @ <> ;

\ Whether token k is a hop call of the code of a catch its unit counts.
: HOP? ( n -- bool ) {: k:n :}
   k TOKEN-A1 @ 0<>  k COUNT-SLOT @ 0< 0= and  k HOP-TOKEN? and ;

\ The unit at lo keeps its counts and kept codes in its first frame slots,
\ which no local reuses: a code may leave its catch's block. The frame is made
\ at the start: these cells live across joins, which end a frame made in an
\ arm.
: KEEP-COUNTS ( n -- ) {: lo:n :}
   TOKENS @ COUNT-SLOT-RESERVE  TOKENS @ HOP-SLOT-RESERVE
   lo begin dup UNIT-TOKEN? while
      -1 over COUNT-SLOT !  -1 over HOP-SLOT !  NEXT-OWN
   repeat drop
   lo begin dup UNIT-TOKEN? while
      dup TOKEN-KIND @ {: kind:n :}
      dup TOKEN-A1 @ {: c:n :}
      kind K-NAME =  kind K-CALL =  or
      c 0<> and  if
         lo c OWN-TOKEN? if
            c COUNT-SLOT @ 0< if  L-N @ c COUNT-SLOT !  1 L-N +!  then
            c COUNT-SLOT @ over COUNT-SLOT !
            dup HOP-TOKEN?  c HOP-SLOT @ 0<  and if
               L-N @ c HOP-SLOT !  1 L-N +!
            then
         then
      then
      NEXT-OWN
   repeat drop
   L-N @ 0<> if L-N @ EMIT-SLOTS  true EMIT-FRAME then ;

\ Whether member token at adds its instance's number inline (MEMBER-INLINE?).
: MEMBER? ( n -- bool ) {: at:n :}
   at NDICT:MEMBER-OFFSET 0 >=
   at NDICT:MEMBER-SPAN drop 0 >=  or
   at NDICT:MEMBER-STRIDE 0 >=  or ;

\ How many operands operation code compares: `0=` `0<` one, `=` `<` `>` `<>`
\ `<=` `>=` two, any other operation none.
: COMPARED ( n -- n ) {: code:n :}
   code 14 = code 15 = or if 1 exit then
   code 7 >= code 9 <= and  code 16 >= code 18 <= and  or if 2 else 0 then ;

\ Whether the emitter lowers step op: the host walk records the steps a shadow
\ walk replays, and only `dbase@` is a step an emitter may lack.
: LOWERS? ( n -- bool ) {: op:n :}
   op 90 = if EMIT-DBASE? exit then
   true ;

\ Whether a mention of copy word rec lowers its steps, whether one binds or
\ calls and whether every path calls, read in place: GIVEN- steps stay.
: REPLAYS? ( ^n -- bool bool bool bool )
   NDICT:COPY-STEPS {: s:str :}
   true false false false 0 0 0   \ lowers, binds, calls, r, skips, joins, at
   \ r: every path so far calls; skips, joins: per open `if`, bit 0 innermost,
   \ its skip's r, its ended arms' r anded; CALL-COPY-MAX nests under 64 `if`s
   begin dup s STR:LEN < while
      s swap NDICT:STEP-NEXT nip
      {: lowers:bool binds:bool calls:bool r:bool skips:n joins:n op:n next:n :}
      skips 1 and 0<>  joins 1 and 0<>  {: skip:bool join:bool :}
      lowers op LOWERS? and
      binds op NDICT:STEP-BIND = or  calls op NDICT:STEP-CALL = or
      op NDICT:STEP-IF = if
         r  skips 1 lshift  r bool>n 1 and or  joins 1 lshift 1 or
      else op NDICT:STEP-ELSE = if
         skip  skips 1 or  joins -2 and  join r and bool>n 1 and  or
      else op NDICT:STEP-THEN = if
         r join and skip and  skips 1 rshift  joins 1 rshift
      else
         r op NDICT:STEP-CALL = or  skips joins
      then then then
      next
   repeat drop
   {: lowers:bool binds:bool calls:bool always:bool skips:n joins:n :}
   lowers 0= if false false calls always exit then
   true binds calls always ;

EXPORT CHECKER-TAPE:K-IS

\ Whether `/` or `mod` token k divides by the literal token just before it,
\ other than 0 and -1, which DIV2 lowers inline on every target.
: LIT-DIVISOR? ( n -- bool ) {: k:n :}
   k 0= if false exit then
   k 1- TOKEN-KIND @ K-INT <> if false exit then
   k 1- TOKEN-A0 @ {: v:n :}
   v 0 <>  v -1 <> and ;

\ For token k: whether it becomes a call (CALL-TOKEN, WORD-CALL), whether its
\ replay binds a local (PLACE-REPLAYED) and whether it calls on every path.
: TOKEN-USES ( n -- bool bool bool ) {: k:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-PRINTED-STRING =  kind K-IS = or if true false true exit then
   kind K-CONTROL = if  k TOKEN-A0 @ CF-RECURSE =  false over exit then
   kind K-NAME =  kind K-CALL = or 0= if false false false exit then
   k TOKEN-A0 @ {: r:n :}
   r 0< if false false false exit then
   r XREF-REC {: rec:^ :}
   kind K-NAME =  rec XREF-FLAGS DNAME-IMM and 0<>  and if false false false exit then
   r CAST-REC? if false false false exit then
   r OP-CODE {: code:n :}
   code 0<> if
      code 4 =  code 26 = or  k LIT-DIVISOR? 0= and
      code 71 =  EMIT-FMA? 0= and  or
      code 90 =  EMIT-DBASE? 0= and  or
      false over exit
   then
   rec XREF-FLAGS DKIND:MASK and {: dk:n :}
   dk DKIND:VAL =  dk DKIND:ADDR = or  k MEMBER? or  if false false false exit then
   rec NDICT:COPY? 0= if true false true exit then
   rec REPLAYS? {: replayed:bool binds:bool calls:bool always:bool :}
   replayed 0= if true false true exit then
   calls binds always ;

\ Whether token k becomes a call (TOKEN-USES): a wrong answer costs only speed,
\ at a loop head (THE LOOP HEADS) and for a home (THE HOMES), as a unit that
\ binds a home saves it whether it calls or not.
: CALLS? ( n -- bool ) TOKEN-USES 2drop ;

\ Whether a token of the unit after token j, before the first that becomes a
\ call, mentions data address v, or an open loop's head keeps v (THE LOOP
\ HEADS), where the target keeps addresses.
: ADDR-AGAIN? ( n n -- bool ) {: v:n j:n :}
   EMIT-KEEPS-ADDR? 0= if false exit then
   CS-N @ 0 ?do  i v ADDR-KEY KEEPS? if true unloop exit then  loop
   j NEXT-OWN begin dup UNIT-TOKEN? while
      dup CALLS? if drop false exit then
      dup v MENTIONS? if drop true exit then
      NEXT-OWN
   repeat drop false ;

\ Loop depth d after token t: an opener of a loop adds one, a closer takes one.
: LOOP-DEPTH ( n n -- n ) {: d:n t:n :}
   t TOKEN-KIND @ K-CONTROL <> if d exit then
   t TOKEN-A0 @ {: c:n :}
   c LOOP-OPENER? if d 1+ exit then
   c LOOP-CLOSER? if d 1- exit then
   d ;

\ The closer of the loop token j opens, or -1 when a token before it becomes a
\ call: the unit's tokens from j, up to the first call (THE LOOP HEADS).
: LEAF-CLOSER ( n -- n ) {: j:n :}
   1 j NEXT-OWN begin dup UNIT-TOKEN? while
      dup CALLS? if 2drop -1 exit then
      tuck LOOP-DEPTH
      dup 0= if drop exit then
      swap NEXT-OWN
   repeat 2drop -1 ;

\ ---- the homes ---------------------------------------------------------------
\ THE HOMES (t0-emit.f). A local's cells live in a run of homes rather than
\ slots when the local is read after a token that becomes a call (CALLS?), or
\ in a loop that calls, so no call makes it load again: CLOSE-GROUP gives the
\ free homes, in bind order, to the integer locals of the group CROSSING names
\ in one walk of the group's scope, and a homed local takes no slot; its key is
\ HOME-KEY0 plus its home. A home is free while no local in scope holds it
\ (HOME-USE, which a block's end restores as it does L-N) and no entry holds
\ it. It holds its cell from the bind, its one write, or from the frame's making
\ where the bind leaves the cell HELD (t0-emit.f), to its scope's end: an
\ entry that holds it shares it (COPIES?, WRITE-TARGET, ADD-OFF, TAKE-BASE,
\ DO-EXECUTE), a layout copies it out (SETTLE), RELEASE never frees it, and a
\ reading quotation's record copies it (MAKE-RECORD). A replay's integer local
\ read after one of its call steps takes a free home likewise, until the
\ replay's end, unless it borrows a caller's local's home (PLACE-REPLAYED).

\ Local seq's bit among the open group's locals, counted from G-FIRST; 0 outside
\ the group or past its 64th.
: GROUP-BIT ( n -- n ) G-FIRST @ - {: k:n :}
   k 0<  k BINDS @ G-FIRST @ - >= or  k 63 > or if 0 exit then
   1 k lshift ;

\ CROSSING's walk. X-D counts the structures and X-L the loops opened since the
\ bind; X-RIN holds the locals a loop still open read before any call, and
\ X-CROSS those a read or a loop's call crosses.
variable X-SEEN                      \ nonzero once a call passed
variable X-RIN
variable X-CROSS
variable X-D
variable X-L

\ The locals of mask r read: crossed after a call, which is all that matters
\ once one passed.
: CROSS-READ ( n -- ) {: r:n :}
   X-SEEN @ 0<> if  r X-CROSS @ or X-CROSS !  exit then
   X-L @ 0 > if r X-RIN @ or X-RIN ! then ;

: CROSS-CALL ( -- )
   1 X-SEEN !
   X-L @ 0 > if X-RIN @ X-CROSS @ or X-CROSS ! then ;

\ Control word c passed: false past the scope, which a closer of a structure
\ opened before the bind ends, or an `else` or `endof` of one.
: CROSS-CONTROL ( n -- bool ) {: c:n :}
   c CF-RECURSE = if  X-SEEN @ 0= if CROSS-CALL then  true exit then
   c LOOP-OPENER? if X-L @ 1+ X-L ! then
   c LOOP-CLOSER? if  X-L @ 1- dup X-L !  0= if 0 X-RIN ! then  then
   X-D @ {: d:n :}
   c CF-IF =  c CF-CASE = or  c CF-WHILE = or  c LOOP-OPENER? or if
      d 1+ X-D !  true exit
   then
   c CF-REPEAT = if  d 2 - dup X-D !  0 >= exit then
   c CF-THEN =  c CF-ENDCASE = or  c LOOP-CLOSER? or if  d 1- dup X-D !  0 >= exit then
   c CF-ELSE =  c CF-ENDOF = or  d 0= and 0= ;

\ The walk past token t: the next token of the unit, past a quotation whose
\ record reads at its `[:`, or -1 at the scope's or the unit's end.
: CROSS-STEP ( n -- n ) {: t:n :}
   t TOKEN-KIND @ {: kind:n :}
   kind K-LOCAL-REF = if  t TOKEN-A0 @ GROUP-BIT CROSS-READ  t 1+ exit then
   kind K-CONTROL = if
      t TOKEN-A0 @ {: c:n :}
      c CF-QUOT-OPEN = if
         t 1+ SPAN-END {: e:n :}
         0  e t 1+ ?do
            i TOKEN-KIND @ K-LOCAL-REF = if i TOKEN-A0 @ GROUP-BIT or then
         loop CROSS-READ
         e 1+ exit
      then
      c CF-QUOT-CLOSE = if -1 exit then
      c CROSS-CONTROL if t 1+ else -1 then exit
   then
   kind K-MATCH = if  X-D @ 1+ X-D !  t 1+ exit then
   kind K-MATCH-END = if  X-D @ 1- dup X-D !  0< if -1 else t 1+ then exit then
   X-SEEN @ 0= if  t CALLS? if CROSS-CALL then  then
   t 1+ ;

\ Of the locals of mask want in the group closed at token j, those read after a
\ token that becomes a call, or in a loop opened after j that calls, before
\ their scope ends: one walk from j, which stops once every one crossed.
: CROSSING ( n n -- n ) {: want:n j:n :}
   0 X-SEEN !  0 X-RIN !  0 X-CROSS !  0 X-D !  0 X-L !
   SPLIT @ j > if SPLIT @ else TOKENS @ then {: end:n :}
   j 1+ begin dup end < while
      CROSS-STEP {: t:n :}
      t 0<  X-CROSS @ want and want =  or if X-CROSS @ exit then
      t
   repeat drop X-CROSS @ ;

\ The homes no local in scope and no entry holds.
: FREE-HOMES ( -- n )
   HOME-MASK HOME-USE @ invert and
   VS-N @ 0 ?do  i REG? if 1 i VS-VAL @ lshift invert and then  loop ;

\ Whether a cell of local seq, from cell g of the open group, is not float.
: INT-CELL? ( n n -- bool ) {: seq:n g:n :}
   false  seq ORD @ 1- TOKEN-OFF @ LOCAL-CELLS 0 ?do
      g i + G-CLASS @ WF-FAM-R <> or
   loop ;

\ The open group's locals that may take a home, as GROUP-BIT names them.
: HOME-WANT ( -- n )
   0  BINDS @ G-FIRST @ ?do
      i  i L-SLOT @ L-N @ -  INT-CELL? if i GROUP-BIT or then
   loop ;

\ The lowest home h of mask m with h .. h+w-1 all in m, or -1.
: HOME-RUN ( n n -- n ) {: m:n w:n :}
   1 w lshift 1- {: run:n :}
   EMIT-IREGS w - 1+  POOL ?do
      run i lshift  dup m and = if i unloop exit then
   loop -1 ;

\ Local seq of the open group placed after slot s: in a run of the homes m
\ holds when x names it, else in slots from s. Its key and its cells' G-KEY,
\ the homes left and the next slot.
: PLACE-LOCAL ( n n n n -- n n ) {: m:n s:n x:n seq:n :}
   seq L-SLOT @ L-N @ - {: g:n :}
   seq ORD @ 1- TOKEN-OFF @ LOCAL-CELLS {: w:n :}
   seq GROUP-BIT x and 0<>  w 0 > and if m w HOME-RUN else -1 then {: h:n :}
   h 0< if s else h HOME-KEY0 + then {: key:n :}
   key seq L-SLOT !
   w 0 ?do  key i +  g i +  G-KEY !  loop
   h 0< if m  s w + exit then
   1 w lshift 1- h lshift {: run:n :}
   run HOME-USE @ or HOME-USE !
   m run invert and  s ;

\ The group's names come into scope only once their cells are bound, the
\ group's close being the token before the cursor. Its locals that cross a
\ call take free homes in bind order and no slot.
: CLOSE-GROUP ( -- )
   G-CELLS @ {: c:n :}
   L-N @ {: base:n :}
   c 0= if  base EMIT-SLOTS  exit then
   c G-KEY-RESERVE
   FREE-HOMES {: m:n :}
   m 0<> if HOME-WANT else 0 then {: want:n :}
   want 0<> if want  ORD @ 1- CROSSING  want and else 0 then {: x:n :}
   m base  BINDS @ G-FIRST @ ?do  x i PLACE-LOCAL  loop {: s:n :} drop
   s EMIT-SLOTS  c BIND-CELLS  s L-N !  0 G-CELLS ! ;

\ The address of this thread's throw count pushed.
: THROWS-AT ( -- ) PUSH-BASE  THROWS-CELL PUSH-CONST [: + ;] OP-ADD true ALU2 ;

\ After a counted catch's call: THROWS, or -1 when the code is 0, into slot s
\ and the code into slot cs unless cs is -1; CMP0 would hand an `if` the flag.
: KEEP-COUNT ( n n -- ) {: s:n cs:n :}
   cs 0< 0= if  DUP1  TOP MAT cs EMIT-SLOT-STORE  TOP REMOVE  then
   THROWS-AT  CELL-W false FETCH
   OVER1  TOP MAT  TOP REMOVE  0 CC-EQ PUSH-FLAG-LIT
   [: or ;] OP-OR true ALU2
   TOP MAT s EMIT-SLOT-STORE  TOP REMOVE ;

: PUSH-SLOT ( n -- ) {: s:n :}
   ROOM false ALLOC {: v:vreg :}  v s EMIT-SLOT-LOAD  v PUSH-REG ;

\ A call of REJECTION's private word w, which moves the stamps; a throw on
\ compiled before src/core/rejection.f defines w stops the build here.
: STAMPS-CALL ( str n -- ) {: w:str loc:n :}
   s" REJECTION" XREF-PRIVATE-WL {: wid:n :}
   wid 0<> if w wid CHECKER-RESOLVE:WL-PROBE else NULLABLE:NONE then MATCH nullable
      none OF
         s" T0: a throw on is compiled before src/core/rejection.f defines the word that moves its stamps"
         EXIT-STATUS:INTERNAL die
      ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   SPILL-ALL  rec REC-START loc EMIT-CALL ;

\ Hop call token k of the word at to: its `catch`, then the header's landing for
\ a code d it threw; the landing never returns, so nothing under d is evened.
: HOP-CALL ( n n n -- ) {: to:n loc:n k:n :}
   k COUNT-SLOT @  k TOKEN-A1 @ HOP-SLOT @ {: s:n cs:n :}
   ROOM false ALLOC {: x:vreg :}  to x EMIT-ADDR-CODE  x PUSH-REG
   SPILL-ALL  CATCH-REC @ XREF-REC REC-START loc EMIT-CALL
   1 ENSURE  TOP MAT 0 EMIT-CMP-LIT  CC-NE PEND  DO-IF
      cs PUSH-SLOT  s PUSH-SLOT  s" HOP-LAND" loc STAMPS-CALL
      SPILL-ALL  THROW-REC @ XREF-REC REC-START loc EMIT-CALL  1 DEAD !
   DO-THEN
   DROP1 ;

\ ---- the throw path's depth ---------------------------------------------------
\ A throw leaves a catch's inputs under its code where its token states the
\ body's outputs; only a throw lands a nonzero code.

\ Out cells less in cells of the catch at token k, record r, as the checker
\ filed them; 0 for any other call.
: CATCH-SHIFT ( n n -- n ) {: r:n k:n :}
   r CATCH-REC @ <> if 0 exit then
   k CHECKER-OWNER:CALL-CELLS {: in:n out:n :}
   in 0<  out 0< or if k TOKEN$ NO-DEPTH then
   out in - ;

\ The call of the catch at offset loc, then on a throw d cells under the code
\ pushed as 0, or -d cut. Code follows the call, so it is never a tail call.
: EVEN-CALL ( n n n -- ) {: to:n loc:n d:n :}
   SPILL-ALL  to loc EMIT-CALL
   false ALLOC {: c:vreg :}
   c -1 EMIT-FILL
   c 0 EMIT-CMP-LIT  CC-NE EMIT-IF-CC,
   d 0 max 0 ?do  0 i 1- EMIT-SPILL-LIT  loop
   c d 1- EMIT-SPILL  d EMIT-DSP+
   EMIT-THEN,
   c RELEASE ;

: CELL1 ( ^u8 -- )
   {: a:^ :}
   a CELLS0 1 <> if E-T0-BUNDLE throw then ;

\ OP-CODE maps every inlined primitive to a case of INLINE, so an op code with
\ none is the engine's defect.
: NO-INLINE ( n -- )
   ERROR-TEXT:DIGITS$ {: d:str :}
   s" t0: INLINE has no case for operation code " {: m:str :}
   m STR:LEN d STR:LEN + STR-BUF-RESERVE
   m STR:DATA 0 STR-BUF m STR:LEN BYTE-COPY
   d STR:DATA m STR:LEN STR-BUF d STR:LEN BYTE-COPY
   0 STR-BUF m STR:LEN d STR:LEN + >str EXIT-STATUS:INTERNAL die ;

\ Operation code at a: false when it is not inlined after all (DIV2, FMA3,
\ PUSH-DBASE), so the name is a call.
: INLINE ( ^u8 n -- bool )
   {: a:^ code:n :}
   code CAST-OP? if true exit then
   code case
      1 of a CELL1 [: + ;] OP-ADD true ALU2 true endof
      2 of a CELL1 [: - ;] OP-SUB false ALU2 true endof
      3 of a CELL1 MUL2 true endof
      4 of a CELL1 [: / ;] [: EMIT-DIV-LIT ;] DIV2 endof
      5 of a DO-FETCH true endof
      6 of a DO-STORE true endof
      7 of a CELL1 [: = bool>n ;] CC-EQ CMP2 true endof
      8 of a CELL1 [: < bool>n ;] CC-LT CMP2 true endof
      9 of a CELL1 [: > bool>n ;] CC-GT CMP2 true endof
      10 of a CELL1 [: or ;] OP-OR true ALU2 true endof
      11 of a CELL1 1 PUSH-CONST [: + ;] OP-ADD true ALU2 true endof
      12 of a CELL1 1 PUSH-CONST [: - ;] OP-SUB false ALU2 true endof
      13 of a CELL1 BYTE-W false FETCH true endof
      14 of a CELL1 [: 0= bool>n ;] CC-EQ CMP0 true endof
      15 of a CELL1 [: 0< bool>n ;] CC-LT CMP0 true endof
      16 of a CELL1 [: <> bool>n ;] CC-NE CMP2 true endof
      17 of a CELL1 [: <= bool>n ;] CC-LE CMP2 true endof
      18 of a CELL1 [: >= bool>n ;] CC-GE CMP2 true endof
      19 of [: DUP1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      20 of [: ROT1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      21 of [: NIP1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      22 of a 2 WIDTHS 2TOR true endof
      23 of a 2 WIDTHS 2RFROM true endof
      24 of a 2 WIDTHS 2RFETCH true endof
      25 of a CELL1 [: and ;] OP-AND true ALU2 true endof
      26 of a CELL1 [: mod ;] [: EMIT-MOD-LIT ;] DIV2 endof
      27 of a CELL1 [: xor ;] OP-XOR true ALU2 true endof
      28 of [: DROP1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      29 of [: SWAP1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      30 of [: OVER1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      31 of [: TUCK1 ;] a code SHUFFLE-SPEC SHUFFLE true endof
      32 of a code SHUFFLE-SPEC MOVE-OP true endof
      33 of a code SHUFFLE-SPEC MOVE-OP true endof
      34 of a code SHUFFLE-SPEC MOVE-OP true endof
      35 of a code SHUFFLE-SPEC MOVE-OP true endof
      36 of a code SHUFFLE-SPEC MOVE-OP true endof
      37 of a CELL1 CELLS-OP true endof
      38 of a CELL1 CELL PUSH-CONST [: + ;] OP-ADD true ALU2 true endof
      39 of a CELL1 [: negate ;] [: EMIT-NEG ;] UNARY true endof
      40 of a CELL1 [: invert ;] [: EMIT-NOT ;] UNARY true endof
      41 of a CELL1 [: lshift ;] SH-LEFT SHIFT2 true endof
      42 of a CELL1 [: rshift ;] SH-RIGHT SHIFT2 true endof
      43 of a CELL1 CELLS-OP [: + ;] OP-ADD true ALU2 true endof
      45 of DROP1 true endof          \ data keeps the base, as its body does
      46 of NIP1 true endof           \ len keeps the count, as its body does
      47 of a CELL1 BYTE-W STORE true endof
      53 of 0 PUSH-CONST true endof
      54 of a CELL1 2 >WIDTH false FETCH true endof
      55 of a CELL1 4 >WIDTH false FETCH true endof
      56 of a CELL1 2 >WIDTH STORE true endof
      57 of a CELL1 4 >WIDTH STORE true endof
      58 of PUSH-BASE true endof
      59 of a CELL1 construct fop add true FOP2 true endof
      60 of a CELL1 construct fop sub false FOP2 true endof
      61 of a CELL1 construct fop mul true FOP2 true endof
      62 of a CELL1 construct fop div false FOP2 true endof
      63 of a CELL1 construct fcc lt FCMP2 true endof
      64 of a CELL1 construct fcc gt FCMP2 true endof
      65 of a CELL1 construct fcc eq FCMP2 true endof
      66 of a CELL1 construct fcc le FCMP2 true endof
      67 of a CELL1 construct fcc ge FCMP2 true endof
      68 of a CELL1 construct fcc lt FCMP0 true endof
      69 of a CELL1 construct fcc eq FCMP0 true endof
      70 of a CELL1 construct fop sqrt FOP1 true endof
      71 of a CELL1 FMA3 endof
      72 of a CELL1 CELL-W true FETCH true endof
      73 of a CELL1 [: leading-zeros ;] [: EMIT-CLZ ;] UNARY true endof
      74 of a CELL1 [: trailing-zeros ;] [: EMIT-CTZ ;] UNARY true endof
      77 of a CELL1 [: EMIT-ATOMIC-FETCH ;] ATOMIC-LOAD true endof
      78 of a CELL1 [: EMIT-ATOMIC-STORE ;] ATOMIC-PUT true endof
      79 of a CELL1 [: EMIT-ATOMIC-FETCH32 ;] ATOMIC-LOAD true endof
      80 of a CELL1 [: EMIT-ATOMIC-STORE32 ;] ATOMIC-PUT true endof
      81 of a CELL1 FETCH-ADD2 true endof
      82 of a CELL1 CAS3 true endof
      83 of EMIT-FENCE true endof
      84 of a CELL1 [: EMIT-S>F ;] true CONVERT true endof
      85 of a CELL1 [: EMIT-F>S ;] false CONVERT true endof
      86 of a CELL1 TUCK1 CELL-W false FETCH [: + ;] OP-ADD true ALU2 SWAP1 CELL-W STORE
         true endof
      87 of a CELL1 [: 0<> bool>n ;] CC-NE CMP0 true endof
      88 of a CELL1 [: max ;] CC-GE MINMAX2 true endof
      89 of a CELL1 [: min ;] CC-LE MINMAX2 true endof
      90 of PUSH-DBASE endof
      91 of a CELL1 DUP1 [: negate ;] [: EMIT-NEG ;] UNARY [: max ;] CC-GE MINMAX2
         true endof
      92 of a CELL1 construct fop neg FOP1 true endof
      93 of a CELL1 construct fop abs FOP1 true endof
      94 of a CELL1 [: EMIT-WIDEN ;] true CONVERT true endof
      95 of a CELL1 [: EMIT-NARROW ;] false CONVERT true endof
      NO-INLINE
   endcase ;

\ ---- copy words --------------------------------------------------------------
\ COPY WORDS. A defined copy word's body is at most COPY-MAX steps, or
\ CALL-COPY-MAX when one is a plain call (STEP-CALL): an integer, real or
\ character literal, a `constant`'s value, a data word's address, a pushed
\ string literal's address and, but for `c"`, its length, an operation INLINE
\ lowers with no call over one-cell operands, a `{: ... :}` group of one-cell
\ locals (STEP-BIND) and a read of one (STEP-LOCAL), a plain call, an `if`,
\ `else` or `then` (THE EXITS), a niche family's MATCH over one cell as the
\ `if` it lowers to (MATCH-STEP), and the steps of a copy word it mentions; a
\ cast adds none.
\ A `@` of a cell, or a group binding a local, whose type is one of the word's
\ outputs is preceded by a STEP-OPEN that each mention settles: its binding of
\ that output makes the `@` a float or an integer load and the local a float or
\ an integer bind, or names the mentioning word's own output (SETTLE-OPEN). An
\ offset, index, element or movable child's fixed body publishes its steps, up
\ to five. A mention lowers the steps in the caller's registers instead of a
\ call (REPLAY); one with a `dbase@` step stays a call under an emitter without
\ it (LOWERS?). The publisher places the steps after the word's code (CODED$);
\ their byte count is one byte, so a word whose steps take more than 255 bytes
\ (STEPS-FIT?) stays a call. COPY-MAX and CALL-COPY-MAX bound the code every
\ mention copies.
\
\ The locals a copy word binds are numbered from 0 in bind order across its
\ steps, a mentioned copy word's after the mentioning word's binds so far. A
\ replay binds them into fresh frame slots of the caller above its locals in
\ scope, into free homes or nowhere (PLACE-REPLAYED), and frees them at its end.
\
\ The recorder reads the definition's tokens as the walk lowers them and is
\ RECORDING, CALLING or LOST. Its inputs: a literal (LIT+), a data address
\ (ADDR-STEP+), a string literal (DO-STRING), an operation (OP+), a
\ `{: ... :}` group's bind (BIND-STEP), a local's read (LOCAL-STEP), a plain
\ call (CALL-STEP+), an `if`, `else` or `then` or a niche MATCH's `endof`
\ (CONTROL-STEP), or such a MATCH's `of` or `;MATCH` (MATCH-STEP) adds steps,
\ a replayed mention (REPLAY) adds its steps, and a call step moves RECORDING
\ to CALLING; a one-cell local's name (DECL-STEP), an `exit` THE EXITS admits,
\ a cast of any width (CAST-OP?), a `CAST:` word, a keyword's operand and a
\ niche MATCH's family and variant add none, and any other token, a `."`, a
\ wide operand or local, a group of more than 62 locals, an operation of
\ UNSTEPPED? or a step past COPY-MAX, or past CALL-COPY-MAX when CALLING,
\ (LOSE) goes to LOST, which no input leaves.
\ A walk starts RECORDING, a `does>` definer's and a `define-word` product's
\ LOST. PUBLISH-IT reads the state once, at `;`.
\
\ THE EXITS. A step holds no branch target: a branch step lowers in the caller
\ as its keyword does (DO-IF, DO-ELSE, DO-THEN), to the caller's own labels.
\ An `exit` last in the first arm of an outermost `if` is a branch to the
\ copy's end: it makes the rest of the body that `if`'s second arm, so
\ `if A exit then B` records as `if A else B then` and `if A exit else B
\ then C` as `if A else B C then`, the moved `then` added at the body's end
\ (RECORD-END). Any other `exit` goes to LOST, so a body that ends `exit ;`
\ stays a call: a breakpoint traps only a call, and a stripped link drops
\ only a call of a note. GUARD is the outermost `if`'s state:
\   ARM-FIRST   no `if` open, or in the outermost one's first arm
\   ARM-SECOND  in its second arm
\   ARM-EXITED  its first arm ended in `exit`; its `else` or `then` is next
\   ARM-REST    in its second arm after ARM-EXITED; its `then` moved to the end
\ An `exit` in the outermost `if`'s first arm, outside any inner `if`, goes
\ ARM-FIRST to ARM-EXITED. The outermost `if`'s `else` goes ARM-FIRST to
\ ARM-SECOND and ARM-EXITED to ARM-REST; its `then` goes back to ARM-FIRST, an
\ `else` step from ARM-EXITED and none from ARM-REST, each moving a `then`. A
\ step in ARM-EXITED, code after the `exit`, goes to LOST.
32 constant COPY-MAX
20 constant CALL-COPY-MAX
0 constant LOST
1 constant RECORDING
2 constant CALLING
0 constant ARM-FIRST
1 constant ARM-SECOND
2 constant ARM-EXITED
3 constant ARM-REST
variable RECORDER
variable GUARD
variable IF-DEPTH                    \ the `if`s open in the body recorded
variable MOVED                       \ the `then`s moved to the body's end
variable STEPS-N                     \ the steps recorded
variable FUSED                       \ of them, the compares a literal counts for
DYNAMIC-BUFFER STEP-OP n
DYNAMIC-BUFFER STEP-VAL n            \ a literal's or address's value
variable STEP-LOCALS                 \ the locals the steps bind so far
DYNAMIC-BUFFER LOCAL-NUM n           \ by the walk's bind sequence: the steps' number
10 constant LEB-MOST                 \ the bytes of the longest signed LEB128
DYNAMIC-BUFFER CODED u8              \ the steps as the publisher takes them

: RECORD-START ( -- )
   0 STEPS-N !  0 FUSED !  0 STEP-LOCALS !
   ARM-FIRST GUARD !  0 IF-DEPTH !  0 MOVED !
   NDEFINITION:M-DOES @ 0<>  data-base EFFECT-CELL + @ 0<>  or
   if LOST else RECORDING then RECORDER ! ;

: LOSE ( -- ) LOST RECORDER ! ;

: ADD-STEP ( n n -- ) {: op:n v:n :}
   STEPS-N @ {: k:n :}
   k 1+ STEP-OP-RESERVE  k 1+ STEP-VAL-RESERVE
   op k STEP-OP !  v k STEP-VAL !
   k 1+ STEPS-N ! ;

: STEP+ ( n n -- ) {: op:n v:n :}
   RECORDER @ LOST = if exit then
   GUARD @ ARM-EXITED = if LOSE exit then
   op NDICT:STEP-CALL = if CALLING RECORDER ! then
   STEPS-N @ FUSED @ -  RECORDER @ CALLING = if CALL-COPY-MAX else COPY-MAX then  >= if LOSE exit then
   op v ADD-STEP ;

\ An `exit` (THE EXITS).
: EXIT-STEP ( -- )
   IF-DEPTH @ 1 =  GUARD @ ARM-FIRST = and if ARM-EXITED GUARD ! exit then
   LOSE ;

\ The outermost `if`'s `else`.
: OUTER-ELSE ( -- )
   GUARD @ ARM-EXITED = {: cut:bool :}
   ARM-FIRST GUARD !  NDICT:STEP-ELSE 0 STEP+
   cut if ARM-REST else ARM-SECOND then GUARD ! ;

\ The outermost `if`'s `then`.
: OUTER-THEN ( -- )
   GUARD @ {: g:n :}
   ARM-FIRST GUARD !
   g ARM-EXITED = if  NDICT:STEP-ELSE 0 STEP+  1 MOVED +!  exit then
   g ARM-REST = if  1 MOVED +!  exit then
   NDICT:STEP-THEN 0 STEP+ ;

: IF-STEP ( -- ) NDICT:STEP-IF 0 STEP+  1 IF-DEPTH +! ;

: ELSE-STEP ( -- )
   IF-DEPTH @ 1 = if OUTER-ELSE else NDICT:STEP-ELSE 0 STEP+ then ;

: THEN-STEP ( -- )
   -1 IF-DEPTH +!
   IF-DEPTH @ 0= if OUTER-THEN else NDICT:STEP-THEN 0 STEP+ then ;

\ A K-CONTROL token of code c: an `if`, `else`, `then` or `exit` as THE EXITS
\ records it, and an `endof`, which only a niche MATCH leaves RECORDING, as
\ its arm's end (ARM-ENDOF); any other keyword goes to LOST.
: CONTROL-STEP ( n -- ) {: c:n :}
   RECORDER @ LOST = if exit then
   c CF-IF = if IF-STEP exit then
   c CF-ELSE = if ELSE-STEP exit then
   c CF-THEN = if THEN-STEP exit then
   c CF-EXIT = if EXIT-STEP exit then
   c CF-ENDOF = if  CS-TOP-KIND CS-IF = if ELSE-STEP then  exit  then
   LOSE ;

\ Token k of event e before the walk lowers it: a niche MATCH on one cell
\ records NICHE-OF's test as `dup` `0=` (tag 0) or `dup` `0<>`, then `if`,
\ a cell ARM-OF drops as `drop`, and `;MATCH` as `then`.
: MATCH-STEP ( n n -- ) {: e:n k:n :}
   RECORDER @ LOST = if exit then
   e K-MATCH = if
      k TOKEN-A0 @ {: fam:n :}
      fam 0< if LOSE exit then
      fam TFAM-NICHE?  k NDICT:MATCH-CELLS 1 =  and 0= if LOSE then exit
   then
   e K-MATCH-OF = if
      k LAST-ARM? 0= if
         19 0 STEP+
         k 1- TOKEN-A0 @ 0= if 14 else 87 then 0 STEP+
         IF-STEP
      then
      k NDICT:MATCH-CELLS 1 = if 28 0 STEP+ then exit
   then
   e K-MATCH-END = if THEN-STEP exit then
   e K-MATCH-ARM <> if LOSE then ;

\ The body's end: the moved `then`s.
: RECORD-END ( -- ) MOVED @ 0 ?do NDICT:STEP-THEN 0 STEP+ loop ;

: LIT+ ( n -- ) NDICT:STEP-LIT swap STEP+ ;

: ADDR-STEP+ ( n -- ) NDICT:STEP-ADDR swap STEP+ ;

\ Whether the last k steps are literals.
: LITS? ( n -- bool ) {: k:n :}
   STEPS-N @ k < if false exit then
   true  STEPS-N @ dup k - ?do i STEP-OP @ NDICT:STEP-LIT = and loop ;

\ Before the step of a compare of two cells: right after a literal step, it
\ goes uncounted, the two one step as `0=` is, and `0 =` lowers as `0=` does
\ (CMP2, CMP0).
: FUSE ( -- ) 1 LITS? if 1 FUSED +! then ;

\ `/`, whose divisor a narrower emitter's replay may evict, `mod` and `fma`, which may
\ lower to a call, and `2>r` `2r>` `2r@`, which use the return stack: the steps
\ reach every target's image, where a word holding one would change.
: UNSTEPPED? ( n -- bool ) {: code:n :}
   code 4 =  code 26 = or  code 71 = or  code 22 >= code 24 <= and or ;

\ Whether the checker measured another operand than one cell at the token.
: WIDE-TOKEN? ( n -- bool ) {: at:n :}
   MEASURES @ 0 ?do
      i MEASURE-AT @ at =  i MEASURE-CELLS @ 1 <>  and if true unloop exit then
   loop
   false ;

\ The step of the `@` at text offset at: 72 for a float cell, else 5, behind a
\ STEP-OPEN when the cell has the type of an output operand.
: FETCH-STEP+ ( n -- ) {: at:n :}
   at 0 OPERAND-FAM {: fam:n :}
   fam WF-FAM-R = if 72 0 STEP+ exit then
   fam WF-FAM-OPEN <= if
      NDICT:STEP-OPEN  WF-FAM-OPEN fam - 0 NDICT:OPEN-VALUE  STEP+
   then
   5 0 STEP+ ;

\ The step of a one-cell `@` (code 5) or `!` (6) moving bytes at offset 0:
\ INLINE's code of that width, -1 for none.
: WIDTH-CODE ( n n -- n ) {: code:n bytes:n :}
   code 5 = {: fetch:bool :}
   bytes 1 = if fetch if 13 else 47 then exit then
   bytes 2 = if fetch if 54 else 56 then exit then
   bytes 4 = if fetch if 55 else 57 then exit then
   bytes CELL = if code exit then
   -1 ;

\ The step of the one-cell `@` or `!` at text offset at, -1 when its place is
\ not at offset 0.
: PLACED-CODE ( n n -- n ) {: code:n at:n :}
   at 0 OPERAND-PLACES {: p:n :}
   p 0< if code exit then
   p PLACE-OFF @ 0<> if -1 exit then
   code p PLACE-BYTES @ WIDTH-CODE ;

\ Whether the one-cell `@` or `!` at text offset at moves a bool.
: PLACED-FLAG? ( n -- bool ) {: at:n :}
   at 0 OPERAND-PLACES {: p:n :}
   p 0< if false exit then
   p PLACE-FLAG @ ;

\ Operation code at text offset at, just lowered: a comparison of literal steps
\ becomes their constant, a bool's `@` its byte's fetch then the flag step, and
\ a bool's `!` the flag step under its address before its byte's store.
: OP+ ( n n -- ) {: code:n at:n :}
   RECORDER @ LOST = if exit then
   code CAST-OP? if exit then
   code UNSTEPPED?  at WIDE-TOKEN?  or if LOSE exit then
   code COMPARED {: k:n :}
   k 0<> if k LITS? else false then if
      STEPS-N @ k - STEPS-N !  TOP VS-VAL @ LIT+ exit
   then
   code 5 = code 6 = or if code at PLACED-CODE else code then {: c:n :}
   c 0< if LOSE exit then
   c 5 = if at FETCH-STEP+ exit then
   code 6 =  at PLACED-FLAG? and if 29 0 STEP+ 87 0 STEP+ 29 0 STEP+ then
   k 2 = if FUSE then  c 0 STEP+
   code 5 =  at PLACED-FLAG? and if 87 0 STEP+ then ;

\ A K-LOCAL-DECL token of bind sequence seq at text offset at, after DECLARE: a
\ one-cell local takes the number after the steps' binds so far and its
\ group's names before it.
: DECL-STEP ( n n -- ) {: seq:n at:n :}
   RECORDER @ LOST = if exit then
   seq at LOCAL-CELLS 1 <> if LOSE exit then
   seq 1+ LOCAL-NUM-RESERVE
   STEP-LOCALS @ G-CELLS @ + 1-  seq LOCAL-NUM ! ;

\ A STEP-OPEN (q,i) for each name i of the open group's n whose class is
\ open at output operand q.
: OPEN-BINDS ( n -- )
   0 ?do
      WF-FAM-OPEN i G-CLASS @ - {: q:n :}
      q 0 >= if NDICT:STEP-OPEN  q i NDICT:OPEN-VALUE  STEP+ then
   loop ;

\ A K-LOCAL-CLOSE token, before CLOSE-GROUP: its group's names, one cell each.
\ A group of more than 62 stays a call: its value's mark bit would be the sign.
: BIND-STEP ( -- )
   G-CELLS @ {: n:n :}
   n 62 > if LOSE exit then
   n OPEN-BINDS
   0  n 0 ?do i G-CLASS @ WF-FAM-R = if 1 i lshift or then loop {: mask:n :}
   NDICT:STEP-BIND  n mask NDICT:BIND-VALUE  STEP+
   n STEP-LOCALS +! ;

\ A K-LOCAL-REF token of bind sequence seq.
: LOCAL-STEP ( n -- ) {: seq:n :}
   RECORDER @ LOST = if exit then
   NDICT:STEP-LOCAL  seq LOCAL-NUM @  STEP+ ;

: CODE-STEP ( n n -- n ) {: at:n k:n :}
   k STEP-OP @ {: op:n :}
   op >U8 at CODED c!
   op NDICT:STEP-ADDR = if  k STEP-VAL @  at 1+ CODED LE:U64!  at 9 + exit  then
   op NDICT:STEP-CALL = if  k STEP-VAL @  at 1+ CODED NDICT:CALL-BYTES!  at NDICT:CALL-STEP-BYTES + exit  then
   op NDICT:STEP-LEB? 0= if at 1+ exit then
   k STEP-VAL @  at 1+ CODED LEB-MOST SPAN:MAKE  WLEB:S64!  at 1+ + ;

\ The recorded steps coded into CODED from offset 1: their byte count.
: CODE-STEPS ( -- n )
   STEPS-N @  LEB-MOST 1+ NDICT:CALL-STEP-BYTES max  * 4 + CODED-RESERVE
   1  STEPS-N @ 0 ?do i CODE-STEP loop  1- ;

\ Whether the recorded steps' byte count fits the trailer's count byte.
: STEPS-FIT? ( -- bool ) CODE-STEPS 255 <= ;

\ The recorded steps' trailer.
: CODED$ ( -- str )
   CODE-STEPS {: u:n :}
   u >U8 0 CODED c!
   u 4 + -4 and {: size:n :}
   size u 1+ ?do 0 i CODED c! loop
   0 CODED size >str ;

\ Where a call of record rec, which enters at to, lands, and its register
\ shape, the in and out pass values, on any target: its body, unit 1, when
\ unit 0 is an entry unit.
: CALL-ENTRY ( ^n n -- n n n ) {: rec:^ to:n :}
   rec NDICT:UNITS-AT {: u:n :}
   u NDICT:UNIT-SHAPE {: in:n out:n :}
   in out or 0= if to 0 0 exit then
   u 0 NDICT:UNIT-START in out ;

\ Register shape in out cut to its top EMIT-PASS cells on each side.
: CUT-PASSED ( n n -- n n ) {: in:n out:n :}
   EMIT-PASS {: k:n :}
   in k NDICT:PASS-TOP  out k NDICT:PASS-TOP ;

\ Register shape in out as this emitter passes it; a copy word, as every call
\ asks. The count of in or out bounds both, so at most EMIT-PASS keeps both.
: PASSED ( n n -- n n )
   over over or NDICT:PASS-CELLS  EMIT-PASS <= if exit then
   CUT-PASSED ;

\ By the replay's local: K-REG with its cell's key in RL-VAL, a slot or a home,
\ BORROWED with the key of a cell an open loop's head keeps (KEPT-ENTRY) or of
\ the caller's local that held the cell when the replay began (SCOPE-KEY), or
\ the kind of the constant RL-VAL holds, which each read rebuilds.
DYNAMIC-BUFFER RL-KIND n
DYNAMIC-BUFFER RL-VAL n
variable RL-N                        \ the replay's locals bound so far
variable RL-BASE                     \ L-N when the replay began
variable RL-HOMES                    \ HOME-USE when the replay began
-1 constant BORROWED

\ A borrowed key's last read is not its owner's: its fact stays while the vreg holds
\ the cell HELD or an open loop's head keeps it, and the structures keep the key.
: LOWER-LOCAL ( n bool -- ) {: i:n again:bool :}
   i RL-KIND @ {: kind:n :}
   kind BORROWED = if
      i RL-VAL @ {: key:n :}
      ROOM  key KEY-CELL {: r:vreg :}
      again r HELD? or  key KEPT-CELL? or {: keep:bool :}
      r PUSH-REG  keep 0= if r CACHE-DROP then  exit
   then
   kind K-REG <> if  kind i RL-VAL @ PUSH-KIND  exit then
   ROOM  i RL-VAL @ KEY-CELL  i RL-VAL @  again PUSH-READ ;

\ Whether a step after step k reads the local or builds the address step k
\ does: a replay's branches only go forward, and its locals die at its end.
: GIVEN-AGAIN? ( n -- bool ) {: k:n :}
   GIVEN-N @ k 1+ ?do
      i GIVEN-OP @ k GIVEN-OP @ =  i GIVEN-VAL @ k GIVEN-VAL @ =  and if
         true unloop exit
      then
   loop
   false ;

\ Whether a given step is a call step.
: GIVEN-CALLS? ( -- bool )
   GIVEN-N @ 0 ?do i GIVEN-OP @ NDICT:STEP-CALL = if true unloop exit then loop
   false ;

\ Whether a mention of record r lowers its steps, then in GIVEN-OP and
\ GIVEN-VAL.
: REPLAYED? ( n -- bool )
   XREF-REC {: rec:^ :}
   rec NDICT:COPY? 0= if false exit then
   rec READ-STEPS
   GIVEN-N @ 0 ?do i GIVEN-OP @ LOWERS? 0= if false unloop exit then loop
   true ;

\ Whether a given step after step k reads replay local x, and whether one
\ after a call step does.
: READ-AFTER ( n n -- bool bool ) {: x:n k:n :}
   false false false                    \ read, read across a call, a call passed
   GIVEN-N @ k 1+ ?do
      {: read:bool cross:bool called:bool :}
      i GIVEN-OP @ {: op:n :}
      op NDICT:STEP-LOCAL =  i GIVEN-VAL @ x =  and {: hit:bool :}
      read hit or  cross hit called and or  called op NDICT:STEP-CALL = or
   loop drop ;

\ The key of entry e's cell where a local of the caller holds it: a slot below
\ the L-N the replay began with or a home in its HOME-USE then, the entry's
\ vreg being that home or holding its cell; else -1, as for an entry below 0.
\ The owner is read only after the replay.
: SCOPE-KEY ( n -- n ) {: e:n :}
   e 0< if -1 exit then
   e REG? 0=  e VS-OFF @ 0<>  or if -1 exit then
   e VS-VAL @ {: v:n :}
   1 v lshift RL-HOMES @ and 0<> if  v HOME-KEY0 +  exit then
   1 v lshift CACHED @ and 0= if -1 exit then
   v CACHE-KEY @ {: key:n :}
   key SLOT-KEY? if  key RL-BASE @ < if key else -1 then  exit then
   key HOME-KEY? if
      1 key HOME-AT lshift RL-HOMES @ and 0<> if key exit then
   then
   -1 ;

\ The key of the local's cell entry e's vreg holds whole where an open loop's
\ head keeps it (KEPT-CELL?), else NO-KEY, as for an entry below 0.
: KEPT-ENTRY ( n -- n ) {: e:n :}
   e 0< if NO-KEY exit then
   e REG? 0=  e VS-OFF @ 0<> or  if NO-KEY exit then
   e VS-VAL @ {: v:n :}
   1 v lshift CACHED @ and 0= if NO-KEY exit then
   v CACHE-KEY @ {: key:n :}
   key KEY-ADDR 0 >=  key LIMIT-KEY = or  if NO-KEY exit then
   key KEPT-CELL? if key else NO-KEY then ;

\ Cell j of the n-cell bind of given step k, with free homes m and slot s
\ next: its local's RL-KIND and RL-VAL and its G-KEY, then the homes and the
\ slot left. A constant, which each read rebuilds, and a local no later step
\ reads are DROPPED. A cell an open loop's head keeps (KEPT-ENTRY) is DROPPED
\ and BORROWED first, whatever the local's class and calls: its reads are no
\ last reads (LOWER-LOCAL), so the head's fact holds, which a slot the local
\ took would end. Any other cell a caller's local holds (SCOPE-KEY) is
\ DROPPED and BORROWED, unless it is in a slot and the local would take a home.
\ An integer local read after a call step takes a free home, as CLOSE-GROUP
\ gives one (THE HOMES); any other takes slot s.
: PLACE-REPLAYED ( n n n n n -- n n ) {: m:n s:n j:n n:n k:n :}
   RL-N @ j + {: x:n :}
   x 1+ RL-KIND-RESERVE  x 1+ RL-VAL-RESERVE
   VS-N @ n - j + {: e:n :}             \ the entry holding the cell, below 0 for none
   e 0 >= if e CONST? else false then if
      e VS-KIND @ x RL-KIND !  e VS-VAL @ x RL-VAL !  DROPPED j G-KEY !  m s exit
   then
   K-REG x RL-KIND !
   x k READ-AFTER {: read:bool cross:bool :}
   read 0= if  DROPPED j G-KEY !  m s exit  then
   e KEPT-ENTRY {: kept:n :}
   kept NO-KEY <> if  BORROWED x RL-KIND !  kept x RL-VAL !  DROPPED j G-KEY !  m s exit  then
   e SCOPE-KEY {: held:n :}
   held HOME-KEY? if  BORROWED x RL-KIND !  held x RL-VAL !  DROPPED j G-KEY !  m s exit  then
   cross  j G-CLASS @ WF-FAM-R <> and  if m 1 HOME-RUN else -1 then {: h:n :}
   h 0<  held 0 >=  and if
      BORROWED x RL-KIND !  held x RL-VAL !  DROPPED j G-KEY !  m s exit
   then
   h 0< if  s x RL-VAL !  s j G-KEY !  m s 1+ exit  then
   h HOME-KEY0 + {: key:n :}
   key x RL-VAL !  key j G-KEY !
   1 h lshift {: bit:n :}
   bit HOME-USE @ or HOME-USE !
   m bit invert and  s ;

\ The bind of given step k: n cells from the stack to the replay's next
\ locals, their slots taken from L-N, which then holds them.
: BIND-GROUP ( n n -- ) {: n:n k:n :}
   n G-KEY-RESERVE
   FREE-HOMES L-N @  n 0 ?do  i n k PLACE-REPLAYED  loop {: s:n :} drop
   s EMIT-SLOTS  n BIND-CELLS  s L-N !  n RL-N +! ;

\ Where a call of record rec, which enters at to, lands, and the cells it takes
\ and the results it gives back in registers under this emitter.
: ENTERED ( ^n n -- n n n ) CALL-ENTRY PASSED ;

\ ---- the frame ---------------------------------------------------------------
\ THE FRAME (src/habu/t0-emit.f). A use is a token that touches the frame: a
\ K-LOCAL-CLOSE, a replay that binds a local, or one that becomes a call
\ (TOKEN-USES) other than a tail branch.
\ Where the path has no frame, FRAME-FIRST makes it before a loop when a live
\ path reaches a back edge and a use lies on every such path: no turn then
\ makes it again after a back edge ended it, and no entry whose turns skip the
\ use pays for it. It makes it before an `if`, `case` or MATCH that a use
\ inside reaches the closer of when a use follows it before the arm around it
\ ends: else the arm and the use after would each make it, a join having ended
\ the arm's. Where a live path leaves the structure without a use, a use after
\ counts only at the structure's depth and on every path, a replay only where
\ every path through it calls; where none does, any use after counts. A path
\ past `exit`, `leave` or `again` is dead: one that leaves by `exit` without a
\ use still pays for a frame made before the opener. The walk
\ models only which paths reach a token: FW-REACH steps a stack of the
\ structures opened since the opener, FW-R holding FW-USED when a live path
\ reaches the token through a use and FW-BARE when one reaches it through
\ none; a join ors them, and a dead path, 0, takes no part. A wrong answer
\ costs speed, never a frame: a join ends the frame an arm made. Where a cell
\ is HELD (src/habu/t0-emit.f), it makes the frame before a loop, `case` or
\ MATCH, in the facts and state its branch leaves with, so no cell in scope at
\ their joins is HELD; an `if` leaves it HELD.
0 constant FW-IF                      \ alt: the skip, join: the arms' ends
1 constant FW-BEGIN
2 constant FW-DO                      \ alt: the exits
3 constant FW-WHILE                   \ alt: the exit
4 constant FW-CASE                    \ join: the arms' ends
5 constant FW-OF                      \ alt: the mismatch
1 constant FW-USED
2 constant FW-BARE
variable FW-N
DYNAMIC-BUFFER FW-KIND n
DYNAMIC-BUFFER FW-ALT n
DYNAMIC-BUFFER FW-JOIN n
variable FW-R
variable FW-BEFORE                   \ FW-R before the token stepped
variable FW-BACKS                    \ FW-R at the opener's own back edges, ored
variable FW-D                        \ USE-AFTER?'s depth

EXPORT CHECKER-TAPE:K-LOCAL-CLOSE

\ Whether copy word rec's last step is its only call step and one DO-CALL
\ makes a tail branch where nothing follows its mention.
: LAST-CALL-TAILS? ( ^n -- bool )
   NDICT:COPY-STEPS {: s:str :}
   0 -1 0 0                             \ the call steps, the last step's op and value, at
   begin dup s STR:LEN < while
      nip nip  s swap NDICT:STEP-NEXT {: calls:n op:n v:n next:n :}
      op NDICT:STEP-CALL = if calls 1+ else calls then  op v next
   repeat drop
   {: calls:n op:n v:n :}
   op NDICT:STEP-CALL <>  calls 1 <> or if false exit then
   v NDICT:CALL-SPLIT PASSED {: to:n in:n out:n :}
   to out true TAIL? ;

\ Whether name token t becomes a tail branch (DO-CALL), a replayed copy
\ word's by its last step.
: TAIL-TOKEN? ( n -- bool ) {: t:n :}
   t TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL = or 0= if false exit then
   t LAST? 0= if false exit then
   t TOKEN-A0 @ {: r:n :}
   r OP-CODE 0<>  r CATCH-REC @ = or  t HOP? or if false exit then
   r XREF-REC {: rec:^ :}
   rec NDICT:COPY? if
      rec REPLAYS? {: replayed:bool binds:bool calls:bool always:bool :}
      replayed calls and if  rec LAST-CALL-TAILS? exit  then
   then
   rec  rec REC-START  ENTERED {: to:n in:n out:n :}
   to EXEC-START @ = if false exit then
   to out true TAIL? ;

\ Whether token t is a use on some path and on every one, a replay that calls
\ on only some of its paths on some; a bind on every, as one may make the frame.
: USE? ( n -- bool bool ) {: t:n :}
   t TOKEN-KIND @ K-LOCAL-CLOSE = if true true exit then
   t TOKEN-USES {: call:bool binds:bool always:bool :}
   binds if true true exit then
   call 0= if false false exit then
   t TAIL-TOKEN? 0=  dup always and ;

: FW-PUSH ( n n -- ) {: kind:n alt:n :}
   FW-N @ {: k:n :}
   k 1+ FW-KIND-RESERVE  k 1+ FW-ALT-RESERVE  k 1+ FW-JOIN-RESERVE
   kind k FW-KIND !  alt k FW-ALT !  0 k FW-JOIN !
   k 1+ FW-N ! ;

\ The top's alt and join, popped; none when the stack is empty.
: FW-POP ( -- n n )
   FW-N @ 1- {: k:n :}
   k 0< if 0 0 exit then
   k FW-N !  k FW-ALT @  k FW-JOIN @ ;

: FW-KIND@ ( -- n ) FW-N @ 1- {: k:n :}  k 0< if -1 exit then  k FW-KIND @ ;

\ The top's arms reach its end as the path here does.
: FW-JOIN+ ( -- ) FW-N @ 1- {: k:n :}
   k 0< if exit then
   k FW-JOIN @ FW-R @ or k FW-JOIN ! ;

\ An arm ends: the next starts on the top's alt.
: FW-ARM ( -- ) FW-N @ 1- {: k:n :}
   k 0< if exit then
   FW-JOIN+  k FW-ALT @ FW-R !  0 k FW-ALT ! ;

\ A live back edge of the loop on top reaches the exits of its `while`s.
: FW-BACK ( -- )
   FW-R @ 0= if exit then
   FW-N @ 2 - begin dup 0 >= if dup FW-KIND @ FW-WHILE = else false then while
      dup FW-ALT @ FW-R @ or over FW-ALT !  1-
   repeat drop ;

: FW-LEAVE ( -- )
   FW-N @ 1- begin dup 0 >= if dup FW-KIND @ FW-DO <> else false then while 1- repeat
   dup 0 >= if  dup FW-ALT @ FW-R @ or swap FW-ALT !  else drop then
   0 FW-R ! ;

\ A MATCH's end: the last arm falls through, and no mismatch is left.
: FW-MATCH-END ( -- )
   FW-KIND@ FW-OF = if FW-POP 2drop FW-JOIN+ then
   FW-POP nip FW-R ! ;

\ An arm ends at the next arm, its mismatch's.
: FW-ENDOF ( -- )
   FW-POP drop {: alt:n :}
   FW-JOIN+  alt FW-R ! ;

\ A back edge of the opener's own loop, under which the stack holds only its
\ `while`s.
: FW-EDGE ( -- )
   FW-N @ 1- 0 ?do  i FW-KIND @ FW-WHILE <> if unloop exit then  loop
   FW-BACKS @ FW-R @ or FW-BACKS ! ;

: FW-CONTROL ( n -- ) {: c:n :}
   c CF-IF = if FW-IF FW-R @ FW-PUSH exit then
   c CF-ELSE = if FW-ARM exit then
   c CF-THEN = if FW-POP or FW-R @ or FW-R ! exit then
   c CF-BEGIN = if FW-BEGIN 0 FW-PUSH exit then
   c CF-DO = if FW-DO 0 FW-PUSH exit then
   c CF-?DO = if FW-DO FW-R @ FW-PUSH exit then
   c CF-WHILE = if  FW-POP 2drop  FW-WHILE FW-R @ FW-PUSH  FW-BEGIN 0 FW-PUSH  exit then
   c CF-UNTIL = if FW-EDGE FW-BACK FW-POP 2drop exit then
   c CF-AGAIN = if FW-EDGE FW-BACK FW-POP 2drop 0 FW-R ! exit then
   c CF-REPEAT = if FW-EDGE FW-BACK FW-POP 2drop FW-POP drop FW-R ! exit then
   c CF-LOOP =  c CF-+LOOP = or if FW-EDGE FW-POP drop FW-R @ or FW-R ! exit then
   c CF-LEAVE = if FW-LEAVE exit then
   c CF-EXIT = if 0 FW-R ! exit then
   c CF-CASE = if FW-CASE 0 FW-PUSH exit then
   c CF-OF = if FW-OF FW-R @ FW-PUSH exit then
   c CF-ENDOF = if FW-ENDOF exit then
   c CF-ENDCASE = if FW-POP nip FW-R @ or FW-R ! then ;

: FW-STEP ( n -- ) {: t:n :}
   t TOKEN-KIND @ {: kind:n :}
   kind K-CONTROL = if t TOKEN-A0 @ FW-CONTROL exit then
   kind K-MATCH = if FW-CASE 0 FW-PUSH exit then
   kind K-MATCH-OF = if FW-OF FW-R @ FW-PUSH exit then
   kind K-MATCH-END = if FW-MATCH-END then ;

\ From opener j, the token past the structure's closer and whether a use
\ inside reaches the closer, or past it; FW-BACKS filled.
: FW-REACH ( n -- n bool )
   0 FW-N !  FW-BARE FW-R !  0 FW-BACKS !
   begin dup UNIT-TOKEN? while
      dup USE? {: some:bool every:bool :}
      FW-R @ 0<>  some and if
         every if FW-USED else FW-R @ FW-USED or then FW-R !
      then
      FW-R @ FW-BEFORE !
      dup FW-STEP
      NEXT-OWN
      FW-N @ 0= if FW-BEFORE @ FW-R @ or FW-USED and 0<> exit then
   repeat FW-R @ FW-USED and 0<> ;

\ Whether a use lies from token t to the end of the arm t is in; with own, one
\ on every path at the arm's own depth, else one on some path at any depth.
: USE-AFTER? ( n bool -- bool ) {: own:bool :}
   0 FW-D !
   begin dup UNIT-TOKEN? while
      dup TOKEN-KIND @ K-CONTROL =  over TOKEN-A0 @ CF-ELSE = and  FW-D @ 0= and if
         drop false exit
      then
      dup USE?  own if nip FW-D @ 0= and else drop then  if drop true exit then
      dup FW-DEPTH FW-D +!
      FW-D @ 0< if drop false exit then
      NEXT-OWN
   repeat drop false ;

\ Before opener token j, the frame where its structure needs it first.
: FRAME-FIRST ( n -- ) {: j:n :}
   FRAME-MADE @ if exit then
   HELD 0<>  j TOKEN-KIND @ K-CONTROL =  j TOKEN-A0 @ CF-IF = and 0= and  if
      true EMIT-FRAME exit
   then
   j FW-REACH {: next:n hit:bool :}
   j TOKEN-KIND @ K-CONTROL =  j TOKEN-A0 @ LOOP-OPENER? and if
      FW-BACKS @ FW-USED <> if exit then
   else
      hit 0= if exit then
      next  FW-R @ FW-BARE and 0<>  USE-AFTER? 0= if exit then
   then
   true EMIT-FRAME ;

\ Whether given step k is a use (USE?): a bind, or a call other than a last
\ one the mention's tail branch makes.
: STEP-USE? ( n -- bool ) {: k:n :}
   k GIVEN-OP @ {: op:n :}
   op NDICT:STEP-BIND = if true exit then
   op NDICT:STEP-CALL <> if false exit then
   k 1+ GIVEN-N @ < if true exit then
   ORD @ 1- TAIL-TOKEN? 0= ;

\ Given step k's change to the depth of the replayed `if`s open.
: STEP-DEPTH ( n -- n ) GIVEN-OP @ {: op:n :}
   op NDICT:STEP-IF = if 1 exit then
   op NDICT:STEP-THEN = if -1 exit then
   0 ;

\ From replayed `if` step k, the step past its `then` and whether a use step
\ inside reaches it, FW-R left as FW-REACH leaves it.
: STEP-REACH ( n -- n bool )
   0 FW-N !  FW-BARE FW-R !
   begin dup GIVEN-N @ < while
      dup STEP-USE?  FW-R @ 0<>  and if FW-USED FW-R ! then
      FW-R @ FW-BEFORE !
      dup GIVEN-OP @ {: op:n :}
      op NDICT:STEP-IF = if CF-IF FW-CONTROL then
      op NDICT:STEP-ELSE = if CF-ELSE FW-CONTROL then
      op NDICT:STEP-THEN = if CF-THEN FW-CONTROL then
      1+
      FW-N @ 0= if FW-BEFORE @ FW-R @ or FW-USED and 0<> exit then
   repeat FW-R @ FW-USED and 0<> ;

\ Whether a use lies from given step k to its arm's end, past the steps in the
\ mention's own (USE-AFTER?); with own, one at the arm's own depth.
: STEP-AFTER? ( n bool -- bool ) {: own:bool :}
   0 FW-D !
   begin dup GIVEN-N @ < while
      dup GIVEN-OP @ NDICT:STEP-ELSE =  FW-D @ 0= and if drop false exit then
      dup STEP-USE?  own 0=  FW-D @ 0= or  and if drop true exit then
      dup STEP-DEPTH FW-D +!
      FW-D @ 0< if drop false exit then
      1+
   repeat drop
   ORD @ 1- NEXT-OWN own USE-AFTER? ;

\ Before replayed `if` step k, the frame where FRAME-FIRST makes it before an
\ `if` token, the steps standing for the tokens up to the mention's end.
: STEP-FIRST ( n -- ) {: k:n :}
   FRAME-MADE @ if exit then
   k STEP-REACH {: next:n hit:bool :}
   hit 0= if exit then
   next  FW-R @ FW-BARE and 0<>  STEP-AFTER? 0= if exit then
   true EMIT-FRAME ;

\ Given step k of a mention at text offset loc.
: LOWER-STEP ( n n -- ) {: k:n loc:n :}
   GIVEN-N @ 1- k - STEPS-LEFT !
   k 1+ GIVEN-N @ < if k 1+ GIVEN-OP @ NDICT:STEP-IF = else false then IF-NEXT !
   k GIVEN-OP @ {: op:n :}
   op NDICT:STEP-IF = if  k STEP-FIRST  DO-IF exit  then
   op NDICT:STEP-ELSE = if DO-ELSE exit then
   op NDICT:STEP-THEN = if DO-THEN exit then
   op NDICT:STEP-LIT = if k GIVEN-VAL @ PUSH-CONST exit then
   op NDICT:STEP-CALL = if
      k GIVEN-VAL @ NDICT:CALL-SPLIT PASSED loc DO-CALL exit
   then
   op NDICT:STEP-ADDR = if
      k GIVEN-VAL @ {: v:n :}
      v  v ORD @ 1- ADDR-AGAIN?  EMIT-KEEPS-ADDR? k GIVEN-AGAIN? and  or  PUSH-ADDR exit
   then
   op NDICT:STEP-BIND = if
      \ No caller group is open: CLOSE-GROUP emptied it, so G-CLASS is free.
      k GIVEN-VAL @ NDICT:BIND-SPLIT {: n:n mask:n :}
      n G-CLASS-RESERVE
      n 0 ?do
         mask i rshift 1 and 0<> if WF-FAM-R else 0 then  i G-CLASS !
      loop
      n k BIND-GROUP exit
   then
   op NDICT:STEP-LOCAL = if
      k GIVEN-VAL @  k GIVEN-AGAIN?  LOWER-LOCAL exit
   then
   op NDICT:STEP-OPEN = if exit then
   TXT$ op INLINE drop ;

\ A replayed step added to the recording, its locals numbered from off.
: RE-STEP ( n n n -- ) {: op:n v:n off:n :}
   op NDICT:STEP-LOCAL = if op v off + STEP+ exit then
   op NDICT:STEP-BIND = if v NDICT:BIND-SPLIT drop STEP-LOCALS +! then
   op COMPARED 2 = if FUSE then  op v STEP+ ;

\ The given steps lowered for the mention at text offset at.
: REPLAY ( n -- ) {: at:n :}
   at SETTLE-OPEN
   L-N @  HOME-USE @ {: base:n homes:n :}
   0 RL-N !  base RL-BASE !  homes RL-HOMES !
   GIVEN-N @ 0 ?do i at LOWER-STEP loop
   -1 STEPS-LEFT !
   base L-N !  homes HOME-USE !  HELD-SCOPE
   STEP-LOCALS @ {: off:n :}
   GIVEN-N @ 0 ?do i GIVEN-OP @ i GIVEN-VAL @ off RE-STEP loop ;

\ A K-CONTROL token at a: code is the marker's place in the checker's list
\ (src/core/checker.f CF-CODE, then RS-KEYWORD's `>r` `r>` `r@`). The `;]`
\ ends its unit before it is compiled (BODY), and a stray `;MATCH` (9) never
\ certifies.
: DO-CONTROL ( ^u8 n -- ) {: a:^ code:n :}
   code case
      CF-QUOT-OPEN of DO-QUOT endof
      CF-IF of ORD @ 1- FRAME-FIRST  DO-IF endof
      CF-ELSE of DO-ELSE endof
      CF-THEN of DO-THEN endof
      CF-CASE of ORD @ 1- FRAME-FIRST  DO-CASE endof
      CF-OF of DO-OF endof
      CF-ENDOF of ARM-ENDOF endof       \ a case's `endof` or a MATCH's
      CF-ENDCASE of DO-ENDCASE endof
      CF-BEGIN of ORD @ 1- FRAME-FIRST  ORD @ 1- LEAF-CLOSER DO-BEGIN endof
      CF-UNTIL of DO-UNTIL endof
      CF-AGAIN of DO-AGAIN endof
      CF-WHILE of DO-WHILE endof
      CF-REPEAT of DO-REPEAT endof
      CF-DO of ORD @ 1- FRAME-FIRST  ORD @ 1- LEAF-CLOSER DO-DO endof
      CF-?DO of ORD @ 1- FRAME-FIRST  ORD @ 1- LEAF-CLOSER DO-?DO endof
      CF-LOOP of DO-LOOP endof
      CF-+LOOP of DO-+LOOP endof
      CF-I of [: EMIT-LOOP-I ;] 1 DO-INDEX endof
      CF-J of [: EMIT-LOOP-J ;] 2 DO-INDEX endof
      CF-EXIT of DO-EXIT endof
      CF-LEAVE of DO-LEAVE endof
      CF-UNLOOP of DO-UNLOOP endof
      CF-RECURSE of DO-RECURSE endof
      CF-TOR of a CELLS0 TOR-CELLS endof
      CF-RFROM of a CELLS0 RFROM-CELLS endof
      CF-RFETCH of a CELLS0 RFETCH-CELLS endof
      CONTROL-FAULT
   endcase ;

EXPORT CHECK:LOCW-HW-N@
EXPORT CHECK:LOCW-HW@
EXPORT CHECK:LOCW-CLASS@
EXPORT CHECK:NAME-IMM-READS
EXPORT CHECK:WF-FACT@
EXPORT CHECK:WF-FAM@
EXPORT CHECK:WF-PLACE@
EXPORT CHECK:WF-N@
\ ---- one token ---------------------------------------------------------------
\ THE EVENTS. A token is what the checker filed it as (CHECKER-TAPE's kinds). A
\ name inlines when its bound record is an operation (THE INLINED OPERATIONS).
\ A word whose definer fixed a value pushes it, and a generic member call the
\ checker gave its instance's number adds that number (WORD-CALL). Anything
\ else is E-T0-UNSUPPORTED; no tape T0 compiles holds a token no path reaches
\ (K-UNREACHED), which the checker refuses. A name compiled code cannot reach is
\ rejected as undefined, even in an unchecked body whose scan did not reject it.
\
\ T0 passes over an immediate the body admits and rejects any other.
: IMM-TOKEN ( str -- ) {: s:str :}
   s NAME-IMM-READS 0 >= if exit then
   s UNMODELED ;

\ A generic member call at token AT whose receiver's instance the checker knew
\ adds that instance's number inline, as FIXED-BODY adds the declared one.
: MEMBER-INLINE? ( n -- bool ) {: at:n :}
   at NDICT:MEMBER-OFFSET {: off:n :}
   off 0 >= if
      off LIT+  off PUSH-CONST  [: + ;] OP-ADD true ALU2  1 0 STEP+  true exit
   then
   at NDICT:MEMBER-SPAN {: boff:n extent:n :}
   boff 0 >= if
      boff LIT+  boff PUSH-CONST  [: + ;] OP-ADD true ALU2  1 0 STEP+
      extent LIT+  extent PUSH-CONST  true exit
   then
   at NDICT:MEMBER-STRIDE {: stride:n :}
   stride 0 >= if
      stride LIT+  stride PUSH-CONST  MUL2  3 0 STEP+
      [: + ;] OP-ADD true ALU2  1 0 STEP+  true exit
   then
   false ;

\ The call of token at, entering at to with register shape in out (pass values), adds its step when plain: no count slot,
\ not `execute`, a callee in the code region (as TAIL? tests: never `throw` or a kernel primitive); else LOST.
: CALL-STEP+ ( n n n n -- ) {: to:n in:n out:n at:n :}
   at COUNT-SLOT @ 0<  to EXEC-START @ <> and  to NPUB:IN-REGION? and if
      NDICT:STEP-CALL  to in out NDICT:CALL-VALUE  STEP+ exit
   then
   LOSE ;

\ A fixed word is its stamped value and a cast compiles nothing; r files a DATA
\ address so publication relocates it. The literals a call takes on top of its
\ inputs go under a copy word's steps as they go under a call.
: WORD-CALL ( n n n n -- )
   {: to:n kind:n r:n loc:n :}
   r CAST-REC? if exit then
   kind DKIND:VAL = if
      to COMP-BODY:VALUE NDICT:BOUND-VALUE dup LIT+ PUSH-CONST exit
   then
   kind DKIND:ADDR = if
      to COMP-BODY:ADDRESS NDICT:BOUND-VALUE  dup ADDR-STEP+  dup ORD @ 1- ADDR-AGAIN?  PUSH-ADDR exit
   then
   ORD @ 1- {: at:n :}
   at MEMBER-INLINE? if exit then
   at NDICT:CALL-EXTRAS {: extras:n :}
   extras 0 ?do  at i NDICT:CALL-EXTRA PUSH-CONST  loop
   extras 0<> if LOSE then
   at HOP? r XREF-REC NDICT:TICK-REJECTED? 0= and {: hop:bool :}
   r REPLAYED? if
      \ A hop call of a copy word holding a call stays one: the call may throw the code on.
      hop GIVEN-CALLS? and 0= if  loc REPLAY exit then
   then
   hop if LOSE to loc at HOP-CALL exit then
   r XREF-REC to CALL-ENTRY {: entry:n in:n out:n :}
   entry in out at CALL-STEP+
   entry in out PASSED loc DO-CALL ;

: CALL-TOKEN ( str n n -- )
   {: tok:str r:n loc:n :}
   r XREF-REC {: rec:^ :}
   rec REC-START {: to:n :}
   r OP-CODE {: code:n :}
   code 0<> if tok STR:DATA code INLINE if code loc OP+ exit then then
   rec XREF-FLAGS {: flags:n :}
   to 0= if tok NO-CODE then
   ORD @ 1- {: k:n :}
   k COUNT-SLOT @ {: s:n :}
   k TOKEN-A1 @ 0<>  s 0< 0= and  k HOP-TOKEN? 0= and if
      s PUSH-SLOT  s" THROW-ON" loc STAMPS-CALL
   then
   r k CATCH-SHIFT {: d:n :}
   d 0<> if LOSE to loc d EVEN-CALL
   else to flags DKIND:MASK and r loc WORD-CALL then
   k TOKEN-A1 @ 0=  s 0< 0= and if s k HOP-SLOT @ KEEP-COUNT then ;

: NAME-TOKEN ( str n n -- )
   {: s:str r:n loc:n :}
   r 0 >= if
      r XREF-REC XREF-FLAGS DNAME-IMM and 0<> if LOSE s IMM-TOKEN exit then
   then
   s r loc CALL-TOKEN ;

EXPORT CHECKER-TAPE:K-LOCAL-DECL
EXPORT CHECKER-TAPE:K-TICK
EXPORT CHECKER-TAPE:K-CONSTRUCT

\ A tick token holds its operand's record; the next token spells the operand.
: BOUND-CK ( n -- ) {: k:n :}
   k TOKEN-A0 @ 0< 0= if exit then
   k TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL =  or if k TOKEN$ NDEFINITION:NAME$ NOT-FOUND then
   kind K-TICK = if k 1+ TOKEN$ s" " NOT-FOUND then ;

EXPORT TFAM:TFAM-NAME$
EXPORT CHECK:REC-HOME-SYM
EXPORT CHECK:DECLARATION-SYM?
EXPORT CHECK:UNSAFE-HELP

\ Whether token k calls a word no stack effect describes, as `evaluate`.
: NO-EFFECT? ( n -- bool ) {: k:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-NAME =  kind K-CALL =  or 0= if false exit then
   k TOKEN-A0 @ XREF-REC REC-HOME-SYM DECLARATION-SYM? ;

\ A token that lost a width fact leaves no cells to place its wide value from.
: LOST-WIDTH ( n -- ) {: k:n :}
   k TOKEN-LOST @ {: fam:n :}
   k NO-EFFECT? {: blind:bool :}
   s" E-NELAB-BUNDLE" REJECTION:OPEN
   blind if
      k TOKEN$ TICKS  s"  has no stack effect, so the cells of a multi-cell value before it in the body of " SAY
      NDEFINITION:NAME$ TICKS  s"  cannot be placed" SAY
      k TOKEN$ REJECTION:AT  s" what it takes and leaves is not known" SAY
   else
      s" the body of " SAY  NDEFINITION:NAME$ TICKS
      s"  loses the width of a multi-cell value, so its cells cannot be placed" SAY
      k TOKEN$ REJECTION:AT  s" the value's width is lost here" SAY
   then
   fam 0< 0= if
      s" family" REJECTION:NOTE  fam TFAM-NAME$ SAY
   then
   REJECTION:HELP
   blind if k TOKEN$ UNSAFE-HELP else
      s" take the value apart with " SAY  s" MATCH" TICKS
      s"  before a word that reads one cell, or pass it whole to a word whose signature takes its type" SAY
   then
   REJECT ;

: LOST-CK ( n -- ) {: k:n :}
   k TOKEN-LOST @ NO-LOSS <> if k LOST-WIDTH then ;

\ The payload's offset is the call's for `."`.
: DO-STRING ( n -- ) {: k:n :}
   k TOKEN-KIND @ {: kind:n :}
   kind K-PRINTED-STRING = if LOSE then
   kind K-COUNTED-STRING = {: counted:bool :}
   k counted INTERN-BODY {: v:n u:n :}
   v ADDR-STEP+  v false PUSH-ADDR
   counted if exit then
   u LIT+  u PUSH-CONST
   kind K-PRINTED-STRING = if ['] type XT>N 0 0 k TOKEN-OFF @ DO-CALL then ;

\ A K-CALL token is a postponed call, which no copy word holds.
: STEP-TOKEN? ( n -- bool ) {: event:n :}
   event K-NAME =  event K-INT = or  event K-REAL = or  event K-CHAR = or
   event K-LOCAL-DECL = or  event K-LOCAL-REF = or  event K-LOCAL-CLOSE = or
   event K-OPERAND = or ;

\ The token at the cursor, which the walk then passes, by the event the checker
\ filed for it (THE EVENTS). A string or character literal's span is its
\ payload; a name lowers from its record.
: COMPILE-TOKEN ( -- )
   ORD @ {: k:n :}
   k TOKEN-KIND @ {: event:n :}
   k TOKEN-A0 @ {: a0:n :}
   NEXT$ {: tok:str :}
   tok STR:DATA TXT$ - {: loc:n :}
   k BOUND-CK
   k LOST-CK   \ after BOUND-CK: a width an unbound name lost rejects the name
   event STRING-KIND? if k DO-STRING exit then
   event K-CONTROL = if a0 CONTROL-STEP else event STEP-TOKEN? 0= if event k MATCH-STEP then then
   event case
      K-NAME of tok a0 loc NAME-TOKEN endof
      K-CALL of tok a0 loc CALL-TOKEN endof
      K-INT of a0 LIT+ a0 PUSH-CONST endof
      K-REAL of a0 LIT+ K-FCONST a0 PUSH-KIND endof
      K-CHAR of a0 LIT+ k DO-CHAR endof
      K-CONTROL of tok STR:DATA a0 DO-CONTROL endof
      K-LOCAL-DECL of a0 loc DECLARE  a0 loc DECL-STEP endof
      K-LOCAL-CLOSE of BIND-STEP CLOSE-GROUP endof
      K-LOCAL-REF of a0 DO-LOCAL  a0 LOCAL-STEP endof
      K-OPERAND of endof
      K-TICK of a0 DO-TICK endof
      K-IS of a0 loc DO-IS endof
      K-MATCH of k FRAME-FIRST  a0 k DO-MATCH endof
      K-MATCH-ARM of a0 DO-ARM endof
      K-MATCH-OF of k ARM-OF endof
      K-MATCH-END of CLOSE-MATCH endof
      K-CONSTRUCT of a0 k TOKEN-A1 @ k DO-CONSTRUCT endof
      tok NO-EVENT
   endcase ;

\ ---- the stop ----------------------------------------------------------------
\ In a check a routine whose facts say it acts begins with a call of STOP-XT's
\ word, passing its symbol, 0 for a quotation or `does>` clause; else it holds 0.
variable STOP-XT

EXPORT CHECK:CK-CLOSED-SYM
EXPORT CHECK:CK-CLOSED-IX
EXPORT CHECK:CK-CLOSED-OFF
EXPORT CHECK:CK-PEND-SYM
EXPORT CHECK:CTL-FLAGS-SYM
EXPORT CHECK:CTL-ACTS
EXPORT CHECK:REC-MADE-CTL@

\ No copy word: a mention would copy past the stop.
: STOP ( n -- ) {: sym:n :}
   sym PUSH-CONST  SPILL-ALL  STOP-XT @ 0 EMIT-CALL  LOSE ;

\ The stop of the pending record, by the facts the checker recorded for it; a
\ record with none on file, as a `create` or `constant` has, takes none.
: PENDING-STOP ( -- )
   STOP-XT @ 0= if exit then
   CK-CLOSED-SYM @ CK-CLOSED-IX @ CK-CLOSED-OFF @ CK-PEND-SYM {: sym:n :}
   sym CTL-FLAGS-SYM CTL-ACTS and 0<> if sym STOP then ;

\ The stop of a `does>` clause, which every word its definer makes runs, by
\ the created effect the clause certified; an empty clause is never entered.
: CLAUSE-STOP ( -- )
   STOP-XT @ 0=  EMPTY-CLAUSE @ 0<>  or if exit then
   NDEFINITION:M-DOES-MADE @ {: made:n :}
   made 0= if exit then
   made 1- REC-MADE-CTL@ CTL-ACTS and 0<> if 0 STOP then ;

\ ---- the entry test ----------------------------------------------------------
\ In a check a routine of the program's text begins `<multi-error flag> @ if <its
\ address> <OWN-XT's word> exit then`, recording no step.
EXPORT CHECK:OWN-XT
EXPORT CHECK:MULTI-ERR

\ The address is unit u's: unit 0's for a definition's body.
: OWN-TEST ( n -- ) {: u:n :}
   OWN-XT @ 0= if exit then
   MULTI-ERR PTR>N false PUSH-ADDR  CELL-W false FETCH  DO-IF
   u PUSH-UNIT  SPILL-ALL  OWN-XT @ 0 EMIT-CALL  DO-EXIT
   DO-THEN ;

\ ---- one unit ----------------------------------------------------------------
\ Compile tokens to the end of the unit: whether a `;]` ended it rather than
\ the end of the tape or the split's `does>`.
: BODY ( -- bool )
   begin
      ORD @ TOKENS @ >= if false exit then
      ORD @ SPLIT @ = if false exit then
      ORD @ QUOT-END? if ORD @ LOST-CK  1 ORD +! true exit then
      COMPILE-TOKEN
   again ;

: RESET-STATE ( -- )
   EMIT-VREGS 1+ VS-KIND-RESERVE  EMIT-VREGS 1+ VS-VAL-RESERVE
   EMIT-VREGS 1+ VS-OFF-RESERVE  EMIT-VREGS RS-V-RESERVE
   0 VS-N !  ALL-FREE FREE !  0 CS-N !  0 DO-N !  0 L-N !
   0 DEAD !  0 PENDING !  0 G-CELLS !  0 REC-NEXT !  -1 STEPS-LEFT !
   0 SLOT-FL-N !  0 HOME-USE !  0 UNIT-M !  -1 UNIT-END ! ;

\ The token that ended a body short of a `;]`: the split's `does>`, or `;` past
\ the last token.
: END$ ( -- str )
   ORD @ TOKENS @ >= if NDEFINITION:CLOSE$ exit then
   ORD @ TOKEN$ ;

: FINISH ( str -- ) {: s:str :}
   CS-N @ 0<> if s UNCLOSED then
   DEAD @ 0= if HELD-DROP  UNIT-M @ TO-PASS EMIT-RETURN then
   EMIT-CLOSE ;

: QUOT ( n -- ) {: k:n :}
   k QORD @ ORD !
   RESET-STATE
   k QUNIT EMIT-QUOT-OPEN
   k QORD @ OPEN-RECORD
   k QORD @ KEEP-COUNTS
   \ A quotation that reads a local runs only inside its definition: no test.
   k QR-N @ 0 > if k READER !  EMIT-ENV-OPEN else -1 READER !  k QUNIT OWN-TEST then
   STOP-XT @ 0<>  k QACTS @ 0<>  and if 0 STOP then
   BODY 0= if END$ UNCLOSED then
   ORD @ 1- TOKEN$ FINISH ;

: BINDS-CK ( n -- ) {: base:n :}
   BINDS @ 0= if exit then
   BINDS @  base SPLIT-BINDS nip  <> if E-T0-BINDS throw then ;

\ Quotation units from n until every unit met is compiled: the next unit.
: UNITS ( n -- n )
   begin dup NQ @ < while dup QUOT 1+ repeat ;

\ An empty clause's unit is still built, with no address bound to it: the
\ parent pushed 0.
: DO-CLAUSE ( n -- ) {: k:n :}
   CLAUSE-ORD @ ORD !  k 1+ NQ !  RESET-STATE  0 BINDS !  -1 READER !
   EMPTY-CLAUSE @ if EMIT-UNIT-OPEN else k QUNIT EMIT-QUOT-OPEN then
   CLAUSE-ORD @ OPEN-RECORD
   CLAUSE-ORD @ KEEP-COUNTS
   EMPTY-CLAUSE @ 0= if k QUNIT OWN-TEST then
   CLAUSE-STOP
   BODY if CONTROL-FAULT then
   END$ FINISH
   CUT @ BINDS-CK ;

\ Unit 0 as an entry unit when the definition is eligible: it fills the cells the
\ body takes in registers, then jumps to it, or calls it and spills its results.
\ Its pass values mark as floats the cells its stored effect types `r`.
: ENTRY-UNIT ( -- )
   0 UNIT0 !  0 SELF-N !  0 SELF-M !
   NDEFINITION:M-DOES @ 0<>  NDEFINITION:TRUSTED? or if exit then
   NDEFINITION:NAME$ NDICT:SPELL-PASSES {: in:n out:n :}
   in out or 0= if exit then
   in out EMIT-SHAPE!
   1 UNIT0 !
   in out PASSED  SELF-M !  SELF-N !
   SELF-M @ 0= if
      SELF-N @ TO-PASS  1 EMIT-TAIL-UNIT
   else
      1 SELF-N @ SELF-M @ UNIT-CALL  SPILL-ALL  EMIT-RETURN
   then
   EMIT-CLOSE
   EMIT-UNIT-OPEN
   SELF-N @ FROM-PASS
   SELF-M @ UNIT-M ! ;

\ The name is token 0, so the body starts at token 1.
: WALK ( -- )
   NDEFINITION:SRC$ TXT !
   NDEFINITION:M-DOES @ {: cut:n :}
   1 NQ !  0 BINDS !
   cut CUT !  -1 CLAUSE !  0 NESTED !  0 READS-N !  -1 READER !
   cut 0<> if CLAUSE-EMPTY? else false then EMPTY-CLAUSE !
   1 ORD !
   RECORD-START
   RESET-STATE
   EMIT-OPEN
   ENTRY-UNIT
   1 OPEN-RECORD
   1 KEEP-COUNTS
   0 OWN-TEST
   PENDING-STOP
   BODY if CONTROL-FAULT then
   RECORD-END
   cut 0<> if
      ORD @ SPLIT @ <> if SPLIT @ TOKEN$ SPLIT-AWAY then
      DOES-TAIL
   then
   END$ FINISH
   0 BINDS-CK
   1 UNITS
   cut 0= if drop exit then
   CLAUSE @ <> if SPLIT @ TOKEN$ SPLIT-AWAY then
   CLAUSE @ DO-CLAUSE
   CLAUSE @ 1+ UNITS drop ;

using NDEFINITION

\ The unit's body kind: COMP-BODY:COMPILED for a colon definition, else the
\ fixed body's kind.
TYPED-VARIABLE BODY-KIND body
variable FIXED-VAL                   \ the fixed body's value, dispatch cell or field id
\ A routine body's routine, an element or movable body's stride.
variable FIXED-ENTRY

\ ---- the runtime compiler ----------------------------------------------------
\ INSTALL stores COMPILE in the cell the tier 0 `:` dispatches through
\ (DISPATCH!) and stores NDEFINITION's
\ CALLBACK-STUB! and CALLBACK-STUB@ in the cells CALLBACK:
\ (src/lib/ffi-callback.f) arms and reads its C entry through. The definition
\ after a CALLBACK-STUB! seals with NCBSTUB armed (src/habu/t0-emit.f THE
\ CALLBACK STUB); that compile ends the pending stub on every exit. A shadow
\ open while it compiles adds a walk (THE WALKS).
\
\ T0 owns PUBLISH-IT, with BODY-KIND, FIXED-VAL and FIXED-ENTRY; from
\ NDEFINITION it calls the front end and the callback group only.
\
\ The scan's recording unit latches the facts the capture and the call targets
\ read. T0's observer keeps the verdict the scan reached, and lays the tape the walk reads (THE
\ TAPE): each token the scan reports, as it reports it, and at the scan's
\ end each token's event, which the checker answers only then.
\ A does> definer's head (CHECK-DOES-HEAD) is scanned from the definition's
\ start, its clause (CHECK-DOES-CLAUSE) from M-DOES. The
\ clause's ordinals go on from the head's, one past for the `does>` between
\ them, which the checker files nothing for, and
\ its token offsets count from the clause's start; the clause's scan first lays
\ the `does>` token, so the tape is in text order with the checker's ordinals.
variable SCAN-VERDICT
TYPED-VARIABLE SCAN-TXT str SCRATCH-ONLY \ the text the scan reads
variable SCAN-BASE                   \ its offset in the definition's text
variable SCAN-LO                     \ the ordinal of its first token

\ Room for m tokens in every TOKEN- array, doubling so a token costs one test.
: TOKEN-ROOM ( n -- ) {: m:n :}
   m TOKEN-CAP @ <= if exit then
   m TOKEN-CAP @ 2 * max {: c:n :}
   c TOKEN-OFF-RESERVE  c TOKEN-LEN-RESERVE  c TOKEN-KIND-RESERVE
   c TOKEN-A0-RESERVE  c TOKEN-A1-RESERVE  c TOKEN-U-RESERVE
   c TOKEN-AT-RESERVE  c TOKEN-LOST-RESERVE
   c TOKEN-CAP ! ;

: LAY-TOKEN ( n n -- n ) {: off:n u:n :}
   TOKENS @ {: k:n :}
   k 1+ {: m:n :}
   m TOKEN-ROOM
   off k TOKEN-OFF !  u k TOKEN-LEN !  K-NONE k TOKEN-KIND !
   0 k TOKEN-A0 !  0 k TOKEN-A1 !  0 k TOKEN-U !
   -1 k TOKEN-AT !  NO-LOSS k TOKEN-LOST !
   m TOKENS !
   k ;

: KEEP-BODY ( str n -- ) {: s:str k:n :}
   BODIES-N @ {: at:n :}
   at s STR:LEN + BODIES-RESERVE
   s STR:DATA at BODIES s STR:LEN BYTE-COPY
   at k TOKEN-AT !
   at s STR:LEN + BODIES-N ! ;

: ON-SCAN ( str -- )
   dup SCAN-TXT !
   STR:DATA {: a:^ :}
   a SRC$ STR:DATA - {: base:n :}
   base SCAN-BASE !
   \ A definition's walk may scan from its start again: the tape is laid anew.
   base 0= if
      0 TOKENS !  0 BODIES-N !  -1 SPLIT !
      0 MEASURES !  0 BIND-COUNT !  0 HEAD-BINDS !
   else
      base DOES-SPAN -  DOES-SPAN 1-  LAY-TOKEN SPLIT !
      TOKENS @ CLAUSE-ORD !
   then
   TOKENS @ SCAN-LO ! ;

\ An escaped string's body is copied: it is not the text at its offset. Token 0,
\ the definition's name, names the unit from here on.
: ON-TOKEN ( str n n n n -- )
   drop {: s:str off:n ru:n kind:n :}
   SCAN-TXT @ STR:DATA off + {: at:^ :}
   SCAN-BASE @ off + ru LAY-TOKEN {: k:n :}
   kind STRING-KIND? if
      s STR:LEN k TOKEN-U !
      s STR:DATA at <> if s k KEEP-BODY then
   then
   k 0= if at NAME-A !  ru NAME-U ! then ;

\ Fact's w places, appended to PLACE-OFF, PLACE-BYTES and PLACE-FLAG: the
\ first's index, -1 when the fact files none.
: KEEP-PLACES ( n n -- n ) {: fact:n w:n :}
   fact 0 WF-PLACE@ drop nip 0= if -1 exit then
   PLACES @ {: p:n :}
   p w + PLACE-OFF-RESERVE  p w + PLACE-BYTES-RESERVE  p w + PLACE-FLAG-RESERVE
   w 0 ?do
      fact i WF-PLACE@  p i + PLACE-FLAG !  p i + PLACE-BYTES !  p i + PLACE-OFF !
   loop
   p w + PLACES !
   p ;

\ With no measures kept no place is read, so the places start over.
: KEEP-MEASURES ( -- )
   SCAN-BASE @ {: base:n :}
   WF-N@ {: facts:n :}
   MEASURES @ {: m:n :}
   m 0= if 0 PLACES ! then
   m facts + {: total:n :}
   total MEASURE-AT-RESERVE  total MEASURE-POS-RESERVE  total MEASURE-CELLS-RESERVE
   total MEASURE-FAM-RESERVE  total MEASURE-PLACES-RESERVE
   facts 0 ?do
      i WF-FACT@ {: off:n pos:n w:n :}
      m i + {: k:n :}
      off base + k MEASURE-AT !  pos k MEASURE-POS !  w k MEASURE-CELLS !
      i WF-FAM@ k MEASURE-FAM !
      i w KEEP-PLACES k MEASURE-PLACES !
   loop
   total MEASURES !
   LOCW-HW-N@ {: binds:n :}
   BIND-COUNT @ {: b:n :}
   b binds + BIND-WIDTHS-RESERVE  b binds + BIND-CLASS-RESERVE
   binds 0 ?do
      i LOCW-HW@  b i + BIND-WIDTHS !
      i LOCW-CLASS@  b i + BIND-CLASS !
   loop
   b binds + BIND-COUNT !
   base 0= if BIND-COUNT @ HEAD-BINDS ! then ;

EXPORT CHECK:LOST-N@
EXPORT CHECK:LOST-ORD@
EXPORT CHECK:LOST-FAM@

: MARK-LOST ( -- )
   LOST-N@ 0 ?do  i LOST-FAM@  i LOST-ORD@ TOKEN-LOST !  loop ;

EXPORT CHECKER-TAPE:EVENT

\ Offsets are made whole by the scan's base.
: ON-DONE ( str n -- )
   SCAN-VERDICT !  drop
   TOKENS @ SCAN-LO @ ?do
      i EVENT  i TOKEN-A1 !  i TOKEN-A0 !  i TOKEN-KIND !
   loop
   MARK-LOST
   KEEP-MEASURES ;

\ The buffers keep their storage, grown to the largest definition seen: the
\ counts bound every read. Their records are scratch, so a save holds them released.
: FORGET-MEASURES ( -- )
   0 MEASURES !  0 BIND-COUNT !  0 HEAD-BINDS ! ;

EXPORT CHECKER-TAPE:TAPE-INSTALL

: OBSERVE ( -- )
   [: ON-SCAN ;] [: ON-TOKEN ;] [: ON-DONE ;]
   TAPE-INSTALL ;

\ A does> clause is named for a rejection by the definition's name. A multi-error
\ check answers -1 for a head it rejects, so the head's scan verdict decides.
: CHECK-UNIT ( -- n )
   M-DOES @ 0<> if
      CHECK-DOES-HEAD  SCAN-VERDICT @ NAME$ CHECK-DOES-CLAUSE exit
   then
   CHECK-SOURCE ;

EXPORT CHECKER-TAPE:ARM
EXPORT CHECKER-TAPE:DISARM

\ The scan's verdict stands over CHECK:DEFINITION's nonzero answer; its zero
\ answer stands over the scan's.
: SCAN ( -- )
   OBSERVE
   0 SCAN-VERDICT !
   ARM
   [: CHECK-UNIT M-VERDICT ! ;] [: DISARM ;] finally
   M-VERDICT @ 0<> if SCAN-VERDICT @ M-VERDICT ! then
   DECLARE-SIG M-SIG-REJECTED ! ;

\ ---- the walks ---------------------------------------------------------------
\ THE WALKS. While a shadow is open (src/compiler/native/shadow.f), SHADOWED
\ walks a definition for the shadow's machine first and HOSTED then for the
\ engine's, each selecting its emitter; HOSTED selects at every compile because
\ a cross build's capture runs INSTALL on another machine than the target's.
\ The shadow keeps HOSTED's unplaced seal as the host's copy beside the
\ target's (HOST-TAKE), and a native shadow as its one copy.
\ The shadow walk runs only for a machine an emitter provided (EMIT-PROVIDED?):
\ for any other a T0 colon definition has no shadow routine, and the capture
\ rejects one a shadow routine reaches. A rejection in either walk rejects the
\ definition. Each walk starts clean: WALK and FIXED-BODY
\ set their own cells and RESET-STATE's, EMIT-OPEN clears the seam's sites and the
\ selected emitter's sink and LABEL state; the tape and the measures are only
\ read.
\ INTERN:STRING finds before it adds, so a string gets one address in both
\ routines, though each walk interns it.

: SHADOW-ARCH ( -- CTARGET:arch ) NSHADOW:BINDING CBIND:TARGET@ CTARGET:ARCH@ ;

\ A `does>` definer's copy enters at its clause.
: SHADOW-TAKE ( -- )
   M-DOES @ 0<> if CLAUSE @ NSHADOW:TAKE-DOES exit then
   NSHADOW:TAKE ;

\ The host's copy, picked as SHADOW-TAKE picks; NSHADOW takes nothing when no
\ target copy is pending.
: HOST-TAKE ( -- )
   M-DOES @ 0<> if CLAUSE @ NSHADOW:TAKE-HOST-DOES exit then
   NSHADOW:TAKE-HOST ;

\ A native shadow has no walk of its own: its one copy is HOSTED's.
: SHADOWED ( [ -- ] -- )
   NSHADOW:OPEN? 0= if drop exit then
   NSHADOW:NATIVE? if drop exit then
   SHADOW-ARCH EMIT-PROVIDED? 0= if drop exit then
   NSHADOW:BINDING CBIND:TARGET@ EMIT-SELECT
   execute
   EMIT-SEAL
   SHADOW-TAKE
   NEMIT:CLEAR ;

\ In a cross-build a target word has no steps: its host walk is an error
\ emission. In a native build it runs, and copies, as a host word does.
: TARGET-FLAG? ( -- bool ) ndict@ XREF-REC XREF-FLAGS DNAME-TARGET and 0<> ;

\ In a cross-build the pending record carrying DNAME-TARGET is a target word:
\ its host walk is an error emission. The first three tests are SHADOWED's.
: TARGET-WORD? ( -- bool )
   NSHADOW:OPEN? 0= if false exit then
   NSHADOW:NATIVE? if false exit then
   SHADOW-ARCH EMIT-PROVIDED? 0= if false exit then
   TARGET-FLAG? ;

: COPY-WORD? ( -- bool ) RECORDER @ LOST <>  TARGET-WORD? 0= and  STEPS-FIT? and ;

: PUBLISH-IT ( -- )
   BODY-KIND @ MATCH body
      compiled OF
         M-DOES @ 0<> if
            CLAUSE @ NPUB:PUBLISH-PENDING-DOES
         else
            COPY-WORD? if CODED$ NPUB:PUBLISH-PENDING-COPY
            else NPUB:PUBLISH-PENDING then
         then
      ENDOF
      value OF NPUB:PUBLISH-RAW ENDOF
      address OF NPUB:PUBLISH-RAW ENDOF
      deferred OF FIXED-VAL @ NPUB:PUBLISH-PENDING-DEFER ENDOF
      cast OF NPUB:PUBLISH-RAW ENDOF
      offset OF CODED$ NPUB:PUBLISH-RAW-COPY ENDOF
      index OF CODED$ NPUB:PUBLISH-RAW-COPY ENDOF
      routine OF NPUB:PUBLISH-RAW ENDOF
      getter OF NPUB:PUBLISH-RAW ENDOF
      setter OF NPUB:PUBLISH-RAW ENDOF
      bytes OF NPUB:PUBLISH-RAW ENDOF
      element OF CODED$ NPUB:PUBLISH-RAW-COPY ENDOF
      movable OF CODED$ NPUB:PUBLISH-RAW-COPY ENDOF
      user OF CODED$ NPUB:PUBLISH-RAW-COPY ENDOF
      users OF CODED$ NPUB:PUBLISH-RAW-COPY ENDOF
   ;MATCH ;

: HOSTED ( [ -- ] -- )
   NABI:BINDING CBIND:TARGET@ EMIT-SELECT
   execute
   NSHADOW:OPEN? if EMIT-SEAL-UNPLACED HOST-TAKE NEMIT:CLEAR then
   NPUB:NEXT-SLOT EMIT-PLACE EMIT-SEAL
   STUB-TAKE
   PUBLISH-IT ;

\ n routines, one per unit the target walk built, in its order, every one
\ naming the pending record by its entry, the same in every build that links
\ it: a quotation or clause token runs one.
: ERROR-EMIT ( n -- ) {: units:n :}
   units 0 ?do
      RESET-STATE
      i 0= if EMIT-OPEN else EMIT-UNIT-OPEN then
      0 PUSH-UNIT  SPILL-ALL
      ['] NDEFINITION:TARGET-ERROR CALLABLE>N 0 EMIT-CALL
      EMIT-RETURN  EMIT-CLOSE
   loop ;

: LOWER ( n -- ) {: before:n :}
   before SOURCE-PUBLICATION-CK
   RECORD-NAME-CK
   ARITY-CK
   STUB-ARM
   [: WALK ;] SHADOWED
   [: TARGET-WORD? if NQ @ UNIT0 @ + ERROR-EMIT else WALK then ;] HOSTED ;

\ The compile window, the emission, the armed stub and a shadow copy no
\ publication claimed end on every exit.
: SHUT ( -- )
   0 CHECKER-OWNER:WRITE-WINDOW
   NEMIT:CLEAR
   NCBSTUB:CLEAR
   NSHADOW:ABANDON ;

\ The walk's rejections place a body token while the body's source is armed,
\ as the scan's check arms it for its own.
: RUN ( -- )
   ndict@ {: before:n :}
   SCAN
   VERDICT-CK
   E-COMP-STATE CHECKER-OWNER:WRITE-WINDOW
   before [: [: LOWER ;] [: SHUT ;] finally ;]
   SRC$ BODY-ARM DISARMER finally ;

\ ---- the fixed bodies --------------------------------------------------------
\ The fixed bodies, on one unit.

: FIXED-KIND? ( body -- bool )
   {: kind:body :}
   kind COMP-BODY:VALUE COMP-BODY:EQ
   kind COMP-BODY:ADDRESS COMP-BODY:EQ or
   kind COMP-BODY:DEFERRED COMP-BODY:EQ or
   kind COMP-BODY:CAST COMP-BODY:EQ or
   kind COMP-BODY:OFFSET COMP-BODY:EQ or
   kind COMP-BODY:INDEX COMP-BODY:EQ or
   kind COMP-BODY:ROUTINE COMP-BODY:EQ or
   kind COMP-BODY:GETTER COMP-BODY:EQ or
   kind COMP-BODY:SETTER COMP-BODY:EQ or
   kind COMP-BODY:BYTES COMP-BODY:EQ or
   kind COMP-BODY:ELEMENT COMP-BODY:EQ or
   kind COMP-BODY:MOVABLE COMP-BODY:EQ or
   kind COMP-BODY:USER COMP-BODY:EQ or
   kind COMP-BODY:USERS COMP-BODY:EQ or ;

EXPORT TFAM:PF-BYTE-OFF@
EXPORT TFAM:PF-BYTES@
EXPORT TFAM:PF-CELLS@

\ A getter's view is on top, its base under its bound: it pushes the field
\ FID's cells, lowest first, from the base plus the field's offset.
: GET-CELLS ( n -- ) {: fid:n :}
   fid PF-BYTE-OFF@ {: off:n :}
   fid PF-CELLS@ 0 ?do
      i 1+ DEEP  off i cells + PUSH-CONST  [: + ;] OP-ADD true ALU2
      CELL-W false FETCH
   loop ;

\ A setter's cells are over the view: it stores each where GET-CELLS reads it
\ and drops them.
: SET-CELLS ( n -- ) {: fid:n :}
   fid PF-BYTE-OFF@ {: off:n :}
   fid PF-CELLS@ {: k:n :}
   k 0 ?do
      k 1- i - DEEP  k 2 + DEEP
      off i cells + PUSH-CONST  [: + ;] OP-ADD true ALU2
      CELL-W STORE
   loop
   0 k NIP-CELLS ;

\ The index on top times stride bytes, unscaled for a stride of 1.
: STRIDED ( n -- ) {: stride:n :}
   stride 1 = if exit then
   stride PUSH-CONST  MUL2
   NDICT:STEP-LIT stride ADD-STEP  3 0 ADD-STEP ;

: ELEMENT-ADDR ( n -- ) {: val:n :}
   val false PUSH-ADDR  NDICT:STEP-ADDR val ADD-STEP ;

: ELEMENT-ADD ( -- )
   [: + ;] OP-ADD true ALU2  1 0 ADD-STEP ;

\ The end of the calling thread's task-variable area: `data-base AREA-CELL +
\ @`, 58 the operation code of `data-base`.
: AREA-END ( -- )
   USER-BAND:AREA-CELL {: at:n :}
   PUSH-BASE  58 0 ADD-STEP
   at PUSH-CONST  NDICT:STEP-LIT at ADD-STEP  ELEMENT-ADD
   CELL-W false FETCH  5 0 ADD-STEP ;

\ The top less k bytes; 2 is the operation code of `-`.
: LESS ( n -- ) {: k:n :}
   k PUSH-CONST  NDICT:STEP-LIT k ADD-STEP
   [: - ;] OP-SUB false ALU2  2 0 ADD-STEP ;

\ A bytes child's value is its BUFFER field's id: it adds the field's offset to
\ the record pointer on top and pushes the field's byte count, base below
\ length as SPAN:MAKE lays a span. An offset, index, element, movable, user or
\ users body records the steps it lowers; 1, 3 and 5 are the operation codes
\ of `+`, `*` and `@`.
: FIXED-BODY ( -- )
   FIXED-VAL @ {: val:n :}
   RESET-STATE
   0 STEPS-N !
   EMIT-OPEN
   PENDING-STOP
   BODY-KIND @ MATCH body
      compiled OF E-COMP-STATE throw ENDOF
      value OF val PUSH-CONST  SPILL-ALL  EMIT-RETURN  EMIT-CLOSE ENDOF
      address OF val false PUSH-ADDR  SPILL-ALL  EMIT-SLOT-CLOSE ENDOF
      deferred OF
         val false PUSH-ADDR  CELL-W false FETCH  DO-EXECUTE
         EMIT-RETURN  EMIT-CLOSE
      ENDOF
      cast OF EMIT-RETURN  EMIT-CLOSE ENDOF
      offset OF
         val PUSH-CONST  NDICT:STEP-LIT val ADD-STEP  ELEMENT-ADD
         SPILL-ALL  EMIT-RETURN  EMIT-CLOSE
      ENDOF
      index OF
         val PUSH-CONST  MUL2  NDICT:STEP-LIT val ADD-STEP  3 0 ADD-STEP
         ELEMENT-ADD
         SPILL-ALL  EMIT-RETURN  EMIT-CLOSE
      ENDOF
      routine OF
         val false PUSH-ADDR  SPILL-ALL  FIXED-ENTRY @ 0 EMIT-CALL
         EMIT-RETURN  EMIT-CLOSE
      ENDOF
      getter OF val GET-CELLS  SPILL-ALL  EMIT-RETURN  EMIT-CLOSE ENDOF
      setter OF val SET-CELLS  SPILL-ALL  EMIT-RETURN  EMIT-CLOSE ENDOF
      bytes OF
         val PF-BYTE-OFF@ PUSH-CONST  [: + ;] OP-ADD true ALU2
         val PF-BYTES@ PUSH-CONST
         SPILL-ALL  EMIT-RETURN  EMIT-CLOSE
      ENDOF
      element OF
         FIXED-ENTRY @ STRIDED  val ELEMENT-ADDR  ELEMENT-ADD
         SPILL-ALL  EMIT-RETURN  EMIT-CLOSE
      ENDOF
      movable OF
         FIXED-ENTRY @ STRIDED  val ELEMENT-ADDR  CELL-W false FETCH  5 0 ADD-STEP
         ELEMENT-ADD
         SPILL-ALL  EMIT-RETURN  EMIT-CLOSE
      ENDOF
      user OF AREA-END  val LESS  SPILL-ALL  EMIT-RETURN  EMIT-CLOSE ENDOF
      users OF
         FIXED-ENTRY @ STRIDED  AREA-END  ELEMENT-ADD  val LESS
         SPILL-ALL  EMIT-RETURN  EMIT-CLOSE
      ENDOF
   ;MATCH ;

: FIXED-LOWER ( -- )
   STUB-ARM
   [: FIXED-BODY ;] SHADOWED
   [: TARGET-WORD? if 1 ERROR-EMIT else FIXED-BODY then ;] HOSTED ;

: FIXED-RUN ( -- ) [: FIXED-LOWER ;] [: SHUT ;] finally ;

\ Compile the pending record's fixed body for ( val entry kind ): no body text
\ and no checker scan.
: COMPILE-FIXED ( n n body -- )
   {: val:n entry:n kind:body :}
   kind FIXED-KIND? 0= if E-COMP-STATE throw then
   IDLE-CK
   s" " STAGE-UNIT
   val FIXED-VAL !  entry FIXED-ENTRY !  kind BODY-KIND !
   1 M-OPEN !
   [: FIXED-RUN ;] catch {: rc:n :}
   0 M-OPEN !
   STUB-END
   rc SETTLE-UNIT  rc 0<> if rc throw then ;

\ Compile the pending definition whose body text the engine captured.
: COMPILE ( str -- )
   IDLE-CK
   STAGE-UNIT
   COMP-BODY:COMPILED BODY-KIND !
   1 M-OPEN !
   [: RUN ;] catch {: rc:n :}
   0 M-OPEN !
   STUB-END
   FORGET-MEASURES
   rc SETTLE-UNIT  rc 0<> if rc throw then ;

: DISPATCH! ( [ str -- nominal ] -- )
   data-base NCOMP-DISPATCH:COMP-CELL + xt! ;

public

EXPORT XT>N

: INSTALL ( -- )
   ['] CALLBACK-STUB! data-base NCOMP-DISPATCH:CALLBACK-STUB-CELL + xt!
   ['] CALLBACK-STUB@ data-base NCOMP-DISPATCH:CALLBACK-ENTRY-CELL + xt!
   ['] COMPILE-FIXED data-base NCOMP-DISPATCH:FIXED-COMP-CELL + xt!
   ['] COMPILE DISPATCH! ;

;using
;package
