\ type-schema.f — persistent schema node arena for the checker's type families
\ (TFAM): families, variants and product fields store schema roots, never live
\ checker variables, and the checker instantiates them per use. Node fields hold
\ integers only (con codes, family ids, root indices), so a grow is a cell copy
\ and snapshot persist bakes stores with no rebase. Loaded unchecked right after
\ checker.f, as package SCHEMA-REG, all private: an engine package takes a word
\ with `EXPORT SCHEMA-REG:NAME`.

\ --- schema node kinds (node tag values). Node id 0 is the reserved nil node.
\ SCH-NIL is the reserved sentinel.
package SCHEMA-REG
private
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT POINTER-STORAGE:TABLE-BASE

0 constant SCH-NIL

1 constant SCH-PARAM      \ A = parameter index (>= 0)
2 constant SCH-CON        \ A = concrete con code
3 constant SCH-APP        \ A = family-id, B = arg-root start, C = arg count
4 constant SCH-QUOT       \ A = hasr flag, B = side-row-root start, C = SCH-QUOT-ROWS
5 constant SCH-PTR        \ A = pointee schema node
6 constant SCH-ROW        \ A = element-root start, B = element count (one quotation effect side),
                          \ C = the elements `&` marks borrowed (data inputs only)
7 constant SCH-XT         \ no fields

\ A quotation payload has four effect SIDES stored as four schema roots contiguous
\ in the schema-root pool: din-row, dout-row, rin-row, rout-row (in that order). B
\ indexes the first. Each root is a SCH-ROW node whose own element roots list that
\ side's ordered type nodes (possibly empty), so a side can be multi-type or empty.
\ The hasr flag (A) records whether the return-stack sides carry a non-neutral
\ effect (an explicit `| rin -- rout` clause).

4 constant SCH-QUOT-ROWS

\ --- node record layout (interleaved cell arena, one grow buffer).

0 cells constant SCH.TAG-OFF
1 cells constant SCH.A-OFF
2 cells constant SCH.B-OFF
3 cells constant SCH.C-OFF

4 cells constant SCH-REC

: SCH.TAG ( ^a -- ^a ) SCH.TAG-OFF + ;
: SCH.A ( ^a -- ^a ) SCH.A-OFF + ;
: SCH.B ( ^a -- ^a ) SCH.B-OFF + ;
: SCH.C ( ^a -- ^a ) SCH.C-OFF + ;

16 constant SCH-CAP-INIT        \ holds the built-ins' schemas (TF-CAP-INIT)
16 constant SCH-ROOT-INIT       \ cells; holds the built-ins' schema roots

variable SCH-CAP-V   SCH-CAP-INIT SCH-CAP-V !

: SCH-CAP ( -- n ) SCH-CAP-V @ ;
create SCH-A-BOOT   SCH-CAP-INIT SCH-REC * allot
PERSISTED-TABLE-BASE SCH-A-P    SCH-A-BOOT SCH-A-P !

: SCH-BASE ( -- ^n ) SCH-A-P @ ;

variable SCH-ROOT-CAP-V   SCH-ROOT-INIT SCH-ROOT-CAP-V !

: SCH-ROOT-CAP ( -- n ) SCH-ROOT-CAP-V @ ;
create SCH-ROOT-BOOT   SCH-ROOT-INIT cells allot
PERSISTED-TABLE-BASE SCH-ROOT-P   SCH-ROOT-BOOT SCH-ROOT-P !

: SCH-ROOT-BASE ( -- ^n ) SCH-ROOT-P @ ;

variable SCH-N   \ next node id; 1 leaves node 0 as the nil sentinel
variable SCH-ROOT-N   \ next schema-root index

\ Retiring a node or root scrubs it back to canonical zero, as PF-SCRUB
\ (src/core/type-family.f) does for field records: a zeroed record is the canonical
\ absent record, so retired records leave no bytes in reflection or snapshot identity.
: SCH-SCRUB ( n n -- ) {: lo:n hi:n :}      \ zero the nodes [lo,hi)
   SCH-BASE  lo SCH-REC CELL / *  hi SCH-REC CELL / *  ARENA-CELLS-ZERO ;
: SCH-ROOT-SCRUB ( n n -- ) {: lo:n hi:n :} \ zero the roots [lo,hi)
   SCH-ROOT-BASE lo hi ARENA-CELLS-ZERO ;

EXPORT CHECKER-REG:GROW

: SCHEMA-RESET ( -- )           \ base state; node 0, the nil sentinel, stays
   1 SCH-N @ SCH-SCRUB
   0 SCH-ROOT-N @ SCH-ROOT-SCRUB
   1 SCH-N !
   0 SCH-ROOT-N ! ;
SCHEMA-RESET

: SCH-GROW ( n -- ) {: need:n :}
   need SCH-CAP-V @ 2 * max {: nc:n :}
   SCH-A-P  SCH-CAP-V @ SCH-REC *  nc SCH-REC *  GROW
   nc SCH-CAP-V ! ;

: SCH-ENSURE ( -- )             \ room for the next node id (SCH-N)
   SCH-N @ SCH-CAP-V @ < IF exit THEN
   SCH-N @ 1 + SCH-GROW ;

: SCH-ROOT-GROW ( n -- ) {: need:n :}
   need SCH-ROOT-CAP-V @ 2 * max {: nc:n :}
   SCH-ROOT-P  SCH-ROOT-CAP-V @ cells  nc cells  GROW
   nc SCH-ROOT-CAP-V ! ;

: SCH-ROOT-ENSURE ( -- )        \ room for the next root index (SCH-ROOT-N)
   SCH-ROOT-N @ SCH-ROOT-CAP-V @ < IF exit THEN
   SCH-ROOT-N @ 1 + SCH-ROOT-GROW ;

\ --- the transient region: the nodes and roots made for a definition being
\ built, apart from the persistent store, so no snapshot or build writes one.
\ Its node ids and root indices count from TRANSIENT-BASE, above any
\ persistent count; transient mode sends SCHEMA-NEW and SCHEMA-ROOT+ there.
\ Its cells are scratch, so a written image starts with an empty region.
$10000000000 constant TRANSIENT-BASE
TABLE-BASE SCH-T-P   SCRATCH-VARIABLE SCH-T-CAP   SCRATCH-VARIABLE SCH-T-N  \ nodes, in records
TABLE-BASE SCH-T-ROOT-P   SCRATCH-VARIABLE SCH-T-ROOT-CAP   SCRATCH-VARIABLE SCH-T-ROOT-N
SCRATCH-VARIABLE SCH-T-PARAM-N   \ parameter indices handed out
SCRATCH-VARIABLE SCH-MODE        \ 0 persistent, 1 transient

: TRANSIENT-MODE? ( -- bool ) SCH-MODE @ 0 <> ;

\ WORD was given V, which is WHAT; FIX says what to pass instead.
: SCHEMA-BAD ( n str str str -- )
   {: v:n w:str what:str fix:str :}
   s" E-SCHEMA-BAD" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  w REJECTION:EMIT-STR
   s" ` was given " REJECTION:EMIT-STR  what REJECTION:EMIT-STR
   s" value" REJECTION:NOTE  v REJECTION:EMIT-N
   REJECTION:HELP  fix REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A persistent node or root never names a transient one.
: KEEP-CK ( n str -- ) {: id:n w:str :}
   TRANSIENT-MODE? IF EXIT THEN
   id TRANSIENT-BASE >= IF
      id w s" a transient node outside transient mode"
      s" pass a node made outside transient mode" SCHEMA-BAD
   THEN ;

: T-NODE? ( n -- bool ) {: id:n :}
   id TRANSIENT-BASE - {: i:n :}
   i 0 >= i SCH-T-N @ < and ;

: NODE-LIVE? ( n -- bool ) {: id:n :}
   id T-NODE? IF RES-TRUE EXIT THEN
   id 0 > id SCH-N @ < and ;

EXPORT CHECK:ARENA-ENTRIES-ENSURE
EXPORT CHECK:ARENA-ENTRIES-RELEASE
EXPORT CHECK:WRITE-WINDOW-CK
: T-NEW-ID ( -- n )
   SCH-T-P SCH-T-CAP SCH-T-N @ 1 + SCH-REC CELL / ARENA-ENTRIES-ENSURE
   SCH-T-N @ {: i:n :}
   i 1 + SCH-T-N !
   i TRANSIENT-BASE + ;

: SCH-NEW-ID ( -- n )
   TRANSIENT-MODE? IF T-NEW-ID EXIT THEN
   SCH-ENSURE
   SCH-N @ {: id:n :}
   id 1 + SCH-N !
   id ;

: T-ROOT+ ( n -- n ) {: node:n :}
   SCH-T-ROOT-P SCH-T-ROOT-CAP SCH-T-ROOT-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   SCH-T-ROOT-N @ {: i:n :}
   node i cells SCH-T-ROOT-P @ + !
   i 1 + SCH-T-ROOT-N !
   i TRANSIENT-BASE + ;

: T-ROOT@ ( n -- n ) {: idx:n :}
   idx TRANSIENT-BASE - {: i:n :}
   i cells SCH-T-ROOT-P @ + @ ;

: SCH-REC@ ( n -- ^n ) {: id:n :}     \ address of node `id`
   id T-NODE? IF id TRANSIENT-BASE - SCH-REC * SCH-T-P @ + EXIT THEN
   id SCH-REC * SCH-BASE + ;

: LAY ( n n n n -- n ) {: tag:n a:n b:n c:n :}
   SCH-NEW-ID {: id:n :}
   id SCH-REC@ {: r:^ :}
   tag r SCH.TAG !   a r SCH.A !   b r SCH.B !   c r SCH.C !
   id ;

\ --- one persistent node per content: its tag, its fields but its roots'
\ start, and the nodes its roots hold. No node is written after it is laid.

: P-ROOT@ ( n -- n ) cells SCH-ROOT-BASE + @ ;

\ The roots content holds, [start, start+count): an application's arguments, a
\ quotation's sides, a row's elements.
: SPAN ( n n n n -- n n ) {: tag:n a:n b:n c:n :}
   tag SCH-APP =  tag SCH-QUOT = or IF b c EXIT THEN
   tag SCH-ROW = IF a b EXIT THEN
   0 0 ;

\ Content's fields with the start of its roots as 0.
: BARE ( n n n n -- n n n ) {: tag:n a:n b:n c:n :}
   tag SCH-APP =  tag SCH-QUOT = or IF a 0 c EXIT THEN
   tag SCH-ROW = IF 0 b c EXIT THEN
   a b c ;

: CONTENT-HASH ( n n n n -- n ) {: tag:n a:n b:n c:n :}
   tag a b c BARE {: x:n y:n z:n :}
   FNV:BASIS tag FNV:STEP x FNV:STEP y FNV:STEP z FNV:STEP
   tag a b c SPAN {: s:n k:n :}
   k 0 ?do s i + P-ROOT@ FNV:STEP loop
   dup 32 rshift xor ;                    \ the bucket takes the low bits

: NODE-CONTENT ( n -- n n n n ) SCH-REC@ {: r:^ :}
   r SCH.TAG @  r SCH.A @  r SCH.B @  r SCH.C @ ;

: SAME? ( n n n n n -- bool ) {: id:n tag:n a:n b:n c:n :}
   id NODE-CONTENT {: t:n x:n y:n z:n :}
   t tag <> IF RES-FALSE EXIT THEN
   t x y z BARE {: x0:n y0:n z0:n :}
   tag a b c BARE {: x1:n y1:n z1:n :}
   x0 x1 <>  y0 y1 <> or  z0 z1 <> or IF RES-FALSE EXIT THEN
   t x y z SPAN drop {: s0:n :}
   tag a b c SPAN {: s1:n k:n :}
   k 0 ?do s0 i + P-ROOT@ s1 i + P-ROOT@ <> IF RES-FALSE unloop EXIT THEN loop
   RES-TRUE ;

\ The content index: a bucket holds its hash's newest node, a node's link the
\ next older one, 0 ending either. Scratch: no image holds it.
TABLE-BASE SCX-B-P   SCRATCH-VARIABLE SCX-SLOTS   \ buckets, a power of two
TABLE-BASE SCX-L-P   SCRATCH-VARIABLE SCX-LCAP    \ links, by node id
SCRATCH-VARIABLE SCX-HI   \ the SCH-N the chains hold, 0 for none
SCRATCH-VARIABLE SCX-AT   \ the node store's address then

: SCX-BKT ( n n n n -- ^n )
   CONTENT-HASH SCX-SLOTS @ 1 - and cells SCX-B-P @ + ;
: SCX-LINK ( n -- ^n ) cells SCX-L-P @ + ;

: SCX-PUSH ( n -- ) {: id:n :}
   id NODE-CONTENT SCX-BKT {: b:^ :}
   b @ id SCX-LINK !  id b ! ;

: SCX-FITS? ( -- bool ) SCX-LCAP @ SCH-CAP >=  SCX-SLOTS @ SCH-CAP 2 * >= and ;

: SCX-BUILD ( -- )
   1 BEGIN dup SCH-CAP 2 * < WHILE 2 * REPEAT {: need:n :}
   SCX-B-P SCX-SLOTS need 1 ARENA-ENTRIES-ENSURE
   SCX-L-P SCX-LCAP SCH-CAP 1 ARENA-ENTRIES-ENSURE
   SCX-B-P @ 0 SCX-SLOTS @ ARENA-CELLS-ZERO
   SCH-N @ 1 ?do i SCX-PUSH loop
   SCH-N @ SCX-HI !  SCH-BASE PTR>N SCX-AT ! ;

: SCX-CURRENT? ( -- bool )
   SCX-HI @ SCH-N @ =  SCX-AT @ SCH-BASE PTR>N = and  SCX-FITS? and ;

: SCX-FIND ( n n n n -- n ) {: tag:n a:n b:n c:n :}   \ 0 for none
   tag a b c SCX-BKT @
   BEGIN dup 0 <> WHILE
      dup tag a b c SAME? IF EXIT THEN
      SCX-LINK @
   REPEAT ;

\ Unchains the nodes from n up, newest first, so each is its bucket's head.
: SCX-RETIRE ( n -- ) {: n:n :}
   SCX-CURRENT? 0=  n SCH-N @ > or IF 0 SCX-HI ! EXIT THEN
   SCH-N @ 1 - BEGIN dup n 1 max >= WHILE
      dup SCX-LINK @  over NODE-CONTENT SCX-BKT !
      1 -
   REPEAT drop
   n SCX-HI ! ;

\ The roots a shared node was given go back when they top the store: a caller
\ lays the roots it gives a node for that node alone, just before it.
: GIVE-BACK ( n n n n -- ) SPAN {: s:n k:n :}
   k 0= IF EXIT THEN
   s k + SCH-ROOT-N @ <> IF EXIT THEN
   s SCH-ROOT-N @ SCH-ROOT-SCRUB
   s SCH-ROOT-N ! ;

: SCHEMA-NEW ( n n n n -- n ) {: tag:n a:n b:n c:n :}
   WRITE-WINDOW-CK
   TRANSIENT-MODE? IF tag a b c LAY EXIT THEN
   SCX-CURRENT? 0= IF SCX-BUILD THEN
   tag a b c SCX-FIND {: old:n :}
   old 0 <> IF tag a b c GIVE-BACK old EXIT THEN
   tag a b c LAY {: id:n :}
   SCX-FITS? 0= IF SCX-BUILD id EXIT THEN
   id SCX-PUSH  SCH-N @ SCX-HI !  SCH-BASE PTR>N SCX-AT !
   id ;

: SCHEMA-PARAM ( n -- n )
   dup 0 < IF
      s" SCHEMA-PARAM" s" a negative parameter index"
      s" pass a parameter index of 0 or more" SCHEMA-BAD
   THEN
   SCH-PARAM swap 0 0 SCHEMA-NEW ;
: SCHEMA-CON ( n -- n )
   SCH-CON swap 0 0 SCHEMA-NEW ;
: SCHEMA-APP ( n n n -- n )
   {: fam:n start:n count:n :}
   count 0 < IF
      count s" SCHEMA-APP" s" a negative argument count"
      s" pass an argument count of 0 or more" SCHEMA-BAD
   THEN
   start s" SCHEMA-APP" KEEP-CK
   \ A nullary application (`fam<>`) has an empty argument range: start 0,
   \ as for SCHEMA-ROW.
   SCH-APP fam count 0= IF 0 ELSE start THEN count SCHEMA-NEW ;

: SCHEMA-TAG@ ( n -- n ) SCH-REC@ SCH.TAG @ ;
: SCHEMA-A@ ( n -- n ) SCH-REC@ SCH.A @ ;
: SCHEMA-B@ ( n -- n ) SCH-REC@ SCH.B @ ;
: SCHEMA-C@ ( n -- n ) SCH-REC@ SCH.C @ ;

: SCHEMA-PARAM? ( n -- bool ) SCHEMA-TAG@ SCH-PARAM = ;
: SCHEMA-CON? ( n -- bool ) SCHEMA-TAG@ SCH-CON = ;
: SCHEMA-APP? ( n -- bool ) SCHEMA-TAG@ SCH-APP = ;

\ --- schema-root pool: a flat, growable list of node ids that SUMV variants and
\ product fields reference as contiguous [start,start+count) ranges.

\ The oldest root holding each persistent node, so the fields of one content
\ share a root. Scratch: no image holds it.
TABLE-BASE SRX-P   SCRATCH-VARIABLE SRX-CAP   \ by node id: its root + 1, 0 for none
SCRATCH-VARIABLE SRX-AT   \ the root store's address when it was current

: SRX-SLOT ( n -- ^n ) cells SRX-P @ + ;

\ The root SRX holds for node, -1 when no live root holds the node there.
: SRX@ ( n -- n ) {: node:n :}
   node SRX-SLOT @ 1 - {: r:n :}
   r 0 < IF -1 EXIT THEN
   r SCH-ROOT-N @ >= IF -1 EXIT THEN
   r P-ROOT@ node <> IF -1 EXIT THEN
   r ;

: SRX-NOTE ( n n -- ) {: node:n idx:n :}
   node SRX@ 0 >= IF EXIT THEN
   idx 1 + node SRX-SLOT ! ;

: SRX-BUILD ( -- )
   SRX-P SRX-CAP SCH-CAP 1 ARENA-ENTRIES-ENSURE
   SRX-P @ 0 SRX-CAP @ ARENA-CELLS-ZERO
   SCH-ROOT-N @ 0 ?do i P-ROOT@ i SRX-NOTE loop
   SCH-ROOT-BASE PTR>N SRX-AT ! ;

: SRX-CURRENT? ( -- bool )
   SRX-AT @ SCH-ROOT-BASE PTR>N =  SRX-CAP @ SCH-CAP >= and ;

: SCHEMA-ROOT+ ( n -- n ) {: node:n :}
   WRITE-WINDOW-CK
   node s" SCHEMA-ROOT+" KEEP-CK
   TRANSIENT-MODE? IF node T-ROOT+ EXIT THEN
   SRX-CURRENT? {: kept:bool :}
   SCH-ROOT-ENSURE
   SCH-ROOT-N @ {: idx:n :}
   node idx cells SCH-ROOT-BASE + !
   idx 1 + SCH-ROOT-N !
   kept IF node idx SRX-NOTE  SCH-ROOT-BASE PTR>N SRX-AT ! THEN
   idx ;

\ A root holding node for a field: the oldest that holds it, else a new one.
: SCHEMA-FIELD-ROOT ( n -- n ) {: node:n :}
   TRANSIENT-MODE? IF node SCHEMA-ROOT+ EXIT THEN
   node s" SCHEMA-FIELD-ROOT" KEEP-CK
   SRX-CURRENT? 0= IF SRX-BUILD THEN
   node SRX@ dup 0 >= IF EXIT THEN drop
   node SCHEMA-ROOT+ ;
: SCHEMA-ROOT@ ( n -- n ) {: idx:n :}
   idx TRANSIENT-BASE >= IF idx T-ROOT@ EXIT THEN
   idx P-ROOT@ ;
\ The index the next SCHEMA-ROOT+ answers, in the mode's region.
: SCHEMA-ROOT-N@ ( -- n )
   TRANSIENT-MODE? IF SCH-T-ROOT-N @ TRANSIENT-BASE + EXIT THEN
   SCH-ROOT-N @ ;

\ Transient mode, for the nodes a definition being built is given.
: TRANSIENT-ON ( -- ) 1 SCH-MODE ! ;
: TRANSIENT-OFF ( -- ) 0 SCH-MODE ! ;

\ A parameter node no other transient node holds, so each family a definer
\ applies has its own parameters.
: FRESH-PARAM ( -- n )
   SCH-T-PARAM-N @ {: i:n :}
   i 1 + SCH-T-PARAM-N !
   i SCHEMA-PARAM ;

\ A load takes the mark as it starts and releases back to it as it ends, so
\ the nodes, roots and parameters a load made last only until it ends, while
\ those its loader made stay live through it.
: TRANSIENT-MARK ( -- n n n ) SCH-T-N @  SCH-T-ROOT-N @  SCH-T-PARAM-N @ ;

\ An empty region gives its records back.
: TRANSIENT-RELEASE ( n n n -- ) {: nodes:n roots:n params:n :}
   nodes SCH-T-N !  roots SCH-T-ROOT-N !  params SCH-T-PARAM-N !
   nodes 0= IF SCH-T-P SCH-T-CAP SCH-REC CELL / ARENA-ENTRIES-RELEASE THEN
   roots 0= IF SCH-T-ROOT-P SCH-T-ROOT-CAP 1 ARENA-ENTRIES-RELEASE THEN ;

\ --- SCH-ROW effect-side node: one ordered row of schema element type nodes,
\ referenced by [start, start+count) contiguous schema roots. An empty side has
\ count 0. SCH-ROW nodes never stand alone as a payload element — only SCH-QUOT
\ reaches them (as its four side roots), and PF-NODE-KIND? walks into them there.
: SCHEMA-NODE-OK? ( n -- bool ) NODE-LIVE? ;
\ A row over [start,start+count) element roots, MASK marking the borrowed (`&`)
\ ones counted from its top element.
: SCHEMA-ROW-LENT ( n n n -- n ) {: start:n count:n mask:n :}
   count 0 < IF
      count s" SCHEMA-ROW" s" a negative element count"
      s" pass an element count of 0 or more" SCHEMA-BAD
   THEN
   start s" SCHEMA-ROW" KEEP-CK
   \ An empty row names no root: start 0 is the same whatever an earlier file
   \ left.
   SCH-ROW count 0= IF 0 ELSE start THEN count mask SCHEMA-NEW ;
: SCHEMA-ROW ( n n -- n ) 0 SCHEMA-ROW-LENT ;
: SCHEMA-ROW? ( n -- bool ) SCHEMA-TAG@ SCH-ROW = ;
: SCHEMA-ROW-START@ ( n -- n ) SCHEMA-A@ ;
: SCHEMA-ROW-COUNT@ ( n -- n ) SCHEMA-B@ ;
: SCHEMA-ROW-ELEM@ ( n n -- n ) {: node:n i:n :}   \ i-th element type node of the row
   node SCHEMA-ROW-START@ i + SCHEMA-ROOT@ ;
: SCHEMA-ROW-OK? ( n -- bool )                     \ live SCH-ROW node (no die on nil/oob)
   dup SCHEMA-NODE-OK? IF SCHEMA-ROW? ELSE drop RES-FALSE THEN ;
: SCHEMA-ROW-LENT@ ( n -- n ) SCHEMA-C@ ;

\ --- SCH-QUOT quotation payload node: the checker's quotation effect sides (din,
\ dout, rin, rout) as four SCH-ROW roots, so a schema can carry a quotation-typed
\ argument. A side that is not a live SCH-ROW node is rejected.

: QUOT-SIDE-CK ( n -- ) {: side:n :}
   side s" SCHEMA-QUOT" KEEP-CK
   side SCHEMA-ROW-OK? IF EXIT THEN
   side s" SCHEMA-QUOT" s" a side that is not a live row node"
   s" pass four sides `SCHEMA-ROW` made" SCHEMA-BAD ;

\ The four sides, whether there is a return clause, and the stated facts. A holds
\ the facts, ORed with 1 when there is a return clause: no fact uses bit 0.
: SCHEMA-QUOT ( n n n n bool n -- n )
   {: din:n dout:n rin:n rout:n hasr:bool facts:n :}
   din QUOT-SIDE-CK  dout QUOT-SIDE-CK  rin QUOT-SIDE-CK  rout QUOT-SIDE-CK
   din SCHEMA-ROOT+ {: start:n :}          \ first side root; dout/rin/rout follow contiguously
   dout SCHEMA-ROOT+ drop
   rin SCHEMA-ROOT+ drop
   rout SCHEMA-ROOT+ drop
   SCH-QUOT  hasr IF facts 1 or ELSE facts THEN  start SCH-QUOT-ROWS SCHEMA-NEW ;

: SCHEMA-QUOT? ( n -- bool ) SCHEMA-TAG@ SCH-QUOT = ;
: SCHEMA-QUOT-HASR@ ( n -- bool ) SCHEMA-A@ 1 and 0 <> ;
: SCHEMA-QUOT-FACTS@ ( n -- n ) SCHEMA-A@ 1 invert and ;
: SCHEMA-QUOT-ROW@ ( n n -- n ) {: node:n i:n :}    \ i-th effect side's SCH-ROW node
   node SCHEMA-B@ i + SCHEMA-ROOT@ ;
: SCHEMA-QUOT-DIN@ ( n -- n ) 0 SCHEMA-QUOT-ROW@ ;
: SCHEMA-QUOT-DOUT@ ( n -- n ) 1 SCHEMA-QUOT-ROW@ ;
: SCHEMA-QUOT-RIN@ ( n -- n ) 2 SCHEMA-QUOT-ROW@ ;
: SCHEMA-QUOT-ROUT@ ( n -- n ) 3 SCHEMA-QUOT-ROW@ ;

\ The effect with no inputs and no outputs.
: EMPTY-EFFECT ( -- n )
   0 0 SCHEMA-ROW {: row:n :}
   row row row row RES-FALSE 0 SCHEMA-QUOT ;

\ Row with node after its elements, unmarked, the row's marks one element deeper.

: SIDE+ ( n n -- n ) {: row:n node:n :}
   row SCHEMA-ROW-COUNT@ {: k:n :}
   SCHEMA-ROOT-N@ {: start:n :}
   k 0 ?do row i SCHEMA-ROW-ELEM@ SCHEMA-ROOT+ drop loop
   node SCHEMA-ROOT+ drop
   start k 1 +  row SCHEMA-ROW-LENT@ 1 lshift  SCHEMA-ROW-LENT ;

\ Effect EFF with NODE as its new top input.
: EFFECT-IN ( n n -- n ) {: eff:n node:n :}
   eff SCHEMA-QUOT-DIN@ node SIDE+  eff SCHEMA-QUOT-DOUT@
   eff SCHEMA-QUOT-RIN@  eff SCHEMA-QUOT-ROUT@
   eff SCHEMA-QUOT-HASR@ eff SCHEMA-QUOT-FACTS@ SCHEMA-QUOT ;

\ Effect EFF with NODE as its new top output.
: EFFECT-OUT ( n n -- n ) {: eff:n node:n :}
   eff SCHEMA-QUOT-DIN@  eff SCHEMA-QUOT-DOUT@ node SIDE+
   eff SCHEMA-QUOT-RIN@  eff SCHEMA-QUOT-ROUT@
   eff SCHEMA-QUOT-HASR@ eff SCHEMA-QUOT-FACTS@ SCHEMA-QUOT ;

\ --- SCH-PTR: a `^T` variant payload element.
: SCHEMA-PTR ( n -- n )
   dup s" SCHEMA-PTR" KEEP-CK
   SCH-PTR swap 0 0 SCHEMA-NEW ;
: SCHEMA-PTR? ( n -- bool ) SCHEMA-TAG@ SCH-PTR = ;

\ --- SCH-XT: an `xt`, the opaque token `'` pushes.
: SCHEMA-XT ( -- n ) SCH-XT 0 0 0 SCHEMA-NEW ;
: SCHEMA-XT? ( n -- bool ) SCHEMA-TAG@ SCH-XT = ;

\ A schema mark: the counts a scope's or a load's cut moves back. A cut retires
\ the nodes past them; later nodes reuse the ids.

0 cells constant SCHRB.N-OFF
1 cells constant SCHRB.ROOTN-OFF

2 cells constant SCH-RBF-REC

: SCHRB.N ( ^a -- ^a ) SCHRB.N-OFF + ;
: SCHRB.ROOTN ( ^a -- ^a ) SCHRB.ROOTN-OFF + ;

\ ---- rewind to a recorded pair ----------------------------------------------
\ Every place that lowers the schema counts comes through REWIND, which scrubs
\ the retired nodes and roots. SCHEMA-RESET runs at load, before REWIND
\ exists, and scrubs itself.

: REWIND ( n n -- ) {: n:n rootn:n :}
   n SCX-RETIRE
   n SCH-N @ SCH-SCRUB
   rootn SCH-ROOT-N @ SCH-ROOT-SCRUB
   n SCH-N !
   rootn SCH-ROOT-N ! ;

\ The schema counts' mark, an SCH-RBF-REC at r.
: SCH-MARK ( ^n -- ) {: r:^ :}
   SCH-N @ r SCHRB.N !
   SCH-ROOT-N @ r SCHRB.ROOTN ! ;

: SCH-CUT ( ^n -- ) {: r:^ :}
   r SCHRB.N @ r SCHRB.ROOTN @ REWIND ;

;package
