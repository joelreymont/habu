\ check-term.f - CHECK-TERM owns term cells, quotation facts and the family ids.
\ A term read through the wrong plane would bind another variable.

package CHECK-TERM

EXPORT CHECK-BASE:T-VAR
EXPORT CHECK-BASE:S-ROW
EXPORT CHECK-BASE:T-FORALL
EXPORT CHECK-BASE:T-BVAR
EXPORT CHECK-BASE:T-SCOPE
EXPORT CHECK-BASE:T-PLACE
EXPORT CHECK-BASE:R-PLACE
EXPORT CHECK-BASE:TAG-MASK
EXPORT CHECK-BASE:REG-GROW1
EXPORT CHECK-BASE:ARENA-ENTRIES-ENSURE
EXPORT CHECK-BASE:ARENA-BYTES-ENSURE
EXPORT CHECK-BASE:ARENA-ENTRIES-RELEASE
EXPORT CHECK-BASE:SCRATCH-OPEN
EXPORT ARENA-PAGES:ARENA-ALLOC-BYTES-FOR
EXPORT ARENA-PAGES:ARENA-BYTES-GROW
EXPORT POINTER-STORAGE:OPTION-CELL

EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:xt!
EXPORT CHECKER-REG:SCRATCH{
EXPORT CHECKER-REG:}SCRATCH
EXPORT POINTER-STORAGE:ADDRESS-SLOTS
EXPORT POINTER-STORAGE:PERSISTED-ADDRESS-SLOTS
EXPORT POINTER-STORAGE:PERSISTED-OPTION-SLOTS
EXPORT POINTER-STORAGE:PTR-TABLE-BASE
EXPORT POINTER-STORAGE:TABLE-BASE
EXPORT POINTER-STORAGE:TABLE-BASES
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT POINTER-STORAGE:PERSISTED-OPTION-CELL

\ TVT, RVT and the VRC, VRI, EC and EI planes store logical values plus one:
\ zero means UNBOUND, so fresh memory reads unbound and a grow fills nothing.
\ A saved program starts with none: the planes and TV-CAP are scratch, so
\ TV-ENSURE takes the arena on first use.
8 constant MAXTV-INIT
31 constant TV-PLANES
8 constant LINE-CELLS            \ cells in a 64-byte cache line
$7FFFFFFFFFFFFFFF TV-PLANES CELL * / 2 LINE-CELLS * - constant TV-MAX-CAP
variable TV-CAP   TV-CAP scratch-cell-mark   0 TV-CAP !
: MAXTV ( -- n ) TV-CAP @ ;

\ TVK-RAW marks a var minted by a raw storage definer
\ (here , create variable) or by a constant whose value's type is unknown: it
\ admits only a plain scalar and never absorbs a nominal atom, arity-0 family,
\ layout or nominal-bearing pointer. TVK starts at TVK-ANY (zero) when FRESH mints
\ the var; stored effect records (EN.B on var nodes) keep it in an image.
TABLE-BASE TVT-P     TABLE-BASE RVT-P
TABLE-BASE VRC-TV-P  TABLE-BASE VRC-RV-P   TABLE-BASE VRI-TV-P  TABLE-BASE VRI-RV-P
TABLE-BASE EC-TV-P   TABLE-BASE EC-RV-P    TABLE-BASE EI-TV-P   TABLE-BASE EI-RV-P
TABLE-BASE TVK-P
TABLE-BASE NSCOPE-P   \ orthogonal storage restriction for type and row vars
TABLE-BASE NLINEAR-P  \ why a type var takes no linear value (NLINEAR-WHY)
TABLE-BASE TVP-P      \ how a type var was bound (TV-BIND)
TABLE-BASE QCON-IDS-P   TABLE-BASE QCON-KINDS-P
TABLE-BASE QCON-RIDS-P  TABLE-BASE QCON-NLIN-P
TABLE-BASE QCON-SEEN-P   \ a taint row reached the var before its contract was taken
\ A var E-I-TV minted: its record's offset + 1 (0 for none) and its id there.
TABLE-BASE TVO-P  TABLE-BASE TVI-P
\ A var's letter, the one its signature or stored effect names it by; 0 for none.
TABLE-BASE TVS-P
\ The letter E-LET-PLAN gives a var of the effect being stored, plus one; 0 for none.
TABLE-BASE EC-LET-P
\ One plus the trail index of a var's latest standing TVT entry; with none
\ standing, 0 or one plus the index of an entry since dropped.
TABLE-BASE TVT-AT-P
\ The OLDR-GEN of the latest REACH-OLD that reached the var or row id.
TABLE-BASE OLDR-P
\ The NW-GEN of the latest NEWEST* epoch that found the var or row id unbound.
TABLE-BASE NWR-P
\ A var or row id's age (AGE@), kept as its id less the age, so a zero cell reads as the id.
TABLE-BASE AGE-P
\ The FOUND-GEN at which TYPE-KEY* last found the var unbound, or a rename passed it on.
TABLE-BASE FOUND-P
\ A type or row var's newest place (MK-PLACE) plus one, 0 for none.
TABLE-BASE TVL-P  TABLE-BASE RVL-P
\ The LTNT-GEN of the latest taint scan whose kept entry reached the var; an
\ entry's var is minted, so the scan reads it with no TV-READY.
TABLE-BASE LTNT-SEEN-P

\ A non-empty plane spans an odd number of cache lines, so a var's cells, one
\ per plane, fall in distinct cache sets at every capacity; an empty one spans none.
: TV-STRIDE ( n -- n )
   LINE-CELLS 1 - + LINE-CELLS /  dup 0<> IF 1 or THEN  LINE-CELLS * ;
: TV-BYTES ( n -- n ) TV-STRIDE TV-PLANES * cells ;
: TV-PLANE ( ^a n n -- ^a ) {: base:^ cap:n plane:n :}
   base plane cap TV-STRIDE * cells + ;

: TV-COPY-AT ( n ^a ^a n n -- )
   {: plane:n old:^ next:^ oc:n nc:n :}
   old oc plane TV-PLANE next nc plane TV-PLANE oc ARENA-FRESH-COPY ;

: TV-PUBLISH ( ^n n -- )
   {: base:^ cap:n :}
   base cap 0 TV-PLANE TVT-P !       base cap 1 TV-PLANE RVT-P !
   base cap 2 TV-PLANE VRC-TV-P !    base cap 3 TV-PLANE VRC-RV-P !
   base cap 4 TV-PLANE VRI-TV-P !    base cap 5 TV-PLANE VRI-RV-P !
   base cap 6 TV-PLANE EC-TV-P !     base cap 7 TV-PLANE EC-RV-P !
   base cap 8 TV-PLANE EI-TV-P !     base cap 9 TV-PLANE EI-RV-P !
   base cap 10 TV-PLANE TVK-P !
   base cap 11 TV-PLANE NSCOPE-P !
   base cap 12 TV-PLANE QCON-IDS-P !
   base cap 13 TV-PLANE QCON-KINDS-P !
   base cap 14 TV-PLANE QCON-RIDS-P !
   base cap 15 TV-PLANE TVP-P !
   base cap 16 TV-PLANE NLINEAR-P !
   base cap 17 TV-PLANE QCON-NLIN-P !
   base cap 18 TV-PLANE TVO-P !
   base cap 19 TV-PLANE TVI-P !
   base cap 20 TV-PLANE TVS-P !
   base cap 21 TV-PLANE EC-LET-P !
   base cap 22 TV-PLANE QCON-SEEN-P !
   base cap 23 TV-PLANE TVT-AT-P !
   base cap 24 TV-PLANE OLDR-P !
   base cap 25 TV-PLANE TVL-P !      base cap 26 TV-PLANE RVL-P !
   base cap 27 TV-PLANE NWR-P !
   base cap 28 TV-PLANE LTNT-SEEN-P !
   base cap 29 TV-PLANE AGE-P !
   base cap 30 TV-PLANE FOUND-P !
   cap TV-CAP ! ;


: TV-GROW-CAP ( n -- n ) {: need:n :}
   need MAXTV-INIT max
   TV-CAP @ TV-MAX-CAP 2 / <= IF TV-CAP @ 2 * max THEN ;

: TV-GROW ( n -- ) {: need:n :}
   need TV-GROW-CAP {: nc:n :}
   TV-CAP @ {: oc:n :}
   nc TV-BYTES ARENA-ALLOC {: next:^ :}
   oc 0 > IF
      0 BEGIN dup TV-PLANES < WHILE
         dup TVT-P @ next oc nc TV-COPY-AT
         1 +
      REPEAT drop
   THEN
   TVT-P @ oc TV-BYTES ARENA-UNMAP
   next nc TV-PUBLISH ;

: TV-ENSURE ( n -- ) {: need:n :}
   need TV-CAP @ <= IF EXIT THEN
   need TV-GROW ;

: TV-ENSURE-MAX ( n n -- ) {: tvn:n rvn:n :}
   tvn rvn max TV-ENSURE ;

: TV-READY ( -- ) 1 TV-ENSURE ;
: TVT ( -- ^n ) TV-READY TVT-P @ ;       : RVT ( -- ^n ) TV-READY RVT-P @ ;
: TVK ( -- ^n ) TV-READY TVK-P @ ;
: TVO ( -- ^n ) TV-READY TVO-P @ ;       : TVI ( -- ^n ) TV-READY TVI-P @ ;
: TVS ( -- ^n ) TV-READY TVS-P @ ;       : EC-LET ( -- ^n ) TV-READY EC-LET-P @ ;
: TVL ( -- ^n ) TV-READY TVL-P @ ;       : RVL ( -- ^n ) TV-READY RVL-P @ ;
: NSCOPE ( -- ^n ) TV-READY NSCOPE-P @ ;
: TVP ( -- ^n ) TV-READY TVP-P @ ;
: TVT-AT ( -- ^n ) TV-READY TVT-AT-P @ ;
: OLDR ( -- ^n ) TV-READY OLDR-P @ ;
: NWR ( -- ^n ) TV-READY NWR-P @ ;
\ Var or row id's age; the id is minted, so the planes are mapped. It takes no branch, so T0 copies
\ it into each caller.
: AGE@ ( n -- n ) dup cells AGE-P @ + @ - ;
SCRATCH{
\ The generation FOUND-P marks and FOUND-STAMP facts are kept at; 0 before its first move.
variable FOUND-GEN
}SCRATCH
\ Var id's found mark; the id is minted, so the planes are mapped. They take no branch, so T0 copies
\ them into each caller.
: FOUND! ( n -- ) FOUND-GEN @ swap cells FOUND-P @ + ! ;
: FOUND? ( n -- bool ) cells FOUND-P @ + @ FOUND-GEN @ = ;
: QCON-IDS ( -- ^n ) TV-READY QCON-IDS-P @ ;
: QCON-KINDS ( -- ^n ) TV-READY QCON-KINDS-P @ ;
: QCON-RIDS ( -- ^n ) TV-READY QCON-RIDS-P @ ;
: QCON-NLIN ( -- ^n ) TV-READY QCON-NLIN-P @ ;
: QCON-SEEN ( -- ^n ) TV-READY QCON-SEEN-P @ ;
\ NSCOPE cell: 0 takes any scope; NS-KEPT none, on a block var a type keeping its quotation;
\ NS-HELD what a word with no body takes (NO-SCOPE?*); NS-LEFT a block only the run judges.
-1 constant NS-KEPT
1 constant NS-LEFT
2 constant NS-HELD
: NSCOPE-OF ( n -- n ) cells NSCOPE + @ ;
: NSCOPE-SET ( n n -- ) {: state:n id:n :} state id cells NSCOPE + ! ;
: NSCOPE@ ( n -- bool ) NSCOPE-OF 0 <> ;
: NSCOPE! ( n -- ) NS-KEPT swap NSCOPE-SET ;
: NLINEAR ( -- ^n ) TV-READY NLINEAR-P @ ;
\ A var's NLINEAR cell: 0 takes any type. MD-STORED-LINEAR binds only a type a
\ cast's stored position may name; a taint row's reason binds no linear value.
68 constant MD-STORED-LINEAR \ a type bound to a stored type variable may hold a linear value (STORED-TAKES?, TV-HOLD! STORED-TERM-HIT)
: NLINEAR-WHY ( n -- n ) cells NLINEAR + @ ;
: NLINEAR@ ( n -- bool ) NLINEAR-WHY 0 <> ;
: NLINEAR! ( n n -- ) {: why:n id:n :} why id cells NLINEAR + ! ;
\ TVP bits: bound from a provided side; as the first term, so it moves down;
\ by a strict pair or none, so it stays; by a literal, its CP-NUM? fact from bit 16.
1 constant TVP-PROV   2 constant TVP-DOWN   4 constant TVP-FIX   8 constant TVP-LIT
16 constant TVP-TURN-UP   32 constant TVP-TURN-DOWN
: TV-HOW ( n -- n ) cells TVP + @ ;
: TV-PROV? ( n -- bool ) TV-HOW TVP-PROV and 0 <> ;
: VRC-TV ( -- ^n ) TV-READY VRC-TV-P @ ; : VRC-RV ( -- ^n ) TV-READY VRC-RV-P @ ;
: VRI-TV ( -- ^n ) TV-READY VRI-TV-P @ ; : VRI-RV ( -- ^n ) TV-READY VRI-RV-P @ ;
: EC-TV ( -- ^n ) TV-READY EC-TV-P @ ;   : EC-RV ( -- ^n ) TV-READY EC-RV-P @ ;
: EI-TV ( -- ^n ) TV-READY EI-TV-P @ ;   : EI-RV ( -- ^n ) TV-READY EI-RV-P @ ;

0 constant TVK-ANY
1 constant TVK-RAW
2 constant RVK-QUOT  \ implicit callback tail: fixed window when compared as a value
3 constant RVK-INFERRED  \ literal tail: fresh per call, extensible to a declared window
\ The two BASE-ADDRESS pointees: a pointer that is not the address of anything.
\
\ TVK-NULL is `NULL-PTR`. Fenced in value position, permissive inside a pointee:
\ `^thing NULL-PTR =`, `NULL-PTR X !` and `NULL-PTR 0=` each bind the pointee
\ inside a `^`, and the null is the one address all of them mean literally.
\ Nothing read through it is a nominal identity or an address.
\
\ TVK-DBASE is `data-base`, the start of the running task's DATA region, fenced
\ at every pointee depth: a cell reached from DATA holds a plain value at any
\ depth.
4 constant TVK-NULL
5 constant TVK-DBASE
\ TVK-OFF: provenance of a pointer stepped by an offset, not a fence: a stepped
\ null is a computed address, and a stepped pointer addresses no whole value.
6 constant TVK-OFF
7 constant TVK-SCOPE   \ a non-value scope parameter, never an allocation identity
8 constant TVK-REGION  \ a rigid allocation domain, never a value or scope
9 constant TVK-CELL    \ a declared or fetched physical cell; cannot later become wide
\ TVK-BASE-ONLY is a pattern, not a fence: the base operand of a pointer-distance
\ row. It binds only the pointee of a base address (BASE-KIND?) and rejects
\ every other term, so that row matches
\ `X NULL-PTR -` without equating X's pointee with the null's: a distance reads
\ no storage. It never outlives its row: RAW-BLOCK? either binds it into the
\ base address's class or raises it to that class's kind, and TRY-EFF fails the
\ row when it did neither.
10 constant TVK-BASE-ONLY
global
\ TVK-STORED: any stored type, a wide record included, for a variable met only
\ in stored positions; a one-cell use meets it away, a step makes it ANY.
11 constant TVK-STORED
private
\ TVK-ADDR: the pointee of a row that reads, writes and sizes nothing through
\ the pointer, so any type, any family included; an inferred signature keeps it.
12 constant TVK-ADDR
\ TVK-MOVED: a var moved at one cell, a signed word's or a call's copy of one:
\ it takes a one-cell layout value; any other use makes it TVK-CELL.
13 constant TVK-MOVED
\ TVK-UNSIZED: an open input's var the body only moves, or a pointee `@` or `!`
\ reaches through such a var or its address, its width open: it takes the whole
\ value the body or the literal's consumer names.
14 constant TVK-UNSIZED
\ TVK-NOMINAL: a var `=` compares by identity; NOMINAL-TAKES? says what it takes.
\ Its facts tag is `newtype`: `nominal` tags a control fact.
15 constant TVK-NOMINAL
\ MEM-MARK, bits 8-9 of a live or saved TVK cell: no type narrower binds the
\ var. 0 none, 1 a cell, 2 four bytes, 3 two bytes.
$300 constant MEM-MARK
\ RAW-CELL, bit 10 of a live or saved TVK cell: the var types an undeclared
\ cell's storage, moved whole, so it never binds bool, char, u16 or u32.
$400 constant RAW-CELL
\ The bits a kind change keeps.
MEM-MARK RAW-CELL or constant KIND-MARKS
: KIND-CELL ( n -- ^n ) cells TVK + ;
\ The kind in a TVK cell or a saved one, without its marks.
: KIND-OF ( n -- n ) $FF and ;
: TVK@ ( n -- n ) KIND-CELL @ KIND-OF ;
: TVK! ( n n -- )
   tuck KIND-CELL                                 \ id k c
   2dup @ KIND-OF  swap KIND-OF <> IF  rot FOUND? IF 1 FOUND-GEN +! THEN  ELSE  rot drop  THEN
   dup @ KIND-MARKS and rot or swap ! ;
: RAW-CELL? ( n -- bool ) KIND-CELL @ RAW-CELL and 0 <> ;
\ Marks var id a raw cell's, untrailed, as a definer's effect is built.
: RAW-CELL! ( n -- ) KIND-CELL dup @ RAW-CELL or swap ! ;
\ The least bytes the mark in TVK cell or saved kind n stands for, 0 for none.
: MARK>BYTES ( n -- n )
   8 rshift 3 and  dup 1 = IF drop CELL EXIT THEN
   dup 2 = IF drop 4 EXIT THEN
   3 = IF 2 ELSE 0 THEN ;
\ The mark bits for a least size of 0, 2, 4 or CELL bytes.
: BYTES>MARK ( n -- n )
   dup CELL = IF drop $100 EXIT THEN
   dup 4 = IF drop $200 EXIT THEN
   2 = IF $300 ELSE 0 THEN ;
\ The least bytes var id is stored in: 0, 2, 4 or CELL.
: MEM-BYTES ( n -- n ) KIND-CELL @ MARK>BYTES ;
\ Sets var id's least stored size to bytes, untrailed.
: MEM-SET ( n n -- ) {: bytes:n id:n :}
   id KIND-CELL dup @ MEM-MARK invert and  bytes BYTES>MARK or  swap ! ;
: TVO@ ( n -- n ) cells TVO + @ ;
: TVO! ( n n -- ) cells TVO + ! ;
: TVI@ ( n -- n ) cells TVI + @ ;
: TVI! ( n n -- ) cells TVI + ARENA-CELL! ;
: TVS@ ( n -- n ) cells TVS + @ ;
: TVS! ( n n -- ) cells TVS + ! ;
: TVK-RAW? ( n -- bool ) TVK@ TVK-RAW = ;
: BASE-KIND? ( n -- bool )
   dup TVK-NULL = swap TVK-DBASE = or ;
: ANY-KIND? ( n -- bool )
   dup TVK-ANY = over TVK-STORED = or swap TVK-ADDR = or ;
\ Permanent (untrailed) marks for build-time contexts (prim and signature build,
\ freshening); unification uses the trailed TVK-RAISE-TO.
: TVK-RAW! ( n -- ) TVK-RAW swap TVK! ;
: TVK-NULL! ( n -- ) TVK-NULL swap TVK! ;
: TVK-DBASE! ( n -- ) TVK-DBASE swap TVK! ;
: TVK-OFF! ( n -- ) TVK-OFF swap TVK! ;
: TVK-SCOPE! ( n -- ) TVK-SCOPE swap TVK! ;
: TVK-REGION! ( n -- ) TVK-REGION swap TVK! ;
: TVK-CELL! ( n -- ) TVK-CELL swap TVK! ;
: TVK-BASE-ONLY! ( n -- ) TVK-BASE-ONLY swap TVK! ;
: TVK-STORED! ( n -- ) TVK-STORED swap TVK! ;
: TVK-ADDR! ( n -- ) TVK-ADDR swap TVK! ;
: TVK-MOVED! ( n -- ) TVK-MOVED swap TVK! ;
: TVK-NOMINAL! ( n -- ) TVK-NOMINAL swap TVK! ;
: TVK-UNSIZED! ( n -- ) TVK-UNSIZED swap TVK! ;
: MOVE-KIND? ( n -- bool ) dup TVK-MOVED = swap TVK-UNSIZED = or ;
\ The kind an effect stores: an UNSIZED var nothing named is one cell.
: PUBLISH-KIND ( n -- n ) dup TVK-UNSIZED = IF drop TVK-MOVED THEN ;
\ The kind var id's effect node saves, its marks included.
: SAVED-KIND ( n -- n ) {: id:n :}
   id TVK@ PUBLISH-KIND  id KIND-CELL @ KIND-MARKS and or ;

\ A meet keeps the stricter of ADDR < STORED < ANY < CELL < NOMINAL < NULL <
\ DBASE < RAW. Row kinds rank 0: no row var meets a type var.
: TVK-RANK ( n -- n )
   dup TVK-RAW = IF drop 5 EXIT THEN
   dup TVK-DBASE = IF drop 4 EXIT THEN
   dup TVK-NULL = IF drop 3 EXIT THEN
   dup TVK-NOMINAL = IF drop 2 EXIT THEN
   dup TVK-STORED = IF drop -1 EXIT THEN
   dup TVK-ADDR = IF drop -2 EXIT THEN
   dup TVK-CELL = swap MOVE-KIND? or IF 1 EXIT THEN
   0 ;
: MOVED>CELL ( n -- n ) dup MOVE-KIND? IF drop TVK-CELL THEN ;
\ Two UNSIZED meet as UNSIZED and two move kinds as MOVED; a move kind meets
\ any other kind as CELL does.
: TVK-MEET ( n n -- n ) {: m1:n m2:n :}
   m1 TVK-UNSIZED = m2 TVK-UNSIZED = and IF TVK-UNSIZED EXIT THEN
   m1 MOVE-KIND? m2 MOVE-KIND? and IF TVK-MOVED EXIT THEN
   m1 MOVED>CELL m2 MOVED>CELL {: k1:n k2:n :}
   k1 TVK-SCOPE = k2 TVK-SCOPE = or IF TVK-SCOPE EXIT THEN
   k1 TVK-REGION = k2 TVK-REGION = or IF TVK-REGION EXIT THEN
   k1 TVK-OFF = k2 TVK-RANK 0 < and  k2 TVK-OFF = k1 TVK-RANK 0 < and  or IF
      TVK-ANY EXIT
   THEN
   k1 TVK-OFF = IF k2 TVK-NULL = IF TVK-DBASE ELSE k2 THEN EXIT THEN
   k2 TVK-OFF = IF k1 TVK-NULL = IF TVK-DBASE ELSE k1 THEN EXIT THEN
   k1 TVK-RANK k2 TVK-RANK >= IF k1 ELSE k2 THEN ;

: TAG TAG-MASK and ;

: PAY TAG-SHIFT rshift ;

: MK-CON TAG-SHIFT lshift ;

: MK-VAR TAG-SHIFT lshift T-VAR or ;

: MK-ROW TAG-SHIFT lshift S-ROW or ;


: RVK-QUOT? ( n -- bool ) TVK@ RVK-QUOT = ;


: RVK-QUOT! ( n -- ) RVK-QUOT swap cells TVK + ! ;

: RVK-INFERRED! ( n -- ) RVK-INFERRED swap cells TVK + ! ;

: RVK-IMPLICIT? ( n -- bool )
   dup RVK-QUOT? swap TVK@ RVK-INFERRED = or ;

: MK-QROW ( n -- n ) dup RVK-QUOT! MK-ROW ;

\ The facts tag of a kind, empty for one the type syntax decides: TVK-ANY,
\ TVK-SCOPE, TVK-REGION.
: KIND>TAG$ ( n -- str ) {: kind:n :}
   kind TVK-RAW = IF s" raw" EXIT THEN
   kind RVK-QUOT = IF s" quot" EXIT THEN
   kind RVK-INFERRED = IF s" inferred" EXIT THEN
   kind TVK-NULL = IF s" null" EXIT THEN
   kind TVK-DBASE = IF s" dbase" EXIT THEN
   kind TVK-OFF = IF s" offset" EXIT THEN
   kind TVK-CELL = IF s" cell" EXIT THEN
   kind TVK-BASE-ONLY = IF s" base-only" EXIT THEN
   kind TVK-STORED = IF s" stored" EXIT THEN
   kind TVK-ADDR = IF s" addr" EXIT THEN
   kind TVK-MOVED = IF s" moved" EXIT THEN
   kind TVK-NOMINAL = IF s" newtype" EXIT THEN
   s" " ;

: TAG>KIND ( str -- n ) {: s:str :}
   s STR:LEN 0 = IF TVK-ANY EXIT THEN
   TVK-NOMINAL 1 + 1 ?do
      i KIND>TAG$ s STR:= IF i unloop EXIT THEN
   loop
   TVK-ANY ;

64 constant MAXPTR-INIT
SCRATCH{
variable PTRN   TABLE-BASE PTRA-P   variable PTR-CAP
\ By a pointer's, stale cell's or param's tag, two cells per term of that tag: the stamp its type
\ key holds at, then the key.
TAG-MASK 1 + TABLE-BASES KEY-BASES
}SCRATCH
: PTRA ( -- ^n ) PTRA-P @ ;
: KEY-BASE ( n -- ^^n ) cells KEY-BASES + ;

: PTR-ENSURE ( n -- ) {: need:n :}
   need PTR-CAP @ <= IF exit THEN
   need PTR-CAP @ 2 * max MAXPTR-INIT max {: nc:n :}
   PTRA-P @ PTR-CAP @ cells nc cells ARENA-BYTES-GROW PTRA-P !
   T-PTR KEY-BASE @ PTR-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW  T-PTR KEY-BASE !
   nc PTR-CAP ! ;

: MK-PTR ( n -- n )
   PTRN @ 1 + PTR-ENSURE
   PTRN @ cells PTRA + !
   PTRN @ TAG-SHIFT lshift T-PTR or
   PTRN @ 1 + PTRN ! ;

: PTR>INNER PAY cells PTRA + @ ;

\ --- stale terms: the wrapper a caught throw leaves behind ---------------------
\ `stale<t>` types a cell that sat in a caught quotation's window and that some
\ throw path of that body may have overwritten: `catch` restores stack depth,
\ never contents. It wraps its old type as T-PTR wraps a pointee, so a
\ diagnostic can name the lost type. Its arena is per-definition scratch like
\ PTRA: counter reset in NEW, height saved and restored by a prim-overload
\ trial.
\ A stale row (MK-STALE-ROW) wraps a caught window's open tail, or the whole
\ output row, cells included, of a body whose rows end in two tails (RSCATCH);
\ STLC holds the catch whose success arm gives it back, 0 for a stale cell.
64 constant MAXSTALE-INIT
SCRATCH{
variable STLN   TABLE-BASE STLA-P   TABLE-BASE STLC-P   variable STL-CAP
}SCRATCH
: STLA ( -- ^n ) STLA-P @ ;
: STLC ( -- ^n ) STLC-P @ ;

: STL-ENSURE ( n -- ) {: need:n :}
   need STL-CAP @ <= IF exit THEN
   need STL-CAP @ 2 * max MAXSTALE-INIT max {: nc:n :}
   STLA-P @ STL-CAP @ cells nc cells ARENA-BYTES-GROW STLA-P !
   STLC-P @ STL-CAP @ cells nc cells ARENA-BYTES-GROW STLC-P !
   T-STALE KEY-BASE @ STL-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW  T-STALE KEY-BASE !
   nc STL-CAP ! ;

: STALE>INNER ( n -- n ) PAY cells STLA + @ ;
: STALE-ROW? ( n -- bool )
   dup TAG T-STALE <> IF drop 0 0= 0= EXIT THEN
   PAY cells STLC + @ 0 <> ;
: STALE-ROW-CATCH ( n -- n ) PAY cells STLC + @ ;

\ The one stale term the interpret row gives every cell beneath the cells it
\ knows (TOP-ROW-PAD), minted per load of the bytes (CHECKER-TOP-LOAD; a carried
\ row keeps its own) and marked in the saved row (EN-STALE EN.B), so a read of
\ such a cell is named apart from a cell `catch` left stale (STALE-WHY).
variable TOP-UNKNOWN

global
\ Why the check left a stretch or definition to the run, each with its own
\ message and help; 0 is no cause recorded.
1 constant DW-PARSER         \ a top-level word or primitive that parses with no `parses:` declaration
2 constant DW-DEFER          \ a top-level call of a deferred word
3 constant DW-PARSES         \ a top-level word whose `parses:` declaration bounds what it reads
4 constant DW-RENDERER       \ a renderer whose text no `generates:` declaration or group declares
5 constant DW-CATCH          \ a catch of a quotation only the run can tell throws
6 constant DW-TYPE           \ a type that may arrive with rendered text
7 constant DW-RENDERED       \ a word whose meaning rendered source may change
8 constant DW-ROOTS          \ a top-level call that may move the source root
9 constant DW-COUNT          \ a buffer byte count naming a constant only the run defines
10 constant DW-QUOT          \ a quotation only the run can judge: whether it is kept, or what it does
11 constant DW-TAKES         \ a type only the run can tell a word takes
12 constant DW-ZERO          \ a literal 0 only the run can tell a word divides by or throws
13 constant DW-MAYDIE        \ a token after a call only the run can tell returns
private
14 constant DW-MAYJOIN       \ a join or end of a path on which only the run can tell a call returns

64 constant MAXQE-INIT
SCRATCH{
variable QEN
TABLE-BASE QEA-P   TABLE-BASE QXDA-P   TABLE-BASE QXRA-P
TABLE-BASE QXBA-P   TABLE-BASE QXFA-P   TABLE-BASE QXGA-P   TABLE-BASE QXKA-P
TABLE-BASE QXCA-P   TABLE-BASE QXHA-P   TABLE-BASE QXOA-P   TABLE-BASE QXOR-P
TABLE-BASE QXTA-P   TABLE-BASE QXMA-P   TABLE-BASE QXPA-P
TABLE-BASE QXOG-P   \ the OCC-GEN of the walk that found nothing under each quotation
TABLE-BASE QXCPG-P   \ the TWALK-GEN of the E-COPY that last copied each quotation term
TABLE-BASE QXCPO-P   \ the node offset that copy answered
\ By a quotation's or param's tag, two cells per term of that tag: the TWALK-GEN
\ of the walk that last passed it, then the context that walk passed it with.
TAG-MASK 1 + TABLE-BASES TWALK-BASES
TABLE-BASE QXNW-P   \ two cells per quotation term: the greatest age NEWEST* found in it, the NW-GEN it holds at
TABLE-BASE QXIA-P
TABLE-BASE QXLA-P
variable QE-CAP
}SCRATCH
: QEA ( -- ^n ) QEA-P @ ;
: QXDA ( -- ^n ) QXDA-P @ ;   : QXRA ( -- ^n ) QXRA-P @ ;
\ QXBA: each quotation's block part, a type variable whose NSCOPE cell says whether it
\ may read locals; bound to a T-SCOPE term, it reads that block's.
: QXBA ( -- ^n ) QXBA-P @ ;
\ QXFA: what running each quotation adds to its runner's facts, CTL-THROW if it may
\ throw. A join or a call widens a copy; a keep or a back edge, the term itself.
: QXFA ( -- ^n ) QXFA-P @ ;
\ QXGA: the facts rule C charged each quotation term, the hands it makes when run;
\ they reach whoever hands it a value, whatever the term states.
: QXGA ( -- ^n ) QXGA-P @ ;
\ QXKA: the window cells, as a throw mask names them, that still hold their inputs when a
\ literal's body returns, or a ticked word's NORET PASS leaves in place; a
\ quotation known only by its type keeps none.
: QXKA ( -- ^n ) QXKA-P @ ;
\ QXCA: each quotation term's cap (QC-KEEPS).
: QXCA ( -- ^n ) QXCA-P @ ;
\ QXHA: three cells per quotation term, each a FLOWS index plus one, 0 for none: side 0
\ its newest flow from it, 1 into it, 2 owned by it (FLOW-HEAD).
: QXHA ( -- ^n ) QXHA-P @ ;
\ QXOA: an own term's HELD-MAKE cell while its rows are not its own yet (Q-OPEN), that negated
\ once they are; 0 for a term whose rows were always its own.
: QXOA ( -- ^n ) QXOA-P @ ;
\ QXOR: an own term's open record (COPY-REC!) plus one, 0 for none.
: QXOR ( -- ^n ) QXOR-P @ ;
\ QXTA: an own term's waiting pairs (TWINS-WAIT), QXMA: the made pairs whose got side's source
\ (Q-SOURCE) is this term (MADE+); each the TWINS index of its newest entry plus one, 0 for none.
: QXTA ( -- ^n ) QXTA-P @ ;
: QXMA ( -- ^n ) QXMA-P @ ;
\ QXPA: -1 once an own term is paired other than waiting (Q-PAIRED!), else 0.
: QXPA ( -- ^n ) QXPA-P @ ;
: QXOG ( -- ^n ) QXOG-P @ ;
: QXCPG ( -- ^n ) QXCPG-P @ ;
: QXCPO ( -- ^n ) QXCPO-P @ ;
: TWALK-BASE ( n -- ^^n ) cells TWALK-BASES + ;
: QXNW ( -- ^n ) QXNW-P @ ;
\ QXIA: the quotation each copy or instance was made from, 0 for none; a rejection of what a copy was charged names it as that quotation.
: QXIA ( -- ^n ) QXIA-P @ ;
\ QXLA: the inputs a quotation type marks borrowed (`&`), lent to the quotation for one
\ run, as a mask of input cells from the top of its data input row; 0 for none.
: QXLA ( -- ^n ) QXLA-P @ ;

: QE-ENSURE ( n -- ) {: need:n :}
   need QE-CAP @ <= IF exit THEN
   need QE-CAP @ 2 * max MAXQE-INIT max {: nc:n :}
   QEA-P @ QE-CAP @ 32 * nc 32 * ARENA-BYTES-GROW QEA-P !
   QXDA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXDA-P !
   QXRA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXRA-P !
   QXBA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXBA-P !
   QXFA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXFA-P !
   QXGA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXGA-P !
   QXKA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXKA-P !
   QXCA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXCA-P !
   QXHA-P @ QE-CAP @ 3 * cells nc 3 * cells ARENA-BYTES-GROW QXHA-P !
   QXOA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXOA-P !
   QXOR-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXOR-P !
   QXTA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXTA-P !
   QXMA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXMA-P !
   QXPA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXPA-P !
   QXOG-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXOG-P !
   QXCPG-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXCPG-P !
   QXCPO-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXCPO-P !
   T-QUOT TWALK-BASE @ QE-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW
   T-QUOT TWALK-BASE !
   QXNW-P @ QE-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW QXNW-P !
   QXIA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXIA-P !
   QXLA-P @ QE-CAP @ cells nc cells ARENA-BYTES-GROW QXLA-P !
   nc QE-CAP ! ;

\ Unification trail: one entry (id << 4 | tag) per binding, compression link, provenance,
\ kind or scope raise, run record, left call, due pair, or quotation's facts.
64 constant TRAIL-INIT
SCRATCH{
TABLE-BASE TRAIL-P   variable TRAIL-CAP   variable TRAIL-N
TABLE-BASE TRAIL-OLD-P   \ by trail index: the value a kind, scope, link or provenance entry replaced; for a TVT entry, the TVT-AT stamp it replaced
TABLE-BASE TRAIL-OPEN-P   \ by trail index: for an entry an open (Q-OPEN) made applying its flows, the trail height its term was copied at plus one, else 0
variable HOLD-N   \ the open QUOT-PAIR comparisons (hold frames, HOLD-PUSH)
\ HOLD-B: ascending, the trail indices of the binds made while a frame is open, each below TRAIL-N.
TABLE-BASE HOLD-B-P   variable HOLD-B-CAP   variable HOLD-B-N
variable TRAIL-PIN   \ trail height + 1 where the rejection's rows were pinned (ROWS-PIN), 0 none
variable FAIL-MARK   \ 1 + the height the latest failed unify unwound to, 0 none
variable PIN-FAIL-N  \ AT-PIN puts back FAIL-REC entries below this index on top of the view
variable PIN-FAIL-FROM  \ AT-PIN puts back FAIL-REC entries from this index
variable LEFT-CALL   \ 1 + the start of the first token only the run can judge, 0 none
variable LEFT-END    \ that token's end
variable LEFT-WHY    \ its DW- code
PTR-VARIABLE LEFT-NAME-A  variable LEFT-NAME-U   \ the call it names, empty for none
PTR-VARIABLE MAY-CALL-A  variable MAY-CALL-U     \ the call that made the path PATH-MAY
variable TAKES-LEFT  \ -1 once a token is left for DW-TAKES, though LEFT-CALL holds an earlier one
\ Pairs the definition's facts decide, in walk order: a quotation that runs it, the type it met, each one's facts there,
\ MD- reason (MD-FACT-EXTRA: both must match), token start, end, UNIFY-KIND, a kept rejection's term, KT- bits (0 none).
10 constant DUE-WIDTH
TABLE-BASE DUE-P   variable DUE-CAP   variable DUE-N
\ The walk's flows run from FLOW-BASE to FLOW-N; FLOW-CLOSE has followed the trail below FLOW-DONE.
\ BODY-LATE holds the facts a flow charged each body with while another was walked.
11 constant FLOW-WIDTH
TABLE-BASE FLOWS-P   variable FLOWS-CAP   variable FLOW-N   variable FLOW-BASE   variable FLOW-DONE
TABLE-BASE BODY-LATE-P   variable BODY-LATE-CAP
\ The rebinds of the unify running, in order: the variable, its TVT link, its TVP bits, and the
\ flows its bind made: their first REBIND-FLOWS entry and their count.
5 constant REBIND-WIDTH
TABLE-BASE REBINDS   variable REBIND-CAP   variable REBIND-N
\ A rebind's flow: the flow's first eight cells.
8 constant REBIND-FLOW-WIDTH
TABLE-BASE REBIND-FLOWS   variable REBIND-FLOW-CAP   variable REBIND-FLOW-N
\ PLACE-WIDTH cells: origin, pol, term read plus one, next older plus one, owner, newest flow waiting here plus one,
\ PLACE-FAR, PLACE-APART; a waiting flow: from, POL-FLOW, to, next older, owner, md, role, body, span (2), next older at its place.
11 constant PLACE-WIDTH
TABLE-BASE PLACES-P   variable PLACES-CAP   variable PLACES-N
}SCRATCH
variable BIND-GEN   \ moves on each bind and each LINKS-MOVED: RENEWS? answers kept at one value hold while it stands
\ Moves on each undo or unbind, trail cut or restore, and as terms are given back.
variable LINK-GEN
: LINKS-MOVED ( -- ) 1 BIND-GEN +!  1 LINK-GEN +!  1 FOUND-GEN +! ;
: TRAIL ( -- ^n ) TRAIL-P @ ;
: TRAIL-OLD ( -- ^n ) TRAIL-OLD-P @ ;
: TRAIL-OPEN ( -- ^n ) TRAIL-OPEN-P @ ;
: PIN-AT ( n -- ) 1 + TRAIL-PIN !  0 PIN-FAIL-N !  0 PIN-FAIL-FROM ! ;
: UNPIN ( -- ) 0 TRAIL-PIN !  0 PIN-FAIL-N !  0 PIN-FAIL-FROM ! ;
: TRAIL-RESET ( -- ) 0 TRAIL-N !  0 HOLD-B-N !  UNPIN  0 FAIL-MARK !  LINKS-MOVED ;
: TRAIL-ENSURE ( n -- ) {: need:n :}
   need TRAIL-CAP @ <= IF exit THEN
   need TRAIL-CAP @ 2 * max TRAIL-INIT max {: nc:n :}
   TRAIL-P @ TRAIL-CAP @ cells nc cells ARENA-BYTES-GROW TRAIL-P !
   TRAIL-OLD-P @ TRAIL-CAP @ cells nc cells ARENA-BYTES-GROW TRAIL-OLD-P !
   TRAIL-OPEN-P @ TRAIL-CAP @ cells nc cells ARENA-BYTES-GROW TRAIL-OPEN-P !
   nc TRAIL-CAP ! ;


variable OPEN-AT   0 OPEN-AT !   \ while an open (Q-OPEN) runs, its term's copy height (OPEN-REC) plus one, else 0

: HOLD-B ( -- ^n ) HOLD-B-P @ ;
\ The first HOLD-B index whose trail index is mark or above.
: HOLD-B-FROM ( n -- n ) {: mark:n :}
   HOLD-B-N @ BEGIN dup 0 > WHILE
      dup 1 - cells HOLD-B + @ mark < IF EXIT THEN
      1 -
   REPEAT ;

\ Tags: 0 TVT, 1 RVT, 2 kind, 3 NLINEAR, 4 TRAIL-RAN, 5 a run's first record, 6 LEFT-CALL, 7 TRAIL-KEPT, 8 NSCOPE,
\ 9 a count or cell (0 DUE-N, 1 REBIND-N, 2 FLOW-N, 3 FLOW-DONE, else CELL-TRAIL-ID's), 10 QXFA, 11 QXCA, 12 TVT link, 13 RVT link, 14 TVP, 15 TVS.
: TRAIL-PUSH ( n n -- )
   {: id:n tag:n :}
   tag 2 < IF
      1 BIND-GEN +!
      HOLD-N @ 0 > IF
         HOLD-B-P HOLD-B-CAP HOLD-B-N @ 1 + 1 ARENA-ENTRIES-ENSURE
         TRAIL-N @ HOLD-B-N @ cells HOLD-B + !  1 HOLD-B-N +!
      THEN
   THEN
   TRAIL-N @ 1 + TRAIL-ENSURE
   tag 0= IF   \ TRAIL-UNWIND puts back the stamp this one replaces
      id cells TVT-AT + @  TRAIL-N @ cells TRAIL-OLD + !
      TRAIL-N @ 1 + id cells TVT-AT + !
   THEN
   id 16 * tag +  TRAIL-N @ cells TRAIL + !
   OPEN-AT @  TRAIL-N @ cells TRAIL-OPEN + !
   TRAIL-N @ 1 + TRAIL-N ! ;


: TRAIL-LINK ( n n n -- )
   {: old:n id:n tag:n :}
   id tag TRAIL-PUSH
   old  TRAIL-N @ 1 - cells TRAIL-OLD + ! ;

\ A tag 9 id for cell k of array c: 0 QXHA, 1 BODY-LATE, 2 PLACES, 3 TVL, 4 RVL, 5 QXGA,
\ 6 an open's (OPEN-CELL), 7 TVO, 8 TVI.
: CELL-TRAIL-ID ( n n -- n ) swap 9 * + 4 + ;
\ Cell k of a quotation term's trailed cells, eight per term: its rows and QXOA (Q-OPEN), then
\ QXTA, QXMA and QXPA.
: OPEN-CELL ( n -- ^n ) {: k:n :}
   k 8 / {: q:n :}   k 8 mod {: j:n :}
   j 4 = IF q cells QXOA + EXIT THEN
   j 5 = IF q cells QXTA + EXIT THEN
   j 6 = IF q cells QXMA + EXIT THEN
   j 7 = IF q cells QXPA + EXIT THEN
   q 32 * j cells + QEA + ;

\ Quotation term q was run or handed on at a copy of its tail var id.
: TRAIL-RAN ( n n -- ) 4 TRAIL-LINK ;

\ Value type t was installed in defer sym.
: TRAIL-KEPT ( n n -- ) 7 TRAIL-LINK ;

\ Whether trail entry e is a record, which has no slot: a run or a keep.
: TRAIL-RECORD? ( n -- bool ) 15 and {: tag:n :}  tag 4 =  tag 5 = or  tag 7 = or ;
\ Whether trail entry e stores a quotation's facts or cap.
: TRAIL-QUOT? ( n -- bool ) 15 and {: tag:n :}  tag 10 =  tag 11 = or ;

\ Retags the first run record at or above trail index mark as its run's first.
: TRAIL-RAN-FIRST ( n -- )
   {: mark:n :}
   TRAIL-N @ mark ?do
      i cells TRAIL + {: e:^ :}
      e @ 15 and 4 = IF  e @ 1 + e !  unloop EXIT  THEN
   loop ;


: TRAIL-SLOT ( n -- ^n )
   {: e:n :}
   e 15 and {: tag:n :}   e 4 rshift cells {: off:n :}
   tag 0=  tag 12 = or IF TVT off + EXIT THEN
   tag 1 =  tag 13 = or IF RVT off + EXIT THEN
   tag 8 = IF NSCOPE off + EXIT THEN
   tag 11 = IF QXCA off + EXIT THEN
   tag 6 = IF LEFT-CALL EXIT THEN
   e 4 rshift 4 - {: k:n :}
   tag 9 = IF
      k -4 = IF DUE-N EXIT THEN  k -3 = IF REBIND-N EXIT THEN
      k -2 = IF FLOW-N EXIT THEN  k -1 = IF FLOW-DONE EXIT THEN
      k 9 mod 6 = IF k 9 / OPEN-CELL EXIT THEN
      k 9 / cells  k 9 mod
      dup 0= IF drop QXHA + EXIT THEN  dup 1 = IF drop BODY-LATE-P @ + EXIT THEN
      dup 2 = IF drop PLACES-P @ + EXIT THEN  dup 3 = IF drop TVL + EXIT THEN
      dup 4 = IF drop RVL + EXIT THEN  dup 7 = IF drop TVO + EXIT THEN
      8 = IF TVI + EXIT THEN  QXGA + EXIT
   THEN
   tag 10 = IF QXFA off + EXIT THEN
   tag 3 = IF NLINEAR off + EXIT THEN
   tag 14 = IF TVP off + EXIT THEN
   tag 15 = IF TVS off + EXIT THEN
   TVK off + ;


\ Restores a raise's old kind, not ANY, so fences survive.
: TRAIL-UNDO ( n -- )
   {: i:n :}
   LINKS-MOVED
   i cells TRAIL + @ {: e:n :}
   e TRAIL-RECORD? IF EXIT THEN
   e 15 and {: tag:n :}
   tag 2 =  tag 3 = or  tag 8 = or  tag 9 = or  tag 10 = or  tag 11 = or  tag 12 = or  tag 13 = or  tag 14 = or  tag 15 = or IF
      i cells TRAIL-OLD + @  e TRAIL-SLOT !  EXIT
   THEN
   0 e TRAIL-SLOT ! ;


: TRAIL-UNWIND ( n -- ) {: mark:n :}
   TRAIL-PIN @ mark 1 + > IF mark PIN-AT THEN
   BEGIN TRAIL-N @ mark > WHILE
      TRAIL-N @ 1 - TRAIL-N !
      TRAIL-N @ TRAIL-UNDO
      TRAIL-N @ cells TRAIL + @ dup 15 and 0= IF
         4 rshift cells TVT-AT +  TRAIL-N @ cells TRAIL-OLD + @  swap !
      ELSE drop THEN
   REPEAT
   mark HOLD-B-FROM HOLD-B-N ! ;

\ Drops the trail above mark without undoing it.
: TRAIL-DROP ( n -- ) {: mark:n :}  mark HOLD-B-FROM HOLD-B-N !  mark TRAIL-N ! ;


SCRATCH{
TABLE-BASE PIN-SAVE-P   variable PIN-SAVE-CAP   variable PIN-TOP
TABLE-BASE PIN-ROWS-P   variable PIN-ROWS-CAP   variable PIN-ROWS-N   \ a stack of the entries MARK-UNDO exposed
}SCRATCH
: PIN-SAVE ( -- ^n ) PIN-SAVE-P @ ;
\ Copies n cells from src to dst, the last first, so dst may overlap src above it.
: CELLS-COPY ( ^n ^n n -- ) {: src:^ dst:^ n:n :}
   n BEGIN dup 0 > WHILE  1 -  dup cells src + @  over cells dst + !  REPEAT drop ;
\ Whether trail entry e keeps the count of DUE-P, REBINDS or FLOWS-P.
: TRAIL-COUNT? ( n -- bool ) {: e:n :}  e 15 and 9 =  e 4 rshift 3 < and ;
\ The entry at index k of the array whose count entry e keeps, and its width in cells.
: COUNT-ROW ( n n -- ^n n ) {: k:n e:n :}
   e 4 rshift {: id:n :}
   id 0 = IF DUE-P @ k DUE-WIDTH * cells + DUE-WIDTH EXIT THEN
   id 1 = IF REBINDS @ k REBIND-WIDTH * cells + REBIND-WIDTH EXIT THEN
   FLOWS-P @ k FLOW-WIDTH * cells + FLOW-WIDTH ;
: PIN-ROWS-PUSH ( ^n n -- ) {: row:^ w:n :}
   PIN-ROWS-P PIN-ROWS-CAP PIN-ROWS-N @ w + 1 ARENA-ENTRIES-ENSURE
   row  PIN-ROWS-N @ cells PIN-ROWS-P @ +  w CELLS-COPY
   w PIN-ROWS-N +! ;
: PIN-ROWS-POP ( ^n n -- ) {: row:^ w:n :}
   w negate PIN-ROWS-N +!
   PIN-ROWS-N @ cells PIN-ROWS-P @ +  row  w CELLS-COPY ;
: PIN-SAVE-ENSURE ( n -- ) {: need:n :}
   need PIN-SAVE-CAP @ <= IF EXIT THEN
   need PIN-SAVE-CAP @ 2 * max TRAIL-INIT max {: nc:n :}
   PIN-SAVE-P @ PIN-SAVE-CAP @ cells nc cells ARENA-BYTES-GROW PIN-SAVE-P !
   nc PIN-SAVE-CAP ! ;

\ A failure record's entry, FAIL-WIDTH cells: a trail entry, its TRAIL-OLD cell, its slot's value (none
\ for a record), and a count's array entry's index in FAIL-ROWS or a facts or cap entry's TRAIL-OPEN.
4 constant FAIL-WIDTH
SCRATCH{
TABLE-BASE FAIL-REC-P   variable FAIL-REC-CAP   variable FAIL-N
variable FAIL-QN   \ how many last FAIL-REC entries, the failing step's facts and caps, AT-PIN puts back at any capture
TABLE-BASE FAIL-ROWS-P   variable FAIL-ROWS-CAP   variable FAIL-ROWS-N
\ The facts and caps trials taken back saw when they set the failure record;
\ U-UNFAIL drops a trial's with its record.
TABLE-BASE FAIL-SEEN-P   variable FAIL-SEEN-CAP   variable FAIL-SEEN-N
}SCRATCH
: FAIL-REC-ENSURE ( n -- ) FAIL-REC-P FAIL-REC-CAP rot FAIL-WIDTH ARENA-ENTRIES-ENSURE ;
: FAIL-REC-AT ( n -- ^n ) FAIL-WIDTH * cells FAIL-REC-P @ + ;

\ Writes the record entry of trail entry t at rec; a count's array entry goes to FAIL-ROWS.
: REC-WRITE ( n ^n -- ) {: t:n rec:^ :}
   t cells TRAIL + @ {: e:n :}
   e rec !
   t cells TRAIL-OLD + @  rec cell+ !
   e TRAIL-RECORD? 0= IF e TRAIL-SLOT @  rec 2 cells + ! THEN
   e TRAIL-QUOT? IF t cells TRAIL-OPEN + @  rec 3 cells + ! THEN
   e TRAIL-COUNT? IF
      rec cell+ @ e COUNT-ROW {: row:^ w:n :}
      FAIL-ROWS-P FAIL-ROWS-CAP FAIL-ROWS-N @ w + 1 ARENA-ENTRIES-ENSURE
      FAIL-ROWS-N @ rec 3 cells + !
      row  FAIL-ROWS-N @ cells FAIL-ROWS-P @ +  w CELLS-COPY  w FAIL-ROWS-N +!
   THEN ;
: FAIL-REC! ( n n -- ) FAIL-REC-AT REC-WRITE ;

\ Takes back the trail above mark. With no pin held it first records the entries from mark below top, as
\ they stood at top, then the facts and caps stored above top and those FAIL-SEEN holds.
: FAIL-UNWIND ( n n -- ) {: mark:n top:n :}
   TRAIL-PIN @ IF 0 FAIL-MARK ! ELSE
      0  TRAIL-N @ top ?do  i cells TRAIL + @ TRAIL-QUOT? IF 1 + THEN  loop  FAIL-SEEN-N @ + {: nq:n :}
      top mark - {: n:n :}
      n nq + FAIL-REC-ENSURE  0 FAIL-ROWS-N !
      n  TRAIL-N @ top ?do  i cells TRAIL + @ TRAIL-QUOT? IF i over FAIL-REC! 1 + THEN  loop
      FAIL-REC-AT  FAIL-SEEN-P @ swap  FAIL-SEEN-N @ FAIL-WIDTH * CELLS-COPY
      top TRAIL-UNWIND
      n 0 ?do mark i + i FAIL-REC! loop
      n nq + FAIL-N !  nq FAIL-QN !  mark 1 + FAIL-MARK !
   THEN
   0 FAIL-SEEN-N !  mark TRAIL-UNWIND ;

\ Records the facts and caps stored at or above trail index mark at FAIL-SEEN
\ index at, before those of the trials nested in this one, which were stored later.
: FAIL-SEEN-KEEP ( n n -- ) {: mark:n at:n :}
   0  TRAIL-N @ mark ?do  i cells TRAIL + @ TRAIL-QUOT? IF 1 + THEN  loop {: k:n :}
   FAIL-SEEN-P FAIL-SEEN-CAP FAIL-SEEN-N @ k + FAIL-WIDTH ARENA-ENTRIES-ENSURE
   at FAIL-WIDTH * cells FAIL-SEEN-P @ + {: dst:^ :}
   dst  dst k FAIL-WIDTH * cells +  FAIL-SEEN-N @ at - FAIL-WIDTH * CELLS-COPY
   dst  TRAIL-N @ mark ?do  i cells TRAIL + @ TRAIL-QUOT? IF i over REC-WRITE  FAIL-WIDTH cells + THEN  loop drop
   k FAIL-SEEN-N +! ;

: ROWS-PIN ( -- )
   TRAIL-N @ PIN-AT
   FAIL-MARK @ TRAIL-PIN @ = IF FAIL-N @ dup PIN-FAIL-N ! FAIL-QN @ - PIN-FAIL-FROM ! THEN ;

\ A call's rejection: the pin's view also shows the binds its failed input
\ unify recorded, when that unify failed at the pin's height.
: PIN-BINDS ( -- )
   FAIL-MARK @ TRAIL-PIN @ = IF FAIL-N @ PIN-FAIL-N !  0 PIN-FAIL-FROM ! THEN ;

\ Undoes trail entry i of the view at mark, saving its slot in PIN-SAVE at i - mark and a count's array
\ entry on PIN-ROWS; a record has no slot, so its cell keeps what KEEPS-HELD notes there.
: MARK-UNDO ( n n -- )
   {: i:n mark:n :}
   i cells TRAIL + @ {: e:n :}
   e TRAIL-RECORD? 0= IF e TRAIL-SLOT @  i mark - cells PIN-SAVE + ! THEN
   e TRAIL-COUNT? IF  i cells TRAIL-OLD + @ e COUNT-ROW PIN-ROWS-PUSH  THEN
   i TRAIL-UNDO ;

\ A view of the bindings before trail index mark, which ;AT-MARK puts back: the trail keeps a counted
\ array's count, not its entries, so the view saves those its own adds overwrite.
: AT-MARK ( n -- )
   {: mark:n :}
   TRAIL-N @ PIN-TOP !
   PIN-TOP @ mark - PIN-SAVE-ENSURE
   PIN-TOP @ BEGIN dup mark > WHILE  1 -  dup mark MARK-UNDO  REPEAT drop ;

: ;AT-MARK ( n -- )
   {: mark:n :}
   PIN-TOP @ TRAIL-UNWIND
   mark BEGIN dup PIN-TOP @ < WHILE
      dup cells TRAIL + @ {: e:n :}
      e TRAIL-RECORD? 0= IF dup mark - cells PIN-SAVE + @  e TRAIL-SLOT ! THEN
      e TRAIL-COUNT? IF  dup cells TRAIL-OLD + @ e COUNT-ROW PIN-ROWS-POP  THEN
      1 +
   REPEAT drop  LINKS-MOVED ;

\ A count's array entry the record puts back goes over the one there, which
\ PIN-ROWS keeps for ;AT-PIN.
: AT-PIN ( -- )
   TRAIL-PIN @ 0= IF EXIT THEN  TRAIL-PIN @ 1 - AT-MARK
   PIN-FAIL-N @ PIN-FAIL-FROM @ ?do
      i FAIL-REC-AT {: rec:^ :}
      rec @ {: e:n :}
      e 4 rshift  e 15 and TRAIL-PUSH
      e 15 and 0 <> IF rec cell+ @  TRAIL-N @ 1 - cells TRAIL-OLD + ! THEN
      e TRAIL-RECORD? 0= IF rec 2 cells + @  e TRAIL-SLOT ! THEN
      e TRAIL-QUOT? IF rec 3 cells + @  TRAIL-N @ 1 - cells TRAIL-OPEN + ! THEN
      e TRAIL-COUNT? IF
         rec cell+ @ e COUNT-ROW {: row:^ w:n :}
         row w PIN-ROWS-PUSH  rec 3 cells + @ cells FAIL-ROWS-P @ +  row  w CELLS-COPY
      THEN
   loop  LINKS-MOVED ;
: ;AT-PIN ( -- )
   TRAIL-PIN @ 0= IF EXIT THEN
   PIN-FAIL-FROM @  PIN-FAIL-N @ BEGIN 2dup < WHILE
      1 -  dup FAIL-REC-AT {: rec:^ :}
      rec @ TRAIL-COUNT? IF  rec cell+ @ rec @ COUNT-ROW PIN-ROWS-POP  THEN
   REPEAT 2drop
   TRAIL-PIN @ 1 - ;AT-MARK ;

: TVK-RAISE-TO ( n n -- ) {: id:n kind:n :}
   id TVK@ kind TVK-MEET
   dup id TVK@ = IF drop EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   id TVK! ;

\ Sets var id's kind, trailed, even below its meet.
: TVK-LOWER-TO ( n n -- ) {: id:n kind:n :}
   id TVK@ kind = IF EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   kind id TVK! ;

\ Raises var id's least stored size to bytes, trailed; a larger one stays.
: MEM-RAISE ( n n -- ) {: bytes:n id:n :}
   bytes id MEM-BYTES > 0= IF EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   bytes id MEM-SET ;

\ Marks var id a raw cell's, trailed.
: RAW-CELL-RAISE ( n -- ) {: id:n :}
   id RAW-CELL? IF EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   id RAW-CELL! ;

\ A variable with no state takes state; two different states join to NS-KEPT.
: NSCOPE-RAISE-TO ( n n -- ) {: id:n state:n :}
   id NSCOPE-OF {: old:n :}
   old NS-KEPT =  old state = or IF EXIT THEN
   old id 8 TRAIL-LINK
   old 0= IF state ELSE NS-KEPT THEN id NSCOPE-SET ;
: NSCOPE-RAISE ( n -- ) NS-KEPT NSCOPE-RAISE-TO ;

\ Raises var id's NLINEAR with reason why; a stored reason replaces a taint
\ one, as it also bars an atom or a width.
: NLINEAR-RAISE ( n n -- ) {: why:n id:n :}
   id NLINEAR-WHY {: old:n :}
   old why =  old MD-STORED-LINEAR =  or IF EXIT THEN
   old 0 <>  why MD-STORED-LINEAR <>  and IF EXIT THEN
   old id 3 TRAIL-LINK  why id NLINEAR! ;

\ Fresh var id takes what restricts var x and the record and letter a message
\ names x by; never x's binding, trail stamp or place.
: TV-LIMITS-AS! ( n n -- ) {: id:n x:n :}
   x KIND-CELL @  id KIND-CELL !
   x NLINEAR-WHY id NLINEAR-RAISE
   id  x NSCOPE-OF  NSCOPE-RAISE-TO
   x TVO@ id TVO!  x TVI@ id TVI!  x TVS@ id TVS! ;

\ --- linear/affine kind discipline ---------------------------------------------
\ Set while the program's types wordlist may hold an entry the family registry or
\ the type table lacks: a program starts with its entries unread.
variable ENTRIES-PENDING   -1 ENTRIES-PENDING !

\ Taint entries, reset by NEW: a var copied, dropped, bound to a local or moved
\ through memory while polymorphic, its token and its reason; a trial taken
\ back drops those it appended.
64 constant LTNT-INIT
4 constant LTNT-WIDTH
SCRATCH{
TABLE-BASE LTNT-P   variable LTNT-CAP   variable LTNT-N
\ The scan's cache (file header): the live entries' indices, ascending, with room
\ for every entry; the entries below LTNT-READ were read; LINK-GEN when they were;
\ the scan's generation.
TABLE-BASE LTNT-LIVE-P   variable LTNT-LIVE-N
variable LTNT-READ   variable LTNT-LINKS   variable LTNT-GEN
}SCRATCH
: LTNT ( -- ^n ) LTNT-P @ ;
: LIN-TAINT-RESET ( -- ) 0 LTNT-N !  0 LTNT-LIVE-N !  0 LTNT-READ ! ;
: LTNT-ENSURE ( n -- ) {: need:n :}
   need LTNT-CAP @ <= IF exit THEN
   need LTNT-CAP @ 2 * max LTNT-INIT max {: nc:n :}
   LTNT-P @ LTNT-CAP @ cells nc cells ARENA-BYTES-GROW LTNT-P !
   LTNT-LIVE-P @ LTNT-CAP @ LTNT-WIDTH / cells nc LTNT-WIDTH / cells ARENA-BYTES-GROW LTNT-LIVE-P !
   nc LTNT-CAP ! ;

\ TRIAL-DEPTH counts open trials; HOLD-BASE and HOLD-I-BASE are the first hold frame and HOLD-I
\ entry the open comparisons see, above the opener's in a late make (TWINS-MAKE).
variable TRIAL-DEPTH   0 TRIAL-DEPTH !
SCRATCH{
variable HOLD-BASE   variable HOLD-I-BASE
}SCRATCH
\ Cost only: every compression store is trailed, but the unwind that ends a failed
\ trial or rejected comparison undoes it, so compression waits until both close.
: COMPRESS? ( -- bool ) TRIAL-DEPTH @ HOLD-N @ or 0= ;
variable TCMP                            \ path-compression walk cursor

\ FRESH takes the tables before it hands out a var id, so reading a link
\ needs no TV-READY.
: TV-LINK ( n -- n ) cells TVT-P @ + @ ;
: RV-LINK ( n -- n ) cells RVT-P @ + @ ;

\ Only storage uses the +1 encoding. Logical terms (including term zero) and
\ UNBOUND stay unchanged in unification and persisted effect records.
: TV@ ( n -- n ) TV-LINK 1- ;
: RV@ ( n -- n ) RV-LINK 1- ;
variable FV   0 FV !   \ the next var id FRESH hands out


\ An id at or above FV keeps the cells its last var left until FRESH mints it
\ again: nothing may read one. s steps a plane, RVT's distance from TVT.
: TV-MINT ( n -- ) cells TVT-P @ + RVT-P @ TVT-P @ - {: a:^ s:n :}
   0 a !                    \ 0 TVT
   a s +      0 over !      \ 1 RVT
   s 8 * + s +  0 over !    \ 10 TVK
   s +        0 over !      \ 11 NSCOPE
   s 4 * +    0 over !      \ 15 TVP
   s +        0 over !      \ 16 NLINEAR
   s 2 * +    0 over !      \ 18 TVO
   s +        0 over !      \ 19 TVI
   s +        0 over !      \ 20 TVS
   s 2 * + s +  0 over !    \ 23 TVT-AT
   s 2 * +    0 over !      \ 25 TVL
   s +        0 swap ! ;    \ 26 RVL

SCRATCH{
variable AGE-HW   \ one past the highest id FRESH minted since NEW, which a trial's restore of FV can sit below
}SCRATCH
: FRESH ( -- n )
   FV @ 1 + TV-ENSURE
   FV @ dup TV-MINT  dup 1 + dup FV !  AGE-HW @ max AGE-HW ! ;

\ Control-effect flags are append-only and later-wins. CTL-DEAD: a call has no
\ normal continuation. CTL-THROW: a call may reach a catchable throw edge.
1 constant CTL-DEAD
2 constant CTL-THROW
4 constant CTL-BARRIER
\ CTL-OPAQUE: a call may run a body the check deferred, which the load reads.
1 61 lshift constant CTL-OPAQUE
\ CTL-MAYDEAD: a call may have no normal continuation, which only the load can tell.
1 62 lshift constant CTL-MAYDEAD
\ CTL-ENTRY: a call may run the stated entry, which a build runs at start; no
\ type states it. Read only while an entry is stated: the start keeps one.
1 63 lshift constant CTL-ENTRY
\ The stated entry's name, none when empty, and its global symbol, 0 then.
PTR-VARIABLE CK-ENTRY-A   variable CK-ENTRY-U   variable CK-ENTRY-SYM
global
\ CTL-RENDERS means a call may define words, or open, add to or close a
\ definition, at run time that no source text spells.
$80 constant CTL-RENDERS
private
\ CTL-PARSES means a call may read the source after it, past the name it defines
\ with CTL-CREATES, so which tokens it takes is known only by running it.
CHECKER-OWNER-ABI:BINDING-PARSES constant CTL-PARSES
global
\ CTL-CREATES means a call may define the name it reads. Unlike rendered text it
\ defines exactly that name.
$4000 constant CTL-CREATES
\ A call may register a nominal type without rendering source. The flag grants
\ no registration authority to checked code.
$8000 constant CTL-NOMINAL
private
\ CTL-ROOTS means a call may move the source root, so which files later requires
\ load cannot be known without running it.
CHECKER-OWNER-ABI:BINDING-ROOTS constant CTL-ROOTS
\ CTL-READS-MORE means a call may read more than one name.
$80000 constant CTL-READS-MORE
\ CTL-ACTS: a call may change a file, a process or a signal, or call foreign code
\ not declared READ-ONLY. A body that names one has it; no quotation carries it.
1 59 lshift constant CTL-ACTS
\ CTL-EVALUATES: a call may evaluate text as source, which may declare any type.
\ No type states it: a type that states `renders` has it (TYPE-FACTS).
1 58 lshift constant CTL-EVALUATES
\ A call with either fact may read the source after it.
CTL-PARSES CTL-CREATES or constant CTL-READS
CTL-RENDERS CTL-PARSES or CTL-CREATES or CTL-NOMINAL or CTL-ROOTS or CTL-OPAQUE or
CTL-ENTRY or CTL-READS-MORE or CTL-ACTS or CTL-EVALUATES or constant CTL-INHERITED
\ The facts a quotation type may state after its outputs.
CTL-RENDERS CTL-PARSES or CTL-CREATES or CTL-NOMINAL or CTL-ROOTS or constant CTL-STATABLE
\ CTL-RECURSES means a body runs the definition being checked, whose facts its end tells.
\ No type states it and no record keeps it: in a control word the bit is an intact mask's.
1 20 lshift constant CTL-RECURSES
CTL-INHERITED CTL-RECURSES or constant CTL-CHARGED
\ The charged facts a quotation's term carries to whatever runs it.
CTL-CHARGED CTL-ACTS invert and constant CTL-CARRIED

\ A term and its block variable are made together: a trial's rollback restores
\ FV and QEN together (TRIAL-REST).
: MK-QUOT {: din dout rin rout :}
   QEN @ 1 + QE-ENSURE
   QEN @ 32 * QEA + {: a :}
   din a !  dout a 8 + !  rin a 16 + !  rout a 24 + !
   0 QEN @ cells QXDA + !
   0 QEN @ cells QXRA + !
   0 QEN @ cells QXKA + !
   CTL-THROW QEN @ cells QXFA + !
   0 QEN @ cells QXGA + !
   0 QEN @ cells QXCA + !
   0 QEN @ 3 * cells QXHA + !  0 QEN @ 3 * 1 + cells QXHA + !  0 QEN @ 3 * 2 + cells QXHA + !
   0 QEN @ cells QXOA + !  0 QEN @ cells QXOR + !
   0 QEN @ cells QXTA + !  0 QEN @ cells QXMA + !  0 QEN @ cells QXPA + !  0 QEN @ cells QXIA + !
   0 QEN @ cells QXLA + !
   FRESH MK-VAR QEN @ cells QXBA + !
   QEN @ TAG-SHIFT lshift T-QUOT or  QEN @ 1 + QEN ! ;
\ A scheme owns one quotation term. Bound scope variables use lexical depth,
\ so two independently parsed schemes have the same shape under alpha-renaming.
0 constant BIND-SCOPE
1 constant BIND-REGION
2 constant BIND-CHILD
: MK-FORALL-IN ( n n n n -- n ) {: parent:n second:n domain:n body:n :}
   QEN @ 1 + QE-ENSURE
   body QEN @ 32 * QEA + !
   parent QEN @ 32 * QEA + 8 + !
   second QEN @ 32 * QEA + 16 + !
   domain QEN @ 32 * QEA + 24 + !
   QEN @ TAG-SHIFT lshift T-FORALL or  QEN @ 1 + QEN ! ;
: F>BODY ( n -- n ) PAY 32 * QEA + @ ;
: F>PARENT ( n -- n ) PAY 32 * QEA + 8 + @ ;
: F>SECOND ( n -- n ) PAY 32 * QEA + 16 + @ ;
: F>DOMAIN ( n -- n ) PAY 32 * QEA + 24 + @ ;
$10000 constant BVAR-REGION-BIT
: MK-BVAR ( n -- n ) TAG-SHIFT lshift T-BVAR or ;
: MK-BVAR-DOMAIN ( n n -- n )
   BIND-REGION = IF BVAR-REGION-BIT or THEN MK-BVAR ;
: B>DEPTH ( n -- n ) PAY BVAR-REGION-BIT invert and ;
: B>DOMAIN ( n -- n ) PAY BVAR-REGION-BIT and 0= IF BIND-SCOPE EXIT THEN BIND-REGION ;
: MK-SCOPE ( n -- n ) TAG-SHIFT lshift T-SCOPE or ;
\ A quotation's rows as stored: an own or instance copy (HELD-OWN, HELD-INST) not yet opened holds
\ its original's, of its shape, so a walk that reads only shape may read these and not open it.
: QS>DIN  PAY 32 * QEA + @ ;
: QS>DOUT PAY 32 * QEA + 8 + @ ;
: QS>RIN  PAY 32 * QEA + 16 + @ ;
: QS>ROUT PAY 32 * QEA + 24 + @ ;
\ Gives quotation q, made before its rows were copied, those rows.
: QS-ROWS! ( n n n n n -- ) {: din:n dout:n rin:n rout:n q:n :}
   q PAY 32 * QEA + {: a:^ :}  din a !  dout a 8 + !  rin a 16 + !  rout a 24 + ! ;
: Q-COPIED ( n -- n ) PAY cells QXIA + @ ;
: Q-COPIED! ( n n -- ) {: x:n copy:n :}  x copy PAY cells QXIA + ! ;
defer Q-OPEN-XT ( n -- )
\ Quotation term q, its rows made its own first (Q-OPEN).
: Q-OPENED ( n -- n ) dup PAY cells QXOA + @ 0 > IF dup Q-OPEN-XT THEN ;
: Q>DIN  Q-OPENED QS>DIN ;
: Q>DOUT Q-OPENED QS>DOUT ;
: Q>RIN  Q-OPENED QS>RIN ;
: Q>ROUT Q-OPENED QS>ROUT ;
: Q>BLOCK ( n -- n ) PAY cells QXBA + @ ;
: Q-BLOCK! ( n n -- ) PAY cells QXBA + ! ;
: Q>FACTS ( n -- n ) PAY cells QXFA + @ ;
: Q-FACTS! ( n n -- ) PAY cells QXFA + ! ;
: TRAIL-FACTS! ( n n -- ) {: f:n q:n :}   q Q>FACTS q PAY 10 TRAIL-LINK  f q Q-FACTS! ;
: Q>GOT ( n -- n ) PAY cells QXGA + @ ;
\ Term q's QXGA takes f; FLOW-CLOSE carries it on along q's flows.
: GOT-RAISE ( n n -- ) {: f:n q:n :}
   q PAY cells QXGA + {: at:^ :}
   at @ f or at @ = IF EXIT THEN
   at @  q PAY 5 CELL-TRAIL-ID  9 TRAIL-LINK  at @ f or at ! ;
\ A quotation term's cap: these and the lacked facts.
1 constant QC-RUN
2 constant QC-KEEPS
4 constant QC-SAVED   \ a record saved the cap
8 constant QC-OWN     \ the term's facts are what reached it, not what a type states
: Q>CAP ( n -- n ) PAY cells QXCA + @ ;
: Q-CAP! ( n n -- ) PAY cells QXCA + ! ;
\ Term q's cap takes bits; FLOW-CLOSE meets the trail entry and carries them
\ back along q's flows.
: CAP-RAISE ( n n -- ) {: bits:n q:n :}
   q Q>CAP {: old:n :}
   old bits or old = IF EXIT THEN
   old q PAY 11 TRAIL-LINK  old bits or q Q-CAP! ;
\ Term q's facts take f; FLOW-CLOSE carries them on along q's flows.
: FACTS-RAISE ( n n -- ) {: f:n q:n :}
   q Q>FACTS {: old:n :}
   old f or old = IF EXIT THEN
   old f or q TRAIL-FACTS! ;
\ The cap a kept quotation's type gives it: the stated facts it does not state are lacked.
: FACTS-CAP ( n -- n ) Q>FACTS invert CTL-STATABLE and QC-KEEPS or ;
\ An own term's facts are what reached it, so it keeps only the lacked facts its flows gave it.
: KEPT-CAP ( n -- n ) {: q:n :}
   q Q>CAP QC-OWN and 0 <> IF QC-KEEPS EXIT THEN
   q FACTS-CAP ;
SCRATCH{
\ The CTL-CHARGED facts of what the body calls or runs, sticky per body; an open
\ literal's body has its own.
variable INHSET
\ Nonzero while one run of that body may run the code at the walk again: a loop is open.
variable LOOPED
variable RECURSED                         \ the definition calls itself
\ The tokens the body's calls read so far, -1 once the paths may read different counts.
variable READN
}SCRATCH
\ The facts of running F's code and G's: a second name created is read past the
\ first, and two reads read more than one name.
: FACTS-JOIN ( n n -- n ) {: f:n g:n :}
   f g or  f g and CTL-CREATES and 0 <> IF CTL-PARSES or THEN
   f CTL-READS and 0 <>  g CTL-READS and 0 <>  and IF CTL-READS-MORE or THEN ;
\ The facts of running F's code more than once.
: FACTS-AGAIN ( n -- n ) dup FACTS-JOIN ;
\ The facts of a definer that states what it makes: the one name it reads is the
\ name it defines.
: MADE-FACTS ( n -- n )
   dup CTL-READS CTL-READS-MORE or and CTL-PARSES = IF
      CTL-PARSES invert and CTL-CREATES or
   THEN ;
\ Every fact the body takes is charged here.
: INH-JOIN ( n -- )
   CTL-CHARGED and  LOOPED @ 0 <> IF FACTS-AGAIN THEN
   INHSET @ FACTS-JOIN INHSET ! ;
\ INH-JOIN of facts whose reads have no one count: a quotation's run, an entry or a recursion.
: INH-ADD ( n -- )
   dup CTL-READS and 0 <> IF -1 READN ! THEN
   INH-JOIN ;
\ The definition's facts: each call of itself runs all of its code again.
: INH-FACTS ( -- n ) INHSET @ CTL-INHERITED and  RECURSED @ 0 <> IF FACTS-AGAIN THEN ;

\ A slot holds a mask tagged XMASK-MARK, a zero mask as 0, or edges tagged
\ XEDGES-MARK, computed when read; any other field reads as 0.
T-QUOT constant XMASK-MARK
T-SCOPE constant XEDGES-MARK
: XMASK ( n -- n ) TAG-SHIFT lshift XMASK-MARK or ;
: XMASK> ( n -- n ) dup TAG XMASK-MARK = IF PAY ELSE drop 0 THEN ;
: XEDGES ( n -- n ) dup 0= IF EXIT THEN  TAG-SHIFT lshift XEDGES-MARK or ;
defer XEDGES-MASK-XT ( n -- n )
: XFIELD>MASK ( n -- n ) dup TAG XEDGES-MARK = IF PAY XEDGES-MASK-XT EXIT THEN  XMASK> ;

: Q>XDFIELD ( n -- n ) PAY cells QXDA + @ ;   \ the slots verbatim
: Q>XRFIELD ( n -- n ) PAY cells QXRA + @ ;
: Q>XDMASK ( n -- n ) Q>XDFIELD XFIELD>MASK ;      \ window cells every throw path left intact
: Q>XRMASK ( n -- n ) Q>XRFIELD XFIELD>MASK ;
: Q>KFIELD ( n -- n ) PAY cells QXKA + @ ;
: Q>KEPT ( n -- n ) Q>KFIELD XFIELD>MASK ;
: Q-KEPT! ( n n -- ) PAY cells QXKA + ! ;
: Q>LENT ( n -- n ) PAY cells QXLA + @ ;
: Q-LENT! ( n n -- ) PAY cells QXLA + ! ;
\ A copy or instance of quotation x has the inputs x's type marks borrowed.
: Q-LENT-COPY ( n n -- ) {: x:n copy:n :} x Q>LENT copy Q-LENT! ;
: Q-FLAG>N ( bool -- n ) IF -1 ELSE 0 THEN ;
: XFIELD-ZERO? ( n -- bool ) dup TAG XMASK-MARK =  swap PAY 0=  and ;
: QX! ( n n n -- ) {: q:n xd:n xr:n :}
   xd XFIELD-ZERO? IF 0 ELSE xd THEN q PAY cells QXDA + !
   xr XFIELD-ZERO? IF 0 ELSE xr THEN q PAY cells QXRA + ! ;

48 constant XMASK-BITS          \ window cells a mask can speak for
$FFFFFFFFFFFF constant XMASK-ALL         \ every window cell intact

\ A mask built by XMASK-OF carries ones above its base row's width, for cells
\ that do not exist; a word's record keeps its mask cut to its inputs.
: XMASK-LOW ( n n -- n ) {: mask:n k:n :}
   k XMASK-BITS >= IF mask EXIT THEN
   mask 1 k lshift 1 - and ;

\ A body's throw edges, newest first: each holds the inputs its intact mask is
\ computed from, so the pool lives as long as the quotation terms do.
SCRATCH{
TABLE-BASE XEDGES-P   variable XEDGE-CAP   variable XEDGE-N
}SCRATCH
64 constant XEDGE-INIT
72 constant XEDGE-REC        \ bytes: kind, five inputs, base terms, the next edge, a sixth input
1 constant XEDGE-ROWS        \ a row, base: XMASK-OF
2 constant XEDGE-CALL        \ pre row, cells popped, keep, base, callee input, its terms: CALL-EDGE-MASK
3 constant XEDGE-RUN-D       \ row, window terms, base, quotation run, its ROW-QUOT: that one's data mask kept
4 constant XEDGE-RUN-R       \ the same on the return row
5 constant XEDGE-FIXED       \ a mask
6 constant XEDGE-MEET        \ join's row, other's row, their fields: MASK-MEET
7 constant XEDGE-RECUR       \ XEDGE-CALL's but keep, 0 or 1: a call of the definition being checked, RECUR-KEEP@
: XEDGE-AT ( n -- ^n ) 1- XEDGE-REC * XEDGES-P @ + ;
: XEDGE@ ( n n -- n ) {: e:n i:n :} e XEDGE-AT i cells + @ ;   \ field I, 0 the kind
: XEDGE-NEXT ( n -- n ) 7 XEDGE@ ;
: XEDGE-NEW ( n n n n n n n n n -- n ) {: kind:n a:n b:n c:n d:n e:n f:n k:n next:n :}
   XEDGE-N @ 1 + {: h:n :}
   h XEDGE-CAP @ > IF
      h XEDGE-CAP @ 2 * max XEDGE-INIT max {: cap:n :}
      XEDGES-P @ XEDGE-CAP @ XEDGE-REC * cap XEDGE-REC * ARENA-BYTES-GROW XEDGES-P !
      cap XEDGE-CAP !
   THEN
   h XEDGE-AT {: p:^ :}
   kind p !  a p 8 + !  b p 16 + !  c p 24 + !  d p 32 + !  e p 40 + !  k p 48 + !
   next p 56 + !  f p 64 + !
   h XEDGE-N !  h ;

512 constant MAXATOM-INIT
\ An atom or param term owns its name: MK-ATOM-K and MK-PARAM copy the bytes
\ into the TERM-NAMES pool, and the name columns hold their offset there, so
\ the store a term was named from (USIGS, TOP-READ, VREC, source text) may grow
\ and abandon its old bytes. The pool is pointer-free, so a grow is a plain
\ copy, and it resets in NEW alongside ATOMN and PARAMN.
1024 constant TERM-NAME-INIT
create ATOMA-BOOT MAXATOM-INIT cells allot
create ATOMU-BOOT MAXATOM-INIT cells allot
create ATOMK-BOOT MAXATOM-INIT cells allot
SCRATCH{
variable ATOMN
TABLE-BASE TERM-NAME-P   variable TERM-NAME-N   variable TERM-NAME-CAP
}SCRATCH
variable RIGID-N
variable RGN-N   variable EXT-N   variable GEN-N
variable RGN-MARK   \ the first region id a definition body mints (SIG-INPUT-FRESH)
variable FB-N       \ fresh-name keys below FB-N may be body-supplied (SIG-BODY-FRESH)
\ One entry per fresh-name key: the body's variable, 0 if none, and one atom
\ spelling the name.
SCRATCH{
TABLE-BASE FB-P   variable FB-CAP
}SCRATCH
2 constant FB-WIDTH
: FB-VAR ( n -- ^n ) FB-WIDTH * cells FB-P @ + ;
: FB-NAME ( n -- ^n ) FB-WIDTH * 1 + cells FB-P @ + ;
variable SCOPE-N   1 SCOPE-N !
256 constant SCOPE-PARENT-INIT
create SCOPE-PARENT-BOOT SCOPE-PARENT-INIT cells allot
PERSISTED-TABLE-BASE SCOPE-PARENT-P
create SCOPE-SECOND-BOOT SCOPE-PARENT-INIT cells allot
PERSISTED-TABLE-BASE SCOPE-SECOND-P
variable SCOPE-PARENT-CAP
SCOPE-PARENT-BOOT SCOPE-PARENT-P !  SCOPE-PARENT-INIT SCOPE-PARENT-CAP !
SCOPE-SECOND-BOOT SCOPE-SECOND-P !
: SCOPE-PARENTS ( -- ^n ) SCOPE-PARENT-P @ ;
: SCOPE-SECONDS ( -- ^n ) SCOPE-SECOND-P @ ;
: SCOPE-PARENT-ENSURE ( n -- ) {: need:n :}
   need SCOPE-PARENT-CAP @ <= IF EXIT THEN
   need SCOPE-PARENT-CAP @ 2 * max {: cap:n :}
   SCOPE-PARENT-P @ SCOPE-PARENT-CAP @ cells cap cells ARENA-BYTES-GROW SCOPE-PARENT-P !
   SCOPE-SECOND-P @ SCOPE-PARENT-CAP @ cells cap cells ARENA-BYTES-GROW SCOPE-SECOND-P !
   cap SCOPE-PARENT-CAP ! ;
: SCOPE-PARENT@ ( n -- n ) PAY cells SCOPE-PARENTS + @ ;
: SCOPE-SECOND@ ( n -- n ) PAY cells SCOPE-SECONDS + @ ;
PERSISTED-TABLE-BASE ATOMA-P
PERSISTED-TABLE-BASE ATOMU-P   PERSISTED-TABLE-BASE ATOMK-P   variable ATOM-CAP
ATOMA-BOOT ATOMA-P !   ATOMU-BOOT ATOMU-P !   ATOMK-BOOT ATOMK-P !   MAXATOM-INIT ATOM-CAP !
: ATOMA ( -- ^n ) ATOMA-P @ ;
: ATOMU ( -- ^n ) ATOMU-P @ ;
: ATOMK ( -- ^n ) ATOMK-P @ ;
: ATOM-ENSURE ( n -- ) {: need:n :}
   need ATOM-CAP @ <= IF exit THEN
   need ATOM-CAP @ 2 * max {: nc:n :}
   ATOMA-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMA-P !
   ATOMU-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMU-P !
   ATOMK-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMK-P !
   nc ATOM-CAP ! ;
: ATOMA-FIELD ( n -- ^n )
   cells ATOMA + ;
: TERM-NAMES ( -- ^u8 ) TERM-NAME-P @ ;
: TERM-NAME-AT ( str ^u8 -- ) {: s:str base:^ :}
   s STR:DATA  base TERM-NAME-N @ +  s STR:LEN >span  ARENA-COPY ;
\ s may lie in the old pool, whose bytes the grow moves: it is read at its
\ offset in the grown pool.
: TERM-NAME-GROW ( str n -- ) {: s:str nc:n :}
   TERM-NAMES {: old:^ :}  TERM-NAME-CAP @ {: ob:n :}
   s STR:DATA old - {: off:n :}
   off 0 < 0=  off ob <  and {: inside:bool :}
   old ob nc ARENA-BYTES-GROW {: nb:^ :}
   inside IF nb off + s STR:LEN >str ELSE s THEN  nb TERM-NAME-AT
   nb TERM-NAME-P !  nc TERM-NAME-CAP ! ;
: TERM-NAME+ ( str -- n ) {: s:str :}
   TERM-NAME-N @ s STR:LEN + {: end:n :}
   end TERM-NAME-CAP @ > IF
      s  end TERM-NAME-CAP @ 2 * max TERM-NAME-INIT max  TERM-NAME-GROW
   ELSE s TERM-NAMES TERM-NAME-AT THEN
   TERM-NAME-N @  end TERM-NAME-N ! ;
: RIGID-RESET ( -- )
   1 RIGID-N !   1 RGN-N !   1 EXT-N !   1 GEN-N !   1 RGN-MARK !   0 FB-N !   1 SCOPE-N ! ;
\ Shared catch-all domain: fresh-mask-* and every non-domain fresh atom mint
\ here.
: RIGID-FRESH ( -- n )
   RIGID-N @ dup 1+ RIGID-N ! ;
\ Restarts at each NEW (RIGID-RESET): no scope id outlives it, as no stored effect holds
\ one and NEW writes the kept top row out first. Never rewound otherwise.
: SCOPE-FRESH ( -- n )
   SCOPE-N @ 1+ SCOPE-PARENT-ENSURE
   0 SCOPE-N @ cells SCOPE-PARENTS + !
   0 SCOPE-N @ cells SCOPE-SECONDS + !
   SCOPE-N @ dup 1+ SCOPE-N ! MK-SCOPE ;
: SCOPE-CHILD-FRESH ( n -- n ) {: parent:n :}
   SCOPE-FRESH dup PAY cells SCOPE-PARENTS + parent swap ! ;
: SCOPE-DOUBLE-FRESH ( n n -- n ) {: parent:n second:n :}
   parent SCOPE-CHILD-FRESH dup PAY cells SCOPE-SECONDS + second swap ! ;
: RGN-FRESH ( -- n )
   RGN-N @ dup 1+ RGN-N ! ;
: EXT-FRESH ( -- n )
   EXT-N @ dup 1+ EXT-N ! ;
: GEN-FRESH ( -- n )
   GEN-N @ dup 1+ GEN-N ! ;
\ A fresh name's domain past its stripped `fresh-` prefix: 1 region, 2 extent,
\ 3 generation, 0 for mask- and any other name (the RIGID-FRESH space).
: RIGID-NAME-DOMAIN ( str -- n ) {: s:str :}
   s STR:LEN 7 >= IF s STR:DATA 7 >str s" region-" STR:= IF 1 EXIT THEN THEN
   s STR:LEN 7 >= IF s STR:DATA 7 >str s" extent-" STR:= IF 2 EXIT THEN THEN
   s STR:LEN 4 >= IF s STR:DATA 4 >str s" gen-"    STR:= IF 3 EXIT THEN THEN
   0 ;
: RIGID-AK-MINT ( str -- n )
   RIGID-NAME-DOMAIN {: d:n :}
   d 1 = IF RGN-FRESH EXIT THEN
   d 2 = IF EXT-FRESH EXIT THEN
   d 3 = IF GEN-FRESH EXIT THEN
   RIGID-FRESH ;
: MK-ATOM-K ( str n -- n ) {: s:str k:n :}
   ATOMN @ 1 + ATOM-ENSURE
   s TERM-NAME+ ATOMN @ ATOMA-FIELD !
   s STR:LEN ATOMN @ cells ATOMU + !
   k ATOMN @ cells ATOMK + !
   ATOMN @ TAG-SHIFT lshift T-ATOM or
   ATOMN @ 1 + ATOMN ! ;
: MK-ATOM ( str -- n )
   0 MK-ATOM-K ;
: ATOM>A ( n -- ^u8 ) TERM-NAMES swap PAY ATOMA-FIELD @ + ;
: ATOM>U ( n -- n ) PAY cells ATOMU + @ ;
: ATOM>K ( n -- n ) PAY cells ATOMK + @ ;

64 constant MAXPARAM-INIT
\ PARGP is the flat per-param arg pool: each param term stores its args as the
\ run [PARAMOFF[p], PARAMOFF[p]+argc), so any arity fits. Cells hold term codes
\ (pointer-free), so a grow is a byte copy; it resets in NEW with PARAMN.
64 constant PARG-INIT
\ PARAM-SCR is the reentrant parse and replay scratch: it holds the args pushed
\ across all open nesting levels, so its depth is a nesting peak, not an arity.
32 constant PARAM-SCR-INIT
SCRATCH{
variable PARAMN
variable PARAM-SCR-N
TABLE-BASE PARAMA-P   \ name offsets in TERM-NAMES
TABLE-BASE PARAMU-P   TABLE-BASE PARAMC-P
TABLE-BASE PARAMFAM-P   \ resolved family-id per param term (identity)
TABLE-BASE PARAMOFF-P   \ arg-run start index into the flat PARGP pool
TABLE-BASE PARAMHID-P   \ hidden physical-field slot+1 per param term (0 = logical)
TABLE-BASE PARAMCPG-P   \ the TWALK-GEN of the E-COPY that last copied each param term
TABLE-BASE PARAMCPO-P   \ the node offset that copy answered
variable TWALK-GEN   \ bumped by TWALK-RESET, so the walk stamps need no clearing
TABLE-BASE PARAMNW-P   \ two cells per param term: the greatest age NEWEST* found in it, the NW-GEN it holds at
\ Bumped by each entry of the occurs walk, which alone reads and writes its stamps.
variable OCC-GEN
TABLE-BASE PARAMOG-P   \ the OCC-GEN of the walk that found nothing under each param term
TABLE-BASE PARAMFV-P   \ FV when each param term was made, above every id its args held then
\ A param term's stamp: the term, context and CUR-LIT this UNIFY-GEN paired it
\ with. A repeat is dropped: a drive stops at its first failure, so that passed.
variable UNIFY-GEN
TABLE-BASE PARAMUG-P   \ the UNIFY-GEN that last paired each param term
TABLE-BASE PARAMUB-P   \ the term it was paired with
TABLE-BASE PARAMUC-P   \ the packed context of that pair
TABLE-BASE PARAMUL-P   \ the CUR-LIT of that pair
TABLE-BASE PARGP-P   variable PARG-N   variable PARG-CAP-V
TABLE-BASE PARAM-SCR-P
variable PARAM-CAP     variable PARAM-SCR-CAP-V
}SCRATCH
: PARAMA ( -- ^n ) PARAMA-P @ ;
: PARAMU ( -- ^n ) PARAMU-P @ ;
: PARAMC ( -- ^n ) PARAMC-P @ ;
: PARAMFAM ( -- ^n ) PARAMFAM-P @ ;
: PARAMOFF ( -- ^n ) PARAMOFF-P @ ;
: PARAMHID ( -- ^n ) PARAMHID-P @ ;
: PARAMCPG ( -- ^n ) PARAMCPG-P @ ;
: PARAMCPO ( -- ^n ) PARAMCPO-P @ ;
: PARAMNW ( -- ^n ) PARAMNW-P @ ;
: PARAMOG ( -- ^n ) PARAMOG-P @ ;
: PARAMFV ( -- ^n ) PARAMFV-P @ ;
: PARAMUG ( -- ^n ) PARAMUG-P @ ;
: PARAMUB ( -- ^n ) PARAMUB-P @ ;
: PARAMUC ( -- ^n ) PARAMUC-P @ ;
: PARAMUL ( -- ^n ) PARAMUL-P @ ;
: PARGP ( -- ^n ) PARGP-P @ ;
: PARG-ENSURE ( n -- ) {: need:n :}
   PARG-N @ need + PARG-CAP-V @ <= IF exit THEN
   PARG-N @ need + PARG-CAP-V @ 2 * max PARG-INIT max {: nc:n :}
   PARGP-P @ PARG-CAP-V @ cells nc cells ARENA-BYTES-GROW PARGP-P !
   nc PARG-CAP-V ! ;
: PARAM-SCR ( -- ^n ) PARAM-SCR-P @ ;
: PARAM-SCR-ENSURE ( -- )
   PARAM-SCR-N @ PARAM-SCR-CAP-V @ < IF exit THEN
   PARAM-SCR-N @ 1 + PARAM-SCR-CAP-V @ 2 * max PARAM-SCR-INIT max {: nc:n :}
   PARAM-SCR-P @ PARAM-SCR-CAP-V @ cells nc cells ARENA-BYTES-GROW PARAM-SCR-P !
   nc PARAM-SCR-CAP-V ! ;
: PARAM-ENSURE ( n -- ) {: need:n :}
   need PARAM-CAP @ <= IF exit THEN
   need PARAM-CAP @ 2 * max MAXPARAM-INIT max {: nc:n :}
   PARAMA-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMA-P !
   PARAMU-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMU-P !
   PARAMC-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMC-P !
   PARAMFAM-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMFAM-P !
   PARAMOFF-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMOFF-P !
   PARAMHID-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMHID-P !
   PARAMCPG-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMCPG-P !
   PARAMCPO-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMCPO-P !
   T-PARAM TWALK-BASE @ PARAM-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW
   T-PARAM TWALK-BASE !
   PARAMNW-P @ PARAM-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW PARAMNW-P !
   T-PARAM KEY-BASE @ PARAM-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW  T-PARAM KEY-BASE !
   PARAMOG-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMOG-P !
   PARAMFV-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMFV-P !
   PARAMUG-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMUG-P !
   PARAMUB-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMUB-P !
   PARAMUC-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMUC-P !
   PARAMUL-P @ PARAM-CAP @ cells nc cells ARENA-BYTES-GROW PARAMUL-P !
   nc PARAM-CAP ! ;

\ --- resolved type-family (TFAM) identity for T-PARAM terms. The registry
\ lives in src/core/type-family.f, loaded after checker.f, so its queries are
\ friend hooks. Each gets a registry-not-loaded default here and is rebound by
\ type-family.f at prefix load. The TFAM-CON-LIN, TFAM-MEMBERS, TFAM-LIN-N
\ and TFAM-MAY-LIN hooks have no default: their call sites never run before
\ type-family.f installs them, and an unset one fails closed (DEFER-UNSET).
defer TFAM-RESOLVE-XT ( str str -- n bool )   \ pkg + name -> family id, true | false
defer TFAM-CLAIMED?-XT ( str -- bool )             \ some scope reads the token as a family (any package, either visibility)
defer TFAM-ARITY-XT ( n -- n )                          \ family id -> declared arity
defer TFAM-LAYOUT?-XT ( n -- bool )                     \ family id occupies an ADT layout
defer TFAM-CELL?-XT ( n -- bool )                       \ family id is a scalar cell kind (TK-CELL)
defer TFAM-WRAP?-XT ( n -- bool )                       \ family id is a product of one field, none a buffer
defer TFAM-PKG-XT ( n -- str )                     \ family id -> declaring package
defer REG-EXT-AOT-FAMILY-NAME-XT ( n -- str )      \ canonical persisted family spelling
defer TFAM-WIDTH-XT ( n -- n )                           \ declared logical width in stack cells, params-as-cells
defer TFAM-INST-LAYOUT-XT ( n -- n n )                  \ resolved term -> INSTANTIATED width in stack cells, storage bytes (0 unless a product)
defer TFAM-INST-PLACES-XT ( n -- n )                    \ resolved term -> places column of its cells in its storage, 0 when each lies at its cell
defer TFAM-INST-STRIDE?-XT ( n -- bool )                \ resolved layout term steps by its family's committed stride
defer TFAM-WIDTH-SLOT-XT ( n n -- bool )                \ family id + arg slot -> the instantiated width READS that slot
defer TFAM-SCOPE-SLOT-XT ( n n -- bool )                \ family id + arg slot -> a scope parameter
defer TFAM-REGION-SLOT-XT ( n n -- bool )               \ family id + arg slot -> a region identity
defer TFAM-TYPE-SLOT-XT ( n n -- bool )                 \ family id + arg slot -> a phantom element type
1 constant PAIRS-FORWARD   2 constant PAIRS-FLIPPED
\ Family id + arg slot -> 0 for a slot held beneath storage or whose family hides its
\ members, else the PAIRS- bits its argument pairs by; one no member holds pairs forward.
defer TFAM-PAIR-SLOT-XT ( n n -- n )
\ Family id + arg slot -> 1 << sign for each sign a cast walk at CAST-POS reaches
\ the slot at through its members, ORed with REACH-QUOTED inside a quotation type.
defer TFAM-SLOT-REACH-XT ( n n -- n )
128 constant REACH-QUOTED
defer TFAM-CON-LIN-XT ( n -- bool )                     \ family schemas contain a concrete linear value
defer TFAM-MEMBERS-XT ( n -- n )                        \ layout term -> row of its field and variant payload types, instantiated over its args
defer TFAM-LIN-N-XT ( n -- n )                         \ instantiated owning schema's linear capability count
defer TFAM-MAY-LIN-XT ( n -- bool )                    \ possible ownership in an open schema
\ Dates the families' facts: it moves at each change type-family.f makes that can alter
\ one and at each store swap. It starts at 1 so a zeroed memo cell never looks current.
variable TFM-EPOCH   1 TFM-EPOCH !
: TFM-EPOCH+ ( -- ) TFM-EPOCH @ 1 + TFM-EPOCH !  1 FOUND-GEN +! ;
defer CTOR-SYM?-XT ( n -- bool )                       \ symbol is a generated constructor (sum variant, product make/unmake)
variable FIELD-FAM   -1 FIELD-FAM !              \ reserved family-id of the internal `field` ctor
variable LOAN-FIELD-FAM -1 LOAN-FIELD-FAM !
variable C2-READ-FAM   -1 C2-READ-FAM ! \ reserved bounded shared-view family
variable C2-MUT-FAM    -1 C2-MUT-FAM ! \ reserved bounded exclusive-view family
variable C2-INIT-FAM   -1 C2-INIT-FAM ! \ reserved initialized-storage element family
variable C2-ROOT-FAM   -1 C2-ROOT-FAM ! \ reserved region term of the view WITH-MUT lends
variable WIDTH-FAM  -1 WIDTH-FAM !
variable WIDTH-IN-FAM  -1 WIDTH-IN-FAM !
variable EFFECT-TYPE-FAM  -1 EFFECT-TYPE-FAM !
variable C2-RECORDS-FAM -1 C2-RECORDS-FAM ! \ reserved initialized table control
variable C2-STOW-FAM -1 C2-STOW-FAM ! \ package C2-MEM's stow-layout
variable SPAN-FAM -1 SPAN-FAM ! \ package SPAN's span
variable NULLABLE-FAM -1 NULLABLE-FAM ! \ the built-in nullable
0 constant STR-FAM          \ `str`, a string as one value: the first family
\ Set while a file whose first line is split-str runs, and what it evaluates:
\ rows a token is checked against read each str as ^u8 n.
variable CHECKER-SPLIT-STR  0 CHECKER-SPLIT-STR !
\ Whether a file's source begins with the line split-str, which marks the file.
: SPLIT-STR-FILE? ( str -- bool ) {: s:str :}
   s STR:LEN 9 < IF 0 0= 0= EXIT THEN
   s STR:DATA 9 >str s" split-str" STR:= 0= IF 0 0= 0= EXIT THEN
   s STR:LEN 9 = IF 0 0= EXIT THEN
   s STR:DATA 9 + c@ 10 = ;

\ The `tile` and `uniform` family ids, captured by type-family.f at
\ registration. A word whose declared effect consumes a `tile` and produces a
\ `uniform` is a block reduction lowered with `bar.sync`, sound only under
\ block-uniform control. 0 means the registry is not loaded: no detection.
variable PTX-TILE-FAM      0 PTX-TILE-FAM !
variable PTX-UNIFORM-FAM   0 PTX-UNIFORM-FAM !
\ cp.async pipeline-slot typestate: the `cpp-committed` and `cpp-ready` family
\ ids, captured with tile and uniform. The WAIT step ( cpp-committed<p> --
\ cpp-ready<p> ) retires the copy group and fences with `bar.sync`; as the only
\ sound way to make a ready slot it is the same block-uniform barrier as the
\ tile->uniform reduction, and meets CTL-BARRIER at the same choke
\ (PTX-BARRIER-ROWS?/BARRIER-CUR?). 0 means no detection.
variable PTX-CPCOMMITTED-FAM   0 PTX-CPCOMMITTED-FAM !
variable PTX-CPREADY-FAM       0 PTX-CPREADY-FAM !
\ OR CTL-BARRIER into a symbol's control flags. A `defer` so
\ E-ADD-EFFECT calls it with a known effect; the default drops the sym until
\ PTX-BARRIER-SET installs.
defer PTX-BARRIER-SET-XT ( n -- )

\ A successful scan used only for native call shapes grants no source authority.
\ Its recovery use stands, as every check's does: the native compiler withholds
\ the definition the scan checked for it.
\ The scope and the late publication hook belong to this checker instance. The
\ private hook is armed after NORETS is available; declaration dispatch still
\ belongs to the retained source owner before that point.
;package
