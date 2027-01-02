\ check/term.f - CHECK-TERM owns term cells, quotation facts and the family ids.
\ A term read through the wrong plane would bind another variable.

package CHECK
private
package TERM
using BASE
using REG

EXPORT ARENA-PAGES:ARENA-ALLOC-BYTES-FOR
EXPORT ARENA-PAGES:ARENA-BYTES-GROW
EXPORT POINTER-STORAGE:OPTION-CELL

EXPORT BOOT:scratch-cell-mark
EXPORT BOOT:xt!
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
public
8 constant MAXTV-INIT
private
public
31 constant TV-PLANES
private
public
8 constant LINE-CELLS            \ cells in a 64-byte cache line
private
public
$7FFFFFFFFFFFFFFF TV-PLANES CELL * / 2 LINE-CELLS * - constant TV-MAX-CAP
private
public
variable TV-CAP   TV-CAP scratch-cell-mark   0 TV-CAP !
private
public
: MAXTV ( -- n ) TV-CAP @ ;
private

\ TVK-RAW marks a var minted by a raw storage definer
\ (here , create variable) or by a constant whose value's type is unknown: it
\ admits only a plain scalar and never absorbs a nominal atom, arity-0 family,
\ layout or nominal-bearing pointer. TVK starts at TVK-ANY (zero) when FRESH mints
\ the var; stored effect records (EN.B on var nodes) keep it in an image.
public
TABLE-BASE TVT-P     TABLE-BASE RVT-P
private
public
TABLE-BASE VRC-TV-P  TABLE-BASE VRC-RV-P   TABLE-BASE VRI-TV-P  TABLE-BASE VRI-RV-P
private
public
TABLE-BASE EC-TV-P   TABLE-BASE EC-RV-P    TABLE-BASE EI-TV-P   TABLE-BASE EI-RV-P
private
public
TABLE-BASE TVK-P
private
public
TABLE-BASE NSCOPE-P   \ orthogonal storage restriction for type and row vars
private
public
TABLE-BASE NLINEAR-P  \ why a type var takes no linear value (NLINEAR-WHY)
private
public
TABLE-BASE TVP-P      \ how a type var was bound (TV-BIND)
private
public
TABLE-BASE QCON-IDS-P   TABLE-BASE QCON-KINDS-P
private
public
TABLE-BASE QCON-RIDS-P  TABLE-BASE QCON-NLIN-P
private
public
TABLE-BASE QCON-SEEN-P   \ a taint row reached the var before its contract was taken
private
\ A var E-I-TV minted: its record's offset + 1 (0 for none) and its id there.
public
TABLE-BASE TVO-P  TABLE-BASE TVI-P
private
\ A var's letter, the one its signature or stored effect names it by; 0 for none.
public
TABLE-BASE TVS-P
private
\ The letter E-LET-PLAN gives a var of the effect being stored, plus one; 0 for none.
public
TABLE-BASE EC-LET-P
private
\ One plus the trail index of a var's latest standing TVT entry; with none
\ standing, 0 or one plus the index of an entry since dropped.
public
TABLE-BASE TVT-AT-P
private
\ The OLDR-GEN of the latest REACH-OLD that reached the var or row id.
public
TABLE-BASE OLDR-P
private
\ The NW-GEN of the latest NEWEST* epoch that found the var or row id unbound.
public
TABLE-BASE NWR-P
private
\ A var or row id's age (AGE@), kept as its id less the age, so a zero cell reads as the id.
public
TABLE-BASE AGE-P
private
\ The FOUND-GEN at which TYPE-KEY* last found the var unbound, or a rename passed it on.
public
TABLE-BASE FOUND-P
private
\ A type or row var's newest place (MK-PLACE) plus one, 0 for none.
public
TABLE-BASE TVL-P  TABLE-BASE RVL-P
private
\ The LTNT-GEN of the latest taint scan whose kept entry reached the var; an
\ entry's var is minted, so the scan reads it with no TV-READY.
public
TABLE-BASE LTNT-SEEN-P
private

\ A non-empty plane spans an odd number of cache lines, so a var's cells, one
\ per plane, fall in distinct cache sets at every capacity; an empty one spans none.
public
: TV-STRIDE ( n -- n )
   LINE-CELLS 1 - + LINE-CELLS /  dup 0<> IF 1 or THEN  LINE-CELLS * ;
private
public
: TV-BYTES ( n -- n ) TV-STRIDE TV-PLANES * cells ;
private
public
: TV-PLANE ( ^a n n -- ^a ) {: base:^ cap:n plane:n :}
   base plane cap TV-STRIDE * cells + ;
private

public
: TV-COPY-AT ( n ^a ^a n n -- )
   {: plane:n old:^ next:^ oc:n nc:n :}
   old oc plane TV-PLANE next nc plane TV-PLANE oc ARENA-FRESH-COPY ;
private

public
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
private


public
: TV-GROW-CAP ( n -- n ) {: need:n :}
   need MAXTV-INIT max
   TV-CAP @ TV-MAX-CAP 2 / <= IF TV-CAP @ 2 * max THEN ;
private

public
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
private

public
: TV-ENSURE ( n -- ) {: need:n :}
   need TV-CAP @ <= IF EXIT THEN
   need TV-GROW ;
private

public
: TV-ENSURE-MAX ( n n -- ) {: tvn:n rvn:n :}
   tvn rvn max TV-ENSURE ;
private

public
: TV-READY ( -- ) 1 TV-ENSURE ;
private
public
: TVT ( -- ^n ) TV-READY TVT-P @ ;       : RVT ( -- ^n ) TV-READY RVT-P @ ;
private
public
: TVK ( -- ^n ) TV-READY TVK-P @ ;
private
public
: TVO ( -- ^n ) TV-READY TVO-P @ ;       : TVI ( -- ^n ) TV-READY TVI-P @ ;
private
public
: TVS ( -- ^n ) TV-READY TVS-P @ ;       : EC-LET ( -- ^n ) TV-READY EC-LET-P @ ;
private
public
: TVL ( -- ^n ) TV-READY TVL-P @ ;       : RVL ( -- ^n ) TV-READY RVL-P @ ;
private
public
: NSCOPE ( -- ^n ) TV-READY NSCOPE-P @ ;
private
public
: TVP ( -- ^n ) TV-READY TVP-P @ ;
private
public
: TVT-AT ( -- ^n ) TV-READY TVT-AT-P @ ;
private
public
: OLDR ( -- ^n ) TV-READY OLDR-P @ ;
private
public
: NWR ( -- ^n ) TV-READY NWR-P @ ;
private
\ Var or row id's age; the id is minted, so the planes are mapped. It takes no branch, so T0 copies
\ it into each caller.
public
: AGE@ ( n -- n ) dup cells AGE-P @ + @ - ;
private
SCRATCH{
\ The generation FOUND-P marks and FOUND-STAMP facts are kept at; 0 before its first move.
public
variable FOUND-GEN
private
}SCRATCH
\ Var id's found mark; the id is minted, so the planes are mapped. They take no branch, so T0 copies
\ them into each caller.
public
: FOUND! ( n -- ) FOUND-GEN @ swap cells FOUND-P @ + ! ;
private
public
: FOUND? ( n -- bool ) cells FOUND-P @ + @ FOUND-GEN @ = ;
private
public
: QCON-IDS ( -- ^n ) TV-READY QCON-IDS-P @ ;
private
public
: QCON-KINDS ( -- ^n ) TV-READY QCON-KINDS-P @ ;
private
public
: QCON-RIDS ( -- ^n ) TV-READY QCON-RIDS-P @ ;
private
public
: QCON-NLIN ( -- ^n ) TV-READY QCON-NLIN-P @ ;
private
public
: QCON-SEEN ( -- ^n ) TV-READY QCON-SEEN-P @ ;
private
\ NSCOPE cell: 0 takes any scope; NS-KEPT none, on a block var a type keeping its quotation;
\ NS-HELD what a word with no body takes (NO-SCOPE?*); NS-LEFT a block only the run judges.
public
-1 constant NS-KEPT
private
public
1 constant NS-LEFT
private
public
2 constant NS-HELD
private
public
: NSCOPE-OF ( n -- n ) cells NSCOPE + @ ;
private
public
: NSCOPE-SET ( n n -- ) {: state:n id:n :} state id cells NSCOPE + ! ;
private
public
: NSCOPE@ ( n -- bool ) NSCOPE-OF 0 <> ;
private
public
: NSCOPE! ( n -- ) NS-KEPT swap NSCOPE-SET ;
private
public
: NLINEAR ( -- ^n ) TV-READY NLINEAR-P @ ;
private
\ A var's NLINEAR cell: 0 takes any type. MD-STORED-LINEAR binds only a type a
\ cast's stored position may name; a taint row's reason binds no linear value.
public
68 constant MD-STORED-LINEAR \ a type bound to a stored type variable may hold a linear value (STORED-TAKES?, TV-HOLD! STORED-TERM-HIT)
private
public
: NLINEAR-WHY ( n -- n ) cells NLINEAR + @ ;
private
public
: NLINEAR@ ( n -- bool ) NLINEAR-WHY 0 <> ;
private
public
: NLINEAR! ( n n -- ) {: why:n id:n :} why id cells NLINEAR + ! ;
private
\ TVP bits: bound from a provided side; as the first term, so it moves down;
\ by a strict pair or none, so it stays; by a literal, its CP-NUM? fact from bit 16.
public
1 constant TVP-PROV   2 constant TVP-DOWN   4 constant TVP-FIX   8 constant TVP-LIT
private
public
16 constant TVP-TURN-UP   32 constant TVP-TURN-DOWN
private
public
: TV-HOW ( n -- n ) cells TVP + @ ;
private
public
: TV-PROV? ( n -- bool ) TV-HOW TVP-PROV and 0 <> ;
private
public
: VRC-TV ( -- ^n ) TV-READY VRC-TV-P @ ; : VRC-RV ( -- ^n ) TV-READY VRC-RV-P @ ;
private
public
: VRI-TV ( -- ^n ) TV-READY VRI-TV-P @ ; : VRI-RV ( -- ^n ) TV-READY VRI-RV-P @ ;
private
public
: EC-TV ( -- ^n ) TV-READY EC-TV-P @ ;   : EC-RV ( -- ^n ) TV-READY EC-RV-P @ ;
private
public
: EI-TV ( -- ^n ) TV-READY EI-TV-P @ ;   : EI-RV ( -- ^n ) TV-READY EI-RV-P @ ;
private

public
0 constant TVK-ANY
private
public
1 constant TVK-RAW
private
public
2 constant RVK-QUOT  \ implicit callback tail: fixed window when compared as a value
private
public
3 constant RVK-INFERRED  \ literal tail: fresh per call, extensible to a declared window
private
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
public
4 constant TVK-NULL
private
public
5 constant TVK-DBASE
private
\ TVK-OFF: provenance of a pointer stepped by an offset, not a fence: a stepped
\ null is a computed address, and a stepped pointer addresses no whole value.
public
6 constant TVK-OFF
private
public
7 constant TVK-SCOPE   \ a non-value scope parameter, never an allocation identity
private
public
8 constant TVK-REGION  \ a rigid allocation domain, never a value or scope
private
public
9 constant TVK-CELL    \ a declared or fetched physical cell; cannot later become wide
private
\ TVK-BASE-ONLY is a pattern, not a fence: the base operand of a pointer-distance
\ row. It binds only the pointee of a base address (BASE-KIND?) and rejects
\ every other term, so that row matches
\ `X NULL-PTR -` without equating X's pointee with the null's: a distance reads
\ no storage. It never outlives its row: RAW-BLOCK? either binds it into the
\ base address's class or raises it to that class's kind, and TRY-EFF fails the
\ row when it did neither.
public
10 constant TVK-BASE-ONLY
private
global
\ TVK-STORED: any stored type, a wide record included, for a variable met only
\ in stored positions; a one-cell use meets it away, a step makes it ANY.
11 constant TVK-STORED
private
\ TVK-ADDR: the pointee of a row that reads, writes and sizes nothing through
\ the pointer, so any type, any family included; an inferred signature keeps it.
public
12 constant TVK-ADDR
private
\ TVK-MOVED: a var moved at one cell, a signed word's or a call's copy of one:
\ it takes a one-cell layout value; any other use makes it TVK-CELL.
public
13 constant TVK-MOVED
private
\ TVK-UNSIZED: an open input's var the body only moves, or a pointee `@` or `!`
\ reaches through such a var or its address, its width open: it takes the whole
\ value the body or the literal's consumer names.
public
14 constant TVK-UNSIZED
private
\ TVK-NOMINAL: a var `=` compares by identity; NOMINAL-TAKES? says what it takes.
\ Its facts tag is `newtype`: `nominal` tags a control fact.
public
15 constant TVK-NOMINAL
private
\ MEM-MARK, bits 8-9 of a live or saved TVK cell: no type narrower binds the
\ var. 0 none, 1 a cell, 2 four bytes, 3 two bytes.
public
$300 constant MEM-MARK
private
\ RAW-CELL, bit 10 of a live or saved TVK cell: the var types an undeclared
\ cell's storage, moved whole, so it never binds bool, char, u16 or u32.
public
$400 constant RAW-CELL
private
\ The bits a kind change keeps.
public
MEM-MARK RAW-CELL or constant KIND-MARKS
private
public
: KIND-CELL ( n -- ^n ) cells TVK + ;
private
\ The kind in a TVK cell or a saved one, without its marks.
public
: KIND-OF ( n -- n ) $FF and ;
private
public
: TVK@ ( n -- n ) KIND-CELL @ KIND-OF ;
private
public
: TVK! ( n n -- )
   tuck KIND-CELL                                 \ id k c
   2dup @ KIND-OF  swap KIND-OF <> IF  rot FOUND? IF 1 FOUND-GEN +! THEN  ELSE  rot drop  THEN
   dup @ KIND-MARKS and rot or swap ! ;
private
public
: RAW-CELL? ( n -- bool ) KIND-CELL @ RAW-CELL and 0 <> ;
private
\ Marks var id a raw cell's, untrailed, as a definer's effect is built.
public
: RAW-CELL! ( n -- ) KIND-CELL dup @ RAW-CELL or swap ! ;
private
\ The least bytes the mark in TVK cell or saved kind n stands for, 0 for none.
public
: MARK>BYTES ( n -- n )
   8 rshift 3 and  dup 1 = IF drop CELL EXIT THEN
   dup 2 = IF drop 4 EXIT THEN
   3 = IF 2 ELSE 0 THEN ;
private
\ The mark bits for a least size of 0, 2, 4 or CELL bytes.
public
: BYTES>MARK ( n -- n )
   dup CELL = IF drop $100 EXIT THEN
   dup 4 = IF drop $200 EXIT THEN
   2 = IF $300 ELSE 0 THEN ;
private
\ The least bytes var id is stored in: 0, 2, 4 or CELL.
public
: MEM-BYTES ( n -- n ) KIND-CELL @ MARK>BYTES ;
private
\ Sets var id's least stored size to bytes, untrailed.
public
: MEM-SET ( n n -- ) {: bytes:n id:n :}
   id KIND-CELL dup @ MEM-MARK invert and  bytes BYTES>MARK or  swap ! ;
private
public
: TVO@ ( n -- n ) cells TVO + @ ;
private
public
: TVO! ( n n -- ) cells TVO + ! ;
private
public
: TVI@ ( n -- n ) cells TVI + @ ;
private
public
: TVI! ( n n -- ) cells TVI + ARENA-CELL! ;
private
public
: TVS@ ( n -- n ) cells TVS + @ ;
private
public
: TVS! ( n n -- ) cells TVS + ! ;
private
public
: TVK-RAW? ( n -- bool ) TVK@ TVK-RAW = ;
private
public
: BASE-KIND? ( n -- bool )
   dup TVK-NULL = swap TVK-DBASE = or ;
private
public
: ANY-KIND? ( n -- bool )
   dup TVK-ANY = over TVK-STORED = or swap TVK-ADDR = or ;
private
\ Permanent (untrailed) marks for build-time contexts (prim and signature build,
\ freshening); unification uses the trailed TVK-RAISE-TO.
public
: TVK-RAW! ( n -- ) TVK-RAW swap TVK! ;
private
public
: TVK-NULL! ( n -- ) TVK-NULL swap TVK! ;
private
public
: TVK-DBASE! ( n -- ) TVK-DBASE swap TVK! ;
private
public
: TVK-OFF! ( n -- ) TVK-OFF swap TVK! ;
private
public
: TVK-SCOPE! ( n -- ) TVK-SCOPE swap TVK! ;
private
public
: TVK-REGION! ( n -- ) TVK-REGION swap TVK! ;
private
public
: TVK-CELL! ( n -- ) TVK-CELL swap TVK! ;
private
public
: TVK-BASE-ONLY! ( n -- ) TVK-BASE-ONLY swap TVK! ;
private
public
: TVK-STORED! ( n -- ) TVK-STORED swap TVK! ;
private
public
: TVK-ADDR! ( n -- ) TVK-ADDR swap TVK! ;
private
public
: TVK-MOVED! ( n -- ) TVK-MOVED swap TVK! ;
private
public
: TVK-NOMINAL! ( n -- ) TVK-NOMINAL swap TVK! ;
private
public
: TVK-UNSIZED! ( n -- ) TVK-UNSIZED swap TVK! ;
private
public
: MOVE-KIND? ( n -- bool ) dup TVK-MOVED = swap TVK-UNSIZED = or ;
private
\ The kind an effect stores: an UNSIZED var nothing named is one cell.
public
: PUBLISH-KIND ( n -- n ) dup TVK-UNSIZED = IF drop TVK-MOVED THEN ;
private
\ The kind var id's effect node saves, its marks included.
public
: SAVED-KIND ( n -- n ) {: id:n :}
   id TVK@ PUBLISH-KIND  id KIND-CELL @ KIND-MARKS and or ;
private

\ A meet keeps the stricter of ADDR < STORED < ANY < CELL < NOMINAL < NULL <
\ DBASE < RAW. Row kinds rank 0: no row var meets a type var.
public
: TVK-RANK ( n -- n )
   dup TVK-RAW = IF drop 5 EXIT THEN
   dup TVK-DBASE = IF drop 4 EXIT THEN
   dup TVK-NULL = IF drop 3 EXIT THEN
   dup TVK-NOMINAL = IF drop 2 EXIT THEN
   dup TVK-STORED = IF drop -1 EXIT THEN
   dup TVK-ADDR = IF drop -2 EXIT THEN
   dup TVK-CELL = swap MOVE-KIND? or IF 1 EXIT THEN
   0 ;
private
public
: MOVED>CELL ( n -- n ) dup MOVE-KIND? IF drop TVK-CELL THEN ;
private
\ Two UNSIZED meet as UNSIZED and two move kinds as MOVED; a move kind meets
\ any other kind as CELL does.
public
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
private

public
: TAG TAG-MASK and ;
private

public
: PAY TAG-SHIFT rshift ;
private

public
: MK-CON TAG-SHIFT lshift ;
private

public
: MK-VAR TAG-SHIFT lshift T-VAR or ;
private

public
: MK-ROW TAG-SHIFT lshift S-ROW or ;
private


public
: RVK-QUOT? ( n -- bool ) TVK@ RVK-QUOT = ;
private


public
: RVK-QUOT! ( n -- ) RVK-QUOT swap cells TVK + ! ;
private

public
: RVK-INFERRED! ( n -- ) RVK-INFERRED swap cells TVK + ! ;
private

public
: RVK-IMPLICIT? ( n -- bool )
   dup RVK-QUOT? swap TVK@ RVK-INFERRED = or ;
private

public
: MK-QROW ( n -- n ) dup RVK-QUOT! MK-ROW ;
private

\ The facts tag of a kind, empty for one the type syntax decides: TVK-ANY,
\ TVK-SCOPE, TVK-REGION.
public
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
private

public
: TAG>KIND ( str -- n ) {: s:str :}
   s STR:LEN 0 = IF TVK-ANY EXIT THEN
   TVK-NOMINAL 1 + 1 ?do
      i KIND>TAG$ s STR:= IF i unloop EXIT THEN
   loop
   TVK-ANY ;
private

public
64 constant MAXPTR-INIT
private
SCRATCH{
public
variable PTRN   TABLE-BASE PTRA-P   variable PTR-CAP
private
\ By a pointer's, stale cell's or param's tag, two cells per term of that tag: the stamp its type
\ key holds at, then the key.
TAG-MASK 1 + TABLE-BASES KEY-BASES
}SCRATCH
public
: PTRA ( -- ^n ) PTRA-P @ ;
private
public
: KEY-BASE ( n -- ^^n ) cells KEY-BASES + ;
private

public
: PTR-ENSURE ( n -- ) {: need:n :}
   need PTR-CAP @ <= IF exit THEN
   need PTR-CAP @ 2 * max MAXPTR-INIT max {: nc:n :}
   PTRA-P @ PTR-CAP @ cells nc cells ARENA-BYTES-GROW PTRA-P !
   T-PTR KEY-BASE @ PTR-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW  T-PTR KEY-BASE !
   nc PTR-CAP ! ;
private

public
: MK-PTR ( n -- n )
   PTRN @ 1 + PTR-ENSURE
   PTRN @ cells PTRA + !
   PTRN @ TAG-SHIFT lshift T-PTR or
   PTRN @ 1 + PTRN ! ;
private

public
: PTR>INNER PAY cells PTRA + @ ;
private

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
public
64 constant MAXSTALE-INIT
private
SCRATCH{
public
variable STLN   TABLE-BASE STLA-P   TABLE-BASE STLC-P   variable STL-CAP
private
}SCRATCH
public
: STLA ( -- ^n ) STLA-P @ ;
private
public
: STLC ( -- ^n ) STLC-P @ ;
private

public
: STL-ENSURE ( n -- ) {: need:n :}
   need STL-CAP @ <= IF exit THEN
   need STL-CAP @ 2 * max MAXSTALE-INIT max {: nc:n :}
   STLA-P @ STL-CAP @ cells nc cells ARENA-BYTES-GROW STLA-P !
   STLC-P @ STL-CAP @ cells nc cells ARENA-BYTES-GROW STLC-P !
   T-STALE KEY-BASE @ STL-CAP @ 2 * cells nc 2 * cells ARENA-BYTES-GROW  T-STALE KEY-BASE !
   nc STL-CAP ! ;
private

public
: STALE>INNER ( n -- n ) PAY cells STLA + @ ;
private
public
: STALE-ROW? ( n -- bool )
   dup TAG T-STALE <> IF drop 0 0= 0= EXIT THEN
   PAY cells STLC + @ 0 <> ;
private
public
: STALE-ROW-CATCH ( n -- n ) PAY cells STLC + @ ;
private

\ The one stale term the interpret row gives every cell beneath the cells it
\ knows (TOP-ROW-PAD), minted per load of the bytes (CHECKER-TOP-LOAD; a carried
\ row keeps its own) and marked in the saved row (EN-STALE EN.B), so a read of
\ such a cell is named apart from a cell `catch` left stale (STALE-WHY).
public
variable TOP-UNKNOWN
private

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
public
14 constant DW-MAYJOIN       \ a join or end of a path on which only the run can tell a call returns
private

public
64 constant MAXQE-INIT
private
SCRATCH{
public
variable QEN
private
public
TABLE-BASE QEA-P   TABLE-BASE QXDA-P   TABLE-BASE QXRA-P
private
public
TABLE-BASE QXBA-P   TABLE-BASE QXFA-P   TABLE-BASE QXGA-P   TABLE-BASE QXKA-P
private
public
TABLE-BASE QXCA-P   TABLE-BASE QXHA-P   TABLE-BASE QXOA-P   TABLE-BASE QXOR-P
private
public
TABLE-BASE QXTA-P   TABLE-BASE QXMA-P   TABLE-BASE QXPA-P
private
public
TABLE-BASE QXOG-P   \ the OCC-GEN of the walk that found nothing under each quotation
private
public
TABLE-BASE QXCPG-P   \ the TWALK-GEN of the E-COPY that last copied each quotation term
private
public
TABLE-BASE QXCPO-P   \ the node offset that copy answered
private
\ By a quotation's or param's tag, two cells per term of that tag: the TWALK-GEN
\ of the walk that last passed it, then the context that walk passed it with.
TAG-MASK 1 + TABLE-BASES TWALK-BASES
public
TABLE-BASE QXNW-P   \ two cells per quotation term: the greatest age NEWEST* found in it, the NW-GEN it holds at
private
public
TABLE-BASE QXIA-P
private
public
TABLE-BASE QXLA-P
private
public
variable QE-CAP
private
}SCRATCH
public
: QEA ( -- ^n ) QEA-P @ ;
private
public
: QXDA ( -- ^n ) QXDA-P @ ;   : QXRA ( -- ^n ) QXRA-P @ ;
private
\ QXBA: each quotation's block part, a type variable whose NSCOPE cell says whether it
\ may read locals; bound to a T-SCOPE term, it reads that block's.
public
: QXBA ( -- ^n ) QXBA-P @ ;
private
\ QXFA: what running each quotation adds to its runner's facts, CTL-THROW if it may
\ throw. A join or a call widens a copy; a keep or a back edge, the term itself.
public
: QXFA ( -- ^n ) QXFA-P @ ;
private
\ QXGA: the facts rule C charged each quotation term, the hands it makes when run;
\ they reach whoever hands it a value, whatever the term states.
public
: QXGA ( -- ^n ) QXGA-P @ ;
private
\ QXKA: the window cells, as a throw mask names them, that still hold their inputs when a
\ literal's body returns, or a ticked word's NORET PASS leaves in place; a
\ quotation known only by its type keeps none.
public
: QXKA ( -- ^n ) QXKA-P @ ;
private
\ QXCA: each quotation term's cap (QC-KEEPS).
public
: QXCA ( -- ^n ) QXCA-P @ ;
private
\ QXHA: three cells per quotation term, each a FLOWS index plus one, 0 for none: side 0
\ its newest flow from it, 1 into it, 2 owned by it (FLOW-HEAD).
public
: QXHA ( -- ^n ) QXHA-P @ ;
private
\ QXOA: an own term's HELD-MAKE cell while its rows are not its own yet (Q-OPEN), that negated
\ once they are; 0 for a term whose rows were always its own.
public
: QXOA ( -- ^n ) QXOA-P @ ;
private
\ QXOR: an own term's open record (COPY-REC!) plus one, 0 for none.
public
: QXOR ( -- ^n ) QXOR-P @ ;
private
\ QXTA: an own term's waiting pairs (TWINS-WAIT), QXMA: the made pairs whose got side's source
\ (Q-SOURCE) is this term (MADE+); each the TWINS index of its newest entry plus one, 0 for none.
public
: QXTA ( -- ^n ) QXTA-P @ ;
private
public
: QXMA ( -- ^n ) QXMA-P @ ;
private
\ QXPA: -1 once an own term is paired other than waiting (Q-PAIRED!), else 0.
public
: QXPA ( -- ^n ) QXPA-P @ ;
private
public
: QXOG ( -- ^n ) QXOG-P @ ;
private
public
: QXCPG ( -- ^n ) QXCPG-P @ ;
private
public
: QXCPO ( -- ^n ) QXCPO-P @ ;
private
public
: TWALK-BASE ( n -- ^^n ) cells TWALK-BASES + ;
private
public
: QXNW ( -- ^n ) QXNW-P @ ;
private
\ QXIA: the quotation each copy or instance was made from, 0 for none; a rejection of what a copy was charged names it as that quotation.
public
: QXIA ( -- ^n ) QXIA-P @ ;
private
\ QXLA: the inputs a quotation type marks borrowed (`&`), lent to the quotation for one
\ run, as a mask of input cells from the top of its data input row; 0 for none.
public
: QXLA ( -- ^n ) QXLA-P @ ;
private

public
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
private

\ Unification trail: one entry (id << 4 | tag) per binding, compression link, provenance,
\ kind or scope raise, run record, left call, due pair, or quotation's facts.
public
64 constant TRAIL-INIT
private
SCRATCH{
public
TABLE-BASE TRAIL-P   variable TRAIL-CAP   variable TRAIL-N
private
public
TABLE-BASE TRAIL-OLD-P   \ by trail index: the value a kind, scope, link or provenance entry replaced; for a TVT entry, the TVT-AT stamp it replaced
private
public
TABLE-BASE TRAIL-OPEN-P   \ by trail index: for an entry an open (Q-OPEN) made applying its flows, the trail height its term was copied at plus one, else 0
private
public
variable HOLD-N   \ the open QUOT-PAIR comparisons (hold frames, HOLD-PUSH)
private
\ HOLD-B: ascending, the trail indices of the binds made while a frame is open, each below TRAIL-N.
public
TABLE-BASE HOLD-B-P   variable HOLD-B-CAP   variable HOLD-B-N
private
public
variable TRAIL-PIN   \ trail height + 1 where the rejection's rows were pinned (ROWS-PIN), 0 none
private
public
variable FAIL-MARK   \ 1 + the height the latest failed unify unwound to, 0 none
private
public
variable PIN-FAIL-N  \ AT-PIN puts back FAIL-REC entries below this index on top of the view
private
public
variable PIN-FAIL-FROM  \ AT-PIN puts back FAIL-REC entries from this index
private
public
variable LEFT-CALL   \ 1 + the start of the first token only the run can judge, 0 none
private
public
variable LEFT-END    \ that token's end
private
public
variable LEFT-WHY    \ its DW- code
private
public
PTR-VARIABLE LEFT-NAME-A  variable LEFT-NAME-U   \ the call it names, empty for none
private
public
PTR-VARIABLE MAY-CALL-A  variable MAY-CALL-U     \ the call that made the path PATH-MAY
private
public
variable TAKES-LEFT  \ -1 once a token is left for DW-TAKES, though LEFT-CALL holds an earlier one
private
\ Pairs the definition's facts decide, in walk order: a quotation that runs it, the type it met, each one's facts there,
\ MD- reason (MD-FACT-EXTRA: both must match), token start, end, UNIFY-KIND, a kept rejection's term, KT- bits (0 none).
public
10 constant DUE-WIDTH
private
public
TABLE-BASE DUE-P   variable DUE-CAP   variable DUE-N
private
\ The walk's flows run from FLOW-BASE to FLOW-N; FLOW-CLOSE has followed the trail below FLOW-DONE.
\ BODY-LATE holds the facts a flow charged each body with while another was walked.
public
11 constant FLOW-WIDTH
private
public
TABLE-BASE FLOWS-P   variable FLOWS-CAP   variable FLOW-N   variable FLOW-BASE   variable FLOW-DONE
private
public
TABLE-BASE BODY-LATE-P   variable BODY-LATE-CAP
private
\ The rebinds of the unify running, in order: the variable, its TVT link, its TVP bits, and the
\ flows its bind made: their first REBIND-FLOWS entry and their count.
public
5 constant REBIND-WIDTH
private
public
TABLE-BASE REBINDS   variable REBIND-CAP   variable REBIND-N
private
\ A rebind's flow: the flow's first eight cells.
public
8 constant REBIND-FLOW-WIDTH
private
public
TABLE-BASE REBIND-FLOWS   variable REBIND-FLOW-CAP   variable REBIND-FLOW-N
private
\ PLACE-WIDTH cells: origin, pol, term read plus one, next older plus one, owner, newest flow waiting here plus one,
\ PLACE-FAR, PLACE-APART; a waiting flow: from, POL-FLOW, to, next older, owner, md, role, body, span (2), next older at its place.
public
11 constant PLACE-WIDTH
private
public
TABLE-BASE PLACES-P   variable PLACES-CAP   variable PLACES-N
private
}SCRATCH
public
variable BIND-GEN   \ moves on each bind and each LINKS-MOVED: RENEWS? answers kept at one value hold while it stands
private
\ Moves on each undo or unbind, trail cut or restore, and as terms are given back.
public
variable LINK-GEN
private
public
: LINKS-MOVED ( -- ) 1 BIND-GEN +!  1 LINK-GEN +!  1 FOUND-GEN +! ;
private
public
: TRAIL ( -- ^n ) TRAIL-P @ ;
private
public
: TRAIL-OLD ( -- ^n ) TRAIL-OLD-P @ ;
private
public
: TRAIL-OPEN ( -- ^n ) TRAIL-OPEN-P @ ;
private
public
: PIN-AT ( n -- ) 1 + TRAIL-PIN !  0 PIN-FAIL-N !  0 PIN-FAIL-FROM ! ;
private
public
: UNPIN ( -- ) 0 TRAIL-PIN !  0 PIN-FAIL-N !  0 PIN-FAIL-FROM ! ;
private
public
: TRAIL-RESET ( -- ) 0 TRAIL-N !  0 HOLD-B-N !  UNPIN  0 FAIL-MARK !  LINKS-MOVED ;
private
public
: TRAIL-ENSURE ( n -- ) {: need:n :}
   need TRAIL-CAP @ <= IF exit THEN
   need TRAIL-CAP @ 2 * max TRAIL-INIT max {: nc:n :}
   TRAIL-P @ TRAIL-CAP @ cells nc cells ARENA-BYTES-GROW TRAIL-P !
   TRAIL-OLD-P @ TRAIL-CAP @ cells nc cells ARENA-BYTES-GROW TRAIL-OLD-P !
   TRAIL-OPEN-P @ TRAIL-CAP @ cells nc cells ARENA-BYTES-GROW TRAIL-OPEN-P !
   nc TRAIL-CAP ! ;
private


public
variable OPEN-AT   0 OPEN-AT !   \ while an open (Q-OPEN) runs, its term's copy height (OPEN-REC) plus one, else 0
private

public
: HOLD-B ( -- ^n ) HOLD-B-P @ ;
private
\ The first HOLD-B index whose trail index is mark or above.
public
: HOLD-B-FROM ( n -- n ) {: mark:n :}
   HOLD-B-N @ BEGIN dup 0 > WHILE
      dup 1 - cells HOLD-B + @ mark < IF EXIT THEN
      1 -
   REPEAT ;
private

\ Tags: 0 TVT, 1 RVT, 2 kind, 3 NLINEAR, 4 TRAIL-RAN, 5 a run's first record, 6 LEFT-CALL, 7 TRAIL-KEPT, 8 NSCOPE,
\ 9 a count or cell (0 DUE-N, 1 REBIND-N, 2 FLOW-N, 3 FLOW-DONE, else CELL-TRAIL-ID's), 10 QXFA, 11 QXCA, 12 TVT link, 13 RVT link, 14 TVP, 15 TVS.
public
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
private


public
: TRAIL-LINK ( n n n -- )
   {: old:n id:n tag:n :}
   id tag TRAIL-PUSH
   old  TRAIL-N @ 1 - cells TRAIL-OLD + ! ;
private

\ A tag 9 id for cell k of array c: 0 QXHA, 1 BODY-LATE, 2 PLACES, 3 TVL, 4 RVL, 5 QXGA,
\ 6 an open's (OPEN-CELL), 7 TVO, 8 TVI.
public
: CELL-TRAIL-ID ( n n -- n ) swap 9 * + 4 + ;
private
\ Cell k of a quotation term's trailed cells, eight per term: its rows and QXOA (Q-OPEN), then
\ QXTA, QXMA and QXPA.
public
: OPEN-CELL ( n -- ^n ) {: k:n :}
   k 8 / {: q:n :}   k 8 mod {: j:n :}
   j 4 = IF q cells QXOA + EXIT THEN
   j 5 = IF q cells QXTA + EXIT THEN
   j 6 = IF q cells QXMA + EXIT THEN
   j 7 = IF q cells QXPA + EXIT THEN
   q 32 * j cells + QEA + ;
private

\ Quotation term q was run or handed on at a copy of its tail var id.
public
: TRAIL-RAN ( n n -- ) 4 TRAIL-LINK ;
private

\ Value type t was installed in defer sym.
public
: TRAIL-KEPT ( n n -- ) 7 TRAIL-LINK ;
private

\ Whether trail entry e is a record, which has no slot: a run or a keep.
public
: TRAIL-RECORD? ( n -- bool ) 15 and {: tag:n :}  tag 4 =  tag 5 = or  tag 7 = or ;
private
\ Whether trail entry e stores a quotation's facts or cap.
public
: TRAIL-QUOT? ( n -- bool ) 15 and {: tag:n :}  tag 10 =  tag 11 = or ;
private

\ Retags the first run record at or above trail index mark as its run's first.
public
: TRAIL-RAN-FIRST ( n -- )
   {: mark:n :}
   TRAIL-N @ mark ?do
      i cells TRAIL + {: e:^ :}
      e @ 15 and 4 = IF  e @ 1 + e !  unloop EXIT  THEN
   loop ;
private


public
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
private


\ Restores a raise's old kind, not ANY, so fences survive.
public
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
private


public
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
private

\ Drops the trail above mark without undoing it.
public
: TRAIL-DROP ( n -- ) {: mark:n :}  mark HOLD-B-FROM HOLD-B-N !  mark TRAIL-N ! ;
private


SCRATCH{
public
TABLE-BASE PIN-SAVE-P   variable PIN-SAVE-CAP   variable PIN-TOP
private
public
TABLE-BASE PIN-ROWS-P   variable PIN-ROWS-CAP   variable PIN-ROWS-N   \ a stack of the entries MARK-UNDO exposed
private
}SCRATCH
public
: PIN-SAVE ( -- ^n ) PIN-SAVE-P @ ;
private
\ Copies n cells from src to dst, the last first, so dst may overlap src above it.
public
: CELLS-COPY ( ^n ^n n -- ) {: src:^ dst:^ n:n :}
   n BEGIN dup 0 > WHILE  1 -  dup cells src + @  over cells dst + !  REPEAT drop ;
private
\ Whether trail entry e keeps the count of DUE-P, REBINDS or FLOWS-P.
public
: TRAIL-COUNT? ( n -- bool ) {: e:n :}  e 15 and 9 =  e 4 rshift 3 < and ;
private
\ The entry at index k of the array whose count entry e keeps, and its width in cells.
public
: COUNT-ROW ( n n -- ^n n ) {: k:n e:n :}
   e 4 rshift {: id:n :}
   id 0 = IF DUE-P @ k DUE-WIDTH * cells + DUE-WIDTH EXIT THEN
   id 1 = IF REBINDS @ k REBIND-WIDTH * cells + REBIND-WIDTH EXIT THEN
   FLOWS-P @ k FLOW-WIDTH * cells + FLOW-WIDTH ;
private
public
: PIN-ROWS-PUSH ( ^n n -- ) {: row:^ w:n :}
   PIN-ROWS-P PIN-ROWS-CAP PIN-ROWS-N @ w + 1 ARENA-ENTRIES-ENSURE
   row  PIN-ROWS-N @ cells PIN-ROWS-P @ +  w CELLS-COPY
   w PIN-ROWS-N +! ;
private
public
: PIN-ROWS-POP ( ^n n -- ) {: row:^ w:n :}
   w negate PIN-ROWS-N +!
   PIN-ROWS-N @ cells PIN-ROWS-P @ +  row  w CELLS-COPY ;
private
public
: PIN-SAVE-ENSURE ( n -- ) {: need:n :}
   need PIN-SAVE-CAP @ <= IF EXIT THEN
   need PIN-SAVE-CAP @ 2 * max TRAIL-INIT max {: nc:n :}
   PIN-SAVE-P @ PIN-SAVE-CAP @ cells nc cells ARENA-BYTES-GROW PIN-SAVE-P !
   nc PIN-SAVE-CAP ! ;
private

\ A failure record's entry, FAIL-WIDTH cells: a trail entry, its TRAIL-OLD cell, its slot's value (none
\ for a record), and a count's array entry's index in FAIL-ROWS or a facts or cap entry's TRAIL-OPEN.
public
4 constant FAIL-WIDTH
private
SCRATCH{
public
TABLE-BASE FAIL-REC-P   variable FAIL-REC-CAP   variable FAIL-N
private
public
variable FAIL-QN   \ how many last FAIL-REC entries, the failing step's facts and caps, AT-PIN puts back at any capture
private
public
TABLE-BASE FAIL-ROWS-P   variable FAIL-ROWS-CAP   variable FAIL-ROWS-N
private
\ The facts and caps trials taken back saw when they set the failure record;
\ U-UNFAIL drops a trial's with its record.
public
TABLE-BASE FAIL-SEEN-P   variable FAIL-SEEN-CAP   variable FAIL-SEEN-N
private
}SCRATCH
public
: FAIL-REC-ENSURE ( n -- ) FAIL-REC-P FAIL-REC-CAP rot FAIL-WIDTH ARENA-ENTRIES-ENSURE ;
private
public
: FAIL-REC-AT ( n -- ^n ) FAIL-WIDTH * cells FAIL-REC-P @ + ;
private

\ Writes the record entry of trail entry t at rec; a count's array entry goes to FAIL-ROWS.
public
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
private
public
: FAIL-REC! ( n n -- ) FAIL-REC-AT REC-WRITE ;
private

\ Takes back the trail above mark. With no pin held it first records the entries from mark below top, as
\ they stood at top, then the facts and caps stored above top and those FAIL-SEEN holds.
public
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
private

\ Records the facts and caps stored at or above trail index mark at FAIL-SEEN
\ index at, before those of the trials nested in this one, which were stored later.
public
: FAIL-SEEN-KEEP ( n n -- ) {: mark:n at:n :}
   0  TRAIL-N @ mark ?do  i cells TRAIL + @ TRAIL-QUOT? IF 1 + THEN  loop {: k:n :}
   FAIL-SEEN-P FAIL-SEEN-CAP FAIL-SEEN-N @ k + FAIL-WIDTH ARENA-ENTRIES-ENSURE
   at FAIL-WIDTH * cells FAIL-SEEN-P @ + {: dst:^ :}
   dst  dst k FAIL-WIDTH * cells +  FAIL-SEEN-N @ at - FAIL-WIDTH * CELLS-COPY
   dst  TRAIL-N @ mark ?do  i cells TRAIL + @ TRAIL-QUOT? IF i over REC-WRITE  FAIL-WIDTH cells + THEN  loop drop
   k FAIL-SEEN-N +! ;
private

public
: ROWS-PIN ( -- )
   TRAIL-N @ PIN-AT
   FAIL-MARK @ TRAIL-PIN @ = IF FAIL-N @ dup PIN-FAIL-N ! FAIL-QN @ - PIN-FAIL-FROM ! THEN ;
private

\ A call's rejection: the pin's view also shows the binds its failed input
\ unify recorded, when that unify failed at the pin's height.
public
: PIN-BINDS ( -- )
   FAIL-MARK @ TRAIL-PIN @ = IF FAIL-N @ PIN-FAIL-N !  0 PIN-FAIL-FROM ! THEN ;
private

\ Undoes trail entry i of the view at mark, saving its slot in PIN-SAVE at i - mark and a count's array
\ entry on PIN-ROWS; a record has no slot, so its cell keeps what KEEPS-HELD notes there.
public
: MARK-UNDO ( n n -- )
   {: i:n mark:n :}
   i cells TRAIL + @ {: e:n :}
   e TRAIL-RECORD? 0= IF e TRAIL-SLOT @  i mark - cells PIN-SAVE + ! THEN
   e TRAIL-COUNT? IF  i cells TRAIL-OLD + @ e COUNT-ROW PIN-ROWS-PUSH  THEN
   i TRAIL-UNDO ;
private

\ A view of the bindings before trail index mark, which ;AT-MARK puts back: the trail keeps a counted
\ array's count, not its entries, so the view saves those its own adds overwrite.
public
: AT-MARK ( n -- )
   {: mark:n :}
   TRAIL-N @ PIN-TOP !
   PIN-TOP @ mark - PIN-SAVE-ENSURE
   PIN-TOP @ BEGIN dup mark > WHILE  1 -  dup mark MARK-UNDO  REPEAT drop ;
private

public
: ;AT-MARK ( n -- )
   {: mark:n :}
   PIN-TOP @ TRAIL-UNWIND
   mark BEGIN dup PIN-TOP @ < WHILE
      dup cells TRAIL + @ {: e:n :}
      e TRAIL-RECORD? 0= IF dup mark - cells PIN-SAVE + @  e TRAIL-SLOT ! THEN
      e TRAIL-COUNT? IF  dup cells TRAIL-OLD + @ e COUNT-ROW PIN-ROWS-POP  THEN
      1 +
   REPEAT drop  LINKS-MOVED ;
private

\ A count's array entry the record puts back goes over the one there, which
\ PIN-ROWS keeps for ;AT-PIN.
public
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
private
public
: ;AT-PIN ( -- )
   TRAIL-PIN @ 0= IF EXIT THEN
   PIN-FAIL-FROM @  PIN-FAIL-N @ BEGIN 2dup < WHILE
      1 -  dup FAIL-REC-AT {: rec:^ :}
      rec @ TRAIL-COUNT? IF  rec cell+ @ rec @ COUNT-ROW PIN-ROWS-POP  THEN
   REPEAT 2drop
   TRAIL-PIN @ 1 - ;AT-MARK ;
private

public
: TVK-RAISE-TO ( n n -- ) {: id:n kind:n :}
   id TVK@ kind TVK-MEET
   dup id TVK@ = IF drop EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   id TVK! ;
private

\ Sets var id's kind, trailed, even below its meet.
public
: TVK-LOWER-TO ( n n -- ) {: id:n kind:n :}
   id TVK@ kind = IF EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   kind id TVK! ;
private

\ Raises var id's least stored size to bytes, trailed; a larger one stays.
public
: MEM-RAISE ( n n -- ) {: bytes:n id:n :}
   bytes id MEM-BYTES > 0= IF EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   bytes id MEM-SET ;
private

\ Marks var id a raw cell's, trailed.
public
: RAW-CELL-RAISE ( n -- ) {: id:n :}
   id RAW-CELL? IF EXIT THEN
   id KIND-CELL @  id 2 TRAIL-LINK
   id RAW-CELL! ;
private

\ A variable with no state takes state; two different states join to NS-KEPT.
public
: NSCOPE-RAISE-TO ( n n -- ) {: id:n state:n :}
   id NSCOPE-OF {: old:n :}
   old NS-KEPT =  old state = or IF EXIT THEN
   old id 8 TRAIL-LINK
   old 0= IF state ELSE NS-KEPT THEN id NSCOPE-SET ;
private
public
: NSCOPE-RAISE ( n -- ) NS-KEPT NSCOPE-RAISE-TO ;
private

\ Raises var id's NLINEAR with reason why; a stored reason replaces a taint
\ one, as it also bars an atom or a width.
public
: NLINEAR-RAISE ( n n -- ) {: why:n id:n :}
   id NLINEAR-WHY {: old:n :}
   old why =  old MD-STORED-LINEAR =  or IF EXIT THEN
   old 0 <>  why MD-STORED-LINEAR <>  and IF EXIT THEN
   old id 3 TRAIL-LINK  why id NLINEAR! ;
private

\ Fresh var id takes what restricts var x and the record and letter a message
\ names x by; never x's binding, trail stamp or place.
public
: TV-LIMITS-AS! ( n n -- ) {: id:n x:n :}
   x KIND-CELL @  id KIND-CELL !
   x NLINEAR-WHY id NLINEAR-RAISE
   id  x NSCOPE-OF  NSCOPE-RAISE-TO
   x TVO@ id TVO!  x TVI@ id TVI!  x TVS@ id TVS! ;
private

\ --- linear/affine kind discipline ---------------------------------------------
\ Set while the program's types wordlist may hold an entry the family registry or
\ the type table lacks: a program starts with its entries unread.
public
variable ENTRIES-PENDING   -1 ENTRIES-PENDING !
private

\ Taint entries, reset by NEW: a var copied, dropped, bound to a local or moved
\ through memory while polymorphic, its token and its reason; a trial taken
\ back drops those it appended.
public
64 constant LTNT-INIT
private
public
4 constant LTNT-WIDTH
private
SCRATCH{
public
TABLE-BASE LTNT-P   variable LTNT-CAP   variable LTNT-N
private
\ The scan's cache (file header): the live entries' indices, ascending, with room
\ for every entry; the entries below LTNT-READ were read; LINK-GEN when they were;
\ the scan's generation.
public
TABLE-BASE LTNT-LIVE-P   variable LTNT-LIVE-N
private
public
variable LTNT-READ   variable LTNT-LINKS   variable LTNT-GEN
private
}SCRATCH
public
: LTNT ( -- ^n ) LTNT-P @ ;
private
public
: LIN-TAINT-RESET ( -- ) 0 LTNT-N !  0 LTNT-LIVE-N !  0 LTNT-READ ! ;
private
public
: LTNT-ENSURE ( n -- ) {: need:n :}
   need LTNT-CAP @ <= IF exit THEN
   need LTNT-CAP @ 2 * max LTNT-INIT max {: nc:n :}
   LTNT-P @ LTNT-CAP @ cells nc cells ARENA-BYTES-GROW LTNT-P !
   LTNT-LIVE-P @ LTNT-CAP @ LTNT-WIDTH / cells nc LTNT-WIDTH / cells ARENA-BYTES-GROW LTNT-LIVE-P !
   nc LTNT-CAP ! ;
private

\ TRIAL-DEPTH counts open trials; HOLD-BASE and HOLD-I-BASE are the first hold frame and HOLD-I
\ entry the open comparisons see, above the opener's in a late make (TWINS-MAKE).
public
variable TRIAL-DEPTH   0 TRIAL-DEPTH !
private
SCRATCH{
public
variable HOLD-BASE   variable HOLD-I-BASE
private
}SCRATCH
\ Cost only: every compression store is trailed, but the unwind that ends a failed
\ trial or rejected comparison undoes it, so compression waits until both close.
public
: COMPRESS? ( -- bool ) TRIAL-DEPTH @ HOLD-N @ or 0= ;
private
public
variable TCMP                            \ path-compression walk cursor
private

\ FRESH takes the tables before it hands out a var id, so reading a link
\ needs no TV-READY.
public
: TV-LINK ( n -- n ) cells TVT-P @ + @ ;
private
public
: RV-LINK ( n -- n ) cells RVT-P @ + @ ;
private

\ Only storage uses the +1 encoding. Logical terms (including term zero) and
\ UNBOUND stay unchanged in unification and persisted effect records.
public
: TV@ ( n -- n ) TV-LINK 1- ;
private
public
: RV@ ( n -- n ) RV-LINK 1- ;
private
public
variable FV   0 FV !   \ the next var id FRESH hands out
private


\ An id at or above FV keeps the cells its last var left until FRESH mints it
\ again: nothing may read one. s steps a plane, RVT's distance from TVT.
public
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
private

SCRATCH{
public
variable AGE-HW   \ one past the highest id FRESH minted since NEW, which a trial's restore of FV can sit below
private
}SCRATCH
public
: FRESH ( -- n )
   FV @ 1 + TV-ENSURE
   FV @ dup TV-MINT  dup 1 + dup FV !  AGE-HW @ max AGE-HW ! ;
private

\ Control-effect flags are append-only and later-wins. CTL-DEAD: a call has no
\ normal continuation. CTL-THROW: a call may reach a catchable throw edge.
public
1 constant CTL-DEAD
private
public
2 constant CTL-THROW
private
public
4 constant CTL-BARRIER
private
\ CTL-OPAQUE: a call may run a body the check deferred, which the load reads.
public
1 61 lshift constant CTL-OPAQUE
private
\ CTL-MAYDEAD: a call may have no normal continuation, which only the load can tell.
public
1 62 lshift constant CTL-MAYDEAD
private
\ CTL-ENTRY: a call may run the stated entry, which a build runs at start; no
\ type states it. Read only while an entry is stated: the start keeps one.
public
1 63 lshift constant CTL-ENTRY
private
\ The stated entry's name, none when empty, and its global symbol, 0 then.
public
PTR-VARIABLE CK-ENTRY-A   variable CK-ENTRY-U   variable CK-ENTRY-SYM
private
global
\ CTL-RENDERS means a call may define words, or open, add to or close a
\ definition, at run time that no source text spells.
$80 constant CTL-RENDERS
private
\ CTL-PARSES means a call may read the source after it, past the name it defines
\ with CTL-CREATES, so which tokens it takes is known only by running it.
public
CHECKER-OWNER-ABI:BINDING-PARSES constant CTL-PARSES
private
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
public
CHECKER-OWNER-ABI:BINDING-ROOTS constant CTL-ROOTS
private
\ CTL-READS-MORE means a call may read more than one name.
public
$80000 constant CTL-READS-MORE
private
\ CTL-ACTS: a call may change a file, a process or a signal, or call foreign code
\ not declared READ-ONLY. A body that names one has it; no quotation carries it.
public
1 59 lshift constant CTL-ACTS
private
\ CTL-EVALUATES: a call may evaluate text as source, which may declare any type.
\ No type states it: a type that states `renders` has it (TYPE-FACTS).
public
1 58 lshift constant CTL-EVALUATES
private
\ A call with either fact may read the source after it.
public
CTL-PARSES CTL-CREATES or constant CTL-READS
private
CTL-RENDERS CTL-PARSES or CTL-CREATES or CTL-NOMINAL or CTL-ROOTS or CTL-OPAQUE or
public
CTL-ENTRY or CTL-READS-MORE or CTL-ACTS or CTL-EVALUATES or constant CTL-INHERITED
private
\ The facts a quotation type may state after its outputs.
public
CTL-RENDERS CTL-PARSES or CTL-CREATES or CTL-NOMINAL or CTL-ROOTS or constant CTL-STATABLE
private
\ CTL-RECURSES means a body runs the definition being checked, whose facts its end tells.
\ No type states it and no record keeps it: in a control word the bit is an intact mask's.
public
1 20 lshift constant CTL-RECURSES
private
public
CTL-INHERITED CTL-RECURSES or constant CTL-CHARGED
private
\ The charged facts a quotation's term carries to whatever runs it.
public
CTL-CHARGED CTL-ACTS invert and constant CTL-CARRIED
private

\ A term and its block variable are made together: a trial's rollback restores
\ FV and QEN together (TRIAL-REST).
public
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
private
\ A scheme owns one quotation term. Bound scope variables use lexical depth,
\ so two independently parsed schemes have the same shape under alpha-renaming.
public
0 constant BIND-SCOPE
private
public
1 constant BIND-REGION
private
public
2 constant BIND-CHILD
private
public
: MK-FORALL-IN ( n n n n -- n ) {: parent:n second:n domain:n body:n :}
   QEN @ 1 + QE-ENSURE
   body QEN @ 32 * QEA + !
   parent QEN @ 32 * QEA + 8 + !
   second QEN @ 32 * QEA + 16 + !
   domain QEN @ 32 * QEA + 24 + !
   QEN @ TAG-SHIFT lshift T-FORALL or  QEN @ 1 + QEN ! ;
private
public
: F>BODY ( n -- n ) PAY 32 * QEA + @ ;
private
public
: F>PARENT ( n -- n ) PAY 32 * QEA + 8 + @ ;
private
public
: F>SECOND ( n -- n ) PAY 32 * QEA + 16 + @ ;
private
public
: F>DOMAIN ( n -- n ) PAY 32 * QEA + 24 + @ ;
private
public
$10000 constant BVAR-REGION-BIT
private
public
: MK-BVAR ( n -- n ) TAG-SHIFT lshift T-BVAR or ;
private
public
: MK-BVAR-DOMAIN ( n n -- n )
   BIND-REGION = IF BVAR-REGION-BIT or THEN MK-BVAR ;
private
public
: B>DEPTH ( n -- n ) PAY BVAR-REGION-BIT invert and ;
private
public
: B>DOMAIN ( n -- n ) PAY BVAR-REGION-BIT and 0= IF BIND-SCOPE EXIT THEN BIND-REGION ;
private
public
: MK-SCOPE ( n -- n ) TAG-SHIFT lshift T-SCOPE or ;
private
\ A quotation's rows as stored: an own or instance copy (HELD-OWN, HELD-INST) not yet opened holds
\ its original's, of its shape, so a walk that reads only shape may read these and not open it.
public
: QS>DIN  PAY 32 * QEA + @ ;
private
public
: QS>DOUT PAY 32 * QEA + 8 + @ ;
private
public
: QS>RIN  PAY 32 * QEA + 16 + @ ;
private
public
: QS>ROUT PAY 32 * QEA + 24 + @ ;
private
\ Gives quotation q, made before its rows were copied, those rows.
public
: QS-ROWS! ( n n n n n -- ) {: din:n dout:n rin:n rout:n q:n :}
   q PAY 32 * QEA + {: a:^ :}  din a !  dout a 8 + !  rin a 16 + !  rout a 24 + ! ;
private
public
: Q-COPIED ( n -- n ) PAY cells QXIA + @ ;
private
public
: Q-COPIED! ( n n -- ) {: x:n copy:n :}  x copy PAY cells QXIA + ! ;
private
public
defer Q-OPEN-XT ( n -- )
private
\ Quotation term q, its rows made its own first (Q-OPEN).
public
: Q-OPENED ( n -- n ) dup PAY cells QXOA + @ 0 > IF dup Q-OPEN-XT THEN ;
private
public
: Q>DIN  Q-OPENED QS>DIN ;
private
public
: Q>DOUT Q-OPENED QS>DOUT ;
private
public
: Q>RIN  Q-OPENED QS>RIN ;
private
public
: Q>ROUT Q-OPENED QS>ROUT ;
private
public
: Q>BLOCK ( n -- n ) PAY cells QXBA + @ ;
private
public
: Q-BLOCK! ( n n -- ) PAY cells QXBA + ! ;
private
public
: Q>FACTS ( n -- n ) PAY cells QXFA + @ ;
private
public
: Q-FACTS! ( n n -- ) PAY cells QXFA + ! ;
private
public
: TRAIL-FACTS! ( n n -- ) {: f:n q:n :}   q Q>FACTS q PAY 10 TRAIL-LINK  f q Q-FACTS! ;
private
public
: Q>GOT ( n -- n ) PAY cells QXGA + @ ;
private
\ Term q's QXGA takes f; FLOW-CLOSE carries it on along q's flows.
public
: GOT-RAISE ( n n -- ) {: f:n q:n :}
   q PAY cells QXGA + {: at:^ :}
   at @ f or at @ = IF EXIT THEN
   at @  q PAY 5 CELL-TRAIL-ID  9 TRAIL-LINK  at @ f or at ! ;
private
\ A quotation term's cap: these and the lacked facts.
public
1 constant QC-RUN
private
public
2 constant QC-KEEPS
private
public
4 constant QC-SAVED   \ a record saved the cap
private
public
8 constant QC-OWN     \ the term's facts are what reached it, not what a type states
private
public
: Q>CAP ( n -- n ) PAY cells QXCA + @ ;
private
public
: Q-CAP! ( n n -- ) PAY cells QXCA + ! ;
private
\ Term q's cap takes bits; FLOW-CLOSE meets the trail entry and carries them
\ back along q's flows.
public
: CAP-RAISE ( n n -- ) {: bits:n q:n :}
   q Q>CAP {: old:n :}
   old bits or old = IF EXIT THEN
   old q PAY 11 TRAIL-LINK  old bits or q Q-CAP! ;
private
\ Term q's facts take f; FLOW-CLOSE carries them on along q's flows.
public
: FACTS-RAISE ( n n -- ) {: f:n q:n :}
   q Q>FACTS {: old:n :}
   old f or old = IF EXIT THEN
   old f or q TRAIL-FACTS! ;
private
\ The cap a kept quotation's type gives it: the stated facts it does not state are lacked.
public
: FACTS-CAP ( n -- n ) Q>FACTS invert CTL-STATABLE and QC-KEEPS or ;
private
\ An own term's facts are what reached it, so it keeps only the lacked facts its flows gave it.
public
: KEPT-CAP ( n -- n ) {: q:n :}
   q Q>CAP QC-OWN and 0 <> IF QC-KEEPS EXIT THEN
   q FACTS-CAP ;
private
SCRATCH{
\ The CTL-CHARGED facts of what the body calls or runs, sticky per body; an open
\ literal's body has its own.
public
variable INHSET
private
\ Nonzero while one run of that body may run the code at the walk again: a loop is open.
public
variable LOOPED
private
public
variable RECURSED                         \ the definition calls itself
private
\ The tokens the body's calls read so far, -1 once the paths may read different counts.
public
variable READN
private
}SCRATCH
\ The facts of running F's code and G's: a second name created is read past the
\ first, and two reads read more than one name.
public
: FACTS-JOIN ( n n -- n ) {: f:n g:n :}
   f g or  f g and CTL-CREATES and 0 <> IF CTL-PARSES or THEN
   f CTL-READS and 0 <>  g CTL-READS and 0 <>  and IF CTL-READS-MORE or THEN ;
private
\ The facts of running F's code more than once.
public
: FACTS-AGAIN ( n -- n ) dup FACTS-JOIN ;
private
\ The facts of a definer that states what it makes: the one name it reads is the
\ name it defines.
public
: MADE-FACTS ( n -- n )
   dup CTL-READS CTL-READS-MORE or and CTL-PARSES = IF
      CTL-PARSES invert and CTL-CREATES or
   THEN ;
private
\ Every fact the body takes is charged here.
public
: INH-JOIN ( n -- )
   CTL-CHARGED and  LOOPED @ 0 <> IF FACTS-AGAIN THEN
   INHSET @ FACTS-JOIN INHSET ! ;
private
\ INH-JOIN of facts whose reads have no one count: a quotation's run, an entry or a recursion.
public
: INH-ADD ( n -- )
   dup CTL-READS and 0 <> IF -1 READN ! THEN
   INH-JOIN ;
private
\ The definition's facts: each call of itself runs all of its code again.
public
: INH-FACTS ( -- n ) INHSET @ CTL-INHERITED and  RECURSED @ 0 <> IF FACTS-AGAIN THEN ;
private

\ A slot holds a mask tagged XMASK-MARK, a zero mask as 0, or edges tagged
\ XEDGES-MARK, computed when read; any other field reads as 0.
public
T-QUOT constant XMASK-MARK
private
public
T-SCOPE constant XEDGES-MARK
private
public
: XMASK ( n -- n ) TAG-SHIFT lshift XMASK-MARK or ;
private
public
: XMASK> ( n -- n ) dup TAG XMASK-MARK = IF PAY ELSE drop 0 THEN ;
private
public
: XEDGES ( n -- n ) dup 0= IF EXIT THEN  TAG-SHIFT lshift XEDGES-MARK or ;
private
public
defer XEDGES-MASK-XT ( n -- n )
private
public
: XFIELD>MASK ( n -- n ) dup TAG XEDGES-MARK = IF PAY XEDGES-MASK-XT EXIT THEN  XMASK> ;
private

public
: Q>XDFIELD ( n -- n ) PAY cells QXDA + @ ;   \ the slots verbatim
private
public
: Q>XRFIELD ( n -- n ) PAY cells QXRA + @ ;
private
public
: Q>XDMASK ( n -- n ) Q>XDFIELD XFIELD>MASK ;      \ window cells every throw path left intact
private
public
: Q>XRMASK ( n -- n ) Q>XRFIELD XFIELD>MASK ;
private
public
: Q>KFIELD ( n -- n ) PAY cells QXKA + @ ;
private
public
: Q>KEPT ( n -- n ) Q>KFIELD XFIELD>MASK ;
private
public
: Q-KEPT! ( n n -- ) PAY cells QXKA + ! ;
private
public
: Q>LENT ( n -- n ) PAY cells QXLA + @ ;
private
public
: Q-LENT! ( n n -- ) PAY cells QXLA + ! ;
private
\ A copy or instance of quotation x has the inputs x's type marks borrowed.
public
: Q-LENT-COPY ( n n -- ) {: x:n copy:n :} x Q>LENT copy Q-LENT! ;
private
public
: Q-FLAG>N ( bool -- n ) IF -1 ELSE 0 THEN ;
private
public
: XFIELD-ZERO? ( n -- bool ) dup TAG XMASK-MARK =  swap PAY 0=  and ;
private
public
: QX! ( n n n -- ) {: q:n xd:n xr:n :}
   xd XFIELD-ZERO? IF 0 ELSE xd THEN q PAY cells QXDA + !
   xr XFIELD-ZERO? IF 0 ELSE xr THEN q PAY cells QXRA + ! ;
private

public
48 constant XMASK-BITS          \ window cells a mask can speak for
private
public
$FFFFFFFFFFFF constant XMASK-ALL         \ every window cell intact
private

\ A mask built by XMASK-OF carries ones above its base row's width, for cells
\ that do not exist; a word's record keeps its mask cut to its inputs.
public
: XMASK-LOW ( n n -- n ) {: mask:n k:n :}
   k XMASK-BITS >= IF mask EXIT THEN
   mask 1 k lshift 1 - and ;
private

\ A body's throw edges, newest first: each holds the inputs its intact mask is
\ computed from, so the pool lives as long as the quotation terms do.
SCRATCH{
public
TABLE-BASE XEDGES-P   variable XEDGE-CAP   variable XEDGE-N
private
}SCRATCH
public
64 constant XEDGE-INIT
private
public
72 constant XEDGE-REC        \ bytes: kind, five inputs, base terms, the next edge, a sixth input
private
public
1 constant XEDGE-ROWS        \ a row, base: XMASK-OF
private
public
2 constant XEDGE-CALL        \ pre row, cells popped, keep, base, callee input, its terms: CALL-EDGE-MASK
private
public
3 constant XEDGE-RUN-D       \ row, window terms, base, quotation run, its ROW-QUOT: that one's data mask kept
private
public
4 constant XEDGE-RUN-R       \ the same on the return row
private
public
5 constant XEDGE-FIXED       \ a mask
private
public
6 constant XEDGE-MEET        \ join's row, other's row, their fields: MASK-MEET
private
public
7 constant XEDGE-RECUR       \ XEDGE-CALL's but keep, 0 or 1: a call of the definition being checked, RECUR-KEEP@
private
public
: XEDGE-AT ( n -- ^n ) 1- XEDGE-REC * XEDGES-P @ + ;
private
public
: XEDGE@ ( n n -- n ) {: e:n i:n :} e XEDGE-AT i cells + @ ;   \ field I, 0 the kind
private
public
: XEDGE-NEXT ( n -- n ) 7 XEDGE@ ;
private
public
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
private

public
512 constant MAXATOM-INIT
private
\ An atom or param term owns its name: MK-ATOM-K and MK-PARAM copy the bytes
\ into the TERM-NAMES pool, and the name columns hold their offset there, so
\ the store a term was named from (USIGS, TOP-READ, VREC, source text) may grow
\ and abandon its old bytes. The pool is pointer-free, so a grow is a plain
\ copy, and it resets in NEW alongside ATOMN and PARAMN.
public
1024 constant TERM-NAME-INIT
private
public
create ATOMA-BOOT MAXATOM-INIT cells allot
create ATOMU-BOOT MAXATOM-INIT cells allot
create ATOMK-BOOT MAXATOM-INIT cells allot
private
SCRATCH{
public
variable ATOMN
private
public
TABLE-BASE TERM-NAME-P   variable TERM-NAME-N   variable TERM-NAME-CAP
private
}SCRATCH
public
variable RIGID-N
private
public
variable RGN-N   variable EXT-N   variable GEN-N
private
public
variable RGN-MARK   \ the first region id a definition body mints (SIG-INPUT-FRESH)
private
public
variable FB-N       \ fresh-name keys below FB-N may be body-supplied (SIG-BODY-FRESH)
private
\ One entry per fresh-name key: the body's variable, 0 if none, and one atom
\ spelling the name.
SCRATCH{
public
TABLE-BASE FB-P   variable FB-CAP
private
}SCRATCH
public
2 constant FB-WIDTH
private
public
: FB-VAR ( n -- ^n ) FB-WIDTH * cells FB-P @ + ;
private
public
: FB-NAME ( n -- ^n ) FB-WIDTH * 1 + cells FB-P @ + ;
private
public
variable SCOPE-N   1 SCOPE-N !
private
public
256 constant SCOPE-PARENT-INIT
private
public
create SCOPE-PARENT-BOOT SCOPE-PARENT-INIT cells allot
private
public
PERSISTED-TABLE-BASE SCOPE-PARENT-P
private
public
create SCOPE-SECOND-BOOT SCOPE-PARENT-INIT cells allot
private
public
PERSISTED-TABLE-BASE SCOPE-SECOND-P
private
public
variable SCOPE-PARENT-CAP
private
SCOPE-PARENT-BOOT SCOPE-PARENT-P !  SCOPE-PARENT-INIT SCOPE-PARENT-CAP !
SCOPE-SECOND-BOOT SCOPE-SECOND-P !
public
: SCOPE-PARENTS ( -- ^n ) SCOPE-PARENT-P @ ;
private
public
: SCOPE-SECONDS ( -- ^n ) SCOPE-SECOND-P @ ;
private
public
: SCOPE-PARENT-ENSURE ( n -- ) {: need:n :}
   need SCOPE-PARENT-CAP @ <= IF EXIT THEN
   need SCOPE-PARENT-CAP @ 2 * max {: cap:n :}
   SCOPE-PARENT-P @ SCOPE-PARENT-CAP @ cells cap cells ARENA-BYTES-GROW SCOPE-PARENT-P !
   SCOPE-SECOND-P @ SCOPE-PARENT-CAP @ cells cap cells ARENA-BYTES-GROW SCOPE-SECOND-P !
   cap SCOPE-PARENT-CAP ! ;
private
public
: SCOPE-PARENT@ ( n -- n ) PAY cells SCOPE-PARENTS + @ ;
private
public
: SCOPE-SECOND@ ( n -- n ) PAY cells SCOPE-SECONDS + @ ;
private
public
PERSISTED-TABLE-BASE ATOMA-P
private
public
PERSISTED-TABLE-BASE ATOMU-P   PERSISTED-TABLE-BASE ATOMK-P   variable ATOM-CAP
private
ATOMA-BOOT ATOMA-P !   ATOMU-BOOT ATOMU-P !   ATOMK-BOOT ATOMK-P !   MAXATOM-INIT ATOM-CAP !
public
: ATOMA ( -- ^n ) ATOMA-P @ ;
private
public
: ATOMU ( -- ^n ) ATOMU-P @ ;
private
public
: ATOMK ( -- ^n ) ATOMK-P @ ;
private
public
: ATOM-ENSURE ( n -- ) {: need:n :}
   need ATOM-CAP @ <= IF exit THEN
   need ATOM-CAP @ 2 * max {: nc:n :}
   ATOMA-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMA-P !
   ATOMU-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMU-P !
   ATOMK-P @ ATOM-CAP @ cells nc cells ARENA-BYTES-GROW ATOMK-P !
   nc ATOM-CAP ! ;
private
public
: ATOMA-FIELD ( n -- ^n )
   cells ATOMA + ;
private
public
: TERM-NAMES ( -- ^u8 ) TERM-NAME-P @ ;
private
public
: TERM-NAME-AT ( str ^u8 -- ) {: s:str base:^ :}
   s STR:DATA  base TERM-NAME-N @ +  s STR:LEN >span  ARENA-COPY ;
private
\ s may lie in the old pool, whose bytes the grow moves: it is read at its
\ offset in the grown pool.
public
: TERM-NAME-GROW ( str n -- ) {: s:str nc:n :}
   TERM-NAMES {: old:^ :}  TERM-NAME-CAP @ {: ob:n :}
   s STR:DATA old - {: off:n :}
   off 0 < 0=  off ob <  and {: inside:bool :}
   old ob nc ARENA-BYTES-GROW {: nb:^ :}
   inside IF nb off + s STR:LEN >str ELSE s THEN  nb TERM-NAME-AT
   nb TERM-NAME-P !  nc TERM-NAME-CAP ! ;
private
public
: TERM-NAME+ ( str -- n ) {: s:str :}
   TERM-NAME-N @ s STR:LEN + {: end:n :}
   end TERM-NAME-CAP @ > IF
      s  end TERM-NAME-CAP @ 2 * max TERM-NAME-INIT max  TERM-NAME-GROW
   ELSE s TERM-NAMES TERM-NAME-AT THEN
   TERM-NAME-N @  end TERM-NAME-N ! ;
private
public
: RIGID-RESET ( -- )
   1 RIGID-N !   1 RGN-N !   1 EXT-N !   1 GEN-N !   1 RGN-MARK !   0 FB-N !   1 SCOPE-N ! ;
private
\ Shared catch-all domain: fresh-mask-* and every non-domain fresh atom mint
\ here.
public
: RIGID-FRESH ( -- n )
   RIGID-N @ dup 1+ RIGID-N ! ;
private
\ Restarts at each NEW (RIGID-RESET): no scope id outlives it, as no stored effect holds
\ one and NEW writes the kept top row out first. Never rewound otherwise.
public
: SCOPE-FRESH ( -- n )
   SCOPE-N @ 1+ SCOPE-PARENT-ENSURE
   0 SCOPE-N @ cells SCOPE-PARENTS + !
   0 SCOPE-N @ cells SCOPE-SECONDS + !
   SCOPE-N @ dup 1+ SCOPE-N ! MK-SCOPE ;
private
public
: SCOPE-CHILD-FRESH ( n -- n ) {: parent:n :}
   SCOPE-FRESH dup PAY cells SCOPE-PARENTS + parent swap ! ;
private
public
: SCOPE-DOUBLE-FRESH ( n n -- n ) {: parent:n second:n :}
   parent SCOPE-CHILD-FRESH dup PAY cells SCOPE-SECONDS + second swap ! ;
private
public
: RGN-FRESH ( -- n )
   RGN-N @ dup 1+ RGN-N ! ;
private
public
: EXT-FRESH ( -- n )
   EXT-N @ dup 1+ EXT-N ! ;
private
public
: GEN-FRESH ( -- n )
   GEN-N @ dup 1+ GEN-N ! ;
private
\ A fresh name's domain past its stripped `fresh-` prefix: 1 region, 2 extent,
\ 3 generation, 0 for mask- and any other name (the RIGID-FRESH space).
public
: RIGID-NAME-DOMAIN ( str -- n ) {: s:str :}
   s STR:LEN 7 >= IF s STR:DATA 7 >str s" region-" STR:= IF 1 EXIT THEN THEN
   s STR:LEN 7 >= IF s STR:DATA 7 >str s" extent-" STR:= IF 2 EXIT THEN THEN
   s STR:LEN 4 >= IF s STR:DATA 4 >str s" gen-"    STR:= IF 3 EXIT THEN THEN
   0 ;
private
public
: RIGID-AK-MINT ( str -- n )
   RIGID-NAME-DOMAIN {: d:n :}
   d 1 = IF RGN-FRESH EXIT THEN
   d 2 = IF EXT-FRESH EXIT THEN
   d 3 = IF GEN-FRESH EXIT THEN
   RIGID-FRESH ;
private
public
: MK-ATOM-K ( str n -- n ) {: s:str k:n :}
   ATOMN @ 1 + ATOM-ENSURE
   s TERM-NAME+ ATOMN @ ATOMA-FIELD !
   s STR:LEN ATOMN @ cells ATOMU + !
   k ATOMN @ cells ATOMK + !
   ATOMN @ TAG-SHIFT lshift T-ATOM or
   ATOMN @ 1 + ATOMN ! ;
private
public
: MK-ATOM ( str -- n )
   0 MK-ATOM-K ;
private
public
: ATOM>A ( n -- ^u8 ) TERM-NAMES swap PAY ATOMA-FIELD @ + ;
private
public
: ATOM>U ( n -- n ) PAY cells ATOMU + @ ;
private
public
: ATOM>K ( n -- n ) PAY cells ATOMK + @ ;
private

public
64 constant MAXPARAM-INIT
private
\ PARGP is the flat per-param arg pool: each param term stores its args as the
\ run [PARAMOFF[p], PARAMOFF[p]+argc), so any arity fits. Cells hold term codes
\ (pointer-free), so a grow is a byte copy; it resets in NEW with PARAMN.
public
64 constant PARG-INIT
private
\ PARAM-SCR is the reentrant parse and replay scratch: it holds the args pushed
\ across all open nesting levels, so its depth is a nesting peak, not an arity.
public
32 constant PARAM-SCR-INIT
private
SCRATCH{
public
variable PARAMN
private
public
variable PARAM-SCR-N
private
public
TABLE-BASE PARAMA-P   \ name offsets in TERM-NAMES
private
public
TABLE-BASE PARAMU-P   TABLE-BASE PARAMC-P
private
public
TABLE-BASE PARAMFAM-P   \ resolved family-id per param term (identity)
private
public
TABLE-BASE PARAMOFF-P   \ arg-run start index into the flat PARGP pool
private
public
TABLE-BASE PARAMHID-P   \ hidden physical-field slot+1 per param term (0 = logical)
private
public
TABLE-BASE PARAMCPG-P   \ the TWALK-GEN of the E-COPY that last copied each param term
private
public
TABLE-BASE PARAMCPO-P   \ the node offset that copy answered
private
public
variable TWALK-GEN   \ bumped by TWALK-RESET, so the walk stamps need no clearing
private
public
TABLE-BASE PARAMNW-P   \ two cells per param term: the greatest age NEWEST* found in it, the NW-GEN it holds at
private
\ Bumped by each entry of the occurs walk, which alone reads and writes its stamps.
public
variable OCC-GEN
private
public
TABLE-BASE PARAMOG-P   \ the OCC-GEN of the walk that found nothing under each param term
private
public
TABLE-BASE PARAMFV-P   \ FV when each param term was made, above every id its args held then
private
\ A param term's stamp: the term, context and CUR-LIT this UNIFY-GEN paired it
\ with. A repeat is dropped: a drive stops at its first failure, so that passed.
public
variable UNIFY-GEN
private
public
TABLE-BASE PARAMUG-P   \ the UNIFY-GEN that last paired each param term
private
public
TABLE-BASE PARAMUB-P   \ the term it was paired with
private
public
TABLE-BASE PARAMUC-P   \ the packed context of that pair
private
public
TABLE-BASE PARAMUL-P   \ the CUR-LIT of that pair
private
public
TABLE-BASE PARGP-P   variable PARG-N   variable PARG-CAP-V
private
public
TABLE-BASE PARAM-SCR-P
private
public
variable PARAM-CAP     variable PARAM-SCR-CAP-V
private
}SCRATCH
public
: PARAMA ( -- ^n ) PARAMA-P @ ;
private
public
: PARAMU ( -- ^n ) PARAMU-P @ ;
private
public
: PARAMC ( -- ^n ) PARAMC-P @ ;
private
public
: PARAMFAM ( -- ^n ) PARAMFAM-P @ ;
private
public
: PARAMOFF ( -- ^n ) PARAMOFF-P @ ;
private
public
: PARAMHID ( -- ^n ) PARAMHID-P @ ;
private
public
: PARAMCPG ( -- ^n ) PARAMCPG-P @ ;
private
public
: PARAMCPO ( -- ^n ) PARAMCPO-P @ ;
private
public
: PARAMNW ( -- ^n ) PARAMNW-P @ ;
private
public
: PARAMOG ( -- ^n ) PARAMOG-P @ ;
private
public
: PARAMFV ( -- ^n ) PARAMFV-P @ ;
private
public
: PARAMUG ( -- ^n ) PARAMUG-P @ ;
private
public
: PARAMUB ( -- ^n ) PARAMUB-P @ ;
private
public
: PARAMUC ( -- ^n ) PARAMUC-P @ ;
private
public
: PARAMUL ( -- ^n ) PARAMUL-P @ ;
private
public
: PARGP ( -- ^n ) PARGP-P @ ;
private
public
: PARG-ENSURE ( n -- ) {: need:n :}
   PARG-N @ need + PARG-CAP-V @ <= IF exit THEN
   PARG-N @ need + PARG-CAP-V @ 2 * max PARG-INIT max {: nc:n :}
   PARGP-P @ PARG-CAP-V @ cells nc cells ARENA-BYTES-GROW PARGP-P !
   nc PARG-CAP-V ! ;
private
public
: PARAM-SCR ( -- ^n ) PARAM-SCR-P @ ;
private
public
: PARAM-SCR-ENSURE ( -- )
   PARAM-SCR-N @ PARAM-SCR-CAP-V @ < IF exit THEN
   PARAM-SCR-N @ 1 + PARAM-SCR-CAP-V @ 2 * max PARAM-SCR-INIT max {: nc:n :}
   PARAM-SCR-P @ PARAM-SCR-CAP-V @ cells nc cells ARENA-BYTES-GROW PARAM-SCR-P !
   nc PARAM-SCR-CAP-V ! ;
private
public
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
private

\ --- resolved type-family (TFAM) identity for T-PARAM terms. The registry
\ lives in src/core/type-family.f, loaded after checker.f, so its queries are
\ friend hooks. Each gets a registry-not-loaded default here and is rebound by
\ type-family.f at prefix load. The TFAM-CON-LIN, TFAM-MEMBERS, TFAM-LIN-N
\ and TFAM-MAY-LIN hooks have no default: their call sites never run before
\ type-family.f installs them, and an unset one fails closed (DEFER-UNSET).
public
defer TFAM-RESOLVE-XT ( str str -- n bool )   \ pkg + name -> family id, true | false
private
public
defer TFAM-CLAIMED?-XT ( str -- bool )             \ some scope reads the token as a family (any package, either visibility)
private
public
defer TFAM-ARITY-XT ( n -- n )                          \ family id -> declared arity
private
public
defer TFAM-LAYOUT?-XT ( n -- bool )                     \ family id occupies an ADT layout
private
public
defer TFAM-CELL?-XT ( n -- bool )                       \ family id is a scalar cell kind (TK-CELL)
private
public
defer TFAM-WRAP?-XT ( n -- bool )                       \ family id is a product of one field, none a buffer
private
public
defer TFAM-PKG-XT ( n -- str )                     \ family id -> declaring package
private
public
defer REG-EXT-AOT-FAMILY-NAME-XT ( n -- str )      \ canonical persisted family spelling
private
public
defer TFAM-WIDTH-XT ( n -- n )                           \ declared logical width in stack cells, params-as-cells
private
public
defer TFAM-INST-LAYOUT-XT ( n -- n n )                  \ resolved term -> INSTANTIATED width in stack cells, storage bytes (0 unless a product)
private
public
defer TFAM-INST-PLACES-XT ( n -- n )                    \ resolved term -> places column of its cells in its storage, 0 when each lies at its cell
private
public
defer TFAM-INST-STRIDE?-XT ( n -- bool )                \ resolved layout term steps by its family's committed stride
private
public
defer TFAM-WIDTH-SLOT-XT ( n n -- bool )                \ family id + arg slot -> the instantiated width READS that slot
private
public
defer TFAM-SCOPE-SLOT-XT ( n n -- bool )                \ family id + arg slot -> a scope parameter
private
public
defer TFAM-REGION-SLOT-XT ( n n -- bool )               \ family id + arg slot -> a region identity
private
public
defer TFAM-TYPE-SLOT-XT ( n n -- bool )                 \ family id + arg slot -> a phantom element type
private
public
1 constant PAIRS-FORWARD   2 constant PAIRS-FLIPPED
private
\ Family id + arg slot -> 0 for a slot held beneath storage or whose family hides its
\ members, else the PAIRS- bits its argument pairs by; one no member holds pairs forward.
public
defer TFAM-PAIR-SLOT-XT ( n n -- n )
private
\ Family id + arg slot -> 1 << sign for each sign a cast walk at CAST-POS reaches
\ the slot at through its members, ORed with REACH-QUOTED inside a quotation type.
public
defer TFAM-SLOT-REACH-XT ( n n -- n )
private
public
128 constant REACH-QUOTED
private
public
defer TFAM-CON-LIN-XT ( n -- bool )                     \ family schemas contain a concrete linear value
private
public
defer TFAM-MEMBERS-XT ( n -- n )                        \ layout term -> row of its field and variant payload types, instantiated over its args
private
public
defer TFAM-LIN-N-XT ( n -- n )                         \ instantiated owning schema's linear capability count
private
public
defer TFAM-MAY-LIN-XT ( n -- bool )                    \ possible ownership in an open schema
private
\ Dates the families' facts: it moves at each change type-family.f makes that can alter
\ one and at each store swap. It starts at 1 so a zeroed memo cell never looks current.
public
variable TFM-EPOCH   1 TFM-EPOCH !
private
public
: TFM-EPOCH+ ( -- ) TFM-EPOCH @ 1 + TFM-EPOCH !  1 FOUND-GEN +! ;
private
public
defer CTOR-SYM?-XT ( n -- bool )                       \ symbol is a generated constructor (sum variant, product make/unmake)
private
public
variable FIELD-FAM   -1 FIELD-FAM !              \ reserved family-id of the internal `field` ctor
private
public
variable LOAN-FIELD-FAM -1 LOAN-FIELD-FAM !
private
public
variable C2-READ-FAM   -1 C2-READ-FAM ! \ reserved bounded shared-view family
private
public
variable C2-MUT-FAM    -1 C2-MUT-FAM ! \ reserved bounded exclusive-view family
private
public
variable C2-INIT-FAM   -1 C2-INIT-FAM ! \ reserved initialized-storage element family
private
public
variable C2-ROOT-FAM   -1 C2-ROOT-FAM ! \ reserved region term of the view WITH-MUT lends
private
public
variable WIDTH-FAM  -1 WIDTH-FAM !
private
public
variable WIDTH-IN-FAM  -1 WIDTH-IN-FAM !
private
public
variable EFFECT-TYPE-FAM  -1 EFFECT-TYPE-FAM !
private
public
variable C2-RECORDS-FAM -1 C2-RECORDS-FAM ! \ reserved initialized table control
private
public
variable C2-STOW-FAM -1 C2-STOW-FAM ! \ package C2-MEM's stow-layout
private
public
variable SPAN-FAM -1 SPAN-FAM ! \ package SPAN's span
private
public
variable NULLABLE-FAM -1 NULLABLE-FAM ! \ the built-in nullable
private
public
0 constant STR-FAM          \ `str`, a string as one value: the first family
private
\ Set while a file whose first line is split-str runs, and what it evaluates:
\ rows a token is checked against read each str as ^u8 n.
public
variable CHECKER-SPLIT-STR  0 CHECKER-SPLIT-STR !
private
\ Whether a file's source begins with the line split-str, which marks the file.
public
: SPLIT-STR-FILE? ( str -- bool ) {: s:str :}
   s STR:LEN 9 < IF 0 0= 0= EXIT THEN
   s STR:DATA 9 >str s" split-str" STR:= 0= IF 0 0= 0= EXIT THEN
   s STR:LEN 9 = IF 0 0= EXIT THEN
   s STR:DATA 9 + c@ 10 = ;
private

\ The `tile` and `uniform` family ids, captured by type-family.f at
\ registration. A word whose declared effect consumes a `tile` and produces a
\ `uniform` is a block reduction lowered with `bar.sync`, sound only under
\ block-uniform control. 0 means the registry is not loaded: no detection.
public
variable PTX-TILE-FAM      0 PTX-TILE-FAM !
private
public
variable PTX-UNIFORM-FAM   0 PTX-UNIFORM-FAM !
private
\ cp.async pipeline-slot typestate: the `cpp-committed` and `cpp-ready` family
\ ids, captured with tile and uniform. The WAIT step ( cpp-committed<p> --
\ cpp-ready<p> ) retires the copy group and fences with `bar.sync`; as the only
\ sound way to make a ready slot it is the same block-uniform barrier as the
\ tile->uniform reduction, and meets CTL-BARRIER at the same choke
\ (PTX-BARRIER-ROWS?/BARRIER-CUR?). 0 means no detection.
public
variable PTX-CPCOMMITTED-FAM   0 PTX-CPCOMMITTED-FAM !
private
public
variable PTX-CPREADY-FAM       0 PTX-CPREADY-FAM !
private
\ OR CTL-BARRIER into a symbol's control flags. A `defer` so
\ E-ADD-EFFECT calls it with a known effect; the default drops the sym until
\ PTX-BARRIER-SET installs.
public
defer PTX-BARRIER-SET-XT ( n -- )
private

\ A successful scan used only for native call shapes grants no source authority.
\ Its recovery use stands, as every check's does: the native compiler withholds
\ the definition the scan checked for it.
\ The scope and the late publication hook belong to this checker instance. The
\ private hook is armed after NORETS is available; declaration dispatch still
\ belongs to the retained source owner before that point.
;using
;using
;package
;package
