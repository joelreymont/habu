\ type-family.f: package TFAM, the family (TFAM), variant (SUMV), product-field
\ and logical-layout registries for the checker; loaded unchecked in the checker
\ prefix after type-schema.f. Records key on (package, canonical lowercase tail);
\ names are byte offsets into one string pool, so records hold only integers.
\ Registries roll back through RBF-PUSH / RBF-POP.
\ Storage size: a product's fields lie in declared order, each at the running
\ byte offset rounded up to its type's alignment, a buffer at the next cell in
\ whole cells; the record ends at whole cells, aligned to CELL. A walk reads
\ argument storage from a frame [base, top) of TFS, cell 2*i holding argument
\ i's size and 2*i+1 its alignment, and argument cells from the TFW frame at
\ the same indices: a family that is no product takes its width in cells.

\ TFAM's words are private except its error codes, FIELD-NAME-BAD? and
\ RESERVED-FIELD?; an engine package takes one with `EXPORT TFAM:NAME`.
\ The inner packages this file opens (TYPE-NAME, TYPE-FIELD, SCHEMA-REG) are
\ top-level packages, not parts of TFAM, since a `package` inside an open one
\ opens a part of it: each inner block closes TFAM, reopens it after, and
\ EXPORTs what it calls.
package TFAM
private
EXPORT SCHEMA-REG:SCH-APP
EXPORT SCHEMA-REG:SCH-CON
EXPORT SCHEMA-REG:SCH-N
EXPORT SCHEMA-REG:SCH-PARAM
EXPORT SCHEMA-REG:SCH-PTR
EXPORT SCHEMA-REG:SCH-QUOT
EXPORT SCHEMA-REG:SCH-QUOT-ROWS
EXPORT SCHEMA-REG:SCH-ROOT-N
EXPORT SCHEMA-REG:SCH-ROW
EXPORT SCHEMA-REG:SCHEMA-A@
EXPORT SCHEMA-REG:SCHEMA-APP
EXPORT SCHEMA-REG:SCHEMA-APP?
EXPORT SCHEMA-REG:SCHEMA-B@
EXPORT SCHEMA-REG:SCHEMA-C@
EXPORT SCHEMA-REG:SCHEMA-CON
EXPORT SCHEMA-REG:SCHEMA-CON?
EXPORT SCHEMA-REG:SCHEMA-FIELD-ROOT
EXPORT SCHEMA-REG:SCHEMA-NODE-OK?
EXPORT SCHEMA-REG:SCHEMA-PARAM
EXPORT SCHEMA-REG:SCHEMA-PARAM?
EXPORT SCHEMA-REG:SCHEMA-PTR
EXPORT SCHEMA-REG:SCHEMA-PTR?
EXPORT SCHEMA-REG:SCHEMA-QUOT
EXPORT SCHEMA-REG:SCHEMA-QUOT-DIN@
EXPORT SCHEMA-REG:SCHEMA-QUOT-DOUT@
EXPORT SCHEMA-REG:SCHEMA-QUOT-FACTS@
EXPORT SCHEMA-REG:SCHEMA-QUOT-HASR@
EXPORT SCHEMA-REG:SCHEMA-QUOT-RIN@
EXPORT SCHEMA-REG:SCHEMA-QUOT-ROUT@
EXPORT SCHEMA-REG:SCHEMA-QUOT-ROW@
EXPORT SCHEMA-REG:SCHEMA-QUOT?
EXPORT SCHEMA-REG:SCHEMA-ROOT+
EXPORT SCHEMA-REG:SCHEMA-ROOT-N@
EXPORT SCHEMA-REG:SCHEMA-ROOT@
EXPORT SCHEMA-REG:SCHEMA-ROW
EXPORT SCHEMA-REG:SCHEMA-ROW-LENT
EXPORT SCHEMA-REG:SCHEMA-ROW-LENT@
EXPORT SCHEMA-REG:SCHEMA-ROW-COUNT@
EXPORT SCHEMA-REG:SCHEMA-ROW-ELEM@
EXPORT SCHEMA-REG:SCHEMA-ROW-OK?
EXPORT SCHEMA-REG:SCHEMA-ROW-START@
EXPORT SCHEMA-REG:SCHEMA-ROW?
EXPORT SCHEMA-REG:SCHEMA-TAG@
EXPORT SCHEMA-REG:SCHEMA-XT?
EXPORT POINTER-STORAGE:TABLE-BASE
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE

\ --- kind of a family (what its values are).

0 constant TK-CELL          \ scalar-cell family (no ADT layout)
1 constant TK-PRODUCT       \ record / struct
2 constant TK-SUM           \ tagged sum
3 constant TK-ENUM          \ payload-free sum

4 constant TK-EVIDENCE      \ compile-only evidence family

\ --- layout policy (physical representation); the default is TL-STACK-CELL-TAG.

0 constant TL-STACK-CELL-TAG
1 constant TL-PACKED-TAG
2 constant TL-NICHE
3 constant TL-BOXED
4 constant TL-CUSTOM

\ --- parameter kind (kind of each of a family's `arity` parameters).

0 constant PK-CELL
1 constant PK-LAYOUT
2 constant PK-TYPE
4 constant PK-SCOPE        \ non-value lexical scope identity
5 constant PK-REGION       \ non-value host allocation identity

3 constant PK-EVIDENCE

\ Visibility reuses the checker's package modes so registry and package scope
\ never diverge: CHECKER-PACKAGE-PRIVATE (1) / CHECKER-PACKAGE-PUBLIC (2).

public

\ --- named reject codes (thrown, caught by parser/CHECK path or unit `catch`).
7101 constant E-TFAM-CASE     \ uppercase/mixed-case or non-canonical tail token
7102 constant E-TFAM-DUP      \ duplicate tail within the same package
7106 constant E-TFAM-AMBIG    \ two other-package public families tie on a tail
\ E-TDECL-DEF-NAME: a family, variant or public accessor field name that is
\ a keyword or reads as a number.
7123 constant E-TDECL-DEF-NAME

\ 7122 is layout-buffer.f's E-LAYOUT-BOUNDS.
7125 constant E-PF-NAME       \ reserved field tail

private

variable TF-PUB               \ private first-public-match accumulator (-1 = none)

\ declaration parameter spelling.  This is the one reversible alphabet used by
\ every declaration parser and signature generator.  The concrete scalar tokens
\ f, n, and r are deliberately absent, so their meaning never depends on arity.
\ No family is wider: a header names each parameter once, in this alphabet, and
\ the engine's own families take at most 5.

23 constant TFAM-DECL-PARAM-COUNT

create TFAM-DECL-PARAM-ALPHABET
   97 c,  98 c,  99 c,  100 c, 101 c,
   103 c, 104 c, 105 c, 106 c, 107 c,
   108 c, 109 c, 111 c, 112 c, 113 c,
   115 c, 116 c, 117 c, 118 c, 119 c,
   120 c, 121 c, 122 c,

: TFAM-DECL-PARAM>CHAR ( n -- u8 bool ) {: index:n :}
   index 0 < index TFAM-DECL-PARAM-COUNT >= or IF 0 >U8 RES-FALSE EXIT THEN
   TFAM-DECL-PARAM-ALPHABET index + c@ RES-TRUE ;

: TFAM-DECL-CHAR>PARAM ( n -- n bool ) {: char:n :}
   0 BEGIN dup TFAM-DECL-PARAM-COUNT < WHILE
      TFAM-DECL-PARAM-ALPHABET over + c@ char = IF RES-TRUE EXIT THEN
      1 +
   REPEAT
   drop 0 RES-FALSE ;

\ shared string pool. Names are interned as byte offsets; offsets stay valid
\ across a pool grow, so no stored offset ever needs rebasing.

512 constant TF-STR-INIT         \ bytes; holds the built-ins' names (TF-CAP-INIT)
variable TF-STR-CAP-V   TF-STR-INIT TF-STR-CAP-V !
: TF-STR-CAP ( -- n ) TF-STR-CAP-V @ ;
create TF-STR-BOOT   TF-STR-INIT allot
PERSISTED-TABLE-BASE TF-STR-P   TF-STR-BOOT TF-STR-P !
: TF-STR ( -- ^u8 ) TF-STR-P @ ;

variable TF-STR-U   0 TF-STR-U !

EXPORT CHECKER-REG:GROW

: TF-STR-GROW ( n -- ) {: need:n :}
   need TF-STR-CAP-V @ 2 * max {: nc:n :}
   TF-STR-P  TF-STR-CAP-V @  nc  GROW
   nc TF-STR-CAP-V ! ;
: TF-STR-ENSURE ( n -- ) {: add:n :}
   TF-STR-U @ add + TF-STR-CAP-V @ <= IF exit THEN
   TF-STR-U @ add + TF-STR-GROW ;
: TF-STR-SCRUB ( n n -- ) {: lo:n hi:n :} \ zero the pool bytes [lo,hi); see PF-SCRUB
   hi lo ?do 0 TF-STR i + c! loop ;

: TF-INTERN ( str -- n ) {: s:str :}
   s STR:LEN TF-STR-ENSURE                        \ grow first, then cache a stable base
   TF-STR-U @ {: off:n :}
   0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@   TF-STR off + i + c!
      i 1 +
   REPEAT drop
   TF-STR-U @ s STR:LEN + TF-STR-U !
   off ;
: TF-OFF$ ( n n -- str ) {: off:n u:n :}
   TF-STR off + u >str ;
\ Package names compare ignoring case, so the registry and the type entries
\ hold a package in upper case.
: TF-UPPER ( ^u8 n -- ) {: a:^ u:n :}
   u 0 ?do a i + c@ STR:ASCII-UPPER >U8  a i + c! loop ;

\ Canonical tail validation: the registry keeps a tail as written, so a
\ declaration takes only a lowercase tail and rejects any other here.

: TF-LOWER? ( n -- bool ) {: c:n :} c 97 >= c 122 <= and ;   \ a-z
: TF-DIGIT? ( n -- bool ) {: c:n :} c 48 >= c 57 <= and ;    \ 0-9
: TF-TAILBYTE? ( n -- bool ) {: c:n :}   \ lowercase, digit, or internal hyphen
   c TF-LOWER? IF RES-TRUE EXIT THEN
   c TF-DIGIT? IF RES-TRUE EXIT THEN
   c 45 = ;                                                  \ '-'

: TF-HIDDEN? ( str -- bool ) {: s:str :}   \ compaction-hidden field name
   s STR:LEN 0= IF RES-FALSE EXIT THEN
   s STR:DATA c@ 64 = ;                                              \ leading '@'

: TF-HYPHEN-BAD? ( str n -- bool ) {: s:str i:n :}   \ '-' at an edge or doubled
   i 0 = IF RES-TRUE EXIT THEN                      \ leading '-a'
   i s STR:LEN 1 - = IF RES-TRUE EXIT THEN                  \ trailing 'a-'
   s STR:DATA i + 1 - c@ 45 = ;                              \ previous byte also '-' -> 'a--b'

EXPORT CHECK:ARENA-BYTES-ENSURE
EXPORT CHECK:ARENA-ENTRIES-ENSURE
EXPORT CHECK:C2-INIT-FAM
EXPORT CHECK:C2-MUT-FAM
EXPORT CHECK:C2-READ-FAM
EXPORT CHECK:C2-RECORDS-FAM
EXPORT CHECK:C2-ROOT-FAM
EXPORT CHECK:C2-STOW-FAM
EXPORT CHECK:CAST-ARG
EXPORT CHECK:CAST-BOTH
EXPORT CHECK:CAST-COMPOSE
EXPORT CHECK:CAST-FLIP
EXPORT CHECK:CAST-POS
EXPORT CHECK:CAST-SIGNS
EXPORT CHECK:CHECKER-AUTH-PACKAGE$
EXPORT CHECK:CHECKER-AUTH-PACKAGE-ACTIVE?
EXPORT CHECK:CHECKER-AUTH-PACKAGE-MODE@
EXPORT CHECK:CHECKER-COLON-SCAN
EXPORT CHECK:CHECKER-PKG-SYM
EXPORT CHECK:CHECKER-PKG-SYM?
EXPORT CHECK:CHECKER-SYM-IDENTITY
EXPORT CHECK:CHECKER-TYPE-MARK-COVERS?
EXPORT CHECK:CHECKER-USING$
EXPORT CHECK:CHECKER-USING-N
EXPORT CHECK:CK-REC-WID
EXPORT CHECK:CONSTRUCT-WIDE-STAGED-REJECT
EXPORT CHECK:CT-FIND
EXPORT CHECK:CT-LOAD
EXPORT CHECK:CT-LINEAR?
EXPORT CHECK:CT-LIVE?
EXPORT CHECK:CT-NAME$
EXPORT CHECK:CTL-READS-MORE
EXPORT CHECK:CTL-STATABLE
EXPORT CHECK:CTOR-EXTEND?-XT
EXPORT CHECK:CTOR-OWNER-XT
EXPORT CHECK:CTOR-SYM?-XT
EXPORT CHECK:CTOR-WORD?-XT
EXPORT CHECK:CW-MEMBER-OFFSET
EXPORT CHECK:CW-MEMBER-SPAN
EXPORT CHECK:CW-MEMBER-STRIDE
EXPORT CHECK:CWIN-ADD
EXPORT CHECK:DCUR
EXPORT CHECK:EFFECT-TYPE-FAM
EXPORT CHECK:ENTRIES-PENDING
EXPORT CHECK:EXT-PROD-FAM
EXPORT CHECK:EXT-REDX-FAM
EXPORT CHECK:FAILSET
EXPORT CHECK:FIELD-FAM
EXPORT CHECK:FRESH
EXPORT CHECK:HIDDEN-PARAM?
EXPORT CHECK:HIDDEN-SLOT@
EXPORT CHECK:HIDX-ENSURE
EXPORT CHECK:HIDX-VALID
EXPORT CHECK:HOLD-WIDTHS
EXPORT CHECK:IDX-HEAD!
EXPORT CHECK:IDX-HEAD@
EXPORT CHECK:IDX-HEADS-CLEAR
EXPORT CHECK:ISVAR
EXPORT CHECK:KEEP-QUOT
EXPORT CHECK:LAYOUT-PARAM?
EXPORT CHECK:LAYOUT-WIDTH-OPEN?
EXPORT CHECK:LOAN-FIELD-FAM
EXPORT CHECK:LOGICAL-KNOWN?
EXPORT CHECK:MDIAG-COMPILE!
EXPORT CHECK:MEMBERS-FIND
EXPORT CHECK:MEMBERS-KEEP
EXPORT CHECK:MK-ATOM
EXPORT CHECK:MK-CON
EXPORT CHECK:MK-LOGICAL
EXPORT CHECK:MK-PARAM
EXPORT CHECK:MK-PTR
EXPORT CHECK:MK-PUSH
EXPORT CHECK:MK-QROW
EXPORT CHECK:MK-QUOT
EXPORT CHECK:MK-ROW
EXPORT CHECK:MK-VAR
EXPORT CHECK:MWIN-CELLS!
EXPORT CHECK:NEW
EXPORT CHECK:NOMINAL-PROVIDER
EXPORT CHECK:NULLABLE-FAM
EXPORT CHECK:OPAQUE-XT
EXPORT CHECK:OWN-TYPE-N
EXPORT CHECK:P>REST
EXPORT CHECK:PADQ-ADD
EXPORT CHECK:PADQ-AT
EXPORT CHECK:PADQ-N
EXPORT CHECK:PADQ-PIN
EXPORT CHECK:P>TYPE
EXPORT CHECK:PARAM-SCR
EXPORT CHECK:PARAM-SCR+
EXPORT CHECK:PARAM-SCR-N
EXPORT CHECK:PARAM>ARG
EXPORT CHECK:PARAM>ARGC
EXPORT CHECK:PARAM>FAM
EXPORT CHECK:PAIRS-FLIPPED
EXPORT CHECK:PAIRS-FORWARD
EXPORT CHECK:PAY
EXPORT CHECK:PTR>INNER
EXPORT CHECK:PTX-CPCOMMITTED-FAM
EXPORT CHECK:PTX-CPREADY-FAM
EXPORT CHECK:PTX-TILE-FAM
EXPORT CHECK:PTX-UNIFORM-FAM
EXPORT CHECK:PUSH-LOGICAL
EXPORT CHECK:PUSH-TERM
EXPORT CHECK:Q-FACTS!
EXPORT CHECK:Q-LENT!
EXPORT CHECK:XMASK-BITS
EXPORT CHECK:BORROW-PUSH
EXPORT CHECK:ROW-PUSHES
EXPORT CHECK:Q>BLOCK
EXPORT CHECK:Q>FACTS
EXPORT CHECK:R-RES
EXPORT CHECK:REACH-QUOTED
EXPORT CHECK:REC-IX
EXPORT CHECK:REC-ON
EXPORT CHECK:RECORDED-STEP
EXPORT CHECK:REG-EXT-AOT-FAMILY-NAME-XT
EXPORT CHECK:REG-GROW1
EXPORT CHECK:SEED-TERM?
EXPORT CHECK:SIG-EXACT-MODE
EXPORT CHECK:SIG-FACTS-MODE
EXPORT CHECK:SLOT-KEEPS?
EXPORT CHECK:SLOT>VAR
EXPORT CHECK:SPAN-FAM
EXPORT CHECK:STR-FAM
EXPORT CHECK:T-RES
EXPORT CHECK:T-STORE
EXPORT CHECK:T-UNSTALE
EXPORT CHECK:T-WIDTH
EXPORT CHECK:TAG
EXPORT CHECK:TFAM-ARITY-XT
EXPORT CHECK:TFAM-CELL?-XT
EXPORT CHECK:TFAM-WRAP?-XT
EXPORT CHECK:TFAM-CLAIMED?-XT
EXPORT CHECK:TFAM-CON-LIN-XT
EXPORT CHECK:TFAM-INST-LAYOUT-XT
EXPORT CHECK:TFAM-INST-PLACES-XT
EXPORT CHECK:TFAM-INST-STRIDE?-XT
EXPORT CHECK:TFAM-LAYOUT?-XT
EXPORT CHECK:TFAM-LIN-N-XT
EXPORT CHECK:TFAM-MAY-LIN-XT
EXPORT CHECK:TFAM-MEMBERS-XT
EXPORT CHECK:TFAM-PAIR-SLOT-XT
EXPORT CHECK:TFAM-PKG-XT
EXPORT CHECK:TFAM-REGION-SLOT-XT
EXPORT CHECK:TFAM-RESOLVE-XT
EXPORT CHECK:TFAM-SCOPE-SLOT-XT
EXPORT CHECK:TFAM-SLOT-REACH-XT
EXPORT CHECK:TFAM-TYPE-SLOT-XT
EXPORT CHECK:TFAM-WIDTH-SLOT-XT
EXPORT CHECK:TFAM-WIDTH-XT
EXPORT CHECK:TFM-EPOCH
EXPORT CHECK:TFM-EPOCH+
EXPORT CHECK:TKF
EXPORT CHECK:TKFU
EXPORT CHECK:TOKFOLD
EXPORT CHECK:TOP-STEP
EXPORT CHECK:TVK-REGION!
EXPORT CHECK:TVK-SCOPE!
EXPORT CHECK:TVK-STORED!
EXPORT CHECK:TVK-UNSIZED!
EXPORT CHECK:TYPE-MAY-ARRIVE-XT
EXPORT CHECK:TYPE-REP-CLOSED?
EXPORT CHECK:TYPE-USE-CHECK
EXPORT CHECK:UNMAKE-SEED-LAYOUT
EXPORT CHECK:UNSTALED-STORE
EXPORT CHECK:UNSTALED-WIDTH
EXPORT CHECK:VREC-FIND
EXPORT CHECK:VREC-LOAD
EXPORT CHECK:WF-PLACE+
EXPORT CHECK:WFP-N
EXPORT CHECK:WFP@
EXPORT CHECK:WIDTH-FAM
EXPORT CHECK:WIDTH-IN-FAM
EXPORT CHECK:WIDTH-OPEN-VALUE?
EXPORT CHECK:WRITE-WINDOW-CK

: TF-CANON? ( str -- bool ) {: s:str :}    \ tailbytes + internal single '-' + >=1 letter
   s STR:LEN 0= IF RES-FALSE EXIT THEN
   0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@ TF-TAILBYTE? 0= IF RES-FALSE EXIT THEN
      s STR:DATA i + c@ 45 = IF
         s i TF-HYPHEN-BAD? IF RES-FALSE EXIT THEN
      THEN
      i 1 +
   REPEAT drop
   0 BEGIN dup s STR:LEN < WHILE                             \ require at least one letter
      {: i:n :}
      s STR:DATA i + c@ TF-LOWER? IF RES-TRUE EXIT THEN
      i 1 +
   REPEAT drop
   RES-FALSE ;
: TF-REQUIRE-CANON ( str -- )   \ reject uppercase/mixed-case at declaration
   TF-CANON? 0= IF E-TFAM-CASE throw THEN ;

\ param-kind pool (one PK-* cell per parameter of every family, contiguous).

128 constant TF-PK-INIT          \ holds the built-ins' param kinds (TF-CAP-INIT)
variable TF-PK-CAP-V   TF-PK-INIT TF-PK-CAP-V !
: TF-PK-CAP ( -- n ) TF-PK-CAP-V @ ;
create TF-PK-BOOT   TF-PK-INIT cells allot
PERSISTED-TABLE-BASE TF-PK-P   TF-PK-BOOT TF-PK-P !
: TF-PK-BASE ( -- ^n ) TF-PK-P @ ;

variable TF-PK-N   0 TF-PK-N !

: TF-PK-GROW ( n -- ) {: need:n :}
   need TF-PK-CAP-V @ 2 * max {: nc:n :}
   TF-PK-P  TF-PK-CAP-V @ cells  nc cells  GROW
   nc TF-PK-CAP-V ! ;
: TF-PK-ENSURE ( -- )
   TF-PK-N @ TF-PK-CAP-V @ < IF exit THEN
   TF-PK-N @ 1 + TF-PK-GROW ;
: TF-PK-SCRUB ( n n -- ) {: lo:n hi:n :}  \ zero the param-kind cells [lo,hi); see PF-SCRUB
   TF-PK-BASE lo hi ARENA-CELLS-ZERO ;
: TF-PK+ ( n -- ) {: k:n :}
   TF-PK-ENSURE
   k TF-PK-N @ cells TF-PK-BASE + !
   TF-PK-N @ 1 + TF-PK-N ! ;

\ TFAM record arena.
\ Every registry record below contains only scalar ids, counts, codes, or
\ interned offsets, so its arena needs no pointer relocation.

0 cells constant TF.PKG-OFF-AT
1 cells constant TF.PKG-U-OFF
2 cells constant TF.VIS-OFF
3 cells constant TF.NAME-OFF-AT
4 cells constant TF.NAME-U-OFF
5 cells constant TF.ARITY-OFF
6 cells constant TF.KIND-OFF
7 cells constant TF.PK-START-OFF
8 cells constant TF.LAYOUT-OFF
9 cells constant TF.SLOTS-OFF
10 cells constant TF.VAR-START-OFF
11 cells constant TF.VAR-COUNT-OFF
12 cells constant TF.FLD-START-OFF
13 cells constant TF.FLD-COUNT-OFF
14 cells constant TF.SCHEMA-ROOT-OFF
15 cells constant TF.DERIVE-OFF
\ TF.TAILNEXT: next family id (+1) in this family's tail bucket, 0 at the end of the
\ chain. It is the registry's own lookup index (TFX-* below), which is why it
\ lives in the record rather than in a side table that could drift from it.
16 cells constant TF.TAILNEXT-OFF
\ TF.OPAQUE: nonzero when the family's generated words take the private-family
\ placement (the OPAQUE header clause, structure-decl.f OPAQUE-CLAUSE).
17 cells constant TF.OPAQUE-OFF
\ TF.ENTRY: the family's type entry, its record index + 1; 0 when it has none.
18 cells constant TF.ENTRY-OFF
\ TF.AT-NAME: the name of the family's generated AT (GEN-NAME!), 0 when it has none.
19 cells constant TF.AT-NAME-OFF
\ TF.FILE: the require check's id of the file that declared the family, 0 for
\ no file's; TF.SEAL: the seal in force when its source declared it, 0 for none.
20 cells constant TF.FILE-OFF
21 cells constant TF.SEAL-OFF
\ TF.BYTES: a product's storage size in bytes, whole cells; 0 for any other kind.
22 cells constant TF.BYTES-OFF

23 cells constant TF-REC

: TF.PKG-OFF ( ^a -- ^a ) TF.PKG-OFF-AT + ;
: TF.PKG-U ( ^a -- ^a ) TF.PKG-U-OFF + ;
: TF.VIS ( ^a -- ^a ) TF.VIS-OFF + ;

: TF.NAME-OFF ( ^a -- ^a ) TF.NAME-OFF-AT + ;
: TF.NAME-U ( ^a -- ^a ) TF.NAME-U-OFF + ;

: TF.ARITY ( ^a -- ^a ) TF.ARITY-OFF + ;
: TF.KIND ( ^a -- ^a ) TF.KIND-OFF + ;
: TF.PK-START ( ^a -- ^a ) TF.PK-START-OFF + ;
: TF.LAYOUT ( ^a -- ^a ) TF.LAYOUT-OFF + ;
: TF.SLOTS ( ^a -- ^a ) TF.SLOTS-OFF + ;
: TF.VAR-START ( ^a -- ^a ) TF.VAR-START-OFF + ;
: TF.VAR-COUNT ( ^a -- ^a ) TF.VAR-COUNT-OFF + ;
: TF.FLD-START ( ^a -- ^a ) TF.FLD-START-OFF + ;
: TF.FLD-COUNT ( ^a -- ^a ) TF.FLD-COUNT-OFF + ;
: TF.SCHEMA-ROOT ( ^a -- ^a ) TF.SCHEMA-ROOT-OFF + ;
: TF.DERIVE ( ^a -- ^a ) TF.DERIVE-OFF + ;
: TF.TAILNEXT ( ^a -- ^a ) TF.TAILNEXT-OFF + ;
: TF.OPAQUE ( ^a -- ^a ) TF.OPAQUE-OFF + ;
: TF.ENTRY ( ^a -- ^a ) TF.ENTRY-OFF + ;
: TF.AT-NAME ( ^a -- ^a ) TF.AT-NAME-OFF + ;
: TF.FILE ( ^a -- ^a ) TF.FILE-OFF + ;
: TF.SEAL ( ^a -- ^a ) TF.SEAL-OFF + ;
: TF.BYTES ( ^a -- ^a ) TF.BYTES-OFF + ;


\ Each boot store holds the built-in families this file declares, so a written
\ program keeps them in its DATA: the linker rejects a cell into mapped memory.
64 constant TF-CAP-INIT
variable TF-CAP-V   TF-CAP-INIT TF-CAP-V !
: TF-CAP ( -- n ) TF-CAP-V @ ;
create TF-A-BOOT   TF-CAP-INIT TF-REC * allot
PERSISTED-TABLE-BASE TF-A-P   TF-A-BOOT TF-A-P !
: TF-BASE ( -- ^n ) TF-A-P @ ;

variable TFAM-N   0 TFAM-N !

: TF-GROW ( n -- ) {: need:n :}
   need TF-CAP-V @ 2 * max {: nc:n :}
   TF-A-P  TF-CAP-V @ TF-REC *  nc TF-REC *  GROW
   nc TF-CAP-V ! ;
: TF-ENSURE ( -- )
   TFAM-N @ TF-CAP-V @ < IF exit THEN
   TFAM-N @ 1 + TF-GROW ;
: TF-SCRUB ( n n -- ) {: lo:n hi:n :}     \ zero the family records [lo,hi); see PF-SCRUB
   TF-BASE  lo TF-REC CELL / *  hi TF-REC CELL / *  ARENA-CELLS-ZERO ;

: TF-REC@ ( n -- ^n ) {: id:n :}
   id TF-REC * TF-BASE + ;

: TFAM-N@ ( -- n ) TFAM-N @ ;            \ family high-water (rollback/tests)

\ --- read-only queries.
: TFAM-PKG$ ( n -- str ) {: id:n :}
   id TF-REC@ {: r:^ :}  r TF.PKG-OFF @ r TF.PKG-U @ TF-OFF$ ;

;package

package TFAM
private

: TFAM-NAME$ ( n -- str ) {: id:n :}
   id TF-REC@ {: r:^ :}  r TF.NAME-OFF @ r TF.NAME-U @ TF-OFF$ ;

: TFAM-VIS@ ( n -- n ) TF-REC@ TF.VIS @ ;
: TFAM-ARITY@ ( n -- n ) TF-REC@ TF.ARITY @ ;
: TFAM-KIND@ ( n -- n ) TF-REC@ TF.KIND @ ;
: TFAM-LAYOUT-POLICY@ ( n -- n ) TF-REC@ TF.LAYOUT @ ;
: TFAM-NICHE? ( n -- bool ) TFAM-LAYOUT-POLICY@ TL-NICHE = ;
: TFAM-SLOTS@ ( n -- n ) TF-REC@ TF.SLOTS @ ;
: TFAM-BYTES@ ( n -- n ) TF-REC@ TF.BYTES @ ;
: TFAM-VAR-START@ ( n -- n ) TF-REC@ TF.VAR-START @ ;
: TFAM-VAR-COUNT@ ( n -- n ) TF-REC@ TF.VAR-COUNT @ ;
: TFAM-FLD-START@ ( n -- n ) TF-REC@ TF.FLD-START @ ;
: TFAM-FLD-COUNT@ ( n -- n ) TF-REC@ TF.FLD-COUNT @ ;
: TFAM-PK@ ( n n -- n ) {: id:n i:n :}
   id TF-REC@ TF.PK-START @ i + cells TF-PK-BASE + @ ;

: TFAM-PUBLIC? ( n -- bool ) TFAM-VIS@ CHECKER-PACKAGE-PUBLIC = ;
: TFAM-CELL? ( n -- bool ) TFAM-KIND@ TK-CELL = ;
: TFAM-PRODUCT? ( n -- bool ) TFAM-KIND@ TK-PRODUCT = ;
: TFAM-SUM? ( n -- bool ) TFAM-KIND@ TK-SUM = ;
: TFAM-ENUM? ( n -- bool ) TFAM-KIND@ TK-ENUM = ;
: TFAM-LAYOUT? ( n -- bool ) {: id:n :}
   id TFAM-PRODUCT? id TFAM-SUM? or id TFAM-ENUM? or ;

\ --- opt-in derived words: a DERIVE clause marks the family record; the sumtype
\ generator emits the derived words and the ctor-word predicate below recognizes
\ their fixed tails like generated constructors.
1 constant DRV-EQ
2 constant DRV-HASH
4 constant DRV-ADDR              \ address surface: one accessor per field
8 constant DRV-INIT              \ initialized-record field accessors
16 constant DRV-TAG              \ checked conversion from a tag, TAG>
32 constant DRV-NAME             \ the variant's declared name, NAME$

: TFAM-DERIVE@ ( n -- n ) TF-REC@ TF.DERIVE @ ;

: TFAM-DERIVE-EQ! ( n -- ) TF-REC@ TF.DERIVE dup @ DRV-EQ or swap ! ;
: TFAM-DERIVE-EQ? ( n -- bool ) TFAM-DERIVE@ DRV-EQ and 0 <> ;
: TFAM-DERIVE-HASH! ( n -- ) TF-REC@ TF.DERIVE dup @ DRV-HASH or swap ! ;
: TFAM-DERIVE-HASH? ( n -- bool ) TFAM-DERIVE@ DRV-HASH and 0 <> ;
: TFAM-DERIVE-ADDR! ( n -- ) TF-REC@ TF.DERIVE dup @ DRV-ADDR or swap ! ;
: TFAM-DERIVE-ADDR? ( n -- bool ) TFAM-DERIVE@ DRV-ADDR and 0 <> ;
: TFAM-DERIVE-INIT! ( n -- ) TF-REC@ TF.DERIVE dup @ DRV-INIT or swap ! ;
: TFAM-DERIVE-INIT? ( n -- bool ) TFAM-DERIVE@ DRV-INIT and 0 <> ;
: TFAM-DERIVE-TAG! ( n -- ) TF-REC@ TF.DERIVE dup @ DRV-TAG or swap ! ;
: TFAM-DERIVE-TAG? ( n -- bool ) TFAM-DERIVE@ DRV-TAG and 0 <> ;
: TFAM-DERIVE-NAME! ( n -- ) TF-REC@ TF.DERIVE dup @ DRV-NAME or swap ! ;
: TFAM-DERIVE-NAME? ( n -- bool ) TFAM-DERIVE@ DRV-NAME and 0 <> ;
: TFAM-DERIVE-ANY? ( n -- bool ) TFAM-DERIVE@ 0 <> ;

\ The OPAQUE header clause: the family stays as visible as it was declared, and
\ every word it GENERATES takes the private-family placement (bare FAMILY-MEMBER
\ spelling in the declaring package's private wordlist, protected by name).
\ TFAM-GEN-PUBLIC? is the one predicate generation and recognition read; type
\ resolution keeps reading TFAM-PUBLIC?. No TFM-EPOCH bump, as the derive
\ setters: the TFM-STORE memo reads TFAM-OPAQUE?, but the header clause runs
\ before the field commit that moves the epoch, so no answer predates it.
: TFAM-OPAQUE! ( n -- ) TF-REC@ TF.OPAQUE -1 swap ! ;
: TFAM-OPAQUE? ( n -- bool ) TF-REC@ TF.OPAQUE @ 0 <> ;
: TFAM-GEN-PUBLIC? ( n -- bool ) {: fam:n :}
   fam TFAM-PUBLIC? fam TFAM-OPAQUE? 0= and ;

\ A boxed value is one pointer and a niche value one cell with the discriminant
\ folded into the payload, so the width branch keys on the policy before the
\ kind. Only TFAM-LAYOUT! reaches them (the POLICY clause rejects boxed).

: TFAM-BOXED-OR-NICHE? ( n -- bool ) {: id:n :}   \ policy collapses the value to one cell
   id TFAM-LAYOUT-POLICY@ {: p:n :}
   p TL-BOXED = p TL-NICHE = or ;

\ Logical width in stack cells. Under stack-cell-tag a sum is W = M + 1 cells, M
\ the widest variant payload: payload slots in declared order, slot0 deepest,
\ padding above a shorter payload, the tag on top. An enum is its tag alone; a
\ product is its field cells in slot order, with no tag; a cell, evidence,
\ boxed (one pointer) or niche-null (null is the empty variant) family is one
\ cell. packed keeps the stack cells and adds only a memory descriptor
\ (PACKED-DESC) that narrows the tag. TFAM-WIDTH@ is the declared width, every
\ parameter one cell; TFAM-INST-WIDTH@ is the width of an instantiated term. In
\ the checker (checker.f PUSH-LOGICAL) a layout type whose width is known,
\ linear included, expands to its W hidden physical terms and generic stack
\ words move whole bundles; one whose width reads an open argument stays one
\ logical cell. A sum whose payload may be linear is linear. render.f compacts a
\ hidden run back to family<args>.

: TFAM-WIDTH@ ( n -- n ) {: id:n :}
   id TFAM-BOXED-OR-NICHE? IF 1 EXIT THEN
   id TFAM-SUM? id TFAM-ENUM? or IF id TFAM-SLOTS@ 1 + EXIT THEN
   id TFAM-PRODUCT? IF id TFAM-SLOTS@ EXIT THEN
   1 ;

\ TFM-EPOCH dates the family facts memo (TFM, further down). Every event that can
\ change a memoized answer moves it: the four mutators below, a variant or field
\ record appended, the field commit watermark moving, any rewind that retires a
\ family, variant or field record, and a store swap (STORES-OPEN, STORES-CLOSE). Records never change in place otherwise, so an
\ answer stamped with the current epoch is still the answer a walk would give.

\ --- field mutators.
: TFAM-LAYOUT! ( n n -- ) {: id:n p:n :}
   p id TF-REC@ TF.LAYOUT !
   TFM-EPOCH+ ;
: TFAM-SLOTS! ( n n -- ) swap TF-REC@ TF.SLOTS !  TFM-EPOCH+ ;
: TFAM-BYTES! ( n n -- ) swap TF-REC@ TF.BYTES !  TFM-EPOCH+ ;

\ A STRUCTURE learns its kind at its close: one with no field is a cell family.
: TFAM-KIND! ( n n -- ) swap TF-REC@ TF.KIND !  TFM-EPOCH+ ;

\ An empty range (count 0) is stored as start 0 count 0, never at the
\ store's high-water: it names no record, so its start is the same whatever
\ an earlier file left in the store.
: TFAM-VAR-RANGE! ( n n n -- ) {: id:n s:n c:n :}
   c 0= IF 0 ELSE s THEN id TF-REC@ TF.VAR-START !
   c id TF-REC@ TF.VAR-COUNT !
   TFM-EPOCH+ ;
: TFAM-FLD-RANGE! ( n n n -- ) {: id:n s:n c:n :}
   c 0= IF 0 ELSE s THEN id TF-REC@ TF.FLD-START !
   c id TF-REC@ TF.FLD-COUNT !
   TFM-EPOCH+ ;

EXPORT CHECKER-REG:SCRATCH{
EXPORT CHECKER-REG:}SCRATCH
\ The kind memo's current generation, 0 for none, and the last one handed out.
SCRATCH{
variable PF-GEN   variable PF-GEN-N
}SCRATCH
: PF-GEN-NEW ( -- ) PF-GEN-N @ 1 + dup PF-GEN-N !  PF-GEN ! ;

: TFAM-PK! ( n n n -- ) {: id:n i:n k:n :}
   \ A memoized kind may read this one, so a change starts a new generation.
   PF-GEN @ 0 <> IF id i TFAM-PK@ k <> IF PF-GEN-NEW THEN THEN
   k id TF-REC@ TF.PK-START @ i + cells TF-PK-BASE + ! ;

\ --- matching and lookup.

: TFAM-PKG-MATCH? ( str n -- bool ) {: ps:str id:n :}
   id TFAM-PKG$ ps STR:=CI ;
: TFAM-NAME-MATCH? ( str n -- bool ) {: ns:str id:n :}
   id TFAM-NAME$ ns STR:= ;

\ --- tail index (TFX). TFAM-FIND-IN asks about one tail, so it walks the records
\ sharing its hash bucket instead of [0, TFAM-N). Records are pushed on their
\ bucket in id order and retired newest-first, so a retired record is always at its
\ bucket head and rewinding TFAM-N is the chain's retirement. The bucket count
\ follows the record arena's capacity; a capacity change or a rewind outside the
\ retire seam rebuilds the whole index.

128 constant TFX-SLOTS-INIT             \ power of two; grown to keep load <= 1/2

variable TFX-SLOTS-V   TFX-SLOTS-INIT TFX-SLOTS-V !

: TFX-SLOTS ( -- n ) TFX-SLOTS-V @ ;

create TFX-A-BOOT   TFX-SLOTS-INIT cells allot
PERSISTED-TABLE-BASE TFX-A-P   TFX-A-BOOT TFX-A-P !
: TFX-BASE ( -- ^n ) TFX-A-P @ ;
variable TFX-READY   0 TFX-READY !

variable TFX-HI      0 TFX-HI !

variable TFX-CAP     0 TFX-CAP !      \ the TF-CAP the buckets were sized for
variable TFX-I                \ private build/retire index
variable TFX-CUR              \ private bucket-walk cursor

: TFX-BKT ( n -- ^n ) {: slot:n :}
   slot cells TFX-BASE + ;

\ Hashes the exact bytes, because TFAM-NAME-MATCH? compares the exact bytes:
\ registry tails are canonical lowercase, so a non-canonical token misses here
\ for the same reason it misses the comparison.
: TFX-HASH ( str -- n ) {: ns:str :}
   FNV:BASIS ns FNV:BYTES TFX-SLOTS 1 - and ;

: TFX-ID-BKT ( n -- ^n ) {: id:n :}
   id TFAM-NAME$ TFX-HASH TFX-BKT ;

: TFX-PUSH ( n -- ) {: id:n :}
   id TFX-ID-BKT {: b:^ :}
   b @ id TF-REC@ TF.TAILNEXT !
   id 1 + b ! ;

: TFX-POP ( n -- ) {: id:n :}
   id TFX-ID-BKT {: b:^ :}
   id TF-REC@ TF.TAILNEXT @ b ! ;

: TFX-BKTS-CLEAR ( -- )
   0 BEGIN dup TFX-SLOTS < WHILE
      0 over TFX-BKT !
      1 +
   REPEAT drop ;

\ Keep the load factor at or below one half, so a bucket walk stays a handful of
\ records however many families the program declares.
: TFX-SLOTS-NEED ( -- n )
   TFX-SLOTS-INIT
   BEGIN dup TF-CAP 2 * < WHILE 2 * REPEAT ;

: TFX-RESIZE ( -- )
   TF-CAP TFX-CAP !
   TFX-SLOTS-NEED {: need:n :}
   need TFX-SLOTS = IF EXIT THEN
   TFX-A-P  TFX-SLOTS cells  need cells  GROW
   need TFX-SLOTS-V ! ;

: TFX-BUILD ( -- )
   TFX-RESIZE
   TFX-BKTS-CLEAR
   0 TFX-I !
   BEGIN TFX-I @ TFAM-N @ < WHILE
      TFX-I @ TFX-PUSH
      TFX-I @ 1 + TFX-I !
   REPEAT
   TFAM-N @ TFX-HI !
   -1 TFX-READY ! ;

\ On every registry lookup, so the question is three cell reads: has the index
\ been built, has the store rewound under it, and has the record arena been
\ resized since the buckets were sized from it.
: TFX-ENSURE ( -- )
   TFX-READY @ 0=
   TFAM-N @ TFX-HI @ < or
   TFX-CAP @ TF-CAP <> or IF TFX-BUILD THEN ;

\ Pops records [newn, TFAM-N) before TFAM-N rewinds to newn, newest first so each
\ popped record is at its bucket head.
: TFX-RETIRE ( n -- ) {: newn:n :}
   TFX-READY @ 0= IF EXIT THEN
   TFAM-N @ 1 -
   BEGIN dup newn >= WHILE
      dup TFX-POP
      1 -
   REPEAT drop
   newn TFX-HI ! ;

\ The record is already inside [0, TFAM-N) by the time its fields are written, so
\ the caller runs TFX-ENSURE BEFORE committing the slot — a rebuild here would
\ chain the new record once and this push would chain it a second time.
: TFX-ADD ( n -- ) {: id:n :}
   id TFX-PUSH
   TFAM-N @ TFX-HI ! ;

\ exact (package,tail) — the qualified-lookup and duplicate-detection primitive.

EXPORT BOOT:TYPES-WL
: TFAM-FIND-IN ( str str -- n bool )
   {: ps:str ns:str :}
   TFX-ENSURE
   ns TFX-HASH TFX-BKT @ TFX-CUR !
   BEGIN TFX-CUR @ 0 <> WHILE
      TFX-CUR @ 1 - {: id:n :}
      ps id TFAM-PKG-MATCH? IF
         ns id TFAM-NAME-MATCH? IF id RES-TRUE EXIT THEN
      THEN
      id TF-REC@ TF.TAILNEXT @ TFX-CUR !
   REPEAT
   0 RES-FALSE ;

\ --- declaration. Storage only ever sees canonical lowercase tails.

: TFAM-PK-RESERVE ( n -- ) {: k:n :}        \ default every parameter to PK-CELL
   0 BEGIN dup k < WHILE
      PK-CELL TF-PK+
      1 +
   REPEAT drop ;

\ Registers the family a declaration or a type entry names; TFAM-DECL is a
\ declaration's, which registers a nominal type, and ER-HEAD reads one declared.
: TFAM-REGISTER ( str n str n n -- n )
   {: ps:str vis:n ns:str arity:n kind:n :}
   WRITE-WINDOW-CK                        \ src/core/checker.f WRITE-WINDOW
   ns TF-REQUIRE-CANON
   ps ns TFAM-FIND-IN IF drop E-TFAM-DUP throw THEN drop   \ FIND returns (id-or-0 flag); drop the id
   TF-ENSURE
   TFX-ENSURE                             \ before the slot is committed; see TFX-ADD
   TFAM-N @ {: id:n :}
   ps TF-INTERN {: poff:n :}
   TF-STR poff + ps STR:LEN TF-UPPER
   ns TF-INTERN {: noff:n :}
   id 1 + TFAM-N !                        \ commit the slot before writing it (VREC style)
   id TF-REC@ {: r:^ :}
   poff r TF.PKG-OFF !   ps STR:LEN r TF.PKG-U !
   vis r TF.VIS !
   noff r TF.NAME-OFF !  ns STR:LEN r TF.NAME-U !
   arity r TF.ARITY !    kind r TF.KIND !
   TF-PK-N @ r TF.PK-START !
   TL-STACK-CELL-TAG r TF.LAYOUT !
   0 r TF.SLOTS !
   0 r TF.VAR-START !          0 r TF.VAR-COUNT !
   0 r TF.FLD-START !          0 r TF.FLD-COUNT !
   0 r TF.SCHEMA-ROOT !
   0 r TF.DERIVE !
   0 r TF.TAILNEXT !
   0 r TF.OPAQUE !
   0 r TF.ENTRY !
   0 r TF.AT-NAME !
   REQUIRES:FILE@ r TF.FILE !
   REQUIRES:SEAL@ r TF.SEAL !
   id TFX-ADD                             \ the record's tail is written: it can be found now
   arity TFAM-PK-RESERVE
   id ;

: TFAM-DECL ( str n str n n -- n )
   {: ps:str vis:n ns:str arity:n kind:n :}
   ps ns TYPES-WL COMPILE-READS:PAIR+
   ps vis ns arity kind TFAM-REGISTER ;
NOMINAL-PROVIDER

\ SUMV: sum/enum variant records, keyed by (family-id, variant tail).

0 cells constant SV.FAM-OFF
1 cells constant SV.NAME-OFF-AT
2 cells constant SV.NAME-U-OFF
3 cells constant SV.TAG-OFF
4 cells constant SV.SCH-START-OFF
5 cells constant SV.SCH-COUNT-OFF
6 cells constant SV.PAYCELLS-OFF
7 cells constant SV.CTOR-NAME-OFF
8 cells constant SV.CTOR-PKG-OFF-AT
9 cells constant SV.CTOR-PKG-U-OFF

10 cells constant SUMV-REC

: SV.FAM ( ^a -- ^a ) SV.FAM-OFF + ;
: SV.NAME-OFF ( ^a -- ^a ) SV.NAME-OFF-AT + ;
: SV.NAME-U ( ^a -- ^a ) SV.NAME-U-OFF + ;
: SV.TAG ( ^a -- ^a ) SV.TAG-OFF + ;
: SV.SCH-START ( ^a -- ^a ) SV.SCH-START-OFF + ;
: SV.SCH-COUNT ( ^a -- ^a ) SV.SCH-COUNT-OFF + ;
: SV.PAYCELLS ( ^a -- ^a ) SV.PAYCELLS-OFF + ;
: SV.CTOR-NAME ( ^a -- ^a ) SV.CTOR-NAME-OFF + ;
: SV.CTOR-PKG-OFF ( ^a -- ^a ) SV.CTOR-PKG-OFF-AT + ;
: SV.CTOR-PKG-U ( ^a -- ^a ) SV.CTOR-PKG-U-OFF + ;


4 constant SUMV-CAP-INIT
variable SUMV-CAP-V   SUMV-CAP-INIT SUMV-CAP-V !
: SUMV-CAP ( -- n ) SUMV-CAP-V @ ;
create SUMV-A-BOOT   SUMV-CAP-INIT SUMV-REC * allot
PERSISTED-TABLE-BASE SUMV-A-P   SUMV-A-BOOT SUMV-A-P !
: SUMV-BASE ( -- ^n ) SUMV-A-P @ ;

variable SUMV-N   0 SUMV-N !

: SUMV-GROW ( n -- ) {: need:n :}
   need SUMV-CAP-V @ 2 * max {: nc:n :}
   SUMV-A-P  SUMV-CAP-V @ SUMV-REC *  nc SUMV-REC *  GROW
   nc SUMV-CAP-V ! ;
: SUMV-ENSURE ( -- )
   SUMV-N @ SUMV-CAP-V @ < IF exit THEN
   SUMV-N @ 1 + SUMV-GROW ;
: SUMV-SCRUB ( n n -- ) {: lo:n hi:n :}   \ zero the variant records [lo,hi); see PF-SCRUB
   SUMV-BASE  lo SUMV-REC CELL / *  hi SUMV-REC CELL / *  ARENA-CELLS-ZERO ;
: SUMV-REC@ ( n -- ^n ) {: id:n :}
   id SUMV-REC * SUMV-BASE + ;

: SUMV-FAM@ ( n -- n ) SUMV-REC@ SV.FAM @ ;
: SUMV-NAME$ ( n -- str ) {: id:n :}
   id SUMV-REC@ {: r:^ :}  r SV.NAME-OFF @ r SV.NAME-U @ TF-OFF$ ;
: SUMV-TAG@ ( n -- n ) SUMV-REC@ SV.TAG @ ;
: SUMV-SCH-START@ ( n -- n ) SUMV-REC@ SV.SCH-START @ ;
: SUMV-SCH-COUNT@ ( n -- n ) SUMV-REC@ SV.SCH-COUNT @ ;

: SUMV-RAW-PAYCELLS@ ( n -- n ) SUMV-REC@ SV.PAYCELLS @ ;

: SUMV-N@ ( -- n ) SUMV-N @ ;

\ generated-constructor metadata. A PUBLIC family stores its derived
\ constructor package name (interned offset+len) in every variant; a private
\ family's stays zero. The name of each variant's generated word, public or
\ private, lands in SV.CTOR-NAME. All three cells are integers / interned
\ offsets, so the existing SUMV snapshot bake persists them verbatim.
: SUMV-CTOR-PKG$ ( n -- str ) {: id:n :}
   id SUMV-REC@ {: r:^ :}  r SV.CTOR-PKG-OFF @ r SV.CTOR-PKG-U @ TF-OFF$ ;

\ --- variant indexes (VNX, CPX). SUMV-FIND wants one tail in one family and the
\ qualified constructor recognizer one tail under one constructor package;
\ generating an ENUM's constructors asks each once per variant, so a store walk
\ makes the declaration quadratic in its variants. VNX chains records by the hash
\ of their family and folded tail: the family is in the key because every
\ structure has the tails `make` and `unmake`, which by the tail alone put a
\ record per structure in one bucket. CPX chains the records that have a constructor
\ package by the hash of the folded package and folded tail. The exact
\ comparisons still reject a non-canonical spelling, and every
\ case-insensitive match sits in one bucket. Records join VNX in id order in
\ SUMV-ADD and CPX in id order as SUMV-CTOR-PKG! records their packages, and
\ TFAM-REWIND retires them newest first, so a retired record is always its
\ buckets' head. Buckets and links are process-local: a capture drops them and
\ a capacity change rebuilds them. A store that moved outside those seams is
\ rebuilt by the next lookup.

8 constant VNX-SLOTS-INIT               \ power of two; grown to keep load <= 1/2
variable VNX-SLOTS-V   VNX-SLOTS-INIT VNX-SLOTS-V !
: VNX-SLOTS ( -- n ) VNX-SLOTS-V @ ;
create VNX-B-BOOT   VNX-SLOTS-INIT cells allot
PERSISTED-TABLE-BASE VNX-B-P   VNX-B-BOOT VNX-B-P !
create VNX-L-BOOT   SUMV-CAP-INIT cells allot
PERSISTED-TABLE-BASE VNX-L-P   VNX-L-BOOT VNX-L-P !
create CPX-B-BOOT   VNX-SLOTS-INIT cells allot
PERSISTED-TABLE-BASE CPX-B-P   CPX-B-BOOT CPX-B-P !
create CPX-L-BOOT   SUMV-CAP-INIT cells allot
PERSISTED-TABLE-BASE CPX-L-P   CPX-L-BOOT CPX-L-P !
variable VNX-LCAP   SUMV-CAP-INIT VNX-LCAP !   \ records each link array holds
variable VNX-READY   0 VNX-READY !

variable VNX-HI      0 VNX-HI !      \ SUMV-N the chains cover

variable VNX-CAP     0 VNX-CAP !     \ SUMV-CAP the buckets were sized for
variable VNX-CUR              \ private bucket-walk cursor

: VNX-BKT ( n -- ^n ) {: slot:n :}   \ bucket head: record id + 1, 0 = empty
   slot cells VNX-B-P @ + ;
: VNX-LINK ( n -- ^n ) {: id:n :}    \ next record id + 1 in the record's bucket
   id cells VNX-L-P @ + ;
: CPX-BKT ( n -- ^n ) {: slot:n :}
   slot cells CPX-B-P @ + ;
: CPX-LINK ( n -- ^n ) {: id:n :}
   id cells CPX-L-P @ + ;

: VNX-FOLD ( n str -- n ) {: h:n s:str :}   \ folded bytes into h
   h 0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ STR:ASCII-LOWER rot FNV:STEP swap
      1 +
   REPEAT drop ;

: VNX-HASH ( n str -- n ) {: fam:n s:str :}   \ family, tail
   FNV:BASIS fam FNV:STEP  s VNX-FOLD
   VNX-SLOTS 1 - and ;

: CPX-HASH ( str str -- n ) {: ps:str ts:str :}   \ package, tail
   FNV:BASIS ps VNX-FOLD  ts VNX-FOLD
   VNX-SLOTS 1 - and ;

: VNX-ID-BKT ( n -- ^n ) {: id:n :}
   id SUMV-FAM@ id SUMV-NAME$ VNX-HASH VNX-BKT ;
: CPX-ID-BKT ( n -- ^n ) {: id:n :}
   id SUMV-CTOR-PKG$ id SUMV-NAME$ CPX-HASH CPX-BKT ;
: CPX-CHAINED? ( n -- bool )   \ has a package, so a CPX chain holds it
   SUMV-REC@ SV.CTOR-PKG-U @ 0 <> ;

: CHAIN-PUSH ( n ^n ^n -- ) {: id:n b:^ l:^ :}   \ l: id's link
   b @ l !   id 1 + b ! ;
: CHAIN-POP ( ^n ^n -- ) {: b:^ l:^ :}
   l @ b ! ;

: VNX-PUSH ( n -- ) {: id:n :}
   id  id VNX-ID-BKT  id VNX-LINK  CHAIN-PUSH ;
: CPX-PUSH ( n -- ) {: id:n :}
   id  id CPX-ID-BKT  id CPX-LINK  CHAIN-PUSH ;

: VNX-JOIN ( n -- ) {: id:n :}   \ chain a record in both indexes
   id VNX-PUSH
   id CPX-CHAINED? IF id CPX-PUSH THEN ;
: VNX-LEAVE ( n -- ) {: id:n :}   \ unchain a record from both
   id CPX-CHAINED? IF  id CPX-ID-BKT  id CPX-LINK  CHAIN-POP THEN
   id VNX-ID-BKT  id VNX-LINK  CHAIN-POP ;

\ The links follow the variant store's capacity and the buckets keep the load
\ factor at or below one half. Both only ever grow: SUMV-CAP never shrinks.
: VNX-RESIZE ( -- )
   SUMV-CAP VNX-CAP !
   SUMV-CAP VNX-LCAP @ > IF
      VNX-L-P  VNX-LCAP @ cells  SUMV-CAP cells  GROW
      CPX-L-P  VNX-LCAP @ cells  SUMV-CAP cells  GROW
      SUMV-CAP VNX-LCAP !
   THEN
   VNX-SLOTS-INIT BEGIN dup SUMV-CAP 2 * < WHILE 2 * REPEAT {: need:n :}
   need VNX-SLOTS <= IF EXIT THEN
   VNX-B-P  VNX-SLOTS cells  need cells  GROW
   CPX-B-P  VNX-SLOTS cells  need cells  GROW
   need VNX-SLOTS-V ! ;

: VNX-BUILD ( -- )
   VNX-RESIZE
   VNX-B-P @ 0 VNX-SLOTS ARENA-CELLS-ZERO
   CPX-B-P @ 0 VNX-SLOTS ARENA-CELLS-ZERO
   0 BEGIN dup SUMV-N @ < WHILE dup VNX-JOIN 1 + REPEAT drop
   SUMV-N @ VNX-HI !
   -1 VNX-READY ! ;

\ Three cell reads on every lookup: built, covering exactly the live records, and
\ sized for the store's current capacity.
: VNX-ENSURE ( -- )
   VNX-READY @ 0=
   SUMV-N @ VNX-HI @ <> or
   VNX-CAP @ SUMV-CAP <> or IF VNX-BUILD THEN ;

\ Pops records [newn, SUMV-N) before SUMV-N rewinds to newn, newest first, so each
\ popped record is at its buckets' head.
: VNX-RETIRE ( n -- ) {: newn:n :}
   VNX-READY @ 0= IF EXIT THEN
   SUMV-N @ 1 -
   BEGIN dup newn >= WHILE dup VNX-LEAVE 1 - REPEAT drop
   newn VNX-HI ! ;

: SUMV-CTOR-PKG! ( n n n -- ) {: id:n off:n u:n :}
   VNX-ENSURE
   off id SUMV-REC@ SV.CTOR-PKG-OFF !   u id SUMV-REC@ SV.CTOR-PKG-U !
   u 0 <> IF id CPX-PUSH THEN ;

\ Generated-constructor protection: a split name's head matches the recorded
\ SV.CTOR-PKG spelling of the package it resolves to here, case-insensitively,
\ so neither a folded alias nor a part's own name can reopen a constructor
\ package, extend it with a new tail, or undefine a generated word. Installed
\ into the checker's CTOR-*-XT friend cells at the end of this file.

variable TF-CW-COL          \ first-colon split position
PTR-VARIABLE TF-CW-HEAD-A   variable TF-CW-HEAD-U   \ the split head, resolved
: TF-CW-HEAD$ ( -- str ) TF-CW-HEAD-A @ TF-CW-HEAD-U @ >str ;
: SUMV-CTOR-PKG-MATCH? ( str n -- bool ) {: s:str id:n :}
   id SUMV-REC@ SV.CTOR-PKG-U @ 0= IF RES-FALSE EXIT THEN
   id SUMV-CTOR-PKG$ s STR:=CI ;

: TFAM-OWNER ( n -- str str bool ) {: fam:n :}
   fam TFAM-PKG$ fam TFAM-NAME$ RES-TRUE ;

\ The package and name of the family whose constructor package s is: a
\ recorded ctor package, or a part `TOP:X` where X is one of a family of TOP.
: TFAM-CTOR-OWNER ( str -- str str bool ) {: s:str :}
   s CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 1 =  ci 0 >  and {: part:bool :}
   SUMV-N @ 0 ?do
      s i SUMV-CTOR-PKG-MATCH? IF i SUMV-FAM@ TFAM-OWNER unloop EXIT THEN
      part IF
         s STR:DATA ci + 1 +  s STR:LEN ci - 1 - >str  i SUMV-CTOR-PKG-MATCH? IF
            s STR:DATA ci >str  i SUMV-FAM@ TFAM-PKG$ STR:=CI IF
               i SUMV-FAM@ TFAM-OWNER unloop EXIT
            THEN
         THEN
      THEN
   loop s STR:DATA 0 >str s STR:DATA 0 >str RES-FALSE ;

: TFAM-CTOR-PKG? ( str -- bool )
   TFAM-CTOR-OWNER {: p:str n:str owned:bool :} owned ;

EXPORT CHECKER-RESOLVE:CK-REC-NAME$
EXPORT CHECKER-RESOLVE:HEAD-RECORD

\ The package a qualifier's head names here, as a word's qualifier does: the
\ open package's part first, then a top-level package; a head no record holds
\ stays as given.
: TFQ-HEAD$ ( str -- str ) {: s:str :}
   s HEAD-RECORD MATCH nullable
      none OF s ENDOF
      some OF CK-REC-NAME$ ENDOF
   ;MATCH ;

: TF-CW-SPLIT? ( str -- bool ) {: s:str :}   \ first non-edge ':' -> TF-CW-COL
   -1 TF-CW-COL !
   s STR:LEN 0 ?do
      s STR:DATA i + c@ 58 = IF i TF-CW-COL ! leave THEN
   loop
   TF-CW-COL @ 0 > TF-CW-COL @ s STR:LEN 1 - < and
   dup IF
      s STR:DATA TF-CW-COL @ >str TFQ-HEAD$
      dup STR:LEN TF-CW-HEAD-U ! STR:DATA TF-CW-HEAD-A !
   THEN ;
: TFAM-CTOR-WORD-AT? ( str n -- bool ) {: s:str id:n :}   \ split name = ctor id?
   TF-CW-HEAD$ id SUMV-CTOR-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   s STR:DATA TF-CW-COL @ + 1 +  s STR:LEN TF-CW-COL @ - 1 - >str  id SUMV-NAME$ STR:=CI ;

: TF-CW-TAIL$ ( str -- str ) {: s:str :}   \ name tail after the split colon
   s STR:DATA TF-CW-COL @ + 1 +  s STR:LEN TF-CW-COL @ - 1 - >str ;

: TFAM-DERIVED-TAIL? ( str -- bool ) {: s:str :}   \ a fixed generator-owned derived tail?
   s s" eq" STR:=CI IF RES-TRUE EXIT THEN
   s s" hash" STR:=CI IF RES-TRUE EXIT THEN
   s s" tag>" STR:=CI IF RES-TRUE EXIT THEN
   s s" name$" STR:=CI IF RES-TRUE EXIT THEN
   s s" tag" STR:=CI ;

: TFAM-DERIVED-KIND-TAIL? ( str n -- bool ) {: s:str fam:n :}   \ derived tail the FAMILY generates
   s s" eq" STR:=CI IF fam TFAM-DERIVE-EQ? EXIT THEN
   s s" hash" STR:=CI IF fam TFAM-DERIVE-HASH? EXIT THEN
   s s" tag>" STR:=CI IF fam TFAM-DERIVE-TAG? EXIT THEN   \ enums only
   s s" name$" STR:=CI IF fam TFAM-DERIVE-NAME? EXIT THEN   \ enums only
   fam TFAM-PRODUCT? IF RES-FALSE EXIT THEN   \ products get no discriminant
   s s" tag" STR:=CI ;                  \ tag rides ANY derive on sum/enum

: TFAM-DERIVED-AT? ( str n -- bool ) {: s:str id:n :}   \ split name = id-family derived word?
   id SUMV-FAM@ TFAM-DERIVE-ANY? 0= IF RES-FALSE EXIT THEN
   TF-CW-HEAD$ id SUMV-CTOR-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   s TF-CW-TAIL$ id SUMV-FAM@ TFAM-DERIVED-KIND-TAIL? ;

\ The QUALIFIED half of the generated-word scan. Its private half, and the two
\ recognizers that join them, sit beside TF-CTOR-PRIV$ below: a recognizer must
\ read the spelling from the derivation that generates it, never restate it.
\ A constructor word's head and tail are its variant's package and tail, so
\ only the records in their CPX bucket can be one. A derived word is recognized
\ from its family, not a record, so only the derived tails still walk the store.
: TF-CTOR-QUAL-FIND ( str -- n bool ) {: s:str :}   \ family, found
   s TF-CW-TAIL$ {: t:str :}
   VNX-ENSURE
   TF-CW-HEAD$ t CPX-HASH CPX-BKT @ VNX-CUR !
   BEGIN VNX-CUR @ 0 <> WHILE
      VNX-CUR @ 1 - {: id:n :}
      s id TFAM-CTOR-WORD-AT? IF id SUMV-FAM@ RES-TRUE EXIT THEN
      id CPX-LINK @ VNX-CUR !
   REPEAT
   t TFAM-DERIVED-TAIL? 0= IF 0 RES-FALSE EXIT THEN
   SUMV-N @ 0 ?do
      s i TFAM-DERIVED-AT? IF i SUMV-FAM@ RES-TRUE unloop EXIT THEN
   loop 0 RES-FALSE ;

;package

package TFAM
private

: SUMV-MATCH? ( n str n -- bool ) {: fam:n ns:str id:n :}
   id SUMV-FAM@ fam = 0= IF RES-FALSE EXIT THEN
   id SUMV-NAME$ ns STR:= ;

\ The lowest matching record: a chain runs newest first, so the last match it meets
\ is the lowest.
: SUMV-FIND ( n str -- n bool ) {: fam:n ns:str :}
   VNX-ENSURE
   -1
   fam ns VNX-HASH VNX-BKT @ VNX-CUR !
   BEGIN VNX-CUR @ 0 <> WHILE
      VNX-CUR @ 1 - {: id:n :}
      fam ns id SUMV-MATCH? IF drop id THEN
      id VNX-LINK @ VNX-CUR !
   REPEAT
   dup 0 < IF drop 0 RES-FALSE EXIT THEN
   RES-TRUE ;

: SUMV-ADD ( n str n n n n -- n )
   {: fam:n ns:str tag:n ss:n sc:n pc:n :}
   WRITE-WINDOW-CK
   ns TF-REQUIRE-CANON
   fam ns SUMV-FIND IF drop E-TFAM-DUP throw THEN drop   \ drop the id from FIND's (id-or-0 flag)
   SUMV-ENSURE
   VNX-ENSURE                             \ size the index before the slot is committed
   SUMV-N @ {: id:n :}
   ns TF-INTERN {: noff:n :}
   id 1 + SUMV-N !
   id SUMV-REC@ {: r:^ :}
   fam r SV.FAM !   noff r SV.NAME-OFF !   ns STR:LEN r SV.NAME-U !
   \ An empty schema range is start 0 count 0, as for TFAM-VAR-RANGE!.
   tag r SV.TAG !   sc 0= IF 0 ELSE ss THEN r SV.SCH-START !
   sc r SV.SCH-COUNT !   pc r SV.PAYCELLS !
   0 r SV.CTOR-NAME !   0 r SV.CTOR-PKG-OFF !   0 r SV.CTOR-PKG-U !
   id VNX-PUSH   SUMV-N @ VNX-HI !
   TFM-EPOCH+
   id ;

TABLE-BASE TF-CTOR-P             \ the derived name, grown on demand
SCRATCH-VARIABLE TF-CTOR-CAP     \ TF-CTOR-P's room, in cells
variable TF-CTOR-U               \ derived-name length
: TF-CTOR-BUF ( -- ^u8 ) TF-CTOR-P @ ;

: TF-UPPER-C ( u8 -- u8 ) {: c:u8 :} c TF-LOWER? IF c 32 - >U8 EXIT THEN c ;   \ a-z -> A-Z

: TF-CTOR-C, ( u8 -- )
   TF-CTOR-P TF-CTOR-CAP  TF-CTOR-U @ CELL / 1 +  1 ARENA-ENTRIES-ENSURE
   TF-CTOR-BUF TF-CTOR-U @ + c!
   TF-CTOR-U @ 1 + TF-CTOR-U ! ;
: TF-CTOR-TAIL ( str -- ) {: s:str :}      \ raw uppercased private tail
   0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@ TF-UPPER-C TF-CTOR-C,
      i 1 +
   REPEAT drop ;

\ Two spellings, on purpose:
\   public   PKG-FAMILY:MEMBER  in the reserved constructor namespace,
\                               escaped.
\   private  FAMILY-MEMBER      in the declaring package's private wordlist:
\                               uppercased family tail, '-', uppercased member.
\ The private form needs no package segment or escaping: every use is inside the
\ declaring package. It is not injective across packages and need not be: a
\ collision with an existing private word, or between two families of one
\ package, dies "generated declaration already defined".
\ A qualified private spelling is impossible: the engine routes a qualified
\ definition name to the namespace's PUBLIC wid, and the
\ checker records any single-non-edge-colon name as that package's public
\ symbol before it consults the open package (checker.f CHECKER-RECORD-SYM).
: TF-CTOR-PRIV$ ( str str -- str )
   {: ts:str ms:str :}
   0 TF-CTOR-U !
   ts TF-CTOR-TAIL
   45 TF-CTOR-C,
   ms TF-CTOR-TAIL
   TF-CTOR-BUF TF-CTOR-U @ >str ;

\ A private family's generated words are its records' private spellings, a
\ product's make and unmake records included, and its derived words: the
\ family's private prefix and a tail TFAM-DERIVED-KIND-TAIL? accepts, the
\ qualified half's rule. A name no record or derived tail spells is the package's
\ own word: beside a private `SUMTYPE colour`, `undefine COLOUR-MAKE` succeeds.
: TF-PRIV-NAME? ( str n -- bool ) {: s:str fam:n :}   \ = a record of THIS family?
   fam TFAM-VAR-START@ {: vstart:n :}
   fam TFAM-VAR-COUNT@ 0 ?do
      s  fam TFAM-NAME$ vstart i + SUMV-NAME$ TF-CTOR-PRIV$  STR:=CI
         IF RES-TRUE unloop EXIT THEN
   loop RES-FALSE ;

: TF-PRIV-DERIVED? ( str n -- bool ) {: s:str fam:n :}
   fam TFAM-DERIVE-ANY? 0= IF RES-FALSE EXIT THEN
   fam TFAM-NAME$ s STR:DATA 0 >str TF-CTOR-PRIV$ {: p:str :}   \ FAMILY-
   s STR:LEN p STR:LEN <= IF RES-FALSE EXIT THEN
   s STR:DATA p STR:LEN >str p STR:=CI 0= IF RES-FALSE EXIT THEN
   s STR:DATA p STR:LEN +  s STR:LEN p STR:LEN - >str  fam TFAM-DERIVED-KIND-TAIL? ;

\ A private or OPAQUE family's generated words resolve only while its package
\ is open; outside it the name belongs to whoever spells it.
: TF-CTOR-PRIV-FAM? ( str n -- bool ) {: s:str fam:n :}
   fam TFAM-GEN-PUBLIC? IF RES-FALSE EXIT THEN
   fam TFAM-VAR-COUNT@ 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE$ fam TFAM-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   s fam TF-PRIV-NAME? IF RES-TRUE EXIT THEN
   s fam TF-PRIV-DERIVED? ;

: TF-CTOR-PRIV-FIND ( str -- n bool ) {: s:str :}   \ family, found
   TFAM-N @ 0 ?do
      s i TF-CTOR-PRIV-FAM? IF i RES-TRUE unloop EXIT THEN
   loop 0 RES-FALSE ;

\ `DERIVE addr` and `init` members are recognized from the field registry,
\ declared further down, so the scan is an xt bound there.
defer TFAM-ADDR-FIND-XT ( str -- n bool )

: TF-GEN-FIND ( str -- n bool ) {: s:str :}
   s TF-CW-SPLIT? IF
      s TF-CTOR-QUAL-FIND IF RES-TRUE EXIT THEN
   ELSE
      s TF-CTOR-PRIV-FIND IF RES-TRUE EXIT THEN
   THEN
   drop  s TFAM-ADDR-FIND-XT ;

: TFAM-CTOR-WORD? ( str -- bool )   \ exact generated word?
   TF-GEN-FIND nip ;

\ The type whose generated word a definition of s here would repeat, and true;
\ a bare spelling repeats one only in the package's private section.
: TFAM-GENERATOR ( str -- str bool ) {: s:str :}
   s TF-GEN-FIND {: fam:n hit:bool :}
   hit 0= IF s" " RES-FALSE EXIT THEN
   s TF-CW-SPLIT? 0= IF
      CHECKER-AUTH-PACKAGE-MODE@ CHECKER-PACKAGE-PRIVATE <> IF
         s" " RES-FALSE EXIT
      THEN
   THEN
   fam TFAM-NAME$ RES-TRUE ;
;package

package TFAM
private

\ A private family reserves no namespace, so it has no package for a stray tail
\ to extend and this stays the qualified rule alone.
\ The generated-word test runs first: it answers every generated definition
\ from the tail index, while the package test walks the variant store and is
\ needed only for a name the generator does not own.
: TFAM-CTOR-EXTEND? ( str -- bool ) {: s:str :}   \ new tail in a ctor package?
   s TF-CW-SPLIT? 0= IF RES-FALSE EXIT THEN
   TF-CW-HEAD$ {: h:str :}
   s TFAM-CTOR-WORD? IF RES-FALSE EXIT THEN
   h TFAM-CTOR-PKG? ;

\ shared fields, keyed by (family-id, optional-variant-id, field tail).
\ PF-N includes the open declaration's provisional records; PF-COMMIT-N is the
\ reflection high-water. PF-ADD returns no record id, so an id becomes observable
\ only after PF-COMMIT.
-1 constant PF-NO-VARIANT
\ A buffer field (STRUCTURE `BUFFER name N`) holds N bytes inline from a whole-cell
\ slot: its schema is the element, u8, and its cells, ceil(N / CELL), its width.
1 constant PF-FLAG-BUFFER

0 cells constant PF.FAM-OFF
1 cells constant PF.VAR-OFF
2 cells constant PF.NAME-OFF-AT
3 cells constant PF.NAME-U-OFF
4 cells constant PF.SCH-OFF
5 cells constant PF.SLOT-OFF
6 cells constant PF.CELLS-OFF
7 cells constant PF.BYTE-OFF-AT
8 cells constant PF.BYTES-OFF
9 cells constant PF.ALIGN-OFF
10 cells constant PF.FLAGS-OFF
\ PF.ACCESSOR-NAME: the name of the field's generated accessor (GEN-NAME!), 0
\ when it has none.
11 cells constant PF.ACCESSOR-NAME-OFF

12 cells constant PF-REC
: PF.FAM ( ^a -- ^a ) PF.FAM-OFF + ;
: PF.VAR ( ^a -- ^a ) PF.VAR-OFF + ;
: PF.NAME-OFF ( ^a -- ^a ) PF.NAME-OFF-AT + ;
: PF.NAME-U ( ^a -- ^a ) PF.NAME-U-OFF + ;
: PF.SCH ( ^a -- ^a ) PF.SCH-OFF + ;
: PF.SLOT ( ^a -- ^a ) PF.SLOT-OFF + ;
: PF.CELLS ( ^a -- ^a ) PF.CELLS-OFF + ;
: PF.BYTE-OFF ( ^a -- ^a ) PF.BYTE-OFF-AT + ;
: PF.BYTES ( ^a -- ^a ) PF.BYTES-OFF + ;
: PF.ALIGN ( ^a -- ^a ) PF.ALIGN-OFF + ;
: PF.FLAGS ( ^a -- ^a ) PF.FLAGS-OFF + ;

: PF.ACCESSOR-NAME ( ^a -- ^a ) PF.ACCESSOR-NAME-OFF + ;

16 constant PF-CAP-INIT            \ holds the built-ins' fields (TF-CAP-INIT)
variable PF-CAP-V   PF-CAP-INIT PF-CAP-V !

: PF-CAP ( -- n ) PF-CAP-V @ ;

create PF-A-BOOT   PF-CAP-INIT PF-REC * allot
PERSISTED-TABLE-BASE PF-A-P   PF-A-BOOT PF-A-P !

: PF-BASE ( -- ^n ) PF-A-P @ ;

variable PF-N   0 PF-N !
variable PF-COMMIT-N   0 PF-COMMIT-N !

PF-REC CELL / constant PF-REC-CELLS   \ product-field record stride, in cells

\ Zeroes the product-field records [lo,hi): records hold only scalar ids and
\ offsets, so a zeroed record is the canonical absent record and retired records leave no
\ bytes in reflection or snapshot/fixpoint identity.

: PF-SCRUB ( n n -- ) {: lo:n hi:n :}
   hi lo <= IF EXIT THEN
   PF-BASE  lo PF-REC-CELLS *  hi PF-REC-CELLS *  ARENA-CELLS-ZERO ;

: PF-GROW ( n -- ) {: need:n :}
   need PF-CAP-V @ 2 * max {: nc:n :}
   PF-A-P  PF-CAP-V @ PF-REC *  nc PF-REC *  GROW
   nc PF-CAP-V ! ;

: PF-ENSURE ( -- )
   PF-N @ PF-CAP-V @ < IF exit THEN
   PF-N @ 1 + PF-GROW ;

: PF-REC@ ( n -- ^n ) {: id:n :}
   id PF-REC * PF-BASE + ;

: PF-FAM@ ( n -- n ) PF-REC@ PF.FAM @ ;
: PF-VAR@ ( n -- n ) PF-REC@ PF.VAR @ ;
: PF-NAME$ ( n -- str ) {: id:n :}
   id PF-REC@ {: r:^ :}  r PF.NAME-OFF @ r PF.NAME-U @ TF-OFF$ ;
: PF-SCH@ ( n -- n ) PF-REC@ PF.SCH @ ;

: PF-SLOT@ ( n -- n ) PF-REC@ PF.SLOT @ ;
: PF-CELLS@ ( n -- n ) PF-REC@ PF.CELLS @ ;
: PF-BYTE-OFF@ ( n -- n ) PF-REC@ PF.BYTE-OFF @ ;
: PF-BYTES@ ( n -- n ) PF-REC@ PF.BYTES @ ;
: PF-ALIGN@ ( n -- n ) PF-REC@ PF.ALIGN @ ;
: PF-FLAGS@ ( n -- n ) PF-REC@ PF.FLAGS @ ;

: PF-N@ ( -- n ) PF-COMMIT-N @ ;

\ --- field owner index (FVX). Every question about one owner's fields (is this
\ name taken, does this layout overlap, what is this variant's payload) wants
\ the records of one (family, variant) pair; an ENUM asks once per field or
\ variant, so a store walk is quadratic. Records chain by the hash of their owner;
\ a bucket can hold other owners' records, so a reader keeps only its owner's.
\ Chains run newest first. VNX's discipline: PF-ADD pushes each record in id order,
\ PF-REWIND pops retired records newest first while their owner cells are intact.
\ Buckets and links are process-local: a capture drops them, and a capacity
\ change or a store moved outside those seams rebuilds them.

32 constant FVX-SLOTS-INIT              \ power of two; grown to keep load <= 1/2
variable FVX-SLOTS-V   FVX-SLOTS-INIT FVX-SLOTS-V !
: FVX-SLOTS ( -- n ) FVX-SLOTS-V @ ;
create FVX-B-BOOT   FVX-SLOTS-INIT cells allot
PERSISTED-TABLE-BASE FVX-B-P   FVX-B-BOOT FVX-B-P !
create FVX-L-BOOT   PF-CAP-INIT cells allot
PERSISTED-TABLE-BASE FVX-L-P   FVX-L-BOOT FVX-L-P !
variable FVX-LCAP   PF-CAP-INIT FVX-LCAP !   \ records the link array holds
variable FVX-READY   0 FVX-READY !
variable FVX-HI      0 FVX-HI !      \ PF-N the chains cover
variable FVX-CAP     0 FVX-CAP !     \ PF-CAP the buckets were sized for

: FVX-BKT ( n -- ^n ) {: slot:n :}   \ bucket head: record id + 1, 0 = empty
   slot cells FVX-B-P @ + ;
: FVX-LINK ( n -- ^n ) {: id:n :}    \ next record id + 1 in the record's bucket
   id cells FVX-L-P @ + ;

: FVX-HASH ( n n -- n ) {: fam:n var:n :}
   FNV:BASIS fam FNV:STEP var FNV:STEP
   FVX-SLOTS 1 - and ;

: PF-OWNER? ( n n ^n -- bool ) {: fam:n var:n r:^ :}
   r PF.FAM @ fam = r PF.VAR @ var = and ;

: FVX-ID-BKT ( n -- ^n ) {: id:n :}
   id PF-REC@ {: r:^ :}
   r PF.FAM @ r PF.VAR @ FVX-HASH FVX-BKT ;

: FVX-PUSH ( n -- ) {: id:n :}
   id FVX-ID-BKT {: b:^ :}
   b @ id FVX-LINK !
   id 1 + b ! ;

: FVX-POP ( n -- ) {: id:n :}
   id FVX-ID-BKT {: b:^ :}
   id FVX-LINK @ b ! ;

\ The links follow the field store's capacity and the buckets keep the load
\ factor at or below one half. Both only ever grow: PF-CAP never shrinks.
: FVX-RESIZE ( -- )
   PF-CAP FVX-CAP !
   PF-CAP FVX-LCAP @ > IF
      FVX-L-P  FVX-LCAP @ cells  PF-CAP cells  GROW
      PF-CAP FVX-LCAP !
   THEN
   FVX-SLOTS-INIT BEGIN dup PF-CAP 2 * < WHILE 2 * REPEAT {: need:n :}
   need FVX-SLOTS <= IF EXIT THEN
   FVX-B-P  FVX-SLOTS cells  need cells  GROW
   need FVX-SLOTS-V ! ;

: FVX-BUILD ( -- )
   FVX-RESIZE
   FVX-B-P @ 0 FVX-SLOTS ARENA-CELLS-ZERO
   0 BEGIN dup PF-N @ < WHILE dup FVX-PUSH 1 + REPEAT drop
   PF-N @ FVX-HI !
   -1 FVX-READY ! ;

\ Three cell reads on every lookup: built, covering exactly the live records, and
\ sized for the store's current capacity.
: FVX-ENSURE ( -- )
   FVX-READY @ 0=
   PF-N @ FVX-HI @ <> or
   FVX-CAP @ PF-CAP <> or IF FVX-BUILD THEN ;

\ Pops records [newn, PF-N) before PF-N rewinds to newn, newest first. Chains that
\ no longer cover exactly the live records are dropped for a rebuild instead.
\ Scopes and loads restore last saved first, so newn never lies above PF-N.
: FVX-RETIRE ( n -- ) {: newn:n :}
   FVX-READY @ 0= IF EXIT THEN
   FVX-HI @ PF-N @ <> IF 0 FVX-READY ! EXIT THEN
   PF-N @ 1 -
   BEGIN dup newn >= WHILE dup FVX-POP 1 - REPEAT drop
   newn FVX-HI ! ;

\ One owner's records, newest first: FVX-FIRST answers the cursor of its bucket's
\ newest record and FVX-NEXT the cursor after a cursor's record, each a record id + 1
\ with 0 for the end. The cursor lives on the stack, so a reader may recurse
\ into another owner's walk.
: FVX-FIRST ( n n -- n ) {: fam:n var:n :}
   FVX-ENSURE
   fam var FVX-HASH FVX-BKT @ ;
: FVX-NEXT ( n -- n ) 1 - FVX-LINK @ ;

\ PF-LINK ( n -- ) : chain record id, which PF-ADD has written and is about to
\ publish as PF-N's next value.
: PF-LINK ( n -- ) {: id:n :}
   FVX-ENSURE                             \ covers [0, id) and fits the capacity
   id FVX-PUSH
   id 1 + FVX-HI ! ;

\ THE field store rewind: every restore puts the records back to a saved mark
\ through here.
\ The index pops the retired records before the scrub clears the owner cells it
\ finds their buckets by.
: PF-REWIND ( n n -- ) {: pfn:n commitn:n :}
   pfn FVX-RETIRE
   pfn PF-N @ <>  commitn PF-COMMIT-N @ <> or IF TFM-EPOCH+ THEN
   pfn PF-N @ PF-SCRUB                    \ scrub the records this rewind retires
   pfn PF-N !
   commitn PF-COMMIT-N ! ;

\ --- generated-word names (GNX). A family's AT, a field's accessor and a
\ variant's constructor are named in their record as the type entry spells
\ them: the cell holds 1 + the TF-STR offset of the visibility byte, folded
\ package, a blank, folded tail and a blank, 0 for none; a name holds no blank.
\ A generated word is its record's id * 4 + its kind.
\ GNX answers a name's generated word. Its entries, a generated word each, run
\ in the order their names were interned, which is TF-STR's, so a pool rewind
\ retires the newest entries. An entry's name is its record's cell, which only
\ GEN-NAME! sets, always with a new entry: so the newest entry of a live record
\ with a name is that name's, and an entry whose record has none answers
\ nothing. Its slots, 32 bits holding an entry + 1 or 0, probe linearly at a
\ power of two of at least twice the entries' room; removing the newest entry
\ is exact, as no entry probed past its slot. A build swaps the entries as a
\ store; the slots are rebuilt from them.

1 constant GEN-AT
2 constant GEN-FIELD
3 constant GEN-VARIANT

16 constant GNX-CAP-INIT                \ entries
variable GNX-CAP-V   GNX-CAP-INIT GNX-CAP-V !
create GNX-E-BOOT   GNX-CAP-INIT cells allot
PERSISTED-TABLE-BASE GNX-E-P   GNX-E-BOOT GNX-E-P !
variable GNX-N   0 GNX-N !
variable GNX-SLOTS-V   GNX-CAP-INIT 2 * GNX-SLOTS-V !
4 constant GNX-SLOT-BYTES
create GNX-B-BOOT   GNX-CAP-INIT 2 * GNX-SLOT-BYTES * allot
PERSISTED-TABLE-BASE GNX-B-P   GNX-B-BOOT GNX-B-P !
variable GNX-READY   0 GNX-READY !

: GNX-ENTRY ( n -- ^n ) cells GNX-E-P @ + ;
: GNX-GEN@ ( n -- n ) GNX-ENTRY @ ;
: GNX-SLOT ( n -- ^u32 ) GNX-SLOT-BYTES * GNX-B-P @ + ;

: GEN-ID ( n -- n ) 2 rshift ;
: GEN-KIND ( n -- n ) 3 and ;

: GEN-CELL ( n -- ^n ) {: gw:n :}   \ the record cell that names generated word gw
   gw GEN-ID {: id:n :}
   gw GEN-KIND GEN-AT = IF id TF-REC@ TF.AT-NAME EXIT THEN
   gw GEN-KIND GEN-FIELD = IF id PF-REC@ PF.ACCESSOR-NAME EXIT THEN
   id SUMV-REC@ SV.CTOR-NAME ;

: GEN-LIVE? ( n -- bool ) {: gw:n :}
   gw GEN-ID {: id:n :}
   gw GEN-KIND GEN-AT = IF id TFAM-N @ < EXIT THEN
   gw GEN-KIND GEN-FIELD = IF id PF-N @ < EXIT THEN
   id SUMV-N @ < ;

\ Entry e's name cell: its record's, 0 when the record is gone.
: GNX-NAME@ ( n -- n ) {: e:n :}
   e GNX-GEN@ {: gw:n :}
   gw GEN-LIVE? 0= IF 0 EXIT THEN
   gw GEN-CELL @ ;

: GEN-SPAN ( ^u8 -- n ) {: a:^ :}   \ the bytes before the next blank
   0 BEGIN a over + c@ 32 <> WHILE 1 + REPEAT ;

\ Name cell v's package, visibility and tail.
: GEN-NAME$ ( n -- str n str ) {: v:n :}
   TF-STR v + 1 - {: a:^ :}
   a 1 + {: p:^ :}
   p GEN-SPAN {: pu:n :}
   p pu + 1 + {: t:^ :}
   p pu >str  a c@  t t GEN-SPAN >str ;

: GEN-COPY ( str ^u8 -- ) {: s:str d:^ :}   \ s folded at d
   s STR:LEN 0 ?do s STR:DATA i + c@ STR:ASCII-LOWER >U8 d i + c! loop ;

\ Interns a name and answers its name cell.
: GEN-STORE ( str n str -- n ) {: p:str vis:n t:str :}
   p STR:LEN t STR:LEN + 3 + {: u:n :}
   u TF-STR-ENSURE                        \ grow first, then cache a stable base
   TF-STR-U @ {: off:n :}
   TF-STR off + {: d:^ :}
   vis >U8 d c!
   p d 1 + GEN-COPY
   32 >U8 d p STR:LEN + 1 + c!
   t d p STR:LEN + 2 + GEN-COPY
   32 >U8 d u + 1 - c!
   off u + TF-STR-U !
   off 1 + ;

: GEN-MATCH? ( n str n str -- bool ) {: v:n p:str vis:n t:str :}
   v GEN-NAME$ {: sp:str svis:n st:str :}
   svis vis = 0= IF RES-FALSE EXIT THEN
   sp p STR:=CI 0= IF RES-FALSE EXIT THEN
   st t STR:=CI ;

: GNX-HASH ( str n str -- n ) {: p:str vis:n t:str :}
   FNV:BASIS p VNX-FOLD  vis FNV:STEP  t VNX-FOLD
   GNX-SLOTS-V @ 1 - and ;

: GNX-OTHER? ( n n -- bool ) {: s:n e:n :}   \ slot content s is a slot entry e may probe past
   s 0<>  s e 1 + <>  and ;

\ The slot that holds entry e, or the empty slot where it goes; e has a name.
: GNX-PROBE ( n -- ^u32 ) {: e:n :}
   e GNX-NAME@ GEN-NAME$ GNX-HASH
   BEGIN dup GNX-SLOT @ e GNX-OTHER? WHILE 1 + GNX-SLOTS-V @ 1 - and REPEAT
   GNX-SLOT ;

: GNX-SLOT+ ( n -- ) {: e:n :} e 1 + >U32 e GNX-PROBE ! ;

: GNX-BUILD ( -- )
   GNX-B-P @ 0 GNX-SLOTS-V @ GNX-SLOT-BYTES * CELL / ARENA-CELLS-ZERO
   GNX-N @ 0 ?do i GNX-NAME@ 0<> IF i GNX-SLOT+ THEN loop
   -1 GNX-READY ! ;

: GNX-ENSURE ( -- ) GNX-READY @ 0= IF GNX-BUILD THEN ;

: GNX-GROW ( -- )
   GNX-CAP-V @ 2 * {: nc:n :}
   GNX-E-P  GNX-CAP-V @ cells  nc cells  GROW
   GNX-B-P  GNX-SLOTS-V @ GNX-SLOT-BYTES *  nc 2 * GNX-SLOT-BYTES *  GROW
   nc GNX-CAP-V !   nc 2 * GNX-SLOTS-V !
   0 GNX-READY ! ;

: GNX-ADD ( n -- ) {: gw:n :}   \ gw's record cell already holds its name
   GNX-N @ GNX-CAP-V @ >= IF GNX-GROW THEN
   GNX-ENSURE
   GNX-N @ {: e:n :}
   gw e GNX-ENTRY !
   e 1 + GNX-N !
   e GNX-SLOT+ ;

\ Whether entry e's record is named p vis t. An older entry of a renamed record
\ may answer too: it is older than the entry of that name, so GEN-FIND's newest
\ is unchanged.
: GNX-NAMES? ( n str n str -- bool ) {: e:n p:str vis:n t:str :}
   e GNX-NAME@ {: v:n :}
   v 0= IF RES-FALSE EXIT THEN
   v p vis t GEN-MATCH? ;

\ The newest generated word named p vis t, 0 for none.
: GEN-FIND ( str n str -- n ) {: p:str vis:n t:str :}
   GNX-ENSURE
   -1  p vis t GNX-HASH
   BEGIN dup GNX-SLOT @ 0<> WHILE
      dup GNX-SLOT @ 1 - {: e:n :}
      e p vis t GNX-NAMES? IF swap e max swap THEN
      1 + GNX-SLOTS-V @ 1 - and
   REPEAT drop
   dup 0 < IF drop 0 EXIT THEN
   GNX-GEN@ ;

\ The HT-GEN plane memoises a symbol's generated word: 0 not asked, 1 none,
\ else the generated word + 2. An unbuilt symbol index holds no heads.
: GEN-CLEAR ( -- ) HIDX-VALID @ IF HT-GEN IDX-HEADS-CLEAR THEN ;

\ Names generated word gw p vis t: its record keeps the name, GNX finds it and
\ a live symbol of that name answers it. A record renamed clears every memo.
: GEN-NAME! ( str n str n -- ) {: p:str vis:n t:str gw:n :}
   gw GEN-CELL {: c:^ :}
   c @ 0<> IF
      c @ p vis t GEN-MATCH? IF EXIT THEN
      GEN-CLEAR
   THEN
   p vis t GEN-STORE {: v:n :}
   v c !
   gw GNX-ADD
   p vis t CHECKER-PKG-SYM? {: sym:n :}
   sym 0<> IF gw 2 + sym HT-GEN IDX-HEAD! THEN ;

: SYM-GEN ( n -- n ) {: sym:n :}   \ symbol -> generated word, 0 for none
   HIDX-ENSURE
   sym HT-GEN IDX-HEAD@ {: h:n :}
   h 1 > IF h 2 - EXIT THEN
   h 1 = IF 0 EXIT THEN
   sym CHECKER-SYM-IDENTITY {: p:str t:str vis:n :}
   p vis t GEN-FIND {: gw:n :}
   gw 0= IF 1 ELSE gw 2 + THEN sym HT-GEN IDX-HEAD!
   gw ;

: GEN-SYM! ( n n -- ) {: sym:n gw:n :}   \ names gw by symbol sym's identity
   sym CHECKER-SYM-IDENTITY {: p:str t:str vis:n :}
   p vis t gw GEN-NAME! ;

\ Whether the newest entry goes: its name lies at or above pool offset stru, or
\ its record has no name, so it answers nothing.
: GNX-RETIRES? ( n -- bool ) {: stru:n :}
   GNX-N @ 0= IF RES-FALSE EXIT THEN
   GNX-N @ 1 - GNX-NAME@ {: v:n :}
   v 0= IF RES-TRUE EXIT THEN
   v 1 - stru >= ;

\ Retires the entries whose names lie at or above pool offset stru, newest
\ first, before the pool rewinds; the record one names loses its name. A
\ nameless entry's slot cannot be hashed, so its retirement rebuilds the slots.
: GNX-RETIRE ( n -- ) {: stru:n :}
   GNX-N @ {: n0:n :}
   BEGIN stru GNX-RETIRES? WHILE
      GNX-N @ 1 - {: e:n :}
      e GNX-NAME@ 0<> IF
         GNX-READY @ IF 0 >U32 e GNX-PROBE ! THEN
         0 e GNX-GEN@ GEN-CELL !
      ELSE 0 GNX-READY ! THEN
      0 e GNX-ENTRY !
      e GNX-N !
   REPEAT
   GNX-N @ n0 <> IF GEN-CLEAR THEN ;

: SUMV-CTOR-SYM! ( n n -- ) {: vid:n sym:n :}
   sym 0= IF EXIT THEN
   sym  vid 4 * GEN-VARIANT +  GEN-SYM! ;

\ Variant vid's constructor symbol, interned from its name; 0 for none.
: SUMV-CTOR-SYM@ ( n -- n ) {: vid:n :}
   vid SUMV-REC@ SV.CTOR-NAME @ {: v:n :}
   v 0= IF 0 EXIT THEN
   v GEN-NAME$ CHECKER-PKG-SYM ;

\ --- family facts memo (TFM). A checked use of a family's type asks
\ TFAM-CONCRETE-LINEAR?, which walks every variant, and certifying one
\ generated constructor asks several times, so without the memo an ENUM's
\ constructors are quadratic in its variants.
\ Each answer is memoized per family under TFM-EPOCH: a cell stamped with the
\ current epoch holds the answer a walk would give. A rejection is a throw and is
\ never memoized. Process-local, like VNX.

0 constant TFM-LINEAR
1 constant TFM-STORE   \ the slots held beneath storage
2 constant TFM-NEG     \ the slots reached through an odd number of quotation inputs, exact only outside TFM-STORE
3 constant TFM-POS     \ the slots reached through an even number, exact only outside TFM-STORE
\ A parameterless family's owned linear cells, for both modes: with no argument
\ read and every part non-negative, the maybe answer is nonzero exactly when it is.
4 constant TFM-OWNS
10 cells constant TFM-REC                   \ (stamp, answer) per fact
create TFM-BOOT   TF-CAP-INIT TFM-REC * allot
PERSISTED-TABLE-BASE TFM-P   TFM-BOOT TFM-P !
variable TFM-CAP   TF-CAP-INIT TFM-CAP !   \ families TFM-P holds

\ Grown with the family store. The new records are zeroed, and zero is never a
\ current stamp.
: TFM-ENSURE ( -- )
   TFM-CAP @ TF-CAP >= IF EXIT THEN
   TFM-P  TFM-CAP @ TFM-REC *  TF-CAP TFM-REC *  GROW
   TFM-P @  TFM-CAP @ TFM-REC * CELL /  TF-CAP TFM-REC * CELL /  ARENA-CELLS-ZERO
   TF-CAP TFM-CAP ! ;

: TFM-AT ( n n -- ^n ) {: fam:n k:n :}   \ the fact's stamp cell; its answer follows
   TFM-ENSURE
   fam TFM-REC *  k 2 * cells +  TFM-P @ + ;

: TFM@ ( n n -- n bool ) {: fam:n k:n :}
   fam k TFM-AT {: c:^ :}
   c @ TFM-EPOCH @ <> IF 0 RES-FALSE EXIT THEN
   c CELL + @ RES-TRUE ;

: TFM! ( n n n -- ) {: v:n fam:n k:n :}
   fam k TFM-AT {: c:^ :}
   TFM-EPOCH @ c !
   v c CELL + ! ;

: TFM-FLAG! ( bool n n -- ) {: b:bool fam:n k:n :}
   b IF 1 ELSE 0 THEN fam k TFM! ;

\ A variant has one declared-payload source: SUMTYPE stores positional roots in
\ the SUMV schema range; ENUM stores named records in TYPE-FIELD and leaves that
\ range empty. The accessors below are the one seam for both. A sum/enum family
\ with a nonzero declared field count uses TYPE-FIELD for every variant. A
\ product family keeps positional schemas
\ for its make/unmake variants. An all-empty family has no payload either way.

\ A variant's named payload is the records of its owner chain (FVX) that sit inside
\ its family's field slice. The chain can also hold the owner's records outside the
\ slice, provisional ones included, which no reader counts; it runs newest
\ first, so declaration order is counted back from its far end.
: SUMV-SLICE-FIELD? ( n n n -- bool ) {: fam:n vid:n id:n :}
   fam TFAM-FLD-START@ {: base:n :}
   id base <  id base fam TFAM-FLD-COUNT@ + >=  or IF RES-FALSE EXIT THEN
   fam vid id PF-REC@ PF-OWNER? ;

: SUMV-SLICE-N ( n n -- n ) {: fam:n vid:n :}    \ the variant's records in the slice
   0  fam vid FVX-FIRST
   BEGIN dup 0 <> WHILE
      dup 1 - {: id:n :}
      fam vid id SUMV-SLICE-FIELD? IF swap 1 + swap THEN
      FVX-NEXT
   REPEAT drop ;

: SUMV-NAMED-FIELD ( n n -- n bool ) {: vid:n wanted:n :}
   wanted 0 < IF 0 RES-FALSE EXIT THEN
   vid SUMV-FAM@ {: fam:n :}
   fam TFAM-FLD-START@ {: base:n :}
   fam TFAM-FLD-COUNT@ {: count:n :}
   base 0 < IF 0 RES-FALSE EXIT THEN
   count 0 < IF 0 RES-FALSE EXIT THEN
   base PF-COMMIT-N @ > IF 0 RES-FALSE EXIT THEN
   count PF-COMMIT-N @ base - > IF 0 RES-FALSE EXIT THEN
   fam vid SUMV-SLICE-N wanted - 1 -             \ the variant's records newer than the wanted one
   dup 0 < IF drop 0 RES-FALSE EXIT THEN
   fam vid FVX-FIRST
   BEGIN dup 0 <> WHILE
      dup 1 - {: id:n :}
      fam vid id SUMV-SLICE-FIELD? IF
         over 0= IF 2drop id RES-TRUE EXIT THEN
         swap 1 - swap
      THEN
      FVX-NEXT
   REPEAT 2drop 0 RES-FALSE ;

: SUM-NAMED-PAYLOAD? ( n -- bool ) {: fam:n :}
   fam TFAM-SUM? fam TFAM-ENUM? or 0= IF RES-FALSE EXIT THEN
   fam TFAM-FLD-COUNT@ 0 <> ;

: SUMV-NAMED-PAYLOAD? ( n -- bool ) SUMV-FAM@ SUM-NAMED-PAYLOAD? ;

: SUMV-PAY-FIELD ( n n -- n bool ) {: vid:n wanted:n :}
   vid SUMV-NAMED-PAYLOAD? 0= IF 0 RES-FALSE EXIT THEN
   vid wanted SUMV-NAMED-FIELD ;

: SUMV-PAY-N ( n -- n ) {: vid:n :}
   vid SUMV-NAMED-PAYLOAD? 0= IF vid SUMV-SCH-COUNT@ EXIT THEN
   vid SUMV-FAM@ vid SUMV-SLICE-N ;

: SUMV-PAY-ROOT ( n n -- n ) {: vid:n index:n :}
   vid SUMV-NAMED-PAYLOAD? IF
      vid index SUMV-NAMED-FIELD drop
      PF-SCH@ EXIT
   THEN
   vid SUMV-SCH-START@ index + ;

: SUMV-PAYCELLS@ ( n -- n ) {: vid:n :}
   vid SUMV-NAMED-PAYLOAD? 0= IF vid SUMV-RAW-PAYCELLS@ EXIT THEN
   vid SUMV-FAM@ {: fam:n :}
   0  fam vid FVX-FIRST
   BEGIN dup 0 <> WHILE
      dup 1 - {: id:n :}
      fam vid id SUMV-SLICE-FIELD? IF swap id PF-CELLS@ + swap THEN
      FVX-NEXT
   REPEAT drop ;

\ --- instantiated width. A schema application's width is its family's width at
\ its arguments' widths. Under a term a parameter takes the term's argument
\ width; at declaration (TFAM-SCH-WIDTH) it counts as one cell. So a closed
\ family's declared width equals its instantiated width, and opt<res<n,n>> is as
\ wide as its arguments make it, never its family's registry width. A walk reads
\ argument widths from a frame [base, top) of the TFW scratch array, cell base+i
\ holding argument i's width. An application measures its arguments into the
\ frame above top, so frames never overlap and every cell is written before it
\ is read; base and top are passed explicitly, so a throw leaks nothing. T-WIDTH
\ (checker.f) reads this width; generated constructors and MATCH read T-WIDTH.

16 constant TFW-INIT
create TFW-BOOT   TFW-INIT cells allot
PERSISTED-TABLE-BASE TFW-P   TFW-BOOT TFW-P !
variable TFW-CAP   TFW-INIT TFW-CAP !   \ cells TFW-P holds

\ Grown, never zeroed: every frame cell is written before it is read.
: TFW-ENSURE ( n -- ) {: need:n :}
   need TFW-CAP @ <= IF EXIT THEN
   need TFW-CAP @ 2 * max {: cap:n :}
   TFW-P  TFW-CAP @ cells  cap cells  GROW
   cap TFW-CAP ! ;

: TFW@ ( n -- n ) cells TFW-P @ + @ ;
: TFW! ( n n -- ) {: w:n idx:n :}
   idx 1 + TFW-ENSURE
   w idx cells TFW-P @ + ! ;

defer TFW-FAM ( n n n -- n )   \ ( fam base top -- width ) forward ref for a nested application
defer TFAM-WIDTH-SLOT-FWD ( n n -- bool )   \ ( fam slot -- reads? ) forward ref for a nested application

: TFW-NODE ( n n n -- n ) {: node:n base:n top:n :}   \ width of one schema node under the frame [base, top)
   node SCHEMA-PARAM? IF base node SCHEMA-A@ + TFW@ EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: g:n :}
      node SCHEMA-B@ {: start:n :}
      node SCHEMA-C@ {: cnt:n :}
      cnt 0 ?do                                  \ an argument's own frames live above top+cnt
         g i TFAM-WIDTH-SLOT-FWD IF
            start i + SCHEMA-ROOT@ base top cnt + RECURSE
         ELSE 1 THEN  top i + TFW!
      loop
      g top top cnt + TFW-FAM EXIT
   THEN
   1 ;

\ A buffer's width is its record's cells: its schema names only the element.
: TFW-FIELD ( n n n -- n ) {: id:n base:n top:n :}
   id PF-REC@ {: r:^ :}
   r PF.FLAGS @ PF-FLAG-BUFFER = IF r PF.CELLS @ EXIT THEN
   r PF.SCH @ SCHEMA-ROOT@ base top TFW-NODE ;

: TFW-PRODUCT ( n n n -- n ) {: fam:n base:n top:n :}
   fam TFAM-FLD-START@ {: fs:n :}
   0
   0 BEGIN dup fam TFAM-FLD-COUNT@ < WHILE
      fs over + base top TFW-FIELD
      rot + swap
      1 +
   REPEAT drop ;

: TFW-SUMV ( n n n -- n ) {: vid:n base:n top:n :}   \ positional payload only
   vid SUMV-SCH-COUNT@ {: count:n :}
   vid SUMV-SCH-START@ {: start:n :}
   0
   0 BEGIN dup count < WHILE
      start over + SCHEMA-ROOT@ base top TFW-NODE
      rot + swap
      1 +
   REPEAT drop ;

\ Called after validating the family once. It reads only this variant's records,
\ and the cursor stays on the stack while a field's width recurses.
: TFW-SUMV-NAMED ( n n n -- n ) {: vid:n base:n top:n :}
   vid SUMV-FAM@ {: fam:n :}
   0  fam vid FVX-FIRST
   BEGIN dup 0 <> WHILE
      dup 1 - {: id:n :}
      fam vid id SUMV-SLICE-FIELD? IF
         swap id PF-SCH@ SCHEMA-ROOT@ base top TFW-NODE + swap
      THEN
      FVX-NEXT
   REPEAT drop ;

: TFW-SUM ( n n n -- n ) {: fam:n base:n top:n :}   \ tag + max variant payload width
   fam SUM-NAMED-PAYLOAD? {: named:bool :}
   fam TFAM-VAR-START@ {: vs:n :}
   0
   0 BEGIN dup fam TFAM-VAR-COUNT@ < WHILE
      vs over + base top named IF TFW-SUMV-NAMED ELSE TFW-SUMV THEN
      rot max swap
      1 +
   REPEAT drop
   1 + ;

: TFW-FAM-WALK ( n n n -- n ) {: fam:n base:n top:n :}
   fam TFAM-BOXED-OR-NICHE? IF 1 EXIT THEN
   fam TFAM-PRODUCT? IF fam base top TFW-PRODUCT EXIT THEN
   fam TFAM-SUM? fam TFAM-ENUM? or IF fam base top TFW-SUM EXIT THEN
   1 ;

\ A family with no parameter answers from its record, so a chain of closed
\ families holding one another costs no walk. A parametric one is walked per
\ frame.
: TFW-FAM-IMPL ( n n n -- n ) {: fam:n base:n top:n :}
   fam TFAM-ARITY@ 0 > IF fam base top TFW-FAM-WALK EXIT THEN
   fam TFAM-WIDTH@ ;
: TFW-FAM-INSTALL ( -- ) [: TFW-FAM-IMPL ;] is TFW-FAM ;
TFW-FAM-INSTALL

: TFAM-SCH-WIDTH ( n n -- n ) {: fam:n node:n :}   \ declared width of a schema node of fam: each parameter one cell
   fam TFAM-ARITY@ {: ar:n :}
   ar 0 ?do 1 i TFW! loop
   node 0 ar TFW-NODE ;

\ Every argument is measured before any frame cell is written: T-WIDTH of an
\ argument re-enters this walk at cell 0.
: TERM-FRAME ( n n n -- ) {: term:n idx:n count:n :}   \ frame cells [idx, count) := term's argument widths
   idx count >= IF EXIT THEN
   term idx PARAM>ARG T-WIDTH {: w:n :}
   term idx 1 + count RECURSE
   w idx TFW! ;

\ A closed family answers from its record; a parametric one is walked per
\ instance.
: TFAM-INST-WIDTH@ ( n -- n ) {: term:n :}      \ instantiated logical width of a resolved layout term
   term PARAM>FAM {: fam:n :}
   fam TFAM-BOXED-OR-NICHE? IF 1 EXIT THEN
   fam TFAM-LAYOUT? 0= IF 1 EXIT THEN
   term PARAM>ARGC {: count:n :}
   term 0 count TERM-FRAME
   fam 0 count TFW-FAM ;

\ --- which argument slots the width above reads. TFW-NODE reads an argument's
\ width where a schema root reads its slot: directly, a root that is that
\ parameter node, or a nested application whose family reads the slot that
\ argument fills. An occurrence under a pointer or a quotation, or in a slot its
\ application never reads, has a width the declaration fixes. These words walk
\ the same roots as TFW-PRODUCT and TFW-SUM; the checker uses the answer to
\ decide whether an instance with that slot open has a placeable width (checker.f
\ LAYOUT-WIDTH-OPEN?). A width site added to TFW-NODE is an occurrence this must
\ report.
: SCH-ROOT-WIDTH-SLOT? ( n n -- bool ) {: node:n slot:n :}
   node SCHEMA-PARAM? IF node SCHEMA-A@ slot = EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: g:n :}
      node SCHEMA-B@ {: start:n :}
      node SCHEMA-C@ 0 ?do
         g i TFAM-WIDTH-SLOT-FWD IF
            start i + SCHEMA-ROOT@ slot RECURSE IF unloop RES-TRUE EXIT THEN
         THEN
      loop
   THEN
   RES-FALSE ;
: SUMV-WIDTH-SLOT? ( n n -- bool ) {: vid:n slot:n :}
   0 BEGIN dup vid SUMV-PAY-N < WHILE
      vid over SUMV-PAY-ROOT SCHEMA-ROOT@ slot SCH-ROOT-WIDTH-SLOT? IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

: TFAM-WIDTH-SLOT? ( n n -- bool ) {: fam:n slot:n :}   \ the instantiated width reads argument slot `slot`
   fam TFAM-BOXED-OR-NICHE? IF RES-FALSE EXIT THEN
   fam TFAM-PRODUCT? IF
      0 BEGIN dup fam TFAM-FLD-COUNT@ < WHILE
         fam TFAM-FLD-START@ over + PF-SCH@ SCHEMA-ROOT@ slot SCH-ROOT-WIDTH-SLOT?
         IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
      RES-FALSE EXIT
   THEN
   fam TFAM-SUM? fam TFAM-ENUM? or IF
      fam SUM-NAMED-PAYLOAD? IF
         fam TFAM-FLD-COUNT@ 0 ?do
            fam TFAM-FLD-START@ i + PF-SCH@ SCHEMA-ROOT@ slot SCH-ROOT-WIDTH-SLOT?
            IF unloop RES-TRUE EXIT THEN
         loop
         RES-FALSE EXIT
      THEN
      0 BEGIN dup fam TFAM-VAR-COUNT@ < WHILE
         fam TFAM-VAR-START@ over + slot SUMV-WIDTH-SLOT? IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;
: TFAM-WIDTH-SLOT-INSTALL ( -- ) [: TFAM-WIDTH-SLOT? ;] is TFAM-WIDTH-SLOT-FWD ;
TFAM-WIDTH-SLOT-INSTALL

\ --- which argument slots a family's members hold, and how, memoized under TFM-EPOCH:
\ the kinds and OPAQUE read here are set before the field commit moves it.
-1 constant STORE-ALL
defer TFAM-HOLD-MASK-FWD ( n n -- n )   \ ( fam hold -- mask ) forward ref for a nested application


: TFAM-HOLDS? ( n n n -- bool )   \ family, argument slot, hold -> its members hold the slot so
   {: fam:n slot:n hold:n :}
   fam hold TFAM-HOLD-MASK-FWD  1 slot lshift and 0 <> ;


\ An argument no member holds names the type of storage only unchecked words reach.
: TFAM-PAIR-SLOT ( n n -- n )
   {: fam:n slot:n :}
   fam slot TFM-STORE TFAM-HOLDS? IF 0 EXIT THEN
   fam slot TFM-POS TFAM-HOLDS? IF PAIRS-FORWARD ELSE 0 THEN
   fam slot TFM-NEG TFAM-HOLDS? IF PAIRS-FLIPPED or THEN ;


\ A node's hold is 0 beneath storage, else the PAIRS- bits it is reached by.
: HOLD-FLIP ( n -- n )   \ a quotation's input swaps the bits
   dup PAIRS-FORWARD and 0 <> IF PAIRS-FLIPPED ELSE 0 THEN
   swap PAIRS-FLIPPED and 0 <> IF PAIRS-FORWARD or THEN ;


: HOLD-IS? ( n n -- bool ) {: hold:n want:n :}
   want TFM-STORE = IF hold 0= EXIT THEN
   hold  want TFM-NEG = IF PAIRS-FLIPPED ELSE PAIRS-FORWARD THEN  and 0 <> ;


\ The walk ends: a family names itself only beneath `^` or in a slot its family's
\ STORE mask holds; there the hold is 0 and no nested mask is asked.
: SCH-HOLD-MASK ( n n n -- n )   \ node, its hold, the hold sought -> slots whose parameter node is held so
   {: node:n hold:n want:n :}
   node SCHEMA-PARAM? IF hold want HOLD-IS? IF 1 node SCHEMA-A@ lshift ELSE 0 THEN EXIT THEN
   node SCHEMA-PTR? IF node SCHEMA-A@ 0 want RECURSE EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: g:n :}   node SCHEMA-B@ {: start:n :}
      0  node SCHEMA-C@ 0 ?do
         hold 0= IF 0 ELSE g i TFAM-PAIR-SLOT THEN {: pairs:n :}
         pairs PAIRS-FORWARD and 0 <> IF hold ELSE 0 THEN
         pairs PAIRS-FLIPPED and 0 <> IF hold HOLD-FLIP or THEN {: h:n :}
         start i + SCHEMA-ROOT@ h want RECURSE or
      loop EXIT
   THEN
   node SCHEMA-QUOT? IF
      0  SCH-QUOT-ROWS 0 ?do
         node i SCHEMA-QUOT-ROW@ {: row:n :}
         i 0 =  i 2 = or IF hold HOLD-FLIP ELSE hold THEN {: h:n :}
         row SCHEMA-ROW-OK? IF
            row SCHEMA-ROW-COUNT@ 0 ?do row i SCHEMA-ROW-ELEM@ h want RECURSE or loop
         THEN
      loop EXIT
   THEN
   0 ;


: FIELDS-ROOTS-OR ( n [ n -- n ] -- n ) {: fam:n q :}
   0  fam TFAM-FLD-COUNT@ 0 ?do
      fam TFAM-FLD-START@ i + PF-SCH@ SCHEMA-ROOT@ q execute or
   loop ;


: SUMV-ROOTS-OR ( n [ n -- n ] -- n ) {: vid:n q :}
   0  vid SUMV-PAY-N 0 ?do
      vid i SUMV-PAY-ROOT SCHEMA-ROOT@ q execute or
   loop ;


\ q of each schema root a family's fields or variant payloads hold, ORed;
\ all for a family not a structure, enum or sum.
: DECL-ROOTS-OR ( n n [ n -- n ] -- n ) {: fam:n all:n q :}
   fam TFAM-PRODUCT?  fam SUM-NAMED-PAYLOAD?  or IF
      fam q FIELDS-ROOTS-OR EXIT THEN
   fam TFAM-SUM? fam TFAM-ENUM? or 0= IF all EXIT THEN
   0  fam TFAM-VAR-COUNT@ 0 ?do
      fam TFAM-VAR-START@ i + q SUMV-ROOTS-OR or
   loop ;


\ DECL-ROOTS-OR, or all for an opaque family.
: TFAM-ROOTS-OR ( n n [ n -- n ] -- n ) {: fam:n all:n q :}
   fam TFAM-OPAQUE? IF all EXIT THEN
   fam all q DECL-ROOTS-OR ;


: TFAM-HOLD-WALK ( n n -- n )
   {: fam:n want:n :}
   want TFM-STORE = IF STORE-ALL ELSE 0 THEN {: all:n :}
   fam all [: PAIRS-FORWARD want SCH-HOLD-MASK ;] TFAM-ROOTS-OR ;


: TFAM-TYPE-SLOT? ( n n -- bool )   \ a PK-TYPE slot no value fills: it names the type of storage its family addresses
   {: fam:n slot:n :}
   fam slot TFAM-PK@ PK-TYPE <> IF RES-FALSE EXIT THEN
   fam slot TFAM-WIDTH-SLOT? 0= ;


: TYPE-SLOT-MASK ( n -- n )
   {: fam:n :}
   0  fam TFAM-ARITY@ 0 ?do fam i TFAM-TYPE-SLOT? IF 1 i lshift or THEN loop ;


: TFAM-HOLD-MASK ( n n -- n )
   {: fam:n want:n :}
   fam want TFM@ IF EXIT THEN drop
   fam want TFAM-HOLD-WALK
   want TFM-STORE = IF fam TYPE-SLOT-MASK or THEN
   dup fam want TFM! ;


: TFAM-HOLD-MASK-INSTALL ( -- ) [: TFAM-HOLD-MASK ;] is TFAM-HOLD-MASK-FWD ;
TFAM-HOLD-MASK-INSTALL


\ --- where a family's members reach an argument slot. From CAST-POS, a pointee
\ is reached at CAST-BOTH, a quotation's inputs at the flipped sign, and each
\ argument of a nested layout application G<..> with CAST-ARG and at each sign
\ G's members reach its slot, composed. No cast walk enters a non-layout
\ application's arguments, so there only REACH-QUOTED counts. The answer is the
\ least fixpoint over the open pairs one question reaches: each starts at 0 and
\ is walked once, then again whenever a pair it reads grows.

\ The family parameters schema NODE names, one bit each, wherever they sit.
: SCH-PARAM-MASK ( n -- n ) {: node:n :}
   node SCHEMA-PARAM? IF 1 node SCHEMA-A@ lshift EXIT THEN
   node SCHEMA-PTR? IF node SCHEMA-A@ RECURSE EXIT THEN
   node SCHEMA-APP? IF
      0  node SCHEMA-C@ 0 ?do node SCHEMA-B@ i + SCHEMA-ROOT@ RECURSE or loop
      EXIT
   THEN
   node SCHEMA-QUOT? IF
      0  SCH-QUOT-ROWS 0 ?do
         node i SCHEMA-QUOT-ROW@ {: row:n :}
         row SCHEMA-ROW-OK? IF
            row SCHEMA-ROW-COUNT@ 0 ?do row i SCHEMA-ROW-ELEM@ RECURSE or loop
         THEN
      loop EXIT
   THEN
   0 ;

\ One entry per (family, slot); the first REACH-DONE are settled at REACH-EPOCH.
\ Entry i's head cell is bucket i; a link is an entry plus one, 0 ends a chain.
SCRATCH{
TABLE-BASE REACH-P   variable REACH-CAP   variable REACH-N
variable REACH-DONE   variable REACH-EPOCH
\ REACH-E-P holds reader edges (reader, link); REACH-TOP links the to-do stack.
TABLE-BASE REACH-E-P   variable REACH-E-CAP   variable REACH-E-N
variable REACH-TOP   variable REACH-READER
}SCRATCH
8 constant REACH-WIDTH
: REACH-CELL ( n n -- ^n ) swap REACH-WIDTH * + cells REACH-P @ + ;
: REACH-FAM ( n -- ^n ) 0 REACH-CELL ;
: REACH-SLOT ( n -- ^n ) 1 REACH-CELL ;
: REACH-MASK ( n -- ^n ) 2 REACH-CELL ;
: REACH-NEXT ( n -- ^n ) 3 REACH-CELL ;
: REACH-HEAD ( n -- ^n ) 4 REACH-CELL ;
: REACH-READERS ( n -- ^n ) 5 REACH-CELL ;
: REACH-STATE ( n -- ^n ) 6 REACH-CELL ;
: REACH-BELOW ( n -- ^n ) 7 REACH-CELL ;
: REACH-E-READER ( n -- ^n ) 2 * cells REACH-E-P @ + ;
: REACH-E-LINK ( n -- ^n ) 2 * 1 + cells REACH-E-P @ + ;
\ An entry is added one at a time, so REACH-CAP doubles from 64 and the mask
\ reaches every bucket.
: REACH-BKT ( n n -- ^n ) {: fam:n slot:n :}
   FNV:BASIS fam FNV:STEP slot FNV:STEP  REACH-CAP @ 1 - and REACH-HEAD ;
: REACH-ENTRY-BKT ( n -- ^n ) {: i:n :} i REACH-FAM @ i REACH-SLOT @ REACH-BKT ;
: REACH-LINK ( n -- ) {: i:n :}
   i REACH-ENTRY-BKT {: b:^ :}
   b @ i REACH-NEXT !
   i 1 + b ! ;
: REACH-REHASH ( -- )
   REACH-CAP @ 0 ?do 0 i REACH-HEAD ! loop
   REACH-N @ 0 ?do i REACH-LINK loop ;
: REACH-CLEAR ( -- )
   REACH-N @ 0 ?do 0 i REACH-ENTRY-BKT ! loop
   0 REACH-N !  0 REACH-DONE !  0 REACH-E-N !  0 REACH-TOP ! ;
\ The pair's entry, or -1.
: REACH-FIND ( n n -- n ) {: fam:n slot:n :}
   REACH-N @ 0= IF -1 EXIT THEN
   fam slot REACH-BKT @
   BEGIN dup 0 <> WHILE
      1 -
      dup REACH-FAM @ fam =  over REACH-SLOT @ slot =  and IF EXIT THEN
      REACH-NEXT @
   REPEAT drop -1 ;
\ A pair's walk: a FRESH or AGAIN pair is on the to-do stack. A pair reads the
\ same pairs on every walk, so only its FRESH walk records it as their reader.
0 constant REACH-FRESH   1 constant REACH-IDLE   2 constant REACH-AGAIN
: REACH-PUSH ( n -- ) {: k:n :}
   REACH-TOP @ k REACH-BELOW !  k 1 + REACH-TOP ! ;
: REACH-QUEUE ( n -- ) {: k:n :}
   k REACH-STATE @ REACH-IDLE = IF REACH-AGAIN k REACH-STATE !  k REACH-PUSH THEN ;
\ A new pair's entry, at 0 and queued.
: REACH-ADD ( n n -- n ) {: fam:n slot:n :}
   REACH-N @ {: k:n :}
   REACH-CAP @ {: cap:n :}
   REACH-P REACH-CAP k 1 + REACH-WIDTH ARENA-ENTRIES-ENSURE
   fam k REACH-FAM !  slot k REACH-SLOT !  0 k REACH-MASK !
   0 k REACH-READERS !  REACH-FRESH k REACH-STATE !  k REACH-PUSH
   k 1 + REACH-N !
   REACH-CAP @ cap = IF k REACH-LINK ELSE REACH-REHASH THEN
   k ;
\ The pair's mask so far, recording REACH-READER, unless -1, as its reader.
: REACH-PAIR@ ( n n -- n ) {: fam:n slot:n :}
   fam slot REACH-FIND dup 0 < IF drop fam slot REACH-ADD THEN {: k:n :}
   REACH-READER @ {: r:n :}
   r 0 >= IF
      REACH-E-N @ {: e:n :}
      REACH-E-P REACH-E-CAP e 1 + 2 ARENA-ENTRIES-ENSURE
      r e REACH-E-READER !  k REACH-READERS @ e REACH-E-LINK !
      e 1 + k REACH-READERS !  e 1 + REACH-E-N !
   THEN
   k REACH-MASK @ ;
\ The signs q maps set's signs to.
: SIGNS-MAP ( n [ n -- n ] -- n ) {: set:n q :}
   0  CAST-SIGNS 0 ?do
      set 1 i lshift and 0 <> IF 1 i q execute lshift or THEN
   loop ;
\ Each sign of set composed with each sign of the set r.
: SIGNS-COMPOSE ( n n -- n ) {: set:n r:n :}
   0  CAST-SIGNS 0 ?do
      r 1 i lshift and 0 <> IF i {: c:n :} set [: c CAST-COMPOSE ;] SIGNS-MAP or THEN
   loop ;
\ set: the walk's signs at node, bit 1 << sign each; in: node lies inside a
\ quotation type.
: SCH-REACH ( n n n bool -- n ) {: node:n slot:n set:n in:bool :}
   node SCHEMA-PARAM? IF
      node SCHEMA-A@ slot <> IF 0 EXIT THEN
      set  in IF REACH-QUOTED or THEN EXIT
   THEN
   node SCHEMA-PTR? IF
      node SCHEMA-A@ slot  set [: CAST-ARG and CAST-BOTH or ;] SIGNS-MAP  in RECURSE EXIT
   THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: g:n :}   node SCHEMA-B@ {: start:n :}
      0  node SCHEMA-C@ 0 ?do
         start i + SCHEMA-ROOT@ {: arg:n :}
         arg SCH-PARAM-MASK  1 slot lshift  and 0 <> IF
            g TFAM-LAYOUT? IF
               g i REACH-PAIR@ {: r:n :}
               set [: CAST-ARG or ;] SIGNS-MAP  set r SIGNS-COMPOSE  or {: s:n :}
               arg slot s  in  r REACH-QUOTED and 0 <>  or  RECURSE or
            ELSE
               arg slot 0 in RECURSE or
            THEN
         THEN
      loop EXIT
   THEN
   node SCHEMA-QUOT? IF
      set [: CAST-FLIP ;] SIGNS-MAP {: flip:n :}
      0  SCH-QUOT-ROWS 0 ?do
         node i SCHEMA-QUOT-ROW@ {: row:n :}
         i 0 =  i 2 =  or IF flip ELSE set THEN {: s:n :}
         row SCHEMA-ROW-OK? IF
            row SCHEMA-ROW-COUNT@ 0 ?do row i SCHEMA-ROW-ELEM@ slot s RES-TRUE RECURSE or loop
         THEN
      loop EXIT
   THEN
   0 ;
\ The roots MEMBERS-BUILD walks: an ENUM parses FIELD only inside a VARIANT, so
\ each record in a named-payload sum's field range lies in one variant's slice.
: FAM-SLOT-REACH ( n n -- n ) {: fam:n slot:n :}
   fam 0 [: slot 1 CAST-POS lshift RES-FALSE SCH-REACH ;] DECL-ROOTS-OR ;
\ Walks the top to-do pair; a mask that grows queues the pair's readers.
: REACH-STEP ( -- )
   REACH-TOP @ 1 - {: k:n :}
   k REACH-BELOW @ REACH-TOP !
   k REACH-STATE @ REACH-FRESH = IF k ELSE -1 THEN REACH-READER !
   REACH-IDLE k REACH-STATE !
   k REACH-FAM @ k REACH-SLOT @ FAM-SLOT-REACH {: new:n :}
   new k REACH-MASK @ = IF EXIT THEN
   new k REACH-MASK !
   k REACH-READERS @ BEGIN dup 0 <> WHILE
      1 - dup REACH-E-READER @ REACH-QUEUE  REACH-E-LINK @
   REPEAT drop ;
\ A settled pair holds its least fixpoint, which a later question reads as is.
\ A question cut short leaves open pairs, and the next clears every pair.
: TFAM-SLOT-REACH ( n n -- n ) {: fam:n slot:n :}
   fam 0 < IF 0 EXIT THEN
   REACH-EPOCH @ TFM-EPOCH @ <>  REACH-N @ REACH-DONE @ <>  or IF
      REACH-CLEAR  TFM-EPOCH @ REACH-EPOCH !
   THEN
   fam slot REACH-FIND dup 0 >= IF REACH-MASK @ EXIT THEN drop
   fam slot REACH-ADD {: k:n :}
   BEGIN REACH-TOP @ 0 <> WHILE REACH-STEP REPEAT
   REACH-N @ REACH-DONE !
   k REACH-MASK @ ;


: PF-MATCH? ( n n str n -- bool ) {: fam:n var:n ns:str id:n :}
   id PF-REC@ {: r:^ :}
   fam var r PF-OWNER? 0= IF RES-FALSE EXIT THEN
   r PF.NAME-OFF @ r PF.NAME-U @ TF-OFF$ ns STR:= ;

: PF-FIND ( n n str -- n bool ) {: fam:n var:n ns:str :}
   0 BEGIN dup PF-COMMIT-N @ < WHILE
      {: i:n :}
      fam var ns i PF-MATCH? IF i RES-TRUE EXIT THEN
      i 1 +
   REPEAT drop
   0 RES-FALSE ;

\ The most bytes a field reaches.
$7FFFFFFFFFFFFFFF constant PF-MAX-N

0 constant PF-FLAGS-NONE

: TF-GRAMMAR-KEYWORD? ( str -- bool ) {: s:str :}
   s s" variant" STR:=CI IF RES-TRUE EXIT THEN
   s s" ;variant" STR:=CI IF RES-TRUE EXIT THEN
   s s" newtype" STR:=CI IF RES-TRUE EXIT THEN
   s s" sumtype" STR:=CI IF RES-TRUE EXIT THEN
   s s" ;sumtype" STR:=CI IF RES-TRUE EXIT THEN
   s s" enum" STR:=CI IF RES-TRUE EXIT THEN
   s s" ;enum" STR:=CI IF RES-TRUE EXIT THEN
   s s" field" STR:=CI IF RES-TRUE EXIT THEN
   s s" buffer" STR:=CI IF RES-TRUE EXIT THEN
   s s" policy" STR:=CI IF RES-TRUE EXIT THEN
   s s" derive" STR:=CI IF RES-TRUE EXIT THEN
   s s" scratch-only" STR:=CI ;

;package

package TYPE-NAME

\ sumtype.f's TYPE-DECL codes under their own names: that package loads after
\ this one, so the same (code, name) pair is registered here first.
7107 constant E-TDECL-SYNTAX
7110 constant E-TDECL-NAME

public

\ The text after the last colon of a name, or the whole name when there is
\ none: a package path's last segment.
: LAST-SEGMENT$ ( str -- str ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA s STR:LEN i - 1 - + c@ 58 = IF s STR:DATA s STR:LEN i - + i >str unloop EXIT THEN
   loop s ;

private

EXPORT CHECK:ATOM-TOK?
EXPORT CHECK:CHECKER-AUTH-PACKAGE$
EXPORT CHECK:CHECKER-AUTH-PACKAGE-ACTIVE?
EXPORT CHECK:CT-FIND
EXPORT CHECK:CT-LOAD
EXPORT CHECK:CT-NAME$
EXPORT CHECK:CTN
EXPORT CHECK:FRESH-ATOM-TOK?
EXPORT CHECK:DEF-NAME-BAD?
EXPORT CHECK:SIG-PTR-TOK?
EXPORT CHECK:VREC-FIND
EXPORT CHECK:VREC-LOAD
EXPORT CHECK:VREC-N
EXPORT CHECK:VREC-NAME$
EXPORT CHECK:XT-TOK?
EXPORT TFAM:TF-GRAMMAR-KEYWORD?
EXPORT TFAM:TF-HIDDEN?
EXPORT TFAM:TF-REQUIRE-CANON
EXPORT BOOT:TYPES-WL
EXPORT TFAM:TFAM-FIND-IN
: RESERVED? ( str -- bool ) {: s:str :}
   s STR:LEN 1 = IF RES-TRUE EXIT THEN
   s VREC-FIND IF drop RES-TRUE EXIT THEN drop
   s CT-FIND 0 <> IF RES-TRUE EXIT THEN
   s ATOM-TOK? IF RES-TRUE EXIT THEN
   s XT-TOK? IF RES-TRUE EXIT THEN
   s FRESH-ATOM-TOK? IF RES-TRUE EXIT THEN
   s TF-GRAMMAR-KEYWORD? ;

\ Name `ns` spells `<qs>:<ts>`, its qualifier folded as a signature folds it
\ (TFQ-SPLIT?).
: QUAL-NAME? ( str str str -- bool )
   {: ns:str qs:str ts:str :}
   ns STR:LEN qs STR:LEN ts STR:LEN + 1 + <> IF RES-FALSE EXIT THEN
   ns STR:DATA qs STR:LEN + c@ 58 <> IF RES-FALSE EXIT THEN
   ns STR:DATA qs STR:LEN >str qs STR:=CI 0= IF RES-FALSE EXIT THEN
   ns STR:DATA qs STR:LEN + 1 + ts STR:LEN >str ts STR:= ;

\ A DEFLINEAR or VALUE-RECORD name `B:tail` exists, B the open package path's
\ last segment: the declaration TFAM-CLAIMED? rejects when the family comes first.
: QUAL-NOMINAL? ( str -- bool ) {: s:str :}
   CHECKER-AUTH-PACKAGE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE$ LAST-SEGMENT$ {: q:str :}
   q TF-HIDDEN? IF RES-FALSE EXIT THEN
   CTN @ 1 ?do
      i CT-NAME$ q s QUAL-NAME? IF RES-TRUE unloop EXIT THEN
   loop
   VREC-N @ 0 ?do
      i VREC-NAME$ q s QUAL-NAME? IF RES-TRUE unloop EXIT THEN
   loop RES-FALSE ;

public

\ The variant-name collision rule, asked by VARIANT-REQUIRE and by SUMTYPE's
\ variant gate (sumtype.f): a family is taken wherever the declaring scope
\ resolves it, a global family in every scope and a package family inside its
\ package.
: FAMILY-TAKEN? ( str -- bool ) {: s:str :}
   s" " s TYPES-WL COMPILE-READS:PAIR+
   s" " s TFAM-FIND-IN nip IF RES-TRUE EXIT THEN
   CHECKER-AUTH-PACKAGE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE$ s TYPES-WL COMPILE-READS:PAIR+
   CHECKER-AUTH-PACKAGE$ s TFAM-FIND-IN nip ;

\ The family-name gate every family definer asks: SUMTYPE and NEWTYPE
\ (sumtype.f) and the STRUCTURE and ENUM front ends. A family tail must be one an
\ effect reads as that family. The effect parser reads a value record name
\ (checker.f PSTACK) ahead of any family, rejects a bare `ptr` (SIG-PTR-TOK?)
\ as an unknown type even where a family of that tail resolves, and reads an
\ atom-shaped tail as an atom wherever the family does not resolve; its other
\ readings (`[`, stack syntax, row variables, split characters) are never
\ canonical tails. A package may shadow a global family, so without the `ptr`
\ family a package's `ptr` registered and its CAST: converter `( n -- ptr )` died
\ as an unknown type, a family no effect could name; without the value record
\ family `ENUM vr` loaded in a package after `VALUE-RECORD vr`, one name naming
\ two kinds.
: FAMILY-RESERVED? ( str -- bool ) {: s:str :}
   s SIG-PTR-TOK? IF RES-TRUE EXIT THEN
   s QUAL-NOMINAL? IF RES-TRUE EXIT THEN
   s RESERVED? ;

\ A variant defines a word in its family's package, so no keyword may name it.
: VARIANT-REQUIRE ( str -- ) {: s:str :}
   s STR:LEN 0= IF E-TDECL-SYNTAX throw THEN
   s DEF-NAME-BAD? IF TFAM:E-TDECL-DEF-NAME throw THEN
   s TF-REQUIRE-CANON
   s RESERVED? IF E-TDECL-NAME throw THEN
   s FAMILY-TAKEN? IF E-TDECL-NAME throw THEN ;

seal-package

;package

package TFAM
public

\ Whether no field may be named s, in any case: a declaration word
\ (TF-GRAMMAR-KEYWORD?) or a generated operation's name, as PF-ADD rejects.
: FIELD-NAME-BAD? ( str -- bool ) {: s:str :}
   s TF-GRAMMAR-KEYWORD? IF RES-TRUE EXIT THEN
   s s" make" STR:=CI IF RES-TRUE EXIT THEN
   s s" unmake" STR:=CI IF RES-TRUE EXIT THEN
   s s" tag" STR:=CI IF RES-TRUE EXIT THEN
   s s" eq" STR:=CI IF RES-TRUE EXIT THEN
   s s" hash" STR:=CI IF RES-TRUE EXIT THEN
   s s" order" STR:=CI IF RES-TRUE EXIT THEN
   s s" encode" STR:=CI IF RES-TRUE EXIT THEN
   s s" decode" STR:=CI ;
private

: TFAM-ADDR-FIXED-TAIL? ( str -- bool ) {: s:str :}   \ a fixed addr member tail
   s s" at" STR:=CI IF RES-TRUE EXIT THEN
   s s" bytes" STR:=CI IF RES-TRUE EXIT THEN
   s s" cells" STR:=CI ;

public

\ Whether no field of a STRUCTURE that derives addr may be named s, in any case:
\ FIELD-NAME-BAD? or a tail DERIVE addr generates for every field.
: RESERVED-FIELD? ( str -- bool ) {: s:str :}
   s FIELD-NAME-BAD? IF RES-TRUE EXIT THEN
   s TFAM-ADDR-FIXED-TAIL? ;
private

: PF-NAME-REQUIRE ( str -- ) {: s:str :}
   s TF-REQUIRE-CANON
   s FIELD-NAME-BAD? IF E-PF-NAME throw THEN ;

: PF-FAM-LIVE? ( n -- bool ) {: fam:n :} fam 0 >= fam TFAM-N @ < and ;

EXPORT CHECKER-RESOLVE:TOP$

\ A private family is visible in its own package and in that package's parts.
: PF-FAM-VISIBLE? ( n n -- bool ) {: owner:n fam:n :}
   fam TFAM-PUBLIC? IF RES-TRUE EXIT THEN
   fam TFAM-PKG$ owner TFAM-PKG$ STR:= IF RES-TRUE EXIT THEN
   owner TFAM-PKG$ CHECKER-COLON-SCAN drop 0= IF RES-FALSE EXIT THEN
   fam TFAM-PKG$ owner TFAM-PKG$ TOP$ STR:= ;
: PF-APP-KIND ( n -- n ) {: fam:n :}
   fam TFAM-KIND@ TK-EVIDENCE = IF PK-EVIDENCE EXIT THEN
   fam TFAM-LAYOUT? IF PK-LAYOUT EXIT THEN
   PK-CELL ;
: PF-NONVALUE? ( n -- bool )
   dup PK-SCOPE = swap PK-REGION = or ;

\ A family with a scope or region parameter.
: TFAM-NONVALUE-PARAM? ( n -- bool ) {: fam:n :}
   fam TFAM-ARITY@ 0 ?do
      fam i TFAM-PK@ PF-NONVALUE? IF UNLOOP RES-TRUE EXIT THEN
   loop RES-FALSE ;

\ A cell parameter takes a layout-kind argument: the instantiated width is
\ argument-aware (TFAM-INST-WIDTH@), so option<pair> is a valid field type as it
\ is a valid variant payload or stack item.
: PF-KIND-OK? ( n n -- bool ) {: got:n want:n :}
   want PK-TYPE = IF
      got PK-EVIDENCE <> got PF-NONVALUE? 0= and EXIT THEN
   want PK-CELL = got PK-LAYOUT = and IF RES-TRUE EXIT THEN
   got want = ;

\ Deferred so PF-NODE-KIND?'s SCH-QUOT case can reach it before its body, which
\ calls PF-NODE-KIND? back, is defined.
defer PF-QUOT-ROW-OK? ( n n -- bool )   \ ( owner rownode -- bool )

\ PF-NODE-KIND?'s answer per node id: it reads only the node, which never
\ changes, the owner and the registry, so it holds while PF-GEN is current.
SCRATCH{
TABLE-BASE PF-MEMO-P   variable PF-MEMO-CAP
}SCRATCH
4 constant PF-MEMO-CELLS
: PF-MEMO-SLOT ( n -- ^n ) PF-MEMO-CELLS * cells PF-MEMO-P @ + ;
\ Transient ids are reused after a release: never memoized.
: PF-MEMO-ID? ( n -- bool ) {: node:n :} node 0 > node SCH-N @ < and ;

: PF-MEMO-HIT? ( n n -- bool ) {: owner:n node:n :}
   PF-GEN @ 0= IF RES-FALSE EXIT THEN
   node PF-MEMO-ID? 0= IF RES-FALSE EXIT THEN
   node PF-MEMO-CAP @ >= IF RES-FALSE EXIT THEN
   node PF-MEMO-SLOT {: s:^ :}
   s @ PF-GEN @ =  s CELL + @ owner =  and ;

: PF-MEMO-ANSWER ( n -- n bool ) PF-MEMO-SLOT {: s:^ :}
   s 2 cells + @  s 3 cells + @ 0 <> ;

\ Stores node's answer while a generation is current, and answers it.
: PF-KEEP ( n bool n n -- n bool ) {: kind:n ok:bool owner:n node:n :}
   PF-GEN @ 0 <>  node PF-MEMO-ID? and IF
      PF-MEMO-P PF-MEMO-CAP node 1 + PF-MEMO-CELLS ARENA-ENTRIES-ENSURE
      node PF-MEMO-SLOT {: s:^ :}
      PF-GEN @ s !  owner s CELL + !  kind s 2 cells + !  ok IF 1 ELSE 0 THEN s 3 cells + !
   THEN kind ok ;

\ Each child's answer goes through PF-KEEP. The recursion is as deep as the
\ type, so a frame keeps only what the walk needs on the data stack.
: PF-NODE-JUDGE ( n n -- n bool ) {: owner:n node:n :}
   owner node PF-MEMO-HIT? IF node PF-MEMO-ANSWER EXIT THEN
   node SCHEMA-NODE-OK? 0= IF 0 RES-FALSE EXIT THEN
   node SCHEMA-PARAM? IF
      node SCHEMA-B@ node SCHEMA-C@ or 0= 0= IF 0 RES-FALSE EXIT THEN
      node SCHEMA-A@ {: idx:n :}
      idx 0 < idx owner TFAM-ARITY@ >= or IF 0 RES-FALSE EXIT THEN
      owner idx TFAM-PK@ RES-TRUE EXIT
   THEN
   node SCHEMA-CON? IF
      node SCHEMA-B@ node SCHEMA-C@ or 0= 0= IF 0 RES-FALSE EXIT THEN
      node SCHEMA-A@ CT-LIVE? IF PK-CELL RES-TRUE ELSE 0 RES-FALSE THEN EXIT
   THEN
   node SCHEMA-PTR? IF
      node SCHEMA-B@ node SCHEMA-C@ or 0= 0= IF 0 RES-FALSE EXIT THEN
      node SCHEMA-A@ {: child:n :}
      child node >= IF 0 RES-FALSE EXIT THEN
      owner child RECURSE  owner child PF-KEEP 0= IF drop 0 RES-FALSE EXIT THEN
      PF-NONVALUE? IF 0 RES-FALSE EXIT THEN
      child SCHEMA-APP? IF
         child SCHEMA-A@ TFAM-NONVALUE-PARAM? IF 0 RES-FALSE EXIT THEN
      THEN
      PK-CELL RES-TRUE EXIT
   THEN
   node SCHEMA-QUOT? IF
      node SCHEMA-A@ 1 invert and  CTL-STATABLE CTL-READS-MORE or invert and 0 <> IF
         0 RES-FALSE EXIT
      THEN
      node SCHEMA-C@ SCH-QUOT-ROWS <> IF 0 RES-FALSE EXIT THEN
      node SCHEMA-B@ {: start:n :}
      start 0 < start SCH-ROOT-N @ > or IF 0 RES-FALSE EXIT THEN
      SCH-QUOT-ROWS SCH-ROOT-N @ start - > IF 0 RES-FALSE EXIT THEN
      0 BEGIN dup SCH-QUOT-ROWS < WHILE            \ each of the four sides is a valid SCH-ROW
         dup >r
         start r@ + SCHEMA-ROOT@ dup node >= IF    \ side root -> row node, must be built before node
            drop r> drop drop 0 RES-FALSE EXIT
         THEN
         owner swap PF-QUOT-ROW-OK? 0= IF
            r> drop drop 0 RES-FALSE EXIT
         THEN
         r> drop 1 +
      REPEAT drop
      PK-CELL RES-TRUE EXIT
   THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: fam:n :}
      fam PF-FAM-LIVE? 0= IF 0 RES-FALSE EXIT THEN
      owner fam PF-FAM-VISIBLE? 0= IF 0 RES-FALSE EXIT THEN
      node SCHEMA-B@ {: start:n :}
      node SCHEMA-C@ {: count:n :}
      count fam TFAM-ARITY@ <> IF 0 RES-FALSE EXIT THEN
      count 0= start 0= 0= and IF 0 RES-FALSE EXIT THEN
      start 0 < start SCH-ROOT-N @ > or IF 0 RES-FALSE EXIT THEN
      count SCH-ROOT-N @ start - > IF 0 RES-FALSE EXIT THEN
      0 BEGIN dup count < WHILE
         dup >r
         start r@ + SCHEMA-ROOT@ dup node >= IF
            drop r> drop drop 0 RES-FALSE EXIT
         THEN
         owner swap RECURSE  owner start r@ + SCHEMA-ROOT@ PF-KEEP
         0= IF drop r> drop drop 0 RES-FALSE EXIT THEN
         fam r@ TFAM-PK@ PF-KIND-OK? 0= IF r> drop drop 0 RES-FALSE EXIT THEN
         r> drop
         1 +
      REPEAT drop
      fam PF-APP-KIND RES-TRUE EXIT
   THEN
   0 RES-FALSE ;

: PF-NODE-KIND? ( n n -- n bool ) {: owner:n node:n :}
   owner node PF-NODE-JUDGE  owner node PF-KEEP ;

\ A field type's parse judges each node once: answers are kept from START to END.
: PF-KIND-MEMO-START ( -- ) PF-GEN-NEW ;
: PF-KIND-MEMO-END ( -- ) 0 PF-GEN ! ;

\ Elements are built before their row (parser order), so each must sit below the
\ row id: the acyclic guard PF-NODE-KIND? applies to APP/PTR children.
: PF-QUOT-ROW-OK-IMPL ( n n -- bool ) {: owner:n rownode:n :}
   rownode SCHEMA-ROW? 0= IF RES-FALSE EXIT THEN
   rownode SCHEMA-ROW-COUNT@ {: cnt:n :}
   rownode SCHEMA-ROW-START@ {: estart:n :}
   cnt 0 < IF RES-FALSE EXIT THEN
   estart 0 < estart SCH-ROOT-N @ > or IF RES-FALSE EXIT THEN
   cnt SCH-ROOT-N @ estart - > IF RES-FALSE EXIT THEN
   0 BEGIN dup cnt < WHILE
      dup estart + SCHEMA-ROOT@
      dup rownode >= IF 2drop RES-FALSE EXIT THEN
      owner swap PF-NODE-KIND? IF
         PF-NONVALUE? IF drop RES-FALSE EXIT THEN
      ELSE 2drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop RES-TRUE ;
: PF-QUOT-ROW-INSTALL ( -- ) [: PF-QUOT-ROW-OK-IMPL ;] is PF-QUOT-ROW-OK? ;
PF-QUOT-ROW-INSTALL

\ --- declaration-time parameter-arity walk for SUM variant payloads. TFC-SCH-TERM
\ (construct/MATCH) indexes its minted-var scratch by parameter index with no
\ bounds guard, so a payload parameter beyond arity would be a silent
\ out-of-bounds read; this walk makes the arity invariant structural, with the
\ per-token TDECL-LETTER gate (sumtype.f) as the front line. It is not
\ PF-NODE-KIND?, which answers the subtree's kind and whether it is well
\ formed, not which parameter index is out of arity. This walk descends
\ SCH-APP arguments, the SCH-PTR pointee and SCH-QUOT rows, and answers the
\ first out-of-arity index, or -1 when the subtree is in range (indices are
\ 0..22).
defer TFAM-SCH-ROW-ARITY ( n n -- n )   \ ( owner rownode -- bad-idx ) forward ref for the SCH-QUOT recursion

: TFAM-SCH-ARITY ( n n -- n ) {: owner:n node:n :}   \ first out-of-arity SCH-PARAM index in node's subtree, else -1
   node SCHEMA-NODE-OK? 0= IF -1 EXIT THEN
   node SCHEMA-PARAM? IF
      node SCHEMA-A@ dup owner TFAM-ARITY@ < IF drop -1 THEN EXIT
   THEN
   node SCHEMA-PTR? IF owner node SCHEMA-A@ RECURSE EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-C@ {: cnt:n :}
      node SCHEMA-B@ {: start:n :}
      0 BEGIN dup cnt < WHILE
         start over + SCHEMA-ROOT@ owner swap RECURSE
         dup 0 >= IF nip EXIT THEN drop
         1 +
      REPEAT drop -1 EXIT
   THEN
   node SCHEMA-QUOT? IF
      0 BEGIN dup SCH-QUOT-ROWS < WHILE
         node over SCHEMA-QUOT-ROW@ owner swap TFAM-SCH-ROW-ARITY
         dup 0 >= IF nip EXIT THEN drop
         1 +
      REPEAT drop -1 EXIT
   THEN
   -1 ;

: TFAM-SCH-ROW-ARITY-IMPL ( n n -- n ) {: owner:n rownode:n :}   \ first out-of-arity index in a SCH-ROW's elements, else -1
   rownode SCHEMA-ROW? 0= IF -1 EXIT THEN
   rownode SCHEMA-ROW-COUNT@ {: cnt:n :}
   0 BEGIN dup cnt < WHILE
      rownode over SCHEMA-ROW-ELEM@ owner swap TFAM-SCH-ARITY
      dup 0 >= IF nip EXIT THEN drop
      1 +
   REPEAT drop -1 ;
: TFAM-SCH-ROW-ARITY-INSTALL ( -- ) [: TFAM-SCH-ROW-ARITY-IMPL ;] is TFAM-SCH-ROW-ARITY ;
TFAM-SCH-ROW-ARITY-INSTALL

: PF-DUP? ( n n str -- bool ) {: fam:n var:n ns:str :}
   fam var FVX-FIRST
   BEGIN dup 0 <> WHILE
      dup 1 - PF-REC@ {: r:^ :}
      fam var r PF-OWNER? IF
         r PF.NAME-OFF @ r PF.NAME-U @ TF-OFF$ ns STR:= IF drop RES-TRUE EXIT THEN
      THEN
      FVX-NEXT
   REPEAT
   drop RES-FALSE ;

: PF-ADD ( n n str n n n n n n n -- )
   {: fam:n var:n ns:str sch:n slot:n cellsn:n boff:n bytesn:n al:n flags:n :}
   WRITE-WINDOW-CK
   ns PF-NAME-REQUIRE
   fam var ns PF-DUP? IF E-TFAM-DUP throw THEN
   PF-ENSURE
   ns TF-INTERN {: noff:n :}
   PF-N @ {: id:n :}
   id PF-REC@ {: r:^ :}
   fam r PF.FAM !   var r PF.VAR !
   noff r PF.NAME-OFF !   ns STR:LEN r PF.NAME-U !   sch r PF.SCH !
   slot r PF.SLOT !   cellsn r PF.CELLS !
   boff r PF.BYTE-OFF !   bytesn r PF.BYTES !
   al r PF.ALIGN !   flags r PF.FLAGS !   0 r PF.ACCESSOR-NAME !
   id PF-LINK                       \ chain the record under its owner before publishing it
   id 1 + PF-N !
   TFM-EPOCH+ ;

: PF-COMMIT ( -- ) WRITE-WINDOW-CK  PF-N @ PF-COMMIT-N !  TFM-EPOCH+ ;

\ Records SYM as the generated word of member SHAPE PARAM: a field's accessor
\ (FIELD, SPAN, PARAM its field id) or a family's AT (INDEX, PARAM its id). Any
\ other shape is no member.
: MEMBER-SYM! ( n n n -- ) {: shape:n param:n sym:n :}
   sym 0= IF EXIT THEN
   shape CHILD-ABI:FIELD =  shape CHILD-ABI:SPAN = or IF sym param 4 * GEN-FIELD + GEN-SYM! EXIT THEN
   shape CHILD-ABI:INDEX = IF sym param 4 * GEN-AT + GEN-SYM! THEN ;

\ The shape and param of the member whose generated word is SYM; false for
\ any other symbol.
: SYM-MEMBER ( n -- n n bool ) {: sym:n :}
   sym 0 <= IF 0 0 RES-FALSE EXIT THEN
   sym SYM-GEN {: gw:n :}
   gw GEN-ID {: id:n :}
   gw GEN-KIND GEN-AT = IF CHILD-ABI:INDEX id RES-TRUE EXIT THEN
   gw GEN-KIND GEN-FIELD = IF
      id PF-FLAGS@ PF-FLAG-BUFFER = IF CHILD-ABI:SPAN ELSE CHILD-ABI:FIELD THEN
      id RES-TRUE EXIT
   THEN
   0 0 RES-FALSE ;

;package

package TYPE-FIELD
EXPORT TFAM:PF-N@
EXPORT TFAM:PF-NO-VARIANT

public

: COUNT ( -- n ) PF-N@ ;
: NO-VARIANT ( -- n ) PF-NO-VARIANT ;

seal-package
;package

\ generated ADDRESS accessors (`DERIVE addr`):
\ one word per field plus AT / BYTES / CELLS, in the spellings and wordlists the
\ family's constructors use. A public family's accessors are new tails in its
\ reserved constructor package, which TFAM-CTOR-EXTEND? would otherwise reject,
\ and an undefine of one must answer E-CTOR-PROTECTED. This block follows the
\ field registry because a field tail is the member name. Only committed field
\ records are read, the range the generator reads, so a name asked about while the
\ declaration is provisional (MAKE/UNMAKE generation in the body phase) sees no
\ uncommitted record.
package TFAM
private

: TFAM-ADDR-FIELD-TAIL? ( str n -- bool ) {: s:str fam:n :}   \ tail names a COMMITTED field of fam
   fam TFAM-FLD-START@ {: fs:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      fs i + {: id:n :}
      id PF-N@ < IF
         id PF-NAME$ s STR:=CI IF RES-TRUE unloop EXIT THEN
      THEN
   loop RES-FALSE ;

: TFAM-ADDR-TAIL? ( str n -- bool ) {: s:str fam:n :}   \ member tail the FAMILY generates
   fam TFAM-DERIVE-ADDR? 0= IF RES-FALSE EXIT THEN
   s TFAM-ADDR-FIXED-TAIL? IF RES-TRUE EXIT THEN
   s fam TFAM-ADDR-FIELD-TAIL? ;

: TFAM-ADDR-AT? ( str n -- bool ) {: s:str id:n :}   \ split name = id-family accessor?
   TF-CW-HEAD$ id SUMV-CTOR-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   s TF-CW-TAIL$ id SUMV-FAM@ TFAM-ADDR-TAIL? ;

\ The private spelling carries no colon, so the member is recovered by deriving
\ each candidate spelling and comparing, as TFAM-PRIV-MEMBER? does.
: TFAM-ADDR-PRIV-FIXED? ( str n -- bool ) {: s:str fam:n :}
   s  fam TFAM-NAME$ s" at"    TF-CTOR-PRIV$ STR:=CI IF RES-TRUE EXIT THEN
   s  fam TFAM-NAME$ s" bytes" TF-CTOR-PRIV$ STR:=CI IF RES-TRUE EXIT THEN
   s  fam TFAM-NAME$ s" cells" TF-CTOR-PRIV$ STR:=CI ;

: TFAM-ADDR-PRIV-FIELD? ( str n -- bool ) {: s:str fam:n :}
   fam TFAM-FLD-START@ {: fs:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      fs i + {: id:n :}
      id PF-N@ < IF
         s  fam TFAM-NAME$ id PF-NAME$ TF-CTOR-PRIV$ STR:=CI IF RES-TRUE unloop EXIT THEN
      THEN
   loop RES-FALSE ;

: TFAM-ADDR-PRIV-AT? ( str n -- bool ) {: s:str id:n :}
   id SUMV-FAM@ {: fam:n :}
   fam TFAM-GEN-PUBLIC? IF RES-FALSE EXIT THEN
   fam TFAM-DERIVE-ADDR? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE$ fam TFAM-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   s fam TFAM-ADDR-PRIV-FIXED? IF RES-TRUE EXIT THEN
   s fam TFAM-ADDR-PRIV-FIELD? ;

\ Both spellings, over the variant records every addr family owns (a STRUCTURE with
\ fields always has its make/unmake pair; visiting a family twice is free).
: TFAM-ADDR-QUAL-FIND ( str -- n bool ) {: s:str :}
   0 BEGIN dup SUMV-N @ < WHILE
      {: j:n :}
      s j TFAM-ADDR-AT? IF j SUMV-FAM@ RES-TRUE EXIT THEN
      j 1 +
   REPEAT drop 0 RES-FALSE ;

: TFAM-ADDR-PRIV-FIND ( str -- n bool ) {: s:str :}
   0 BEGIN dup SUMV-N @ < WHILE
      {: j:n :}
      s j TFAM-ADDR-PRIV-AT? IF j SUMV-FAM@ RES-TRUE EXIT THEN
      j 1 +
   REPEAT drop 0 RES-FALSE ;

: TFAM-ADDR-FIND ( str -- n bool ) {: s:str :}   \ accessor family
   s TF-CW-SPLIT? IF s TFAM-ADDR-QUAL-FIND EXIT THEN
   s TFAM-ADDR-PRIV-FIND ;

\ A FIELD name is canonical, while the two public initialized members add a
\ final @ or !. Keep the suffix in its own buffer: TF-CTOR-PRIV$ builds into
\ TF-CTOR-BUF and must not overwrite its member argument.
TABLE-BASE TF-INIT-P
SCRATCH-VARIABLE TF-INIT-CAP     \ TF-INIT-P's room, in cells
: TF-INIT-TAIL ( -- ^u8 ) TF-INIT-P @ ;

: TFAM-INIT-MEMBER$ ( n bool -- str ) {: fid:n store:bool :}
   fid PF-NAME$ {: s:str :}
   TF-INIT-P TF-INIT-CAP  s STR:LEN CELL / 1 +  1 ARENA-ENTRIES-ENSURE
   s STR:LEN 0 ?do s STR:DATA i + c@ TF-UPPER-C TF-INIT-TAIL i + c! loop
   store IF 33 ELSE 64 THEN >U8 TF-INIT-TAIL s STR:LEN + c!
   TF-INIT-TAIL s STR:LEN 1 + >str ;

: TFAM-INIT-TAIL? ( str n -- bool ) {: s:str fam:n :}
   fam TFAM-DERIVE-INIT? 0= IF RES-FALSE EXIT THEN
   fam TFAM-FLD-START@ {: fs:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      fs i + {: fid:n :}
      fid PF-N@ < IF
         s fid RES-FALSE TFAM-INIT-MEMBER$ STR:=CI IF RES-TRUE unloop EXIT THEN
         s fid RES-TRUE TFAM-INIT-MEMBER$ STR:=CI IF RES-TRUE unloop EXIT THEN
      THEN
   loop RES-FALSE ;

: TFAM-INIT-QUAL-AT? ( str n -- bool ) {: s:str id:n :}
   id SUMV-FAM@ {: fam:n :}
   fam TFAM-GEN-PUBLIC? 0= IF RES-FALSE EXIT THEN
   TF-CW-HEAD$ id SUMV-CTOR-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   s TF-CW-TAIL$ fam TFAM-INIT-TAIL? ;

: TFAM-INIT-PRIV-AT? ( str n -- bool ) {: s:str id:n :}
   id SUMV-FAM@ {: fam:n :}
   fam TFAM-DERIVE-INIT? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   CHECKER-AUTH-PACKAGE$ fam TFAM-PKG-MATCH? 0= IF RES-FALSE EXIT THEN
   fam TFAM-FLD-START@ {: fs:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      fs i + {: fid:n :}
      fid PF-N@ < IF
         fam TFAM-GEN-PUBLIC? 0= IF
            s fam TFAM-NAME$ fid RES-FALSE TFAM-INIT-MEMBER$
               TF-CTOR-PRIV$ STR:=CI IF RES-TRUE unloop EXIT THEN
            s fam TFAM-NAME$ fid RES-TRUE TFAM-INIT-MEMBER$
               TF-CTOR-PRIV$ STR:=CI IF RES-TRUE unloop EXIT THEN
         THEN
      THEN
   loop RES-FALSE ;

: TFAM-INIT-QUAL-FIND ( str -- n bool ) {: s:str :}
   0 BEGIN dup SUMV-N @ < WHILE
      {: j:n :}
      s j TFAM-INIT-QUAL-AT? IF j SUMV-FAM@ RES-TRUE EXIT THEN
      j 1 +
   REPEAT drop 0 RES-FALSE ;

: TFAM-INIT-PRIV-FIND ( str -- n bool ) {: s:str :}
   0 BEGIN dup SUMV-N @ < WHILE
      {: j:n :}
      s j TFAM-INIT-PRIV-AT? IF j SUMV-FAM@ RES-TRUE EXIT THEN
      j 1 +
   REPEAT drop 0 RES-FALSE ;

: TFAM-INIT-FIND ( str -- n bool ) {: s:str :}
   s TF-CW-SPLIT? IF s TFAM-INIT-QUAL-FIND EXIT THEN
   s TFAM-INIT-PRIV-FIND ;

: TFAM-ADDR-FIND-INSTALL ( -- )
   [: dup TFAM-ADDR-FIND IF nip RES-TRUE EXIT THEN
      drop TFAM-INIT-FIND ;] is TFAM-ADDR-FIND-XT ;
TFAM-ADDR-FIND-INSTALL

;package

package TFAM
private

\ Conservative linearity for declaration and cast fences; FAMILY-OWNS counts an
\ instance exactly.
\ A pointer, a quotation and an argument its family holds only beneath `^` own nothing.
defer TFCL-NODE-XT ( n -- bool )
defer TFAM-BARE-MASK-FWD ( n -- n )   \ ( fam -- mask ) forward ref

: TFAM-CONCRETE-LINEAR-WALK? ( n -- bool ) {: fam:n :}
   fam TFAM-SUM? fam TFAM-ENUM? or {: sum:bool :}
   fam TFAM-PRODUCT?  sum fam TFAM-FLD-COUNT@ 0 > and  or IF
      0 BEGIN dup fam TFAM-FLD-COUNT@ < WHILE
         fam TFAM-FLD-START@ over + PF-REC@ PF.SCH @ SCHEMA-ROOT@ TFCL-NODE-XT IF drop RES-TRUE EXIT THEN
         1 +
      REPEAT drop
      RES-FALSE EXIT
   THEN
   sum IF
      0 BEGIN dup fam TFAM-VAR-COUNT@ < WHILE
         fam TFAM-VAR-START@ over + {: vid:n :}
         0 BEGIN dup vid SUMV-PAY-N < WHILE
            vid over SUMV-PAY-ROOT SCHEMA-ROOT@ TFCL-NODE-XT IF 2drop RES-TRUE EXIT THEN
            1 +
         REPEAT drop
         1 +
      REPEAT drop
   THEN
   RES-FALSE ;

\ A current memo answer is read in place, without growing the memo. It comes
\ before the reserved families' tests: no answer is stored for one, and each
\ is a new family when its variable names it.
: TFAM-CONCRETE-LINEAR? ( n -- bool )
   dup TFM-CAP @ < IF
      TFM-EPOCH @  over TFM-REC * TFM-P @ +
      TFM-LINEAR 2 * cells +  tuck @ =
      IF nip CELL + @ 0<> EXIT THEN drop
   THEN
   {: fam:n :}
   fam C2-MUT-FAM @ = IF RES-TRUE EXIT THEN
   fam C2-RECORDS-FAM @ = IF RES-TRUE EXIT THEN
   fam C2-READ-FAM @ = IF RES-FALSE EXIT THEN
   fam TFAM-CONCRETE-LINEAR-WALK? dup fam TFM-LINEAR TFM-FLAG! ;

: TFCL-NODE? ( n -- bool ) {: node:n :}
   node SCHEMA-CON? IF node SCHEMA-A@ CT-LINEAR? EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ C2-MUT-FAM @ = IF RES-TRUE EXIT THEN
      node SCHEMA-A@ C2-RECORDS-FAM @ = IF RES-TRUE EXIT THEN
      node SCHEMA-A@ C2-READ-FAM @ = IF RES-FALSE EXIT THEN
      node SCHEMA-C@ 0= IF 0 ELSE node SCHEMA-A@ TFAM-BARE-MASK-FWD THEN {: bare:n :}
      0 BEGIN dup node SCHEMA-C@ < WHILE
         1 over lshift bare and 0<> IF
            node SCHEMA-B@ over + SCHEMA-ROOT@ RECURSE IF drop RES-TRUE EXIT THEN
         THEN
         1 +
      REPEAT drop
      node SCHEMA-A@ TFAM-CONCRETE-LINEAR? EXIT
   THEN
   RES-FALSE ;

: TFCL-NODE-INSTALL ( -- )
   [: TFCL-NODE? ;] is TFCL-NODE-XT
   [: TFAM-CONCRETE-LINEAR? ;] is TFAM-CON-LIN-XT ;
TFCL-NODE-INSTALL

\ logical layout records, one per family that has a resolved physical layout.
0 cells constant LAY.FAM-OFF
1 cells constant LAY.POLICY-OFF
2 cells constant LAY.SIZE-OFF
3 cells constant LAY.ALIGN-OFF
4 cells constant LAY.TAGW-OFF

5 cells constant LAY-REC

: LAY.FAM ( ^a -- ^a ) LAY.FAM-OFF + ;
: LAY.POLICY ( ^a -- ^a ) LAY.POLICY-OFF + ;
: LAY.SIZE ( ^a -- ^a ) LAY.SIZE-OFF + ;
: LAY.ALIGN ( ^a -- ^a ) LAY.ALIGN-OFF + ;
: LAY.TAGW ( ^a -- ^a ) LAY.TAGW-OFF + ;


4 constant LAY-CAP-INIT
variable LAY-CAP-V   LAY-CAP-INIT LAY-CAP-V !
: LAY-CAP ( -- n ) LAY-CAP-V @ ;
create LAY-A-BOOT   LAY-CAP-INIT LAY-REC * allot
PERSISTED-TABLE-BASE LAY-A-P   LAY-A-BOOT LAY-A-P !
: LAY-BASE ( -- ^n ) LAY-A-P @ ;

variable LAY-N   0 LAY-N !

: LAY-GROW ( n -- ) {: need:n :}
   need LAY-CAP-V @ 2 * max {: nc:n :}
   LAY-A-P  LAY-CAP-V @ LAY-REC *  nc LAY-REC *  GROW
   nc LAY-CAP-V ! ;
: LAY-ENSURE ( -- )
   LAY-N @ LAY-CAP-V @ < IF exit THEN
   LAY-N @ 1 + LAY-GROW ;
: LAY-SCRUB ( n n -- ) {: lo:n hi:n :}    \ zero the layout records [lo,hi); see PF-SCRUB
   LAY-BASE  lo LAY-REC CELL / *  hi LAY-REC CELL / *  ARENA-CELLS-ZERO ;
: LAY-REC@ ( n -- ^n ) {: id:n :}
   id LAY-REC * LAY-BASE + ;

: LAY-FAM@ ( n -- n ) LAY-REC@ LAY.FAM @ ;
: LAY-POLICY@ ( n -- n ) LAY-REC@ LAY.POLICY @ ;
: LAY-SIZE@ ( n -- n ) LAY-REC@ LAY.SIZE @ ;
: LAY-ALIGN@ ( n -- n ) LAY-REC@ LAY.ALIGN @ ;
: LAY-TAGW@ ( n -- n ) LAY-REC@ LAY.TAGW @ ;

: LAY-FIND ( n -- n bool ) {: fam:n :}
   0 BEGIN dup LAY-N @ < WHILE
      {: i:n :}
      i LAY-FAM@ fam = IF i RES-TRUE EXIT THEN
      i 1 +
   REPEAT drop
   0 RES-FALSE ;

: LAY-ADD ( n n n n n -- n ) {: fam:n p:n sz:n al:n tw:n :}
   WRITE-WINDOW-CK
   fam LAY-FIND IF drop E-TFAM-DUP throw THEN drop   \ drop the id from FIND's (id-or-0 flag)
   LAY-ENSURE
   LAY-N @ {: id:n :}
   id 1 + LAY-N !
   id LAY-REC@ {: r:^ :}
   fam r LAY.FAM !   p r LAY.POLICY !   sz r LAY.SIZE !
   al r LAY.ALIGN !   tw r LAY.TAGW !
   id ;

\ packed memory ABI descriptor (TL-PACKED-TAG). packed keeps the stack width W
\ of stack-cell-tag and adds a memory descriptor for ABI-stable buffers. Payloads
\ are cell-kinded, so the only field packed narrows is the tag: a K-variant tag
\ is stored in the smallest of u8/u16/u32/cell holding [0,K). Payloads stay
\ CELL-wide (slot i at byte i*CELL), so SIZE/ALIGN/TAGW specify the ABI. The tag
\ sits after the payload, matching the stack order; SIZE is the aligned record
\ stride. These compute the descriptor for any family, independent of its
\ declared policy.

: PACKED-ALIGN-UP ( n n -- n ) {: v:n a:n :}   \ round v up to a multiple of pow2 a
   v a 1- + a 1- invert and ;

: PACKED-NARROW ( n -- n )   \ smallest byte width 1/2/4/8 holding tags [0,count); 0 if none
   {: count:n :}
   count 0 <= IF 0 EXIT THEN
   count 256 <= IF 1 EXIT THEN
   count 65536 <= IF 2 EXIT THEN
   count 1 32 lshift <= IF 4 EXIT THEN
   8 ;

: PACKED-TAGW ( n -- n ) {: fam:n :}   \ narrowed tag byte width (0 for tag-less products)
   fam TFAM-SUM? fam TFAM-ENUM? or 0= IF 0 EXIT THEN
   fam TFAM-VAR-COUNT@ PACKED-NARROW ;
: PACKED-ALIGN ( n n -- n ) {: pay:n tw:n :}   \ record alignment from payload bytes + tag width
   pay 0 > IF CELL EXIT THEN     \ any cell payload -> cell alignment
   tw 0 > IF tw EXIT THEN        \ tag-only -> tag alignment
   1 ;                           \ defensive empty -> byte

: PACKED-DESC ( n -- n n n ) {: fam:n :}   \ ( fam -- size align tagw ) packed ABI descriptor
   fam PACKED-TAGW {: tw:n :}
   fam TFAM-SLOTS@ CELL * {: pay:n :}
   pay tw PACKED-ALIGN {: al:n :}
   pay tw + al PACKED-ALIGN-UP  al  tw ;

\ The committed init field carries T's schema and stack width. Its field record is
\ canonical cell storage, while the value being initialized may have a narrower
\ packed memory descriptor.
: INIT-ELEM-LAYOUT? ( n -- n n bool ) {: term:n :}   \ T -> bytes, alignment, known?
   term T-RES {: elem:n :}
   elem TAG T-CON = IF CELL CELL RES-TRUE EXIT THEN
   elem TAG T-PARAM <> IF 0 0 RES-FALSE EXIT THEN
   elem PARAM>FAM {: fam:n :}
   fam C2-INIT-FAM @ = IF elem 1 PARAM>ARG RECURSE EXIT THEN
   fam TFAM-LAYOUT? 0= IF CELL CELL RES-TRUE EXIT THEN
   elem LAYOUT-WIDTH-OPEN? IF 0 0 RES-FALSE EXIT THEN
   fam TFAM-LAYOUT-POLICY@ TL-STACK-CELL-TAG = IF
      elem T-WIDTH CELL * CELL RES-TRUE EXIT
   THEN
   fam TFAM-LAYOUT-POLICY@ TL-PACKED-TAG <> IF 0 0 RES-FALSE EXIT THEN
   elem T-WIDTH fam TFAM-WIDTH@ <> IF 0 0 RES-FALSE EXIT THEN
   fam LAY-FIND IF
      dup LAY-SIZE@ swap LAY-ALIGN@ RES-TRUE
   ELSE drop 0 0 RES-FALSE THEN ;

\ --- storage size

create TFS-BOOT   TFW-INIT 2 * cells allot
PERSISTED-TABLE-BASE TFS-P   TFS-BOOT TFS-P !
variable TFS-CAP   TFW-INIT TFS-CAP !   \ frame entries TFS-P holds

\ Grown, never zeroed: every frame entry is written before it is read.
: TFS-ENSURE ( n -- ) {: need:n :}
   need TFS-CAP @ <= IF EXIT THEN
   need TFS-CAP @ 2 * max {: cap:n :}
   TFS-P  TFS-CAP @ 2 * cells  cap 2 * cells  GROW
   cap TFS-CAP ! ;

: TFS@ ( n -- n n ) {: idx:n :}
   idx 2 * cells TFS-P @ + @  idx 2 * 1 + cells TFS-P @ + @ ;
: TFS! ( n n n -- ) {: size:n align:n idx:n :}
   idx 1 + TFS-ENSURE
   size idx 2 * cells TFS-P @ + !
   align idx 2 * 1 + cells TFS-P @ + ! ;

\ The offset a field of size and alignment takes after the fields ending at
\ end, and their new end.
: LAY-FIELD ( n n n -- n n ) {: end:n size:n align:n :}
   end align PACKED-ALIGN-UP {: off:n :}
   off  off size + ;
\ The storage size of a record whose fields end at end.
: RECORD-BYTES ( n -- n ) CELL PACKED-ALIGN-UP ;

defer TFS-FAM ( n n n -- n n )   \ ( fam base top -- size align ) forward ref for a nested application

\ A slot the width never reads gets a placeholder: TFS-FAM reads a slot's storage
\ only where TFW-FAM reads its width.
: TFS-NODE ( n n n -- n n ) {: node:n base:n top:n :}   \ storage of one schema node under the frame [base, top)
   node SCHEMA-PARAM? IF base node SCHEMA-A@ + TFS@ EXIT THEN
   node SCHEMA-CON? IF node SCHEMA-A@ MK-CON UNSTALED-STORE EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: g:n :}
      node SCHEMA-B@ {: start:n :}
      node SCHEMA-C@ {: cnt:n :}
      cnt 0 ?do
         g i TFAM-WIDTH-SLOT-FWD IF
            start i + SCHEMA-ROOT@ base top cnt + TFW-NODE  top i + TFW!
            start i + SCHEMA-ROOT@ base top cnt + RECURSE  top i + TFS!
         ELSE
            1 top i + TFW!  CELL CELL top i + TFS!
         THEN
      loop
      g top top cnt + TFS-FAM EXIT
   THEN
   CELL CELL ;

: TFS-FIELD ( n n n -- n n ) {: id:n base:n top:n :}
   id PF-REC@ {: r:^ :}
   r PF.FLAGS @ PF-FLAG-BUFFER = IF r PF.CELLS @ CELL * CELL EXIT THEN
   r PF.SCH @ SCHEMA-ROOT@ base top TFS-NODE ;

: TFS-PRODUCT ( n n n -- n ) {: fam:n base:n top:n :}
   fam TFAM-FLD-START@ {: fs:n :}
   0
   fam TFAM-FLD-COUNT@ 0 ?do
      fs i + base top TFS-FIELD LAY-FIELD nip
   loop
   RECORD-BYTES ;

\ A closed product answers from its record, so a chain of closed records
\ holding one another costs no walk.
: TFS-FAM-IMPL ( n n n -- n n ) {: fam:n base:n top:n :}
   fam TFAM-PRODUCT? fam TFAM-BOXED-OR-NICHE? 0= and IF
      fam TFAM-ARITY@ 0= IF fam TFAM-BYTES@ CELL EXIT THEN
      fam base top TFS-PRODUCT CELL EXIT
   THEN
   fam base top TFW-FAM CELL * CELL ;
: TFS-FAM-INSTALL ( -- ) [: TFS-FAM-IMPL ;] is TFS-FAM ;
TFS-FAM-INSTALL

\ Storage of a schema node of fam at its declaration: each parameter one cell.
: TFAM-SCH-STORE ( n n -- n n ) {: fam:n node:n :}
   fam TFAM-ARITY@ {: ar:n :}
   ar 0 ?do 1 i TFW!  CELL CELL i TFS! loop
   node 0 ar TFS-NODE ;

\ A type argument's width, storage size and alignment from one walk of a
\ family instance's layout: two walks would double at every level of nesting.
: ARG-LAYOUT ( n -- n n n ) {: t:n :}
   t T-UNSTALE {: r:n :}
   r TAG T-PARAM = IF
      r PARAM>FAM 0 >= IF
         r TFAM-INST-LAYOUT-XT {: w:n size:n :}
         size 0 > IF w size CELL EXIT THEN
         w  w CELL *  CELL EXIT
      THEN
   THEN
   r UNSTALED-WIDTH  r UNSTALED-STORE ;

\ Every argument is measured before any frame entry is written: an argument's
\ layout re-enters these walks at entry 0.
: TERM-STORE-FRAME ( n n n -- ) {: term:n idx:n count:n :}
   idx count >= IF EXIT THEN
   term idx PARAM>ARG ARG-LAYOUT {: w:n size:n align:n :}
   term idx 1 + count RECURSE
   w idx TFW!  size align idx TFS! ;

: TFAM-INST-LAYOUT@ ( n -- n n ) {: term:n :}      \ instantiated width in stack cells and storage bytes of a resolved term, bytes 0 unless a product
   term PARAM>FAM {: fam:n :}
   fam TFAM-PRODUCT? 0= fam TFAM-BOXED-OR-NICHE? or IF term TFAM-INST-WIDTH@ 0 EXIT THEN
   fam TFAM-ARITY@ 0= IF fam TFAM-WIDTH@ fam TFAM-BYTES@ EXIT THEN
   term PARAM>ARGC {: count:n :}
   term 0 count TERM-STORE-FRAME
   fam 0 count TFW-FAM  fam 0 count TFS-PRODUCT ;

\ Whether an instance steps by its family's committed stride: a product's
\ storage size against the family's, any other family's width against its own.
: TFAM-INST-STRIDE? ( n -- bool ) {: term:n :}
   term PARAM>FAM {: fam:n :}
   fam TFAM-PRODUCT? 0= fam TFAM-BOXED-OR-NICHE? or IF
      term TFAM-INST-WIDTH@ fam TFAM-WIDTH@ = EXIT
   THEN
   fam TFAM-ARITY@ 0= IF RES-TRUE EXIT THEN
   term TFAM-INST-LAYOUT@ nip  fam TFAM-BYTES@ = ;

\ Field fid's byte offset and storage bytes in fam laid under the frame
\ [base, top).
: TFS-FIELD-AT ( n n n n -- n n ) {: fam:n fid:n base:n top:n :}
   0  fid fam TFAM-FLD-START@ ?do i base top TFS-FIELD LAY-FIELD nip loop
   fid base top TFS-FIELD {: size:n align:n :}
   size align LAY-FIELD drop  size ;

\ Field fid's byte offset and storage bytes in the resolved product term.
: TFAM-INST-FIELD@ ( n n -- n n ) {: term:n fid:n :}
   term PARAM>ARGC {: count:n :}
   term 0 count TERM-STORE-FRAME
   term PARAM>FAM fid 0 count TFS-FIELD-AT ;

\ A product's storage size its committed field rows give; 0 for any other kind.
: FAM-BYTES ( n -- n ) {: id:n :}
   id TFAM-PRODUCT? 0= IF 0 EXIT THEN
   0  id TFAM-FLD-START@ dup id TFAM-FLD-COUNT@ + swap ?do
      i PF-BYTE-OFF@ i PF-BYTES@ + max
   loop
   RECORD-BYTES ;

\ A retired family read from its type entry can be read again.
: ENTRIES-RETIRED ( n n -- ) {: lo:n hi:n :}
   hi lo ?do
      i TF-REC@ TF.ENTRY @ 0 <> IF -1 ENTRIES-PENDING ! THEN
   loop ;

: TFAM-RESET ( -- )
   0 GNX-RETIRE                          \ every generated name the pool holds is going
   0 TFX-READY !                         \ ... and every family record the tail index chains
   0 VNX-READY !                         \ ... and every record the variant tail index chains
   0 FVX-READY !                         \ ... and every record the field owner index chains
   TFM-EPOCH+                            \ ... and every family a memoized fact describes
   0 TFAM-N @ ENTRIES-RETIRED
   0 TFAM-N @ TF-SCRUB   0 TF-STR-U @ TF-STR-SCRUB   0 TF-PK-N @ TF-PK-SCRUB
   0 SUMV-N @ SUMV-SCRUB   0 PF-N @ PF-SCRUB   0 LAY-N @ LAY-SCRUB   \ scrub the records it retires
   0 TFAM-N !   0 TF-STR-U !   0 TF-PK-N !
   0 SUMV-N !   0 PF-N !   0 PF-COMMIT-N !   0 LAY-N !
   -1 FIELD-FAM !  -1 LOAN-FIELD-FAM ! ;
TFAM-RESET

\ The registry rewind: every caller that puts the family and variant stores or
\ the name pool back to an earlier mark goes through here. Three indexes chain
\ records by id (TFAM-FIND-IN's tail index, SUMV-FIND's and TF-CTOR-QUAL-FIND's
\ variant indexes) and GNX the generated names in the pool; a chained record whose
\ id is out of range is found by the next lookup, which reads past the store.
\ So records are unchained before the counters move.
\ The retired family, variant, param-kind and layout records and pool bytes are
\ scrubbed to zero, as PF-SCRUB does for field records, after the indexes pop: the
\ pops read the tail links and generated names the scrub clears.
\ Product-field records and schema nodes have marks of their own, which a caller
\ that owns them rewinds (field records after this, through PF-REWIND).
: TFAM-REWIND ( n n n n n -- ) {: tfamn:n stru:n pkn:n sumvn:n layn:n :}
   tfamn TFAM-N @ ENTRIES-RETIRED
   tfamn TFX-RETIRE                      \ unchain the records before their ids go out of range
   stru GNX-RETIRE                       \ and the generated names past the pool's mark
   sumvn VNX-RETIRE                      \ and the tail chains
   tfamn TFAM-N @ TF-SCRUB               \ then scrub the records this rewind retires
   sumvn SUMV-N @ SUMV-SCRUB
   pkn TF-PK-N @ TF-PK-SCRUB
   layn LAY-N @ LAY-SCRUB
   stru TF-STR-U @ TF-STR-SCRUB
   tfamn TFAM-N @ <> sumvn SUMV-N @ <> or IF TFM-EPOCH+ THEN
   tfamn TFAM-N !
   stru TF-STR-U !
   pkn TF-PK-N !
   sumvn SUMV-N !
   layn LAY-N ! ;

\ A family mark: the counts a scope's or a load's cut moves back. A count moved
\ back retires the records past it from PF-FIND and LAY-FIND, which scan [0,N).

0 cells constant TFRB.TFAMN-OFF
1 cells constant TFRB.STRU-OFF
2 cells constant TFRB.PKN-OFF
3 cells constant TFRB.SUMVN-OFF
4 cells constant TFRB.PFN-OFF
5 cells constant TFRB.LAYN-OFF
6 cells constant TFRB.PFCOMMITN-OFF

7 cells constant TF-RBF-REC
: TFRB.TFAMN ( ^a -- ^a ) TFRB.TFAMN-OFF + ;
: TFRB.STRU ( ^a -- ^a ) TFRB.STRU-OFF + ;
: TFRB.PKN ( ^a -- ^a ) TFRB.PKN-OFF + ;
: TFRB.SUMVN ( ^a -- ^a ) TFRB.SUMVN-OFF + ;
: TFRB.PFN ( ^a -- ^a ) TFRB.PFN-OFF + ;
: TFRB.LAYN ( ^a -- ^a ) TFRB.LAYN-OFF + ;
: TFRB.PFCOMMITN ( ^a -- ^a ) TFRB.PFCOMMITN-OFF + ;

\ The family stores' marks, a TF-RBF-REC at r.
: TF-MARK ( ^n -- ) {: r:^ :}
   TFAM-N @ r TFRB.TFAMN !
   TF-STR-U @ r TFRB.STRU !
   TF-PK-N @ r TFRB.PKN !
   SUMV-N @ r TFRB.SUMVN !
   PF-N @ r TFRB.PFN !
   LAY-N @ r TFRB.LAYN !
   PF-COMMIT-N @ r TFRB.PFCOMMITN ! ;

: TF-REWIND ( ^n -- ) {: r:^ :}
   r TFRB.TFAMN @  r TFRB.STRU @  r TFRB.PKN @  r TFRB.SUMVN @  r TFRB.LAYN @
   TFAM-REWIND                        \ retires the three indexes, then moves the counters
   r TFRB.PFN @ r TFRB.PFCOMMITN @ PF-REWIND ;   \ the field records added since the mark

: REG-EXT-AOT-INSTALL ( -- )
   [: TFAM-NAME$ ;] is REG-EXT-AOT-FAMILY-NAME-XT ;
REG-EXT-AOT-INSTALL

variable VIEW-FIELD-BASE

\ str is a native two-cell product, base address below byte length; it
\ publishes no constructor, destructor or field accessor. It is declared first,
\ so its id is 0, the STR-FAM checker.f states before any family exists.
: REGISTER-STR ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" str" 0 TK-PRODUCT TFAM-DECL drop
   TYPE-FIELD:COUNT VIEW-FIELD-BASE !
   STR-FAM TYPE-FIELD:NO-VARIANT s" base"
      CC-U8 SCHEMA-CON SCHEMA-PTR SCHEMA-FIELD-ROOT
      0 1 0 CELL CELL PF-FLAGS-NONE PF-ADD
   STR-FAM TYPE-FIELD:NO-VARIANT s" len"
      CC-N SCHEMA-CON SCHEMA-FIELD-ROOT
      1 1 CELL CELL CELL PF-FLAGS-NONE PF-ADD
   PF-COMMIT
   STR-FAM VIEW-FIELD-BASE @ 2 TFAM-FLD-RANGE!
   STR-FAM 2 TFAM-SLOTS!
   STR-FAM STR-FAM FAM-BYTES TFAM-BYTES! ;
REGISTER-STR

\ Built-in parametric cell families: the parser's parametric type constructors.
\ Each is public and global (empty package), so a bare `span<...>` resolves
\ through TFAM-RESOLVE from any scope. Registration runs at prefix load in every
\ context (preverify parent and runtime child), so both see identical families.

: TFAM-REG-CELL ( str n -- )
   {: ns:str ar:n :}
   s" " CHECKER-PACKAGE-PUBLIC ns ar TK-CELL TFAM-DECL drop ;

\ `ptr<space,elem>` is a parametric pointer (T-PARAM, resolved here); the plain
\ pointer is `^elem` (MK-PTR, checker.f SIG-TYPE), and a `ptr` without `<` names
\ no type. Registered arity 2 matches every `ptr<...>` in the tree.
s" ptr"        2 TFAM-REG-CELL
s" span"       3 TFAM-REG-CELL
s" vspan"      3 TFAM-REG-CELL   \ global span with a proven 16-byte base alignment
s" matrix"     4 TFAM-REG-CELL
s" gridctx"    3 TFAM-REG-CELL
s" fanctx"     3 TFAM-REG-CELL
s" idxctx"     4 TFAM-REG-CELL
s" uniqidxctx" 4 TFAM-REG-CELL
s" coopctx"    3 TFAM-REG-CELL
s" rowctx"     3 TFAM-REG-CELL
s" tile"       3 TFAM-REG-CELL
s" vtile"      3 TFAM-REG-CELL   \ vec4 lane tile, distinct from scalar tile<>
s" acc"        3 TFAM-REG-CELL
s" mmctx"      3 TFAM-REG-CELL
\ Pipelined register-blocked GEMM tiles: <t elem, b block, l layout-atom, w mask,
\ p parity var> on the staged families; <t, b, g micro-geometry atom, w> on the
\ micro-tile accumulator.
s" mmstage"    5 TFAM-REG-CELL   \ READY current-parity staged As+Bs tile-pair
s" mmaslice"   5 TFAM-REG-CELL   \ strided A slice of a stage (scalar loads only)
s" mmbslice"   5 TFAM-REG-CELL   \ contiguous 16B-proven B slice (v4 loads legal)
s" mmafrag"    5 TFAM-REG-CELL   \ A operand fragment (4 regs, one k column)
s" mmbfrag"    5 TFAM-REG-CELL   \ B operand fragment (4 regs, one vec4 row)
s" mmracc"     4 TFAM-REG-CELL   \ register-blocked micro-tile accumulator
\ cp.async pipeline-slot typestate: a staged-buffer slot threads pending<p> ->
\ committed<p> -> ready<p> (p = symbolic buffer parity). Distinct families make
\ read-before-wait, missing-commit, double-wait and parity mismatch type errors.
s" cpp-pending"   1 TFAM-REG-CELL   \ issued: cp.async copies in flight, not yet committed
s" cpp-committed" 1 TFAM-REG-CELL   \ commit_group closed, wait_group + bar.sync not yet done
s" cpp-ready"     1 TFAM-REG-CELL   \ waited + bar.sync fenced: the staged tile is block-visible
s" attnctx"    3 TFAM-REG-CELL
s" attnacc"    3 TFAM-REG-CELL
s" attn-stage-q"       0 TFAM-REG-CELL
s" attn-stage-score"   0 TFAM-REG-CELL
s" attn-stage-softmax" 0 TFAM-REG-CELL
s" attn-stage-output"  0 TFAM-REG-CELL
s" attn-stage-done"    0 TFAM-REG-CELL
s" uniform"    1 TFAM-REG-CELL
s" rowidx"     1 TFAM-REG-CELL
\ Extent roles (docs/design.md "Type substrate"). `extprod<free,inner>` is an
\ ordered arity-2 product: ix<extprod<extb,extt>> types a folded (B,T) row and
\ ordinary unification rejects a swapped or mismatched factor. A value of
\ redx<e> is an axis marked for summation; checker.f EXT-REDX-BAD-ARG? at
\ SIG-END-PARAM rejects redx over a free factor. A value of ix<e> is one cell
\ indexing extent e. The three register together in the core: the retype
\ ix<e> -> redx<e> (src/lib/type/extent-role.f `>RED`) introduces redx.
s" ix"         1 TFAM-REG-CELL
s" extprod"    2 TFAM-REG-CELL
s" redx"       1 TFAM-REG-CELL

\ The tile/uniform family ids go into the checker's barrier-uniformity cells
\ (declared in checker.f). A collective typed ( tile<..> -- uniform<..> ) emits
\ bar.sync and is sound only under block-uniform control (checker.f
\ PTX-BARRIER-ROWS?/BARRIER-CUR?). Runs in every load context, so the parent
\ verifier and runtime child agree.

: PTX-FAM-ID ( str -- n )   \ resolve a GLOBAL family name to its id (0 if none)
   {: ns:str :}
   s" " ns TFAM-FIND-IN IF ELSE drop 0 THEN ;
s" tile"    PTX-FAM-ID PTX-TILE-FAM !
s" uniform" PTX-FAM-ID PTX-UNIFORM-FAM !
\ The WAIT step ( cpp-committed<p> -- cpp-ready<p> ) retires the copy group and
\ fences it with bar.sync: a WAIT under divergent control is not block-uniform
\ and is rejected (checker.f PTX-CPWAIT-ROWS?/BARRIER-CUR?).
s" cpp-committed" PTX-FAM-ID PTX-CPCOMMITTED-FAM !
s" cpp-ready"     PTX-FAM-ID PTX-CPREADY-FAM !
\ Extent-role ids for the checker's role cells (declared in checker.f):
\ SIG-END-PARAM reads EXT-REDX-FAM to gate forming redx<..>, and EXT-PROD-FAM
\ to reject contracting a whole product.
s" extprod" PTX-FAM-ID EXT-PROD-FAM !
s" redx"    PTX-FAM-ID EXT-REDX-FAM !

\ Internal VREC field constructor: arity 3, PRIVATE in reserved package "@" (not a
\ spellable user package) so it never resolves from user signatures, while every
\ field<...> term still carries this reserved family-id for identity comparison.
s" @" CHECKER-PACKAGE-PRIVATE s" field" 3 TK-CELL TFAM-DECL FIELD-FAM !
\ Region provenance for an exclusive initialized-field loan. The second
\ argument is the existing committed field descriptor, and the first is the
\ parent's allocation region; neither the constructor nor its spelling is
\ available to a user signature.
s" @" CHECKER-PACKAGE-PRIVATE s" loan-field" 2 TK-CELL TFAM-DECL LOAN-FIELD-FAM !
LOAN-FIELD-FAM @ 0 PK-REGION TFAM-PK!
LOAN-FIELD-FAM @ 1 PK-TYPE TFAM-PK!

\ C2's shared and exclusive views have the same address-and-bound stack layout.
\ They are family records rather than STRUCTURE declarations: no constructor,
\ destructor, or address accessor is published. The fields describe their ABI
\ for width-aware transport and image replay; checked code cannot project them.
variable READ-FAM
variable MUT-FAM
variable INIT-FAM
variable RECORDS-FAM
variable STOW-FAM

: REGISTER-VIEW-FIELDS ( n -- ) {: fam:n :}
   TYPE-FIELD:COUNT VIEW-FIELD-BASE !
   fam TYPE-FIELD:NO-VARIANT s" base"
      CC-U8 SCHEMA-CON SCHEMA-PTR SCHEMA-FIELD-ROOT
      0 1 0 CELL CELL PF-FLAGS-NONE PF-ADD
   fam TYPE-FIELD:NO-VARIANT s" bound"
      CC-LEN SCHEMA-CON SCHEMA-FIELD-ROOT
      1 1 CELL CELL CELL PF-FLAGS-NONE PF-ADD
   PF-COMMIT
   fam VIEW-FIELD-BASE @ 2 TFAM-FLD-RANGE!
   fam 2 TFAM-SLOTS!
   fam fam FAM-BYTES TFAM-BYTES! ;

: REGISTER-READ-VIEW ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" read-view" 3 TK-PRODUCT TFAM-DECL READ-FAM !
   READ-FAM @ C2-READ-FAM !
   READ-FAM @ 0 PK-SCOPE TFAM-PK!
   READ-FAM @ 1 PK-SCOPE TFAM-PK!
   READ-FAM @ 2 PK-TYPE TFAM-PK!
   READ-FAM @ REGISTER-VIEW-FIELDS ;

: REGISTER-MUT-VIEW ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" mut-view" 4 TK-PRODUCT TFAM-DECL MUT-FAM !
   MUT-FAM @ C2-MUT-FAM !
   MUT-FAM @ 0 PK-SCOPE TFAM-PK!
   MUT-FAM @ 1 PK-SCOPE TFAM-PK!
   MUT-FAM @ 2 PK-REGION TFAM-PK!
   MUT-FAM @ 3 PK-TYPE TFAM-PK!
   MUT-FAM @ REGISTER-VIEW-FIELDS ;

\ `root<a>`: the region of the view WITH-MUT lends, over its allocation region
\ `a`, so only that view's base reaches C2-MEM:BIND.
: REGISTER-ROOT ( -- )
   s" C2-MEM" CHECKER-PACKAGE-PUBLIC s" root" 1 TK-CELL TFAM-DECL C2-ROOT-FAM !
   C2-ROOT-FAM @ 0 PK-REGION TFAM-PK! ;

\ A reserved initialized element is a nominal product with one transparent
\ payload schema. The field is metadata only: no make/unmake, derive, field
\ accessor, or raw address operation is generated for this family.
: REGISTER-INIT ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" init" 2 TK-PRODUCT TFAM-DECL INIT-FAM !
   INIT-FAM @ C2-INIT-FAM !
   INIT-FAM @ 0 PK-SCOPE TFAM-PK!
   INIT-FAM @ 1 PK-TYPE TFAM-PK!
   TYPE-FIELD:COUNT VIEW-FIELD-BASE !
   INIT-FAM @ TYPE-FIELD:NO-VARIANT s" value"
      1 SCHEMA-PARAM SCHEMA-FIELD-ROOT
      0 1 0 CELL CELL PF-FLAGS-NONE PF-ADD
   PF-COMMIT
   INIT-FAM @ VIEW-FIELD-BASE @ 1 TFAM-FLD-RANGE!
   INIT-FAM @ 1 TFAM-SLOTS!
   INIT-FAM @ INIT-FAM @ FAM-BYTES TFAM-BYTES! ;

\ `SPAN:span<a>`: a base `^a` below a reach in bytes.
: REGISTER-SPAN ( -- )
   s" SPAN" CHECKER-PACKAGE-PUBLIC s" span" 1 TK-PRODUCT TFAM-DECL
   dup SPAN-FAM ! {: fam:n :}
   TYPE-FIELD:COUNT VIEW-FIELD-BASE !
   fam TYPE-FIELD:NO-VARIANT s" base"
      0 SCHEMA-PARAM SCHEMA-PTR SCHEMA-FIELD-ROOT
      0 1 0 CELL CELL PF-FLAGS-NONE PF-ADD
   fam TYPE-FIELD:NO-VARIANT s" len"
      CC-N SCHEMA-CON SCHEMA-FIELD-ROOT
      1 1 CELL CELL CELL PF-FLAGS-NONE PF-ADD
   PF-COMMIT
   fam VIEW-FIELD-BASE @ 2 TFAM-FLD-RANGE!
   fam 2 TFAM-SLOTS!
   fam fam FAM-BYTES TFAM-BYTES! ;

\ `width<t>`: one cell holding the bytes t takes in storage. Its slot is
\ PK-TYPE, so t may be a type of any width, a record's included.
: REGISTER-WIDTH ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" width" 1 TK-CELL TFAM-DECL WIDTH-FAM !
   WIDTH-FAM @ 0 PK-TYPE TFAM-PK! ;

\ `width-in<q,t>`: the bytes of a t open in type variables, q the first, the
\ region an allocation of t takes. Slot 0 keeps the default kind, PK-CELL.
: REGISTER-WIDTH-IN ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" width-in" 2 TK-CELL TFAM-DECL WIDTH-IN-FAM !
   WIDTH-IN-FAM @ 1 PK-TYPE TFAM-PK! ;

\ `EFFECT:type`: a definer's type value, a handle to a transient schema node
\ the checker made, which no storage holds.
: REGISTER-EFFECT-TYPE ( -- )
   s" EFFECT" CHECKER-PACKAGE-PUBLIC s" type" 0 TK-CELL TFAM-DECL
   EFFECT-TYPE-FAM ! ;


: REGISTER-RECORDS ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" records" 4 TK-PRODUCT TFAM-DECL RECORDS-FAM !
   RECORDS-FAM @ C2-RECORDS-FAM !
   RECORDS-FAM @ 0 PK-SCOPE TFAM-PK!
   RECORDS-FAM @ 1 PK-SCOPE TFAM-PK!
   RECORDS-FAM @ 2 PK-REGION TFAM-PK!
   RECORDS-FAM @ 3 PK-TYPE TFAM-PK!
   RECORDS-FAM @ REGISTER-VIEW-FIELDS ;

\ The runtime's three machine descriptors form one private value.
: REGISTER-STOW ( -- )
   s" C2-MEM" CHECKER-PACKAGE-PRIVATE s" stow-layout" 0 TK-PRODUCT TFAM-DECL STOW-FAM !
   STOW-FAM @ C2-STOW-FAM !
   TYPE-FIELD:COUNT VIEW-FIELD-BASE !
   STOW-FAM @ TYPE-FIELD:NO-VARIANT s" width"
      CC-N SCHEMA-CON SCHEMA-FIELD-ROOT
      0 1 0 CELL CELL PF-FLAGS-NONE PF-ADD
   STOW-FAM @ TYPE-FIELD:NO-VARIANT s" bytes"
      CC-N SCHEMA-CON SCHEMA-FIELD-ROOT
      1 1 CELL CELL CELL PF-FLAGS-NONE PF-ADD
   STOW-FAM @ TYPE-FIELD:NO-VARIANT s" alignment"
      CC-N SCHEMA-CON SCHEMA-FIELD-ROOT
      2 1 2 CELL * CELL CELL PF-FLAGS-NONE PF-ADD
   PF-COMMIT
   STOW-FAM @ VIEW-FIELD-BASE @ 3 TFAM-FLD-RANGE!
   STOW-FAM @ 3 TFAM-SLOTS!
   STOW-FAM @ STOW-FAM @ FAM-BYTES TFAM-BYTES! ;

\ `nullable<a>`: one cell, the address of an `a` (some) or zero (none), so
\ zero-filled storage reads as none. Built in, so every file may name it.
: REGISTER-NULLABLE ( -- )
   s" " CHECKER-PACKAGE-PUBLIC s" nullable" 1 TK-SUM TFAM-DECL
   dup NULLABLE-FAM ! {: fam:n :}
   fam TL-NICHE TFAM-LAYOUT!
   SUMV-N @ {: vstart:n :}
   TYPE-FIELD:COUNT {: fstart:n :}
   fam s" none" 0 0 0 0 SUMV-ADD drop
   fam s" some" 1 0 0 0 SUMV-ADD {: some:n :}
   fam some s" value"
      0 SCHEMA-PARAM SCHEMA-PTR SCHEMA-FIELD-ROOT
      0 1 0 CELL CELL PF-FLAGS-NONE PF-ADD
   PF-COMMIT
   fam vstart 2 TFAM-VAR-RANGE!
   fam fstart 1 TFAM-FLD-RANGE!
   fam 1 TFAM-SLOTS! ;

REGISTER-READ-VIEW
REGISTER-MUT-VIEW
REGISTER-INIT
REGISTER-SPAN
REGISTER-WIDTH
REGISTER-WIDTH-IN
REGISTER-EFFECT-TYPE
REGISTER-RECORDS
REGISTER-STOW
REGISTER-ROOT
REGISTER-NULLABLE

\ --- type entries. Inside a build each family a file declares gets a record,
\ its type entry, named `pkg:tail` (a global's `tail`) in the program's types
\ wordlist BOOT:TYPES-WL; its facts text is the family's records written out
\ (ENTRY-TEXT$). A lookup that misses reads the entry into the registry
\ (TFAM-FIND). A declaration first reads every entry the registry lacks
\ (READ-PENDING): a read inside one would land among its own records.
\
\ The text is tokens split by one blank, `-` for an empty name, a family
\ written `pkg:tail`:
\   kind vis arity pk... layout derive opaque at-sym
\   ndeps family...   (every other family its schemas name, read first)
\   nvar (name tag paycells ctor-pkg ctor-sym nroots node...)...
\   nfld (name variant slot cells byte-off bytes align flags accessor-sym node)...
\   nlay (policy size align tagw)...
\ A ctor-sym, at-sym or accessor-sym is `-` or `vis pkg tail`; a field's variant is its ordinal, -1
\ for none. A node is `P index`, `C con`, `* node`, `A family count node...`,
\ `Q hasr node node node node`, `R count node...`, or `B mask count node...` for
\ a row whose elements `&` marks, mask counted from its top element.

\ The word every type entry's record binds as its code. A type entry lives in
\ the types wordlist, which no search order holds, so nothing runs one.
: TYPE-WORD ( -- ) ;

: ENTRY? ( n -- bool ) TF-REC@ TF.ENTRY @ 0 <> ;
\ Family id's type entry is record ix.
: ENTRY! ( n n -- ) {: id:n ix:n :} ix 1 + id TF-REC@ TF.ENTRY ! ;
\ The linker made a type entry the registry lacks.
: ENTRY-LINKED ( -- ) -1 ENTRIES-PENDING ! ;

TABLE-BASE ET-BUF   SCRATCH-VARIABLE ET-CAP   variable ET-N    \ the text being written
TABLE-BASE EN-BUF   SCRATCH-VARIABLE EN-CAP   variable EN-N    \ an entry's name
TABLE-BASE ED-BUF   SCRATCH-VARIABLE ED-CAP   variable ED-N    \ a family's dependencies
TABLE-BASE ES-BUF   SCRATCH-VARIABLE ES-CAP   variable ES-N    \ schema nodes read, not yet rooted
create ET-CH 8 allot

\ Appends s to the byte store pv, whose length cell is nv.
: ENTRY-S, ( str ^^u8 ^n ^n -- )
   {: s:str pv:^ capv:^ nv:^ :}
   pv capv  nv @ s STR:LEN +  ARENA-BYTES-ENSURE
   s STR:LEN 0 ?do s STR:DATA i + c@  pv @ nv @ i + +  c! loop
   nv @ s STR:LEN + nv ! ;

: ET-S, ( str -- ) ET-BUF ET-CAP ET-N ENTRY-S, ;
: ET-C, ( n -- ) >U8 ET-CH c!  ET-CH 1 >str ET-S, ;
: ET-SEP ( -- ) ET-N @ 0 <> IF 32 ET-C, THEN ;


: ET-DIGITS ( n -- ) {: m:n :}
   m 1 rshift 5 / {: q:n :}
   q 0 > IF q recurse THEN
   m q 10 * - 48 + ET-C, ;


\ Writes every cell: a negative n as `-` and its magnitude, which ET-DIGITS
\ reads unsigned, so MIN-INT's is 2^63.
: ET-NUM ( n -- ) {: v:n :}
   ET-SEP
   v 0 < IF 45 ET-C,  v negate ET-DIGITS EXIT THEN
   v ET-DIGITS ;


: ET-NAME ( str -- ) {: s:str :}
   ET-SEP
   s STR:LEN 0= IF 45 ET-C, EXIT THEN
   s ET-S, ;


: ET-FAM ( n -- ) {: id:n :}
   ET-SEP
   id TFAM-PKG$ {: p:str :}
   p STR:LEN 0 <> IF p ET-S,  58 ET-C, THEN
   id TFAM-NAME$ ET-S, ;


: EN-NAME ( str str -- str ) {: ps:str ns:str :}
   0 EN-N !
   ps STR:LEN 0 <> IF
      ps EN-BUF EN-CAP EN-N ENTRY-S,
      EN-BUF @ EN-N @ TF-UPPER
      s" :" EN-BUF EN-CAP EN-N ENTRY-S,
   THEN
   ns EN-BUF EN-CAP EN-N ENTRY-S,
   EN-BUF @ EN-N @ >str ;


: ED-HAS? ( n -- bool ) {: fam:n :}
   ED-N @ 0 ?do
      ED-BUF @ i cells + @ fam = IF RES-TRUE unloop EXIT THEN
   loop
   RES-FALSE ;


: ED-ADD ( n n -- ) {: fam:n self:n :}
   fam self = IF EXIT THEN
   fam ED-HAS? IF EXIT THEN
   ED-BUF ED-CAP ED-N @ 1 + cells ARENA-BYTES-ENSURE
   fam ED-BUF @ ED-N @ cells + !
   ED-N @ 1 + ED-N ! ;


\ Adds the families schema node names, but self.
: ED-NODE ( n n -- ) {: node:n self:n :}
   node SCHEMA-TAG@ {: tag:n :}
   tag SCH-PTR = IF node SCHEMA-A@ self recurse EXIT THEN
   tag SCH-APP = IF
      node SCHEMA-A@ self ED-ADD
      node SCHEMA-C@ 0 ?do node SCHEMA-B@ i + SCHEMA-ROOT@ self recurse loop EXIT
   THEN
   tag SCH-QUOT = IF
      node SCHEMA-C@ 0 ?do node SCHEMA-B@ i + SCHEMA-ROOT@ self recurse loop EXIT
   THEN
   tag SCH-ROW = IF
      node SCHEMA-B@ 0 ?do node SCHEMA-A@ i + SCHEMA-ROOT@ self recurse loop
   THEN ;


: ED-VARIANT ( n n -- ) {: v:n self:n :}
   v SUMV-SCH-COUNT@ 0 ?do v SUMV-SCH-START@ i + SCHEMA-ROOT@ self ED-NODE loop ;


: ED-COLLECT ( n -- ) {: id:n :}
   0 ED-N !
   id TFAM-VAR-COUNT@ 0 ?do id TFAM-VAR-START@ i + id ED-VARIANT loop
   id TFAM-FLD-COUNT@ 0 ?do
      id TFAM-FLD-START@ i + PF-SCH@ SCHEMA-ROOT@ id ED-NODE
   loop ;


: ET-NODE ( n -- ) {: node:n :}
   node SCHEMA-TAG@ {: tag:n :}
   tag SCH-PARAM = IF s" P" ET-NAME node SCHEMA-A@ ET-NUM EXIT THEN
   tag SCH-CON = IF s" C" ET-NAME node SCHEMA-A@ CT-NAME$ ET-NAME EXIT THEN
   tag SCH-PTR = IF s" *" ET-NAME node SCHEMA-A@ recurse EXIT THEN
   tag SCH-APP = IF
      s" A" ET-NAME node SCHEMA-A@ ET-FAM node SCHEMA-C@ ET-NUM
      node SCHEMA-C@ 0 ?do node SCHEMA-B@ i + SCHEMA-ROOT@ recurse loop EXIT
   THEN
   tag SCH-QUOT = IF
      s" Q" ET-NAME node SCHEMA-A@ ET-NUM
      node SCHEMA-C@ 0 ?do node SCHEMA-B@ i + SCHEMA-ROOT@ recurse loop EXIT
   THEN
   tag SCH-ROW = IF
      \ A row with borrowed marks is a `B` row, its mask before its count.
      node SCHEMA-ROW-LENT@ {: lent:n :}
      lent 0= IF s" R" ET-NAME ELSE s" B" ET-NAME lent ET-NUM THEN
      node SCHEMA-B@ ET-NUM
      node SCHEMA-B@ 0 ?do node SCHEMA-A@ i + SCHEMA-ROOT@ recurse loop EXIT
   THEN
   s" tfam: type entry of a bad schema node" EXIT-STATUS:INTERNAL die ;


\ Name cell v as `vis pkg tail`, `-` for none.
: ET-GEN ( n -- ) {: v:n :}
   v 0= IF s" " ET-NAME EXIT THEN
   v GEN-NAME$ {: p:str vis:n t:str :}
   vis ET-NUM  p ET-NAME  t ET-NAME ;


: ET-VARIANT ( n -- ) {: v:n :}
   v SUMV-NAME$ ET-NAME  v SUMV-TAG@ ET-NUM  v SUMV-RAW-PAYCELLS@ ET-NUM
   v SUMV-CTOR-PKG$ ET-NAME  v SUMV-REC@ SV.CTOR-NAME @ ET-GEN
   v SUMV-SCH-COUNT@ ET-NUM
   v SUMV-SCH-COUNT@ 0 ?do v SUMV-SCH-START@ i + SCHEMA-ROOT@ ET-NODE loop ;


: ET-FIELD ( n n -- ) {: f:n vstart:n :}
   f PF-NAME$ ET-NAME
   f PF-VAR@ dup PF-NO-VARIANT = IF ELSE vstart - THEN ET-NUM
   f PF-SLOT@ ET-NUM  f PF-CELLS@ ET-NUM  f PF-BYTE-OFF@ ET-NUM
   f PF-BYTES@ ET-NUM  f PF-ALIGN@ ET-NUM  f PF-FLAGS@ ET-NUM
   f PF-REC@ PF.ACCESSOR-NAME @ ET-GEN
   f PF-SCH@ SCHEMA-ROOT@ ET-NODE ;


: ET-LAY ( n -- ) {: l:n :}
   l LAY-POLICY@ ET-NUM  l LAY-SIZE@ ET-NUM  l LAY-ALIGN@ ET-NUM  l LAY-TAGW@ ET-NUM ;

\ Family id's entry name.
: ENTRY-NAME$ ( n -- str ) {: id:n :} id TFAM-PKG$ id TFAM-NAME$ EN-NAME ;


\ Family id's records as its entry's text, held until the next text is written.
: ENTRY-TEXT$ ( n -- str ) {: id:n :}
   id ED-COLLECT
   0 ET-N !
   id TFAM-KIND@ ET-NUM  id TFAM-VIS@ ET-NUM  id TFAM-ARITY@ ET-NUM
   id TFAM-ARITY@ 0 ?do id i TFAM-PK@ ET-NUM loop
   id TFAM-LAYOUT-POLICY@ ET-NUM
   id TFAM-DERIVE@ ET-NUM  id TF-REC@ TF.OPAQUE @ ET-NUM
   id TF-REC@ TF.AT-NAME @ ET-GEN
   ED-N @ ET-NUM
   ED-N @ 0 ?do ED-BUF @ i cells + @ ET-FAM loop
   id TFAM-VAR-COUNT@ ET-NUM
   id TFAM-VAR-COUNT@ 0 ?do id TFAM-VAR-START@ i + ET-VARIANT loop
   id TFAM-FLD-COUNT@ ET-NUM
   id TFAM-FLD-COUNT@ 0 ?do id TFAM-FLD-START@ i + id TFAM-VAR-START@ ET-FIELD loop
   id LAY-FIND IF 1 ET-NUM ET-LAY ELSE drop 0 ET-NUM THEN
   ET-BUF @ ET-N @ >str ;

PTR-VARIABLE ER-P   variable ER-U          \ the rest of the text being read

\ The index of the last ':' in a name, -1 for none.
: LAST-COLON ( str -- n ) {: s:str :}
   -1 0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@ 58 = IF drop i THEN
      i 1 +
   REPEAT drop ;


\ `pkg:tail` as package and tail, split at the last colon; a bare tail is
\ package "". False for an edge colon.
: SPLIT-NAME ( str -- str str bool ) {: s:str :}
   s LAST-COLON {: c:n :}
   c 0 < IF s STR:DATA 0 >str s RES-TRUE EXIT THEN
   c 0 = c s STR:LEN 1 - = or IF s STR:DATA 0 >str s RES-FALSE EXIT THEN
   s STR:DATA c >str  s STR:DATA c + 1 +  s STR:LEN c - 1 - >str  RES-TRUE ;


\ The bytes before the first blank.
: ER-LEN ( str -- n ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE
      dup s STR:DATA + c@ 32 = IF EXIT THEN
      1 +
   REPEAT ;


: ER-TOKEN ( -- str )
   ER-P @ ER-U @ {: a:^ u:n :}
   a u >str ER-LEN {: k:n :}
   k u < IF a k + 1 + ER-P !  u k - 1 - ER-U !
   ELSE a u + ER-P !  0 ER-U ! THEN
   a k >str ;


: ER-DIGITS ( str -- n ) {: s:str :}
   0 0 BEGIN dup s STR:LEN < WHILE
      {: acc:n i:n :}
      s STR:DATA i + c@ 48 - {: d:n :}
      acc 10 * d +  i 1 +
   REPEAT drop ;


\ A decimal cell, with a leading - when negative.
: ER-INT ( str -- n ) {: s:str :}
   s STR:DATA c@ 45 = IF s STR:DATA 1 + s STR:LEN 1 - >str ER-DIGITS negate EXIT THEN
   s ER-DIGITS ;
: ER-NUM ( -- n ) ER-TOKEN ER-INT ;


: ER-NAME$ ( -- str )
   ER-TOKEN {: s:str :}
   s STR:LEN 1 = IF s STR:DATA c@ 45 = IF s STR:DATA 0 >str EXIT THEN THEN
   s ;


\ A family the registry holds, by its exact name.
: ER-FAM ( -- n )
   ER-TOKEN SPLIT-NAME drop TFAM-FIND-IN drop ;


: ES-PUSH ( n -- ) {: node:n :}
   ES-BUF ES-CAP ES-N @ 1 + cells ARENA-BYTES-ENSURE
   node ES-BUF @ ES-N @ cells + !
   ES-N @ 1 + ES-N ! ;
: ES@ ( n -- n ) {: k:n :} ES-BUF @ k cells + @ ;


\ Roots the nodes staged from mark on, contiguously, and unstages them.
: ES-ROOTS ( n -- n ) {: mark:n :}
   SCHEMA-ROOT-N@ {: start:n :}
   ES-N @ mark ?do i ES@ SCHEMA-ROOT+ drop loop
   mark ES-N !
   start ;


\ A node's children are built and staged before its own roots are pushed, so
\ each node's roots stay contiguous.
: ER-NODE ( -- n )
   ER-TOKEN STR:DATA c@ {: c:n :}
   c 80 = IF ER-NUM SCHEMA-PARAM EXIT THEN
   c 67 = IF ER-TOKEN CT-LOAD SCHEMA-CON EXIT THEN
   c 42 = IF recurse SCHEMA-PTR EXIT THEN
   c 65 = IF
      \ k is the family's arity: an image saves its families together, and a part
      \ links only while each family it names keeps the entry it compiled against.
      ER-FAM {: fam:n :}
      ER-NUM {: k:n :}
      ES-N @ {: mark:n :}
      k 0 ?do recurse ES-PUSH loop
      fam  mark ES-ROOTS  k SCHEMA-APP EXIT
   THEN
   c 81 = IF
      ER-NUM {: qa:n :}
      ES-N @ {: mark:n :}
      SCH-QUOT-ROWS 0 ?do recurse ES-PUSH loop
      mark ES@  mark 1 + ES@  mark 2 + ES@  mark 3 + ES@  qa 1 and 0 <>  qa 1 invert and
      mark ES-N !
      SCHEMA-QUOT EXIT
   THEN
   c 66 = IF ER-NUM ELSE 0 THEN {: lent:n :}
   ER-NUM {: k:n :}
   ES-N @ {: mark:n :}
   k 0 ?do recurse ES-PUSH loop
   mark ES-ROOTS k lent SCHEMA-ROW-LENT ;


\ A generated word's name: package, visibility, tail, and false for `-`.
: ER-GEN ( -- str n str bool )
   ER-TOKEN {: s:str :}
   s STR:LEN 1 = IF s STR:DATA c@ 45 = IF s 0 s RES-FALSE EXIT THEN THEN
   s ER-INT {: vis:n :}
   ER-NAME$ {: p:str :}
   ER-TOKEN {: t:str :}
   p vis t RES-TRUE ;


\ Reads one variant of family id.
: ER-VARIANT ( n -- ) {: id:n :}
   ER-TOKEN {: ns:str :}
   ER-NUM {: tag:n :}
   ER-NUM {: pc:n :}
   ER-NAME$ {: cs:str :}
   ER-GEN {: gp:str gvis:n gt:str named:bool :}
   ER-NUM {: k:n :}
   ES-N @ {: mark:n :}
   k 0 ?do ER-NODE ES-PUSH loop
   mark ES-ROOTS {: ss:n :}
   id ns tag ss k pc SUMV-ADD {: v:n :}
   cs STR:LEN 0 <> IF v cs TF-INTERN cs STR:LEN SUMV-CTOR-PKG! THEN
   named IF gp gvis gt  v 4 * GEN-VARIANT +  GEN-NAME! THEN ;


: ER-FIELD ( n n -- ) {: id:n vstart:n :}
   ER-TOKEN {: ns:str :}
   ER-NUM {: vo:n :}
   vo 0 < IF PF-NO-VARIANT ELSE vstart vo + THEN {: var:n :}
   ER-NUM {: slot:n :}
   ER-NUM {: nc:n :}
   ER-NUM {: boff:n :}
   ER-NUM {: nb:n :}
   ER-NUM {: al:n :}
   ER-NUM {: flags:n :}
   ER-GEN {: gp:str gvis:n gt:str named:bool :}
   ER-NODE SCHEMA-FIELD-ROOT {: root:n :}
   PF-N @ {: fid:n :}
   id var ns root slot nc boff nb al flags PF-ADD
   named IF gp gvis gt  fid 4 * GEN-FIELD +  GEN-NAME! THEN ;


\ The family's declaration and its scalar records, before the families it names.
: ER-HEAD ( str str n -- n ) {: ps:str ts:str ix:n :}
   ER-NUM {: kind:n :}
   ER-NUM {: vis:n :}
   ER-NUM {: arity:n :}
   ps vis ts arity kind TFAM-REGISTER {: id:n :}
   id ix ENTRY!
   ix REQUIRES:RECORD-FILE id TF-REC@ TF.FILE !
   0 id TF-REC@ TF.SEAL !
   arity 0 ?do id i ER-NUM TFAM-PK! loop
   id ER-NUM TFAM-LAYOUT!
   ER-NUM {: drv:n :}
   ER-NUM {: opq:n :}
   drv id TF-REC@ TF.DERIVE !
   opq id TF-REC@ TF.OPAQUE !
   ER-GEN {: gp:str gvis:n gt:str named:bool :}
   named IF gp gvis gt  id 4 * GEN-AT +  GEN-NAME! THEN
   id ;


\ The slots family id's committed records give: a product's field cells, a sum's
\ or an enum's widest variant payload; any other kind keeps its own.
: FAM-SLOTS ( n -- n ) {: id:n :}
   id TFAM-PRODUCT? IF
      0  id TFAM-FLD-START@ dup id TFAM-FLD-COUNT@ + swap ?do i PF-CELLS@ + loop
      EXIT
   THEN
   id TFAM-SUM? id TFAM-ENUM? or IF
      0  id TFAM-VAR-START@ dup id TFAM-VAR-COUNT@ + swap ?do i SUMV-PAYCELLS@ max loop
      EXIT
   THEN
   id TFAM-SLOTS@ ;

\ One layout record: policy, size, alignment, tag width.
: ER-LAYOUT ( n -- ) {: id:n :}
   id ER-NUM ER-NUM ER-NUM ER-NUM LAY-ADD drop ;

\ Variants, fields and layout, after the families they name.
: ER-BODY ( n -- ) {: id:n :}
   SUMV-N@ {: vstart:n :}
   ER-NUM {: nv:n :}
   nv 0 ?do id ER-VARIANT loop
   id vstart nv TFAM-VAR-RANGE!
   ER-NUM {: nf:n :}
   nf 0 > IF
      TYPE-FIELD:COUNT {: base:n :}
      nf 0 ?do id vstart ER-FIELD loop
      PF-COMMIT
      id base nf TFAM-FLD-RANGE!
   THEN
   id id FAM-SLOTS TFAM-SLOTS!
   id id FAM-BYTES TFAM-BYTES!
   ER-NUM 0 ?do id ER-LAYOUT loop ;

EXPORT CHECKER-RESOLVE:REC>INDEX
EXPORT CHECK:FACTS@
EXPORT CHECK:LINEAR-TEXT?
EXPORT CHECK:RECORD-TEXT?
EXPORT CHECK:NMAP!
EXPORT CHECK:NMAP@
EXPORT CHECK:SGBAD-AMBIG!
EXPORT CHECK:SIG-SCOPE$
EXPORT CHECKER-RESOLVE:REC-AT
EXPORT CHECKER-RESOLVE:xref-search-wl

\ The record of family `pkg:tail`'s type entry while one is still to be read,
\ else none. The probe is no dependency of the part: a linked piece gave the entry.
: ER-PROBE ( str str -- nullable<n> )
   {: ps:str ns:str :}
   ENTRIES-PENDING @ 0= IF NULLABLE:NONE EXIT THEN
   TYPES-WL {: wid:n :}
   wid 0= IF NULLABLE:NONE EXIT THEN
   ps ns EN-NAME wid xref-search-wl {: found:nullable<n> :}
   found MATCH nullable
      none OF NULLABLE:NONE EXIT ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   \ A linear type's and a value record's entries share the wordlist; their texts
   \ start `linear` and `record`, which are no family.
   rec REC>INDEX FACTS@ {: t:str :}
   t LINEAR-TEXT?  t RECORD-TEXT?  or IF NULLABLE:NONE EXIT THEN
   found ;

\ Reads record rec's type entry into the registry: its head, then each family it
\ names that the registry lacks, then its body.
: ER-READ ( ^n -- n ) {: rec:^ :}
   rec REC>INDEX {: ix:n :}
   ER-P @ ER-U @ {: sp:^ su:n :}
   ix FACTS@ dup STR:LEN ER-U ! STR:DATA ER-P !
   rec CK-REC-NAME$ SPLIT-NAME drop  ix ER-HEAD {: id:n :}
   ER-NUM 0 ?do
      ER-TOKEN SPLIT-NAME drop
      {: qs:str ts:str :}
      qs ts TFAM-FIND-IN nip 0= IF
         qs ts ER-PROBE MATCH nullable
            none OF ENDOF
            some OF recurse drop ENDOF
         ;MATCH
      THEN
   loop
   id ER-BODY
   sp ER-P !  su ER-U !
   id ;

: TFAM-LOAD ( str str -- n bool )
   {: ps:str ns:str :}
   ps ns TFAM-FIND-IN IF RES-TRUE EXIT THEN drop
   COMPILE-READS:REPLAY-ENTER {: active:bool :}
   [: ps ns ER-PROBE MATCH nullable
      none OF 0 RES-FALSE ENDOF
      some OF ER-READ RES-TRUE ENDOF
   ;MATCH ;] [: active COMPILE-READS:REPLAY-LEAVE ;] finally ;

: TFAM-FIND ( str str -- n bool ) {: ps:str ns:str :}
   ps ns TYPES-WL COMPILE-READS:PAIR+
   ps ns TFAM-LOAD ;

\ The family a spelling names exactly, with no scope or fallback: a bare tail is
\ package "", else path:tail split at the last colon.
: TFAM-FIND-SPELLED ( str -- n bool )
   SPLIT-NAME 0= IF drop drop 0 RES-FALSE EXIT THEN
   TFAM-FIND ;


\ Reads every type entry the family registry, the type table or the value
\ record table lacks, so no lookup inside a declaration that follows reads one.
: READ-PENDING* ( -- )
   ENTRIES-PENDING @ 0= IF EXIT THEN
   TYPES-WL {: wid:n :}
   wid 0 <> IF
      ndict@ 0 ?do
         i REC-AT {: rec:^ :}
         rec CK-REC-WID wid = IF
            i FACTS@ {: t:str :}
            t LINEAR-TEXT? IF
               rec CK-REC-NAME$ CT-LOAD drop
            ELSE t RECORD-TEXT? IF
               rec CK-REC-NAME$ VREC-LOAD drop drop
            ELSE
               rec CK-REC-NAME$ SPLIT-NAME drop TFAM-LOAD drop drop
            THEN THEN
         THEN
      loop
   THEN
   0 ENTRIES-PENDING ! ;

: READ-PENDING ( -- ) ['] READ-PENDING* COMPILE-READS:REPLAYING ;

\ A `using` import names its package's public families: the family tail ns
\ names in the package of using slot ix.
: TFAM-USED-FIND ( n str -- n bool ) {: ix:n ns:str :}
   ix CHECKER-USING$ ns TFAM-FIND 0= IF drop 0 RES-FALSE EXIT THEN
   {: id:n :}
   id TFAM-PUBLIC? IF id RES-TRUE ELSE 0 RES-FALSE THEN ;

\ Repeating an import still names the same family; two distinct matches throw
\ E-TFAM-AMBIG.
: TFAM-FIND-USED ( str -- n bool ) {: ns:str :}
   -1 TF-PUB !
   CHECKER-USING-N 0 ?DO
      i ns TFAM-USED-FIND IF
         {: id:n :}
         TF-PUB @ 0< IF id TF-PUB !
         ELSE id TF-PUB @ <> IF E-TFAM-AMBIG throw THEN THEN
      ELSE drop THEN
   LOOP
   TF-PUB @ 0< IF 0 RES-FALSE ELSE TF-PUB @ RES-TRUE THEN ;

\ Bit i set when using slot i offers the family tail ns.
: TFAM-USED-MASK ( str -- n ) {: ns:str :}
   0  CHECKER-USING-N 0 ?DO
      i ns TFAM-USED-FIND nip IF 1 i lshift or THEN
   LOOP ;

\ A bare tail resolves as a bare word does: the active package's exact record
\ (private or public), inside a part `A:B` the record of its package A, the exact
\ global record, then the `using` imports; another package's family needs
\ `PKG:tail` or an import. At top level the first exact lookup is already
\ global. Compaction-hidden `@name` tokens never resolve.
: TFAM-RESOLVE ( str str -- n bool )
   {: ps:str ns:str :}
   ns TF-HIDDEN? IF 0 RES-FALSE EXIT THEN
   ps ns TFAM-FIND IF RES-TRUE EXIT THEN
   drop
   ps CHECKER-COLON-SCAN drop 0 <> IF
      ps TOP$ ns TFAM-FIND IF RES-TRUE EXIT THEN
      drop
   THEN
   ps STR:LEN 0 <> IF
      s" " ns TFAM-FIND IF RES-TRUE EXIT THEN
      drop
   THEN
   ns TFAM-FIND-USED ;

TABLE-BASE TFQ-P
SCRATCH-VARIABLE TFQ-CAP          \ TFQ-P's room, in cells

: TFQ-BUF ( -- ^u8 ) TFQ-P @ ;
variable TFQ-U
PTR-VARIABLE TFQ-TA   variable TFQ-TU  \ qualified tail token
variable TFQ-COLON

: TFQ-FOLD-COPY ( str -- ) {: s:str :}
   TFQ-P TFQ-CAP  s STR:LEN CELL / 1 +  1 ARENA-ENTRIES-ENSURE
   0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@ STR:ASCII-LOWER >U8  TFQ-BUF i + c!
      i 1 +
   REPEAT drop
   s STR:LEN TFQ-U ! ;

\ One non-edge ':' splits qualifier and tail (engine FIND parity) and folds the
\ written qualifier into TFQ-BUF.
: TFQ-SPLIT? ( str -- bool ) {: s:str :}
   -1 TFQ-COLON !
   0 BEGIN dup s STR:LEN < WHILE
      {: i:n :}
      s STR:DATA i + c@ 58 = IF
         TFQ-COLON @ 0 < 0= IF RES-FALSE EXIT THEN   \ second ':' -> malformed
         i TFQ-COLON !
      THEN
      i 1 +
   REPEAT drop
   TFQ-COLON @ 0 < IF RES-FALSE EXIT THEN
   TFQ-COLON @ 0 = IF RES-FALSE EXIT THEN            \ leading ':'
   TFQ-COLON @ s STR:LEN 1 - = IF RES-FALSE EXIT THEN        \ trailing ':'
   s STR:DATA TFQ-COLON @ >str TFQ-FOLD-COPY
   s STR:DATA TFQ-COLON @ + 1 + TFQ-TA !
   s STR:LEN TFQ-COLON @ - 1 - TFQ-TU !
   RES-TRUE ;

\ How a family token resolved: SR-AMBIG is a bare tail two used packages make
\ public, SR-HIDDEN a qualified spelling of a private family.
0 constant SR-FOUND
1 constant SR-ABSENT
2 constant SR-AMBIG
3 constant SR-HIDDEN

\ The split tail's family in package qs, private or public.
: TFAM-QUAL-IN ( str -- n n ) {: qs:str :}
   TFQ-TA @ TFQ-TU @ >str {: ts:str :}
   ts TF-CANON? 0= IF 0 SR-ABSENT EXIT THEN
   qs ts TFAM-FIND 0= IF drop 0 SR-ABSENT EXIT THEN
   dup TFAM-PUBLIC? IF SR-FOUND ELSE SR-HIDDEN THEN ;

: TFAM-QUAL-RESOLVE ( -- n n )
   TFQ-BUF TFQ-U @ >str TFQ-HEAD$ TFAM-QUAL-IN ;

\ The split tail's family in the package its qualifier names as written, which
\ no part of package ps shadows; a private one only when ps declares it.
: TFAM-EXACT-IN ( str -- n n ) {: ps:str :}
   TFQ-BUF TFQ-U @ >str {: qs:str :}
   qs TFAM-QUAL-IN {: id:n sr:n :}
   sr SR-HIDDEN =  qs ps STR:=CI  and IF id SR-FOUND EXIT THEN
   id sr ;

\ The family a qualified spelling names exactly; a bare one answers false.
: TFAM-EXACT-RESOLVE ( str str -- n bool )
   {: ps:str ns:str :}
   ns TFQ-SPLIT? 0= IF 0 RES-FALSE EXIT THEN
   ps TFAM-EXACT-IN SR-FOUND = ;

\ The family source token ns names in package ps and how it resolved.
: TFAM-SCOPE-RESOLVE ( str str -- n n )
   {: ps:str ns:str :}
   ns TF-HIDDEN? IF 0 SR-ABSENT EXIT THEN
   ns TFQ-SPLIT? IF
      SIG-EXACT-MODE @ IF ps TFAM-EXACT-IN EXIT THEN
      TFAM-QUAL-RESOLVE EXIT
   THEN
   [: ps ns TFAM-RESOLVE ;] catch {: id flag rc:n :}
   rc 0= IF id flag IF SR-FOUND ELSE SR-ABSENT THEN EXIT THEN
   rc E-TFAM-AMBIG = IF 0 SR-AMBIG EXIT THEN
   rc throw ;

\ The require check of source token t, which names family id.
: TFAM-REQUIRE-CK ( str n -- ) {: t:str id:n :}
   id TF-REC@ {: r:^ :}
   t  r TF.ENTRY @  r TF.FILE @  r TF.SEAL @  TYPE-USE-CHECK ;

\ The family token ns names in package ps and how it resolved, SR-AMBIG for an
\ ambiguous public tail; the require check judges it at source token t.
: TFAM-TOKEN-RESOLVE ( str str str -- n n )
   {: ps:str ns:str t:str :}
   SIG-FACTS-MODE @ IF   \ facts may start "@:"
      ns TFAM-FIND-SPELLED IF SR-FOUND ELSE SR-ABSENT THEN EXIT
   THEN
   ps ns TFAM-SCOPE-RESOLVE {: id:n sr:n :}
   sr SR-FOUND = IF t id TFAM-REQUIRE-CK THEN
   id sr ;

\ The family source token ns names in package ps, judged at ns.
: TFAM-SIG-RESOLVE ( str str -- n n ) {: ps:str ns:str :} ps ns ns TFAM-TOKEN-RESOLVE ;

\ The checker's TFAM-RESOLVE-XT target: an ambiguous tail fails the parse as
\ SGBAD's ambiguous kind, with the using slots that offer it.
: TFAM-PARSE-RESOLVE ( str str -- n bool )
   {: ps:str ns:str :}
   ps ns TFAM-SIG-RESOLVE {: id:n sr:n :}
   sr SR-AMBIG = IF ns  ns TFAM-USED-MASK  SGBAD-AMBIG! THEN
   id  sr SR-FOUND = ;

\ The signature parser asks this only after its normal family and concrete
\ lookups missed. An ambiguous public tail, a qualified private family, a
\ malformed qualifier or a noncanonical family tail is not an absent
\ declaration a quiet producer may explain.
: TFAM-MAY-ARRIVE? ( str -- bool ) {: s:str :}
   SIG-SCOPE$ s TFAM-SIG-RESOLVE nip {: sr:n :}
   sr SR-AMBIG =  sr SR-HIDDEN = or IF RES-FALSE EXIT THEN
   s TFQ-SPLIT? IF TFQ-TA @ TFQ-TU @ >str TF-CANON?
   ELSE s TF-CANON? THEN
   IF s CHECKER-TYPE-MARK-COVERS? ELSE RES-FALSE THEN ;

: TFAM-MAY-ARRIVE-INSTALL ( -- )
   [: TFAM-MAY-ARRIVE? ;] is TYPE-MAY-ARRIVE-XT ;
TFAM-MAY-ARRIVE-INSTALL

\ The record's package is the qualifier, or a part `A:<qualifier>`.
: TFAM-QUAL-PKG? ( str n -- bool ) {: qs:str id:n :}
   id TFAM-PKG$ {: p:str :}
   p qs STR:=CI IF RES-TRUE EXIT THEN
   p STR:LEN qs STR:LEN 1 + < IF RES-FALSE EXIT THEN
   p STR:DATA p STR:LEN qs STR:LEN - 1 - + c@ 58 <> IF RES-FALSE EXIT THEN
   p STR:DATA p STR:LEN qs STR:LEN - + qs STR:LEN >str qs STR:=CI ;

\ Some scope reads this signature token as a family, which a DEFLINEAR or
\ VALUE-RECORD name may not be (forth.md "Declaring your own scalar types").
: TFAM-CLAIMED? ( str -- bool ) {: ns:str :}
   READ-PENDING
   ns TF-HIDDEN? IF RES-FALSE EXIT THEN
   ns TFQ-SPLIT? IF TFQ-TA @ TFQ-TU @ >str TFQ-BUF TFQ-U @ >str
   ELSE ns s" " THEN {: ts:str qs:str :}
   ts TYPES-WL COMPILE-READS:NAME+
   TFX-ENSURE
   ts TFX-HASH TFX-BKT @ TFX-CUR !
   BEGIN TFX-CUR @ 0 <> WHILE
      TFX-CUR @ 1 - {: id:n :}
      ts id TFAM-NAME-MATCH? IF
         qs STR:LEN 0= IF RES-TRUE EXIT THEN
         qs id TFAM-QUAL-PKG? IF RES-TRUE EXIT THEN
      THEN
      id TF-REC@ TF.TAILNEXT @ TFX-CUR !
   REPEAT
   RES-FALSE ;

\ Construct scratch, a cell per family argument.
TFAM-DECL-PARAM-COUNT constant TFC-VAR-CAP
create TFC-VARS TFC-VAR-CAP cells allot
variable TFC-I   variable TFC-J   variable TFC-ROW

\ Construct form (docs/forth.md "Structures And Enums"): the checker's reserved
\ `construct family variant` token. A family constructs only inside its own
\ active checker package (top level owns the global "" package), public or
\ private; cross-package callers use the generated constructor words. Only sum
\ and enum kinds construct. The step effect instantiates SUMV payload schemas
\ against one fresh var per family parameter and CHECKER-STEP applies it like
\ any word call. A result of known width expands to hidden fields at the step;
\ a parametric result whose width reads an open argument (checker.f
\ LAYOUT-WIDTH-OPEN?) stays one logical cell and expands at the boundary.

: TFC-MINT-VARS ( n -- ) {: ar:n :}
   ar TFC-VAR-CAP > IF s" tfam: construct arity over cap" EXIT-STATUS:INTERNAL die THEN
   0 TFC-I !
   BEGIN TFC-I @ ar < WHILE
      FRESH MK-VAR TFC-I @ cells TFC-VARS + !
      TFC-I @ 1 + TFC-I !
   REPEAT ;

\ Whether FAM's open argument SLOT takes any stored type: a slot of a value
\ the width does not read, which a scope or region slot is not.
: TFC-STORED-SLOT? ( n n -- bool ) {: fam:n slot:n :}
   fam slot TFAM-PK@ PF-NONVALUE? IF RES-FALSE EXIT THEN
   fam slot TFAM-WIDTH-SLOT? 0= ;

\ Mints FAM's vars, a stored slot's of stored kind.
: TFC-MINT-OPEN ( n -- ) {: fam:n :}
   fam TFAM-ARITY@ TFC-MINT-VARS
   fam TFAM-ARITY@ 0 ?do
      fam i TFC-STORED-SLOT? IF i cells TFC-VARS + @ PAY TVK-STORED! THEN
   loop ;

: TFC-ARGS! ( n -- ) {: term:n :}
   term PARAM>ARGC TFC-VAR-CAP > IF s" tfam: layout arity over cap" EXIT-STATUS:INTERNAL die THEN
   0 TFC-I !
   BEGIN TFC-I @ term PARAM>ARGC < WHILE
      term TFC-I @ PARAM>ARG  TFC-I @ cells TFC-VARS + !
      TFC-I @ 1 + TFC-I !
   REPEAT ;

\ TFC-SCH-TERM's mode: a term for a value an effect, MATCH or a layout's UNMAKE hands out, kept
\ only as a signature's is, for any other member's, kept, or for a question (TFAM-MEMBERS).
0 constant TFC-USE
1 constant TFC-STORE
2 constant TFC-ASK
\ A quotation type behind a pointer, inside another or in stored type arguments is kept
\ whatever the use.
: TFC-INNER ( n -- n ) TFC-ASK = IF TFC-ASK ELSE TFC-STORE THEN ;

\ Folds one quotation side (a SCH-ROW node) onto a base row, element 0 deepest,
\ matching the checker's PSTACK/SIG-PARSE-QUOT fold. Deferred: the SCH-QUOT case
\ of TFC-SCH-TERM calls it before its impl is defined.
defer TFC-QUOT-ROW ( n n n -- n )   \ ( rownode base mode -- row )
\ The cells TFC-QUOT-ROW's last row marks borrowed, from its top: each cell of an
\ element its row marks, or none once the instance pushes a marked cell past the
\ top XMASK-BITS cells, which Q>LENT cannot hold: an input wider than one cell, or
\ a parameter wider than the one cell its declaration counted, can.
variable TFC-LENT   0 TFC-LENT !
variable TFC-ROW-BITS   0 TFC-ROW-BITS !   \ the marks of the row TFC-QUOT-ROW builds so far


: TFC-SCH-TERM ( n n -- n )    \ payload schema node -> checker type term
   {: node:n mode:n :}
   node SCHEMA-PARAM? IF node SCHEMA-A@ cells TFC-VARS + @ EXIT THEN
   node SCHEMA-CON?   IF node SCHEMA-A@ MK-CON EXIT THEN
   node SCHEMA-PTR?   IF node SCHEMA-A@ mode TFC-INNER RECURSE MK-PTR EXIT THEN
   node SCHEMA-XT?    IF OPAQUE-XT EXIT THEN
   node SCHEMA-APP? IF
      PARAM-SCR-N @ {: base:n :}
      0 BEGIN dup node SCHEMA-C@ < WHILE
         node SCHEMA-B@ over + SCHEMA-ROOT@
         over node SCHEMA-A@ swap SLOT-KEEPS? IF mode TFC-INNER ELSE mode THEN
         RECURSE PARAM-SCR+
         1 +
      REPEAT drop
      node SCHEMA-A@ {: fam:n :}
      base fam TFAM-NAME$ fam MK-PARAM EXIT
   THEN
   node SCHEMA-QUOT? IF                       \ xt-carrying payload: din/dout share a
      FRESH MK-QROW {: dbase:n :}             \ data base, rin/rout a return base: the
      FRESH MK-QROW {: rbase:n :}             \ implicit tails a signature's callable has
      node SCHEMA-QUOT-DIN@  dbase mode TFC-QUOT-ROW {: din:n :}
      TFC-LENT @ {: lent:n :}
      node SCHEMA-QUOT-DOUT@ dbase mode TFC-QUOT-ROW {: dout:n :}
      node SCHEMA-QUOT-HASR@ IF
         node SCHEMA-QUOT-RIN@  rbase mode TFC-QUOT-ROW {: rin:n :}
         node SCHEMA-QUOT-ROUT@ rbase mode TFC-QUOT-ROW {: rout:n :}
         din dout rin rout MK-QUOT
      ELSE
         din dout rbase rbase MK-QUOT         \ no return clause: neutral rin = rout
      THEN
      dup Q>FACTS node SCHEMA-QUOT-FACTS@ or over Q-FACTS!
      lent over Q-LENT!
      \ A kept quotation reads no local.
      mode TFC-STORE = IF dup KEEP-QUOT THEN EXIT
   THEN
   s" tfam: unsupported construct payload schema" EXIT-STATUS:INTERNAL die ;


: TFC-ELEM-PUSH ( n n n n -- n ) {: row:n rownode:n i:n mode:n :}
   TFC-ROW-BITS @ {: bits:n :}
   rownode i SCHEMA-ROW-ELEM@ mode TFC-INNER TFC-SCH-TERM {: t:n :}
   row ROW-PUSHES {: below:n :}
   \ A question's term only answers it, so its row leaves the instance's
   \ arguments their kinds.
   t row  mode TFC-ASK = IF PUSH-TERM ELSE PUSH-LOGICAL THEN {: top:n :}
   \ An element XMASK-BITS or more deep lies past the window whatever its cells.
   rownode SCHEMA-ROW-COUNT@ 1 - i - {: depth:n :}
   depth XMASK-BITS < IF rownode SCHEMA-ROW-LENT@ 1 depth lshift and 0 <> ELSE RES-FALSE THEN
   {: marked:bool :}
   bits  top ROW-PUSHES below -  marked BORROW-PUSH TFC-ROW-BITS !
   top ;

: TFC-QUOT-ROW-IMPL ( n n n -- n ) {: rownode:n base:n mode:n :}
   0 TFC-ROW-BITS !
   base 0
   BEGIN dup rownode SCHEMA-ROW-COUNT@ < WHILE
      dup >r >r  rownode r> mode TFC-ELEM-PUSH  r> 1 +
   REPEAT drop
   TFC-ROW-BITS @ dup -1 = IF drop 0 THEN TFC-LENT ! ;
: TFC-QUOT-ROW-INSTALL ( -- ) [: TFC-QUOT-ROW-IMPL ;] is TFC-QUOT-ROW ;
TFC-QUOT-ROW-INSTALL

\ A generic member's number: the bytes a field's accessor (FIELD, SPAN) adds to
\ the record's address, or AT's stride (INDEX), as the field rows lay the
\ record. The declaration fixes it with every parameter one cell; an instance
\ whose argument stores in more or fewer bytes than a cell moves it.
: MEMBER-FAM ( n n -- n ) {: shape:n param:n :}
   shape CHILD-ABI:INDEX = IF param EXIT THEN
   param PF-FAM@ ;

: SLOT-OPEN? ( n n -- bool ) {: term:n slot:n :}
   term slot PARAM>ARG T-UNSTALE {: arg:n :}
   arg ISVAR IF RES-TRUE EXIT THEN
   arg TAG T-PARAM = IF arg LAYOUT-WIDTH-OPEN? EXIT THEN
   RES-FALSE ;

: FIELD-READS-WIDTH? ( n n -- bool ) {: id:n fam:n :}
   id PF-FLAGS@ PF-FLAG-BUFFER = IF RES-FALSE EXIT THEN
   fam TFAM-ARITY@ 0 ?do
      id PF-SCH@ SCHEMA-ROOT@ i SCH-ROOT-WIDTH-SLOT?
      IF RES-TRUE unloop EXIT THEN
   loop RES-FALSE ;

\ Whether field PARAM's alignment can move it: the fields before it may end off
\ a whole cell, and no type aligns beyond CELL.
: ALIGN-MOVES? ( n n -- bool ) {: param:n fam:n :}
   0  param fam TFAM-FLD-START@ ?do
      i fam FIELD-READS-WIDTH? IF drop RES-TRUE unloop EXIT THEN
      i PF-BYTE-OFF@
      i PF-FLAGS@ PF-FLAG-BUFFER = IF i PF-CELLS@ CELL * ELSE i PF-BYTES@ THEN
      + max
   loop
   CELL mod 0 <> ;

\ Whether member SHAPE PARAM's number reads slot SLOT's storage: AT's stride,
\ or an offset over the earlier fields (a BUFFER's none).
: MEMBER-STORE-READS? ( n n n -- bool ) {: shape:n param:n slot:n :}
   shape param MEMBER-FAM {: fam:n :}
   shape CHILD-ABI:INDEX = IF fam slot TFAM-WIDTH-SLOT? EXIT THEN
   param fam TFAM-FLD-START@ ?do
      i PF-FLAGS@ PF-FLAG-BUFFER <> IF
         i PF-SCH@ SCHEMA-ROOT@ slot SCH-ROOT-WIDTH-SLOT? IF RES-TRUE unloop EXIT THEN
      THEN
   loop RES-FALSE ;

\ Whether field PARAM's own type is slot SLOT where alignment moves it: its
\ offset reads that type's alignment alone.
: MEMBER-OWN-READS? ( n n n -- bool ) {: shape:n param:n slot:n :}
   shape CHILD-ABI:INDEX = IF RES-FALSE EXIT THEN
   param PF-FLAGS@ PF-FLAG-BUFFER = IF RES-FALSE EXIT THEN
   param shape param MEMBER-FAM ALIGN-MOVES? 0= IF RES-FALSE EXIT THEN
   param PF-SCH@ SCHEMA-ROOT@ {: root:n :}
   root SCHEMA-PARAM? IF root SCHEMA-A@ slot = EXIT THEN
   RES-FALSE ;

: MEMBER-READS? ( n n n -- bool ) {: shape:n param:n slot:n :}
   shape param slot MEMBER-STORE-READS?
   shape param slot MEMBER-OWN-READS? or ;

\ Member SHAPE PARAM's number for the instance TERM, false when TERM is no
\ instance of the member's family or a slot the number reads is open.
: MEMBER-AT ( n n n -- n bool ) {: shape:n param:n term0:n :}
   shape param MEMBER-FAM {: fam:n :}
   term0 T-UNSTALE {: term:n :}
   term TAG T-PARAM <> IF 0 RES-FALSE EXIT THEN
   term PARAM>FAM fam <> IF 0 RES-FALSE EXIT THEN
   term PARAM>ARGC {: count:n :}
   count fam TFAM-ARITY@ <> IF 0 RES-FALSE EXIT THEN
   count 0 ?do
      shape param i MEMBER-READS? IF
         term i SLOT-OPEN? IF 0 RES-FALSE unloop EXIT THEN
      THEN
   loop
   shape CHILD-ABI:INDEX = IF term T-STORE drop RES-TRUE EXIT THEN
   term param TFAM-INST-FIELD@ drop RES-TRUE ;

\ Whether NUM differs from the number member SHAPE PARAM's own word adds: a
\ field's or span's declared offset, AT's declared stride.
: MEMBER-MOVED? ( n n n -- bool ) {: shape:n param:n num:n :}
   shape CHILD-ABI:INDEX = IF param TFAM-BYTES@ ELSE param PF-BYTE-OFF@ THEN
   num <> ;

\ The initialized-record surface is a bounded view of a product family's
\ committed fields. The physical record is canonical cell storage, and each
\ substituted field must still occupy the cells and byte range its committed id
\ describes.
\ Comparing only the total width would accept two fields whose changed widths
\ cancel while the second field's committed offset is now wrong.
: INIT-NO-RECORD ( -- n n n bool ) 0 0 0 RES-FALSE ;
: INIT-NO-FIELD ( -- n n n n bool ) 0 0 0 0 RES-FALSE ;

: INIT-FIELD-WIDTH? ( n n n -- n bool ) {: fid:n fam:n record:n :}
   fid PF-FAM@ fam <> IF 0 RES-FALSE EXIT THEN
   fid PF-VAR@ PF-NO-VARIANT <> IF 0 RES-FALSE EXIT THEN
   fid PF-FLAGS@ PF-FLAGS-NONE <> IF 0 RES-FALSE EXIT THEN
   CHILD-ABI:FIELD fid record MEMBER-AT 0= IF drop 0 RES-FALSE EXIT THEN {: off:n :}
   fid PF-SLOT@ CELL * off <> IF 0 RES-FALSE EXIT THEN
   fid PF-BYTE-OFF@ off <> IF 0 RES-FALSE EXIT THEN
   fid PF-ALIGN@ CELL <> IF 0 RES-FALSE EXIT THEN
   fid PF-SCH@ SCHEMA-ROOT@ TFC-ASK TFC-SCH-TERM T-RES {: field:n :}
   field ISVAR IF 0 RES-FALSE EXIT THEN
   field TAG T-PARAM = IF
      field LAYOUT-WIDTH-OPEN? IF 0 RES-FALSE EXIT THEN
   THEN
   field T-WIDTH {: width:n :}
   fid PF-CELLS@ width <> IF 0 RES-FALSE EXIT THEN
   fid PF-BYTES@ width CELL * <> IF 0 RES-FALSE EXIT THEN
   width RES-TRUE ;

\ The first plain field of product family fam whose row INIT-FIELD-WIDTH?
\ fails on storage alone: it does not fill whole cells at a cell offset.
: INIT-NARROW-FIELD? ( n -- n bool ) {: fam:n :}
   fam TFAM-FLD-START@ {: base:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      base i + {: fid:n :}
      fid PF-VAR@ PF-NO-VARIANT =  fid PF-FLAGS@ PF-FLAGS-NONE =  and IF
         fid PF-BYTES@ fid PF-CELLS@ CELL * <>
         fid PF-BYTE-OFF@ fid PF-SLOT@ CELL * <>  or
         fid PF-ALIGN@ CELL <>  or IF fid RES-TRUE unloop EXIT THEN
      THEN
   loop 0 RES-FALSE ;

: INIT-RECORD? ( n -- n n n bool ) {: term:n :}
   term T-RES {: record:n :}
   record TAG T-PARAM <> IF INIT-NO-RECORD EXIT THEN
   record PARAM>FAM {: fam:n :}
   fam TFAM-PRODUCT? 0= IF INIT-NO-RECORD EXIT THEN
   fam C2-READ-FAM @ = fam C2-MUT-FAM @ = or
   fam C2-INIT-FAM @ = or fam C2-RECORDS-FAM @ = or IF INIT-NO-RECORD EXIT THEN
   fam TFAM-LAYOUT-POLICY@ TL-STACK-CELL-TAG <> IF INIT-NO-RECORD EXIT THEN
   record PARAM>ARGC fam TFAM-ARITY@ <> IF INIT-NO-RECORD EXIT THEN
   fam TFAM-FLD-COUNT@ {: count:n :}
   count 0 <= IF INIT-NO-RECORD EXIT THEN
   fam TFAM-FLD-START@ {: base:n :}
   base 0 < base PF-N@ > or IF INIT-NO-RECORD EXIT THEN
   count PF-N@ base - > IF INIT-NO-RECORD EXIT THEN
   record LAYOUT-WIDTH-OPEN? IF INIT-NO-RECORD EXIT THEN
   record INIT-ELEM-LAYOUT? 0= IF 2drop INIT-NO-RECORD EXIT THEN
   {: size:n align:n :}
   align CELL <> IF INIT-NO-RECORD EXIT THEN
   record TFC-ARGS!
   0
   count 0 ?do
      base i + fam record INIT-FIELD-WIDTH?
      IF + ELSE 2drop unloop INIT-NO-RECORD EXIT THEN
   loop
   dup fam TFAM-SLOTS@ <> IF drop INIT-NO-RECORD EXIT THEN
   dup record T-WIDTH <> IF drop INIT-NO-RECORD EXIT THEN
   dup CELL * size <> IF drop INIT-NO-RECORD EXIT THEN
   size align RES-TRUE ;

: INIT-FIELD? ( n n -- n n n n bool ) {: fid:n term:n :}
   term INIT-RECORD? 0= IF drop drop drop INIT-NO-FIELD EXIT THEN
   drop drop drop
   term T-RES {: record:n :}
   record PARAM>FAM {: fam:n :}
   fam TFAM-FLD-START@ {: base:n :}
   fid base < fid base fam TFAM-FLD-COUNT@ + >= or IF INIT-NO-FIELD EXIT THEN
   record TFC-ARGS!
   fid PF-SCH@ SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM
   fid PF-BYTE-OFF@ fid PF-CELLS@ fid PF-BYTES@ RES-TRUE ;

: INIT-FIELD-NAME? ( n str -- n n n bool )
   {: record:n name:str :}
   record INIT-RECORD? 0= IF drop drop drop 0 0 0 RES-FALSE EXIT THEN
   drop drop drop
   record T-RES PARAM>FAM PF-NO-VARIANT name PF-FIND
   0= IF drop 0 0 0 RES-FALSE EXIT THEN
   {: fid:n :}
   fid record INIT-FIELD? 0= IF 2drop 2drop 0 0 0 RES-FALSE EXIT THEN
   {: field:n off:n cells:n bytes:n :}
   PARAM-SCR-N @ {: base:n :}
   record PARAM-SCR+
   fid PF-NAME$ MK-ATOM PARAM-SCR+
   field PARAM-SCR+
   base s" field" FIELD-FAM @ MK-PARAM off bytes RES-TRUE ;

\ A parameter counts at each field that names it, never where only a view or `^`
\ holds it; in maybe mode a node answers 1 when it may own, else 0.
defer FAMILY-OWNS ( n n n bool -- n )   \ ( fam base top maybe -- count ) forward ref for a nested application

\ An application's frame is the parent's base, then per argument -1 - its schema
\ node until first read: an argument held only beneath `^` is never walked.
: NODE-OWNS ( n n n bool -- n ) {: node:n base:n top:n maybe:bool :}
   node SCHEMA-PARAM? IF
      base node SCHEMA-A@ + {: idx:n :}
      idx TFW@ {: own:n :}
      own 0 >= IF own EXIT THEN
      -1 own -  base 1 - TFW@  top maybe RECURSE
      dup idx TFW! EXIT
   THEN
   node SCHEMA-CON? IF node SCHEMA-A@ CT-LINEAR? IF 1 ELSE 0 THEN EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-A@ {: g:n :}
      node SCHEMA-B@ {: start:n :}
      node SCHEMA-C@ {: cnt:n :}
      base top TFW!
      cnt 0 ?do
         -1 start i + SCHEMA-ROOT@ -  top 1 + i + TFW!
      loop
      g top 1 + top 1 + cnt + maybe FAMILY-OWNS
      maybe IF 0<> IF 1 ELSE 0 THEN THEN EXIT
   THEN
   0 ;

\ The loops below hold their sum and index in locals: a lazy argument is walked
\ from inside them, so stack items there would add up per nesting level.
: VARIANT-OWNS ( n n n bool -- n ) {: vid:n base:n top:n maybe:bool :}
   0 0 BEGIN dup vid SUMV-PAY-N < WHILE
      {: acc:n idx:n :}
      vid idx SUMV-PAY-ROOT SCHEMA-ROOT@ base top maybe NODE-OWNS acc +
      idx 1 +
   REPEAT drop ;

\ A buffer field's schema names its element, which counts once.
: FAMILY-OWNS-WALK ( n n n bool -- n ) {: fam:n base:n top:n maybe:bool :}
   fam C2-READ-FAM @ = IF 0 EXIT THEN
   fam C2-MUT-FAM @ = IF 1 EXIT THEN
   fam C2-RECORDS-FAM @ = IF 1 EXIT THEN
   fam TFAM-PRODUCT? IF
      0 0 BEGIN dup fam TFAM-FLD-COUNT@ < WHILE
         {: acc:n idx:n :}
         fam TFAM-FLD-START@ idx + PF-SCH@ SCHEMA-ROOT@ base top maybe NODE-OWNS acc +
         idx 1 +
      REPEAT drop EXIT
   THEN
   fam TFAM-SUM? fam TFAM-ENUM? or IF
      0 0 BEGIN dup fam TFAM-VAR-COUNT@ < WHILE
         {: acc:n idx:n :}
         fam TFAM-VAR-START@ idx + base top maybe VARIANT-OWNS acc max
         idx 1 +
      REPEAT drop EXIT
   THEN
   0 ;

\ A family with no parameter answers from its memo; its walk writes no frame cell
\ below top.
: FAMILY-OWNS-IMPL ( n n n bool -- n ) {: fam:n base:n top:n maybe:bool :}
   fam TFAM-ARITY@ 0 > IF fam base top maybe FAMILY-OWNS-WALK EXIT THEN
   fam TFM-OWNS TFM@ IF EXIT THEN drop
   fam top top RES-FALSE FAMILY-OWNS-WALK dup fam TFM-OWNS TFM! ;
: FAMILY-OWNS-INSTALL ( -- ) [: FAMILY-OWNS-IMPL ;] is FAMILY-OWNS ;
FAMILY-OWNS-INSTALL

\ Every argument is answered before any frame cell is written: OWN-TYPE-N of an
\ argument re-enters this walk at cell 0.
: OWNS-FRAME ( n n n bool -- ) {: term:n idx:n count:n maybe:bool :}   \ frame cells [idx, count) := term's argument answers
   idx count >= IF EXIT THEN
   term idx PARAM>ARG maybe OWN-TYPE-N {: own:n :}
   term idx 1 + count maybe RECURSE
   own idx TFW! ;

: TFAM-INST-LIN-N ( n bool -- n ) {: term:n maybe:bool :}
   term PARAM>ARGC {: count:n :}
   term 0 count maybe OWNS-FRAME
   term PARAM>FAM 0 count maybe FAMILY-OWNS ;

: TFAM-INST-LIN ( n -- n ) RES-FALSE TFAM-INST-LIN-N ;
: TFAM-INST-MAY ( n -- bool ) RES-TRUE TFAM-INST-LIN-N 0= 0= ;

: TFAM-INST-LIN-INSTALL ( -- )
   [: TFAM-INST-LIN ;] is TFAM-LIN-N-XT
   [: TFAM-INST-MAY ;] is TFAM-MAY-LIN-XT ;
TFAM-INST-LIN-INSTALL

\ Instantiate one field schema against its owning family value. The lowering
\ certificate can run while construct still uses TFC-VARS and TFC-I, so keep
\ its substitution local to this call.
: SCHEMA-TERM-FOR ( n n n -- n ) {: owner:n node:n mode:n :}
   TFC-I @ {: old-i:n :}
   PARAM-SCR-N @ {: base:n :}
   0 BEGIN dup TFC-VAR-CAP < WHILE
      dup cells TFC-VARS + @ PARAM-SCR+
      1 +
   REPEAT drop
   owner T-RES TFC-ARGS!
   node mode TFC-SCH-TERM {: term:n :}
   0 BEGIN dup TFC-VAR-CAP < WHILE
      dup base + cells PARAM-SCR + @
      over cells TFC-VARS + !
      1 +
   REPEAT drop
   base PARAM-SCR-N !
   old-i TFC-I !
   term ;

\ The type variable an effect's parameter I is, in the NMAP slot of the I-th
\ variable letter.
: EFFECT-VAR ( n -- n ) {: i:n :}
   i TFAM-DECL-PARAM>CHAR drop 97 - SLOT>VAR ;

\ The arguments EFFECT-ROWS-ON reads parameters 0 to SPAN - 1 from. The owner,
\ of family -1, stays in its caller: a term built from it holds only its arguments.
: EFFECT-OWNER ( n -- n ) {: span:n :}
   PARAM-SCR-N @ {: base:n :}
   0 BEGIN dup span < WHILE dup EFFECT-VAR PARAM-SCR+ 1 + REPEAT drop
   base s" effect" -1 MK-PARAM ;

\ One more than the largest parameter index a schema node holds, 0 for none.
: PARAM-SPAN ( n -- n ) {: node:n :}
   node SCHEMA-PARAM? IF node SCHEMA-A@ 1 + EXIT THEN
   node SCHEMA-PTR? IF node SCHEMA-A@ RECURSE EXIT THEN
   node SCHEMA-APP? IF
      0 0 BEGIN dup node SCHEMA-C@ < WHILE
         node SCHEMA-B@ over + SCHEMA-ROOT@ RECURSE  rot max swap  1 +
      REPEAT drop EXIT
   THEN
   node SCHEMA-ROW? IF
      0 0 BEGIN dup node SCHEMA-ROW-COUNT@ < WHILE
         node over SCHEMA-ROW-ELEM@ RECURSE  rot max swap  1 +
      REPEAT drop EXIT
   THEN
   node SCHEMA-QUOT? IF
      node SCHEMA-QUOT-DIN@ RECURSE  node SCHEMA-QUOT-DOUT@ RECURSE max
      node SCHEMA-QUOT-RIN@ RECURSE max  node SCHEMA-QUOT-ROUT@ RECURSE max
      EXIT
   THEN
   0 ;

\ Kinds each parameter node passes to a family's scope or region slot.
: EFFECT-KINDS ( n -- ) {: node:n :}
   node SCHEMA-PTR? IF node SCHEMA-A@ RECURSE EXIT THEN
   node SCHEMA-APP? IF
      node SCHEMA-C@ 0 ?do
         node SCHEMA-B@ i + SCHEMA-ROOT@
         dup SCHEMA-PARAM? IF
            dup SCHEMA-A@ TFAM-DECL-PARAM>CHAR drop 97 - NMAP@
            node SCHEMA-A@ i TFAM-PK@
            dup PK-SCOPE = IF over TVK-SCOPE! THEN
            PK-REGION = IF TVK-REGION! ELSE drop THEN
         THEN
         RECURSE
      loop EXIT
   THEN
   node SCHEMA-ROW? IF
      node SCHEMA-ROW-COUNT@ 0 ?do node i SCHEMA-ROW-ELEM@ RECURSE loop EXIT
   THEN
   node SCHEMA-QUOT? IF
      node SCHEMA-QUOT-DIN@ RECURSE  node SCHEMA-QUOT-DOUT@ RECURSE
      node SCHEMA-QUOT-RIN@ RECURSE  node SCHEMA-QUOT-ROUT@ RECURSE
   THEN ;

\ A side of an effect on row BASE, element 0 deepest, each type instantiated
\ over OWNER's arguments and pushed as a parsed signature's type is.
: EFFECT-SIDE ( n n n -- n ) {: owner:n side:n base:n :}
   base
   side SCHEMA-ROW-COUNT@ 0 ?do
      owner side i SCHEMA-ROW-ELEM@ TFC-USE SCHEMA-TERM-FOR swap PUSH-LOGICAL
   loop ;

\ The input and output rows of effect node NODE on row BASE.
: EFFECT-ROWS-ON ( n n -- n n ) {: node:n base:n :}
   node PARAM-SPAN EFFECT-OWNER {: owner:n :}
   node EFFECT-KINDS
   owner node SCHEMA-QUOT-DIN@ base EFFECT-SIDE
   owner node SCHEMA-QUOT-DOUT@ base EFFECT-SIDE ;

\ The term type node NODE gives, its parameters the effect's variables, as
\ EFFECT-ROWS-ON gives a side's type.
: EFFECT-TYPE ( n -- n ) {: node:n :}
   node PARAM-SPAN EFFECT-OWNER {: owner:n :}
   node EFFECT-KINDS
   owner node TFC-USE SCHEMA-TERM-FOR ;

\ A layout value's members on one row. The caller gives a resolved family term
\ with the family's argument count: schemas index parameters by position.
: MEMBER+ ( n n n -- n ) {: term:n root:n row:n :}
   term root SCHEMA-ROOT@ TFC-ASK SCHEMA-TERM-FOR row MK-PUSH ;
: FIELD-MEMBERS ( n n n -- n ) {: term:n fam:n row:n :}
   row
   fam TFAM-FLD-COUNT@ 0 ?do term fam TFAM-FLD-START@ i + PF-SCH@ rot MEMBER+ loop ;
: VARIANT-MEMBERS ( n n n -- n ) {: term:n vid:n row:n :}
   row
   vid SUMV-PAY-N 0 ?do term vid i SUMV-PAY-ROOT rot MEMBER+ loop ;
: MEMBERS-BUILD ( n n -- n ) {: term:n fam:n :}
   fam TFAM-PRODUCT? IF term fam FRESH MK-ROW FIELD-MEMBERS EXIT THEN
   FRESH MK-ROW
   fam TFAM-VAR-COUNT@ 0 ?do term fam TFAM-VAR-START@ i + rot VARIANT-MEMBERS loop ;
\ The parameters a quotation in schema NODE names, one bit each: a question
\ lays such a quotation's cells out by the bindings of the moment.
: QUOT-PARAM-MASK ( n -- n ) {: node:n :}
   node SCHEMA-QUOT? IF node SCH-PARAM-MASK EXIT THEN
   node SCHEMA-PTR? IF node SCHEMA-A@ RECURSE EXIT THEN
   node SCHEMA-APP? IF
      0  node SCHEMA-C@ 0 ?do node SCHEMA-B@ i + SCHEMA-ROOT@ RECURSE or loop
      EXIT
   THEN
   0 ;
\ A row is built once per instance under one TFM-EPOCH and kept for the
\ definition, unless a quotation in it names a parameter.
: TFAM-MEMBERS ( n -- n ) {: term0:n :}
   term0 T-UNSTALE {: term:n :}
   term PARAM>FAM {: fam:n :}
   term PARAM>ARGC fam TFAM-ARITY@ <> IF
      s" tfam: layout members need the family's arity" EXIT-STATUS:INTERNAL die THEN
   term MEMBERS-FIND IF TFM-EPOCH @ = IF EXIT THEN ELSE drop THEN drop
   term fam MEMBERS-BUILD {: row:n :}
   fam 0 [: QUOT-PARAM-MASK ;] DECL-ROOTS-OR 0= IF term row TFM-EPOCH @ MEMBERS-KEEP THEN
   row ;
: TFAM-MEMBERS-INSTALL ( -- ) [: TFAM-MEMBERS ;] is TFAM-MEMBERS-XT ;
TFAM-MEMBERS-INSTALL

\ Whether term lays its fields in storage: a product no policy collapses.
: PLACED-PRODUCT? ( n -- bool ) {: term:n :}
   term TAG T-PARAM <> IF RES-FALSE EXIT THEN
   term PARAM>FAM {: fam:n :}
   fam 0 < IF RES-FALSE EXIT THEN
   fam TFAM-PRODUCT?  fam TFAM-BOXED-OR-NICHE? 0=  and ;

\ Field id's byte offset and storage bytes in the product term: a family
\ without arguments reads its committed row.
: FIELD-PLACE ( n n -- n n ) {: term:n id:n :}
   term PARAM>FAM TFAM-ARITY@ 0= IF id PF-BYTE-OFF@ id PF-BYTES@ EXIT THEN
   term id TFAM-INST-FIELD@ ;

\ Files the places of term's stack cells, in stack order, for its value at byte
\ off in size bytes: a field in its own place, any other cell a cell each.
: TERM-PLACES+ ( n n n -- ) {: term0:n off:n size:n :}
   term0 T-UNSTALE {: term:n :}
   term PLACED-PRODUCT? IF
      term PARAM>FAM {: fam:n :}
      fam TFAM-FLD-COUNT@ 0 ?do
         fam TFAM-FLD-START@ i + {: id:n :}
         term id FIELD-PLACE {: at:n bytes:n :}
         id PF-FLAGS@ PF-FLAG-BUFFER = IF
            id PF-CELLS@ 0 ?do off at + i CELL * + CELL RES-FALSE WF-PLACE+ loop
         ELSE
            term id PF-SCH@ SCHEMA-ROOT@ TFC-ASK SCHEMA-TERM-FOR
            off at +  bytes  RECURSE
         THEN
      loop
      EXIT
   THEN
   term T-WIDTH {: w:n :}
   w 1 = IF off size term CC-BOOL MK-CON = WF-PLACE+ EXIT THEN
   w 0 ?do off i CELL * + CELL RES-FALSE WF-PLACE+ loop ;

\ The places column of a value of the resolved term in its storage, 0 when
\ each stack cell lies at its own cell, which files nothing.
: TFAM-INST-PLACES ( n -- n ) {: term:n :}
   term T-UNSTALE PLACED-PRODUCT? 0= IF 0 EXIT THEN
   WFP-N @ {: start:n :}
   term 0 CELL TERM-PLACES+
   start BEGIN dup WFP-N @ < WHILE
      dup WFP@ {: r:^ :}
      r @  over start - CELL * <>  r CELL + @ CELL <>  or IF drop start 1 + EXIT THEN
      1 +
   REPEAT drop
   start WFP-N !  0 ;

\ What an offset child's output points at, from the record's pointee A.
: CHILD-POINTEE ( n n -- n ) {: shape:n a:n :}
   shape CHILD-ABI:CELL-OFF = IF a EXIT THEN
   shape CHILD-ABI:PTR-OFF = IF FRESH MK-VAR MK-PTR EXIT THEN
   shape CHILD-ABI:BYTE-OFF = IF CC-U8 MK-CON EXIT THEN
   s" tfam: unknown child shape" EXIT-STATUS:INTERNAL die ;

\ Letters the type variable ID in NMAP as a signature spells parameter INDEX.
: FRESH-LETTER ( n n -- ) {: id:n index:n :}
   index TFAM-DECL-PARAM>CHAR 0= IF drop EXIT THEN
   97 - id swap NMAP! ;

\ A fresh variable for parameter INDEX of FAM, kinded as a signature kinds the
\ parameter it spells there and lettered as signature parameter LETTER.
: FRESH-LETTERED ( n n n -- n ) {: fam:n index:n letter:n :}
   FRESH {: id:n :}
   id letter FRESH-LETTER
   fam index TFAM-PK@ {: pk:n :}
   pk PK-SCOPE = IF id TVK-SCOPE! THEN
   pk PK-REGION = IF id TVK-REGION! THEN
   id MK-VAR ;

: FRESH-PARAM ( n n -- n ) dup FRESH-LETTERED ;

\ The family FAM over fresh type variables, one per parameter and lettered as
\ it: a built row's stored kinds are decided for lettered variables only.
: TFAM-FRESH-TERM ( n -- n ) {: fam:n :}
   PARAM-SCR-N @ {: base:n :}
   fam TFAM-ARITY@ 0 ?do fam i FRESH-PARAM PARAM-SCR+ loop
   base fam TFAM-NAME$ fam MK-PARAM ;

\ A field accessor's input row over a fresh row BASE, `^F<..>`, from the
\ committed field id FID, and its family term TERM, whose arguments the field's
\ type reads.
: FIELD-IN ( n -- n n n ) {: fid:n :}
   fid PF-FAM@ {: fam:n :}
   fam TFAM-FRESH-TERM {: term:n :}
   term TFC-ARGS!
   FRESH MK-ROW {: base:n :}
   term MK-PTR base MK-PUSH  base  term ;

\ Whether instance TERM keeps member SHAPE PARAM's declared number.
: MEMBER-KEPT? ( n n n -- bool ) {: shape:n param:n term:n :}
   shape CHILD-ABI:INDEX = IF term TFAM-INST-STRIDE? EXIT THEN
   shape param term MEMBER-AT IF shape param rot MEMBER-MOVED? 0= EXIT THEN
   drop RES-FALSE ;

\ Holds TERM's variables to keep member SHAPE PARAM's number, trailed. A build's
\ raises stand: nothing unwinds the trail between them and its rows' publishing.
: MEMBER-HOLD ( n n n -- bool ) {: shape:n param:n term:n :}
   term
   [: dup shape param rot MEMBER-STORE-READS? IF drop 2 ELSE
      shape param rot MEMBER-OWN-READS? IF 1 ELSE 0 THEN THEN ;]
   [: shape param rot MEMBER-KEPT? ;] HOLD-WIDTHS ;

: SPAN-U8 ( -- n )
   SPAN-FAM @ {: fam:n :}
   PARAM-SCR-N @ {: pbase:n :}
   CC-U8 MK-CON PARAM-SCR+
   pbase fam TFAM-NAME$ fam MK-PARAM ;

\ A plain field accessor's rows and byte offset, from the committed field id
\ FID: it takes `^F<..>` and answers `^T`, T the field's type over the
\ same arguments.
: TFAM-FIELD-ROWS ( n -- n n n ) {: fid:n :}
   fid FIELD-IN {: din:n base:n term:n :}
   CHILD-ABI:FIELD fid term MEMBER-HOLD drop
   fid PF-SCH@ SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM {: ft:n :}
   din  ft MK-PTR base MK-PUSH  fid PF-BYTE-OFF@ ;

\ A BUFFER field's accessor's rows and field id, from the committed field id
\ FID: it takes `^F<..>` and answers the field's bytes as `SPAN:span<u8>`,
\ laid base below len as SPAN:MAKE lays it.
: TFAM-SPAN-ROWS ( n -- n n n ) {: fid:n :}
   fid FIELD-IN {: din:n base:n term:n :}
   CHILD-ABI:SPAN fid term MEMBER-HOLD drop
   din  SPAN-U8 base PUSH-LOGICAL  fid ;

\ AT's rows and stride in bytes, from the family id FAM: it takes `^F<..> n`
\ and answers `^F<..>`, the count an integer as `record-at` takes it.
: TFAM-AT-ROWS ( n -- n n n ) {: fam:n :}
   fam TFAM-FRESH-TERM {: term:n :}
   CHILD-ABI:INDEX fam term MEMBER-HOLD drop
   FRESH MK-ROW {: base:n :}
   term MK-PTR base MK-PUSH  CC-N MK-CON swap MK-PUSH
   term MK-PTR base MK-PUSH
   fam TFAM-BYTES@ ;

\ An initialized record's receiver over the family term TERM of arity AR,
\ `mut-view<p,q,a,init<i,TERM>>`, its variables lettered after TERM's.
: INIT-RECEIVER ( n n -- n ) {: term:n ar:n :}
   C2-INIT-FAM @ 0 ar 3 + FRESH-LETTERED {: scope:n :}
   PARAM-SCR-N @ {: base:n :}
   scope PARAM-SCR+ term PARAM-SCR+
   base s" init" C2-INIT-FAM @ MK-PARAM {: elem:n :}
   PARAM-SCR-N @ {: vbase:n :}
   3 0 ?do C2-MUT-FAM @ i ar i + FRESH-LETTERED PARAM-SCR+ loop
   elem PARAM-SCR+
   vbase s" mut-view" C2-MUT-FAM @ MK-PARAM ;

\ An initialized field accessor's rows and field id, from its shape and the
\ committed field id FID: INIT-GET takes the receiver and answers it and the
\ field's T over the family's arguments; INIT-SET takes both and answers the
\ receiver.
: TFAM-INIT-ROWS ( n n -- n n n ) {: shape:n fid:n :}
   fid PF-FAM@ {: fam:n :}
   fam TFAM-FRESH-TERM {: term:n :}
   term TFC-ARGS!
   fid PF-SCH@ SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM {: ft:n :}
   term fam TFAM-ARITY@ INIT-RECEIVER {: view:n :}
   view FRESH MK-ROW PUSH-LOGICAL {: bare:n :}
   ft bare PUSH-LOGICAL {: full:n :}
   shape CHILD-ABI:INIT-GET = IF bare full ELSE full bare THEN
   fid ;

\ A value child's rows: it answers its number, `( -- n )`.
: VALUE-ROWS ( n -- n n n ) {: v:n :}
   FRESH MK-ROW {: base:n :}
   base  CC-N MK-CON base MK-PUSH  v ;

\ An offset child's rows and offset, from its shape and byte offset.
: OFFSET-ROWS ( n n -- n n n ) {: shape:n off:n :}
   FRESH MK-ROW  FRESH MK-VAR {: base:n a:n :}
   a MK-PTR base MK-PUSH
   shape a CHILD-POINTEE MK-PTR base MK-PUSH
   off ;

\ A storage companion's rows: RELEASE takes nothing, `( -- )`, and BIND, GROW
\ and RESERVE take a count, `( n -- )`. Its body value is unread.
: COMPANION-ROWS ( n -- n n n ) {: shape:n :}
   FRESH MK-ROW {: base:n :}
   shape CHILD-ABI:RELEASE = IF base base 0 EXIT THEN
   CC-N MK-CON base MK-PUSH  base  0 ;

: COMPANION? ( n -- bool ) {: shape:n :}
   shape CHILD-ABI:BIND =  shape CHILD-ABI:GROW = or
   shape CHILD-ABI:RESERVE = or  shape CHILD-ABI:RELEASE = or ;

\ ROW with `^ARENA:arena` pushed.
: ARENA-ARG ( n -- n ) {: row:n :}
   s" ARENA" s" arena" TFAM-FIND drop
   TFAM-FRESH-TERM MK-PTR row MK-PUSH ;

\ ROW with the action `[ ^T -- ]` pushed.
: ACTION-ARG ( n n -- n ) {: term:n row:n :}
   FRESH MK-QROW {: q:n :}
   term MK-PTR q MK-PUSH  q  FRESH MK-QROW dup MK-QUOT  row MK-PUSH ;

: STORED-IN ( n n n -- n ) {: shape:n term:n base:n :}
   shape CHILD-ABI:STORED =  shape CHILD-ABI:USER = or
   shape CHILD-ABI:WORK = or  shape CHILD-ABI:HEAP-NEW = or IF base EXIT THEN
   shape CHILD-ABI:ARENA-NEW = IF base ARENA-ARG EXIT THEN
   shape CHILD-ABI:ARENA-DISPOSE = IF term  base ARENA-ARG  ACTION-ARG EXIT THEN
   CC-N MK-CON base MK-PUSH ;

\ A typed storage child's input and output rows over the stored type's term T:
\ STORED, USER, WORK and HEAP-NEW answer `( -- ^T )`, the indexed shapes
\ `( n -- ^T )`, HEAP-RELEASE `( ^T -- )`, ARENA-NEW
\ `( ^ARENA:arena -- ^T )` and ARENA-DISPOSE
\ `( ^ARENA:arena [ ^T -- ] -- ^T )`. It takes no NEW, so T, which the
\ storage parse just made, stays live.
: TFAM-STORED-ROWS ( n n -- n n ) {: shape:n term:n :}
   FRESH MK-ROW {: base:n :}
   shape CHILD-ABI:HEAP-RELEASE = IF
      term MK-PTR base MK-PUSH  base EXIT
   THEN
   shape term base STORED-IN
   term MK-PTR base MK-PUSH ;

\ A payload pushes as a signature's type does, so construct and MATCH share one
\ representation.
: TFC-PUSH-PAY ( n n -- n ) PUSH-LOGICAL ;
: TFC-PAY-ROW ( n n n -- n ) {: vid:n row0:n mode:n :}
   row0 TFC-ROW !
   0 TFC-J !
   BEGIN TFC-J @ vid SUMV-PAY-N < WHILE
      vid TFC-J @ SUMV-PAY-ROOT SCHEMA-ROOT@ mode TFC-SCH-TERM
      TFC-ROW @ TFC-PUSH-PAY TFC-ROW !
      TFC-J @ 1 + TFC-J !
   REPEAT
   TFC-ROW @ ;

: TFC-FAM-TERM ( n -- n ) {: fam:n :}     \ family<v0,..> output term over the minted vars
   PARAM-SCR-N @ {: base:n :}
   0 TFC-I !
   BEGIN TFC-I @ fam TFAM-ARITY@ < WHILE
      TFC-I @ cells TFC-VARS + @ PARAM-SCR+
      TFC-I @ 1 + TFC-I !
   REPEAT
   base fam TFAM-NAME$ fam MK-PARAM ;

\ A product's MAKE or UNMAKE rows over FAM's lettered variables, from its make
\ or unmake variant: MAKE takes the fields and answers the value, UNMAKE the
\ reverse. Its body is a cast, so its value is unread. A value of closed width
\ is one logical cell, which the signature check and record read as its run;
\ one of width 0 pushes nothing.
: PROD-ROWS ( n n -- n n n ) {: shape:n fam:n :}
   fam TFAM-FRESH-TERM {: term:n :}
   term TFC-ARGS!
   fam TFAM-VAR-START@
   shape CHILD-ABI:UNMAKE = IF 1 + THEN {: vid:n :}
   FRESH MK-ROW {: base:n :}
   vid base  shape CHILD-ABI:UNMAKE = IF TFC-USE ELSE TFC-STORE THEN  TFC-PAY-ROW {: pay:n :}
   term LOGICAL-KNOWN?  term T-WIDTH 0 >  and IF term base MK-PUSH
   ELSE term base PUSH-LOGICAL THEN {: value:n :}
   shape CHILD-ABI:MAKE = IF pay value ELSE value pay THEN
   0 ;

\ A DEFTYPE converter's, or a payload-free family's TAG's, rows over FAM,
\ between its base (n, or the one field of a family over a base) and the
\ nominal. Its body is a cast: the value is unread.
: NOMINAL-ROWS ( n n -- n n n ) {: shape:n fam:n :}
   FRESH MK-ROW {: base:n :}
   fam TFAM-FLD-COUNT@ 1 = IF
      fam TFAM-FLD-START@ PF-SCH@ SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM
      base TFC-PUSH-PAY
   ELSE CC-N MK-CON base MK-PUSH THEN {: val:n :}
   fam TFAM-FRESH-TERM base PUSH-LOGICAL {: nom:n :}
   shape CHILD-ABI:NOMINAL-IN = IF val nom ELSE nom val THEN
   0 ;

\ A VARIANT child's rows from its variant id: it takes nothing and answers its
\ payload-free family's value, whose one cell is the tag, its body value.
: VARIANT-ROWS ( n -- n n n ) {: vid:n :}
   FRESH MK-ROW {: base:n :}
   base  vid SUMV-FAM@ TFAM-FRESH-TERM base PUSH-LOGICAL  vid SUMV-TAG@ ;

\ A child word's input row, output row and body value, from its CHILD-ABI SHAPE
\ and PARAM, in fresh checker terms.
: TFAM-CHILD-ROWS ( n n -- n n n ) {: shape:n param:n :}
   NEW
   shape CHILD-ABI:FIELD = IF param TFAM-FIELD-ROWS EXIT THEN
   shape CHILD-ABI:SPAN = IF param TFAM-SPAN-ROWS EXIT THEN
   shape CHILD-ABI:INDEX = IF param TFAM-AT-ROWS EXIT THEN
   shape CHILD-ABI:VALUE = IF param VALUE-ROWS EXIT THEN
   shape CHILD-ABI:VARIANT = IF param VARIANT-ROWS EXIT THEN
   shape CHILD-ABI:INIT-GET = IF shape param TFAM-INIT-ROWS EXIT THEN
   shape CHILD-ABI:INIT-SET = IF shape param TFAM-INIT-ROWS EXIT THEN
   shape CHILD-ABI:MAKE = IF shape param PROD-ROWS EXIT THEN
   shape CHILD-ABI:UNMAKE = IF shape param PROD-ROWS EXIT THEN
   shape CHILD-ABI:NOMINAL-IN = IF shape param NOMINAL-ROWS EXIT THEN
   shape CHILD-ABI:NOMINAL-OUT = IF shape param NOMINAL-ROWS EXIT THEN
   shape COMPANION? IF shape COMPANION-ROWS EXIT THEN
   shape param OFFSET-ROWS ;

\ Variant VID's payload cells at family term TERM's arguments, as TFW-SUM
\ measures a variant. A nested instance needs no pads of its own here: each
\ width recurses through its arguments, an open var one cell.
: TFC-VAR-PAYCELLS ( n n -- n ) {: vid:n term:n :}
   term PARAM>ARGC {: count:n :}
   term 0 count TERM-FRAME
   vid 0 count  vid SUMV-NAMED-PAYLOAD? IF TFW-SUMV-NAMED ELSE TFW-SUMV THEN ;

EXPORT CHECK:MD-CONSTRUCT-WIDE
EXPORT CHECK:MD-FAM-AMBIG
EXPORT CHECK:MD-MEMBER-TOP
EXPORT CHECK:MDIAG!
EXPORT CHECK:OK
\ Extra pads = instantiated pads - declared pads; instantiated pads =
\ instantiated payload slots - instantiated payload cells. Only a SUM or ENUM
\ has a tag cell; a product family's whole width is payload (scg<scinr>, a
\ parametric STRUCTURE at a width-2 leaf, is width 3, all payload: subtracting a
\ tag would report extra -1), so TFC-TAG-CELLS keys the subtraction off the
\ family kind.
\ A negative extra on a construct (the widest declared variant is not the
\ widest instantiated one, or a non-widest variant grows more) is a
\ contradiction: its lowering pushes the declared pads and can only add cells,
\ so no sound lowering exists and it is rejected unconditionally, a candidate
\ probe included. A MATCH arm reads only the instantiated pads.
: TFC-XPAD-NARROW-REJECT ( -- )   \ certified instantiated width contradicts add-only lowering: never certify
   MD-CONSTRUCT-WIDE MDIAG!  0 OK ! -1 FAILSET ! ;

: TFC-TAG-CELLS ( n -- n )   \ layout tag cells for a family: 1 for a tagged SUM/ENUM, 0 for a tagless product family
   dup TFAM-SUM? IF drop 1 EXIT THEN
   TFAM-ENUM? IF 1 ELSE 0 THEN ;

\ A niche value is one cell; MATCH and construct work on its stack-cell-tag
\ bundle, the cell and then a tag (0 for a zero cell, else 1).
: TFC-BUNDLE-CELLS ( n n -- n ) {: fam:n term:n :}
   term T-WIDTH
   fam TFAM-NICHE? IF 1 + THEN ;

\ The lowering pushes what the family declares and can only add: it calls the
\ generated constructor (declared pads and tag, whatever the instantiation) or
\ reads the declared pads from the registry for a `construct`, and pushes the
\ difference as zeros. MWIN-CELLS! files the difference under the judged token;
\ a construction that adds nothing files nothing. A niche family counts its
\ bundle, so a construct of either variant adds nothing.
: TFC-CON-XPAD ( n n n -- n ) {: fam:n vid:n famterm:n :}
   fam famterm TFC-BUNDLE-CELLS fam TFC-TAG-CELLS -
   vid famterm TFC-VAR-PAYCELLS -
   fam TFAM-SLOTS@ vid SUMV-PAYCELLS@ - - ;

: TFC-CON-XPAD-RECORD ( n n n -- )
   TFC-CON-XPAD {: extra:n :}
   extra 0 > IF extra MWIN-CELLS! EXIT THEN
   extra 0 < IF TFC-XPAD-NARROW-REJECT THEN ;   \ add-only lowering cannot remove the surplus

\ MATCH takes a SUM or ENUM family whose width no open argument decides, so
\ `TFC-BUNDLE-CELLS 1 -` needs no guard; a niche family's empty arm files a pad.
: TFAM-MATCH-PADS-RECORD ( n n -- ) {: vid:n term:n :}
   term T-RES {: rt:n :}
   vid SUMV-FAM@ rt TFC-BUNDLE-CELLS 1 -
   vid rt TFC-VAR-PAYCELLS -
   MWIN-CELLS! ;

: TFAM-ACTIVE-PKG$ ( -- str )        \ authenticated package ("" at top level)
   CHECKER-AUTH-PACKAGE$ ;

\ The family a schema node applies, else 0 false.
: TFAM-NODE-FAM ( n -- n bool ) {: node:n :}
   node SCHEMA-NODE-OK? 0= IF 0 RES-FALSE EXIT THEN
   node SCHEMA-APP? 0= IF 0 RES-FALSE EXIT THEN
   node SCHEMA-A@ RES-TRUE ;

: TFAM-CONSTRUCT-KIND ( n -- n bool ) {: id:n :}
   id TFAM-SUM? id TFAM-ENUM? or 0= IF MD-CON-KIND MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   id RES-TRUE ;

\ The active package's own family of folded tail ns, which construct may
\ name: inside a part `A:B` the part's, then A's, since a part is A's code.
: TFAM-OWN-FIND ( str -- n bool ) {: ns:str :}
   TFAM-ACTIVE-PKG$ {: ps:str :}
   ps ns TFAM-FIND IF RES-TRUE EXIT THEN
   ps CHECKER-COLON-SCAN drop 0= IF RES-FALSE EXIT THEN
   drop ps TOP$ ns TFAM-FIND ;

\ The active package's family source token t names, ns its folded spelling,
\ judged by the require check at t.
: TFAM-CONSTRUCT-FAM ( str str -- n bool ) {: t:str ns:str :}
   ns TFAM-OWN-FIND 0= IF drop MD-CON-FAM MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   {: id:n :}
   t id TFAM-REQUIRE-CK
   id TFAM-CONSTRUCT-KIND ;

\ A node's family under the owner rule a spelled one meets: the active
\ package's own, or inside a part `A:B` A's.
: TFAM-CONSTRUCT-NODE ( n -- n bool ) {: node:n :}
   node TFAM-NODE-FAM 0= IF drop MD-CON-FAM MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   {: id:n :}
   TFAM-ACTIVE-PKG$ {: ps:str :}
   ps id TFAM-PKG-MATCH? 0= IF
      ps CHECKER-COLON-SCAN drop 0= IF MD-CON-FAM MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
      ps TOP$ id TFAM-PKG-MATCH? 0= IF MD-CON-FAM MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   THEN
   id TFAM-CONSTRUCT-KIND ;

\ Whether ROW's top cell is the unstale hidden slot SLOT of family FAM.
: TFC-GROUP-CELL? ( n n n -- bool )
   {: row:n fam:n slot:n :}
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF RES-FALSE EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   t PARAM>FAM fam <> IF RES-FALSE EXIT THEN
   t HIDDEN-SLOT@ slot = ;


\ Whether ROW's top cells are the hidden slots TOP down to 0 of family FAM.
: TFC-GROUP-CELLS? ( n n n -- bool )
   {: row:n fam:n top:n :}
   row top
   BEGIN dup 0 >= WHILE                       \ ( row slot )
      2dup fam swap TFC-GROUP-CELL? 0= IF 2drop RES-FALSE EXIT THEN
      swap R-RES P>REST swap 1 -
   REPEAT 2drop RES-TRUE ;


\ The value DEPTH cells below the live top and its width: a whole hidden group's logical term, any
\ other cell's type at width 1; width 0 for a stale or missing cell or a partial group.
: TFC-LIVE-GROUP ( n -- n n )
   {: depth:n :}
   DCUR @ depth
   BEGIN dup 0 > WHILE                        \ ( row cells-left )
      over R-RES TAG S-PUSH <> IF 2drop 0 0 EXIT THEN
      swap R-RES P>REST swap 1 -
   REPEAT drop {: row:n :}
   row R-RES {: node:n :}
   node TAG S-PUSH <> IF 0 0 EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t TAG T-STALE = IF 0 0 EXIT THEN
   t HIDDEN-PARAM? 0= IF t 1 EXIT THEN
   t T-WIDTH {: w:n :}
   row t PARAM>FAM w 1 - TFC-GROUP-CELLS? 0= IF 0 0 EXIT THEN
   t MK-LOGICAL w ;


\ The parameters NODE names outside every `^`, one bit each; a slot its family
\ holds only beneath `^` counts as beneath one, and a quotation holds all it names.
: SCH-BARE-MASK ( n -- n ) {: node:n :}
   node SCHEMA-PARAM? IF 1 node SCHEMA-A@ lshift EXIT THEN
   node SCHEMA-QUOT? IF node SCH-PARAM-MASK EXIT THEN
   node SCHEMA-APP? 0= IF 0 EXIT THEN
   node SCHEMA-C@ 0= IF 0 EXIT THEN
   node SCHEMA-A@ TFAM-BARE-MASK-FWD {: bare:n :}
   0  node SCHEMA-C@ 0 ?do
      1 i lshift bare and 0<> IF
         node SCHEMA-B@ i + SCHEMA-ROOT@ RECURSE or
      THEN
   loop ;

\ The slots whose argument a family's members hold outside every `^`, or
\ never name: a phantom argument counts as held by value.
: TFAM-BARE-MASK ( n -- n ) {: fam:n :}
   fam STORE-ALL [: SCH-BARE-MASK ;] TFAM-ROOTS-OR
   fam STORE-ALL [: SCH-PARAM-MASK ;] TFAM-ROOTS-OR invert or ;
: TFAM-BARE-MASK-INSTALL ( -- ) [: TFAM-BARE-MASK ;] is TFAM-BARE-MASK-FWD ;
TFAM-BARE-MASK-INSTALL


\ Binds each parameter schema NODE names to its closed part of T, through pointers and same-family
\ applications, and answers those it decides; a quotation decides all it names and binds none.
\ With OPEN a parameter held by value also binds a whole layout value, never a hidden cell.
: TFC-MATCH-PAY ( n n bool -- n ) {: node:n t:n open:bool :}
   t T-RES {: r:n :}
   node SCHEMA-PARAM? IF
      r TYPE-REP-CLOSED? 0=  open r LAYOUT-PARAM? and r HIDDEN-PARAM? 0= and 0=  and IF 0 EXIT THEN
      r node SCHEMA-A@ cells TFC-VARS + !
      1 node SCHEMA-A@ lshift EXIT
   THEN
   node SCHEMA-QUOT? IF node SCH-PARAM-MASK EXIT THEN
   node SCHEMA-PTR? IF
      r TAG T-PTR <> IF 0 EXIT THEN
      node SCHEMA-A@ r PTR>INNER RES-FALSE RECURSE EXIT
   THEN
   node SCHEMA-APP? 0= IF 0 EXIT THEN
   r TAG T-PARAM <> IF 0 EXIT THEN
   r PARAM>FAM node SCHEMA-A@ <> IF 0 EXIT THEN
   0  node SCHEMA-C@ 0 ?do
      node SCHEMA-B@ i + SCHEMA-ROOT@  r i PARAM>ARG  open RECURSE or
   loop ;


\ Payload J of VID over the value DEPTH cells down: MASK with the parameters that value decides
\ (TFC-MATCH-PAY) and the next payload's depth, or MASK and -1 where the stack holds no whole value.
: TFC-LIVE-PAY ( n n n n -- n n )
   {: mask:n j:n depth:n vid:n :}
   depth TFC-LIVE-GROUP {: lt:n w:n :}
   w 0= IF mask -1 EXIT THEN
   vid j SUMV-PAY-ROOT SCHEMA-ROOT@ lt  TOP-STEP @ 0=  TFC-MATCH-PAY  mask or
   depth w + ;


\ Mints FAM's vars and binds those VID's payloads on the stack decide, from the top payload down
\ to the first the stack does not hold whole; answers the parameters they decide.
: TFC-LIVE-VARS ( n n -- n )
   {: fam:n vid:n :}
   fam TFC-MINT-OPEN
   vid SUMV-PAY-N {: np:n :}
   0 0                                        \ ( mask depth )
   np 0 ?do
      dup 0 < IF leave THEN
      np 1 - i -  swap vid TFC-LIVE-PAY
   loop drop ;


\ Whether a construction over T in a definition leaves T's open width to the definition's
\ unify: a payload on the stack binds what it decides, the consumer any other.
: TFC-CONSUMER-OPEN? ( n -- bool ) {: t:n :}
   TOP-STEP @ 0=  t LAYOUT-WIDTH-OPEN? and ;

\ Lets each open var FAM's width reads that no live payload decided take a value of any width.
: TFC-UNSIZE-OPEN ( n -- ) {: fam:n :}
   fam TFAM-ARITY@ 0 ?do
      fam i TFAM-WIDTH-SLOT? IF
         i cells TFC-VARS + @ T-RES dup ISVAR IF PAY TVK-UNSIZED! ELSE drop THEN
      THEN
   loop ;


\ The seed: a parameter comes from the payload on the stack that decides it, or is left to the
\ definition's unify (TFC-CONSUMER-OPEN?); any other open seed fails closed at the step.
: TFC-SEED ( n n -- n bool )
   {: fam:n vid:n :}
   fam TFAM-ARITY@ 0= IF 0 RES-FALSE EXIT THEN
   fam vid TFC-LIVE-VARS drop
   fam TFC-FAM-TERM {: t:n :}
   t SEED-TERM? IF t RES-TRUE EXIT THEN
   t TFC-CONSUMER-OPEN? IF t RES-TRUE EXIT THEN
   0 RES-FALSE ;


\ The construct step for (FAM, VID) over DT SEEDED, which TFC-SEED answers before TFC-ARGS! rewrites
\ the TFC-VARS it walks: a seeded closed layout arg expands payload and output even at width 1.
: TFC-CONSTRUCT-STEP-VID ( n n n bool -- )
   {: fam:n vid:n dt:n seeded:bool :}
   seeded IF dt TFC-ARGS! ELSE fam TFC-MINT-OPEN THEN
   seeded IF dt TFC-CONSUMER-OPEN? ELSE RES-FALSE THEN {: left:bool :}
   left IF fam TFC-UNSIZE-OPEN THEN
   FRESH MK-ROW {: base:n :}
   vid base TFC-STORE TFC-PAY-ROW {: din:n :}
   fam TFC-FAM-TERM {: famterm:n :}
   seeded IF
      dt LAYOUT-WIDTH-OPEN? 0= IF fam vid famterm TFC-CON-XPAD-RECORD THEN
   THEN
   famterm base PUSH-LOGICAL {: dout:n :}
   din dout RECORDED-STEP
   left IF famterm vid PADQ-ADD EXIT THEN
   seeded IF
      dt LAYOUT-WIDTH-OPEN? IF CONSTRUCT-WIDE-STAGED-REJECT THEN
   THEN ;

\ The pads queued construction K adds after the definition's unify, an undecided
\ width var one cell; a variant needing fewer pads than it declares is rejected.
: TFC-PAD-SETTLE ( n -- ) {: k:n :}
   FAILSET @ 0= {: open:bool :}
   k PADQ-AT {: p:^ :}
   p @ T-RES {: famterm:n :}
   p CELL + @ {: vid:n :}
   vid SUMV-FAM@ {: fam:n :}
   famterm TFC-ARGS!
   fam vid famterm TFC-CON-XPAD {: extra:n :}
   extra 0 < IF TFC-XPAD-NARROW-REJECT  k open PADQ-PIN EXIT THEN
   extra p 3 cells + ! ;

: TFC-PADS-SETTLE ( -- )
   PADQ-N @ 0 ?do i TFC-PAD-SETTLE loop ;

: TFAM-CONSTRUCT-STEP ( str n -- bool ) {: ns:str fam:n :}
   fam ns SUMV-FIND 0= IF drop MD-CON-VAR MDIAG-COMPILE! RES-FALSE EXIT THEN
   {: vid:n :}
   fam vid 2dup TFC-SEED TFC-CONSTRUCT-STEP-VID
   RES-TRUE ;

\ TFAM-CTOR-STEP? ( sym -- bool ): a generated-constructor call TFC-SEED seeds takes the construct
\ step, a product's UNMAKE the reversed one (TFAM-UNMAKE-STEP?); any other runs DO-TOK's word call.

: SUMV-FROM-CTOR-SYM ( n -- n bool ) {: sym:n :}   \ constructor word symbol -> variant id
   sym 0 <= IF 0 RES-FALSE EXIT THEN
   sym SYM-GEN {: gw:n :}
   gw GEN-KIND GEN-VARIANT = 0= IF 0 RES-FALSE EXIT THEN
   gw GEN-ID RES-TRUE ;

\ A product's two generated variants are make then unmake, the order sumtype.f
\ TDECL-PROD-PLAN generates their words in.
: TFAM-UNMAKE? ( n n -- bool ) {: fam:n vid:n :}
   fam TFAM-PRODUCT? 0= IF RES-FALSE EXIT THEN
   vid fam TFAM-VAR-START@ 1 + = ;

\ The construct step with its rows exchanged: the family value over the seeded
\ args is the input and the instantiated fields are the output, over one base
\ row. An open seeded term stays staged fail-closed, as it does for MAKE.
: TFAM-UNMAKE-STEP? ( n n -- bool )
   {: fam:n vid:n :}
   fam UNMAKE-SEED-LAYOUT 0= IF drop RES-FALSE EXIT THEN
   {: dt:n :}
   dt TFC-ARGS!
   fam TFC-FAM-TERM {: famterm:n :}
   FRESH MK-ROW {: base:n :}
   vid base TFC-USE TFC-PAY-ROW {: dout:n :}
   famterm base PUSH-LOGICAL {: din:n :}
   din dout RECORDED-STEP
   dt LAYOUT-WIDTH-OPEN? IF CONSTRUCT-WIDE-STAGED-REJECT THEN
   RES-TRUE ;

: TFAM-CTOR-STEP? ( n -- bool ) {: sym:n :}
   sym SUMV-FROM-CTOR-SYM 0= IF drop RES-FALSE EXIT THEN
   {: vid:n :}
   vid SUMV-FAM@ {: fam:n :}
   fam vid TFAM-UNMAKE? IF fam vid TFAM-UNMAKE-STEP? EXIT THEN
   fam vid TFC-SEED {: dt:n seeded:bool :}
   seeded 0= IF RES-FALSE EXIT THEN
   fam vid dt seeded TFC-CONSTRUCT-STEP-VID
   RES-TRUE ;

\ The family term of the `^F<..>` DEPTH cells below the live top; false for
\ any other cell, an open or stale one included.
: LIVE-RECEIVER ( n -- n bool ) {: depth:n :}
   DCUR @ depth 0 ?do
      R-RES dup TAG S-PUSH <> IF drop 0 RES-FALSE unloop EXIT THEN
      P>REST
   loop
   R-RES dup TAG S-PUSH <> IF drop 0 RES-FALSE EXIT THEN
   P>TYPE T-RES dup TAG T-PTR <> IF drop 0 RES-FALSE EXIT THEN
   PTR>INNER T-RES dup TAG T-PARAM <> IF drop 0 RES-FALSE EXIT THEN
   RES-TRUE ;

\ Member SHAPE PARAM's rows over the instance TERM: its published rows with the
\ family's variables replaced by TERM's arguments.
: MEMBER-ROWS ( n n n -- n n ) {: shape:n param:n term:n :}
   term TFC-ARGS!
   FRESH MK-ROW {: base:n :}
   term MK-PTR base MK-PUSH {: din:n :}
   shape CHILD-ABI:INDEX = IF
      CC-N MK-CON din MK-PUSH  term MK-PTR base MK-PUSH EXIT
   THEN
   shape CHILD-ABI:SPAN = IF din  SPAN-U8 base PUSH-LOGICAL EXIT THEN
   param PF-SCH@ SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM {: ft:n :}
   din  ft MK-PTR base MK-PUSH ;

\ Files member SHAPE PARAM's number NUM on the token, which T0 adds in place of
\ calling the member's word.
: MEMBER-FACT ( n n n -- ) {: shape:n param:n num:n :}
   REC-ON @ 0= IF EXIT THEN
   shape CHILD-ABI:INDEX = IF REC-IX @ num 0 CW-MEMBER-STRIDE CWIN-ADD EXIT THEN
   shape CHILD-ABI:SPAN = IF
      REC-IX @ num param PF-BYTES@ CW-MEMBER-SPAN CWIN-ADD EXIT
   THEN
   REC-IX @ num 0 CW-MEMBER-OFFSET CWIN-ADD ;

\ Records the entry name of TERM's family and, unless its width is one cell
\ whatever its arguments, each argument's, as T-WIDTH measures them.
: WIDTH-SPELLED ( n -- ) {: t:n :}
   t T-UNSTALE {: r:n :}
   r TAG T-PARAM <> IF EXIT THEN
   r PARAM>FAM {: fam:n :}
   fam 0 < IF EXIT THEN
   fam TFAM-PKG$ fam TFAM-NAME$ TYPES-WL COMPILE-READS:PAIR+
   fam TFAM-BOXED-OR-NICHE? IF EXIT THEN
   fam TFAM-LAYOUT? 0= IF EXIT THEN
   r PARAM>ARGC 0 ?do r i PARAM>ARG RECURSE loop ;

: MEMBER-SPELLED ( n n n -- ) {: shape:n param:n term0:n :}
   term0 T-UNSTALE {: term:n :}
   term PARAM>ARGC 0 ?do
      shape param i MEMBER-READS? IF term i PARAM>ARG WIDTH-SPELLED THEN
   loop ;

\ Whether TERM is an instance of member SHAPE PARAM's family that leaves a
\ slot the number reads open, each such slot a plain variable.
: MEMBER-OPEN? ( n n n -- bool ) {: shape:n param:n term0:n :}
   term0 T-UNSTALE {: term:n :}
   term TAG T-PARAM <> IF RES-FALSE EXIT THEN
   shape param MEMBER-FAM {: fam:n :}
   term PARAM>FAM fam <> IF RES-FALSE EXIT THEN
   term PARAM>ARGC fam TFAM-ARITY@ <> IF RES-FALSE EXIT THEN
   RES-FALSE  term PARAM>ARGC 0 ?do
      shape param i MEMBER-READS?  term i SLOT-OPEN?  and IF
         term i PARAM>ARG T-UNSTALE ISVAR 0= IF drop RES-FALSE unloop EXIT THEN
         drop RES-TRUE
      THEN
   loop ;

\ A known receiver steps by its own number; top level rejects a moved one. An
\ open one of plain variables is held by marks; another takes the published row.
: TFAM-MEMBER-STEP? ( n -- bool ) {: sym:n :}
   sym SYM-MEMBER 0= IF 2drop RES-FALSE EXIT THEN {: shape:n param:n :}
   shape CHILD-ABI:INDEX = IF 1 ELSE 0 THEN LIVE-RECEIVER
   0= IF drop RES-FALSE EXIT THEN {: term:n :}
   shape param term MEMBER-AT 0= IF
      drop  shape param term MEMBER-OPEN? 0= IF RES-FALSE EXIT THEN
      shape param term MEMBER-HOLD 0= IF RES-FALSE EXIT THEN
      shape param term MEMBER-ROWS RECORDED-STEP
      shape param term MEMBER-SPELLED
      RES-TRUE EXIT
   THEN {: num:n :}
   TOP-STEP @ 0 <>  shape param num MEMBER-MOVED?  and IF
      MD-MEMBER-TOP MDIAG!  0 OK !  -1 FAILSET !  RES-TRUE EXIT
   THEN
   shape param term MEMBER-ROWS RECORDED-STEP
   shape param term MEMBER-SPELLED   \ a kept one still makes the part depend on the widths it reads
   TOP-STEP @ 0= IF shape param num MEMBER-FACT THEN
   RES-TRUE ;

\ MATCH resolution (docs/forth.md "Structures And Enums") follows signature
\ scope, not construct's owner-only rule: a family matches wherever a stack
\ signature can name it (TFAM-RESOLVE's scope, or PKG:tail), since a value of it
\ arrives only through such a signature. Only sum and enum kinds match. The arm
\ payload row instantiates the variant schema over the scrutinee's argument terms
\ in the TFC scratch vars, consumed at OF, so construct and nested matches may
\ interleave.
: TFAM-MATCH-KIND ( n -- n bool ) {: id:n :}
   id TFAM-SUM? id TFAM-ENUM? or 0= IF MD-FAM-KIND MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   id RES-TRUE ;

\ The family source token t names, ns its folded spelling.
: TFAM-MATCH-FAM ( str str -- n bool ) {: t:str ns:str :}
   TFAM-ACTIVE-PKG$ ns t TFAM-TOKEN-RESOLVE {: id:n sr:n :}
   sr SR-AMBIG = IF MD-FAM-AMBIG MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   sr SR-FOUND <> IF MD-FAM-UNKNOWN MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   id TFAM-MATCH-KIND ;

\ The family a node applies. EFFECT:NAMED resolved it as source does, so a
\ built match needs no scope resolve.
: TFAM-MATCH-NODE ( n -- n bool )
   TFAM-NODE-FAM 0= IF drop MD-FAM-UNKNOWN MDIAG-COMPILE! 0 RES-FALSE EXIT THEN
   TFAM-MATCH-KIND ;

: TFAM-MATCH-VARIANT ( str n -- n bool ) {: ns:str fam:n :}
   fam ns SUMV-FIND ;

: TFAM-MATCH-PAY ( n n n -- n ) {: vid:n term:n row:n :}   \ variant payload onto row
   term T-RES TFC-ARGS!
   vid term TFAM-MATCH-PADS-RECORD
   vid row TFC-USE TFC-PAY-ROW ;

\ Fixed storage walks a field's instantiated schema. A stored product lays its
\ fields as its rows do, at the instance's offsets; a sum holds its stack image,
\ each payload in its cells, a product among them one cell per field.
\ The stored type has already passed CHECKER-STORAGE-INFO's closed-layout gate.
: TFAM-STORAGE-QUOT? ( n -- bool ) T-RES TAG T-QUOT = ;
: TFAM-STORAGE-PRODUCT? ( n -- n bool )
   T-RES dup TAG T-PARAM <> IF drop 0 RES-FALSE EXIT THEN
   PARAM>FAM dup TFAM-PRODUCT? IF RES-TRUE ELSE drop 0 RES-FALSE THEN ;
: TFAM-STORAGE-SUM? ( n -- n bool )
   T-RES dup TAG T-PARAM <> IF drop 0 RES-FALSE EXIT THEN
   PARAM>FAM dup TFAM-SUM? over TFAM-ENUM? or
   IF RES-TRUE ELSE drop 0 RES-FALSE THEN ;
: TFAM-FIELD-TERM ( n n -- n ) {: term:n field:n :}
   term TFC-ARGS!
   field PF-SCH@ SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM ;
\ A field's type, byte offset and storage bytes in a stored product term.
: TFAM-STORAGE-FIELD ( n n -- n n n ) {: term:n field:n :}
   term T-RES field TFAM-INST-FIELD@ {: off:n bytes:n :}
   term field TFAM-FIELD-TERM  off bytes ;
\ A field's type and cells in a product term's stack image.
: TFAM-STACK-FIELD ( n n -- n n ) {: term:n field:n :}
   term field TFAM-FIELD-TERM
   field PF-FLAGS@ PF-FLAG-BUFFER = IF field PF-CELLS@ EXIT THEN   \ a buffer: its cells
   dup T-WIDTH ;
: TFAM-PAY-TERM ( n n n -- n ) {: term:n vid:n index:n :}
   term TFC-ARGS!
   vid index SUMV-PAY-ROOT SCHEMA-ROOT@ TFC-STORE TFC-SCH-TERM ;
: TFAM-STORAGE-PAY ( n n n -- n n )
   TFAM-PAY-TERM dup T-WIDTH ;

\ Whether any cell of the type holds an address: a quotation (code) or a pointer
\ (its pointee is not followed), in every sum alternative, since the tag can change.
: HAS-ADDRESS? ( n -- bool ) {: term:n :}
   term TFAM-STORAGE-QUOT? IF RES-TRUE EXIT THEN
   term T-RES TAG T-PTR = IF RES-TRUE EXIT THEN
   term TFAM-STORAGE-PRODUCT? IF
      {: fam:n :}
      fam TFAM-FLD-COUNT@ 0 ?do
         fam TFAM-FLD-START@ i + {: field:n :}
         term field TFAM-FIELD-TERM recurse IF
            RES-TRUE unloop EXIT
         THEN
      loop RES-FALSE EXIT
   THEN drop
   term TFAM-STORAGE-SUM? IF
      {: fam:n :}
      0 BEGIN dup fam TFAM-VAR-COUNT@ < WHILE
         {: idx:n :}
         fam TFAM-VAR-START@ idx + {: vid:n :}
         vid SUMV-PAY-N 0 ?do
            term vid i TFAM-PAY-TERM recurse IF
               RES-TRUE unloop EXIT
            THEN
         loop
         idx 1 +
      REPEAT drop RES-FALSE EXIT
   THEN drop
   RES-FALSE ;

\ What tier 0's construct and MATCH resolve: the checker's registry and scope
\ rules, but no diagnostic latch or checker record; the checker judges at `;`.

: TFL-SUMKIND? ( n -- bool ) {: id:n :}   \ constructible/matchable kind
   id TFAM-SUM? id TFAM-ENUM? or ;

: TFL-FOLD$ ( str -- str )      \ fold a raw engine token (shared TKF buffer)
   TOKFOLD drop TKF TKFU @ >str ;

: TFL-CON-FAM? ( str -- n bool ) {: ns:str :}   \ owner-only scope
   ns TFL-FOLD$ TFAM-OWN-FIND 0= IF drop 0 RES-FALSE EXIT THEN
   {: id:n :}
   id TFL-SUMKIND? 0= IF 0 RES-FALSE EXIT THEN
   id RES-TRUE ;

: TFL-VPADS ( n n -- n ) {: fam:n vid:n :}   \ zero pads M-p for a variant's construct
   fam TFAM-SLOTS@ vid SUMV-PAYCELLS@ - ;

\ A product of one field, none a buffer: a buffer's cell may hold bytes past
\ its count, which a whole-cell `=` would read.
: TFAM-WRAP? ( n -- bool ) {: fam:n :}
   fam TFAM-PRODUCT? 0= IF RES-FALSE EXIT THEN
   fam TFAM-FLD-COUNT@ 1 <> IF RES-FALSE EXIT THEN
   fam TFAM-FLD-START@ PF-FLAGS@ PF-FLAG-BUFFER <> ;

\ The checker's friend hooks: checker.f loads before this file and reaches
\ family resolution and arities through these defers during signature parsing.
: TFAM-HOOK-INSTALL ( -- )
   [: TFAM-PARSE-RESOLVE ;] is TFAM-RESOLVE-XT
   [: TFAM-CLAIMED? ;] is TFAM-CLAIMED?-XT
   \ The constructor checks answer from the records read: a linked family is read first.
   [: READ-PENDING TFAM-CTOR-OWNER ;]   is CTOR-OWNER-XT    \ package reopen
   [: READ-PENDING TFAM-CTOR-WORD? ;]   is CTOR-WORD?-XT    \ generated-word undefine
   \ A name with no package part extends no package, so it reads nothing.
   [: dup TF-CW-SPLIT? IF READ-PENDING TFAM-CTOR-EXTEND? ELSE drop RES-FALSE THEN ;]
   is CTOR-EXTEND?-XT   \ closed-package extra tail
   [: TFAM-ARITY@ ;]  is TFAM-ARITY-XT
   [: TFAM-LAYOUT? ;] is TFAM-LAYOUT?-XT   \ checker reaches the layout kind for its fail-closed guard
   [: TFAM-CELL? ;]   is TFAM-CELL?-XT     \ nominal scalars: checker reaches the cell kind for LAYOUT-BUFFER admission + pointee governance
   [: TFAM-WRAP? ;] is TFAM-WRAP?-XT
   [: TFAM-PKG$ ;]    is TFAM-PKG-XT       \ a signature graph's family package
   [: TFAM-WIDTH@ ;]  is TFAM-WIDTH-XT     \ checker reads DECLARED logical widths (params-as-cells) for the boot fallback
   [: TFAM-INST-LAYOUT@ ;] is TFAM-INST-LAYOUT-XT   \ arg-aware instantiated width and storage size for T-WIDTH and T-STORE
   [: TFAM-INST-PLACES ;] is TFAM-INST-PLACES-XT   \ where a whole value's cells lie in its storage
   [: TFAM-INST-STRIDE? ;] is TFAM-INST-STRIDE?-XT   \ record-at's stride check
   [: TFAM-WIDTH-SLOT? ;] is TFAM-WIDTH-SLOT-XT   \ which argument slots that width reads: an open slot it does not read is still placeable
   [: TFAM-PK@ PK-SCOPE = ;] is TFAM-SCOPE-SLOT-XT
   [: TFAM-PK@ PK-REGION = ;] is TFAM-REGION-SLOT-XT
   [: TFAM-TYPE-SLOT? ;] is TFAM-TYPE-SLOT-XT
   [: TFAM-PAIR-SLOT ;] is TFAM-PAIR-SLOT-XT
   [: TFAM-SLOT-REACH ;] is TFAM-SLOT-REACH-XT
   [: SUMV-FROM-CTOR-SYM nip ;] is CTOR-SYM?-XT ;   \ a generated constructor moves exactly its payload (checker.f LIN-EFF-PASS)
TFAM-HOOK-INSTALL

;package

\ A build's registries start with the families above, which every program
\ starts with; a product declares the rest for itself (CHECK:STORES-OPEN). The
\ tail indexes and the memo start empty, and their first use rebuilds them.
package TFAM
private
EXPORT CHECK:STORE+
EXPORT CHECK:TABLE+
EXPORT CHECK:CELL-ENTRY+

TF-STR-P TF-STR-CAP-V 1 TF-STR-U STORE+
TF-PK-P TF-PK-CAP-V CELL TF-PK-N STORE+
TF-A-P TF-CAP-V TF-REC TFAM-N STORE+
TFM-P TFM-CAP TFM-REC TABLE+
TFX-A-P TFX-SLOTS-V CELL TABLE+
TFX-READY 0 CELL-ENTRY+
TFX-HI 0 CELL-ENTRY+
TFX-CAP 0 CELL-ENTRY+
SUMV-A-P SUMV-CAP-V SUMV-REC SUMV-N STORE+
VNX-B-P VNX-SLOTS-V CELL TABLE+
VNX-L-P VNX-LCAP CELL TABLE+
CPX-B-P VNX-SLOTS-V CELL TABLE+
CPX-L-P VNX-LCAP CELL TABLE+
VNX-READY 0 CELL-ENTRY+
VNX-HI 0 CELL-ENTRY+
VNX-CAP 0 CELL-ENTRY+
PF-A-P PF-CAP-V PF-REC PF-N STORE+
PF-COMMIT-N PF-COMMIT-N @ CELL-ENTRY+
FVX-B-P FVX-SLOTS-V CELL TABLE+
FVX-L-P FVX-LCAP CELL TABLE+
FVX-READY 0 CELL-ENTRY+
FVX-HI 0 CELL-ENTRY+
FVX-CAP 0 CELL-ENTRY+
GNX-E-P GNX-CAP-V CELL GNX-N STORE+
GNX-B-P GNX-SLOTS-V GNX-SLOT-BYTES TABLE+
GNX-READY 0 CELL-ENTRY+
LAY-A-P LAY-CAP-V LAY-REC LAY-N STORE+
;package

package SCHEMA-REG
EXPORT CHECK:STORE+

SCH-A-P SCH-CAP-V SCH-REC SCH-N STORE+
SCH-ROOT-P SCH-ROOT-CAP-V CELL SCH-ROOT-N STORE+
;package
