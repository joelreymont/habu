\ sumtype.f: package TYPE-DECL, the NEWTYPE and SUMTYPE declaration
\ grammar (ENUM is enum-decl.f; the user grammar is docs/forth.md "Structures
\ And Enums"). Loaded unchecked in the checker prefix.
\ Every failure is transactional: the registry marks restore, TDECL-DIAG
\ (render.f) reports, and the declaration counts as a multi-error reject or
\ throws its code. The replay entries are at the foot of the file; NEWTYPE
\ (structure-decl.f) and SUMTYPE (sumtype-front.f) load after the declaration
\ runner.

package TYPE-DECL
EXPORT ARENA-PAGES:ARENA-ROOM
EXPORT CHECK:CHECKER-CANDIDATE-SCOPE-START
EXPORT CHECK:CHECKER-CANDIDATE-SCOPE-DONE
EXPORT CHECK:TDECL-DIAG
EXPORT CHECK:STGR-REASON$
EXPORT CHECK:INTRINSIC
EXPORT CHECK:INTRINSIC-DECLARATION
EXPORT CHECK:DEF-NAME-BAD?
EXPORT CHECK:DEF-NAME-REJECT?
EXPORT CHECK:TYPE-TEXT
EXPORT TFAM:DRV-ADDR
EXPORT TFAM:DRV-EQ
EXPORT TFAM:DRV-HASH
EXPORT TFAM:DRV-INIT
EXPORT TFAM:DRV-NAME
EXPORT TFAM:DRV-TAG
EXPORT TFAM:INIT-FIELD?
EXPORT TFAM:INIT-NARROW-FIELD?
EXPORT TFAM:INIT-RECORD?
EXPORT POINTER-STORAGE:PERSISTED-TABLE-BASE
EXPORT POINTER-STORAGE:TABLE-BASE
EXPORT TFAM:LAY-ADD
EXPORT TFAM:LAY-N
EXPORT TFAM:MEMBER-SYM!
EXPORT TFAM:PACKED-DESC
EXPORT TFAM:PF-ADD
EXPORT TFAM:PF-BYTES@
EXPORT TFAM:PF-COMMIT
EXPORT TFAM:PF-FLAG-BUFFER
EXPORT TFAM:PF-FLAGS-NONE
EXPORT TFAM:PF-FLAGS@
EXPORT TFAM:PF-KIND-OK?
EXPORT TFAM:PF-NAME$
EXPORT TFAM:PF-NAME-REQUIRE
EXPORT TFAM:PF-NODE-KIND?
EXPORT TFAM:PF-SCH@
EXPORT TFAM:PF.CELLS
EXPORT TFAM:PF.FLAGS
EXPORT TFAM:PK-CELL
EXPORT TFAM:PK-REGION
EXPORT TFAM:PK-SCOPE
EXPORT TFAM:PK-TYPE
EXPORT TFAM:READ-PENDING
EXPORT TFAM:SR-AMBIG
EXPORT TFAM:SR-FOUND
EXPORT TFAM:STR-FAM
EXPORT TFAM:SUMV-ADD
EXPORT TFAM:SUMV-CTOR-PKG!
EXPORT TFAM:SUMV-CTOR-PKG$
EXPORT TFAM:SUMV-CTOR-SYM!
EXPORT TFAM:SUMV-FAM@
EXPORT TFAM:SUMV-FROM-CTOR-SYM
EXPORT TFAM:SUMV-N
EXPORT TFAM:SUMV-N@
EXPORT TFAM:SUMV-NAME$
EXPORT TFAM:SUMV-PAY-N
EXPORT TFAM:SUMV-PAY-ROOT
EXPORT TFAM:SUMV-SCH-COUNT@
EXPORT TFAM:SUMV-SCH-START@
EXPORT TFAM:SUMV-TAG@
EXPORT TFAM:TF-CANON?
EXPORT TFAM:TF-CTOR-PRIV$
EXPORT TFAM:TF-GRAMMAR-KEYWORD?
EXPORT TFAM:TF-INTERN
EXPORT TFAM:TF-PK-N
EXPORT TFAM:TF-STR-U
EXPORT TFAM:TF-UPPER-C
EXPORT TFAM:TFAM-ACTIVE-PKG$
EXPORT TFAM:TFAM-ADDR-FIXED-TAIL?
EXPORT TFAM:TFAM-ARITY@
EXPORT TFAM:TFAM-BYTES@
EXPORT TFAM:TFAM-CELL?
EXPORT TFAM:TFAM-CHILD-ROWS
EXPORT TFAM:TFAM-CONCRETE-LINEAR?
EXPORT TFAM:TFAM-CTOR-PKG?
EXPORT TFAM:TFAM-DECL
EXPORT TFAM:TFAM-DECL-CHAR>PARAM
EXPORT TFAM:TFAM-DECL-PARAM-COUNT
EXPORT TFAM:TFAM-DECL-PARAM>CHAR
EXPORT TFAM:TFAM-DERIVE-ADDR!
EXPORT TFAM:TFAM-DERIVE-ADDR?
EXPORT TFAM:TFAM-DERIVE-ANY?
EXPORT TFAM:TFAM-DERIVE-EQ!
EXPORT TFAM:TFAM-DERIVE-EQ?
EXPORT TFAM:TFAM-DERIVE-HASH!
EXPORT TFAM:TFAM-DERIVE-HASH?
EXPORT TFAM:TFAM-DERIVE-INIT!
EXPORT TFAM:TFAM-DERIVE-INIT?
EXPORT TFAM:TFAM-DERIVE-NAME!
EXPORT TFAM:TFAM-DERIVE-NAME?
EXPORT TFAM:TFAM-DERIVE-TAG!
EXPORT TFAM:TFAM-DERIVE-TAG?
EXPORT TFAM:TFAM-DERIVED-TAIL?
EXPORT TFAM:TFAM-ENUM?
EXPORT TFAM:TFAM-FIELD-TERM
EXPORT TFAM:TFAM-FLD-COUNT@
EXPORT TFAM:TFAM-FLD-START@
EXPORT TFAM:TFAM-FRESH-TERM
EXPORT TFAM:TFAM-GEN-PUBLIC?
EXPORT TFAM:TFAM-INIT-MEMBER$
EXPORT TFAM:TFAM-KIND!
EXPORT TFAM:TFAM-LAYOUT!
EXPORT TFAM:TFAM-LAYOUT-POLICY@
EXPORT TFAM:TFAM-LAYOUT?
EXPORT TFAM:TFAM-MAY-ARRIVE?
EXPORT TFAM:TFAM-N
EXPORT TFAM:TFAM-NAME$
EXPORT TFAM:TFAM-NICHE?
EXPORT TFAM:TFAM-NONVALUE-PARAM?
EXPORT TFAM:TFAM-OPAQUE!
EXPORT TFAM:TFAM-OPAQUE?
EXPORT TFAM:TFAM-PK@
EXPORT TFAM:TFAM-PKG$
EXPORT TFAM:TFAM-PRODUCT?
EXPORT TFAM:TFAM-REWIND
EXPORT TFAM:TFAM-SCH-ARITY
EXPORT TFAM:TFAM-SCH-WIDTH
EXPORT TFAM:TFAM-SIG-RESOLVE
EXPORT TFAM:TFAM-TOKEN-RESOLVE
EXPORT TFAM:TFAM-SLOTS!
EXPORT TFAM:TFAM-SLOTS@
EXPORT TFAM:TFAM-SUM?
EXPORT TFAM:TFAM-USED-MASK
EXPORT TFAM:TFAM-VAR-COUNT@
EXPORT TFAM:TFAM-VAR-RANGE!
EXPORT TFAM:TFAM-VAR-START@
EXPORT TFAM:TFCL-NODE?
EXPORT TFAM:TK-CELL
EXPORT TFAM:TK-ENUM
EXPORT TFAM:TK-PRODUCT
EXPORT TFAM:TK-SUM
EXPORT TFAM:TL-NICHE
EXPORT TFAM:TL-PACKED-TAG
EXPORT TFAM:TL-STACK-CELL-TAG
EXPORT SCHEMA-REG:EFFECT-IN
EXPORT SCHEMA-REG:EFFECT-OUT
EXPORT SCHEMA-REG:EMPTY-EFFECT
EXPORT SCHEMA-REG:REWIND
EXPORT SCHEMA-REG:SCH-N
EXPORT SCHEMA-REG:SCH-ROOT-N
EXPORT SCHEMA-REG:SCHEMA-A@
EXPORT SCHEMA-REG:SCHEMA-APP
EXPORT SCHEMA-REG:SCHEMA-APP?
EXPORT SCHEMA-REG:SCHEMA-CON
EXPORT SCHEMA-REG:SCHEMA-CON?
EXPORT SCHEMA-REG:SCHEMA-FIELD-ROOT
EXPORT SCHEMA-REG:SCHEMA-PARAM
EXPORT SCHEMA-REG:SCHEMA-PTR
EXPORT SCHEMA-REG:SCHEMA-PTR?
EXPORT SCHEMA-REG:SCHEMA-QUOT
EXPORT SCHEMA-REG:SCHEMA-ROOT+
EXPORT SCHEMA-REG:SCHEMA-ROOT-N@
EXPORT SCHEMA-REG:SCHEMA-ROOT@
EXPORT SCHEMA-REG:SCHEMA-ROW
EXPORT SCHEMA-REG:SCHEMA-ROW-LENT
EXPORT SCHEMA-REG:SCHEMA-XT
EXPORT SCHEMA-REG:TRANSIENT-OFF
EXPORT SCHEMA-REG:TRANSIENT-ON

public

7107 constant E-TDECL-SYNTAX    \ malformed declaration (name/arity/terminator/token)
7108 constant E-TDECL-ARITY     \ malformed type parameter header
7109 constant E-TDECL-PAYLOAD   \ unknown variant payload type
7110 constant E-TDECL-NAME      \ reserved or colliding family/variant name
7116 constant E-TDECL-POLICY    \ unknown or not-yet-supported layout policy (7111-7115 = checker.f E-CTOR/E-EXPORT)
7117 constant E-TDECL-RECURSIVE \ direct self-family payload under a non-boxed policy
7118 constant E-TDECL-CAP       \ a record past MAKE's items, or a type nested too deep
7119 constant E-TDECL-DERIVE    \ unknown, deferred, or kind-gated DERIVE clause
7120 constant E-TDECL-SEALED    \ a family or generated name that would change a sealed package
7204 constant E-TDECL-UNRESOLVED \ quiet replay: a nominal payload declaration may arrive

-9880 constant E-ENUM-TAG        \ a number that is not one of an enum's tags (FAM:TAG>)

private

create DECL-PARAM-NAMES TFAM-DECL-PARAM-COUNT allot
variable DECL-PARAM-N
\ A header parameter's state: PARAM-UNUSED, ANY-VALUE while only pointees and
\ quotation elements use it, else the kind a use fixed; and the field setting it,
\ at an offset in FIELD-NAMES.
-2 constant PARAM-UNUSED
create PARAM-USES TFAM-DECL-PARAM-COUNT cells allot
create PARAM-FIELD-OS TFAM-DECL-PARAM-COUNT cells allot
create PARAM-FIELD-US TFAM-DECL-PARAM-COUNT cells allot
\ The names of the fields that set parameters, then the open field's name.
TABLE-BASE FIELD-NAMES-P
SCRATCH-VARIABLE FIELD-NAMES-CAP   \ FIELD-NAMES-P's room, in cells
variable FIELD-NAMES-U             \ bytes the parameters' fields take
variable OPEN-FIELD-O
variable OPEN-FIELD-U
: FIELD-NAMES ( -- ^u8 ) FIELD-NAMES-P @ ;
: USE-SLOT ( n -- ^n ) cells PARAM-USES + ;
: FIELD-O-SLOT ( n -- ^n ) cells PARAM-FIELD-OS + ;
: FIELD-U-SLOT ( n -- ^n ) cells PARAM-FIELD-US + ;
\ Forgets the header parameters: a declaration opens with none until its
\ header lists them.
: DECL-PARAM-CLEAR ( -- )
   0 DECL-PARAM-N !  0 FIELD-NAMES-U !  0 OPEN-FIELD-O !  0 OPEN-FIELD-U !
   TFAM-DECL-PARAM-COUNT 0 ?DO
      0 DECL-PARAM-NAMES i + c!
      PARAM-UNUSED i USE-SLOT !
      0 i FIELD-O-SLOT !  0 i FIELD-U-SLOT !
   LOOP ;
DECL-PARAM-CLEAR

\ Declaration-local names bind by list position. The registry and generated
\ effects still use positional schema indices and the canonical alphabet.
: DECL-PARAM ( n -- n bool )
   {: char:n :}
   0 BEGIN dup DECL-PARAM-N @ < WHILE
      DECL-PARAM-NAMES over + c@ char = IF RES-TRUE EXIT THEN
      1+
   REPEAT drop 0 RES-FALSE ;

EXPORT CHECK:ARENA-ENTRIES-ENSURE
EXPORT CHECK:BIND-DEPTH
EXPORT CHECK:C2-READ-FAM
EXPORT CHECK:CHECKER-AUTH-PACKAGE$
EXPORT CHECK:CHECKER-AUTH-PACKAGE-ACTIVE?
EXPORT CHECK:CHECKER-AUTH-PACKAGE-MODE@
EXPORT CHECK:CHECKER-CERT-HOLDER
EXPORT CHECK:CHECKER-CHILD-ROWS
EXPORT CHECK:CHECKER-GLOBAL
EXPORT CHECK:CHECKER-PRIVATE
EXPORT CHECK:CHECKER-PUBLIC
EXPORT CHECK:CHECKER-REC-SYM
EXPORT CHECK:CHECKER-RECORD-SYM
EXPORT CHECK:CHECKER-SIG-UNRES-TAKE
EXPORT CHECK:CON-OF
EXPORT CHECK:CON-OF-TOKEN
EXPORT CHECK:CT-INT?
EXPORT CHECK:DELIM?
EXPORT CHECK:EFFECT-ROWS
EXPORT CHECK:FAM-RESET
EXPORT CHECK:FRESH-ATOM-TOK?
EXPORT CHECK:MULTI-ERR?
EXPORT CHECK:NAV-PAUSE
EXPORT CHECK:NAV-RESUME
EXPORT CHECK:NEXT-SIG-TOK
EXPORT CHECK:NMAP-RESET
EXPORT CHECK:NOMINAL-PROVIDER
EXPORT CHECK:OPAQUE-XT?
EXPORT CHECK:P>REST
EXPORT CHECK:P>TYPE
EXPORT CHECK:PARAM>ARG
EXPORT CHECK:PARAM>ARGC
EXPORT CHECK:PARAM>FAM
EXPORT CHECK:PAY
EXPORT CHECK:PK!
EXPORT CHECK:PKRESET
EXPORT CHECK:PTR>INNER
EXPORT CHECK:Q>DIN
EXPORT CHECK:Q>DOUT
EXPORT CHECK:Q>FACTS
EXPORT CHECK:Q>RIN
EXPORT CHECK:Q>ROUT
EXPORT CHECK:R-RES
EXPORT CHECK:REG-GROW1
EXPORT CHECK:ROW-LEAD?
EXPORT CHECK:ROW-TAIL
EXPORT CHECK:ROWMAP-RESET
EXPORT CHECK:RR-SHARED
EXPORT CHECK:SB!
EXPORT CHECK:SGBAD
EXPORT CHECK:SGBAD-A
EXPORT CHECK:SGBAD-AMBIG?
EXPORT CHECK:SGBAD-ARITY?
EXPORT CHECK:SGBAD-CLEAR
EXPORT CHECK:SGBAD-U
EXPORT CHECK:SGBAD-UNKNOWN?
EXPORT CHECK:SGHASR
EXPORT CHECK:SI
EXPORT CHECK:SIG-CARET-BARE?
EXPORT CHECK:SIG-CARET-POINTEE
EXPORT CHECK:SIG-CARET?
EXPORT CHECK:SIG-FAM?
EXPORT CHECK:SIG-LEVEL
EXPORT CHECK:SIG-TYPE
EXPORT CHECK:SIG-UNRES
EXPORT CHECK:SIG-UNRES!
EXPORT CHECK:SIG-UNRES-CLEAR
EXPORT CHECK:SIG-VAR-SLOT
EXPORT CHECK:SL
EXPORT CHECK:SQUOT-N
EXPORT CHECK:STATED-FLAG
EXPORT CHECK:Q>LENT
EXPORT CHECK:BORROW-PUSH
EXPORT CHECK:T-RES
EXPORT CHECK:TAG
EXPORT CHECK:TDECL-TITLE
EXPORT CHECK:TFAM-WIDTH-SLOT-XT
EXPORT CHECK:TYPE-FACTS
EXPORT CHECK:UNSTORED-REASON
EXPORT CHECK:UPKG-HELP
EXPORT CHECK:WRITE-WINDOW-CK

\ A use any value kind fits: a pointee or a quotation element.
-1 constant ANY-VALUE

\ The open field's name, kept after the names the parameters hold.
: DECL-FIELD! ( str -- ) {: s:str :}
   FIELD-NAMES-P FIELD-NAMES-CAP
   FIELD-NAMES-U @ s STR:LEN + CELL / 1 +  1 ARENA-ENTRIES-ENSURE
   FIELD-NAMES-U @ OPEN-FIELD-O !
   s STR:LEN 0 ?DO s STR:DATA i + c@ FIELD-NAMES OPEN-FIELD-O @ + i + c! LOOP s STR:LEN OPEN-FIELD-U ! ;

: PARAM-FIELD ( n -- str ) {: idx:n :}
   FIELD-NAMES idx FIELD-O-SLOT @ +  idx FIELD-U-SLOT @ >str ;
\ Parameter idx keeps the open field's name, which stays when the next opens.
: PARAM-FIELD! ( n -- ) {: idx:n :}
   OPEN-FIELD-O @ idx FIELD-O-SLOT !  OPEN-FIELD-U @ idx FIELD-U-SLOT !
   OPEN-FIELD-O @ OPEN-FIELD-U @ + FIELD-NAMES-U ! ;
: NONVALUE? ( n -- bool ) dup PK-SCOPE = swap PK-REGION = or ;
\ A pointee or quotation element fits a value kind; a scope or region fits
\ only itself.
: USE-CONFLICT? ( n n -- bool ) {: was:n want:n :}
   was PARAM-UNUSED = IF RES-FALSE EXIT THEN
   was ANY-VALUE = IF want NONVALUE? EXIT THEN
   want was = IF RES-FALSE EXIT THEN
   want ANY-VALUE = IF was NONVALUE? EXIT THEN
   RES-TRUE ;

\ Records header parameter idx used as want; answers its state and the field
\ that set it: before this use and true on a conflict, else after it and false.
: DECL-PARAM-USE ( n n -- n str bool ) {: idx:n want:n :}
   idx USE-SLOT @ {: was:n :}
   was want USE-CONFLICT? IF was idx PARAM-FIELD RES-TRUE EXIT THEN
   was PARAM-UNUSED = was ANY-VALUE = or want was <> and IF
      want idx USE-SLOT !  idx PARAM-FIELD! THEN
   idx USE-SLOT @ idx PARAM-FIELD RES-FALSE ;

\ A header's family name: its bytes before the first `<`.
: DECL-FAMILY-NAME ( str -- str ) {: s:str :}
   s STR:DATA  0 BEGIN
      dup s STR:LEN < IF s STR:DATA over + c@ 60 <> ELSE RES-FALSE THEN
   WHILE 1+ REPEAT >str ;

: DECL-HEADER ( str -- str n bool )
   {: s:str :}
   DECL-PARAM-CLEAR
   s DECL-FAMILY-NAME STR:LEN {: tail:n :}
   tail s STR:LEN = IF s 0 RES-TRUE EXIT THEN
   s STR:LEN tail - 2 - {: chars:n :}
   chars 1 < chars 1 and 0= or IF s 0 RES-FALSE EXIT THEN
   s STR:DATA s STR:LEN 1- + c@ 62 <> IF s 0 RES-FALSE EXIT THEN
   chars 1+ 2 / {: count:n :}
   count TFAM-DECL-PARAM-COUNT > IF s 0 RES-FALSE EXIT THEN
   count 0 ?DO
      s STR:DATA tail 1+ + i 2 * + c@ {: char:n :}
      char TFAM-DECL-CHAR>PARAM nip 0= IF s 0 RES-FALSE unloop EXIT THEN
      char DECL-PARAM nip IF s 0 RES-FALSE unloop EXIT THEN
      char DECL-PARAM-NAMES i + c!
      i 1+ DECL-PARAM-N !
      i count 1- < IF
         s STR:DATA tail 2 + + i 2 * + c@ 44 <> IF s 0 RES-FALSE unloop EXIT THEN
      THEN
   LOOP
   s STR:DATA tail >str count RES-TRUE ;

EXPORT POINTER-STORAGE:PTR-TABLE-BASE
\ Keep names already parsed so a later duplicate still rejects when an earlier
\ missing type prevented a record.
PTR-TABLE-BASE TDECL-SEEN-A
TABLE-BASE TDECL-SEEN-U
SCRATCH-VARIABLE TDECL-SEEN-A-CAP
SCRATCH-VARIABLE TDECL-SEEN-U-CAP
variable TDECL-SEEN-N
: TDECL-SEEN-CLEAR ( -- ) 0 TDECL-SEEN-N ! ;
: TDECL-SEEN-NAME ( n -- ^^u8 ) TDECL-SEEN-A @ swap ptr-field ;
: TDECL-SEEN-LEN ( n -- ^n ) cells TDECL-SEEN-U @ + ;
: TDECL-SEEN-ENSURE ( n -- ) {: need:n :}
   TDECL-SEEN-A TDECL-SEEN-A-CAP need 1 ARENA-ENTRIES-ENSURE
   TDECL-SEEN-U TDECL-SEEN-U-CAP need 1 ARENA-ENTRIES-ENSURE ;

: TDECL-SEEN? ( str -- bool ) {: s:str :}
   0 BEGIN dup TDECL-SEEN-N @ < WHILE
      dup TDECL-SEEN-NAME @  over TDECL-SEEN-LEN @ >str
      s STR:= IF drop RES-TRUE EXIT THEN
      1+
   REPEAT drop RES-FALSE ;
: TDECL-SEEN+ ( str -- ) {: s:str :}
   TDECL-SEEN-N @ 1 + TDECL-SEEN-ENSURE
   s STR:DATA TDECL-SEEN-N @ TDECL-SEEN-NAME !
   s STR:LEN TDECL-SEEN-N @ TDECL-SEEN-LEN !
   TDECL-SEEN-N @ 1 + TDECL-SEEN-N ! ;

\ --- declaration context, set before TDECL-RUN, read by bodies and diagnostics.
PTR-VARIABLE TDK-A   variable TDK-U   \ decl kind token ("newtype"/"sumtype")
PTR-VARIABLE TDN-A   variable TDN-U   \ family name token
PTR-VARIABLE TDS-A   variable TDS-U   \ source token the record is placed at
PTR-VARIABLE TDB-A   variable TDB-U   \ body (SUMTYPE token buffer / arity token)
PTR-VARIABLE TDT-A   variable TDT-U   \ offending token (diagnostics)
PTR-VARIABLE TDW-A   variable TDW-U   \ short reason (diagnostics)
PTR-VARIABLE TDF-A   variable TDF-U   \ what to write instead (diagnostics)
PTR-VARIABLE TDA-A   variable TDA-U   \ copy of the token TDECL-THROW or TDECL-AMBIG armed with
variable TDECL-CODE                 \ the code TDW and TDF explain (0 = none armed)
variable TDECL-CUR-FAM              \ family id being declared (-1 outside a body)
\ A collected body, its tokens one blank apart.
TABLE-BASE TDECL-BUF-P
SCRATCH-VARIABLE TDECL-BUF-CAP   \ in cells
variable TDECL-U
: TDECL-BUF ( -- ^u8 ) TDECL-BUF-P @ ;

: TDECL-TOK! ( str -- ) dup STR:LEN TDT-U !  STR:DATA TDT-A ! ;
\ The fixes several rejections share.
: TDECL-PARAM-FIX$ ( -- str )
   s" list the parameter in the family header, as in `box<a>`, before a payload names it" ;
: TDECL-SELF-FIX$ ( -- str )
   s" drop the payload that names the family being declared, or declare it as a `STRUCTURE` or an `ENUM`, which may name it beneath `^`" ;
: TDECL-TYPE-FIX$ ( -- str )
   s" write a payload type here: `n`, `^u8`, a header parameter or a family declared before" ;
: TDECL-APP-FIX$ ( -- str )
   s" write a type application as `family<type,type>`, as in `SPAN:span<^u8>`" ;
: TDECL-PTR-FIX$ ( -- str )
   s" spell a pointer `^T`, `^` joined to the type it points at, as in `^u8`" ;
: TDECL-VARIANT-FIX$ ( -- str ) s" give each variant of this declaration its own name" ;
: TDECL-FIELD-FIX$ ( -- str ) s" give each field of this declaration its own name" ;
: TDECL-GEN-FIX$ ( -- str )
   s" rename the type so no word it generates repeats a word already defined here" ;

\ TDECL-THROW's own copy of its word, mapped on first use and grown to fit: the
\ rollback a throw in a transaction participant runs first scrubs the stores
\ the word may point into before the record reads it.
$1000 constant TDA-FIRST                 \ bytes of the first mapping
PERSISTED-TABLE-BASE TDA-P
variable TDA-CAP   0 TDA-CAP !          \ bytes mapped at TDA-P, 0 for none

: TDA-KEEP ( str -- ) {: s:str :}
   TDA-P TDA-CAP TDA-FIRST s STR:LEN ARENA-ROOM
   s STR:DATA TDA-P @ s STR:LEN >span ARENA-COPY
   TDA-P @ TDA-A !  s STR:LEN TDA-U ! ;

\ The armed reason is the one store every declaration catcher reads, whichever
\ front end runs the declaration; it explains only the code it was armed with.
: TDECL-ARM ( str str n -- )   \ reason, fix, code
   TDECL-CODE !  dup STR:LEN TDF-U !  STR:DATA TDF-A !
   dup STR:LEN TDW-U !  STR:DATA TDW-A !
   0 TDA-U !  NULL-PTR TDA-A ! ;
: TDECL-ARMED ( -- n ) TDECL-CODE @ ;
: TDECL-WHY@ ( -- str str ) TDW-A @ TDW-U @ >str  TDF-A @ TDF-U @ >str ;
\ The token TDECL-THROW armed code with, as a `word` note; empty when another
\ code is armed or the record is placed at that token, in any case: DEFTYPE
\ throws its name folded. A generated word that collides is placed at the
\ token that generated it.
: TDECL-WORD-NOTE ( str n -- str ) {: ps:str code:n :}
   TDECL-CODE @ code <>  TDA-U @ 0= or IF s" " EXIT THEN
   TDA-A @ TDA-U @ >str ps STR:=CI IF s" " EXIT THEN
   TDA-A @ TDA-U @ >str ;
\ The word a sealed record names: the generated word that would change the
\ sealed package, else the token a u.
: TDECL-SEALED-WORD ( str -- str ) {: s:str :}
   s E-TDECL-SEALED TDECL-WORD-NOTE dup STR:LEN 0= IF drop s THEN ;

: TDECL-THROW ( str str str n -- )
   {: ts:str ws:str fs:str code:n :}
   ws fs code TDECL-ARM
   ts TDECL-TOK!
   ts TDA-KEEP
   code throw ;

\ NS has no source token: the record stands at the declaration's own, TDN for a
\ SUMTYPE, and names NS in its `word` note.
: TDECL-THROW-AT ( str str str n -- )   \ name, reason, fix, code
   {: ns:str ws:str fs:str code:n :}
   ws fs code TDECL-ARM
   TDN-A @ TDN-U @ >str TDECL-TOK!
   ns TDA-KEEP
   code throw ;

\ A rejection's label is composed here, grown to fit, and read when the record
\ prints, so the next rejection may reuse the buffer.
$80 constant LABEL-FIRST                \ bytes of the first mapping
PERSISTED-TABLE-BASE LABEL-P
variable LABEL-CAP   0 LABEL-CAP !      \ bytes mapped at LABEL-P, 0 for none
variable LABEL-U

\ A label: LABEL-START empties it, LABEL+ appends text, LABEL$ is the text.
: LABEL-START ( -- ) 0 LABEL-U ! ;
: LABEL+ ( str -- ) {: s:str :}
   LABEL-P LABEL-CAP LABEL-FIRST LABEL-U @ s STR:LEN + ARENA-ROOM
   s STR:DATA LABEL-P @ LABEL-U @ + s STR:LEN >span ARENA-COPY
   LABEL-U @ s STR:LEN + LABEL-U ! ;
: LABEL$ ( -- str ) LABEL-P @ LABEL-U @ >str ;

\ Arms E-USING-AMBIGUOUS for the family tail a u, public in more than one used
\ package, keeping a copy of it; answers the code for the caller to throw.
: TDECL-AMBIG ( str -- n ) {: s:str :}
   s" ambiguous type family" s" " E-USING-AMBIGUOUS TDECL-ARM
   s TDA-KEEP
   E-USING-AMBIGUOUS ;

\ The record of a TDECL-AMBIG arming in a declaration of a kind and family,
\ placed at the token ta tu. The caller ends it.
: TDECL-AMBIG-DIAG ( str str str -- )
   {: ks:str fs:str ts:str :}
   s" E-USING-AMBIGUOUS" ks fs TDECL-TITLE
   ts REJECTION:AT  TDW-A @ TDW-U @ >str REJECTION:EMIT-STR
   s" type family"  TDA-A @ TDA-U @ >str  TDA-A @ TDA-U @ >str TFAM-USED-MASK  UPKG-HELP ;

\ --- transactional mark/restore over every store a declaration can grow.
\ The family and variant stores go back through TFAM-REWIND, not here: their
\ indexes chain records by id, so unchaining must precede lowering the counters, or
\ a chain keeps a record past the store's end. The schema store's marks go back
\ through SCHEMA-REG:REWIND, which scrubs what it retires.

variable TDM-TFAM   variable TDM-STR   variable TDM-PK
variable TDM-SUMV   variable TDM-LAY
variable TDM-SCH    variable TDM-ROOT
variable TDV-QUOT-N
variable TDV-QUOT-MISS
\ While a quotation type's data inputs are read (TDV-BORROW-ON), the elements an `&`
\ marks borrowed, a mask from the top element read so far, or -1 once a mark lies past
\ the top XMASK-BITS elements.
variable TDV-BORROW-ON   0 TDV-BORROW-ON !
variable TDV-BORROW-BITS   0 TDV-BORROW-BITS !

: QUOT-ROLLBACK ( -- )
   0 TDV-QUOT-N !  0 TDV-QUOT-MISS !  0 TDV-BORROW-ON !  0 TDV-BORROW-BITS ! ;

variable TDECL-FAM-REG   \ family id the LAST successful NEWTYPE or DEFTYPE registered (-1 = none)

\ PF-N and PF-COMMIT-N are not marked: SUMTYPE and NEWTYPE make no field record.

: TDECL-MARK ( -- )
   TFAM-N @ TDM-TFAM !   TF-STR-U @ TDM-STR !   TF-PK-N @ TDM-PK !
   SUMV-N @ TDM-SUMV !   LAY-N @ TDM-LAY !
   SCH-N @ TDM-SCH !     SCH-ROOT-N @ TDM-ROOT ! ;
: TDECL-RESTORE ( -- )
   TDM-TFAM @  TDM-STR @  TDM-PK @  TDM-SUMV @  TDM-LAY @  TFAM-REWIND
   TDM-SCH @ TDM-ROOT @ REWIND
   QUOT-ROLLBACK ;

\ One entry per token copied into TDECL-BUF: its offset there and the address it
\ was copied from.
TABLE-BASE TDECL-TOK-OFF
PTR-TABLE-BASE TDECL-TOK-SRC
SCRATCH-VARIABLE TDECL-TOK-OFF-CAP
SCRATCH-VARIABLE TDECL-TOK-SRC-CAP
variable TDECL-TOK-N
: TDECL-OFF ( n -- ^n ) cells TDECL-TOK-OFF @ + ;
: TDECL-ORIGIN ( n -- ^^u8 ) TDECL-TOK-SRC @ swap ptr-field ;

\ The last entry whose token starts at or before offset off; -1 for an empty table.
: TDECL-TOK ( n -- n ) {: off:n :}
   TDECL-TOK-N @ 1 -
   BEGIN dup 0 > WHILE
      dup TDECL-OFF @ off <= IF EXIT THEN
      1 -
   REPEAT ;

\ The bytes span a u of TDECL-BUF was copied from, true, when it lies in the
\ copy; else a u and false. The empty span at the copy's end maps to just past
\ its last token.
: TDECL-ORIGIN-SPAN ( str -- str bool ) {: s:str :}
   s STR:DATA TDECL-BUF - {: off:n :}
   off 0 <  off TDECL-U @ > or IF s RES-FALSE EXIT THEN
   off TDECL-TOK {: r:n :}
   r 0 < IF s RES-FALSE EXIT THEN
   r TDECL-ORIGIN @  off r TDECL-OFF @ - +  s STR:LEN >str RES-TRUE ;

\ A span in TDECL-BUF becomes the bytes its token was copied from when those
\ lie in armed text, which outlasts the declaration; any other span comes back
\ unchanged.
: TDECL-SRC ( str -- str ) {: s:str :}
   s TDECL-ORIGIN-SPAN 0= IF EXIT THEN {: o:str :}
   o STR:DATA REJECTION:>SOURCE nip 0= IF s EXIT THEN
   o ;

\ The token a rejection written now places: the bytes a u was copied from when
\ REJECTION holds them, else a u.
: TDECL-PLACED-TOK ( str -- str ) {: s:str :}
   s TDECL-ORIGIN-SPAN 0= IF EXIT THEN
   s REJECTION:KEPT ;

\ A DEFFAMILY record points at the name whatever the rejection, as the source
\ token TDS: the folded DEFTYPE header the body checks has no place. A
\ declaration with no name points at its keyword, as TDS.
: TDECL-REPORT-TOK ( -- str )
   TDS-U @ 0 > IF TDS-A @ TDS-U @ >str EXIT THEN
   TDT-A @ TDT-U @ >str TDECL-PLACED-TOK ;

\ TDECL-RUN reports only a code TDECL-CODE was armed with.
: TDECL-REPORT ( -- )
   TDECL-ARMED E-USING-AMBIGUOUS = IF
      TDK-A @ TDK-U @ >str  TDN-A @ TDN-U @ >str  TDECL-REPORT-TOK  TDECL-AMBIG-DIAG EXIT
   THEN
   TDECL-ARMED E-TDECL-SEALED = IF
      TDECL-REPORT-TOK {: ts:str :} ts TDECL-SEALED-WORD ts REJECTION:SEALED EXIT
   THEN
   TDECL-ARMED TFAM:E-TDECL-DEF-NAME = IF TDA-A @ TDA-U @ >str TDECL-REPORT-TOK DEF-NAME-REJECT? drop EXIT THEN
   TDK-A @ TDK-U @ >str  TDN-A @ TDN-U @ >str  TDECL-REPORT-TOK  dup TDECL-ARMED TDECL-WORD-NOTE
   {: ps:str ns:str :}
   ps  TDW-A @ TDW-U @ >str  TDF-A @ TDF-U @ >str  ns  TDECL-DIAG ;

\ TDN names only the running declaration: a STRUCTURE or ENUM after it reads none.
: TDECL-NAME-END ( -- ) NULL-PTR TDN-A !  0 TDN-U ! ;
\ Rethrows E-TDECL-UNRESOLVED, a status in 1..255 and a code no reason is armed
\ with; any other is rendered before the rollback scrubs what its record reads.
: TDECL-RUN ( [ -- ] -- )
   READ-PENDING                     \ no type entry is read inside the declaration
   TDECL-MARK
   -1 TDECL-FAM-REG !               \ set by a successful declaration only
   catch {: rc:n :}
   TDECL-SEEN-CLEAR
   rc 0= IF TDECL-NAME-END EXIT THEN
   rc E-TDECL-UNRESOLVED = IF TDECL-RESTORE TDECL-NAME-END rc throw THEN
   rc 1 >=  rc 255 <= and  TDECL-CODE @ rc <> or IF
      TDECL-RESTORE  SIG-UNRES-CLEAR  TDECL-NAME-END rc throw THEN
   TDECL-REPORT
   TDECL-RESTORE
   SIG-UNRES-CLEAR
   TDECL-NAME-END
   MULTI-ERR? IF REJECTION:KEEP EXIT THEN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The declared name is read first by the body's name gate and by the report.
: TDECL-CTX! ( str str str -- )   \ kind, name, body
   dup STR:LEN TDB-U !  STR:DATA TDB-A !
   dup STR:LEN TDN-U !  STR:DATA TDN-A !
   dup STR:LEN TDK-U !  STR:DATA TDK-A !
   0 TDS-U !  NULL-PTR TDS-A !
   0 TDT-U !  NULL-PTR TDT-A !
   SIG-UNRES-CLEAR
   TDECL-SEEN-CLEAR
   -1 TDECL-CUR-FAM !
   s" " s" " 0 TDECL-ARM ;
: TDECL-PLACE! ( str -- )
   dup STR:LEN TDS-U !  STR:DATA TDS-A ! ;

\ The unterminated-sum rejection: the declaration-shaped E-BAD-DECLARATION
\ record (name + partial body) through TDECL-RUN, on the load and a replay
\ alike.
: TDECL-NOEND-BODY ( -- )
   TDN-A @ TDN-U @ >str s" missing ;SUMTYPE"
      s" end the declaration with `;SUMTYPE` after its last variant"
      E-TDECL-SYNTAX TDECL-THROW ;

\ --- name gate: reserved signature/type tokens, control words, and grammar
\ keywords may not name a family or variant (docs/forth.md "Structures And Enums"). The family
\ list is TYPE-NAME:FAMILY-RESERVED? (type-family.f), which every family definer
\ asks, so the definers cannot drift apart on it.

private

: TDECL-KEYWORD? ( str -- bool ) {: s:str :}
   s TF-GRAMMAR-KEYWORD? ;

: TDECL-VAR-SCOPE? ( n -- bool )
   SUMV-FAM@ TFAM-PKG$ {: ps:str :}
   ps STR:LEN 0= IF RES-TRUE EXIT THEN
   CHECKER-AUTH-PACKAGE-ACTIVE? 0= IF RES-FALSE EXIT THEN
   ps CHECKER-AUTH-PACKAGE$ STR:=CI ;

: TDECL-VAR-TAKEN? ( str -- bool ) {: s:str :}
   SUMV-N @ 0 ?do
      i SUMV-NAME$ s STR:= IF
         i TDECL-VAR-SCOPE? IF RES-TRUE unloop EXIT THEN
      THEN
   loop RES-FALSE ;

\ A missing name is rejected before, at the keyword that wants it.
: TDECL-REQUIRE-NAME ( str -- ) {: s:str :}
   s DEF-NAME-BAD? IF s s" " s" " TFAM:E-TDECL-DEF-NAME TDECL-THROW THEN
   s TF-CANON? 0= IF
      s s" name must be a lowercase family tail"
         s" write the name as a lowercase tail with no package qualifier, as in `point`"
         TFAM:E-TFAM-CASE TDECL-THROW
   THEN
   s TYPE-NAME:FAMILY-RESERVED? IF s s" reserved name"
      s" pick another name: a built-in type such as `n` cannot name a family or variant"
      E-TDECL-NAME TDECL-THROW THEN ;

\ A FAMILY name must remain valid grammar and must not collide with an in-scope
\ sum variant. Exact same-package collisions fall through to TFAM-DECL's
\ E-TFAM-DUP so the diagnostic says "duplicate family". A package family may
\ share a tail with a global or another package family; TFAM-RESOLVE preserves
\ those exact identities with lexical lookup rather than rejecting the declaration.
: TDECL-REQUIRE-FAMILY-NAME ( str -- ) {: s:str :}
   s TDECL-REQUIRE-NAME
   s TDECL-VAR-TAKEN? IF
      s s" collides with a sum variant"
         s" rename the family: a variant declared in this scope already has this name"
         E-TDECL-NAME TDECL-THROW
   THEN ;

\ A DERIVE-marked family must not declare a variant spelled like a generated
\ derived tail: the constructor package would hold two words with one name.
: TDECL-COLLIDE-WHY ( -- str str )
   s" variant name collides with a derived word"
   s" rename the variant: under `DERIVE` the names `eq`, `hash` and `tag` are taken" ;

: TDECL-DERIVE-ONE-WHY ( -- str str )
   s" one feature per `DERIVE`"
   s" write `DERIVE` before each feature; a variant spelled like a feature goes after another variant" ;

: TDECL-COLLIDE-THROW ( str -- )
   TDECL-COLLIDE-WHY E-TDECL-NAME TDECL-THROW ;

\ A variant name lives in no scope of its own, so a family the declaring scope
\ resolves takes it in every scope.
: TDECL-REQUIRE-VARIANT-NAME ( str -- ) {: s:str :}
   s TDECL-REQUIRE-NAME
   s TYPE-NAME:FAMILY-TAKEN? 0= IF EXIT THEN
   s s" collides with a type family"
      s" rename the variant: a type family in this scope already has this name"
      E-TDECL-NAME TDECL-THROW ;

\ --- package scope: a declaration registers in the active checker package
\ (TFAM-ACTIVE-PKG$, type-family.f). `global` places words, not types: a type
\ declared at top level or in a `global` section is public.
: TDECL-VIS ( -- n )
   CHECKER-AUTH-PACKAGE-MODE@ {: mode:n :}
   mode CHECKER-PACKAGE-NONE =  mode CHECKER-PACKAGE-GLOBAL =  or IF
      CHECKER-PACKAGE-PUBLIC EXIT
   THEN mode ;

\ TFAM-DECL's one failure left here is a duplicate, unless a compile callback
\ declares: the window rejection comes first, under the general reason.
: TDECL-FAMILY ( n n -- n ) {: ar:n kind:n :}
   TDN-A @ TDN-U @ >str TDECL-TOK!
   WRITE-WINDOW-CK                     \ src/core/checker.f WRITE-WINDOW
   s" duplicate family"
      s" rename the family: this package already declares a family with this name"
      TFAM:E-TFAM-DUP TDECL-ARM
   TFAM-ACTIVE-PKG$ TDECL-VIS TDN-A @ TDN-U @ >str ar kind TFAM-DECL ;

\ --- body cursor over the buffered declaration tokens (checker sig lexer).
: TDECL-CURSOR! ( str -- ) {: s:str :}
   s STR:DATA SB!  s STR:LEN SL !  0 SI !
   PKRESET ;
: TDECL-NEXT ( -- str ) NEXT-SIG-TOK ;

defer TDECL-NAME-PREFLIGHT-XT ( str -- )

\ --- variant payload elements -> schema nodes (type-schema.f header): positional
\ letter params within arity, n/f/r and concrete CT cell types, and `^T`.

: TDECL-HEADER! ( str -- n ) {: fs:str :}   \ fix for a missing name
   TDN-U @ 0= IF TDN-A @ 0 >str s" missing name" fs E-TDECL-SYNTAX TDECL-THROW THEN
   \ The seal is judged before the parameters, at the family name alone.
   TDN-U @ TDS-U @ {: whole:n span:n :}
   TDN-A @ whole >str DECL-FAMILY-NAME STR:LEN {: cut:n :}
   cut 0 > IF
      cut TDN-U !  span 0 > IF cut TDS-U ! THEN
      TDN-A @ cut >str TDECL-NAME-PREFLIGHT-XT
      whole TDN-U !  span TDS-U !
   THEN
   TDN-A @ TDN-U @ >str DECL-HEADER 0= IF
      drop drop
      TDN-A @ TDN-U @ >str s" invalid type parameter header"
         s" name each type parameter once, by a letter other than `f`, `n` or `r`, as in `box<a>` or `result<a,b>`"
         E-TDECL-ARITY TDECL-THROW
   THEN
   {: ar:n :}
   \ The bare name is empty only after the split, and an empty token has no place.
   dup STR:LEN 0= IF
      drop TDN-A @ TDN-U @ >str s" missing name"
         s" write the family name before its parameters, as in `box<a>`"
         E-TDECL-SYNTAX TDECL-THROW
   THEN
   dup STR:LEN TDN-U !  STR:DATA TDN-A !
   TDS-U @ 0 > IF TDN-U @ TDS-U ! THEN
   ar ;

: TDECL-LETTER ( str -- n ) {: s:str :}
   s STR:DATA c@ {: c:n :}
   c 110 = IF CC-N SCHEMA-CON EXIT THEN
   c 102 = IF CC-BOOL SCHEMA-CON EXIT THEN
   c 114 = IF CC-R SCHEMA-CON EXIT THEN
   c DECL-PARAM 0= IF
      drop s s" unknown payload type"
         TDECL-PARAM-FIX$ E-TDECL-PAYLOAD TDECL-THROW
   THEN
   SCHEMA-PARAM ;

\ A direct self-family payload (its tail is the family being declared,
\ TDN-A/TDN-U) makes the family recursive, which only a boxed policy could lay
\ out; boxed rejects at the POLICY clause, so a self-reference always rejects
\ here as recursive. This catches the bare spelling; TDECL-PAY-FAM? repeats the
\ reject on the resolved id (TDECL-CUR-FAM) for a qualified one. Only the direct
\ case: mutual recursion (A -> B -> A) is not detected.
: TDECL-SELF-REF? ( str -- bool ) {: s:str :}
   s TDN-A @ TDN-U @ >str STR:= ;

\ Rejects the tail a u when its outcome sr is SR-AMBIG.
: TDECL-AMBIG-REJECT ( n str -- ) {: sr:n s:str :}
   sr SR-AMBIG <> IF EXIT THEN
   s TDECL-TOK!  s TDECL-AMBIG throw ;

\ A bare family payload is one logical schema root whose physical width is the
\ referenced closed width: an arity-0 layout family (sum/enum/product) or cell
\ family (nominal scalar, the reference a signature admits). Resolution is
\ signature scope: a private family in another package never resolves. A
\ resolved id equal to the declared family is the qualified self-reference and
\ rejects recursive. A family UNSTORED-REASON names, linear payloads and
\ evidence families are rejected.
: TDECL-PAY-FAM? ( str -- n bool ) {: s:str :}
   TFAM-ACTIVE-PKG$ s  s TDECL-PLACED-TOK  TFAM-TOKEN-RESOLVE {: id:n sr:n :}
   sr SR-FOUND <> IF sr s TDECL-AMBIG-REJECT 0 RES-FALSE EXIT THEN
   s id UNSTORED-REASON IF E-TDECL-PAYLOAD TDECL-THROW THEN drop drop drop
   id TDECL-CUR-FAM @ = IF
      s s" invalid layout policy for recursive sum"
         TDECL-SELF-FIX$ E-TDECL-RECURSIVE TDECL-THROW
   THEN
   id TFAM-LAYOUT? id TFAM-CELL? or 0= IF 0 RES-FALSE EXIT THEN
   id TFAM-ARITY@ 0 <> IF 0 RES-FALSE EXIT THEN
   id TFAM-CONCRETE-LINEAR? IF 0 RES-FALSE EXIT THEN
   id RES-TRUE ;

: TDECL-ABSENT-MAY? ( str -- bool ) {: s:str :}
   TFAM-ACTIVE-PKG$ s TFAM-SIG-RESOLVE nip SR-FOUND = IF RES-FALSE EXIT THEN
   s TFAM-MAY-ARRIVE? ;
: TDECL-NO-END-THROW ( str -- ) {: s:str :}
   s s" missing ;VARIANT"
      s" close each `VARIANT` with `;VARIANT`"
      E-TDECL-SYNTAX TDECL-THROW ;
: TDECL-PAY-ELEM ( str -- n ) {: s:str :}
   s STR:LEN 0= IF s TDECL-NO-END-THROW THEN
   s DELIM? IF s s" bad payload token"
      TDECL-TYPE-FIX$ E-TDECL-SYNTAX TDECL-THROW THEN
   s TDECL-KEYWORD? IF s s" bad payload token"
      TDECL-TYPE-FIX$ E-TDECL-SYNTAX TDECL-THROW THEN
   s TDECL-SELF-REF? IF
      s s" invalid layout policy for recursive sum"
         TDECL-SELF-FIX$ E-TDECL-RECURSIVE TDECL-THROW
   THEN
   s STR:LEN 1 = IF s TDECL-LETTER EXIT THEN
   s  s TDECL-PLACED-TOK  CON-OF-TOKEN dup 0 <> IF SCHEMA-CON EXIT THEN drop
   s TDECL-PAY-FAM? IF 0 0 SCHEMA-APP EXIT THEN drop
   s TDECL-ABSENT-MAY? IF s TDECL-SRC SIG-UNRES! 0 EXIT THEN
   s s" unknown payload type"
      s" name a type declared before this declaration: `n`, `^u8`, a header parameter or a family; only a `SUMTYPE` variant may apply a family to arguments, as in `box<n>`"
      E-TDECL-PAYLOAD TDECL-THROW ;

\ --- a variant payload may also be a closed parametric application
\ `fam<arg,...>` (each argument a payload element) or a quotation type
\ `[ din -- dout | rin -- rout ]`. An application's schema is an SCH-APP of the
\ family id and argument roots; construct, MATCH and layout resolve each
\ argument against the declaring family's parameters (type-family.f TFC-*). A
\ quotation is one xt cell whose SCH-QUOT schema records all four rows, empty
\ sides included. The quotation parser is shared with STRUCTURE fields.

\ Reentrant scratch for ONE nesting level's argument nodes. Each TDECL-VPAY-ARGS
\ invocation saves a base, pushes its fully-parsed argument node ids above it,
\ then copies [base,top) into CONTIGUOUS schema roots (every deeper nested root
\ already sits below argbase) and rewinds. The nodes cannot accumulate directly on
\ the schema-root pool because a nested application interleaves its own arg roots
\ between this level's arguments.
\ A push may move this scratch, TDV-QUOT-SCR or TDV-PAY-SCR to a new
\ mapping, so a reader holds indices into each across a push, never an address.
TABLE-BASE TDV-ARG-P   SCRATCH-VARIABLE TDV-ARG-CAP
variable TDV-ARG-N
: TDV-ARG-SCR ( -- ^n ) TDV-ARG-P @ ;

: TDV-ARG+ ( n -- ) {: node:n :}
   TDV-ARG-P TDV-ARG-CAP TDV-ARG-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   node TDV-ARG-N @ cells TDV-ARG-SCR + !
   TDV-ARG-N @ 1 + TDV-ARG-N ! ;

defer TDV-ELEM-XT ( str -- n nominal )   \ forward ref for the ELEM<->ARGS<->QUOT recursion

\ The layout or cell family a payload token names, arity left to TDV-ARGS-BUILD.
\ One with a scope or region parameter is rejected: a SUMTYPE header lists none.
: TDECL-VPAY-FAM? ( str -- n bool ) {: s:str :}
   TFAM-ACTIVE-PKG$ s  s TDECL-PLACED-TOK  TFAM-TOKEN-RESOLVE {: id:n sr:n :}
   sr SR-FOUND <> IF sr s TDECL-AMBIG-REJECT 0 RES-FALSE EXIT THEN
   id TFAM-NONVALUE-PARAM? IF
      s s" takes a scope or region, which a `SUMTYPE` payload cannot hold"
      s" hold it in a field of an `ENUM` whose header lists its scope and region parameters, as in `ENUM box<p,q>` with `FIELD v read-view<p,q,u8>`"
      E-TDECL-PAYLOAD TDECL-THROW THEN
   id TFAM-LAYOUT? id TFAM-CELL? or 0= IF 0 RES-FALSE EXIT THEN
   id RES-TRUE ;

: TDV-ARGS-BUILD ( str n n -- n ) {: fs:str fam:n base:n :}
   TDV-ARG-N @ base - {: cnt:n :}
   cnt fam TFAM-ARITY@ <> IF
      base TDV-ARG-N !
      fs s" type family applied to wrong number of arguments"
      s" give the family as many type arguments as its header declares"
      E-TDECL-PAYLOAD TDECL-THROW
   THEN
   SIG-UNRES @ IF base TDV-ARG-N ! 0 EXIT THEN
   SCHEMA-ROOT-N@ {: argbase:n :}
   base BEGIN dup TDV-ARG-N @ < WHILE
      dup cells TDV-ARG-SCR + @ SCHEMA-ROOT+ drop
      1 +
   REPEAT drop
   base TDV-ARG-N !
   fam argbase cnt SCHEMA-APP ;

\ A qualified or applied self-reference resolves to the just-registered record, so
\ recursion is rejected by id. The end is the address just past the closing `>`.
: TDECL-VPAY-ARGS ( str n -- n ^u8 ) {: fs:str fam:n :}
   fam TDECL-CUR-FAM @ = IF
      fs s" invalid layout policy for recursive sum"
         TDECL-SELF-FIX$ E-TDECL-RECURSIVE TDECL-THROW
   THEN
   TDV-ARG-N @ {: base:n :}
   BEGIN
      TDECL-NEXT
      dup s" >" STR:= IF
         dup STR:DATA swap STR:LEN + fs fam base TDV-ARGS-BUILD swap EXIT
      THEN
      dup DELIM? IF s" bad type application"
         TDECL-APP-FIX$ E-TDECL-SYNTAX TDECL-THROW THEN
      TDV-ELEM-XT TDV-ARG+
      TDECL-NEXT
      dup s" ," STR:= IF drop ELSE
      dup s" >" STR:= IF
         dup STR:DATA swap STR:LEN + fs fam base TDV-ARGS-BUILD swap EXIT
      ELSE
         s" bad type application" TDECL-APP-FIX$ E-TDECL-SYNTAX TDECL-THROW
      THEN THEN
   AGAIN ;

\ Each quotation side is an ordered row of zero or more payload elements.
\ Element ids collect in a reentrant scratch and land as one contiguous run of
\ schema roots per side, after every element's own argument roots, so each
\ SCH-ROW range stays contiguous. Without a `|` clause the rin and rout rows
\ are empty and no return clause is stored; an explicit clause pins both.
TABLE-BASE TDV-QUOT-P   SCRATCH-VARIABLE TDV-QUOT-CAP
: TDV-QUOT-SCR ( -- ^n ) TDV-QUOT-P @ ;
: TDV-QUOT+ ( n -- ) {: node:n :}
   TDV-QUOT-P TDV-QUOT-CAP TDV-QUOT-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   node 0= IF -1 TDV-QUOT-MISS ! THEN
   node TDV-QUOT-N @ cells TDV-QUOT-SCR + !
   TDV-QUOT-N @ 1 + TDV-QUOT-N ! ;
\ The element just read becomes the top data input, marked borrowed when flag is set.
: TDV-BORROW-PUSHED ( bool -- ) {: flag:bool :}
   TDV-BORROW-BITS @ 1 flag BORROW-PUSH TDV-BORROW-BITS ! ;
\ The row's marks: those of its data inputs, none for another side.
: TDV-ROW-MARKS ( -- n ) TDV-BORROW-ON @ IF TDV-BORROW-BITS @ ELSE 0 THEN ;
: TDV-QUOT-BUILD-ROW ( n -- n ) {: base:n :}
   TDV-QUOT-MISS @ IF base TDV-QUOT-N ! 0 EXIT THEN
   SCHEMA-ROOT-N@ {: estart:n :}
   TDV-QUOT-N @ base - {: cnt:n :}
   base BEGIN dup TDV-QUOT-N @ < WHILE
      dup cells TDV-QUOT-SCR + @ SCHEMA-ROOT+ drop
      1 +
   REPEAT drop
   base TDV-QUOT-N !
   estart cnt TDV-ROW-MARKS SCHEMA-ROW-LENT ;
: TDV-QUOT-EMPTY-ROW ( -- n ) SCHEMA-ROOT-N@ 0 SCHEMA-ROW ;
: TDV-QUOT-FINISH ( n n n n bool n n -- n )
   {: din:n dout:n rin:n rout:n hasr:bool facts:n outer:n :}
   TDV-QUOT-MISS @ {: missing:n :}
   outer TDV-QUOT-MISS !
   missing 0 <> IF 0 EXIT THEN
   din dout rin rout hasr facts SCHEMA-QUOT ;
: TDV-BORROW-REASON$ ( -- str )
   s" `&` marks only an input of a quotation type, among its top 48 inputs" ;
: TDV-BORROW-FIX$ ( -- str )
   s" write `&` only before one of a quotation type's top 48 inputs, as in `[ &str -- ]`" ;
: TDV-FACTS-HELP$ ( -- str )
   s" write the facts after the last outputs, as `[ n -- n renders ]`" ;
\ Rejects the token a u, a fact word where the side may not end in facts.
: TDV-FACT-PLACE ( str [ str str str n -- ] -- ) {: s:str fail :}
   s s" a fact follows only the last outputs" TDV-FACTS-HELP$ E-TDECL-SYNTAX fail execute ;
\ One token a u of a side stating FACTS so far: a type joins the row, a fact word, when OK lets
\ the side end in them, joins the facts. A fact is stated once and only fact words follow it.
: TDV-QUOT-TOK ( n str [ str -- n ] [ str str str n -- ] bool -- n )
   {: facts:n s:str elem fail ok:bool :}
   s STATED-FLAG {: flag:n :}
   flag 0 <> IF
      ok 0= IF s fail TDV-FACT-PLACE facts EXIT THEN
      facts flag and 0 <> IF
         s s" this fact is already stated" s" state each fact once"
         E-TDECL-SYNTAX fail execute facts EXIT
      THEN
      facts flag or EXIT
   THEN
   facts 0 <> IF
      s s" a type follows the facts" TDV-FACTS-HELP$ E-TDECL-SYNTAX fail execute facts EXIT
   THEN
   s STR:LEN 0 > IF s STR:DATA c@ 38 = ELSE RES-FALSE THEN {: marked:bool :}
   marked IF
      TDV-BORROW-ON @ 0=  s STR:LEN 1 = or IF
         s TDV-BORROW-REASON$ TDV-BORROW-FIX$ E-TDECL-SYNTAX fail execute facts EXIT
      THEN
      s STR:DATA 1 + s STR:LEN 1 - >str elem execute TDV-QUOT+
   ELSE s elem execute TDV-QUOT+ THEN
   TDV-BORROW-ON @ IF
      marked TDV-BORROW-PUSHED
      TDV-BORROW-BITS @ -1 = IF
         s TDV-BORROW-REASON$ TDV-BORROW-FIX$ E-TDECL-SYNTAX fail execute
      THEN
   THEN
   facts ;
\ One side: its row, the facts it states, 0 when none, and the separator that ends it.
: TDV-QUOT-SIDE ( [ -- str ] [ str -- n ] [ str str str n -- ] bool -- n n str )
   {: next elem fail ok:bool :}
   TDV-QUOT-N @ {: base:n :}
   0 BEGIN next execute dup DELIM? 0= WHILE
      elem fail ok TDV-QUOT-TOK
   REPEAT
   {: facts:n sep:str :}
   base TDV-QUOT-BUILD-ROW facts sep ;
: TDV-QUOT-EXPECT ( str str [ str str str n -- ] -- )
   {: s:str es:str fail :}
   s es STR:= IF EXIT THEN
   s STR:LEN 0= IF s s" the quotation type is not closed"
      s" close the quotation type with `]`"
      E-TDECL-SYNTAX fail execute EXIT THEN
   s
   es s" --" STR:= IF s" the quotation type needs `--` here"
   ELSE s" the quotation type needs `]` here" THEN
   s" write the quotation type as `[ in -- out ]`"
   E-TDECL-SYNTAX fail execute ;

\ The levels open in the type being read, 0 at each whole type: a node reader
\ rejects its token at EFFECT-DEPTH-MAX, and a quotation's rows open one more.
variable TYPE-LEVEL
\ The reason and fix of a type nested past the limit.
: TDECL-DEPTH-TEXTS ( -- str str )
   LABEL-START
   s" type nested too deep: at most " LABEL+
   EFFECT-DEPTH-MAX REJECTION:DIGITS LABEL+
   s"  levels" LABEL+
   LABEL$
   s" declare an inner part as a type of its own (`NEWTYPE` or `STRUCTURE`) and use its name here" ;

\ Shared by variant payloads and STRUCTURE fields, each supplying its token
\ stream, element resolver and rejecter, which is given the token it stopped at.
\ The facts follow the last outputs: the data outputs' when there is no `|`.
: PARSE-QUOT ( [ -- str ] [ str -- n ] [ str str str n -- ] -- n )
   {: next elem fail :}
   TYPE-LEVEL @ EFFECT-DEPTH-MAX >= IF
      s" " TDECL-DEPTH-TEXTS E-TDECL-CAP fail execute THEN
   TYPE-LEVEL @ 1 + TYPE-LEVEL !
   TDV-QUOT-MISS @ {: outer:n :}
   0 TDV-QUOT-MISS !
   TDV-BORROW-ON @ TDV-BORROW-BITS @ {: on0:n bits0:n :}
   -1 TDV-BORROW-ON !  0 TDV-BORROW-BITS !
   next elem fail RES-FALSE TDV-QUOT-SIDE nip {: din:n sep:str :}
   0 TDV-BORROW-ON !
   sep s" --" fail TDV-QUOT-EXPECT
   next elem fail RES-TRUE TDV-QUOT-SIDE {: dout:n dfacts:n end:str :}
   end s" |" STR:= IF
      dfacts 0 <> IF end fail TDV-FACT-PLACE THEN
      next elem fail RES-FALSE TDV-QUOT-SIDE nip {: rin:n rsep:str :}
      rsep s" --" fail TDV-QUOT-EXPECT
      next elem fail RES-TRUE TDV-QUOT-SIDE {: rout:n rfacts:n rend:str :}
      rend s" ]" fail TDV-QUOT-EXPECT
      din dout rin rout RES-TRUE rfacts outer TDV-QUOT-FINISH
   ELSE
      end s" ]" fail TDV-QUOT-EXPECT
      din dout TDV-QUOT-EMPTY-ROW TDV-QUOT-EMPTY-ROW RES-FALSE dfacts outer TDV-QUOT-FINISH
   THEN
   on0 TDV-BORROW-ON !  bits0 TDV-BORROW-BITS !
   TYPE-LEVEL @ 1 - TYPE-LEVEL ! ;

: TDECL-QUOT-FAIL ( str str str n str -- )
   {: ts:str ws:str fs:str code:n qs:str :}
   ts STR:LEN 0= IF qs ELSE ts THEN ws fs code TDECL-THROW ;
\ A quotation never reads past its variant: `;VARIANT` ends it as the text's end would.
: TDECL-VPAY-QUOT ( str -- n ) {: qs:str :}
   [: TDECL-NEXT dup s" ;variant" STR:=CI IF STR:DATA 0 >str THEN ;]
   [: TDV-ELEM-XT ;] [: qs TDECL-QUOT-FAIL ;] PARSE-QUOT
   SIG-UNRES @ IF drop 0 THEN ;

\ An application of a family no payload holds is rejected over its whole text,
\ head to `>`, as STRUCTURE marks `width<n>`.
: TDECL-VPAY-UNSTORED ( n ^u8 ^u8 -- ) {: fam:n a:^ end:^ :}
   a end PTR>N a PTR>N - >str  fam UNSTORED-REASON
   IF E-TDECL-PAYLOAD TDECL-THROW THEN drop drop drop ;

\ a resolved family head followed by `<` is a parametric application; any other
\ next token is pushed back and reported as not-an-application so the head falls
\ through to the bare arity-0 grammar (or its reject).
: TDECL-VPAY-APP? ( str -- n bool ) {: s:str :}
   s TDECL-VPAY-FAM? 0= IF drop 0 RES-FALSE EXIT THEN
   {: fam:n :}
   TDECL-NEXT dup s" <" STR:= IF
      drop s fam TDECL-VPAY-ARGS fam s STR:DATA rot TDECL-VPAY-UNSTORED RES-TRUE EXIT THEN
   PK! 0 RES-FALSE ;

\ An absent head has no arity or layout to build. Consume its complete
\ application, checking each independently known argument with the ordinary
\ variant payload parser before the declaration is rolled back.
: TDECL-VPAY-LOOSE-APP ( -- )
   BEGIN
      TDECL-NEXT
      dup s" >" STR:= IF drop EXIT THEN
      dup DELIM? IF s" bad type application"
         TDECL-APP-FIX$ E-TDECL-SYNTAX TDECL-THROW THEN
      TDV-ELEM-XT drop
      TDECL-NEXT
      dup s" ," STR:= IF drop ELSE
      dup s" >" STR:= IF drop EXIT ELSE
         s" bad type application" TDECL-APP-FIX$ E-TDECL-SYNTAX TDECL-THROW
      THEN THEN
   AGAIN ;

: TDECL-VPAY-ONE ( str -- n ) {: s:str :}
   s s" [" STR:= IF s TDECL-VPAY-QUOT EXIT THEN
   s s" ptr" STR:= IF s s" unknown payload type"
      TDECL-PTR-FIX$ E-TDECL-PAYLOAD TDECL-THROW THEN
   s SIG-CARET? IF
      s SIG-CARET-BARE? IF s s" pointer without a pointee"
         TDECL-PTR-FIX$ E-TDECL-PAYLOAD TDECL-THROW THEN
      s SIG-CARET-POINTEE TDV-ELEM-XT
      SIG-UNRES @ IF drop 0 EXIT THEN
      SCHEMA-PTR EXIT THEN
   s TDECL-VPAY-APP? IF EXIT THEN drop
   s STR:LEN 1 = IF s TDECL-PAY-ELEM EXIT THEN
   s  s TDECL-PLACED-TOK  CON-OF-TOKEN dup 0 <> IF drop s TDECL-PAY-ELEM EXIT THEN drop
   s TDECL-ABSENT-MAY? IF
      s TDECL-SRC SIG-UNRES!
      TDECL-NEXT dup s" <" STR:= IF drop TDECL-VPAY-LOOSE-APP
      ELSE PK! THEN
      0 EXIT
   THEN
   s TDECL-PAY-ELEM ;
: TDECL-VPAY-ELEM ( str -- n ) {: s:str :}
   TYPE-LEVEL @ EFFECT-DEPTH-MAX >= IF
      s TDECL-DEPTH-TEXTS E-TDECL-CAP TDECL-THROW THEN
   TYPE-LEVEL @ 1 + TYPE-LEVEL !
   s TDECL-VPAY-ONE
   TYPE-LEVEL @ 1 - TYPE-LEVEL ! ;
: TDV-ELEM-INSTALL ( -- ) [: TDECL-VPAY-ELEM ;] is TDV-ELEM-XT ;
TDV-ELEM-INSTALL

\ --- READ-TYPE reads one type by the signature grammar (SIG-TYPE) and stores
\ the checker's term as a schema node. A definer's type has no letters: its
\ parameters come from EFFECT:NAMED. A type variable, a row variable and a
\ fresh name are letters, and a view's region slots take only those.

\ The token past its leading carets: `^a` spells a pointer to the letter `a`.
: READ-UNCARET ( str -- str ) {: s:str :}
   0 BEGIN dup s STR:LEN < IF s STR:DATA over + c@ 94 = ELSE RES-FALSE THEN WHILE 1+ REPEAT
   {: k:n :}  s STR:DATA k +  s STR:LEN k - >str ;

: READ-LETTER? ( str -- bool ) {: s:str :}
   s STR:LEN 0= IF RES-FALSE EXIT THEN
   s FRESH-ATOM-TOK? IF RES-TRUE EXIT THEN
   s ROW-LEAD? IF RES-TRUE EXIT THEN
   s SIG-VAR-SLOT 0 < IF RES-FALSE EXIT THEN
   s SIG-FAM? nip 0= ;

\ The first letter in the signature text, a 0 for none.
: READ-LETTER ( -- str )
   0 SI !  PKRESET
   BEGIN NEXT-SIG-TOK dup STR:LEN 0 <> WHILE
      READ-UNCARET dup READ-LETTER? IF EXIT THEN drop
   REPEAT ;

\ Roots the nodes staged from base on as one contiguous run, the last staged
\ first when flip, unstages them and answers the run's start.
: READ-ROOTS ( n bool -- n ) {: base:n flip:bool :}
   SCHEMA-ROOT-N@ {: start:n :}
   TDV-ARG-N @ base - 0 ?do
      flip IF TDV-ARG-N @ 1 - i - ELSE base i + THEN
      cells TDV-ARG-SCR + @ SCHEMA-ROOT+ drop
   loop
   base TDV-ARG-N !  start ;

defer TERM-SCHEMA-XT ( n -- n )

\ Stages term t's node; false when it has none.
: READ-STAGE-TERM ( n -- bool )
   TERM-SCHEMA-XT dup 0= IF drop RES-FALSE EXIT THEN TDV-ARG+ RES-TRUE ;

: READ-APP ( n -- n ) {: t:n :}
   TDV-ARG-N @ {: base:n :}
   t PARAM>ARGC 0 ?do
      t i PARAM>ARG READ-STAGE-TERM 0= IF base TDV-ARG-N ! 0 unloop EXIT THEN
   loop
   t PARAM>FAM  base RES-FALSE READ-ROOTS  t PARAM>ARGC SCHEMA-APP ;

\ A quotation side, whose top cell the term holds first, as a SCH-ROW node of
\ its cells deepest first, the cells MARKS marks borrowed.
: READ-SIDE ( n n -- n ) {: row:n marks:n :}
   TDV-ARG-N @ {: base:n :}
   row R-RES BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE READ-STAGE-TERM 0= IF drop base TDV-ARG-N ! 0 EXIT THEN
      P>REST R-RES
   REPEAT drop
   TDV-ARG-N @ base - {: k:n :}
   base RES-TRUE READ-ROOTS k marks SCHEMA-ROW-LENT ;

\ A quotation whose data sides share their tail and whose return sides are
\ one empty row: `| -- ` is neutral, so it stores as no clause.
: READ-QUOT ( n -- n ) {: q:n :}
   q Q>RIN R-RES {: rin:n :}
   rin TAG S-PUSH =  rin q Q>ROUT R-RES <> or IF 0 EXIT THEN
   q Q>DIN ROW-TAIL q Q>DOUT ROW-TAIL <> IF 0 EXIT THEN
   \ A cell is an element here, so the term's borrowed marks are the row's.
   q Q>DIN q Q>LENT READ-SIDE dup 0= IF EXIT THEN {: din:n :}
   q Q>DOUT 0 READ-SIDE dup 0= IF EXIT THEN {: dout:n :}
   din dout TDV-QUOT-EMPTY-ROW TDV-QUOT-EMPTY-ROW
   RES-FALSE q Q>FACTS TYPE-FACTS SCHEMA-QUOT ;

\ The schema node of a closed type's term, 0 for one no node holds: an atom
\ other than `xt`, a binder or a variable.
: TERM-SCHEMA ( n -- n )
   T-RES {: t:n :}
   t TAG T-CON = IF t PAY SCHEMA-CON EXIT THEN
   t TAG T-PTR = IF
      t PTR>INNER TERM-SCHEMA-XT dup 0= IF EXIT THEN SCHEMA-PTR EXIT
   THEN
   t TAG T-PARAM = IF t READ-APP EXIT THEN
   t TAG T-QUOT = IF t READ-QUOT EXIT THEN
   t OPAQUE-XT? IF SCHEMA-XT EXIT THEN
   0 ;
: TERM-SCHEMA-INSTALL ( -- ) [: TERM-SCHEMA ;] is TERM-SCHEMA-XT ;
TERM-SCHEMA-INSTALL

\ The parse's reject: the token SGBAD latched and why.
: READ-BAD ( [ str str n n -- ] -- ) {: fail :}
   SGBAD-A @ SGBAD-U @ >str
   SGBAD-AMBIG? IF
      s" ambiguous type family" E-USING-AMBIGUOUS 0 fail execute EXIT
   THEN
   SGBAD-UNKNOWN? IF s" unknown type" E-TDECL-PAYLOAD 0 fail execute EXIT THEN
   SGBAD-ARITY? IF
      s" type family applied to wrong number of arguments"
      E-TDECL-SYNTAX 0 fail execute EXIT
   THEN
   s" bad type" E-TDECL-SYNTAX 0 fail execute ;

\ The one type the text spells, read by the signature grammar where the
\ definer runs. A letter in it runs LETTER with the letter; any other reject,
\ a name that may arrive later and text past the type included, runs FAIL
\ with the token, the reason, the code and the STG- reason when no stored
\ form holds the type, else 0.
: READ-TYPE ( str [ str str n n -- ] [ str -- ] -- n )
   {: s:str fail letter :}
   s STR:DATA SB!  s STR:LEN SL !
   READ-LETTER {: ls:str :}
   ls STR:LEN 0 <> IF ls letter execute 0 EXIT THEN
   SIG-UNRES-CLEAR  SGBAD-CLEAR  0 TDV-ARG-N !
   PKRESET NMAP-RESET ROWMAP-RESET FAM-RESET  0 SQUOT-N !  0 BIND-DEPTH !
   0 SIG-LEVEL !  0 SGHASR !  0 RR-SHARED !  0 SI !
   NEXT-SIG-TOK {: ts:str :}
   ts STR:LEN 0= IF ts s" missing type" E-TDECL-SYNTAX 0 fail execute 0 EXIT THEN
   ts SIG-TYPE {: term:n :}
   NEXT-SIG-TOK {: es:str :}
   SGBAD @ IF fail READ-BAD 0 EXIT THEN
   CHECKER-SIG-UNRES-TAKE IF
      s" unknown type" E-TDECL-PAYLOAD 0 fail execute 0 EXIT
   THEN drop
   es STR:LEN 0 <> IF
      es s" one type expected" E-TDECL-SYNTAX 0 fail execute 0 EXIT
   THEN
   term TERM-SCHEMA dup 0 <> IF EXIT THEN drop
   s STR:DATA 0 >str STG-UNSTORABLE-TYPE STGR-REASON$ E-TDECL-SYNTAX
   STG-UNSTORABLE-TYPE fail execute 0 ;

variable TDV-TAG   variable TDV-N    variable TDV-MAX
variable TDV-SS    variable TDV-PC   variable TDV-PW
PTR-VARIABLE TDV-NA    variable TDV-NU

: TDECL-VARIANT-NAME ( str -- ) {: kw:str :}
   TDECL-NEXT {: s:str :}
   s STR:LEN 0= IF kw s" missing name"
      s" write a name after `VARIANT`, as in `VARIANT none ;VARIANT`"
      E-TDECL-SYNTAX TDECL-THROW THEN
   s TDECL-REQUIRE-VARIANT-NAME
   s TFAM-DERIVED-TAIL? IF
      TDECL-CUR-FAM @ TFAM-DERIVE-ANY? IF s TDECL-COLLIDE-THROW THEN
   THEN
   s STR:DATA TDV-NA !  s STR:LEN TDV-NU ! ;

: TDECL-VARIANT-CLOSE ( n -- ) {: fam:n :}
   TDV-NA @ TDV-NU @ >str TDECL-TOK!
   s" duplicate variant" TDECL-VARIANT-FIX$ TFAM:E-TFAM-DUP TDECL-ARM
   fam TDV-NA @ TDV-NU @ >str TDV-TAG @ TDV-SS @ TDV-PC @ TDV-PW @ SUMV-ADD drop
   TDV-PW @ TDV-MAX @ max TDV-MAX !
   TDV-TAG @ 1 + TDV-TAG !
   TDV-N @ 1 + TDV-N ! ;

\ Application arguments and quotation effect rows push their roots into the
\ schema-root pool while the element parses, so element nodes collect here and
\ land as one contiguous block after every argument root (TDECL-VARIANT-FINISH).
\ Variants never nest, so one scratch suffices.
TABLE-BASE TDV-PAY-P   SCRATCH-VARIABLE TDV-PAY-CAP
variable TDV-PAY-N
: TDV-PAY-SCR ( -- ^n ) TDV-PAY-P @ ;
: TDV-PAY+ ( n -- ) {: node:n :}
   TDV-PAY-P TDV-PAY-CAP TDV-PAY-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   node TDV-PAY-N @ cells TDV-PAY-SCR + !
   TDV-PAY-N @ 1 + TDV-PAY-N ! ;
\ Every SCH-PARAM in a landed variant's payload subtree (plain element,
\ application argument, quotation side) must lie within the declaring family's
\ arity (TFAM-SCH-ARITY); an out-of-arity parameter rejects inside TDECL-RUN's
\ transaction. This is the authoritative check; the TDECL-LETTER parse gate
\ is not. The letter renders through the shared
\ declaration alphabet.
create TDV-BADLETTER 1 allot
: TDECL-VPAY-ARITY ( n n n -- ) {: fam:n base:n count:n :}
   0 BEGIN dup count < WHILE
      base over + SCHEMA-ROOT@ fam swap TFAM-SCH-ARITY
      dup 0 >= IF
         TFAM-DECL-PARAM>CHAR drop TDV-BADLETTER c!
         TDV-BADLETTER 1 >str s" payload parameter out of family arity"
         TDECL-PARAM-FIX$ E-TDECL-PAYLOAD TDECL-THROW
      THEN
      drop 1 +
   REPEAT drop ;
: TDECL-VARIANT-FINISH ( n -- ) {: fam:n :}
   SIG-UNRES @ IF
      TDV-NA @ TDV-NU @ >str TDECL-SEEN? IF
         TDV-NA @ TDV-NU @ >str s" duplicate variant"
            TDECL-VARIANT-FIX$ TFAM:E-TFAM-DUP TDECL-THROW THEN
   THEN
   TDV-NA @ TDV-NU @ >str TDECL-SEEN+
   SIG-UNRES @ IF EXIT THEN
   SCHEMA-ROOT-N@ TDV-SS !
   0 TDV-PC !
   0 BEGIN dup TDV-PAY-N @ < WHILE
      dup cells TDV-PAY-SCR + @ SCHEMA-ROOT+ drop
      TDV-PC @ 1 + TDV-PC !
      1 +
   REPEAT drop
   fam TDV-SS @ TDV-PC @ TDECL-VPAY-ARITY
   fam TDECL-VARIANT-CLOSE ;

\ The reason and fix, both empty when an integer compares by `=` or a family by
\ its own EQ and HASH; no checked pointer equality exists, and comparing a
\ linear value consumes it.
: TDECL-DERIVE-WHY ( n n -- str str )
   {: fam:n node:n :}
   node SCHEMA-CON? IF
      node SCHEMA-A@ CT-INT? IF s" " s" " EXIT THEN
      s" payload type has no derived equality"
      s" give the payload an integer type, or drop `eq` and `hash` from `DERIVE`"
      EXIT THEN
   node SCHEMA-PTR? IF
      s" pointer payloads have no derived equality"
      s" drop `eq` and `hash` from `DERIVE`, or give the payload a type that is not a pointer"
      EXIT THEN
   node SCHEMA-APP? 0= IF
      s" payload role has no derived equality"
      s" give each payload an integer type or a family that derives the same features, or drop `eq` and `hash` from `DERIVE`"
      EXIT THEN
   node SCHEMA-A@ {: ff:n :}
   ff TFAM-GEN-PUBLIC? 0= IF
      ff TFAM-PKG$ fam TFAM-PKG$ STR:=CI 0= IF
         s" field family's derived words are private to its package"
         s" declare the field's family in a public section of its package, or drop `eq` and `hash` from `DERIVE`"
         EXIT THEN THEN
   fam TFAM-DERIVE-EQ? ff TFAM-DERIVE-EQ? 0= and IF
      s" field family must also derive eq"
      s" add `DERIVE eq` to the field's family, or drop `eq` from this `DERIVE`"
      EXIT THEN
   fam TFAM-DERIVE-HASH? ff TFAM-DERIVE-HASH? 0= and IF
      s" field family must also derive hash"
      s" add `DERIVE hash` to the field's family, or drop `hash` from this `DERIVE`"
      EXIT THEN
   s" " s" " ;

: TDECL-REQUIRE-DERIVABLE ( str n n -- )
   {: ts:str fam:n node:n :}
   fam TFAM-DERIVE-EQ? fam TFAM-DERIVE-HASH? or 0= IF EXIT THEN
   fam node TDECL-DERIVE-WHY {: ws:str fs:str :}
   ws STR:LEN 0= IF EXIT THEN
   ts ws fs E-TDECL-DERIVE TDECL-THROW ;

: TDECL-VARIANT ( str n -- ) {: kw:str fam:n :}
   kw TDECL-VARIANT-NAME
   0 TDV-PW !  0 TDV-ARG-N !  0 TDV-PAY-N !
   BEGIN
      TDECL-NEXT
      dup s" ;variant" STR:=CI IF drop fam TDECL-VARIANT-FINISH EXIT THEN
      0 TYPE-LEVEL !  dup TDECL-VPAY-ELEM
      SIG-UNRES @ IF drop drop ELSE
         >r fam r@ TDECL-REQUIRE-DERIVABLE r>
         dup fam swap TFAM-SCH-WIDTH TDV-PW @ + TDV-PW ! TDV-PAY+
      THEN
   AGAIN ;

: TDECL-SUM-VARIANTS ( n -- ) {: fam:n :}
   BEGIN
      TDECL-NEXT
      dup STR:LEN 0= IF drop EXIT THEN
      dup s" variant" STR:=CI 0= IF
         s" unexpected token in sum declaration"
            s" write each variant as `VARIANT name type ... ;VARIANT`, after any `POLICY` and `DERIVE` clause"
            E-TDECL-SYNTAX TDECL-THROW
      THEN
      fam TDECL-VARIANT
   AGAIN ;

private
EXPORT BOOT:data-base
EXPORT CHECK:CHECKER-COLON-SCAN
EXPORT CHECKER-RESOLVE:HEAD-RECORD
EXPORT CHECKER-RESOLVE:HOLDER$
EXPORT CHECKER-RESOLVE:HOLDER-BY-FAMILY
EXPORT CHECKER-RESOLVE:HOLDER-BY-PACKAGE
EXPORT CHECKER-RESOLVE:HOLDER-FREE
EXPORT CHECKER-RESOLVE:HOLDER-STATE
EXPORT CHECKER-RESOLVE:HOLDER-WHY
EXPORT CHECKER-RESOLVE:HOLDER-WORD$

\ A part's family makes its constructor package a part with no private wordlist.
\ TF-INTERN may move the pool TFAM-PKG$ and TFAM-NAME$ read, so it runs last.
: TDECL-CTOR-PUBLISH ( n n n -- ) {: fam:n vstart:n count:n :}
   fam TFAM-GEN-PUBLIC? 0= IF EXIT THEN
   TDN-A @ TDN-U @ >str TDECL-TOK!
   fam TFAM-PKG$ fam TFAM-NAME$ HOLDER$ {: cs:str :}
   cs CHECKER-COLON-SCAN {: cn:n ci:n :}
   cs cn ci HOLDER-STATE {: st:n :}
   st HOLDER-FREE =  cn 0 <> and  cs TFAM-CTOR-PKG? and
   IF HOLDER-BY-FAMILY ELSE st THEN {: by:n :}
   by HOLDER-FREE <> IF
      by HOLDER-BY-PACKAGE = IF cs ELSE fam TFAM-NAME$ THEN
      by HOLDER-WHY E-TDECL-NAME TDECL-THROW-AT
   THEN
   cn 0 <> IF cs RES-FALSE CHECKER-OVERLAY:NS-ENSURE drop THEN
   cs TF-INTERN {: coff:n :}
   count 0 DO  vstart i +  coff cs STR:LEN SUMV-CTOR-PKG!  LOOP ;

\ `POLICY <name>` follows the arity (sum/product) or the name (enum), before the
\ first VARIANT/FIELD; a missing clause leaves TL-STACK-CELL-TAG. stack-cell-tag
\ and packed-tag are accepted: packed keeps the stack representation and bakes a
\ LAY memory descriptor at close (TDECL-LAYOUT-DESC). niche-null is accepted for
\ one shape, checked once the variants are read; boxed rejects as not supported
\ until codegen lowers it. Any other token, `custom` included (the LAY registry
\ tolerates it), is an unknown policy.

: TDECL-POLICY-DEFERRED? ( str -- bool ) {: s:str :}
   s s" boxed" STR:=CI ;
: TDECL-POLICY-SET ( str n -- ) {: s:str fam:n :}
   s s" stack-cell-tag" STR:=CI IF fam TL-STACK-CELL-TAG TFAM-LAYOUT! EXIT THEN
   s s" packed-tag" STR:=CI IF fam TL-PACKED-TAG TFAM-LAYOUT! EXIT THEN
   s s" niche-null" STR:=CI IF fam TL-NICHE TFAM-LAYOUT! EXIT THEN
   s TDECL-POLICY-DEFERRED? IF
      s s" layout policy not yet supported"
         s" replace `boxed` with `stack-cell-tag`, `packed-tag` or `niche-null`, or drop the `POLICY` clause"
         E-TDECL-POLICY TDECL-THROW
   THEN
   s s" unknown layout policy"
      s" name `stack-cell-tag`, `packed-tag` or `niche-null` after `POLICY`"
      E-TDECL-POLICY TDECL-THROW ;
\ Bake the packed memory descriptor at declaration close, when the variant /
\ field counts that PACKED-DESC reads are final. stack-cell-tag families bake
\ no LAY record (nothing consumes one). Runs inside TDECL-RUN's transaction, so a
\ later close-stage reject rolls LAY-N back with the family record.

: TDECL-LAYOUT-DESC ( n -- ) {: fam:n :}
   fam TFAM-LAYOUT-POLICY@ TL-PACKED-TAG = 0= IF EXIT THEN
   fam TL-PACKED-TAG fam PACKED-DESC LAY-ADD drop ;
: TDECL-POLICY ( n -- ) {: fam:n :}
   TDECL-NEXT {: s:str :}
   s s" policy" STR:=CI 0= IF s PK! EXIT THEN     \ no clause: push the token back for the body loop
   TDECL-NEXT {: ps:str :}
   ps STR:LEN 0= IF TDN-A @ TDN-U @ >str s" missing layout policy name"
      s" name a policy after `POLICY`: `stack-cell-tag`, `packed-tag` or `niche-null`"
      E-TDECL-POLICY TDECL-THROW THEN
   ps fam TDECL-POLICY-SET ;

\ A niche-null value is one cell whose zero is the empty first variant, so the
\ family is that variant and one holding a single `^` field.
: TDECL-NICHE-MESSAGE$ ( -- str )
   s" niche-null needs an empty variant, then one pointer field" ;

: TDECL-NICHE-THROW ( -- )
   TDN-A @ TDN-U @ >str TDECL-NICHE-MESSAGE$
      s" drop `POLICY niche-null`, or declare an empty variant, then one holding a single `^` payload"
      E-TDECL-POLICY TDECL-THROW ;
: TDECL-NICHE-SHAPE? ( n -- bool ) {: vstart:n :}
   TDV-N @ 2 <> IF RES-FALSE EXIT THEN
   vstart SUMV-SCH-COUNT@ 0 <> IF RES-FALSE EXIT THEN
   vstart 1 + SUMV-SCH-COUNT@ 1 <> IF RES-FALSE EXIT THEN
   vstart 1 + SUMV-SCH-START@ SCHEMA-ROOT@ SCHEMA-PTR? ;
: TDECL-NICHE-REQUIRE ( n n -- ) {: fam:n vstart:n :}
   fam TFAM-NICHE? 0= IF EXIT THEN
   vstart TDECL-NICHE-SHAPE? IF EXIT THEN
   TDECL-NICHE-THROW ;

\ `DERIVE <feature>...` follows POLICY and precedes every VARIANT and FIELD, so
\ each payload is judged against the family's final flags as it is read.

: TDECL-DERIVE-GUARD ( str n -- ) {: s:str fam:n :}
   fam TFAM-ARITY@ 0 <> IF
      s s" derive requires a concrete (arity 0) family"
         s" drop `eq` and `hash` from `DERIVE`, or declare the family with no type parameters"
         E-TDECL-DERIVE TDECL-THROW THEN ;
: TDECL-DERIVE-SET ( str n -- ) {: s:str fam:n :}
   s s" eq" STR:=CI IF
      s fam TDECL-DERIVE-GUARD  fam TFAM-DERIVE-EQ! EXIT THEN
   s s" hash" STR:=CI IF
      s fam TDECL-DERIVE-GUARD  fam TFAM-DERIVE-HASH! EXIT THEN
   s s" init" STR:=CI IF
      s s" derive init requires a STRUCTURE"
         s" drop `init` from `DERIVE`: only a `STRUCTURE` derives it"
         E-TDECL-DERIVE TDECL-THROW THEN
   s s" tag" STR:=CI IF
      s s" derive tag requires an enum"
         s" drop `tag` from `DERIVE`: only an `ENUM` derives it"
         E-TDECL-DERIVE TDECL-THROW THEN
   s s" name" STR:=CI IF
      s s" derive name requires an enum"
         s" drop `name` from `DERIVE`: only an `ENUM` derives it"
         E-TDECL-DERIVE TDECL-THROW THEN
   s s" order" STR:=CI IF
      s s" derive feature not yet supported"
         s" drop `order` from `DERIVE` and write the comparison as a word of your own"
         E-TDECL-DERIVE TDECL-THROW THEN
   s s" unknown derive feature"
      s" name `eq`, `hash` or `init` after `DERIVE`"
      E-TDECL-DERIVE TDECL-THROW ;
\ Each `DERIVE` names one feature; a feature right after it is a second one.
: TDECL-DERIVE-FEATURE? ( str -- bool ) {: s:str :}
   s s" eq" STR:=CI
   s s" hash" STR:=CI or
   s s" init" STR:=CI or
   s s" tag" STR:=CI or
   s s" name" STR:=CI or
   s s" order" STR:=CI or ;
: TDECL-DERIVE-CLAUSE ( n -- ) {: fam:n :}
   TDECL-NEXT {: fs:str :}
   fs STR:LEN 0= IF TDN-A @ TDN-U @ >str s" missing derive feature"
      s" name a feature after `DERIVE`: `eq`, `hash` or `init`"
      E-TDECL-DERIVE TDECL-THROW THEN
   fs fam TDECL-DERIVE-SET ;            \ unknown rejects
: TDECL-DERIVE-AGAIN? ( -- bool )
   TDECL-NEXT {: s:str :}
   s STR:LEN 0= IF RES-FALSE EXIT THEN
   s s" derive" STR:=CI IF RES-TRUE EXIT THEN
   s TDECL-DERIVE-FEATURE? IF
      s TDECL-DERIVE-ONE-WHY E-TDECL-DERIVE TDECL-THROW THEN
   s PK! RES-FALSE ;
: TDECL-DERIVE ( n -- ) {: fam:n :}
   TDECL-NEXT {: s:str :}
   s s" derive" STR:=CI 0= IF s PK! EXIT THEN
   BEGIN fam TDECL-DERIVE-CLAUSE  TDECL-DERIVE-AGAIN? 0= UNTIL ;

\ --- registration entry points (verify-source, sumtype-front.f and the definers below).

private

: CHECKER-DEFSUM-BODY ( -- n )
   s" write a name after `SUMTYPE`, as in `SUMTYPE shape`" TDECL-HEADER! {: ar:n :}
   TDN-A @ TDN-U @ >str TDECL-REQUIRE-FAMILY-NAME
   TDB-A @ TDB-U @ >str TDECL-CURSOR!
   ar TK-SUM TDECL-FAMILY {: fam:n :}
   fam TDECL-CUR-FAM !                    \ payload self-references reject by id
   fam TDECL-POLICY
   fam TDECL-DERIVE
   SUMV-N @ {: vstart:n :}
   0 TDV-TAG !  0 TDV-N !  0 TDV-MAX !
   fam TDECL-SUM-VARIANTS
   SIG-UNRES @ IF E-TDECL-UNRESOLVED throw THEN
   TDV-N @ 0= IF TDN-A @ TDN-U @ >str s" empty sum"
      s" declare at least one variant, as in `VARIANT none ;VARIANT`"
      E-TDECL-SYNTAX TDECL-THROW THEN
   fam vstart TDECL-NICHE-REQUIRE
   fam vstart TDV-N @ TFAM-VAR-RANGE!
   fam TDV-MAX @ TFAM-SLOTS!
   fam TDECL-LAYOUT-DESC
   \ Generation arms its own reasons: the last payload's is cleared, so a code
   \ thrown while none is armed is rethrown, not reported against that payload.
   TDN-A @ TDN-U @ >str TDECL-TOK!  s" " s" " 0 TDECL-ARM
   fam ;


\ TYPE-DECL's parts install the transaction runner at load.
defer TDECL-TXN-XT ( [ -- renders parses nominal ] -- renders parses nominal )

defer TDECL-CAPACITY-PREFLIGHT-XT ( str n -- )

EXPORT PROVIDED-XT:CHILD-RUN
EXPORT PROVIDED-XT:DEFINE-RUN
EXPORT PROVIDED-XT:ITEM-RUN

\ Makes the child word NAME through CHILD-RUN, of a CHILD-ABI SHAPE and PARAM.
: TDECL-CHILD ( str n n -- )
   {: ns:str shape:n param:n :}
   ns shape param s" " CHILD-RUN drop ;

\ Makes the stored child NAME over TYPE, as TDECL-CHILD makes a child.
: TDECL-STORED-CHILD ( str str -- )
   {: ns:str ts:str :}
   ns CHILD-ABI:STORED 0 ts CHILD-RUN drop ;

\ Makes the stored child NAME over type node NODE, as TDECL-STORED-CHILD does.
: TDECL-NODE-CHILD ( str n -- ) {: ns:str node:n :}
   ns CHILD-ABI:STORED node s" " CHILD-RUN drop ;

\ The structures.f field words, OFF bytes into a record.
: TDECL-CELL-CHILD ( str n -- ) {: ns:str off:n :}
   ns CHILD-ABI:CELL-OFF off TDECL-CHILD ;

: TDECL-PTR-CHILD ( str n -- ) {: ns:str off:n :}
   ns CHILD-ABI:PTR-OFF off TDECL-CHILD ;

: TDECL-BYTE-CHILD ( str n -- ) {: ns:str off:n :}
   ns CHILD-ABI:BYTE-OFF off TDECL-CHILD ;

: TDECL-NAME-PREFLIGHT-MISSING ( str -- )
   drop s" sumtype: generated name preflight not installed" EXIT-STATUS:INTERNAL die ;

: TDECL-CAPACITY-PREFLIGHT-MISSING ( str n -- )
   drop drop s" sumtype: generated capacity preflight not installed" EXIT-STATUS:INTERNAL die ;

: TDECL-PREFLIGHT-DEFAULTS ( -- )
   [: TDECL-NAME-PREFLIGHT-MISSING ;] is TDECL-NAME-PREFLIGHT-XT
   [: TDECL-CAPACITY-PREFLIGHT-MISSING ;] is TDECL-CAPACITY-PREFLIGHT-XT ;
TDECL-PREFLIGHT-DEFAULTS

TABLE-BASE TDGEN-P
SCRATCH-VARIABLE TDGEN-CAP        \ TDGEN-P's room, in cells
variable TDGEN-U
: TDGEN-BUF ( -- ^u8 ) TDGEN-P @ ;

\ TDGEN-BUF holds the name being made. This plan arena grows before publication,
\ so a large family cannot fail halfway through. Each entry keeps relocation-safe
\ offsets for its name. The symbol table rejects collisions within the plan;
\ post-xref name and capacity hooks validate live visibility and every
\ plan-determined fixed registry.
$1000 constant TDPLAN-CAP-INIT
4 constant TDPLAN-ENTRY-CAP-INIT
6 cells constant TDPLAN-REC
$7FFFFFFFFFFFFFFF constant TDPLAN-BYTE-MAX
TDPLAN-BYTE-MAX TDPLAN-REC / constant TDPLAN-ENTRY-MAX
0 cells constant TDPLAN.SYM-OFF
1 cells constant TDPLAN.NAME-OFF-OFF
2 cells constant TDPLAN.NAME-U-OFF
3 cells constant TDPLAN.BUILT-OFF
4 cells constant TDPLAN.FAM-OFF
5 cells constant TDPLAN.VID-OFF
\ The builder kinds TDPLAN.BUILT holds.
1 constant TDPLAN-TAG
2 constant TDPLAN-EQ
3 constant TDPLAN-HASH
4 constant TDPLAN-CTOR
5 constant TDPLAN-MAKE
6 constant TDPLAN-UNMAKE
7 constant TDPLAN-FROM-TAG
8 constant TDPLAN-VARIANT-NAME
create TDPLAN-BOOT TDPLAN-CAP-INIT allot
create TDPLAN-ENTRY-BOOT TDPLAN-ENTRY-CAP-INIT TDPLAN-REC * allot
PERSISTED-TABLE-BASE TDPLAN-P       TDPLAN-BOOT TDPLAN-P !
PERSISTED-TABLE-BASE TDPLAN-ENTRY-P   TDPLAN-ENTRY-BOOT TDPLAN-ENTRY-P !
variable TDPLAN-CAP         TDPLAN-CAP-INIT TDPLAN-CAP !
variable TDPLAN-ENTRY-CAP     TDPLAN-ENTRY-CAP-INIT TDPLAN-ENTRY-CAP !
variable TDPLAN-U
variable TDPLAN-N

variable TDPLAN-SYM-HI        \ the largest symbol an entry of this plan holds

: TDPLAN-BYTE-NEED ( n -- n ) TDPLAN-U @ + ;

: TDPLAN-GROW-CAP ( n n -- n ) {: need:n cap:n :}
   cap TDPLAN-BYTE-MAX 2 / <= IF cap 2 * need max EXIT THEN
   need ;

: TDPLAN-ENSURE ( n -- ) {: need:n :}
   need TDPLAN-CAP @ <= IF EXIT THEN
   need TDPLAN-CAP @ TDPLAN-GROW-CAP {: cap:n :}
   TDPLAN-P TDPLAN-CAP @ cap REG-GROW1
   cap TDPLAN-CAP ! ;

: TDPLAN-ENTRIES>BYTES ( n -- n ) TDPLAN-REC * ;

: TDPLAN-NEXT-ENTRY-CAP ( -- n )
   TDPLAN-N @ 1 + {: need:n :}
   TDPLAN-ENTRY-CAP @ TDPLAN-ENTRY-MAX 2 / <= IF
      TDPLAN-ENTRY-CAP @ 2 * need max EXIT
   THEN
   need ;

: TDPLAN-ENTRY-ENSURE ( -- )
   TDPLAN-N @ TDPLAN-ENTRY-CAP @ < IF EXIT THEN
   TDPLAN-NEXT-ENTRY-CAP {: cap:n :}
   TDPLAN-ENTRY-P TDPLAN-ENTRY-CAP @ TDPLAN-ENTRIES>BYTES
      cap TDPLAN-ENTRIES>BYTES REG-GROW1
   cap TDPLAN-ENTRY-CAP ! ;


: TDPLAN-BEGIN ( -- )
   0 TDPLAN-U !
   0 TDPLAN-N !
   0 TDPLAN-SYM-HI ! ;


: TDPLAN-APP ( str -- ) {: s:str :}
   s STR:LEN TDPLAN-BYTE-NEED {: need:n :}
   need TDPLAN-ENSURE
   TDPLAN-U @ {: off:n :}
   s STR:LEN 0 ?do s STR:DATA i + c@ TDPLAN-P @ off + i + c! loop
   need TDPLAN-U ! ;

: TDPLAN-ENTRY ( n -- ^n )
   TDPLAN-REC * TDPLAN-ENTRY-P @ + ;

: TDPLAN.SYM ( ^a -- ^a ) TDPLAN.SYM-OFF + ;
: TDPLAN.NAME-OFF ( ^a -- ^a ) TDPLAN.NAME-OFF-OFF + ;
: TDPLAN.NAME-U ( ^a -- ^a ) TDPLAN.NAME-U-OFF + ;
: TDPLAN.BUILT ( ^a -- ^a ) TDPLAN.BUILT-OFF + ;
: TDPLAN.FAM ( ^a -- ^a ) TDPLAN.FAM-OFF + ;
: TDPLAN.VID ( ^a -- ^a ) TDPLAN.VID-OFF + ;

: TDPLAN-SYM@ ( n -- n )
   TDPLAN-ENTRY TDPLAN.SYM @ ;

\ A symbol above every planned one cannot repeat one, and a freshly interned
\ name always is, so the duplicate walk runs only for a symbol at or below the
\ plan's largest; a plan of fresh names is checked in constant time per entry.
: TDPLAN-SYM+ ( n -- ) {: sym:n :}
   sym TDPLAN-SYM-HI @ <= IF
      0
      BEGIN dup TDPLAN-N @ < WHILE
         dup TDPLAN-SYM@ sym = IF
            TDGEN-BUF TDGEN-U @ >str s" generated declaration name already defined"
               s" rename the family or a variant so no two words this declaration generates share a name"
               E-TDECL-NAME TDECL-THROW
         THEN
         1 +
      REPEAT
      drop
   THEN
   sym TDPLAN-SYM-HI @ max TDPLAN-SYM-HI !
   TDPLAN-ENTRY-ENSURE
   sym TDPLAN-N @ TDPLAN-ENTRY TDPLAN.SYM !
   TDPLAN-N @ 1 + TDPLAN-N ! ;

: TDECL-GEN-WHY ( n -- str ) {: holder:n :}
   holder CHECKER-PACKAGE-PRIVATE = IF
      s" generated declaration already defined in this package's private section" EXIT THEN
   holder CHECKER-PACKAGE-PUBLIC = IF
      s" generated declaration already defined in this package's public section" EXIT THEN
   s" generated declaration already defined" ;

: TDECL-GEN-FREE ( str -- ) {: ns:str :}
   ns CHECKER-CERT-HOLDER {: holder:n :}
   holder CHECKER-PACKAGE-NONE = IF EXIT THEN
   ns holder TDECL-GEN-WHY TDECL-GEN-FIX$ E-TDECL-NAME TDECL-THROW-AT ;

: TDPLAN-NAME+ ( -- n )
   TDGEN-BUF TDGEN-U @ >str {: ns:str :}
   ns TDECL-GEN-FREE
   ns CHECKER-RECORD-SYM dup TDPLAN-SYM+
   TDPLAN-N @ 1 - TDPLAN-ENTRY {: r:^ :}
   TDPLAN-U @ r TDPLAN.NAME-OFF !
   ns STR:LEN r TDPLAN.NAME-U !
   ns TDPLAN-APP ;

: TDPLAN-CTOR-NAME+ ( n -- n ) {: vid:n :}
   TDPLAN-NAME+ dup vid swap SUMV-CTOR-SYM! ;

\ A built entry records its name, family and kind; its kind's builder makes the
\ word at evaluation.
: TDPLAN-BUILT+ ( n n -- ) {: fam:n kind:n :}
   TDPLAN-NAME+ drop
   TDPLAN-N @ 1 - TDPLAN-ENTRY {: r:^ :}
   kind r TDPLAN.BUILT !  fam r TDPLAN.FAM !  0 r TDPLAN.VID ! ;

\ A built entry whose name is variant VID's constructor symbol.
: TDPLAN-CTOR-BUILT+ ( n n n -- ) {: vid:n fam:n kind:n :}
   vid TDPLAN-CTOR-NAME+ drop
   TDPLAN-N @ 1 - TDPLAN-ENTRY {: r:^ :}
   kind r TDPLAN.BUILT !  fam r TDPLAN.FAM !  vid r TDPLAN.VID ! ;

: TDPLAN-SPAN$ ( n n -- str ) {: off:n u:n :}
   TDPLAN-P @ off + u >str ;


: TDPLAN-NAME$ ( n -- str )
   TDPLAN-ENTRY {: r:^ :}
   r TDPLAN.NAME-OFF @ r TDPLAN.NAME-U @ TDPLAN-SPAN$ ;


: TDPLAN-KIND@ ( n -- n ) TDPLAN-ENTRY TDPLAN.BUILT @ ;
: TDPLAN-FAM@ ( n -- n ) TDPLAN-ENTRY TDPLAN.FAM @ ;
: TDPLAN-VID@ ( n -- n ) TDPLAN-ENTRY TDPLAN.VID @ ;

: TDPLAN-PROD? ( n -- bool ) {: kind:n :}
   kind TDPLAN-MAKE =  kind TDPLAN-UNMAKE = or ;

\ Whether entry N's word is a CHILD-RUN child: a product's MAKE or UNMAKE, or a
\ payload-free family's TAG or constructor, whose value is its one tag cell.
: TDPLAN-CHILD? ( n -- bool ) {: entry:n :}
   entry TDPLAN-KIND@ {: kind:n :}
   kind TDPLAN-PROD? IF RES-TRUE EXIT THEN
   kind TDPLAN-TAG =  kind TDPLAN-CTOR = or
   entry TDPLAN-FAM@ TFAM-SLOTS@ 0=  and ;

\ The CHILD-ABI shape of child entry N's word: a TAG is its family's NOMINAL-OUT.
: TDPLAN-SHAPE ( n -- n ) TDPLAN-KIND@ {: kind:n :}
   kind TDPLAN-MAKE = IF CHILD-ABI:MAKE EXIT THEN
   kind TDPLAN-UNMAKE = IF CHILD-ABI:UNMAKE EXIT THEN
   kind TDPLAN-CTOR = IF CHILD-ABI:VARIANT EXIT THEN
   CHILD-ABI:NOMINAL-OUT ;

\ The CHILD-ABI parameter of child entry N's word: a constructor's variant id,
\ any other's family.
: TDPLAN-PARAM ( n -- n ) {: entry:n :}
   entry TDPLAN-KIND@ TDPLAN-CTOR = IF entry TDPLAN-VID@ EXIT THEN
   entry TDPLAN-FAM@ ;

\ Registers child entry N's effect, as CHILD-RUN would.
: TDPLAN-CHILD-REG ( n -- ) {: entry:n :}
   entry TDPLAN-SHAPE {: shape:n :}
   shape entry TDPLAN-PARAM TFAM-CHILD-ROWS {: din:n dout:n val:n :}
   entry TDPLAN-NAME$ din dout  shape CHILD-ABI:VARIANT =  CHECKER-CHILD-ROWS
   drop ;

: TDPLAN-PREFLIGHT-NAMES ( -- )
   TDPLAN-N @ 0 ?do i TDPLAN-NAME$ TDECL-NAME-PREFLIGHT-XT loop ;

\ FAM's value type; derive requires arity 0.
: TDECL-SELF-NODE ( n -- n ) {: fam:n :}
   fam 0 0 SCHEMA-APP ;

\ TAG>'s effect, ( n -- fam ).
: TDECL-FROM-TAG-EFFECT ( n -- n ) {: fam:n :}
   EMPTY-EFFECT  CC-N SCHEMA-CON EFFECT-IN
   fam TDECL-SELF-NODE EFFECT-OUT ;

\ The effect a derived word of KIND over FAM takes.
: TDECL-KIND-EFFECT ( n n -- n ) {: fam:n kind:n :}
   kind TDPLAN-FROM-TAG = IF fam TDECL-FROM-TAG-EFFECT EXIT THEN
   fam TDECL-SELF-NODE  EMPTY-EFFECT over EFFECT-IN
   kind TDPLAN-EQ = IF
      over EFFECT-IN  CC-BOOL SCHEMA-CON EFFECT-OUT
   ELSE kind TDPLAN-VARIANT-NAME = IF STR-FAM TDECL-SELF-NODE
   ELSE CC-N SCHEMA-CON THEN EFFECT-OUT THEN
   nip ;

\ FAM applied to its own parameters, fam<p0,..>.
: TDECL-FAM-NODE ( n -- n ) {: fam:n :}
   SCHEMA-ROOT-N@ {: start:n :}
   fam TFAM-ARITY@ {: ar:n :}
   ar 0 ?do i SCHEMA-PARAM SCHEMA-ROOT+ drop loop
   fam start ar SCHEMA-APP ;

\ Variant VID's constructor: its payload in declaration order to FAM's value.
: TDECL-CTOR-EFFECT ( n n -- n ) {: fam:n vid:n :}
   EMPTY-EFFECT
   vid SUMV-PAY-N 0 ?do
      vid i SUMV-PAY-ROOT SCHEMA-ROOT@ EFFECT-IN
   loop
   fam TDECL-FAM-NODE EFFECT-OUT ;

\ The effect built entry ENTRY's word takes, a transient node.
: TDECL-DRV-EFFECT ( n -- n ) {: entry:n :}
   entry TDPLAN-FAM@  entry TDPLAN-KIND@ {: fam:n kind:n :}
   TRANSIENT-ON
   [: kind TDPLAN-CTOR = IF fam entry TDPLAN-VID@ TDECL-CTOR-EFFECT
      ELSE fam kind TDECL-KIND-EFFECT THEN ;]
   [: TRANSIENT-OFF ;] finally ;

\ Registers entry N's effect, the one its kind gives.
: TDPLAN-ENTRY-REG ( n -- ) {: entry:n :}
   entry TDPLAN-CHILD? IF entry TDPLAN-CHILD-REG EXIT THEN
   entry TDPLAN-NAME$  entry TDECL-DRV-EFFECT EFFECT-ROWS 2drop
   entry TDPLAN-SYM@ SUMV-FROM-CTOR-SYM nip  CHECKER-CHILD-ROWS drop ;

: TDPLAN-ALL-ENTRIES ( -- )
   TDPLAN-N @ 0 ?do i TDPLAN-ENTRY-REG loop ;

\ Children lead every plan (TDECL-PROD-PLAN, TDECL-GEN-PLAN) and CHILD checks a
\ child's rows as it makes it, before any other entry is made: the preflight
\ registers the other entries alone.
: TDPLAN-BUILT-ENTRIES ( -- )
   TDPLAN-N @ 0 ?do i TDPLAN-CHILD? 0= IF i TDPLAN-ENTRY-REG THEN loop ;

\ A generated definition takes no declaration location: its rows are registered
\ with the declaring registrar's latch paused (NAV-PAUSE).
: TDPLAN-PREFLIGHT-DEFINITIONS ( [ -- ] -- ) {: entries :}
   NAV-PAUSE {: on:n new:n :}
   entries catch {: rc:n :}
   on new NAV-RESUME
   rc 0 <> IF rc throw THEN ;

: TDPLAN-PREFLIGHT-CHECKER ( -- )
   CHECKER-CANDIDATE-SCOPE-START
   [: [: TDPLAN-BUILT-ENTRIES ;] TDPLAN-PREFLIGHT-DEFINITIONS ;] catch {: rc:n :}
   CHECKER-CANDIDATE-SCOPE-DONE
   rc 0 <> IF rc throw THEN ;

: TDPLAN-PREFLIGHT ( -- )
   TDPLAN-PREFLIGHT-NAMES
   TDPLAN-N @ 0= IF s" sumtype: empty generated declaration plan" EXIT-STATUS:INTERNAL die THEN
   0 TDPLAN-NAME$ TDPLAN-N @ TDECL-CAPACITY-PREFLIGHT-XT
   TDPLAN-PREFLIGHT-CHECKER ;

: TDGEN-CLEAR ( -- ) 0 TDGEN-U ! ;
: TDGEN-C, ( u8 -- )
   TDGEN-P TDGEN-CAP  TDGEN-U @ CELL / 1 +  1 ARENA-ENTRIES-ENSURE
   TDGEN-BUF TDGEN-U @ + c!
   TDGEN-U @ 1 + TDGEN-U ! ;
: TDGEN-APP ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ TDGEN-C, loop ;
: TDGEN-UPPER ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ TF-UPPER-C TDGEN-C, loop ;

\ --- derived typed equality. `DERIVE eq` builds checked words into the family's
\ constructor package from items, their engine words found where this file is
\ compiled: no pending window, no engine lowering, so equality is semantic and
\ layout-policy agnostic. Derived eq consumes both operands.
\  - TAG ( fam -- n ): declaration-order tag, which any checked MATCH already
\    observes. Enums and sums only; a payload-free family's is a cast, since
\    its stack cell is the tag.
\  - EQ ( fam fam -- bool ): payload-free families compare tags; payload sums
\    compare diagonally (outer MATCH binds one value's payloads to locals,
\    inner MATCH the other's; the same-variant arm compares with `=`,
\    integer widening at the bind making every CT-INT payload an n; cross arms
\    drop and answer false); products UNMAKE both values, bind fields top-down
\    and compare field-wise. A family-typed slot binds as its family and
\    compares through that family's EQ.
\ A derived word is spelled as a constructor: "PKG-FAMILY:TAIL" for a public
\ family, "B-FAMILY:TAIL" for one in part A:B, "FAMILY-TAIL" for a private or
\ OPAQUE one, which stamps no constructor package (TDECL-CTOR-PUBLISH exits
\ early), so SUMV-CTOR-PKG$ would name nothing. A private or OPAQUE family's
\ words bind in the declaring package, so only a declaration in that package
\ derives through them (TDECL-DERIVE-WHY).
: TDGEN-DRV-REF ( n str -- ) {: fam:n ts:str :}
   fam TFAM-GEN-PUBLIC? 0= IF
      fam TFAM-NAME$ ts TF-CTOR-PRIV$ TDGEN-APP EXIT THEN
   fam TFAM-VAR-START@ SUMV-CTOR-PKG$ ts HOLDER-WORD$ TDGEN-APP ;
: TDGEN-DRV-NAME ( n str -- ) {: fam:n ts:str :}   \ the name alone
   TDGEN-CLEAR  fam ts TDGEN-DRV-REF ;
: TDGEN-KW ( str -- ) 0 ITEM-ABI:KEYWORD ITEM-RUN ;
: TDGEN-OF ( str -- )                \ a variant's `of`
   0 ITEM-ABI:OPERAND ITEM-RUN  s" of" TDGEN-KW ;
\ The index the next local takes: the definition's locals before it.
: TDGEN-LOCALS ( -- n ) data-base BODY-ITEMS:LOCALS-CELL + @ ;
: TDGEN-LOCAL ( n -- ) {: node:n :}      \ a local of type node NODE
   s" DERIVE" node ITEM-ABI:LOCAL ITEM-RUN ;
: TDGEN-LOCAL@ ( n -- ) {: ix:n :}
   s" DERIVE" ix ITEM-ABI:LOCAL-REF ITEM-RUN ;
: TDGEN-SELF-NODE ( n -- n ) {: fam:n :}  \ TDECL-SELF-NODE, transient
   TRANSIENT-ON
   [: fam TDECL-SELF-NODE ;] [: TRANSIENT-OFF ;] finally ;
: TDGEN-MATCH-OPEN ( n -- ) {: fam:n :}
   s" match" TDGEN-KW
   fam TFAM-NAME$  fam TDGEN-SELF-NODE  ITEM-ABI:TYPE ITEM-RUN ;
\ A top-level public family's derived TAIL by its exact name, which no part
\ named as its constructor package captures; a part's or a private or OPAQUE
\ family's where it binds, the part's `B-F` to the part of A.
: TDGEN-DRV-CALL ( n str -- ) {: fam:n ts:str :}
   TDGEN-CLEAR  fam ts TDGEN-DRV-REF
   fam TFAM-VAR-START@ SUMV-CTOR-PKG$ CHECKER-COLON-SCAN drop 0= {: top:bool :}
   fam TFAM-GEN-PUBLIC? top and IF ITEM-ABI:CALL-EXACT ELSE ITEM-ABI:CALL THEN {: op:n :}
   TDGEN-BUF TDGEN-U @ >str 0 op ITEM-RUN ;
: TDGEN-DROPS ( n -- ) {: k:n :}          \ drop x k
   k 0 ?do postpone drop loop ;
\ A slot's local type: a family slot's node, else `n`, which an integer
\ payload widens to at the bind.
: TDGEN-SLOT-TYPE ( n -- n ) {: node:n :}
   node SCHEMA-APP? IF node EXIT THEN
   TRANSIENT-ON
   [: CC-N SCHEMA-CON ;] [: TRANSIENT-OFF ;] finally ;
: TDGEN-BINDS ( n -- n ) {: vid:n :}   \ "{: .. :}" over vid's payload slots; the first's index
   TDGEN-LOCALS {: base:n :}
   vid SUMV-PAY-N {: m:n :}
   m 0= IF base EXIT THEN
   s" {:" TDGEN-KW
   m 0 ?do vid i SUMV-PAY-ROOT SCHEMA-ROOT@ TDGEN-SLOT-TYPE TDGEN-LOCAL loop
   s" :}" TDGEN-KW
   base ;
\ Reads slot I's local, BASE the index of the first its binds declared: a sum
\ binds its slots in order, TDGEN-UNBIND a product's fields top-down.
: TDGEN-SLOT@ ( n n n n -- ) {: fam:n vid:n base:n i:n :}
   fam TFAM-PRODUCT? IF base vid SUMV-PAY-N 1 - i - + ELSE base i + THEN
   TDGEN-LOCAL@ ;
: TDGEN-CMP1 ( n n n n n -- ) {: fam:n vid:n pb:n qb:n i:n :}   \ p q, then = or FAM:EQ
   fam vid pb i TDGEN-SLOT@  fam vid qb i TDGEN-SLOT@
   vid i SUMV-PAY-ROOT SCHEMA-ROOT@ {: node:n :}
   node SCHEMA-APP? IF node SCHEMA-A@ s" eq" TDGEN-DRV-CALL EXIT THEN
   postpone = ;
: TDGEN-CMP ( n n n n -- ) {: fam:n vid:n pb:n qb:n :}  \ p0 q0 = p1 q1 = and .. (m=0 -> true)
   vid SUMV-PAY-N {: m:n :}
   m 0= IF 0 literal postpone 0= EXIT THEN
   m 0 ?do
      fam vid pb qb i TDGEN-CMP1
      i 0 > IF postpone and THEN
   loop ;
\ match fam v of <drops> <ARM v> endof .. ;match, ARM laying the arm's answer.
: TDGEN-MATCH-BODY ( n [ n -- ] -- ) {: fam:n arm :}
   fam TDGEN-MATCH-OPEN
   fam TFAM-VAR-START@ {: vstart:n :}
   vstart fam TFAM-VAR-COUNT@ + vstart ?do
      i SUMV-NAME$ TDGEN-OF
      i SUMV-PAY-N TDGEN-DROPS
      i arm execute
      s" endof" TDGEN-KW
   loop
   s" ;match" TDGEN-KW ;
\ TAG>: case <tag> of FAM:V endof .. E-ENUM-TAG throw endcase. Each arm calls
\ its variant's constructor, never a cast, so it holds under every layout policy.
: TDGEN-FROM-TAG-BODY ( n -- ) {: fam:n :}
   s" case" TDGEN-KW
   fam TFAM-VAR-START@ {: vstart:n :}
   vstart fam TFAM-VAR-COUNT@ + vstart ?do
      i SUMV-TAG@ literal  s" of" TDGEN-KW
      fam i SUMV-NAME$ TDGEN-DRV-CALL
      s" endof" TDGEN-KW
   loop
   E-ENUM-TAG literal  postpone throw
   s" endcase" TDGEN-KW ;
\ One inner arm: the diagonal compares with the outer arm's locals from QB,
\ any other variant drops and answers false.
: TDGEN-EQ-ARM ( n n n n -- ) {: fam:n vout:n vin:n qb:n :}
   vin SUMV-NAME$ TDGEN-OF
   vin vout = IF
      vin TDGEN-BINDS {: pb:n :}
      fam vin pb qb TDGEN-CMP
   ELSE
      vin SUMV-PAY-N TDGEN-DROPS
      1 literal postpone 0=
   THEN
   s" endof" TDGEN-KW ;
: TDGEN-EQ-OUT ( n n n n -- ) {: fam:n vstart:n k:n vout:n :}   \ vout's outer arm
   vout SUMV-NAME$ TDGEN-OF
   vout TDGEN-BINDS {: qb:n :}
   fam TDGEN-MATCH-OPEN
   vstart k + vstart ?do fam vout i qb TDGEN-EQ-ARM loop
   s" ;match" TDGEN-KW  s" endof" TDGEN-KW ;
: TDGEN-EQ-DIAG ( n -- ) {: fam:n :}   \ diagonal double-match body for payload sums
   fam TDGEN-MATCH-OPEN
   fam TFAM-VAR-START@ {: vstart:n :}
   fam TFAM-VAR-COUNT@ {: k:n :}
   vstart k + vstart ?do fam vstart k i TDGEN-EQ-OUT loop
   s" ;match" TDGEN-KW ;
: TDGEN-UNBIND1 ( n n n -- ) {: fam:n mk:n k:n :}   \ field k's bind
   s" {:" TDGEN-KW
   mk k SUMV-PAY-ROOT SCHEMA-ROOT@ TDGEN-SLOT-TYPE TDGEN-LOCAL
   s" :}" TDGEN-KW ;
: TDGEN-UNBIND ( n -- n ) {: fam:n :}   \ PKG:UNMAKE + top-down field binds; the first's index
   fam s" unmake" TDGEN-DRV-CALL
   TDGEN-LOCALS {: base:n :}
   fam TFAM-VAR-START@ {: mk:n :}
   mk SUMV-PAY-N {: m:n :}
   m 0 ?do fam mk m 1 - i - TDGEN-UNBIND1 loop
   base ;
: TDGEN-EQ-PROD ( n -- ) {: fam:n :}   \ UNMAKE both values, field-wise compare
   fam TDGEN-UNBIND {: qb:n :}
   fam TDGEN-UNBIND {: pb:n :}
   fam fam TFAM-VAR-START@ pb qb TDGEN-CMP ;
: TDGEN-EQ-TAGS ( n -- ) {: fam:n :}      \ payload-free family: tag equality (O(V))
   fam s" tag" TDGEN-DRV-CALL  postpone swap
   fam s" tag" TDGEN-DRV-CALL  postpone = ;

\ Derived hash: FNV-1a over whole cells, h = BASIS, then per cell
\ h = (h xor v) * PRIME. Sums and enums fold the tag, then each bound payload
\ scalar; products fold the fields. A family-typed slot folds its family's
\ HASH, so equal values always hash equal. Hash values are an in-memory
\ contract only: never persist them across engine versions.
: TDGEN-HMIX ( -- )                       \ xor PRIME *
   postpone xor  FNV:PRIME literal  postpone * ;
: TDGEN-HASH-FOLD1 ( n n n n -- ) {: fam:n vid:n base:n i:n :}   \ slot i [FAM:HASH] mix
   fam vid base i TDGEN-SLOT@
   vid i SUMV-PAY-ROOT SCHEMA-ROOT@ {: node:n :}
   node SCHEMA-APP? IF node SCHEMA-A@ s" hash" TDGEN-DRV-CALL THEN
   TDGEN-HMIX ;
: TDGEN-HASH-FOLDS ( n n n -- ) {: fam:n vid:n base:n :}   \ fold every slot's local
   vid SUMV-PAY-N 0 ?do fam vid base i TDGEN-HASH-FOLD1 loop ;
: TDGEN-HASH-ARM ( n n -- ) {: fam:n vid:n :}   \ bind payloads, fold tag then payloads
   vid TDGEN-BINDS {: base:n :}
   FNV:BASIS literal
   vid SUMV-TAG@ literal  TDGEN-HMIX
   fam vid base TDGEN-HASH-FOLDS ;
: TDGEN-HASH-BODY ( n -- ) {: fam:n :}   \ payload sum: MATCH ladder of per-arm folds
   fam TDGEN-MATCH-OPEN
   fam TFAM-VAR-START@ {: vstart:n :}
   vstart fam TFAM-VAR-COUNT@ + vstart ?do
      i SUMV-NAME$ TDGEN-OF
      fam i TDGEN-HASH-ARM
      s" endof" TDGEN-KW
   loop
   s" ;match" TDGEN-KW ;
\ A payload-free family folds its TAG alone, as TDGEN-EQ-TAGS compares it: the
\ value each arm of TDGEN-HASH-BODY would fold, without a ladder of V arms.
: TDGEN-HASH-TAG ( n -- ) {: fam:n :}
   fam s" tag" TDGEN-DRV-CALL
   FNV:BASIS literal  TDGEN-HMIX ;
: TDGEN-HASH-PROD ( n -- ) {: fam:n :}   \ product: UNMAKE, fold fields (no tag)
   fam TDGEN-UNBIND {: base:n :}
   FNV:BASIS literal
   fam fam TFAM-VAR-START@ base TDGEN-HASH-FOLDS ;
: TDECL-TAG-WORD ( n -- ) {: fam:n :}
   fam s" tag" TDGEN-DRV-NAME
   fam TDPLAN-TAG TDPLAN-BUILT+ ;
: TDECL-EQ-WORD ( n -- ) {: fam:n :}
   fam s" eq" TDGEN-DRV-NAME
   fam TDPLAN-EQ TDPLAN-BUILT+ ;
: TDECL-HASH-WORD ( n -- ) {: fam:n :}
   fam s" hash" TDGEN-DRV-NAME
   fam TDPLAN-HASH TDPLAN-BUILT+ ;
: TDECL-FROM-TAG-WORD ( n -- ) {: fam:n :}
   fam s" tag>" TDGEN-DRV-NAME
   fam TDPLAN-FROM-TAG TDPLAN-BUILT+ ;
: TDECL-NAME-WORD ( n -- ) {: fam:n :}
   fam s" name$" TDGEN-DRV-NAME
   fam TDPLAN-VARIANT-NAME TDPLAN-BUILT+ ;
: TDECL-DRV-WORDS ( n -- ) {: fam:n :}
   fam TFAM-DERIVE-ANY? 0= IF EXIT THEN
   fam TFAM-PRODUCT? 0= IF fam TDECL-TAG-WORD THEN   \ discriminant rides any derive
   fam TFAM-DERIVE-EQ? IF fam TDECL-EQ-WORD THEN
   fam TFAM-DERIVE-HASH? IF fam TDECL-HASH-WORD THEN
   fam TFAM-DERIVE-TAG? IF fam TDECL-FROM-TAG-WORD THEN
   fam TFAM-DERIVE-NAME? IF fam TDECL-NAME-WORD THEN ;

: TDECL-BUILT-OPEN ( n -- ) {: entry:n :}
   entry TDPLAN-NAME$  entry TDECL-DRV-EFFECT
   DEFINE-RUN ;
: TDECL-BUILT-END ( -- ) postpone ; ;
: TDECL-TAG-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDECL-BUILT-OPEN
   fam [: SUMV-TAG@ literal ;] TDGEN-MATCH-BODY
   TDECL-BUILT-END ;
: TDECL-EQ-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDECL-BUILT-OPEN
   fam TFAM-PRODUCT? IF fam TDGEN-EQ-PROD ELSE
   fam TFAM-SLOTS@ 0= IF fam TDGEN-EQ-TAGS ELSE fam TDGEN-EQ-DIAG THEN THEN
   TDECL-BUILT-END ;
: TDECL-HASH-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDECL-BUILT-OPEN
   fam TFAM-PRODUCT? IF fam TDGEN-HASH-PROD ELSE
   fam TFAM-SLOTS@ 0= IF fam TDGEN-HASH-TAG ELSE fam TDGEN-HASH-BODY THEN THEN
   TDECL-BUILT-END ;
: TDECL-FROM-TAG-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDECL-BUILT-OPEN
   fam TDGEN-FROM-TAG-BODY
   TDECL-BUILT-END ;
\ Each arm answers the variant's name as the declaration spells it.
: TDECL-NAME-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDECL-BUILT-OPEN
   fam [: SUMV-NAME$ 0 ITEM-ABI:STRING ITEM-RUN ;] TDGEN-MATCH-BODY
   TDECL-BUILT-END ;
: TDECL-CTOR-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDECL-BUILT-OPEN
   s" construct" TDGEN-KW
   fam TFAM-NAME$  fam TDGEN-SELF-NODE  ITEM-ABI:TYPE ITEM-RUN
   entry TDPLAN-VID@ SUMV-NAME$ 0 ITEM-ABI:OPERAND ITEM-RUN
   TDECL-BUILT-END ;
: TDECL-DRV-BUILD ( n n -- ) {: fam:n entry:n :}
   entry TDPLAN-CHILD? IF
      entry TDPLAN-NAME$  entry TDPLAN-SHAPE  entry TDPLAN-PARAM  TDECL-CHILD EXIT
   THEN
   entry TDPLAN-KIND@ {: kind:n :}
   kind TDPLAN-CTOR = IF fam entry TDECL-CTOR-BUILD EXIT THEN
   kind TDPLAN-TAG = IF fam entry TDECL-TAG-BUILD EXIT THEN
   kind TDPLAN-EQ = IF fam entry TDECL-EQ-BUILD EXIT THEN
   kind TDPLAN-HASH = IF fam entry TDECL-HASH-BUILD EXIT THEN
   kind TDPLAN-FROM-TAG = IF fam entry TDECL-FROM-TAG-BUILD EXIT THEN
   kind TDPLAN-VARIANT-NAME = IF fam entry TDECL-NAME-BUILD EXIT THEN
   s" sumtype: no builder for this plan entry" EXIT-STATUS:INTERNAL die ;

: TDECL-GEN-EVAL ( n -- ) {: fam:n :}
   TDPLAN-PREFLIGHT
   TDPLAN-N @ 0 ?do fam i TDECL-DRV-BUILD loop ;

\ Plans variant VID's entry of KIND under its constructor symbol: a product's
\ MAKE and UNMAKE, or a constructor for each variant of a sum or ENUM.
: TDECL-VARIANT-ENTRY ( n n n -- ) {: fam:n vid:n kind:n :}
   fam vid SUMV-NAME$ TDGEN-DRV-NAME
   vid fam kind TDPLAN-CTOR-BUILT+ ;

\ Variant VID's constructor entry.
: TDECL-CTOR-ENTRY ( n n -- ) {: fam:n vid:n :}
   fam vid TDPLAN-CTOR TDECL-VARIANT-ENTRY ;

: TDECL-PROD-PLAN ( n -- ) {: fam:n :}   \ make (entry 0) + unmake (entry 1)
   fam TFAM-VAR-START@ {: vstart:n :}
   TDPLAN-BEGIN
   fam vstart TDPLAN-MAKE TDECL-VARIANT-ENTRY
   fam vstart 1 + TDPLAN-UNMAKE TDECL-VARIANT-ENTRY
   fam TDECL-DRV-WORDS ;

EXPORT CHECKER-RESOLVE:PRIVATE-SECTION

\ A live declaration's switch runs the section keyword; a replay, whose
\ pre-pass opens the package in the checker alone, switches the checker only.
: TDECL-GEN-PRIVATE ( bool -- ) {: replay:bool :}
   replay IF CHECKER-PRIVATE EXIT THEN
   PRIVATE-SECTION ;

EXPORT CHECKER-RESOLVE:GLOBAL-SECTION
EXPORT CHECKER-RESOLVE:PUBLIC-SECTION

: TDECL-GEN-RESTORE ( n bool -- ) {: mode:n replay:bool :}
   mode CHECKER-PACKAGE-PRIVATE = IF replay TDECL-GEN-PRIVATE EXIT THEN
   mode CHECKER-PACKAGE-GLOBAL = IF
      replay IF CHECKER-GLOBAL EXIT THEN
      GLOBAL-SECTION EXIT
   THEN
   replay IF CHECKER-PUBLIC EXIT THEN
   PUBLIC-SECTION ;

\ Q plans, preflights and builds (or replays) a family's generated words. A
\ private or OPAQUE family's words (not TFAM-GEN-PUBLIC?) go into the declaring
\ package's private wordlist, so Q runs between a switch to private and a
\ restore of the section the declaration runs in, on either exit. Everything
\ that interns a name runs inside the switch. Q takes and returns the family,
\ which each caller's generator takes; catch takes only a
\ stack-preserving quotation.
: TDECL-GEN-PLACED ( n bool [ n -- n ] -- ) {: fam:n replay:bool q :}
   fam TFAM-GEN-PUBLIC? IF fam q execute drop EXIT THEN
   CHECKER-AUTH-PACKAGE-MODE@ {: mode:n :}
   replay TDECL-GEN-PRIVATE
   fam q catch {: rc:n :}
   mode replay TDECL-GEN-RESTORE
   rc 0 <> IF rc throw THEN
   drop ;

: TDECL-PROD-WORDS-BODY ( n -- ) {: fam:n :}
   fam RES-FALSE [: dup TDECL-PROD-PLAN dup TDECL-GEN-EVAL ;] TDECL-GEN-PLACED ;

\ The ( fam -- ) product generator structure-make.f calls: it declares its
\ variant records through SUMV-ADD before generating, so the committed view is its
\ own view.

: TDECL-PROD-WORDS ( n -- ) {: fam:n :}
   fam TDECL-PROD-WORDS-BODY ;

\ --- generated ADDRESS accessors (`DERIVE addr`).
\ One child word per field plus AT / BYTES / CELLS, in the family's own
\ spelling, each made by the engine's CHILD-RUN from its CHILD-ABI shape and
\ parameter: no text, so no word of the declaring package can capture one. A
\ field's parameter is its committed field id, a BUFFER field's child a SPAN
\ and any other's a FIELD; AT's parameter is the family id; BYTES and
\ CELLS are the family's storage size, and a family whose width reads a
\ parameter has neither, since its storage is the instance's. Generation runs at commit: a field id is
\ an authority only once TYPE-FIELD has committed the record, which the runner's
\ commit order (DECL-EVENT before the address surface) guarantees.

: TDECL-ADDR-NAME ( n str -- str ) {: fam:n ts:str :}
   TDGEN-CLEAR  fam ts TDGEN-DRV-REF  TDGEN-BUF TDGEN-U @ >str ;

\ Whether FAM's width is one number: it reads none of the family's parameters.
: TDECL-ADDR-SIZED? ( n -- bool ) {: fam:n :}
   fam TFAM-ARITY@ 0 ?do
      fam i TFAM-WIDTH-SLOT-XT IF RES-FALSE unloop EXIT THEN
   loop RES-TRUE ;

\ Runs XT on each child of FAM, with its name, shape and parameter.
: TDECL-ADDR-EACH ( n [ str n n -- ] -- ) {: fam:n xt :}
   fam TFAM-FLD-START@ {: fs:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      fam  fs i + PF-NAME$  TDECL-ADDR-NAME
      fs i + PF-FLAGS@ PF-FLAG-BUFFER = IF CHILD-ABI:SPAN ELSE CHILD-ABI:FIELD THEN
      fs i +  xt execute
   loop
   fam s" at" TDECL-ADDR-NAME  CHILD-ABI:INDEX fam  xt execute
   fam TDECL-ADDR-SIZED? 0= IF EXIT THEN
   fam s" bytes" TDECL-ADDR-NAME
   CHILD-ABI:VALUE  fam TFAM-BYTES@  xt execute
   fam s" cells" TDECL-ADDR-NAME
   CHILD-ABI:VALUE  fam TFAM-BYTES@ CELL /  xt execute ;

\ Asked of every child before any is made.
: TDECL-ADDR-FREE ( str n n -- ) {: ns:str shape:n param:n :}
   ns TDECL-GEN-FREE
   ns TDECL-NAME-PREFLIGHT-XT ;

: TDECL-ADDR-MAKE ( str n n -- ) {: ns:str shape:n param:n :}
   ns shape param TDECL-CHILD ;

\ Replay makes no word: it registers each child's effect, as CHILD-RUN would.
: TDECL-ADDR-REG ( str n n -- ) {: ns:str shape:n param:n :}
   shape param TFAM-CHILD-ROWS {: din:n dout:n val:n :}
   ns din dout RES-FALSE CHECKER-CHILD-ROWS drop
   shape param  CHECKER-REC-SYM @  MEMBER-SYM! ;

: TDECL-ADDR-ROOM ( n -- ) {: fam:n :}
   fam s" at" TDECL-ADDR-NAME
   fam TFAM-FLD-COUNT@ 1 +  fam TDECL-ADDR-SIZED? IF 2 + THEN
   TDECL-CAPACITY-PREFLIGHT-XT ;

: TDECL-ADDR-LIVE ( n -- n )
   dup [: TDECL-ADDR-FREE ;] TDECL-ADDR-EACH
   dup TDECL-ADDR-ROOM
   dup [: TDECL-ADDR-MAKE ;] TDECL-ADDR-EACH ;

: TDECL-ADDR-REPLAY-REG ( n -- n )
   dup [: TDECL-ADDR-FREE ;] TDECL-ADDR-EACH
   dup [: TDECL-ADDR-REG ;] TDECL-ADDR-EACH ;

: TDECL-ADDR-WORDS ( n -- )
   RES-FALSE [: TDECL-ADDR-LIVE ;] TDECL-GEN-PLACED ;

\ Replay (verify-source.f's declaration pre-pass) registers the checked
\ effects of a generated set without emitting code, so a file that uses its
\ own record accessors resolves on the pre-scan.
: TDECL-ADDR-REPLAY ( n -- )
   RES-TRUE [: TDECL-ADDR-REPLAY-REG ;] TDECL-GEN-PLACED ;

: TDECL-CONVERTER-IN$ ( str -- str ) {: ns:str :}
   TDGEN-CLEAR  [char] > TDGEN-C,  ns TDGEN-APP
   TDGEN-BUF TDGEN-U @ >str ;

: TDECL-CONVERTER-OUT$ ( str str -- str ) {: ns:str bs:str :}
   TDGEN-CLEAR  ns TDGEN-APP  [char] > TDGEN-C,  bs TDGEN-UPPER
   TDGEN-BUF TDGEN-U @ >str ;

\ Asked in the declaration's transaction: a taken name leaves no family.
: TDECL-CONVERTERS-FREE ( str str -- ) {: ns:str bs:str :}
   ns TDECL-CONVERTER-IN$ TDECL-GEN-FREE
   ns bs TDECL-CONVERTER-OUT$ TDECL-GEN-FREE ;

\ FAM is -1, and has no converters, when a multi-error load rejected it.
: TDECL-CONVERTERS ( str str n -- )
   {: ns:str bs:str fam:n :}
   fam 0 < IF EXIT THEN
   ns TDECL-CONVERTER-IN$  CHILD-ABI:NOMINAL-IN fam  TDECL-CHILD
   ns bs TDECL-CONVERTER-OUT$  CHILD-ABI:NOMINAL-OUT fam  TDECL-CHILD ;

: CHECKER-DEFFAMILY-BODY ( -- )
   s" write a name after `NEWTYPE`, as in `NEWTYPE meters`" TDECL-HEADER! {: ar:n :}
   TDN-A @ TDN-U @ >str TDECL-REQUIRE-FAMILY-NAME
   ar TK-CELL TDECL-FAMILY {: fam:n :}
   TDK-A @ TDK-U @ >str s" deftype" STR:= IF
      TDS-A @ TDS-U @ >str s" n" TDECL-CONVERTERS-FREE
   THEN
   fam TDECL-FAM-REG ! ;

\ The family header, the name as written or the keyword when there is none, and
\ the kind: "newtype", or "deftype", which also asks for its converters' names.
: TDECL-DEFFAMILY ( str str str -- )
   {: ns:str ts:str ks:str :}
   ks ns s" " TDECL-CTX!
   ts TDECL-PLACE!
   [: CHECKER-DEFFAMILY-BODY ;] TDECL-RUN ;

\ Declares DEFTYPE's family, tail TA TU named by surface NA NU, and makes its
\ converters, >NAME then NAME>N.
: TDECL-DEFTYPE ( str str -- )
   {: ns:str ts:str :}
   ts ns s" deftype" TDECL-DEFFAMILY
   ns s" n" TDECL-FAM-REG @ TDECL-CONVERTERS ;

\ Registers converter NA NU's effect, of SHAPE, over the last declared family.
: TDECL-NOMINAL-REPLAY ( str n -- ) {: ns:str shape:n :}
   ns shape TDECL-FAM-REG @ TDECL-ADDR-REG ;

\ --- initialized-field accessors (`DERIVE init`).
\ A getter FIELD@ and a setter FIELD! per field, in the family's own spelling,
\ each made by the engine's CHILD-RUN from its CHILD-ABI shape and committed
\ field id: no text, so no word of the declaring package can capture one.

: TDINIT-TERM ( n -- n ) TFAM-FRESH-TERM ;

: TDINIT-CANON-WHY ( -- str str )
   s" derive init requires a canonical fixed-cell record"
   s" drop `init` from `DERIVE`, or give every field a fixed cell width" ;

\ The reason and fix that name fam's first field narrower than whole cells, if
\ it has one.
: TDINIT-WHY ( n -- str str ) {: fam:n :}
   fam INIT-NARROW-FIELD? 0= IF drop TDINIT-CANON-WHY EXIT THEN {: fid:n :}
   LABEL-START
   s" derive init requires every field to fill whole cells, and field `" LABEL+
   fid PF-NAME$ LABEL+
   s" ` is `" LABEL+
   fam TDINIT-TERM fid TFAM-FIELD-TERM TYPE-TEXT LABEL+
   s" `, " LABEL+
   fid PF-BYTES@ REJECTION:DIGITS LABEL+
   fid PF-BYTES@ 1 = IF s"  byte" ELSE s"  bytes" THEN LABEL+
   LABEL$
   s" give that field a cell-wide type, or drop `init` from `DERIVE`" ;

\ Names the family by its committed record: TDN is the SUMTYPE front end's, which
\ a STRUCTURE never sets.
: TDINIT-THROW ( n str str -- ) {: fam:n ws:str fs:str :}
   fam TFAM-NAME$ ws fs E-TDECL-DERIVE TDECL-THROW ;
: TDINIT-REJECT ( n -- ) TDINIT-CANON-WHY TDINIT-THROW ;

\ INIT-RECORD? proves the whole fixed canonical layout; INIT-FIELD? then proves
\ every id and field extent against that same instantiation. These queries read
\ committed records, so this runs only after PF-COMMIT.
: TDINIT-REQUIRE ( n -- ) {: fam:n :}
   fam TFAM-DERIVE-INIT? 0= fam TFAM-PRODUCT? 0= or IF fam TDINIT-REJECT THEN
   fam TFAM-ARITY@ TFAM-DECL-PARAM-COUNT 4 - > IF fam TDINIT-REJECT THEN
   fam TDINIT-TERM {: term:n :}
   term INIT-RECORD? 0= IF 2drop drop fam dup TDINIT-WHY TDINIT-THROW THEN
   2drop drop
   fam TFAM-FLD-COUNT@ 0 ?do
      fam TFAM-FLD-START@ i + term INIT-FIELD? 0= IF
         2drop 2drop unloop fam TDINIT-REJECT THEN
      2drop 2drop
   loop ;

: TDINIT-NAME ( n n bool -- str ) {: fam:n fid:n store:bool :}
   fam  fid store TFAM-INIT-MEMBER$  TDECL-ADDR-NAME ;

\ Runs XT on each accessor of FAM, with its name, shape and field id.
: TDINIT-EACH ( n [ str n n -- ] -- ) {: fam:n xt :}
   fam TFAM-FLD-START@ {: fs:n :}
   fam TFAM-FLD-COUNT@ 0 ?do
      fam fs i + RES-FALSE TDINIT-NAME  CHILD-ABI:INIT-GET fs i +  xt execute
      fam fs i + RES-TRUE TDINIT-NAME  CHILD-ABI:INIT-SET fs i +  xt execute
   loop ;

: TDINIT-ROOM ( n -- ) {: fam:n :}
   fam  fam TFAM-FLD-START@ RES-FALSE TDINIT-NAME
   fam TFAM-FLD-COUNT@ 2 * TDECL-CAPACITY-PREFLIGHT-XT ;

: TDINIT-CHECK ( n [ str n n -- ] -- n )
   over swap TDINIT-EACH
   dup TDINIT-ROOM ;

: TDINIT-LIVE ( n -- n )
   [: TDECL-ADDR-FREE ;] TDINIT-CHECK
   dup [: TDECL-ADDR-MAKE ;] TDINIT-EACH ;

: TDINIT-REPLAY-REG ( n -- n )
   [: TDECL-ADDR-FREE ;] TDINIT-CHECK
   dup [: TDECL-ADDR-REG ;] TDINIT-EACH ;

: TDECL-INIT-WORDS ( n -- )
   dup TDINIT-REQUIRE  RES-FALSE [: TDINIT-LIVE ;] TDECL-GEN-PLACED ;
: TDECL-INIT-REPLAY ( n -- )
   dup TDINIT-REQUIRE  RES-TRUE [: TDINIT-REPLAY-REG ;] TDECL-GEN-PLACED ;

: TDECL-GEN-PLAN ( n -- n )
   {: fam:n :}
   fam TFAM-PRODUCT? IF
      fam TDECL-PROD-PLAN  fam EXIT THEN
   \ Parametric families publish too: a constructor's parametric result expands
   \ to hidden fields wherever its width is known, linear included (checker.f
   \ PUSH-LOGICAL), and stays one logical cell only while its width reads an
   \ open argument.
   TDPLAN-BEGIN
   fam TFAM-VAR-COUNT@ 0 ?do
      fam  fam TFAM-VAR-START@ i +  TDECL-CTOR-ENTRY
   loop
   fam TDECL-DRV-WORDS
   fam ;

\ Replay publishes checked effects from the same constructor bodies as a live
\ declaration. It emits no code and creates no runtime dictionary entries.
: TDECL-REPLAY-PLAN ( n -- n )
   TDECL-GEN-PLAN TDPLAN-PREFLIGHT-NAMES
   [: TDPLAN-ALL-ENTRIES ;] TDPLAN-PREFLIGHT-DEFINITIONS ;


: TDECL-CTOR-REPLAY ( n -- )
   RES-TRUE [: TDECL-REPLAY-PLAN ;] TDECL-GEN-PLACED ;

: TDECL-CTOR-WORDS-BODY ( n -- ) {: fam:n :}
   fam TDECL-GEN-PLAN TDECL-GEN-EVAL ;


: TDECL-CLEAR ( -- ) 0 TDECL-U !  0 TDECL-TOK-N ! ;
: TDECL-BUF-ENSURE ( n -- ) {: need:n :}
   TDECL-BUF-P TDECL-BUF-CAP  need CELL + 1 - CELL /  1
   ARENA-ENTRIES-ENSURE ;
: TDECL-C, ( u8 -- )
   TDECL-U @ 1 + {: need:n :}
   need TDECL-BUF-ENSURE
   TDECL-BUF TDECL-U @ + c!
   need TDECL-U ! ;
: TDECL-APP ( str -- ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ TDECL-C, loop ;
: TDECL-TOK+ ( ^u8 n -- ) {: a:^ off:n :}
   TDECL-TOK-N @ 1 + {: need:n :}
   TDECL-TOK-OFF TDECL-TOK-OFF-CAP need 1 ARENA-ENTRIES-ENSURE
   TDECL-TOK-SRC TDECL-TOK-SRC-CAP need 1 ARENA-ENTRIES-ENSURE
   off TDECL-TOK-N @ TDECL-OFF !
   a TDECL-TOK-N @ TDECL-ORIGIN !
   need TDECL-TOK-N ! ;
: TDECL-TOKEN+ ( str -- ) {: s:str :}
   TDECL-U @ 0 > IF 32 TDECL-C, THEN
   s STR:DATA TDECL-U @ TDECL-TOK+
   s TDECL-APP ;

: CHECKER-DEFFAMILY ( str str str -- ) TDECL-DEFFAMILY ;
NOMINAL-PROVIDER
: CHECKER-DEFTYPE ( str str -- ) TDECL-DEFTYPE ;
NOMINAL-PROVIDER
: CHECKER-NOMINAL-REPLAY ( str n -- ) TDECL-NOMINAL-REPLAY ;

;package
