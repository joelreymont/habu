\ render.f: renders checker types and rows as text: a residual stack (DCUR), a
\ rejection's diagnostic. REC-SIG records a certified
\ sig-less word's inferred effect under its name, so its callers certify;
\ rendering only decides whether that effect is declarable
\ (RQM). Compiles after checker.f and before any src/lib/ file: no emit or
\ +!; bytes go out through REJECTION.
using REJECTION
package CHECK
EXPORT TFAM:SUMV-FAM@
EXPORT TFAM:SUMV-NAME$
EXPORT TFAM:TFAM-ACTIVE-PKG$
EXPORT TFAM:TFAM-N@
EXPORT TFAM:TFAM-NAME$
EXPORT TFAM:TFAM-PKG$
EXPORT TFAM:TFAM-VAR-START@
EXPORT TFAM:TFAM-VAR-COUNT@
EXPORT TFAM:TFAM-FLD-START@
EXPORT TFAM:TFAM-PRODUCT?
EXPORT TFAM:PF-NAME$
EXPORT TFAM:SUMV-PAY-FIELD
EXPORT TFAM:SUMV-PAY-N
EXPORT TFAM:SPLIT-NAME
EXPORT REJECTION:DEST
EXPORT REJECTION:TEXT
EXPORT REJECTION:TEXT-LEN

\ RQM: why the text cannot say the effect, 0 when it can, else the first cause
\ met (UNSAID); REC-SIG records the effect only at 0.
variable RQM
\ RORDINAL: the text names a type variable or a row by its ordinal, which no
\ source signature spells.
variable RORDINAL
1 constant UNSAID-STALE      \ a cell `catch` may have overwritten
2 constant UNSAID-RETURN     \ a quotation's return clause
3 constant UNSAID-SCOPE      \ a live scope
4 constant UNSAID-HIDDEN     \ a lone hidden family cell
5 constant UNSAID-GAP        \ what the effect text has no spelling for
: UNSAID ( n -- ) RQM @ 0= IF RQM ! ELSE drop THEN ;

\ RTAILS -1 (TAIL-CAPTURE, CYCLE-NOTES, NARROWED-NOTES, CHOSEN-NOTES) letters all
\ quotations' row tails; 1, on a stale pair's side, only its rows; 0 as QTAILS? decides.
variable RTAILS   0 RTAILS !
\ RNAMES is 1 while a first pass (REND-EFFECT, INFERRED-FROM) records each row's
\ tail (RPT), 2 while its second pass names the rows that share one, else 0.
variable RNAMES   0 RNAMES !
variable RFACTS   0 RFACTS !   \ set while REND-EFFECT writes facts text
: RFACTS? ( -- bool ) RFACTS @ 0 <> ;
\ The side of the failing pair being written, and the polarity of what is written in it, 0 in storage.
0 constant RS-NONE   1 constant RS-FOUND   2 constant RS-WANT
variable RSIDE   RS-NONE RSIDE !   variable RPOL   1 RPOL !
\ The found value DPOS names when a failed judgment judged it or the expected one there, 0 for none.
variable RJUDGED   0 RJUDGED !
\ The facts quotation r had before the failing step, whose raises the view (AT-PIN) puts above PIN-TOP;
\ what an open of a copy made before the step applied there (TRAIL-OPEN) stays.
: FACTS-BEFORE ( n -- n ) {: r:n :}
   r Q>FACTS  TRAIL-PIN @ 0= IF EXIT THEN
   TRAIL-PIN @ 1 - {: mark:n :}
   PIN-TOP @ PIN-FAIL-N @ + PIN-FAIL-FROM @ -  PIN-TOP @ ?do
      i cells TRAIL-OPEN + @ {: at:n :}
      i cells TRAIL + @  r PAY 16 * 10 + =  at 0=  at 1 - mark >= or  and IF
         i cells TRAIL-OLD + @ and
      THEN
   loop ;
\ An expected value shows what it admits, where its word limits it; the judged one what it does there.
\ A found own term in an input holds only what reached it, so it shows what it admits too.
: SHOWN-FACTS ( n -- n ) {: r:n :}
   RSIDE @ RS-NONE = IF r Q>FACTS EXIT THEN
   r RJUDGED @ = IF r FACTS-BEFORE  MDIAG-HANDED @ or  MDIAG-CELL @ or EXIT THEN
   r Q>CAP QC-OWN and 0 <> {: own:bool :}
   RSIDE @ RS-WANT = IF RPOL @ 1 = own or ELSE RPOL @ -1 = own and THEN
   r Q>CAP CTL-STATABLE and 0 <> and IF r Q-ADMITS EXIT THEN
   r FACTS-BEFORE ;


: EMIT-UNSAID ( -- ) UNSAID-GAP UNSAID  63 EMIT1 ;
PERSISTED-TABLE-BASE SEEN-P
variable SEEN-CAP   0 SEEN-CAP !
\ SEEN's cells hold a name index plus one: zero means UNBOUND, so a grown
\ tail's fresh bytes read unbound unwritten and a reset clears below SEEN-HW.
variable SEEN-HW   0 SEEN-HW !
variable NLET                                      \ one past the highest name index given
variable RBIND-N                                   \ lexical names while rendering forall
variable RLETS                                     \ the letters given, bit i for name index i
variable RNAMED                                    \ how many names were given
variable RRESV                                     \ the letters REND-EFFECT's first pass met stored
variable RFRESH                                    \ nonzero while PE-INPUTS writes a row
SCRATCH{
TABLE-BASE RATOM-P   variable RATOM-CAP
}SCRATCH
variable RATOM-N
variable RATOM-I
$7FFFFFFFFFFFFFFF CELL / constant SEEN-MAX-CAP

: SEEN-GROW-CAP ( n -- n ) {: need:n :}
   need MAXTV-INIT max
   SEEN-CAP @ SEEN-MAX-CAP 2 / <= IF SEEN-CAP @ 2 * max THEN ;

: SEEN-GROW ( n -- ) {: need:n :}
   need SEEN-GROW-CAP {: nc:n :}
   SEEN-P @ SEEN-CAP @ cells nc cells ARENA-BYTES-GROW SEEN-P !   nc SEEN-CAP ! ;

: SEEN-ENSURE ( -- )
   MAXTV MAXTV-INIT max {: need:n :}
   need SEEN-CAP @ <= IF EXIT THEN
   need SEEN-GROW ;

: SEEN ( -- ^n ) SEEN-ENSURE SEEN-P @ ;

: NAME-TAKE ( n -- n ) {: idx:n :}
   idx VAR-LETTERS < IF RLETS @ 1 idx lshift or RLETS ! THEN
   idx 1 + NLET @ max NLET !
   RNAMED @ 1 + RNAMED !
   idx ;

\ The first name index not given; in REND-EFFECT's second pass, no letter a
\ variable of the effect stores either.
: NAME-FREE ( -- n )
   RLETS @  RNAMES @ 2 = IF RRESV @ or THEN {: used:n :}
   VAR-LETTERS 0 ?do used 1 i lshift and 0= IF i NAME-TAKE unloop EXIT THEN loop
   NLET @ VAR-LETTERS max NAME-TAKE ;

\ A variable is named by the letter it stores unless a name took it; that one,
\ an unlettered one and one in a row PE-INPUTS writes take NAME-FREE's.
: VAR-NAME-NEW ( n -- n ) {: vp:n :}
   vp TVS@ {: c:n :}
   c 0=  RFRESH @ 0 <>  or IF NAME-FREE EXIT THEN
   c LETTER>IDX {: own:n :}
   RNAMES @ 1 = IF RRESV @ 1 own lshift or RRESV ! THEN
   RLETS @ 1 own lshift and 0= IF own NAME-TAKE EXIT THEN
   NAME-FREE ;

: SEEN-SLOT ( n -- ^n )   \ the SEEN cell that names variable vp
   {: vp:n :}
   SEEN-ENSURE
   vp 1 + SEEN-HW @ < 0= IF vp 1 + SEEN-HW ! THEN
   vp cells SEEN + ;

: SEEN-IDX ( n -- n )
   {: vp:n :}
   vp SEEN-SLOT {: s:^n :}
   s @ 0= IF vp VAR-NAME-NEW 1 + s ! THEN
   s @ 1 - ;

\ Declared variable x takes its letter, which the declared line prints, even
\ where its root, no variable or named by an earlier claim, is not given it.
: NAME-CLAIM ( n -- ) {: x:n :}
   x TVS@ {: c:n :}
   c 0= IF EXIT THEN
   c LETTER>IDX NAME-TAKE {: own:n :}
   x MK-VAR T-RES {: r:n :}
   r ISVAR 0= IF EXIT THEN
   r PAY SEEN-SLOT {: s:^n :}
   s @ 0= IF own 1 + s ! THEN ;

\ The checked definition's declared variables claim their letters in the view
\ this runs in.
: DECLARED-NAMES ( -- )
   NP-ORIG-N @ 0 ?do i cells NP-ORIG @ + @ NAME-CLAIM loop ;
: RNUM ( n -- )                 \ a non-negative number, in decimal
   dup 10 >= IF dup 10 / RECURSE THEN
   10 mod 48 + >U8 EMIT1 ;

: ATOM-ORD ( n -- ) {: idx:n :}
   idx 26 < IF idx 97 + >U8 EMIT1 EXIT THEN
   idx RNUM ;
: RATOM-FIND ( n -- n bool ) {: key:n :}
   0 RATOM-I !
   BEGIN RATOM-I @ RATOM-N @ < WHILE
      RATOM-I @ cells RATOM-P @ + @ key = IF RATOM-I @ 0 0= EXIT THEN
      RATOM-I @ 1 + RATOM-I !
   REPEAT
   0 1 0= ;
: RATOM-ADD ( n -- n ) {: key:n :}
   RATOM-P RATOM-CAP RATOM-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   key RATOM-N @ cells RATOM-P @ + !
   RATOM-N @
   RATOM-N @ 1 + RATOM-N ! ;
: RATOM-ORD ( n -- n ) {: key:n :}
   key RATOM-FIND IF EXIT THEN drop
   key RATOM-ADD ;

: RSTR ( str -- ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE dup s STR:DATA + c@ EMIT1 1 + REPEAT drop ;

\ A diagnostic prints a package in lower case: packages compare ignoring case.
: RFOLD ( str -- ) {: s:str :}
   0 BEGIN dup s STR:LEN < WHILE dup s STR:DATA + c@ STR:ASCII-LOWER >U8 EMIT1 1 + REPEAT drop ;

: RDECL-TOKEN ( str -- )
   {: t:str :}
   t SPLIT-NAME {: pk:str tail:str ok:bool :}
   ok 0= pk STR:LEN 0 = or IF t RSTR EXIT THEN
   t CT-FIND 0 <> IF t RSTR EXIT THEN
   t VREC-FIND nip IF t RSTR EXIT THEN
   pk RFOLD 58 EMIT1 tail RSTR ;

: RDECL-CUT ( str n n -- n )
   {: s:str run:n i:n :}
   s STR:DATA i + c@ {: c:n :}
   c 32 <=  c 94 = or  c SIG-DELIM-CHAR? or 0= IF run EXIT THEN
   s STR:DATA run + i run - >str RDECL-TOKEN  c EMIT1  i 1 + ;

\ A family's package prints folded, as FAM-QNAME-REND prints it; a linear or
\ value-record name holding `:` is one exact type name and prints as written.
: RDECLARED ( str -- ) {: s:str :}
   0 0 BEGIN dup s STR:LEN < WHILE tuck s -rot RDECL-CUT swap 1 + REPEAT
   drop dup s STR:DATA + swap s STR:LEN swap - >str RDECL-TOKEN ;

: CON-OUT ( n -- ) {: p:n :}
   p 2 = IF 102 EMIT1 ELSE
   p 0 > p CTN @ < and IF
      p CT-NAME$ dup STR:LEN 0 <> IF RSTR ELSE drop EMIT-UNSAID THEN
   ELSE EMIT-UNSAID THEN THEN ;

\ Facts text (RFACTS?) writes a plain atom but `xt` as `'NAME`, which TOK-TYPE
\ reads back; a fresh atom's ordinal tells two identities of one name apart.
: ATOM-REND {: t :}
   t ATOM>K 0 = IF
      RFACTS? t OPAQUE-XT? 0= and IF 39 EMIT1 THEN
      t ATOM>A t ATOM>U >str RSTR EXIT THEN
   s" fresh-" RSTR
   t ATOM>A t ATOM>U >str RSTR
   45 EMIT1
   t ATOM>K RATOM-ORD ATOM-ORD ;


\ Name index idx is a letter, then the ordinal; the signature parser reads both back.
: VAR-NAME ( n -- )
   {: idx:n :}
   idx VAR-LETTERS < 0= IF 1 RORDINAL !  idx RNUM EXIT THEN
   idx IDX>LETTER EMIT1 ;


\ A term minted before the registry loads holds an id outside it. A slot a
\ partial rollback reused names its new occupant; diagnostics render before it.
: FAM-INTERNED? ( n -- f )
   {: fam:n :}
   fam 0 >=  fam TFAM-N@ <  and ;


\ Facts text (RFACTS?) names every package but "" ("@" included), so it
\ reads back with no scope.
: FAM-FOREIGN? ( n -- f )
   {: fam:n :}
   fam TFAM-PKG$ {: ps:str :}
   ps STR:LEN 0 = IF RES-FALSE EXIT THEN
   RFACTS? IF RES-TRUE EXIT THEN
   ps s" @" STR:= IF RES-FALSE EXIT THEN
   ps TFAM-ACTIVE-PKG$ STR:=CI 0= ;


\ The package folds: packages compare case-insensitively (TFAM-PKG-MATCH?).
: FAM-QNAME-REND ( n -- )
   {: fam:n :}
   fam FAM-FOREIGN? IF fam TFAM-PKG$ RFOLD 58 EMIT1 THEN
   fam TFAM-NAME$ RSTR ;


\ A T-PARAM's name span may point into a scan buffer later tokens overwrite
\ (TKF), so an interned family's name comes from the registry.
: FAM-NAME-REND ( n -- )
   {: t:n :}
   t PARAM>FAM {: fam:n :}
   fam FAM-INTERNED? 0= IF t PARAM>NAME-A t PARAM>NAME-U >str RSTR EXIT THEN
   fam FAM-QNAME-REND ;


\ A hidden physical field renders as the diagnostic-only '@family.slotN<args>'
\ or '@family.tag<args>' form and sets RQM, so REC-SIG never records a lone
\ hidden cell. A full run never reaches here: REND-COLLECT compacts it to the
\ logical family type.
: PARAM-HEAD {: t:n :}
   t HIDDEN-PARAM? IF
      UNSAID-HIDDEN UNSAID
      64 EMIT1
      t FAM-NAME-REND
      46 EMIT1
      t HIDDEN-SLOT@  t T-WIDTH 1 -  = IF
         s" tag" RSTR
      ELSE
         s" slot" RSTR  t HIDDEN-SLOT@ RNUM
      THEN
   ELSE
      t FAM-NAME-REND
   THEN ;


\ HRS: the run holds a cell `catch` left stale. The whole logical value is
\ unusable, so the row prints `stale<option<pt>>` once, never three cells.
variable HRC  variable HRI  variable HRF  variable HRS
: HID-RUN-CELL? ( n n n -- bool ) {: node:n fam:n slot:n :}
   node TAG S-PUSH <> IF RES-FALSE EXIT THEN
   node P>TYPE T-RES {: t:n :}
   t HIDDEN-PARAM? 0= IF RES-FALSE EXIT THEN
   t CELL>FAM fam <> IF RES-FALSE EXIT THEN
   t HIDDEN-SLOT@ slot <> IF RES-FALSE EXIT THEN
   t TAG T-STALE = IF -1 HRS ! THEN
   RES-TRUE ;


\ True when node heads a full run of its family, tag at T-WIDTH-1 down to slot0;
\ rest is the row below the run, else below node, whose cell renders as '@'.
: HID-RUN-REST ( n -- n bool ) {: node:n :}
   node P>TYPE T-RES {: t:n :}
   t CELL>FAM {: fam:n :}
   t T-WIDTH {: w:n :}
   t HIDDEN-SLOT@ w 1 - <> IF node P>REST RES-FALSE EXIT THEN
   node HRC !  -1 HRF !
   t TAG T-STALE = IF -1 ELSE 0 THEN HRS !
   w 1 - HRI !
   BEGIN HRI @ 0 >  HRF @ 0 <>  and WHILE
      HRC @ P>REST R-RES  fam  HRI @ 1 -  HID-RUN-CELL? IF
         HRC @ P>REST R-RES HRC !
      ELSE
         0 HRF !
      THEN
      HRI @ 1 - HRI !
   REPEAT
   HRF @ 0 <> IF HRC @ P>REST RES-TRUE ELSE node P>REST RES-FALSE THEN ;

6 constant QDEPTH-MAX                        \ a diagnostic's nesting budget
create RBIND EFFECT-DEPTH-MAX cells allot    \ the name index of each binder in scope
\ A row renders from RBUF without recursion: a nested quotation's row pushes
\ above the rows that hold it, so QREND recurses once per level, never per value.
SCRATCH{
TABLE-BASE RBUF-P   variable RBUF-CAP
TABLE-BASE RBUF-AT-P   variable RBUF-AT-CAP   \ by RBUF entry: its top cell's place from its row's top
}SCRATCH
variable RBN

\ Facts text says every level a record holds.
: QDEPTH-CAP ( -- n ) RFACTS? IF EFFECT-DEPTH-MAX ELSE QDEPTH-MAX THEN ;


variable RBUF-TAIL   \ the tail of the row pushed last
variable RBUF-CELL   \ the cells RBUF-ROW has passed in its row, from the top
: RBUF+ ( n -- )
   RBUF-P RBUF-CAP RBN @ 1 + 1 ARENA-ENTRIES-ENSURE
   RBUF-AT-P RBUF-AT-CAP RBN @ 1 + 1 ARENA-ENTRIES-ENSURE
   RBUF-CELL @ RBN @ cells RBUF-AT-P @ + !
   RBN @ cells RBUF-P @ + !  RBN @ 1 + RBN ! ;
\ Counts the push cells from node a down to rest b into RBUF-CELL.
: RBUF-PASS ( n n -- ) {: a:n b:n :}
   a BEGIN dup R-RES b R-RES <> WHILE  1 RBUF-CELL +!  R-RES P>REST  REPEAT drop ;


\ Push all of row s's values on RBUF from RBN, its bottom value last.
: RBUF-ROW ( n -- )
   {: s:n :}
   0 RBUF-CELL !
   s
   BEGIN R-RES dup TAG S-PUSH = WHILE
     dup P>TYPE T-RES HIDDEN-PARAM? IF
        dup HID-RUN-REST IF
           swap dup P>TYPE T-RES MK-LOGICAL  HRS @ IF MK-STALE THEN  RBUF+
        ELSE
           swap dup P>TYPE RBUF+
        THEN
        over RBUF-PASS
     ELSE
        dup P>TYPE RBUF+  dup P>TYPE CELL-TERMS RBUF-CELL +!  P>REST
     THEN
   REPEAT
   dup RBUF-TAIL !
   \ a stale row prints its inner row whole, `stale<A>` or `stale<S n>`
   dup STALE-ROW? IF RBUF+ ELSE drop THEN ;


: QRET? ( n -- bool ) {: q:n :}  q Q>RIN R-RES  q Q>ROUT R-RES  <> ;

\ Rows are named in their own namespace by a name index: A to Z, then `$26` on.
\ RROW holds, below RROW-N, two cells per named row: its id and its name index.
SCRATCH{
TABLE-BASE RROW-P   variable RROW-CAP
}SCRATCH
variable RROW-N   0 RROW-N !

: ROW-NAME ( n -- ) {: n:n :}
   n 26 < IF n 65 + >U8 EMIT1 EXIT THEN
   1 RORDINAL !  36 EMIT1  n RNUM ;

\ A diagnostic names its declared rows by the letters ROWMAP holds.
: RROW-MAP? ( -- bool ) RFACTS? 0= ;

\ Whether ROWMAP slot i's row is row id, or bound to it alone.
: RROW-IS? ( n n -- bool ) {: i:n id:n :}
   i ROWMAP@ {: v:n :}
   v UNBOUND = IF RES-FALSE EXIT THEN
   v MK-ROW R-RES {: r:n :}
   r ISROW IF r PAY id = EXIT THEN
   RES-FALSE ;

: RROW-DECLARED-INDEX ( n -- n )   \ row id's declared name index, -1 for none
   {: id:n :}
   RROW-MAP? 0= IF -1 EXIT THEN
   26 0 ?do i id RROW-IS? IF i unloop EXIT THEN loop -1 ;

: RROW-FREE? ( n -- bool )   \ letter index x names no declared or named row
   {: x:n :}
   RROW-MAP? IF x ROWMAP@ UNBOUND <> IF RES-FALSE EXIT THEN THEN
   RROW-N @ 0 ?do i 2 * 1 + cells RROW-P @ + @ x = IF RES-FALSE unloop EXIT THEN loop
   RES-TRUE ;

\ A free letter while fewer than 26 rows are named; past that, and once the
\ letters run out, one past the newest row's index, which is the largest.
: RROW-NEXT ( -- n )
   RROW-N @ 26 < IF 26 0 ?do i RROW-FREE? IF i unloop EXIT THEN loop THEN
   RROW-N @ 0= IF 26 EXIT THEN
   RROW-N @ 1 - 2 * 1 + cells RROW-P @ + @ 1 + 26 max ;


\ A stale row wraps a var a later unify may bind to a row ending in another
\ stale row; the occurs check looks through stale rows, so the chain ends.
: STALE-TAIL ( n -- n )
   ROW-TAIL BEGIN dup STALE-ROW? WHILE STALE>INNER ROW-TAIL REPEAT ;


: RROW-INDEX ( n -- n )
   STALE-TAIL PAY {: id:n :}
   id RROW-DECLARED-INDEX dup 0 >= IF EXIT THEN drop
   0 BEGIN dup RROW-N @ < WHILE
      dup 2 * cells RROW-P @ + @ id = IF 2 * 1 + cells RROW-P @ + @ EXIT THEN
      1 +
   REPEAT drop
   RROW-NEXT {: x:n :}
   RROW-P RROW-CAP RROW-N @ 1 + 2 ARENA-ENTRIES-ENSURE
   id RROW-N @ 2 * cells RROW-P @ + !  x RROW-N @ 2 * 1 + cells RROW-P @ + !
   RROW-N @ 1 + RROW-N !  x ;


\ Whether rows a and b end in one row, past the stale rows that wrap it.
: SAME-ROW? ( n n -- bool )
   STALE-TAIL swap STALE-TAIL {: a:n b:n :}
   a ISROW  b ISROW  and IF a PAY b PAY = EXIT THEN RES-FALSE ;

: PAIR-ROW? ( n -- bool ) {: s:n :}
   s DEXP @ SAME-ROW?  s DACT @ SAME-ROW?  or ;

: QTAIL ( n -- )
   {: row:n :}
   \ RBUF-ROW prints a stale tail among the values
   row ROW-TAIL ISROW 0= IF EXIT THEN
   RTAILS @ 1 =  row PAIR-ROW? 0=  and IF EXIT THEN
   row ROW-TAIL RROW-INDEX ROW-NAME  32 EMIT1 ;


\ RSEEN holds, below RSEEN-N, the names each open NAMES-MARK saved, the newest
\ last: a counted line's pass and INFERRED-FROM's first pass give more.
SCRATCH{
TABLE-BASE RSEEN-P   variable RSEEN-CAP
}SCRATCH
variable RSEEN-N   0 RSEEN-N !

\ Saves SEEN's names above the ones saved before, and gives where they start.
: SEEN-SAVE ( -- n )
   RSEEN-N @ {: at:n :}
   RSEEN-P RSEEN-CAP at SEEN-HW @ + 1 ARENA-ENTRIES-ENSURE
   SEEN  at cells RSEEN-P @ +  SEEN-HW @ ARENA-CELLS-COPY
   at SEEN-HW @ + RSEEN-N !  at ;

\ Puts back the names SEEN-SAVE saved at at when SEEN-HW was hw.
: SEEN-BACK ( n n -- ) {: at:n hw:n :}
   at cells RSEEN-P @ +  SEEN hw ARENA-CELLS-COPY
   SEEN hw SEEN-HW @ ARENA-CELLS-ZERO
   hw SEEN-HW !  at RSEEN-N ! ;

\ The names given so far, which NAMES-BACK puts back.
: NAMES-MARK ( -- n n n n n n )
   SEEN-SAVE  SEEN-HW @ RLETS @ RNAMED @ NLET @ RROW-N @ ;

: NAMES-BACK ( n n n n n n -- )
   RROW-N !  NLET !  RNAMED !  RLETS !  SEEN-BACK ;


\ Forgets every name given, so the text an entry starts names everything from
\ its first letter.
: NAMES-RESET ( -- )
   SEEN 0 SEEN-HW @ ARENA-CELLS-ZERO
   0 SEEN-HW !  0 RBIND-N !  0 RLETS !  0 RNAMED !
   0 RATOM-N !  0 NLET !  0 RROW-N ! ;

\ RLINE: 1 in a counted line's count pass, which counts the row tails QREND and an
\ effect pass visit; 2 in its write pass, which letters by those counts; else 0.
variable RLINE   0 RLINE !
\ Nonzero while RECORD-NAMES renders rows the line does not count.
variable RLINE-MUTE   0 RLINE-MUTE !

\ RHIT holds, from RHIT-BASE, a (row, hits, effect hits) entry per row tail the
\ open line counts; RLQ, from RLQ-BASE, each quotation it counts.
SCRATCH{
TABLE-BASE RHIT-P   variable RHIT-CAP
TABLE-BASE RLQ-P   variable RLQ-CAP
}SCRATCH
variable RHIT-N   0 RHIT-N !   variable RHIT-BASE   0 RHIT-BASE !
variable RLQ-N   0 RLQ-N !   variable RLQ-BASE   0 RLQ-BASE !

: RHIT ( n -- ^n ) 3 * cells RHIT-P @ + ;
: RLQ ( n -- ^n ) cells RLQ-P @ + ;

\ RROWS-HB to RROWS-HN in RHIT, and RROWS-QB to RROWS-QN in RLQ, hold the
\ open rejection's count of its expected and found rows.
variable RROWS-HB   0 RROWS-HB !   variable RROWS-HN   0 RROWS-HN !
variable RROWS-QB   0 RROWS-QB !   variable RROWS-QN   0 RROWS-QN !

\ Row id's entry from k below n, -1 for none.
: HIT-IN ( n n n -- n ) {: id:n k:n n:n :}
   k BEGIN dup n < WHILE
      dup RHIT @ id = IF EXIT THEN
      1 +
   REPEAT drop -1 ;
\ Row id's entry in the open line, -1 for none.
: HIT-AT ( n -- n ) RHIT-BASE @ RHIT-N @ HIT-IN ;
\ The hits of RHIT entry k, 0 for none.
: HITS-OF ( n -- n ) dup 0 < IF drop 0 EXIT THEN RHIT cell+ @ ;
\ The quotation own copy q was first copied from (Q-ORIGIN), q when it is none.
: Q-FIRST ( n -- n ) BEGIN dup Q-ORIGIN dup 0 <> WHILE nip REPEAT drop ;
\ Whether q, or a quotation whose first original has the block q's has, is in RLQ
\ from k below n: a copy keeps its original's tails, though an own copy may take a
\ block of its own, so the two show one quotation's rows.
: QUOT-IN? ( n n n -- bool ) {: q:n k:n n:n :}
   q Q-FIRST Q>BLOCK {: b:n :}
   k BEGIN dup n < WHILE
      dup RLQ @ Q-FIRST Q>BLOCK b = IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;

: HIT-NEW ( n -- n ) {: id:n :}
   RHIT-P RHIT-CAP RHIT-N @ 1 + 3 ARENA-ENTRIES-ENSURE
   RHIT-N @ {: k:n :}
   id k RHIT !  0 k RHIT cell+ !  0 k RHIT cell+ cell+ !
   k 1 + RHIT-N !  k ;

: COUNTING? ( -- bool ) RLINE @ 1 =  RLINE-MUTE @ 0=  and  RNAMES @ 2 <>  and ;

\ Counts a visit to row's tail; one an effect pass makes (RNAMES 1) is the effect's too.
: LINE-HIT ( n -- ) {: row:n :}
   COUNTING? 0= IF EXIT THEN
   row STALE-TAIL PAY {: id:n :}
   id HIT-AT  dup 0 < IF drop id HIT-NEW THEN  RHIT cell+ {: c:^n :}
   c @ 1 + c !
   RNAMES @ 1 = IF c cell+ @ 1 + c cell+ ! THEN ;

\ The open line's hits on row id, and those outside its effect passes.
: LINE-HITS ( n -- n ) HIT-AT HITS-OF ;
: LINE-OTHER ( n -- n )
   HIT-AT dup 0 < IF drop 0 EXIT THEN RHIT cell+ {: c:^n :}  c @  c cell+ @ - ;

\ Counts quotation q's tails at its first visit in the line only: a quotation shown
\ twice, or with a copy, holds its rows once.
: LINE-VISIT ( n -- ) {: q:n :}
   COUNTING? 0= IF EXIT THEN
   q RLQ-BASE @ RLQ-N @ QUOT-IN? IF EXIT THEN
   RLQ-P RLQ-CAP RLQ-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   q RLQ-N @ RLQ !  RLQ-N @ 1 + RLQ-N !
   q Q>DIN STALE-TAIL ISROW IF q Q>DIN LINE-HIT THEN
   q Q>DOUT STALE-TAIL ISROW IF q Q>DOUT LINE-HIT THEN ;

\ With RTAILS 0 a quotation hides its tails only when they are one row shown
\ nowhere else: in its rejection's rows where they hold it, else in its line.
: QTAILS? ( n -- bool ) {: q:n :}
   RTAILS @ 0 <> IF RES-TRUE EXIT THEN
   RNAMES @ 0 <> IF RES-FALSE EXIT THEN
   q Q>DIN q Q>DOUT SAME-ROW? 0= IF RES-TRUE EXIT THEN
   q Q>DIN STALE-TAIL PAY {: id:n :}
   q RROWS-QB @ RROWS-QN @ QUOT-IN? IF
      id RROWS-HB @ RROWS-HN @ HIT-IN HITS-OF 2 > EXIT
   THEN
   id LINE-HITS 2 > ;

\ Runs q as a count pass: it writes into TEXT and then gives back the text and
\ every name and flag it set.
: LINE-COUNT ( [ -- ] -- ) {: q :}
   DEST @ TEXT-MARK RQM @ RORDINAL @ RATOM-N @
   {: dst:n at:n part:n utf:n qm:n ord:n atoms:n :}
   NAMES-MARK
   1 DEST !  1 RLINE !  q execute
   NAMES-BACK
   dst DEST !  at part utf TEXT-BACK  qm RQM !  ord RORDINAL !
   atoms RATOM-N ! ;

\ Runs q, which writes one line, twice: a count pass, then the write pass.
: LINE ( [ -- ] -- ) {: q :}
   RLINE @ RLINE-MUTE @ RHIT-BASE @ RLQ-BASE @ {: on:n mute:n hb:n qb:n :}
   RHIT-N @ RHIT-BASE !  RLQ-N @ RLQ-BASE !  0 RLINE-MUTE !
   q LINE-COUNT
   2 RLINE !  q execute
   RHIT-BASE @ RHIT-N !  hb RHIT-BASE !  RLQ-BASE @ RLQ-N !  qb RLQ-BASE !
   mute RLINE-MUTE !  on RLINE ! ;

\ A row or type a diagnostic writes outside any counted line is a line of its own.
: OWN-LINE? ( -- bool ) RLINE @ 0=  RNAMES @ 0=  and ;


\ RPT holds, per row tail a first pass (RNAMES 1) visits, the visits, the first
\ visit's owner and 1 when another's differs: owner 0 is the effect's data rows,
\ 1 its return rows, 2v and 2v+1 a quotation's.
PERSISTED-TABLE-BASE RPT-P
variable RPT-CAP   0 RPT-CAP !            \ entries mapped at RPT-P, 0 for none
variable RPT-N   0 RPT-N !
variable RVISIT
6 constant RPT-WIDTH
: RPT ( -- ^^n ^n ^n n ) RPT-P RPT-CAP RPT-N RPT-WIDTH ;
: RPT-CELL ( n n -- ^n ) swap RPT-P RPT-WIDTH CHAIN-AT swap cells + ;
: RPT-HITS ( n -- ^n ) 3 RPT-CELL ;
: RPT-OWNER ( n -- ^n ) 4 RPT-CELL ;
: RPT-MIXED ( n -- ^n ) 5 RPT-CELL ;

\ Tail t's entry, -1 for none.
: RPT-FIND ( n -- n ) {: t:n :}
   RPT-N @ 0= IF -1 EXIT THEN
   t RPT CHAIN-FIRST
   BEGIN dup 0 <> WHILE
      1 -  dup CHAIN-HASH RPT-CELL @ t = IF EXIT THEN
      CHAIN-NEXT RPT-CELL @
   REPEAT drop -1 ;

: RPT-NEW ( n n -- ) {: t:n owner:n :}
   t RPT CHAIN-ADD {: i:n :}
   1 i RPT-HITS !  owner i RPT-OWNER !  0 i RPT-MIXED ! ;

: RPOS+ ( n n -- )
   {: t:n owner:n :}
   t RPT-FIND {: i:n :}
   i 0 < IF t owner RPT-NEW EXIT THEN
   i RPT-HITS @ 1 + i RPT-HITS !
   i RPT-OWNER @ owner <> IF 1 i RPT-MIXED ! THEN ;


\ RQUOT holds, per RVISIT (from 1, as its `[` is written), the quotation
\ and its resolved block part.
SCRATCH{
TABLE-BASE RQUOT-P   variable RQUOT-CAP
}SCRATCH

: RQUOT ( n -- ^n ) 1 - 2 * cells RQUOT-P @ + ;

: RQUOT+ ( n -- ) {: q:n :}
   RQUOT-P RQUOT-CAP RVISIT @ 2 ARENA-ENTRIES-ENSURE
   q  RVISIT @ RQUOT !
   q Q>BLOCK T-RES  RVISIT @ RQUOT cell+ ! ;

: RQUOT@ ( n -- n ) RQUOT cell+ @ ;

\ A quotation's owner 2v: v is its first visit in a diagnostic, so its rows count
\ once; in facts text, which reads each `[`'s unnamed rows as its own, this visit.
: RQUOT-OWNER ( -- n )
   RNAMES @ 0= IF 0 EXIT THEN
   RFACTS? IF RVISIT @ 2 * EXIT THEN
   RVISIT @ RQUOT @ {: q:n :}
   1 BEGIN dup RQUOT @ q <> WHILE 1 + REPEAT 2 * ;


\ Named: a tail its owner's two rows do not hold alone, or one its line holds outside
\ the effect; in facts text also one with no scope or a kind its unnamed form lacks.
: RPOS-NAMED? ( n n -- bool )
   {: t:n owner:n :}
   t ISROW RFACTS? and IF
      t PAY NSCOPE@ IF RES-TRUE EXIT THEN
      t PAY TVK@  owner 2 >= IF RVK-QUOT ELSE 0 THEN  <> IF RES-TRUE EXIT THEN
   THEN
   t ISROW RFACTS? 0= and IF t PAY LINE-OTHER 0 > IF RES-TRUE EXIT THEN THEN
   t RPT-FIND {: i:n :}
   i 0 < IF RES-TRUE EXIT THEN
   i RPT-HITS @ 2 <>  i RPT-MIXED @ 0 <> or  i RPT-OWNER @ owner <> or ;


\ The name index a second pass (RNAMES 2) writes at the bottom of a row, -1 for none.
: RPOS-INDEX ( n n -- n )
   {: row:n owner:n :}
   \ RBUF-ROW prints a stale tail among the values, named by the tail it wraps
   row ROW-TAIL STALE-ROW? IF
      RNAMES @ 1 = IF row STALE-TAIL owner RPOS+ THEN
      -1 EXIT
   THEN
   row ROW-TAIL {: t:n :}
   RNAMES @ 1 = IF
      t ISROW  owner 2 <  and IF row LINE-HIT THEN
      t owner RPOS+ -1 EXIT
   THEN
   t owner RPOS-NAMED? IF t RROW-INDEX ELSE -1 THEN ;


: RROW-NAME ( n n -- )
   {: row:n owner:n :}
   RNAMES @ 0= IF EXIT THEN
   row owner RPOS-INDEX {: l:n :}
   l 0 >= IF l ROW-NAME 32 EMIT1 THEN ;


\ The return clause of quotation q whose sides resolve to one row. The parser
\ admits only `| U -- U` there, so a row holding cells sets RQM.
: QRET-NAME ( n n -- )
   {: q:n owner:n :}
   q Q>RIN R-RES TAG S-PUSH = IF UNSAID-RETURN UNSAID EXIT THEN
   q Q>RIN owner RPOS-INDEX {: l:n :}
   q Q>ROUT owner RPOS-INDEX drop
   l 0 < IF EXIT THEN
   124 EMIT1 32 EMIT1  l ROW-NAME 32 EMIT1  45 EMIT1 45 EMIT1 32 EMIT1  l ROW-NAME 32 EMIT1 ;


\ RQD holds, per RQ-KEY id, the pass (RQD-PASS) and the greatest depth QREND
\ walked it at in that pass, while REC-SIG, which keeps only RQM, renders (RQ-ONCE).
PERSISTED-TABLE-BASE RQD-P
variable RQD-CAP   0 RQD-CAP !          \ entries mapped at RQD-P, 0 for none
variable RQD-PASS   0 RQD-PASS !
variable RQ-ONCE   0 RQ-ONCE !

\ The oldest quotation on q's Q-ORIGIN chain past no waiting pair's instance, whose tails are its
\ own: an own or instance copy's rows resolve to its original's variables, so it sets RQM as they do.
: RQ-KEY ( n -- n )
   BEGIN  dup PAY cells QXOA + @ HELD-KIND HELD-PROV <>  over Q-ORIGIN 0 <> and  WHILE
      Q-ORIGIN
   REPEAT ;

\ Whether quotation q's RQ-KEY was walked in this pass at depth d or deeper, else records d.
\ That walk reached every term this one would, or QDEPTH-CAP cut it and set RQM.
: RQ-AGAIN? ( n n -- bool )
   {: q:n d:n :}
   RQ-ONCE @ 0= IF RES-FALSE EXIT THEN
   q RQ-KEY PAY {: id:n :}
   RQD-P RQD-CAP id 1 + 2 ARENA-ENTRIES-ENSURE
   id 2 * cells RQD-P @ + {: e:^n :}
   e @ RQD-PASS @ =  e cell+ @ d >=  and IF RES-TRUE EXIT THEN
   RQD-PASS @ e !  d e cell+ !  RES-FALSE ;


\ The borrowed marks (Q>LENT) of the quotation whose data inputs QREND renders next.
variable RLENT   0 RLENT !
\ Whether RBUF entry i starts at a cell mask marks borrowed: QREND writes `&` before it.
: RLENT-AT? ( n n -- bool ) {: i:n mask:n :}
   i cells RBUF-AT-P @ + @ {: at:n :}
   at XMASK-BITS <  IF mask 1 at lshift and 0 <> ELSE RES-FALSE THEN ;

\ QREND ( x d mode -- ): mode>0 renders row x bottom value first, each value
\ followed by a space; mode=0 renders a type.
: QREND ( n n n -- )
   {: x:n d:n mode:n :}
   mode 0 > IF
      RLENT @ {: lent:n :}  0 RLENT !
      RBN @ {: base:n :}
      x RBUF-ROW
      RBN @ BEGIN dup base > WHILE
         1 -  dup lent RLENT-AT? IF 38 EMIT1 THEN
         dup cells RBUF-P @ + @ d 0 RECURSE 32 EMIT1
      REPEAT drop
      base RBN !
      EXIT
   THEN
   x T-RES {: r:n :}
   r TAG case
      \ A raw cell's fetched value is what an effect record names it, `n`.
      T-VAR of r PAY RAW-VALUE? IF CC-N CON-OUT ELSE r PAY SEEN-IDX VAR-NAME THEN endof
      T-CON of r PAY CON-OUT endof
      T-PTR of s" ^" RSTR  RPOL @ 0 RPOL !  r PTR>INNER d 0 RECURSE  RPOL ! endof
      \ A cell a caught throw may have overwritten names the type it lost.
      \ `stale<...>` is not a declarable type, so it sets RQM: REC-SIG never
      \ records a row carrying one.
      \ A stale row names the tail its chain of stale rows ends in, then the
      \ cells each inner row holds above it, the innermost row's first.
      T-STALE of
        UNSAID-STALE UNSAID
        s" stale<" RSTR
        r STALE-ROW? IF
           r LINE-HIT  r RROW-INDEX ROW-NAME
           RBN @ {: base:n :}
           r STALE>INNER
           BEGIN RBUF-ROW  RBUF-TAIL @ dup STALE-ROW? WHILE
              RBN @ 1 - RBN !  STALE>INNER
           REPEAT drop
           RBN @ BEGIN dup base > WHILE 1 - 32 EMIT1 dup cells RBUF-P @ + @ d 0 RECURSE REPEAT drop
           base RBN !
        ELSE r STALE>INNER d 0 RECURSE THEN
        62 EMIT1
      endof
      T-QUOT of
        d QDEPTH-CAP < IF
           r d RQ-AGAIN? 0= IF
              r LINE-VISIT
              r QTAILS? {: named:bool :}
              RNAMES @ 0 <> IF RVISIT @ 1 + RVISIT !  r RQUOT+ THEN
              RQUOT-OWNER {: owner:n :}
              \ A later visit records no tails: RPOS-NAMED? would count them twice.
              RNAMES @ 1 =  owner RVISIT @ 2 * <>  and {: seen:bool :}
              91 EMIT1 32 EMIT1  named IF r Q>DIN QTAIL THEN
              seen 0= IF r Q>DIN owner RROW-NAME THEN  RPOL @ negate RPOL !
              r Q>LENT RLENT !  r Q>DIN d 1+ 1 RECURSE  RPOL @ negate RPOL !
              45 EMIT1 45 EMIT1 32 EMIT1  named IF r Q>DOUT QTAIL THEN
              seen 0= IF r Q>DOUT owner RROW-NAME THEN  r Q>DOUT d 1+ 1 RECURSE
              r QRET? IF
                 RNAMES @ 0 <> IF UNSAID-RETURN UNSAID THEN
                 124 EMIT1 32 EMIT1  RPOL @ negate RPOL !  r Q>RIN d 1+ 1 RECURSE  RPOL @ negate RPOL !
                 45 EMIT1 45 EMIT1 32 EMIT1  r Q>ROUT d 1+ 1 RECURSE
              ELSE RNAMES @ 0 <> seen 0= and IF r owner 1 + QRET-NAME THEN THEN
              r SHOWN-FACTS CTL-STATABLE and {: facts:n :}
              63 0 ?do
                 facts 1 i lshift and 0 <> IF i CTL-BIT>TAG$ RSTR 32 EMIT1 THEN
              loop
              93 EMIT1
           THEN
        ELSE EMIT-UNSAID THEN
      endof
      T-FORALL of
        d QDEPTH-CAP < IF
           NLET @ RNAMED @ {: high:n given:n :}
           NAME-FREE {: idx:n :}
           idx RBIND-N @ cells RBIND + !
           r F>DOMAIN BIND-REGION = IF s" forall-region<" ELSE s" forall<" THEN RSTR idx VAR-NAME
           r F>PARENT dup 0= IF drop ELSE
              r F>SECOND 0= IF s"  inside " RSTR d 1+ 0 RECURSE ELSE
                 s"  inside [" RSTR d 1+ 0 RECURSE  44 EMIT1
                 r F>SECOND d 1+ 0 RECURSE  93 EMIT1 THEN THEN
           RBIND-N @ 1 + RBIND-N !
           44 EMIT1
           r F>BODY d 1+ 0 RECURSE 62 EMIT1
           RBIND-N @ 1 - RBIND-N !
           \ A body that named no free variable frees the name for a sibling.
           RNAMED @ given 1 + = IF
              idx VAR-LETTERS < IF RLETS @ 1 idx lshift invert and RLETS ! THEN
              high NLET !  given RNAMED !
           THEN
        ELSE EMIT-UNSAID THEN
      endof
      T-BVAR of
        r B>DEPTH 0 >= r B>DEPTH RBIND-N @ < and IF
           RBIND-N @ r B>DEPTH - 1 - cells RBIND + @ VAR-NAME
        ELSE EMIT-UNSAID THEN
      endof
      T-SCOPE of
        UNSAID-SCOPE UNSAID
        s" <live-scope-" RSTR r PAY RNUM 62 EMIT1
      endof
      T-ATOM of r ATOM-REND endof
      \ A family applied to no arguments renders as its bare name, the spelling a
      \ signature uses: a bare family token reads back as `name<>`.
      T-PARAM of
        d QDEPTH-CAP < IF
           r PARAM-HEAD
           r PARAM>ARGC 0 > IF
              60 EMIT1  RPOL @ {: pol:n :}
              0 BEGIN dup r PARAM>ARGC < WHILE
                dup 0 > IF 44 EMIT1 THEN
                r over pol ARG-POL RPOL !  r over PARAM>ARG d 1+ 0 RECURSE
                1 +
              REPEAT drop  pol RPOL !  62 EMIT1
           THEN
        ELSE EMIT-UNSAID THEN
      endof
      EMIT-UNSAID
   endcase ;


: REND-TYPE ( n -- ) {: t:n :}
   OWN-LINE? IF [: t 0 0 QREND ;] LINE EXIT THEN
   t 0 0 QREND ;

\ Type T as a diagnostic spells it, in TEXT until TEXT is next written.
: TYPE-TEXT ( n -- str ) {: t:n :}
   1 DEST !  0 TEXT-LEN !  NAMES-RESET
   t REND-TYPE
   0 DEST !  TEXT TEXT-LEN @ >str ;
variable RSHOW-DST

: REND-COLLECT ( n -- )  0 RBN !  RBUF-ROW ;

: SHOW-LOCAL-TYPE ( str n -- ) {: name:str t:n :}
   DEST @ RSHOW-DST !
   0 DEST !
   s" inferred " RSTR
   name RSTR
   s" : " RSTR
   NAMES-RESET
   t REND-TYPE
   10 EMIT1
   RSHOW-DST @ DEST ! ;
: LOCSHOW-INSTALL ( -- ) [: SHOW-LOCAL-TYPE ;] is LOCSHOWXT ;
LOCSHOW-INSTALL

\ Only the expected and found rows show their tails, when either ends in a stale
\ tail: `R n` against `stale<R> n`. RNAMES passes name rows by their own rule.
: PAIR-TAILS? ( n -- bool ) {: s:n :}
   RNAMES @ 0 <> IF RES-FALSE EXIT THEN
   DEXP @ 0=  DACT @ 0=  or IF RES-FALSE EXIT THEN
   s DEXP @ =  s DACT @ =  or 0= IF RES-FALSE EXIT THEN
   DEXP @ ROW-TAIL STALE-ROW?  DACT @ ROW-TAIL STALE-ROW?  or ;

: DROW-TEXT ( n -- ) {: s :}  s REND-COLLECT  RBUF-TAIL @ {: t:n :}
   s PAIR-TAILS? {: pair:bool :}  RTAILS @ {: tails:n :}
   pair  t ISROW  and IF t RROW-INDEX ROW-NAME 32 EMIT1 THEN
   pair  tails 0=  and IF 1 RTAILS ! THEN
   RBN @ BEGIN dup 0 > WHILE 1 - dup cells RBUF-P @ + @ REND-TYPE 32 EMIT1 REPEAT drop
   tails RTAILS ! ;
: DROW ( n -- ) {: s :}
   OWN-LINE? IF [: s DROW-TEXT ;] LINE EXIT THEN
   s DROW-TEXT ;


: REND-PASS ( n n n n bool -- )
   {: din:n dout:n rin:n rout:n hasr:bool :}
   0 RQM !  NAMES-RESET  0 RVISIT !  RQD-PASS @ 1 + RQD-PASS !
   din 0 RROW-NAME  din DROW
   hasr IF  s" | " EMIT-STR  rin 1 RROW-NAME  rin DROW  THEN
   45 EMIT1  45 EMIT1
   dout 0 RPOS-INDEX {: lo:n :}
   lo 0 >= IF 32 EMIT1 lo ROW-NAME THEN
   dout REND-COLLECT
   RBN @ BEGIN dup 0 > WHILE 1 - 32 EMIT1 dup cells RBUF-P @ + @ REND-TYPE REPEAT drop
   hasr IF  s"  | " EMIT-STR  rout 1 RROW-NAME  rout DROW  THEN ;


\ Both passes write from the TEXT-LEN it is called with, after what the caller
\ wrote: the first records the row tails, the second writes them as RPOS-NAMED?
\ names them.
: REND-EFFECT ( n n n n bool -- str )
   {: din:n dout:n rin:n rout:n hasr:bool :}
   TEXT-LEN @ {: base:n :}
   1 DEST !  RPT CHAIN-CLEAR  0 RRESV !  1 RFACTS !
   1 RNAMES !  base TEXT-LEN !  din dout rin rout hasr REND-PASS
   2 RNAMES !  base TEXT-LEN !  din dout rin rout hasr REND-PASS
   0 RNAMES !  0 RFACTS !  0 DEST !  TEXT TEXT-LEN @ >str ;


: FACT-TAG ( str n -- ) {: s:str idx:n :}
   s EMIT-STR  32 EMIT1  idx ROW-NAME  32 EMIT1 ;


: VAR-FACT-TAG ( str n -- )
   {: s:str idx:n :}
   s EMIT-STR  32 EMIT1  idx VAR-NAME  32 EMIT1 ;

\ The type variable REND-EFFECT gave name index idx, -1 for a forall's name.
: SEEN-VAR ( n -- n ) {: idx:n :}
   0 BEGIN dup SEEN-HW @ < WHILE
      dup cells SEEN + @ 1 - idx = IF EXIT THEN
      1 +
   REPEAT drop -1 ;

: VAR-KIND-TAG ( n -- ) {: idx:n :}
   idx SEEN-VAR {: id:n :}
   id 0 < IF EXIT THEN
   id MEM-BYTES {: m:n :}
   m CELL = IF s" mem-cell" idx VAR-FACT-TAG THEN
   m 4 = IF s" mem-4" idx VAR-FACT-TAG THEN
   m 2 = IF s" mem-2" idx VAR-FACT-TAG THEN
   id RAW-CELL? IF s" raw-cell" idx VAR-FACT-TAG THEN
   id TVK@ KIND>TAG$ {: s:str :}
   s STR:LEN 0 = IF EXIT THEN
   s idx VAR-FACT-TAG ;

\ `noscope-held` is NS-HELD, `noscope` any other scope state. `nolinear` is the
\ stored restriction; `nolinear-copy`, `-drop`, `-local` and `-memory` a taint's reason.
: VAR-SCOPE-TAG ( n -- ) {: idx:n :}
   idx SEEN-VAR {: id:n :}
   id 0 < IF EXIT THEN
   id NSCOPE-OF NS-HELD = IF s" noscope-held" idx VAR-FACT-TAG
   ELSE id NSCOPE@ IF s" noscope" idx VAR-FACT-TAG THEN THEN
   id NLINEAR-WHY case
      0 of endof
      MD-LINEAR-TAINT of s" nolinear-copy" idx VAR-FACT-TAG endof
      MD-LINEAR-TAINT-DROP of s" nolinear-drop" idx VAR-FACT-TAG endof
      MD-LINEAR-TAINT-LOCAL of s" nolinear-local" idx VAR-FACT-TAG endof
      MD-LINEAR-MEMORY of s" nolinear-memory" idx VAR-FACT-TAG endof
      s" nolinear" idx VAR-FACT-TAG
   endcase ;

: ROW-SCOPE-TAG ( n -- ) {: idx:n :}
   idx 2 * cells RROW-P @ + @ NSCOPE@ IF
      s" noscope" idx 2 * 1 + cells RROW-P @ + @ FACT-TAG
   THEN ;

: ROW-KIND-TAG ( n -- ) {: idx:n :}
   idx 2 * cells RROW-P @ + @ TVK@ {: kind:n :}
   kind 0 = IF EXIT THEN
   kind KIND>TAG$ {: s:str :}
   s STR:LEN 0 = IF UNSAID-GAP UNSAID EXIT THEN
   s idx 2 * 1 + cells RROW-P @ + @ FACT-TAG ;

\ The first quotation whose block part is quotation q's, q when none before it is.
: RQUOT-FIRST ( n -- n ) {: q:n :}
   1 BEGIN dup q < WHILE
      dup RQUOT@ q RQUOT@ = IF EXIT THEN
      1 +
   REPEAT ;

\ `block N q` when quotation q's block part is a variable an earlier N's is.
: QUOT-BLOCK-TAG ( n -- ) {: q:n :}
   q RQUOT@ ISVAR 0= IF EXIT THEN
   q RQUOT-FIRST {: first:n :}
   first q = IF EXIT THEN
   s" block " EMIT-STR  first RNUM  32 EMIT1  q RNUM  32 EMIT1 ;

\ `cap q C` when a record saved quotation q's cap (QC-SAVED), C that cap without the mark.
: QUOT-CAP-TAG ( n -- ) {: q:n :}
   q RQUOT @ Q>CAP {: cap:n :}
   cap QC-SAVED and 0= IF EXIT THEN
   s" cap " EMIT-STR  q RNUM  32 EMIT1  cap QC-SAVED invert and RNUM  32 EMIT1 ;

\ The first quotation written that is term t, below nq; 0 for none.
: RQUOT-OF ( n n -- n ) {: t:n nq:n :}
   1 BEGIN dup nq < WHILE
      dup RQUOT @ PAY t PAY = IF EXIT THEN
      1 +
   REPEAT drop 0 ;
\ `flow q r o i`: flow k from quotation q to r, both with saved caps, o its owner's number, 0 or FLOW-LIMIT,
\ i its FLOW-INV bit; `runs q`: the word runs what stands at q.
: FLOW-TAG ( n n n -- ) {: q:n k:n nq:n :}
   k FLOW-OWNER FLOW-RAN = IF s" runs " EMIT-STR  q RNUM  32 EMIT1 EXIT THEN
   k FLOW-TO nq RQUOT-OF {: r:n :}
   r 0= IF EXIT THEN
   r RQUOT @ Q>CAP QC-SAVED and 0= IF EXIT THEN
   k FLOW-OWNER {: o:n :}
   s" flow " EMIT-STR  q RNUM  32 EMIT1  r RNUM  32 EMIT1
   o FLOW-LIMIT = IF 45 EMIT1  FLOW-LIMIT negate RNUM
   ELSE o 0 > IF o nq RQUOT-OF ELSE 0 THEN RNUM THEN  32 EMIT1
   k FLOW-ROLE@ FLOW-INV and RNUM  32 EMIT1 ;
\ Each flow from quotation q, the first written of its term, whose cap a record
\ saved.
: QUOT-FLOW-TAGS ( n n -- ) {: q:n nq:n :}
   q RQUOT @ {: t:n :}
   t Q>CAP QC-SAVED and 0= IF EXIT THEN
   t nq RQUOT-OF q <> IF EXIT THEN
   t 0 FLOW-HEAD BEGIN dup FLOW-BASE @ > WHILE
      1 -  q over nq FLOW-TAG  0 FLOW-NEXT
   REPEAT drop ;

\ `noblock q` when quotation q's block part is a flagged variable no earlier one's is.
: QUOT-NOBLOCK-TAG ( n -- ) {: q:n :}
   q RQUOT@ ISVAR 0= IF EXIT THEN
   q RQUOT-FIRST q <> IF EXIT THEN
   q RQUOT@ PAY NSCOPE@ 0= IF EXIT THEN
   s" noblock " EMIT-STR  q RNUM  32 EMIT1 ;

\ `runs-entry q` when quotation q may run the stated entry. A tag: in the effect,
\ `entry` is a program's own type.
: QUOT-ENTRY-TAG ( n -- ) {: q:n :}
   q RQUOT @ Q>FACTS CTL-ENTRY and 0= IF EXIT THEN
   s" runs-entry " EMIT-STR  q RNUM  32 EMIT1 ;

\ Facts text, `( E ) offset a mem-cell b noscope A nolinear a block 1 2 cap 1 130 flow 2 1 0 0 runs 1 noblock 1 runs-entry 1 `,
\ written from the TEXT-LEN it is called with: set `0 TEXT-LEN !` first for a fresh one.
: REND-FACTS ( n n n n bool -- str )
   {: din:n dout:n rin:n rout:n hasr:bool :}
   1 DEST !  s" ( " EMIT-STR
   din dout rin rout hasr REND-EFFECT drop
   1 DEST !  s"  ) " EMIT-STR
   0 BEGIN dup NLET @ < WHILE dup VAR-KIND-TAG 1 + REPEAT drop
   0 BEGIN dup NLET @ < WHILE dup VAR-SCOPE-TAG 1 + REPEAT drop
   0 BEGIN dup RROW-N @ < WHILE dup ROW-KIND-TAG 1 + REPEAT drop
   0 BEGIN dup RROW-N @ < WHILE dup ROW-SCOPE-TAG 1 + REPEAT drop
   RVISIT @ 1 + {: nq:n :}
   2 BEGIN dup nq < WHILE dup QUOT-BLOCK-TAG 1 + REPEAT drop
   1 BEGIN dup nq < WHILE dup QUOT-CAP-TAG 1 + REPEAT drop
   1 BEGIN dup nq < WHILE dup nq QUOT-FLOW-TAGS 1 + REPEAT drop
   1 BEGIN dup nq < WHILE dup QUOT-NOBLOCK-TAG 1 + REPEAT drop
   1 BEGIN dup nq < WHILE dup QUOT-ENTRY-TAG 1 + REPEAT drop
   0 DEST !  TEXT TEXT-LEN @ >str ;


\ Value record id's type entry text, `record ( F1 F2 -- ) TAGS`: the facts text
\ of an effect that takes the record's fields in order and gives nothing.
: RECORD-TEXT$ ( n -- str ) {: id:n :}
   FRESH MK-ROW {: r:n :}
   r id VREC-PUSH-FIELDS {: din:n :}
   0 TEXT-LEN !  1 DEST !  RECORD-HEAD$ EMIT-STR
   din r 0 0 RES-FALSE REND-FACTS {: t:str :}
   RQM @ 0 <> IF
      0 TEXT-LEN !  1 DEST !
      s" checker: facts text cannot say value record " EMIT-STR  id VREC-NAME$ EMIT-STR
      0 DEST !  TEXT TEXT-LEN @ >str EXIT-STATUS:INTERNAL die
   THEN
   t ;


: CTL-FLAG-TAG ( n n -- )
   {: ctl:n bit:n :}
   ctl 1 bit lshift and 0= IF EXIT THEN
   bit CTL-BIT>TAG$ {: s:str :}
   s STR:LEN 0 = IF EXIT THEN
   s EMIT-STR  32 EMIT1 ;


: CTL-THROWS-TAG ( n -- )
   {: ctl:n :}
   ctl CTL-THROW and 0= IF EXIT THEN
   s" throws " EMIT-STR  ctl XFER-DMASK RNUM  32 EMIT1  ctl XFER-RMASK RNUM  32 EMIT1 ;


\ checker.f NORET NONZERO n as the tag `nonzero D T U` appended at TEXT-LEN, D
\ the divisor, T the thrown and U the unsettled inputs' mask; 0 appends nothing.
: REND-NONZERO ( n -- str )
   {: n:n :}
   1 DEST !
   n 0 <> IF
      n NONZERO-UNPACK {: div:n thr:n unset:n :}
      s" nonzero " EMIT-STR  div RNUM  32 EMIT1  thr RNUM  32 EMIT1
      unset RNUM  32 EMIT1
   THEN
   0 DEST !  TEXT TEXT-LEN @ >str ;


\ N as the tag `passes N` appended at TEXT-LEN; 0 appends nothing.
: REND-PASSES ( n -- str )
   {: n:n :}
   1 DEST !
   n 0 <> IF s" passes " EMIT-STR  n RNUM  32 EMIT1 THEN
   0 DEST !  TEXT TEXT-LEN @ >str ;


\ N as the tag `reads N` appended at TEXT-LEN; a count below 1 appends nothing.
: REND-READS ( n -- str )
   {: n:n :}
   1 DEST !
   n 0 > IF s" reads " EMIT-STR  n RNUM  32 EMIT1 THEN
   0 DEST !  TEXT TEXT-LEN @ >str ;


: CTL-INTRINSIC-TAG ( n -- )
   {: ctl:n :}
   ctl CTL>INTRINSIC {: id:n :}
   id 0 = IF EXIT THEN
   id INTRINSIC-NAME$ {: s:str :}
   s STR:LEN 0 = IF UNSAID-GAP UNSAID EXIT THEN
   s" intrinsic " EMIT-STR  s EMIT-STR  32 EMIT1 ;


\ Control word n's tags for checker.f SIG-CTL-TAG, in bit order, appended at TEXT-LEN.
\ RQM: a bit XFER-PACK does not keep, an unnamed intrinsic id, masks without CTL-THROW.
: REND-CTL ( n -- str )
   {: ctl:n :}
   1 DEST !
   ctl XFER-FLAGS  ctl XFER-DMASK  ctl XFER-RMASK  XFER-PACK  ctl <> IF UNSAID-GAP UNSAID THEN
   ctl CTL-THROW and 0=  ctl XFER-DMASK ctl XFER-RMASK or 0 <>  and IF UNSAID-GAP UNSAID THEN
   ctl 0 CTL-FLAG-TAG
   ctl CTL-THROWS-TAG
   64 2 ?do
      i CTL-INTRINSIC-SHIFT = IF ctl CTL-INTRINSIC-TAG THEN
      ctl i CTL-FLAG-TAG
   loop
   0 DEST !  TEXT TEXT-LEN @ >str ;


\ A PE entry's flags as facts tags appended at TEXT-LEN; the PE-ACTIVE,
\ PE-TRUSTED-ONLY and PE-TOP-ONLY bits are facts a caller's check reads.
\ `primitive` (PE-ACTIVE) makes the read a primitive entry, whose tick is an
\ opaque xt: without it a text reads as the word's declaration, whose tick is
\ its quotation (`['] die`).
: REND-PE ( n -- str )
   {: flags:n :}
   1 DEST !
   flags PE-ACTIVE and 0 <> IF s" primitive " EMIT-STR THEN
   flags PE-TRUSTED-ONLY and 0 <> IF s" trusted-only " EMIT-STR THEN
   flags PE-TOP-ONLY and 0 <> IF s" top-only " EMIT-STR THEN
   0 DEST !  TEXT TEXT-LEN @ >str ;


\ A `parses:` declaration as a facts tag appended at TEXT-LEN, spelled as the declaration:
\ `parses N`, or `parses-through N ( E1 E2 )` for terminators T, each
\ followed by a blank; nothing for a count of -1.
: REND-PARSES ( n str -- str )
   {: cnt:n t:str :}
   1 DEST !
   cnt 0 >= IF
      t STR:LEN 0= IF s" parses " ELSE s" parses-through " THEN EMIT-STR
      cnt RNUM  32 EMIT1
      t STR:LEN 0 <> IF s" ( " EMIT-STR  t EMIT-STR  s" ) " EMIT-STR THEN
   THEN
   0 DEST !  TEXT TEXT-LEN @ >str ;


\ Record off instantiated: its data rows, its return rows (0 0 when it has
\ none) and whether it has them.
: RECORD-ROWS ( n -- n n n n bool )
   {: off:n :}
   off E-PTR E-INST-RESET  -1 EI-RENDERING !
   off E-PTR E-HASR@ 0 <> {: hasr:bool :}
   off E-PTR E-DIN@ E-INST  off E-PTR E-DOUT@ E-INST
   hasr IF off E-PTR E-RIN@ E-INST  off E-PTR E-ROUT@ E-INST ELSE 0 0 THEN
   hasr ;
\ Record off's facts text, appended at TEXT-LEN.
: REND-RECORD ( n -- str ) RECORD-ROWS REND-FACTS ;


\ Record off's effect as REND-EFFECT writes it, appended at TEXT-LEN.
: REND-RECORD-EFFECT ( n -- str ) RECORD-ROWS REND-EFFECT ;


\ A made word's record off as its facts text at TEXT-LEN: the rows, then its
\ made facts (REC-MADE@) as tags, in a word's own order: the two are compared.
: REND-MADE ( n -- str )
   {: off:n :}
   off REND-RECORD drop
   off REC-MADE@ {: ctl:n nz:n pass:n :}
   ctl REND-CTL drop
   nz REND-NONZERO drop
   pass REND-PASSES ;


\ `creates-effect ` and the facts text of created effect n, its record offset + 1,
\ appended at TEXT-LEN; 0 appends nothing. RQM keeps a cause set before it.
: REND-CREATES ( n -- str )
   {: n:n :}
   n 0= IF 0 DEST !  TEXT TEXT-LEN @ >str EXIT THEN
   RQM @ {: qm:n :}
   1 DEST !  s" creates-effect " EMIT-STR
   n 1 - REND-MADE
   qm 0 <> IF qm RQM ! THEN ;


\ `overload `, primitive entry k's effect and its tags, appended at TEXT-LEN;
\ checker.f SIG-TAGS reads the rest of the text as the primitive's next effect,
\ so the effect needs no `primitive`.
: REND-OVERLOAD ( n -- str )
   {: k:n :}
   1 DEST !  s" overload " EMIT-STR
   k PE-EFF@ REND-RECORD drop
   k PE-FLAGS@ PE-ACTIVE invert and REND-PE ;


\ FACTS-SAME?'s state for the quotations it runs; FACTS-CLEAN zeroes it, so
\ none outlives a call. FACTS-NEW is the parsed record, offset+1, 0 for none.
variable FACTS-REC   variable FACTS-MARK   variable FACTS-WAS   variable FACTS-NEW


\ Writes record off's facts text into TEXT from its start.
: FACTS-REND ( n -- )
   NEW  0 TEXT-LEN !  REND-RECORD drop ;

\ Whether record off's facts text says it, the text in TEXT from its start.
: FACTS-SAID-AT? ( n -- bool ) FACTS-REND  RQM @ 0= ;

\ Whether sym's newest record's facts text says it, as FACTS-SAID-AT?.
: FACTS-SAID? ( n -- bool ) USIG-NEWEST 1 -  FACTS-SAID-AT? ;


: FACTS-PARSE ( -- n n n n )
   RES-TRUE SIG-FACTS!
   [: TEXT TEXT-LEN @ >str PARSE-SIG-RAW ;] [: RES-FALSE SIG-FACTS! ;] finally ;


\ The record is built under symbol 0, as CREATED-RECORD-BUILD builds one, so no
\ lookup sees it; a row too deep to record is rejected before E-BUILD-EFFECT dies.
: FACTS-BUILD ( -- )
   NEW
   FACTS-PARSE {: din:n dout:n rin:n rout:n :}
   SGBAD @ 0 <>  SIG-UNRES @ 0 <>  or IF EXIT THEN
   TEXT TEXT-LEN @ >str din dout rin rout SGBAD-UNFIT!
   SGBAD @ 0 <> IF EXIT THEN
   0 CHECKER-REC-SYM !
   din dout rin rout SGHASR @ E-BUILD-EFFECT 1 + FACTS-NEW ! ;


\ The parse rejects a text by SGBAD or SIG-UNRES, never by a throw.
: FACTS-ANSWER ( -- bool )
   FACTS-BUILD
   FACTS-NEW @ 0= IF RES-FALSE EXIT THEN
   FACTS-REC @ E-PTR ER.CONTENT @  FACTS-NEW @ 1 - E-PTR ER.CONTENT @ E-CONTENT-SAME? ;


: FACTS-CLEAN ( -- )
   FACTS-MARK @ USIGS-RESTORE-END
   FACTS-WAS @ CHECKER-REC-SYM !
   SIGSCOPE-OFF  SGBAD-CLEAR  SIG-UNRES-CLEAR
   0 FACTS-REC !  0 FACTS-MARK !  0 FACTS-WAS !  0 FACTS-NEW ! ;


\ Whether record off, sym's, survives its facts text: rendered, parsed in the
\ symbol's package and built again, the same content. TEXT and TEXT-LEN keep the text.
: FACTS-SAME-AT? ( n n -- bool )
   {: sym:n off:n :}
   off FACTS-REND
   RQM @ 0 <> IF RES-FALSE EXIT THEN
   off FACTS-REC !  UEND @ FACTS-MARK !  CHECKER-REC-SYM @ FACTS-WAS !  0 FACTS-NEW !
   SGBAD-CLEAR  SIG-UNRES-CLEAR
   sym SYM-PKG$ SIGSCOPE!
   [: FACTS-ANSWER ;] [: FACTS-CLEAN ;] finally ;

\ Whether sym's newest record survives its facts text, as FACTS-SAME-AT?.
: FACTS-SAME? ( n -- bool ) {: sym:n :} sym  sym USIG-NEWEST 1 -  FACTS-SAME-AT? ;


\ Inputs from the base row's instantiation (BROW), outputs from DCUR.
: REND-SIG ( -- str )
   0 TEXT-LEN !  BROW @ DCUR @ 0 0 RES-FALSE REND-EFFECT ;

variable DSUGE  variable DSUGA


\ One pass of INFERRED-FROM: RROW-NAME names each row as in REND-EFFECT.
: JEFFECT-TEXT ( n n n n bool -- )
   {: din:n dout:n rin:n rout:n hasr:bool :}
   din 0 RROW-NAME  din DROW  s" -- " EMIT-STR  dout 0 RROW-NAME  dout DROW
   hasr IF
      s" | " EMIT-STR  rin 1 RROW-NAME  rin DROW  s" -- " EMIT-STR  rout 1 RROW-NAME  rout DROW
   THEN ;

: INFERRED-PASS ( n n -- )   \ input row to data row, then the return rows
   {: din:n dout:n :}
   0 RVISIT !
   din dout
   SGHASR @ IF SGRIN @ ELSE RBROW @ THEN
   RCUR @
   SGHASR @ JEFFECT-TEXT ;



\ The body's effect so far, input row to data row, in two passes that both
\ start from the letters already given, so its names follow the record's.
: INFERRED-FROM ( n n -- )
   {: din:n dout:n :}
   TEXT-LEN @ {: base:n :}  NAMES-MARK
   RPT CHAIN-CLEAR  0 RRESV !  1 RNAMES !  din dout INFERRED-PASS
   NAMES-BACK  base TEXT-LEN !  2 RNAMES !  din dout INFERRED-PASS
   0 RNAMES ! ;
: INFERRED-EFFECT ( n -- )   \ from the declared inputs to data row n
   {: dout:n :}
   SGSEEN @ IF SGIN @ ELSE BROW @ THEN dout INFERRED-FROM ;


\ The escape rejection's callable pair, held row and inferred effect, in the order
\ the record reads them, captured into TCAP before later tokens bind their rows.
\ TCAP is taken by the first capture. Its lengths are 0 until a capture, so a
\ reader reads nothing.
4096 constant TCAP-FIRST                  \ bytes of the first store
PERSISTED-TABLE-BASE TCAP-P
variable TCAP-CAP   0 TCAP-CAP !          \ bytes mapped at TCAP-P, 0 for none
variable TCAP-INF   variable TCAP-EXP   variable TCAP-ACT   variable TCAP-HELD
: TCAP ( -- ^u8 ) TCAP-P @ ;
: TCAP-EXP$ ( -- str ) TCAP TCAP-EXP @ >str ;
: TCAP-ACT$ ( -- str ) TCAP TCAP-EXP @ +  TCAP-ACT @ TCAP-EXP @ - >str ;
: TCAP-HELD$ ( -- str ) TCAP TCAP-ACT @ +  TCAP-HELD @ TCAP-ACT @ - >str SIG-RTRIM ;
: TCAP-INF$ ( -- str ) TCAP TCAP-HELD @ +  TCAP-INF @ TCAP-HELD @ - >str ;


: TCAP-ROW ( n -- )   \ a row: its tail's letter and cells
   {: x:n :}
   x ISVAR IF x REND-TYPE EXIT THEN
   \ DROW letters a side of a pair that shows its tails
   x PAIR-TAILS? 0= IF x QTAIL THEN
   x DROW ;


\ Each capture rewrites every byte a reader sees, so a grow keeps none.
: TCAP-ROOM ( n -- )
   {: need:n :}
   need TCAP-CAP @ <= IF EXIT THEN
   need TCAP-CAP @ 2 * max TCAP-FIRST max {: nc:n :}
   nc ARENA-ALLOC-BYTES {: next:^ :}
   TCAP-P @ TCAP-CAP @ ARENA-UNMAP
   next TCAP-P !  nc TCAP-CAP ! ;


: TAIL-CAPTURE ( -- )
   DEST @ {: dst:n :}  TEXT-LEN @ {: base:n :}  RQM @ {: qm:n :}
   1 DEST !  NAMES-RESET  DECLARED-NAMES
   -1 RTAILS !
   DF-EXP @ REND-TYPE 32 EMIT1  TEXT-LEN @ base - TCAP-EXP !
   DF-ACT @ REND-TYPE 32 EMIT1  TEXT-LEN @ base - TCAP-ACT !
   TAIL-SKOLEM UREC@ ROW-TAIL RROW-INDEX ROW-NAME  s"  would escape into " EMIT-STR
   TAIL-ROW UREC@ TCAP-ROW  TEXT-LEN @ base - TCAP-HELD !
   0 RTAILS !
   DCUR @ INFERRED-EFFECT  TEXT-LEN @ base - TCAP-INF !
   TCAP-INF @ TCAP-ROOM
   0 BEGIN dup TCAP-INF @ < WHILE
      dup base + TEXT + c@  over TCAP + c!  1 +
   REPEAT drop
   base TEXT-LEN !  qm RQM !  dst DEST ! ;


: TAIL-CAPTURE-INSTALL ( -- ) [: TAIL-CAPTURE ;] is TAIL-CAPTURE-XT ;
TAIL-CAPTURE-INSTALL

\ Match/construct reasons (docs/forth.md "Structures And Enums"): MDIAG's latched
\ code maps to a code, suggestion and prose. MD-NONEXH names
\ the missing variants from the latched (family, seen-bitset, count):
\ declaration-order tags index the family's contiguous variants.
variable MDV-I   variable MDV-F

\ A row pair's repair by depth, counted in cells.
: ROWS-DEPTHS ( -- )
   AT-PIN
   DEXP @ ROW-CELLS DSUGE !
   DACT @ ROW-CELLS DSUGA !
   ;AT-PIN ;


: ROWS-SUGGEST$ ( -- str )
   ROWS-DEPTHS
   DSUGA @ DSUGE @ > IF s" drop the extra value, or remove the word that pushes it" EXIT THEN
   DSUGA @ DSUGE @ < IF s" push the missing value before it is taken, or stop taking it" EXIT THEN
   s" change the body so the values it leaves have the types the signature declares" ;


: MD-CODE$ ( n -- str )
   case
      MD-FAM-UNKNOWN  of s" E-MATCH-UNKNOWN-FAMILY" endof
      MD-FAM-AMBIG    of s" E-USING-AMBIGUOUS" endof
      MD-FAM-KIND     of s" E-MATCH-FAMILY-KIND" endof
      MD-SCRUT        of s" E-MATCH-SCRUTINEE" endof
      MD-FAM-MISMATCH of s" E-MATCH-FAMILY-MISMATCH" endof
      MD-VAR-UNKNOWN  of s" E-MATCH-UNKNOWN-VARIANT" endof
      MD-VAR-DUP      of s" E-MATCH-DUPLICATE-VARIANT" endof
      MD-MISSING-OF   of s" E-MATCH-MISSING-OF" endof
      MD-NONEXH       of s" E-MATCH-NONEXHAUSTIVE" endof
      MD-STRAY        of s" E-MATCH-STRAY" endof
      MD-TRUNC        of s" E-MATCH-UNTERMINATED" endof
      MD-QUOT         of s" E-MATCH-QUOTATION" endof
      MD-OPEN-ARGS    of s" E-MATCH-OPEN-ARGS" endof
      MD-JOIN         of s" E-MATCH-BRANCH-JOIN" endof
      MD-CON-FAM      of s" E-CONSTRUCT-UNKNOWN-FAMILY" endof
      MD-CON-KIND     of s" E-CONSTRUCT-FAMILY-KIND" endof
      MD-CON-VAR      of s" E-CONSTRUCT-UNKNOWN-VARIANT" endof
      MD-CON-TRUNC    of s" E-CONSTRUCT-UNTERMINATED" endof
      MD-DIVBAR       of s" E-DIVERGENT-BARRIER" endof
      MD-EXEC-OPAQUE  of s" E-EXEC-OPAQUE-XT" endof
      MD-CATCH-OPAQUE of s" E-EXEC-OPAQUE-XT" endof
      MD-RAW-PTR      of s" E-RAW-CELL-PTR" endof
      MD-RAW-FAMILY   of s" E-MISMATCH" endof
      MD-NULL-PTR     of s" E-RAW-CELL-PTR" endof
      MD-DBASE-PTR    of s" E-RAW-CELL-PTR" endof
      MD-RAW-FIELD    of s" E-RAW-CELL-PTR" endof
      MD-RAW-EXEC     of s" E-RAW-CELL-PTR" endof
      MD-STALE-READ   of s" E-STALE-READ" endof
      MD-TOP-UNKNOWN  of s" E-STALE-READ" endof
      MD-TAIL-ESCAPE  of s" E-MISMATCH" endof
      MD-LIT-FIT      of s" E-MISMATCH" endof
      MD-ROW-CYCLE    of s" E-MISMATCH" endof
      MD-SCOPE-STORE  of s" E-SCOPED-STORAGE" endof
      MD-SCOPE-KIND   of s" E-SCOPE-TYPE" endof
      MD-C2-COPY      of s" E-C2-COPY" endof
      MD-C2-DROP      of s" E-C2-DROP" endof
      MD-C2-ESCAPE    of s" E-C2-SCOPE-ESCAPE" endof
      MD-C2-INIT-RECORD of s" E-C2-INIT-RECORD" endof
      MD-UNDERFLOW    of s" E-INPUT-UNDERFLOW" endof
      MD-RIGID-REGION of s" E-RIGID-REGION-MISMATCH" endof
      MD-RIGID-EXTENT of s" E-RIGID-EXTENT-MISMATCH" endof
      MD-RIGID-GEN    of s" E-RIGID-STALE-GENERATION" endof
      MD-RIGID-XDOM   of s" E-RIGID-DOMAIN-CONFUSION" endof
      MD-EFFECT-DEPTH of s" E-UNCHECKABLE" endof
      MD-RECURSE-SIG  of s" E-UNCHECKABLE" endof
      MD-RECURSE-DOES of s" E-UNCHECKABLE" endof
      MD-IS-UNKNOWN   of s" E-UNDEFINED" endof
      MD-LOCAL-ENDED  of s" E-UNDEFINED" endof
      MD-LOCAL-STRAY  of s" E-UNDEFINED" endof
      MD-LOCAL-UNBOUND of s" E-UNDEFINED" endof
      MD-IS-NOT-DEFER of s" E-NOT-DEFERRED" endof
      MD-IS-MISSING   of s" E-MISSING-NAME" endof
      MD-TYPE-FORM    of s" E-BAD-STORAGE" endof
      MD-TYPE-LINEAR  of s" E-BAD-STORAGE" endof
      MD-TYPE-QUOT    of s" E-BAD-STORAGE" endof
      MD-TYPE-WIDTH   of s" E-BAD-STORAGE" endof
      MD-TYPE-SCOPE   of s" E-BAD-STORAGE" endof
      MD-TYPE-MEMBER  of s" E-BAD-STORAGE" endof
      MD-STORED-LINEAR of s" E-CAST-LINEAR" endof
      MD-STORED-CLASS of s" E-CAST-CLASS" endof
      MD-IS-STORED    of s" E-CAST-LINEAR" endof
      MD-DIV-ZERO     of s" E-DIV-ZERO" endof
      MD-THROW-ZERO   of s" E-THROW-ZERO" endof
      MD-LINEAR-DROP  of s" E-LINEAR-DROP" endof
      MD-LINEAR-COPY  of s" E-LINEAR-COPY" endof
      MD-LINEAR-TAINT of s" E-LINEAR-COPY" endof
      MD-LINEAR-TAINT-DROP of s" E-LINEAR-DROP" endof
      MD-LINEAR-TAINT-LOCAL of s" E-LINEAR-LOCAL" endof
      MD-LINEAR-EFFECT of s" E-LINEAR-EFFECT" endof
      MD-LINEAR-MEMORY of s" E-LINEAR-MEMORY" endof
      MD-MEMORY-ARG   of s" E-LINEAR-MEMORY" endof
      MD-MEMORY-EMPTY of s" E-ZERO-WIDTH" endof
      MD-LOOP-DEPTH   of s" E-MISMATCH" endof
      MD-IF-DEPTH     of s" E-MISMATCH" endof
      MD-ARMS-DEPTH   of s" E-MISMATCH" endof
      MD-LOCAL-ESCAPE of s" E-LOCAL-ESCAPE" endof
      MD-BINDER-PLACE of s" E-BINDER-PLACE" endof
      MD-FINALLY-CLEANUP of s" E-FINALLY-CLEANUP" endof
      MD-CALLABLE-NARROW of s" E-CALLABLE-NARROW" endof
      MD-CALLABLE-CHOSEN of s" E-CALLABLE-NARROW" endof
      MD-RECORD-AT-LAYOUT of s" E-RECORD-AT-LAYOUT" endof
      MD-MEMBER-TOP of s" E-LAYOUT-VALUE" endof
      MD-CATCH-TOP  of s" E-LAYOUT-VALUE" endof
      MD-CATCH-LINEAR of s" E-LINEAR-DROP" endof
      MD-ONE-CELL   of s" E-MISMATCH" endof
      MD-OFF-STEP   of s" E-MISMATCH" endof
      MD-CELL-NARROW of s" E-MISMATCH" endof
      MD-WHOLE-CELL of s" E-MISMATCH" endof
      MD-RAW-NARROW of s" E-MISMATCH" endof
      MD-MOVED-LINEAR of s" E-LINEAR-COPY" endof
      MD-MEMORY-OPEN of s" E-MISMATCH" endof
      MD-LOCAL-OPEN of s" E-MISMATCH" endof
      MD-FACT-UNSTATED of s" E-MISMATCH" endof
      MD-FACT-INPUT of s" E-MISMATCH" endof
      MD-FACT-PASSED of s" E-MISMATCH" endof
      MD-INPUT-BACK of s" E-MISMATCH" endof
      MD-PASSED-BACK of s" E-MISMATCH" endof
      MD-LOOP-HAND of s" E-MISMATCH" endof
      MD-LOOP-BACK of s" E-MISMATCH" endof
      MD-FACT-EXTRA of s" E-MISMATCH" endof
      MD-FACT-ENTRY of s" E-MISMATCH" endof
      MD-CONSTRUCT-WIDE of s" E-CONSTRUCT-WIDE" endof
      MD-C2-BINDER    of s" E-C2-BINDER" endof
      MD-C2-RECORDS-BINDER of s" E-C2-BINDER" endof
      MD-C2-CHILD-BINDER of s" E-C2-BINDER" endof
      MD-C2-FIELD-BINDER of s" E-C2-BINDER" endof
      MD-C2-ROOT-BINDER of s" E-C2-BINDER" endof
      MD-C2-ROOT-INIT of s" E-MISMATCH" endof
      MD-FIELD-NAME   of s" E-MISSING-NAME" endof
      MD-C2-FIELD-UNKNOWN of s" E-UNKNOWN-FIELD" endof
      MD-CALLBACK-NOT-GENERIC of s" E-CALLBACK-NOT-GENERIC" endof
      MD-SCOPED-TICK  of s" E-UNSAFE" endof
      MD-DOES-UNMADE  of s" E-DOES-UNCREATED" endof
      MD-DOES-ENTRY   of s" E-ENTRY-AT-LOAD" endof
      MD-NO-LOOP      of s" E-NO-LOOP" endof
      MD-LOOP-CARRIED of s" E-LOOP-CARRIED" endof
      MD-LOOP-NARROWED of s" E-LOOP-CARRIED" endof
      MD-KEEP-CARRIED of s" E-LOOP-CARRIED" endof
      MD-LOOP-FACTS of s" E-LOOP-CARRIED" endof
      MD-INPUT-NARROWED of s" E-MISMATCH" endof
      MD-CLOSES-NOTHING of s" E-CONTROL-ORPHAN" endof
      MD-NO-CASE      of s" E-CONTROL-ORPHAN" endof
      MD-NO-OUTER-LOOP of s" E-NO-OUTER-LOOP" endof
      MD-LOOP-RDEPTH  of s" E-LOOP-RETURN-DEPTH" endof
      MD-ELSE-TWICE   of s" E-ELSE-TWICE" endof
      MD-EXIT-LOOP    of s" E-EXIT-IN-LOOP" endof
      MD-UNLOOP-JOIN  of s" E-UNLOOP-JOIN" endof
      MD-CF-OPEN      of s" E-CONTROL-OPEN" endof
      MD-DEPTH-WIDE   of s" E-DEPTH-WIDE" endof
      s" render: a reason with no code" EXIT-STATUS:INTERNAL die
   endcase ;


: TAIL-SUGGEST$ ( -- str )
   s" declare the callable `[ R -- S ]` from the word's input row, as in `( R [ R -- S ] -- S )`, or pass a callable whose output does not depend on the stack beneath it" ;


: MD-SUGGEST$ ( n -- str )
   case
      MD-NONEXH       of s" add a `variant OF ... ENDOF` arm for each missing variant" endof
      MD-VAR-DUP      of s" keep one `OF ... ENDOF` arm for this variant and delete the other" endof
      MD-VAR-UNKNOWN  of s" write a variant the family declares, spelled as its declaration spells it" endof
      MD-CON-VAR      of s" write a variant the family declares, spelled as its declaration spells it" endof
      MD-FAM-UNKNOWN  of s" name a family visible here: one of this package, a global one, one a `using` imports, or `PKG:family`" endof
      MD-FAM-AMBIG    of s" qualify the family as `PKG:family` with the package you mean" endof
      MD-CON-FAM      of s" name a family of this package after `construct`, or call another package's generated constructor, as `PKG-FAMILY:VARIANT`" endof
      MD-FAM-KIND     of s" name a `SUMTYPE` or `ENUM` family after `MATCH`" endof
      MD-CON-KIND     of s" name a `SUMTYPE` or `ENUM` family after `construct`" endof
      MD-SCRUT        of s" push the family's value so it is on top of the stack at `MATCH`" endof
      MD-FAM-MISMATCH of s" name the family of the value on top of the stack after `MATCH`" endof
      MD-QUOT         of s" move the `MATCH` into a named word with a declared effect and call that word in the quotation" endof
      MD-OPEN-ARGS    of s" give the value concrete family arguments in the signature, as `option<n>` instead of `option<a>`" endof
      MD-JOIN         of s" make every `OF` arm that continues leave the same stack types at its `ENDOF`" endof
      MD-MISSING-OF   of s" write `OF` after the variant, as `variant OF ... ENDOF`" endof
      MD-DIVBAR       of s" call the block collective where no control structure or quotation is open, so every thread of the block reaches it" endof
      MD-EXEC-OPAQUE  of s" `execute` a quotation parameter, a `defer` bound with `is`, or an xt fetched from a `TYPED-VARIABLE NAME [ in -- out ]` cell; call a declaration by name at top level" endof
      MD-CATCH-OPAQUE of s" `catch` a quotation parameter, a `defer` bound with `is`, or an xt fetched from a `TYPED-VARIABLE NAME [ in -- out ]` cell; call a declaration by name at top level" endof
      MD-RAW-PTR      of s" declare the cell that holds the address with `PTR-VARIABLE`, `PERSISTED-PTR-VARIABLE`, `TYPED-VARIABLE NAME ^t` or `TYPED-BUFFER NAME ^t`" endof
      MD-RAW-FAMILY   of s" keep the value in storage that names its type, `TYPED-VARIABLE NAME t` or `TYPED-BUFFER NAME t`; for `constant`, define a word that leaves it, `: NAME ( -- t ) ... ;`" endof
      MD-NULL-PTR     of s" read the value from the cell that holds it, not through `NULL-PTR`" endof
      MD-DBASE-PTR    of s" reach the cell through an accessor that names its pointee, as `( -- ^n )`, or take a pointer it holds with `ptr-field`" endof
      MD-RAW-EXEC     of s" declare the cell that holds the code as `TYPED-VARIABLE NAME [ in -- out ]`, a `TYPED-BUFFER` or `DYNAMIC-BUFFER` of `[ in -- out ]`, or a `defer` bound with `is`" endof
      MD-RAW-FIELD    of s" take `ptr-field` of a cell declared with `PTR-VARIABLE`, `PERSISTED-PTR-VARIABLE`, `TYPED-VARIABLE NAME ^t` or `TYPED-BUFFER NAME ^t`" endof
      MD-RIGID-REGION of s" pass a value of the allocation this position takes, or borrow again from that allocation" endof
      MD-RIGID-EXTENT of s" pass the value whose extent this position takes" endof
      MD-RIGID-GEN    of s" derive the index again after the mutation that outdated it" endof
      MD-RIGID-XDOM   of s" pass a region where a region is taken, an extent where an extent is, and a mutation generation where a generation is" endof
      MD-UNDERFLOW    of TOP-STEP @ IF s" push the cells the statement takes before it"
         ELSE DQIN @ 0= IF s" push the missing inputs before the call, or declare them in the signature"
         ELSE DQU @ 0 <> IF s" push the missing inputs before the call, or declare them in the quotation literal's signature"
         ELSE s" push the missing inputs before the call, or declare them in a signature after `[:`" THEN THEN THEN endof
      MD-STALE-READ   of s" bind the value to a local before the `catch` and read the local after it, or drop the cell; read a caught result where its code is 0: after `code 0<> if code throw then`" endof
      MD-TOP-UNKNOWN  of s" push the value while checking is on, or drop the cell" endof
      MD-TAIL-ESCAPE  of TAIL-SUGGEST$ endof
      MD-LIT-FIT      of s" write a literal in the type's range, or declare a wider type" endof
      MD-ROW-CYCLE    of s" keep callables that run on this stack off it: move them aside with `>r` … `r>` around the call, or drop them first" endof
      MD-SCOPE-STORE  of s" keep the scoped value on the stack or in a local instead of storing it in memory" endof
      MD-SCOPE-KIND   of s" write the scope parameter only in a view type's scope slot, never as a value type" endof
      MD-C2-COPY      of s" move the exclusive value once, or lend it with `WITH-MUT-LOAN`, instead of copying it" endof
      MD-C2-DROP      of s" return the exclusive value or pass it to a word that consumes it instead of dropping it" endof
      MD-C2-ESCAPE    of s" return only values that do not depend on the owner or loan this operation opened" endof
      MD-C2-INIT-RECORD of s" pass a `STRUCTURE … DERIVE init` value made by its `MAKE`, with no linear, unique or open field" endof
      MD-EFFECT-DEPTH of DEPTH-SUGGEST$ endof
      MD-RECURSE-SIG  of s" declare the definition's stack effect after its name, as `: NAME ( n -- n )`" endof
      MD-RECURSE-DOES of s" move the recursion into a named word with a declared effect and call that word from the `does>` clause" endof
      MD-IS-UNKNOWN   of s" name a word declared with `defer` after `is`, as `PKG:NAME` or with its package imported by `using`" endof
      MD-LOCAL-ENDED  of s" read the local inside the `{:` block that binds it, and keep a value needed after the block on the stack" endof
      MD-LOCAL-STRAY  of s" append a built local between the `{:` and `:}` keywords of its group" endof
      MD-LOCAL-UNBOUND of s" read a built local by the index `EFFECT:LOCAL` answered, after the `:}` that binds it" endof
      MD-IS-NOT-DEFER of s" declare the target with `defer NAME ( in -- out )`, or name a deferred word after `is`" endof
      MD-IS-MISSING   of s" write the name of a deferred word after `is`" endof
      MD-TYPE-FORM    of s" write after `[type]` a type storage holds whose width is closed, as `n`, `u8`, a declared record or one open in its home region (`item<c>`), with no scope, quotation, linear value, atom, xt or width in it" endof
      MD-TYPE-LINEAR  of s" write after `[type]` a type with no linear value in it, and keep the linear value on the stack" endof
      MD-TYPE-QUOT    of s" declare a record with the quotation as a field and write `[type]` of the record" endof
      MD-TYPE-WIDTH   of s" give the type the arguments its width reads, as `item<n>`; only one its width does not read, as its home region, may stay open" endof
      MD-TYPE-SCOPE   of s" write after `[type]` a type with no view, loan or scope in it, and keep the scoped value on the stack" endof
      MD-TYPE-MEMBER  of s" make the member a pointer, as `^item<b>`, or give it the record's home region, the first type variable the type spells" endof
      MD-STORED-LINEAR of s" pass a type that holds no linear value where memory stores this type variable" endof
      MD-STORED-CLASS of s" pass a type that holds no atom and no width where memory stores this type variable" endof
      MD-IS-STORED    of s" declare the cell over the concrete type the callable stores, or install a callable whose type variable takes any type" endof
      MD-DIV-ZERO     of s" divide by a value that cannot be zero" endof
      MD-THROW-ZERO   of s" throw a nonzero code, as an error constant the package declares" endof
      MD-LINEAR-DROP  of s" pass the value to the word its package gives for consuming it instead of dropping it" endof
      MD-LINEAR-COPY  of s" use the value once and take another from its producer instead of copying it" endof
      MD-LINEAR-TAINT of s" use a linear value once and take another from its producer; a word that copies a value of open type takes no linear one" endof
      MD-LINEAR-TAINT-DROP of s" give a linear value to the word its package gives for consuming it; a word that drops a value of open type takes no linear one" endof
      MD-LINEAR-TAINT-LOCAL of s" keep a linear value on the stack; a word that binds a value of open type to a local takes no linear one" endof
      MD-LINEAR-EFFECT of s" call a word whose effect takes and returns that value equally, or pass a value that is not linear" endof
      MD-LINEAR-MEMORY of s" keep a linear value on the stack; a word that stores or fetches a value of open type takes no linear one" endof
      MD-MEMORY-ARG   of s" give the family arguments that hold no linear value and no `mut-view`, as `n`, or keep the value on the stack" endof
      MD-MEMORY-EMPTY of s" keep the zero-width value on the stack instead of `@` or `!` through a pointer" endof
      MD-LOOP-DEPTH   of ROWS-SUGGEST$ endof
      MD-IF-DEPTH     of ROWS-SUGGEST$ endof
      MD-ARMS-DEPTH   of ROWS-SUGGEST$ endof
      MD-LOCAL-ESCAPE of s" run the quotation within the block of the locals it reads, or have it take their values from the stack" endof
      MD-BINDER-PLACE of s" call the scope operation directly in the word that gives it its callback" endof
      MD-DEPTH-WIDE   of s" take the wide value apart first, with `MATCH` on concrete arguments or `UNMAKE`, or count the values another way" endof
      MD-LOOP-RDEPTH  of s" pop with `r>` in the loop body every cell it pushes with `>r`" endof
      MD-LOOP-CARRIED of s" make each pass leave the cells it carries with the types and facts it entered with, and keep a value that changes per pass in a variable" endof
      MD-LOOP-NARROWED of s" carry the quotation with the type it entered with, or give it the narrower type before the loop" endof
      MD-KEEP-CARRIED of s" install before the loop, or make the callable inside the pass" endof
      MD-LOOP-FACTS of s" start the loop with a quotation whose type states" endof
      MD-INPUT-NARROWED of s" narrow the input before the body runs it, or state the word's effect in a signature" endof
      MD-NO-LOOP      of s" write this word only inside a `do` or `?do` loop this definition opened and has not closed" endof
      MD-NO-OUTER-LOOP of s" write `i` for a single loop's index, and `j` only inside a `do` loop nested in another" endof
      MD-CLOSES-NOTHING of s" close each structure with its own word, innermost first: `then` for `if`, `until` or `repeat` for `begin`, `loop` for `do`, `endcase` for `case`, `;]` for `[:`" endof
      MD-NO-CASE      of s" write `of` only inside `case ... endcase`, after the previous arm's `endof`" endof
      MD-ELSE-TWICE   of s" nest another `if ... else ... then` inside the `else` arm for each further path" endof
      MD-EXIT-LOOP    of s" write `unloop` before `exit` once for each loop the `exit` leaves, or `leave` the loop and return after it" endof
      MD-UNLOOP-JOIN  of s" write `unloop` for the same loops on every path that meets here, or `exit` from each path right after its `unloop`" endof
      MD-CF-OPEN      of s" close every `if`, `do`, `begin`, `case` and `[:` before the `;`" endof
      MD-DOES-UNMADE  of s" call `create NAME` before `does>`, outside any IF, loop or quotation" endof
      MD-FINALLY-CLEANUP of s" put a cleanup of effect `[ -- ]` on top, as `[: body ;] [: cleanup ;] finally`" endof
      MD-CALLABLE-NARROW of s" store a callable whose effect works for every type the cell's effect names, or declare the cell's effect with the types this one takes" endof
      MD-CALLABLE-CHOSEN of s" install a quotation or word made in " endof
      MD-RECORD-AT-LAYOUT of s" index a `LAYOUT-BUFFER` or `TYPED-BUFFER` of the instantiated type, which steps by its storage size; a generic word gives the family a plain variable, which each call checks" endof
      MD-MEMBER-TOP of s" move the call inside a definition, which uses the receiver's layout" endof
      MD-CATCH-TOP  of s" move the catch inside a definition" endof
      MD-CATCH-LINEAR of s" open the handle inside the caught body" endof
      MD-ONE-CELL   of s" call it with a plain one-cell type (`n`, a pointer), or do the work in a word whose effect names" endof
      MD-MEMORY-OPEN of s" reach the fields through their accessors, or give its type variables concrete types" endof
      MD-LOCAL-OPEN of s" give its type variables concrete types in the effect, or take the value apart before binding it" endof
      MD-FACT-UNSTATED of s" state" endof
      MD-FACT-INPUT of s" state" endof
      MD-FACT-PASSED of s" state" endof
      MD-INPUT-BACK of s" state" endof
      MD-PASSED-BACK of s" state" endof
      MD-LOOP-HAND of s" state" endof
      MD-LOOP-BACK of s" state" endof
      MD-CONSTRUCT-WIDE of s" declare the widest variant over the type argument, or hold the argument through a one-cell `^`" endof
      MD-C2-BINDER    of s" declare the callback `forall<i inside [l,T],[ mut-view<p,i,a,init<i,T>> -- … ]>`, with `l` the view's scope and `T` the record" endof
      MD-C2-RECORDS-BINDER of s" declare the callback `forall<i inside [l,T],[ records<p,i,a,T> -- … ]>`, with `l` the view's scope and `T` the record" endof
      MD-C2-CHILD-BINDER of s" declare the callback `forall<j inside l,[ … ]>`, with `l` the parent view's scope" endof
      MD-C2-FIELD-BINDER of s" declare the callback `forall<j inside i,forall-region<c,[ mut-view<p,j,c,init<i,F>> -- … ]>>`, with `i` the view's scope and `F` the field's type" endof
      MD-C2-ROOT-BINDER of s" declare the callback `forall<p,forall-region<a,[ mut-view<p,p,C2-MEM:root<a>,u8> -- … ]>>`" endof
      MD-C2-ROOT-INIT of s" bind an owner only in a `WITH-INIT` over a `C2-MEM:root<a>` view, which `C2-MEM:WITH-MUT` lends and `WITH-MUT-LOAN` and `PREFIX` keep; seed any other view with a callback that takes its own region" endof
      MD-FIELD-NAME   of s" write the field after it, as `C2-MEM:WITH-FIELD first`" endof
      MD-C2-FIELD-UNKNOWN of s" name a field the record's `STRUCTURE` declares" endof
      MD-CALLBACK-NOT-GENERIC of s" pass a quotation written at the call whose types name no outer scope, or declare the parameter `forall<q,…>` too" endof
      s" close each `MATCH family` with `;MATCH` after its `variant OF ... ENDOF` arms, and write `construct family variant` with both operands" swap
   endcase ;


: MD-REASON$ ( n -- str )
   case
      MD-FAM-UNKNOWN  of s" bad match: unknown type family" endof
      MD-FAM-AMBIG    of s" bad match: ambiguous type family" endof
      MD-FAM-KIND     of s" bad match: family is not a sum or enum" endof
      MD-SCRUT        of s" bad match: expected sum or enum value on stack" endof
      MD-FAM-MISMATCH of s" bad match: family mismatch" endof
      MD-VAR-UNKNOWN  of s" bad match: unknown variant" endof
      MD-VAR-DUP      of s" bad match: duplicate variant" endof
      MD-MISSING-OF   of s" bad match: variant token must be followed by OF" endof
      MD-NONEXH       of s" bad match: missing variants:" endof
      MD-STRAY        of s" bad match: misplaced match token" endof
      MD-TRUNC        of s" bad match: unterminated match" endof
      MD-QUOT         of s" bad match: quotation rows cannot carry a scrutinee" endof
      MD-OPEN-ARGS    of s" bad match: scrutinee type arguments are unresolved" endof
      MD-JOIN         of s" bad match: branch output mismatch" endof
      MD-CON-FAM      of s" bad construct: family not declared in the active package" endof
      MD-CON-KIND     of s" bad construct: family is not a sum or enum" endof
      MD-CON-VAR      of s" bad construct: unknown variant" endof
      MD-CON-TRUNC    of s" bad construct: missing family or variant token" endof
      MD-DIVBAR       of s" divergent barrier: block collective requires block-uniform control" endof
      MD-EXEC-OPAQUE  of s" execute: opaque xt of unknown provenance (fetched from untyped memory, or ticked from a primitive, a declaration or a word with no stack effect)" endof
      MD-CATCH-OPAQUE of s" catch: opaque xt of unknown provenance (fetched from untyped memory, or ticked from a primitive, a declaration or a word with no stack effect)" endof
      MD-RAW-PTR      of s" raw storage cell: a pointer cannot be stored in or fetched from an undeclared cell" endof
      MD-RAW-FAMILY   of s" raw storage cell: an undeclared cell holds only a plain number, flag or character, never a nominal value" endof
      MD-NULL-PTR     of s" null address: nothing is read through NULL-PTR, so it is never a nominal type and never the address of one" endof
      MD-DBASE-PTR    of s" base address: a cell reached from a pointer computed off NULL-PTR, or from the engine's DATA base, holds a plain value at every pointee depth, never a nominal type or a pointer" endof
      MD-RAW-FIELD    of s" ptr-field: base is an undeclared raw storage cell, not a declared pointer cell" endof
      MD-RAW-EXEC     of s" raw storage cell: an undeclared cell cannot hold an execution token / a quotation" endof
      MD-STALE-READ   of s" stale cell: this reads a cell `catch` left stale (a throw path of the caught body may have overwritten it)" endof
      MD-TOP-UNKNOWN  of s" unknown cell: this reads a cell beneath the cells the interpret row knows (left before checking began)" endof
      MD-TAIL-ESCAPE  of s" callable row escape: a callable declared with an implicit input row cannot keep or name the stack it runs on" endof
      MD-LIT-FIT      of s" literal" endof
      MD-ROW-CYCLE    of s"  would make a stack row contain itself" endof
      MD-SCOPE-STORE  of s" scoped storage: ordinary memory cannot retain a scope dependency" endof
      MD-SCOPE-KIND   of s" scope parameter: a scope identity cannot stand in for a value type" endof
      MD-C2-COPY      of s" exclusive value copied" endof
      MD-C2-DROP      of s" exclusive value discarded" endof
      MD-C2-ESCAPE    of s" scoped value escapes its owner or loan" endof
      MD-C2-INIT-RECORD of s" the entry initializes a fixed-cell record, and this value is not one" endof
      MD-RIGID-REGION of s" rigid host: region mismatch (different allocation)" endof
      MD-RIGID-EXTENT of s" rigid host: extent mismatch (different bounds identity)" endof
      MD-RIGID-GEN    of s" rigid host: stale mutation generation" endof
      MD-RIGID-XDOM   of s" rigid host: identity domain confusion" endof
      MD-UNDERFLOW    of TOP-STEP @ IF s" input underflow: the statement takes more cells than the stack holds"
         ELSE DQIN @ 0= IF s" input underflow: the call takes more cells than the definition's declared inputs leave"
         ELSE DQU @ 0 <> IF s" input underflow: the call takes more cells than the quotation literal's declared inputs leave"
         ELSE s" input underflow: the call takes more cells than the quotation literal's inputs leave" THEN THEN THEN endof
      MD-EFFECT-DEPTH of DEPTH-REASON$ endof
      MD-RECURSE-SIG  of s" recursion needs a declared stack effect" endof
      MD-RECURSE-DOES of s" recurse in a does> clause would call the defining word" endof
      MD-IS-UNKNOWN   of s"  names no word" endof
      MD-LOCAL-ENDED  of s" reads built local" endof
      MD-LOCAL-STRAY  of s"  is a built local outside a `{:` group" endof
      MD-LOCAL-UNBOUND of s" reads built local" endof
      MD-IS-NOT-DEFER of s"  is not a deferred word" endof
      MD-IS-MISSING   of s" missing target word after is" endof
      MD-TYPE-FORM    of s" [type] names no type storage holds, of closed width and open in no scope" endof
      MD-TYPE-LINEAR  of s" [type] names a type that may hold a linear value, which storage does not hold" endof
      MD-TYPE-QUOT    of s" [type] spells a quotation, which is open in its rows" endof
      MD-TYPE-WIDTH   of s" [type] names a type whose width is open" endof
      MD-TYPE-SCOPE   of s" [type] names a type open in a scope, which storage does not hold" endof
      MD-TYPE-MEMBER  of s" [type] names a type that lives in its home region's memory and holds a member by value that names another type variable outside a pointer" endof
      MD-STORED-LINEAR of s" a stored type would hold a linear value" endof
      MD-STORED-CLASS of s" a stored type would hand out an atom or a width" endof
      MD-IS-STORED    of s" the callable takes only stored types where the cell takes any type" endof
      MD-DIV-ZERO     of s" zero divisor: a literal 0 divisor has no quotient" endof
      MD-THROW-ZERO   of s" zero throw code: 0 means no error, so `0 throw` always throws E-THROW-ZERO" endof
      MD-LINEAR-DROP  of s" a linear value is discarded here" endof
      MD-LINEAR-COPY  of s" a linear value is copied here" endof
      MD-LINEAR-TAINT of s" a value copied while its type was open turned out linear" endof
      MD-LINEAR-TAINT-DROP of s" a value dropped while its type was open turned out linear" endof
      MD-LINEAR-TAINT-LOCAL of s" a value bound to a local while its type was open turned out linear" endof
      MD-LINEAR-EFFECT of s" the called word copies or drops a value of a type that is linear here" endof
      MD-LINEAR-MEMORY of s" a value that may be linear cannot go through memory" endof
      MD-MEMORY-ARG   of s" a type argument of this value may be linear or exclusive, and memory holds neither" endof
      MD-MEMORY-EMPTY of s" a value of width 0 has nothing memory could hold" endof
      MD-LOOP-DEPTH   of s" the loop body changes the stack's depth" endof
      MD-IF-DEPTH     of s" the if arm changes the stack's depth" endof
      MD-ARMS-DEPTH   of s" the if and else arms leave different stack depths" endof
      MD-LOCAL-ESCAPE of s" a quotation that reads a local would outlive it: stored, kept, returned or held past the local's block" endof
      MD-BINDER-PLACE of s" a callback binder would sit outside a scope operation's callback input in the word's effect" endof
      MD-DEPTH-WIDE   of s" cannot count" endof
      MD-LOOP-RDEPTH  of s" the loop body changes the return stack's depth" endof
      MD-LOOP-CARRIED of s" the loop body leaves a carried cell different from the one it entered with" endof
      MD-LOOP-NARROWED of s" this pass narrows a quotation the body ran on any stack" endof
      MD-KEEP-CARRIED of s" the next pass installs in " endof
      MD-LOOP-FACTS of s" this pass leaves a quotation that does more than the one the loop started with" endof
      MD-INPUT-NARROWED of s" the body narrows an input quotation after running it on any stack" endof
      MD-NO-LOOP      of s" no loop is open here" endof
      MD-NO-OUTER-LOOP of s" no outer loop is open here" endof
      MD-CLOSES-NOTHING of s" this word closes nothing open here" endof
      MD-NO-CASE      of s" no case is open here" endof
      MD-ELSE-TWICE   of s" this if already has an else" endof
      MD-EXIT-LOOP    of s" exit inside a loop needs unloop first" endof
      MD-UNLOOP-JOIN  of s" the paths that meet here have unlooped different loops" endof
      MD-CF-OPEN      of s" a control structure is still open at the end of the definition" endof
      MD-DOES-UNMADE  of s" this definition reaches `does>` without creating a word" endof
      MD-FINALLY-CLEANUP of s" the cleanup `finally` runs must take and leave nothing" endof
      MD-CALLABLE-NARROW of s" the callable works on fewer types than the cell or defer it goes into holds" endof
      MD-CALLABLE-CHOSEN of s" chooses this callable's types, so it may not work for every type " endof
      MD-RECORD-AT-LAYOUT of s" `record-at` counts in cells of the record's declared layout, and this instance's storage size differs from it or is still open" endof
      MD-MEMBER-TOP of s" at top level the word runs with its declared layout, and the receiver's instance moves this member" endof
      MD-CATCH-TOP  of s" at top level a throw gives back the stack the caught body took, and this body leaves another" endof
      MD-CATCH-LINEAR of s" a throw out of the caught body loses the cells it took, and this body changes the stack" endof
      MD-ONE-CELL   of s"  is one cell" endof
      MD-OFF-STEP   of s"  is stepped by an offset" endof
      MD-CELL-NARROW of s"  is stored as one cell, because the word moves it through memory or places a member by its width" endof
      MD-WHOLE-CELL of s"  moves a whole cell at a time" endof
      MD-RAW-NARROW of s"  gives an undeclared cell, whose `@` and `!` move the whole cell, a narrower type" endof
      MD-MOVED-LINEAR of s"  is moved by stack words that may copy or drop it" endof
      MD-MEMORY-OPEN of s" a value whose width is open cannot go through memory" endof
      MD-LOCAL-OPEN of s" a local cannot hold a value whose width is open" endof
      MD-FACT-UNSTATED of s" this quotation does more than the type that keeps it states" endof
      MD-FACT-INPUT of s" the type that keeps this quotation hands it a quotation its input type does not allow" endof
      MD-FACT-PASSED of s" the type this quotation is passed as hands it a quotation its input type does not allow" endof
      MD-INPUT-BACK of s" the type that keeps this quotation hands it a quotation its input type does not allow" endof
      MD-PASSED-BACK of s" the type this quotation is passed as hands it a quotation its input type does not allow" endof
      MD-LOOP-HAND of s" the type the loop started with hands this quotation a quotation its input type does not allow" endof
      MD-LOOP-BACK of s" the type the loop started with hands this quotation a quotation its input type does not allow" endof
      MD-CONSTRUCT-WIDE of s" the variant is wider than the declared widest variant once its type argument is filled in" endof
      MD-C2-BINDER    of s" the callback's binder does not fit this entry's scope and record" endof
      MD-C2-RECORDS-BINDER of s" the callback's binder does not fit this entry's scope and record" endof
      MD-C2-CHILD-BINDER of s" the callback's binder does not fit the scope this entry lends inside" endof
      MD-C2-FIELD-BINDER of s" the callback's binder does not fit the scope and field region this entry lends" endof
      MD-C2-ROOT-BINDER of s" the callback's binder does not fit the scope and region this entry opens" endof
      MD-C2-ROOT-INIT of s" the callback takes a `C2-MEM:root<a>` view, and the view given has another region" endof
      MD-FIELD-NAME   of s" `C2-MEM:WITH-FIELD` names the field it lends, and the definition ends first" endof
      MD-C2-FIELD-UNKNOWN of s" the record has no field of this name" endof
      MD-CALLBACK-NOT-GENERIC of s" the callback must work for every scope, and this one names an outer scope" endof
      MD-SCOPED-TICK  of s"  is a scoped entry, which only a direct call may reach" endof
      s" render: a reason with no message" EXIT-STATUS:INTERNAL die
   endcase ;

\ A reason's label: a few words under its token.
: MD-LABEL$ ( n -- str )
   case
      MD-SCOPE-STORE  of s" scoped value in memory" endof
      MD-LINEAR-MEMORY of s" linear value in memory" endof
      MD-MEMORY-ARG   of s" type argument may be linear" endof
      MD-MEMORY-EMPTY of s" zero-width value" endof
      MD-FAM-UNKNOWN  of s" names no visible family" endof
      MD-FAM-AMBIG    of s" names a family two used packages make public" endof
      MD-FAM-KIND     of s" family of another kind" endof
      MD-SCRUT        of s" no matchable value on top" endof
      MD-FAM-MISMATCH of s" top value of another family" endof
      MD-VAR-UNKNOWN  of s" not a variant of the family" endof
      MD-VAR-DUP      of s" variant already has an arm" endof
      MD-MISSING-OF   of s" in place of `OF`" endof
      MD-NONEXH       of s" some variants have no arm" endof
      MD-STRAY        of s" innermost is no `MATCH`" endof
      MD-TRUNC        of s" ends with a `MATCH` open" endof
      MD-QUOT         of s" inside a quotation" endof
      MD-OPEN-ARGS    of s" arguments not concrete" endof
      MD-JOIN         of s" arms leave different types" endof
      MD-CON-FAM      of s" no family of this package" endof
      MD-CON-KIND     of s" family of another kind" endof
      MD-CON-VAR      of s" not a variant of the family" endof
      MD-CON-TRUNC    of s" ends before both operands" endof
      MD-DIVBAR       of s" not reached by every thread" endof
      MD-EXEC-OPAQUE  of s" runs an xt of unknown type" endof
      MD-CATCH-OPAQUE of s" catches an xt of unknown type" endof
      MD-RIGID-REGION of s" value from another allocation" endof
      MD-RIGID-EXTENT of s" value of another extent" endof
      MD-RIGID-GEN    of s" generation from before a mutation" endof
      MD-RIGID-XDOM   of s" identity of another domain" endof
      MD-RAW-PTR      of s" pointer through an untyped cell" endof
      MD-RAW-FAMILY   of s" nominal value through an untyped cell" endof
      MD-RAW-FIELD    of s" field of an undeclared cell" endof
      MD-UNDERFLOW    of TOP-STEP @ IF s" reaches below the stack"
         ELSE DQIN @ 0 <> IF s" reaches below the quotation literal's inputs" ELSE s" reaches below the inputs" THEN THEN endof
      MD-NULL-PTR     of s" reaches through `NULL-PTR`" endof
      MD-DBASE-PTR    of s" reaches through a base address" endof
      MD-RAW-EXEC     of s" code through an untyped cell" endof
      MD-STALE-READ   of s" cell stale after `catch`" endof
      MD-SCOPE-KIND   of s" scope used as a value type" endof
      MD-C2-COPY      of s" second reference made" endof
      MD-C2-DROP      of s" only reference dropped" endof
      MD-C2-ESCAPE    of s" result outlives its scope" endof
      MD-EFFECT-DEPTH of s" too many nested levels" endof
      MD-TOP-UNKNOWN  of s" cell from before checking" endof
      MD-TAIL-ESCAPE  of s" row escapes the callable" endof
      MD-LIT-FIT      of s" out of the type's range" endof
      MD-ROW-CYCLE    of s" row would contain itself" endof
      MD-IS-UNKNOWN   of s" not found" endof
      MD-LOCAL-ENDED  of s" local past its block" endof
      MD-LOCAL-STRAY  of s" outside a `{:` group" endof
      MD-LOCAL-UNBOUND of s" no group bound it before" endof
      MD-IS-NOT-DEFER of s" declared without `defer`" endof
      MD-IS-MISSING   of s" no name after it" endof
      MD-TYPE-FORM    of s" needs a storable type of closed width, open in no scope" endof
      MD-TYPE-LINEAR  of s" may hold a linear value" endof
      MD-TYPE-QUOT    of s" open quotation" endof
      MD-TYPE-WIDTH   of s" width open" endof
      MD-TYPE-SCOPE   of s" open in a scope" endof
      MD-TYPE-MEMBER  of s" member outside its home region" endof
      MD-STORED-LINEAR of s" linear type for a stored variable" endof
      MD-STORED-CLASS of s" atom or width for a stored variable" endof
      MD-IS-STORED    of s" takes only storable types" endof
      MD-DIV-ZERO     of s" divides by literal 0" endof
      MD-THROW-ZERO   of s" throws code 0" endof
      MD-FINALLY-CLEANUP of s" cleanup not stack-neutral" endof
      MD-CALLABLE-NARROW of s" callable narrower than the cell" endof
      MD-CALLABLE-CHOSEN of s" typed by the caller" endof
      MD-RECORD-AT-LAYOUT of s" storage size differs or is open" endof
      MD-MEMBER-TOP of s" runs with its declared layout" endof
      MD-CATCH-TOP  of s" changes the stack at top level" endof
      MD-CATCH-LINEAR of s" may lose a linear value" endof
      MD-ONE-CELL   of s" takes one cell" endof
      MD-OFF-STEP   of s" steps by an offset" endof
      MD-CELL-NARROW of s" stores it as one cell" endof
      MD-WHOLE-CELL of s" moves a whole cell" endof
      MD-RAW-NARROW of s" narrower than the cell" endof
      MD-MOVED-LINEAR of s" may copy a linear value" endof
      MD-MEMORY-OPEN of s" open width in memory" endof
      MD-LOCAL-OPEN of s" open width in a local" endof
      MD-FACT-UNSTATED of s" kept here" endof
      MD-FACT-INPUT of s" kept here" endof
      MD-FACT-PASSED of s" passed here" endof
      MD-INPUT-BACK of s" kept here" endof
      MD-PASSED-BACK of s" passed here" endof
      MD-LOOP-HAND of s" the next pass takes it as the loop's start type" endof
      MD-LOOP-BACK of s" the next pass takes it as the loop's start type" endof
      MD-FACT-EXTRA of s" the type must match here" endof
      MD-FACT-ENTRY of s" the type must match here" endof
      MD-CONSTRUCT-WIDE of s" variant wider than declared" endof
      MD-LINEAR-DROP  of s" linear value dropped" endof
      MD-LINEAR-COPY  of s" linear value copied" endof
      MD-LINEAR-TAINT of s" copied before its type was known" endof
      MD-LINEAR-TAINT-DROP of s" dropped before its type was known" endof
      MD-LINEAR-TAINT-LOCAL of s" bound to a local before its type was known" endof
      MD-LINEAR-EFFECT of s" binds a linear type" endof
      MD-C2-BINDER    of s" binder does not fit this entry" endof
      MD-C2-RECORDS-BINDER of s" binder does not fit this entry" endof
      MD-C2-CHILD-BINDER of s" binder does not fit this entry" endof
      MD-C2-FIELD-BINDER of s" binder does not fit this entry" endof
      MD-C2-ROOT-BINDER of s" binder does not fit this entry" endof
      MD-C2-ROOT-INIT of s" view not lent by `WITH-MUT`" endof
      MD-FIELD-NAME   of s" no field name" endof
      MD-CALLBACK-NOT-GENERIC of s" callback bound to an outer scope" endof
      MD-SCOPED-TICK  of s" scoped entry" endof
      MD-C2-INIT-RECORD of s" not an initializable record" endof
      MD-C2-FIELD-UNKNOWN of s" no such field" endof
      MD-LOOP-DEPTH   of s" depth unlike the loop's start" endof
      MD-LOOP-RDEPTH  of s" return depth unlike the start" endof
      MD-LOOP-CARRIED of s" carried cell changed" endof
      MD-LOOP-NARROWED of s" the next pass runs the narrower quotation" endof
      MD-KEEP-CARRIED of s" the next pass installs it" endof
      MD-LOOP-FACTS of s" the next pass takes it" endof
      MD-INPUT-NARROWED of s" callers would pass the narrower quotation" endof
      MD-NO-LOOP      of s" no open `do` in this body" endof
      MD-NO-OUTER-LOOP of s" fewer than two loops open" endof
      MD-CLOSES-NOTHING of s" does not close the innermost" endof
      MD-NO-CASE      of s" innermost is no `case`" endof
      MD-ELSE-TWICE   of s" second `else`" endof
      MD-EXIT-LOOP    of s" loop still open" endof
      MD-UNLOOP-JOIN  of s" paths disagree on `unloop`" endof
      MD-CF-OPEN      of s" ends with a structure open" endof
      MD-DOES-UNMADE  of s" `does>` needs a word this definition creates" endof
      MD-DOES-ENTRY   of s" ends a clause that may run the entry" endof
      MD-RECURSE-SIG  of s" no effect to call" endof
      MD-RECURSE-DOES of s" inside a `does>` clause" endof
      MD-IF-DEPTH     of s" arm ends at another depth" endof
      MD-ARMS-DEPTH   of s" arms end at other depths" endof
      MD-LOCAL-ESCAPE of s" quotation outlives its locals" endof
      MD-BINDER-PLACE of s" binder outside a callback" endof
      MD-DEPTH-WIDE   of s" row with a wide or open value" endof
      s" render: a reason with no label" EXIT-STATUS:INTERNAL die
   endcase ;


: MDIAG-MISSING-WALK ( bool -- ) {: json:bool :}   \ unseen variant tails, space-led
   MDIAG-FAM @ TFAM-VAR-START@ {: vstart:n :}
   0 MDV-I !  0 MDV-F !
   BEGIN MDV-I @ MDIAG-VCNT @ < WHILE
      MDIAG-SEEN @ MDV-I @ MSEEN-GET 0= IF
         json MDV-F @ 0= and 0= IF s"  " EMIT-STR THEN
         vstart MDV-I @ + SUMV-NAME$ EMIT-STR
         -1 MDV-F !
      THEN
      MDV-I @ 1 + MDV-I !
   REPEAT ;


: MDIAG-MISSING-PROSE ( -- )
   0 0= 0= MDIAG-MISSING-WALK ;

: MDIAG-UF-COUNTS ( -- )
   s"  (needs " EMIT-STR  MDIAG-NEED @ EMIT-U
   s" , has " EMIT-STR  MDIAG-HAVE @ EMIT-U  s" )" EMIT-STR ;

\ The literal that does not fit and its type's range, after the reason's
\ `literal`: `300` does not fit `u8` (`0`..`255`).
: LIT-FIT-COUNTS ( -- )
   s"  `" EMIT-STR  MDIAG-LITV @ EMIT-N
   s" ` does not fit `" EMIT-STR  MDIAG-LITT @ CT-NAME$ EMIT-STR
   s" ` (`0`..`" EMIT-STR  MDIAG-LITT @ LIT-HI EMIT-U  s" `)" EMIT-STR ;

\ The ended local's index, after the reason's `reads built local`.
: LOCAL-ENDED-COUNTS ( -- )
   s"  " EMIT-STR  MDIAG-LOCAL @ EMIT-U
   s" , whose `{:` block has ended" EMIT-STR ;

\ The unbound local's index, after the reason's `reads built local`.
: LOCAL-UNBOUND-COUNTS ( -- )
   s"  " EMIT-STR  MDIAG-LOCAL @ EMIT-N
   s" , which no `{:` group bound before it" EMIT-STR ;

\ The call a literal 0 reached, as written, and the input it reached, after the
\ reason's prose: `NAME` divides by its top input, or its input J below the top.
: ZERO-COUNTS ( -- )
   s" ; `" EMIT-STR  FAILTK FAILTU @ >str EMIT-STR
   MDIAG @ MD-DIV-ZERO = IF s" ` divides by its " ELSE s" ` throws its " THEN EMIT-STR
   MDIAG-ZIN @ 0= IF s" top input" EMIT-STR EXIT THEN
   s" input " EMIT-STR  MDIAG-ZIN @ EMIT-U  s"  below the top" EMIT-STR ;

\ The wide value `depth` or `.s` met and its cells, or that they are not known
\ where its width is open, after the reason's `cannot count`.
: DEPTH-WIDE-COUNTS ( -- )
   AT-PIN
   s"  `" EMIT-STR  MDIAG-WIDE @ REND-TYPE
   MDIAG-OPEN @ IF
      s" `: it is one value, and how many cells it holds is not known here" EMIT-STR
   ELSE
      s" `: it is one value held in " EMIT-STR  MDIAG-WIDE @ T-WIDTH EMIT-U  s"  cells" EMIT-STR
   THEN
   ;AT-PIN ;

\ The declared type a one-cell variable met, a hidden cell named by its whole
\ type.
: CELL-TYPE ( -- n )
   MDIAG-CELL @ dup HIDDEN-PARAM? IF MK-LOGICAL THEN ;

\ The word whose effect made the one-cell or stepped variable, 0 for none known.
\ A deferred verdict prints after SIG-EFF-DROP dropped the checked definition's
\ own records, so there it knows none.
: CELL-VAR-SYM ( -- n )
   MDIAG-CELL-VAR @ TVO@ {: org:n :}
   org 0=  DVERD @ VERDICT-DEFERRED =  or IF 0 EXIT THEN
   org 1 - E-PTR ER.SYM @ ;

\ The variable and that word, before the reason's prose. With the word, the
\ variable is named by its own slot's letter in the word's effect.
: ONE-CELL-LEAD ( -- )
   MDIAG-CELL-VAR @ {: v:n :}
   CELL-VAR-SYM {: sym:n :}
   sym 0 <> IF v TVO@ v TVI@ E-REC-LETTER ELSE 0 THEN {: c:n :}
   s" `" EMIT-STR
   c 0 <> IF c >U8 EMIT1 ELSE AT-PIN  v MK-VAR REND-TYPE  ;AT-PIN THEN
   s" `" EMIT-STR
   c 0= IF EXIT THEN
   s"  in `" EMIT-STR  sym SYM-SPELLING$ EMIT-STR  s" `'s effect" EMIT-STR ;

\ The declared type a one-cell variable met, after the reason's prose: its
\ cells, or that it is a declared type where it fits one cell.
: ONE-CELL-COUNTS ( -- )
   AT-PIN
   CELL-TYPE {: t:n :}
   s" ; `" EMIT-STR  t REND-TYPE
   t T-WIDTH 1 > IF
      s" ` is " EMIT-STR  t T-WIDTH EMIT-U  s"  cells" EMIT-STR
   ELSE
      s" ` is a declared type, not a plain cell" EMIT-STR
   THEN
   ;AT-PIN ;

\ A cell-narrow rejection by a mark below a cell, which has texts of its own.
: MEM-BELOW? ( -- bool ) MDIAG @ MD-CELL-NARROW =  MDIAG-MEM @ CELL < and ;
: MEM-BELOW-REASON ( -- )
   s"  is stored in at least " EMIT-STR  MDIAG-MEM @ EMIT-U
   s"  bytes, because the word places a member by its width" EMIT-STR ;
: MEM-BELOW-LABEL ( -- )
   s" stores it in at least " EMIT-STR  MDIAG-MEM @ EMIT-U  s"  bytes" EMIT-STR ;

: CELL-NARROW-COUNTS ( -- )
   s" ; `" EMIT-STR  CELL-TYPE REND-TYPE  s" ` takes " EMIT-STR
   CELL-TYPE STORAGE-BYTE-W dup EMIT-U
   1 = IF s"  byte" ELSE s"  bytes" THEN EMIT-STR ;

: OFF-STEP-COUNTS ( -- )
   AT-PIN  s" ; `" EMIT-STR  CELL-TYPE REND-TYPE  s" ` is not a plain cell type" EMIT-STR  ;AT-PIN ;

: MOVED-LIN-COUNTS ( -- )
   AT-PIN  s" ; `" EMIT-STR  CELL-TYPE REND-TYPE  s" ` may hold a linear value" EMIT-STR  ;AT-PIN ;


\ Member k of layout term t, instantiated, k counted in declaration order.
: TYPE-MEMBER-AT ( n n -- n ) {: t:n k:n :}
   t TFAM-MEMBERS-XT {: row:n :}
   0 row R-RES BEGIN dup TAG S-PUSH = WHILE swap 1 + swap P>REST R-RES REPEAT drop
   {: n:n :}
   row R-RES  n 1 - k - 0 ?do P>REST R-RES loop P>TYPE ;

\ Names payload k of variant vid, if it has one, and true; else k less its payloads.
: VARIANT-MEMBER ( n n -- n bool ) {: vid:n k:n :}
   k vid SUMV-PAY-N < 0= IF k vid SUMV-PAY-N - RES-FALSE EXIT THEN
   s" variant " EMIT-STR  vid SUMV-NAME$ CODE-SPAN
   vid k SUMV-PAY-FIELD IF s"  field " EMIT-STR  PF-NAME$ CODE-SPAN ELSE drop THEN
   0 RES-TRUE ;

\ Names member k of family fam: a product's field, a sum's variant and field.
: MEMBER-NAME ( n n -- ) {: fam:n k:n :}
   fam TFAM-PRODUCT? IF
      s" field " EMIT-STR  fam TFAM-FLD-START@ k + PF-NAME$ CODE-SPAN EXIT
   THEN
   k 0 BEGIN dup fam TFAM-VAR-COUNT@ < WHILE
      fam TFAM-VAR-START@ over + rot VARIANT-MEMBER IF 2drop EXIT THEN
      swap 1 +
   REPEAT 2drop ;

\ The member a record holds by value: outside its home region for `[type]`, of
\ open width at `@` or `!`, or one that may hold a linear value.
: TYPE-MEMBER-COUNTS ( -- )
   MDIAG-CELL-VAR @ 1 < IF EXIT THEN
   MDIAG-CELL @ T-RES T-UNSTALE {: t:n :}
   MDIAG-CELL-VAR @ 1 - {: k:n :}
   s" ; " EMIT-STR  t PARAM>FAM k MEMBER-NAME
   AT-PIN  s"  holds `" EMIT-STR  t k TYPE-MEMBER-AT REND-TYPE  s" `" EMIT-STR  ;AT-PIN ;

\ The type variable an open-width member m holds by value, through the records
\ that hold it; 0 when none is reached.
: OPEN-VAR ( n -- n )
   T-RES T-UNSTALE
   BEGIN dup ISVAR 0= WHILE
      dup dup TFAM-MEMBERS-XT MEMBERS-OPEN nip
      dup 0 = IF 2drop drop 0 EXIT THEN
      1 - TYPE-MEMBER-AT T-RES T-UNSTALE nip
   REPEAT ;

\ The open-width value's type variable, 0 when none is reached.
: OPEN-CELL-VAR ( -- n )
   MDIAG-CELL-VAR @ 1 < IF 0 EXIT THEN
   MDIAG-CELL @ T-RES T-UNSTALE  MDIAG-CELL-VAR @ 1 - TYPE-MEMBER-AT OPEN-VAR ;

: LOCAL-OPEN-COUNTS ( -- )
   AT-PIN  OPEN-CELL-VAR {: v:n :}
   v 0 = IF ;AT-PIN EXIT THEN
   s" ; `" EMIT-STR  v REND-TYPE  s" ` leaves the width of `" EMIT-STR
   MDIAG-CELL @ REND-TYPE  s" ` open" EMIT-STR
   ;AT-PIN ;

\ What a reason carries after its prose, in text and JSON alike.
: MDIAG-COUNTS ( -- )
   MDIAG @ MD-TAIL-ESCAPE = IF s" ; held row " EMIT-STR
      TCAP-HELD$ EMIT-STR EXIT THEN
   MDIAG @ MD-LIT-FIT = IF LIT-FIT-COUNTS EXIT THEN
   MDIAG @ MD-LOCAL-ENDED = IF LOCAL-ENDED-COUNTS EXIT THEN
   MDIAG @ MD-LOCAL-UNBOUND = IF LOCAL-UNBOUND-COUNTS EXIT THEN
   MDIAG @ MD-DIV-ZERO =  MDIAG @ MD-THROW-ZERO = or IF ZERO-COUNTS EXIT THEN
   MDIAG @ MD-DEPTH-WIDE = IF DEPTH-WIDE-COUNTS EXIT THEN
   MDIAG @ MD-ONE-CELL = IF ONE-CELL-COUNTS EXIT THEN
   MDIAG @ MD-OFF-STEP = IF OFF-STEP-COUNTS EXIT THEN
   MDIAG @ MD-CELL-NARROW =  MDIAG @ MD-WHOLE-CELL = or  MDIAG @ MD-RAW-NARROW = or
   IF CELL-NARROW-COUNTS EXIT THEN
   MDIAG @ MD-MOVED-LINEAR =  MDIAG @ MD-CATCH-LINEAR = or IF MOVED-LIN-COUNTS EXIT THEN
   MDIAG @ MD-UNDERFLOW = IF MDIAG-UF-COUNTS EXIT THEN
   MDIAG @ MD-TYPE-MEMBER =  MDIAG @ MD-MEMORY-OPEN = or
   MDIAG @ MD-STORED-LINEAR = or  MDIAG @ MD-TYPE-LINEAR = or
   IF TYPE-MEMBER-COUNTS EXIT THEN
   MDIAG @ MD-LOCAL-OPEN = IF LOCAL-OPEN-COUNTS EXIT THEN
   MDIAG @ MD-EFFECT-DEPTH = IF DEPTH-COUNTS THEN ;

: IMM-WHY ( str -- n ) {: t:str :}
   t  t CHECKER-FIND-ACTIVE-SYM  BIND-IMM @ IMM-READS ;

: ENTRY-TOK? ( str -- bool )
   CHECKER-FIND-ACTIVE-SYM CHECKER-SYM-SOURCE CK-ENTRY-SYM @ = ;

: PIN-TOK$ ( -- str ) FAILTK FAILTU @ >str ;

: IMM-CODE$ ( -- str )
   PIN-TOK$ IMM-WHY IMM-ENTRY = IF s" E-ENTRY-AT-LOAD" EXIT THEN
   s" E-UNMODELED-IMMEDIATE" ;



: LOCALBAD-CODE$ ( -- str )
   s" E-BAD-LOCAL-SHAPE" ;


\ A locals group token that names no local states why in the message.
: LOCALBAD-GROUP? ( -- bool )
   LOCALBAD-KIND @ LOCALBAD-DASH =  LOCALBAD-KIND @ LOCALBAD-BAR =  or ;

\ A TRUSTED: body's quotation reading its definition's local.
: LOCALBAD-READ? ( -- bool )
   LOCALBAD-KIND @ LOCALBAD-READ = ;

: LOCALBAD-REASON$ ( -- str )
   LOCALBAD-KIND @ LOCALBAD-DASH = IF s" a locals group names only locals; the signature declares the outputs" EXIT THEN
   s" a locals group names only locals; Habu has no uninitialised locals" ;

\ A definition's signature, a local's type or a stored signature that does not
\ parse; SGBAD's state from the failed parse names the kind.
: SGBAD-CODE$ ( -- str )
   SGBAD-AMBIG? IF s" E-USING-AMBIGUOUS" EXIT THEN
   SGBAD-UNKNOWN? IF s" E-UNKNOWN-SIGNATURE-TYPE" EXIT THEN
   SGBAD-BAREPTR? IF s" E-BARE-PTR-SIGNATURE" EXIT THEN
   SGBAD-ARITY? IF s" E-WRONG-ARITY" EXIT THEN
   s" E-BAD-SIGNATURE" ;

\ The code, message, label, notes and help all name the one rejection REJECTION@
\ chose.
: DCODE ( -- str )
   REJECTION@ {: k:n :}
   k RF-IMM = IF IMM-CODE$ EXIT THEN
   k RF-UNDEF = IF s" E-UNDEFINED" EXIT THEN
   k RF-KEYWORD = IF s" E-UNDEFINED" EXIT THEN
   k RF-QUAL = IF s" E-BAD-QUALIFIED" EXIT THEN
   k RF-LOCAL = IF LOCALBAD-CODE$ EXIT THEN
   k RF-SIG = IF SGBAD-CODE$ EXIT THEN
   k RF-DEAD = IF s" E-DEAD-CODE" EXIT THEN
   k RF-NP = IF s" E-NONPARAMETRIC-EFFECT" EXIT THEN
   k RF-CAP = IF s" E-CAP-TRUSTED" EXIT THEN
   k RF-UNSAFE = IF s" E-UNSAFE" EXIT THEN
   k RF-LINLOCAL = IF s" E-LINEAR-LOCAL" EXIT THEN
   k RF-REASON = IF MDIAG @ MD-CODE$ EXIT THEN
   k RF-UNCHECKABLE = IF s" E-UNCHECKABLE" EXIT THEN
   k RF-MISMATCH = IF s" E-MISMATCH" EXIT THEN
   k RF-RETURN = IF s" E-RETURN-STACK" EXIT THEN
   s" render: a rejection with no code" EXIT-STATUS:INTERNAL die ;
: NM-SPAN ( -- str )
   NMOFF @ TADDR NMU @ >str ;
\ The return rows return_stack names, expected then actual: a rejected read's
\ or unify's (RSR-EXP), a quotation literal's own (RSBAD 3, 4), else the body's.
: RS-ROWS ( -- n n )
   RSR-EXP @ 0 <> IF RSR-EXP @ RSR-ACT @ EXIT THEN
   RSBAD @ 3 =  RSBAD @ 4 = or IF QRS-EXP @ QRS-ACT @ EXIT THEN
   SGHASR @ IF SGROUT @ ELSE RBROW @ THEN  RCUR @ ;

: RS-LABEL$ ( -- str )
   RSBAD @ 2 = IF s" reads below the definition's return cells" EXIT THEN
   RSBAD @ 3 = IF s" quotation's return row unbalanced" EXIT THEN
   RSBAD @ 4 = IF s" reads below the quotation's return cells" EXIT THEN
   RSBAD @ 5 = IF s" paths leave different return cells" EXIT THEN
   RSBAD @ 6 = IF s" back edge changes a return cell" EXIT THEN
   RSBAD @ 7 = IF s" takes other return cells" EXIT THEN
   RSBAD @ 8 = IF s" return cells differ from the declared ones" EXIT THEN
   s" return row unbalanced" ;

: ROWS-REJECTION? ( n -- bool )
   {: k:n :}
   k RF-MISMATCH =  k RF-REASON = or ;

\ DIAG-PRINT prints the rejection REJECTION@ names through REJECTION's parts, the
\ same calls giving prose and JSON. Rows in its text are rendered as they stood
\ at the pin (AT-PIN), without DROW's trailing space.

\ The kind the message, label, notes and help follow: a mismatch with no
\ captured pair has no rows to name.
: DKIND ( -- n )
   REJECTION@ {: k:n :}
   k RF-MISMATCH =  DEXP @ 0=  and IF RF-REJECTED EXIT THEN
   k ;

\ A pinned token where its source holds it: a top step's as the step read it,
\ a body's in the checked text. A closer past the text's end that no source
\ holds, as a checked string's, is the empty token at the text's end where that
\ is held, else FAILTK, the copy of its spelling.
: DIAG-TOKEN ( -- str )
   TOP-STEP @ IF TOK-SPELL-A @ TOK-SPELL-U @ >str EXIT THEN
   TBASE@ FAILB @ +  FAILE @ FAILB @ -  >str {: s:str :}
   FAILE @ TBLEN @ <=  s REJECTION:HELD?  or IF s EXIT THEN
   TBASE@ TBLEN @ +  0 >str {: e:str :}
   e REJECTION:HELD? IF e EXIT THEN
   FAILTK FAILTU @ >str ;
\ The token a local's annotation verdict rejects, in the local's token s.
: LOC-REJECTED$ ( str -- str ) {: s:str :}
   s STR:DATA  s LCOLON +  SGBAD-LOCAL @ +  SGBAD-U @ >str ;
\ The span the record places: a local's annotation verdict pins the local's
\ token, `name:type`, and places the token it rejects.
: DIAG-PLACE ( -- str )
   DIAG-TOKEN
   DKIND RF-SIG =  SGBAD-LOCAL @ 0 <>  and IF LOC-REJECTED$ THEN ;

: TOK-SPAN ( -- ) PIN-TOK$ CODE-SPAN ;
\ The pin is the closer of a body that walked no token.
: CLOSER-PINNED? ( -- bool )
   PIN-TOK$ s" ;" STR:=  PIN-TOK$ s" does>" STR:=  or ;

EXPORT CHECKER-RESOLVE:KEYWORD-ID
EXPORT CHECKER-RESOLVE:TOP-KEYWORD-ID
EXPORT CHECKER-RESOLVE:TOP-KEYWORD?
EXPORT CHECKER-RESOLVE:TOP-PARSER?
s" package" TOP-KEYWORD-ID constant KW-PACKAGE
s" public" TOP-KEYWORD-ID constant KW-PUBLIC
s" private" TOP-KEYWORD-ID constant KW-PRIVATE
s" global" TOP-KEYWORD-ID constant KW-GLOBAL
s" ;package" TOP-KEYWORD-ID constant KW-END-PACKAGE
s" host" TOP-KEYWORD-ID constant KW-HOST
s" target" TOP-KEYWORD-ID constant KW-TARGET
s" seal-package" TOP-KEYWORD-ID constant KW-SEAL
s" using" TOP-KEYWORD-ID constant KW-USING
s" ;using" TOP-KEYWORD-ID constant KW-END-USING
s" export" TOP-KEYWORD-ID constant KW-EXPORT
s" split-str" TOP-KEYWORD-ID constant KW-SPLIT-STR
s" :" TOP-KEYWORD-ID constant KW-COLON
s" kernel:" TOP-KEYWORD-ID constant KW-KERNEL
s" trusted:" TOP-KEYWORD-ID constant KW-TRUSTED
s" create" TOP-KEYWORD-ID constant KW-CREATE
s" variable" TOP-KEYWORD-ID constant KW-VARIABLE
s" constant" TOP-KEYWORD-ID constant KW-CONSTANT
s" defer" TOP-KEYWORD-ID constant KW-DEFER
s" cast:" TOP-KEYWORD-ID constant KW-CAST
s" linear:" TOP-KEYWORD-ID constant KW-LINEAR
s" immediate" TOP-KEYWORD-ID constant KW-IMMEDIATE
s" keep-call" TOP-KEYWORD-ID constant KW-KEEP-CALL

: STATE-SWITCH? ( str -- bool ) {: t:str :}
   t s" [" STR:=CI  t s" ]" STR:=CI or ;

: LOCALS-END? ( str -- bool ) s" :}" STR:= ;

: LOCALS-END-HELP ( -- )
   s" a locals list begins with `{:` and this `:}` closes none: delete it, or write `{:` where the list begins"
   EMIT-STR ;

: TRIM-SPACE ( -- )
   TEXT-LEN @ 0= IF EXIT THEN
   TEXT TEXT-LEN @ 1 - + c@ 32 = IF TEXT-LEN @ 1 - TEXT-LEN ! THEN ;

\ Row s as DROW writes it, or the word e for an empty row.
: ROW-OR ( n str -- ) {: s:n es:str :}
   TEXT-LEN @ {: at:n :}
   s DROW
   TEXT-LEN @ at = IF es EMIT-STR EXIT THEN
   TRIM-SPACE ;
: ROW-WORD ( n -- ) s" nothing" ROW-OR ;
: WANT-WORD ( n -- ) RS-WANT RSIDE !  ROW-WORD  RS-NONE RSIDE ! ;
: FOUND-WORD ( n -- ) RS-FOUND RSIDE !  ROW-WORD  RS-NONE RSIDE ! ;
: ROW-NOTE ( n -- ) s" (nothing)" ROW-OR ;

\ Runs q, a rejection showing rows e and a, 0 for none, with their hits counted
\ once at the pin for QTAILS?; q runs unpinned, as AT-PIN does not nest.
: ROWS-COUNTED ( n n [ -- ] -- ) {: e:n a:n q :}
   RHIT-BASE @ RLQ-BASE @ RLINE @ RLINE-MUTE @ {: hb:n qb:n on:n mute:n :}
   RROWS-HB @ RROWS-HN @ RROWS-QB @ RROWS-QN @ {: h0:n h1:n q0:n q1:n :}
   RHIT-N @ RHIT-BASE !  RLQ-N @ RLQ-BASE !  0 RLINE-MUTE !
   AT-PIN
   [: e 0 <> IF e DROW THEN  a 0 <> IF a DROW THEN ;] LINE-COUNT
   ;AT-PIN
   RHIT-BASE @ RROWS-HB !  RHIT-N @ RROWS-HN !
   RLQ-BASE @ RROWS-QB !  RLQ-N @ RROWS-QN !
   hb RHIT-BASE !  qb RLQ-BASE !  on RLINE !  mute RLINE-MUTE !
   q execute
   RROWS-HB @ RHIT-N !  RROWS-QB @ RLQ-N !
   h0 RROWS-HB !  h1 RROWS-HN !  q0 RROWS-QB !  q1 RROWS-QN ! ;

\ Primitive effect i's inputs, its variables named after the record's; the names
\ are given back, so every effect starts from the same ones.
: PE-INPUTS ( n -- ) {: i:n :}
   NLET @ RLETS @ RNAMED @ {: nlet:n lets:n named:n :}
   i PE-EFF@ E-PTR {: h:^ :}
   1 RFRESH !
   h E-INST-RESET  h E-DIN@ E-INST {: row:n :}
   [: row ROW-WORD ;] LINE
   0 RFRESH !
   nlet NLET !  lets RLETS !  named RNAMED ! ;

: SYM-EFFECT? ( n n -- bool ) {: i:n sym:n :}
   i PE-TAKES?  i PE-SYM@ sym =  and ;
: SYM-EFFECTS ( n -- n ) {: sym:n :}
   sym PRIM-FIRST-IDX dup 0= IF EXIT THEN
   0 swap 1 - BEGIN dup #PE @ < WHILE
      dup sym SYM-EFFECT? IF swap 1 + swap THEN
      1 +
   REPEAT drop ;

\ The start and length in TEXT of each input text TAKES-EFFECT kept.
SCRATCH{
TABLE-BASE TAKEN-P   variable TAKEN-CAP   variable TAKEN-N
}SCRATCH
: TAKEN-AT ( n -- ^n ) 2 * cells TAKEN-P @ + ;
: TAKEN$ ( n -- str ) TAKEN-AT {: ent:^ :}  TEXT ent @ +  ent cell+ @ >str ;
: TAKEN? ( n n -- bool ) {: at:n len:n :}
   0 BEGIN dup TAKEN-N @ < WHILE
      dup TAKEN$  TEXT at + len >str  STR:= IF drop RES-TRUE EXIT THEN
      1 +
   REPEAT drop RES-FALSE ;
: TAKEN+ ( n n -- ) {: at:n len:n :}
   TAKEN-P TAKEN-CAP TAKEN-N @ 1 + 2 ARENA-ENTRIES-ENSURE
   TAKEN-N @ TAKEN-AT {: ent:^ :}
   at ent !  len ent cell+ !
   TAKEN-N @ 1 + TAKEN-N ! ;

\ Effect i's inputs after ` or ` unless no effect was written, taken back when
\ an earlier effect wrote the same text.
: TAKES-EFFECT ( n -- ) {: i:n :}
   TEXT-LEN @ {: at:n :}
   TAKEN-N @ 0 <> IF s"  or " EMIT-STR THEN
   TEXT-LEN @ {: from:n :}
   i PE-INPUTS
   TEXT-LEN @ from - {: len:n :}
   from len TAKEN? IF at TEXT-LEN ! EXIT THEN
   from len TAKEN+ ;

\ Names the variables of the expected row, then of the found one, writing and
\ counting nothing, so a form list takes none of their letters.
: RECORD-NAMES ( -- )
   TEXT-LEN @ RQM @ RLINE-MUTE @ {: at:n qm:n mute:n :}
   1 RLINE-MUTE !
   DEXP @ 0 <> IF DEXP @ DROW THEN
   DACT @ 0 <> IF DACT @ DROW THEN
   mute RLINE-MUTE !  at TEXT-LEN !  qm RQM ! ;

\ What the pinned token takes: the expected row, or, when the token's word has
\ more than one effect, each effect's inputs in table order.
: TAKES-WORD ( -- )
   PIN-TOK$ CHECKER-FIND-ACTIVE-SYM {: sym:n :}
   sym SYM-EFFECTS 2 < IF DEXP @ WANT-WORD EXIT THEN
   RECORD-NAMES
   0 TAKEN-N !
   sym PRIM-FIRST-IDX 1 - BEGIN dup #PE @ < WHILE
      dup sym SYM-EFFECT? IF dup TAKES-EFFECT THEN
      1 +
   REPEAT drop ;

\ A signature as written, without its parentheses.
: SIG-BARE ( str -- str )
   SIG-TRIM {: s:str :}
   s STR:DATA {: a:^ :}  s STR:LEN {: u:n :}
   u 2 < IF s EXIT THEN
   a c@ 40 <>  a u + 1 - c@ 41 <>  or IF s EXIT THEN
   a 1 + u 2 - >str SIG-TRIM ;

: INFERRED ( n -- ) INFERRED-EFFECT TRIM-SPACE ;

\ The definer of the does> clause being reported, as written: DOES-NAME! sets it.
SCRATCH{
PTR-VARIABLE DOES-NA   variable DOES-NU
}SCRATCH

\ The body whose end is checked: a quotation literal, a colon definition's
\ name, or a does> clause's definer, as written.
: END-SUBJECT ( -- )
   DEND @ 1 = IF s" the quotation literal" EMIT-STR EXIT THEN
   CLAUSE-WALK @ 0= IF NM-SPAN EMIT-STR EXIT THEN
   s" the `does>` clause of " EMIT-STR
   DOES-NA @ DOES-NU @ >str EMIT-STR ;
: END-MESSAGE ( -- )
   [: END-SUBJECT  s"  ends with " EMIT-STR  DACT @ FOUND-WORD
      s"  on the stack; its signature promises " EMIT-STR  DEXP @ WANT-WORD ;] LINE ;
: MISMATCH-MESSAGE ( -- )
   DEND @ 0 <> IF END-MESSAGE EXIT THEN
   [: TOK-SPAN  s"  takes " EMIT-STR  TAKES-WORD
      s" ; the stack holds " EMIT-STR  DACT @ FOUND-WORD ;] LINE ;

: LOCAL-MESSAGE ( -- )
   LOCALBAD-GROUP? IF LOCALBAD-REASON$ EMIT-STR EXIT THEN
   LOCALBAD-READ? IF
      s" a TRUSTED: body's quotation cannot read its definition's local" EMIT-STR EXIT
   THEN
   s" a local cannot be bound inside a quotation" EMIT-STR ;

\ Names the local l whose annotation the verdict rejects.
: LOCAL-PHRASE ( str -- ) {: l:str :}
   l STR:LEN 0= IF EXIT THEN
   s"  in the annotation of local " EMIT-STR  l CODE-SPAN ;
\ The rejected token, then the local whose annotation holds it.
: SUBJECT-SPAN ( str str -- )   swap CODE-SPAN LOCAL-PHRASE ;
: ARITY-MESSAGE ( str str -- )
   s" type family " EMIT-STR  SUBJECT-SPAN
   s"  takes " EMIT-STR  SGBAD-AR-DECL @ EMIT-U
   SGBAD-AR-DECL @ 1 = IF s"  type argument" ELSE s"  type arguments" THEN EMIT-STR
   s" , not " EMIT-STR  SGBAD-AR-GOT @ EMIT-U ;
\ What ended: the signature, or the annotation of the local l.
: SIG-WHOLE ( str -- ) {: l:str :}
   l STR:LEN 0= IF s" the signature" EMIT-STR EXIT THEN
   s" the annotation of local " EMIT-STR  l CODE-SPAN ;
\ A signature, or the annotation of the local l, that ended where the parser
\ expected a word.
: SIG-END-MESSAGE ( str -- ) {: l:str :}
   SGBAD-EXP-U @ 0= IF l SIG-WHOLE  s"  ends before it is complete" EMIT-STR EXIT THEN
   s" expected " EMIT-STR  SGBAD-EXP-A @ SGBAD-EXP-U @ >str CODE-SPAN
   s" , found the end of " EMIT-STR  l SIG-WHOLE ;
\ A local's annotation is pinned as the local's token, `name:type`: the token
\ its verdict rejects and its name.
: PIN-LOCAL$ ( -- str str ) PIN-TOK$ {: s:str :}
   s LOC-REJECTED$  s STR:DATA s LCOLON >str ;
\ The token a signature verdict rejects, and the local whose annotation that
\ is, empty in a signature.
: SIG-SUBJECT$ ( -- str str )
   SGBAD-LOCAL @ IF PIN-LOCAL$ EXIT THEN
   PIN-TOK$ dup STR:DATA 0 >str ;
: SIG-MESSAGE ( -- )
   SIG-SUBJECT$ {: t:str l:str :}
   SGBAD-AMBIG? IF
      s" type family " EMIT-STR  t l SUBJECT-SPAN
      s"  is public in more than one used package" EMIT-STR EXIT
   THEN
   SGBAD-UNKNOWN? IF
      s" unknown type " EMIT-STR  t l SUBJECT-SPAN
      l STR:LEN 0= IF s"  in signature" EMIT-STR THEN EXIT
   THEN
   SGBAD-SCHEME? IF s" polymorphic type " EMIT-STR  t l SUBJECT-SPAN EXIT THEN
   SGBAD-BORROW? IF
      s" `&` marks only an input of a quotation type, among its top 48 cells" EMIT-STR EXIT
   THEN
   SGBAD-FRESH? IF
      s" fresh name " EMIT-STR  t l SUBJECT-SPAN
      s"  in a quotation literal's declaration" EMIT-STR EXIT
   THEN
   SGBAD-BAREPTR? IF s" `^` needs an element type" EMIT-STR  l LOCAL-PHRASE EXIT THEN
   SGBAD-ARITY? IF t l ARITY-MESSAGE EXIT THEN
   SGBAD-RETURN? IF
      s" return-stack effect " EMIT-STR  l STR:LEN 0= IF s" in signature " EMIT-STR THEN
      t l SUBJECT-SPAN EXIT
   THEN
   SGBAD-DEPTH? IF BADSIG-REASON  s"  at " EMIT-STR  t l SUBJECT-SPAN EXIT THEN
   t STR:LEN 0= IF l SIG-END-MESSAGE EXIT THEN
   l STR:LEN 0= IF s" bad signature at " ELSE s" unexpected " THEN EMIT-STR
   t l SUBJECT-SPAN ;

: NP-FAM-REND ( -- )
   NPBAD-TERM @ NP-FAM {: fam:n :}
   fam 0 >= IF s" family `" EMIT-STR  fam FAM-QNAME-REND  96 EMIT1
   ELSE s" a concrete type" EMIT-STR THEN ;
: NP-VAR ( n -- ) {: q:n :}
   s" declared type variable `" EMIT-STR  q >U8 EMIT1  96 EMIT1 ;
: NP-KEEP ( -- ) s" ; its declared kind must stay unchanged" EMIT-STR ;
: NP-ROWS ( -- )
   s" declared row variable `" EMIT-STR  NPBAD-Q1 @ >U8 EMIT1
   NPBAD-Q2 @ IF s" ` and row `" EMIT-STR  NPBAD-Q2 @ >U8 EMIT1  96 EMIT1
   ELSE s" ` and the unnamed row" EMIT-STR THEN
   s"  are unified; each declared row must stay a distinct row variable" EMIT-STR ;
: NP-ROW-FIXED ( -- )
   NPBAD-Q1 @ IF s" declared row variable `" EMIT-STR  NPBAD-Q1 @ >U8 EMIT1  96 EMIT1
   ELSE s" the unnamed row" EMIT-STR THEN
   s"  is bound to fixed cells; a declared effect must stay polymorphic over its row" EMIT-STR ;
: VAR-SPAN ( n -- ) {: q:n :}
   96 EMIT1  q >U8 EMIT1  96 EMIT1 ;
: NP-ROW ( -- )
   NPBAD-Q1 @ IF s" row " EMIT-STR  NPBAD-Q1 @ VAR-SPAN EXIT THEN
   s" the unnamed row" EMIT-STR ;
: NP-MESSAGE ( -- )
   NPBAD-KIND @ case
      4 of NPBAD-Q1 @ NP-VAR
         s"  is restricted to a base address -- the DATA region, or a pointer computed off NULL-PTR" EMIT-STR
         NP-KEEP endof
      5 of NPBAD-Q1 @ NP-VAR  s"  is restricted to the null address" EMIT-STR  NP-KEEP endof
      3 of NPBAD-Q1 @ NP-VAR  s"  is restricted by raw storage" EMIT-STR  NP-KEEP endof
      0 of NPBAD-Q1 @ NP-VAR  s"  is specialized to " EMIT-STR  NP-FAM-REND
         s" ; a declared effect must stay parametric over its quantifier" EMIT-STR endof
      1 of s" declared type variables `" EMIT-STR  NPBAD-Q1 @ >U8 EMIT1
         s" ` and `" EMIT-STR  NPBAD-Q2 @ >U8 EMIT1
         s" ` are unified; each declared quantifier must stay a distinct variable" EMIT-STR endof
      6 of NP-ROWS endof
      8 of NP-ROWS endof
      7 of NP-ROW-FIXED endof
      NPBAD-Q1 @ NP-VAR  s"  is minted into " EMIT-STR  NP-FAM-REND
      s"  but is unbound in the inputs; " EMIT-STR
      DQIN @ 0 <> IF s" a quotation literal" ELSE s" a checked definition" THEN EMIT-STR
      s"  cannot mint a phantom of input-unrelated type" EMIT-STR
   endcase ;
: NP-ROWS-LABEL ( -- )
   s" unifies " EMIT-STR  NP-ROW  s"  and " EMIT-STR
   NPBAD-Q2 @ IF s" row " EMIT-STR  NPBAD-Q2 @ VAR-SPAN ELSE s" the unnamed row" EMIT-STR THEN
   s"  here" EMIT-STR ;
: NP-LABEL ( -- )
   NPBAD-KIND @ case
      0 of s" makes " EMIT-STR  NPBAD-Q1 @ VAR-SPAN  32 EMIT1  NP-FAM-REND
         s"  here" EMIT-STR endof
      1 of s" unifies " EMIT-STR  NPBAD-Q1 @ VAR-SPAN  s"  and " EMIT-STR
         NPBAD-Q2 @ VAR-SPAN  s"  here" EMIT-STR endof
      6 of NP-ROWS-LABEL endof
      8 of NP-ROWS-LABEL endof
      7 of s" gives " EMIT-STR  NP-ROW  s"  fixed cells here" EMIT-STR endof
      2 of s" mints " EMIT-STR  NPBAD-Q1 @ VAR-SPAN  s"  here" EMIT-STR endof
      s" restricts " EMIT-STR  NPBAD-Q1 @ VAR-SPAN  s"  here" EMIT-STR
   endcase ;

\ Whether a stale row was read: the end check returns a tail `catch` left stale,
\ or a step takes that whole row. A step that takes a cell of it reads a cell.
: STALE-ROW-READ? ( -- bool )
   MDIAG @ MD-STALE-READ =  MDIAG-CELL @ STALE-ROW?  and
   DEND @ 0 <>  MDIAG-CELL-VAR @ 0 <>  or  and ;

\ The defer in MDIAG-CELL, as a code span.
: DEFER-SPAN ( -- ) MDIAG-CELL @ SYM-SPELLING$ CODE-SPAN ;
: NARROW-AT-IS? ( -- bool ) MDIAG @ MD-CALLABLE-NARROW =  MDIAG-CELL @ 0 <> and ;
\ Who chose a caller-typed install's types (MD-CALLABLE-CHOSEN): a quotation's
\ runner, a does> clause's created word's caller, or the word's caller.
: CHOOSER ( -- )
   MDIAG-CELL-VAR @ 1 = IF s" whoever runs this quotation" EMIT-STR EXIT THEN
   CLAUSE-WALK @ IF
      s" the caller of a word " EMIT-STR  DOES-NA @ DOES-NU @ >str CODE-SPAN
      s"  creates" EMIT-STR EXIT
   THEN
   NM-SPAN CODE-SPAN  s" 's caller" EMIT-STR ;

\ Facts in bit order, joined by one space, as a code span.
: FACTS-SPAN ( n -- ) {: facts:n :}
   facts dup negate and {: low:n :}
   s" `" EMIT-STR
   63 0 ?do
      1 i lshift {: f:n :}
      facts f and 0 <> IF
         f low <> IF s"  " EMIT-STR THEN  i CTL-BIT>TAG$ EMIT-STR
      THEN
   loop
   s" `" EMIT-STR ;

: FACT-EXTRA-MESSAGE ( -- )
   DEND @ 0 <> IF END-SUBJECT  s"  declares a type that" ELSE s" the type" THEN EMIT-STR
   s"  states " EMIT-STR  MDIAG-CELL @ FACTS-SPAN
   s" , which this quotation does not have" EMIT-STR
   MDIAG-CELL-VAR @ 0 <> IF
      s" , but not " EMIT-STR  MDIAG-CELL-VAR @ FACTS-SPAN  s" , which it has" EMIT-STR
   THEN ;

: FACT-ENTRY-MESSAGE ( -- )
   MDIAG-CELL-VAR @ 0 <> {: own:bool :}
   own IF s" this quotation" ELSE s" the quotation this one must match" THEN EMIT-STR
   s"  may run the entry `" EMIT-STR  CK-ENTRY-A @ CK-ENTRY-U @ >str EMIT-STR
   s" `, which " EMIT-STR
   own IF s" the type it must match cannot state" ELSE s" this one does not" THEN EMIT-STR ;

: REASON-MESSAGE ( -- )
   MDIAG @ MD-FACT-EXTRA = IF FACT-EXTRA-MESSAGE EXIT THEN
   MDIAG @ MD-FACT-ENTRY = IF FACT-ENTRY-MESSAGE EXIT THEN
   STALE-ROW-READ? IF
      s" stale row: " EMIT-STR
      DEND @ 0 <> IF END-SUBJECT  s"  returns" ELSE TOK-SPAN  s"  takes" THEN EMIT-STR
      s"  cells `catch` left stale: a throw path of the caught body may have overwritten them" EMIT-STR
      EXIT
   THEN
   MDIAG @ MD-DOES-ENTRY = IF
      s" the `does>` clause of `" EMIT-STR  DOES-NA @ DOES-NU @ >str EMIT-STR
      s" ` may run the entry `" EMIT-STR  CK-ENTRY-A @ CK-ENTRY-U @ >str EMIT-STR
      s" `" EMIT-STR EXIT
   THEN
   MDIAG @ MD-SCOPED-TICK =  MDIAG @ MD-IS-UNKNOWN = or  MDIAG @ MD-IS-NOT-DEFER = or
   MDIAG @ MD-LOCAL-STRAY = or  MDIAG @ MD-ROW-CYCLE = or
   MDIAG @ MD-WHOLE-CELL = or  MDIAG @ MD-RAW-NARROW = or
   IF TOK-SPAN THEN
   \ A built local's read leads with the type its `{:` group gave it, which a
   \ read of an index no group declared lacks.
   MDIAG @ MD-LOCAL-ENDED =  MDIAG @ MD-LOCAL-UNBOUND = or
   PIN-TOK$ STR:LEN 0 <>  and IF TOK-SPAN 32 EMIT1 THEN
   MDIAG @ MD-ONE-CELL =  MDIAG @ MD-OFF-STEP = or  MDIAG @ MD-MOVED-LINEAR = or
   MDIAG @ MD-CELL-NARROW = or
   IF ONE-CELL-LEAD THEN
   MDIAG @ MD-CALLABLE-CHOSEN = IF CHOOSER  32 EMIT1 THEN
   NARROW-AT-IS? IF
      s" the callable works on fewer types than " EMIT-STR  DEFER-SPAN  s"  runs on" EMIT-STR
   ELSE MEM-BELOW? IF MEM-BELOW-REASON ELSE MDIAG @ MD-REASON$ EMIT-STR THEN THEN
   MDIAG @ MD-CALLABLE-CHOSEN = IF DEFER-SPAN  s"  runs on" EMIT-STR THEN
   MDIAG @ MD-KEEP-CARRIED = IF
      DEFER-SPAN  s"  a callable that no longer works for every type " EMIT-STR
      DEFER-SPAN  s"  runs on" EMIT-STR
   THEN
   MDIAG @ MD-NONEXH = IF MDIAG-MISSING-PROSE THEN
   MDIAG-COUNTS ;

: DEAD-MESSAGE ( -- )
   TOK-SPAN  s"  never runs: " EMIT-STR  DEADTA @ DEADTU @ >str CODE-SPAN
   s"  before it never returns" EMIT-STR ;

: TOK-MESSAGE ( str -- ) {: s:str :}
   TOK-SPAN  s EMIT-STR ;

: UNDEF-MESSAGE ( str -- ) {: t:str :}
   t LOCALS-END? IF
      t CODE-SPAN  s"  closes no locals list" EMIT-STR EXIT
   THEN
   t TOP-PARSER? IF
      t CODE-SPAN  s"  is a top-level parser, not a word" EMIT-STR EXIT
   THEN
   t TOP-KEYWORD? IF
      t CODE-SPAN  s"  is a top-level keyword, not a word" EMIT-STR EXIT
   THEN
   t STATE-SWITCH? IF
      t CODE-SPAN
      s"  switches the compiler's state, which a checked body cannot do" EMIT-STR EXIT
   THEN
   s" cannot find word " EMIT-STR  t CODE-SPAN ;

\ The message for keyword t named where a word is needed.
: KEYWORD-MESSAGE ( str -- )
   {: t:str :}
   t CODE-SPAN  s"  is a keyword, not a word" EMIT-STR ;

\ The help for keyword t named where a word is needed.
: KEYWORD-HELP ( str -- )
   {: t:str :}
   s" name a word defined with `:` … `;` that uses " EMIT-STR
   t CODE-SPAN ;

\ Whether t has a `parses-through:` declaration, which no body reads.
: READS-THROUGH? ( str -- bool )
   CHECKER-FIND-ACTIVE-SYM PDECL-FIND {: ends:str kept:bool :} drop
   kept  ends STR:LEN 0 <>  and ;

: IMM-MESSAGE ( str -- ) {: t:str :}
   t IMM-WHY {: why:n :}
   why IMM-ENTRY = IF
      t ENTRY-TOK? IF
         s" `" EMIT-STR  CK-ENTRY-A @ CK-ENTRY-U @ >str EMIT-STR
         s" ` is the entry; immediate, it runs while the definition compiles" EMIT-STR
         EXIT
      THEN
   THEN
   t CODE-SPAN
   why IMM-EFFECT = IF
      s"  runs while the definition compiles, so its effect must be `( -- )`" EMIT-STR EXIT
   THEN
   why IMM-WRITES = IF
      s"  runs while the definition compiles and may define words or add to a definition"
      EMIT-STR EXIT
   THEN
   why IMM-ROOTS = IF
      s"  runs while the definition compiles and may move the source root" EMIT-STR EXIT
   THEN
   why IMM-ENTRY = IF
      s"  may run the entry `" EMIT-STR  CK-ENTRY-A @ CK-ENTRY-U @ >str EMIT-STR
      s" ` while the build loads" EMIT-STR EXIT
   THEN
   t READS-THROUGH? IF
      s"  reads the source after it through a terminator, which runs only at top level" EMIT-STR EXIT
   THEN
   s"  reads the source after it and no `parses:` declaration says how many tokens" EMIT-STR ;

\ A message naming the rows that failed to meet (RSBAD 5 to 8).
: RS-MEET ( str str -- ) {: a:str b:str :}
   AT-PIN
   [: a EMIT-STR  RSR-EXP @ WANT-WORD  b EMIT-STR  RSR-ACT @ FOUND-WORD ;] LINE
   ;AT-PIN ;
: RS-MESSAGE ( -- )
   RSBAD @ 2 = IF s" return stack: this reads below the return-stack cells pushed here" EMIT-STR EXIT THEN
   RSBAD @ 3 = IF s" return stack: the quotation leaves its return row unbalanced" EMIT-STR EXIT THEN
   RSBAD @ 4 = IF s" return stack: the quotation reads below the return-stack cells it pushed" EMIT-STR EXIT THEN
   RSBAD @ 5 = IF
      s" return stack: the paths that meet here leave different return cells, " s"  and " RS-MEET EXIT
   THEN
   RSBAD @ 6 = IF
      s" return stack: the loop's back edge changes the return cells from " s"  to " RS-MEET EXIT
   THEN
   RSBAD @ 7 = IF
      s" return stack: this takes " s"  on the return stack, which holds " RS-MEET EXIT
   THEN
   RSBAD @ 8 = IF
      s" return stack: the signature declares " s"  on the return stack at exit; the body leaves " RS-MEET EXIT
   THEN
   s" return stack: the return row does not balance at exit" EMIT-STR ;

: DIAG-MESSAGE ( -- )
   DKIND case
      RF-MISMATCH of AT-PIN MISMATCH-MESSAGE ;AT-PIN endof
      RF-UNDEF of PIN-TOK$ UNDEF-MESSAGE endof
      RF-KEYWORD of PIN-TOK$ KEYWORD-MESSAGE endof
      RF-QUAL of s" malformed qualified name " EMIT-STR  TOK-SPAN endof
      RF-IMM of PIN-TOK$ IMM-MESSAGE endof
      RF-CAP of s"  is a trust-boundary primitive" TOK-MESSAGE endof
      RF-UNSAFE of s"  reads source or changes the compiler's or checker's state, which no stack effect describes" TOK-MESSAGE endof
      RF-LINLOCAL of s" a linear value cannot be bound to a local" EMIT-STR endof
      RF-LOCAL of LOCAL-MESSAGE endof
      RF-SIG of SIG-MESSAGE endof
      RF-NP of NP-MESSAGE endof
      RF-DEAD of DEAD-MESSAGE endof
      RF-RETURN of RS-MESSAGE endof
      RF-REASON of REASON-MESSAGE endof
      RF-UNCHECKABLE of s"  cannot be checked here" TOK-MESSAGE endof
      s" render: a rejection with no message" EXIT-STATUS:INTERNAL die
   endcase ;

: END-LABEL ( -- )
   CLOSER-PINNED? IF s" the body ends here" EMIT-STR EXIT THEN
   DACT @ ROW-VALUES 0=  DACT @ ROW-TAIL STALE-ROW? 0=  and IF
      s" the stack is empty after this" EMIT-STR EXIT
   THEN
   s" the stack holds " EMIT-STR  DACT @ FOUND-WORD  s"  after this" EMIT-STR ;
: MISMATCH-LABEL ( -- )
   DEND @ 0 <> IF END-LABEL EXIT THEN
   s" takes " EMIT-STR  TAKES-WORD ;

: LOCAL-LABEL ( -- )
   LOCALBAD-GROUP? IF s" not a local name" EMIT-STR EXIT THEN
   LOCALBAD-READ? IF s" read here" EMIT-STR EXIT THEN
   s" bound here" EMIT-STR ;

: SIG-LABEL ( -- )
   SGBAD-AMBIG? IF s" ambiguous here" EMIT-STR EXIT THEN
   SGBAD-UNKNOWN? IF s" unknown type" EMIT-STR EXIT THEN
   SGBAD-SCHEME? IF s" a local holds one type" EMIT-STR EXIT THEN
   SGBAD-FRESH? IF s" a literal mints no fresh name" EMIT-STR EXIT THEN
   SGBAD-BORROW-DEEP? IF s" this input pushes a mark past the top 48 input cells" EMIT-STR EXIT THEN
   SGBAD-BORROW? IF s" not an input of a quotation type" EMIT-STR EXIT THEN
   SGBAD-BAREPTR? IF s" no element type" EMIT-STR EXIT THEN
   SGBAD-ARITY? IF s" wrong number of type arguments" EMIT-STR EXIT THEN
   SGBAD-RETURN? IF s" return-stack effect" EMIT-STR EXIT THEN
   s" here" EMIT-STR ;

: UNDEF-LABEL ( str -- ) {: t:str :}
   t LOCALS-END? IF s" no `{:` open" EMIT-STR EXIT THEN
   t TOP-PARSER? IF s" parser, not a word" EMIT-STR EXIT THEN
   t TOP-KEYWORD? IF s" keyword, not a word" EMIT-STR EXIT THEN
   t STATE-SWITCH? IF s" state switch" EMIT-STR EXIT THEN
   s" not found" EMIT-STR ;

: DIAG-LABEL ( -- )
   DKIND case
      RF-MISMATCH of AT-PIN MISMATCH-LABEL ;AT-PIN endof
      RF-UNDEF of PIN-TOK$ UNDEF-LABEL endof
      RF-KEYWORD of s" not a word" EMIT-STR endof
      RF-QUAL of s" more than one `:`" EMIT-STR endof
      RF-IMM of PIN-TOK$ IMM-WHY IMM-ENTRY = IF
         PIN-TOK$ ENTRY-TOK? IF s" runs the entry" ELSE s" may run the entry" THEN
         ELSE s" unmodeled immediate" THEN EMIT-STR endof
      RF-CAP of TOP-STEP @ IF s" not callable from checked code"
         ELSE s" not callable from a checked body" THEN EMIT-STR endof
      RF-UNSAFE of s" not allowed in a checked body" EMIT-STR endof
      RF-LINLOCAL of s" bound here" EMIT-STR endof
      RF-LOCAL of LOCAL-LABEL endof
      RF-SIG of SIG-LABEL endof
      RF-NP of NP-LABEL endof
      RF-DEAD of s" never runs" EMIT-STR endof
      RF-UNCHECKABLE of s" checking stops here" EMIT-STR endof
      RF-REASON of
         NARROW-AT-IS? IF s" callable narrower than " EMIT-STR  DEFER-SPAN ELSE
         MEM-BELOW? IF MEM-BELOW-LABEL ELSE
         STALE-ROW-READ? IF s" stale after `catch`" ELSE MDIAG @ MD-LABEL$ THEN EMIT-STR THEN THEN
      endof
      RF-RETURN of RS-LABEL$ EMIT-STR endof
      s" render: a rejection with no label" EXIT-STATUS:INTERNAL die
   endcase ;

: TEXT-NOTE ( str str -- ) {: ks:str vs:str :}
   ks REJECTION:NOTE  vs SIG-RTRIM EMIT-STR ;
\ The type at slot k from the top of row s, 0 for none.
: ROW-TYPE-AT ( n n -- n ) {: s:n k:n :}
   k 0 < IF 0 EXIT THEN
   s R-RES  k 0 ?do dup TAG S-PUSH <> IF drop 0 unloop EXIT THEN P>REST R-RES loop
   dup TAG S-PUSH <> IF drop 0 EXIT THEN
   P>TYPE ;
\ The quotation there, 0 for none.
: ROW-QUOT-AT ( n n -- n )
   ROW-TYPE-AT  dup 0= IF EXIT THEN
   T-RES  dup TAG T-QUOT <> IF drop 0 THEN ;
\ Whether quotation s, which a judgement charged, is found or a copy made from it.
: FOUND-CHARGED? ( n n -- bool ) {: found:n s:n :}
   s BEGIN dup 0 <> WHILE
      dup found = IF drop RES-TRUE EXIT THEN
      Q-COPIED
   REPEAT drop RES-FALSE ;
: PAIR-NOTES ( n n -- ) {: e:n a:n :}
   RS-WANT RSIDE !  s" expected" REJECTION:NOTE  e ROW-NOTE  RS-FOUND RSIDE !
   s" found" REJECTION:NOTE
   MDIAG-SUBJECT @ 0 <> IF
      e DPOS @ ROW-QUOT-AT  a DPOS @ ROW-QUOT-AT {: want:n found:n :}
      want MDIAG-SUBJECT @ =  found MDIAG-SUBJECT @ FOUND-CHARGED? or IF found RJUDGED ! THEN
   THEN
   a ROW-NOTE  0 RJUDGED !  RS-NONE RSIDE ! ;

\ Expected takes precedence over actual, so unrelated matched row cells cannot
\ leak into the family; a scalar pair names none.
: TERM-FAM ( n -- n )                    \ layout-family id for one type term, else -1
   T-UNSTALE dup LAYOUT-PARAM? IF PARAM>FAM EXIT THEN
   drop -1 ;
\ DVAR is the SUMV id a `construct family variant` payload mismatch latched, -1
\ for none.
: DIAG-FAM-ID ( n n -- n )
   {: efam:n afam:n :}
   efam 0 >= IF efam EXIT THEN
   afam 0 >= IF afam EXIT THEN
   DVAR @ dup 0 >= IF SUMV-FAM@ THEN ;

\ DPOS is the slot from the top of the failed expected element; the field is
\ the variant's payload field in declaration order, none outside its cells.
: FIELD-NOTE ( -- )
   DPOS @ 0 < IF EXIT THEN
   DVAR @ SUMV-PAY-N {: cnt:n :}
   DPOS @ cnt < 0= IF EXIT THEN
   DVAR @  cnt 1 - DPOS @ -  SUMV-PAY-FIELD IF
      s" field" REJECTION:NOTE  PF-NAME$ EMIT-STR
   ELSE drop THEN ;
: FAMILY-NOTES ( -- )
   DF-EXP @ TERM-FAM  DF-ACT @ TERM-FAM  DIAG-FAM-ID {: fam:n :}
   fam 0 >= IF s" family" REJECTION:NOTE  fam FAM-QNAME-REND THEN
   DVAR @ 0 < IF EXIT THEN
   s" variant" REJECTION:NOTE  DVAR @ SUMV-NAME$ EMIT-STR
   FIELD-NOTE ;

: ESCAPE-NOTES ( -- )
   s" expected" TCAP-EXP$ TEXT-NOTE
   s" found" TCAP-ACT$ TEXT-NOTE
   s" held" TCAP-HELD$ TEXT-NOTE ;
\ A row that would contain itself (MD-ROW-CYCLE): the row variable and the row
\ holding it, each with its tail's letter, so both name the one row.
: CYCLE-NOTES ( -- )
   AT-PIN  0 RROW-N !  -1 RTAILS !
   s" expected" REJECTION:NOTE  DEXP @ TCAP-ROW  TRIM-SPACE
   s" found" REJECTION:NOTE  DACT @ TCAP-ROW  TRIM-SPACE
   0 RTAILS !  ;AT-PIN ;
\ Both rows show their tails' letters: a narrowed quotation differs from what it
\ entered with only in its tails, as a callable narrower than its defer may.
: NARROWED-NOTES ( -- )
   AT-PIN  0 RROW-N !  -1 RTAILS !
   DEXP @ DACT @ PAIR-NOTES
   0 RTAILS !  ;AT-PIN ;
\ A caller-typed install: the defer's effect, then the callable as the entry held
\ it and who chose its types; a rejected named tail (2) letters the tails.
: CHOSEN-NOTES ( -- )
   AT-PIN  0 RROW-N !  MDIAG-CELL-VAR @ 2 = IF -1 RTAILS ! THEN
   s" expected" REJECTION:NOTE  DEXP @ ROW-NOTE
   s" found" REJECTION:NOTE
   [: DACT @ ROW-NOTE  s" , typed by " EMIT-STR  CHOOSER ;] LINE
   0 RTAILS !  ;AT-PIN ;
: ROWS-NOTES ( -- )
   MDIAG @ MD-TAIL-ESCAPE = IF ESCAPE-NOTES EXIT THEN
   MDIAG @ MD-CALLABLE-CHOSEN = IF CHOSEN-NOTES EXIT THEN
   MDIAG @ MD-ROW-CYCLE = IF CYCLE-NOTES EXIT THEN
   MDIAG @ MD-LOOP-NARROWED =  MDIAG @ MD-INPUT-NARROWED = or  NARROW-AT-IS? or
   IF NARROWED-NOTES EXIT THEN
   \ An escaping quotation differs only in its block part, the locals it reads,
   \ which no rendered row shows: its expected and found rows would read the same.
   MDIAG @ MD-LOCAL-ESCAPE = IF EXIT THEN
   AT-PIN
   DEXP @ 0 <> IF DEXP @ DACT @ PAIR-NOTES  FAMILY-NOTES THEN
   DF-ACT @ 0 <>  DEXP @ 0= and IF
      s" found" REJECTION:NOTE  DF-ACT @ REND-TYPE
   THEN
   ;AT-PIN ;

\ The inferred effect as the body's declaration writes it: a does> clause
\ declares its created words' effect, without the data-field cell the CREATE
\ stub pushes on its inputs. n: the data row it ends in.
: DECLARABLE ( n -- ) {: dout:n :}
   CLAUSE-WALK @ 0= IF dout INFERRED EXIT THEN
   SGIN @ dout INFERRED-FROM TRIM-SPACE ;
\ The rejected step's quotation literal's effect, from its inputs to data row n.
: QUOT-INFERRED ( n -- ) {: dout:n :}
   AT-PIN  DQIN @ dout INFERRED-FROM TRIM-SPACE  ;AT-PIN ;
\ A step in a quotation literal: the literal's declaration, when it has one,
\ and its effect from its inputs to the row the step met.
: QUOT-NOTES ( -- )
   DQU @ 0 <> IF
      s" declared" REJECTION:NOTE  DQS @ TADDR DQU @ >str SIG-BARE RDECLARED
   THEN
   s" inferred" REJECTION:NOTE
   MDIAG @ MD-TAIL-ESCAPE = IF TCAP-INF$ SIG-RTRIM EMIT-STR EXIT THEN
   DPRE @ 0 <> IF DPRE @ ELSE DQROW @ THEN QUOT-INFERRED ;
: EFFECT-NOTES? ( n -- bool ) {: k:n :}
   RECEFF-ON? TOP-STEP @ 0= and 0= IF RES-FALSE EXIT THEN
   \ The caller's effects say nothing of a quotation that outlives its locals.
   MDIAG @ MD-LOCAL-ESCAPE = IF RES-FALSE EXIT THEN
   k RF-MISMATCH =  k RF-RETURN = or  k RF-NP = or  REJECTION-UNCHECKABLE? or
   k RF-REASON =  DEXP @ 0 <>  MDIAG @ MD-UNDERFLOW = or  and  or ;
: EFFECT-NOTES ( -- )
   DQIN @ 0 <> IF QUOT-NOTES EXIT THEN
   s" declared" REJECTION:NOTE  SGA @ SGU @ >str SIG-BARE RDECLARED
   s" inferred" REJECTION:NOTE
   MDIAG @ MD-TAIL-ESCAPE = IF TCAP-INF$ SIG-RTRIM EMIT-STR EXIT THEN
   \ an underflow's step bound the sealed base to cells below the inputs
   DPRE @ 0 <> IF AT-PIN DPRE @ DECLARABLE ;AT-PIN EXIT THEN
   DCUR @ DECLARABLE ;

: RS-NOTES ( -- )
   RSR-EXP @ 0= IF RS-ROWS PAIR-NOTES EXIT THEN
   AT-PIN RS-ROWS PAIR-NOTES ;AT-PIN ;

\ The effect an immediate in a body must have, and immediate t's own, written
\ in place into the record.
: IMM-NOTES ( str -- ) {: t:str :}
   t IMM-WHY IMM-EFFECT <> IF EXIT THEN
   s" expected" REJECTION:NOTE  s" ( -- )" EMIT-STR
   t CHECKER-FIND-ACTIVE-SYM USIG-NEWEST-VISIBLE {: rec1:n :}
   rec1 0= IF EXIT THEN
   s" found" REJECTION:NOTE  s" ( " EMIT-STR
   RQM @ DEST @ {: qm:n dst:n :}
   rec1 1 - REND-RECORD-EFFECT drop
   qm RQM !  dst DEST !
   s"  )" EMIT-STR ;

\ A reason one effect of a word with many effects gave still names every form
\ the word takes.
: FORMS-NOTE ( -- )
   PIN-TOK$ CHECKER-FIND-ACTIVE-SYM SYM-EFFECTS 2 < IF EXIT THEN
   s" note" REJECTION:NOTE  TOK-SPAN  s"  takes " EMIT-STR  AT-PIN TAKES-WORD ;AT-PIN ;

: TYPE-LIT-MD? ( n -- bool ) {: md:n :}
   md MD-TYPE-FORM =  md MD-TYPE-LINEAR = or  md MD-TYPE-QUOT = or
   md MD-TYPE-WIDTH = or  md MD-TYPE-SCOPE = or  md MD-TYPE-MEMBER = or ;

\ An `n` or `r` a signature or declaration writes as a family argument, facing
\ a fresh atom, was taken for a type variable; `f` parses as `bool`, so it has
\ no note.
: FRESH-ATOM? ( n -- bool ) {: t:n :}
   t TAG T-ATOM <> IF RES-FALSE EXIT THEN
   t ATOM>K 0 <> ;
: LETTER-CON? ( n -- bool ) {: t:n :}
   t TAG T-CON <> IF RES-FALSE EXIT THEN
   t PAY CC-N =  t PAY CC-R =  or ;
\ That con of expected type e, as written, against found type a, else 0.
: LETTER-CON ( n n -- n ) {: e:n a:n :}
   a T-RES {: at:n :}
   e TAG T-PTR =  at TAG T-PTR =  and IF e PTR>INNER at PTR>INNER RECURSE EXIT THEN
   e TAG T-PARAM <>  at TAG T-PARAM <>  or IF 0 EXIT THEN
   e PARAM>FAM at PARAM>FAM <>  e PARAM>ARGC at PARAM>ARGC <>  or IF 0 EXIT THEN
   e PARAM>ARGC 0 ?do
      e i PARAM>ARG  at i PARAM>ARG T-RES
      over LETTER-CON?  over FRESH-ATOM?  and IF drop PAY unloop EXIT THEN
      RECURSE  dup 0 <> IF unloop EXIT THEN  drop
   loop 0 ;
\ The first such con of expected row e and found row a, cell by cell.
: ROW-LETTER-CON ( n n -- n ) {: e:n a:n :}
   e R-RES {: en:n :}  a R-RES {: an:n :}
   en TAG S-PUSH <>  an TAG S-PUSH <>  or IF 0 EXIT THEN
   en P>TYPE an P>TYPE LETTER-CON  dup 0 <> IF EXIT THEN  drop
   en P>REST an P>REST RECURSE ;
: LETTER-NOTE ( -- )
   AT-PIN  DEXP @ DACT @ ROW-LETTER-CON  ;AT-PIN {: c:n :}
   c 0= IF EXIT THEN
   s" note" REJECTION:NOTE  96 EMIT1
   c CC-N = IF
      s" n` is the integer type" EMIT-STR
   ELSE
      s" r` is the float type" EMIT-STR
   THEN
   s" , not a type variable: to take any type there, name it another letter"
   EMIT-STR ;

: DIAG-NOTES ( -- )
   DKIND {: k:n :}
   k RF-IMM = IF PIN-TOK$ IMM-NOTES THEN
   k ROWS-REJECTION? IF ROWS-NOTES THEN
   k RF-RETURN = IF RS-NOTES THEN
   k RF-REASON =  MDIAG @ MD-NONEXH = and IF
      s" missing" REJECTION:NOTE  0 0= MDIAG-MISSING-WALK
   THEN
   k RF-REASON =  MDIAG @ MD-FACT-UNSTATED = and  MDIAG-CELL-VAR @ 0 <> and IF
      s" note" REJECTION:NOTE  s" it may run the `" EMIT-STR
      AT-PIN  MDIAG-CELL-VAR @ REND-TYPE  ;AT-PIN
      s" ` the type that keeps it hands it" EMIT-STR
   THEN
   k RF-REASON =  MDIAG @ TYPE-LIT-MD? and  MDIAG-CELL @ 0 <> and IF
      s" found" REJECTION:NOTE  AT-PIN  MDIAG-CELL @ REND-TYPE  ;AT-PIN
   THEN
   k RF-REASON = IF FORMS-NOTE THEN
   k EFFECT-NOTES? IF EFFECT-NOTES THEN
   k RF-MISMATCH = IF LETTER-NOTE THEN ;

\ The help for a body whose end does not fit its signature: the row it should
\ leave after its last word, or the effect it has when a signature can spell it.
: END-WHERE ( -- )
   CLOSER-PINNED? IF s"  in the body" EMIT-STR EXIT THEN
   s"  after " EMIT-STR  TOK-SPAN ;
: END-LEAVE ( -- )
   s" leave " EMIT-STR  AT-PIN DEXP @ WANT-WORD ;AT-PIN  END-WHERE ;
\ The leave part and the declaration are one line; a declaration that cannot spell
\ the effect is cut, and the leave part written again as a line of its own.
: END-DECLARE ( -- )
   TEXT-LEN @ {: start:n :}
   END-LEAVE
   RQM @ {: qm:n :}  0 RORDINAL !  0 RQM !
   s" , or declare ( " EMIT-STR
   DQIN @ 0 <> IF DQROW @ QUOT-INFERRED ELSE DCUR @ DECLARABLE THEN  s"  )" EMIT-STR
   RQM @ RORDINAL @ or 0 <> IF  start TEXT-LEN !  ['] END-LEAVE LINE  THEN
   qm 0 <> IF qm RQM ! THEN ;
: END-HELP ( -- ) ['] END-DECLARE LINE ;
\ The region q of a found `width-in<q,t>` at the cell where expected row e takes
\ a `width<t>`, and whether found row a holds one.
: WIDTH-IN-REGION ( n n -- n bool ) {: e:n a:n :}
   e R-RES {: en:n :}  a R-RES {: an:n :}
   en TAG S-PUSH <>  an TAG S-PUSH <>  or IF 0 RES-FALSE EXIT THEN
   en P>TYPE T-RES {: et:n :}  an P>TYPE T-RES {: ft:n :}
   et TAG T-PARAM =  ft TAG T-PARAM =  and IF
      et PARAM>FAM WIDTH-FAM @ =  ft PARAM>FAM WIDTH-IN-FAM @ =  and IF
         ft 0 PARAM>ARG RES-TRUE EXIT
      THEN
   THEN
   en P>REST an P>REST RECURSE ;
\ The type expected where the rejected value is a raw cell's, 0 when it is not.
: RAW-VALUE-WANT ( -- n )
   DEXP @ DPOS @ ROW-TYPE-AT  DACT @ DPOS @ ROW-TYPE-AT {: e:n got:n :}
   e 0=  got ISVAR 0=  or IF 0 EXIT THEN
   got T-BOUND-VAR? IF got T-BIND-END ELSE got THEN {: held:n :}
   e T-RES {: want:n :}
   held PAY want MEETS-AS-N? IF want ELSE 0 THEN ;
: CONVERTER$ ( n -- str ) {: t:n :}
   t PAY CC-U8 =  t PAY CC-CHAR =  or IF s" >U8" EXIT THEN
   t PAY CC-U16 = IF s" >U16" EXIT THEN
   t PAY CC-U32 = IF s" >U32" EXIT THEN
   s" " ;
\ Whether a word could stand in the pinned token's place: not in a keyword's,
\ nor in that of a word which takes what the callable it runs takes.
: OTHER-WORD? ( -- bool )
   PIN-TOK$ {: t:str :}
   t KEYWORD-ID 0 >=
   t s" execute" STR:=CI or  t s" catch" STR:=CI or  t s" finally" STR:=CI or  0= ;
\ The help for a raw cell's value where narrower type t is wanted, and true,
\ else false. A `u8` is not moved by `@`, so its cell is not one to declare.
: RAW-VALUE-HELP? ( -- bool )
   AT-PIN RAW-VALUE-WANT ;AT-PIN {: t:n :}
   t 0= IF RES-FALSE EXIT THEN
   s" the value is an undeclared cell's: " EMIT-STR
   t CONVERTER$ {: c:str :}
   c STR:LEN 0 <> IF s" convert it with " EMIT-STR  c CODE-SPAN THEN
   t PAY CC-U8 <> IF
      c STR:LEN 0 <> IF s" , or " EMIT-STR THEN
      s" declare the cell, as `TYPED-VARIABLE NAME " EMIT-STR  t REND-TYPE  96 EMIT1
   THEN
   DEND @ 0=  OTHER-WORD? and IF s" , or call a word that takes `n`" EMIT-STR THEN
   RES-TRUE ;
\ The stack misses values only where the found row holds fewer values and fewer
\ cells than expected: a narrower value is a wrong one, a wider one fills cells.
: TAKES-HELP ( -- )
   ROWS-DEPTHS
   AT-PIN  DACT @ ROW-VALUES  DEXP @ ROW-VALUES  <  ;AT-PIN
   DSUGA @ DSUGE @ <  and IF
      s" put what " EMIT-STR  TOK-SPAN
      s"  takes on the stack before it, or declare it as an input" EMIT-STR EXIT
   THEN
   AT-PIN  DEXP @ DACT @ WIDTH-IN-REGION  ;AT-PIN {: q:n hit:bool :}
   hit IF
      s" the width names region `" EMIT-STR  AT-PIN q REND-TYPE ;AT-PIN
      s" `: give it to a word that takes that region with it, in place of " EMIT-STR
      TOK-SPAN EXIT
   THEN
   RAW-VALUE-HELP? IF EXIT THEN
   s" give " EMIT-STR  TOK-SPAN  32 EMIT1  AT-PIN DEXP @ WANT-WORD ;AT-PIN
   s" : convert or replace the value before it" EMIT-STR ;

\ The package record at dictionary index i whose public wordlist holds the
\ token t, else none. A part, named A:B, is left out: no qualifier
\ outside A reaches it.
: PUBLIC-IN ( str n -- nullable<n> ) {: t:str i:n :}
   i REC-AT {: rec:^ :}
   rec CK-REC-WID BOOT:NAMESPACE-WL <> IF NULLABLE:NONE EXIT THEN
   rec @ {: wid:n :}
   rec CK-REC-NAME$ CHECKER-COLON-SCAN drop {: colons:n :}
   wid 0=  colons 0 <>  or IF NULLABLE:NONE EXIT THEN
   t wid CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF drop rec NULLABLE:SOME ENDOF
   ;MATCH ;
variable HOLDER-N
OPTION-CELL HOLDER-FIRST
\ The first holder HOLDER-SCAN counted, read only once HOLDER-N is past 0.
: HOLDER ( -- ^n )
   HOLDER-FIRST @ MATCH nullable
      none OF s" render: a holder is read before a scan counted one" EXIT-STATUS:INTERNAL die ENDOF
      some OF ENDOF
   ;MATCH ;
: HOLDER-NAME ( ^n -- ) CK-REC-NAME$ CODE-SPAN ;
\ Counts holder rec, and writes its name when list is set.
: HOLDER-HIT ( bool ^n -- ) {: list:bool rec:^ :}
   HOLDER-N @ 0= IF rec NULLABLE:SOME HOLDER-FIRST ! THEN
   list IF HOLDER-N @ 0 > IF s" , " EMIT-STR THEN  rec HOLDER-NAME THEN
   HOLDER-N @ 1 + HOLDER-N ! ;
\ Counts the packages whose public wordlist holds t, writes their names when
\ list is set.
: HOLDER-SCAN ( str bool -- ) {: t:str list:bool :}
   0 HOLDER-N !
   ndict@ 0 ?do
      t i PUBLIC-IN MATCH nullable
         none OF ENDOF
         some OF list swap HOLDER-HIT ENDOF
      ;MATCH
   loop ;
: QUALIFIED ( str -- ) {: t:str :}
   96 EMIT1  HOLDER CK-REC-NAME$ EMIT-STR
   58 EMIT1  t EMIT-STR  96 EMIT1 ;
\ The top-level package H of t, written `H:T`, and whether H holds T publicly
\ while a part of the open package named H hides it.
: HIDDEN-HOLDER ( str -- str bool ) {: t:str :}
   t CHECKER-COLON-SCAN {: cn:n ci:n :}
   cn 1 <>  ci 0 =  or  ci t STR:LEN 1 - =  or IF t RES-FALSE EXIT THEN
   t STR:DATA ci >str {: h:str :}
   t STR:DATA ci + 1 +  t STR:LEN ci - 1 - >str {: w:str :}
   h PART-RECORD MATCH nullable
      none OF h RES-FALSE EXIT ENDOF
      some OF drop ENDOF
   ;MATCH
   h BOOT:NAMESPACE-WL CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF h RES-FALSE EXIT ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec @ {: wid:n :}
   wid 0= IF h RES-FALSE EXIT THEN
   rec CK-REC-NAME$  w wid CHECKER-RESOLVE:WL-PROBE MATCH nullable
      none OF RES-FALSE ENDOF
      some OF drop RES-TRUE ENDOF
   ;MATCH ;
\ The help for t, which nothing defines and which closes no locals list,
\ used in the body of d, empty outside one: a body's own name is found only
\ after its `;`. Names fold case.
: UNDEF-HELP ( str str -- )
   {: t:str d:str :}
   t TOP-PARSER? IF
      s" write `[" EMIT-STR  t EMIT-STR  s" ]` in a body" EMIT-STR EXIT
   THEN
   t TOP-KEYWORD? IF
      s" write " EMIT-STR  t CODE-SPAN  s"  at top level, outside any definition"
      EMIT-STR EXIT
   THEN
   t STATE-SWITCH? IF
      s" compute the value at top level before the definition and name it with `constant`"
      EMIT-STR EXIT
   THEN
   t d STR:=CI IF
      96 EMIT1  t EMIT-STR
      s" ` is the word this definition defines: " EMIT-STR
      CLAUSE-WALK @ 0= IF s" call it from its own body with `recurse`" ELSE
         s" move the recursion into a named word with a declared effect and call that word from the `does>` clause"
      THEN EMIT-STR EXIT
   THEN
   t HIDDEN-HOLDER IF EMIT-HIDER EXIT THEN
   drop
   t RES-FALSE HOLDER-SCAN
   HOLDER-N @ 0= IF
      s" define `" EMIT-STR  t EMIT-STR
      s" ` before this point, or check its spelling" EMIT-STR EXIT
   THEN
   t CODE-SPAN  s"  is public in " EMIT-STR
   HOLDER-N @ 1 = IF
      HOLDER HOLDER-NAME  s" : write " EMIT-STR  t QUALIFIED
      s" , or call it inside `using " EMIT-STR
      HOLDER CK-REC-NAME$ EMIT-STR  s" ` … `;using`" EMIT-STR EXIT
   THEN
   t RES-TRUE HOLDER-SCAN  s" : write it qualified, as " EMIT-STR  t QUALIFIED ;

\ The record of t, which nothing defines, written through UNDEF-HELP for
\ d: the caller stops or keeps it.
: UNDEFINED-RECORD ( str str -- )
   {: t:str d:str :}
   s" E-UNDEFINED" REJECTION:OPEN
   t UNDEF-MESSAGE
   t REJECTION:AT  t UNDEF-LABEL
   REJECTION:HELP
   t LOCALS-END? IF
      d STR:LEN 0= IF
         s" delete it: a locals list is written only inside a definition" EMIT-STR
      ELSE LOCALS-END-HELP THEN EXIT
   THEN
   t d UNDEF-HELP ;

\ Body keyword t run outside a definition; the caller stops or keeps it.
: BODY-ONLY-RECORD ( str -- )
   {: t:str :}
   s" E-UNDEFINED" REJECTION:OPEN
   t CODE-SPAN  s"  works only inside a definition" EMIT-STR
   t REJECTION:AT  s" outside a definition" EMIT-STR
   REJECTION:HELP  s" move " EMIT-STR  t CODE-SPAN
   s"  into a `:` … `;` body" EMIT-STR ;

\ `include` and `require` take their path as the definition compiles, which
\ the engine rejects; their string form w takes it when the word runs.
: LOADER-HELP ( str str -- ) {: t:str w:str :}
   s" move " EMIT-STR  t CODE-SPAN
   s"  and its path out of the definition to top level, or load the file when the word runs with `s" EMIT-STR
   34 EMIT1  s"  path" EMIT-STR  34 EMIT1  32 EMIT1
   w EMIT-STR  96 EMIT1 ;

\ Keyword t named where a word is wanted; the caller stops or keeps it.
: KEYWORD-RECORD ( str -- )
   {: t:str :}
   s" E-UNDEFINED" REJECTION:OPEN
   t KEYWORD-MESSAGE
   t REJECTION:AT  s" not a word" EMIT-STR
   REJECTION:HELP  t KEYWORD-HELP ;

: IMM-HELP ( str -- ) {: t:str :}
   \ The token's binding is read afresh: the walk's last bound token may be another.
   t CHECKER-FIND-ACTIVE-SYM  t CHECKER-QUALIFIED?  TOK-IDENTITY CTL>INTRINSIC {: id:n :}
   id INTRINSIC-INCLUDE = IF t s" included" LOADER-HELP EXIT THEN
   id INTRINSIC-REQUIRE = IF t s" required" LOADER-HELP EXIT THEN
   t IMM-WHY {: why:n :}
   why IMM-EFFECT = IF
      s" give " EMIT-STR  t CODE-SPAN
      s"  the effect `( -- )`, or drop `immediate`" EMIT-STR EXIT
   THEN
   why IMM-WRITES = IF
      s" drop `immediate` from " EMIT-STR  t CODE-SPAN  s" , write what " EMIT-STR  t CODE-SPAN
      s"  adds in the definition, or make the words it defines with `define-word`" EMIT-STR EXIT
   THEN
   why IMM-ROOTS = IF
      s" move the root at top level, before the definition" EMIT-STR EXIT
   THEN
   why IMM-ENTRY = IF
      t ENTRY-TOK? IF
         s" drop `immediate` from `" EMIT-STR  CK-ENTRY-A @ CK-ENTRY-U @ >str EMIT-STR
         s" `" EMIT-STR EXIT
      THEN
      s" call it from a word that runs after the build starts the program, "
      EMIT-STR  s" not from an immediate word" EMIT-STR EXIT
   THEN
   t READS-THROUGH? IF
      s" use " EMIT-STR  t CODE-SPAN  s"  at top level, or drop its `immediate`" EMIT-STR EXIT
   THEN
   s" state the count with `parses: " EMIT-STR  t EMIT-STR
   s"  n` after " EMIT-STR  t CODE-SPAN ;

: QUAL-HELP ( -- )
   s" write " EMIT-STR  TOK-SPAN
   s"  with one `:` between the package and the word, as `PKG:WORD`" EMIT-STR ;

: LOCAL-HELP ( -- )
   LOCALBAD-GROUP? IF
      s" remove " EMIT-STR  TOK-SPAN  s"  from the locals group" EMIT-STR EXIT
   THEN
   LOCALBAD-READ? IF s" pass the local's value to the quotation on the stack" EMIT-STR EXIT THEN
   s" bind the local outside the quotation, on a path that runs, or move this code into a word of its own"
   EMIT-STR ;

: SIG-HELP ( -- )   SIG-SUBJECT$ SGBAD-FIX ;

: DEAD-HELP ( -- )
   s" remove " EMIT-STR  TOK-SPAN
   s"  and what follows it in this branch, or move that work before " EMIT-STR
   DEADTA @ DEADTU @ >str CODE-SPAN ;

\ A declared type or row variable's letter in backticks.
: NP-GENERIC ( -- )
   s" , or keep the body generic over " EMIT-STR  NPBAD-Q1 @ VAR-SPAN ;
\ A region the body's callees minted, past RGN-MARK, is new at each call, which
\ an output names as a fresh region.
: NP-FRESH ( -- )
   NPBAD-TERM @ T-RES {: t:n :}
   t REGION-ATOM? 0= IF EXIT THEN
   t ATOM>K RGN-MARK @ < IF EXIT THEN
   s" , or, where only outputs name " EMIT-STR  NPBAD-Q1 @ VAR-SPAN
   s" , declare `fresh-region-" EMIT-STR  NPBAD-Q1 @ >U8 EMIT1
   s" ` in its place: each call makes a new region" EMIT-STR ;
: NP-POINTEE ( str -- ) {: s:str :}
   s" declare the pointee the " EMIT-STR  s EMIT-STR
   s" , as `^n` or `^u8`, in place of " EMIT-STR  NPBAD-Q1 @ VAR-SPAN ;
: NP-HELP ( -- )
   NPBAD-KIND @ case
      4 of s" base address reaches" NP-POINTEE endof
      5 of s" null stands in for" NP-POINTEE endof
      3 of s" declare the type the raw storage holds in place of " EMIT-STR
         NPBAD-Q1 @ VAR-SPAN  NP-GENERIC endof
      0 of s" declare " EMIT-STR  NP-FAM-REND  s"  in place of " EMIT-STR
         NPBAD-Q1 @ VAR-SPAN  NP-GENERIC  NP-FRESH endof
      1 of s" write one type variable for " EMIT-STR  NPBAD-Q1 @ VAR-SPAN
         s"  and " EMIT-STR  NPBAD-Q2 @ VAR-SPAN
         s" , or keep the body from making them one type" EMIT-STR endof
      6 of s" run the quotation that yields the output row on every path, or declare the row the body leaves"
         EMIT-STR endof
      8 of s" declare " EMIT-STR  NP-ROW
         s"  as the row the body leaves and read it only where the code is 0: after `code 0<> if code throw then`"
         EMIT-STR endof
      7 of s" declare the cells the body leaves in place of " EMIT-STR  NP-ROW
         s" , or keep the body generic over it" EMIT-STR endof
      s" declare an input that carries " EMIT-STR  NPBAD-Q1 @ VAR-SPAN
      s" , or write a concrete type in its place" EMIT-STR
   endcase ;

: CAP-HELP ( -- )
   s" call a checked word that wraps " EMIT-STR  TOK-SPAN
   TOP-STEP @ IF s"  in place of calling it here"
   ELSE s"  in place of calling it from this body" THEN EMIT-STR ;

: UNSAFE-HELP ( str -- ) {: t:str :}
   t s" evaluate" STR:=CI IF
      s" call `evaluate-closed` in place of " EMIT-STR  t CODE-SPAN EXIT
   THEN
   s" move " EMIT-STR  t CODE-SPAN  s"  out of the body to top level" EMIT-STR ;

: SCOPED-TICK-HELP ( -- )
   s" call " EMIT-STR  TOK-SPAN
   s"  directly where the checker proves its scope instead of ticking it" EMIT-STR ;

: ONE-CELL-HELP ( -- )
   MD-ONE-CELL MD-SUGGEST$ EMIT-STR
   AT-PIN  s"  `" EMIT-STR  CELL-TYPE REND-TYPE  s" `" EMIT-STR  ;AT-PIN ;

: MEMORY-OPEN-HELP ( -- )
   AT-PIN  OPEN-CELL-VAR {: v:n :}
   v 0 = IF ;AT-PIN  MD-MEMORY-OPEN MD-SUGGEST$ EMIT-STR EXIT THEN
   MDIAG-CELL @ T-RES T-UNSTALE PARAM>FAM TFAM-PRODUCT? IF
      s" reach the fields through their accessors, or " EMIT-STR
   THEN
   s" give `" EMIT-STR  v REND-TYPE  s" ` a concrete type" EMIT-STR
   ;AT-PIN ;

: LOCAL-OPEN-HELP ( -- )
   AT-PIN  OPEN-CELL-VAR {: v:n :}
   v 0 = IF ;AT-PIN  MD-LOCAL-OPEN MD-SUGGEST$ EMIT-STR EXIT THEN
   s" give `" EMIT-STR  v REND-TYPE
   s" ` a concrete type in the effect, or take the value apart before binding it" EMIT-STR
   ;AT-PIN ;

: OFF-STEP-HELP ( -- )
   CELL-VAR-SYM {: sym:n :}
   sym 0 <> IF
      s" declare `" EMIT-STR  sym SYM-SPELLING$ EMIT-STR  s" `" EMIT-STR
   ELSE s" declare the word" EMIT-STR THEN
   s"  for the plain cell type it steps, or step `" EMIT-STR
   AT-PIN  CELL-TYPE REND-TYPE  ;AT-PIN  s" ` with `record-at`, which counts in cells" EMIT-STR ;

\ The word stores the type in its mark's bytes, so a type that wide fits it.
: CELL-NARROW-HELP ( -- )
   MEM-BELOW? IF
      s" call it with a type at least " EMIT-STR  MDIAG-MEM @ EMIT-U
      s"  bytes wide in place of `" EMIT-STR  CELL-TYPE REND-TYPE  s" `" EMIT-STR EXIT
   THEN
   s" call it with a type one cell wide in place of `" EMIT-STR  CELL-TYPE REND-TYPE
   s" `, such as `n`" EMIT-STR ;

: WHOLE-CELL-HELP ( -- )
   s" give " EMIT-STR  TOK-SPAN
   s"  a pointer to a cell-wide type, as `^n`, in place of `^" EMIT-STR
   CELL-TYPE REND-TYPE  s" `" EMIT-STR ;

\ A byte through an undeclared cell goes through its byte view; any other type
\ is declared with the cell, but a `does>` clause's data cell stays cell wide.
: RAW-NARROW-HELP ( -- )
   CELL-TYPE CC-U8 MK-CON = IF
      s" convert the cell's address with `byte-view` before its byte use, as `NAME byte-view c@`" EMIT-STR EXIT
   THEN
   CLAUSE-WALK @ 0<>  MDIAG-CELL-VAR @ DOES-CELL @ =  and IF
      s" move the data field whole with `@` and `!`, or give it a cell-wide type, as `^n`, in place of `^" EMIT-STR
      CELL-TYPE REND-TYPE  s" `" EMIT-STR EXIT
   THEN
   s" declare the cell with its type, as `TYPED-VARIABLE NAME " EMIT-STR
   CELL-TYPE REND-TYPE  s" `" EMIT-STR ;

\ A word whose effect names the type is checked as linear; a mover's var is not.
: MOVED-LIN-HELP ( -- )
   s" call a word whose effect names `" EMIT-STR  AT-PIN  CELL-TYPE REND-TYPE  ;AT-PIN
   s" ` in place of " EMIT-STR
   CELL-VAR-SYM {: sym:n :}
   sym 0= IF s" the stack words that move it" EMIT-STR EXIT THEN
   s" `" EMIT-STR  sym SYM-SPELLING$ EMIT-STR  s" `, which moves any type" EMIT-STR ;

\ The type that keeps it may be a primitive's entry (`compile,`), which no program
\ changes, so the help names the other fix too.
: FACT-HELP ( -- )
   MDIAG @ MD-SUGGEST$ EMIT-STR  32 EMIT1  MDIAG-CELL @ FACTS-SPAN
   MDIAG @ MD-FACT-UNSTATED = IF
      s"  in the type that keeps it, or keep a word without " EMIT-STR
   ELSE MDIAG @ MD-LOOP-FACTS = IF
      s" , or carry one without " EMIT-STR
   ELSE
      s"  in the input `" EMIT-STR
      AT-PIN  RS-FOUND RSIDE !  -1 RPOL !  MDIAG-CELL-VAR @ REND-TYPE  1 RPOL !  RS-NONE RSIDE !  ;AT-PIN
      MDIAG @ MD-INPUT-BACK = IF
         s" ` of the type that keeps it, or keep a quotation that hands that input no " EMIT-STR
      ELSE MDIAG @ MD-PASSED-BACK = IF
         s" ` of the type it is passed as, or pass a quotation that hands that input no " EMIT-STR
      ELSE MDIAG @ MD-LOOP-BACK = IF
         s" ` of the type the loop started with, or carry a quotation that hands that input no " EMIT-STR
      ELSE
         s" ` of the quotation's type, or " EMIT-STR
         MDIAG @ MD-FACT-INPUT = IF s" keep it in" ELSE
            MDIAG @ MD-LOOP-HAND = IF s" start the loop with" ELSE s" pass it as" THEN
         THEN EMIT-STR
         s"  a type whose input states no " EMIT-STR
      THEN THEN THEN
   THEN THEN
   MDIAG-CELL @ FACTS-SPAN ;

: FACT-EXTRA-HELP ( -- )
   MDIAG-CELL @ MDIAG-CELL-VAR @ {: extra:n lack:n :}
   lack 0 <> IF
      s" state " EMIT-STR  lack FACTS-SPAN  s"  in place of " EMIT-STR  extra FACTS-SPAN  s"  in"
   ELSE s" drop " EMIT-STR  extra FACTS-SPAN  s"  from" THEN EMIT-STR
   s"  the type " EMIT-STR
   DEND @ 0 <> IF END-SUBJECT  s"  declares, or return" ELSE s" that keeps it, or keep" THEN EMIT-STR
   lack 0 <> IF
      s"  a word with " EMIT-STR  extra FACTS-SPAN  s"  in place of " EMIT-STR  lack FACTS-SPAN
   ELSE s"  a word that also has " EMIT-STR  extra FACTS-SPAN THEN ;

: FACT-ENTRY-HELP ( -- )
   CK-ENTRY-A @ CK-ENTRY-U @ >str {: e:str :}
   s" keep only quotations that do not run `" EMIT-STR  e EMIT-STR
   s" ` here, or call `" EMIT-STR  e EMIT-STR  s" ` outside them" EMIT-STR ;

: LINLOCAL-HELP ( -- )
   s" keep the linear value on the stack and pass it on with stack words, in place of binding it to a local"
   EMIT-STR ;

: UNCK-HELP ( -- )
   s" call a word whose stack effect the checker knows in place of " EMIT-STR
   TOK-SPAN ;

: RETURN-HELP ( -- )
   RSBAD @ 2 = IF
      s" read or pop with `r@` and `r>` only cells this definition pushed with `>r`"
      EMIT-STR EXIT
   THEN
   RSBAD @ 3 = IF
      s" take back with `r>` every cell the quotation pushes with `>r` before its `;]`"
      EMIT-STR EXIT
   THEN
   RSBAD @ 4 = IF
      s" read or pop with `r@` and `r>` only cells this quotation pushed with `>r`"
      EMIT-STR EXIT
   THEN
   RSBAD @ 5 = IF
      s" leave the same return cells, of the same types, on every path that meets here; take back with `r>` before an `exit` or `leave` any cell pushed since the entry"
      EMIT-STR EXIT
   THEN
   RSBAD @ 6 = IF
      s" keep each return cell's type on every pass, or take it back with `r>` before the loop ends"
      EMIT-STR EXIT
   THEN
   RSBAD @ 7 = IF
      s" give it the return cells its effect takes: push or take back cells with `>r` and `r>` before it"
      EMIT-STR EXIT
   THEN
   RSBAD @ 8 = IF
      s" leave the return cells the signature declares: take back with `r>` every cell the body pushes with `>r`, keeping each one's type"
      EMIT-STR EXIT
   THEN
   s" take back with `r>` every cell the definition pushes with `>r` before it exits"
   EMIT-STR ;

\ The word, does> clause or quotation a caller-typed install is in.
: CHOSEN-SITE ( -- )
   MDIAG-CELL-VAR @ 1 = IF s" this quotation" EMIT-STR EXIT THEN
   CLAUSE-WALK @ IF
      s" the `does>` clause of " EMIT-STR  DOES-NA @ DOES-NU @ >str CODE-SPAN EXIT
   THEN
   NM-SPAN CODE-SPAN ;

\ A caller-typed install: make the callable where it is installed or declare
\ the defer narrower; a parameter's named tail is written as a callback tail.
: CHOSEN-HELP ( -- )
   MDIAG-CELL-VAR @ 2 = IF
      s" write the parameter as `[ -- ]`: without a row name it runs on any stack" EMIT-STR EXIT
   THEN
   MDIAG @ MD-SUGGEST$ EMIT-STR  CHOSEN-SITE
   s" , or declare " EMIT-STR  DEFER-SPAN  s"  with the types " EMIT-STR
   CHOSEN-SITE  s"  takes" EMIT-STR ;

: NARROW-IS-HELP ( -- )
   s" install a callable whose effect works for every type " EMIT-STR  DEFER-SPAN
   s" 's effect names, or declare " EMIT-STR  DEFER-SPAN
   s"  with the types this one takes" EMIT-STR ;

: DIAG-HELP ( -- )
   DKIND {: k:n :}
   k RF-MISMATCH = IF
      DEND @ 0= IF TAKES-HELP EXIT THEN
      AT-PIN  DACT @ ROW-VALUES DEXP @ ROW-VALUES =  ;AT-PIN IF
         RAW-VALUE-HELP? IF EXIT THEN
      THEN
      END-HELP EXIT
   THEN
   k RF-UNDEF = IF
      PIN-TOK$ LOCALS-END? IF LOCALS-END-HELP EXIT THEN
      PIN-TOK$
      \ Only a call in the open body may become `recurse`: not a top-level step or
      \ a tick (no xt).
      TOP-STEP @ 0=  PIN-BODY-CALL @ 0 <>  and
      IF NMA @ NMU @ ELSE NMA @ 0 THEN >str
      UNDEF-HELP EXIT
   THEN
   k RF-KEYWORD = IF PIN-TOK$ KEYWORD-HELP EXIT THEN
   k RF-IMM = IF PIN-TOK$ IMM-HELP EXIT THEN
   k RF-QUAL = IF QUAL-HELP EXIT THEN
   k RF-LOCAL = IF LOCAL-HELP EXIT THEN
   k RF-SIG = IF SIG-HELP EXIT THEN
   k RF-DEAD = IF DEAD-HELP EXIT THEN
   k RF-NP = IF NP-HELP EXIT THEN
   k RF-CAP = IF CAP-HELP EXIT THEN
   k RF-UNSAFE = IF PIN-TOK$ UNSAFE-HELP EXIT THEN
   k RF-LINLOCAL = IF LINLOCAL-HELP EXIT THEN
   k RF-REASON = IF
      MDIAG @ MD-SCOPED-TICK = IF SCOPED-TICK-HELP EXIT THEN
      MDIAG @ MD-ONE-CELL = IF ONE-CELL-HELP EXIT THEN
      MDIAG @ MD-OFF-STEP = IF OFF-STEP-HELP EXIT THEN
      MDIAG @ MD-CELL-NARROW = IF CELL-NARROW-HELP EXIT THEN
      MDIAG @ MD-WHOLE-CELL = IF WHOLE-CELL-HELP EXIT THEN
      MDIAG @ MD-RAW-NARROW = IF RAW-NARROW-HELP EXIT THEN
      MDIAG @ MD-MOVED-LINEAR = IF MOVED-LIN-HELP EXIT THEN
      MDIAG @ MD-MEMORY-OPEN = IF MEMORY-OPEN-HELP EXIT THEN
      MDIAG @ MD-LOCAL-OPEN = IF LOCAL-OPEN-HELP EXIT THEN
      MDIAG @ MD-DOES-ENTRY = IF
         CK-ENTRY-A @ CK-ENTRY-U @ >str {: e:str :}
         s" a word it creates may run while the build loads; keep `" EMIT-STR  e EMIT-STR
         s" ` out of the clause and let `" EMIT-STR  e EMIT-STR
         s" ` call the words it creates" EMIT-STR EXIT
      THEN
      MDIAG @ MD-FACT-EXTRA = IF FACT-EXTRA-HELP EXIT THEN
      MDIAG @ MD-FACT-ENTRY = IF FACT-ENTRY-HELP EXIT THEN
      MDIAG @ MD-FACT-UNSTATED =  MDIAG @ MD-FACT-INPUT = or  MDIAG @ MD-FACT-PASSED = or
      MDIAG @ MD-INPUT-BACK = or  MDIAG @ MD-PASSED-BACK = or  MDIAG @ MD-LOOP-FACTS = or
      MDIAG @ MD-LOOP-HAND = or  MDIAG @ MD-LOOP-BACK = or IF
         FACT-HELP EXIT
      THEN
      MDIAG @ MD-CALLABLE-CHOSEN = IF CHOSEN-HELP EXIT THEN
      NARROW-AT-IS? IF NARROW-IS-HELP EXIT THEN
      STALE-ROW-READ? IF
         DEND @ 0 <> IF s" return them" ELSE s" pass them on" THEN EMIT-STR
         s"  where the code is 0: after `code 0<> if code throw then`" EMIT-STR EXIT
      THEN
      MDIAG @ MD-SUGGEST$ EMIT-STR EXIT
   THEN
   k RF-UNCHECKABLE = IF UNCK-HELP EXIT THEN
   k RF-RETURN = IF RETURN-HELP EXIT THEN
   s" render: a rejection with no help" EXIT-STATUS:INTERNAL die ;

\ The record of a does> head that creates no word, placed at its `does>` token
\ t, for a reader that judges the head without CHECK; the caller ends it.
: DOES-UNMADE-OPEN ( str -- ) {: t:str :}
   MD-DOES-UNMADE MD-CODE$ REJECTION:OPEN
   MD-DOES-UNMADE MD-REASON$ EMIT-STR
   t REJECTION:AT  MD-DOES-UNMADE MD-LABEL$ EMIT-STR
   REJECTION:HELP  MD-DOES-UNMADE MD-SUGGEST$ EMIT-STR ;

\ The notes and the help; an ambiguous family's packages note and help are
\ one part.
: DIAG-ADVICE ( -- )
   DKIND RF-SIG =  SGBAD-AMBIG?  and IF SIG-SUBJECT$ drop SGBAD-AMBIG-HELP EXIT THEN
   DIAG-NOTES
   REJECTION:HELP  DIAG-HELP ;

: DIAG-RECORD ( -- )
   DKIND RF-REASON =  MDIAG @ MD-LITERAL-RANGE =  and IF
      DIAG-TOKEN REJECTION:LITERAL-RANGE  REJECTION:KEEP EXIT
   THEN
   DKIND RF-REASON =  MDIAG @ MD-CHAR-TOO-LONG =  and IF
      DIAG-TOKEN REJECTION:CHAR-TOO-LONG  REJECTION:KEEP EXIT
   THEN
   DCODE REJECTION:OPEN  DIAG-MESSAGE
   DIAG-PLACE REJECTION:AT
   \ The message names a built local by its index, never by its listing token.
   DKIND RF-REASON =  MDIAG @ MD-LOCAL-ENDED =  MDIAG @ MD-LOCAL-UNBOUND = or  and
   IF REJECTION:NO-WORD THEN
   DIAG-LABEL
   DIAG-ADVICE
   REJECTION:KEEP ;
\ A return-stack rejection shows its return rows, any other its stack rows.
: DIAG-PRINT
   0 RQM !  NAMES-RESET  AT-PIN DECLARED-NAMES ;AT-PIN
   DKIND RF-RETURN = IF RS-ROWS ELSE DEXP @ DACT @ THEN
   [: DIAG-RECORD ;] ROWS-COUNTED ;



: TDECL-TITLE ( str str str -- ) {: c:str ks:str fs:str :}
   c REJECTION:OPEN
   s" bad " EMIT-STR  ks EMIT-STR  s"  declaration" EMIT-STR
   fs STR:LEN 0 > IF s"  `" EMIT-STR  fs EMIT-STR  96 EMIT1 THEN ;
\ A rejected declaration of a kind and family: its token labeled with the
\ reason, the word it names as a `word` note unless empty, the fix as help.
\ The caller ends the record.
: TDECL-DIAG ( str str str str str str -- )
   {: ks:str fs:str ts:str ws:str xs:str ns:str :}
   s" E-BAD-DECLARATION" ks fs TDECL-TITLE
   ts REJECTION:AT  ws EMIT-STR
   ns STR:LEN 0 > IF s" word" REJECTION:NOTE  ns EMIT-STR THEN
   REJECTION:HELP  xs EMIT-STR ;

\ Why REC-SIG left a certified sig-less word unrecorded, by RQM's cause.
: REC-REJECT-WHY ( -- )
   RQM @ UNSAID-RETURN = IF
      s" quotation return-stack clause the effect text cannot say" EMIT-STR EXIT
   THEN
   RQM @ UNSAID-STALE = IF
      s" a cell `catch` may have overwritten, in inferred effect" EMIT-STR EXIT
   THEN
   RQM @ UNSAID-SCOPE = IF
      s" a live scope's type in inferred effect, which the effect text cannot say" EMIT-STR EXIT
   THEN
   RQM @ UNSAID-HIDDEN = IF
      s" a hidden family cell apart from its family in inferred effect" EMIT-STR EXIT
   THEN
   s" a type the effect text cannot say in inferred effect" EMIT-STR ;

\ The fix for REC-REJECT-WHY's reason, for the word ns. Past the return clause and
\ the stale cell, a cause is a gap in the effect text that only Habu can close.
: REC-REJECT-HELP ( str -- ) {: ns:str :}
   RQM @ UNSAID-RETURN = IF
      s" balance `>r` and `r>` inside each quotation `" EMIT-STR  ns EMIT-STR
      s" ` returns" EMIT-STR EXIT
   THEN
   RQM @ UNSAID-STALE = IF  MD-STALE-READ MD-SUGGEST$ EMIT-STR EXIT  THEN
   s" report `" EMIT-STR  ns EMIT-STR
   s" ` to Habu: its effect text has no spelling for this yet" EMIT-STR ;

\ W-EFFECT-NOT-RECORDED warns that the word certified and loaded, but a later
\ call rejects it as undefined; the run's status stands. It names the word as
\ its source token is spelled.
: REC-REJECT-DIAG ( -- )
   NM-SPAN {: ns:str :}
   s" W-EFFECT-NOT-RECORDED" REJECTION:WARN
   s" the effect of `" EMIT-STR  ns EMIT-STR
   s" ` cannot be recorded, so a later call of it is rejected as undefined"
   EMIT-STR
   NM-SPAN REJECTION:AT  s" effect not recorded" EMIT-STR
   s" reason" REJECTION:NOTE  REC-REJECT-WHY
   REJECTION:HELP  ns REC-REJECT-HELP
   REJECTION:KEEP ;

\ A sig-less word's inferred effect is recorded (CHECKER-USIG-CERT-CURRENT) unless
\ its text sets RQM.
: REC-SIG ( str -- )
   {: ns:str :}
   1 RQ-ONCE !  [: REND-SIG drop ;] [: 0 RQ-ONCE ! ;] finally
   RQM @ 0 = IF
      ns CHECKER-USIG-CERT-CURRENT
      EXIT
   THEN
   BROW @ DCUR @ CHECK-UNRECORDED!
   REC-REJECT-DIAG ;

\ The text of a rejected `cast:` or `linear:` declaration.
package CAST-ERROR
: CODE$ ( n -- str ) {: code:n :}
   code E-CAST-ARITY = IF s" E-CAST-ARITY" EXIT THEN
   code E-CAST-CLASS = IF s" E-CAST-CLASS" EXIT THEN
   code E-CAST-FAM = IF s" E-CAST-FAM" EXIT THEN
   code E-CAST-LINEAR = IF s" E-CAST-LINEAR" EXIT THEN
   code E-CAST-MINT = IF s" E-CAST-MINT" EXIT THEN
   code E-CAST-SCOPE = IF s" E-CAST-SCOPE" EXIT THEN
   code E-LINEAR-PAYLOAD = IF s" E-LINEAR-PAYLOAD" EXIT THEN
   code E-LINEAR-OWNER = IF s" E-LINEAR-OWNER" EXIT THEN
   code E-LINEAR-SCOPE = IF s" E-LINEAR-SCOPE" EXIT THEN
   s" checker: a cast rejection with no code name" EXIT-STATUS:INTERNAL die ;
\ E-CAST-FAM's label is the parse's: only PARSE raises it, with SGBAD set. Each
\ E-CAST-ARITY case gives its own label.
: LABEL$ ( n -- str ) {: code:n :}
   code E-CAST-CLASS = IF s" a retype no cast may make" EXIT THEN
   code E-CAST-FAM = IF s" the signature does not parse here" SGBAD-LABEL$ EXIT THEN
   code E-CAST-LINEAR = IF s" a linear value would change hands" EXIT THEN
   code E-CAST-MINT = IF s" mints outside a private section" EXIT THEN
   code E-CAST-SCOPE = IF s" not a view cast this place may declare" EXIT THEN
   code E-LINEAR-PAYLOAD = IF s" not one token and a payload it may carry" EXIT THEN
   code E-LINEAR-OWNER = IF s" declared outside the type's package" EXIT THEN
   code E-LINEAR-SCOPE = IF s" outside its owner's private section" EXIT THEN
   s" checker: a cast rejection with no label" EXIT-STATUS:INTERNAL die ;
: WORD$ ( -- str ) WORD-A @ WORD-U @ >str ;
: SIG$ ( -- str ) SIG-A @ SIG-U @ >str ;
\ The message: the declaration in backticks, why ws, then the token TOKEN!
\ named in backticks.
: TITLE ( str -- ) {: ws:str :}
   s" in `" EMIT-STR  KEY-A @ KEY-U @ >str EMIT-STR  32 EMIT1  WORD$ EMIT-STR
   s" `, " EMIT-STR  ws EMIT-STR
   TOK-U @ 0 > IF
      s"  `" EMIT-STR  TOK-A @ TOK-U @ >str EMIT-STR  96 EMIT1
   THEN ;
\ The token the record places: TOKEN!'s when the signature holds it (a package
\ name it named is no source), else the declared name.
: SPOT$ ( -- str )
   TOK-A @ SIG-A @ - {: d:n :}
   TOK-U @ 0 >  d 0 >= and  d SIG-U @ < and IF TOK-A @ TOK-U @ >str EXIT THEN
   WORD$ ;
;package

global
\ `+` and `cell+` reject a layout pointee; bounds stay the caller's.
: record-at ( ^a n -- ^a ) cells + ;  INTRINSIC-RECORD-AT INTRINSIC

;package
