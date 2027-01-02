\ check-walk.f - the checker's walk over a definition, which calls the type registry
\ and the diagnostics that load before it.

\ The longest effect a row states. The source pre-verifier rejects a longer one
\ at the same bound.
$100 constant GENR-SIG-CAP

package CHECK
EXPORT BODY-ITEMS:EFFECT-CELL
EXPORT TFAM:EFFECT-ROWS-ON
EXPORT TFAM:EFFECT-TYPE
EXPORT TFAM:TFAM-GENERATOR
EXPORT TFAM:INIT-FIELD-NAME?
EXPORT TFAM:INIT-RECORD?
EXPORT TFAM:SUMV-FROM-CTOR-SYM
EXPORT TFAM:SUMV-TAG@
EXPORT TFAM:TFAM-CONSTRUCT-FAM
EXPORT TFAM:TFAM-CONSTRUCT-NODE
EXPORT TFAM:TFAM-CONSTRUCT-STEP
EXPORT TFAM:TFAM-CTOR-STEP?
EXPORT TFAM:TFAM-ENUM?
EXPORT TFAM:TFAM-INST-PLACES
EXPORT TFAM:TFAM-MATCH-FAM
EXPORT TFAM:TFAM-MATCH-NODE
EXPORT TFAM:TFAM-MATCH-PAY
EXPORT TFAM:TFAM-MATCH-VARIANT
EXPORT TFAM:TFAM-MEMBER-STEP?
EXPORT TFAM:TFAM-NICHE?
EXPORT TFAM:TFAM-SUM?
EXPORT TFAM:TFC-PADS-SETTLE
EXPORT TFAM:TFL-VPADS

: EV-VARIANT ( n n n -- )
   {: kind:n fam:n vid:n :}
   kind  vid SUMV-TAG@  fam vid TFL-VPADS  EVENT! ;

\ The type a callback takes on top of its input row, 0 when its type shows no input.
: CALLBACK-VIEW ( n -- n )
   T-RES BEGIN dup TAG T-FORALL = WHILE F>BODY T-RES REPEAT
   dup TAG T-QUOT <> IF drop 0 EXIT THEN
   Q>DIN R-RES dup TAG S-PUSH <> IF drop 0 EXIT THEN
   P>TYPE T-RES dup HIDDEN-PARAM? IF MK-LOGICAL THEN ;

\ A callback taking a `root<a>` view may BIND, which needs the frame WITH-MUT
\ opened at the view's base; a parent of another settled region cannot feed it.
: ROOT-INIT-OK? ( n n -- bool ) {: supplied:n parent:n :}
   supplied CALLBACK-VIEW {: view:n :}
   view 0= IF RES-TRUE EXIT THEN
   view MUT-VIEW? 0= IF RES-TRUE EXIT THEN
   view 2 PARAM>ARG ROOT-REGION? 0= IF RES-TRUE EXIT THEN
   parent 2 PARAM>ARG T-RES {: region:n :}
   region ROOT-REGION? region ISVAR or ;

\ WITH-INIT is the only public entry that changes a byte view's element.
\ Its dictionary code entry authenticates this transition.
: SCOPE-INIT-STEP ( -- )
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 4 C2-UNDERFLOW EXIT THEN
   {: callback-node:n :}
   callback-node P>TYPE T-RES {: supplied:n :}
   callback-node P>REST R-RES dup TAG S-PUSH <> IF drop 4 C2-UNDERFLOW EXIT THEN
   {: value-node:n :}
   value-node P>TYPE T-RES {: value-cell:n :}
   value-cell HIDDEN-PARAM? IF value-cell MK-LOGICAL ELSE value-cell THEN {: value:n :}
   value INIT-VALUE-OK? 0= IF value MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   value INIT-RECORD? 0= IF
      drop drop drop value MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   {: width:n bytes:n align:n :}
   value-node P>REST width 1- SCOPE-INIT-DROP R-RES dup TAG S-PUSH <> IF
      drop width 3 + C2-UNDERFLOW EXIT THEN
   {: parent-node:n :}
   parent-node P>TYPE T-RES {: parent-cell:n :}
   parent-node P>REST {: rest:n :}
   parent-cell HIDDEN-PARAM? IF parent-cell MK-LOGICAL ELSE parent-cell THEN {: parent:n :}
   parent TAG T-STALE = IF parent parent STALE-WHY C2-REJECT EXIT THEN
   parent MUT-VIEW? 0= IF
      PE-U8 C2-WANT-MUT parent C2-PARENT-MISMATCH EXIT THEN
   \ The whole view pairs, so its element slot pairs strictly: `n` is not `u8`.
   PE-U8 C2-WANT-MUT {: want:n :}
   parent want UNIFY-EXACT 0= IF want parent C2-PARENT-MISMATCH EXIT THEN
   parent 1 PARAM>ARG T-RES {: ceiling:n :}
   supplied TAG T-FORALL = IF
      supplied F>DOMAIN BIND-CHILD <>
      supplied F>PARENT 0= or supplied F>SECOND 0= or IF
         supplied MD-C2-BINDER C2-REJECT EXIT THEN
      supplied F>PARENT ceiling UNIFY-EXACT 0=
      supplied F>SECOND value UNIFY-EXACT 0= or IF
         supplied MD-C2-BINDER C2-REJECT EXIT THEN
   THEN
   supplied parent ROOT-INIT-OK? 0= IF parent MD-C2-ROOT-INIT C2-REJECT EXIT THEN
   ceiling value SCOPE-DOUBLE-FRESH {: scope:n :}
   supplied TAG T-FORALL = IF
      supplied F>BODY scope 1 SCOPE-INST
      DCUR @ P>REST MK-PUSH DCUR !
   THEN
   FRESH MK-ROW {: r:n :}
   FRESH MK-ROW {: s:n :}
   FRESH MK-ROW {: u:n :}
   parent scope value SCOPE-INIT-VIEW {: view:n :}
   view r PUSH-LOGICAL view s PUSH-LOGICAL u u MK-QUOT {: callback:n :}
   callback value parent r PUSH-LOGICAL PUSH-LOGICAL MK-PUSH
   parent s PUSH-LOGICAL {: output:n :}
   output SCOPE-RECORDED-STEP
   OK @ 0= IF EXIT THEN
   scope SCOPE-EXTERIOR-XT IF
      SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT EXIT THEN
   TSTART @ 1 0 0 width WF-ADD-FULL
   REC-ON @ IF
      REC-IX @ width bytes CW-INIT-WIDTH CWIN-ADD
      REC-IX @ align 0 CW-INIT-ALIGN CWIN-ADD
   THEN ;

: SCOPE-RECORDS-STEP ( -- )
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 5 C2-UNDERFLOW EXIT THEN
   {: callback-node:n :}
   callback-node P>TYPE T-RES {: supplied:n :}
   callback-node P>REST R-RES dup TAG S-PUSH <> IF drop 5 C2-UNDERFLOW EXIT THEN
   {: value-node:n :}
   value-node P>TYPE T-RES {: value-cell:n :}
   value-cell HIDDEN-PARAM? IF value-cell MK-LOGICAL ELSE value-cell THEN {: value:n :}
   value INIT-VALUE-OK? 0= IF value MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   value INIT-RECORD? 0= IF
      drop drop drop value MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   {: width:n bytes:n align:n :}
   value-node P>REST width 1- SCOPE-INIT-DROP R-RES dup TAG S-PUSH <> IF
      drop width 4 + C2-UNDERFLOW EXIT THEN
   {: count-node:n :}
   count-node P>REST R-RES dup TAG S-PUSH <> IF drop width 4 + C2-UNDERFLOW EXIT THEN
   {: parent-node:n :}
   parent-node P>TYPE T-RES {: parent-cell:n :}
   parent-node P>REST {: rest:n :}
   parent-cell HIDDEN-PARAM? IF parent-cell MK-LOGICAL ELSE parent-cell THEN {: parent:n :}
   parent TAG T-STALE = IF parent parent STALE-WHY C2-REJECT EXIT THEN
   parent MUT-VIEW? 0= IF
      PE-U8 C2-WANT-MUT parent C2-PARENT-MISMATCH EXIT THEN
   \ The whole view pairs, so its element slot pairs strictly: `n` is not `u8`.
   PE-U8 C2-WANT-MUT {: want:n :}
   parent want UNIFY-EXACT 0= IF want parent C2-PARENT-MISMATCH EXIT THEN
   parent 1 PARAM>ARG T-RES {: ceiling:n :}
   supplied TAG T-FORALL = IF
      supplied F>DOMAIN BIND-CHILD <>
      supplied F>PARENT 0= or supplied F>SECOND 0= or IF
         supplied MD-C2-RECORDS-BINDER C2-REJECT EXIT THEN
      supplied F>PARENT ceiling UNIFY-EXACT 0=
      supplied F>SECOND value UNIFY-EXACT 0= or IF
         supplied MD-C2-RECORDS-BINDER C2-REJECT EXIT THEN
   THEN
   ceiling value SCOPE-DOUBLE-FRESH {: scope:n :}
   supplied TAG T-FORALL = IF
      supplied F>BODY scope 1 SCOPE-INST
      DCUR @ P>REST MK-PUSH DCUR !
   THEN
   FRESH MK-ROW {: r:n :}
   FRESH MK-ROW {: s:n :}
   FRESH MK-ROW {: u:n :}
   parent scope value SCOPE-RECORDS-TYPE {: records:n :}
   records r PUSH-LOGICAL records s PUSH-LOGICAL u u MK-QUOT {: callback:n :}
   parent r PUSH-LOGICAL PE-N swap MK-PUSH
   value swap PUSH-LOGICAL callback swap MK-PUSH
   parent s PUSH-LOGICAL RECORDED-STEP
   OK @ 0= IF EXIT THEN
   scope SCOPE-EXTERIOR-XT IF
      SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT EXIT THEN
   TSTART @ 1 0 0 width WF-ADD-FULL
   REC-ON @ IF
      REC-IX @ width bytes CW-INIT-WIDTH CWIN-ADD
      REC-IX @ align 0 CW-INIT-ALIGN CWIN-ADD
   THEN ;

: SCOPE-RECORD-STEP ( -- )
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 4 C2-UNDERFLOW EXIT THEN
   dup P>TYPE T-RES {: supplied:n :}
   P>REST R-RES dup TAG S-PUSH <> IF drop 4 C2-UNDERFLOW EXIT THEN
   P>REST R-RES dup TAG S-PUSH <> IF drop 4 C2-UNDERFLOW EXIT THEN
   dup P>TYPE T-RES {: parent-cell:n :}
   P>REST {: rest:n :}
   parent-cell HIDDEN-PARAM? IF parent-cell MK-LOGICAL ELSE parent-cell THEN {: parent:n :}
   parent TAG T-STALE = IF parent parent STALE-WHY C2-REJECT EXIT THEN
   parent RECORDS? 0= IF
      C2-WANT-RECORDS parent C2-PARENT-MISMATCH EXIT THEN
   parent 3 PARAM>ARG {: value:n :}
   value INIT-VALUE-OK? 0= IF value MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   value INIT-RECORD? 0= IF
      drop drop drop value MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   {: width:n bytes:n align:n :}
   parent 1 PARAM>ARG T-RES {: ceiling:n :}
   supplied TAG T-FORALL = IF
      supplied F>DOMAIN BIND-CHILD <> supplied F>PARENT 0= or IF
         supplied MD-C2-CHILD-BINDER C2-REJECT EXIT THEN
      supplied F>PARENT ceiling UNIFY-EXACT 0= IF
         supplied MD-C2-CHILD-BINDER C2-REJECT EXIT THEN
   THEN
   ceiling SCOPE-CHILD-FRESH {: scope:n :}
   supplied TAG T-FORALL = IF
      supplied F>BODY scope 1 SCOPE-INST
      DCUR @ P>REST MK-PUSH DCUR !
   THEN
   FRESH MK-ROW {: r:n :}
   FRESH MK-ROW {: s:n :}
   FRESH MK-ROW {: u:n :}
   parent scope SCOPE-RECORD-VIEW {: view:n :}
   view r PUSH-LOGICAL view s PUSH-LOGICAL u u MK-QUOT {: callback:n :}
   parent r PUSH-LOGICAL PE-N swap MK-PUSH callback swap MK-PUSH
   parent s PUSH-LOGICAL RECORDED-STEP
   OK @ 0= IF EXIT THEN
   scope SCOPE-EXTERIOR-XT IF
      SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT EXIT THEN
   TSTART @ 1 0 0 width WF-ADD-FULL
   REC-ON @ IF
      REC-IX @ width bytes CW-INIT-WIDTH CWIN-ADD
      REC-IX @ align 0 CW-INIT-ALIGN CWIN-ADD
   THEN ;

\ WITH-FIELD lends from a view of an initialized record.
: FIELD-PARENT-MISMATCH ( n -- ) {: parent:n :}
   FRESH MK-VAR FRESH MK-VAR SCOPE-INIT-ELEM C2-WANT-MUT
   parent C2-PARENT-MISMATCH ;

\ The selector is a token, never a runtime field id. The callback may change
\ the field, but it cannot return the child view or the projected region.
: SCOPE-FIELD-STEP ( str -- ) {: name:str :}
   DCUR @ R-RES dup TAG S-PUSH <> IF drop 3 C2-UNDERFLOW EXIT THEN
   dup P>TYPE T-RES {: supplied:n :}
   DCUR @ SCOPE-FIELD-MAY-THROW? {: may-throw:bool :}
   supplied TAG T-QUOT =  supplied INH-OWN? 0= and IF supplied INH-CHARGE THEN
   P>REST R-RES dup TAG S-PUSH <> IF drop 3 C2-UNDERFLOW EXIT THEN
   dup P>TYPE T-RES {: parent-cell:n :}
   P>REST {: rest:n :}
   parent-cell HIDDEN-PARAM? IF parent-cell MK-LOGICAL ELSE parent-cell THEN {: parent:n :}
   parent TAG T-STALE = IF parent parent STALE-WHY C2-REJECT EXIT THEN
   parent MUT-VIEW? 0= IF parent FIELD-PARENT-MISMATCH EXIT THEN
   parent 3 PARAM>ARG T-RES {: initialized:n :}
   initialized TAG T-PARAM <> IF parent FIELD-PARENT-MISMATCH EXIT THEN
   initialized PARAM>FAM C2-INIT-FAM @ <> IF
      parent FIELD-PARENT-MISMATCH EXIT THEN
   initialized 0 PARAM>ARG T-RES {: init-scope:n :}
   initialized 1 PARAM>ARG T-RES {: record:n :}
   record INIT-VALUE-OK? 0= IF record MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   record INIT-RECORD? nip nip nip 0= IF
      record MD-C2-INIT-RECORD C2-REJECT EXIT THEN
   record name INIT-FIELD-NAME? 0= IF
      2drop drop record MD-C2-FIELD-UNKNOWN C2-REJECT EXIT THEN
   {: descriptor:n off:n bytes:n :}
   descriptor FIELD-INNER {: field:n :}
   parent 1 PARAM>ARG T-RES {: ceiling:n :}
   supplied ceiling SCOPE-FIELD-SCHEME? 0= IF
      supplied MD-C2-FIELD-BINDER C2-REJECT EXIT THEN
   ceiling SCOPE-CHILD-FRESH {: child:n :}
   parent descriptor SCOPE-FIELD-REGION {: projected:n :}
   supplied ceiling child projected SCOPE-FIELD-OPEN
   OK @ 0= IF EXIT THEN
   DCUR @ RCUR @ CALL-OPEN
   parent child projected init-scope field SCOPE-FIELD-CALLBACK
   OK @ 0= IF EXIT THEN
   child SCOPE-EXTERIOR-XT projected SCOPE-EXTERIOR-XT or IF
      SCOPE-WITNESS @ MD-C2-ESCAPE C2-REJECT EXIT THEN
   THROW-CUR? may-throw or IF CALL-THROW-EDGE THEN
   off bytes SCOPE-FIELD-FACTS ;

: SCOPE-FIELD-TOK ( str -- )
   EV-OPERAND                       \ the loaned field's name; the loan step compiles it
   0 FIELD-LOAN-PENDING !
   SCOPE-FIELD-STEP ;

\ The tokens a call of sym reads, -1 when not one count: its kept `parses:` count, else
\ its facts'.
: CALL-READS ( n -- n ) {: sym:n :}
   sym PDECL-FIND {: cnt:n t:str kept:bool :}
   kept IF t STR:LEN 0= IF cnt ELSE -1 THEN EXIT THEN
   sym NORET-READS@ ;

\ Adds a read of N tokens, -1 for no one count, to READN. Inside an open frame or after
\ an exit the paths may read different counts, so the body has none.
: READS-ADD ( n -- ) {: n:n :}
   READN @ 0 < IF EXIT THEN
   n 0 <  #CFC @ 0 > or  XSET @ 0 <> or IF -1 READN ! EXIT THEN
   READN @ n + READN ! ;

: DO-TOK-BODY ( str -- ) {: s:str :}
   0 CURSYM !
   s LITERAL-TOK? IF EXIT THEN
   s TOK-INTRINSIC {: id:n :}
   s BIND-SOURCE-CALL
   TOP-STEP @ 0= IF TOK-SYM @ DECLARATION-SYM? IF REJECT-UNSAFE EXIT THEN THEN
   \ Read before an identity arm takes the token (`create` keeps its axiom). Only
   \ a call that runs when the word runs gives facts: an admitted immediate does not.
   TSTART @ s STR:LEN POSTPONED-REC NULLABLE:SOME?
   data-base EFFECT-CELL + @ 0 <>  and {: built:bool :}
   POST-ON @ 0=  built 0= and {: runs:bool :}
   s TOK-SYM @ TOK-IMM @ IMM-READS 0 <  runs 0= or IF
      TOK-SYM @ CTL-INHERITED-SYM {: f:n :}
      f INH-JOIN  TOK-SYM @ ACTS-NOTE
      f CTL-READS and 0 <> IF runs IF TOK-SYM @ CALL-READS ELSE -1 THEN READS-ADD THEN
   THEN
   id DEFINER-TOK IF STEP-FAULTS! EXIT THEN
   id MEMORY-ID? IF STEP-FAULTS! THEN
   id INTRINSIC-CELL-FETCH = IF CELL-FETCH-TOK EXIT THEN
   id INTRINSIC-ATOMIC-FETCH = IF
      DCUR @ ROW-TOP-POINTEE NULLABLE-POINTEE? IF CELL-FETCH-TOK EXIT THEN
      RES-FALSE CELL-FETCH-STEP EXIT
   THEN
   id INTRINSIC-CELL-STORE = IF RES-TRUE CELL-STORE-TOK EXIT THEN
   id ONE-CELL-STORE? IF
      id INTRINSIC-CODE-CELL-STORE = XT-DECL !
      DCUR @ ROW-TOP-POINTEE NULLABLE-POINTEE?
      id INTRINSIC-CODE-CELL-STORE <> and
      CELL-STORE-TOK EXIT
   THEN
   id INTRINSIC-ATOMIC-CAS = IF ATOMIC-CAS-TOK EXIT THEN
   id INTRINSIC-RAW-FIELD = IF RAW-FIELD-TOK? IF EXIT THEN THEN
   TOK-SYM @ CURSYM !
   TOK-SCOPE-KIND dup 2 = IF SCOPE-CHILD-STEP EXIT THEN
   dup 3 = IF drop SCOPE-MUT-ROOT-STEP EXIT THEN
   dup 4 = IF SCOPE-CHILD-STEP EXIT THEN
   dup 5 = IF drop SCOPE-INIT-STEP EXIT THEN
   dup 6 = IF drop SCOPE-RECORDS-STEP EXIT THEN
   dup 7 = IF drop SCOPE-RECORD-STEP EXIT THEN
   dup 8 = IF drop REC-IX @ FIELD-LOAN-ORD ! TSTART @ FIELD-LOAN-OFF !
      -1 FIELD-LOAN-PENDING ! EXIT THEN drop
   \ a call to a definer, counted for the straight-line-wrapper rule above. A
   \ top-level step's is not: it walks no body, and the next record published is
   \ the one the definer makes when it runs, which is no wrapper.
   TOP-STEP @ 0= IF
      CURSYM @ NORET-CREATES@ dup 0 <> IF
         WRAPC !  WRAPN @ 1 + WRAPN !  WRAP-MADE!
      ELSE drop THEN
   THEN
   FEP-CLEAR
   CURSYM @ CHECKER-FIND-USIG-SYM drop
   CURSYM @ TFAM-CTOR-STEP? IF EXIT THEN
   CURSYM @ TFAM-MEMBER-STEP? IF EXIT THEN
   FEP-HIT? IF
      CURSYM @ CALL-AUTHORITY
      dup CALL-REJECTED = IF drop -1 CAPREQ !  0 OK !  -1 FAILSET !  EXIT THEN
      dup CALL-RECOVERS = IF
         \ A top-level step tells at the word (STEP-LOSES, CHECK-RUN:UNTOLD-OF).
         FEP@ ER.ACTIVE @ EFF-UNTOLD?  TOP-STEP @ 0=  and IF drop CURSYM @ USE-UNKNOWN EXIT THEN
         RES-TRUE RECOVERY-USED!
      THEN
      CALL-PRIMS <> IF
         FEP@ {: h:^ :}
         h EFF-APPLY  h CALL-CLASS-NOTE  CURSYM @ h LEFT-TYPES EXIT
      THEN
   THEN
   CURSYM @ TRY-PRIMS IF EXIT THEN
   TSEEN @ 0 <> IF TCLOSE @ E-PTR EFF-APPLY EXIT THEN
   \ The load compiles a word its lookup found, though no checker symbol or
   \ primitive entry types it, so only the check fails the call.
   TOK-LIVE-REC @ IF s CALL-UNDEFINED drop EXIT THEN
   s REJECT-UNDEFINED ;

\ The ordinal of the catch whose code proof pf holds, else 0.
: CAUGHT-ORD ( n -- n )
   dup 0= IF EXIT THEN
   dup CP-KIND CP-CODE <> IF drop 0 EXIT THEN
   CP-TYPE ;

\ After a step of the engine's `throw` from stack row pre: when the code it
\ popped is one a catch answered, the token's event takes that catch's ordinal
\ as a1.
: THROW-ON-EVENT ( n -- ) {: pre:n :}
   TOK-CTL @ CTL-CORE-OP and 0= IF EXIT THEN
   pre R-RES dup TAG S-PUSH <> IF drop EXIT THEN
   P>PROOF CAUGHT-ORD dup 0= IF drop EXIT THEN
   CURSYM @ s" throw" PE-SYM-OF <> IF drop EXIT THEN
   EV-A1 ! ;

\ A call of a word not the engine's that may throw takes as a1 the ordinal of
\ the catch behind the topmost caught cell it popped from row pre, if any.
: HOP-EVENT ( n -- ) {: pre:n :}
   TOK-CTL @ CTL-CORE-OP and 0 <> IF EXIT THEN
   THROW-CUR? 0= IF EXIT THEN
   EV-HIT @ 0= IF EXIT THEN
   EV-KIND @ K-NAME <> IF EXIT THEN
   pre  pre DCUR @ CALL-COUNTS drop 0 ?do
      R-RES dup TAG S-PUSH <> IF drop UNLOOP EXIT THEN
      dup P>PROOF CAUGHT-ORD dup 0 <> IF EV-A1 ! drop UNLOOP EXIT THEN drop
      P>REST
   loop drop ;

: DO-TOK ( str -- ) {: s:str :}
   DCUR @ {: pre:n :}  RCUR @ {: prer:n :}
   s DO-TOK-BODY
   CURSYM @ 0 <> IF
      pre NZ-CALL-CELLS  pre THROW-ON-EVENT  pre HOP-EVENT
      TOK-REC @ CURSYM @ CONST-FACT!
   THEN
   pre prer ZERO-USE-TEST ;

\ Open the frames of a match on family FAM: its branches start from MTCH-ROW,
\ their payloads come from MTCH-TAGT (0: none), and LOST says whether a
\ scrutinee cell was lost.
: MATCH-OPEN ( n n -- )
   {: fam:n lost:n :}
   MF-ENSURE
   MF-DEPTH @ 1 + MF-DEPTH !
   MF-CUR
   {: r:^ :}
   fam r MF.FAM !
   MTCH-TAGT @ r MF.TERM !
   MTCH-ROW @ r MF.BASE !
   RCUR @ r MF.RBASE !
   0 r MF.OUT !  0 r MF.ROUT !  PATH-DEAD r MF.HAS !
   fam TFAM-VAR-COUNT@ dup r MF.VCNT !
   MSEEN-ALLOC r MF.SEEN !
   TOKIX @ r MF.TIX !
   MTCH-ROW @ DCUR !                         \ bundle popped; branches re-derive their rows
   9 DCUR @ 0 RCUR @ 0 CF-PUSH
   lost CF-TOP CF.FT !
   2 CHECKER-MATCH-MODE ! ;

\ A scrutinee that does not fit rejects the match at its family token, but the
\ family still gives the match's tokens their roles: the walk reads its
\ variants and compiles its branch words as the load does, each branch from the
\ row the scrutinee left and binding no payload.
: MATCH-SCRUT-FAIL ( n -- )
   {: fam:n :}
   fam MATCH-SCRUT-DIAG
   0 OK !  -1 FAILSET !  -1 MREJ !
   DCUR @ MTCH-ROW !  0 MTCH-TAGT !
   fam 0 MATCH-OPEN ;

EXPORT CHECKER-TAPE:K-MATCH

: MATCH-FAM-STEP ( n -- )
   {: fam:n :}
   K-MATCH fam 0 EVENT!
   fam MATCH-SCRUT? 0= IF fam MATCH-SCRUT-FAIL EXIT THEN
   DCUR @ MTCH-W @ ROW-TOP-LOST {: lost:n :}
   MTCH-W @ MWIN-CELLS!                      \ the bundle a cell-accurate consumer has to pop
   fam lost MATCH-OPEN ;

: MATCH-FAM-FOUND ( n bool -- )
   0= IF drop K-MATCH -1 0 EVENT!  MATCH-ABANDON EXIT THEN
   MATCH-FAM-STEP ;

\ The family s was not found: one a rejected declaration would have made ends the judging.
: FAMILY-MISSED ( str -- ) NO-TYPE-OF {: lost:n :} lost 0 <> IF lost USE-UNKNOWN THEN ;

: MATCH-FAM-TOK ( str str -- )
   {: t:str s:str :}
   t s TFAM-MATCH-FAM  dup 0= IF s FAMILY-MISSED THEN  MATCH-FAM-FOUND ;

EXPORT CHECKER-TAPE:K-MATCH-END

: MATCH-END ( -- )
   K-MATCH-END MF-CUR MF.FAM @ 0 EVENT!
   MATCH-SEMI ;

EXPORT CHECKER-TAPE:K-MATCH-ARM

\ An arm whose variant the matched family does not declare.
: MATCH-VARIANT-NONE ( -- )
   K-MATCH-ARM -1 0 EVENT!  MD-VAR-UNKNOWN MDIAG-COMPILE!
   0 OK !  -1 MREJ !  -1 MPEND !  3 CHECKER-MATCH-MODE ! ;

: MATCH-VARIANT ( str -- )
   {: s:str :}
   s MF-CUR MF.FAM @ TFAM-MATCH-VARIANT 0= IF
      drop MATCH-VARIANT-NONE EXIT THEN
   {: vid:n :}
   K-MATCH-ARM  MF-CUR MF.FAM @  vid EV-VARIANT
   vid SUMV-TAG@ {: tag:n :}
   MF-CUR MF.SEEN @ tag MSEEN-GET IF MD-VAR-DUP MDIAG! 0 OK !  -1 MREJ ! THEN
   MF-CUR MF.SEEN @ tag MSEEN-SET
   vid MPEND !
   3 CHECKER-MATCH-MODE ! ;

: MATCH-VARIANT-TOK ( str -- )
   {: s:str :}
   s s" ;match" STR:= IF MATCH-END EXIT THEN
   s MATCH-VARIANT ;

EXPORT CHECKER-TAPE:K-MATCH-OF

\ The arm's `of` when true, else the token that stands in its place.
: MATCH-OF ( bool -- )
   IF K-MATCH-OF 0 0 EVENT!
   ELSE MD-MISSING-OF MDIAG-COMPILE! 0 OK !  -1 MREJ ! THEN
   MF-CUR {: r:^ :}
   r MF.BASE @ DCUR !
   r MF.RBASE @ RCUR !
   CF-ENTRY-FACTS
   MPEND @ 0 < 0=  r MF.TERM @ 0 <>  and IF
      MPEND @  r MF.TERM @  DCUR @  TFAM-MATCH-PAY
      SPLIT-MARKED DCUR !
      CF-TOP CF.FT @ 0 <> IF
         DCUR @ ROW-TERMS r MF.BASE @ ROW-TERMS - 0 max {: count:n :}
         DCUR @ count -1 ROW-TOP-OUTPUT-LOSS DCUR !
      THEN
      DCUR @ r MF.BASE @ MATCH-PAYLOAD-RECORD
   THEN
   10  r MF.BASE @  0  r MF.RBASE @  0  CF-PUSH
   PATH-LIVE PATH!
   0 CHECKER-MATCH-MODE ! ;

: MATCH-OF-TOK ( str -- ) s" of" STR:= MATCH-OF ;

: MATCH-TOK ( str str -- ) {: t:str s:str :}   \ source token, folded
   CHECKER-MATCH-MODE @ 1 = IF t s MATCH-FAM-TOK EXIT THEN
   CHECKER-MATCH-MODE @ 2 = IF s MATCH-VARIANT-TOK EXIT THEN
   CHECKER-MATCH-MODE @ 4 = IF s MATCH-SKIP-TOK EXIT THEN
   s MATCH-OF-TOK ;

\ A failed family resolve still consumes the variant token (CONFAM -1): the
\ three-token form always captures whole, so the trailing operand never falls
\ through to locals or word lookup.
: CONSTRUCT-FAM-FOUND ( n bool -- )
   IF CONFAM ! ELSE drop 0 OK !  -1 CONFAM !  CONSTRUCT-NONE THEN
   2 CONM ! ;

: CONSTRUCT-VARIANT ( str -- )
   {: s:str :}
   EV-OPERAND                          \ a variant of no family compiles nothing
   CONFAM @ 0 < 0= IF
      s CONFAM @ TFAM-MATCH-VARIANT IF                           \ latch variant SUMV id for the mismatch capture
         dup CVLIVE !  K-CONSTRUCT CONFAM @ rot EV-VARIANT
      ELSE drop CONSTRUCT-NONE THEN
      s CONFAM @ TFAM-CONSTRUCT-STEP 0= IF 0 OK ! THEN
      -1 CVLIVE !                                                      \ variant leaves scope with the step
   THEN
   0 CONM ! ;

: CONSTRUCT-TOK ( str str -- ) {: t:str s:str :}   \ source token, folded
   CONM @ 1 = IF
      EV-OPERAND                       \ the family compiles nothing
      t s TFAM-CONSTRUCT-FAM  dup 0= IF s FAMILY-MISSED THEN  CONSTRUCT-FAM-FOUND EXIT
   THEN
   s CONSTRUCT-VARIANT ;

\ The call, judged as a call the body spelled.
: POSTPONE-CALL ( ^n n -- ) {: run:^ sym:n :}
   -1 POST-ON !
   run sym CALL-PRESET
   DCUR @ RCUR @ CALL-OPEN
   run CK-REC-NAME$ DO-TOK
   OK @ IF THROW-CUR? IF CALL-THROW-EDGE ELSE CALL-FAULT-EDGE THEN THEN ;

: POSTPONE-IMM ( ^n -- ) {: rec:^ :}
   rec FACTS-READ-XT
   rec REC-HOME-SYM {: sym:n :}
   sym 0= IF POSTPONE-UNDEFINED EXIT THEN
   K-OPERAND POST-KIND !  0 POST-A0 !
   rec sym POSTPONE-CALL ;

\ The operand sym has no dictionary record: a word a check did not make leaves the
\ definition unmade as well, and any other name is not found.
: POSTPONE-UNHELD ( n -- )
   RECOVERY-LIVE 0 <> IF RES-TRUE RECOVERY-USED! ELSE POSTPONE-UNDEFINED THEN ;

\ compile,'s input is a quotation of any effect: W's effect is judged where
\ the made word is checked.
: POSTPONE-TOK ( -- )
   IS-TARGET-TOK? 0= IF IS-FAIL EXIT THEN
   -1 CRTGT !                              \ a rejection names the operand, as a tick's does
   POSTPONE-TARGET {: sym:n :}
   MATCH nullable
      none OF sym POSTPONE-UNHELD EXIT ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   rec POSTPONE-IMM?  sym SOURCE-IMM? or IF rec POSTPONE-IMM EXIT THEN
   sym DECLARATION-SYM? IF TICK-PIN REJECT-UNSAFE EXIT THEN
   sym TICK-REJECTED? IF EXIT THEN
   K-TICK POST-KIND !
   rec REC>INDEX POST-A0 !
   FREE-QUOT BTICK-PUSH
   COMPILE-CALL-REC POSTPONE-CALL ;

EXPORT CHECKER-PREFLIGHT:BODY-TOK?

\ Whether the call is of an immediate the body rejects, by its record, or by the
\ spelling for a text token (none); never for an item of a `define-word` body.
: CALL-IMM? ( nullable<n> -- bool )
   MATCH nullable
      none OF TKF TKFU @ >str BODY-TOK? EXIT ENDOF
      some OF ENDOF
   ;MATCH {: rec:^ :}
   data-base EFFECT-CELL + @ 0 <> IF RES-FALSE EXIT THEN
   rec POSTPONE-IMM? 0= IF RES-FALSE EXIT THEN
   rec CK-REC-NAME$ {: name:str :}
   name rec REC-HOME-SYM  name tok-imm? 0 <>  IMM-READS 0 < ;

\ An admitted immediate reading N operands runs while the body compiles, unless
\ `define-word` opened the body: none of its steps are the body's.
: IMM-STEP ( n -- ) {: n:n :}
   0 CURSYM !
   OPERANDS-SPENT @ 0 =  n 0 >  and IF n OPERANDS-SKIP THEN ;

\ True when S, bound as TOK-SYM, is an immediate whose declared operands the
\ body skips, and skips them; a live call and a dead one share it.
: IMM-SKIP? ( str -- bool ) {: s:str :}
   s TOK-SYM @ TOK-IMM @ IMM-READS  dup 0 < 0=  data-base EFFECT-CELL + @ 0=  and IF
      IMM-STEP RES-TRUE EXIT
   THEN drop RES-FALSE ;

\ The steps of a token no keyword, mode or literal form took, a call's or a
\ number's; a call's binding is made on the first ask.
: CALL-STEP ( str nullable<n> -- ) {: s:str rec :}
   TKF TKFU @ >str SPELLED-STEP? IF EXIT THEN
   rec CALL-IMM? IF
      TOK-SYM @ READS-LOST? IF TOK-SYM @ USE-UNKNOWN ELSE REJECT-IMMEDIATE THEN
   THEN
   s IMM-SKIP? IF EXIT THEN
   DCUR @ RCUR @ CALL-OPEN
   0 CALL-DEAD !
   TKF TKFU @ >str DO-TOK
   CALL-SETTLE
   OK @ IF THROW-CUR? IF CALL-THROW-EDGE ELSE CALL-FAULT-EDGE THEN CALL-PASS THEN
   OK @ IF
      DEAD-CUR?  CALL-DEAD @ 0 <> or IF s DEAD-OWNER! PATH-DEAD PATH! ELSE
      MAYDEAD-CUR? IF s MAY-CALL! PATH-MAY PATH! THEN THEN
   THEN
   OK @ #CFC @ 0 > and IF BARRIER-CUR? IF ALL-CF-UNIFORM? 0= IF REJECT-DIVBAR THEN THEN THEN
   LITERAL-PAYLOAD-STEP ;

: DEAD-PUSH ( n -- ) {: f:n :}
   DEAD-STK DEAD-STK-CAP DEAD-STK-N @ 1 + 1 ARENA-ENTRIES-ENSURE
   f DEAD-STK @ DEAD-STK-N @ cells + !  DEAD-STK-N @ 1 + DEAD-STK-N ! ;

: DEAD-POP ( -- )
   DEAD-STK-N @ 0= IF DEAD-NONE DEAD-FORM ! EXIT THEN
   DEAD-STK-N @ 1 - DEAD-STK-N !  DEAD-STK @ DEAD-STK-N @ cells + @ DEAD-FORM ! ;

\ Takes a token an open dead form reads as its live twin does, binding no
\ cells; true when it took one. A is its unfolded spelling.
: DEAD-FORM-TOK? ( ^u8 -- bool ) {: a:^ :}
   DEAD-FORM @ {: f:n :}
   TKF TKFU @ >str {: t:str :}
   f DEAD-NONE =
   f DEAD-MATCH-ARM =  t s" endof" STR:= 0= and  or
   f DEAD-CASE =  t s" endcase" STR:= 0= and  or IF RES-FALSE EXIT THEN
   f DEAD-GROUP = IF
      t s" :}" STR:= IF DEAD-POP ELSE a t LOC-NAME-TOK THEN
      RES-TRUE EXIT
   THEN
   f DEAD-MATCH-VAR = IF
      t s" ;match" STR:= IF DEAD-POP ELSE DEAD-MATCH-OF DEAD-FORM ! THEN  RES-TRUE EXIT
   THEN
   f DEAD-CON-VAR =  f DEAD-CASE = or IF DEAD-POP  RES-TRUE EXIT THEN
   f DEAD-CON-FAM = IF DEAD-CON-VAR ELSE
   f DEAD-MATCH-FAM = IF DEAD-MATCH-VAR ELSE
   f DEAD-MATCH-OF = IF DEAD-MATCH-ARM ELSE DEAD-MATCH-VAR THEN THEN THEN
   DEAD-FORM !  RES-TRUE ;

\ A dead parsing word's text, read by the live readers and judged by none; the
\ target `[']`, `is` or `postpone` takes binds, so the language server finds it.
: DEAD-OPEN ( -- )
   TKF TKFU @ >str {: t:str :}
   TOK-SPELL-A @ TOK-SPELL-U @ >str {: s:str :}
   t ESCAPED-STRING-OPENER? IF SKIP-ESCAPED-STRING-PAYLOAD EXIT THEN
   t NORMAL-STRING-OPENER? IF SKIP-STRING-PAYLOAD EXIT THEN
   t PARSE-LIT? IF SKIP-PARSE-LIT-PAYLOAD EXIT THEN
   t s" [type]" STR:= IF TYPE-LIT-SPAN drop 2drop EXIT THEN
   t BTICK-CAND?  t s" is" STR:= or  t s" postpone" STR:= or IF
      IS-TARGET-TOK? IF IS-TARGET-SYM drop THEN EXIT
   THEN
   t s" {:" STR:= IF DEAD-GROUP DEAD-FORM ! EXIT THEN
   t s" construct" STR:= IF DEAD-CON-FAM DEAD-FORM ! EXIT THEN
   t s" match" STR:= IF DEAD-MATCH-FAM DEAD-FORM ! EXIT THEN
   s LOC-NAME? 0= IF s IMM-SKIP? drop THEN ;   \ DEAD-TOK bound S unless a local spells it

EXPORT CHECKER-TAPE:K-UNREACHED

\ A token no path reaches, as spelled, moves no cells; its binding answers the
\ language server. A is its unfolded spelling.
: DEAD-TOK ( ^u8 -- ) {: a:^ :}
   a DEAD-FORM-TOK? 0= IF
      DEAD-FORM @ {: f:n :}
      a TKFU @ >str LOC-NAME? 0= IF TKF TKFU @ >str BIND-SOURCE-CALL THEN
      f DEAD-NONE <>  TKF TKFU @ >str s" case" STR:= and IF
         f DEAD-PUSH  DEAD-CASE DEAD-FORM !
      ELSE
         DEAD-OPEN  f DEAD-NONE <>  DEAD-FORM @ f <> and IF f DEAD-PUSH THEN
      THEN
   THEN
   -1 UNJ-SPLICED !
   K-UNREACHED 0 0 EVENT! ;

\ The step a dead token, a locals group's token or a field loan's name takes
\ before any other; true when it took one. A is its unfolded spelling.
: MODE-TOK? ( ^u8 -- bool ) {: a:^ :}
   PATH-DEAD?  DEAD-FORM @ DEAD-NONE <> and IF a DEAD-TOK  RES-TRUE EXIT THEN
   TKF TKFU @ >str LIVE-TOKEN? 0= IF
      \ Tier 0 cannot compile code no path reaches, so an unjudged walk pins it
      \ as a compile rejection (RF-DEAD).
      PATH-MAY? 0= IF
         -1 DEADERR !  0 OK !
         BWIN-UNJUDGED @ 0 <> IF RF-DEAD CREJECT! THEN
         a DEAD-TOK  RES-TRUE EXIT
      THEN
      DW-MAYDIE LEFT-CALL!  PATH-LIVE PATH!
   THEN
   LMODE @ IF a TKF TKFU @ >str LOC-TOK  RES-TRUE EXIT THEN
   FIELD-LOAN-PENDING @ IF TKF TKFU @ >str SCOPE-FIELD-TOK  RES-TRUE EXIT THEN
   RES-FALSE ;

\ A body token no mode or local took steps by its keyword id; a retired
\ spelling rejects as a global's use, and any other spelling is a call.
: KEYWORD-OR-CALL ( str -- ) {: s:str :}
   TKF TKFU @ >str {: t:str :}
   t TOK-KEYWORD-ID {: id:n :}
   id TOK-CHAR-LIT = IF t CHAR-LIT-TOK EXIT THEN
   id TOK-PKG-LIT = IF t PKG-LIT-TOK EXIT THEN
   id TOK-TYPE-LIT = IF TYPE-LIT-TOK EXIT THEN
   id TOK-CONSTRUCT = IF CONSTRUCT-BEGIN EXIT THEN
   id TOK-MATCH = IF MATCH-BEGIN EXIT THEN
   id TOK-LOCALS = IF LOC-BEGIN EXIT THEN
   id TOK-IS = IF IS-TOK EXIT THEN
   id TOK-TICK = IF BTICK-TOK EXIT THEN
   id TOK-POSTPONE = IF POSTPONE-TOK EXIT THEN
   id TOK-RETIRED >= IF
      s RETIRED-GLOBAL? IF REJECT-RETIRED EXIT THEN
      s NULLABLE:NONE CALL-STEP EXIT
   THEN
   id 0 < IF s NULLABLE:NONE CALL-STEP EXIT THEN
   OK @ IF id 21 = id 22 = or id 12 = or IF s DEAD-OWNER! THEN THEN   \ exit, leave, again
   id CF-STEP ;

: DO-TOK1 {: s:str :}
   s DO-TOK-HEAD
   {: unj ok-in unck-in pin-in :}
   TOK0 @ IF NAME-TOK ELSE
   s STR:DATA MODE-TOK? IF ELSE
   CONM @ 0 <> IF s TKF TKFU @ >str CONSTRUCT-TOK ELSE
   CHECKER-MATCH-MODE @ 0 <> IF
      CHECKER-MATCH-MODE @ 4 = IF LITERAL-PAYLOAD-STEP THEN
      s TKF TKFU @ >str MATCH-TOK
   ELSE
   s BODY-LOC-REF? IF ELSE
   s KEYWORD-OR-CALL
   THEN THEN THEN THEN THEN
   s unj ok-in unck-in pin-in DO-TOK-TAIL ;

\ The rows ( din dout rin rout ) of a schema effect, unchecked.
: EFFECT-ROWS ( n -- n n n n ) {: node:n :}
   SIG-UNRES-CLEAR
   PKRESET NMAP-RESET ROWMAP-RESET FAM-RESET  0 SQUOT-N !  0 BIND-DEPTH !
   0 SIG-LEVEL !  0 SGHASR !  0 RR-SHARED !
   FRESH MK-ROW dup PD-BASE ! {: dr :}
   ATOMN @ PD-ATOM0 !
   node dr EFFECT-ROWS-ON
   PD-OUT !  PD-IN !  0 PR-IN !  0 PR-OUT !
   PD-IN @ PD-OUT @ 0 0 ;

\ EFFECT-ROWS checked by a written signature's rules, or a generated
\ constructor's when CTOR; a rejection sets SGBAD.
: EFFECT-SIG ( n bool -- n n n n ) {: node:n ctor:bool :}
   node EFFECT-ROWS 2drop 2drop
   SGBAD-CLEAR
   NULL-PTR 0 >str PD-IN @ PD-OUT @ 0 0 RES-FALSE ctor SIG-ROWS-CHECK
   PD-IN @ PD-OUT @ 0 0 ;

\ Whether A U names a generated variant constructor.
: CTOR-NAME? ( str -- bool )
   CHECKER-RECORD-SYM? SUMV-FROM-CTOR-SYM nip ;

\ Whether NODE's rows pass the rules word A U's signature must pass.
: EFFECT-RULES? ( str n -- bool ) {: s:str node:n :}
   node s CTOR-NAME? EFFECT-SIG 2drop 2drop SGBAD @ 0= ;

\ Whether the text walked is the pending definition's body text.
: PEND-TEXT? ( -- bool )
   data-base PEND-CELL + @ 0= IF RES-FALSE EXIT THEN
   BODY-TEXT? ;

\ The effect `define-word` gave the pending definition when the text walked is
\ that definition's, else 0.
: BUILT-EFFECT ( -- n )
   PEND-TEXT? 0= IF 0 EXIT THEN
   data-base EFFECT-CELL + @ ;

\ The declared rows of the definition CHECK is on: from its effect when
\ `define-word` built it, else from the signature text at SGA.
: PENDING-SIG ( -- n n n n )
   BUILT-EFFECT {: eff:n :}
   eff 0 <> IF eff NMA @ NMU @ >str CTOR-NAME? EFFECT-SIG EXIT THEN
   SGA @ SGU @ >str PARSE-SIG-RAW ;

\ Records the pending definition's declared effect under AT, the name as read.
: CHECKER-USIG-CERT-ADD-PENDING ( str str bool -- )
   {: ns:str at:str external:bool :}
   at at USIG-CERT-ADMIT
   NEW
   SGBAD-CLEAR
   PENDING-SIG {: din:n dout:n rin:n rout:n :}
   DVERD @ VERDICT-DEFERRED = {: left:bool :}
   \ Kinds from the rows alone. A left body's variables may be MOVED: a moved
   \ variable takes only one-cell values, a caller binding one to anything but
   \ a plain scalar is left to the run, and the load checks the body in full or
   \ rejects it. A rejected walk proves no move, so its variables are STORED.
   din dout rin rout SGHASR @ left STORED-DERIVE-ROWS
   SGA @ SGU @ >str  at
   din dout rin rout external  left IF NS-LEFT ELSE 0 THEN  USIG-ADD-ROWS drop
   DL-TAKE ;

public
\ States the entry an app build calls, none when empty. The name must outlive
\ the load, which keeps it; its symbol is interned now, so no token looks it up.
: ENTRY! ( str -- ) {: s:str :}
   s STR:DATA CK-ENTRY-A !  s STR:LEN CK-ENTRY-U !
   s STR:LEN 0= IF 0 ELSE s CHECKER-GLOBAL-SYM THEN CK-ENTRY-SYM ! ;
private

\ True when the definition being checked is the stated entry's and lands in the
\ global wordlist, a package's `global` section included.
: ENTRY-DEF? ( -- bool )
   CK-ENTRY-U @ 0= IF RES-FALSE EXIT THEN
   NMA @ NMU @ >str CK-ENTRY-A @ CK-ENTRY-U @ >str STR:=CI 0= IF RES-FALSE EXIT THEN
   get-current WL:GLOBAL? ;

\ Rejects, at its signature in TSTART..TI, a global definition of the stated
\ entry whose declared effect is not ( -- ).
: ENTRY-SIG-CK ( -- )
   ENTRY-DEF? 0= IF EXIT THEN
   SGA @ SGU @ >str SIG-TRIM s" --" STR:= IF EXIT THEN
   NMOFF @ TADDR NMU @ >str {: ns:str :}
   TSTART @ 1 - {: from:n :}
   TI @ 1 + TBLEN @ min from - {: eu:n :}
   from TADDR {: ea:^ :}
   ea eu >str RF-REJECTED PIN-REJECTED!
   s" E-MISMATCH" REJECTION:OPEN
   s" the entry `" REJECTION:EMIT-STR  ns REJECTION:EMIT-STR
   s" ` must be ( -- ); it declares " REJECTION:EMIT-STR  ea eu >str REJECTION:EMIT-STR
   ea eu >str REJECTION:AT  s" the entry's declared effect" REJECTION:EMIT-STR
   REJECTION:HELP
   s" declare `: " REJECTION:EMIT-STR  ns REJECTION:EMIT-STR
   s"  ( -- )` and read inputs inside it" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Rejects the top-level token, where the program spells it, when running it
\ may run the stated entry.
: ENTRY-RUN-REJECT ( -- )
   CK-ENTRY-U @ 0=  INHSET @ CTL-ENTRY and 0=  or IF EXIT THEN
   CK-ENTRY-A @ CK-ENTRY-U @ >str {: e:str :}
   TOK-SPELL-A @ TOK-SPELL-U @ >str {: s:str :}
   s" E-ENTRY-AT-LOAD" REJECTION:OPEN
   s" a build runs `" REJECTION:EMIT-STR  e REJECTION:EMIT-STR
   s" ` at start; this top-level call would also run it while the build loads"
   REJECTION:EMIT-STR
   s REJECTION:AT
   \ Another word may only keep the entry for later, so it "may run" it.
   TOK-SYM @ CK-ENTRY-SYM @ = IF s" runs" ELSE
      s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR  s" ` may run" THEN
   REJECTION:EMIT-STR  s"  the entry at build time" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define `" REJECTION:EMIT-STR  e REJECTION:EMIT-STR
   s" ` only; `hb --load` runs a file whose last line calls it" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Installs the '( ... )' in TSTART..TI when it is the first after the name, the
\ signature (a built definition's from its effect); true when that ends the walk.
: PAREN-SIG? ( -- bool )
   VSIG @  SGSEEN @ 0= and  TOKIX @ 2 < and  IF
      TSTART @ TADDR SGA !  TI @ TSTART @ - SGU !
      ENTRY-SIG-CK
      PENDING-SIG SIG-INSTALL EXIT
   THEN
   RES-FALSE ;

\ Installs the '( ... )' in TSTART..TI, the first thing after a `[:`, as that
\ literal's declared effect; true when a type it names is unresolved.
: QUOT-SIG? ( -- bool )
   QUOT-DECL-AT? 0= IF RES-FALSE EXIT THEN
   CF-TOP {: rec:^ :}
   -1 rec CF.QTK !
   TSTART @ TADDR  TI @ TSTART @ -  >str QSIG-PARSE {: base:n :} 2drop {: pin:n pout:n :}
   SGBAD-FAIL!
   SIG-UNRES @ SGBAD @ 0= and IF
      SIG-LOST 0 <>  FAILSET @ 0 <>  and IF RES-TRUE EXIT THEN
      SIG-UNRES-A @ TBASE@ - FAILB !
      FAILB @ SIG-UNRES-U @ + FAILE !
      RES-TRUE EXIT
   THEN
   SGBAD @ IF RES-FALSE EXIT THEN
   \ Under split-str the body walks and the literal's type holds ^u8 n for each
   \ str, as a signature's rows do after SG-SPLIT.
   pin SPLIT-MARKED  pout SPLIT-MARKED {: din:n dout:n :}
   BROW @ PAY {: floor:n :}
   BROW @ din UNIFY drop
   NP-ORIG-N @ rec CF.QNP !  SG-ROWS-N @ rec CF.QSR !
   floor SG-ROWS-ADD
   floor SD-FLOOR !
   din dout 0 0 RES-FALSE RES-TRUE STORED-DERIVE-ROWS
   0 SD-FLOOR !
   din dout 0 0 RES-FALSE floor NP-COLLECT-ROWS
   din DCUR !  WIN-SEED
   SGDBASE @ rec CF.QSB !  base SGDBASE !
   dout rec CF.QDO !  TSTART @ rec CF.QDS !  TI @ TSTART @ - rec CF.QDU !
   RES-FALSE ;

\ What a walk does around the step of the token at TSTART..TI: the tape's
\ fields and the cursor before it, answering TOK0, then the summary and the
\ report after, answering whether the walk ends. A walk with no tape still
\ rejects an over-long counted literal, so the opener's span and the payload
\ mark are kept on every walk.
: SCAN-TOK-HEAD ( -- n )
   TI @ TSTART @ - SCAN-U !  0 SPAY-ON !
   ARMED @ IF
      TOK0 @ SCAN-TOK0 !  0 CPAY-ON !  0 PPAY-ON !  0 POST-ON !  0 TPAY-ON !
      0 IS-PEND !  0 EV-HIT !
   THEN
   CUR-TOKEN
   SPAY-S @ SPAY-ARMED !
   0 SPAY-S !
   TOK0 @ ;

: SCAN-TOK-TAIL ( n -- bool ) {: was-name:n :}
   TORDER-SCAN-UNKNOWN @ IF RES-TRUE EXIT THEN
   was-name 0= IF TSTART @ TADDR TI @ TSTART @ - >str ZSUMMARY-TOKEN THEN
   ARMED @ IF SCAN-REPORT ELSE
      SPAY-ON @ IF SPAY-BYTES SPAY-COUNTED-CK drop THEN
   THEN
   RES-FALSE ;

EXPORT CHECKER-ITEMS:ITEM-CELL@

: ITEM-SPAN ( n -- ) {: i:n :}
   i BODY-ITEMS:OFF ITEM-CELL@ TSTART !
   TSTART @  i BODY-ITEMS:LEN ITEM-CELL@ +  TI ! ;

\ A signature's span holds its parentheses, and the walk's paren branch reads
\ inside them.
: ITEM-SIG ( n -- bool ) {: i:n :}
   i BODY-ITEMS:OFF ITEM-CELL@ TI !
   CUR-PAREN-AT
   TI @ 1 + TSTART !
   TI @  i BODY-ITEMS:LEN ITEM-CELL@ +  1 - TI !
   PAREN-SIG? IF RES-TRUE EXIT THEN
   TI @ 1 + TI !
   CUR-PAREN
   RES-FALSE ;

\ A construct's variant that names none of its family's, or follows a family
\ that resolved nothing.
: CONSTRUCT-VARIANT-NONE ( -- )
   EV-OPERAND
   CONFAM @ 0 < 0= IF
      CONSTRUCT-NONE  MD-CON-VAR MDIAG-COMPILE!  0 OK !
   THEN
   0 CONM ! ;

\ The step an item of kind KIND takes at the family or the variant an open
\ construct awaits; V is a TYPE's schema node.
: ITEM-CONSTRUCT ( n n -- ) {: v:n kind:n :}
   CONM @ 2 = IF
      kind BODY-ITEM-KIND:OPERAND = IF TKF TKFU @ >str CONSTRUCT-VARIANT EXIT THEN
      CONSTRUCT-VARIANT-NONE EXIT
   THEN
   EV-OPERAND
   kind BODY-ITEM-KIND:TYPE = IF v TFAM-CONSTRUCT-NODE
   ELSE MD-CON-FAM MDIAG-COMPILE!  0 RES-FALSE THEN
   CONSTRUCT-FAM-FOUND ;

\ An item's step where an open match awaits its family, variant or `of`, or
\ inside an abandoned one, which only `match` or `;match` nests or ends.
: ITEM-MATCH ( n n -- ) {: v:n kind:n :}
   CHECKER-MATCH-MODE @ {: m:n :}
   kind BODY-ITEM-KIND:KEYWORD = {: kw:bool :}
   m 1 = IF
      kind BODY-ITEM-KIND:TYPE = IF v TFAM-MATCH-NODE
      ELSE MD-FAM-UNKNOWN MDIAG-COMPILE!  0 RES-FALSE THEN
      MATCH-FAM-FOUND EXIT
   THEN
   m 2 = IF
      kind BODY-ITEM-KIND:OPERAND = IF TKF TKFU @ >str MATCH-VARIANT EXIT THEN
      kw TKF TKFU @ >str s" ;match" STR:= and IF MATCH-END EXIT THEN
      MATCH-VARIANT-NONE EXIT
   THEN
   m 3 = IF kw TKF TKFU @ >str s" of" STR:= and MATCH-OF EXIT THEN
   kw IF TKF TKFU @ >str MATCH-SKIP-TOK ELSE EV-OPERAND THEN ;

\ The step an item takes while a construct or a match is open, decided by
\ its kind, never by its spelling's lookup; true when one is open.
: ITEM-OPEN? ( n n -- bool ) {: v:n kind:n :}
   CONM @ 0 <> IF v kind ITEM-CONSTRUCT RES-TRUE EXIT THEN
   CHECKER-MATCH-MODE @ 0 = IF RES-FALSE EXIT THEN
   v kind ITEM-MATCH RES-TRUE ;

: ITEM-CALL ( str n -- ) {: s:str ix:n :}
   ix REC-AT {: rec:^ :}
   rec TKF TKFU @ >str BIND-RECORD
   s rec NULLABLE:SOME CALL-STEP ;

: ITEM-INT ( n -- ) {: v:n :}
   BIND-CLEAR
   0 CURSYM !
   v INT-STEP ;

\ A spelling no step of its item's kind takes names nothing.
: ITEM-UNDEFINED ( -- )
   TKF TKFU @ >str REJECT-UNDEFINED  IS-FAIL ;

\ A TYPE or OPERAND item outside the form that takes it.
: ITEM-STRAY? ( n -- bool ) {: kind:n :}
   kind BODY-ITEM-KIND:TYPE =  kind BODY-ITEM-KIND:OPERAND = or ;

: ITEM-KEYWORD ( str -- ) {: s:str :}
   TKF TKFU @ >str s" construct" STR:= IF CONSTRUCT-BEGIN EXIT THEN
   TKF TKFU @ >str s" match" STR:= IF MATCH-BEGIN EXIT THEN
   TKF TKFU @ >str s" {:" STR:= IF LOC-BEGIN EXIT THEN
   TKF TKFU @ >str CF-CODE {: cf:n :}
   cf 0 < IF ITEM-UNDEFINED EXIT THEN
   OK @ IF cf 21 = cf 22 = or cf 12 = or IF s DEAD-OWNER! THEN THEN   \ exit, leave, again
   cf CF-STEP ;

\ An item of kind KIND inside a `{:` group: a LOCAL item opens a local of
\ type node V's term under its listing name A U, and `:}` binds the group.
: ITEM-IN-GROUP ( n n str -- ) {: v:n kind:n s:str :}
   NZ-MOVED
   kind BODY-ITEM-KIND:LOCAL = IF
      s LOC-OPEN
      s  v EFFECT-TYPE LOC-TYPED
      #LOC @ 1 + #LOC ! EXIT
   THEN
   kind BODY-ITEM-KIND:KEYWORD =  TKF TKFU @ >str s" :}" STR:= and IF LOC-CLOSE EXIT THEN
   ITEM-UNDEFINED ;

\ The slot of the local in scope whose bind sequence is SEQ, else -1.
: SEQ-SLOT ( n -- n ) {: seq:n :}
   #LOC @ BEGIN dup 0 > WHILE
      1 -  dup cells LOCSEQIX + @ seq = IF EXIT THEN
   REPEAT drop -1 ;

\ A read of built local IX whose block ended; the load cannot compile it
\ either, so the reason is a compile-time one.
: LOCAL-ENDED ( n -- ) {: ix:n :}
   RCOMPILE @  CREJECT @ 0 <>  or 0= IF ix MDIAG-LOCAL ! THEN
   MD-LOCAL-ENDED MDIAG-COMPILE!  IS-FAIL ;

\ A read of the local LOCAL answered index IX for: its bind sequence, which
\ names an ended local when an earlier bind took it and an unbound one when
\ no bind has, a negative index included.
: ITEM-LOCAL-REF ( n -- ) {: ix:n :}
   ix SEQ-SLOT {: li:n :}
   li 0 >= IF li LOC-REF-AT EXIT THEN
   ix 0 >=  ix LOCSEQ @ <  and IF ix LOCAL-ENDED EXIT THEN
   RCOMPILE @  CREJECT @ 0 <>  or 0= IF ix MDIAG-LOCAL ! THEN
   MD-LOCAL-UNBOUND MDIAG-COMPILE!  IS-FAIL ;

\ A built local appended outside a `{:` group; the load cannot compile it
\ either, so the reason is a compile-time one.
: LOCAL-STRAY ( -- )
   MD-LOCAL-STRAY MDIAG-COMPILE!  IS-FAIL ;

EXPORT CHECKER-ITEMS:ITEM-COUNT

\ The type node of item IX's local: a LOCAL's own, a LOCAL-REF's from the LOCAL
\ item whose B is its A; false when no LOCAL item has that index.
: ITEM-LOCAL-NODE ( n -- n bool ) {: ix:n :}
   ix BODY-ITEMS:A ITEM-CELL@ {: v:n :}
   ix BODY-ITEMS:KIND ITEM-CELL@ BODY-ITEM-KIND:LOCAL = IF
      v RES-TRUE EXIT THEN
   ITEM-COUNT 0 ?DO
      i BODY-ITEMS:KIND ITEM-CELL@ BODY-ITEM-KIND:LOCAL =
      i BODY-ITEMS:B ITEM-CELL@ v = and IF
         i BODY-ITEMS:A ITEM-CELL@ RES-TRUE UNLOOP EXIT
      THEN
   LOOP
   0 RES-FALSE ;

\ A built local's rejection pinned on its item names the local by the type the
\ definer gave it; a read of an index no LOCAL item declared names none.
: ITEM-FAIL-SPELL ( n -- )
   ITEM-LOCAL-NODE 0= IF drop 0 FAILTU ! EXIT THEN
   EFFECT-TYPE TYPE-TEXT {: s:str :}
   s STR:LEN TOKBUF-ENSURE  s STR:DATA FAILTK s STR:LEN CCOPY
   s STR:LEN FAILTU ! ;

: ITEM-STEP ( n -- ) {: i:n :}
   TSTART @ TADDR  TI @ TSTART @ -  >str {: s:str :}
   s DO-TOK-HEAD
   {: unj ok-in unck-in pin-in :}
   i BODY-ITEMS:KIND ITEM-CELL@ {: kind:n :}
   i BODY-ITEMS:A ITEM-CELL@ {: v:n :}
   kind BODY-ITEM-KIND:NAME = IF NAME-TOK ELSE
   LMODE @ IF v kind s ITEM-IN-GROUP ELSE
   s STR:DATA MODE-TOK? IF ELSE
   v kind ITEM-OPEN? IF ELSE
   kind BODY-ITEM-KIND:CALL = IF s v ITEM-CALL ELSE
   kind BODY-ITEM-KIND:INT = IF v ITEM-INT ELSE
   kind BODY-ITEM-KIND:KEYWORD = IF s ITEM-KEYWORD ELSE
   kind BODY-ITEM-KIND:LOCAL-REF = IF v ITEM-LOCAL-REF ELSE
   kind BODY-ITEM-KIND:LOCAL = IF LOCAL-STRAY ELSE
   kind ITEM-STRAY? IF ITEM-UNDEFINED ELSE
      s" checker: an item of no kind the walk knows" EXIT-STATUS:INTERNAL die
   THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN
   s unj ok-in unck-in pin-in DO-TOK-TAIL
   kind BODY-ITEM-KIND:LOCAL =  kind BODY-ITEM-KIND:LOCAL-REF = or
   FAILIX @  TOKIX @ 1 - =  and
   MDIAG @ MD-LOCAL-ENDED =  MDIAG @ MD-LOCAL-UNBOUND = or
   MDIAG @ MD-LOCAL-STRAY = or  and IF i ITEM-FAIL-SPELL THEN ;

variable WALK-ITEM    \ the first item the walk has not passed

\ The items of the text walked: the pending definition's body text's, else 0.
: TEXT-ITEMS ( -- n )
   PEND-TEXT? 0= IF 0 EXIT THEN
   ITEM-COUNT ;

: ITEM-OFF ( n -- n ) BODY-ITEMS:OFF ITEM-CELL@ ;

: ITEM-BEHIND? ( n -- bool ) {: i:n :}
   i WALK-ITEMS @ < 0= IF RES-FALSE EXIT THEN
   i ITEM-OFF TI @ < ;

\ Whether an item starts at TI; the cursor first passes every item a byte step
\ read as an operand, as a `[type]` span can.
: ITEM-AT? ( -- bool )
   BEGIN WALK-ITEM @ ITEM-BEHIND? WHILE WALK-ITEM @ 1 + WALK-ITEM ! REPEAT
   WALK-ITEM @ WALK-ITEMS @ < 0= IF RES-FALSE EXIT THEN
   WALK-ITEM @ ITEM-OFF TI @ = ;

\ Steps the cursor's item and moves the cursor on; true when that ends the
\ walk.
: ITEM-TOK ( -- bool )
   WALK-ITEM @ {: i:n :}
   i 1 + WALK-ITEM !
   i BODY-ITEMS:KIND ITEM-CELL@ BODY-ITEM-KIND:SIG = IF
      i ITEM-SIG EXIT THEN
   i ITEM-SPAN
   SCAN-TOK-HEAD {: was-name:n :}
   i ITEM-STEP
   was-name SCAN-TOK-TAIL ;

EXPORT CHECKER-TAPE:SCAN-TOKEN
EXPORT REJECTION:TOKEN-LEN

\ Moves TI to the first byte c at or after it, or to TBLEN.
: SCAN-TO ( n -- ) {: c:n :}
   TBLEN @ TADDR {: e:^ :}
   TI @ TADDR BEGIN dup e < IF dup c@ c <> ELSE RES-FALSE THEN WHILE 1 + REPEAT
   TBASE@ - TI ! ;

\ ---- the body walk ----------------------------------------------------------
\ A body is walked token by token: an item `define-word` appended is stepped
\ where it starts, and bytes elsewhere are read as source. An item's span in
\ the listing is its token, and its kind picks the step that parsed source
\ reaches by spelling. A CALL binds the record the definer found, so nothing
\ the building package defines captures it.
: CHECK-SCAN-WALK ( -- )
   0 SPAY-S !
   EV-START
   TAPE-FEED? IF TBASE@ TBLEN @ >str SCAN-TOKEN THEN
   TEXT-ITEMS WALK-ITEMS !  0 WALK-ITEM !
   BEGIN TI @ TBLEN @ < WHILE
     TI @ CUR-GAP !
     \ A captured token ends at any byte at or below 32, as the engine's does.
     BEGIN TI @ TBLEN @ < IF TI @ TBYTE@ 32 <= ELSE RES-FALSE THEN WHILE TI @ 1 + TI ! REPEAT
     TI @ TBLEN @ < IF
       WALK-ITEM @ WALK-ITEMS @ < IF ITEM-AT? ELSE RES-FALSE THEN IF
         ITEM-TOK IF EXIT THEN
       ELSE
         TI @ TBYTE@ {: c:n :}
         \ '(' or '\' then a blank or the end opens a span; '(CMP)' is a token.
         c 40 =  c 92 = or IF
           TI @ 1 + TBLEN @ < IF TI @ 1 + TBYTE@ 32 <= ELSE RES-TRUE THEN
         ELSE RES-FALSE THEN {: gap:bool :}
         gap IF
           c 40 = IF   \ a sig or comment
             CUR-PAREN-AT
             TI @ 1 + TI !  TI @ TSTART !
             41 SCAN-TO
             TI @ TBLEN @ >= IF 0 PARSE-COMPLETE ! THEN
             PAREN-SIG? IF EXIT THEN
             QUOT-SIG? IF EXIT THEN
             TI @ TBLEN @ < IF TI @ 1 + TI ! THEN
             CUR-PAREN
           ELSE   \ a comment to the line's end
             CUR-PAREN-AT
             10 SCAN-TO
             CUR-PAREN
           THEN
         ELSE
           TI @ TSTART !
           TI @ TADDR  TBLEN @ TADDR  TOKEN-LEN  TI @ + TI !
           SCAN-TOK-HEAD {: was-name:n :}
           TSTART @ TADDR  TI @ TSTART @ -  >str DO-TOK1
           was-name SCAN-TOK-TAIL IF EXIT THEN
         THEN
       THEN
     THEN
   REPEAT
   CUR-END ;

\ Walks a body, holding its using rejections.
: SCAN-HELD ( -- )
   BODY-WALK @ {: walk0:n :}
   -1 BODY-WALK !
   [: CHECK-SCAN-WALK ;] catch
   0 USING-HOLD !  walk0 BODY-WALK !
   {: rc:n :}
   rc 0 <> IF rc throw THEN ;

\ SCAN-HELD, then what it held: a structure open at closer CA CU is rejected
\ first; a prefix passes none.
: CHECK-SCAN ( str -- )
   {: cs:str :}
   SCAN-HELD
   TORDER-SCAN-UNKNOWN @ IF EXIT THEN
   cs CLOSER-REJECT
   USING-RAISE ;

: SGHASR? ( -- bool )
   SGHASR @ 0 <> ;

: CHECK-SIG? ( -- bool )
   VSIG-ON? SGSEEN? and ;

: CHECK-RET-SIG? ( -- bool )
   CHECK-SIG? SGHASR? and CHECK-RETURNS? and ;

\ A body with no return clause leaves the return row as it found it; one that
\ does not, as the definition's first failure, is the return row's (RSBAD 1).
: CHECK-RBALANCE ( -- )
   SGHASR @ 0 <> IF EXIT THEN
   CHECK-RETURNS? 0= IF EXIT THEN
   RCUR @ R-RES  RBROW @ R-RES  = IF EXIT THEN
   FAILSET @ 0=  OK @ and IF 1 RSBAD !  -1 FAILSET ! THEN
   0 OK ! ;

\ Whether a body that ends on PATH-MAY fits its declared rows as one that
\ returns, as the boundary judges it; the trial is taken back. TRIAL-REST keeps
\ the NPBAD cells, which NP-CHECK sets first-wins and only it sets: they go here.
: MAY-ROWS-FIT? ( -- bool )
   [: CHECK-SIG? IF SGOUT @ SUNI-COERCE THEN
      CHECK-RBALANCE
      CHECK-RET-SIG? IF SGROUT @ RSUNI-COERCE THEN
      CHECK-SIG? OK @ and IF NP-CHECK THEN
      OK @ 0 <>  NPBAD @ 0=  and ;] RES-FALSE TRIAL?
   NPBAD-CLEAR ;

\ The step at closer CA CU of a body on PATH-MAY: one whose rows fit is checked
\ as returning; one whose rows do not, as a dead body is, and is left to the run.
: MAY-END ( str -- )
   {: cs:str :}
   PATH-MAY? 0= IF EXIT THEN
   OK @ 0= IF PATH-LIVE PATH! EXIT THEN
   MAY-ROWS-FIT? IF PATH-LIVE PATH! EXIT THEN
   PATH-DEAD PATH!
   cs MAY-CALL$ DW-MAYJOIN CLOSER-LEFT! ;

\ The join of the exits, a live input, with the body's end at closer CS, where
\ a join left to the run is left and a rejection the join makes is pinned.
: CHECK-FOLD-EXITS ( str -- )
   {: cs:str :}
   LOSSES-END
   XSET @ 0= IF EXIT THEN
   [: EXITS-JOIN ;] PATH-LIVE MAY-LEFT? IF cs MAY-CALL$ DW-MAYJOIN CLOSER-LEFT!  PATH-DEAD PATH! THEN
   FAILSET @ FAILB @ FAILE @ {: pin-in:n b:n e:n :}
   cs CLOSER-SPAN  FAILE !  FAILB !
   EXITS-TAKE
   b FAILB !  e FAILE !
   pin-in 0=  FAILSET @ 0 <>  and IF cs CLOSER-PIN! THEN ;

\ An effect too deep to record is uncheckable for it; a deferral would record it, so it
\ yields; a pinned rejection stands.
: UNFIT-UNCHECKABLE ( -- )
   UNFIT @ 0= IF EXIT THEN
   UNSEEN @ 0 <> IF
      0 UNSEEN !  0 UNDEFERR !
      RCOMPILE @ 0 <> IF EXIT THEN
      MD-EFFECT-DEPTH MDIAG !  UNCK-RAISE  EXIT
   THEN
   OK @ 0=  UNCK @ 0 <>  or IF EXIT THEN
   MD-EFFECT-DEPTH MDIAG!  UNCK-RAISE ;

\ Every record of a checked declaration holds the declared rows, which
\ SIG-EFF-CACHE! measured; an inferred effect is measured here.
: CHECK-DEPTH-FITS ( -- )
   SGBAD @ 0 <> IF EXIT THEN
   CHECK-SIG? 0= IF
      OK @ 0=  UNCK @ 0 <>  or IF EXIT THEN
      BROW @ DCUR @ RBROW @ RCUR @ ROWS-FIT? IF EXIT THEN
   THEN
   UNFIT-UNCHECKABLE ;

\ UNSEEN is raised only while no failure is pinned, so only a bad declaration, which is
\ what gets recorded, outranks it; a left call decides a body nothing else does.
: CHECK-VERDICT ( -- n )
   SGBAD @ 0 <> IF REJECTION-UNCHECKABLE? IF VERDICT-UNCHECKABLE ELSE VERDICT-REJECTED THEN EXIT THEN
   UNSEEN @ 0 <> IF VERDICT-DEFERRED EXIT THEN
   UNSAFE @ RETIRED @ or  IMMERR @ or  LOCALBAD @ or  LINLOCBAD @ or  QUALBAD @ or  CAPREQ @ or  MREJ @ or  NPBAD @ or  RCOMPILE @ or 0 <>  REJECTION@ RF-UNDEF =  or IF VERDICT-REJECTED EXIT THEN
   UNCK @ 0 <> IF VERDICT-UNCHECKABLE EXIT THEN
   OK @ 0 <>  LEFT-CALL @ 0 <>  and IF VERDICT-DEFERRED ELSE OK @ THEN ;

\ A call left the body to the run, and the walk read its every token.
: LEFT-AT-CALL? ( -- bool ) DVERD @ VERDICT-DEFERRED =  UNSEEN @ 0=  and ;

\ Where a deferred body is left to the run, in the source the pre-verifier read, not in
\ its reused body buffer, a left call's cause as a DW- code, 0 for any other's, and
\ the call its record names there, empty for none.
: CHECKER-VERIFY-DEFERRED-BODY ( -- ^u8 n n str )
   DVERD @ VERDICT-DEFERRED =  LEFT-CALL @ 0 <>  and {: call:bool :}
   call IF LEFT-CALL @ 1 -  LEFT-END @ ELSE FAILB @ FAILE @ THEN {: b:n e:n :}
   TBASE@ b + REJECTION:>SOURCE drop {: start:n :}
   TBASE@ e + REJECTION:>SOURCE drop {: end:n :}
   call IF LEFT-NAME-U @ ELSE 0 THEN {: nu:n :}
   REJECTION:SOURCE$ STR:DATA start +  end start -
   call IF LEFT-WHY @ ELSE 0 THEN
   nu 0= IF s" " EXIT THEN
   LEFT-NAME-A @ REJECTION:>SOURCE drop {: at:n :}
   REJECTION:SOURCE$ STR:DATA at +  nu >str ;

\ `cast: NAME ( in -- out )` is a declaration: the engine's reader keyword
\ publishes an identity word and asks CHECKER-DEFCAST to prove the declared
\ retype legal. The rejections are properties of the two declared terms only.

: CAST-ROW-1? ( n -- bool )
   R-RES VALUE-REST 0= IF drop RES-FALSE EXIT THEN
   R-RES TAG S-ROW = ;
\ The row under the value on top: a hidden group whole, or one other cell.
: CAST-ROW-UNDER ( n -- n ) R-RES VALUE-REST drop R-RES ;
\ The width of the value on top, in cells.
: CAST-ROW-WIDTH ( n -- n ) R-RES VALUE-CELLS ;
\ The term of the value on top: a hidden group's logical term.
: CAST-ROW-TERM ( n -- n )
   R-RES dup VALUE-CELLS 1 > IF P>TYPE MK-LOGICAL EXIT THEN
   P>TYPE ;
\ A cast retypes one value of any width, the same width on both sides (ROWS). A
\ pointer chain must end at storage: an atom is a phantom index. The pointee
\ carries no width rule, since a layout of any width is one pointer cell away.
: CAST-TERM? ( n -- bool ) {: t0:n :}
   t0 T-RES {: t:n :}
   t TAG T-CON = IF RES-TRUE EXIT THEN
   t TAG T-VAR = IF RES-TRUE EXIT THEN
   t TAG T-PARAM = IF RES-TRUE EXIT THEN
   t TAG T-QUOT = IF RES-TRUE EXIT THEN
   t TAG T-PTR = IF
      t BEGIN dup TAG T-PTR = WHILE PTR>INNER T-RES REPEAT
      TAG T-ATOM <> EXIT
   THEN
   RES-FALSE ;
package CAST-ERROR
\ Zeros outside a declaration, so a saved image holds none of the build
\ process's addresses.
: CLEAR ( -- )
   NULL-PTR WORD-A !  0 WORD-U !  NULL-PTR KEY-A !  0 KEY-U !
   NULL-PTR SIG-A !  0 SIG-U !  NULL-PTR TOK-A !  0 TOK-U ! ;
: SIG-NOTE ( -- )
   s" signature" REJECTION:NOTE  SIG$ SIG-TRIM REJECTION:EMIT-CUT ;
\ Opens the declaration's rejection under code, why wa wu saying what is wrong,
\ placed at its token; the caller writes the label.
: PLACE ( str n -- ) {: ws:str code:n :}
   code CODE$ REJECTION:OPEN  ws TITLE  SPOT$ REJECTION:AT ;
\ The term atop row and its width in cells, as "`str` is 2".
: TERM-WIDTH ( n -- ) {: row:n :}
   96 REJECTION:EMIT1  row CAST-ROW-TERM REND-TYPE
   s" ` is " REJECTION:EMIT-STR  row CAST-ROW-WIDTH REJECTION:EMIT-N ;
\ The terms atop rows in and out and their widths, as "`str` is 2 cells, `n` is 1".
: WIDTHS ( n n -- ) {: in:n out:n :}
   NAMES-RESET
   [: in TERM-WIDTH  s"  cell" REJECTION:EMIT-STR
      in CAST-ROW-WIDTH 1 <> IF 115 REJECTION:EMIT1 THEN
      s" , " REJECTION:EMIT-STR  out TERM-WIDTH ;] LINE ;
public
\ Runs xt on the declaration of name ns with signature ss under keyword ks,
\ the record live until xt returns or throws.
: DECLARE ( str str str [ str str -- ] -- )
   >r {: ns:str ss:str ks:str :}
   ns STR:DATA WORD-A !  ns STR:LEN WORD-U !
   ks STR:DATA KEY-A !  ks STR:LEN KEY-U !
   ss STR:DATA SIG-A !  ss STR:LEN SIG-U !
   ns ss r> [: CLEAR ;] finally ;
: TOKEN! ( str -- ) dup STR:LEN TOK-U !  STR:DATA TOK-A ! ;
\ Opens the declaration's rejection under code, why wa wu saying what is wrong;
\ the caller writes its help and stops.
: OPEN ( str n -- ) {: ws:str code:n :}
   ws code PLACE  code LABEL$ REJECTION:EMIT-STR  SIG-NOTE ;
\ Rejects the declaration under code: why wa wu says what is wrong, label la lu
\ the issue at its token, help ha hu what to write instead.
: RAISE-LABEL ( str str str n -- )
   {: ws:str ls:str hs:str code:n :}
   ws code PLACE  ls REJECTION:EMIT-STR  SIG-NOTE
   REJECTION:HELP  hs REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;
\ RAISE-LABEL under code's own label.
: RAISE ( str str n -- ) {: ws:str hs:str code:n :}
   ws code LABEL$ hs code RAISE-LABEL ;
\ Rejects a cast whose input row in and output row out differ in width.
: WIDTH-RAISE ( n n -- ) {: in:n out:n :}
   s" the input and output differ in width" E-CAST-ARITY PLACE
   in out WIDTHS  SIG-NOTE
   REJECTION:HELP  s" give both sides the same width in cells: " REJECTION:EMIT-STR
   in out WIDTHS
   EXIT-STATUS:REJECTED REJECTION:STOP ;
\ Rejects signature sa su of name na nu that does not parse.
: REJECT-SIGNATURE ( str str -- ) {: ss:str ns:str :}
   ss ns SGBAD-REJECTION
   ss ns SGBAD-PIN
   EXIT-STATUS:REJECTED REJECTION:STOP ;
;package

\ The family TAGGED-HIT? last found, or -1 for a type variable.
variable TAGGED-FAM
\ An NLINEAR variable may take an enum or sum, whose tag only its constructors
\ and TAG> check; a pointee is the writer's, and a niche-null sum has no bad tag.
: TAGGED-HIT? ( n n -- bool )
   {: t:n sign:n :}
   sign CAST-ARG and 0 <> sign CAST-BOTH = or IF RES-FALSE EXIT THEN
   t T-UNSTALE {: u:n :}
   u ISVAR IF
      u PAY NLINEAR@ dup IF -1 TAGGED-FAM ! THEN EXIT
   THEN
   u LAYOUT-PARAM? 0= IF RES-FALSE EXIT THEN
   u PARAM>FAM {: fam:n :}
   fam TFAM-ENUM? fam TFAM-SUM? or
   fam TFAM-NICHE? 0= and
   dup IF fam TAGGED-FAM ! THEN ;

\ Rejects the enum or sum TAGGED-HIT? found on the output when true, else the
\ input.
: TAGGED-RAISE ( bool -- )
   {: out:bool :}
   TAGGED-FAM @ -1 = IF
      out IF
         s" the output hands out a value of a type variable, which a caller may bind to an enum or sum"
      ELSE
         s" the input is handed a value of a type variable, which a caller may bind to an enum or sum"
      THEN
      s" hold the value behind a pointer"
   ELSE
      TAGGED-FAM @ TFAM-NAME$ CAST-ERROR:TOKEN!
      out IF
         s" the output makes, from a cell, a value whose tag nothing checks, of"
      ELSE
         s" the input is handed, from a cell, a value whose tag nothing checks, of"
      THEN
      s" make an enum from a number with its TAG> (DERIVE tag), a sum with a variant's constructor, or view storage you wrote as ( ^u8 -- ^T ) in a private section"
   THEN
   E-CAST-CLASS CAST-ERROR:RAISE ;

\ A quotation the output hands out by value: itself or a by-value member.
: QUOT-HIT? ( n n -- bool ) {: t:n sign:n :}
   sign CAST-ARG and 0 <> sign CAST-BOTH = or IF RES-FALSE EXIT THEN
   t TAG T-QUOT = ;

\ An atom the output hands out. A fresh region in a layout family's argument of
\ the output is the region each call names: the writer's claim.
: CAST-ATOM-OUT? ( n n -- bool ) {: t:n sign:n :}
   sign CAST-ARG and 0 <>  t FRESH-REGION-TEMPLATE? and IF RES-FALSE EXIT THEN
   t sign ATOM-OUT? ;

\ The cast gate: true when the output mints a pointer or quotation, else a
\ representation cast.
: CAST-WALKS ( -- bool )
   SGIN @ CAST-ROW-TERM dup CAST-TERM? swap OPAQUE-XT? or 0= IF
      s" the input is not one machine cell a cast may retype"
      s" take one cell as the input: a con such as `n`, a width-1 family, a pointer chain ending at storage, or a quotation"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN
   SGOUT @ CAST-ROW-TERM CAST-TERM? 0= IF
      s" the output is not one machine cell a cast may retype"
      s" give one cell as the output: a con such as `n`, a width-1 family, a pointer chain ending at storage, or a quotation"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN
   SGOUT @ CAST-ROW-TERM [: CAST-ATOM-OUT? ;] CAST-INTRODUCES? IF
      s" the output hands out an atom, a phantom index"
      s" write a cell type such as `n` where the output, its pointees or its quotations' outputs name an atom"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN
   SGOUT @ CAST-ROW-TERM [: drop WIDTH-HIT? ;] CAST-INTRODUCES? IF
      s" the output is a width, which no cast yields"
      s" write `n` where the output names a `width<t>` or `width-in<q,t>`, and read a width with `width>n` or `width-in>n`"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN
   SGOUT @ CAST-ROW-TERM [: TAGGED-HIT? ;] CAST-INTRODUCES? IF
      RES-TRUE TAGGED-RAISE
   THEN
   \ The source's consumed rows and pointees introduce values too: what the
   \ result is fed or has written through it reaches the source's code as the
   \ source's type.
   SGIN @ CAST-ROW-TERM CAST-NEG [: drop ATOM-HIT? ;] CAST-INTRO? IF
      s" the input is handed an atom, a phantom index"
      s" write a cell type such as `n` where the input's pointees or its quotations' inputs name an atom"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN
   SGIN @ CAST-ROW-TERM CAST-NEG [: drop WIDTH-HIT? ;] CAST-INTRO? IF
      s" the input is handed a width, which no cast yields"
      s" write `n` where the input's pointees or its quotations' inputs name a `width<t>` or `width-in<q,t>`"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN
   \ A row variable stands for cells the signature does not show, which each use
   \ of the cast picks; an output holding no pointer or quotation passes.
   SGOUT @ CAST-ROW-TERM [: drop MINT-HIT? ;] CAST-INTRODUCES? {: mint:bool :}
   \ A caller feeds the source's consumed rows only by calling a quotation the
   \ output hands out by value.
   SGOUT @ CAST-ROW-TERM [: QUOT-HIT? ;] CAST-INTRODUCES? IF
      SGIN @ CAST-ROW-TERM CAST-NEG [: TAGGED-HIT? ;] CAST-INTRO? IF
         RES-FALSE TAGGED-RAISE
      THEN
   THEN
   CAST-WALK-RESET
   mint IF SGIN @ CAST-ROW-TERM SGOUT @ CAST-ROW-TERM CAST-ROWS-KEPT? 0= IF
      s" a row variable changes place between the input and the output"
      s" end each output quotation row in the input's row variable at the same place, with as many cells, as `( [ R n -- R ] -- [ R ^n -- R ] )`"
      E-CAST-CLASS CAST-ERROR:RAISE
   THEN THEN
   \ The input is only read, so a quotation whose tails differ is any quotation.
   SGIN @ CAST-ROW-TERM RES-FALSE CAST-MAY-LINEAR? IF
      s" the input may hold a linear value"
      s" write a closed non-linear type in place of the input's linear type or type variable; a token is erased only by its owner's `linear:` declaration"
      E-CAST-LINEAR CAST-ERROR:RAISE
   THEN
   SGOUT @ CAST-ROW-TERM RES-TRUE CAST-MAY-LINEAR? IF
      s" the output may hold a linear value"
      s" write a closed non-linear type in place of the output's linear type, type variable or `[ R -- S ]` quotation; a token is minted only by its owner's `linear:` declaration"
      E-CAST-LINEAR CAST-ERROR:RAISE
   THEN
   \ The mint rule comes last: a mint that also carries ownership is named by
   \ that stronger reject.
   mint IF
      CHECKER-AUTH-PACKAGE-MODE@ CHECKER-PACKAGE-PRIVATE <> IF
         s" the output mints a pointer or a quotation outside a private section"
         s" declare the cast after `private` in its package"
         E-CAST-MINT CAST-ERROR:RAISE
      THEN
   THEN
   mint ;

: CAST-SCOPED? ( -- bool )
   SGIN @ SCOPED-TYPE? SGOUT @ SCOPED-TYPE? or
   SGHASR @ IF SGRIN @ SCOPED-TYPE? or SGROUT @ SCOPED-TYPE? or THEN ;
\ A view in a row is two pushes, the hidden cells of one instance
\ (PUSH-LOGICAL): the base cell under the length.
: ROW-UNDER ( n -- n ) R-RES P>REST R-RES ;
: ROW-2? ( n -- bool )
   R-RES dup TAG S-PUSH <> IF drop RES-FALSE EXIT THEN
   P>REST CAST-ROW-1? ;
: VIEW-PAIR? ( n -- bool ) {: row:n :}
   row R-RES P>TYPE T-RES {: hi:n :}
   row ROW-UNDER CAST-ROW-TERM T-RES {: lo:n :}
   hi T-UNSTALE dup UNSTALED-READ-VIEW? swap UNSTALED-MUT-VIEW? or 0= IF RES-FALSE EXIT THEN
   hi HIDDEN-PARAM? lo HIDDEN-PARAM? and 0= IF RES-FALSE EXIT THEN
   hi HIDDEN-SLOT@ 1 =  lo HIDDEN-SLOT@ 0 =  and 0= IF RES-FALSE EXIT THEN
   hi lo CAST-SAME-INSTANCE? ;
: VIEW-REP? ( n -- bool ) {: row:n :}
   row CAST-ROW-TERM T-RES {: hi:n :}
   hi TAG T-CON <> IF RES-FALSE EXIT THEN
   hi PAY CC-N <> IF RES-FALSE EXIT THEN
   row ROW-UNDER CAST-ROW-TERM BYTE-PTR? ;
\ A quotation that consumes one two-cell value over its implicit tail and
\ leaves that tail: `[ V -- ]` or `[ ^u8 n -- ]`. A named tail could bind
\ the callback to cells under the view that the retyped callback's own tail
\ never supplies.
: PAIR-CALLBACK? ( n -- bool ) {: q:n :}
   q TAG T-QUOT <> IF RES-FALSE EXIT THEN
   q Q>DIN ROW-2? 0= IF RES-FALSE EXIT THEN
   q Q>DOUT R-RES  q Q>DIN ROW-UNDER ROW-UNDER <> IF RES-FALSE EXIT THEN
   q Q>DOUT R-RES PAY RVK-QUOT? ;
\ A callback pack retypes `[ V -- ]` as `[ ^u8 n -- ]` over the same tail:
\ calling the result packs the two cells into the view the callback takes.
: CALLBACK-PACK? ( -- bool )
   SGIN @ CAST-ROW-1? SGOUT @ CAST-ROW-1? and 0= IF RES-FALSE EXIT THEN
   SGIN @ ROW-UNDER  SGOUT @ ROW-UNDER <> IF RES-FALSE EXIT THEN
   SGIN @ CAST-ROW-TERM T-RES {: from:n :}
   SGOUT @ CAST-ROW-TERM T-RES {: to:n :}
   from PAIR-CALLBACK? to PAIR-CALLBACK? and 0= IF RES-FALSE EXIT THEN
   from Q>DIN VIEW-PAIR? to Q>DIN VIEW-REP? and ;
\ Answers whether the cast is an unpack, and the row whose top is the view: an
\ unpack's input, a pack's output, or a callback pack's callback input.
: VIEW-CAST-SIDE ( -- bool n )
   CALLBACK-PACK? IF RES-FALSE SGIN @ CAST-ROW-TERM T-RES Q>DIN EXIT THEN
   SGIN @ ROW-2? SGOUT @ ROW-2? and 0= IF
      s" a scoped cast is not two cells on each side"
      s" retype one view as its two cells, as `( read-view<p,q,u8> -- ^u8 n )`, or take the scope out of the cast"
      E-CAST-SCOPE CAST-ERROR:RAISE
   THEN
   SGIN @ ROW-UNDER ROW-UNDER  SGOUT @ ROW-UNDER ROW-UNDER <> IF
      s" the input and output rows end in different tails"
      s" end both sides of the view cast in the same tail, as `( R read-view<p,q,u8> -- R ^u8 n )`"
      E-CAST-SCOPE CAST-ERROR:RAISE
   THEN
   SGIN @ VIEW-PAIR? SGOUT @ VIEW-REP? and IF RES-TRUE SGIN @ EXIT THEN
   SGIN @ VIEW-REP? SGOUT @ VIEW-PAIR? and 0= IF
      s" a scoped cast is neither a view pack nor a view unpack"
      s" write a view unpack, as `( read-view<p,q,u8> -- ^u8 n )`; only package C2-MEM declares the other view casts"
      E-CAST-SCOPE CAST-ERROR:RAISE
   THEN
   RES-FALSE SGOUT @ ;
\ The gate for a cast with a scope dependency.
: VIEW-CAST-CERTIFY ( -- )
   SGHASR @ IF
      s" a scoped cast declares a return-stack effect"
      s" write the signature with no `|` clause"
      E-CAST-SCOPE CAST-ERROR:RAISE
   THEN
   VIEW-CAST-SIDE {: unpack:bool side:n :}
   CHECKER-AUTH-PACKAGE-MODE@ CHECKER-PACKAGE-PRIVATE <> IF
      s" a view cast is declared outside a private section"
      s" declare the view cast after `private` in its package"
      E-CAST-SCOPE CAST-ERROR:RAISE
   THEN
   side CAST-ROW-TERM T-RES {: view:n :}
   view view PARAM>ARGC 1 - PARAM>ARG RES-TRUE CAST-MAY-LINEAR? IF
      s" the view's element may hold a linear value"
      s" write a closed non-linear element type, such as `u8`, in place of the view element's type variable or linear type"
      E-CAST-LINEAR CAST-ERROR:RAISE
   THEN
   unpack IF view READ-VIEW? IF EXIT THEN THEN
   \ The literal is only the owner's name, which no registry holds: the view
   \ families are declared with package "".
   CHECKER-AUTH-PACKAGE$ s" C2-MEM" STR:=CI 0= IF
      s" only package C2-MEM packs a view or unpacks a mutable view"
      s" unpack a read view, as `( read-view<p,q,u8> -- ^u8 n )`, or make the view with C2-MEM's words"
      E-CAST-SCOPE CAST-ERROR:RAISE
   THEN ;

\ The clauses LINEAR-PAYLOAD? answers, one per reason it rejects a payload.
1 constant PAYLOAD-LINEAR
2 constant PAYLOAD-SHAPE
3 constant PAYLOAD-OPEN
4 constant PAYLOAD-SCOPED
5 constant PAYLOAD-HELD
6 constant PAYLOAD-CLASS
\ A `linear:` declaration meets no CAST-WALKS class rule, so a record payload holds
\ nothing a closed cast's pointee may not: a linear value, an atom or a width.
\ Answers 0 when the declaration may carry pay, else the clause that rejects it.
: LINEAR-PAYLOAD? ( n -- n ) {: pay:n :}
   pay T-RES BEGIN dup TAG T-PTR = WHILE PTR>INNER T-RES REPEAT {: x:n :}
   x TAG T-CON = IF x PAY CT-LINEAR? IF PAYLOAD-LINEAR ELSE 0 THEN EXIT THEN
   x TAG T-PARAM <> pay T-RES TAG T-PTR <> or IF PAYLOAD-SHAPE EXIT THEN
   x PARAM>FAM dup 0 < IF drop PAYLOAD-SHAPE EXIT THEN
   TFAM-PRODUCT? 0= IF PAYLOAD-SHAPE EXIT THEN
   pay TYPE-CLOSED? 0= IF PAYLOAD-OPEN EXIT THEN
   pay SCOPED-TYPE? IF PAYLOAD-SCOPED EXIT THEN
   pay STORED-TERM-HIT dup 4 = IF drop PAYLOAD-HELD EXIT THEN
   5 = IF PAYLOAD-CLASS EXIT THEN
   0 ;
\ The found text for each clause LINEAR-PAYLOAD? answers.
: PAYLOAD-WHY$ ( n -- str ) {: why:n :}
   why PAYLOAD-LINEAR = IF s" the payload's pointer chain ends at a linear type" EXIT THEN
   why PAYLOAD-SHAPE = IF s" the payload is not a con, or a pointer to a con or a record" EXIT THEN
   why PAYLOAD-OPEN = IF s" the payload's record holds a type variable or a quotation" EXIT THEN
   why PAYLOAD-SCOPED = IF s" the payload's record holds a view" EXIT THEN
   why PAYLOAD-HELD = IF s" the payload's record may hold a linear value" EXIT THEN
   s" the payload's record holds an atom or a width" ;

: LINEAR-CERTIFY ( -- )
   SGIN @ CAST-ROW-TERM {: in:n :}
   SGOUT @ CAST-ROW-TERM {: out:n :}
   in LIN-CON? IF in out ELSE out in THEN {: tok:n pay:n :}
   s" put the linear type on one side and its payload, a non-linear con, or a pointer chain ending at one or at a record that holds no linear value, quotation, type variable, atom or width, on the other, as `( ^n -- PKG:tok )`"
   {: hs:str :}
   tok LIN-CON? 0= pay LIN-CON? or IF
      s" the declaration is not one linear type and one payload" hs E-LINEAR-PAYLOAD CAST-ERROR:RAISE
   THEN
   pay LINEAR-PAYLOAD? {: why:n :}
   why 0 <> IF why PAYLOAD-WHY$ hs E-LINEAR-PAYLOAD CAST-ERROR:RAISE THEN
   tok T-RES PAY CT-PKG$ {: ps:str :}
   ps STR:LEN 0= IF
      s" the linear type is declared at top level, so no package mints it"
      s" declare the linear type with `DEFLINEAR` inside a package, and write this declaration in that package's private section"
      E-LINEAR-OWNER CAST-ERROR:RAISE
   THEN
   \ Inside a part `A:B` A's linear type is the part's own: a part is A's code.
   CHECKER-AUTH-PACKAGE$ {: au:str :}
   ps au STR:=CI  au CHECKER-COLON-SCAN drop 0 <> IF ps au TOP$ STR:=CI or THEN
   0= IF
      ps CAST-ERROR:TOKEN!
      s" the linear type belongs to package"
      s" write this declaration in the private section of the package that declared the linear type"
      E-LINEAR-OWNER CAST-ERROR:RAISE
   THEN
   CHECKER-AUTH-PACKAGE-MODE@ CHECKER-PACKAGE-PRIVATE <> IF
      s" the declaration is outside its owner's private section"
      s" write the declaration after `private` in its owner package"
      E-LINEAR-SCOPE CAST-ERROR:RAISE
   THEN ;

EXPORT CHECKER-QUOT-FRESH:FITS?

\ A body-supplied name left unbound takes a new identity, and only a region name may
\ be bound: to one this body minted that no other name claims and FITS? admits.
: FB-OWNED? ( n -- bool ) {: idx:n :}
   idx FB-NAME @ {: name:n :}
   idx FB-VAR @ T-RES {: r:n :}
   r ISVAR IF name FB-MINT r PAY TV! THEN
   name ATOM>A name ATOM>U >str FRESH-REGION-NAME? 0= IF r ISVAR EXIT THEN
   idx FB-VAR @ T-RES {: id:n :}
   id TAG T-ATOM <> IF RES-FALSE EXIT THEN
   id ATOM>K RGN-MARK @ < IF RES-FALSE EXIT THEN
   id ATOM>A id ATOM>U >str FRESH-REGION-NAME? 0= IF RES-FALSE EXIT THEN
   r ISVAR 0= IF
      id SGIN @ SGOUT @ SGRIN @ SGROUT @ FITS? 0= IF RES-FALSE EXIT THEN
   THEN
   idx 1+ FO-ENSURE
   id ATOM>K idx FO-MATCH? ;

: FB-CLAIM ( n -- ) {: idx:n :}
   idx FB-NAME @ {: name:n :}
   name 0= IF EXIT THEN
   idx FB-OWNED? IF EXIT THEN
   idx FB-VAR @ T-RES  name FB-MINT  RIGID-HELD-REJECT ;

: FRESH-CLAIM ( -- )
   OK @ 0= IF EXIT THEN
   FO-RESET
   0 BEGIN dup FB-N @ < WHILE  dup FB-CLAIM  1 + REPEAT drop ;

\ An inferred input holding a rigid identity no call gave it holds one its body
\ minted, which no caller has (C-INFOWN): rejected as a declared input's is (C-FOWN).
: INFER-RIGID-TYPE ( n -- ) {: t:n :}
   t T-RES {: r:n :}
   r TAG T-ATOM = IF
      r ATOM>K 0 > IF r CALL-MINT? 0= IF r  r FB-MINT  RIGID-HELD-REJECT THEN THEN
      EXIT
   THEN
   r TAG T-PTR = IF r PTR>INNER RECURSE EXIT THEN
   r TAG T-PARAM = IF
      0 BEGIN dup r PARAM>ARGC < WHILE
         r over PARAM>ARG RECURSE
         1 +
      REPEAT drop
   THEN ;

: INFER-FRESH-CLAIM ( -- )
   OK @ 0= IF EXIT THEN
   BROW @
   BEGIN R-UNSTALE dup TAG S-PUSH = WHILE
      dup P>TYPE INFER-RIGID-TYPE
      P>REST
   REPEAT drop ;

: CHECK-FRESH-OUTPUT ( -- )
   SGOUT @ SUNI-COERCE
   FRESH-CLAIM ;

\ A recorded name's rejections (closed constructor package, duplicate tail) come
\ before the record step's later-wins first write. a u is the copy NMA NMU of
\ the name at NMOFF, where a rejection is placed.
: CHECK-REC-ADMIT ( str -- )
   {: s:str :}
   s CTOR-EXTEND?-XT IF NMOFF @ TADDR NMU @ >str CTOR-EXTEND-REJECT THEN
   NMOFF @ TADDR NMU @ >str  s CHECKER-CERT-HOLDER  CHECKER-DUP-DEFINITION ;

\ The declared row reported this definition's bad signature.
: DECLARED-ROW-REPORTS? ( -- bool )
   BWIN-UNJUDGED @ 0= 0= SGDECL-BAD @ 0= 0= and ;
\ The facts a check asks of a word it skips.
CTL-STATABLE CTL-READS-MORE or CTL-OPAQUE invert and constant SKIP-FACTS
\ Gives the rejected definition sym those of facts a skip asks and the count of
\ tokens it reads, in place of what an earlier definition of its name had.
: SKIPPED-FACTS ( n n n -- ) {: sym:n facts:n reads:n :}
   sym  facts SKIP-FACTS and  0 0  0  sym NORET-NONZERO@  sym NORET-PASS@
   facts CTL-READS and 0 <>  reads 0 >  and IF reads ELSE -1 THEN
   NORET-ADD-READS ;
\ Records the name s with the signature ss, which no check certified; false, with
\ nothing recorded, when ss does not read.
: SIGNED-RECORD ( str str -- bool )
   {: s:str ss:str :}
   NEW
   SGBAD-CLEAR
   ss PARSE-SIG-RAW {: din:n dout:n rin:n rout:n :}
   ss din dout rin rout SGBAD-UNFIT!
   SGBAD @ 0 <> SIG-UNRES @ 0 <> or IF SGBAD-CLEAR SIG-UNRES-CLEAR RES-FALSE EXIT THEN
   s CHECKER-REC-NAME!  0 DL-NEW !
   s 0 NORET-ADD
   din dout rin rout SGHASR @ RES-FALSE STORED-DERIVE-ROWS
   ss s din dout rin rout RES-FALSE 0 USIG-ADD-ROWS drop
   DL-TAKE
   RES-TRUE ;
\ In a check, records s, a rejected definition whose effect is not known.
: UNKNOWN-RECORD ( str -- ) {: s:str :}
   TOP-ASKED @ 0= IF EXIT THEN
   s s" -- " SIGNED-RECORD drop
   s CHECKER-REC-SYM @ EFF-UNKNOWN RECOVERY-STATE! ;
\ A definition rejected in a multi-error load keeps its declared signature as
\ source authority, so a later caller checks against it; with none, or one that
\ is bad or too big to record, its effect is not known.
: MULTI-REJECTED ( -- )
   DECLARED-ROW-REPORTS? IF EXIT THEN
   CHECK-SIG? SGBAD @ 0= and UNFIT @ 0= and {: declared:bool :}
   declared  TOP-ASKED @ 0 <>  or 0= IF EXIT THEN
   NMA @ NMU @ >str CHECK-REC-ADMIT
   INH-FACTS READN @ {: facts:n reads:n :}
   declared IF
      NMA @ NMU @ >str  NMOFF @ TADDR NMU @ >str  RES-FALSE CHECKER-USIG-CERT-ADD-PENDING
      NMOFF @ TADDR NMU @ >str RECOVERY-RECORD
   ELSE NMOFF @ TADDR NMU @ >str UNKNOWN-RECORD THEN
   NMA @ NMU @ >str CHECKER-RECORD-SYM {: sym:n :}
   sym facts reads SKIPPED-FACTS
   sym CK-CLOSE! ;
\ Records s, the name of a definition rejected before CHECK recorded it, with its
\ declared signature ss, empty for none, as MULTI-REJECTED does.
: REJECTED-DECLARED ( str str -- )
   {: s:str ss:str :}
   ss STR:LEN 0 <> IF s ss SIGNED-RECORD ELSE RES-FALSE THEN
   IF s RECOVERY-RECORD ELSE s UNKNOWN-RECORD THEN ;

\ ---- what the source of a definition a check read past tells --------------------
\ The interpreter names each word the source names, in order. As in a walk, their
\ facts join in INHSET and READN counts the tokens their calls read.
SCRATCH{
variable HEAD-FACTS    \ of a definer's part before `does>`, the facts,
variable HEAD-READN    \ READN,
variable HEAD-EXITS    \ nonzero when it may end there
variable HEAD-LOST     \ and NAMED-LOST
variable NAMED-MAKES   \ nonzero once the source's first `does>` is read
variable NAMED-LOST    \ nonzero when it names one word not found outside every block
variable NAMED-POLICY  \ nonzero when a word named is POLICY-SYM?
}SCRATCH

: NAMED-START ( -- )
   0 NAMED-MAKES !  0 NAMED-LOST !
   0 INHSET !  0 READN !  0 XSET !  0 RECURSED !  0 LOOPED !  0 #CFC !  0 NAMED-POLICY ! ;

\ The source names s: once, as a call outside every block, or any number of times.
: NAMED ( str bool -- ) {: s:str once:bool :}
   s CHECKER-FIND-QUIET-SYM {: bound:n :}
   bound 0= IF s TOP-REJECTED ELSE bound THEN {: sym:n :}
   sym 0=  once and  s NUM-CLASS NUM-NONE = and IF -1 NAMED-LOST ! THEN
   sym CTL-FLAGS-SYM SKIP-FACTS and {: f:n :}
   sym POLICY-SYM? IF -1 NAMED-POLICY ! THEN
   f INH-JOIN
   f CTL-READS and 0 <> IF once IF sym CALL-READS ELSE -1 THEN READS-ADD THEN ;

: NAMED-EXIT ( -- ) -1 XSET ! ;
: NAMED-AGAIN ( -- ) -1 RECURSED ! ;

\ The names after it are the clause's.
: NAMED-DOES ( -- )
   INH-FACTS HEAD-FACTS !  READN @ HEAD-READN !  XSET @ HEAD-EXITS !  NAMED-LOST @ HEAD-LOST !
   NAMED-POLICY @ NAMED-START NAMED-POLICY !  -1 NAMED-MAKES ! ;
: NAMED-MAKES? ( -- bool ) NAMED-MAKES @ 0 <> ;

\ Gives sym the effect ss of its clause, with the clause's facts, as what it makes.
: SKIPPED-CLAUSE ( n str -- ) {: sym:n ss:str :}
   ss RES-FALSE CREATED-RECORD-BUILD {: made:n :}
   made 0= IF SGBAD-CLEAR SIG-UNRES-CLEAR EXIT THEN
   made 1 -  INH-FACTS 0 0 XFER-PACK  0 0 REC-MADE!
   sym  sym CTL-FLAGS-SYM MADE-FACTS  sym CTL-MASKS-SYM  made  sym NORET-NONZERO@
   NORET-ADD-CREATES ;

\ The definer sym makes its word before `does>`, so when no word its source names
\ reads the name, one the check did not find does, taken to be `create`. How many
\ names it reads is known only when one not found stands outside every block.
: SKIPPED-CREATOR ( n -- ) {: sym:n :}
   sym CTL-FLAGS-SYM {: facts:n :}
   facts CTL-READS and 0 <> IF EXIT THEN
   sym  facts CTL-CREATES or  HEAD-LOST @ 0 <> IF 1 ELSE -1 THEN  SKIPPED-FACTS ;

\ Gives the rejected definition s what its source named; ss is its clause's
\ signature, empty for none. A walk that read its own part whole, when walked,
\ recorded that part's facts.
: NAMED-GIVE ( str str bool -- ) {: s:str ss:str walked:bool :}
   s CHECKER-RECORD-SYM? RECOVERY-LIVE {: sym:n :}
   sym 0= IF EXIT THEN
   NAMED-POLICY @ 0 <> IF sym POLICY-SYM+ THEN
   NAMED-MAKES? {: makes:bool :}
   makes 0= IF NAMED-DOES THEN
   walked  PARSE-COMPLETE @ 0 <>  and 0= IF sym HEAD-FACTS @ HEAD-READN @ SKIPPED-FACTS THEN
   makes IF sym SKIPPED-CREATOR THEN
   ss STR:LEN 0 <> IF sym ss SKIPPED-CLAUSE THEN ;

\ Records s, the token last read, as the word a skipped definer makes from its
\ created effect made, and answers its symbol; a name taken is rejected.
: SKIPPED-MADE ( str n -- n ) {: s:str made:n :}
   s s USIG-CERT-ADMIT
   WRAP-CLEAR
   s made CHECKER-RECORD-CREATED drop
   CHECKER-REC-SYM @ {: sym:n :}
   s sym EFF-MADE RECOVERY-STATE!
   sym ;

\ Marks s, a rejected TRUSTED: definition, whose effect is known when its declared
\ signature is on record.
: TRUST-REJECTED ( str -- ) {: s:str :}
   s OWN-RECORD 0= IF s UNKNOWN-RECORD EXIT THEN
   s  s CHECKER-RECORD-SYM?  RECOVERY-RECORD-OF ;
: CHECK-UNRECORDED-DIN ( -- n ) UNREC-DIN @ ;
: CHECK-UNRECORDED-DOUT ( -- n ) UNREC-DOUT @ ;

\ A body rejected before its end is not matched to its declared outputs: its
\ rows stay its own. An unjudged scan's still are: they fix its calls' widths.
: END-COERCES? ( -- bool ) OK @ BWIN-UNJUDGED @ or 0 <> ;

: NAME-PINNED? ( -- bool )
   NMU @ 0 >  FAILB @ NMOFF @ =  and ;

\ The body's facts but PASS, read after its coercions, which may charge one. MAY
\ is PATH-MAY? before MAY-END; without declared inputs, SIG, no mask claims any.
\ Only a checked body that reads and never calls itself has one count of tokens.
: WALK-FACTS ( bool bool -- ) {: may:bool sig:bool :}
   INH-FACTS CTL-READS and 0 <>  READN @ 0 > and  RECURSED @ 0= and
   DVERD @ VERDICT-CHECKED = and  BWIN-UNJUDGED @ 0= and  \ the verifier counts no TRUSTED: body
   IF READN @ ELSE -1 THEN CTLKNEW !
   THDEDGES @ XEDGES-OTHER? {: thr:bool :}
   0
   may 0=  PATH-DEAD? and  XSET @ 0= and IF CTL-DEAD or THEN
   may  XSET @ 0= and IF CTL-MAYDEAD or THEN
   thr IF CTL-THROW or THEN
   INH-FACTS or
   TAKES-LEFT @ IF CTL-OPAQUE or THEN
   ZSUMMARY-EFFECT? IF
      ZSHAPE @ 1 = IF CTL-ZERO-TRUE or THEN
      ZSHAPE @ 3 = IF CTL-ZERO-FALSE or THEN
   THEN
   NO-ACTS @ IF CTL-ACTS invert and THEN CTLNEW !
   \ A recursive call keeps what the definition keeps: from all intact, AND in each edge's mask
   \ until none changes (induction on the throwing frame's depth). Without one no edge reads it.
   INTACT @ 0=  XBASE-R ROW-TERMS 0=  and  sig 0=  or IF 0 0 ELSE
      RECURSED @ 0= IF
         THDEDGES @ XEDGES-MASK INTACT @ and XBASE-D ROW-TERMS XMASK-LOW
         THREDGES @ XEDGES-MASK XBASE-R ROW-TERMS XMASK-LOW
      ELSE
         XMASK-ALL XMASK-ALL RECUR-KEEP!
         BEGIN
            THDEDGES @ XEDGES-MASK INTACT @ and XBASE-D ROW-TERMS XMASK-LOW  RECUR-DKEEP @ and
            THREDGES @ XEDGES-MASK XBASE-R ROW-TERMS XMASK-LOW  RECUR-RKEEP @ and
            over RECUR-DKEEP @ <>  over RECUR-RKEEP @ <>  or
         WHILE RECUR-KEEP! REPEAT
      THEN
   THEN   \ an input INTACT lost is in no mask
   CTLRNEW !  CTLDNEW !
   sig IF NZ-FACT ELSE 0 THEN CTLZNEW ! ;

\ The body names a type a rejected declaration would have made, so nothing from there on is
\ judged: one that had not failed before it is rejected without a record.
: TYPE-UNKNOWN ( -- )
   FAILSET @ 0=  TBASE@ FAILB @ + SIG-UNRES-A @ - 0 >=  or IF SIG-LOST UNKNOWN-USED ! THEN
   SIG-UNRES-CLEAR  0 OK !  -1 FAILSET ! ;

\ One walk to the verdict: the verdict, PATH-MAY? before MAY-END and whether
\ the walk reached the verdict; a walk stopped short answers 2.
: CHECK-JUDGE ( str -- n bool bool )
   {: s:str :}
   CELLS-NONE UNREC-DIN !  CELLS-NONE UNREC-DOUT !
   WRITE-WINDOW-CK
   -1 PARSE-COMPLETE !
   s CHECK-RESET
   DOES-HELD @ 0 <> IF s" does>" ELSE s" ;" THEN CHECK-SCAN
   DOES-HELD @ 0 <>  TORDER-SCAN-UNKNOWN @ 0=  and IF s" does>" DOES-UNMADE-REJECT THEN
   \ A definition left to the run makes only itself, so it marks its own name.
   SIG-UNRES @ SGBAD @ 0= and IF
      0 LAYOUT-XPORT !  0 BIND-HORIZON !  CK-CLOSE-CLEAR
      SIG-LOST 0 <> IF TYPE-UNKNOWN CHECK-VERDICT RES-FALSE RES-TRUE EXIT THEN
      NMA @ NMU @ >str CHECKER-UNSEEN-NAME
      2 RES-FALSE RES-FALSE EXIT
   THEN
   \ A parent-order pass checks a definer's head before its does> clause; the
   \ parent's closing pass checks it again once the clause is checked and
   \ neither rejected nor left to the run.
   TORDER-ACTIVE @ TORDER-PARENT-GATE >=
   RCOMPILE @ 0= REJECTION @ USING-KIND? 0= and and IF
      0 LAYOUT-XPORT !  0 BIND-HORIZON !  CK-CLOSE-CLEAR
      2 RES-FALSE RES-FALSE EXIT
   THEN
   \ Unknown order cannot certify or even publish a declared recovery row.
   \ Its selected trusted tick is already pinned for the verifier's warning.
   TORDER-SCAN-UNKNOWN @ IF
      0 LAYOUT-XPORT !  0 BIND-HORIZON !  CK-CLOSE-CLEAR
      2 RES-FALSE RES-FALSE EXIT
   THEN
   \ A body that walked no token past its name is pinned at its closer.
   FAILSET @ 0=  FAILTU @ 0=  NAME-PINNED? or  and IF
      DOES-HELD @ 0 <> IF s" does>" ELSE s" ;" THEN CLOSER-PIN!
   THEN
   0 LAYOUT-XPORT !                  \ boundary unification is never in transport mode
   DOES-HELD @ 0 <> IF s" does>" ELSE s" ;" THEN CHECK-FOLD-EXITS
   CONM @ 0 <> IF MD-CON-TRUNC MDIAG! THEN     \ latch truncation BEFORE the boundary
   FIELD-LOAN-PENDING @ IF MD-FIELD-NAME MDIAG! SCOPE-FIELD-REJECT THEN
   CHECKER-MATCH-MODE @ 0 <>  MF-DEPTH @ 0 <>  or IF MD-TRUNC MDIAG! THEN   \ unify pins its own mismatch
   CHECK-NO-BORROW
   PATH-MAY? {: may:bool :}
   DOES-HELD @ 0 <> IF s" does>" ELSE s" ;" THEN MAY-END
   REGION-CLOSE
   CHECK-SIG? CHECK-RETURNS? and OK @ and IF PASS-FACT ELSE 0 THEN CTLPNEW !
   END-COERCES? {: coerces:bool :}
   CHECK-SIG? CHECK-RETURNS? and coerces and IF CHECK-FRESH-OUTPUT THEN
   \ After the declared outputs, which say whether a RECURSE's input is returned.
   RECUR-SETTLE
   CHECK-SIG? CHECK-RETURNS? 0= and IF FRESH-CLAIM THEN   \ a body that never returns resolves its fresh names too
   \ An inferred effect records its data rows only (CHECKER-USIG-CERT-CURRENT);
   \ they hold a binder only where a declared one may (PSIG).
   CHECK-SIG? 0= IF
      BROW @ RBROW @ 0 MD-INPUT-NARROWED RUNS-CHECK
      BROW @ RBROW @ 0 RUNS-PROMOTE
      INFER-FRESH-CLAIM
      BROW @ RES-TRUE FORALL-PLACE?  DCUR @ RES-FALSE FORALL-PLACE? and
      0= IF MD-BINDER-PLACE CF-FAIL THEN
   THEN
   DEF-LSC-CK
   CF-OPEN? IF MD-CF-OPEN CF-FAIL THEN
   CHECK-RBALANCE
   CHECK-RET-SIG? coerces and IF SGROUT @ RSUNI-COERCE THEN
   LIN-TAINT-RAISE                                    \ before RECUR-CHECK meets the recursive calls
   CHECK-SIG? OK @ and IF NP-CHECK THEN               \ declared quantifiers must stay parametric
   LINK-BLOCKS  LINK-OUTS                             \ the declared outputs now tell what the body returns
   NPBAD @ 0= IF DOES-HELD @ 0 <> IF s" does>" ELSE s" ;" THEN DUE-RAISE THEN
   \ Only a body whose deferred pairs pass takes the declared rows: a rejection renders its own.
   OK @ IF
      CHECK-SIG? CHECK-RETURNS? and coerces and IF SGIN @ BROW !  SGOUT @ DCUR ! THEN
      CHECK-RET-SIG? coerces and IF SGRIN @ RBROW !  SGROUT @ RCUR ! THEN
   THEN
   OK @ BWIN-UNJUDGED @ or 0 <> IF TFC-PADS-SETTLE THEN
   LIN-TAINT-SCAN
   CHECK-DEPTH-FITS
   \ The keepers an inferred record states are seeded, and the flows close on them,
   \ before the verdict, so a rejection the closure raises is this body's.
   CHECK-SIG? 0=  OK @ 0 <> and  NMU @ 0 > and IF
      BROW @ QP-IN KEEP-INNER  DCUR @ QP-OUT KEEP-INNER  REGION-CLOSE
   THEN
   CHECK-VERDICT  may  RES-TRUE ;

: RECUR-AGAIN? ( n -- bool )
   VERDICT-CHECKED <>  THDEDGES @ XEDGES-OTHER? or  RECUR-ASSUMED @ 0 <> and ;

\ The tape, the pending uses and the completion candidates a walk of the body
\ appends to, and whether it reached the cursor.
: WALK-MARK ( -- n n n n n n n )
   REC-MARK  PU-N @  CUR-RN @  CB-N @  CUR-DONE @ ;

: WALK-CUT ( n n n n n n n -- )
   CUR-DONE !  CB-N !  CUR-RN !  PU-N !  REC-CUT ;

: CHECK-ASSUMING ( str -- n bool bool ) {: s:str :}
   -1 RECUR-ASSUME !  [: s CHECK-JUDGE ;] [: 0 RECUR-ASSUME ! ;] finally ;

\ Whether verdict V of an unjudged walk refuses its tokens: a token the load's
\ compiler cannot compile took the pin (RCOMPILE) over every failure before it.
: TOKENS-REFUSED? ( n -- bool )
   VERDICT-REJECTED =  RCOMPILE @ 0 <>  and ;

\ An unjudged walk's verdict V as its caller acts on it: V when it refuses the
\ tokens or defers to the run, else certified whatever the effect.
: UNJUDGED-VERDICT ( n -- n ) {: v:n :}
   v TOKENS-REFUSED?  v VERDICT-DEFERRED =  or IF v EXIT THEN
   VERDICT-CHECKED ;

\ States: WALK-NONE, self-calls throw nothing; WALK-ALL once RECUR-AGAIN?, every self-call
\ throws and none is assumed; WALK-NONE again once both rejected, so its rejection renders;
\ DONE publishes the last walk.
\ The assumption only takes throw edges away, which leaves cells fresh, inputs kept and
\ proofs whole.
: CHECK   \ ( a u -- -1=certified | 0=rejected | 1=uncheckable | 2=deferred )
   {: s:str :}
   WALK-MARK {: ix:n cw:n bw:n pu:n rn:n cb:n done:n :}
   s CHECK-ASSUMING {: v0:n may0:bool reached0:bool :}
   reached0 IF v0 RECUR-AGAIN? ELSE RES-FALSE THEN IF
      SIG-EFF-DROP
      ix cw bw pu rn cb done WALK-CUT
      s CHECK-JUDGE {: v1:n may1:bool reached1:bool :}
      reached1  v1 VERDICT-REJECTED = and  v0 VERDICT-REJECTED = and IF
         SIG-EFF-DROP
         ix cw bw pu rn cb done WALK-CUT
         s CHECK-ASSUMING
      ELSE v1 may1 reached1 THEN
   ELSE v0 may0 reached0 THEN
   \ The declared effect's record, when SIG-EFF-CACHE! made one, goes with a walk that stops.
   0= IF 2drop SIG-EFF-DROP 2 EXIT THEN
   {: may:bool :}
   dup DVERD !
   dup 0= IF RIGID-DIAG-CLASSIFY THEN
   BWIN-UNJUDGED @ 0=  over TOKENS-REFUSED?  or  UNKNOWN-USED @ 0=  and {: says:bool :}
   dup VERDICT-REJECTED =  over VERDICT-UNCHECKABLE =  or
   REJECTION:QUIET@ 0= and  says and IF DIAG-PRINT THEN
   \ The declared rows stay on, with their record where there is one, until the
   \ diagnostic above renders them.
   SIG-EFF-DROP
   0 BIND-HORIZON !                                   \ the record step asks the store, not the walk
   CK-CLOSE-CLEAR
   \ An unjudged scan's call rows are the width authority whatever its verdict,
   \ so a rejected TRUSTED: body still states its call rows.
   dup VERDICT-CHECKED =  LEFT-AT-CALL? or  NMU @ 0 >  and {: walked:bool :}
   walked  BWIN-UNJUDGED @ 0 <> or IF
      CALL-FINALIZE WF-NOTE-SCAN LOC-CLASS-SCAN
   THEN
   walked IF
      NMA @ NMU @ >str CHECK-REC-ADMIT
      \ Every fact below is about the symbol the definition is recorded under,
      \ never about what its name binds: the lookup cannot see a definition the
      \ engine has not published, and answers the word it shadows.
      NMA @ NMU @ >str CHECKER-RECORD-SYM {: sym:n :}
      may CHECK-SIG? WALK-FACTS
      \ The identity the symbol already carries (CTL-IDENTITY: the intrinsic
      \ tag and the engine's-own-word mark) stays: a replay of the engine's
      \ own source re-records the word and never runs the line that tagged
      \ it, while `undefine` zeroed it, so a redefinition carries none.
      \ CTL-RENDERS and CTL-EVALUATES stay for the same reason: the evaluate
      \ boundary's are axioms, and no body derives them.
      sym CTL-FLAGS-SYM CTL-IDENTITY CTL-RENDERS or CTL-EVALUATES or CTL-NOMINAL or and
      CTLNEW @ or CTLNEW !
      \ The control word and the NONZERO cell together say whether this
      \ definition adds anything the store does not already hold about its
      \ symbol.
      sym CTL-WORD-SYM
      CTLNEW @ CTLDNEW @ CTLRNEW @ XFER-PACK <>
      sym NORET-NONZERO@ CTLZNEW @ <> or
      sym NORET-PASS@ CTLPNEW @ <> or
      sym NORET-READS@ CTLKNEW @ <> or IF
         sym CTLNEW @ CTLDNEW @ CTLRNEW @
         sym NORET-CREATES@ sym NORET-SOURCE@ CTLZNEW @ CTLPNEW @ CTLKNEW @ NORET-APPEND
      THEN
      CHECK-SIG? IF
         NMA @ NMU @ >str  CHECKER-USIG-CERT-PARSED
      ELSE
         NMA @ NMU @ >str REC-SIG
      THEN
      sym CK-CLOSE!
   THEN
   \ The engine compiles a TRUSTED: body this walk rejects: the word acts as its body does.
   walked 0=  BWIN-UNJUDGED @ 0 <> and  NMU @ 0 > and  INHSET @ CTL-ACTS and 0 <> and IF
      NMA @ NMU @ >str CHECKER-RECORD-SYM {: usym:n :}
      usym  usym CTL-FLAGS-SYM CTL-ACTS or  usym CTL-MASKS-SYM NORET-ADD-SYM
   THEN
   \ A body left at a token is recorded for callers and duplicates, with the
   \ may-claims seen, CTL-OPAQUE and CTL-MAYDEAD for the rest, and unsettled inputs.
   dup VERDICT-DEFERRED =  UNSEEN @ 0 <>  and  NMU @ 0 >  and  CHECK-SIG? and
   TORDER-ACTIVE @ TORDER-PARENT-GATE < and IF
      NMA @ NMU @ >str CHECK-REC-ADMIT
      NMA @ NMU @ >str CHECKER-RECORD-SYM {: lsym:n :}
      lsym  INH-FACTS CTL-OPAQUE or CTL-MAYDEAD or  0 0  lsym NORET-CREATES@
      NZ-LEFT-FACT 0 -1 NORET-ADD-READS
      NMA @ NMU @ >str  NMOFF @ TADDR NMU @ >str  RES-TRUE CHECKER-USIG-CERT-ADD-PENDING
   THEN
   dup 0 =  over 1 = or  MULTI-ERR? and  NMU @ 0 > and
   REJECTION:QUIET@ 0= and BWIN-UNJUDGED @ 0= and IF
      MULTI-REJECTED
   THEN
   BWIN-UNJUDGED @ 0 <> IF UNJUDGED-VERDICT THEN ;

\ The source pre-pass learns definers in entries keyed by this checker's symbol
\ ids and appends each new entry at this count.
variable VERIFY-DEFINER-N   0 VERIFY-DEFINER-N !
\ Its `parses:` entries are keyed by the same ids; their terminators' bytes lie
\ past the entries that hold them, so the count bounds those bytes too.
variable VERIFY-PARSES-N   0 VERIFY-PARSES-N !

\ The stores a scope's restore and a failed load's cut both take back; an
\ RM-REC holds their ends.
$0 constant RM.UEND
$8 constant RM.NEND
$10 constant RM.CTN
$18 constant RM.CTU
$20 constant RM.VRECN
$28 constant RM.VRECF
$30 constant RM.VRECND
$38 constant RM.VNARGN
$40 constant RM.VRECU
$48 constant RM.VDEFN
$50 constant RM.VPRSN
$58 constant RM.PDECL-END                  \ the kept parses declarations' end
$60 constant RM.DFEREND
$68 constant RM.SIMMN                      \ the source-immediate table's size
$70 constant RM.POLICYN                    \ the policy symbols' count
$78 constant RM-REC

: STORE-MARK ( ^n -- ) {: r:^ :}
   UEND @ r RM.UEND + !
   NORET-END @ r RM.NEND + !
   NORET-END @ NORET-MARK !
   CTN @ r RM.CTN + !
   CT-STR-U @ r RM.CTU + !
   VREC-N @ r RM.VRECN + !
   VREC-FIELD-N @ r RM.VRECF + !
   VREC-NODE-N @ r RM.VRECND + !
   VNARG-N @ r RM.VNARGN + !
   VREC-STR-U @ r RM.VRECU + !
   VERIFY-DEFINER-N @ r RM.VDEFN + !
   VERIFY-PARSES-N @ r RM.VPRSN + !
   PDECL-END @ r RM.PDECL-END + !
   DFER-END @ r RM.DFEREND + !
   SIMM-N @ r RM.SIMMN + !
   POLICY-SYM-N @ r RM.POLICYN + ! ;

\ A scope's cut too can take the record the live window names.
: STORE-CUT ( ^n -- ) {: r:^ :}
   r RM.UEND + @ CHECKER-RETRACT-RECORDS
   r RM.NEND + @ NORET-RESTORE-END
   r RM.CTN + @ r RM.CTU + @ CT-REWIND
   r RM.VRECN + @ r RM.VRECF + @ r RM.VRECND + @ r RM.VNARGN + @ r RM.VRECU + @
   VREC-REWIND
   r RM.VDEFN + @ VERIFY-DEFINER-N !
   r RM.VPRSN + @ VERIFY-PARSES-N !
   r RM.PDECL-END + @ PDECL-REWIND
   r RM.DFEREND + @ DFER-REWIND
   r RM.SIMMN + @ SIMM-REWIND
   r RM.POLICYN + @ POLICY-SYM-N ! ;

EXPORT TFAM:TF-MARK
EXPORT TFAM:TF-REWIND
EXPORT TFAM:TF-RBF-REC
EXPORT SCHEMA-REG:SCH-CUT
EXPORT SCHEMA-REG:SCH-MARK
EXPORT SCHEMA-REG:SCH-RBF-REC

$0 constant RBF.SYMN-OFF
$8 constant RBF.SYMU-OFF
$10 constant RBF.CAND-OFF
$18 constant RBF.VSIG-OFF
$20 constant RBF.PKGMODE-OFF
$28 constant RBF.PKGU-OFF
$30 constant RBF.COORD-OFF
$38 constant RBF.OVNDICT-OFF               \ the checker overlay's NDICT, log count,
$40 constant RBF.OVLOG-OFF                 \ CP and WIDN (CHECKER-OVERLAY:MARKS)
$48 constant RBF.OVCP-OFF
$50 constant RBF.OVWIDN-OFF
$58 constant RBF.FLOOR-OFF
$60 constant RBF.NDICT-OFF                 \ the dictionary's record count
$68 constant RBF.PKGA-OFF                  \ the open package's name offset
$70 constant RBF.HELD-OFF                  \ the held facts count
$78 constant RBF.PKGN-OFF                  \ the package table's count
$80 constant RBF.STORES-OFF                \ the stores' mark (STORE-MARK)
RBF.STORES-OFF RM-REC + constant RBF.SCH-OFF
RBF.SCH-OFF SCH-RBF-REC + constant RBF.TF-OFF
RBF.TF-OFF TF-RBF-REC + constant RBF.USE-OFF   \ the import entries (CK-USE-SAVE)
RBF.USE-OFF CK-USE-SNAP-BYTES + constant RBF-REC
\ RBF.COORD distinguishes an ordinary checker scope (-1) from a declaration
\ frame's START tag.
-1 constant RBF-NO-COORDINATOR

: RBF.SYMN ( ^a -- ^a ) RBF.SYMN-OFF + ;
: RBF.SYMU ( ^a -- ^a ) RBF.SYMU-OFF + ;
: RBF.PKGN ( ^a -- ^a ) RBF.PKGN-OFF + ;
: RBF.CAND ( ^a -- ^a ) RBF.CAND-OFF + ;
: RBF.VSIG ( ^a -- ^a ) RBF.VSIG-OFF + ;
: RBF.PKGMODE ( ^a -- ^a ) RBF.PKGMODE-OFF + ;
: RBF.PKGU ( ^a -- ^a ) RBF.PKGU-OFF + ;
: RBF.PKGA ( ^a -- ^a ) RBF.PKGA-OFF + ;
: RBF.STORES ( ^a -- ^a ) RBF.STORES-OFF + ;
: RBF.SCH ( ^a -- ^a ) RBF.SCH-OFF + ;
: RBF.TF ( ^a -- ^a ) RBF.TF-OFF + ;
: RBF.USE ( ^a -- ^a ) RBF.USE-OFF + ;
: RBF.COORD ( ^a -- ^a ) RBF.COORD-OFF + ;
: RBF.OVNDICT ( ^a -- ^a ) RBF.OVNDICT-OFF + ;
: RBF.OVLOG ( ^a -- ^a ) RBF.OVLOG-OFF + ;
: RBF.OVCP ( ^a -- ^a ) RBF.OVCP-OFF + ;
: RBF.OVWIDN ( ^a -- ^a ) RBF.OVWIDN-OFF + ;
: RBF.FLOOR ( ^a -- ^a ) RBF.FLOOR-OFF + ;
: RBF.NDICT ( ^a -- ^a ) RBF.NDICT-OFF + ;
: RBF.HELD ( ^a -- ^a ) RBF.HELD-OFF + ;

16 constant RBF-CAP-INIT
variable RBF-CAP-V   RBF-CAP-INIT RBF-CAP-V !
create RBF-A-BOOT      RBF-CAP-INIT RBF-REC * allot
PERSISTED-TABLE-BASE RBF-A-P       RBF-A-BOOT RBF-A-P !
: RBF-BASE ( -- ^n ) RBF-A-P @ ;
variable RBF-DEPTH   0 RBF-DEPTH !

: RBF-GROW ( -- )
   RBF-CAP-V @ 2 * {: nc:n :}
   RBF-A-P RBF-CAP-V @ RBF-REC *  nc RBF-REC *  REG-GROW1
   nc RBF-CAP-V ! ;
: RBF-ENSURE ( -- )
   RBF-DEPTH @ RBF-CAP-V @ < IF exit THEN
   RBF-GROW ;
: RBF-CUR ( -- ^n )       RBF-DEPTH @ RBF-REC * RBF-BASE + ;
: RBF-TOP ( -- ^n )       RBF-DEPTH @ 1 - RBF-REC * RBF-BASE + ;

\ An import savepoint: the entry count, then the reachable entries. Nested
\ neutral scopes may overwrite any prefix, not just append imports. The names
\ the entries point at are packages' from before the scope's mark, which the
\ rollback keeps.
: CK-USE-SAVE ( ^n n -- ) {: dst:^ u:n :}
   u dst !
   CK-USE-NAMES dst CELL + u 2 * ARENA-CELLS-COPY ;

: CK-USE-RESTORE ( ^n -- ) {: src:^ :}
   src CELL + CK-USE-NAMES src @ 2 * ARENA-CELLS-COPY ;

EXPORT CHECKER-OVERLAY:MARKS

: RBF-SAVE-INTO ( ^n -- ) {: r:^ :}
   r RBF.STORES STORE-MARK
   r RBF.SCH SCH-MARK
   r RBF.TF TF-MARK
   SYM-N @ r RBF.SYMN !
   SYM-STR-U @ r RBF.SYMU !
   SYM-PKG-N @ r RBF.PKGN !
   CHK-CAND @ r RBF.CAND !
   VSIG @ r RBF.VSIG !
   CHECKER-PACKAGE-MODE @ r RBF.PKGMODE !
   CHECKER-PACKAGE-U @ r RBF.PKGU !
   CHECKER-PACKAGE-NAME @ r RBF.PKGA !
   r RBF.USE CK-USE-SCAN-N CK-USE-SAVE
   MARKS
   r RBF.OVWIDN !  r RBF.OVCP !  r RBF.OVLOG !  r RBF.OVNDICT !
   PASS-FLOOR @ r RBF.FLOOR !
   ndict@ r RBF.NDICT !
   HELD-FACTS r RBF.HELD !
   RBF-NO-COORDINATOR r RBF.COORD ! ;

\ A record made inside a scope keeps no facts text past it: the checker binds a
\ name it does not know through its record's text (CHECK:READ-BOUND), so the
\ text would bring back a name the scope retired.
: RBF-FACTS-FORGET ( n -- )
   ndict@ swap ?do 0 i record-facts! loop ;

\ A plain load's scope takes back the facts entries held in it, and its amended older
\ records their slots: the stores it cuts held what the amendments declared.
: RBF-HELD-CUT ( ^n -- ) {: r:^ :}
   BUILDING? IF EXIT THEN
   r RBF.NDICT @  r RBF.HELD @  HELD-RESTORE
   r RBF.HELD @ DROP-FACTS ;

EXPORT CHECKER-OVERLAY:ROLLBACK

: RBF-RESTORE-FROM ( ^n -- ) {: r:^ :}
   r RBF.PKGA @ CHECKER-PACKAGE-NAME !
   r RBF.USE CK-USE-RESTORE
   r RBF.OVNDICT @  r RBF.OVLOG @  r RBF.OVCP @  r RBF.OVWIDN @
   ROLLBACK
   r RBF.STORES STORE-CUT
   r RBF.SYMN @ r RBF.SYMU @ r RBF.PKGN @ SYM-REWIND
   r RBF.CAND @ CHK-CAND !
   r RBF.VSIG @ VSIG !
   r RBF.PKGMODE @ CHECKER-PACKAGE-MODE !
   r RBF.PKGU @ CHECKER-PACKAGE-U !
   r RBF.FLOOR @ PASS-FLOOR ! ;

\ A load's mark leaves out the symbol table: an entry holds only a package, visibility and name.
RM-REC constant LM.SCH
LM.SCH SCH-RBF-REC + constant LM.TF
LM.TF TF-RBF-REC + CHECKER-OWNER-ABI:OWNER-MARK-SIZE <> [if]
   s" checker: a load's mark does not fill OWNER-MARK-SIZE" EXIT-STATUS:INTERNAL die
[then]

: LOAD-MARK ( ^u8 -- ) CELL-VIEW {: r:^ :}
   r STORE-MARK
   r LM.SCH + SCH-MARK
   r LM.TF + TF-MARK ;

: LOAD-CUT ( ^u8 -- ) CELL-VIEW {: r:^ :}
   r LM.SCH + SCH-CUT
   r LM.TF + TF-REWIND
   r STORE-CUT ;

: RBF-PUSH ( -- )
   RBF-ENSURE
   RBF-CUR RBF-SAVE-INTO
   RBF-DEPTH @ 1 + RBF-DEPTH ! ;

EXPORT CHECKER-OVERLAY:CLOSE-SCOPE

: RBF-POP ( -- )
   0 UWIN-VALID !
   RBF-TOP {: r:^ :}
   r RBF.SCH SCH-CUT
   r RBF.TF TF-REWIND
   RBF-DEPTH @ CLOSE-SCOPE
   RBF-DEPTH @ 1 - RBF-DEPTH !
   RBF-CUR RBF-RESTORE-FROM
   RBF-CUR RBF-HELD-CUT
   RBF-CUR RBF.NDICT @ RBF-FACTS-FORGET ;

: RBF-FINALIZE ( -- )     \ keep every published entry and release the live savepoint
   RBF-DEPTH @ CLOSE-SCOPE
   RBF-DEPTH @ 1 - RBF-DEPTH ! ;

;package
package CHECKER-DECL-FRAME
EXPORT CHECK:RBF-REC
EXPORT CHECK:RBF-BASE
EXPORT CHECK:RBF-DEPTH
EXPORT CHECK:RBF.COORD
EXPORT CHECK:RBF-NO-COORDINATOR
EXPORT CHECK:RBF-POP
EXPORT CHECK:RBF-PUSH
EXPORT CHECK:RBF-TOP

: FRAME ( n -- ^n )
   RBF-REC * RBF-BASE + ;

: ORDINARY? ( n -- bool )
   FRAME RBF.COORD @ RBF-NO-COORDINATOR = ;

: DECL-AT? ( n n -- bool ) {: idx:n depth:n :}
   idx FRAME RBF.COORD @ depth = ;

\ Is there one more leaked ordinary scope below the ones already counted?
: ORDINARY-BELOW? ( n -- n bool )
   dup RBF-DEPTH @ >= IF 0 0= 0= EXIT THEN
   dup RBF-DEPTH @ 1 - swap - ORDINARY? ;

: ORDINARY-RUN ( -- n )      \ ordinary scopes above the first declaration frame
   0
   BEGIN ORDINARY-BELOW? WHILE
      1 +
   REPEAT ;

: POP-ORDINARY ( n -- )
   BEGIN dup 0 > WHILE
      RBF-POP
      1 -
   REPEAT
   drop ;

: START ( n -- ) {: depth:n :}
   RBF-PUSH
   RBF-TOP {: r:^ :}
   depth r RBF.COORD ! ;

: PREPARE ( n -- bool ) {: depth:n :}
   RBF-DEPTH @ 0= IF 0 0= 0= EXIT THEN
   RBF-DEPTH @ 1 - depth DECL-AT? ;

: FRAME-MISMATCH ( -- )
   s" checker: declaration rollback frame mismatch" EXIT-STATUS:INTERNAL die ;

\ Find the declaration's frame underneath leaked ordinary scopes before
\ consuming them. If it is not there the frame stack is beyond
\ repair, so fail closed while the legitimate outer frames are still intact.
: ROLLBACK ( n -- ) {: depth:n :}
   ORDINARY-RUN {: leaked:n :}
   RBF-DEPTH @ leaked - 1 - {: idx:n :}
   idx 0 < IF FRAME-MISMATCH THEN
   idx depth DECL-AT? 0= IF FRAME-MISMATCH THEN
   leaked POP-ORDINARY
   RBF-POP ;

\ The declaration runner releases after its participant commits succeed.
: RELEASE ( -- )
   RBF-DEPTH @ 1 - RBF-DEPTH ! ;

;package
package CHECK

EXPORT CHECKER-OVERLAY:OPEN-SCOPE

\ The scope opener for replaying STANDALONE source. A separate file's package
\ context is whatever it declares, so this scope starts at top level: no open
\ package and no imports.
: CHECKER-SCOPE-START-NEUTRAL ( -- )
   RBF-PUSH
   [: RES-TRUE RBF-DEPTH @ OPEN-SCOPE ;] catch {: rc:n :}
   rc 0= IF EXIT THEN
   RBF-POP
   rc throw ;

: CHECKER-SCOPE-DONE ( -- )
   RBF-POP ;

: CHECKER-SCOPE-DEPTH ( -- n )
   RBF-DEPTH @ ;

public
\ Runs q in a checker scope at neutral top level, no open package and no
\ imports, and closes the scope however q ends.
: SCOPED ( [ -- ] -- ) {: q :}
   CHECKER-SCOPE-START-NEUTRAL
   q catch {: rc:n :}
   CHECKER-SCOPE-DONE
   rc 0 <> IF rc throw THEN ;
private

EXPORT CHECKER-OVERLAY:OPEN?

\ --- the verifier window --------------------------------------------------
\ A window that opens the checker overlay takes back at its done the entries its
\ source recorded; one opened while the overlay is open leaves them to it.
: CHECKER-VERIFY-PKG-START ( -- )
   CHECKER-VERIFY-WINDOW @ VERIFY-WINDOW-NONE <> IF NESTED-REJECT THEN
   AUTHORITY 0= IF CHECKER-PKG-CONTEXT-REJECT THEN drop drop
   OPEN? IF VERIFY-WINDOW-SHARED ELSE VERIFY-WINDOW-OWNED THEN {: win:n :}
   win VERIFY-WINDOW-OWNED = IF RBF-PUSH THEN
   [: RES-FALSE -1 OPEN-SCOPE ;] catch {: rc:n :}
   rc 0 <> IF
      win VERIFY-WINDOW-OWNED = IF RBF-POP THEN
      rc throw
   THEN
   win CHECKER-VERIFY-WINDOW !
   PASS-FLOOR @ VERIFY-FLOOR0 !  -1 PASS-FLOOR !
   CK-USE-ENGINE-DEPTH SOURCE-FLOOR ! ;

: CHECKER-VERIFY-PKG-DONE ( -- )
   CHECKER-VERIFY-WINDOW @ {: win:n :}
   -1 CLOSE-SCOPE
   0 BIND-HORIZON !
   VERIFY-FLOOR0 @ PASS-FLOOR !
   win VERIFY-WINDOW-OWNED = IF RBF-POP THEN
   VERIFY-WINDOW-NONE CHECKER-VERIFY-WINDOW ! ;

;package
package CHECKER-REG
EXPORT CHECK:CHECKER-VERIFY-PKG-START
EXPORT CHECK:CHECKER-VERIFY-PKG-DONE
' CHECKER-VERIFY-PKG-START DECLARATIONS CHECKER-OWNER-ABI:VERIFY-START-OFF + xt!
' CHECKER-VERIFY-PKG-DONE DECLARATIONS CHECKER-OWNER-ABI:VERIFY-DONE-OFF + xt!
;package
package CHECK

: CHECK-CANDIDATE-START ( -- )
   WRITE-WINDOW-CK
   CHK-CAND @ 0= IF UEND @ CK-PEND-FLOOR !  ndict@ CK-PEND-IX ! THEN   \ the outermost scope's floor
   RBF-PUSH
   -1 CHK-CAND !
   -1 VSIG !
   0 OPERANDS-SPENT ! ;   \ candidate text is RAW source: parsing-immediate payloads present

: CHECK-CANDIDATE-DONE ( n -- n )
   -1 OPERANDS-SPENT !    \ back to the engine-stream default (hook loads)
   0 BIND-HORIZON !
   WRAP-CLEAR          \ a candidate body armed like any other; the next real record is not its heir
   RBF-POP ;

: CHECKER-CANDIDATE-SCOPE-START ( -- )
   CHECK-CANDIDATE-START ;

: CHECKER-CANDIDATE-SCOPE-DONE ( -- )
   0 CHECK-CANDIDATE-DONE drop ;

: CHECK-WINDOWED ( str -- n )
   {: s:str :}
   WRITE-WINDOW-CK
   s CHECK ;

\ Arms the text as the rejection source, so a rejection is placed in it,
\ `<input>:L:C`, only when no source is armed and PLACE finds no source for
\ the text's first byte; answers whether it armed.
: ARM-TEXT ( str -- bool ) {: s:str :}
   REJECTION:SOURCE$ STR:LEN 0=  s STR:DATA REJECTION:PLACES? 0= and {: arm:bool :}
   arm IF s 1 1 0 REJECTION:SOURCE! THEN
   arm ;

: DISARM-TEXT ( bool -- )
   IF REJECTION:SOURCE-OFF THEN ;

\ Whether the name is a keyword or a number, which a load rejects; the
\ record is ended.
: CANDIDATE-NAME-REJECT? ( str -- bool ) {: s:str :}
   s SIG-LTRIM FIRST-TOKEN {: ns:str :}
   ns ns DEF-NAME-REJECT? {: bad:bool :}
   bad IF REJECTION:KEEP THEN
   bad ;

\ Runs Q, a walk nothing is published from, and puts back, however Q ends,
\ the checker cells such a walk moves.
: CELLS-KEPT ( R [ R -- S ] -- S )
   RECOVERY-USED?  BIND-HORIZON @  CHK-PROBE @  PU-N @  CUR-DONE @  CUR-GAP @
   VSIG @
   {: recovery:bool horizon:n probe:n pu:n done:n gap:n vsig:n :}
   [: recovery RECOVERY-USED!  horizon BIND-HORIZON !  probe CHK-PROBE !
      pu PU-N !  done CUR-DONE !  gap CUR-GAP !
      vsig VSIG ! ;] finally ;

\ Runs Q in a candidate scope of its own, off the completion cursor.
: CANDIDATE-WALK ( R [ R -- S ] -- S )
   {: q :}
   [: CHECK-CANDIDATE-START
      -1 CHK-PROBE !  -1 CUR-DONE !
      q [: 0 CHECK-CANDIDATE-DONE drop ;] finally ;] CELLS-KEPT ;

\ A probe a program calls runs as in the load: in a check, with the multi-error
\ flag on, through OWN-XT's word, so no record it writes is the check's.
CAST: PROBE>N ( [ str -- n nominal ] -- n )
CAST: >OWN-RUN ( n -- [ str n -- n nominal ] )
: RUN-PROBE ( str [ str -- n nominal ] -- n ) {: s:str q :}
   MULTI-ERR?  OWN-XT @ 0<>  and if  s q PROBE>N OWN-XT @ >OWN-RUN execute exit  then
   s q execute ;

: CHECK-CANDIDATE-TEXT! ( str -- n ) {: s:str :}
   WRITE-WINDOW-CK
   s ARM-TEXT {: arm:bool :}
   s CANDIDATE-NAME-REJECT? IF arm DISARM-TEXT 0 EXIT THEN
   [: [: s CHECK-WINDOWED ;] [: arm DISARM-TEXT ;] finally ;]
   CANDIDATE-WALK ;

;package
package CHECKER-PREFIX
EXPORT CHECK:CHECK-SCAN
EXPORT CHECK:CANDIDATE-WALK
EXPORT CHECK:CHECK-RESET
EXPORT CHECK:CHECKER-PREFIX-ACTIVE
EXPORT CHECK:CHECKER-PREFIX-CUT
EXPORT CHECK:CHECKER-PREFIX-MISS
EXPORT CHECK:CHECKER-PREFIX-ROLLBACK
EXPORT CHECK:OPERANDS-SPENT
EXPORT CHECK:WRITE-WINDOW-CK
: SCAN ( str -- bool )
   0 CHECKER-PREFIX-MISS !
   CHECKER-PREFIX-CUT @ CHECKER-PREFIX-ROLLBACK !
   CHECK-RESET
   s" " CHECK-SCAN                     \ a prefix: no closer
   CHECKER-PREFIX-MISS @ 0= ;

\ Ask only whether the newly captured part binds. Open control, quotation and
\ local scopes remain prefixes; the declared result and publication belong to
\ the caller's eventual `;`. No immediate word runs during this read.
: BIND? ( str n -- n bool ) {: s:str cut:n :}
   WRITE-WINDOW-CK
   cut CHECKER-PREFIX-CUT !
   [: -1 OPERANDS-SPENT !           \ the engine's body capture has spent parser operands
      -1 CHECKER-PREFIX-ACTIVE !
      [: s SCAN ;] [: 0 CHECKER-PREFIX-ACTIVE ! ;] finally ;]
   CANDIDATE-WALK {: answer:bool :}
   CHECKER-PREFIX-ROLLBACK @ answer ;

;package
package CHECK

\ The quiet probe: a caller that wants a verdict without a rejection diagnostic
\ asks here, so the render counter stays inside this file.
: CHECK-QUIET-TEXT! ( str -- n ) {: s:str :}
   WRITE-WINDOW-CK
   REJECTION:QUIET@ 1 + REJECTION:QUIET!
   [: s CHECK-CANDIDATE-TEXT! ;] catch {: v rc:n :}
   REJECTION:QUIET@ 1 - REJECTION:QUIET!
   rc 0= IF v EXIT THEN
   rc throw ;

: DEF-RESUMES? ( n -- bool )
   EXIT-STATUS:REJECTED =  MULTI-ERR? and ;

: DEF-RESUMED ( -- )
   0 LAYOUT-XPORT !  0 BIND-HORIZON ! ;

\ Resumes past a rejected body and records it when the walk threw; a throw
\ after the verdict came from the verdict's record step, which judged the name.
: CHECK-DEF-THREW ( -- )
   DEF-RESUMED  DVERD @ VERDICT-NONE = IF MULTI-REJECTED THEN ;

EXPORT CHECKER-TAPE:DONE

\ Like CHECK, for the text `NAME ( in -- out ) body` with no `:` or `;`: verifies
\ the body against the declared effect and rejects a mismatch.
: CHECK-TEXT! ( str -- n ) {: s:str :}
   WRITE-WINDOW-CK
   0 UWIN-VALID !
   -1 VSIG !
   TORDER-ACTIVE @ TORDER-SCAN-UNKNOWN @ {: oldactive:n oldunknown:n :}
   1 TORDER-DEPTH +!
   TORDER-CHECKING TORDER-ACTIVE !  0 TORDER-SCAN-UNKNOWN !
   PU-N @ {: pu0:n :}
   CUR-TAKE {: took:bool :}
   s ARM-TEXT {: arm:bool :}
   [: s CHECK-WINDOWED ;] catch {: v rc:n :}
   arm DISARM-TEXT
   -1 TORDER-DEPTH +!
   TORDER-SCAN-UNKNOWN @ {: unknown:n :}
   oldactive TORDER-ACTIVE !  oldunknown TORDER-SCAN-UNKNOWN !
   \ The record step reads what the walk left, so it runs before the exit's
   \ handlers, which may start a check; the exit runs whatever either throws.
   rc 0 <> IF 0 PARSE-COMPLETE ! THEN
   rc DEF-RESUMES? IF [: CHECK-DEF-THREW ;] ELSE [: ;] THEN catch {: trc:n :}
   [: pu0 took PUBLISH-EXIT ;] catch {: prc:n :}
   rc 0 <> rc DEF-RESUMES? 0= and IF rc throw THEN
   trc 0 <> IF trc throw THEN
   prc 0 <> IF prc throw THEN
   rc 0= IF v ELSE 0 THEN {: verdict:n :}
   0 VSIG !
   ARMED @ 0 <> {: recording:bool :}
   unknown 0= recording and IF s verdict DONE THEN
   verdict ;

\ Runs the probe of kind k, a CHECKER-OWNER-ABI:PROBE- kind, on the text in
\ this checker.
: OWNED-PROBE ( str n -- n ) {: s:str k:n :}
   k CHECKER-OWNER-ABI:PROBE-CHECK = IF s ['] CHECK-TEXT! RUN-PROBE ELSE
   k CHECKER-OWNER-ABI:PROBE-CANDIDATE = IF s ['] CHECK-CANDIDATE-TEXT! RUN-PROBE ELSE
   k CHECKER-OWNER-ABI:PROBE-QUIET = IF s ['] CHECK-QUIET-TEXT! RUN-PROBE ELSE
      s" checker: a probe of no kind the checker knows" EXIT-STATUS:INTERNAL die
   THEN THEN THEN ;

EXPORT CHECKER-REG:SOURCE-OWNER-A

\ The probe operation of owner record p. A build hosted by an hb whose record
\ ends before PROBE-OFF dies here: host it with an hb built from this tree.
: OWNER-PROBE ( ^u8 -- n ) {: p:^ :}
   p CHECKER-OWNER-ABI:HEADER-BYTES - CELL-VIEW @ CHECKER-OWNER-ABI:MAGIC =
   p CELL - CELL-VIEW @ CHECKER-OWNER-ABI:PROBE-OFF CELL + < 0= and
   IF p CHECKER-OWNER-ABI:PROBE-OFF + CELL-VIEW @ ELSE 0 THEN {: op:n :}
   op 0= IF
      s" checker: the checker that owns the source runs no probe" EXIT-STATUS:INTERNAL die
   THEN
   op ;

\ A probe runs in the checker that owns the source, or here with none: a build's
\ copy of this checker runs over hb's dictionary with none of its state opened.
CAST: >PROBE ( n -- [ str n -- n ] )
: PROBE ( str n -- n ) {: s:str k:n :}
   SOURCE-OWNER-A @ {: owner:^ :}
   owner NULL-PTR = owner DECLARATIONS = or IF s k OWNED-PROBE EXIT THEN
   s k owner OWNER-PROBE >PROBE execute ;

global
: CHECK! ( str -- n ) CHECKER-OWNER-ABI:PROBE-CHECK PROBE ;
: CHECK-CANDIDATE! ( str -- n ) CHECKER-OWNER-ABI:PROBE-CANDIDATE PROBE ;
: CHECK-QUIET-CANDIDATE! ( str -- n ) CHECKER-OWNER-ABI:PROBE-QUIET PROBE ;
private

EXPORT CHECKER-EFFECT-AUTHORITY:SCAN

\ A TRUSTED: body's walk, which fills the elaborator's source tape and refuses its
\ tokens as a `:` body's; its declared effect is the assertion, so none is judged.
: CHECK-UNJUDGED! ( str -- n ) {: s:str :}
   WRITE-WINDOW-CK
   -1 BWIN-UNJUDGED !
   0 [: drop s CHECK-TEXT! ;] SCAN {: v rc:n :}
   0 BWIN-UNJUDGED !
   rc 0 <> IF rc throw THEN
   ARMED @ 0= 0=  LMODE @ 0= and  #CFC @ 0= and
   CONM @ 0= and  CHECKER-MATCH-MODE @ 0= and  MF-DEPTH @ 0= and
   FIELD-LOAN-PENDING @ 0= and PARSE-COMPLETE @ 0= 0= and UWIN-VALID !
   v ;

;package
package CHECKER-PREFLIGHT

: RESET ( -- )
   0 ACTIVE !
   NULL-PTR TARGET-A!  0 TARGET-U ! ;

\ Runs Q, the check of a text whose last token is the immediate TS, and
\ rejects TS there whatever the checker knows of it.
: WITH-TARGET ( str [ -- n ] -- n )
   {: ts:str q :}
   ts STR:DATA TARGET-A!  ts STR:LEN TARGET-U !
   -1 ACTIVE !
   q [: RESET ;] finally ;

;package
package CHECK

\ A clause's data-field address is the created word's raw storage, so its
\ pointee is sealed RAW, as a `create`d cell's is.
: DOES-DIN ( n -- n )
   FRESH dup DOES-CELL !  dup TVK-RAW!  dup RAW-CELL! MK-VAR MK-PTR swap MK-PUSH ;

\ trust-raw publishes a created word's quantifiers RAW, all but its scopes and
\ regions, so the clause may narrow any of those to RAW.
: DOES-RAW-DECLARE ( -- )
   0 BEGIN dup NP-ORIG-N @ < WHILE
      dup cells NP-ORIG @ + @ MK-VAR T-RES
      dup ISVAR IF PAY TVK-RAW? IF TVK-RAW over cells NP-ORIG-KIND @ + ! THEN
      ELSE drop THEN
      1 +
   REPEAT drop ;

\ Capture both rows' physical widths before checking binds either row tail;
\ they are read after the scan, so they are taken by value.
SCRATCH{
variable CD-DIN-CELLS
variable CD-DOUT-CELLS
}SCRATCH

: CHECK-DOES-EFFECT! ( n n -- ) {: din:n dout:n :}
   din ROW-CELLS CD-DIN-CELLS !
   dout ROW-CELLS CD-DOUT-CELLS ! ;

: CHECK-DOES-DIN-CELLS ( -- n ) CD-DIN-CELLS @ ;
: CHECK-DOES-DOUT-CELLS ( -- n ) CD-DOUT-CELLS @ ;

: RAW-SIG! ( n n n n -- )
   PD-BASE @ SGDBASE !
   SGROUT !  SGRIN !  SGOUT !  SGIN !   \ no `|` anywhere: both return rows are 0
   SG-WRITTEN!
   SGHASR @ IF SGRIN @ ELSE RBROW @ THEN SGRBASE !   \ no `|`: the implicit base is the sealed tail
   ;

\ Certifies `cast:` and `linear:` for both front ends, the engine's reader
\ keyword and verify-source's pre-pass.
package CHECKER-IDENTITY
\ Rejects the type token the signature parse named under E-CAST-FAM: why wa wu
\ says what is wrong.
: FAM-RAISE ( str -- ) {: ws:str :}
   SGBAD-A @ SGBAD-U @ >str {: ts:str :}
   ts CAST-ERROR:TOKEN!
   ws E-CAST-FAM CAST-ERROR:OPEN
   REJECTION:HELP  ts ts STR:DATA 0 >str SGBAD-FIX
   EXIT-STATUS:REJECTED REJECTION:STOP ;
\ A row that did not parse is rejected before a gate walks it; family tails read
\ the engine's open namespace.
: PARSE ( str str -- ) {: ns:str ss:str :}
   NEW
   SGBAD-CLEAR
   RES-TRUE SIG-CAST!
   [: ss PARSE-SIG-RAW ;] [: RES-FALSE SIG-CAST! ;] finally RAW-SIG!
   SGBAD-UNKNOWN? IF s" the signature names an unknown type" FAM-RAISE THEN
   SGBAD-ARITY? IF
      s" the signature gives the wrong number of arguments to the type family"
      FAM-RAISE
   THEN
   SGBAD @ SGBAD-UNSUPPLIED? 0= and IF
      ss ns CAST-ERROR:REJECT-SIGNATURE
   THEN ;

\ An unsupplied output variable, a view pack's shape CAST sends elsewhere, is a
\ bad row here.
: ROWS ( str str -- ) {: ns:str ss:str :}
   SGBAD-UNSUPPLIED? IF ss ns CAST-ERROR:REJECT-SIGNATURE THEN
   SGHASR @ 0 <> IF
      s" the signature declares a return-stack effect"
      s" a return-stack effect"
      s" write the signature with no `|` clause"
      E-CAST-ARITY CAST-ERROR:RAISE-LABEL
   THEN
   SGIN @ CAST-ROW-1? 0= IF
      s" the input is not one term over the stack below"
      s" input not one term"
      s" take exactly one term as the input, as `( n -- u8 )`, with one declaration per term"
      E-CAST-ARITY CAST-ERROR:RAISE-LABEL
   THEN
   SGOUT @ CAST-ROW-1? 0= IF
      s" the output is not one term over the stack below"
      s" output not one term"
      s" give exactly one term as the output, as `( n -- u8 )`, with one declaration per term"
      E-CAST-ARITY CAST-ERROR:RAISE-LABEL
   THEN
   SGIN @ CAST-ROW-UNDER  SGOUT @ CAST-ROW-UNDER <> IF
      s" the input and output rows end in different tails"
      s" different tails"
      s" end both sides in the same tail, as `( R n -- R u8 )`, or name no tail"
      E-CAST-ARITY CAST-ERROR:RAISE-LABEL
   THEN
   SGIN @ CAST-ROW-WIDTH  SGOUT @ CAST-ROW-WIDTH <> IF
      SGIN @ SGOUT @ CAST-ERROR:WIDTH-RAISE
   THEN
   SIG-UNRES @ IF E-CHECKER-IDENTITY-UNRESOLVED throw THEN ;

\ A variable STORED-DERIVE left stored binds no view and no linear value, so a
\ cast through it hands out neither: every binding of it is checked.
: STORED-RAISE ( -- )
   0 BEGIN dup 26 < WHILE
      dup NMAP@
      dup 0 >= IF
         dup TVK@ TVK-STORED = IF dup NSCOPE-RAISE MD-STORED-LINEAR over NLINEAR-RAISE THEN
      THEN drop
      1 +
   REPEAT drop ;

public
\ Reject first, register second: a rejection throws before the engine counts the
\ record, so it leaves no name.
: CAST ( str str -- ) {: ns:str ss:str :}
   ns ss PARSE
   CAST-SCOPED? IF
      VIEW-CAST-CERTIFY
      ns CHECKER-QUALIFIED? IF
         s" a qualified name publishes past the private section"
         s" write the cast's name with no `PKG:` qualifier"
         E-CAST-SCOPE CAST-ERROR:RAISE
      THEN
      SIG-UNRES @ IF E-CHECKER-IDENTITY-UNRESOLVED throw THEN
      ss ns CHECKER-USIG-CERT-ROWS
   ELSE
      ns ss ROWS
      STORED-DERIVE STORED-RAISE
      CAST-WALKS {: mint:bool :}
      mint ns CHECKER-QUALIFIED? and IF
         s" a qualified name publishes past the private section"
         s" write the cast's name with no `PKG:` qualifier"
         E-CAST-MINT CAST-ERROR:RAISE
      THEN
      ss ns CHECKER-USIG-CERT-ROWS
   THEN
   CHECKER-REC-SYM @ CAST-PASS
   CHECKER-REC-SYM @ CK-CLOSE! ;

: LINEAR ( str str -- ) {: ns:str ss:str :}
   ns ss PARSE
   ns ss ROWS
   LINEAR-CERTIFY
   ns CHECKER-QUALIFIED? IF
      s" a qualified name publishes past the private section"
      s" write the declaration's name with no `PKG:` qualifier"
      E-LINEAR-SCOPE CAST-ERROR:RAISE
   THEN
   ss ns CHECKER-USIG-CERT-ADD
   CHECKER-REC-SYM @ CAST-PASS
   CHECKER-REC-SYM @ CK-CLOSE! ;
;package
: CHECKER-DEFCAST ( str str -- )
   s" cast:" [: CHECKER-IDENTITY:CAST ;] CAST-ERROR:DECLARE ;
: CHECKER-LINEAR ( str str -- )
   s" linear:" [: CHECKER-IDENTITY:LINEAR ;] CAST-ERROR:DECLARE ;
;package
package CHECKER-REG
EXPORT CHECK:CHECKER-DEFCAST
EXPORT CHECK:CHECKER-LINEAR
' CHECKER-DEFCAST DECLARATIONS CAST-OFF + xt!
' CHECKER-LINEAR DECLARATIONS LINEAR-OFF + xt!
;package
package CHECK

\ The record takes the seal the run gives a made word; a certified clause left
\ each declared variable unbound.
: DOES-RAW-SEAL ( -- )
   NP-ORIG-N @ 0 ?do
      i cells NP-ORIG @ + @ MK-VAR T-RES PAY TVK-RAW TVK-RAISE-TO
   loop
   SGWIN @ RAW-CELL-ROW  SGWOUT @ RAW-CELL-ROW ;

\ The clause's declared rows as its walk left them, recorded under symbol 0,
\ which keeps the record out of every lookup.
: CREATED-RECORD ( -- n )
   WRITE-WINDOW-CK                       \ before the record symbol moves
   OWNQ-RESTORE  DOES-RAW-SEAL
   CHECKER-REC-SYM @ {: was:n :}
   0 CHECKER-REC-SYM !
   [: SGWIN @ SGWOUT @ SGWRIN @ SGWROUT @ SGHASR @ SAVE-NONE E-BUILD-AS ;] SG-ROWS-PUBLISHED
   was CHECKER-REC-SYM ! ;

\ A certified clause's created effect, its record's offset+1, else 0, the walk's
\ facts as its made facts. A candidate scope's records are truncated: it gives none.
: CREATED-EFFECT ( -- n )
   DVERD @ VERDICT-CHECKED <> IF 0 EXIT THEN
   CHK-CAND @ 0 <> IF 0 EXIT THEN
   CREATED-RECORD 1 + {: made:n :}
   made 1 -  CTLNEW @ CTLDNEW @ CTLRNEW @ XFER-PACK  CTLZNEW @  CTLPNEW @  REC-MADE!
   made ;

\ Starts the walk of definer NS's DOES> body BS; false leaves it to the run. A
\ created word declared `( in -- out )` needs a body typing as `( in ^a -- out )`,
\ since the CREATE stub pushes the data-field address before it.
: CLAUSE-START ( str str str -- bool )
   {: bs:str ss:str ns:str :}
   bs CHECK-RESET
   -1 CLAUSE-WALK !
   0 TOK0 !
   ss STR:DATA SGA !  ss STR:LEN SGU !
   ss PARSE-SIG-RAW
   2over 2over ROWS-SCHEME?  SGBAD @ 0= and IF ss ns USIG-SCHEME-REJECT THEN
   SIG-INPUT-FRESH
   SGBAD-FAIL!
   SIG-UNRES @ SGBAD @ 0= and IF
      2drop 2drop
      SIG-UNRES-A @ TBASE@ - FAILB !
      FAILB @ SIG-UNRES-U @ + FAILE !
      \ The definer is bound; each word it makes marks its own name.
      RES-FALSE EXIT
   THEN
   RAW-SIG!  SG-SPLIT
   SG-ROWS-COLLECT
   NP-COLLECT
   SGIN @ DOES-DIN dup BROW !
   SGOUT @ CHECK-DOES-EFFECT!
   \ The rows, measured as the signature's whatever the runtime row below measures, stay
   \ on for a rejected or uncheckable clause's packet; a clause's RECURSE reads no record.
   RES-FALSE SIG-EFF-CACHE!
   \ The runtime row holds the signature's and the data-field address, so its
   \ counts replace any the signature set and name the unfit clause.
   SGBAD @ 0= IF BROW @ SGOUT @ SGRIN @ SGROUT @ ROWS-FIT? drop THEN
   BROW @ DCUR !
   SGHASR @ IF SGRIN @ dup RBROW ! RCUR ! THEN
   SIG-BODY-FRESH
   \ Only the declared inputs are seeded: the address above them is in no fact.
   DCUR @ R-RES dup P>REST ROW-SEED P-COPY DCUR !
   RES-TRUE ;

: CHECK-DOES-RUN {: bs:str ss:str ns:str :}
   bs ss ns CLAUSE-START 0= IF
      SIG-LOST 0 <> IF TYPE-UNKNOWN VERDICT-REJECTED ELSE VERDICT-DEFERRED THEN EXIT
   THEN
   s" ;" CHECK-SCAN
   SIG-LOST 0 <> IF TYPE-UNKNOWN THEN
   TORDER-SCAN-UNKNOWN @ IF WRAP-CLEAR SIG-EFF-DROP 2 EXIT THEN
   \ A clause that walked no token reads nothing through the address: under a
   \ TRUSTED: definer, its signature alone types the cell; elsewhere it stays raw.
   TOKIX @ 0=  BWIN-UNJUDGED @ 0 <>  and IF TVK-ANY DOES-CELL @ TVK! THEN
   \ The end-of-body checks after the exits' join pin no token of their own: their
   \ packet names the token walked last. A clause that walked none names its `;` instead.
   FAILSET @ 0= FAILTU @ 0= and IF s" ;" CLOSER-PIN! THEN
   0 LAYOUT-XPORT !                  \ boundary unification is never in transport mode
   s" ;" CHECK-FOLD-EXITS
   CONM @ 0 <> IF MD-CON-TRUNC MDIAG! THEN     \ latch truncation BEFORE the boundary
   FIELD-LOAN-PENDING @ IF MD-FIELD-NAME MDIAG! SCOPE-FIELD-REJECT THEN
   CHECKER-MATCH-MODE @ 0 <>  MF-DEPTH @ 0 <>  or IF MD-TRUNC MDIAG! THEN
   CHECK-NO-BORROW
   PATH-MAY? {: may:bool :}
   s" ;" MAY-END
   CHECK-RETURNS? OK @ and IF PASS-FACT ELSE 0 THEN CTLPNEW !
   END-COERCES? {: coerces:bool :}
   CHECK-RETURNS? coerces and IF
      CHECK-FRESH-OUTPUT
      OK @ IF SGOUT @ DCUR ! THEN
   ELSE FRESH-CLAIM THEN
   DEF-LSC-CK
   CF-OPEN? IF MD-CF-OPEN CF-FAIL THEN
   CHECK-RBALANCE
   SGHASR? CHECK-RETURNS? and coerces and IF SGROUT @ RSUNI-COERCE THEN
   CK-ENTRY-U @ 0 <>  INHSET @ CTL-ENTRY and 0 <>  and IF MD-DOES-ENTRY CF-FAIL THEN
   LIN-TAINT-RAISE
   OK @ IF DOES-RAW-DECLARE NP-CHECK THEN
   OK @ IF TFC-PADS-SETTLE THEN
   LIN-TAINT-SCAN
   UNFIT-UNCHECKABLE
   CHECK-VERDICT dup DVERD !
   dup VERDICT-CHECKED =  over VERDICT-DEFERRED =  or IF SIG-EFF-DROP THEN
   dup 0= IF RIGID-DIAG-CLASSIFY THEN
   dup -1 = IF CALL-FINALIZE WF-NOTE-SCAN LOC-CLASS-SCAN  may RES-TRUE WALK-FACTS THEN
   \ A clause body is walked like any other but is nobody's definition body, and
   \ the next record after it is the CREATED word's, so what this walk armed
   \ dies here, before the tape's observer, which may reject the clause.
   WRAP-CLEAR
   ARMED @ IF bs DVERD @ DONE THEN ;

\ Runs Q, a load's walk of a clause, whose uses are published however it ends.
: CLAUSE-USES ( R [ R -- S ] -- S ) {: q :}
   ON-USE @ 0= IF q execute EXIT THEN
   PU-N @ {: pu0:n :}
   q [: pu0 NAV-PUBLISH ;] finally ;

\ The clause's verdict and created effect, which its caller gives the definer.
: CHECK-DOES! ( str str str -- n n )
   [: CHECK-DOES-RUN ;] CLAUSE-USES
   CREATED-EFFECT ;

\ A CLAUSE IS CHECKED IN ITS PARENT'S REGIME: unjudged bindings and no call
\ authority, as tier 0 checks it. With authority, a clause would be rejected a
\ call its parent's body may make (E-CAP-TRUSTED on a colon word defined with
\ checking off).
: CLAUSE-UNJUDGED ( str str str -- n n ) {: bs:str ss:str ns:str :}
   -1 BWIN-UNJUDGED !
   0 [: drop bs ss ns CHECK-DOES-RUN ;]
   SCAN
   0 BWIN-UNJUDGED ! ;

: CHECK-DOES-UNJUDGED! ( str str str -- n n )
   [: CLAUSE-UNJUDGED ;] CLAUSE-USES {: v:n rc:n :}
   rc 0 <> IF rc throw THEN
   v  CREATED-EFFECT ;

\ The pre-verifier's entry also reports what it rejects, since CHECK-DOES-RUN
\ renders nothing. An uncheckable clause is rendered here too: the pre-pass
\ renders nothing of its own for a clause.
: DOES-NAME! ( str -- ) {: ns:str :}
   ns STR:DATA DOES-NA !  ns STR:LEN DOES-NU !
   ns TOKFOLD drop
   TKF ns STR:LEN >str CLAUSE-NAME
   dup STR:LEN NMU !  STR:DATA NMA ! ;

: DOES-REPORT ( n str -- n ) {: v:n ns:str :}
   v -1 = v 2 = or IF v EXIT THEN
   ns DOES-NAME!
   v DVERD !
   REJECTION:QUIET@ 0=  UNKNOWN-USED @ 0=  and IF DIAG-PRINT THEN
   SIG-EFF-DROP
   v ;

\ A clause is inside its definer's definition, so a rejection that leaves the
\ clause's walk by a throw is, in a multi-error load, a rejected clause like one
\ its verdict rejects: its record, written where the rejection was found, is
\ its diagnostic.
PTR-VARIABLE SRC-DOES-BA   variable SRC-DOES-BU
PTR-VARIABLE SRC-DOES-SA   variable SRC-DOES-SU   variable SRC-DOES-VERDICT
variable SRC-DOES-MADE

: SRC-DOES-BODY ( str -- ) {: ns:str :}
   SRC-DOES-BA @ SRC-DOES-BU @ >str  SRC-DOES-SA @ SRC-DOES-SU @ >str  ns
   CHECK-DOES-RUN
   SRC-DOES-VERDICT !
   CREATED-EFFECT SRC-DOES-MADE ! ;

\ Drops a thrown clause's effect and, when the load resumes past its rejection,
\ clears what the walk left; its catcher throws any other code on.
: SRC-DOES-THREW ( n -- ) {: rc:n :}
   SIG-EFF-DROP
   rc DEF-RESUMES? IF DEF-RESUMED WRAP-CLEAR THEN ;

\ The clause's verdict and its created effect, offset+1 or 0, which the
\ pre-pass gives the words its definer makes.
: CHECKER-SOURCE-DOES! ( str str str -- n n )
   {: bs:str ss:str ns:str :}
   WRITE-WINDOW-CK
   0 SRC-DOES-MADE !
   bs STR:DATA SRC-DOES-BA !  bs STR:LEN SRC-DOES-BU !  ss STR:DATA SRC-DOES-SA !  ss STR:LEN SRC-DOES-SU !
   TORDER-ACTIVE @ TORDER-SCAN-UNKNOWN @ {: oldactive:n oldunknown:n :}
   1 TORDER-DEPTH +!
   TORDER-CHECKING TORDER-ACTIVE !  0 TORDER-SCAN-UNKNOWN !
   PU-N @ {: pu0:n :}
   CUR-TAKE {: took:bool :}
   [: ns SRC-DOES-BODY ;] catch {: rc:n :}
   -1 TORDER-DEPTH +!
   oldactive TORDER-ACTIVE !  oldunknown TORDER-SCAN-UNKNOWN !
   rc 0 <> IF rc SRC-DOES-THREW THEN
   [: pu0 took PUBLISH-EXIT ;] catch {: prc:n :}
   rc 0 <> rc DEF-RESUMES? 0= and IF rc throw THEN
   prc 0 <> IF prc throw THEN
   rc 0 <> IF 0 0 EXIT THEN
   SRC-DOES-VERDICT @ {: v:n :}
   v VERDICT-CHECKED =  v VERDICT-DEFERRED =  or IF ns CHECKER-SOURCE-CLAUSE THEN
   v ns DOES-REPORT  SRC-DOES-MADE @ ;

: TOP-ROW? ( n str -- bool )
   {: sym:n s:str :}
   sym CHECKER-FIND-USIG-SYM IF RES-TRUE EXIT THEN
   sym PRIM-FIRST-IDX 0 <> IF RES-TRUE EXIT THEN
   sym  s CHECKER-QUALIFIED?  TOK-IDENTITY 0 <> ;

\ Ends a top-level token's record, which a caller collecting many keeps.
: TOP-END ( -- n )
   MULTI-ERR? IF REJECTION:KEEP 0 EXIT THEN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ A top-level token no scope defines, run when runs is set, else ticked; or one
\ with a malformed qualifier when bad is set.
: TOP-REJECT ( str bool bool -- n )
   {: s:str runs:bool bad:bool :}
   bad IF
      s" E-BAD-QUALIFIED-TOP-LEVEL" REJECTION:OPEN
      s" the qualified name `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
      s" ` is malformed" REJECTION:EMIT-STR
      s REJECTION:AT  s" malformed qualified name" REJECTION:EMIT-STR
      REJECTION:HELP
      s" write `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
      s" ` with one `:` between the package and the word, as `PKG:WORD`" REJECTION:EMIT-STR
   ELSE
      s BODY-KEYWORD? IF
         runs IF s BODY-ONLY-RECORD ELSE s KEYWORD-RECORD THEN
      ELSE s s" " UNDEFINED-RECORD THEN
   THEN
   TOP-END ;

\ Rejects the top-level token a u for WHY, WALK's code, as the load does: it
\ judges the require of a shadowed global before the shadow.
: WALK-REJECT ( str n -- ) {: s:str why:n :}
   0 s BIND-REC @ USE-CHECK  s why RAISE ;

\ What the load does with a top-level token it runs, or ticks when RUNS is
\ false. The answer is -1 when it resolves, or 2 when it resolves to a word that
\ may read the source after it; 3 when it resolves nowhere but a rendering
\ statement in scope may define it, the run's to judge; and 0 when the load
\ rejects it. A tick needs no row, but one of a primitive whose entries are other
\ packages' private ones is rejected as its call is.
: TOP-ANSWER ( str bool -- n )
   {: s:str runs:bool :}
   runs  s s NUM-CLASS LITERAL-RANGE?  and IF s REJECTION:LITERAL-RANGE  TOP-END EXIT THEN
   s WALK drop {: sym:n why:n :}
   why 0 <> IF s why WALK-REJECT THEN
   sym HIDDEN-REC? {: hidden:bool :}
   CHECKER-QBAD-TOK @ 0= IF
      s sym TOP-BOUND-SYM {: s2:n rec:nullable<n> ok:bool :}
      ok IF
         s2 TOP-CONTROL {: flags:n deferred:bool :}
         runs 0=  hidden 0=  and  s2 s TOP-ROW?  or IF
            s2 s NAV-USE-NOW  s2 s rec USE-CHECK
            flags deferred runs TOP-RUNS EXIT
         THEN
      THEN
      \ A statement that runs or ticks a word the check did not see may define
      \ anything, a nominal type among them.
      s UNSEEN-COVERS? IF CHECKER-UNSEEN-MARK CHECKER-TYPES-MARK 3 EXIT THEN
   THEN
   s runs  CHECKER-QBAD-TOK @ 0 <>  TOP-REJECT ;

: CHECKER-VERIFY-TOP ( str bool -- n )
   {: s:str runs:bool :}
   WRITE-WINDOW-CK
   [: s runs TOP-ANSWER ;] catch {: v rc:n :}
   rc 0= IF v EXIT THEN
   rc DEF-RESUMES? 0= IF rc throw THEN  DEF-RESUMED  0 ;

\ The require check of a top-level definer token whose arm the source
\ pre-pass reads itself, so TOP-ANSWER never judges it.
: REQUIRED-TOP ( str -- )
   {: s:str :}
   s WALK drop {: sym:n why:n :}
   CHECKER-QBAD-TOK @ 0 <> IF EXIT THEN
   why 0 <> IF s why WALK-REJECT THEN
   s sym TOP-BOUND-SYM {: s2:n rec:nullable<n> ok:bool :}
   ok IF s2 s rec USE-CHECK THEN ;

: CHECKER-VERIFY-REQUIRED ( str -- )
   {: s:str :}
   WRITE-WINDOW-CK
   [: s REQUIRED-TOP ;] catch {: rc:n :}
   rc 0= IF EXIT THEN
   rc DEF-RESUMES? 0= IF rc throw THEN  DEF-RESUMED ;

\ The pre-verifier's CHECK-UNJUDGED! of a TRUSTED: head `NAME ( in -- out ) body`,
\ in a candidate scope: NAME is declared only after its clause is judged.
: CHECKER-TRUSTED-HEAD! ( str -- n )
   {: s:str :}
   WRITE-WINDOW-CK
   -1 BWIN-UNJUDGED !
   0 [: drop s CHECK-CANDIDATE-TEXT! ;] SCAN {: v rc:n :}
   0 BWIN-UNJUDGED !
   SIG-EFF-DROP  SIG-UNRES-CLEAR
   rc 0 <> IF
      rc DEF-RESUMES? 0= IF rc throw THEN
      DEF-RESUMED  0 EXIT
   THEN
   v ;

\ The verdict on a TRUSTED: definer's clause, its rejection reported; no use
\ in it is published.
: CHECKER-TRUSTED-DOES! ( str str str -- n )
   {: bs:str ss:str ns:str :}
   WRITE-WINDOW-CK
   [: 0 VSIG !  bs ss ns CLAUSE-UNJUDGED ;]
   CELLS-KEPT {: v:n rc:n :}
   SIG-UNRES-CLEAR
   rc 0 <> IF
      rc SRC-DOES-THREW
      rc DEF-RESUMES? IF 0 EXIT THEN
      rc throw
   THEN
   v ns DOES-REPORT ;

\ The definer sym's record, this compile's own, takes creates, its clause's created
\ effect or 0; a recovery record holds no grant.
: CHECKER-NATIVE-DOES-PUBLISH ( n n -- ) {: sym:n creates:n :}
   creates 0= IF EXIT THEN
   sym CHECKER-FIND-USIG-SYM 0= IF EXIT THEN
   sym EFFECT-EXTERNAL-SYM?  sym RECOVERY-LIVE 0 <>  or 0= IF EXIT THEN
   creates sym NORET-CREATES@ = IF EXIT THEN
   sym sym CTL-FLAGS-SYM MADE-FACTS sym CTL-MASKS-SYM creates sym NORET-NONZERO@
   NORET-ADD-CREATES
   sym VIS-SYM-REC sym RECORD-CONTROL-AT! ;

2 constant GENR-BADSIG                    \ the effect does not parse or no record
                                          \ holds it (SGBAD-UNFIT!); SGBAD says why

\ Ends a declaration's rejection: counted under the multi-error flag, else thrown.
: DECL-END ( -- )
   MULTI-ERR? IF REJECTION:KEEP EXIT THEN
   EXIT-STATUS:REJECTED REJECTION:STOP ;

: GENR-MESSAGE ( str n -- ) {: ns:str kind:n :}
   s" the `generates:` declaration names " REJECTION:EMIT-STR  ns CODE-SPAN
   kind GENR-UNRESOLVED = IF
      s" , which is not defined here" REJECTION:EMIT-STR EXIT
   THEN
   kind GENR-CREATES = IF
      s" , which already states what it makes" REJECTION:EMIT-STR EXIT
   THEN
   kind GENR-READS-NONE = IF
      s" , which is deferred or reads no name with `parse-name` or `create`" REJECTION:EMIT-STR EXIT
   THEN
   s"  with an effect that cannot be recorded" REJECTION:EMIT-STR ;

: GENR-LABEL$ ( n -- str ) {: kind:n :}
   kind GENR-UNRESOLVED = IF s" not defined here" EXIT THEN
   kind GENR-CREATES = IF s" already states what it makes" EXIT THEN
   s" deferred, or reads no name" ;

: GENR-HELP ( str n -- ) {: ns:str kind:n :}
   kind GENR-UNRESOLVED = IF
      s" define " REJECTION:EMIT-STR  ns CODE-SPAN
      s"  before this declaration, or spell it as its definition does" REJECTION:EMIT-STR EXIT
   THEN
   kind GENR-CREATES = IF
      s" delete this declaration: the `does>` clause of " REJECTION:EMIT-STR  ns CODE-SPAN
      s" , an earlier `generates:` declaration or the definer it wraps states what it makes"
      REJECTION:EMIT-STR EXIT
   THEN
   s" make " REJECTION:EMIT-STR  ns CODE-SPAN
   s"  read its name with `parse-name` or `create`, called directly or through words it"
   REJECTION:EMIT-STR
   s"  calls by name, not through a `defer` or an executed xt; or delete this declaration"
   REJECTION:EMIT-STR ;

\ A bad effect is placed and labelled as a bad stored signature is.
: GENR-SIG-PARTS ( str str -- ) {: ns:str ss:str :}
   ss ns SGBAD-TOKEN REJECTION:AT
   s" the signature does not parse here" SGBAD-LABEL$ REJECTION:EMIT-STR
   s" signature" REJECTION:NOTE  ss SIG-TRIM REJECTION:EMIT-CUT
   SGBAD-DEPTH? IF s" reason" REJECTION:NOTE  BADSIG-REASON THEN
   ss ns SGBAD-HELP ;

\ D's name NA NU and the effect SA SU the declaration states.
: GENERATES-REJECT ( str str n -- )
   {: ns:str ss:str kind:n :}
   kind GENR-BADSIG =  SGBAD-AMBIG?  and
   IF s" E-USING-AMBIGUOUS" ELSE s" E-GENERATES-DECL" THEN
   REJECTION:OPEN  ns kind GENR-MESSAGE
   kind GENR-BADSIG = IF
      ns ss GENR-SIG-PARTS
   ELSE
      ns REJECTION:AT  kind GENR-LABEL$ REJECTION:EMIT-STR
      REJECTION:HELP  ns kind GENR-HELP
   THEN
   DECL-END ;

\ `already`: what the caller knows of D beyond the checker. D's symbol and the created
\ record's offset+1, 0 for a rejected declaration; an opaque D's declaration stands unjudged.
: CHECKER-GENERATES ( str str bool -- n n )
   {: ns:str ss:str already:bool :}
   ns CHECKER-FIND-ACTIVE-SYM
   {: sym:n :}
   sym 0= IF ns ss GENR-UNRESOLVED GENERATES-REJECT sym 0 EXIT THEN
   sym ns NAV-USE-NOW
   already sym NORET-CREATES@ 0 <> or IF ns ss GENR-CREATES GENERATES-REJECT sym 0 EXIT THEN
   sym TOP-CONTROL {: flags:n deferred:bool :}
   flags CTL-OPAQUE and 0= IF
      flags CTL-READS and 0= deferred or IF ns ss GENR-READS-NONE GENERATES-REJECT sym 0 EXIT THEN
   THEN
   \ No check verifies the made words' effect, so it may bring no callback binder.
   WRITE-WINDOW-CK  NEW  SGBAD-CLEAR
   ss PARSE-SIG-RAW ROWS-SCHEME?  SGBAD @ 0= and IF ss ns USIG-SCHEME-REJECT THEN
   ss RES-TRUE CREATED-RECORD-BUILD
   {: rec:n :}
   rec 0= IF ns ss GENR-BADSIG GENERATES-REJECT sym 0 EXIT THEN
   flags MADE-FACTS flags <> IF
      sym  flags MADE-FACTS  sym CTL-MASKS-SYM  NORET-ADD-SYM
   THEN
   sym rec ;

\ A signature is read as a definition head reads one. PARSE-SIG-RAW splits the
\ effect at spaces only, so a line feed inside it fuses the tokens around it.
: CHECKER-SIG-SPAN ( str -- n n )
   {: s:str :}
   0 BEGIN dup s STR:LEN < IF s STR:DATA over + c@ 33 < ELSE RES-FALSE THEN WHILE 1 + REPEAT
   {: open:n :}
   open s STR:LEN = IF s STR:LEN 0 EXIT THEN
   s STR:DATA open + c@ 40 <> IF s STR:LEN 0 EXIT THEN
   open BEGIN dup s STR:LEN < IF s STR:DATA over + c@ 41 <> ELSE RES-FALSE THEN WHILE 1 + REPEAT
   {: close:n :}
   close s STR:LEN = IF open 0 EXIT THEN
   open close 1 + ;

\ The first token on the line A U starts, empty when none is left on it.
: GENR-NEXT-TOKEN ( str -- str ) {: s:str :}
   0 BEGIN
      dup s STR:LEN < IF s STR:DATA over + c@ dup 33 <  swap 10 <>  and ELSE RES-FALSE THEN
   WHILE 1 + REPEAT
   {: start:n :}
   start BEGIN dup s STR:LEN < IF s STR:DATA over + c@ 32 > ELSE RES-FALSE THEN WHILE 1 + REPEAT
   {: end:n :}
   s STR:DATA start +  end start - >str ;

: GENR-SHAPE-OPEN ( str -- ) {: ns:str :}
   s" E-GENERATES-DECL" REJECTION:OPEN
   s" the `generates:` declaration for " REJECTION:EMIT-STR  ns CODE-SPAN ;

\ Ends a malformed declaration's help with an example declaration for D's name NA NU, and
\ throws.
: GENR-SHAPE-STOP ( str -- ) {: ns:str :}
   s" , as `generates: " REJECTION:EMIT-STR  ns REJECTION:EMIT-STR
   s"  ( n -- )`" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ D's name NA NU, followed by the input A U, which opens with no `(`.
: GENR-NO-EFFECT ( str str -- ) {: ns:str s:str :}
   ns GENR-SHAPE-OPEN  s"  states no effect" REJECTION:EMIT-STR
   s GENR-NEXT-TOKEN {: ts:str :}
   ts STR:LEN 0= IF
      ns REJECTION:AT  s" no effect follows" REJECTION:EMIT-STR
   ELSE
      ts REJECTION:AT  s" an effect opens with `(`" REJECTION:EMIT-STR
   THEN
   REJECTION:HELP
   s" write the effect of the words " REJECTION:EMIT-STR  ns CODE-SPAN
   s"  creates after its name" REJECTION:EMIT-STR  ns GENR-SHAPE-STOP ;

\ D's name NA NU, and the `(` at OPEN that no `)` closes.
: GENR-UNCLOSED ( str ^u8 -- ) {: ns:str open:^ :}
   ns GENR-SHAPE-OPEN  s"  has no closing `)`" REJECTION:EMIT-STR
   open 1 >str REJECTION:AT  s" not closed" REJECTION:EMIT-STR
   REJECTION:HELP  s" end the effect with `)`" REJECTION:EMIT-STR
   ns GENR-SHAPE-STOP ;

\ The keyword KA KU, with no name after it.
: GENR-NO-NAME ( str -- ) {: ks:str :}
   s" E-GENERATES-DECL" REJECTION:OPEN
   ks CODE-SPAN  s"  has no definer name after it" REJECTION:EMIT-STR
   ks REJECTION:AT  s" no name follows" REJECTION:EMIT-STR
   REJECTION:HELP
   s" write the definer's name and the effect of the words it creates after "
   REJECTION:EMIT-STR  ks CODE-SPAN  s" D" GENR-SHAPE-STOP ;

EXPORT SRCLOC:CURSOR
EXPORT SRCLOC:INPUT-END

\ In a check, whether the definer s was rejected, so its declaration marks nothing.
: TARGET-REJECTED? ( str -- bool ) {: s:str :}
   s TOP-BINDING-REC {: sym:n eff1:n ctl:n rec:nullable<n> :}
   s rec REJECTED-AHEAD? ;

\ In a check, records that a rejected declaration would have said what word s reads, when no
\ other says it.
: LOST-READS ( str -- ) {: s:str :}
   s TOP-BINDING 2drop {: sym:n :}
   sym PDECL-FIND {: cnt:n ends:str kept:bool :}
   sym 0=  kept or 0= IF sym READS-LOST 0 PDECL-ADD THEN ;

\ The effect after D's name NA NU, read as a definition head reads a signature.
: GENR-SIG-READ ( str -- str )
   {: ns:str :}
   ns STR:DATA ns STR:LEN + {: at:^ :}
   INPUT-END @ at - {: left:n :}
   at left >str CHECKER-SIG-SPAN
   {: open:n close:n :}
   open left = IF ns at left >str GENR-NO-EFFECT THEN
   close 0= IF ns at open + GENR-UNCLOSED THEN
   at close + CURSOR !
   at open + 1 +  close open - 2 - >str ;

global
\ generates: D ( effect ) at top level, after D's definition: a declared
\ boundary, not a checked body: its declaration id bars it from checked bodies.
\ The keyword is the last token the engine read when the word starts (TKA-CELL).
TRUSTED: generates: ( -- )
   data-base TKA-CELL + @  data-base TKL-CELL + @
   {: ka:^ ku:n :}
   parse-name
   {: na:^ nu:n :}
   nu 0= IF ka ku GENR-NO-NAME THEN
   na nu GENR-SIG-READ
   {: sa:^ su:n :}
   na nu >str TARGET-REJECTED? IF EXIT THEN
   na nu sa su RES-FALSE CHECKER-GENERATES
   {: sym:n rec:n :}
   rec 0= IF EXIT THEN
   BIND-REC @ {: selected:nullable<n> :}
   sym sym CTL-FLAGS-SYM CTL-GENERATES or sym CTL-MASKS-SYM rec
   sym NORET-NONZERO@ NORET-ADD-CREATES
   selected sym RECORD-CONTROL-AT! ;
INTRINSIC-DECLARATION INTRINSIC
private
7 constant PARSES-LIST                    \ no `(`, no terminator, or no `)`
9 constant PARSES-READS-ONE               \ beyond `parses: W 1` on a word that reads at most one token

\ What is wrong with a `parses:`, `parses-through:` or `names:` declaration's target.
: DECL-WHY$ ( n -- str ) {: kind:n :}
   kind PARSES-UNDEFINED = IF s" , which is not defined here" EXIT THEN
   kind PARSES-QUALIFIED = IF s" , a malformed qualified name" EXIT THEN
   kind PARSES-SHADOW = IF s" , which a used package's public word shadows" EXIT THEN
   kind PARSES-AMBIGUOUS = IF s" , which more than one used package makes public" EXIT THEN
   kind PARSES-READS-NONE = IF s" , which reads no source after it" EXIT THEN
   kind PARSES-READS-ONE = IF s" , which reads at most one token after it" EXIT THEN
   kind NAMES-NO-STRING = IF s" , which takes no string" EXIT THEN
   kind PARSES-COUNT = IF s"  with a missing or out-of-range count" EXIT THEN
   s"  with a malformed list of terminators" ;

: DECL-LABEL$ ( n -- str ) {: kind:n :}
   kind PARSES-NO-TARGET = IF s" no word follows" EXIT THEN
   kind PARSES-UNDEFINED = IF s" not defined here" EXIT THEN
   kind PARSES-QUALIFIED = IF s" malformed qualified name" EXIT THEN
   kind PARSES-SHADOW = IF s" shadowed by a used public word" EXIT THEN
   kind PARSES-AMBIGUOUS = IF s" ambiguous here" EXIT THEN
   kind PARSES-READS-NONE = IF s" reads no source" EXIT THEN
   kind PARSES-READS-ONE = IF s" reads at most one token" EXIT THEN
   kind NAMES-NO-STRING = IF s" takes no string" EXIT THEN
   kind PARSES-COUNT = IF s" no count in range follows" EXIT THEN
   s" its list of terminators is malformed" ;

\ The message, place and label of a rejected declaration, keyword KA KU as the source
\ spells it and target TA TU, empty when none follows; the help follows.
: DECL-PARTS ( str str n -- ) {: ks:str ts:str kind:n :}
   s" the " REJECTION:EMIT-STR  ks CODE-SPAN
   kind PARSES-NO-TARGET = IF
      s"  declaration names no word" REJECTION:EMIT-STR  ks REJECTION:AT
   ELSE
      s"  declaration names " REJECTION:EMIT-STR  ts CODE-SPAN
      kind DECL-WHY$ REJECTION:EMIT-STR  ts REJECTION:AT
   THEN
   kind DECL-LABEL$ REJECTION:EMIT-STR
   REJECTION:HELP ;

\ The help for a target TA TU no word here answers.
: DECL-HELP ( str n -- ) {: ts:str kind:n :}
   kind PARSES-QUALIFIED = IF
      s" write one colon between a package and its public word, as `PKG:WORD`"
      REJECTION:EMIT-STR EXIT
   THEN
   kind PARSES-SHADOW = IF
      s" rename the used package's public " REJECTION:EMIT-STR  ts CODE-SPAN
      s" , which hides the global word of that name" REJECTION:EMIT-STR EXIT
   THEN
   kind PARSES-AMBIGUOUS = IF
      s" write the package's name before the word, as `PKG:" REJECTION:EMIT-STR
      ts REJECTION:EMIT-STR  96 REJECTION:EMIT1 EXIT
   THEN
   s" write the declaration after the definition of " REJECTION:EMIT-STR  ts CODE-SPAN
   s" , spelled as the definition spells it" REJECTION:EMIT-STR ;

: PARSES-FORMS ( -- )
   s" `parses: W n` or `parses-through: W n ( E1 E2 )`" REJECTION:EMIT-STR ;

: PARSES-HELP ( str n -- ) {: ts:str kind:n :}
   kind PARSES-NO-TARGET = IF
      s" name the word the declaration is for and the count of tokens it reads: "
      REJECTION:EMIT-STR  PARSES-FORMS EXIT
   THEN
   kind PARSES-COUNT = IF
      s" after " REJECTION:EMIT-STR  ts CODE-SPAN
      s"  write the count of tokens it reads, 1 or more, or 0 or more in `parses-through:`: "
      REJECTION:EMIT-STR
      PARSES-FORMS EXIT
   THEN
   kind PARSES-LIST = IF
      s" after the count list at least one terminator between a standalone `(`"
      REJECTION:EMIT-STR
      s"  and `)`: `parses-through: W n ( E1 E2 )`" REJECTION:EMIT-STR EXIT
   THEN
   kind PARSES-READS-NONE = IF
      s" delete this declaration, or name a word that reads the source after it with"
      REJECTION:EMIT-STR  s"  `parse-name` or `create`" REJECTION:EMIT-STR EXIT
   THEN
   kind PARSES-READS-ONE = IF
      s" write `parses: " REJECTION:EMIT-STR  ts REJECTION:EMIT-STR
      s"  1`, or delete this declaration" REJECTION:EMIT-STR EXIT
   THEN
   ts kind DECL-HELP ;

: TOKENS$ ( n -- str ) 1 = IF s"  token" ELSE s"  tokens" THEN ;

\ The declaration's keyword KS and target TS, a word every call of which reads N tokens.
: PARSES-REJECT-READS ( str str n -- )
   {: ks:str ts:str n:n :}
   s" E-PARSES-DECL" REJECTION:OPEN
   s" the " REJECTION:EMIT-STR  ks CODE-SPAN
   s"  declaration names " REJECTION:EMIT-STR  ts CODE-SPAN
   s" , which reads " REJECTION:EMIT-STR  n REJECTION:EMIT-U  n TOKENS$ REJECTION:EMIT-STR
   s"  after it on every call" REJECTION:EMIT-STR  ts REJECTION:AT
   s" reads " REJECTION:EMIT-STR  n REJECTION:EMIT-U  n TOKENS$ REJECTION:EMIT-STR
   REJECTION:HELP
   s" write `parses: " REJECTION:EMIT-STR  ts REJECTION:EMIT-STR  32 REJECTION:EMIT1
   n REJECTION:EMIT-U  s" `, or delete this declaration" REJECTION:EMIT-STR
   DECL-END ;

\ The declaration's keyword KA KU and target TA TU.
: PARSES-REJECT ( str str n -- )
   {: ks:str ts:str kind:n :}
   s" E-PARSES-DECL" REJECTION:OPEN  ks ts kind DECL-PARTS
   ts kind PARSES-HELP
   DECL-END ;

: DECL-UNBOUND ( str -- n )
   {: s:str :}
   s WALK drop nip {: why:n :}
   why E-USING-SHADOW-GLOBAL = IF PARSES-SHADOW EXIT THEN
   why E-USING-AMBIGUOUS = IF PARSES-AMBIGUOUS EXIT THEN
   why 0 <> IF s why RAISE -1 EXIT THEN
   CHECKER-QBAD-TOK @ IF PARSES-QUALIFIED EXIT THEN
   s UNSEEN-COVERS? IF -1 EXIT THEN
   PARSES-UNDEFINED ;

: PARSES-UNBOUND ( str str -- )
   {: ks:str s:str :}
   s DECL-UNBOUND {: kind:n :}
   kind 0 >= IF ks s kind PARSES-REJECT THEN ;

\ A declaration on a deferred or opaque word stands unjudged: what the word runs is unseen. With no
\ checker symbol to key it, a declaration that stands bounds nothing (none). A judged word whose
\ facts read without CTL-READS-MORE reads at most one token, so takes only `parses: W 1`; one
\ whose every call reads N tokens takes only `parses: W N`. Nothing is asked of a word the load rejected.
: PARSES-TARGET ( str str n bool -- n n nullable<n> )
   {: ks:str s:str cnt:n through:bool :}
   s TOP-BINDING-REC {: sym:n eff1:n ctl:n rec:nullable<n> :}
   s rec REJECTED-AHEAD? IF 0 0 NULLABLE:NONE EXIT THEN
   sym 0= IF
      ctl CHECKER-OWNER-ABI:BINDING-DEFER and 0 <> IF 0 0 NULLABLE:NONE EXIT THEN
      ctl CTL-OPAQUE and 0 <> IF 0 0 NULLABLE:NONE EXIT THEN
      ctl CTL-READS and 0 <> IF 0 0 NULLABLE:NONE EXIT THEN
      ctl 0 <> IF ks s PARSES-READS-NONE PARSES-REJECT 0 0 NULLABLE:NONE EXIT THEN
      ks s PARSES-UNBOUND 0 0 NULLABLE:NONE EXIT
   THEN
   sym s NAV-USE-NOW
   ctl CHECKER-OWNER-ABI:BINDING-DEFER CTL-OPAQUE or and 0= IF
      ctl CTL-READS and 0= IF ks s PARSES-READS-NONE PARSES-REJECT 0 0 NULLABLE:NONE EXIT THEN
      ctl CTL-READS-MORE and 0=  through cnt 1 <> or  and IF
         ks s PARSES-READS-ONE PARSES-REJECT 0 0 NULLABLE:NONE EXIT
      THEN
      sym NORET-READS@ {: reads:n :}
      reads 0 >  through cnt reads <> or  and IF
         ks s reads PARSES-REJECT-READS 0 0 NULLABLE:NONE EXIT
      THEN
   THEN
   eff1 0= IF 0 0 NULLABLE:NONE EXIT THEN
   sym eff1 rec ;

\ The checks every declaration passes, for the engine words and the source pre-verifier,
\ each of which has read the whole declaration first, so a declaration rejected under
\ the multi-error flag leaves none of its tokens to what follows. The count form reads 1 token or
\ more, the through form 0 or more. The symbol, the visible record's offset + 1, the count
\ and the selected record.
: PARSES-DECL-CHECK ( str str str bool bool -- n n n nullable<n> )
   {: ks:str ts:str cs:str bad:bool through:bool :}
   ts STR:LEN 0= IF ks ts PARSES-NO-TARGET PARSES-REJECT 0 0 0 NULLABLE:NONE EXIT THEN
   cs NUMERAL:READ drop {: v:n flt:bool ok:bool :}
   ok 0=  flt or  v through IF 0 ELSE 1 THEN <  or IF
      ks ts PARSES-COUNT PARSES-REJECT 0 0 0 NULLABLE:NONE EXIT
   THEN
   bad IF ks ts PARSES-LIST PARSES-REJECT 0 0 0 NULLABLE:NONE EXIT THEN
   ks ts v through PARSES-TARGET {: sym:n eff1:n rec:nullable<n> :}
   sym eff1 v rec ;

: CHECKER-PARSES-DECL ( str str str bool bool -- n n n )
   PARSES-DECL-CHECK drop ;

\ What a list token is to its reader: 0 a terminator, 1 the closing `)`, 2 the
\ end of the input, where no `)` came.
: PARSES-ITEM ( str -- n )
   {: s:str :}
   s STR:LEN 0= IF 2 EXIT THEN
   s s" )" STR:= IF 1 EXIT THEN
   0 ;

: PARSES-LIST-REST ( ^u8 -- ^u8 n )
   {: last:^ :}
   parse-name {: s:str :}
   s PARSES-ITEM {: kind:n :}
   kind 0 <> IF last kind EXIT THEN
   s STR:DATA s STR:LEN + RECURSE ;

\ The terminators as the input holds them, from the first one's start to the
\ last one's end, and true when the list is malformed.
: PARSES-LIST-LOAD ( -- str bool )
   parse-name s" (" STR:= 0= IF s" " RES-TRUE EXIT THEN
   parse-name {: s:str :}
   s PARSES-ITEM 0 <> IF s" " RES-TRUE EXIT THEN
   s STR:DATA s STR:LEN + PARSES-LIST-REST {: end:^ kind:n :}
   s STR:DATA  end s STR:DATA - >str  kind 2 = ;

\ Checks a declaration as CHECKER-PARSES-DECL does and keeps it by its word's symbol,
\ with the terminators L LU. The word's facts text, written before, lacks
\ the declaration: its record is held as CHECKER-NAMES-DECL's is.
: PARSES-KEEP ( str str str str bool bool -- )
   {: ks:str ts:str cs:str ls:str bad:bool through:bool :}
   ks ts cs bad through PARSES-DECL-CHECK {: sym:n eff1:n cnt:n rec:nullable<n> :}
   sym 0= IF EXIT THEN
   sym cnt ls PDECL-ADD-TEXT
   rec FOUND>INDEX sym HOLD-AMENDED ;

: NAMES-HELP ( str n -- ) {: ts:str kind:n :}
   kind PARSES-NO-TARGET = IF
      s" name a word that looks its string operand up as a name: `names: W`,"
      REJECTION:EMIT-STR  s"  after the definition of `W`" REJECTION:EMIT-STR EXIT
   THEN
   kind NAMES-NO-STRING = IF
      s" delete this declaration, or name a word whose input row ends in the string"
      REJECTION:EMIT-STR  s"  `str` it looks up" REJECTION:EMIT-STR EXIT
   THEN
   ts kind DECL-HELP ;

\ The declaration's keyword KA KU and target TA TU.
: NAMES-REJECT ( str str n -- )
   {: ks:str ts:str kind:n :}
   s" E-NAMES-DECL" REJECTION:OPEN  ks ts kind DECL-PARTS
   ts kind NAMES-HELP
   DECL-END ;

: STRING-IN? ( ^u8 -- bool )
   {: rec:^ :}
   rec E-INST-RESET  rec E-DIN@ E-INST SPLIT-ROW R-RES {: s:n :}
   s TAG S-PUSH <> IF RES-FALSE EXIT THEN
   s P>TYPE T-RES {: t:n :}
   t TAG T-CON <> IF RES-FALSE EXIT THEN
   t PAY CC-N <> IF RES-FALSE EXIT THEN
   s P>REST ROW-TOP-BYTE-PTR? ;

: NAMES-TAKES-STRING? ( n n -- bool )
   {: sym:n eff1:n :}
   eff1 0 <> IF eff1 1 - E-PTR STRING-IN? EXIT THEN
   sym PRIM-FIRST-SYM {: off:n :}
   off 0= IF RES-FALSE EXIT THEN
   off E-PTR STRING-IN? ;

\ A target the top-level find binds is a use. Its symbol takes the mark when its
\ declared input row ends in a string (str); any other word, one
\ with no inputs among them, rejects the declaration, so a declaration on the wrong word cannot
\ make every string before it a use. A cold selected record with no checker
\ symbol to key the mark leaves the declaration standing and binding nothing.
: CHECKER-NAMES-DECL ( str str -- )
   {: ks:str ts:str :}
   ts STR:LEN 0= IF ks ts PARSES-NO-TARGET NAMES-REJECT EXIT THEN
   ts TOP-BINDING-REC {: sym:n eff1:n ctl:n selected:nullable<n> :}
   ts selected REJECTED-AHEAD? IF EXIT THEN
   sym 0= IF
      ctl 0 <> IF EXIT THEN
      ts DECL-UNBOUND {: kind:n :}
      kind 0 >= IF ks ts kind NAMES-REJECT THEN
      EXIT
   THEN
   sym ts NAV-USE-NOW
   sym eff1 NAMES-TAKES-STRING? 0= IF ks ts NAMES-NO-STRING NAMES-REJECT EXIT THEN
   sym  sym CTL-FLAGS-SYM CTL-NAMES or  sym CTL-MASKS-SYM  NORET-ADD-SYM
   selected sym RECORD-CONTROL-AT! ;

\ PKG:TAIL is PKG's public TAIL, a bare name a global and never a package's own
\ word, and a name with a second colon none, though the checker's split reads
\ one whose first colon is at an edge as bare.
: NAMED-SYM ( str -- n )
   {: s:str :}
   s CHECKER-QUALIFIED? IF CHECKER-QPKG$ CHECKER-QTAIL$ CHECKER-PUBLIC-SYM? EXIT THEN
   CHECKER-QBAD-TOK @ IF 0 EXIT THEN
   s CHECKER-COLON-SCAN drop 1 > IF 0 EXIT THEN
   s CHECKER-GLOBAL-SYM? ;

\ The call BIND-TOK bound, right after an `s"` literal: the literal's body as
\ written names the word. One with an escape binds nothing, since a rename
\ could not edit it as written, and every escape is shorter than its spelling,
\ so the body is as written when the bytes it makes are as long.
: NAMED-OPERAND-USE ( -- )
   SPAY-ARMED @ 0= IF EXIT THEN
   SPAY-BYTES STR:LEN SPAY-U @ <> IF EXIT THEN
   SPAY-B @ TADDR SPAY-U @ >str {: s:str :}
   s NAMED-SYM s NAV-USE ;
: NAMED-OPERAND-INSTALL ( -- ) [: NAMED-OPERAND-USE ;] is NAMED-OPERAND-XT ;
NAMED-OPERAND-INSTALL

\ A top-level literal's body the source pre-verifier found before a call of a
\ marked word is a use of the word it names, published at once.
: CHECKER-NAMED-USE ( str -- )
   {: s:str :}
   s NAMED-SYM s NAV-USE-NOW ;

\ ---- the interpret state: saved between top-level events ---------------------
\ A step allocates above its marks (TG-MARKS), as NEW would reset the
\ declaration around it, and releases back to them; its trail began empty and
\ is emptied.
0 constant TG.FV       1 constant TG.SPN      2 constant TG.QEN      3 constant TG.PTRN
4 constant TG.XEDGE-N  5 constant TG.STLN     6 constant TG.ATOMN    7 constant TG.PARAMN
8 constant TG.PSCR     9 constant TG.PARG     10 constant TG.RIGID   11 constant TG.RGN
12 constant TG.EXT     13 constant TG.GEN     14 constant TG.TERM-NAME
15 constant TG.FLOW-N  16 constant TG.FLOW-BASE  17 constant TG.MEMBERS  18 constant TG.TWINS
19 constant TG-CELLS
SCRATCH{
create TG-MARKS TG-CELLS cells allot
create KEEP-MARKS TG-CELLS cells allot
}SCRATCH
: TG@ ( n -- n ) cells TG-MARKS + @ ;
: TG! ( n n -- ) cells TG-MARKS + ! ;

: TOP-GUEST ( -- )
   FV @ TG.FV TG!  SPN @ TG.SPN TG!  QEN @ TG.QEN TG!  PTRN @ TG.PTRN TG!  STLN @ TG.STLN TG!
   XEDGE-N @ TG.XEDGE-N TG!
   ATOMN @ TG.ATOMN TG!  TERM-NAME-N @ TG.TERM-NAME TG!  PARAMN @ TG.PARAMN TG!  PARAM-SCR-N @ TG.PSCR TG!  PARG-N @ TG.PARG TG!
   RIGID-N @ TG.RIGID TG!  RGN-N @ TG.RGN TG!  EXT-N @ TG.EXT TG!  GEN-N @ TG.GEN TG!
   FLOW-N @ TG.FLOW-N TG!  FLOW-BASE @ TG.FLOW-BASE TG!
   MEMBERS-N @ TG.MEMBERS TG!  TWINS-N @ TG.TWINS TG!
   NEW-WALK ;

: TOP-RELEASE ( -- )
   TG.FV TG@ FV !  TG.SPN TG@ SPN !  TG.QEN TG@ QEN !  TG.PTRN TG@ PTRN !  TG.STLN TG@ STLN !  LINKS-MOVED
   TG.XEDGE-N TG@ XEDGE-N !
   TG.ATOMN TG@ ATOMN !  TG.TERM-NAME TG@ TERM-NAME-N !  TG.PARAMN TG@ PARAMN !  TG.PSCR TG@ PARAM-SCR-N !  TG.PARG TG@ PARG-N !
   TG.PARAMN TG@ CLOSED-PARAMS-CUT
   TG.RIGID TG@ RIGID-N !  TG.RGN TG@ RGN-N !  TG.EXT TG@ EXT-N !  TG.GEN TG@ GEN-N !
   TG.FLOW-N TG@ FLOW-N !  TG.FLOW-BASE TG@ FLOW-BASE !
   TG.MEMBERS TG@ MEMBERS-CUT  TG.TWINS TG@ TWINS-CUT  0 CALL-FROM !  0 CALL-TO !
   TRAIL-RESET  CUT-MARK ;

\ Leaves ROW-KEPT once its row is written or dropped: nothing from KEEP-MARKS
\ up is live then, so the chain's terms go.
: TOP-CHAIN-RELEASE ( -- )
   KEEP-MARKS TG-MARKS TG-CELLS CELLS-COPY  TOP-RELEASE  ROW-BYTES TOP-ROW-AT ! ;

: TOP-CHAIN-SPILL ( -- )
   TOP-ROW-AT @ ROW-KEPT <> IF EXIT THEN
   TOP-ROW-SPILL  TOP-CHAIN-RELEASE ;

0 constant TS.BASE   1 constant TS.RP    2 constant TS.RC   3 constant TS.WP
4 constant TS.WC     5 constant TS.OFF   6 constant TS.TV   7 constant TS.RV
8 constant TS.ENTRY  9 constant TS.LEVEL  10 constant TS.END  11 constant TS.CELLS
12 constant TS.ROFF
13 constant TS.LEFT-A  14 constant TS.LEFT-U  15 constant TS.FLOWS
16 constant TS-REC
TABLE-BASE TOP-SEG-P   variable TOP-SEG-CAP   variable TOP-SEG-N
variable TOP-BASE   variable TOP-ENTRY   variable TOP-EVAL-LEVEL   variable TOP-LIVE
0 TOP-SEG-CAP !  0 TOP-SEG-N !  0 TOP-BASE !  0 TOP-LIVE !
0 TOP-ENTRY !  0 TOP-EVAL-LEVEL !
\ The token of the segment's last event on an empty stack, 0 0 for none: a
\ stack left non-empty holds that event's cells at its bottom.
PTR-VARIABLE TOP-LEFT-A   variable TOP-LEFT-U
NULL-PTR TOP-LEFT-A !  0 TOP-LEFT-U !

: TS-AT ( n n -- ^n ) {: ix:n fld:n :} TOP-SEG-P ix TS-REC NAV-CELL fld cells + ;
;package
package CHECKER-REG                       \ REG-PTR-CELLS is CHECKER-REG's private cast
EXPORT CHECK:TS-AT
: TS-PTR ( n n -- ^^u8 ) TS-AT BYTE-VIEW REG-PTR-CELLS ;
;package
package CHECK
EXPORT CHECKER-REG:TS-PTR

: TOP-SEG-UNMAP ( n -- ) {: ix:n :}
   ix TS.RP TS-PTR @ CELL-VIEW ix TS.RC TS-AT @ cells ARENA-UNMAP
   ix TS.WP TS-PTR @ CELL-VIEW ix TS.WC TS-AT @ cells ARENA-UNMAP ;

: TOP-LEFT-CLEAR ( -- )   NULL-PTR TOP-LEFT-A !  0 TOP-LEFT-U ! ;

: TOP-SEG-RELEASE ( -- )
   TOP-ROW-AT @ ROW-KEPT = IF TOP-CHAIN-RELEASE THEN
   TOP-READ-P TOP-READ-CAP 1 ARENA-ENTRIES-RELEASE
   TOP-WRITE-P TOP-WRITE-CAP 1 ARENA-ENTRIES-RELEASE
   0 TOP-ROW-OFF !  0 TOP-ROW-CELLS !  0 TOP-RROW-OFF !  0 TOP-ROW-FLOWS !  TOP-LEFT-CLEAR ;

: TOP-SEG-PARK ( -- )
   TOP-SEG-P TOP-SEG-CAP TOP-SEG-N @ 1 + TS-REC ARENA-ENTRIES-ENSURE
   TOP-SEG-N @ {: ix:n :}
   TOP-BASE @ ix TS.BASE TS-AT !
   TOP-ENTRY @ ix TS.ENTRY TS-AT !  TOP-EVAL-LEVEL @ ix TS.LEVEL TS-AT !
   TOP-READ-P @ BYTE-VIEW ix TS.RP TS-PTR !   TOP-READ-CAP @ ix TS.RC TS-AT !
   TOP-WRITE-P @ BYTE-VIEW ix TS.WP TS-PTR !  TOP-WRITE-CAP @ ix TS.WC TS-AT !
   TOP-ROW-OFF @ ix TS.OFF TS-AT !  TOP-RROW-OFF @ ix TS.ROFF TS-AT !
   TOP-ROW-TV @ ix TS.TV TS-AT !  TOP-ROW-RV @ ix TS.RV TS-AT !
   TOP-READ-END @ ix TS.END TS-AT !  TOP-ROW-CELLS @ ix TS.CELLS TS-AT !
   TOP-ROW-FLOWS @ ix TS.FLOWS TS-AT !
   TOP-LEFT-A @ ix TS.LEFT-A TS-PTR !  TOP-LEFT-U @ ix TS.LEFT-U TS-AT !
   ix 1 + TOP-SEG-N !
   0 TOP-READ-CAP !
   0 TOP-WRITE-CAP !  0 TOP-ROW-OFF !  0 TOP-ROW-CELLS !
   0 TOP-RROW-OFF !  0 TOP-ROW-FLOWS !  TOP-LEFT-CLEAR ;

: TOP-SEG-UNPARK ( n -- ) {: at:n :}
   TOP-SEG-RELEASE
   TOP-SEG-N @ at 1 + ?DO i TOP-SEG-UNMAP LOOP
   at TS.BASE TS-AT @ TOP-BASE !
   at TS.ENTRY TS-AT @ TOP-ENTRY !  at TS.LEVEL TS-AT @ TOP-EVAL-LEVEL !
   at TS.RP TS-PTR @ TOP-READ-P !   at TS.RC TS-AT @ TOP-READ-CAP !
   at TS.WP TS-PTR @ TOP-WRITE-P !  at TS.WC TS-AT @ TOP-WRITE-CAP !
   at TS.OFF TS-AT @ TOP-ROW-OFF !  at TS.ROFF TS-AT @ TOP-RROW-OFF !
   at TS.TV TS-AT @ TOP-ROW-TV !  at TS.RV TS-AT @ TOP-ROW-RV !
   at TS.END TS-AT @ TOP-READ-END !  at TS.CELLS TS-AT @ TOP-ROW-CELLS !
   at TS.FLOWS TS-AT @ TOP-ROW-FLOWS !
   at TS.LEFT-A TS-PTR @ TOP-LEFT-A !  at TS.LEFT-U TS-AT @ TOP-LEFT-U !
   at TOP-SEG-N ! ;

: TOP-SEG-SPANS? ( n n n -- bool ) {: ix:n base:n lvl:n :}
   ix TS.BASE TS-AT @ base =  ix TS.ENTRY TS-AT @ lvl <= and  lvl ix TS.LEVEL TS-AT @ <= and ;

: TOP-SEG-FIND ( n n -- n ) {: base:n lvl:n :}
   TOP-SEG-N @ BEGIN dup 0 > WHILE
      1 - dup base lvl TOP-SEG-SPANS? IF EXIT THEN
   REPEAT drop -1 ;

: TOP-LEFT-MARK ( str n -- ) {: s:str live:n :}
   live 0= IF s STR:DATA TOP-LEFT-A !  s STR:LEN TOP-LEFT-U ! THEN ;

\ cnt unknown cells over row: each the row's one unknown term (TOP-UNKNOWN),
\ lost, so a typed consumer rejects them.
: TOP-ROW-PAD ( n n -- n ) {: row:n cnt:n :}
   row cnt 0 ?DO TOP-UNKNOWN @ swap MK-PUSH dup -1 swap P-LOST! LOOP ;

\ Row's entries, in order, over base; last is its last push (ROW-SIZE).
\ CHECKER-TOP-LOAD's row is fresh from E-INST-FROM, which mints every entry and
\ links it only from the entry above, so last is relinked to base in place. A
\ row its fit emptied keeps a last it no longer holds: base alone.
: TOP-ROW-REBASE ( n n n -- n ) {: row:n last:n base:n :}
   row R-RES TAG S-PUSH <> IF base EXIT THEN
   base last P-REST!
   row ;

: TOP-PUSH ( n -- ) DCUR @ MK-PUSH DCUR ! ;

\ The token is the whole scanned text: a rejection pins it at offset 0 and a
\ parsing word reads nothing after it. The live stack's floor is its declared base.
: TOP-BEGIN ( -- )
   TOK-SPELL-A @ TOK-SPELL-U @ {: a:^ u:n :}
   CHECK-CLEAR
   BROW @ SGDBASE !
   u TOKBUF-ENSURE  a TBASE !  u TBLEN !  0 TOK0 !  u TI !  0 TSTART !
   0 CALL-HIT !  0 TOK-DONE !  a u >str NUM-CLASS TOK-NUM !  0 BWIN-HIT !  UREC-SAVE  0 STALE-HIT UREC-PUT
   NULLABLE:NONE TOK-ABI-EFF !  0 TOK-ABI-DONE !
   a TOK-SPELL-A !  u TOK-SPELL-U !  -1 USING-HOLD !
   a u >str TOKFOLD drop
   a u >str CAP-FAIL
   0 EXEC-OPAQUE !  0 CATCH-OPAQUE ! ;

: TOP-EVALUATE? ( -- bool )
   TKF TKFU @ >str s" evaluate" STR:= 0= IF RES-FALSE EXIT THEN
   TKF TKFU @ >str TOK-CORE-OP? ;

\ A type the interpret row holds as one item over more than one cell, or over a
\ count not known here; a stale value keeps the cells of its type.
: TOP-WIDE-TYPE? ( n -- bool )
   {: ty:n :}
   ty T-UNSTALE {: t:n :}
   t UNSTALED-OPEN-VALUE? IF RES-TRUE EXIT THEN
   t UNSTALED-WIDTH 1 > ;

\ The k items atop row hold a multi-cell value.
: TOP-WIDE-IN-K? ( n n -- bool ) {: row:n k:n :}
   row 0 BEGIN dup k < WHILE
      over R-RES TAG S-PUSH <> IF 2drop RES-FALSE EXIT THEN
      over R-RES P>TYPE TOP-WIDE-TYPE? IF 2drop RES-TRUE EXIT THEN
      swap R-RES P>REST swap
      1 +
   REPEAT 2drop RES-FALSE ;

\ The items atop the row the guard judges: a transport's; 0 for `drop`, which
\ CHECKER-TOP-MOVE judges, and for any other word.
: TOP-XPORT-K ( -- n )
   TKF TKFU @ >str {: s:str :}
   TOK-SPELLED@ SPELL-DROP = IF 0 EXIT THEN
   s TOK-CORE-OP? IF WF-XPORT-K EXIT THEN
   0 ;

\ The engine word spelled a u, run at top level, would take part of a
\ multi-cell value: rejected before it runs, at the word.
: TOP-LAYOUT-REJECT ( str -- ) {: s:str :}
   s" E-LAYOUT-VALUE" REJECTION:OPEN
   s" `" REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` at top level would take part of a value held in more than one cell"
   REJECTION:EMIT-STR
   s REJECTION:AT  s" takes part of a multi-cell value" REJECTION:EMIT-STR
   REJECTION:HELP
   s" pass the value to a word whose effect names its type, or move `"
   REJECTION:EMIT-STR  s REJECTION:EMIT-STR
   s" ` inside a definition" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ At top level the engine's one-cell primitive runs: over a multi-cell value it
\ would move part of it.
: TOP-XPORT-GUARD ( -- )
   TOP-XPORT-K {: k:n :}
   k 0= IF EXIT THEN
   WF-XPORT-RROW? IF RCUR ELSE DCUR THEN @  k
   TOP-WIDE-IN-K? 0= IF EXIT THEN
   TOK-SPELL-A @ TOK-SPELL-U @ >str TOP-LAYOUT-REJECT ;

\ ---- what a check asks of a step, under TOP-ASKED ------------------------------
\ STEP-FACTS are the word's facts with those of the quotations it runs.
\ STEP-LEFT is -1 when the row does not tell the cells the step leaves.
\ STEP-LOST is nonzero when the word is a definition the load rejected.
\ STEP-RUNS is nonzero when a quotation the step runs has a fact its word lacks.
SCRATCH{
variable STEP-ROW     \ the row before the step
variable STEP-SYM     \ the word
variable STEP-FACTS
variable STEP-TAKEN   \ cells
variable STEP-LEFT    \ cells
variable STEP-LOST
variable STEP-RUNS
}SCRATCH

: STEP-ASK ( -- ) 0 BELOW-TAKEN !  DCUR @ STEP-ROW !  0 STEP-SYM !  0 TOK-SYM ! ;

\ The cells row holds above rest, -1 when rest is not part of it or an entry's
\ cell count is not known here.
: CELLS-OVER ( n n -- n ) {: row:n rest:n :}
   row 0 BEGIN over R-RES rest R-RES <> WHILE
      over R-RES TAG S-PUSH <> IF 2drop -1 EXIT THEN
      over R-RES P>TYPE WIDTH-OPEN-VALUE? IF 2drop -1 EXIT THEN
      over R-RES P>TYPE ROW-TERM-CELLS +  swap R-RES P>REST swap
   REPEAT nip ;

\ The cells below what a step takes are the same entries after it. A stack
\ word's row keeps entries it copies, so it takes every one it moves. A call's
\ counts hold past a copy that changes only facts, after which the rows meet
\ below its inputs.
: STEP-TELL ( -- )
   STEP-SYM @ 0= IF TOK-SYM @ STEP-SYM ! THEN
   STEP-SYM @ 0= IF TKF TKFU @ >str CHECKER-TOP-SYM drop STEP-SYM ! THEN
   STEP-SYM @ {: sym:n :}
   sym CTL-FLAGS-SYM INHSET @ or STEP-FACTS !
   \ INHSET holds the word's own facts too: a top-level call charges them.
   INHSET @  sym CTL-INHERITED-SYM invert and  STEP-RUNS !
   sym RECOVERY-LIVE STEP-LOST !
   STEP-ROW @ DCUR @ CALL-COUNTS {: popped:n made:n :}
   STEP-ROW @ popped ROW-SKIP R-RES {: rest:n :}
   DCUR @ made ROW-SKIP R-RES {: end:n :}
   STEP-ROW @ ROW-CELLS rest ROW-CELLS - {: took:n :}
   TOP-XPORT-K took - 0 max {: kept:n :}
   took kept + STEP-TAKEN !
   end TAG S-PUSH =  end rest =  or IF DCUR @ end CELLS-OVER ELSE -1 THEN {: left:n :}
   left 0 < IF left ELSE left kept + THEN STEP-LEFT ! ;

\ After a step of a word of EFF-LOST, or one that took a cell it left, what the stack of live
\ cells holds is not known: the step takes them all.
: STEP-LOSES ( n -- ) {: live:n :}
   STEP-LOST @ BELOW-TAKEN @ or 0= IF EXIT THEN
   STEP-SYM @ EFFECT-LOST? IF -1 BELOW-LOST ! ELSE BELOW-TAKEN @ 0= IF EXIT THEN THEN
   live STEP-TAKEN !  0 STEP-LEFT !
   FRESH MK-ROW DCUR ! ;

\ `evaluate` has no row: the text it reads steps itself, one level deeper on
\ this segment, so the step takes its string and leaves the rest of the row as
\ it was.
: TOP-WORD-STEP ( -- )
   TOP-BEGIN
   TOP-XPORT-GUARD
   TOP-EVALUATE? IF
      FRESH MK-VAR FRESH MK-VAR FRESH MK-ROW MK-PUSH MK-PUSH
      STEP-BORROWS? IF STEP-UNDERFLOW! EXIT THEN
      1 TOP-EVAL-LEVEL +!
      DCUR @ ROW-DROP-1 ROW-DROP-1 DCUR !  EXIT
   THEN
   TKF TKFU @ >str SPELLED-STEP? 0= IF
      DCUR @ RCUR @ CALL-OPEN
      TKF TKFU @ >str DO-TOK
   THEN
   ENTRY-RUN-REJECT ;

\ `' W` pushes W's quotation when W has a row, else an opaque xt, and rejects
\ a primitive whose entries are other packages' private ones, as `['] W` does in a
\ body. W is the word the load's own find selects. A declaration's tick is
\ opaque, so no cell can carry it into a body.
: TOP-TICK-STEP ( -- )
   TOP-BEGIN
   TKF TKFU @ >str CHECKER-TOP-SYM
   dup 0= IF 2drop TKF TKFU @ >str TOP-REJECTED dup 0 <> THEN {: sym:n hit:bool :}
   sym STEP-SYM !
   hit IF sym HIDDEN-REC? IF TKF TKFU @ >str CALL-UNDEFINED drop EXIT THEN THEN
   hit IF sym DECLARATION-SYM? IF OPAQUE-XT TOP-PUSH EXIT THEN THEN
   FEP-CLEAR
   hit IF sym CHECKER-FIND-USIG-SYM drop THEN
   FEP-HIT? IF FEP@ BTICK-EDGE ELSE OPAQUE-XT TOP-PUSH THEN ;

\ The wall's rejection of a duplicate, for one rejected off the wall.
EXPORT POINTER-STORAGE:RESERVED-PTR-U8-CELL
PENDTKA-CELL RESERVED-PTR-U8-CELL SRC-NAME

\ The name a u as the source holds it, where the wall places a duplicate. At a
\ colon definition's closing `;` the definition is pending (PEND-CELL) and its
\ opener kept where its name starts (PENDTKA-CELL); create, variable and
\ constant run the hook with nothing pending, PENDTKA-CELL
\ still at the last colon definition's name and the cursor just past their own.
\ For DEFINITION's first token, a pending colon definition's name is taken
\ from the source when it lies between the file's first owned byte and the
\ cursor; any other name is a u as DEFINITION read it.
: SOURCE-NAME$ ( str -- str )
   {: s:str :}
   REJECTION:OWNED$ STR:DATA SRC-NAME @ CURSOR @ {: o:^ nm:^ p:^ :}
   data-base PEND-CELL + @ 0 <>  nm o - 0 >= and  p nm - 0 >= and
   if nm s STR:LEN >str else s then ;

\ The record of the duplicate S, which HOLDER holds, placed at T and written
\ through its help; the caller stops or keeps it.
: DUPLICATE-RECORD ( str str n -- )
   {: s:str t:str holder:n :}
   s TFAM-GENERATOR {: fs:str gen:bool :}
   holder OWN-WORDLIST =  gen and
   IF  s t fs REJECTION:DUPLICATE-GENERATED  EXIT  THEN
   s t holder CHECKER-DUP-RECORD ;

\ The name S is rejected at T when HOLDER holds it.
: REJECT-DUPLICATE ( str str n -- )
   dup CHECKER-PACKAGE-NONE = IF drop 2drop EXIT THEN
   DUPLICATE-RECORD  EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The token's verdict as DO-TOK1 and CHECK take it: a checked step runs, as
\ does one deferred to the run; a rejected or uncheckable one renders the
\ diagnostic the same token gets in a body and throws the checker's rc, so the
\ word never runs. One that takes a cell not known (BELOW-TAKEN) is not judged.
: TOP-JUDGE ( -- )
   EXEC-OPAQUE @ IF MD-EXEC-OPAQUE MDIAG! THEN
   CATCH-OPAQUE @ IF MD-CATCH-OPAQUE MDIAG! THEN
   UREC-SAVE  FENCE-OK RAW-FENCE UREC-PUT  0 CELL-HIT UREC-PUT  0 FACT-HIT UREC-PUT  0 BASE-PTR-HIT UREC-PUT  0 STALE-HIT UREC-PUT  0 SCOPE-HIT UREC-PUT  0 XT-DECL !
   0 LAYOUT-XPORT !
   CHECK-NO-BORROW
   OK @ 0= FAILSET @ 0= and IF -1 FAILSET ! THEN
   0 USING-HOLD !
   BELOW-TAKEN @ 0 <> IF VERDICT-CHECKED DVERD ! EXIT THEN
   TOK-SPELL-A @ TOK-SPELL-U @ >str REJECTION-STEP
   CHECK-VERDICT dup DVERD ! {: v:n :}
   v VERDICT-CHECKED =  v VERDICT-DEFERRED =  or  RCOMPILE @ 0=  and IF EXIT THEN
   REJECTION:QUIET@ 0= IF DIAG-PRINT THEN
   EXIT-STATUS:REJECTED throw ;

\ The flag is on while the step resolves and steps its token and its verdict is
\ taken, so the judge resolves the token as the step did; a throw from either (a
\ scope rejection raises) turns it off too, and releases the step's terms.
: TOP-RUN ( [ -- ] -- )
   -1 TOP-STEP !  catch {: rc:n :}
   rc 0 <> IF 0 TOP-STEP !  TOP-RELEASE  rc throw THEN
   ['] TOP-JUDGE catch {: jrc:n :}  0 TOP-STEP !
   jrc 0 <> IF TOP-RELEASE  jrc throw THEN ;

: TOP-SEG-PRUNE ( n -- ) {: lvl:n :}
   BEGIN TOP-ENTRY @ lvl >  TOP-LIVE @ 0 <> and WHILE
      TOP-SEG-N @ 0 > IF TOP-SEG-N @ 1 - TOP-SEG-UNPARK ELSE TOP-SEG-RELEASE  0 TOP-LIVE ! THEN
   REPEAT ;

: CHECKER-TOP-SEGMENT ( n -- ) {: base:n :}
   data-base EVALD-CELL + @ {: lvl:n :}
   lvl TOP-SEG-PRUNE
   TOP-LIVE @ 0= IF base TOP-BASE !  lvl TOP-ENTRY !  lvl TOP-EVAL-LEVEL !  -1 TOP-LIVE !  EXIT THEN
   TOP-BASE @ base =  TOP-ENTRY @ lvl <= and  lvl TOP-EVAL-LEVEL @ <= and IF lvl TOP-EVAL-LEVEL !  EXIT THEN
   base lvl TOP-SEG-FIND dup 0 >= IF TOP-SEG-UNPARK  lvl TOP-EVAL-LEVEL !  EXIT THEN drop
   TOP-CHAIN-SPILL  TOP-SEG-PARK  base TOP-BASE !  lvl TOP-ENTRY !  lvl TOP-EVAL-LEVEL ! ;

\ The kept row fitted to live cells, entries leaving from its top, and the
\ cells it then holds: fewer than live when a wide entry left. Nothing written.
: TOP-KEPT-FIT ( n -- n n ) {: live:n :}
   KEEP-D @ TOP-ROW-CELLS @
   BEGIN dup live > WHILE
      over R-RES P>TYPE ROW-TERM-CELLS -  swap R-RES P>REST swap
   REPEAT ;

\ A step on the kept row fitted, its base re-minted, and its proofs kept: no
\ copy and no instantiation. Its return row is NEW-WALK's, as an empty saved one
\ loads.
: TOP-ROW-CARRY ( n -- ) {: row:n :}
   TOP-GUEST  KEEP-PF @ CATCH-PF-N !
   TOP-BASE-FRESH  KEEP-BASE @ BROW !
   0 FAILB !  TOK-SPELL-U @ FAILE !
   row DCUR ! ;

\ Start a step on a live stack of n cells: DCUR is the row with the cells it
\ knows at the top. A longer row loses entries from its top until it fits; a
\ shorter one is padded beneath with unknown cells. RCUR is the saved return row
\ over RBROW, the step's return base, so a step that reads below the cells
\ earlier steps pushed is rejected as a body that reads below its own is.
: CHECKER-TOP-LOAD ( n -- ) {: live:n :}
   TOP-ROW-AT @ ROW-KEPT = IF
      live TOP-KEPT-FIT live = IF TOP-ROW-CARRY EXIT THEN drop
      TOP-CHAIN-SPILL
   THEN
   TOP-GUEST  PE-N MK-STALE TOP-UNKNOWN !
   TOP-ROW-OFF @ 0=  TOP-RROW-OFF @ 0=  and IF BROW @ live TOP-ROW-PAD DCUR ! EXIT THEN
   \ A replayed flow's span is the step's token, which TOP-BEGIN puts at offset 0.
   0 FAILB !  TOK-SPELL-U @ FAILE !
   TOP-ROW-TV @ TOP-ROW-RV @ E-INST-COUNTS  TOP-ROW-FLOWS @ EI-FLOWS !  -1 EI-TOP !
   TOP-ROW-OFF @ 0= IF BROW @ live TOP-ROW-PAD DCUR ! ELSE
      TOP-ROW-OFF @ TOP-READ-P @ BYTE-VIEW RES-FALSE E-INST-FROM
      dup ROW-SIZE {: last:n :}                  \ ( row cells )
      BEGIN dup live > WHILE
         over R-RES P>TYPE ROW-TERM-CELLS -  swap ROW-DROP-1 swap
      REPEAT {: row:n cells:n :}
      row last  BROW @ live cells - TOP-ROW-PAD  TOP-ROW-REBASE DCUR !
   THEN
   TOP-RROW-OFF @ 0= IF EXIT THEN
   TOP-RROW-OFF @ TOP-READ-P @ BYTE-VIEW RES-FALSE E-INST-FROM {: rrow:n :}
   rrow  rrow ROW-SIZE nip  RBROW @ TOP-ROW-REBASE RCUR ! ;

\ A type the bytes give back as it is (E-COPY*, E-INST-FROM): a con, a pointer
\ to one, a param over them LOGICAL-KNOWN? would not expand, the unknown cell.
: TOP-PLAIN-TYPE? ( n -- bool ) {: t0:n :}
   t0 T-RES {: t:n :}
   t TOP-UNKNOWN @ = IF RES-TRUE EXIT THEN
   t TAG T-CON = IF RES-TRUE EXIT THEN
   t TAG T-PTR = IF t PTR>INNER RECURSE EXIT THEN
   t TAG T-PARAM <> IF RES-FALSE EXIT THEN
   t LOGICAL-KNOWN? IF RES-FALSE EXIT THEN
   0 BEGIN dup t PARAM>ARGC < WHILE
      t over PARAM>ARG RECURSE 0= IF drop RES-FALSE EXIT THEN
      1 +
   REPEAT drop RES-TRUE ;

\ The step's row may be kept: push entries down to its own base, each of a
\ plain type with no proof or a literal's.
: TOP-ROW-PLAIN? ( -- bool )
   DCUR @ R-RES BEGIN dup TAG S-PUSH = WHILE
      dup P>TYPE TOP-PLAIN-TYPE? 0= IF drop RES-FALSE EXIT THEN
      dup P>PROOF dup 0 <> swap CP-LIT? 0= and IF drop RES-FALSE EXIT THEN
      P>REST R-RES
   REPEAT BROW @ = ;

\ A pool holds n of cap, at most half.
: HALF-FREE? ( n n -- bool ) {: n:n cap:n :} n 2 * cap <= ;

\ An end keeps only while each pool a chain fills holds at most half its
\ capacity: type variables, pushes, quotations, pointers, edges, stale terms,
\ atoms, params, param arguments, term names, flows and proofs. Each grows by
\ doubling, so a chain stays in the lower half and never grows a pool. A keep
\ cuts members and twins and a param pops its scratch, so a chain fills none
\ of them; RIGID-N, RGN-N, EXT-N and GEN-N count names held in no pool, and
\ FLOW-BASE indexes the flows.
: CHAIN-ROOM? ( -- bool )
   FV @ TV-CAP @ HALF-FREE?  SPN @ SPA-CAP @ HALF-FREE? and  QEN @ QE-CAP @ HALF-FREE? and
   PTRN @ PTR-CAP @ HALF-FREE? and  XEDGE-N @ XEDGE-CAP @ HALF-FREE? and  STLN @ STL-CAP @ HALF-FREE? and
   ATOMN @ ATOM-CAP @ HALF-FREE? and  PARAMN @ PARAM-CAP @ HALF-FREE? and
   PARG-N @ PARG-CAP-V @ HALF-FREE? and  TERM-NAME-N @ TERM-NAME-CAP @ HALF-FREE? and
   FLOW-N @ FLOWS-CAP @ HALF-FREE? and  CATCH-PF-N @ CP-CAP @ HALF-FREE? and ;

\ The step's row stays in the pools: no counter is lowered; its trail, call
\ pair, members and twins go as a release clears them.
: TOP-ROW-KEEP ( -- )
   DCUR @ KEEP-D !  BROW @ KEEP-BASE !  CATCH-PF-N @ KEEP-PF !
   DCUR @ ROW-CELLS TOP-ROW-CELLS !
   TOP-ROW-AT @ ROW-BYTES = IF TG-MARKS KEEP-MARKS TG-CELLS CELLS-COPY THEN
   TG.MEMBERS TG@ MEMBERS-CUT  TG.TWINS TG@ TWINS-CUT  0 CALL-FROM !  0 CALL-TO !
   TRAIL-RESET  CUT-MARK
   ROW-KEPT TOP-ROW-AT ! ;

\ An end that does not keep releases its step's terms, and in ROW-KEPT, its
\ row written, the chain's.
: TOP-END-RELEASE ( -- )
   TOP-ROW-AT @ ROW-KEPT = IF TOP-CHAIN-RELEASE EXIT THEN
   TOP-RELEASE ;

\ End a step: a plain row with an empty return row is kept while CHAIN-ROOM?;
\ any other non-empty row is written to the bytes.
: CHECKER-TOP-SAVE ( -- )
   DCUR @ R-RES TAG S-PUSH =  RCUR @ R-RES TAG S-PUSH = {: dk:bool rk:bool :}
   dk 0=  rk 0=  and IF
      0 TOP-ROW-OFF !  0 TOP-ROW-CELLS !  0 TOP-RROW-OFF !  0 TOP-ROW-FLOWS !  TOP-END-RELEASE EXIT
   THEN
   rk 0= IF CHAIN-ROOM? IF
      TOP-ROW-PLAIN? IF TOP-ROW-KEEP EXIT THEN
   THEN THEN
   dk IF DCUR @ ELSE 0 THEN  rk IF RCUR @ ELSE 0 THEN TOP-ROW-WRITE
   TOP-END-RELEASE ;

\ A record no source places is placed at the step's token.
: TOP-STEP-LOAD ( [ -- ] n -- )
   {: q live:n :}
   live CHECKER-TOP-LOAD
   TOP-ASKED @ IF STEP-ASK THEN
   TOK-SPELL-A @ TOK-SPELL-U @ >str [: q TOP-RUN ;] REJECTION:READING
   TOP-ASKED @ IF STEP-TELL live STEP-LOSES THEN ;

: CHECKER-TOP-WORD ( str n -- )
   {: s:str live:n :}
   s live TOP-LEFT-MARK
   s STR:DATA TOK-SPELL-A !  s STR:LEN TOK-SPELL-U !  ['] TOP-WORD-STEP live TOP-STEP-LOAD ;

: CHECKER-TOP-TICK ( str n -- )
   {: s:str live:n :}
   s live TOP-LEFT-MARK
   s STR:DATA TOK-SPELL-A !  s STR:LEN TOK-SPELL-U !  ['] TOP-TICK-STEP live TOP-STEP-LOAD ;

\ `constant`, spelled a u, would take one cell of the multi-cell value atop the
\ row, the value it would name w v. A hidden cell's type names its whole value.
: TOP-CONSTANT-REJECT ( str str -- )
   {: kw:str name:str :}
   DCUR @ R-RES P>TYPE  dup HIDDEN-PARAM? IF MK-LOGICAL THEN {: ty:n :}
   NAMES-RESET
   s" E-LAYOUT-VALUE" REJECTION:OPEN
   s" `constant` would take one cell of `" REJECTION:EMIT-STR  ty REND-TYPE
   s" `, a value held in more than one cell" REJECTION:EMIT-STR
   kw REJECTION:AT  s" takes one cell" REJECTION:EMIT-STR
   REJECTION:HELP
   s" define a word that leaves the whole value, `: " REJECTION:EMIT-STR
   name REJECTION:EMIT-STR  s"  ( -- " REJECTION:EMIT-STR  ty REND-TYPE
   s"  ) ... ;`, in place of the constant" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ `constant`, spelled a u, would take the cell it names w v from an empty stack.
: TOP-EMPTY-TAKE-REJECT ( str str -- )
   {: kw:str name:str :}
   s" E-INPUT-UNDERFLOW" REJECTION:OPEN
   s" `constant` takes the value `" REJECTION:EMIT-STR  name REJECTION:EMIT-STR
   s" ` names, and the stack is empty" REJECTION:EMIT-STR
   kw REJECTION:AT  s" takes one cell" REJECTION:EMIT-STR
   REJECTION:HELP
   s" push the value before `constant`, as `0 constant " REJECTION:EMIT-STR
   name REJECTION:EMIT-STR  s" `" REJECTION:EMIT-STR
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ Then the keyword's own row judges the cell it takes.
: TOP-TAKE-STEP ( str str -- )
   {: kw:str name:str :}
   DCUR @ ROW-CELLS 0= IF
      BELOW-LOST @ 0 <> IF TOP-BEGIN  -1 BELOW-TAKEN ! EXIT THEN
      kw name TOP-EMPTY-TAKE-REJECT
   THEN
   DCUR @ 1 TOP-WIDE-IN-K? IF kw name TOP-CONSTANT-REJECT THEN
   TOP-WORD-STEP ;

\ A keyword takes the top cell with no word event, so the row is not saved:
\ the next event fits it to the live depth.
: CHECKER-TOP-TAKE ( str str n -- )
   {: kw:str name:str live:n :}
   kw STR:DATA TOK-SPELL-A !  kw STR:LEN TOK-SPELL-U !
   [: kw name TOP-TAKE-STEP ;] live TOP-STEP-LOAD
   TOP-RELEASE ;

\ The type atop the row, `n` for a raw cell's value; a fresh raw variable,
\ lettered `a`, for an unknown one.
: TOP-VALUE-TYPE ( -- n )
   DCUR @ R-RES P>TYPE T-RES {: t:n :}
   t ISVAR 0= IF t EXIT THEN
   t PAY KIND-CELL @ RAW-MARKS and 0 <> IF CC-N MK-CON EXIT THEN
   FRESH {: id:n :}
   97 id TVS!  id TVK-RAW!  id MK-VAR ;

\ Records the constant ns with the type of the value CHECKER-TOP-TAKE judged
\ atop a stack of live cells, which the saved row holds until the next event.
: CHECKER-CONSTANT ( str n -- )
   {: ns:str live:n :}
   LASTC-LINK-SYM {: linked:n :}
   ns linked TRUST-NAME-SYM!
   live CHECKER-TOP-LOAD
   BROW @  TOP-VALUE-TYPE BROW @ MK-PUSH  0 0 RES-FALSE RES-TRUE E-ADD-EFFECT
   ns linked CREATED-LINK
   TOP-RELEASE ;

variable TOP-MOVE-N
variable TOP-MOVE-PLACES

: TOP-OPEN-TOP? ( -- bool )
   DCUR @ R-RES dup TAG S-PUSH <> IF drop RES-FALSE EXIT THEN
   P>TYPE WIDTH-OPEN-VALUE? ;

\ Type t as written, but each open argument its width reads is `n`, one cell.
: REND-CELL-ARGS ( n -- ) {: t:n :}
   t T-UNSTALE {: p:n :}
   p PARAM-HEAD
   p PARAM>ARGC 0= IF EXIT THEN
   60 REJECTION:EMIT1
   0 BEGIN dup p PARAM>ARGC < WHILE
      dup 0 > IF 44 REJECTION:EMIT1 THEN
      p over PARAM>ARG T-UNSTALE {: arg:n :}
      p PARAM>FAM over TFAM-WIDTH-SLOT-XT 0= IF arg REND-TYPE ELSE
      arg ISVAR IF s" n" REJECTION:EMIT-STR ELSE
      arg LAYOUT-PARAM? IF arg RECURSE ELSE
      arg REND-TYPE THEN THEN THEN
      1 +
   REPEAT drop
   62 REJECTION:EMIT1 ;

\ `drop`, spelled a u, over an item whose cell count is not known here.
: TOP-OPEN-DROP-REJECT ( str -- ) {: s:str :}
   DCUR @ R-RES P>TYPE {: ty:n :}
   NAMES-RESET
   s" E-LAYOUT-VALUE" REJECTION:OPEN
   s" `drop` cannot drop `" REJECTION:EMIT-STR  ty REND-TYPE
   s" `, a value whose cell count is not known here" REJECTION:EMIT-STR
   s REJECTION:AT  s" cell count not known" REJECTION:EMIT-STR
   REJECTION:HELP
   [: s" leave the value from a word whose effect gives `" REJECTION:EMIT-STR
      ty REND-TYPE  s" ` concrete type arguments, as `( -- " REJECTION:EMIT-STR
      ty REND-CELL-ARGS  s"  )`" REJECTION:EMIT-STR ;] LINE
   EXIT-STATUS:REJECTED REJECTION:STOP ;

\ The program's spelling of the step's token is a u, in any case.
: TOP-SPELLED? ( str -- bool )
   TOK-SPELL-A @ TOK-SPELL-U @ >str STR:=CI ;

\ The cells of the value the engine `drop`, `@` or `!` moves, from the row's
\ cells before and after its step: `@` leaves the value for its address, `!`
\ takes the value and its address, `drop` takes the value.
: TOP-MOVED ( n n -- n ) {: pre:n post:n :}
   s" @" TOP-SPELLED? IF post pre - 1 + EXIT THEN
   s" !" TOP-SPELLED? IF pre post - 1 - EXIT THEN
   pre post - ;

\ The resolved pointee of the pointer atop the row, true, when the word is `@`
\ or `!` through one.
: TOP-POINTEE ( -- n bool )
   s" @" TOP-SPELLED?  s" !" TOP-SPELLED?  or 0= IF 0 RES-FALSE EXIT THEN
   DCUR @ ROW-TOP-POINTEE ;

\ `drop` of open width is rejected as spelled; a move takes its pointee's width
\ after the step, a cell if raw; places follow the step, which clears them.
: TOP-MOVE-STEP ( -- )
   s" drop" TOP-SPELLED? TOP-OPEN-TOP? and IF
      TOK-SPELL-A @ TOK-SPELL-U @ >str TOP-OPEN-DROP-REJECT
   THEN
   DCUR @ ROW-CELLS {: pre:n :}
   TOP-POINTEE {: pt:n has:bool :}
   pt has RAW-POINTEE? {: raw:bool :}
   TOP-WORD-STEP
   pre DCUR @ ROW-CELLS TOP-MOVED TOP-MOVE-N !
   0 TOP-MOVE-PLACES !
   has 0= raw or IF EXIT THEN
   pt T-RES {: p:n :}
   p STORAGE-BYTE-W {: bytes:n :}
   bytes 0 <> IF
      bytes p CC-BOOL MK-CON = WF-SUBCELL-PLACE TOP-MOVE-PLACES ! EXIT
   THEN
   p TFAM-INST-PLACES TOP-MOVE-PLACES ! ;

\ The cells of the value moved, then the places column of a sub-cell pointee or
\ a placed record, else 0, filed until the next step clears the check state.
: CHECKER-TOP-MOVE ( n -- n n )
   {: live:n :}
   SRCLOC:TOKEN$ TOK-SPELL-U !  TOK-SPELL-A !
   ['] TOP-MOVE-STEP live TOP-STEP-LOAD
   CHECKER-TOP-SAVE
   TOP-MOVE-N @  TOP-MOVE-PLACES @ ;

\ ---- a literal event: pushed onto the saved row ------------------------------
\ A number, counted-string or character literal's cells have constant types, so
\ over a saved row that fits the live depth its event needs no step: it writes
\ the literal's entries over the row's top in the read buffer, where the next
\ load reads them as it reads saved ones. The cost is the change, not the row's
\ depth. Constant types carry no variables: TOP-ROW-TV and TOP-ROW-RV stand. A
\ string literal takes its keyword's row in a step (TOP-STR-STEP).

\ A zeroed node of tag at the read buffer's used end, by offset: the buffer
\ grows when full, and an offset survives the move.
: TOP-READ-NODE ( n -- n ) {: tag:n :}
   TOP-READ-P TOP-READ-CAP  TOP-READ-END @ EFF-NODE + CELL + 1 - CELL /  1 ARENA-ENTRIES-ENSURE
   TOP-READ-END @ {: off:n :}
   tag off TOP-READ-AT E-NODE-INIT
   off EFF-NODE + TOP-READ-END !
   off ;

: TOP-READ-CON ( n -- n ) {: con:n :}
   EN-CON TOP-READ-NODE {: off:n :}
   con off TOP-READ-AT EN.A !  off ;

: TOP-READ-PTR-U8 ( -- n )
   CC-U8 TOP-READ-CON {: inner:n :}
   EN-PTR TOP-READ-NODE {: off:n :}
   inner off TOP-READ-AT EN.A !  off ;

\ One cell of the stored type at offset ty over the row's top; its width is held
\ as width+1, as E-COPY* holds it.
: TOP-READ-PUSH ( n -- ) {: ty:n :}
   EN-PUSH TOP-READ-NODE {: off:n :}
   ty off TOP-READ-AT EN.A !
   TOP-ROW-OFF @ off TOP-READ-AT EN.B !
   2 off TOP-READ-AT EN.C !
   off TOP-ROW-OFF !
   TOP-ROW-CELLS @ 1 + TOP-ROW-CELLS ! ;

\ Entries leave from the top while the row has more cells than live, as
\ CHECKER-TOP-LOAD drops them.
: TOP-READ-FIT ( n -- ) {: live:n :}
   BEGIN TOP-ROW-CELLS @ live > WHILE
      TOP-ROW-CELLS @ TOP-ROW-OFF @ TOP-PUSH-CELLS - TOP-ROW-CELLS !
      TOP-ROW-OFF @ TOP-READ-AT EN.B @ TOP-ROW-OFF !
   REPEAT ;

\ The top entry keeps its literal's value.
: TOP-READ-VALUE ( n -- )
   TOP-ROW-OFF @ TOP-READ-AT EN.F !
   -1 TOP-ROW-OFF @ TOP-READ-AT EN.E ! ;

\ A literal of class cls: CSTR pushes ^u8, NUM n or r, CHAR n; an integer
\ NUM's entry keeps its value, and a CHAR's its operand's first byte.
: TOP-READ-LIT ( str n -- ) {: s:str cls:n :}
   cls TOP-EV-NUM = IF
      s FLOAT-LITERAL-ADMITTED? nip IF CC-R ELSE CC-N THEN TOP-READ-CON TOP-READ-PUSH
      s INTEGER-LITERAL-ADMITTED? IF TOP-READ-VALUE ELSE drop THEN EXIT
   THEN
   cls TOP-EV-CSTR = IF TOP-READ-PTR-U8 ELSE CC-N TOP-READ-CON THEN TOP-READ-PUSH
   cls TOP-EV-CHAR = IF s STR:DATA c@ TOP-READ-VALUE THEN ;

\ The top cell holds a literal of this value.
: TOP-LIT-VALUE ( n -- )
   CP-LIT swap 0 0 CP-NEW DCUR @ P-PROOF! ;

: TOP-LIT-STEP ( str n -- ) {: s:str cls:n :}
   cls TOP-EV-NUM = IF
      s FLOAT-LITERAL-ADMITTED? nip IF PE-R ELSE PE-N THEN TOP-PUSH
      s INTEGER-LITERAL-ADMITTED? IF TOP-LIT-VALUE ELSE drop THEN EXIT
   THEN
   cls TOP-EV-CSTR = IF PE-PTR-U8 ELSE PE-N THEN TOP-PUSH
   cls TOP-EV-CHAR = IF s STR:DATA c@ TOP-LIT-VALUE THEN ;

\ A string literal's cells, by its keyword's row (`s"`, `s\"` or `[package]`),
\ as a body's literal takes them.
: TOP-STR-STEP ( -- )
   TOP-BEGIN
   TKF TKFU @ >str PE-SYM-OF PRIM-FIRST-SYM E-PTR EFF-APPLY ;

\ A literal over a live stack of n cells. Only a saved row whose fit holds
\ exactly the live cells takes the literal in place: with no saved row, or one
\ the fit leaves short (it was short, or a wide entry left), the cells below it
\ are unknown, and only a load, step and save stores them as padding.
: CHECKER-TOP-PUSH ( str n n -- ) {: s:str cls:n live:n :}
   s live TOP-LEFT-MARK
   cls TOP-EV-STR = IF
      s STR:DATA TOK-SPELL-A !  s STR:LEN TOK-SPELL-U !  ['] TOP-STR-STEP live TOP-STEP-LOAD
      CHECKER-TOP-SAVE EXIT
   THEN
   TOP-CHAIN-SPILL
   live TOP-READ-FIT
   TOP-ROW-OFF @ 0 <>  TOP-ROW-CELLS @ live =  and IF s cls TOP-READ-LIT EXIT THEN
   live CHECKER-TOP-LOAD  s cls TOP-LIT-STEP  CHECKER-TOP-SAVE ;

\ ---- the cells a file leaves: its segment's row, read once it ends -----------
\ The segment of the file on base: the oldest there, since text a word of the
\ file evaluated on its base opened newer ones, dead once it returned. It goes
\ live, dropping the dead ones above it.
: TOP-SEG-OF ( n -- bool ) {: base:n :}
   0 BEGIN dup TOP-SEG-N @ < WHILE
      dup TS.BASE TS-AT @ base = IF TOP-SEG-UNPARK RES-TRUE EXIT THEN
      1 +
   REPEAT drop
   TOP-LIVE @ 0 <>  TOP-BASE @ base =  and ;

: FILE-SEG? ( -- bool )   data-base STACK-ABI:BASE-CELL + @ TOP-SEG-OF ;

\ The token whose cells lie at the bottom of what the running file left, 0 0
\ when its row saw none.
: RESIDUE-AT ( -- str )
   FILE-SEG? 0= IF s" " EXIT THEN
   TOP-LEFT-A @ TOP-LEFT-U @ >str ;

\ Note `left`, the row's types bottom first, when the row holds the n cells
\ the file left; a row that lost cells cannot name them, so nothing.
: RESIDUE-NOTE ( n -- ) {: n:n :}
   FILE-SEG? 0= IF EXIT THEN
   TOP-ROW-CELLS @ n <> IF EXIT THEN
   s" left" REJECTION:NOTE
   n CHECKER-TOP-LOAD
   0 RQM !  NAMES-RESET
   DCUR @ ROW-NOTE  TOP-RELEASE ;

;package
package CHECKER-REG
EXPORT CHECK:CHECKER-CREATES-SYM?
EXPORT CHECK:CHECKER-CTOR-DECL-AT!
EXPORT CHECK:CHECKER-CURSOR!
EXPORT CHECK:CHECKER-DECL-AT!
EXPORT CHECK:CHECKER-DECL-AT-OFF
EXPORT CHECK:CHECKER-FIND-QUIET-SYM
EXPORT CHECK:CHECKER-RECORD-CREATED
EXPORT CHECK:CHECKER-RECORD-SYM?
EXPORT CHECK:CHECKER-SOURCE-CLAUSE
EXPORT CHECK:CHECKER-SYM-IDENTITY
EXPORT CHECK:CHECKER-SYM-SOURCE
EXPORT CHECK:CHECKER-VERIFY-DEFERRED
EXPORT CHECK:CHECKER-VERIFY-DEFERRED-BODY
EXPORT CHECK:CHECKER-VERIFY-REACH
EXPORT CHECK:CHECKER-VERIFY-RENDERS
EXPORT CHECK:CHECKER-VERIFY-TOP-BINDING
EXPORT CHECK:CHECKER-WITH-USES
EXPORT CHECK:DP-CUT
EXPORT CHECK:HELD-FACTS
EXPORT CHECK:LOAD-CUT
EXPORT CHECK:LOAD-MARK
EXPORT CHECK:TRUST-DECL-RECORD
EXPORT CHECK:WITH-TICK-ORDER
' DP-CUT DECLARATIONS CHECKER-OWNER-ABI:DP-CUT-OFF + xt!
;package

\ Emitted code calls REC-WIDE-PUBLISH through its owner-record field.
package CHECKER-REG
EXPORT CHECK:REC-WIDE-PUBLISH

' REC-WIDE-PUBLISH            DECLARATIONS REC-WIDE-PUBLISH-OFF + xt!
;package

package CHECKER-REG
EXPORT CHECK:CHECKER-SOURCE-DOES!
EXPORT CHECK:CHECKER-VERIFY-TOP
EXPORT CHECKER-RESOLVE:EACH-VISIBLE
EXPORT CHECK:OWNED-PROBE
' CHECKER-RECORD-SYM? DECLARATIONS CHECKER-OWNER-ABI:VERIFY-RECORD-SYM-OFF + xt!
' CHECKER-CTOR-DECL-AT! DECLARATIONS CHECKER-OWNER-ABI:VERIFY-CTOR-DECL-OFF + xt!
' CHECKER-FIND-QUIET-SYM DECLARATIONS CHECKER-OWNER-ABI:VERIFY-FIND-SYM-OFF + xt!
' CHECKER-CREATES-SYM? DECLARATIONS CHECKER-OWNER-ABI:VERIFY-CREATES-SYM-OFF + xt!
' CHECKER-RECORD-CREATED DECLARATIONS CHECKER-OWNER-ABI:VERIFY-RECORD-CREATED-OFF + xt!
' CHECKER-SOURCE-DOES! DECLARATIONS CHECKER-OWNER-ABI:VERIFY-SOURCE-DOES-OFF + xt!
' CHECKER-VERIFY-RENDERS DECLARATIONS CHECKER-OWNER-ABI:VERIFY-RENDERS-OFF + xt!
' CHECKER-VERIFY-TOP DECLARATIONS CHECKER-OWNER-ABI:VERIFY-TOP-OFF + xt!
' CHECKER-VERIFY-DEFERRED DECLARATIONS CHECKER-OWNER-ABI:VERIFY-DEFERRED-OFF + xt!
' CHECKER-VERIFY-REACH DECLARATIONS CHECKER-OWNER-ABI:VERIFY-REACH-OFF + xt!
' CHECKER-SYM-IDENTITY DECLARATIONS CHECKER-OWNER-ABI:VERIFY-SYM-IDENTITY-OFF + xt!
' CHECKER-SYM-SOURCE DECLARATIONS CHECKER-OWNER-ABI:VERIFY-SYM-SOURCE-OFF + xt!
' CHECKER-VERIFY-DEFERRED-BODY DECLARATIONS CHECKER-OWNER-ABI:VERIFY-DEFERRED-BODY-OFF + xt!
' CHECKER-DECL-AT! DECLARATIONS CHECKER-OWNER-ABI:VERIFY-DECL-ARM-OFF + xt!
' CHECKER-DECL-AT-OFF DECLARATIONS CHECKER-OWNER-ABI:VERIFY-DECL-DISARM-OFF + xt!
' CHECKER-WITH-USES DECLARATIONS CHECKER-OWNER-ABI:VERIFY-USES-OFF + xt!
' CHECKER-CURSOR! DECLARATIONS CHECKER-OWNER-ABI:VERIFY-CURSOR-OFF + xt!
' EACH-VISIBLE DECLARATIONS CHECKER-OWNER-ABI:VERIFY-EACH-VISIBLE-OFF + xt!
' WITH-TICK-ORDER DECLARATIONS CHECKER-OWNER-ABI:WITH-TICK-ORDER-OFF + xt!
' TRUST-DECL-RECORD DECLARATIONS CHECKER-OWNER-ABI:VERIFY-DECL-OFF + xt!
' OWNED-PROBE DECLARATIONS CHECKER-OWNER-ABI:PROBE-OFF + xt!
' LOAD-CUT DECLARATIONS CHECKER-OWNER-ABI:CUT-OFF + xt!
' LOAD-MARK DECLARATIONS CHECKER-OWNER-ABI:MARK-OFF + xt!
' HELD-FACTS DECLARATIONS CHECKER-OWNER-ABI:HELD-END-OFF + xt!
' CHECKER-SOURCE-CLAUSE DECLARATIONS CHECKER-OWNER-ABI:VERIFY-SOURCE-CLAUSE-OFF + xt!
' CHECKER-VERIFY-TOP-BINDING DECLARATIONS CHECKER-OWNER-ABI:VERIFY-TOP-BINDING-OFF + xt!

\ A checker claims the source only where nothing owns it, after every callback
\ is installed.
: CLAIM-COLD-SOURCE ( -- )
   SOURCE-OWNER-A @ 0= if
      DECLARATIONS SOURCE-OWNER-A !
   then ;
CLAIM-COLD-SOURCE
;package
package CHECK

\ ---- the facts reader ---------------------------------------------------------
\ A record's facts text (CHECK:FACTS@) is read into the stores the first time a
\ lookup binds the record (LIVE-BIND), and an export's when the linker links it.

: REC-SYM ( ^n -- n ) {: rec:^ :}
   rec CK-REC-NAME$ {: name:str :}
   rec CK-REC-WID {: wid:n :}
   name STR:LEN 0= wid -2 = or IF 0 EXIT THEN
   wid WL:GLOBAL? IF name CHECKER-GLOBAL-SYM EXIT THEN
   rec REC-HOME {: ps:str vis:n hit:bool :}
   hit 0= IF 0 EXIT THEN
   ps vis name CHECKER-PKG-SYM ;

\ A read runs inside a caller's check, between its tokens, so it is a guest
\ there, as a top step is (TOP-GUEST): it parses above the term pools' marks,
\ and the parser's and recorder's cells, which the caller may hold, are saved
\ and given back however the read ends. One read is open at a time.
\ The qualified-name split is one: a lookup and EXPORT read their token's
\ after its facts are read.
\ GUEST-POOLS saves 16 cells, GUEST-PARSER 43, GUEST-LATCHES 6; GUEST-POINTERS
\ saves 12 pointers.
16 43 + 6 +  constant GUEST-CAP
12 constant GUEST-PTRS-CAP
SCRATCH{
create GUEST-SAVED GUEST-CAP cells allot
GUEST-PTRS-CAP ADDRESS-SLOTS GUEST-SAVED-PTRS
variable GUEST-OPEN
variable GUEST-TRAIL   \ the trail's height: READ-LEAVE drops the entries above it without undoing them
variable GUEST-MEMBERS   \ the member rows' count: READ-LEAVE drops those the read kept
variable GUEST-TWINS    \ the twins entries' count: READ-LEAVE drops those the read made
PTR-TABLE-BASE GUEST-FAM-A-P
TABLE-BASE GUEST-FAM-U-P   variable GUEST-FAM-CAP
TABLE-BASE GUEST-NMAP-P   variable GUEST-NMAP-CAP   variable GUEST-NMAP-HW
TABLE-BASE GUEST-ROWMAP-P   variable GUEST-ROWMAP-CAP   variable GUEST-ROWMAP-HW
}SCRATCH

: GUEST-CELL ( n ^n bool -- n )
   {: k:n p:^ save:bool :}
   k GUEST-CAP < 0= IF s" checker: guest cells full" EXIT-STATUS:INTERNAL die THEN
   save IF p @  k cells GUEST-SAVED + !
   ELSE k cells GUEST-SAVED + @  p ! THEN
   k 1 + ;

: GUEST-PTRS ( n ^^u8 n bool -- n )
   {: k:n p:^ cnt:n save:bool :}
   k cnt + GUEST-PTRS-CAP > IF s" checker: guest pointers full" EXIT-STATUS:INTERNAL die THEN
   cnt 0 ?DO
      save IF i cells p + 0 ptr-field @  k i + cells GUEST-SAVED-PTRS + 0 ptr-field !
      ELSE k i + cells GUEST-SAVED-PTRS + 0 ptr-field @  i cells p + 0 ptr-field ! THEN
   LOOP
   k cnt + ;

: GUEST-POOLS ( n bool -- n ) {: save:bool :}
   FV save GUEST-CELL  SPN save GUEST-CELL  QEN save GUEST-CELL  PTRN save GUEST-CELL
   STLN save GUEST-CELL  ATOMN save GUEST-CELL  TERM-NAME-N save GUEST-CELL
   PARAMN save GUEST-CELL  PARAM-SCR-N save GUEST-CELL  PARG-N save GUEST-CELL
   RIGID-N save GUEST-CELL  RGN-N save GUEST-CELL  EXT-N save GUEST-CELL
   GEN-N save GUEST-CELL  RGN-MARK save GUEST-CELL  FB-N save GUEST-CELL ;

: GUEST-PARSER ( n bool -- n ) {: save:bool :}
   PD-IN save GUEST-CELL  PR-IN save GUEST-CELL  PD-OUT save GUEST-CELL  PR-OUT save GUEST-CELL
   PD-BASE save GUEST-CELL  PD-ATOM0 save GUEST-CELL  SGHASR save GUEST-CELL
   RR-SHARED save GUEST-CELL  SL save GUEST-CELL  SI save GUEST-CELL  PKU save GUEST-CELL
   PKHAVE save GUEST-CELL  BIND-DEPTH save GUEST-CELL
   FAM-N save GUEST-CELL  FAM-I save GUEST-CELL  FAM-K save GUEST-CELL
   SGBAD save GUEST-CELL  SGBAD-U save GUEST-CELL  SGBAD-KIND save GUEST-CELL
   SGBAD-AR-DECL save GUEST-CELL  SGBAD-AR-GOT save GUEST-CELL
   SGBAD-EXP-U save GUEST-CELL  SGBAD-USED save GUEST-CELL  SGBAD-LOCAL save GUEST-CELL
   SIG-UNRES save GUEST-CELL  SIG-UNRES-U save GUEST-CELL
   SIG-RAW-MODE save GUEST-CELL  SIG-FACTS-MODE save GUEST-CELL  SIG-CTL save GUEST-CELL
   SIG-NONZERO save GUEST-CELL  SIG-PASS save GUEST-CELL  SIG-TAGS-ONLY save GUEST-CELL
   SIG-PE save GUEST-CELL  SIG-CREATES-U save GUEST-CELL
   SIG-PARSES save GUEST-CELL  SIG-PARSES-U save GUEST-CELL  SIG-READS save GUEST-CELL
   SIG-OVERLOAD-U save GUEST-CELL  SIGSCOPE-ON save GUEST-CELL  SIGSCOPE-U save GUEST-CELL
   CHECKER-QU save GUEST-CELL  CHECKER-TU save GUEST-CELL  CHECKER-QBAD-TOK save GUEST-CELL ;

\ The latches E-ADD-EFFECT sets for the record the engine publishes next.
: GUEST-LATCHES ( n bool -- n ) {: save:bool :}
   DL-NEW save GUEST-CELL  RECW save GUEST-CELL
   CHECKER-REC-SYM save GUEST-CELL
   WRAPN save GUEST-CELL  WRAPC save GUEST-CELL  WRAPBENT save GUEST-CELL ;

: GUEST-POINTERS ( bool -- ) {: save:bool :}
   0  SB 1 save GUEST-PTRS  SS 1 save GUEST-PTRS  PKA 1 save GUEST-PTRS
   SGBAD-A 1 save GUEST-PTRS  SGBAD-EXP-A 1 save GUEST-PTRS  SIG-UNRES-A 1 save GUEST-PTRS
   SIG-CREATES-A 1 save GUEST-PTRS  SIG-OVERLOAD-A 1 save GUEST-PTRS
   SIG-PARSES-A 1 save GUEST-PTRS
   SIGSCOPE-P 1 save GUEST-PTRS  CHECKER-QA 1 save GUEST-PTRS  CHECKER-TA 1 save GUEST-PTRS
   drop ;

\ A read parses its fresh names into a table of its own, which this swaps
\ with the caller's on entry and back on leaving.
: GUEST-FAMS ( -- )
   FAM-A-P @  GUEST-FAM-A-P @ FAM-A-P !  GUEST-FAM-A-P !
   FAM-U-P @  GUEST-FAM-U-P @ FAM-U-P !  GUEST-FAM-U-P !
   FAM-CAP @  GUEST-FAM-CAP @ FAM-CAP !  GUEST-FAM-CAP ! ;

\ The same for its type-variable and row names.
: GUEST-MAPS ( -- )
   NMAP-P @  GUEST-NMAP-P @ NMAP-P !  GUEST-NMAP-P !
   NMAP-CAP @  GUEST-NMAP-CAP @ NMAP-CAP !  GUEST-NMAP-CAP !
   NMAP-HW @  GUEST-NMAP-HW @ NMAP-HW !  GUEST-NMAP-HW !
   ROWMAP-P @  GUEST-ROWMAP-P @ ROWMAP-P !  GUEST-ROWMAP-P !
   ROWMAP-CAP @  GUEST-ROWMAP-CAP @ ROWMAP-CAP !  GUEST-ROWMAP-CAP !
   ROWMAP-HW @  GUEST-ROWMAP-HW @ ROWMAP-HW !  GUEST-ROWMAP-HW ! ;

: GUEST-KEEP ( bool -- ) {: save:bool :}
   0 save GUEST-POOLS save GUEST-PARSER save GUEST-LATCHES drop
   save GUEST-POINTERS  GUEST-FAMS  GUEST-MAPS ;

: READ-ENTER ( -- )
   GUEST-OPEN @ IF s" checker: a facts read inside another" EXIT-STATUS:INTERNAL die THEN
   RES-TRUE GUEST-KEEP  -1 GUEST-OPEN !  TRAIL-N @ GUEST-TRAIL !
   MEMBERS-N @ GUEST-MEMBERS !  TWINS-N @ GUEST-TWINS !
   WRAP-CLEAR
   0 SIG-RAW-MODE ! ;

\ A read's records are what an earlier file's compile taught, not the host
\ check's scratch: the drop of the host's signature cache (SIG-EFF-DROP) stops
\ above them, and a cache record built before them stays, unnamed.
: READ-LEAVE ( -- )
   GUEST-TRAIL @ TRAIL-DROP  GUEST-MEMBERS @ MEMBERS-CUT  GUEST-TWINS @ TWINS-CUT
   LINKS-MOVED
   RES-FALSE GUEST-KEEP  PARAMN @ CLOSED-PARAMS-CUT  0 GUEST-OPEN !
   RECEFF-ON? IF UEND @ RECEFF-UEND ! THEN ;

\ Facts text a u parsed; false when the parse rejects it, names a type no
\ package declares here, or no record holds it. Tags alone answer no rows
\ (SIG-TAGS-ONLY).
: READ-ROWS ( str -- n n n n bool )
   {: s:str :}
   SGBAD-CLEAR
   s PARSE-SIG-RAW {: din:n dout:n rin:n rout:n :}
   SGBAD @ 0 <>  SIG-UNRES @ 0 <> or IF
      din dout rin rout RES-FALSE EXIT
   THEN
   SIG-TAGS-ONLY @ IF din dout rin rout RES-TRUE EXIT THEN
   s din dout rin rout SGBAD-UNFIT!
   din dout rin rout SGBAD @ 0= ;

: READ-REJECT ( str str -- )
   {: s:str ns:str :}
   SGBAD @ 0= IF s SGBAD-SYNTAX! THEN
   s ns USIG-ADD-BAD ;

\ The created words' effect, offset+1, under symbol 0; 0 for none. Its made
\ facts are those the text's tags state.
: READ-MADE ( str -- n bool )
   {: cs:str :}
   cs STR:LEN 0= IF 0 RES-TRUE EXIT THEN
   cs READ-ROWS {: din:n dout:n rin:n rout:n ok:bool :}
   ok 0=  SIG-TAGS-ONLY @ or IF 0 RES-FALSE EXIT THEN
   0 CHECKER-REC-SYM !
   din dout rin rout SGHASR @ E-BUILD-EFFECT {: off:n :}
   off SIG-CTL @ SIG-NONZERO @ SIG-PASS @ REC-MADE!
   off 1 + RES-TRUE ;

\ A primitive entry of sym as the table states one, its record under symbol 0, so a
\ call tries every entry (TRY-PRIMS).
: READ-PRIM ( n n n n bool n n -- )
   {: din:n dout:n rin:n rout:n hasr:bool sym:n pe:n :}
   0 CHECKER-REC-SYM !
   sym  din dout rin rout hasr E-BUILD-EFFECT  pe PE-ACTIVE or  PRIM-ADD ;

\ The first entry of sym's text: a primitive entry when the text has primitive tags
\ or entries after it, else the word's external declaration. A prefix symbol's
\ entries are the build's prefix's. The caller's PE-LAST stays: a read is its
\ guest.
: READ-FIRST ( n n n n bool n n bool -- )
   {: din:n dout:n rin:n rout:n hasr:bool sym:n pe:n more:bool :}
   pe 0=  more 0=  and  sym PREFIX-SYM? or IF
      sym CHECKER-REC-SYM !
      din dout rin rout hasr RES-TRUE E-ADD-EFFECT EXIT
   THEN
   PE-LAST @ {: last:n :}
   din dout rin rout hasr sym pe READ-PRIM
   last PE-LAST ! ;

\ One more primitive entry of sym from the text after `overload`: its effect and
\ PE tags. Answers the text of the entry after it; false when the text is
\ rejected or carries a tag only a first entry may.
: READ-OVERLOAD ( str n -- str bool )
   {: s:str sym:n :}
   s READ-ROWS {: din:n dout:n rin:n rout:n ok:bool :}
   SIG-PE @  SGHASR @  SIG-OVERLOAD-A @  SIG-OVERLOAD-U @ {: pe:n hasr:bool ra:^ ru:n :}
   ok 0=  SIG-TAGS-ONLY @ or  SIG-CTL @ 0 <> or
   SIG-PARSES @ 0 >= or  SIG-CREATES-U @ 0 <> or IF
      s" " RES-FALSE EXIT
   THEN
   din dout rin rout hasr sym pe READ-PRIM
   ra ru >str RES-TRUE ;

: READ-OVERLOADS ( str n -- bool )
   {: s:str sym:n :}
   sym PREFIX-SYM? IF RES-TRUE EXIT THEN
   PE-LAST @ {: last:n :}
   s BEGIN dup STR:LEN 0 <> WHILE
      sym READ-OVERLOAD 0= IF drop  last PE-LAST !  RES-FALSE EXIT THEN
   REPEAT drop
   last PE-LAST !  RES-TRUE ;

\ A text's control bits beside the ones storing an effect derives from its rows,
\ and the symbol's CTL-RENDERS and CTL-EVALUATES, axioms a text written for
\ another word lacks.
: READ-FLAGS ( n n -- n )
   {: sym:n ctl:n :}
   sym CTL-FLAGS-SYM  CTL-BARRIER EFFECT-EXTERNAL or CTL-RENDERS or CTL-EVALUATES or  and
   ctl XFER-FLAGS CHECKER-OWNER-ABI:BINDING-DEFER invert and  or ;

\ Links record ix, sym's, with sym's newest effect entry. With no effect, as
\ for a text of tags alone or of primitive entries, the link names none:
\ LINKED? answers it read, RECORD-LINK-CURRENT? does not, and the link keeps
\ mark, the effect store's end when the read began, for a rewind to clear it by.
: READ-LINK ( n n n -- ) {: ix:n sym:n mark:n :}
   sym USIG-NEWEST 0 <> IF
      ix sym USIG-NEWEST sym NORET-NEWEST RECORD-LINK-SET
      EXIT
   THEN
   ix RECORD-LINK-OCC {: slot:n occurrence:n :}
   slot ix <> IF EXIT THEN
   ix mark 1 + negate occurrence RECORD-LINK-WRITE ;

: READ-TAGS ( n n n n n n n -- ) {: ix:n sym:n ctl:n nz:n pass:n reads:n mark:n :}
   sym sym ctl READ-FLAGS ctl XFER-DMASK ctl XFER-RMASK 0 nz pass reads NORET-ADD-READS
   ix sym mark READ-LINK ;

: READ-BODY ( str n -- )
   {: s:str ix:n :}
   UEND @ {: mark:n :}
   ix REC-AT {: rec:^ :}
   rec CK-REC-NAME$ {: name:str :}
   rec REC-SYM {: sym:n :}
   sym 0= IF s name READ-REJECT EXIT THEN
   sym SYM-PKG$ SIGSCOPE!
   RES-TRUE SIG-FACTS!
   s READ-ROWS {: din:n dout:n rin:n rout:n ok:bool :}
   ok 0= IF s name READ-REJECT EXIT THEN
   SIG-CTL @  SIG-PE @  SIG-CREATES-A @  SIG-CREATES-U @  SGHASR @
      {: ctl:n pe:n ca:^ cu:n hasr:bool :}
   SIG-OVERLOAD-A @  SIG-OVERLOAD-U @  SIG-NONZERO @  SIG-PASS @ {: oa:^ ou:n nz:n pass:n :}
   SIG-PARSES @  SIG-PARSES-A @  SIG-PARSES-U @ {: pn:n pa:^ pu:n :}
   SIG-READS @ {: reads:n :}
   SIG-TAGS-ONLY @ IF
      pe 0 <>  pn 0 >= or  cu 0 <> or  ou 0 <> or
      ctl XFER-FLAGS CHECKER-OWNER-ABI:BINDING-DEFER and 0 <> or IF
         s name READ-REJECT EXIT
      THEN
      ix sym ctl nz pass reads mark READ-TAGS EXIT
   THEN
   din dout rin rout hasr sym pe ou 0 <> READ-FIRST
   oa ou >str sym READ-OVERLOADS 0= IF s name READ-REJECT EXIT THEN
   ca cu >str READ-MADE {: made:n good:bool :}
   good 0= IF s name READ-REJECT EXIT THEN
   sym sym ctl READ-FLAGS ctl XFER-DMASK ctl XFER-RMASK made nz pass reads
   NORET-ADD-READS
   ctl XFER-FLAGS CHECKER-OWNER-ABI:BINDING-DEFER and 0 <> IF sym RES-TRUE DFER-ADD-SYM THEN
   pn 0 >= IF sym pn pa pu >str PDECL-ADD-TEXT THEN
   ix sym mark READ-LINK ;

\ Whether record ix has a link entry: its compile, or a read, taught the checker.
: LINKED? ( n -- bool ) {: ix:n :}
   ix RT-AT {: at:n :}
   at 0 < IF RES-FALSE EXIT THEN
   at RT-SLOT RT-LINK @ 0 <> ;

\ Runs q, a read of record ix's facts, with ix's file current: the effect
\ records the read makes are that file's (ER.FILE).
: READ-AS ( n [ -- ] -- ) {: ix:n q :}
   [: ix REQUIRES:RECORD-FILE q REQUIRES:WITH-FILE ;] COMPILE-READS:REPLAYING ;

\ Reads text a u as record ix's facts.
: READ-TEXT ( str n -- ) {: s:str ix:n :}
   ix [: s ix  READ-ENTER  [: READ-BODY ;] [: READ-LEAVE ;] finally ;]
   READ-AS ;

\ What a compile of the file that made record ix taught the checker, read back
\ from the record's facts text, so a later file's compile can call it.
: READ-IX ( n -- ) {: ix:n :}
   ix FACTS@ ix READ-TEXT ;

\ EXPORT-META-COPY for symbols, which a link has where a compile has a spelling.
: EXPORT-META-SYM ( n n -- ) {: sym:n src:n :}
   src DFER-FIND-SYM IF sym RES-TRUE DFER-ADD-SYM THEN
   src CTL-FLAGS-SYM ALIAS-CTL {: ctl:n :}
   src CTL-MASKS-SYM {: dm:n rm:n :}
   src NORET-CREATES@ {: creates:n :}
   sym ctl dm rm creates src CHECKER-SYM-SOURCE src NORET-NONZERO@ src NORET-PASS@
   src NORET-READS@ NORET-APPEND
   src sym PDECL-COPY ;

\ The effect an export of sym takes: its newest signature, else its first
\ primitive effect, which lies below the user records USIG-NEWEST indexes.
: ALIAS-EFF ( n -- ^u8 ) {: from:n :}
   from USIG-NEWEST {: eff:n :}
   eff 0 <> IF eff 1 - E-PTR EXIT THEN
   from PRIM-FIRST-IDX 0= IF
      s" checker: an export's source has no checked effect" EXIT-STATUS:INTERNAL die
   THEN
   from PRIM-FIRST-SYM E-PTR ;

\ An export's facts are its source's, as CHECKER-EXPORT-RECORD records them.
: ALIAS-BODY ( n n -- )
   {: ix:n src:n :}
   ix REC-AT REC-SYM {: sym:n :}
   src REC-AT REC-SYM {: from:n :}
   from ALIAS-EFF EXPORT-EFF-INST {: din:n dout:n rin:n rout:n hasr:bool :}
   sym CHECKER-REC-SYM !
   din dout rin rout hasr from EFFECT-EXTERNAL-SYM? E-ADD-EFFECT
   sym from EXPORT-META-SYM
   ix sym USIG-NEWEST sym NORET-NEWEST RECORD-LINK-SET ;

\ A record `undefine` retired has no symbol.
: HAS-SYM? ( n -- bool ) REC-AT REC-SYM 0 <> ;

\ Export record ix of record src, once src's own facts are read. An export
\ keeps the facts of a source retired after it, so it reads src's text as its own.
: ALIAS-READ ( n n -- ) {: ix:n src:n :}
   src HAS-SYM? 0= IF src FACTS@ ix READ-TEXT EXIT THEN
   ix [: ix src  READ-ENTER  [: ALIAS-BODY ;] [: READ-LEAVE ;] finally ;]
   READ-AS ;

\ Reads rec's facts text, or an export's source's, when there is one and no link,
\ except hb's own record of a primitive or of a prefix symbol in a build: the
\ tree's entries state the primitives the target has, and the prefix
\ holds them.
: READ-BOUND ( ^n -- ) {: rec:^ :}
   rec CK-REC-FACTS-SLOT cells + @ {: off:n :}
   off 0= IF EXIT THEN
   rec PTR>N dbase@ - DREC / {: ix:n :}
   BUILDING? ix BUILD-FIRST @ < and IF
      rec CK-REC-WID WL:PRIMITIVES = IF EXIT THEN
      rec REC-SYM PREFIX-SYM? IF EXIT THEN
   THEN
   ix LINKED? IF EXIT THEN
   off 0 > IF ix READ-IX EXIT THEN
   -1 off - {: src:n :}
   src HAS-SYM? IF src REC-AT recurse THEN
   ix src ALIAS-READ ;

\ Copies the inputs of row x, pushes over its tail, into the open value record,
\ bottom first.
: READ-FIELDS ( n -- ) {: x:n :}
   x R-RES {: p:n :}
   p TAG S-PUSH <> IF EXIT THEN
   p P>REST RECURSE
   p P>TYPE VREC-COPY VREC-FIELD! ;

variable READ-VREC                   \ the id READ-RECORD answers

\ The fields are the inputs of the effect after `record `; its compile checked
\ them, so a text that does not read back is an engine defect.
: RECORD-BODY ( str n -- ) {: s:str ix:n :}
   ix FACTS@ {: t:str :}
   RECORD-HEAD$ STR:LEN {: hu:n :}
   s" " SIGSCOPE!  RES-TRUE SIG-FACTS!
   t STR:DATA hu +  t STR:LEN hu -  >str READ-ROWS {: din:n dout:n rin:n rout:n ok:bool :}
   ok 0= IF s" checker: a value record's type entry does not read back" EXIT-STATUS:INTERNAL die THEN
   s VREC-BEGIN {: id:n :}
   VREC-COPY-RESET
   din READ-FIELDS
   id VREC-FINISH
   ix id VREC-ENTRY!
   id READ-VREC ! ;

: READ-RECORD ( str n -- n ) {: s:str ix:n :}
   ix [: s ix  READ-ENTER  [: RECORD-BODY ;] [: READ-LEAVE ;] finally ;]
   READ-AS
   READ-VREC @ ;

: FACTS-READ-INSTALL ( -- )
   [: READ-BOUND ;] is FACTS-READ-XT
   [: READ-RECORD ;] is VREC-READ-XT ;
FACTS-READ-INSTALL

: WORDLIST-PACKAGE ( n -- n bool )
   NS-FIND {: ent:n :}
   ent 0= IF 0 RES-FALSE EXIT THEN
   ent 1 - RES-TRUE ;

\ The private and the public wordlist whose names a definition into WID may not
\ take besides WID's, 0 for none: an open package's bare names bind its own
\ words before a global.
: TWIN-WIDS ( n -- n n ) {: wid:n :}
   wid BOOT:GLOBAL-WL = IF
      data-base PKG-PRI-CELL + @  data-base PKG-PUB-CELL + @ EXIT
   THEN
   wid NS-FIND {: ent:n :}
   ent 0= IF 0 0 EXIT THEN
   ent 1 - REC-AT {: ns:^ :}
   wid ns @ = IF ns CK-REC-PRIVATE-SLOT DICT-CELL@ 0 ELSE 0 ns @ THEN ;

: WID-HOLDS ( str n -- nullable<n> ) {: s:str wid:n :}
   wid 0= IF NULLABLE:NONE EXIT THEN
   s wid CHECKER-RESOLVE:WL-PROBE ;

: REC-HELD? ( nullable<n> -- bool )
   MATCH nullable none OF RES-FALSE ENDOF some OF drop RES-TRUE ENDOF ;MATCH ;

\ The record another section holds tail S under, for a definition into WID, and
\ that section.
: TWIN-REC ( str n -- nullable<n> n ) {: s:str wid:n :}
   wid TWIN-WIDS {: pri:n pub:n :}
   s pri WID-HOLDS {: rec:nullable<n> :}
   rec REC-HELD? IF rec CHECKER-PACKAGE-PRIVATE EXIT THEN
   s pub WID-HOLDS {: prec:nullable<n> :}
   prec  prec REC-HELD? IF CHECKER-PACKAGE-PUBLIC ELSE CHECKER-PACKAGE-NONE THEN ;

\ The holder of tail S against a definition into WID.
: TAIL-HOLDER ( str n -- n ) {: s:str wid:n :}
   s wid CHECKER-RESOLVE:WL-PROBE REC-HELD? IF OWN-WORDLIST EXIT THEN
   s wid TWIN-REC nip ;

\ TAIL-HOLDER against an export of record SRC, whose own word another section may
\ hold: an export shares its source's code.
: ALIAS-HOLDER ( str n ^n -- n ) {: s:str wid:n src:^ :}
   s wid CHECKER-RESOLVE:WL-PROBE REC-HELD? IF OWN-WORDLIST EXIT THEN
   s wid TWIN-REC {: holder:n :}
   MATCH nullable
      none OF holder ENDOF
      some OF @ src @ = IF CHECKER-PACKAGE-NONE ELSE holder THEN ENDOF
   ;MATCH ;

\ Export record ix of record src, as a compile of its file recorded it: an
\ export the file retired has no facts, since its `undefine` removed them.
: READ-ALIAS ( n n -- ) {: ix:n src:n :}
   ix HAS-SYM? 0= IF EXIT THEN
   src HAS-SYM? IF src REC-AT READ-BOUND THEN
   ix src ALIAS-READ ;

\ Reads text a u as record ix's facts now, over what a compile or a read taught:
\ an earlier file's record whose text a later file's amender rewrote.
: READ-FACTS ( str n -- )
   {: s:str ix:n :}
   s STR:LEN 0= IF EXIT THEN
   s ix READ-TEXT ;

\ The tree's primitive entries, stated before a build's first file as READ-PRIM
\ states one: never a user record, which answers alone.

\ An entry with no effect: its symbol alone.
: PRIM-NAME ( str -- ) PE-SYM-OF drop ;

\ Opens an entry with an effect; PRIM-ATOM runs each of its atoms.
: PRIM-OPEN ( str -- ) PE-OPEN  0 PE-SPEC-TOS ! ;

: PRIM-ATOM ( n -- ) PE-SPEC-ATOM ;

\ Closes the open entry on pkg's private symbol, or the global one for an empty
\ pkg, with its flags; a symbol the prefix holds, a grammar word's, states
\ nothing.
: PRIM-CLOSE ( str bool bool -- )
   {: pkg:str trusted:bool fixed:bool :}
   PE-SPEC-TOS @ 0 <> IF s" checker: primitive-spec operand left over" EXIT-STATUS:INTERNAL die THEN
   pkg STR:LEN 0= IF  PE-NA@ PE-NU @ >str PE-SYM-OF
   ELSE  pkg SYM-PRIVATE PE-NA@ PE-NU @ >str SYM-INTERN  THEN {: sym:n :}
   sym BUILD-SYM-END @ < IF  -1 PE-LAST !  EXIT  THEN
   PE-DIN @ PE-DOUT @ PE-RIN @ PE-ROUT @ PE-HASR @ sym 0 READ-PRIM
   trusted IF PRIM-TRUSTED-ONLY! THEN
   fixed IF PRIM-FIXED-ABI! THEN ;

\ Closes the open entry as PRIM-CLOSE does, adding no entry: its cells of data in,
\ data out, return in and return out.
: PRIM-CELLS ( -- n n n n )
   PE-SPEC-TOS @ 0 <> IF s" checker: primitive-spec operand left over" EXIT-STATUS:INTERNAL die THEN
   PE-DIN @ ROW-CELLS  PE-DOUT @ ROW-CELLS
   PE-HASR @ 0= IF 0 0 EXIT THEN
   PE-RIN @ ROW-CELLS  PE-ROUT @ ROW-CELLS ;

\ The stated symbols join the prefix; the primitives' axioms follow
\ (NORET-AXIOM names prefix symbols only).
: PRIMS-END ( -- )
   SYM-N @ BUILD-SYM-END !
   NORET-AXIOMS ;
;package
