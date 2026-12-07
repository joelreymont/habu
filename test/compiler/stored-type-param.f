\ stored-type-param.f - a type variable that occurs only where a type is stored,
\ behind a pointer or in a family slot the family's width does not read, stands
\ for any stored type, a two-cell record included and a record whose width a
\ caller's variable leaves open, while the word's body needs no one-cell value
\ of it. The rejections land at the call, never at the word.
\ A generated constructor's open argument the width does not read does too;
\ one the width reads takes the width its consumer names.
\ A cast's stored variable takes any such type but one that may hold a linear
\ value, an atom or a width, at every binding, through a generic caller too.
require src/lib/test/assert.f
require src/lib/string.f
require src/core/bytes.f
require src/lib/test/eval.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/option.f
require src/lib/adt/result.f

DEFLINEAR stored-type-lin

\ The recursive callers reopen RC-CAST at run time to reach its private words.
package RC-CAST
DEFLINEAR RC-CAST:tok
private
LINEAR: ERASE ( RC-CAST:tok -- n )
CAST: >ELEM ( ^u8 -- ^t )
: TOK-STEP ( ^[ -- RC-CAST:tok ] -- ) @ execute ERASE drop ;
: N-STEP ( ^[ -- n ] -- ) @ execute drop ;
public
TYPED-VARIABLE NV n
;package

\ An opaque family whose width reads its argument.
package STORED-OB
public
STRUCTURE obox<a> OPAQUE FIELD x a ;STRUCTURE
;package

\ Public: the rejected callers compile at run time, outside the package.
package STORED

public

STRUCTURE turn DERIVE addr FIELD alive bool FIELD angle r ;STRUCTURE
STRUCTURE node DERIVE addr FIELD kind n ;STRUCTURE
NEWTYPE ev<a>
\ A phantom argument: no field holds `a`.
STRUCTURE run<a> DERIVE addr FIELD count n FIELD step n ;STRUCTURE
\ A width argument: `item` holds an `a` by value.
STRUCTURE box<a> DERIVE addr FIELD item a FIELD rest n ;STRUCTURE
\ A width argument through a nested record.
STRUCTURE wrap<a> DERIVE addr FIELD inner box<a> ;STRUCTURE
\ A width argument last, so `key`'s offset reads none.
STRUCTURE grp<k,t> DERIVE addr FIELD items ^t FIELD key k ;STRUCTURE
\ A BUFFER lies in whole cells, so `d`'s offset reads none.
STRUCTURE sbf<t> DERIVE addr BUFFER b 3 FIELD d t ;STRUCTURE
STRUCTURE xyz DERIVE addr FIELD x n FIELD y n FIELD z n ;STRUCTURE
STRUCTURE lrec DERIVE addr FIELD hold stored-type-lin ;STRUCTURE
\ A quotation argument: qb's width is the quotation's one cell.
STRUCTURE qb<a> FIELD f [ -- a ] ;STRUCTURE
\ A width argument `mark`'s and `set`'s offsets and the stride read.
STRUCTURE held<a> DERIVE addr FIELD value a BUFFER mark 5 FIELD set bool ;STRUCTURE
\ A declared type of one cell.
ENUM dir north south ;ENUM
\ A three-cell record: nullable's width does not read its argument, option's does.
STRUCTURE trio FIELD t1 n FIELD t2 n FIELD t3 n ;STRUCTURE
: TAKE-NULL ( nullable<trio> n -- n ) nip ;
STRUCTURE trios DERIVE addr FIELD first nullable<trio> ;STRUCTURE
: TAKE-OPTION ( option<trio> n -- n ) nip ;
\ What a constructor's consumer stores, binds and reads back, at widths its
\ payload leaves to that consumer: str and duo are two cells.
STRUCTURE duo FIELD d1 n FIELD d2 n ;STRUCTURE
2 TYPED-BUFFER SOPTS option<str>
1 TYPED-BUFFER SRES result<n,duo>
1 TYPED-BUFFER TRES result<trio,duo>
: OPT-STR-N ( option<str> -- n ) MATCH option none OF 1 ENDOF some OF STR:LEN ENDOF ;MATCH ;
: OPT-TRIO-N ( option<trio> -- n ) MATCH option none OF 2 ENDOF some OF drop 50 ENDOF ;MATCH ;
: RES-DUO-N ( result<n,duo> -- n ) MATCH result ok OF ENDOF err OF STORED-DUO:UNMAKE + 100 + ENDOF ;MATCH ;
: RES-TRIO-N ( result<trio,duo> -- n ) MATCH result ok OF STORED-TRIO:UNMAKE + + ENDOF err OF STORED-DUO:UNMAKE + 100 + ENDOF ;MATCH ;
\ A constant's type is an open var: a payload of it decides no argument.
7 constant SEVEN
: RES-STR-N ( result<n,str> -- n ) MATCH result ok OF ENDOF err OF STR:LEN 100 + ENDOF ;MATCH ;
: OPT-N ( option<n> -- n ) MATCH option none OF 1 ENDOF some OF 10 + ENDOF ;MATCH ;
: RES-NN ( result<n,n> -- n ) MATCH result ok OF 10 + ENDOF err OF 100 + ENDOF ;MATCH ;
: RES-OPT-N ( result<option<n>,str> -- n ) MATCH result ok OF OPT-N ENDOF err OF STR:LEN 100 + ENDOF ;MATCH ;
: OPT-RES-N ( option<result<n,n>> -- n ) MATCH option none OF 1 ENDOF some OF RES-NN ENDOF ;MATCH ;
: RES-N-OPT ( result<n,option<n>> -- n ) MATCH result ok OF ENDOF err OF OPT-N 7 * ENDOF ;MATCH ;
: OPT-OPT-N ( option<option<n>> -- n ) MATCH option none OF 1 ENDOF some OF OPT-N 100 * ENDOF ;MATCH ;
: RES-OPT-STR ( result<option<str>,n> -- n ) MATCH result ok OF OPT-STR-N 4 * ENDOF err OF 100 + ENDOF ;MATCH ;
\ nullable keeps its argument behind a pointer, so `t` takes only what
\ memory holds.
: PRESENT ( nullable<VEC:vector<t>> -- ) drop ;
STRUCTURE lp<a> FIELD x a ;STRUCTURE
\ A one-cell record with a phantom argument.
STRUCTURE prun<a> FIELD count n ;STRUCTURE
\ A two-cell record with a phantom argument.
STRUCTURE pr2<a> FIELD x n FIELD y n ;STRUCTURE
: OB-ID ( STORED-OB:obox<lp<t>> -- STORED-OB:obox<lp<t>> ) ;
: TAKE-PRUN ( prun<VEC:vector<t>> -- ) drop ;
: PRUN-ID ( prun<lp<t>> -- prun<lp<t>> ) ;

: SAME ( ^t -- ^t ) ;
: READ ( ^t -- t ) @ ;
: POKE ( t ^t -- ) ! ;
: STEP ( ^t -- ^t ) 8 + ;
defer P ( ^a -- ^a )
: VIA ( ^t -- ^t ) P ;
\ The callee's one-cell `a` reaches `t` through SAME's stored one.
: VIA2 ( ^t -- ^t ) P SAME ;
: IN-BOX ( box<t> -- box<t> ) ;
: LOCAL-READ ( ^t -- ^t )
   {: p:^ :}
   p @ drop p ;
: Q-DROP ( qb<t> -- n ) drop 1 ;
: Q-ID ( qb<t> -- qb<t> ) ;
: Q-NIP ( qb<t> qb<t> -- qb<t> ) nip ;
: Q-DUP ( qb<t> -- qb<t> qb<t> ) dup ;
: Q-LOCAL ( qb<t> -- qb<t> )
   {: q:qb<t> :}
   q ;
: Q-ROW ( [ -- t ] -- [ -- t ] ) ;
: RUN-AT ( R ^t [ R ^t -- S ] -- S ) execute ;
defer Q-DEFER ( qb<t> -- n )
: BOX-COUNT ( ^VEC:vector<box<k>> -- n ) VEC:COUNT ;
: GRP-COUNT ( ^VEC:vector<grp<k,t>> -- n ) VEC:COUNT ;
TYPED-VARIABLE TA turn
4 TYPED-BUFFER HELDS held<turn>
\ Each reads one cell through its open receiver.
: SET-OF ( ^held<b> -- ^bool ) STORED-HELD:SET ;
: FETCH-ONE ( ^t -- n ) @ drop 0 ;
: Q-FETCH ( [ -- ^t ] -- n ) execute @ drop 0 ;

private

CAST: N>EV-TURN ( n -- ev<turn> )
CAST: EV-TURN>N ( ev<turn> -- n )
CAST: N>EV-N ( n -- ev<n> )
CAST: EV-N>N ( ev<n> -- n )
CAST: N>EV-NODE ( n -- ev<^node> )
CAST: EV-NODE>N ( ev<^node> -- n )
CAST: >ELEM ( ^u8 -- ^t )
CAST: ELEM> ( ^t -- ^u8 )
CAST: >BOX ( ^u8 -- ^box<^k> )
: TAKE-LIN-BOX ( ^box<^stored-type-lin> -- ) drop ;

\ A sum and a product whose widths read `a` alone.
ENUM mix<a,b>
   VARIANT none ;VARIANT
   VARIANT val FIELD v a ;VARIANT
   VARIANT ref FIELD r ^b ;VARIANT
;ENUM
STRUCTURE ph<a,b> DERIVE addr FIELD v a ;STRUCTURE
STRUCTURE doc FIELD d1 n FIELD d2 n ;STRUCTURE
: AS-IS ( a -- a ) ;

TYPED-VARIABLE TV turn
TYPED-VARIABLE PV ^turn
TYPED-VARIABLE RT run<turn>
TYPED-VARIABLE RN run<n>
2 TYPED-BUFFER NB n
32 BUFFER: ELEMS

: PASS ( ev<t> -- ev<t> ) ;
: COUNT ( ^run<t> -- n ) STORED-RUN:COUNT @ ;
: KEEP ( ^t ^^t -- ) ! ;
: OUTER ( ^t -- ^t ) SAME ;
: NULL? ( ^t -- bool ) NULL-PTR = ;
: OLD-STEP ( ^a -- ^a ) 8 + ;
: LOCAL-DROP ( ^t -- )
   {: p:^ :} ;
: LOCAL-KEEP ( ^t -- ^t )
   {: p:^ :}
   p ;

: TV? ( ^turn -- bool ) TV = ;

CAST: QC->ELEM ( ^u8 -- ^t )
public
\ QC-AT's `a` takes only a cast's stored types; QC-ANY's takes any.
: QC-AT ( ^u8 -- ^a ) QC->ELEM ;
defer QC-ANY ( ^u8 -- ^a )
defer QC-D ( ^u8 -- ^a )
: RUN-Q ( R [ R -- S ] -- S ) execute ;
defer QR-D ( ^u8 -- ^[ R -- S ] )
private

\ The admitted callers: each loads only if its record type is taken.
: PASS-TURN ( -- n ) 16 N>EV-TURN PASS EV-TURN>N ;
: PASS-N ( -- n ) 8 N>EV-N PASS EV-N>N ;
: PASS-NODE ( -- n ) 24 N>EV-NODE PASS EV-NODE>N ;
: SAME-TURN ( -- bool ) TV SAME TV? ;
: COUNT-TURN ( -- n ) 5 RT STORED-RUN:COUNT !  RT COUNT ;
: COUNT-N ( -- n ) 6 RN STORED-RUN:COUNT !  RN COUNT ;
: KEEP-TURN ( -- bool ) TV PV KEEP  PV @ TV? ;
: OUTER-TURN ( -- bool ) TV OUTER TV? ;
: NULL-TURN ( -- bool ) TV NULL? ;
: OLD-STEP-N ( -- bool ) 0 NB OLD-STEP  1 NB = ;
: LOCAL-TURN ( -- bool ) TV LOCAL-DROP  TV LOCAL-KEEP TV? ;
: RUN-AT-TURN ( -- bool ) TV [: TV? ;] RUN-AT ;

\ Each stores through >ELEM and reads back through ELEM> >ELEM.
: ELEM-N ( -- bool ) 7 ELEMS >ELEM !  ELEMS >ELEM ELEM> >ELEM @ 7 = ;
: ELEM-R ( -- bool )
   0.5 ELEMS >ELEM !  ELEMS >ELEM ELEM> >ELEM @ 0.5 f= ;
: ELEM-U8 ( -- bool )
   200 ELEMS >ELEM c!  ELEMS >ELEM ELEM> >ELEM c@ 200 = ;
: ELEM-PTR ( -- bool )
   ELEMS 16 + ELEMS >ELEM !  ELEMS >ELEM ELEM> >ELEM @  ELEMS 16 + = ;
: TURN? ( ^turn -- bool )
   {: p:^ :}
   p STORED-TURN:ALIVE @  p STORED-TURN:ANGLE @ 0.25 f=  and ;
: ELEM-TURN ( -- bool )
   true ELEMS >ELEM STORED-TURN:ALIVE !
   0.25 ELEMS >ELEM STORED-TURN:ANGLE !
   ELEMS >ELEM ELEM> >ELEM TURN? ;

\ Each reaches a held<turn> through the generic accessors and AT, at the
\ numbers turn's two cells give.
: HELD-FILL ( -- )
   1 HELDS {: h :}
   true h STORED-HELD:VALUE STORED-TURN:ALIVE !
   0.25 h STORED-HELD:VALUE STORED-TURN:ANGLE !
   true h STORED-HELD:SET ! ;
: HELD-READ ( -- bool )
   0 HELDS 1 STORED-HELD:AT {: h :}
   h STORED-HELD:SET @  h STORED-HELD:VALUE TURN?  and ;
: HELD-ADDR ( ^held<turn> -- n ) NULL-PTR - ;
: HELD-STEP ( -- bool ) 0 HELDS 1 STORED-HELD:AT  1 HELDS = ;
\ The offset of mark's span in a held<turn>.
: MARK-AT ( -- n ) 0 HELDS STORED-HELD:MARK SPAN:$ STR:DATA NULL-PTR -  0 HELDS HELD-ADDR - ;

\ Each reaches the key of a vector's grp at the width the caller's k gives.
: GRP-PUSH ( ^VEC:vector<grp<k,t>> -- ^k ) VEC:PUSH STORED-GRP:KEY ;
: GRP-KEY ( ^VEC:vector<grp<k,t>> n -- ^k ) VEC:AT STORED-GRP:KEY ;
\ Reaches d one cell in at any t, a two-cell t included.
: SBF-GEN-D ( ^sbf<t> -- ^t ) STORED-SBF:D ;
: SBF-STR-D ( ^sbf<str> -- ^str ) SBF-GEN-D ;


: ARM ( -- )   \ capture the next diagnostic as JSON instead of printing it
   REJECTION:CAPTURE  true REJECTION:JSON ! ;

: DISARM ( -- )
   false REJECTION:JSON !  REJECTION:BUFFER-OFF ;

: HAS? ( str -- )
   REJECTION:BUFFER$ swap STR:CONTAINS? TTRUE ;

\ The rejection is a mismatch at the call token the string names.
: MISMATCH-AT ( str -- )
   HAS?  S\" \"code\":\"E-MISMATCH\"" HAS? ;

\ Two keys pushed through GRP-PUSH read back through GRP-KEY, one stride apart.
: GRP-N ( -- )
   HEAP:ALLOCATOR 0 [type] grp<n,n> VEC:NEW {: v:^ :}
   7 v GRP-PUSH !  9 v GRP-PUSH !
   v 0 GRP-KEY @ 7 T=  v 1 GRP-KEY @ 9 T=
   v 1 GRP-KEY  v 0 GRP-KEY -  [type] grp<n,n> width>n T=
   v VEC:DELETE ;

: GRP-STR ( -- )
   HEAP:ALLOCATOR 0 [type] grp<str,n> VEC:NEW {: v:^ :}
   s" alpha" v GRP-PUSH !  s" beta" v GRP-PUSH !
   v 0 GRP-KEY @ s" alpha" T$=  v 1 GRP-KEY @ s" beta" T$=
   v 1 GRP-KEY  v 0 GRP-KEY -  [type] grp<str,n> width>n T=
   v VEC:DELETE ;

: XYZ! ( n n n ^xyz -- )
   {: x:n y:n z:n p:^ :}
   x p STORED-XYZ:X !  y p STORED-XYZ:Y !  z p STORED-XYZ:Z ! ;
: XYZ-SUM ( ^xyz -- n )
   {: p:^ :}
   p STORED-XYZ:X @ 100 *  p STORED-XYZ:Y @ 10 * +  p STORED-XYZ:Z @ + ;
: GRP-XYZ ( -- )
   HEAP:ALLOCATOR 0 [type] grp<xyz,n> VEC:NEW {: v:^ :}
   1 2 3 v GRP-PUSH XYZ!  4 5 6 v GRP-PUSH XYZ!
   v 0 GRP-KEY XYZ-SUM 123 T=  v 1 GRP-KEY XYZ-SUM 456 T=
   v 1 GRP-KEY  v 0 GRP-KEY -  [type] grp<xyz,n> width>n T=
   v VEC:DELETE ;

: CASE-PASS ( -- )
   s" a record, a number and a pointer pass through ev<t>" T-LABEL
   PASS-TURN 16 T=  PASS-N 8 T=  PASS-NODE 24 T= ;

: CASE-POINTER ( -- )
   s" ^t, ^run<t> and ^^t take a two-cell record" T-LABEL
   SAME-TURN TTRUE  COUNT-TURN 5 T=  COUNT-N 6 T=  KEEP-TURN TTRUE
   OUTER-TURN TTRUE ;

: CASE-HELD ( -- )
   s" a generic member call adds its instance's offset or stride" T-LABEL
   HELD-FILL  HELD-READ TTRUE  HELD-STEP TTRUE ;

: CASE-HELD-SPAN ( -- )
   s" a generic BUFFER member's span starts at its instance's offset" T-LABEL
   MARK-AT  [type] turn width>n T= ;

: CASE-HELD-TOP ( -- )
   s" a top-level member call whose instance moves the member is rejected" T-LABEL
   ARM
   [: s" 0 STORED:HELDS STORED-HELD:SET drop" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-LAYOUT-VALUE\"" HAS?
   S\" \"token\":\"STORED-HELD:SET\"" HAS?
   s" move the call inside a definition, which uses the receiver's layout" HAS?
   DISARM ;

: CASE-HELD-SIZE ( -- )
   s" a family whose width reads a parameter has no BYTES or CELLS" T-LABEL
   STORED-RUN:BYTES 16 T=  STORED-RUN:CELLS 2 T=
   ARM
   [: s" STORED-HELD:BYTES drop" evaluate-closed ;]
      70 TTHROWSQ
   [: s" STORED-HELD:CELLS drop" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"E-UNDEFINED\",\"message\":\"cannot find word `STORED-HELD:BYTES`" HAS?
   S\" \"E-UNDEFINED\",\"message\":\"cannot find word `STORED-HELD:CELLS`" HAS?
   DISARM ;

: CASE-ONE-CELL-MEMBER ( -- )
   s" a generic member call through an open receiver takes no record" T-LABEL
   ARM
   [: s" : STORED-R21 ( ^STORED:held<STORED:turn> -- ^bool ) STORED:SET-OF ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:SET-OF\"" MISMATCH-AT
   s" `stored:turn` is 2 cells" HAS?
   DISARM ;

: CASE-ONE-CELL-FETCH ( -- )
   s" nor does a one-cell fetch through ^t" T-LABEL
   ARM
   [: s" : STORED-R22 ( ^STORED:turn -- n ) STORED:FETCH-ONE ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:FETCH-ONE\"" MISMATCH-AT
   s" `stored:turn` is 2 cells" HAS?
   DISARM ;

: CASE-ONE-CELL-ENUM ( -- )
   s" nor a declared type that fits one cell" T-LABEL
   ARM
   [: s" : STORED-R23 ( ^STORED:dir -- n ) STORED:FETCH-ONE ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:FETCH-ONE\"" MISMATCH-AT
   s" `stored:dir` is a declared type, not a plain cell" HAS?
   DISARM ;

: CASE-NULL ( -- )
   s" a ^t compared with the null takes a record pointer" T-LABEL
   NULL-TURN TFALSE ;

: CASE-POINTER-KINDS ( -- )
   s" `=` none of whose forms fit names each form and the closest form's types" T-LABEL
   ARM
   [: s" : STORED-R24 ( ^STORED:turn ^STORED:node -- bool ) = ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`=` takes n n or ^a ^a or a a; the stack holds ^stored:turn ^stored:node\"" HAS?
   S\" \"label\":\"takes n n or ^a ^a or a a\"" HAS?
   S\" \"expected\":\"^stored:node ^stored:node\",\"found\":\"^stored:turn ^stored:node\"" HAS?
   S\" \"help\":\"give `=` ^stored:node ^stored:node: convert or replace the value before it\"" HAS?
   DISARM ;

: CASE-SUB-KINDS ( -- )
   s" `-` given a record pointer and n gives the offset form's reason" T-LABEL
   ARM
   [: s" : STORED-R26 ( ^STORED:turn n -- ^STORED:turn ) - ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`a` is stepped by an offset; `stored:turn` is not a plain cell type\"" HAS?
   S\" \"label\":\"steps by an offset\"" HAS?
   S\" \"expected\":\"^a n\",\"found\":\"^stored:turn n\",\"family\":\"stored:turn\"" HAS?
   S\" \"help\":\"declare the word for the plain cell type it steps, or step `stored:turn` with `record-at`, which counts in cells\"" HAS?
   S\" \"note\":\"`-` takes n n or ^b n or ^b ^c or ^b ^b\"" HAS?
   DISARM ;

: CASE-SUB-NAMES ( -- )
   s" `-` names its forms after the record's letters, the same in each list" T-LABEL
   ARM
   [: s" : STORED-R27 ( n -- n ) NULL-PTR - ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`-` takes n n or ^c n or ^c ^d or ^c ^c; the stack holds n ^b\"" HAS?
   S\" \"label\":\"takes n n or ^c n or ^c ^d or ^c ^c\"" HAS?
   DISARM ;

: CASE-SUB-HELP ( -- )
   s" `-` none of whose forms fit helps with the closest form alone" T-LABEL
   ARM
   [: s" : STORED-R38 ( n ^a -- n ) drop NULL-PTR - ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`-` takes n n or ^d n or ^d ^e or ^d ^d; the stack holds n ^c\"" HAS?
   S\" \"label\":\"takes n n or ^d n or ^d ^e or ^d ^d\"" HAS?
   S\" \"help\":\"give `-` ^b ^c: convert or replace the value before it\"" HAS?
   DISARM ;

: CASE-SUB-FRESH ( -- )
   s" `-` lists each form once, its letters given in order" T-LABEL
   ARM
   [: s" : STORED-R35 ( -- n ) - ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"note\":\"`-` takes n n or ^a n or ^a ^b or ^a ^a\"" HAS?
   DISARM ;

: CASE-ADD-KINDS ( -- )
   s" `+` given two record pointers, a form no value of which fits, names each form" T-LABEL
   ARM
   [: s" : STORED-R25 ( ^STORED:turn ^STORED:node -- ^STORED:turn ) + ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"message\":\"`+` takes n n or ^a n or n ^a; the stack holds ^stored:turn ^stored:node\"" HAS?
   S\" \"label\":\"takes n n or ^a n or n ^a\"" HAS?
   S\" \"expected\":\"n n\",\"found\":\"^stored:turn ^stored:node\"" HAS?
   S\" \"help\":\"give `+` n n: convert or replace the value before it\"" HAS?
   DISARM ;

: CASE-LOCAL ( -- )
   s" a ^ local takes a record pointer until a fetch through it" T-LABEL
   LOCAL-TURN TTRUE
   ARM
   [: s" : STORED-R11 ( ^STORED:turn -- ^STORED:turn ) STORED:LOCAL-READ ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:LOCAL-READ\"" MISMATCH-AT
   DISARM ;

: CASE-OLD-STEP ( -- )
   s" a pointer step over ^n is unchanged" T-LABEL
   OLD-STEP-N TTRUE ;

: CASE-READ ( -- )
   s" a body that fetches a t takes no record" T-LABEL
   ARM
   [: s" : STORED-R1 ( ^STORED:turn -- STORED:turn ) STORED:READ ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:READ\"" MISMATCH-AT
   DISARM ;

: CASE-POKE ( -- )
   s" nor one that stores a t" T-LABEL
   ARM
   [: s" : STORED-R2 ( STORED:turn ^STORED:turn -- ) STORED:POKE ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:POKE\"" MISMATCH-AT
   DISARM ;

: CASE-STEP ( -- )
   s" nor one that steps the pointer" T-LABEL
   ARM
   [: s" : STORED-R3 ( ^STORED:turn -- ^STORED:turn ) STORED:STEP ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:STEP\"" MISMATCH-AT
   DISARM ;

: CASE-VIA ( -- )
   s" nor one that hands it to a one-cell variable" T-LABEL
   ARM
   [: s" : STORED-R4 ( ^STORED:turn -- ^STORED:turn ) STORED:VIA ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:VIA\"" MISMATCH-AT
   DISARM ;

: CASE-VIA2 ( -- )
   s" nor one that does so before a stored-type call" T-LABEL
   ARM
   [: s" : STORED-R5 ( ^STORED:turn -- ^STORED:turn ) STORED:VIA2 ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:VIA2\"" MISMATCH-AT
   DISARM ;

: CASE-RECURSE ( -- )
   s" a recursive call takes an ordinary variable" T-LABEL
   ARM
   [: s" : STORED-R9 ( ^t ^t n -- ) dup 0 > IF drop 2drop STORED:TA STORED:TA 0 RECURSE EXIT THEN drop swap @ swap ! ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"RECURSE\"" MISMATCH-AT
   DISARM
   ARM
   [: s" : STORED-R10 ( ^t ^t n -- ) dup 0 = IF drop swap @ swap ! EXIT THEN drop 2drop STORED:TA STORED:TA 0 RECURSE ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"RECURSE\"" MISMATCH-AT
   DISARM ;

: CASE-WIDTH-SLOT ( -- )
   s" a slot the family's width reads takes no record" T-LABEL
   ARM
   [: s" : STORED-R6 ( STORED:box<STORED:turn> -- STORED:box<STORED:turn> ) STORED:IN-BOX ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:IN-BOX\"" MISMATCH-AT
   DISARM ;

: CASE-LINEAR ( -- )
   s" a record with a linear member is not a stored type" T-LABEL
   ARM
   [: s" : STORED-R7 ( ^STORED:lrec -- ^STORED:lrec ) STORED:SAME ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:SAME\"" HAS?
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `hold` holds `stored-type-lin`\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R28 ( ^STORED:run<stored-type-lin> -- ^STORED:run<stored-type-lin> ) STORED:SAME ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:SAME\"" HAS?
   S\" \"code\":\"E-LINEAR-MEMORY\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R44 ( -- n ) [type] STORED:lrec width>n ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-BAD-STORAGE\",\"message\":\"[type] names a type that may hold a linear value, which storage does not hold; field `hold` holds `stored-type-lin`\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R43 ( ^VEC:vector<STORED:grp<stored-type-lin,n>> -- n ) VEC:COUNT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `key` holds `stored-type-lin`\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R47 ( ^VEC:vector<STORED:box<^stored-type-lin>> -- n ) VEC:COUNT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `item` holds `^stored-type-lin`\"" HAS?
   DISARM
   ARM
   [: s" package STORED : STORED-R46 ( ^u8 -- ) >BOX TAKE-LIN-BOX ; ;package" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `item` holds `^stored-type-lin`\"" HAS?
   DISARM ;

: CASE-OPEN ( -- )
   s" a record whose width the caller's variable leaves open is a stored type" T-LABEL
   [: s" : STORED-R8 ( ^STORED:box<a> -- ^STORED:box<a> ) STORED:SAME ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-OPEN1 ( ^VEC:vector<STORED:box<a>> -- n ) VEC:COUNT ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-OPEN2 ( ^STORED:box<a> -- ^STORED:box<a> ) {: g:^ :} g ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-OPEN3 ( ^ALLOC:allocator width<STORED:box<a>> -- ^VEC:vector<STORED:box<a>> ) 0 swap VEC:NEW ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-OPEN4 ( ^VEC:vector<STORED:box<a>> -- ^VEC:vector<STORED:box<a>> ) STORED:SAME ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-OPEN5 ( ^STORED:wrap<a> -- ^STORED:wrap<a> ) STORED:SAME ;" evaluate-closed ;]
      0 TTHROWSQ ;

: CASE-OPEN-RUN ( -- )
   s" a generic word reaches a vector's keys of one, two and three cells" T-LABEL
   GRP-N  GRP-STR  GRP-XYZ ;

: CASE-OPEN-LINEAR ( -- )
   s" a caller's linear type does not bind an open record's stored variable" T-LABEL
   ARM
   [: s" : STORED-R40 ( ^VEC:vector<STORED:box<stored-type-lin>> -- n ) STORED:BOX-COUNT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `item` holds `stored-type-lin`\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R45 ( ^VEC:vector<STORED:grp<n,stored-type-lin>> -- n ) STORED:GRP-COUNT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `items` holds `^stored-type-lin`\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R48 ( ^VEC:vector<STORED:box<STORED:run<^stored-type-lin>>> -- n ) STORED:BOX-COUNT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `item` holds `stored:run<^stored-type-lin>`\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R49 ( ^VEC:vector<STORED:grp<STORED:box<^stored-type-lin>,n>> -- n ) STORED:GRP-COUNT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\",\"message\":\"a stored type would hold a linear value; field `item` holds `^stored-type-lin`\"" HAS?
   DISARM ;

\ The rejection is the open width the string's token met.
: OPEN-AT ( str -- )
   HAS?
   S\" \"code\":\"E-MISMATCH\",\"message\":\"a value whose width is open cannot go through memory; field `item` holds `a`\"" HAS?
   S\" \"label\":\"open width in memory\"" HAS?
   S\" \"help\":\"reach the fields through their accessors, or give `a` a concrete type\"" HAS? ;

: CASE-OPEN-MEMORY ( -- )
   s" a value whose width is open goes through no `@` or `!`" T-LABEL
   ARM
   [: s" : STORED-R41 ( ^STORED:box<a> -- STORED:box<a> ) @ ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"@\"" OPEN-AT
   DISARM
   ARM
   [: s" : STORED-R42 ( STORED:box<a> ^STORED:box<a> -- ) ! ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"!\"" OPEN-AT
   DISARM ;

: CASE-CTOR-STORED ( -- )
   s" a constructor's argument its width does not read takes a record" T-LABEL
   s" : STORED-C1 ( -- n ) NULLABLE:NONE 5 STORED:TAKE-NULL ;"
      TEST-EVAL:RC 0 T=
   s" STORED-C1" TEST-EVAL:N 5 T= ;

: CASE-CTOR-USE ( -- )
   s" one its width does not read takes its type from its use, not the declared output" T-LABEL
   s" : STORED-U1 ( ^STORED:trios -- nullable<STORED:turn> ) {: h:^ :} NULLABLE:NONE h STORED-TRIOS:FIRST ! NULLABLE:NONE ;"
      TEST-EVAL:RC 0 T= ;

\ Each reopens STORED to reach its private families.
: CASE-CTOR-NONE ( -- )
   s" a nullary constructor leaves an argument its width does not read to its use" T-LABEL
   s" package STORED : STORED-U2 ( -- mix<trio,doc> ) MIX-NONE ; ;package"
      TEST-EVAL:RC 0 T= ;

: CASE-CTOR-CELL ( -- )
   s" so does one whose payload is one cell" T-LABEL
   s" package STORED : STORED-U3 ( dir -- mix<dir,doc> ) MIX-VAL ; ;package"
      TEST-EVAL:RC 0 T= ;

: CASE-CTOR-PRODUCT ( -- )
   s" so does a product's MAKE" T-LABEL
   s" package STORED : STORED-U4 ( trio -- n ) PH-MAKE drop 1 ; ;package"
      TEST-EVAL:RC 0 T= ;

: CASE-CTOR-UNMAKE ( -- )
   s" so does the term a product's UNMAKE takes" T-LABEL
   s" package STORED : STORED-U5 ( ph<trio,b> -- trio ) PH-UNMAKE ; ;package"
      TEST-EVAL:RC 0 T= ;

: CASE-CTOR-MOVED ( -- )
   s" a stack word moves a value that leaves such an argument open" T-LABEL
   s" package STORED : STORED-U6 ( -- ) NULLABLE:NONE AS-IS drop ; ;package"
      TEST-EVAL:RC 0 T= ;

: CASE-CTOR-WIDTH ( -- )
   s" one its width reads takes the width its consumer names" T-LABEL
   s" : STORED-W1 ( -- n ) OPTION:NONE 5 STORED:TAKE-OPTION ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W1" TEST-EVAL:N 5 T= ;

: CASE-CTOR-STORE ( -- )
   s" a payload-free constructor stored or bound takes the cell's width" T-LABEL
   S\" : STORED-W2 ( -- ) s\" abc\" OPTION:SOME 1 STORED:SOPTS !  s\" de\" OPTION:SOME 0 STORED:SOPTS !  OPTION:NONE 0 STORED:SOPTS ! ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W2R ( -- n ) 0 STORED:SOPTS @ STORED:OPT-STR-N  1 STORED:SOPTS @ STORED:OPT-STR-N 10 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W2 STORED-W2R" TEST-EVAL:N 31 T=
   s" : STORED-W3 ( -- n ) 40 OPTION:NONE {: o:option<str> :} o STORED:OPT-STR-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W3" TEST-EVAL:N 41 T= ;

: CASE-CTOR-TWO ( -- )
   s" two such constructors take the two widths the declared output names" T-LABEL
   s" : STORED-W4 ( -- option<str> option<STORED:trio> ) OPTION:NONE OPTION:NONE ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W4R ( -- n ) STORED-W4 {: s:option<str> t:option<STORED:trio> :} 40 s STORED:OPT-STR-N 10 * + t STORED:OPT-TRIO-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W4R" TEST-EVAL:N 52 T=
   s" : STORED-W5 ( -- option<STORED:trio> option<str> ) OPTION:NONE OPTION:NONE ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W5R ( -- n ) STORED-W5 {: t:option<STORED:trio> s:option<str> :} 40 s STORED:OPT-STR-N 10 * + t STORED:OPT-TRIO-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W5R" TEST-EVAL:N 52 T= ;

: CASE-CTOR-OTHER ( -- )
   s" a variant whose payload decides one argument leaves the other to its consumer" T-LABEL
   s" : STORED-W6 ( -- n ) 7 RESULT:OK 0 STORED:SRES !  0 STORED:SRES @ STORED:RES-DUO-N ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W6" TEST-EVAL:N 7 T=
   s" : STORED-W7 ( -- n ) 40 7 RESULT:OK {: r:result<n,STORED:duo> :} r STORED:RES-DUO-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W7" TEST-EVAL:N 47 T=
   s" : STORED-W8 ( -- n ) 3 4 STORED-DUO:MAKE RESULT:ERR 0 STORED:TRES !  0 STORED:TRES @ STORED:RES-TRIO-N ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W8" TEST-EVAL:N 107 T=
   s" : STORED-W9 ( -- n ) 40 1 2 STORED-DUO:MAKE RESULT:ERR {: r:result<STORED:trio,STORED:duo> :} r STORED:RES-TRIO-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W9" TEST-EVAL:N 143 T= ;

: CASE-CTOR-ARMS ( -- )
   s" two arms' constructors take the widths their join and its consumer name" T-LABEL
   s" : STORED-W11 ( n -- n ) {: k:n :} k 0 = IF 1 2 3 STORED-TRIO:MAKE RESULT:OK ELSE k 4 STORED-DUO:MAKE RESULT:ERR THEN 0 STORED:TRES !  0 STORED:TRES @ STORED:RES-TRIO-N ;"
      TEST-EVAL:RC 0 T=
   s" 0 STORED-W11  5 STORED-W11 +" TEST-EVAL:N 115 T=
   S\" : STORED-W12 ( n -- n ) 0 = IF OPTION:NONE ELSE s\" abc\" OPTION:SOME THEN 0 STORED:SOPTS !  0 STORED:SOPTS @ STORED:OPT-STR-N ;"
      TEST-EVAL:RC 0 T=
   s" 0 STORED-W12 10 *  1 STORED-W12 +" TEST-EVAL:N 13 T=
   S\" : STORED-W13 ( n -- n ) {: k:n :} s\" abc\" OPTION:SOME k 0 = IF STORED:OPT-STR-N drop OPTION:NONE THEN STORED:OPT-STR-N ;"
      TEST-EVAL:RC 0 T=
   s" 0 STORED-W13 10 *  1 STORED-W13 +" TEST-EVAL:N 13 T=
   s" a loop carries an option whose width an arm or its edge opens" T-LABEL
   S\" : STORED-W14 ( -- n ) 0 s\" ab\" OPTION:SOME 3 0 DO STORED:OPT-STR-N + I 1 = IF OPTION:NONE ELSE s\" abc\" OPTION:SOME THEN LOOP STORED:OPT-STR-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W14" TEST-EVAL:N 9 T=
   S\" : STORED-W15 ( -- n ) 0 s\" ab\" OPTION:SOME 3 0 DO STORED:OPT-STR-N + OPTION:NONE LOOP STORED:OPT-STR-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W15" TEST-EVAL:N 5 T= ;

: CASE-CTOR-OPEN-PAY ( -- )
   s" a payload of open type leaves the other argument to the consumer" T-LABEL
   S\" : STORED-W16L ( bool -- n ) {: ok:bool :} ok IF STORED:SEVEN RESULT:OK ELSE s\" abc\" RESULT:ERR THEN {: r:result<n,str> :} r STORED:RES-STR-N ;"
      TEST-EVAL:RC 0 T=
   s" true STORED-W16L false STORED-W16L 1000 * +" TEST-EVAL:N 103007 T= ;

: CASE-CTOR-NESTED ( -- )
   s" a payload whose own width is open takes the width the consumer names" T-LABEL
   s" : STORED-W18 ( -- result<option<n>,str> ) OPTION:NONE RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   S\" : STORED-W18E ( -- result<option<n>,str> ) s\" abc\" RESULT:ERR ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W18S ( -- result<option<n>,str> ) 5 OPTION:SOME RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W18 STORED:RES-OPT-N" TEST-EVAL:N 1 T=
   s" STORED-W18E STORED:RES-OPT-N" TEST-EVAL:N 103 T=
   s" STORED-W18S STORED:RES-OPT-N" TEST-EVAL:N 15 T=
   s" : STORED-W19 ( -- option<result<n,n>> ) 5 RESULT:OK OPTION:SOME ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W19 STORED:OPT-RES-N" TEST-EVAL:N 15 T=
   s" : STORED-W20 ( -- result<n,option<n>> ) OPTION:NONE RESULT:ERR ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W20 STORED:RES-N-OPT" TEST-EVAL:N 7 T=
   s" : STORED-W21 ( -- result<option<str>,n> ) OPTION:NONE RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W21 STORED:RES-OPT-STR" TEST-EVAL:N 4 T=
   s" a layout payload binds whole while its width leaves its argument open" T-LABEL
   s" : STORED-W22 ( -- option<nullable<str>> ) NULLABLE:NONE OPTION:SOME ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W22R ( -- n ) STORED-W22 MATCH option none OF 1 ENDOF some OF MATCH nullable none OF 2 ENDOF some OF drop 3 ENDOF ;MATCH ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W22R" TEST-EVAL:N 2 T=
   s" : STORED-W23 ( -- option<STORED:prun<n>> ) 5 STORED-PRUN:MAKE OPTION:SOME ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W23R ( -- n ) STORED-W23 MATCH option none OF 1 ENDOF some OF STORED-PRUN:UNMAKE ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W23R" TEST-EVAL:N 5 T=
   s" : STORED-W24 ( -- n ) NULLABLE:NONE OPTION:SOME {: o:option<nullable<n>> :} o MATCH option none OF 1 ENDOF some OF MATCH nullable none OF 2 ENDOF some OF drop 3 ENDOF ;MATCH ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W24" TEST-EVAL:N 2 T=
   s" a payload whose argument its width does not read leaves the other slot to the consumer" T-LABEL
   s" : STORED-W25 ( -- result<STORED:prun<n>,str> ) 5 STORED-PRUN:MAKE RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W25R ( -- n ) STORED-W25 MATCH result ok OF STORED-PRUN:UNMAKE ENDOF err OF STR:LEN ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W25R" TEST-EVAL:N 5 T=
   s" : STORED-W26 ( -- result<STORED:prun<n>,n> ) 5 STORED-PRUN:MAKE RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W26R ( -- n ) STORED-W26 MATCH result ok OF STORED-PRUN:UNMAKE ENDOF err OF ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W26R" TEST-EVAL:N 5 T=
   s" : STORED-W27 ( -- result<STORED:pr2<n>,str> ) 1 2 STORED-PR2:MAKE RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W27R ( -- n ) STORED-W27 MATCH result ok OF STORED-PR2:UNMAKE 10 * + ENDOF err OF STR:LEN ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W27R" TEST-EVAL:N 21 T=
   s" : STORED-W28 ( -- result<nullable<str>,str> ) NULLABLE:NONE RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-W28R ( -- n ) STORED-W28 MATCH result ok OF MATCH nullable none OF 2 ENDOF some OF drop 3 ENDOF ;MATCH ENDOF err OF STR:LEN 100 + ENDOF ;MATCH ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W28R" TEST-EVAL:N 2 T=
   s" a payload's open argument nested in another family's slot stays open" T-LABEL
   s" : STORED-W29 ( -- result<n,option<a>> ) 5 RESULT:OK ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W29 STORED:RES-N-OPT" TEST-EVAL:N 5 T=
   s" : STORED-W30 ( -- option<option<a>> ) OPTION:NONE ;"
      TEST-EVAL:RC 0 T=
   s" STORED-W30 STORED:OPT-OPT-N" TEST-EVAL:N 1 T=
   s" : STORED-W31 ( bool -- option<option<n>> ) IF OPTION:NONE ELSE OPTION:NONE OPTION:SOME THEN ;"
      TEST-EVAL:RC 0 T=
   s" true STORED-W31 STORED:OPT-OPT-N  false STORED-W31 STORED:OPT-OPT-N  1000 * +" TEST-EVAL:N 100001 T=
   s" and an extra value left beside it is a mismatch naming that value" T-LABEL
   ARM
   [: s" : STORED-R61 ( -- result<n,option<a>> ) OPTION:NONE 5 RESULT:OK ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-MISMATCH\"" HAS?
   S\" \"found\":\"option<b> result<n,c>\"" HAS?
   DISARM ;

: CASE-CTOR-MEET ( -- )
   s" the MOVED-KEEP? regression guard: arms that move an open input and open a width both join whole" T-LABEL
   S\" : STORED-W17 ( str bool -- str str option<str> ) [: IF dup OPTION:NONE ELSE s\" x\" s\" abc\" OPTION:SOME THEN ;] execute ;"
      TEST-EVAL:RC 0 T=
   S\" : STORED-W17R ( bool -- n ) {: f:bool :} s\" hi\" f STORED-W17 STORED:OPT-STR-N {: a:str b:str k:n :} a STR:LEN 100 * b STR:LEN 10 * + k + ;"
      TEST-EVAL:RC 0 T=
   s" true STORED-W17R 1000 *  false STORED-W17R +" TEST-EVAL:N 221213 T= ;

: CASE-CTOR-HELD ( -- )
   s" a family slot its width does not read takes no linear type" T-LABEL
   [: s" : STORED-C2 ( -- ) NULLABLE:NONE STORED:PRESENT ;" evaluate-closed ;]
      0 TTHROWSQ
   ARM
   [: s" : STORED-R50 ( nullable<VEC:vector<stored-type-lin>> -- ) STORED:PRESENT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:PRESENT\"" HAS?
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   DISARM
   \ An opaque family's by-value field its width reads is not stored.
   [: s" : STORED-C3 ( STORED-OB:obox<STORED:lp<stored-type-lin>> -- STORED-OB:obox<STORED:lp<stored-type-lin>> ) STORED:OB-ID ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-C4 ( -- ) 5 STORED-PRUN:MAKE STORED:TAKE-PRUN ;" evaluate-closed ;]
      0 TTHROWSQ
   ARM
   [: s" : STORED-R52 ( STORED:prun<STORED:lp<stored-type-lin>> -- STORED:prun<STORED:lp<stored-type-lin>> ) STORED:PRUN-ID ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:PRUN-ID\"" HAS?
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   DISARM ;

: CASE-QUOT-FIELD ( -- )
   s" a quotation field's argument takes a record" T-LABEL
   [: s" : STORED-QF1 ( STORED:qb<STORED:turn> -- n ) STORED:Q-DROP ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-QF2 ( STORED:qb<STORED:turn> -- STORED:qb<STORED:turn> ) STORED:Q-ID ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-QF3 ( STORED:qb<STORED:turn> STORED:qb<STORED:turn> -- STORED:qb<STORED:turn> ) STORED:Q-NIP ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-QF4 ( STORED:qb<STORED:turn> -- STORED:qb<STORED:turn> STORED:qb<STORED:turn> ) STORED:Q-DUP ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-QF5 ( STORED:qb<STORED:turn> -- STORED:qb<STORED:turn> ) STORED:Q-LOCAL ;" evaluate-closed ;]
      0 TTHROWSQ ;

: CASE-QUOT-ROW ( -- )
   s" a quotation's own row takes no record, nor does a defer's field" T-LABEL
   ARM
   [: s" : STORED-R19 ( [ -- STORED:turn ] -- [ -- STORED:turn ] ) STORED:Q-ROW ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:Q-ROW\"" MISMATCH-AT
   DISARM
   ARM
   [: s" : STORED-R20 ( STORED:qb<STORED:turn> -- n ) STORED:Q-DEFER ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:Q-DEFER\"" MISMATCH-AT
   DISARM ;

: CASE-QUOT-PTR ( -- )
   s" a pointer in a quotation's row takes a record" T-LABEL
   RUN-AT-TURN TTRUE ;

: CASE-QUOT-FETCH ( -- )
   s" nor does a fetch through the ^t a quotation yields" T-LABEL
   ARM
   [: s" : STORED-R39 ( -- n ) [: STORED:TA ;] STORED:Q-FETCH ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"token\":\"STORED:Q-FETCH\"" MISMATCH-AT
   s" `stored:turn` is 2 cells" HAS?
   DISARM ;

: CASE-ELEM ( -- )
   s" a cast's stored variable takes n, r, u8, ^u8 and a record" T-LABEL
   ELEM-N TTRUE  ELEM-R TTRUE  ELEM-U8 TTRUE  ELEM-PTR TTRUE  ELEM-TURN TTRUE ;

\ The rejection is the code the string names, at the call of STORED:AT.
: CAST-AT ( str -- )
   HAS?  S\" \"token\":\"STORED:AT\"" HAS? ;

: CASE-ELEM-LINEAR ( -- )
   s" nor a type that may hold a linear value, through a generic word" T-LABEL
   ARM
   [: s" : STORED-R12 ( ^u8 -- ^stored-type-lin ) STORED:AT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" CAST-AT
   DISARM
   \ The stored kind rejects lrec before the cast does, as it does in CASE-LINEAR.
   ARM
   [: s" : STORED-R13 ( ^u8 -- ^STORED:lrec ) STORED:AT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" CAST-AT
   DISARM ;

: CASE-ELEM-CLASS ( -- )
   s" nor an atom or a width" T-LABEL
   ARM
   [: s" : STORED-R14 ( ^u8 -- ^xt ) STORED:AT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-CLASS\"" CAST-AT
   DISARM
   ARM
   [: s" : STORED-R15 ( ^u8 -- ^width<n> ) STORED:AT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-CLASS\"" CAST-AT
   DISARM ;

: CASE-IS-STORED ( -- )
   s" is keeps a cast's stored-type restriction" T-LABEL
   ARM
   [: s" : STORED-QC1 ( -- ) [: STORED:QC-AT ;] is STORED:QC-D ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   DISARM
   [: s" : STORED-QC2 ( -- ) [: STORED:QC-ANY ;] is STORED:QC-D ;" evaluate-closed ;]
      0 TTHROWSQ ;

256 constant RC-CAP
RC-CAP BUFFER: RC-SRC
variable RC-LEN

\ The texts below are joined from pieces that each fit a line; RC-CAP holds
\ the longest.
: RC+ ( str -- )
   {: s:str :}
   s STR:DATA  RC-SRC RC-LEN @ +  s STR:LEN BYTE-COPY
   RC-LEN @ s STR:LEN + RC-LEN ! ;

\ A word in RC-CAST whose recursive call's instance of t the step word binds,
\ before the body hands t to the cast >ELEM.
: RC-RECURSE$ ( str str -- str )
   {: ns:str ss:str :}
   0 RC-LEN !
   s" package RC-CAST : " RC+  ns RC+
   s"  ( ^u8 n -- ^t ) 0 <> IF dup 0 RECURSE " RC+  ss RC+
   s"  THEN >ELEM ; ;package" RC+
   RC-SRC RC-LEN @ >str ;

: RC-OTHER$ ( -- str )
   0 RC-LEN !
   s" : RC-OTHER ( ^t n -- ^t ) dup 0 = IF drop EXIT THEN " RC+
   s" drop RC-CAST:NV 0 RECURSE drop ;" RC+
   RC-SRC RC-LEN @ >str ;

: CASE-RC-LINEAR ( -- )
   s" a recursive call meets the restriction the body adds later" T-LABEL
   ARM
   [: s" RC-FORGE" s" TOK-STEP" RC-RECURSE$ evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   S\" \"token\":\"RECURSE\"" HAS?
   DISARM
   [: s" RC-KEEP" s" N-STEP" RC-RECURSE$ evaluate-closed ;] 0 TTHROWSQ ;

: CASE-RC-OTHER ( -- )
   s" a recursive call at another instance the body leaves free" T-LABEL
   [: RC-OTHER$ evaluate-closed ;] 0 TTHROWSQ ;

: CASE-ELEM-ROWS ( -- )
   s" nor a quotation whose rows end in different tails" T-LABEL
   ARM
   [: s" : STORED-R16 ( ^u8 -- ^[ R -- S ] ) STORED:AT ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R17 ( ^u8 -- n ) STORED:AT @ STORED:RUN-Q ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   DISARM
   ARM
   [: s" : STORED-R18 ( -- ) [: STORED:AT ;] is STORED:QR-D ;" evaluate-closed ;]
      70 TTHROWSQ
   S\" \"code\":\"E-CAST-LINEAR\"" HAS?
   DISARM
   [: s" : STORED-QOK1 ( ^u8 -- ^[ -- n ] ) STORED:AT ;" evaluate-closed ;]
      0 TTHROWSQ
   [: s" : STORED-QOK2 ( ^u8 -- ) STORED:AT [: 42 ;] swap ! ;" evaluate-closed ;]
      0 TTHROWSQ ;

: CASE-CTOR-TRUSTED ( -- )
   s" a rejected TRUSTED: body's constructor takes the width its consumer names" T-LABEL
   s" TRUSTED: STORED-T1 ( -- option<str> ) OPTION:NONE true 1 + drop ;"
      TEST-EVAL:RC 0 T=
   s" : STORED-T1R ( -- n n n ) 55 77 STORED-T1 STORED:OPT-STR-N ;"
      TEST-EVAL:RC 0 T=
   s" STORED-T1R 10 * + 100 * +" TEST-EVAL:N 8755 T= ;

: CASE-STACK-OPEN ( -- )
   s" a stack word that moves, copies or drops an open width leaves it open" T-LABEL
   s" : STORED-SW1 ( -- n ) 7 OPTION:NONE drop ;" TEST-EVAL:RC 0 T=
   s" STORED-SW1" TEST-EVAL:N 7 T=
   s" : STORED-SW2 ( -- n n ) 8 OPTION:NONE 3 nip ;" TEST-EVAL:RC 0 T=
   s" STORED-SW2 10 * +" TEST-EVAL:N 38 T=
   s" : STORED-SW3 ( -- n ) 8 5 RESULT:OK drop 1 + ;" TEST-EVAL:RC 0 T=
   s" STORED-SW3" TEST-EVAL:N 9 T=
   s" : STORED-SW4 ( -- n ) 9 OPTION:NONE OPTION:NONE 2drop ;" TEST-EVAL:RC 0 T=
   s" STORED-SW4" TEST-EVAL:N 9 T=
   s" : STORED-SW5 ( -- n ) 2 5 RESULT:OK dup drop drop ;" TEST-EVAL:RC 0 T=
   s" STORED-SW5" TEST-EVAL:N 2 T=
   s" the consumer after the stack word decides the width it moved" T-LABEL
   s" : STORED-SW6 ( -- n ) 40 OPTION:NONE dup drop {: o:option<str> :} o STORED:OPT-STR-N + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW6" TEST-EVAL:N 41 T=
   s" : STORED-SW7 ( -- n ) 50 OPTION:NONE 3 swap {: k:n o:option<str> :} o STORED:OPT-STR-N k + + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW7" TEST-EVAL:N 54 T=
   s" : STORED-SW8 ( -- n ) 70 OPTION:NONE >r 3 r> {: k:n o:option<str> :} o STORED:OPT-STR-N k + + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW8" TEST-EVAL:N 74 T=
   s" : STORED-SW10 ( -- n ) OPTION:NONE 3 over {: a:option<str> k:n b:option<str> :} a STORED:OPT-STR-N b STORED:OPT-STR-N 10 * + k 100 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW10" TEST-EVAL:N 311 T=
   s" : STORED-SW11 ( -- n ) OPTION:NONE 3 4 rot {: k:n j:n o:option<str> :} o STORED:OPT-STR-N k 10 * + j 100 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW11" TEST-EVAL:N 431 T=
   s" : STORED-SW12 ( -- n ) 3 OPTION:NONE tuck {: a:option<str> k:n b:option<str> :} a STORED:OPT-STR-N b STORED:OPT-STR-N 10 * + k 100 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW12" TEST-EVAL:N 311 T=
   s" : STORED-SW13 ( -- n ) OPTION:NONE 3 4 5 2swap {: j:n k:n o:option<str> m:n :} o STORED:OPT-STR-N j 10 * + k 100 * + m 1000 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW13" TEST-EVAL:N 3541 T=
   s" : STORED-SW14 ( -- n ) OPTION:NONE 3 4 5 2over {: a:option<str> k:n j:n m:n b:option<str> q:n :} a STORED:OPT-STR-N b STORED:OPT-STR-N 10 * + k 100 * + q 1000 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW14" TEST-EVAL:N 3311 T=
   s" : STORED-SW15 ( -- n ) OPTION:NONE 3 2dup {: a:option<str> k:n b:option<str> j:n :} a STORED:OPT-STR-N b STORED:OPT-STR-N 10 * + k 100 * + j 1000 * + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW15" TEST-EVAL:N 3311 T=
   s" : STORED-SW16 ( -- n ) 40 OPTION:NONE >r r@ r> {: a:option<str> b:option<str> :} a STORED:OPT-STR-N b STORED:OPT-STR-N 10 * + + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW16" TEST-EVAL:N 51 T=
   s" : STORED-SW20 ( -- n ) 40 OPTION:NONE 3 2>r 2r@ 2r> {: a:option<str> j:n b:option<str> k:n :} a STORED:OPT-STR-N b STORED:OPT-STR-N 10 * + j 100 * + k 1000 * + + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW20" TEST-EVAL:N 3351 T=
   s" a quotation that moves or drops an open width leaves it open" T-LABEL
   s" : STORED-SW21 ( -- n n ) 50 OPTION:NONE 3 [: swap ;] execute {: k:n o:option<str> :} k ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW21 swap 10 * +" TEST-EVAL:N 503 T=
   s" : STORED-SW22 ( -- n ) 7 OPTION:NONE [: drop ;] execute ;" TEST-EVAL:RC 0 T=
   s" STORED-SW22" TEST-EVAL:N 7 T=
   s" an open width moves beside a closed wide value" T-LABEL
   S\" : STORED-SW9 ( -- n ) 60 s\" abcd\" OPTION:SOME OPTION:NONE swap {: a:option<str> b:option<str> :} a STORED:OPT-STR-N 10 * b STORED:OPT-STR-N + + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW9" TEST-EVAL:N 74 T=
   s" a width nothing decides is one cell; a consumer decides one after the construction" T-LABEL
   s" : STORED-SW17 ( -- n ) 5 OPTION:NONE RESULT:OK drop ;" TEST-EVAL:RC 0 T=
   s" STORED-SW17" TEST-EVAL:N 5 T=
   s" : STORED-SW18 ( -- n ) 5 OPTION:NONE OPTION:SOME drop ;" TEST-EVAL:RC 0 T=
   s" STORED-SW18" TEST-EVAL:N 5 T=
   s" : STORED-SW19 ( -- n ) 5 OPTION:NONE RESULT:ERR {: r:result<n,option<str>> :} r MATCH result ok OF ENDOF err OF STORED:OPT-STR-N 7 * ENDOF ;MATCH + ;"
      TEST-EVAL:RC 0 T=
   s" STORED-SW19" TEST-EVAL:N 12 T= ;

public

\ A generic word that passes the cast's stored variable on to its caller.
: AT ( ^u8 -- ^a ) >ELEM ;

: RUN ( -- )
   T-RESET
   CASE-PASS
   CASE-POINTER
   CASE-HELD
   CASE-HELD-SPAN
   CASE-HELD-TOP
   CASE-HELD-SIZE
   CASE-ONE-CELL-MEMBER
   CASE-ONE-CELL-FETCH
   CASE-ONE-CELL-ENUM
   CASE-NULL
   CASE-POINTER-KINDS
   CASE-SUB-KINDS
   CASE-SUB-NAMES
   CASE-SUB-HELP
   CASE-SUB-FRESH
   CASE-ADD-KINDS
   CASE-LOCAL
   CASE-OLD-STEP
   CASE-READ
   CASE-POKE
   CASE-STEP
   CASE-VIA
   CASE-VIA2
   CASE-RECURSE
   CASE-WIDTH-SLOT
   CASE-LINEAR
   CASE-OPEN
   CASE-CTOR-STORED
   CASE-CTOR-USE
   CASE-CTOR-NONE
   CASE-CTOR-CELL
   CASE-CTOR-PRODUCT
   CASE-CTOR-UNMAKE
   CASE-CTOR-MOVED
   CASE-CTOR-WIDTH
   CASE-CTOR-STORE
   CASE-CTOR-TWO
   CASE-CTOR-OTHER
   CASE-CTOR-ARMS
   CASE-CTOR-OPEN-PAY
   CASE-CTOR-NESTED
   CASE-CTOR-MEET
   CASE-CTOR-HELD
   CASE-OPEN-RUN
   CASE-OPEN-LINEAR
   CASE-OPEN-MEMORY
   CASE-QUOT-FIELD
   CASE-QUOT-ROW
   CASE-QUOT-PTR
   CASE-QUOT-FETCH
   CASE-ELEM
   CASE-ELEM-LINEAR
   CASE-ELEM-CLASS
   CASE-IS-STORED
   CASE-RC-LINEAR
   CASE-RC-OTHER
   CASE-ELEM-ROWS
   CASE-CTOR-TRUSTED
   CASE-STACK-OPEN
   T-REPORT ;

;package

STORED:RUN
