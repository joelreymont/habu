\ ndict-units.f - where each code unit of a record starts (NDICT:UNITS-AT): the
\ image's records, a runtime definition's quotations, a `does>` companion and
\ the register shape NPUB:SHAPE! gives a trailer (NDICT:UNIT-SHAPE).

require src/lib/test/assert.f
require src/compiler/native/dict.f
require src/compiler/native/publish.f
require src/habu/xref.f

package NDICT-UNITS-TEST
using NDICT

ndict@ constant BAKED

CAST: XT>N ( [ n -- n ] -- n )

: NDU-QUOTES ( -- [ n -- n ] [ n -- n ] ) [: 1+ ;] [: 2 * ;] ;
ndict@ 1- constant QUOTES-IDX

: NDU-MAKER ( n -- ) create , does> ( -- n ) @ ;
ndict@ 1- constant CLAUSE-IDX

: STARTS-ASCEND? ( n n -- bool ) {: u:n k:n :}
   k 1 ?do
      u i UNIT-START  u i 1 - UNIT-START  <= if false unloop exit then
   loop
   u k 1 - UNIT-START u < ;

: OWN-START? ( n n n -- bool ) {: s:n u:n k:n :}
   s u 0 UNIT-START < if true exit then
   k 0 ?do  u i UNIT-START s = if true unloop exit then  loop
   false ;

\ Whether record idx's starts ascend below its trailer, its own start the
\ first unit's or one of theirs.
: DECODES? ( n -- bool ) {: idx:n :}
   idx XREF-REC {: rec:^ :}
   rec UNITS-AT {: u:n :}
   u UNITS-MORE {: k:n :}
   k 1 < if false exit then
   u k STARTS-ASCEND? 0= if false exit then
   rec XREF-START u k OWN-START? ;

\ A two-unit word published with the shape 3 2.
3 2 NPUB:SHAPE!
: NDU-SHAPED ( -- [ n -- n ] ) [: 1+ ;] ;
ndict@ 1- constant SHAPED-IDX

variable UNITS-SEEN

: BAKED-RECORDS ( -- )
   0 UNITS-SEEN !
   BAKED 0 ?do
      i XREF-REC UNITS-AT 0<> if
         1 UNITS-SEEN +!
         i DECODES? TTRUE
      then
   loop
   UNITS-SEEN @ 0 > TTRUE ;

: QUOTATIONS ( -- )
   QUOTES-IDX XREF-REC UNITS-AT {: u:n :}
   u 0<> TTRUE
   u UNITS-MORE 2 T=
   NDU-QUOTES XT>N {: two:n :} XT>N {: one:n :}
   u 0 UNIT-START one T=
   u 1 UNIT-START two T=
   QUOTES-IDX DECODES? TTRUE ;

: COMPANION ( -- )
   CLAUSE-IDX XREF-REC {: clause:^ :}
   CLAUSE-IDX 1 - XREF-REC UNITS-AT {: u:n :}
   u 0<> TTRUE
   clause UNITS-AT u T=
   u UNITS-MORE 1 T=
   u 0 UNIT-START  clause XREF-START T=
   CLAUSE-IDX 1 - DECODES? TTRUE
   CLAUSE-IDX DECODES? TTRUE ;

: SHAPE ( -- )
   SHAPED-IDX XREF-REC UNITS-AT {: u:n :}
   u 0<> TTRUE
   u UNITS-MORE 1 T=
   u UNIT-SHAPE {: n:n m:n :}
   n 3 T=  m 2 T=
   QUOTES-IDX XREF-REC UNITS-AT UNIT-SHAPE {: n0:n m0:n :}
   n0 0 T=  m0 0 T=
   0 UNIT-SHAPE {: n1:n m1:n :}
   n1 0 T=  m1 0 T=
   SHAPED-IDX DECODES? TTRUE ;

: RUN ( -- )
   T-RESET
   s" every image record's units ascend below its trailer" T-LABEL BAKED-RECORDS T-NEXT
   s" a definition's units start at its quotations" T-LABEL QUOTATIONS T-NEXT
   s" a does> definer and its companion share one trailer" T-LABEL COMPANION T-NEXT
   s" a trailer keeps the shape published with it" T-LABEL SHAPE T-NEXT
   T-REPORT ;

' RUN
;using
;package
execute
