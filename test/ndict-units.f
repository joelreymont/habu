\ ndict-units.f - where each code unit of a record starts (NDICT:UNITS-AT): the
\ image's records, a runtime definition's body and quotations, a `does>`
\ companion, the register shape a trailer records (NDICT:UNIT-SHAPE), and a word
\ with an entry unit run directly, by xt and through a deferred word.

require src/lib/test/assert.f
require src/compiler/native/dict.f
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

: NDU-PAIR ( n n -- n ) + ;
ndict@ 1- constant PAIR-IDX

: NDU-WIDE ( n n n n n n n n -- n n n n n n n n ) ;
ndict@ 1- constant WIDE-IDX

\ CALL-COPY-MAX (src/habu/t0.f) call steps: their bytes fit STEPS-FIT?'s 255.
: NDU-K ( n -- n ) 1+ ; keep-call
: NDU-W20 ( n -- n )
   NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K
   NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K NDU-K ;
ndict@ 1- constant W20-IDX

\ CALL-COPY-MAX steps, a compare with a literal, or with a copy word's, one
\ step as `0=` is.
: NDU-NONE ( -- n ) 0 ;
: NDU-CMP ( n n -- n bool ) {: t:n :}
   NDU-K 1+ t 0=  t 0= and  t 0= and  t 0= and  t 0 = and  t NDU-NONE = and ;
ndict@ 1- constant CMP-IDX

TRUSTED: NDU-TRUSTED ( -- [ n -- n ] ) [: 1+ ;] ;
ndict@ 1- constant TRUSTED-IDX

\ n!, recursing from the body and from a quotation, each a call of unit 1.
: NDU-FACT ( n -- n )
   dup 2 < if drop 1 exit then
   dup 1 - recurse * ;
ndict@ 1- constant FACT-IDX

: NDU-FACTQ ( n -- n )
   dup 2 < if drop 1 exit then
   dup 1 - [: recurse ;] execute * ;

defer NDU-DEFERRED ( n n -- n )
: NDU-AIM ( -- ) ['] NDU-PAIR is NDU-DEFERRED ;
: NDU-CALLS ( n -- n ) 1 NDU-PAIR NDU-FACT ;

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
   u UNITS-MORE 3 T=
   NDU-QUOTES XT>N {: two:n :} XT>N {: one:n :}
   u 1 UNIT-START one T=
   u 2 UNIT-START two T=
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

\ Record idx's trailer passes n cells in and m out, none a float.
: SHAPE= ( n n n -- ) {: idx:n n:n m:n :}
   idx XREF-REC UNITS-AT UNIT-SHAPE {: in:n out:n :}
   in  n 0 PASS-VALUE T=  out  m 0 PASS-VALUE T= ;

: SHAPE ( -- )
   PAIR-IDX XREF-REC UNITS-AT UNITS-MORE 1 T=
   PAIR-IDX DECODES? TTRUE
   PAIR-IDX 2 1 SHAPE=
   WIDE-IDX 7 7 SHAPE=
   QUOTES-IDX 0 2 SHAPE=
   TRUSTED-IDX XREF-REC UNITS-AT UNITS-MORE 1 T=
   TRUSTED-IDX 0 0 SHAPE=
   CLAUSE-IDX 1 - 0 0 SHAPE= ;

\ Call steps are short enough that a word holding as many as a copy word may
\ stays one.
: CALL-STEPS ( -- )
   W20-IDX XREF-REC COPY? TTRUE
   0 NDU-W20 20 T= ;

: LIT-STEPS ( -- )
   CMP-IDX XREF-REC COPY? TTRUE
   5 0 NDU-CMP TTRUE 7 T=
   5 1 NDU-CMP TFALSE 7 T= ;

\ A word with an entry unit gives the same results however it is entered.
: ENTRIES ( -- )
   FACT-IDX 1 1 SHAPE=
   3 4 NDU-PAIR 7 T=
   3 4 ['] NDU-PAIR execute 7 T=
   NDU-AIM  3 4 NDU-DEFERRED 7 T=
   5 NDU-FACT 120 T=
   5 ['] NDU-FACT execute 120 T=
   5 NDU-FACTQ 120 T=
   4 NDU-CALLS 120 T= ;

: RUN ( -- )
   T-RESET
   s" every image record's units ascend below its trailer" T-LABEL BAKED-RECORDS T-NEXT
   s" a definition's units start at its body and quotations" T-LABEL QUOTATIONS T-NEXT
   s" a does> definer and its companion share one trailer" T-LABEL COMPANION T-NEXT
   s" a trailer records a word's register shape" T-LABEL SHAPE T-NEXT
   s" a word runs alike called, executed and deferred" T-LABEL ENTRIES T-NEXT
   s" a word of CALL-COPY-MAX call steps is a copy word" T-LABEL CALL-STEPS T-NEXT
   s" a compare with a literal is one step, as `0=` is" T-LABEL LIT-STEPS T-NEXT
   T-REPORT ;

' RUN
;using
;package
execute
