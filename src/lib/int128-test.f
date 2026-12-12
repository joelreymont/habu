\ int128-test.f - INT128's products, sums, comparisons and floored divisions
\ at the edges of a cell and of 128 bits, products and quotients against
\ BIGNUM on their magnitudes; an int128 in a STRUCTURE field and in a VEC.
\ Run: bin/hb --load src/lib/int128-test.f

require src/lib/test/assert.f
require src/lib/bignum.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/int128.f

package INT128-TEST
using INT128

create NUM-BUF 8 BIGNUM:BYTES allot
create DEN-BUF 8 BIGNUM:BYTES allot
create WANT-BUF 8 BIGNUM:BYTES allot
create WORK-BUF 8 BIGNUM:BYTES allot
: NUM ( -- ^n ) NUM-BUF CELL-VIEW ;
: DEN ( -- ^n ) DEN-BUF CELL-VIEW ;
: WANT ( -- ^n ) WANT-BUF CELL-VIEW ;
: WORK ( -- ^n ) WORK-BUF CELL-VIEW ;

: MIN-CELL ( -- n ) 1 63 lshift ;
: MAX-CELL ( -- n ) MIN-CELL 1- ;
: 2^64 ( -- int128 ) 1 32 lshift dup M* ;

: TWICE ( int128 -- int128 )
   {: w:int128 :}
   w w SUM ;

\ big's value modulo 2^128: its high 64 bits times 2^62, doubled twice,
\ plus its low 64 bits read unsigned.
: >WIDE ( ^n -- int128 )
   {: big:^ :}
   big BIGNUM:CELL {: low:n :}
   64 big BIGNUM:SHR drop
   big BIGNUM:CELL 1 62 lshift M* TWICE TWICE
   low FROM SUM
   low 0< if 2^64 SUM then ;

\ A cell's magnitude into big; MIN-CELL's, 2^63, is the cell read unsigned.
: MAGNITUDE ( n ^n -- )
   {: v:n big:^ :}
   8 big BIGNUM:INIT
   v 0< if v negate else v then big BIGNUM:SET ;

: FRESH ( n ^n -- )
   {: v:n big:^ :}
   8 big BIGNUM:INIT  v big BIGNUM:SET ;

\ w is big, negated when neg.
: EQUALS ( int128 bool ^n -- )
   {: w:int128 neg:bool big:^ :}
   big >WIDE  neg if NEG then  w COMPARE 0 T= ;

: SIGNS-DIFFER? ( n n -- bool ) 0< bool>n swap 0< bool>n <> ;

\ a M* b against |a| |b| in BIGNUM.
: PRODUCT-IS ( n n -- )
   {: a:n b:n :}
   a NUM MAGNITUDE  b DEN MAGNITUDE  8 WANT BIGNUM:INIT
   NUM DEN WANT BIGNUM:PRODUCT
   a b M*  a b SIGNS-DIFFER?  WANT EQUALS ;

: PRODUCT-CASES ( -- )
   s" M*: MIN * MIN" T-LABEL  MIN-CELL MIN-CELL PRODUCT-IS
   s" M*: MAX * MIN" T-LABEL  MAX-CELL MIN-CELL PRODUCT-IS
   s" M*: MIN * MAX" T-LABEL  MIN-CELL MAX-CELL PRODUCT-IS
   s" M*: MAX * MAX" T-LABEL  MAX-CELL MAX-CELL PRODUCT-IS
   s" M*: -1 * -1" T-LABEL  -1 -1 PRODUCT-IS
   s" M*: 2^62 * 2^62" T-LABEL
   1 62 lshift 1 62 lshift PRODUCT-IS
   s" M*: -3 * MAX" T-LABEL  -3 MAX-CELL PRODUCT-IS
   s" M*: 0 * MIN" T-LABEL  0 MIN-CELL PRODUCT-IS
   s" M*: halves carry, $FFFFFFFF * $1FFFFFFFF" T-LABEL
   $FFFFFFFF $1FFFFFFFF PRODUCT-IS ;

: NARROW-CASES ( -- )
   s" NARROW: of FROM" T-LABEL
   -5 FROM NARROW -5 T=  MIN-CELL FROM NARROW MIN-CELL T=
   s" NARROW: of products that fit" T-LABEL
   1 31 lshift dup M* NARROW 1 62 lshift T=
   -3 1 40 lshift M* NARROW -3 1 40 lshift * T= ;

\ WANT is 2^64 - 1, then 2^64.
: ALL-ONES ( -- ) -1 WANT FRESH ;
: 2^64-BIG ( -- ) 1 WANT FRESH  64 WANT BIGNUM:SHL ;

: SUM-CASES ( -- )
   s" DIFF: 2^64 - 1 borrows from the high cell" T-LABEL
   ALL-ONES  2^64 1 FROM DIFF false WANT EQUALS
   s" SUM: 2^64 - 1 + 1 carries into the high cell" T-LABEL
   2^64-BIG  2^64 1 FROM DIFF 1 FROM SUM false WANT EQUALS
   s" SUM: MIN + MIN carries below the cell" T-LABEL
   2^64-BIG  MIN-CELL FROM MIN-CELL FROM SUM true WANT EQUALS
   s" SUM: -2^64 + 1 carries back" T-LABEL
   ALL-ONES  2^64 NEG 1 FROM SUM true WANT EQUALS
   s" SUM: -1 + 1" T-LABEL
   -1 FROM 1 FROM SUM 0 FROM COMPARE 0 T=
   s" SUM: 2^126 + 2^126 wraps to the most negative" T-LABEL
   MIN-CELL dup M* TWICE {: least:int128 :}
   least MIN-CELL FROM COMPARE -1 T=
   least NEG least COMPARE 0 T= ;

\ a COMPARE b both ways.
: ORDERS ( int128 int128 n -- )
   {: a:int128 b:int128 want:n :}
   a b COMPARE want T=  b a COMPARE want negate T= ;

: COMPARE-CASES ( -- )
   s" COMPARE: across signs" T-LABEL
   -1 FROM 1 FROM -1 ORDERS
   MIN-CELL FROM MAX-CELL FROM -1 ORDERS
   s" COMPARE: equal" T-LABEL  2^64 2^64 0 ORDERS
   s" COMPARE: across the high cell" T-LABEL
   2^64 MAX-CELL FROM 1 ORDERS
   MIN-CELL FROM  2^64 NEG 1 FROM DIFF  1 ORDERS
   s" COMPARE: the low cell read unsigned" T-LABEL
   2^64 MIN-CELL FROM NEG SUM  2^64 1 FROM SUM  1 ORDERS
   MIN-CELL FROM 2^64 NEG 1 ORDERS ;

\ w FM/MOD d against NUM / d in BIGNUM, NUM holding |w| and neg w's
\ sign: a negative w with a remainder r takes -(q + 1) and d - r.
: DIVIDES ( int128 n bool -- )
   {: w:int128 d:n neg:bool :}
   d DEN FRESH  0 WANT FRESH  0 WORK FRESH
   NUM DEN WANT WORK BIGNUM:DIVIDE drop
   NUM BIGNUM:CELL {: rest:n :}
   w d FM/MOD {: r:n q:int128 :}
   neg rest 0<> and if 1 WANT BIGNUM:ADD  d rest - else rest then
   r T=  q neg WANT EQUALS ;

\ NUM is |a b|, and so is a b M*'s magnitude.
: NUM-PRODUCT ( n n -- )
   {: a:n b:n :}
   a WANT MAGNITUDE  b DEN MAGNITUDE  8 NUM BIGNUM:INIT
   WANT DEN NUM BIGNUM:PRODUCT ;

: DIVIDE-CASES ( -- )
   s" FM/MOD: -7 by 2 floors" T-LABEL
   -7 FROM 2 FM/MOD {: r:n q:int128 :}
   r 1 T=  q -4 FROM COMPARE 0 T=
   s" FM/MOD: -8 by 2, no remainder" T-LABEL
   8 1 NUM-PRODUCT  -8 FROM 2 true DIVIDES
   s" FM/MOD: MAX * MAX by 3, the quotient wide" T-LABEL
   MAX-CELL dup NUM-PRODUCT  MAX-CELL dup M* 3 false DIVIDES
   s" FM/MOD: -(MAX * MAX) by 7 floors a wide quotient" T-LABEL
   MAX-CELL dup NUM-PRODUCT  MAX-CELL dup M* NEG 7 true DIVIDES
   s" FM/MOD: 2^126 by MAX, a quotient past MAX" T-LABEL
   MIN-CELL dup NUM-PRODUCT  MIN-CELL dup M* MAX-CELL false DIVIDES
   s" FM/MOD: -2^126 - 5 by 2^40" T-LABEL
   MIN-CELL dup NUM-PRODUCT  5 NUM BIGNUM:ADD
   MIN-CELL dup M* 5 FROM SUM NEG  1 40 lshift true DIVIDES ;

\ -2^127, the most negative, whose magnitude is itself read unsigned.
: LEAST ( -- int128 ) MIN-CELL dup M* TWICE ;
: LEAST-NUM ( -- ) 1 NUM FRESH  127 NUM BIGNUM:SHL ;

: LEAST-CASES ( -- )
   s" FM/MOD: the most negative by 1" T-LABEL
   LEAST-NUM  LEAST 1 true DIVIDES
   s" FM/MOD: the most negative by 3" T-LABEL
   LEAST-NUM  LEAST 3 true DIVIDES ;

STRUCTURE tally FIELD count n FIELD total INT128:int128 ;STRUCTURE
TYPED-VARIABLE KEPT tally

: FIELD-CASES ( -- )
   s" int128: a STRUCTURE field keeps its value" T-LABEL
   MIN-CELL MAX-CELL M* {: w:int128 :}
   7 w TALLY-MAKE KEPT !
   KEPT @ TALLY-UNMAKE {: n:n v:int128 :}
   n 7 T=  v w COMPARE 0 T= ;

: HOLDS ( ^VEC:vector<int128> n int128 -- )
   {: v:^ at:n w:int128 :}
   v at VEC:AT @ w COMPARE 0 T= ;

: VEC-CASES ( -- )
   s" int128: VEC elements keep their values" T-LABEL
   HEAP:ALLOCATOR 2 [type] INT128:int128 VEC:NEW {: v:^ :}
   MAX-CELL dup M* v 0 VEC:AT !
   v VEC:PUSH {: pushed:^ :}  LEAST pushed !
   v VEC:COUNT 3 T=
   v 0 MAX-CELL dup M* HOLDS
   v 1 0 FROM HOLDS
   v 2 LEAST HOLDS
   v VEC:DELETE ;

public

: RUN ( -- )
   PRODUCT-CASES NARROW-CASES SUM-CASES COMPARE-CASES
   DIVIDE-CASES LEAST-CASES FIELD-CASES VEC-CASES ;

;using
;package

INT128-TEST:RUN
T-REPORT
