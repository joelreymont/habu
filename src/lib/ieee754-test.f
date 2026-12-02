\ ieee754-test.f - focused IEEE-754 bit and rounding tests.

require src/lib/test/assert.f
require src/lib/ieee754.f
require src/lib/property.f

package IEEE754-TEST
private

: NEGATIVE-SHIFT ( -- )
   1 -1 IEEE754:ROUND-SHIFT-EVEN drop ;
: NEGATIVE-SIGNIFICAND ( -- )
   -1 1 IEEE754:ROUND-SHIFT-EVEN drop ;

: BIT-CASTS ( -- )
   1.0 IEEE754:F64>BITS $3FF0000000000000 T=
   $BFF8000000000000 IEEE754:BITS>F64 IEEE754:F64>BITS
      $BFF8000000000000 T=
   $8000000000000000 IEEE754:BITS>F64 IEEE754:F64>BITS
      $8000000000000000 T=
   $7FF8000000001234 IEEE754:BITS>F64 IEEE754:F64>BITS
      $7FF8000000001234 T= ;

: TIE-BITS ( n n -- n )
   {: k:n form:n :}
   1 k 1- lshift {: half:n :}
   form 1 = if 0 exit then
   form 2 = if half 1- exit then
   form 3 = if half exit then
   form 4 = if half 1+ exit then
   -1 ;

: DRAW-SIG ( -- n )
   2 PROP:RND% 62 lshift
   PROP:RND 31 lshift or  PROP:RND or ;

\ Sets the low k bits to zero, a tie, one off a tie or all ones; form 0
\ keeps the drawn bits.
: SHAPE ( n n -- n )
   {: sig:n k:n :}
   6 PROP:RND% {: form:n :}
   form 0=  k 0= or  k 63 > or if sig exit then
   1 k lshift 1- {: low:n :}
   sig low invert and  k form TIE-BITS low and  or ;

\ |sig - r*2^k| <= 2^(k-1), equal only for an even r. r <= 2^(63-k)
\ keeps r*2^k in 64 bits, so the cell difference is exact.
: NEAREST? ( n n n -- bool )
   {: sig:n k:n r:n :}
   1 k 1- lshift {: half:n :}
   r 0<  r 1 63 k - lshift >  or if false exit then
   sig r k lshift - {: diff:n :}
   diff half >  diff half negate <  or if false exit then
   diff half =  diff half negate =  or 0=  r 1 and 0=  or ;

: ROUND-OK? ( -- bool )
   71 PROP:RND% {: k:n :}
   DRAW-SIG k SHAPE {: sig:n :}
   s" sig " sig PROP:NOTE-N  s" k " k PROP:NOTE-N
   sig k IEEE754:ROUND-SHIFT-EVEN {: r:n :}
   s" r " r PROP:NOTE-N
   k 0= if r sig = exit then
   k 63 > if r 0= exit then
   sig k r NEAREST? ;

2000 constant ROUND-CASES
TYPED-VARIABLE ROUND-RUN PROP:config

: ROUNDING ( -- )
   ROUND-CASES ROUND-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED ROUND-RUN PROP-CONFIG:SEED !
   s" ROUND-SHIFT-EVEN rounds to nearest, ties to even" T-LABEL
   ROUND-RUN [: ROUND-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   [: NEGATIVE-SHIFT ;] IEEE754:E-ROUND-DOMAIN TTHROWSQ
   [: NEGATIVE-SIGNIFICAND ;] IEEE754:E-ROUND-DOMAIN TTHROWSQ ;

public

: RUN ( -- )
   T-RESET
   BIT-CASTS
   ROUNDING
   T-REPORT ;

;package

IEEE754-TEST:RUN
