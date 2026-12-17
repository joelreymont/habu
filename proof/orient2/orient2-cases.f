\ orient2-cases.f - PREDICATES:ORIENT2 and its filter, run in the engine on
\ generated inputs for Check.lean, which compares every answer with the sign
\ of the exact determinant: package ORIENT2-CASES.
\ The first line is the FPU's mode: fpu, then 2^-1074 times 4, which flushing
\ subnormals to zero would make zero, and 1 + 3 2^-54 and -1 - 3 2^-54,
\ which only rounding to nearest makes 1 + 2^-52 and its negation.
\ Then one line a case: ax ay bx by cx cy as 16 hex digits of their binary64
\ bits; the filter's answer, + or - when it decides and ? when it leaves the
\ case to the exact path; ORIENT2's, 1, 0 or -1, or T when it throws
\ FMATH:E-DOMAIN.
\ Last, the line end, written only once every case has run.
\ The cases, from a fixed seed: neutral points; points rounded onto a line,
\ moved up to 3 ulps and scaled by 2^-1100 to 2^960, so that differences
\ and products are exact, rounded, subnormal or zero; Kettner's grid of
\ (0.5 + i 2^-53, 0.5 + j 2^-53) against (12, 12) and (24, 24); integer
\ multiples of 2^-1074 on a line, a coordinate sometimes moved a unit; every
\ choice of the six coordinates from +0, -0, 2^-1074, -2^-1022, 1, -1, the
\ greatest double and its negation; points near 2^1023 on a line, whose
\ differences or products overflow; and neutral cases with infinities and
\ NaNs.

require src/lib/predicates.f
require src/lib/ieee754.f
require src/lib/fmath.f
require src/lib/fmt.f

package ORIENT2-CASES

public
EXPORT PREDICATES:ORIENT-FILTER

private

\ splitmix64.
variable STATE
: NEXT ( -- n )
   STATE @ $9E3779B97F4A7C15 + dup STATE ! {: z:n :}
   z z 30 rshift xor $BF58476D1CE4E5B9 * {: y:n :}
   y y 27 rshift xor $94D049BB133111EB * {: w:n :}
   w w 31 rshift xor ;
\ In [0, n) and [lo, hi].
: BELOW ( n -- n ) NEXT 1 rshift swap mod ;
: BETWEEN ( n n -- n ) {: lo:n hi:n :} hi lo - 1+ BELOW lo + ;

: BITS ( n -- r ) IEEE754:BITS>F64 ;
\ 2^e, e in [-1022, 1023].
: POW2 ( n -- r ) 1023 + 52 lshift BITS ;
\ x 2^n rounded, n in [-2044, 2046].
: SCALE ( r n -- r )
   {: x:r n:n :}
   n 2 / {: h:n :}
   x h POW2 f* n h - POW2 f* ;
: SIGNED ( r -- r ) 2 BELOW 0= if fnegate then ;
\ A signed 53-bit significand times 2^e, e in [lo, hi].
: DYADIC ( n n -- r )
   BETWEEN {: e:n :}
   1 52 lshift BELOW 1 52 lshift or s>f e 52 - SCALE SIGNED ;
\ x moved k ulps away from zero, toward it for k < 0, staying finite.
: NUDGE ( r n -- r )
   {: x:r k:n :}
   x IEEE754:F64>BITS {: bits:n :}
   bits $7FFFFFFFFFFFFFFF and k + 0 max $7FEFFFFFFFFFFFFF min {: mag:n :}
   bits $8000000000000000 and mag or BITS ;
: MOVED ( r -- r ) -3 3 BETWEEN NUDGE ;
\ A fraction of [-1, 2) with 53 bits.
: SPAN ( -- r ) 1 53 lshift BELOW s>f -53 SCALE 3.0 f* 1.0 f- ;

: HEX+ ( r -- )
   IEEE754:F64>BITS 16 FMT:SB-HEX-WIDTH  32 SB-APPEND-C ;

variable ANSWER
\ ORIENT2's answer, 2 for FMATH:E-DOMAIN.
: ORIENT ( r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   [: ax ay bx by cx cy PREDICATES:ORIENT2 ANSWER ! ;] catch {: code:n :}
   code 0= if ANSWER @ exit then
   code FMATH:E-DOMAIN <> if code throw then
   2 ;

: PRINT ( r r r r r r -- )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   SB-RESET
   ax HEX+ ay HEX+ bx HEX+ by HEX+ cx HEX+ cy HEX+
   ax ay bx by cx cy ORIENT-FILTER {: s:n decided:bool :}
   decided if s 0 > if [char] + else [char] - then else [char] ? then
   SB-APPEND-C 32 SB-APPEND-C
   ax ay bx by cx cy ORIENT {: o:n :}
   o 2 = if s" T" SB-APPEND else o FMT:SB-INT then
   10 SB-APPEND-C  SB$ type ;

: NEUTRAL ( -- r r r r r r )
   -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC ;

\ a, c drawn about 2^e, b = a + t (c - a) rounded and moved, in any order.
: LINE ( n -- r r r r r r )
   {: e:n :}
   e 10 - e DYADIC e 10 - e DYADIC e 10 - e DYADIC e 10 - e DYADIC
   {: ax:r ay:r cx:r cy:r :}
   SPAN {: t:r :}
   cx ax f- t f* ax f+ MOVED  cy ay f- t f* ay f+ MOVED {: bx:r by:r :}
   3 BELOW {: at:n :}
   at 0= if bx by ax ay cx cy exit then
   at 1 = if ax ay bx by cx cy exit then
   ax ay cx cy bx by ;

: NEAR-LINE ( -- r r r r r r )
   -40 40 BETWEEN LINE {: ax:r ay:r bx:r by:r cx:r cy:r :}
   -1100 960 BETWEEN {: s:n :}
   ax s SCALE ay s SCALE bx s SCALE by s SCALE cx s SCALE cy s SCALE ;

: HUGE-LINE ( -- r r r r r r ) 1015 1023 BETWEEN LINE ;

\ n 2^-1074, |n| below 2^52.
: UNITS ( n -- r )
   {: n:n :}
   n abs BITS  n 0< if fnegate then ;
\ A unit moved, or none, as `at` says for slot i.
: JOG ( n n -- n ) = if -1 1 BETWEEN else 0 then ;
\ p, q and p + k (q - p), k in [-3, 3]; one coordinate may move a unit.
: TINY-LINE ( -- r r r r r r )
   -1048576 1048576 2dup BETWEEN {: px:n :} 2dup BETWEEN {: py:n :}
   2dup BETWEEN {: qx:n :} BETWEEN {: qy:n :}
   -3 3 BETWEEN {: k:n :}
   8 BELOW {: at:n :}
   qx px - k * px + at 0 JOG +  qy py - k * py + at 1 JOG + {: rx:n ry:n :}
   3 BELOW {: order:n :}
   order 0= if rx UNITS ry UNITS px UNITS py UNITS qx UNITS qy UNITS exit then
   order 1 = if px UNITS py UNITS rx UNITS ry UNITS qx UNITS qy UNITS exit then
   px UNITS py UNITS qx UNITS qy UNITS rx UNITS ry UNITS ;

\ The alphabet's i-th value.
: LETTER ( n -- r )
   {: i:n :}
   i 0= if 0.0 exit then
   i 1 = if 0.0 fnegate exit then
   i 2 = if 1 BITS exit then
   i 3 = if -1022 POW2 fnegate exit then
   i 4 = if 1.0 exit then
   i 5 = if -1.0 exit then
   i 6 = if $7FEFFFFFFFFFFFFF BITS exit then
   $FFEFFFFFFFFFFFFF BITS ;
: DIGIT ( n n -- r ) {: k:n p:n :} k p 3 * rshift 7 and LETTER ;
: ALPHABET ( -- )
   262144 0 ?do
      i 0 DIGIT i 1 DIGIT i 2 DIGIT i 3 DIGIT i 4 DIGIT i 5 DIGIT PRINT
   loop ;

: GRID ( -- )
   256 0 ?do 256 0 ?do
      j s>f -53 SCALE 0.5 f+  i s>f -53 SCALE 0.5 f+
      12.0 12.0 24.0 24.0 PRINT
   loop loop ;

\ An infinity or a NaN, either sign.
: NONFINITE ( -- r )
   4 BELOW {: k:n :}
   k 0= if $7FF0000000000000 BITS exit then
   k 1 = if $FFF0000000000000 BITS exit then
   k 2 = if $7FF8000000000000 BITS exit then
   $FFF8000000000001 BITS ;
: SPOIL ( r n n -- r )
   {: x:r i:n at:n :}
   i at = if NONFINITE exit then
   3 BELOW 0= if NONFINITE exit then
   x ;
\ A neutral case with one coordinate, and others by chance, nonfinite.
: SPOILED ( -- r r r r r r )
   NEUTRAL {: ax:r ay:r bx:r by:r cx:r cy:r :}
   6 BELOW {: at:n :}
   ax 0 at SPOIL ay 1 at SPOIL bx 2 at SPOIL
   by 3 at SPOIL cx 4 at SPOIL cy 5 at SPOIL ;

\ The mode line.
: MODE ( -- )
   SB-RESET s" fpu " SB-APPEND
   1 BITS 4.0 f* HEX+
   3.0 -54 SCALE {: t:r :}
   1.0 t f+ HEX+  -1.0 t f- HEX+
   10 SB-APPEND-C  SB$ type ;

public

\ Writes the mode and every case to standard output.
: RUN ( -- )
   MODE
   $0123456789ABCDEF STATE !
   100000 0 ?do NEUTRAL PRINT loop
   200000 0 ?do NEAR-LINE PRINT loop
   GRID
   50000 0 ?do TINY-LINE PRINT loop
   ALPHABET
   50000 0 ?do HUGE-LINE PRINT loop
   5000 0 ?do SPOILED PRINT loop
   s" end" type cr ;

;package

ORIENT2-CASES:RUN
