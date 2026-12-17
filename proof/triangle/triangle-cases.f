\ triangle-cases.f - TRIANGLE:INTERPOLATION-BOUND run in the engine on
\ generated inputs for Check.lean, which compares every answer with half
\ the squared radius of the smallest circle round the corners, computed
\ over Q: package TRIANGLE-CASES.
\ The first line is the FPU's mode: fpu, then 2^-1074 times 4, which flushing
\ subnormals to zero would make zero, and 1 + 3 2^-54 and -1 - 3 2^-54,
\ which only rounding to nearest makes 1 + 2^-52 and its negation.
\ Then one line a case: au av bu bv cu cv qu qv as 16 hex digits of their
\ binary64 bits, then the answer's bits, or T when the word throws
\ FMATH:E-DOMAIN.
\ Last, the line end, written only once every case has run.
\ Every triangle runs in its six corner orders. The cases, from a fixed
\ seed: corners drawn in a box; triangles built acute, right and obtuse in
\ the metric, near-equilateral, needles, collinear points and near-collinear
\ ones, each moved up to 3 ulps; coincident corners, and a weight of 0
\ along an axis whose coordinates agree; each scaled by 2^-1100 to 2^960
\ and its weights by 2^-1072 to 2^1000, to 2^-1074 to 2^1002, so that
\ parts, squares and products are exact, rounded, subnormal, zero or
\ infinite; corners near 2^1023 whose differences overflow, under weights
\ that make each weighted side 2^-500 to 2^500 long; and a NaN, an
\ infinity or a weight below 0.

require src/lib/triangle.f
require src/lib/ieee754.f
require src/lib/fmath.f
require src/lib/fmt.f

package TRIANGLE-CASES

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
\ An unsigned one in [1, 2) 2^e.
: WEIGHT ( n -- r )
   {: e:n :}
   1 52 lshift BELOW 1 52 lshift or s>f e 52 - SCALE ;
\ x moved k ulps away from zero, toward it for k < 0, staying finite.
: NUDGE ( r n -- r )
   {: x:r k:n :}
   x IEEE754:F64>BITS {: bits:n :}
   bits $7FFFFFFFFFFFFFFF and k + 0 max $7FEFFFFFFFFFFFFF min {: mag:n :}
   bits $8000000000000000 and mag or BITS ;
: MOVED ( r -- r ) -3 3 BETWEEN NUDGE ;
\ A fraction of [0, 1) with 53 bits.
: UNIT ( -- r ) 1 53 lshift BELOW s>f -53 SCALE ;
\ An angle of [0, 2 pi).
: TURN ( -- r ) UNIT 6.283185307179586 f* ;

: HEX+ ( r -- )
   IEEE754:F64>BITS 16 FMT:SB-HEX-WIDTH  32 SB-APPEND-C ;

variable ANSWER
\ The bound's bits, and false when it throws FMATH:E-DOMAIN.
: BOUND ( r r r r r r r r -- n bool )
   {: au:r av:r bu:r bv:r cu:r cv:r qu:r qv:r :}
   [: au av bu bv cu cv qu qv TRIANGLE:INTERPOLATION-BOUND
      IEEE754:F64>BITS ANSWER ! ;] catch {: code:n :}
   code 0= if ANSWER @ true exit then
   code FMATH:E-DOMAIN <> if code throw then
   0 false ;

: PRINT ( r r r r r r r r -- )
   {: au:r av:r bu:r bv:r cu:r cv:r qu:r qv:r :}
   SB-RESET
   au HEX+ av HEX+ bu HEX+ bv HEX+ cu HEX+ cv HEX+ qu HEX+ qv HEX+
   au av bu bv cu cv qu qv BOUND {: bits:n ok:bool :}
   ok if bits 16 FMT:SB-HEX-WIDTH else [char] T SB-APPEND-C then
   10 SB-APPEND-C  SB$ type ;

\ The corners in all six orders.
: ORDERS ( r r r r r r r r -- )
   {: au:r av:r bu:r bv:r cu:r cv:r qu:r qv:r :}
   au av bu bv cu cv qu qv PRINT
   bu bv cu cv au av qu qv PRINT
   cu cv au av bu bv qu qv PRINT
   au av cu cv bu bv qu qv PRINT
   cu cv bu bv au av qu qv PRINT
   bu bv au av cu cv qu qv PRINT ;

\ Weights of [1/16, 16), now and then 0 or equal.
: WEIGHTS ( -- r r )
   -4 3 BETWEEN WEIGHT  -4 3 BETWEEN WEIGHT {: qu:r qv:r :}
   8 BELOW {: k:n :}
   k 0= if 0.0 qv exit then
   k 1 = if qu 0.0 exit then
   k 2 = if qu qu exit then
   qu qv ;

\ Corners drawn in a box.
: BOX ( -- r r r r r r )
   -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC ;

\ a, then b and c at lengths r1 r2 in the metric of qu qv, at angles t
\ and t + g from the u axis.
: POLAR ( r r r r r r r r -- r r r r r r )
   {: au:r av:r r1:r r2:r t:r g:r qu:r qv:r :}
   qu fsqrt {: su:r :}  qv fsqrt {: sv:r :}
   au  t FMATH:COS r1 f* su f/ f+
   av  t FMATH:SIN r1 f* sv f/ f+ {: bu:r bv:r :}
   au  t g f+ FMATH:COS r2 f* su f/ f+
   av  t g f+ FMATH:SIN r2 f* sv f/ f+ {: cu:r cv:r :}
   au av bu bv cu cv ;

\ A triangle of angle g at a, its sides 1/2 to 2 long, moved up to 3 ulps.
: ANGLED ( r r r -- r r r r r r )
   {: g:r qu:r qv:r :}
   -4 4 DYADIC -4 4 DYADIC  UNIT 1.5 f* 0.5 f+  UNIT 1.5 f* 0.5 f+
   TURN g qu qv POLAR {: au:r av:r bu:r bv:r cu:r cv:r :}
   au av bu MOVED bv MOVED cu MOVED cv MOVED ;

\ b on the segment ac or beyond it, rounded, then moved.
: LINE ( -- r r r r r r )
   -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC {: au:r av:r cu:r cv:r :}
   UNIT 3.0 f* 1.0 f- {: t:r :}
   au av  cu au f- t f* au f+ MOVED  cv av f- t f* av f+ MOVED  cu cv ;

\ A needle: c within 2^-60 to 2^-10 of a, or of the segment ab.
: NEEDLE ( -- r r r r r r )
   -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC {: au:r av:r bu:r bv:r :}
   -60 -10 BETWEEN {: e:n :}
   2 BELOW 0= if 0.0 else UNIT then {: t:r :}
   au av bu bv
   bu au f- t f* au f+  e 2 - e DYADIC f+
   bv av f- t f* av f+  e 2 - e DYADIC f+ ;

\ Coincident corners, all or two, or corners that agree along one axis.
: SAME ( -- r r r r r r )
   -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC {: au:r av:r bu:r bv:r :}
   4 BELOW {: k:n :}
   k 0= if au av au av au av exit then
   k 1 = if au av au av bu bv exit then
   k 2 = if au av au bv au -4 4 DYADIC exit then
   au av bu av -4 4 DYADIC av ;

\ One of the shapes under weights qu qv: a box or coincident corners when
\ a weight is 0.
: SHAPE ( r r -- r r r r r r )
   {: qu:r qv:r :}
   qu f0= qv f0= or if 2 BELOW 0= if BOX else SAME then exit then
   8 BELOW {: k:n :}
   k 0= if BOX exit then
   k 1 = if UNIT 1.3 f* 0.2 f+ qu qv ANGLED exit then     \ acute at a
   k 2 = if 1.5707963267948966 qu qv ANGLED exit then     \ right, rounded
   k 3 = if UNIT 1.5 f* 1.58 f+ qu qv ANGLED exit then    \ obtuse
   k 4 = if 1.0471975511965976 qu qv ANGLED exit then     \ equilateral
   k 5 = if LINE exit then
   k 6 = if NEEDLE exit then
   SAME ;

\ Right in the metric at a, exactly, under weights i/4 and j/4: c - a is
\ (qv pv, -qu pu) t for integers, every product exact; then c moved up to
\ 3 ulps, or not.
: RIGHT ( -- )
   1 16 BETWEEN s>f 0.25 f*  1 16 BETWEEN s>f 0.25 f* {: qu:r qv:r :}
   -4 4 BETWEEN s>f -4 4 BETWEEN s>f -4 4 BETWEEN s>f -4 4 BETWEEN s>f
   {: au:r av:r pu:r pv:r :}
   -3 3 BETWEEN s>f {: t:r :}
   au qv pv f* t f* f+  av qu pu f* t f* f- {: cu:r cv:r :}
   2 BELOW 0= if cu MOVED cv MOVED else cu cv then {: mu:r mv:r :}
   au av  au pu f+ av pv f+  mu mv qu qv ORDERS ;

\ A shape under weights of [1/16, 16), as drawn.
: PLAIN ( -- )
   WEIGHTS {: qu:r qv:r :}
   qu qv SHAPE {: au:r av:r bu:r bv:r cu:r cv:r :}
   au av bu bv cu cv qu qv ORDERS ;

\ A shape, its corners scaled by 2^s and its weights by 2^w: the weighted
\ sides are about 2^(s + w/2).
: SCALED ( -- )
   -2 1 BETWEEN WEIGHT  -2 1 BETWEEN WEIGHT {: qu:r qv:r :}
   qu qv SHAPE {: au:r av:r bu:r bv:r cu:r cv:r :}
   -1100 960 BETWEEN {: s:n :}
   -1072 1000 BETWEEN {: w:n :}
   2 BELOW 0= if w else -1072 1000 BETWEEN then {: w2:n :}
   au s SCALE av s SCALE bu s SCALE bv s SCALE cu s SCALE cv s SCALE
   qu w SCALE qv w2 SCALE ORDERS ;

\ Corners near +-2^1023, whose differences may overflow, under a
\ subnormal weight qu that brings the weighted sides along u to 2^486 to
\ 2^500: qu is about 2^(2g - 2046), n 2^-1074 for n near 2^(2g - 972).
: HUGE ( -- )
   1018 1023 DYADIC 1018 1023 DYADIC 1018 1023 DYADIC
   -4 4 DYADIC -4 4 DYADIC -4 4 DYADIC {: au:r bu:r cu:r av:r bv:r cv:r :}
   486 500 BETWEEN 2 * 972 - {: k:n :}
   1 k lshift dup BELOW + BITS {: qu:r :}
   -2 1 BETWEEN WEIGHT {: qv:r :}
   au av bu bv cu cv qu qv ORDERS ;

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
   x ;
\ A box with one input nonfinite, or a weight below 0.
: SPOILED ( -- )
   BOX {: au:r av:r bu:r bv:r cu:r cv:r :}
   WEIGHTS {: qu:r qv:r :}
   9 BELOW {: at:n :}
   at 8 = if
      -4 4 DYADIC fabs fnegate {: n:r :}
      2 BELOW 0= if au av bu bv cu cv n qv else au av bu bv cu cv qu n then
      PRINT exit
   then
   au 0 at SPOIL av 1 at SPOIL bu 2 at SPOIL bv 3 at SPOIL
   cu 4 at SPOIL cv 5 at SPOIL qu 6 at SPOIL qv 7 at SPOIL PRINT ;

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
   30000 0 ?do PLAIN loop
   3000 0 ?do RIGHT loop
   30000 0 ?do SCALED loop
   3000 0 ?do HUGE loop
   3000 0 ?do SPOILED loop
   s" end" type cr ;

;package

TRIANGLE-CASES:RUN
