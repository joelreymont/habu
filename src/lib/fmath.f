\ fmath.f - integer roots, rounded integer quotients, greatest common divisors
\ and transcendental floats in checked Habu, without libm. SIN and COS carry
\ fdlibm's kernels and its three-piece pi/2 reduction below 1647100 and TAN's
\ reduction and kernel from there, and ACOS is fdlibm's arc cosine; FLN uses
\ an atanh series and FPOW is exp(exponent * ln(base)): an approximation, not
\ a correctly rounded libm.
\ ATAN2, TAN and ASIN are correctly rounded, their fast paths CORE-MATH's
\ cr_atan2, cr_tan and cr_asin. For ATAN2, with a the larger and b the smaller
\ of |x| and |y|, and t0 = j/64 nearest b/a,
\ atan(b/a) = atan t0 + atan((b - t0 a)/(a + t0 b)): a table of atan t0
\ as a high and a low part, plus the quadrant's 0, pi/2 or pi, is summed
\ with an odd polynomial of the reduced ratio in double-double. When the
\ sum's error bound straddles a rounding boundary a longer polynomial
\ tries again; each stage answers only when both ends of its error bound
\ round alike. Under round to nearest the error of the first stage's sum, the
\ rounding of rl -+ eps included, is at most 0.7502 |z| 2^-51 + 2^-102.09
\ (three roundings in z, FIRST-POLY's 2^-64.6 |z|, the table, pi and the sums'
\ roundings), which eps exceeds by 0.44 bit and 12 bits; the second's is at
\ most 9.751 2^-53 |zh|^3 + 2^-102.02 (zh's error, 6.75 2^-53 |zh| when 1/dh
\ is subnormal, else 5, through atan's curvature, SECOND-POLY and the sums'
\ roundings), which eps exceeds by 0.036 bit and 1.35 bits.
\ A pair whose magnitudes' bit patterns differ by 53 2^52 or more has
\ w = m/M <= 2^-53, for m the smaller and M the larger of |x| and |y|, both
\ times 2^1022 when M < 1, and phi = |atan2 y x| is 0, pi/2 or pi plus or
\ minus atan w = w - w^3/3 + r, |r| < w^5/5. GAP-STAGE sums the offset,
\ q = m/M rounded and l = (m - qM)/M in double-double, m - qM exact by fma
\ when q >= 2^-920, as M >= 1, and leaves out w^3/3 <= 2^-107.58 q. Its error,
\ the rounding of rl -+ eps included, is at most 2^-104.77 q with no offset
\ (2^-106 q each in l and rl -+ eps, and the cubic), 2^-104.08 near pi/2 and
\ 2^-103.08 near pi (the offset's 2^-109.04 or 2^-108.04, the sums' roundings
\ and the cubic's 2^-160), which eps = 2^-102 |sh| exceeds by 2.77 bits with
\ no offset and 2.73 bits with one.
\ With no offset and q < 2^-920 it needs no eps. M >= 1 is
\ a multiple of 2^-52 and m of 2^-1074, and every double and every midpoint
\ between adjacent doubles is a multiple of 2^-1075, so a w that is neither
\ lies 2^-1127/M > 2^-2151 or more from each, while atan w lies below w by less
\ than w^3/3 < 2^-2761. So atan w rounds as w does, to q, except on a midpoint,
\ where it takes the neighbour below. w is never a midpoint between normal
\ doubles (an odd 54-bit c = a 2^j/b, b odd, would divide the 53-bit a), so
\ it is one only when q <= 2^-1022, and q's tie to even rounds up exactly when
\ w = q - 2^-1075: for q = n 2^-1074 and M's exponent e, when the exact terms
\ m 2^(1023-e) and (2n - 1) M 2^(-e-52) are equal; their difference is a
\ multiple of 2^-1074, so fma rounds it to 0 only when it is 0. Any other pair
\ GAP-STAGE or both stages leave goes to a loop of passes at f = 128, 256,
\ 512 ... bits over big naturals of g fraction bits. There w = m/M when
\ 2m <= M, else (M - m)/(M + m), so w <= 1/2 and
\ phi = |atan2 y x| = c pi/4 + s atan w. atan w = w S, S = sum (-1)^k
\ w^2k/(2k + 1) by Horner from a tail in (0, 1/(2n + 1)]; pi/4 is Machin's
\ 4 atan 1/5 - atan 1/239. Every truncation rounds a lower bound down and an
\ upper bound up, a subtracted quantity taking its opposite bound, to L and U.
\ The answer is right and the loop ends:
\ 1. phi is atan r or pi - atan r for the rational r = |y/x| > 0. tan of a
\    nonzero algebraic number is transcendental (Lindemann-Weierstrass), so
\    neither is algebraic, let alone a dyadic rational.
\ 2. Hence L < phi < U strictly, and the doubles nearest a value just above
\    L and just below U bracket phi's.
\ 3. Rounding to nearest never decreases as its input grows: when both
\    ends agree, every value between them, phi included, rounds alike.
\ 4. As f grows, L and U close in on phi, which lies a positive distance
\    from every rounding boundary, so some pass agrees.
\ TAN's fast path reduces |x|/(2 pi) modulo 1/4, folded at 1/8, to
\ R = i/2^11 + h + l, by a double-double 1/(2 pi) up to 0x1.921fb54442d17p+2 and
\ by 1280 bits of it above, there taking the quarter and the fold off the
\ 128-bit integer fraction, and divides sin 2 pi R by cos 2 pi R, or the
\ reverse, each from the table point i/2^11 and short polynomials in
\ double-double. tan.c's comments and tan.sage bound the quotient's relative
\ error by 2^-65.864 unless i = 0 and h < 2^-37; the answer stands when both
\ ends of that bound round alike. tan x rounds to x up to
\ |x| = 0x1.d12ed0af1a27ep-27: there x^3/3 + 2x^5/15 + ... is still below half
\ an ulp of x, and at the next double it is not. Any other x goes to passes at
\ g = 128, 256, 512 ... over big naturals of G = g + 64 + max(0, e + 53)
\ fraction bits, |x| = m 2^e, m < 2^53.
\ At G fraction bits, 4/pi lies between 2^(2G) over pi/4's upper bound rounded
\ down and over its lower one rounded up. z = 4|x|/pi gives the octant
\ n = floor z and the angle t = frac(z) pi/4, or (1 - frac z) pi/4 for an odd
\ n; tan |x| is tan t, 1/tan t, -1/tan t or -tan t for n = 0, 1, 2 or 3
\ modulo 4. Horner sums of sin t/t and cos t from tails in [0, 1], alternating
\ with falling terms as t^2 < 1, and a quotient by long division give tan t.
\ Bounds round outward as in ATAN2's loop, and its steps 2 to 4 hold with
\ tan |x| for phi: x is a nonzero rational, so z is no integer, its ends come
\ to share n and t's lower bound to pass 0, and tan x is transcendental
\ (Lindemann-Weierstrass). No rounding boundary lies inside a unit of 2^-G:
\ |tan x| > 2^-60 there (tan x > x below 1, and CORE-MATH's tan.wc gives its
\ least value above).
\ SIN and COS at |x| >= 1647100 round sin 2 pi R and cos 2 pi R, picked and
\ signed by the quarter, and are within 1 ulp of correctly rounded. The
\ fraction is good to 2^-128 and h + l carries its leading 106 bits, so R errs
\ by less than 2^-128 + 2^-105 R. A continued-fraction search over every
\ binade puts no double nearer a multiple of pi/2 than 7506AC5B262CA1FF
\ (6381956970095103 2^797), at 2^-60.89, so R >= 2^-63.55 and R's relative
\ error is below 2^-64.4; at t = 2 pi R <= pi/4 the sine's and cosine's are no
\ larger, as t cot t <= 1 and t tan t < 1. With tan.c's 2^-67.777 and
\ 2^-68.073 for the double-double sums, each lies within 2^-64.2 of its value,
\ 2^-11.2 of a unit in its last place, before the one rounding.
\ ASIN's first stage takes asin x = x P_j(x^2 - j/128), j = round(128 x^2),
\ for |x| <= 1/2, and past 1/2, asin x = sign(x) pi/2 + z P_j(t/4 - j/128)
\ for t = 2 - 2|x|, z = -sign(x) sqrt t and j = round(32 t): 33 polynomials
\ summed in double-double, answering when both ends of the sum -+ eps round
\ alike, eps = 1.47 2^-52 |x (x^2 - j/128)| or 1.6 2^-52 |z (t/4 - j/128)|.
\ Its second stage picks j pi/64 nearest the first's sum; a table of
\ sin(k pi/64) and cos(asin x) = sqrt(1 - x^2) in double-double give
\ v = sin(|asin x| - j pi/64), and asin x = sign(x) (j pi/64 + asin v), asin v
\ a series in double-double. It answers unless its low part lies within 2
\ units of its last place of half the high part's unit, or at or below 2^-48
\ of that half unit. CORE-MATH checked every x in [2^-4, 1) through both
\ stages. Below 2^-4 CORE-MATH ran only its worst-case list through both stages:
\ every x in [2^-26, 2^-4) whose asin has 43 or more equal bits after the
\ rounding bit (42 on [2^-6, 2^-4); asin.wc, from BaCSeL). Any other x there
\ is right when the second stage errs by less than 2^-43 of a unit in the last
\ place; below 0x1.7137449123ef6p-26, asin x rounds to x.
\ An x the second stage leaves goes to a loop that is right by construction,
\ where cr_asin looks it up in a table of hard cases. The double y is asin x
\ rounded when the midpoints m- and m+ between y and its neighbours bracket
\ |asin x|; as sin rises on [0, pi/2], m- < |asin x| exactly when
\ sin m- < |x|, and likewise for m+. The midpoint above pi/2 rounded lies past
\ pi/2, above every |asin x|. From the second stage's guess, y steps toward
\ |asin x| until both midpoints bracket it. sin m = m H_0, where
\ H_k = 1 - u H_(k+1)/((2k + 2)(2k + 3)) for u = m^2 <= 2.47, is bounded
\ over big naturals of g fraction bits from H_n in [0, 1], every truncation
\ rounding outward; n = g/3 + 2 terms suffice, the first factor being below
\ 1/2 and each later one below 1/8. Passes at g = 128, 256 ... end when the
\ bounds exclude |x|, as they must: m is a nonzero dyadic rational, so sin m
\ is transcendental (Lindemann-Weierstrass) and differs from |x|.
\ FMOD divides on integers, as C libraries do: |x| = m * 2^(e-1075) with bit
\ 52 of m set, a subnormal normalised to e < 1. Once per exponent step from
\ x's down to y's, x's significand subtracts y's when it holds it, then
\ doubles; what stays is the exact remainder, on y's exponent.
\ HYPOT3 scales the magnitudes a >= b >= c by 2^-k, k a's exponent field less
\ the bias and at least -1022, exactly for a; a square that underflows is below
\ 2^-2000 of the sum. fma squares them as h + l and FAST-TWO-SUM, given its
\ larger operand first, adds the h parts; the root of their sum takes one
\ Newton step with the l parts and 2^k scales it back, which rounds again only
\ into the subnormals, so the error stays under 1 ulp and the result overflows
\ only when the true one does.
\ Where DEG-REDUCE's s is 0 in radians, SINCOS-DEG-BOUND's values are exactly
\ 1, 0 or -1, every zero +0.0, and each bound DEG>RAD's bound of |s| plus the
\ input error in radians, which is the input error alone at s = 0. Otherwise
\ each bound adds outward TRIG-BOUND of the value, DEG>RAD's bound of |s| and
\ the input error in radians. Where 90 - x is exact, cos x and sin(90 - x)
\ give the same bits; sin(-x) is -sin x, and the four quarters of one s give
\ the same magnitudes.
\ Errors: E-MEM-MAP from ATAN2, TAN and ASIN. E-DOMAIN and E-OUTPUT are declared
\ for callers that name them; no FMATH word throws them.
\ Sampled accuracy: FLN-ACC.
\ STORAGE CLASS. CALLER-OWNED: pure functions over stack values; no module
\ state. TASK-LOCAL: ATAN2's, TAN's and ASIN's work buffers, through
\ MEM:WITH-BYTES.

require src/lib/error.f
require src/lib/ieee754.f
require src/lib/memory.f
require src/lib/bignum.f

\ Floating mathematics: -9020..-9029, a small shared range because application
\ error blocks begin nearby. Minted here, beside the package its codes belong
\ to (docs/forth-card.md § 6).
-9020 constant E-FMATH-FIRST
-9029 constant E-FMATH-LAST

package FMATH

public

-9020 s" an argument outside the function's domain"
   ERROR:CODE E-DOMAIN
-9021 s" a result the double format cannot hold"
   ERROR:CODE E-OUTPUT

\ Whether r is finite: a finite r times zero is zero, while an infinity or a
\ NaN times zero is NaN, for which f0= is false.
: FINITE? ( r -- bool ) 0.0 f* f0= ;

private

\ A quiet NaN for an invalid operation on r: r - r is NaN for an infinity or
\ a NaN, whose payload it keeps, and 0 / 0 is NaN for a finite r.
: INVALID ( r -- r ) dup f- dup f/ ;

\ exp(r) for |r| <= ln2/2 via degree-6 Horner (error ~ r^7/5040 ~ 1e-8)
: FEXP-POLY ( r -- r ) {: r:r :}
   0.0013888889
   r f*  0.0083333333 f+
   r f*  0.0416666667 f+
   r f*  0.1666666667 f+
   r f*  0.5 f+
   r f*  1.0 f+
   r f*  1.0 f+ ;

\ The power path needs more precision than FEXP-POLY's degree 6. With
\ |x| <= ln(2)/2, terms after degree 16 are below binary64 rounding noise.
: FEXP-SERIES ( r r r n -- r ) {: x:r term:r sum:r degree:n :}
   degree 16 > if sum exit then
   term x f* degree s>f f/ {: next:r :}
   x next sum next f+ degree 1+ recurse ;

: ISQRT-ITER ( n n -- n ) {: value:n guess:n :}
   value guess / guess + 2 / {: next:n :}
   next guess >= if guess exit then
   value next recurse ;

: POSITIVE-FINITE? ( r -- bool ) {: value:r :}
   value FINITE? value 0.0 f> and ;

\ Repeated scaling is exact in binary64, including through the subnormal range.
: FLN-REDUCE ( r n -- r n )
   begin over 2.0 f>= while
      1+ swap 2.0 f/ swap
   repeat
   begin over 1.0 f< while
      1- swap 2.0 f* swap
   repeat
   over 1.4142135623730951 f> if
      1+ swap 2.0 f/ swap
   then ;

\ ln(x) = 2*(z + z^3/3 + ...), z=(x-1)/(x+1). Once x is reduced
\ to [1/sqrt(2),sqrt(2)], |z| < 0.172. Centering the interval on one
\ avoids cancellation between ln(unit) and exponent*ln(2) for x just below
\ one. Terms through z^41 put truncation below binary64 rounding noise.
\ A sweep against the platform libm (seed 9020, inputs built from exact
\ significands and powers of two) held 516 FLN inputs across the exponent range
\ to absolute error <= 2e-12 and 514 FPOW pairs to <= max(5e-12*|reference|,
\ 4 ulp): sampled, not a bound. FPOW's large exponents amplify the logarithm
\ and product rounding.
: FLN-ACC ( r r r n -- r ) {: z2:r term:r sum:r denom:n :}
   denom 41 > if sum exit then
   term z2 f* {: next:r :}
   z2 next sum next denom s>f f/ f+ denom 2 + recurse ;

: FLN-UNIT ( r -- r )
   dup 1.0 f- swap 1.0 f+ f/ {: z:r :}
   z z f* z z 3 FLN-ACC 2.0 f* ;

: FLN-INNER ( r -- r )
   0 FLN-REDUCE {: unit:r exponent:n :}
   unit FLN-UNIT exponent s>f 0.6931471805599453 f* f+ ;

\ fdlibm's __kernel_sin / __kernel_cos and its medium-argument reduction
\ (__ieee754_rem_pio2: Cody-Waite in three pieces of pi/2), in checked binary64.
\ The constants are the exact bit patterns the kernels were fitted for; a
\ decimal spelling would pass through the literal parser's own rounding first.
: TRIG-BITS ( n -- r ) IEEE754:BITS>F64 ;
: INVPIO2 ( -- r ) $3FE45F306DC9C883 TRIG-BITS ;   \ 2/pi
: PIO2-1  ( -- r ) $3FF921FB54400000 TRIG-BITS ;   \ first 33 bits of pi/2
: PIO2-1T ( -- r ) $3DD0B4611A626331 TRIG-BITS ;   \ pi/2 - PIO2-1
: PIO2-2  ( -- r ) $3DD0B4611A600000 TRIG-BITS ;   \ second 33 bits of pi/2
: PIO2-2T ( -- r ) $3BA3198A2E037073 TRIG-BITS ;   \ pi/2 - (PIO2-1 + PIO2-2)
: PIO2-3  ( -- r ) $3BA3198A2E000000 TRIG-BITS ;   \ third 33 bits of pi/2
: PIO2-3T ( -- r ) $397B839A252049C1 TRIG-BITS ;   \ pi/2 - (PIO2-1 + PIO2-2 + PIO2-3)
: S1 ( -- r ) $BFC5555555555549 TRIG-BITS ;
: S2 ( -- r ) $3F8111111110F8A6 TRIG-BITS ;
: S3 ( -- r ) $BF2A01A019C161D5 TRIG-BITS ;
: S4 ( -- r ) $3EC71DE357B1FE7D TRIG-BITS ;
: S5 ( -- r ) $BE5AE5E68A2B9CEB TRIG-BITS ;
: S6 ( -- r ) $3DE5D93A5ACFD57C TRIG-BITS ;
: C1 ( -- r ) $3FA555555555554C TRIG-BITS ;
: C2 ( -- r ) $BF56C16C16C15177 TRIG-BITS ;
: C3 ( -- r ) $3EFA01A019CB1590 TRIG-BITS ;
: C4 ( -- r ) $BE927E4F809C52AD TRIG-BITS ;
: C5 ( -- r ) $3E21EE9EBDB4B1C4 TRIG-BITS ;
: C6 ( -- r ) $BDA8FAE9BE8838D4 TRIG-BITS ;

\ The argument classes below are fdlibm's high-word comparisons, spelled on the
\ whole word.
: ABS-BITS ( r -- n ) IEEE754:F64>BITS $7FFFFFFFFFFFFFFF and ;
: EXPONENT-FIELD ( r -- n ) ABS-BITS 52 rshift ;
$3E40000000000000 constant TINY-BITS       \ |x| < 2^-27: sin x = x, cos x = 1 to the last bit
$3FE921FC00000000 constant PIO4-BITS       \ |x| within pi/4 (fdlibm 0x3fe921fb): no reduction
$3FD3333300000000 constant KCOS-SMALL-BITS \ |x| < 0.3: the plain 1 - z/2 form
$3FE9000100000000 constant KCOS-QX-BITS    \ |x| > 0.78125: a fixed quarter
\ |x| < 1647100 (fdlibm 0x413921fb): fdlibm's medium range
$413921FC00000000 constant MEDIUM-BITS

\ sin on |x| <= pi/4. y is the tail of a reduced argument (zero for a direct one).
: KSIN-R ( r -- r ) {: z:r :}
   S6 z f* S5 f+ z f* S4 f+ z f* S3 f+ z f* S2 f+ ;

: KSIN-DIRECT ( r -- r ) {: x:r :}
   x ABS-BITS TINY-BITS < if x exit then
   x x f* {: z:r :}  z x f* {: v:r :}
   x  v S1 z z KSIN-R f* f+ f*  f+ ;

: KSIN ( r r -- r ) {: x:r y:r :}
   x ABS-BITS TINY-BITS < if x exit then
   x x f* {: z:r :}  z x f* {: v:r :}  z KSIN-R {: r:r :}
   x  z 0.5 y f* v r f* f- f*  y f-  v S1 f* f-  f- ;

\ cos on |x| <= pi/4, with the tail y of a reduced argument.
: KCOS-R ( r -- r ) {: z:r :}
   C6 z f* C5 f+ z f* C4 f+ z f* C3 f+ z f* C2 f+ z f* C1 f+ z f* ;

\ The quarter fdlibm subtracts first so that 1 - x^2/2 keeps its low bits:
\ |x|/4 with the low word cleared, or 0.28125 past 0.78125.
: KCOS-QX ( r -- r ) {: x:r :}
   x ABS-BITS KCOS-QX-BITS >= if 0.28125 exit then
   x ABS-BITS $FFFFFFFF00000000 and $0020000000000000 - TRIG-BITS ;

: KCOS ( r r -- r ) {: x:r y:r :}
   x ABS-BITS TINY-BITS < if 1.0 exit then
   x x f* {: z:r :}  z KCOS-R {: r:r :}
   x ABS-BITS KCOS-SMALL-BITS < if
      1.0  0.5 z f*  z r f* x y f* f-  f-  f- exit
   then
   x KCOS-QX {: qx:r :}
   1.0 qx f-  0.5 z f* qx f-  z r f* x y f* f-  f-  f- ;

\ Reduction of t > pi/4 to y0 + y1.
\ n = round(t / (pi/2)); the remainder is refined a second and a third time only
\ when cancellation took more than 16, then 49, bits of t.
: REFINE ( r r r r -- r r ) {: fn:r r:r pk:r pkt:r :}   \ -- r' w'
   fn pk f* {: w:r :}  r w f- {: rn:r :}
   rn  fn pkt f*  r rn f- w f-  f- ;

: TAIL ( r r -- r r ) {: r:r w:r :}                    \ -- y0 y1
   r w f- {: y:r :}
   y  r y f- w f- ;

: LOST ( r r -- n ) {: t:r y:r :}
   t EXPONENT-FIELD y EXPONENT-FIELD - ;

: PIO2-REDUCE+ ( r -- r r n ) {: t:r :}
   t INVPIO2 f* 0.5 f+ f>s {: n:n :}
   n s>f {: fn:r :}
   t fn PIO2-1 f* f- {: r0:r :}  fn PIO2-1T f* {: w0:r :}
   t r0 w0 f- LOST 16 > 0= if r0 w0 TAIL n exit then
   fn r0 PIO2-2 PIO2-2T REFINE {: r1:r w1:r :}
   t r1 w1 f- LOST 49 > 0= if r1 w1 TAIL n exit then
   fn r1 PIO2-3 PIO2-3T REFINE TAIL n ;

: PIO2-REDUCE ( r -- r r n ) {: x:r :}                 \ x = n*pi/2 + y0 + y1
   x fabs PIO2-REDUCE+ {: y0:r y1:r n:n :}
   x f0< if y0 fnegate y1 fnegate n negate exit then
   y0 y1 n ;

\ 2^k for -1074 <= k <= 1023, exact: the subnormal ones are a shifted bit.
: POW2 ( n -- r ) {: k:n :}
   k -1022 < if 1 k 1074 + lshift IEEE754:BITS>F64 exit then
   k 1023 + 52 lshift IEEE754:BITS>F64 ;

\ Steps of 2^1023 and 2^-1022 keep every intermediate exact while it is normal;
\ the final step, alone, can round. Past these bounds every nonzero finite
\ value has overflowed or underflowed already.
2100 constant LDEXP-MAX
-2200 constant LDEXP-MIN

: LDEXP-STEPS ( r n -- r ) {: x:r n:n :}
   n 1023 > if x 1023 POW2 f* n 1023 - recurse exit then
   n -1074 < if x -1022 POW2 f* n 1022 + recurse exit then
   x n POW2 f* ;

\ Scale the polynomial itself without first overflowing/underflowing 2^k.
\ LDEXP-STEPS keeps intermediates normal and rounds a subnormal result once.
: FEXP-K ( r n -- r ) {: x:r k:n :}
   \ fdlibm's split ln(2): k*hi is exact for the bounded exponent. Keeping
   \ the low part preserves the negative remainder at the overflow threshold.
   x k s>f $3FE62E42FEE00000 IEEE754:BITS>F64 f* f-
   k s>f $3DEA39EF35793C76 IEEE754:BITS>F64 f* f-
   FEXP-POLY k LDEXP-STEPS ;

: FEXP-SCALED ( r n -- r ) {: x:r k:n :}
   x k s>f 0.6931471805599453 f* f- 1.0 1.0 1 FEXP-SERIES
   k LDEXP-STEPS ;

$10000000000000 constant HIDDEN-BIT

: NORMALISE ( n n -- n n )
   begin over HIDDEN-BIT and 0= while
      swap 2 * swap 1-
   repeat ;

: SPLIT ( r -- n n )
   ABS-BITS {: bits:n :}
   bits 52 rshift {: e:n :}
   bits HIDDEN-BIT 1- and {: m:n :}
   e 0= if m 1 NORMALISE exit then
   m HIDDEN-BIT or e ;

: TRIAL-SUBTRACT ( n n -- n )
   {: m:n d:n :}
   m d >= if m d - exit then
   m ;

: REDUCE ( n n n n -- n n )
   {: mx:n ex:n my:n ey:n :}
   mx ex ey - 0 ?do my TRIAL-SUBTRACT 2 * loop
   my TRIAL-SUBTRACT ey ;

\ A subnormal result shifts out only zeros: it is a multiple of 2^-1074.
: PACK ( n n -- n )
   {: m:n e:n :}
   e 0 > if m HIDDEN-BIT 1- and e 52 lshift or exit then
   m 1 e - rshift ;

: SIGN-BITS ( r -- n ) IEEE754:F64>BITS $8000000000000000 and ;

\ FMOD of x and y, one of them a NaN or an infinity.
: FMOD-SPECIAL ( r r -- r ) {: x:r y:r :}
   x FINITE? y y f= and if x exit then
   x y f+ INVALID ;

\ Whether r has no fraction to round: |r| at least 2^52, an infinity or a NaN,
\ which f>s answers alone; below 2^52 a step from its truncation stays a cell.
: NO-FRACTION? ( r -- bool ) ABS-BITS $4330000000000000 >= ;

\ HYPOT's steps, fdlibm's e_hypot.c, for a >= b > 0 that HYPOT has scaled so
\ no square overflows or underflows; a high-word split keeps the large
\ products exact.
: HIGH-WORD ( r -- n ) IEEE754:F64>BITS 32 rshift ;
: HIGH>F ( n -- r ) 32 lshift IEEE754:BITS>F64 ;

\ a > 2b: a^2 + b^2 as t1^2 + b^2 + t2 (a + t1), t1 a's high word.
: HYPOT-FAR ( r r -- r ) {: a:r b:r :}
   a HIGH-WORD HIGH>F {: t1:r :}  a t1 f- {: t2:r :}
   t1 t1 f*  b b fnegate f*  t2 a t1 f+ f*  f-  f-  fsqrt ;

\ a <= 2b: a^2 + b^2 as 2ab + (a - b)^2, 2a split as t1 + t2 and b as y1 + y2.
: HYPOT-NEAR ( r r -- r ) {: a:r b:r :}
   a b f- {: w:r :}  a a f+ {: a2:r :}
   b HIGH-WORD HIGH>F {: y1:r :}  b y1 f- {: y2:r :}
   a HIGH-WORD $100000 + HIGH>F {: t1:r :}  a2 t1 f- {: t2:r :}
   t1 y1 f*  w w fnegate f*  t1 y2 f*  t2 b f*  f+  f-  f-  fsqrt ;

\ The root of a^2 + b^2 times 2^k, for a and b that HYPOT scaled by 2^-k; the
\ product rounds only when it is subnormal.
: HYPOT-SCALED ( r r n -- r ) {: a:r b:r k:n :}
   a b f- b f> if a b HYPOT-FAR else a b HYPOT-NEAR then
   k 1023 + 52 lshift IEEE754:BITS>F64 f* ;

\ HYPOT when the larger magnitude's bits a are an infinity or a NaN.
: HYPOT-SPECIAL ( n n -- r ) {: a:n b:n :}
   a $7FF0000000000000 =  b $7FF0000000000000 =  or if
      $7FF0000000000000 IEEE754:BITS>F64 exit
   then
   a IEEE754:BITS>F64 b IEEE754:BITS>F64 f+ ;

public

\ Binary64 arithmetic for callers whose admitted vocabulary excludes the
\ global operators. These preserve the operators' IEEE behavior.
: ADD ( r r -- r ) f+ ;
: SUB ( r r -- r ) f- ;
: MUL ( r r -- r ) f* ;
: DIV ( r r -- r ) f/ ;
: EQUAL? ( r r -- bool ) f= ;

\ IEEE 754-2019 maximumNumber: the larger of two numbers, with +0 above -0 in
\ either order. A NaN operand yields the other operand, so only two NaNs yield
\ a NaN, and that one quiet: their sum. It never throws. Equal operands differ
\ at most in the sign of zero.
: FMAX ( r r -- r )
   {: a:r b:r :}
   a b f> if a exit then
   b a f> if b exit then
   a b f= if a IEEE754:F64>BITS 0< if b else a then exit then
   a a f= if a exit then
   b b f= if b exit then
   a b f+ ;

\ IEEE 754-2019 minimumNumber: the smaller of two numbers, with -0 below +0 in
\ either order; NaN operands as in FMAX.
: FMIN ( r r -- r )
   {: a:r b:r :}
   a b f< if a exit then
   b a f< if b exit then
   a b f= if a IEEE754:F64>BITS 0< if a else b then exit then
   a a f= if a exit then
   b b f= if b exit then
   a b f+ ;
\ sqrt(x^2 + y^2) as libm's hypot answers it, fdlibm's e_hypot.c: magnitudes
\ more than 2^60 apart answer the larger; else both are scaled by 2^-600,
\ 2^600 or 2^1022 into 2^-500..2^500, so no intermediate overflows or
\ underflows, the sum of squares is formed from exact high-word products,
\ and its root is scaled back. The error is under 1 ulp. An infinite operand answers
\ +inf, even with a NaN beside it; otherwise a NaN operand answers NaN. The
\ operands are ordered by their whole magnitude bits, where fdlibm compares
\ high words, so the larger stays first through the subnormal scaling, as
\ FreeBSD's msun re-reads it there.
: HYPOT ( r r -- r )
   {: x:r y:r :}
   x ABS-BITS y ABS-BITS 2dup < if swap then {: a:n b:n :}
   a 32 rshift {: ha:n :}  b 32 rshift {: hb:n :}
   ha hb - $3C00000 > if a IEEE754:BITS>F64 b IEEE754:BITS>F64 f+ exit then
   ha $5F300000 > if
      ha $7FF00000 >= if a b HYPOT-SPECIAL exit then
      a $2580000000000000 - IEEE754:BITS>F64
      b $2580000000000000 - IEEE754:BITS>F64 600 HYPOT-SCALED exit
   then
   hb $20B00000 >= if
      a IEEE754:BITS>F64 b IEEE754:BITS>F64 0 HYPOT-SCALED exit
   then
   b 0= if a IEEE754:BITS>F64 exit then
   hb $FFFFF <= if
      a IEEE754:BITS>F64 1022 POW2 f*
      b IEEE754:BITS>F64 1022 POW2 f* -1022 HYPOT-SCALED exit
   then
   a $2580000000000000 + IEEE754:BITS>F64
   b $2580000000000000 + IEEE754:BITS>F64 -600 HYPOT-SCALED ;

\ The cross product a*d - b*c of the vectors (a, b) and (c, d), evaluated as
\ written: two rounded products and one rounded subtraction, no fused
\ multiply-add, so it answers the bits of `a d f* b c f* f-`.
: CROSS2 ( r r r r -- r ) {: a:r b:r c:r d:r :}
   a d f*  b c f*  f- ;

\ The fraction is compared before rounding: adding 0.5 first can round the value
\ just below a half up. Past a cell r saturates, as f>s does; a NaN answers 0.
: FROUND ( r -- n ) {: value:r :}
   value f>s {: whole:n :}
   value NO-FRACTION? if whole exit then
   value whole s>f f- {: fraction:r :}
   fraction 0.5 f>= if whole 1+ exit then
   fraction -0.5 f<= if whole 1- exit then
   whole ;

\ The largest integer not above r; f>s truncates toward zero, so a value below
\ its truncation steps down one. Saturation and NaN as FROUND.
: FFLOOR ( r -- n ) {: value:r :}
   value f>s {: whole:n :}
   value NO-FRACTION? if whole exit then
   whole s>f value f> if whole 1- exit then
   whole ;

\ The smallest integer not below r, as FFLOOR with the step up.
: FCEIL ( r -- n ) {: value:r :}
   value f>s {: whole:n :}
   value NO-FRACTION? if whole exit then
   whole s>f value f< if whole 1+ exit then
   whole ;

\ x - n*y for n = trunc(x/y), exact, with x's sign, a zero's kept. A NaN, an
\ infinite x or a zero y answers NaN; a finite x by an infinite y answers x.
: FMOD ( r r -- r )
   {: x:r y:r :}
   x FINITE? y FINITE? and 0= if x y FMOD-SPECIAL exit then
   y f0= if x INVALID exit then
   x ABS-BITS y ABS-BITS < if x exit then
   x SPLIT y SPLIT REDUCE {: m:n e:n :}
   m 0= if x SIGN-BITS IEEE754:BITS>F64 exit then
   m e NORMALISE PACK x SIGN-BITS or IEEE754:BITS>F64 ;

\ exp(x); +inf for +inf, +0 for -inf, NaN for a NaN.
: FEXP ( r -- r ) {: x:r :}
   x x f= 0= if x INVALID exit then
   \ Clamp before FROUND: even a finite x can exceed the integer range or
   \ request trillions of scaling steps. Reduced k stays in [-1075,1024].
   x 709.782712893384 f> if $7FF0000000000000 IEEE754:BITS>F64 exit then
   x -745.1332191019411 f< if 0.0 exit then
   x  x 1.4426950408889634 f* FROUND  FEXP-K ;

\ n >= 0 is the caller's contract.
: ISQRT-FLOOR ( n -- n )
   dup 2 < if exit then
   4294967296 ISQRT-ITER ;

: ISQRT-CEIL ( n -- n ) {: value:n :}
   value ISQRT-FLOOR {: root:n :}
   root 0= if 0 exit then
   value root / root = value root mod 0= and if root else root 1+ then ;

\ n / d is q + r / d: below q when r and d differ in sign, above it when they
\ agree. Only `/` can overflow; a zero d's answer is undefined, as for `/`.
: FLOOR/ ( n n -- n ) {: n:n d:n :}
   n d /mod {: r:n q:n :}
   r 0<> r d xor 0< and if q 1- else q then ;

: CEIL/ ( n n -- n ) {: n:n d:n :}
   n d /mod {: r:n q:n :}
   r 0<> r d xor 0< 0= and if q 1+ else q then ;

\ The greatest common divisor of a and b, both at or above zero; a for a zero b.
: GCD ( n n -- n ) {: a:n b:n :}
   b 0= if a exit then
   b  a b mod  RECURSE ;

private

\ FLN of a NaN, an infinity, a zero or a negative x.
: FLN-SPECIAL ( r -- r ) {: x:r :}
   x f0= if $FFF0000000000000 IEEE754:BITS>F64 exit then
   x 0.0 f> if x exit then
   x INVALID ;

\ Whether r is a finite integer.
: INTEGRAL? ( r -- bool ) {: r:r :}
   r FINITE? 0= if false exit then
   r fabs 52 POW2 f>= if true exit then
   r f>s s>f r f= ;

\ Whether r is an odd integer; every binary64 of magnitude 2^53 or more is even.
: ODD-INTEGER? ( r -- bool ) {: r:r :}
   r fabs 53 POW2 f< 0= if false exit then
   r f>s {: n:n :}
   n s>f r f= n 1 and 0<> and ;

\ A negative finite base to a finite integer power: FPOW answers |base|'s
\ power, negated for an odd exponent.
: SIGNED-POWER? ( r r -- bool ) {: base:r exponent:r :}
   base FINITE? base f0< and exponent INTEGRAL? and ;

\ A base other than +1 to an infinite power: +inf when |base| < 1 and the
\ exponent is -inf or |base| > 1 and it is +inf, else +0; 1 for base -1.
: POWER-INF-EXPONENT ( r r -- r ) {: base:r exponent:r :}
   base fabs 1.0 f= if 1.0 exit then
   base fabs 1.0 f< exponent f0< xor if 0 else $7FF0000000000000 then
   IEEE754:BITS>F64 ;

\ A zero or infinite base to a finite nonzero power: +inf for 0^negative and
\ inf^positive, else +0; an odd integer exponent gives the base's sign.
: POWER-EDGE-BASE ( r r -- r ) {: base:r exponent:r :}
   base f0= exponent f0< xor if 0 else $7FF0000000000000 then
   exponent ODD-INTEGER? if base SIGN-BITS or then
   IEEE754:BITS>F64 ;

\ FPOW as C17 Annex F.10.4.4 gives it for a base and exponent that are not a
\ positive finite base and a finite exponent, and not SIGNED-POWER?.
: FPOW-SPECIAL ( r r -- r ) {: base:r exponent:r :}
   exponent f0= base 1.0 f= or if 1.0 exit then
   base base f= exponent exponent f= and 0= if base exponent f+ exit then
   exponent FINITE? 0= if base exponent POWER-INF-EXPONENT exit then
   base FINITE? base f0= 0= and if base INVALID exit then
   base exponent POWER-EDGE-BASE ;

public

\ The natural logarithm: -inf for +-0, +inf for +inf, NaN for a NaN or x < 0.
: FLN ( r -- r ) {: value:r :}
   value POSITIVE-FINITE? 0= if value FLN-SPECIAL exit then
   value FLN-INNER ;

\ base to the power exponent as C17 Annex F.10.4.4: overflow +inf, underflow +0,
\ each negated for a negative base to an odd integer power.
: FPOW ( r r -- r ) {: base:r exponent:r :}
   base POSITIVE-FINITE? exponent FINITE? and 0= if
      base exponent SIGNED-POWER? 0= if base exponent FPOW-SPECIAL exit then
      base fnegate exponent RECURSE
      exponent ODD-INTEGER? if fnegate then exit
   then
   exponent f0= if 1.0 exit then
   base 1.0 f= if 1.0 exit then
   exponent 1.0 f= if base exit then
   base FLN-INNER exponent f* {: power:r :}
   power 709.782712893384 f> if $7FF0000000000000 IEEE754:BITS>F64 exit then
   \ Values below half the least subnormal round to zero. Clamping also keeps
   \ FEXP's integer range reduction from attempting an unbounded loop.
   power -745.1332191019411 f< if 0.0 exit then
   power power 1.4426950408889634 f* FROUND FEXP-SCALED ;


: PI ( -- r ) $400921FB54442D18 IEEE754:BITS>F64 ;

private

\ fdlibm's __ieee754_acos (e_acos.c). acos x = pi/2 - asin x, and
\ asin y = y + y z R(z) for z = y^2, where z R(z) = p/q is the rational fit
\ below. Past |x| = 0.5, with z = (1 - |x|)/2, acos x = 2 asin sqrt z for a
\ positive x and pi - 2 asin sqrt z for a negative one; the positive side
\ splits sqrt z so that its leading half squares exactly.
: PIO2-HI ( -- r ) $3FF921FB54442D18 TRIG-BITS ;   \ pi/2 rounded
: PIO2-LO ( -- r ) $3C91A62633145C07 TRIG-BITS ;   \ pi/2 - PIO2-HI
: PS0 ( -- r ) $3FC5555555555555 TRIG-BITS ;
: PS1 ( -- r ) $BFD4D61203EB6F7D TRIG-BITS ;
: PS2 ( -- r ) $3FC9C1550E884455 TRIG-BITS ;
: PS3 ( -- r ) $BFA48228B5688F3B TRIG-BITS ;
: PS4 ( -- r ) $3F49EFE07501B288 TRIG-BITS ;
: PS5 ( -- r ) $3F023DE10DFDF709 TRIG-BITS ;
: QS1 ( -- r ) $C0033A271C8A2D4B TRIG-BITS ;
: QS2 ( -- r ) $40002AE59C598AC8 TRIG-BITS ;
: QS3 ( -- r ) $BFE6066C1B8D0159 TRIG-BITS ;
: QS4 ( -- r ) $3FB3B8C5B12E9282 TRIG-BITS ;

\ fdlibm's high-word classes of |x|, spelled on the whole word.
$3FF0000000000000 constant ONE-BITS       \ above: |x| > 1, an infinity or a NaN
$3FE0000000000000 constant HALF-BITS      \ below: |x| < 0.5, the direct form
$3C60000100000000 constant ACOS-TINY-BITS \ below: (fdlibm 0x3c600000) pi/2

\ z R(z) = p/q.
: ASIN-R ( r -- r )
   {: z:r :}
   PS5 z f* PS4 f+ z f* PS3 f+ z f* PS2 f+ z f* PS1 f+ z f* PS0 f+ z f*
   QS4 z f* QS3 f+ z f* QS2 f+ z f* QS1 f+ z f* 1.0 f+  f/ ;

\ |x| < 0.5: pi/2 - (x + x z R(z)) for z = x^2, its tail PIO2-LO added first.
: ACOS-SMALL ( r -- r )
   {: x:r :}
   x ABS-BITS ACOS-TINY-BITS < if PIO2-HI PIO2-LO f+ exit then
   x x f* ASIN-R {: r:r :}
   PIO2-HI  x  PIO2-LO x r f* f-  f-  f- ;

\ -1 < x <= -0.5: pi - 2 (s + s z R(z)), with pi's tail 2 PIO2-LO in w.
: ACOS-NEGATIVE ( r -- r )
   {: x:r :}
   1.0 x f+ 0.5 f* {: z:r :}
   z fsqrt {: s:r :}
   z ASIN-R s f* PIO2-LO f- {: w:r :}
   PI  2.0 s w f+ f*  f- ;

\ 0.5 <= x < 1: 2 (df + c + s z R(z)), where df is s with its low word cleared
\ and c = sqrt z - df, computed from z - df^2, which is exact.
: ACOS-POSITIVE ( r -- r )
   {: x:r :}
   1.0 x f- 0.5 f* {: z:r :}
   z fsqrt {: s:r :}
   s IEEE754:F64>BITS $FFFFFFFF00000000 and TRIG-BITS {: df:r :}
   z df df f* f-  s df f+  f/ {: c:r :}
   z ASIN-R s f* c f+ {: w:r :}
   2.0 df w f+ f* ;

public

\ The arc cosine in [0, PI], bit for bit fdlibm's __ieee754_acos: ACOS(1) = +0,
\ ACOS(-1) = PI. A NaN, an infinity or |x| > 1 answers NaN.
: ACOS ( r -- r )
   {: x:r :}
   x ABS-BITS ONE-BITS > if x INVALID exit then
   x 1.0 f= if 0.0 exit then
   x -1.0 f= if PI 2.0 PIO2-LO f* f+ exit then
   x ABS-BITS HALF-BITS < if x ACOS-SMALL exit then
   x f0< if x ACOS-NEGATIVE exit then
   x ACOS-POSITIVE ;

private

\ CORE-MATH's cr_atan2 (src/binary64/atan2/atan2.c), its fast stages.
\
\ atan2.c: Copyright (c) 2024-2025 Paul Zimmermann and Alexei Sibidanov
\ This file is part of the CORE-MATH project
\ (https://core-math.gitlabpages.inria.fr/).
\
\ Permission is hereby granted, free of charge, to any person obtaining a copy
\ of this software and associated documentation files (the "Software"), to deal
\ in the Software without restriction, including without limitation the rights
\ to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
\ copies of the Software, and to permit persons to whom the Software is
\ furnished to do so, subject to the following conditions:
\
\ The above copyright notice and this permission notice shall be included in
\ all copies or substantial portions of the Software.
\
\ THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
\ IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
\ FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
\ AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
\ LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
\ OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
\ SOFTWARE.

: PI-LO ( -- r ) $3CA1A62633145C07 TRIG-BITS ;   \ pi - PI

\ atan(j/64) for j = 0..64, the high part then the low part.
create ATAN-TABLE
$0000000000000000 , $0000000000000000 ,
$3F8FFF555BBB7300 , $BCA95220C39D4DFF ,
$3F9FFD55BBA97600 , $3CA2542779D776DE ,
$3FA7FB818430DA40 , $BCA6061BBE3DE53C ,
$3FAFF55BB72CFE00 , $BCA639269B0DA47E ,
$3FB3F59F0E7C55A0 , $BC84A7663AF440F7 ,
$3FB7EE182602F100 , $3CAD1824D59F9E13 ,
$3FBBE39EBE6F07C0 , $3C8BEF71E5340B31 ,
$3FBFD5BA9AAC2F60 , $3CAB8CB225E627D0 ,
$3FC1E1FAFB043720 , $3CAB92DE9BAC94C2 ,
$3FC3D6EEE8C66270 , $BC9D3CB89E62DAFD ,
$3FC5C9811E3EC270 , $BCA882A55960087A ,
$3FC7B97B4BCE5B00 , $3C91347B0B4F881D ,
$3FC9A6A8E96C8620 , $3CA873D8079ED0D2 ,
$3FCB90D7529260A0 , $3C9022F621A5C1CB ,
$3FCD77D5DF205730 , $3CA9C648D1534598 ,
$3FCF5B75F92C80E0 , $BC94EA9238610A08 ,
$3FD09DC597D86360 , $3CA2C5C8E721970D ,
$3FD18BF5A30BF178 , $3C630CA4748B1BF9 ,
$3FD278372057EF48 , $BCA20EF9BA6DBF90 ,
$3FD362773707EBC8 , $3CAE69C5ABB498D2 ,
$3FD44AA436C2AF08 , $3C9A8A86F0EA9311 ,
$3FD530AD9951CD48 , $3C9DB5336FEEF7F0 ,
$3FD614840309CFE0 , $3C99636A3AA3B840 ,
$3FD6F61941E4DEF0 , $3C81CE2A8C848B74 ,
$3FD7D5604B63B3F8 , $BC84B1BBD1EA6DB3 ,
$3FD8B24D394A1B28 , $BCA4925E8B916E0B ,
$3FD98CD5454D6B18 , $3C79E6C988FD0A77 ,
$3FDA64EEC3CC2400 , $BCAA49BD836A1700 ,
$3FDB3A911DA65C70 , $BCACA3CF09C6B5F8 ,
$3FDC0DB4C94EC9F0 , $BC7CC1CE70934C34 ,
$3FDCDE53432C1350 , $3C82E982DDF3872A ,
$3FDDAC670561BB50 , $BC82EA406EE84D0F ,
$3FDE77EB7F175A38 , $BCADE35847C81979 ,
$3FDF40DD0B541418 , $BC6A3992DC382A23 ,
$3FE0039C73C1A40C , $BC8B32C949C9D593 ,
$3FE0657E94DB30D0 , $BC7D5B495F6349E6 ,
$3FE0C6145B5B43DC , $BCAF34582F6255FE ,
$3FE1255D9BFBD2A8 , $3C9ED42511E3F11D ,
$3FE1835A88BE7C14 , $BC91CEF189FF9E7F ,
$3FE1E00BABDEFEB4 , $BC5928DF287A668F ,
$3FE23B71E2CC9E6C , $BCAE3BDE360C7DDB ,
$3FE2958E59308E30 , $3C9BD86313CE4FDE ,
$3FE2EE628406CBCC , $BCA8E8A85803CC1D ,
$3FE345F01CCE37BC , $BC977EF7641C777F ,
$3FE39C391CD41718 , $3CAB73EF3389D02F ,
$3FE3F13FB89E96F4 , $3C7ECF8B492644F0 ,
$3FE445065B795B54 , $3CAC1125FD3810C7 ,
$3FE4978FA3269EE0 , $3CA2483350FE548B ,
$3FE4E8DE5BB6EC04 , $3C84A33DBEB3796C ,
$3FE538F57B890620 , $BCA46EDD2AF69483 ,
$3FE587D81F732FBC , $BCA2BCB93B18B52A ,
$3FE5D58987169B18 , $3C60028E4BC5E7CA ,
$3FE6220D115D7B8C , $3CAED487ACAF1174 ,
$3FE66D663923E088 , $BCA2DD4DFD7D1777 ,
$3FE6B798920B3D98 , $3C92BFE3CF3B9D79 ,
$3FE700A7C5784634 , $BC78C34D25AADEF6 ,
$3FE748978FBA8E10 , $BC9F426ACF4D3BDB ,
$3FE78F6BBD5D3160 , $BCAAFE57DD9FF230 ,
$3FE7D528289FA094 , $BC954FBEF0E862AB ,
$3FE819D0B7158A4C , $3C990227758B11BA ,
$3FE85D69576CC2C4 , $3CA16B66E7FC8B8C ,
$3FE89FF5FF57F1F8 , $BC855B9A5E177A1B ,
$3FE8E17AA99CC05C , $3CAC27CFAA9F7A14 ,
$3FE921FB54442D18 , $3C81A62633145C07 ,

: TABLE-ATAN ( n -- r r ) 2 * cells ATAN-TABLE + {: p:^n :}
   p @ TRIG-BITS  p cell+ @ TRIG-BITS ;

\ The result's offset, high and low part, for the class k = 4 sx + 2 sy
\ + gt: 0, pi/2 or pi, negated for a negative y.
: OFFSET ( n -- r r ) {: k:n :}
   k 1 and 0<> if PIO2-HI PIO2-LO else PI PI-LO then {: hi:r lo:r :}
   k 5 and 0= if 0.0 0.0 exit then
   k 2 and 0<> if hi fnegate lo fnegate exit then
   hi lo ;

\ a + b as s + t, round to nearest: exact when a = 0 or a's exponent is at
\ least b's (Dekker). ATAN2's calls meet that; TAN's and ASIN's are tan.c's
\ and asin.c's.
: FAST-TWO-SUM ( r r -- r r ) {: a:r b:r :}
   a b f+ {: s:r :}  s  b s a f- f- ;

\ (atan z - z)/z^3 from z^2, to each stage's accuracy.
: FIRST-POLY ( r -- r ) {: z2:r :}
   $BFC248AD469844A1 TRIG-BITS z2 f*  $3FC999999860E1CA TRIG-BITS f+
   z2 f*  $BFD55555555554D2 TRIG-BITS f+ ;

: SECOND-POLY ( r -- r ) {: z2:r :}
   $BFD5555555555555 TRIG-BITS  z2 $3FC999999999755E TRIG-BITS f*  f+
   z2 z2 f*
   $BFC24924883596F8 TRIG-BITS  z2 $3FBC6F7D73531BC2 TRIG-BITS f*  f+
   f*  f+ ;

\ ( fh fl x y t0 sgn -- r bool ): fh + fl plus atan of (y - t0 x)/(x + t0 y)
\ with sgn's sign, and whether eps, above the header's bound, leaves one double.
: FIRST-STAGE ( r r r r r r -- r bool ) {: fh:r fl:r x:r y:r t0:r sgn:r :}
   t0 fnegate x y fma  t0 y x fma  f/ {: z:r :}
   z z f* {: z2:r :}
   z sgn f* {: zs:r :}
   zs z2 f*  z2 FIRST-POLY f* {: dz:r :}
   zs fabs $3CC0510000000000 TRIG-BITS f*  -90 POW2 f+ {: eps:r :}
   fh zs FAST-TWO-SUM {: rh:r e:r :}
   fl dz f+ e f+ {: rl:r :}
   rh rl eps f- f+ {: lb:r :}  rh rl eps f+ f+ {: ub:r :}
   ub  lb ub f= ;

\ y - x t0 as nh + nl.
: NUMERATOR ( r r r -- r r ) {: x:r y:r t0:r :}
   x t0 f* {: nh:r :}  x t0 nh fnegate fma {: nl:r :}
   y nh f- {: dt:r :}  dt nh f+ {: y1:r :}
   y1 y f= if dt nl fnegate FAST-TWO-SUM exit then
   dt  y y1 f-  nl f-  FAST-TWO-SUM ;

\ atan((nh + nl)/(dh + dl)) as zh + zl.
: SECOND-RATIO ( r r r r -- r r ) {: nh:r nl:r dh:r dl:r :}
   1.0 dh f/ {: rdh:r :}
   nh rdh f* {: zh:r :}
   zh zh f* {: z2:r :}
   dh zh fnegate nh fma  nl  nh rdh f* dl f*  f-  f+  rdh f* {: zl:r :}
   zh  zl  zh z2 f* z2 SECOND-POLY f*  f+ ;

\ FIRST-STAGE's answer from the double-double ratio and SECOND-POLY, under the
\ header's second bound.
: SECOND-STAGE ( r r r r r r -- r bool ) {: fh:r fl:r x:r y:r t0:r sgn:r :}
   y t0 f* {: dp:r :}
   x dp FAST-TWO-SUM {: dh:r de:r :}
   y t0 dp fnegate fma de f+ {: dl:r :}
   x y t0 NUMERATOR dh dl SECOND-RATIO {: zh0:r zl0:r :}
   zh0 sgn f* {: zh:r :}  zl0 sgn f* {: zl:r :}
   zh fabs zh0 zh0 f* f*  -51 POW2 f+  $3CD4000000000000 TRIG-BITS f*
   {: eps:r :}
   fh zh FAST-TWO-SUM {: sh:r sl:r :}
   fl zl f+ sl f+ {: rl:r :}
   sh rl eps f- f+ {: lb:r :}  sh rl eps f+ f+ {: ub:r :}
   ub  lb ub f= ;

\ Whether the exponents of y and x are less than 53 apart.
: NEAR-EXPONENTS? ( r r -- bool ) {: y:r x:r :}
   y ABS-BITS {: aiy:n :}  x ABS-BITS {: aix:n :}
   aix aiy -  aix aiy < if invert then  53 52 lshift < ;

\ max(|x|, |y|) and min(|x|, |y|), both scaled up when tiny, or halved
\ when the larger exceeds 2^1022 and j is not 0.
: SCALED-PAIR ( r r n -- r r ) {: y:r x:r j:n :}
   x fabs y fabs f< if y fabs x fabs else x fabs y fabs then
   {: a:r b:r :}
   a -920 POW2 f< if a 920 POW2 f* b 920 POW2 f* exit then
   a 1022 POW2 f> j 0<> and if a 0.5 f* b 0.5 f* exit then
   a b ;

\ The table point j: round(64 min/max).
: TABLE-POINT ( r r -- n ) {: y:r x:r :}
   x fabs y fabs f< if x fabs y fabs else y fabs x fabs then f/
   $4000100000000000 TRIG-BITS f+  IEEE754:F64>BITS 45 rshift 127 and ;

: SIGN-BIT ( r -- n ) IEEE754:F64>BITS 63 rshift ;

\ ( y x -- fh fl max min t0 sgn ): the reduction of cr_atan2's fast path.
: FAST-REDUCE ( r r -- r r r r r r ) {: y:r x:r :}
   y ABS-BITS x ABS-BITS > bool>n negate {: gt:n :}
   gt  x SIGN-BIT xor  y SIGN-BIT xor 0<> if -1.0 else 1.0 then
   {: sgn:r :}
   y x TABLE-POINT {: j:n :}
   j TABLE-ATAN {: th:r tl:r :}
   x SIGN-BIT 4 *  y SIGN-BIT 2 * +  gt + OFFSET {: oh:r ol:r :}
   th sgn f* oh f+  tl sgn f* ol f+
   y x j SCALED-PAIR  j s>f 64.0 f/  sgn ;

\ ( q m M -- r ): atan(m/M) rounded, from the quotient q < 2^-920 rounded and
\ M >= 1, by the header's midpoint test.
: TINY-ATAN ( r r r -- r ) {: q:r m:r big:r :}
   q -1022 POW2 f> if q exit then
   q IEEE754:F64>BITS {: n:n :}
   big IEEE754:F64>BITS $000FFFFFFFFFFFFF and $3CB0000000000000 or
   IEEE754:BITS>F64 {: unit:r :}
   n 2 * 1- s>f fnegate unit  m 2046 big EXPONENT-FIELD - POW2 f*  fma
   f0= if n 1- IEEE754:BITS>F64 exit then
   q ;

\ ( y x -- r bool ): the header's gap answer and whether it holds: always with
\ no offset and q < 2^-920, else when eps, above its bound, leaves one double.
: GAP-STAGE ( r r -- r bool ) {: y:r x:r :}
   y ABS-BITS x ABS-BITS > bool>n negate {: gt:n :}
   gt  x SIGN-BIT xor  y SIGN-BIT xor 0<> if -1.0 else 1.0 then
   {: sgn:r :}
   x SIGN-BIT 4 *  y SIGN-BIT 2 * +  gt + OFFSET {: oh:r ol:r :}
   gt 0<> if x fabs y fabs else y fabs x fabs then {: m0:r big0:r :}
   big0 1.0 f< if 1022 POW2 else 1.0 then {: k:r :}
   m0 k f* {: m:r :}  big0 k f* {: big:r :}
   m big f/ {: q:r :}
   oh f0= q -920 POW2 f< and if q m big TINY-ATAN sgn f* true exit then
   q fnegate big m fma big f/ {: l:r :}
   oh q sgn f* FAST-TWO-SUM {: sh:r sl:r :}
   ol  l sgn f*  f+  sl f+ {: rl:r :}
   sh fabs -102 POW2 f* {: eps:r :}
   sh rl eps f- f+ {: lb:r :}  sh rl eps f+ f+ {: ub:r :}
   ub  lb ub f= ;

\ A pass's buffer: g, its fraction bits, in the first cell, then twelve
\ naturals of SLOT-LIMBS limbs, room for a product of two (g + 2)-bit ones.
: SLOT-LIMBS ( n -- n ) 32 / 4 + 2 * ;
: SCRATCH-BYTES ( n -- n ) SLOT-LIMBS BIGNUM:BYTES 12 * 1 cells + ;
: PREC ( ^u8 -- n ) CELL-VIEW @ ;
: SLOT ( ^u8 n -- ^n ) {: work:^ idx:n :}
   work  work PREC SLOT-LIMBS BIGNUM:BYTES idx * 1 cells +  + CELL-VIEW ;

\ Lower and upper bounds in pairs: ATAN2 keeps w, w^2, a Horner sum, a product
\ or quotient, pi/4 and phi in them.
: W-LO ( ^u8 -- ^n ) 0 SLOT ;
: W-HI ( ^u8 -- ^n ) 1 SLOT ;
: U-LO ( ^u8 -- ^n ) 2 SLOT ;
: U-HI ( ^u8 -- ^n ) 3 SLOT ;
: H-LO ( ^u8 -- ^n ) 4 SLOT ;
: H-HI ( ^u8 -- ^n ) 5 SLOT ;
: T-LO ( ^u8 -- ^n ) 6 SLOT ;
: T-HI ( ^u8 -- ^n ) 7 SLOT ;
: P-LO ( ^u8 -- ^n ) 8 SLOT ;
: P-HI ( ^u8 -- ^n ) 9 SLOT ;
: R-LO ( ^u8 -- ^n ) 10 SLOT ;
: R-HI ( ^u8 -- ^n ) 11 SLOT ;

: SLOTS-INIT ( n ^u8 -- ) {: g:n work:^ :}
   g work CELL-VIEW !
   12 0 ?do g SLOT-LIMBS work i SLOT BIGNUM:INIT loop ;

: COPY ( ^n ^n -- ) {: src:^ dst:^ :} 0 dst BIGNUM:SET  src dst BIGNUM:SUM ;

\ t = a b 2^-g, the shift rounding down.
: TIMES-DOWN ( ^n ^n ^n n -- ) {: a:^ b:^ t:^ g:n :}
   a b t BIGNUM:PRODUCT  g t BIGNUM:SHR drop ;

\ t = a b 2^-g, rounded up: one more when the shift dropped a one bit.
: TIMES-UP ( ^n ^n ^n n -- ) {: a:^ b:^ t:^ g:n :}
   a b t BIGNUM:PRODUCT  g t BIGNUM:SHR if 1 t BIGNUM:ADD then ;

\ big / q rounded up: one more when the division left a remainder.
: DIV-UP ( n ^n -- ) {: q:n big:^ :}
   q big BIGNUM:DIV if 1 big BIGNUM:ADD then ;

\ floor(2^g / q), and whether a remainder was dropped.
: RECIPROCAL ( n n ^n -- bool ) {: q:n g:n big:^ :}
   1 big BIGNUM:SET  g big BIGNUM:SHL  q big BIGNUM:DIV ;

\ |y| and |x| as ( ma ea mb eb ), a the smaller: m 2^(e - 1075), bit 52 set.
: ORDERED ( r r -- n n n n ) {: y:r x:r :}
   y ABS-BITS x ABS-BITS > if x SPLIT y SPLIT exit then
   y SPLIT x SPLIT ;

\ Whether 2a <= b, so that w = a/b; otherwise w = (b - a)/(b + a).
: DIRECT? ( n n n n -- bool ) {: ma:n ea:n mb:n eb:n :}
   eb ea - {: d:n :}
   d 1 > if true exit then
   ma 2 * mb d lshift <= ;

\ b's exponent less a's.
: GAP ( r r -- n ) ORDERED rot - nip nip ;

\ c and whether s is +1 in phi = c pi/4 + s atan w: a swap of |x| and |y| is
\ pi/2 less, a reflection pi/4 less, and x < 0 pi less.
: QUADRANT ( r r -- n bool ) {: y:r x:r :}
   y ABS-BITS x ABS-BITS > {: swapped:bool :}
   y x ORDERED DIRECT? {: direct:bool :}
   direct if swapped if 2 else 0 then else 1 then {: c:n :}
   swapped direct xor {: plus:bool :}
   x f0< if 4 c - plus 0= exit then
   c plus ;

\ The fraction bits g of a pass at f bits: f, or when c = 0, where phi = atan w
\ exceeds 2^(-2 - gap), f + gap.
: PRECISION ( r r n -- n ) {: y:r x:r f:n :}
   y x QUADRANT drop 0<> if f exit then
   y x GAP f + ;

\ W-LO = floor(num 2^k / den) and W-HI its ceiling; a k below zero has
\ w < 2^-g, which 0 and 1 bound.
: W-SET ( n n n ^u8 -- ) {: num:n den:n k:n work:^ :}
   k 0< if 0 work W-LO BIGNUM:SET  1 work W-HI BIGNUM:SET exit then
   num den k work W-LO BIGNUM:QUOTIENT
   work W-LO work W-HI COPY  if 1 work W-HI BIGNUM:ADD then ;

\ w as a ratio of cells: a/b, or (b - a)/(b + a) on a's exponent, which b's
\ passes by one at most, so both stay below 2^55.
: W-BOUNDS ( r r ^u8 -- ) {: y:r x:r work:^ :}
   y x ORDERED {: ma:n ea:n mb:n eb:n :}
   eb ea - {: d:n :}
   ma ea mb eb DIRECT? if ma mb work PREC d - work W-SET exit then
   mb d lshift ma -  mb d lshift ma +  work PREC work W-SET ;

\ u = w^2: U-LO rounds down from W-LO, U-HI up from W-HI.
: SQUARES ( ^u8 -- ) {: work:^ :}
   work W-LO dup work U-LO work PREC TIMES-DOWN
   work W-HI dup work U-HI work PREC TIMES-UP ;

\ The alternating tail H_n = sum (-1)^i u^i/(2(n + i) + 1) lies in
\ (0, 1/(2n + 1)]: H-LO = 0, H-HI = 1/(2n + 1) rounded up.
: HORNER-START ( ^u8 n -- ) {: work:^ n:n :}
   0 work H-LO BIGNUM:SET
   n 2 * 1+ work PREC work H-HI RECIPROCAL if 1 work H-HI BIGNUM:ADD then ;

\ H_k = 1/(2k + 1) - u H_(k+1): H-LO is 1/(2k + 1) rounded down less T-HI, H-HI
\ rounded up less T-LO. T-HI, 1/(4 (2k + 3)) and a few units, is below both.
: HORNER-STEP ( ^u8 n -- ) {: work:^ k:n :}
   k 2 * 1+ work PREC work H-LO RECIPROCAL
   work H-LO work H-HI COPY  if 1 work H-HI BIGNUM:ADD then
   work T-HI work H-LO BIGNUM:DIFF  work T-LO work H-HI BIGNUM:DIFF ;

\ Terms enough that u^n <= 2^-g: u <= 2^-2z for z >= 1 the zero bits above
\ W-HI among g.
: W-TERMS ( ^u8 -- n ) {: work:^ :}
   work PREC  work W-HI BIGNUM:BITS -  1 max {: z:n :}
   work PREC z 2 * / 1+ ;

\ u H_(k+1): T-HI from the upper bounds rounded up, T-LO from the lower ones
\ rounded down.
: W-PRODUCTS ( ^u8 -- ) {: work:^ :}
   work U-HI work H-HI work T-HI work PREC TIMES-UP
   work U-LO work H-LO work T-LO work PREC TIMES-DOWN ;

\ S = sum (-1)^k u^k/(2k + 1) = H_0 into H-LO and H-HI.
: W-SERIES ( ^u8 -- ) {: work:^ :}
   work W-TERMS {: n:n :}
   work n HORNER-START
   n 0 ?do work W-PRODUCTS  work n 1- i - HORNER-STEP loop ;

\ atan w = w S: T-LO from the lower bounds rounded down, T-HI from the upper
\ ones rounded up.
: ARC-W ( ^u8 -- ) {: work:^ :}
   work SQUARES  work W-SERIES
   work W-LO work H-LO work T-LO work PREC TIMES-DOWN
   work W-HI work H-HI work T-HI work PREC TIMES-UP ;

\ H-HI / q rounded up into T-HI, H-LO / q rounded down into T-LO.
: DIVIDED ( ^u8 n -- ) {: work:^ q:n :}
   work H-HI work T-HI COPY  q work T-HI DIV-UP
   work H-LO work T-LO COPY  q work T-LO BIGNUM:DIV drop ;

\ atan 1/m = H_0 / m over n terms of u = 1/m^2, into T-LO and T-HI.
: ARC-INVERSE ( ^u8 n n -- ) {: work:^ m:n n:n :}
   work n HORNER-START
   n 0 ?do work m m * DIVIDED  work n 1- i - HORNER-STEP loop
   work m DIVIDED ;

\ Machin's pi/4 = 4 atan 1/5 - atan 1/239 into P-LO and P-HI, each end less the
\ other end of atan 1/239; 25^(g/4 + 1) and 57121^(g/15 + 1) pass 2^g.
: PI-QUARTER ( ^u8 -- ) {: work:^ :}
   work 5 work PREC 4 / 1+ ARC-INVERSE
   work T-LO work P-LO COPY  4 work P-LO BIGNUM:MUL
   work T-HI work P-HI COPY  4 work P-HI BIGNUM:MUL
   work 239 work PREC 15 / 1+ ARC-INVERSE
   work T-HI work P-LO BIGNUM:DIFF  work T-LO work P-HI BIGNUM:DIFF ;

\ phi = c pi/4 + s atan w into R-LO and R-HI, an end subtracting atan w's other
\ end. s is -1 only for c >= 1, where c pi/4 exceeds atan w <= atan 1/2.
: ASSEMBLE ( ^u8 n bool -- ) {: work:^ c:n plus:bool :}
   0 work R-LO BIGNUM:SET  0 work R-HI BIGNUM:SET
   c 0 ?do work P-LO work R-LO BIGNUM:SUM  work P-HI work R-HI BIGNUM:SUM loop
   plus if
      work T-LO work R-LO BIGNUM:SUM  work T-HI work R-HI BIGNUM:SUM exit
   then
   work T-HI work R-LO BIGNUM:DIFF  work T-LO work R-HI BIGNUM:DIFF ;

\ The double nearest just above R-LO, and whether just below R-HI rounds to it.
\ No boundary lies in a unit: for ATAN2, 126 bits or more, g > 1075 for a
\ subnormal phi.
: ENDS ( ^u8 -- n bool ) {: work:^ :}
   1 work T-LO BIGNUM:SET  work T-LO work R-HI BIGNUM:DIFF
   work PREC true work R-LO BIGNUM:ROUND-F64 {: lo:n :}
   work PREC true work R-HI BIGNUM:ROUND-F64 {: hi:n :}
   lo  lo hi = ;

: ATAN2-PASS ( r r n ^u8 NUM:alloc-byte-len -- n bool )
   drop {: y:r x:r g:n work:^ :}
   g work SLOTS-INIT  y x work W-BOUNDS
   y x QUADRANT {: c:n plus:bool :}
   c 0<> if work PI-QUARTER then
   work ARC-W  work c plus ASSEMBLE  work ENDS ;

\ One pass at f bits for finite nonzero y and x: the double nearest just above
\ phi's lower bound, with y's sign, and whether the upper bound agrees.
: ATAN2-AT ( r r n -- r bool ) {: y:r x:r f:n :}
   y x f PRECISION {: g:n :}
   y x g  g SCRATCH-BYTES MEM:BYTES-ALLOC-LEN [: ATAN2-PASS ;] MEM:WITH-BYTES
   {: bits:n agreed:bool :}
   bits y SIGN-BIT 63 lshift or IEEE754:BITS>F64 agreed ;

\ Passes at f = 128, 256, 512 ... bits until both ends agree: the correctly
\ rounded atan2 of finite nonzero y and x, by the header's four steps.
: ATAN2-SLOW ( r r -- r ) {: y:r x:r :}
   128 begin dup y x rot ATAN2-AT 0= while drop 2 * repeat nip ;

\ atan2 of nonzero finite y and x.
: ATAN2-FINITE ( r r -- r ) {: y:r x:r :}
   y x NEAR-EXPONENTS? 0= if
      y x GAP-STAGE if exit then drop  y x ATAN2-SLOW exit
   then
   y x FAST-REDUCE {: fh:r fl:r a:r b:r t0:r sgn:r :}
   fh fl a b t0 sgn FIRST-STAGE if exit then drop
   fh fl a b t0 sgn SECOND-STAGE if exit then drop
   y x ATAN2-SLOW ;

\ |atan2 y x|'s bits for y or x infinite, neither a NaN, as C Annex F gives
\ it: pi/4 or 3pi/4 for both infinite, pi/2 for y alone, 0 or pi for x alone.
: ATAN2-INF-BITS ( r r -- n ) {: y:r x:r :}
   y FINITE? if x f0< if $400921FB54442D18 else 0 then exit then
   x FINITE? if $3FF921FB54442D18 exit then
   x f0< if $4002D97C7F3321D2 exit then
   $3FE921FB54442D18 ;

\ atan2 with y or x a NaN or an infinity: NaN for a NaN, else y's sign on
\ ATAN2-INF-BITS.
: ATAN2-NONFINITE ( r r -- r ) {: y:r x:r :}
   y y f= x x f= and 0= if y x f+ exit then
   y x ATAN2-INF-BITS y SIGN-BITS or IEEE754:BITS>F64 ;

public

\ The angle of (x, y) from the positive x axis in [-PI, PI], y first, correctly
\ rounded; zeros, infinities and NaNs as C Annex F.
: ATAN2 ( r r -- r ) {: y:r x:r :}
   y FINITE? x FINITE? and 0= if y x ATAN2-NONFINITE exit then
   y IEEE754:F64>BITS 0< {: y-neg:bool :}
   y f0= if
      x IEEE754:F64>BITS 0< 0= if y exit then
      y-neg if PI fnegate exit then
      PI exit
   then
   x f0= if y-neg if PIO2-HI fnegate exit then PIO2-HI exit then
   y x ATAN2-FINITE ;

private

\ CORE-MATH's cr_tan (src/binary64/tan/tan.c), its fast path.
\
\ tan.c: Copyright (c) 2022-2025 Paul Zimmermann and Tom Hubrecht
\ This file is part of the CORE-MATH project
\ (https://core-math.gitlabpages.inria.fr/).
\
\ Permission is hereby granted, free of charge, to any person obtaining a copy
\ of this software and associated documentation files (the "Software"), to deal
\ in the Software without restriction, including without limitation the rights
\ to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
\ copies of the Software, and to permit persons to whom the Software is
\ furnished to do so, subject to the following conditions:
\
\ The above copyright notice and this permission notice shall be included in
\ all copies or substantial portions of the Software.
\
\ THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
\ IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
\ FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
\ AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
\ LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
\ OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
\ SOFTWARE.

\ |x| <= 0x1.d12ed0af1a27ep-27: tan x rounds to x.
$3E4D12ED0AF1A27E constant TAN-TINY-BITS

\ 1/(2 pi) rounded down to 1280 bits, the high word first.
create INV-2PI-TABLE
$28BE60DB9391054A , $7F09D5F47D4D3770 , $36D8A5664F10E410 , $7F9458EAF7AEF158 ,
$6DC91B8E909374B8 , $01924BBA82746487 , $3F877AC72C4A69CF , $BA208D7D4BAED121 ,
$3A671C09AD17DF90 , $4E64758E60D4CE7D , $272117E2EF7E4A0E , $C7FE25FFF7816603 ,
$FBCBC462D6829B47 , $DB4D9FB3C9F2C26D , $D3D18FD9A797FA8B , $5D49EEB1FAF97C5E ,
$CF41CE7DE294A4BA , $9AFED7EC47E35742 , $1580CC11BF1EDAEA , $FC33EF0826BD0D87 ,

: INV-2PI ( n -- n ) cells INV-2PI-TABLE + {: p:^n :} p @ ;

\ For i = 0..255, the point x = i/2^11 + d, then sin 2 pi x and cos 2 pi x to
\ 68 bits: d, sine, cosine.
create SC-TABLE
$0000000000000000 , $0000000000000000 , $3FF0000000000000 ,
$BDCC0F6C00000000 , $3F6921F892B900FE , $3FEFFFF621623FA0 ,
$BDC9C7935E000000 , $3F7921F0EA27CE01 , $3FEFFFD8858ECA2E ,
$BDDD14D1AC000000 , $3F82D96AF779B0BB , $3FEFFFA72C986392 ,
$BDEDBA8F6A800000 , $3F8921D1CE2D0A1C , $3FEFFF62169DDDAA ,
$3DFA6B7CDF000000 , $3F8F6A29BDB73770 , $3FEFFF0943C02419 ,
$3DEB49618D000000 , $3F92D936D1506F3D , $3FEFFE9CB44829C0 ,
$BDC398D6FC000000 , $3F95FD4D1E21DE6D , $3FEFFE1C687174B1 ,
$BE0E9E9A8C800000 , $3F99215597791E0A , $3FEFFD886097AFCF ,
$BDF34E844C000000 , $3F9C454F2E9480C7 , $3FEFFCE09CE95933 ,
$BDF989A8A4000000 , $3F9F693709B94F92 , $3FEFFC251DFBAC0C ,
$3E104A9B99000000 , $3FA146860E69A571 , $3FEFFB55E40A5C43 ,
$BDB56947C0000000 , $3FA2D865748774AD , $3FEFFA72EFFF95D1 ,
$BDCC348768000000 , $3FA46A396D34121A , $3FEFF97C420A8451 ,
$3DF9E80552000000 , $3FA5FC00E6E4C65C , $3FEFF871DACD8761 ,
$3DD3F11D74000000 , $3FA78DBAA97099EB , $3FEFF753BB18AF95 ,
$3DEC039AF4000000 , $3FA91F65FC0ABC0A , $3FEFF621E370CA7A ,
$3DC53E1F80000000 , $3FAAB101BF74AC2E , $3FEFF4DC54B00181 ,
$3E2114A649000000 , $3FAC428D7DE920E9 , $3FEFF3830F2E9043 ,
$3E0ADF0EF4000000 , $3FADD40723A3CDFB , $3FEFF21614B9D9AD ,
$BE1D21F591800000 , $3FAF656E1E9E59CD , $3FEFF09565E83D77 ,
$BE14F54D70800000 , $3FB07B612D6BE078 , $3FEFEF0102C634E3 ,
$BE11EFEC9A000000 , $3FB1440118BA7BD0 , $3FEFED58ECF342DA ,
$3E2CC17BA8800000 , $3FB20C96CF0A7EED , $3FEFEB9D24646FA6 ,
$3DE121DBE4000000 , $3FB2D5209628EDF0 , $3FEFE9CDACF99CFF ,
$BDD9ECF610000000 , $3FB39D9F103BF7F7 , $3FEFE7EA854E6B08 ,
$BE004EDE8E000000 , $3FB466116C629E5C , $3FEFE5F3AF4EE201 ,
$BE01821CEC000000 , $3FB52E773C9920C7 , $3FEFE3E92C0E4108 ,
$3E0CDEC726000000 , $3FB5F6D02131F0B2 , $3FEFE1CAFC7F1A24 ,
$BE0EDECE4D000000 , $3FB6BF1B2653648C , $3FEFDF99233C230C ,
$BE02AA4D1C000000 , $3FB787585BC45F0F , $3FEFDD53A01D11D9 ,
$3DFD461592000000 , $3FB84F871E32CF68 , $3FEFDAFA74F16482 ,
$3E2F0CBD72800000 , $3FB917A71D3D2956 , $3FEFD88DA29F302E ,
$BE15832470000000 , $3FB9DFB6C9865B06 , $3FEFD60D2E14A6B1 ,
$BE12E81BF4000000 , $3FBAA7B706BFDBBA , $3FEFD3791484FF50 ,
$BE31394141800000 , $3FBB6FA680A05C27 , $3FEFD0D15A4B8471 ,
$3E171098FF000000 , $3FBC3785EBA12B42 , $3FEFCE15FCEDDCCF ,
$BDFC3519E8000000 , $3FBCFF53302F0590 , $3FEFCB4703B969E1 ,
$3E42F522A5000000 , $3FBDC70FB84AF16E , $3FEFC8646987FC1D ,
$BDEAE9BED8000000 , $3FBE8EB7F8A589E2 , $3FEFC56E3B91CA3A ,
$3E1F8868B2000000 , $3FBF564E87D2330F , $3FEFC264701F9A09 ,
$BE2B07985F800000 , $3FC00EE8835051F4 , $3FEFBF47105F7439 ,
$3E1CBDAA94000000 , $3FC072A05E1D4D8E , $3FEFBC16172A9E36 ,
$3E337C5B90800000 , $3FC0D64DF9619F0D , $3FEFB8D18B635327 ,
$BE3068B5FC800000 , $3FC139F09BC617F5 , $3FEFB5797351DA85 ,
$BE28EA6681800000 , $3FC19D8919FA4EC8 , $3FEFB20DC7DA8AFF ,
$3E36278CEB800000 , $3FC2011719D50B87 , $3FEFAE8E8BD4427F ,
$BE2096DF84000000 , $3FC264993433763A , $3FEFAAFBCBFCA356 ,
$3E29B2534F000000 , $3FC2C810967BBF70 , $3FEFA7557D8D987E ,
$3DD215B4E0000000 , $3FC32B7BFA25C91B , $3FEFA39BAC71954B ,
$BE194DB891000000 , $3FC38EDB9D29B39D , $3FEF9FCE56700A6D ,
$3E27727F7B800000 , $3FC3F22F7C3CCE3A , $3FEF9BED7B8C8D8C ,
$BE20CB3303800000 , $3FC45576971DD530 , $3FEF97F925D53C83 ,
$BE09071106000000 , $3FC4B8B175C71E22 , $3FEF93F14FEB8022 ,
$3E262741E7800000 , $3FC51BDFA7EA30D5 , $3FEF8FD5FE3EFAC8 ,
$3E3F8E16D0C00000 , $3FC57F00E80E6E12 , $3FEF8BA733A1CEB1 ,
$BE076ACBCA000000 , $3FC5E2143B7BC1C2 , $3FEF8764FAD5E9BF ,
$BE10A0F73A000000 , $3FC6451A76411746 , $3FEF830F4AD232D8 ,
$3E3CA11D1BC00000 , $3FC6A8135D7BD143 , $3FEF7EA625EB5AF7 ,
$BE202F2362800000 , $3FC70AFD74071191 , $3FEF7A299D3F182A ,
$3E2B34DCB8000000 , $3FC76DDA08544B5C , $3FEF7599A1AC7ECD ,
$3DF161FF40000000 , $3FC7D0A7BF2D4ABA , $3FEF70F64322DA74 ,
$BE0C49B8B4000000 , $3FC83366DDB3DE23 , $3FEF6C3F7E7C2707 ,
$3E221DA851000000 , $3FC8961743B14290 , $3FEF6775552A6BA2 ,
$3E1AC63EDA000000 , $3FC8F8B851098588 , $3FEF6297CEF0CDD6 ,
$3E427EF489C00000 , $3FC95B4A5B9F2CEB , $3FEF5DA6E7820551 ,
$3E1AE89370000000 , $3FC9BDCC07900146 , $3FEF58A2B0689C82 ,
$3E2EB48C7E000000 , $3FCA203E4A4F950E , $3FEF538B1D392049 ,
$BE2BFD282F000000 , $3FCA829FFAAD0D79 , $3FEF4E603D51F1AA ,
$3E27CCF638000000 , $3FCAE4F1FA80E1B5 , $3FEF492204C5EF9E ,
$BE32435C57800000 , $3FCB4732B72EBC86 , $3FEF43D0890E1E72 ,
$3E10293FEC000000 , $3FCBA9634155F866 , $3FEF3E6BBB6C2EA4 ,
$BE27BB1F92000000 , $3FCC0B82461F65E0 , $3FEF38F3AE6F9AFC ,
$3E227AAEBC000000 , $3FCC6D906FAACF65 , $3FEF3368589E17A2 ,
$BE42E2BCD5000000 , $3FCCCF8C3F74A6C9 , $3FEF2DC9CFB5FA74 ,
$BE16F070AC000000 , $3FCD31773BA218A8 , $3FEF2817FD4D045B ,
$3E2469ADFC000000 , $3FCD935004779E57 , $3FEF2252F59C122D ,
$3DF4F51C18000000 , $3FCDF5164301377A , $3FEF1C7ABDEAA3EF ,
$3E278E44DA000000 , $3FCE56CA4202807C , $3FEF168F51C5D5D5 ,
$3DF49BB5F8000000 , $3FCEB86B4A1B7E9B , $3FEF1090BC4B6800 ,
$BE367BA541000000 , $3FCF19F9369D5E93 , $3FEF0A7EFFDC937F ,
$3E2C0CAB95000000 , $3FCF7B74AB7219D2 , $3FEF045A1219E594 ,
$BE12B77E32000000 , $3FCFDCDC0CA3288D , $3FEEFE220CF5C751 ,
$BDEE0D8CB0000000 , $3FD01F18054C8362 , $3FEEF7D6E54C347D ,
$BE2ECD5B9C000000 , $3FD04FB7F6D35D68 , $3FEEF178A6F9A987 ,
$3E2EB24DE5000000 , $3FD0804E1D369FF2 , $3FEEEB074934FDF0 ,
$3E14A897C4000000 , $3FD0B0D9D7B0D042 , $3FEEE482E14BCDE0 ,
$3E1336C376000000 , $3FD0E15B555E7BEC , $3FEEDDEB6908CA8C ,
$BE03952D90000000 , $3FD111D25EFD48B8 , $3FEED740E7EB8DD6 ,
$3E0FC2A5D4000000 , $3FD1423EF5C7E1BD , $3FEED0835DC24E89 ,
$3E2A88ED37000000 , $3FD172A0EB8361DA , $3FEEC9B2D0EC8288 ,
$BE48CA4CB9400000 , $3FD1A2F7B10B6D70 , $3FEEC2CF55D6117C ,
$3E40144524000000 , $3FD1D3446FD0CD3F , $3FEEBBD8C1D62F96 ,
$BE3ABF810C000000 , $3FD203855B85F89A , $3FEEB4CF57454132 ,
$3E35D4C5D5800000 , $3FD233BBCCA40561 , $3FEEADB2E40746CA ,
$BE2A1B0C58000000 , $3FD263E685B1D714 , $3FEEA68396D87754 ,
$BE277C8DAC000000 , $3FD294061D2EB611 , $3FEE9F41597393C8 ,
$3E1915540E000000 , $3FD2C41A580014CF , $3FEE97EC348FB87F ,
$BE3ABB6D9B000000 , $3FD2F422B2D0990C , $3FEE90843C55B996 ,
$BE3B8EE5D5800000 , $3FD3241F8CEA2836 , $3FEE890962268C49 ,
$BE31CD2982800000 , $3FD35410A8396266 , $3FEE817BAF85C094 ,
$BDFE216AF0000000 , $3FD383F5E08283E2 , $3FEE79DB2A188B0A ,
$BE024AFC30000000 , $3FD3B3CEF6993C0B , $3FEE7227DBF82004 ,
$BE0AA1657C000000 , $3FD3E39BE4767224 , $3FEE6A61C62D5274 ,
$BE1C5B65FA000000 , $3FD4135C898485BB , $3FEE6288EE07FEA5 ,
$3DF23E8978000000 , $3FD44310DE3C284B , $3FEE5A9D54BBD26C ,
$BE22B1D77A000000 , $3FD472B8976D498D , $3FEE529F06CB187D ,
$BE0DAAA348000000 , $3FD4A253CB97EFD1 , $3FEE4A8E007231A2 ,
$BE3322F570800000 , $3FD4D1E2260C3422 , $3FEE426A500F6E33 ,
$3E264758E8000000 , $3FD50163ECA0B337 , $3FEE3A33E996B722 ,
$3E31248627800000 , $3FD530D89A17E007 , $3FEE31EAE3FB917B ,
$BE46C3416CC00000 , $3FD5603FCF8CD8A3 , $3FEE298F502A579B ,
$3E2AB481FF000000 , $3FD58F9A896AA209 , $3FEE2121016E14FC ,
$BE26EB838B000000 , $3FD5BEE77AAF890B , $3FEE18A032EB4DF5 ,
$BDFD159B80000000 , $3FD5EE2734EFEEF5 , $3FEE100CCAA6BD78 ,
$BDDA42E4A0000000 , $3FD61D595BEDEABC , $3FEE0766D944915E ,
$BE143D0DC0000000 , $3FD64C7DD5CC0CD1 , $3FEDFEAE63903034 ,
$BE48C7BDB7000000 , $3FD67B9453CA2122 , $3FEDF5E378482EAE ,
$3E11C0EAD6000000 , $3FD6AA9D844C980A , $3FEDED05F6A23A52 ,
$3E07D52600000000 , $3FD6D99867E90D92 , $3FEDE4160E97B2E2 ,
$3E3924E036800000 , $3FD7088555D3C816 , $3FEDDB13AFB14E37 ,
$BE174B7C3E000000 , $3FD73763C09FBA09 , $3FEDD1FEF5335416 ,
$BE17943AD0000000 , $3FD766340685C982 , $3FEDC8D7CCF2567A ,
$3E279DD614000000 , $3FD794F5F7522B88 , $3FEDBF9E402AA5C3 ,
$3E17B64F32000000 , $3FD7C3A939C32D81 , $3FEDB652607E0DB1 ,
$BE32BEA5CE800000 , $3FD7F24DB825141C , $3FEDACF43268B5B0 ,
$3E1733C024000000 , $3FD820E3B8BF15A0 , $3FEDA383A7AED887 ,
$BE4EAC0FC9400000 , $3FD84F6A51D077B3 , $3FED9A00EFD84537 ,
$3E4ACA3733800000 , $3FD87DE2F4704F98 , $3FED906BBF17F4DA ,
$BE1910C4F0000000 , $3FD8AC4B7DC0D986 , $3FED86C4862B5D6E ,
$BE033BB860000000 , $3FD8DAA52B4DC041 , $3FED7D0B0374A559 ,
$BE469E1507000000 , $3FD908EF408AD220 , $3FED733F5E71C3BC ,
$3E4CFFACF0800000 , $3FD9372AB7784D36 , $3FED696161D786C9 ,
$BE58629D9F000000 , $3FD965552B0849AB , $3FED5F7190EEAE23 ,
$3E14150000000000 , $3FD99371687C64F3 , $3FED556F5155D9DD ,
$BE4BD37AAD800000 , $3FD9C17CF40715CB , $3FED4B5B2CAF8386 ,
$3E5D02CDE7000000 , $3FD9EF79EA4D995D , $3FED4134AC5EB246 ,
$BE110547AC000000 , $3FDA1D653D9ADF5E , $3FED36FC7D291602 ,
$BE401A1A22800000 , $3FDA4B40F9C0120B , $3FED2CB22B45236B ,
$3E23CE2BAC000000 , $3FDA790CE2056B9A , $3FED2255C3AE11A5 ,
$BDFCCB4A60000000 , $3FDAA6C828DB4EA8 , $3FED17E774D4E3E2 ,
$3E25DB4B00000000 , $3FDAD47321F29847 , $3FED0D672BC0B122 ,
$3E232F6A6E000000 , $3FDB020D7A285E23 , $3FED02D4FB84D334 ,
$3E5CF8E39BC00000 , $3FDB2F97C27F7494 , $3FECF830C2248C5E ,
$3E18927BB0000000 , $3FDB5D10129A750A , $3FECED7AF22CB105 ,
$BE33DEC3C1000000 , $3FDB8A77F8D0BBC5 , $3FECE2B32E50D6CD ,
$BE326BA536000000 , $3FDBB7CF08F0290D , $3FECD7D98FCF3B1E ,
$3E223C568E000000 , $3FDBE51524E3AA53 , $3FECCCEE1DA3D56E ,
$BE2F3B3AF0000000 , $3FDC1249C1F5F2F6 , $3FECC1F0F95E1E24 ,
$BE31286A47000000 , $3FDC3F6D2EF7054B , $3FECB6E20FF37E81 ,
$3E2641214E000000 , $3FDC6C7F594003D9 , $3FECABC165BF1B60 ,
$3E40CDA7C9000000 , $3FDC997FF2BFFCCB , $3FECA08F0DEE434C ,
$BE35557AC9000000 , $3FDCC66E7B42E8F1 , $3FEC954B28BCA62E ,
$3E3555EB62000000 , $3FDCF34BCCC567A1 , $3FEC89F57F6E20F3 ,
$BE34E0E361000000 , $3FDD2016CBB5E39A , $3FEC7E8E59999E1F ,
$3E2446DA1E000000 , $3FDD4CD039D0ED05 , $3FEC731585F970EB ,
$3E2103D328000000 , $3FDD797767638DEC , $3FEC678B3174AFE1 ,
$3E35814D60000000 , $3FDDA60C7AE9DC22 , $3FEC5BEF522BE6FB ,
$BE25E2321E000000 , $3FDDD28F054CBB3F , $3FEC5042052C8C42 ,
$BE2A259FFE000000 , $3FDDFEFF54854631 , $3FEC44833611BC7D ,
$BE04F28D80000000 , $3FDE2B5D34665B35 , $3FEC38B2F278EA7E ,
$BDBDE57100000000 , $3FDE57A86D137F20 , $3FEC2CD1493D05C2 ,
$3E2E0D8D14000000 , $3FDE83E0FFB7BFB4 , $3FEC20DE3A08EA07 ,
$BE312A858E000000 , $3FDEB0067E48BAF4 , $3FEC14D9E2BD511E ,
$3E49A17403000000 , $3FDEDC19997A4431 , $3FEC08C413089B2E ,
$3E268C8636000000 , $3FDF0819163D1BC0 , $3FEBFC9D21568F32 ,
$3E24CC5EB8000000 , $3FDF3405A482E11D , $3FEBF064DD580FC9 ,
$BE4FCE7CD8000000 , $3FDF5FDE8F3F11D4 , $3FEBE41B798F6B97 ,
$BE2AF81690000000 , $3FDF8BA4C98A9816 , $3FEBD7C0B1A7F14B ,
$3DE6E39E20000000 , $3FDFB7575D1EA750 , $3FEBCB54CAC5DDE5 ,
$3E330F9256000000 , $3FDFE2F665DCD168 , $3FEBBED7BD1E17B0 ,
$3E0626DE20000000 , $3FE00740CA0D5FBB , $3FEBB2499F9FE7A3 ,
$3E15CC7030000000 , $3FE01CFC8AFEEA0E , $3FEBA5AA650DD495 ,
$BDF6191E60000000 , $3FE032AE54FE4057 , $3FEB98FA2065A5E6 ,
$BE06B14850000000 , $3FE0485624C328C8 , $3FEB8C38D39737BC ,
$BE211FBC3A000000 , $3FE05DF3E66A716D , $3FEB7F668A580FD0 ,
$BE40ECA7F0000000 , $3FE07387825589EC , $3FEB728352C44517 ,
$BE68073BC9E00000 , $3FE089109EF1284D , $3FEB658F630112ED ,
$BE49DCF0AD000000 , $3FE09E9051603E29 , $3FEB588A13AB750F ,
$BE206EA9F0000000 , $3FE0B405820E78E7 , $3FEB4B740D3CC07B ,
$BE136A8D0C000000 , $3FE0C9704A1EA4E5 , $3FEB3E4D40F5524D ,
$3E163D1F30000000 , $3FE0DED0BC01A533 , $3FEB3115A3A628AF ,
$3E5F3181F1400000 , $3FE0F4270E4787BF , $3FEB23CD1314C779 ,
$BE2F269B78000000 , $3FE109723E75C5CF , $3FEB167430CFEBDB ,
$3E41D84DC0800000 , $3FE11EB36BC9DB52 , $3FEB090A4915EE88 ,
$BE408E6006800000 , $3FE133E9BA0061D8 , $3FEAFB8FE69A6527 ,
$3E4CDA72AB000000 , $3FE14915D557A7C9 , $3FEAEE049BC0AEE0 ,
$BE1F32F950000000 , $3FE15E36DFB6BB55 , $3FEAE068F6991699 ,
$3E3138092D000000 , $3FE1734D6F34D7F0 , $3FEAD2BC96C1E1F5 ,
$3E56B382DD400000 , $3FE188595AE376A5 , $3FEAC4FF962BDB6D ,
$BE3F12FAFA000000 , $3FE19D59F592A587 , $3FEAB7326685EB57 ,
$BE32909E5A000000 , $3FE1B2500AED7AC6 , $3FEAA954823CF815 ,
$BE6D66A897800000 , $3FE1C73AA0150CF9 , $3FEA9B668FB0503F ,
$3E4311EA86000000 , $3FE1DC1B7DB74DB1 , $3FEA8D675D9C6CC8 ,
$BE041C02B8000000 , $3FE1F0F08A1A06A4 , $3FEA7F5853BB4309 ,
$BE5CA1F4ED000000 , $3FE205BA57211271 , $3FEA71391146958F ,
$BE3910CE77000000 , $3FE21A7988F8326B , $3FEA63092626202F ,
$3E62BFADBEE00000 , $3FE22F2DC71AFAB6 , $3FEA54C8CD9FD0D9 ,
$BE45F1C02A800000 , $3FE243D5DF4AFB93 , $3FEA4678DBBE5E73 ,
$BE1DB12B90000000 , $3FE2587347F493A4 , $3FEA38184DB0DF23 ,
$BE17B29E00000000 , $3FE26D05490F2F61 , $3FEA29A7A2F40B49 ,
$BE2B3DDCA4000000 , $3FE2818BE6930629 , $3FEA1B26D8F070D7 ,
$3E2E112744000000 , $3FE2960730FF2BCD , $3FEA0C95E3DF5E0E ,
$BE35269766000000 , $3FE2AA76DAFCBBF4 , $3FE9FDF4FAE1DF6F ,
$BE309777E1000000 , $3FE2BEDB1B6B4E15 , $3FE9EF43F6CBE162 ,
$3E3AE2051F000000 , $3FE2D333E4617F25 , $3FE9E082E148680E ,
$BE436F6CED800000 , $3FE2E780CB47180E , $3FE9D1B207F383C3 ,
$BE323FDC6B000000 , $3FE2FBC23FBA2F44 , $3FE9C2D1197130A7 ,
$3DEBC540E0000000 , $3FE30FF7FD6D967D , $3FE9B3E0478B961B ,
$BE3CFB4ED7000000 , $3FE32421DA0BF0E9 , $3FE9A4DFB1C89326 ,
$3E555802AEC00000 , $3FE3384042A92B1D , $3FE995CF06920D11 ,
$3E360719E4000000 , $3FE34C52608E3A92 , $3FE986AEE6D6837E ,
$BE1CBF2E48000000 , $3FE36058AC8863B6 , $3FE9777EF832C986 ,
$3E49061C32000000 , $3FE374533AB707D0 , $3FE9683F2AD7E2EC ,
$BE4DA84DFE000000 , $3FE3884160F9488F , $3FE958F000FDD50A ,
$3E292E8A74000000 , $3FE39C23EBA6B22A , $3FE94990DD9CEE51 ,
$BE2BFF5D9A000000 , $3FE3AFFA20756BDD , $3FE93A225056084A ,
$3DB4C46200000000 , $3FE3C3C4498E98EB , $3FE92AA41FBB951C ,
$BE3E4613E9000000 , $3FE3D782261DFF62 , $3FE91B167E92D706 ,
$3E10EB2964000000 , $3FE3EB33ED579BBE , $3FE90B794146043C ,
$BE260ABEC2000000 , $3FE3FED94C834D8A , $3FE8FBCCA9583479 ,
$3E46954977000000 , $3FE4127281DDAC03 , $3FE8EC1085083553 ,
$3E2A16FEC2000000 , $3FE425FF1F841235 , $3FE8DC452CA328D3 ,
$BE427BCDD3000000 , $3FE4397F44AA44F2 , $3FE8CC6A8771E165 ,
$BE360DDED4000000 , $3FE44CF317A563DB , $3FE8BC8076122736 ,
$BE59A8F405C00000 , $3FE4605A2B02D705 , $3FE8AC875232F3EF ,
$3E432777DC000000 , $3FE473B532BC5A67 , $3FE89C7E8713120C ,
$BE51418A7B000000 , $3FE4870306CA20E2 , $3FE88C670A0EA774 ,
$BE3FED182E000000 , $3FE49A44886B5340 , $3FE87C401FDF05E5 ,
$3E486144D8000000 , $3FE4AD796EA1410C , $3FE86C0A04DBACC5 ,
$3DE1BC2E60000000 , $3FE4C0A14640D2AF , $3FE85BC51AA114C2 ,
$BE3F53D2FE000000 , $3FE4D3BC5AAA8CD5 , $3FE84B7121B30A13 ,
$BE12E100A0000000 , $3FE4E6CAB91556BE , $3FE83B0E0E6B6CCC ,
$BE2FA58C62000000 , $3FE4F9CC1C69FDDE , $3FE82A9C1C1AB463 ,
$3DEBB491E0000000 , $3FE50CC09FDCBD92 , $3FE81A1B3342F858 ,
$3E3A115410000000 , $3FE51FA82C3AA029 , $3FE8098B67EA8509 ,
$3E4AB0A5D3000000 , $3FE53282B20B96B6 , $3FE7F8ECC7919530 ,
$BE3CBA0438000000 , $3FE5454FE43A7D7C , $3FE7E83F96AF78A0 ,
$BE20DD83A4000000 , $3FE5581033A81573 , $3FE7D783712E20EC ,
$BE3E9A8299000000 , $3FE56AC33FBB8253 , $3FE7C6B8ACF90FA6 ,
$3E2225C4AA000000 , $3FE57D6939D4B513 , $3FE7B5DF1DA18065 ,
$BE482E66E0000000 , $3FE59001B9E64D79 , $3FE7A4F72157CFDF ,
$3E551A6A35400000 , $3FE5A28D5B36D597 , $3FE794002A7C9023 ,
$3E513917F4000000 , $3FE5B50B4E10BEC1 , $3FE782FAF6DC7BA2 ,
$3E149310CC000000 , $3FE5C77BC15AB4EF , $3FE771E75C43942E ,
$3E124D493C000000 , $3FE5D9DEE9DE49DB , $3FE760C529BC17B0 ,
$BE504638F7000000 , $3FE5EC347044E0F4 , $3FE74F94B0AF9720 ,
$BE23F41B28000000 , $3FE5FE7CB834600C , $3FE73E55936A5160 ,
$BE1A5F6F5C000000 , $3FE610B7515D1562 , $3FE72D083B8214EB ,
$3E319FB2E0000000 , $3FE622E459EAFBC1 , $3FE71BAC8C7B0592 ,
$BE356D2C2B000000 , $3FE6350396FE4E62 , $3FE70A42BEC51665 ,
$BE33C156C2000000 , $3FE64715385BED93 , $3FE6F8CAA4969708 ,
$BE2F23E576000000 , $3FE659191D2FD57F , $3FE6E7445D74F711 ,
$3E11E4BE38000000 , $3FE66B0F41D484C4 , $3FE6D5AFECD4938D ,
$BE4397CC8D800000 , $3FE67CF76EAC73DF , $3FE6C40D89625F63 ,
$BE3202F686000000 , $3FE68ED1E0990551 , $3FE6B25CF728C350 ,

: SC-ROW ( n -- r r r ) 3 * cells SC-TABLE + {: p:^n :}
   p @ TRIG-BITS  p cell+ @ TRIG-BITS  p 2 cells + @ TRIG-BITS ;

\ The full 128-bit product of two 64-bit naturals, low word first.
: WIDE-MUL ( n n -- n n )
   {: a:n b:n :}
   a $FFFFFFFF and {: a0:n :}  a 32 rshift {: a1:n :}
   b $FFFFFFFF and {: b0:n :}  b 32 rshift {: b1:n :}
   a0 b0 * {: p00:n :}  a0 b1 * {: p01:n :}  a1 b0 * {: p10:n :}
   p00 32 rshift  p01 $FFFFFFFF and +  p10 $FFFFFFFF and + {: mid:n :}
   p00 $FFFFFFFF and  mid 32 lshift or
   a1 b1 *  p01 32 rshift +  p10 32 rshift +  mid 32 rshift + ;

\ The carry out of s = a + b: 1 when s, unsigned, is below a.
: SUM-CARRY ( n n -- n )
   {: s:n a:n :}
   s a U< bool>n negate ;

\ ( m i -- c0 c1 c2 ): the low 192 bits, c0 lowest, of m (T[i] 2^128 + T[i+1]
\ 2^64 + T[i+2]) + floor(m T[i+3]/2^64); T[i] is INV-2PI-TABLE's word i, T[-1] 0.
: WIDE-SUM ( n n -- n n n )
   {: m:n i:n :}
   m i 3 + INV-2PI WIDE-MUL nip {: vh:n :}
   m i 2 + INV-2PI WIDE-MUL {: ul:n uh:n :}
   ul vh + {: c0:n :}
   uh  c0 ul SUM-CARRY + {: c1a:n :}
   m i 1+ INV-2PI WIDE-MUL {: wl:n wh:n :}
   c1a wl + {: c1:n :}
   wh  c1 wl SUM-CARRY + {: c2:n :}
   i 0< if c0 c1 c2 exit then
   c0 c1  m i INV-2PI * c2 + ;

\ ( x -- c1 c0 ): frac(x/(2 pi)) 2^128 truncated, for x above 2 pi.
: WIDE-FRACTION ( r -- n n )
   {: x:r :}
   x SPLIT {: m:n e:n :}
   e 1074 <= if -1 1075 e - else e 1075 - 64 / dup 64 * 1139 + e - then
   {: i:n sh:n :}
   m i WIDE-SUM {: c0:n c1:n c2:n :}
   sh 64 = if c2 c1 exit then
   c2 64 sh - lshift  c1 sh rshift or
   c1 64 sh - lshift  c0 sh rshift or ;

\ c's leading 53 bits as a double, truncated, where c's top bit weighs
\ 2^(f - 1076).
: TRUNC-DOUBLE ( n n -- r )
   {: c:n f:n :}
   c 0= if 0.0 exit then
   c leading-zeros {: g:n :}
   f 53 - g - 52 lshift  c g lshift 1 lshift 12 rshift  or TRIG-BITS ;

\ ( c1 c0 -- h l ): c1 2^-64 + c0 2^-128 as a double-double, truncated.
: SET-DD ( n n -- r r )
   {: c1:n c0:n :}
   c1 0<> if
      c1 leading-zeros {: e:n :}
      e 0<> if c1 e lshift  c0 64 e - rshift or else c1 then {: d1:n :}
      c0 e lshift {: d0:n :}
      $3FE e - {: f:n :}
      f 52 lshift  d1 1 lshift 12 rshift  or TRIG-BITS
      d1 53 lshift  d0 11 rshift  or  f TRUNC-DOUBLE exit
   then
   c0 0= if 0.0 0.0 exit then
   c0 leading-zeros {: e:n :}
   $3FE 64 - e - {: f:n :}
   e 63 = if 0 else c0 e 1+ lshift then {: d:n :}
   f 52 lshift  d 12 rshift  or TRIG-BITS
   d 52 lshift  f TRUNC-DOUBLE ;

\ x/(2 pi), x above 0x1.d12ed0af1a27ep-27 and up to 0x1.921fb54442d17p+2, as
\ h + l by a double-double 1/(2 pi).
: NEAR-HL ( r -- r r )
   {: x:r :}
   $3FC45F306DC9C883 TRIG-BITS {: ch:r :}
   ch x f* {: h:r :}
   h  $BC66B01EC5417056 TRIG-BITS x  ch x h fnegate fma  fma ;

\ ( h l i -- h l i reflected ): R past 1/8 taken as 1/4 - R.
: TAN-REFLECT ( r r n -- r r n bool )
   {: h:r l:r i:n :}
   i $100 and 0= if h l i false exit then
   $3F40000000000000 TRIG-BITS h f-  l fnegate  $1FF i -  true ;

\ ( r1 r0 -- r1 r0 flip ): a quarter's fraction r1 2^64 + r0 below 2^126,
\ taken as 2^126 less it from 2^125 up.
: REFLECT-REST ( n n -- n n bool )
   {: r1:n r0:n :}
   r1 $2000000000000000 and 0= if r1 r0 false exit then
   $4000000000000000 r1 -  r0 0<> bool>n +  r0 negate  true ;

\ REDUCE-FAST above 0x1.921fb54442d17p+2: the quarter and the fold come off
\ the 128-bit integer fraction, so R keeps every bit down to 2^-128.
: WIDE-REDUCE ( r -- r r n n bool )
   {: x:r :}
   x WIDE-FRACTION {: c1:n c0:n :}
   c1 $3FFFFFFFFFFFFFFF and c0 REFLECT-REST {: r1:n r0:n flip:bool :}
   r1 r0 SET-DD {: h:r l:r :}
   h 2048.0 f* f>s 255 min {: i:n :}
   i s>f  $BF40000000000000 TRIG-BITS  h fma  l  i  c1 62 rshift  flip ;

\ ( x -- h l i q flip ): x/(2 pi) mod 1 = q/4 + R, or q/4 + 1/4 - R for flip;
\ R = i/2^11 + h + l <= 1/8, 0 <= h <= 2^-11; |x| above 0x1.d12ed0af1a27ep-27.
: REDUCE-FAST ( r -- r r n n bool )
   {: x:r :}
   x $401921FB54442D17 TRIG-BITS f> if x WIDE-REDUCE exit then
   x NEAR-HL {: h0:r l0:r :}
   h0 2048.0 f* f>s {: i0:n :}
   i0 s>f  $BF40000000000000 TRIG-BITS  h0 fma  l0
   i0 $1FF and TAN-REFLECT {: h:r l:r i:n flip:bool :}
   h l i  i0 9 rshift  flip ;

\ a (bh + bl) as h + l, its error below ulp(l).
: S-MUL ( r r r -- r r )
   {: a:r bh:r bl:r :}
   a bh f* {: h:r :}
   h  a bl  a bh h fnegate fma  fma ;

\ (ah + al)(bh + bl) - al bl as h + l.
: D-MUL ( r r r r -- r r )
   {: ah:r al:r bh:r bl:r :}
   ah bh f* {: h:r :}
   h  ah bl  al bh  ah bh h fnegate fma  fma  fma ;

\ (bh + bl)/(ah + al) as h + l, Karp-Markstein's correction of bh/ah.
: DD-DIV ( r r r r -- r r )
   {: bh:r bl:r ah:r al:r :}
   1.0 ah f/ {: y:r :}
   bh y f* {: h:r :}
   h  y  ah h fnegate bh fma  al h fnegate bl fma  f+  f* ;

\ sin 2 pi x and cos 2 pi x for x = xh + xl, -2^-24 < x < 2^-11 + 2^-24, from
\ u = x^2.
: SIN-FAST ( r r r r -- r r )
   {: xh:r xl:r uh:r ul:r :}
   $C05331554CA19669 TRIG-BITS uh $405466BC678D8D63 TRIG-BITS fma
   uh $C044ABBCE625BE53 TRIG-BITS fma  uh ul S-MUL {: h0:r l0:r :}
   $401921FB54442D18 TRIG-BITS h0 FAST-TWO-SUM {: h:r t:r :}
   h  l0 $3CB1A62645446203 TRIG-BITS t f+ f+  xh xl D-MUL ;

: COS-FAST ( r r -- r r )
   {: uh:r ul:r :}
   $C0555A5C590F9E6A TRIG-BITS uh $40503C1F080AD892 TRIG-BITS fma
   uh $C033BD3CC9BE45DE TRIG-BITS fma  uh ul S-MUL {: h0:r l0:r :}
   1.0 h0 FAST-TWO-SUM {: h:r t:r :}
   h  l0 $BB2923015C000000 TRIG-BITS t f+ f+ ;

\ a (ah + al) + b (bh + bl) as h + l.
: MIXED-SUM ( r r r r r r -- r r )
   {: a:r ah:r al:r b:r bh:r bl:r :}
   a ah al S-MUL {: p:r pl:r :}
   b bh bl S-MUL {: q:r ql:r :}
   p q FAST-TWO-SUM {: h:r t:r :}
   h  t pl ql f+ f+ ;

\ ( h l i -- sh sl ch cl ): sin 2 pi R and cos 2 pi R at R = i/2^11 + h + l,
\ from row i and the polynomials.
: SINCOS-KERNEL ( r r n -- r r r r )
   {: h0:r l0:r i:n :}
   i SC-ROW {: d:r s0:r c0:r :}
   h0 d f-  l0 FAST-TWO-SUM {: h:r l:r :}
   h h f* {: uh:r :}
   h h f+  l  h h uh fnegate fma  fma {: ul:r :}
   h l uh ul SIN-FAST {: sh:r sl:r :}
   uh ul COS-FAST {: ch:r cl:r :}
   s0 ch cl c0 sh sl MIXED-SUM
   c0 ch cl s0 fnegate sh sl MIXED-SUM ;

\ ( h l i cot -- h l ): tan 2 pi R, or its reciprocal for cot.
: TAN-KERNEL ( r r n bool -- r r )
   {: h:r l:r i:n cot:bool :}
   h l i SINCOS-KERNEL {: h1:r l1:r h2:r l2:r :}
   cot if h2 l2 h1 l1 else h1 l1 h2 l2 then DD-DIV ;

\ ( x -- r bool ): the fast path's answer, and whether both ends of its error
\ bound, |x| above 0x1.d12ed0af1a27ep-27, round alike.
: TAN-FAST ( r -- r bool )
   {: x:r :}
   x fabs REDUCE-FAST {: h:r l:r i:n q:n reflected:bool :}
   q 1 and 1 = {: half:bool :}
   i 0= h $3DA0000000000000 TRIG-BITS f< and if 0.0 false exit then
   h l i half reflected xor TAN-KERNEL {: th:r tl:r :}
   half x f0< xor if th fnegate tl fnegate else th tl then {: sh:r sl:r :}
   sh $3BD1A00000000000 TRIG-BITS f* {: err:r :}
   sh sl err f- f+ {: lb:r :}  sh sl err f+ f+ {: ub:r :}
   ub  lb ub f= ;

\ ( |x| -- s c q ): sin t and cos t, each h + l rounded, for |x| = q pi/2 + t
\ modulo 2 pi, 0 <= t < pi/2.
: WIDE-SINCOS ( r -- r r n )
   {: a:r :}
   a REDUCE-FAST {: h:r l:r i:n q:n flip:bool :}
   h l i SINCOS-KERNEL {: sh:r sl:r ch:r cl:r :}
   sh sl f+ {: s:r :}  ch cl f+ {: c:r :}
   flip if c s else s c then  q ;

\ sin(t + q pi/2) from sin t and cos t.
: QUARTER-SIN ( r r n -- r )
   {: s:r c:r q:n :}
   q 3 and {: k:n :}
   k 0 = if s exit then
   k 1 = if c exit then
   k 2 = if s fnegate exit then
   c fnegate ;

\ SIN and COS at |x| >= 1647100 by the header's argument; NaN for a NaN or
\ infinite x.
: SIN-WIDE ( r -- r )
   {: x:r :}
   x FINITE? 0= if x x f- exit then
   x fabs WIDE-SINCOS QUARTER-SIN
   x f0< if fnegate then ;

: COS-WIDE ( r -- r )
   {: x:r :}
   x FINITE? 0= if x x f- exit then
   x fabs WIDE-SINCOS 1+ QUARTER-SIN ;

\ 4/pi into W-LO and W-HI, from P-LO and P-HI at the same fraction bits.
: FOUR-BY-PI ( ^u8 -- )
   {: work:^ :}
   1 work T-LO BIGNUM:SET  work PREC 2 * work T-LO BIGNUM:SHL
   work T-LO work T-HI COPY
   work T-LO work P-HI work W-LO work H-LO BIGNUM:DIVIDE drop
   work T-HI work P-LO work W-HI work H-HI BIGNUM:DIVIDE
   if 1 work W-HI BIGNUM:ADD then ;

\ z = 4|x|/pi into H-LO and H-HI, |x| = m 2^e: m times W's ends, scaled.
: OCTANT-Z ( r ^u8 -- )
   {: x:r work:^ :}
   x SPLIT 1075 - {: e:n :}  work U-LO BIGNUM:SET
   work U-LO work W-LO work H-LO BIGNUM:PRODUCT
   work U-LO work W-HI work H-HI BIGNUM:PRODUCT
   e 0< 0= if e work H-LO BIGNUM:SHL  e work H-HI BIGNUM:SHL exit then
   e negate work H-LO BIGNUM:SHR drop
   e negate work H-HI BIGNUM:SHR if 1 work H-HI BIGNUM:ADD then ;

\ floor z's low cell from one end, the end left holding frac z.
: OCTANT-END ( ^n ^n n -- n )
   {: z:^ t:^ g:n :}
   z t COPY  g t BIGNUM:SHR drop  t BIGNUM:CELL
   g t BIGNUM:SHL  t z BIGNUM:DIFF ;

\ The octant n = floor z, and whether both ends of z share it: they lie less
\ than 2^63 apart.
: OCTANT-SPLIT ( ^u8 -- n bool )
   {: work:^ :}
   work H-LO work T-LO work PREC OCTANT-END {: lo:n :}
   work H-HI work T-HI work PREC OCTANT-END {: hi:n :}
   lo  lo hi = ;

\ dst = 2^g - t.
: ONE-LESS ( ^n ^n n -- )
   {: t:^ dst:^ g:n :}
   1 dst BIGNUM:SET  g dst BIGNUM:SHL  t dst BIGNUM:DIFF ;

\ The angle into W-LO and W-HI: frac z pi/4 for an even octant, else
\ (1 - frac z) pi/4.
: OCTANT-ANGLE ( ^u8 n -- )
   {: work:^ n:n :}
   n 1 and 0<> if
      work H-HI work T-LO work PREC ONE-LESS
      work H-LO work T-HI work PREC ONE-LESS
      work T-LO work H-LO COPY  work T-HI work H-HI COPY
   then
   work H-LO work P-LO work W-LO work PREC TIMES-DOWN
   work H-HI work P-HI work W-HI work PREC TIMES-UP ;

\ Horner's [lo, hi] = 1 - u [lo, hi]/(a b), each end from the other's.
: SERIES-STEP ( ^u8 ^n ^n n n -- )
   {: work:^ lo:^ hi:^ a:n b:n :}
   work U-HI hi work T-HI work PREC TIMES-UP
   a work T-HI DIV-UP  b work T-HI DIV-UP
   work U-LO lo work T-LO work PREC TIMES-DOWN
   a work T-LO BIGNUM:DIV drop  b work T-LO BIGNUM:DIV drop
   work T-HI lo work PREC ONE-LESS
   work T-LO hi work PREC ONE-LESS ;

\ Terms enough that the tail's [0, 1] shrinks below 2^-g: u < 1, and each
\ step divides by 2 at least, then by 12.
: SERIES-TERMS ( ^u8 -- n ) PREC 3 / 2 + ;

\ sin t/t = 1 - u/(2 3) (1 - u/(4 5) (...)), from the tail's [0, 1], into
\ H-LO and H-HI.
: SINE-SERIES ( ^u8 -- )
   {: work:^ :}
   0 work H-LO BIGNUM:SET  1 work H-HI BIGNUM:SET
   work PREC work H-HI BIGNUM:SHL
   work SERIES-TERMS {: n:n :}
   n 0 ?do
      n 1- i - 2 * {: k:n :}
      work work H-LO work H-HI k 2 + k 3 + SERIES-STEP
   loop ;

\ cos t = 1 - u/(1 2) (1 - u/(3 4) (...)) into H-LO and H-HI.
: COSINE-SERIES ( ^u8 -- )
   {: work:^ :}
   0 work H-LO BIGNUM:SET  1 work H-HI BIGNUM:SET
   work PREC work H-HI BIGNUM:SHL
   work SERIES-TERMS {: n:n :}
   n 0 ?do
      n 1- i - 2 * {: k:n :}
      work work H-LO work H-HI k 1+ k 2 + SERIES-STEP
   loop ;

\ ( work num-lo num-hi den-lo den-hi -- n bool ): ENDS of the quotient's
\ bounds, R-LO rounded down from num-lo/den-hi, R-HI up from num-hi/den-lo.
: QUOTIENT-ENDS ( ^u8 ^n ^n ^n ^n -- n bool )
   {: work:^ nlo:^ nhi:^ dlo:^ dhi:^ :}
   dlo BIGNUM:BITS 0= if 0 false exit then
   work PREC nlo BIGNUM:SHL  work PREC nhi BIGNUM:SHL
   nlo dhi work R-LO work W-LO BIGNUM:DIVIDE drop
   nhi dlo work R-HI work W-HI BIGNUM:DIVIDE
   if 1 work R-HI BIGNUM:ADD then
   work ENDS ;

\ ( x g work len -- bits agreed ): one pass at g fraction bits.
: TAN-PASS ( r n ^u8 NUM:alloc-byte-len -- n bool )
   drop {: x:r g:n work:^ :}
   g work SLOTS-INIT
   work PI-QUARTER  work FOUR-BY-PI  x work OCTANT-Z
   work OCTANT-SPLIT {: n:n same:bool :}
   same 0= if 0 false exit then
   work n OCTANT-ANGLE  work SQUARES
   work SINE-SERIES
   work W-LO work H-LO work P-LO work PREC TIMES-DOWN
   work W-HI work H-HI work P-HI work PREC TIMES-UP
   work COSINE-SERIES
   n 1+ 2 and 0= if
      work work P-LO work P-HI work H-LO work H-HI QUOTIENT-ENDS
   else
      work work H-LO work H-HI work P-LO work P-HI QUOTIENT-ENDS
   then {: bits:n agreed:bool :}
   n 2 and 0<>  x f0<  xor if bits $8000000000000000 or else bits then
   agreed ;

\ One pass at g bits over g + 64 + max(0, e + 53) fraction bits, |x| = m 2^e.
: TAN-AT ( r n -- r bool )
   {: x:r g:n :}
   x SPLIT nip 1022 - 0 max g + 64 + {: big:n :}
   x big  big SCRATCH-BYTES MEM:BYTES-ALLOC-LEN [: TAN-PASS ;] MEM:WITH-BYTES
   {: bits:n agreed:bool :}
   bits IEEE754:BITS>F64 agreed ;

\ Passes at g = 128, 256, 512 ... bits until both ends agree: the correctly
\ rounded tan of x, |x| above 0x1.d12ed0af1a27ep-27, by the header's argument.
: TAN-SLOW ( r -- r )
   {: x:r :}
   128 begin x over TAN-AT 0= while drop 2 * repeat nip ;

\ sin(y0 + y1 + n pi/2), y1 the tail of y0 and |y0 + y1| <= pi/4.
: SIN-QUARTERS ( r r n -- r ) {: y0:r y1:r n:n :}
   n 3 and {: q:n :}
   q 0 = if y0 y1 KSIN exit then
   q 1 = if y0 y1 KCOS exit then
   q 2 = if y0 y1 KSIN fnegate exit then
   y0 y1 KCOS fnegate ;

public

\ SIN and COS are within 1 ulp of correctly rounded; a NaN or infinite x
\ answers NaN.
: SIN ( r -- r ) {: x:r :}
   x ABS-BITS PIO4-BITS < if x KSIN-DIRECT exit then
   x ABS-BITS MEDIUM-BITS >= if x SIN-WIDE exit then
   x PIO2-REDUCE SIN-QUARTERS ;

: COS ( r -- r ) {: x:r :}
   x ABS-BITS PIO4-BITS < if x 0.0 KCOS exit then
   x ABS-BITS MEDIUM-BITS >= if x COS-WIDE exit then
   x PIO2-REDUCE 1+ SIN-QUARTERS ;

private

$4340000000000000 constant TWO53-BITS   \ 2^53: every double from here up is even

\ pi r as a double-double for |r| <= 1/4: pi's product with r split exactly by
\ fma, pi's own tail times r added, then renormalized for KSIN and KCOS.
: PI-TIMES ( r -- r r ) {: r:r :}
   PI r f* {: h:r :}
   h  PI r h fnegate fma  PI-LO r f* f+  FAST-TWO-SUM ;

\ x = n/2 + r with n = 2x rounded to an integer and |r| <= 1/4, both exact
\ for |x| < 2^53: r is a multiple of x's ulp.
: QUARTER-TURNS ( r -- r n ) {: x:r :}
   x 2.0 f* FROUND {: n:n :}
   x  n s>f 0.5 f*  f-  n ;

public

\ SINPI is sin(pi x) and COSPI cos(pi x), within 1 ulp of correctly rounded
\ as SIN and COS are, and exact wherever the value is 0 or +-1, x a multiple of
\ 1/2. Signs as IEEE 754-2019 9.2.1: sinPi(+n) = +0, sinPi(-n) = -0 and
\ cosPi(n + 1/2) = +0 for an integer n. A NaN or infinite x answers NaN.
: SINPI ( r -- r ) {: x:r :}
   x ABS-BITS TWO53-BITS >= if x 0.0 f* exit then
   x QUARTER-TURNS {: r:r n:n :}
   r f0= n 1 and 0= and if x 0.0 f* exit then
   r PI-TIMES n SIN-QUARTERS ;

: COSPI ( r -- r ) {: x:r :}
   x FINITE? 0= if x INVALID exit then
   x ABS-BITS TWO53-BITS >= if 1.0 exit then
   x QUARTER-TURNS {: r:r n:n :}
   r f0= n 1 and 0<> and if 0.0 exit then
   r PI-TIMES n 1+ SIN-QUARTERS ;

\ The tangent of x radians, correctly rounded; tan(+-0) = +-0. A NaN or an
\ infinity answers NaN.
: TAN ( r -- r )
   {: x:r :}
   x FINITE? 0= if x INVALID exit then
   x ABS-BITS TAN-TINY-BITS <= if x exit then
   x TAN-FAST if exit then drop
   x TAN-SLOW ;

private

\ CORE-MATH's cr_asin (src/binary64/asin/asin.c), its two stages.
\
\ asin.c: Copyright (c) 2022-2026 Alexei Sibidanov <sibid@uvic.ca>.
\ This file is part of the CORE-MATH project
\ (https://core-math.gitlabpages.inria.fr/).
\
\ Permission is hereby granted, free of charge, to any person obtaining a copy
\ of this software and associated documentation files (the "Software"), to deal
\ in the Software without restriction, including without limitation the rights
\ to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
\ copies of the Software, and to permit persons to whom the Software is
\ furnished to do so, subject to the following conditions:
\
\ The above copyright notice and this permission notice shall be included in
\ all copies or substantial portions of the Software.
\
\ THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
\ IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
\ FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
\ AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
\ LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
\ OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
\ SOFTWARE.

\ Row j: c0 + c1 + t (c2 + c3 t + ... + c7 t^5) is asin x / x near x^2 = j/128,
\ in t = x^2 - j/128.
create ASIN-POLY
$3FF0000000000000 , $0000000000000000 , $3FC5555555555555 , $3FB33333333333E4 ,
$3FA6DB6DB6D31F82 , $3F9F1C71F6889397 , $3F96E874B7045B46 , $3F91F753132271E2 ,
$3FF0055A27E0D033 , $BC9D9BA10494C062 , $3FC57C00CB5D6C4D , $3FB37881F5649A75 ,
$3FA759AF49D494DD , $3FA002E1864DDA2E , $3F97C2D5D468CDD9 , $3F9292834C025357 ,
$3FF00ABE0C129E1E , $3C67CEB0EE49D42A , $3FC5A3385D5C7BA5 , $3FB3BF51056F6637 ,
$3FA7DBA76B124B37 , $3FA07BE4B02E94C4 , $3F98A6BB92513F01 , $3F936AFD4C615AEC ,
$3FF0102BCFFD6ACD , $BC8C2294C65D2E86 , $3FC5CAFF17351901 , $3FB407ABBC04FEB3 ,
$3FA86179B8005949 , $3FA0F97520BD4E72 , $3F99950C5C89F3DF , $3F944F2344E7B664 ,
$3FF015A397CF0F1C , $BC8EEBD6CCFE3EE3 , $3FC5F3581BE7B08B , $3FB4519DDF1AE531 ,
$3FA8EB4B6EE35E92 , $3FA17BC85414CD46 , $3F9A8E5895E3FCF9 , $3F953FAFDC629400 ,
$3FF01B2588811EEB , $3C47193E5D0A915F , $3FC61C46A67205D2 , $3FB49D33A6EEAE0B ,
$3FA979438563C014 , $3FA20316AE977F05 , $3F9B9339AFB53AA4 , $3F963D6B02C42D0A ,
$3FF020B1C7DF0575 , $BC8DD547E329C1E5 , $3FC645CE0AB901BB , $3FB4EA79C34FC7A6 ,
$3FAA0B8AC08940EC , $3FA28F9BABD0629B , $3F9CA452CF90A55E , $3F97492B016730EF ,
$3FF026487C8C5D71 , $BC95FD9B68DC3B6E , $3FC66FF1B67D5D70 , $3FB5397D613373EB ,
$3FAAA24BCE3AEB4A , $3FA3219610B150AC , $3F9DC251825103F1 , $3F9863D5A3932532 ,
$3FF02BE9CE0B87CD , $3C7E5D09DA2E0F04 , $3FC69AB5325BC359 , $3FB58A4C3097AAB3 ,
$3FAB3DB3605F46F2 , $3FA3B94821742CAB , $3F9EEDEE7DA72A15 , $3F998E6179A3E9A0 ,
$3FF03195E4C483F1 , $BC95DB10AD66EACB , $3FC6C61C22D908F0 , $3FB5DCF46AB9F2CB ,
$3FABDDF049BB1F4D , $3FA456F7DB6AC768 , $3FA013F738BD7BB3 , $3F9AC9D739783D21 ,
$3FF0374CEA0C0C9F , $BC9917BFF5241C76 , $3FC6F22A497B2EC0 , $3FB63184D8A79DB5 ,
$3FAC83339CAF946E , $3FA4FAEF331019D4 , $3FA0B8917547D678 , $3F9C17533F147E1C ,
$3FF03D0F082AFCC8 , $BC9018BBCDDB49EB , $3FC71EE385EFDF06 , $3FB6880CDA2D3885 ,
$3FAD2DB0CBFAE54D , $3FA5A57C56B50C5E , $3FA16535A40098B2 , $3F9D780730B8EBB8 ,
$3FF042DC6A65FFBF , $BC8C7EA28DCE95D1 , $3FC74C4BD7412F9E , $3FB6E09C6D2B72BC ,
$3FADDD9DCDA253DE , $3FA656F1F62B5001 , $3FA21A5AE2AC77EE , $3F9EED3BCA067F0E ,
$3FF048B53D05907B , $3C9634FFFED6E2A6 , $3FC77A675D1978BE , $3FB73B4435583415 ,
$3FAE9333402EBBF3 , $3FA70FA78FD9F73F , $3FA2D8804D934FE1 , $3FA03C29691A281C ,
$3FF04E99AD5E4BCD , $BC9E97A72FE827E0 , $3FC7A93A5917200C , $3FB7981584731C05 ,
$3FAF4EAC9268FAE2 , $3FA7CFF9C3B19721 , $3FA3A02D9C1E0145 , $3FA10D64A0E56953 ,
$3FF05489E9D99995 , $3C8D177637EC6A2B , $3FC7D8C930314681 , $3FB7F72262F532E4 ,
$3FB0082416E39013 , $3FA8984AAC80DDF4 , $3FA471F3CAF18EB8 , $3FA1EB1CCE6DD570 ,
$3FF05A8621FEB16B , $BC7E5B33B1407C5F , $3FC809186C2E57DD , $3FB8587D99442DC8 ,
$3FB06C23D1DFCB7F , $3FA969024036DD22 , $3FA54E6DD4D2AF33 , $3FA2D62F439F2A31 ,
$3FF0608E867BFF30 , $3C8CBEF5D8580027 , $3FC83A2CBD2D8BA2 , $3FB8BC3AB9724C6E ,
$3FB0D377EF1E0C39 , $3FAA428EB7ADDF84 , $3FA636417BC01FF2 , $3FA3CF8ACC7EB2A0 ,
$3FF066A34930EC8D , $BC9480F445FEDAD1 , $3FC86C0AFB447A74 , $3FB9226E29948D9C ,
$3FB13E44A9B5A3A6 , $3FAB2564FEA8B3FE , $3FA72A2023D92458 , $3FA4D8313CEC3485 ,
$3FF06CC49D38146C , $BC8B55394F4FC07B , $3FC89EB82831FEED , $3FB98B2D2EB9BB23 ,
$3FB1ACB01E9AB414 , $3FAC12012CBD00C6 , $3FA82AC7C1D15C38 , $3FA5F13925C6EDCA ,
$3FF072F2B6F1E601 , $BC92DCBB05419970 , $3FC8D2397127AEBB , $3FB9F68DF88DA51D ,
$3FB21EE26A4F62A1 , $3FAD08E707F7AE6F , $3FA93903DEE3FEB0 , $3FA71BCFB5C57B59 ,
$3FF0792DCC0FBD20 , $BC75BF23EE4F9D54 , $3FC9069430AB508A , $3FBA64A7ADB4CD85 ,
$3FB29505C8B48349 , $3FAE0AA2921CFA60 , $3FAA55AEB46F4322 , $3FA8593ACAD3BECE ,
$3FF07F76139F761D , $3C9FA1046481BB82 , $3FC93BCDF091CCA6 , $3FBAD59278EDC42F ,
$3FB30F46B7261652 , $3FAF17C8A17C843E , $3FAB81B2619E15B5 , $3FA9AADB395F5AE4 ,
$3FF085CBC61783C1 , $3C90A6E9EFA20176 , $3FC971EC6C1531E4 , $3FBB496797068912 ,
$3FB38DD419140184 , $3FB0187BC3357BBB , $3FACBE0A3DCAFE26 , $3FAB122F4FA499D0 ,
$3FF08C2F1D638E4C , $3C7B47C159534A3D , $3FC9A8F592078624 , $3FBBC04165B57AB2 ,
$3FB410DF5F4BED1D , $3FB0AB6BDF478C71 , $3FAE0BC44A945C64 , $3FAC90D59BCD5701 ,
$3FF092A054F1A2FC , $BC92F657224E9830 , $3FC9E0EF87243A2C , $3FBC3A3B7366A278 ,
$3FB4989CB22E2175 , $3FB1450E5BA7AD39 , $3FAF6C02C8F0EF93 , $3FAE288FFC8D182C ,
$3FF0991FA9BFFBF4 , $BC5CA1140A1ABBF4 , $3FCA19E0A8823B80 , $3FBCB772900F9C24 ,
$3FB525431F0CBB2E , $3FB1E5C2D06804E1 , $3FB06FFEFA7AA6B8 , $3FAFDB4704DCA347 ,
$3FF09FAD5A6B68F9 , $3C7AA1F06E92964E , $3FCA53CF8E28C50E , $3FBD3804DF1DE350 ,
$3FB5B70CC8FA98DC , $3FB28DEF298C979B , $3FB13482F6347EEB , $3FB0D586DE48358C ,
$3FF0A649A73E61F2 , $3C874AC0D817E9C7 , $3FCA8EC30DC93891 , $3FBDBC11EA950625 ,
$3FB64E371D5616D3 , $3FB33E0023936249 , $3FB204426263066A , $3FB1CD12E4629723 ,
$3FF0ACF4D240CCC4 , $3C9DA890F3B40BD3 , $3FCACAC23DA07797 , $3FBE43BAB7741A98 ,
$3FB6EB030C631819 , $3FB3F669D2EB516E , $3FB2E0006AE505AE , $3FB2D58204457C82 ,
$3FF0B3AF1F4880BB , $3C7F450FB78D32BA , $3FCB07D4778263AF , $3FBECF21DB7BE0EF ,
$3FB78DB5465013E4 , $3FB4B7A8376F0996 , $3FB3C88F9F2EF221 , $3FB3F02AD9EB9753 ,
$3FF0BA78D40A9260 , $BC957B07A441E242 , $3FCB46015C126262 , $3FBF5E6B94713F3D ,
$3FB836967D0AFECF , $3FB5823FDD1707B9 , $3FB4BED355269DC2 , $3FB51E83065121CF ,
$3FF0C152382D7366 , $BC9EE6913347C2A6 , $3FCB8550D62BFB6E , $3FBFF1BDE0FA3CAD ,
$3FB8E5F3AB550989 , $3FB656BE8B38EBAF , $3FB5C3C13008A099 , $3FB662225A1B4F77 ,

: POLY-AT ( n n -- r )
   {: j:n i:n :} j 8 * i + cells ASIN-POLY + @ TRIG-BITS ;

\ sin(k pi/64) for k = 0..32, the high part then the low part.
create SIN-TABLE
$0000000000000000 , $0000000000000000 ,
$3FA91F65F10DD814 , $BC2912BD0D569A90 ,
$3FB917A6BC29B42C , $BC3E2718D26ED688 ,
$3FC2C8106E8E613A , $3C513000A89A11E0 ,
$3FC8F8B83C69A60B , $BC626D19B9FF8D82 ,
$3FCF19F97B215F1B , $BC642DEEF11DA2C4 ,
$3FD294062ED59F06 , $BC75D28DA2C4612D ,
$3FD58F9A75AB1FDD , $BC1EFDC0D58CF620 ,
$3FD87DE2A6AEA963 , $BC672CEDD3D5A610 ,
$3FDB5D1009E15CC0 , $3C65B362CB974183 ,
$3FDE2B5D3806F63B , $3C5E0D891D3C6841 ,
$3FE073879922FFEE , $BC8A5A014347406C ,
$3FE1C73B39AE68C8 , $3C8B25DD267F6600 ,
$3FE30FF7FCE17035 , $BC6EFCC626F74A6F ,
$3FE44CF325091DD6 , $3C68076A2CFDC6B3 ,
$3FE57D69348CECA0 , $BC875720992BFBB2 ,
$3FE6A09E667F3BCD , $BC8BDD3413B26456 ,
$3FE7B5DF226AAFAF , $BC70F537ACDF0AD7 ,
$3FE8BC806B151741 , $BC82C5E12ED1336D ,
$3FE9B3E047F38741 , $BC830EE286712474 ,
$3FEA9B66290EA1A3 , $3C39F630E8B6DAC8 ,
$3FEB728345196E3E , $BC8BC69F324E6D61 ,
$3FEC38B2F180BDB1 , $BC76E0B1757C8D07 ,
$3FECED7AF43CC773 , $BC5E7B6BB5AB58AE ,
$3FED906BCF328D46 , $3C7457E610231AC2 ,
$3FEE212104F686E5 , $BC8014C76C126527 ,
$3FEE9F4156C62DDA , $3C8760B1E2E3F81E ,
$3FEF0A7EFB9230D7 , $3C752C7ADC6B4989 ,
$3FEF6297CFF75CB0 , $3C7562172A361FD3 ,
$3FEFA7557F08A517 , $BC87A0A8CA13571F ,
$3FEFD88DA3D12526 , $BC887DF6378811C7 ,
$3FEFF621E3796D7E , $BC6C57BC2E24AA15 ,
$3FF0000000000000 , $0000000000000000 ,

: TABLE-SIN ( n -- r r ) 2 * cells SIN-TABLE + {: p:^n :}
   p @ TRIG-BITS  p cell+ @ TRIG-BITS ;

\ The second stage's series of asin v / v in v^2: five double-double
\ coefficients, then three doubles.
create ASIN-TAYLOR
$3FF0000000000000 , $B93FC2C76456515B ,
$3FC5555555555555 , $3C65555555623513 ,
$3FB3333333333333 , $3C49997E3427441B ,
$3FA6DB6DB6DB6DB7 , $BC1CB95FF08658E6 ,
$3F9F1C71C71C6D5B , $3C3B125BCCDCC89E ,

: TAYLOR-AT ( n -- r r ) 2 * cells ASIN-TAYLOR + {: p:^n :}
   p @ TRIG-BITS  p cell+ @ TRIG-BITS ;

: TAYLOR-TAIL ( r -- r )
   {: v2:r :}
   $3F8CA8355D39BB67 TRIG-BITS v2 f*  $3F91C4EA7A15C997 TRIG-BITS f+  v2 f*
   $3F96E8BA2EC8CB69 TRIG-BITS f+  v2 f* ;

\ pi/64 in three parts; times an integer of magnitude at most 32, the first
\ two stay exact.
: PI64-HI ( -- r ) $3FA921FB54442D00 TRIG-BITS ;
: PI64-MID ( -- r ) $3CA8469898CC5180 TRIG-BITS ;
: PI64-LO ( -- r ) $B99FC8F8CBB5BF6C TRIG-BITS ;

$3E57137449123EF6 constant ASIN-TINY-BITS   \ below: asin x rounds to x

\ The nearest integer to 0 <= r < 2^51, ties to even: adding 2^52 rounds r to
\ the unit.
: ROUND-EVEN ( r -- n )
   $4330000000000000 TRIG-BITS f+ IEEE754:F64>BITS $4330000000000000 - ;

\ (xh + xl)(ch + cl) as a high and a low part.
: DD-MUL ( r r r r -- r r )
   {: xh:r xl:r ch:r cl:r :}
   ch xh f* {: hh:r :}
   hh  cl xh f*  ch xl f*  f+  ch xh hh fnegate fma  f+ ;

: DD-ADD ( r r r r -- r r )
   {: xh:r xl:r yh:r yl:r :}
   xh yh FAST-TWO-SUM {: sh:r sl:r :}
   sh  xl yl f+ sl f+ ;

\ |x| <= 1/2: ( z zl t j eps ) for z = x, t = x^2 - j/128 by fma.
: INNER-REDUCE ( r -- r r r n r )
   {: x:r :}
   x x f* 128.0 f* ROUND-EVEN {: j:n :}
   x x  -7 POW2 fnegate j s>f f*  fma {: t:r :}
   x 0.0 t j  x t f* fabs $3CB7700000000000 TRIG-BITS f* ;

\ 1/2 < |x| < 1: ( z zl t j eps ) for z = -sign(x) sqrt(2 - 2|x|) + zl and
\ t = (2 - 2|x|)/4 - j/128.
: OUTER-REDUCE ( r -- r r r n r )
   {: x:r :}
   2.0  2.0 x fabs f*  f- {: w:r :}
   w 32.0 f* ROUND-EVEN {: j:n :}
   w fsqrt  x f0< 0= if fnegate then {: z:r :}
   z z w fnegate fma  -0.5 w f/ z f*  f* {: zl:r :}
   0.25 w f*  j s>f -7 POW2 f*  f- {: t:r :}
   z zl t j  z t f* fabs $3CB9900000000000 TRIG-BITS f* ;

\ Row j's t (c2 + c3 t + ... + c7 t^5), grouped as cr_asin groups it.
: POLY-TAIL ( r n -- r )
   {: t:r j:n :}
   t t f* {: t2:r :}
   j 6 POLY-AT  t j 7 POLY-AT f*  f+ {: c:r :}
   j 4 POLY-AT  t j 5 POLY-AT f*  f+  t2 c f*  f+ {: b:r :}
   j 2 POLY-AT  t j 3 POLY-AT f*  f+  t2 b f*  f+  t f* ;

: ASIN-OFFSET ( r -- r r )
   {: x:r :}
   x ABS-BITS HALF-BITS > 0= if 0.0 0.0 exit then
   x f0< if PIO2-HI fnegate PIO2-LO fnegate exit then
   PIO2-HI PIO2-LO ;

: ONE-DOUBLE ( r r r -- r bool )
   {: fh:r fl:r eps:r :}
   fh fl eps f- f+ {: lb:r :}  fh fl eps f+ f+ {: ub:r :}
   lb  lb ub f= ;

\ ( x -- r bool ): the first stage's sum and whether eps leaves one double.
: ASIN-FAST ( r -- r bool )
   {: x:r :}
   x ABS-BITS HALF-BITS > if x OUTER-REDUCE else x INNER-REDUCE then
   {: z:r zl:r t:r j:n eps:r :}
   j 0 POLY-AT  j 1 POLY-AT  t j POLY-TAIL f+ {: fh:r fl:r :}
   z zl fh fl DD-MUL {: mh:r ml:r :}
   x ASIN-OFFSET mh ml DD-ADD eps ONE-DOUBLE ;

\ cos phi = sqrt(1 - x^2) for x = sin phi, as a high and a low part.
: ASIN-COSINE ( r -- r r )
   {: x:r :}
   x x f* {: s2:r :}  x x s2 fnegate fma {: dx2:r :}
   1.0 s2 fnegate FAST-TWO-SUM {: ah:r al:r :}
   ah  al dx2 f-  FAST-TWO-SUM {: ch2:r cl2:r :}
   ch2 fsqrt {: ch:r :}
   ch  cl2  ch ch ch2 fnegate fma  f-  0.5 ch f/ f* ;

\ a b rounded to a multiple of 2^-56, the unit of 0.09375 = 3/32, and the
\ rest rounded, for |a b| < 2^-5.
: GRID-PRODUCT ( r r -- r r )
   {: a:r b:r :}
   $3FB8000000000000 TRIG-BITS {: magic:r :}
   a b magic fma magic f- {: p:r :}
   p  a b p fnegate fma ;

\ ASIN-TURN's low part: the low parts' cross terms and the grid remainders.
: TURN-LOW ( r r r r r r r r r -- r )
   {: sh:r sl:r kh:r kl:r dsh:r dch:r dcl:r dsc:r dcs:r :}
   kh sl fnegate f*  kl dsh f*  f+
   sh dcl f*  sl dch f*  f+  f-
   dsc dcs f-  f- ;

\ ( x ch cl j -- v dv ): sin(|asin x| - j pi/64) = |x| cos(j pi/64) -
\ cos(asin x) sin(j pi/64), from the table's parts and cos(asin x) = ch + cl.
: ASIN-TURN ( r r r n -- r r )
   {: x:r ch:r cl:r j:n :}
   j TABLE-SIN {: sh:r sl:r :}  32 j - TABLE-SIN {: kh:r kl:r :}
   x fabs sh f- {: dsh:r :}  ch kh f- {: dch:r :}  cl kl f- {: dcl:r :}
   sh dch GRID-PRODUCT {: sc:r dsc:r :}
   kh dsh GRID-PRODUCT {: cs:r dcs:r :}
   cs sc f-
   sh sl kh kl dsh dch dcl dsc dcs TURN-LOW  FAST-TWO-SUM ;

\ The Horner steps of ASIN-TAYLOR's double-double rows i down to 0 in
\ xh + xl, from ch + cl.
: TAYLOR-DD ( r r r r n -- r r )
   {: xh:r xl:r ch:r cl:r i:n :}
   i 0< if ch cl exit then
   xh xl ch cl DD-MUL {: mh:r ml:r :}
   i TAYLOR-AT mh ml DD-ADD {: nh:r nl:r :}
   xh xl nh nl i 1- RECURSE ;

\ asin(v + dv) in double-double.
: ASIN-SERIES ( r r -- r r )
   {: v:r dv:r :}
   v dv v dv DD-MUL {: v2:r dv2:r :}
   4 TAYLOR-AT {: th:r tl:r :}
   th  v2 TAYLOR-TAIL  FAST-TWO-SUM {: ch:r e:r :}
   v2 dv2 ch  tl e f+  3 TAYLOR-DD {: fh:r fl:r :}
   v dv fh fl DD-MUL ;

\ jt pi/64 + fh + fl as a high and a low part, jt an integer of magnitude
\ at most 32.
: ASIN-TOTAL ( r r r -- r r )
   {: jt:r fh:r fl:r :}
   fh fl  jt PI64-MID f*  jt PI64-LO f*  DD-ADD {: pl:r ps:r :}
   jt PI64-HI f* pl FAST-TWO-SUM {: h1:r l1:r :}
   l1 ps FAST-TWO-SUM {: l2:r s2:r :}
   h1 l2 FAST-TWO-SUM {: h2:r l3:r :}
   h2  l3 s2 FAST-TWO-SUM drop ;

\ Whether ph + pl is clear of the header's hard band.
: CLEAR-TAIL? ( r r -- bool )
   {: ph:r pl:r :}
   ph IEEE754:F64>BITS $7FF0000000000000 and  53 52 lshift -  pl ABS-BITS -
   {: gap:n :}
   gap 3 <  gap 52 rshift 47 >  or 0= ;

\ ( x phi -- r bool ): the second stage from the first's sum phi, and whether
\ its answer holds.
: ASIN-REFINE ( r r -- r bool )
   {: x:r phi:r :}
   x ASIN-COSINE {: ch:r cl:r :}
   phi fabs $40345F306DC9C883 TRIG-BITS f* ROUND-EVEN {: j:n :}
   x ch cl j ASIN-TURN {: v:r dv:r :}
   x f0< if -1.0 else 1.0 then {: sgn:r :}
   v sgn f*  dv sgn f*  ASIN-SERIES {: fh:r fl:r :}
   j s>f sgn f*  fh fl  ASIN-TOTAL {: ph:r pl:r :}
   ph pl f+  ph pl CLEAR-TAIL? ;

\ The slow loop's naturals, in ATAN2's pass buffer: m's numerator, |x| scaled
\ to it, and m times each Horner bound.
: MID-NAT ( ^u8 -- ^n ) 0 SLOT ;
: X-NAT ( ^u8 -- ^n ) 1 SLOT ;
: SIN-LO ( ^u8 -- ^n ) 8 SLOT ;
: SIN-HI ( ^u8 -- ^n ) 9 SLOT ;

\ 2^g, one in g fraction bits.
: UNIT ( ^u8 ^n -- )
   {: work:^ big:^ :}
   1 big BIGNUM:SET  work PREC big BIGNUM:SHL ;

\ u = m^2 for m = mid 2^-q, in g fraction bits: U-LO rounded down, U-HI up.
: SIN-SQUARE ( ^u8 n -- )
   {: work:^ q:n :}
   work MID-NAT work MID-NAT work U-LO BIGNUM:PRODUCT
   work PREC q 2 * - {: s:n :}
   s 0< if
      s negate work U-LO BIGNUM:SHR  work U-LO work U-HI COPY
      if 1 work U-HI BIGNUM:ADD then exit
   then
   s work U-LO BIGNUM:SHL  work U-LO work U-HI COPY ;

\ H_k from H_(k+1): H-LO = 1 - u H_(k+1)/d from the upper bounds rounded up,
\ H-HI from the lower ones rounded down, for d = (2k + 2)(2k + 3).
: SIN-STEP ( ^u8 n -- )
   {: work:^ k:n :}
   k 2 * 2 +  k 2 * 3 +  * {: d:n :}
   work U-HI work H-HI work T-HI work PREC TIMES-UP  d work T-HI DIV-UP
   work U-LO work H-LO work T-LO work PREC TIMES-DOWN
   d work T-LO BIGNUM:DIV drop
   work work H-LO UNIT  work T-HI work H-LO BIGNUM:DIFF
   work work H-HI UNIT  work T-LO work H-HI BIGNUM:DIFF ;

\ sin m / m = H_0 into H-LO and H-HI, from H_n in [0, 1].
: SIN-HORNER ( ^u8 -- )
   {: work:^ :}
   0 work H-LO BIGNUM:SET  work work H-HI UNIT
   work PREC 3 / 2 + {: n:n :}
   n 0 ?do work n 1- i - SIN-STEP loop ;

\ |x| = mx 2^(ex - 1075) times 2^(g + q) into X-NAT, beside m H 2^g: q is at
\ least 1075 - ex, as m lies near asin |x| in [|x|, 1.6 |x|].
: X-SCALED ( ^u8 r n -- )
   {: work:^ x:r q:n :}
   x SPLIT {: mx:n ex:n :}
   mx work X-NAT BIGNUM:SET
   work PREC q + ex + 1075 - work X-NAT BIGNUM:SHL ;

\ ( x mid q g work len -- n ): 1 when sin m > |x| for m = mid 2^-q, -1 when
\ sin m < |x|, 0 when g bits do not decide.
: SIN-PASS ( r n n n ^u8 NUM:alloc-byte-len -- n )
   drop {: x:r mid:n q:n g:n work:^ :}
   g work SLOTS-INIT
   mid work MID-NAT BIGNUM:SET
   work q SIN-SQUARE  work SIN-HORNER
   work MID-NAT work H-LO work SIN-LO BIGNUM:PRODUCT
   work MID-NAT work H-HI work SIN-HI BIGNUM:PRODUCT
   work x q X-SCALED
   work SIN-LO work X-NAT BIGNUM:COMPARE 0 > if 1 exit then
   work X-NAT work SIN-HI BIGNUM:COMPARE 0 > if -1 exit then
   0 ;

\ The sign of sin m - |x|, by passes at g, 2g ... bits.
: SIN-VERSUS ( r n n n -- n )
   {: x:r mid:n q:n g:n :}
   x mid q g  g SCRATCH-BYTES MEM:BYTES-ALLOC-LEN [: SIN-PASS ;] MEM:WITH-BYTES
   dup 0<> if exit then
   drop x mid q g 2 * RECURSE ;

\ ( a b -- mid q ): the midpoint of adjacent positive doubles a < b as
\ mid 2^-q.
: MIDPOINT ( r r -- n n )
   {: a:r b:r :}
   a SPLIT {: ma:n ea:n :}  b SPLIT {: mb:n eb:n :}
   ma  mb eb ea - lshift  +  1076 ea - ;

\ y stepped toward asin x until the midpoints beside it bracket asin x, for
\ x > 0 and y <= PIO2-HI.
: ASIN-STEPS ( r r -- r )
   {: x:r y:r :}
   y IEEE754:F64>BITS {: b:n :}
   b 1- IEEE754:BITS>F64 {: below:r :}  b 1+ IEEE754:BITS>F64 {: above:r :}
   x below y MIDPOINT 128 SIN-VERSUS 0 > if x below RECURSE exit then
   y PIO2-HI f< 0= if y exit then
   x y above MIDPOINT 128 SIN-VERSUS 0< if x above RECURSE exit then
   y ;

\ asin x correctly rounded from a guess y near it.
: ASIN-SLOW ( r r -- r )
   {: x:r y:r :}
   x fabs  y fabs PIO2-HI FMIN  ASIN-STEPS
   x f0< if fnegate then ;

\ Three magnitudes' bits, largest first.
: SORT3 ( n n n -- n n n ) {: x:n y:n z:n :}
   x y max {: hi:n :}  x y min {: lo:n :}
   hi z max  hi z min lo max  hi z min lo min ;

\ The square of the magnitude with bits m times 2^-k, as h + l, l the rounding
\ error of h.
: SCALED-SQUARE ( n n -- r r ) {: m:n k:n :}
   m IEEE754:BITS>F64 k negate LDEXP-STEPS {: v:r :}
   v v f* {: h:r :}  h  v v h fnegate fma ;

public

\ The arc sine in [-PI/2, PI/2], correctly rounded; ASIN(+-0) = +-0. A NaN, an
\ infinity or |x| > 1 answers NaN.
: ASIN ( r -- r )
   {: x:r :}
   x ABS-BITS ONE-BITS > if x INVALID exit then
   x ABS-BITS ONE-BITS = if
      x f0< if PIO2-HI fnegate exit then
      PIO2-HI exit
   then
   x ABS-BITS ASIN-TINY-BITS < if -55 POW2 x x fma exit then
   x ASIN-FAST if exit then {: lb:r :}
   x lb ASIN-REFINE if exit then {: guess:r :}
   x guess ASIN-SLOW ;

\ x * 2^n, rounded once, in the final step, when the result is subnormal. Overflow
\ answers signed infinity, underflow signed zero; a NaN or an infinity itself.
: LDEXP ( r n -- r ) {: x:r n:n :}
   x f0= n 0= or if x exit then
   n LDEXP-MAX min LDEXP-MIN max {: k:n :}
   x k LDEXP-STEPS ;

\ sqrt(x^2 + y^2 + z^2) within 1 ulp, the same in every order; zeros answer +0,
\ an infinity +inf even beside a NaN, and otherwise a NaN answers NaN.
: HYPOT3 ( r r r -- r )
   {: x:r y:r z:r :}
   x ABS-BITS y ABS-BITS z ABS-BITS SORT3 {: a:n b:n c:n :}
   a $7FF0000000000000 >= if
      a IEEE754:BITS>F64 b IEEE754:BITS>F64 HYPOT c IEEE754:BITS>F64 HYPOT exit
   then
   a 0= if 0.0 exit then
   a 52 rshift 1023 - -1022 max {: k:n :}
   a k SCALED-SQUARE {: ah:r al:r :}
   b k SCALED-SQUARE {: bh:r bl:r :}
   c k SCALED-SQUARE {: ch:r cl:r :}
   ah bh FAST-TWO-SUM {: s1:r t1:r :}
   s1 ch FAST-TWO-SUM {: sh:r t2:r :}
   t1 t2 f+ al f+ bl f+ cl f+ {: sl:r :}
   sh fsqrt {: r:r :}
   r  r fnegate r sh fma sl f+  r 2.0 f* f/  f+  k LDEXP-STEPS ;

private

\ The next double up: an outward bound after one rounded positive operation, even
\ one that rounded to zero. The largest double steps to +inf.
: NEXT-UP ( r -- r ) {: x:r :}
   x FINITE? 0= if x exit then
   x IEEE754:F64>BITS 1+ IEEE754:BITS>F64 ;

: UP-ADD ( r r -- r ) {: a:r b:r :}
   a f0= if b exit then
   b f0= if a exit then
   a b f+ NEXT-UP ;

: UP-MUL ( r r -- r ) {: a:r b:r :}
   a f0= b f0= or if 0.0 exit then
   a b f* NEXT-UP ;

: UP-DIV ( r r -- r ) {: a:r b:r :}
   a f0= if 0.0 exit then
   a b f/ NEXT-UP ;

\ Spacing at |x|, eta at zero and through the subnormals; at a binade edge the
\ larger spacing, conservative on either side. A nonfinite x answers |x|.
: SPACING ( r -- r ) {: x:r :}
   x ABS-BITS 52 rshift {: exponent:n :}
   exponent $7FF = if x fabs exit then
   exponent 0= if 1 IEEE754:BITS>F64 exit then
   1.0 exponent 1075 - LDEXP ;

\ One rounded operation is within half an output spacing; half eta is not
\ representable, so eta at zero and the first binade.
: ROUND-BOUND ( r -- r ) {: x:r :}
   x ABS-BITS 52 rshift 1 <= if 1 IEEE754:BITS>F64 exit then
   x SPACING 0.5 f* ;

: TRIG-BOUND ( r -- r ) SPACING 4.0 f* ;

public

\ The binary64 result and an outward bound on its absolute error: +inf when the
\ bound overflows or the result is infinite, NaN for a NaN operand. Errors are >= 0.
: ADD-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a b f+ {: result:r :}
   result ea eb UP-ADD result ROUND-BOUND UP-ADD ;

: SUB-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a b f- {: result:r :}
   result ea eb UP-ADD result ROUND-BOUND UP-ADD ;

: MUL-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a b f* {: result:r :}
   result
   a fabs eb UP-MUL b fabs ea UP-MUL UP-ADD
   ea eb UP-MUL UP-ADD
   result ROUND-BOUND UP-ADD ;

\ Preserve the actual multiply-then-divide value, with an outward bound on
\ conversion from binary64 degrees to ideal radians. PI's constant error is
\ bounded by half its spacing, 2^-52.
: DEG>RAD ( r -- r r ) {: degrees:r :}
   degrees f0= if 0.0 0.0 exit then
   degrees PI f* {: product:r :}
   product 180.0 f/ {: radians:r :}
   radians
   product ROUND-BOUND
   degrees fabs 1.0 -52 LDEXP UP-MUL UP-ADD
   180.0 UP-DIV
   radians ROUND-BOUND UP-ADD ;

\ COS and SIN with a bound on each: their one-ulp contract costs at most four
\ output spacings, and the input error, >= 0, adds directly (1-Lipschitz).
: SINCOS-BOUND ( r r -- r r r r ) {: radians:r input-error:r :}
   radians COS {: cosine:r :}
   radians SIN {: sine:r :}
   radians f0= if cosine sine input-error input-error exit then
   cosine sine
   cosine TRIG-BOUND input-error UP-ADD
   sine TRIG-BOUND input-error UP-ADD ;

private

\ The quarter q of a, 0 <= a < 360, that puts a - 90 q in [-45, 45]; a tie
\ takes the lower quarter.
: QUARTER ( r -- n ) {: a:r :}
   a 315.0 f> if 4 exit then
   a 225.0 f> if 3 exit then
   a 135.0 f> if 2 exit then
   a 45.0 f> if 1 exit then
   0 ;

\ -x, and +0.0 for either zero: 0 - x is exact.
: MINUS ( r -- r ) {: x:r :} 0.0 x f- ;

\ degrees mod 360 by FMOD, exact, then a = |r| and s = a - 90 q for a's
\ QUARTER. For q > 0, a and 90 q lie within a factor of two of each other, so
\ the subtraction is exact (Sterbenz): ( degrees -- s q ).
: DEG-REDUCE ( r -- r n ) {: degrees:r :}
   degrees 360.0 FMOD fabs {: a:r :}
   a QUARTER {: q:n :}
   a q 90 * s>f f- q ;

\ cos s and sin s with SINCOS-BOUND's bounds, s in [-45, 45] degrees. At
\ |s| = 45 the exact values are equal, and the sine takes the cosine's value
\ and bound.
: DEG-SINCOS ( r -- r r r r ) {: s:r :}
   s fabs DEG>RAD SINCOS-BOUND {: c:r m:r ec:r em:r :}
   s fabs 45.0 f= if c ec else m em then {: sn:r es:r :}
   c  s f0< if sn MINUS else sn then
   ec es ;

\ cos and sin of 90 q + s from those of s: a quarter turn swaps the pair,
\ bounds included, and negates one of them.
: ROTATE ( r r r r n -- r r r r ) {: c:r s:r ec:r es:r q:n :}
   q 3 and {: k:n :}
   k 0 = if c s ec es exit then
   k 1 = if s MINUS c es ec exit then
   k 2 = if c MINUS s MINUS ec es exit then
   s c MINUS es ec ;

public

\ SINCOS-BOUND for degrees with an absolute input error in degrees, >= 0: exact
\ 1, 0 or -1 at the quarter turns, every zero +0.0.
: SINCOS-DEG-BOUND ( r r -- r r r r ) {: degrees:r input-error:r :}
   input-error DEG>RAD UP-ADD {: slack:r :}
   degrees DEG-REDUCE {: s:r q:n :}
   s DEG-SINCOS q ROTATE {: c:r sn:r ec:r es:r :}
   c  degrees f0< if sn MINUS else sn then
   ec slack UP-ADD  es slack UP-ADD ;

;package
