\ fmath.f - integer roots, rounded integer quotients, greatest common divisors
\ and transcendental floats in checked Habu, without libm. SIN and COS carry
\ fdlibm's kernels and its three-piece pi/2 reduction below 1647100 and TAN's
\ reduction and kernel from there, and ACOS is fdlibm's arc cosine; FLN uses
\ an atanh series: an approximation, not a correctly rounded libm.
\ ATAN2, TAN and ASIN are correctly rounded, their fast paths CORE-MATH's
\ cr_atan2, cr_tan and cr_asin; FPOW is correctly rounded, CORE-MATH's
\ cr_pow. For ATAN2, with a the larger and b the smaller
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
\ FPOW's first phase takes log x = e log 2 - log r + log(r t), x = 2^e t
\ with 1/sqrt 2 < t < sqrt 2 and r a 9-bit inverse of t from a table, so
\ that z = r t - 1 is exact and log(1 + z) a short polynomial, in
\ double-double; times y that is h + l, and exp(h + l) =
\ 2^(k/4096) exp(h + l - k log 2/4096) from tables of 2^(i/64) and
\ 2^(i/4096) and a polynomial. It answers when both ends of its error bound
\ round alike; pow.c's comments bound that error (its reference [5], Lemmas
\ 2 to 7). Else the second phase computes the same in 128-bit floats: x
\ brought within 2^-13 of 1 by two table inverses, log(1 + z) a degree-9
\ polynomial, and exp from 2^(i/64), 2^(i/4096) and a degree-7 polynomial.
\ Its result is within 2^-113.17 of x^y, relative; it answers when the 64
\ bits after the round bit lie more than 28 from a rounding boundary. Else
\ the exact-result test finds an x^y that is a double or the midpoint of two,
\ which only x a power of 2, y an integer up to 34 or y = n/2^k, n odd up to
\ 34 and k up to 5, give, and computes it on integers. Else the third phase
\ computes the same in 256-bit floats, log(1 + z) a degree-18 polynomial and
\ exp a degree-14 one, within 2^-240.07 of x^y, relative, and rounds it: right
\ unless an inexact x^y lies that near the midpoint of two doubles, which no
\ proof excludes and no known pair does; pow.c stops there.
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
\ Sampled accuracy: FLN-ACC, and above SINH-POLY for FSINH, FCOSH and FATANH.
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
\ to absolute error <= 2e-12: sampled, not a bound.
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

public

\ The natural logarithm: -inf for +-0, +inf for +inf, NaN for a NaN or x < 0.
: FLN ( r -- r ) {: value:r :}
   value POSITIVE-FINITE? 0= if value FLN-SPECIAL exit then
   value FLN-INNER ;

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

: ATAN2-PASS ( r r n ^u8 NUMBER:alloc-byte-len -- n bool )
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
: TAN-PASS ( r n ^u8 NUMBER:alloc-byte-len -- n bool )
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
: SIN-PASS ( r n n n ^u8 NUMBER:alloc-byte-len -- n )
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

\ A lower bound on a - b, a > b >= 0 finite: the difference, exact as s + t,
\ stepped down when it rounded up; never 0, as a nonzero difference of two
\ doubles is at least eta.
: GAP-DOWN ( r r -- r ) {: a:r b:r :}
   a b fnegate FAST-TWO-SUM {: s:r t:r :}
   t f0< if s IEEE754:F64>BITS 1- IEEE754:BITS>F64 else s then ;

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

\ The binary64 quotient a / b and a bound as the words above answer, the
\ bound also +inf for an infinite operand or error or a divisor ball whose
\ interval [b - eb, b + eb] holds 0, and NaN for a NaN error or a NaN
\ quotient (0 / 0, inf / inf). Else A/B, A within ea of a and B within eb
\ of b, lies within (ea + |a/b| eb)/(|b| - eb) of a/b: the bound is that,
\ each term rounded up and |a/b| taken as |result| and its rounding, plus
\ the result's rounding.
: DIV-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a b f/ {: result:r :}
   result result f=  ea ea f= and  eb eb f= and 0= if
      result  result ea f+ eb f+ exit
   then
   a FINITE? b FINITE? and  ea FINITE? and  eb FINITE? and
   result FINITE? and  b fabs eb f> and 0= if
      result  $7FF0000000000000 IEEE754:BITS>F64 exit
   then
   result
   result fabs result ROUND-BOUND UP-ADD eb UP-MUL ea UP-ADD
   b fabs eb GAP-DOWN UP-DIV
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

private

\ CORE-MATH's cr_pow (src/binary64/pow/pow.c), its first phase.
\
\ pow.c: Copyright (c) 2022-2025 CERN and Inria.
\ Authors: Tom Hubrecht and Paul Zimmermann.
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

\ Row i - 181, for 181 <= i <= 362: a 9-bit r near 256/i with r t - 1 exact
\ for every double t in [i/256, (i + 1)/256).
create POW-INVERSE
$3FF6900000000000 , $3FF6700000000000 , $3FF6500000000000 , $3FF6300000000000 ,
$3FF6100000000000 , $3FF5F00000000000 , $3FF5E00000000000 , $3FF5C00000000000 ,
$3FF5A00000000000 , $3FF5800000000000 , $3FF5600000000000 , $3FF5400000000000 ,
$3FF5300000000000 , $3FF5100000000000 , $3FF4F00000000000 , $3FF4E00000000000 ,
$3FF4C00000000000 , $3FF4A00000000000 , $3FF4800000000000 , $3FF4700000000000 ,
$3FF4500000000000 , $3FF4400000000000 , $3FF4200000000000 , $3FF4000000000000 ,
$3FF3F00000000000 , $3FF3D00000000000 , $3FF3C00000000000 , $3FF3A00000000000 ,
$3FF3900000000000 , $3FF3700000000000 , $3FF3600000000000 , $3FF3400000000000 ,
$3FF3300000000000 , $3FF3200000000000 , $3FF3000000000000 , $3FF2F00000000000 ,
$3FF2D00000000000 , $3FF2C00000000000 , $3FF2B00000000000 , $3FF2900000000000 ,
$3FF2800000000000 , $3FF2700000000000 , $3FF2500000000000 , $3FF2400000000000 ,
$3FF2300000000000 , $3FF2100000000000 , $3FF2000000000000 , $3FF1F00000000000 ,
$3FF1E00000000000 , $3FF1C00000000000 , $3FF1B00000000000 , $3FF1A00000000000 ,
$3FF1900000000000 , $3FF1700000000000 , $3FF1600000000000 , $3FF1500000000000 ,
$3FF1400000000000 , $3FF1300000000000 , $3FF1200000000000 , $3FF1000000000000 ,
$3FF0F00000000000 , $3FF0E00000000000 , $3FF0D00000000000 , $3FF0C00000000000 ,
$3FF0B00000000000 , $3FF0A00000000000 , $3FF0900000000000 , $3FF0800000000000 ,
$3FF0700000000000 , $3FF0600000000000 , $3FF0500000000000 , $3FF0400000000000 ,
$3FF0300000000000 , $3FF0200000000000 , $3FF0000000000000 , $3FF0000000000000 ,
$3FEFD00000000000 , $3FEFB00000000000 , $3FEF900000000000 , $3FEF700000000000 ,
$3FEF500000000000 , $3FEF300000000000 , $3FEF100000000000 , $3FEF000000000000 ,
$3FEEE00000000000 , $3FEEC00000000000 , $3FEEA00000000000 , $3FEE800000000000 ,
$3FEE600000000000 , $3FEE500000000000 , $3FEE300000000000 , $3FEE100000000000 ,
$3FEDF00000000000 , $3FEDD00000000000 , $3FEDC00000000000 , $3FEDA00000000000 ,
$3FED800000000000 , $3FED700000000000 , $3FED500000000000 , $3FED300000000000 ,
$3FED200000000000 , $3FED000000000000 , $3FECE00000000000 , $3FECD00000000000 ,
$3FECB00000000000 , $3FEC900000000000 , $3FEC800000000000 , $3FEC600000000000 ,
$3FEC500000000000 , $3FEC300000000000 , $3FEC200000000000 , $3FEC000000000000 ,
$3FEBF00000000000 , $3FEBD00000000000 , $3FEBC00000000000 , $3FEBA00000000000 ,
$3FEB900000000000 , $3FEB700000000000 , $3FEB600000000000 , $3FEB400000000000 ,
$3FEB300000000000 , $3FEB100000000000 , $3FEB000000000000 , $3FEAE00000000000 ,
$3FEAD00000000000 , $3FEAC00000000000 , $3FEAA00000000000 , $3FEA900000000000 ,
$3FEA700000000000 , $3FEA600000000000 , $3FEA500000000000 , $3FEA300000000000 ,
$3FEA200000000000 , $3FEA100000000000 , $3FE9F00000000000 , $3FE9E00000000000 ,
$3FE9D00000000000 , $3FE9C00000000000 , $3FE9A00000000000 , $3FE9900000000000 ,
$3FE9800000000000 , $3FE9600000000000 , $3FE9500000000000 , $3FE9400000000000 ,
$3FE9300000000000 , $3FE9100000000000 , $3FE9000000000000 , $3FE8F00000000000 ,
$3FE8E00000000000 , $3FE8D00000000000 , $3FE8B00000000000 , $3FE8A00000000000 ,
$3FE8900000000000 , $3FE8800000000000 , $3FE8700000000000 , $3FE8600000000000 ,
$3FE8400000000000 , $3FE8300000000000 , $3FE8200000000000 , $3FE8100000000000 ,
$3FE8000000000000 , $3FE7F00000000000 , $3FE7E00000000000 , $3FE7C00000000000 ,
$3FE7B00000000000 , $3FE7A00000000000 , $3FE7900000000000 , $3FE7800000000000 ,
$3FE7700000000000 , $3FE7600000000000 , $3FE7500000000000 , $3FE7400000000000 ,
$3FE7300000000000 , $3FE7200000000000 , $3FE7100000000000 , $3FE7000000000000 ,
$3FE6F00000000000 , $3FE6E00000000000 , $3FE6D00000000000 , $3FE6C00000000000 ,
$3FE6B00000000000 , $3FE6A00000000000 ,

\ -log r for POW-INVERSE's row r, a high part that is a multiple of 2^-42
\ and a low part.
create POW-LOG-INV
$BFD5FF3070A79000 , $BD2E9E439F105039 , $BFD5A42AB0F4D000 , $3CDE63AF2DF7BA69 ,
$BFD548A2C3ADD000 , $BD23167E63081CF7 , $BFD4EC9732600000 , $BD234D7AAF04D104 ,
$BFD4900680401000 , $3D38BCCFFE1A0F8C , $BFD432EF2A04F000 , $3D3FB129931715AD ,
$BFD404308686A000 , $BD3F8EF43049F7D3 , $BFD3A64C55694000 , $BD37A71CBCD735D0 ,
$BFD347DD9A988000 , $3D25594DD4C58092 , $BFD2E8E2BAE12000 , $3D267B1E99B72BD8 ,
$BFD2895A13DE8000 , $BD3A8D7AD24C13F0 , $BFD22941FBCF8000 , $3D3A6976F5EB0963 ,
$BFD1F8FF9E48A000 , $BD27946C040CBE77 , $BFD1980D2DD42000 , $BD2B7B3A7A361C9A ,
$BFD136870293B000 , $3D3D3E8499D67123 , $BFD1058BF9AE5000 , $3D34AB9D817D52CD ,
$BFD0A324E2739000 , $BD0C6BEE7EF4030E , $BFD0402594B4D000 , $BCF036B89EF42D7F ,
$BFCFB9186D5E4000 , $3D0D572AAB993C87 , $BFCF550A564B8000 , $3D2323E3A09202FE ,
$BFCE8C0252AA6000 , $3D26805B80E8E6FF , $BFCE27076E2B0000 , $3D3A342C2AF0003C ,
$BFCD5C216B4FC000 , $3D21BA91BBCA681B , $BFCC8FF7C79AA000 , $3D27794F689F8434 ,
$BFCC2968558C2000 , $3D2CFD73DEE38A40 , $BFCB5B519E8FC000 , $3D34B722EC011F31 ,
$BFCAF3C94E80C000 , $3CBA4E633FCD9066 , $BFCA23BC1FE2C000 , $3D3539CD91DC9F0B ,
$BFC9BB362E7E0000 , $3D21F2A8A1CE0FFC , $BFC8E928DE886000 , $BD3A8154B13D72D5 ,
$BFC87FA06520C000 , $BD322120401202FC , $BFC7AB890210E000 , $3D2BDB9072534A58 ,
$BFC740F8F5404000 , $3D30B66C99018AA1 , $BFC6D60FE719E000 , $3D3BC6E557134767 ,
$BFC5FF3070A7A000 , $3D38586F183BEBF2 , $BFC59338D9982000 , $BCF0BA68B7555D4A ,
$BFC4BA36F39A6000 , $3D34354BB3F219E5 , $BFC44D2B6CCB8000 , $3D170CC16135783C ,
$BFC3DFC2B0ECC000 , $BD28A72A62B8C13F , $BFC303D718E48000 , $3CD680B5CE3ECB05 ,
$BFC29552F8200000 , $3D35B967F4471DFC , $BFC2266F190A6000 , $3D24D20AB840E7F6 ,
$BFC1478584674000 , $BD1563451027C750 , $BFC0D77E7CD08000 , $BD3CB2CD2EE2F482 ,
$BFC0671512CA6000 , $3D2A47579CDC0A3D , $BFBF0A30C0118000 , $3D3D599E83368E91 ,
$BFBE27076E2B0000 , $3D2A342C2AF0003C , $BFBD4313D66CC000 , $3D29454379135713 ,
$BFBC5E548F5BC000 , $BD1D0C57585FBE06 , $BFBA926D3A4AC000 , $BD3563650BD22A9C ,
$BFB9AB4246204000 , $3D28A64826787061 , $BFB8C345D6318000 , $BD3B20F5ACB42A66 ,
$BFB7DA766D7B0000 , $BD32CC844480C89B , $BFB60658A9374000 , $BD30C3B1DEE9C4F8 ,
$BFB51B073F060000 , $BD383F69278E686A , $BFB42EDCBEA64000 , $BD1BC0EEEA7C9ACD ,
$BFB341D7961BC000 , $BD31D09299837610 , $BFB253F62F0A0000 , $BD3416F8FB69A701 ,
$BFB16536EEA38000 , $3D147C5E768FA309 , $BFAF0A30C0118000 , $3D2D599E83368E91 ,
$BFAD276B8ADB0000 , $BD16A423C78A64B0 , $BFAB42DD71198000 , $3D1C827AE5D6704C ,
$BFA95C830EC90000 , $3D2C148297C5FEB8 , $BFA77458F6330000 , $3D3181DCE586AF09 ,
$BFA58A5BAFC90000 , $3D2B2B739570AD39 , $BFA39E87B9FE8000 , $BD3EAFD480AD9015 ,
$BFA1B0D989240000 , $3D33401E9AE889BB , $BF9F829B0E780000 , $BD2980267C7E09E4 ,
$BF9B9FC027B00000 , $3D3B9A010AE6922A , $BF97B91B07D60000 , $3D33B955B602ACE4 ,
$BF93CEA443470000 , $3D36A2C432D6A40B , $BF8FC0A8B0FC0000 , $BCDF1E7CF6D3A69C ,
$BF87DC475F820000 , $3D3EB1245B5DA1F5 , $BF7FE02A6B100000 , $BD19E23F0DDA40E4 ,
$0000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 ,
$3F78121214580000 , $3D1AD50382973F27 , $3F841929F9680000 , $3D1977C755D01368 ,
$3F8C317384C80000 , $BD341F33FCEFB9FE , $3F9228FB1FEA0000 , $3D2713E3284991FE ,
$3F963D6178690000 , $3D07ABF389596542 , $3F9A55F548C60000 , $BD2DE0709F2D03C9 ,
$3F9E72BF28140000 , $BD28D75149774D47 , $3FA0415D89E78000 , $BD3DDDC7F461C516 ,
$3FA252F32F8D0000 , $3D283E9AE021B67B , $3FA466AED42E0000 , $BD2C167375BDFD28 ,
$3FA67C94F2D48000 , $3D3DAC20827CCA0C , $3FA894AA149F8000 , $3D39A19A8BE97661 ,
$3FAAAEF2D0FB0000 , $3D20FC1A353BB42E , $3FABBCEBFC690000 , $BD17BF868C317C2A ,
$3FADDA8ADC680000 , $BD21B1AC64D9E42F , $3FAFFA6911AB8000 , $3D23008C98381A8F ,
$3FB10E45B3CB0000 , $BD37CF69284A3465 , $3FB2207B5C784000 , $3D349D8CFC10C7BF ,
$3FB2AA04A4470000 , $3D37A48BA8B1CB41 , $3FB3BDF5A7D20000 , $BD319BD0AD125895 ,
$3FB4D3115D208000 , $BCF53A2582F4E1EF , $3FB55E10050E0000 , $3D0C1D740C53C72E ,
$3FB674F089364000 , $3D3A79994C9D3302 , $3FB78D02263D8000 , $3D069B5794B69FB7 ,
$3FB8197E2F410000 , $BD3C0FE460D20041 , $3FB9335E5D594000 , $3D23115C3ABD47DA ,
$3FBA4E7640B1C000 , $BD0E42B6B94407C8 , $3FBADC77EE5B0000 , $BD3573B209C31904 ,
$3FBBF968769FC000 , $3D24218C8D824283 , $3FBD179788218000 , $3D336433B5EFBEED ,
$3FBDA72763844000 , $3D1A89401FA71733 , $3FBEC739830A0000 , $3D311FCBA80CDD10 ,
$3FBF57BC7D900000 , $3D176A6C9EA8B04E , $3FC03CDC0A51E000 , $3D381A9CF169FC5C ,
$3FC08598B59E4000 , $BD27E5DD7009902C , $3FC1178E8227E000 , $3D21EF78CE2D07F2 ,
$3FC160C8024B2000 , $3D2EC2D2A9009E3D , $3FC1F3B925F26000 , $BD15F74E9B083633 ,
$3FC23D712A49C000 , $3D100D238FD3DF5C , $3FC2D1610C868000 , $3D039D6CCB81B4A1 ,
$3FC31B994D3A4000 , $3D3F098EE3A50810 , $3FC3B08B67580000 , $BD3AADE8F29320FB ,
$3FC3FB45A5992000 , $3D319713C0CAE559 , $3FC4913D8333C000 , $BD353E43558124C4 ,
$3FC4DC7B897BC000 , $3D0C79B60AE1FF0F , $3FC5737CC9018000 , $3D39BAA7A6B887F6 ,
$3FC5BF406B544000 , $BD127023EB68981C , $3FC6574EBE8C2000 , $BD398C1D34F0F462 ,
$3FC6A399DABBE000 , $BD38F934E66A15A6 , $3FC6F0128B756000 , $3D3577390D31EF0F ,
$3FC7898D85444000 , $3D38E67BE3DBAF3F , $3FC7D6903CAF6000 , $BD24C06B17C301D7 ,
$3FC871213750E000 , $3D3328EB42F9AF75 , $3FC8BEAFEB390000 , $BD073D54AAE92CD1 ,
$3FC90C6DB9FCC000 , $BD1935F57718D7CA , $3FC9A8778DEBA000 , $3D3470FA3EFEC390 ,
$3FC9F6C40708A000 , $BD3337D94BCD3F43 , $3FCA454082E6A000 , $3D360A77C81F7171 ,
$3FCAE2CA6F672000 , $3D37A8D5AE54F550 , $3FCB31D8575BC000 , $3D3C794E562A63CB ,
$3FCB811730B82000 , $3D1E90683B9CD768 , $3FCBD087383BE000 , $BD2D4BC4595412B6 ,
$3FCC6FFBC6F00000 , $3D3EE138D3A69D43 , $3FCCC000C9DB4000 , $BD1D6D585D57AFF9 ,
$3FCD1037F2656000 , $BD084A7E75B6F6E4 , $3FCDB13DB0D48000 , $3D32806A847527E6 ,
$3FCE020CC6236000 , $BD252B00ADB91424 , $3FCE530EFFE72000 , $BD3FDBDBB13F7C18 ,
$3FCEA4449F04A000 , $3D35E91663732A36 , $3FCF474B134E0000 , $BD3BAE49F1DF7B5E ,
$3FCF991C6CB3C000 , $BD390D04CD7CC834 , $3FCFEB2233EA0000 , $3D2F3418DE00938B ,
$3FD01EAE5626C000 , $3D3A43DCFADE85AE , $3FD047E60CDE8000 , $3D2DBDF10D397F3C ,
$3FD09AA572E6C000 , $3D3B50A1E1734342 , $3FD0C42D67616000 , $3D27188B163CEAE9 ,
$3FD0EDD060B78000 , $3D0019B52D8435F5 , $3FD1178E8227E000 , $3D31EF78CE2D07F2 ,
$3FD14167EF367000 , $3D3E0C07824DAAF5 , $3FD16B5CCBAD0000 , $BD323299042D74BF ,
$3FD1BF99635A7000 , $BD31AC89575C2125 , $3FD1E9E16788A000 , $BD382EAED3C8B65E ,
$3FD214456D0EC000 , $BD3CAF0428B728A3 , $3FD23EC5991EC000 , $BD36DBE448A2E522 ,
$3FD269621134E000 , $BD31B61F10522625 , $3FD2941AFB187000 , $BD3210C2B730E28B ,
$3FD2BEF07CDC9000 , $3D2A9CFA4A5004F4 , $3FD314F1E1D36000 , $BD28E27AD3213CB8 ,
$3FD3401E12AED000 , $BD317C73556E291D , $3FD36B6776BE1000 , $3D116ECDB0F177C8 ,
$3FD396CE359BC000 , $BD05839C5663663D , $3FD3C25277333000 , $3D183B54B606BD5C ,
$3FD3EDF463C17000 , $BD3F067C297F2C3F , $3FD419B423D5F000 , $BD3CE379226DE3EC ,
$3FD44591E053A000 , $BD06E95892923D88 , $3FD4718DC271C000 , $3D306C18FB4C14C5 ,
$3FD49DA7F3BCC000 , $3D307B334DAF4B9A , $3FD4C9E09E173000 , $BD2E20891B0AD8A4 ,
$3FD4F637EBBAA000 , $BD3FC158CB3124B9 , $3FD522AE0738A000 , $3D2EBE708164C759 ,
$3FD54F431B7BE000 , $3D1A8954C0910952 , $3FD57BF753C8D000 , $3D1FADEDEE5D40EF ,
$3FD5A8CADBBEE000 , $BCF7C79B0AF7ECF8 , $3FD5D5BDDF596000 , $BD0A0B2A08A465DC ,
$3FD602D08AF09000 , $3D1EBE9176DF3F65 , $3FD630030B3AB000 , $BD2DB623E731AE00 ,

\ 2^(i/64) for i = 0..63, a high and a low part.
create POW-T1
$3FF0000000000000 , $0000000000000000 , $3FF02C9A3E778061 , $BC719083535B085D ,
$3FF059B0D3158574 , $3C8D73E2A475B465 , $3FF0874518759BC8 , $3C6186BE4BB284FF ,
$3FF0B5586CF9890F , $3C98A62E4ADC610B , $3FF0E3EC32D3D1A2 , $3C403A1727C57B53 ,
$3FF11301D0125B51 , $BC96C51039449B3A , $3FF1429AAEA92DE0 , $BC932FBF9AF1369E ,
$3FF172B83C7D517B , $BC819041B9D78A76 , $3FF1A35BEB6FCB75 , $3C8E5B4C7B4968E4 ,
$3FF1D4873168B9AA , $3C9E016E00A2643C , $3FF2063B88628CD6 , $3C8DC775814A8495 ,
$3FF2387A6E756238 , $3C99B07EB6C70573 , $3FF26B4565E27CDD , $3C82BD339940E9D9 ,
$3FF29E9DF51FDEE1 , $3C8612E8AFAD1255 , $3FF2D285A6E4030B , $3C90024754DB41D5 ,
$3FF306FE0A31B715 , $3C86F46AD23182E4 , $3FF33C08B26416FF , $3C932721843659A6 ,
$3FF371A7373AA9CB , $BC963AEABF42EAE2 , $3FF3A7DB34E59FF7 , $BC75E436D661F5E3 ,
$3FF3DEA64C123422 , $3C8ADA0911F09EBC , $3FF4160A21F72E2A , $BC5EF3691C309278 ,
$3FF44E086061892D , $3C489B7A04EF80D0 , $3FF486A2B5C13CD0 , $3C73C1A3B69062F0 ,
$3FF4BFDAD5362A27 , $3C7D4397AFEC42E2 , $3FF4F9B2769D2CA7 , $BC94B309D25957E3 ,
$3FF5342B569D4F82 , $BC807ABE1DB13CAD , $3FF56F4736B527DA , $3C99BB2C011D93AD ,
$3FF5AB07DD485429 , $3C96324C054647AD , $3FF5E76F15AD2148 , $3C9BA6F93080E65E ,
$3FF6247EB03A5585 , $BC9383C17E40B497 , $3FF6623882552225 , $BC9BB60987591C34 ,
$3FF6A09E667F3BCD , $BC9BDD3413B26456 , $3FF6DFB23C651A2F , $BC6BBE3A683C88AB ,
$3FF71F75E8EC5F74 , $BC816E4786887A99 , $3FF75FEB564267C9 , $BC90245957316DD3 ,
$3FF7A11473EB0187 , $BC841577EE04992F , $3FF7E2F336CF4E62 , $3C705D02BA15797E ,
$3FF82589994CCE13 , $BC9D4C1DD41532D8 , $3FF868D99B4492ED , $BC9FC6F89BD4F6BA ,
$3FF8ACE5422AA0DB , $3C96E9F156864B27 , $3FF8F1AE99157736 , $3C85CC13A2E3976C ,
$3FF93737B0CDC5E5 , $BC675FC781B57EBC , $3FF97D829FDE4E50 , $BC9D185B7C1B85D1 ,
$3FF9C49182A3F090 , $3C7C7C46B071F2BE , $3FFA0C667B5DE565 , $BC9359495D1CD533 ,
$3FFA5503B23E255D , $BC9D2F6EDB8D41E1 , $3FFA9E6B5579FDBF , $3C90FAC90EF7FD31 ,
$3FFAE89F995AD3AD , $3C97A1CD345DCC81 , $3FFB33A2B84F15FB , $BC62805E3084D708 ,
$3FFB7F76F2FB5E47 , $BC75584F7E54AC3B , $3FFBCC1E904BC1D2 , $3C823DD07A2D9E84 ,
$3FFC199BDD85529C , $3C811065895048DD , $3FFC67F12E57D14B , $3C92884DFF483CAD ,
$3FFCB720DCEF9069 , $3C7503CBD1E949DB , $3FFD072D4A07897C , $BC9CBC3743797A9C ,
$3FFD5818DCFBA487 , $3C82ED02D75B3707 , $3FFDA9E603DB3285 , $3C9C2300696DB532 ,
$3FFDFC97337B9B5F , $BC91A5CD4F184B5C , $3FFE502EE78B3FF6 , $3C839E8980A9CC8F ,
$3FFEA4AFA2A490DA , $BC9E9C23179C2893 , $3FFEFA1BEE615A27 , $3C9DC7F486A4B6B0 ,
$3FFF50765B6E4540 , $3C99D3E12DD8A18B , $3FFFA7C1819E90D8 , $3C874853F3A5931E ,

\ 2^(i/4096) for i = 0..63, a high and a low part.
create POW-T2
$3FF0000000000000 , $0000000000000000 , $3FF000B175EFFDC7 , $3C9AE8E38C59C72A ,
$3FF00162F3904052 , $BC57B5D0D58EA8F4 , $3FF0021478E11CE6 , $3C94115CB6B16A8E ,
$3FF002C605E2E8CF , $BC8D7C96F201BB2F , $3FF003779A95F959 , $3C984711D4C35E9F ,
$3FF0042936FAA3D8 , $BC80484245243777 , $3FF004DADB113DA0 , $BC94B237DA2025F9 ,
$3FF0058C86DA1C0A , $BC75E00E62D6B30D , $3FF0063E3A559473 , $3C9A1D6CEDBB9481 ,
$3FF006EFF583FC3D , $BC94ACF197A00142 , $3FF007A1B865A8CA , $BC6EAF2EA42391A5 ,
$3FF0085382FAEF83 , $3C7DA93F90835F75 , $3FF00905554425D4 , $BC86A79084AB093C ,
$3FF009B72F41A12B , $3C986364F8FBE8F8 , $3FF00A6910F3B6FD , $BC882E8E14E3110E ,
$3FF00B1AFA5ABCBF , $BC84F6B2A7609F71 , $3FF00BCCEB7707EC , $BC7E1A258EA8F71B ,
$3FF00C7EE448EE02 , $3C74362CA5BC26F1 , $3FF00D30E4D0C483 , $3C9095A56C919D02 ,
$3FF00DE2ED0EE0F5 , $BC6406AC4E81A645 , $3FF00E94FD0398E0 , $3C9B5A6902767E09 ,
$3FF00F4714AF41D3 , $BC991B2060859321 , $3FF00FF93412315C , $3C8427068AB22306 ,
$3FF010AB5B2CBD11 , $3C9C1D0660524E08 , $3FF0115D89FF3A8B , $BC9E7BDFB3204BE8 ,
$3FF0120FC089FF63 , $3C8843AA8B9CBBC6 , $3FF012C1FECD613B , $BC734104EE7EDAE9 ,
$3FF0137444C9B5B5 , $BC72B6AEB6176892 , $3FF01426927F5278 , $3C7A8CD33B8A1BB3 ,
$3FF014D8E7EE8D2F , $3C72EDC08E5DA99A , $3FF0158B4517BB88 , $3C857BA2DC7E0C73 ,
$3FF0163DA9FB3335 , $3C9B61299AB8CDB7 , $3FF016F0169949ED , $BC990565902C5F44 ,
$3FF017A28AF25567 , $3C870FC41C5C2D53 , $3FF018550706AB62 , $3C94B9A6E145D76C ,
$3FF019078AD6A19F , $BC7008EFF5142BF9 , $3FF019BA16628DE2 , $BC977669F033C7DE ,
$3FF01A6CA9AAC5F3 , $BC909BB78EEEAD0A , $3FF01B1F44AF9F9E , $3C9371231477ECE5 ,
$3FF01BD1E77170B4 , $3C75E7626621EB5B , $3FF01C8491F08F08 , $BC9BC72B100828A5 ,
$3FF01D37442D5070 , $BC6CE39CBBAB8BBE , $3FF01DE9FE280AC8 , $3C816996709DA2E2 ,
$3FF01E9CBFE113EF , $BC8C11F5239BF535 , $3FF01F4F8958C1C6 , $3C8E1D4EB5EDC6B3 ,
$3FF020025A8F6A35 , $BC9AFB99946EE3F0 , $3FF020B533856324 , $BC98F06D8A148A32 ,
$3FF02168143B0281 , $BC82BF310FC54EB6 , $3FF0221AFCB09E3E , $BC9C95A035EB4175 ,
$3FF022CDECE68C4F , $BC9491793E46834D , $3FF02380E4DD22AD , $BC73E8D0D9C49091 ,
$3FF02433E494B755 , $BC9314AA16278AA3 , $3FF024E6EC0DA046 , $3C848DAF888E9651 ,
$3FF02599FB483385 , $3C856DC8046821F4 , $3FF0264D1244C719 , $3C945B42356B9D47 ,
$3FF027003103B10E , $BC7082EF51B61D7E , $3FF027B357854772 , $3C72106ED0920A34 ,
$3FF0286685C9E059 , $BC9FD4CF26EA5D0F , $3FF02919BBD1D1D8 , $BC909F8775E78084 ,
$3FF029CCF99D720A , $3C564CBBA902CA27 , $3FF02A803F2D170D , $3C94383EF231D207 ,
$3FF02B338C811703 , $3C94A47A505B3A47 , $3FF02BE6E199C811 , $3C9E47120223467F ,

\ log(1 + z) - z + z^2/2 in z: the coefficients of degree 3 to 8.
create POW-P1
$3FD5555555555558 , $BFD0000000000003 , $3FC999999981F535 , $BFC55555553D1EB4 ,
$3FC2494526FD4A06 , $BFC0001F0C80E8CE ,

\ exp z in z: the coefficients of degree 0 to 4.
create POW-Q1
$3FF0000000000000 , $3FF0000000000000 , $3FE0000000000000 , $3FC5555555997996 ,
$3FA5555555849D8D ,

: BITS@ ( ^n -- r ) {: p:^n :} p @ TRIG-BITS ;
: PAIR@ ( ^n -- r r ) {: p:^n :} p BITS@  p cell+ BITS@ ;

: INVERSE-AT ( n -- r ) cells POW-INVERSE + BITS@ ;
: LOG-INV-AT ( n -- r r ) 2 * cells POW-LOG-INV + PAIR@ ;
: T1-AT ( n -- r r ) 2 * cells POW-T1 + PAIR@ ;
: T2-AT ( n -- r r ) 2 * cells POW-T2 + PAIR@ ;
: P1-AT ( n -- r ) cells POW-P1 + BITS@ ;
: Q1-AT ( n -- r ) cells POW-Q1 + BITS@ ;

\ log 2 = LOG2-HI + LOG2-LO.
: LOG2-HI ( -- r ) $3FE62E42FEFA3800 TRIG-BITS ;
: LOG2-LO ( -- r ) $3D2EF35793C76730 TRIG-BITS ;
: LOG2-12-HI ( -- r ) $3F262E42FEFA39EF TRIG-BITS ;  \ log 2 / 2^12
: LOG2-12-LO ( -- r ) $3BBABC9E3B39803F TRIG-BITS ;
: INVLOG2-12 ( -- r ) $40B71547652B82FE TRIG-BITS ;  \ 2^12 / log 2
: RHO0 ( -- r ) $C0874910EE4E8A27 TRIG-BITS ;  \ below: exp rounds to 0
: RHO1 ( -- r ) $C08483B8CCA421AF TRIG-BITS ;  \ below: may be subnormal
: RHO2 ( -- r ) $40862E42E709A95B TRIG-BITS ;  \ above: may overflow
: RHO3 ( -- r ) $40862E4316EA5DF9 TRIG-BITS ;  \ above: overflows
: INFINITY ( -- r ) $7FF0000000000000 TRIG-BITS ;
: NEG-ZERO ( -- r ) $8000000000000000 TRIG-BITS ;
: QNAN ( -- r ) $7FF8000000000000 TRIG-BITS ;

\ a b as h + l, exactly.
: TWO-PRODUCT ( r r -- r r ) {: a:r b:r :}
   a b f* {: h:r :}  h  a b h fnegate fma ;

\ a + (bh + bl) as h + l, for |a| >= |bh|.
: FAST-SUM ( r r r -- r r ) {: a:r bh:r bl:r :}
   a bh FAST-TWO-SUM bl f+ ;

\ The nearest integer to |r| < 2^51, ties to even: adding 1.5 2^52 rounds r
\ to the unit.
: NEAREST ( r -- r ) {: x:r :}
   $4338000000000000 TRIG-BITS {: m:r :}  x m f+ m f- ;

\ P_1's polynomial in z, grouped as p_1 groups it, times wh.
: LOG-TAIL ( r r -- r ) {: z:r wh:r :}
   5 P1-AT z 4 P1-AT fma {: t:r :}
   3 P1-AT z 2 P1-AT fma {: u:r :}
   t wh u fma  wh  1 P1-AT z 0 P1-AT fma  fma  wh f* ;

\ log(1 + z) - z as ph + pl, |z| < 0.00403 (p_1).
: LOG-POLY ( r -- r r ) {: z:r :}
   z z TWO-PRODUCT {: wh:r wl:r :}
   z wh LOG-TAIL {: u:r :}
   -0.5 wh f*  u z -0.5 wl f* fma ;

\ exp z as qh + ql, |z| < 2^-12.905 (q_1).
: EXP-POLY ( r -- r r ) {: z:r :}
   4 Q1-AT z 3 Q1-AT fma  z 2 Q1-AT fma  z 1 Q1-AT fma {: h0:r :}
   0 Q1-AT  z h0 TWO-PRODUCT  FAST-SUM ;

\ A subnormal's fraction m as ( t m e ), 2^52 <= m < 2^53.
: LOG-SUBNORMAL ( n -- r n n ) {: m:n :}
   m leading-zeros 11 - {: k:n :}
   m k lshift {: mk:n :}
   mk $3FF0000000000000 or TRIG-BITS  mk  -1022 k - ;

\ x > 0 as 2^e t, 1 <= t < 2: ( t m e ), m = t 2^52.
: LOG-SPLIT ( r -- r n n )
   IEEE754:F64>BITS {: bits:n :}
   bits $FFFFFFFFFFFFF and {: m:n :}
   bits 52 rshift $7FF and {: e:n :}
   e 0= if m LOG-SUBNORMAL exit then
   m $3FF0000000000000 or TRIG-BITS  m HIDDEN-BIT +  e $3FF - ;

\ ( t i e ): t halved and e raised from sqrt 2 on, so that
\ 1/sqrt 2 < t < sqrt 2, and i/256 <= t < (i + 1)/256.
: LOG-INDEX ( r n n -- r n n ) {: t:r m:n e:n :}
   m $16A09E667F3BCD < if t m 44 rshift e exit then
   t 0.5 f*  m 45 rshift  e 1+ ;

\ ( h l z ): e log 2 - log r + z as h + l, for r = POW-INVERSE's row and
\ z = r t - 1.
: LOG-SUM ( r n n -- r r r ) {: t:r i:n e:n :}
   i 181 - {: j:n :}
   j INVERSE-AT t -1.0 fma {: z:r :}
   j LOG-INV-AT {: l1:r l2:r :}
   e s>f {: ee:r :}
   ee LOG2-HI l1 fma  z  ee LOG2-LO l2 fma  FAST-SUM  z ;

\ For e = 0 and |l| > 2^-24 |h|, h + l renormalised and true.
: LOG-CANCEL ( r r n -- r r bool ) {: h:r l:r e:n :}
   e 0<> if h l false exit then
   l fabs  h fabs -24 POW2 f*  f> 0= if h l false exit then
   h l FAST-TWO-SUM true ;

\ log x as h + l for a finite x > 0, and whether it cancelled (log_1).
: LOG-FIRST ( r -- r r bool )
   LOG-SPLIT LOG-INDEX {: t:r i:n e:n :}
   t i e LOG-SUM {: h:r l:r z:r :}
   z LOG-POLY {: ph:r pl:r :}
   h ph  l pl f+  FAST-SUM  e LOG-CANCEL ;

\ rh past RHO2 or NaN: an overflow as the largest double signed by s, twice,
\ else NaN twice, which the rounding test leaves undecided.
: EXP-HIGH ( r r -- r r ) {: rh:r s:r :}
   rh rh f= rh RHO3 f> and 0= if QNAN QNAN exit then
   $7FEFFFFFFFFFFFFF TRIG-BITS s f* dup ;

\ rh below RHO1: a zero signed by s below RHO0, else NaN twice.
: EXP-LOW ( r r -- r r ) {: rh:r s:r :}
   rh RHO0 f< 0= if QNAN QNAN exit then
   0.0 s f*  -1074 POW2  0.5 s f*  f* ;

\ 2^(i1/4096) 2^(i2/64) for k's low twelve bits, i2 the upper six.
: EXP-TABLES ( n -- r r ) {: k:n :}
   k 63 and T2-AT  k 6 rshift 63 and T1-AT  D-MUL ;

: SCALE ( r r r -- r r ) {: h:r l:r d:r :} h d f*  l d f* ;

\ exp(rh + rl) s = 2^(k/4096) exp(z), k = round(rh 2^12/log 2).
: EXP-CORE ( r r r -- r r ) {: rh:r rl:r s:r :}
   rh INVLOG2-12 f* NEAREST {: k:r :}
   LOG2-12-HI k fnegate rh fma  LOG2-12-LO k fnegate rl fma  f+
   EXP-POLY {: qh:r ql:r :}
   k f>s {: n:n :}
   n EXP-TABLES qh ql D-MUL
   n 4096 FLOOR/ $3FF + 52 lshift TRIG-BITS s f* SCALE ;

\ exp(rh + rl) s as eh + el for s = +-1 (exp_1).
: EXP-FIRST ( r r r -- r r ) {: rh:r rl:r s:r :}
   rh rh f= 0= rh RHO2 f> or if rh s EXP-HIGH exit then
   rh RHO1 f< if rh s EXP-LOW exit then
   rh rl s EXP-CORE ;

\ Whether y log x cannot underflow or overflow spuriously:
\ 2^-969 <= |y| < 2^1014.
: SAFE-EXPONENT? ( r -- bool )
   IEEE754:F64>BITS 52 rshift $7FF and {: ey:n :}
   ey $36 >= ey $7F5 < and ;

\ y log x as rh + rl, and whether the logarithm cancelled.
: POW-LOG ( r r -- r r bool ) {: x:r y:r :}
   x LOG-FIRST {: lh:r ll:r cancel:bool :}
   y SAFE-EXPONENT? if y lh ll else y QNAN QNAN then S-MUL cancel ;

\ The first phase's relative error bound, 2^-63.797 or, after the logarithm
\ cancelled, 2^-57.579, each rounded up.
: PHASE-ERROR ( bool -- r )
   if $3C55700000000000 else $3BF2700000000000 then TRIG-BITS ;

\ x^y s for x > 0, and whether both ends of the error bound round alike.
: POW-FIRST ( r r r -- r bool ) {: x:r y:r s:r :}
   x y POW-LOG {: rh:r rl:r cancel:bool :}
   rh rl s EXP-FIRST {: h:r l:r :}
   cancel PHASE-ERROR {: err:r :}
   err h fnegate l fma h f+ {: low:r :}
   err h l fma h f+ {: high:r :}
   high  low high f= ;

\ CORE-MATH's cr_pow, its second phase (src/binary64/pow/pow.c, pow.h, dint.h).
\
\ dint.h: Copyright (c) 2022, 2023 CERN and Inria.
\ Authors: Tom Hubrecht and Paul Zimmermann.
\ It carries pow.c's permission notice above.

\ (-1)^sgn (hi + lo 2^-64) 2^(ex - 63), hi's top bit set unless hi is 0.
STRUCTURE dint FIELD hi n FIELD lo n FIELD ex n FIELD sgn n ;STRUCTURE

\ Row i - 90, for 90 <= i <= 181: 1/x to 9 bits for x in [i/128,
\ (i + 1)/128), 1 for i = 127 and 128.
create POW-INVERSE-2-1
$B500000000000000 , $0000000000000000 , 0 , 0 ,
$B300000000000000 , $0000000000000000 , 0 , 0 ,
$B100000000000000 , $0000000000000000 , 0 , 0 ,
$AF00000000000000 , $0000000000000000 , 0 , 0 ,
$AD80000000000000 , $0000000000000000 , 0 , 0 ,
$AB80000000000000 , $0000000000000000 , 0 , 0 ,
$AA00000000000000 , $0000000000000000 , 0 , 0 ,
$A800000000000000 , $0000000000000000 , 0 , 0 ,
$A680000000000000 , $0000000000000000 , 0 , 0 ,
$A480000000000000 , $0000000000000000 , 0 , 0 ,
$A300000000000000 , $0000000000000000 , 0 , 0 ,
$A180000000000000 , $0000000000000000 , 0 , 0 ,
$A000000000000000 , $0000000000000000 , 0 , 0 ,
$9E80000000000000 , $0000000000000000 , 0 , 0 ,
$9D00000000000000 , $0000000000000000 , 0 , 0 ,
$9B80000000000000 , $0000000000000000 , 0 , 0 ,
$9A00000000000000 , $0000000000000000 , 0 , 0 ,
$9880000000000000 , $0000000000000000 , 0 , 0 ,
$9700000000000000 , $0000000000000000 , 0 , 0 ,
$9580000000000000 , $0000000000000000 , 0 , 0 ,
$9480000000000000 , $0000000000000000 , 0 , 0 ,
$9300000000000000 , $0000000000000000 , 0 , 0 ,
$9180000000000000 , $0000000000000000 , 0 , 0 ,
$9080000000000000 , $0000000000000000 , 0 , 0 ,
$8F00000000000000 , $0000000000000000 , 0 , 0 ,
$8E00000000000000 , $0000000000000000 , 0 , 0 ,
$8C80000000000000 , $0000000000000000 , 0 , 0 ,
$8B80000000000000 , $0000000000000000 , 0 , 0 ,
$8A80000000000000 , $0000000000000000 , 0 , 0 ,
$8900000000000000 , $0000000000000000 , 0 , 0 ,
$8800000000000000 , $0000000000000000 , 0 , 0 ,
$8700000000000000 , $0000000000000000 , 0 , 0 ,
$8580000000000000 , $0000000000000000 , 0 , 0 ,
$8480000000000000 , $0000000000000000 , 0 , 0 ,
$8380000000000000 , $0000000000000000 , 0 , 0 ,
$8280000000000000 , $0000000000000000 , 0 , 0 ,
$8180000000000000 , $0000000000000000 , 0 , 0 ,
$8000000000000000 , $0000000000000000 , 0 , 0 ,
$8000000000000000 , $0000000000000000 , 0 , 0 ,
$FD00000000000000 , $0000000000000000 , -1 , 0 ,
$FB00000000000000 , $0000000000000000 , -1 , 0 ,
$F900000000000000 , $0000000000000000 , -1 , 0 ,
$F780000000000000 , $0000000000000000 , -1 , 0 ,
$F580000000000000 , $0000000000000000 , -1 , 0 ,
$F380000000000000 , $0000000000000000 , -1 , 0 ,
$F200000000000000 , $0000000000000000 , -1 , 0 ,
$F000000000000000 , $0000000000000000 , -1 , 0 ,
$EE80000000000000 , $0000000000000000 , -1 , 0 ,
$EC80000000000000 , $0000000000000000 , -1 , 0 ,
$EB00000000000000 , $0000000000000000 , -1 , 0 ,
$E900000000000000 , $0000000000000000 , -1 , 0 ,
$E780000000000000 , $0000000000000000 , -1 , 0 ,
$E600000000000000 , $0000000000000000 , -1 , 0 ,
$E480000000000000 , $0000000000000000 , -1 , 0 ,
$E300000000000000 , $0000000000000000 , -1 , 0 ,
$E100000000000000 , $0000000000000000 , -1 , 0 ,
$DF80000000000000 , $0000000000000000 , -1 , 0 ,
$DE00000000000000 , $0000000000000000 , -1 , 0 ,
$DC80000000000000 , $0000000000000000 , -1 , 0 ,
$DB00000000000000 , $0000000000000000 , -1 , 0 ,
$D980000000000000 , $0000000000000000 , -1 , 0 ,
$D880000000000000 , $0000000000000000 , -1 , 0 ,
$D700000000000000 , $0000000000000000 , -1 , 0 ,
$D580000000000000 , $0000000000000000 , -1 , 0 ,
$D400000000000000 , $0000000000000000 , -1 , 0 ,
$D280000000000000 , $0000000000000000 , -1 , 0 ,
$D180000000000000 , $0000000000000000 , -1 , 0 ,
$D000000000000000 , $0000000000000000 , -1 , 0 ,
$CE80000000000000 , $0000000000000000 , -1 , 0 ,
$CD80000000000000 , $0000000000000000 , -1 , 0 ,
$CC00000000000000 , $0000000000000000 , -1 , 0 ,
$CB00000000000000 , $0000000000000000 , -1 , 0 ,
$C980000000000000 , $0000000000000000 , -1 , 0 ,
$C880000000000000 , $0000000000000000 , -1 , 0 ,
$C700000000000000 , $0000000000000000 , -1 , 0 ,
$C600000000000000 , $0000000000000000 , -1 , 0 ,
$C500000000000000 , $0000000000000000 , -1 , 0 ,
$C380000000000000 , $0000000000000000 , -1 , 0 ,
$C280000000000000 , $0000000000000000 , -1 , 0 ,
$C180000000000000 , $0000000000000000 , -1 , 0 ,
$C000000000000000 , $0000000000000000 , -1 , 0 ,
$BF00000000000000 , $0000000000000000 , -1 , 0 ,
$BE00000000000000 , $0000000000000000 , -1 , 0 ,
$BD00000000000000 , $0000000000000000 , -1 , 0 ,
$BC00000000000000 , $0000000000000000 , -1 , 0 ,
$BA80000000000000 , $0000000000000000 , -1 , 0 ,
$B980000000000000 , $0000000000000000 , -1 , 0 ,
$B880000000000000 , $0000000000000000 , -1 , 0 ,
$B780000000000000 , $0000000000000000 , -1 , 0 ,
$B680000000000000 , $0000000000000000 , -1 , 0 ,
$B580000000000000 , $0000000000000000 , -1 , 0 ,
$B480000000000000 , $0000000000000000 , -1 , 0 ,

\ Row j - 8128, for 8128 <= j <= 8256: 8192/j to 14 bits, 1 for j = 8191
\ and 8192.
create POW-INVERSE-2-2
$8100000000000000 , $0000000000000000 , 0 , 0 ,
$80FC000000000000 , $0000000000000000 , 0 , 0 ,
$80F8000000000000 , $0000000000000000 , 0 , 0 ,
$80F4000000000000 , $0000000000000000 , 0 , 0 ,
$80F0000000000000 , $0000000000000000 , 0 , 0 ,
$80EC000000000000 , $0000000000000000 , 0 , 0 ,
$80E8000000000000 , $0000000000000000 , 0 , 0 ,
$80E4000000000000 , $0000000000000000 , 0 , 0 ,
$80E0000000000000 , $0000000000000000 , 0 , 0 ,
$80DC000000000000 , $0000000000000000 , 0 , 0 ,
$80D8000000000000 , $0000000000000000 , 0 , 0 ,
$80D4000000000000 , $0000000000000000 , 0 , 0 ,
$80D0000000000000 , $0000000000000000 , 0 , 0 ,
$80CC000000000000 , $0000000000000000 , 0 , 0 ,
$80C8000000000000 , $0000000000000000 , 0 , 0 ,
$80C4000000000000 , $0000000000000000 , 0 , 0 ,
$80C0000000000000 , $0000000000000000 , 0 , 0 ,
$80BC000000000000 , $0000000000000000 , 0 , 0 ,
$80B8000000000000 , $0000000000000000 , 0 , 0 ,
$80B4000000000000 , $0000000000000000 , 0 , 0 ,
$80B0000000000000 , $0000000000000000 , 0 , 0 ,
$80AC000000000000 , $0000000000000000 , 0 , 0 ,
$80A8000000000000 , $0000000000000000 , 0 , 0 ,
$80A4000000000000 , $0000000000000000 , 0 , 0 ,
$80A0000000000000 , $0000000000000000 , 0 , 0 ,
$809C000000000000 , $0000000000000000 , 0 , 0 ,
$8098000000000000 , $0000000000000000 , 0 , 0 ,
$8094000000000000 , $0000000000000000 , 0 , 0 ,
$8090000000000000 , $0000000000000000 , 0 , 0 ,
$808C000000000000 , $0000000000000000 , 0 , 0 ,
$8088000000000000 , $0000000000000000 , 0 , 0 ,
$8084000000000000 , $0000000000000000 , 0 , 0 ,
$8080000000000000 , $0000000000000000 , 0 , 0 ,
$807C000000000000 , $0000000000000000 , 0 , 0 ,
$8078000000000000 , $0000000000000000 , 0 , 0 ,
$8074000000000000 , $0000000000000000 , 0 , 0 ,
$8070000000000000 , $0000000000000000 , 0 , 0 ,
$806C000000000000 , $0000000000000000 , 0 , 0 ,
$8068000000000000 , $0000000000000000 , 0 , 0 ,
$8064000000000000 , $0000000000000000 , 0 , 0 ,
$8060000000000000 , $0000000000000000 , 0 , 0 ,
$805C000000000000 , $0000000000000000 , 0 , 0 ,
$8058000000000000 , $0000000000000000 , 0 , 0 ,
$8054000000000000 , $0000000000000000 , 0 , 0 ,
$8050000000000000 , $0000000000000000 , 0 , 0 ,
$804C000000000000 , $0000000000000000 , 0 , 0 ,
$8048000000000000 , $0000000000000000 , 0 , 0 ,
$8044000000000000 , $0000000000000000 , 0 , 0 ,
$8040000000000000 , $0000000000000000 , 0 , 0 ,
$803C000000000000 , $0000000000000000 , 0 , 0 ,
$8038000000000000 , $0000000000000000 , 0 , 0 ,
$8034000000000000 , $0000000000000000 , 0 , 0 ,
$8030000000000000 , $0000000000000000 , 0 , 0 ,
$802C000000000000 , $0000000000000000 , 0 , 0 ,
$8028000000000000 , $0000000000000000 , 0 , 0 ,
$8024000000000000 , $0000000000000000 , 0 , 0 ,
$8020000000000000 , $0000000000000000 , 0 , 0 ,
$801C000000000000 , $0000000000000000 , 0 , 0 ,
$8018000000000000 , $0000000000000000 , 0 , 0 ,
$8014000000000000 , $0000000000000000 , 0 , 0 ,
$8010000000000000 , $0000000000000000 , 0 , 0 ,
$800C000000000000 , $0000000000000000 , 0 , 0 ,
$8008000000000000 , $0000000000000000 , 0 , 0 ,
$8000000000000000 , $0000000000000000 , 0 , 0 ,
$8000000000000000 , $0000000000000000 , 0 , 0 ,
$FFF4000000000000 , $0000000000000000 , -1 , 0 ,
$FFEC000000000000 , $0000000000000000 , -1 , 0 ,
$FFE4000000000000 , $0000000000000000 , -1 , 0 ,
$FFDC000000000000 , $0000000000000000 , -1 , 0 ,
$FFD4000000000000 , $0000000000000000 , -1 , 0 ,
$FFCC000000000000 , $0000000000000000 , -1 , 0 ,
$FFC4000000000000 , $0000000000000000 , -1 , 0 ,
$FFBC000000000000 , $0000000000000000 , -1 , 0 ,
$FFB4000000000000 , $0000000000000000 , -1 , 0 ,
$FFAC000000000000 , $0000000000000000 , -1 , 0 ,
$FFA4000000000000 , $0000000000000000 , -1 , 0 ,
$FF9C000000000000 , $0000000000000000 , -1 , 0 ,
$FF94000000000000 , $0000000000000000 , -1 , 0 ,
$FF8C000000000000 , $0000000000000000 , -1 , 0 ,
$FF84000000000000 , $0000000000000000 , -1 , 0 ,
$FF7C000000000000 , $0000000000000000 , -1 , 0 ,
$FF74000000000000 , $0000000000000000 , -1 , 0 ,
$FF6C000000000000 , $0000000000000000 , -1 , 0 ,
$FF64000000000000 , $0000000000000000 , -1 , 0 ,
$FF5C000000000000 , $0000000000000000 , -1 , 0 ,
$FF54000000000000 , $0000000000000000 , -1 , 0 ,
$FF4C000000000000 , $0000000000000000 , -1 , 0 ,
$FF44000000000000 , $0000000000000000 , -1 , 0 ,
$FF3C000000000000 , $0000000000000000 , -1 , 0 ,
$FF34000000000000 , $0000000000000000 , -1 , 0 ,
$FF2C000000000000 , $0000000000000000 , -1 , 0 ,
$FF24000000000000 , $0000000000000000 , -1 , 0 ,
$FF1C000000000000 , $0000000000000000 , -1 , 0 ,
$FF14000000000000 , $0000000000000000 , -1 , 0 ,
$FF0C000000000000 , $0000000000000000 , -1 , 0 ,
$FF04000000000000 , $0000000000000000 , -1 , 0 ,
$FEFC000000000000 , $0000000000000000 , -1 , 0 ,
$FEF4000000000000 , $0000000000000000 , -1 , 0 ,
$FEEC000000000000 , $0000000000000000 , -1 , 0 ,
$FEE4000000000000 , $0000000000000000 , -1 , 0 ,
$FEDC000000000000 , $0000000000000000 , -1 , 0 ,
$FED4000000000000 , $0000000000000000 , -1 , 0 ,
$FECC000000000000 , $0000000000000000 , -1 , 0 ,
$FEC4000000000000 , $0000000000000000 , -1 , 0 ,
$FEBC000000000000 , $0000000000000000 , -1 , 0 ,
$FEB4000000000000 , $0000000000000000 , -1 , 0 ,
$FEAC000000000000 , $0000000000000000 , -1 , 0 ,
$FEA4000000000000 , $0000000000000000 , -1 , 0 ,
$FE9C000000000000 , $0000000000000000 , -1 , 0 ,
$FE98000000000000 , $0000000000000000 , -1 , 0 ,
$FE90000000000000 , $0000000000000000 , -1 , 0 ,
$FE88000000000000 , $0000000000000000 , -1 , 0 ,
$FE80000000000000 , $0000000000000000 , -1 , 0 ,
$FE78000000000000 , $0000000000000000 , -1 , 0 ,
$FE70000000000000 , $0000000000000000 , -1 , 0 ,
$FE68000000000000 , $0000000000000000 , -1 , 0 ,
$FE60000000000000 , $0000000000000000 , -1 , 0 ,
$FE58000000000000 , $0000000000000000 , -1 , 0 ,
$FE50000000000000 , $0000000000000000 , -1 , 0 ,
$FE48000000000000 , $0000000000000000 , -1 , 0 ,
$FE40000000000000 , $0000000000000000 , -1 , 0 ,
$FE38000000000000 , $0000000000000000 , -1 , 0 ,
$FE30000000000000 , $0000000000000000 , -1 , 0 ,
$FE28000000000000 , $0000000000000000 , -1 , 0 ,
$FE20000000000000 , $0000000000000000 , -1 , 0 ,
$FE18000000000000 , $0000000000000000 , -1 , 0 ,
$FE10000000000000 , $0000000000000000 , -1 , 0 ,
$FE08000000000000 , $0000000000000000 , -1 , 0 ,
$FE00000000000000 , $0000000000000000 , -1 , 0 ,

\ -log of POW-INVERSE-2-1's row, to 2^-130.
create POW-LOG-INV-2-1
$B1641795CE3CA97B , $7AF915300E517391 , -2 , 1 ,
$ABB3B8BA2AD362A4 , $D5B6506CC17A01F1 , -2 , 1 ,
$A5F2FCABBBC506DA , $64CA4FB7EC323D73 , -2 , 1 ,
$A0218434353F1DE8 , $6093EFA632530AC8 , -2 , 1 ,
$9BB93315FEC2D792 , $A7589FBA0865790E , -2 , 1 ,
$95C981D5C4E924ED , $29404F5AA577D6B2 , -2 , 1 ,
$914A0FDE7BCB2D12 , $1429ED3AEA197A5D , -2 , 1 ,
$8B3AE55D5D30701C , $E63EAB883717047E , -2 , 1 ,
$86A35ABCD5BA5903 , $EC81C3CBD925CCCF , -2 , 1 ,
$8073622D6A80E634 , $6A97009015316071 , -2 , 1 ,
$F7856E5EE2C9B290 , $C6F2A1B84190A7D7 , -3 , 1 ,
$EE0DE5055F63EB06 , $98A33316DF83BA57 , -3 , 1 ,
$E47FBE3CD4D10D61 , $2EC0F797FDCD1257 , -3 , 1 ,
$DADA8CF47DAD2374 , $4FFB833C3409EE78 , -3 , 1 ,
$D11DE0FF15AB18C9 , $B88D83D4CC613F20 , -3 , 1 ,
$C74946F4436A0552 , $C4F5CB531201C0D1 , -3 , 1 ,
$BD5C481086C848DF , $1B596B5030403240 , -3 , 1 ,
$B3566A13956A86F6 , $FF1B1E1574D9FD54 , -3 , 1 ,
$A9372F1D0DA1BD17 , $200EB71E58CD36DE , -3 , 1 ,
$9EFE158766314E54 , $C571827EFE892FC4 , -3 , 1 ,
$981EB8C723FE97F4 , $A31C134FB702D432 , -3 , 1 ,
$8DB956A97B3D0148 , $3023472CD739F9DE , -3 , 1 ,
$8338A89652CB7150 , $C647EB86498C2CE1 , -3 , 1 ,
$F85186008B15330B , $E64B8B775997898D , -4 , 1 ,
$E2F2A47ADE3A18AE , $B0BF7C0B0D8BB4ED , -4 , 1 ,
$D49369D256AB1B28 , $5E9154E1D5263CD5 , -4 , 1 ,
$BED3B36BD8966422 , $240644D7D9ED08AF , -4 , 1 ,
$B032C549BA861D8E , $F74E27BC92CE336A , -4 , 1 ,
$A176E5F5323781DD , $D4F935996C92E8CC , -4 , 1 ,
$8B29B7751BD70743 , $12E0B9EE992F236D , -4 , 1 ,
$F85186008B15330B , $E64B8B775997898D , -5 , 1 ,
$DA16EB88CB8DF614 , $68A63ECFB66E94AC , -5 , 1 ,
$AC52DD7E4726A463 , $547A963A91BB3012 , -5 , 1 ,
$8D86CC491ECBFE16 , $51776453B7E8254D , -5 , 1 ,
$DCFE013D7C8CBFDE , $A32DBAC46F30CFFF , -6 , 1 ,
$9E75221A352BA779 , $A52B7EA62F2198D0 , -6 , 1 ,
$BEE23AFC0853B6E9 , $289782C20DF350A1 , -7 , 1 ,
$0000000000000000 , $0000000000000000 , 127 , 1 ,
$0000000000000000 , $0000000000000000 , 127 , 1 ,
$C122451C45155104 , $B16137F09A002B3C , -7 , 0 ,
$A195492CC06604E6 , $4A18DFF7CDB4AE5C , -6 , 0 ,
$E31E9760A5578C63 , $F9EB2F284F31C35C , -6 , 0 ,
$8A4F1F2002D46756 , $5BE970314148C645 , -5 , 0 ,
$AB8AE2601E777722 , $03B89D7F254F8D4D , -5 , 0 ,
$CD0C3DAB9EF3DD1B , $13B26F298AA357C8 , -5 , 0 ,
$E65B9E6EED965C36 , $E09F5FE2058D6006 , -5 , 0 ,
$842CC5ACF1D03445 , $1FECDFA819B96098 , -4 , 0 ,
$9103DAE3C2A4EC67 , $E0863DF62AB5671A , -4 , 0 ,
$A242F01EDEFD6A37 , $469355B78DC796E3 , -4 , 0 ,
$AF4AD26CBC8E5BE7 , $0E8B8B88A14FF0CE , -4 , 0 ,
$C0CBF17A071F80DC , $F96FFDF76A147CCC , -4 , 0 ,
$CE06196A692A41FB , $0BE3CCC15326765F , -4 , 0 ,
$DB56446D6AD8DEFF , $A8112E35A60E6375 , -4 , 0 ,
$E8BCBC410C9B219D , $AF7DF76AD29E5B60 , -4 , 0 ,
$F639CC185088FE5D , $4066E87F2C0F7340 , -4 , 0 ,
$842CC5ACF1D03445 , $1FECDFA819B96098 , -3 , 0 ,
$8B064012593D85A5 , $52013C7A80AD089B , -3 , 0 ,
$91EB89524E100D23 , $8FD3DF5C52D67E7B , -3 , 0 ,
$98DCCA69D27C263B , $8E94203F336FC8C5 , -3 , 0 ,
$9FDA2D2CC9465C4F , $032B9565F5355182 , -3 , 0 ,
$A6E3DC4BDE0E3CDB , $0570FF874170D2A9 , -3 , 0 ,
$AB9BE6480C66EA9E , $9AE21FD871B8D27C , -3 , 0 ,
$B2BA75F46099CF8B , $2C3C2E77904AFA78 , -3 , 0 ,
$B9E5C83A7E8A655B , $CBFFE9661FE72421 , -3 , 0 ,
$C11E0B2A8D1E0DDB , $9A631E830FD30904 , -3 , 0 ,
$C8636DCFE5E6CA0A , $88E72835B3292D50 , -3 , 0 ,
$CD43BC6F5D51C3E8 , $FBFB0E3F0FD23074 , -3 , 0 ,
$D49F69E456CF1B79 , $5F53BD2E406E66E7 , -3 , 0 ,
$DC08B985C11E9068 , $3B9CD767C3B1AC53 , -3 , 0 ,
$E1014558BFCDA3E2 , $35470A74BE1230EC , -3 , 0 ,
$E881BF932AF3DAC0 , $C524848E3443E040 , -3 , 0 ,
$ED89ED86A44A01AA , $11D49F96CB88317B , -3 , 0 ,
$F52224F82557A459 , $8DCCA8D7F17FA2A9 , -3 , 0 ,
$FA3A589A6F9146D8 , $388212895529A6FB , -3 , 0 ,
$80F572B1363487B9 , $F5BD0B5B3479D5F4 , -2 , 0 ,
$8389C3026AC3139B , $62DDA9D2270FA1F4 , -2 , 0 ,
$86216B3B0B17188B , $163CEAE88F720F1E , -2 , 0 ,
$8A0B3F79B3BC180F , $049B55EA7D3730D7 , -2 , 0 ,
$8CAB69DCDE17D2F7 , $3AD1AA142B94F16A , -2 , 0 ,
$8F4F0B3C44CFA2A2 , $586E9343C9CFDBAC , -2 , 0 ,
$934B1089A6DC93C1 , $DF5BB3B60554E152 , -2 , 0 ,
$95F783E6E49A9CFA , $4A5004F3EF063313 , -2 , 0 ,
$98A78F0E9AE71D85 , $2CDEC34784707839 , -2 , 0 ,
$9B5B3BB5F088B766 , $D878BBE3D392BE25 , -2 , 0 ,
$9E1293B9998C1DAA , $5B035EAE273A855F , -2 , 0 ,
$A22C8F029CFA45A9 , $DB5B709E0B69E773 , -2 , 0 ,
$A4ED3F9DE620F666 , $9B5E973353638C11 , -2 , 0 ,
$A7B1BF5DD4C07D4E , $699DB68DB75E9A7F , -2 , 0 ,
$AA7A18DBDF0D44AA , $604884A8DD76D08A , -2 , 0 ,
$AD4656DDF6FD070C , $9EA10260FE452BA2 , -2 , 0 ,
$B0168457848F5F48 , $BB6F9FB246068D52 , -2 , 0 ,
$B2EAAC6A67005513 , $F4B716F6FEC8156B , -2 , 0 ,

\ -log of POW-INVERSE-2-2's row, to 2^-136.
create POW-LOG-INV-2-2
$FF015358833C47E1 , $BB481C8EE141695A , -8 , 1 ,
$FB0933B732572A6D , $214CCA3DD1D4796A , -8 , 1 ,
$F710F492711D9D26 , $0FBC7B38B17B2019 , -8 , 1 ,
$F31895E84B1A6BE6 , $B76782B9E88C84CB , -8 , 1 ,
$EF2017B6CBA9CF9A , $2DC85881664025B5 , -8 , 1 ,
$EB2779FBFDF96874 , $CE4AB4E678D0ED03 , -8 , 1 ,
$E72EBCB5ED08382B , $B60585F4C4BB6062 , -8 , 1 ,
$E335DFE2A3A69C2B , $59BCFFE9D5650564 , -8 , 1 ,
$DF3CE3802C7647CD , $3602021FA93B1E18 , -8 , 1 ,
$DB43C78C91EA3E8C , $9944002534D09B3D , -8 , 1 ,
$D74A8C05DE46CE3A , $87AA95782311A277 , -8 , 1 ,
$D35130EA1BA18930 , $B88BE10313A1303D , -8 , 1 ,
$CF57B63753E14083 , $AD54BC31433DDDBA , -8 , 1 ,
$CB5E1BEB90BDFE33 , $E1B7D813E3F825E1 , -8 , 1 ,
$C7646204DBC0FF5E , $14F8C1BE7370F219 , -8 , 1 ,
$C36A88813E44AE6A , $AC27C5A6139CD30C , -8 , 1 ,
$BF708F5EC1749D3C , $2D23A0744E00F594 , -8 , 1 ,
$BB76769B6E4D7F5C , $D235E25FB9644C31 , -8 , 1 ,
$B77C3E354D9D242B , $361EE0BCB5DB0449 , -8 , 1 ,
$B381E62A68027106 , $18660815DA3D7963 , -8 , 1 ,
$AF876E78C5ED5B77 , $39C357B6BFDF81B5 , -8 , 1 ,
$AB8CD71E6F9EE35D , $5076C62C951204F6 , -8 , 1 ,
$A79220196D290D15 , $146244D643F7FA2B , -8 , 1 ,
$A3974967C66EDBA1 , $62BB0F3208D9A1BB , -8 , 1 ,
$9F9C530783244AD2 , $7926E92808BD580D , -8 , 1 ,
$9BA13CF6AACE496C , $4819E620D5FCC068 , -8 , 1 ,
$97A6073344C2B34B , $DC494943D427214E , -8 , 1 ,
$93AAB1BB58284B8B , $DF0805C4161E404C , -8 , 1 ,
$8FAF3C8CEBF6B6A8 , $2D615CAAA0514C3C , -8 , 1 ,
$8BB3A7A606F674A0 , $85C60C12ECA0AEDC , -8 , 1 ,
$87B7F304AFC0DB1A , $4C207A522524F8DE , -8 , 1 ,
$83BC1EA6ECC00F81 , $64243E02C6215A4F , -8 , 1 ,
$FF805515885E0250 , $435AB4DA6A5BB48D , -9 , 1 ,
$F7882D5C7832C6CC , $9E06FC84B6EA5E24 , -9 , 1 ,
$EF8FC61EB4B74F6E , $91AB122EE427CFB5 , -9 , 1 ,
$E7971F584945EFAE , $5F832513E3211643 , -9 , 1 ,
$DF9E390540DA5FBE , $5E7B48CFEEB85AA8 , -9 , 1 ,
$D7A51321A611B0C1 , $B36A9F58EB4CCD08 , -9 , 1 ,
$CFABADA9832A4101 , $3360751E43C7AF35 , -9 , 1 ,
$C7B20898E203B01E , $6FAB78ACA91193CB , -9 , 1 ,
$BFB823EBCC1ED344 , $EB432409CFFDAD8D , -9 , 1 ,
$B7BDFF9E4A9DA959 , $793B5ACF3A336462 , -9 , 1 ,
$AFC39BAC66434F27 , $C3EA2CD93F316B34 , -9 , 1 ,
$A7C8F8122773F38D , $FC679A28E9D9F212 , -9 , 1 ,
$9FCE14CB9634CBA6 , $B20F215BD3B58C61 , -9 , 1 ,
$97D2F1D4BA2C06F0 , $D1AACEDCEFE9D377 , -9 , 1 ,
$8FD78F299AA0C375 , $CBEF6FAC33691E95 , -9 , 1 ,
$87DBECC63E7B01ED , $E2F1775134C8DA75 , -9 , 1 ,
$FFC0154D588733C5 , $3C742A7C76356396 , -10 , 1 ,
$EFC7D18DD4485B9E , $CA47C52B7D7FFCE2 , -10 , 1 ,
$DFCF0E45FBCE3E80 , $7E4CFBD830393B88 , -10 , 1 ,
$CFD5CB6DD9EF05DD , $7370AE83F9E72748 , -10 , 1 ,
$BFDC08FD78C229B9 , $E6DBB624F9739782 , -10 , 1 ,
$AFE1C6ECE1A058DD , $97FA2FD0C9DC723E , -10 , 1 ,
$9FE705341D236102 , $7199CD06AE5D39B3 , -10 , 1 ,
$8FEBC3CB332616FF , $7B6D1248C3E1FD40 , -10 , 1 ,
$FFE0055455887DE0 , $26828C92649A3A39 , -11 , 1 ,
$DFE7839214B4E8AE , $DA6959F7F0E01BF0 , -11 , 1 ,
$BFEE023FAF0C2480 , $B47505BFA5A03B06 , -11 , 1 ,
$9FF3814D2E4A36B2 , $A8740B91C95DF537 , -11 , 1 ,
$FFF0015535588833 , $3C56C598C659C2A3 , -12 , 1 ,
$BFF7008FF5E0C257 , $379EBA7E6465FF63 , -12 , 1 ,
$FFF8005551558885 , $DE026E271EE0549D , -13 , 1 ,
$0000000000000000 , $0000000000000000 , 127 , 1 ,
$0000000000000000 , $0000000000000000 , 127 , 1 ,
$C004802401440C26 , $DFEB485085F6F454 , -13 , 0 ,
$A00640535A37A37A , $6BC1E20EAC8448B4 , -12 , 0 ,
$E00C40E4BD6E4EFD , $C72446CC1BF728BD , -12 , 0 ,
$900A20F319A3E273 , $569B26AAA485EA5C , -11 , 0 ,
$B00F21BBE3E388EE , $5F69768284463B9B , -11 , 0 ,
$D01522DCC4F87991 , $14D9D76196D8043A , -11 , 0 ,
$F01C2465C5E61B6F , $661E135F49A47C40 , -11 , 0 ,
$881213337898871E , $9A31BA0CBC030353 , -10 , 0 ,
$98169478296FAD41 , $7AD1E9C315328F7E , -10 , 0 ,
$A81B9608FC3C50EC , $F105B66EC4703EDE , -10 , 0 ,
$B82117EDF8832797 , $D6AEF30CD312169A , -10 , 0 ,
$C8271A2F2689E388 , $E6E2ACF8F4D4C24A , -10 , 0 ,
$D82D9CD48F574C00 , $28BB3CD9F2A65FB5 , -10 , 0 ,
$E8349FE63CB35564 , $224A96F5A7471C46 , -10 , 0 ,
$F83C236C39273972 , $D462B63756C87E80 , -10 , 0 ,
$842213B747FEC7BB , $3FF51287882500ED , -9 , 0 ,
$8C2655FAA6A1323F , $1AB9679B55F78A6B , -9 , 0 ,
$942AD8843EE1A9CD , $17E4B7AC6C600CB4 , -9 , 0 ,
$9C2F9B581787CF0D , $FD1A09C848E3950E , -9 , 0 ,
$A4349E7A37BC21ED , $318B2DDD9D0A33B4 , -9 , 0 ,
$AC39E1EEA7080DBC , $9DD91E52C79FD070 , -9 , 0 ,
$B43F65B96D55F55A , $72DE1D99CE252EFD , -9 , 0 ,
$BC4529DE92F13F58 , $D7BD1D62EF25480D , -9 , 0 ,
$C44B2E6220866227 , $7F921124F1ECB59E , -9 , 0 ,
$CC5173481F22F03F , $271EE1CD6D5CDF9E , -9 , 0 ,
$D457F8949835A44E , $FAD0CC8B5FAEA8CC , -9 , 0 ,
$DC5EBE4B958E6D6B , $E57A0ACB9D5CD4DF , -9 , 0 ,
$E465C471215E7B41 , $C81BB5A8D789F444 , -9 , 0 ,
$EC6D0B0946384A46 , $9B1BEB40437575F5 , -9 , 0 ,
$F47492180F0FAFEF , $7944509046652D99 , -9 , 0 ,
$FC7C59A18739E6E7 , $94E51EBFF53A2F15 , -9 , 0 ,
$824230D4DD36CDA4 , $8BBC7F765B13EBBE , -8 , 0 ,
$8646551A5A617B6B , $F61305EF7390939C , -8 , 0 ,
$8A4A99A34159D69F , $3ABC32A78AFD4B7B , -8 , 0 ,
$8E4EFE71988D8426 , $17596A598CB29436 , -8 , 0 ,
$92538387669AFA1B , $1C890BEE9A9D743C , -8 , 0 ,
$965828E6B25185EC , $EAAFBD07B543145D , -8 , 0 ,
$9A5CEE9182B15280 , $6517BC4112D64B17 , -8 , 0 ,
$9E61D489DEEB6E53 , $DB94A1DFD653D3A5 , -8 , 0 ,
$A266DAD1CE61D1A3 , $2ADA01CE7ED36080 , -8 , 0 ,
$A66C016B58A7648C , $D3B36C029EA7BB5D , -8 , 0 ,
$AA71485885800538 , $094C529F32403828 , -8 , 0 ,
$AE76AF9B5CE08DFB , $B6B6676248BBA139 , -8 , 0 ,
$B27C3735E6EEDB86 , $7BDD0C2A9C7A679A , -8 , 0 ,
$B47F0724B1906935 , $23DEB274E953A259 , -8 , 0 ,
$B884BF4697559FFA , $DAE7E343FA859415 , -8 , 0 ,
$BC8A97C544FDD5EB , $17759BFF5C717993 , -8 , 0 ,
$C09090A2C35AA070 , $52E7E4DDE874DACE , -8 , 0 ,
$C496A9E11B6EB30C , $A88971F8277A4D11 , -8 , 0 ,
$C89CE382566DE587 , $269DE85F0DF92588 , -8 , 0 ,
$CCA33D887DBD3A1A , $180D255422C3377C , -8 , 0 ,
$D0A9B7F59AF2E3A2 , $46DA70925EE85C05 , -8 , 0 ,
$D4B052CBB7D64BCF , $37968CEAFAF7B453 , -8 , 0 ,
$D8B70E0CDE601954 , $5DFBA4CFDD38A059 , -8 , 0 ,
$DCBDE9BB18BA361B , $4AE21ABE75D5A19B , -8 , 0 ,
$E0C4E5D8713FD576 , $D3BD4FD98A1E6FE5 , -8 , 0 ,
$E4CC0266F27D7A57 , $33CF7D5EBFB93AD3 , -8 , 0 ,
$E8D33F68A730FD7F , $2743C805A4928087 , -8 , 0 ,
$ECDA9CDF9A4993BA , $005DBEB9795455A5 , -8 , 0 ,
$F0E21ACDD6E7D412 , $B6ED80852AE6FD63 , -8 , 0 ,
$F4E9B935685DBE0B , $F237CFF1ACB306B3 , -8 , 0 ,
$F8F178185A2EBFD9 , $0D81648249CECE4C , -8 , 0 ,
$FCF95778B80FBC98 , $176CD56887AC7FE9 , -8 , 0 ,
$8080ABAC46F38946 , $662D417CED007A46 , -7 , 0 ,

\ 2^(i/64) for i = 0..63, to 2^-128.
create POW-T1-2
$8000000000000000 , $0000000000000000 , 0 , 0 ,
$8164D1F3BC030773 , $7BE56527BD14DEF5 , 0 , 0 ,
$82CD8698AC2BA1D7 , $3E2A475B46520BFF , 0 , 0 ,
$843A28C3ACDE4046 , $1AF92ECA13FD1582 , 0 , 0 ,
$85AAC367CC487B14 , $C5C95B8C2154C1B2 , 0 , 0 ,
$871F61969E8D1010 , $3A1727C57B52A956 , 0 , 0 ,
$88980E8092DA8527 , $5DF8D76C98C67563 , 0 , 0 ,
$8A14D575496EFD9A , $080CA1D92C3680C2 , 0 , 0 ,
$8B95C1E3EA8BD6E6 , $FBE4628758A53C90 , 0 , 0 ,
$8D1ADF5B7E5BA9E5 , $B4C7B4968E41AD36 , 0 , 0 ,
$8EA4398B45CD53C0 , $2DC0144C8783D4C6 , 0 , 0 ,
$9031DC431466B1DC , $775814A8494E87E2 , 0 , 0 ,
$91C3D373AB11C336 , $0FD6D8E0AE5AC9D8 , 0 , 0 ,
$935A2B2F13E6E92B , $D339940E9D924EE7 , 0 , 0 ,
$94F4EFA8FEF70961 , $2E8AFAD12551DE54 , 0 , 0 ,
$96942D3720185A00 , $48EA9B683A9C22C5 , 0 , 0 ,
$9837F0518DB8A96F , $46AD23182E42F6F6 , 0 , 0 ,
$99E0459320B7FA64 , $E43086CB34B5FCAF , 0 , 0 ,
$9B8D39B9D54E5538 , $A2A817A2A3CC3F1F , 0 , 0 ,
$9D3ED9A72CFFB750 , $DE494CF050E99B0B , 0 , 0 ,
$9EF5326091A111AD , $A0911F09EBB9FDD1 , 0 , 0 ,
$A0B0510FB9714FC2 , $192DC79EDB0FD9A9 , 0 , 0 ,
$A27043030C496818 , $9B7A04EF80CFDEA8 , 0 , 0 ,
$A43515AE09E6809E , $0D1DB4831781E1EF , 0 , 0 ,
$A5FED6A9B15138EA , $1CBD7F621710701B , 0 , 0 ,
$A7CD93B4E9653569 , $9EC5B4D5039F72AF , 0 , 0 ,
$A9A15AB4EA7C0EF8 , $541E24EC3531FA73 , 0 , 0 ,
$AB7A39B5A93ED337 , $658023B2759E0079 , 0 , 0 ,
$AD583EEA42A14AC6 , $4980A8C8F59A2EC4 , 0 , 0 ,
$AF3B78AD690A4374 , $DF26101CCBB35033 , 0 , 0 ,
$B123F581D2AC258F , $87D037E96D215D8E , 0 , 0 ,
$B311C412A9112489 , $3ECF14DC798A519C , 0 , 0 ,
$B504F333F9DE6484 , $597D89B3754ABE9F , 0 , 0 ,
$B6FD91E328D17791 , $07165F0DDD541A5A , 0 , 0 ,
$B8FBAF4762FB9EE9 , $1B879778566B65A2 , 0 , 0 ,
$BAFF5AB2133E45FB , $74D519D24593838C , 0 , 0 ,
$BD08A39F580C36BE , $A8811FB66D0FAF7A , 0 , 0 ,
$BF1799B67A731082 , $E815D0ABCBF0B851 , 0 , 0 ,
$C12C4CCA66709456 , $7C457D59A50087B5 , 0 , 0 ,
$C346CCDA24976407 , $20EC856128B83A42 , 0 , 0 ,
$C5672A115506DADD , $3E2AD0C964DD9F37 , 0 , 0 ,
$C78D74C8ABB9B15C , $C13A2E3976C0277E , 0 , 0 ,
$C9B9BD866E2F27A2 , $80E1F92A0511697E , 0 , 0 ,
$CBEC14FEF2727C5C , $F4907C8F45EBF6DD , 0 , 0 ,
$CE248C151F8480E3 , $E235838F95F2C6ED , 0 , 0 ,
$D06333DAEF2B2594 , $D6D45C6559A4D502 , 0 , 0 ,
$D2A81D91F12AE45A , $12248E57C3DE4028 , 0 , 0 ,
$D4F35AABCFEDFA1F , $5921DEFFA6262C5B , 0 , 0 ,
$D744FCCAD69D6AF4 , $39A68BB9902D3FDE , 0 , 0 ,
$D99D15C278AFD7B5 , $FE873DECA3E12BAC , 0 , 0 ,
$DBFBB797DAF23755 , $3D840D5A9E29AA64 , 0 , 0 ,
$DE60F4825E0E9123 , $DD07A2D9E8466859 , 0 , 0 ,
$E0CCDEEC2A94E111 , $065895048DD333CA , 0 , 0 ,
$E33F8972BE8A5A51 , $09BFE90795980EED , 0 , 0 ,
$E5B906E77C8348A8 , $1E5E8F4A4EDBB0ED , 0 , 0 ,
$E8396A503C4BDC68 , $791790D0AC70C7DE , 0 , 0 ,
$EAC0C6E7DD24392E , $D02D75B3706E54FB , 0 , 0 ,
$ED4F301ED9942B84 , $600D2DB6A64BFB12 , 0 , 0 ,
$EFE4B99BDCDAF5CB , $46561CF6948DB913 , 0 , 0 ,
$F281773C59FFB139 , $E8980A9CC8F47A4B , 0 , 0 ,
$F5257D152486CC2C , $7B9D0C7AED980FC3 , 0 , 0 ,
$F7D0DF730AD13BB8 , $FE90D496D60FB6EB , 0 , 0 ,
$FA83B2DB722A033A , $7C25BB14315D7FCD , 0 , 0 ,
$FD3E0C0CF486C174 , $853F3A5931E0EE03 , 0 , 0 ,

\ 2^(i/4096) for i = 0..63, to 2^-128.
create POW-T2-2
$8000000000000000 , $0000000000000000 , 0 , 0 ,
$80058BAF7FEE3B5D , $1C718B38E549CB93 , 0 , 0 ,
$800B179C82028FD0 , $945E54E2AE18F2F0 , 0 , 0 ,
$8010A3C708E73282 , $2B96D62D51C15A07 , 0 , 0 ,
$8016302F17467628 , $3690DFE44D11D008 , 0 , 0 ,
$801BBCD4AFCACB08 , $E23A986BD3E626F0 , 0 , 0 ,
$802149B7D51EBEFB , $7BDBADBC888AEB29 , 0 , 0 ,
$8026D6D889ECFD69 , $B904BBFB40D3A2B7 , 0 , 0 ,
$802C6436D0E04F50 , $FF8CE94A6797B3CE , 0 , 0 ,
$8031F1D2ACA39B43 , $AD9DB772901D96B6 , 0 , 0 ,
$80377FAC1FE1E56A , $61CD0BFFD7CFC683 , 0 , 0 ,
$803D0DC32D464F85 , $43456F71B96AFFD4 , 0 , 0 ,
$80429C17D77C18ED , $49FC841AFBA9C3C6 , 0 , 0 ,
$80482AAA212E9E95 , $86F7B54F6C45C85E , 0 , 0 ,
$804DB97A0D095B0C , $6C9F1F7D1EFCFE68 , 0 , 0 ,
$805348879DB7E67D , $171EB1CEEF1D1F28 , 0 , 0 ,
$8058D7D2D5E5F6B0 , $94D589F608EE4AA2 , 0 , 0 ,
$805E675BB83F5F0F , $2ED38AB8472B2144 , 0 , 0 ,
$8063F722477010A1 , $B1652DE1378AF1A1 , 0 , 0 ,
$8069872686241A12 , $B4AD9233A0390CAD , 0 , 0 ,
$806F17687707A7AF , $E54EC5F966EB1872 , 0 , 0 ,
$8074A7E81CC7036B , $4D204ECFC11F4AAB , 0 , 0 ,
$807A38A57A0E94DC , $9BF3EF4D9BE2D1E4 , 0 , 0 ,
$807FC9A0918AE142 , $7068AB2230585D13 , 0 , 0 ,
$80855AD965E88B83 , $A0CC0A49C10EA66B , 0 , 0 ,
$808AEC4FF9D45430 , $84099BF6830F2768 , 0 , 0 ,
$80907E044FFB1984 , $3AA8B9CBBC65A8AB , 0 , 0 ,
$80960FF66B09D765 , $F7D88C0928BA3947 , 0 , 0 ,
$809BA2264DADA76A , $4A8A4F44BB703DB6 , 0 , 0 ,
$80A13493FA93C0D4 , $6699DC50DD96B774 , 0 , 0 ,
$80A6C73F74697897 , $6E0472ED4CCFA2E0 , 0 , 0 ,
$80AC5A28BDDC4157 , $BA2DC7E0C72E51BA , 0 , 0 ,
$80B1ED4FD999AB6C , $25335719B6E6FD20 , 0 , 0 ,
$80B780B4CA4F64DF , $534DFA7417846AA4 , 0 , 0 ,
$80BD145792AB3970 , $FC41C5C2D5336CCC , 0 , 0 ,
$80C2A838355B1297 , $34DC28BAED8F3FDE , 0 , 0 ,
$80C83C56B50CF77F , $B880575EA03548C1 , 0 , 0 ,
$80CDD0B3146F0D11 , $32C1F98704428C71 , 0 , 0 ,
$80D3654D562F95EC , $890E222A5EB95372 , 0 , 0 ,
$80D8FA257CFCF26E , $24628EFD9CA9D59B , 0 , 0 ,
$80DE8F3B8B85A0AF , $3B13310F5AD57FB1 , 0 , 0 ,
$80E4248F84783C87 , $1A9DFEFAEB616564 , 0 , 0 ,
$80E9BA216A837F8C , $718D1151D109BF98 , 0 , 0 ,
$80EF4FF140564116 , $996709DA2E25F04C , 0 , 0 ,
$80F4E5FF089F763E , $E0ADC640ACAA6B0B , 0 , 0 ,
$80FA7C4AC60E31E1 , $D4EB5EDC6B341283 , 0 , 0 ,
$810012D47B51A4A0 , $8CCD7223820719E3 , 0 , 0 ,
$8105A99C2B191CE1 , $F24EBD6EB9CA4292 , 0 , 0 ,
$810B40A1D81406D4 , $0CEF03AB14A66550 , 0 , 0 ,
$8110D7E584F1EC6D , $4BF94297D1519822 , 0 , 0 ,
$81166F673462756D , $D0D8372F966CF15E , 0 , 0 ,
$811C0726E9156760 , $B97931DB7B7BE2EC , 0 , 0 ,
$81219F24A5BAA59D , $6ABD3B0EAB9C7048 , 0 , 0 ,
$812737606D023148 , $DAF888E96508151A , 0 , 0 ,
$812CCFDA419C2956 , $DC8046821F46122E , 0 , 0 ,
$813268922638CA8B , $6846AD73A8D9027F , 0 , 0 ,
$813801881D886F7B , $E885724F14131287 , 0 , 0 ,
$813D9ABC2A3B9090 , $83768490519DF895 , 0 , 0 ,
$8143342E4F02C405 , $661B22B45E25DE18 , 0 , 0 ,
$8148CDDE8E8EBDEC , $0F11430FEF78C6EE , 0 , 0 ,
$814E67CCEB90502C , $99775205944EADC4 , 0 , 0 ,
$815401F968B86A87 , $07DE463A40D18261 , 0 , 0 ,
$81599C6408B81A94 , $8F4A0B6748DF7960 , 0 , 0 ,
$815F370CCE408BC8 , $E2404468CFE5AB9F , 0 , 0 ,

\ log(1 + z) in z, |z| < 0.0001221: the coefficients of degree 9
\ down to 1, to 2^-128.316 relative.
create POW-P2
$E38E3954A09E560E , $0000000000000000 , -4 , 0 ,
$800000399D09D767 , $0000000000000000 , -3 , 1 ,
$9249249249248676 , $0000000000000000 , -3 , 0 ,
$AAAAAAAAAAAA9FDD , $0000000000000000 , -3 , 1 ,
$CCCCCCCCCCCCCCCC , $CCCDC5FE0EF93B8D , -3 , 0 ,
$8000000000000000 , $0000600135B960D8 , -2 , 1 ,
$AAAAAAAAAAAAAAAA , $AAAAAAAAAAA77B5E , -2 , 0 ,
$FFFFFFFFFFFFFFFF , $FFFFFFFFFFFE33CA , -2 , 1 ,
$8000000000000000 , $0000000000000000 , 0 , 0 ,

\ exp z in z, |z| < 0.00016923: the coefficients of degree 7
\ down to 0, to 2^-122.415 relative.
create POW-Q2
$D00D00CD98416862 , $0000000000000000 , -13 , 0 ,
$B60B60B932146A54 , $0000000000000000 , -10 , 0 ,
$8888888888888897 , $0000000000000000 , -7 , 0 ,
$AAAAAAAAAAAAAAA3 , $0000000000000000 , -5 , 0 ,
$AAAAAAAAAAAAAAAA , $AAAAAA6A1E0776AE , -3 , 0 ,
$8000000000000000 , $0000000C06F3CD29 , -1 , 0 ,
$8000000000000000 , $0000000000000088 , 0 , 0 ,
$FFFFFFFFFFFFFFFF , $FFFFFFFFFFFFFFD0 , -1 , 0 ,

: DINT@ ( ^n -- dint ) {: p:^n :}
   p @  p cell+ @  p 2 cells + @  p 3 cells + @  DINT-MAKE ;

\ Row i of a table of dints.
: DINT-ROW ( n ^n -- dint ) swap 4 * cells + DINT@ ;

: P2-AT ( n -- dint ) POW-P2 DINT-ROW ;
: Q2-AT ( n -- dint ) POW-Q2 DINT-ROW ;

: DINT-ZERO ( -- dint ) 0 0 -1076 0 DINT-MAKE ;
: DINT-MINUS-ONE ( -- dint ) $8000000000000000 0 0 1 DINT-MAKE ;

\ log 2 to 2^-129.97.
: DINT-LOG2 ( -- dint )
   $B17217F7D1CF79AB $C9E3B39803F2F6AF -1 0 DINT-MAKE ;

\ 2^12/log 2 to 2^-52.96.
: DINT-LOG2-INV ( -- dint ) $B8AA3B295C17F0BC 0 12 0 DINT-MAKE ;

: DINT-HI ( dint -- n ) DINT-UNMAKE 2drop drop ;
: DINT-EX ( dint -- n ) DINT-UNMAKE drop nip nip ;
: DINT-SGN ( dint -- n ) DINT-UNMAKE nip nip nip ;
: DINT-ZERO? ( dint -- bool ) DINT-HI 0= ;
: DINT-NEGATE ( dint -- dint ) DINT-UNMAKE 1 xor DINT-MAKE ;

\ a 2^k.
: DINT-SCALE ( dint n -- dint ) {: a:dint k:n :}
   a DINT-UNMAKE {: h:n l:n e:n s:n :}
   h l e k + s DINT-MAKE ;

\ -1, 0 or 1 as a is below, equal to or above b.
: CMP ( n n -- n ) {: a:n b:n :} a b < bool>n  b a < bool>n - ;
: UCMP ( n n -- n ) {: a:n b:n :} a b U< bool>n  b a U< bool>n - ;

\ UCMP of two 128-bit naturals, each a high word and a low word.
: UCMP128 ( n n n n -- n ) {: ah:n al:n bh:n bl:n :}
   ah bh = if al bl UCMP exit then
   ah bh UCMP ;

\ A 128-bit natural shifted left by k, 0 <= k < 128.
: SHL128 ( n n n -- n n ) {: h:n l:n k:n :}
   k 0= if h l exit then
   k 64 >= if l k 64 - lshift 0 exit then
   h k lshift  l 64 k - rshift or  l k lshift ;

\ A 128-bit natural shifted right by k, 0 <= k < 128.
: SHR128 ( n n n -- n n ) {: h:n l:n k:n :}
   k 0= if h l exit then
   k 64 >= if 0  h k 64 - rshift exit then
   h k rshift  l k rshift  h 64 k - lshift or ;

: ADD128 ( n n n n -- n n ) {: ah:n al:n bh:n bl:n :}
   al bl + {: l:n :}
   ah bh +  l al SUM-CARRY +  l ;

: SUB128 ( n n n n -- n n ) {: ah:n al:n bh:n bl:n :}
   ah bh -  al bl U< bool>n +  al bl - ;

: CLZ128 ( n n -- n ) {: h:n l:n :}
   h 0<> if h leading-zeros exit then
   l leading-zeros 64 + ;

\ -1, 0 or 1 as |a| is below, equal to or above |b|.
: DINT-CMP-ABS ( dint dint -- n ) {: a:dint b:dint :}
   a DINT-ZERO? if b DINT-ZERO? if 0 else -1 then exit then
   b DINT-ZERO? if 1 exit then
   a DINT-EX b DINT-EX CMP {: c:n :}
   c 0<> if c exit then
   a DINT-UNMAKE 2drop  b DINT-UNMAKE 2drop  UCMP128 ;

\ DINT-CMP-ABS from the high words, for a and b not 0.
: DINT-CMP-11 ( dint dint -- n ) {: a:dint b:dint :}
   a DINT-EX b DINT-EX CMP {: c:n :}
   c 0<> if c exit then
   a DINT-HI b DINT-HI UCMP ;

\ a + b for |a| = |b|.
: DINT-TWICE ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-SGN b DINT-SGN <> if DINT-ZERO exit then
   a 1 DINT-SCALE ;

\ A significand shifted right by an exponent difference k, 0 from k = 128
\ on, k unsigned.
: ALIGNED ( n n n -- n n ) {: h:n l:n k:n :}
   k 128 U< if h l k SHR128 exit then
   0 0 ;

\ A + B, halved with its top bit set on a carry out: ( h l c ), c the
\ halving.
: SUM-128 ( n n n n -- n n n ) {: ah:n al:n bh:n bl:n :}
   ah al bh bl ADD128 {: ch:n cl:n :}
   ch cl ah al UCMP128 0< 0= if ch cl 0 exit then
   ch cl 1 SHR128 {: h:n l:n :}
   h $8000000000000000 or  l 1 ;

\ The subtrahend of A 2^d: b >> k shifted left by d, or b 2^(d - 1) for
\ k = 1, whose last bit the shift right lost.
: SUBTRAHEND ( n n n n -- n n ) {: bh:n bl:n k:n d:n :}
   k 1 = if bh bl d 1- SHL128 exit then
   bh bl k ALIGNED d SHL128 ;

\ A - (b >> k) shifted left until its top bit is set: ( h l d ), d the shift.
\ A shift d redoes the difference from A 2^d, which for k = 1 restores b's bit.
: DIFF-128 ( n n n n n -- n n n ) {: ah:n al:n bh:n bl:n k:n :}
   ah al  bh bl k ALIGNED  SUB128 {: ch:n cl:n :}
   ch cl CLZ128 {: d:n :}
   d 0= if ch cl 0 exit then
   ah al d SHL128  bh bl k d SUBTRAHEND  SUB128 {: eh:n el:n :}
   eh leading-zeros {: e:n :}
   eh el e SHL128  d e + ;

\ a + b for |a| > |b| and opposite signs.
: DINT-DIFF ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE {: ah:n al:n ae:n as:n :}
   b DINT-UNMAKE drop {: bh:n bl:n be:n :}
   ah al bh bl ae be - DIFF-128 {: h:n l:n d:n :}
   h l ae d - as DINT-MAKE ;

\ a + b for |a| > |b| and one sign.
: DINT-SUM ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE {: ah:n al:n ae:n as:n :}
   b DINT-UNMAKE drop {: bh:n bl:n be:n :}
   ah al  bh bl ae be - ALIGNED  SUM-128 {: h:n l:n c:n :}
   h l ae c + as DINT-MAKE ;

\ a + b to 2 ulps (add_dint).
: DINT-ADD ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE 2drop or 0= if b exit then
   a b DINT-CMP-ABS {: c:n :}
   c 0= if a b DINT-TWICE exit then
   c 0< if b a else a b then {: p:dint q:dint :}
   p DINT-SGN q DINT-SGN <> if p q DINT-DIFF exit then
   p q DINT-SUM ;

\ A - B for A > B, shifted left until its top bit is set: ( h e ), e the
\ exponent's change.
: DIFF-64 ( n n -- n n ) {: a:n b:n :}
   a b - {: c:n :}  c leading-zeros {: d:n :}  c d lshift  d negate ;

\ A + B, halved with its top bit set on a carry out: ( h e ).
: SUM-64 ( n n -- n n ) {: a:n b:n :}
   a b + {: c:n :}
   c a U< if c 1 rshift $8000000000000000 or 1 exit then
   c 0 ;

\ a + b for |a| > |b| from the high words.
: ADD-11-ORDERED ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE rot drop {: ah:n ae:n as:n :}
   b DINT-UNMAKE rot drop {: bh:n be:n bs:n :}
   ae be - {: k:n :}
   k 0 > if k 64 < if bh k rshift else 0 then else bh then {: bk:n :}
   as bs <> if ah bk DIFF-64 else ah bk SUM-64 then {: h:n e:n :}
   h 0 ae e + as DINT-MAKE ;

\ a + b to 2 ulps of 64 bits from the high words (add_dint_11). The sum's
\ low word is 0: add_dint_11 leaves r's, which cr_pow never reads.
: DINT-ADD-11 ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-ZERO? if b exit then
   b DINT-ZERO? if a exit then
   a b DINT-CMP-11 {: c:n :}
   c 0= if a b DINT-TWICE exit then
   c 0< if b a else a b then ADD-11-ORDERED ;

\ A product's significand h l, below 2^128 and from 2^126, as a dint:
\ shifted left once unless its top bit is set, which raises e.
: DINT-PRODUCT ( n n n n -- dint ) {: h:n l:n e:n s:n :}
   h 63 rshift {: t:n :}
   t 0= if h l 1 SHL128 else h l then
   e t +  s DINT-MAKE ;

\ a b from the high words, exactly (mul_dint_11).
: DINT-MUL-11 ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE rot drop {: ah:n ae:n as:n :}
   b DINT-UNMAKE rot drop {: bh:n be:n bs:n :}
   ah bh WIDE-MUL swap  ae be +  as bs xor  DINT-PRODUCT ;

\ a b to 2 ulps with b's low word taken as 0 (mul_dint_21).
: DINT-MUL-21 ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE {: ah:n al:n ae:n as:n :}
   b DINT-UNMAKE rot drop {: bh:n be:n bs:n :}
   ah bh WIDE-MUL swap  0  al bh WIDE-MUL nip  ADD128
   ae be +  as bs xor  DINT-PRODUCT ;

\ a b to 6 ulps (mul_dint).
: DINT-MUL ( dint dint -- dint ) {: a:dint b:dint :}
   a DINT-UNMAKE {: ah:n al:n ae:n as:n :}
   b DINT-UNMAKE {: bh:n bl:n be:n bs:n :}
   ah bl WIDE-MUL nip {: m1:n :}  al bh WIDE-MUL nip {: m2:n :}
   m1 m2 + {: m:n :}
   ah bh WIDE-MUL swap  m m1 SUM-CARRY m  ADD128
   ae be +  as bs xor  DINT-PRODUCT ;

\ a b for an integer b, |b| < 2^23, to 1 ulp (mul_dint_int64).
: DINT-MUL-INT ( dint n -- dint ) {: a:dint b:n :}
   b 0= if DINT-ZERO exit then
   a DINT-UNMAKE {: ah:n al:n ae:n as:n :}
   b abs {: c:n :}
   ah c WIDE-MUL swap {: ph:n pl:n :}
   ph leading-zeros {: m:n :}
   ph pl m SHL128  al c WIDE-MUL swap m 1- SHL128 63 SHR128
   SUM-128 {: h:n l:n e:n :}
   h l  ae 64 + m - e +  as b 0< if 1 xor then  DINT-MAKE ;

\ a truncated to an integer, |a| < 2^63 (dint_toi).
: DINT>N ( dint -- n )
   DINT-UNMAKE rot drop {: h:n e:n s:n :}
   e 0< if 0 exit then
   h 63 e - rshift  s 0<> if negate then ;

\ x as a dint, exactly (dint_fromd).
: >DINT ( r -- dint ) {: x:r :}
   x IEEE754:F64>BITS {: bits:n :}
   bits 52 rshift $7FF and {: e:n :}
   bits $FFFFFFFFFFFFF and  e 0<> if HIDDEN-BIT + then {: m:n :}
   m leading-zeros {: t:n :}
   m t lshift  0  e $3FF -  t 11 > if t 12 - - then
   x f0< if 1 else 0 then  DINT-MAKE ;

\ c + z r, by mul_dint_11 and add_dint_11.
: HORNER-11 ( dint dint dint -- dint ) {: r:dint z:dint c:dint :}
   c  z r DINT-MUL-11  DINT-ADD-11 ;

\ c + z r, by mul_dint_11 and add_dint.
: HORNER-11-FULL ( dint dint dint -- dint ) {: r:dint z:dint c:dint :}
   c  z r DINT-MUL-11  DINT-ADD ;

\ c + r z, by mul_dint_21 and add_dint.
: HORNER-21 ( dint dint dint -- dint ) {: r:dint z:dint c:dint :}
   c  r z DINT-MUL-21  DINT-ADD ;

\ c + z r, by mul_dint and add_dint.
: HORNER-FULL ( dint dint dint -- dint ) {: r:dint z:dint c:dint :}
   c  z r DINT-MUL  DINT-ADD ;

\ log(1 + z) for |z| <= 2^-13, to 2^-124.82 relative (p_2).
: LOG-POLY-2 ( dint -- dint ) {: z:dint :}
   0 P2-AT  z 1 P2-AT HORNER-11  z 2 P2-AT HORNER-11
   z 3 P2-AT HORNER-11  z 4 P2-AT HORNER-11-FULL
   z 5 P2-AT HORNER-21  z 6 P2-AT HORNER-21
   z 7 P2-AT HORNER-21  z 8 P2-AT HORNER-21  z DINT-MUL-21 ;

\ exp y for |y| < 0.00016923, to 2^-122.29 relative (q_2).
: EXP-POLY-2 ( dint -- dint ) {: y:dint :}
   0 Q2-AT  y 1 Q2-AT HORNER-11  y 2 Q2-AT HORNER-11
   y 3 Q2-AT HORNER-11-FULL  y 4 Q2-AT HORNER-FULL
   y 5 Q2-AT HORNER-FULL  y 6 Q2-AT HORNER-FULL
   y 7 Q2-AT HORNER-FULL ;

\ x = 2^e t with sqrt 2/2 < t < sqrt 2: ( t i e ), i = floor(t 2^7).
: LOG-REDUCE-2 ( dint -- dint n n )
   DINT-UNMAKE {: h:n l:n e:n s:n :}
   $B504F333F9DE6484 h U< if
      h l -1 s DINT-MAKE  h 57 rshift  e 1+ exit
   then
   h l 0 s DINT-MAKE  h 56 rshift  e ;

\ z = t r1 r2 - 1, exactly, r1 POW-INVERSE-2-1's row i - 90 and r2
\ POW-INVERSE-2-2's row j - 8128 for j = floor(t r1 2^13): ( z j ).
: LOG-Z-2 ( dint n -- dint n ) {: t:dint i:n :}
   t  i 90 - POW-INVERSE-2-1 DINT-ROW  DINT-MUL-11 {: u:dint :}
   u DINT-HI  50 u DINT-EX -  rshift {: j:n :}
   DINT-MINUS-ONE
   u  j 8128 - POW-INVERSE-2-2 DINT-ROW  DINT-MUL-11  DINT-ADD  j ;

\ log x for x > 0, to 2^-122.88 relative (log_2): e log 2 - log r1
\ - log r2 + log(1 + z).
: LOG-SECOND ( dint -- dint )
   LOG-REDUCE-2 {: t:dint i:n e:n :}
   t i LOG-Z-2 {: z:dint j:n :}
   i 90 - POW-LOG-INV-2-1 DINT-ROW
   j 8128 - POW-LOG-INV-2-2 DINT-ROW  z LOG-POLY-2  DINT-ADD  DINT-ADD
   DINT-LOG2 e DINT-MUL-INT  DINT-ADD ;

\ exp x for |x| >= 1024: 2^1025 for x > 0, 2^-1076 for x < 0.
: EXP-HUGE ( dint -- dint )
   DINT-UNMAKE {: h:n l:n e:n s:n :}
   h l  s 0<> if -1076 else 1025 then  0 DINT-MAKE ;

\ ( y k ): y = x - k log 2/2^12, exactly, for k = trunc(x 2^12/log 2).
: EXP-REDUCE-2 ( dint -- dint n ) {: x:dint :}
   x DINT-LOG2-INV DINT-MUL-11 DINT>N {: k:n :}
   x  DINT-LOG2 k DINT-MUL-INT -12 DINT-SCALE DINT-NEGATE  DINT-ADD  k ;

\ exp x for |x| < 744.45, to 2^-121.70 relative (exp_2):
\ 2^(k/4096) exp y from 2^(i/64), 2^(i/4096) and the polynomial.
: EXP-SECOND ( dint -- dint ) {: x:dint :}
   x DINT-EX 10 >= if x EXP-HUGE exit then
   x EXP-REDUCE-2 {: y:dint k:n :}
   k 63 and POW-T2-2 DINT-ROW
   k 6 rshift 63 and POW-T1-2 DINT-ROW  y EXP-POLY-2  DINT-MUL  DINT-MUL
   k 4096 FLOOR/ DINT-SCALE ;

\ |x|^y signed by s, to 2^-113.17 relative.
: POW-R ( r r r -- dint ) {: x:r y:r s:r :}
   x >DINT LOG-SECOND  y >DINT DINT-MUL-21  EXP-SECOND
   DINT-UNMAKE drop  s -1.0 f= if 1 else 0 then  DINT-MAKE ;

\ The 64 bits after a subnormal's round bit, h l 2^(e - 63) below 2^-1022.
: SUBNORMAL-BITS ( n n n -- n ) {: h:n l:n e:n :}
   -1022 e - {: k:n :}
   l 10 k + rshift  h 54 k - lshift or ;

\ Whether r, at most 29126 of its last bits from x^y, rounds as x^y does: the
\ 64 bits after the round bit lie over 28 from a boundary, 14 for a subnormal.
: ROUNDS? ( dint -- bool )
   DINT-UNMAKE drop {: h:n l:n e:n :}
   e -1022 < if
      h l e SUBNORMAL-BITS 14
   else
      l 10 rshift  h 54 lshift or  28
   then {: m:n b:n :}
   b 2 *  m b +  U< ;

\ hi's 53 bits as 1 <= m < 2 signed by s, plus a half ulp for the round bit
\ and a quarter for any bit below it: the sum rounds to nearest even.
: ROUND-HI ( n n n -- r ) {: h:n l:n s:n :}
   h 11 rshift  $3FF0000000000000 or  s 63 lshift or  TRIG-BITS
   0.0
   h 10 rshift 1 and 0<> if -53 POW2 f+ then
   h $3FF and l or 0<> if -54 POW2 f+ then
   s 0<> if fnegate then  f+ ;

\ A dint below 2^-1074 for k = 64, below 2^-1075 past it, rounded to
\ nearest: 2^-1074 above half of it, else 0, signed by s.
: TINY-ROUND ( n n n n -- r ) {: h:n l:n k:n s:n :}
   h 1 lshift l or 0<>  h 63 rshift 0<> and  k 64 = and
   if -1074 POW2 else 0.0 then
   s 0<> if fnegate then ;

\ a below 2^-1022 rounded to nearest (dint_tod_subnormal).
: DINT>F-SUBNORMAL ( dint -- r )
   DINT-UNMAKE {: h:n l:n e:n s:n :}
   -1011 e - {: k:n :}
   k 64 >= if h l k s TINY-ROUND exit then
   h k rshift {: m:n :}
   h k 1- rshift 1 and {: rb:n :}
   h 65 k - lshift l or 0<> if rb else m rb and then  m +
   s 63 lshift or  TRIG-BITS ;

\ a rounded to nearest (dint_tod); from 2^1024 on, inf.
: DINT>F ( dint -- r ) {: a:dint :}
   a DINT-EX -1022 < if a DINT>F-SUBNORMAL exit then
   a DINT-UNMAKE {: h:n l:n e:n s:n :}
   h l s ROUND-HI {: m:r :}
   e 1024 = if m 2.0 f* 1023 POW2 f* exit then
   e 1024 > if $7FEFFFFFFFFFFFFF TRIG-BITS dup f* exit then
   m e POW2 f* ;

\ CORE-MATH's cr_pow, its exact and midpoint cases (pow.c is_exact, exact_pow).

\ Row y, for 1 <= y <= 33: m^y fits 53 bits for an odd m up to it.
create POW-XMAX
0 , $FFFFFFFFFFFFFFFF , 94906265 , 208063 , 9741 , 1551 , 455 ,
189 , 97 , 59 , 39 , 27 , 21 , 15 , 13 , 11 , 9 , 7 , 7 , 5 , 5 ,
5 , 5 , 4 , 3 , 3 , 3 , 3 , 3 , 3 , 3 , 3 , 3 , 3 ,

: XMAX ( n -- n ) cells POW-XMAX + {: p:^n :} p @ ;

\ ( e m ): |x| = 2^e m with m odd, for x not 0 (extract).
: EXTRACT ( r -- n n )
   IEEE754:F64>BITS {: b:n :}
   b 52 rshift $7FF and {: e:n :}
   b $FFFFFFFFFFFFF and  e 0<> if HIDDEN-BIT + then {: m:n :}
   m trailing-zeros {: t:n :}
   e t +  $433 e 0= bool>n + -  m t rshift ;

\ a b modulo 2^64, and whether a b is 2^64 or more.
: MUL-OVERFLOW ( n n -- n bool ) WIDE-MUL 0<> ;

\ k m^t, or false once a product reaches 2^64.
: INT-POWER ( n n n -- n bool ) {: m:n t:n k:n :}
   t 0= if k true exit then
   k  t 1 and 0<> if
      m MUL-OVERFLOW if false exit then
   then {: k2:n :}
   t 1 rshift {: t2:n :}
   m  t2 0<> if
      m MUL-OVERFLOW if false exit then
   then  t2 k2 RECURSE ;

\ x^y for x = 2^e, signed by s, when e y is an integer; roundeven leaves
\ an infinite e y as it is, so it counts as one.
: EXACT-TWO ( n r r -- r bool ) {: e:n y:r s:r :}
   e s>f y f* {: g:r :}
   g INTEGRAL?  g FINITE? 0=  or 0= if 0.0 false exit then
   g -1075.0 f<= if -1074 POW2 s f* 0.5 f* true exit then
   g 1024.0 f>= if 1023 POW2 1023 POW2 f+ s f* true exit then
   s g f>s LDEXP-STEPS true ;

\ Whether z is within 2^-116 z of k 2^g; z - k 2^g is exact by Sterbenz.
: NEAR-K? ( dint n n -- bool ) {: z:dint k:n g:n :}
   k leading-zeros {: c:n :}
   k c lshift  0  g 63 + c -  1 z DINT-SGN -  DINT-MAKE {: d:dint :}
   z d DINT-ADD 116 DINT-SCALE  z DINT-CMP-ABS 0< ;

\ e halved and m square-rooted -f times, or false once e is odd or m not a
\ square.
: TAKE-ROOTS ( n n n -- n n bool ) {: e:n m:n f:n :}
   f 0= if e m true exit then
   e 1 and 0<> if e m false exit then
   m s>f fsqrt FROUND {: s:n :}
   s s * m <> if e m false exit then
   e 2 /  s  f 1+ RECURSE ;

\ Whether x^y is a double, x = 2^e m and y = n 2^f above 0 with f < 0:
\ x^y = (m' 2^e')^n for m' and e' the roots.
: ROOT-EXACT? ( n n n n -- bool ) {: e:n m:n f:n n:n :}
   e m f TAKE-ROOTS 0= if 2drop false exit then {: er:n mr:n :}
   mr 1 > if
      33 n < if false exit then
      n XMAX mr U< if false exit then
   then
   mr  n 1 ?do mr * loop {: my:n :}
   er n * {: en:n :}
   en -1074 >=  en 64 my leading-zeros - +  1024 <=  and ;

\ Case (b), y = n 2^f with f < 0: z rounded to 54 bits is k 2^g, and x^y
\ is that when k is an odd number times 2^(e y - g).
: EXACT-ROOT ( dint n n n n r -- r bool )
   {: z:dint e:n m:n n:n f:n s:r :}
   e  1 f negate lshift 1-  and 0<> if 0.0 false exit then
   e  1 f negate lshift /  n * {: ey:n :}
   z DINT-EX 53 - {: g:n :}
   z DINT-HI {: h:n :}
   h 10 rshift  h 9 rshift 1 and + {: k:n :}
   e m f n ROOT-EXACT? 0= if z k g NEAR-K? 0= if 0.0 false exit then then
   g ey > if 0.0 false exit then
   ey g - {: d:n :}
   k  -2 d lshift invert and  1 d lshift <> if 0.0 false exit then
   k d rshift s>f s f*  ey LDEXP-STEPS  true ;

\ Case (a), y = n 2^f an integer up to 34: x^y = m^y 2^(e y) when m^y is
\ below 2^54.
: EXACT-INTEGER ( n n n n r -- r bool ) {: e:n m:n n:n f:n s:r :}
   n f lshift {: t:n :}
   m t 1 INT-POWER 0= if drop 0.0 false exit then {: k:n :}
   k 54 rshift 0<> if 0.0 false exit then
   k s>f s f*  e t * LDEXP-STEPS  true ;

\ x^y signed by z's sign when it is a double or the midpoint of two
\ (exact_pow), for x > 0 and z within 2^-117 of x^y.
: EXACT-POW ( r r dint -- r bool )
   {: x:r y:r z:dint :}
   z DINT-SGN 0<> if -1.0 else 1.0 then {: s:r :}
   x EXTRACT {: e:n m:n :}
   m 1 = if e y s EXACT-TWO exit then
   y f0<  34.0 y f<  or if 0.0 false exit then
   y EXTRACT {: f:n n:n :}
   34 n <  f -5 <  or if 0.0 false exit then
   f 0< if z e m n f s EXACT-ROOT exit then
   e m n f s EXACT-INTEGER ;

\ CORE-MATH's cr_pow, its third phase (src/binary64/pow/pow.c, pow.h, qint.h).
\
\ qint.h: Copyright (c) 2022, 2023 CERN and Inria.
\ Authors: Tom Hubrecht and Paul Zimmermann.
\ It carries pow.c's permission notice above.

\ (-1)^sgn (hh + hl 2^-64 + lh 2^-128 + ll 2^-192) 2^(ex - 63), hh's top
\ bit set unless every limb is 0.
STRUCTURE qint FIELD hh n FIELD hl n FIELD lh n FIELD ll n
   FIELD ex n FIELD sgn n ;STRUCTURE

\ -log of POW-INVERSE-2-1's row, to 2^-258.
create POW-LOG-INV-3-1
$B1641795CE3CA97B , $7AF915300E517391 , $362AEE92BFA25A80 , $1646679EA2568305 , -2 , 1 ,
$ABB3B8BA2AD362A4 , $D5B6506CC17A01F1 , $706866327EF7C050 , $628F2D55F109EAC9 , -2 , 1 ,
$A5F2FCABBBC506DA , $64CA4FB7EC323D72 , $A68B0CE7A5E0A7EA , $D6CAD0F0B6C847EF , -2 , 1 ,
$A0218434353F1DE8 , $6093EFA632530AC8 , $304FB3B2345B41A9 , $E440D92B32EAC488 , -2 , 1 ,
$9BB93315FEC2D792 , $A7589FBA0865790D , $82B75E91FCDFA14E , $98D12C3138E33333 , -2 , 1 ,
$95C981D5C4E924ED , $29404F5AA577D6B1 , $BA0EA3F2AE1E1D07 , $758E4AB7F718EA9F , -2 , 1 ,
$914A0FDE7BCB2D12 , $1429ED3AEA197A5D , $355A6F4F0EC5CE8F , $C4ECA5FFF76CBF20 , -2 , 1 ,
$8B3AE55D5D30701C , $E63EAB883717047E , $0CFA09487833EA69 , $8791B8732B281E2F , -2 , 1 ,
$86A35ABCD5BA5903 , $EC81C3CBD925CCCF , $6A2F869F2C41EA0A , $261913D1BBC49FAF , -2 , 1 ,
$8073622D6A80E634 , $6A97009015316070 , $9F1D0D49F7CF8122 , $C0BAF08F2DD617CF , -2 , 1 ,
$F7856E5EE2C9B290 , $C6F2A1B84190A7D6 , $94261A0E91F0E8F2 , $960D286867D7DA8D , -3 , 1 ,
$EE0DE5055F63EB06 , $98A33316DF83BA56 , $A28F0225CEA42F20 , $C8C87785C07B059D , -3 , 1 ,
$E47FBE3CD4D10D61 , $2EC0F797FDCD1257 , $1D97A9D046B706C5 , $C3C4CFD592FF1D1B , -3 , 1 ,
$DADA8CF47DAD2374 , $4FFB833C3409EE78 , $3713DF786BE7D79F , $DFDCCBDB9CC5E4FC , -3 , 1 ,
$D11DE0FF15AB18C9 , $B88D83D4CC613F1F , $8DB36C5996F30E02 , $67CAAAC70B1E203F , -3 , 1 ,
$C74946F4436A0552 , $C4F5CB531201C0D0 , $E377C62941756DDA , $BF31FF26E7952AA7 , -3 , 1 ,
$BD5C481086C848DF , $1B596B503040323F , $F0A4A6C408595ABB , $18B2E81DE5A7413D , -3 , 1 ,
$B3566A13956A86F6 , $FF1B1E1574D9FD53 , $D790E4993973CB21 , $0B570C1978023C83 , -3 , 1 ,
$A9372F1D0DA1BD17 , $200EB71E58CD36DE , $631DAA222AA1CC5E , $C53DF36A99BD161E , -3 , 1 ,
$9EFE158766314E54 , $C571827EFE892FC4 , $05FB87AB4717A500 , $73890974D65B5CFD , -3 , 1 ,
$981EB8C723FE97F4 , $A31C134FB702D431 , $A1267633D7A950A6 , $F1D435478BE2E98D , -3 , 1 ,
$8DB956A97B3D0148 , $3023472CD739F9DE , $3F642654CBB04A9B , $501B839196278B37 , -3 , 1 ,
$8338A89652CB7150 , $C647EB86498C2CE1 , $6FDAAACD24ED99FC , $73619B3AC0A2580E , -3 , 1 ,
$F85186008B15330B , $E64B8B775997898D , $3474D3375B525967 , $1851F0A96F698496 , -4 , 1 ,
$E2F2A47ADE3A18AE , $B0BF7C0B0D8BB4EC , $B357C6E1BB965608 , $B1F3FB65DE3326AC , -4 , 1 ,
$D49369D256AB1B28 , $5E9154E1D5263CD4 , $FB3F11769CC680EF , $5588FD21488D3117 , -4 , 1 ,
$BED3B36BD8966422 , $240644D7D9ED08AE , $8BD331E0F0163A57 , $AD0C8B665D0BA662 , -4 , 1 ,
$B032C549BA861D8E , $F74E27BC92CE336A , $476C441F8CBFB247 , $B421B4CCEDDB6DEC , -4 , 1 ,
$A176E5F5323781DD , $D4F935996C92E8CB , $B1ED0CD9E5EB16C4 , $D070037B7A65DBB6 , -4 , 1 ,
$8B29B7751BD70743 , $12E0B9EE992F236D , $21482D3342D35569 , $BF365C4132567724 , -4 , 1 ,
$F85186008B15330B , $E64B8B775997898D , $3474D3375B525967 , $1851F0A96F698496 , -5 , 1 ,
$DA16EB88CB8DF614 , $68A63ECFB66E94AB , $CE26340FC53DC9E7 , $7778BEA9E4485112 , -5 , 1 ,
$AC52DD7E4726A463 , $547A963A91BB3012 , $6146C24C8704D774 , $9181C8E24FDD9BF3 , -5 , 1 ,
$8D86CC491ECBFE16 , $51776453B7E8254D , $1FE3399D400C4228 , $939AE69B03A586BC , -5 , 1 ,
$DCFE013D7C8CBFDE , $A32DBAC46F30CFFE , $DA998FA29B9BB98B , $121D35AE45B4E2E1 , -6 , 1 ,
$9E75221A352BA779 , $A52B7EA62F2198D0 , $797189A4CEFFB772 , $67B1205AEA8ED5F1 , -6 , 1 ,
$BEE23AFC0853B6E9 , $289782C20DF350A1 , $4943001D3F0647D1 , $907DB46B91A9BE11 , -7 , 1 ,
$0000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 255 , 1 ,
$0000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 255 , 1 ,
$C122451C45155104 , $B16137F09A002B3C , $114425F06F494D45 , $E2FA6C6FBCA3A43A , -7 , 0 ,
$A195492CC06604E6 , $4A18DFF7CDB4AE5C , $1B120E15CA3DCEB7 , $62148CC46C40DB43 , -6 , 0 ,
$E31E9760A5578C63 , $F9EB2F284F31C35C , $739276A47BC0067F , $13D3BE097B445A02 , -6 , 0 ,
$8A4F1F2002D46756 , $5BE970314148C644 , $D7177B23DAFC1E78 , $62496477DE5B9B70 , -5 , 0 ,
$AB8AE2601E777722 , $03B89D7F254F8D4D , $7FEA49ADED4406BD , $BD68CBC383B2B959 , -5 , 0 ,
$CD0C3DAB9EF3DD1B , $13B26F298AA357C8 , $307B8EE396D79EF6 , $801DDC72263552E3 , -5 , 0 ,
$E65B9E6EED965C36 , $E09F5FE2058D6005 , $B58F9A65C1043B41 , $E2FACA238C300FA9 , -5 , 0 ,
$842CC5ACF1D03445 , $1FECDFA819B96097 , $E362C7F8DD18E5CB , $2C885EBB0A67BC24 , -4 , 0 ,
$9103DAE3C2A4EC67 , $E0863DF62AB56719 , $E0C7D4D12DB021B8 , $55776E4DA79F922A , -4 , 0 ,
$A242F01EDEFD6A37 , $469355B78DC796E2 , $B3C575A2031956EC , $395FD54D8695B022 , -4 , 0 ,
$AF4AD26CBC8E5BE7 , $0E8B8B88A14FF0CD , $9AD6B7F2DEAA8AE6 , $47E37E4AFFAFD5A1 , -4 , 0 ,
$C0CBF17A071F80DC , $F96FFDF76A147CCC , $3700761CA4FB5278 , $F6961709ACABF991 , -4 , 0 ,
$CE06196A692A41FB , $0BE3CCC15326765F , $733187C6D6F39BB8 , $E3F54EDC6E2E0350 , -4 , 0 ,
$DB56446D6AD8DEFF , $A8112E35A60E6374 , $DD62571DDA9CE602 , $E44B58C81D361F18 , -4 , 0 ,
$E8BCBC410C9B219D , $AF7DF76AD29E5B5F , $E6A09F8913389334 , $7DE7A2535752B786 , -4 , 0 ,
$F639CC185088FE5D , $4066E87F2C0F733F , $8296A39B87519924 , $5A18333A98B0ADBC , -4 , 0 ,
$842CC5ACF1D03445 , $1FECDFA819B96097 , $E362C7F8DD18E5CB , $2C885EBB0A67BC24 , -3 , 0 ,
$8B064012593D85A5 , $52013C7A80AD089B , $42ADA32F6B02AF2D , $88CFAB3B8FFC09BC , -3 , 0 ,
$91EB89524E100D23 , $8FD3DF5C52D67E7B , $2024F18EBC9B8AF6 , $81F936979EEFAE26 , -3 , 0 ,
$98DCCA69D27C263B , $8E94203F336FC8C4 , $CFE4E777E9932F10 , $09ED7BA1820B6FF5 , -3 , 0 ,
$9FDA2D2CC9465C4F , $032B9565F5355181 , $DC751798A72B3DC9 , $56ECA518E7D2FE44 , -3 , 0 ,
$A6E3DC4BDE0E3CDB , $0570FF874170D2A8 , $C7BE23C834886156 , $BD706A5A2627F5AA , -3 , 0 ,
$AB9BE6480C66EA9E , $9AE21FD871B8D27C , $7851F4E516E5C9BF , $C1C5A79F56E96B76 , -3 , 0 ,
$B2BA75F46099CF8B , $2C3C2E77904AFA78 , $077FA400E7E689A3 , $30A5F043D61BAD59 , -3 , 0 ,
$B9E5C83A7E8A655B , $CBFFE9661FE72421 , $2096B17331FAC5DC , $7775B110DB2591BD , -3 , 0 ,
$C11E0B2A8D1E0DDB , $9A631E830FD30903 , $D59EDB68F6B3F63B , $9EDE162ED215BB6B , -3 , 0 ,
$C8636DCFE5E6CA0A , $88E72835B3292D4F , $D07FB98B088395EE , $10B2726DB3C15971 , -3 , 0 ,
$CD43BC6F5D51C3E8 , $FBFB0E3F0FD23074 , $435C6598BE364FAB , $938D2827CE902E72 , -3 , 0 ,
$D49F69E456CF1B79 , $5F53BD2E406E66E7 , $7188AF8F4F45B9EE , $7EC0D7BFB6B65F0D , -3 , 0 ,
$DC08B985C11E9068 , $3B9CD767C3B1AC52 , $81FDD139EE15996C , $DF9DA9AE69110ECB , -3 , 0 ,
$E1014558BFCDA3E2 , $35470A74BE1230EC , $7EA4F73313D9CEF6 , $7A6DD1127F07BF9A , -3 , 0 ,
$E881BF932AF3DAC0 , $C524848E3443E03F , $C22BD8FEDE6EE351 , $93F48308BC589A07 , -3 , 0 ,
$ED89ED86A44A01AA , $11D49F96CB88317A , $B09CAC07EAB378A8 , $E6342851611CC8BE , -3 , 0 ,
$F52224F82557A459 , $8DCCA8D7F17FA2A9 , $330D7E7FE8C1C62A , $18D25C613E0E9A6D , -3 , 0 ,
$FA3A589A6F9146D8 , $388212895529A6FA , $937D820ED16D615E , $6BF1E0AE92585A10 , -3 , 0 ,
$80F572B1363487B9 , $F5BD0B5B3479D5F4 , $501B8B4A63FD6F67 , $6E9F54A7361289B3 , -2 , 0 ,
$8389C3026AC3139B , $62DDA9D2270FA1F4 , $29AEC44C9EBB0731 , $EE2B9479C54B01FB , -2 , 0 ,
$86216B3B0B17188B , $163CEAE88F720F1D , $9A8FFA0CA490B651 , $815BAEA454EE87CA , -2 , 0 ,
$8A0B3F79B3BC180F , $049B55EA7D3730D7 , $1F95D048AE9871B6 , $B7EB0007A2DFE5C0 , -2 , 0 ,
$8CAB69DCDE17D2F7 , $3AD1AA142B94F169 , $82D7E38D0CE7657C , $800BBE6769B633E0 , -2 , 0 ,
$8F4F0B3C44CFA2A2 , $586E9343C9CFDBAC , $1FEE2E686760D584 , $C0243088B56A6C0F , -2 , 0 ,
$934B1089A6DC93C1 , $DF5BB3B60554E151 , $87A486E65AA1BCD5 , $AD047F998C197D96 , -2 , 0 ,
$95F783E6E49A9CFA , $4A5004F3EF063312 , $CAC9F0589AFF46A5 , $3B2136F4975A446E , -2 , 0 ,
$98A78F0E9AE71D85 , $2CDEC34784707839 , $4861CAB8C5EE1C94 , $B0DDC91E9B86138F , -2 , 0 ,
$9B5B3BB5F088B766 , $D878BBE3D392BE25 , $024F04843D0F8F41 , $D27746BFED0ADCFE , -2 , 0 ,
$9E1293B9998C1DAA , $5B035EAE273A855E , $F58182E4DB06261C , $73DB477D896B83F5 , -2 , 0 ,
$A22C8F029CFA45A9 , $DB5B709E0B69E773 , $5E171935B5381C36 , $930E7DEC83978F45 , -2 , 0 ,
$A4ED3F9DE620F666 , $9B5E973353638C10 , $D81763D28DB5C039 , $AEF301C1C91F3649 , -2 , 0 ,
$A7B1BF5DD4C07D4E , $699DB68DB75E9A7E , $8E98852150EA76B5 , $2D4A158846053FD7 , -2 , 0 ,
$AA7A18DBDF0D44AA , $604884A8DD76D08A , $6C40E044972EEEB2 , $8D4E70541A83BEC5 , -2 , 0 ,
$AD4656DDF6FD070C , $9EA10260FE452BA2 , $59B0B64ABAC9CB07 , $30A999BF35A66756 , -2 , 0 ,
$B0168457848F5F48 , $BB6F9FB246068D52 , $3E567A3312C2443D , $E963D8DDFD9F7F8B , -2 , 0 ,
$B2EAAC6A67005513 , $F4B716F6FEC8156B , $2C74B8F4ED61D394 , $1166335BB2B54FE0 , -2 , 0 ,

\ -log of POW-INVERSE-2-2's row, to 2^-263.
create POW-LOG-INV-3-2
$FF015358833C47E1 , $BB481C8EE1416959 , $ED961F7CD039D43B , $3813C435ABC461E9 , -8 , 1 ,
$FB0933B732572A6D , $214CCA3DD1D4796A , $0063275973180916 , $CE33D61E9D12B379 , -8 , 1 ,
$F710F492711D9D26 , $0FBC7B38B17B2019 , $53EB4B80E74F4D9F , $0EC0F1ECE69A0881 , -8 , 1 ,
$F31895E84B1A6BE6 , $B76782B9E88C84CB , $3765E2CB07BC7842 , $1B2970050550B17B , -8 , 1 ,
$EF2017B6CBA9CF9A , $2DC85881664025B4 , $CE96EFDD54FDCC41 , $C953AA9864A2C806 , -8 , 1 ,
$EB2779FBFDF96874 , $CE4AB4E678D0ED03 , $7C9ECDFD8F89DB96 , $A637F86E778C350C , -8 , 1 ,
$E72EBCB5ED08382B , $B60585F4C4BB6062 , $1CAEC15031F4DC54 , $197D0A42FDCCBAC4 , -8 , 1 ,
$E335DFE2A3A69C2B , $59BCFFE9D5650564 , $50C342F5FCE295A8 , $AC842DC0DEFCDA11 , -8 , 1 ,
$DF3CE3802C7647CD , $3602021FA93B1E18 , $4F178F6A8FBB9CA5 , $4F07C79076670299 , -8 , 1 ,
$DB43C78C91EA3E8C , $9944002534D09B3D , $2354C6DE776E85AB , $7BFB018BB7288D07 , -8 , 1 ,
$D74A8C05DE46CE3A , $87AA95782311A277 , $2BA2456733804A75 , $33512CA3A3F6FE2B , -8 , 1 ,
$D35130EA1BA18930 , $B88BE10313A1303C , $C17153C5AB3B0225 , $E1F11FF3205D196E , -8 , 1 ,
$CF57B63753E14083 , $AD54BC31433DDDBA , $3D675807B776C8C3 , $50075AC879E03385 , -8 , 1 ,
$CB5E1BEB90BDFE33 , $E1B7D813E3F825E0 , $D24FAF76303783F0 , $55FF6C2398186FBE , -8 , 1 ,
$C7646204DBC0FF5E , $14F8C1BE7370F218 , $B165FD239443B62C , $237E837CC1F0BDFB , -8 , 1 ,
$C36A88813E44AE6A , $AC27C5A6139CD30C , $3E814A96BC97E05E , $A2417A23566B2CD7 , -8 , 1 ,
$BF708F5EC1749D3C , $2D23A0744E00F594 , $0068F9C68B2E5248 , $1D701478D6F6C2B6 , -8 , 1 ,
$BB76769B6E4D7F5C , $D235E25FB9644C30 , $869C4DD8468B27DE , $605B72CC1D8025BC , -8 , 1 ,
$B77C3E354D9D242B , $361EE0BCB5DB0449 , $0567CAB7F031B369 , $D9BEC487EE14AFEB , -8 , 1 ,
$B381E62A68027106 , $18660815DA3D7962 , $D14621E31D9F0DE1 , $8FBB93F3B4E5B10E , -8 , 1 ,
$AF876E78C5ED5B77 , $39C357B6BFDF81B4 , $F2591DF10CEA40D0 , $730872806A501E6E , -8 , 1 ,
$AB8CD71E6F9EE35D , $5076C62C951204F5 , $B058F99C8186DAA4 , $AE0D7DCBC2A675AB , -8 , 1 ,
$A79220196D290D15 , $146244D643F7FA2A , $90FEE0B93D40DB31 , $E67BCE480F351D7B , -8 , 1 ,
$A3974967C66EDBA1 , $62BB0F3208D9A1BA , $CDD5AAB43DFDB463 , $9338EF1DAC85E113 , -8 , 1 ,
$9F9C530783244AD2 , $7926E92808BD580C , $9A874314DF180C72 , $2272C79ABFDB422C , -8 , 1 ,
$9BA13CF6AACE496C , $4819E620D5FCC067 , $9066B677760637D4 , $308F6E39FFA6CA4C , -8 , 1 ,
$97A6073344C2B34B , $DC494943D427214E , $423F0610339ED04B , $185C41879A1A0E44 , -8 , 1 ,
$93AAB1BB58284B8B , $DF0805C4161E404B , $B467A7C6839CC262 , $831C3F31EB48D551 , -8 , 1 ,
$8FAF3C8CEBF6B6A8 , $2D615CAAA0514C3B , $F729C68CD270F129 , $AAB9342F19CBA76C , -8 , 1 ,
$8BB3A7A606F674A0 , $85C60C12ECA0AEDB , $A3FB0E5C1D39E0E8 , $1DCA7781B6E7202F , -8 , 1 ,
$87B7F304AFC0DB1A , $4C207A522524F8DE , $3D54277AC7F378A6 , $A5D1BBCA5392D277 , -8 , 1 ,
$83BC1EA6ECC00F81 , $64243E02C6215A4E , $B38C33565546E35C , $19646B6A5FD02489 , -8 , 1 ,
$FF805515885E0250 , $435AB4DA6A5BB48C , $CD29DD6D72582491 , $BA6E335A1A33227F , -9 , 1 ,
$F7882D5C7832C6CC , $9E06FC84B6EA5E24 , $699801DAB452E328 , $96DC3D1E75BA8032 , -9 , 1 ,
$EF8FC61EB4B74F6E , $91AB122EE427CFB4 , $8862E24CCD48F678 , $95FA76270A5D0366 , -9 , 1 ,
$E7971F584945EFAE , $5F832513E3211642 , $A65998DDE4DD76E0 , $00BBB102DC658C60 , -9 , 1 ,
$DF9E390540DA5FBE , $5E7B48CFEEB85AA7 , $BCACA74CB74DF3D2 , $55BFB0C4FDD76008 , -9 , 1 ,
$D7A51321A611B0C1 , $B36A9F58EB4CCD07 , $8770A2E82B32CF54 , $C9FDCA283FB5D971 , -9 , 1 ,
$CFABADA9832A4101 , $3360751E43C7AF35 , $5D10DB5217EC2AB8 , $C60248447782DCE7 , -9 , 1 ,
$C7B20898E203B01E , $6FAB78ACA91193CB , $5E4D97BA155A9DE6 , $CDD79F978D1AFD7B , -9 , 1 ,
$BFB823EBCC1ED344 , $EB432409CFFDAD8D , $568DC2013B32CED6 , $72B53615BE59209E , -9 , 1 ,
$B7BDFF9E4A9DA959 , $793B5ACF3A336461 , $9CFFDDADA1C113A2 , $B54D414E644993A8 , -9 , 1 ,
$AFC39BAC66434F27 , $C3EA2CD93F316B33 , $BFCAABCF0318EF95 , $85A480F694E7B857 , -9 , 1 ,
$A7C8F8122773F38D , $FC679A28E9D9F212 , $487785D971AEC0AF , $61CBDAE5B7255821 , -9 , 1 ,
$9FCE14CB9634CBA6 , $B20F215BD3B58C60 , $D8BA6EEDF272EEB0 , $574DFCF4F87B33E8 , -9 , 1 ,
$97D2F1D4BA2C06F0 , $D1AACEDCEFE9D376 , $B21C7FE4CDBC5967 , $D35C35C4241C3714 , -9 , 1 ,
$8FD78F299AA0C375 , $CBEF6FAC33691E95 , $466FAB846A1E3E70 , $EF6EF4000FFC2F4B , -9 , 1 ,
$87DBECC63E7B01ED , $E2F1775134C8DA75 , $134F09715EE9C6CF , $48BE7593379645AA , -9 , 1 ,
$FFC0154D588733C5 , $3C742A7C76356395 , $B1D845D134023D8E , $66AD982559CDD0CE , -10 , 1 ,
$EFC7D18DD4485B9E , $CA47C52B7D7FFCE2 , $13C8EA71E3D8FE30 , $8EDD8E108EA7F135 , -10 , 1 ,
$DFCF0E45FBCE3E80 , $7E4CFBD830393B87 , $83304A61505642D8 , $CEECCCCF5069EBF8 , -10 , 1 ,
$CFD5CB6DD9EF05DD , $7370AE83F9E72748 , $140F4A016E0C0D28 , $5AEA5EFC41FA18FD , -10 , 1 ,
$BFDC08FD78C229B9 , $E6DBB624F9739781 , $BBD85B81581C98F8 , $E1340DE77CD6A600 , -10 , 1 ,
$AFE1C6ECE1A058DD , $97FA2FD0C9DC723D , $998985EF1E4636E0 , $306C5597C846F0B9 , -10 , 1 ,
$9FE705341D236102 , $7199CD06AE5D39B3 , $067DA60B1A110FF9 , $14C940C27F248CED , -10 , 1 ,
$8FEBC3CB332616FF , $7B6D1248C3E1FD3F , $D8CEB8A313143C9C , $E1449E20D24508B2 , -10 , 1 ,
$FFE0055455887DE0 , $26828C92649A3A38 , $C3585D8BBD3AC1B8 , $D315929BADC83115 , -11 , 1 ,
$DFE7839214B4E8AE , $DA6959F7F0E01BF0 , $3FF9151061EC91AA , $8F307C96FFA40BBA , -11 , 1 ,
$BFEE023FAF0C2480 , $B47505BFA5A03B06 , $2B8FF7C8377C9037 , $6CD9392C0D17528B , -11 , 1 ,
$9FF3814D2E4A36B2 , $A8740B91C95DF537 , $5526081FE3D93A56 , $3F68C3CD00E45F8B , -11 , 1 ,
$FFF0015535588833 , $3C56C598C659C2A2 , $F5C74F2F07E4F272 , $C451B2E04EBD63EE , -12 , 1 ,
$BFF7008FF5E0C257 , $379EBA7E6465FF63 , $3535A7E74BBB0089 , $0937A324B4307D36 , -12 , 1 ,
$FFF8005551558885 , $DE026E271EE0549C , $8CD0B8002D083C9B , $2E9198222F25F83C , -13 , 1 ,
$0000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 255 , 1 ,
$0000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 255 , 1 ,
$C004802401440C26 , $DFEB485085F6F453 , $B62F8FE41E621F91 , $274178D2188F9EA7 , -13 , 0 ,
$A00640535A37A37A , $6BC1E20EAC8448B4 , $0DF9F60EC72F7062 , $6F190DE53DECA5E8 , -12 , 0 ,
$E00C40E4BD6E4EFD , $C72446CC1BF728BD , $5E7D3BE7E456C8A7 , $180E4B0FC869DA77 , -12 , 0 ,
$900A20F319A3E273 , $569B26AAA485EA5B , $F5E4D6D9243BCA81 , $2714208BA14D04C8 , -11 , 0 ,
$B00F21BBE3E388EE , $5F69768284463B9B , $018BAA187613466F , $5B94041491764CD7 , -11 , 0 ,
$D01522DCC4F87991 , $14D9D76196D8043A , $179E870F7485C2EB , $7931552A9AEC92FB , -11 , 0 ,
$F01C2465C5E61B6F , $661E135F49A47C40 , $42882A135AA4AA82 , $82166812BED98C2D , -11 , 0 ,
$881213337898871E , $9A31BA0CBC030352 , $DC58134F3CE2ED6E , $6C0826BDC4127939 , -10 , 0 ,
$98169478296FAD41 , $7AD1E9C315328F7D , $CC0B6A758F391573 , $A0BDFAD5F77C4A7F , -10 , 0 ,
$A81B9608FC3C50EC , $F105B66EC4703EDE , $76406288C82A0E9C , $C06E5C3EACCC9B65 , -10 , 0 ,
$B82117EDF8832797 , $D6AEF30CD312169A , $24ED9892618F8DA1 , $6091C8F53E42724E , -10 , 0 ,
$C8271A2F2689E388 , $E6E2ACF8F4D4C249 , $830DAD0CBCB297DE , $6F8EEB67AFC8978D , -10 , 0 ,
$D82D9CD48F574C00 , $28BB3CD9F2A65FB4 , $9C8F264A305434A2 , $719267AF576B8DA7 , -10 , 0 ,
$E8349FE63CB35564 , $224A96F5A7471C45 , $D39ED746E5B2BA94 , $DB742C4B8AEAA82E , -10 , 0 ,
$F83C236C39273972 , $D462B63756C87E80 , $157EE3BFFB879EF4 , $9E384CCAD23B6068 , -10 , 0 ,
$842213B747FEC7BB , $3FF51287882500ED , $124D4848D57CF1E2 , $CA3575B044A7E9D6 , -9 , 0 ,
$8C2655FAA6A1323F , $1AB9679B55F78A6A , $84963A91B59A785C , $F77577A5E4380677 , -9 , 0 ,
$942AD8843EE1A9CD , $17E4B7AC6C600CB4 , $6767118F1A71745B , $98A85668EDA9496F , -9 , 0 ,
$9C2F9B581787CF0D , $FD1A09C848E3950D , $E0E66FAD558345DB , $D0914651B6655EB2 , -9 , 0 ,
$A4349E7A37BC21ED , $318B2DDD9D0A33B3 , $9DD7A4359A20F4AE , $176EA6FAED5BF263 , -9 , 0 ,
$AC39E1EEA7080DBC , $9DD91E52C79FD070 , $184596BE172AA3D1 , $08A86B1BB367FEE8 , -9 , 0 ,
$B43F65B96D55F55A , $72DE1D99CE252EFD , $149EC47368E2B10F , $B294CCDF83577DC0 , -9 , 0 ,
$BC4529DE92F13F58 , $D7BD1D62EF25480D , $7B1A44D708E0875B , $83A3462CB58566DA , -9 , 0 ,
$C44B2E6220866227 , $7F921124F1ECB59E , $7696655FBC6715A6 , $B820B79A7E7BE96F , -9 , 0 ,
$CC5173481F22F03F , $271EE1CD6D5CDF9D , $808228274A503B4B , $3EC027918B227262 , -9 , 0 ,
$D457F8949835A44E , $FAD0CC8B5FAEA8CB , $A39DEE1517D770F7 , $87B62EB6A5071AE6 , -9 , 0 ,
$DC5EBE4B958E6D6B , $E57A0ACB9D5CD4DE , $D926113C7CF9CAE4 , $2CC6A626C5980669 , -9 , 0 ,
$E465C471215E7B41 , $C81BB5A8D789F443 , $8C30A4EFA2085A91 , $D8416FA14D8A0531 , -9 , 0 ,
$EC6D0B0946384A46 , $9B1BEB40437575F4 , $86E839AEE0BD3623 , $447C2A52014276C5 , -9 , 0 ,
$F47492180F0FAFEF , $7944509046652D98 , $B65FA4F60ACA7F76 , $4229769700E69546 , -9 , 0 ,
$FC7C59A18739E6E7 , $94E51EBFF53A2F15 , $12A476E601733B9F , $E7EB2F0E037CEEDB , -9 , 0 ,
$824230D4DD36CDA4 , $8BBC7F765B13EBBE , $68772ABD1CE3258C , $E7CF18B488213D56 , -8 , 0 ,
$8646551A5A617B6B , $F61305EF7390939C , $1819673E1D680B66 , $3BB660C119045DCB , -8 , 0 ,
$8A4A99A34159D69F , $3ABC32A78AFD4B7A , $EA68F0383ACD9FF4 , $E7D3305627EBAB51 , -8 , 0 ,
$8E4EFE71988D8426 , $17596A598CB29436 , $3DDDD5D01649B409 , $314D41B7D5759903 , -8 , 0 ,
$92538387669AFA1B , $1C890BEE9A9D743C , $7139A25D67ED976C , $715B9888BE5228E7 , -8 , 0 ,
$965828E6B25185EC , $EAAFBD07B543145C , $B28914B789A13376 , $C286D314221430A0 , -8 , 0 ,
$9A5CEE9182B15280 , $6517BC4112D64B17 , $3E099F46DA82A60F , $5AC8C579EEB8644C , -8 , 0 ,
$9E61D489DEEB6E53 , $DB94A1DFD653D3A5 , $46503739BF42FB2E , $EABEA04E3CE90EED , -8 , 0 ,
$A266DAD1CE61D1A3 , $2ADA01CE7ED3607F , $99D41A958F292523 , $2B08613964628DC6 , -8 , 0 ,
$A66C016B58A7648C , $D3B36C029EA7BB5D , $36F49E73617AD152 , $967313472D10EEEE , -8 , 0 ,
$AA71485885800538 , $094C529F32403828 , $253F332743A0FF31 , $6548B3ED5877119A , -8 , 0 ,
$AE76AF9B5CE08DFB , $B6B6676248BBA138 , $B6C98155115DA0B7 , $6FCF6732C378B707 , -8 , 0 ,
$B27C3735E6EEDB86 , $7BDD0C2A9C7A679A , $5FB1C32C4C750E98 , $B5B84CC7549D184A , -8 , 0 ,
$B47F0724B1906935 , $23DEB274E953A258 , $990D7E42E0F2ED1B , $E6C4E93F7BA138FE , -8 , 0 ,
$B884BF4697559FFA , $DAE7E343FA859415 , $5E4E41C1B5E85E4A , $F82D9009ECAAD498 , -8 , 0 ,
$BC8A97C544FDD5EB , $17759BFF5C717992 , $949294749166F218 , $780BEA6B173A668D , -8 , 0 ,
$C09090A2C35AA070 , $52E7E4DDE874DACD , $A952B40DE6B303A6 , $46E9F250087D1466 , -8 , 0 ,
$C496A9E11B6EB30C , $A88971F8277A4D10 , $CC6E1825F856FE70 , $18193291E2B36381 , -8 , 0 ,
$C89CE382566DE587 , $269DE85F0DF92587 , $E65771FD08853E31 , $0A9B4B0681339900 , -8 , 0 ,
$CCA33D887DBD3A1A , $180D255422C3377C , $35564B2DFC6A51CC , $AD4C9D66D29442BA , -8 , 0 ,
$D0A9B7F59AF2E3A2 , $46DA70925EE85C05 , $7B96716BBE5FC916 , $949DF14F9331856D , -8 , 0 ,
$D4B052CBB7D64BCF , $37968CEAFAF7B452 , $866AC7791182F8A4 , $879A1365F37550B8 , -8 , 0 ,
$D8B70E0CDE601954 , $5DFBA4CFDD38A058 , $C04093A8C6018F91 , $343B553466B61759 , -8 , 0 ,
$DCBDE9BB18BA361B , $4AE21ABE75D5A19A , $D62F6D57C561E135 , $49B45337D2F46EB8 , -8 , 0 ,
$E0C4E5D8713FD576 , $D3BD4FD98A1E6FE5 , $625D637FCAA83AA9 , $32BB34856444782C , -8 , 0 ,
$E4CC0266F27D7A57 , $33CF7D5EBFB93AD3 , $6A8D8F7F711AB809 , $E15B1D297F6F796C , -8 , 0 ,
$E8D33F68A730FD7F , $2743C805A4928086 , $8923300474737280 , $D02A66F2F0DE4BEF , -8 , 0 ,
$ECDA9CDF9A4993BA , $005DBEB9795455A5 , $5B168CA67FE36520 , $AF0629427A97E44F , -8 , 0 ,
$F0E21ACDD6E7D412 , $B6ED80852AE6FD62 , $DFBEDFA9CAAD16A4 , $5F822584035372E8 , -8 , 0 ,
$F4E9B935685DBE0B , $F237CFF1ACB306B3 , $08557E05D2318EE0 , $5453667BEC383296 , -8 , 0 ,
$F8F178185A2EBFD9 , $0D81648249CECE4C , $3F4609735B1102E2 , $295AE12732B36DAF , -8 , 0 ,
$FCF95778B80FBC98 , $176CD56887AC7FE8 , $AA02E8447626768D , $553F90BB90928BC4 , -8 , 0 ,
$8080ABAC46F38946 , $662D417CED007A45 , $C0BE1062BD88C8E8 , $E925964E76028722 , -7 , 0 ,

\ 2^(i/64) for i = 0..63, to 2^-256.
create POW-T1-3
$8000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 0 , 0 ,
$8164D1F3BC030773 , $7BE56527BD14DEF4 , $9EB851655E2E5C4D , $D08075AC1F200E4C , 0 , 0 ,
$82CD8698AC2BA1D7 , $3E2A475B46520BFF , $29F1A4AFBEFA5D7C , $2502F15067378A17 , 0 , 0 ,
$843A28C3ACDE4046 , $1AF92ECA13FD1582 , $0D96B414EC4C9D06 , $806BDDAD09D9C4A3 , 0 , 0 ,
$85AAC367CC487B14 , $C5C95B8C2154C1B2 , $148A0459E7585151 , $5D42B362AF1EE859 , 0 , 0 ,
$871F61969E8D1010 , $3A1727C57B52A956 , $259AC58894F4FCB3 , $5229A7352C9B247B , 0 , 0 ,
$88980E8092DA8527 , $5DF8D76C98C67562 , $E623D58B3772BA13 , $8BC3587FB118C94D , 0 , 0 ,
$8A14D575496EFD9A , $080CA1D92C3680C2 , $259C4DF53D76E910 , $E9C32D22E935007D , 0 , 0 ,
$8B95C1E3EA8BD6E6 , $FBE4628758A53C90 , $1AA84FFBEBAC349F , $91E135EE84A3F734 , 0 , 0 ,
$8D1ADF5B7E5BA9E5 , $B4C7B4968E41AD36 , $183926AE7D718DC2 , $724A166325437476 , 0 , 0 ,
$8EA4398B45CD53C0 , $2DC0144C8783D4C5 , $A11037230B367828 , $EB90CE3700BF59B6 , 0 , 0 ,
$9031DC431466B1DC , $775814A8494E87E2 , $43E90E15C2002132 , $6F398DFE3F7903F1 , 0 , 0 ,
$91C3D373AB11C336 , $0FD6D8E0AE5AC9D8 , $1942B34816FB4F26 , $F1203CAF65BFB9B9 , 0 , 0 ,
$935A2B2F13E6E92B , $D339940E9D924EE7 , $2748C36EEAFFA273 , $583EAB6852A22BB1 , 0 , 0 ,
$94F4EFA8FEF70961 , $2E8AFAD12551DE54 , $4856046901FF6C05 , $035FB634C2E63A0F , 0 , 0 ,
$96942D3720185A00 , $48EA9B683A9C22C4 , $E0E68D9F200C5358 , $9A22B1526BB6A2E4 , 0 , 0 ,
$9837F0518DB8A96F , $46AD23182E42F6F6 , $5E139A1B14FA8178 , $D78B65CBEFA7BB70 , 0 , 0 ,
$99E0459320B7FA64 , $E43086CB34B5FCAE , $8AC981CA9CECA6B3 , $1560E51A5DF911DC , 0 , 0 ,
$9B8D39B9D54E5538 , $A2A817A2A3CC3F1F , $0928B5FCE34CDF21 , $9769D9B0A908A786 , 0 , 0 ,
$9D3ED9A72CFFB750 , $DE494CF050E99B0B , $1FF17C29677589A0 , $33A6FE2D4FD53E8A , 0 , 0 ,
$9EF5326091A111AD , $A0911F09EBB9FDD1 , $65C15C122133E2A2 , $21F977FE7C7FA118 , 0 , 0 ,
$A0B0510FB9714FC2 , $192DC79EDB0FD9A9 , $782A0735D02B1A20 , $9F33F7BC78DC629F , 0 , 0 ,
$A27043030C496818 , $9B7A04EF80CFDEA7 , $9DA4384DBC2C8EAE , $5A7A799221808DE9 , 0 , 0 ,
$A43515AE09E6809E , $0D1DB4831781E1EE , $BAE743ABFBC07376 , $4C72418596CC5BD0 , 0 , 0 ,
$A5FED6A9B15138EA , $1CBD7F621710701B , $1DD170ACE2BCFC17 , $2589C98A8290D3F0 , 0 , 0 ,
$A7CD93B4E9653569 , $9EC5B4D5039F72AF , $01424BD194D3999E , $DD30939A1D1E929C , 0 , 0 ,
$A9A15AB4EA7C0EF8 , $541E24EC3531FA73 , $3951F214C02D824A , $325C9E2203504517 , 0 , 0 ,
$AB7A39B5A93ED337 , $658023B2759E0079 , $7AD59EC00EBE6393 , $967357D6B36DF9F8 , 0 , 0 ,
$AD583EEA42A14AC6 , $4980A8C8F59A2EC4 , $6BE409407034FDED , $B165F141833A67DA , 0 , 0 ,
$AF3B78AD690A4374 , $DF26101CCBB35032 , $A4502C14F429DED9 , $5A8C73BEAA946990 , 0 , 0 ,
$B123F581D2AC258F , $87D037E96D215D8E , $757CFB9913ADC577 , $97CED890D5B0B0C0 , 0 , 0 ,
$B311C412A9112489 , $3ECF14DC798A519B , $FA6E051D6F8BC3FF , $BA1E54CF684354DF , 0 , 0 ,
$B504F333F9DE6484 , $597D89B3754ABE9F , $1D6F60BA893BA84C , $ED17AC8583339915 , 0 , 0 ,
$B6FD91E328D17791 , $07165F0DDD541A59 , $F88ABBE777DF360E , $20850E774A86CD8F , 0 , 0 ,
$B8FBAF4762FB9EE9 , $1B879778566B65A1 , $A5AB16CF451056ED , $322D7893ED4DA9A8 , 0 , 0 ,
$BAFF5AB2133E45FB , $74D519D24593838C , $02F30D0BDCAA516D , $6C373A75C2828202 , 0 , 0 ,
$BD08A39F580C36BE , $A8811FB66D0FAF7A , $15B34BBCB0298F41 , $0D9A4BE023ECE032 , 0 , 0 ,
$BF1799B67A731082 , $E815D0ABCBF0B850 , $A13FC7E6FAF9C830 , $83EA957596BE426D , 0 , 0 ,
$C12C4CCA66709456 , $7C457D59A50087B5 , $6B2E5DD607A9969C , $DEFEFEE72AE7A33D , 0 , 0 ,
$C346CCDA24976407 , $20EC856128B83A42 , $6B9F89B7DABBCB2B , $5B718D616C4FEF19 , 0 , 0 ,
$C5672A115506DADD , $3E2AD0C964DD9F37 , $6B0F939998251A36 , $C7686006E4E6C093 , 0 , 0 ,
$C78D74C8ABB9B15C , $C13A2E3976C0277E , $4DA570A2C574A304 , $CEA65224BC9900D0 , 0 , 0 ,
$C9B9BD866E2F27A2 , $80E1F92A0511697E , $257AC0DB1F419377 , $F4DD023FF93C7FFB , 0 , 0 ,
$CBEC14FEF2727C5C , $F4907C8F45EBF6DC , $EB8A25B7B40C0426 , $639AA6F940962626 , 0 , 0 ,
$CE248C151F8480E3 , $E235838F95F2C6ED , $6F28610B8C36485A , $2BBD398AF35C079F , 0 , 0 ,
$D06333DAEF2B2594 , $D6D45C6559A4D502 , $11546D3EA28976D6 , $2A33269AB05C3E5D , 0 , 0 ,
$D2A81D91F12AE45A , $12248E57C3DE4028 , $52029C0B81F7BE57 , $FA7663033F05357B , 0 , 0 ,
$D4F35AABCFEDFA1F , $5921DEFFA6262C5A , $B8E7A32E5783DA5C , $FA628009459A2417 , 0 , 0 ,
$D744FCCAD69D6AF4 , $39A68BB9902D3FDE , $1D733AF522058B16 , $B5C13ADA0E77829A , 0 , 0 ,
$D99D15C278AFD7B5 , $FE873DECA3E12BAB , $C0EDDA4D891BE43D , $B70CFBB1BDF6EB5D , 0 , 0 ,
$DBFBB797DAF23755 , $3D840D5A9E29AA64 , $481E1AB725B12D56 , $613B0D1DBFA0D717 , 0 , 0 ,
$DE60F4825E0E9123 , $DD07A2D9E8466859 , $01438495EACDF256 , $CC2490C8643EF6B4 , 0 , 0 ,
$E0CCDEEC2A94E111 , $065895048DD333CA , $224B251B33092002 , $1CB99D3F1FF298A2 , 0 , 0 ,
$E33F8972BE8A5A51 , $09BFE90795980EEC , $F358A8D368FCEAEA , $FA8FCBB2E85B853F , 0 , 0 ,
$E5B906E77C8348A8 , $1E5E8F4A4EDBB0EC , $AACD6065B6E9F6AC , $CEFCD5B62A14B818 , 0 , 0 ,
$E8396A503C4BDC68 , $791790D0AC70C7DD , $FE312F84FA665204 , $3A1C6473409C261D , 0 , 0 ,
$EAC0C6E7DD24392E , $D02D75B3706E54FA , $C4FAACE043B7F91C , $17D8D1E8CA31880B , 0 , 0 ,
$ED4F301ED9942B84 , $600D2DB6A64BFB12 , $3787630A764AE4C9 , $C8E7C95B06416E6D , 0 , 0 ,
$EFE4B99BDCDAF5CB , $46561CF6948DB912 , $D4A277EADDAA925C , $9392870834F21A53 , 0 , 0 ,
$F281773C59FFB139 , $E8980A9CC8F47A4B , $2CF0B49DF0BD70E9 , $7C43B0EA5D43228D , 0 , 0 ,
$F5257D152486CC2C , $7B9D0C7AED980FC3 , $6F510308677709F5 , $BDD80329364AA2A0 , 0 , 0 ,
$F7D0DF730AD13BB8 , $FE90D496D60FB6EA , $E914FFB4723793F1 , $EF6797B5A11EFB7C , 0 , 0 ,
$FA83B2DB722A033A , $7C25BB14315D7FCC , $8006FE21A95D14DC , $4844B29BF4AF18E8 , 0 , 0 ,
$FD3E0C0CF486C174 , $853F3A5931E0EE03 , $061B7BB285A60791 , $9D2285B6754EDD61 , 0 , 0 ,

\ 2^(i/4096) for i = 0..63, to 2^-256.
create POW-T2-3
$8000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 0 , 0 ,
$80058BAF7FEE3B5D , $1C718B38E549CB93 , $34A318717A85D198 , $945B3CA6120B7D55 , 0 , 0 ,
$800B179C82028FD0 , $945E54E2AE18F2F0 , $36EE988AAFF03620 , $76CC37FF9584CE15 , 0 , 0 ,
$8010A3C708E73282 , $2B96D62D51C15A07 , $68B51F6090715CDA , $E7A99FEA0D150E10 , 0 , 0 ,
$8016302F17467628 , $3690DFE44D11D008 , $403605216AED73F0 , $49B8F71DCAA49423 , 0 , 0 ,
$801BBCD4AFCACB08 , $E23A986BD3E626F0 , $5BDD95C213FB273C , $9E66EF0D411E38D0 , 0 , 0 ,
$802149B7D51EBEFB , $7BDBADBC888AEB29 , $201CF874AA8CAFC4 , $92F52199AF16C4DE , 0 , 0 ,
$8026D6D889ECFD69 , $B904BBFB40D3A2B6 , $84A6D5D525029CE2 , $32BDCE1E8420F0A8 , 0 , 0 ,
$802C6436D0E04F50 , $FF8CE94A6797B3CE , $345F82F5B1FAE20E , $3D0B18C06975C162 , 0 , 0 ,
$8031F1D2ACA39B43 , $AD9DB772901D96B5 , $8F6321E8E84C97D3 , $3CC84AE246BF5ABB , 0 , 0 ,
$80377FAC1FE1E56A , $61CD0BFFD7CFC682 , $C0432E96C959387B , $B9C4EF247A66C427 , 0 , 0 ,
$803D0DC32D464F85 , $43456F71B96AFFD4 , $34C51656768B5277 , $00B09B272D97FCC8 , 0 , 0 ,
$80429C17D77C18ED , $49FC841AFBA9C3C5 , $AEDEE98517F79365 , $836514D2D81FDF14 , 0 , 0 ,
$80482AAA212E9E95 , $86F7B54F6C45C85E , $14747B1B6977FB14 , $BEC69E11682E0863 , 0 , 0 ,
$804DB97A0D095B0C , $6C9F1F7D1EFCFE68 , $6B994B07993E3561 , $9E86080E1001781D , 0 , 0 ,
$805348879DB7E67D , $171EB1CEEF1D1F28 , $5629BB4D6D20A74A , $7407003AB22FFA82 , 0 , 0 ,
$8058D7D2D5E5F6B0 , $94D589F608EE4AA2 , $2ADC0C3F864BA0F5 , $9DC70119154B8F9A , 0 , 0 ,
$805E675BB83F5F0F , $2ED38AB8472B2143 , $C40F99DA125C266F , $94D103F4365ED44B , 0 , 0 ,
$8063F722477010A1 , $B1652DE1378AF1A0 , $8E5B66F89923F0CE , $4C9BB4D5BE541CC3 , 0 , 0 ,
$8069872686241A12 , $B4AD9233A0390CAC , $930D2B4079A002BD , $5CF73638639BBBD6 , 0 , 0 ,
$806F17687707A7AF , $E54EC5F966EB1872 , $76754509F037248A , $D762FFD79B46D451 , 0 , 0 ,
$8074A7E81CC7036B , $4D204ECFC11F4AAA , $F02C00376690EA79 , $233E0911CC8DE5F9 , 0 , 0 ,
$807A38A57A0E94DC , $9BF3EF4D9BE2D1E4 , $6DBFE64309A2B072 , $3C5CACC11F785D53 , 0 , 0 ,
$807FC9A0918AE142 , $7068AB2230585D12 , $9FE6067D9E828773 , $DC2AC4E4E300CB2C , 0 , 0 ,
$80855AD965E88B83 , $A0CC0A49C10EA66A , $F0EB8FEFACAF32D8 , $78899D5679C5B99E , 0 , 0 ,
$808AEC4FF9D45430 , $84099BF6830F2767 , $9A875F4408858619 , $DFA0D299EAE4AA3A , 0 , 0 ,
$80907E044FFB1984 , $3AA8B9CBBC65A8AA , $8B22713E014BE438 , $47DA7D37D3E079F6 , 0 , 0 ,
$80960FF66B09D765 , $F7D88C0928BA3946 , $D1441DA0989F9760 , $FF7E8DAA7390655A , 0 , 0 ,
$809BA2264DADA76A , $4A8A4F44BB703DB6 , $212BB24B9D533796 , $FCDBCB683DAAB7F0 , 0 , 0 ,
$80A13493FA93C0D4 , $6699DC50DD96B773 , $8712128A139DC866 , $AB9445C9A773244F , 0 , 0 ,
$80A6C73F74697897 , $6E0472ED4CCFA2DF , $C2857930DAE5BEF1 , $95DF5640F17D2DBE , 0 , 0 ,
$80AC5A28BDDC4157 , $BA2DC7E0C72E51BA , $6765FB22AC558ACA , $9A33E936C809A0E7 , 0 , 0 ,
$80B1ED4FD999AB6C , $25335719B6E6FD20 , $01F60261B05F1202 , $03C355ACBA4DF4FA , 0 , 0 ,
$80B780B4CA4F64DF , $534DFA7417846AA4 , $68164A4AE2414EA4 , $2C64CB5808EF6FA6 , 0 , 0 ,
$80BD145792AB3970 , $FC41C5C2D5336CCC , $65250ABEA5B33D49 , $AD82DBAAC7BFA2E3 , 0 , 0 ,
$80C2A838355B1297 , $34DC28BAED8F3FDE , $533C9ECA3A17497D , $A1B8B14B109D4838 , 0 , 0 ,
$80C83C56B50CF77F , $B880575EA03548C1 , $4704388D9F1B3CD2 , $86F4E188E2CA8A59 , 0 , 0 ,
$80CDD0B3146F0D11 , $32C1F98704428C71 , $7E5ED5955B2D4887 , $5B7E292A686DF542 , 0 , 0 ,
$80D3654D562F95EC , $890E222A5EB95372 , $1197E58EBF689D43 , $3896D92DD4431F8B , 0 , 0 ,
$80D8FA257CFCF26E , $24628EFD9CA9D59A , $C5F4BE776EF6A61A , $101735DE189170EC , 0 , 0 ,
$80DE8F3B8B85A0AF , $3B13310F5AD57FB0 , $9BAD68937EDD6B38 , $EAE4250B29447D4B , 0 , 0 ,
$80E4248F84783C87 , $1A9DFEFAEB616563 , $94426C99024F23F0 , $235B5252CAFBAA02 , 0 , 0 ,
$80E9BA216A837F8C , $718D1151D109BF97 , $85189BDD7AC4B012 , $9BEA88F10391B325 , 0 , 0 ,
$80EF4FF140564116 , $996709DA2E25F04B , $E18453F8DAFEABF1 , $F5867174289D8D94 , 0 , 0 ,
$80F4E5FF089F763E , $E0ADC640ACAA6B0A , $8B6D28B5EB20D2F2 , $B125FB6305BF7E6D , 0 , 0 ,
$80FA7C4AC60E31E1 , $D4EB5EDC6B341283 , $370761B5CE7D7E44 , $F1EB5DF89B727F7C , 0 , 0 ,
$810012D47B51A4A0 , $8CCD7223820719E3 , $118525E07F78529C , $97F6DFFE47385081 , 0 , 0 ,
$8105A99C2B191CE1 , $F24EBD6EB9CA4292 , $70F4EFB7D5C90568 , $5301745D3B39C4D0 , 0 , 0 ,
$810B40A1D81406D4 , $0CEF03AB14A6654F , $A9C9FFC2CA67FFDE , $ADA5B6F36036C85A , 0 , 0 ,
$8110D7E584F1EC6D , $4BF94297D1519822 , $09EE96B903910B0F , $45FE2B1237A101FC , 0 , 0 ,
$81166F673462756D , $D0D8372F966CF15D , $B70C0EF050A08AA9 , $D499953C6B9AA8F0 , 0 , 0 ,
$811C0726E9156760 , $B97931DB7B7BE2EC , $135C526104FA1C29 , $215EF11D179CC996 , 0 , 0 ,
$81219F24A5BAA59D , $6ABD3B0EAB9C7047 , $A7712808FE956328 , $717F9B1D39438323 , 0 , 0 ,
$812737606D023148 , $DAF888E965081519 , $ADA38AD7502E18A9 , $6EBF0E93981C95F2 , 0 , 0 ,
$812CCFDA419C2956 , $DC8046821F46122D , $8B2F742BD9D4370A , $5718A10A231EDABF , 0 , 0 ,
$813268922638CA8B , $6846AD73A8D9027F , $1163A8BCF6BFFCE3 , $02E1B37721D94B76 , 0 , 0 ,
$813801881D886F7B , $E885724F14131286 , $9CEA3C3530355654 , $F9C7F1FA9145FA7F , 0 , 0 ,
$813D9ABC2A3B9090 , $83768490519DF895 , $605362EA89EB07D4 , $4794C4E3BCB98244 , 0 , 0 ,
$8143342E4F02C405 , $661B22B45E25DE17 , $A82B3121936AE61D , $91FE35AA6124AEFB , 0 , 0 ,
$8148CDDE8E8EBDEC , $0F11430FEF78C6EE , $00932801DEF6B0FB , $8AA35ADBCC33B28E , 0 , 0 ,
$814E67CCEB90502C , $99775205944EADC4 , $2555AB2151B96F7C , $1AB6CA4AE6EDA941 , 0 , 0 ,
$815401F968B86A87 , $07DE463A40D18260 , $DC941F1FD7A051C0 , $DDDFD0F8F59DEC56 , 0 , 0 ,
$81599C6408B81A94 , $8F4A0B6748DF795F , $988DA3F28BDE163D , $951855DD23786B9C , 0 , 0 ,
$815F370CCE408BC8 , $E2404468CFE5AB9F , $4DB5F07DC6319207 , $221CE2379E877086 , 0 , 0 ,

\ log(1 + z) in z, |z| < 2^-13: the coefficients of degree 18
\ down to 1, to 2^-255.0786 relative.
create POW-P3
$E38E39D490F62B2F , $0000000000000000 , $0000000000000000 , $0000000000000000 , -5 , 1 ,
$F0F0F1E1E1D4E1CF , $BBB343000334FD0F , $0000000000000000 , $0000000000000000 , -5 , 0 ,
$FFFFFFFFFFFF88B8 , $C17633C5A3181E76 , $0000000000000000 , $0000000000000000 , -5 , 1 ,
$8888888888885088 , $8F6A4426B02F93BE , $0000000000000000 , $0000000000000000 , -4 , 0 ,
$9249249249249249 , $24A2676C009FC980 , $0000000000000000 , $0000000000000000 , -4 , 1 ,
$9D89D89D89D89D89 , $D8AB89D5A96621F1 , $0000000000000000 , $0000000000000000 , -4 , 0 ,
$AAAAAAAAAAAAAAAA , $AAAAAAAAA815192A , $0000000000000000 , $0000000000000000 , -4 , 1 ,
$BA2E8BA2E8BA2E8B , $A2E8BA2E899AE964 , $0000000000000000 , $0000000000000000 , -4 , 0 ,
$CCCCCCCCCCCCCCCC , $CCCCCCCCCCCCCCCD , $0CC491481418DC51 , $1CEBFF4E21BE093E , -4 , 1 ,
$E38E38E38E38E38E , $38E38E38E38E38E3 , $BA38CE3DCEDBED7D , $FA2CC6F77565683F , -4 , 0 ,
$FFFFFFFFFFFFFFFF , $FFFFFFFFFFFFFFFF , $FFFFFFFC6072860A , $786BD58754911C58 , -4 , 1 ,
$9249249249249249 , $2492492492492492 , $492492481C930545 , $F0298BCD6E1B2310 , -3 , 0 ,
$AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAB8 , $D8B61A619485F089 , -3 , 1 ,
$CCCCCCCCCCCCCCCC , $CCCCCCCCCCCCCCCC , $CCCCCCCCCCCCCCD2 , $CCC65D183D01D5EF , -3 , 0 ,
$FFFFFFFFFFFFFFFF , $FFFFFFFFFFFFFFFF , $FFFFFFFFFFFFFFFF , $FFFFFFCDC3A6A23C , -3 , 1 ,
$AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $AAAAAAA4AAB50B70 , -2 , 0 ,
$8000000000000000 , $0000000000000000 , $0000000000000000 , $000000000000000D , -1 , 1 ,
$8000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 0 , 0 ,

\ exp z in z, |z| < 0.00016923: the coefficients of degree 14
\ down to 0, to 2^-242.180 relative.
create POW-Q3
$C9CBA547AF749429 , $0000000000000000 , $0000000000000000 , $0000000000000000 , -37 , 0 ,
$B092309EC73DD7DB , $0000000000000000 , $0000000000000000 , $0000000000000000 , -33 , 0 ,
$8F76C77FC6C4BDA8 , $CD9AAB7578033F6D , $0000000000000000 , $0000000000000000 , -29 , 0 ,
$D7322B3FAA271C7D , $0B3537CBFD60DCB9 , $0000000000000000 , $0000000000000000 , -26 , 0 ,
$93F27DBBC4FAE397 , $780B69F6554DE3D9 , $0000000000000000 , $0000000000000000 , -22 , 0 ,
$B8EF1D2AB6399C7D , $560E44741A6A8E66 , $0000000000000000 , $0000000000000000 , -19 , 0 ,
$D00D00D00D00D00D , $00D00D00D00D00CF , $0000000000000000 , $0000000000000000 , -16 , 0 ,
$D00D00D00D00D00D , $00D00D00D00D00CE , $CA5A80878F19216B , $D236A7FA15252936 , -13 , 0 ,
$B60B60B60B60B60B , $60B60B60B60B60B6 , $0B60B60BE6AC2E60 , $800A9987617257E3 , -10 , 0 ,
$8888888888888888 , $8888888888888888 , $888888890AC16C5A , $0F78E687C535A714 , -7 , 0 ,
$AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $6B3AD4C251CD03D5 , -5 , 0 ,
$AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $AAAAAAAAAAAAAAAA , $4DF8C3DE374C499E , -3 , 0 ,
$8000000000000000 , $0000000000000000 , $0000000000000000 , $000000001446E270 , -1 , 0 ,
$8000000000000000 , $0000000000000000 , $0000000000000000 , $00000000262CE809 , 0 , 0 ,
$8000000000000000 , $0000000000000000 , $0000000000000000 , $0000000000000000 , 0 , 0 ,

: QINT@ ( ^n -- qint ) {: p:^n :}
   p @  p cell+ @  p 2 cells + @  p 3 cells + @
   p 4 cells + @  p 5 cells + @  QINT-MAKE ;

\ Row i of a table of qints.
: QINT-ROW ( n ^n -- qint ) swap 6 * cells + QINT@ ;

: P3-AT ( n -- qint ) POW-P3 QINT-ROW ;
: Q3-AT ( n -- qint ) POW-Q3 QINT-ROW ;

\ a with two zero limbs below its own.
: DINT>QINT ( dint -- qint )
   DINT-UNMAKE {: h:n l:n e:n s:n :}
   h l 0 0 e s QINT-MAKE ;

\ a's two high limbs.
: QINT>DINT ( qint -- dint ) QINT-UNMAKE 2swap 2drop DINT-MAKE ;

: QINT-ZERO ( -- qint ) 0 0 0 0 0 0 QINT-MAKE ;
: QINT-MINUS-ONE ( -- qint ) $8000000000000000 0 0 0 0 1 QINT-MAKE ;

\ log 2 to 2^-256.14.
: QINT-LOG2 ( -- qint )
   $B17217F7D1CF79AB $C9E3B39803F2F6AF $40F343267298B62D
   $8A0D175B8BAAFA2B -1 0 QINT-MAKE ;

: QINT-HH ( qint -- n ) QINT>DINT DINT-HI ;
: QINT-EX ( qint -- n ) QINT>DINT DINT-EX ;
: QINT-SGN ( qint -- n ) QINT>DINT DINT-SGN ;
: QINT-NEGATE ( qint -- qint ) QINT-UNMAKE 1 xor QINT-MAKE ;
: QINT-ZERO? ( qint -- bool ) QINT-UNMAKE 2drop or or or 0= ;
: QINT-ZERO-22? ( qint -- bool ) QINT>DINT DINT-UNMAKE 2drop or 0= ;

\ a 2^k.
: QINT-SCALE ( qint n -- qint ) {: a:qint k:n :}
   a QINT-UNMAKE {: hh:n hl:n lh:n ll:n e:n s:n :}
   hh hl lh ll e k + s QINT-MAKE ;

\ a with only its top n limbs, 1 <= n <= 4.
: QINT-TOP ( qint n -- qint ) {: a:qint n:n :}
   a QINT-UNMAKE {: hh:n hl:n lh:n ll:n e:n s:n :}
   hh  n 1 > if hl else 0 then  n 2 > if lh else 0 then
   n 3 > if ll else 0 then  e s QINT-MAKE ;

: OR128 ( n n n n -- n n ) {: ah:n al:n bh:n bl:n :}
   ah bh or  al bl or ;

\ A 256-bit natural, four words high first, shifted left by k,
\ 0 <= k < 256.
: SHL256 ( n n n n n -- n n n n ) {: a:n b:n c:n d:n k:n :}
   k 0= if a b c d exit then
   k 128 >= if c d k 128 - SHL128 0 0 exit then
   a b k SHL128  c d 128 k - SHR128 OR128  c d k SHL128 ;

\ A 256-bit natural shifted right by k, 0 from k = 256 on, k unsigned.
: SHR256 ( n n n n n -- n n n n ) {: a:n b:n c:n d:n k:n :}
   k 256 U< 0= if 0 0 0 0 exit then
   k 0= if a b c d exit then
   k 128 >= if 0 0 a b k 128 - SHR128 exit then
   a b k SHR128  c d k SHR128  a b 128 k - SHL128 OR128 ;

\ A 256-bit natural times 2^k, -256 < k < 256, the bits below 1 dropped.
: SCALE256 ( n n n n n -- n n n n ) {: a:n b:n c:n d:n k:n :}
   k 0< if a b c d k negate SHR256 exit then
   a b c d k SHL256 ;

\ A 128-bit natural times 2^k, -128 < k < 128, the bits below 1 dropped.
: SCALE128 ( n n n -- n n ) {: h:n l:n k:n :}
   k 0< if h l k negate SHR128 exit then
   h l k SHL128 ;

\ A + B and the carry out, for 256-bit naturals.
: ADD256 ( n n n n n n n n -- n n n n n )
   {: a:n b:n c:n d:n e:n f:n g:n h:n :}
   c d g h ADD128 {: l1:n l2:n :}
   l1 l2 c d UCMP128 0< bool>n negate {: cl:n :}
   a b e f ADD128 {: m1:n m2:n :}
   m1 m2 a b UCMP128 0< bool>n negate {: ch:n :}
   m1 m2 0 cl ADD128 {: h1:n h2:n :}
   h1 h2 l1 l2  h1 h2 or 0= cl 0<> and bool>n negate ch + ;

\ A - B modulo 2^256.
: SUB256 ( n n n n n n n n -- n n n n )
   {: a:n b:n c:n d:n e:n f:n g:n h:n :}
   a b e f SUB128  c d g h UCMP128 0< if 0 1 SUB128 then
   c d g h SUB128 ;

: UCMP256 ( n n n n n n n n -- n )
   {: a:n b:n c:n d:n e:n f:n g:n h:n :}
   a b e f UCMP128 {: x:n :}
   x 0<> if x exit then
   c d g h UCMP128 ;

\ A 256-bit natural shifted left until its top bit is set, and the shift.
: NORM256 ( n n n n -- n n n n n ) {: a:n b:n c:n d:n :}
   a b or 0<> if a b CLZ128 else c d CLZ128 128 + then {: e:n :}
   a b c d e SHL256 e ;

\ A 128-bit natural shifted left until its top bit is set, and the shift.
: NORM128 ( n n -- n n n ) {: h:n l:n :}
   h l CLZ128 {: e:n :}
   h l e SHL128 e ;

\ A - (B >> k) shifted left until its top bit is set: ( c1 c2 c3 c4 d ). A
\ shift d redoes it from A 2^d and B 2^(d - k), for the bits B >> k cut.
: DIFF-256 ( n n n n n n n n n -- n n n n n )
   {: a1:n a2:n a3:n a4:n b1:n b2:n b3:n b4:n k:n :}
   a1 a2 a3 a4  b1 b2 b3 b4 k SHR256  SUB256 NORM256
   {: c1:n c2:n c3:n c4:n d:n :}
   d 0= if c1 c2 c3 c4 0 exit then
   a1 a2 a3 a4 d SHL256  b1 b2 b3 b4 d k - SCALE256  SUB256
   NORM256 d + ;

\ A + (B >> k), halved with its top bit set on a carry out:
\ ( c1 c2 c3 c4 c ), c the halving.
: SUM-256 ( n n n n n n n n n -- n n n n n )
   {: a1:n a2:n a3:n a4:n b1:n b2:n b3:n b4:n k:n :}
   a1 a2 a3 a4  b1 b2 b3 b4 k SHR256  ADD256
   {: c1:n c2:n c3:n c4:n cy:n :}
   cy 0= if c1 c2 c3 c4 0 exit then
   c1 c2 c3 c4 1 SHR256 {: h1:n h2:n h3:n h4:n :}
   h1 $8000000000000000 or h2 h3 h4 1 ;

\ DIFF-256 on 128-bit naturals.
: DIFF-22 ( n n n n n -- n n n ) {: ah:n al:n bh:n bl:n k:n :}
   ah al  bh bl k ALIGNED  SUB128 NORM128 {: ch:n cl:n d:n :}
   d 0= if ch cl 0 exit then
   ah al d SHL128  bh bl d k - SCALE128  SUB128 NORM128 d + ;

\ -1, 0 or 1 as |a| is below, equal to or above |b| (cmp_qint).
: QINT-CMP ( qint qint -- n ) {: a:qint b:qint :}
   a QINT-EX b QINT-EX CMP {: c:n :}
   c 0<> if c exit then
   a QINT-UNMAKE 2drop  b QINT-UNMAKE 2drop  UCMP256 ;

\ a + b for |a| = |b|.
: QINT-TWICE ( qint qint -- qint ) {: a:qint b:qint :}
   a QINT-SGN b QINT-SGN <> if QINT-ZERO exit then
   a 1 QINT-SCALE ;

\ a + b for |a| > |b|.
: ADD-ORDERED ( qint qint -- qint ) {: a:qint b:qint :}
   a QINT-UNMAKE {: a1:n a2:n a3:n a4:n ae:n as:n :}
   b QINT-UNMAKE {: b1:n b2:n b3:n b4:n be:n bs:n :}
   a1 a2 a3 a4 b1 b2 b3 b4 ae be -
   as bs <> if DIFF-256 negate else SUM-256 then
   {: c1:n c2:n c3:n c4:n e:n :}
   c1 c2 c3 c4 ae e + as QINT-MAKE ;

\ a + b to 2 ulps (add_qint).
: QINT-ADD ( qint qint -- qint ) {: a:qint b:qint :}
   a QINT-ZERO? if b exit then
   b QINT-ZERO? if a exit then
   a b QINT-CMP {: c:n :}
   c 0= if a b QINT-TWICE exit then
   c 0< if b a else a b then ADD-ORDERED ;

\ a + b for |a| > |b| from the two high limbs; the low two are 0.
: ADD-22-ORDERED ( qint qint -- qint ) {: a:qint b:qint :}
   a QINT>DINT DINT-UNMAKE {: ah:n al:n ae:n as:n :}
   b QINT>DINT DINT-UNMAKE {: bh:n bl:n be:n bs:n :}
   as bs <> if
      ah al bh bl ae be - DIFF-22 negate
   else
      ah al  bh bl ae be - ALIGNED  SUM-128
   then {: h:n l:n e:n :}
   h l 0 0 ae e + as QINT-MAKE ;

\ a + b to 2 ulps of 128 bits from the two high limbs (add_qint_22).
: QINT-ADD-22 ( qint qint -- qint ) {: a:qint b:qint :}
   a QINT-ZERO-22? if b exit then
   b QINT-ZERO-22? if a exit then
   a QINT>DINT b QINT>DINT DINT-CMP-ABS {: c:n :}
   c 0= if a b QINT-TWICE exit then
   c 0< if b a else a b then ADD-22-ORDERED ;

\ x y as a product of limbs at degree d, 3 <= d <= 6, placed among the
\ product's top four limbs: only its high word at degree 3.
: TERM ( n n n -- n n n n ) {: x:n y:n d:n :}
   0 0  x y WIDE-MUL swap  d 4 - 64 * SCALE256 ;

: ADD-TERM ( n n n n n n n -- n n n n ) TERM ADD256 drop ;

\ The top four limbs of A B, limb i of degree i: the partial products of
\ degree 4 to 6 and the high words of those of degree 3.
: PRODUCT-256 ( n n n n n n n n -- n n n n )
   {: a3:n a2:n a1:n a0:n b3:n b2:n b1:n b0:n :}
   a3 b3 6 TERM
   a3 b2 5 ADD-TERM  a2 b3 5 ADD-TERM
   a3 b1 4 ADD-TERM  a1 b3 4 ADD-TERM  a2 b2 4 ADD-TERM
   a3 b0 3 ADD-TERM  a0 b3 3 ADD-TERM
   a2 b1 3 ADD-TERM  a1 b2 3 ADD-TERM ;

\ A product's top four limbs, below 2^256 and from 2^254, as a qint:
\ shifted left once unless its top bit is set, which raises e.
: QINT-PRODUCT ( n n n n n n -- qint )
   {: p1:n p2:n p3:n p4:n e:n s:n :}
   p1 63 rshift {: t:n :}
   p1 p2 p3 p4 1 t - SHL256  e t +  s QINT-MAKE ;

\ a b to 14 ulps (mul_qint).
: QINT-MUL ( qint qint -- qint ) {: a:qint b:qint :}
   a QINT-UNMAKE 2drop  b QINT-UNMAKE 2drop  PRODUCT-256
   a QINT-EX b QINT-EX +  a QINT-SGN b QINT-SGN xor  QINT-PRODUCT ;

\ a b from a's top m limbs and b's top n: mul_qint_mn, whose sums are
\ mul_qint's without the limbs it leaves out.
: QINT-MUL-TOP ( qint qint n n -- qint ) {: a:qint b:qint m:n n:n :}
   a m QINT-TOP  b n QINT-TOP  QINT-MUL ;

\ b as a qint, exactly, for b not 0.
: N>QINT ( n -- qint ) {: b:n :}
   b abs {: c:n :}
   c leading-zeros {: k:n :}
   c k lshift 0 0 0  63 k -  b 0< bool>n negate  QINT-MAKE ;

\ a b for an integer b, to 2 ulps (mul_qint_2): for |b| > 1 it sums the
\ partial products mul_qint_41 does of a by b as a qint.
: QINT-MUL-INT ( qint n -- qint ) {: a:qint b:n :}
   b 0= if QINT-ZERO exit then
   b abs 1 = if a b 0< if QINT-NEGATE then exit then
   a b N>QINT 4 1 QINT-MUL-TOP ;

\ a truncated to an integer, |a| < 2^63 (qint_toi).
: QINT>N ( qint -- n ) QINT>DINT DINT>N ;

\ a rounded to nearest (qint_tod): its low three limbs only stick.
: QINT>F ( qint -- r )
   QINT-UNMAKE {: hh:n hl:n lh:n ll:n e:n s:n :}
   hh  hl lh or ll or  e s DINT-MAKE DINT>F ;

\ c + r z, r and z cut to their top m and n limbs, by add_qint_22.
: HORNER-22 ( qint qint qint n n -- qint )
   {: r:qint z:qint c:qint m:n n:n :}
   c  r z m n QINT-MUL-TOP  QINT-ADD-22 ;

\ c + r z, r and z cut to their top m and n limbs, by add_qint.
: HORNER-3 ( qint qint qint n n -- qint )
   {: r:qint z:qint c:qint m:n n:n :}
   c  r z m n QINT-MUL-TOP  QINT-ADD ;

\ log(1 + z) for |z| <= 2^-13 of one limb, to 2^-252.66 relative (p_3).
: LOG-POLY-3 ( qint -- qint ) {: z:qint :}
   1 P3-AT  0 P3-AT z 1 1 QINT-MUL-TOP  QINT-ADD-22
   4 2 ?do z i P3-AT 1 1 HORNER-22 loop
   8 4 ?do z i P3-AT 2 1 HORNER-22 loop
   14 8 ?do z i P3-AT 3 1 HORNER-3 loop
   18 14 ?do z i P3-AT 4 1 HORNER-3 loop
   z 4 1 QINT-MUL-TOP ;

\ exp y for |y| < 0.00016923, to 2^-241.11 relative (q_3).
: EXP-POLY-3 ( qint -- qint ) {: y:qint :}
   1 Q3-AT  y 0 Q3-AT 1 1 QINT-MUL-TOP  QINT-ADD-22
   7 2 ?do y i Q3-AT 2 2 HORNER-22 loop
   12 7 ?do y i Q3-AT 3 3 HORNER-3 loop
   15 12 ?do y i Q3-AT 4 4 HORNER-3 loop ;

\ z = t r1 r2 - 1, exactly, r1 POW-INVERSE-2-1's row i - 90 and r2
\ POW-INVERSE-2-2's row j - 8128 for j = floor(t r1 2^13): ( z j ).
: LOG-Z-3 ( qint n -- qint n ) {: t:qint i:n :}
   t  i 90 - POW-INVERSE-2-1 DINT-ROW DINT>QINT  QINT-MUL {: u:qint :}
   u QINT-HH  50 u QINT-EX -  rshift {: j:n :}
   QINT-MINUS-ONE
   u  j 8128 - POW-INVERSE-2-2 DINT-ROW DINT>QINT  QINT-MUL
   QINT-ADD  j ;

\ log x for x > 0, to 2^-250.74 relative (log_3): e log 2 - log r1
\ - log r2 + log(1 + z).
: LOG-THIRD ( r -- qint )
   >DINT LOG-REDUCE-2 {: t:dint i:n e:n :}
   t DINT>QINT i LOG-Z-3 {: z:qint j:n :}
   i 90 - POW-LOG-INV-3-1 QINT-ROW
   j 8128 - POW-LOG-INV-3-2 QINT-ROW  z LOG-POLY-3  QINT-ADD  QINT-ADD
   QINT-LOG2 e QINT-MUL-INT  QINT-ADD ;

\ ( y k ): y = x - k log 2/2^12, exactly, for k = trunc(x 2^12/log 2).
: EXP-REDUCE-3 ( qint -- qint n ) {: x:qint :}
   x  DINT-LOG2-INV DINT>QINT  1 1 QINT-MUL-TOP QINT>N {: k:n :}
   x  QINT-LOG2 k QINT-MUL-INT -12 QINT-SCALE QINT-NEGATE  QINT-ADD  k ;

\ exp x for |x| < 1024, to 2^-241.10 relative (exp_3): 2^(k/4096) exp y
\ from 2^(i/64), 2^(i/4096) and the polynomial.
: EXP-THIRD ( qint -- qint ) {: x:qint :}
   x EXP-REDUCE-3 {: y:qint k:n :}
   k 63 and POW-T2-3 QINT-ROW
   k 6 rshift 63 and POW-T1-3 QINT-ROW  y EXP-POLY-3  QINT-MUL  QINT-MUL
   k 4096 FLOOR/ QINT-SCALE ;

\ |y log x| >= 1024 of sign bit g: inf for g = 0, else 0, signed by s.
: POW-HUGE ( n r -- r ) {: g:n s:r :}
   g 0= if 1023 POW2 dup f+ else -1074 POW2 0.5 f* then  s f* ;

\ x^y s for x > 0 by the third phase: z within 2^-240.07 of x^y, relative,
\ rounded. pow.c stops on a z that near a rounding boundary; none is known.
: POW-THIRD ( r r r -- r ) {: x:r y:r s:r :}
   x LOG-THIRD  y >DINT DINT>QINT  4 1 QINT-MUL-TOP {: r:qint :}
   r QINT-EX 10 >= if r QINT-SGN s POW-HUGE exit then
   r EXP-THIRD QINT>F s f* ;

\ x^y s for x > 0 by the second phase.
: POW-SECOND ( r r r -- r ) {: x:r y:r s:r :}
   x y s POW-R {: r:dint :}
   r DINT-EX -1075 < if -1074 POW2 s f* 0.5 f* exit then
   r ROUNDS? if r DINT>F exit then
   x y r EXACT-POW if exit then fdrop
   x y s POW-THIRD ;

\ x^y s for a finite x > 0 and a finite y.
: POW-POSITIVE ( r r r -- r ) {: x:r y:r s:r :}
   x y s POW-FIRST if exit then fdrop
   y 1.0 f= if s x f* exit then
   y 2.0 f= if x x f* exit then
   y 0.5 f= if x fsqrt exit then
   y f0= if 1.0 exit then
   x y s POW-SECOND ;

\ Whether y is an odd integer.
: ODD? ( r -- bool ) {: y:r :}
   y INTEGRAL?  y 0.5 f* INTEGRAL? 0=  and ;

: QUIET? ( r -- bool ) IEEE754:F64>BITS 51 rshift 1 and 0<> ;

\ x or y a NaN: 1 for a quiet NaN to the power 0 and for 1 to a quiet NaN,
\ else the NaN quieted.
: POW-NAN ( r r -- r ) {: x:r y:r :}
   x x f= 0= if
      y f0= x QUIET? and if 1.0 exit then
      x x f+ exit
   then
   x 1.0 f= y QUIET? and if 1.0 exit then
   y y f+ ;

: POW-POS-INF ( r -- r ) {: y:r :}
   y f0= if 1.0 exit then
   y f0< if 0.0 exit then
   INFINITY ;

: POW-NEG-INF ( r -- r ) {: y:r :}
   y INFINITY f= if y exit then
   y INFINITY fnegate f= if 0.0 exit then
   y ODD? if y f0< if NEG-ZERO else INFINITY fnegate then exit then
   y f0< if 0.0 exit then
   y f0= if 1.0 exit then
   INFINITY ;

\ A finite x to an infinite y.
: POW-INF-EXPONENT ( r r -- r ) {: x:r y:r :}
   x f0= if y f0< if INFINITY else 0.0 then exit then
   x fabs 1.0 f= if 1.0 exit then
   x fabs 1.0 f< y f0< xor if 0.0 else INFINITY then ;

: POW-NONFINITE ( r r -- r ) {: x:r y:r :}
   x x f= 0= y y f= 0= or if x y POW-NAN exit then
   x INFINITY f= if y POW-POS-INF exit then
   x INFINITY fnegate f= if y POW-NEG-INF exit then
   x y POW-INF-EXPONENT ;

\ A zero x to a finite nonzero y: inf for y < 0, else 0, x's sign for an odd
\ y.
: POW-ZERO ( r r -- r ) {: x:r y:r :}
   y f0< if INFINITY else 0.0 then
   y ODD? x SIGN-BIT 0<> and if fnegate then ;

\ -1 for an odd y, else 1; every double from 2^53 up is even.
: PARITY ( r -- r ) {: y:r :}
   y fabs 53 POW2 f>= if 1.0 exit then
   y f>s 1 and 0<> if -1.0 else 1.0 then ;

\ A finite x <= 0 to a finite y.
: POW-NEGATIVE ( r r -- r ) {: x:r y:r :}
   y f0= if 1.0 exit then
   x f0= if x y POW-ZERO exit then
   y INTEGRAL? 0= if QNAN exit then
   x fnegate y  y PARITY  POW-POSITIVE ;

public

\ base to the power exponent, correctly rounded; C17 Annex F.10.4.4: overflow
\ +inf, underflow +0, each negated for a negative base to an odd integer power.
: FPOW ( r r -- r ) {: x:r y:r :}
   x FINITE? y FINITE? and 0= if x y POW-NONFINITE exit then
   x 0.0 f> 0= if x y POW-NEGATIVE exit then
   x y 1.0 POW-POSITIVE ;

private

\ FSINH, FCOSH and FATANH build on FPOW's first-phase exp and log in
\ double-double, and on a short series near 0. A sweep of 100000 inputs each
\ (seed 2026: magnitudes log-uniform over the whole range, uniform in [0, 1],
\ and beside each branch's bound, 1 and the overflow) against the correctly
\ rounded values, from 90-digit decimal exp and ln, held FSINH to 0.5055 ulp,
\ FCOSH to 0.5005 and FATANH to 0.5018; 26, 4 and 13 answers were the
\ neighbour of the correctly rounded one: sampled, not a bound.

\ sinh x = x + x z (1/3! + z/5! + z^2/7! + z^3/9! + z^4/11!), z = x^2, for
\ |x| < 1/8, where the first term left out, x^13/13!, is below 2^-68 |x|.
: SINH-POLY ( r -- r ) {: x:r :}
   x x f* {: z:r :}
   $3E5AE64567F544E4 TRIG-BITS z f*  $3EC71DE3A556C734 TRIG-BITS f+
   z f*  $3F2A01A01A01A01A TRIG-BITS f+
   z f*  $3F81111111111111 TRIG-BITS f+
   z f*  $3FC5555555555555 TRIG-BITS f+
   z f*  x f*  x f+ ;

\ a - 2 log 2 as h + l for a >= 0: FAST-TWO-SUM takes the larger magnitude
\ first, so h + l holds a - 2 LOG2-HI exactly before 2 LOG2-LO joins l.
: LESS-TWO-LOG2 ( r -- r r ) {: a:r :}
   LOG2-HI -2.0 f* {: m:r :}
   a m fnegate f> if a m else m a then FAST-TWO-SUM  LOG2-LO -2.0 f* f+ ;

\ cosh a for s = 1, sinh a for s = -1, a >= 0 not a NaN, as 2G + s/(8G) for
\ G = exp(a - 2 log 2) = e^a/4, in double-double by EXP-FIRST and DD-DIV and
\ rounded once. From a = 22 s/(8G) is below 2^-63 of 2G and left out; past
\ RHO2 2G overflows, so the answer is +inf.
: HYPERBOLIC ( r r -- r ) {: a:r s:r :}
   a LESS-TWO-LOG2 {: rh:r rl:r :}
   rh RHO2 f> if INFINITY exit then
   rh rl 1.0 EXP-FIRST {: gh:r gl:r :}
   a 22.0 f>= if gh 2.0 f*  gl 2.0 f*  f+ exit then
   1.0 0.0  gh 8.0 f*  gl 8.0 f*  DD-DIV {: qh:r ql:r :}
   gh 2.0 f*  gl 2.0 f*  qh s f*  ql s f*  DD-ADD f+ ;

\ atanh x = x + x z (1/3 + z/5 + ... + z^6/15), z = x^2, for |x| < 1/16,
\ where the first term left out, x^17/17, is below 2^-68 |x|.
: ATANH-POLY ( r -- r ) {: x:r :}
   x x f* {: z:r :}
   $3FB1111111111111 TRIG-BITS z f*  $3FB3B13B13B13B14 TRIG-BITS f+
   z f*  $3FB745D1745D1746 TRIG-BITS f+
   z f*  $3FBC71C71C71C71C TRIG-BITS f+
   z f*  $3FC2492492492492 TRIG-BITS f+
   z f*  $3FC999999999999A TRIG-BITS f+
   z f*  $3FD5555555555555 TRIG-BITS f+
   z f*  x f*  x f+ ;

\ atanh a = log(y)/2 for 1/16 <= a < 1, y = (1 + a)/(1 - a) = yh + yl: both
\ sums are exact and DD-DIV divides them. log y = log yh + yl/yh, LOG-FIRST's
\ log yh, leaving out (yl/yh)^2/2 < 2^-106.
: ATANH-LOG ( r -- r ) {: a:r :}
   1.0 a FAST-TWO-SUM  1.0 a fnegate FAST-TWO-SUM  DD-DIV {: yh:r yl:r :}
   yh LOG-FIRST drop {: h:r l:r :}
   h  l yl yh f/ f+  f+  0.5 f* ;

\ FATANH of |x| >= 1 or a NaN: +-inf at +-1, else NaN.
: ATANH-EDGE ( r -- r ) {: x:r :}
   x fabs 1.0 f= if INFINITY x f0< if fnegate then exit then
   x INVALID ;

public

\ The hyperbolic sine, within 1 ulp: +-0 and +-inf answer themselves, a NaN
\ answers NaN, and from |x| = 710.475860073944 on it overflows to +-inf (C17
\ Annex F.10.2.5). SINH-POLY answers below |x| = 1/8 and HYPERBOLIC from
\ there, so it never cancels.
: FSINH ( r -- r ) {: x:r :}
   x x f= 0= if x INVALID exit then
   x fabs 0.125 f< if x SINH-POLY exit then
   x fabs -1.0 HYPERBOLIC  x f0< if fnegate then ;

\ The hyperbolic cosine, within 1 ulp: 1 at +-0, +inf at +-inf and from
\ |x| = 710.475860073944 on, NaN for a NaN (C17 Annex F.10.2.4).
: FCOSH ( r -- r ) {: x:r :}
   x x f= 0= if x INVALID exit then
   x fabs 1.0 HYPERBOLIC ;

\ The inverse hyperbolic tangent, within 1 ulp, for -1 <= x <= 1: +-0 answer
\ themselves, +-1 answer +-inf, and |x| > 1 or a NaN answers NaN (C17 Annex
\ F.10.2.3). ATANH-POLY answers below |x| = 1/16 and ATANH-LOG from there,
\ so it never cancels.
: FATANH ( r -- r ) {: x:r :}
   x fabs 1.0 f< 0= if x ATANH-EDGE exit then
   x fabs 0.0625 f< if x ATANH-POLY exit then
   x fabs ATANH-LOG  x f0< if fnegate then ;

;package
