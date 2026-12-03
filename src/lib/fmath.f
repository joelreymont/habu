\ fmath.f - integer roots, rounded integer quotients, greatest common divisors
\ and transcendental floats in checked Habu, without libm or a new engine
\ primitive. SIN and COS carry fdlibm's kernels and its three-piece pi/2
\ reduction, and ACOS is fdlibm's arc cosine; FLN uses an atanh series and FPOW
\ is exp(exponent * ln(base)): an approximation, not a correctly rounded libm.
\ ATAN2 is correctly rounded, its fast stages CORE-MATH's cr_atan2. With a the
\ larger and b the smaller of |x| and |y|, and t0 = j/64 nearest b/a,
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
\ q = m/M rounded and l = (m - qM)/M in double-double, m - qM exact by FMA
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
\ multiple of 2^-1074, so FMA rounds it to 0 only when it is 0. Any other pair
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
\ FMA is musl's exact fused multiply-add on integers. Habu rounds to nearest,
\ so the C's directed-rounding and exception-flag code is left out.
\ FMOD divides on integers, as C libraries do: |x| = m * 2^(e-1075) with bit
\ 52 of m set, a subnormal normalised to e < 1. Once per exponent step from
\ x's down to y's, x's significand subtracts y's when it holds it, then
\ doubles; what stays is the exact remainder, on y's exponent.
\ Errors: E-DOMAIN, E-OUTPUT, and E-MEM-MAP from ATAN2. Sampled accuracy:
\ FLN-ACC. Error bounds: BOUND-INPUTS.
\ STORAGE CLASS. CALLER-OWNED: pure functions over stack values; no module
\ state. TASK-LOCAL: ATAN2's work buffers, through MEM:WITH-BYTES.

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

\ Underflow may return zero.
-9020 s" an invalid root or logarithm input, an FPOW base that is not positive and finite, zero to the zero included, or an exponent that is not finite, an ACOS input outside [-1, 1], a SIN or COS argument of magnitude 1647100 or more, a negative absolute error given to a *-BOUND word, a zero FMOD divisor, or a nonfinite input to a word other than FINITE? and the IEEE wrappers ADD..FMIN"
   ERROR:CODE E-DOMAIN
-9021 s" an overflowing power, a nonfinite intermediate exponent product or an out-of-range FROUND, FFLOOR or FCEIL"
   ERROR:CODE E-OUTPUT

\ Whether r is finite: a finite r times zero is zero, while an infinity or a
\ NaN times zero is NaN, for which f0= is false.
: FINITE? ( r -- bool ) 0.0 f* f0= ;

private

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

: FRESULT ( r -- r )
   dup FINITE? 0= if E-OUTPUT throw then ;


\ 2^63, the first binary64 above every cell.
: ROUND-LIMIT ( -- r ) $43E0000000000000 IEEE754:BITS>F64 ;

: ROUND-DOMAIN ( r -- ) {: value:r :}
   value FINITE? 0= if E-DOMAIN throw then
   value ROUND-LIMIT f>= value ROUND-LIMIT fnegate f< or if E-OUTPUT throw then ;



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

: TRIG-DOMAIN ( r -- ) {: x:r :}
   x FINITE? 0= if E-DOMAIN throw then
   x ABS-BITS MEDIUM-BITS >= if E-DOMAIN throw then ;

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
   n 1023 > if x 1023 POW2 f* FRESULT n 1023 - recurse exit then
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

\ Compare the fractional part before rounding; adding 0.5 first can round a
\ binary64 value immediately below the halfway point up to the next integer.
: FROUND ( r -- n ) {: value:r :}
   value ROUND-DOMAIN
   value f>s {: whole:n :}
   value whole s>f f- {: fraction:r :}
   fraction 0.5 f>= if whole 1+ exit then
   fraction -0.5 f<= if whole 1- exit then
   whole ;

\ The largest integer not above r; f>s truncates toward zero, so a value below
\ its truncation steps down one. A binary64 at or above 2^52 in magnitude is
\ integral, so the step never leaves the cell.
: FFLOOR ( r -- n ) {: value:r :}
   value ROUND-DOMAIN
   value f>s {: whole:n :}
   whole s>f value f> if whole 1- exit then
   whole ;

\ The smallest integer not below r, as FFLOOR with the step up.
: FCEIL ( r -- n ) {: value:r :}
   value ROUND-DOMAIN
   value f>s {: whole:n :}
   whole s>f value f< if whole 1+ exit then
   whole ;

\ x - n*y for n = trunc(x/y), exact, with x's sign: a zero keeps its sign.
: FMOD ( r r -- r )
   {: x:r y:r :}
   x FINITE? y FINITE? and 0= if E-DOMAIN throw then
   y f0= if E-DOMAIN throw then
   x ABS-BITS y ABS-BITS < if x exit then
   x SPLIT y SPLIT REDUCE {: m:n e:n :}
   m 0= if x SIGN-BITS IEEE754:BITS>F64 exit then
   m e NORMALISE PACK x SIGN-BITS or IEEE754:BITS>F64 ;

: FEXP ( r -- r ) {: x:r :}
   x FINITE? 0= if E-DOMAIN throw then
   \ Clamp before FROUND: even a finite x can exceed the integer range or
   \ request trillions of scaling steps. Reduced k stays in [-1075,1024].
   x 709.782712893384 f> if $7FF0000000000000 IEEE754:BITS>F64 exit then
   x -745.1332191019411 f< if 0.0 exit then
   x  x 1.4426950408889634 f* FROUND  FEXP-K ;

: ISQRT-FLOOR ( n -- n )
   dup 0 < if E-DOMAIN throw then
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

: FLN ( r -- r ) {: value:r :}
   value POSITIVE-FINITE? 0= if E-DOMAIN throw then
   value FLN-INNER ;

: FPOW ( r r -- r ) {: base:r exponent:r :}
   base POSITIVE-FINITE? 0= if E-DOMAIN throw then
   exponent FINITE? 0= if E-DOMAIN throw then
   exponent f0= if 1.0 exit then
   base 1.0 f= if 1.0 exit then
   exponent 1.0 f= if base exit then
   base FLN-INNER exponent f* {: power:r :}
   power FINITE? 0= if E-OUTPUT throw then
   power 709.782712893384 f> if E-OUTPUT throw then
   \ Values below half the least subnormal round to zero. Clamping also keeps
   \ FEXP's integer range reduction from attempting an unbounded loop.
   power -745.1332191019411 f< if 0.0 exit then
   power power 1.4426950408889634 f* FROUND FEXP-SCALED FRESULT ;


: PI ( -- r ) $400921FB54442D18 IEEE754:BITS>F64 ;

\ SIN and COS are within 1 ulp of correctly rounded; a
\ finite |x| of 1647100 or more is E-DOMAIN.
: SIN ( r -- r ) {: x:r :}
   x TRIG-DOMAIN
   x ABS-BITS PIO4-BITS < if x KSIN-DIRECT exit then
   x PIO2-REDUCE {: y0:r y1:r n:n :}
   n 3 and {: q:n :}
   q 0 = if y0 y1 KSIN exit then
   q 1 = if y0 y1 KCOS exit then
   q 2 = if y0 y1 KSIN fnegate exit then
   y0 y1 KCOS fnegate ;

: COS ( r -- r ) {: x:r :}
   x TRIG-DOMAIN
   x ABS-BITS PIO4-BITS < if x 0.0 KCOS exit then
   x PIO2-REDUCE {: y0:r y1:r n:n :}
   n 3 and {: q:n :}
   q 0 = if y0 y1 KCOS exit then
   q 1 = if y0 y1 KSIN fnegate exit then
   q 2 = if y0 y1 KCOS fnegate exit then
   y0 y1 KSIN ;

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

\ The arc cosine of x in radians, in [0, PI], bit for bit fdlibm's
\ __ieee754_acos (e_acos.c).
\ As fdlibm gives them, ACOS(1) = +0, ACOS(-1) = PI and ACOS(0) = pi/2
\ rounded. A nonfinite x or |x| > 1 throws E-DOMAIN before any arithmetic.
: ACOS ( r -- r )
   {: x:r :}
   x ABS-BITS ONE-BITS > if E-DOMAIN throw then
   x 1.0 f= if 0.0 exit then
   x -1.0 f= if PI 2.0 PIO2-LO f* f+ exit then
   x ABS-BITS HALF-BITS < if x ACOS-SMALL exit then
   x f0< if x ACOS-NEGATIVE exit then
   x ACOS-POSITIVE ;

private

\ CORE-MATH's cr_atan2 (src/binary64/atan2/atan2.c), its fast stages, with FMA
\ from musl's fma (src/math/fma.c).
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
\
\ fma.c: Copyright (c) 2005-2020 Rich Felker, et al., under the same
\ permission notice and disclaimer.

$8000000000000000 constant TOP-BIT
$FFFFFFFF constant LOW-HALF

: UNSIGNED< ( n n -- bool ) TOP-BIT xor swap TOP-BIT xor swap < ;

\ a + b and the carry out of the cell, 0 or 1.
: CARRY-ADD ( n n -- n n ) {: a:n b:n :}
   a b + dup a UNSIGNED< bool>n negate ;

\ The 128-bit product of two unsigned cells, low cell first, summed from
\ products of 32-bit halves.
: WIDE-MUL ( n n -- n n ) {: x:n y:n :}
   x LOW-HALF and {: xl:n :}  x 32 rshift {: xh:n :}
   y LOW-HALF and {: yl:n :}  y 32 rshift {: yh:n :}
   xl yl * {: ll:n :}  xl yh * {: lh:n :}  xh yl * {: hl:n :}
   ll 32 rshift  lh LOW-HALF and +  hl LOW-HALF and + {: mid:n :}
   mid 32 lshift  ll LOW-HALF and or
   xh yh *  lh 32 rshift +  hl 32 rshift +  mid 32 rshift + ;

\ c plus k, and v shifted up k bits, when v's top k bits are clear.
: ZERO-STEP ( n n n -- n n ) {: c:n v:n k:n :}
   v 64 k - rshift 0= if c k +  v k lshift exit then
   c v ;

\ The leading zero bits of a nonzero cell.
: LEAD-ZEROS ( n -- n )
   0 swap  32 ZERO-STEP 16 ZERO-STEP 8 ZERO-STEP
   4 ZERO-STEP 2 ZERO-STEP 1 ZERO-STEP drop ;

\ v shifted right by k, 0 <= k <= 64; rshift takes k below 64.
: SHIFT-RIGHT ( n n -- n ) {: v:n k:n :}
   k 64 = if 0 exit then v k rshift ;

\ musl's normalize: ( mantissa exponent sign ), top ten bits and last bit
\ clear; a zero's exponent is above ZERO-INF-NAN, an infinity's or NaN's is it.
971 constant ZERO-INF-NAN

: SCALED-BITS ( r -- n n )
   $43E0000000000000 TRIG-BITS f* IEEE754:F64>BITS {: ix:n :}
   ix 52 rshift $7FF and {: e:n :}
   ix  e 0<> if e 63 - else $800 then ;

: FMA-SPLIT ( r -- n n n ) {: x:r :}
   x IEEE754:F64>BITS {: ix:n :}
   ix 52 rshift $7FF and {: e0:n :}
   e0 0<> if ix e0 else x SCALED-BITS then {: jx:n e:n :}
   jx HIDDEN-BIT 1- and HIDDEN-BIT or 1 lshift
   e 1076 -  ix 63 rshift ;

\ v shifted right k bits, 0 < k < 64, with a sticky last bit.
: STICKY-RIGHT ( n n -- n ) {: v:n k:n :}
   v k rshift  v 64 k - lshift 0<> bool>n negate or ;

\ For z's exponent ez above the product's by d: ( rhi rlo zhi zlo e ).
: ALIGN-UP ( n n n n n -- n n n n n )
   {: rhi:n rlo:n mz:n ez:n d:n :}
   d 64 < if rhi rlo  mz 64 d - rshift  mz d lshift  ez d - exit then
   d 64 - {: k:n :}
   k 0= if rhi rlo mz 0 ez 64 - exit then
   k 64 < if
      rhi k rshift  rhi 64 k - lshift rlo k STICKY-RIGHT or
      mz 0 ez 64 - exit
   then
   0 1 mz 0 ez 64 - ;

\ The product (rhi rlo) of exponent ep and z's mantissa mz of exponent ez
\ on one exponent e: ( rhi rlo zhi zlo e ).
: FMA-ALIGN ( n n n n n -- n n n n n )
   {: rhi:n rlo:n mz:n ez:n ep:n :}
   ez ep - {: d:n :}
   d 0 > if rhi rlo mz ez d ALIGN-UP exit then
   d negate {: k:n :}
   k 0= if rhi rlo 0 mz ep exit then
   k 64 < if rhi rlo 0 mz k STICKY-RIGHT ep exit then
   rhi rlo 0 1 ep ;

: FMA-SUM ( n n n n -- n n n ) {: rhi:n rlo:n zhi:n zlo:n :}
   rlo zlo CARRY-ADD {: lo:n c:n :}
   rhi zhi + c +  lo  0 ;

\ (rhi rlo) - (zhi zlo), negated when negative: ( hi lo negated ).
: FMA-SUB ( n n n n -- n n n ) {: rhi:n rlo:n zhi:n zlo:n :}
   rlo zlo - {: lo:n :}
   rhi zhi -  rlo lo UNSIGNED< bool>n negate - {: hi:n :}
   hi 0< 0= if hi lo 0 exit then
   hi negate  lo 0<> bool>n negate -  lo negate  1 ;

\ The top 63 bits of (hi lo), the last one sticky, and the shift d.
: HIGH-TOP ( n n -- n n ) {: hi:n lo:n :}
   hi LEAD-ZEROS 1- {: d:n :}
   hi d lshift  lo 64 d - SHIFT-RIGHT or
   lo d lshift 0<> bool>n negate or  d ;

: LOW-TOP ( n -- n n ) {: lo:n :}
   lo LEAD-ZEROS 1- {: d:n :}
   d 0< if lo 1 rshift lo 1 and or d exit then
   lo d lshift d ;

\ e = -1085: a top that rounds to 2^63 is the least normal; any other
\ rounds once in LDEXP-STEPS, with a top bit added for the conversion.
: EDGE-RESULT ( n n n -- r ) {: top:n e:n s:n :}
   s 0<> if -1.0 else 1.0 then {: sf:r :}
   top s>f sf f* {: r:r :}
   $43E0000000000000 TRIG-BITS sf f* {: c:r :}
   r c f= if -1022 POW2 sf f* exit then
   top 53 lshift 0= if r e LDEXP-STEPS exit then
   top 1 rshift  top 1 and or  1 62 lshift or  s>f sf f*
   2.0 f* c f-  e LDEXP-STEPS ;

\ The signed top times 2^(e0 - d). Below 2^-1022 the conversion keeps 53
\ bits, the last one sticky, so that only the scaling rounds.
: FMA-RESULT ( n n n n -- r ) {: top:n d:n e0:n s:n :}
   e0 d - {: e:n :}
   e -1084 < 0= if top s 0<> if negate then s>f e LDEXP-STEPS exit then
   e -1085 = if top e s EDGE-RESULT exit then
   top 10 STICKY-RIGHT 10 lshift  s 0<> if negate then
   s>f e LDEXP-STEPS ;

\ musl's fma: x y + z rounded once, exactly as a fused operation.
: FMA ( r r r -- r ) {: x:r y:r z:r :}
   x FMA-SPLIT {: mx:n ex:n sx:n :}
   y FMA-SPLIT {: my:n ey:n sy:n :}
   z FMA-SPLIT {: mz:n ez:n sz:n :}
   ex ZERO-INF-NAN >= ey ZERO-INF-NAN >= or if x y f* z f+ exit then
   ez ZERO-INF-NAN > if x y f* exit then
   ez ZERO-INF-NAN = if z exit then
   mx my WIDE-MUL swap  mz ez ex ey + FMA-ALIGN
   {: rhi:n rlo:n zhi:n zlo:n e:n :}
   sx sy xor {: s:n :}
   rhi rlo zhi zlo  s sz = if FMA-SUM else FMA-SUB then
   {: hi:n lo:n flip:n :}
   s flip xor {: neg:n :}
   hi 0<> if hi lo HIGH-TOP e 64 + neg FMA-RESULT exit then
   lo 0= if x y f* z f+ exit then
   lo LOW-TOP e neg FMA-RESULT ;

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

\ a + b as s + t exactly, round to nearest, when a = 0 or |a| >= |b|
\ (Dekker); every call in this file meets that.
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
   t0 fnegate x y FMA  t0 y x FMA  f/ {: z:r :}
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
   x t0 f* {: nh:r :}  x t0 nh fnegate FMA {: nl:r :}
   y nh f- {: dt:r :}  dt nh f+ {: y1:r :}
   y1 y f= if dt nl fnegate FAST-TWO-SUM exit then
   dt  y y1 f-  nl f-  FAST-TWO-SUM ;

\ atan((nh + nl)/(dh + dl)) as zh + zl.
: SECOND-RATIO ( r r r r -- r r ) {: nh:r nl:r dh:r dl:r :}
   1.0 dh f/ {: rdh:r :}
   nh rdh f* {: zh:r :}
   zh zh f* {: z2:r :}
   dh zh fnegate nh FMA  nl  nh rdh f* dl f*  f-  f+  rdh f* {: zl:r :}
   zh  zl  zh z2 f* z2 SECOND-POLY f*  f+ ;

\ FIRST-STAGE's answer from the double-double ratio and SECOND-POLY, under the
\ header's second bound.
: SECOND-STAGE ( r r r r r r -- r bool ) {: fh:r fl:r x:r y:r t0:r sgn:r :}
   y t0 f* {: dp:r :}
   x dp FAST-TWO-SUM {: dh:r de:r :}
   y t0 dp fnegate FMA de f+ {: dl:r :}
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
   n 2 * 1- s>f fnegate unit  m 2046 big EXPONENT-FIELD - POW2 f*  FMA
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
   q fnegate big m FMA big f/ {: l:r :}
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

\ Lower and upper bounds of w, w^2, a Horner sum, a product or quotient, pi/4
\ and phi.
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
\ No boundary lies in a unit: 126 bits or more, g > 1075 for a subnormal phi.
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

public

\ The angle of (x, y) from the positive x axis in [-PI, PI], y first, correctly
\ rounded; zeros as C Annex F. A NaN or infinite argument throws E-DOMAIN.
: ATAN2 ( r r -- r ) {: y:r x:r :}
   y FINITE? x FINITE? and 0= if E-DOMAIN throw then
   y IEEE754:F64>BITS 0< {: y-neg:bool :}
   y f0= if
      x IEEE754:F64>BITS 0< 0= if y exit then
      y-neg if PI fnegate exit then
      PI exit
   then
   x f0= if y-neg if PIO2-HI fnegate exit then PIO2-HI exit then
   y x ATAN2-FINITE ;

\ x * 2^n, exact whenever the result is a normal number or an exact subnormal;
\ a result in the subnormal range rounds once in the final step. Overflow throws
\ E-OUTPUT, underflow returns signed zero, and a nonfinite x throws E-DOMAIN.
: LDEXP ( r n -- r ) {: x:r n:n :}
   x FINITE? 0= if E-DOMAIN throw then
   x f0= n 0= or if x exit then
   n LDEXP-MAX min LDEXP-MIN max {: k:n :}
   x k LDEXP-STEPS FRESULT ;

private

\ The next representable nonnegative value is an outward bound after one
\ rounded positive operation. Keep exact zero operands exact, but advance a
\ nonzero product or quotient even when it rounded all the way to zero.
: NEXT-UP ( r -- r )
   IEEE754:F64>BITS 1+ IEEE754:BITS>F64 FRESULT ;

: UP-ADD ( r r -- r ) {: a:r b:r :}
   a f0= if b exit then
   b f0= if a exit then
   a b f+ FRESULT NEXT-UP ;

: UP-MUL ( r r -- r ) {: a:r b:r :}
   a f0= b f0= or if 0.0 exit then
   a b f* FRESULT NEXT-UP ;

: UP-DIV ( r r -- r ) {: a:r b:r :}
   a f0= if 0.0 exit then
   a b f/ FRESULT NEXT-UP ;

\ Spacing at |x|, including eta at zero and throughout the subnormal range.
\ At an exact binade edge the spacing below may be smaller; this choice is
\ conservative on either side and for either sign.
: SPACING ( r -- r )
   ABS-BITS 52 rshift {: exponent:n :}
   exponent 0= if 1 IEEE754:BITS>F64 exit then
   1.0 exponent 1075 - LDEXP ;

\ One rounded operation is within half an output spacing for normal results.
\ Half eta is not representable, so use eta at zero and the first binade.
: ROUND-BOUND ( r -- r ) {: x:r :}
   x ABS-BITS 52 rshift 1 <= if 1 IEEE754:BITS>F64 exit then
   x SPACING 0.5 f* ;

: TRIG-BOUND ( r -- r ) SPACING 4.0 f* ;

\ The *-BOUND words and DEG>RAD return the plain binary64 result plus an
\ absolute error bound whose every term rounds outward, so a bound can be
\ conservative and can overflow (E-OUTPUT) where a tighter one would fit.
\ Their inputs are finite and their absolute errors nonnegative.
: BOUND-INPUTS ( r r r r -- )
   {: a:r ea:r b:r eb:r :}
   a FINITE? b FINITE? and
   ea FINITE? and eb FINITE? and
   ea 0.0 f< 0= and eb 0.0 f< 0= and
      0= if E-DOMAIN throw then ;

public

\ Carry absolute input errors through one binary64 operation. Positive bound
\ arithmetic rounds outward; ROUND-BOUND also covers subnormal underflow.
: ADD-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a ea b eb BOUND-INPUTS
   a b f+ FRESULT {: result:r :}
   result ea eb UP-ADD result ROUND-BOUND UP-ADD ;

: SUB-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a ea b eb BOUND-INPUTS
   a b f- FRESULT {: result:r :}
   result ea eb UP-ADD result ROUND-BOUND UP-ADD ;

: MUL-BOUND ( r r r r -- r r )
   {: a:r ea:r b:r eb:r :}
   a ea b eb BOUND-INPUTS
   a b f* FRESULT {: result:r :}
   result
   a fabs eb UP-MUL b fabs ea UP-MUL UP-ADD
   ea eb UP-MUL UP-ADD
   result ROUND-BOUND UP-ADD ;

\ Preserve the actual multiply-then-divide value, with an outward bound on
\ conversion from binary64 degrees to ideal radians. PI's constant error is
\ bounded by half its spacing, 2^-52.
: DEG>RAD ( r -- r r ) {: degrees:r :}
   degrees FINITE? 0= if E-DOMAIN throw then
   degrees f0= if 0.0 0.0 exit then
   degrees PI f* FRESULT {: product:r :}
   product 180.0 f/ FRESULT {: radians:r :}
   radians
   product ROUND-BOUND
   degrees fabs 1.0 -52 LDEXP UP-MUL UP-ADD
   180.0 UP-DIV
   radians ROUND-BOUND UP-ADD ;

\ SIN/COS stay the source of the returned values. Their one-ulp contract,
\ including argument reduction, costs at most four output spacings relative
\ to the exact real function. Sine and cosine are 1-Lipschitz, so the input
\ error adds directly to each evaluation bound.
: SINCOS-BOUND ( r r -- r r r r ) {: radians:r input-error:r :}
   radians TRIG-DOMAIN
   input-error FINITE? 0= input-error 0.0 f< or if E-DOMAIN throw then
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

\ SINCOS-BOUND for an angle stated in degrees, with an absolute input error
\ in degrees: the cosine, the sine, and an outward bound on each one's error
\ against the exact functions of the stated degrees. Nonfinite degrees, or a
\ negative or nonfinite input error, is E-DOMAIN.
\ Where DEG-REDUCE's s is 0 in radians, each value is exactly 1, 0 or -1,
\ every zero +0.0, and each bound DEG>RAD's bound of |s| plus the input
\ error in radians, which is the input error alone at s = 0. Otherwise each
\ bound adds outward TRIG-BOUND of the value, DEG>RAD's bound of |s| and the
\ input error in radians.
\ Where 90 - x is exact, cos x and sin(90 - x) give the same bits; sin(-x) is
\ -sin x, and the four quarters of one s give the same magnitudes.
: SINCOS-DEG-BOUND ( r r -- r r r r ) {: degrees:r input-error:r :}
   degrees FINITE? 0= if E-DOMAIN throw then
   input-error FINITE? 0= input-error 0.0 f< or if E-DOMAIN throw then
   input-error DEG>RAD UP-ADD {: slack:r :}
   degrees DEG-REDUCE {: s:r q:n :}
   s DEG-SINCOS q ROTATE {: c:r sn:r ec:r es:r :}
   c  degrees f0< if sn MINUS else sn then
   ec slack UP-ADD  es slack UP-ADD ;

;package
