\ fmath.f - integer roots, rounded integer quotients, greatest common divisors
\ and transcendental floats in checked Habu, without libm or a new engine
\ primitive. SIN and COS carry fdlibm's kernels and its three-piece pi/2
\ reduction, ACOS is fdlibm's arc cosine and ATAN2 is FreeBSD msun's fdlibm
\ two-argument arc tangent; FLN uses an atanh series and FPOW is exp(exponent *
\ ln(base)): an approximation, not a correctly rounded libm.
\ FMOD divides on integers, as C libraries do: |x| = m * 2^(e-1075) with bit
\ 52 of m set, a subnormal normalised to e < 1. Once per exponent step from
\ x's down to y's, x's significand subtracts y's when it holds it, then
\ doubles; what stays is the exact remainder, on y's exponent.
\ fdlibm's atan (s_atan.c) and atan2 (e_atan2.c). atan t = t - t^3 P(t^2) for
\ |t| < 0.4375; past it, atan t = atan c + atan((t - c)/(1 + t c)) for c of
\ 1/2, 1 or 3/2, or c = infinity, where the reduced argument is -1/t. Each
\ atan c is a hi and lo pair. atan2 y x = atan(y/x) for x > 0 and
\ +-(pi - atan|y/x|) for x < 0, PI-LO carrying pi's tail.
\ Errors: E-DOMAIN, E-OUTPUT. Sampled accuracy: FLN-ACC. Error bounds:
\ BOUND-INPUTS.
\ STORAGE CLASS. CALLER-OWNED: pure functions over stack values; no module state.

require src/lib/error.f
require src/lib/ieee754.f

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

: PI-LO ( -- r ) $3CA1A62633145C07 TRIG-BITS ;   \ pi - PI
: ATAN-T0  ( -- r ) $3FD555555555550D TRIG-BITS ;
: ATAN-T1  ( -- r ) $BFC999999998EBC4 TRIG-BITS ;
: ATAN-T2  ( -- r ) $3FC24924920083FF TRIG-BITS ;
: ATAN-T3  ( -- r ) $BFBC71C6FE231671 TRIG-BITS ;
: ATAN-T4  ( -- r ) $3FB745CDC54C206E TRIG-BITS ;
: ATAN-T5  ( -- r ) $BFB3B0F2AF749A6D TRIG-BITS ;
: ATAN-T6  ( -- r ) $3FB10D66A0D03D51 TRIG-BITS ;
: ATAN-T7  ( -- r ) $BFADDE2D52DEFD9A TRIG-BITS ;
: ATAN-T8  ( -- r ) $3FA97B4B24760DEB TRIG-BITS ;
: ATAN-T9  ( -- r ) $BFA2B4442C6A6C2F TRIG-BITS ;
: ATAN-T10 ( -- r ) $3F90AD3AE322DA11 TRIG-BITS ;

$4410000000000000 constant ATAN-HUGE-BITS  \ at or above: |t| >= 2^66, +-pi/2
$3FDC000000000000 constant ATAN-SMALL-BITS \ below: |t| < 0.4375, unreduced
$3FE6000000000000 constant ATAN-HALF-BITS  \ below: |t| < 0.6875, c = 1/2
$3FF3000000000000 constant ATAN-ONE-BITS   \ below: |t| < 1.1875, c = 1
$4003800000000000 constant ATAN-WIDE-BITS  \ below: |t| < 2.4375, c = 3/2

\ t^2 P(t^2), split into odd and even halves in w = t^4 as fdlibm sums them.
: ATAN-SUM ( r -- r ) {: t:r :}
   t t f* {: z:r :}  z z f* {: w:r :}
   ATAN-T10 w f* ATAN-T8 f+ w f* ATAN-T6 f+ w f* ATAN-T4 f+ w f* ATAN-T2 f+
      w f* ATAN-T0 f+ z f* {: odd:r :}
   ATAN-T9 w f* ATAN-T7 f+ w f* ATAN-T5 f+ w f* ATAN-T3 f+ w f* ATAN-T1 f+ w f*
   odd swap f+ ;

\ 0.4375 <= a < 2^66: the reduced argument and atan c's hi and lo.
: ATAN-REDUCE ( r -- r r r ) {: a:r :}
   a ABS-BITS ATAN-HALF-BITS < if
      2.0 a f* 1.0 f-  2.0 a f+  f/
      $3FDDAC670561BB4F TRIG-BITS $3C7A2B7F222F65E2 TRIG-BITS exit
   then
   a ABS-BITS ATAN-ONE-BITS < if
      a 1.0 f-  a 1.0 f+  f/
      $3FE921FB54442D18 TRIG-BITS $3C81A62633145C07 TRIG-BITS exit
   then
   a ABS-BITS ATAN-WIDE-BITS < if
      a 1.5 f-  1.0 1.5 a f* f+  f/
      $3FEF730BD281F69B TRIG-BITS $3C7007887AF0CBBD TRIG-BITS exit
   then
   -1.0 a f/  PIO2-HI PIO2-LO ;

\ atan t for a finite t.
: ATAN-KERNEL ( r -- r ) {: t:r :}
   t ABS-BITS ATAN-HUGE-BITS >= if
      PIO2-HI PIO2-LO f+  t f0< if fnegate then exit
   then
   t ABS-BITS ATAN-SMALL-BITS < if
      t ABS-BITS TINY-BITS < if t exit then
      t  t t ATAN-SUM f*  f- exit
   then
   t fabs ATAN-REDUCE {: u:r hi:r lo:r :}
   hi  u ATAN-SUM u f* lo f- u f-  f- {: z:r :}
   t f0< if z fnegate exit then
   z ;

\ fdlibm's k: the difference of y's and x's high words, shifted right 20 bits
\ with the sign: log2|y/x| give or take one when y and x are normal.
: EXPONENT-GAP ( r r -- n ) {: y:r x:r :}
   y ABS-BITS 32 rshift  x ABS-BITS 32 rshift -  $100000 FLOOR/ ;

public

\ The angle of the point (x, y) from the positive x axis, in radians, in
\ [-PI, PI], bit for bit FreeBSD msun's fdlibm atan2 (e_atan2.c), y given
\ first. A NaN or infinite argument throws E-DOMAIN.
: ATAN2 ( r r -- r ) {: y:r x:r :}
   y FINITE? x FINITE? and 0= if E-DOMAIN throw then
   x 1.0 f= if y ATAN-KERNEL exit then
   y IEEE754:F64>BITS 0< {: y-neg:bool :}
   y f0= if
      x IEEE754:F64>BITS 0< 0= if y exit then
      y-neg if PI fnegate exit then
      PI exit
   then
   x f0= if y-neg if PIO2-HI fnegate exit then PIO2-HI exit then
   y x EXPONENT-GAP {: k:n :}
   k 60 > if
      PIO2-HI 0.5 PI-LO f* f+  y-neg if fnegate then exit
   then
   x f0< k -60 < and if 0.0 else y x f/ fabs ATAN-KERNEL then {: z:r :}
   x f0< 0= if y-neg if z fnegate exit then z exit then
   y-neg if z PI-LO f- PI f- exit then
   PI  z PI-LO f-  f- ;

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
