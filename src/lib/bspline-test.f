\ bspline-test.f - B-splines against exact references.
\ Bezier curves of degree 1 to 5 over integer points, rational ones with
\ weights in halves, at t = k/16, and of degree 30 at t = 1/2: each
\ coordinate's first two poles are of opposite signs or include 0, so no
\ origin is subtracted, and every product and sum of the Bernstein closed
\ form and of de Boor's algorithm is exact, so the point, and for a
\ rational curve the quotient rule's roundings, agree bit for bit. A
\ rational quadratic circle at height 5, clamped and periodic, and a
\ rational surface in the plane z = 5: z is 5
\ and its derivatives' z 0 exactly, and the circle's |C|^2 - 1 and
\ C . C'/|C'| lie within the bounds derived at RADIUS-ULPS. A clamped curve
\ ends exactly on its end pole. Random splines from
\ test/fixtures/bspline/cases.f, whose values cases.py computes in exact
\ rationals and rounds once, each coordinate within the bounds derived at
\ POINT-TOL. The splines THROUGH makes meet their points, their second
\ derivative 0 at the ends, and points on a line give the line, within
\ FIT-TOL. The pieces of a curve, clamped, unclamped or rational, from
\ its start, to its end or between two parameters, cut at knots or between
\ them, agree with it within PIECE-TOL and hold no cells past their own;
\ the piece over its whole range is its own bytes. A curve split in two,
\ clamped, unclamped or rational, at a knot or between, agrees with its
\ pieces within PIECE-TOL. The nearest point
\ of a cubic and of the circle to a point on them, off them along a normal
\ and beyond an end along its tangent, and of a path of lines to points
\ with three local nearest points and to one nearest its corner. The
\ nearest point of surfaces against exact values: a plane, a bilinear
\ patch and a bicubic plane of 3 by 3 spans, to points over them, on them
\ and beyond an edge or a corner; a saddle to points over and under its
\ saddle point, nearest elsewhere, and above it, nearest at two edges;
\ a rational cylinder, clamped and periodic, from outside and inside,
\ and on its seam; two swept cubics whose nearest point a descent from
\ sampled minima missed, against CURVE-NEAREST; a quarter disc on and
\ above its collapsed edge, which only the floor's descents reach, over
\ it and beyond its rim; and a sheared square whose nearest point lies
\ on an edge past which Newton's step from the middle overshoots. These
\ catch a wrong scale on the jet's second derivatives (DE-BOOR2's
\ p (p - 1)), not every wrong one: convexity comes from each piece's own
\ bounds, so the second derivatives only steer the descent's Newton
\ steps and set its decrement, and a wrong one moves the descent's end
\ only within the flat bottom of d2, which these see where the move
\ passes NEAR-TOL; no public word shows them. Whether
\ curves turn within a radius: a rational quarter circle of radius 10 on
\ each side, and scaled by 2^200, a line, a cubic with an inflection about
\ its least radii, a cusp and a stop where the derivative is 0, a
\ narrow peak evenly spaced samples miss, and parabolas of degree 64 and
\ 120 about their least radius. Span bounds against the true
\ maxima: a line, the rational quarter circle and a quarter cylinder and
\ sphere octant in closed form, a two-span cubic and a bilinear and
\ two-span bicubic patch by five-point differences of CURVE-AT's and
\ SURFACE-AT's derivatives. Each bound lies at or above its maximum and
\ within the slack its test states: under 1.13 times it for a net that
\ is not rational, the quotient rule's 1.84 to 6.23 for a rational one,
\ and 10 for the cylinder's S_uv, which is 0. Where lines cross curves,
\ against exact values: cubics crossed once and three times, touched at a
\ turn a binary64 holds and at one none does, missed 2^-20 under a turn
\ and crossed twice 2^-20 over it; a cubic crossed at its inner knot and
\ met at both ends, and one touched at its inner knot; a polyline broken
\ at a knot repeated twice, missed; a quadratic with poles near 2^1023
\ touched; a polyline with a span on a line within rounding, and one
\ crossing it at a vertex on it within rounding; the rational circle
\ crossed twice, met at knots, clamped and periodic, and touched beside
\ its seam, periodic. Each rejection by its code.
require src/lib/test/assert.f
require src/lib/bspline.f
require src/lib/fmath.f
require src/lib/heap.f
require src/lib/ieee754.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/vector.f
require test/fixtures/bspline/cases.f

package BSPLINE-TEST

256 SPAN-CELLS: KNOTS-U
64 SPAN-CELLS: KNOTS-V
1024 SPAN-CELLS: POINTS
512 SPAN-CELLS: WEIGHTS
TYPED-VARIABLE KU BSPLINE:knots
TYPED-VARIABLE KV BSPLINE:knots
TYPED-VARIABLE NT BSPLINE:net
12 SPAN-CELLS: CURVE-POINTS
TYPED-VARIABLE CN BSPLINE:net

\ The first n cells of a buffer, as a str.
: PREFIX ( SPAN:span<n> n -- str )
   {: s n:n :}
   s SPAN:BYTES n cells SPAN:TAKE SPAN:$ ;
: PUT ( r SPAN:span<n> n -- )
   {: x:r s k:n :}
   x IEEE754:F64>BITS s k SPAN:CELL! ;
: BITS ( n -- r ) IEEE754:BITS>F64 ;
: INF ( -- r ) $7FF0000000000000 BITS ;
: EMPTY ( -- str ) WEIGHTS 0 PREFIX ;

\ Whether got lies within tol of want, else a failure naming both's bits.
: NEAR ( r r r -- )
   {: got:r want:r tol:r :}
   T-NEXT
   got want f- fabs tol f<= if exit then
   T-FAIL
   s" assert: expected " type want IEEE754:F64>BITS FMT:.INT
   s"  got " type got IEEE754:F64>BITS FMT:.INT cr ;

: SAME ( r r -- )
   {: got:r want:r :}
   got IEEE754:F64>BITS want IEEE754:F64>BITS T= ;

\ KU and NT's curve at t and at w agree bit for bit.
: SAME-AT ( r r -- )
   {: t:r w:r :}
   KU NT t BSPLINE:CURVE-AT {: x:r y:r z:r dx:r dy:r dz:r :}
   KU NT w BSPLINE:CURVE-AT {: wx:r wy:r wz:r wdx:r wdy:r wdz:r :}
   x wx SAME y wy SAME z wz SAME
   dx wdx SAME dy wdy SAME dz wdz SAME ;

\ ---- Bezier curves against the Bernstein closed form

: CHOOSE ( n n -- n )
   {: p:n k:n :}
   1  k 0 ?do p i - * i 1+ / loop ;

\ Bernstein basis i of degree p at t.
: BERN ( n n r -- r )
   {: p:n k:n t:r :}
   p k CHOOSE s>f
   k 0 ?do t f* loop
   p k - 0 ?do 1.0 t f- f* loop ;

\ Pole i's coordinate c, and its weight, in halves.
: COORD ( n n -- r )
   {: k:n c:n :}
   c 0 = if k k * 1- s>f exit then
   c 1 = if 1 k 2 * - s>f exit then
   k 7 * 5 mod 2 - s>f ;
: WEIGHT ( n -- r ) 3 mod s>f 2.0 f/ 1.0 f+ ;

\ Homogeneous coordinate c of pole i: w x, w y, w z, w, or x y z 1.
: HOM ( n n bool -- r )
   {: k:n c:n rat:bool :}
   rat if k WEIGHT else 1.0 then {: w:r :}
   c 3 = if w exit then
   k c COORD w f* ;

: BEZIER! ( n -- )
   {: p:n :}
   p 1+ 0 ?do 0.0 KNOTS-U i PUT  1.0 KNOTS-U p 1+ i + PUT loop
   p 1+ 0 ?do
      3 0 ?do j i COORD POINTS j 3 * i + PUT loop
      i WEIGHT WEIGHTS i PUT
   loop
   KNOTS-U p 1+ 2 * PREFIX p false KU BSPLINE:KNOTS! ;

\ The closed form's A_c and A'_c at t.
: SUM ( n n bool r -- r )
   {: p:n c:n rat:bool t:r :}
   0.0 p 1+ 0 ?do p i t BERN i c rat HOM f* f+ loop ;
: SLOPE ( n n bool r -- r )
   {: p:n c:n rat:bool t:r :}
   0.0 p 0 ?do
      p 1- i t BERN  i 1+ c rat HOM i c rat HOM f-  f* f+
   loop p s>f f* ;

\ Coordinate c's point and derivative by the closed form.
: CLOSED ( n n bool r -- r r )
   {: p:n c:n rat:bool t:r :}
   p c rat t SUM {: a:r :}  p c rat t SLOPE {: da:r :}
   rat 0= if a da exit then
   p 3 rat t SUM {: w:r :}  p 3 rat t SLOPE {: dw:r :}
   a w f/ {: x:r :}
   x  da dw x f* f- w f/ ;

: BEZIER-AT ( n bool r -- )
   {: p:n rat:bool t:r :}
   POINTS p 1+ 3 * PREFIX
   rat if WEIGHTS p 1+ PREFIX else EMPTY then NT BSPLINE:NET!
   KU NT t BSPLINE:CURVE-AT
   {: x:r y:r z:r dx:r dy:r dz:r :}
   p 0 rat t CLOSED {: wx:r wdx:r :}
   p 1 rat t CLOSED {: wy:r wdy:r :}
   p 2 rat t CLOSED {: wz:r wdz:r :}
   x wx SAME y wy SAME z wz SAME
   dx wdx SAME dy wdy SAME dz wdz SAME ;

: BEZIERS ( -- )
   6 1 ?do
      i BEZIER!
      17 0 ?do
         j false i s>f 16.0 f/ BEZIER-AT
         j true i s>f 16.0 f/ BEZIER-AT
      loop
   loop ;

\ At t = 1/2 a term is C(30, i) 2^-30 times a coordinate in halves: under
\ 2^53 units of 2^-31, as every sum and de Boor step is.
: HIGH-DEGREE ( -- )
   30 BEZIER!  30 false 0.5 BEZIER-AT  30 true 0.5 BEZIER-AT ;

\ At t = 1 every step has a = 1, and 3.7 + 1 (0.1 - 3.7) rounds to
\ 0.10000000000000009: x is the end pole 0.1 only when anchored at it.
: END-POLE ( -- )
   4 0 ?do 0.0 KNOTS-U i PUT  1.0 KNOTS-U i 4 + PUT loop
   KNOTS-U 8 PREFIX 3 false KU BSPLINE:KNOTS!
   12 0 ?do 0.0 POINTS i PUT loop
   1.0 POINTS 3 PUT  3.7 POINTS 6 PUT  0.1 POINTS 9 PUT
   POINTS 12 PREFIX EMPTY NT BSPLINE:NET!
   KU NT 1.0 BSPLINE:CURVE-AT 2drop drop
   {: x:r y:r z:r :}  x 0.1 SAME  y 0.0 SAME  z 0.0 SAME ;

\ ---- the rational quadratic circle

\ Bounds in units of 2^-52, u = 2^-53. The weighted poles are exact, and
\ each de Boor step x + a (y - x), a <= 1/2, on values of at most 1 adds at
\ most 5u, so after two levels A and W lie within 10u. W >= 1/2 +
\ sqrt(2)/4 > 0.853, so each coordinate of C lies within 24.5u, and
\ |C|^2 - 1 within 2 sqrt(2) 24.5u + 2u < 72u. The derivative 2 (d1 - d0)
\ lies within 24u, so C' within 80u, and as |C'| >= sqrt(2), C . C'/|C'|
\ lies within 24.5 sqrt(2) u + 80u + 3u < 120u.
36 constant RADIUS-ULPS
60 constant ORTHO-ULPS
: ULP1 ( -- r ) $3CB0000000000000 BITS ;          \ 2^-52
: HALF-ROOT2 ( -- r ) $3FE6A09E667F3BCD BITS ;    \ sqrt(2)/2 rounded

\ Pole i of the square around the unit circle, from (1, 0) round to (1, -1).
: CORNER ( n -- r r )
   8 mod {: k:n :}
   k 0 = if 1.0 0.0 exit then   k 1 = if 1.0 1.0 exit then
   k 2 = if 0.0 1.0 exit then   k 3 = if -1.0 1.0 exit then
   k 4 = if -1.0 0.0 exit then  k 5 = if -1.0 -1.0 exit then
   k 6 = if 0.0 -1.0 exit then  1.0 -1.0 ;

\ The 9 poles of the square at height 5 into NT.
: SQUARE! ( -- )
   9 0 ?do
      i CORNER {: x:r y:r :}
      x POINTS i 3 * PUT  y POINTS i 3 * 1+ PUT  5.0 POINTS i 3 * 2 + PUT
      i 2 mod 0= if 1.0 else HALF-ROOT2 then WEIGHTS i PUT
   loop
   POINTS 27 PREFIX WEIGHTS 9 PREFIX NT BSPLINE:NET! ;

\ Knots 0 0 1 1 2 2 3 3 4 4 from cell at on.
: DOUBLES! ( n -- )
   {: at:n :}
   5 0 ?do i s>f KNOTS-U at i 2 * + PUT  i s>f KNOTS-U at i 2 * + 1+ PUT loop ;

\ The circle at t.
: ON-CIRCLE ( r -- )
   {: t:r :}
   KU NT t BSPLINE:CURVE-AT
   {: x:r y:r z:r dx:r dy:r dz:r :}
   z 5.0 SAME  dz f0= TTRUE
   x x f* y y f* f+ 1.0 f-  0.0  RADIUS-ULPS s>f ULP1 f*  NEAR
   dx dx f* dy dy f* f+ fsqrt {: speed:r :}
   x dx f* y dy f* f+ speed f/  0.0  ORTHO-ULPS s>f ULP1 f*  NEAR ;
\ Periodic over [0, 4]: 1e20, a whole number of periods, is 0 exactly.
: CIRCLES ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 false KU BSPLINE:KNOTS!
   SQUARE!  4097 0 ?do i s>f 1024.0 f/ ON-CIRCLE loop
   KNOTS-U 12 PREFIX 2 true KU BSPLINE:KNOTS!
   -2.5 ON-CIRCLE  13.75 ON-CIRCLE
   $4415AF1D78B58C40 BITS 0.0 SAME-AT ;

\ The circle's square at radius 1 and 2 and height 5 as the two rows of a
\ rational degree (2, 1) surface over KU's circle knots.
: FLAT! ( -- )
   0.0 KNOTS-V 0 PUT 0.0 KNOTS-V 1 PUT 1.0 KNOTS-V 2 PUT 1.0 KNOTS-V 3 PUT
   KNOTS-V 4 PREFIX 1 false KV BSPLINE:KNOTS!
   18 0 ?do
      i 1 rshift CORNER {: x:r y:r :}  i 2 mod 1+ s>f {: k:r :}
      x k f* POINTS i 3 * PUT  y k f* POINTS i 3 * 1+ PUT
      5.0 POINTS i 3 * 2 + PUT
      i 1 rshift 2 mod 0= if 1.0 else HALF-ROOT2 then WEIGHTS i PUT
   loop
   POINTS 54 PREFIX WEIGHTS 18 PREFIX NT BSPLINE:NET! ;

\ The surface lies in z = 5: z is 5 and z_u, z_v 0 exactly.
: FLAT ( -- )
   FLAT!
   65 0 ?do 3 0 ?do
      KU KV NT j s>f 16.0 f/ i s>f 2.0 f/ BSPLINE:SURFACE-AT
      {: x:r y:r z:r xu:r yu:r zu:r xv:r yv:r zv:r :}
      z 5.0 SAME  zu f0= TTRUE  zv f0= TTRUE
   loop loop ;

\ Degree 1, periodic over [0.1, 0.7]: 18.7 moves to 0.1 only after the
\ step one period down, else to 0.7 and its left derivative.
: SEAM ( -- )
   0.0 KNOTS-U 0 PUT  0.1 KNOTS-U 1 PUT  0.3 KNOTS-U 2 PUT
   0.5 KNOTS-U 3 PUT  0.7 KNOTS-U 4 PUT  0.8 KNOTS-U 5 PUT
   KNOTS-U 6 PREFIX 1 true KU BSPLINE:KNOTS!
   12 0 ?do 0.0 POINTS i PUT loop
   1.0 POINTS 3 PUT  2.0 POINTS 7 PUT
   POINTS 12 PREFIX EMPTY NT BSPLINE:NET!
   18.7 0.1 SAME-AT ;

\ ---- random splines against exact rationals

\ Bounds, u = 2^-53, M the largest point coordinate, R the largest weight
\ over the smallest, P the degree (p_u + p_v for a surface), s = p/h of a
\ derivative's direction, h its smallest nonzero knot gap, V = M max w.
\ Weighting a pole rounds once, by at most uV. A de Boor level on values
\ of at most V keeps the error it is given, its multipliers in [0, 1], and
\ adds at most 5uV; its last level's derivative from inputs within e lies
\ within s (2e + 6uV). So A lies within (5P + 1)uV and A' within 10PuVs;
\ W, from exact weights, within 5Pu max w and W' within 10Psu max w. The
\ point A/W plus the origin lies within ((10P + 1)R + 2)uM, and
\ (A' - W' C)/W, |W'| <= s max w, within ((10P + 1)R + 20P + 8)RuMs.
: U ( -- r ) $3CA0000000000000 BITS ;             \ 2^-53

\ The point's bound and a derivative's, um = uM, r = R, d = P.
: POINT-TOL ( r r n -- r )
   {: um:r r:r d:n :}
   d 10 * 1+ s>f r f* 2.0 f+ um f* ;
: SLOPE-TOL ( r r n r -- r )
   {: um:r r:r d:n s:r :}
   d 10 * 1+ s>f r f*  d 20 * 8 + s>f f+  r f* um f* s f* ;

variable AT
: NEXT ( -- n ) BSPLINE-CASES:STREAM AT @ cells + @  1 AT +! ;
: NEXT-BITS ( -- r ) NEXT BITS ;

\ c values of the stream over div into s's first cells.
: READ ( SPAN:span<n> n n -- str )
   {: s c:n div:n :}
   c 0 ?do NEXT s>f div s>f f/ s i PUT loop
   s c PREFIX ;

CAST: >REALS ( ^u8 -- ^r )
: CELL ( str n -- r ) cells swap STR:DATA >REALS + @ ;

\ The largest |x| of s's cells.
: LARGEST ( str -- r )
   {: s:str :}
   0.0 s STR:LEN 1 cells / 0 ?do s i CELL fabs FMATH:FMAX loop ;

\ The smallest nonzero gap between neighbouring knots.
: GAP ( str -- r )
   {: s:str :}
   INF s STR:LEN 1 cells / 1 ?do
      s i CELL s i 1- CELL f- {: g:r :}
      g 0.0 f> if g FMATH:FMIN then
   loop ;

\ The bounds' s = p/h of knots ks of degree p.
: STEP ( str n -- r )
   {: ks:str p:n :}
   p s>f ks GAP f/ ;

\ The largest weight over the smallest, 1 for none.
: SPREAD ( str -- r )
   {: s:str :}
   s STR:LEN 0= if 1.0 exit then
   INF s STR:LEN 1 cells / 0 ?do s i CELL FMATH:FMIN loop
   s LARGEST swap f/ ;

\ Each of three coordinates within tol.
: NEAR3 ( r r r r -- )
   {: x:r y:r z:r tol:r :}
   x NEXT-BITS tol NEAR y NEXT-BITS tol NEAR z NEXT-BITS tol NEAR ;

: CURVE-CASE ( -- )
   NEXT drop
   NEXT NEXT 0<> NEXT 0<> NEXT NEXT {: p:n per:bool rat:bool c:n n:n :}
   KNOTS-U c 1 READ {: ks:str :}
   ks p per KU BSPLINE:KNOTS!
   KU BSPLINE:POLES n T=
   POINTS n 3 * 1 READ {: ps:str :}
   rat if WEIGHTS n 4 READ else EMPTY then {: ws:str :}
   ps ws NT BSPLINE:NET!
   ps LARGEST U f*  ws SPREAD {: um:r r:r :}
   um r p POINT-TOL {: tol:r :}
   um r p ks p STEP SLOPE-TOL {: dtol:r :}
   NEXT 0 ?do
      KU NT NEXT s>f 1024.0 f/ BSPLINE:CURVE-AT
      {: x:r y:r z:r dx:r dy:r dz:r :}
      x y z tol NEAR3  dx dy dz dtol NEAR3
   loop ;

: SURFACE-CASE ( -- )
   NEXT NEXT NEXT 0<> NEXT 0<> NEXT 0<>
   {: pu:n pv:n uper:bool vper:bool rat:bool :}
   NEXT NEXT NEXT NEXT {: cu:n cv:n nu:n nv:n :}
   KNOTS-U cu 1 READ {: kus:str :}  KNOTS-V cv 1 READ {: kvs:str :}
   kus pu uper KU BSPLINE:KNOTS!  kvs pv vper KV BSPLINE:KNOTS!
   POINTS nu nv * 3 * 1 READ {: ps:str :}
   rat if WEIGHTS nu nv * 4 READ else EMPTY then {: ws:str :}
   ps ws NT BSPLINE:NET!
   ps LARGEST U f*  ws SPREAD  pu pv + {: um:r r:r d:n :}
   um r d POINT-TOL {: tol:r :}
   um r d kus pu STEP SLOPE-TOL {: utol:r :}
   um r d kvs pv STEP SLOPE-TOL {: vtol:r :}
   NEXT 0 ?do
      KU KV NT NEXT s>f 1024.0 f/ NEXT s>f 1024.0 f/ BSPLINE:SURFACE-AT
      {: x:r y:r z:r xu:r yu:r zu:r xv:r yv:r zv:r :}
      x y z tol NEAR3  xu yu zu utol NEAR3  xv yv zv vtol NEAR3
   loop ;

: RANDOM ( -- )
   0 AT !
   NEXT 0 ?do CURVE-CASE loop
   NEXT 0 ?do SURFACE-CASE loop
   AT @ BSPLINE-CASES:STREAM-CELLS T= ;

\ ---- splines through points

TYPED-VARIABLE KNOT-VEC ^VEC:vector<u8>
TYPED-VARIABLE POLE-VEC ^VEC:vector<u8>

: FIT-TOL ( -- r ) 1.0 -44 FMATH:LDEXP ;   \ 8 ulps at 32

\ Appends the spline through POINTS' first n cells to the two vectors.
: THREAD ( n -- )
   POINTS swap PREFIX KNOT-VEC @ POLE-VEC @ BSPLINE:THROUGH ;

: KNOT ( n -- r ) {: k:n :} KNOT-VEC @ VEC:BYTES k CELL ;
: POLE ( n n -- r ) {: k:n c:n :} POLE-VEC @ VEC:BYTES k 3 * c + CELL ;
: GIVEN ( n n -- r ) {: k:n c:n :} POINTS SPAN:BYTES SPAN:$ k 3 * c + CELL ;

\ The spline through POINTS' first c points alone in the vectors, KU and NT.
: FITTED ( n -- )
   {: c:n :}
   KNOT-VEC @ 0 VEC:RESIZE  POLE-VEC @ 0 VEC:RESIZE  c 3 * THREAD
   KNOT-VEC @ VEC:COUNT c 6 + cells T=
   POLE-VEC @ VEC:COUNT c 2 + 3 * cells T=
   KNOT-VEC @ VEC:BYTES 3 false KU BSPLINE:KNOTS!
   POLE-VEC @ VEC:BYTES EMPTY NT BSPLINE:NET!
   3 0 ?do 0 i POLE 0 i GIVEN SAME  c 1+ i POLE c 1- i GIVEN SAME loop ;

\ The curve at t lies within FIT-TOL of x y z.
: MEETS ( r r r r -- )
   {: t:r wx:r wy:r wz:r :}
   KU NT t BSPLINE:CURVE-AT 2drop drop {: x:r y:r z:r :}
   x wx FIT-TOL NEAR  y wy FIT-TOL NEAR  z wz FIT-TOL NEAR ;

\ Steps of length 3, 1, 6 and 6, so the parameters are exact.
: BENT! ( -- )
   0.0 POINTS 0 PUT   0.0 POINTS 1 PUT   0.0 POINTS 2 PUT
   1.0 POINTS 3 PUT   2.0 POINTS 4 PUT   2.0 POINTS 5 PUT
   1.0 POINTS 6 PUT   1.0 POINTS 7 PUT   2.0 POINTS 8 PUT
   5.0 POINTS 9 PUT   5.0 POINTS 10 PUT  4.0 POINTS 11 PUT
   7.0 POINTS 12 PUT  1.0 POINTS 13 PUT  8.0 POINTS 14 PUT ;

: BENT-KNOTS ( -- )
   4 0 ?do i KNOT 0.0 SAME  i 7 + KNOT 1.0 SAME loop
   4 KNOT 0.1875 SAME  5 KNOT 0.25 SAME  6 KNOT 0.625 SAME ;

\ The derivative's poles are 3 times the poles' steps over their knots'
\ spans: the first two agree, and the last two, when C'' is 0 at the ends.
: NATURAL-ENDS ( -- )
   3 0 ?do
      1 i POLE 0 i POLE f- 0.1875 f/
      2 i POLE 1 i POLE f- 0.25 f/  FIT-TOL 16.0 f* NEAR
      6 i POLE 5 i POLE f- 0.375 f/
      5 i POLE 4 i POLE f- 0.75 f/  FIT-TOL 16.0 f* NEAR
   loop ;

: BENT ( -- )
   BENT! 5 FITTED BENT-KNOTS NATURAL-ENDS
   5 0 ?do i 3 + KNOT  i 0 GIVEN i 1 GIVEN i 2 GIVEN MEETS loop ;

\ The line from (0, 1, -5) to (16, 33, 27) at t.
: ON-LINE ( r -- r r r )
   16.0 f* {: s:r :}
   s  s 2.0 f* 1.0 f+  s 2.0 f* 5.0 f- ;
: LINE-POINT! ( r n -- )
   3 * {: t:r k:n :}
   t ON-LINE POINTS k 2 + PUT POINTS k 1+ PUT POINTS k PUT ;
: ALONG ( n -- )
   FITTED  65 0 ?do i s>f 64.0 f/ dup ON-LINE MEETS loop ;

\ 2 points, then 6 at uneven spacing.
: STRAIGHT ( -- )
   0.0 0 LINE-POINT!  1.0 1 LINE-POINT!  2 ALONG
   0.0625 1 LINE-POINT!  0.1875 2 LINE-POINT!  0.25 3 LINE-POINT!
   0.6875 4 LINE-POINT!  1.0 5 LINE-POINT!  6 ALONG ;

\ Two points 2^-30 apart on a line of length 3, so the inner knots are rounded.
: CLOSE-PAIR ( -- )
   12 0 ?do 0.0 POINTS i PUT loop
   1.0 POINTS 3 PUT  1.0 -30 FMATH:LDEXP 1.0 f+ POINTS 6 PUT
   3.0 POINTS 9 PUT  4 FITTED
   65 0 ?do i s>f 64.0 f/ dup 3.0 f* 0.0 0.0 MEETS loop ;

\ A second spline follows the first, which stays.
: APPENDED ( -- )
   BENT! 5 FITTED 15 THREAD
   KNOT-VEC @ VEC:COUNT 22 cells T=  POLE-VEC @ VEC:COUNT 42 cells T=
   11 0 ?do i KNOT i 11 + KNOT SAME loop
   7 0 ?do 3 0 ?do j i POLE j 7 + i POLE SAME loop loop ;

\ POINTS' first n cells are rejected, and the vectors stay as they were.
: UNFIT ( n -- )
   KNOT-VEC @ VEC:COUNT POLE-VEC @ VEC:COUNT {: n:n nk:n np:n :}
   [: n THREAD ;] BSPLINE:E-POINTS TTHROWSQ
   KNOT-VEC @ VEC:COUNT nk T=  POLE-VEC @ VEC:COUNT np T= ;

: BAD-POINTS ( -- )
   BENT! 5 FITTED
   0 UNFIT  3 UNFIT  14 UNFIT
   INF POINTS 7 PUT 15 UNFIT
   0.0 0.0 f/ POINTS 7 PUT 15 UNFIT
   2.0 POINTS 7 PUT 15 UNFIT ;

: THROUGHS ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES KNOT-VEC !
   HEAP:ALLOCATOR VEC:NEW-BYTES POLE-VEC !
   BENT STRAIGHT CLOSE-PAIR APPENDED BAD-POINTS
   KNOT-VEC @ VEC:DELETE  POLE-VEC @ VEC:DELETE ;

\ ---- rejections

\ Knots 0 0 1 1 for degree 1, two poles at the origin and (1, 1, 1).
: LINE! ( -- )
   0.0 KNOTS-U 0 PUT 0.0 KNOTS-U 1 PUT 1.0 KNOTS-U 2 PUT 1.0 KNOTS-U 3 PUT
   3 0 ?do 0.0 POINTS i PUT 1.0 POINTS i 3 + PUT loop
   1.0 WEIGHTS 0 PUT 1.0 WEIGHTS 1 PUT ;
: LINE ( -- str ) KNOTS-U 4 PREFIX ;
: LINE-NET ( -- ) POINTS 6 PREFIX EMPTY NT BSPLINE:NET! ;
: LINE-AT ( r -- ) {: t:r :} KU NT t BSPLINE:CURVE-AT
   2drop 2drop 2drop ;
: RATIONAL-NET ( -- ) POINTS 6 PREFIX WEIGHTS 2 PREFIX NT BSPLINE:NET! ;

: BAD-DEGREES ( -- )
   [: LINE 0 false KU BSPLINE:KNOTS! ;] BSPLINE:E-DEGREE TTHROWSQ ;

: BAD-KNOTS ( -- )
   0.5 KNOTS-U 2 PUT  0.25 KNOTS-U 3 PUT
   [: LINE 1 false KU BSPLINE:KNOTS! ;] BSPLINE:E-KNOTS TTHROWSQ
   0.0 0.0 f/ KNOTS-U 3 PUT
   [: LINE 1 false KU BSPLINE:KNOTS! ;] BSPLINE:E-KNOTS TTHROWSQ
   0.0 KNOTS-U 2 PUT 0.0 KNOTS-U 3 PUT
   [: LINE 1 false KU BSPLINE:KNOTS! ;] BSPLINE:E-KNOTS TTHROWSQ
   LINE! ;

: BAD-COUNTS ( -- )
   [: KNOTS-U 3 PREFIX 1 false KU BSPLINE:KNOTS! ;]
   BSPLINE:E-KNOT-COUNT TTHROWSQ
   [: KNOTS-U SPAN:BYTES 33 SPAN:TAKE SPAN:$ 1 false KU BSPLINE:KNOTS! ;]
   BSPLINE:E-KNOT-COUNT TTHROWSQ
   [: LINE $3FFFFFFFFFFFFFFF false KU BSPLINE:KNOTS! ;]
   BSPLINE:E-KNOT-COUNT TTHROWSQ ;

\ Points not whole poles, weights of another count, and nets of another
\ count than the knots take.
: BAD-POLES ( -- )
   [: POINTS 5 PREFIX EMPTY NT BSPLINE:NET! ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ
   [: POINTS 6 PREFIX WEIGHTS 1 PREFIX NT BSPLINE:NET! ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ
   POINTS 9 PREFIX EMPTY NT BSPLINE:NET!
   [: 0.5 LINE-AT ;] BSPLINE:E-POLE-COUNT TTHROWSQ
   LINE-NET
   [: KU KU NT 0.5 0.5 BSPLINE:SURFACE-AT
      2drop 2drop 2drop 2drop drop ;] BSPLINE:E-POLE-COUNT TTHROWSQ ;

: BAD-PARAMETERS ( -- )
   [: -0.25 LINE-AT ;] BSPLINE:E-PARAMETER TTHROWSQ
   [: 1.5 LINE-AT ;] BSPLINE:E-PARAMETER TTHROWSQ
   [: 0.0 0.0 f/ LINE-AT ;] BSPLINE:E-PARAMETER TTHROWSQ
   [: LINE 1 true KU BSPLINE:KNOTS! 1.0 0.0 f/ LINE-AT ;]
   BSPLINE:E-PARAMETER TTHROWSQ
   LINE 1 false KU BSPLINE:KNOTS! ;

\ 0, -1 and the smallest subnormal, 2^-1074.
: BAD-WEIGHTS ( -- )
   0.0 WEIGHTS 1 PUT
   [: RATIONAL-NET ;] BSPLINE:E-WEIGHT TTHROWSQ
   -1.0 WEIGHTS 1 PUT
   [: RATIONAL-NET ;] BSPLINE:E-WEIGHT TTHROWSQ
   1 BITS WEIGHTS 1 PUT
   [: RATIONAL-NET ;] BSPLINE:E-WEIGHT TTHROWSQ
   1.0 WEIGHTS 1 PUT ;

\ A rejected KNOTS! leaves the record as it was.
: KEPT ( -- )
   LINE 1 false KU BSPLINE:KNOTS!
   [: KNOTS-U 3 PREFIX 1 false KU BSPLINE:KNOTS! ;] catch drop
   KU BSPLINE:POLES 2 T=
   0.5 LINE-AT ;

: REJECTIONS ( -- )
   LINE! LINE 1 false KU BSPLINE:KNOTS! LINE-NET
   BAD-DEGREES BAD-KNOTS BAD-COUNTS BAD-POLES BAD-PARAMETERS BAD-WEIGHTS
   KEPT ;

\ ---- pieces

TYPED-VARIABLE OUT ^VEC:vector<u8>
TYPED-VARIABLE PK BSPLINE:knots
TYPED-VARIABLE PN BSPLINE:net

\ The piece and the whole are each evaluated within POINT-TOL. A cut
\ itself rounds each insertion's ratios, weight, point factors and
\ coordinates; 16 p R uM allows for the two cuts of a piece on this test's
\ small data and is not a derived bound.
: PIECE-TOL ( r r n -- r )
   {: um:r r:r p:n :}
   um r p POINT-TOL 2.0 f*  p 16 * s>f r f* um f* f+ ;

: SET-KNOT ( r n -- ) {: x:r k:n :} x KNOTS-U k PUT ;

\ n poles from COORD, and their WEIGHTs when rat, into NT, and the tolerance
\ of a piece of degree p.
: POLES! ( n bool n -- r )
   {: n:n rat:bool p:n :}
   n 0 ?do 3 0 ?do j i COORD POINTS j 3 * i + PUT loop
      i WEIGHT WEIGHTS i PUT loop
   POINTS n 3 * PREFIX rat if WEIGHTS n PREFIX else EMPTY then
   {: ps:str ws:str :}
   ps ws NT BSPLINE:NET!
   ps LARGEST U f* ws SPREAD p PIECE-TOL ;

\ The piece in k and n against the whole KU and NT at u, within tol.
: AGREES ( ^BSPLINE:knots ^BSPLINE:net r r -- )
   {: k:^ n:^ u:r tol:r :}
   KU NT u BSPLINE:CURVE-AT 2drop drop {: x:r y:r z:r :}
   k n u BSPLINE:CURVE-AT 2drop drop {: px:r py:r pz:r :}
   px x tol NEAR  py y tol NEAR  pz z tol NEAR ;

\ The piece at 17 parameters over its range.
: SWEEP ( ^BSPLINE:knots ^BSPLINE:net r -- )
   {: k:^ n:^ tol:r :}
   k BSPLINE:RANGE {: lo:r hi:r :}
   17 0 ?do
      hi lo f- i s>f f* 16.0 f/ lo f+ hi FMATH:FMIN {: u:r :}
      k n u tol AGREES
   loop ;

\ The piece of KU and NT over [t0, t1]: that is its range, it agrees with
\ the whole, and the vector holds its cells alone, a pole's per being 4
\ or, with a weight, 5, and its p + 1 more knots.
: TAKES ( r r r n n -- )
   {: t0:r t1:r tol:r per:n p:n :}
   OUT @ 0 VEC:RESIZE
   KU NT t0 t1 OUT @ PK PN BSPLINE:PIECE
   PK BSPLINE:RANGE t1 SAME t0 SAME
   OUT @ VEC:COUNT  PK BSPLINE:POLES per * p + 1+ cells  T=
   PK PN tol SWEEP ;

\ The pieces from KU's start to t0, from t0 to t1 and from t1 to its end.
: THIRDS ( r r r n n -- )
   {: t0:r t1:r tol:r per:n p:n :}
   KU BSPLINE:RANGE {: lo:r hi:r :}
   lo t0 tol per p TAKES
   t0 t1 tol per p TAKES
   t1 hi tol per p TAKES ;

\ The piece over the whole range is the nk knots, n poles and weights
\ given, none when not rat, after the bytes the vector held.
: WHOLE ( n n bool -- )
   {: nk:n n:n rat:bool :}
   OUT @ 0 VEC:RESIZE  s" kept" OUT @ VEC:APPEND
   KU BSPLINE:RANGE {: lo:r hi:r :}
   KU NT lo hi OUT @ PK PN BSPLINE:PIECE
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" kept" v VEC:APPEND  KNOTS-U nk PREFIX v VEC:APPEND
   POINTS n 3 * PREFIX v VEC:APPEND
   rat if WEIGHTS n PREFIX v VEC:APPEND then
   OUT @ VEC:BYTES v VEC:BYTES T$=
   v VEC:DELETE ;

\ Clamped cubic knots 0 0 0 0 1 2 3 3 3 3, cut in one span, in the first
\ and the last, between knots and at one or both, rational or not.
: CLAMPED-PIECES ( -- )
   4 0 ?do 0.0 i SET-KNOT  3.0 i 6 + SET-KNOT loop
   1.0 4 SET-KNOT  2.0 5 SET-KNOT
   KNOTS-U 10 PREFIX 3 false KU BSPLINE:KNOTS!
   6 false 3 POLES! {: tol:r :}
   0.25 2.75 tol 4 3 THIRDS  1.25 1.5 tol 4 3 THIRDS
   1.0 2.0 tol 4 3 THIRDS  1.5 2.0 tol 4 3 THIRDS
   10 6 false WHOLE
   6 true 3 POLES! {: rtol:r :}
   0.5 1.5 rtol 5 3 THIRDS  1.0 2.5 rtol 5 3 THIRDS
   10 6 true WHOLE ;

\ Unclamped quadratic knots 0 to 7 over [2, 5], cut between knots and at
\ one; then with knots 0 1 2 3 3 4 5 6, where p knots meet at 3, and
\ 0 1 2 3 3 3 4 5 6, where p + 1 do, its poles 2 and 3 the same so that
\ it is continuous there.
: UNCLAMPED-PIECES ( -- )
   8 0 ?do i s>f i SET-KNOT loop
   KNOTS-U 8 PREFIX 2 false KU BSPLINE:KNOTS!
   5 false 2 POLES! {: tol:r :}
   3.25 4.0 tol 4 2 THIRDS
   8 5 false WHOLE
   8 4 ?do i 1- s>f i SET-KNOT loop
   KNOTS-U 8 PREFIX 2 false KU BSPLINE:KNOTS!
   2.5 3.0 tol 4 2 THIRDS  3.0 3.5 tol 4 2 THIRDS
   9 4 ?do i 2 - 3 max s>f i SET-KNOT loop
   KNOTS-U 9 PREFIX 2 false KU BSPLINE:KNOTS!
   6 false 2 POLES! {: ftol:r :}
   3 0 ?do 2 i GIVEN POINTS 9 i + PUT loop
   2.5 3.0 ftol 4 2 THIRDS  3.0 3.5 ftol 4 2 THIRDS ;

\ The clamped rational circle cut between knots and where p knots meet.
: CIRCLE-PIECES ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 false KU BSPLINE:KNOTS!
   SQUARE!
   POINTS 27 PREFIX LARGEST U f*  WEIGHTS 9 PREFIX SPREAD  2 PIECE-TOL
   {: tol:r :}
   1.3 2.0 tol 5 2 THIRDS  2.0 3.6 tol 5 2 THIRDS ;

\ A rejected piece leaves the vector as it was.
: NO-PIECE ( r r n -- )
   {: t0:r t1:r code:n :}
   OUT @ VEC:COUNT {: was:n :}
   [: KU NT t0 t1 OUT @ PK PN BSPLINE:PIECE ;] code TTHROWSQ
   OUT @ VEC:COUNT was T= ;

\ Either end outside the line's range or not finite, the ends the same or
\ the wrong way round, a periodic curve, and a net of another count.
: BAD-PIECES ( -- )
   LINE! LINE 1 false KU BSPLINE:KNOTS! LINE-NET
   0.0 0.0 f/ {: nan:r :}
   -0.5 0.5 BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   0.5 1.5 BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   nan 0.5 BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   0.5 nan BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   INF fnegate 0.5 BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   0.5 INF BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   0.5 0.5 BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   0.75 0.25 BSPLINE:E-SPLIT-PARAMETER NO-PIECE
   LINE 1 true KU BSPLINE:KNOTS!
   0.0 0.5 BSPLINE:E-SPLIT-PERIODIC NO-PIECE
   LINE 1 false KU BSPLINE:KNOTS!
   POINTS 9 PREFIX EMPTY NT BSPLINE:NET!
   0.0 0.5 BSPLINE:E-POLE-COUNT NO-PIECE ;

: PIECES ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES OUT !
   CLAMPED-PIECES UNCLAMPED-PIECES CIRCLE-PIECES BAD-PIECES
   OUT @ VEC:DELETE ;

\ ---- splits

TYPED-VARIABLE LK BSPLINE:knots
TYPED-VARIABLE LN BSPLINE:net
TYPED-VARIABLE RK BSPLINE:knots
TYPED-VARIABLE RN BSPLINE:net

\ KU and NT split at t: the pieces' ranges meet at t and end where the
\ whole's do, and each agrees with the whole within tol, a PIECE-TOL,
\ which allows for two cuts where each of these pieces has one.
: HALVES ( r r -- )
   {: t:r tol:r :}
   OUT @ 0 VEC:RESIZE
   KU NT t OUT @ LK LN RK RN BSPLINE:SPLIT
   KU BSPLINE:RANGE {: lo:r hi:r :}
   LK BSPLINE:RANGE t SAME lo SAME
   RK BSPLINE:RANGE hi SAME t SAME
   LK LN tol SWEEP  RK RN tol SWEEP ;

\ The clamped cubic of CLAMPED-PIECES split inside the first and the last
\ span, between knots and at one, rational or not.
: CLAMPED-SPLITS ( -- )
   4 0 ?do 0.0 i SET-KNOT  3.0 i 6 + SET-KNOT loop
   1.0 4 SET-KNOT  2.0 5 SET-KNOT
   KNOTS-U 10 PREFIX 3 false KU BSPLINE:KNOTS!
   6 false 3 POLES! {: tol:r :}
   0.25 tol HALVES  1.5 tol HALVES  2.0 tol HALVES  2.75 tol HALVES
   6 true 3 POLES! {: rtol:r :}
   1.5 rtol HALVES  2.0 rtol HALVES ;

\ The curves of UNCLAMPED-PIECES split between knots and at one, where p
\ knots meet and where p + 1 do.
: UNCLAMPED-SPLITS ( -- )
   8 0 ?do i s>f i SET-KNOT loop
   KNOTS-U 8 PREFIX 2 false KU BSPLINE:KNOTS!
   5 false 2 POLES! {: tol:r :}
   3.25 tol HALVES  4.0 tol HALVES
   8 4 ?do i 1- s>f i SET-KNOT loop
   KNOTS-U 8 PREFIX 2 false KU BSPLINE:KNOTS!
   3.0 tol HALVES
   9 4 ?do i 2 - 3 max s>f i SET-KNOT loop
   KNOTS-U 9 PREFIX 2 false KU BSPLINE:KNOTS!
   6 false 2 POLES! {: ftol:r :}
   3 0 ?do 2 i GIVEN POINTS 9 i + PUT loop
   3.0 ftol HALVES ;

\ The clamped rational circle split between knots and where p knots meet.
: CIRCLE-SPLITS ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 false KU BSPLINE:KNOTS!
   SQUARE!
   POINTS 27 PREFIX LARGEST U f*  WEIGHTS 9 PREFIX SPREAD  2 PIECE-TOL
   {: tol:r :}
   1.3 tol HALVES  2.0 tol HALVES ;

\ A rejected split leaves the vector as it was.
: UNSPLIT ( r n -- )
   {: t:r code:n :}
   OUT @ VEC:COUNT {: was:n :}
   [: KU NT t OUT @ LK LN RK RN BSPLINE:SPLIT ;] code TTHROWSQ
   OUT @ VEC:COUNT was T= ;

\ The line's ends, outside it, not finite, periodic, and a net of
\ another count.
: BAD-SPLITS ( -- )
   LINE! LINE 1 false KU BSPLINE:KNOTS! LINE-NET
   0.0 BSPLINE:E-SPLIT-PARAMETER UNSPLIT
   1.0 BSPLINE:E-SPLIT-PARAMETER UNSPLIT
   -0.5 BSPLINE:E-SPLIT-PARAMETER UNSPLIT
   1.5 BSPLINE:E-SPLIT-PARAMETER UNSPLIT
   0.0 0.0 f/ BSPLINE:E-SPLIT-PARAMETER UNSPLIT
   INF BSPLINE:E-SPLIT-PARAMETER UNSPLIT
   LINE 1 true KU BSPLINE:KNOTS!
   0.5 BSPLINE:E-SPLIT-PERIODIC UNSPLIT
   LINE 1 false KU BSPLINE:KNOTS!
   POINTS 9 PREFIX EMPTY NT BSPLINE:NET!
   0.5 BSPLINE:E-POLE-COUNT UNSPLIT ;

: SPLITS ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES OUT !
   CLAMPED-SPLITS UNCLAMPED-SPLITS CIRCLE-SPLITS BAD-SPLITS
   OUT @ VEC:DELETE ;

\ ---- nearest points

\ Not derived bounds: a search that ends on adjacent binary64 lands far
\ inside them on these curves, whose poles are at most 24 from 0.
: NEAR-TOL ( -- r ) 1.0 -40 FMATH:LDEXP ;

\ The nearest point to x y z is at t, distance d.
: NEAREST ( r r r r r -- )
   {: x:r y:r z:r t:r d:r :}
   KU NT x y z BSPLINE:CURVE-NEAREST {: got:r dist:r :}
   got t NEAR-TOL NEAR  dist d NEAR-TOL NEAR ;

\ The point at t, and the point h from it along a normal to the curve.
: ON-AND-OFF ( r r -- )
   {: t:r h:r :}
   KU NT t BSPLINE:CURVE-AT {: x:r y:r z:r dx:r dy:r dz:r :}
   x y z t 0.0 NEAREST
   dx dy 0.0 FMATH:HYPOT3 h f/ {: s:r :}
   x dy s f/ f-  y dx s f/ f+  z t h NEAREST ;

\ The clamped cubic of CLAMPED-PIECES: inside a span and at a knot; then a
\ quarter of the end derivative beyond each end, answered as the end
\ itself, the distance exact.
: CUBIC-NEAREST ( -- )
   4 0 ?do 0.0 i SET-KNOT  3.0 i 6 + SET-KNOT loop
   1.0 4 SET-KNOT  2.0 5 SET-KNOT
   KNOTS-U 10 PREFIX 3 false KU BSPLINE:KNOTS!
   6 false 3 POLES! drop
   1.3 0.015625 ON-AND-OFF  2.0 0.015625 ON-AND-OFF
   KU NT -1.75 2.5 -3.5 BSPLINE:CURVE-NEAREST
   2.25 SAME 0.0 SAME
   KU NT 30.75 -10.5 -4.25 BSPLINE:CURVE-NEAREST
   6.75 1.5 2.25 FMATH:HYPOT3 SAME 3.0 SAME ;

\ The clamped rational circle, inside a span and at a knot.
: CIRCLE-NEAREST ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 false KU BSPLINE:KNOTS!
   SQUARE!  1.3 0.25 ON-AND-OFF  3.0 0.25 ON-AND-OFF ;

\ A point not finite and a net of another count.
: BAD-NEAREST ( -- )
   [: KU NT INF 0.0 0.0 BSPLINE:CURVE-NEAREST 2drop ;]
   BSPLINE:E-NEAREST-POINT TTHROWSQ
   [: KU NT 0.0 0.0 0.0 0.0 f/ BSPLINE:CURVE-NEAREST 2drop ;]
   BSPLINE:E-NEAREST-POINT TTHROWSQ
   POINTS 24 PREFIX EMPTY NT BSPLINE:NET!
   [: KU NT 0.0 0.0 0.0 BSPLINE:CURVE-NEAREST 2drop ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ ;

\ Lines (0,0) (2,0) (2,2) (0,2), knots 0 0 1 2 3 3: three local nearest
\ points, the nearest last, then first; then the corner at t = 1 nearest.
: PATH-NEAREST ( -- )
   0.0 0 SET-KNOT  0.0 1 SET-KNOT  1.0 2 SET-KNOT  2.0 3 SET-KNOT
   3.0 4 SET-KNOT  3.0 5 SET-KNOT
   KNOTS-U 6 PREFIX 1 false KU BSPLINE:KNOTS!
   12 0 ?do 0.0 POINTS i PUT loop
   2.0 POINTS 3 PUT  2.0 POINTS 6 PUT  2.0 POINTS 7 PUT
   2.0 POINTS 10 PUT
   POINTS 12 PREFIX EMPTY NT BSPLINE:NET!
   1.1 1.5 0.0 2.45 0.5 NEAREST
   1.1 0.5 0.0 0.55 0.5 NEAREST
   KU NT 3.0 -1.0 0.0 BSPLINE:CURVE-NEAREST
   -1.0 1.0 0.0 FMATH:HYPOT3 SAME  1.0 SAME ;

: NEARESTS ( -- ) CUBIC-NEAREST CIRCLE-NEAREST BAD-NEAREST PATH-NEAREST ;

\ ---- turning within a radius

: TURNS ( r bool -- bool )
   {: r:r left:bool :}
   KU NT r left BSPLINE:TURNS-WITHIN? ;

\ Clamped knots of one Bezier piece of degree p over [0, 1].
: BEZIER-KNOTS! ( n -- )
   {: p:n :}
   p 1+ 0 ?do 0.0 i SET-KNOT  1.0 p 1+ i + SET-KNOT loop
   KNOTS-U p 1+ 2 * PREFIX p false KU BSPLINE:KNOTS! ;

\ Pole k at x y in the plane z = 0.
: XY ( r r n -- )
   {: x:r y:r k:n :}
   x POINTS k 3 * PUT  y POINTS k 3 * 1+ PUT  0.0 POINTS k 3 * 2 + PUT ;

: PLAIN-NET ( n -- )
   {: n:n :}
   POINTS n 3 * PREFIX EMPTY NT BSPLINE:NET! ;

\ The rational quarter circle of radius 10 from (10, 0) to (0, 10), which
\ turns left.
: QUARTER-TURNS ( -- )
   2 BEZIER-KNOTS!
   10.0 0.0 0 XY  10.0 10.0 1 XY  0.0 10.0 2 XY
   1.0 WEIGHTS 0 PUT  HALF-ROOT2 WEIGHTS 1 PUT  1.0 WEIGHTS 2 PUT
   POINTS 9 PREFIX WEIGHTS 3 PREFIX NT BSPLINE:NET!
   9.9 true TURNS TFALSE  10.1 true TURNS TTRUE
   10.1 false TURNS TFALSE  INF false TURNS TFALSE ;

\ The quarter circle with points and weights times 2^200, at radii 9.9
\ and 10.1 times 2^200: unscaled, G^3 overflows.
: SCALED-TURNS ( -- )
   1.0 200 FMATH:LDEXP {: g:r :}
   2 BEZIER-KNOTS!
   10.0 g f* 0.0 0 XY  10.0 g f* 10.0 g f* 1 XY  0.0 10.0 g f* 2 XY
   g WEIGHTS 0 PUT  HALF-ROOT2 g f* WEIGHTS 1 PUT  g WEIGHTS 2 PUT
   POINTS 9 PREFIX WEIGHTS 3 PREFIX NT BSPLINE:NET!
   9.9 g f* true TURNS TFALSE  10.1 g f* true TURNS TTRUE ;

: LINE-TURNS ( -- )
   3 BEZIER-KNOTS!  4 0 ?do i s>f i s>f i XY loop  4 PLAIN-NET
   1000000.0 true TURNS TFALSE ;

\ A cubic over knots 0 0 0 0 1 2 2 2 2 through (0, 0), (2, 0) and (4, 0),
\ turning right, then left from its inflection at t = 1. Its least radius
\ on each side, 0.75860535933, near t = 0.456 and 1.544, is from a search
\ on its two Bezier pieces, found in exact rationals; r lies a relative
\ 1e-9 below and above it, where the curvature is at its extreme.
: INFLECTION-TURNS ( -- )
   4 0 ?do 0.0 i SET-KNOT  2.0 i 5 + SET-KNOT loop  1.0 4 SET-KNOT
   KNOTS-U 9 PREFIX 3 false KU BSPLINE:KNOTS!
   0.0 0.0 0 XY  1.0 1.0 1 XY  2.0 0.0 2 XY  3.0 -1.0 3 XY  4.0 0.0 4 XY
   5 PLAIN-NET
   0.758605358571 true TURNS TFALSE  0.758605360088 true TURNS TTRUE
   0.758605358571 false TURNS TFALSE  0.758605360088 false TURNS TTRUE ;

\ A cusp at t = 1/2, where (1, 1) + 2 (-1, 0) + (1, -1) = 0, and a
\ quadratic that stops at t = 0.4 and runs back along its line: each has
\ a zero derivative, so either side answers true at r = 0.
: STOP-TURNS ( -- )
   3 BEZIER-KNOTS!
   0.0 0.0 0 XY  1.0 1.0 1 XY  0.0 1.0 2 XY  1.0 0.0 3 XY  4 PLAIN-NET
   0.0 true TURNS TTRUE  0.0 false TURNS TTRUE
   2 BEZIER-KNOTS!
   0.0 0.0 0 XY  1.0 0.0 1 XY  -0.5 0.0 2 XY  3 PLAIN-NET
   0.0 true TURNS TTRUE  0.0 false TURNS TTRUE ;

\ The cusp's last pole lowered by 2^-20: it turns right only for t within
\ about 2.4e-7 below 1/2, on radii down to 4.8e-27, and left on radii down
\ to 9.3e-7 near 1/2 + 8.7e-8. At t = i/10^5 no right turn shows, and no
\ left radius below 2.9e-5.
: PEAK-TURNS ( -- )
   3 BEZIER-KNOTS!
   0.0 0.0 0 XY  1.0 1.0 1 XY  0.0 1.0 2 XY
   1.0  1.0 -20 FMATH:LDEXP fnegate  3 XY  4 PLAIN-NET
   0.001 false TURNS TTRUE  0.00001 true TURNS TTRUE ;

\ The Bezier parabola of degree p with poles (i, i^2): y = x + (1 - 1/p)
\ x^2 at x = p t, whose least radius, at x = 0, is 2^(1/2) p/(p - 1).
: PARABOLA-TURNS ( n -- )
   {: p:n :}
   p BEZIER-KNOTS!
   p 1+ 0 ?do i s>f  i i * s>f  i XY loop  p 1+ PLAIN-NET
   1.0 true TURNS TFALSE  2.0 true TURNS TTRUE ;

\ A net of another count.
: BAD-TURNS ( -- )
   3 BEZIER-KNOTS!  2 PLAIN-NET
   [: KU NT 1.0 true BSPLINE:TURNS-WITHIN? drop ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ ;

: TURNINGS ( -- )
   QUARTER-TURNS SCALED-TURNS LINE-TURNS INFLECTION-TURNS STOP-TURNS
   PEAK-TURNS 64 PARABOLA-TURNS 120 PARABOLA-TURNS BAD-TURNS ;

\ ---- crossings of a line

TYPED-VARIABLE CROSSES ^VEC:vector<r>

\ Not a derived bound: a crossing bisected to adjacent binary64, or a turn
\ that is, lands within a few of the exact value on these curves.
: CROSS-TOL ( -- r ) 1.0 -50 FMATH:LDEXP ;

\ KU and NT's crossings of the line through x y along u v into CROSSES.
: CROSS-LINE ( r r r r -- )
   {: x:r y:r u:r v:r :}
   CROSSES @ 0 VEC:RESIZE
   KU NT x y u v CROSSES @ BSPLINE:CURVE-CROSSINGS ;
: CROSS-COUNT ( n -- ) CROSSES @ VEC:COUNT swap T= ;
: CROSS-AT ( n -- r ) CROSSES @ swap VEC:AT @ ;
: CROSS-SAME ( n r -- ) {: k:n t:r :} k CROSS-AT t SAME ;
: CROSS-NEAR ( n r -- ) {: k:n t:r :} k CROSS-AT t CROSS-TOL NEAR ;

\ The cubic Bezier with poles (i, y_i), i from 0 to 3.
: CUBIC4! ( r r r r -- )
   {: a:r b:r c:r d:r :}
   3 BEZIER-KNOTS!
   0.0 a 0 XY  1.0 b 1 XY  2.0 c 2 XY  3.0 d 3 XY  4 PLAIN-NET ;

\ y = 2 (3t^2 - 2t^3) - 1 crosses y = 0 once, at 1/2; y = 3 (4t - 1)
\ (2t - 1) (4t - 3) three times, at 1/4, 1/2 and 3/4.
: ONCE-CROSSES ( -- )
   -1.0 -1.0 1.0 1.0 CUBIC4!
   0.0 0.0 1.0 0.0 CROSS-LINE  1 CROSS-COUNT  0 0.5 CROSS-SAME
   -9.0 13.0 -13.0 9.0 CUBIC4!
   0.0 0.0 1.0 0.0 CROSS-LINE  3 CROSS-COUNT
   0 0.25 CROSS-NEAR  1 0.5 CROSS-NEAR  2 0.75 CROSS-NEAR ;

\ y = 3 (2t - 1)^2 touches y = 0 at 1/2, and y = 3 (3t - 1)^2 at 1/3, a
\ turn no binary64 holds: each answered once. A line 2^-20 under the
\ first misses it; one 2^-20 over it crosses twice, about 2^-11 apart.
: TANGENT-CROSSES ( -- )
   3.0 -1.0 -1.0 3.0 CUBIC4!
   0.0 0.0 1.0 0.0 CROSS-LINE  1 CROSS-COUNT  0 0.5 CROSS-SAME
   1.0 -20 FMATH:LDEXP {: e:r :}
   0.0 e fnegate 1.0 0.0 CROSS-LINE  0 CROSS-COUNT
   0.0 e 1.0 0.0 CROSS-LINE  2 CROSS-COUNT
   0 CROSS-AT 0.5 f<  0.5 1 CROSS-AT f< and TTRUE
   3.0 -3.0 0.0 12.0 CUBIC4!
   0.0 0.0 1.0 0.0 CROSS-LINE  1 CROSS-COUNT
   0 $3FD5555555555555 BITS CROSS-NEAR ;

\ The cubic of INFLECTION-TURNS meets y = 0 at both ends and crosses it
\ at its inner knot, t = 1: each once, exactly. y = 2 misses it.
: KNOT-CROSSES ( -- )
   4 0 ?do 0.0 i SET-KNOT  2.0 i 5 + SET-KNOT loop  1.0 4 SET-KNOT
   KNOTS-U 9 PREFIX 3 false KU BSPLINE:KNOTS!
   0.0 0.0 0 XY  1.0 1.0 1 XY  2.0 0.0 2 XY  3.0 -1.0 3 XY  4.0 0.0 4 XY
   5 PLAIN-NET
   0.0 0.0 1.0 0.0 CROSS-LINE  3 CROSS-COUNT
   0 0.0 CROSS-SAME  1 1.0 CROSS-SAME  2 2.0 CROSS-SAME
   0.0 2.0 1.0 0.0 CROSS-LINE  0 CROSS-COUNT ;

\ The cubic over knots 0 0 0 0 1 2 2 2 2 that touches the line through 0
\ along (1, 0.9) at its inner knot, t = 1, exactly: answered once there.
: KNOT-TOUCHES ( -- )
   4 0 ?do 0.0 i SET-KNOT  2.0 i 5 + SET-KNOT loop  1.0 4 SET-KNOT
   KNOTS-U 9 PREFIX 3 false KU BSPLINE:KNOTS!
   0.0 3.0 0 XY  1.0 1.9 1 XY  2.0 0.8 2 XY  3.0 3.7 3 XY  4.0 6.6 4 XY
   5 PLAIN-NET
   0.0 0.0 1.0 0.9 CROSS-LINE  1 CROSS-COUNT  0 1.0 CROSS-SAME ;

\ Lines (0, -1) (1, -1) (1, 1) (2, 1), knots 0 0 1 1 2 2, which break at
\ t = 1 and never meet y = 0.
: BREAK-CROSSES ( -- )
   0.0 0 SET-KNOT  0.0 1 SET-KNOT  1.0 2 SET-KNOT  1.0 3 SET-KNOT
   2.0 4 SET-KNOT  2.0 5 SET-KNOT
   KNOTS-U 6 PREFIX 1 false KU BSPLINE:KNOTS!
   0.0 -1.0 0 XY  1.0 -1.0 1 XY  1.0 1.0 2 XY  2.0 1.0 3 XY  4 PLAIN-NET
   0.0 0.0 1.0 0.0 CROSS-LINE  0 CROSS-COUNT ;

\ The quadratic Bezier with poles H (1, -1), H (-1, 1) and H (1, -1),
\ H = 1.5 2^1023, whose side of the line through 0 along (1, 1) is
\ H (2t - 1)^2 times its scale: it touches the line at t = 1/2, though h
\ unscaled overflows in the blossoms.
: HUGE-TOUCHES ( -- )
   1.5 1023 FMATH:LDEXP {: m:r :}
   2 BEZIER-KNOTS!
   m m fnegate 0 XY  m fnegate m 1 XY  m m fnegate 2 XY  3 PLAIN-NET
   0.0 0.0 1.0 1.0 CROSS-LINE  1 CROSS-COUNT  0 0.5 CROSS-SAME ;

\ Lines (0, 1) (1, 3) (2, 6) (3, 7), knots 0 0 1 2 3 3, and the line
\ through 0 along (0.1, 0.3), on which (1, 3) and (2, 6) lie within
\ rounding: the span between them lies on it, answered by its ends. Then
\ (0, 1) (1, 3) (3, 8), knots 0 0 1 2 2, which crosses it at (1, 3),
\ answered once.
: ONLINE-CROSSES ( -- )
   0.0 0 SET-KNOT  0.0 1 SET-KNOT  1.0 2 SET-KNOT  2.0 3 SET-KNOT
   3.0 4 SET-KNOT  3.0 5 SET-KNOT
   KNOTS-U 6 PREFIX 1 false KU BSPLINE:KNOTS!
   0.0 1.0 0 XY  1.0 3.0 1 XY  2.0 6.0 2 XY  3.0 7.0 3 XY  4 PLAIN-NET
   0.0 0.0 0.1 0.3 CROSS-LINE  2 CROSS-COUNT
   0 1.0 CROSS-SAME  1 2.0 CROSS-SAME
   2.0 3 SET-KNOT  2.0 4 SET-KNOT
   KNOTS-U 5 PREFIX 1 false KU BSPLINE:KNOTS!
   0.0 1.0 0 XY  1.0 3.0 1 XY  3.0 8.0 2 XY  3 PLAIN-NET
   0.0 0.0 0.1 0.3 CROSS-LINE  1 CROSS-COUNT  0 1.0 CROSS-SAME ;

\ The rational circle crosses y = 1/2 at 30 degrees, t = (1 + sqrt 2 -
\ sqrt 3)/2, and at 150, 2 - t. It meets y = 0 at t = 0, 2 and 4,
\ clamped; periodic, 4 is 0, answered once, and its tangents at angles
\ 2^-30 and -2^-30, where h at the seam is within B, are each answered
\ once, at 0.
: CIRCLE-CROSSES ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 false KU BSPLINE:KNOTS!  SQUARE!
   0.0 0.5 1.0 0.0 CROSS-LINE  2 CROSS-COUNT
   0 $3FD5D446FC4DDE44 BITS CROSS-NEAR
   1 $3FFA8AEE40EC886F BITS CROSS-NEAR
   0.0 0.0 1.0 0.0 CROSS-LINE  3 CROSS-COUNT
   0 0.0 CROSS-SAME  1 2.0 CROSS-SAME  2 4.0 CROSS-SAME
   KNOTS-U 12 PREFIX 2 true KU BSPLINE:KNOTS!
   0.0 0.0 1.0 0.0 CROSS-LINE  2 CROSS-COUNT
   0 0.0 CROSS-SAME  1 2.0 CROSS-SAME
   1.0 -30 FMATH:LDEXP {: e:r :}
   e FMATH:COS e FMATH:SIN {: c:r sn:r :}
   c sn sn fnegate c CROSS-LINE  1 CROSS-COUNT  0 0.0 CROSS-SAME
   c sn fnegate sn c CROSS-LINE  1 CROSS-COUNT  0 0.0 CROSS-SAME ;

\ A direction of length 0, a line and a pole not finite, and a net of
\ another count.
: BAD-CROSSES ( -- )
   -1.0 -1.0 1.0 1.0 CUBIC4!
   [: 0.0 0.0 0.0 0.0 CROSS-LINE ;] BSPLINE:E-LINE TTHROWSQ
   [: INF 0.0 1.0 0.0 CROSS-LINE ;] BSPLINE:E-LINE TTHROWSQ
   [: 0.0 0.0 0.0 0.0 f/ 1.0 CROSS-LINE ;] BSPLINE:E-LINE TTHROWSQ
   INF 1.0 3 XY  4 PLAIN-NET
   [: 0.0 0.0 1.0 0.0 CROSS-LINE ;] BSPLINE:E-LINE TTHROWSQ
   3 PLAIN-NET
   [: 0.0 0.0 1.0 0.0 CROSS-LINE ;] BSPLINE:E-POLE-COUNT TTHROWSQ ;

: CROSSINGS ( -- )
   HEAP:ALLOCATOR 0 [type] r VEC:NEW CROSSES !
   ONCE-CROSSES TANGENT-CROSSES KNOT-CROSSES KNOT-TOUCHES BREAK-CROSSES
   HUGE-TOUCHES ONLINE-CROSSES CIRCLE-CROSSES BAD-CROSSES
   CROSSES @ VEC:DELETE ;

\ ---- nearest points of surfaces

\ Pole k at x y z.
: XYZ ( r r r n -- )
   {: x:r y:r z:r k:n :}
   x POINTS k 3 * PUT  y POINTS k 3 * 1+ PUT  z POINTS k 3 * 2 + PUT ;

\ Clamped knots of one Bezier piece of degree p over [lo, hi] into k.
: PIECE! ( SPAN:span<n> ^BSPLINE:knots r r n -- )
   {: s k:^ lo:r hi:r p:n :}
   p 1+ 0 ?do lo s i PUT  hi s p 1+ i + PUT loop
   s p 1+ 2 * PREFIX p false k BSPLINE:KNOTS! ;

\ Clamped cubic knots 0 0 0 0 1 2 3 3 3 3 into k.
: CUBIC-KNOTS! ( SPAN:span<n> ^BSPLINE:knots -- )
   {: s k:^ :}
   4 0 ?do 0.0 s i PUT  3.0 s i 6 + PUT loop
   1.0 s 4 PUT  2.0 s 5 PUT
   s 10 PREFIX 3 false k BSPLINE:KNOTS! ;

\ x y z each within tol of a b c.
: WITHIN3 ( r r r r r r r -- )
   {: x:r y:r z:r a:r b:r c:r tol:r :}
   x a tol NEAR  y b tol NEAR  z c tol NEAR ;

\ The nearest point of KU, KV and NT's surface to x y z is at u v, within
\ NEAR-TOL, or exactly.
: FOOT ( r r r r r -- )
   {: x:r y:r z:r u:r v:r :}
   KU KV NT x y z BSPLINE:SURFACE-NEAREST {: gu:r gv:r :}
   gu u NEAR-TOL NEAR  gv v NEAR-TOL NEAR ;
: FOOT= ( r r r r r -- )
   {: x:r y:r z:r u:r v:r :}
   KU KV NT x y z BSPLINE:SURFACE-NEAREST {: gu:r gv:r :}
   gu u SAME  gv v SAME ;

\ The plane (2u, 3v, 0) over [0, 1]^2: over it, and beyond an edge and a
\ corner, answered on them exactly.
: PLANE-NEAREST ( -- )
   KNOTS-U KU 0.0 1.0 1 PIECE!  KNOTS-V KV 0.0 1.0 1 PIECE!
   0.0 0.0 0.0 0 XYZ  0.0 3.0 0.0 1 XYZ
   2.0 0.0 0.0 2 XYZ  2.0 3.0 0.0 3 XYZ  4 PLAIN-NET
   0.7 1.9 4.0  0.7 2.0 f/  1.9 3.0 f/ FOOT
   1.0 5.0 0.0 0.5 1.0 FOOT=
   5.0 -1.0 1.0 1.0 0.0 FOOT= ;

\ The bilinear patch (u, v, uv): a point on it, one 1/16 along its normal
\ (-v, -u, 1) there, and one past a corner.
: BILINEAR-NEAREST ( -- )
   KNOTS-U KU 0.0 1.0 1 PIECE!  KNOTS-V KV 0.0 1.0 1 PIECE!
   0.0 0.0 0.0 0 XYZ  0.0 1.0 0.0 1 XYZ
   1.0 0.0 0.0 2 XYZ  1.0 1.0 1.0 3 XYZ  4 PLAIN-NET
   0.5 0.25 0.125 0.5 0.25 FOOT
   0.484375 0.21875 0.1875 0.5 0.25 FOOT
   2.0 2.0 3.0 1.0 1.0 FOOT= ;

\ The saddle (u, v, u^2 - v^2) over [-1, 1]^2, degree 2 by 2. Over and
\ under its saddle point, a 1/16 off it, the nearest point is the root
\ of 2t^3 - t - 1/16 near 0.7365 along one axis, the other local one
\ farther; above it at 3 both edges' middles are 5 away, the lower u
\ answered.
: SQUARED ( n -- r ) 1 = if -1.0 else 1.0 then ;
: ROOT ( -- r ) $3FE79165EEBDF07D BITS ;
: SADDLE-NEAREST ( -- )
   KNOTS-U KU -1.0 1.0 2 PIECE!  KNOTS-V KV -1.0 1.0 2 PIECE!
   9 0 ?do
      i 3 / {: a:n :}  i 3 mod {: b:n :}
      a 1- s>f  b 1- s>f  a SQUARED b SQUARED f-  i XYZ
   loop
   9 PLAIN-NET
   0.5 -0.25 0.1875 0.5 -0.25 FOOT
   0.0625 0.0 1.0 ROOT 0.0 FOOT
   0.0 0.0625 -1.0 0.0 ROOT FOOT
   0.0 0.0 3.0 -1.0 0.0 FOOT= ;

\ The rational circle's square at radius 1 and heights 0 and 2: a
\ cylinder of degree 2 by 1 over KU's circle knots.
: CYLINDER! ( -- )
   KNOTS-V KV 0.0 1.0 1 PIECE!
   18 0 ?do
      i 1 rshift {: c:n :}  c CORNER  i 1 and 2 * s>f  i XYZ
      c 2 mod 0= if 1.0 else HALF-ROOT2 then WEIGHTS i PUT
   loop
   POINTS 54 PREFIX WEIGHTS 18 PREFIX NT BSPLINE:NET! ;

\ The points 3/2 and 1/2 of the way from the axis to S(u, v).
: AROUND ( r r -- )
   {: u:r v:r :}
   KU KV NT u v BSPLINE:SURFACE-AT 2drop 2drop 2drop
   {: x:r y:r z:r :}
   x 1.5 f* y 1.5 f* z u v FOOT
   x 0.5 f* y 0.5 f* z u v FOOT ;

\ Inside a span, at a knot and near each end, clamped and periodic; on
\ the seam, where u = 0 and u = 4 are as near, 0 answered, as the
\ descent toward it ends, within NEAR-TOL.
: CYLINDER-NEAREST ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 false KU BSPLINE:KNOTS!  CYLINDER!
   1.3 0.3 AROUND  2.0 0.3 AROUND  0.1 0.7 AROUND  3.9 0.7 AROUND
   1.5 0.0 1.0 0.0 0.5 FOOT
   KNOTS-U 12 PREFIX 2 true KU BSPLINE:KNOTS!
   1.3 0.3 AROUND  0.01 0.7 AROUND  3.99 0.7 AROUND
   1.5 0.0 1.0 0.0 0.5 FOOT ;

\ The plane (u, v, 0) as a bicubic of 3 by 3 spans, its poles at the
\ Greville points: over a middle patch, and past a corner.
: GREVILLE ( n -- r )
   {: i:n :}
   KNOTS-U 10 PREFIX {: s:str :}
   s i 1+ CELL  s i 2 + CELL f+  s i 3 + CELL f+  3.0 f/ ;
: SPANS-NEAREST ( -- )
   KNOTS-U KU CUBIC-KNOTS!  KNOTS-V KV CUBIC-KNOTS!
   36 0 ?do i 6 / GREVILLE  i 6 mod GREVILLE  0.0 i XYZ loop
   36 PLAIN-NET
   1.3 2.6 0.5 1.3 2.6 FOOT
   -1.0 4.0 2.0 0.0 3.0 FOOT= ;

\ The cubic Bezier through poles (x_k, y_k) swept along z from 0 to 1,
\ u along it and v along z, into KU, KV and NT, and the curve at z = 1/2
\ into CN.
: SWEPT! ( r r r r r r r r -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r x3:r y3:r :}
   KNOTS-U KU 0.0 1.0 3 PIECE!  KNOTS-V KV 0.0 1.0 1 PIECE!
   x0 y0 0.0 0 XYZ  x0 y0 1.0 1 XYZ  x1 y1 0.0 2 XYZ  x1 y1 1.0 3 XYZ
   x2 y2 0.0 4 XYZ  x2 y2 1.0 5 XYZ  x3 y3 0.0 6 XYZ  x3 y3 1.0 7 XYZ
   8 PLAIN-NET
   x0 CURVE-POINTS 0 PUT  y0 CURVE-POINTS 1 PUT  0.5 CURVE-POINTS 2 PUT
   x1 CURVE-POINTS 3 PUT  y1 CURVE-POINTS 4 PUT  0.5 CURVE-POINTS 5 PUT
   x2 CURVE-POINTS 6 PUT  y2 CURVE-POINTS 7 PUT  0.5 CURVE-POINTS 8 PUT
   x3 CURVE-POINTS 9 PUT  y3 CURVE-POINTS 10 PUT  0.5 CURVE-POINTS 11 PUT
   CURVE-POINTS 12 PREFIX EMPTY CN BSPLINE:NET! ;

\ The nearest point of SWEPT!'s surface to (x, y, 1/2) at CN's nearest
\ t, v 1/2, t within 2^-20 of want.
: SWEPT-NEAREST ( r r r -- )
   {: x:r y:r want:r :}
   KU CN x y 0.5 BSPLINE:CURVE-NEAREST drop {: t:r :}
   t want 1.0 -20 FMATH:LDEXP NEAR
   x y 0.5 t 0.5 FOOT ;

\ Two swept cubics where the curve turns back toward P within a sample
\ or two of its nearest point, so that no sample no farther than its
\ neighbours lies in that point's basin: P off the surface, nearest at
\ u 0.5274661, 0.0027316 away, and P on it at u 0.553298.
: MISSED-NEAREST ( -- )
   -0.75734 0.22026 0.69388 -0.33442 0.28002 -0.66821 -0.79549 0.72827
   SWEPT!
   0.160264 -0.249190 0.5274661 SWEPT-NEAREST
   -0.55582 0.12513 0.47135 -0.09794 0.45919 -0.39355 -0.62197 0.64889
   SWEPT!
   KU CN 0.553298 BSPLINE:CURVE-AT 2drop drop {: x:r y:r z:r :}
   x y 0.553298 SWEPT-NEAREST ;

\ A quarter disc of radius 1 about 0, degree 2 by 1, its v = 1 edge
\ collapsed onto the centre: S = (1 - v) C(u), C the rational quarter
\ circle, so that the range's start, where the search begins, is on its
\ rim.
: DISC! ( -- )
   KNOTS-U KU 0.0 1.0 2 PIECE!  KNOTS-V KV 0.0 1.0 1 PIECE!
   1.0 0.0 0.0 0 XYZ  0.0 0.0 0.0 1 XYZ
   1.0 1.0 0.0 2 XYZ  0.0 0.0 0.0 3 XYZ
   0.0 1.0 0.0 4 XYZ  0.0 0.0 0.0 5 XYZ
   1.0 WEIGHTS 0 PUT  1.0 WEIGHTS 1 PUT
   HALF-ROOT2 WEIGHTS 2 PUT  HALF-ROOT2 WEIGHTS 3 PUT
   1.0 WEIGHTS 4 PUT  1.0 WEIGHTS 5 PUT
   POINTS 18 PREFIX WEIGHTS 6 PREFIX NT BSPLINE:NET! ;

\ P h above the centre, where every u is as near and d2 is convex
\ nowhere, so that only the floor's descents reach it: v 1 and the
\ centre answered.
: ABOVE-CENTRE ( r -- )
   {: h:r :}
   KU KV NT 0.0 0.0 h BSPLINE:SURFACE-NEAREST {: u:r v:r :}
   v 1.0 NEAR-TOL NEAR
   KU KV NT u v BSPLINE:SURFACE-AT 2drop 2drop 2drop
   0.0 0.0 0.0 NEAR-TOL WITHIN3 ;

\ DISC!'s on its centre and above it; over it at 45 degrees, u 1/2 by
\ symmetry and v 1 less the radius; and beyond its rim there, v 0.
: DISC-NEAREST ( -- )
   DISC!  0.0 ABOVE-CENTRE  1.0 ABOVE-CENTRE
   HALF-ROOT2 0.5 f* {: a:r :}  a a 1.0 0.5 0.5 FOOT
   HALF-ROOT2 2.0 f* {: b:r :}  b b -0.5 0.5 0.0 FOOT ;

\ The square sheared to (u + 2v, v, 0), degree 1 by 1, d2 convex: from
\ (3/2, 0, 1) Newton's step from the middle reaches the corner (1, 0),
\ as near as the middle, where the descent stopped; the nearest point is
\ (1, 1/5). From (5/4, 1, 1) it is (0, 7/10).
: SHEARED-NEAREST ( -- )
   KNOTS-U KU 0.0 1.0 1 PIECE!  KNOTS-V KV 0.0 1.0 1 PIECE!
   0.0 0.0 0.0 0 XYZ  2.0 1.0 0.0 1 XYZ
   1.0 0.0 0.0 2 XYZ  3.0 1.0 0.0 3 XYZ  4 PLAIN-NET
   1.5 0.0 1.0 1.0 0.2 FOOT
   1.25 1.0 1.0 0.0 0.7 FOOT ;

\ A point not finite and a net of another count.
: BAD-SURFACE-NEAREST ( -- )
   [: KU KV NT INF 0.0 0.0 BSPLINE:SURFACE-NEAREST 2drop ;]
   BSPLINE:E-NEAREST-POINT TTHROWSQ
   [: KU KV NT 0.0 0.0 0.0 0.0 f/ BSPLINE:SURFACE-NEAREST 2drop ;]
   BSPLINE:E-NEAREST-POINT TTHROWSQ
   35 PLAIN-NET
   [: KU KV NT 0.0 0.0 0.0 BSPLINE:SURFACE-NEAREST 2drop ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ ;

: SURFACE-NEARESTS ( -- )
   PLANE-NEAREST BILINEAR-NEAREST SADDLE-NEAREST CYLINDER-NEAREST
   SPANS-NEAREST MISSED-NEAREST DISC-NEAREST SHEARED-NEAREST
   BAD-SURFACE-NEAREST ;

\ ---- span bounds

9 SPAN-CELLS: ARC-A
9 SPAN-CELLS: ARC-B

: GET ( SPAN:span<n> n -- r ) SPAN:CELL@ BITS ;

\ 2^-40: the reference's rounding, relative, and the rounding a bound on
\ an exact 0 may carry.
: ROUNDING ( -- r ) 1.0 -40 FMATH:LDEXP ;

\ Whether bound covers want, the true maximum sampled, less its
\ ROUNDING, and stays within slack times it.
: COVERS ( r r r -- )
   {: bound:r want:r slack:r :}
   bound  want 1.0 ROUNDING f- f*  f>= TTRUE
   bound want slack f* f<= TTRUE ;

\ A bound on a derivative that is 0: at least 0, at most most.
: ZERO-COVER ( r r -- )
   {: bound:r most:r :}
   bound 0.0 f>= TTRUE  bound most f<= TTRUE ;

\ a as the rational quarter circle of radius r about 0: poles (r, 0),
\ (r, r) and (0, r), x y w each, weights 1, sqrt(2)/2 and 1.
: QUARTER! ( SPAN:span<n> r -- )
   {: a r:r :}
   r a 0 PUT  0.0 a 1 PUT  1.0 a 2 PUT
   r a 3 PUT  r a 4 PUT  HALF-ROOT2 a 5 PUT
   0.0 a 6 PUT  r a 7 PUT  1.0 a 8 PUT ;

\ Bernstein quadratic k's derivative of order o at t.
: B2 ( r n n -- r )
   {: t:r k:n o:n :}
   1.0 t f- {: s:r :}
   o 0= if
      k 0= if s s f* exit then
      k 1 = if 2.0 t f* s f* exit then
      t t f* exit
   then
   o 1 = if
      k 0= if -2.0 s f* exit then
      k 1 = if 2.0 4.0 t f* f- exit then
      2.0 t f* exit
   then
   k 1 = if -4.0 else 2.0 then ;

\ The order o derivative at t of the arc's sum of B_k w_k x_k, its
\ coordinate c, or of B_k w_k for c 2.
: ARC-SUM ( SPAN:span<n> r n n -- r )
   {: a t:r c:n o:n :}
   0.0 3 0 ?do
      a i 3 * 2 + GET  c 2 < if a i 3 * c + GET f* then
      t i o B2 f* f+
   loop ;

\ Coordinate c of the arc's C, C' and C'' at t in closed form:
\ C = A/W, C' = (A' - W' C)/W, C'' = (A'' - 2 W' C' - W'' C)/W.
: ARC-AT ( SPAN:span<n> r n -- r r r )
   {: a t:r c:n :}
   a t c 0 ARC-SUM  a t c 1 ARC-SUM  a t c 2 ARC-SUM {: p0:r p1:r p2:r :}
   a t 2 0 ARC-SUM  a t 2 1 ARC-SUM  a t 2 2 ARC-SUM {: w0:r w1:r w2:r :}
   p0 w0 f/ {: x:r :}
   p1 w1 x f* f- w0 f/ {: dx:r :}
   x dx  p2 2.0 w1 f* dx f* f- w2 x f* f- w0 f/ ;

\ The arc's C, C' and C'' at t, x and y each.
: ARC-XY ( SPAN:span<n> r -- r r r r r r )
   {: a t:r :}
   a t 0 ARC-AT  a t 1 ARC-AT {: x:r dx:r ddx:r y:r dy:r ddy:r :}
   x y dx dy ddx ddy ;

\ The arc of ARC-A into NT over KU, at height 0.
: ARC-NET ( -- )
   2 BEZIER-KNOTS!
   3 0 ?do
      ARC-A i 3 * GET ARC-A i 3 * 1+ GET 0.0 i XYZ
      ARC-A i 3 * 2 + GET WEIGHTS i PUT
   loop
   POINTS 9 PREFIX WEIGHTS 3 PREFIX NT BSPLINE:NET! ;

\ (a - 8 b + 8 c - d)/12h, the five-point derivative from f at t - 2h,
\ t - h, t + h and t + 2h: exact for a quartic but for rounding.
: FIVE ( r r r r r -- r )
   {: a:r b:r c:r d:r h:r :}
   a d f-  c b f- 8.0 f* f+  12.0 h f* f/ ;

\ |f'(t)| by FIVE, f the vector q answers.
: FD5 ( r r [ r -- r r r ] -- r )
   {: t:r h:r q :}
   t h 2.0 f* f- q execute {: ax:r ay:r az:r :}
   t h f- q execute {: bx:r by:r bz:r :}
   t h f+ q execute {: cx:r cy:r cz:r :}
   t h 2.0 f* f+ q execute {: dx:r dy:r dz:r :}
   ax bx cx dx h FIVE  ay by cy dy h FIVE  az bz cz dz h FIVE
   FMATH:HYPOT3 ;

\ The curve's C' at t.
: SLOPE-AT ( r -- r r r )
   {: t:r :}
   KU NT t BSPLINE:CURVE-AT {: x:r y:r z:r dx:r dy:r dz:r :}
   dx dy dz ;

\ A cubic along a line, poles (k, k, 0): C' is (3, 3, 0) and C'' 0, each
\ bound within rounding.
: LINE-BOUNDS ( -- )
   3 BEZIER-KNOTS!  4 0 ?do i s>f i s>f 0.0 i XYZ loop  4 PLAIN-NET
   KU NT 0.5 BSPLINE:CURVE-SPAN-BOUNDS {: c1:r c2:r :}
   c1 3.0 3.0 0.0 FMATH:HYPOT3 1.000001 COVERS
   c2 ROUNDING ZERO-COVER ;

\ The quarter circle of radius 10 at t in closed form, which agrees with
\ CURVE-AT and turns on radius 10: |C'| and |C''|.
: CIRCLE-SAMPLE ( r -- r r )
   {: t:r :}
   ARC-A t ARC-XY {: x:r y:r dx:r dy:r ddx:r ddy:r :}
   t SLOPE-AT drop {: sx:r sy:r :}
   sx dx ROUNDING 20.0 f* NEAR  sy dy ROUNDING 20.0 f* NEAR
   dx dy 0.0 FMATH:HYPOT3  ddx ddy 0.0 FMATH:HYPOT3 {: v:r a:r :}
   dx ddy f* dy ddx f* f-  v v f* v f* f/  0.1 ROUNDING NEAR
   v a ;

\ Its largest |C'| and |C''| over 4097 parameters against the bounds.
: CIRCLE-BOUNDS ( -- )
   ARC-A 10.0 QUARTER!  ARC-NET
   0.0 0.0  4097 0 ?do
      i s>f 4096.0 f/ CIRCLE-SAMPLE {: v0:r a0:r v1:r a1:r :}
      v0 v1 FMATH:FMAX  a0 a1 FMATH:FMAX
   loop {: v:r a:r :}
   KU NT 0.25 BSPLINE:CURVE-SPAN-BOUNDS {: c1:r c2:r :}
   c1 v 1.84 COVERS  c2 a 3.3 COVERS ;

\ A cubic over knots 0 0 0 0 1 3 3 3 3, two spans.
: CUBIC! ( -- )
   4 0 ?do 0.0 i SET-KNOT  3.0 i 5 + SET-KNOT loop  1.0 4 SET-KNOT
   KNOTS-U 9 PREFIX 3 false KU BSPLINE:KNOTS!
   0.0 0.0 0.0 0 XYZ  1.0 2.0 0.0 1 XYZ  3.0 3.0 1.0 2 XYZ
   4.0 1.0 0.0 3 XYZ  6.0 0.0 2.0 4 XYZ  5 PLAIN-NET ;

\ Parameter k of n from lo to hi, 2h inside its ends.
: INSIDE ( r r r n n -- r )
   {: lo:r hi:r h:r k:n n:n :}
   hi lo f- h 4.0 f* f-  k s>f f* n s>f f/  lo f+  h 2.0 f* f+ ;

\ The largest |C'|, from CURVE-AT, and |C''|, by FD5 of it, at 257
\ parameters of the span from lo to hi, h 2^-10 of its length.
: SPAN-SAMPLES ( r r -- r r )
   {: lo:r hi:r :}
   hi lo f- 1024.0 f/ {: h:r :}
   0.0 0.0  257 0 ?do
      lo hi h i 256 INSIDE {: v:r a:r t:r :}
      t SLOPE-AT FMATH:HYPOT3 v FMATH:FMAX
      t h [: SLOPE-AT ;] FD5 a FMATH:FMAX
   loop ;

\ The bounds over the span that holds t against its samples.
: CUBIC-SPAN ( r r r -- )
   {: t:r s1:r s2:r :}
   KU t BSPLINE:SPAN-ENDS SPAN-SAMPLES {: v:r a:r :}
   KU NT t BSPLINE:CURVE-SPAN-BOUNDS {: c1:r c2:r :}
   c1 v s1 COVERS  c2 a s2 COVERS ;

\ The span at a knot is the one after it, at the range's end the last.
: CUBIC-BOUNDS ( -- )
   CUBIC!
   KU 1.0 BSPLINE:SPAN-ENDS {: lo:r hi:r :}  lo 1.0 SAME  hi 3.0 SAME
   KU 3.0 BSPLINE:SPAN-ENDS {: lo2:r hi2:r :}  lo2 1.0 SAME  hi2 3.0 SAME
   0.5 1.004 1.004 CUBIC-SPAN  2.0 1.004 1.004 CUBIC-SPAN ;

: V-KNOT ( r n -- ) {: x:r k:n :} x KNOTS-V k PUT ;

: SU-AT ( r r -- r r r )
   {: u:r v:r :}
   KU KV NT u v BSPLINE:SURFACE-AT
   {: x:r y:r z:r xu:r yu:r zu:r xv:r yv:r zv:r :}
   xu yu zu ;
: SV-AT ( r r -- r r r )
   {: u:r v:r :}
   KU KV NT u v BSPLINE:SURFACE-AT
   {: x:r y:r z:r xu:r yu:r zu:r xv:r yv:r zv:r :}
   xv yv zv ;
\ S_u and S_v at (u, v) from v then u.
: SU-V ( r r -- r r r ) {: v:r u:r :} u v SU-AT ;
: SV-V ( r r -- r r r ) {: v:r u:r :} u v SV-AT ;

\ |S_uu|, |S_uv| and |S_vv| at (u, v) by FD5 of SURFACE-AT's S_u and S_v.
: BENDS-AT ( r r r r -- r r r )
   {: u:r v:r hu:r hv:r :}
   u hu [: v SU-AT ;] FD5  v hv [: u SU-V ;] FD5  v hv [: u SV-V ;] FD5 ;

\ Their largest over 33 by 33 parameters of the span from (ulo, vlo) to
\ (uhi, vhi), h 2^-10 of its sides.
: PATCH-SAMPLES ( r r r r -- r r r )
   {: ulo:r uhi:r vlo:r vhi:r :}
   uhi ulo f- 1024.0 f/  vhi vlo f- 1024.0 f/ {: hu:r hv:r :}
   0.0 0.0 0.0  33 0 ?do 33 0 ?do
      ulo uhi hu j 32 INSIDE  vlo vhi hv i 32 INSIDE  hu hv BENDS-AT
      {: m1:r m2:r m3:r b1:r b2:r b3:r :}
      m1 b1 FMATH:FMAX  m2 b2 FMATH:FMAX  m3 b3 FMATH:FMAX
   loop loop ;

\ The bounds at (u, v) against the samples of its span.
: PATCH-COVERS ( r r r r r -- )
   {: u:r v:r s1:r s2:r s3:r :}
   KU u BSPLINE:SPAN-ENDS  KV v BSPLINE:SPAN-ENDS  PATCH-SAMPLES
   {: uu:r uv:r vv:r :}
   KU KV NT u v BSPLINE:SURFACE-SPAN-BOUNDS {: bu:r bm:r bv:r :}
   bu uu s1 COVERS  bm uv s2 COVERS  bv vv s3 COVERS ;

\ A bilinear patch over u knots 0 0 2 2 and v knots 0 0 1 1: S_uu and
\ S_vv are 0 and S_uv (P11 - P10 - P01 + P00)/2 = (0, 0, 1.5).
: BILINEAR-BOUNDS ( -- )
   0.0 0 SET-KNOT 0.0 1 SET-KNOT 2.0 2 SET-KNOT 2.0 3 SET-KNOT
   0.0 0 V-KNOT 0.0 1 V-KNOT 1.0 2 V-KNOT 1.0 3 V-KNOT
   KNOTS-U 4 PREFIX 1 false KU BSPLINE:KNOTS!
   KNOTS-V 4 PREFIX 1 false KV BSPLINE:KNOTS!
   0.0 0.0 0.0 0 XYZ  0.0 1.0 1.0 1 XYZ
   2.0 0.0 -1.0 2 XYZ  2.0 1.0 3.0 3 XYZ  4 PLAIN-NET
   KU KV NT 1.0 0.5 BSPLINE:SURFACE-SPAN-BOUNDS {: uu:r uv:r vv:r :}
   uu ROUNDING ZERO-COVER  uv 1.5 1.000001 COVERS
   vv ROUNDING ZERO-COVER ;

\ A bicubic over u knots 0 0 0 0 1 2.5 2.5 2.5 2.5 and v knots
\ 0 0 0 0 0.5 0.5 0.5 0.5: pole (i, j) at (i, j, (3i + 5j mod 7)/2),
\ each span against FD5, exact for its polynomials but for rounding.
: BICUBIC-BOUNDS ( -- )
   4 0 ?do
      0.0 i SET-KNOT 2.5 i 5 + SET-KNOT  0.0 i V-KNOT 0.5 i 4 + V-KNOT
   loop  1.0 4 SET-KNOT
   KNOTS-U 9 PREFIX 3 false KU BSPLINE:KNOTS!
   KNOTS-V 8 PREFIX 3 false KV BSPLINE:KNOTS!
   5 0 ?do 4 0 ?do
      j s>f i s>f  j 3 * i 5 * + 7 mod s>f 2.0 f/  j 4 * i + XYZ
   loop loop  20 PLAIN-NET
   0.5 0.25 1.13 1.02 1.02 PATCH-COVERS
   2.0 0.25 1.08 1.02 1.02 PATCH-COVERS ;

\ The largest |C''| of ARC-A over 4097 parameters.
: ARC-BEND ( -- r )
   0.0 4097 0 ?do
      ARC-A i s>f 4096.0 f/ ARC-XY {: x:r y:r dx:r dy:r ddx:r ddy:r :}
      ddx ddy 0.0 FMATH:HYPOT3 FMATH:FMAX
   loop ;

\ A quarter cylinder of radius 3 and height 5: ARC-A along u, degree 1
\ along v; S_uu is the arc's C'', S_uv and S_vv 0.
: CYLINDER-BOUNDS ( -- )
   ARC-A 3.0 QUARTER!
   3 0 ?do 0.0 i SET-KNOT 1.0 i 3 + SET-KNOT loop
   0.0 0 V-KNOT 0.0 1 V-KNOT 1.0 2 V-KNOT 1.0 3 V-KNOT
   KNOTS-U 6 PREFIX 2 false KU BSPLINE:KNOTS!
   KNOTS-V 4 PREFIX 1 false KV BSPLINE:KNOTS!
   3 0 ?do 2 0 ?do
      ARC-A j 3 * GET  ARC-A j 3 * 1+ GET  i s>f 5.0 f*  j 2 * i + XYZ
      ARC-A j 3 * 2 + GET WEIGHTS j 2 * i + PUT
   loop loop
   POINTS 18 PREFIX WEIGHTS 6 PREFIX NT BSPLINE:NET!
   KU KV NT 0.5 0.5 BSPLINE:SURFACE-SPAN-BOUNDS {: uu:r uv:r vv:r :}
   uu ARC-BEND 3.9 COVERS  uv 10.001 ZERO-COVER  vv ROUNDING ZERO-COVER ;

\ A sphere octant of radius 2: the meridian ARC-A from (2, 0) to (0, 2)
\ in x z along u, turned by the unit arc ARC-B along v, pole (i, j) at
\ (mx_i ex_j, mx_i ey_j, mz_i) and weight a_i b_j.
: SPHERE! ( -- )
   ARC-A 2.0 QUARTER!  ARC-B 1.0 QUARTER!
   3 0 ?do
      0.0 i SET-KNOT 1.0 i 3 + SET-KNOT  0.0 i V-KNOT 1.0 i 3 + V-KNOT
   loop
   KNOTS-U 6 PREFIX 2 false KU BSPLINE:KNOTS!
   KNOTS-V 6 PREFIX 2 false KV BSPLINE:KNOTS!
   3 0 ?do 3 0 ?do
      ARC-A j 3 * GET  ARC-A j 3 * 1+ GET {: mx:r mz:r :}
      mx ARC-B i 3 * GET f*  mx ARC-B i 3 * 1+ GET f*  mz  j 3 * i + XYZ
      ARC-A j 3 * 2 + GET ARC-B i 3 * 2 + GET f*  WEIGHTS j 3 * i + PUT
   loop loop
   POINTS 27 PREFIX WEIGHTS 9 PREFIX NT BSPLINE:NET! ;

\ S = (M_x E, M_z) at (u, v), which SURFACE-AT's point agrees with, so
\ |S_uu| = |(M_x'' E, M_z'')|, |S_uv| = |M_x' E'| and |S_vv| = |M_x E''|.
: SPHERE-AT ( r r -- r r r )
   {: u:r v:r :}
   ARC-A u ARC-XY {: mx:r mz:r dmx:r dmz:r ddmx:r ddmz:r :}
   ARC-B v ARC-XY {: ex:r ey:r dex:r dey:r ddex:r ddey:r :}
   KU KV NT u v BSPLINE:SURFACE-AT 2drop 2drop 2drop {: x:r y:r z:r :}
   ROUNDING 4.0 f* {: tol:r :}
   x mx ex f* tol NEAR  y mx ey f* tol NEAR  z mz tol NEAR
   ddmx ex f* ddmx ey f* ddmz FMATH:HYPOT3
   dmx dex f* dmx dey f* 0.0 FMATH:HYPOT3
   mx ddex f* mx ddey f* 0.0 FMATH:HYPOT3 ;

: SPHERE-BOUNDS ( -- )
   SPHERE!
   0.0 0.0 0.0  65 0 ?do 65 0 ?do
      j s>f 64.0 f/ i s>f 64.0 f/ SPHERE-AT
      {: m1:r m2:r m3:r b1:r b2:r b3:r :}
      m1 b1 FMATH:FMAX  m2 b2 FMATH:FMAX  m3 b3 FMATH:FMAX
   loop loop {: uu:r uv:r vv:r :}
   KU KV NT 0.5 0.5 BSPLINE:SURFACE-SPAN-BOUNDS {: bu:r bm:r bv:r :}
   bu uu 6.13 COVERS  bm uv 6.23 COVERS  bv vv 6.13 COVERS ;

\ The periodic circle's knots: 13.75 moved three periods down lies in [1, 2].
: PERIODIC-ENDS ( -- )
   0.0 KNOTS-U 0 PUT  1 DOUBLES!  4.0 KNOTS-U 11 PUT
   KNOTS-U 12 PREFIX 2 true KU BSPLINE:KNOTS!
   KU 13.75 BSPLINE:SPAN-ENDS {: lo:r hi:r :}  lo 1.0 SAME  hi 2.0 SAME ;

\ After SPHERE-BOUNDS, with KV's 3 poles, a net of another count and a
\ parameter outside the range; a pole at infinity bounds nothing.
: BAD-SPAN-BOUNDS ( -- )
   3 BEZIER-KNOTS!
   4 0 ?do i s>f 0.0 0.0 i XYZ loop  INF 0.0 0.0 1 XYZ  4 PLAIN-NET
   KU NT 0.5 BSPLINE:CURVE-SPAN-BOUNDS {: c1:r c2:r :}
   c1 INF SAME  c2 INF SAME
   2 PLAIN-NET
   [: KU NT 0.5 BSPLINE:CURVE-SPAN-BOUNDS 2drop ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ
   [: KU KV NT 0.5 0.5 BSPLINE:SURFACE-SPAN-BOUNDS 2drop drop ;]
   BSPLINE:E-POLE-COUNT TTHROWSQ
   4 PLAIN-NET
   [: KU NT 1.5 BSPLINE:CURVE-SPAN-BOUNDS 2drop ;]
   BSPLINE:E-PARAMETER TTHROWSQ
   [: KU 1.5 BSPLINE:SPAN-ENDS 2drop ;] BSPLINE:E-PARAMETER TTHROWSQ ;

: SPAN-BOUNDS ( -- )
   LINE-BOUNDS CIRCLE-BOUNDS CUBIC-BOUNDS PERIODIC-ENDS BILINEAR-BOUNDS
   BICUBIC-BOUNDS CYLINDER-BOUNDS SPHERE-BOUNDS BAD-SPAN-BOUNDS ;

public
: RUN ( -- )
   T-RESET
   BEZIERS HIGH-DEGREE END-POLE CIRCLES FLAT SEAM RANDOM THROUGHS REJECTIONS PIECES SPLITS
   NEARESTS SURFACE-NEARESTS TURNINGS SPAN-BOUNDS CROSSINGS T-REPORT ;

;package

BSPLINE-TEST:RUN
