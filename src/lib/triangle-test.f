\ triangle-test.f - the squared distance from a point in each region of a
\ triangle (its face, each edge, each vertex) and from flat triangles, and
\ lines that cross a triangle inside, on each edge and behind their
\ origin, pass outside it, run parallel to it or in its plane, or have a
\ NaN or infinite direction, a needle in each corner order, and lines
\ through an edge two triangles share, one at the same t in two corner
\ orders. Every exact case is exact in binary64 and is compared bit for bit.
\ The interpolation bound with no weight, its rejections of a NaN, an
\ infinity and a q below 0, and for an acute, a right, an obtuse, a needle
\ and a collinear triangle, in three corner orders each, against the least
\ binary64 at or above the exact rational value, its bits written out.

require src/lib/test/assert.f
require src/lib/triangle.f
require src/lib/fmath.f
require src/lib/ieee754.f

package TRIANGLE-TEST

12 TYPED-BUFFER TRI r

\ Point k of TRI: 0 is p, 1 to 3 are the corners a, b and c.
: POINT! ( r r r n -- )
   {: x:r y:r z:r k:n :}
   k 3 * TRI {: q:^ :}
   x q !  y q cell+ !  z q 2 cells + ! ;

: SAME ( r r -- )
   {: got:r want:r :}
   got IEEE754:F64>BITS want IEEE754:F64>BITS T= ;

\ The squared distance from p x y z to TRI's triangle is want.
: DISTANCE ( r r r r -- )
   {: x:r y:r z:r want:r :}
   x y z 0 POINT!  0 TRI TRIANGLE:DISTANCE2 want SAME ;

\ A right triangle in the plane z = 3, its right angle at a.
: RIGHT ( -- )
   1.0 2.0 3.0 1 POINT!  5.0 2.0 3.0 2 POINT!  1.0 6.0 3.0 3 POINT! ;

: REGIONS ( -- )
   s" DISTANCE2 from each region of a triangle" T-LABEL
   RIGHT
   2.0 3.0 6.0 9.0 DISTANCE        \ face, over (2,3,3)
   3.0 -1.0 7.0 25.0 DISTANCE      \ edge ab, nearest (3,2,3)
   -2.0 4.0 3.0 9.0 DISTANCE       \ edge ac, nearest (1,4,3)
   4.0 5.0 4.0 3.0 DISTANCE        \ edge bc, nearest (3,4,3)
   0.0 0.0 5.0 9.0 DISTANCE        \ vertex a
   7.0 1.0 3.0 5.0 DISTANCE        \ vertex b
   0.0 9.0 5.0 14.0 DISTANCE       \ vertex c
   T-LABEL-CLEAR ;

\ Corners a and b at one point, then three corners on one line: the
\ distance to the nearest edge.
: NO-AREA ( -- )
   s" DISTANCE2 from a triangle of no area" T-LABEL
   1.0 2.0 3.0 1 POINT!  1.0 2.0 3.0 2 POINT!  1.0 6.0 3.0 3 POINT!
   2.0 4.0 3.0 1.0 DISTANCE
   1.0 2.0 3.0 1 POINT!  3.0 2.0 3.0 2 POINT!  5.0 2.0 3.0 3 POINT!
   4.0 3.0 3.0 1.0 DISTANCE
   T-LABEL-CLEAR ;

\ The binary64 corners of a line of tenths are not quite collinear: n.n
\ is 6.2e-32. The exact squared distance of these binary64 points is
\ 3.313069306930693.
: SLIVER ( -- )
   s" DISTANCE2 from a flat triangle with an area" T-LABEL
   -0.2 -0.3 -0.8 1 POINT!  1.0 0.3 1.9 2 POINT!
   -0.6 -0.5 -1.7 3 POINT!  0.7 -1.8 -1.7 0 POINT!
   0 TRI TRIANGLE:DISTANCE2 3.313069306930693 f- fabs
   0.000000000001 f<= TTRUE
   T-LABEL-CLEAR ;

\ The line's origin p is x y z.
: FROM ( r r r -- ) 0 POINT! ;

\ The line from p along dx dy dz crosses TRI's triangle at t want.
: CROSSES ( r r r r -- )
   {: dx:r dy:r dz:r want:r :}
   0 TRI dx dy dz TRIANGLE:CROSSING TTRUE want SAME ;

\ The line from p along dx dy dz misses TRI's triangle.
: MISSES ( r r r -- )
   {: dx:r dy:r dz:r :}
   0 TRI dx dy dz TRIANGLE:CROSSING TFALSE 0.0 SAME ;

: CROSSINGS ( -- )
   s" CROSSING inside, on edges, outside, parallel, in plane, behind, NaN, infinite" T-LABEL
   RIGHT
   2.0 3.0 0.0 FROM  0.5 0.5 2.0 1.5 CROSSES     \ inside, at (2.75,3.75,3)
   3.0 4.0 5.0 FROM  0.0 0.0 -2.0 1.0 CROSSES   \ on bc's middle
   3.0 2.0 5.0 FROM  0.0 0.0 -1.0 2.0 CROSSES   \ on ab's middle
   1.0 4.0 5.0 FROM  0.0 0.0 -1.0 2.0 CROSSES   \ on ac's middle
   5.0 6.0 0.0 FROM  0.0 0.0 1.0 MISSES         \ outside, past bc
   2.0 3.0 0.0 FROM  1.0 1.0 0.0 MISSES         \ parallel to the plane
   2.0 3.0 5.0 FROM  0.0 0.0 1.0 -2.0 CROSSES   \ behind p
   2.0 3.0 0.0 FROM  0.0 0.0 f/ 0.0 1.0 MISSES  \ a NaN direction
   2.0 3.0 0.0 FROM  0.0 0.0 1.0 0.0 f/ MISSES  \ an infinite direction
   2.0 3.0 3.0 FROM  1.0 1.0 0.0 MISSES         \ in the plane, through it
   T-LABEL-CLEAR ;

\ A needle 2^20 long and 2 wide, its corners a b c at points i j k.
: NEEDLE ( n n n -- )
   {: i:n j:n k:n :}
   0.0 0.0 0.0 i POINT!  1048576.0 1.0 0.0 j POINT!
   1048576.0 -1.0 0.0 k POINT! ;

\ A line about 2^-8 radians off the needle's plane crosses it at t = 1,
\ whichever corner is listed first.
: THIN ( -- )
   s" CROSSING a needle in each corner order" T-LABEL
   524032.0 0.0 1.0 FROM
   1 2 3 NEEDLE  256.0 0.0 -1.0 1.0 CROSSES
   3 1 2 NEEDLE  256.0 0.0 -1.0 1.0 CROSSES
   2 3 1 NEEDLE  256.0 0.0 -1.0 1.0 CROSSES
   T-LABEL-CLEAR ;

\ Two triangles that share the edge from (-4.3,6.2,7.8) to (3.3,1.6,-4.2),
\ wound alike as a mesh lists them: each runs that edge the other way.
: NEAR ( -- )
   -4.3 6.2 7.8 1 POINT!  3.3 1.6 -4.2 2 POINT!  3.5 6.7 -9.2 3 POINT! ;
: FAR ( -- )
   3.3 1.6 -4.2 1 POINT!  -4.3 6.2 7.8 2 POINT!  0.2 7.3 4.8 3 POINT! ;

\ The line from p along dx dy dz crosses NEAR or FAR.
: EITHER ( r r r -- )
   {: dx:r dy:r dz:r :}
   NEAR 0 TRI dx dy dz TRIANGLE:CROSSING nip
   FAR 0 TRI dx dy dz TRIANGLE:CROSSING nip  or TTRUE ;

\ The line from p along dx dy dz crosses FAR at one t, bit for bit,
\ listed from its first corner and from its last.
: ORDERS ( r r r -- )
   {: dx:r dy:r dz:r :}
   FAR 0 TRI dx dy dz TRIANGLE:CROSSING TTRUE
   0.2 7.3 4.8 1 POINT!  3.3 1.6 -4.2 2 POINT!  -4.3 6.2 7.8 3 POINT!
   0 TRI dx dy dz TRIANGLE:CROSSING TTRUE  SAME ;

\ Lines through the edge NEAR and FAR share: through its middle
\ (-0.5,3.9,1.8) at t = 1, in tenths no binary64 holds, and from its ends.
: SHARED ( -- )
   s" CROSSING lines through an edge two triangles share" T-LABEL
   1.2 -3.0 -4.4 FROM  -1.7 6.9 6.2 EITHER  -1.7 6.9 6.2 ORDERS
   -4.3 6.2 7.8 FROM  -1.7 6.9 6.2 EITHER
   3.3 1.6 -4.2 FROM  -1.7 6.9 6.2 EITHER
   T-LABEL-CLEAR ;

\ got is at least the binary64 of bits hi and at most 64 steps above it,
\ which 2^-47 of hi never exceeds.
: STEPS ( r n -- )
   {: got:r hi:n :}
   got IEEE754:F64>BITS hi - {: k:n :}
   k 0 >= TTRUE  k 64 <= TTRUE ;

\ The bound with qu = qv = 0 is 0, whatever the corners.
: UNWEIGHTED ( -- )
   s" INTERPOLATION-BOUND with no weight" T-LABEL
   0.0 0.0 1.0 0.0 0.0 1.0 0.0 0.0 TRIANGLE:INTERPOLATION-BOUND 0.0 SAME
   -7.5 3.0 1000000000.0 2.0 4.0 -1000000000.0 0.0 0.0
   TRIANGLE:INTERPOLATION-BOUND 0.0 SAME
   T-LABEL-CLEAR ;

\ The bound of corners a b c, then b c a, then c a b, under qu qv is
\ STEPS from hi: across the orders the obtuse corner, the middle point
\ and the right triangle's hypotenuse take each place.
: EACH-ORDER ( r r r r r r r r n -- )
   {: au:r av:r bu:r bv:r cu:r cv:r qu:r qv:r hi:n :}
   au av bu bv cu cv qu qv TRIANGLE:INTERPOLATION-BOUND
   hi STEPS
   bu bv cu cv au av qu qv TRIANGLE:INTERPOLATION-BOUND
   hi STEPS
   cu cv au av bu bv qu qv TRIANGLE:INTERPOLATION-BOUND
   hi STEPS ;

\ Exact values: acute 529/160, its circumcircle; right at a in the metric
\ 9/8, its dot rounding above 0, so through the circumcircle; obtuse at c
\ 75/8; a needle, acute in the metric, (2^39 + 3)^2 / 2^42.
: SHAPES ( -- )
   s" INTERPOLATION-BOUND of acute, right, obtuse and needle triangles" T-LABEL
   0.0 0.0 2.0 0.0 1.0 2.0 3.0 5.0
   $400A733333333334 EACH-ORDER
   0.0 0.0 1.0 2.0 1.0 -1.0 2.0 1.0
   $3FF2000000000000 EACH-ORDER
   0.0 0.0 5.0 0.0 1.0 1.0 3.0 7.0
   $4022C00000000000 EACH-ORDER
   0.0 0.0 1048576.0 1.0 1048576.0 -1.0 0.5 3.0
   $423000000000C001 EACH-ORDER
   T-LABEL-CLEAR ;

\ Collinear: 63/8, its longest side squared over 8.
: COLLINEAR ( -- )
   s" INTERPOLATION-BOUND of a collinear triangle" T-LABEL
   0.0 0.0 1.0 1.0 3.0 3.0 2.0 5.0
   $401F800000000000 EACH-ORDER
   T-LABEL-CLEAR ;

: NAN ( -- r ) 0.0 0.0 f/ ;
: INF ( -- r ) 1.0 0.0 f/ ;

\ A NaN corner under zero weights, an infinite corner, a q below 0 and
\ an infinite q are rejected.
: DOMAIN ( -- )
   s" INTERPOLATION-BOUND of a NaN, an infinity and a q below 0" T-LABEL
   [: 0.0 NAN 1.0 0.0 0.0 1.0 0.0 0.0
      TRIANGLE:INTERPOLATION-BOUND fdrop ;] FMATH:E-DOMAIN TTHROWSQ
   [: 0.0 0.0 1.0 0.0 INF 1.0 1.0 1.0
      TRIANGLE:INTERPOLATION-BOUND fdrop ;] FMATH:E-DOMAIN TTHROWSQ
   [: 0.0 0.0 1.0 0.0 0.0 1.0 1.0 -1.0
      TRIANGLE:INTERPOLATION-BOUND fdrop ;] FMATH:E-DOMAIN TTHROWSQ
   [: 0.0 0.0 1.0 0.0 0.0 1.0 INF 1.0
      TRIANGLE:INTERPOLATION-BOUND fdrop ;] FMATH:E-DOMAIN TTHROWSQ
   T-LABEL-CLEAR ;

public

: RUN ( -- )
   T-RESET
   REGIONS
   NO-AREA
   SLIVER
   CROSSINGS
   THIN
   SHARED
   UNWEIGHTED
   SHAPES
   COLLINEAR
   DOMAIN
   T-REPORT ;

;package

TRIANGLE-TEST:RUN
