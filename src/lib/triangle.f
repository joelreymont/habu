\ triangle.f - binary64 triangles in 3D: the squared distance from a point
\ to one, and where a line crosses one.
\ Both words read twelve binary64 cells, four points x y z each: p, then
\ the triangle's corners a, b and c. n is (b - a) x (c - a).
\ DISTANCE2 is Ericson's closest point on a triangle: p's projections on
\ the edges pick the vertex, edge or face whose Voronoi region holds p.
\ On the face it answers p's squared height over the plane,
\ (ap.n)^2 / n.n, not the barycentric point, whose rounded weights a thin
\ triangle spoils.
\ A triangle is flat when n.n <= 2^-52 |b - a|^2 |c - a|^2, the sine s of
\ its angle at a at most 2^-26. Each of its points lies within s/2 times
\ its longest edge L of an edge, and rounding moves the face answer by a
\ few times 2^-53 |ap| / s: at s = 2^-26 and |ap| = L the two are alike.
\ CROSSING is the watertight test of Woop, Benthin and Wald (2013): it
\ turns the axes so d's largest part is z, shears each corner less p
\ along d onto z = 0, and weighs each corner by the 2 x 2 determinant of
\ the other two, the line crossing where no two weights differ in sign.
\ A corner's shear reads only that corner, p and d, and rounding can make
\ a determinant 0 but never flip its sign. A 0 counts as on the edge, so
\ no wider-precision retry of it is needed: for one p and d, a line
\ through a surface at an edge two of its triangles share, or at a corner
\ its triangles share all round, crosses at least one, and a walk along
\ a line from face to face never slips between them.
\ STORAGE CLASS. CALLER-OWNED: the points live in the caller's memory; the
\ module keeps no state.

require src/lib/fmath.f

package TRIANGLE

private

\ Point k of the twelve cells at m: 0 is p, 1 to 3 are a, b and c.
: POINT ( ^r n -- r r r )
   {: m:^ k:n :}
   m k 3 * cells + {: q:^ :}
   q @  q cell+ @  q 2 cells + @ ;

: LESS ( r r r r r r -- r r r )
   {: x:r y:r z:r u:r v:r w:r :}
   x u f-  y v f-  z w f- ;

\ Point i of m less its point j.
: SIDE ( ^r n n -- r r r )
   {: m:^ i:n j:n :}
   m i POINT  m j POINT LESS ;

: DOT ( r r r r r r -- r )
   {: x:r y:r z:r u:r v:r w:r :}
   x u f*  y v f* f+  z w f* f+ ;

: CROSS ( r r r r r r -- r r r )
   {: x:r y:r z:r u:r v:r w:r :}
   y w f* z v f* f-  z u f* x w f* f-  x v f* y u f* f- ;

: SCALE ( r r r r -- r r r )
   {: x:r y:r z:r k:r :}
   x k f*  y k f*  z k f* ;

: NORM2 ( r r r -- r )
   {: x:r y:r z:r :}
   x y z x y z DOT ;

\ Whether x is at most 2^-52 y.
: NEGLIGIBLE? ( r r -- bool )
   1 52 lshift s>f f/ f<= ;

: NORMAL ( ^r -- r r r )
   {: m:^ :}
   m 2 1 SIDE  m 3 1 SIDE CROSS ;

: FLAT? ( ^r -- bool )
   {: m:^ :}
   m NORMAL NORM2
   m 2 1 SIDE NORM2  m 3 1 SIDE NORM2 f*  NEGLIGIBLE? ;

\ The share of w along e, clamped to the segment: 0 for an e of no length.
: ALONG ( r r r r r r -- r )
   {: wx:r wy:r wz:r ex:r ey:r ez:r :}
   ex ey ez NORM2 {: ee:r :}
   ee 0.0 f<= if 0.0 exit then
   wx wy wz ex ey ez DOT ee f/  0.0 FMATH:FMAX 1.0 FMATH:FMIN ;

\ The squared distance from p to the segment from point i to point j.
: SEGMENT2 ( ^r n n -- r )
   {: m:^ i:n j:n :}
   m 0 i SIDE {: wx:r wy:r wz:r :}
   m j i SIDE {: ex:r ey:r ez:r :}
   wx wy wz ex ey ez ALONG {: t:r :}
   wx wy wz  ex ey ez t SCALE LESS NORM2 ;

\ The squared distance from p to the nearest edge.
: EDGES2 ( ^r -- r )
   {: m:^ :}
   m 1 2 SEGMENT2  m 2 3 SEGMENT2 FMATH:FMIN
   m 3 1 SEGMENT2 FMATH:FMIN ;

\ (point e - a) . (p - point k): Ericson's d1 to d6.
: EDGE-DOT ( ^r n n -- r )
   {: m:^ e:n k:n :}
   m e 1 SIDE  m 0 k SIDE DOT ;

\ Whether xy - zw <= 0 with x >= 0 and z <= 0: Ericson's test of edge ab
\ (d1 d4 d3 d2) and of edge ac (d2 d5 d6 d1).
: EDGE? ( r r r r -- bool )
   {: x:r y:r z:r w:r :}
   x y f* z w f* f- 0.0 f<=  x 0.0 f>= and  z 0.0 f<= and ;

\ Ericson's test of edge bc from d3 d4 d5 d6.
: BC? ( r r r r -- bool )
   {: d3:r d4:r d5:r d6:r :}
   d3 d6 f* d5 d4 f* f- 0.0 f<=
   d4 d3 f- 0.0 f>= and  d6 d5 f- 0.0 f<= and ;

\ Ericson's Voronoi region of p from d1 to d6: the points i and j that end
\ the segment holding p's nearest point, i = j at a corner, and false, or
\ 0 0 and true on the face.
: REGION ( r r r r r r -- n n bool )
   {: d1:r d2:r d3:r d4:r d5:r d6:r :}
   d1 0.0 f<= d2 0.0 f<= and if 1 1 false exit then
   d3 0.0 f>= d4 d3 f<= and if 2 2 false exit then
   d1 d4 d3 d2 EDGE? if 1 2 false exit then
   d6 0.0 f>= d5 d6 f<= and if 3 3 false exit then
   d2 d5 d6 d1 EDGE? if 1 3 false exit then
   d3 d4 d5 d6 BC? if 2 3 false exit then
   0 0 true ;

: HEIGHT2 ( ^r -- r )
   {: m:^ :}
   m NORMAL {: nx:r ny:r nz:r :}
   m 0 1 SIDE nx ny nz DOT {: h:r :}
   h h f*  nx ny nz NORM2 f/ ;

\ Whether the twelve cells at m and x y z are all finite.
: ALL-FINITE? ( ^r r r r -- bool )
   {: m:^ x:r y:r z:r :}
   x FMATH:FINITE?  y FMATH:FINITE? and  z FMATH:FINITE? and
   12 0 do  m i cells + @ FMATH:FINITE? and  loop ;

\ Whether point i comes before point j: by x, then y, then z.
: BEFORE? ( ^r n n -- bool )
   {: m:^ i:n j:n :}
   m i POINT  m j POINT {: x:r y:r z:r u:r v:r w:r :}
   x u f= 0= if x u f< exit then
   y v f= 0= if y v f< exit then
   z w f< ;

\ Corners 1 to 3 in BEFORE? order: every order of the same corners
\ computes the same.
: ORDER ( ^r -- n n n )
   {: m:^ :}
   m 2 1 BEFORE? if 2 1 else 1 2 then {: i:n j:n :}
   m 3 i BEFORE? if 3 i j exit then
   m 3 j BEFORE? if i 3 j exit then
   i j 3 ;

\ The axis, 0 to 2 for x to z, along which |x y z| is largest.
: AXIS ( r r r -- n )
   {: x:r y:r z:r :}
   x fabs y fabs z fabs {: ax:r ay:r az:r :}
   ax ay f>= ax az f>= and if 0 exit then
   ay az f>= if 1 exit then
   2 ;

\ x y z turned so that axis k comes last.
: TURN ( r r r n -- r r r )
   {: x:r y:r z:r k:n :}
   k 0 = if y z x exit then
   k 1 = if z x y exit then
   x y z ;

\ Point i less p along axis k.
: DEPTH ( ^r n n -- r )
   {: m:^ i:n k:n :}
   m i 3 * k + cells + @  m k cells + @ f- ;

\ Point i less p, turned by k and sheared onto z = 0 along the line,
\ whose x and y are sx and sy times its z.
: SHEAR ( ^r n n r r -- r r )
   {: m:^ i:n k:n sx:r sy:r :}
   m i 0 SIDE k TURN {: x:r y:r z:r :}
   x sx z f* f-  y sy z f* f- ;

\ The 2 x 2 determinant of sheared corners q and r, the weight of the
\ corner before them: swapping q and r negates it exactly.
: EDGE ( r r r r -- r )
   {: qx:r qy:r rx:r ry:r :}
   rx qy f*  ry qx f* f- ;

\ The weights of sheared corners a, b and c.
: WEIGHTS ( r r r r r r -- r r r )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   bx by cx cy EDGE  cx cy ax ay EDGE  ax ay bx by EDGE ;

\ Whether no two of x y z differ in sign: false for a NaN.
: ONE-SIDE? ( r r r -- bool )
   {: x:r y:r z:r :}
   x 0.0 f>=  y 0.0 f>= and  z 0.0 f>= and
   x 0.0 f<=  y 0.0 f<= and  z 0.0 f<= and  or ;

\ The line's t from the corners' weights u v w and the t at which it
\ reaches each one's depth, ta tb tc, and true; 0 and false when two
\ weights differ in sign, one is NaN or all are 0.
: ACROSS ( r r r r r r -- r bool )
   {: u:r v:r w:r ta:r tb:r tc:r :}
   u v w ONE-SIDE? 0= if 0.0 false exit then
   u v f+ w f+ {: det:r :}
   det f0= if 0.0 false exit then
   u v w ta tb tc DOT det f/ true ;

\ CROSSING in the axes turned by k, from turned d's x/z, y/z and z.
: TURNED ( ^r n r r r -- r bool )
   {: m:^ k:n sx:r sy:r dz:r :}
   m ORDER {: a:n b:n c:n :}
   m a k sx sy SHEAR  m b k sx sy SHEAR  m c k sx sy SHEAR
   WEIGHTS
   m a k DEPTH dz f/  m b k DEPTH dz f/  m c k DEPTH dz f/
   ACROSS ;

public

\ The squared distance from p to the triangle abc, the twelve cells at m.
\ A flat triangle, one of no area included, answers the squared distance
\ to its nearest edge.
: DISTANCE2 ( ^r -- r )
   {: m:^ :}
   m FLAT? if m EDGES2 exit then
   m 2 1 EDGE-DOT  m 3 1 EDGE-DOT  m 2 2 EDGE-DOT
   m 3 2 EDGE-DOT  m 2 3 EDGE-DOT  m 3 3 EDGE-DOT
   REGION if 2drop m HEIGHT2 exit then
   {: i:n j:n :}
   m i j SEGMENT2 ;

\ The line p + t d, p the first three cells at m and d dx dy dz, against
\ the triangle abc of the next nine: t and true when the line crosses it
\ inside or on its edges, t below 0 included, the same in every corner
\ order; 0 and false when it passes outside, when the triangle's shadow
\ along d has no area (a triangle of no area, or a line parallel to its
\ plane, as rounding of the shadow decides), or when an input is NaN or
\ infinite.
: CROSSING ( ^r r r r -- r bool )
   {: m:^ dx:r dy:r dz:r :}
   m dx dy dz ALL-FINITE? 0= if 0.0 false exit then
   dx dy dz AXIS {: k:n :}
   dx dy dz k TURN {: x:r y:r z:r :}
   m k  x z f/  y z f/  z TURNED ;

;package
