\ affine-test.f - rotations about a line and their composition with a
\ transform, against closed-form matrices, and by property: a rotation keeps
\ distances and its axis, and the opposite angle undoes it. A rotation by an
\ exact cosine and sine maps a point exactly, and so does the identity.

require src/lib/test/assert.f
require src/lib/affine.f
require src/lib/fmath.f
require src/lib/fmt.f
require src/lib/ieee754.f
require src/lib/property.f

package AFFINE-TEST

12 TYPED-BUFFER TM r
12 TYPED-BUFFER UM r

: TOL ( -- r ) 0.000000000001 ;

: NEAR? ( r r -- bool ) f- fabs TOL f<= ;

: NEAR ( r r -- ) NEAR? TTRUE ;

: NEAR3 ( r r r r r r -- )
   {: x:r y:r z:r u:r v:r w:r :}
   x u NEAR  y v NEAR  z w NEAR ;

\ A transform that is neither orthogonal nor fixed at the origin.
: SKEWED! ( ^r -- )
   {: m:^ :}
   12 0 ?do i s>f 0.25 f* 0.5 f- m i cells + ! loop
   2.0 m ! ;

: ROW@ ( ^r n -- r r r r )
   {: m:^ row:n :}
   m row 4 * cells + {: p:^ :}
   p @  p cell+ @  p 2 cells + @  p 3 cells + @ ;

: QUARTER ( -- r ) FMATH:PI 0.5 f* ;

: RT3 ( -- r ) 1.0 3.0 fsqrt f/ ;

\ About +z through (1,0,0): (2,0,0) lands on (1,1,0).
: QUARTER-Z ( -- )
   0 TM AFFINE:IDENTITY
   0 TM 1.0 0.0 0.0 0.0 0.0 1.0 QUARTER AFFINE:ROTATE
   0 TM 2.0 0.0 0.0 AFFINE:MAP 1.0 1.0 0.0 NEAR3 ;

\ Each of got x y z has want's bits.
: EXACT3 ( r r r r r r -- )
   {: x:r y:r z:r u:r v:r w:r :}
   x IEEE754:F64>BITS u IEEE754:F64>BITS T=
   y IEEE754:F64>BITS v IEEE754:F64>BITS T=
   z IEEE754:F64>BITS w IEEE754:F64>BITS T= ;

\ About +z through the origin by cosine c and sine s, the image of (1,0,0).
: TURN-X ( r r -- r r r )
   {: c:r s:r :}
   0 TM AFFINE:IDENTITY
   0 TM 0.0 0.0 0.0 0.0 0.0 1.0 c s AFFINE:ROTATE-COS-SIN
   0 TM 1.0 0.0 0.0 AFFINE:MAP ;

\ A quarter turn by (0,1) and a half turn by (-1,0) land exactly on an axis.
: EXACT-TURNS ( -- )
   0.0 1.0 TURN-X 0.0 1.0 0.0 EXACT3
   -1.0 0.0 TURN-X -1.0 0.0 0.0 EXACT3 ;

\ The identity maps a point to itself, bit for bit, over a skewed transform.
: IDENTITY-MAP ( -- )
   0 TM SKEWED!  0 TM AFFINE:IDENTITY
   0 TM 0.3 -1.2 2.5 AFFINE:MAP 0.3 -1.2 2.5 EXACT3 ;

\ A third of a turn about (1,1,1) cycles the axes: x to y, y to z, z to x.
: THIRD-DIAGONAL ( -- )
   0 TM AFFINE:IDENTITY
   0 TM 0.0 0.0 0.0 RT3 RT3 RT3
   FMATH:PI 2.0 f* 3.0 f/ AFFINE:ROTATE
   0 TM 0 ROW@ 0.0 NEAR 0.0 0.0 1.0 NEAR3
   0 TM 1 ROW@ 0.0 NEAR 1.0 0.0 0.0 NEAR3
   0 TM 2 ROW@ 0.0 NEAR 0.0 1.0 0.0 NEAR3 ;

\ A quarter turn about (2,3,6)/7 through (1,2,3): 49 A is
\ 4 -36 33 / 48 9 4 / -9 32 36, and 49 t is 18 20 -16.
: AT49 ( n n -- )
   {: idx:n want:n :}
   0 TM idx cells + @ want s>f 49.0 f/ NEAR ;

: SEVENTH ( n -- r ) s>f 7.0 f/ ;

: QUARTER-SKEW ( -- )
   0 TM AFFINE:IDENTITY
   0 TM 1.0 2.0 3.0 2 SEVENTH 3 SEVENTH 6 SEVENTH
   QUARTER AFFINE:ROTATE
   0 4 AT49 1 -36 AT49 2 33 AT49 3 18 AT49
   4 48 AT49 5 9 AT49 6 4 AT49 7 20 AT49
   8 -9 AT49 9 32 AT49 10 36 AT49 11 -16 AT49 ;

\ The test's skew axis: through (1,2,3) along (1,2,2)/3.
: SKEW-TURN ( ^r r -- )
   {: m:^ angle:r :}
   m 1.0 2.0 3.0
   1.0 3.0 f/ 2.0 3.0 f/ 2.0 3.0 f/
   angle AFFINE:ROTATE ;

\ R∘T maps q where R maps T's image of q.
: COMPOSED ( -- )
   0 UM AFFINE:IDENTITY  0 UM 0.7 SKEW-TURN
   0 TM SKEWED!
   0 TM 0.3 -1.2 2.5 AFFINE:MAP {: x:r y:r z:r :}
   0 TM 0.7 SKEW-TURN
   0 TM 0.3 -1.2 2.5 AFFINE:MAP
   0 UM x y z AFFINE:MAP NEAR3 ;

\ A property case draws a line through a point, an angle and three points,
\ one on the line. Coordinates are eighths in -8..8, a direction's
\ components whole numbers in -8..8 scaled to unit length, all zero the z
\ axis, and the angle a multiple of 2pi/TURN-STEPS inside (-2pi, 2pi).
64 constant EIGHTHS
8 constant DIRECTION-MOST
1000000 constant TURN-STEPS
500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

0 constant PIVOT
1 constant AXIS
2 constant FIRST
3 constant SECOND
4 constant ON-AXIS

\ Each slot is three coordinates.
15 TYPED-BUFFER SLOTS r
TYPED-VARIABLE ANGLE r

: SLOT@ ( n -- r r r )
   {: slot:n :}
   slot 3 * SLOTS {: p:^ :}
   p @  p cell+ @  p 2 cells + @ ;

: SLOT! ( r r r n -- )
   {: x:r y:r z:r slot:n :}
   slot 3 * SLOTS {: p:^ :}
   x p !  y p cell+ !  z p 2 cells + ! ;

\ A draw in -most..most that a zero draw makes zero.
: SIGNED ( n -- n )
   2 * 1+ PROP:RND% {: u:n :}
   u 1 and 0<> if u 1+ 2 / negate else u 2 / then ;

: NOTE-INT ( n -- ) s"  " PROP:NOTE  FMT:INT$ PROP:NOTE ;

\ Three signed draws, noted after the label.
: DRAW3 ( str n -- n n n )
   {: label:str most:n :}
   most SIGNED  most SIGNED  most SIGNED {: x:n y:n z:n :}
   label PROP:NOTE  x NOTE-INT  y NOTE-INT  z NOTE-INT
   s" ; " PROP:NOTE  x y z ;

: DRAW-POINT ( str n -- )
   {: label:str slot:n :}
   label EIGHTHS DRAW3 {: x:n y:n z:n :}
   x s>f 8.0 f/  y s>f 8.0 f/  z s>f 8.0 f/  slot SLOT! ;

: UNIT ( n n n -- r r r )
   {: x:n y:n z:n :}
   x 0= y 0= and z 0= and if 0.0 0.0 1.0 exit then
   x x * y y * + z z * + s>f fsqrt {: len:r :}
   x s>f len f/  y s>f len f/  z s>f len f/ ;

: DRAW-ANGLE ( -- )
   TURN-STEPS 1- SIGNED {: k:n :}
   s" angle steps " k PROP:NOTE-N
   k s>f FMATH:PI 2.0 f* f*  TURN-STEPS s>f f/  ANGLE ! ;

\ The pivot plus the drawn eighths along the unit direction.
: DRAW-ON-AXIS ( -- )
   EIGHTHS SIGNED {: k:n :}
   s" along " k PROP:NOTE-N
   k s>f 8.0 f/ {: t:r :}
   PIVOT SLOT@ AXIS SLOT@ {: px:r py:r pz:r dx:r dy:r dz:r :}
   dx t f* px f+  dy t f* py f+  dz t f* pz f+  ON-AXIS SLOT! ;

: DRAW-CASE ( -- )
   s" pivot" PIVOT DRAW-POINT
   s" direction" DIRECTION-MOST DRAW3 UNIT AXIS SLOT!
   DRAW-ANGLE
   s" q" FIRST DRAW-POINT  s" r" SECOND DRAW-POINT
   DRAW-ON-AXIS ;

\ Rotates TM by the angle about the case's line.
: TURN ( r -- )
   {: angle:r :}
   0 TM PIVOT SLOT@ AXIS SLOT@ angle AFFINE:ROTATE ;

: IMAGE ( n -- r r r )
   {: slot:n :}
   0 TM slot SLOT@ AFFINE:MAP ;

: SQUARE ( r -- r ) {: a:r :} a a f* ;

: DISTANCE ( r r r r r r -- r )
   {: x:r y:r z:r u:r v:r w:r :}
   x u f- SQUARE  y v f- SQUARE f+  z w f- SQUARE f+  fsqrt ;

: NEAR3? ( r r r r r r -- bool )
   {: x:r y:r z:r u:r v:r w:r :}
   x u NEAR?  y v NEAR? and  z w NEAR? and ;

\ Notes the law when it fails.
: HOLDS? ( bool str -- bool )
   {: ok:bool law:str :}
   ok if true exit then
   s" breaks " PROP:NOTE  law PROP:NOTE  false ;

: KEEPS-DISTANCE? ( -- bool )
   FIRST SLOT@ SECOND SLOT@ DISTANCE
   FIRST IMAGE SECOND IMAGE DISTANCE NEAR? ;

: FIXES-AXIS? ( -- bool )
   ON-AXIS IMAGE ON-AXIS SLOT@ NEAR3? ;

: IDENTITY? ( -- bool )
   0 UM AFFINE:IDENTITY
   true 12 0 ?do i TM @  i UM @ NEAR? and loop ;

: ROTATION-OK? ( -- bool )
   DRAW-CASE
   0 TM AFFINE:IDENTITY  ANGLE @ TURN
   KEEPS-DISTANCE? s" distance" HOLDS?
   FIXES-AXIS? s" axis" HOLDS? and
   ANGLE @ fnegate TURN  IDENTITY? s" undo" HOLDS? and ;

: PROPERTIES ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" ROTATE keeps distances and its axis, and the opposite angle undoes it"
   T-LABEL
   PROPERTY-RUN [: ROTATION-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

public

: RUN ( -- )
   T-RESET
   QUARTER-Z
   THIRD-DIAGONAL
   QUARTER-SKEW
   COMPOSED
   EXACT-TURNS
   IDENTITY-MAP
   PROPERTIES
   T-REPORT ;

;package

AFFINE-TEST:RUN
