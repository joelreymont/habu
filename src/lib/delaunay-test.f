\ delaunay-test.f - constrained Delaunay triangulations checked against
\ the properties that define one: every triangle counterclockwise, each
\ directed edge in one triangle, every segment and loop edge a chain of
\ edges through the points on it, every other edge with a triangle on
\ each side passing the exact in-circle test, a one-sided edge a loop
\ edge when loops are given, the points kept all but those outside, the
\ points less the edges plus the triangles 1 less the holes (Euler), and
\ the triangles' area the region's (the loops' signed area, or the convex
\ hull's by Andrew's monotone chain) within outward-rounded bounds.
\ Too few or collinear points answer no triangle, and each rejection is
\ checked by its code.

require src/lib/test/assert.f
require src/lib/delaunay.f
require src/lib/predicates.f
require src/lib/fmath.f
require src/lib/ieee754.f
require src/lib/arena.f
require src/lib/span.f
require src/lib/sort.f

package DELAUNAY-TEST

4096 constant MOST
MOST 2 * TYPED-BUFFER PT r
MOST TYPED-BUFFER SEG n
MOST TYPED-BUFFER RING n
MOST 6 * TYPED-BUFFER HALF n
MOST 4 * TYPED-BUFFER FIXED n
MOST TYPED-BUFFER CHAIN n
MOST TYPED-BUFFER USED n
variable NP  variable NS  variable NR
variable NH  variable NX  variable NC
variable HOLES  variable OUTSIDE  variable SEED

: RESET ( -- )
   0 NP !  0 NS !  0 NR !  0 HOLES !  0 OUTSIDE ! ;

: P+ ( r r -- )
   {: x:r y:r :}
   x NP @ 2 * PT !  y NP @ 2 * 1+ PT !  1 NP +! ;
: S+ ( n n -- )
   {: a:n b:n :}
   a NS @ SEG !  b NS @ 1+ SEG !  2 NS +! ;
: R+ ( n -- ) NR @ RING !  1 NR +! ;

: CELLS$ ( ^n n -- str )
   {: p:^ k:n :}
   p byte-view k cells SPAN:MAKE SPAN:$ ;
: POINTS ( -- str ) 0 PT byte-view NP @ 2 * cells SPAN:MAKE SPAN:$ ;
: SEGMENTS ( -- str ) 0 SEG NS @ CELLS$ ;
: LOOPS ( -- str ) 0 RING NR @ CELLS$ ;

: XY ( n -- r r ) 2 * dup PT @ swap 1+ PT @ ;
: ORIENT ( n n n -- n )
   {: a:n b:n c:n :}
   a XY b XY c XY PREDICATES:ORIENT2 ;

\ Whether point p comes before point q: by x, then y.
: BEFORE? ( n n -- bool )
   {: p:n q:n :}
   p XY q XY {: x:r y:r u:r v:r :}
   x u f= if y v f< exit then
   x u f< ;

\ Whether c lies strictly inside the segment from a to b.
: ON? ( n n n -- bool )
   {: a:n b:n c:n :}
   a b c ORIENT 0<> if false exit then
   a c BEFORE? c b BEFORE? and  b c BEFORE? c a BEFORE? and  or ;

\ The triangles' cells.
: TRI ( str n -- n ) cells swap STR:DATA CELL-VIEW + @ ;

\ A directed edge a b of the triangle with third point c, as one cell.
: HALF-KEY ( n n n -- n ) {: a:n b:n c:n :} a NP @ * b + NP @ * c + ;
: EDGE-KEY ( n n -- n ) {: a:n b:n :} a b min NP @ * a b max + ;

\ The place of the first of k sorted cells at p not below key.
: FIRST ( ^n n n -- n )
   {: p:^ k:n key:n :}
   0 k [: cells p + @ key < ;] SORT:PARTITION-POINT ;

\ The third point of the directed edge a b's triangle, or -1.
: THIRD ( n n -- n )
   {: a:n b:n :}
   a b 0 HALF-KEY {: lo:n :}
   0 HALF NH @ lo FIRST {: k:n :}
   k NH @ >= if -1 exit then
   k HALF @ {: v:n :}
   v lo - NP @ >= if -1 exit then
   v lo - ;

\ Whether the edge a b lies on a segment or loop edge.
: FIXED? ( n n -- bool )
   EDGE-KEY {: key:n :}
   0 FIXED NX @ key FIRST {: k:n :}
   k NX @ < if k FIXED @ key = exit then
   false ;

\ Every triangle counterclockwise over the points; its directed edges
\ sorted into HALF, its points into USED.
: SHAPES ( str -- )
   {: t:str :}
   NP @ 0 ?do 0 i USED ! loop
   0 NH !
   t STR:LEN 3 cells / 0 ?do
      t i 3 * TRI {: a:n :}  t i 3 * 1+ TRI {: b:n :}
      t i 3 * 2 + TRI {: c:n :}
      a b c ORIENT 1 T=
      a b c HALF-KEY NH @ HALF !  b c a HALF-KEY NH @ 1+ HALF !
      c a b HALF-KEY NH @ 2 + HALF !  3 NH +!
      1 a USED !  1 b USED !  1 c USED !
   loop
   0 HALF NH @ [: < ;] SORT:SORT! ;

\ No directed edge twice: each is one triangle's.
: ONCE ( -- )
   NH @ 1 ?do
      i 1- HALF @ NP @ /  i HALF @ NP @ /  <> TTRUE
   loop ;

\ The points on the segment from a to b, a and b too, sorted along it
\ into CHAIN.
: COLLECT ( n n -- )
   {: a:n b:n :}
   0 NC !
   a 0 CHAIN !  b 1 CHAIN !  2 NC !
   NP @ 0 ?do
      a b i ON? if i NC @ CHAIN !  1 NC +! then
   loop
   0 CHAIN NC @ [: BEFORE? ;] SORT:SORT! ;

\ The segment from a to b a chain of edges, each kept in FIXED.
: FIX ( n n -- )
   COLLECT
   NC @ 1 ?do
      i 1- CHAIN @ {: p:n :}  i CHAIN @ {: q:n :}
      p q THIRD 0 >=  q p THIRD 0 >= or TTRUE
      p q EDGE-KEY NX @ FIXED !  1 NX +!
   loop ;

\ The place of the repeat closing the loop at place start.
: CLOSER ( n -- n )
   {: start:n :}
   start begin 1+ dup RING @ start RING @ = until ;

\ Every segment and loop edge a chain of edges, their edges sorted into
\ FIXED.
: CONSTRAINTS ( -- )
   0 NX !
   NS @ 2 / 0 ?do i 2 * SEG @  i 2 * 1+ SEG @  FIX loop
   0 begin dup NR @ < while
      dup CLOSER {: j:n :}
      j swap ?do i RING @  i 1+ RING @  FIX loop
      j 1+
   repeat drop
   0 FIXED NX @ [: < ;] SORT:SORT! ;

\ The directed edge a b with third point c: Delaunay against the
\ triangle across it unless a constraint; a loop edge when it has none
\ and loops are given. Answers 1 for an edge with a triangle across.
: EDGE ( n n n -- n )
   {: a:n b:n c:n :}
   b a THIRD {: d:n :}
   d 0 < if
      NR @ 0 > if a b FIXED? TTRUE then
      0 exit
   then
   a b FIXED? 0= if
      a XY b XY c XY d XY PREDICATES:INCIRCLE 0 <= TTRUE
   then
   1 ;

\ The directed edges with a triangle across, then those with none.
: EDGES ( -- n n )
   0 0  NH @ 0 ?do
      i HALF @ {: k:n :}
      k NP @ / NP @ /  k NP @ / NP @ mod  k NP @ mod  EDGE
      dup 0= bool>n negate  {: lone:n :}  rot + swap lone +
   loop ;

: KEPT ( -- n ) 0 NP @ 0 ?do i USED @ + loop ;

\ The points kept, less the edges, plus the triangles: 1 less the holes.
: EULER ( str -- )
   {: t:str :}
   EDGES {: inner:n lone:n :}
   KEPT NP @ OUTSIDE @ - T=
   KEPT  inner 2 / lone + -  t STR:LEN 3 cells / +  1 HOLES @ - T= ;

\ Outward-rounded arithmetic: a value and a bound on its error.
: TIMES ( r r r r -- r r ) FMATH:MUL-BOUND ;
: PLUS ( r r r r -- r r ) FMATH:ADD-BOUND ;
: MINUS ( r r r r -- r r ) FMATH:SUB-BOUND ;

\ x_a y_b - x_b y_a, bounded: the shoelace term of the edge a b.
: LACE ( n n -- r r )
   {: a:n b:n :}
   a XY b XY {: ax:r ay:r bx:r by:r :}
   ax 0.0 by 0.0 TIMES  bx 0.0 ay 0.0 TIMES  MINUS ;

\ Twice the area of triangle a b c, bounded.
: TWICE ( n n n -- r r )
   {: a:n b:n c:n :}
   a b LACE  b c LACE PLUS  c a LACE PLUS ;

: TRIANGLES-AREA ( str -- r r )
   {: t:str :}
   0.0 0.0
   t STR:LEN 3 cells / 0 ?do
      t i 3 * TRI  t i 3 * 1+ TRI  t i 3 * 2 + TRI  TWICE PLUS
   loop ;

\ Twice the signed area of the loop from place first to its repeat at
\ place last, bounded.
: RING-AREA ( n n -- r r )
   {: first:n last:n :}
   0.0 0.0  last first ?do i RING @  i 1+ RING @  LACE PLUS loop ;

\ Twice the loops' signed area, bounded.
: LOOPS-AREA ( -- r r )
   0.0 0.0  0
   begin dup NR @ < while
      {: start:n :}  start CLOSER {: last:n :}
      start last RING-AREA PLUS  last 1+
   repeat drop ;

\ Andrew's monotone chain: CHAIN from place k on, pops while the last
\ two and point p do not turn counterclockwise, then p pushed.
: HULL+ ( n n -- )
   {: k:n p:n :}
   begin
      NC @ k 2 + >=  if
         NC @ 2 - CHAIN @  NC @ 1- CHAIN @  p ORIENT 0 <=
      else false then
   while -1 NC +! repeat
   p NC @ CHAIN !  1 NC +! ;

\ Twice the convex hull's area, bounded, the points sorted in USED.
: HULL-AREA ( -- r r )
   NP @ 0 ?do i i USED ! loop
   0 USED NP @ [: BEFORE? ;] SORT:SORT!
   0 NC !
   NP @ 0 ?do 0 i USED @ HULL+ loop
   NC @ 1- {: lower:n :}
   0 NP @ 2 - ?do lower i USED @ HULL+ -1 +loop
   0.0 0.0  NC @ 1 ?do i 1- CHAIN @  i CHAIN @  LACE PLUS loop ;

\ The triangles' area the region's, within the two bounds, which are
\ below 2^-30 of it.
: AREA ( str -- )
   {: t:str :}
   t TRIANGLES-AREA
   NR @ 0 > if LOOPS-AREA else HULL-AREA then {: want:r we:r :}
   want we MINUS {: d:r e:r :}
   d fabs e f<= TTRUE
   e  want fabs $3E10000000000000 IEEE754:BITS>F64 f*  f<= TTRUE ;

\ The triangulation of the input, checked.
: CHECKED ( ^ARENA:arena -- )
   {: a:^ :}
   POINTS SEGMENTS LOOPS a DELAUNAY:TRIANGULATE {: t:str :}
   t SHAPES  ONCE  CONSTRAINTS  t EULER  t AREA ;
: CHECK ( -- ) [: CHECKED ;] ARENA:WITH ;

\ Points on a grid w by h, at x0 + i, y0 + j.
: GRID ( n n r r -- )
   {: w:n h:n x0:r y0:r :}
   h 0 ?do w 0 ?do x0 i s>f f+  y0 j s>f f+ P+ loop loop ;

\ A 5 by 5 grid alone, whose points on its sides come after the
\ corners, then in a loop of its corners.
: CONVEX ( -- )
   s" a 5 by 5 grid" T-LABEL
   RESET  5 5 0.0 0.0 GRID  CHECK
   s" a 5 by 5 grid in a loop of its corners" T-LABEL
   0 R+ 4 R+ 24 R+ 20 R+ 0 R+  CHECK
   T-LABEL-CLEAR ;

\ A diamond with a point in the middle of each side: in Hilbert order
\ the last, (3,1), lands on the hull between (2,0) and (4,2).
: DIAMOND ( -- )
   s" a diamond with points on its sides" T-LABEL
   RESET
   2.0 0.0 P+  4.0 2.0 P+  2.0 4.0 P+  0.0 2.0 P+  1.0 1.0 P+
   3.0 3.0 P+  1.0 3.0 P+  3.0 1.0 P+  2.0 2.0 P+
   CHECK T-LABEL-CLEAR ;

\ A U, its notch 2 wide, points inside and one in the notch.
: CONCAVE ( -- )
   s" a U with a point in its notch" T-LABEL
   RESET
   0.0 0.0 P+  6.0 0.0 P+  6.0 5.0 P+  4.0 5.0 P+
   4.0 2.0 P+  2.0 2.0 P+  2.0 5.0 P+  0.0 5.0 P+
   8 0 do i R+ loop  0 R+
   1.0 1.0 P+  3.0 1.0 P+  5.0 1.0 P+  1.0 3.5 P+  5.0 3.5 P+
   3.0 0.5 P+  3.0 4.0 P+  1 OUTSIDE !
   CHECK T-LABEL-CLEAR ;

\ A square around a square hole and a triangle hole, both clockwise, a
\ point in the square hole and a segment between points inside.
: HOLED ( -- )
   s" a square with two holes" T-LABEL
   RESET
   0.0 0.0 P+  10.0 0.0 P+  10.0 10.0 P+  0.0 10.0 P+
   2.0 2.0 P+  2.0 4.0 P+  4.0 4.0 P+  4.0 2.0 P+
   6.0 6.0 P+  7.0 8.0 P+  8.0 6.0 P+
   1.0 1.0 P+  5.0 5.0 P+  9.0 1.0 P+  1.0 9.0 P+  9.0 9.0 P+
   5.0 1.0 P+  3.0 7.0 P+  8.0 3.0 P+  3.0 3.0 P+
   0 R+ 1 R+ 2 R+ 3 R+ 0 R+  4 R+ 5 R+ 6 R+ 7 R+ 4 R+
   8 R+ 9 R+ 10 R+ 8 R+
   14 12 S+
   2 HOLES !  1 OUTSIDE !
   CHECK T-LABEL-CLEAR ;

\ Rows of collinear points, segments along them through their points.
: COLLINEAR ( -- )
   s" collinear runs with segments along them" T-LABEL
   RESET
   9 1 0.0 0.0 GRID  5 0 do i 2 * s>f 4.0 P+ loop
   4.0 1.0 P+  4.0 2.0 P+  4.0 3.0 P+  1.0 1.0 P+  3.0 3.0 P+
   0 8 S+  4 11 S+  9 13 S+  0 11 S+  8 13 S+
   CHECK T-LABEL-CLEAR ;

\ A segment from (0,0) to (6,6) that crosses the edge from (1,2) to
\ (2,1) before it reaches (3,3), on it.
: THROUGH ( -- )
   s" a segment that crosses an edge to a point on it" T-LABEL
   RESET
   0.0 0.0 P+  6.0 6.0 P+  3.0 3.0 P+  1.0 2.0 P+  2.0 1.0 P+
   4.0 5.0 P+  5.0 4.0 P+  0.0 6.0 P+  6.0 0.0 P+
   0 1 S+
   CHECK T-LABEL-CLEAR ;

\ x moved by k ulps, k from -2 to 2 as i and j choose.
: NUDGE ( r n n n -- r )
   {: x:r i:n j:n m:n :}
   i m * j + 5 mod 2 -  x IEEE754:F64>BITS + IEEE754:BITS>F64 ;

\ A 6 by 6 grid, every coordinate moved by up to 2 ulps, in a loop of
\ its boundary points, with a segment along its middle row.
: NUDGED ( -- )
   s" a grid moved by ulps" T-LABEL
   RESET
   6 0 do 6 0 do
      i 1+ s>f j i 3 NUDGE  j 1+ s>f i j 7 NUDGE  P+
   loop loop
   6 0 do i R+ loop  5 1 do i 6 * 5 + R+ loop
   6 0 do 35 i - R+ loop  5 1 do 30 i 6 * - R+ loop  0 R+
   18 23 S+
   CHECK T-LABEL-CLEAR ;

\ Points k tenths along y = 0.3 x, which binary64 puts off one line,
\ and two off it.
: TENTHS ( -- )
   s" points on a line in tenths" T-LABEL
   RESET
   31 1 do i s>f 0.1 f*  i s>f 0.1 f* 0.3 f* P+ loop
   0.0 1.0 P+  3.0 -1.0 P+
   CHECK T-LABEL-CLEAR ;

\ Uniform in [0, 1), from a 64-bit LCG's high 53 bits.
: RANDOM ( -- r )
   SEED @ 6364136223846793005 * 1442695040888963407 + dup SEED !
   11 rshift s>f  9007199254740992.0 f/ ;

\ A star-shaped loop of 200 points at radii from 0.5 to 1, around 600
\ random points within radius 0.45.
: STAR ( -- )
   s" a random star-shaped loop around random points" T-LABEL
   RESET  12345 SEED !
   200 0 do
      i s>f 100.0 f/ {: t:r :}  0.5 RANDOM 0.5 f* f+ {: r:r :}
      t FMATH:COSPI r f*  t FMATH:SINPI r f* P+
   loop
   200 0 do i R+ loop  0 R+
   600 0 do
      RANDOM 2.0 f* {: t:r :}  RANDOM 0.45 f* {: r:r :}
      t FMATH:COSPI r f*  t FMATH:SINPI r f* P+
   loop
   CHECK T-LABEL-CLEAR ;

\ Random points, then a fan of segments from the first to every 100th,
\ each crossing many edges.
: SCATTER ( -- )
   s" random points with no constraint" T-LABEL
   RESET  777 SEED !
   2000 0 do RANDOM RANDOM P+ loop
   CHECK
   s" random points with a fan of segments" T-LABEL
   20 1 do 0 i 100 * S+ loop
   CHECK T-LABEL-CLEAR ;

\ How many triangles the triangulation of points p and the input's
\ constraints has.
: TALLY ( str ^ARENA:arena -- n )
   {: p:str a:^ :}
   p SEGMENTS LOOPS a DELAUNAY:TRIANGULATE STR:LEN 3 cells / ;
: COUNT ( -- n ) POINTS [: TALLY ;] ARENA:WITH ;
\ The points but the last y.
: SHORT ( -- str ) 0 PT byte-view NP @ 2 * 1- cells SPAN:MAKE SPAN:$ ;
\ The loops but their last byte.
: CUT ( -- str ) 0 RING byte-view NR @ cells 1- SPAN:MAKE SPAN:$ ;
: TALLY-CUT ( ^ARENA:arena -- n )
   {: a:^ :} POINTS SEGMENTS CUT a DELAUNAY:TRIANGULATE STR:LEN 3 cells / ;

: SQUARE ( -- ) RESET 0.0 0.0 P+ 1.0 0.0 P+ 1.0 1.0 P+ 0.0 1.0 P+ ;

: FEW ( -- )
   s" no triangle from too few points or one line" T-LABEL
   RESET COUNT 0 T=
   RESET 0.0 0.0 P+ 1.0 0.0 P+ COUNT 0 T=
   RESET 5 0 do i s>f i s>f 2.0 f* P+ loop 0 4 S+ COUNT 0 T=
   T-LABEL-CLEAR ;

: REJECTS ( -- )
   s" rejected inputs" T-LABEL
   SQUARE 0 2 S+ 1 3 S+  [: COUNT drop ;] DELAUNAY:E-CROSSING TTHROWSQ
   SQUARE 0.5 0.5 P+ 2.0 0.5 P+  0 R+ 1 R+ 2 R+ 3 R+ 0 R+  4 5 S+
   [: COUNT drop ;] DELAUNAY:E-CROSSING TTHROWSQ
   SQUARE 1.0 0.0 P+  [: COUNT drop ;] DELAUNAY:E-DUPLICATE TTHROWSQ
   RESET 0.0 0.0 P+ 1.0 1.0 P+ 0.0 0.0 P+
   [: COUNT drop ;] DELAUNAY:E-DUPLICATE TTHROWSQ
   SQUARE 0.0 0.0 f/ 0.0 P+  [: COUNT drop ;] DELAUNAY:E-POINTS TTHROWSQ
   SQUARE  [: SHORT [: TALLY ;] ARENA:WITH drop ;]
   DELAUNAY:E-POINTS TTHROWSQ
   SQUARE 0 4 S+  [: COUNT drop ;] DELAUNAY:E-SEGMENTS TTHROWSQ
   SQUARE 2 2 S+  [: COUNT drop ;] DELAUNAY:E-SEGMENTS TTHROWSQ
   SQUARE 0 R+ 1 R+ 2 R+  [: COUNT drop ;] DELAUNAY:E-LOOPS TTHROWSQ
   SQUARE 0 R+ 1 R+ 0 R+  [: COUNT drop ;] DELAUNAY:E-LOOPS TTHROWSQ
   SQUARE 0 R+ 1 R+ 1 R+ 2 R+ 0 R+
   [: COUNT drop ;] DELAUNAY:E-LOOPS TTHROWSQ
   SQUARE 0 R+  [: [: TALLY-CUT ;] ARENA:WITH drop ;]
   DELAUNAY:E-LOOPS TTHROWSQ
   T-LABEL-CLEAR ;

public

: RUN ( -- )
   T-RESET
   CONVEX DIAMOND CONCAVE HOLED COLLINEAR THROUGH NUDGED TENTHS
   STAR SCATTER
   FEW REJECTS
   T-REPORT ;

;package

DELAUNAY-TEST:RUN
