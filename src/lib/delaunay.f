\ delaunay.f - the constrained Delaunay triangulation of a planar
\ straight-line graph in binary64, package DELAUNAY.
\ Each segment and loop edge is a chain of the answer's edges, split only
\ at input points that lie on it, and every other edge is locally
\ Delaunay: the far point of either triangle beside it is not inside the
\ other's circumcircle, which makes the answer the constrained Delaunay
\ triangulation. It adds no point. With no loops the answer covers the
\ points' convex hull; with loops it covers the points inside an odd
\ number of them, a hole being a loop of its own in either orientation,
\ and a point outside is in no triangle. Every orientation and in-circle
\ test is PREDICATES's, exact.
\ The points are inserted one by one in Hilbert order (16 bits an axis) by
\ Bowyer-Watson: a walk from the newest triangle finds one in conflict
\ with the point, a search across edges finds every other, and the point
\ is joined to the rim of the hole they leave. A ghost vertex joined to
\ each hull edge closes the triangulation, so every vertex has a full ring
\ of triangles: the ghost triangle on hull edge a b conflicts with a point
\ strictly outside the edge, or on its line strictly between a and b; a
\ real one with a point strictly inside its circumcircle (Shewchuk's rule).
\ A point the walk finds on two edges' lines is a duplicate.
\ Each constraint a b is then forced in (Sloan): from a, the edges the
\ segment crosses are queued, ending early at a point on the segment,
\ where the rest is inserted after it; an edge already constrained is a
\ crossing. Each queued edge whose two triangles form a strictly convex
\ quadrilateral is flipped, its new diagonal queued again while it
\ crosses the segment, else the edge goes to the back of the queue. The
\ new edges are then flipped while they fail the in-circle test (Lawson),
\ each flip testing the quadrilateral's four sides in turn, never across
\ a constraint or onto a ghost.
\ The region is the triangles reached from the ghosts across an odd
\ number of loop edges: a loop edge flips a parity bit on its edge, so
\ an edge two loops share counts twice.
\ STORAGE CLASS. CALLER-OWNED: the answer lives in the caller's arena,
\ and the work in a child of it, released before TRIANGULATE returns.

require src/lib/error.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/span.f
require src/lib/sort.f
require src/lib/fmath.f
require src/lib/predicates.f

\ Constrained Delaunay triangulation: -10300..-10309, minted here.
-10300 constant E-DELAUNAY-FIRST
-10309 constant E-DELAUNAY-LAST

package DELAUNAY

public

-10300 s" points that are not whole x y pairs of binary64 cells, or a coordinate that is not finite; give x y cells, each finite"
   ERROR:CODE E-POINTS
-10301 s" two points at one place; give each point once and use its index wherever the point is meant"
   ERROR:CODE E-DUPLICATE
-10302 s" segments that are not whole pairs of index cells, an index outside the points, or a segment whose ends are one point; give pairs of distinct indices from 0 to the point count less 1"
   ERROR:CODE E-SEGMENTS
-10303 s" loops that are not whole index cells, or a loop with an index outside the points, an index next to itself, fewer than 3 points or no closing repeat of its first index; give each loop as its indices and then its first again"
   ERROR:CODE E-LOOPS
-10304 s" two segments or loop edges that cross away from any input point; give a point where they cross and split both at it, or loops that do not cross"
   ERROR:CODE E-CROSSING
-10305 s" a triangulation whose edges are not as its own steps left them; a defect in DELAUNAY"
   ERROR:FAULT E-STATE

private

CAST: >REALS ( ^u8 -- ^r )
CAST: >INDICES ( ^u8 -- ^n )

\ An edge's mark: whether it is a constraint, and the parity of the loop
\ edges on it.
1 constant FIXED
2 constant PARITY

\ Triangle t's edge i, from its vertex i to its vertex i + 1 mod 3, is the
\ edge 3t + i. The ghost vertex is the point count.
STRUCTURE mesh DERIVE addr
   FIELD xy ^r
   FIELD count n
   FIELD vert ^n          \ an edge's first vertex
   FIELD adj ^n           \ the edge beside an edge, the other way round
   FIELD mark ^n          \ an edge's FIXED and PARITY bits
   FIELD seen ^n          \ a triangle's search stamp, or region side
   FIELD tris n
   FIELD star ^n          \ a vertex's triangle
   FIELD fan ^n           \ a vertex's new triangle, while one is joined
   FIELD last n           \ the newest triangle, where a walk starts
   FIELD stamp n
   FIELD todo ^VEC:vector<n>
   FIELD hole ^VEC:vector<n>
   FIELD rim ^VEC:vector<n>   \ a b across mark, per rim edge
   FIELD queue ^VEC:vector<n> \ crossed edges, a b each
   FIELD flips ^VEC:vector<n> \ edges to test, a b each
   FIELD head n           \ the queue's next edge
   FIELD from n           \ the constraint being forced in
   FIELD to n
;STRUCTURE

ARENA MESHES mesh

: CELLS-IN ( ^ARENA:arena n -- ^n ) cells ARENA:ALLOC drop >INDICES ;
: REALS ( str -- ^r ) STR:DATA >REALS ;
: INDICES ( str -- ^n ) STR:DATA >INDICES ;
: CELL-COUNT ( str -- n ) STR:LEN 1 cells / ;
: WHOLE? ( str n -- bool ) cells swap STR:LEN swap mod 0= ;

: VECTOR ( ^ARENA:arena -- ^VEC:vector<n> )
   ARENA:ALLOCATOR 0 [type] n VEC:NEW ;
: PUSH ( n ^VEC:vector<n> -- ) VEC:PUSH ! ;
: TOP@ ( ^VEC:vector<n> -- n ) dup VEC:COUNT 1- VEC:AT @ ;
: POP ( ^VEC:vector<n> -- n )
   dup TOP@ swap dup VEC:COUNT 1- VEC:RESIZE-N ;
: EMPTY ( ^VEC:vector<n> -- ) 0 VEC:RESIZE-N ;
: NTH ( ^VEC:vector<n> n -- n ) VEC:AT @ ;

\ The edge after and before e in its triangle.
: NEXT ( n -- n ) dup 3 mod 2 = if 2 - else 1+ then ;
: PREV ( n -- n ) dup 3 mod 0= if 2 + else 1- then ;

: V@ ( ^mesh n -- n ) cells swap MESH-VERT @ + @ ;
: V! ( n ^mesh n -- ) cells swap MESH-VERT @ + ! ;
: ACROSS ( ^mesh n -- n ) cells swap MESH-ADJ @ + @ ;
: ADJ! ( n ^mesh n -- ) cells swap MESH-ADJ @ + ! ;
: MARK@ ( ^mesh n -- n ) cells swap MESH-MARK @ + @ ;
: MARK! ( n ^mesh n -- ) cells swap MESH-MARK @ + ! ;
: SEEN ( ^mesh n -- ^n ) cells swap MESH-SEEN @ + ;
: STAR ( ^mesh n -- ^n ) cells swap MESH-STAR @ + ;
: FAN ( ^mesh n -- ^n ) cells swap MESH-FAN @ + ;
: GHOST ( ^mesh -- n ) MESH-COUNT @ ;

\ Edges e and f beside each other.
: LINK ( ^mesh n n -- )
   {: m:^ e:n f:n :}
   f m e ADJ!  e m f ADJ! ;

: XY ( ^mesh n -- r r )
   2 * cells swap MESH-XY @ + dup @ swap cell+ @ ;

: ORIENT ( ^mesh n n n -- n )
   {: m:^ a:n b:n c:n :}
   m a XY m b XY m c XY PREDICATES:ORIENT2 ;

: CIRCLE ( ^mesh n n n n -- n )
   {: m:^ a:n b:n c:n d:n :}
   m a XY m b XY m c XY m d XY PREDICATES:INCIRCLE ;

\ Whether point p comes before point q: by x, then y.
: BEFORE? ( ^mesh n n -- bool )
   {: m:^ p:n q:n :}
   m p XY m q XY {: x:r y:r u:r v:r :}
   x u f= if y v f< exit then
   x u f< ;

\ Whether c, on the line through a and b, lies strictly between them.
: BETWEEN? ( ^mesh n n n -- bool )
   {: m:^ a:n b:n c:n :}
   m a c BEFORE? m c b BEFORE? and  m b c BEFORE? m c a BEFORE? and  or ;

: SAME? ( bool bool -- bool ) bool>n swap bool>n = ;

\ Whether c, on the line through a and b, lies on the ray from a
\ through b, c not being a.
: AHEAD? ( ^mesh n n n -- bool )
   {: m:^ a:n b:n c:n :}
   m a b BEFORE?  m a c BEFORE?  SAME? ;

\ The edge of triangle t that starts at vertex v; t holds v.
: EDGE-AT ( ^mesh n n -- n )
   {: m:^ t:n v:n :}
   t 3 * {: e:n :}
   m e V@ v = if e exit then
   m e 1+ V@ v = if e 1+ exit then
   e 2 + ;

\ The ghost's place in triangle t, or -1.
: GHOST-AT ( ^mesh n -- n )
   {: m:^ t:n :}
   3 0 do
      m t 3 * i + V@ m GHOST = if i unloop exit then
   loop -1 ;

: GHOST? ( ^mesh n -- bool ) GHOST-AT 0 >= ;

\ Whether point p conflicts with triangle t.
: CONFLICT? ( ^mesh n n -- bool )
   {: m:^ t:n p:n :}
   m t GHOST-AT {: k:n :}
   t 3 * {: e:n :}
   k 0 < if
      m  m e V@  m e 1+ V@  m e 2 + V@  p CIRCLE 0 > exit
   then
   m  e k + NEXT V@  {: a:n :}
   m  e k + PREV V@  {: b:n :}
   m a b p ORIENT {: o:n :}
   o 0 <> if o 0 > exit then
   m a b p BETWEEN? ;

\ The triangle and true to walk on to from triangle t toward point p, or
\ t and false when t holds p. Throws E-DUPLICATE when p is a vertex of t.
: STEP ( ^mesh n n -- n bool )
   {: m:^ t:n p:n :}
   0 3 0 do
      t 3 * i + {: e:n :}
      m  m e V@  m e NEXT V@  p ORIENT {: o:n :}
      o 0 < if drop m e ACROSS 3 / true unloop exit then
      o 0= if 1+ then
   loop
   1 > if E-DUPLICATE throw then
   t false ;

\ The newest triangle, moved off a ghost onto its real neighbour.
: START ( ^mesh -- n )
   {: m:^ :}
   m MESH-LAST @ {: t:n :}
   m t GHOST-AT {: k:n :}
   k 0 < if t exit then
   m t 3 * k + NEXT ACROSS 3 / ;

\ A triangle in conflict with point p: a real one holding p, or a ghost
\ whose edge p lies strictly outside of.
: LOCATE ( ^mesh n -- n )
   {: m:^ p:n :}
   m START
   begin
      m over GHOST? if exit then
      m swap p STEP
   while repeat ;

\ Rim edge e: its ends, the edge across it and its mark.
: RIM ( ^mesh n -- )
   {: m:^ e:n :}
   m MESH-RIM @ {: r:^ :}
   m e V@ r PUSH  m e NEXT V@ r PUSH
   m e ACROSS r PUSH  m e MARK@ r PUSH ;

\ Edge e of a cavity triangle: the triangle across it joins the cavity
\ when in conflict with p, else e is on the rim.
: REACH ( ^mesh n n -- )
   {: m:^ e:n p:n :}
   m e ACROSS 3 / {: u:n :}
   m MESH-STAMP @ {: in:n :}
   m u SEEN @ {: s:n :}
   s in = if exit then
   s in 1+ = if m e RIM exit then
   m u p CONFLICT? if
      in m u SEEN !
      u m MESH-TODO @ PUSH  u m MESH-HOLE @ PUSH exit
   then
   in 1+ m u SEEN !  m e RIM ;

\ The cavity of point p from triangle t into HOLE and RIM.
: CAVITY ( ^mesh n n -- )
   {: m:^ t:n p:n :}
   m MESH-HOLE @ EMPTY  m MESH-RIM @ EMPTY
   2 m MESH-STAMP +!
   m MESH-STAMP @ m t SEEN !
   t m MESH-TODO @ PUSH  t m MESH-HOLE @ PUSH
   begin m MESH-TODO @ VEC:COUNT 0 > while
      m MESH-TODO @ POP 3 * {: e:n :}
      m e p REACH  m e 1+ p REACH  m e 2 + p REACH
   repeat ;

\ The slot for the cavity's new triangle j: a hole's, then a new one.
: SLOT ( ^mesh n -- n )
   {: m:^ j:n :}
   m MESH-HOLE @ {: h:^ :}
   j h VEC:COUNT < if h j NTH exit then
   m MESH-TRIS @  1 m MESH-TRIS +! ;

\ Triangle s as a b p over rim edge j.
: FILL ( ^mesh n n n -- )
   {: m:^ s:n j:n p:n :}
   m MESH-RIM @ {: r:^ :}
   r j 4 * NTH {: a:n :}
   s 3 * {: e:n :}
   a m e V!  r j 4 * 1+ NTH m e 1+ V!  p m e 2 + V!
   m e  r j 4 * 2 + NTH  LINK
   r j 4 * 3 + NTH m e MARK!  0 m e 1+ MARK!  0 m e 2 + MARK!
   s m a FAN !  s m a STAR !  s m p STAR !  s m MESH-LAST ! ;

\ Point p joined to the cavity's rim.
: JOIN ( ^mesh n -- )
   {: m:^ p:n :}
   m MESH-RIM @ VEC:COUNT 4 / {: k:n :}
   k 0 ?do m  m i SLOT  i p FILL loop
   k 0 ?do
      m MESH-RIM @ i 4 * NTH {: a:n :}
      m MESH-RIM @ i 4 * 1+ NTH {: b:n :}
      m  m a FAN @ 3 * 1+  m b FAN @ 3 * 2 +  LINK
   loop ;

: INSERT ( ^mesh n -- )
   {: m:^ p:n :}
   m  m p LOCATE  p CAVITY
   m p JOIN ;

\ Triangle s as a b c, its edges' marks clear.
: TRIANGLE! ( ^mesh n n n n -- )
   {: m:^ s:n a:n b:n c:n :}
   s 3 * {: e:n :}
   a m e V!  b m e 1+ V!  c m e 2 + V!
   3 0 do 0 m e i + MARK! loop
   s m a STAR !  s m b STAR !  s m c STAR ! ;

\ Counterclockwise a b c and the three ghosts round it.
: SEED ( ^mesh n n n -- )
   {: m:^ a:n b:n c:n :}
   m GHOST {: g:n :}
   m 0 a b c TRIANGLE!
   m 1 b a g TRIANGLE!  m 2 c b g TRIANGLE!  m 3 a c g TRIANGLE!
   m 0 3 LINK  m 1 6 LINK  m 2 9 LINK
   m 4 11 LINK  m 5 7 LINK  m 8 10 LINK
   4 m MESH-TRIS !  0 m MESH-LAST ! ;

\ Hilbert order. One step of the curve's index d of x y at bit s, in a
\ square of side 2^16.
: H-STEP ( n n n n -- n n n )
   {: x:n y:n d:n s:n :}
   x s and 0<> bool>n negate {: rx:n :}
   y s and 0<> bool>n negate {: ry:n :}
   d  s s * rx 3 * ry xor * +  {: d2:n :}
   ry 0<> if x y d2 exit then
   rx 0<> if 65535 y - 65535 x - d2 exit then
   y x d2 ;

: HILBERT ( n n -- n )
   0  16 0 do 15 i - 1 swap lshift H-STEP loop
   nip nip ;

\ v scaled from lo by k onto 0 .. 65535.
: GRID ( r r r -- n )
   {: v:r lo:r k:r :}
   v lo f- k f* f>s 0 max 65535 min ;

\ The factor taking lo .. hi onto 0 .. 65535.
: SPREAD ( r r -- r )
   {: lo:r hi:r :}
   hi lo f- {: w:r :}
   w 0.0 f> if 65535.0 w f/ exit then
   0.0 ;

\ The points' least and greatest x, then y.
: BOX ( ^mesh -- r r r r )
   {: m:^ :}
   m 0 XY {: x0:r y0:r :}
   x0 x0 y0 y0
   m MESH-COUNT @ 0 ?do
      m i XY {: x:r y:r :}
      {: lx:r hx:r ly:r hy:r :}
      lx x FMATH:FMIN  hx x FMATH:FMAX
      ly y FMATH:FMIN  hy y FMATH:FMAX
   loop ;

\ Each point's Hilbert index.
: KEYS ( ^mesh ^n -- )
   {: m:^ keys:^ :}
   m BOX {: lx:r hx:r ly:r hy:r :}
   lx hx SPREAD {: kx:r :}
   ly hy SPREAD {: ky:r :}
   m MESH-COUNT @ 0 ?do
      m i XY {: x:r y:r :}
      x lx kx GRID  y ly ky GRID HILBERT  keys i cells + !
   loop ;

: KEY-LESS? ( n n ^n -- bool )
   {: p:n q:n keys:^ :}
   keys p cells + @  keys q cells + @  < ;

\ The point indices in Hilbert order.
: ORDER ( ^mesh ^ARENA:arena -- ^n )
   {: m:^ a:^ :}
   m MESH-COUNT @ {: n:n :}
   a n CELLS-IN {: keys:^ :}
   a n CELLS-IN {: order:^ :}
   m keys KEYS
   n 0 ?do i order i cells + ! loop
   order n [: keys KEY-LESS? ;] SORT:SORT!
   order ;

\ The first point of order after the first two that is not on their line,
\ or -1.
: APEX ( ^mesh ^n -- n )
   {: m:^ o:^ :}
   m MESH-COUNT @ 2 ?do
      m  o @  o cell+ @  o i cells + @  ORIENT
      0<> if i unloop exit then
   loop -1 ;

\ Throws E-DUPLICATE when two points of o, sorted by BEFORE?, coincide.
: DISTINCT ( ^mesh ^n -- )
   {: m:^ o:^ :}
   m MESH-COUNT @ 1 ?do
      m  o i 1- cells + @  o i cells + @  BEFORE? 0= if
         E-DUPLICATE throw
      then
   loop ;

\ Points all on one line: no triangle, once none is a duplicate.
: LINE ( ^mesh ^n -- )
   {: m:^ o:^ :}
   o m MESH-COUNT @ [: m -rot BEFORE? ;] SORT:SORT!
   m o DISTINCT ;

\ Whether place k of the order holds a seed point: places 0, 1 and j.
: SEEDED? ( n n -- bool ) {: k:n j:n :} k 2 < k j = or ;

\ The Delaunay triangulation of every point; false when the points are
\ all on one line.
: DELAUNAY ( ^mesh ^ARENA:arena -- bool )
   {: m:^ a:^ :}
   m MESH-COUNT @ 0= if false exit then
   m a ORDER {: o:^ :}
   m MESH-COUNT @ 3 < if m o LINE false exit then
   m o APEX {: j:n :}
   j 0 < if m o LINE false exit then
   o @ {: p0:n :}  o cell+ @ {: p1:n :}  o j cells + @ {: p2:n :}
   m p0 p1 p2 ORIENT 0 >
   if m p0 p1 p2 SEED else m p1 p0 p2 SEED then
   m MESH-COUNT @ 0 ?do
      i j SEEDED? 0= if m  o i cells + @  INSERT then
   loop true ;

\ The edge from a to b, or -1.
: FIND ( ^mesh n n -- n )
   {: m:^ a:n b:n :}
   m  m a STAR @  a EDGE-AT {: e0:n :}
   e0 begin
      m over NEXT V@ b = if exit then
      m swap PREV ACROSS
   dup e0 = until
   drop -1 ;

\ Edge e and the edge beside it made a constraint, their loop parity
\ flipped when bnd.
: FIX ( ^mesh n bool -- )
   {: m:^ e:n bnd:bool :}
   m e MARK@ FIXED or {: k:n :}
   bnd if k PARITY xor else k then {: k2:n :}
   k2 m e MARK!  k2 m  m e ACROSS  MARK! ;

\ What edge e, from a, shows of the segment from a to b: 1 when its far
\ end lies on the segment, 2 when the segment leaves a across the edge
\ facing a, else 0.
: FACING ( ^mesh n n -- n )
   {: m:^ e:n b:n :}
   m e V@ {: a:n :}
   m e NEXT V@ {: u:n :}
   m e PREV V@ {: w:n :}
   u m GHOST = if 0 exit then
   m a b u ORIENT {: ou:n :}
   ou 0= if m a b u AHEAD? if 1 else 0 then exit then
   w m GHOST = if 0 exit then
   ou 0 < m a b w ORIENT 0 > and if 2 exit then
   0 ;

\ The edge from a that FACING finds showing the segment to b, and what
\ it shows.
: WEDGE ( ^mesh n n -- n n )
   {: m:^ a:n b:n :}
   m  m a STAR @  a EDGE-AT {: e0:n :}
   e0 begin
      m over b FACING dup 0<> if exit then drop
      m swap PREV ACROSS
   dup e0 = until
   E-STATE throw ;

\ Crossed edge e queued; a constraint is a crossing.
: CROSSED ( ^mesh n -- )
   {: m:^ e:n :}
   m e MARK@ FIXED and 0<> if E-CROSSING throw then
   m e V@ m MESH-QUEUE @ PUSH  m e NEXT V@ m MESH-QUEUE @ PUSH ;

\ Past crossed edge e, which starts right of the segment from a to b:
\ the next crossed edge and true, or the point the segment reaches and
\ false, b or a point on the segment.
: ONWARD ( ^mesh n n n -- n bool )
   {: m:^ e:n a:n b:n :}
   m e CROSSED
   m e ACROSS {: f:n :}
   m f PREV V@ {: x:n :}
   x b = if x false exit then
   m a b x ORIENT {: o:n :}
   o 0= if x false exit then
   o 0 < if f PREV true exit then
   f NEXT true ;

\ From crossed edge e, the edges the segment from a to b crosses queued
\ up to the point it reaches, which is answered.
: WALK ( ^mesh n n n -- n )
   {: m:^ e:n a:n b:n :}
   e begin m swap a b ONWARD while repeat ;

\ Edge e of a strictly convex quadrilateral flipped to its other diagonal.
: FLIP ( ^mesh n -- )
   {: m:^ e:n :}
   m e ACROSS {: f:n :}
   e 3 / {: t:n :}  f 3 / {: s:n :}
   m e V@ {: u:n :}  m f V@ {: w:n :}
   m e PREV V@ {: y:n :}  m f PREV V@ {: z:n :}
   m e NEXT ACROSS {: n1:n :}  m e NEXT MARK@ {: k1:n :}
   m e PREV ACROSS {: n2:n :}  m e PREV MARK@ {: k2:n :}
   m f NEXT ACROSS {: n3:n :}  m f NEXT MARK@ {: k3:n :}
   m f PREV ACROSS {: n4:n :}  m f PREV MARK@ {: k4:n :}
   m t y u z TRIANGLE!  m s z w y TRIANGLE!
   m t 3 * n2 LINK  k2 m t 3 * MARK!
   m t 3 * 1+ n3 LINK  k3 m t 3 * 1+ MARK!
   m s 3 * n4 LINK  k4 m s 3 * MARK!
   m s 3 * 1+ n1 LINK  k1 m s 3 * 1+ MARK!
   m t 3 * 2 +  s 3 * 2 +  LINK ;

: PAIR ( n n ^VEC:vector<n> -- )
   {: a:n b:n v:^ :}
   a v PUSH  b v PUSH ;

\ The queued edge from u to w, flipped when its quadrilateral is strictly
\ convex, its diagonal queued while it crosses the segment and kept for
\ the in-circle test once it does not; else queued again.
: UNCROSS ( ^mesh n n -- )
   {: m:^ u:n w:n :}
   m u w FIND {: e:n :}
   e 0 < if E-STATE throw then
   m e PREV V@ {: y:n :}
   m  m e ACROSS PREV V@ {: z:n :}
   m y z u ORIENT  m y z w ORIENT * 0 < 0= if
      u w m MESH-QUEUE @ PAIR exit
   then
   m e FLIP
   m MESH-FROM @ {: a:n :}  m MESH-TO @ {: c:n :}
   m a c y ORIENT  m a c z ORIENT * 0 < if
      y z m MESH-QUEUE @ PAIR exit
   then
   y z m MESH-FLIPS @ PAIR ;

: DEQUEUE ( ^mesh -- n n )
   {: m:^ :}
   m MESH-HEAD @ {: h:n :}
   2 m MESH-HEAD +!
   m MESH-QUEUE @ h NTH  m MESH-QUEUE @ h 1+ NTH ;

\ Every queued edge flipped out of the segment's way.
: REMOVE ( ^mesh -- )
   {: m:^ :}
   0 m MESH-HEAD !
   begin m MESH-HEAD @  m MESH-QUEUE @ VEC:COUNT < while
      m  m DEQUEUE  UNCROSS
   repeat
   m MESH-QUEUE @ EMPTY ;

\ The edge from u to w flipped when it is no constraint and fails the
\ in-circle test, the quadrilateral's sides then tested in turn.
: LEGAL ( ^mesh n n -- )
   {: m:^ u:n w:n :}
   m u w FIND {: e:n :}
   e 0 < if exit then
   m e MARK@ FIXED and 0<> if exit then
   m e ACROSS {: f:n :}
   m e 3 / GHOST?  m f 3 / GHOST? or if exit then
   m e PREV V@ {: y:n :}  m f PREV V@ {: z:n :}
   m u w y z CIRCLE 0 > 0= if exit then
   m e FLIP
   m MESH-FLIPS @ {: v:^ :}
   y u v PAIR  u z v PAIR  z w v PAIR  w y v PAIR ;

: TAKE ( ^mesh -- n n )
   MESH-FLIPS @ dup POP swap POP swap ;

: RESTORE ( ^mesh -- )
   {: m:^ :}
   begin m MESH-FLIPS @ VEC:COUNT 0 > while
      m  m TAKE  LEGAL
   repeat ;

\ The constraint from a toward b as far as the first point on it, which
\ is answered.
: PIECE ( ^mesh n n bool -- n )
   {: m:^ a:n b:n bnd:bool :}
   m a b FIND {: e:n :}
   e 0 >= if m e bnd FIX b exit then
   m a b WEDGE {: w:n k:n :}
   k 1 = if m w bnd FIX  m w NEXT V@ exit then
   m  w NEXT  a b WALK {: c:n :}
   a m MESH-FROM !  c m MESH-TO !
   m REMOVE
   m a c FIND {: f:n :}
   f 0 < if E-STATE throw then
   m f bnd FIX
   m RESTORE
   c ;

: CONSTRAIN ( ^mesh n n bool -- )
   {: m:^ a:n b:n bnd:bool :}
   a begin dup b <> while m swap b bnd PIECE repeat drop ;

: CHECK-POINTS ( str -- )
   {: pts:str :}
   pts 2 WHOLE? 0= if E-POINTS throw then
   pts REALS {: xy:^ :}
   pts CELL-COUNT 0 ?do
      xy i cells + @ FMATH:FINITE? 0= if E-POINTS throw then
   loop ;

: INDEX? ( n n -- bool )
   {: k:n count:n :}
   k 0 >=  k count < and ;

: CHECK-SEGMENTS ( str n -- )
   {: segs:str count:n :}
   segs 2 WHOLE? 0= if E-SEGMENTS throw then
   segs INDICES {: ix:^ :}
   segs CELL-COUNT 2 / 0 ?do
      ix i 2 * cells + @ {: a:n :}  ix i 2 * 1+ cells + @ {: b:n :}
      a count INDEX? b count INDEX? and  a b <> and 0= if
         E-SEGMENTS throw
      then
   loop ;

\ Whether the loop index at place j, checked, repeats s, the loop's first.
: CLOSES? ( n ^n n n -- bool )
   {: j:n ix:^ count:n s:n :}
   ix j cells + @ {: v:n :}
   v count INDEX? 0= if E-LOOPS throw then
   v  ix j 1- cells + @  = if E-LOOPS throw then
   v s = ;

\ The place of the repeat that closes the loop starting at place start
\ of len, checked.
: LOOP-END ( ^n n n n -- n )
   {: ix:^ len:n count:n start:n :}
   ix start cells + @ {: s:n :}
   s count INDEX? 0= if E-LOOPS throw then
   start begin
      1+
      dup len >= if E-LOOPS throw then
      dup ix count s CLOSES?
   until
   dup start - 3 < if E-LOOPS throw then ;

: CHECK-LOOPS ( str n -- )
   {: loops:str count:n :}
   loops 1 WHOLE? 0= if E-LOOPS throw then
   loops INDICES {: ix:^ :}
   loops CELL-COUNT {: len:n :}
   0 begin dup len < while
      {: start:n :} ix len count start LOOP-END 1+
   repeat drop ;

: SEGMENTS ( ^mesh str -- )
   {: m:^ segs:str :}
   segs INDICES {: ix:^ :}
   segs CELL-COUNT 2 / 0 ?do
      m  ix i 2 * cells + @  ix i 2 * 1+ cells + @  false CONSTRAIN
   loop ;

\ Loop edges from place first to the repeat at j.
: EDGES ( ^mesh ^n n n -- )
   {: m:^ ix:^ first:n j:n :}
   j first ?do
      m  ix i cells + @  ix i 1+ cells + @  true CONSTRAIN
   loop ;

: LOOPS ( ^mesh str -- )
   {: m:^ loops:str :}
   loops INDICES {: ix:^ :}
   loops CELL-COUNT {: len:n :}
   0 begin dup len < while
      {: start:n :}
      ix len m MESH-COUNT @ start LOOP-END {: j:n :}
      m ix start j EDGES  j 1+
   repeat drop ;

\ Triangle t's side of the region: 1 outside, 2 inside; 0 unreached.
: SIDE ( ^mesh n -- ^n ) SEEN ;

\ The triangle across edge e reached from side k.
: SPREAD-SIDE ( ^mesh n n -- )
   {: m:^ e:n k:n :}
   m e ACROSS 3 / {: u:n :}
   m u SIDE @ 0<> if exit then
   m e MARK@ PARITY and 0<> if 3 k - else k then  m u SIDE !
   u m MESH-TODO @ PUSH ;

\ Each triangle's side, reached from a ghost.
: REGION ( ^mesh -- )
   {: m:^ :}
   m MESH-TRIS @ 0 ?do 0 m i SIDE ! loop
   m MESH-TODO @ {: todo:^ :}
   m MESH-TRIS @ 0 ?do
      m i GHOST? if 1 m i SIDE !  i todo PUSH leave then
   loop
   begin todo VEC:COUNT 0 > while
      todo POP {: t:n :}
      m t SIDE @ {: k:n :}
      3 0 do m t 3 * i + k SPREAD-SIDE loop
   repeat ;

\ Whether triangle t is answered.
: KEPT? ( ^mesh n bool -- bool )
   {: m:^ t:n region:bool :}
   m t GHOST? if false exit then
   region 0= if true exit then
   m t SIDE @ 2 = ;

\ The kept triangles, three indices each, in arena a.
: ANSWER ( ^mesh bool ^ARENA:arena -- str )
   {: m:^ region:bool a:^ :}
   0  m MESH-TRIS @ 0 ?do m i region KEPT? if 1+ then loop {: k:n :}
   a k 3 * cells ARENA:ALLOC drop {: out:^ :}
   out >INDICES {: ix:^ :}
   0  m MESH-TRIS @ 0 ?do
      m i region KEPT? if
         3 0 do m j 3 * i + V@  over 3 * i + cells ix + ! loop
         1+
      then
   loop drop
   out k 3 * cells SPAN:MAKE SPAN:$ ;

\ The mesh for count points at xy, its work in arena w.
: MESH ( ^r n ^ARENA:arena -- ^mesh )
   {: xy:^ count:n w:^ :}
   w MESHES-NEW {: m:^ :}
   xy m MESH-XY !  count m MESH-COUNT !
   count 2 * 4 + {: cap:n :}
   w cap 3 * CELLS-IN m MESH-VERT !
   w cap 3 * CELLS-IN m MESH-ADJ !
   w cap 3 * CELLS-IN m MESH-MARK !
   w cap CELLS-IN m MESH-SEEN !
   w count 1+ CELLS-IN m MESH-STAR !
   w count 1+ CELLS-IN m MESH-FAN !
   w VECTOR m MESH-TODO !  w VECTOR m MESH-HOLE !
   w VECTOR m MESH-RIM !  w VECTOR m MESH-QUEUE !
   w VECTOR m MESH-FLIPS !
   m ;

: BUILD ( str str str ^ARENA:arena ^ARENA:arena -- str )
   {: pts:str segs:str loops:str a:^ w:^ :}
   pts REALS  pts CELL-COUNT 2 /  w MESH {: m:^ :}
   loops STR:LEN 0<> {: region:bool :}
   m w DELAUNAY 0= if s" " exit then
   m segs SEGMENTS  m loops LOOPS
   region if m REGION then
   m region a ANSWER ;

public

\ The constrained Delaunay triangulation of points, x y binary64 cells
\ each, with segments, two point indices each, and loops, each its point
\ indices then its first again: ( points segments loops arena --
\ triangles ), three indices each, counterclockwise, in arena. Empty when
\ the points are fewer than 3 or all on one line. Rejects points by
\ E-POINTS and E-DUPLICATE, segments by E-SEGMENTS, loops by E-LOOPS and
\ constraints that cross away from a point by E-CROSSING.
: TRIANGULATE ( str str str ^ARENA:arena -- str )
   {: pts:str segs:str loops:str a:^ :}
   pts CHECK-POINTS
   pts CELL-COUNT 2 / {: count:n :}
   segs count CHECK-SEGMENTS
   loops count CHECK-LOOPS
   a ARENA:NEW-IN {: w:^ :}
   [: pts segs loops a w BUILD ;] [: w ARENA:RELEASE ;] finally ;

;package
