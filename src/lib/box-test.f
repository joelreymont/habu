\ box-test.f - the stretch of a segment inside a box, for segments that pass
\ through it either way, pass beside it, end before it, end on its face,
\ start inside it, run parallel to a face inside it, on a face and outside
\ it, and have no length inside and outside it. Every case is exact in
\ binary64 and is compared bit for bit.

require src/lib/test/assert.f
require src/lib/box.f
require src/lib/ieee754.f

package BOX-TEST

: SAME ( r r -- )
   {: got:r want:r :}
   got IEEE754:F64>BITS want IEEE754:F64>BITS T= ;

\ The segment from p along v for len spans want-lo want-hi of the box from
\ (1,2,3) to (5,6,7).
: SPAN ( r r r r r r r r r -- )
   {: px:r py:r pz:r vx:r vy:r vz:r len:r lo:r hi:r :}
   px py pz vx vy vz len 1.0 2.0 3.0 5.0 6.0 7.0 BOX:SEGMENT-SPAN
   {: got-lo:r got-hi:r :}
   got-lo lo SAME  got-hi hi SAME ;

: CROSSINGS ( -- )
   s" SEGMENT-SPAN of segments through, beside and short of a box" T-LABEL
   -1.0 3.0 4.0  2.0 1.0 1.0  10.0  1.0 3.0 SPAN     \ through
   7.0 3.0 4.0  -2.0 1.0 1.0  10.0  1.0 3.0 SPAN     \ through, x falling
   -1.0 7.0 4.0  2.0 1.0 1.0  10.0  1.0 -1.0 SPAN    \ beside
   -1.0 3.0 4.0  2.0 1.0 1.0  0.5  1.0 0.5 SPAN      \ ends before
   -1.0 3.0 4.0  2.0 1.0 1.0  1.0  1.0 1.0 SPAN      \ ends on the face
   3.0 4.0 5.0  1.0 0.5 0.25  10.0  0.0 2.0 SPAN     \ starts inside
   T-LABEL-CLEAR ;

\ A 0 in v: the stretch is kept where p lies in that axis's span, the
\ face included, and emptied where it does not, whichever axis it is.
: PARALLEL ( -- )
   s" SEGMENT-SPAN of segments parallel to a face" T-LABEL
   -1.0 4.0 5.0  1.0 0.0 0.0  10.0  2.0 6.0 SPAN     \ inside
   -1.0 2.0 5.0  1.0 0.0 0.0  10.0  2.0 6.0 SPAN     \ on the face y = 2
   -1.0 1.0 5.0  1.0 0.0 0.0  10.0  1.0 0.0 SPAN     \ outside, below y
   0.0 4.0 0.0  0.0 0.0 1.0  10.0  3.0 0.0 SPAN      \ outside x, cut on z
   T-LABEL-CLEAR ;

: NO-LENGTH ( -- )
   s" SEGMENT-SPAN of segments of no length" T-LABEL
   3.0 4.0 5.0  1.0 1.0 1.0  0.0  0.0 0.0 SPAN       \ inside
   0.0 4.0 5.0  1.0 1.0 1.0  0.0  1.0 0.0 SPAN       \ outside
   T-LABEL-CLEAR ;

public

: RUN ( -- )
   T-RESET
   CROSSINGS
   PARALLEL
   NO-LENGTH
   T-REPORT ;

;package

BOX-TEST:RUN
