\ box.f - binary64 axis-aligned boxes in 3D: the stretch of a segment
\ inside one.
\ A box is its minimum corner a and maximum corner b, ax <= bx, ay <= by
\ and az <= bz; its faces belong to it.
\ SEGMENT-SPAN is the slab test (Kay and Kajiya): the segment p + s v, s in
\ [0, len], cut on each axis to where that axis lies in [a, b], the cut at
\ s = (a - p) / v and s = (b - p) / v. It answers the stretch lo hi left
\ after the three cuts; the segment meets the box when lo <= hi.
\ An axis on which v is 0 leaves the stretch as it was when p lies in the
\ box's span of it, and when p does not sets it to 1 0, which the later
\ axes' cuts keep empty; no division by 0 is made. A segment of len 0
\ answers 0 0 at a point of the box and an empty stretch elsewhere. v need
\ not be a unit: s is measured in v's lengths.
\ STORAGE CLASS. CALLER-OWNED: the values are on the stack; the module
\ keeps no state.

require src/lib/fmath.f

package BOX

private

\ One axis's cut: the stretch lo hi of the segment p + s v cut to where the
\ axis lies in [mn, mx]; empty, lo above hi, when it does not.
: SLAB ( r r r r r r -- r r )
   {: lo:r hi:r p:r v:r mn:r mx:r :}
   v f0= if
      p mn f< p mx f> or if 1.0 0.0 exit then
      lo hi exit
   then
   mn p f- v f/ {: t1:r :}
   mx p f- v f/ {: t2:r :}
   t1 t2 FMATH:FMIN lo FMATH:FMAX
   t1 t2 FMATH:FMAX hi FMATH:FMIN ;

public

\ The stretch lo hi of the segment p + s v, s in [0, len], inside the box
\ from corner a to corner b: it meets the box when lo is not above hi.
: SEGMENT-SPAN ( r r r r r r r r r r r r r -- r r )
   {: px:r py:r pz:r vx:r vy:r vz:r len:r ax:r ay:r az:r bx:r by:r bz:r :}
   0.0 len px vx ax bx SLAB py vy ay by SLAB pz vz az bz SLAB ;

;package
