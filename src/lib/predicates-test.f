\ ORIENT2 and INCIRCLE against exact determinants of integers. A double is
\ m 2^e, so each coordinate times 2^-emin, emin the least e among a case's
\ coordinates, is an integer; REF forms the determinant from those integers
\ in signed big naturals, by the differences and lifts of the predicates'
\ definitions: not the exact path's expansions in doubles, nor the
\ monomials it sums when no scale fits. Cases: Kettner's
\ grid of (0.5 + i 2^-53, 0.5 + j 2^-53) against (12, 12) and (24, 24),
\ and against three points of a circle through (0.5, 0.5);
\ points rounded onto a line or a circle, then moved up to 2 ulps;
\ cocircular integer points, then moved; uniform points; an underflowing
\ case that Shewchuk's error bound decides wrongly; nonfinite coordinates.
\ The near cases again scaled by 2^-1020 to 2^850, where products underflow
\ or overflow unless the exact path scales them back, and cases no one
\ scale holds: points rounded onto a line through the origin or a circle
\ through it, 2^1000 or 2^650 apart in size. Points exactly on a line or
\ the corners of a rectangle, their differences inexact, so that the
\ differences' tails decide, then moved.
require src/lib/test/assert.f
require src/lib/predicates.f
require src/lib/fmath.f
require src/lib/bignum.f
require src/lib/ieee754.f
require src/lib/property.f

package PREDICATES-TEST

\ A signed value: a cell, 1 when negative, then a big natural of CAP limbs.
\ 256 limbs hold a product of four coordinates 1480 bits apart.
256 constant CAP
CAP BIGNUM:BYTES 1 cells + constant VBYTES
24 constant SLOTS
create VALS SLOTS VBYTES * allot

: V ( n -- ^n ) VBYTES * VALS swap + ;
: NAT ( ^n -- ^n ) 1 cells + ;
: INIT-VALS ( -- )
   SLOTS 0 ?do CAP i V NAT BIGNUM:INIT  0 i V ! loop ;

: ZERO? ( ^n -- bool ) NAT @ 0= ;
: SETTLE ( ^n -- )
   {: v:^ :}
   v ZERO? if 0 v ! then ;
: COPY ( ^n ^n -- )
   {: src:^ dst:^ :}
   0 dst NAT BIGNUM:SET  src NAT dst NAT BIGNUM:SUM  src @ dst ! ;

\ dst = a + b, or a - b when flip is 1; dst is neither.
: COMBINE ( ^n ^n n ^n -- )
   {: a:^ b:^ flip:n dst:^ :}
   b @ flip xor {: bs:n :}
   a @ bs = if
      a dst COPY  b NAT dst NAT BIGNUM:SUM
   else a NAT b NAT BIGNUM:COMPARE 0< if
      b dst COPY  bs dst !  a NAT dst NAT BIGNUM:DIFF
   else
      a dst COPY  b NAT dst NAT BIGNUM:DIFF
   then then dst SETTLE ;

\ Slots by index: d = a + b, d = a - b, d = a b.
: ADD ( n n n -- ) {: a:n b:n d:n :} a V b V 0 d V COMBINE ;
: SUB ( n n n -- ) {: a:n b:n d:n :} a V b V 1 d V COMBINE ;
: MUL ( n n n -- )
   {: a:n b:n d:n :}
   a V NAT b V NAT d V NAT BIGNUM:PRODUCT
   a V @ b V @ xor d V !  d V SETTLE ;
: SIGN ( n -- n )
   V {: v:^ :}
   v ZERO? if 0 exit then
   v @ 0<> if -1 else 1 then ;

\ e of x = m 2^e, m below 2^53; zero lowers no emin.
: EXPONENT ( r -- n )
   IEEE754:F64>BITS {: bits:n :}
   bits $7FFFFFFFFFFFFFFF and 0= if 4096 exit then
   bits 52 rshift $7FF and {: field:n :}
   field 0= if -1074 else field 1075 - then ;
: LOAD ( r n n -- )
   {: x:r emin:n slot:n :}
   x IEEE754:F64>BITS {: bits:n :}
   bits 52 rshift $7FF and {: field:n :}
   bits $FFFFFFFFFFFFF and
   field 0<> if $10000000000000 or then
   slot V NAT BIGNUM:SET
   x EXPONENT emin - slot V NAT BIGNUM:SHL
   bits 63 rshift slot V !  slot V SETTLE ;

: ORIENT-REF ( r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax EXPONENT ay EXPONENT min bx EXPONENT min
   by EXPONENT min cx EXPONENT min cy EXPONENT min {: emin:n :}
   ax emin 0 LOAD ay emin 1 LOAD bx emin 2 LOAD
   by emin 3 LOAD cx emin 4 LOAD cy emin 5 LOAD
   0 4 8 SUB  3 5 9 SUB  1 5 10 SUB  2 4 11 SUB
   8 9 12 MUL  10 11 13 MUL  12 13 14 SUB  14 SIGN ;

\ Slots 14 and 15 hold products; 16 to 18 the lifts, 19 to 21 Da, Db, Dc.
: LIFT ( n n n -- ) {: x:n y:n d:n :} x x 14 MUL y y 15 MUL 14 15 d ADD ;
: CROSS ( n n n n n -- )
   {: p:n q:n s:n t:n d:n :}
   p q 14 MUL s t 15 MUL 14 15 d SUB ;

: CIRCLE-REF ( r r r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax EXPONENT ay EXPONENT min bx EXPONENT min by EXPONENT min
   cx EXPONENT min cy EXPONENT min dx EXPONENT min dy EXPONENT min
   {: emin:n :}
   ax emin 0 LOAD ay emin 1 LOAD bx emin 2 LOAD by emin 3 LOAD
   cx emin 4 LOAD cy emin 5 LOAD dx emin 6 LOAD dy emin 7 LOAD
   0 6 8 SUB  1 7 9 SUB  2 6 10 SUB  3 7 11 SUB  4 6 12 SUB  5 7 13 SUB
   8 9 16 LIFT  10 11 17 LIFT  12 13 18 LIFT
   10 13 12 11 19 CROSS  12 9 8 13 20 CROSS  8 11 10 9 21 CROSS
   16 19 22 MUL  17 20 14 MUL  22 14 15 ADD
   18 21 22 MUL  15 22 23 ADD  23 SIGN ;

: NOTE-R ( r -- ) s" x " swap IEEE754:F64>BITS PROP:NOTE-N ;

: ORIENT-OK? ( r r r r r r -- bool )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax ay bx by cx cy PREDICATES:ORIENT2
   ax ay bx by cx cy ORIENT-REF = dup 0= if
      ax NOTE-R ay NOTE-R bx NOTE-R by NOTE-R cx NOTE-R cy NOTE-R
   then ;
: CIRCLE-OK? ( r r r r r r r r -- bool )
   {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax ay bx by cx cy dx dy PREDICATES:INCIRCLE
   ax ay bx by cx cy dx dy CIRCLE-REF = dup 0= if
      ax NOTE-R ay NOTE-R bx NOTE-R by NOTE-R
      cx NOTE-R cy NOTE-R dx NOTE-R dy NOTE-R
   then ;

: BITS ( n -- r ) IEEE754:BITS>F64 ;
: POW2 ( n -- r ) 1023 + 52 lshift BITS ;

\ Every p of the grid against q = (12, 12), r = (24, 24).
: KETTNER ( -- )
   true 256 0 ?do 256 0 ?do
      j s>f -53 POW2 f* 0.5 f+  i s>f -53 POW2 f* 0.5 f+
      12.0 12.0 24.0 24.0 ORIENT-OK? and
   loop loop TTRUE ;

\ Every p of a grid of (0.5 + i 2^-53, 0.5 + j 2^-53) against (24.5, 0.5),
\ (12.5, 12.5), (12.5, -11.5), on a circle through (0.5, 0.5): p - d is
\ inexact, so the exact path needs the differences' tails.
: CIRCLE-GRID ( -- )
   true 64 0 ?do 64 0 ?do
      j s>f -53 POW2 f* 0.5 f+  i s>f -53 POW2 f* 0.5 f+
      24.5 0.5 12.5 12.5 12.5 -11.5 CIRCLE-OK? and
   loop loop TTRUE ;

\ A signed 53-bit significand times 2^e, e in [lo, hi].
: DYADIC ( n n -- r )
   PROP:BETWEEN POW2
   1 52 lshift PROP:RND% 1 52 lshift or s>f f*
   2 PROP:RND% 0<> if fnegate then ;
\ x moved k ulps, k in [-2, 2], away from zero for k > 0.
: NUDGE ( r -- r )
   IEEE754:F64>BITS -2 2 PROP:BETWEEN + BITS ;
\ A fraction of [0, 1) with 53 bits.
: FRACTION ( -- r ) 1 53 lshift PROP:RND% s>f -53 POW2 f* ;

\ a, c drawn, b = a + t (c - a) rounded and moved; b goes to a drawn place.
: NEAR-LINE ( -- r r r r r r )
   -30 30 PROP:BETWEEN {: e:n :}
   e 10 - e DYADIC e 10 - e DYADIC e 10 - e DYADIC e 10 - e DYADIC
   {: ax:r ay:r cx:r cy:r :}
   FRACTION 3.0 f* 1.0 f- {: t:r :}
   cx ax f- t f* ax f+ NUDGE  cy ay f- t f* ay f+ NUDGE {: bx:r by:r :}
   3 PROP:RND% {: at:n :}
   at 0= if bx by ax ay cx cy exit then
   at 1 = if ax ay bx by cx cy exit then
   ax ay cx cy bx by ;

: UNIFORM-2 ( -- r r ) -2 0 DYADIC -2 0 DYADIC ;
: UNIFORM-ORIENT ( -- r r r r r r ) UNIFORM-2 UNIFORM-2 UNIFORM-2 ;
: UNIFORM-CIRCLE ( -- r r r r r r r r )
   UNIFORM-2 UNIFORM-2 UNIFORM-2 UNIFORM-2 ;

\ The 36 integer points of x^2 + y^2 = 65^2.
create RIM
   65 , 0 , 63 , 16 , 60 , 25 , 56 , 33 , 52 , 39 ,
   39 , 52 , 33 , 56 , 25 , 60 , 16 , 63 ,
: RIM-POINT ( n -- n n )
   {: k:n :}
   k 9 mod 2 * cells RIM + {: p:^ :}
   p @ p 1 cells + @ {: x:n y:n :}
   k 9 / {: quarter:n :}
   quarter 0= if x y exit then
   quarter 1 = if y negate x exit then
   quarter 2 = if x negate y negate exit then
   y x negate ;

\ A rim point scaled by 2^s about (cx, cy): exact for integer centres, else
\ rounded.
: ON-RIM ( r r n -- r r )
   {: cx:r cy:r s:n :}
   36 PROP:RND% RIM-POINT {: x:n y:n :}
   x s>f s POW2 f* cx f+  y s>f s POW2 f* cy f+ ;

\ Four rim points: about an integer centre below 2^45, scaled by 2^e, one
\ coordinate moved; or about a 53-bit centre, rounded.
: NEAR-CIRCLE ( -- r r r r r r r r )
   2 PROP:RND% 0= if
      1 45 lshift PROP:RND% s>f  1 45 lshift PROP:RND% s>f
      0 7 PROP:BETWEEN -60 60 PROP:BETWEEN {: cx:r cy:r s:n e:n :}
      cx cy s ON-RIM cx cy s ON-RIM cx cy s ON-RIM cx cy s ON-RIM
      {: ax:r ay:r bx:r by:r qx:r qy:r dx:r dy:r :}
      e POW2 {: k:r :}
      ax k f* ay k f* bx k f* by k f* qx k f* qy k f* dx k f* NUDGE
      dy k f* exit
   then
   -10 30 PROP:BETWEEN {: ce:n :}
   ce 52 - ce DYADIC ce 52 - ce DYADIC ce 45 - ce 5 - PROP:BETWEEN
   {: cx:r cy:r s:n :}
   cx cy s ON-RIM cx cy s ON-RIM cx cy s ON-RIM cx cy s ON-RIM ;

\ The near cases scaled by 2^s.
: SCALE-BY ( -- r ) -1020 850 PROP:BETWEEN POW2 ;
: SCALED-LINE ( -- r r r r r r )
   SCALE-BY {: k:r :}
   NEAR-LINE {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax k f* ay k f* bx k f* by k f* cx k f* cy k f* ;
: SCALED-CIRCLE ( -- r r r r r r r r )
   SCALE-BY {: k:r :}
   NEAR-CIRCLE {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax k f* ay k f* bx k f* by k f* cx k f* cy k f* dx k f* dy k f* ;

\ A point of x^2 + y^2 = 2 r x for t, with a coordinate moved.
: ON-CIRCLE ( r r -- r r )
   {: r:r t:r :}
   1.0 t t f* f+ {: q:r :}
   2.0 r f* t f* {: m:r :}
   m t f* q f/ NUDGE  m q f/ ;
\ t near 2^-275, 1 or 2^275, of either sign.
: SPREAD-T ( -- r )
   3 PROP:RND% {: at:n :}
   at 0= if -350 -300 DYADIC exit then
   at 1 = if -55 -49 DYADIC exit then
   200 250 DYADIC ;
: WIDE-CIRCLE ( -- r r r r r r r r )
   100 150 PROP:BETWEEN POW2 {: r:r :}
   r -350 -300 DYADIC ON-CIRCLE  r -55 -49 DYADIC ON-CIRCLE
   r 200 250 DYADIC ON-CIRCLE  r SPREAD-T ON-CIRCLE ;

\ Points t (u, v) for t near 2^-475, 1 and 2^475, one moved, in any order.
: WIDE-LINE ( -- r r r r r r )
   -52 -52 DYADIC -52 -52 DYADIC {: u:r v:r :}
   -552 -502 DYADIC {: s:r :}
   -57 -47 DYADIC {: t:r :}
   398 448 DYADIC {: w:r :}
   u s f* v s f* NUDGE u t f* v t f* u w f* v w f*
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   3 PROP:RND% {: at:n :}
   at 0= if bx by ax ay cx cy exit then
   at 1 = if ax ay cx cy bx by exit then
   cx cy bx by ax ay ;

\ A signed 50-bit significand times 2^e, e in [lo, hi]: 3, 5 or 7 times it
\ is exact.
: SHORT ( n n -- r )
   PROP:BETWEEN POW2
   1 49 lshift PROP:RND% 1 49 lshift or s>f f*
   2 PROP:RND% 0<> if fnegate then ;

\ Points of y = m x, m 3, 5 or 7, near 2^-11, 2^-1 and 2^9 in any order:
\ collinear, but their differences inexact; or one moved.
: EXACT-LINE ( -- r r r r r r )
   3 PROP:RND% 2 * 3 + s>f {: m:r :}
   -70 -50 SHORT -60 -40 SHORT -50 -30 SHORT {: p:r q:r t:r :}
   2 PROP:RND% 0= if t m f* else t m f* NUDGE then {: tm:r :}
   3 PROP:RND% {: at:n :}
   at 0= if p p m f* q q m f* t tm exit then
   at 1 = if q q m f* t tm p p m f* exit then
   t tm p p m f* q q m f* ;

\ Corner k mod 4 of the rectangle x1 x2 y1 y2, counterclockwise from
\ (x1, y1) when x1 < x2 and y1 < y2.
: CORNER ( r r r r n -- r r )
   {: x1:r x2:r y1:r y2:r k:n :}
   k 4 mod {: at:n :}
   at 0= if x1 y1 exit then
   at 1 = if x2 y1 exit then
   at 2 = if x2 y2 exit then
   x1 y2 ;
\ A rectangle's corners, cocircular but their differences inexact, from
\ any corner; or the last moved.
: RECTANGLE ( -- r r r r r r r r )
   -70 -30 SHORT -70 -30 SHORT -70 -30 SHORT -70 -30 SHORT
   {: x1:r x2:r y1:r y2:r :}
   4 PROP:RND% {: k:n :}
   x1 x2 y1 y2 k CORNER  x1 x2 y1 y2 k 1+ CORNER
   x1 x2 y1 y2 k 2 + CORNER  x1 x2 y1 y2 k 3 + CORNER
   2 PROP:RND% 0<> if NUDGE then ;

TYPED-VARIABLE RUN-CONFIG PROP:config
: RUN-PROPERTY ( n [ -- bool ] -- )
   {: count:n p :}
   count RUN-CONFIG PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RUN-CONFIG PROP-CONFIG:SEED !
   RUN-CONFIG p PROP:CHECK TTRUE ;

: NEAR-ORIENTS ( n -- ) [: NEAR-LINE ORIENT-OK? ;] RUN-PROPERTY ;
: NEAR-CIRCLES ( n -- ) [: NEAR-CIRCLE CIRCLE-OK? ;] RUN-PROPERTY ;
: UNIFORM-ORIENTS ( n -- ) [: UNIFORM-ORIENT ORIENT-OK? ;] RUN-PROPERTY ;
: UNIFORM-CIRCLES ( n -- ) [: UNIFORM-CIRCLE CIRCLE-OK? ;] RUN-PROPERTY ;
: SCALED-ORIENTS ( n -- ) [: SCALED-LINE ORIENT-OK? ;] RUN-PROPERTY ;
: SCALED-CIRCLES ( n -- ) [: SCALED-CIRCLE CIRCLE-OK? ;] RUN-PROPERTY ;
: EXACT-ORIENTS ( n -- ) [: EXACT-LINE ORIENT-OK? ;] RUN-PROPERTY ;
: RECTANGLES ( n -- ) [: RECTANGLE CIRCLE-OK? ;] RUN-PROPERTY ;
: WIDE-ORIENTS ( n -- ) [: WIDE-LINE ORIENT-OK? ;] RUN-PROPERTY ;
: WIDE-CIRCLES ( n -- ) [: WIDE-CIRCLE CIRCLE-OK? ;] RUN-PROPERTY ;

: CLOSED-FORMS ( -- )
   0.0 0.0 1.0 0.0 0.0 1.0 PREDICATES:ORIENT2 1 T=
   0.0 0.0 0.0 1.0 1.0 0.0 PREDICATES:ORIENT2 -1 T=
   1.0 1.0 2.0 2.0 3.0 3.0 PREDICATES:ORIENT2 0 T=
   1.0 0.0 0.0 1.0 -1.0 0.0 0.0 0.0 PREDICATES:INCIRCLE 1 T=
   0.0 1.0 1.0 0.0 -1.0 0.0 0.0 0.0 PREDICATES:INCIRCLE -1 T=
   1.0 0.0 0.0 1.0 -1.0 0.0 3.0 3.0 PREDICATES:INCIRCLE -1 T=
   65.0 0.0 0.0 65.0 -63.0 16.0 33.0 -56.0 PREDICATES:INCIRCLE 0 T= ;

\ The header's case: products of the small points underflow, and a bound
\ with no eta term decides -1.
: UNDERFLOW ( -- )
   500 POW2 0.0  $09906A7EF9DB22D1 BITS -200 POW2
   -870 POW2 $336FF80000000000 BITS  0.0 0.0
   PREDICATES:INCIRCLE 1 T= ;

\ Points 2^-1074 (16, 16), (32, 33), (64, 64) and 2^1000 (1, 1),
\ (2, 2 + 2^-51), (4, 4): their products underflow or overflow.
: SCALED ( -- )
   16 BITS 16 BITS 32 BITS 33 BITS 64 BITS 64 BITS
   PREDICATES:ORIENT2 -1 T=
   1000 POW2 1000 POW2 1001 POW2 1001 POW2 949 POW2 f+
   1002 POW2 1002 POW2 PREDICATES:ORIENT2 -1 T= ;

: NAN ( -- r ) 0.0 0.0 f/ ;
: INF ( -- r ) 1.0 0.0 f/ ;
\ 1.0, or a NaN when the coordinate's index is at.
: COORD ( n n -- r ) = if NAN else 1.0 then ;
: ORIENT-NAN ( n -- )
   {: at:n :}
   [: at 0 COORD at 1 COORD at 2 COORD at 3 COORD at 4 COORD at 5 COORD
      PREDICATES:ORIENT2 drop ;] FMATH:E-DOMAIN TTHROWSQ ;
: CIRCLE-NAN ( n -- )
   {: at:n :}
   [: at 0 COORD at 1 COORD at 2 COORD at 3 COORD
      at 4 COORD at 5 COORD at 6 COORD at 7 COORD
      PREDICATES:INCIRCLE drop ;] FMATH:E-DOMAIN TTHROWSQ ;
: NONFINITE ( -- )
   6 0 ?do i ORIENT-NAN loop  8 0 ?do i CIRCLE-NAN loop
   [: 0.0 0.0 1.0 INF 0.0 1.0 PREDICATES:ORIENT2 drop ;]
   FMATH:E-DOMAIN TTHROWSQ
   [: 1.0 0.0 0.0 1.0 -1.0 0.0 0.0 INF fnegate
      PREDICATES:INCIRCLE drop ;]
   FMATH:E-DOMAIN TTHROWSQ ;

public
: RUN ( -- )
   T-RESET INIT-VALS
   CLOSED-FORMS UNDERFLOW SCALED NONFINITE KETTNER CIRCLE-GRID
   20000 NEAR-ORIENTS 20000 NEAR-CIRCLES
   5000 UNIFORM-ORIENTS 5000 UNIFORM-CIRCLES
   20000 SCALED-ORIENTS 20000 SCALED-CIRCLES
   20000 EXACT-ORIENTS 20000 RECTANGLES
   2000 WIDE-ORIENTS 2000 WIDE-CIRCLES
   T-REPORT ;

;package

PREDICATES-TEST:RUN
