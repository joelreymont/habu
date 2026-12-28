\ predicates.f - exact planar predicates on doubles in `package PREDICATES`.
\ ORIENT2 answers the sign of (ax-cx)(by-cy) - (ay-cy)(bx-cx), and INCIRCLE
\ the sign of La Da + Lb Db + Lc Dc, with xdx = x - dx, La = adx^2 + ady^2,
\ Da = bdx cdy - cdx bdy and Db, Dc, Lb, Lc cyclically: exact signs for any
\ finite coordinates.
\ Stage A, a filter, evaluates the determinant in doubles, as Shewchuk's
\ stage A does, and answers its sign when it lies outside a bound B on the
\ rounding error.
\ The bound. With u = 2^-53 and eta = 2^-1074, a rounded operation gives
\ (x op y)(1 + d) + e, |d| <= u, |e| <= eta/2, and e = 0 for + and -.
\ Rounding is monotone, so the rounded det exceeds B only when the unrounded
\ sum s does, and B bounds |s - D|, D exact. ORIENT2, S = |l| + |r|
\ computed: |s - D| <= 3u (1 + 7u) S + eta (1 + 4u), and
\ B = fl(fl(A S) + 4 eta), A = 3u + 32u^2, is at least A (1 - 2u) S + 3 eta.
\ INCIRCLE, Dk = m - n, Pk = |m| + |n|, P = sum Lk Pk and
\ Q = sum Lk + Pk, each computed: |s - D| <= 10u (1 + 18u) P
\ + eta (1 + 14u) Q + 8 eta, and B = fl(fl(A P) + fl(fl(Q + 16) 2 eta)),
\ A = 10u + 256u^2, is at least A (1 - 2u) P + eta (2 - 14u) Q + 31 eta.
\ Shewchuk's bound has no eta term and fails once a product underflows:
\ INCIRCLE of (2^500, 0), (bx, 2^-200), (2^-870, 2^-200 (1 - 2^-10)), (0, 0)
\ with bx = 0x1.06a7ef9db22d1p-870 is 1, and his bound decides -1. A NaN or
\ an infinity makes B NaN or infinite, which no det exceeds, so the exact
\ path rejects it.
\ The exact path is Shewchuk's adaptive one ("Adaptive Precision
\ Floating-Point Arithmetic and Fast Robust Geometric Predicates", 1997),
\ in expansions: sums of doubles that do not overlap, formed by two-sum,
\ two-product by fma, and his expansion sum and scale with zeros dropped.
\ On the coordinates scaled by 2^k, stage B forms the determinant of the
\ rounded differences exactly and answers when its estimate passes his
\ bound; when the differences were exact it is the answer. Stage C adds
\ the differences' tails to first order against his next bound; stage D
\ forms the exact determinant, ORIENT2's from differences and tails,
\ INCIRCLE's from the coordinates (his incircleexact).
\ The scale. His bounds and the expansions' exactness hold when no value
\ overflows and none but zero lies below 2^-1022. With lo the least ulp
\ exponent and hi the greatest exponent of the nonzero coordinates, k is
\ 0, or the least shift that brings lo + k to at least -450 and hi + k to
\ at most 500 for ORIENT2, -225 and 250 for INCIRCLE. Every value is then
\ a sum of products of at most 2 or 4 factors whose bits lie at or above
\ 2^(lo + k), so a nonzero one is at least 2^-900 and a bound's product
\ at least 2^-1003, and every magnitude stays below 2^1016. Scaling by 2^k
\ is exact and multiplies the determinant by 2^2k or 2^4k, keeping its sign.
\ When no k fits (hi - lo above 950 or 475), the determinant's monomials (6,
\ and the 48 of the 4 by 4 rows x, y, x^2 + y^2, 1) are summed exactly as
\ BIGNUM naturals, positive and negative terms apart.
\ STORAGE CLASS. CALLER-OWNED: pure functions over stack values; no module
\ state. TASK-LOCAL: the expansions and naturals, through MEM:WITH-BYTES:
\ 224 bytes for ORIENT2's stage D, 1760 for INCIRCLE's B, 5248 for its D and
\ 6736 for the monomial sums.

require src/lib/error.f
require src/lib/ieee754.f
require src/lib/memory.f
require src/lib/fmath.f
require src/lib/bignum.f

package PREDICATES

private

\ The header's A: 3u + 32u^2 and 10u + 256u^2.
: ORIENT-A ( -- r ) $3CB8000000000008 IEEE754:BITS>F64 ;
: CIRCLE-A ( -- r ) $3CD4000000000010 IEEE754:BITS>F64 ;
: ETA ( -- r ) 1 IEEE754:BITS>F64 ;
\ Shewchuk's resulterrbound (3 + 8u)u, ccwerrboundB (2 + 12u)u and
\ ccwerrboundC (9 + 64u)u^2, iccerrboundB (4 + 48u)u and iccerrboundC
\ (44 + 576u)u^2.
: RESULT-B ( -- r ) $3CB8000000000002 IEEE754:BITS>F64 ;
: ORIENT-B ( -- r ) $3CB0000000000003 IEEE754:BITS>F64 ;
: ORIENT-C ( -- r ) $3982000000000004 IEEE754:BITS>F64 ;
: CIRCLE-B ( -- r ) $3CC0000000000006 IEEE754:BITS>F64 ;
: CIRCLE-C ( -- r ) $39A6000000000009 IEEE754:BITS>F64 ;

\ 1 or -1 when det lies above bound or below -bound, else undecided.
: DECIDED ( r r -- n bool )
   {: det:r bound:r :}
   det bound f> if 1 true exit then
   det bound fnegate f< if -1 true exit then
   0 false ;

: SIGN ( r -- n )
   {: x:r :}
   x 0.0 f> if 1 exit then
   x 0.0 f< bool>n ;

\ proof/orient2/Orient2/Filter.lean restates ORIENT-FILTER, DECIDED and
\ ORIENT-A operation for operation; its filter_sound proves the sign they
\ answer.
: ORIENT-FILTER ( r r r r r r -- n bool )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax cx f- by cy f- f* {: l:r :}
   ay cy f- bx cx f- f* {: r:r :}
   l fabs r fabs f+ ORIENT-A f*  ETA 4.0 f* f+ {: bound:r :}
   l r f- bound DECIDED ;

\ Lk Dk, Pk and Lk of one cyclic turn: x y the lifted point's offsets,
\ then the other two points'.
: TURN ( r r r r r r -- r r r )
   {: x:r y:r p:r q:r s:r t:r :}
   p t f* {: m:r :}  s q f* {: n:r :}
   x x f* y y f* f+ {: lift:r :}
   lift m n f- f*  m fabs n fabs f+  lift ;

: CIRCLE-FILTER ( r r r r r r r r -- n bool )
   {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax dx f- ay dy f- bx dx f- by dy f- cx dx f- cy dy f-
   {: adx:r ady:r bdx:r bdy:r cdx:r cdy:r :}
   adx ady bdx bdy cdx cdy TURN {: ta:r pa:r la:r :}
   bdx bdy cdx cdy adx ady TURN {: tb:r pb:r lb:r :}
   cdx cdy adx ady bdx bdy TURN {: tc:r pc:r lc:r :}
   pa la f* pb lb f* f+ pc lc f* f+ CIRCLE-A f*
   la lb f+ lc f+ pa f+ pb f+ pc f+ 16.0 f+ ETA 2.0 f* f* f+
   {: bound:r :}
   ta tb f+ tc f+ bound DECIDED ;

: ALL-FINITE? ( r r r r r r -- bool )
   {: a:r b:r c:r d:r e:r f:r :}
   a FMATH:FINITE? b FMATH:FINITE? and c FMATH:FINITE? and
   d FMATH:FINITE? and e FMATH:FINITE? and f FMATH:FINITE? and ;

\ Shewchuk's error-free transformations: x the rounded result, y its error,
\ x + y exact. None overflows or underflows on the scaled coordinates.
: TWO-SUM ( r r -- r r )
   {: a:r b:r :}
   a b f+ {: x:r :}
   x a f- {: bv:r :}
   x bv f- {: av:r :}
   x  a av f-  b bv f-  f+ ;

\ For |a| >= |b|.
: FAST-TWO-SUM ( r r -- r r )
   {: a:r b:r :}
   a b f+ {: x:r :}
   x  b x a f- f- ;

\ The y of a - b, given x = fl(a - b).
: DIFF-TAIL ( r r r -- r )
   {: a:r b:r x:r :}
   a x f- {: bv:r :}
   x bv f+ {: av:r :}
   a av f-  bv b f-  f+ ;

: TWO-DIFF ( r r -- r r )
   {: a:r b:r :}
   a b f- {: x:r :}
   x  a b x DIFF-TAIL ;

: TWO-PRODUCT ( r r -- r r )
   {: a:r b:r :}
   a b f* {: x:r :}
   x  a b x fnegate fma ;

\ a1 + a0 - b as x2 + x1 + x0, x0 the smallest.
: TWO-ONE-DIFF ( r r r -- r r r )
   {: a1:r a0:r b:r :}
   a0 b TWO-DIFF {: i:r x0:r :}
   a1 i TWO-SUM x0 ;

\ a1 + a0 - (b1 + b0) as x3 + x2 + x1 + x0.
: TWO-TWO-DIFF ( r r r r -- r r r r )
   {: a1:r a0:r b1:r b0:r :}
   a1 a0 b0 TWO-ONE-DIFF {: j:r z:r x0:r :}
   j z b1 TWO-ONE-DIFF x0 ;

\ An expansion is n doubles from e, the smallest first, none overlapping.
CAST: >FLOATS ( ^u8 -- ^r )
: AT ( ^r n -- ^r ) cells + ;

\ Stores x3 x2 x1 x0 as a 4-component expansion.
: PUT4 ( r r r r ^r -- )
   {: x3:r x2:r x1:r x0:r e:^ :}
   x0 e !  x1 e 1 AT !  x2 e 2 AT !  x3 e 3 AT ! ;

\ a b - c d as a 4-component expansion at e.
: CROSS ( r r r r ^r -- )
   {: a:r b:r c:r d:r e:^ :}
   a b TWO-PRODUCT c d TWO-PRODUCT TWO-TWO-DIFF e PUT4 ;

: NEGATE4 ( ^r -- )
   {: e:^ :}
   4 0 ?do e i AT @ fnegate e i AT ! loop ;

\ Appends x to h's n components unless it is zero; answers the length.
: EMIT ( r ^r n -- n )
   {: x:r h:^ len:n :}
   x f0= if len exit then
   x h len AT !  len 1+ ;

\ Appends the last component q, kept when nonzero or h is still empty.
: FINISH ( r ^r n -- n )
   {: q:r h:^ len:n :}
   q f0= len 0<> and if len exit then
   q h len AT !  len 1+ ;

\ h = b e, Shewchuk's scale_expansion_zeroelim: answers h's length, at
\ most 2 elen. elen is at least 1.
: SCALE ( ^r n r ^r -- n )
   {: e:^ elen:n b:r h:^ :}
   e @ b TWO-PRODUCT {: q0:r t0:r :}
   q0  t0 h 0 EMIT
   elen 1 ?do
      {: q:r len:n :}
      e i AT @ b TWO-PRODUCT {: p1:r p0:r :}
      q p0 TWO-SUM {: s:r t1:r :}
      p1 s FAST-TWO-SUM {: q2:r t2:r :}
      q2  t2 h  t1 h len EMIT  EMIT
   loop
   {: qn:r hn:n :}
   qn h hn FINISH ;

\ Whether e's next component goes before f's: e has one left and f none,
\ or e's is no larger.
: E-NEXT? ( ^r n n ^r n n -- bool )
   {: e:^ ei:n elen:n f:^ fi:n flen:n :}
   ei elen >= if false exit then
   fi flen >= if true exit then
   e ei AT @ fabs  f fi AT @ fabs  f<= ;

\ The first component of e + f and the indices after it.
: MERGE-START ( ^r n ^r n -- r n n )
   {: e:^ elen:n f:^ flen:n :}
   e 0 elen f 0 flen E-NEXT? if e @ 1 0 exit then
   f @ 0 1 ;

\ Adds the next component of e or f into q: q', its error, the indices.
: MERGE-STEP ( ^r n ^r n r n n -- r r n n )
   {: e:^ elen:n f:^ flen:n q:r ei:n fi:n :}
   e ei elen f fi flen E-NEXT? if
      q e ei AT @ TWO-SUM ei 1+ fi exit
   then
   q f fi AT @ TWO-SUM ei fi 1+ ;

\ h = e + f, Shewchuk's fast_expansion_sum_zeroelim (with two-sum, which
\ gives what fast two-sum does): answers h's length, at most elen + flen.
\ elen and flen are at least 1.
: MERGE ( ^r n ^r n ^r -- n )
   {: e:^ elen:n f:^ flen:n h:^ :}
   e elen f flen MERGE-START 0
   elen flen + 1 ?do
      {: q:r ei:n fi:n len:n :}
      e elen f flen q ei fi MERGE-STEP {: q2:r t:r ei2:n fi2:n :}
      q2 ei2 fi2  t h len EMIT
   loop
   {: qn:r ein:n fin:n hn:n :}
   qn h hn FINISH ;

\ What MERGE would store, unstored: its estimate (its components summed
\ from the smallest, as Shewchuk's estimate) and its largest component,
\ whose sign is the sum's.
: MERGE-SUM ( ^r n ^r n -- r r )
   {: e:^ elen:n f:^ flen:n :}
   e elen f flen MERGE-START 0.0 0.0
   elen flen + 1 ?do
      {: q:r ei:n fi:n est:r top:r :}
      e elen f flen q ei fi MERGE-STEP {: q2:r t:r ei2:n fi2:n :}
      q2 ei2 fi2
      t f0= if est top else est t f+ t then
   loop
   {: qn:r ein:n fin:n estn:r topn:r :}
   qn f0= if estn topn exit then
   estn qn f+ qn ;

\ e times (x^2 + y^2) s, s 1.0 or -1.0, into h; t holds 12 elen
\ temporaries. Answers h's length.
: LIFT ( ^r n r r r ^r ^r -- n )
   {: e:^ elen:n x:r y:r s:r t:^ h:^ :}
   t elen 2 * AT {: xx:^ :}
   t elen 6 * AT {: y1:^ :}
   t elen 8 * AT {: yy:^ :}
   e elen x t SCALE {: n1:n :}
   t n1 x s f* xx SCALE {: n2:n :}
   e elen y y1 SCALE {: n3:n :}
   y1 n3 y s f* yy SCALE {: n4:n :}
   xx n2 yy n4 h MERGE ;

\ ORIENT2's offsets from c: acx bcx acy bcy.
: ORIENT-DIFFS ( r r r r r r -- r r r r )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax cx f-  bx cx f-  ay cy f-  by cy f- ;

\ Stage D: B, B + (acxt bcy - acyt bcx), + (acx bcyt - acy bcxt), +
\ (acxt bcyt - acyt bcxt), each sum exact; w holds 28 doubles.
: ORIENT-D ( ^r r r r r r r -- n )
   {: w:^ ax:r ay:r bx:r by:r cx:r cy:r :}
   ax ay bx by cx cy ORIENT-DIFFS {: acx:r bcx:r acy:r bcy:r :}
   ax cx acx DIFF-TAIL  bx cx bcx DIFF-TAIL
   ay cy acy DIFF-TAIL  by cy bcy DIFF-TAIL
   {: acxt:r bcxt:r acyt:r bcyt:r :}
   w 4 AT {: u:^ :}  w 8 AT {: c1:^ :}  w 16 AT {: c2:^ :}
   acx bcy acy bcx w CROSS
   acxt bcy acyt bcx u CROSS
   w 4 u 4 c1 MERGE {: n1:n :}
   acx bcyt acy bcxt u CROSS
   c1 n1 u 4 c2 MERGE {: n2:n :}
   acxt bcyt acyt bcxt u CROSS
   c2 n2 u 4 MERGE-SUM nip SIGN ;

\ Shewchuk's orient2dadapt on scaled coordinates.
: ORIENT-ADAPT ( r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax ay bx by cx cy ORIENT-DIFFS {: acx:r bcx:r acy:r bcy:r :}
   acx bcy TWO-PRODUCT {: l1:r l0:r :}
   acy bcx TWO-PRODUCT {: r1:r r0:r :}
   l1 l0 r1 r0 TWO-TWO-DIFF {: b3:r b2:r b1:r b0:r :}
   b0 b1 f+ b2 f+ b3 f+ {: det:r :}
   l1 fabs r1 fabs f+ {: detsum:r :}
   det ORIENT-B detsum f* DECIDED if exit then drop
   ax cx acx DIFF-TAIL  bx cx bcx DIFF-TAIL
   ay cy acy DIFF-TAIL  by cy bcy DIFF-TAIL
   {: acxt:r bcxt:r acyt:r bcyt:r :}
   acxt f0= bcxt f0= and acyt f0= and bcyt f0= and
   if det SIGN exit then
   ORIENT-C detsum f*  RESULT-B det fabs f*  f+ {: bound:r :}
   acx bcyt f*  bcy acxt f*  f+  acy bcxt f*  bcx acyt f*  f+  f-
   det f+ bound DECIDED if exit then drop
   28 cells MEM:BYTES-ALLOC-LEN
   [: drop >FLOATS ax ay bx by cx cy ORIENT-D ;] MEM:WITH-BYTES ;

\ INCIRCLE's expansions, in doubles from w: stage B's ab, bc, ca, LIFT's
\ temporaries, the lifted a, b and c, and a + b.
0 constant AB  4 constant BC  8 constant CA  12 constant TEMPS
60 constant LIFT-A  92 constant LIFT-B  124 constant LIFT-C
156 constant SUM-AB  220 constant B-DOUBLES

\ Stage B's estimate of the exact determinant of the differences.
: CIRCLE-B-SUM ( ^r r r r r r r -- r )
   {: w:^ adx:r ady:r bdx:r bdy:r cdx:r cdy:r :}
   w TEMPS AT {: t:^ :}
   bdx cdy cdx bdy w BC AT CROSS
   cdx ady adx cdy w CA AT CROSS
   adx bdy bdx ady w AB AT CROSS
   w BC AT 4 adx ady 1.0 t w LIFT-A AT LIFT {: na:n :}
   w CA AT 4 bdx bdy 1.0 t w LIFT-B AT LIFT {: nb:n :}
   w AB AT 4 cdx cdy 1.0 t w LIFT-C AT LIFT {: nc:n :}
   w LIFT-A AT na w LIFT-B AT nb w SUM-AB AT MERGE {: nab:n :}
   w SUM-AB AT nab w LIFT-C AT nc MERGE-SUM drop ;

\ Shewchuk's permanent: sum Lk Pk.
: PERMANENT ( r r r r r r -- r )
   {: adx:r ady:r bdx:r bdy:r cdx:r cdy:r :}
   adx ady bdx bdy cdx cdy TURN {: ta:r pa:r la:r :}
   bdx bdy cdx cdy adx ady TURN {: tb:r pb:r lb:r :}
   cdx cdy adx ady bdx bdy TURN {: tc:r pc:r lc:r :}
   pa la f* pb lb f* f+ pc lc f* f+ ;

\ Stage C's term of one cyclic turn: p the lifted point, q and r the
\ others, each as offset x, y, then their tails.
: C-TERM ( r r r r r r r r r r r r -- r )
   {: px:r py:r pxt:r pyt:r qx:r qy:r qxt:r qyt:r
      rx:r ry:r rxt:r ryt:r :}
   px px f* py py f* f+
   qx ryt f* ry qxt f* f+  qy rxt f* rx qyt f* f+  f-  f*
   px pxt f* py pyt f* f+ 2.0 swap f*
   qx ry f* qy rx f* f-  f*  f+ ;

\ Stage D, Shewchuk's incircleexact, in doubles from w: ab, bc, cd, da,
\ ac, bd, a sum of two, cda, dab, abc, bcd, then three areas of 192:
\ the lifted points two at a time, a + b, and LIFT's temporaries, later
\ c + d.
8 constant CD  12 constant DA  16 constant AC  20 constant BD
24 constant SUM2  32 constant CDA  44 constant DAB  56 constant ABC
68 constant BCD  80 constant PAIR  272 constant FIRST
464 constant SECOND  656 constant D-DOUBLES

\ t = e + f, then h = t + g; answers h's length.
: MERGE3 ( ^r ^r ^r ^r ^r -- n )
   {: e:^ f:^ g:^ t:^ h:^ :}
   e 4 f 4 t MERGE {: len:n :}
   t len g 4 h MERGE ;

: CIRCLE-D ( ^r r r r r r r r r -- n )
   {: w:^ ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   w SUM2 AT {: t:^ :}  w SECOND AT {: tmp:^ :}
   w PAIR AT {: p1:^ :}  w PAIR 96 + AT {: p2:^ :}
   ax by bx ay w AB AT CROSS  bx cy cx by w BC AT CROSS
   cx dy dx cy w CD AT CROSS  dx ay ax dy w DA AT CROSS
   ax cy cx ay w AC AT CROSS  bx dy dx by w BD AT CROSS
   w CD AT w DA AT w AC AT t w CDA AT MERGE3 {: ncda:n :}
   w DA AT w AB AT w BD AT t w DAB AT MERGE3 {: ndab:n :}
   w BD AT NEGATE4  w AC AT NEGATE4
   w AB AT w BC AT w AC AT t w ABC AT MERGE3 {: nabc:n :}
   w BC AT w CD AT w BD AT t w BCD AT MERGE3 {: nbcd:n :}
   w BCD AT nbcd ax ay 1.0 tmp p1 LIFT {: na:n :}
   w CDA AT ncda bx by -1.0 tmp p2 LIFT {: nb:n :}
   p1 na p2 nb w FIRST AT MERGE {: nab:n :}
   w DAB AT ndab cx cy 1.0 tmp p1 LIFT {: nc:n :}
   w ABC AT nabc dx dy -1.0 tmp p2 LIFT {: nd:n :}
   p1 nc p2 nd w SECOND AT MERGE {: ncd:n :}
   w FIRST AT nab w SECOND AT ncd MERGE-SUM nip SIGN ;

\ Shewchuk's incircleadapt on scaled coordinates, his stage D replaced by
\ incircleexact.
: CIRCLE-ADAPT ( r r r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax dx f- ay dy f- bx dx f- by dy f- cx dx f- cy dy f-
   {: adx:r ady:r bdx:r bdy:r cdx:r cdy:r :}
   adx ady bdx bdy cdx cdy PERMANENT {: perm:r :}
   B-DOUBLES cells MEM:BYTES-ALLOC-LEN
   [: drop >FLOATS adx ady bdx bdy cdx cdy CIRCLE-B-SUM ;]
   MEM:WITH-BYTES {: det:r :}
   det CIRCLE-B perm f* DECIDED if exit then drop
   ax dx adx DIFF-TAIL ay dy ady DIFF-TAIL
   bx dx bdx DIFF-TAIL by dy bdy DIFF-TAIL
   cx dx cdx DIFF-TAIL cy dy cdy DIFF-TAIL
   {: adxt:r adyt:r bdxt:r bdyt:r cdxt:r cdyt:r :}
   adxt f0= adyt f0= and bdxt f0= and bdyt f0= and
   cdxt f0= and cdyt f0= and if det SIGN exit then
   CIRCLE-C perm f*  RESULT-B det fabs f*  f+ {: bound:r :}
   adx ady adxt adyt bdx bdy bdxt bdyt cdx cdy cdxt cdyt C-TERM
   bdx bdy bdxt bdyt cdx cdy cdxt cdyt adx ady adxt adyt C-TERM f+
   cdx cdy cdxt cdyt adx ady adxt adyt bdx bdy bdxt bdyt C-TERM f+
   det f+ bound DECIDED if exit then drop
   D-DOUBLES cells MEM:BYTES-ALLOC-LEN
   [: drop >FLOATS ax ay bx by cx cy dx dy CIRCLE-D ;]
   MEM:WITH-BYTES ;

\ The least ulp exponent and the greatest exponent of x; a zero widens
\ nothing.
: EXPONENTS ( r -- n n )
   IEEE754:F64>BITS {: bits:n :}
   bits $7FFFFFFFFFFFFFFF and 0= if 4096 -4096 exit then
   bits 52 rshift $7FF and {: field:n :}
   field 0= if -1074 -1023 exit then
   field 1075 -  field 1023 - ;
: WIDEN ( n n r -- n n )
   EXPONENTS {: lo:n hi:n lo2:n hi2:n :}
   lo lo2 min  hi hi2 max ;

\ The header's k for exponents lo and hi and the limits floor and
\ ceiling, and whether it exists.
: SHIFT ( n n n n -- n bool )
   {: lo:n hi:n floor:n ceiling:n :}
   0
   lo floor < if drop floor lo - then
   hi ceiling > if drop ceiling hi - then {: k:n :}
   k  lo k + floor >=  hi k + ceiling <= and ;

: POW2 ( n -- r ) 1023 + 52 lshift IEEE754:BITS>F64 ;

\ The monomial sums' naturals: positive and negative sums and a term of
\ LIMBS limbs, which hold 4 significands shifted 4 times 2045 bits and
\ summed 48 times; two products and a factor of 10 limbs; the points.
264 constant LIMBS
LIMBS BIGNUM:BYTES constant BIG-BYTES
10 BIGNUM:BYTES constant SMALL-BYTES
BIG-BYTES 3 * SMALL-BYTES 3 * + 8 cells + constant WIDE-BYTES

CAST: >NAT ( ^u8 -- ^n )
: POS ( ^u8 -- ^n ) >NAT ;
: NEG ( ^u8 -- ^n ) BIG-BYTES + >NAT ;
: TERM ( ^u8 -- ^n ) BIG-BYTES 2 * + >NAT ;
: SMALL ( ^u8 n -- ^n ) SMALL-BYTES * BIG-BYTES 3 * + + >NAT ;
: PRODUCT ( ^u8 -- ^n ) 0 SMALL ;
: SPARE ( ^u8 -- ^n ) 1 SMALL ;
: FACTOR ( ^u8 -- ^n ) 2 SMALL ;
: POINTS ( ^u8 -- ^r ) 3 SMALL-BYTES * BIG-BYTES 3 * + + >FLOATS ;

: WIDE-INIT ( ^u8 -- )
   {: w:^ :}
   LIMBS w POS BIGNUM:INIT  LIMBS w NEG BIGNUM:INIT
   LIMBS w TERM BIGNUM:INIT  10 w PRODUCT BIGNUM:INIT
   10 w SPARE BIGNUM:INIT  10 w FACTOR BIGNUM:INIT ;

\ x = m 2^e, m below 2^53: m and e of a nonzero x.
: SIGNIFICAND ( r -- n )
   IEEE754:F64>BITS {: bits:n :}
   bits $FFFFFFFFFFFFF and
   bits 52 rshift $7FF and 0<> if $10000000000000 or then ;
: ULP-EXP ( r -- n ) EXPONENTS drop ;

\ dst = src x's significand.
: TIMES ( ^u8 ^n r ^n -- )
   {: w:^ src:^ x:r dst:^ :}
   x SIGNIFICAND w FACTOR BIGNUM:SET
   src w FACTOR dst BIGNUM:PRODUCT ;

\ Adds a b c d, finite, to the sums: its significands' product shifted by
\ its exponents above 4 emin, the least.
: WIDE-TERM ( r r r r ^u8 n -- )
   {: a:r b:r c:r d:r w:^ emin:n :}
   a f0= b f0= or c f0= or d f0= or if exit then
   a SIGNIFICAND w PRODUCT BIGNUM:SET
   w w PRODUCT b w SPARE TIMES  w w SPARE c w PRODUCT TIMES
   w w PRODUCT d w SPARE TIMES
   0 w TERM BIGNUM:SET  w SPARE w TERM BIGNUM:SUM
   a ULP-EXP b ULP-EXP + c ULP-EXP + d ULP-EXP + emin 4 * -
   w TERM BIGNUM:SHL
   a f0< bool>n b f0< bool>n xor c f0< bool>n xor d f0< bool>n xor
   0<> if w TERM w NEG else w TERM w POS then BIGNUM:SUM ;

: ORIENT-WIDE-SUM ( r r r r r r ^u8 NUMBER:alloc-byte-len -- n )
   drop {: ax:r ay:r bx:r by:r cx:r cy:r w:^ :}
   w WIDE-INIT
   -52 -4096 ax WIDEN ay WIDEN bx WIDEN by WIDEN cx WIDEN cy WIDEN
   drop {: e:n :}
   ax by 1.0 1.0 w e WIDE-TERM
   ax cy fnegate 1.0 1.0 w e WIDE-TERM
   cx by fnegate 1.0 1.0 w e WIDE-TERM
   ay bx fnegate 1.0 1.0 w e WIDE-TERM
   ay cx 1.0 1.0 w e WIDE-TERM
   bx cy 1.0 1.0 w e WIDE-TERM
   w POS w NEG BIGNUM:COMPARE ;

\ The sign of the permutation that lists rows p q r s.
: PARITY ( n n n n -- r )
   {: p:n q:n r:n s:n :}
   p q > bool>n p r > bool>n + p s > bool>n +
   q r > bool>n + q s > bool>n + r s > bool>n +
   1 and 0<> if -1.0 else 1.0 then ;

\ Point idx's coordinates.
: X@ ( ^r n -- r ) 2 * AT @ ;
: Y@ ( ^r n -- r ) 2 * 1+ AT @ ;

\ The two monomials of rows p, q, r taking columns x, y, x^2 + y^2.
: LIFTED ( ^u8 n n n n -- )
   {: w:^ e:n p:n q:n r:n :}
   w POINTS {: pts:^ :}
   p q r 6 p - q - r - PARITY pts p X@ f* {: xp:r :}
   pts q Y@ {: yq:r :}
   xp yq pts r X@ pts r X@ w e WIDE-TERM
   xp yq pts r Y@ pts r Y@ w e WIDE-TERM ;

\ Rows p and q take columns x and y; each other row takes x^2 + y^2.
: LIFTS ( ^u8 n n n -- )
   {: w:^ e:n p:n q:n :}
   4 0 ?do
      i p <> i q <> and if w e p q i LIFTED then
   loop ;

\ The 4 by 4 determinant equals INCIRCLE's: subtracting d's row leaves
\ lifts that differ from La, Lb, Lc by multiples of the first two columns.
: CIRCLE-WIDE-SUM ( r r r r r r r r ^u8 NUMBER:alloc-byte-len -- n )
   drop {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r w:^ :}
   w WIDE-INIT
   w POINTS {: pts:^ :}
   ax pts ! ay pts 1 AT ! bx pts 2 AT ! by pts 3 AT !
   cx pts 4 AT ! cy pts 5 AT ! dx pts 6 AT ! dy pts 7 AT !
   4096 -4096 ax WIDEN ay WIDEN bx WIDEN by WIDEN
   cx WIDEN cy WIDEN dx WIDEN dy WIDEN drop {: e:n :}
   4 0 ?do 4 0 ?do
      i j <> if w e j i LIFTS then
   loop loop
   w POS w NEG BIGNUM:COMPARE ;

: ORIENT-EXACT ( r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax ay bx by cx cy ALL-FINITE? 0= if FMATH:E-DOMAIN throw then
   4096 -4096 ax WIDEN ay WIDEN bx WIDEN by WIDEN cx WIDEN cy WIDEN
   -450 500 SHIFT 0= if
      drop ax ay bx by cx cy WIDE-BYTES MEM:BYTES-ALLOC-LEN
      [: ORIENT-WIDE-SUM ;] MEM:WITH-BYTES exit
   then
   POW2 {: s:r :}
   ax s f* ay s f* bx s f* by s f* cx s f* cy s f* ORIENT-ADAPT ;

: CIRCLE-EXACT ( r r r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax ay bx by cx cy ALL-FINITE? dx FMATH:FINITE? and
   dy FMATH:FINITE? and 0= if FMATH:E-DOMAIN throw then
   4096 -4096 ax WIDEN ay WIDEN bx WIDEN by WIDEN
   cx WIDEN cy WIDEN dx WIDEN dy WIDEN
   -225 250 SHIFT 0= if
      drop ax ay bx by cx cy dx dy WIDE-BYTES MEM:BYTES-ALLOC-LEN
      [: CIRCLE-WIDE-SUM ;] MEM:WITH-BYTES exit
   then
   POW2 {: s:r :}
   ax s f* ay s f* bx s f* by s f* cx s f* cy s f* dx s f* dy s f*
   CIRCLE-ADAPT ;

public

\ 1 when a, b, c turn counterclockwise, -1 clockwise, 0 when collinear:
\ ( ax ay bx by cx cy -- n ). A NaN or an infinity throws FMATH:E-DOMAIN.
: ORIENT2 ( r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r :}
   ax ay bx by cx cy ORIENT-FILTER if exit then drop
   ax ay bx by cx cy ORIENT-EXACT ;

\ For a, b, c counterclockwise, 1 when d lies inside their circle, -1
\ outside, 0 on it; clockwise a, b, c flip the sign:
\ ( ax ay bx by cx cy dx dy -- n ). A NaN or an infinity throws
\ FMATH:E-DOMAIN.
: INCIRCLE ( r r r r r r r r -- n )
   {: ax:r ay:r bx:r by:r cx:r cy:r dx:r dy:r :}
   ax ay bx by cx cy dx dy CIRCLE-FILTER if exit then drop
   ax ay bx by cx cy dx dy CIRCLE-EXACT ;

;package
