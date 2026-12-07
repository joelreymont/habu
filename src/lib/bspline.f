\ bspline.f - B-spline curves and surfaces in binary64, package BSPLINE: the
\ point and its first derivatives at a parameter, non-rational or rational.
\ Knots are flat, each repeated by its multiplicity, in a `str` over binary64
\ cells. KNOTS! checks them once for a degree into a caller's `knots` record,
\ NET! checks points and weights once into a caller's `net` record, and
\ CURVE-AT and SURFACE-AT read both.
\ A curve over c knots of degree p takes n = c - p - 1 poles and covers
\ [k_p, k_n], clamped or not; a closed STEP curve, whose poles repeat, is
\ one of these. A periodic one is stated the same way, as Parasolid states
\ it, and repeats every period T = k_n - k_p: a parameter outside [k_p,
\ k_n] is first moved into [k_p, k_n) by whole periods, t + qT with q =
\ ceil((k_p - t)/T), rounded once (fma), one period less when that reaches
\ k_n, then clamped to [k_p, k_n], which rounding beyond about 2^52 T from
\ k_p, or an overflow of k_p - t, can miss. OCCT's periodic form, one
\ period of knots with end multiplicity e and n poles, is this one with
\ its knots continued by whole periods and its first p + 1 - e poles
\ repeated at the end.
\ Points are x y z cells, a surface's u-major: pole (i, j) is cell 3 (i nv + j).
\ Weights, one cell per pole in the same order, make the spline rational; an
\ empty `str` makes it non-rational.
\ Evaluation finds the span s, k_s <= t < k_(s+1), by binary search (t at the
\ range's end takes the last nonempty span), and runs de Boor's algorithm
\ over the knots k_(s-p+1) .. k_(s+p) and the p + 1 poles, each less the
\ span's origin and weighted as w x, w y, w z, w for a rational spline,
\ every step anchored at the nearer pole. With d0 and d1 the two values its
\ level p - 1 leaves, the point is d0 + a (d1 - d0), a = (t - k_s)/h, and
\ the derivative p (d1 - d0)/h, h = k_(s+1) - k_s: the right derivative at a
\ knot, the left one at the range's end. A rational point A/W has
\ derivative (A' - W' C)/W; the point then gets the origin back. A surface
\ runs the v pass on each of its p_u + 1 rows of poles, keeping each row's
\ point and v derivative, then the u pass on the points, giving S and S_u,
\ and on the v derivatives, giving S_v.
\ STORAGE CLASS. CALLER-OWNED: the knots and net records and the storage
\ they name. TASK-LOCAL: the evaluation's working poles and origin,
\ TASK:+USERS slots.

require src/lib/error.f
require src/lib/fmath.f
require src/lib/task.f

\ B-spline evaluation: -10170..-10179, minted here, beside the package its codes
\ belong to (docs/forth-card.md § 6).
-10170 constant E-BSPLINE-FIRST
-10179 constant E-BSPLINE-LAST

package BSPLINE

public

-10170 s" a B-spline degree below 1 or above BSPLINE:MAX-DEGREE (25); give a degree from 1 to 25"
   ERROR:CODE E-DEGREE
-10171 s" a B-spline knot that is not finite or is below the knot before it, or knots whose range is empty; give finite knots in non-decreasing order, the range's ends apart"
   ERROR:CODE E-KNOTS
-10172 s" B-spline knots whose count does not fit the degree: not whole binary64 cells, or fewer than 2 (degree + 1); give whole cells, 2 (degree + 1) knots or more"
   ERROR:CODE E-KNOT-COUNT
-10173 s" B-spline points or weights whose count does not match the knots: give 3 cells for each pole the knots take and 1 weight for each pole, or no weights"
   ERROR:CODE E-POLE-COUNT
-10174 s" a B-spline parameter that is not finite or lies outside the knots' range; give a finite parameter in the range, or any finite one for a periodic spline"
   ERROR:CODE E-PARAMETER
-10175 s" a B-spline weight that is not finite or below the smallest normal binary64 (2^-1022); give weights of at least 2^-1022"
   ERROR:CODE E-WEIGHT

25 constant MAX-DEGREE

\ What KNOTS! stores; only it writes one. top is the last span below the
\ range's end, the highest a parameter can fall in.
STRUCTURE knots OPAQUE DERIVE addr
   FIELD flat str
   FIELD degree n
   FIELD poles n
   FIELD periodic bool
   FIELD first r
   FIELD last r
   FIELD top n
;STRUCTURE

\ What NET! stores; only it writes one. It names the caller's storage,
\ which the caller keeps alive and unchanged while it is used.
STRUCTURE net OPAQUE DERIVE addr
   FIELD points ^r
   FIELD weights ^r
   FIELD count n
   FIELD rational bool
;STRUCTURE

private

CAST: >REALS ( ^u8 -- ^r )

1 cells constant CELL-BYTES
MAX-DEGREE 1+ 4 * constant WORK-CELLS

\ The de Boor working poles: 4 cells per pole, as LOAD stores them.
WORK-CELLS TASK:+USERS D-POLES r
WORK-CELLS TASK:+USERS R-POLES r
WORK-CELLS TASK:+USERS V-POLES r
\ The span's origin, x y z, subtracted from each pole before weighting.
3 TASK:+USERS ORIGIN r

: REALS ( str -- ^r ) STR:DATA >REALS ;
: CELL@ ( ^r n -- r ) cells + @ ;
: CELL-COUNT ( str -- n ) STR:LEN CELL-BYTES / ;
: WHOLE? ( str -- bool ) STR:LEN CELL-BYTES mod 0= ;

: ORDERED ( ^r n -- )
   {: f:^ c:n :}
   c 0 ?do f i CELL@ FMATH:FINITE? 0= if E-KNOTS throw then loop
   c 1 ?do f i CELL@ f i 1- CELL@ f< if E-KNOTS throw then loop ;

\ The last span below the range's end: the highest s <= n - 1 with
\ k_s < k_n. The range is not empty, so s >= p.
: TOP-SPAN ( ^r n -- n )
   {: f:^ n:n :}
   n 1- begin f over CELL@ f n CELL@ f< 0= while 1- repeat ;

: OPEN! ( ^r n n ^knots -- )
   {: f:^ c:n p:n k:^ :}
   c p 1+ 2 * < if E-KNOT-COUNT throw then
   c p - 1- {: n:n :}
   f p CELL@ f n CELL@ f< 0= if E-KNOTS throw then
   n k KNOTS-POLES !
   f p CELL@ k KNOTS-FIRST !  f n CELL@ k KNOTS-LAST !
   f n TOP-SPAN k KNOTS-TOP ! ;

: WEIGHTS ( str -- )
   {: wts:str :}
   wts REALS  1.0 -1022 FMATH:LDEXP {: f:^ tiny:r :}
   wts CELL-COUNT 0 ?do
      f i CELL@ {: w:r :}
      w FMATH:FINITE? 0=  w tiny f< or if E-WEIGHT throw then
   loop ;

public

\ Checks flat knots for degree p, periodic or not, and stores them in k.
\ The record names the knots' storage, which the caller keeps alive and
\ unchanged while it uses k. Rejects a degree outside 1..MAX-DEGREE
\ (E-DEGREE); a knot not finite or below the one before it, or an empty range
\ (E-KNOTS); and a length that is not whole cells or fewer than 2 (p + 1)
\ knots (E-KNOT-COUNT). A rejected k is left unchanged.
: KNOTS! ( str n bool ^knots -- )
   {: s:str p:n per:bool k:^ :}
   p 1 < p MAX-DEGREE > or if E-DEGREE throw then
   s WHOLE? 0= if E-KNOT-COUNT throw then
   s REALS s CELL-COUNT {: f:^ c:n :}
   c 2 < if E-KNOT-COUNT throw then
   f c ORDERED
   f c p k OPEN!  per k KNOTS-PERIODIC !
   s k KNOTS-FLAT !  p k KNOTS-DEGREE ! ;

\ The number of poles k's knots take.
: POLES ( ^knots -- n ) KNOTS-POLES @ ;

\ k's parameter range [first, last]: one period for a periodic spline.
: RANGE ( ^knots -- r r )
   {: k:^ :}
   k KNOTS-FIRST @ k KNOTS-LAST @ ;

\ Checks points, 3 cells a pole, and weights, one a pole or none for a
\ non-rational spline, and stores them in t. Rejects points that are not
\ whole poles or weights of another count (E-POLE-COUNT), and a weight
\ not finite or below 2^-1022 (E-WEIGHT). A rejected t is left unchanged.
: NET! ( str str ^net -- )
   {: pts:str wts:str t:^ :}
   pts STR:LEN 3 cells mod 0<> if E-POLE-COUNT throw then
   pts STR:LEN 3 cells / {: n:n :}
   wts STR:LEN 0<>  wts STR:LEN n cells <>  and if E-POLE-COUNT throw then
   wts WEIGHTS
   pts REALS t NET-POINTS !  wts REALS t NET-WEIGHTS !
   n t NET-COUNT !  wts STR:LEN 0<> t NET-RATIONAL ! ;

private

\ t when it lies in [first, last], else t moved by whole periods, then
\ clamped, into [first, last].
: IN-PERIOD ( ^knots r -- r )
   {: k:^ t:r :}
   k RANGE {: lo:r hi:r :}
   t lo f>= t hi f<= and if t exit then
   hi lo f- {: per:r :}
   lo t f- per f/ {: x:r :}
   x fabs 1 52 lshift s>f f>= if x else x FMATH:FCEIL s>f then {: q:r :}
   per q t fma {: u:r :}
   u hi f< 0= if per q 1.0 f- t fma else u then lo FMATH:FMAX
   hi FMATH:FMIN ;

\ The highest s in [lo, hi] with k_s <= t, given k_lo <= t.
: SEARCH ( ^r r n n -- n )
   {: f:^ t:r lo:n hi:n :}
   lo hi begin 2dup < while
      2dup + 1+ 1 rshift {: mid:n :}
      f mid CELL@ t f> if drop mid 1- else nip mid swap then
   repeat drop ;

\ The span of t and t as the span reads it, moved into one period for a
\ periodic spline; a t outside the range of one that is not, or not finite,
\ is E-PARAMETER.
: SPAN ( ^knots r -- n r )
   {: k:^ t:r :}
   t FMATH:FINITE? 0= if E-PARAMETER throw then
   k KNOTS-PERIODIC @ if k t IN-PERIOD else
      t k KNOTS-FIRST @ f< t k KNOTS-LAST @ f> or if E-PARAMETER throw then
      t
   then {: u:r :}
   k KNOTS-FLAT @ REALS u k KNOTS-DEGREE @ k KNOTS-TOP @ SEARCH u ;

\ k_(s-p+1) .. k_(s+p), the 2p knots de Boor's algorithm reads over span s.
: SPAN-KNOTS ( ^knots n -- ^r )
   {: k:^ s:n :}
   k KNOTS-FLAT @ REALS  s k KNOTS-DEGREE @ - 1+ cells + ;

\ The pole of basis s - p, the first over span s.
: FIRST-POLE ( ^knots n -- n ) swap KNOTS-DEGREE @ - ;

\ Coordinate c of pole idx of nt.
: COORD ( ^net n n -- r )
   {: nt:^ idx:n c:n :}
   nt NET-POINTS @ idx 3 * c + CELL@ ;

\ Whether x lies within a factor of two of o, on o's side of 0: then x - o
\ is exact (Sterbenz), so a coordinate the poles share stays exact.
: NEAR? ( r r -- bool )
   {: x:r o:r :}
   o 0.0 f> if x o 0.5 f* f>= x 0.5 f* o f<= and exit then
   x o 0.5 f* f<= x 0.5 f* o f>= and ;

\ ORIGIN zeroed in each coordinate where one of the w poles from idx on
\ does not lie near it.
: NARROW ( ^net n n -- )
   {: nt:^ idx:n w:n :}
   w 0 ?do 3 0 ?do
      nt idx j + i COORD i ORIGIN @ NEAR? 0= if 0.0 i ORIGIN ! then
   loop loop ;

\ ORIGIN over the m rows of w poles from pole first on, rows nv apart: each
\ coordinate the first pole's while every pole is NEAR? it, else 0.
: ORIGIN! ( ^net n n n n -- )
   {: nt:^ first:n nv:n m:n w:n :}
   3 0 ?do nt first i COORD i ORIGIN ! loop
   m 0 ?do nt first i nv * + w NARROW loop ;

\ Pole idx of nt into the 4 cells at d, less ORIGIN and weighted: w (x - o),
\ w (y - o), w (z - o), w, with w = 1 when not rational.
: LOAD ( ^net n ^r -- )
   {: nt:^ idx:n d:^ :}
   nt NET-RATIONAL @ if nt NET-WEIGHTS @ idx CELL@ else 1.0 then {: w:r :}
   3 0 ?do nt idx i COORD i ORIGIN @ f- w f* d i cells + ! loop
   w d 3 cells + ! ;

\ The m poles from idx on into the poles at d.
: GATHER ( ^net n n ^r -- )
   {: nt:^ idx:n m:n d:^ :}
   m 0 ?do nt idx i + d i 4 * cells + LOAD loop ;

\ Pole a moved toward pole b, al = (t - a0)/g and be = (b0 - t)/g: each
\ cell x of a becomes x + al (y - x) when al <= 1/2, else y + be (x - y),
\ y b's, so a step that lands on a pole gives it exactly.
: LERP ( ^r ^r r r -- )
   {: a:^ b:^ al:r be:r :}
   4 0 ?do
      a i CELL@ {: x:r :}  b i CELL@ {: y:r :}
      al 0.5 f<= if x al y x f- f* f+ else y be x y f- f* f+ then
      a i cells + !
   loop ;

\ The last step for one cell, x at a and y at b: x + al (y - x), or
\ y - be (y - x) when al > 1/2, into a, scale (y - x) into b.
: SPLIT ( ^r ^r r r r -- )
   {: a:^ b:^ al:r be:r scale:r :}
   a @ {: x:r :}  b @ {: y:r :}  y x f- {: diff:r :}
   al 0.5 f<= if x al diff f* f+ else y be diff f* f- then a !
   scale diff f* b ! ;

\ The last level, from d0 at d and d1 4 cells on: the point into d0, the
\ derivative into d1.
: FINAL ( ^r r r r -- )
   {: d:^ al:r be:r scale:r :}
   4 0 ?do d i cells +  d 4 i + cells +  al be scale SPLIT loop ;

\ de Boor's algorithm over the p + 1 poles at d, 4 cells apart, with the 2p
\ knots at kn: level r turns value q and q + 1 into value q, so the point
\ ends in pole 0 and the derivative in pole 1.
: DE-BOOR ( ^r ^r r n -- )
   {: d:^ kn:^ t:r p:n :}
   p 1 ?do
      p i - 1+ 0 ?do
         kn i j + 1- CELL@ {: a:r :}  kn i p + CELL@ {: b:r :}
         b a f- {: g:r :}
         d i 4 * cells +  d i 1+ 4 * cells +
         t a f- g f/  b t f- g f/  LERP
      loop
   loop
   kn p 1- CELL@ {: a:r :}  kn p CELL@ {: b:r :}  b a f- {: h:r :}
   d  t a f- h f/  b t f- h f/  p s>f h f/  FINAL ;

\ Coordinate c of the point at d less ORIGIN: divided by its weight when
\ rational.
: CENTRED ( ^r n bool -- r )
   {: d:^ c:n rat:bool :}
   d c CELL@  rat if d 3 CELL@ f/ then ;

\ The point at d.
: POINT ( ^r bool -- r r r )
   {: d:^ rat:bool :}
   d 0 rat CENTRED 0 ORIGIN @ f+
   d 1 rat CENTRED 1 ORIGIN @ f+
   d 2 rat CENTRED 2 ORIGIN @ f+ ;

\ Coordinate c of the derivative e of the point at d: (e - e_w C)/w when
\ rational, C less ORIGIN.
: SLOPE ( ^r ^r n bool -- r )
   {: d:^ e:^ c:n rat:bool :}
   e c CELL@  rat 0= if exit then
   e 3 CELL@ d c rat CENTRED f* f-  d 3 CELL@ f/ ;

: TANGENT ( ^r ^r bool -- r r r )
   {: d:^ e:^ rat:bool :}
   d e 0 rat SLOPE  d e 1 rat SLOPE  d e 2 rat SLOPE ;

public

\ The point C(t) and derivative C'(t) of the curve with knots k and points
\ and weights nt: x y z, then dx/dt dy/dt dz/dt. Rejects nt of another
\ count than k's poles (E-POLE-COUNT) and a t not finite or, unless
\ periodic, outside k's range (E-PARAMETER).
: CURVE-AT ( ^knots ^net r -- r r r r r r )
   {: k:^ nt:^ t:r :}
   nt NET-COUNT @ k POLES <> if E-POLE-COUNT throw then
   k t SPAN {: s:n u:r :}
   k s FIRST-POLE  k KNOTS-DEGREE @ 1+  0 D-POLES {: idx:n m:n d:^ :}
   nt idx 0 1 m ORIGIN!  nt idx m d GATHER
   d  k s SPAN-KNOTS  u  m 1- DE-BOOR
   nt NET-RATIONAL @ {: rat:bool :}
   d rat POINT  d d 4 cells + rat TANGENT ;

private

\ Keeps the point and derivative at d as pole a of R-POLES and V-POLES.
: KEEP ( ^r n -- )
   {: d:^ a:n :}
   4 0 ?do
      d i CELL@ a 4 * i + R-POLES !
      d 4 i + CELL@ a 4 * i + V-POLES !
   loop ;

\ The v pass at v over span sv of kv on the m rows of the patch from pole
\ first on, after ORIGIN over the patch: each row's point and v
\ derivative to KEEP.
: V-PASS ( ^net ^knots n n n r -- )
   {: nt:^ kv:^ sv:n first:n m:n v:r :}
   kv POLES  kv KNOTS-DEGREE @  0 D-POLES {: nv:n p:n d:^ :}
   nt first nv m p 1+ ORIGIN!
   m 0 ?do
      nt first i nv * + p 1+ d GATHER
      d kv sv SPAN-KNOTS v p DE-BOOR  d i KEEP
   loop ;

public

\ The point S(u, v) and partial derivatives S_u and S_v of the surface with
\ knots ku and kv and points and weights nt, pole (i, j) at cell 3 (i nv +
\ j): x y z, then S_u, then S_v. Rejects as CURVE-AT does, against ku's
\ poles times kv's.
: SURFACE-AT ( ^knots ^knots ^net r r -- r r r r r r r r r )
   {: ku:^ kv:^ nt:^ u:r v:r :}
   nt NET-COUNT @ ku POLES kv POLES * <> if E-POLE-COUNT throw then
   ku u SPAN {: su:n uu:r :}  kv v SPAN {: sv:n vv:r :}
   ku su FIRST-POLE kv POLES *  kv sv FIRST-POLE + {: first:n :}
   nt kv sv first ku KNOTS-DEGREE @ 1+ vv V-PASS
   ku su SPAN-KNOTS  ku KNOTS-DEGREE @ {: kn:^ p:n :}
   0 R-POLES kn uu p DE-BOOR  0 V-POLES kn uu p DE-BOOR
   nt NET-RATIONAL @ {: rat:bool :}
   0 R-POLES rat POINT
   0 R-POLES 4 R-POLES rat TANGENT
   0 R-POLES 0 V-POLES rat TANGENT ;

;package
