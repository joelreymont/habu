\ bspline.f - B-spline curves and surfaces in binary64, package BSPLINE: the
\ point and its first derivatives at a parameter, non-rational or rational,
\ a curve split in two at a parameter, a curve's and a surface's nearest
\ point to a point, whether a curve turns within a radius, bounds on a
\ span's derivatives, where a line crosses a curve, and the natural
\ cubic spline through points.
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
\ A second derivative comes from the three values e0, e1, e2 level p - 2
\ leaves: p (p - 1) ((e2 - e1)/(k_(s+2) - k_s) - (e1 - e0)/(k_(s+1) -
\ k_(s-1)))/h, 0 for degree 1. A surface keeps each row's second v
\ derivative too, and the u passes give S_uu from the points, S_uv from
\ the v derivatives and S_vv from the second ones; a rational one's are
\ (A_uu - 2 W_u S_u - W_uu S)/W, (A_uv - W_u S_v - W_v S_u - W_uv S)/W
\ and (A_vv - 2 W_v S_v - W_vv S)/W.
\ THROUGH solves for M_k, the second derivative at point k's parameter t_k,
\ in each coordinate x. With h_k = t_(k+1) - t_k and d_k = (x_(k+1) - x_k)/h_k,
\ the first derivative is continuous at t_k when
\ h_(k-1) M_(k-1) + 2 (h_(k-1) + h_k) M_k + h_k M_(k+1) = 6 (d_k - d_(k-1)),
\ with M 0 at both ends: a diagonally dominant tridiagonal system, which
\ elimination without pivoting solves. Pole k + 1 is the polar form of the
\ cubic beside t_k at t_(k-1), t_k and t_(k+1), the end knots repeated:
\ x_k + (h_k - h_(k-1)) C'(t_k)/3 - h_(k-1) h_k M_k/6, h 0 outside the ends.
\ SPLIT inserts t, in span s where r knots already equal it, h =
\ max(0, p - r) times (Boehm). With W_0 .. W_(p-r) the poles from s - p
\ on, insertion j, from 1 to h, moves W_i toward W_(i+1) by
\ (t - k_(l+i))/(k_(s+1+i) - k_(l+i)), l = s - p + j, for i from 0 to
\ p - j - r, as the homogeneous w x, w y, w z, w move; W_0 is then the
\ new pole l and W_(p-j-r) the new pole s - r + h - j.
\ CURVE-NEAREST looks for the least squared distance d2 = |C(t) - P|^2,
\ half of whose derivative is f(t) = C'(t) . (C(t) - P). It probes the
\ range's start and, in each nonempty span, 4p evenly spaced parameters,
\ the span's end the last. Where f is below 0 at one probe and above 0 at
\ the next, a local minimum lies between them, or a knot where C' jumps
\ and f with it: a secant search with Illinois's halving of the end kept
\ twice, bisecting after any step that leaves more than half the bracket,
\ narrows it until f is 0 at its probe, which is then the minimum, or its
\ ends are adjacent binary64, the upper then the minimum, the knot itself
\ at a jump: d2, flat to binary64 there, would place it only to about
\ 2^-26 of the distance, f's sign to f's rounding.
\ SURFACE-NEAREST looks for the least d2 = |S(u, v) - P|^2, half of whose
\ gradient is g = (S_u . r, S_v . r), r = S - P, and half of whose
\ Hessian is H = [S_u . S_u + S_uu . r, S_u . S_v + S_uv . r; ...,
\ S_v . S_v + S_vv . r]. It first finds the patch, a nonempty span in u
\ by one in v, whose poles' box, which holds the patch, lies nearest P,
\ then every other patch whose box lies no farther than the nearest
\ point found so far. In each it samples d2 at 4p_u + 1 by 4p_v + 1
\ evenly spaced parameters, the patch's edges included, and descends
\ from each sample no farther than its neighbours. A parameter at an end
\ of a range that is not periodic, where g points out of the range, is
\ held; a periodic one moves freely. Each step of the descent is
\ Newton's, -H^-1 g over the free parameters, where H is positive
\ definite over them, else Gauss-Newton's, with S_u . S_u, S_u . S_v and
\ S_v . S_v alone, where that is, and is scaled to fit within each
\ range's width; it is tried whole, then halved, the point held in the
\ ranges, until d2 does not rise. When the step rounds to nothing first,
\ the step along the diagonal of Gauss-Newton's matrix is tried the same
\ way. The descent ends at the first step that leaves d2
\ unchanged, or when neither step lowers it.
\ TURNS-WITHIN? reads the curve as A/W, A = (w x, w y), P = (A, W). With
\ D = det(P, P', P'') and H = A'W - AW', C' = H/W^2 and C' x C'' = D/W^3,
\ so the signed curvature is D W^3/|H|^3: the curve turns to side s, 1 to
\ the left and -1 to the right, on a radius at most r exactly where s D >= 0
\ and Q = r^2 D^2 W^6 - |H|^6 >= 0, and at a zero derivative H = 0, D = 0
\ and Q = 0. Each nonempty span is a Bezier piece whose poles, the
\ blossoms at its ends, de Boor's levels give. s D, of degree 3p - 3, and
\ Q, of degree 12p - 6, are formed from the hodographs' scaled Bernstein
\ coefficients, C(n, i) times the usual ones, whose products are
\ convolutions. Every value is a ball, a binary64 and a bound on its
\ distance from the exact one, each operation's bound grown past its
\ rounding and any underflow. A piece where every coefficient of s D, or
\ every one of Q, lies below 0 with its bound does not turn so: each is a
\ sum of positive basis functions times its coefficients. One where s D
\ >= 0 and Q >= 0 hold at an end within three times their bounds and, for
\ Q, 2^-42 of the sum of its two terms, counts as turning so. Any other is
\ halved by de Casteljau's steps at 1/2, on the poles of P, P' and P'' each
\ as a curve of its own, and each half decided, down to 2^-64 of the span,
\ where it counts as turning so. x, y and w are scaled by powers of two, r
\ with x and y, so that each is within 1; Q is then formed as
\ r^2 D^2 W^6 - |H|^6 when the scaled r is at most 1, else as
\ D^2 W^6 - |H|^6/r^2, which has its sign, so that no factor exceeds 1 and
\ no product overflows.
\ CURVE-SPAN-BOUNDS and SURFACE-SPAN-BOUNDS bound derivatives over one
\ nonempty span by the control net's hull (Piegl and Tiller). With
\ H_i = (w_i (P_i - o), w_i) and A = sum N_i H_i = (W (C - o), W), A'
\ over span s of degree p is a convex combination of the poles
\ p (H_(i+1) - H_i)/(k_(i+p+1) - k_(i+1)), i from s - p below s, and A''
\ of (p - 1) times their differences over k_(i+p+1) - k_(i+2), so each
\ is at most its largest pole; a surface's A_uu, A_uv and A_vv take the
\ same steps twice along u, along u then v, and twice along v. A net
\ that is not rational, o 0 and w 1, gives the bounds so. A rational one
\ takes them through C' = (A' - W' (C - o))/W and C'' = (A'' - 2 W' C'
\ - W'' (C - o))/W, and S_uv = (A_uv - W_u S_v - W_v S_u - W_uv (S - o))/W
\ alike, with |C - o| at most the farthest pole from o, the middle of the
\ poles' box, and W at least the least weight. Each pole is
\ a ball as TURNS-WITHIN?'s and each bound rounded up, so none lies below
\ its exact maximum; a point not finite makes each bound it enters +inf.
\ CURVE-CROSSINGS reads the curve's side of the line through (px, py)
\ along (dx, dy) as h = W ((x - px) dy - (y - py) dx), W the weight, which
\ is 0 exactly where the curve meets the line and, W being positive, of
\ its side's sign elsewhere. h is linear in the homogeneous poles, so it is
\ the non-rational spline over the same knots whose de Boor values are
\ each pole's w ((x - px) dy - (y - py) dx). Each nonempty span's
\ Bernstein coefficients c_0 .. c_p are the blossoms at its ends, de
\ Boor's levels on those values, c_p taken from the next span's c_0
\ where the knot between them is repeated at most p times, and from the
\ first span's c_0 after the last on a periodic curve, which is read as
\ closing at its seam, so neighbouring spans read one value at the knot
\ they share; at an inner knot repeated more often the curve breaks, and
\ each side's end is read as a range end. Its derivatives' coefficients
\ are the differences, level k of degree p - k; from level p - 1 up, each
\ level's roots in u in (0, 1) are found between the next level's, where
\ it is monotone: where its de Casteljau values at two neighbours are of
\ opposite signs, by bisection to adjacent binary64, the lower answered,
\ or where one is 0. Level 1's roots, h's turns, split the span into
\ stretches over which h is monotone, each crossing between two of them
\ bisected in t to adjacent binary64. A knot or a turn where |h| <= B, a
\ bound on h's rounding, counts as on the line. Breakpoints on it in a
\ row, between which h is monotone and so within B, are one place,
\ answered once, at a knot when the run holds one; a span on the line
\ answers its ends. Every value of h is scaled by a power of two, exact
\ but for a value that turns subnormal, a loss far below B, so that the
\ largest pole term lies within 1 and no blossom or difference overflows.
\ STORAGE CLASS. CALLER-OWNED: the knots and net records and the storage
\ they name, the vector SPLIT appends to, the vectors THROUGH appends to
\ and works in, and the vector CURVE-CROSSINGS appends to. TASK-LOCAL:
\ the evaluation's and the split's working poles, the origin, the
\ nearest point's target, probes and bracket, the surface's jet,
\ descent, patches and sampled rows, and the span bounds' working
\ balls, TASK:+USER and TASK:+USERS slots, and TURNS-WITHIN?'s and
\ CURVE-CROSSINGS's blocks and records, MEM:WITH-BYTES and
\ MEM:WITH-RECORD scopes.

require src/lib/error.f
require src/lib/fmath.f
require src/lib/fsm.f
require src/lib/ieee754.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/task.f
require src/lib/vector.f

\ B-splines: -10170..-10179, minted here, beside the package its codes
\ belong to (docs/forth-card.md § 6).
-10170 constant E-BSPLINE-FIRST
-10179 constant E-BSPLINE-LAST
\ The block is full; its growth region is -10310..-10319.
-10310 constant E-BSPLINE-GROWTH-FIRST
-10319 constant E-BSPLINE-GROWTH-LAST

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
-10176 s" points no B-spline can be put through: fewer than 2, not whole x y z cells, one not finite or 2^512 or more from the next, or two in a row that coincide, closer than 2^-52 of the length through all; give 2 or more finite points, each apart from the one before it"
   ERROR:CODE E-POINTS
-10177 s" a B-spline split at a parameter that is not finite or not strictly inside the knots' range; give a finite parameter between the range's ends, neither end"
   ERROR:CODE E-SPLIT-PARAMETER
-10178 s" a periodic B-spline to split; state its knots as not periodic, which covers one period, and split that"
   ERROR:CODE E-SPLIT-PERIODIC
-10179 s" a point that is not finite given for a B-spline curve's or surface's nearest point to it; give a point whose x, y and z are finite"
   ERROR:CODE E-NEAREST-POINT
-10310 s" a line given for a B-spline curve's crossings that is not finite or whose direction has length 0, or a pole not finite or so far from the line's point that its distance, times its weight, overflows; give a finite point near the curve, a direction of nonzero length and finite poles"
   ERROR:CODE E-LINE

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

\ The working poles, 4 cells per pole: de Boor's as LOAD stores them, and
\ in D-POLES a split's as TAKE-POLE does.
WORK-CELLS TASK:+USERS D-POLES r
WORK-CELLS TASK:+USERS R-POLES r
WORK-CELLS TASK:+USERS V-POLES r
\ Each row's second v derivative, as V-POLES holds its first.
WORK-CELLS TASK:+USERS W-POLES r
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

\ The weight of pole idx, 1 when not rational.
: WEIGHT@ ( ^net n -- r )
   {: nt:^ idx:n :}
   nt NET-RATIONAL @ if nt NET-WEIGHTS @ idx CELL@ else 1.0 then ;

\ Coordinate c of pole idx less ORIGIN's.
: OFFSET ( ^net n n -- r )
   {: nt:^ idx:n c:n :}
   nt idx c COORD c ORIGIN @ f- ;

\ Pole idx of nt into the 4 cells at d, less ORIGIN and weighted: w (x - o),
\ w (y - o), w (z - o), w, with w = 1 when not rational.
: LOAD ( ^net n ^r -- )
   {: nt:^ idx:n d:^ :}
   nt idx WEIGHT@ {: w:r :}
   3 0 ?do nt idx i OFFSET w f* d i cells + ! loop
   w d 3 cells + ! ;

\ The m poles from idx on into the poles at d.
: GATHER ( ^net n n ^r -- )
   {: nt:^ idx:n m:n d:^ :}
   m 0 ?do nt idx i + d i 4 * cells + LOAD loop ;

\ x moved toward y by al, be = 1 - al: x + al (y - x) when al <= 1/2,
\ else y + be (x - y), so a step that lands on y gives it exactly.
: TOWARD ( r r r r -- r )
   {: x:r y:r al:r be:r :}
   al 0.5 f<= if x al y x f- f* f+ else y be x y f- f* f+ then ;

\ Pole a moved toward pole b, al = (t - a0)/g and be = (b0 - t)/g: each
\ cell of a moved TOWARD b's.
: LERP ( ^r ^r r r -- )
   {: a:^ b:^ al:r be:r :}
   4 0 ?do a i CELL@ b i CELL@ al be TOWARD a i cells + ! loop ;

\ The last step for one cell, x at a and y at b: x + al (y - x), or
\ y - be (y - x) when al > 1/2, into a, scale (y - x) into b.
: LERP-SLOPE ( ^r ^r r r r -- )
   {: a:^ b:^ al:r be:r scale:r :}
   a @ {: x:r :}  b @ {: y:r :}  y x f- {: diff:r :}
   al 0.5 f<= if x al diff f* f+ else y be diff f* f- then a !
   scale diff f* b ! ;

\ The last level, from d0 at d and d1 4 cells on: the point into d0, the
\ derivative into d1.
: FINAL ( ^r r r r -- )
   {: d:^ al:r be:r scale:r :}
   4 0 ?do d i cells +  d 4 i + cells +  al be scale LERP-SLOPE loop ;

\ Levels lo to hi - 1 of de Boor's algorithm over the p + 1 poles at d, 4
\ cells apart, with the 2p knots at kn: level r turns value q and q + 1
\ into value q.
: LEVELS ( ^r ^r r n n n -- )
   {: d:^ kn:^ t:r p:n lo:n hi:n :}
   hi lo ?do
      p i - 1+ 0 ?do
         kn i j + 1- CELL@ {: a:r :}  kn i p + CELL@ {: b:r :}
         b a f- {: g:r :}
         d i 4 * cells +  d i 1+ 4 * cells +
         t a f- g f/  b t f- g f/  LERP
      loop
   loop ;

\ The last level, from values 0 and 1 at d.
: LAST-LEVEL ( ^r ^r r n -- )
   {: d:^ kn:^ t:r p:n :}
   kn p 1- CELL@ {: a:r :}  kn p CELL@ {: b:r :}  b a f- {: h:r :}
   d  t a f- h f/  b t f- h f/  p s>f h f/  FINAL ;

\ de Boor's algorithm: the point ends in pole 0 and the derivative in
\ pole 1.
: DE-BOOR ( ^r ^r r n -- )
   {: d:^ kn:^ t:r p:n :}
   d kn t p 1 p LEVELS  d kn t p LAST-LEVEL ;

\ The second derivative from values 0, 1 and 2 at d, those level p - 2
\ leaves, into pole 3.
: SECOND ( ^r ^r n -- )
   {: d:^ kn:^ p:n :}
   kn p 2 - CELL@ {: k0:r :}  kn p 1- CELL@ {: k1:r :}
   kn p CELL@ {: k2:r :}  kn p 1+ CELL@ {: k3:r :}
   p p 1- * s>f k2 k1 f- f/ {: c:r :}
   4 0 ?do
      d i CELL@ {: e0:r :}  d 4 i + CELL@ {: e1:r :}
      d 8 i + CELL@ {: e2:r :}
      e2 e1 f- k3 k1 f- f/  e1 e0 f- k2 k0 f- f/  f-  c f*
      d 12 i + cells + !
   loop ;

\ de Boor's algorithm keeping the second derivative too, in pole 2.
: DE-BOOR2 ( ^r ^r r n -- )
   {: d:^ kn:^ t:r p:n :}
   p 1 = if
      d kn t p DE-BOOR  4 0 ?do 0.0 d 8 i + cells + ! loop exit
   then
   d kn t p 1 p 1- LEVELS  d kn p SECOND
   d kn t p p 1- p LEVELS  d kn t p LAST-LEVEL
   4 0 ?do d 12 i + CELL@ d 8 i + cells + ! loop ;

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

private

\ In the words below p is the points, c their count, t the address of t_0 in
\ the flat knots, h that of h_0, 0 on both sides of the h_k, u that of the
\ elimination's ratios, x one coordinate of the points and m that coordinate
\ of the M_k, each point or M_k 3 cells after the one before it.

: ROW@ ( ^r n -- r ) 3 * CELL@ ;
: ROW! ( r ^r n -- ) 3 * cells + ! ;

: STEP ( ^r n -- r )
   {: x:^ k:n :}
   x k 1+ ROW@ x k ROW@ f- ;
: STEP2 ( ^r n -- r ) STEP dup f* ;

: CHORD ( ^r n -- r )
   {: p:^ k:n :}
   p k STEP2  p 1 cells + k STEP2 f+  p 2 cells + k STEP2 f+ fsqrt ;

: SCALE ( ^r n r -- )
   {: a:^ n:n len:r :}
   n 0 ?do a i CELL@ len f/ a i cells + ! loop ;

\ The h_k, t_1 .. t_(c-1) and the last one's 3 repeats; the knots up to t_0
\ are 0. A difference of two t_k would lose a short h_k's digits.
: PARAMETERS ( ^r n ^r ^r -- )
   {: p:^ c:n t:^ h:^ :}
   0.0 c 1- 0 ?do
      p i CHORD dup h i cells + !  f+ dup t i 1+ cells + !
   loop {: len:r :}
   h c 1- len SCALE  t c len SCALE
   3 0 ?do 1.0 t c i + cells + ! loop ;

\ Whether every h_k is at least 2^-52; a length that is 0 or not finite
\ leaves one that is 0 or not a number.
: APART? ( ^r n -- bool )
   {: h:^ c:n :}
   1.0 -52 FMATH:LDEXP {: least:r :}
   true c 1- 0 ?do h i CELL@ least f>= and loop ;

\ What elimination leaves on M_k.
: PIVOT ( ^r ^r n -- r )
   {: h:^ u:^ k:n :}
   h k 1- CELL@ {: a:r :}
   a h k CELL@ f+ 2.0 f*  a u k 1- CELL@ f*  f- ;

\ u_k = h_k over the pivot, for the points between the ends; u_0 is 0.
: RATIOS ( ^r ^r n -- )
   {: h:^ u:^ c:n :}
   c 1- 1 ?do h i CELL@  h u i PIVOT f/  u i cells + ! loop ;

\ d_k.
: SECANT ( ^r ^r n -- r )
   {: h:^ x:^ k:n :}
   x k STEP h k CELL@ f/ ;

\ M_k + u_k M_(k+1) in place of M_k, from M_(k-1)'s.
: REDUCE ( ^r ^r ^r ^r n -- )
   {: h:^ u:^ x:^ m:^ k:n :}
   h x k SECANT  h x k 1- SECANT  f- 6.0 f*
   h k 1- CELL@ m k 1- ROW@ f*  f-
   h u k PIVOT f/  m k ROW! ;

\ M_k from what REDUCE left and M_(k+1).
: RESOLVE ( ^r ^r n -- )
   {: u:^ m:^ k:n :}
   m k ROW@  u k CELL@ m k 1+ ROW@ f*  f-  m k ROW! ;

\ C'(t_k), from the cubic before t_k, or after it at the first point.
: KNOT-SLOPE ( ^r ^r ^r n -- r )
   {: h:^ x:^ m:^ k:n :}
   k 0= if h x 0 SECANT  h @ m 1 ROW@ f* 6.0 f/  f- exit then
   m k 1- ROW@  m k ROW@ 2.0 f*  f+  h k 1- CELL@ f* 6.0 f/
   h x k 1- SECANT f+ ;

\ Pole k + 1.
: KNOT-POLE ( ^r ^r ^r n -- r )
   {: h:^ x:^ m:^ k:n :}
   h k 1- CELL@  h k CELL@ {: a:r b:r :}
   b a f- 3.0 f/  h x m k KNOT-SLOPE f*
   a b f* m k ROW@ f* 6.0 f/  f-
   x k ROW@ f+ ;

\ One coordinate of the poles into q, all 0. M_k lies where pole k + 2 goes,
\ so pole k + 1, the last to read M_(k-1), replaces it.
: FIT ( ^r ^r ^r n ^r -- )
   {: h:^ u:^ x:^ c:n q:^ :}
   q 6 cells + {: m:^ :}
   c 1- 1 ?do h u x m i REDUCE loop
   c 2 - 0 ?do u m c 2 - i - RESOLVE loop
   c 0 ?do h x m i KNOT-POLE q i 1+ ROW! loop
   x @ q !  x c 1- ROW@ q c 1+ ROW! ;

: POINT-COUNT ( str -- n )
   STR:LEN {: len:n :}
   len 3 cells mod 0<>  len 6 cells <  or if E-POINTS throw then
   len 3 cells / ;

\ n more cells, all 0.
: MORE ( ^VEC:vector<u8> n -- ^r ) cells VEC:EXTEND-N SPAN:$ REALS ;

public

\ Appends to the first vector the flat knots, and to the second the poles,
\ x y z cells, of the natural cubic spline through the points, x y z cells:
\ degree 3, clamped, not periodic, non-rational, through every point in
\ order at its chord-length parameter scaled to [0, 1], twice continuously
\ differentiable, its second derivative 0 at both ends. c points give c + 6
\ knots, point k's parameter knot k + 3, and c + 2 poles, the first and last
\ the end points' own bits; 2 points give their straight line. Rejects fewer
\ than 2 points, not whole ones, a coordinate not finite, a point 2^512 or
\ more from the next, and two in a row that coincide, closer than 2^-52 of
\ the length through all (E-POINTS). Steps all under 2^-511, whose squares
\ underflow, lose accuracy, and under 2^-537 are rejected as coinciding. A
\ throw leaves both vectors' bytes as they were. The vectors are two, and the
\ points lie in neither one's block.
: THROUGH ( str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: pts:str kv:^ pv:^ :}
   pts POINT-COUNT  pts REALS  kv VEC:COUNT {: c:n p:^ old:n :}
   c 6 +  c 2 + 3 * {: nk:n np:n :}
   pv  pv VEC:COUNT np cells +  VEC:RESERVE-N
   kv  nk c 2 * +  MORE {: f:^ :}
   f 3 cells +  f nk cells + {: t:^ u:^ :}
   u c cells + {: h:^ :}
   p c t h PARAMETERS
   h c APART? 0= if kv old VEC:RESIZE-N E-POINTS throw then
   h u c RATIOS
   pv np MORE {: q:^ :}
   3 0 ?do h u p i cells + c q i cells + FIT loop
   kv old nk cells + VEC:RESIZE-N ;

private

\ In the split below f is the knots, p the degree, t the parameter, s its
\ span, r the knots equal to t, h the insertions and W the poles the
\ header names, in D-POLES, 4 cells each, x y z and the weight. A piece of
\ q poles takes q + p + 1 cells of knots, then 3 q cells of points, then
\ q weights when rational.

: SPLITTABLE ( ^knots ^net r -- )
   {: k:^ nt:^ t:r :}
   nt NET-COUNT @ k POLES <> if E-POLE-COUNT throw then
   k KNOTS-PERIODIC @ if E-SPLIT-PERIODIC throw then
   k RANGE {: lo:r hi:r :}
   t lo f>  t hi f<  and 0= if E-SPLIT-PARAMETER throw then ;

\ The knots from s down that equal t.
: MULTIPLICITY ( ^r n r -- n )
   {: f:^ s:n t:r :}
   s begin f over CELL@ t f= while 1- repeat  s swap - ;

\ The poles of the pieces left and right of t.
: PIECE-POLES ( ^knots n n -- n n )
   {: k:^ s:n r:n :}
   s r - 1+  k KNOTS-FLAT @ CELL-COUNT s - 1- ;

: PIECE-CELLS ( n n bool -- n )
   {: q:n p:n rat:bool :}
   q p + 1+  q 3 * +  rat if q + then ;

\ The points and the weights of the piece of q poles whose cells are at b.
: PIECE-POINTS ( ^r n n -- ^r ) + 1+ cells + ;
: PIECE-WEIGHTS ( ^r n n -- ^r )
   {: b:^ q:n p:n :}
   b q p PIECE-POINTS q 3 * cells + ;

: COPY-CELLS ( ^r ^r n -- )
   {: src:^ dst:^ q:n :}
   src BYTE-VIEW dst BYTE-VIEW q cells BYTE-COPY ;

: FILL-CELLS ( r ^r n -- )
   {: x:r dst:^ q:n :}
   q 0 ?do x dst i cells + ! loop ;

\ The knots of the left piece, a poles, at lb and of the right, m poles,
\ at rb.
: CUT-KNOTS ( ^r n n n n r ^r ^r -- )
   {: f:^ s:n a:n m:n p:n t:r lb:^ rb:^ :}
   f lb a COPY-CELLS  t lb a cells + p 1+ FILL-CELLS
   t rb p 1+ FILL-CELLS  f s 1+ cells +  rb p 1+ cells +  m COPY-CELLS ;

\ q poles of nt from pole from on into the piece's poles from pole to on,
\ points at pts and weights at wts, the weights only when rational.
: COPY-POLES ( ^net n n ^r ^r n -- )
   {: nt:^ from:n q:n pts:^ wts:^ to:n :}
   nt NET-POINTS @ from 3 * cells +  pts to 3 * cells +  q 3 * COPY-CELLS
   nt NET-RATIONAL @ 0= if exit then
   nt NET-WEIGHTS @ from cells +  wts to cells +  q COPY-CELLS ;

\ Pole idx of nt into the 4 cells at d: x y z and its weight, 1 when not
\ rational.
: TAKE-POLE ( ^net n ^r -- )
   {: nt:^ idx:n d:^ :}
   nt NET-POINTS @ idx 3 * cells +  d 3 COPY-CELLS
   nt idx WEIGHT@ d 3 cells + ! ;

\ The 4 cells at d as pole idx of the piece whose points are at pts and
\ weights at wts, the weight only when rat.
: PUT-POLE ( ^r ^r ^r n bool -- )
   {: d:^ pts:^ wts:^ idx:n rat:bool :}
   d  pts idx 3 * cells +  3 COPY-CELLS
   rat if d 3 CELL@ wts idx cells + ! then ;

\ Pole a, x y z w, moved toward pole b as the homogeneous poles w x, w y,
\ w z, w move by al, be = 1 - al: the weight by al, the point by
\ al w_b / w, w the new weight, so a non-rational point moves by al.
: MIX ( ^r ^r r r -- )
   {: a:^ b:^ al:r be:r :}
   a 3 CELL@ b 3 CELL@ {: wa:r wb:r :}
   wa wb al be TOWARD {: w:r :}
   al wb f* w f/  be wa f* w f/ {: ga:r gb:r :}
   3 0 ?do a i CELL@ b i CELL@ ga gb TOWARD a i cells + ! loop
   w a 3 cells + ! ;

\ Insertion j of t on the W in D-POLES.
: INSERT ( ^r n n n n r -- )
   {: f:^ p:n s:n r:n j:n t:r :}
   s p - j + {: l:n :}
   p j - r - 1+ 0 ?do
      f l i + CELL@  f s 1+ i + CELL@ {: lo:r hi:r :}
      hi lo f- {: g:r :}
      i 4 * D-POLES  i 1+ 4 * D-POLES  t lo f- g f/  hi t f- g f/  MIX
   loop ;

\ The h insertions, each new pole into the left piece's poles lp and lw,
\ or the right's rp and rw, or both for the one at t.
: INSERTIONS ( ^knots ^net r n n ^r ^r ^r ^r -- )
   {: k:^ nt:^ t:r s:n r:n lp:^ lw:^ rp:^ rw:^ :}
   k KNOTS-FLAT @ REALS  k KNOTS-DEGREE @ {: f:^ p:n :}
   p r - {: h:n :}  nt NET-RATIONAL @ {: rat:bool :}
   h 1+ 0 ?do nt s p - i + i 4 * D-POLES TAKE-POLE loop
   h 1+ 1 ?do
      f p s r i t INSERT
      0 D-POLES lp lw s p - i + rat PUT-POLE
      p i - r - 4 * D-POLES rp rw h i - rat PUT-POLE
   loop ;

\ Both pieces into their cells at lb and rb: the left's first a - h poles
\ and the right's last m - h are the curve's as they are, and the
\ insertions make the rest.
: CUT ( ^knots ^net r n n ^r ^r -- )
   {: k:^ nt:^ t:r s:n r:n lb:^ rb:^ :}
   k KNOTS-FLAT @ REALS  k KNOTS-DEGREE @ {: f:^ p:n :}
   k s r PIECE-POLES {: a:n m:n :}  p r - 0 max {: h:n :}
   f s a m p t lb rb CUT-KNOTS
   lb a p PIECE-POINTS  lb a p PIECE-WEIGHTS {: lp:^ lw:^ :}
   rb m p PIECE-POINTS  rb m p PIECE-WEIGHTS {: rp:^ rw:^ :}
   nt 0 a h - lp lw 0 COPY-POLES
   nt s p - h + m h - rp rw h COPY-POLES
   h 0 > if k nt t s r lp lw rp rw INSERTIONS then ;

\ The q cells from cell at of b.
: CELL-SLICE ( SPAN:span<u8> n n -- str )
   {: b at:n q:n :}
   b at cells SPAN:SKIP q cells SPAN:TAKE SPAN:$ ;

\ The piece of q poles of degree p at b into kp and np, through KNOTS!
\ and NET!.
: STORE ( SPAN:span<u8> n n bool ^knots ^net -- )
   {: b q:n p:n rat:bool kp:^ np:^ :}
   q p + 1+ {: nk:n :}
   b 0 nk CELL-SLICE p false kp KNOTS!
   b nk q 3 * CELL-SLICE
   b nk q 3 * + rat if q else 0 then CELL-SLICE  np NET! ;

public

\ Splits the curve with knots k and points and weights nt at t, strictly
\ inside k's range [k_p, k_n], into two that trace its points at the same
\ parameters: the left over [k_p, t] into lk and ln, the right over
\ [t, k_n] into rk and rn, as KNOTS! and NET! store them. t is inserted
\ until p knots equal it (Boehm), each new pole the weighted mean of two;
\ a knot already at t counts, so at p or more none is inserted. The left
\ takes the knots below t, then t p + 1 times; the right t p + 1 times,
\ then the knots above t. The left ends on the pole at t and the right
\ starts on it, one pole unless more than p knots meet at t.
\ Both pieces' knots, points and weights, none when not rational, are
\ appended to v, the left's first: the caller keeps those bytes alive and
\ unchanged while it uses the four records, and the curve's own storage
\ lies outside v's block, which the append may move. Rejects nt of
\ another count than k's poles (E-POLE-COUNT), a periodic k
\ (E-SPLIT-PERIODIC), and a t not finite or not strictly inside the range
\ (E-SPLIT-PARAMETER); a throw leaves v and the records as they were.
: SPLIT ( ^knots ^net r ^VEC:vector<u8> ^knots ^net ^knots ^net -- )
   {: k:^ nt:^ t:r v:^ lk:^ ln:^ rk:^ rn:^ :}
   k nt t SPLITTABLE
   k t SPAN drop {: s:n :}
   k KNOTS-FLAT @ REALS s t MULTIPLICITY {: r:n :}
   k s r PIECE-POLES  k KNOTS-DEGREE @  nt NET-RATIONAL @
   {: a:n m:n p:n rat:bool :}
   a p rat PIECE-CELLS {: lc:n :}
   v  lc m p rat PIECE-CELLS +  cells VEC:EXTEND-N {: out :}
   out SPAN:$ REALS {: lb:^ :}
   k nt t s r lb  lb lc cells +  CUT
   out a p rat lk ln STORE
   out lc cells SPAN:SKIP m p rat rk rn STORE ;

private

\ P, x y z: the point d2 and f measure from.
3 TASK:+USERS TARGET r
\ The nearest candidate so far, t and d2, and the last sample, t, f, d2.
2 TASK:+USERS BEST r
3 TASK:+USERS PREV r
\ The bracket: a, f(a), b, f(b), f(a) < 0 < f(b), as Illinois halves each f.
4 TASK:+USERS BRACKET r
\ The end the last step moved: 0 for a, 1 for b, -1 before any.
TASK:+USER MOVED n
\ Whether the last step left over half the bracket: the next then bisects.
TASK:+USER WIDE bool

4 constant SAMPLES-PER-DEGREE

: DOT ( r r r r r r -- r )
   {: a:r b:r c:r x:r y:r z:r :}
   a x f*  b y f* f+  c z f* f+ ;

\ x y z less P.
: GAP ( r r r -- r r r )
   {: x:r y:r z:r :}
   x 0 TARGET @ f-  y 1 TARGET @ f-  z 2 TARGET @ f- ;

\ f and d2 at t.
: PROBE ( ^knots ^net r -- r r )
   {: k:^ nt:^ t:r :}
   k nt t CURVE-AT {: dx:r dy:r dz:r :}
   GAP {: gx:r gy:r gz:r :}
   gx gy gz dx dy dz DOT  gx gy gz gx gy gz DOT ;

\ The point at t, d2 from P, as the answer when it is nearer than BEST's.
: OFFER ( r r -- )
   {: t:r d2:r :}
   d2 1 BEST @ f< if t 0 BEST !  d2 1 BEST ! then ;

: CANDIDATE ( ^knots ^net r -- )
   {: k:^ nt:^ t:r :}
   k nt t PROBE {: f:r d2:r :}
   t d2 OFFER ;

\ The secant point of the bracket, or its middle when the last step left it
\ wide or the secant point rounds onto an end.
: TRIAL ( -- r )
   0 BRACKET @ 1 BRACKET @ 2 BRACKET @ 3 BRACKET @
   {: a:r fa:r b:r fb:r :}
   b a f- {: w:r :}  w 0.5 f* a f+ {: mid:r :}
   WIDE @ if mid exit then
   a  fa w f*  fb fa f- f/  f- {: t:r :}
   t a f>  t b f<  and if t else mid then ;

\ End e of the bracket moved to t, f; the other end's f halved when e was
\ also the end moved last.
: SET-END ( n r r -- )
   {: e:n t:r f:r :}
   MOVED @ e = if 3 e 2 * - BRACKET dup @ 0.5 f* swap ! then
   t e 2 * BRACKET !  f e 2 * 1+ BRACKET !  e MOVED ! ;

: WIDTH ( -- r ) 2 BRACKET @ 0 BRACKET @ f- ;

: SHRINK ( r r -- )
   {: t:r f:r :}
   WIDTH {: was:r :}
   f 0.0 f< if 0 else 1 then t f SET-END
   WIDTH was 0.5 f* f> WIDE ! ;

\ One step of the search: false, the minimum at b, once f is 0 at the
\ step's probe or the bracket cannot narrow.
: ITERATE ( ^knots ^net -- bool )
   {: k:^ nt:^ :}
   TRIAL {: t:r :}
   t 0 BRACKET @ f>  t 2 BRACKET @ f<  and 0= if false exit then
   k nt t PROBE {: f:r d2:r :}
   f f0= if t 2 BRACKET ! false exit then
   t f SHRINK true ;

\ The search over a, fa < 0 and b, fb > 0, and its minimum offered.
: ROOT ( ^knots ^net r r r r -- )
   {: k:^ nt:^ a:r fa:r b:r fb:r :}
   a 0 BRACKET !  fa 1 BRACKET !  b 2 BRACKET !  fb 3 BRACKET !
   -1 MOVED !  false WIDE !
   begin k nt ITERATE 0= until
   k nt 2 BRACKET @ CANDIDATE ;

\ The probe at t: the search between it and the last sample when f goes
\ from below 0 to above 0 between them, and t offered when f is 0.
: SAMPLE ( ^knots ^net r -- )
   {: k:^ nt:^ t:r :}
   k nt t PROBE {: f:r d2:r :}
   0 PREV @ 1 PREV @ {: a:r fa:r :}
   fa 0.0 f<  f 0.0 f>  and if k nt a fa t f ROOT then
   f f0= if t d2 OFFER then
   t 0 PREV !  f 1 PREV !  d2 2 PREV ! ;

\ Sample j of m over [lo, hi], hi itself the last.
: SAMPLE-AT ( r r n n -- r )
   {: lo:r hi:r j:n m:n :}
   j m = if hi exit then
   hi lo f- j s>f f* m s>f f/ lo f+ ;

: SPAN-SCAN ( ^knots ^net r r -- )
   {: k:^ nt:^ lo:r hi:r :}
   k KNOTS-DEGREE @ SAMPLES-PER-DEGREE * {: m:n :}
   m 0 ?do k nt  lo hi i 1+ m SAMPLE-AT  SAMPLE loop ;

: SCAN ( ^knots ^net -- )
   {: k:^ nt:^ :}
   k KNOTS-FLAT @ REALS {: f:^ :}
   k POLES k KNOTS-DEGREE @ ?do
      f i CELL@ f i 1+ CELL@ {: lo:r hi:r :}
      lo hi f< if k nt lo hi SPAN-SCAN then
   loop ;

: TARGET! ( r r r -- )
   {: x:r y:r z:r :}
   x FMATH:FINITE? y FMATH:FINITE? and z FMATH:FINITE? and
   0= if E-NEAREST-POINT throw then
   x 0 TARGET !  y 1 TARGET !  z 2 TARGET ! ;

: INFINITY ( -- r ) $7FF0000000000000 IEEE754:BITS>F64 ;

\ The probe at the range's start, the first sample, offered when d2 does
\ not fall from it into the range.
: START ( ^knots ^net -- )
   {: k:^ nt:^ :}
   k RANGE drop {: lo:r :}
   lo 0 BEST !  INFINITY 1 BEST !
   k nt lo PROBE {: f:r d2:r :}
   f 0.0 f>= if lo d2 OFFER then
   lo 0 PREV !  f 1 PREV !  d2 2 PREV ! ;

\ The range's end, the last sample, offered when d2 does not fall from it
\ into the range.
: FINISH ( -- )
   1 PREV @ 0.0 f<= if 0 PREV @ 2 PREV @ OFFER then ;

public

\ The parameter t of the point of the curve with knots k and points and
\ weights nt nearest to P = x y z over k's range, and its distance
\ |C(t) - P|. Of the curve's local nearest points it answers the nearest
\ among each range end d2 does not fall into the range from, each probe
\ where f is 0, and each that is the only zero or jump of f between two
\ neighbouring probes, 4p a span: a zero found to the binary64 above it or
\ where f rounds to 0, a jump, at a knot where C' jumps, at that knot; the
\ lowest t among equals. When the nearest of all shares its probe step
\ with another zero or jump of f it can be missed, and the answer is then
\ a farther local one. d2 is compared in binary64, so distances under
\ about 2^-537 compare as 0 and of 2^512 or more as infinite. Rejects
\ nt of another count than k's poles (E-POLE-COUNT) and a coordinate of P
\ not finite (E-NEAREST-POINT).
: CURVE-NEAREST ( ^knots ^net r r r -- r r )
   {: k:^ nt:^ x:r y:r z:r :}
   nt NET-COUNT @ k POLES <> if E-POLE-COUNT throw then
   x y z TARGET!  k nt START  k nt SCAN  FINISH
   0 BEST @ {: t:r :}
   t  k nt t CURVE-AT 2drop drop GAP FMATH:HYPOT3 ;

private

\ The jet at a parameter: S - P, S_u, S_v, S_uu, S_uv and S_vv, x y z
\ each.
18 TASK:+USERS JET r
\ The descent's point and the nearest one found, u v d2 each.
3 TASK:+USERS SPOT r
3 TASK:+USERS FOUND r
\ The patch sampled, u from and to, v from and to.
4 TASK:+USERS PATCH r
\ The patch whose poles' box lies nearest P, su sv, -1 -1 before any,
\ and that box's d2.
2 TASK:+USERS CLOSEST n
TASK:+USER CLOSEST-D2 r
\ d2 at three rows of a patch's samples, each at one v, row i in i mod 3.
SAMPLES-PER-DEGREE MAX-DEGREE * 1+ constant ROW-CELLS
ROW-CELLS 3 * TASK:+USERS ROWS r

\ V-PASS keeping each row's second v derivative in W-POLES.
: V-PASS2 ( ^net ^knots n n n r -- )
   {: nt:^ kv:^ sv:n first:n m:n v:r :}
   kv POLES  kv KNOTS-DEGREE @  0 D-POLES {: nv:n p:n d:^ :}
   nt first nv m p 1+ ORIGIN!
   m 0 ?do
      nt first i nv * + p 1+ d GATHER
      d kv sv SPAN-KNOTS v p DE-BOOR2  d i KEEP
      4 0 ?do d 8 i + CELL@ j 4 * i + W-POLES ! loop
   loop ;

\ Cell c of pole q of the poles at a.
: AT ( ^r n n -- r ) swap 4 * + CELL@ ;

\ Coordinate c of S less ORIGIN and its derivatives, from A, A_u and A_uu
\ in R-POLES' poles 0 to 2, A_v and A_uv in V-POLES' 0 and 1 and A_vv in
\ W-POLES' 0, by the quotient rule for A/W.
: QUOTIENTS ( n -- r r r r r r )
   {: c:n :}
   0 R-POLES {: a:^ :}  0 V-POLES {: b:^ :}  0 W-POLES {: e:^ :}
   a 0 3 AT {: w:r :}  a 1 3 AT {: wu:r :}  a 2 3 AT {: wuu:r :}
   b 0 3 AT {: wv:r :}  b 1 3 AT {: wuv:r :}  e 0 3 AT {: wvv:r :}
   a 0 c AT w f/ {: s:r :}
   a 1 c AT wu s f* f- w f/ {: su:r :}
   b 0 c AT wv s f* f- w f/ {: sv:r :}
   s su sv
   a 2 c AT  2.0 wu f* su f* f-  wuu s f* f-  w f/
   b 1 c AT  wu sv f* f-  wv su f* f-  wuv s f* f-  w f/
   e 0 c AT  2.0 wv f* sv f* f-  wvv s f* f-  w f/ ;

\ The same for a surface that is not rational.
: PLAIN ( n -- r r r r r r )
   {: c:n :}
   0 R-POLES {: a:^ :}  0 V-POLES {: b:^ :}
   a 0 c AT  a 1 c AT  b 0 c AT  a 2 c AT  b 1 c AT
   0 W-POLES 0 c AT ;

: JET-COORD! ( n bool -- )
   {: c:n rat:bool :}
   rat if c QUOTIENTS else c PLAIN then
   {: s:r su:r sv:r suu:r suv:r svv:r :}
   s c ORIGIN @ f+ c TARGET @ f- c JET !
   su c 3 + JET !  sv c 6 + JET !  suu c 9 + JET !
   suv c 12 + JET !  svv c 15 + JET ! ;

\ The jet at u v, both in range or periodic.
: JET! ( ^knots ^knots ^net r r -- )
   {: ku:^ kv:^ nt:^ u:r v:r :}
   ku u SPAN {: su:n uu:r :}  kv v SPAN {: sv:n vv:r :}
   ku su FIRST-POLE kv POLES *  kv sv FIRST-POLE + {: first:n :}
   nt kv sv first ku KNOTS-DEGREE @ 1+ vv V-PASS2
   ku su SPAN-KNOTS  ku KNOTS-DEGREE @ {: kn:^ p:n :}
   0 R-POLES kn uu p DE-BOOR2  0 V-POLES kn uu p DE-BOOR
   0 W-POLES kn uu p DE-BOOR
   3 0 ?do i nt NET-RATIONAL @ JET-COORD! loop ;

\ The dot product of the jet's vectors from cells a and b.
: JDOT ( n n -- r )
   {: a:n b:n :}
   a JET @ b JET @ f*  a 1+ JET @ b 1+ JET @ f* f+
   a 2 + JET @ b 2 + JET @ f* f+ ;

: JET-D2 ( -- r ) 0 0 JDOT ;

: SPOT! ( r r r -- )
   {: u:r v:r d2:r :}
   u 0 SPOT !  v 1 SPOT !  d2 2 SPOT ! ;

\ Whether parameter t of k may move along the half gradient g: always on
\ a periodic spline, else unless at an end with g pointing out.
: FREE? ( ^knots r r -- bool )
   {: k:^ t:r g:r :}
   k KNOTS-PERIODIC @ if true exit then
   k RANGE {: lo:r hi:r :}
   t lo f<= g 0.0 f> and if false exit then
   t hi f>= g 0.0 f< and 0= ;

\ The step -M^-1 g over the free parameters, M = [a b; b c], g = gu gv,
\ 0 for a held one, and whether M is positive definite over them.
: SOLVE ( r r r r r bool bool -- r r bool )
   {: a:r b:r c:r gu:r gv:r fu:bool fv:bool :}
   fu 0= if 0.0  gv c f/ fnegate  c 0.0 f> exit then
   fv 0= if gu a f/ fnegate  0.0  a 0.0 f> exit then
   a c f* b b f* f- {: det:r :}
   c gu f* b gv f* f- det f/ fnegate
   a gv f* b gu f* f- det f/ fnegate
   a 0.0 f>  det 0.0 f> and ;

\ The step -g_i/M_ii over each free parameter with M_ii above 0, else 0.
: DIAGONAL ( r r r r bool bool -- r r )
   {: a:r c:r gu:r gv:r fu:bool fv:bool :}
   fu a 0.0 f> and if gu a f/ fnegate else 0.0 then
   fv c 0.0 f> and if gv c f/ fnegate else 0.0 then ;

\ The factor, at most 1, that brings |d| within k's range's width.
: WITHIN-RANGE ( ^knots r -- r )
   {: k:^ d:r :}
   k RANGE swap f- {: w:r :}
   d fabs w f> if w d fabs f/ else 1.0 then ;

\ du dv scaled within the ranges' widths, 0 0 when one is not finite.
: LIMITED ( ^knots ^knots r r -- r r )
   {: ku:^ kv:^ du:r dv:r :}
   du FMATH:FINITE? dv FMATH:FINITE? and 0= if 0.0 0.0 exit then
   ku du WITHIN-RANGE  kv dv WITHIN-RANGE  FMATH:FMIN {: s:r :}
   du s f*  dv s f* ;

\ From the jet, over the free parameters: Newton's step, Gauss-Newton's
\ where the Hessian is not positive definite, 0 0 where neither is; then
\ the step along the diagonal of Gauss-Newton's matrix.
: STEPS ( ^knots ^knots bool bool -- r r r r )
   {: ku:^ kv:^ fu:bool fv:bool :}
   0 3 JDOT {: gu:r :}  0 6 JDOT {: gv:r :}
   3 3 JDOT {: a:r :}  3 6 JDOT {: b:r :}  6 6 JDOT {: c:r :}
   a 0 9 JDOT f+  b 0 12 JDOT f+  c 0 15 JDOT f+
   gu gv fu fv SOLVE {: nu:r nv:r hess:bool :}
   a b c gu gv fu fv SOLVE {: mu:r mv:r gauss:bool :}
   hess if nu nv else gauss if mu mv else 0.0 0.0 then then
   {: du:r dv:r :}
   ku kv du dv LIMITED
   ku kv a c gu gv fu fv DIAGONAL LIMITED ;

\ t moved by d, held in k's range unless k is periodic.
: SHIFT ( ^knots r r -- r )
   {: k:^ t:r d:r :}
   t d f+ {: x:r :}
   k KNOTS-PERIODIC @ if x exit then
   k RANGE {: lo:r hi:r :}
   x lo f< if lo exit then
   x hi f> if hi else x then ;

\ SPOT moved by 1, 1/2, 1/4 ... of du dv until d2 there does not exceed
\ SPOT's, the jet then at it; false once a step rounds onto SPOT.
: DESCENT? ( ^knots ^knots ^net r r -- bool )
   {: ku:^ kv:^ nt:^ du:r dv:r :}
   1.0 begin
      {: al:r :}
      ku 0 SPOT @ du al f* SHIFT {: u:r :}
      kv 1 SPOT @ dv al f* SHIFT {: v:r :}
      u 0 SPOT @ f=  v 1 SPOT @ f=  and if false exit then
      ku kv nt u v JET!  JET-D2 {: d2:r :}
      d2 2 SPOT @ f<= if u v d2 SPOT! true exit then
      al 0.5 f*
   again ;

\ One step of the descent from SPOT, the jet at it: true when d2 fell.
: ADVANCE? ( ^knots ^knots ^net -- bool )
   {: ku:^ kv:^ nt:^ :}
   ku 0 SPOT @ 0 3 JDOT FREE? {: fu:bool :}
   kv 1 SPOT @ 0 6 JDOT FREE? {: fv:bool :}
   fu fv or 0= if false exit then
   2 SPOT @ {: was:r :}
   ku kv fu fv STEPS {: nu:r nv:r eu:r ev:r :}
   ku kv nt nu nv DESCENT? if 2 SPOT @ was f< exit then
   ku kv nt eu ev DESCENT? if 2 SPOT @ was f< exit then
   false ;

\ SPOT, moved into one period on a periodic spline, as the answer when
\ it is nearer than FOUND, or as near with u, then v, lower.
: OFFER-SPOT ( ^knots ^knots -- )
   {: ku:^ kv:^ :}
   ku 0 SPOT @ IN-PERIOD {: u:r :}  kv 1 SPOT @ IN-PERIOD {: v:r :}
   2 SPOT @ {: d2:r :}
   0 FOUND @ {: bu:r :}  1 FOUND @ {: bv:r :}  2 FOUND @ {: bd:r :}
   u bu f<  u bu f=  v bv f< and  or {: lower:bool :}
   d2 bd f<  d2 bd f=  lower and  or 0= if exit then
   u 0 FOUND !  v 1 FOUND !  d2 2 FOUND ! ;

: SAMPLES ( ^knots -- n ) KNOTS-DEGREE @ SAMPLES-PER-DEGREE * ;

\ Sample j of the patch's u and of its v.
: U-AT ( ^knots n -- r )
   {: k:^ j:n :}
   0 PATCH @ 1 PATCH @ j k SAMPLES SAMPLE-AT ;
: V-AT ( ^knots n -- r )
   {: k:^ j:n :}
   2 PATCH @ 3 PATCH @ j k SAMPLES SAMPLE-AT ;

\ The descent from u sample a and v sample b of the patch, its end
\ offered.
: SEED ( ^knots ^knots ^net n n -- )
   {: ku:^ kv:^ nt:^ a:n b:n :}
   ku a U-AT {: u:r :}  kv b V-AT {: v:r :}
   ku kv nt u v JET!  u v JET-D2 SPOT!
   begin ku kv nt ADVANCE? 0= until
   ku kv OFFER-SPOT ;

: ROW-AT ( n n -- ^r ) swap 3 mod ROW-CELLS * + ROWS ;

\ d2 at each of patch su sv's u samples by its v sample row into ROWS,
\ as SURFACE-AT finds it but over the patch's spans at their ends too:
\ the v pass once, then the u pass on a copy of its points for each.
: FILL-ROW ( ^knots ^knots ^net n n n -- )
   {: ku:^ kv:^ nt:^ su:n sv:n row:n :}
   ku su FIRST-POLE kv POLES *  kv sv FIRST-POLE + {: first:n :}
   ku KNOTS-DEGREE @ {: p:n :}  ku su SPAN-KNOTS {: kn:^ :}
   nt kv sv first p 1+  kv row V-AT  V-PASS
   nt NET-RATIONAL @ {: rat:bool :}  0 D-POLES {: d:^ :}
   ku SAMPLES 1+ 0 ?do
      0 R-POLES d p 1+ 4 * COPY-CELLS
      d kn ku i U-AT p DE-BOOR
      d rat POINT GAP {: gx:r gy:r gz:r :}
      gx gy gz gx gy gz DOT  row i ROW-AT !
   loop ;

\ Whether sample col of row row is no farther than its neighbours in
\ the patch of mu rows and mv samples a row.
: LOW? ( n n n n -- bool )
   {: row:n col:n mu:n mv:n :}
   row col ROW-AT @ {: d:r :}
   true
   row 1+ mu min 1+  row 1- 0 max ?do
      col 1+ mv min 1+  col 1- 0 max ?do
         j i ROW-AT @ d f< 0= and
      loop
   loop ;

\ A descent from each sample of row row no farther than its neighbours.
: SEEDS ( ^knots ^knots ^net n -- )
   {: ku:^ kv:^ nt:^ row:n :}
   kv SAMPLES {: rows:n :}  ku SAMPLES {: m:n :}
   m 1+ 0 ?do
      row i rows m LOW? if ku kv nt i row SEED then
   loop ;

\ PATCH as span su of ku by span sv of kv.
: PATCH! ( ^knots ^knots n n -- )
   {: ku:^ kv:^ su:n sv:n :}
   ku KNOTS-FLAT @ REALS {: fu:^ :}  kv KNOTS-FLAT @ REALS {: fv:^ :}
   fu su CELL@ 0 PATCH !  fu su 1+ CELL@ 1 PATCH !
   fv sv CELL@ 2 PATCH !  fv sv 1+ CELL@ 3 PATCH ! ;

\ Patch su sv's samples a row of u samples at each v sample, each row's
\ seeds once the next is in.
: SWEEP ( ^knots ^knots ^net n n -- )
   {: ku:^ kv:^ nt:^ su:n sv:n :}
   ku kv su sv PATCH!
   kv SAMPLES 1+ 0 ?do
      ku kv nt su sv i FILL-ROW
      i 0<> if ku kv nt i 1- SEEDS then
   loop
   ku kv nt kv SAMPLES SEEDS ;

\ The least and greatest coordinate c of the poles of patch su sv.
: POLE-RANGE ( ^knots ^knots ^net n n n -- r r )
   {: ku:^ kv:^ nt:^ su:n sv:n c:n :}
   kv POLES {: nv:n :}
   ku su FIRST-POLE nv *  kv sv FIRST-POLE + {: first:n :}
   nt first c COORD dup
   ku KNOTS-DEGREE @ 1+ 0 ?do
      kv KNOTS-DEGREE @ 1+ 0 ?do
         nt first j nv * + i + c COORD
         {: lo:r hi:r x:r :}
         lo x FMATH:FMIN  hi x FMATH:FMAX
      loop
   loop ;

\ d2 from P to the box around the poles of patch su sv, lowered by 2^-49
\ of itself, past its rounding: no point of the patch is nearer.
: REACH ( ^knots ^knots ^net n n -- r )
   {: ku:^ kv:^ nt:^ su:n sv:n :}
   0.0
   3 0 ?do
      ku kv nt su sv i POLE-RANGE {: lo:r hi:r :}
      i TARGET @ {: x:r :}
      x lo f< if lo x f- else x hi f> if x hi f- else 0.0 then then
      dup f* f+
   loop
   $3FEFFFFFFFFFFFF0 IEEE754:BITS>F64 f* ;

\ Runs q on each patch su sv of a nonempty span of ku and one of kv.
: EACH-PATCH ( ^knots ^knots [ n n -- ] -- )
   {: ku:^ kv:^ q :}
   ku KNOTS-FLAT @ REALS {: fu:^ :}  kv KNOTS-FLAT @ REALS {: fv:^ :}
   ku POLES ku KNOTS-DEGREE @ ?do
      fu i CELL@ fu i 1+ CELL@ f< if
         kv POLES kv KNOTS-DEGREE @ ?do
            fv i CELL@ fv i 1+ CELL@ f< if j i q execute then
         loop
      then
   loop ;

\ Patch su sv as CLOSEST when its box lies nearer P than CLOSEST's.
: CLOSER ( n n ^knots ^knots ^net -- )
   {: su:n sv:n ku:^ kv:^ nt:^ :}
   ku kv nt su sv REACH {: d2:r :}
   d2 CLOSEST-D2 @ f< 0= if exit then
   su 0 CLOSEST !  sv 1 CLOSEST !  d2 CLOSEST-D2 ! ;

\ Patch su sv swept unless it is CLOSEST or its box lies farther from P
\ than FOUND.
: SWEEP-NEAR ( n n ^knots ^knots ^net -- )
   {: su:n sv:n ku:^ kv:^ nt:^ :}
   su 0 CLOSEST @ =  sv 1 CLOSEST @ =  and if exit then
   ku kv nt su sv REACH 2 FOUND @ f> if exit then
   ku kv nt su sv SWEEP ;

public

\ The parameters u v of the point of the surface with knots ku and kv and
\ points and weights nt nearest to P = x y z over the knots' ranges, each
\ within one period on a periodic spline. Of the surface's local nearest
\ points it answers the nearest among those its descents end at, the
\ lowest u, then v, among equals: each patch, a nonempty span of ku by
\ one of kv, is sampled at 4p_u + 1 by 4p_v + 1 parameters, its ends
\ included, and each sample no farther from P than its neighbours there
\ starts one, unless the box around the patch's poles lies farther from
\ P than the nearest point found. A descent ends where its steps no
\ longer lower d2 in binary64, on an edge or at a corner where d2 falls
\ only outward. When the nearest of all shares a sample's cell with another
\ local nearest point, it can be missed and a farther one answered. d2 is
\ compared in binary64, as CURVE-NEAREST compares it. Rejects nt of
\ another count than ku's poles times kv's (E-POLE-COUNT) and a
\ coordinate of P not finite (E-NEAREST-POINT).
: SURFACE-NEAREST ( ^knots ^knots ^net r r r -- r r )
   {: ku:^ kv:^ nt:^ x:r y:r z:r :}
   nt NET-COUNT @ ku POLES kv POLES * <> if E-POLE-COUNT throw then
   x y z TARGET!
   ku RANGE drop  kv RANGE drop  INFINITY {: u:r v:r d2:r :}
   u v d2 SPOT!  u 0 FOUND !  v 1 FOUND !  d2 2 FOUND !
   -1 0 CLOSEST !  -1 1 CLOSEST !  d2 CLOSEST-D2 !
   ku kv [: ku kv nt CLOSER ;] EACH-PATCH
   0 CLOSEST @ {: cu:n :}  1 CLOSEST @ {: cv:n :}
   cu 0< 0= if ku kv nt cu cv SWEEP then
   ku kv [: ku kv nt SWEEP-NEAR ;] EACH-PATCH
   0 FOUND @ 1 FOUND @ ;


private

\ The working storage of TURNS-WITHIN?, one block MEM:WITH-BYTES lends,
\ cut by CARVE into balls, two cells each: a binary64 value and a bound
\ on its distance from the exact one. A polynomial is held as the balls
\ of its scaled Bernstein coefficients, C(n, i) times the usual ones; a
\ slot as the poles of P, P' and P'', p + 1, p and p - 1 of three balls,
\ w x, w y and w, in its first, second and third set.
STRUCTURE turning DERIVE addr
   FIELD degree n
   FIELD left bool
   FIELD gain r          \ r'^2 or 1, on D^2 W^6, and its bound
   FIELD gain-bound r
   FIELD damp r          \ 1 or 1/r'^2, on G^3, and its bound
   FIELD damp-bound r
   FIELD hodo ^r         \ P, P' and P'' by coordinate, p + 1 each
   FIELD hx ^r
   FIELD hy ^r
   FIELD g ^r
   FIELD g2 ^r
   FIELD g3 ^r
   FIELD minor ^r
   FIELD d ^r
   FIELD d2 ^r
   FIELD w2 ^r
   FIELD w4 ^r
   FIELD w6 ^r
   FIELD p1 ^r
   FIELD row ^r          \ de Casteljau's and de Boor's working poles
   FIELD boor ^r         \ the span's de Boor poles
   FIELD slots ^r        \ two slots for each depth
;STRUCTURE

64 constant DEEPEST
DEEPEST 2 * 2 + constant SLOT-COUNT

: BITS ( n -- r ) IEEE754:BITS>F64 ;
: UNIT2 ( -- r ) $3CB0000000000000 BITS ;   \ 2^-52, twice u
: SLACK ( -- r ) $3D50000000000000 BITS ;   \ 2^-42

\ A bound r grown by 2^-50 of itself, past the rounding of the few
\ operations that formed it, and by 2^-1060, past any underflow.
: WIDEN ( r -- r ) $3FF0000000000004 BITS f*  $4000 BITS f+ ;

\ The ball times the integer n, exact as binary64.
: TIMES ( r r n -- r r ) s>f 0.0 FMATH:MUL-BOUND ;

: BALL@ ( ^r n -- r r )
   {: a:^ j:n :}
   a j 2 * CELL@  a j 2 * 1+ CELL@ ;

: BALL! ( r r ^r n -- )
   {: v:r rad:r a:^ j:n :}
   v a j 2 * cells + !  rad a j 2 * 1+ cells + ! ;

\ Ball c of pole j of the pole set at a.
: POLE@ ( ^r n n -- r r )
   {: a:^ j:n c:n :}
   a j 3 * c + BALL@ ;

: POLE! ( r r ^r n n -- )
   {: v:r rad:r a:^ j:n c:n :}
   v rad a j 3 * c + BALL! ;

: COPY-POLE ( ^r n ^r n -- )
   {: a:^ m:n b:^ n:n :}
   3 0 ?do a m i POLE@ b n i POLE! loop ;

\ The n + 1 balls at a set to 0.
: ZERO-BALLS ( ^r n -- )
   {: a:^ n:n :}
   n 1+ 0 ?do 0.0 0.0 a i BALL! loop ;

: ACCRUE ( r r ^r n bool -- )
   {: v:r rad:r c:^ k:n sub:bool :}
   c k BALL@  v rad
   sub if FMATH:SUB-BOUND else FMATH:ADD-BOUND then  c k BALL! ;

\ c gains a times b, or loses it when sub: degrees m and n into m + n.
: CONVOLVE ( ^r n ^r n ^r bool -- )
   {: a:^ m:n b:^ n:n c:^ sub:bool :}
   m 1+ 0 ?do n 1+ 0 ?do
      a j BALL@ b i BALL@ FMATH:MUL-BOUND  c i j + sub ACCRUE
   loop loop ;

\ c as a times b, degrees m and n.
: PRODUCT ( ^r n ^r n ^r -- )
   {: a:^ m:n b:^ n:n c:^ :}
   c m n + ZERO-BALLS  a m b n c false CONVOLVE ;

: CHOOSE ( n n -- n )
   {: n:n k:n :}
   1  k 0 ?do n i - * i 1+ / loop ;

\ The scaled coefficients of derivative o of coordinate c of P, degree
\ p - o, at stride p + 1.
: COEFFS ( ^turning n n -- ^r )
   {: t:^ c:n o:n :}
   t TURNING-DEGREE @ 1+ {: m:n :}
   t TURNING-HODO @  o 3 * c + m * 2 * cells + ;

\ Set o of the slot at a: the poles of P, P' or P''.
: ORDER ( ^turning ^r n -- ^r )
   {: t:^ a:^ o:n :}
   t TURNING-DEGREE @ 1+ {: m:n :}
   a  o m *  o o 1- * 2 /  -  6 * cells + ;

\ Coordinate c of P, P' and P'', the poles of order o of the slot at a
\ times C(p - o, i).
: HODOGRAPH ( ^turning ^r n -- )
   {: t:^ a:^ c:n :}
   t TURNING-DEGREE @ {: p:n :}
   3 0 ?do
      t a i ORDER {: q:^ :}  t c i COEFFS {: f:^ :}
      p i - 1+ 0 ?do q i c POLE@ p j - i CHOOSE TIMES f i BALL! loop
   loop ;

\ Coordinate c of H = A' W - A W', degree 2p - 1, into h.
: SPEED-PART ( ^turning n ^r -- )
   {: t:^ c:n h:^ :}
   t TURNING-DEGREE @ {: p:n :}
   h p 2 * 1- ZERO-BALLS
   t c 1 COEFFS p 1-  t 2 0 COEFFS p  h false CONVOLVE
   t c 0 COEFFS p  t 2 1 COEFFS p 1-  h true CONVOLVE ;

\ G = |H|^2, degree 4p - 2, and G^3, degree 12p - 6.
: SPEED ( ^turning -- )
   {: t:^ :}
   t TURNING-DEGREE @ {: p:n :}
   t TURNING-HX @  t TURNING-HY @  t TURNING-G @ {: hx:^ hy:^ g:^ :}
   p 2 * 1- {: n:n :}
   t 0 hx SPEED-PART  t 1 hy SPEED-PART
   hx n hx n g PRODUCT  hy n hy n g false CONVOLVE
   g n 2 * g n 2 * t TURNING-G2 @ PRODUCT
   t TURNING-G2 @ n 4 * g n 2 * t TURNING-G3 @ PRODUCT ;

\ The minor X_o Y_q - Y_o X_q into MINOR, degree 2p - o - q.
: MINOR! ( ^turning n n -- )
   {: t:^ o:n q:n :}
   t TURNING-DEGREE @ {: p:n :}
   t TURNING-MINOR @ {: m:^ :}
   t 0 o COEFFS p o -  t 1 q COEFFS p q -  m PRODUCT
   t 1 o COEFFS p o -  t 0 q COEFFS p q -  m true CONVOLVE ;

\ D gains, or loses when sub, W_o times the minor of orders q and s.
: COFACTOR ( ^turning n n n bool -- )
   {: t:^ o:n q:n s:n sub:bool :}
   t TURNING-DEGREE @ {: p:n :}
   t q s MINOR!
   t 2 o COEFFS p o -  t TURNING-MINOR @ p 2 * q - s -
   t TURNING-D @ sub CONVOLVE ;

\ D = det(P, P', P''), degree 3p - 3, by its third column: W times
\ X'Y'' - Y'X'', less W' times XY'' - YX'', plus W'' times XY' - YX'.
: BEND ( ^turning -- )
   {: t:^ :}
   t TURNING-DEGREE @ {: p:n :}
   t TURNING-D @ p 3 * 3 - ZERO-BALLS
   p 2 < if exit then
   t 0 1 2 false COFACTOR  t 1 0 2 true COFACTOR
   t 2 0 1 false COFACTOR ;

\ D^2 W^6, degree 12p - 6, into P1.
: TIGHTNESS ( ^turning -- )
   {: t:^ :}
   t TURNING-DEGREE @ {: p:n :}
   t TURNING-D @  t TURNING-D2 @ {: d:^ d2:^ :}
   t TURNING-W2 @  t TURNING-W4 @  t TURNING-W6 @ {: w2:^ w4:^ w6:^ :}
   p 3 * 3 - {: n:n :}
   d n d n d2 PRODUCT
   t 2 0 COEFFS p over p w2 PRODUCT
   w2 p 2 * over p 2 * w4 PRODUCT
   w4 p 4 * w2 p 2 * w6 PRODUCT
   d2 n 2 * w6 p 6 * t TURNING-P1 @ PRODUCT ;

\ The n + 1 balls at a times the ball k, unless it is exactly 1.
: SCALE-BALLS ( ^r n r r -- )
   {: a:^ n:n k:r kr:r :}
   k 1.0 f=  kr f0=  and if exit then
   n 1+ 0 ?do a i BALL@ k kr FMATH:MUL-BOUND a i BALL! loop ;

\ s D in D, s = -1 to the right.
: SIDED ( ^turning -- )
   {: t:^ :}
   t TURNING-LEFT @ if exit then
   t TURNING-D @ {: d:^ :}
   t TURNING-DEGREE @ 3 * 2 - 0 ?do
      d i 2 * CELL@ fnegate  d i 2 * cells + !
   loop ;

\ s D in D, and Q's two terms in P1 and G3, for the piece in the slot at
\ d: r'^2 D^2 W^6 and G^3, or D^2 W^6 and G^3/r'^2 when r' > 1.
: POLYNOMIALS ( ^turning ^r -- )
   {: t:^ d:^ :}
   3 0 ?do t d i HODOGRAPH loop
   t SPEED  t BEND  t TIGHTNESS  t SIDED
   t TURNING-DEGREE @ 12 * 6 - {: n:n :}
   t TURNING-P1 @ n t TURNING-GAIN @ t TURNING-GAIN-BOUND @
   SCALE-BALLS
   t TURNING-G3 @ n t TURNING-DAMP @ t TURNING-DAMP-BOUND @
   SCALE-BALLS ;

\ Whether each of the n + 1 balls at a lies below 0 with its bound.
: BELOW? ( ^r n -- bool )
   {: a:^ n:n :}
   n 1+ 0 ?do
      a i BALL@ f+ 0.0 f< 0= if unloop false exit then
   loop true ;

\ Whether each coefficient of Q = P1 - G3 lies below 0 with its bound.
: SHORT? ( ^turning -- bool )
   {: t:^ :}
   t TURNING-DEGREE @ 12 * 6 - 1+ 0 ?do
      t TURNING-P1 @ i BALL@  t TURNING-G3 @ i BALL@  FMATH:SUB-BOUND
      f+ 0.0 f< 0= if unloop false exit then
   loop true ;

\ Whether s D >= 0 and Q >= 0 hold at the piece's start, or at its end
\ when last, within three times their bounds and, for Q, 2^-42 of
\ |P1| + |G3|.
: REACHES? ( ^turning bool -- bool )
   {: t:^ last:bool :}
   t TURNING-DEGREE @ {: p:n :}
   last if p 3 * 3 - else 0 then {: e:n :}
   last if p 12 * 6 - else 0 then {: f:n :}
   t TURNING-D @ e BALL@ {: s:r sr:r :}
   s sr 3.0 f* f+ 0.0 f< if false exit then
   t TURNING-P1 @ f BALL@ {: a:r ar:r :}
   t TURNING-G3 @ f BALL@ {: b:r br:r :}
   a ar b br FMATH:SUB-BOUND {: q:r qr:r :}
   a fabs b fabs f+ SLACK f*  qr 3.0 f* f+  q f+  0.0 f>= ;

\ Slot n, 3p poles.
: SLOT ( ^turning n -- ^r )
   {: t:^ n:n :}
   t TURNING-SLOTS @  t TURNING-DEGREE @ 18 * n * cells + ;

: MIDPOINT ( r r r r -- r r ) FMATH:ADD-BOUND 0.5 0.0 FMATH:MUL-BOUND ;

: MID-POLE ( ^r n -- )
   {: row:^ j:n :}
   3 0 ?do row j i POLE@ row j 1+ i POLE@ MIDPOINT row j i POLE! loop ;

\ The q + 1 poles at src halved at 1/2 by de Casteljau's steps into lt
\ and rt.
: HALVE-SET ( ^turning ^r ^r ^r n -- )
   {: t:^ src:^ lt:^ rt:^ q:n :}
   t TURNING-ROW @ {: row:^ :}
   src row q 1+ 6 * COPY-CELLS
   row 0 lt 0 COPY-POLE  row q rt q COPY-POLE
   q 1+ 1 ?do
      q i - 1+ 0 ?do row i MID-POLE loop
      row 0 lt i COPY-POLE  row q i - rt q i - COPY-POLE
   loop ;

\ The slot at src halved into the slots lt and rt, each of P, P' and P''
\ as a curve of its own: the hodographs' poles keep their own scale, where
\ differences of halved points would lose theirs as pieces shrink.
: HALVE ( ^turning ^r ^r ^r -- )
   {: t:^ src:^ lt:^ rt:^ :}
   t TURNING-DEGREE @ {: p:n :}
   3 0 ?do
      i p <= if
         t  t src i ORDER  t lt i ORDER  t rt i ORDER  p i - HALVE-SET
      then
   loop ;

\ Whether the piece in slot at, at depth d, turns so: ruled out, found at
\ an end, or halved into the two slots of depth d + 1 and each decided.
: PIECE-TURNS? ( ^turning n n -- bool )
   {: t:^ d:n at:n :}
   t at SLOT {: poles:^ :}
   t poles POLYNOMIALS
   t TURNING-D @ t TURNING-DEGREE @ 3 * 3 - BELOW? if false exit then
   t SHORT? if false exit then
   t false REACHES? if true exit then
   t true REACHES? if true exit then
   d DEEPEST = if true exit then
   d 1+ 2 * {: l:n :}
   t poles  t l SLOT  t l 1+ SLOT  HALVE
   t d 1+ l RECURSE if true exit then
   t d 1+ l 1+ RECURSE ;

\ Ball c of pole j of row moved toward pole j + 1's by al and be = 1 - al,
\ each within 3u of its exact ratio: the step adds under 8u of
\ |x| + |y| to the larger bound, none where al or be is 0.
: BLEND ( ^r n n r r -- )
   {: row:^ j:n c:n al:r be:r :}
   row j c POLE@ {: x:r rx:r :}  row j 1+ c POLE@ {: y:r ry:r :}
   x y al be TOWARD {: v:r :}
   al f0= if rx else be f0= if ry else
      rx ry FMATH:FMAX  x fabs y fabs f+ UNIT2 4.0 f* f*  f+ WIDEN
   then then {: rad:r :}
   v rad row j c POLE! ;

\ One level of de Boor's algorithm at x on the balls in ROW, l from 1.
: LEVEL ( ^turning ^r n r -- )
   {: t:^ kn:^ l:n x:r :}
   t TURNING-DEGREE @  t TURNING-ROW @ {: p:n row:^ :}
   p l - 1+ 0 ?do
      kn i l + 1- CELL@ {: a:r :}  kn i p + CELL@ {: b:r :}
      b a f- {: g:r :}
      x a f- g f/  b x f- g f/ {: al:r be:r :}
      3 0 ?do row j i al be BLEND loop
   loop ;

\ Bezier pole j of the span from lo to hi, the blossom at hi j times and
\ at lo p - j times: de Boor's levels on BOOR's balls, into slot 0.
: BEZIER-POLE ( ^turning ^r n r r -- )
   {: t:^ kn:^ j:n lo:r hi:r :}
   t TURNING-DEGREE @ {: p:n :}
   t TURNING-BOOR @ t TURNING-ROW @ p 1+ 6 * COPY-CELLS
   p 0 ?do t kn i 1+  i j < if hi else lo then  LEVEL loop
   t TURNING-ROW @ 0  t 0 SLOT j  COPY-POLE ;

: SPAN-BEZIER ( ^turning ^knots n -- )
   {: t:^ k:^ s:n :}
   k s SPAN-KNOTS  k KNOTS-FLAT @ REALS {: kn:^ f:^ :}
   f s CELL@  f s 1+ CELL@ {: lo:r hi:r :}
   t TURNING-DEGREE @ 1+ 0 ?do t kn i lo hi BEZIER-POLE loop ;

: STEP@ ( ^r n n -- r r )
   {: d:^ j:n c:n :}
   d j 1+ c POLE@  d j c POLE@  FMATH:SUB-BOUND ;

: STEP2@ ( ^r n n -- r r )
   {: d:^ j:n c:n :}
   d j 1+ c STEP@  d j c STEP@  FMATH:SUB-BOUND ;

\ The poles of P' and P'' in slot 0 from P's, Q_i: p (Q_(i+1) - Q_i) and
\ p (p - 1) (Q_(i+2) - 2 Q_(i+1) + Q_i).
: DERIVE-POLES ( ^turning -- )
   {: t:^ :}
   t TURNING-DEGREE @  t 0 SLOT {: p:n a:^ :}
   t a 0 ORDER  t a 1 ORDER  t a 2 ORDER {: q0:^ q1:^ q2:^ :}
   3 0 ?do
      p 0 ?do q0 i j STEP@ p TIMES q1 i j POLE! loop
      p 1- 0 ?do q0 i j STEP2@ p p 1- * TIMES q2 i j POLE! loop
   loop ;

\ 2^-(e+1) for m's binary exponent e, so that m times it lies in
\ [1/2, 1); 1 for m 0 or subnormal.
: SCALE-OF ( r -- r )
   IEEE754:F64>BITS 52 rshift $7FF and {: field:n :}
   field 0= if 1.0 exit then
   1.0 1022 field - FMATH:LDEXP ;

\ Whether x and y are finite at each of the m poles from idx on.
: FINITE-SPAN? ( ^net n n -- bool )
   {: nt:^ idx:n m:n :}
   m 0 ?do 2 0 ?do
      nt j idx + i OFFSET FMATH:FINITE? 0= if
         unloop unloop false exit
      then
   loop loop true ;

\ The largest |x - o| and |y - o| over the m poles from idx on.
: EXTENT ( ^net n n -- r )
   {: nt:^ idx:n m:n :}
   0.0 m 0 ?do 2 0 ?do
      nt j idx + i OFFSET fabs FMATH:FMAX
   loop loop ;

: HEAVIEST ( ^net n n -- r )
   {: nt:^ idx:n m:n :}
   0.0 m 0 ?do nt i idx + WEIGHT@ FMATH:FMAX loop ;

\ Pole idx of nt as pole j of BOOR: mu (x - o) c w, mu (y - o) c w and
\ c w, the scalings exact but for underflow, which the bounds' 2^-1060
\ covers.
: LOAD-BALLS ( ^turning ^net n r r n -- )
   {: t:^ nt:^ idx:n mu:r c:r j:n :}
   nt idx WEIGHT@ c f* {: w:r :}
   2 0 ?do
      nt idx i OFFSET mu f* 0.0 w 0.0 FMATH:MUL-BOUND
      t TURNING-BOOR @ j i POLE!
   loop
   w 0.0 WIDEN t TURNING-BOOR @ j 2 POLE! ;

\ Span s's de Boor poles into BOOR, less ORIGIN, x and y scaled by mu and
\ the weights by c, powers of two that bring X, Y and W within 1, and mu,
\ the scale the curve's xy took; false when x or y is not finite.
: LOAD-SPAN ( ^turning ^knots ^net n -- r bool )
   {: t:^ k:^ nt:^ s:n :}
   k s FIRST-POLE  t TURNING-DEGREE @ 1+ {: idx:n m:n :}
   nt idx 0 1 m ORIGIN!
   nt idx m FINITE-SPAN? 0= if 1.0 false exit then
   nt idx m EXTENT SCALE-OF  nt idx m HEAVIEST SCALE-OF {: mu:r c:r :}
   m 0 ?do t nt idx i + mu c i LOAD-BALLS loop
   mu true ;

\ The factors for r' = q, exact or infinite: r'^2 on D^2 W^6 and 1 on
\ G^3 when r' <= 1, else 1 and 1/r'^2, rounded within 4u, so that
\ neither product overflows.
: GAINS! ( r ^turning -- )
   {: q:r t:^ :}
   q 1.0 f<= if
      q 0.0 WIDEN q 0.0 WIDEN FMATH:MUL-BOUND
      t TURNING-GAIN-BOUND !  t TURNING-GAIN !
      1.0 t TURNING-DAMP !  0.0 t TURNING-DAMP-BOUND !  exit
   then
   1.0 t TURNING-GAIN !  0.0 t TURNING-GAIN-BOUND !
   1.0 q f/ {: s:r :}  s s f* {: v:r :}
   v t TURNING-DAMP !
   v UNIT2 2.0 f* f* WIDEN t TURNING-DAMP-BOUND ! ;

: SPAN-TURNS? ( ^turning ^knots ^net r n -- bool )
   {: t:^ k:^ nt:^ r:r s:n :}
   t k nt s LOAD-SPAN 0= if drop true exit then
   r f* t GAINS!
   t k s SPAN-BEZIER  t DERIVE-POLES
   t 0 0 PIECE-TURNS? ;

: SPANS ( ^turning ^knots ^net r -- bool )
   {: t:^ k:^ nt:^ r:r :}
   k KNOTS-FLAT @ REALS {: f:^ :}
   k POLES k KNOTS-DEGREE @ ?do
      f i CELL@ f i 1+ CELL@ f< if
         t k nt r i SPAN-TURNS? if unloop true exit then
      then
   loop false ;

\ The block at a and the address n balls on.
: TAKE-BALLS ( ^r n -- ^r ^r )
   {: a:^ n:n :}
   a  a n 2 * cells + ;

\ The block at a cut into the arrays, fewer than 80 (p + 1) balls,
\ then the slots.
: CARVE ( ^turning ^r -- )
   {: t:^ a:^ :}
   t TURNING-DEGREE @ {: p:n :}
   a p 1+ 9 * TAKE-BALLS swap t TURNING-HODO !
   p 2 * TAKE-BALLS swap t TURNING-HX !
   p 2 * TAKE-BALLS swap t TURNING-HY !
   p 4 * 1- TAKE-BALLS swap t TURNING-G !
   p 8 * 3 - TAKE-BALLS swap t TURNING-G2 !
   p 12 * 5 - TAKE-BALLS swap t TURNING-G3 !
   p 2 * TAKE-BALLS swap t TURNING-MINOR !
   p 3 * 2 - TAKE-BALLS swap t TURNING-D !
   p 6 * 5 - TAKE-BALLS swap t TURNING-D2 !
   p 2 * 1+ TAKE-BALLS swap t TURNING-W2 !
   p 4 * 1+ TAKE-BALLS swap t TURNING-W4 !
   p 6 * 1+ TAKE-BALLS swap t TURNING-W6 !
   p 12 * 5 - TAKE-BALLS swap t TURNING-P1 !
   p 1+ 3 * TAKE-BALLS swap t TURNING-ROW !
   p 1+ 3 * TAKE-BALLS swap t TURNING-BOOR !
   t TURNING-SLOTS ! ;

\ CARVE's block for degree p.
: BLOCK-BYTES ( n -- n )
   1+ {: m:n :}
   m 80 *  m 9 * SLOT-COUNT * +  2 * cells ;

: WALK ( ^knots ^net r bool ^u8 NUM:alloc-byte-len ^turning -- bool )
   {: t:^ :}
   drop >REALS {: a:^ :}
   {: k:^ nt:^ r:r left:bool :}
   k KNOTS-DEGREE @ t TURNING-DEGREE !  left t TURNING-LEFT !
   t a CARVE
   t k nt r SPANS ;

public

\ Whether the curve with knots k and points and weights nt, read in its
\ xy plane, turns somewhere in its range to its left, seen from +z, when
\ left, else to its right, on a radius of curvature at most r, or has a
\ zero first derivative there. Each span is read on its own: a knot
\ repeated p or more times, where the tangent can jump, is not a turn.
\ An r not above 0 asks only for a zero derivative; an infinite r for any
\ turn to that side, a straight stretch included. An r not a number, or
\ a point not finite, answers true.
\ Never false where the curve turns so: a piece is ruled out only by
\ Bernstein coefficients all below 0, which bound their polynomial below
\ 0, as balls that hold the exact ones from the given knots, points and
\ weights on. True only within rounding of the limit: at an end where
\ the radius is at most r (1 + 2^-42) to within three times the balls'
\ bounds there, or in a piece still undecided at 2^-64 of its span, where
\ s D and Q each have a coefficient at or above 0 within its bound. Each
\ piece is settled before that elsewhere: an end's allowance exceeds the
\ margin that rules a piece out by twice its bounds and 2^-42 of Q's
\ terms, and as a piece halves its coefficients close on its ends' values.
\ Rejects nt of another count than k's poles (E-POLE-COUNT).
: TURNS-WITHIN? ( ^knots ^net r bool -- bool )
   {: k:^ nt:^ r:r left:bool :}
   nt NET-COUNT @ k POLES <> if E-POLE-COUNT throw then
   r r f= 0= if true exit then
   k nt  r 0.0 f> if r else 0.0 then  left
   k KNOTS-DEGREE @ BLOCK-BYTES MEM:BYTES-ALLOC-LEN
   [: [type] turning [: WALK ;] MEM:WITH-RECORD ;] MEM:WITH-BYTES ;

private

\ The span bounds' working balls, 4 a pole: w (x - o), w (y - o),
\ w (z - o) and w, o ORIGIN, or a difference of such poles.
8 TASK:+USERS H-LOW r
8 TASK:+USERS H-HIGH r
8 TASK:+USERS D-LOW r
8 TASK:+USERS D-HIGH r
8 TASK:+USERS D-OUT r

\ A ball's farthest reach from 0, rounded up.
: UPPER ( r r -- r )
   {: v:r rad:r :}
   v fabs rad f+ WIDEN ;

: ADD-UP ( r r -- r ) f+ WIDEN ;
: MUL-UP ( r r -- r ) f* WIDEN ;
: DIV-UP ( r r -- r ) f/ WIDEN ;

\ The larger bound, +inf when either is not a number, which FMAX would
\ drop.
: BIGGER ( r r -- r )
   {: a:r b:r :}
   a a f= b b f= and 0= if INFINITY exit then
   a b FMATH:FMAX ;

: SOUND ( r -- r )
   {: a:r :}
   a a f= if a else INFINITY then ;

\ The ball a / b, +inf wide unless b > rb: within
\ (ra + |a/b| rb)/(b - rb) of A/B, and q's rounding.
: QUOTIENT ( r r r r -- r r )
   {: a:r ra:r b:r rb:r :}
   a b f/ {: q:r :}
   b rb f- {: low:r :}
   low 0.0 f> 0= if q INFINITY exit then
   q  q fabs rb f* ra f+ WIDEN low f/ WIDEN  q fabs UNIT2 f* ADD-UP ;

\ The ball (p - o + 1)/(k_(i+p+1) - k_(i+o)) that takes the differences
\ of order o, 1 or 2, of the poles from i on to a derivative's pole.
: GAUGE ( ^knots n n -- r r )
   {: k:^ i:n o:n :}
   k KNOTS-FLAT @ REALS  k KNOTS-DEGREE @ {: f:^ p:n :}
   p o - 1+ s>f 0.0
   f i p + 1+ CELL@ 0.0  f i o + CELL@ 0.0  FMATH:SUB-BOUND
   QUOTIENT ;

\ The balls at d as x - o, y - o and z - o of pole idx.
: OFFSET-BALLS ( ^net n ^r -- )
   {: nt:^ idx:n d:^ :}
   3 0 ?do
      nt idx i COORD 0.0  i ORIGIN @ 0.0  FMATH:SUB-BOUND  d i BALL!
   loop ;

\ Pole idx into the balls at d; exact, x y z and 1, when not rational.
: HOMOG ( ^net n ^r -- )
   {: nt:^ idx:n d:^ :}
   nt NET-RATIONAL @ 0= if
      3 0 ?do nt idx i COORD 0.0 d i BALL! loop
      1.0 0.0 d 3 BALL! exit
   then
   nt idx d OFFSET-BALLS  nt idx WEIGHT@ {: w:r :}
   3 0 ?do d i BALL@ w 0.0 FMATH:MUL-BOUND d i BALL! loop
   w 0.0 d 3 BALL! ;

\ The balls at d as f (b - a), f within fr.
: STEP-BALLS ( ^r ^r r r ^r -- )
   {: a:^ b:^ f:r fr:r d:^ :}
   4 0 ?do
      b i BALL@ a i BALL@ FMATH:SUB-BOUND  f fr FMATH:MUL-BOUND
      d i BALL!
   loop ;

\ The first derivative's pole along k at k's index i, from pole idx and
\ the pole by on, into d.
: FIRST-STEP ( ^net ^knots n n n ^r -- )
   {: nt:^ k:^ i:n idx:n by:n d:^ :}
   nt idx 0 H-LOW HOMOG  nt idx by + 0 H-HIGH HOMOG
   0 H-LOW 0 H-HIGH  k i 1 GAUGE  d STEP-BALLS ;

\ The second derivative's pole along k at i, from the first's at i and
\ i + 1.
: SECOND-STEP ( ^net ^knots n n n ^r -- )
   {: nt:^ k:^ i:n idx:n by:n d:^ :}
   nt k i idx by 0 D-LOW FIRST-STEP
   nt k i 1+ idx by + by 0 D-HIGH FIRST-STEP
   0 D-LOW 0 D-HIGH  k i 2 GAUGE  d STEP-BALLS ;

\ The pole (i, j) of the mixed derivative, pole idx, rows nv apart: the
\ v step of the u steps from idx and idx + 1.
: MIXED-STEP ( ^net ^knots ^knots n n n n ^r -- )
   {: nt:^ ku:^ kv:^ i:n j:n idx:n nv:n d:^ :}
   nt ku i idx nv 0 D-LOW FIRST-STEP
   nt ku i idx 1+ nv 0 D-HIGH FIRST-STEP
   0 D-LOW 0 D-HIGH  kv j 1 GAUGE  d STEP-BALLS ;

\ Each makes in D-OUT the pole (i, j) of one derivative of a patch whose
\ rows hold nv poles; a curve is a patch of one column, nv 1.
: U-STEP ( n n ^net ^knots n -- )
   {: i:n j:n nt:^ k:^ nv:n :}
   nt k i  i nv * j +  nv 0 D-OUT FIRST-STEP ;
: V-STEP ( n n ^net ^knots n -- )
   {: i:n j:n nt:^ k:^ nv:n :}
   nt k j  i nv * j +  1 0 D-OUT FIRST-STEP ;
: UU-STEP ( n n ^net ^knots n -- )
   {: i:n j:n nt:^ k:^ nv:n :}
   nt k i  i nv * j +  nv 0 D-OUT SECOND-STEP ;
: VV-STEP ( n n ^net ^knots n -- )
   {: i:n j:n nt:^ k:^ nv:n :}
   nt k j  i nv * j +  1 0 D-OUT SECOND-STEP ;
: UV-STEP ( n n ^net ^knots ^knots n -- )
   {: i:n j:n nt:^ ku:^ kv:^ nv:n :}
   nt ku kv i j  i nv * j +  nv 0 D-OUT MIXED-STEP ;

\ An upper bound on |(x, y, z)| of the balls at d.
: BALL-REACH ( ^r -- r )
   {: d:^ :}
   d 0 BALL@ UPPER  d 1 BALL@ UPPER  d 2 BALL@ UPPER
   FMATH:HYPOT3 WIDEN ;

\ a and w raised to the reach of the balls at d and of its weight.
: FOLD ( r r ^r -- r r )
   {: a:r w:r d:^ :}
   a d BALL-REACH BIGGER  w d 3 BALL@ UPPER BIGGER ;

\ The indices along k of a derivative of order o's poles over span s:
\ from s - p, below s + 1 - o.
: INDICES ( ^knots n n -- n n )
   {: k:^ s:n o:n :}
   k s FIRST-POLE  s 1+ o - ;

\ The largest |A_d| and |W_d| over span (su, sv) of the derivative whose
\ poles make leaves in D-OUT, of order du along u and dv along v.
: OVER-SPAN ( ^knots ^knots n n n n [ n n -- ] -- r r )
   {: ku:^ kv:^ su:n sv:n du:n dv:n make :}
   ku su du INDICES  kv sv dv INDICES {: i0:n i1:n j0:n j1:n :}
   0.0 0.0  i1 i0 ?do j1 j0 ?do
      j i make execute  0 D-OUT FOLD
   loop loop ;

\ The middle of the least and largest coordinate c over the m rows of w
\ poles from first on, rows nv apart.
: MIDDLE ( ^net n n n n n -- r )
   {: nt:^ first:n nv:n m:n w:n c:n :}
   INFINITY INFINITY fnegate
   m 0 ?do w 0 ?do
      nt first j nv * + i + c COORD {: low:r high:r x:r :}
      low x FMATH:FMIN  high x FMATH:FMAX
   loop loop
   {: a:r b:r :} a 0.5 f* b 0.5 f* f+ ;

\ ORIGIN at the middle of the poles' box when nt is rational, else 0.
: CENTRE! ( ^net n n n n -- )
   {: nt:^ first:n nv:n m:n w:n :}
   3 0 ?do
      nt NET-RATIONAL @ if nt first nv m w i MIDDLE else 0.0 then
      i ORIGIN !
   loop ;

: HULL-STEP ( r r ^net n -- r r )
   {: far:r light:r nt:^ idx:n :}
   nt idx 0 H-LOW OFFSET-BALLS
   far 0 H-LOW BALL-REACH BIGGER  light nt idx WEIGHT@ FMATH:FMIN ;

\ The farthest |P - o| and the least weight over the m rows of w poles
\ from first on, rows nv apart.
: HULL ( ^net n n n n -- r r )
   {: nt:^ first:n nv:n m:n w:n :}
   0.0 INFINITY  m 0 ?do w 0 ?do
      nt first j nv * + i + HULL-STEP
   loop loop ;

\ A first derivative's bound from the net's |A_d| a and |W_d| w, the
\ farthest |P - o| c and the least weight m: (a + w c)/m.
: FIRST-RULE ( r r r r -- r )
   {: a:r w:r c:r m:r :}
   w c MUL-UP a ADD-UP m DIV-UP SOUND ;

\ A second's: (a + wd se + we sd + w c)/m, w and a of it, wd and we the
\ first derivatives' |W_d| and |W_e|, sd and se their bounds.
: SECOND-RULE ( r r r r r r r r -- r )
   {: a:r w:r wd:r se:r we:r sd:r c:r m:r :}
   wd se MUL-UP  we sd MUL-UP ADD-UP  w c MUL-UP ADD-UP
   a ADD-UP  m DIV-UP SOUND ;

\ A span's poles as the m rows of w poles from first on, rows nv apart.
: SURFACE-PATCH ( ^knots ^knots n n -- n n n n )
   {: ku:^ kv:^ su:n sv:n :}
   ku su FIRST-POLE kv POLES *  kv sv FIRST-POLE +
   kv POLES  ku KNOTS-DEGREE @ 1+  kv KNOTS-DEGREE @ 1+ ;

: CURVE-PATCH ( ^knots n -- n n n n )
   {: k:^ s:n :}
   k s FIRST-POLE 1 1 k KNOTS-DEGREE @ 1+ ;

\ The largest |A'| and |W'|, then |A''| and |W''|, over span s.
: CURVE-REACHES ( ^knots ^net n -- r r r r )
   {: k:^ nt:^ s:n :}
   0.0 0.0  k s 1 INDICES swap ?do
      i 0 nt k 1 U-STEP  0 D-OUT FOLD
   loop
   0.0 0.0  k s 2 INDICES swap ?do
      i 0 nt k 1 UU-STEP  0 D-OUT FOLD
   loop ;

\ |W_u| and S_u's bound, then |W_v| and S_v's, then the farthest
\ |P - o| and the least weight, over span (su, sv).
: SLOPES ( ^knots ^knots ^net n n -- r r r r r r )
   {: ku:^ kv:^ nt:^ su:n sv:n :}
   kv POLES {: nv:n :}
   nt ku kv su sv SURFACE-PATCH HULL {: c:r m:r :}
   ku kv su sv 1 0 [: nt ku nv U-STEP ;] OVER-SPAN {: au:r wu:r :}
   ku kv su sv 0 1 [: nt kv nv V-STEP ;] OVER-SPAN {: av:r wv:r :}
   wu au wu c m FIRST-RULE  wv av wv c m FIRST-RULE  c m ;

\ The bounds on |S_uu|, |S_uv| and |S_vv| over span (su, sv).
: PATCH-BOUNDS ( ^knots ^knots ^net n n -- r r r )
   {: ku:^ kv:^ nt:^ su:n sv:n :}
   kv POLES {: nv:n :}
   ku kv su sv 2 0 [: nt ku nv UU-STEP ;] OVER-SPAN
   ku kv su sv 1 1 [: nt ku kv nv UV-STEP ;] OVER-SPAN
   ku kv su sv 0 2 [: nt kv nv VV-STEP ;] OVER-SPAN
   {: auu:r wuu:r auv:r wuv:r avv:r wvv:r :}
   nt NET-RATIONAL @ 0= if auu auv avv exit then
   ku kv nt su sv SLOPES {: wu:r bu:r wv:r bv:r c:r m:r :}
   auu wuu wu bu wu bu c m SECOND-RULE
   auv wuv wu bv wv bu c m SECOND-RULE
   avv wvv wv bv wv bv c m SECOND-RULE ;

public

\ The ends of the knot span that holds t, the one CURVE-AT reads at t:
\ the last nonempty one at the range's end, t first moved into one
\ period when periodic. Rejects t as CURVE-AT does (E-PARAMETER).
: SPAN-ENDS ( ^knots r -- r r )
   {: k:^ t:r :}
   k t SPAN drop  k KNOTS-FLAT @ REALS {: s:n f:^ :}
   f s CELL@  f s 1+ CELL@ ;

\ Upper bounds on |C'| and on |C''| over the span that holds t, never
\ below their exact maxima there. Rejects as CURVE-AT does.
: CURVE-SPAN-BOUNDS ( ^knots ^net r -- r r )
   {: k:^ nt:^ t:r :}
   nt NET-COUNT @ k POLES <> if E-POLE-COUNT throw then
   k t SPAN drop {: s:n :}
   nt k s CURVE-PATCH CENTRE!
   k nt s CURVE-REACHES {: a1:r w1:r a2:r w2:r :}
   nt NET-RATIONAL @ 0= if a1 a2 exit then
   nt k s CURVE-PATCH HULL {: c:r m:r :}
   a1 w1 c m FIRST-RULE {: b1:r :}
   b1  a2 w2 w1 b1 w1 b1 c m SECOND-RULE ;

\ Upper bounds on |S_uu|, |S_uv| and |S_vv| over the span that holds
\ (u, v), as CURVE-SPAN-BOUNDS's. Rejects as SURFACE-AT does.
: SURFACE-SPAN-BOUNDS ( ^knots ^knots ^net r r -- r r r )
   {: ku:^ kv:^ nt:^ u:r v:r :}
   nt NET-COUNT @ ku POLES kv POLES * <> if E-POLE-COUNT throw then
   ku u SPAN drop  kv v SPAN drop {: su:n sv:n :}
   nt ku kv su sv SURFACE-PATCH CENTRE!
   ku kv nt su sv PATCH-BOUNDS ;

private

\ The walk's state, PLACES's: apart, the last breakpoint off the line;
\ held, on it in a run that holds no knot yet, its first turn held;
\ answered, on it in a run already answered.
ENUM run-state apart held answered ;ENUM

\ A breakpoint as PLACES gets it: away, off the line; on it, a turn, a
\ knot, a flat span's far end or the periodic seam at last.
ENUM breakpoint away turn knot flat seam ;ENUM

\ The working storage of CURVE-CROSSINGS, one block MEM:WITH-BYTES lends,
\ cut by CUT-BLOCK into arrays of p + 1 cells.
STRUCTURE crossing DERIVE addr
   FIELD degree n
   FIELD periodic bool
   FIELD px r
   FIELD py r
   FIELD dx r            \ the direction, scaled by a power of two
   FIELD dy r
   FIELD scale r         \ h's scale, a power of two
   FIELD bound r         \ B
   FIELD out ^VEC:vector<r>
   FIELD state run-state
   FIELD input breakpoint
   FIELD place r         \ the breakpoint PLACES gets
   FIELD held r          \ the held turn
   FIELD lo r            \ the span's parameters
   FIELD hi r
   FIELD seam r          \ h at the first span's start
   FIELD from r          \ the last breakpoint and h, or a level, there
   FIELD from-value r
   FIELD a r             \ the bisection's bracket
   FIELD b r
   FIELD boor ^r         \ the span's de Boor values of h
   FIELD row ^r          \ de Boor's and de Casteljau's working values
   FIELD coefs ^r        \ level k's coefficients at k (p + 1)
   FIELD turns ^r        \ the roots of the level below, ascending
   FIELD roots ^r        \ the roots of the level being found
   FIELD turn-count n
   FIELD root-count n
;STRUCTURE

\ The value of h at pole idx, w ((x - px) dy - (y - py) dx), and its
\ bound term, w (|x - px| |dy| + |y - py| |dx|).
: SIDE ( ^crossing ^net n -- r r )
   {: c:^ nt:^ idx:n :}
   nt idx 0 COORD c CROSSING-PX @ f- {: ex:r :}
   nt idx 1 COORD c CROSSING-PY @ f- {: ey:r :}
   c CROSSING-DX @  c CROSSING-DY @  nt idx WEIGHT@ {: ux:r uy:r w:r :}
   ex uy f*  ey ux f*  f-  w f*
   ex fabs uy fabs f*  ey fabs ux fabs f*  f+  w f* ;

\ E, the largest bound term over the poles; a term not finite is E-LINE.
: FARTHEST ( ^crossing ^net -- r )
   {: c:^ nt:^ :}
   0.0 nt NET-COUNT @ 0 ?do
      c nt i SIDE nip
      dup FMATH:FINITE? 0= if E-LINE throw then FMATH:FMAX
   loop ;

\ The line's point and direction, the direction scaled by a power of two
\ so that its larger coordinate lies in [1/2, 1): exact but for a smaller
\ coordinate that turns subnormal, a loss far below B.
: AIM! ( r r r r ^crossing -- )
   {: x:r y:r u:r v:r c:^ :}
   x FMATH:FINITE? y FMATH:FINITE? and
   u FMATH:FINITE? and v FMATH:FINITE? and 0= if E-LINE throw then
   u f0= v f0= and if E-LINE throw then
   u fabs v fabs FMATH:FMAX {: m:r :}
   m 1.0 -1022 FMATH:LDEXP f< if 1.0 600 FMATH:LDEXP else 1.0 then
   {: up:r :}
   m up f* SCALE-OF {: g:r :}
   x c CROSSING-PX !  y c CROSSING-PY !
   u up f* g f* c CROSSING-DX !  v up f* g f* c CROSSING-DY ! ;

\ h's values at span s's p + 1 poles, scaled by SCALE, into BOOR.
: SIDES ( ^crossing ^knots ^net n -- )
   {: c:^ k:^ nt:^ s:n :}
   k s FIRST-POLE {: idx:n :}
   c CROSSING-DEGREE @ 1+ 0 ?do
      c nt idx i + SIDE drop  c CROSSING-SCALE @ f*
      c CROSSING-BOOR @ i cells + !
   loop ;

\ Level l of de Boor's algorithm at x on the p + 1 values at row, over
\ the 2p knots at kn: value q and q + 1 into value q.
: SIDE-LEVEL ( ^r ^r n n r -- )
   {: row:^ kn:^ p:n l:n x:r :}
   p l - 1+ 0 ?do
      kn i l + 1- CELL@ {: a:r :}  kn i p + CELL@ {: b:r :}
      b a f- {: g:r :}
      row i CELL@  row i 1+ CELL@  x a f- g f/  b x f- g f/  TOWARD
      row i cells + !
   loop ;

\ Bernstein coefficient j of the span from lo to hi over the 2p knots at
\ kn: the blossom of BOOR's values at hi j times and lo p - j times.
: BLOSSOM ( ^crossing ^r n r r -- r )
   {: c:^ kn:^ j:n lo:r hi:r :}
   c CROSSING-DEGREE @  c CROSSING-ROW @ {: p:n row:^ :}
   c CROSSING-BOOR @ row p 1+ COPY-CELLS
   p 0 ?do row kn p i 1+  i j < if hi else lo then  SIDE-LEVEL loop
   row 0 CELL@ ;

\ h at the start of span s, its coefficient c_0.
: HEAD ( ^crossing ^knots ^net n -- r )
   {: c:^ k:^ nt:^ s:n :}
   c k nt s SIDES
   k KNOTS-FLAT @ REALS s CELL@ {: lo:r :}
   c  k s SPAN-KNOTS  0 lo lo BLOSSOM ;

\ Level k's coefficients, degree p - k.
: LEVEL-AT ( ^crossing n -- ^r )
   {: c:^ k:n :}
   c CROSSING-COEFS @  k c CROSSING-DEGREE @ 1+ * cells + ;

\ The polynomial of degree n whose Bernstein coefficients are at a, at u.
: CASTELJAU ( ^crossing ^r n r -- r )
   {: c:^ a:^ n:n u:r :}
   c CROSSING-ROW @ {: row:^ :}
   a row n 1+ COPY-CELLS  1.0 u f- {: v:r :}
   n 0 ?do
      n i - 0 ?do
         row i CELL@ row i 1+ CELL@ u v TOWARD  row i cells + !
      loop
   loop
   row 0 CELL@ ;

\ Level k at x, read in t for h, level 0, and in u for the others.
: AT-LEVEL ( ^crossing n r -- r )
   {: c:^ k:n x:r :}
   c CROSSING-LO @  c CROSSING-HI @ {: lo:r hi:r :}
   k 0= if x lo f- hi lo f- f/ else x then {: u:r :}
   c  c k LEVEL-AT  c CROSSING-DEGREE @ k -  u CASTELJAU ;

: OPPOSED? ( r r -- bool )
   {: x:r y:r :}
   x 0.0 f< y 0.0 f> and  x 0.0 f> y 0.0 f< and  or ;

\ One step of the bisection of level k, fa of A's sign: false once it
\ ends, its root in A.
: BISECTS? ( ^crossing n r -- bool )
   {: c:^ k:n fa:r :}
   c CROSSING-A @  c CROSSING-B @ {: a:r b:r :}
   a 0.5 f*  b 0.5 f*  f+ {: mid:r :}
   mid a f<=  mid b f>=  or if false exit then
   c k mid AT-LEVEL {: v:r :}
   v f0= if mid c CROSSING-A !  false exit then
   v fa OPPOSED? if mid c CROSSING-B ! else mid c CROSSING-A ! then
   true ;

\ The root of level k between a and b, where it is fa and of the other
\ sign: the lower of two adjacent binary64 it changes sign between, or
\ where it is 0.
: BISECT ( ^crossing n r r r -- r )
   {: c:^ k:n a:r b:r fa:r :}
   a c CROSSING-A !  b c CROSSING-B !
   begin c k fa BISECTS? 0= until
   c CROSSING-A @ ;

: PUSH-ROOT ( r ^crossing -- )
   {: x:r c:^ :}
   c CROSSING-ROOT-COUNT @ {: m:n :}
   x c CROSSING-ROOTS @ m cells + !  m 1+ c CROSSING-ROOT-COUNT ! ;

\ The level's breakpoint x after FROM: the root between them, and x
\ itself when the level is 0 there, inside (0, 1).
: LEVEL-STEP ( ^crossing n r -- )
   {: c:^ k:n x:r :}
   c k x AT-LEVEL {: v:r :}
   c CROSSING-FROM @  c CROSSING-FROM-VALUE @ {: a:r fa:r :}
   fa v OPPOSED? if c k a x fa BISECT c PUSH-ROOT then
   v f0= x 1.0 f< and if x c PUSH-ROOT then
   x c CROSSING-FROM !  v c CROSSING-FROM-VALUE ! ;

\ Level k's roots in ROOTS, from TURNS, the next level's; then the two
\ swapped.
: LEVEL-ROOTS ( ^crossing n -- )
   {: c:^ k:n :}
   0 c CROSSING-ROOT-COUNT !
   0.0 c CROSSING-FROM !  c k 0.0 AT-LEVEL c CROSSING-FROM-VALUE !
   c CROSSING-TURN-COUNT @ 0 ?do
      c k  c CROSSING-TURNS @ i CELL@  LEVEL-STEP
   loop
   c k 1.0 LEVEL-STEP
   c CROSSING-TURNS @  c CROSSING-ROOTS @ {: t:^ r:^ :}
   r c CROSSING-TURNS !  t c CROSSING-ROOTS !
   c CROSSING-ROOT-COUNT @ c CROSSING-TURN-COUNT ! ;

\ h's coefficients over span s, from lo to hi, from BOOR.
: COEFFICIENTS ( ^crossing ^knots n -- )
   {: c:^ k:^ s:n :}
   c 0 LEVEL-AT  k s SPAN-KNOTS {: h:^ kn:^ :}
   c CROSSING-DEGREE @ 1+ 0 ?do
      c kn i c CROSSING-LO @ c CROSSING-HI @ BLOSSOM  h i cells + !
   loop ;

\ h's derivatives' coefficients, then h's turns in TURNS.
: DERIVATIVES ( ^crossing -- )
   {: c:^ :}
   c CROSSING-DEGREE @ {: p:n :}
   p 1 ?do
      c i 1- LEVEL-AT  c i LEVEL-AT {: a:^ d:^ :}
      p i - 1+ 0 ?do a i 1+ CELL@ a i CELL@ f- d i cells + ! loop
   loop
   0 c CROSSING-TURN-COUNT !
   p 1 ?do c p i - LEVEL-ROOTS loop ;

: ON? ( ^crossing r -- bool ) fabs swap CROSSING-BOUND @ f<= ;

\ Whether each of h's coefficients is ON?.
: FLAT? ( ^crossing -- bool )
   {: c:^ :}
   c 0 LEVEL-AT {: h:^ :}
   c CROSSING-DEGREE @ 1+ 0 ?do
      c h i CELL@ ON? 0= if unloop false exit then
   loop true ;

: ANSWER ( r ^crossing -- ) CROSSING-OUT @ VEC:PUSH ! ;

\ PLACES's sense and actions: the breakpoint fed, answering it, holding
\ it, and answering the held turn.
: SENSED ( ^crossing -- breakpoint ) CROSSING-INPUT @ ;
: TELL ( ^crossing -- ) {: c:^ :} c CROSSING-PLACE @ c ANSWER ;
: HOLD ( ^crossing -- ) {: c:^ :} c CROSSING-PLACE @ c CROSSING-HELD ! ;
: TELL-HELD ( ^crossing -- ) {: c:^ :} c CROSSING-HELD @ c ANSWER ;

\ The walk over the breakpoints in order, across spans: each span's
\ start, its turns and its far end. From apart, a turn is held and a
\ knot answered; from held, a knot is answered in the turn's place and
\ the held turn at the next breakpoint off the line; from answered,
\ nothing more. A flat span's far end is answered from every state, and
\ the periodic seam at last joins the run answered at first. Every span
\ ends at its far end, so no turn is held when the walk ends.
FSM:DEFINE PLACES ( ^crossing ) run-state breakpoint
   IN apart  SENSED
      away  -          >apart
      turn  HOLD       >held
      knot  TELL       >answered
      flat  TELL       >answered
      seam  -          >answered
   IN held  SENSED
      away  TELL-HELD  >apart
      turn  -          >held
      knot  TELL       >answered
      flat  TELL       >answered
      seam  -          >answered
   IN answered  SENSED
      away  -          >apart
      turn  -          >answered
      knot  -          >answered
      flat  TELL       >answered
      seam  -          >answered
;DEFINE

: PLACE-STEP ( ^crossing -- )
   {: c:^ :}
   c  c CROSSING-STATE @  PLACES-STEP drop  c CROSSING-STATE ! ;

\ Feeds PLACES the breakpoint x, where h is v: of kind mark when v is
\ ON?, else away.
: FEED ( ^crossing r r breakpoint -- )
   {: c:^ x:r v:r mark:breakpoint :}
   x c CROSSING-PLACE !
   c v ON? if mark else construct breakpoint away then c CROSSING-INPUT !
   c PLACE-STEP ;

\ The stretch from FROM to the breakpoint x, where h is v: its crossing
\ when h is off the line and of opposite signs at its ends.
: CROSS-STEP ( ^crossing r r -- )
   {: c:^ x:r v:r :}
   c CROSSING-FROM @  c CROSSING-FROM-VALUE @ {: a:r fa:r :}
   c fa ON? 0=  c v ON? 0= and  fa v OPPOSED? and if
      c 0 a x fa BISECT c ANSWER
   then
   x c CROSSING-FROM !  v c CROSSING-FROM-VALUE ! ;

\ h's turn at u: the stretch to it, then the turn fed. A turn that rounds
\ onto a breakpoint is passed over.
: TURN-STEP ( ^crossing r -- )
   {: c:^ u:r :}
   c CROSSING-LO @  c CROSSING-HI @ {: lo:r hi:r :}
   hi lo f- u f* lo f+ {: x:r :}
   x c CROSSING-FROM @ f<=  x hi f>=  or if exit then
   c 0 x AT-LEVEL {: v:r :}
   c x v CROSS-STEP
   c x v construct breakpoint turn FEED ;

\ The kind of a span's far end: the seam when it is the periodic seam at
\ last, else mark.
: FAR-END ( bool breakpoint -- breakpoint )
   {: seam:bool mark:breakpoint :}
   seam if construct breakpoint seam else mark then ;

\ The span from lo to hi fed to PLACES, with the crossings between its
\ breakpoints; seam when its end is the periodic seam at last.
: SPAN-CROSSINGS ( ^crossing bool -- )
   {: c:^ seam:bool :}
   c CROSSING-LO @  c CROSSING-HI @ {: lo:r hi:r :}
   c 0 LEVEL-AT {: h:^ :}
   h 0 CELL@  h c CROSSING-DEGREE @ CELL@ {: h0:r h1:r :}
   c lo h0 construct breakpoint knot FEED
   c FLAT? if
      c hi h1  seam construct breakpoint flat FAR-END  FEED  exit
   then
   lo c CROSSING-FROM !  h0 c CROSSING-FROM-VALUE !
   c CROSSING-TURN-COUNT @ 0 ?do
      c  c CROSSING-TURNS @ i CELL@  TURN-STEP
   loop
   c hi h1 CROSS-STEP
   c hi h1  seam construct breakpoint knot FAR-END  FEED ;

\ Whether span s of the knots at f is nonempty.
: OPEN-SPAN? ( ^r n -- bool )
   {: f:^ s:n :}
   f s CELL@ f s 1+ CELL@ f< ;

\ The next nonempty span after s, or n when none.
: NEXT-SPAN ( ^knots n -- n )
   {: k:^ s:n :}
   k KNOTS-FLAT @ REALS  k POLES {: f:^ n:n :}
   s 1+ begin dup n < while
      f over OPEN-SPAN? if exit then 1+
   repeat ;

\ Span s's answers, s nonempty.
: CROSS-SPAN ( ^crossing ^knots ^net n -- )
   {: c:^ k:^ nt:^ s:n :}
   k KNOTS-FLAT @ REALS {: f:^ :}
   f s CELL@ c CROSSING-LO !  f s 1+ CELL@ c CROSSING-HI !
   c k nt s SIDES  c k s COEFFICIENTS
   c 0 LEVEL-AT c CROSSING-DEGREE @ cells + {: end:^ :}
   k s NEXT-SPAN {: nx:n :}
   nx k POLES < {: inner:bool :}
   inner  nx s - c CROSSING-DEGREE @ <=  and {: joined:bool :}
   joined if c k nt nx HEAD end ! then
   inner 0= c CROSSING-PERIODIC @ and {: seam:bool :}
   seam if c CROSSING-SEAM @ end ! then
   c DERIVATIVES
   c seam SPAN-CROSSINGS ;

\ The block at a cut into BOOR, ROW, TURNS, ROOTS and p levels.
: CUT-BLOCK ( ^crossing ^r -- )
   {: c:^ a:^ :}
   c CROSSING-DEGREE @ 1+ cells {: w:n :}
   a c CROSSING-BOOR !  a w + c CROSSING-ROW !
   a w 2 * + c CROSSING-TURNS !  a w 3 * + c CROSSING-ROOTS !
   a w 4 * + c CROSSING-COEFS ! ;

\ CUT-BLOCK's block for degree p.
: SIDE-BYTES ( n -- n ) dup 4 + swap 1+ * cells ;

: CROSS-SPANS ( ^knots ^net r r r r ^VEC:vector<r> ^u8 NUM:alloc-byte-len ^crossing -- )
   {: c:^ :}
   drop >REALS {: a:^ :}
   {: k:^ nt:^ x:r y:r u:r v:r out:^ :}
   k KNOTS-DEGREE @ c CROSSING-DEGREE !
   k KNOTS-PERIODIC @ c CROSSING-PERIODIC !
   c a CUT-BLOCK
   out c CROSSING-OUT !  construct run-state apart c CROSSING-STATE !
   x y u v c AIM!
   c nt FARTHEST {: e:r :}
   e SCALE-OF {: g:r :}  g c CROSSING-SCALE !
   e g f*  c CROSSING-DEGREE @ 1+ s>f f*  1.0 -49 FMATH:LDEXP f*
   c CROSSING-BOUND !
   k k KNOTS-DEGREE @ 1- NEXT-SPAN {: first:n :}
   c k nt first HEAD c CROSSING-SEAM !
   k KNOTS-FLAT @ REALS {: f:^ :}
   k POLES first ?do
      f i OPEN-SPAN? if c k nt i CROSS-SPAN then
   loop ;

public

\ Appends to v, ascending, the parameters where the curve with knots k
\ and points and weights nt, read in its xy plane, meets the line through
\ (px, py) along (dx, dy), h being the curve's side of it (the header):
\ where h changes sign, the lower of two adjacent binary64 it changes
\ sign between, or is 0; and each knot, and each turn of h inside a span,
\ where |h| is at most B = (p + 1) 2^-49 E, E the largest w (|x - px|
\ |dy| + |y - py| |dx|) over the poles, which bounds h's rounding: there
\ the curve touches the line, or lies on it, within rounding, and a
\ crossing beside such a place is that place alone. A span whose
\ coefficients all lie within B of 0 lies on the line: its ends are
\ answered and nothing between. A periodic curve is read as closing at
\ its seam, its last span's end as its first span's start; its answers
\ lie in [first, last), a place on its seam at first. Another curve's
\ range ends are answered like knots. At an inner knot repeated more
\ than p times, where the curve breaks, t is answered once when either
\ side's end there is on the line. Each place is answered once. A line
\ is a point and a direction, as callers hold one: h subtracts the point
\ from each pole before it multiplies, keeping low bits a x + b y = c
\ would round away in c. Rejects nt of another count than k's poles
\ (E-POLE-COUNT), and a line not finite or of a direction of length 0, or
\ a pole whose term of E is not finite (E-LINE).
: CURVE-CROSSINGS ( ^knots ^net r r r r ^VEC:vector<r> -- )
   {: k:^ nt:^ px:r py:r dx:r dy:r v:^ :}
   nt NET-COUNT @ k POLES <> if E-POLE-COUNT throw then
   k nt px py dx dy v
   k KNOTS-DEGREE @ SIDE-BYTES MEM:BYTES-ALLOC-LEN
   [: [type] crossing [: CROSS-SPANS ;] MEM:WITH-RECORD ;] MEM:WITH-BYTES ;

;package
