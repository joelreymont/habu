\ linalg-test.f - least squares with rank, against exact answers and against
\ the identities that define the answer.
\ Small integer systems whose answers are integers or rationals: more rows
\ than columns, fewer, as many, ranks from 0 to full, rows and columns of 0,
\ no rows, no columns, two parallel columns beside a far shorter one. Two
\ nearly equal rows on either side of the rank's bound, by rounding and as
\ stated. A system scaled by powers of 2 to binary64's ends answers the same
\ bits, scaled. Then 2,000 random systems up to 60 by 60 with a rank made,
\ 2^-20 to 2^20 between columns, one in two with columns parallel to within
\ 2^-10: each entry is exact, so the rank and the vectors A takes to 0 are
\ too. For each the rank is the made one; the free unknowns are those some
\ vector A takes to 0 reaches; the rows that are not redundant are as many as
\ the rank, and alone have it again; the residual is b - A x; and A'r and x's
\ product with each vector A takes to 0 are 0, each within the bound at
\ WITHIN. 2,000 sparse ones for the rank and the free unknowns. Each rejection
\ by its code.
require src/lib/test/assert.f
require src/lib/linalg.f
require src/lib/fmath.f
require src/lib/ieee754.f
require src/lib/property.f
require src/lib/span.f

package LINALG-TEST

using LINALG

60 constant MOST
MOST MOST * constant ENTRIES

10 constant PAIR-BITS

MOST MOST SIZE 1 cells / constant SPACE-CELLS
SPACE-CELLS SPAN-CELLS: SPACE-S
SPACE-CELLS SPAN-CELLS: SPACE-W
TYPED-VARIABLE S LINALG:problem
\ The transpose of S's problem, or its rows that are not redundant alone.
TYPED-VARIABLE W LINALG:problem

: NEW-S ( n n -- ) {: m:n n:n :} SPACE-S SPAN:BYTES SPAN:$ m n S PROBLEM! ;
: NEW-W ( n n -- ) {: m:n n:n :} SPACE-W SPAN:BYTES SPAN:$ m n W PROBLEM! ;

\ Whether got lies within tol of want.
: NEAR ( r r r -- )
   {: got:r want:r tol:r :}
   got want f- fabs tol f<= TTRUE ;

\ ---- exact answers

\ m n rank d, then A, b, d x and d r: d the denominator of x and r.
create LINE-FIT  3 , 2 , 2 , 1 ,
   1 , 0 ,  1 , 1 ,  1 , 2 ,   6 , 0 , 0 ,   5 , -3 ,   1 , -2 , 1 ,
create WIDE  2 , 3 , 2 , 1 ,
   1 , 1 , 0 ,  0 , 1 , 1 ,   1 , 5 ,   -1 , 2 , 3 ,   0 , 0 ,
create SHORT-OF-RANK  3 , 3 , 2 , 12 ,
   1 , 2 , 3 ,  4 , 5 , 6 ,  7 , 8 , 9 ,   1 , 2 , 4 ,
   3 , 2 , 1 ,   2 , -4 , 2 ,
create CONFLICT  2 , 2 , 1 , 1 ,
   1 , 1 ,  1 , 1 ,   1 , 3 ,   1 , 1 ,   -1 , 1 ,
create ZEROS-IN  4 , 4 , 2 , 3 ,
   1 , 0 , 0 , 1 ,  0 , 1 , 0 , 1 ,  1 , 1 , 0 , 2 ,  0 , 0 , 0 , 0 ,
   1 , 2 , 6 , 5 ,   1 , 4 , 0 , 5 ,   -3 , -3 , 3 , 15 ,
create SQUARE  3 , 3 , 3 , 4 ,
   2 , -1 , 0 ,  -1 , 2 , -1 ,  0 , -1 , 2 ,   1 , 0 , 0 ,
   3 , 2 , 1 ,   0 , 0 , 0 ,
\ Two columns in the ratio 3 to 7 beside one 2^40 times shorter, which alone
\ reaches b: what rounding leaves of the second is not to be used for it.
: LONG ( n -- n ) 40 lshift ;
create PARALLEL  3 , 3 , 2 , 1 ,
   3 LONG , 7 LONG , 0 ,  6 LONG , 14 LONG , 1 ,  3 LONG , 7 LONG , 0 ,
   0 , 5 , 0 ,   0 , 0 , 5 ,   0 , 0 , 0 ,
create SINGLE  1 , 1 , 1 , 3 ,  3 ,  2 ,  2 ,  0 ,
create NOUGHT  2 , 3 , 0 , 1 ,
   0 , 0 , 0 ,  0 , 0 , 0 ,   4 , 5 ,   0 , 0 , 0 ,   4 , 5 ,
create NO-ROWS  0 , 2 , 0 , 1 ,  0 , 0 ,
create NO-COLUMNS  2 , 0 , 0 , 1 ,  4 , 5 ,  4 , 5 ,
create NOTHING  0 , 0 , 0 , 1 ,

: WORD@ ( ^n n -- n ) cells + @ ;

\ S made from a table, A times 2^ea and b times 2^eb; what follows b.
: LOAD ( ^n n n -- ^n )
   {: t:^ ea:n eb:n :}
   t 0 WORD@ t 1 WORD@ {: m:n n:n :}
   m n NEW-S
   m 0 ?do n 0 ?do
      t 4 j n * + i + WORD@ s>f ea FMATH:LDEXP S j i COEFFICIENT !
   loop loop
   m 0 ?do t 4 m n * + i + WORD@ s>f eb FMATH:LDEXP S i RHS ! loop
   t 4 m n * + m + cells + ;

: EXACT ( ^n str -- )
   T-LABEL {: t:^ :}
   t 0 0 LOAD {: want:^ :}
   t 1 WORD@ t 3 WORD@ s>f {: n:n d:r :}
   S 0.0 SOLVE t 2 WORD@ T=
   n 0 ?do
      S i SOLUTION want i WORD@ s>f d f/ 1.0 -48 FMATH:LDEXP NEAR
   loop
   t 0 WORD@ 0 ?do
      S i RESIDUAL want n i + WORD@ s>f d f/ 1.0 -48 FMATH:LDEXP NEAR
   loop ;

: EXACTS ( -- )
   LINE-FIT s" a line through three points" EXACT
   WIDE s" fewer rows than columns" EXACT
   SHORT-OF-RANK s" rank 2 of 3" EXACT
   CONFLICT s" two rows in conflict" EXACT
   ZEROS-IN s" a row and a column of 0" EXACT
   SQUARE s" a square system" EXACT
   PARALLEL s" two parallel columns and a short one" EXACT
   SINGLE s" one unknown" EXACT
   NOUGHT s" all 0" EXACT
   NO-ROWS s" no rows" EXACT
   NO-COLUMNS s" no columns" EXACT
   NOTHING s" no rows and no columns" EXACT ;

\ How many of S's m rows are not redundant.
: KEPT ( n -- n )
   {: m:n :}
   0 m 0 ?do S i REDUNDANT? 0= if 1+ then loop ;

\ Of ZEROS-IN's rows the third is the sum of the first two and the fourth
\ is 0; CONFLICT's two have equal coefficients and right sides that differ.
: NAMED ( -- )
   s" the equations whose coefficients repeat others'" T-LABEL
   ZEROS-IN 0 0 LOAD drop  S 0.0 SOLVE drop
   S 3 REDUNDANT? TTRUE  4 KEPT 2 T=
   CONFLICT 0 0 LOAD drop  S 0.0 SOLVE drop  2 KEPT 1 T=
   \ Solved again with other coefficients, the rows are ordered anew.
   2 1 NEW-S  1.0 S 0 0 COEFFICIENT !  S 0.0 SOLVE drop
   S 1 REDUNDANT? TTRUE
   0.0 S 0 0 COEFFICIENT !  1.0 S 1 0 COEFFICIENT !  S 0.0 SOLVE drop
   S 0 REDUNDANT? TTRUE ;

\ The free unknowns, an unknown in each bit.
: FREE-BITS ( n -- n )
   {: n:n :}
   0 n 0 ?do S i FREE? if 1 i lshift or then loop ;

: FREED-OF ( ^n n -- )
   {: t:^ want:n :}
   t 0 0 LOAD drop  S 0.0 SOLVE drop
   t 1 WORD@ FREE-BITS want T= ;

\ The second unknown moves 2^-40 for the first's 1, but it moves.
create LOPSIDED  1 , 2 , 1 , 1 ,  1 , 1 LONG ,  0 ,
\ The first row alone settles the first unknown, though its column is nearly
\ all in the second row, which three free ones share.
create SETTLED  3 , 4 , 3 , 1 ,
   1 , 0 , 0 , 0 ,  1024 , 128 , 4 , 0 ,  0 , 65536 , 0 , 16384 ,
   0 , 0 , 0 ,

\ The second unknown moves 2^-31 for the others' 1, by one entry of 2^-30:
\ free, but not under a stated bound of 2^-20, by which that entry may be 0.
\ No column is made 0 under it.
: BESIDE-ROUNDING ( r -- )
   {: bound:r :}
   2 3 NEW-S
   1.0 S 0 0 COEFFICIENT !  1.0 S 0 2 COEFFICIENT !
   2.0 S 1 1 COEFFICIENT !  1.0 -30 FMATH:LDEXP S 1 2 COEFFICIENT !
   S bound SOLVE 2 T= ;

: FREES ( -- )
   s" the free unknowns" T-LABEL
   LINE-FIT 0 FREED-OF  WIDE 7 FREED-OF  SHORT-OF-RANK 7 FREED-OF
   ZEROS-IN 15 FREED-OF  PARALLEL 3 FREED-OF  NOUGHT 7 FREED-OF
   NO-ROWS 3 FREED-OF  NO-COLUMNS 0 FREED-OF  LOPSIDED 3 FREED-OF
   SETTLED 14 FREED-OF
   0.0 BESIDE-ROUNDING 3 FREE-BITS 7 T=
   1.0 -20 FMATH:LDEXP BESIDE-ROUNDING 3 FREE-BITS 5 T= ;

\ The rank of rows 1 1 and 1 1 + 2^e under a bound.
: TWIN-RANK ( n r -- n )
   {: e:n bound:r :}
   2 2 NEW-S
   1.0 S 0 0 COEFFICIENT !  1.0 S 0 1 COEFFICIENT !
   1.0 S 1 0 COEFFICIENT !  1.0 1.0 e FMATH:LDEXP f+ S 1 1 COEFFICIENT !
   S bound SOLVE ;

\ What remains of a column is 2^e/sqrt 2, and the columns are sqrt 2 long:
\ a stated bound is met at 2 bound, and rounding's 8 2^-52, once the two
\ columns' noise is joined, at 16 sqrt 2 2^-52.
: TWINS ( -- )
   s" two nearly equal rows" T-LABEL
   -47 0.0 TWIN-RANK 2 T=  -48 0.0 TWIN-RANK 1 T=
   1.0 -20 FMATH:LDEXP {: bound:r :}
   -18 bound TWIN-RANK 2 T=  -20 bound TWIN-RANK 1 T= ;

: SAME ( r r -- ) IEEE754:F64>BITS swap IEEE754:F64>BITS swap T= ;

3 TYPED-BUFFER PLAIN r

: SCALED-BY ( n n -- )
   {: ea:n eb:n :}
   SHORT-OF-RANK ea eb LOAD drop
   S 0.0 SOLVE 2 T=
   3 0 ?do S i SOLUTION i PLAIN @ eb ea - FMATH:LDEXP SAME loop ;

: SCALES ( -- )
   s" binary64's ends" T-LABEL
   SHORT-OF-RANK 0 0 LOAD drop  S 0.0 SOLVE drop
   3 0 ?do S i SOLUTION i PLAIN ! loop
   -1070 -1060 SCALED-BY  1020 1021 SCALED-BY  600 -300 SCALED-BY ;

\ ---- random systems

ENTRIES TYPED-BUFFER A r
MOST TYPED-BUFFER B r
MOST TYPED-BUFFER X r
MOST TYPED-BUFFER NULL-VECTOR r
MOST TYPED-BUFFER ROW-PLACE n
MOST TYPED-BUFFER COLUMN-PLACE n
MOST TYPED-BUFFER SHIFT n
\ A before its columns are scaled and its rows and columns shuffled is L U,
\ L of m by rank and U of rank by n, each with the unit matrix first.
ENTRIES TYPED-BUFFER L n
ENTRIES TYPED-BUFFER U n
variable M#
variable N#
variable RANK#
variable PAIRED
variable SPARSE
TYPED-VARIABLE WORST r

: A-AT ( n n -- ^r ) swap MOST * + A ;
: L-AT ( n n -- ^n ) swap MOST * + L ;
: U-AT ( n n -- ^n ) swap MOST * + U ;

: SHUFFLE ( [ n -- ^n ] n -- )
   {: at n:n :}
   n 0 ?do i i at execute ! loop
   n 0 ?do
      i n 1- PROP:BETWEEN at execute  i at execute {: p:^ q:^ :}
      p @ q @ p ! q !
   loop ;

\ Row or column k of a factor: the unit one, else drawn from -3 to 3, five
\ in six of a sparse one 0, so that some unknowns have one value.
: DRAW-FACTOR ( n n -- n )
   {: k:n unit:n :}
   k RANK# @ < if k unit = if 1 else 0 then exit then
   SPARSE @ 0<> if 0 5 PROP:BETWEEN 0<> if 0 exit then then
   -3 3 PROP:BETWEEN ;

\ L U's entry.
: PRODUCT ( n n -- n )
   {: row:n col:n :}
   0 RANK# @ 0 ?do row i L-AT @ i col U-AT @ * + loop ;

\ Whether column col has 2^PAIR-BITS times the one before it added.
: PAIRED? ( n -- bool ) 1 and 0<> PAIRED @ 0<> and ;

: UNSCALED ( n n -- n )
   {: row:n col:n :}
   row col PRODUCT
   col PAIRED? if row col 1- PRODUCT PAIR-BITS lshift + then ;

: DRAW ( -- )
   1 MOST PROP:BETWEEN M# !  1 MOST PROP:BETWEEN N# !
   0 M# @ N# @ min PROP:BETWEEN RANK# !  0 1 PROP:BETWEEN PAIRED !
   [: ROW-PLACE ;] M# @ SHUFFLE  [: COLUMN-PLACE ;] N# @ SHUFFLE
   N# @ 0 ?do
      SPARSE @ 0= if -20 20 PROP:BETWEEN else 0 then i SHIFT !
   loop
   M# @ 0 ?do RANK# @ 0 ?do j i DRAW-FACTOR j i L-AT ! loop loop
   N# @ 0 ?do RANK# @ 0 ?do j i DRAW-FACTOR i j U-AT ! loop loop
   M# @ 0 ?do N# @ 0 ?do
      j i UNSCALED s>f i SHIFT @ FMATH:LDEXP
      j ROW-PLACE @ i COLUMN-PLACE @ A-AT !
   loop loop
   M# @ 0 ?do -9 9 PROP:BETWEEN s>f i B ! loop ;

\ got against its bound, max(m, n) 2^-52 times what its terms add up to.
\ Backward stable steps make the answer that of a matrix whose columns are
\ each within such a part of A's, so a_j . r is off by |a_j| (|r| + sum
\ |a_l| |x_l|) of them, and z . x, x being A'w, by |w| sum |a_l| |z_l|.
: WITHIN ( r r -- )
   {: got:r terms:r :}
   got f0= if exit then
   M# @ N# @ max s>f -52 FMATH:LDEXP terms f* {: bound:r :}
   got fabs bound f/ WORST @ FMATH:FMAX WORST ! ;

: COLUMN-LENGTH ( n -- r )
   {: col:n :}
   0.0 M# @ 0 ?do {: sum:r :} i col A-AT @ {: a:r :} a a sum fma loop fsqrt ;

: FILL-S ( -- )
   M# @ N# @ NEW-S
   M# @ 0 ?do i B @ S i RHS !
      N# @ 0 ?do j i A-AT @ S j i COEFFICIENT ! loop loop ;

\ x's entry for column col before the shuffle, times the column's scale.
: X-SCALED ( n -- r )
   {: col:n :}
   col COLUMN-PLACE @ X @ col SHIFT @ negate FMATH:LDEXP ;

\ L U transposed, its unpaired columns the rows: its answer w has A'w = x
\ for a right side that undoes A's scales and pairs in x.
: FILL-TRANSPOSE ( -- )
   N# @ M# @ NEW-W
   N# @ 0 ?do
      i X-SCALED
      i PAIRED? if i 1- X-SCALED PAIR-BITS FMATH:LDEXP f- then W i RHS !
      M# @ 0 ?do i j PRODUCT s>f W j i COEFFICIENT ! loop
   loop ;

\ sum |a_l| |x_l|
: REACH ( -- r )
   0.0 N# @ 0 ?do i COLUMN-LENGTH i X @ fabs f* f+ loop ;

: B-LENGTH ( -- r )
   0.0 M# @ 0 ?do {: sum:r :} i B @ {: b:r :} b b sum fma loop fsqrt ;

: RESIDUALS ( r -- )
   {: terms:r :}
   M# @ 0 ?do
      i B @ N# @ 0 ?do {: rest:r :} j i A-AT @ fnegate i X @ rest fma loop
      S i RESIDUAL f- terms WITHIN
   loop ;

: SQUARE-TO-COLUMNS ( r -- )
   {: terms:r :}
   N# @ 0 ?do
      0.0 M# @ 0 ?do {: sum:r :} i j A-AT @ S i RESIDUAL sum fma loop
      i COLUMN-LENGTH terms f* WITHIN
   loop ;

: PUT-NULL ( r n -- )
   {: z:r col:n :}
   z col SHIFT @ negate FMATH:LDEXP  col COLUMN-PLACE @ NULL-VECTOR ! ;

\ Entry k of the vector U takes to 0 that has 1 at col, col past the rank.
: NULL-ENTRY ( n n -- n )
   {: k:n col:n :}
   k col = if 1 exit then
   k RANK# @ < if k col U-AT @ negate else 0 then ;

\ The same of the vector L U with its pairs takes to 0.
: PAIR-ENTRY ( n n -- n )
   {: k:n col:n :}
   k col NULL-ENTRY
   k 1+ PAIRED? k 1+ N# @ < and if
      k 1+ col NULL-ENTRY PAIR-BITS lshift -
   then ;

: NULL! ( n -- )
   {: col:n :}
   N# @ 0 ?do i col PAIR-ENTRY s>f i PUT-NULL loop ;

\ Whether some vector A takes to 0 reaches column col before the shuffle.
: REACHED? ( n -- bool )
   {: col:n :}
   false N# @ RANK# @ ?do col i PAIR-ENTRY 0<> or loop ;

: FREE-ONES ( -- )
   N# @ 0 ?do
      S i COLUMN-PLACE @ FREE? i REACHED? xor 0= TTRUE
   loop ;

: W-LENGTH ( -- r )
   0.0 M# @ 0 ?do {: sum:r :} W i SOLUTION {: w:r :} w w sum fma loop fsqrt ;

: SQUARE-TO-NULL ( -- )
   W-LENGTH {: w:r :}
   N# @ RANK# @ ?do
      i NULL!
      0.0 0.0 N# @ 0 ?do
         {: dot:r terms:r :}
         i NULL-VECTOR @ {: z:r :}
         z i X @ dot fma
         terms  i COLUMN-LENGTH w f*  i X @ fabs f+  z fabs f*  f+
      loop WITHIN
   loop ;

\ The rows that are not redundant, each laid in W at its own place, the
\ others' left 0.
: LAY-KEPT ( -- )
   M# @ N# @ NEW-W
   M# @ 0 ?do
      S i REDUNDANT? 0= if
         N# @ 0 ?do j i A-AT @ W j i COEFFICIENT ! loop
      then
   loop ;

: KEEPS-RANK ( -- )
   M# @ KEPT RANK# @ T=
   LAY-KEPT  W 0.0 SOLVE RANK# @ T= ;

: RANDOM ( -- )
   DRAW FILL-S
   S 0.0 SOLVE RANK# @ T=
   N# @ 0 ?do S i SOLUTION i X ! loop
   FREE-ONES
   REACH B-LENGTH f+ {: terms:r :}
   terms RESIDUALS  terms SQUARE-TO-COLUMNS
   FILL-TRANSPOSE  W 0.0 SOLVE RANK# @ T=
   SQUARE-TO-NULL  KEEPS-RANK ;

: RANDOMS ( -- )
   s" random systems" T-LABEL
   20261230 PROP:SEED!  0.0 WORST !  0 SPARSE !
   2000 0 ?do RANDOM loop
   WORST @ 1.0 f<= TTRUE ;

\ Sparse ones, where about one unknown in 17 has one value beside free ones.
\ Their columns are of like size: with 2^40 between them a free unknown can
\ be lost in rounding (linalg.f, Free unknowns). The seed is one whose systems
\ need both FORGET's part and the bound entries of w.
: SPARSES ( -- )
   s" random sparse systems" T-LABEL
   7 PROP:SEED!  1 SPARSE !
   2000 0 ?do DRAW FILL-S  S 0.0 SOLVE RANK# @ T=  FREE-ONES loop ;

\ ---- rejections

: INF ( -- r ) $7FF0000000000000 IEEE754:BITS>F64 ;
: NAN ( -- r ) $7FF8000000000000 IEEE754:BITS>F64 ;

: REJECTIONS ( -- )
   s" rejections" T-LABEL
   [: SPACE-S SPAN:BYTES SPAN:$ -1 2 S PROBLEM! ;] E-CAPACITY TTHROWSQ
   [: SPACE-S SPAN:BYTES 3 2 SIZE 1- SPAN:TAKE SPAN:$ 3 2 S PROBLEM! ;]
   E-CAPACITY TTHROWSQ
   LINE-FIT 0 0 LOAD drop
   [: S NAN SOLVE drop ;] E-NOT-FINITE TTHROWSQ
   NAN S 2 1 COEFFICIENT !  [: S 0.0 SOLVE drop ;] E-NOT-FINITE TTHROWSQ
   LINE-FIT 0 0 LOAD drop
   INF fnegate S 1 RHS !  [: S 0.0 SOLVE drop ;] E-NOT-FINITE TTHROWSQ
   LINE-FIT -600 600 LOAD drop
   [: S 0.0 SOLVE drop ;] E-NOT-FINITE TTHROWSQ ;

public

: RUN ( -- )
   T-RESET EXACTS NAMED FREES TWINS SCALES RANDOMS SPARSES REJECTIONS T-REPORT ;

;package

LINALG-TEST:RUN
