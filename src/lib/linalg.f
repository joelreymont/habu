\ linalg.f - linear algebra: a dense linear system A x = b in binary64 solved
\ by least squares, with its rank, package LINALG. Of the x that make
\ |A x - b| least it answers the shortest, the residual b - A x, the rank,
\ the equations whose coefficients repeat others', and the unknowns b leaves
\ free.
\ A caller gives PROBLEM! a space of SIZE bytes for m rows and n columns,
\ writes A and b through COEFFICIENT and RHS, which SOLVE leaves as they are,
\ and reads the answer's words after SOLVE. m and n may each be 0 and either
\ the larger, and a row or a column may be 0 throughout.
\ The method is LAPACK's xGELSY: A P = Q R by Householder reflections, the
\ longest remaining column taken at each step. R's first k rows, k the rank,
\ are [R1 R2]; reflections from the right, Z, take R2 away and leave [T 0].
\ Then T y = c, c the first k of Q'b, and x = P Z' [y; 0]. A column's
\ remaining length is brought up to date from the entry its step takes from
\ it, and taken anew from its cells once that has cancelled half its digits
\ (LAPACK Working Note 176).
\ Rank. What remains of a column counts as 0 when it is no longer than its
\ noise. A column a starts with noise 4 max(m, n) 2^-52 |a|, and a step
\ that takes q times the pivot column away makes it hypot(own, q pivot's):
\ rounding the pivot column inherited reaches every column it is taken from.
\ So a column's own size does not matter, nor whether the longer ones are
\ nearly parallel, which one bound for all of A, xGELSY's, gets wrong: with
\ 2^40 between columns it takes short ones for rounding. Measured over
\ 120,000 systems of known rank, sizes 1 to 60, 2^40 between columns or
\ columns parallel to within 2^-20 among them: what should be 0 stayed
\ under 15 2^-52 times what the noise would be with 1 for its 4 max(m, n)
\ 2^-52, a 16th of the bound at that size, and what should not be 0 above
\ 2^-33 times. The 4 leaves room for entries that are themselves rounded.
\ Noise is a column's: a row whose entries are all lost in the noise of
\ their columns does not count, so rows are given in like units.
\ This takes every entry as meant: an unknown whose only coefficient is
\ 6e-17, a cosine that should be 0, counts in the rank, and x is as large as
\ that makes it. A caller whose entries carry errors of their own states a
\ bound: what is no longer than that part of A's longest column counts as 0
\ too. A bound of 0 states none.
\ The rank is read off R's diagonal, not off A's singular values, the least
\ of which can lie below it by a factor of up to about 2^k, as in Kahan's
\ matrices.
\ Of columns nearer to parallel than about 2^-12 whose lengths differ by up to
\ 2^40 the rank still comes out right, but x can then be longer than the
\ shortest by more than rounding explains (570 of the systems made at 2^-13).
\ The equations whose coefficients repeat others' come from the same
\ factoring of the transpose of Q's first k columns, whose rows depend on one
\ another as A's do: they are the rows past the first k in its pivot order.
\ Free unknowns. Z's columns past the rank, in the columns' own order, are
\ a basis of what A takes to 0, so an unknown whose row of them is 0 has one
\ value and any other is free. w is the part in that space of the unknown's
\ unit vector, its own entry the square of w's length. Changing A by E takes
\ from that entry the unknown's row of the matrix that takes b to x, times
\ E w, to first order; so the entry counts as 0 when it is no longer than
\ that row is, times |E w|, E's column being the rounding a column of A
\ starts with, twice what was made 0 of it, and the stated bound's part.
\ Twice, since that remainder alone can be the whole entry and its length
\ is only about right. Measured over 480,000 systems made with a known null
\ space, three in four with 2^40 between columns, three in eight with some
\ parallel to within 2^-10: none of 690,000 unknowns of one value was taken
\ for free. 13 of 14 million free ones were taken for not, each in a system
\ with both; with columns of like size none came within 2^13 of that, but
\ parallel to within 2^-20, 296 of 1.1 million were.
\ A and b are each scaled by the power of 2 that brings the largest entry
\ into [1, 2), so no square overflows; what remains of a column at 2^-400
\ of the longest or less counts as 0, so no square that counts underflows.
\ STORAGE CLASS. CALLER-OWNED: the problem record and its space; the module
\ keeps no state.

require src/lib/error.f
require src/lib/fmath.f
require src/lib/ieee754.f

\ Linear algebra: -10370..-10379, minted here.
-10370 constant E-LINALG-FIRST
-10379 constant E-LINALG-LAST

package LINALG

public

-10370 s" a linear system of fewer than 0 rows or columns, or a space too small for it; give a space of LINALG:SIZE bytes"
   ERROR:CODE E-CAPACITY
-10371 s" a number in a linear system, or the bound for its rank, that is not finite, or an unknown too large for binary64; give finite numbers, and a bound that takes coefficients that are only rounding for 0"
   ERROR:CODE E-NOT-FINITE

private

CAST: >REALS ( ^u8 -- ^r )
CAST: >INDICES ( ^r -- ^n )

\ A matrix, row by row, and its factoring with columns exchanged.
STRUCTURE factor DERIVE addr
   FIELD entries ^r
   FIELD height n
   FIELD width n
   FIELD rank n
   FIELD least r          \ what of a column counts as 0 for its size
   FIELD places ^n        \ the column that stands at a place
   FIELD left ^r          \ the length that remains of a column
   FIELD taken ^r         \ that length when last taken from the cells
   FIELD change ^r        \ what rounding and FORGET make of it
   FIELD noise ^r
   FIELD tau ^r           \ Q's; a reflection is 1 - tau v v', v's head 1
   FIELD turn ^r          \ Z's
   FIELD sum ^r           \ v' times the cells right of v
;STRUCTURE

public

\ PROBLEM! fills one, COEFFICIENT and RHS give it A and b, and SOLVE answers
\ in it.
STRUCTURE problem OPAQUE DERIVE addr
   FIELD rows n
   FIELD columns n
   FIELD matrix ^r
   FIELD rhs ^r
   FIELD solution ^r
   FIELD residual ^r
   FIELD turned ^r        \ Q'b
   FIELD placed ^r        \ x, scaled, in the columns' pivot order
   FIELD by-column factor \ of A
   FIELD by-row factor    \ of the transpose of Q's first k columns
   FIELD chosen bool      \ whether by-row is made (REDUNDANT?)
;STRUCTURE

private

: NTH ( ^r n -- ^r ) cells + ;
: NTH@ ( ^r n -- r ) cells + @ ;

: AT ( ^factor n n -- ^r )
   {: f:^ row:n col:n :}
   f FACTOR-ENTRIES @  row f FACTOR-WIDTH @ * col +  NTH ;

\ s times the n cells at from added to the n at to.
: ADD-TIMES ( ^r ^r r n -- )
   {: to:^ from:^ s:r n:n :}
   n 0 ?do from i NTH@ s to i NTH@ fma to i NTH ! loop ;

: DOT ( ^r ^r n -- r )
   {: a:^ b:^ n:n :}
   0.0 n 0 ?do {: sum:r :} a i NTH@ b i NTH@ sum fma loop ;

: CLEAR ( ^r n -- )
   {: a:^ n:n :}
   n 0 ?do 0.0 a i NTH ! loop ;

\ ---- the factoring

\ The length of column col from row down.
: LENGTH ( ^factor n n -- r )
   {: f:^ row:n col:n :}
   0.0 f FACTOR-HEIGHT @ row ?do
      {: sum:r :} f i col AT @ {: x:r :} x x sum fma
   loop fsqrt ;

: TAKE-LENGTH ( ^factor n n -- )
   {: f:^ row:n col:n :}
   f row col LENGTH {: len:r :}
   len f FACTOR-LEFT @ col NTH !  len f FACTOR-TAKEN @ col NTH ! ;

: ROUNDING ( ^factor -- r )
   {: f:^ :}
   f FACTOR-HEIGHT @ f FACTOR-WIDTH @ max 4 * s>f
   1.0 -52 FMATH:LDEXP f* ;

: START-COLUMNS ( ^factor -- )
   {: f:^ :}
   f ROUNDING {: part:r :}
   f FACTOR-WIDTH @ 0 ?do
      i f FACTOR-PLACES @ i cells + !
      f 0 i TAKE-LENGTH
      f FACTOR-LEFT @ i NTH@ part f* {: noise:r :}
      noise f FACTOR-CHANGE @ i NTH !  noise f FACTOR-NOISE @ i NTH !
   loop ;

\ The place from k on of the longest remaining column, the first of equals.
: LONGEST ( ^factor n -- n )
   {: f:^ k:n :}
   f FACTOR-LEFT @ {: left:^ :}
   k f FACTOR-WIDTH @ k ?do
      {: best:n :} left i NTH@ left best NTH@ f> if i else best then
   loop ;

: FORGET ( ^factor n n -- )
   {: f:^ k:n col:n :}
   f FACTOR-HEIGHT @ k ?do 0.0 f i col AT ! loop
   f FACTOR-LEFT @ col NTH {: left:^ :}
   f FACTOR-CHANGE @ col NTH {: change:^ :}
   left @ 2.0 f* change @ f+ change !  0.0 left ! ;

\ Makes 0 what remains from row k down of each column no longer than its
\ noise or than least: left in R2, it could outweigh a shorter column's
\ part, and x would use it.
: FORGET-NOISE ( ^factor n r -- )
   {: f:^ k:n least:r :}
   f FACTOR-WIDTH @ k ?do
      f FACTOR-LEFT @ i NTH@ {: left:r :}
      left f0= 0=  left f FACTOR-NOISE @ i NTH@ least FMATH:FMAX f<=  and
      if f k i FORGET then
   loop ;

: SWAP-REALS ( ^r ^r -- )
   {: a:^ b:^ :}
   a @ b @ a ! b ! ;

: EXCHANGE ( ^factor n n -- )
   {: f:^ a:n b:n :}
   a b = if exit then
   f FACTOR-HEIGHT @ 0 ?do f i a AT f i b AT SWAP-REALS loop
   f FACTOR-LEFT @ a NTH  f FACTOR-LEFT @ b NTH  SWAP-REALS
   f FACTOR-TAKEN @ a NTH  f FACTOR-TAKEN @ b NTH  SWAP-REALS
   f FACTOR-CHANGE @ a NTH  f FACTOR-CHANGE @ b NTH  SWAP-REALS
   f FACTOR-NOISE @ a NTH  f FACTOR-NOISE @ b NTH  SWAP-REALS
   f FACTOR-PLACES @ a cells + {: p:^ :}
   f FACTOR-PLACES @ b cells + {: q:^ :}
   p @ q @ p ! q ! ;

\ The reflection that takes a vector of a given head, the length of the rest
\ of it given too, to [beta; 0]: beta, tau, and what the rest is times in v.
: REFLECTION ( r r -- r r r )
   {: head:r rest:r :}
   rest f0= if head 0.0 0.0 exit then
   head head f* rest rest f* f+ fsqrt {: len:r :}
   head f0< if len else len fnegate then {: beta:r :}
   beta  beta head f- beta f/  1.0 head beta f- f/ ;

\ Turns column k's cells from row k on into R's entry and v's below it.
: REFLECT-COLUMN ( ^factor n -- )
   {: f:^ k:n :}
   f k k AT @  f k 1+ k LENGTH  REFLECTION {: beta:r tau:r part:r :}
   beta f k k AT !  tau f FACTOR-TAU @ k NTH !
   f FACTOR-HEIGHT @ k 1+ ?do
      f i k AT {: cell:^ :} cell @ part f* cell !
   loop ;

\ Reflection k on the columns right of k.
: REFLECT-CELLS ( ^factor n -- )
   {: f:^ k:n :}
   k 1+ {: from:n :}
   f FACTOR-WIDTH @ from - {: n:n :}
   f FACTOR-SUM @ {: sum:^ :}
   sum n CLEAR
   sum f k from AT 1.0 n ADD-TIMES
   f FACTOR-HEIGHT @ from ?do sum f i from AT f i k AT @ n ADD-TIMES loop
   f FACTOR-TAU @ k NTH@ fnegate {: s:r :}
   f k from AT sum s n ADD-TIMES
   f FACTOR-HEIGHT @ from ?do
      f i from AT sum f i k AT @ s f* n ADD-TIMES
   loop ;

\ Column col's remaining length after step k took the entry in row k from it.
: SHORTEN ( ^factor n n -- )
   {: f:^ k:n col:n :}
   f FACTOR-LEFT @ col NTH {: left:^ :}
   f k col AT @ fabs left @ f/ {: q:r :}
   1.0 q f- 1.0 q f+ f* 0.0 FMATH:FMAX {: part:r :}
   left @ f FACTOR-TAKEN @ col NTH@ f/ {: since:r :}
   part since f* since f*  1.0 -26 FMATH:LDEXP f<= if
      f k 1+ col TAKE-LENGTH
   else
      left @ part fsqrt f* left !
   then ;

\ Column col takes on the noise of the part of column k taken from it.
: ADD-NOISE ( ^factor n n -- )
   {: f:^ k:n col:n :}
   f FACTOR-NOISE @ col NTH {: own:^ :}
   f k col AT @ f k k AT @ f/ f FACTOR-NOISE @ k NTH@ f* {: more:r :}
   own @ own @ f* more more f* f+ fsqrt own ! ;

: STEP ( ^factor n -- )
   {: f:^ k:n :}
   f k REFLECT-COLUMN  f k REFLECT-CELLS
   f FACTOR-WIDTH @ k 1+ ?do
      f FACTOR-LEFT @ i NTH@ f0= 0= if f k i SHORTEN f k i ADD-NOISE then
   loop ;

\ Factors f. bound is the part of its longest column that counts as 0.
: FACTORED ( ^factor r -- )
   {: f:^ bound:r :}
   f START-COLUMNS  0 f FACTOR-RANK !  0.0 f FACTOR-LEAST !
   f FACTOR-WIDTH @ 0= if exit then
   f FACTOR-LEFT @ f 0 LONGEST NTH@
   bound 1.0 -400 FMATH:LDEXP FMATH:FMAX f* {: least:r :}
   least f FACTOR-LEAST !
   f FACTOR-HEIGHT @ f FACTOR-WIDTH @ min 0 ?do
      f i least FORGET-NOISE
      f i LONGEST {: p:n :}
      f FACTOR-LEFT @ p NTH@ f0= if unloop exit then
      f i p EXCHANGE  f i STEP  i 1+ f FACTOR-RANK !
   loop ;

\ Reflection k on a column of its own.
: REFLECT ( ^factor n ^r -- )
   {: f:^ k:n col:^ :}
   col k NTH@  f FACTOR-HEIGHT @ k 1+ ?do
      {: sum:r :} f i k AT @ col i NTH@ sum fma
   loop f FACTOR-TAU @ k NTH@ fnegate f* {: s:r :}
   col k NTH {: head:^ :} head @ s f+ head !
   f FACTOR-HEIGHT @ k 1+ ?do
      f i k AT @ s col i NTH@ fma col i NTH !
   loop ;

\ ---- the trailing part

\ Reflection k of Z, whose v is 1 at k and row k's cells from the rank on,
\ applied to the row of cells at row.
: REFLECT-ROW ( ^factor n ^r -- )
   {: f:^ k:n row:^ :}
   f FACTOR-RANK @ {: r:n :}
   f FACTOR-WIDTH @ r - {: n:n :}
   f k r AT {: v:^ :}
   row k NTH {: head:^ :}
   v row r NTH n DOT head @ f+ f FACTOR-TURN @ k NTH@ fnegate f* {: s:r :}
   head @ s f+ head !
   row r NTH v s n ADD-TIMES ;

\ Reflects row k's cells from the rank on away into its diagonal.
: TURN-ROW ( ^factor n -- )
   {: f:^ k:n :}
   f FACTOR-RANK @ {: r:n :}
   f FACTOR-WIDTH @ r - {: n:n :}
   f k r AT {: v:^ :}
   f k k AT @  v v n DOT fsqrt  REFLECTION {: beta:r tau:r part:r :}
   beta f k k AT !  tau f FACTOR-TURN @ k NTH !
   n 0 ?do v i NTH@ part f* v i NTH ! loop
   k 0 ?do f k f i 0 AT REFLECT-ROW loop ;

\ [R1 R2] turned into [T 0], the last row first.
: TURN-ROWS ( ^factor -- )
   {: f:^ :}
   f FACTOR-RANK @ {: r:n :}
   r 0 ?do f r 1- i - TURN-ROW loop ;

\ The first rank cells of y become those of T's solution for them.
: BACK ( ^factor ^r -- )
   {: f:^ y:^ :}
   f FACTOR-RANK @ {: r:n :}
   r 0 ?do
      r 1- i - {: k:n :}
      y k NTH {: cell:^ :}
      cell @  f k k 1+ AT y k 1+ NTH i DOT  f-  f k k AT @ f/ cell !
   loop ;

\ ---- a problem

: CARVE ( ^r n -- ^r ^r )
   {: at:^ n:n :}
   at at n NTH ;

\ Lays a factor of height by width cells out from at on; answers what follows.
: LAY-FACTOR ( ^r ^factor n n -- ^r )
   {: at:^ f:^ height:n width:n :}
   height f FACTOR-HEIGHT !  width f FACTOR-WIDTH !  0 f FACTOR-RANK !
   at height width * CARVE swap f FACTOR-ENTRIES !
   width CARVE swap >INDICES f FACTOR-PLACES !
   width CARVE swap f FACTOR-LEFT !
   width CARVE swap f FACTOR-TAKEN !
   width CARVE swap f FACTOR-CHANGE !
   width CARVE swap f FACTOR-NOISE !
   width CARVE swap f FACTOR-TAU !
   width CARVE swap f FACTOR-TURN !
   width CARVE swap f FACTOR-SUM ! ;

public

\ How many bytes a problem of m rows and n columns takes.
: SIZE ( n n -- n )
   {: m:n n:n :}
   m n * 2 *  m n min m * +  m 11 * +  n 10 * +  cells ;

\ Makes prob a problem of m rows and n columns, A and b 0, in the caller's
\ space, which holds SIZE bytes or more, is the caller's to keep, and is
\ prob's alone while it is used.
: PROBLEM! ( str n n ^problem -- )
   {: space:str m:n n:n prob:^ :}
   m 0 < n 0 < or if E-CAPACITY throw then
   space STR:LEN m n SIZE < if E-CAPACITY throw then
   m prob PROBLEM-ROWS !  n prob PROBLEM-COLUMNS !
   space STR:DATA >REALS
   m n * CARVE swap prob PROBLEM-MATRIX !
   m CARVE swap prob PROBLEM-RHS !
   n CARVE swap prob PROBLEM-SOLUTION !
   m CARVE swap prob PROBLEM-RESIDUAL !
   m CARVE swap prob PROBLEM-TURNED !
   n CARVE swap prob PROBLEM-PLACED !
   prob PROBLEM-BY-COLUMN m n LAY-FACTOR
   prob PROBLEM-BY-ROW m n min m LAY-FACTOR drop
   prob PROBLEM-MATRIX @ m n * CLEAR  prob PROBLEM-RHS @ m CLEAR ;

\ The cell of A's coefficient in a row and a column, each counted from 0.
: COEFFICIENT ( ^problem n n -- ^r )
   {: prob:^ row:n col:n :}
   prob PROBLEM-MATRIX @  row prob PROBLEM-COLUMNS @ * col +  NTH ;

\ The cell of b's entry in a row.
: RHS ( ^problem n -- ^r ) swap PROBLEM-RHS @ swap NTH ;

private

\ The exponent of the largest of n cells, each finite.
: EXPONENT ( ^r n -- n )
   {: a:^ n:n :}
   0.0 n 0 ?do
      a i NTH@ dup FMATH:FINITE? 0= if E-NOT-FINITE throw then
      fabs FMATH:FMAX
   loop IEEE754:F64>BITS 52 rshift 1023 - ;

\ The n cells at from times 2^e, stored at to.
: SCALED ( ^r ^r n n -- )
   {: from:^ to:^ n:n e:n :}
   n 0 ?do from i NTH@ e FMATH:LDEXP to i NTH ! loop ;

\ Row t of the transpose of Q's first k columns: Q times unit vector t.
: BASIS-ROW ( ^factor ^factor n -- )
   {: f:^ g:^ t:n :}
   g t 0 AT {: row:^ :}
   row g FACTOR-WIDTH @ CLEAR  1.0 row t NTH !
   t 1+ 0 ?do f t i - row REFLECT loop ;

\ Factors that transpose, whose pivot columns are the rows A's rank rests on.
: CHOOSE-ROWS ( ^problem -- )
   {: prob:^ :}
   prob PROBLEM-BY-COLUMN {: f:^ :}
   prob PROBLEM-BY-ROW {: g:^ :}
   f FACTOR-RANK @ g FACTOR-HEIGHT !
   f FACTOR-RANK @ 0 ?do f g i BASIS-ROW loop
   g 0.0 FACTORED  true prob PROBLEM-CHOSEN ! ;

\ Q'b in turned, and the shortest x, in pivot order, in placed.
: PLACE ( ^problem -- )
   {: prob:^ :}
   prob PROBLEM-BY-COLUMN {: f:^ :}
   prob PROBLEM-TURNED @ {: c:^ :}
   prob PROBLEM-PLACED @ {: y:^ :}
   f FACTOR-RANK @ {: r:n :}
   r 0 ?do f i c REFLECT loop
   y prob PROBLEM-COLUMNS @ CLEAR  r 0 ?do c i NTH@ y i NTH ! loop
   f TURN-ROWS  f y BACK
   r 0 ?do f i y REFLECT-ROW loop ;

\ x in the columns' own order, still scaled.
: PUT-BACK ( ^problem -- )
   {: prob:^ :}
   prob PROBLEM-BY-COLUMN FACTOR-PLACES @ {: order:^ :}
   prob PROBLEM-COLUMNS @ 0 ?do
      prob PROBLEM-PLACED @ i NTH@
      prob PROBLEM-SOLUTION @ order i cells + @ NTH !
   loop ;

\ b - A x from A, b and x scaled by 2^ea, 2^eb and 2^(eb - ea).
: MEASURE ( ^problem n n -- )
   {: prob:^ ea:n eb:n :}
   prob PROBLEM-ROWS @ 0 ?do
      prob i RHS @ eb FMATH:LDEXP
      prob PROBLEM-COLUMNS @ 0 ?do
         {: rest:r :}
         prob j i COEFFICIENT @ ea FMATH:LDEXP fnegate
         prob PROBLEM-SOLUTION @ i NTH@ rest fma
      loop
      eb negate FMATH:LDEXP prob PROBLEM-RESIDUAL @ i NTH !
   loop ;

public

\ Solves prob and answers its rank. bound is the part of A's longest column
\ that counts as 0 beside rounding, 0 for none. A number not finite, in A,
\ in b, as the bound or in x, is E-NOT-FINITE, and prob then holds no answer.
: SOLVE ( ^problem r -- n )
   {: prob:^ bound:r :}
   bound FMATH:FINITE? 0= if E-NOT-FINITE throw then
   prob PROBLEM-ROWS @ {: m:n :}
   prob PROBLEM-COLUMNS @ {: n:n :}
   prob PROBLEM-MATRIX @ m n * EXPONENT negate {: ea:n :}
   prob PROBLEM-RHS @ m EXPONENT negate {: eb:n :}
   prob PROBLEM-BY-COLUMN {: f:^ :}
   prob PROBLEM-MATRIX @ f FACTOR-ENTRIES @ m n * ea SCALED
   prob PROBLEM-RHS @ prob PROBLEM-TURNED @ m eb SCALED
   f bound FACTORED
   false prob PROBLEM-CHOSEN !  prob PLACE  prob PUT-BACK
   prob ea eb MEASURE
   prob PROBLEM-SOLUTION @ dup n ea eb - SCALED
   prob PROBLEM-SOLUTION @ n EXPONENT drop
   f FACTOR-RANK @ ;

\ After SOLVE: x's entry for a column.
: SOLUTION ( ^problem n -- r ) swap PROBLEM-SOLUTION @ swap NTH@ ;

\ After SOLVE: b - A x in a row.
: RESIDUAL ( ^problem n -- r ) swap PROBLEM-RESIDUAL @ swap NTH@ ;

private

\ The place at which a column stands in f's pivot order.
: PLACE-OF ( ^factor n -- n )
   {: f:^ col:n :}
   0 begin f FACTOR-PLACES @ over cells + @ col <> while 1+ repeat ;

public

\ After SOLVE: whether the coefficients of the equation in a row only repeat
\ what the others' say. As many equations as the rank are not redundant, and
\ they alone have that rank, so all the redundant ones can be left out at
\ once without changing it. A redundant one's right side may still contradict
\ the others: RESIDUAL is then more than rounding in some row, not always in
\ its own. Which of those that could stand in for one another is redundant
\ follows the factoring's pivot order, not the order they stand in, and
\ between equals rounding decides. The first asked for factors to choose
\ them all.
: REDUNDANT? ( ^problem n -- bool )
   {: prob:^ row:n :}
   prob PROBLEM-CHOSEN @ 0= if prob CHOOSE-ROWS then
   prob PROBLEM-BY-ROW row PLACE-OF
   prob PROBLEM-BY-COLUMN FACTOR-RANK @ >= ;

private

\ The first rank cells of y become those of T's transpose's solution for them.
: BACK-ACROSS ( ^factor ^r -- )
   {: f:^ y:^ :}
   f FACTOR-RANK @ {: r:n :}
   r 0 ?do
      y i NTH@ f i i AT @ f/ {: x:r :}
      x y i NTH !
      y i 1+ NTH  f i i 1+ AT  x fnegate  r i 1+ -  ADD-TIMES
   loop ;

: SQUARED ( ^r n -- r ) {: a:^ n:n :} a a n DOT ;

\ |E w|, w's cells in the columns' pivot order.
: DOUBT ( ^factor ^r -- r )
   {: f:^ w:^ :}
   0.0 f FACTOR-WIDTH @ 0 ?do
      {: sum:r :}
      f FACTOR-CHANGE @ i NTH@ f FACTOR-LEAST @ f+ w i NTH@ f* {: part:r :}
      part part sum fma
   loop fsqrt ;

public

\ After SOLVE: whether the unknown of a column is free, so that x's of the
\ same residual give it different values. SOLVE's other answers stay.
: FREE? ( ^problem n -- bool )
   {: prob:^ col:n :}
   prob PROBLEM-BY-COLUMN {: f:^ :}
   prob PROBLEM-PLACED @ {: w:^ :}
   f FACTOR-RANK @ f FACTOR-WIDTH @ {: r:n n:n :}
   f col PLACE-OF {: p:n :}
   w n CLEAR  1.0 w p NTH !
   r 0 ?do f r 1- i - w REFLECT-ROW loop
   f w BACK-ACROSS  w r SQUARED fsqrt {: reach:r :}
   w r NTH n r - SQUARED {: own:r :}
   w r CLEAR  r 0 ?do f i w REFLECT-ROW loop
   own  reach f w DOUBT f*  f> ;

;package
