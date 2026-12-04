\ Observable exact basis maps, final rounding, and the answers
\ to nonfinite inputs. SCALE3 is checked against exact rationals: the
\ frame is 2^a times an integer matrix M, entries in
\ [-8, 8], with origin O*2^k; p is P*2^k and s is S*2^js,
\ |O| and |P| below 2^20, |S| <= 16, js in [-8, 8]. With
\ W = M diag(S) adj(M) (P - O), coordinate i is
\ (O_i det M + W_i 2^js) / det M times 2^k, numerator and
\ denominator integers below 2^53, so one IEEE division
\ rounds it once. A singular M answers three NaNs. Every case
\ starts from scratch full of set bits.
require src/lib/test/assert.f
require src/lib/fmath-basis.f
require src/lib/ieee754.f
require src/lib/property.f

package FBASIS-TEST

12 SPAN-CELLS: FRAME
FBASIS:WORK-CELLS SPAN-CELLS: WORK

: SET ( r n -- )
   {: x:r idx:n :}
   x IEEE754:F64>BITS FRAME idx SPAN:CELL! ;
: BITS ( n -- r ) IEEE754:BITS>F64 ;

: IDENTITY ( -- )
   1.0 0 SET 0.0 1 SET 0.0 2 SET 0.0 3 SET
   0.0 4 SET 1.0 5 SET 0.0 6 SET 0.0 7 SET
   0.0 8 SET 0.0 9 SET 1.0 10 SET 0.0 11 SET ;

: TINY-AND-PIVOT ( -- )
   IDENTITY
   $4386345785D8A000 BITS 10.0 0.0 FRAME
   $3C670EF54646D497 BITS 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $4024000000000000 T=
   IEEE754:F64>BITS $4000000000000000 T=
   $4376345785D8A000 BITS 7 SET
   2.0 10.0 0.0 FRAME 2.0 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $4024000000000000 T=
   IEEE754:F64>BITS $4010000000000000 T= ;

\ Scratch left full of set bits gives the same result.
: ROTATED-AXIS ( -- )
   FBASIS:WORK-CELLS 0 ?do -1 WORK i SPAN:CELL! loop
   $3FE3333333333333 BITS 0 SET
   $BFE999999999999A BITS 1 SET
   0.0 2 SET 0.0 3 SET
   $3FE999999999999A BITS 4 SET
   $3FE3333333333333 BITS 5 SET
   0.0 6 SET 0.0 7 SET
   0.0 8 SET 0.0 9 SET 1.0 10 SET 0.0 11 SET
   $3FE3333333333333 BITS $3FE999999999999A BITS 0.0 FRAME
   $3C670EF54646D497 BITS 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $3C62725DD1D243AC T=
   IEEE754:F64>BITS $3C5BAB8CBABB6582 T=
   $BFE999999999999A BITS $3FE3333333333333 BITS 0.0 FRAME
   $3C670EF54646D497 BITS 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $3FE3333333333333 T=
   IEEE754:F64>BITS $BFE999999999999A T= ;

: UNDERFLOW-RECOVERY ( -- )
   1.0 0 SET $96687E92154EF7AC BITS 1 SET 0.0 2 SET 0.0 3 SET
   $16687E92154EF7AC BITS 4 SET 1.0 5 SET 0.0 6 SET 0.0 7 SET
   0.0 8 SET 0.0 9 SET 1.0 10 SET 0.0 11 SET
   0.0 $16687E92154EF7AC BITS 0.0 FRAME
   $6974E718D7D7625A BITS 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $16687E92154EF7AC T=
   IEEE754:F64>BITS $16687E92154EF7AC T= ;

: SUBNORMAL-TIE ( -- )
   IDENTITY
   $0000000000000001 BITS 0.0 0.0 FRAME
   0.5 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS 0 T=
   $0000000000000001 BITS 0.0 0.0 FRAME
   1.5 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS 2 T= ;

create MAT 9 cells allot
create ORIGIN 3 cells allot
create POINT 3 cells allot
create FACTOR 3 cells allot
create ADJ 9 cells allot
create VV 3 cells allot
create WV 3 cells allot
create INPUT 6 cells allot
variable DET
variable SHIFT
variable UNIT
TYPED-VARIABLE SCALE-RUN PROP:config

: M@ ( n n -- n ) swap 3 * + cells MAT + @ ;
: O@ ( n -- n ) cells ORIGIN + @ ;
: P@ ( n -- n ) cells POINT + @ ;
: S@ ( n -- n ) cells FACTOR + @ ;
: ADJ@ ( n n -- n ) swap 3 * + cells ADJ + @ ;
: V@ ( n -- n ) cells VV + @ ;
: W@ ( n -- n ) cells WV + @ ;
: IN ( n -- r ) cells INPUT + @ BITS ;
: POW2 ( n -- r ) {: k:n :}
   k -1022 < if
      1 k 1074 + lshift
   else
      k 1023 + 52 lshift
   then BITS ;
: SCALED ( n n -- r ) {: v:n k:n :} v s>f k POW2 f* ;
: SMALL ( n -- n )
   1+ PROP:RND%  2 PROP:RND% 0<> if negate then ;
: WIDE ( -- n )
   1 21 PROP:RND% lshift PROP:RND%
   2 PROP:RND% 0<> if negate then ;
: CALL ( -- r r r )
   0 IN 1 IN 2 IN FRAME 3 IN 4 IN 5 IN WORK FBASIS:SCALE3 ;

: DETERMINANT ( -- n )
   0 0 M@  1 1 M@ 2 2 M@ *  1 2 M@ 2 1 M@ * -  *
   0 1 M@  1 0 M@ 2 2 M@ *  1 2 M@ 2 0 M@ * -  * -
   0 2 M@  1 0 M@ 2 1 M@ *  1 1 M@ 2 0 M@ * -  * + ;

\ adj(M)[r][c] by the cyclic cofactor formula.
: ADJUGATE ( -- )
   3 0 ?do 3 0 ?do
      j {: r:n :} i {: c:n :}
      c 1+ 3 mod r 1+ 3 mod M@
      c 2 + 3 mod r 2 + 3 mod M@ *
      c 1+ 3 mod r 2 + 3 mod M@
      c 2 + 3 mod r 1+ 3 mod M@ * -
      r 3 * c + cells ADJ + !
   loop loop ;

\ W = M diag(S) adj(M) (P - O).
: MAP ( -- )
   ADJUGATE
   3 0 ?do
      0  3 0 ?do  j i ADJ@  i P@ i O@ -  * +  loop
      i S@ *  i cells VV + !
   loop
   3 0 ?do
      0  3 0 ?do  j i M@ i V@ * +  loop  i cells WV + !
   loop ;

: WANT ( n -- r ) {: i:n :}
   i O@ DET @ * {: od:n :}
   SHIFT @ 0< if
      od SHIFT @ negate lshift  i W@ +
      DET @ SHIFT @ negate lshift
   else
      i W@ SHIFT @ lshift  od +  DET @
   then {: x:n y:n :}
   x s>f y s>f f/  UNIT @ POW2 f* ;

: DRAW ( -- )
   -1074 1019 PROP:BETWEEN {: a:n :}
   -1000 960 PROP:BETWEEN UNIT !
   8 SMALL SHIFT !
   9 0 ?do 8 SMALL i cells MAT + ! loop
   3 0 ?do
      WIDE i cells ORIGIN + !  WIDE i cells POINT + !
      16 SMALL i cells FACTOR + !
   loop
   s" a " a PROP:NOTE-N  s" unit " UNIT @ PROP:NOTE-N
   s" shift " SHIFT @ PROP:NOTE-N
   3 0 ?do 3 0 ?do s" m " j i M@ PROP:NOTE-N loop loop
   3 0 ?do
      s" o " i O@ PROP:NOTE-N  s" p " i P@ PROP:NOTE-N
      s" s " i S@ PROP:NOTE-N
   loop
   3 0 ?do
      3 0 ?do j i M@ a SCALED  j 4 * i + SET loop
      i O@ UNIT @ SCALED  i 4 * 3 + SET
      i P@ UNIT @ SCALED IEEE754:F64>BITS  i cells INPUT + !
      i S@ SHIFT @ SCALED IEEE754:F64>BITS
      i 3 + cells INPUT + !
   loop
   FBASIS:WORK-CELLS 0 ?do -1 WORK i SPAN:CELL! loop ;

: NAN3? ( r r r -- bool ) {: x:r y:r z:r :}
   x x f= 0=  y y f= 0= and  z z f= 0= and ;

: SCALE-OK? ( -- bool )
   DRAW DETERMINANT DET !
   DET @ 0= if CALL NAN3? exit then
   MAP CALL {: x:r y:r z:r :}
   x 0 WANT f=  y 1 WANT f= and  z 2 WANT f= and ;

: SCALE-PROPERTY ( -- )
   500 SCALE-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED SCALE-RUN PROP-CONFIG:SEED !
   SCALE-RUN [: SCALE-OK? ;] PROP:CHECK TTRUE ;

\ A nonfinite frame entry or point answers three NaNs, and so does a singular
\ frame.
: NONFINITE ( -- )
   IDENTITY $7FF0000000000000 BITS 0 SET
   1.0 2.0 3.0 FRAME 2.0 1.0 1.0 WORK FBASIS:SCALE3 NAN3? TTRUE
   IDENTITY
   0.0 0.0 f/ 2.0 3.0 FRAME 2.0 1.0 1.0 WORK FBASIS:SCALE3 NAN3? TTRUE
   IDENTITY 0.0 10 SET
   1.0 2.0 3.0 FRAME 2.0 1.0 1.0 WORK FBASIS:SCALE3 NAN3? TTRUE ;

\ A coordinate past the largest double answers its signed infinity: in 2^1024's
\ binade, and above it.
: OVERFLOW ( -- )
   IDENTITY
   $7FEFFFFFFFFFFFFF BITS 0.0 0.0 FRAME
   2.0 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $7FF0000000000000 T=
   $FFEFFFFFFFFFFFFF BITS 0.0 0.0 FRAME
   4.0 1.0 1.0 WORK FBASIS:SCALE3
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS 0 T=
   IEEE754:F64>BITS $FFF0000000000000 T= ;

public
: RUN ( -- )
   T-RESET
   TINY-AND-PIVOT ROTATED-AXIS UNDERFLOW-RECOVERY SUBNORMAL-TIE
   SCALE-PROPERTY NONFINITE OVERFLOW
   T-REPORT ;

;package

FBASIS-TEST:RUN
