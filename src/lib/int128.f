\ int128.f - package INT128: exact signed 128-bit integers. An int128 is a
\ by-value record of two cells, the low then the high, in two's complement,
\ so it is a STRUCTURE field type and a VEC element type as any record is.
\ Arithmetic wraps modulo 2^128 as a cell's wraps modulo 2^64; nothing checks
\ at run time.
\ M* forms the unsigned product of the two cells from their 32-bit halves,
\ then takes from its high cell the other factor once for each negative one.
\ FM/MOD divides the dividend's magnitude bit by bit, 128 steps of shift and
\ subtract, to q and r; a negative dividend answers -q and 0 when r is 0,
\ else -q - 1 and d - r, d the divisor. The divisor is above 0; what it
\ answers for a divisor of 0 or below is unspecified.
\ STORAGE CLASS. None: values only; the module keeps no state.

package INT128
public

STRUCTURE int128 OPAQUE FIELD lo n FIELD hi n ;STRUCTURE

private

$FFFFFFFF constant HALF-MASK

: LOW ( n -- n ) HALF-MASK and ;
: HIGH ( n -- n ) 32 rshift ;

\ 1 when the first is below the second, read unsigned, else 0.
: BELOW ( n n -- n ) u< bool>n negate ;

: PARTS ( int128 int128 -- n n n n )
   {: a:int128 b:int128 :}
   a INT128-UNMAKE b INT128-UNMAKE ;

: ORDER ( bool bool -- n )
   {: below:bool above:bool :}
   below bool>n above bool>n - ;

\ The product of two cells read unsigned.
: UPRODUCT ( n n -- int128 )
   {: a:n b:n :}
   a LOW b LOW *  a LOW b HIGH *  a HIGH b LOW *  a HIGH b HIGH *
   {: p00:n p01:n p10:n p11:n :}
   p00 HIGH p01 LOW + p10 LOW + {: mid:n :}
   p00 LOW mid 32 lshift or
   p11 p01 HIGH + p10 HIGH + mid HIGH +  INT128-MAKE ;

\ r stays below d, below 2^63, so 2 r + 1 fits a cell read unsigned.
: BIT/ ( n n n n -- n n )
   {: r:n q:n bit:n d:n :}
   r 1 lshift bit or {: s:n :}
   s d u< if s q 1 lshift exit then
   s d -  q 1 lshift 1 or ;

\ r 2^64 + u divided by d, r below d: the remainder and the quotient's cell.
: CELL/ ( n n n -- n n )
   {: r:n u:n d:n :}
   r 0  64 0 do  u 63 i - rshift 1 and d BIT/  loop ;

\ The int128 read unsigned, divided by d: the remainder and the quotient.
: UM/MOD ( int128 n -- n int128 )
   {: w:int128 d:n :}
   w INT128-UNMAKE {: lo:n hi:n :}
   0 hi d CELL/ {: r:n qhi:n :}
   r lo d CELL/ {: rest:n qlo:n :}
   rest  qlo qhi INT128-MAKE ;

: NEGATIVE? ( int128 -- bool ) INT128-UNMAKE nip 0< ;

public

\ The cell, sign-extended.
: FROM ( n -- int128 ) dup 0< bool>n INT128-MAKE ;

\ The low cell.
: NARROW ( int128 -- n ) INT128-UNMAKE drop ;

\ The full signed product of two cells.
: M* ( n n -- int128 )
   {: a:n b:n :}
   a b UPRODUCT INT128-UNMAKE {: lo:n hi:n :}
   lo  hi a 0< if b - then  b 0< if a - then  INT128-MAKE ;

: SUM ( int128 int128 -- int128 )
   PARTS {: alo:n ahi:n blo:n bhi:n :}
   alo blo + {: lo:n :}
   lo  ahi bhi + lo alo BELOW +  INT128-MAKE ;

\ The first less the second.
: DIFF ( int128 int128 -- int128 )
   PARTS {: alo:n ahi:n blo:n bhi:n :}
   alo blo -  ahi bhi - alo blo BELOW -  INT128-MAKE ;

\ The negation; the most negative int128 is its own.
: NEG ( int128 -- int128 )
   {: w:int128 :}
   0 FROM w DIFF ;

\ -1, 0 or 1 as the first is below, equal to or above the second.
: COMPARE ( int128 int128 -- n )
   PARTS {: alo:n ahi:n blo:n bhi:n :}
   ahi bhi <> if ahi bhi < ahi bhi > ORDER exit then
   alo blo u< blo alo u< ORDER ;

private

\ FM/MOD for a negative w.
: FLOORED ( int128 n -- n int128 )
   {: w:int128 d:n :}
   w NEG d UM/MOD {: r:n q:int128 :}
   r 0= if 0 q NEG exit then
   d r -  q NEG -1 FROM SUM ;

public

\ The remainder, from 0 to d - 1, then the floored quotient of w by d.
: FM/MOD ( int128 n -- n int128 )
   {: w:int128 d:n :}
   w NEGATIVE? if w d FLOORED exit then
   w d UM/MOD ;

;package
