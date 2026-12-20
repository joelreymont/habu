\ bignum.f - big naturals. A natural number: the count of limbs in use, its
\ capacity, then that many limbs of 32 bits, low first, the top one nonzero.
\ STORAGE CLASS. CALLER-OWNED: the caller's memory; no module state.

package BIGNUM

private
-9860 constant E-FIRST
-9869 constant E-LAST

public
-9860 constant E-LIMBS

private
$FFFFFFFF constant LIMB-MASK

: LIMB@ ( ^n n -- n ) {: big:^ at:n :}
   at 0 >= at big @ < and if big at 2 + cells + @ else 0 then ;
: LIMB! ( n ^n n -- ) 2 + cells + ! ;
: LIMB-CAP ( ^n -- n ) 1 cells + @ ;

public
\ The bytes a big natural of n limbs takes.
: BYTES ( n -- n ) 2 + cells ;
: INIT ( n ^n -- ) {: limbs:n big:^ :} 0 big ! limbs big 1 cells + ! ;

private
: NEED-LIMBS ( n ^n -- ) LIMB-CAP > if E-LIMBS throw then ;

\ Appends a top limb.
: PUSH ( n ^n -- ) {: limb:n big:^ :}
   big @ 1+ big NEED-LIMBS limb big big @ LIMB! big @ 1+ big ! ;

: TRIM ( ^n -- ) {: big:^ :}
   big @ begin dup 0 > if big over 1- LIMB@ 0= else false then while
      1-
   repeat big ! ;

public
: SET ( n ^n -- ) {: value:n big:^ :}
   0 big !
   value 0<> if value LIMB-MASK and big PUSH then
   value 32 rshift dup 0<> if big PUSH else drop then ;

: CELL ( ^n -- n ) {: big:^ :}
   big 0 LIMB@ big 1 LIMB@ 32 lshift or ;

\ The bits a natural in one cell needs.
: CELL-BITS ( n -- n )
   0 swap begin dup 0<> while 1 rshift swap 1+ swap repeat drop ;
: BITS ( ^n -- n )
   {: big:^ :}
   big @ 0= if 0 exit then
   big @ 1- 32 * big big @ 1- LIMB@ CELL-BITS + ;


: MUL ( n ^n -- ) {: factor:n big:^ :}
   0 big @ 0 ?do
      big i LIMB@ factor * + dup LIMB-MASK and big i LIMB! 32 rshift
   loop
   dup 0<> if big PUSH else drop then big TRIM ;

private
1000000000 constant BILLION
: POW10 ( n -- n ) 1 swap 0 ?do 10 * loop ;

public
: MUL-TENS ( n ^n -- ) {: power:n big:^ :}
   power 9 / 0 ?do BILLION big MUL loop
   power 9 mod POW10 big MUL ;

private
\ Adds carry into big from limb at up; the sum fits big's limbs.
: CARRY-IN ( n n ^n -- ) {: carry:n at:n big:^ :}
   carry 0= if exit then
   big at LIMB@ carry + dup LIMB-MASK and big at LIMB!
   32 rshift at 1+ big RECURSE ;

\ Adds a x d x 2^at into big, for d below 2^16, so each a d is below 2^48.
: ADD-ROW ( ^n n n ^n -- ) {: a:^ d:n at:n big:^ :}
   at 32 / {: base:n :} at 32 mod {: part:n :}
   0 a @ 0 ?do
      a i LIMB@ d * dup part lshift LIMB-MASK and rot +
      big base i + LIMB@ + dup LIMB-MASK and big base i + LIMB!
      32 rshift swap 32 part - rshift +
   loop base a @ + big CARRY-IN ;

public
\ Writes the product of the first two naturals into the third, a distinct one.
: PRODUCT ( ^n ^n ^n -- ) {: a:^ b:^ big:^ :}
   a @ b @ + {: len:n :}
   len big NEED-LIMBS
   len 0 ?do 0 big i LIMB! loop len big !
   b @ 0 ?do
      a b i LIMB@ $FFFF and i 32 * big ADD-ROW
      a b i LIMB@ 16 rshift i 32 * 16 + big ADD-ROW
   loop big TRIM ;

\ Adds a number below 2^32.
: ADD ( n ^n -- )
   {: addend:n big:^ :}
   addend big @ 0 ?do
      big i LIMB@ + dup LIMB-MASK and big i LIMB! 32 rshift
   loop
   dup 0<> if big PUSH else drop then ;

\ Adds the first natural into the second.
: SUM ( ^n ^n -- ) {: addend:^ big:^ :}
   addend @ big @ max {: len:n :}
   len big NEED-LIMBS
   0 len 0 ?do
      big i LIMB@ + addend i LIMB@ + dup LIMB-MASK and big i LIMB! 32 rshift
   loop
   len big ! dup 0<> if big PUSH else drop then ;

\ Subtracts the first natural from the second, which is not smaller.
: DIFF ( ^n ^n -- ) {: sub:^ big:^ :}
   0 big @ 0 ?do
      big i LIMB@ swap - sub i LIMB@ -
      dup LIMB-MASK and big i LIMB! 0< bool>n negate
   loop drop big TRIM ;


\ Answers whether the remainder was nonzero.
: DIV ( n ^n -- bool ) {: divisor:n big:^ :}
   0 big @ 0 ?do
      32 lshift big big @ 1- i - LIMB@ + divisor /mod
      big big @ 1- i - LIMB!
   loop 0<> big TRIM ;

\ Divides by 10^power, flooring; true when that dropped a fraction.
: DIV-TENS ( n ^n -- bool ) {: power:n big:^ :}
   false power 9 / 0 ?do BILLION big DIV or loop
   power 9 mod POW10 big DIV or ;

\ The top limb first, so each limb is read before it is written; the result
\ has exactly the limbs its bits need.
: SHL ( n ^n -- ) {: count:n big:^ :}
   big BITS dup 0= if drop exit then
   count + 31 + 32 / {: top:n :}
   top big NEED-LIMBS
   count 32 / {: whole:n :} count 32 mod {: part:n :}
   top 0 ?do
      big top 1- i - whole - LIMB@ part lshift
      big top 2 - i - whole - LIMB@ 32 part - rshift or LIMB-MASK and
      big top 1- i - LIMB!
   loop top big ! ;


\ Answers whether a one bit was shifted out.
: SHR ( n ^n -- bool ) {: count:n big:^ :}
   count 32 / {: whole:n :} count 32 mod {: part:n :}
   big @ {: len:n :}
   false whole len min 0 ?do big i LIMB@ 0<> or loop
   big whole LIMB@ 1 part lshift 1- and 0<> or {: lost:bool :}
   len whole - 0 max {: kept:n :}
   kept 0 ?do
      big i whole + LIMB@ part rshift
      big i whole + 1+ LIMB@ 32 part - lshift or LIMB-MASK and
      big i LIMB!
   loop kept big ! big TRIM lost ;


private
: ORDER ( n n -- n ) 2dup > if 2drop 1 exit then < bool>n ;

: COMPARE-FROM ( ^n ^n n -- n )
   {: a:^ b:^ at:n :}
   at 0< if 0 exit then
   a at LIMB@ b at LIMB@ ORDER dup 0<> if exit then
   drop a b at 1- RECURSE ;

public
\ -1, 0 or 1 as the first natural is below, equal to or above the second.
: COMPARE ( ^n ^n -- n )
   {: a:^ b:^ :}
   a @ b @ <> if a @ b @ ORDER exit then
   a b a @ 1- COMPARE-FROM ;

\ q = floor(num / den) and num the remainder, true when nonzero. den is
\ not zero; q and work are distinct from both; work fits num's limbs.
: DIVIDE ( ^n ^n ^n ^n -- bool )
   {: num:^ den:^ q:^ work:^ :}
   0 q SET
   num BITS den BITS - {: k:n :}
   k 0< if num @ 0<> exit then
   0 work SET  den work SUM  k work SHL
   k 1+ 0 ?do
      1 q SHL
      num work COMPARE 0 >= if work num DIFF  1 q ADD then
      1 work SHR drop
   loop num @ 0<> ;


private
\ One more bit of r / b, r below b, and the remainder after it; b - r keeps
\ 2 r from passing a cell.
: QUOTIENT-BIT ( n n n -- n n ) {: bits:n r:n b:n :}
   b r - {: rest:n :}
   r rest < if bits 2 * r 2 * exit then
   bits 2 * 1+ r rest - ;

\ The next 32 bits of r / b and the remainder after them.
: QUOTIENT-LIMB ( n n -- n n ) {: r:n b:n :}
   0 r 32 0 ?do b QUOTIENT-BIT loop ;

public
\ Writes floor(a 2^k / b) for a >= 0, b > 0, k >= 0; true for a remainder.
: QUOTIENT ( n n n ^n -- bool ) {: a:n b:n k:n big:^ :}
   k 31 + 32 / {: whole:n :}
   whole 2 + big NEED-LIMBS  whole 2 + big !
   a b /mod {: r:n q:n :}
   q LIMB-MASK and big whole LIMB!  q 32 rshift big whole 1+ LIMB!
   r whole 0 ?do b QUOTIENT-LIMB swap big whole 1- i - LIMB! loop
   0<> {: rest:bool :}
   big TRIM whole 32 * k - big SHR rest or ;


\ The pattern nearest big x 2^-s, ties to even, of `mant` stored mantissa and
\ `width` exponent bits, lost a dropped fraction below big; a carry reaches inf.
: ROUND-BINARY ( n bool ^n n n -- n )
   {: s:n lost:bool big:^ mant:n width:n :}
   1 width 1- lshift 1- {: bias:n :}
   big BITS 1- s - {: top:n :}
   top bias > if 1 width lshift 1- mant lshift exit then
   \ A normal result's leading bit lands at bit `mant`: it adds 1 to the field.
   top 1 bias - < if 0 s bias 1- mant + - else top bias + 1- top mant - s + then
   {: field:n shift:n :}
   shift 1 < if big CELL shift negate lshift field mant lshift + exit then
   shift 1- big SHR lost or {: sticky:bool :}
   big CELL 1 and 1 = {: half:bool :}
   1 big SHR drop
   big CELL field mant lshift + {: pattern:n :}
   half sticky pattern 1 and 1 = or and if pattern 1+ else pattern then ;

: ROUND-F64 ( n bool ^n -- n ) 52 11 ROUND-BINARY ;

;package
