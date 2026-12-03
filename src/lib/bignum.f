\ bignum.f - big naturals. A natural number: the count of limbs in use, its
\ capacity, then that many limbs of 32 bits, low first.
\ STORAGE CLASS. CALLER-OWNED: the caller's memory; no module state.

require src/lib/error.f

package BIGNUM

private
-9860 constant E-FIRST
-9869 constant E-LAST

public
-9860 s" a number needs more limbs than its capacity" ERROR:CODE E-LIMBS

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
   dup 0<> if big PUSH else drop then ;

\ Adds a number below 2^32.
: ADD ( n ^n -- )
   {: addend:n big:^ :}
   addend big @ 0 ?do
      big i LIMB@ + dup LIMB-MASK and big i LIMB! 32 rshift
   loop
   dup 0<> if big PUSH else drop then ;


\ Answers whether the remainder was nonzero.
: DIV ( n ^n -- bool ) {: divisor:n big:^ :}
   0 big @ 0 ?do
      32 lshift big big @ 1- i - LIMB@ + divisor /mod
      big big @ 1- i - LIMB!
   loop 0<> big TRIM ;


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


\ The pattern of the binary64 nearest big x 2^-s, ties to even, where lost
\ says a nonzero fraction below big was dropped before; the round's carry runs
\ into the exponent, up to the infinite pattern.
: ROUND-F64 ( n bool ^n -- n )
   {: s:n lost:bool big:^ :}
   big BITS 1- s - {: top:n :}
   top 1023 > if $7FF0000000000000 exit then
   top -1022 < if 0 s 1074 - else top 1022 + top 52 - s + then
   {: field:n shift:n :}
   shift 1 < if big CELL shift negate lshift field 52 lshift + exit then
   shift 1- big SHR lost or {: sticky:bool :}
   big CELL 1 and 1 = {: half:bool :}
   1 big SHR drop
   big CELL field 52 lshift + {: pattern:n :}
   half sticky pattern 1 and 1 = or and if pattern 1+ else pattern then ;

;package
