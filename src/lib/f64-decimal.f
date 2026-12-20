\ f64-decimal.f - the binary float nearest a decimal, binary64 or a narrower
\ format, computed exactly in big naturals. The first MAX-DIGITS significant
\ digits D and their power of ten q give D x 10^q = B x 2^-s; ROUND-BINARY
\ rounds B once, ties to even, a dropped digit or fraction counting as below
\ B's last bit.
\ STORAGE CLASS. CALLER-OWNED: the caller's memory; no module state.

package F64-DECIMAL

private
\ A point halfway between two values of binary64, or of a narrower format, has
\ fewer significant digits.
800 constant MAX-DIGITS
\ Past these bounds on count + q the value is zero or overflows binary64, and
\ so a narrower format.
-330 constant LEAST-POWER
310 constant MOST-POWER

: INFINITE ( n n -- n ) {: mant:n width:n :} 1 width lshift 1- mant lshift ;

: FOLD ( n n ^n -- ) {: pending:n width:n big:^ :}
   width big BIGNUM:MUL-TENS pending big BIGNUM:ADD ;


\ The state: digits kept, their power of ten and whether a dropped digit was
\ not 0. Past MAX-DIGITS a digit is dropped; an integer one raises the power.
: COUNT-DIGIT ( n n bool n bool -- n n bool )
   {: kept:n power:n lost:bool digit:n frac:bool :}
   frac if power 1- else power then {: moved:n :}
   kept 0= digit 0= and if kept moved lost exit then
   kept MAX-DIGITS >= if
      kept frac if power else power 1+ then lost digit 0<> or exit
   then
   kept 1+ moved lost ;


: COUNT-DIGITS ( n n bool ^u8 n n bool -- n n bool )
   {: text:^ from:n to:n frac:bool :}
   to from ?do text i + c@ $30 - frac COUNT-DIGIT loop ;


\ The state: digits taken, digits pending and their count. Only the first
\ `kept` significant digits are taken.
: FILL-DIGIT ( n n n n n ^n -- n n n )
   {: taken:n pending:n width:n digit:n kept:n big:^ :}
   taken kept >= taken 0= digit 0= and or if taken pending width exit then
   pending 10 * digit + {: next:n :}
   width 8 = if next 9 big FOLD taken 1+ 0 0 exit then
   taken 1+ next width 1+ ;


: FILL-DIGITS ( n n n ^u8 n n n ^n -- n n n )
   {: text:^ from:n to:n kept:n big:^ :}
   to from ?do text i + c@ $30 - kept big FILL-DIGIT loop ;


\ Where the integer digits end, at the point or the text's end, and where the
\ fraction ends.
: PARTS ( str -- n n ) {: text:str :}
   0 begin
      dup text STR:LEN < if text STR:DATA over + c@ $2E <> else false then
   while 1+ repeat
   text STR:LEN ;


\ The count of significant digits kept, p with the value D x 10^p, D those
\ digits, and whether a dropped digit was not 0.
: SCAN-DECIMAL ( str -- n n bool )
   {: text:str :}
   text PARTS {: integer-end:n end:n :}
   0 0 false text STR:DATA 0 integer-end false COUNT-DIGITS
   end integer-end > if text STR:DATA integer-end 1+ end true COUNT-DIGITS then ;


\ Leaves D, the first `kept` significant digits, in big.
: FILL-DECIMAL ( str n ^n -- )
   {: text:str kept:n big:^ :}
   text PARTS {: integer-end:n end:n :}
   0 0 0 text STR:DATA 0 integer-end kept big FILL-DIGITS
   end integer-end > if text STR:DATA integer-end 1+ end kept big FILL-DIGITS then
   big FOLD drop ;


\ B and s with D x 10^q = B x 2^-s, B replacing D in big, and whether B dropped
\ a fraction. As 3402 / 1024 exceeds log2 10, B has at least 64 bits for q < 0,
\ past binary64's rounding bit.
: BINARY-SCALE ( n ^n -- n bool )
   {: q:n big:^ :}
   q 0 >= if q big BIGNUM:MUL-TENS 0 false exit then
   q negate 3402 * 1024 / 65 + big BIGNUM:BITS - 0 max {: s:n :}
   s big BIGNUM:SHL q negate big BIGNUM:DIV-TENS s swap ;


\ Every number for `count` digits and q has at most n x 3402 / 1024 + 65 bits,
\ n = max(count + max(q, 0), -q), as 3402 / 1024 exceeds log2 10.
: LIMBS ( n n -- n ) {: count:n q:n :}
   count q 0 max + q negate max 3402 * 1024 / 65 + 31 + 32 / ;

public
\ The widest input admitted, MAX-DIGITS digits at q = LEAST-POWER - MAX-DIGITS,
\ takes 120 limbs.
: WORK-BYTES ( -- n )
   MAX-DIGITS dup LEAST-POWER swap - LIMBS BIGNUM:BYTES ;

\ Digits with at most one `.`, scaled by 10^n, in WORK-BYTES at ^n: the unsigned
\ pattern nearest, ties to even, of `mant` and `width` bits up to binary64's.
: BINARY-BITS ( str n ^n n n -- n )
   {: text:str exponent:n big:^ mant:n width:n :}
   text SCAN-DECIMAL {: count:n power:n dropped:bool :}
   exponent power + {: q:n :}
   count 0= count q + LEAST-POWER < or if 0 exit then
   count q + MOST-POWER > if mant width INFINITE exit then
   count q LIMBS big BIGNUM:INIT
   text count big FILL-DECIMAL
   q big BINARY-SCALE dropped or big mant width BIGNUM:ROUND-BINARY ;

\ BINARY-BITS for binary64.
: BITS ( str n ^n -- n ) 52 11 BINARY-BITS ;

;package
