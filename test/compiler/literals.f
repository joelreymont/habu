\ Integer admission is shared by interpret, evaluate, and native compilation.
\ READ-BACKS reads drawn cells back as literals in a
\ compiled definition: an integer in decimal and in sixteen
\ hex digits, and a double as FMT:SB-SCI's seventeen digits
\ written out as a float literal, which has no exponent.
require src/lib/string.f
require src/lib/fmt.f
require src/lib/ieee754.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/test/eval.f
require test/t0-spelling.f

package LITERALS-TEST

: MINIMUM ( -- n ) 1 63 lshift ;
: MAXIMUM ( -- n ) MINIMUM 1 - ;
: HEX-NEG-MAX ( -- n ) -$FFFFFFFFFFFFFFFF ;
: HEX-NEG-MIN ( -- n ) -$8000000000000000 ;
: 18446744073709551616X ( -- n ) 41 ;
: $10000000000000000G ( -- n ) 42 ;


: PARSED= ( str n -- ) {: src:str want:n :}
   src num-parse {: got:n flt:bool ok:bool :}
   ok TTRUE flt TFALSE got want T= ;


: REJECTED ( str -- )
   num-parse {: got:n flt:bool ok:bool :}
   ok TFALSE flt TFALSE got 0 T= ;


: VALUES ( -- )
   HEX-NEG-MAX 1 T=
   HEX-NEG-MIN MINIMUM T=
   18446744073709551616X 41 T=
   $10000000000000000G 42 T=
   s" 0" 0 PARSED=
   s" -0" 0 PARSED=
   s" 9223372036854775807" MAXIMUM PARSED=
   s" -9223372036854775808" MINIMUM PARSED=
   s" 0009223372036854775807" MAXIMUM PARSED=
   s" -0009223372036854775808" MINIMUM PARSED=
   s" $7FFFFFFFFFFFFFFF" MAXIMUM PARSED=
   s" $8000000000000000" MINIMUM PARSED=
   s" $FFFFFFFFFFFFFFFF" -1 PARSED=
   s" $ffffffffffffffff" -1 PARSED=
   s" -$FFFFFFFFFFFFFFFF" 1 PARSED=
   s" -$8000000000000000" MINIMUM PARSED=
   s" $000FFFFFFFFFFFFFFFF" -1 PARSED=
   s" 18446744073709551616X" REJECTED
   s" $10000000000000000G" REJECTED ;


: BAD-INTERPRETED ( str -- ) {: lit:str :}
   SB-RESET
   lit SB-APPEND
   s"  drop" SB-APPEND
   [: SB$ evaluate-closed ;] 70 TTHROWSQ ;


: BAD-COMPILED ( str -- ) {: lit:str :}
   SB-RESET
   s" : INTEGER-OVERFLOW-BAD ( -- n ) " SB-APPEND
   lit SB-APPEND
   s"  ;" SB-APPEND
   [: SB$ evaluate-closed ;] 70 TTHROWSQ ;


: BAD-LITERAL ( str -- ) {: lit:str :}
   lit REJECTED
   lit BAD-INTERPRETED
   lit BAD-COMPILED ;


: REJECTIONS ( -- )
   s" 9223372036854775808" BAD-LITERAL
   s" -9223372036854775809" BAD-LITERAL
   s" 18446744073709551615" BAD-LITERAL
   s" -18446744073709551615" BAD-LITERAL
   s" 18446744073709551616" BAD-LITERAL
   s" -18446744073709551616" BAD-LITERAL
   s" 36893488147419103232" BAD-LITERAL
   s" -36893488147419103232" BAD-LITERAL
   s" $10000000000000000" BAD-LITERAL
   s" -$10000000000000000" BAD-LITERAL
   s" $1FFFFFFFFFFFFFFFF" BAD-LITERAL
   s" -$1FFFFFFFFFFFFFFFF" BAD-LITERAL ;

: CHECKER-ADMISSION ( -- )
   s" IL-MAX ( -- n ) 9223372036854775807" CHECK-QUIET-CANDIDATE! -1 T=
   s" IL-MIN ( -- n ) -9223372036854775808" CHECK-QUIET-CANDIDATE! -1 T=
   s" IL-HEX ( -- n ) $FFFFFFFFFFFFFFFF" CHECK-QUIET-CANDIDATE! -1 T=
   s" IL-NEG-HEX ( -- n ) -$FFFFFFFFFFFFFFFF" CHECK-QUIET-CANDIDATE! -1 T=
   s" IL-OVER ( -- n ) 9223372036854775808" CHECK-QUIET-CANDIDATE! 0 T=
   s" IL-UNDER ( -- n ) -9223372036854775809" CHECK-QUIET-CANDIDATE! 0 T=
   s" IL-WRAP ( -- n ) 18446744073709551616" CHECK-QUIET-CANDIDATE! 0 T=
   s" IL-HEX-WRAP ( -- n ) $10000000000000000" CHECK-QUIET-CANDIDATE! 0 T=
   s" IL-NAME ( -- n ) 18446744073709551616X" CHECK-QUIET-CANDIDATE! -1 T= ;

500 constant LITERAL-CASES
$FFFFFFFFFFFFF constant FRACTION
$8000000000000000 constant MINUS-ZERO
\ 2^-6, the least power of two over 0.01
1017 constant LOW-EXP
69 constant EXPS        \ to 2^62, the greatest under 2^63
17 constant SCI-DIGITS
TYPED-VARIABLE LITERAL-RUN PROP:config
variable NAMES
create DIGITS SCI-DIGITS allot
variable EXP

\ Opens `: IL-k ( -- n ) `; READ-BACK closes it and answers
\ its cell.
: DEF-OPEN ( -- )
   NAMES @ 1+ NAMES !
   PROP:BUF-RESET
   s" : IL-" PROP:BUF+  NAMES @ FMT:INT$ PROP:BUF+
   s"  ( -- n ) " PROP:BUF+ ;

: READ-BACK ( str -- n ) {: tail:str :}
   tail PROP:BUF+  s"  ; IL-" PROP:BUF+
   NAMES @ FMT:INT$ PROP:BUF+
   PROP:BUF$ TEST-EVAL:N ;

: INT-OK? ( -- bool )
   T0-SPELLING:VALUE {: n:n :}
   DEF-OPEN  n FMT:INT$ PROP:BUF+
   s" " READ-BACK n <> if
      PROP:BUF$ PROP:NOTE false exit
   then
   DEF-OPEN  s" $" PROP:BUF+  n 16 FMT:HEX-WIDTH$ PROP:BUF+
   s" " READ-BACK n =  dup 0= if PROP:BUF$ PROP:NOTE then ;

: SMALL-REAL ( -- n )
   2049 PROP:RND%  2 PROP:RND% 0<> if negate then
   s>f IEEE754:F64>BITS ;

\ A double a float literal can name: the reader takes a
\ whole part below 2^63 and at most 18 digits after the
\ point, so magnitude 0 or 0.01 to 2^63.
: FLOAT-BITS ( -- n )
   8 PROP:RND% {: k:n :}
   k 0 = if SMALL-REAL exit then
   k 1 = if MINUS-ZERO exit then
   T0-SPELLING:VALUE {: v:n :}
   v FRACTION and  v MINUS-ZERO and or
   LOW-EXP EXPS PROP:RND% + 52 lshift or ;

\ SB-SCI's text, [-]d.dddddddddddddddde[-]x: its digits into
\ DIGITS, its exponent into EXP; true when it is negative.
: SCI-PARTS ( str -- bool ) {: s:str :}
   s STR:DATA {: p:^ :}
   p c@ [char] - = {: neg:bool :}
   neg if 1 else 0 then {: at:n :}
   p at + c@ DIGITS c!
   SCI-DIGITS 1 ?do p at + i + 1+ c@ DIGITS i + c! loop
   at SCI-DIGITS + 2 + {: e:n :}
   p e + c@ [char] - = {: eneg:bool :}
   eneg if e 1+ else e then {: from:n :}
   0 s STR:LEN from ?do 10 * p i + c@ [char] 0 - + loop
   eneg if negate then EXP !
   neg ;

: ZEROS+ ( n -- ) 0 ?do [char] 0 PROP:BUF-C+ loop ;

: DIGITS+ ( n n -- ) {: from:n to:n :}
   to from ?do DIGITS i + c@ PROP:BUF-C+ loop ;

\ The SB-SCI text as a float literal with the same digits.
: LITERAL+ ( str -- )
   SCI-PARTS if [char] - PROP:BUF-C+ then
   EXP @ {: e:n :}
   e SCI-DIGITS 1- >= if
      0 SCI-DIGITS DIGITS+  e SCI-DIGITS 1- - ZEROS+
      s" .0" PROP:BUF+ exit
   then
   e 0 >= if
      0 e 1+ DIGITS+  [char] . PROP:BUF-C+
      e 1+ SCI-DIGITS DIGITS+ exit
   then
   s" 0." PROP:BUF+  e negate 1- ZEROS+
   0 SCI-DIGITS DIGITS+ ;

: FLOAT-OK? ( -- bool )
   FLOAT-BITS {: bits:n :}
   SB-RESET  bits IEEE754:BITS>F64 16 FMT:SB-SCI
   DEF-OPEN  SB$ LITERAL+
   s"  IEEE754:F64>BITS" READ-BACK bits =
   dup 0= if PROP:BUF$ PROP:NOTE then ;

: READ-BACKS ( -- )
   LITERAL-CASES LITERAL-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED LITERAL-RUN PROP-CONFIG:SEED !
   s" an integer literal in a definition reads back to its cell" T-LABEL
   LITERAL-RUN [: INT-OK? ;] PROP:CHECK TTRUE
   s" a double's seventeen digits as a literal read back to its bits" T-LABEL
   LITERAL-RUN [: FLOAT-OK? ;] PROP:CHECK TTRUE ;

T-RESET
9223372036854775807 MAXIMUM T=
-9223372036854775808 MINIMUM T=
$FFFFFFFFFFFFFFFF -1 T=
$8000000000000000 MINIMUM T=
-$FFFFFFFFFFFFFFFF 1 T=
-$8000000000000000 MINIMUM T=
18446744073709551616X 41 T=
$10000000000000000G 42 T=
VALUES
REJECTIONS
CHECKER-ADMISSION
READ-BACKS
T-REPORT

;package
