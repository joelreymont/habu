\ numeral.f - READ reads a token: an optional `-`, an optional `$` for radix 16
\ with digits a-f and A-F, then digits. A radix-10 token may end in one `.` and
\ one or more digits, which makes it a float; its value is then the double's
\ bits. A token of that shape can still be out of range, and the interpreter
\ then reports it undefined without looking it up as a name. Its digits may not
\ carry past 2^64 - 1. A decimal integer's magnitude is at most MAX-N, or 2^63
\ when negative; a hex integer keeps all 64 bits and negates modulo 2^64. A
\ float's integer part is at most MAX-N and its fraction at most 18 digits.
\
\ A float's exact value, the integer plus the fraction's remainder, is
\ normalized to 53 retained bits and rounded once to nearest, ties to even; the
\ sign applies even to zero.

package NUMERAL
private

$7FFFFFFFFFFFFFFF constant MAX-N
$8000000000000000 constant MIN-N


: DIGIT ( n n -- n bool ) {: c:n radix:n :}
   c [char] 0 >= c [char] 9 <= and if c [char] 0 - true exit then
   radix 16 <> if 0 false exit then
   c [char] a >= c [char] f <= and if c [char] a - 10 + true exit then
   c [char] A >= c [char] F <= and if c [char] A - 10 + true exit then
   0 false ;


: AT? ( str n n -- bool ) {: s:str idx:n c:n :}
   idx s STR:LEN < if s STR:DATA idx + c@ c = else false then ;


: RUN-END ( str n n -- n ) {: s:str idx:n radix:n :}
   idx begin
      dup s STR:LEN < if dup s STR:DATA + c@ radix DIGIT nip else false then
   while 1+ repeat ;


\ 2^64 - 1 is limit * radix + top, so int * radix + d carries out of the
\ cell when int is past limit, or at limit with d past top.
: CARRY-BOUND ( n -- n n )
   16 = if $0FFFFFFFFFFFFFFF 15 else 1844674407370955161 5 then ;


: CARRIES? ( n n n -- bool ) {: int:n d:n radix:n :}
   radix CARRY-BOUND {: limit:n top:n :}
   limit int U<  int limit = d top > and  or ;


\ Wrapped latches the first carry out of the cell.
: INT-STEP ( n bool n n -- n bool ) {: int:n wrapped:bool d:n radix:n :}
   int radix * d +
   int d radix CARRIES? wrapped or ;


: INTEGER ( ^u8 n n n -- n bool ) {: a:^ lo:n hi:n radix:n :}
   0 false
   hi lo ?do a i + c@ radix DIGIT drop radix INT-STEP loop ;


\ The fraction stays below the scale, so bounding the scale by MAX-N / 10 (18
\ digits) keeps both in a signed cell; past it the latch rejects the token.
: FRAC-STEP ( n n bool n -- n n bool ) {: frac:n scale:n wrapped:bool d:n :}
   frac 10 * d +
   scale 10 *
   scale MAX-N 10 / > wrapped or ;


: FRACTION ( ^u8 n n bool -- n n bool ) {: a:^ lo:n hi:n wrapped:bool :}
   0 1 wrapped
   hi lo ?do a i + c@ 10 DIGIT drop FRAC-STEP loop ;


: FRACTION? ( str n n -- bool ) {: s:str dot:n radix:n :}
   radix 10 <> if false exit then
   s dot [char] . AT? 0= if false exit then
   dot 1+ s STR:LEN <  s dot 1+ 10 RUN-END s STR:LEN =  and ;


: NOT-NUMBER ( -- n bool bool bool )
   0 false false false ;


: OUT-OF-RANGE ( -- n bool bool bool )
   0 false false true ;


: INT-OUT? ( n bool bool n -- bool ) {: int:n wrapped:bool neg:bool radix:n :}
   wrapped if true exit then
   radix 16 = if false exit then
   neg if MIN-N int U< else MAX-N int U< then ;


: INT-FINISH ( n bool bool n -- n bool bool bool ) {: int:n wrapped:bool neg:bool radix:n :}
   int wrapped neg radix INT-OUT? if OUT-OF-RANGE exit then
   int neg if negate then false true false ;


\ With frac < scale <= 10^18, doubling the remainder always fits a cell. Every
\ admitted nonzero value is at least 10^-18: none is subnormal.
: FLOAT-LEFT-STEP ( n n n n -- n n n n )
   {: sig:n rem:n scale:n exp:n :}
   rem 2 * {: twice:n :}
   twice scale >= if
      sig 2 * 1+ twice scale - scale exp 1-
   else
      sig 2 * twice scale exp 1-
   then ;

: FLOAT-RIGHT-STEP ( n n n bool -- n n n bool )
   {: sig:n exp:n guard:n sticky:bool :}
   sig 1 rshift exp 1+ sig 1 and sticky guard 0<> or ;

: FLOAT-ROUND ( n n n bool -- n )
   {: sig:n exp:n guard:n sticky:bool :}
   sig guard 0<> sticky sig 1 and 0<> or and if 1+ then
   dup $20000000000000 = if 1 rshift exp 1+ else exp then
   1023 + 52 lshift swap $FFFFFFFFFFFFF and or ;

: FLOAT-BITS ( n n n -- n )
   {: int:n frac:n scale:n :}
   int frac or 0= if 0 exit then
   int $20000000000000 >= if
      int 52 0 frac 0<>
      begin 2over drop $20000000000000 >= while FLOAT-RIGHT-STEP repeat
      FLOAT-ROUND exit
   then
   int frac scale 52
   begin 2over drop $10000000000000 < while FLOAT-LEFT-STEP repeat
   {: sig:n rem:n denom:n exp:n :}
   rem 2 * {: twice:n :}
   twice denom >= if sig exp 1 twice denom <> else sig exp 0 twice 0<> then
   FLOAT-ROUND ;

: FLOAT-FINISH ( n n n bool bool -- n bool bool bool )
   {: int:n frac:n scale:n wrapped:bool neg:bool :}
   wrapped MAX-N int U< or if OUT-OF-RANGE exit then
   int frac scale FLOAT-BITS
   neg if MIN-N or then true true false ;


\ An optional `-`, then an optional `$` for radix 16: the index after them,
\ whether `-` led, and the radix.
: PREFIX ( str -- n bool n ) {: s:str :}
   s 0 [char] - AT? {: neg:bool :}
   neg if 1 else 0 then {: idx:n :}
   s idx [char] $ AT? if idx 1+ neg 16 else idx neg 10 then ;

public

\ The token's value (a float's bits), whether it is a float, whether it is a
\ number, and whether its shape is a number's but its value out of range.
\ The value and the float flag are zero unless it is a number.
: READ ( str -- n bool bool bool ) {: s:str :}
   s PREFIX {: lo:n neg:bool radix:n :}
   lo s STR:LEN >= if NOT-NUMBER exit then
   s lo radix RUN-END {: dot:n :}
   s STR:DATA lo dot radix INTEGER {: int:n wrapped:bool :}
   dot s STR:LEN = if int wrapped neg radix INT-FINISH exit then
   s dot radix FRACTION? 0= if NOT-NUMBER exit then
   int  s STR:DATA dot 1+ s STR:LEN wrapped FRACTION  neg FLOAT-FINISH ;

;package
