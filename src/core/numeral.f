\ numeral.f - READ reads a token: an optional `-`, an optional `$` for radix 16
\ with digits a-f and A-F, then digits. A radix-10 token may end in one `.` and
\ one or more digits, which makes it a float; its value is then the double's
\ bits. An integer's digits may not carry past 2^64 - 1. A decimal integer's
\ magnitude is at most MAX-N, or 2^63 when negative; a hex integer keeps all 64
\ bits and negates modulo 2^64. A float of any length is the double nearest its
\ decimal value, ties to even, the sign applying even to zero; one that rounds
\ past the largest double is out of range.

package NUMERAL
private

$7FFFFFFFFFFFFFFF constant MAX-N
$8000000000000000 constant MIN-N
$7FF0000000000000 constant INFINITE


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




\ An optional `-`, then an optional `$` for radix 16: the index after them,
\ whether `-` led, and the radix.
: PREFIX ( str -- n bool n ) {: s:str :}
   s 0 [char] - AT? {: neg:bool :}
   neg if 1 else 0 then {: idx:n :}
   s idx [char] $ AT? if idx 1+ neg 16 else idx neg 10 then ;


\ A work area of its own for each read: a static one would be shared by every
\ task.
: WORK-AREA ( -- ^u8 )
   F64-DECIMAL:WORK-BYTES dup map-anon 0 <> if
      drop s" a float literal" REJECTION:MAP-PASS
   then nip ;


: DECIMAL-BITS ( str -- n ) {: text:str :}
   WORK-AREA {: area:^ :}
   text 0 area CELL-VIEW F64-DECIMAL:BITS
   area F64-DECIMAL:WORK-BYTES munmap 0< if
      s" numeral: unmapping this read's own work area failed"
      EXIT-STATUS:SYSTEM die
   then ;


: FLOAT ( str bool -- n bool bool bool ) {: text:str neg:bool :}
   text DECIMAL-BITS {: bits:n :}
   bits INFINITE = if OUT-OF-RANGE exit then
   bits neg if MIN-N or then true true false ;

public

\ The token's value (a float's bits), whether it is a float, whether it is a
\ number, and whether its shape is a number's but its value out of range.
\ The value and the float flag are zero unless it is a number.
: READ ( str -- n bool bool bool ) {: s:str :}
   s PREFIX {: lo:n neg:bool radix:n :}
   lo s STR:LEN >= if NOT-NUMBER exit then
   s lo radix RUN-END {: dot:n :}
   dot s STR:LEN = if
      s STR:DATA lo dot radix INTEGER neg radix INT-FINISH exit
   then
   s dot radix FRACTION? 0= if NOT-NUMBER exit then
   s lo s STR:LEN lo - STR:SLICE neg FLOAT ;

;package
