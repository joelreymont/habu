\ NUMERAL:READ on decimal float literals of any length, against an exact
\ reference in big naturals. A literal's digits D with f fraction digits are
\ V = D / 10^f. Bits m 2^e, m with its hidden bit, are V correctly rounded when
\ V lies in [(2m-1) 2^(e-1), (2m+1) 2^(e-1)], on a bound only for an even m;
\ at a power of two above the least normal the gap below is half the gap
\ above, so the lower bound is (4m-1) 2^(e-2). Comparing k V with c 2^e
\ scales both to naturals: k D 2^max(-e,0) against c 10^f 2^max(e,0). A
\ literal at or past (2^54-1) 2^970, the largest double's upper halfway
\ point, is rejected for range.
\ Literals: random ones from a fixed-seed splitmix64, and the halfway point
\ between random adjacent doubles written out in full, with a nonzero digit
\ appended, with one taken from its last place and with a nonzero digit past
\ its 800th significant digit.
require src/lib/test/assert.f
require src/lib/fmt.f
require src/lib/string.f
require src/core/bytes.f
require src/lib/bignum.f

package DECIMAL-LITERALS-TEST

variable RANDOMS
variable BOUNDARIES
variable PAST

variable SEED

: NEXT-RANDOM ( -- n )
   SEED @ $9E3779B97F4A7C15 + dup SEED !
   dup 30 rshift xor $BF58476D1CE4E5B9 *
   dup 27 rshift xor $94D049BB133111EB *
   dup 31 rshift xor ;

: BELOW ( n -- n ) NEXT-RANDOM 1 rshift swap mod ;


\ Each natural holds a literal of 2000 digits times 2^1077.
256 constant LIMBS
LIMBS BIGNUM:BYTES constant BIG-BYTES
8 BIG-BYTES * BUFFER: NATURALS

CAST: >NAT ( ^u8 -- ^n )
: NAT ( n -- ^n ) BIG-BYTES * NATURALS + >NAT ;
: DIGITS ( -- ^n ) 0 NAT ;
: TENS ( -- ^n ) 1 NAT ;
: SCALED ( -- ^n ) 2 NAT ;
: BOUND ( -- ^n ) 3 NAT ;
: FACTOR ( -- ^n ) 4 NAT ;
: HALF ( -- ^n ) 5 NAT ;
: QUOT ( -- ^n ) 6 NAT ;
: WORK ( -- ^n ) 7 NAT ;

: NATS-INIT ( -- ) 8 0 do LIMBS i NAT BIGNUM:INIT loop ;
NATS-INIT

1000000000 constant BILLION
: POW10 ( n -- n ) 1 swap 0 ?do 10 * loop ;
: POW5 ( n -- n ) 1 swap 0 ?do 5 * loop ;

\ big x 10^k.
: TENFOLD ( n ^n -- ) {: k:n big:^ :}
   k 9 / 0 ?do BILLION big BIGNUM:MUL loop
   k 9 mod POW10 big BIGNUM:MUL ;

: COPY-NAT ( ^n ^n -- ) {: src:^ dst:^ :}
   0 dst BIGNUM:SET  src dst BIGNUM:SUM ;


\ The reference: D, f and 10^f of the literal it reads.
variable CHUNK
variable CHUNK-LEN
variable POINT
variable FRACTION

: FLUSH ( -- )
   CHUNK-LEN @ DIGITS TENFOLD  CHUNK @ DIGITS BIGNUM:ADD
   0 CHUNK !  0 CHUNK-LEN ! ;

: DIGIT+ ( n -- )
   CHUNK @ 10 * + CHUNK !  1 CHUNK-LEN +!
   CHUNK-LEN @ 9 = if FLUSH then ;

: READ-BYTE ( n n -- ) {: c:n at:n :}
   c [char] . = if at POINT ! else c [char] 0 - DIGIT+ then ;

\ An unsigned literal: digits, one point, digits.
: READ-LITERAL ( str -- ) {: s:str :}
   0 DIGITS BIGNUM:SET  0 CHUNK !  0 CHUNK-LEN !
   s STR:LEN 0 ?do s STR:DATA i + c@ i READ-BYTE loop FLUSH
   s STR:LEN POINT @ - 1- FRACTION !
   1 TENS BIGNUM:SET  FRACTION @ TENS TENFOLD ;

: EXP-FIELD ( n -- n ) 52 rshift $7FF and ;
: SIGNIFICAND ( n -- n )
   dup $FFFFFFFFFFFFF and swap EXP-FIELD 0<>
   if $10000000000000 or then ;
: EXPONENT ( n -- n ) EXP-FIELD 1 max 1075 - ;

\ -1, 0 or 1 as k V is below, at or above c 2^e.
: ORDER ( n n n -- n ) {: k:n c:n e:n :}
   DIGITS SCALED COPY-NAT  k SCALED BIGNUM:MUL
   e negate 0 max SCALED BIGNUM:SHL
   c FACTOR BIGNUM:SET  FACTOR TENS BOUND BIGNUM:PRODUCT
   e 0 max BOUND BIGNUM:SHL
   SCALED BOUND BIGNUM:COMPARE ;

: EVEN? ( n -- bool ) 1 and 0= ;

: ABOVE-LOW? ( n -- bool ) {: bits:n :}
   bits SIGNIFICAND {: m:n :}  bits EXPONENT {: e:n :}
   m 0= if true exit then
   m $10000000000000 = bits EXP-FIELD 1 > and
   if 4 m 4 * 1- e else 2 m 2 * 1- e then ORDER {: r:n :}
   r 0 > r 0= m EVEN? and or ;

: BELOW-HIGH? ( n -- bool ) {: bits:n :}
   bits SIGNIFICAND {: m:n :}
   2 m 2 * 1+ bits EXPONENT ORDER {: r:n :}
   r 0< r 0= m EVEN? and or ;

\ Whether bits, sign clear, are the read literal correctly rounded.
: ROUNDED? ( n -- bool ) {: bits:n :}
   bits EXP-FIELD $7FF = if false exit then
   bits ABOVE-LOW? bits BELOW-HIGH? and ;

: PAST-RANGE? ( -- bool ) 2 $3FFFFFFFFFFFFF 971 ORDER 0 >= ;

: EXACT? ( str n -- bool ) {: s:str bits:n :}
   s READ-LITERAL bits ROUNDED? ;


\ A minus sign, then the literal.
4096 constant SPELLING-CAP
SPELLING-CAP BUFFER: SPELLING
variable LEN
SPELLING-CAP BUFFER: SAVED
variable SAVED-LEN

: LIT ( -- ^u8 ) SPELLING 1+ ;
: LITERAL ( -- str ) LIT LEN @ >str ;
: NEGATIVE ( -- str )
   [char] - SPELLING c! SPELLING LEN @ 1+ >str ;
: PUT ( u8 -- ) LIT LEN @ + c! 1 LEN +! ;
: PUT-DIGIT ( n -- ) [char] 0 + >U8 PUT ;

\ What NUMERAL:READ got wrong reading s, empty for nothing.
: FAULT ( str bool bool -- str ) {: s:str past:bool neg:bool :}
   s NUMERAL:READ drop {: bits:n flt:bool ok:bool :}
   past if
      ok if s" accepted past the largest double" exit then
      s" " exit
   then
   ok 0= if s" rejected" exit then
   flt 0= if s" read as an integer" exit then
   bits 0< bool>n neg bool>n <> if s" wrong sign" exit then
   bits $7FFFFFFFFFFFFFFF and ROUNDED? 0=
   if s" not correctly rounded" else s" " then ;

: EXPECT ( str -- ) {: fault:str :}
   T-NEXT fault STR:LEN 0<> if fault T-ASSERT-DETAIL then ;

: CHECK ( -- )
   LITERAL {: s:str :}
   s READ-LITERAL PAST-RANGE? {: past:bool :}
   past if 1 PAST +! then
   s T-LABEL s past false FAULT EXPECT
   NEGATIVE {: n:str :}
   n T-LABEL n past true FAULT EXPECT ;


variable RUN-START
variable RUN-END
variable RUN-DIGIT

: RANDOM-DIGIT ( n -- n ) {: at:n :}
   at RUN-START @ >= at RUN-END @ < and
   if RUN-DIGIT @ else 10 BELOW then ;

\ A run of zeros or nines centred in the digits, or none.
: PLACE-RUN ( n bool -- ) {: total:n run?:bool :}
   run? 0= if 0 RUN-START ! 0 RUN-END ! exit then
   total 2 / 1+ BELOW 1+ {: run:n :}
   total run - 2 / dup RUN-START ! run + RUN-END !
   2 BELOW 9 * RUN-DIGIT ! ;

: RANDOM-LITERAL ( bool -- ) {: run?:bool :}
   331 BELOW {: whole:n :}  1100 BELOW 1+ whole + {: total:n :}
   total run? PLACE-RUN  0 LEN !
   total 0 ?do
      i whole = if [char] . PUT then
      i RANDOM-DIGIT PUT-DIGIT
   loop ;

: RANDOM-LITERALS ( -- )
   2000 0 ?do
      i EVEN? RANDOM-LITERAL CHECK 1 RANDOMS +!
   loop ;


\ A natural's decimal digits, at the end of DEC-TEXT.
1024 constant DEC-CAP
DEC-CAP BUFFER: DEC-TEXT
variable DEC-LEN

: DEC-END ( -- ^u8 ) DEC-TEXT DEC-CAP + ;

\ The nine digits of v that end count digits before DEC-END.
: CHUNK-TEXT ( n n -- ) {: v:n count:n :}
   DEC-END count - 9 - {: at:^ :}
   v 9 0 ?do 10 /mod swap [char] 0 + >U8 at 8 i - + c! loop drop ;

\ big mod 10^9, big divided by 10^9.
: NEXT-CHUNK ( ^n -- n ) {: big:^ :}
   big QUOT COPY-NAT  BILLION QUOT BIGNUM:DIV drop
   QUOT WORK COPY-NAT  BILLION WORK BIGNUM:MUL
   WORK big BIGNUM:DIFF  big BIGNUM:CELL
   QUOT big COPY-NAT ;

: LEADING-ZERO? ( n -- bool ) {: count:n :}
   count 0 > if DEC-END count - c@ [char] 0 = else false then ;

\ Consumes big, which is above zero.
: TO-DECIMAL ( ^n -- ) {: big:^ :}
   0 begin big @ 0<> while
      big NEXT-CHUNK over CHUNK-TEXT 9 +
   repeat
   begin dup LEADING-ZERO? while 1- repeat DEC-LEN ! ;

: DEC-DIGIT ( n -- u8 ) DEC-END DEC-LEN @ - + c@ ;

\ (2m+1) 2^(e-1) of bits into HALF as an integer, and its count of fraction
\ digits k: below one it is (2m+1) 5^k / 10^k for k = 1-e.
: HALF-POINT ( n -- n ) {: bits:n :}
   bits SIGNIFICAND 2 * 1+ HALF BIGNUM:SET
   bits EXPONENT 1- {: e:n :}
   e 0 >= if e HALF BIGNUM:SHL 0 exit then
   e negate {: k:n :}
   k 13 / 0 ?do 1220703125 HALF BIGNUM:MUL loop
   k 13 mod POW5 HALF BIGNUM:MUL  k ;

\ The digits with a point k from the right, ".0" after them for k = 0.
: POINTED ( n -- ) {: k:n :}
   DEC-LEN @ {: count:n :}
   k count >= if
      [char] 0 PUT [char] . PUT
      k count - 0 ?do [char] 0 PUT loop
   then
   count 0 ?do
      k count < i count k - = and if [char] . PUT then
      i DEC-DIGIT PUT
   loop
   k 0= if [char] . PUT [char] 0 PUT then ;

\ The halfway point between bits and the next double up.
: HALFWAY ( n -- )
   0 LEN !  HALF-POINT {: k:n :}  HALF TO-DECIMAL  k POINTED ;

: SAVE ( -- )
   LIT SAVED LEN @ BYTE-COPY  LEN @ SAVED-LEN ! ;
: RESTORE ( -- )
   SAVED LIT SAVED-LEN @ BYTE-COPY  SAVED-LEN @ LEN ! ;

\ Takes one from the digit at; true when nothing borrows.
: TAKE-ONE? ( ^u8 -- bool ) {: at:^ :}
   at c@ {: c:n :}
   c [char] . = if false exit then
   c [char] 0 = if [char] 9 at c! false exit then
   c 1- >U8 at c! true ;

\ One less in the last place; the literal is above zero.
: LOWER-LAST ( -- )
   LEN @ begin 1- LIT over + TAKE-ONE? until drop ;

: COUNT-SIGNIFICANT ( n n -- n ) {: count:n c:n :}
   c [char] . = if count exit then
   count 0 > c [char] 0 <> or if count 1+ else count then ;

: SIGNIFICANT ( -- n )
   0 LEN @ 0 ?do LIT i + c@ COUNT-SIGNIFICANT loop ;

: APPEND-DIGIT ( -- ) 9 BELOW 1+ PUT-DIGIT ;

: PAST-800 ( -- )
   800 SIGNIFICANT - 0 ?do [char] 0 PUT loop APPEND-DIGIT ;

: BOUNDARY ( -- ) CHECK 1 BOUNDARIES +! ;
: VARIANT ( [ -- ] -- ) RESTORE execute BOUNDARY ;

: FAMILY ( n -- )
   HALFWAY SAVE BOUNDARY
   [: APPEND-DIGIT ;] VARIANT
   [: LOWER-LAST ;] VARIANT
   [: PAST-800 ;] VARIANT ;

\ Finite and below the largest.
: RANDOM-DOUBLE ( -- n )
   NEXT-RANDOM 1 rshift $7FEFFFFFFFFFFFFF mod ;

\ The least subnormal's halfway point, 1.0's lower one, the largest finite's,
\ then random.
: BOUNDARY-LITERALS ( -- )
   0 FAMILY  $3FEFFFFFFFFFFFFF FAMILY  $7FEFFFFFFFFFFFFF FAMILY
   200 0 ?do RANDOM-DOUBLE FAMILY loop ;


\ Vectors rounded by Python's float.
: FIXED ( str n -- ) {: s:str want:n :}
   s T-LABEL s NUMERAL:READ drop {: bits:n flt:bool ok:bool :}
   ok TTRUE flt TTRUE bits want T=
   s STR:DATA c@ [char] - = if 1 else 0 then {: sign:n :}
   s STR:DATA sign + s STR:LEN sign - >str
   want $7FFFFFFFFFFFFFFF and EXACT? TTRUE ;

: VECTORS ( -- )
   s" 0.0020000000000000018" $3F60624DD2F1AA00 FIXED
   s" -0.0085031157383406233" $BF816A14E0150B84 FIXED
   s" 9223372036854775808.0" $43E0000000000000 FIXED ;

: SUMMARY ( -- )
   s" decimal-literals: " type RANDOMS @ FMT:.INT
   s"  random, " type BOUNDARIES @ FMT:.INT
   s"  boundary and 3 fixed literals checked in both signs, " type
   PAST @ FMT:.INT s"  past the largest double" type cr ;


$2545F4914F6CDD1D SEED !
T-RESET
VECTORS
RANDOM-LITERALS
BOUNDARY-LITERALS
SUMMARY
T-REPORT

;package
