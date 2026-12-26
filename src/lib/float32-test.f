\ float32-test.f - exact scalar F32 conversion tests.
\ NARROW's oracle: a double k / 2^29 of the gap above F32 pattern b, k below
\ 2^29, narrows to b below the half gap k = 2^28, to b + 1 above it and to the
\ even one at it; b + 1 past the largest finite pattern is infinity.

require src/lib/test/assert.f
require src/lib/float32.f
require src/lib/ieee754.f
require src/lib/fmt.f
require src/lib/property.f

package F32-TEST
private

$10000000 constant HALF-GAP
1000 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config

: SPECIALS ( -- )
   $47F0000000000000 IEEE754:BITS>F64 F32:NARROW $7F800000 T=
   $C7F0000000000000 IEEE754:BITS>F64 F32:NARROW $FF800000 T=
   $7FF8000000000000 IEEE754:BITS>F64 F32:NARROW $7FC00000 T=
   $7FF0000000000001 IEEE754:BITS>F64 F32:NARROW $7FC00000 T=
   $00000001 F32:WIDEN F32:NARROW $00000001 T=
   $007FFFFF F32:WIDEN F32:NARROW $007FFFFF T=
   $80000001 F32:WIDEN F32:NARROW $80000001 T=
   $7FC12345 F32:WIDEN F32:NARROW $7FC12345 T=
   $7F800001 F32:WIDEN IEEE754:F64>BITS $7FF8000020000000 T= ;

: NEXT-BITS ( n -- n )
   dup 13 lshift xor
   dup 17 rshift xor
   dup 5 lshift xor
   $FFFFFFFF and ;

: QUIET-EXPECTED ( n -- n ) {: bits:n :}
   bits 23 rshift $FF and $FF =
   bits $7FFFFF and 0= 0= and if bits $400000 or exit then
   bits ;

: ROUND-TRIPS ( -- )
   $6D2B79F5
   1024 0 ?do
      NEXT-BITS
      dup F32:WIDEN F32:NARROW
      over QUIET-EXPECTED T=
   loop
   drop ;

: BIT-LENGTH ( n -- n )
   0 swap begin dup 0<> while 1 rshift swap 1+ swap repeat drop ;

\ The F64 bits of n x 2^p, n below 2^53 and p at least -1074.
: F64-BITS ( n n -- n ) {: n:n p:n :}
   n 0= if 0 exit then
   n BIT-LENGTH 1- {: high:n :}
   high p + 1023 + {: field:n :}
   field 1 < if n p 1074 + lshift exit then
   field 52 lshift  n 52 high - lshift $FFFFFFFFFFFFF and or ;

: DRAW-FIELD ( -- n )
   4 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if 1 exit then  kind 2 = if 254 exit then
   254 PROP:RND% 1+ ;

: DRAW-MANTISSA ( -- n )
   3 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if $7FFFFF exit then
   $800000 PROP:RND% ;

: DRAW-NEAR ( -- n )
   4 PROP:RND% {: kind:n :}
   kind 0= if HALF-GAP 1- exit then  kind 1 = if HALF-GAP 1+ exit then
   kind 2 = if 1 exit then
   HALF-GAP 2 * 1- ;

\ k: none, the half gap, one step from it or from either end, or any.
: DRAW-STEP ( -- n )
   4 PROP:RND% {: kind:n :}
   kind 0= if 0 exit then  kind 1 = if HALF-GAP exit then
   kind 2 = if DRAW-NEAR exit then
   HALF-GAP 2 * PROP:RND% ;

: NARROW-NOTE ( n n n -- ) {: bits:n want:n got:n :}
   s" f64 " PROP:NOTE  bits 16 FMT:HEX-WIDTH$ PROP:NOTE
   s"  wants " PROP:NOTE  want 8 FMT:HEX-WIDTH$ PROP:NOTE
   s"  got " PROP:NOTE  got 8 FMT:HEX-WIDTH$ PROP:NOTE ;

\ Below pattern 0, a drawn deeper scale puts the double under the least half
\ gap, down to F64 subnormals: it narrows to a signed zero.
: NARROW-OK? ( -- bool )
   2 PROP:RND% 31 lshift {: sign:n :}
   DRAW-FIELD DRAW-MANTISSA {: field:n mantissa:n :}
   field 23 lshift mantissa or {: b:n :}
   DRAW-STEP {: k:n :}
   b 0= if 2 PROP:RND% 0<> if 896 PROP:RND% 1+ else 0 then else 0 then {: deeper:n :}
   field 0= if mantissa -178 else mantissa $800000 or field 179 - then {: sig:n p:n :}
   deeper 0 > if
      k p deeper - F64-BITS  sign
   else
      sig 29 lshift k + p F64-BITS
      k HALF-GAP >  k HALF-GAP =  b 1 and 1 = and  or if b 1+ else b then sign or
   then {: magnitude:n want:n :}
   magnitude sign 32 lshift or {: bits:n :}
   bits IEEE754:BITS>F64 F32:NARROW {: got:n :}
   bits want got NARROW-NOTE
   got want = ;

public

: RUN ( -- )
   T-RESET
   SPECIALS
   ROUND-TRIPS
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" f32 narrow" T-LABEL  PROPERTY-RUN [: NARROW-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   T-REPORT ;

;package

F32-TEST:RUN
