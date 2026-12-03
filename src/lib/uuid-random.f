\ uuid-random.f - package UUID's RANDOM, which writes a version 4 UUID (RFC
\ 9562 section 5.4) in the text form from two cells of ENTROPY.
\ Apart from src/lib/uuid.f because it needs the OS generator, which Wasm lacks.

require src/lib/entropy.f
require src/lib/error.f
require src/lib/span.f
require src/lib/uuid.f

package UUID
private

\ Writes v's low `digits` nibbles as lower-case hex at `at`.
: PUT-HEX ( n n SPAN:span<u8> n -- )
   {: v:n digits:n s at:n :}
   digits 0 ?do
      s" 0123456789abcdef" STR:DATA
      v digits 1- i - 4 * rshift $F and + c@
      s at i + SPAN:U8!
   loop ;

public

\ The third group's top nibble is the version, 4; the fourth group's top two
\ bits are the variant, 10.
: RANDOM ( SPAN:span<u8> -- n ) {: s :}
   s SPAN:LEN TEXT-BYTES < if E-SPAN-CAPACITY throw then
   ENTROPY:RANDOM ENTROPY:RANDOM {: hi:n lo:n :}
   hi 32 rshift 8 s 0 PUT-HEX
   hi 16 rshift $FFFF and 4 s 9 PUT-HEX
   hi $0FFF and $4000 or 4 s 14 PUT-HEX
   lo 48 rshift $3FFF and $8000 or 4 s 19 PUT-HEX
   lo 12 s 24 PUT-HEX
   [char] - s 8 SPAN:U8!
   [char] - s 13 SPAN:U8!
   [char] - s 18 SPAN:U8!
   [char] - s 23 SPAN:U8!
   TEXT-BYTES ;

;package
