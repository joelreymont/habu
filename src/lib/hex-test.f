\ hex-test.f - RFC 4648 base16: a 32-byte key's 64 digits in either case and
\ its lowercase encoding, the empty text both ways, a vector of edge bytes,
\ every byte value through ENCODE+ and back, and the odd length and non-hex
\ byte rejections with their reasons.
\ Run: bin/hb --load src/lib/hex-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/hex.f

package HEX-TEST

: NEW-VEC ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

: BYTE@ ( ^VEC:vector<u8> n -- n ) {: v:^ i:n :}
   v VEC:BYTES STR:DATA i + c@ ;

: LOWER-KEY ( -- str )
   s" 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef" ;

: UPPER-KEY ( -- str )
   s" 0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF0123456789ABCDEF" ;

\ Byte i of the key: $01 $23 $45 $67 $89 $AB $CD $EF, repeated.
: KEY-BYTE ( n -- n ) {: i:n :}
   i 8 mod 2 * {: k:n :}
   k 4 lshift k 1+ or ;

: KEY ( -- )
   s" a 64-digit key decodes to 32 bytes in either case" T-LABEL
   NEW-VEC {: lo:^ :}
   NEW-VEC {: up:^ :}
   LOWER-KEY lo HEX:DECODE+
   UPPER-KEY up HEX:DECODE+
   lo VEC:COUNT 32 T=
   32 0 do lo i BYTE@ i KEY-BYTE T= loop
   lo VEC:BYTES up VEC:BYTES T$=
   s" the key's 32 bytes encode to its 64 lowercase digits" T-LABEL
   NEW-VEC {: out:^ :}
   up VEC:BYTES out HEX:ENCODE+
   out VEC:BYTES LOWER-KEY T$=
   lo VEC:DELETE
   up VEC:DELETE
   out VEC:DELETE ;

: EMPTY ( -- )
   s" the empty text appends nothing" T-LABEL
   NEW-VEC {: v:^ :}
   s" " v HEX:DECODE+
   v VEC:COUNT 0 T=
   s" the empty text encodes to nothing" T-LABEL
   s" " v HEX:ENCODE+
   v VEC:COUNT 0 T=
   v VEC:DELETE ;

: ALL-BYTES ( -- )
   s" every byte value encodes to two digits and decodes back" T-LABEL
   NEW-VEC {: src:^ :}
   src 256 VEC:EXTEND-N SPAN:$ STR:DATA {: p :}
   256 0 do i >U8 p i + c! loop
   NEW-VEC {: text:^ :}
   src VEC:BYTES text HEX:ENCODE+
   text VEC:COUNT 512 T=
   NEW-VEC {: back:^ :}
   text VEC:BYTES back HEX:DECODE+
   back VEC:BYTES src VEC:BYTES T$=
   src VEC:DELETE
   text VEC:DELETE
   back VEC:DELETE ;

: EDGES ( -- )
   s" 00ff7F80" T-LABEL
   NEW-VEC {: v:^ :}
   s" 00ff7F80" v HEX:DECODE+
   v VEC:COUNT 4 T=
   v 0 BYTE@ $00 T=
   v 1 BYTE@ $FF T=
   v 2 BYTE@ $7F T=
   v 3 BYTE@ $80 T=
   v VEC:DELETE ;

: SAID ( n str -- ) {: code:n ws:str :}
   code REASON:TEXT$ ws T$=
   REASON:RELEASE ;

: REJECTIONS ( -- )
   NEW-VEC {: v:^ :}
   s" ab" v HEX:DECODE+
   s" an odd count of digits" T-LABEL
   [: s" abc" v HEX:DECODE+ ;] HEX:E-LENGTH TTHROWSQ
   HEX:E-LENGTH s" 1:4: expected an even count of hex digits, found the end of the input; write two hex digits for each byte" SAID
   s" an odd count leaves the vector as it was" T-LABEL
   v VEC:COUNT 1 T=
   s" a byte that is no hex digit" T-LABEL
   [: s" 0g" v HEX:DECODE+ ;] HEX:E-DIGIT TTHROWSQ
   HEX:E-DIGIT s" 1:2: expected a hex digit: 0-9, A-F or a-f, found `g`; write two hex digits for each byte" SAID
   s" a non-hex byte leaves the vector as it was" T-LABEL
   v VEC:COUNT 1 T=
   v 0 BYTE@ $AB T=
   v VEC:DELETE ;

public

: RUN ( -- )
   T-RESET
   KEY EMPTY EDGES ALL-BYTES REJECTIONS ;

;package

HEX-TEST:RUN
T-REPORT
