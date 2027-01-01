require src/lib/png-write.f
require src/lib/png.f
require src/lib/spool.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/zlib.f
require src/lib/test/assert.f
package PNG-WRITE-TEST
private
EXPORT PNG:CHUNK
EXPORT PNG:INTACT?
: SAMPLES ( ^PNG-WRITE:writer -- ) {: w:^ :}
   w s\" \xFF\x00\x00" s" " PNG-WRITE:APPEND
   w s\" \x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF" s" " PNG-WRITE:APPEND ;
: RGB ( fd -- ) 2 2 3 8 false ['] SAMPLES PNG-WRITE:WITH ;
: ALPHA-SAMPLES ( ^PNG-WRITE:writer -- ) {: w:^ :}
   w s\" \x12\x34\x56\x78\x9A\xBC" s\" \xAB\xCD\x90\xEF\x01\x23" PNG-WRITE:APPEND
   w s\" \xDE\xF0" s\" \x45\x67" PNG-WRITE:APPEND ;
: ALPHA ( fd -- ) 2 2 1 16 true ['] ALPHA-SAMPLES PNG-WRITE:WITH ;
: IDATS ( str ^VEC:vector<u8> -- ) {: png:str out:^ :}
   8 begin {: at:n :}
      png at CHUNK {: c:str :} c STR:LEN 4 >= TTRUE c INTACT? TTRUE
      c 0 4 STR:SLICE s" IEND" STR:= if exit then
      c 0 4 STR:SLICE s" IDAT" STR:= if c 4 c STR:LEN 4 - STR:SLICE out VEC:APPEND then
      at c STR:LEN 8 + +
   again ;
: CHECK-ALPHA ( str ^ARENA:arena -- ) {: png:str ar:^ :}
   png STR:DATA 24 + c@ 16 T= png STR:DATA 25 + c@ 4 T=
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: compressed:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   png compressed IDATS compressed VEC:BYTES raw 18 ZLIB:INFLATE-FRAMED
   raw VEC:BYTES s\" \x00\x12\x34\xAB\xCD\x56\x78\x90\xEF\x00\x9A\xBC\x01\x23\xDE\xF0\x45\x67" T$= ;
: TOO-SHORT ( fd -- ) 2 2 3 8 false [: drop ;] PNG-WRITE:WITH ;
: WIDE-SAMPLES ( ^ARENA:arena -- str ) {: ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   1 18000 0 ?do {: seed:n :}
      seed 1664525 * 1013904223 + $FFFFFFFF and {: next:n :}
      next 16 rshift 255 and >U8 v VEC:PUSH c! next
   loop drop v VEC:BYTES ;
: WIDE-IN ( str fd -- ) {: data:str file:fd :}
   file 6000 1 3 8 false [: dup data 0 9000 STR:SLICE s" " PNG-WRITE:APPEND
      data 9000 9000 STR:SLICE s" " PNG-WRITE:APPEND ;] PNG-WRITE:WITH ;
: WIDE ( ^ARENA:arena -- ) {: ar:^ :}
   ar WIDE-SAMPLES {: want:str :}
   ar [: want swap WIDE-IN ;] SPOOL:MAP {: png:str :}
   png s" IDAT" STR:COUNT-SUB 2 >= TTRUE
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   png raw PNG:DECODE-RGB 1 T= 6000 T= raw VEC:BYTES want T$= ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
   ar WIDE
   ar ['] RGB SPOOL:MAP {: png:str :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   png raw PNG:DECODE-RGB 2 T= 2 T= raw VEC:BYTES s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF" T$=
   ar ['] ALPHA SPOOL:MAP ar CHECK-ALPHA
   [: ar ['] TOO-SHORT SPOOL:MAP drop ;] PNG-WRITE:E-DATA TTHROWSQ ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
PNG-WRITE-TEST:MAIN
