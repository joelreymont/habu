require src/lib/gif.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/vector.f
package GIF-TEST
private
: STILL ( -- str ) s\" GIF89a\x02\x00\x02\x00\x81\x00\x00\xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF\x21\xF9\x04\x01\x00\x00\x02\x00\x2C\x00\x00\x00\x00\x02\x00\x02\x00\x00\x02\x01\x44\x02\x34\x05\x00\x3B" ;
: INTERLACE ( -- str ) s\" GIF87a\x01\x00\x05\x00\x81\x00\x00\xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF\x2C\x00\x00\x00\x00\x01\x00\x05\x00\x40\x02\x03\xC4\x14\x53\x00\x3B" ;
: KEEP ( str str ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: rgb:str alpha:str pixels:^ mask:^ :}
   rgb pixels VEC:APPEND alpha mask VEC:APPEND ;
: DECODE ( str str str ^ARENA:arena -- ) {: s:str rgb:str alpha:str ar:^ :}
   s ar GIF:OPEN {: image:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: pixels:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: mask:^ :}
   image [: pixels mask KEEP ;] ar GIF:EACH
   pixels VEC:BYTES rgb T$= mask VEC:BYTES alpha T$= ;
: PARTIAL ( bool ^ARENA:arena -- str ) {: transparent:bool ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s\" GIF89a\x04\x00\x03\x00\x80\x00\x00\x00\x00\xFF\xFF\x00\x00" out VEC:APPEND
   transparent if s\" \x21\xF9\x04\x01\x00\x00\x01\x00" out VEC:APPEND then
   s\" \x2C\x01\x00\x01\x00\x02\x00\x01\x00\x80\x00\xFF\x00\xFF\xFF\xFF\x02\x02\x44\x0A\x00\x3B" out VEC:APPEND out VEC:BYTES ;
: PARTIAL-RGB ( -- str )
   s\" \x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\xFF\x00\xFF\xFF\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF" ;
: PARTIAL-CASES ( ^ARENA:arena -- ) {: ar:^ :}
   false ar PARTIAL {: opaque:str :}
   opaque ar GIF:OPEN GIF:SIZE 3 T= 4 T=
   opaque PARTIAL-RGB s" " ar DECODE
   true ar PARTIAL PARTIAL-RGB s\" \x00\x00\x00\x00\x00\xFF\x00\x00\x00\x00\x00\x00" ar DECODE
   \ Reuse known interlaced frame, offset in a larger logical screen.
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: placed:^ :} INTERLACE placed VEC:APPEND
   placed VEC:BYTES STR:DATA {: p:^ :}
   3 >U8 p 6 + c! 7 >U8 p 8 + c! 2 >U8 p 11 + c!
   1 >U8 p 26 + c! 1 >U8 p 28 + c!
   placed VEC:BYTES s\" \x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\xFF\x00\x00\x00\x00\xFF\x00\x00\xFF\x00\xFF\x00\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\xFF\xFF\xFF\x00\x00\xFF\x00\x00\xFF\xFF\xFF\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\xFF" s" " ar DECODE ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
   ar PARTIAL-CASES
   STILL ar GIF:OPEN {: g:^ :}
   g GIF:SIZE 2 T= 2 T= g GIF:TRANSPARENT? TTRUE
   STILL s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF" s\" \xFF\xFF\x00\xFF" ar DECODE
   INTERLACE s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF\xFF\xFF\xFF" s" " ar DECODE
   [: STILL dup STR:LEN 1- 0 swap STR:SLICE ar GIF:OPEN drop ;] GIF:E-DATA TTHROWSQ ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
GIF-TEST:MAIN
