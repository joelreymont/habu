require src/lib/gif.f
require src/lib/test/assert.f
require src/lib/arena.f
require src/lib/fs-mutate.f
require src/lib/fs.f
require src/lib/vector.f
package GIF-TEST
private
: STILL ( -- str ) s\" GIF89a\x02\x00\x02\x00\x81\x00\x00\xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF\x21\xF9\x04\x01\x00\x00\x02\x00\x2C\x00\x00\x00\x00\x02\x00\x02\x00\x00\x02\x01\x44\x02\x34\x05\x00\x3B" ;
: INTERLACE ( -- str ) s\" GIF87a\x01\x00\x05\x00\x81\x00\x00\xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF\x2C\x00\x00\x00\x00\x01\x00\x05\x00\x40\x02\x03\xC4\x14\x53\x00\x3B" ;
: KEEP ( str str ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: rgb:str alpha:str pixels:^ mask:^ :}
   rgb pixels VEC:APPEND alpha mask VEC:APPEND ;
: DECODE ( str str str str ^ARENA:arena -- ) {: s:str scratch:str rgb:str alpha:str ar:^ :}
   s ar GIF:OPEN {: image:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: pixels:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: mask:^ :}
   image scratch [: pixels mask KEEP ;] ar GIF:EACH
   pixels VEC:BYTES rgb T$= mask VEC:BYTES alpha T$= ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
   STILL ar GIF:OPEN {: g:^ :}
   g GIF:SIZE 2 T= 2 T= g GIF:TRANSPARENT? TTRUE
   STILL s" " s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF" s\" \xFF\xFF\x00\xFF" ar DECODE
   s" still-gif" FS:MKTEMP-DIR ar ARENA:COPY {: dir:str :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: path:^ :}
   dir path VEC:APPEND s" /indices" path VEC:APPEND
   [: INTERLACE path VEC:BYTES s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF\xFF\xFF\xFF" s" " ar DECODE
      path VEC:BYTES FS:EXISTS? 0= TTRUE ;] [: dir FS:REMOVE-DIR ;] finally
   [: STILL dup STR:LEN 1- 0 swap STR:SLICE ar GIF:OPEN drop ;] GIF:E-DATA TTHROWSQ ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
GIF-TEST:MAIN
