require src/lib/bmp.f
require src/lib/test/assert.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/le.f
package BMP-TEST
private
: MAKE ( n n n n n n str str ^ARENA:arena -- str ) {: w:n h:n header:n bits:n compression:n used:n extra:str pixels:str ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   14 header + 54 extra STR:LEN + max {: at:n :}
   at pixels STR:LEN + {: size:n :} out size VEC:RESIZE-N
   out VEC:BYTES STR:DATA {: p:^ :} size 0 ?do 0 >U8 p i + c! loop
   66 >U8 p c! 77 >U8 p 1+ c! size p 2 + LE:U32! at p 10 + LE:U32!
   header p 14 + LE:U32! w p 18 + LE:U32! h $FFFFFFFF and p 22 + LE:U32!
   1 p 26 + LE:U16! bits p 28 + LE:U16! compression p 30 + LE:U32!
   used p 46 + LE:U32!
   extra str> p 54 + swap BYTE-COPY pixels str> p at + swap BYTE-COPY out VEC:BYTES ;
: KEEP ( str str ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: rgb:str alpha:str c:^ a:^ :}
   rgb c VEC:APPEND alpha a VEC:APPEND ;
: READ ( str str str n ^ARENA:arena -- ) {: s:str rgb:str alpha:str depth:n ar:^ :}
   s ar BMP:OPEN {: g:^ :}
   g BMP:INFO depth T= 3 T= 2drop
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: c:^ :} ar ARENA:ALLOCATOR VEC:NEW-BYTES {: a:^ :}
   g [: c a KEEP ;] ar BMP:EACH
   c VEC:BYTES rgb T$= a VEC:BYTES alpha T$= ;
: RLE-PALETTE ( -- str ) s\" \x00\x00\x00\x00\x00\x00\xFF\x00\x00\xFF\x00\x00" ;
: RLE-CASES ( ^ARENA:arena -- ) {: ar:^ :}
   4 3 40 8 1 3 RLE-PALETTE s\" \x02\x01\x00\x02\x01\x00\x01\x02\x00\x00\x00\x02\x01\x01\x00\x03\x02\x01\x02\x00\x00\x01" ar MAKE
   s\" \x00\x00\x00\x00\xFF\x00\xFF\x00\x00\x00\xFF\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\xFF\x00\x00\xFF\x00\x00\x00\x00\x00\x00\xFF\x00" s" " 8 ar READ
   5 2 40 4 2 3 RLE-PALETTE s\" \x05\x12\x00\x00\x00\x05\x21\x20\x10\x00\x00\x01" ar MAKE
   s\" \x00\xFF\x00\xFF\x00\x00\x00\xFF\x00\x00\x00\x00\xFF\x00\x00\xFF\x00\x00\x00\xFF\x00\xFF\x00\x00\x00\xFF\x00\xFF\x00\x00" s" " 8 ar READ
   2 2 40 8 1 3 RLE-PALETTE s\" \x00\x01" ar MAKE
   s\" \x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00" s" " 8 ar READ
   [: 2 1 40 8 1 3 RLE-PALETTE s\" \x03\x01\x00\x01" ar MAKE ar BMP:OPEN [: 2drop ;] ar BMP:EACH ;] BMP:E-DATA TTHROWSQ
   [: 4 1 40 8 1 3 RLE-PALETTE s\" \x00\x03\x01\x02" ar MAKE ar BMP:OPEN [: 2drop ;] ar BMP:EACH ;] BMP:E-DATA TTHROWSQ ;
: RLE-WIDE-CHECK ( str str ^n -- ) {: rgb:str mask:str count:^ :}
   mask STR:LEN 0 T= true rgb STR:LEN 3 / 0 ?do
      rgb STR:DATA i 3 * + 3 >str s\" \xFF\x00\x00" STR:= and
   loop TTRUE rgb STR:LEN 3 / count +! ;
: RLE-WIDE ( ^ARENA:arena -- ) {: ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: compressed:^ :}
   78 0 ?do s\" \xFF\x01" compressed VEC:APPEND loop
   s\" \x6E\x01\x00\x01" compressed VEC:APPEND
   20000 1 40 8 1 3 RLE-PALETTE compressed VEC:BYTES ar MAKE ar BMP:OPEN {: g:^ :}
   ar ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   g [: count RLE-WIDE-CHECK ;] ar BMP:EACH count @ 20000 T= ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
   ar RLE-WIDE
   ar RLE-CASES
   2 -2 40 24 0 0 s" " s\" \x00\x00\xFF\x00\xFF\x00\x00\x00\xFF\x00\x00\xFF\xFF\xFF\x00\x00" ar MAKE
   s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\xFF\xFF\xFF" s" " 8 ar READ
   2 1 40 32 0 0 s" " s\" \x03\x02\x01\x00\x06\x05\x04\xFF" ar MAKE
   s\" \x01\x02\x03\x04\x05\x06" s" " 8 ar READ
   2 1 40 16 3 0 s\" \x00\xF8\x00\x00\xE0\x07\x00\x00\x1F\x00\x00\x00" s\" \x00\xF8\xE0\x07" ar MAKE
   s\" \xFF\x00\x00\x00\xFF\x00" s" " 8 ar READ
   3 2 40 4 0 3 s\" \x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\x00" s\" \x21\x00\x00\x00\x01\x20\x00\x00" ar MAKE
   s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\x00\x00\xFF\x00\xFF\x00\xFF\x00\x00" s" " 8 ar READ
   2 1 56 32 3 0 s\" \x00\x00\xFF\x00\x00\xFF\x00\x00\xFF\x00\x00\x00\x00\x00\x00\xFF" s\" \x03\x02\x01\x80\x06\x05\x04\xFF" ar MAKE
   s\" \x01\x02\x03\x04\x05\x06" s\" \x80\xFF" 8 ar READ
   \ BGR10+A2: red=1023, green=0, blue=512, alpha=2/3.
   1 1 56 32 3 0 s\" \x00\x00\xF0\x3F\x00\xFC\x0F\x00\xFF\x03\x00\x00\x00\x00\x00\xC0" s\" \x00\x02\xF0\xBF" ar MAKE
   s\" \xFF\xFF\x00\x00\x80\x20" s\" \xAA\xAA" 16 ar READ
   [: 1 1 40 16 3 0 s\" \x00\xF8\x00\x00\x00\xF8\x00\x00\x1F\x00\x00\x00" s\" \x00\x00\x00\x00" ar MAKE ar BMP:OPEN drop ;] BMP:E-DATA TTHROWSQ ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
BMP-TEST:MAIN
