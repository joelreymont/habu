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
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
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
