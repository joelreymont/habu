\ Hand-author small TIFF IFDs; raw expected samples are independent of
\ decompressor and byte order.
require src/lib/tiff.f
require src/lib/test/assert.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/le.f
require src/lib/be.f
require src/lib/zlib.f
require test/lzw-fixture.f
package TIFF-TEST
private
: PUT16 ( n ^u8 bool -- ) {: n:n p:^ little:bool :} little if n p LE:U16! else n p BE:U16! then ;
: PUT32 ( n ^u8 bool -- ) {: n:n p:^ little:bool :} little if n p LE:U32! else n p BE:U32! then ;
: ENTRY ( n n n n ^u8 bool -- ) {: tag:n kind:n count:n value:n p:^ little:bool :}
   tag p little PUT16 kind p 2 + little PUT16 count p 4 + little PUT32
   kind 3 = count 1 = and if value p 8 + little PUT16 else value p 8 + little PUT32 then ;
: SHORT+ ( n n ^u8 bool -- ) {: tag:n value:n p:^ little:bool :}
   tag 3 1 value p little ENTRY ;
: LONG+ ( n n ^u8 bool -- ) {: tag:n value:n p:^ little:bool :}
   tag 4 1 value p little ENTRY ;
: TIFF-X ( bool n n n n n n str str ^ARENA:arena -- str ) {: little:bool compression:n photo:n predictor:n bits:n samples:n extra:n palette:str raw:str ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   11 extra 0<> if 1+ then palette STR:LEN 0<> if 1+ then {: tags:n :} 8 2 + tags 12 * + 4 + {: array:n :}
   array samples 2 * + {: cmap:n :} cmap palette STR:LEN + {: payload:n :}
   out payload raw STR:LEN + VEC:RESIZE-N
   out VEC:BYTES STR:DATA {: p:^ :}
   payload 0 ?do 0 >U8 p i + c! loop
   little if s" II" else s" MM" then str> p swap BYTE-COPY
   42 p 2 + little PUT16 8 p 4 + little PUT32
   tags p 8 + little PUT16
   256 2 p 10 + little LONG+ 257 2 p 22 + little LONG+
   samples 1 = if 258 bits p 34 + little SHORT+
   else samples 2 = if 258 3 2 bits 65536 * bits + p 34 + little ENTRY
      else 258 3 samples array p 34 + little ENTRY then then
   259 compression p 46 + little SHORT+ 262 photo p 58 + little SHORT+
   273 payload p 70 + little LONG+ 277 samples p 82 + little SHORT+
   278 2 p 94 + little LONG+ 279 raw STR:LEN p 106 + little LONG+
   284 1 p 118 + little SHORT+ 317 predictor p 130 + little SHORT+
   samples 0 ?do bits p array + i 2 * + little PUT16 loop
   palette STR:LEN 0<> if 320 3 palette STR:LEN 2 / cmap p 142 + little ENTRY palette str> p cmap + swap BYTE-COPY then
   extra 0<> if 338 extra p 142 + little SHORT+ then
   raw str> p payload + swap BYTE-COPY out VEC:BYTES ;
: TIFF ( bool n n n n n str ^ARENA:arena -- str ) {: little:bool compression:n photo:n predictor:n bits:n samples:n raw:str ar:^ :}
   little compression photo predictor bits samples 0 s" " raw ar TIFF-X ;
: KEEP ( str str ^VEC:vector<u8> ^VEC:vector<u8> -- ) {: rgb:str mask:str c:^ a:^ :}
   rgb c VEC:APPEND mask a VEC:APPEND ;
: READ-ALPHA ( str str str ^ARENA:arena -- ) {: s:str want:str alpha:str ar:^ :}
   s ar TIFF:OPEN {: image:^ :}
   image TIFF:INFO {: w:n h:n colours:n depth:n :} w 2 T= h 2 T= depth 8 = depth 16 = or TTRUE
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: c:^ :} ar ARENA:ALLOCATOR VEC:NEW-BYTES {: a:^ :}
   image [: c a KEEP ;] ar TIFF:EACH c VEC:BYTES want T$= a VEC:BYTES alpha T$= ;
: READ ( str str ^ARENA:arena -- ) {: s:str want:str ar:^ :} s want s" " ar READ-ALPHA ;
: MULTI ( ^ARENA:arena -- str ) {: ar:^ :}
   true 1 1 1 8 1 s\" \x01\x02\x03\x04" ar TIFF {: original:str :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :} original out VEC:APPEND
   original STR:LEN {: at:n :} out at 16 + VEC:RESIZE-N
   out VEC:BYTES STR:DATA {: p:^ :}
   original STR:DATA 78 + LE:U32@ {: pixel:n :}
   273 4 2 at p 70 + true ENTRY 278 1 p 94 + true LONG+ 279 4 2 at 8 + p 106 + true ENTRY
   pixel p at + LE:U32! pixel 2 + p at 4 + + LE:U32!
   2 p at 8 + + LE:U32! 2 p at 12 + + LE:U32! out VEC:BYTES ;
: WIDE-CHECK ( str str ^n -- ) {: color:str alpha:str count:^ :}
   alpha STR:LEN 0 T= true color STR:LEN 2 / 0 ?do
      color STR:DATA i 2 * + BE:U16@ count @ i + 9000 mod = and
   loop TTRUE color STR:LEN 2 / count +! ;
: WIDE ( ^ARENA:arena -- ) {: ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :}
   2 0 ?do s\" \x00\x00" raw VEC:APPEND 8999 0 ?do s\" \x01\x00" raw VEC:APPEND loop loop
   raw VEC:BYTES packed ZLIB:DEFLATE-FRAMED
   true 8 1 2 16 1 packed VEC:BYTES ar TIFF {: s:str :}
   9000 s STR:DATA 18 + LE:U32!
   s ar TIFF:OPEN {: image:^ :}
   ar ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   image [: count WIDE-CHECK ;] ar TIFF:EACH count @ 18000 T= ;
: TRUNCATED ( ^ARENA:arena -- ) {: ar:^ :}
   true 1 1 1 8 1 s\" \x01\x02\x03\x04" ar TIFF {: s:str :}
   s 0 s STR:LEN 1- STR:SLICE ar TIFF:OPEN {: image:^ :}
   image [: 2drop ;] ar TIFF:EACH ;
: FAX-TIFF ( n n n n str ^ARENA:arena -- str ) {: compression:n photo:n fill:n t4:n raw:str ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   out 146 raw STR:LEN + VEC:RESIZE-N out VEC:BYTES STR:DATA {: p:^ :}
   146 0 ?do 0 >U8 p i + c! loop
   s" II" str> p swap BYTE-COPY 42 p 2 + LE:U16! 8 p 4 + LE:U32! 11 p 8 + LE:U16!
   256 2 p 10 + true LONG+ 257 2 p 22 + true LONG+
   258 1 p 34 + true SHORT+ 259 compression p 46 + true SHORT+ 262 photo p 58 + true SHORT+
   266 fill p 70 + true SHORT+ 273 146 p 82 + true LONG+ 277 1 p 94 + true SHORT+
   278 2 p 106 + true LONG+ 279 raw STR:LEN p 118 + true LONG+
   292 t4 p 130 + true LONG+ raw str> p 146 + swap BYTE-COPY out VEC:BYTES ;
: FAX-CASES ( ^ARENA:arena -- ) {: ar:^ :}
   2 0 1 0 s\" \x70\x35\xC0" ar FAX-TIFF s\" \xFF\xFF\x00\x00" ar READ
   2 1 2 0 s\" \x0E\xAC\x03" ar FAX-TIFF s\" \x00\x00\xFF\xFF" ar READ
   3 0 1 0 s\" \x00\x17\x00\x13\x5C" ar FAX-TIFF s\" \xFF\xFF\x00\x00" ar READ
   3 0 1 1 s\" \x00\x1B\x80\x08\x9A\xE0" ar FAX-TIFF s\" \xFF\xFF\x00\x00" ar READ
   4 0 1 0 s\" \x93\x5C\x00\x40\x04" ar FAX-TIFF s\" \xFF\xFF\x00\x00" ar READ ;
: TILE-DATA ( n n bool ^ARENA:arena -- ^VEC:vector<u8> ) {: tile:n across:n alpha:bool ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   16 0 ?do tile across / 16 * i + {: y:n :}
      16 0 ?do tile across mod 16 * i + {: x:n :}
         x y 3 * + 255 and >U8 raw VEC:PUSH c!
         alpha if x 255 and >U8 raw VEC:PUSH c! then
      loop
   loop raw ;
: TILE-MAKE ( n bool n ^ARENA:arena -- str ) {: width:n alpha:bool compression:n ar:^ :}
   width 1- 16 / 1+ {: across:n :} across 2 * {: tiles:n :}
   alpha if 12 else 11 then {: tags:n :}
   8 2 + tags 12 * + 4 + {: arrays:n :} arrays tiles 8 * + {: payload:n :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   out payload VEC:RESIZE-N
   payload 0 ?do 0 >U8 out i VEC:AT c! loop
   tiles 0 ?do
      i across alpha ar TILE-DATA {: raw:^ :} ar ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :}
      compression 8 = if raw VEC:BYTES packed ZLIB:DEFLATE-FRAMED else raw VEC:BYTES packed VEC:APPEND then
      out VEC:COUNT out arrays i 4 * + VEC:AT LE:U32!
      packed VEC:COUNT out arrays tiles 4 * + i 4 * + VEC:AT LE:U32!
      packed VEC:BYTES out VEC:APPEND
   loop
   out VEC:BYTES STR:DATA {: p:^ :}
   s" II" str> p swap BYTE-COPY 42 p 2 + LE:U16! 8 p 4 + LE:U32! tags p 8 + LE:U16!
   256 width p 10 + true LONG+ 257 17 p 22 + true LONG+
   alpha if 258 3 2 $00080008 p 34 + true ENTRY else 258 8 p 34 + true SHORT+ then
   259 compression p 46 + true SHORT+ 262 1 p 58 + true SHORT+
   277 alpha if 2 else 1 then p 70 + true SHORT+ 284 1 p 82 + true SHORT+
   322 16 p 94 + true LONG+ 323 16 p 106 + true LONG+
   324 4 tiles arrays p 118 + true ENTRY 325 4 tiles arrays tiles 4 * + p 130 + true ENTRY
   alpha if 338 2 p 142 + true SHORT+ then out VEC:BYTES ;
: TILE-CHECK ( str str bool n ^n -- ) {: rgb:str mask:str alpha:bool width:n count:^ :}
   alpha if mask STR:LEN rgb STR:LEN T= else mask STR:LEN 0 T= then
   true rgb STR:LEN 0 ?do count @ i + {: pos:n :}
      pos width mod {: x:n :} pos width / {: y:n :}
      rgb STR:DATA i + c@ x y 3 * + 255 and = and
      alpha if mask STR:DATA i + c@ x 255 and = and then
   loop TTRUE rgb STR:LEN count +! ;
: TILE-CASE ( n bool n ^ARENA:arena -- ) {: width:n alpha:bool compression:n ar:^ :}
   width alpha compression ar TILE-MAKE ar TIFF:OPEN {: g:^ :}
   g TIFF:INFO 8 T= 1 T= 17 T= width T=
   ar ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   g [: alpha width count TILE-CHECK ;] ar TIFF:EACH count @ width 17 * T= ;
: PLANE-STRIP ( n n n ^ARENA:arena -- str ) {: plane:n y:n bits:n ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   bits 16 = if raw 4 VEC:RESIZE-N
      plane 1+ 256 * y 16 * + raw 0 VEC:AT BE:U16! 1 raw 2 VEC:AT BE:U16!
   else plane 32 * y 4 * + >U8 raw VEC:PUSH c! 1 >U8 raw VEC:PUSH c! then
   raw VEC:BYTES ;
: PLANAR-MAKE ( n bool n ^ARENA:arena -- str ) {: bits:n alpha:bool compression:n ar:^ :}
   alpha if 4 else 3 then {: samples:n :} alpha if 12 else 11 then {: tags:n :}
   8 2 + tags 12 * + 4 + {: bps:n :} bps samples 2 * + {: offsets:n :}
   offsets samples 8 * + {: sizes:n :} sizes samples 8 * + {: payload:n :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :} out payload VEC:RESIZE-N payload 0 ?do 0 >U8 out i VEC:AT c! loop
   samples 0 ?do
      i {: plane:n :} 2 0 ?do
         plane i bits ar PLANE-STRIP {: raw:str :} ar ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :}
         compression case
            8 OF raw packed ZLIB:DEFLATE-FRAMED ENDOF
            5 OF raw 1 100 ar LZW-FIXTURE:LITERALS packed VEC:APPEND ENDOF
            32773 OF raw STR:LEN 1- >U8 packed VEC:PUSH c! raw packed VEC:APPEND ENDOF
            raw packed VEC:APPEND
         endcase
         plane 2 * i + {: idx:n :} out VEC:COUNT out offsets idx 4 * + VEC:AT BE:U32!
         packed VEC:COUNT out sizes idx 4 * + VEC:AT BE:U32! packed VEC:BYTES out VEC:APPEND
      loop
   loop
   out VEC:BYTES STR:DATA {: p:^ :} s" MM" str> p swap BYTE-COPY 42 p 2 + BE:U16! 8 p 4 + BE:U32! tags p 8 + BE:U16!
   256 2 p 10 + false LONG+ 257 2 p 22 + false LONG+
   258 3 samples bps p 34 + false ENTRY 259 compression p 46 + false SHORT+
   262 2 p 58 + false SHORT+ 273 4 samples 2 * offsets p 70 + false ENTRY
   277 samples p 82 + false SHORT+ 278 1 p 94 + false LONG+ 279 4 samples 2 * sizes p 106 + false ENTRY
   284 2 p 118 + false SHORT+ 317 2 p 130 + false SHORT+ alpha if 338 2 p 142 + false SHORT+ then
   samples 0 ?do bits p bps i 2 * + + BE:U16! loop out VEC:BYTES ;
: PLANAR-CASES ( ^ARENA:arena -- ) {: ar:^ :}
   16 true 8 ar PLANAR-MAKE
   s\" \x01\x00\x02\x00\x03\x00\x01\x01\x02\x01\x03\x01\x01\x10\x02\x10\x03\x10\x01\x11\x02\x11\x03\x11"
   s\" \x04\x00\x04\x01\x04\x10\x04\x11" ar READ-ALPHA
   8 false 5 ar PLANAR-MAKE s\" \x00\x20\x40\x01\x21\x41\x04\x24\x44\x05\x25\x45" ar READ
   8 false 32773 ar PLANAR-MAKE s\" \x00\x20\x40\x01\x21\x41\x04\x24\x44\x05\x25\x45" ar READ
   8 false 1 ar PLANAR-MAKE s\" \x00\x20\x40\x01\x21\x41\x04\x24\x44\x05\x25\x45" ar READ ;
: PLANAR-TILE-DATA ( n n ^ARENA:arena -- str ) {: plane:n tile:n ar:^ :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   16 0 ?do
      tile 2 / 16 * i + {: y:n :} tile 2 mod 16 * {: x:n :}
      plane 32 * x + y 3 * + 255 and >U8 raw VEC:PUSH c!
      15 0 ?do 1 >U8 raw VEC:PUSH c! loop
   loop raw VEC:BYTES ;
: PLANAR-TILE ( ^ARENA:arena -- str ) {: ar:^ :}
   170 {: bps:n :} bps 8 + {: offsets:n :} offsets 64 + {: sizes:n :} sizes 64 + {: payload:n :}
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :} out payload VEC:RESIZE-N payload 0 ?do 0 >U8 out i VEC:AT c! loop
   4 0 ?do i {: plane:n :}
      4 0 ?do
         ar ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :}
         plane i ar PLANAR-TILE-DATA packed ZLIB:DEFLATE-FRAMED
         plane 4 * i + {: idx:n :} out VEC:COUNT out offsets idx 4 * + VEC:AT LE:U32!
         packed VEC:COUNT out sizes idx 4 * + VEC:AT LE:U32! packed VEC:BYTES out VEC:APPEND
      loop
   loop
   out VEC:BYTES STR:DATA {: p:^ :} s" II" str> p swap BYTE-COPY 42 p 2 + LE:U16! 8 p 4 + LE:U32! 13 p 8 + LE:U16!
   256 18 p 10 + true LONG+ 257 17 p 22 + true LONG+ 258 3 4 bps p 34 + true ENTRY
   259 8 p 46 + true SHORT+ 262 2 p 58 + true SHORT+ 277 4 p 70 + true SHORT+
   284 2 p 82 + true SHORT+ 317 2 p 94 + true SHORT+ 322 16 p 106 + true LONG+ 323 16 p 118 + true LONG+
   324 4 16 offsets p 130 + true ENTRY 325 4 16 sizes p 142 + true ENTRY 338 2 p 154 + true SHORT+
   4 0 ?do 8 p bps i 2 * + + LE:U16! loop out VEC:BYTES ;
: PLANAR-TILE-CHECK ( str str ^n -- ) {: rgb:str alpha:str count:^ :}
   rgb STR:LEN alpha STR:LEN 3 * T=
   true alpha STR:LEN 0 ?do count @ i + {: idx:n :}
      idx 18 mod idx 18 / 3 * + {: value:n :} rgb STR:DATA i 3 * + {: p:^ :}
      p c@ value 255 and = and p 1+ c@ value 32 + 255 and = and p 2 + c@ value 64 + 255 and = and
      alpha STR:DATA i + c@ value 96 + 255 and = and
   loop TTRUE alpha STR:LEN count +! ;
: PLANAR-TILE-CASE ( ^ARENA:arena -- ) {: ar:^ :}
   ar PLANAR-TILE ar TIFF:OPEN {: g:^ :}
   ar ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :}
   g [: count PLANAR-TILE-CHECK ;] ar TIFF:EACH count @ 306 T= ;
: CASES ( ^ARENA:arena -- ) {: ar:^ :}
   ar PLANAR-TILE-CASE
   ar PLANAR-CASES
   7 false 1 ar TILE-CASE 18 true 8 ar TILE-CASE
   ar FAX-CASES
   ar WIDE [: ar TRUNCATED ;] TIFF:E-DATA TTHROWSQ
   ar MULTI s\" \x01\x02\x03\x04" ar READ
   true 1 2 1 8 4 2 s" " s\" \x01\x02\x03\x04\x05\x06\x07\x08\x09\x0A\x0B\x0C\x0D\x0E\x0F\x10" ar TIFF-X
   s\" \x01\x02\x03\x05\x06\x07\x09\x0A\x0B\x0D\x0E\x0F" s\" \x04\x08\x0C\x10" ar READ-ALPHA
   false 1 3 1 2 1 0 s\" \xFF\xFF\x00\x00\x00\x00\xFF\xFF\x00\x00\xFF\xFF\x00\x00\xFF\xFF\x00\x00\x00\x00\xFF\xFF\xFF\xFF" s\" \x10\xB0" ar TIFF-X
   s\" \xFF\xFF\x00\x00\x00\x00\x00\x00\xFF\xFF\x00\x00\x00\x00\x00\x00\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF" ar READ
   true 1 0 1 8 1 s\" \x00\x7F\x80\xFF" ar TIFF s\" \xFF\x80\x7F\x00" ar READ
   false 32773 1 1 8 1 s\" \x01\x00\x55\xFF\xAA" ar TIFF s\" \x00\x55\xAA\xAA" ar READ
   true 1 1 1 4 1 s\" \x05\xAF" ar TIFF s\" \x00\x55\xAA\xFF" ar READ
   ar ARENA:ALLOCATOR VEC:NEW-BYTES {: packed:^ :}
   \ Two RGB16 pixels per row, predictor 2 in big endian. Second row resets.
   s\" \x12\x34\x56\x78\x9A\xBC\x00\x01\xFF\xFF\x00\x02\x00\xFF\x00\x10\x00\x01\x00\x01\x00\x02\x00\x03" packed ZLIB:DEFLATE-FRAMED
   false 8 2 2 16 3 packed VEC:BYTES ar TIFF
   s\" \x12\x34\x56\x78\x9A\xBC\x12\x35\x56\x77\x9A\xBE\x00\xFF\x00\x10\x00\x01\x01\x00\x00\x12\x00\x04" ar READ
   true 5 1 1 8 1 s\" \x01\x02\x03\x04" 1 100 ar LZW-FIXTURE:LITERALS ar TIFF s\" \x01\x02\x03\x04" ar READ ;
public
: MAIN ( -- ) T-RESET ['] CASES ARENA:WITH T-REPORT ;
;package
TIFF-TEST:MAIN
