\ png-test.f - PNG:DECODE-RGB, PNG:SIZE and PNG:PIXELS-PER-METRE on PNGs the
\ test assembles: chunks framed and checked with ZLIB, rows behind filter
\ byte 0.
\ Run: bin/hb --load src/lib/png-test.f

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/be.f
require src/lib/zlib.f
require src/lib/reason.f
require src/lib/png.f

package PNG-TEST
private

2 constant COLOUR-RGB
4 constant COLOUR-GREY-ALPHA
\ pHYs units: 0 states only the aspect ratio, 1 is the metre.
0 constant UNIT-UNKNOWN
1 constant UNIT-METRE

: FRESH ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: SIGNATURE$ ( -- str ) s\" \x89PNG\r\n\x1A\n" ;
\ Bit depth 8.
: DEPTH$ ( -- str ) s\" \x08" ;
\ Compression, filter and interlace methods 0.
: METHODS$ ( -- str ) s\" \x00\x00\x00" ;

: U32+ ( n ^VEC:vector<u8> -- )
   {: x:n v:^ :}
   x v 4 VEC:EXTEND SPAN:$ STR:DATA BE:U32! ;

: BYTE+ ( n ^VEC:vector<u8> -- )
   {: x:n v:^ :}
   x >U8 v 1 VEC:EXTEND SPAN:$ STR:DATA c! ;

\ Length, type, data, and the CRC-32 of type and data.
: CHUNK ( str str ^VEC:vector<u8> -- )
   {: kind:str data:str v:^ :}
   data STR:LEN v U32+
   kind v VEC:APPEND  data v VEC:APPEND
   kind ZLIB:CRC32 data ZLIB:CRC32-FEED v U32+ ;

: IHDR ( n n n ^VEC:vector<u8> -- )
   {: w:n h:n colour:n v:^ :}
   FRESH {: hdr:^ :}
   w hdr U32+  h hdr U32+
   DEPTH$ hdr VEC:APPEND  colour hdr BYTE+  METHODS$ hdr VEC:APPEND
   s" IHDR" hdr VEC:BYTES v CHUNK
   hdr VEC:DELETE ;

: IDAT ( str ^VEC:vector<u8> -- )
   {: rows:str v:^ :}
   FRESH {: packed:^ :}
   rows packed ZLIB:DEFLATE-FRAMED
   s" IDAT" packed VEC:BYTES v CHUNK
   packed VEC:DELETE ;

\ Pixels per unit on x and y, and the unit.
: PHYS ( n n n ^VEC:vector<u8> -- )
   {: x:n y:n unit:n v:^ :}
   FRESH {: data:^ :}
   x data U32+  y data U32+  unit data BYTE+
   s" pHYs" data VEC:BYTES v CHUNK
   data VEC:DELETE ;

\ A fresh vector holding a PNG's signature and IHDR.
: HEAD ( n n n -- ^VEC:vector<u8> )
   {: w:n h:n colour:n :}
   FRESH {: v:^ :}
   SIGNATURE$ v VEC:APPEND
   w h colour v IHDR
   v ;

\ Rows of 8-bit samples, each starting with filter byte 0.
: TAIL ( str ^VEC:vector<u8> -- )
   {: rows:str v:^ :}
   rows v IDAT
   s" IEND" s" " v CHUNK ;

: PNG ( n n n str -- ^VEC:vector<u8> )
   {: w:n h:n colour:n rows:str :}
   w h colour HEAD {: v:^ :}
   rows v TAIL
   v ;

: RGB-ROWS$ ( -- str )
   s\" \x00\xFF\x00\x00\x00\xFF\x00\x00\x00\x00\xFF\x0A\x14\x1E" ;
: RGB-PIXELS$ ( -- str )
   s\" \xFF\x00\x00\x00\xFF\x00\x00\x00\xFF\x0A\x14\x1E" ;
\ Grey 40 opaque, 80 transparent, C0 opaque.
: GREY-ROWS$ ( -- str ) s\" \x00\x40\xFF\x80\x00\xC0\xFF" ;
: GREY-PIXELS$ ( -- str ) s\" \x40\x40\x40\xFF\xFF\xFF\xC0\xC0\xC0" ;

\ Decodes the PNG into a vector that held other bytes, which it replaces.
: DECODES ( ^VEC:vector<u8> n n str -- )
   {: png:^ w:n h:n want:str :}
   FRESH {: out:^ :}
   s" stale" out VEC:APPEND
   png VEC:BYTES out PNG:DECODE-RGB
   h T=  w T=
   out VEC:BYTES want T$=
   out VEC:DELETE  png VEC:DELETE ;

: RGB ( -- )
   s" an RGB PNG decodes to its rows, top first" T-LABEL
   2 2 COLOUR-RGB RGB-ROWS$ PNG 2 2 RGB-PIXELS$ DECODES ;

: GREY-ALPHA ( -- )
   s" grey with alpha decodes to RGB on white" T-LABEL
   3 1 COLOUR-GREY-ALPHA GREY-ROWS$ PNG 3 1 GREY-PIXELS$ DECODES ;

\ The RGB PNG's first bytes, as many as the quotation makes of its length,
\ throw PNG:E-DATA and leave the vector empty.
: CUT ( [ n -- n ] -- )
   {: keep :}
   2 2 COLOUR-RGB RGB-ROWS$ PNG {: png:^ :}
   FRESH {: out:^ :}
   s" stale" out VEC:APPEND
   png VEC:SPAN  png VEC:COUNT keep execute  SPAN:TAKE SPAN:$ {: cut:str :}
   [: cut out PNG:DECODE-RGB drop drop ;] PNG:E-DATA TTHROWSQ
   out VEC:COUNT 0 T=
   out VEC:DELETE  png VEC:DELETE ;

\ 20 bytes end inside IHDR; 20 short of the end is inside IDAT, before IEND.
: TRUNCATED ( -- )
   s" bytes cut inside the header throw PNG:E-DATA" T-LABEL
   [: drop 20 ;] CUT
   s" bytes cut inside the pixel data throw PNG:E-DATA" T-LABEL
   [: 20 - ;] CUT ;

\ A million pixels square take 3 TB as RGB, past libpng's 4 GiB, though each
\ side is within libpng's limit of a million.
: TOO-LARGE ( -- )
   s" pixels past 4 GiB throw PNG:E-DATA" T-LABEL
   1000000 1000000 COLOUR-RGB RGB-ROWS$ PNG {: png:^ :}
   FRESH {: out:^ :}
   s" stale" out VEC:APPEND
   [: png VEC:BYTES out PNG:DECODE-RGB drop drop ;] PNG:E-DATA TTHROWSQ
   out VEC:COUNT 0 T=
   out VEC:DELETE  png VEC:DELETE ;

\ The grey PNG of three by one pixels with a pHYs of x and y per unit.
: PHYS-PNG ( n n n -- ^VEC:vector<u8> )
   {: x:n y:n unit:n :}
   3 1 COLOUR-GREY-ALPHA HEAD {: v:^ :}
   x y unit v PHYS
   GREY-ROWS$ v TAIL
   v ;

\ The PNG is three pixels by one and states x and y pixels per metre.
: STATES ( ^VEC:vector<u8> n n -- )
   {: png:^ x:n y:n :}
   png VEC:BYTES PNG:SIZE  1 T=  3 T=
   png VEC:BYTES PNG:PIXELS-PER-METRE  y T=  x T=
   png VEC:DELETE ;

: RESOLUTION ( -- )
   s" a pHYs in metres gives its pixels per metre" T-LABEL
   5387 2835 UNIT-METRE PHYS-PNG 5387 2835 STATES
   s" a PNG with no pHYs gives 0 0" T-LABEL
   3 1 COLOUR-GREY-ALPHA GREY-ROWS$ PNG 0 0 STATES
   s" a pHYs of unknown unit gives 0 0" T-LABEL
   5387 2835 UNIT-UNKNOWN PHYS-PNG 0 0 STATES ;

\ A PNG whose signature's second byte is Q in place of P.
: MISSIGNED ( -- ^VEC:vector<u8> )
   5387 2835 UNIT-METRE PHYS-PNG {: v:^ :}
   [char] Q v VEC:BYTES STR:DATA 1 + c!
   v ;

\ The probes state libpng's message on the throw, in place of a log line.
: NOT-PNG ( -- ) PNG:E-DATA REASON:TEXT$ s" Not a PNG file" T$= ;

: WRONG-SIGNATURE ( -- )
   MISSIGNED {: png:^ :}
   s" a wrong signature throws PNG:E-DATA for the size" T-LABEL
   [: png VEC:BYTES PNG:SIZE drop drop ;] PNG:E-DATA TTHROWSQ  NOT-PNG
   s" a wrong signature throws PNG:E-DATA for the resolution" T-LABEL
   [: png VEC:BYTES PNG:PIXELS-PER-METRE drop drop ;]
   PNG:E-DATA TTHROWSQ  NOT-PNG
   png VEC:DELETE ;

public
: RUN ( -- )
   T-RESET
   RGB GREY-ALPHA TRUNCATED TOO-LARGE RESOLUTION WRONG-SIGNATURE
   T-REPORT ;
;package

PNG-TEST:RUN
