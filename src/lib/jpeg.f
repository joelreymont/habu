\ Baseline JPEG's scanline codec. Compressed input is borrowed until CLOSE;
\ one output row is reused and never retained by this module. The tiny native
\ boundary exists only to contain libjpeg's nonreturning C error handler.
require src/lib/error.f
require src/lib/ffi-abi.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fd.f

package JPEG
public
-10390 s" JPEG codec rejected the image, format or output" ERROR:CODE E-DATA
private
HB-TARGET-LINUX? [if] LIBRARY $ORIGIN/libhabu-jpeg-rows.so.1 [then]
HB-TARGET-MACOS? [if] LIBRARY $ORIGIN/libhabu-jpeg-rows.1.dylib [then]
HB-TARGET-WINDOWS? [if] LIBRARY $ORIGIN/habu-jpeg-rows.dll [then]
FUNCTION: C-OPEN habu_jpeg_rows_open ( str i32 i32 -- nullable<u8> ) ;FUNCTION
FUNCTION: C-CLOSE habu_jpeg_rows_close ( ^u8 -- ) ;FUNCTION
FUNCTION: C-WIDTH habu_jpeg_rows_width ( ^u8 -- u32 ) ;FUNCTION
FUNCTION: C-HEIGHT habu_jpeg_rows_height ( ^u8 -- u32 ) ;FUNCTION
FUNCTION: C-READ habu_jpeg_rows_read ( ^u8 str -- i32 ) ;FUNCTION
FUNCTION: C-FINISH habu_jpeg_rows_finish ( ^u8 -- i32 ) ;FUNCTION
HB-TARGET-WINDOWS? 0= [if]
FUNCTION: C-WRITE habu_jpeg_write_bgra ( str i32 i32 i32 i32 i32 -- i32 ) ;FUNCTION
[then]
: DECODE ( ^u8 n [ n n -- ] [ str -- ] ^ARENA:arena -- )
   {: decoder:^ channels:n size sink a:^ :}
   decoder C-WIDTH {: w:n :} decoder C-HEIGHT {: h:n :}
   w 0 <= h 0 <= or if E-DATA throw then
   w h size execute
   a ARENA:ALLOCATOR w channels * [type] u8 VEC:NEW-N {: row:^ :}
   h 0 ?do
      decoder row VEC:BYTES C-READ 1 <> if E-DATA throw then
      row VEC:BYTES sink execute
   loop
   decoder C-FINISH 1 <> if E-DATA throw then ;
private
: ROWS-IN ( str n n [ n n -- ] [ str -- ] ^ARENA:arena -- )
   {: bytes:str channels:n transform:n size sink a:^ :}
   bytes channels transform C-OPEN MATCH nullable none OF E-DATA throw ENDOF some OF ENDOF ;MATCH {: decoder:^ :}
   [: decoder channels size sink a DECODE ;] [: decoder C-CLOSE ;] finally ;
public
\ Decode 1 (gray) or 3 (RGB) channels, transform -1 (JPEG marker default),
\ 0 (no transform), 1 (YCbCr to RGB). Dimensions precede rows.
\ Each borrowed row is precisely width*channels bytes, top to bottom.
: ROWS ( str n n [ n n -- ] [ str -- ] -- )
   {: bytes:str channels:n transform:n size sink :}
   channels 1 <> channels 3 <> and transform -1 < or transform 1 > or if E-DATA throw then
   ARENA:NEW {: a:^ :}
   [: bytes channels transform size sink a ROWS-IN ;] [: a ARENA:RELEASE ;] finally ;
HB-TARGET-WINDOWS? [if]
: WRITE-BGRA ( str n n n n fd -- )
   {: pixels:str w:n h:n stride:n quality:n file:fd :} E-DATA throw ;
[then]
HB-TARGET-WINDOWS? 0= [if]
: WRITE-BGRA ( str n n n n fd -- )
   {: pixels:str w:n h:n stride:n quality:n file:fd :}
   w 0 <= h 0 <= or w $7FFFFFFF > or h $7FFFFFFF > or stride $7FFFFFFF > or
   stride w 4 * < or stride pixels STR:LEN h 1 max / > or quality 1 < or quality 100 > or if E-DATA throw then
   pixels w h stride quality file FD>N C-WRITE 1 <> if E-DATA throw then ;
[then]
;package
