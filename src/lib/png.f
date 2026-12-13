\ png.f - a PNG decoded into 8-bit sRGB RGB rows by libpng16's simplified read
\ API, and its size and resolution read from its header. libpng converts
\ every colour type and depth to three bytes a pixel and composites any
\ alpha onto white, the colour of a page. Every failure throws E-DATA.
\ DECODE-RGB's is logged first, with libpng's message where libpng rejected
\ the bytes. SIZE and PIXELS-PER-METRE are probes their callers catch to go
\ on: theirs is stated on the throw, libpng's message as REASON:TEXT$, and
\ not logged.
\ STORAGE CLASS. SCOPE-OWNED: a call's png_image is a MEM:WITH-RECORD record,
\ and libpng's state in it is freed when the call returns or throws.

require src/lib/error.f
require src/lib/le.f
require src/lib/be.f
require src/lib/ffi-abi.f
require src/lib/memory.f
require src/lib/vector.f
require src/lib/log.f
require src/lib/reason.f
require src/lib/zlib.f

package PNG

private
-10100 constant E-FIRST
-10109 constant E-LAST

public
-10100 s" PNG bytes libpng cannot read, or pixels past its 4 GiB limit; the log line or the reason says which"
   ERROR:CODE E-DATA

private

\ png_image: the control pointer, seven png_uint_32 (a C unsigned int on every
\ target, Windows too) and a 64-byte message, 100 bytes padded to 104.
STRUCTURE image OPAQUE
   BUFFER bytes 104
;STRUCTURE

8 constant VERSION-AT
12 constant WIDTH-AT
16 constant HEIGHT-AT
20 constant FORMAT-AT
36 constant MESSAGE-AT
1 constant IMAGE-VERSION
\ PNG_FORMAT_RGB: colour, no alpha, 8-bit sRGB.
2 constant FORMAT-RGB
3 constant RGB-BYTES
\ libpng holds a decoded image's bytes in 32 bits.
$FFFFFFFF constant U32-MAX

\ A chunk is its data's length, its type, the data and the CRC-32 of type
\ and data, four bytes each but the data; the first follows the signature.
8 constant SIGNATURE-BYTES
4 constant FIELD-BYTES
\ pHYs: pixels per unit on x and y, then the unit, 1 for the metre.
9 constant PHYS-BYTES
8 constant UNIT-AT
1 constant UNIT-METRE

VERSIONED-LIBRARY png16 16
FUNCTION: C-BEGIN png_image_begin_read_from_memory
   ( ^u8 str -- i32 ) ;FUNCTION
FUNCTION: C-FINISH png_image_finish_read
   ( ^u8 ^u8 ^u8 i32 ^u8 -- i32 ) ;FUNCTION
FUNCTION: C-FREE png_image_free ( ^u8 -- ) ;FUNCTION

\ png_color, red, green and blue.
: WHITE ( -- ^u8 ) s\" \xFF\xFF\xFF" STR:DATA ;
: NULL-ARG ( -- ^u8 ) NULL-PTR BYTE-VIEW ;

: U32-AT ( ^u8 n -- n ) + LE:U32@ ;

: LOG-OPEN ( -- ) LOG:ERROR s" png" LOG:LINE ;

\ libpng ends its message with a NUL inside the 64 bytes.
: MESSAGE$ ( ^u8 -- str ) MESSAGE-AT + dup ZLEN >str ;

\ DECODE-RGB's failure, logged.
: FAIL ( ^u8 -- )
   MESSAGE$ {: msg:str :}
   LOG-OPEN msg LOG:TEXT+ LOG:;LINE
   E-DATA throw ;

\ A probe's failure, stated.
: STOP ( ^u8 -- )
   REASON:OPEN  MESSAGE$ REASON:APPEND  E-DATA REASON:STOP ;

: TOO-LARGE ( n n -- )
   {: w:n h:n :}
   LOG-OPEN w LOG:INT+ s"  by " LOG:TEXT+ h LOG:INT+
   s"  pixels take more than 4 GiB as RGB" LOG:TEXT+ LOG:;LINE
   E-DATA throw ;

\ Sets the image's version and has libpng read the signature and every
\ chunk before the first IDAT; a rejection runs fail, FAIL or STOP.
: OPEN ( ^u8 str [ ^u8 -- ] -- )
   {: p:^ src:str fail :}
   IMAGE-VERSION p VERSION-AT + LE:U32!
   p src C-BEGIN 0= if p fail execute then ;

: SIDES ( ^u8 -- n n )
   {: p:^ :}
   p WIDTH-AT U32-AT  p HEIGHT-AT U32-AT ;

\ The size check is libpng's own, made before the vector grows. Stride 0
\ packs the rows, top row first.
: FINISH ( ^u8 ^VEC:vector<u8> -- n n )
   {: p:^ v:^ :}
   FORMAT-RGB p FORMAT-AT + LE:U32!
   p SIDES {: w:n h:n :}
   h U32-MAX w RGB-BYTES * / > if w h TOO-LARGE then
   v w h * RGB-BYTES * VEC:RESIZE-N
   p WHITE v VEC:BYTES STR:DATA 0 NULL-ARG C-FINISH
   0= if p FAIL then
   w h ;

\ png_image_free is a no-op on an image libpng has freed already.
: READ ( ^image str ^VEC:vector<u8> -- n n )
   {: img:^ src:str v:^ :}
   img BYTE-VIEW {: p:^ :}
   p src ['] FAIL OPEN
   [: p v FINISH ;] [: p C-FREE ;] finally ;

: HEADER ( ^image str -- n n )
   {: img:^ src:str :}
   img BYTE-VIEW {: p:^ :}
   p src ['] STOP OPEN
   [: p SIDES ;] [: p C-FREE ;] finally ;

\ The type and data of the chunk at byte n, empty where its frame passes
\ the end of the bytes.
: CHUNK ( str n -- str )
   {: src:str at:n :}
   at FIELD-BYTES 3 * + src STR:LEN > if s" " exit then
   src STR:DATA at + BE:U32@ {: len:n :}
   at len + FIELD-BYTES 3 * + src STR:LEN > if s" " exit then
   src at FIELD-BYTES + len FIELD-BYTES + STR:SLICE ;

: KIND ( str -- str ) 0 FIELD-BYTES STR:SLICE ;

: BODY ( str -- str )
   {: c:str :}
   c FIELD-BYTES c STR:LEN FIELD-BYTES - STR:SLICE ;

\ The CRC-32 after a chunk's type and data matches them.
: INTACT? ( str -- bool )
   {: c:str :}
   c STR:DATA c STR:LEN + BE:U32@  c ZLIB:CRC32 = ;

\ libpng skips a pHYs of another length or a wrong CRC-32.
: PHYS? ( str -- bool )
   {: c:str :}
   c KIND s" pHYs" STR:= 0= if false exit then
   c STR:LEN FIELD-BYTES PHYS-BYTES + <> if false exit then
   c INTACT? ;

\ The data of the first pHYs libpng reads, from the chunk at byte n on,
\ empty when none comes before IDAT, after which libpng reads none.
: PHYS ( str n -- str )
   {: src:str at:n :}
   src at CHUNK {: c:str :}
   c STR:LEN 0= if s" " exit then
   c KIND s" IDAT" STR:= if s" " exit then
   c PHYS? if c BODY exit then
   src at c STR:LEN + FIELD-BYTES 2 * + RECURSE ;

: METRES ( str -- n n )
   {: data:str :}
   data STR:DATA UNIT-AT + c@ UNIT-METRE <> if 0 0 exit then
   data STR:DATA BE:U32@  data STR:DATA FIELD-BYTES + BE:U32@ ;

: DECODE ( str ^VEC:vector<u8> -- n n )
   {: src:str v:^ :}
   [type] image [: src v READ ;] MEM:WITH-RECORD ;

public

\ Replaces the vector's bytes with the PNG's pixels as 8-bit RGB rows, top row
\ first, no padding, and answers its width and height. The source must not
\ lie in the vector's block. On a throw the vector is empty.
: DECODE-RGB ( str ^VEC:vector<u8> -- n n )
   {: src:str v:^ :}
   [: src v DECODE ;] catch {: rc:n :}
   rc 0<> if v 0 VEC:RESIZE rc throw then ;

\ Answers the PNG's width and height in pixels, from its IHDR.
: SIZE ( str -- n n )
   {: src:str :}
   [type] image [: src HEADER ;] MEM:WITH-RECORD ;

\ Answers the PNG's pixels per metre on x and y, from its pHYs, or 0 0 when
\ it has none or states its unit as unknown. libpng reads the header first,
\ as for SIZE.
: PIXELS-PER-METRE ( str -- n n )
   {: src:str :}
   src SIZE drop drop
   src SIGNATURE-BYTES PHYS {: data:str :}
   data STR:LEN 0= if 0 0 exit then
   data METRES ;

;package
