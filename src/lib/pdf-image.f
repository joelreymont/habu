\ Decode supported native PDF image streams into bounded premultiplied BGRA
\ tiles. The image's encoded bytes and metadata remain in the document; rows
\ and partial colour samples are released when this visit ends.
require src/lib/pdf.f
require src/lib/pdf-text.f
require src/lib/pdf-graphics.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/cursor.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmath.f
require src/lib/jpeg.f

package PDF-IMAGE
private
16384 constant TILE-PIXELS
STRUCTURE decoder OPAQUE DERIVE addr
   FIELD width n
   FIELD height n
   FIELD channels n
   FIELD inverted bool
   FIELD red n
   FIELD green n
   FIELD blue n
   FIELD sample n
   FIELD x n
   FIELD y n
   FIELD start-x n
   FIELD start-y n
   FIELD target n
   FIELD used n
   FIELD pixels ^VEC:vector<u8>
;STRUCTURE
: VALUE ( ^PDF:index str str ^CURSOR:cursor -- str )
   {: ix:^ dict:str key:str c:^ :}
   ix dict key c PDF:MEMBER {: raw:str :} raw STR:LEN 0= if raw exit then
   ix raw c PDF:RESOLVE c PDF:VALUE ;
: PRESENT? ( str -- bool )
   {: value:str :} value STR:LEN 0<> value s" null" STR:= 0= and value s" /None" PDF:NAME= 0= and ;
: REQUIRE-ABSENT ( ^PDF:index str str ^CURSOR:cursor -- )
   VALUE PRESENT? if PDF:E-STREAM-FORM throw then ;
: POLARITY ( str n ^CURSOR:cursor -- bool )
   {: raw:str channels:n c:^ :}
   raw STR:LEN 0= if false exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   channels 0= if 1 else channels then {: n:n :}
   false n 0 ?do {: inverted:bool :}
      c PDF:TOKEN drop PDF:REAL {: lo:r :}
      c PDF:TOKEN drop PDF:REAL {: hi:r :}
      lo 0.0 f= hi 1.0 f= and if inverted
      else channels 0= lo 1.0 f= and hi 0.0 f= and if true else PDF:E-STREAM-FORM throw then then
   loop {: inverted:bool :}
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then inverted ;
: COMPONENT ( r -- n ) 255.0 f* FMATH:FROUND ;
: MASK-COLOUR ( ^PDF-GRAPHICS:colour ^decoder -- )
   {: c:^ d:^ :}
   c PDF--GRAPHICS-COLOUR:COMPONENTS @ case
      1 of c PDF--GRAPHICS-COLOUR:A @ COMPONENT dup d DECODER-RED ! dup d DECODER-GREEN ! d DECODER-BLUE ! endof
      3 of c PDF--GRAPHICS-COLOUR:A @ COMPONENT d DECODER-RED !
         c PDF--GRAPHICS-COLOUR:B @ COMPONENT d DECODER-GREEN ! c PDF--GRAPHICS-COLOUR:C @ COMPONENT d DECODER-BLUE ! endof
      PDF:E-STREAM-FORM throw
   endcase ;
: NEW ( ^PDF:index PDF-TEXT:image ^PDF-GRAPHICS:colour ^ARENA:arena -- ^decoder )
   {: ix:^ image:PDF-TEXT:image colour:^ a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   al [type] decoder ALLOC:NEW {: d:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str w:n h:n mask:bool :}
   ix dict s" /SMask" c REQUIRE-ABSENT ix dict s" /Mask" c REQUIRE-ABSENT ix dict s" /Matte" c REQUIRE-ABSENT
   ix dict s" /Interpolate" c VALUE dup PRESENT? if s" false" STR:= 0= if PDF:E-STREAM-FORM throw then else drop then
   ix dict s" /BitsPerComponent" c VALUE {: raw:str :}
   raw STR:LEN 0= mask and if 1 else raw PDF:UNSIGNED then {: bits:n :}
   mask if bits 1 <> if PDF:E-STREAM-FORM throw then 0
   else bits 8 <> if PDF:E-STREAM-FORM throw then
      ix dict s" /ColorSpace" c VALUE
      dup s" /DeviceRGB" PDF:NAME= if drop 3 else s" /DeviceGray" PDF:NAME= if 1 else PDF:E-STREAM-FORM throw then then
   then {: channels:n :}
   ix dict s" /Decode" c VALUE channels c POLARITY d DECODER-INVERTED !
   w d DECODER-WIDTH ! h d DECODER-HEIGHT ! channels d DECODER-CHANNELS !
   channels 0= if colour d MASK-COLOUR then
   0 d DECODER-SAMPLE ! 0 d DECODER-X ! 0 d DECODER-Y ! 0 d DECODER-START-X ! 0 d DECODER-START-Y !
   w TILE-PIXELS <= if TILE-PIXELS w / w * else TILE-PIXELS then 4 * d DECODER-TARGET !
   al d DECODER-TARGET @ [type] u8 VEC:NEW-N d DECODER-PIXELS ! d ;
: FLUSH ( ^decoder [ str n n n n -- ] -- )
   {: d:^ sink :} d DECODER-PIXELS @ {: v:^ :} d DECODER-USED @ {: used:n :} used 0= if exit then
   d DECODER-WIDTH @ {: w:n :}
   w TILE-PIXELS <= if w used 4 / w / else used 4 / 1 then {: tw:n th:n :}
   v VEC:BYTES 0 used STR:SLICE d DECODER-START-X @ d DECODER-START-Y @ tw th sink execute
   0 d DECODER-USED ! d DECODER-X @ d DECODER-START-X ! d DECODER-Y @ d DECODER-START-Y ! ;
: PIXEL ( n n n n ^decoder [ str n n n n -- ] -- )
   {: r:n g:n b:n alpha:n d:^ sink :}
   d DECODER-Y @ d DECODER-HEIGHT @ >= if PDF:E-SYNTAX throw then
   d DECODER-PIXELS @ VEC:BYTES STR:DATA d DECODER-USED @ + {: dst:^ :}
   b >U8 dst c! g >U8 dst 1+ c! r >U8 dst 2 + c! alpha >U8 dst 3 + c!
   4 d DECODER-USED +!
   1 d DECODER-X +!
   d DECODER-X @ d DECODER-WIDTH @ = if 0 d DECODER-X ! 1 d DECODER-Y +! then
   d DECODER-USED @ d DECODER-TARGET @ = d DECODER-WIDTH @ TILE-PIXELS > d DECODER-X @ 0= and or
   if d sink FLUSH then ;
: MASK-BYTE ( n ^decoder [ str n n n n -- ] -- )
   {: raw:n d:^ sink :}
   d DECODER-Y @ d DECODER-HEIGHT @ >= if PDF:E-SYNTAX throw then
   d DECODER-WIDTH @ d DECODER-X @ - 8 min 0 ?do
      raw 128 i rshift and d DECODER-INVERTED @ if 0<> else 0= then
      if d DECODER-RED @ d DECODER-GREEN @ d DECODER-BLUE @ 255 else 0 0 0 0 then
      d sink PIXEL
   loop ;
: SAMPLE ( n ^decoder [ str n n n n -- ] -- )
   {: byte:n d:^ sink :}
   d DECODER-CHANNELS @ case
      0 of byte d sink MASK-BYTE endof
      1 of byte dup dup 255 d sink PIXEL endof
      d DECODER-SAMPLE @ case
         0 of byte d DECODER-RED ! 1 d DECODER-SAMPLE ! endof
         1 of byte d DECODER-GREEN ! 2 d DECODER-SAMPLE ! endof
         d DECODER-RED @ d DECODER-GREEN @ byte 255 d sink PIXEL 0 d DECODER-SAMPLE !
      endcase
   endcase ;
: PIECE ( str ^decoder [ str n n n n -- ] -- )
   {: raw:str d:^ sink :}
   raw STR:LEN 0 ?do raw STR:DATA i + c@ d sink SAMPLE loop ;
: DCT? ( str ^CURSOR:cursor -- bool )
   {: filter:str c:^ :} filter STR:LEN 0= if false exit then
   filter c CURSOR:INIT c PDF:TOKEN drop {: first:str :}
   first s" /DCTDecode" PDF:NAME= if c PDF:TOKEN drop STR:LEN 0= exit then
   first s" [" STR:= if c PDF:TOKEN drop s" /DCTDecode" PDF:NAME= 0= if false exit then
      c PDF:TOKEN drop s" ]" STR:= c PDF:TOKEN drop STR:LEN 0= and exit then false ;
: COLOR-TRANSFORM ( ^PDF:index str ^CURSOR:cursor -- n )
   {: ix:^ parms:str c:^ :}
   parms STR:LEN 0= parms s" null" STR:= or if -1 exit then
   parms c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= if
      c PDF:VALUE {: value:str :}
      c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-STREAM-FORM throw then
      value
   else parms then {: dict:str :}
   dict s" null" STR:= if -1 exit then
   ix dict s" /ColorTransform" c PDF:MEMBER dup STR:LEN 0= if drop -1 else
      PDF:UNSIGNED dup 1 > if PDF:E-STREAM-FORM throw then then ;
: DIMENSIONS ( n n ^decoder -- )
   {: w:n h:n d:^ :} w d DECODER-WIDTH @ <> h d DECODER-HEIGHT @ <> or if PDF:E-SYNTAX throw then ;
: TILES-IN ( ^PDF:index PDF-TEXT:image ^PDF-GRAPHICS:colour [ str n n n n -- ] ^ARENA:arena -- )
   {: ix:^ image:PDF-TEXT:image colour:^ sink a:^ :}
   ix image colour a NEW {: d:^ :}
   ix image PDF--TEXT-IMAGE:UNMAKE 2drop 2drop PDF:ENCODED-STREAM {: raw:str filter:str parms:str :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   filter c DCT? if
      d DECODER-CHANNELS @ dup 0= if drop PDF:E-STREAM-FORM throw then {: channels:n :}
      raw channels ix parms c COLOR-TRANSFORM [: d DIMENSIONS ;] [: d sink PIECE ;] JPEG:ROWS
   else raw filter parms [: d sink PIECE ;] PDF:DECODE-STREAM drop then
   d DECODER-Y @ d DECODER-HEIGHT @ <> d DECODER-X @ 0<> or d DECODER-SAMPLE @ 0<> or
   if PDF:E-SYNTAX throw then d sink FLUSH ;
public
\ Borrow each top-down tile's BGRA bytes and its x/y origin, width, height
\ in image samples. Supported: raw/Flate DeviceGray, DeviceRGB at 8 bits,
\ and 1-bit image stencils. No full decoded image is kept.
: TILES ( ^PDF:index PDF-TEXT:image ^PDF-GRAPHICS:colour [ str n n n n -- ] -- )
   {: ix:^ image:PDF-TEXT:image colour:^ sink :} ARENA:NEW {: a:^ :}
   [: ix image colour sink a TILES-IN ;] [: a ARENA:RELEASE ;] finally ;
;package
