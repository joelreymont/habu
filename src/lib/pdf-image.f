\ Decode supported native PDF image streams into bounded premultiplied BGRA
\ tiles. The image's encoded bytes and metadata remain in the document; rows
\ and partial colour samples are released when this visit ends.
require src/lib/pdf.f
require src/lib/pdf-text.f
require src/lib/pdf-content.f
require src/lib/pdf-graphics.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/cursor.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/fmath.f
require src/lib/jpeg.f
require src/lib/ccitt.f
require src/lib/pdf-image-stream.f
require src/lib/pdf-image-resample.f
require src/lib/span.f
require src/lib/task.f

package PDF-IMAGE
private
16384 constant TILE-PIXELS
STRUCTURE decode-range DERIVE addr
   FIELD lo r
   FIELD hi r
;STRUCTURE
STRUCTURE sample-range DERIVE addr
   FIELD lo n
   FIELD hi n
;STRUCTURE
STRUCTURE decoder OPAQUE DERIVE addr
   FIELD width n
   FIELD height n
   FIELD channels n
   FIELD bits n
   FIELD palette str
   FIELD palette-colors n
   FIELD palette-high n
   FIELD decode-lo r
   FIELD decode-hi r
   FIELD decode-default bool
   FIELD direct-decode ^VEC:vector<decode-range>
   FIELD inverse-max r
   FIELD raw-samples bool
   FIELD key ^VEC:vector<sample-range>
   FIELD key-match bool
   FIELD mapped-red r
   FIELD mapped-green r
   FIELD mapped-blue r
   FIELD high-byte n
   FIELD half bool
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
   FIELD alpha nullable<PDF-IMAGE-STREAM:reader>
   FIELD alpha-resample ^PDF-IMAGE-RESAMPLE:resample
   FIELD alpha-buffer ^VEC:vector<u8>
   FIELD alpha-inverted bool
   FIELD alpha-stencil bool
   FIELD alpha-at n
   FIELD alpha-end n
   FIELD alpha-x n
   FIELD alpha-byte n
   FIELD alpha-bits n
   FIELD matte bool
   FIELD matte-red n
   FIELD matte-green n
   FIELD matte-blue n
;STRUCTURE
: VALUE ( ^PDF:index str str ^CURSOR:cursor -- str )
   {: ix:^ dict:str key:str c:^ :}
   ix dict key c PDF:MEMBER {: raw:str :} raw STR:LEN 0= if raw exit then
   ix raw c PDF:RESOLVE c PDF:VALUE ;
: PRESENT? ( str -- bool )
   {: value:str :} value STR:LEN 0<> value s" null" STR:= 0= and value s" /None" PDF:NAME= 0= and ;
: REQUIRE-ABSENT ( ^PDF:index str str ^CURSOR:cursor -- )
   VALUE PRESENT? if PDF:E-STREAM-FORM throw then ;
\ /Interpolate true asks for smoother samples; a reader may leave that undone
\ (ISO 32000-2 8.9.5.3), and here each sample keeps its own square.
: CHECK-INTERPOLATE ( ^PDF:index str ^CURSOR:cursor -- )
   {: ix:^ dict:str c:^ :} ix dict s" /Interpolate" c VALUE {: value:str :}
   value STR:LEN 0= value s" null" STR:= or value s" true" STR:= or value s" false" STR:= or
   0= if PDF:E-SYNTAX throw then ;
: POLARITY ( ^PDF:index str n ^CURSOR:cursor -- bool )
   {: ix:^ raw:str channels:n c:^ :}
   raw STR:LEN 0= if false exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   channels 0= if 1 else channels then {: n:n :}
   false n 0 ?do {: inverted:bool :}
      ix c PDF:ELEMENT PDF:REAL {: lo:r :}
      ix c PDF:ELEMENT PDF:REAL {: hi:r :}
      lo 0.0 f= hi 1.0 f= and if inverted
      else channels 1 <= lo 1.0 f= and hi 0.0 f= and if true else PDF:E-STREAM-FORM throw then then
   loop {: inverted:bool :}
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then inverted ;
: COMPONENT ( r -- n ) 255.0 f* FMATH:FROUND ;
: PALETTE+ ( str ^VEC:vector<u8> n -- )
   {: part:str out:^ size:n :}
   part STR:LEN size out VEC:COUNT - > if PDF:E-SYNTAX throw then part out VEC:APPEND ;
: LOOKUP-PALETTE ( ^PDF:index str n ^CURSOR:cursor ^ARENA:arena -- str )
   {: ix:^ raw:str size:n c:^ a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix raw c PDF:RESOLVE c PDF:TOKEN {: value:str kind:PDF:token-kind :}
   kind MATCH PDF:token-kind
      literal OF ENDOF hex-string OF ENDOF
      dict-open OF ix raw c PDF:REF-OF [: out size PALETTE+ ;] PDF:STREAM-EACH drop
         out VEC:COUNT size <> if PDF:E-SYNTAX throw then out VEC:BYTES exit ENDOF
      eof OF PDF:E-SYNTAX throw ENDOF word OF PDF:E-SYNTAX throw ENDOF
      name OF PDF:E-SYNTAX throw ENDOF array-open OF PDF:E-SYNTAX throw ENDOF
      array-close OF PDF:E-SYNTAX throw ENDOF dict-close OF PDF:E-SYNTAX throw ENDOF
   ;MATCH
   a PDF-CONTENT:DECODER {: decoder:^ :}
   kind decoder PDF-CONTENT:DECODE-START value true decoder [: out size PALETTE+ ;] PDF-CONTENT:DECODE-FEED
   out VEC:COUNT size <> if PDF:E-SYNTAX throw then out VEC:BYTES ;
: DEVICE-CHANNELS ( str -- n )
   {: name:str :} name s" /DeviceGray" PDF:NAME= if 1 exit then
   name s" /DeviceRGB" PDF:NAME= if 3 exit then
   name s" /DeviceCMYK" PDF:NAME= if 4 exit then 0 ;
: COLORSPACE ( ^PDF:index str n ^decoder ^CURSOR:cursor ^ARENA:arena -- n )
   {: ix:^ raw:str bits:n d:^ c:^ a:^ :}
   raw DEVICE-CHANNELS dup 0<> if exit then drop
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-STREAM-FORM throw then
   ix c PDF:ELEMENT s" /Indexed" PDF:NAME= 0= bits 8 > or if PDF:E-STREAM-FORM throw then
   ix c PDF:ELEMENT {: name:str :} ix c PDF:ELEMENT {: high:str :} c PDF:VALUE {: lookup:str :}
   c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-SYNTAX throw then
   name DEVICE-CHANNELS dup 0= if PDF:E-STREAM-FORM throw then {: colors:n :}
   high PDF:UNSIGNED {: hival:n :} hival 255 > if PDF:E-SYNTAX throw then
   ix lookup hival 1+ colors * c a LOOKUP-PALETTE d DECODER-PALETTE !
   colors d DECODER-PALETTE-COLORS ! hival d DECODER-PALETTE-HIGH ! 1 ;
: INDEX-DECODE ( ^PDF:index str ^decoder ^CURSOR:cursor -- )
   {: ix:^ raw:str d:^ c:^ :}
   raw STR:LEN 0= if 0.0 1 d DECODER-BITS @ lshift 1- s>f
   else raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
      ix c PDF:ELEMENT PDF:REAL ix c PDF:ELEMENT PDF:REAL
      c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-SYNTAX throw then
   then d DECODER-DECODE-HI ! d DECODER-DECODE-LO !
   d DECODER-DECODE-LO @ 0.0 f= d DECODER-DECODE-HI @ 1 d DECODER-BITS @ lshift 1- s>f f= and d DECODER-DECODE-DEFAULT ! ;
: DIRECT-RANGE ( ^decoder n ^ARENA:arena -- ^decode-range )
   {: d:^ index:n a:^ :}
   d DECODER-DIRECT-DECODE @ dup NULL-PTR = if drop
      a ARENA:ALLOCATOR d DECODER-CHANNELS @ [type] decode-range VEC:NEW-N {: ranges:^ :}
      ranges VEC:COUNT 0 ?do 1.0 ranges i VEC:AT DECODE-RANGE-HI ! loop
      1.0 1 d DECODER-BITS @ lshift 1- s>f f/ d DECODER-INVERSE-MAX !
      ranges d DECODER-DIRECT-DECODE ! ranges
   then index VEC:AT ;
: DIRECT-DECODE ( ^PDF:index str ^decoder ^CURSOR:cursor ^ARENA:arena -- )
   {: ix:^ raw:str d:^ c:^ a:^ :} raw STR:LEN 0= if exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   d DECODER-CHANNELS @ {: channels:n :}
   channels 0 ?do
      ix c PDF:ELEMENT PDF:REAL {: lo:r :} ix c PDF:ELEMENT PDF:REAL {: hi:r :}
      lo FMATH:FINITE? hi FMATH:FINITE? and 0= if PDF:E-SYNTAX throw then
      lo 0.0 f= hi 1.0 f= and 0= if
         channels 1 = lo 1.0 f= and hi 0.0 f= and if true d DECODER-INVERTED !
         else d i a DIRECT-RANGE {: range:^ :} lo range DECODE-RANGE-LO ! hi range DECODE-RANGE-HI ! then
      then
   loop
   c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-SYNTAX throw then ;
: MASK-COLOUR ( ^PDF-GRAPHICS:colour ^decoder -- )
   {: c:^ d:^ :}
   c PDF-GRAPHICS:DEVICE-RGB {: red:r green:r blue:r :}
   red COMPONENT d DECODER-RED ! green COMPONENT d DECODER-GREEN ! blue COMPONENT d DECODER-BLUE ! ;
: MASK-GEOMETRY ( ^PDF:index str ^CURSOR:cursor -- n n )
   {: ix:^ mask:str c:^ :}
   ix mask s" /Subtype" c VALUE s" /Image" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
   ix mask s" /Width" c VALUE PDF:UNSIGNED {: mw:n :}
   ix mask s" /Height" c VALUE PDF:UNSIGNED {: mh:n :}
   mw 0 <= mh 0 <= or if PDF:E-SYNTAX throw then
   ix mask s" /SMask" c REQUIRE-ABSENT ix mask s" /Mask" c REQUIRE-ABSENT
   ix mask c CHECK-INTERPOLATE mw mh ;
: ALPHA-OPEN ( ^PDF-IMAGE-STREAM:reader n n n ^decoder ^ARENA:arena -- )
   {: reader:^ mw:n mh:n bits:n d:^ a:^ :}
   reader NULLABLE:SOME d DECODER-ALPHA ! bits 1 = d DECODER-ALPHA-STENCIL !
   mw d DECODER-WIDTH @ <> mh d DECODER-HEIGHT @ <> or if
      reader mw mh d DECODER-WIDTH @ d DECODER-HEIGHT @ bits a PDF-IMAGE-RESAMPLE:OPEN d DECODER-ALPHA-RESAMPLE !
   else a ARENA:ALLOCATOR bits 1 = if 4096 else d DECODER-TARGET @ 4 / then [type] u8 VEC:NEW-N d DECODER-ALPHA-BUFFER ! then ;
\ The colour a picture's samples were blended with by its mask beforehand,
\ c' = m + a(c - m), which UNMATTE takes out (ISO 32000-2 11.6.5.3). The mask
\ must have the picture's own size. Refused of an Indexed picture, whose samples
\ are no colours, and of a CMYK one, whose inks RGB may already have cut off.
: MATTE-PART ( ^PDF:index ^CURSOR:cursor -- n )
   PDF:ELEMENT PDF:REAL dup 0.0 f< over 1.0 f> or if PDF:E-SYNTAX throw then COMPONENT ;
: MATTE ( ^PDF:index str n n ^decoder ^CURSOR:cursor -- )
   {: ix:^ mask:str mw:n mh:n d:^ c:^ :}
   ix mask s" /Matte" c VALUE {: raw:str :} raw PRESENT? 0= if exit then
   d DECODER-CHANNELS @ {: channels:n :}
   d DECODER-PALETTE @ STR:LEN 0<> channels 4 = or if PDF:E-STREAM-FORM throw then
   mw d DECODER-WIDTH @ <> mh d DECODER-HEIGHT @ <> or if PDF:E-SYNTAX throw then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   ix c MATTE-PART channels 1 = if dup dup else ix c MATTE-PART ix c MATTE-PART then
   d DECODER-MATTE-BLUE ! d DECODER-MATTE-GREEN ! d DECODER-MATTE-RED !
   ix c PDF:ELEMENT s" ]" STR:= 0= if PDF:E-SYNTAX throw then
   true d DECODER-MATTE ! ;
: SOFT-MASK ( ^PDF:index str ^decoder ^CURSOR:cursor ^ARENA:arena -- )
   {: ix:^ dict:str d:^ c:^ a:^ :}
   ix dict s" /SMask" c PDF:MEMBER {: raw:str :} raw PRESENT? 0= if exit then
   d DECODER-CHANNELS @ 0= if PDF:E-STREAM-FORM throw then
   ix raw c PDF:REF-OF {: ref:PDF:reference :} drop
   ix ref c PDF:OBJECT c PDF:VALUE {: mask:str :}
   ix mask c MASK-GEOMETRY {: mw:n mh:n :}
   ix mask mw mh d c MATTE
   ix mask s" /ColorSpace" c VALUE s" /DeviceGray" PDF:NAME= 0=
   ix mask s" /BitsPerComponent" c VALUE PDF:UNSIGNED 8 <> or if PDF:E-STREAM-FORM throw then
   ix mask s" /ImageMask" c VALUE dup PRESENT? if s" false" STR:= 0= if PDF:E-STREAM-FORM throw then else drop then
   ix ix mask s" /Decode" c VALUE 0 c POLARITY d DECODER-ALPHA-INVERTED !
   ix ix ref PDF:ENCODED-STREAM mw 1 8 a PDF-IMAGE-STREAM:OPEN mw mh 8 d a ALPHA-OPEN ;
\ PDF 1.7 §4.8.5: compare integer samples before Decode and palette lookup.
: COLOUR-KEY ( ^PDF:index str ^decoder ^CURSOR:cursor ^ARENA:arena -- )
   {: ix:^ raw:str d:^ c:^ a:^ :}
   d DECODER-CHANNELS @ {: channels:n :} channels 0= if PDF:E-SYNTAX throw then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-STREAM-FORM throw then
   a ARENA:ALLOCATOR channels [type] sample-range VEC:NEW-N {: ranges:^ :}
   1 d DECODER-BITS @ lshift 1- {: maximum:n :}
   channels 0 ?do
      ix c PDF:ELEMENT PDF:UNSIGNED {: lo:n :} ix c PDF:ELEMENT PDF:UNSIGNED {: hi:n :}
      lo hi > hi maximum > or if PDF:E-SYNTAX throw then
      lo ranges i VEC:AT SAMPLE-RANGE-LO ! hi ranges i VEC:AT SAMPLE-RANGE-HI !
   loop
   c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-SYNTAX throw then
   ranges d DECODER-KEY ! ;
: STENCIL-MASK ( ^PDF:index str str ^decoder ^CURSOR:cursor ^ARENA:arena -- )
   {: ix:^ raw:str mask:str d:^ c:^ a:^ :}
   ix mask c MASK-GEOMETRY {: mw:n mh:n :}
   ix mask s" /Matte" c REQUIRE-ABSENT
   ix mask s" /ImageMask" c VALUE s" true" STR:= 0= if PDF:E-STREAM-FORM throw then
   ix mask s" /ColorSpace" c REQUIRE-ABSENT
   ix mask s" /BitsPerComponent" c VALUE dup PRESENT? 0= if drop 1 else PDF:UNSIGNED then
   1 <> if PDF:E-STREAM-FORM throw then
   ix ix mask s" /Decode" c VALUE 0 c POLARITY d DECODER-ALPHA-INVERTED !
   raw c PDF:REF-OF {: ref:PDF:reference :}
   ix ix ref PDF:ENCODED-STREAM mw 1 1 a PDF-IMAGE-STREAM:OPEN mw mh 1 d a ALPHA-OPEN ;
: IMAGE-MASK ( ^PDF:index str ^decoder ^CURSOR:cursor ^ARENA:arena -- )
   {: ix:^ dict:str d:^ c:^ a:^ :}
   ix dict s" /Mask" c PDF:MEMBER {: raw:str :} raw PRESENT? 0= if exit then
   ix raw c PDF:RESOLVE c PDF:VALUE {: resolved:str :} resolved PRESENT? 0= if exit then
   d DECODER-CHANNELS @ 0= if PDF:E-SYNTAX throw then
   resolved c CURSOR:INIT c PDF:TOKEN drop {: kind:str :}
   kind s" [" STR:= if ix resolved d c a COLOUR-KEY exit then
   kind s" <<" STR:= if ix raw resolved d c a STENCIL-MASK exit then PDF:E-STREAM-FORM throw ;
: NEW ( ^PDF:index PDF-TEXT:image ^PDF-GRAPHICS:colour ^ARENA:arena -- ^decoder )
   {: ix:^ image:PDF-TEXT:image colour:^ a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   al [type] decoder ALLOC:NEW {: d:^ :}
   image PDF--TEXT-IMAGE:UNMAKE {: ref:PDF:reference dict:str w:n h:n mask:bool :}
   ix dict s" /Matte" c REQUIRE-ABSENT
   ix dict c CHECK-INTERPOLATE
   ix dict s" /BitsPerComponent" c VALUE {: raw:str :}
   raw STR:LEN 0= mask and if 1 else raw PDF:UNSIGNED then {: bits:n :}
   mask if bits 1 <> if PDF:E-STREAM-FORM throw then 0
   else bits 1 = bits 2 = or bits 4 = or bits 8 = or bits 16 = or 0= if PDF:E-STREAM-FORM throw then
      ix ix dict s" /ColorSpace" c VALUE bits d c a COLORSPACE
   then {: channels:n :}
   w d DECODER-WIDTH ! h d DECODER-HEIGHT ! channels d DECODER-CHANNELS !
   bits d DECODER-BITS ! false d DECODER-HALF !
   ix ix dict s" /Decode" c VALUE d DECODER-PALETTE @ STR:LEN 0<> if d c INDEX-DECODE
   else channels 0= if channels c POLARITY d DECODER-INVERTED ! else d c a DIRECT-DECODE then then
   channels 0= if colour d MASK-COLOUR then
   d DECODER-PALETTE @ STR:LEN 0<> channels 4 = or d DECODER-DIRECT-DECODE @ NULL-PTR <> or d DECODER-RAW-SAMPLES !
   0 d DECODER-SAMPLE ! 0 d DECODER-X ! 0 d DECODER-Y ! 0 d DECODER-START-X ! 0 d DECODER-START-Y !
   w TILE-PIXELS <= if TILE-PIXELS w / w * else TILE-PIXELS then 4 * d DECODER-TARGET !
   al d DECODER-TARGET @ [type] u8 VEC:NEW-N d DECODER-PIXELS !
   ix dict d c a SOFT-MASK
   \ An image's SMask takes precedence over its Mask.
   d DECODER-ALPHA @ NULLABLE:NONE = if ix dict d c a IMAGE-MASK then d ;
: PREMULTIPLY ( n n -- n )
   * 128 + dup 8 rshift + 8 rshift ;
\ A colour's part at this coverage, a*c = c' - (1 - a)m, within that coverage.
: UNBLEND ( n n n -- n )
   {: blended:n matte:n coverage:n :}
   blended matte 255 coverage - PREMULTIPLY - 0 max coverage min ;
: UNMATTE ( n ^u8 ^decoder -- )
   {: coverage:n pixel:^ d:^ :}
   pixel c@ d DECODER-MATTE-BLUE @ coverage UNBLEND >U8 pixel c!
   pixel 1+ c@ d DECODER-MATTE-GREEN @ coverage UNBLEND >U8 pixel 1+ c!
   pixel 2 + c@ d DECODER-MATTE-RED @ coverage UNBLEND >U8 pixel 2 + c! ;
: ALPHA-SAMPLES ( ^decoder ^PDF-IMAGE-STREAM:reader n -- ^u8 )
   {: d:^ reader:^ count:n :}
   d DECODER-ALPHA-BUFFER @ VEC:BYTES STR:DATA count SPAN:MAKE {: alpha:SPAN:span<u8> :}
   reader alpha PDF-IMAGE-STREAM:READ count <> if PDF:E-SYNTAX throw then
   alpha SPAN:$ STR:DATA ;
: APPLY-MATTE ( ^decoder ^PDF-IMAGE-STREAM:reader str -- )
   {: d:^ reader:^ bytes:str :}
   bytes STR:LEN 4 / {: count:n :} d reader count ALPHA-SAMPLES {: samples:^ :}
   count 0 ?do
      samples i + c@ d DECODER-ALPHA-INVERTED @ if 255 swap - then {: coverage:n :}
      bytes STR:DATA i 4 * + {: pixel:^ :}
      coverage pixel d UNMATTE coverage >U8 pixel 3 + c!
   loop ;
: APPLY-ALPHA ( ^decoder ^PDF-IMAGE-STREAM:reader str -- )
   {: d:^ reader:^ bytes:str :}
   bytes STR:LEN 4 / {: count:n :}
   d reader count ALPHA-SAMPLES {: samples:^ :} bytes STR:DATA {: pixels:^ :}
   count 0 ?do
      samples i + c@ d DECODER-ALPHA-INVERTED @ if 255 swap - then {: coverage:n :}
      pixels i 4 * + {: pixel:^ :}
      pixel c@ coverage PREMULTIPLY >U8 pixel c!
      pixel 1+ c@ coverage PREMULTIPLY >U8 pixel 1+ c!
      pixel 2 + c@ coverage PREMULTIPLY >U8 pixel 2 + c!
      coverage >U8 pixel 3 + c!
   loop ;
: PACKED-ALPHA-BYTE ( ^decoder ^PDF-IMAGE-STREAM:reader -- n )
   {: d:^ reader:^ :} d DECODER-ALPHA-BUFFER @ {: buffer:^ :}
   d DECODER-ALPHA-AT @ d DECODER-ALPHA-END @ = if
      reader buffer VEC:SPAN PDF-IMAGE-STREAM:READ dup 0= if drop PDF:E-SYNTAX throw then
      d DECODER-ALPHA-END ! 0 d DECODER-ALPHA-AT !
   then
   buffer d DECODER-ALPHA-AT @ VEC:AT c@ 1 d DECODER-ALPHA-AT +! ;
: MASKED? ( ^decoder ^PDF-IMAGE-STREAM:reader -- bool )
   {: d:^ reader:^ :}
   d DECODER-ALPHA-BITS @ 0= if d reader PACKED-ALPHA-BYTE d DECODER-ALPHA-BYTE ! 8 d DECODER-ALPHA-BITS ! then
   d DECODER-ALPHA-BYTE @ 128 and 0<> d DECODER-ALPHA-INVERTED @ xor
   d DECODER-ALPHA-BYTE @ 1 lshift d DECODER-ALPHA-BYTE ! -1 d DECODER-ALPHA-BITS +!
   1 d DECODER-ALPHA-X +!
   d DECODER-ALPHA-X @ d DECODER-WIDTH @ = if 0 d DECODER-ALPHA-X ! 0 d DECODER-ALPHA-BITS ! then ;
: APPLY-STENCIL ( ^decoder ^PDF-IMAGE-STREAM:reader str -- )
   {: d:^ reader:^ bytes:str :}
   bytes STR:LEN 4 / 0 ?do d reader MASKED? if bytes STR:DATA i 4 * + {: pixel:^ :}
      0 >U8 pixel c! 0 >U8 pixel 1+ c! 0 >U8 pixel 2 + c! 0 >U8 pixel 3 + c! then
   loop ;
: APPLY-RESAMPLED ( ^decoder ^PDF-IMAGE-RESAMPLE:resample str -- )
   {: d:^ sampler:^ bytes:str :}
   bytes STR:LEN 4 / 0 ?do
      sampler PDF-IMAGE-RESAMPLE:NEXT d DECODER-ALPHA-STENCIL @ if 0= if 255 else 0 then then
      d DECODER-ALPHA-INVERTED @ if 255 swap - then {: coverage:n :}
      bytes STR:DATA i 4 * + {: pixel:^ :}
      pixel c@ coverage PREMULTIPLY >U8 pixel c!
      pixel 1+ c@ coverage PREMULTIPLY >U8 pixel 1+ c!
      pixel 2 + c@ coverage PREMULTIPLY >U8 pixel 2 + c!
      coverage >U8 pixel 3 + c!
   loop ;
: ALPHA ( ^decoder str -- )
   {: d:^ bytes:str :}
   d DECODER-ALPHA-RESAMPLE @ dup NULL-PTR <> if d swap bytes APPLY-RESAMPLED exit then drop
   d DECODER-ALPHA @ MATCH nullable
      none OF ENDOF some OF d swap bytes d DECODER-ALPHA-STENCIL @ if APPLY-STENCIL
         else d DECODER-MATTE @ if APPLY-MATTE else APPLY-ALPHA then then ENDOF ;MATCH ;
: ALPHA-END ( ^decoder -- )
   {: d:^ :} d DECODER-ALPHA-RESAMPLE @ dup NULL-PTR <> if PDF-IMAGE-RESAMPLE:FINISH exit then drop
   d DECODER-ALPHA @ MATCH nullable
      none OF ENDOF some OF d DECODER-ALPHA-STENCIL @ if
         d DECODER-ALPHA-AT @ d DECODER-ALPHA-END @ <> d DECODER-ALPHA-X @ 0<> or if PDF:E-SYNTAX throw then then
         d DECODER-ALPHA-BUFFER @ VEC:BYTES STR:DATA 1 SPAN:MAKE
         PDF-IMAGE-STREAM:READ 0<> if PDF:E-SYNTAX throw then ENDOF
   ;MATCH ;
: FLUSH ( ^decoder [ str n n n n -- ] -- )
   {: d:^ sink :} d DECODER-PIXELS @ {: v:^ :} d DECODER-USED @ {: used:n :} used 0= if exit then TASK:PAUSE
   d DECODER-WIDTH @ {: w:n :}
   w TILE-PIXELS <= if w used 4 / w / else used 4 / 1 then {: tw:n th:n :}
   v VEC:BYTES 0 used STR:SLICE {: bytes:str :} d bytes ALPHA
   bytes d DECODER-START-X @ d DECODER-START-Y @ tw th sink execute
   0 d DECODER-USED ! d DECODER-X @ d DECODER-START-X ! d DECODER-Y @ d DECODER-START-Y ! ;
: PIXEL ( n n n n ^decoder [ str n n n n -- ] -- )
   {: r:n g:n b:n alpha:n d:^ sink :}
   d DECODER-Y @ d DECODER-HEIGHT @ >= if PDF:E-SYNTAX throw then
   d DECODER-PIXELS @ VEC:BYTES STR:DATA d DECODER-USED @ + {: dst:^ :}
   d DECODER-KEY-MATCH @ if 0 >U8 dst c! 0 >U8 dst 1+ c! 0 >U8 dst 2 + c! 0 >U8 dst 3 + c!
   else b >U8 dst c! g >U8 dst 1+ c! r >U8 dst 2 + c! alpha >U8 dst 3 + c! then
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
: INDEX-SAMPLE ( n ^decoder [ str n n n n -- ] -- )
   {: raw:n d:^ sink :}
   d DECODER-DECODE-DEFAULT @ if raw d DECODER-PALETTE-HIGH @ min else
      raw s>f 1 d DECODER-BITS @ lshift 1- s>f f/ {: t:r :}
      1.0 t f- d DECODER-DECODE-LO @ f* t d DECODER-DECODE-HI @ f* f+ {: decoded:r :}
      decoded 0.0 f< if 0 else
         decoded d DECODER-PALETTE-HIGH @ s>f f> if d DECODER-PALETTE-HIGH @
         else decoded FMATH:FROUND then
      then then {: index:n :}
   d DECODER-PALETTE @ STR:DATA d DECODER-PALETTE-COLORS @ index * + {: p:^ :}
   d DECODER-PALETTE-COLORS @ 1 = if p c@ dup dup
   else d DECODER-PALETTE-COLORS @ 4 = if p c@ p 1+ c@ p 2 + c@ p 3 + c@ 255 PDF-GRAPHICS:CMYK8
   else p c@ p 1+ c@ p 2 + c@ then then 255 d sink PIXEL ;
: DECODED ( n ^decoder -- r )
   {: raw:n d:^ :}
   raw s>f d DECODER-INVERSE-MAX @ f* {: t:r :}
   d DECODER-DIRECT-DECODE @ d DECODER-SAMPLE @ VEC:AT {: range:^ :}
   range DECODE-RANGE-LO @ 1.0 t f- f* range DECODE-RANGE-HI @ t f* f+
   0.0 FMATH:FMAX 1.0 FMATH:FMIN ;
: MAPPED-SAMPLE ( n ^decoder [ str n n n n -- ] -- )
   {: raw:n d:^ sink :} raw d DECODED {: value:r :}
   d DECODER-CHANNELS @ 1 = if value COMPONENT dup dup 255 d sink PIXEL exit then
   d DECODER-SAMPLE @ case
      0 of value d DECODER-MAPPED-RED ! 1 d DECODER-SAMPLE ! endof
      1 of value d DECODER-MAPPED-GREEN ! 2 d DECODER-SAMPLE ! endof
      2 of d DECODER-CHANNELS @ 4 = if value d DECODER-MAPPED-BLUE ! 3 d DECODER-SAMPLE !
         else d DECODER-MAPPED-RED @ COMPONENT d DECODER-MAPPED-GREEN @ COMPONENT value COMPONENT 255 d sink PIXEL 0 d DECODER-SAMPLE ! then endof
      d DECODER-MAPPED-RED @ d DECODER-MAPPED-GREEN @ d DECODER-MAPPED-BLUE @ value PDF-GRAPHICS:CMYK-RGB
      {: red:r green:r blue:r :} red COMPONENT green COMPONENT blue COMPONENT 255 d sink PIXEL 0 d DECODER-SAMPLE !
   endcase ;
: KEY-SAMPLE ( n ^decoder -- n )
   {: raw:n d:^ :}
   d DECODER-KEY @
   d DECODER-SAMPLE @ {: index:n :}
   index VEC:AT {: range:^ :}
   raw range SAMPLE-RANGE-LO @ >= raw range SAMPLE-RANGE-HI @ <= and
   index 0<> if d DECODER-KEY-MATCH @ and then d DECODER-KEY-MATCH !
   d DECODER-RAW-SAMPLES @ d DECODER-BITS @ 8 = or if raw exit then
   1 d DECODER-BITS @ lshift 1- {: maximum:n :} raw 255 * maximum 2 / + maximum / ;
: SAMPLE ( n ^decoder [ str n n n n -- ] -- )
   {: raw:n d:^ sink :} d DECODER-KEY @ NULL-PTR <> if raw d KEY-SAMPLE else raw then {: byte:n :}
   d DECODER-PALETTE @ STR:LEN 0<> if byte d sink INDEX-SAMPLE exit then
   d DECODER-DIRECT-DECODE @ NULL-PTR <> if byte d sink MAPPED-SAMPLE exit then
   d DECODER-CHANNELS @ case
      0 of byte d sink MASK-BYTE endof
      1 of byte d DECODER-INVERTED @ if 255 swap - then dup dup 255 d sink PIXEL endof
      d DECODER-SAMPLE @ case
         0 of byte d DECODER-RED ! 1 d DECODER-SAMPLE ! endof
         1 of byte d DECODER-GREEN ! 2 d DECODER-SAMPLE ! endof
         2 of d DECODER-CHANNELS @ 4 = if byte d DECODER-BLUE ! 3 d DECODER-SAMPLE !
            else d DECODER-RED @ d DECODER-GREEN @ byte 255 d sink PIXEL 0 d DECODER-SAMPLE ! then endof
         d DECODER-RED @ d DECODER-GREEN @ d DECODER-BLUE @ byte 1 d DECODER-BITS @ lshift 1- PDF-GRAPHICS:CMYK8
         255 d sink PIXEL 0 d DECODER-SAMPLE !
      endcase
   endcase ;
: PACKED ( n ^decoder [ str n n n n -- ] -- )
   {: raw:n d:^ sink :} d DECODER-BITS @ {: bits:n :}
   1 bits lshift 1- {: mask:n :}
   d DECODER-RAW-SAMPLES @ d DECODER-KEY @ NULL-PTR <> or {: raw-samples:bool :}
   d DECODER-WIDTH @ d DECODER-X @ - 8 min d DECODER-CHANNELS @ * d DECODER-SAMPLE @ -
   8 bits / min 0 ?do
      raw 8 bits i 1+ * - rshift mask and
      raw-samples 0= if 255 * mask 2 / + mask / then d sink SAMPLE
   loop ;
: WIDE-SAMPLE ( n ^decoder [ str n n n n -- ] -- )
   {: byte:n d:^ sink :}
   d DECODER-HALF @ if
      d DECODER-HIGH-BYTE @ 8 lshift byte or d DECODER-RAW-SAMPLES @ d DECODER-KEY @ NULL-PTR <> or 0= if 255 * 32767 + 65535 / then d sink SAMPLE
      false d DECODER-HALF !
   else byte d DECODER-HIGH-BYTE ! true d DECODER-HALF ! then ;
: PIECE ( str ^decoder [ str n n n n -- ] -- )
   {: raw:str d:^ sink :}
   d DECODER-CHANNELS @ 0= d DECODER-BITS @ 8 = or if
      raw STR:LEN 0 ?do raw STR:DATA i + c@ d sink SAMPLE loop exit then
   d DECODER-BITS @ 16 = if
      raw STR:LEN 0 ?do raw STR:DATA i + c@ d sink WIDE-SAMPLE loop exit then
   raw STR:LEN 0 ?do
      d DECODER-Y @ d DECODER-HEIGHT @ >= if PDF:E-SYNTAX throw then
      raw STR:DATA i + c@ d sink PACKED
   loop ;
: FILTER? ( ^PDF:index str str ^CURSOR:cursor -- bool )
   {: ix:^ filter:str name:str c:^ :} filter STR:LEN 0= if false exit then
   filter c CURSOR:INIT c PDF:TOKEN drop {: first:str :}
   first name PDF:NAME= if c PDF:TOKEN drop STR:LEN 0= exit then
   first s" [" STR:= if ix c PDF:ELEMENT name PDF:NAME= 0= if false exit then
      c PDF:TOKEN drop s" ]" STR:= c PDF:TOKEN drop STR:LEN 0= and exit then false ;
: COLOR-TRANSFORM ( ^PDF:index str ^CURSOR:cursor -- n )
   {: ix:^ parms:str c:^ :}
   parms STR:LEN 0= parms s" null" STR:= or if -1 exit then
   parms c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= if
      ix c PDF:ELEMENT {: value:str :}
      c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-STREAM-FORM throw then
      value
   else parms then {: dict:str :}
   dict s" null" STR:= if -1 exit then
   ix dict s" /ColorTransform" c VALUE dup STR:LEN 0= if drop -1 else
      PDF:UNSIGNED dup 1 > if PDF:E-STREAM-FORM throw then then ;
: DIMENSIONS ( n n ^decoder -- )
   {: w:n h:n d:^ :} w d DECODER-WIDTH @ <> h d DECODER-HEIGHT @ <> or if PDF:E-SYNTAX throw then ;
: FAX-DICT ( ^PDF:index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw STR:LEN 0= raw s" null" STR:= or if s" " exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= if
      ix c PDF:ELEMENT {: value:str :} c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-STREAM-FORM throw then
      value
   else raw then dup s" null" STR:= if drop s" " then ;
: FAX-N ( ^PDF:index str str n ^CURSOR:cursor -- n )
   {: ix:^ dict:str key:str default:n c:^ :}
   dict STR:LEN 0= if default exit then ix dict key c VALUE dup STR:LEN 0= if drop default else PDF:UNSIGNED then ;
: FAX-BOOL ( ^PDF:index str str bool ^CURSOR:cursor -- bool )
   {: ix:^ dict:str key:str default:bool c:^ :}
   dict STR:LEN 0= if default exit then ix dict key c VALUE {: raw:str :}
   raw STR:LEN 0= if default exit then raw s" true" STR:= if true exit then raw s" false" STR:= if false exit then PDF:E-SYNTAX throw ;
: FAX-K ( ^PDF:index str ^CURSOR:cursor -- n )
   {: ix:^ dict:str c:^ :}
   dict STR:LEN 0= if 0 exit then ix dict s" /K" c VALUE {: raw:str :}
   raw STR:LEN 0= if 0 exit then raw STR:DATA c@ {: first:n :}
   first 45 = first 43 = or if raw 1 raw STR:LEN 1- STR:SLICE PDF:UNSIGNED first 45 = if negate then
   else raw PDF:UNSIGNED then ;
: FAX-RUN ( bool n bool ^decoder [ str n n n n -- ] -- )
   {: black:bool count:n black1:bool d:^ sink :}
   black if black1 else black1 0= then {: sample:bool :}
   d DECODER-CHANNELS @ 0= if
      d DECODER-INVERTED @ if sample else sample 0= then {: paints:bool :}
      count 0 ?do paints if d DECODER-RED @ d DECODER-GREEN @ d DECODER-BLUE @ 255 else 0 0 0 0 then d sink PIXEL loop
   else sample if d DECODER-RAW-SAMPLES @ d DECODER-KEY @ NULL-PTR <> or if 1 else 255 then else 0 then {: value:n :} count 0 ?do value d sink SAMPLE loop then ;
: FAX ( ^PDF:index str str ^decoder ^CURSOR:cursor [ str n n n n -- ] -- )
   {: ix:^ raw:str parms:str d:^ c:^ sink :}
   d DECODER-BITS @ 1 <> d DECODER-CHANNELS @ 1 > or d DECODER-PALETTE @ STR:LEN 0<> or if PDF:E-STREAM-FORM throw then
   ix parms c FAX-DICT {: dict:str :}
   ix dict s" /Columns" 1728 c FAX-N d DECODER-WIDTH @ <> if PDF:E-SYNTAX throw then
   ix dict s" /Rows" 0 c FAX-N {: rows:n :}
   ix dict s" /EndOfBlock" true c FAX-BOOL {: eob:bool :}
   rows 0<> eob 0= and rows d DECODER-HEIGHT @ <> and if PDF:E-SYNTAX throw then
   ix dict s" /DamagedRowsBeforeError" 0 c FAX-N 0<> if PDF:E-STREAM-FORM throw then
   ix dict c FAX-K {: k:n :}
   ix dict s" /EndOfLine" false c FAX-BOOL {: eol:bool :}
   ix dict s" /EncodedByteAlign" false c FAX-BOOL {: align:bool :}
   ix dict s" /BlackIs1" false c FAX-BOOL {: black1:bool :}
   [: raw d DECODER-WIDTH @ d DECODER-HEIGHT @ k eol align eob rows 0=
      [: black1 d sink FAX-RUN ;] CCITT:RUNS ;] catch {: code:n :}
   code CCITT:E-DATA = if PDF:E-SYNTAX throw then code CCITT:E-MODE = if PDF:E-STREAM-FORM throw then
   code 0<> if code throw then ;
: TILES-IN ( ^PDF:index PDF-TEXT:image ^PDF-GRAPHICS:colour [ str n n n n -- ] ^ARENA:arena -- )
   {: ix:^ image:PDF-TEXT:image colour:^ sink a:^ :}
   ix image colour a NEW {: d:^ :}
   ix image PDF--TEXT-IMAGE:UNMAKE 2drop 2drop PDF:ENCODED-STREAM {: raw:str filter:str parms:str :}
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: c:^ :}
   ix filter s" /DCTDecode" c FILTER? if
      d DECODER-BITS @ 8 <> d DECODER-PALETTE @ STR:LEN 0<> or if PDF:E-STREAM-FORM throw then
      d DECODER-CHANNELS @ dup 0= over 4 = or if drop PDF:E-STREAM-FORM throw then {: channels:n :}
      raw channels ix parms c COLOR-TRANSFORM [: d DIMENSIONS ;] [: d sink PIECE ;] JPEG:ROWS
   else ix filter s" /CCITTFaxDecode" c FILTER? if ix raw parms d c sink FAX
   else ix raw filter parms d DECODER-WIDTH @ d DECODER-CHANNELS @ dup 0= if drop 1 then d DECODER-BITS @
      a PDF-IMAGE-STREAM:OPEN [: d sink PIECE ;] a PDF-IMAGE-STREAM:EACH then then
   d DECODER-Y @ d DECODER-HEIGHT @ <> d DECODER-X @ 0<> or d DECODER-SAMPLE @ 0<> or d DECODER-HALF @ or
   if PDF:E-SYNTAX throw then d sink FLUSH d ALPHA-END ;
public
\ Borrow each top-down tile's BGRA bytes and its x/y origin, width, height
\ in image samples. Supported: raw/Flate DeviceGray, DeviceRGB, DeviceCMYK at 1, 2, 4, 8 or 16 bits,
\ Indexed Gray/RGB/CMYK palettes and 1-bit image stencils. No full decoded image is kept.
: TILES ( ^PDF:index PDF-TEXT:image ^PDF-GRAPHICS:colour [ str n n n n -- ] -- )
   {: ix:^ image:PDF-TEXT:image colour:^ sink :} ARENA:NEW {: a:^ :}
   [: ix image colour sink a TILES-IN ;] [: a ARENA:RELEASE ;] finally ;
;package
