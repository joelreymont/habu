\ TIFF 6.0 ordinary single-image chunky strips. Metadata borrows the source
\ directory/arrays, pixel fragments are bounded even for wide rows. The
\ decoder does not copy strips or retain a raster. Unsupported topology,
\ compression and colour models are distinct from damaged data.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/span.f
require src/lib/le.f
require src/lib/be.f
require src/lib/lzw.f
require src/lib/zlib.f
require src/lib/ccitt.f

package TIFF
public
-10430 s" invalid TIFF image data" ERROR:CODE E-DATA
-10431 s" unsupported TIFF image organization or sample format" ERROR:CODE E-FORM
STRUCTURE image OPAQUE DERIVE addr
   FIELD data str
   FIELD little bool
   FIELD width n
   FIELD height n
   FIELD rows n
   FIELD strips n
   FIELD offsets n
   FIELD sizes n
   FIELD offset-data str
   FIELD offset-unit n
   FIELD size-data str
   FIELD size-unit n
   FIELD bits n
   FIELD bits-tag n
   FIELD compression n
   FIELD photo n
   FIELD samples n
   FIELD planar n
   FIELD orientation n
   FIELD predictor n
   FIELD fill-order n
   FIELD t4 n
   FIELD t6 n
   FIELD palette n
   FIELD extra n
   FIELD sample-format n
   FIELD colours n
   FIELD depth n
   FIELD alpha bool
;STRUCTURE
private
: NEED ( ^image n n -- ) {: g:^ at:n n:n :}
   at 0< n 0< or at g IMAGE-DATA @ STR:LEN > or n g IMAGE-DATA @ STR:LEN at - > or if E-DATA throw then ;
: U16 ( ^image n -- n ) {: g:^ at:n :}
   g at 2 NEED g IMAGE-DATA @ STR:DATA at +
   g IMAGE-LITTLE @ if LE:U16@ else BE:U16@ then ;
: U32 ( ^image n -- n ) {: g:^ at:n :}
   g at 4 NEED g IMAGE-DATA @ STR:DATA at +
   g IMAGE-LITTLE @ if LE:U32@ else BE:U32@ then ;
: SLICE ( ^image n n -- str ) {: g:^ at:n n:n :} g at n NEED g IMAGE-DATA @ at n STR:SLICE ;
: COUNT ( ^image n -- n ) {: g:^ entry:n :} g entry 4 + U32 ;
: ARRAY ( ^image n -- n n n ) {: g:^ entry:n :}
   entry 0= if E-DATA throw then
   g entry 2 + U16 case 3 OF 2 ENDOF 4 OF 4 ENDOF E-DATA throw endcase {: unit:n :}
   g entry COUNT {: n:n :}
   n 0= if E-DATA throw then
   n unit * 4 <= if entry 8 + else g entry 8 + U32 then {: at:n :}
   g at n unit * NEED at unit n ;
: VALUE ( ^image n n -- n ) {: g:^ entry:n i:n :}
   g entry ARRAY {: at:n unit:n n:n :}
   i 0< i n >= or if E-DATA throw then
   g at i unit * + unit 2 = if U16 else U32 then ;
: SINGLE ( ^image n -- n ) {: g:^ e:n :}
   g e COUNT 1 <> if E-DATA throw then g e 0 VALUE ;
: TAG ( ^image n n -- ) {: g:^ entry:n tag:n :}
   tag case
      256 OF g entry SINGLE g IMAGE-WIDTH ! ENDOF
      257 OF g entry SINGLE g IMAGE-HEIGHT ! ENDOF
      258 OF entry g IMAGE-BITS-TAG ! ENDOF
      259 OF g entry SINGLE g IMAGE-COMPRESSION ! ENDOF
      262 OF g entry SINGLE g IMAGE-PHOTO ! ENDOF
      266 OF g entry SINGLE g IMAGE-FILL-ORDER ! ENDOF
      273 OF entry g IMAGE-OFFSETS ! ENDOF
      274 OF g entry SINGLE g IMAGE-ORIENTATION ! ENDOF
      277 OF g entry SINGLE g IMAGE-SAMPLES ! ENDOF
      278 OF g entry SINGLE g IMAGE-ROWS ! ENDOF
      279 OF entry g IMAGE-SIZES ! ENDOF
      284 OF g entry SINGLE g IMAGE-PLANAR ! ENDOF
      292 OF g entry SINGLE g IMAGE-T4 ! ENDOF
      293 OF g entry SINGLE g IMAGE-T6 ! ENDOF
      317 OF g entry SINGLE g IMAGE-PREDICTOR ! ENDOF
      320 OF entry g IMAGE-PALETTE ! ENDOF
      322 OF E-FORM throw ENDOF 323 OF E-FORM throw ENDOF
      324 OF E-FORM throw ENDOF 325 OF E-FORM throw ENDOF
      330 OF E-FORM throw ENDOF
      338 OF entry g IMAGE-EXTRA ! ENDOF
      339 OF entry g IMAGE-SAMPLE-FORMAT ! ENDOF
   endcase ;
: DIRECTORY ( ^image -- ) {: g:^ :}
   g 4 U32 {: at:n :}
   at 8 < if E-DATA throw then
   g at U16 {: n:n :} g at 2 + n 12 * 4 + NEED
   g at 2 + n 12 * + U32 0<> if E-FORM throw then
   -1 0 begin {: prev:n i:n :} i n < while
      at 2 + i 12 * + {: e:n :} g e U16 {: tag:n :}
      tag prev <= if E-DATA throw then g e tag TAG
      tag i 1+
   repeat ;
: SAMPLE-BITS ( ^image -- n ) {: g:^ :}
   g IMAGE-BITS-TAG @ {: e:n :}
   e 0= if 1 exit then
   g e COUNT g IMAGE-SAMPLES @ <> if E-DATA throw then
   g e 0 VALUE {: bits:n :}
   g IMAGE-SAMPLES @ 0 ?do g e i VALUE bits <> if E-FORM throw then loop bits ;
: SAMPLE-FORMAT ( ^image -- ) {: g:^ :}
   g IMAGE-SAMPLE-FORMAT @ {: e:n :}
   e 0= if exit then
   g e COUNT g IMAGE-SAMPLES @ <> if E-DATA throw then
   g IMAGE-SAMPLES @ 0 ?do g e i VALUE 1 <> if E-FORM throw then loop ;
: ORGANIZATION ( ^image -- ) {: g:^ :}
   g IMAGE-WIDTH @ 0= g IMAGE-HEIGHT @ 0= or g IMAGE-ROWS @ 0= or if E-DATA throw then
   g IMAGE-PLANAR @ 1 <> g IMAGE-ORIENTATION @ 1 <> or if E-FORM throw then
   g IMAGE-PHOTO @ case
      0 OF 1 ENDOF 1 OF 1 ENDOF 2 OF 3 ENDOF 3 OF 1 ENDOF E-FORM throw
   endcase {: base:n :}
   g IMAGE-EXTRA @ {: extra:n :}
   extra 0<> if
      g extra COUNT 1 <> if E-FORM throw then
      g extra SINGLE 2 <> if E-FORM throw then
      g IMAGE-PHOTO @ 3 = if E-FORM throw then true g IMAGE-ALPHA !
   then
   g IMAGE-SAMPLES @ base g IMAGE-ALPHA @ if 1+ then <> if E-FORM throw then
   g SAMPLE-BITS {: bits:n :} bits g IMAGE-BITS !
   bits 1 = bits 2 = or bits 4 = or bits 8 = or bits 16 = or 0= if E-FORM throw then
   base 1 > g IMAGE-ALPHA @ or bits 8 < and if E-FORM throw then
   g SAMPLE-FORMAT
   g IMAGE-PHOTO @ 3 = if
      bits 8 > if E-FORM throw then
      g g IMAGE-PALETTE @ ARRAY {: p:n unit:n n:n :}
      unit 2 <> n 3 1 bits lshift * <> or if E-DATA throw then
      3 g IMAGE-COLOURS ! 16 g IMAGE-DEPTH !
   else base g IMAGE-COLOURS ! bits 8 max g IMAGE-DEPTH ! then
   g IMAGE-COMPRESSION @ case
      1 OF ENDOF 5 OF ENDOF 8 OF ENDOF 32946 OF ENDOF 32773 OF ENDOF
      2 OF ENDOF 3 OF ENDOF 4 OF ENDOF
      E-FORM throw
   endcase
   g IMAGE-PREDICTOR @ dup 1 <> swap 2 <> and if E-FORM throw then
   g IMAGE-PREDICTOR @ 2 = bits 8 < and if E-FORM throw then
   g IMAGE-COMPRESSION @ dup 2 >= swap 4 <= and if
      bits 1 <> g IMAGE-SAMPLES @ 1 <> or g IMAGE-PHOTO @ 1 > or if E-FORM throw then
      g IMAGE-FILL-ORDER @ dup 1 <> swap 2 <> and if E-FORM throw then
      g IMAGE-COMPRESSION @ 3 = if g IMAGE-T4 @ 5 invert and 0<> if E-FORM throw then then
      g IMAGE-COMPRESSION @ 4 = if g IMAGE-T6 @ 0<> if E-FORM throw then then
   else g IMAGE-FILL-ORDER @ 1 <> if E-FORM throw then then
   g IMAGE-HEIGHT @ 1- g IMAGE-ROWS @ / 1+ {: n:n :}
   g g IMAGE-OFFSETS @ ARRAY {: off:n unit:n have:n :}
   have n <> if E-DATA throw then
   g off have unit * SLICE g IMAGE-OFFSET-DATA ! unit g IMAGE-OFFSET-UNIT !
   g g IMAGE-SIZES @ ARRAY {: sizes:n size-unit:n size-count:n :}
   size-count n <> if E-DATA throw then
   g sizes size-count size-unit * SLICE g IMAGE-SIZE-DATA ! size-unit g IMAGE-SIZE-UNIT ! n g IMAGE-STRIPS ! ;
public
: OPEN ( str ^ARENA:arena -- ^image ) {: s:str ar:^ :}
   s STR:LEN 8 < if E-DATA throw then
   ar ARENA:ALLOCATOR [type] image ALLOC:NEW {: g:^ :}
   s g IMAGE-DATA !
   s 0 2 STR:SLICE dup s" II" STR:= if drop true g IMAGE-LITTLE !
   else s" MM" STR:= 0= if E-DATA throw then then
   g 2 U16 42 <> if E-FORM throw then
   1 g IMAGE-SAMPLES ! 1 g IMAGE-COMPRESSION ! -1 g IMAGE-PHOTO !
   1 g IMAGE-PLANAR ! 1 g IMAGE-ORIENTATION ! 1 g IMAGE-PREDICTOR ! 1 g IMAGE-FILL-ORDER !
   $FFFFFFFF g IMAGE-ROWS !
   g DIRECTORY g ORGANIZATION g ;
: INFO ( ^image -- n n n n ) {: g:^ :}
   g IMAGE-WIDTH @ g IMAGE-HEIGHT @ g IMAGE-COLOURS @ g IMAGE-DEPTH @ ;
: TRANSPARENT? ( ^image -- bool ) IMAGE-ALPHA @ ;
private
16384 constant WINDOW
STRUCTURE reader DERIVE addr
   FIELD image ^image
   FIELD row-bytes n
   FIELD chunk n
   FIELD rows n
   FIELD pos n
   FIELD held n
   FIELD raw ^u8
   FIELD decoded ^u8
   FIELD colour ^u8
   FIELD mask ^u8
   FIELD prior ^u8
   FIELD palette str
;STRUCTURE
: INPUT@ ( ^image ^u8 -- n ) {: g:^ p:^ :}
   g IMAGE-BITS @ 8 = if p c@ exit then
   g IMAGE-LITTLE @ if p LE:U16@ else p BE:U16@ then ;
: OUTPUT! ( n ^u8 n -- ) {: v:n p:^ unit:n :}
   unit 1 = if v >U8 p c! else v p BE:U16! then ;
: PREDICT ( ^reader n n -- n ) {: r:^ value:n channel:n :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-PREDICTOR @ 1 = if value exit then
   r READER-PRIOR @ 2 channel * + {: prior:^ :}
   value prior LE:U16@ + 1 g IMAGE-BITS @ lshift 1- and dup prior LE:U16! ;
: PALETTE ( ^reader n ^u8 -- ) {: r:^ index:n dest:^ :}
   r READER-IMAGE @ {: g:^ :} r READER-PALETTE @ STR:DATA {: table:^ :}
   1 g IMAGE-BITS @ lshift {: n:n :}
   3 0 ?do table n i * index + 2 * + g IMAGE-LITTLE @ if LE:U16@ else BE:U16@ then dest i 2 * + BE:U16! loop ;
: SCALED ( ^image n -- n ) {: g:^ v:n :}
   1 g IMAGE-BITS @ lshift 1- {: max:n :}
   g IMAGE-PHOTO @ 0= if max v - else v then
   g IMAGE-BITS @ 8 < if 255 * max / then ;
: PACKED@ ( str n n -- n ) {: data:str i:n bits:n :}
   8 bits / {: per:n :}
   data STR:DATA i per / + c@ per 1- i per mod - bits * rshift 1 bits lshift 1- and ;
: PIXEL ( ^reader str n ^u8 ^u8 -- ) {: r:^ data:str pixel-index:n out:^ mask:^ :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-BITS @ {: bits:n :} g IMAGE-DEPTH @ 8 / {: out-unit:n :}
   bits 8 < if
      data pixel-index bits PACKED@ {: index:n :}
      g IMAGE-PHOTO @ 3 = if r index out PALETTE else g index SCALED out 1 OUTPUT! then exit
   then
   bits 8 / {: unit:n :} g IMAGE-SAMPLES @ {: samples:n :}
   data STR:DATA pixel-index unit * samples * + {: src:^ :}
   g IMAGE-PHOTO @ 3 = if r r g src INPUT@ 0 PREDICT out PALETTE exit then
   g IMAGE-COLOURS @ {: n:n :}
   n 0 ?do
      r g src i unit * + INPUT@ i PREDICT {: v:n :}
      n 1 = if g v SCALED else v then out i out-unit * + out-unit OUTPUT!
   loop
   g IMAGE-ALPHA @ if r g src n unit * + INPUT@ n PREDICT mask out-unit OUTPUT! then ;
: PAINT ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   r READER-IMAGE @ {: g:^ :} g IMAGE-BITS @ {: bits:n :}
   bits 8 < if
      8 bits / {: per:n :} data STR:LEN per * g IMAGE-WIDTH @ r READER-POS @ per * - min
   else data STR:LEN bits 8 / g IMAGE-SAMPLES @ * / then {: pixels:n :}
   g IMAGE-DEPTH @ 8 / {: unit:n :} g IMAGE-COLOURS @ unit * {: colour:n :}
   pixels 0 ?do r data i r READER-COLOUR @ i colour * + r READER-MASK @ i unit * + PIXEL loop
   r READER-COLOUR @ pixels colour * >str
   g IMAGE-ALPHA @ if r READER-MASK @ pixels unit * >str else s" " then sink execute ;
: TARGET ( ^reader -- n ) {: r:^ :} r READER-ROW-BYTES @ r READER-POS @ - r READER-CHUNK @ min ;
: ADVANCE ( ^reader n -- ) {: r:^ n:n :}
   n r READER-POS +! 0 r READER-HELD !
   r READER-POS @ r READER-ROW-BYTES @ = if
      0 r READER-POS ! -1 r READER-ROWS +! 8 0 ?do 0 >U8 r READER-PRIOR @ i + c! loop
   then ;
: FEED ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   0 begin {: at:n :}
      at data STR:LEN = if exit then
      r READER-ROWS @ 0= if E-DATA throw then
      r TARGET {: target:n :} r READER-HELD @ {: held:n :}
      target held - data STR:LEN at - min {: n:n :}
      held 0= n target = and if
         r data at n STR:SLICE sink PAINT r target ADVANCE
      else
         data STR:DATA at + r READER-RAW @ held + n BYTE-COPY n r READER-HELD +!
         r READER-HELD @ target = if r r READER-RAW @ target >str sink PAINT r target ADVANCE then
      then at n +
   again ;
: PACKBITS ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   0 begin {: at:n :}
      at data STR:LEN = if exit then
      data STR:DATA at + c@ {: code:n :}
      code 128 < if
         code 1+ {: n:n :} n data STR:LEN at 1+ - > if E-DATA throw then
         r data at 1+ n STR:SLICE sink FEED at n 1+ +
      else code 128 = if at 1+ else
         at 1+ data STR:LEN >= if E-DATA throw then
         257 code - {: n:n :} data STR:DATA at 1+ + c@ {: v:n :}
         v >U8 r READER-DECODED @ n SPAN:MAKE SPAN:FILL
         r r READER-DECODED @ n >str sink FEED at 2 +
      then then
   again ;
: LZW-IN ( ^reader str [ str str -- ] ^ARENA:arena -- ) {: r:^ data:str sink ar:^ :}
   1 ar LZW:OPEN {: d:^ :}
   0 begin {: at:n :}
      d data at data STR:LEN at - STR:SLICE r READER-DECODED @ WINDOW SPAN:MAKE LZW:STEP {: used:n n:n done:bool :}
      r r READER-DECODED @ n >str sink FEED
      done if at used + data STR:LEN <> if E-DATA throw then exit then
      used n + 0= if E-DATA throw then at used +
   again ;
: FLATE-IN ( ^reader str [ str str -- ] ^ZLIB:zstream -- ) {: r:^ data:str sink d:^ :}
   0 begin {: at:n :}
      d data at data STR:LEN at - STR:SLICE r READER-DECODED @ WINDOW SPAN:MAKE ZLIB:INFLATE-STEP {: used:n n:n done:bool :}
      r r READER-DECODED @ n >str sink FEED
      done if at used + data STR:LEN <> if E-DATA throw then exit then
      used n + 0= if E-DATA throw then at used +
   again ;
: FAX-RUN ( bool n ^reader [ str str -- ] -- ) {: black:bool n:n r:^ sink :}
   black if r READER-IMAGE @ IMAGE-PHOTO @ 0= else r READER-IMAGE @ IMAGE-PHOTO @ 1 = then if 0 else 255 then {: v:n :}
   n begin {: remaining:n :} remaining 0 > while
      remaining WINDOW min {: count:n :}
      v >U8 r READER-COLOUR @ count SPAN:MAKE SPAN:FILL
      r READER-COLOUR @ count >str s" " sink execute remaining count -
   repeat ;
\ The fax reader tolerates optional EOLs in MH data and does not require
\ G3 fill-bit EOLs to end on a byte boundary. Exact row samples still hold.
: FAX ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   r READER-IMAGE @ {: g:^ :} g IMAGE-COMPRESSION @ {: mode:n :}
   mode 4 = if -1 else mode 3 = g IMAGE-T4 @ 1 and 0<> and if 1 else 0 then then {: k:n :}
   [: data g IMAGE-WIDTH @ r READER-ROWS @ k mode 3 = mode 2 = false true
      g IMAGE-FILL-ORDER @ 2 = [: r sink FAX-RUN ;] CCITT:RUNS-ORDER ;] catch {: rc:n :}
   rc CCITT:E-DATA = if E-DATA throw then rc CCITT:E-MODE = if E-FORM throw then rc 0<> if rc throw then
   0 r READER-ROWS ! ;
: STRIP-VALUE ( ^image str n n -- n ) {: g:^ data:str unit:n i:n :}
   data STR:DATA i unit * + g IMAGE-LITTLE @ if
      unit 2 = if LE:U16@ else LE:U32@ then
   else unit 2 = if BE:U16@ else BE:U32@ then then ;
: STRIP ( ^reader n [ str str -- ] -- ) {: r:^ i:n sink :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-HEIGHT @ i g IMAGE-ROWS @ * - g IMAGE-ROWS @ min r READER-ROWS !
   g g IMAGE-OFFSET-DATA @ g IMAGE-OFFSET-UNIT @ i STRIP-VALUE
   g g IMAGE-SIZE-DATA @ g IMAGE-SIZE-UNIT @ i STRIP-VALUE {: at:n bytes:n :}
   g at bytes SLICE {: data:str :}
   g IMAGE-COMPRESSION @ case
      1 OF r data sink FEED ENDOF
      32773 OF r data sink PACKBITS ENDOF
      5 OF r data sink ['] LZW-IN ARENA:WITH ENDOF
      8 OF r data sink ['] FLATE-IN ZLIB:WITH-INFLATE-FRAMED ENDOF
      32946 OF r data sink ['] FLATE-IN ZLIB:WITH-INFLATE-FRAMED ENDOF
      2 OF r data sink FAX ENDOF 3 OF r data sink FAX ENDOF 4 OF r data sink FAX ENDOF
      E-FORM throw
   endcase
   r READER-ROWS @ r READER-HELD @ or r READER-POS @ or 0<> if E-DATA throw then ;
public
\ The sink borrows colour samples in PDF-compatible big-endian order,
\ optionally followed by unassociated alpha at the same depth; no retaining.
: EACH ( ^image [ str str -- ] ^ARENA:arena -- ) {: g:^ sink ar:^ :}
   ar ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :} g r READER-IMAGE !
   g IMAGE-WIDTH @ g IMAGE-SAMPLES @ * g IMAGE-BITS @ * 7 + 8 / r READER-ROW-BYTES !
   g IMAGE-COLOURS @ g IMAGE-DEPTH @ 8 / * {: pixel:n :}
   g IMAGE-BITS @ {: bits:n :}
   bits 8 < if WINDOW pixel / 8 bits / / else
      bits 8 / g IMAGE-SAMPLES @ * {: input:n :}
      WINDOW input / WINDOW pixel / min input *
   then r READER-CHUNK !
   ar WINDOW ARENA:ALLOC drop r READER-RAW !
   ar WINDOW ARENA:ALLOC drop r READER-DECODED !
   ar WINDOW ARENA:ALLOC drop r READER-COLOUR !
   ar WINDOW ARENA:ALLOC drop r READER-MASK !
   ar 8 ARENA:ALLOC drop r READER-PRIOR ! 8 0 ?do 0 >U8 r READER-PRIOR @ i + c! loop
   g IMAGE-PHOTO @ 3 = if
      g g IMAGE-PALETTE @ ARRAY {: p:n unit:n n:n :} g p unit n * SLICE r READER-PALETTE !
   then g IMAGE-STRIPS @ 0 ?do r i sink STRIP loop ;
;package
