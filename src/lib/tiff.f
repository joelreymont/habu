\ TIFF 6.0 ordinary single-image strips and tiles. Metadata borrows the source
\ directory/arrays, pixel fragments are bounded even for wide rows. The
\ decoder does not copy strips/tiles or retain a raster. Tiled images use
\ anonymous tile-band byte spools for bounded row reconstruction. Unsupported topology,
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
require src/lib/fs-anchored.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/vector.f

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
   FIELD tile-width n
   FIELD tile-height n
   FIELD tile-offsets n
   FIELD tile-sizes n
   FIELD across n
   FIELD tiled bool
   FIELD bits n
   FIELD bits-tag n
   FIELD compression n
   FIELD photo n
   FIELD samples n
   FIELD planar n
   FIELD separate bool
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
      322 OF g entry SINGLE g IMAGE-TILE-WIDTH ! ENDOF
      323 OF g entry SINGLE g IMAGE-TILE-HEIGHT ! ENDOF
      324 OF entry g IMAGE-TILE-OFFSETS ! ENDOF
      325 OF entry g IMAGE-TILE-SIZES ! ENDOF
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
: TILE-COUNT ( ^image -- n ) {: g:^ :}
   g IMAGE-TILE-WIDTH @ {: w:n :} g IMAGE-TILE-HEIGHT @ {: h:n :}
   w 0 <= h 0 <= or w 15 and 0<> or h 15 and 0<> or if E-FORM throw then
   g IMAGE-TILE-OFFSETS @ 0= g IMAGE-TILE-SIZES @ 0= or if E-DATA throw then
   g IMAGE-OFFSETS @ 0<> g IMAGE-SIZES @ 0<> or if E-FORM throw then
   g IMAGE-TILE-OFFSETS @ g IMAGE-OFFSETS ! g IMAGE-TILE-SIZES @ g IMAGE-SIZES !
   g IMAGE-WIDTH @ 1- w / 1+ dup g IMAGE-ACROSS !
   g IMAGE-HEIGHT @ 1- h / 1+ *
   true g IMAGE-TILED ! ;
: ORGANIZATION ( ^image -- ) {: g:^ :}
   g IMAGE-WIDTH @ 0= g IMAGE-HEIGHT @ 0= or g IMAGE-ROWS @ 0= or if E-DATA throw then
   g IMAGE-PLANAR @ dup 1 <> swap 2 <> and g IMAGE-ORIENTATION @ 1 <> or if E-FORM throw then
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
   g IMAGE-PLANAR @ 2 = g IMAGE-SAMPLES @ 1 > and g IMAGE-SEPARATE !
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
   g IMAGE-TILE-WIDTH @ g IMAGE-TILE-HEIGHT @ or g IMAGE-TILE-OFFSETS @ or g IMAGE-TILE-SIZES @ or 0<> if
      g TILE-COUNT
   else g IMAGE-HEIGHT @ 1- g IMAGE-ROWS @ / 1+ then {: n:n :}
   g g IMAGE-OFFSETS @ ARRAY {: off:n unit:n have:n :}
   n g IMAGE-SEPARATE @ if g IMAGE-SAMPLES @ * then {: total:n :}
   have total <> if E-DATA throw then
   g off have unit * SLICE g IMAGE-OFFSET-DATA ! unit g IMAGE-OFFSET-UNIT !
   g g IMAGE-SIZES @ ARRAY {: sizes:n size-unit:n size-count:n :}
   size-count total <> if E-DATA throw then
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
   FIELD width n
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
   FIELD tile-x n
   FIELD tile-y n
   FIELD tile-row n
   FIELD tile-col n
   FIELD colour-fd n
   FIELD mask-fd n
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
      8 bits / {: per:n :} data STR:LEN per * r READER-WIDTH @ r READER-POS @ per * - min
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
STRUCTURE pull DERIVE addr
   FIELD data str
   FIELD codec n
   FIELD input-pos n
   FIELD done bool
   FIELD pending n
   FIELD repeated bool
   FIELD value n
   FIELD lzw nullable<LZW:decoder>
   FIELD zlib nullable<ZLIB:zstream>
;STRUCTURE
CAST: >PULL ( ^u8 -- ^pull )
: PULL-DISPOSE ( ^u8 -- )
   >PULL PULL-ZLIB @ MATCH nullable none OF ENDOF some OF ZLIB:INFLATE-CLOSE ENDOF ;MATCH ;
: OPEN-PULL ( str n ^ARENA:arena -- ^pull ) {: data:str codec:n ar:^ :}
   ar [type] pull width>n ['] PULL-DISPOSE ARENA:ALLOC-DISPOSE drop >PULL {: p:^ :}
   data p PULL-DATA ! codec p PULL-CODEC !
   0 p PULL-INPUT-POS ! false p PULL-DONE ! 0 p PULL-PENDING !
   false p PULL-REPEATED ! 0 p PULL-VALUE ! NULLABLE:NONE p PULL-LZW ! NULLABLE:NONE p PULL-ZLIB !
   codec 5 = if 1 ar LZW:OPEN NULLABLE:SOME p PULL-LZW ! then
   codec 8 = codec 32946 = or if ZLIB:INFLATE-FRAMED-OPEN NULLABLE:SOME p PULL-ZLIB ! then p ;
: RAW-PULL ( ^pull ^u8 n -- n ) {: p:^ dest:^ room:n :}
   p PULL-DATA @ {: data:str :} p PULL-INPUT-POS @ {: at:n :}
   data STR:LEN at - room min {: n:n :}
   data STR:DATA at + dest n BYTE-COPY n p PULL-INPUT-POS +!
   p PULL-INPUT-POS @ data STR:LEN = if true p PULL-DONE ! then n ;
: PACK-PACKET ( ^pull -- ) {: p:^ :}
   p PULL-DATA @ {: data:str :}
   begin p PULL-INPUT-POS @ data STR:LEN < while
      data STR:DATA p PULL-INPUT-POS @ + c@ {: code:n :} 1 p PULL-INPUT-POS +!
      code 128 <> if
         code 128 < if
            code 1+ {: count:n :} count data STR:LEN p PULL-INPUT-POS @ - > if E-DATA throw then
            count p PULL-PENDING ! false p PULL-REPEATED !
         else
            p PULL-INPUT-POS @ data STR:LEN = if E-DATA throw then
            data STR:DATA p PULL-INPUT-POS @ + c@ p PULL-VALUE ! 1 p PULL-INPUT-POS +!
            257 code - p PULL-PENDING ! true p PULL-REPEATED !
         then exit
      then
   repeat true p PULL-DONE ! ;
: PACK-PULL ( ^pull ^u8 n -- n ) {: p:^ dest:^ room:n :}
   p PULL-PENDING @ 0= if p PACK-PACKET then
   p PULL-DONE @ if 0 exit then
   p PULL-PENDING @ room min {: n:n :}
   p PULL-REPEATED @ if p PULL-VALUE @ >U8 dest n SPAN:MAKE SPAN:FILL
   else p PULL-DATA @ STR:DATA p PULL-INPUT-POS @ + dest n BYTE-COPY n p PULL-INPUT-POS +! then
   n negate p PULL-PENDING +! n ;
: COMPRESSED-PULL ( ^pull ^u8 n -- n ) {: p:^ dest:^ room:n :}
   p PULL-DATA @ {: data:str :} p PULL-INPUT-POS @ {: at:n :}
   data at data STR:LEN at - STR:SLICE {: input:str :}
   dest room SPAN:MAKE {: output:SPAN:span<u8> :}
   p PULL-CODEC @ 5 = if
      p PULL-LZW @ MATCH nullable some OF input output LZW:STEP ENDOF none OF E-DATA throw ENDOF ;MATCH
   else p PULL-ZLIB @ MATCH nullable some OF input output ZLIB:INFLATE-STEP ENDOF none OF E-DATA throw ENDOF ;MATCH then
   {: used:n n:n done:bool :} used p PULL-INPUT-POS +!
   done if p PULL-INPUT-POS @ data STR:LEN <> if E-DATA throw then true p PULL-DONE !
   else used n + 0= if E-DATA throw then then n ;
: PULL-READ ( ^pull ^u8 n -- n ) {: p:^ dest:^ room:n :}
   0 begin {: made:n :}
      made room = p PULL-DONE @ or if made exit then
      p PULL-CODEC @ case
         1 OF p dest made + room made - RAW-PULL ENDOF
         32773 OF p dest made + room made - PACK-PULL ENDOF
         drop p dest made + room made - COMPRESSED-PULL 0
      endcase made +
   again ;
: PULLED ( ^reader str [ str str -- ] ^ARENA:arena -- ) {: r:^ data:str sink ar:^ :}
   data r READER-IMAGE @ IMAGE-COMPRESSION @ ar OPEN-PULL {: p:^ :}
   begin p PULL-DONE @ 0= while
      p r READER-DECODED @ WINDOW PULL-READ {: n:n :}
      r r READER-DECODED @ n >str sink FEED
   repeat ;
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
   [: data r READER-WIDTH @ r READER-ROWS @ k mode 3 = mode 2 = false true
      g IMAGE-FILL-ORDER @ 2 = [: r sink FAX-RUN ;] CCITT:RUNS-ORDER ;] catch {: rc:n :}
   rc CCITT:E-DATA = if E-DATA throw then rc CCITT:E-MODE = if E-FORM throw then rc 0<> if rc throw then
   0 r READER-ROWS ! ;
: STRIP-VALUE ( ^image str n n -- n ) {: g:^ data:str unit:n i:n :}
   data STR:DATA i unit * + g IMAGE-LITTLE @ if
      unit 2 = if LE:U16@ else LE:U32@ then
   else unit 2 = if BE:U16@ else BE:U32@ then then ;
: STRIP-DATA ( ^image n -- str ) {: g:^ i:n :}
   g g IMAGE-OFFSET-DATA @ g IMAGE-OFFSET-UNIT @ i STRIP-VALUE
   g g IMAGE-SIZE-DATA @ g IMAGE-SIZE-UNIT @ i STRIP-VALUE {: at:n bytes:n :}
   g at bytes SLICE ;
: PLANAR-CHUNK ( ^reader ^VEC:vector<^pull> n [ str str -- ] -- ) {: r:^ pulls:^ n:n sink :}
   r READER-IMAGE @ {: g:^ :} g IMAGE-DEPTH @ 8 / {: unit:n :}
   g IMAGE-COLOURS @ {: colours:n :} colours unit * {: stride:n :}
   n unit * {: bytes:n :}
   g IMAGE-SAMPLES @ 0 ?do
      i {: plane:n :}
      pulls plane VEC:AT @ r READER-RAW @ bytes PULL-READ bytes <> if E-DATA throw then
      n 0 ?do
         r g r READER-RAW @ i unit * + INPUT@ plane PREDICT {: v:n :}
         plane colours < if
            colours 1 = if g v SCALED else v then
            r READER-COLOUR @ i stride * + plane unit * + unit OUTPUT!
         else v r READER-MASK @ i unit * + unit OUTPUT! then
      loop
   loop
   r READER-COLOUR @ n stride * >str g IMAGE-ALPHA @ if r READER-MASK @ bytes >str else s" " then sink execute ;
: PLANAR-ROW ( ^reader ^VEC:vector<^pull> [ str str -- ] -- ) {: r:^ pulls:^ sink :}
   r READER-IMAGE @ {: g:^ :} g IMAGE-COLOURS @ g IMAGE-DEPTH @ 8 / * {: stride:n :}
   8 0 ?do 0 >U8 r READER-PRIOR @ i + c! loop
   r READER-WIDTH @ begin {: left:n :} left 0 > while
      left WINDOW stride / min {: n:n :}
      r pulls n sink PLANAR-CHUNK left n -
   repeat ;
: PLANAR-IN ( ^reader n [ str str -- ] ^ARENA:arena -- ) {: r:^ part:n sink ar:^ :}
   r READER-IMAGE @ {: g:^ :} ar ARENA:ALLOCATOR g IMAGE-SAMPLES @ [type] ^pull VEC:NEW-N {: pulls:^ :}
   g IMAGE-SAMPLES @ 0 ?do
      g i g IMAGE-STRIPS @ * part + STRIP-DATA g IMAGE-COMPRESSION @ ar OPEN-PULL pulls i VEC:AT !
   loop
   r READER-ROWS @ 0 ?do r pulls sink PLANAR-ROW loop
   g IMAGE-SAMPLES @ 0 ?do
      pulls i VEC:AT @ r READER-RAW @ 1 PULL-READ 0<> if E-DATA throw then
   loop 0 r READER-ROWS ! ;
: STRIP ( ^reader n [ str str -- ] -- ) {: r:^ i:n sink :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-TILED @ if g IMAGE-TILE-HEIGHT @ else g IMAGE-HEIGHT @ i g IMAGE-ROWS @ * - g IMAGE-ROWS @ min then r READER-ROWS !
   g IMAGE-SEPARATE @ if r i sink ['] PLANAR-IN ARENA:WITH
   else g i STRIP-DATA {: data:str :}
      g IMAGE-COMPRESSION @ case
         1 OF r data sink FEED ENDOF
         2 OF r data sink FAX ENDOF 3 OF r data sink FAX ENDOF 4 OF r data sink FAX ENDOF
         r data sink ['] PULLED ARENA:WITH
      endcase
   then
   r READER-ROWS @ r READER-HELD @ or r READER-POS @ or 0<> if E-DATA throw then ;
: TILE-WRITE ( n n str -- ) {: file:n offset:n data:str :}
   file >FD offset FD:SEEK file >FD data FD:WRITE-FULL ;
: TILE-PLACE ( str str ^reader [ str str -- ] -- ) {: colour:str alpha:str r:^ sink :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-DEPTH @ 8 / {: unit:n :} g IMAGE-COLOURS @ unit * {: pixel:n :}
   colour STR:LEN pixel / {: n:n :}
   r READER-TILE-COL @ n + g IMAGE-TILE-WIDTH @ > r READER-TILE-ROW @ g IMAGE-TILE-HEIGHT @ >= or if E-DATA throw then
   r READER-TILE-X @ r READER-TILE-COL @ + {: x:n :}
   r READER-TILE-Y @ r READER-TILE-ROW @ + {: y:n :}
   y g IMAGE-HEIGHT @ < x g IMAGE-WIDTH @ < and if
      g IMAGE-WIDTH @ x - n min {: visible:n :}
      colour 0 visible pixel * STR:SLICE
      g IMAGE-ALPHA @ if alpha 0 visible unit * STR:SLICE else s" " then sink execute
   then
   n r READER-TILE-COL +!
   r READER-TILE-COL @ g IMAGE-TILE-WIDTH @ = if 0 r READER-TILE-COL ! 1 r READER-TILE-ROW +! then ;
: TILE-SPOOL ( str str ^reader -- ) {: colour:str alpha:str r:^ :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-DEPTH @ 8 / {: unit:n :} g IMAGE-COLOURS @ unit * {: pixel:n :}
   r READER-TILE-ROW @ g IMAGE-WIDTH @ * r READER-TILE-X @ + r READER-TILE-COL @ + {: at:n :}
   r READER-COLOUR-FD @ at pixel * colour TILE-WRITE
   g IMAGE-ALPHA @ if r READER-MASK-FD @ at unit * alpha TILE-WRITE then ;
: TILE-TO-SPOOL ( str str ^reader -- ) {: colour:str alpha:str r:^ :}
   colour alpha r [: r TILE-SPOOL ;] TILE-PLACE ;
: TILE ( ^reader n [ str str -- ] -- ) {: r:^ i:n sink :}
   r READER-IMAGE @ {: g:^ :}
   i g IMAGE-ACROSS @ mod g IMAGE-TILE-WIDTH @ * r READER-TILE-X !
   i g IMAGE-ACROSS @ / g IMAGE-TILE-HEIGHT @ * r READER-TILE-Y !
   0 r READER-TILE-ROW ! 0 r READER-TILE-COL !
   r i sink STRIP
   r READER-TILE-COL @ 0<> r READER-TILE-ROW @ g IMAGE-TILE-HEIGHT @ <> or if E-DATA throw then ;
: TILE-READ ( n ^u8 n -- ) {: file:n buffer:^ n:n :}
   file >FD buffer n SPAN:MAKE FD:READ-EXACT MATCH FD:fill full OF ENDOF eof OF E-DATA throw ENDOF ;MATCH ;
: TILE-REPLAY ( ^reader n [ str str -- ] -- ) {: r:^ rows:n sink :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-DEPTH @ 8 / {: unit:n :} g IMAGE-COLOURS @ unit * {: pixel:n :}
   r READER-COLOUR-FD @ >FD 0 FD:SEEK g IMAGE-ALPHA @ if r READER-MASK-FD @ >FD 0 FD:SEEK then
   g IMAGE-WIDTH @ rows * begin {: remaining:n :} remaining 0 > while
      remaining WINDOW pixel / min {: n:n :}
      r READER-COLOUR-FD @ r READER-COLOUR @ n pixel * TILE-READ
      r READER-COLOUR @ n pixel * >str
      g IMAGE-ALPHA @ if r READER-MASK-FD @ r READER-MASK @ n unit * TILE-READ
         r READER-MASK @ n unit * >str else s" " then sink execute
      remaining n -
   repeat ;
: TILES ( ^reader [ str str -- ] -- ) {: r:^ sink :}
   r READER-IMAGE @ {: g:^ :} g IMAGE-ACROSS @ {: across:n :}
   g IMAGE-STRIPS @ across / 0 ?do
      i {: band:n :} across 0 ?do r band across * i + [: r TILE-TO-SPOOL ;] TILE loop
      r g IMAGE-HEIGHT @ band g IMAGE-TILE-HEIGHT @ * - g IMAGE-TILE-HEIGHT @ min sink TILE-REPLAY
   loop ;
: TILES-DIRECT ( ^reader [ str str -- ] -- ) {: r:^ sink :}
   r READER-IMAGE @ IMAGE-STRIPS @ 0 ?do r i [: r sink TILE-PLACE ;] TILE loop ;
: TILES-MASK ( ^reader [ str str -- ] -- ) {: r:^ sink :}
   r READER-IMAGE @ IMAGE-ALPHA @ if
      s" tiff-tile-mask" FS:TEMP-FILE FD>N r READER-MASK-FD !
      [: r sink TILES ;] [: r READER-MASK-FD @ FS:CLOSE-FD drop ;] finally
   else r sink TILES then ;
: TILES-IN ( ^reader [ str str -- ] -- ) {: r:^ sink :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-ACROSS @ 1 = if r sink TILES-DIRECT exit then
   g IMAGE-WIDTH @ $7FFFFFFFFFFFFFFF g IMAGE-HEIGHT @ g IMAGE-TILE-HEIGHT @ min / g IMAGE-COLOURS @ g IMAGE-DEPTH @ 8 / * / > if E-FORM throw then
   s" tiff-tile-colour" FS:TEMP-FILE FD>N r READER-COLOUR-FD !
   [: r sink TILES-MASK ;] [: r READER-COLOUR-FD @ FS:CLOSE-FD drop ;] finally ;
public
\ The sink borrows colour samples in PDF-compatible big-endian order,
\ optionally followed by unassociated alpha at the same depth; no retaining.
: EACH ( ^image [ str str -- ] ^ARENA:arena -- ) {: g:^ sink ar:^ :}
   ar ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :} g r READER-IMAGE !
   g IMAGE-TILED @ if g IMAGE-TILE-WIDTH @ else g IMAGE-WIDTH @ then dup r READER-WIDTH !
   g IMAGE-SAMPLES @ * g IMAGE-BITS @ * 7 + 8 / r READER-ROW-BYTES !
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
   then g IMAGE-TILED @ if r sink TILES-IN else g IMAGE-STRIPS @ 0 ?do r i sink STRIP loop then ;
;package
