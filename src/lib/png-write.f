\ PNG scanlines written directly as bounded IDAT chunks. No whole decoded
\ image, whole compressed stream or intermediary file. The caller supplies
\ a borrowed descriptor and synchronous colour/optional alpha fragments.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/zlib.f
require src/lib/string.f
require src/lib/be.f
require src/lib/span.f
require src/lib/fd.f
package PNG-WRITE
public
-10450 s" invalid PNG writer dimensions or sample fragments" ERROR:CODE E-DATA
private
16384 constant WINDOW
public
STRUCTURE writer OPAQUE DERIVE addr
   FIELD file fd
   FIELD codec ^ZLIB:zstream
   FIELD width n
   FIELD height n
   FIELD colours n
   FIELD sample n
   FIELD alpha bool
   FIELD col n
   FIELD row n
   FIELD compressed ^u8
   FIELD interleaved ^u8
   FIELD framing ^u8
;STRUCTURE
private
: CHUNK ( ^writer str -- ) {: w:^ data:str :}
   w WRITER-FRAMING @ {: four:^ :}
   data STR:LEN 4 - four BE:U32! w WRITER-FILE @ four 4 >str FD:WRITE-FULL
   w WRITER-FILE @ data FD:WRITE-FULL
   data ZLIB:CRC32 four BE:U32! w WRITER-FILE @ four 4 >str FD:WRITE-FULL ;
: HEADER ( ^writer ^ARENA:arena -- ) {: w:^ ar:^ :}
   w WRITER-FILE @ s\" \x89PNG\x0D\x0A\x1A\x0A" FD:WRITE-FULL
   ar 17 ARENA:ALLOC drop {: h:^ :}
   s" IHDR" STR:DATA h 4 BYTE-COPY
   w WRITER-WIDTH @ h 4 + BE:U32! w WRITER-HEIGHT @ h 8 + BE:U32!
   w WRITER-SAMPLE @ 8 * >U8 h 12 + c!
   w WRITER-COLOURS @ 3 = if 2 else 0 then w WRITER-ALPHA @ if 4 + then >U8 h 13 + c!
   3 0 ?do 0 >U8 h 14 + i + c! loop w h 17 >str CHUNK ;
: DEFLATE ( ^writer str bool -- ) {: w:^ data:str finish:bool :}
   0 begin {: at:n :}
      w WRITER-CODEC @ data at data STR:LEN at - STR:SLICE
      w WRITER-COMPRESSED @ 4 + WINDOW SPAN:MAKE finish ZLIB:DEFLATE-STEP {: used:n made:n done:bool :}
      made 0<> if w w WRITER-COMPRESSED @ made 4 + >str CHUNK then
      done if at used + data STR:LEN <> if E-DATA throw then exit then
      finish 0= at used + data STR:LEN = and if exit then
      used made + 0= if E-DATA throw then at used +
   again ;
: PIXELS ( ^writer str str -- ) {: w:^ colour:str mask:str :}
   w WRITER-SAMPLE @ {: sample:n :} w WRITER-COLOURS @ sample * {: stride:n :}
   w WRITER-ALPHA @ if
      colour STR:LEN stride / {: pixels:n :}
      w WRITER-INTERLEAVED @ {: out:^ :} stride sample + {: pixel:n :}
      pixels 0 ?do
         colour STR:DATA i stride * + out i pixel * + stride BYTE-COPY
         mask STR:DATA i sample * + out i pixel * stride + + sample BYTE-COPY
      loop w out pixels pixel * >str false DEFLATE
   else w colour false DEFLATE then ;
public
\ Colour is gray or RGB8/16, big-endian for 16; alpha, if present, has the
\ same precision and unassociated samples. Fragments may cross scanlines.
: APPEND ( ^writer str str -- ) {: w:^ colour:str mask:str :}
   w WRITER-SAMPLE @ {: sample:n :} w WRITER-COLOURS @ sample * {: stride:n :}
   colour STR:LEN stride mod 0<> if E-DATA throw then
   colour STR:LEN stride / {: pixels:n :}
   w WRITER-ALPHA @ if mask STR:LEN pixels sample * <> else mask STR:LEN 0<> then if E-DATA throw then
   0 begin {: at:n :} at pixels < while
      w WRITER-ROW @ w WRITER-HEIGHT @ >= if E-DATA throw then
      w WRITER-COL @ 0= if w s\" \x00" false DEFLATE then
      pixels at - w WRITER-WIDTH @ w WRITER-COL @ - min
      w WRITER-ALPHA @ if WINDOW stride sample + / min then {: n:n :}
      w colour at stride * n stride * STR:SLICE
      w WRITER-ALPHA @ if mask at sample * n sample * STR:SLICE else s" " then PIXELS
      n w WRITER-COL +!
      w WRITER-COL @ w WRITER-WIDTH @ = if 0 w WRITER-COL ! 1 w WRITER-ROW +! then at n +
   repeat ;
private
: FINISH ( ^writer -- ) {: w:^ :}
   w WRITER-ROW @ w WRITER-HEIGHT @ <> w WRITER-COL @ 0<> or if E-DATA throw then
   w s" " true DEFLATE w s" IEND" CHUNK ;
: WRITE-IN ( fd n n n n bool [ ^writer -- ] ^ARENA:arena ^ZLIB:zstream -- )
   {: file:fd width:n height:n colours:n depth:n alpha:bool body ar:^ codec:^ :}
   ar ARENA:ALLOCATOR [type] writer ALLOC:NEW {: w:^ :}
   file w WRITER-FILE ! codec w WRITER-CODEC ! width w WRITER-WIDTH ! height w WRITER-HEIGHT !
   colours w WRITER-COLOURS ! depth 8 / w WRITER-SAMPLE ! alpha w WRITER-ALPHA !
   ar WINDOW 4 + ARENA:ALLOC drop w WRITER-COMPRESSED !
   s" IDAT" STR:DATA w WRITER-COMPRESSED @ 4 BYTE-COPY
   alpha if ar WINDOW ARENA:ALLOC drop w WRITER-INTERLEAVED ! then
   ar 4 ARENA:ALLOC drop w WRITER-FRAMING !
   w ar HEADER w body execute w FINISH ;
: WITH-ARENA ( fd n n n n bool [ ^writer -- ] ^ARENA:arena -- ) ['] WRITE-IN ZLIB:WITH-DEFLATE-FRAMED ;
public
: WITH ( fd n n n n bool [ ^writer -- ] -- )
   {: file:fd w:n h:n colours:n depth:n alpha:bool body :}
   w 0 <= h 0 <= or w $7FFFFFFF > or h $7FFFFFFF > or
   colours 1 <> colours 3 <> and or depth 8 <> depth 16 <> and or if E-DATA throw then
   file w h colours depth alpha body ['] WITH-ARENA ARENA:WITH ;
;package
