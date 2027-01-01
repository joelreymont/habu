\ Borrowed GIF87a/89a image data, one complete still frame. The shared
\ LZW dictionary and fixed windows emit pixels; interlace spills the
\ indices to a seekable scratch file rather than retaining a raster.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/span.f
require src/lib/le.f
require src/lib/lzw.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fd.f

package GIF
public
-10420 s" invalid GIF image data" ERROR:CODE E-DATA
-10421 s" unsupported GIF frame" ERROR:CODE E-FRAME
-10422 s" animated GIF image" ERROR:CODE E-ANIMATED
STRUCTURE image OPAQUE DERIVE addr
   FIELD data str
   FIELD palette str
   FIELD width n
   FIELD height n
   FIELD transparent n
   FIELD interlace bool
   FIELD minimum n
   FIELD blocks n
;STRUCTURE
private
: NEED ( str n n -- ) {: s:str at:n n:n :}
   at 0< n 0< or at s STR:LEN > or n s STR:LEN at - > or if E-DATA throw then ;
: BYTE@ ( str n -- n ) {: s:str at:n :} s at 1 NEED s STR:DATA at + c@ ;
: WORD@ ( str n -- n ) {: s:str at:n :} s at 2 NEED s STR:DATA at + LE:U16@ ;
: TABLE ( str n n -- str n ) {: s:str at:n flags:n :}
   flags $80 and 0= if s" " at exit then
   3 2 flags 7 and lshift * {: bytes:n :}
   s at bytes NEED s at bytes STR:SLICE at bytes + ;
: BLOCK-END ( str n -- n ) {: s:str start:n :}
   start begin {: at:n :}
      s at BYTE@ {: size:n :} size 0= if at 1+ exit then
      s at 1+ size NEED at size 1+ +
   again ;
: EXTENSION ( str n ^image -- n ) {: s:str at:n r:^ :}
   s at 1+ BYTE@ case
      $F9 OF
         s at 2 + BYTE@ 4 <> s at 7 + BYTE@ 0<> or if E-DATA throw then
         s at 3 + BYTE@ 1 and 0<> if s at 6 + BYTE@ else -1 then r IMAGE-TRANSPARENT !
         at 8 +
      ENDOF
      $FE OF s at 2 + BLOCK-END ENDOF
      $FF OF s at 2 + BLOCK-END ENDOF
      $01 OF E-FRAME throw ENDOF
      E-FRAME throw
   endcase ;
: FRAME ( str n ^image -- n ) {: s:str at:n r:^ :}
   s at 10 NEED
   s at 1+ WORD@ 0<> s at 3 + WORD@ 0<> or
   s at 5 + WORD@ r IMAGE-WIDTH @ <> or s at 7 + WORD@ r IMAGE-HEIGHT @ <> or if E-FRAME throw then
   s at 9 + BYTE@ {: flags:n :} flags $40 and 0<> r IMAGE-INTERLACE !
   s at 10 + flags TABLE {: local:str next:n :}
   local STR:LEN 0<> if local r IMAGE-PALETTE ! then
   r IMAGE-PALETTE @ STR:LEN 0= if E-DATA throw then
   r IMAGE-TRANSPARENT @ r IMAGE-PALETTE @ STR:LEN 3 / >= if E-DATA throw then
   s next BYTE@ {: minimum:n :} minimum 2 < minimum 8 > or if E-DATA throw then
   minimum r IMAGE-MINIMUM ! next 1+ r IMAGE-BLOCKS !
   s next 1+ BLOCK-END ;
: SCAN ( str n ^image -- ) {: s:str start:n r:^ :}
   start false begin {: at:n image?:bool :}
      s at BYTE@ case
         $21 OF image? s at 1+ BYTE@ $F9 = and if E-FRAME throw then s at r EXTENSION image? ENDOF
         $2C OF image? if E-ANIMATED throw then s at r FRAME true ENDOF
         $3B OF image? 0= at 1+ s STR:LEN <> or if E-DATA throw then exit ENDOF
         E-DATA throw
      endcase
   again ;
public
: OPEN ( str ^ARENA:arena -- ^image ) {: s:str ar:^ :}
   s 0 13 NEED
   s 0 6 STR:SLICE dup s" GIF87a" STR:= swap s" GIF89a" STR:= or 0= if E-DATA throw then
   ar ARENA:ALLOCATOR [type] image ALLOC:NEW {: r:^ :}
   s r IMAGE-DATA ! s 6 WORD@ r IMAGE-WIDTH ! s 8 WORD@ r IMAGE-HEIGHT !
   r IMAGE-WIDTH @ 0= r IMAGE-HEIGHT @ 0= or if E-DATA throw then
   -1 r IMAGE-TRANSPARENT !
   s 13 s 10 BYTE@ TABLE {: palette:str next:n :} palette r IMAGE-PALETTE !
   s next r SCAN r ;
: SIZE ( ^image -- n n ) {: r:^ :} r IMAGE-WIDTH @ r IMAGE-HEIGHT @ ;
: TRANSPARENT? ( ^image -- bool ) IMAGE-TRANSPARENT @ 0< 0= ;
private
4096 constant WINDOW
STRUCTURE reader DERIVE addr
   FIELD image ^image
   FIELD rgb ^u8
   FIELD mask ^u8
   FIELD indices ^u8
   FIELD made n
   FIELD done bool
   FIELD file n
   FIELD row n
   FIELD column n
   FIELD pass n
;STRUCTURE
: PAINT ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   r READER-IMAGE @ {: g:^ :}
   g IMAGE-PALETTE @ {: palette:str :} g IMAGE-TRANSPARENT @ {: transparent:n :}
   data STR:LEN 0 ?do
      data STR:DATA i + c@ {: idx:n :}
      idx palette STR:LEN 3 / >= if E-DATA throw then
      palette STR:DATA 3 idx * + r READER-RGB @ i 3 * + 3 BYTE-COPY
      idx transparent = if 0 else 255 then >U8 r READER-MASK @ i + c!
   loop
   r READER-RGB @ data STR:LEN 3 * >str
   transparent 0< if s" " else r READER-MASK @ data STR:LEN >str then sink execute ;
: ROW+ ( ^reader -- ) {: r:^ :}
   r READER-PASS @ 2 < if 8 else r READER-PASS @ 2 = if 4 else 2 then then r READER-ROW +!
   begin r READER-ROW @ r READER-IMAGE @ IMAGE-HEIGHT @ >= r READER-PASS @ 3 < and while
      1 r READER-PASS +! r READER-PASS @ case
         1 OF 4 ENDOF 2 OF 2 ENDOF 3 OF 1 ENDOF 0 swap
      endcase r READER-ROW !
   repeat ;
: SPILL ( ^reader str -- ) {: r:^ data:str :}
   r READER-IMAGE @ IMAGE-WIDTH @ {: width:n :} 0 begin {: at:n :}
      at data STR:LEN = if exit then
      width r READER-COLUMN @ - data STR:LEN at - min {: n:n :}
      r READER-FILE @ >FD r READER-ROW @ width * r READER-COLUMN @ + FD:SEEK
      r READER-FILE @ >FD data at n STR:SLICE FD:WRITE-FULL n r READER-COLUMN +!
      r READER-COLUMN @ width = if 0 r READER-COLUMN ! r ROW+ then at n +
   again ;
: PIECE ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   data STR:LEN r READER-MADE +! r READER-IMAGE @ SIZE * r READER-MADE @ < if E-DATA throw then
   r READER-IMAGE @ IMAGE-INTERLACE @ if r data SPILL else r data sink PAINT then ;
: FEED ( ^reader ^LZW:decoder str [ str str -- ] -- ) {: r:^ d:^ input:str sink :}
   0 begin {: at:n :}
      r READER-DONE @ if at input STR:LEN <> if E-DATA throw then exit then
      d input at input STR:LEN at - STR:SLICE r READER-INDICES @ WINDOW SPAN:MAKE LZW:STEP {: used:n made:n done:bool :}
      made 0<> if r r READER-INDICES @ made >str sink PIECE then
      done if true r READER-DONE ! then
      used made + 0= done 0= and if at input STR:LEN <> if E-DATA throw then exit then
      at used +
   again ;
: DECODE ( ^reader ^LZW:decoder [ str str -- ] -- ) {: r:^ d:^ sink :}
   r READER-IMAGE @ {: g:^ :} g IMAGE-DATA @ {: s:str :}
   g IMAGE-BLOCKS @ begin {: at:n :}
      s at BYTE@ {: n:n :} n 0= if
         r d s" " sink FEED
         r READER-DONE @ 0= r READER-MADE @ g SIZE * <> or if E-DATA throw then exit
      then
      r d s at 1+ n STR:SLICE sink FEED at n 1+ +
   again ;
: REPLAY ( ^reader [ str str -- ] -- ) {: r:^ sink :}
   r READER-FILE @ >FD 0 FD:SEEK
   r READER-MADE @ begin dup 0 > while {: left:n :}
      left WINDOW min {: n:n :}
      r READER-FILE @ >FD r READER-INDICES @ n SPAN:MAKE FD:READ-EXACT MATCH FD:fill
         full OF ENDOF eof OF E-DATA throw ENDOF ;MATCH
      r r READER-INDICES @ n >str sink PAINT left n -
   repeat drop ;
: INTERLACED ( ^reader ^LZW:decoder str [ str str -- ] -- ) {: r:^ d:^ scratch:str sink :}
   scratch s" " FS:WRITE-ALL
   [: scratch FS:OPEN-RDWR-NOFOLLOW FD>N r READER-FILE !
      [: r d sink DECODE r sink REPLAY ;] [: r READER-FILE @ FS:CLOSE-FD drop ;] finally ;]
   [: scratch FS:REMOVE-FILE ;] finally ;
public
\ Sink borrows RGB8 and optional alpha8 spans during the call only.
\ Scratch is a caller-owned disposable path, used only for interlace.
: EACH ( ^image str [ str str -- ] ^ARENA:arena -- ) {: g:^ scratch:str sink ar:^ :}
   ar ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :} g r READER-IMAGE !
   ar WINDOW 3 * ARENA:ALLOC drop r READER-RGB !
   ar WINDOW ARENA:ALLOC drop r READER-MASK !
   ar WINDOW ARENA:ALLOC drop r READER-INDICES !
   g IMAGE-MINIMUM @ ar LZW:OPEN-GIF {: d:^ :}
   g IMAGE-INTERLACE @ if r d scratch sink INTERLACED else r d sink DECODE then ;
;package
