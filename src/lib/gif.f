\ Borrowed GIF87a/89a image data, one still frame on its logical screen. The shared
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
require src/lib/fs-anchored.f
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
   FIELD background str
   FIELD global str
   FIELD background-index n
   FIELD width n
   FIELD height n
   FIELD left n
   FIELD top n
   FIELD frame-width n
   FIELD frame-height n
   FIELD partial bool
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
   s at 1+ WORD@ {: x:n :} s at 3 + WORD@ {: y:n :}
   s at 5 + WORD@ {: w:n :} s at 7 + WORD@ {: h:n :}
   w 0= h 0= or x w + r IMAGE-WIDTH @ > or y h + r IMAGE-HEIGHT @ > or if E-DATA throw then
   x r IMAGE-LEFT ! y r IMAGE-TOP ! w r IMAGE-FRAME-WIDTH ! h r IMAGE-FRAME-HEIGHT !
   x 0<> y 0<> or w r IMAGE-WIDTH @ <> or h r IMAGE-HEIGHT @ <> or r IMAGE-PARTIAL !
   s at 9 + BYTE@ {: flags:n :} flags $40 and 0<> r IMAGE-INTERLACE !
   s at 10 + flags TABLE {: local:str next:n :}
   local STR:LEN 0<> if local r IMAGE-PALETTE ! then
   r IMAGE-PALETTE @ STR:LEN 0= if E-DATA throw then
   r IMAGE-TRANSPARENT @ r IMAGE-PALETTE @ STR:LEN 3 / >= if E-DATA throw then
   r IMAGE-PARTIAL @ if
      \ An opaque still uses its global screen background. A transparent
      \ still is placed on a transparent page canvas (including uncovered
      \ pixels), rather than flattening it onto a guessed opaque colour.
      r IMAGE-GLOBAL @ {: palette:str :} r IMAGE-BACKGROUND-INDEX @ {: index:n :}
      index palette STR:LEN 3 / < if palette index 3 * 3 STR:SLICE r IMAGE-BACKGROUND !
      else r IMAGE-TRANSPARENT @ 0< if E-FRAME throw then then
   then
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
   s 11 BYTE@ r IMAGE-BACKGROUND-INDEX !
   s 13 s 10 BYTE@ TABLE {: palette:str next:n :}
   palette r IMAGE-PALETTE ! palette r IMAGE-GLOBAL !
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
   FIELD canvas-row n
   FIELD canvas-col n
   FIELD background-rgb ^u8
   FIELD background-mask ^u8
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
   begin r READER-ROW @ r READER-IMAGE @ IMAGE-FRAME-HEIGHT @ >= r READER-PASS @ 3 < and while
      1 r READER-PASS +! r READER-PASS @ case
         1 OF 4 ENDOF 2 OF 2 ENDOF 3 OF 1 ENDOF 0 swap
      endcase r READER-ROW !
   repeat ;
: SPILL ( ^reader str -- ) {: r:^ data:str :}
   r READER-IMAGE @ IMAGE-FRAME-WIDTH @ {: width:n :} 0 begin {: at:n :}
      at data STR:LEN = if exit then
      width r READER-COLUMN @ - data STR:LEN at - min {: n:n :}
      r READER-FILE @ >FD r READER-ROW @ width * r READER-COLUMN @ + FD:SEEK
      r READER-FILE @ >FD data at n STR:SLICE FD:WRITE-FULL n r READER-COLUMN +!
      r READER-COLUMN @ width = if 0 r READER-COLUMN ! r ROW+ then at n +
   again ;
: PIECE ( ^reader str [ str str -- ] -- ) {: r:^ data:str sink :}
   data STR:LEN r READER-MADE +! r READER-IMAGE @ {: g:^ :}
   g IMAGE-FRAME-WIDTH @ g IMAGE-FRAME-HEIGHT @ * r READER-MADE @ < if E-DATA throw then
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
         r READER-DONE @ 0= r READER-MADE @ g IMAGE-FRAME-WIDTH @ g IMAGE-FRAME-HEIGHT @ * <> or if E-DATA throw then exit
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
: INTERLACED ( ^reader ^LZW:decoder [ str str -- ] -- ) {: r:^ d:^ sink :}
   s" habu-gif" FS:TEMP-FILE FD>N r READER-FILE !
   [: r d sink DECODE r sink REPLAY ;] [: r READER-FILE @ FS:CLOSE-FD drop ;] finally ;
: BACKGROUND ( ^reader n [ str str -- ] -- ) {: r:^ n:n sink :}
   n begin {: left:n :} left 0 > while left WINDOW min {: count:n :}
      r READER-BACKGROUND-RGB @ count 3 * >str
      r READER-IMAGE @ TRANSPARENT? if r READER-BACKGROUND-MASK @ count >str else s" " then sink execute
      left count -
   repeat ;
: PLACE ( str str ^reader [ str str -- ] -- ) {: rgb:str mask:str r:^ sink :}
   r READER-IMAGE @ {: g:^ :}
   0 begin {: at:n :} at rgb STR:LEN 3 / < while
      g IMAGE-FRAME-WIDTH @ r READER-CANVAS-COL @ - rgb STR:LEN 3 / at - min {: n:n :}
      rgb at 3 * n 3 * STR:SLICE g TRANSPARENT? if mask at n STR:SLICE else s" " then sink execute
      n r READER-CANVAS-COL +!
      r READER-CANVAS-COL @ g IMAGE-FRAME-WIDTH @ = if
         r g IMAGE-WIDTH @ g IMAGE-LEFT @ - g IMAGE-FRAME-WIDTH @ - sink BACKGROUND
         0 r READER-CANVAS-COL ! 1 r READER-CANVAS-ROW +!
         r READER-CANVAS-ROW @ g IMAGE-FRAME-HEIGHT @ < if
            r g IMAGE-LEFT @ sink BACKGROUND
         else r g IMAGE-HEIGHT @ g IMAGE-TOP @ - g IMAGE-FRAME-HEIGHT @ - g IMAGE-WIDTH @ * sink BACKGROUND then
      then at n +
   repeat ;
: DECODE-IMAGE ( ^reader ^LZW:decoder [ str str -- ] -- ) {: r:^ d:^ sink :}
   r READER-IMAGE @ IMAGE-INTERLACE @ if r d sink INTERLACED else r d sink DECODE then ;
: COMPOSE ( ^reader ^LZW:decoder [ str str -- ] ^ARENA:arena -- ) {: r:^ d:^ sink ar:^ :}
   r READER-IMAGE @ {: g:^ :}
   ar WINDOW 3 * ARENA:ALLOC drop r READER-BACKGROUND-RGB !
   g IMAGE-BACKGROUND @ {: bg:str :}
   bg STR:LEN 3 = if
      WINDOW 0 ?do bg STR:DATA r READER-BACKGROUND-RGB @ i 3 * + 3 BYTE-COPY loop
   else 0 >U8 r READER-BACKGROUND-RGB @ WINDOW 3 * SPAN:MAKE SPAN:FILL then
   g TRANSPARENT? if
      ar WINDOW ARENA:ALLOC drop r READER-BACKGROUND-MASK !
      0 >U8 r READER-BACKGROUND-MASK @ WINDOW SPAN:MAKE SPAN:FILL
   then
   r g IMAGE-TOP @ g IMAGE-WIDTH @ * sink BACKGROUND r g IMAGE-LEFT @ sink BACKGROUND
   r d [: r sink PLACE ;] DECODE-IMAGE ;
public
\ Sink borrows RGB8 and optional alpha8 spans during the call only.
\ Interlaced indices use an anonymous scratch descriptor.
: EACH ( ^image [ str str -- ] ^ARENA:arena -- ) {: g:^ sink ar:^ :}
   ar ARENA:ALLOCATOR [type] reader ALLOC:NEW {: r:^ :} g r READER-IMAGE !
   ar WINDOW 3 * ARENA:ALLOC drop r READER-RGB !
   ar WINDOW ARENA:ALLOC drop r READER-MASK !
   ar WINDOW ARENA:ALLOC drop r READER-INDICES !
   g IMAGE-MINIMUM @ ar LZW:OPEN-GIF {: d:^ :}
   g IMAGE-PARTIAL @ if r d sink ar COMPOSE else r d sink DECODE-IMAGE then ;
;package
