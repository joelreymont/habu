\ Ordinary Windows DIB in a BMP file: palette, RGB, bitfields and RLE.
\ The source is borrowed; fixed output windows are reused. RLE uses an
\ anonymous sparse index spool to reverse the bottom-up row order.
\ The reserved fourth byte of BI_RGB32 is not alpha. Wider bitfields retain
\ a sixteen-bit sample instead of discarding their precision.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/le.f
require src/lib/be.f
require src/lib/vector.f
require src/lib/fs-anchored.f
require src/lib/fs-mutate.f
require src/lib/fd.f
require src/lib/span.f

package BMP
public
-10440 s" invalid Windows bitmap data" ERROR:CODE E-DATA
-10441 s" unsupported Windows bitmap organization" ERROR:CODE E-FORM
private
STRUCTURE bit-field DERIVE addr
   FIELD mask n
   FIELD shift n
   FIELD max n
;STRUCTURE
public
STRUCTURE image OPAQUE DERIVE addr
   FIELD data str
   FIELD width n
   FIELD height n
   FIELD top-down bool
   FIELD bits n
   FIELD stride n
   FIELD pixels n
   FIELD rle str
   FIELD compression n
   FIELD palette str
   FIELD depth n
   FIELD masks ^VEC:vector<bit-field>
   FIELD alpha bool
;STRUCTURE
private
: S32 ( ^u8 -- n ) LE:U32@ dup $80000000 and 0<> if $100000000 - then ;
: NEED ( str n n -- ) {: s:str at:n n:n :}
   at 0< n 0< or at s STR:LEN > or n s STR:LEN at - > or if E-DATA throw then ;
: U32 ( str n -- n ) {: s:str at:n :} s at 4 NEED s STR:DATA at + LE:U32@ ;
: SHIFT ( n -- n ) {: mask:n :}
   0 begin dup mask swap rshift 1 and 0= while 1+ repeat ;
: FIELD! ( n ^bit-field -- ) {: mask:n c:^ :}
   mask 0= if E-DATA throw then
   mask SHIFT {: shift:n :} mask shift rshift {: max:n :}
   max max 1+ and 0<> if E-DATA throw then
   mask c BIT-FIELD-MASK ! shift c BIT-FIELD-SHIFT ! max c BIT-FIELD-MAX ! ;
: MASKS ( ^image n n n n ^ARENA:arena -- ) {: g:^ red:n green:n blue:n alpha:n ar:^ :}
   red green and red blue and or green blue and or alpha red green or blue or and or 0<> if E-DATA throw then
   red green or blue or alpha or 1 g IMAGE-BITS @ lshift >= if E-DATA throw then
   ar ARENA:ALLOCATOR 4 [type] bit-field VEC:NEW-N {: masks:^ :}
   red masks 0 VEC:AT FIELD! green masks 1 VEC:AT FIELD! blue masks 2 VEC:AT FIELD!
   alpha 0<> if alpha masks 3 VEC:AT FIELD! true g IMAGE-ALPHA ! then
   red green or blue or alpha or 0= if E-DATA throw then
   4 0 ?do masks i VEC:AT BIT-FIELD-MAX @ 255 > if 16 g IMAGE-DEPTH ! then loop
   masks g IMAGE-MASKS ! ;
: BITFIELDS ( ^image n n ^ARENA:arena -- ) {: g:^ header:n compression:n ar:^ :}
   g IMAGE-DATA @ {: s:str :}
   header 40 = if
      compression 6 = if 16 else 12 then {: bytes:n :}
      s 54 bytes NEED 54 bytes + g IMAGE-PIXELS @ > if E-DATA throw then
   else header 52 < if E-FORM throw then then
   compression 6 = header 40 <> and header 56 < and if E-FORM throw then
   g s 54 U32 s 58 U32 s 62 U32
   header 56 >= compression 6 = or if s 66 U32 else 0 then {: alpha:n :}
   compression 6 = alpha 0= and if E-DATA throw then
   alpha ar MASKS ;
: PALETTE ( ^image n -- ) {: g:^ header:n :}
   g IMAGE-DATA @ {: s:str :} s 46 U32 {: used:n :}
   1 g IMAGE-BITS @ lshift {: maximum:n :}
   used 0= if maximum else used then {: n:n :}
   n maximum > if E-DATA throw then
   header 14 + {: at:n :}
   at n 4 * + g IMAGE-PIXELS @ > if E-DATA throw then
   s at n 4 * NEED s at n 4 * STR:SLICE g IMAGE-PALETTE ! ;
public
: OPEN ( str ^ARENA:arena -- ^image ) {: s:str ar:^ :}
   s 0 54 NEED s 0 2 STR:SLICE s" BM" STR:= 0= if E-DATA throw then
   s 14 U32 {: header:n :} header 40 < if E-FORM throw then s 14 header NEED
   s 10 U32 {: at:n :} at 14 header + < at s STR:LEN > or if E-DATA throw then
   s STR:DATA {: p:^ :}
   p 18 + S32 {: w:n :} p 22 + S32 {: h:n :}
   w 0 <= h 0= or p 26 + LE:U16@ 1 <> or if E-DATA throw then
   p 28 + LE:U16@ {: bits:n :} p 30 + LE:U32@ {: compression:n :}
   bits case 1 OF ENDOF 4 OF ENDOF 8 OF ENDOF 16 OF ENDOF 24 OF ENDOF 32 OF ENDOF E-FORM throw endcase
   compression 0<> if
      compression 1 = compression 2 = or if
         h 0< compression 1 = bits 8 <> and or compression 2 = bits 4 <> and or if E-FORM throw then
      else compression 3 <> compression 6 <> and bits 16 <> bits 32 <> and or if E-FORM throw then then
   then
   ar ARENA:ALLOCATOR [type] image ALLOC:NEW {: g:^ :}
   s g IMAGE-DATA ! w g IMAGE-WIDTH ! h abs g IMAGE-HEIGHT ! h 0< g IMAGE-TOP-DOWN !
   bits g IMAGE-BITS ! at g IMAGE-PIXELS ! 8 g IMAGE-DEPTH !
   compression g IMAGE-COMPRESSION !
   w bits * 31 + 32 / 4 * {: stride:n :} stride g IMAGE-STRIDE !
   s 2 U32 {: declared:n :}
   declared 0<> if declared at < declared s STR:LEN > or if E-DATA throw then then
   declared 0= if s STR:LEN else declared then {: limit:n :}
   compression 1 = compression 2 = or if
      s 34 U32 {: size:n :} size 0= if limit at - else size then {: length:n :}
      length limit at - > if E-DATA throw then
      s at length STR:SLICE g IMAGE-RLE !
   else h abs limit at - stride / > if E-DATA throw then then
   bits 8 <= if g header PALETTE else
      compression 0<> if g header compression ar BITFIELDS else
         bits 16 = if g $7C00 $03E0 $001F 0 ar MASKS
         else bits 32 = if g $00FF0000 $0000FF00 $000000FF 0 ar MASKS then then
      then
   then g ;
: INFO ( ^image -- n n n n ) {: g:^ :} g IMAGE-WIDTH @ g IMAGE-HEIGHT @ 3 g IMAGE-DEPTH @ ;
: TRANSPARENT? ( ^image -- bool ) IMAGE-ALPHA @ ;
private
16384 constant WINDOW
: COLOR ( ^bit-field n n -- n ) {: c:^ word:n depth:n :}
   word c BIT-FIELD-MASK @ and c BIT-FIELD-SHIFT @ rshift {: v:n :}
   c BIT-FIELD-MAX @ {: max:n :} v 1 depth lshift 1- * max 2 / + max / ;
: PUT ( n ^u8 n -- ) {: v:n dest:^ unit:n :} unit 1 = if v >U8 dest c! else v dest BE:U16! then ;
: RGB ( ^u8 ^u8 -- ) {: src:^ out:^ :}
   src 2 + c@ >U8 out c! src 1+ c@ >U8 out 1+ c! src c@ >U8 out 2 + c! ;
: INDEX@ ( ^u8 n n -- n ) {: row:^ x:n bits:n :}
   8 bits / {: per:n :}
   row x per / + c@ per 1- x per mod - bits * rshift 1 bits lshift 1- and ;
: PIXEL ( ^image ^u8 n ^u8 ^u8 -- ) {: g:^ row:^ x:n out:^ mask:^ :}
   g IMAGE-BITS @ {: bits:n :}
   bits 8 <= if
      row x bits INDEX@ {: idx:n :} g IMAGE-PALETTE @ {: palette:str :}
      idx palette STR:LEN 4 / >= if E-DATA throw then palette STR:DATA idx 4 * + out RGB exit
   then
   bits 24 = if row x 3 * + out RGB exit then
   row x bits 8 / * + bits 16 = if LE:U16@ else LE:U32@ then {: word:n :}
   g IMAGE-MASKS @ {: channels:^ :}
   g IMAGE-DEPTH @ {: depth:n :} depth 8 / {: unit:n :}
   3 0 ?do channels i VEC:AT word depth COLOR out i unit * + unit PUT loop
   g IMAGE-ALPHA @ if channels 3 VEC:AT word depth COLOR mask unit PUT then ;
: ROW ( ^image ^u8 ^u8 ^u8 [ str str -- ] -- ) {: g:^ row:^ out:^ mask:^ sink :}
   g IMAGE-DEPTH @ 8 / {: unit:n :} unit 3 * {: stride:n :}
   0 begin {: x:n :} x g IMAGE-WIDTH @ < while
      g IMAGE-WIDTH @ x - WINDOW stride / min {: pixels:n :}
      pixels 0 ?do g row x i + out i stride * + mask i unit * + PIXEL loop
      out pixels stride * >str g IMAGE-ALPHA @ if mask pixels unit * >str else s" " then sink execute
      x pixels +
   repeat ;
STRUCTURE rle-reader DERIVE addr
   FIELD image ^image
   FIELD file n
   FIELD indices ^u8
   FIELD held n
   FIELD position n
   FIELD high-water n
;STRUCTURE
: FLUSH ( ^rle-reader -- ) {: r:^ :}
   r RLE-READER-HELD @ {: n:n :}
   n 0<> if
      r RLE-READER-FILE @ >FD r RLE-READER-INDICES @ n >str FD:WRITE-FULL
      r RLE-READER-POSITION @ r RLE-READER-HIGH-WATER ! 0 r RLE-READER-HELD !
   then ;
: INDEX+ ( ^rle-reader n -- ) {: r:^ idx:n :}
   idx r RLE-READER-IMAGE @ IMAGE-PALETTE @ STR:LEN 4 / >= if E-DATA throw then
   idx >U8 r RLE-READER-INDICES @ r RLE-READER-HELD @ + c!
   1 r RLE-READER-HELD +! 1 r RLE-READER-POSITION +!
   r RLE-READER-HELD @ WINDOW = if r FLUSH then ;
: PAD-TO ( ^rle-reader n -- ) {: r:^ target:n :}
   target r RLE-READER-POSITION @ < if E-DATA throw then
   target r RLE-READER-POSITION @ <> if r FLUSH
      r RLE-READER-FILE @ >FD target FD:SEEK target r RLE-READER-POSITION !
   then ;
: END-RLE ( ^rle-reader -- ) {: r:^ :}
   r RLE-READER-IMAGE @ {: g:^ :} g IMAGE-WIDTH @ g IMAGE-HEIGHT @ * {: pixels:n :}
   r FLUSH r RLE-READER-HIGH-WATER @ pixels < if
      r RLE-READER-FILE @ >FD pixels 1- FD:SEEK
      0 >U8 r RLE-READER-INDICES @ c!
      r RLE-READER-FILE @ >FD r RLE-READER-INDICES @ 1 >str FD:WRITE-FULL
   then ;
: RLE-ROOM ( ^image n n n -- ) {: g:^ x:n y:n count:n :}
   y g IMAGE-HEIGHT @ >= x count + g IMAGE-WIDTH @ > or if E-DATA throw then ;
: RLE-ENCODED ( ^rle-reader n n -- ) {: r:^ code:n count:n :}
   r RLE-READER-IMAGE @ IMAGE-BITS @ 8 = if count 0 ?do r code INDEX+ loop
   else count 0 ?do r i 1 and 0= if code 4 rshift else code 15 and then INDEX+ loop then ;
: RLE-ABSOLUTE ( ^rle-reader str n -- ) {: r:^ data:str count:n :}
   r RLE-READER-IMAGE @ IMAGE-BITS @ {: bits:n :}
   count 0 ?do r data STR:DATA i bits INDEX@ INDEX+ loop ;
: RLE-DECODE ( ^rle-reader -- ) {: r:^ :}
   r RLE-READER-IMAGE @ {: g:^ :} g IMAGE-RLE @ {: s:str :}
   0 0 0 begin {: at:n x:n y:n :}
      s at 2 NEED s STR:DATA at + c@ {: count:n :} s STR:DATA at 1+ + c@ {: code:n :}
      count 0<> if
         g x y count RLE-ROOM r code count RLE-ENCODED at 2 + x count + y
      else code case
         0 OF
            y g IMAGE-HEIGHT @ >= if E-DATA throw then
            r y 1+ g IMAGE-WIDTH @ * PAD-TO at 2 + 0 y 1+
         ENDOF
         1 OF r END-RLE exit ENDOF
         2 OF
            s at 2 + 2 NEED x s STR:DATA at 2 + + c@ + {: nx:n :}
            y s STR:DATA at 3 + + c@ + {: ny:n :}
            g nx ny 0 RLE-ROOM r ny g IMAGE-WIDTH @ * nx + PAD-TO at 4 + nx ny
         ENDOF
         drop g x y code RLE-ROOM g IMAGE-BITS @ 8 = if code else code 1+ 2 / then {: bytes:n :}
         bytes 1+ 2 / 2 * {: padded:n :} s at 2 + padded NEED
         r s at 2 + bytes STR:SLICE code RLE-ABSOLUTE
         at padded 2 + + x code + y 0
      endcase then
   again ;
: RLE-REPLAY ( ^rle-reader ^u8 [ str str -- ] -- ) {: r:^ out:^ sink :}
   r RLE-READER-IMAGE @ {: g:^ :} g IMAGE-PALETTE @ STR:DATA {: palette:^ :}
   g IMAGE-HEIGHT @ 0 ?do
      r RLE-READER-FILE @ >FD g IMAGE-HEIGHT @ i 1+ - g IMAGE-WIDTH @ * FD:SEEK
      0 begin {: x:n :} x g IMAGE-WIDTH @ < while
         g IMAGE-WIDTH @ x - WINDOW 3 / min {: n:n :}
         r RLE-READER-FILE @ >FD r RLE-READER-INDICES @ n SPAN:MAKE FD:READ-EXACT MATCH FD:fill
            full OF ENDOF eof OF E-DATA throw ENDOF ;MATCH
         n 0 ?do palette r RLE-READER-INDICES @ i + c@ 4 * + out i 3 * + RGB loop
         out n 3 * >str s" " sink execute x n +
      repeat
   loop ;
: RLE ( ^image ^u8 ^u8 [ str str -- ] ^ARENA:arena -- ) {: g:^ out:^ indices:^ sink ar:^ :}
   ar ARENA:ALLOCATOR [type] rle-reader ALLOC:NEW {: r:^ :}
   g r RLE-READER-IMAGE ! indices r RLE-READER-INDICES !
   s" bmp-rle" FS:TEMP-FILE FD>N r RLE-READER-FILE !
   [: r RLE-DECODE r out sink RLE-REPLAY ;] [: r RLE-READER-FILE @ FS:CLOSE-FD drop ;] finally ;
public
\ Borrowed RGB samples in big-endian order and optional unassociated alpha.
: EACH ( ^image [ str str -- ] ^ARENA:arena -- ) {: g:^ sink ar:^ :}
   ar WINDOW ARENA:ALLOC drop {: out:^ :}
   ar WINDOW ARENA:ALLOC drop {: mask:^ :}
   g IMAGE-COMPRESSION @ dup 1 = swap 2 = or if g out mask sink ar RLE exit then
   g IMAGE-DATA @ STR:DATA g IMAGE-PIXELS @ + {: pixels:^ :}
   g IMAGE-HEIGHT @ 0 ?do
      g IMAGE-TOP-DOWN @ if i else g IMAGE-HEIGHT @ i 1+ - then {: y:n :}
      g pixels y g IMAGE-STRIDE @ * + out mask sink ROW
   loop ;
;package
