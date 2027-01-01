\ Ordinary Windows DIB in a BMP file: uncompressed palette, RGB and
\ bitfields. The source is borrowed; one fixed output window is reused.
\ The reserved fourth byte of BI_RGB32 is not alpha. Wider bitfields retain
\ a sixteen-bit sample instead of discarding their precision.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/le.f
require src/lib/be.f
require src/lib/vector.f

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
      compression 3 <> compression 6 <> and bits 16 <> bits 32 <> and or if E-FORM throw then
   then
   ar ARENA:ALLOCATOR [type] image ALLOC:NEW {: g:^ :}
   s g IMAGE-DATA ! w g IMAGE-WIDTH ! h abs g IMAGE-HEIGHT ! h 0< g IMAGE-TOP-DOWN !
   bits g IMAGE-BITS ! at g IMAGE-PIXELS ! 8 g IMAGE-DEPTH !
   w bits * 31 + 32 / 4 * {: stride:n :} stride g IMAGE-STRIDE !
   h abs s STR:LEN at - stride / > if E-DATA throw then
   s 2 U32 {: declared:n :}
   declared 0<> if declared at h abs stride * + < declared s STR:LEN > or if E-DATA throw then then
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
public
\ Borrowed RGB samples in big-endian order and optional unassociated alpha.
: EACH ( ^image [ str str -- ] ^ARENA:arena -- ) {: g:^ sink ar:^ :}
   ar WINDOW ARENA:ALLOC drop {: out:^ :}
   ar WINDOW ARENA:ALLOC drop {: mask:^ :}
   g IMAGE-DATA @ STR:DATA g IMAGE-PIXELS @ + {: pixels:^ :}
   g IMAGE-HEIGHT @ 0 ?do
      g IMAGE-TOP-DOWN @ if i else g IMAGE-HEIGHT @ i 1+ - then {: y:n :}
      g pixels y g IMAGE-STRIDE @ * + out mask sink ROW
   loop ;
;package
