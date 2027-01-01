\ MSB-first PDF/TIFF and LSB-first GIF LZW streams. The
\ EarlyChange value selects the code-width transition. One dictionary
\ and one pending phrase serve all chunks; no decoded stream is kept.
require src/lib/error.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/span.f
require src/lib/le.f

package LZW
public
-10410 s" invalid LZW code stream" ERROR:CODE E-DATA
STRUCTURE decoder OPAQUE DERIVE addr
   FIELD prefix ^u8
   FIELD suffix ^u8
   FIELD phrase ^u8
   FIELD pending n
   FIELD next n
   FIELD width n
   FIELD early n
   FIELD clear n
   FIELD initial-width n
   FIELD lsb bool
   FIELD previous n
   FIELD first n
   FIELD bits n
   FIELD bit-count n
   FIELD done bool
;STRUCTURE
private
: RESET ( ^decoder -- )
   {: d:^ :} d DECODER-CLEAR @ 2 + d DECODER-NEXT !
   d DECODER-INITIAL-WIDTH @ d DECODER-WIDTH ! -1 d DECODER-PREVIOUS ! ;
: MAKE ( n n bool ^ARENA:arena -- ^decoder )
   {: early:n minimum:n lsb:bool a:^ :}
   a ARENA:ALLOCATOR [type] decoder ALLOC:NEW {: d:^ :}
   a 16384 ARENA:ALLOC drop {: work:^ :}
   work d DECODER-PREFIX ! work 8192 + d DECODER-SUFFIX ! work 12288 + d DECODER-PHRASE !
   early d DECODER-EARLY ! 1 minimum lshift d DECODER-CLEAR !
   minimum 1+ d DECODER-INITIAL-WIDTH ! lsb d DECODER-LSB ! d RESET d ;
public
: OPEN ( n ^ARENA:arena -- ^decoder )
   {: early:n a:^ :} early 0< early 1 > or if E-DATA throw then
   early 8 false a MAKE ;
\ Minimum GIF code size is 2..8, with codes packed low bits first.
: OPEN-GIF ( n ^ARENA:arena -- ^decoder )
   {: minimum:n a:^ :} minimum 2 < minimum 8 > or if E-DATA throw then
   0 minimum true a MAKE ;
private
: CODE ( ^decoder str n -- n n )
   {: d:^ input:str start:n :}
   start begin d DECODER-BIT-COUNT @ d DECODER-WIDTH @ < while {: at:n :}
      at input STR:LEN = if at -1 exit then
      d DECODER-LSB @ if
         d DECODER-BITS @ input STR:DATA at + c@ d DECODER-BIT-COUNT @ lshift or
      else d DECODER-BITS @ 8 lshift input STR:DATA at + c@ or then d DECODER-BITS !
      8 d DECODER-BIT-COUNT +! at 1+
   repeat {: at:n :}
   d DECODER-BIT-COUNT @ d DECODER-WIDTH @ - {: leftover:n :}
   d DECODER-LSB @ if
      d DECODER-BITS @ 1 d DECODER-WIDTH @ lshift 1- and
      d DECODER-BITS @ d DECODER-WIDTH @ rshift d DECODER-BITS !
   else
      d DECODER-BITS @ leftover rshift
      d DECODER-BITS @ 1 leftover lshift 1- and d DECODER-BITS !
   then {: code:n :}
   leftover d DECODER-BIT-COUNT ! at code ;
: PUSH ( n ^decoder -- )
   {: byte:n d:^ :} d DECODER-PENDING @ {: at:n :}
   at 4096 >= if E-DATA throw then
   byte >U8 d DECODER-PHRASE @ at + c! 1 d DECODER-PENDING +! ;
: EXPAND ( n ^decoder -- n )
   {: code:n d:^ :} code begin dup d DECODER-CLEAR @ 2 + >= while {: entry:n :}
      entry d DECODER-NEXT @ >= if E-DATA throw then
      d DECODER-SUFFIX @ entry + c@ d PUSH
      d DECODER-PREFIX @ entry 2 * + LE:U16@ dup entry >= if E-DATA throw then
   repeat dup d DECODER-CLEAR @ >= if E-DATA throw then dup d PUSH ;
: ADD ( n n ^decoder -- )
   {: prefix:n first:n d:^ :} d DECODER-NEXT @ {: entry:n :}
   entry 4096 = if exit then
   prefix d DECODER-PREFIX @ entry 2 * + LE:U16!
   first >U8 d DECODER-SUFFIX @ entry + c!
   entry 1+ dup d DECODER-NEXT !
   d DECODER-EARLY @ + 1 d DECODER-WIDTH @ lshift =
   d DECODER-WIDTH @ 12 < and if 1 d DECODER-WIDTH +! then ;
: ACCEPT ( n ^decoder -- )
   {: code:n d:^ :}
   code d DECODER-CLEAR @ = if d RESET exit then
   code d DECODER-CLEAR @ 1+ = if
      d DECODER-LSB @ 0= d DECODER-BITS @ 0<> and if E-DATA throw then
      true d DECODER-DONE ! exit then
   d DECODER-NEXT @ 4096 = d DECODER-LSB @ 0= and if E-DATA throw then
   d DECODER-PREVIOUS @ {: prev:n :}
   code d DECODER-NEXT @ = if
      prev 0< code 4096 >= or if E-DATA throw then
      d DECODER-FIRST @ d PUSH prev d EXPAND
   else code d EXPAND then {: first:n :}
   prev 0 >= if prev first d ADD then
   first d DECODER-FIRST ! code d DECODER-PREVIOUS ! ;
: DRAIN ( ^decoder str n -- n )
   {: d:^ out:str made:n :}
   d DECODER-PENDING @ out STR:LEN made - min {: count:n :}
   d DECODER-PENDING @ {: pending:n :}
   count 0 ?do d DECODER-PHRASE @ pending i - 1- + c@ >U8 out STR:DATA made i + + c! loop
   pending count - d DECODER-PENDING ! made count + ;
public
\ Returns consumed input bytes, produced output bytes, and clean EOD.
\ An empty input chunk may drain a partially emitted dictionary phrase;
\ only the caller knows when no additional input is available.
: STEP ( ^decoder str SPAN:span<u8> -- n n bool )
   SPAN:$ {: d:^ input:str out:str :}
   0 0 begin {: at:n made:n :}
      d out made DRAIN {: produced:n :}
      d DECODER-DONE @ if at produced true exit then
      produced out STR:LEN = if at produced false exit then
      d input at CODE {: next:n code:n :}
      code 0< if next produced false exit then
      code d ACCEPT next produced
   again ;
;package
