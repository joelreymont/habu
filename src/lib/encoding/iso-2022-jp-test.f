\ iso-2022-jp-test.f - the ISO-2022-JP decoder of
\ src/lib/encoding/iso-2022-jp.f, in fatal mode and then in replacement mode.
\ Run: bin/hb --load src/lib/encoding/iso-2022-jp-test.f
\ A property decodes drawn characters in each mode against a model; the cases'
\ expected bytes are written from the Standard and the pinned
\ data/encoding/index-jis0208.txt, not computed. ESC ( B selects ASCII,
\ ESC ( J Roman, ESC ( I katakana, ESC $ @ and ESC $ B jis0208.

require src/lib/encoding/data.f
require src/lib/encoding/fault.f
require src/lib/encoding/iso-2022-jp.f
require src/lib/heap.f
require src/lib/property.f
require src/lib/test/assert.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

\ Reopens the package so the cases reach its private decoder.
package ENCODING

\ The output, NULL-PTR while it is not made.
TYPED-VARIABLE IJT-OUT ^VEC:vector<u8>

: IJT= ( str str -- )
   {: in:str want:str :}
   IJT-OUT @ 0 VEC:RESIZE
   in IJT-OUT @ false DECODE-ISO-2022-JP
   IJT-OUT @ VEC:BYTES want T$= ;

\ The decoder throws E-DECODE, leaving the bytes appended before.
: IJT-REJECTS ( str str -- )
   {: in:str want:str :}
   IJT-OUT @ 0 VEC:RESIZE
   [: in IJT-OUT @ false DECODE-ISO-2022-JP ;] E-DECODE TTHROWSQ
   IJT-OUT @ VEC:BYTES want T$= ;

\ ---- the decoder against a model of characters ----------------------------
\ A case is a list of characters, each in a mode: 0 ASCII, 1 Roman,
\ 2 katakana, 3 jis0208. The model writes an escape before a character whose
\ mode is not the stream's, and before another where a draw says so, then the
\ character's bytes, and appends its scalar to the bytes the decoder owes.
\ A character is four draws, so reduction drops one whole.
\ A jis0208 character's scalar is the index's at its pointer, which
\ tools/encoding/verify.f checks against index-jis0208.txt.

500 constant IJT-CASES
TYPED-VARIABLE IJT-RUN PROP:config

32 constant IJT-CHARS-MOST

TYPED-VARIABLE IJT-IN ^VEC:vector<u8>
TYPED-VARIABLE IJT-WANT ^VEC:vector<u8>
TYPED-VARIABLE IJT-NOTE ^VEC:vector<u8>

: IJT-C+ ( n ^VEC:vector<u8> -- ) swap >U8 swap VEC:PUSH c! ;
: IJT-B+ ( n -- ) IJT-IN @ IJT-C+ ;
: IJT-S+ ( n -- ) IJT-WANT @ UTF8:APPEND-SCALAR ;

\ The kth of the 125 bytes below $80 other than SO, SI and ESC.
: IJT-ASCII-BYTE ( n -- n )
   {: k:n :}
   k $0E >= if k 2 + else k then {: b:n :}
   b $1B >= if b 1+ else b then ;

: IJT-ROMAN-SCALAR ( n -- n )
   {: b:n :}
   b $5C = if $A5 exit then
   b $7E = if $203E exit then
   b ;

: IJT-ASCII+ ( -- ) 125 PROP:RND% IJT-ASCII-BYTE dup IJT-B+ IJT-S+ ;

: IJT-ROMAN+ ( -- )
   125 PROP:RND% IJT-ASCII-BYTE dup IJT-B+ IJT-ROMAN-SCALAR IJT-S+ ;

: IJT-KANA+ ( -- )
   63 PROP:RND% {: k:n :}
   k $21 + IJT-B+  k $FF61 + IJT-S+ ;

\ The highest pointer at or below p that the index maps; pointer 0 maps.
: IJT-MAPPED ( n -- n )
   begin dup INDEX-JIS0208 @ 0= while 1- repeat ;

: IJT-JIS+ ( -- )
   94 94 * PROP:RND% IJT-MAPPED {: p:n :}
   p 94 / $21 + IJT-B+  p 94 mod $21 + IJT-B+
   p INDEX-JIS0208 @ IJT-S+ ;

: IJT-VALUE+ ( n -- )
   {: mode:n :}
   mode 0= if IJT-ASCII+ exit then
   mode 1 = if IJT-ROMAN+ exit then
   mode 2 = if IJT-KANA+ exit then
   IJT-JIS+ ;

\ jis0208 takes ESC $ @ where e is 1, else ESC $ B.
: IJT-ESCAPE+ ( n n -- )
   {: mode:n e:n :}
   $1B IJT-B+
   mode 3 = if
      $24 IJT-B+  e 1 = if $40 else $42 then IJT-B+ exit
   then
   $28 IJT-B+
   mode 0= if $42 else mode 1 = if $4A else $49 then then IJT-B+ ;

\ Draws a character after the stream's mode cur, a mode draw of 4 or more
\ keeping cur; answers its mode.
: IJT-CHAR+ ( n -- n )
   {: cur:n :}
   8 PROP:RND% dup 4 >= if drop cur then {: mode:n :}
   3 PROP:RND% {: e:n :}
   mode cur <>  e 0<>  or if mode e IJT-ESCAPE+ then
   mode IJT-VALUE+  mode ;

: IJT-CASE ( -- )
   IJT-IN @ 0 VEC:RESIZE  IJT-WANT @ 0 VEC:RESIZE
   0 0 begin dup IJT-CHARS-MOST <  8 PROP:MORE?  and while
      swap IJT-CHAR+ swap 1+
   repeat drop drop ;

: IJT-HEX-DIGIT ( n -- n ) s" 0123456789ABCDEF" STR:DATA swap + c@ ;

\ Byte b as itself where it prints and is no backslash, else as \xHH.
: IJT-NOTE-BYTE ( n -- )
   {: b:n :}
   IJT-NOTE @ {: v:^ :}
   b $20 >  b $7F <  and  b $5C <>  and if b v IJT-C+ exit then
   $5C v IJT-C+  $78 v IJT-C+
   b 4 rshift IJT-HEX-DIGIT v IJT-C+  b $F and IJT-HEX-DIGIT v IJT-C+ ;

: IJT-NOTE-INPUT ( str -- )
   {: in:str :}
   IJT-NOTE @ 0 VEC:RESIZE
   in STR:LEN 0 ?do in STR:DATA i + c@ IJT-NOTE-BYTE loop
   IJT-NOTE @ VEC:BYTES PROP:NOTE ;

: IJT-DECODES? ( -- bool )
   IJT-CASE
   IJT-IN @ VEC:BYTES {: in:str :}
   in IJT-NOTE-INPUT
   IJT-OUT @ 0 VEC:RESIZE
   in IJT-OUT @ false DECODE-ISO-2022-JP
   IJT-OUT @ VEC:BYTES IJT-WANT @ VEC:BYTES STR:= ;

: IJT-MODEL ( -- )
   s" ISO-2022-JP decodes drawn characters in each mode to their scalars" T-LABEL
   IJT-RUN [: IJT-DECODES? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;

\ An escape with nothing after it.
: IJT-BARE-ESCAPE ( -- )
   s\" \x1B$B" s" " IJT= ;

: IJT-DOUBLE-ESCAPES ( -- )
   s\" \x1B(B\x1B(J" s" " IJT-REJECTS
   s\" a\x1B(J\x1B(Ba" s" a" IJT-REJECTS
   s\" \x1B$B\x46\x7C\x1B(I\x1B$@" s\" \xE6\x97\xA5" IJT-REJECTS ;

\ A bad byte in each state.
: IJT-BAD-BYTES ( -- )
   s\" a\x0E" s" a" IJT-REJECTS                            \ ASCII
   s\" a\x80" s" a" IJT-REJECTS
   s\" \x1B(Ja\x0F" s" a" IJT-REJECTS                      \ Roman
   s\" \x1B(Ja\x80" s" a" IJT-REJECTS
   s\" \x1B(I\x31\x60" s\" \xEF\xBD\xB1" IJT-REJECTS        \ katakana
   s\" \x1B(I\x20" s" " IJT-REJECTS
   s\" \x1B$B\x46\x7C\x20" s\" \xE6\x97\xA5" IJT-REJECTS    \ Lead byte
   s\" \x1B$B\x46\x7C\x80" s\" \xE6\x97\xA5" IJT-REJECTS
   s\" \x1B$B\x7F" s" " IJT-REJECTS
   s\" \x1B$B\x46\x7C\x46\x80" s\" \xE6\x97\xA5" IJT-REJECTS \ Trail byte
   s\" \x1B$B\x46\x1B(Ba" s" " IJT-REJECTS
   s\" \x1B$B\x46\x7F" s" " IJT-REJECTS
   s\" \x1B$B\x46\x20" s" " IJT-REJECTS
   s\" \x1B$B\x29\x21" s" " IJT-REJECTS                    \ jis0208 752 is empty
   s\" a\x1BA" s" a" IJT-REJECTS                           \ Escape start
   s\" a\x1B(A" s" a" IJT-REJECTS                          \ Escape
   s\" a\x1B$(" s" a" IJT-REJECTS ;

\ The input ending in each state that cuts a sequence off.
: IJT-CUT-OFF ( -- )
   s\" \x1B$B\x46\x7C\x46" s\" \xE6\x97\xA5" IJT-REJECTS   \ Trail byte
   s\" a\x1B" s" a" IJT-REJECTS                            \ Escape start
   s\" a\x1B(" s" a" IJT-REJECTS                           \ Escape
   s\" a\x1B$" s" a" IJT-REJECTS ;

\ The input in replacement mode, `?` standing for U+FFFD.
: IJT-REPLACES ( str str -- )
   {: in:str want:str :}
   IJT-WANT @ 0 VEC:RESIZE  IJT-OUT @ 0 VEC:RESIZE
   want STR:LEN 0 ?do
      want STR:DATA i + c@ {: b:n :}
      b [char] ? = if $FFFD IJT-S+ else b IJT-WANT @ IJT-C+ then
   loop
   in IJT-OUT @ true DECODE-ISO-2022-JP
   IJT-OUT @ VEC:BYTES IJT-WANT @ VEC:BYTES T$= ;

\ Each state after an error in it. 46 7C is U+65E5.
: IJT-GOES-ON ( -- )
   s\" a\x0Eb\x80c" s" a?b?c" IJT-REPLACES                  \ ASCII
   s\" \x1B(Ja\x0F\x5C" s\" a?\xC2\xA5" IJT-REPLACES       \ Roman
   s\" \x1B(I\x60\x31" s\" ?\xEF\xBD\xB1" IJT-REPLACES     \ katakana
   s\" \x1B$B\x20\x46\x7C" s\" ?\xE6\x97\xA5" IJT-REPLACES \ Lead byte
   s\" \x1B$B\x46\x20\x46\x7C" s\" ?\xE6\x97\xA5" IJT-REPLACES \ Trail byte
   s\" \x1B$B\x29\x21\x46\x7C" s\" ?\xE6\x97\xA5" IJT-REPLACES
   s\" \x1B$B\x46\x1B(Ba" s" ?a" IJT-REPLACES
   s\" \x1B$B\x46" s" ?" IJT-REPLACES ;

\ An escape that selects nothing is read again after its ESC, in the state the
\ last one selected; a second escape in a row is an error and selects.
: IJT-ESCAPES-GO-ON ( -- )
   s\" a\x1BAb" s" a?Ab" IJT-REPLACES                       \ Escape start
   s\" a\x1B\x1B(J\x5C" s\" a?\xC2\xA5" IJT-REPLACES
   s\" a\x1B" s" a?" IJT-REPLACES
   s\" a\x1B(Ab" s" a?(Ab" IJT-REPLACES                     \ Escape
   s\" a\x1B(\x1B(J\x5C" s\" a?(\xC2\xA5" IJT-REPLACES
   s\" a\x1B$" s" a?$" IJT-REPLACES
   s\" \x1B(J\x1BA\x5C" s\" ?A\xC2\xA5" IJT-REPLACES
   s\" \x1B$B\x1B\x46\x7C" s\" ?\xE6\x97\xA5" IJT-REPLACES
   s\" \x1B(B\x1B(J\x5C" s\" ?\xC2\xA5" IJT-REPLACES
   s\" \x1B(B\x1B(J\x1B(Ba" s" ??a" IJT-REPLACES
   s\" \x1B(J\x80\x1B(Ba" s" ?a" IJT-REPLACES ;

: IJT-MAIN ( -- )
   T-RESET
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IJT-OUT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IJT-IN !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IJT-WANT !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW IJT-NOTE !
   IJT-CASES IJT-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED IJT-RUN PROP-CONFIG:SEED !
   IJT-MODEL
   IJT-BARE-ESCAPE
   IJT-DOUBLE-ESCAPES
   IJT-BAD-BYTES
   IJT-CUT-OFF
   IJT-GOES-ON
   IJT-ESCAPES-GO-ON
   IJT-NOTE @ VEC:DELETE  IJT-WANT @ VEC:DELETE  IJT-IN @ VEC:DELETE
   IJT-OUT @ VEC:DELETE  NULL-PTR IJT-OUT !
   T-REPORT
   s" iso-2022-jp-test: ok" type cr ;

IJT-MAIN

;package
