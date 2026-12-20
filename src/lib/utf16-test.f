\ utf16-test.f - UTF-16 code units of UTF-8 spans, the byte back from a unit,
\ their order, the same three for WTF-8, strict UTF-16LE conversion, strict
\ UTF-16BE decoding, WTF-8 to and from UTF-16LE in a span, UTF-16LE appended
\ to a vector as WTF-8, and WTF-8 appended as .NET's UTF-8, through
\ src/lib/utf16.f.
\ Run: bin/hb --load src/lib/utf16-test.f
\ The cases pin edges and rejections, their counts and bytes written from the
\ definitions. The property draws mixed texts and checks them against a model
\ built beside them. The WTF-8 cases catch a surrogate measured as its three
\ bytes, a high one before a low one's bytes measured as raw bytes, and a lone
\ surrogate ordered as U+FFFD bytes or by its scalar instead of by its unit; the
\ second property checks WTF8-UNITS and WTF8-COMPARE of drawn UTF-16's WTF-8
\ against its units.

require src/lib/error.f
require src/lib/fmt.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/property.f
require src/lib/span.f
require src/lib/string.f
require src/lib/test/assert.f
require src/lib/utf16.f
require src/lib/vector.f
require src/lib/adt/nullable.f

package UTF16-TEST

\ Each cell holds a vector, none while it is not made.
TYPED-VARIABLE LE-BUF nullable<VEC:vector<u8>>
TYPED-VARIABLE LE-OUT nullable<VEC:vector<u8>>

: RELEASE ( ^nullable<VEC:vector<u8>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

\ The cell's vector, made empty when the cell holds none.
: MADE ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ None goes in before NEW: a rejected NEW leaves no vector to delete twice.
: FRESH ( ^nullable<VEC:vector<u8>> -- )
   {: c:^ :}
   c RELEASE  c MADE drop ;

: GOT$ ( ^VEC:vector<u8> -- str )  VEC:BYTES ;

: UNITS= ( str n -- )
   {: s:str want:n :}
   s UTF16:UNITS want T= ;

: OFFSET= ( str n n -- )
   {: s:str unit:n want:n :}
   s unit UTF16:OFFSET want T= ;

\ The last one-unit scalar and the first and last pairs.
: UNIT-EDGES ( -- )
   s\" \xEF\xBF\xBF" 1 UNITS=
   s\" \xEF\xBF\xBFx" 1 3 OFFSET=
   s\" \xF0\x90\x80\x80" 2 UNITS=
   s\" \xF4\x8F\xBF\xBF" 2 UNITS= ;

\ Invalid UTF-8 counts as UTF8:NEXT reads it: one unit for every byte it answers
\ as `raw-byte`, the width of the U+FFFD that stands for that byte. A truncated
\ sequence is one unit per byte, where Unicode's maximal-subpart practice would
\ count one for its whole prefix.
: INVALID ( -- )
   s\" \xC0\x80" 2 UNITS=                \ U+0000 in two bytes, overlong
   s\" \xED\xA0\x80" 3 UNITS=            \ U+D800, an encoded surrogate
   s\" \xF4\x90\x80\x80" 4 UNITS=        \ past U+10FFFF
   s\" \xE2\x82A" 3 UNITS=               \ a three-byte prefix cut by an A
   s\" \xF0\x9F\x98" 3 UNITS= ;          \ a four-byte prefix cut by the span's end

: OFFSET-INVALID ( -- )
   s\" \xC0\x80x" 1 1 OFFSET=              \ within an overlong U+0000
   s\" \xC0\x80x" 2 2 OFFSET=
   s\" \xE2\x82A" 2 2 OFFSET=              \ a three-byte prefix cut by an A
   s\" \xE2\x82A" 3 3 OFFSET=
   s\" \xF0\x9F\x98" 2 2 OFFSET=           \ a four-byte prefix cut by the end
   s\" \xF0\x9F\x98" 3 3 OFFSET= ;

: NEGATIVE-LENGTH ( -- )
   s" a" STR:DATA -1 >str UTF16:UNITS drop ;

: OFFSET-NEGATIVE-LENGTH ( -- )
   s" a" STR:DATA -1 >str 0 UTF16:OFFSET drop ;

: OFFSET-NEGATIVE-INDEX ( -- )
   s" a" -1 UTF16:OFFSET drop ;

: OFFSET-EMPTY-NEGATIVE ( -- )
   s" " -1 UTF16:OFFSET drop ;

: COMPARE-NEGATIVE-LENGTH ( -- )
   s" a" STR:DATA -1 >str s" a" UTF16:COMPARE drop ;

: REJECTIONS ( -- )
   [: NEGATIVE-LENGTH ;] E-STR-BOUNDS TTHROWSQ
   [: OFFSET-NEGATIVE-LENGTH ;] E-STR-BOUNDS TTHROWSQ
   [: OFFSET-NEGATIVE-INDEX ;] E-STR-BOUNDS TTHROWSQ
   [: OFFSET-EMPTY-NEGATIVE ;] E-STR-BOUNDS TTHROWSQ
   [: COMPARE-NEGATIVE-LENGTH ;] E-STR-BOUNDS TTHROWSQ ;

: LE>UTF8= ( str str -- )
   {: le:str want:str :}
   LE-BUF MADE 0 VEC:RESIZE
   le LE-BUF MADE UTF16:APPEND-LE>UTF8
   LE-BUF MADE GOT$ want T$= ;

: UTF8>LE= ( str str -- )
   {: text:str want:str :}
   LE-BUF MADE 0 VEC:RESIZE
   text LE-BUF MADE UTF16:APPEND-UTF8>LE
   LE-BUF MADE GOT$ want T$= ;

: BOTH= ( str str -- )
   {: le:str text:str :}
   le text LE>UTF8=
   text le UTF8>LE= ;


: VECTORS ( -- )
   s\" a\x00\x00\x00b\x00" s\" a\x00b" BOTH=          \ an embedded NUL
   s\" \xFF\xD7" s\" \xED\x9F\xBF" BOTH=              \ U+D7FF, just below the surrogates
   s\" \x00\xE0" s\" \xEE\x80\x80" BOTH=              \ U+E000, just above them
   s\" \xFF\xFF" s\" \xEF\xBF\xBF" BOTH=              \ U+FFFF, the last one-unit scalar
   s\" \x00\xD8\x00\xDC" s\" \xF0\x90\x80\x80" BOTH=  \ U+10000, the first pair
   s\" \xFF\xDB\xFF\xDF" s\" \xF4\x8F\xBF\xBF" BOTH= ; \ U+10FFFF, the last pair


: APPENDS ( -- )
   LE-BUF MADE 0 VEC:RESIZE
   s\" a\x00b\x00" LE-BUF MADE UTF16:APPEND-LE>UTF8
   s\" \xE9\x00" LE-BUF MADE UTF16:APPEND-LE>UTF8
   LE-BUF MADE GOT$ s\" ab\xC3\xA9" T$=
   LE-BUF MADE 0 VEC:RESIZE
   s" a" LE-BUF MADE UTF16:APPEND-UTF8>LE
   s\" \xC3\xA9" LE-BUF MADE UTF16:APPEND-UTF8>LE
   LE-BUF MADE GOT$ s\" a\x00\xE9\x00" T$= ;


: LE-REJECTIONS ( -- )
   [: s\" \x44" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ
   [: s\" \x44\x00\x65" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ
   [: s\" \x3D\xD8a\x00" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ      \ high, then a
   [: s\" \x3D\xD8\x3D\xD8\x00\xDE" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ \ high, then a pair
   [: s\" a\x00\x3D\xD8" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ      \ high at the end
   [: s\" \x00\xDEa\x00" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ      \ low first
   [: s\" a\x00\x00\xDE" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ      \ low after a
   [: s\" \x00\xD8" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ          \ D800 alone
   [: s\" \xFF\xDB" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ          \ DBFF alone
   [: s\" \x00\xDC" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ          \ DC00 alone
   [: s\" \xFF\xDF" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ          \ DFFF alone
   [: s\" \x00\xD8\x00\xE0" LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ  \ high, then E000
   [: s\" \x00\xD8\x00\xDC" STR:DATA 2 >str LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ \ the span ends before its low
   [: s" a" STR:DATA -2 >str LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] E-STR-BOUNDS TTHROWSQ ;


: BE>UTF8= ( str str -- )
   {: be:str want:str :}
   LE-BUF MADE 0 VEC:RESIZE
   be LE-BUF MADE UTF16:APPEND-BE>UTF8
   LE-BUF MADE GOT$ want T$= ;

: BE-VECTORS ( -- )
   s\" \xD7\xFF\xE0\x00" s\" \xED\x9F\xBF\xEE\x80\x80" BE>UTF8= \ U+D7FF and U+E000, beside the surrogates
   s\" \xD8\x00\xDC\x00" s\" \xF0\x90\x80\x80" BE>UTF8=  \ U+10000, the first pair
   s\" \xDB\xFF\xDF\xFF" s\" \xF4\x8F\xBF\xBF" BE>UTF8= ; \ U+10FFFF, the last pair

\ A rejected big-endian input leaves in the vector what its little-endian twin
\ leaves, the third string.
: BE-REJECTS ( str str str -- )
   {: be:str le:str want:str :}
   LE-BUF MADE 0 VEC:RESIZE
   [: le LE-BUF MADE UTF16:APPEND-LE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ
   LE-OUT MADE 0 VEC:RESIZE
   [: be LE-OUT MADE UTF16:APPEND-BE>UTF8 ;] UTF16:E-UTF16 TTHROWSQ
   LE-BUF MADE GOT$ want T$=
   LE-OUT MADE GOT$ want T$= ;

: BE-REJECTIONS ( -- )
   s\" \x00" s\" \x00" s" " BE-REJECTS                                    \ one byte
   s\" \x00\x44\x00" s\" \x44\x00\x65" s" " BE-REJECTS                    \ odd after a unit
   s\" \xD8\x3D\x00a" s\" \x3D\xD8a\x00" s" " BE-REJECTS                  \ high, then a
   s\" \xD8\x3D\xD8\x3D\xDE\x00" s\" \x3D\xD8\x3D\xD8\x00\xDE" s" " BE-REJECTS \ high, then a pair
   s\" \x00a\xD8\x3D" s\" a\x00\x3D\xD8" s" a" BE-REJECTS                 \ high at the end
   s\" \xDE\x00\x00a" s\" \x00\xDEa\x00" s" " BE-REJECTS                  \ low first
   s\" \x00a\xDE\x00" s\" a\x00\x00\xDE" s" a" BE-REJECTS ;               \ low after a

: UTF8-REJECTIONS ( -- )
   [: s\" \x80" LE-BUF MADE UTF16:APPEND-UTF8>LE ;] UTF16:E-UTF8 TTHROWSQ               \ a lone continuation
   [: s\" \xC0\x80" LE-BUF MADE UTF16:APPEND-UTF8>LE ;] UTF16:E-UTF8 TTHROWSQ           \ U+0000, overlong
   [: s\" \xED\xA0\x80" LE-BUF MADE UTF16:APPEND-UTF8>LE ;] UTF16:E-UTF8 TTHROWSQ       \ U+D800, a surrogate
   [: s\" \xF4\x90\x80\x80" LE-BUF MADE UTF16:APPEND-UTF8>LE ;] UTF16:E-UTF8 TTHROWSQ   \ past U+10FFFF
   [: s\" \xF0\x9F\x98" LE-BUF MADE UTF16:APPEND-UTF8>LE ;] UTF16:E-UTF8 TTHROWSQ       \ truncated at the end
   [: s\" a\xF0\x9F\x98b" LE-BUF MADE UTF16:APPEND-UTF8>LE ;] UTF16:E-UTF8 TTHROWSQ     \ truncated by b
   [: s" a" STR:DATA -1 >str LE-BUF MADE UTF16:APPEND-UTF8>LE ;] E-STR-BOUNDS TTHROWSQ ;

: CONVERSIONS ( -- )
   LE-BUF FRESH  LE-OUT FRESH
   VECTORS
   APPENDS
   LE-REJECTIONS
   BE-VECTORS
   BE-REJECTIONS
   UTF8-REJECTIONS
   LE-BUF RELEASE  LE-OUT RELEASE ;

\ ---- WTF-8 and UTF-16LE in a span ----------------------------------------

16 SPAN-BUFFER: WTF-OUT
16 SPAN-BUFFER: WTF-BACK

\ Each conversion writes want into a span of its length, and answers -1 into a
\ span one byte shorter.
: WTF8>LE= ( str str -- )
   {: text:str want:str :}
   text WTF-OUT want STR:LEN SPAN:TAKE UTF16:WTF8>LE want STR:LEN T=
   WTF-OUT want STR:LEN SPAN:TAKE SPAN:$ want T$=
   text WTF-OUT want STR:LEN 1- SPAN:TAKE UTF16:WTF8>LE -1 T= ;

: LE>WTF8= ( str str -- )
   {: le:str want:str :}
   le WTF-OUT want STR:LEN SPAN:TAKE UTF16:LE>WTF8 want STR:LEN T=
   WTF-OUT want STR:LEN SPAN:TAKE SPAN:$ want T$=
   le WTF-OUT want STR:LEN 1- SPAN:TAKE UTF16:LE>WTF8 -1 T= ;

: WTF-BOTH= ( str str -- )
   {: le:str text:str :}
   text le WTF8>LE=
   le text LE>WTF8= ;

: WTF-VECTORS ( -- )
   s\" a\x00b\x00" s" ab" WTF-BOTH=                         \ ASCII
   s\" a\x00\x00\x00b\x00" s\" a\x00b" WTF-BOTH=            \ an embedded NUL
   s\" \x3D\xD8\x00\xDE" s\" \xF0\x9F\x98\x80" WTF-BOTH=    \ U+1F600, a pair
   s\" \x00\xD8" s\" \xED\xA0\x80" WTF-BOTH=                \ a lone high surrogate
   s\" \xFF\xDF" s\" \xED\xBF\xBF" WTF-BOTH= ;              \ a lone low surrogate

\ Lone surrogates around a pair come back from their WTF-8.
: WTF-ROUND-TRIP ( -- )
   s\" a\x00\x00\xD8\x3D\xD8\x00\xDE\x00\xDC" {: le:str :}
   le WTF-OUT UTF16:LE>WTF8 {: n:n :}
   n 11 T=
   WTF-OUT n SPAN:TAKE SPAN:$ WTF-BACK UTF16:WTF8>LE le STR:LEN T=
   WTF-BACK le STR:LEN SPAN:TAKE SPAN:$ le T$= ;

: WTF-REJECTIONS ( -- )
   [: s\" \xED\xA0\x80\xED\xB0\x80" WTF-OUT UTF16:WTF8>LE drop ;] UTF16:E-UTF8 TTHROWSQ \ a pair split in two
   [: s\" \x80" WTF-OUT UTF16:WTF8>LE drop ;] UTF16:E-UTF8 TTHROWSQ                     \ a lone continuation
   [: s\" \xED\xA0\x41" WTF-OUT UTF16:WTF8>LE drop ;] UTF16:E-UTF8 TTHROWSQ                 \ a surrogate cut by A
   [: s\" \xED\x41\x80" WTF-OUT UTF16:WTF8>LE drop ;] UTF16:E-UTF8 TTHROWSQ                 \ ED cut by A
   [: s\" \xF0\xA0\x80" WTF-OUT UTF16:WTF8>LE drop ;] UTF16:E-UTF8 TTHROWSQ                 \ a four-byte prefix cut by the end
   [: s\" \xED\xA0\x80" STR:DATA 2 >str WTF-OUT UTF16:WTF8>LE drop ;] UTF16:E-UTF8 TTHROWSQ \ a surrogate cut by the span's end
   [: s" a" STR:DATA -1 >str WTF-OUT UTF16:WTF8>LE drop ;] E-STR-BOUNDS TTHROWSQ
   [: s" ab" STR:DATA -2 >str WTF-OUT UTF16:LE>WTF8 drop ;] E-STR-BOUNDS TTHROWSQ
   [: s\" a\x00b" WTF-OUT UTF16:LE>WTF8 drop ;] UTF16:E-UTF16 TTHROWSQ ;                \ an odd length

\ The vector holds the first string's bytes, then the second's WTF-8.
: APPEND-WTF8= ( str str str -- )
   {: before:str le:str want:str :}
   LE-BUF MADE 0 VEC:RESIZE
   before LE-BUF MADE VEC:APPEND
   le LE-BUF MADE UTF16:APPEND-LE>WTF8
   LE-BUF MADE GOT$ want T$= ;

\ The rejected append leaves the vector's bytes and room as they were; the
\ vector is fresh, so its room is just its two bytes and any growth shows.
: APPEND-WTF8-REJECTS ( str n -- )
   {: le:str code:n :}
   LE-BUF FRESH
   s" xy" LE-BUF MADE VEC:APPEND
   LE-BUF MADE VEC:CAP {: cap:n :}
   [: le LE-BUF MADE UTF16:APPEND-LE>WTF8 ;] code TTHROWSQ
   LE-BUF MADE GOT$ s" xy" T$=
   LE-BUF MADE VEC:CAP cap T= ;

: WTF-APPENDS ( -- )
   LE-BUF FRESH
   s" " s" " s" " APPEND-WTF8=                                         \ empty
   s" " s\" a\x00b\x00" s" ab" APPEND-WTF8=                           \ ASCII
   s" " s\" \x3D\xD8\x00\xDE" s\" \xF0\x9F\x98\x80" APPEND-WTF8=       \ U+1F600, a pair
   s" " s\" \x00\xD8" s\" \xED\xA0\x80" APPEND-WTF8=                  \ a lone high surrogate
   s" xy" s\" a\x00\x00\xD8" s\" xya\xED\xA0\x80" APPEND-WTF8=         \ after bytes, which stay
   s\" a\x00b" UTF16:E-UTF16 APPEND-WTF8-REJECTS                         \ an odd length
   s" ab" STR:DATA -2 >str E-STR-BOUNDS APPEND-WTF8-REJECTS              \ a negative length
   LE-BUF RELEASE ;

: WTF ( -- )
   WTF-VECTORS
   WTF-ROUND-TRIP
   WTF-REJECTIONS
   WTF-APPENDS ;

\ ---- A drawn text against a model built beside it --------------------------
\ A text is a list of elements, each a scalar of a drawn UTF-8 width or a stray
\ byte. The model holds its scalars' UTF-16LE and BE units and, per element
\ boundary, the bytes and units before it.

500 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
32 constant ELEMENTS-MOST

TYPED-VARIABLE DRAWN nullable<VEC:vector<u8>>
TYPED-VARIABLE WANT-LE nullable<VEC:vector<u8>>
TYPED-VARIABLE WANT-BE nullable<VEC:vector<u8>>
TYPED-VARIABLE BYTE-ENDS ^VEC:vector<n>
TYPED-VARIABLE UNIT-ENDS ^VEC:vector<n>
variable HAS-STRAY
variable PAST

: BYTE+ ( n ^VEC:vector<u8> -- ) {: b:n v:^ :}
   b >U8 v VEC:PUSH c! ;

: CONT ( n n -- n ) {: c:n shift:n :}
   c shift rshift $3F and $80 or ;

: UTF8+ ( n -- ) {: c:n :}
   DRAWN MADE {: out:^ :}
   c $80 < if c out BYTE+ exit then
   c $800 < if c 6 rshift $C0 or out BYTE+  c 0 CONT out BYTE+ exit then
   c $10000 < if
      c 12 rshift $E0 or out BYTE+
   else
      c 18 rshift $F0 or out BYTE+  c 12 CONT out BYTE+
   then
   c 6 CONT out BYTE+  c 0 CONT out BYTE+ ;

: UNIT+ ( n -- ) {: u:n :}
   u $FF and WANT-LE MADE BYTE+  u 8 rshift WANT-LE MADE BYTE+
   u 8 rshift WANT-BE MADE BYTE+  u $FF and WANT-BE MADE BYTE+ ;

\ Appends the scalar's units to the model and answers how many.
: UNITS+ ( n -- n ) {: c:n :}
   c $10000 < if c UNIT+ 1 exit then
   c $10000 - {: v:n :}
   v 10 rshift $D800 + UNIT+  v $3FF and $DC00 + UNIT+  2 ;

\ Three-byte scalars skip the surrogates.
: WIDTH-SCALAR ( n -- n ) {: width:n :}
   width 1 = if $80 PROP:RND% exit then
   width 2 = if $780 PROP:RND% $80 + exit then
   width 3 = if $F000 PROP:RND% $800 + dup $D800 >= if $800 + then exit then
   $100000 PROP:RND% $10000 + ;

\ A continuation byte, C0, C1 or F5 to FF: no byte drawn after it completes a
\ canonical sequence, so UTF8:NEXT answers it as `raw-byte`, one unit.
: STRAY ( -- n )
   77 PROP:RND% {: i:n :}
   i 64 < if i $80 + exit then
   i 66 < if i 64 - $C0 + exit then
   i 66 - $F5 + ;

: SCALAR+ ( n -- n )
   WIDTH-SCALAR {: c:n :}
   c UTF8+  c UNITS+ ;

: STRAY+ ( -- n )
   STRAY DRAWN MADE BYTE+  true HAS-STRAY !  1 ;

\ Answers the element's units; one draw in 32 is a stray byte.
: ELEMENT+ ( -- n )
   32 PROP:RND% {: r:n :}
   r 31 = if STRAY+ exit then
   r 8 / 1+ SCALAR+ ;

: END+ ( n -- ) {: units:n :}
   DRAWN MADE VEC:COUNT BYTE-ENDS @ VEC:PUSH !
   units UNIT-ENDS @ VEC:PUSH ! ;

: DRAW ( -- )
   DRAWN MADE 0 VEC:RESIZE  WANT-LE MADE 0 VEC:RESIZE  WANT-BE MADE 0 VEC:RESIZE
   BYTE-ENDS @ 0 VEC:RESIZE  UNIT-ENDS @ 0 VEC:RESIZE
   false HAS-STRAY !
   0 END+
   0 begin UNIT-ENDS @ VEC:COUNT ELEMENTS-MOST <=  8 PROP:MORE?  and while
      ELEMENT+ +  dup END+
   repeat drop
   16 PROP:RND% 1+ PAST ! ;

: NOTE-DRAWN ( -- )
   DRAWN MADE VEC:BYTES {: t:str :}
   s" text" PROP:NOTE
   t STR:LEN 0 ?do
      s"  " PROP:NOTE  t STR:DATA i + c@ 2 FMT:HEX-WIDTH$ PROP:NOTE
   loop
   s" ; " PROP:NOTE  s" past the end by " PAST @ PROP:NOTE-N ;

: ENDS@ ( ^VEC:vector<n> n -- n ) VEC:AT @ ;

\ The index inside a pair that starts at boundary i rounds to the next one.
: INSIDE? ( str n -- bool ) {: s:str i:n :}
   i 1+ UNIT-ENDS @ VEC:COUNT >= if true exit then
   UNIT-ENDS @ i 1+ ENDS@  UNIT-ENDS @ i ENDS@ -  2 <> if true exit then
   s  UNIT-ENDS @ i ENDS@ 1+  UTF16:OFFSET  BYTE-ENDS @ i 1+ ENDS@ = ;

\ The text before boundary i measures its units, and OFFSET of them is its bytes.
: BOUNDARY? ( str n -- bool ) {: s:str i:n :}
   BYTE-ENDS @ i ENDS@ {: b:n :}
   UNIT-ENDS @ i ENDS@ {: u:n :}
   s STR:DATA b >str UTF16:UNITS u =
   s u UTF16:OFFSET b =  and
   s i INSIDE?  and ;

: MEASURES? ( str -- bool ) {: s:str :}
   true  UNIT-ENDS @ VEC:COUNT 0 ?do s i BOUNDARY? and loop
   UNIT-ENDS @  UNIT-ENDS @ VEC:COUNT 1-  ENDS@ PAST @ + {: past:n :}
   s past UTF16:OFFSET  s STR:LEN =  and ;

: DECODED? ( ^VEC:vector<u8> -- bool )
   VEC:BYTES DRAWN MADE VEC:BYTES STR:= ;

\ A text with a stray byte is E-UTF8; any other converts to the model's units,
\ which decode back to it in either byte order.
: CONVERTS? ( -- bool )
   LE-BUF MADE 0 VEC:RESIZE  LE-OUT MADE 0 VEC:RESIZE
   HAS-STRAY @ if
      [: DRAWN MADE VEC:BYTES LE-BUF MADE UTF16:APPEND-UTF8>LE ;] catch UTF16:E-UTF8 = exit
   then
   DRAWN MADE VEC:BYTES LE-BUF MADE UTF16:APPEND-UTF8>LE
   LE-BUF MADE VEC:BYTES WANT-LE MADE VEC:BYTES STR:=
   WANT-LE MADE VEC:BYTES LE-OUT MADE UTF16:APPEND-LE>UTF8  LE-OUT MADE DECODED?  and
   LE-OUT MADE 0 VEC:RESIZE
   WANT-BE MADE VEC:BYTES LE-OUT MADE UTF16:APPEND-BE>UTF8  LE-OUT MADE DECODED?  and ;

: TEXT-OK? ( -- bool )
   DRAW  NOTE-DRAWN
   DRAWN MADE VEC:BYTES MEASURES?  CONVERTS?  and ;

: PROPERTY ( -- )
   DRAWN FRESH  WANT-LE FRESH  WANT-BE FRESH  LE-BUF FRESH  LE-OUT FRESH
   HEAP:ALLOCATOR 0 [type] n VEC:NEW BYTE-ENDS !
   HEAP:ALLOCATOR 0 [type] n VEC:NEW UNIT-ENDS !
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" UNITS, OFFSET and the conversions agree with a drawn text's model" T-LABEL
   PROPERTY-RUN [: TEXT-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   UNIT-ENDS @ VEC:DELETE  BYTE-ENDS @ VEC:DELETE
   LE-OUT RELEASE  LE-BUF RELEASE  WANT-BE RELEASE  WANT-LE RELEASE  DRAWN RELEASE ;

: COMPARE= ( str str n -- )
   {: a:str b:str want:n :}
   a b UTF16:COMPARE want T= ;

\ U+10000 sorts below U+E000 in units, above it in bytes; U+103FF's low
\ surrogate is above U+10400's, its high one below.
: COMPARES ( -- )
   s\" \xF0\x90\x80\x80" s\" \xEE\x80\x80" -1 COMPARE=
   s\" \xEE\x80\x80" s\" \xF0\x90\x80\x80" 1 COMPARE=
   s\" a\xC3\xA9" s\" a\xC3\xA9" 0 COMPARE=
   s" ab" s" abc" -1 COMPARE=
   s" abc" s" ab" 1 COMPARE=
   s\" \xF0\x90\x8F\xBF" s\" \xF0\x90\x90\x80" -1 COMPARE=
   s\" \xFFa" s\" \xEF\xBF\xBDa" 0 COMPARE= ;   \ a raw byte orders as U+FFFD

\ ---- WTF-8 measured as the UTF-16 it encodes --------------------------------

: WTF8-UNITS= ( str n -- )
   {: s:str want:n :}
   s UTF16:WTF8-UNITS want T= ;

: WTF8-COMPARE= ( str str n -- )
   {: a:str b:str want:n :}
   a b UTF16:WTF8-COMPARE want T= ;

: WTF8-MEASURES ( -- )
   s\" \xED\xA0\x80\xED\xB0\x80" 2 WTF8-UNITS=                   \ U+D800 and U+DC00 joined
   s\" \xED\xA0\x80\xFF\xED\xA0" 4 WTF8-UNITS=                   \ U+D800, then raw bytes to the end
   s\" \xED\xA0\x80A" 1 UTF16:WTF8-OFFSET 3 T=
   s\" \xED\xA0\x80" s\" \xEE\x80\x80" -1 WTF8-COMPARE=          \ U+D800, U+E000
   s\" \xED\xA0\x80" s\" \xEF\xBF\xBD" -1 WTF8-COMPARE=          \ U+D800, U+FFFD
   s\" \xED\xA0\x80" s\" \xED\xAF\xBF" -1 WTF8-COMPARE=          \ U+D800, U+DBFF
   s\" \xED\xB0\x80" s\" \xF0\x9F\x98\x80" 1 WTF8-COMPARE=       \ U+DC00 above D83D DE00
   s\" \xED\xA0\xBD\xEE\x80\x80" s\" \xF0\x9F\x98\x80" 1 WTF8-COMPARE= ; \ D83D E000 above D83D DE00

\ ---- WTF-8 as the UTF-8 .NET's Encoding.UTF8 writes -------------------------

: WTF8>UTF8= ( str str -- )
   {: text:str want:str :}
   LE-BUF MADE 0 VEC:RESIZE
   text LE-BUF MADE UTF16:WTF8>UTF8+
   LE-BUF MADE GOT$ want T$= ;

: WTF8>UTF8-CASES ( -- )
   LE-BUF FRESH
   \ Every width, U+D7FF and U+E000 beside the surrogates: unchanged.
   s\" a\xC3\xA9\xED\x9F\xBF\xEE\x80\x80\xF0\x9F\x98\x80"
   s\" a\xC3\xA9\xED\x9F\xBF\xEE\x80\x80\xF0\x9F\x98\x80" WTF8>UTF8=
   s\" \xED\xA0\x80" s\" \xEF\xBF\xBD" WTF8>UTF8=                      \ a lone high surrogate
   s\" a\xED\xBF\xBFb" s\" a\xEF\xBF\xBDb" WTF8>UTF8=                  \ a lone low surrogate
   LE-BUF MADE 0 VEC:RESIZE  s" xy" LE-BUF MADE VEC:APPEND           \ bytes before stay
   s\" \xED\xB0\x80" LE-BUF MADE UTF16:WTF8>UTF8+
   LE-BUF MADE GOT$ s\" xy\xEF\xBF\xBD" T$=
   \ A pair spelled as its halves.
   [: s\" \xED\xA0\xBD\xED\xB8\x80" LE-BUF MADE UTF16:WTF8>UTF8+ ;] UTF16:E-UTF8 TTHROWSQ
   [: s\" a\xFF" LE-BUF MADE UTF16:WTF8>UTF8+ ;] UTF16:E-UTF8 TTHROWSQ  \ a byte no UTF-8 holds
   LE-BUF RELEASE ;

\ ---- WTF-8 of drawn UTF-16 against its units --------------------------------
\ Two UTF-16LE texts share some units and differ in others, each drawn from an
\ edge of a range, so lone and paired surrogates meet in both orders.

TYPED-VARIABLE TEXT-A nullable<VEC:vector<u8>>
TYPED-VARIABLE TEXT-B nullable<VEC:vector<u8>>
128 SPAN-BUFFER: WTF-A        \ room for 3 bytes a unit, at most one unit an element
128 SPAN-BUFFER: WTF-B

: EDGE-UNIT ( -- n )
   6 PROP:RND% {: kind:n :}
   2 PROP:RND% {: end:n :}
   kind 0 = if $41 end + exit then
   kind 1 = if end $3FF * $D800 + exit then
   kind 2 = if end $3FF * $DC00 + exit then
   kind 3 = if end $1FFF * $E000 + exit then
   kind 4 = if $FFFD exit then
   $D7FF ;

: LE+ ( n ^nullable<VEC:vector<u8>> -- )
   {: u:n c:^ :}
   u c MADE BYTE+  u 8 rshift c MADE BYTE+ ;

: BOTH+ ( n -- )
   {: u:n :}
   u TEXT-A LE+  u TEXT-B LE+ ;

\ One unit in both texts, one in each, or one in either.
: PAIR-ELEMENT ( -- )
   4 PROP:RND% {: kind:n :}
   kind 2 < if EDGE-UNIT BOTH+ exit then
   kind 2 = if EDGE-UNIT TEXT-A LE+  EDGE-UNIT TEXT-B LE+ exit then
   2 PROP:RND% 0= if EDGE-UNIT TEXT-A LE+ else EDGE-UNIT TEXT-B LE+ then ;

: DRAW-PAIR ( -- )
   TEXT-A MADE 0 VEC:RESIZE  TEXT-B MADE 0 VEC:RESIZE
   0 begin dup ELEMENTS-MOST <  8 PROP:MORE?  and while PAIR-ELEMENT 1+ repeat
   drop ;

: UNIT@ ( str n -- n )
   {: le:str i:n :}
   le STR:DATA i 2 * + LE:U16@ ;

: NOTE-UNITS ( str str -- )
   {: label:str le:str :}
   label PROP:NOTE
   le STR:LEN 2 / 0 ?do
      s"  " PROP:NOTE  le i UNIT@ 4 FMT:HEX-WIDTH$ PROP:NOTE
   loop
   s" ; " PROP:NOTE ;

\ The first unit two UTF-16LE texts differ in, else the units both hold.
: FIRST-DIFFERENT ( str str -- n )
   {: a:str b:str :}
   a STR:LEN b STR:LEN min 2 / {: common:n :}
   common 0 ?do a i UNIT@ b i UNIT@ <> if i unloop exit then loop
   common ;

\ -1, 0 or 1 by the units of two UTF-16LE texts, a prefix first.
: LE-ORDER ( str str -- n )
   {: a:str b:str :}
   a b FIRST-DIFFERENT {: i:n :}
   i 2 * a STR:LEN <  i 2 * b STR:LEN <  and if
      a i UNIT@ b i UNIT@ < if -1 else 1 then exit
   then
   a STR:LEN b STR:LEN 2dup < if 2drop -1 exit then
   > if 1 else 0 then ;

\ The UTF-16LE text's WTF-8, written into the span.
: WTF8-OF ( str SPAN:span<u8> -- str )
   {: le:str dst :}
   dst  le dst UTF16:LE>WTF8  SPAN:TAKE SPAN:$ ;

: WTF8-AGREES? ( -- bool )
   DRAW-PAIR
   TEXT-A MADE VEC:BYTES {: a:str :}
   TEXT-B MADE VEC:BYTES {: b:str :}
   s" a" a NOTE-UNITS  s" b" b NOTE-UNITS
   a WTF-A WTF8-OF {: wa:str :}
   b WTF-B WTF8-OF {: wb:str :}
   wa UTF16:WTF8-UNITS a STR:LEN 2 / =
   wb UTF16:WTF8-UNITS b STR:LEN 2 / =  and
   wa wb UTF16:WTF8-COMPARE  a b LE-ORDER =  and ;

: WTF8-PROPERTY ( -- )
   TEXT-A FRESH  TEXT-B FRESH
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED !
   s" WTF8-UNITS and WTF8-COMPARE agree with drawn UTF-16's units" T-LABEL
   PROPERTY-RUN [: WTF8-AGREES? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR
   TEXT-B RELEASE  TEXT-A RELEASE ;

\ The high surrogates' edges, and a low surrogate, which is none.
: HIGHS ( -- )
   $D7FF UTF16:HIGH? TFALSE
   $D800 UTF16:HIGH? TTRUE
   $DBFF UTF16:HIGH? TTRUE
   $DC00 UTF16:HIGH? TFALSE ;

\ The low surrogates' edges, and the units beside them, which are none.
: LOWS ( -- )
   $DBFF UTF16:LOW? TFALSE
   $DC00 UTF16:LOW? TTRUE
   $DFFF UTF16:LOW? TTRUE
   $E000 UTF16:LOW? TFALSE ;

: MAIN ( -- )
   T-RESET
   UNIT-EDGES
   INVALID
   OFFSET-INVALID
   REJECTIONS
   CONVERSIONS
   WTF
   PROPERTY
   HIGHS
   LOWS
   COMPARES
   WTF8-MEASURES
   WTF8>UTF8-CASES
   WTF8-PROPERTY
   T-REPORT
   s" utf16-test: ok" type cr ;

MAIN

;package
