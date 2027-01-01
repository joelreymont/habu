\ font-native.f - native HarfBuzz FONT test on each platform's installed fonts:
\ on Linux, DejaVu Sans, URW's Nimbus Roman and Noto Color Emoji, each found
\ by its file name under fontconfig's default directories: /usr/share/fonts,
\ /usr/local/share/fonts, then $XDG_DATA_HOME/fonts or ~/.local/share/fonts.
require src/lib/font.f
require src/lib/test/assert.f
require src/lib/fs.f
require src/lib/memory.f
require src/lib/string.f

package FONT-NATIVE-TEST
private

TYPED-VARIABLE FACE FONT:font
TYPED-VARIABLE COLOR-FACE FONT:font
TYPED-VARIABLE IMAGE FONT:image

PATH-CAP BUFFER: USER-ROOT

: USER-ROOT$ ( -- str )
   s" XDG_DATA_HOME" GETENV drop dup STR:LEN 0 > if
      s" fonts"
   else
      drop s" HOME" GETENV drop s" .local/share/fonts"
   then
   USER-ROOT FS:JOIN-PATH USER-ROOT swap >str ;

\ The walk joins every path within PATH-CAP bytes, so FOUND holds any it gives.
PATH-CAP BUFFER: FOUND
variable FOUND-U
PTR-VARIABLE WANT-P
variable WANT-U

: FOUND$ ( -- str ) FOUND FOUND-U @ >str ;
: WANT$ ( -- str ) WANT-P @ WANT-U @ >str ;

\ A walk callback has no context, so the file name is read from WANT$.
: KEEP-MATCH ( str -- )
   {: s:str :}
   s FS:BASENAME WANT$ STR:= 0= if exit then
   s STR:DATA FOUND s STR:LEN BYTE-COPY s STR:LEN FOUND-U ! ;

: WALK-ROOT ( str -- ) {: s:str :}
   FOUND-U @ 0<> if exit then
   s FS:DIR? 0= if exit then
   s [: KEEP-MATCH ;] FS:WALK-FILES ;

\ The path is valid until the next FIND-FONT. A file under no root is not
\ found: a case labelled with the file's name fails, the path is empty.
: FIND-FONT ( str -- str )
   {: name:str :}
   name STR:DATA WANT-P ! name STR:LEN WANT-U ! 0 FOUND-U !
   s" /usr/share/fonts" WALK-ROOT
   s" /usr/local/share/fonts" WALK-ROOT
   USER-ROOT$ WALK-ROOT
   FOUND-U @ 0= if
      name T-LABEL false T-ASSERT T-LABEL-CLEAR
   then
   FOUND$ ;

: FONT-PATH$ ( -- str )
   HB-TARGET-MACOS? if
      s" /System/Library/Fonts/Supplemental/Arial.ttf" exit
   then
   s" DejaVuSans.ttf" FIND-FONT ;

: LIGATURE-PATH$ ( -- str )
   HB-TARGET-MACOS? if
      s" /System/Library/Fonts/Supplemental/Baskerville.ttc" exit
   then
   s" DejaVuSans.ttf" FIND-FONT ;

: CFF-PATH$ ( -- str )
   HB-TARGET-MACOS? if
      s" /System/Library/Fonts/Supplemental/STIXGeneral.otf" exit
   then
   s" NimbusRoman-Regular.otf" FIND-FONT ;

: COLOR-PATH$ ( -- str )
   HB-TARGET-MACOS? if
      s" /System/Library/Fonts/Apple Color Emoji.ttc" exit
   then
   s" NotoColorEmoji.ttf" FIND-FONT ;

\ The accents' binary32 ink left, top and right edges from HarfBuzz, the top
\ past the em as the accents stack, then the viewBox that rounds them outward.
: ACCENT-BOX ( -- r r r str )
   HB-TARGET-MACOS? if
      -1.4648 -1581.5273 668.457
      s\" viewBox=\"-2 -1582 671 1582\"" exit
   then
   7.8126 -1281.2343 675.7812 s\" viewBox=\"7 -1282 669 1282\"" ;

\ HarfBuzz's ink box of `o` ends at -9 in Arial at 17, at -14 in DejaVu Sans
\ at 25; the emitted path reaches -9.0146 or -14.0015, and the viewBox holds it.
: ROUND-CASE ( -- n str )
   HB-TARGET-MACOS? if 17 s\" viewBox=\"0 -10 9 11\"" exit then
   25 s\" viewBox=\"1 -15 13 16\"" ;

: READ-FONT ( str -- ^u8 n )
   {: path:str :}
   \ An empty path is a font FIND-FONT did not find: its case has failed.
   path STR:LEN 0= if path STR:DATA 0 exit then
   path FS:FILE-SIZE {: size:n :}
   \ An empty file holds no font: a case labelled with its path fails.
   size 0= if
      path T-LABEL false T-ASSERT T-LABEL-CLEAR path STR:DATA 0 exit
   then
   size MEM-ALLOC-BYTES {: data:^ cap:n :}
   path data cap FS:READ-ALL cap T=
   data cap ;

: INPUT-FONT ( -- ^u8 n ) FONT-PATH$ READ-FONT ;

: PATH-COUNT ( str -- n ) {: svg:str :}
   svg STR:LEN 5 < if 0 exit then
   0 svg STR:LEN 4 - 0 ?do
      svg STR:DATA i + 5 >str s" <path" STR:= if 1+ then
   loop ;

: DRAW-CHECK ( FONT:font -- )
   {: face:FONT:font :}
   face s\" A\xCC\x81\xCC\x81\xCC\x81\xCC\x81\xCC\x81" 1000 FONT:RENDER
      {: accents:FONT:image :}
   accents FONT:BOUNDS {: x:r y:r w:r h:r :}
   ACCENT-BOX {: left:r top:r right:r box:str :}
   x left f< T-ASSERT
   y top f< T-ASSERT
   x w f+ right f> T-ASSERT
   y h f+ 0.0 f= T-ASSERT
   accents FONT:SVG$ s" viewBox='" STR:CONTAINS? 0= T-ASSERT
   accents FONT:SVG$ box STR:CONTAINS? TTRUE
   accents FONT:FREE

   ROUND-CASE {: em:n view:str :}
   face s" o" em FONT:RENDER {: round:FONT:image :}
   round FONT:SVG$ view STR:CONTAINS? TTRUE
   round FONT:FREE

   face s\" \xD0\x94" 400 FONT:RENDER {: greek:FONT:image :}
   greek FONT:SVG$ s" <path" STR:CONTAINS? TTRUE
   greek FONT:FREE

   face s"  " 1000 FONT:RENDER {: spaces:FONT:image :}
   spaces FONT:BOUNDS {: sx:r sy:r sw:r sh:r :}
   sx 0.0 f= sy 0.0 f= and sw 0.0 f= and sh 0.0 f= and T-ASSERT
   spaces FONT:SVG$ s" width='0' height='0'" STR:CONTAINS? TTRUE
   spaces FONT:FREE

   face s" A" 250 FONT:RENDER {: small:FONT:image :}
   small FONT:BOUNDS {: ax:r ay:r aw:r ah:r :}
   aw 100.0 f> ah 100.0 f> and T-ASSERT
   small IMAGE !
   small FONT:FREE ;

: LOWER ( r r -- r ) {: a:r b:r :} a b f< if a else b then ;
: UPPER ( r r -- r ) {: a:r b:r :} a b f> if a else b then ;
: ADVANCE ( n n -- n )
   {: linux:n macos:n :}
   HB-TARGET-MACOS? if macos else linux then ;

\ The box and glyph count of a text at the em of both faces' units, so that
\ an advance is a whole number.
: INK ( str -- r r r r n )
   FACE @ swap 2048 FONT:RENDER {: img:FONT:image :}
   img FONT:BOUNDS {: x:r y:r w:r h:r :}
   x y x w f+ y h f+ img FONT:SVG$ PATH-COUNT
   img FONT:FREE ;

\ A line's ink is its head's drawn alone and its tail's drawn alone, moved by
\ the head's advance.
: LINE-CHECK ( str n str str -- )
   {: head:str step:n tail:str line:str :}
   head INK {: hl:r ht:r hr:r hb:r hn:n :}
   tail INK {: tl:r tt:r tr:r tb:r tn:n :}
   line INK {: l:r t:r r:r b:r count:n :}
   line T-LABEL
   l hl step s>f tl f+ LOWER f= T-ASSERT
   t ht tt LOWER f= T-ASSERT
   r hr step s>f tr f+ UPPER f= T-ASSERT
   b hb tb UPPER f= T-ASSERT
   count hn tn + T=
   T-LABEL-CLEAR ;

\ Each head's advance is the sum of its glyphs' as HarfBuzz shapes them in
\ DejaVu Sans, then in Liberation Sans, whose advances are Arial's.
: MIXED-CHECK ( -- )
   s" M8-" 3809 3527 ADVANCE s" Ж-12 " s" M8-Ж-12 " LINE-CHECK
   s" M8-Ж-12 " 10011 8947 ADVANCE s" XL" s" M8-Ж-12 XL"
      LINE-CHECK
   s" АБВ-12-" 8295 7718 ADVANCE s" XL" s" АБВ-12-XL" LINE-CHECK
   s" Δ" 1401 1368 ADVANCE s" L" s" ΔL" LINE-CHECK
   s" 12-Ж" 5551 4851 ADVANCE s" L" s" 12-ЖL" LINE-CHECK
   s" A" 1401 1366 ADVANCE s\" \xD0\x95\xCC\x81"
      s\" A\xD0\x95\xCC\x81" LINE-CHECK ;

: LIGATURE-CHECK ( -- )
   LIGATURE-PATH$ READ-FONT {: data:^ size:n :}
   size 0= if exit then
   data size >str 0 FONT:OPEN {: face:FONT:font :}
   data size MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   face s" fi" 1000 FONT:RENDER {: ligature:FONT:image :}
   ligature FONT:SVG$ PATH-COUNT 1 T=
   ligature FONT:FREE face FONT:CLOSE ;

: CFF-BOUNDS-CHECK ( -- )
   CFF-PATH$ READ-FONT {: data:^ size:n :}
   size 0= if exit then
   data size >str 0 FONT:OPEN {: face:FONT:font :}
   data size MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   face s" j" 23 FONT:RENDER {: img:FONT:image :}
   \ Both platforms' faces give this box; Nimbus Roman's ink box of `j` ends at 5,
   \ and its emitted path passes it.
   img FONT:SVG$ s\" viewBox=\"-2 -16 7 22\"" STR:CONTAINS? TTRUE
   img FONT:FREE face FONT:CLOSE ;

: COLOR-ONLY ( -- )
   COLOR-FACE @ s\" \xF0\x9F\x94\xA9" 1000 FONT:RENDER FONT:FREE ;

: COLOR-CHECK ( -- )
   COLOR-PATH$ READ-FONT {: data:^ size:n :}
   size 0= if exit then
   data size >str 0 FONT:OPEN {: face:FONT:font :}
   data size MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   face COLOR-FACE !
   [: COLOR-ONLY ;] FONT:E-GLYPH TTHROWSQ
   face FONT:CLOSE ;

: MISSING ( -- )
   FACE @ s\" \xE4\xB8\xAD" 1000 FONT:RENDER FONT:FREE ;

\ One glyph at the largest em: its ink passes 2^24 units.
: TOO-LARGE ( -- )
   FACE @ s" B" $1FFFFFF FONT:RENDER FONT:FREE ;

: BAD-UTF8 ( -- )
   FACE @ s\" \xFF" 1000 FONT:RENDER FONT:FREE ;

: MIXED-RTL ( -- )
   FACE @ s\" A\xD0\x96\xD7\x90" 1000 FONT:RENDER FONT:FREE ;

: RTL-TEXT ( -- )
   FACE @ s\" \xD7\x90" 1000 FONT:RENDER FONT:FREE ;

: BIDI-CONTROL ( -- )
   FACE @ s\" A\xE2\x80\xAE" 1000 FONT:RENDER FONT:FREE ;

: BAD-FONT ( -- )
   s" not a font" 0 FONT:OPEN FONT:CLOSE ;

: STALE-FONT ( -- ) FACE @ FONT:CLOSE ;
: STALE-IMAGE ( -- ) IMAGE @ FONT:SVG$ drop ;


: DIRECT-GLYPHS ( FONT:font -- )
   {: face:FONT:font :}
   face 65 FONT:GLYPH-ID {: glyph:n found:bool :} found TTRUE
   face glyph FONT:GLYPH-BOUNDS {: x0:n y0:n x1:n y1:n upem:n present:bool :}
   present TTRUE x1 x0 > y1 y0 > and TTRUE upem 0 > TTRUE
   HB-TARGET-MACOS? 0= if
      \ Independent TrueType glyf header values of DejaVu Sans's A.
      glyph 36 T= x0 16 T= y0 0 T= x1 1384 T= y1 1493 T= upem 2048 T=
   then
   face 106 FONT:GLYPH-ID {: j:n has-j:bool :} has-j TTRUE
   face j FONT:GLYPH-BOUNDS {: jx:n jy:n jx1:n jy1:n ju:n jfound:bool :}
   jfound TTRUE jy 0< TTRUE
   HB-TARGET-MACOS? 0= if j 77 T= jx -37 T= jy -426 T= jx1 377 T= jy1 1556 T= ju 2048 T= then
   face $10FFFF FONT:GLYPH-ID 0= TTRUE drop
   face -1 FONT:GLYPH-BOUNDS 0= TTRUE 2drop 2drop drop
   1000 0 ?do
      face glyph FONT:GLYPH-BOUNDS {: a:n b:n c:n d:n em:n ok:bool :}
      ok a x0 = and b y0 = and c x1 = and d y1 = and em upem = and TTRUE
   loop ;

: RUN ( -- )
   T-RESET
   INPUT-FONT {: data:^ size:n :}
   size 0= if T-REPORT exit then
   data size >str 0 FONT:OPEN {: face:FONT:font :}
   data size MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   face FACE !
   face DRAW-CHECK
   face DIRECT-GLYPHS
   MIXED-CHECK
   LIGATURE-CHECK
   CFF-BOUNDS-CHECK
   COLOR-CHECK
   [: MISSING ;] FONT:E-GLYPH TTHROWSQ
   FONT:E-GLYPH ERROR:NAME$ s" FONT:E-GLYPH" T$=
   FONT:E-GLYPH ERROR:TEXT$ STR:LEN 0<> TTRUE
   [: TOO-LARGE ;] FONT:E-EXTENT TTHROWSQ
   [: BAD-UTF8 ;] FONT:E-TEXT TTHROWSQ
   [: MIXED-RTL ;] FONT:E-TEXT TTHROWSQ
   [: RTL-TEXT ;] FONT:E-TEXT TTHROWSQ
   [: BIDI-CONTROL ;] FONT:E-TEXT TTHROWSQ
   [: BAD-FONT ;] FONT:E-OPEN TTHROWSQ
   [: STALE-IMAGE ;] FONT:E-HANDLE TTHROWSQ
   face s" B" 1000 FONT:RENDER FONT:FREE
   face FONT:CLOSE
   [: STALE-FONT ;] FONT:E-HANDLE TTHROWSQ
   T-REPORT ;

RUN
;package
