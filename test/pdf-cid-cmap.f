\ Independent numeric CID range and mixed-width font tests. Encoding
\ and ToUnicode deliberately disagree; geometry follows CID not Unicode.
require test/pdf-fixture.f
require src/lib/pdf-cmap.f
require src/lib/pdf-font.f
require src/lib/pdf-text.f
require src/lib/pdf.f
require src/lib/pdf-graphics.f
require src/lib/pdf-render.f
require src/lib/raster.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/property.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/font.f
require src/lib/fs.f
require src/lib/fmath.f
require src/lib/test/assert.f
package CID-CMAP-TEST
private
EXPORT PDF-CMAP:CMAP-RANGES
: TEST-PARTS ( ^PDF-CMAP:cmap -- n ) CMAP-RANGES @ VEC:COUNT ;
TYPED-VARIABLE CONFIG PROP:config
: HEX+ ( n n -- ) {: code:n width:n :}
   code width 2 * FMT:HEX-WIDTH$ SB-APPEND ;
: CODE+ ( n n ^VEC:vector<u8> -- ) {: code:n width:n out:^ :}
   width 0 ?do code width i - 1- 8 * rshift 255 and >U8 out VEC:PUSH c! loop ;
: RANGE-CASE ( ^ARENA:arena -- bool )
   {: a:^ :}
   1 4 PROP:BETWEEN {: width:n :}
   0 63 PROP:BETWEEN {: start:n :}
   1 31 PROP:BETWEEN {: len:n :}
   1 65000 PROP:BETWEEN {: cid:n :}
   width 1- 8 * 128 swap lshift start + {: lo:n :}
   lo len + {: hi:n :}
   SB-RESET s" 1 begincodespacerange <" SB-APPEND lo width HEX+
   s" ><" SB-APPEND hi width HEX+
   s" > endcodespacerange 1 begincidrange <" SB-APPEND lo width HEX+
   s" ><" SB-APPEND hi width HEX+ s" > " SB-APPEND cid FMT:SB-INT
   s"  endcidrange" SB-APPEND
   SB$ a ARENA:COPY {: source:str :}
   0 1 PROP:BETWEEN 0= if source a PDF-CMAP:PARSE-CID else
      source s" " 0 0 7 PROP:BETWEEN 0 a PDF-FIXTURE:CONTENT-DOCUMENT
      VEC:BYTES a PDF:INDEX 4 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ-CID then {: m:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   8 0 do
      0 len PROP:BETWEEN {: off:n :}
      bytes 0 VEC:RESIZE-N lo off + width bytes CODE+
      m bytes VEC:BYTES 0 PDF-CMAP:NEXT-CID {: got:n next:n :}
      got cid off + <> next width <> or if false unloop exit then
   loop true ;
: OVERLAP-CASE ( ^ARENA:arena -- bool )
   {: a:^ :} a ARENA:ALLOCATOR 128 [type] n VEC:NEW-N {: expected:^ :}
   1 20 PROP:BETWEEN {: count:n :}
   SB-RESET s" 1 begincodespacerange <00><7F> endcodespacerange " SB-APPEND count FMT:SB-INT s"  begincidrange " SB-APPEND
   count 0 ?do
      0 127 PROP:BETWEEN {: lo:n :} lo 127 PROP:BETWEEN {: hi:n :} 1 65000 PROP:BETWEEN {: cid:n :}
      s" <" SB-APPEND lo 1 HEX+ s" ><" SB-APPEND hi 1 HEX+ s" > " SB-APPEND cid FMT:SB-INT s"  " SB-APPEND
      hi 1+ lo ?do cid i lo - + expected i VEC:AT ! loop
   loop s" endcidrange" SB-APPEND
   SB$ a PDF-CMAP:PARSE-CID {: m:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   128 0 ?do bytes 0 VEC:RESIZE-N i 1 bytes CODE+
      m bytes VEC:BYTES 0 PDF-CMAP:NEXT-CID 1 <> swap expected i VEC:AT @ <> or if false unloop exit then
   loop true ;
: GENERATED? ( -- bool ) ARENA:NEW {: a:^ :} [: a RANGE-CASE a OVERLAP-CASE and ;] [: a ARENA:RELEASE ;] finally ;
: REFUSES? ( str n ^ARENA:arena -- bool )
   {: s:str code:n a:^ :} s a [: PDF-CMAP:PARSE-CID drop ;] catch code = ;
: CASES ( ^ARENA:arena -- )
   {: a:^ :}
   s" /WMode 1 def 1 begincodespacerange <00><7F> endcodespacerange" PDF:E-STREAM-FORM a REFUSES? TTRUE
   s" 1 begincodespacerange <00><7F> endcodespacerange /Base usecmap" PDF:E-STREAM-FORM a REFUSES? TTRUE
   s" 1 begincodespacerange <00><7F> endcodespacerange 1 begincidrange <01><02> 65535 endcidrange" PDF:E-SYNTAX a REFUSES? TTRUE
   s" 2 begincodespacerange <00><7F> <8100><81FF> endcodespacerange 1 begincidchar <01> 3 endcidchar 1 beginnotdefrange <00><7F> 9 endnotdefrange 1 begincidrange <8100><8102> 20 endcidrange" a PDF-CMAP:PARSE-CID {: m:^ :}
   m S\" \x01\x02\x81\x01" 0 PDF-CMAP:NEXT-CID 1 T= 3 T=
   m S\" \x01\x02\x81\x01" 1 PDF-CMAP:NEXT-CID 2 T= 9 T=
   m S\" \x01\x02\x81\x01" 2 PDF-CMAP:NEXT-CID 4 T= 21 T=
   m S\" \x81" 0 true PDF-CMAP:NEXT-CID-PART -1 T= 2drop
   m S\" \x81" 0 false PDF-CMAP:NEXT-CID-PART 1 T= -1 T= 0 T=
   s" 2 begincodespacerange <81><81> <8100><81FF> endcodespacerange 1 begincidchar <81> 1 endcidchar" a PDF-CMAP:PARSE-CID {: bad:^ :}
   bad S\" \x81" 0 true [: PDF-CMAP:NEXT-CID-PART 2drop drop ;] catch PDF:E-SYNTAX T= 
   s" 1 begincodespacerange <00><7F> endcodespacerange" a PDF-CMAP:PARSE-CID {: no-map:^ :}
   no-map S\" \x01" 0 PDF-CMAP:NEXT-CID 1 T= 0 T=
   s" 1 begincodespacerange <90000000><90FFFFFF> endcodespacerange 1 begincidchar <90000001> 17 endcidchar" a PDF-CMAP:PARSE-CID {: four:^ :}
   four S\" \x90\x00\x00" 0 true PDF-CMAP:NEXT-CID-PART -1 T= 2drop
   four S\" \x90\x00\x00\x01" 0 PDF-CMAP:NEXT-CID 4 T= 17 T= ;
: OVERLAPS ( ^ARENA:arena -- )
   {: a:^ :}
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 2 begincidrange <0000><FFFF> 0 <8000><8001> 10 endcidrange 1 begincidchar <8001> 7 endcidchar"
      a PDF-CMAP:PARSE-CID {: cid:^ :}
   cid TEST-PARTS 4 T=
   cid S\" \x7F\xFF" 0 PDF-CMAP:NEXT-CID 2 T= 32767 T=
   cid S\" \x80\x00" 0 PDF-CMAP:NEXT-CID 2 T= 10 T=
   cid S\" \x80\x01" 0 PDF-CMAP:NEXT-CID 2 T= 7 T=
   cid S\" \x80\x02" 0 PDF-CMAP:NEXT-CID 2 T= 32770 T=
   cid S\" \xFF\xFF" 0 PDF-CMAP:NEXT-CID 2 T= 65535 T=
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 1 begincidchar <8000> 7 endcidchar 1 begincidrange <0000><FFFF> 0 endcidrange"
      a PDF-CMAP:PARSE-CID {: covered:^ :}
   covered TEST-PARTS 1 T=
   covered S\" \x80\x00" 0 PDF-CMAP:NEXT-CID 2 T= 32768 T=
   s" 2 begincodespacerange <00><7F> <8000><80FF> endcodespacerange 2 beginnotdefrange <00><7F> 19 <01><03> 6 endnotdefrange 2 begincidrange <8000><8003> 10 <8001><8001> 20 endcidrange"
      a PDF-CMAP:PARSE-CID {: mixed:^ :}
   mixed S\" \x02" 0 PDF-CMAP:NEXT-CID 1 T= 6 T=
   mixed S\" \x04" 0 PDF-CMAP:NEXT-CID 1 T= 19 T=
   mixed S\" \x80\x01" 0 PDF-CMAP:NEXT-CID 2 T= 20 T=
   mixed S\" \x80\x02" 0 PDF-CMAP:NEXT-CID 2 T= 12 T=
   s" 1 begincodespacerange <00><FF> endcodespacerange 1 beginbfrange <41><46><0041> endbfrange 1 beginbfrange <43><44><0061> endbfrange 1 beginbfchar <44><005A> endbfchar"
      a PDF-CMAP:PARSE {: unicode:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   6 0 ?do unicode s" ABCDEF" i out PDF-CMAP:NEXT i 1+ T= loop out VEC:BYTES s" ABaZEF" T$=
   s" 1 begincodespacerange <00><FF> endcodespacerange 2 beginbfchar <01><0041> <01><0042> endbfchar"
      a PDF-CMAP:PARSE {: duplicate:^ :}
   out 0 VEC:RESIZE-N duplicate S\" \x01" 0 out PDF-CMAP:NEXT 1 T= out VEC:BYTES s" B" T$= ;
: RECTANGLES ( ^ARENA:arena -- )
   {: a:^ :}
   s" 1 begincodespacerange <8140><9FFC> endcodespacerange 1 beginnotdefrange <8140><9FFC> 7 endnotdefrange" a PDF-CMAP:PARSE-CID {: m:^ :}
   m S\" \x82\x40" 0 PDF-CMAP:NEXT-CID 2 T= 7 T=
   m S\" \x82\x00" 0 false PDF-CMAP:NEXT-CID-PART 2 T= -1 T= 7 T=
   m S\" \x82\xFF" 0 false PDF-CMAP:NEXT-CID-PART 2 T= -1 T= 7 T=
   m S\" \x82" 0 true PDF-CMAP:NEXT-CID-PART -1 T= 2drop
   s" 2 begincodespacerange <8100><827F> <8180><82FF> endcodespacerange 2 begincidchar <8200> 4 <8180> 5 endcidchar" a PDF-CMAP:PARSE-CID {: disjoint:^ :}
   disjoint S\" \x82\x00" 0 PDF-CMAP:NEXT-CID 2 T= 4 T=
   disjoint S\" \x81\x80" 0 PDF-CMAP:NEXT-CID 2 T= 5 T=
   s" 1 begincodespacerange <817F><8200> endcodespacerange" PDF:E-SYNTAX a REFUSES? TTRUE
   s" 2 begincodespacerange <8100><827F> <8140><82FF> endcodespacerange" PDF:E-SYNTAX a REFUSES? TTRUE ;
: GB-ENCODING$ ( -- str )
   s" 3 begincodespacerange <00><7F> <8140><FEFE> <81308130><FE39FE39> endcodespacerange 2 begincidchar <41> 3 <20> 4 endcidchar 1 begincidrange <8140><8141> 1 endcidrange 2 beginnotdefrange <FF><FF> 5 <81300000><81300041> 6 endnotdefrange" ;
\ A code no codespace range holds takes the bytes of the range that holds its
\ longest beginning, and the shortest codes among equals.
: UNHELD ( ^ARENA:arena -- )
   {: a:^ :} GB-ENCODING$ a PDF-CMAP:PARSE-CID {: m:^ :}
   m S\" \x80\x41" 0 true PDF-CMAP:NEXT-CID-PART 1 T= -1 T= 0 T=
   m S\" \xFF\x41" 0 true PDF-CMAP:NEXT-CID-PART 1 T= -1 T= 5 T=
   m S\" \x81\x20\x41\x41" 0 true PDF-CMAP:NEXT-CID-PART 2 T= -1 T= 0 T=
   m S\" \x81\x30\x00\x41\x41" 0 true PDF-CMAP:NEXT-CID-PART 4 T= -1 T= 6 T=
   m S\" \x41\x81\x30\x81\x41\x41" 1 true PDF-CMAP:NEXT-CID-PART 5 T= -1 T= 0 T=
   m S\" \x81\x30\x00" 0 true PDF-CMAP:NEXT-CID-PART -1 T= 2drop
   m S\" \x41\x81\x30\x00" 1 false PDF-CMAP:NEXT-CID-PART 4 T= -1 T= 0 T= ;
: REPEAT+ ( n n ^VEC:vector<u8> -- )
   {: byte:n count:n v:^ :} count 0 ?do byte >U8 v VEC:PUSH c! loop ;
: LEX-PEAK ( str -- n )
   {: source:str :} ARENA:NEW {: work:^ :} work PDF:LEXER {: l:^ :}
   [: l source [: 2drop drop ;] PDF:FEED-TOKEN-PARTS l [: 2drop drop ;] PDF:FINISH-FRAGMENTS work ARENA:PEAK ;]
   [: work ARENA:RELEASE ;] finally ;
: LONG-TOKENS ( ^ARENA:arena -- )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /" v VEC:APPEND 65 65536 v REPEAT+ s"  (" v VEC:APPEND 65 65536 v REPEAT+
   s" ) <" v VEC:APPEND 65 65536 v REPEAT+ s" > " v VEC:APPEND 65 65536 v REPEAT+
   s"  " v VEC:APPEND 48 65536 v REPEAT+ s" 1 begincodespacerange <" v VEC:APPEND
   32 65536 v REPEAT+ s" 01><7F> endcodespacerange 1 begincidchar <01> 9 endcidchar" v VEC:APPEND
   v VEC:BYTES LEX-PEAK s" /X (A) <01> A " LEX-PEAK T=
   v VEC:BYTES a PDF-CMAP:PARSE-CID {: m:^ :}
   m S\" \x01" 0 PDF-CMAP:NEXT-CID 1 T= 9 T=
   v 0 VEC:RESIZE-N s" 1 begincodespacerange <" v VEC:APPEND 65 65536 v REPEAT+
   s" ><7F> endcodespacerange" v VEC:APPEND v VEC:BYTES PDF:E-SYNTAX a REFUSES? TTRUE ;
: ENCODING$ ( -- str )
   s" /WMode 0 def 3 begincodespacerange <00><7F> <8100><81FF> <90000000><90FFFFFF> endcodespacerange 3 begincidchar <41> 3 <20> 4 <90000000> 2 endcidchar 1 begincidrange <8100><8101> 1 endcidrange" ;
: UNICODE$ ( -- str )
   s" 3 begincodespacerange <00><7F> <8100><81FF> <90000000><90FFFFFF> endcodespacerange 5 beginbfchar <41><0042> <20><0078> <8100><0041> <8101><0043> <90000000><0044> endbfchar" ;
: PAIR ( str str str str ^ARENA:arena -- ^PDF:index )
   {: base:str bf:str child:str cf:str a:^ :} base bf child cf a PDF-FIXTURE:CMAP-PAIR-DOCUMENT VEC:BYTES a PDF:INDEX ;
: INHERITED ( ^ARENA:arena -- )
   {: a:^ :}
   s" /CMapName /Base#Encoding def 2 begincodespacerange <00><7F> <8100><81FF> endcodespacerange 1 begincidrange <41><43> 8 endcidrange 1 beginnotdefchar <7F> 19 endnotdefchar" s" /CMapName /Base#23Encoding"
   s" /Base#Encoding usecmap 1 begincodespacerange <9000><90FF> endcodespacerange 2 begincidchar <42> 4 <9001> 15 endcidchar" s" /UseCMap 4 0 R" a PAIR
   5 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ-CID {: m:^ :}
   m s" A" 0 PDF-CMAP:NEXT-CID 1 T= 8 T=
   m s" B" 0 PDF-CMAP:NEXT-CID 1 T= 4 T=
   m s" C" 0 PDF-CMAP:NEXT-CID 1 T= 10 T=
   m S\" \x7F" 0 PDF-CMAP:NEXT-CID 1 T= 19 T=
   m 1 127 PDF-CMAP:NOTDEF 19 T=
   m S\" \x81" 0 true PDF-CMAP:NEXT-CID-PART -1 T= 2drop
   m S\" \x90\x01" 0 PDF-CMAP:NEXT-CID 2 T= 15 T=
   m S\" \xFF\x01" 0 PDF-CMAP:NEXT-CID 1 T= 0 T=
   s" /CMapName /BaseNameWhoseLengthExceedsTwentyFourBytes def 1 begincodespacerange <00><7F> endcodespacerange 1 beginbfrange <41><43><0041> endbfrange" s" "
   s" /BaseNameWhoseLengthExceedsTwentyFourBytes usecmap 1 beginbfchar <42><005A> endbfchar" s" /UseCMap 4 0 R" a PAIR
   5 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ {: u:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   u s" ABC" 0 out PDF-CMAP:NEXT 1 T= u s" ABC" 1 out PDF-CMAP:NEXT 2 T= u s" ABC" 2 out PDF-CMAP:NEXT 3 T=
   out VEC:BYTES s" AZC" T$=
   s" " s" " s" /Identity-H usecmap 1 begincidchar <0002> 8 endcidchar" s" /UseCMap /Identity-H" a PAIR
   5 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ-CID {: ident:^ :}
   ident S\" \x00\x01" 0 PDF-CMAP:NEXT-CID 2 T= 1 T=
   ident S\" \x00\x02" 0 PDF-CMAP:NEXT-CID 2 T= 8 T=
   [: s" /CMapName /Base def 1 begincodespacerange <00><7F> endcodespacerange" s" "
      s" /Wrong usecmap" s" /UseCMap 4 0 R" a PAIR 5 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ-CID drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" /CMapName def /Wrong 1 begincodespacerange <00><7F> endcodespacerange" s" "
      s" /Wrong usecmap" s" /UseCMap 4 0 R" a PAIR 5 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ-CID drop ;] PDF:E-STREAM-FORM TTHROWSQ
   [: s" " s" /UseCMap 5 0 R" s" " s" /UseCMap 4 0 R" a PAIR 5 0 PDF-REFERENCE:MAKE a PDF-CMAP:READ-CID drop ;] PDF:E-SYNTAX TTHROWSQ ;
: FONT$ ( ^ARENA:arena -- str )
   {: a:^ :} a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   s" /usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" dup FS:FILE? 0= if
      drop s" /usr/share/fonts/TTF/DejaVuSans.ttf" then
   v FS:READ-FILE+ TTRUE v VEC:BYTES ;
: GID ( FONT:font n -- n )
   FONT:GLYPH-ID TTRUE ;
: MAPPING ( FONT:font ^ARENA:arena -- str )
   {: font:FONT:font a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   0 2 v CODE+ font 87 GID 2 v CODE+ font 105 GID 2 v CODE+
   font 65 GID 2 v CODE+ font 32 GID 2 v CODE+ v VEC:BYTES ;
: DOCUMENT ( str str str ^ARENA:arena -- ^PDF:index )
   {: body:str font:str gids:str a:^ :}
   body font gids ENCODING$ UNICODE$ s"  /W [1 [500 600 700 800]]" a PDF-FIXTURE:CID-ENCODING-DOCUMENT
   VEC:BYTES a PDF:INDEX ;
: SAME-BOX ( ^PDF-FONT:fonts n n FONT:font n -- )
   {: f:^ id:n cid:n font:FONT:font gid:n :}
   font gid FONT:GLYPH-BOUNDS {: x:n y:n x1:n y1:n u:n have:bool :}
   f id cid PDF-FONT:GLYPH-BOUNDS {: xx:n yy:n xx1:n yy1:n uu:n found:bool :}
   have found and x xx = and y yy = and x1 xx1 = and y1 yy1 = and u uu = and TTRUE ;
: NEAR? ( r r -- bool ) f- fabs 0.001 f< ;
: GLYPH-CHECK ( str n r r r ^VEC:vector<u8> -- )
   {: text:str cid:n at:r width:r advance:r out:^ :}
   cid case
      3 of s" B" 0.0 7.0 7.5 endof
      4 of s" x" 7.5 8.0 10.5 endof
      1 of s" A" 18.0 5.0 5.5 endof
      2 of s" C" 23.5 6.0 6.5 endof
      PDF:E-SYNTAX throw
   endcase {: want:str offset:r w:r step:r :}
   text want STR:= at offset NEAR? and width w NEAR? and advance step NEAR? and TTRUE
   text out VEC:APPEND ;
: GLYPH-PAGE ( ^PDF:index ^PDF:page ^PDF-FONT:fonts FONT:font ^ARENA:arena -- )
   {: ix:^ p:^ fonts:^ font:FONT:font a:^ :}
   s" /F1" p PDF-PAGE:RESOURCES @ fonts PDF-FONT:RESOLVE {: id:n :}
   fonts id 1 font font 87 GID SAME-BOX
   fonts id 2 font font 105 GID SAME-BOX
   fonts id 3 font font 65 GID SAME-BOX
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   ix p [: fonts PDF-FONT:RESOLVE ;]
   [: drop fonts [: out GLYPH-CHECK ;] PDF-FONT:GLYPHS-EACH ;] PDF-TEXT:TEXT-EACH
   out VEC:BYTES s" BxAC" STR:= TTRUE ;
: PAGE ( ^PDF:index ^PDF:page FONT:font ^ARENA:arena -- )
   {: ix:^ p:^ font:FONT:font a:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts font a GLYPH-PAGE ;] [: fonts PDF-FONT:CLOSE ;] finally ;
\ The page's text is that many B and the tail.
: LONG-PAGE ( ^PDF:index ^PDF:page n str ^ARENA:arena -- )
   {: ix:^ p:^ count:n tail:str a:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;]
      [: drop fonts out PDF-FONT:SHOW+ ;]
      [: drop drop 2drop ;] [: 2drop PDF:E-STREAM-FORM throw ;] [: drop ;]
      PDF-TEXT:PAGE-VISIT-STREAMED ;] [: fonts PDF-FONT:CLOSE ;] finally
   out VEC:COUNT count tail STR:LEN + T=
   count 0 ?do out i VEC:AT c@ 66 <> if PDF:E-SYNTAX throw then loop
   out VEC:BYTES count tail STR:LEN STR:SLICE tail T$= ;
: PAINTED ( ^PDF:index ^PDF:page ^ARENA:arena ^^RASTER:surface -- )
   {: ix:^ p:^ a:^ out:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   [: ix p fonts 200 a PDF-RENDER:PAGE out ! ;] [: fonts PDF-FONT:CLOSE ;] finally ;
: RASTERED ( ^PDF:index ^ARENA:arena -- str )
   {: ix:^ a:^ :}
   a ARENA:ALLOCATOR [type] ^RASTER:surface ALLOC:NEW {: out:^ :}
   ix [: ix swap a out PAINTED ;] PDF:PAGES-EACH 1 T=
   out @ RASTER:PIXELS 2drop drop ;
: RENDER-CASE ( str str ^ARENA:arena -- )
   {: bytes:str gids:str a:^ :}
   s" BT /F1 30 Tf 1 0 0 1 10 130 Tm <412081008101> Tj ET" bytes gids a DOCUMENT a RASTERED {: mapped:str :}
   s" BT /F1 30 Tf 1 0 0 1 10 130 Tm <0003000400010002> Tj ET" bytes gids s" "
   s" 1 begincodespacerange <0000><FFFF> endcodespacerange 4 beginbfchar <0001><0041> <0002><0043> <0003><0042> <0004><0078> endbfchar"
   s"  /W [1 [500 600 700 800]]" a PDF-FIXTURE:CID-ENCODING-DOCUMENT VEC:BYTES a PDF:INDEX
   a RASTERED mapped STR:= TTRUE
   s" BT /F1 30 Tf 1 0 0 1 10 130 Tm <412081008101> Tj ET" bytes gids
   s" 3 begincodespacerange <00><7F> <8100><81FF> <90000000><90FFFFFF> endcodespacerange 3 begincidchar <41> 99 <20> 4 <90000000> 2 endcidchar 1 begincidrange <8100><8101> 1 endcidrange 1 beginnotdefchar <41> 3 endnotdefchar"
   UNICODE$ s"  /W [1 [500 600 700 800]]" a PDF-FIXTURE:CID-ENCODING-DOCUMENT VEC:BYTES a PDF:INDEX
   a RASTERED mapped STR:= TTRUE ;
\ A shown string of that many 41 and the tail.
: LONG-BODY ( n str ^ARENA:arena -- str )
   {: count:n tail:str a:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: body:^ :}
   s" BT /F1 10 Tf <" body VEC:APPEND
   count 0 ?do s" 41" body VEC:APPEND loop
   tail body VEC:APPEND s" > Tj ET" body VEC:APPEND
   body VEC:BYTES ;
\ ToUnicode names the codes 8120 and FF, which no codespace range of the
\ encoding holds.
: GB-DOCUMENT ( str str str ^ARENA:arena -- ^PDF:index )
   {: body:str font:str gids:str a:^ :}
   body font gids GB-ENCODING$
   s" 3 begincodespacerange <00><7F> <FF><FF> <8100><81FF> endcodespacerange 6 beginbfchar <41><0042> <20><0078> <8140><0041> <8141><0043> <8120><005A> <FF><0059> endbfchar"
   s"  /W [1 [500 600 700 800]]" a PDF-FIXTURE:CID-ENCODING-DOCUMENT
   VEC:BYTES a PDF:INDEX ;
\ The CID, the text, and the place and width in hundredths.
: GLYPH-LINE ( str n r r r ^VEC:vector<u8> -- )
   {: text:str cid:n at:r width:r advance:r out:^ :}
   cid FMT:INT$ out VEC:APPEND s"  " out VEC:APPEND
   text out VEC:APPEND s"  " out VEC:APPEND
   at 100.0 f* 0.5 f+ f>s FMT:INT$ out VEC:APPEND s"  " out VEC:APPEND
   width 100.0 f* 0.5 f+ f>s FMT:INT$ out VEC:APPEND s" ;" out VEC:APPEND ;
: LINES-PAGE ( ^PDF:index ^PDF:page str ^ARENA:arena -- )
   {: ix:^ p:^ want:str a:^ :}
   ix p a PDF-FONT:OPEN {: fonts:^ :}
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   [: ix p [: fonts PDF-FONT:RESOLVE ;]
      [: drop fonts [: out GLYPH-LINE ;] PDF-FONT:GLYPHS-EACH ;] PDF-TEXT:TEXT-EACH ;]
   [: fonts PDF-FONT:CLOSE ;] finally
   out VEC:BYTES want T$= ;
\ A code the codespace does not hold shows CID 0 between its neighbours.
: UNHELD-PAGES ( str str ^ARENA:arena -- )
   {: bytes:str gids:str a:^ :}
   s" BT /F1 10 Tf 0.5 Tc 1 0 0 1 10 130 Tm <41812081418141FF2081308140> Tj ET" bytes gids a GB-DOCUMENT {: ix:^ :}
   ix [: ix swap s" 3 B 0 700;0  750 500;2 C 1300 600;2 C 1950 600;5  2600 500;4 x 3150 800;0  4000 500;" a LINES-PAGE ;] PDF:PAGES-EACH 1 T=
   ix a RASTERED
   s" BT /F1 10 Tf 0.5 Tc 1 0 0 1 10 130 Tm <0003000000020002000500040000> Tj ET" bytes gids s" " s" " s"  /W [1 [500 600 700 800]]"
   a PDF-FIXTURE:CID-ENCODING-DOCUMENT VEC:BYTES a PDF:INDEX a RASTERED STR:= TTRUE
   8189 s" 8130004120" a LONG-BODY bytes gids a GB-DOCUMENT {: cut:^ :}
   cut [: cut swap 8189 s" x" a LONG-PAGE ;] PDF:PAGES-EACH 1 T= ;
: FONT-CASES ( str FONT:font ^ARENA:arena -- )
   {: bytes:str font:FONT:font a:^ :}
   font a MAPPING {: gids:str :}
   s" BT /F1 10 Tf 0.5 Tc 2 Tw <412081008101> Tj ET" bytes gids a DOCUMENT {: ix:^ :}
   ix [: ix swap font a PAGE ;] PDF:PAGES-EACH 1 T=
   s" BT /F1 10 Tf 0.5 Tc 2 Tw <412081008101> Tj ET" bytes gids
   s" /BaseEncoding usecmap 1 begincidchar <41> 3 endcidchar"
   s" /BaseUnicode usecmap 1 beginbfchar <41><0042> endbfchar" s" /W [1 [500 600 700 800]]"
   s" 3 begincodespacerange <00><7F> <8100><81FF> <90000000><90FFFFFF> endcodespacerange 3 begincidchar <41> 2 <20> 4 <90000000> 2 endcidchar 1 begincidrange <8100><8101> 1 endcidrange"
   s" 3 begincodespacerange <00><7F> <8100><81FF> <90000000><90FFFFFF> endcodespacerange 5 beginbfchar <41><005A> <20><0078> <8100><0041> <8101><0043> <90000000><0044> endbfchar"
   a PDF-FIXTURE:CID-INHERITED-DOCUMENT VEC:BYTES a PDF:INDEX {: inherited:^ :}
   inherited [: inherited swap font a PAGE ;] PDF:PAGES-EACH 1 T=
   inherited a RASTERED ix a RASTERED T$=
   8191 s" 90000000810020" a LONG-BODY bytes gids a DOCUMENT {: large:^ :}
   large [: large swap 8191 s" DAx" a LONG-PAGE ;] PDF:PAGES-EACH 1 T=
   bytes gids a RENDER-CASE
   bytes gids a UNHELD-PAGES ;
: RUN-IN ( ^ARENA:arena -- )
   {: a:^ :} a CASES a RECTANGLES a UNHELD a LONG-TOKENS a INHERITED a OVERLAPS
   a FONT$ {: bytes:str :} bytes 0 FONT:OPEN {: native:FONT:font :}
   [: bytes native a FONT-CASES ;] [: native FONT:CLOSE ;] finally ;
: RUN ( -- )
   48 CONFIG PROP-CONFIG:COUNT ! PROP:DEFAULT-SEED CONFIG PROP-CONFIG:SEED !
   CONFIG [: GENERATED? ;] PROP:CHECK TTRUE
   ARENA:NEW {: a:^ :} [: a RUN-IN ;] [: a ARENA:RELEASE ;] finally T-REPORT ;
RUN
;package
