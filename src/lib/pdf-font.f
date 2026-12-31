\ Page font resources, lazy resolution and exact declared simple-font
\ widths. ToUnicode maps glyph codes; WinAnsi is decoded by ENCODING.
\ Composite font metrics, font-specific encodings and other missing
\ representations are explicit unsupported cases, never guessed.
require src/lib/pdf.f
require src/lib/pdf-cmap.f
require src/lib/pdf-text.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/utf8-scalar.f

package PDF-FONT
private
STRUCTURE face OPAQUE DERIVE addr
   FIELD name str
   FIELD value str
   FIELD widths ^VEC:vector<r>
   FIELD first n
   FIELD missing r
   FIELD unicode ^PDF-CMAP:cmap
   FIELD ansi bool
   FIELD encoding ENCODING:encoding
   FIELD ready bool
;STRUCTURE
public
STRUCTURE fonts OPAQUE DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD index ^PDF:index
   FIELD faces ^VEC:vector<^face>
   FIELD cursor ^CURSOR:cursor
;STRUCTURE
private
: FIELD$ ( ^CURSOR:cursor str -- str )
   {: c:^ key:str :}
   c PDF:TOKEN drop s" <<" STR:= 0= if PDF:E-SYNTAX throw then
   s" " begin {: found:str :} c PDF:TOKEN drop {: name:str :}
      name s" >>" STR:= if found exit then
      name STR:LEN 0= if PDF:E-SYNTAX throw then
      c PDF:VALUE {: value:str :}
      name key PDF:NAME= if found STR:LEN 0<> if PDF:E-SYNTAX throw then value else found then
   again ;
: CURSOR ( ^fonts -- ^CURSOR:cursor ) FONTS-CURSOR @ ;
: LOOK ( str str ^fonts -- str )
   {: dict:str key:str f:^ :}
   dict STR:LEN 0= if s" " exit then
   f FONTS-INDEX @ dict f CURSOR PDF:RESOLVE f CURSOR key FIELD$ ;
: ADD ( str str ^fonts -- )
   {: name:str value:str f:^ :}
   f FONTS-FACES @ {: faces:^ :}
   faces VEC:COUNT 0 ?do faces i VEC:AT @ FACE-NAME @ name PDF:NAME= if PDF:E-SYNTAX throw then loop
   f FONTS-OWNER @ ARENA:ALLOCATOR [type] face ALLOC:NEW {: p:^ :}
   name p FACE-NAME ! value p FACE-VALUE ! false p FACE-READY ! NULL-PTR p FACE-UNICODE !
   NULL-PTR p FACE-WIDTHS ! p faces VEC:PUSH ! ;
public
: OPEN ( ^PDF:index ^PDF:page ^ARENA:arena -- ^fonts )
   {: ix:^ page:^ a:^ :} a ARENA:ALLOCATOR [type] fonts ALLOC:NEW {: f:^ :}
   a f FONTS-OWNER ! ix f FONTS-INDEX !
   a ARENA:ALLOCATOR 0 [type] ^face VEC:NEW f FONTS-FACES !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW f FONTS-CURSOR !
   page PDF-PAGE:RESOURCES @ s" /Font" f LOOK {: raw:str :}
   raw STR:LEN 0<> if ix raw f CURSOR PDF:RESOLVE f CURSOR [: f ADD ;] PDF:DICT-EACH then f ;
private
: WIDTHS ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /FirstChar" f LOOK {: first:str :}
   dict s" /LastChar" f LOOK {: last:str :}
   dict s" /Widths" f LOOK {: widths:str :}
   first STR:LEN 0= last STR:LEN 0= or widths STR:LEN 0= or if PDF:E-STREAM-FORM throw then
   first PDF:UNSIGNED {: lo:n :} last PDF:UNSIGNED {: hi:n :}
   lo hi > hi 255 > or if PDF:E-SYNTAX throw then
   lo p FACE-FIRST !
   f FONTS-OWNER @ ARENA:ALLOCATOR 0 [type] r VEC:NEW {: v:^ :}
   f FONTS-INDEX @ widths f CURSOR PDF:RESOLVE
   f CURSOR PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   begin f CURSOR PDF:TOKEN drop dup s" ]" STR:= 0= while
      PDF:REAL v VEC:PUSH !
      v VEC:COUNT hi lo - 1+ > if PDF:E-SYNTAX throw then
   repeat drop
   v VEC:COUNT hi lo - 1+ <> if PDF:E-SYNTAX throw then v p FACE-WIDTHS !
   dict s" /FontDescriptor" f LOOK s" /MissingWidth" f LOOK
   dup STR:LEN 0= if drop 0.0 else PDF:REAL then p FACE-MISSING ! ;
: LOAD ( ^face ^fonts -- )
   {: p:^ f:^ :} p FACE-READY @ if exit then
   p FACE-VALUE @ {: dict:str :} dict s" /Subtype" f LOOK {: subtype:str :}
   subtype s" /Type1" PDF:NAME= subtype s" /TrueType" PDF:NAME= or
   subtype s" /MMType1" PDF:NAME= or 0= if PDF:E-STREAM-FORM throw then
   dict p f WIDTHS
   dict s" /ToUnicode" f LOOK {: cmap:str :}
   cmap STR:LEN 0<> if
      f FONTS-INDEX @ cmap f CURSOR PDF:REF-OF f FONTS-OWNER @ PDF-CMAP:READ p FACE-UNICODE !
      false p FACE-ANSI !
   else
      dict s" /Encoding" f LOOK s" /WinAnsiEncoding" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
      s" windows-1252" ENCODING:LABEL MATCH option
         none OF PDF:E-STREAM-FORM throw ENDOF
         some OF p FACE-ENCODING ! ENDOF
      ;MATCH true p FACE-ANSI !
   then true p FACE-READY ! ;
: FONT-AT ( ^fonts n -- ^face )
   {: f:^ id:n :} id 0< id f FONTS-FACES @ VEC:COUNT >= or if PDF:E-REFERENCE throw then f FONTS-FACES @ id VEC:AT @ ;
public
\ Resolve a borrowed PDF name to a stable resource index. Unused entries
\ remain unopened. Thus repeated Tf never reparses font object dictionaries.
: RESOLVE ( str ^fonts -- n )
   {: name:str f:^ :}
   f FONTS-FACES @ VEC:COUNT 0 ?do
      f i FONT-AT {: p:^ :} name p FACE-NAME @ PDF:NAME= if p f LOAD i unloop exit then
   loop -1 ;
private
: WIDTH ( ^face n -- r )
   {: p:^ code:n :} code p FACE-FIRST @ - {: idx:n :}
   idx 0< idx p FACE-WIDTHS @ VEC:COUNT >= or if p FACE-MISSING @ else p FACE-WIDTHS @ idx VEC:AT @ then ;
\ PDF Reference Appendix D, Table D.1: the WinAnsi glyph names
\ at 160 and 173 are space and hyphen; unused high codes are bullets.
: ANSI+ ( str ^face ^VEC:vector<u8> -- )
   {: raw:str p:^ out:^ :} raw STR:DATA c@ {: code:n :}
   code 32 < if PDF:E-REFERENCE throw then
   code 160 = if 32 out UTF8:APPEND-SCALAR exit then
   code 173 = if 45 out UTF8:APPEND-SCALAR exit then
   code 127 = code 129 = or code 141 = or code 143 = or code 144 = or code 157 = or
   if $2022 out UTF8:APPEND-SCALAR exit then
   raw p FACE-ENCODING @ out ENCODING:DECODE ;
: GLYPH ( ^face str n ^VEC:vector<u8> -- )
   {: p:^ raw:str i:n out:^ :}
   p FACE-ANSI @ if raw i 1 STR:SLICE p out ANSI+ exit then
   p FACE-UNICODE @ raw i out PDF-CMAP:NEXT i 1+ <> if PDF:E-STREAM-FORM throw then ;
public
\ Append each decoded glyph's Unicode and supply its exact horizontal
\ advance before Tz. Word spacing is by source code 32, not decoded text.
: SHOW+ ( str ^PDF-TEXT:text-state ^fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ f:^ out:^ :}
   f g PDF--TEXT-TEXT--STATE:FONT @ FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   0.0 raw STR:LEN 0 ?do {: total:r :}
      p raw i out GLYPH
      raw STR:DATA i + c@ {: code:n :}
      p code WIDTH 1000.0 f/ g PDF--TEXT-TEXT--STATE:SIZE @ f*
      g PDF--TEXT-TEXT--STATE:CHAR-SPACE @ f+
      code 32 = if g PDF--TEXT-TEXT--STATE:WORD-SPACE @ f+ then total f+
   loop ;
;package
