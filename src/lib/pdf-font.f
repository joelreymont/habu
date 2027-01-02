\ Page font resources, lazy resolution and exact declared simple-font
\ widths. A code's text is the first that names one (ISO 32000-2 9.10.2): its
\ ToUnicode, its encoding with Differences and, which that clause leaves open,
\ the font program's own Unicode cmap and glyph names.
\ Embedded horizontal CMaps and Identity-H keep declared CID widths.
\ The font gives a code its length: one byte in a simple font, two under
\ Identity-H, else what the Encoding CMap says. A code nothing names has empty
\ text: a letter that is shown and could not be read.
\ A font the file does not hold is drawn with a stand-in, each letter at the
\ width the file states.
\ Unsupported encodings and other missing representations are explicit errors.
require src/lib/pdf.f
require src/lib/pdf-cmap.f
require src/lib/pdf-type3.f
require src/lib/pdf-sfnt.f
require src/lib/pdf-encoding.f
require src/lib/pdf-font/stand-in.f
require src/lib/glyph-names.f
require src/lib/pdf-text.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/utf8-scalar.f
require src/lib/sort.f
require src/lib/font.f
require src/lib/map.f
require src/lib/map-core.f
require src/lib/fmath.f
require src/lib/fs.f
require src/lib/spool.f
require src/lib/fd.f
require src/lib/le.f
require src/lib/be.f
require src/lib/span.f
require src/lib/task.f

package PDF-FONT
private
EXPORT PDF-TEXT:PLACE
EXPORT PDF-TEXT:FIND
EXPORT PDF-TEXT:KEEP
EXPORT PDF-TEXT:SCOPE
EXPORT PDF-TEXT:NAMED
EXPORT PDF:LAYOUT
EXPORT PDF-SFNT:LETTER-OF
EXPORT PDF-CMAP:BLANK?
STRUCTURE width-range OPAQUE DERIVE addr
   FIELD low n
   FIELD high n
   FIELD value r
   FIELD list ^VEC:vector<r>
;STRUCTURE
STRUCTURE standard-face DERIVE addr
   FIELD file str
   FIELD native FONT:font
   FIELD gids str
   FIELD ansi-gids str
   FIELD mac-gids str
   FIELD widths ^VEC:vector<r>
   FIELD ansi-widths ^VEC:vector<r>
   FIELD mac-widths ^VEC:vector<r>
;STRUCTURE
STRUCTURE difference DERIVE addr
   FIELD name str
   FIELD text str
;STRUCTURE
STRUCTURE face OPAQUE DERIVE addr
   FIELD value str
   FIELD base-name str
   FIELD standard-file str
   FIELD standard n
   FIELD standard-encoding n
   FIELD stand-in bool
   FIELD differences ^VEC:vector<difference>
   FIELD difference-index ^VEC:vector<u16>
   FIELD base-encoding str
   FIELD encoding-dict bool
   FIELD ascent r
   FIELD descent r
   FIELD metrics bool
   FIELD widths ^VEC:vector<r>
   FIELD first n
   FIELD missing r
   FIELD unicode ^PDF-CMAP:cmap
   FIELD cid-cmap ^PDF-CMAP:cmap
   FIELD winansi bool
   FIELD encoding ENCODING:encoding
   FIELD encoding-read bool
   FIELD ready bool
   FIELD composite bool
   FIELD simple bool
   FIELD symbolic bool
   FIELD cid-widths ^VEC:vector<^width-range>
   FIELD font-file str
   FIELD program str
   FIELD letters option<str>
   FIELD postscript n
   FIELD builtin bool
   FIELD builtin-texts ^VEC:vector<str>
   FIELD cid-map str
   FIELD cid-gids ^VEC:vector<n>
   FIELD glyph-count n
   FIELD cid-presence ^VEC:vector<u8>
   FIELD gids str
   FIELD native option<FONT:font>
   FIELD charprocs str
   FIELD type3 ^VEC:vector<^PDF-TYPE3:glyph>
;STRUCTURE
\ Whom a stand-in's outline goes to, and how much its letter is widened.
STRUCTURE fit DERIVE addr
   FIELD scale r
   FIELD sink [ r r r r r r FONT:outline-op ^u8 -- ]
   FIELD context ^u8
;STRUCTURE
public
STRUCTURE fonts OPAQUE DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD index ^PDF:index
   FIELD faces ^VEC:vector<^face>
   FIELD standard ^VEC:vector<standard-face>
   FIELD resources str
   FIELD names ^n
   FIELD row n
   FIELD places ^n
   FIELD maps ^VEC:vector<^n>
   FIELD rows ^VEC:vector<str>
   FIELD bound ^VEC:vector<n>
   FIELD face-map ^n
   FIELD cursor ^CURSOR:cursor
   FIELD glyph ^VEC:vector<u8>
   FIELD carry ^VEC:vector<u8>
   FIELD joined ^VEC:vector<u8>
   FIELD carry-show n
   FIELD carry-font n
   FIELD held ^ARENA:arena
   FIELD type3-work ^ARENA:arena
   FIELD fit ^fit
   FIELD letter ^VEC:vector<u8>
;STRUCTURE
private
CAST: >FONTS ( ^u8 -- ^fonts )
CAST: >SLOT ( ^u8 -- ^option<FONT:font> )
CAST: >FIT ( ^u8 -- ^fit )
\ What these fonts hold open until CLOSE or the owner's end: native fonts, their
\ decoded programs and the work of Type 3 glyphs. No child of the owner, whose
\ CUT would leave it.
: HELD ( ^fonts -- ^ARENA:arena )
   {: f:^ :} f FONTS-HELD @ dup NULL-PTR = if drop ARENA:NEW dup f FONTS-HELD ! then ;
: DISPOSE ( ^u8 -- ) >FONTS FONTS-HELD @ ARENA:RELEASE ;
: SHUT ( ^u8 -- )
   >SLOT @ MATCH option none OF ENDOF some OF FONT:CLOSE ENDOF ;MATCH ;
\ A place for a font, closed when HELD is cut or ends. Made before the font
\ opens, so no throw between the two leaves it open.
: SLOT ( ^fonts -- ^option<FONT:font> )
   HELD [type] option<FONT:font> width>n [: SHUT ;] ARENA:ALLOC-DISPOSE drop >SLOT
   OPTION:NONE over ! ;
: CURSOR ( ^fonts -- ^CURSOR:cursor ) FONTS-CURSOR @ ;
: LOOK ( str str ^fonts -- str )
   {: dict:str key:str f:^ :}
   f FONTS-INDEX @ dict key f CURSOR PDF:MEMBER ;
\ RAW is a value's exact spelling: one that does not end in R is direct.
: RESOLVED ( str ^fonts -- str )
   {: raw:str f:^ :} raw STR:LEN 0= if raw exit then
   raw STR:DATA raw STR:LEN 1- + c@ 82 <> if raw exit then
   f FONTS-INDEX @ raw f CURSOR PDF:RESOLVE f CURSOR PDF:VALUE ;
\ LOOK answers a member as written, for a stream's reference; VALUE answers
\ what it stands for.
: VALUE ( str str ^fonts -- str ) {: f:^ :} f LOOK f RESOLVED ;
\ The next element of the array the fonts' cursor is in.
: ELEMENT ( ^fonts -- str ) {: f:^ :} f FONTS-INDEX @ f CURSOR PDF:ELEMENT ;
: MAP-ID ( ^n str -- n )
   {: map:^ key:str :}
   map NULL-PTR = if -1 exit then
   map key MAP:GET MATCH option none OF -1 ENDOF some OF ENDOF ;MATCH ;
: SAME-SOURCE? ( str str -- bool )
   {: a:str b:str :} a STR:DATA b STR:DATA = a STR:LEN b STR:LEN = and ;
\ The names of the Font dictionary; the last Resources asked for are kept.
: FONT-NAMES ( str ^fonts -- ^n )
   {: raw:str f:^ :}
   f FONTS-NAMES @ dup NULL-PTR <> if f FONTS-RESOURCES @ raw SAME-SOURCE? if exit then then drop
   f FONTS-INDEX @ raw s" /Font" f CURSOR
   f FONTS-PLACES f FONTS-MAPS @ f FONTS-ROWS @ f FONTS-GLYPH @ SCOPE {: names:^ :}
   s" " names f FONTS-GLYPH @ NAMED 0 >= if PDF:E-SYNTAX throw then
   raw f FONTS-RESOURCES ! names f FONTS-NAMES ! -1 f FONTS-ROW ! names ;
: VALUE-FACE ( str ^fonts -- n )
   {: value:str f:^ :}
   f FONTS-FACE-MAP @ value MAP-ID {: known:n :}
   known 0 >= if known exit then
   f FONTS-OWNER @ ARENA:ALLOCATOR {: al:^ :}
   al [type] face ALLOC:NEW {: p:^ :}
   value p FACE-VALUE ! false p FACE-READY ! false p FACE-SIMPLE ! NULL-PTR p FACE-UNICODE !
   NULL-PTR p FACE-CID-CMAP !
   NULL-PTR p FACE-CID-PRESENCE !
   NULL-PTR p FACE-WIDTHS ! s" " p FACE-FONT-FILE ! s" " p FACE-CID-MAP ! s" " p FACE-PROGRAM ! OPTION:NONE p FACE-LETTERS !
   s" " p FACE-GIDS ! OPTION:NONE p FACE-NATIVE !
   f FONTS-FACES @ {: faces:^ :} faces VEC:COUNT {: id:n :}
   f FONTS-FACE-MAP al MAP:ROOM id f FONTS-FACE-MAP @ value MAP:SET
   p faces VEC:PUSH ! id ;
\ A font's place finds its face, so its dictionary is read once; two places
\ holding one text share a face.
: FACE-ID ( str ^fonts -- n )
   {: raw:str f:^ :}
   f FONTS-GLYPH @ {: buf:^ :}
   f FONTS-INDEX @ raw f CURSOR PLACE {: at:n :}
   at s" /Face" f FONTS-PLACES @ buf FIND dup 0 >= if exit then drop
   f CURSOR PDF:VALUE f VALUE-FACE
   dup at s" /Face" f FONTS-PLACES buf f FONTS-OWNER @ ARENA:ALLOCATOR KEEP ;
public
\ The owner may span all pages of one document. The resource name is page
\ scoped, but a selected indirect font's dictionary and immutable face
\ are shared across pages and Form XObjects. The index outlives the owner.
: OPEN ( ^PDF:index ^PDF:page ^ARENA:arena -- ^fonts )
   {: ix:^ page:^ a:^ :} a [type] fonts width>n [: DISPOSE ;] ARENA:ALLOC-DISPOSE drop >FONTS {: f:^ :}
   a f FONTS-OWNER ! ix f FONTS-INDEX !
   a ARENA:ALLOCATOR 0 [type] ^face VEC:NEW f FONTS-FACES !
   a ARENA:ALLOCATOR 0 [type] standard-face VEC:NEW f FONTS-STANDARD !
   a ARENA:ALLOCATOR 0 [type] str VEC:NEW f FONTS-ROWS !
   a ARENA:ALLOCATOR 0 [type] n VEC:NEW f FONTS-BOUND !
   s" " f FONTS-RESOURCES ! NULL-PTR f FONTS-NAMES ! NULL-PTR f FONTS-PLACES !
   a ARENA:ALLOCATOR 0 [type] ^n VEC:NEW f FONTS-MAPS !
   NULL-PTR f FONTS-FACE-MAP !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW f FONTS-CURSOR !
   a ARENA:ALLOCATOR VEC:NEW-BYTES f FONTS-GLYPH !
   a ARENA:ALLOCATOR VEC:NEW-BYTES f FONTS-CARRY !
   a ARENA:ALLOCATOR VEC:NEW-BYTES f FONTS-JOINED !
   a ARENA:ALLOCATOR VEC:NEW-BYTES f FONTS-LETTER !
   a ARENA:ALLOCATOR [type] fit ALLOC:NEW f FONTS-FIT !
   page PDF-PAGE:RESOURCES @ f FONT-NAMES drop f ;
private
: METRICS! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   false p FACE-METRICS ! 0.0 p FACE-ASCENT ! 0.0 p FACE-DESCENT !
   dict s" /FontDescriptor" f LOOK {: descriptor:str :}
   descriptor STR:LEN 0= if exit then
   descriptor s" /Ascent" f VALUE {: up:str :}
   descriptor s" /Descent" f VALUE {: down:str :}
   up STR:LEN 0= down STR:LEN 0= or if exit then
   up PDF:REAL {: ascent:r :} down PDF:REAL {: descent:r :}
   ascent descent f< if PDF:E-SYNTAX throw then
   ascent p FACE-ASCENT ! descent p FACE-DESCENT ! true p FACE-METRICS ! ;
\ The widths a font states agree with its program's (ISO 32000-2 9.2.4), so a
\ font that leaves out one of the three entries takes them all from there, by
\ ENSURE-WIDTHS: a width without its first code belongs to no letter. A Type 3
\ font has no program.
: WIDTHS ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /FirstChar" f VALUE {: first:str :}
   dict s" /LastChar" f VALUE {: last:str :}
   dict s" /Widths" f LOOK {: widths:str :}
   first STR:LEN 0= last STR:LEN 0= or widths STR:LEN 0= or if
      p FACE-STANDARD-FILE @ STR:LEN 0= p FACE-SIMPLE @ 0= and if PDF:E-STREAM-FORM throw then exit then
   first PDF:UNSIGNED {: lo:n :} last PDF:UNSIGNED {: hi:n :}
   lo hi > hi 255 > or if PDF:E-SYNTAX throw then
   lo p FACE-FIRST !
   f FONTS-OWNER @ ARENA:ALLOCATOR 0 [type] r VEC:NEW {: v:^ :}
   f FONTS-INDEX @ widths f CURSOR PDF:RESOLVE
   f CURSOR PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   begin f ELEMENT dup s" ]" STR:= 0= while
      PDF:REAL v VEC:PUSH !
      v VEC:COUNT hi lo - 1+ > if PDF:E-SYNTAX throw then
   repeat drop
   v VEC:COUNT hi lo - 1+ <> if PDF:E-SYNTAX throw then v p FACE-WIDTHS !
   dict s" /FontDescriptor" f LOOK s" /MissingWidth" f VALUE
   dup STR:LEN 0= if drop 0.0 else PDF:REAL then p FACE-MISSING ! ;
 : CID-ADD ( n n r ^VEC:vector<^width-range> ^ARENA:arena -- )
   {: lo:n hi:n w:r v:^ a:^ :}
   lo hi > hi 65535 > or if PDF:E-SYNTAX throw then
   a ARENA:ALLOCATOR [type] width-range ALLOC:NEW {: row:^ :}
   lo row WIDTH-RANGE-LOW ! hi row WIDTH-RANGE-HIGH ! w row WIDTH-RANGE-VALUE ! NULL-PTR row WIDTH-RANGE-LIST !
   row v VEC:PUSH ! ;
: CID-ARRAY ( ^PDF:index n ^CURSOR:cursor ^VEC:vector<^width-range> ^ARENA:arena -- )
   {: ix:^ lo:n c:^ v:^ a:^ :}
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   a ARENA:ALLOCATOR 0 [type] r VEC:NEW {: widths:^ :}
   begin ix c PDF:ELEMENT dup s" ]" STR:= 0= while
      PDF:REAL widths VEC:PUSH !
      widths VEC:COUNT lo + 65536 > if PDF:E-SYNTAX throw then
   repeat drop
   widths VEC:COUNT dup 0= if PDF:E-SYNTAX throw then lo + 1- {: hi:n :}
   lo hi 0.0 v a CID-ADD
   widths v v VEC:COUNT 1- VEC:AT @ WIDTH-RANGE-LIST ! ;
: CID-BEFORE? ( ^width-range ^width-range -- bool ) {: left:^ right:^ :} left WIDTH-RANGE-LOW @ right WIDTH-RANGE-LOW @ < ;
: SORT-WIDTHS ( ^VEC:vector<^width-range> -- )
   {: v:^ :} v 0 VEC:AT v VEC:COUNT [: CID-BEFORE? ;] SORT:HEAPIFY!
   v VEC:COUNT begin dup 1 > while {: left:n :}
      left 16383 and 0= if TASK:PAUSE then
      v 0 VEC:AT left [: CID-BEFORE? ;] SORT:HEAP-POP! drop left 1-
   repeat drop ;
\ What follows CID LO in W: an array of widths, or the last CID of a range and
\ its width. An array written in place is read where it lies.
: CID-ITEM ( n ^VEC:vector<^width-range> ^fonts -- )
   {: lo:n v:^ f:^ :}
   f FONTS-INDEX @ {: ix:^ :} f CURSOR {: c:^ :} f FONTS-OWNER @ {: a:^ :}
   c LAYOUT c CURSOR:PEEK 91 = if ix lo c v a CID-ARRAY exit then
   f ELEMENT {: item:str :}
   item s" [" STR:STARTS-WITH? if
      a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW {: inner:^ :}
      item inner CURSOR:INIT ix lo inner v a CID-ARRAY exit
   then
   lo item PDF:UNSIGNED f ELEMENT PDF:REAL v a CID-ADD ;
: CID-WIDTHS ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /DW" f VALUE dup STR:LEN 0= if drop 1000.0 else PDF:REAL then p FACE-MISSING !
   f FONTS-OWNER @ {: a:^ :}
   a ARENA:ALLOCATOR 0 [type] ^width-range VEC:NEW {: v:^ :} v p FACE-CID-WIDTHS !
   dict s" /W" f LOOK {: raw:str :} raw STR:LEN 0= if exit then
   f FONTS-INDEX @ raw f CURSOR PDF:RESOLVE
   f CURSOR {: c:^ :}
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   begin f ELEMENT dup s" ]" STR:= 0= while PDF:UNSIGNED v f CID-ITEM repeat drop
   v VEC:COUNT {: n:n :}
   n 2 < if exit then
   v SORT-WIDTHS
   n 1 ?do v i 1- VEC:AT @ WIDTH-RANGE-HIGH @ v i VEC:AT @ WIDTH-RANGE-LOW @ >= if PDF:E-SYNTAX throw then loop ;
: CID-ENCODING ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /Encoding" f LOOK {: raw:str :} raw f RESOLVED {: enc:str :}
   enc s" /Identity-H" PDF:NAME= if exit then
   enc STR:LEN 0= if PDF:E-STREAM-FORM throw then
   enc STR:DATA c@ 47 = if PDF:E-STREAM-FORM throw then
   enc s" /WMode" f VALUE dup STR:LEN 0<> if PDF:UNSIGNED 0<> if PDF:E-STREAM-FORM throw then else drop then
   f FONTS-INDEX @ raw f CURSOR PDF:REF-OF
   f FONTS-OWNER @ PDF-CMAP:READ-CID p FACE-CID-CMAP ! ;
\ Answers the descendant font.
: COMPOSITE ( str ^face ^fonts -- str )
   {: dict:str p:^ f:^ :}
   dict p f CID-ENCODING
   dict s" /DescendantFonts" f LOOK {: raw:str :}
   f FONTS-INDEX @ raw f CURSOR PDF:RESOLVE
   f CURSOR PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   \ Kept as written: each read of it follows a reference, and its W may be long.
   f CURSOR PDF:VALUE {: child:str :}
   f CURSOR PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then
   child s" /Subtype" f VALUE {: subtype:str :}
   subtype s" /CIDFontType0" PDF:NAME= subtype s" /CIDFontType2" PDF:NAME= or 0= if PDF:E-STREAM-FORM throw then
   child p f CID-WIDTHS child p f METRICS! true p FACE-COMPOSITE !
   subtype s" /CIDFontType2" PDF:NAME= if
      child s" /FontDescriptor" f LOOK {: descriptor:str :}
      descriptor STR:LEN 0<> if descriptor s" /FontFile2" f LOOK p FACE-FONT-FILE ! then
      child s" /CIDToGIDMap" f LOOK p FACE-CID-MAP !
   else
      child s" /FontDescriptor" f LOOK {: descriptor:str :}
      descriptor s" /FontFile3" f LOOK {: cff:str :}
      cff STR:LEN 0<> if cff s" /Subtype" f VALUE {: form:str :}
         form s" /CIDFontType0C" PDF:NAME= if cff p FACE-FONT-FILE ! 3 p FACE-POSTSCRIPT !
         else form s" /OpenType" PDF:NAME= if cff p FACE-FONT-FILE ! 4 p FACE-POSTSCRIPT ! then then
      then
   then child ;
: CID-WIDTH ( ^face n -- r )
   {: p:^ code:n :} p FACE-CID-WIDTHS @ {: v:^ :}
   0 v VEC:COUNT begin 2dup < while {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :} v mid VEC:AT @ {: row:^ :}
      code row WIDTH-RANGE-LOW @ < if lo mid
      else code row WIDTH-RANGE-HIGH @ > if mid 1+ hi else
         row WIDTH-RANGE-LIST @ dup NULL-PTR = if drop row WIDTH-RANGE-VALUE @
         else code row WIDTH-RANGE-LOW @ - VEC:AT @ then exit then then
   repeat 2drop p FACE-MISSING @ ;
: WIDTH ( ^face n -- r )
   {: p:^ code:n :} p FACE-COMPOSITE @ if p code CID-WIDTH exit then
   code p FACE-FIRST @ - {: idx:n :}
   idx 0< idx p FACE-WIDTHS @ VEC:COUNT >= or if p FACE-MISSING @ else p FACE-WIDTHS @ idx VEC:AT @ then ;
: DIFFERENCE ( ^face n -- ^difference )
   {: p:^ code:n :} p FACE-DIFFERENCES @ {: entries:^ :}
   entries NULL-PTR = if NULL-PTR exit then
   p FACE-DIFFERENCE-INDEX @ code VEC:AT @ dup 0= if drop NULL-PTR else 1- entries swap VEC:AT then ;
: DIFF-NAME ( ^face n -- str )
   DIFFERENCE dup NULL-PTR = if drop s" " else DIFFERENCE-NAME @ then ;
: DIFF-TEXT ( ^face n -- str )
   DIFFERENCE dup NULL-PTR = if drop s" " else DIFFERENCE-TEXT @ then ;
: DIFF+ ( str n ^face -- )
   {: raw:str code:n p:^ :}
   code 0< code 255 > or if PDF:E-SYNTAX throw then
   p FACE-DIFFERENCE-INDEX @ code VEC:AT {: slot:^ :}
   p FACE-DIFFERENCES @ {: entries:^ :}
   slot @ dup 0= if drop
      raw s" " DIFFERENCE-MAKE entries VEC:PUSH ! entries VEC:COUNT >U16 slot !
   else 1- entries swap VEC:AT DIFFERENCE-NAME raw swap ! then ;
: FINISH-DIFF ( ^difference ^VEC:vector<u8> ^ARENA:arena bool -- )
   {: entry:^ scratch:^ owner:^ dingbat:bool :} entry DIFFERENCE-NAME @ {: raw:str :}
   scratch 0 VEC:RESIZE-N raw 1 raw STR:LEN 1- STR:SLICE scratch PDF:NAME+
   scratch VEC:BYTES dup STR:LEN 0= if PDF:E-SYNTAX throw then owner ARENA:COPY {: name:str :}
   name entry DIFFERENCE-NAME ! scratch 0 VEC:RESIZE-N
   name scratch dingbat if GLYPH-NAMES:DINGBATS+ else GLYPH-NAMES:APPEND then if scratch VEC:BYTES owner ARENA:COPY else s" " then entry DIFFERENCE-TEXT ! ;
: DIFFS ( str ^face ^fonts -- )
   {: raw:str p:^ f:^ :}
   raw STR:LEN 0= if exit then
   f FONTS-OWNER @ {: owner:^ :}
   owner ARENA:ALLOCATOR 0 [type] difference VEC:NEW p FACE-DIFFERENCES !
   owner ARENA:ALLOCATOR 256 [type] u16 VEC:NEW-N p FACE-DIFFERENCE-INDEX !
   f CURSOR {: c:^ :} f FONTS-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   -1 begin f ELEMENT dup s" ]" STR:= 0= while {: code:n item:str :}
      item STR:DATA c@ 47 = if item code p DIFF+ code 1+
      else item PDF:UNSIGNED dup 255 > if PDF:E-SYNTAX throw then then
   repeat 2drop ;
: FINISH-DIFFS ( ^face ^VEC:vector<u8> ^ARENA:arena -- )
   {: p:^ scratch:^ owner:^ :} p FACE-DIFFERENCES @ {: entries:^ :}
   entries NULL-PTR = if exit then
   entries VEC:COUNT 0 ?do entries i VEC:AT scratch owner p FACE-STANDARD-ENCODING @ 3 = FINISH-DIFF loop ;
: ENCODING! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /Encoding" f VALUE {: value:str :} value STR:LEN 0= if s" " p FACE-BASE-ENCODING ! exit then
   value STR:DATA c@ 47 = if value p FACE-BASE-ENCODING ! exit then
   true p FACE-ENCODING-DICT !
   value s" /BaseEncoding" f VALUE p FACE-BASE-ENCODING !
   value s" /Differences" f LOOK p f DIFFS ;
: WINANSI! ( ^face -- )
   {: p:^ :}
   s" windows-1252" ENCODING:LABEL MATCH option
      none OF PDF:E-STREAM-FORM throw ENDOF
      some OF p FACE-ENCODING ! true p FACE-WINANSI ! ENDOF
   ;MATCH ;
: TYPE3! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   f CURSOR {: c:^ :}
   f FONTS-INDEX @ dict s" /FontMatrix" f LOOK c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   f ELEMENT PDF:REAL s" 0.001" PDF:REAL f= f ELEMENT PDF:REAL 0.0 f= and
   f ELEMENT PDF:REAL 0.0 f= and f ELEMENT PDF:REAL s" 0.001" PDF:REAL f= and
   f ELEMENT PDF:REAL 0.0 f= and f ELEMENT PDF:REAL 0.0 f= and
   c PDF:TOKEN drop s" ]" STR:= and 0= if PDF:E-STREAM-FORM throw then
   f FONTS-INDEX @ dict s" /FontBBox" f LOOK c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   f ELEMENT PDF:REAL {: x0:r :} f ELEMENT PDF:REAL {: y0:r :}
   f ELEMENT PDF:REAL {: x1:r :} f ELEMENT PDF:REAL {: y1:r :}
   c PDF:TOKEN drop s" ]" STR:= 0= x0 x1 f> or y0 y1 f> or if PDF:E-SYNTAX throw then
   dict s" /CharProcs" f LOOK {: chars:str :} chars STR:LEN 0= if PDF:E-SYNTAX throw then
   chars p FACE-CHARPROCS !
   dict p f ENCODING! p FACE-BASE-ENCODING @ {: base:str :}
   base STR:LEN 0= if p FACE-DIFFERENCES @ NULL-PTR = if PDF:E-STREAM-FORM throw then
   else base s" /StandardEncoding" PDF:NAME= if 1 p FACE-STANDARD-ENCODING !
   else base s" /MacRomanEncoding" PDF:NAME= if 4 p FACE-STANDARD-ENCODING !
   else base s" /WinAnsiEncoding" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then p WINANSI! then then then
   dict p f WIDTHS
   f FONTS-OWNER @ ARENA:ALLOCATOR 256 [type] ^PDF-TYPE3:glyph VEC:NEW-N p FACE-TYPE3 !
   p FACE-BASE-NAME @ STR:LEN 0= if dict s" /Name" f LOOK p FACE-BASE-NAME ! then ;
\ PDF's fourteen standard faces use these metric-compatible
\ URW Base35 files, each by its exact name.
: STANDARD-FILE ( str -- str )
   {: name:str :}
   name s" /Helvetica" PDF:NAME= if s" NimbusSans-Regular.otf" exit then
   name s" /Helvetica-Bold" PDF:NAME= if s" NimbusSans-Bold.otf" exit then
   name s" /Helvetica-Oblique" PDF:NAME= if s" NimbusSans-Italic.otf" exit then
   name s" /Helvetica-BoldOblique" PDF:NAME= if s" NimbusSans-BoldItalic.otf" exit then
   name s" /Times-Roman" PDF:NAME= if s" NimbusRoman-Regular.otf" exit then
   name s" /Times-Bold" PDF:NAME= if s" NimbusRoman-Bold.otf" exit then
   name s" /Times-Italic" PDF:NAME= if s" NimbusRoman-Italic.otf" exit then
   name s" /Times-BoldItalic" PDF:NAME= if s" NimbusRoman-BoldItalic.otf" exit then
   name s" /Courier" PDF:NAME= if s" NimbusMonoPS-Regular.otf" exit then
   name s" /Courier-Bold" PDF:NAME= if s" NimbusMonoPS-Bold.otf" exit then
   name s" /Courier-Oblique" PDF:NAME= if s" NimbusMonoPS-Italic.otf" exit then
   name s" /Courier-BoldOblique" PDF:NAME= if s" NimbusMonoPS-BoldItalic.otf" exit then
   name s" /Symbol" PDF:NAME= if s" StandardSymbolsPS.otf" exit then
   name s" /ZapfDingbats" PDF:NAME= if s" D050000L.otf" exit then s" " ;
: EMBEDDED? ( str ^fonts -- bool )
   {: descriptor:str f:^ :}
   descriptor s" /FontFile" f LOOK STR:LEN 0<>
   descriptor s" /FontFile2" f LOOK STR:LEN 0<> or
   descriptor s" /FontFile3" f LOOK STR:LEN 0<> or ;
: STANDARD! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :} p FACE-BASE-NAME @ STANDARD-FILE {: file:str :}
   file STR:LEN 0= if exit then
   dict s" /FontDescriptor" f LOOK f EMBEDDED? if exit then
   p FACE-BASE-ENCODING @ {: encoding:str :}
   p FACE-BASE-NAME @ s" /Symbol" PDF:NAME= if
      encoding STR:LEN 0= encoding s" /SymbolEncoding" PDF:NAME= or 0= if exit then
      2 p FACE-STANDARD-ENCODING !
   else p FACE-BASE-NAME @ s" /ZapfDingbats" PDF:NAME= if
      encoding STR:LEN 0= encoding s" /ZapfDingbatsEncoding" PDF:NAME= or 0= if exit then
      3 p FACE-STANDARD-ENCODING !
   else encoding STR:LEN 0= encoding s" /StandardEncoding" PDF:NAME= or if
      1 p FACE-STANDARD-ENCODING !
   else encoding s" /MacRomanEncoding" PDF:NAME= if 4 p FACE-STANDARD-ENCODING !
   else encoding s" /WinAnsiEncoding" PDF:NAME= 0= if exit then p WINANSI! then then then then
   file p FACE-STANDARD-FILE ! true p FACE-SIMPLE ! ;
\ The standard-encoding of a font that is not held and whose codes get no
\ letters from an encoding named here.
5 constant NO-BASE
: FLAGS ( str ^fonts -- n )
   {: descriptor:str f:^ :}
   descriptor s" /Flags" f VALUE dup STR:LEN 0= if drop 0 else PDF:UNSIGNED then ;
\ The font's own encoding is known for Symbol and ZapfDingbats alone. Any other
\ symbolic TrueType font's Encoding is not its codes' (9.6.5.4), save where the
\ name shows that the font is one of letters.
: STAND-IN-BASE! ( str str n ^face -- )
   {: name:str file:str flags:n p:^ :}
   p FACE-BASE-ENCODING @ {: base:str :}
   p FACE-SYMBOLIC @ base STR:LEN 0= or {: own:bool :}
   own file s" StandardSymbolsPS.otf" STR:= and if 2 p FACE-STANDARD-ENCODING ! exit then
   own file s" D050000L.otf" STR:= and if 3 p FACE-STANDARD-ENCODING ! exit then
   p FACE-SYMBOLIC @ name STAND-IN:LATIN? 0= and if NO-BASE p FACE-STANDARD-ENCODING ! exit then
   base s" /WinAnsiEncoding" PDF:NAME= if p WINANSI! exit then
   base s" /MacRomanEncoding" PDF:NAME= if 4 p FACE-STANDARD-ENCODING ! exit then
   base s" /StandardEncoding" PDF:NAME= base STR:LEN 0= flags 4 and 0= and or
   if 1 else NO-BASE then p FACE-STANDARD-ENCODING ! ;
\ A simple font neither held nor one of the fourteen.
: STAND-IN! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /FontDescriptor" f LOOK {: descriptor:str :}
   p FACE-STANDARD-FILE @ STR:LEN 0<> descriptor f EMBEDDED? or if exit then
   descriptor f FLAGS {: flags:n :}
   p FACE-BASE-NAME @ f FONTS-LETTER @ STAND-IN:LETTERS {: name:str :}
   name flags STAND-IN:FILE {: file:str :} file STR:LEN 0= if exit then
   p FACE-SYMBOLIC @ if dict p f ENCODING! then
   name file flags p STAND-IN-BASE!
   false p FACE-SYMBOLIC ! file p FACE-STANDARD-FILE !
   true p FACE-SIMPLE ! true p FACE-STAND-IN ! ;
\ A composite font not held has its letters from its ToUnicode: a CID of an
\ Identity ordering numbers the glyphs of a font that is not there (9.7.4.2).
\ One whose Encoding is a CMap of the file is refused where it is drawn.
: COMPOSITE-STAND-IN! ( str ^face ^fonts -- )
   {: child:str p:^ f:^ :}
   child s" /FontDescriptor" f LOOK {: descriptor:str :}
   p FACE-CID-CMAP @ NULL-PTR <> descriptor f EMBEDDED? or if exit then
   p FACE-BASE-NAME @ f FONTS-LETTER @ STAND-IN:LETTERS descriptor f FLAGS STAND-IN:FILE
   dup STR:LEN 0<> p FACE-STAND-IN ! p FACE-STANDARD-FILE ! ;
: STANDARD-SCALAR ( ^face n -- n )
   {: p:^ code:n :}
   p FACE-STANDARD-ENCODING @ case
      1 of code PDF-ENCODING:STANDARD endof
      2 of code PDF-ENCODING:SYMBOL endof
      3 of code PDF-ENCODING:DINGBATS endof
      NO-BASE of -1 endof
      4 of code PDF-ENCODING:MACROMAN dup 0< p FACE-ENCODING-DICT @ and p FACE-FONT-FILE @ STR:LEN 0<> and p FACE-POSTSCRIPT @ 0= and if drop code PDF-ENCODING:STANDARD then endof
      PDF:E-STREAM-FORM throw
   endcase ;
: SIMPLE-FILE! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :}
   dict s" /FontDescriptor" f LOOK {: descriptor:str :}
   descriptor s" /Flags" f VALUE {: flags:str :}
   flags STR:LEN 0= if dict p f ENCODING! exit then
   flags PDF:UNSIGNED {: mask:n :}
   mask 36 and 36 = if PDF:E-SYNTAX throw then
   mask 4 and 0<> if true p FACE-SYMBOLIC !
   else dict p f ENCODING! then
   descriptor s" /FontFile2" f LOOK {: file:str :} file STR:LEN 0= if exit then
   p FACE-SYMBOLIC @ if true p FACE-SIMPLE ! file p FACE-FONT-FILE ! exit then
   p FACE-BASE-ENCODING @ {: base:str :}
   base STR:LEN 0= mask 32 and 0= and p FACE-DIFFERENCES @ NULL-PTR = and if
      true p FACE-SYMBOLIC ! true p FACE-SIMPLE ! file p FACE-FONT-FILE ! exit
   then
   base s" /WinAnsiEncoding" PDF:NAME= if p WINANSI!
   else base s" /MacRomanEncoding" PDF:NAME= if 4 p FACE-STANDARD-ENCODING !
   else base STR:LEN 0= base s" /StandardEncoding" PDF:NAME= or mask 32 and 0<> and if 1 p FACE-STANDARD-ENCODING !
   else exit then then then
   true p FACE-SIMPLE ! file p FACE-FONT-FILE ! ;
: POSTSCRIPT! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :} dict s" /FontDescriptor" f LOOK {: descriptor:str :}
   descriptor s" /FontFile" f LOOK {: type1:str :}
   descriptor s" /FontFile3" f LOOK {: cff:str :}
   type1 STR:LEN 0<> cff STR:LEN 0<> and if PDF:E-SYNTAX throw then
   type1 STR:LEN 0<> if type1 1
   else cff STR:LEN 0= if dict p f STANDARD! exit then
      cff s" /Subtype" f VALUE s" /Type1C" PDF:NAME= 0= if exit then
      cff 2
   then {: file:str kind:n :}
   p FACE-BASE-ENCODING @ {: base:str :}
   base s" /WinAnsiEncoding" PDF:NAME= if p WINANSI!
   else base s" /MacRomanEncoding" PDF:NAME= if 4 p FACE-STANDARD-ENCODING !
   else base s" /StandardEncoding" PDF:NAME= if 1 p FACE-STANDARD-ENCODING !
   else base STR:LEN 0= if true p FACE-BUILTIN ! else exit then then then then
   file p FACE-FONT-FILE ! kind p FACE-POSTSCRIPT ! true p FACE-SIMPLE ! ;
\ A ToUnicode is a stream (ISO 32000-2 Table 109). A name, as /Identity-H, or
\ another object there, and a map that names no code, are as none.
: UNICODE! ( str ^face ^fonts -- )
   {: dict:str p:^ f:^ :} dict s" /ToUnicode" f LOOK {: raw:str :}
   raw STR:LEN 0= if exit then raw STR:DATA raw STR:LEN 1- + c@ 82 <> if exit then
   raw f RESOLVED dup STR:LEN 2 < if drop exit then 0 2 STR:SLICE s" <<" STR:= 0= if exit then
   f FONTS-INDEX @ raw f CURSOR PDF:REF-OF f FONTS-OWNER @ PDF-CMAP:READ {: map:^ :}
   map BLANK? 0= if map p FACE-UNICODE ! then ;
: LOAD ( ^face ^fonts -- )
   {: p:^ f:^ :} p FACE-READY @ if exit then
   p FACE-VALUE @ {: dict:str :} dict s" /Subtype" f VALUE {: subtype:str :}
   dict s" /BaseFont" f VALUE p FACE-BASE-NAME !
   false p FACE-COMPOSITE !
   subtype s" /Type0" PDF:NAME= if dict p f COMPOSITE p f COMPOSITE-STAND-IN!
   else subtype s" /Type3" PDF:NAME= if dict p f TYPE3!
   else
      subtype s" /Type1" PDF:NAME= subtype s" /TrueType" PDF:NAME= or
      subtype s" /MMType1" PDF:NAME= or 0= if PDF:E-STREAM-FORM throw then
      subtype s" /TrueType" PDF:NAME= if dict p f SIMPLE-FILE!
      else dict p f ENCODING! subtype s" /Type1" PDF:NAME= if dict p f POSTSCRIPT! then then
      dict p f STAND-IN!
      dict p f WIDTHS dict p f METRICS! then then

   p f FONTS-GLYPH @ f FONTS-OWNER @ FINISH-DIFFS
   dict p f UNICODE! true p FACE-READY ! ;
: FONT-AT ( ^fonts n -- ^face )
   {: f:^ id:n :} id 0< id f FONTS-FACES @ VEC:COUNT >= or if PDF:E-REFERENCE throw then f FONTS-FACES @ id VEC:AT @ ;
\ The row of a font's value, or -1. The row of the last name, kept until the
\ scope changes, spares a repeat the map.
: FONT-ROW ( str str ^fonts -- n )
   {: name:str raw:str f:^ :}
   raw f FONT-NAMES {: names:^ :}
   f FONTS-ROW @ {: last:n :}
   last 0 > if f FONTS-ROWS @ last 1- VEC:AT @ name STR:= if last exit then then
   name names f FONTS-GLYPH @ NAMED dup f FONTS-ROW ! ;
\ The face of the font a row names, loaded when it is first asked for.
: BOUND-FACE ( n ^fonts -- n )
   {: at:n f:^ :}
   f FONTS-BOUND @ {: bound:^ :} f FONTS-ROWS @ {: rows:^ :}
   at bound VEC:COUNT >= if bound rows VEC:COUNT VEC:RESIZE-N then
   bound at VEC:AT {: slot:^ :}
   slot @ dup 0<> if 1- exit then drop
   rows at VEC:AT @ f FACE-ID {: id:n :}
   f id FONT-AT f LOAD id 1+ slot ! id ;
public
\ Resolve a borrowed PDF name to a stable resource index. Unused entries
\ remain unopened. Thus repeated Tf never reparses font object dictionaries.
: RESOLVE ( str str ^fonts -- n )
   {: name:str raw:str f:^ :}
   name raw f FONT-ROW dup 0< if exit then f BOUND-FACE ;
\ The exact source font name and declared vertical font metrics in
\ thousandths of an em. A false result means no metrics were declared;
\ zero is never substituted for a missing ascent or descent.
: METRICS ( ^fonts n -- str r r bool )
   FONT-AT {: p:^ :} p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p FACE-BASE-NAME @ p FACE-ASCENT @ p FACE-DESCENT @ p FACE-METRICS @ ;
private
: GIDS+ ( str ^VEC:vector<u8> -- )
   {: raw:str out:^ :}
   raw STR:LEN out VEC:COUNT + 131072 > if PDF:E-SYNTAX throw then
   raw out VEC:APPEND ;
: GID-MAP ( ^face ^fonts ^ARENA:arena -- )
   {: p:^ f:^ tmp:^ :}
   p FACE-CID-MAP @ {: mapping:str :}
   mapping STR:LEN 0= if exit then mapping f RESOLVED s" /Identity" PDF:NAME= if exit then
   tmp ARENA:ALLOCATOR VEC:NEW-BYTES {: bytes:^ :}
   f FONTS-INDEX @ mapping f CURSOR PDF:REF-OF
   [: bytes GIDS+ ;] PDF:STREAM-EACH drop
   bytes VEC:COUNT dup 0= swap 2 mod 0<> or if PDF:E-SYNTAX throw then
   bytes VEC:BYTES f FONTS-OWNER @ ARENA:COPY p FACE-GIDS ! ;
\ PDF Reference Appendix D, Table D.1: the WinAnsi glyph names
\ at 160 and 173 are space and hyphen; unused high codes are bullets.
: ANSI+ ( str ^face ^VEC:vector<u8> -- )
   {: raw:str p:^ out:^ :} raw STR:DATA c@ {: code:n :}
   code 32 < if exit then
   code 160 = if 32 out UTF8:APPEND-SCALAR exit then
   code 173 = if 45 out UTF8:APPEND-SCALAR exit then
   code 127 = code 129 = or code 141 = or code 143 = or code 144 = or code 157 = or
   if $2022 out UTF8:APPEND-SCALAR exit then
   raw p FACE-ENCODING @ out ENCODING:DECODE ;
: STANDARD-LIGATURE ( str -- str )
   {: name:str :}
   name s" f_i" STR:= if s" fi" exit then
   name s" f_l" STR:= if s" fl" exit then
   name s" f_f" STR:= if s" ff" exit then
   name s" f_f_i" STR:= if s" ffi" exit then
   name s" f_f_l" STR:= if s" ffl" exit then s" " ;
: ONE-SCALAR ( str -- n )
   {: raw:str :} raw STR:LEN 0= if -1 exit then
   raw 0 UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF {: value:n next:n :} next raw STR:LEN = if value else -1 then ENDOF
      raw-byte OF 2drop -1 ENDOF
   ;MATCH ;
\ The map entry of a code whose letter a stand-in lacks or nothing tells.
65534 constant UNDRAWN
\ The glyph of a text that is one character, or a ligature of two.
: LETTER-ID ( FONT:font str -- n )
   {: native:FONT:font text:str :}
   text s" fi" STR:= if $FB01 else text s" fl" STR:= if $FB02 else text ONE-SCALAR then then
   native swap FONT:GLYPH-ID 0= if drop UNDRAWN then ;
: NAMED-ID ( FONT:font ^face n -- n )
   {: native:FONT:font p:^ code:n :}
   p code DIFF-NAME {: name:str :}
   native name FONT:GLYPH-NAMED if exit then drop
   name STANDARD-LIGATURE dup STR:LEN 0<> if native swap FONT:GLYPH-NAMED if exit then drop else drop then
   p FACE-STAND-IN @ if native p code DIFF-TEXT LETTER-ID else 0 then ;
: ANSI-GID ( FONT:font str ^face ^VEC:vector<u8> -- n )
   {: native:FONT:font raw:str p:^ buf:^ :}
   raw STR:DATA c@ {: code:n :} p code DIFF-NAME STR:LEN 0<> if native p code NAMED-ID exit then
   p FACE-STANDARD-ENCODING @ NO-BASE = if UNDRAWN exit then
   code 32 < if 0 exit then
   p FACE-STANDARD-ENCODING @ dup 2 = swap 3 = or if native raw STR:DATA c@ FONT:GLYPH-ID drop exit then
   p FACE-STANDARD-ENCODING @ dup 1 = swap 4 = or if p raw STR:DATA c@ STANDARD-SCALAR dup 0< if drop 0 exit then
      native swap FONT:GLYPH-ID drop exit then
   buf 0 VEC:RESIZE-N raw p buf ANSI+
   buf VEC:BYTES 0 UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF drop native swap FONT:GLYPH-ID drop ENDOF
      raw-byte OF 2drop PDF:E-SYNTAX throw ENDOF
   ;MATCH ;
: SIMPLE-GIDS ( ^face ^fonts ^ARENA:arena FONT:font -- )
   {: p:^ f:^ tmp:^ native:FONT:font :}
   f FONTS-OWNER @ ARENA:ALLOCATOR 512 [type] u8 VEC:NEW-N {: map:^ :}
   tmp ARENA:ALLOCATOR 1 [type] u8 VEC:NEW-N {: raw:^ :}
   tmp ARENA:ALLOCATOR VEC:NEW-BYTES {: decoded:^ :}
   256 0 ?do
      i >U8 raw 0 VEC:AT c!
      native raw VEC:BYTES p decoded ANSI-GID {: gid:n :}
      gid 8 rshift >U8 map i 2 * VEC:AT c! gid 255 and >U8 map i 2 * 1+ VEC:AT c!
   loop map VEC:BYTES p FACE-GIDS ! ;
: STANDARD-GEOMETRY ( ^face ^fonts ^ARENA:arena -- FONT:font )
   {: p:^ f:^ tmp:^ :} tmp ARENA:ALLOCATOR {: al:^ :}
   f FONTS-STANDARD @ {: known:^ :} p FACE-STANDARD-FILE @ {: file:str :}
   known VEC:COUNT 0 ?do known i VEC:AT {: entry:^ :}
      entry STANDARD-FACE-FILE @ file STR:= if i p FACE-STANDARD ! entry STANDARD-FACE-NATIVE @ unloop exit then
   loop
   al VEC:NEW-BYTES {: path:^ :} al VEC:NEW-BYTES {: bytes:^ :}
   s" /usr/share/fonts/opentype/urw-base35/" path VEC:APPEND
   p FACE-STANDARD-FILE @ path VEC:APPEND
   path VEC:BYTES bytes FS:READ-FILE+ 0= if PDF:E-STREAM-FORM throw then
   f SLOT {: slot:^ :}
   bytes VEC:BYTES 0 FONT:OPEN {: native:FONT:font :} native OPTION:SOME slot !
   known VEC:COUNT {: id:n :} known VEC:PUSH {: entry:^ :} id p FACE-STANDARD !
   file entry STANDARD-FACE-FILE ! native entry STANDARD-FACE-NATIVE ! native ;
: EMBEDDED-TABLE ( str -- str bool )
   {: cmap:str :}
   cmap 3 1 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if false exit then drop
   cmap 1 0 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if true exit then drop
   \ An additional Unicode platform mapping is a deterministic reader
   \ choice only when neither of the two prescribed tables exists.
   cmap 3 10 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if false exit then drop
   cmap 0 4 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if false exit then drop
   cmap 0 3 PDF-SFNT:SUBTABLE false ;
: EMBEDDED-SCALAR ( str ^face ^VEC:vector<u8> -- n )
   {: raw:str p:^ tmp:^ :} raw STR:DATA c@ {: code:n :}
   p code DIFF-NAME STR:LEN 0<> if p code DIFF-TEXT ONE-SCALAR exit then
   code 32 < if -1 exit then
   p FACE-STANDARD-ENCODING @ 0<> if p code STANDARD-SCALAR exit then
   tmp 0 VEC:RESIZE-N raw p tmp ANSI+ tmp VEC:BYTES ONE-SCALAR ;
\ The map entry of a code that shows nothing; no font holds a glyph 65535.
65535 constant NO-GLYPH
: BASE-GLYPH-NAME ( ^face n -- str )
   {: p:^ code:n :}
   p FACE-STANDARD-ENCODING @ 1 = if code PDF-ENCODING:STANDARD-NAME exit then
   p FACE-STANDARD-ENCODING @ 4 = if code PDF-ENCODING:MACROMAN-NAME dup STR:LEN 0= p FACE-ENCODING-DICT @ and p FACE-POSTSCRIPT @ 0= and if drop code PDF-ENCODING:STANDARD-NAME then exit then
   code PDF-ENCODING:WINANSI-NAME ;
: EMBEDDED-ID ( FONT:font str ^face ^VEC:vector<u8> str bool -- n )
   {: native:FONT:font raw:str p:^ tmp:^ table:str mac:bool :}
   raw STR:DATA c@ {: code:n :} p code DIFF-NAME {: difference:str :}
   difference STR:LEN 0= if p code BASE-GLYPH-NAME else difference then {: name:str :}
   name STR:LEN 0= if NO-GLYPH exit then
   mac if name PDF-ENCODING:MACOS-CODE table swap PDF-SFNT:GLYPH
   else
      \ A variant or ligature name is not a single base glyph merely because AGL strips syntax.
      difference s" ." STR:CONTAINS? difference s" _" STR:CONTAINS? or if 0
      else raw p tmp EMBEDDED-SCALAR table swap PDF-SFNT:GLYPH then
   then
   dup 0<> if exit then drop native name FONT:GLYPH-NAMED drop ;
: SYMBOL-NONEMPTY? ( str n -- bool )
   {: table:str high:n :}
   256 0 ?do table high i + PDF-SFNT:GLYPH 0<> if true unloop exit then loop false ;
: SYMBOL-SAME? ( str n n -- bool )
   {: table:str a:n b:n :}
   256 0 ?do table a i + PDF-SFNT:GLYPH table b i + PDF-SFNT:GLYPH <> if false unloop exit then loop true ;
: SYMBOL-PREFIX ( str -- n )
   {: table:str :}
   -1 4 0 ?do {: found:n :}
      i 0= if 0 else $F000 i 1- 8 lshift + then {: high:n :}
      table high SYMBOL-NONEMPTY? if
         found 0 >= if table found high SYMBOL-SAME? 0= if -1 unloop exit then found else high then
      else found then
   loop ;
: MAP-GID ( n ^VEC:vector<u8> n -- )
   {: gid:n map:^ code:n :} gid 0< gid 65535 > or if PDF:E-SYNTAX throw then
   gid 8 rshift >U8 map code 2 * VEC:AT c! gid 255 and >U8 map code 2 * 1+ VEC:AT c! ;
: SYMBOL-GIDS ( str ^VEC:vector<u8> -- )
   {: cmap:str map:^ :}
   cmap 3 0 PDF-SFNT:SUBTABLE {: symbol:str :}
   symbol STR:LEN 0<> if
      symbol SYMBOL-PREFIX {: high:n :}
      high 0< if exit then
      256 0 ?do symbol high i + PDF-SFNT:GLYPH map i MAP-GID loop
   else cmap 1 0 PDF-SFNT:SUBTABLE {: roman:str :}
      roman STR:LEN 0<> if 256 0 ?do roman i PDF-SFNT:GLYPH map i MAP-GID loop then
   then ;
: MAPPED? ( ^VEC:vector<u8> -- bool )
   VEC:BYTES STR:DATA {: bytes:^ :}
   256 0 ?do bytes i 2 * + BE:U16@ dup 0<> swap NO-GLYPH <> and if true unloop exit then loop false ;
\ A font that gives no code a glyph has a cmap these rules do not read, and is
\ an error: its codes would all show glyph 0.
: EMBEDDED-GIDS ( str ^face ^fonts ^ARENA:arena FONT:font -- )
   {: bytes:str p:^ f:^ tmp:^ native:FONT:font :}
   bytes PDF-SFNT:CMAP {: cmap:str :}
   f FONTS-OWNER @ ARENA:ALLOCATOR 512 [type] u8 VEC:NEW-N {: map:^ :}
   p FACE-SYMBOLIC @ if cmap map SYMBOL-GIDS
   else
      cmap EMBEDDED-TABLE {: table:str mac:bool :}
      tmp ARENA:ALLOCATOR 1 [type] u8 VEC:NEW-N {: raw:^ :}
      tmp ARENA:ALLOCATOR VEC:NEW-BYTES {: decoded:^ :}
      256 0 ?do i >U8 raw 0 VEC:AT c!
         native raw VEC:BYTES p decoded table mac EMBEDDED-ID map i MAP-GID
      loop
   then map MAPPED? 0= if PDF:E-STREAM-FORM throw then
   map VEC:BYTES p FACE-GIDS ! ;
: FONT-WRITE ( str fd ^n -- )
   {: bytes:str file:fd count:^ :}
   count @ bytes STR:LEN FONT:SIZE+ count ! file bytes FD:WRITE-FULL ;
: FONT-DECODE-TO ( fd ^PDF:index str str str ^ARENA:arena -- )
   {: file:fd ix:^ raw:str filter:str parms:str owner:^ :}
   owner ARENA:ALLOCATOR [type] n ALLOC:NEW {: count:^ :} 0 count !
   ix raw filter parms [: file count FONT-WRITE ;] PDF:DECODE-STREAM drop ;
: FONT-BYTES ( ^PDF:index str str str ^ARENA:arena -- str )
   {: ix:^ raw:str filter:str parms:str owner:^ :}
   owner [: ix raw filter parms owner FONT-DECODE-TO ;] SPOOL:MAP ;
: BUILTIN-GIDS ( FONT:font ^VEC:vector<u8> ^ARENA:arena -- )
   {: native:FONT:font map:^ tmp:^ :}
   tmp 512 ARENA:ALLOC SPAN:MAKE {: codes:SPAN:span<u8> :}
   [: native codes FONT:POSTSCRIPT-CODES ;] catch dup FONT:E-GLYPH = if drop PDF:E-STREAM-FORM throw then dup 0<> if throw then drop
   256 0 ?do codes SPAN:$ STR:DATA i 2 * + LE:U16@ map i MAP-GID loop ;
: POSTSCRIPT-GIDS ( ^face ^fonts ^ARENA:arena FONT:font -- )
   {: p:^ f:^ tmp:^ native:FONT:font :}
   f FONTS-OWNER @ ARENA:ALLOCATOR 512 [type] u8 VEC:NEW-N {: map:^ :}
   p FACE-BUILTIN @ if native map tmp BUILTIN-GIDS then
   256 0 ?do p i DIFF-NAME dup STR:LEN 0= p FACE-BUILTIN @ 0= and if drop p i BASE-GLYPH-NAME then {: name:str :}
      name STR:LEN 0<> if native name FONT:GLYPH-NAMED if dup 65535 > if drop PDF:E-STREAM-FORM throw then else drop 0 then map i MAP-GID then
   loop map VEC:BYTES p FACE-GIDS ! ;
: LENGTH-PART ( str str ^fonts -- n )
   {: raw:str key:str f:^ :} raw key f VALUE {: value:str :}
   value STR:LEN 0= if PDF:E-SYNTAX throw then value PDF:UNSIGNED ;
: TYPE1-LENGTHS ( str ^face ^fonts -- )
   {: bytes:str p:^ f:^ :} p FACE-FONT-FILE @ {: raw:str :}
   raw s" /Length1" f LENGTH-PART {: one:n :} raw s" /Length2" f LENGTH-PART {: two:n :}
   raw s" /Length3" f LENGTH-PART {: three:n :}
   one 0= two 0= or one bytes STR:LEN > or two bytes STR:LEN one - > or if PDF:E-SYNTAX throw then
   three bytes STR:LEN one - two - <> if PDF:E-SYNTAX throw then ;
: CID-PAIR+ ( n n ^VEC:vector<n> -- )
   {: cid:n gid:n v:^ :} cid 16 lshift gid or v VEC:PUSH ! ;
: CID-GIDS! ( ^face ^fonts FONT:font -- )
   {: p:^ f:^ native:FONT:font :}
   f FONTS-OWNER @ ARENA:ALLOCATOR 0 [type] n VEC:NEW {: v:^ :}
   native [: v CID-PAIR+ ;] FONT:CID-GIDS-EACH
   v VEC:COUNT {: count:n :}
   count 1 > if v 0 VEC:AT count [: < ;] SORT:SORT! then
   count 1 ?do v i 1- VEC:AT @ 16 rshift v i VEC:AT @ 16 rshift = if PDF:E-SYNTAX throw then loop
   v p FACE-CID-GIDS ! ;
: OPEN-EMBEDDED ( str ^face ^fonts ^ARENA:arena -- FONT:font )
   {: bytes:str p:^ f:^ tmp:^ :} p FACE-POSTSCRIPT @ 1 = if bytes p f TYPE1-LENGTHS then
   p FACE-POSTSCRIPT @ dup 2 >= swap 3 <= and if bytes STR:LEN 4 < if PDF:E-SYNTAX throw then bytes STR:DATA c@ 1 <> if PDF:E-SYNTAX throw then then
   f SLOT {: slot:^ :} bytes p FACE-PROGRAM !
   p FACE-POSTSCRIPT @ 0<> if bytes FONT:OPEN-POSTSCRIPT else bytes 0 FONT:OPEN-BORROWED then {: native:FONT:font :}
   native OPTION:SOME slot !
   p FACE-POSTSCRIPT @ 0<> if native FONT:POSTSCRIPT-KIND p FACE-POSTSCRIPT @ <> if PDF:E-SYNTAX throw then then
   p FACE-POSTSCRIPT @ 4 = if p f native CID-GIDS! then
   p FACE-SIMPLE @ if p FACE-POSTSCRIPT @ 0<> if p f tmp native POSTSCRIPT-GIDS
      else bytes p f tmp native EMBEDDED-GIDS then then native ;
\ Borrowed from the index as it is, or decoded into HELD.
: FONT-PROGRAM ( ^face ^fonts -- str )
   {: p:^ f:^ :}
   f FONTS-INDEX @ p FACE-FONT-FILE @ f CURSOR PDF:REF-OF PDF:ENCODED-STREAM {: raw:str filter:str parms:str :}
   filter STR:LEN 0= filter s" null" STR:= or parms STR:LEN 0= parms s" null" STR:= or and if
      raw exit
   then f FONTS-INDEX @ raw filter parms f HELD FONT-BYTES ;
\ A font the decoder reads from its program closes before the program goes: its
\ slot is the newer. A throw leaves neither.
: EMBEDDED-GEOMETRY ( ^face ^fonts ^ARENA:arena -- FONT:font )
   {: p:^ f:^ tmp:^ :} p f tmp GID-MAP
   f HELD {: held:^ :} held ARENA:MARK {: mark:n :}
   [: p f FONT-PROGRAM p f tmp OPEN-EMBEDDED ;] catch {: code:n :}
   code 0<> if held mark ARENA:CUT code throw then ;
: STANDARD-GIDS ( ^face ^fonts ^ARENA:arena FONT:font -- )
   {: p:^ f:^ tmp:^ native:FONT:font :} f FONTS-STANDARD @ p FACE-STANDARD @ VEC:AT {: shared:^ :}
   p FACE-DIFFERENCES @ NULL-PTR <> if p f tmp native SIMPLE-GIDS exit then
   p FACE-STANDARD-ENCODING @ 0= if shared STANDARD-FACE-ANSI-GIDS
   else p FACE-STANDARD-ENCODING @ 4 = if shared STANDARD-FACE-MAC-GIDS else shared STANDARD-FACE-GIDS then then {: slot:^ :}
   slot @ STR:LEN 0= if p f tmp native SIMPLE-GIDS p FACE-GIDS @ slot ! then
   slot @ p FACE-GIDS ! ;
: OPEN-GEOMETRY ( ^face ^fonts ^ARENA:arena -- FONT:font )
   {: p:^ f:^ tmp:^ :}
   p FACE-STANDARD-FILE @ STR:LEN 0<> if p f tmp STANDARD-GEOMETRY
   else p f tmp EMBEDDED-GEOMETRY then {: native:FONT:font :}
   p FACE-SIMPLE @ p FACE-STANDARD-FILE @ STR:LEN 0<> and if
      [: p f tmp native STANDARD-GIDS ;] catch {: code:n :}
      code 0<> if code throw then
   then native ;
: GEOMETRY ( ^face ^fonts -- option<FONT:font> )
   {: p:^ f:^ :}
   p FACE-NATIVE @ MATCH option
      some OF OPTION:SOME exit ENDOF none OF ENDOF ;MATCH
   p FACE-FONT-FILE @ STR:LEN 0= p FACE-STANDARD-FILE @ STR:LEN 0= and if OPTION:NONE exit then
   ARENA:NEW {: tmp:^ :}
   [: p f tmp OPEN-GEOMETRY ;] [: tmp ARENA:RELEASE ;] finally
   dup FONT:GLYPH-COUNT p FACE-GLYPH-COUNT ! OPTION:SOME dup p FACE-NATIVE ! ;
: CID-GID ( ^VEC:vector<n> n -- n bool )
   {: v:^ code:n :}
   0 v VEC:COUNT begin 2dup < while {: lo:n hi:n :}
      lo hi + 2 / {: mid:n :} v mid VEC:AT @ {: pair:n :}
      pair 16 rshift code < if mid 1+ hi else lo mid then
   repeat drop {: at:n :}
   at v VEC:COUNT >= if 0 false exit then
   v at VEC:AT @ dup 16 rshift code = if 65535 and true else drop 0 false then ;
\ A code of a simple font that finds no glyph has glyph 0, the font's .notdef
\ (ISO 32000-1 9.6.6.2; a TrueType cmap answers the same), and a code that a
\ nonsymbolic TrueType font's encoding does not name has none.
: GID ( ^face n -- n bool )
   {: p:^ code:n :}
   code 0< code 65535 > or if 0 false exit then
   p FACE-POSTSCRIPT @ 4 = if p FACE-CID-GIDS @ code CID-GID exit then
   p FACE-GIDS @ {: mapping:str :}
   mapping STR:LEN 0= if code true exit then
   code 2 * {: i:n :}
   i 2 + mapping STR:LEN > if 0 false exit then
   mapping STR:DATA i + BE:U16@ dup NO-GLYPH <> ;
\ The stand-in's glyph for a code: the one its name finds, else the one its
\ text does. What the page shows for a code with neither is not known, nor can
\ a letter the stand-in lacks be drawn: both are refused.
: STAND-IN-GID ( ^face n FONT:font ^fonts -- n )
   {: p:^ code:n native:FONT:font f:^ :}
   p FACE-COMPOSITE @ 0= if p code GID drop dup UNDRAWN <> if exit then drop then
   p FACE-UNICODE @ NULL-PTR = if PDF:E-STREAM-FORM throw then
   f FONTS-LETTER @ {: buf:^ :} buf 0 VEC:RESIZE-N
   p FACE-UNICODE @ p FACE-COMPOSITE @ if 2 else 1 then code buf PDF-CMAP:APPEND-CODE
   native buf VEC:BYTES LETTER-ID dup UNDRAWN = if PDF:E-STREAM-FORM throw then ;
: DRAWN-GID ( ^face n FONT:font ^fonts -- n bool )
   {: p:^ code:n native:FONT:font f:^ :}
   p FACE-STAND-IN @ if p code native f STAND-IN-GID true else p code GID then ;
\ How much wider than its own letter a stand-in's is drawn.
: STAND-IN-SCALE ( ^face n n FONT:font -- r )
   {: p:^ code:n gid:n native:FONT:font :}
   p FACE-COMPOSITE @ 0= p FACE-WIDTHS @ NULL-PTR = and if 1.0 exit then
   native gid FONT:GLYPH-ADVANCE 0= if 2drop 1.0 exit then {: advance:n units:n :}
   p code WIDTH units s>f f* 1000.0 f/ {: width:r :}
   advance 0 <= width 0.0 f> 0= or if 1.0 else width advance s>f f/ then ;
: FIT-SEGMENT ( r r r r r r FONT:outline-op ^u8 -- )
   {: x0:r y0:r x1:r y1:r x2:r y2:r op:FONT:outline-op data:^ :}
   data >FIT {: t:^ :} t FIT-SCALE @ {: k:r :}
   x0 k f* y0 x1 k f* y1 x2 k f* y2 op t FIT-CONTEXT @ t FIT-SINK @ execute ;
: FIT-OUTLINE ( FONT:font n r ^FONT:outline ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] ^fonts -- n bool )
   {: native:FONT:font gid:n scale:r o:^ context:^ sink f:^ :}
   f FONTS-FIT @ {: t:^ :} scale t FIT-SCALE ! context t FIT-CONTEXT ! sink t FIT-SINK !
   native gid o t BYTE-VIEW ['] FIT-SEGMENT FONT:GLYPH-OUTLINE ;
: FIT-BOUNDS ( FONT:font n r -- n n n n n bool )
   {: native:FONT:font gid:n scale:r :}
   native gid FONT:GLYPH-BOUNDS {: x0:n y0:n x1:n y1:n units:n ink:bool :}
   x0 s>f scale f* FMATH:FFLOOR y0 x1 s>f scale f* FMATH:FCEIL y1 units ink ;
: RAW-CID-PRESENT? ( ^face n FONT:font ^fonts -- bool )
   {: p:^ cid:n native:FONT:font f:^ :}
   cid p FACE-GLYPH-COUNT @ >= if false exit then
   p FACE-CID-PRESENCE @ dup NULL-PTR = if drop
      f FONTS-OWNER @ ARENA:ALLOCATOR p FACE-GLYPH-COUNT @ 65536 min 3 + 4 / [type] u8 VEC:NEW-N dup p FACE-CID-PRESENCE !
   then {: cache:^ :}
   cache cid 4 / VEC:AT {: cell:^ :}
   cid 3 and 2 * {: shift:n :} cell c@ shift rshift 3 and {: state:n :}
   state 0<> if state 1 = exit then
   native cid FONT:CID-PRESENT? {: present:bool :}
   cell c@ present if 1 else 2 then shift lshift or >U8 cell c! present ;
: PRESENT? ( ^face n FONT:font ^fonts -- bool )
   {: p:^ code:n native:FONT:font f:^ :}
   p code GID 0= if drop false exit then {: gid:n :}
   gid 0= code 0<> and if false exit then
   p FACE-POSTSCRIPT @ 3 = if p gid native f RAW-CID-PRESENT?
   else gid p FACE-GLYPH-COUNT @ < then ;
\ With an opened descendant face, use the format-defined notdef mapping for
\ an absent CID, then CID0. Pure text extraction without native geometry
\ retains declared widths and the independent original ToUnicode mapping.
: EFFECTIVE-CID ( ^face n n n ^fonts -- n )
   {: p:^ code:n source:n width:n f:^ :}
   p FACE-COMPOSITE @ 0= if code exit then
   p FACE-STAND-IN @ if code exit then
   p FACE-NATIVE @ MATCH option
      none OF code ENDOF
      some OF {: native:FONT:font :}
         p code native f PRESENT? if code else
            p FACE-CID-CMAP @ dup NULL-PTR = if drop 0 else width source PDF-CMAP:NOTDEF then {: fallback:n :}
            p fallback native f PRESENT? if fallback else 0 then
         then
      ENDOF
   ;MATCH ;
\ The advances of a held font's program.
: HELD-WIDTHS ( ^face ^fonts -- )
   {: p:^ f:^ :} p f GEOMETRY MATCH option none OF PDF:E-STREAM-FORM throw ENDOF some OF ENDOF ;MATCH {: native:FONT:font :}
   f FONTS-OWNER @ ARENA:ALLOCATOR 256 [type] r VEC:NEW-N {: widths:^ :}
   256 0 ?do p i GID if native swap FONT:GLYPH-ADVANCE if
         {: advance:n units:n :} advance s>f 1000.0 f* units s>f f/ widths i VEC:AT !
      else 2drop then else drop then loop
   0 p FACE-FIRST ! widths p FACE-WIDTHS ! ;
: ENSURE-WIDTHS ( ^face ^fonts -- )
   {: p:^ f:^ :} p FACE-COMPOSITE @ p FACE-WIDTHS @ NULL-PTR <> or if exit then
   p FACE-STANDARD-FILE @ STR:LEN 0= if p f HELD-WIDTHS exit then
   p f GEOMETRY MATCH option none OF PDF:E-STREAM-FORM throw ENDOF some OF ENDOF ;MATCH {: native:FONT:font :}
   f FONTS-STANDARD @ p FACE-STANDARD @ VEC:AT {: shared:^ :}
   p FACE-STANDARD-ENCODING @ 0= if shared STANDARD-FACE-ANSI-WIDTHS
   else p FACE-STANDARD-ENCODING @ 4 = if shared STANDARD-FACE-MAC-WIDTHS else shared STANDARD-FACE-WIDTHS then then {: slot:^ :}
   slot @ NULL-PTR <> p FACE-DIFFERENCES @ NULL-PTR = and if slot @ p FACE-WIDTHS ! exit then
   f FONTS-OWNER @ ARENA:ALLOCATOR 256 [type] r VEC:NEW-N {: widths:^ :}
   256 0 ?do
      p i GID if dup 0<> over UNDRAWN <> and if native swap FONT:GLYPH-ADVANCE if
         {: advance:n units:n :} advance s>f 1000.0 f* units s>f f/ widths i VEC:AT !
      else 2drop PDF:E-STREAM-FORM throw then else drop then else drop then
   loop
   0 p FACE-FIRST ! widths p FACE-WIDTHS ! p FACE-DIFFERENCES @ NULL-PTR = if widths slot ! then ;
private
: TYPE3-WORK ( ^fonts -- ^ARENA:arena )
   {: f:^ :} f FONTS-TYPE3-WORK @ dup NULL-PTR = if drop f HELD ARENA:NEW-IN dup f FONTS-TYPE3-WORK ! then ;
: TYPE3-GLYPH ( ^face n ^fonts -- ^PDF-TYPE3:glyph )
   {: p:^ code:n f:^ :}
   code 0< code 255 > or if PDF:E-REFERENCE throw then
   p FACE-TYPE3 @ code VEC:AT {: slot:^ :} slot @ dup NULL-PTR <> if exit then drop
   code p FACE-FIRST @ - {: at:n :}
   at 0< at p FACE-WIDTHS @ VEC:COUNT >= or if PDF:E-STREAM-FORM throw then
   p code DIFF-NAME dup STR:LEN 0= if drop
      p FACE-BASE-ENCODING @ STR:LEN 0= if PDF:E-STREAM-FORM throw then p code BASE-GLYPH-NAME then {: name:str :}
   name STR:LEN 0= if PDF:E-STREAM-FORM throw then
   SB-RESET s" /" SB-APPEND name SB-APPEND
   p FACE-CHARPROCS @ SB$ f LOOK {: raw:str :} raw STR:LEN 0= if PDF:E-STREAM-FORM throw then
   raw f CURSOR PDF:REF-OF p FACE-WIDTHS @ at VEC:AT @ f FONTS-OWNER @ PDF-TYPE3:NEW dup slot ! ;
public
: TYPE3? ( ^fonts n -- bool )
   FONT-AT FACE-TYPE3 @ NULL-PTR <> ;
\ Glyph geometry follows the declared CID map or the nonsymbolic embedded
\ TrueType font’s WinAnsi cmap, or a standard face’s encoding; never
\ the text-extraction ToUnicode map.
: GLYPH-BOUNDS ( ^fonts n n -- n n n n n bool )
   {: f:^ id:n code:n :} f id FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p FACE-TYPE3 @ NULL-PTR <> if f FONTS-INDEX @ p code f TYPE3-GLYPH f TYPE3-WORK PDF-TYPE3:BOUNDS exit then
   p f GEOMETRY MATCH option
      none OF 0 0 0 0 0 false ENDOF
      some OF {: native:FONT:font :}
         p code native f DRAWN-GID 0= if drop 0 0 0 0 0 false exit then {: gid:n :}
         p FACE-STAND-IN @ if native gid p code gid native STAND-IN-SCALE FIT-BOUNDS
         else native gid FONT:GLYPH-BOUNDS then
      ENDOF
   ;MATCH ;
\ Use the same native face and CID/cmap glyph identity as GLYPH-BOUNDS.
\ Borrowed drawing context and sink belong to the current page visit.
: GLYPH-OUTLINE ( ^fonts n n ^FONT:outline ^u8 [ r r r r r r FONT:outline-op ^u8 -- ] -- n bool )
   {: f:^ id:n code:n o:^ context:^ sink :}
   f id FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p FACE-TYPE3 @ NULL-PTR <> if f FONTS-INDEX @ p code f TYPE3-GLYPH context sink f TYPE3-WORK PDF-TYPE3:OUTLINE 1000 true exit then
   p f GEOMETRY MATCH option
      none OF 0 false ENDOF
      some OF {: native:FONT:font :}
         p code native f DRAWN-GID 0= if drop 0 false exit then {: gid:n :}
         p FACE-STAND-IN @ if native gid p code gid native STAND-IN-SCALE o context sink f FIT-OUTLINE
         else native gid o context sink FONT:GLYPH-OUTLINE then
      ENDOF
   ;MATCH ;
: UNITS ( ^fonts n -- n bool )
   {: f:^ id:n :} f id FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p FACE-TYPE3 @ NULL-PTR <> if 1000 true exit then
   p f GEOMETRY MATCH option none OF 0 false ENDOF some OF FONT:UNITS true ENDOF ;MATCH ;
\ A renderer must establish composite glyph availability even when the
\ current show paints no pixels: its advance can move later visible text.
: ADVANCE-FACE ( ^fonts n -- )
   {: f:^ id:n :} f id FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p FACE-COMPOSITE @ p FACE-FONT-FILE @ STR:LEN 0<> and if p f GEOMETRY drop then ;
\ Gives back now what the owner's end would: every native font, whatever
\ another's close throws, then throws the first code. A glyph asked for later
\ opens its font anew.
: CLOSE ( ^fonts -- )
   {: f:^ :}
   f FONTS-FACES @ VEC:COUNT 0 ?do f i FONT-AT {: p:^ :}
      OPTION:NONE p FACE-NATIVE ! s" " p FACE-PROGRAM ! OPTION:NONE p FACE-LETTERS ! loop
   f FONTS-STANDARD @ 0 VEC:RESIZE-N NULL-PTR f FONTS-TYPE3-WORK !
   f FONTS-HELD @ NULL-PTR f FONTS-HELD ! ARENA:RELEASE ;
private
\ ISO 32000-1 Table 114: a nonsymbolic font that is not embedded and names no
\ base encoding has StandardEncoding.
: STANDARD-BASE? ( ^face ^fonts -- bool )
   {: p:^ f:^ :}
   p FACE-BASE-ENCODING @ {: base:str :}
   base STR:LEN 0<> if base s" /StandardEncoding" PDF:NAME= exit then
   p FACE-VALUE @ s" /FontDescriptor" f LOOK {: descriptor:str :}
   descriptor f EMBEDDED? if false exit then
   descriptor s" /Flags" f VALUE {: flags:str :}
   flags STR:LEN 0= if false exit then flags PDF:UNSIGNED 32 and 0<> ;
: TEXT-BASE! ( ^face ^fonts -- )
   {: p:^ f:^ :}
   p FACE-BUILTIN @ p FACE-WINANSI @ or p FACE-STANDARD-ENCODING @ 0<> or if exit then
   p FACE-BASE-ENCODING @ {: base:str :}
   base s" /WinAnsiEncoding" PDF:NAME= if p WINANSI! exit then
   base s" /MacRomanEncoding" PDF:NAME= if 4 p FACE-STANDARD-ENCODING ! exit then
   p f STANDARD-BASE? if 1 p FACE-STANDARD-ENCODING ! then ;
\ What LOAD leaves unread of a font's encoding. A symbolic TrueType font's
\ Encoding never names its glyphs, and its text only where they tell none.
: ENCODING-READ ( ^face ^fonts -- )
   {: p:^ f:^ :} p FACE-ENCODING-READ @ if exit then
   p FACE-SYMBOLIC @ if
      f FONTS-OWNER @ {: owner:^ :}
      p FACE-VALUE @ p f ENCODING!
      p owner ARENA:ALLOCATOR VEC:NEW-BYTES owner FINISH-DIFFS
   then
   p f TEXT-BASE! true p FACE-ENCODING-READ ! ;
\ The Unicode cmap of a TrueType or OpenType program, empty where it has none.
: UNICODE-TABLE ( ^face -- str )
   {: p:^ :} p FACE-POSTSCRIPT @ dup 0<> swap 4 <> and if s" " exit then
   p FACE-PROGRAM @ PDF-SFNT:CMAP {: cmap:str :}
   cmap 3 10 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if exit then drop
   cmap 3 1 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if exit then drop
   cmap 0 4 PDF-SFNT:SUBTABLE dup STR:LEN 0<> if exit then drop
   cmap 0 3 PDF-SFNT:SUBTABLE ;
: LETTERS ( ^face -- str )
   {: p:^ :} p FACE-LETTERS @ MATCH option
      some OF exit ENDOF none OF ENDOF ;MATCH
   p UNICODE-TABLE dup OPTION:SOME p FACE-LETTERS ! ;
: GLYPH-NAME+ ( FONT:font n ^VEC:vector<u8> ^fonts -- )
   {: native:FONT:font gid:n out:^ f:^ :}
   f FONTS-LETTER @ {: buf:^ :} buf 256 VEC:RESIZE-N
   buf 0 VEC:AT 256 SPAN:MAKE {: name:SPAN:span<u8> :}
   native gid name FONT:GLYPH-NAME if
      name SPAN:$ STR:DATA swap >str out GLYPH-NAMES:APPEND drop
   else drop then ;
\ What a held font's glyph says of itself.
: GLYPH-TEXT+ ( ^face n ^VEC:vector<u8> ^fonts -- )
   {: p:^ code:n out:^ f:^ :}
   p FACE-FONT-FILE @ STR:LEN 0= if exit then
   p f GEOMETRY MATCH option none OF exit ENDOF some OF ENDOF ;MATCH {: native:FONT:font :}
   p code GID 0= over 0= or if drop exit then {: gid:n :}
   p LETTERS gid LETTER-OF dup 0 >= if out UTF8:APPEND-SCALAR exit then drop
   p FACE-POSTSCRIPT @ 3 <> if native gid out f GLYPH-NAME+ then ;
\ The texts of a simple font's codes as its own glyphs give them.
: BUILTIN-TEXTS ( ^face ^fonts -- ^VEC:vector<str> )
   {: p:^ f:^ :} p FACE-BUILTIN-TEXTS @ dup NULL-PTR <> if exit then drop
   f FONTS-OWNER @ {: owner:^ :}
   owner ARENA:ALLOCATOR {: al:^ :} al 256 [type] str VEC:NEW-N {: texts:^ :}
   al VEC:NEW-BYTES {: decoded:^ :}
   256 0 ?do
      decoded 0 VEC:RESIZE-N p i decoded f GLYPH-TEXT+
      decoded VEC:COUNT 0<> if decoded VEC:BYTES owner ARENA:COPY texts i VEC:AT ! then
   loop texts p FACE-BUILTIN-TEXTS ! texts ;
: OWN-TEXT+ ( ^face n ^VEC:vector<u8> ^fonts -- )
   {: p:^ code:n out:^ f:^ :}
   p FACE-UNICODE @ NULL-PTR = if p f BUILTIN-TEXTS code VEC:AT @ out VEC:APPEND then ;
: ENCODED+ ( ^face str n ^VEC:vector<u8> ^fonts -- )
   {: p:^ raw:str i:n out:^ f:^ :}
   raw STR:DATA i + c@ {: code:n :}
   p FACE-SYMBOLIC @ if out VEC:COUNT {: start:n :}
      p code out f OWN-TEXT+ out VEC:COUNT start <> if exit then
   then
   p code DIFF-NAME STR:LEN 0<> if
      p code DIFF-TEXT dup STR:LEN 0<> if out VEC:APPEND else drop p code out f OWN-TEXT+ then exit
   then
   p FACE-STANDARD-ENCODING @ 0<> if
      p code STANDARD-SCALAR dup 0< if drop else out UTF8:APPEND-SCALAR then exit then
   p FACE-WINANSI @ if raw i 1 STR:SLICE p out ANSI+ exit then
   p FACE-BUILTIN @ if p f BUILTIN-TEXTS code VEC:AT @ out VEC:APPEND else p code out f OWN-TEXT+ then ;
: SIMPLE-TEXT ( ^face str n ^VEC:vector<u8> ^fonts -- )
   {: p:^ raw:str i:n out:^ f:^ :}
   p FACE-UNICODE @ NULL-PTR <> if
      out VEC:COUNT {: start:n :}
      p FACE-UNICODE @ 1 raw STR:DATA i + c@ out PDF-CMAP:APPEND-CODE
      out VEC:COUNT start <> if exit then
   then
   p f ENCODING-READ p raw i out f ENCODED+ ;
\ The text of a composite font's code and of the CID it selects.
: COMPOSITE-TEXT ( ^face n n n ^VEC:vector<u8> ^fonts -- )
   {: p:^ width:n code:n cid:n out:^ f:^ :}
   p FACE-UNICODE @ dup NULL-PTR = if drop p cid out f GLYPH-TEXT+
   else width code out PDF-CMAP:APPEND-CODE then ;
: IDENTIFY ( ^face str n ^VEC:vector<u8> ^fonts -- n n n )
   {: p:^ raw:str i:n out:^ f:^ :}
   p FACE-CID-CMAP @ dup NULL-PTR <> if
      raw i PDF-TEXT:MORE-SHOW? PDF-CMAP:NEXT-CID-PART
      {: cid:n code:n next:n :}
      next 0 >= if p next i - code cid out f COMPOSITE-TEXT then
      cid code next exit
   then drop
   p FACE-COMPOSITE @ if
      raw STR:DATA i + BE:U16@ {: code:n :}
      p 2 code code out f COMPOSITE-TEXT
      code code i 2 + exit
   then
   p raw i out f SIMPLE-TEXT raw STR:DATA i + c@ dup i 1+ ;
: SHOW-BYTES ( str ^face ^PDF-TEXT:text-state ^fonts -- str )
   {: raw:str p:^ g:^ f:^ :}
   f FONTS-CARRY @ {: carry:^ :}
   carry VEC:COUNT 0<> if
      f FONTS-CARRY-SHOW @ PDF-TEXT:SHOW-ID <> if carry 0 VEC:RESIZE-N else
         f FONTS-CARRY-FONT @ g PDF--TEXT-TEXT--STATE:FONT @ <> if PDF:E-REFERENCE throw then
      then
   then
   p FACE-CID-CMAP @ NULL-PTR = if
      p FACE-COMPOSITE @ if 2 else 1 then raw STR:LEN swap mod 0<> if PDF:E-SYNTAX throw then
      raw exit then
   carry VEC:COUNT 0= if raw exit then
   f FONTS-JOINED @ {: joined:^ :} joined 0 VEC:RESIZE-N
   carry VEC:BYTES joined VEC:APPEND raw joined VEC:APPEND
   carry 0 VEC:RESIZE-N joined VEC:BYTES ;
: HOLD-PREFIX ( ^fonts ^PDF-TEXT:text-state str n -- )
   {: f:^ g:^ raw:str at:n :}
   PDF-TEXT:MORE-SHOW? 0= if PDF:E-REFERENCE throw then
   raw STR:LEN at - dup 3 > if PDF:E-SYNTAX throw then
   raw at rot STR:SLICE f FONTS-CARRY @ VEC:APPEND
   PDF-TEXT:SHOW-ID f FONTS-CARRY-SHOW !
   g PDF--TEXT-TEXT--STATE:FONT @ f FONTS-CARRY-FONT ! ;
: GLYPH-WIDTH ( ^face n ^PDF-TEXT:text-state -- r )
   {: p:^ code:n g:^ :} p code WIDTH 1000.0 f/ g PDF--TEXT-TEXT--STATE:SIZE @ f* ;
: ADVANCE ( r n n ^PDF-TEXT:text-state -- r )
   {: width:r code:n stride:n g:^ :}
   width g PDF--TEXT-TEXT--STATE:CHAR-SPACE @ f+
   stride 1 = code 32 = and if g PDF--TEXT-TEXT--STATE:WORD-SPACE @ f+ then ;
public
\ Visit glyphs with borrowed Unicode text, empty for a code nothing names, font
\ code (CID for composite), unscaled offset from the show origin, declared
\ glyph width and spacing-inclusive advance. The scratch buffer is reused for
\ every glyph; the callback must not keep the text pointer after returning. No
\ glyph boxes are invented from font ascent/descent.
\ A geometry-consistent caller opens the face (UNITS or ADVANCE-FACE) before
\ visiting glyphs; a text-only caller may keep the declared widths.
: GLYPHS-EACH ( str ^PDF-TEXT:text-state ^fonts [ str n r r r -- ] -- r )
   {: raw:str g:^ f:^ sink :}
   f g PDF--TEXT-TEXT--STATE:FONT @ FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p f ENSURE-WIDTHS
   f FONTS-GLYPH @ {: buf:^ :}
   raw p g f SHOW-BYTES {: bytes:str :}
   0.0 0 begin dup bytes STR:LEN < while {: total:r i:n :}
      buf 0 VEC:RESIZE-N p bytes i buf f IDENTIFY {: code:n source:n next:n :}
      next 0< if f g bytes i HOLD-PREFIX total exit then
      p code source next i - f EFFECTIVE-CID {: actual:n :}
      p actual g GLYPH-WIDTH {: width:r :}
      width source next i - g ADVANCE {: step:r :}
      i next xor 16383 > if TASK:PAUSE then
      buf VEC:BYTES actual total width step sink execute
      total step f+ next
   repeat drop ;
public
\ Append each decoded glyph's Unicode and supply its exact horizontal
\ advance before Tz. Word spacing is by source code 32, not decoded text.
: SHOW+ ( str ^PDF-TEXT:text-state ^fonts ^VEC:vector<u8> -- r )
   {: raw:str g:^ f:^ out:^ :}
   f g PDF--TEXT-TEXT--STATE:FONT @ FONT-AT {: p:^ :}
   p FACE-READY @ 0= if PDF:E-REFERENCE throw then
   p f ENSURE-WIDTHS
   raw p g f SHOW-BYTES {: bytes:str :}
   0.0 0 begin dup bytes STR:LEN < while {: total:r i:n :}
      p bytes i out f IDENTIFY {: code:n source:n next:n :}
      next 0< if f g bytes i HOLD-PREFIX total exit then
      i next xor 16383 > if TASK:PAUSE then
      p code source next i - f EFFECTIVE-CID p swap g GLYPH-WIDTH source next i - g ADVANCE total f+ next
   repeat drop ;
;package
