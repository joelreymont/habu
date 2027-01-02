\ Page-local PDF text interpreter. Fonts are resolved by the caller; the
\ glyph sink supplies the actual horizontal advance, including character
\ and word spacing but before horizontal scaling. No display list is kept.
\ A resource dictionary is read once, when a name in it is first asked for. An
\ owner keeps the rows of every dictionary read, a name and its value in turn,
\ and for each a map from decoded names to the rows of their values. Its places
\ find the map: a Resources' place with /Font, /XObject or /ExtGState, or the
\ dictionary's own place with no text, so two Resources naming one dictionary
\ share its map. A map holds -2 for a name given twice, and the empty text when
\ that or a misspelled name was met.
require src/lib/pdf-content.f
require src/lib/pdf-graphics.f
require src/lib/pdf.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/map.f
require src/lib/map-core.f
require src/lib/le.f
require src/lib/fmath.f
require src/lib/task.f

package PDF-TEXT
private
TASK:+USER MORE-SHOW bool
TASK:+USER SHOW-SERIAL n
TASK:+USER SHOW-TOKEN n
: NEW-SHOW ( -- n ) 1 SHOW-SERIAL +! SHOW-SERIAL @ ;
public
\ True only during a nonfinal glyph sink fragment. Existing callbacks and
\ text-state layout remain unchanged. A font may retain a code prefix.
: MORE-SHOW? ( -- bool ) MORE-SHOW @ ;
: SHOW-ID ( -- n ) SHOW-TOKEN @ ;
public
STRUCTURE text-state DERIVE addr
   FIELD ctm PDF-GRAPHICS:matrix
   FIELD paint PDF-GRAPHICS:style
   FIELD font n
   FIELD size r
   FIELD char-space r
   FIELD word-space r
   FIELD scale r
   FIELD leading r
   FIELD rise r
   FIELD mode n
   FIELD knockout bool
   FIELD ext-states bool
;STRUCTURE
\ A borrowed image XObject description, independent of its encoded pixel bytes.
STRUCTURE image DERIVE addr
   FIELD ref PDF:reference
   FIELD dictionary str
   FIELD width n
   FIELD height n
   FIELD mask bool
;STRUCTURE
private
STRUCTURE box DERIVE addr
   FIELD x0 r
   FIELD y0 r
   FIELD x1 r
   FIELD y1 r
;STRUCTURE
STRUCTURE xobject OPAQUE DERIVE addr
   FIELD ref PDF:reference
   FIELD resources str
   FIELD group str
   FIELD transform PDF-GRAPHICS:matrix
   FIELD bounds box
   FIELD image image
   FIELD is-image bool
;STRUCTURE
STRUCTURE streaming OPAQUE DERIVE addr
   FIELD operands ^PDF-CONTENT:operands
   FIELD decoder ^PDF-CONTENT:decoder
   FIELD scalar ^VEC:vector<u8>
   FIELD decimal ^PDF:decimal
   FIELD position n
   FIELD count n
   FIELD mode n
   FIELD active bool
   FIELD serial n
   FIELD phase r
;STRUCTURE
STRUCTURE ext-state OPAQUE DERIVE addr
   FIELD changed n
   FIELD width r
   FIELD cap n
   FIELD join n
   FIELD miter r
   FIELD flatness r
   FIELD stroke-alpha r
   FIELD fill-alpha r
   FIELD knockout bool
   FIELD dash ^VEC:vector<r>
   FIELD phase r
   FIELD press-set n
   FIELD press n
   FIELD mask str
   FIELD mask-form ^xobject
;STRUCTURE
\ `press` is the part of a state few pages set and fewer read, as bits: 1 a stroke
\ and 2 a fill overprints, 4 zero inks then leave what is under them (/OPM 1), 8
\ alphas and masks count as shape (/AIS). `masked` tells of a soft mask, which the
\ paint callback got where it was set.
STRUCTURE saved-state DERIVE addr
   FIELD graphics text-state
   FIELD press n
   FIELD masked bool
   FIELD dash-arena ^ARENA:arena
;STRUCTURE
\ A page's resource dictionaries; what an entry opens as is at its value's row.
STRUCTURE scopes DERIVE addr
   FIELD places ^n
   FIELD maps ^VEC:vector<^n>
   FIELD rows ^VEC:vector<str>
   FIELD objects ^VEC:vector<^xobject>
   FIELD ext-states ^VEC:vector<^ext-state>
   FIELD blank ^PDF-GRAPHICS:path
;STRUCTURE
\ What a text object has shown: nothing, text under no mask, or text under one,
\ whose group is then open.
ENUM text-veil unshown bare veiled ;ENUM
STRUCTURE page-state DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD scopes ^scopes
   FIELD object-names ^n
   FIELD ext-names ^n
   FIELD index ^PDF:index
   FIELD resources str
   FIELD ancestors ^VEC:vector<PDF:reference>
   FIELD cursor ^CURSOR:cursor
   FIELD dict-cursor ^CURSOR:cursor
   FIELD name-bytes ^VEC:vector<u8>
   FIELD graphics text-state
   FIELD text-matrix PDF-GRAPHICS:matrix
   FIELD line-matrix PDF-GRAPHICS:matrix
   FIELD paint-path ^PDF-GRAPHICS:path
   FIELD stack ^VEC:vector<saved-state>
   FIELD dash-arena ^ARENA:arena
   FIELD glyphs ^VEC:vector<u8>
   FIELD streaming ^streaming
   FIELD inside bool
   FIELD strict-paint bool
   FIELD space n
   FIELD press n
   FIELD masked bool
   FIELD veil text-veil
   FIELD veil-depth n
   FIELD knocks bool
;STRUCTURE
public
\ Physical origin of a glyph, including text rise and the current CTM.
: POSITION ( ^text-state PDF-GRAPHICS:matrix -- r r )
   {: g:^ m:PDF-GRAPHICS:matrix :}
   g PDF--TEXT-TEXT--STATE:CTM @ m 0.0 g PDF--TEXT-TEXT--STATE:RISE @ PDF-GRAPHICS:MOVE PDF-GRAPHICS:PRODUCT
   PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :} e f ;
\ Map a font's design units to default PDF user space, for a glyph at
\ the unscaled offset returned by the font visitor. Text rise and scale
\ belong before the text matrix and CTM, not after them.
: GLYPH-MATRIX ( ^text-state PDF-GRAPHICS:matrix r n -- PDF-GRAPHICS:matrix )
   {: g:^ m:PDF-GRAPHICS:matrix offset:r units:n :}
   units 0 <= if PDF:E-SYNTAX throw then
   g PDF--TEXT-TEXT--STATE:SIZE @ units s>f f/ {: scale:r :}
   g PDF--TEXT-TEXT--STATE:SCALE @ {: horizontal:r :}
   g PDF--TEXT-TEXT--STATE:CTM @ m PDF-GRAPHICS:PRODUCT
   scale horizontal f* 0.0 0.0 scale offset horizontal f* g PDF--TEXT-TEXT--STATE:RISE @
   PDF--GRAPHICS-MATRIX:MAKE PDF-GRAPHICS:PRODUCT ;
private
: COUNT= ( ^PDF-CONTENT:operands n -- )
   swap PDF-CONTENT:OPERANDS# <> if PDF:E-SYNTAX throw then ;
: KIND ( PDF:token-kind -- n )
   MATCH PDF:token-kind
      eof OF 0 ENDOF word OF 1 ENDOF name OF 2 ENDOF literal OF 3 ENDOF
      hex-string OF 4 ENDOF array-open OF 5 ENDOF array-close OF 6 ENDOF
      dict-open OF 7 ENDOF dict-close OF 8 ENDOF
   ;MATCH ;
: NUM ( ^PDF-CONTENT:operands n -- r ) PDF-CONTENT:NUMBER ;
: MAT ( ^PDF-CONTENT:operands -- PDF-GRAPHICS:matrix )
   {: o:^ :} o 6 COUNT=
   o 0 NUM o 1 NUM o 2 NUM o 3 NUM o 4 NUM o 5 NUM PDF--GRAPHICS-MATRIX:MAKE ;
CAST: >PAGE-STATE ( ^u8 -- ^page-state )
: FREE-DASH ( ^ARENA:arena -- ) dup NULL-PTR <> if ARENA:RELEASE else drop then ;
: DROP-DASH ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-DASH-ARENA @ FREE-DASH
   NULL-PTR s PAGE-STATE-DASH-ARENA ! ;
: DISPOSE-STATE ( ^u8 -- )
   >PAGE-STATE {: s:^ :} s DROP-DASH
   s PAGE-STATE-STACK @ dup NULL-PTR = if drop exit then {: stack:^ :}
   stack VEC:COUNT 0 ?do stack i VEC:AT SAVED-STATE-DASH-ARENA @ FREE-DASH loop ;
: DASH-VALUES ( ^page-state -- ^VEC:vector<r> )
   {: s:^ :}
   s PAGE-STATE-DASH-ARENA @ dup NULL-PTR = if drop ARENA:NEW dup s PAGE-STATE-DASH-ARENA ! else dup ARENA:RESET then
   ARENA:ALLOCATOR 0 [type] r VEC:NEW ;
: DASH-CHECK ( ^VEC:vector<r> r -- )
   {: values:^ phase:r :}
   phase FMATH:FINITE? 0= if PDF:E-SYNTAX throw then
   values VEC:COUNT dup 0= if drop exit then
   $7FFFFFFF > if PDF:E-STREAM-FORM throw then
   0.0 values VEC:COUNT 0 ?do
      values i VEC:AT @ {: next:r :} next FMATH:FINITE? 0= next 0.0 f< or if PDF:E-SYNTAX throw then
      next f+
   loop values VEC:COUNT 1 and 0<> if 2.0 f* then dup FMATH:FINITE? 0= swap 0.0 f<= or if PDF:E-SYNTAX throw then ;
: DASH-SET ( ^VEC:vector<r> r ^page-state -- )
   {: values:^ phase:r s:^ :} values phase DASH-CHECK
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: style:^ :}
   values VEC:COUNT 0= if s DROP-DASH NULL-PTR style PDF--GRAPHICS-STYLE:DASH ! 0.0 style PDF--GRAPHICS-STYLE:PHASE !
   else values style PDF--GRAPHICS-STYLE:DASH ! phase style PDF--GRAPHICS-STYLE:PHASE ! then ;
: DASH-FIXED ( ^PDF-CONTENT:operands ^page-state -- )
   {: o:^ s:^ :} o PDF-CONTENT:OPERANDS# {: n:n :}
   n 3 < if PDF:E-SYNTAX throw then
   o 0 PDF-CONTENT:OPERAND KIND 5 <> if PDF:E-SYNTAX throw then drop
   o n 2 - PDF-CONTENT:OPERAND KIND 6 <> if PDF:E-SYNTAX throw then drop
   n 3 - $7FFFFFFF > if PDF:E-STREAM-FORM throw then
   s DASH-VALUES {: values:^ :}
   n 2 - 1 ?do i 16383 and 16383 = if TASK:PAUSE then o i NUM values VEC:PUSH ! loop
   values o n 1- NUM s DASH-SET ;

\ The address of the value a direct or indirect text names, 0 for no text;
\ the cursor is left at that value.
: PLACE ( ^PDF:index str ^CURSOR:cursor -- n )
   {: ix:^ raw:str c:^ :}
   raw STR:LEN 0= if 0 exit then
   ix raw c PDF:RESOLVE
   c c CURSOR:POSITION 0 CURSOR:SLICE STR:DATA PTR>N ;
: PLACE-KEY ( n str ^VEC:vector<u8> -- str )
   {: at:n text:str buf:^ :}
   buf CELL text STR:LEN + VEC:RESIZE-N
   at buf 0 VEC:AT LE:U64!
   text STR:DATA buf CELL VEC:AT text STR:LEN BYTE-COPY
   buf VEC:BYTES ;
\ What a place keeps, or -1.
: FIND ( n str ^n ^VEC:vector<u8> -- n )
   {: at:n text:str places:^ buf:^ :}
   places NULL-PTR = if -1 exit then
   places at text buf PLACE-KEY MAP:GET MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;
: COPIED ( str ^ALLOC:allocator -- str )
   {: s:str al:^ :}
   al s STR:LEN ALLOC:BYTES {: p:^ len:n :}
   s STR:DATA p len BYTE-COPY p len >str ;
: KEEP ( n n str ^^n ^VEC:vector<u8> ^ALLOC:allocator -- )
   {: value:n at:n text:str places:^ buf:^ al:^ :}
   places al MAP:ROOM
   value places @ at text buf PLACE-KEY al COPIED MAP:SET ;
: DECODED ( str ^VEC:vector<u8> -- str )
   {: raw:str buf:^ :}
   raw 35 STR:COUNT-CHAR 0= if raw exit then
   buf 0 VEC:RESIZE-N raw buf PDF:NAME+ buf VEC:BYTES ;
: HEX-AT? ( str n -- bool )
   {: s:str at:n :}
   at s STR:LEN >= if false exit then
   s STR:DATA at + c@ {: ch:n :}
   ch 48 >= ch 57 <= and ch 32 or 97 >= ch 32 or 102 <= and or ;
: SPELLED? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ 35 = if
         s i 1+ HEX-AT? s i 2 + HEX-AT? and 0= if
            false unloop exit
         then
      then
   loop true ;
\ A name's key, which borrows a spelling without escapes; empty when misspelled.
: KEY-TEXT ( str ^VEC:vector<u8> ^ALLOC:allocator -- str )
   {: raw:str buf:^ al:^ :}
   raw 35 STR:COUNT-CHAR 0= if raw exit then
   raw SPELLED? if raw buf DECODED al COPIED else s" " then ;
: ENTER ( n ^n ^VEC:vector<str> ^VEC:vector<u8> -- )
   {: at:n map:^ rows:^ buf:^ :}
   rows at VEC:AT @ buf rows VEC:ALLOCATOR KEY-TEXT {: key:str :}
   key STR:LEN 0<> if
      map MAP:COUNT@ COUNT>N {: before:n :}
      at 1+ map key MAP:SET
      map MAP:COUNT@ COUNT>N before <> if exit then
      -2 map key MAP:SET
   then
   0 map s" " MAP:SET ;
: PAIR+ ( str str ^VEC:vector<str> -- )
   {: name:str value:str rows:^ :}
   name rows VEC:PUSH ! value rows VEC:PUSH ! ;
: FILL ( n ^VEC:vector<str> ^VEC:vector<u8> -- ^n )
   {: from:n rows:^ buf:^ :}
   rows VEC:ALLOCATOR rows VEC:COUNT from - 2 + >COUNT MAP:IN {: map:^ :}
   rows VEC:COUNT from ?do i 16383 and 16382 = if TASK:PAUSE then i map rows buf ENTER 2 +loop map ;
\ The map of the dictionary at the cursor. Its syntax is read before anything
\ is made, so a throw leaves no row.
: READ ( ^CURSOR:cursor ^VEC:vector<str> ^VEC:vector<u8> -- ^n )
   {: c:^ rows:^ buf:^ :}
   rows VEC:COUNT {: from:n :}
   [: c [: rows PAIR+ ;] PDF:DICT-EACH ;] catch {: code:n :}
   code 0<> if rows from VEC:RESIZE-N code throw then
   from rows buf FILL ;
: READ-MAP ( str ^CURSOR:cursor ^VEC:vector<^n> ^VEC:vector<str> ^VEC:vector<u8> -- n )
   {: dict:str c:^ maps:^ rows:^ buf:^ :}
   dict STR:LEN 0= if rows VEC:COUNT rows buf FILL
   else c rows buf READ then
   maps VEC:PUSH ! maps VEC:COUNT 1- ;
\ The map of one kind of resource in a Resources dictionary.
: SCOPE ( ^PDF:index str str ^CURSOR:cursor ^^n ^VEC:vector<^n> ^VEC:vector<str> ^VEC:vector<u8> -- ^n )
   {: ix:^ raw:str kind:str c:^ places:^ maps:^ rows:^ buf:^ :}
   ix raw c PLACE {: at:n :}
   at kind places @ buf FIND {: known:n :}
   known 0 >= if maps known VEC:AT @ exit then
   ix raw kind c PDF:MEMBER {: dict:str :}
   ix dict c PLACE {: place:n :} rows VEC:ALLOCATOR {: al:^ :}
   place s" " places @ buf FIND dup 0< if drop
      dict c maps rows buf READ-MAP
      dup place s" " places buf al KEEP
   then {: id:n :}
   id at kind places buf al KEEP
   maps id VEC:AT @ ;
\ The row of a name's value, or -1.
: NAMED ( str ^n ^VEC:vector<u8> -- n )
   {: name:str map:^ buf:^ :}
   map name buf DECODED MAP:GET MATCH option
      none OF -1 ENDOF
      some OF dup -2 = if PDF:E-SYNTAX throw then ENDOF
   ;MATCH ;
: SCOPES-NEW ( ^ARENA:arena -- ^scopes )
   ARENA:ALLOCATOR {: al:^ :}
   al [type] scopes ALLOC:NEW {: k:^ :}
   NULL-PTR k SCOPES-PLACES ! NULL-PTR k SCOPES-BLANK !
   al 0 [type] ^n VEC:NEW k SCOPES-MAPS !
   al 0 [type] str VEC:NEW k SCOPES-ROWS !
   al 0 [type] ^xobject VEC:NEW k SCOPES-OBJECTS !
   al 0 [type] ^ext-state VEC:NEW k SCOPES-EXT-STATES ! k ;
: NEW ( ^PDF:index str ^VEC:vector<PDF:reference> ^scopes ^ARENA:arena ^ARENA:arena -- ^page-state )
   {: ix:^ resources:str ancestors:^ scopes:^ owner:^ a:^ :}
   a [type] page-state width>n [: DISPOSE-STATE ;] ARENA:ALLOC-DISPOSE drop >PAGE-STATE {: s:^ :}
   ix s PAGE-STATE-INDEX ! resources s PAGE-STATE-RESOURCES ! ancestors s PAGE-STATE-ANCESTORS !
   scopes s PAGE-STATE-SCOPES ! NULL-PTR s PAGE-STATE-OBJECT-NAMES ! NULL-PTR s PAGE-STATE-EXT-NAMES !
   owner s PAGE-STATE-OWNER !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW s PAGE-STATE-CURSOR !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW s PAGE-STATE-DICT-CURSOR !
   a ARENA:ALLOCATOR VEC:NEW-BYTES s PAGE-STATE-NAME-BYTES !
   PDF-GRAPHICS:IDENTITY PDF-GRAPHICS:DEFAULT -1 0.0 0.0 0.0 1.0 0.0 0.0 0 true false PDF--TEXT-TEXT--STATE:MAKE s PAGE-STATE-GRAPHICS !
   PDF-GRAPHICS:IDENTITY s PAGE-STATE-TEXT-MATRIX ! PDF-GRAPHICS:IDENTITY s PAGE-STATE-LINE-MATRIX !
   0 s PAGE-STATE-SPACE ! 0 s PAGE-STATE-PRESS !
   false s PAGE-STATE-MASKED ! construct text-veil unshown s PAGE-STATE-VEIL ! false s PAGE-STATE-KNOCKS !
   a ARENA:ALLOCATOR 0 [type] saved-state VEC:NEW s PAGE-STATE-STACK !
   a ARENA:ALLOCATOR VEC:NEW-BYTES s PAGE-STATE-GLYPHS !
   a PDF-GRAPHICS:NEW s PAGE-STATE-PAINT-PATH !
   false s PAGE-STATE-INSIDE ! s ;
: SAVE ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-STACK @ VEC:PUSH {: saved:^ :}
   s PAGE-STATE-GRAPHICS @ saved SAVED-STATE-GRAPHICS ! s PAGE-STATE-PRESS @ saved SAVED-STATE-PRESS !
   s PAGE-STATE-MASKED @ saved SAVED-STATE-MASKED !
   s PAGE-STATE-DASH-ARENA @ saved SAVED-STATE-DASH-ARENA !
   NULL-PTR s PAGE-STATE-DASH-ARENA ! ;
\ The state saved last, at the index given, is the current one again.
: RESTORE ( ^page-state n -- )
   {: s:^ idx:n :} s PAGE-STATE-STACK @ {: stack:^ :}
   stack idx VEC:AT {: saved:^ :}
   s PAGE-STATE-DASH-ARENA @ FREE-DASH saved SAVED-STATE-GRAPHICS @ s PAGE-STATE-GRAPHICS !
   saved SAVED-STATE-PRESS @ s PAGE-STATE-PRESS ! saved SAVED-STATE-MASKED @ s PAGE-STATE-MASKED !
   saved SAVED-STATE-DASH-ARENA @ s PAGE-STATE-DASH-ARENA !
   stack idx VEC:RESIZE-N ;
: LINE ( ^page-state r r -- )
   {: s:^ x:r y:r :}
   s PAGE-STATE-LINE-MATRIX @ x y PDF-GRAPHICS:MOVE dup s PAGE-STATE-LINE-MATRIX ! s PAGE-STATE-TEXT-MATRIX ! ;
: NEXT-LINE ( ^page-state -- )
   {: s:^ :} s 0.0 s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:LEADING @ fnegate LINE ;
: ADVANCE ( ^page-state r -- )
   {: s:^ dx:r :}
   dx s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:SCALE @ f* {: shift:r :}
   s PAGE-STATE-TEXT-MATRIX @ shift 0.0 PDF-GRAPHICS:MOVE s PAGE-STATE-TEXT-MATRIX ! ;
: SHOW-CHUNK ( str bool n ^page-state [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: part:str final:bool serial:n s:^ sink :}
   MORE-SHOW @ {: outer:bool :} SHOW-TOKEN @ {: old:n :}
   final 0= MORE-SHOW ! serial SHOW-TOKEN !
   [: part s PAGE-STATE-GRAPHICS s PAGE-STATE-TEXT-MATRIX @ sink execute ;]
   [: outer MORE-SHOW ! old SHOW-TOKEN ! ;] finally {: advance:r :}
   advance FMATH:FINITE? 0= if PDF:E-SYNTAX throw then s advance ADVANCE ;
: SHOW ( ^PDF-CONTENT:operands n ^page-state [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: o:^ i:n s:^ sink :}
   s PAGE-STATE-INSIDE @ 0= s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:FONT @ 0< or if PDF:E-SYNTAX throw then
   s PAGE-STATE-GLYPHS @ {: b:^ :} b 0 VEC:RESIZE-N
   o i PDF-CONTENT:OPERAND b PDF-CONTENT:STRING+
   b VEC:BYTES true NEW-SHOW s sink SHOW-CHUNK ;
: ARRAY-SHOW ( ^PDF-CONTENT:operands ^page-state [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: o:^ s:^ sink :}
   s PAGE-STATE-INSIDE @ 0= s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:FONT @ 0< or if PDF:E-SYNTAX throw then
   o PDF-CONTENT:OPERANDS# {: count:n :} count 2 < if PDF:E-SYNTAX throw then
   o 0 PDF-CONTENT:OPERAND nip KIND 5 <> if PDF:E-SYNTAX throw then
   o count 1- PDF-CONTENT:OPERAND nip KIND 6 <> if PDF:E-SYNTAX throw then
   count 1- 1 ?do i 16383 and 16383 = if TASK:PAUSE then
      o i PDF-CONTENT:OPERAND {: raw:str kind:PDF:token-kind :}
      kind KIND {: tag:n :}
      tag 3 = tag 4 = or if o i s sink SHOW
      else tag 1 = if s raw PDF:REAL fnegate 1000.0 f/ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:SIZE @ f* ADVANCE
      else PDF:E-SYNTAX throw then then
   loop ;
: FONT ( ^PDF-CONTENT:operands ^page-state [ str str -- n ] -- )
   {: o:^ s:^ resolve :} 0 TASK:HALT-UNWIND s PAGE-STATE-GRAPHICS {: g:^ :} o 2 COUNT=
   o 0 PDF-CONTENT:OPERAND {: raw:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then
   raw s PAGE-STATE-RESOURCES @ resolve execute dup 0< if PDF:E-REFERENCE throw then g PDF--TEXT-TEXT--STATE:FONT !
   o 1 NUM g PDF--TEXT-TEXT--STATE:SIZE ! ;
: TEXT-OPEN? ( ^page-state -- ) PAGE-STATE-INSIDE @ 0= if PDF:E-SYNTAX throw then ;
\ What a page or Form leaves open is closed by ET and Q themselves. A path left
\ open is never painted.
: CLOSE ( ^page-state [ str ^PDF-CONTENT:operands ^page-state -- ] ^ARENA:arena -- )
   {: s:^ run a:^ :}
   s PAGE-STATE-STACK @ VEC:COUNT {: saved:n :}
   s PAGE-STATE-INSIDE @ saved 0<> or 0= if exit then
   a PDF-CONTENT:OPERANDS {: none:^ :}
   s PAGE-STATE-INSIDE @ if s" ET" none s run execute then
   saved 0 ?do i 16383 and 16383 = if TASK:PAUSE then
      s" Q" none s run execute
   loop ;
: GET ( str str ^page-state -- str )
   {: raw:str key:str s:^ :}
   s PAGE-STATE-INDEX @ raw key s PAGE-STATE-CURSOR @ PDF:MEMBER ;
: RESOLVED ( str ^page-state -- str )
   {: raw:str s:^ :}
   raw STR:LEN 0= if raw exit then
   s PAGE-STATE-INDEX @ raw s PAGE-STATE-CURSOR @ PDF:RESOLVE
   s PAGE-STATE-CURSOR @ PDF:VALUE ;
: PRESENT? ( str ^page-state -- bool )
   RESOLVED dup STR:LEN 0<> swap s" null" STR:= 0= and ;
: REFUSE-MEMBER ( str str ^page-state -- )
   {: raw:str key:str s:^ :}
   raw key s GET s PRESENT? if PDF:E-STREAM-FORM throw then ;
: DEFAULT-COLOR ( str str str ^page-state -- )
   {: colors:str key:str expected:str s:^ :}
   colors key s GET s RESOLVED {: value:str :}
   value STR:LEN 0= value s" null" STR:= or if exit then
   value expected PDF:NAME= 0= if PDF:E-STREAM-FORM throw then ;
: EXT-DEFAULT ( bool -- ) 0= if PDF:E-STREAM-FORM throw then ;
: EXT-ALPHA ( str -- r ) PDF:REAL dup 0.0 f< over 1.0 f> or if PDF:E-SYNTAX throw then ;
: EXT-ENUM ( str -- n ) PDF:UNSIGNED dup 2 > if PDF:E-SYNTAX throw then ;
\ The next element of the array the page's cursor is in.
: ELEMENT ( ^page-state -- str ) {: s:^ :} s PAGE-STATE-INDEX @ s PAGE-STATE-CURSOR @ PDF:ELEMENT ;
: EXT-BLEND? ( str ^page-state -- bool )
   {: raw:str s:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   raw s" /Normal" PDF:NAME= raw s" /Compatible" PDF:NAME= or if true exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if false exit then
   s ELEMENT {: first:str :}
   first s" /Normal" PDF:NAME= first s" /Compatible" PDF:NAME= or 0= if false exit then
   begin s ELEMENT {: next:str :}
      next s" ]" STR:= if c PDF:TOKEN drop STR:LEN 0= exit then
      next s" /" STR:STARTS-WITH? 0= if false exit then
   again ;
: EXT-DASH ( str ^page-state -- ^VEC:vector<r> r )
   {: raw:str s:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   s ELEMENT {: dash:str :} s ELEMENT PDF:REAL {: phase:r :}
   c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-SYNTAX throw then
   dash c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-OWNER @ ARENA:ALLOCATOR 0 [type] r VEC:NEW {: values:^ :}
   begin s ELEMENT dup s" ]" STR:= 0= while PDF:REAL values VEC:PUSH ! repeat drop
   values phase DASH-CHECK
   values VEC:COUNT 0= if NULL-PTR 0.0 else values phase then ;
\ Keys that change nothing seen on this raster, whatever they hold: rounding of
\ thin strokes, which each device does its own way (ISO 32000-2 10.7.5); how
\ colours outside a gamut and black are fitted, as none here is managed (8.6.5.8,
\ 8.6.5.9); halftones, which a device with continuous tones has none of (10.6);
\ and how CMYK is made of RGB, which only tints an RGB colour in a CMYK group
\ (10.4.2.4).
: EXT-UNSEEN? ( str -- bool )
   {: key:str :}
   key s" /SA" PDF:NAME= key s" /RI" PDF:NAME= or key s" /UseBlackPtComp" PDF:NAME= or
   key s" /HT" PDF:NAME= or key s" /HTO" PDF:NAME= or
   key s" /BG" PDF:NAME= or key s" /BG2" PDF:NAME= or key s" /UCR" PDF:NAME= or key s" /UCR2" PDF:NAME= or ;
: PRESS! ( n bool ^ext-state -- )
   {: bits:n on:bool ext:^ :}
   ext EXT-STATE-PRESS-SET @ bits or ext EXT-STATE-PRESS-SET !
   ext EXT-STATE-PRESS @ bits invert and on if bits or then ext EXT-STATE-PRESS ! ;
: EXT-FLAG ( str -- bool )
   {: value:str :} value s" true" STR:= dup if exit then
   value s" false" STR:= 0= if PDF:E-SYNTAX throw then ;
\ Overprinting leaves the other inks a device has. This one has none, so every
\ colour replaces what is under it, and /OPM does not apply (ISO 32000-2 8.6.7).
\ Only a CMYK group keeps inks: INK-CHECK. /OP without /op sets both.
: EXT-PRESS? ( str str str ^ext-state ^page-state -- bool )
   {: key:str value:str dict:str ext:^ s:^ :}
   key s" /OP" PDF:NAME= if
      dict s" /op" s GET s PRESENT? if 1 else 3 then value EXT-FLAG ext PRESS! true exit then
   key s" /op" PDF:NAME= if 2 value EXT-FLAG ext PRESS! true exit then
   key s" /OPM" PDF:NAME= if
      value PDF:UNSIGNED dup 1 > if PDF:E-SYNTAX throw then 4 swap 0<> ext PRESS! true exit then false ;
: EXT-MEMBER ( str str str ^ext-state ^page-state -- )
   {: key:str raw:str dict:str ext:^ s:^ :}
   key s" /TR" PDF:NAME= if dict s" /TR2" s GET s PRESENT? if exit then then
   key EXT-UNSEEN? if exit then
   raw s RESOLVED {: value:str :}
   value s" null" STR:= if exit then
   key value dict ext s EXT-PRESS? if exit then
   key s" /Type" PDF:NAME= if value s" /ExtGState" PDF:NAME= EXT-DEFAULT exit then
   key s" /LW" PDF:NAME= if value PDF:REAL dup 0.0 f< if PDF:E-SYNTAX throw then ext EXT-STATE-WIDTH ! 1 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /LC" PDF:NAME= if value EXT-ENUM ext EXT-STATE-CAP ! 2 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /LJ" PDF:NAME= if value EXT-ENUM ext EXT-STATE-JOIN ! 4 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /ML" PDF:NAME= if value PDF:REAL dup 1.0 f< if PDF:E-SYNTAX throw then ext EXT-STATE-MITER ! 8 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /FL" PDF:NAME= if value PDF:REAL dup 0.0 f< over 100.0 f> or if PDF:E-SYNTAX throw then ext EXT-STATE-FLATNESS ! 16 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /CA" PDF:NAME= if value EXT-ALPHA ext EXT-STATE-STROKE-ALPHA ! 64 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /ca" PDF:NAME= if value EXT-ALPHA ext EXT-STATE-FILL-ALPHA ! 128 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /BM" PDF:NAME= if value s EXT-BLEND? EXT-DEFAULT exit then
   key s" /SMask" PDF:NAME= if value s" /None" PDF:NAME= if s" " else s PAGE-STATE-STRICT-PAINT @ EXT-DEFAULT value then
      ext EXT-STATE-MASK ! 512 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /AIS" PDF:NAME= if 8 value EXT-FLAG ext PRESS! exit then
   key s" /TK" PDF:NAME= if value s" true" STR:= value s" false" STR:= or EXT-DEFAULT
      value s" true" STR:= ext EXT-STATE-KNOCKOUT !
      32 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /D" PDF:NAME= if value s EXT-DASH ext EXT-STATE-PHASE ! ext EXT-STATE-DASH !
      256 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /TR" PDF:NAME= if value s" /Identity" PDF:NAME= EXT-DEFAULT exit then
   key s" /TR2" PDF:NAME=
   if value s" /Identity" PDF:NAME= value s" /Default" PDF:NAME= or EXT-DEFAULT exit then
   key s" /SM" PDF:NAME= if value PDF:REAL dup 0.0 f< swap 1.0 f> or 0= EXT-DEFAULT exit then
   PDF:E-STREAM-FORM throw ;
: FIND-ROW ( str str ^^n ^page-state -- n )
   {: name:str kind:str slot:^ s:^ :}
   s PAGE-STATE-NAME-BYTES @ {: buf:^ :}
   slot @ NULL-PTR = if
      s PAGE-STATE-SCOPES @ {: k:^ :}
      s PAGE-STATE-INDEX @ s PAGE-STATE-RESOURCES @ kind s PAGE-STATE-CURSOR @
      k SCOPES-PLACES k SCOPES-MAPS @ k SCOPES-ROWS @ buf SCOPE slot !
   then
   name slot @ buf NAMED
   dup 0< if PDF:E-REFERENCE throw then ;
\ Its entry for a row, NULL-PTR until one is stored there.
: ROW-SLOT ( ^VEC:vector<^t> n ^page-state -- ^^t )
   {: v:^ row:n s:^ :}
   row v VEC:COUNT >= if
      v s PAGE-STATE-SCOPES @ SCOPES-ROWS @ VEC:COUNT VEC:RESIZE-N
   then
   v row VEC:AT ;
: ROW-TEXT ( n ^page-state -- str )
   PAGE-STATE-SCOPES @ SCOPES-ROWS @ swap VEC:AT @ ;
: EXT-CACHE ( str ^page-state -- ^ext-state )
   {: name:str s:^ :}
   name s" /ExtGState" s PAGE-STATE-EXT-NAMES s FIND-ROW {: at:n :}
   s PAGE-STATE-SCOPES @ SCOPES-EXT-STATES @ at s ROW-SLOT {: slot:^ :}
   slot @ dup NULL-PTR <> if exit then drop
   at s ROW-TEXT s RESOLVED {: raw:str :}
   s PAGE-STATE-OWNER @ ARENA:ALLOCATOR [type] ext-state ALLOC:NEW {: ext:^ :}
   raw s PAGE-STATE-DICT-CURSOR @ CURSOR:INIT
   s PAGE-STATE-DICT-CURSOR @ [: raw ext s EXT-MEMBER ;] PDF:DICT-EACH
   ext slot ! ext ;
: EXT-SPEC ( ^PDF-CONTENT:operands ^page-state -- ^ext-state )
   {: o:^ s:^ :} 0 TASK:HALT-UNWIND o 1 COUNT= o 0 PDF-CONTENT:OPERAND {: name:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then name s EXT-CACHE ;
: VEILED? ( ^page-state -- bool )
   PAGE-STATE-VEIL @ MATCH text-veil
      unshown OF false ENDOF bare OF false ENDOF veiled OF true ENDOF ;MATCH ;
: EXT-APPLY ( ^ext-state ^page-state -- )
   {: ext:^ s:^ :}
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: paint:^ :} ext EXT-STATE-CHANGED @ {: changed:n :}
   s PAGE-STATE-PRESS @ ext EXT-STATE-PRESS-SET @ invert and ext EXT-STATE-PRESS @ or s PAGE-STATE-PRESS !
   changed 1 and 0<> if ext EXT-STATE-WIDTH @ paint PDF--GRAPHICS-STYLE:WIDTH ! then
   changed 2 and 0<> if ext EXT-STATE-CAP @ paint PDF--GRAPHICS-STYLE:CAP ! then
   changed 4 and 0<> if ext EXT-STATE-JOIN @ paint PDF--GRAPHICS-STYLE:JOIN ! then
   changed 8 and 0<> if ext EXT-STATE-MITER @ paint PDF--GRAPHICS-STYLE:MITER ! then
   changed 16 and 0<> if ext EXT-STATE-FLATNESS @ paint PDF--GRAPHICS-STYLE:FLATNESS ! then
   changed 32 and 0<> if s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then ext EXT-STATE-KNOCKOUT @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:KNOCKOUT ! then
   changed 64 and 0<> if ext EXT-STATE-STROKE-ALPHA @ paint PDF--GRAPHICS-STYLE:STROKE-ALPHA ! then
   changed 128 and 0<> if ext EXT-STATE-FILL-ALPHA @ paint PDF--GRAPHICS-STYLE:FILL-ALPHA ! then
   changed 256 and 0<> if s DROP-DASH ext EXT-STATE-DASH @ paint PDF--GRAPHICS-STYLE:DASH ! ext EXT-STATE-PHASE @ paint PDF--GRAPHICS-STYLE:PHASE ! then
   changed 512 and 0<> if s VEILED? 0= EXT-DEFAULT ext EXT-STATE-MASK @ STR:LEN 0<> s PAGE-STATE-MASKED ! then ;
: CHECK-COLORS ( str ^page-state -- )
   {: resources:str s:^ :}
   resources s" /ColorSpace" s GET s RESOLVED {: colors:str :}
   colors STR:LEN 0= colors s" null" STR:= or if exit then
   colors s" /DefaultGray" s" /DeviceGray" s DEFAULT-COLOR
   colors s" /DefaultRGB" s" /DeviceRGB" s DEFAULT-COLOR
   colors s" /DefaultCMYK" s" /DeviceCMYK" s DEFAULT-COLOR ;
\ Whether Resources passing the color check hold graphics states, kept as 1 or
\ 0 at the key of their place with /, which is no kind of resource.
: EXT-STATES? ( str ^page-state -- bool )
   {: resources:str s:^ :}
   s PAGE-STATE-SCOPES @ SCOPES-PLACES {: places:^ :} s PAGE-STATE-NAME-BYTES @ {: buf:^ :}
   s PAGE-STATE-INDEX @ resources s PAGE-STATE-CURSOR @ PLACE {: at:n :}
   at s" /" places @ buf FIND dup 0 >= if 1 = exit then drop
   resources s" /ExtGState" s GET STR:LEN 0<> {: held:bool :}
   resources s CHECK-COLORS
   held if 1 else 0 then at s" /" places buf s PAGE-STATE-OWNER @ ARENA:ALLOCATOR KEEP held ;
: CHECK-SCOPE ( str ^page-state -- )
   {: resources:str s:^ :}
   resources s EXT-STATES? s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:EXT-STATES ! ;
\ The space a group's colours blend in, its /CS (ISO 32000-2 11.3.4, 11.6.6):
\ 1 grey, 3 RGB, 4 CMYK, 0 any other. All are drawn in RGB. What is partly transparent
\ then has another shade than blended in CMYK or a calibrated space, as half a
\ black of four full inks, grey in RGB and near black in CMYK; what is there and
\ where does not differ, but for SPACE-CHECK's two cases.
: SPACE-SIZE ( str ^page-state -- n )
   {: raw:str s:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   raw s" /DeviceGray" PDF:NAME= if 1 exit then
   raw s" /DeviceRGB" PDF:NAME= if 3 exit then
   raw s" /DeviceCMYK" PDF:NAME= if 4 exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if 0 exit then
   s ELEMENT {: kind:str :}
   kind s" /CalGray" PDF:NAME= if 1 exit then
   kind s" /CalRGB" PDF:NAME= if 3 exit then
   kind s" /ICCBased" PDF:NAME= 0= if 0 exit then
   c PDF:VALUE s" /N" s GET s RESOLVED PDF:UNSIGNED dup 1 <> over 3 <> and over 4 <> and if drop 0 then ;
: GROUP-FLAG ( str str ^page-state -- bool )
   {: group:str key:str s:^ :} group key s GET s RESOLVED {: value:str :}
   value s" true" STR:= if true exit then
   value STR:LEN 0= value s" null" STR:= or value s" false" STR:= or
   0= if PDF:E-SYNTAX throw then false ;
\ The space of a group's dictionary, 0 when it names none.
: GROUP-SPACE ( str ^page-state -- n )
   {: group:str s:^ :}
   group s" /S" s GET s RESOLVED s" /Transparency" PDF:NAME= EXT-DEFAULT
   group s" /CS" s GET {: space:str :}
   space s PRESENT? if space s RESOLVED s SPACE-SIZE else 0 then ;
\ A grey group shows a colour as its grey (ISO 32000-2 10.4.2.2), which can hide
\ it: red letters on a green of the same grey. A picture there keeps its colours.
: GREYED ( ^PDF-GRAPHICS:colour -- )
   {: c:^ :} c PDF-GRAPHICS:DEVICE-RGB {: red:r green:r blue:r :}
   red green f= green blue f= and if exit then
   1 red 0.3 f* green 0.59 f* f+ blue 0.11 f* f+ 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE c ! ;
\ A CMYK colour overprinting in a CMYK group leaves the ink under a zero ink of
\ its own (ISO 32000-2 11.7.4.3), full black apart, which hides them all. White
\ letters, 0 0 0 0 k, are then not there, and cyan over black ones does not hide
\ them, where RGB shows the first and hides the second: refused.
: INK-CHECK ( ^PDF-GRAPHICS:colour -- )
   {: c:^ :} c PDF--GRAPHICS-COLOUR:COMPONENTS @ 4 <> if exit then
   c PDF--GRAPHICS-COLOUR:D @ 1.0 f< 0= if exit then
   c PDF--GRAPHICS-COLOUR:A @ 0.0 f= c PDF--GRAPHICS-COLOUR:B @ 0.0 f= or
   c PDF--GRAPHICS-COLOUR:C @ 0.0 f= or if PDF:E-STREAM-FORM throw then ;
: SHOW-MODE ( str -- n )
   {: op:str :}
   op s" Tj" STR:= if 0 exit then op s" TJ" STR:= if 1 exit then
   op s" '" STR:= if 2 exit then op S\" \"" STR:= if 3 exit then -1 ;
: PAINTS? ( str -- bool )
   {: op:str :}
   op s" f" STR:= op s" F" STR:= or op s" f*" STR:= or op s" S" STR:= or op s" s" STR:= or
   op s" B" STR:= or op s" B*" STR:= or op s" b" STR:= or op s" b*" STR:= or
   op SHOW-MODE 0 >= or ;
\ The colours an operator is about to paint with, in the group's space.
: SPACE-CHECK ( str ^page-state -- )
   {: op:str s:^ :} s PAGE-STATE-SPACE @ {: space:n :} s PAGE-STATE-PRESS @ {: press:n :}
   space 1 = space 4 = press 7 and 4 > and or 0= if exit then op PAINTS? 0= if exit then
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: paint:^ :}
   space 1 = if paint PDF--GRAPHICS-STYLE:FILL GREYED paint PDF--GRAPHICS-STYLE:STROKE GREYED exit then
   press 2 and 0<> if paint PDF--GRAPHICS-STYLE:FILL INK-CHECK then
   press 1 and 0<> if paint PDF--GRAPHICS-STYLE:STROKE INK-CHECK then ;
\ Whether a stroke, a fill, or either of both that an operator paints with is
\ partly transparent, by its alpha or a mask.
: PARTLY? ( str ^page-state -- bool )
   {: op:str s:^ :} s PAGE-STATE-MASKED @ if true exit then
   s PAGE-STATE-GRAPHICS {: g:^ :} g PDF--TEXT-TEXT--STATE:PAINT {: paint:^ :}
   op SHOW-MODE 0 >= if g PDF--TEXT-TEXT--STATE:MODE @ 3 and 1+ else
      op s" S" STR:= op s" s" STR:= or if 2 else
      op s" f" STR:= op s" F" STR:= or op s" f*" STR:= or if 1 else 3 then then then {: painted:n :}
   painted 2 <> painted 4 <> and paint PDF--GRAPHICS-STYLE:FILL-ALPHA @ 1.0 f= 0= and
   painted 1 <> painted 4 <> and paint PDF--GRAPHICS-STYLE:STROKE-ALPHA @ 1.0 f= 0= and or ;
\ An element of a knockout group (/K true) lies on what was under the group, and
\ nothing of the elements before it shows through (ISO 32000-2 11.4.6). Opaque ones
\ hide those in any group, so `knocks`, in such a group and all drawn in it, refuses
\ only what is partly transparent: under that the earlier ones would show.
\ Alphas and masks that count as shape (/AIS true) leave the same picture as those
\ that count as opacity, but where one element replaces another so (11.3.7.2): what
\ it is in part then shows the other still. A fill and its stroke and the glyphs of
\ one text object are such elements: refused.
: KNOCK-CHECK ( str ^page-state -- )
   {: op:str s:^ :} s PAGE-STATE-KNOCKS @ {: knocks:bool :}
   s PAGE-STATE-PRESS @ 8 and 0= knocks 0= and if exit then op PAINTS? 0= if exit then
   knocks if op s PARTLY? 0= EXT-DEFAULT exit then
   op s" S" STR:= op s" s" STR:= or op s" f" STR:= or op s" F" STR:= or op s" f*" STR:= or if exit then
   op SHOW-MODE 0 >= s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:KNOCKOUT @ 0= and if exit then
   op s PARTLY? 0= EXT-DEFAULT ;
\ How the paint callback is to open the /Group of a Form, 0 as a mere Form: 32
\ when it is drawn in part, and 128 with it under a mask. Then it is painted whole
\ first, with every element opaque to those under it, and its alpha and mask count
\ once for all of it (ISO 32000-2 11.4.1, 11.6.6). The stroke's alpha counts for no
\ group.
: GROUP-FLAGS ( str ^page-state -- n )
   {: form:str s:^ :} form STR:LEN 0= if 0 exit then
   form s" /Group" s GET s PRESENT? 0= if 0 exit then
   s PAGE-STATE-MASKED @ if 160 exit then
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT PDF--GRAPHICS-STYLE:FILL-ALPHA @ 1.0 f= if 0 else 32 then ;
\ What the /Group of a Form's dictionary makes of the state its content starts
\ in, a copy of the one it is drawn in (ISO 32000-2 11.6.6): its content starts
\ opaque and under no mask. A group drawn opaque shows what its content shows
\ painted alone, isolated or not. A space counts for an isolated group only; within
\ a grey one all still shows as grey.
: FORM-GROUP ( str ^page-state -- )
   {: form:str s:^ :} form s" /Group" s GET {: group:str :}
   group s PRESENT? 0= if exit then
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: paint:^ :}
   1.0 paint PDF--GRAPHICS-STYLE:FILL-ALPHA ! 1.0 paint PDF--GRAPHICS-STYLE:STROKE-ALPHA !
   false s PAGE-STATE-MASKED ! group s GROUP-SPACE {: own:n :}
   group s" /K" s GROUP-FLAG if true s PAGE-STATE-KNOCKS ! then
   group s" /I" s GROUP-FLAG own 0<> and s PAGE-STATE-SPACE @ 1 <> and
   if own s PAGE-STATE-SPACE ! then ;
\ A page's elements make a group over white paper (ISO 32000-2 11.4.7), named
\ or not. Without another blend mode it shows what they show painted on the
\ paper, transparent ones too; only its space and its /K can tell. Its /I counts for
\ nothing: a page's group is isolated always.
: CHECK-PAGE ( ^PDF:page ^page-state -- )
   {: p:^ s:^ :}
   s PAGE-STATE-INDEX @ {: ix:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   ix ix PDF:ROOT c PDF:OBJECT c PDF:VALUE s" /OCProperties" s REFUSE-MEMBER
   ix p PDF-PAGE:REF @ c PDF:OBJECT c PDF:VALUE {: raw:str :}
   raw s" /OC" s REFUSE-MEMBER
   raw s" /Group" s GET {: group:str :}
   group s PRESENT? if group s GROUP-SPACE s PAGE-STATE-SPACE ! group s" /K" s GROUP-FLAG s PAGE-STATE-KNOCKS ! then
   p PDF-PAGE:RESOURCES @ s CHECK-SCOPE ;
: REF= ( PDF:reference PDF:reference -- bool )
   PDF-REFERENCE:UNMAKE {: b:n bg:n :} PDF-REFERENCE:UNMAKE {: a:n ag:n :} a b = ag bg = and ;
: FORM-MATRIX ( str ^page-state -- PDF-GRAPHICS:matrix )
   {: raw:str s:^ :}
   raw STR:LEN 0= if PDF-GRAPHICS:IDENTITY exit then
   s PAGE-STATE-CURSOR @ {: c:^ :}
   s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   s ELEMENT PDF:REAL s ELEMENT PDF:REAL s ELEMENT PDF:REAL
   s ELEMENT PDF:REAL s ELEMENT PDF:REAL s ELEMENT PDF:REAL
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then PDF--GRAPHICS-MATRIX:MAKE ;

: BBOX ( str ^page-state -- box )
   {: raw:str s:^ :}
   raw STR:LEN 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-CURSOR @ {: c:^ :}
   s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   s ELEMENT PDF:REAL s ELEMENT PDF:REAL s ELEMENT PDF:REAL s ELEMENT PDF:REAL
   {: x0:r y0:r x1:r y1:r :}
   x0 x1 f> y0 y1 f> or if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then x0 y0 x1 y1 BOX-MAKE ;
: IMAGE-SIDE ( str ^page-state -- n )
   {: raw:str s:^ :} raw STR:LEN 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-CURSOR @ {: c:^ :} s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:INTEGER dup 0= if PDF:E-SYNTAX throw then ;
: IMAGE-MASK? ( str ^page-state -- bool )
   {: raw:str s:^ :} raw STR:LEN 0= if false exit then
   s PAGE-STATE-CURSOR @ {: c:^ :} s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop dup s" true" STR:= if drop true exit then
   s" false" STR:= 0= if PDF:E-SYNTAX throw then false ;
: IMAGE-OF ( str PDF:reference ^page-state -- image )
   {: raw:str ref:PDF:reference s:^ :}
   s PAGE-STATE-INDEX @ {: ix:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   ix ref c PDF:OBJECT c PDF:VALUE {: dictionary:str :}
   c PDF:TOKEN drop s" stream" STR:= 0= if PDF:E-SYNTAX throw then
   raw s" /Width" s GET s IMAGE-SIDE {: w:n :}
   raw s" /Height" s GET s IMAGE-SIDE {: h:n :}
   raw s" /ImageMask" s GET s IMAGE-MASK? {: mask:bool :}
   ref dictionary w h mask PDF--TEXT-IMAGE:MAKE ;
: OBJECT-ROW ( str ^page-state -- ^xobject )
   {: raw:str s:^ :}
   s PAGE-STATE-STRICT-PAINT @ if raw s" /OC" s REFUSE-MEMBER then
   raw s" /Subtype" s GET s RESOLVED {: kind:str :}
   raw s PAGE-STATE-CURSOR @ PDF:REF-OF {: ref:PDF:reference :}
   s PAGE-STATE-OWNER @ ARENA:ALLOCATOR [type] xobject ALLOC:NEW {: row:^ :}
   ref row XOBJECT-REF !
   kind s" /Image" PDF:NAME= if
      raw ref s IMAGE-OF row XOBJECT-IMAGE ! true row XOBJECT-IS-IMAGE !
   else
      kind s" /Form" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
      raw s" /BBox" s GET s BBOX row XOBJECT-BOUNDS !
      raw s" /Resources" s GET {: own:str :}
      own s PRESENT? if own row XOBJECT-RESOURCES ! then
      s PAGE-STATE-STRICT-PAINT @ if
         raw s" /Group" s GET s PRESENT? if raw row XOBJECT-GROUP ! then
      then
      raw s" /Matrix" s GET s FORM-MATRIX row XOBJECT-TRANSFORM !
      false row XOBJECT-IS-IMAGE !
   then row ;
: OBJECT-CACHE ( str ^page-state -- ^xobject )
   {: name:str s:^ :}
   name s" /XObject" s PAGE-STATE-OBJECT-NAMES s FIND-ROW {: at:n :}
   s PAGE-STATE-SCOPES @ SCOPES-OBJECTS @ at s ROW-SLOT {: slot:^ :}
   slot @ dup NULL-PTR <> if exit then drop
   at s ROW-TEXT s OBJECT-ROW dup slot ! ;
: OBJECT-SPEC ( ^PDF-CONTENT:operands ^page-state -- ^xobject )
   {: o:^ s:^ :} 0 TASK:HALT-UNWIND
   o 1 COUNT= o 0 PDF-CONTENT:OPERAND {: name:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then name s OBJECT-CACHE ;
\ A Form with no Resources of its own takes those of the state it is drawn in.
: FORM-SPEC ( ^xobject ^page-state -- PDF:reference str PDF-GRAPHICS:matrix box )
   {: row:^ s:^ :} row XOBJECT-REF @ {: ref:PDF:reference :}
   s PAGE-STATE-ANCESTORS @ {: path:^ :}
   path VEC:COUNT 0 ?do path i VEC:AT @ ref REF= if PDF:E-REFERENCE throw then loop
   row XOBJECT-RESOURCES @ dup STR:LEN 0= if drop s PAGE-STATE-RESOURCES @ then {: resources:str :}
   ref resources row XOBJECT-TRANSFORM @ row XOBJECT-BOUNDS @ ;
: FORM-START ( ^page-state str PDF-GRAPHICS:matrix box n [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] ^ARENA:arena -- ^page-state PDF-GRAPHICS:matrix )
   {: parent:^ resources:str transform:PDF-GRAPHICS:matrix bounds:box opening:n paint a:^ :}
   parent PAGE-STATE-INDEX @ {: ix:^ :}
   ix resources parent PAGE-STATE-ANCESTORS @ parent PAGE-STATE-SCOPES @ parent PAGE-STATE-OWNER @ a NEW {: s:^ :}
   parent PAGE-STATE-GRAPHICS @ s PAGE-STATE-GRAPHICS !
   parent PAGE-STATE-STRICT-PAINT @ s PAGE-STATE-STRICT-PAINT !
   parent PAGE-STATE-SPACE @ s PAGE-STATE-SPACE ! parent PAGE-STATE-PRESS @ s PAGE-STATE-PRESS !
   parent PAGE-STATE-MASKED @ s PAGE-STATE-MASKED ! parent PAGE-STATE-KNOCKS @ s PAGE-STATE-KNOCKS !
   s PAGE-STATE-STRICT-PAINT @ if resources s CHECK-SCOPE then
   s PAGE-STATE-GRAPHICS {: g:^ :}
   g PDF--TEXT-TEXT--STATE:CTM @ transform PDF-GRAPHICS:PRODUCT g PDF--TEXT-TEXT--STATE:CTM !
   s PAGE-STATE-PAINT-PATH @ {: path:^ :}
   g PDF--TEXT-TEXT--STATE:PAINT {: style:^ :} g PDF--TEXT-TEXT--STATE:CTM @ {: ctm:PDF-GRAPHICS:matrix :}
   path style ctm 8 paint execute
   ctm bounds BOX-UNMAKE path style [: drop opening paint execute ;] PDF-GRAPHICS:CLIP-BOX
   s ctm ;
: FORM-DONE ( ^page-state PDF-GRAPHICS:matrix [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ ctm:PDF-GRAPHICS:matrix paint :}
   s PAGE-STATE-PAINT-PATH @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT ctm 16 paint execute ;
: FORM-IN ( ^page-state PDF:reference str PDF-GRAPHICS:matrix box [ str ^PDF-CONTENT:operands ^page-state -- ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] ^ARENA:arena -- )
   {: parent:^ ref:PDF:reference resources:str transform:PDF-GRAPHICS:matrix bounds:box dispatch paint a:^ :}
   parent resources transform bounds 0 paint a FORM-START {: s:^ ctm:PDF-GRAPHICS:matrix :}
   s PAGE-STATE-INDEX @ ref [: s dispatch execute ;] PDF-CONTENT:STREAM-OPERATORS
   s dispatch a CLOSE s ctm paint FORM-DONE ;
: PAGE-SCOPE ( ^page-state n [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ flags:n paint :}
   s PAGE-STATE-PAINT-PATH @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT
   PDF-GRAPHICS:IDENTITY flags paint execute ;
\ A path of the page's that holds nothing between its uses.
: BLANK ( ^page-state -- ^PDF-GRAPHICS:path )
   {: s:^ :} s PAGE-STATE-SCOPES @ SCOPES-BLANK {: slot:^ :}
   slot @ NULL-PTR = if s PAGE-STATE-OWNER @ PDF-GRAPHICS:NEW slot ! then slot @ ;
\ A mask scales each object drawn under it by itself (ISO 32000-2 11.6.4.3): a
\ path, a picture, a group, or the text of one text object, which make a group of
\ their own alphas. A Form without /Group is not one object but those it draws.
: MASK-ON ( ^page-state [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ paint :} s 8 paint PAGE-SCOPE
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: style:^ :}
   style PDF--GRAPHICS-STYLE:FILL-ALPHA @ {: alpha:r :} 1.0 style PDF--GRAPHICS-STYLE:FILL-ALPHA !
   s BLANK style PDF-GRAPHICS:IDENTITY 160 paint execute alpha style PDF--GRAPHICS-STYLE:FILL-ALPHA ! ;
: MASK-OFF ( ^page-state [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ paint :} s 64 paint PAGE-SCOPE s 16 paint PAGE-SCOPE ;
\ A path under the mask; its own clip outlasts the mask's scope.
: MASKED-PATH ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n ^page-state [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: path:^ style:^ ctm:PDF-GRAPHICS:matrix flags:n s:^ paint :}
   flags 7 and 0= if path style ctm flags paint execute exit then
   s paint MASK-ON path style ctm flags paint execute s paint MASK-OFF
   path PDF-GRAPHICS:CLIP 0<> if path style ctm 0 paint execute then ;
\ The glyphs of a text object replace each other (/TK true), so all of them are
\ masked as one. Refused: glyphs that do not, as each is then masked alone, and a
\ text object that shows text under one mask and under another or none.
: VEIL ( ^page-state [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ paint :} s PAGE-STATE-MASKED @ {: masked:bool :}
   s PAGE-STATE-VEIL @ MATCH text-veil
      unshown OF masked if
            s PAGE-STATE-INSIDE @ 0= if PDF:E-SYNTAX throw then
            s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:KNOCKOUT @ EXT-DEFAULT
            s paint MASK-ON s PAGE-STATE-STACK @ VEC:COUNT s PAGE-STATE-VEIL-DEPTH !
            construct text-veil veiled else construct text-veil bare then s PAGE-STATE-VEIL ! ENDOF
      bare OF masked 0= EXT-DEFAULT ENDOF
      veiled OF masked EXT-DEFAULT ENDOF
   ;MATCH ;
\ The text shown so far ends, at ET or where a Do draws over it. A q between has to
\ be closed by then, as its scope lies in the mask's.
: UNVEIL ( ^page-state [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ paint :}
   s VEILED? if s PAGE-STATE-VEIL-DEPTH @ s PAGE-STATE-STACK @ VEC:COUNT = EXT-DEFAULT s paint MASK-OFF then
   construct text-veil unshown s PAGE-STATE-VEIL ! ;
: SHARE ( ^page-state -- r ) ELEMENT PDF:REAL 0.0 FMATH:FMAX 1.0 FMATH:FMIN ;
\ The colour a luminosity mask's group is painted on, its /BC in the group's space,
\ black when none is given (ISO 32000-2 table 142).
: BACKDROP ( str str ^page-state -- PDF-GRAPHICS:colour )
   {: mask:str form:str s:^ :}
   mask s" /BC" s GET {: raw:str :}
   raw s PRESENT? 0= if 1 0.0 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE exit then
   form s" /Group" s GET s GROUP-SPACE dup 0<> EXT-DEFAULT {: inks:n :}
   s PAGE-STATE-CURSOR @ {: c:^ :}
   raw s RESOLVED c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   inks 1 = if 1 s SHARE 0.0 0.0 0.0 else
      inks 3 = if 3 s SHARE s SHARE s SHARE 0.0 else 4 s SHARE s SHARE s SHARE s SHARE then then
   PDF--GRAPHICS-COLOUR:MAKE c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then ;
: FORM-WITH ( ^xobject ^page-state [ ^page-state PDF:reference str PDF-GRAPHICS:matrix box ^ARENA:arena -- ] -- )
   {: row:^ s:^ run :}
   row s FORM-SPEC {: ref:PDF:reference resources:str transform:PDF-GRAPHICS:matrix bounds:box :}
   s PAGE-STATE-ANCESTORS @ {: path:^ :} path VEC:COUNT {: depth:n :}
   ref path VEC:PUSH ! ARENA:NEW {: tmp:^ :}
   [: s ref resources transform bounds tmp run execute ;]
   [: tmp ARENA:RELEASE path depth VEC:RESIZE-N ;] finally ;
: WITH-FORM ( ^xobject ^page-state [ str ^PDF-CONTENT:operands ^page-state -- ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: row:^ s:^ dispatch paint :}
   row s [: dispatch paint rot FORM-IN ;] FORM-WITH ;
\ A soft mask (ISO 32000-2 11.5, 11.6.4.3, 11.6.5.2): a transparency group, painted
\ by itself when gs sets it, in the state and matrix in force there, which makes of
\ each place a share of what is drawn under it: the group's alpha, or its luminosity
\ over /BC. Outside its /BBox that is 0 or the backdrop's. A /TR function turns the
\ shares into others, as white to black: refused, as no function is read here.
: MASK-FORM ( ^ext-state ^page-state -- ^xobject )
   {: ext:^ s:^ :} ext EXT-STATE-MASK-FORM @ dup NULL-PTR <> if exit then drop
   ext EXT-STATE-MASK @ {: mask:str :}
   mask s" /TR" s GET {: turned:str :}
   turned s PRESENT? if turned s RESOLVED s" /Identity" PDF:NAME= EXT-DEFAULT then
   mask s" /G" s GET s OBJECT-ROW {: row:^ :}
   row XOBJECT-IS-IMAGE @ row XOBJECT-GROUP @ STR:LEN 0= or if PDF:E-SYNTAX throw then
   row ext EXT-STATE-MASK-FORM ! row ;
: LUMINOUS? ( str ^page-state -- bool )
   {: mask:str s:^ :} mask s" /S" s GET s RESOLVED {: kind:str :}
   kind s" /Luminosity" PDF:NAME= if true exit then
   kind s" /Alpha" PDF:NAME= 0= if PDF:E-SYNTAX throw then false ;
\ Its group is isolated whatever it says, as nothing lies under it.
: MASK-PAINTED ( ^ext-state ^page-state [ -- ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: ext:^ s:^ run paint :} ext s MASK-FORM {: row:^ :} ext EXT-STATE-MASK @ {: mask:str :}
   s PAGE-STATE-SPACE @ s PAGE-STATE-KNOCKS @ s PAGE-STATE-STACK @ VEC:COUNT {: space:n knocks:bool saved:n :}
   s SAVE false s PAGE-STATE-MASKED ! false s PAGE-STATE-KNOCKS ! s 8 paint PAGE-SCOPE
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: style:^ :}
   style PDF--GRAPHICS-STYLE:FILL @ {: fill:PDF-GRAPHICS:colour :}
   mask s LUMINOUS? if mask row XOBJECT-GROUP @ s BACKDROP style PDF--GRAPHICS-STYLE:FILL ! 1.0 else 0.0 then
   style PDF--GRAPHICS-STYLE:FILL-ALPHA !
   PDF-GRAPHICS:IDENTITY 0.0 0.0 0.0 0.0 s BLANK style [: drop 128 paint execute ;] PDF-GRAPHICS:CLIP-BOX
   fill style PDF--GRAPHICS-STYLE:FILL ! 1.0 style PDF--GRAPHICS-STYLE:FILL-ALPHA !
   row XOBJECT-GROUP @ s" /Group" s GET s GROUP-SPACE s PAGE-STATE-SPACE !
   run execute
   space s PAGE-STATE-SPACE ! knocks s PAGE-STATE-KNOCKS ! s 256 paint PAGE-SCOPE s 16 paint PAGE-SCOPE s saved RESTORE ;
: UNSUPPORTED? ( str -- bool )
   {: op:str :}
   op s" CS" STR:= op s" cs" STR:= or
   op s" SC" STR:= or op s" SCN" STR:= or op s" sc" STR:= or op s" scn" STR:= or op s" sh" STR:= or ;
: FIXED-ARITY ( str -- n )
   {: op:str :}
   op s" q" STR:= op s" Q" STR:= or op s" BT" STR:= or op s" ET" STR:= or op s" T*" STR:= or if 0 exit then
   op s" cm" STR:= op s" Tm" STR:= or if 6 exit then
   op s" Tf" STR:= op s" Td" STR:= or op s" TD" STR:= or if 2 exit then
   op s" Tc" STR:= op s" Tw" STR:= or op s" Tz" STR:= or op s" TL" STR:= or
   op s" Ts" STR:= or op s" Tr" STR:= or op s" Do" STR:= or op s" gs" STR:= or if 1 exit then
   op PDF-GRAPHICS:ARITY ;
: OP ( str ^PDF-CONTENT:operands ^page-state [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] [ str -- ] -- )
   {: op:str o:^ s:^ resolve sink paint images check :}
   op check execute
   s PAGE-STATE-GRAPHICS {: g:^ :}
   op s" q" STR:= if o 0 COUNT= s SAVE s PAGE-STATE-PAINT-PATH @ g PDF--TEXT-TEXT--STATE:PAINT g PDF--TEXT-TEXT--STATE:CTM @ 8 paint execute exit then
   op s" Q" STR:= if o 0 COUNT= s PAGE-STATE-STACK @ VEC:COUNT dup 0= if drop exit then
      s VEILED? if s PAGE-STATE-VEIL-DEPTH @ over < EXT-DEFAULT then s swap 1- RESTORE s PAGE-STATE-PAINT-PATH @ g PDF--TEXT-TEXT--STATE:PAINT g PDF--TEXT-TEXT--STATE:CTM @ 16 paint execute exit then
   op s" cm" STR:= if g PDF--TEXT-TEXT--STATE:CTM @ o MAT PDF-GRAPHICS:PRODUCT g PDF--TEXT-TEXT--STATE:CTM ! exit then
   op s" gs" STR:= if o s EXT-SPEC s EXT-APPLY exit then
   op s" d" STR:= if o s DASH-FIXED exit then
   op o g PDF--TEXT-TEXT--STATE:CTM @ g PDF--TEXT-TEXT--STATE:PAINT s PAGE-STATE-PAINT-PATH @ paint PDF-GRAPHICS:STEP if exit then
   op s" BT" STR:= if o 0 COUNT= s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then true s PAGE-STATE-INSIDE ! PDF-GRAPHICS:IDENTITY s PAGE-STATE-TEXT-MATRIX ! PDF-GRAPHICS:IDENTITY s PAGE-STATE-LINE-MATRIX ! exit then
   op s" ET" STR:= if o 0 COUNT= s TEXT-OPEN? s paint UNVEIL false s PAGE-STATE-INSIDE ! exit then
   op s" Tf" STR:= if o s resolve FONT exit then
   op s" Tc" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:CHAR-SPACE ! exit then
   op s" Tw" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:WORD-SPACE ! exit then
   op s" Tz" STR:= if o 1 COUNT= o 0 NUM 100.0 f/ g PDF--TEXT-TEXT--STATE:SCALE ! exit then
   op s" TL" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:LEADING ! exit then
   op s" Ts" STR:= if o 1 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:RISE ! exit then
   op s" Tr" STR:= if o 1 COUNT= o 0 NUM {: mode:r :} mode 0.0 f< mode 7.0 f> or if PDF:E-SYNTAX throw then mode f>s dup s>f mode f= 0= if PDF:E-SYNTAX throw then g PDF--TEXT-TEXT--STATE:MODE ! exit then
   op s" Tm" STR:= if s TEXT-OPEN? o MAT dup s PAGE-STATE-TEXT-MATRIX ! s PAGE-STATE-LINE-MATRIX ! exit then
   op s" Td" STR:= if s TEXT-OPEN? o 2 COUNT= s o 0 NUM o 1 NUM LINE exit then
   op s" TD" STR:= if s TEXT-OPEN? o 2 COUNT= o 1 NUM {: y:r :} y fnegate g PDF--TEXT-TEXT--STATE:LEADING ! s o 0 NUM y LINE exit then
   op s" T*" STR:= if s TEXT-OPEN? o 0 COUNT= s NEXT-LINE exit then
   op s" Tj" STR:= if o 1 COUNT= o 0 s sink SHOW exit then
   op s" TJ" STR:= if o s sink ARRAY-SHOW exit then
   op s" '" STR:= if s TEXT-OPEN? o 1 COUNT= s NEXT-LINE o 0 s sink SHOW exit then
   op S\" \"" STR:= if s TEXT-OPEN? o 3 COUNT= o 0 NUM g PDF--TEXT-TEXT--STATE:WORD-SPACE ! o 1 NUM g PDF--TEXT-TEXT--STATE:CHAR-SPACE ! s NEXT-LINE o 2 s sink SHOW exit then
   \ Unknown external graphics states or form XObjects can affect text.
   \ Until resolved, report unsupported rather than lose their content.
   op s" Do" STR:= if o s OBJECT-SPEC {: row:^ :}
      row XOBJECT-IS-IMAGE @ if row XOBJECT-IMAGE @ g PDF--TEXT-TEXT--STATE:CTM @ images execute
      else row s [: resolve sink paint images check recurse ;] paint WITH-FORM then exit then
   op UNSUPPORTED? if PDF:E-STREAM-FORM throw then ;

 : IGNORE-PAINT ( ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ) drop drop 2drop ;
: CHECKED-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] [ str -- ] ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink paint images check a:^ :}
   a ARENA:ALLOCATOR 0 [type] PDF:reference VEC:NEW {: path:^ :}
   ix p PDF-PAGE:RESOURCES @ path a SCOPES-NEW a a NEW {: s:^ :}
   ix p [: s resolve sink paint images check OP ;] PDF-CONTENT:OPERATORS-EACH
   s [: resolve sink paint images check OP ;] a CLOSE ;
: PAGE-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink paint images a:^ :}
   ix p resolve sink paint images [: drop ;] a CHECKED-IN ;
: TEXT-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink a:^ :}
   ix p resolve sink [: IGNORE-PAINT ;] [: 2drop PDF:E-STREAM-FORM throw ;] a PAGE-IN ;
public
\ Synchronous text and paint visitors share the current transform and
\ save/restore state. Paint flags 8 and 16 mark graphics scope entry/exit and
\ come in pairs, whatever q and Q the page leaves out.
\ A font resolver maps a name and resource dictionary
\ to a stable ID. The glyph sink returns advance before horizontal scaling.
\ The check sees every operator, including nested Forms and each ET and Q that
\ closes what a page or Form leaves open, before its effects.
: PAGE-VISIT-CHECKED ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] [ str -- ] -- )
   {: ix:^ p:^ resolve sink paint images check :} ARENA:NEW {: a:^ :}
   [: ix p resolve sink paint images check a CHECKED-IN ;] [: a ARENA:RELEASE ;] finally ;
: PAGE-VISIT ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] -- )
   [: drop ;] PAGE-VISIT-CHECKED ;
: PAGE-EACH ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   [: drop drop PDF:E-STREAM-FORM throw ;] PAGE-VISIT ;
\ Text-only clients use the same interpreter without retaining paint events.
: TEXT-EACH ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   [: IGNORE-PAINT ;] PAGE-EACH ;
private
: STREAM-INIT ( ^page-state ^ARENA:arena -- )
   {: s:^ a:^ :} a ARENA:ALLOCATOR {: al:^ :}
   al [type] streaming ALLOC:NEW {: z:^ :}
   a PDF-CONTENT:OPERANDS z STREAMING-OPERANDS !
   a PDF-CONTENT:DECODER z STREAMING-DECODER !
   al VEC:NEW-BYTES z STREAMING-SCALAR ! a PDF:DECIMAL z STREAMING-DECIMAL ! z s PAGE-STATE-STREAMING ! ;
: STRING-PIECE ( str PDF:token-kind bool ^page-state ^streaming [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: part:str kind:PDF:token-kind final:bool s:^ z:^ sink :}
   kind KIND dup 3 = swap 4 = or 0= if PDF:E-SYNTAX throw then
   z STREAMING-ACTIVE @ 0= if
      z STREAMING-MODE @ 3 = if s NEXT-LINE then
      kind z STREAMING-DECODER @ PDF-CONTENT:DECODE-START true z STREAMING-ACTIVE !
      NEW-SHOW z STREAMING-SERIAL !
   then
   part final z STREAMING-DECODER @ [: z STREAMING-SERIAL @ s sink SHOW-CHUNK ;] PDF-CONTENT:DECODE-FEED-FINAL
   final if false z STREAMING-ACTIVE ! then ;
: SCALAR-PIECE ( str bool ^streaming -- option<r> )
   {: part:str final:bool z:^ :} z STREAMING-DECIMAL @ {: number:^ :}
   part number PDF:DECIMAL-FEED
   final if number PDF:DECIMAL-REAL number PDF:DECIMAL-RESET OPTION:SOME else OPTION:NONE then ;
: ARRAY-PIECE ( str PDF:token-kind bool ^page-state ^streaming [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: part:str kind:PDF:token-kind final:bool s:^ z:^ sink :}
   z STREAMING-POSITION @ {: at:n :}
   at 0= if kind KIND 5 = final and 0= if PDF:E-SYNTAX throw then exit then
   at z STREAMING-COUNT @ 1- = if kind KIND 6 = final and 0= if PDF:E-SYNTAX throw then exit then
   kind KIND 1 = if
      part final z SCALAR-PIECE MATCH option
         some OF fnegate 1000.0 f/ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:SIZE @ f* s swap ADVANCE ENDOF
         none OF ENDOF
      ;MATCH exit
   then part kind final s z sink STRING-PIECE ;
: DOUBLE-PIECE ( str PDF:token-kind bool ^page-state ^streaming [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: part:str kind:PDF:token-kind final:bool s:^ z:^ sink :}
   z STREAMING-POSITION @ 2 < if
      kind KIND 1 <> if PDF:E-SYNTAX throw then
      part final z SCALAR-PIECE MATCH option
         some OF
            z STREAMING-POSITION @ 0= if s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:WORD-SPACE !
            else s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:CHAR-SPACE ! then
         ENDOF
         none OF ENDOF
      ;MATCH exit
   then part kind final s z sink STRING-PIECE ;
: SHOW-PIECE ( str PDF:token-kind bool ^page-state ^streaming [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: part:str kind:PDF:token-kind final:bool s:^ z:^ sink :}
   z STREAMING-MODE @ case
      1 of part kind final s z sink ARRAY-PIECE endof
      3 of part kind final s z sink DOUBLE-PIECE endof
      part kind final s z sink STRING-PIECE
   endcase
   final if 1 z STREAMING-POSITION +! then ;
: SHOW-STREAM ( ^PDF-CONTENT:stream n ^page-state [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: o:^ mode:n s:^ sink :}
   s TEXT-OPEN? s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:FONT @ 0< if PDF:E-SYNTAX throw then
   o PDF-CONTENT:STREAM# {: n:n :}
   mode case 1 of n 2 >= endof 3 of n 3 = endof n 1 = swap endcase
   0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-STREAMING @ {: z:^ :}
   mode z STREAMING-MODE ! n z STREAMING-COUNT ! 0 z STREAMING-POSITION !
   false z STREAMING-ACTIVE ! z STREAMING-DECIMAL @ PDF:DECIMAL-RESET
   mode 2 = if s NEXT-LINE then
   o [: s z sink SHOW-PIECE ;] PDF-CONTENT:STREAM-EACH
   z STREAMING-POSITION @ n <> z STREAMING-ACTIVE @ or if PDF:E-SYNTAX throw then ;
: FORM-STREAMED ( ^page-state PDF:reference str PDF-GRAPHICS:matrix box ^ARENA:arena [ str ^PDF-CONTENT:stream ^page-state -- ] [ str ^PDF-CONTENT:operands ^page-state -- ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] str -- )
   {: parent:^ ref:PDF:reference resources:str transform:PDF-GRAPHICS:matrix bounds:box a:^ dispatch closing paint grouped:str :}
   grouped parent GROUP-FLAGS {: opening:n :}
   opening 0<> parent PAGE-STATE-KNOCKS @ and 0= EXT-DEFAULT
   parent resources transform bounds opening paint a FORM-START {: s:^ ctm:PDF-GRAPHICS:matrix :}
   grouped STR:LEN 0<> if grouped s FORM-GROUP then
   s a STREAM-INIT
   s PAGE-STATE-INDEX @ ref [: s dispatch execute ;] PDF-CONTENT:FORM-OPERATORS-STREAMED
   s closing a CLOSE opening 0<> if s 64 paint PAGE-SCOPE then s ctm paint FORM-DONE ;
: MARKED? ( str -- bool )
   {: op:str :}
   op s" BMC" STR:= op s" BDC" STR:= or op s" MP" STR:= or op s" DP" STR:= or ;
: MARKED-PIECE ( str PDF:token-kind bool ^streaming -- )
   {: part:str kind:PDF:token-kind final:bool z:^ :}
   z STREAMING-POSITION @ 0<> if exit then
   kind KIND 2 <> if PDF:E-SYNTAX throw then
   z STREAMING-SCALAR @ {: v:^ :}
   v VEC:COUNT part STR:LEN + 7 <= if part v VEC:APPEND
   else -1 z STREAMING-POSITION ! exit then
   final if
      v VEC:BYTES s" /OC" PDF:NAME= if PDF:E-STREAM-FORM throw then
      1 z STREAMING-POSITION !
   then ;
: CHECK-MARKED ( ^PDF-CONTENT:stream ^page-state -- )
   {: o:^ s:^ :}
   o PDF-CONTENT:STREAM# 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-STREAMING @ {: z:^ :}
   0 z STREAMING-POSITION ! z STREAMING-SCALAR @ 0 VEC:RESIZE-N
   o [: z MARKED-PIECE ;] PDF-CONTENT:STREAM-EACH ;
: DASH-PIECE ( str PDF:token-kind bool ^streaming ^VEC:vector<r> -- )
   {: part:str kind:PDF:token-kind final:bool z:^ values:^ :} z STREAMING-POSITION @ {: at:n :}
   at 0= if kind KIND 5 = final and 0= if PDF:E-SYNTAX throw then
   else at z STREAMING-COUNT @ 2 - = if kind KIND 6 = final and 0= if PDF:E-SYNTAX throw then
   else kind KIND 1 <> if PDF:E-SYNTAX throw then
      part final z SCALAR-PIECE MATCH option
         none OF ENDOF some OF at z STREAMING-COUNT @ 1- = if z STREAMING-PHASE ! else values VEC:PUSH ! then ENDOF
      ;MATCH
   then then
   final if 1 z STREAMING-POSITION +! then ;
: DASH-STREAM ( ^PDF-CONTENT:stream ^page-state -- )
   {: o:^ s:^ :} o PDF-CONTENT:STREAM# {: n:n :}
   n 3 < if PDF:E-SYNTAX throw then n 3 - $7FFFFFFF > if PDF:E-STREAM-FORM throw then
   s DASH-VALUES {: values:^ :} s PAGE-STATE-STREAMING @ {: z:^ :}
   n z STREAMING-COUNT ! 0 z STREAMING-POSITION ! z STREAMING-DECIMAL @ PDF:DECIMAL-RESET
   o [: z values DASH-PIECE ;] PDF-CONTENT:STREAM-EACH
   z STREAMING-POSITION @ n <> if PDF:E-SYNTAX throw then
   values z STREAMING-PHASE @ s DASH-SET ;
: STREAMED-OP ( str ^PDF-CONTENT:stream ^page-state [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] -- )
   {: op:str o:^ s:^ resolve sink paint images check :}
   op check execute
   s PAGE-STATE-STRICT-PAINT @ op MARKED? and if o s CHECK-MARKED then
   op s SPACE-CHECK op s KNOCK-CHECK
   op SHOW-MODE dup 0 >= if s paint VEIL o swap s sink SHOW-STREAM exit then drop
   op s" d" STR:= if o s DASH-STREAM exit then
   \ Ignored operators, including marked-content property lists, need no
   \ materialised operands. The check has already made the caller's decision.
   op FIXED-ARITY dup 0< if drop op UNSUPPORTED? if PDF:E-STREAM-FORM throw then exit then
   o PDF-CONTENT:STREAM# <> if PDF:E-SYNTAX throw then
   s PAGE-STATE-STREAMING @ {: z:^ :} z STREAMING-OPERANDS @ {: fixed:^ :}
   o fixed z STREAMING-SCALAR @ z STREAMING-DECIMAL @ PDF-CONTENT:FIXED-OPERANDS
   op s" Do" STR:= if s paint UNVEIL
      fixed s OBJECT-SPEC {: row:^ :}
      row XOBJECT-IS-IMAGE @ if
         row XOBJECT-IMAGE PDF--TEXT-IMAGE:MASK @ if s" f" s SPACE-CHECK then
         s PAGE-STATE-KNOCKS @ if
            s" f" s PARTLY? row XOBJECT-IMAGE PDF--TEXT-IMAGE:DICTIONARY @ s" /SMask" s GET s PRESENT? or 0= EXT-DEFAULT then
         s PAGE-STATE-MASKED @ if s paint MASK-ON then
         row XOBJECT-IMAGE @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:CTM @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT images execute
         s PAGE-STATE-MASKED @ if s paint MASK-OFF then
      else row s [: [: resolve sink paint images check recurse ;]
         [: resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] check OP ;] paint row XOBJECT-GROUP @ FORM-STREAMED ;] FORM-WITH then exit
   then
   op s" gs" STR:= if fixed s EXT-SPEC {: ext:^ :} ext s EXT-APPLY
      ext EXT-STATE-MASK @ STR:LEN 0= if exit then ext s MASK-FORM {: row:^ :}
      ext s [: row s [: [: resolve sink paint images check recurse ;]
         [: resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] check OP ;] paint row XOBJECT-GROUP @ FORM-STREAMED ;] FORM-WITH ;]
      paint MASK-PAINTED exit then
   op fixed s resolve sink s PAGE-STATE-MASKED @ if [: s paint MASKED-PATH ;] else paint then
   [: 2drop PDF:E-STREAM-FORM throw ;] [: drop ;] OP ;
\ Paint authored normal appearances as Form XObjects; display-inactive
\ annotations contribute no evidence. Refuse viewer-generated or interactive visible semantics.
STRUCTURE annotation OPAQUE DERIVE addr
   FIELD subtype str
   FIELD flags str
   FIELD rect str
   FIELD appearance str
   FIELD state str
   FIELD optional str
   FIELD border str
   FIELD style str
   FIELD colour str
   FIELD name-bytes ^VEC:vector<u8>
;STRUCTURE
: ANNOTATION-RESET ( ^annotation -- )
   {: p:^ :} s" " p ANNOTATION-SUBTYPE ! s" " p ANNOTATION-FLAGS ! s" " p ANNOTATION-RECT !
   s" " p ANNOTATION-APPEARANCE ! s" " p ANNOTATION-STATE ! s" " p ANNOTATION-OPTIONAL !
   s" " p ANNOTATION-BORDER ! s" " p ANNOTATION-STYLE ! s" " p ANNOTATION-COLOUR ! ;
: ANNOTATION! ( str ^str -- )
   {: value:str slot:^ :} slot @ STR:LEN 0<> if PDF:E-SYNTAX throw then value slot ! ;
: ANNOTATION-FIELD ( str str ^annotation -- )
   {: key:str value:str p:^ :}
   key s" /Subtype" PDF:NAME= if value p ANNOTATION-SUBTYPE ANNOTATION! exit then
   key s" /F" PDF:NAME= if value p ANNOTATION-FLAGS ANNOTATION! exit then
   key s" /Rect" PDF:NAME= if value p ANNOTATION-RECT ANNOTATION! exit then
   key s" /AP" PDF:NAME= if value p ANNOTATION-APPEARANCE ANNOTATION! exit then
   key s" /AS" PDF:NAME= if value p ANNOTATION-STATE ANNOTATION! exit then
   key s" /OC" PDF:NAME= if value p ANNOTATION-OPTIONAL ANNOTATION! exit then
   key s" /Border" PDF:NAME= if value p ANNOTATION-BORDER ANNOTATION! exit then
   key s" /BS" PDF:NAME= if value p ANNOTATION-STYLE ANNOTATION! exit then
   key s" /C" PDF:NAME= if value p ANNOTATION-COLOUR ANNOTATION! then ;
: ANNOTATION-VALUE ( ^PDF:index str ^CURSOR:cursor -- str )
   {: ix:^ raw:str c:^ :} raw STR:LEN 0= raw s" null" STR:= or if s" " exit then
   ix raw c PDF:RESOLVE c PDF:VALUE dup s" null" STR:= if drop s" " then ;
\ The next element of an array, a number.
: FINITE-REAL ( ^PDF:index ^CURSOR:cursor -- r )
   PDF:ELEMENT PDF:REAL dup FMATH:FINITE? 0= if PDF:E-SYNTAX throw then ;
: RECT-BOX ( ^PDF:index str ^CURSOR:cursor -- box )
   {: ix:^ raw:str c:^ :} raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   ix c FINITE-REAL ix c FINITE-REAL ix c FINITE-REAL ix c FINITE-REAL
   {: x0:r y0:r x1:r y1:r :} c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then
   x0 x1 FMATH:FMIN y0 y1 FMATH:FMIN x0 x1 FMATH:FMAX y0 y1 FMATH:FMAX BOX-MAKE ;
: ZERO-BORDER? ( ^PDF:index ^annotation ^CURSOR:cursor -- bool )
   {: ix:^ p:^ c:^ :}
   ix p ANNOTATION-COLOUR @ c ANNOTATION-VALUE {: colour:str :}
   colour STR:LEN 0<> if colour c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
      ix c PDF:ELEMENT s" ]" STR:= if true exit then then
   ix p ANNOTATION-STYLE @ c ANNOTATION-VALUE {: style:str :}
   style STR:LEN 0<> if
      ix ix style s" /W" c PDF:MEMBER c ANNOTATION-VALUE
      dup STR:LEN 0= if drop false exit then PDF:REAL
      dup FMATH:FINITE? 0= over 0.0 f< or if PDF:E-SYNTAX throw then 0.0 f= exit
   then
   ix p ANNOTATION-BORDER @ c ANNOTATION-VALUE {: border:str :}
   border STR:LEN 0= if false exit then border c CURSOR:INIT
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   2 0 ?do ix c FINITE-REAL 0.0 f< if PDF:E-SYNTAX throw then loop
   ix c FINITE-REAL dup 0.0 f< if PDF:E-SYNTAX throw then 0.0 f= {: zero:bool :}
   c PDF:TOKEN drop s" ]" STR:= zero and ;
\ Select the authored normal stream, never infer an appearance from /V or
\ /DV. A state dictionary must name the exact selected /AS stream.
: NORMAL-FORM ( ^PDF:index ^annotation ^CURSOR:cursor -- str )
   {: ix:^ p:^ c:^ :}
   ix p ANNOTATION-APPEARANCE @ c ANNOTATION-VALUE {: ap:str :}
   ap STR:LEN 0= if PDF:E-STREAM-FORM throw then
   ix ap s" /N" c PDF:MEMBER {: normal:str :}
   normal STR:LEN 0= if PDF:E-STREAM-FORM throw then
   ix normal c PDF:RESOLVE c PDF:VALUE {: value:str :}
   c PDF:TOKEN drop s" stream" STR:= if normal exit then
   ix p ANNOTATION-STATE @ c ANNOTATION-VALUE {: state:str :}
   state STR:LEN 1 <= if PDF:E-STREAM-FORM throw then
   state STR:DATA c@ 47 <> if PDF:E-STREAM-FORM throw then
   ix value state p ANNOTATION-NAME-BYTES @ DECODED c PDF:MEMBER {: selected:str :}
   selected STR:LEN 0= if state s" /Off" PDF:NAME= if s" " exit then PDF:E-STREAM-FORM throw then
   ix selected c PDF:RESOLVE c PDF:VALUE drop
   c PDF:TOKEN drop s" stream" STR:= 0= if PDF:E-STREAM-FORM throw then selected ;
: STATIC-APPEARANCE? ( str -- bool )
   {: subtype:str :}
   subtype s" /Link" PDF:NAME= subtype s" /FreeText" PDF:NAME= or
   subtype s" /Square" PDF:NAME= or subtype s" /Circle" PDF:NAME= or
   subtype s" /Line" PDF:NAME= or subtype s" /Polygon" PDF:NAME= or subtype s" /PolyLine" PDF:NAME= or
   subtype s" /Highlight" PDF:NAME= or subtype s" /Underline" PDF:NAME= or
   subtype s" /Squiggly" PDF:NAME= or subtype s" /StrikeOut" PDF:NAME= or
   subtype s" /Stamp" PDF:NAME= or subtype s" /Ink" PDF:NAME= or ;
: SAME-DICT? ( str str -- bool )
   {: a:str b:str :} a STR:LEN 0<> a STR:LEN b STR:LEN = and
   a STR:DATA PTR>N b STR:DATA PTR>N = and ;
\ ISO 32000-1 12.5.6.14, Table 183: a Popup is the editing window of
\ its parent, with no own appearance or action. Open controls viewer UI,
\ not the saved page ink. Admit an open overlay only for a linked Text note.
: POPUP-OVERLAY? ( ^PDF:index str str ^CURSOR:cursor -- bool )
   {: ix:^ raw:str owner:str c:^ :}
   ix raw c ANNOTATION-VALUE {: popup:str :} ix owner c ANNOTATION-VALUE {: parent:str :}
   popup STR:LEN 0= parent STR:LEN 0= or if false exit then
   ix ix popup s" /Subtype" c PDF:MEMBER c ANNOTATION-VALUE s" /Popup" PDF:NAME= 0= if false exit then
   ix ix parent s" /Popup" c PDF:MEMBER c ANNOTATION-VALUE popup SAME-DICT? 0= if false exit then
   ix ix popup s" /Parent" c PDF:MEMBER c ANNOTATION-VALUE parent SAME-DICT? 0= if false exit then
   ix ix popup s" /AP" c PDF:MEMBER c ANNOTATION-VALUE STR:LEN 0<> if false exit then
   ix ix popup s" /A" c PDF:MEMBER c ANNOTATION-VALUE STR:LEN 0<> if false exit then
   ix ix popup s" /AA" c PDF:MEMBER c ANNOTATION-VALUE STR:LEN 0<> if false exit then
   ix ix popup s" /OC" c PDF:MEMBER c ANNOTATION-VALUE STR:LEN 0<> if false exit then
   ix ix popup s" /F" c PDF:MEMBER c ANNOTATION-VALUE dup STR:LEN 0= if drop 0 else PDF:UNSIGNED then
   256 and 0<> if false exit then
   ix ix parent s" /Open" c PDF:MEMBER c ANNOTATION-VALUE dup STR:LEN 0= swap s" false" STR:= or 0= if false exit then
   ix ix parent s" /Subtype" c PDF:MEMBER c ANNOTATION-VALUE {: subtype:str :}
   ix ix popup s" /Open" c PDF:MEMBER c ANNOTATION-VALUE {: open:str :}
   open s" true" STR:= if subtype s" /Text" PDF:NAME= exit then
   open STR:LEN 0= open s" false" STR:= or 0= if false exit then
   subtype s" /Text" PDF:NAME= subtype STATIC-APPEARANCE? subtype s" /Link" PDF:NAME= 0= and or ;
: CANONICAL-PAGE? ( ^PDF:index ^PDF:page ^CURSOR:cursor -- bool )
   PDF-GRAPHICS:PAGE-MATRIX 2drop PDF--GRAPHICS-MATRIX:UNMAKE {: a:r b:r c:r d:r e:r f:r :}
   a 1.0 f= b 0.0 f= and c 0.0 f= and d -1.0 f= and ;
: SQUARE-EFFECT ( str str -- )
   {: key:str value:str :}
   key s" /IC" PDF:NAME= key s" /BE" PDF:NAME= or key s" /RD" PDF:NAME= or
   key s" /CA" PDF:NAME= or key s" /ca" PDF:NAME= or key s" /Popup" PDF:NAME= or
   key s" /A" PDF:NAME= or key s" /AA" PDF:NAME= or if PDF:E-STREAM-FORM throw then ;
: ANNOTATION-CHECK ( ^PDF:index ^PDF:page str ^annotation ^CURSOR:cursor [ str box bool -- ] -- )
   {: ix:^ page:^ raw:str p:^ c:^ widget :} p ANNOTATION-RESET
   ix raw c PDF:RESOLVE c [: p ANNOTATION-FIELD ;] PDF:DICT-EACH
   ix ix p ANNOTATION-RECT @ c ANNOTATION-VALUE c RECT-BOX {: rect:box :}
   ix p ANNOTATION-SUBTYPE @ c ANNOTATION-VALUE {: subtype:str :}
   subtype STR:LEN 1 <= if PDF:E-SYNTAX throw then subtype STR:DATA c@ 47 <> if PDF:E-SYNTAX throw then
   ix p ANNOTATION-FLAGS @ c ANNOTATION-VALUE dup STR:LEN 0= if drop 0 else PDF:UNSIGNED then {: flags:n :}
   flags 2 and 0<> if exit then
   flags 32 and 0<> if
      flags 256 and 0<> if PDF:E-STREAM-FORM throw then exit then
   \ Invisible alone is not sufficient; ToggleNoView can depend on interaction.
   flags 256 and 0<> if PDF:E-STREAM-FORM throw then
   ix p ANNOTATION-OPTIONAL @ c ANNOTATION-VALUE STR:LEN 0<> if PDF:E-STREAM-FORM throw then
   subtype s" /Popup" PDF:NAME= if
      ix raw ix raw s" /Parent" c PDF:MEMBER c POPUP-OVERLAY? 0= if PDF:E-STREAM-FORM throw then exit then
   subtype s" /Widget" PDF:NAME= if
      \ Invisible signatures have a point rectangle and no display stream.
      rect BOX-UNMAKE {: x0:r y0:r x1:r y1:r :}
      x0 x1 f= y0 y1 f= and if exit then
      flags 24 and 0<> if PDF:E-STREAM-FORM throw then
      ix c PDF:APPEARANCES {: policy:n :} policy 0< if PDF:E-STREAM-FORM throw then
      ix p ANNOTATION-APPEARANCE @ c ANNOTATION-VALUE STR:LEN 0= if
         raw rect true widget execute exit then
      policy 1 <> if PDF:E-STREAM-FORM throw then
      ix p c NORMAL-FORM dup STR:LEN 0= if drop raw rect true widget execute exit then
      rect false widget execute exit then
   subtype s" /Text" PDF:NAME= if
      \ The note has only its authored icon; its linked popup is a viewer overlay.
      ix ix raw s" /Open" c PDF:MEMBER c ANNOTATION-VALUE
      dup STR:LEN 0= swap s" false" STR:= or 0= if PDF:E-STREAM-FORM throw then
      ix ix raw s" /Popup" c PDF:MEMBER c ANNOTATION-VALUE {: popup:str :}
      popup STR:LEN 0<> if ix popup raw c POPUP-OVERLAY? 0= if PDF:E-STREAM-FORM throw then then
      ix p ANNOTATION-APPEARANCE @ c ANNOTATION-VALUE STR:LEN 0= if PDF:E-STREAM-FORM throw then
      flags 24 and 0<> if ix page c CANONICAL-PAGE? 0= if PDF:E-STREAM-FORM throw then then
      ix p c NORMAL-FORM dup STR:LEN 0= if PDF:E-STREAM-FORM throw then rect false widget execute exit then
   subtype STATIC-APPEARANCE? 0= if PDF:E-STREAM-FORM throw then
   ix p ANNOTATION-APPEARANCE @ c ANNOTATION-VALUE STR:LEN 0<> if
      flags 24 and 0<> if PDF:E-STREAM-FORM throw then
      ix p c NORMAL-FORM dup STR:LEN 0= if PDF:E-STREAM-FORM throw then rect false widget execute exit then
   subtype s" /Square" PDF:NAME= if
      \ ISO 32000-1 12.5.6.8: without border or interior there is no
      \ page ink. Contents belong to the annotation note, not the page.
      flags 68 invert and 0<> if PDF:E-STREAM-FORM throw then
      ix raw c PDF:RESOLVE c [: SQUARE-EFFECT ;] PDF:DICT-EACH
      ix p ANNOTATION-COLOUR @ c ANNOTATION-VALUE STR:LEN 0<> if PDF:E-STREAM-FORM throw then
      ix p ANNOTATION-STYLE @ c ANNOTATION-VALUE STR:LEN 0<> if PDF:E-STREAM-FORM throw then
      ix p ANNOTATION-STATE @ c ANNOTATION-VALUE STR:LEN 0<> if PDF:E-STREAM-FORM throw then
      ix p c ZERO-BORDER? 0= if PDF:E-STREAM-FORM throw then exit then
   subtype s" /Link" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
   ix p c ZERO-BORDER? 0= if PDF:E-STREAM-FORM throw then ;
\ A null in /Annots is no annotation, and so is a reference to an object that
\ is nowhere (ISO 32000-1, 7.3.10).
: ANNOTATIONS-IN ( ^PDF:index ^PDF:page ^CURSOR:cursor ^ARENA:arena [ str box bool -- ] -- )
   {: ix:^ p:^ c:^ a:^ widget :}
   ix p PDF-PAGE:REF @ c PDF:OBJECT c PDF:VALUE {: dict:str :}
   ix dict s" /Annots" c PDF:MEMBER {: raw:str :}
   raw STR:LEN 0= raw s" null" STR:= or if exit then
   ix raw c PDF:RESOLVE
   c PDF:TOKEN drop {: first:str :} first s" null" STR:= if exit then
   first s" [" STR:= 0= if PDF:E-SYNTAX throw then
   a ARENA:ALLOCATOR {: al:^ :}
   al [type] CURSOR:cursor ALLOC:NEW {: value:^ :}
   al [type] annotation ALLOC:NEW {: record:^ :}
   al VEC:NEW-BYTES record ANNOTATION-NAME-BYTES !
   begin 0 TASK:HALT-UNWIND ix c PDF:ELEMENT {: entry:str :}
      entry s" ]" STR:= 0= while
      entry s" null" STR:= 0= if ix p entry record value widget ANNOTATION-CHECK then
   repeat ;
public
: CHECK-ANNOTATIONS ( ^PDF:index ^PDF:page ^ARENA:arena -- )
   {: ix:^ p:^ a:^ :} ix p a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW a
   [: drop 2drop PDF:E-STREAM-FORM throw ;] ANNOTATIONS-IN ;
private
\ PDF 1.7 §12.5.5: transform all four BBox corners by the Form Matrix;
\ fit the resulting bounding rect into the annotation Rect, then multiply
\ this fit by the Form Matrix. The same Form visitor clips and paints it.
: FIT-ANNOTATION ( box PDF-GRAPHICS:matrix box -- PDF-GRAPHICS:matrix )
   {: bounds:box form:PDF-GRAPHICS:matrix rect:box :}
   form PDF--GRAPHICS-MATRIX:UNMAKE {: fa:r fb:r fc:r fd:r fe:r ff:r :}
   fa fd f* fb fc f* f- 0.0 f= if PDF:E-STREAM-FORM throw then
   bounds BOX-UNMAKE {: x0:r y0:r x1:r y1:r :}
   form x0 y0 PDF-GRAPHICS:POINT {: a:r b:r :}
   form x1 y0 PDF-GRAPHICS:POINT {: c:r d:r :}
   form x0 y1 PDF-GRAPHICS:POINT {: e:r f:r :}
   form x1 y1 PDF-GRAPHICS:POINT {: g:r h:r :}
   a c FMATH:FMIN e FMATH:FMIN g FMATH:FMIN {: left:r :}
   b d FMATH:FMIN f FMATH:FMIN h FMATH:FMIN {: bottom:r :}
   a c FMATH:FMAX e FMATH:FMAX g FMATH:FMAX left f- {: width:r :}
   b d FMATH:FMAX f FMATH:FMAX h FMATH:FMAX bottom f- {: height:r :}
   rect BOX-UNMAKE {: rx0:r ry0:r rx1:r ry1:r :}
   width FMATH:FINITE? height FMATH:FINITE? and width 0.0 f> and height 0.0 f> and
   rx1 rx0 f> and ry1 ry0 f> and 0= if PDF:E-STREAM-FORM throw then
   rx1 rx0 f- width f/ {: sx:r :} ry1 ry0 f- height f/ {: sy:r :}
   rx0 sx left f* f- {: tx:r :} ry0 sy bottom f* f- {: ty:r :}
   sx FMATH:FINITE? sy FMATH:FINITE? and tx FMATH:FINITE? and ty FMATH:FINITE? and
   sx 0.0 f> and sy 0.0 f> and 0= if PDF:E-STREAM-FORM throw then
   sx 0.0 0.0 sy tx ty PDF--GRAPHICS-MATRIX:MAKE form PDF-GRAPHICS:PRODUCT ;
: APPEARANCE-IN ( str box ^page-state [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] ^ARENA:arena -- )
   {: raw:str rect:box page:^ resolve sink paint images check a:^ :}
   page PAGE-STATE-INDEX @ {: ix:^ :}
   ix page PAGE-STATE-RESOURCES @ page PAGE-STATE-ANCESTORS @ page PAGE-STATE-SCOPES @
   page PAGE-STATE-OWNER @ a NEW {: parent:^ :}
   true parent PAGE-STATE-STRICT-PAINT ! page PAGE-STATE-SPACE @ parent PAGE-STATE-SPACE !
   page PAGE-STATE-KNOCKS @ parent PAGE-STATE-KNOCKS !
   \ ISO 32000-1 12.5.5 defines a selected annotation appearance as a
   \ form. Its role supplies omitted tags; conflicting tags still refuse.
   raw s" /Subtype" parent GET parent RESOLVED
   dup STR:LEN 0= over s" null" STR:= or swap s" /Form" PDF:NAME= or 0= if PDF:E-STREAM-FORM throw then
   raw s" /Type" parent GET parent RESOLVED
   dup STR:LEN 0= over s" null" STR:= or swap s" /XObject" PDF:NAME= or 0= if PDF:E-STREAM-FORM throw then
   raw s" /OC" parent REFUSE-MEMBER
   raw parent PAGE-STATE-CURSOR @ PDF:REF-OF {: ref:PDF:reference :}
   raw s" /BBox" parent GET parent BBOX {: bounds:box :}
   raw s" /Matrix" parent GET parent FORM-MATRIX {: form:PDF-GRAPHICS:matrix :}
   bounds form rect FIT-ANNOTATION {: fitted:PDF-GRAPHICS:matrix :}
   a ARENA:ALLOCATOR [type] xobject ALLOC:NEW {: row:^ :}
   ref row XOBJECT-REF ! bounds row XOBJECT-BOUNDS ! fitted row XOBJECT-TRANSFORM !
   raw s" /Resources" parent GET {: own:str :}
   own parent PRESENT? if own row XOBJECT-RESOURCES ! then
   raw s" /Group" parent GET parent PRESENT? if raw row XOBJECT-GROUP ! then
   false row XOBJECT-IS-IMAGE !
   row parent [: [: resolve sink paint images check STREAMED-OP ;]
      [: resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] check OP ;] paint row XOBJECT-GROUP @ FORM-STREAMED ;] FORM-WITH ;
: APPEARANCE ( str box ^page-state [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] -- )
   {: raw:str rect:box page:^ resolve sink paint images check :}
   ARENA:NEW {: a:^ :}
   [: raw rect page resolve sink paint images check a APPEARANCE-IN ;] [: a ARENA:RELEASE ;] finally ;
\ Field dictionaries share the resource map of the page, including common
\ parent dictionaries. A /Kids array is skipped once per mapped parent.
: FIELD-MAP ( str ^page-state -- ^n n )
   {: raw:str s:^ :} s PAGE-STATE-SCOPES @ {: k:^ :}
   s PAGE-STATE-CURSOR @ {: c:^ :} s PAGE-STATE-NAME-BYTES @ {: buf:^ :}
   s PAGE-STATE-INDEX @ raw c PLACE {: place:n :}
   place s" " k SCOPES-PLACES @ buf FIND dup 0< if drop
      raw c k SCOPES-MAPS @ k SCOPES-ROWS @ buf READ-MAP
      dup place s" " k SCOPES-PLACES buf s PAGE-STATE-OWNER @ ARENA:ALLOCATOR KEEP
   then k SCOPES-MAPS @ swap VEC:AT @ place ;
: FIELD-ENTRY ( str ^n ^page-state -- str )
   {: key:str map:^ s:^ :} key map s PAGE-STATE-NAME-BYTES @ NAMED dup 0< if drop s" " exit then s ROW-TEXT ;
: NONNULL ( str ^page-state -- str )
   RESOLVED dup s" null" STR:= if drop s" " then ;
: FIELD-INHERITED ( str str ^page-state ^VEC:vector<n> -- str )
   {: start:str key:str s:^ seen:^ :} seen 0 VEC:RESIZE-N
   start begin {: raw:str :} raw STR:LEN 0= if s" " exit then
      raw s FIELD-MAP {: map:^ place:n :}
      seen VEC:COUNT 0 ?do seen i VEC:AT @ place = if PDF:E-REFERENCE throw then loop
      place seen VEC:PUSH !
      key map s FIELD-ENTRY s NONNULL dup STR:LEN 0<> if exit then drop
      s" /Parent" map s FIELD-ENTRY dup s" null" STR:= if drop s" " then
   again ;
: FIELD-UNSIGNED ( str -- n ) dup STR:LEN 0= if drop 0 else PDF:UNSIGNED then ;
: EMPTY-VALUE? ( str -- bool )
   dup STR:LEN 0= over s" ()" STR:= or swap s" <>" STR:= or ;
: FIELD-STRING ( str ^page-state ^VEC:vector<u8> -- str )
   {: raw:str s:^ bytes:^ :} bytes 0 VEC:RESIZE-N
   raw STR:LEN 0= if s" " exit then
   s PAGE-STATE-CURSOR @ {: c:^ :} raw c CURSOR:INIT c PDF:TOKEN bytes PDF-CONTENT:STRING+
   bytes VEC:BYTES ;
: ASCII-FIELD? ( str -- bool )
   {: text:str :} text STR:LEN 0 ?do text STR:DATA i + c@ dup 32 < swap 126 > or if false unloop exit then loop true ;
\ A native normal appearance for text needs its actual font and its current
\ nonstroking color; an arbitrary default-appearance program is not inferred.
: DEFAULT-APPEARANCE ( str ^page-state ^VEC:vector<u8> -- str r PDF-GRAPHICS:colour )
   {: da:str s:^ bytes:^ :} da s bytes FIELD-STRING {: content:str :}
   s PAGE-STATE-CURSOR @ {: c:^ :} content c CURSOR:INIT
   c PDF:TOKEN {: name:str kind:PDF:token-kind :} kind KIND 2 <> if PDF:E-STREAM-FORM throw then
   c PDF:TOKEN drop PDF:REAL {: size:r :} size FMATH:FINITE? 0= size 0.0 f<= or if PDF:E-STREAM-FORM throw then
   c PDF:TOKEN drop s" Tf" STR:= 0= if PDF:E-STREAM-FORM throw then
   c PDF:TOKEN {: v:str vk:PDF:token-kind :}
   vk KIND 0= if name size 1 0.0 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE exit then
   v PDF:REAL {: gray:r :} gray FMATH:FINITE? 0= gray 0.0 f< or gray 1.0 f> or if PDF:E-STREAM-FORM throw then
   c PDF:TOKEN drop s" g" STR:= 0= if PDF:E-STREAM-FORM throw then
   c PDF:TOKEN nip KIND 0<> if PDF:E-STREAM-FORM throw then
   name size 1 gray 0.0 0.0 0.0 PDF--GRAPHICS-COLOUR:MAKE ;
: RAW-ABSENT? ( str -- bool ) dup STR:LEN 0= swap s" null" STR:= or ;
\ The selected WinAnsi font maps printable ASCII PDF text strings without
\ conversion or custom CMaps. For base Helvetica use its standard AFM metrics;
\ declared vertical metrics take precedence for other WinAnsi simple faces.
: FIELD-FONT ( str str ^page-state -- r r )
   {: name:str resources:str s:^ :}
   resources s FIELD-MAP drop {: resources-map:^ :}
   s" /Font" resources-map s FIELD-ENTRY {: table:str :}
   table RAW-ABSENT? if PDF:E-STREAM-FORM throw then
   table s FIELD-MAP drop {: font-map:^ :}
   name font-map s FIELD-ENTRY {: font:str :}
   font RAW-ABSENT? if PDF:E-STREAM-FORM throw then
   font s FIELD-MAP drop {: face:^ :}
   s" /Subtype" face s FIELD-ENTRY s NONNULL {: subtype:str :}
   subtype s" /Type1" PDF:NAME= subtype s" /TrueType" PDF:NAME= or 0= if PDF:E-STREAM-FORM throw then
   s" /Encoding" face s FIELD-ENTRY s NONNULL s" /WinAnsiEncoding" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
   s" /ToUnicode" face s FIELD-ENTRY s NONNULL STR:LEN 0<> if PDF:E-STREAM-FORM throw then
   s" /FontDescriptor" face s FIELD-ENTRY {: descriptor:str :}
   descriptor RAW-ABSENT? if
      s" /BaseFont" face s FIELD-ENTRY s NONNULL s" /Helvetica" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
      718.0 -207.0 exit then
   descriptor s FIELD-MAP drop {: metrics:^ :}
   s" /Ascent" metrics s FIELD-ENTRY s NONNULL dup STR:LEN 0= if PDF:E-STREAM-FORM throw then PDF:REAL {: up:r :}
   s" /Descent" metrics s FIELD-ENTRY s NONNULL dup STR:LEN 0= if PDF:E-STREAM-FORM throw then PDF:REAL {: down:r :}
   up FMATH:FINITE? down FMATH:FINITE? and up 0.0 f> and down 0.0 f<= and 0= if PDF:E-STREAM-FORM throw then up down ;
: EMPTY-ARRAY? ( str ^page-state -- bool )
   {: raw:str s:^ :} raw STR:LEN 0= if true exit then
   s PAGE-STATE-CURSOR @ {: c:^ :} raw c CURSOR:INIT
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop s" ]" STR:= ;
\ Plain combo options have identical export and display strings. Only an
\ unambiguous exact selected string is synthesized, never a paired option.
: COMBO-LABEL? ( str str ^page-state -- bool )
   {: options:str value:str s:^ :} options STR:LEN 0= if false exit then
   s PAGE-STATE-CURSOR @ {: c:^ :} options c CURSOR:INIT
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   0 begin {: matches:n :} 0 TASK:HALT-UNWIND s PAGE-STATE-INDEX @ c PDF:ELEMENT {: item:str :}
      item s" ]" STR:= if matches 1 = exit then
      item STR:LEN 0= if PDF:E-SYNTAX throw then
      item STR:DATA c@ 40 <> if false exit then
      matches item value STR:= if 1+ then
   again ;
: MK-EMPTY? ( str bool ^page-state -- bool )
   {: raw:str off:bool s:^ :} raw STR:LEN 0= if true exit then
   raw s FIELD-MAP drop {: map:^ :}
   s" /BG" map s FIELD-ENTRY s NONNULL s EMPTY-ARRAY? 0= if false exit then
   s" /BC" map s FIELD-ENTRY s NONNULL s EMPTY-ARRAY? 0= if false exit then
   s" /R" map s FIELD-ENTRY s NONNULL dup STR:LEN 0<> if
      PDF:REAL 0.0 f= 0= if false exit then else drop then
   \ Only these keys can be present without introducing a normal caption,
   \ icon, or other unimplemented appearance property.
   0 s" /BG" map s PAGE-STATE-NAME-BYTES @ NAMED 0 >= if 1+ then
   s" /BC" map s PAGE-STATE-NAME-BYTES @ NAMED 0 >= if 1+ then
   s" /R" map s PAGE-STATE-NAME-BYTES @ NAMED 0 >= if 1+ then
   off if s" /CA" map s PAGE-STATE-NAME-BYTES @ NAMED 0 >= if 1+ then then
   map MAP:COUNT@ COUNT>N = ;
: BORDER-EMPTY? ( str ^page-state -- bool )
   {: raw:str s:^ :}
   raw s" /C" s GET s NONNULL s EMPTY-ARRAY? 0= if false exit then
   raw s" /BS" s GET s NONNULL {: style:str :}
   style STR:LEN 0<> if
      style s" /W" s GET s NONNULL dup STR:LEN 0= if drop false exit then PDF:REAL {: width:r :}
      width 0.0 f= if true exit then
      \ A width-one underline with no border colour has no visible stroke.
      width 1.0 f= style s" /S" s GET s NONNULL s" /U" PDF:NAME= and
      style s FIELD-MAP drop MAP:COUNT@ COUNT>N 2 = and
      raw s" /Border" s GET s NONNULL STR:LEN 0= and exit then
   raw s" /Border" s GET s NONNULL {: border:str :}
   border STR:LEN 0= if true exit then
   s PAGE-STATE-CURSOR @ {: c:^ :} border c CURSOR:INIT
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   2 0 ?do s PAGE-STATE-INDEX @ c FINITE-REAL 0.0 f< if PDF:E-SYNTAX throw then loop
   s PAGE-STATE-INDEX @ c FINITE-REAL 0.0 f= ;
: UNSTYLED ( str bool ^page-state -- )
   {: raw:str off:bool s:^ :}
   raw s" /MK" s GET s NONNULL off s MK-EMPTY? 0= if PDF:E-STREAM-FORM throw then
   raw s BORDER-EMPTY? 0= if PDF:E-STREAM-FORM throw then
   raw s" /CA" s REFUSE-MEMBER ;
\ ISO 32000-1 12.7.4.2.3 permits an omitted Off appearance. Do not select
\ another normal stream or suppress a conflicting on state. An off radio
\ widget may have a different sibling selected by its parent's value.
: OFF-UNDRAWN ( str ^page-state ^VEC:vector<n> -- )
   {: raw:str s:^ seen:^ :}
   raw s" /AS" s GET s NONNULL s" /Off" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
   raw s" /Ff" s seen FIELD-INHERITED FIELD-UNSIGNED {: flags:n :}
   flags 65536 and 0<> if PDF:E-STREAM-FORM throw then
   raw s" /V" s seen FIELD-INHERITED {: value:str :}
   value STR:LEN 0= value s" /Off" PDF:NAME= or {: off:bool :}
   raw s" /AP" s GET s NONNULL {: ap:str :}
   \ A blank unchecked checkbox with no styling and no AP has no ink.
   ap STR:LEN 0= if off flags 32768 and 0= and if exit then PDF:E-STREAM-FORM throw then
   off if exit then
   ap s" /N" s GET s NONNULL {: normal:str :}
   flags 32768 and 0= if PDF:E-STREAM-FORM throw then
   value STR:DATA c@ 47 <> if PDF:E-STREAM-FORM throw then
   s PAGE-STATE-INDEX @ normal value s PAGE-STATE-NAME-BYTES @ DECODED s PAGE-STATE-CURSOR @ PDF:MEMBER STR:LEN 0<> if PDF:E-STREAM-FORM throw then ;
: FIELD-PIECE ( str bool n ^page-state r [ str ^text-state PDF-GRAPHICS:matrix -- r ] -- )
   {: part:str final:bool serial:n s:^ right:r sink :} part ASCII-FIELD? 0= if PDF:E-STREAM-FORM throw then
   part final serial s sink SHOW-CHUNK
   \ A range or page is usable only on a successful visitor return. Refuse
   \ instead of publishing clipped generated field text as a complete value.
   s PAGE-STATE-TEXT-MATRIX PDF--GRAPHICS-MATRIX:E @
   dup FMATH:FINITE? 0= swap right f> or if PDF:E-STREAM-FORM throw then ;
: SHOW-FIELD ( str ^page-state r [ str ^text-state PDF-GRAPHICS:matrix -- r ] ^ARENA:arena -- )
   {: raw:str s:^ right:r sink a:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   raw c CURSOR:INIT c PDF:TOKEN {: token:str kind:PDF:token-kind :}
   a PDF-CONTENT:DECODER {: decoder:^ :} kind decoder PDF-CONTENT:DECODE-START
   NEW-SHOW {: serial:n :}
   token STR:LEN {: count:n :} 0 begin dup count < while {: at:n :} 0 TASK:HALT-UNWIND
      count at - 8192 min {: take:n :} token at take STR:SLICE at take + count = decoder
      [: serial s right sink FIELD-PIECE ;] PDF-CONTENT:DECODE-FEED-FINAL at take +
   repeat drop ;
: PAINT-FIELD ( str str box ^page-state ^VEC:vector<n> [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ str -- ] ^ARENA:arena -- )
   {: raw:str value:str rect:box page:^ seen:^ resolve sink paint check a:^ :}
   page PAGE-STATE-INDEX @ {: ix:^ :}
   ix s" " page PAGE-STATE-ANCESTORS @ page PAGE-STATE-SCOPES @ page PAGE-STATE-OWNER @ a NEW {: parent:^ :}
   true parent PAGE-STATE-STRICT-PAINT !
   ix parent PAGE-STATE-CURSOR @ PDF:ACROFORM-DEFAULTS {: default-da:str form-resources:str default-q:str :}
   raw s" /DA" parent seen FIELD-INHERITED dup STR:LEN 0= if drop default-da parent NONNULL then {: da:str :}
   raw s" /Q" parent seen FIELD-INHERITED dup STR:LEN 0= if drop default-q parent NONNULL then FIELD-UNSIGNED 0<> if PDF:E-STREAM-FORM throw then
   \ A missing AcroForm resource dictionary can resolve the explicitly named
   \ font in this page's resources, never a conflicting form dictionary.
   form-resources RAW-ABSENT? if page PAGE-STATE-RESOURCES @ else form-resources then {: resources:str :}
   resources RAW-ABSENT? if PDF:E-STREAM-FORM throw then
   a ARENA:ALLOCATOR VEC:NEW-BYTES {: da-bytes:^ :} da parent da-bytes DEFAULT-APPEARANCE {: name:str size:r color:PDF-GRAPHICS:colour :}
   name resources parent FIELD-FONT {: ascent:r descent:r :}
   rect BOX-UNMAKE {: x0:r y0:r x1:r y1:r :}
   x1 x0 f- 4.0 f<= y1 y0 f<= or size ascent descent f- f* 1000.0 f/ y1 y0 f- f> or if PDF:E-STREAM-FORM throw then
   \ The typographic ascent/descent box is centered in the field rectangle;
   \ this is the generated appearance's baseline, rather than a guessed glyph box.
   y0 y1 f+ 2.0 f/ size ascent descent f+ f* 2000.0 f/ f- {: baseline:r :}
   parent resources PDF-GRAPHICS:IDENTITY rect 0 paint a FORM-START {: s:^ ctm:PDF-GRAPHICS:matrix :}
   a PDF-CONTENT:OPERANDS {: none:^ :}
   s" BT" none s resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] check OP
   s" Tf" check execute name resources resolve execute dup 0< if PDF:E-REFERENCE throw then s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:FONT !
   size s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:SIZE !
   s" g" check execute color s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT PDF--GRAPHICS-STYLE:FILL !
   s" Tm" check execute PDF-GRAPHICS:IDENTITY x0 2.0 f+ baseline PDF-GRAPHICS:MOVE s PAGE-STATE-TEXT-MATRIX !
   s" Tj" check execute value s x1 2.0 f- sink a SHOW-FIELD
   s" ET" none s resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] check OP
   s ctm paint FORM-DONE ;
\ Read the saved appearance, not an interactive recalculation. Merely
\ declaring a field event cannot paint a saved blank widget. Recognize
\ the event dictionaries without reading or running their action programs.
: ACTION-ENTRY ( str ^n ^page-state -- n )
   {: key:str map:^ s:^ :} key map s FIELD-ENTRY s NONNULL
   s" <<" STR:STARTS-WITH? if 1 else 0 then ;
: BLANK-ACTIONS? ( str ^page-state -- bool )
   {: raw:str s:^ :} raw STR:LEN 0= if true exit then
   raw s FIELD-MAP drop {: map:^ :}
   s" /C" map s ACTION-ENTRY s" /D" map s ACTION-ENTRY +
   s" /F" map s ACTION-ENTRY + s" /K" map s ACTION-ENTRY +
   map MAP:COUNT@ COUNT>N = ;
: MISSING-IN ( str box ^page-state [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ str -- ] ^ARENA:arena -- )
   {: raw:str rect:box s:^ resolve sink paint check a:^ :}
   a ARENA:ALLOCATOR {: al:^ :} al 0 [type] n VEC:NEW {: seen:^ :}
   raw s" /FT" s seen FIELD-INHERITED {: kind:str :}
   s PAGE-STATE-INDEX @ s PAGE-STATE-CURSOR @ PDF:AUTHORED-APPEARANCES? {: authored:bool :}
   authored 0= kind s" /Tx" PDF:NAME= 0= kind s" /Sig" PDF:NAME= 0= and and if PDF:E-STREAM-FORM throw then
   kind s" /Btn" PDF:NAME= if raw true s UNSTYLED raw s seen OFF-UNDRAWN exit then
   raw false s UNSTYLED
   raw s" /Ff" s seen FIELD-INHERITED FIELD-UNSIGNED {: flags:n :}
   kind s" /Sig" PDF:NAME= if
      flags 0= raw s" /V" s seen FIELD-INHERITED STR:LEN 0= and
      raw s" /AA" s seen FIELD-INHERITED STR:LEN 0= and if exit then PDF:E-STREAM-FORM throw then
   \ DoNotScroll (bit 24) only governs editing; FIELD-PIECE still checks fit.
   kind s" /Tx" PDF:NAME= if flags 14684167 invert and 0<> if PDF:E-STREAM-FORM throw then
   else kind s" /Ch" PDF:NAME= 0= flags 131072 and 0= or flags 2097152 and 0<> or if PDF:E-STREAM-FORM throw then
      raw s" /I" s seen FIELD-INHERITED s EMPTY-ARRAY? 0= if PDF:E-STREAM-FORM throw then then
   raw s" /RV" s seen FIELD-INHERITED STR:LEN 0<> if PDF:E-STREAM-FORM throw then
   raw s" /AA" s seen FIELD-INHERITED {: actions:str :}
   raw s" /V" s seen FIELD-INHERITED {: value:str :}
   value EMPTY-VALUE? if
      actions STR:LEN 0= if exit then
      kind s" /Tx" PDF:NAME= authored and value STR:LEN 0= and
      raw s" /DV" s seen FIELD-INHERITED STR:LEN 0= and
      actions s BLANK-ACTIONS? and 0= if PDF:E-STREAM-FORM throw then exit then
   actions STR:LEN 0<> if PDF:E-STREAM-FORM throw then
   authored 0= if PDF:E-STREAM-FORM throw then
   kind s" /Tx" PDF:NAME= if flags 4096 and 0<> if PDF:E-STREAM-FORM throw then
   else flags 131079 invert and 0<> if PDF:E-STREAM-FORM throw then
      raw s" /Opt" s seen FIELD-INHERITED value s COMBO-LABEL? 0= if PDF:E-STREAM-FORM throw then then
   raw value rect s seen resolve sink paint check a PAINT-FIELD ;
: MISSING ( str box ^page-state [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ str -- ] -- )
   {: raw:str rect:box s:^ resolve sink paint check :} ARENA:NEW {: a:^ :}
   [: raw rect s resolve sink paint check a MISSING-IN ;] [: a ARENA:RELEASE ;] finally ;
: STREAMED-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] bool ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink paint images check strict:bool a:^ :}
   a ARENA:ALLOCATOR 0 [type] PDF:reference VEC:NEW {: path:^ :}
   ix p PDF-PAGE:RESOURCES @ path a SCOPES-NEW a a NEW {: s:^ :} s a STREAM-INIT
   strict s PAGE-STATE-STRICT-PAINT ! strict if p s CHECK-PAGE s 8 paint PAGE-SCOPE then
   ix p [: s resolve sink paint images check STREAMED-OP ;] PDF-CONTENT:OPERATORS-STREAMED
   s [: resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] check OP ;] a CLOSE
   strict if s 16 paint PAGE-SCOPE
      ix p a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW a
      [: if s resolve sink paint check MISSING else s resolve sink paint images check APPEARANCE then ;] ANNOTATIONS-IN then ;
public
\ Checked page visitor with bounded string and TJ operand storage. Glyph
\ input is delivered in even chunks (except the final chunk of a string).
\ The operator check runs before any of its effects, including nested Forms.
\ The image callback also borrows the current paint style (for stencils).
\ Besides a path's flags (PDF-GRAPHICS:ARITY) the paint callback gets 8 and 16
\ where a scope opens and closes, and 32 and 64 where a group drawn in part does:
\ 32 with the path that clips it, in the style whose fill alpha it is drawn with.
\ 128 and 256 open and close a soft mask's group, whose paint, pictures and text make
\ the mask and are themselves not on the page: the path given with 128 clips them all
\ away. Its style's fill is what the group lies on, and its luminosity masks where
\ that is opaque, its alpha where that is clear. 160 is 32 for a group under the mask
\ painted last in the scopes open then.
: PAGE-VISIT-PAINTED ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] -- )
   {: ix:^ p:^ resolve sink paint images check :} ARENA:NEW {: a:^ :}
   [: ix p resolve sink paint images check true a STREAMED-IN ;] [: a ARENA:RELEASE ;] finally ;
: PAGE-VISIT-STREAMED ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] [ str -- ] -- )
   {: ix:^ p:^ resolve sink paint images check :}
   ARENA:NEW {: a:^ :}
   [: ix p resolve sink paint [: drop images execute ;] check false a STREAMED-IN ;] [: a ARENA:RELEASE ;] finally ;
;package
