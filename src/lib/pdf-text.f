\ Page-local PDF text interpreter. Fonts are resolved by the caller; the
\ glyph sink supplies the actual horizontal advance, including character
\ and word spacing but before horizontal scaling. No display list is kept.
require src/lib/pdf-content.f
require src/lib/pdf-graphics.f
require src/lib/pdf.f
require src/lib/cursor.f
require src/lib/arena.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/string.f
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
   FIELD scope str
   FIELD name str
   FIELD ref PDF:reference
   FIELD resources str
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
   FIELD scope str
   FIELD name str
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
;STRUCTURE
STRUCTURE saved-state DERIVE addr
   FIELD graphics text-state
   FIELD dash-arena ^ARENA:arena
;STRUCTURE
STRUCTURE page-state DERIVE addr
   FIELD owner ^ARENA:arena
   FIELD objects ^VEC:vector<^xobject>
   FIELD index ^PDF:index
   FIELD resources str
   FIELD ancestors ^VEC:vector<PDF:reference>
   FIELD cursor ^CURSOR:cursor
   FIELD dict-cursor ^CURSOR:cursor
   FIELD name-bytes ^VEC:vector<u8>
   FIELD ext-states ^VEC:vector<^ext-state>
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
: DROP-DASH ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-DASH-ARENA @ dup NULL-PTR <> if ARENA:RELEASE else drop then
   NULL-PTR s PAGE-STATE-DASH-ARENA ! ;
: DISPOSE-STATE ( ^u8 -- )
   >PAGE-STATE {: s:^ :} s DROP-DASH
   s PAGE-STATE-STACK @ dup NULL-PTR = if drop exit then {: stack:^ :}
   stack VEC:COUNT 0 ?do stack i VEC:AT SAVED-STATE-DASH-ARENA @ dup NULL-PTR <> if ARENA:RELEASE else drop then loop ;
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
: NEW ( ^PDF:index str ^VEC:vector<PDF:reference> ^VEC:vector<^xobject> ^ARENA:arena ^ARENA:arena -- ^page-state )
   {: ix:^ resources:str ancestors:^ objects:^ owner:^ a:^ :}
   a [type] page-state width>n [: DISPOSE-STATE ;] ARENA:ALLOC-DISPOSE drop >PAGE-STATE {: s:^ :}
   ix s PAGE-STATE-INDEX ! resources s PAGE-STATE-RESOURCES ! ancestors s PAGE-STATE-ANCESTORS !
   objects s PAGE-STATE-OBJECTS ! owner s PAGE-STATE-OWNER !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW s PAGE-STATE-CURSOR !
   a ARENA:ALLOCATOR [type] CURSOR:cursor ALLOC:NEW s PAGE-STATE-DICT-CURSOR !
   a ARENA:ALLOCATOR VEC:NEW-BYTES s PAGE-STATE-NAME-BYTES !
   a ARENA:ALLOCATOR 0 [type] ^ext-state VEC:NEW s PAGE-STATE-EXT-STATES !
   PDF-GRAPHICS:IDENTITY PDF-GRAPHICS:DEFAULT -1 0.0 0.0 0.0 1.0 0.0 0.0 0 true false PDF--TEXT-TEXT--STATE:MAKE s PAGE-STATE-GRAPHICS !
   PDF-GRAPHICS:IDENTITY s PAGE-STATE-TEXT-MATRIX ! PDF-GRAPHICS:IDENTITY s PAGE-STATE-LINE-MATRIX !
   a ARENA:ALLOCATOR 0 [type] saved-state VEC:NEW s PAGE-STATE-STACK !
   a ARENA:ALLOCATOR VEC:NEW-BYTES s PAGE-STATE-GLYPHS !
   a PDF-GRAPHICS:NEW s PAGE-STATE-PAINT-PATH !
   false s PAGE-STATE-INSIDE ! s ;
: SAVE ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-STACK @ VEC:PUSH {: saved:^ :}
   s PAGE-STATE-GRAPHICS @ saved SAVED-STATE-GRAPHICS !
   s PAGE-STATE-DASH-ARENA @ saved SAVED-STATE-DASH-ARENA !
   NULL-PTR s PAGE-STATE-DASH-ARENA ! ;
: RESTORE ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-STACK @ {: stack:^ :}
   stack VEC:COUNT dup 0= if PDF:E-SYNTAX throw then 1- {: idx:n :}
   stack idx VEC:AT {: saved:^ :}
   s DROP-DASH saved SAVED-STATE-GRAPHICS @ s PAGE-STATE-GRAPHICS !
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
: CHECK-END ( ^page-state -- )
   {: s:^ :} s PAGE-STATE-INSIDE @ s PAGE-STATE-STACK @ VEC:COUNT 0<> or s PAGE-STATE-PAINT-PATH @ PDF-GRAPHICS:COUNT 0<> or if PDF:E-SYNTAX throw then ;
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
: EXT-BLEND? ( str ^CURSOR:cursor -- bool )
   {: raw:str c:^ :}
   raw s" /Normal" PDF:NAME= raw s" /Compatible" PDF:NAME= or if true exit then
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if false exit then
   c PDF:TOKEN drop {: first:str :}
   first s" /Normal" PDF:NAME= first s" /Compatible" PDF:NAME= or {: normal:bool :}
   begin c PDF:TOKEN {: next:str kind:PDF:token-kind :}
      next s" ]" STR:= if c PDF:TOKEN drop STR:LEN 0= normal and exit then
      kind KIND 2 <> if false exit then
   again ;
: EXT-DASH ( str ^page-state -- ^VEC:vector<r> r )
   {: raw:str s:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   raw c CURSOR:INIT c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-OWNER @ ARENA:ALLOCATOR 0 [type] r VEC:NEW {: values:^ :}
   begin c PDF:TOKEN {: token:str kind:PDF:token-kind :} kind KIND 6 <> while
      kind KIND 1 <> if PDF:E-SYNTAX throw then token PDF:REAL values VEC:PUSH !
   repeat
   c PDF:TOKEN {: phase-value:str phase-kind:PDF:token-kind :}
   phase-kind KIND 1 <> if PDF:E-SYNTAX throw then phase-value PDF:REAL {: phase:r :}
   c PDF:TOKEN drop s" ]" STR:= 0= c PDF:TOKEN drop STR:LEN 0<> or if PDF:E-SYNTAX throw then
   values phase DASH-CHECK
   values VEC:COUNT 0= if NULL-PTR 0.0 else values phase then ;
: EXT-MEMBER ( str str str ^ext-state ^page-state -- )
   {: key:str raw:str dict:str ext:^ s:^ :}
   key s" /TR" PDF:NAME= if dict s" /TR2" s GET s PRESENT? if exit then then
   key s" /BG" PDF:NAME= if dict s" /BG2" s GET s PRESENT? if exit then then
   key s" /UCR" PDF:NAME= if dict s" /UCR2" s GET s PRESENT? if exit then then
   raw s RESOLVED {: value:str :}
   value s" null" STR:= if exit then
   key s" /Type" PDF:NAME= if value s" /ExtGState" PDF:NAME= EXT-DEFAULT exit then
   key s" /LW" PDF:NAME= if value PDF:REAL dup 0.0 f< if PDF:E-SYNTAX throw then ext EXT-STATE-WIDTH ! 1 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /LC" PDF:NAME= if value EXT-ENUM ext EXT-STATE-CAP ! 2 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /LJ" PDF:NAME= if value EXT-ENUM ext EXT-STATE-JOIN ! 4 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /ML" PDF:NAME= if value PDF:REAL dup 1.0 f< if PDF:E-SYNTAX throw then ext EXT-STATE-MITER ! 8 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /FL" PDF:NAME= if value PDF:REAL dup 0.0 f< over 100.0 f> or if PDF:E-SYNTAX throw then ext EXT-STATE-FLATNESS ! 16 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /CA" PDF:NAME= if value EXT-ALPHA ext EXT-STATE-STROKE-ALPHA ! 64 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /ca" PDF:NAME= if value EXT-ALPHA ext EXT-STATE-FILL-ALPHA ! 128 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /BM" PDF:NAME= if value s PAGE-STATE-CURSOR @ EXT-BLEND? EXT-DEFAULT exit then
   key s" /SMask" PDF:NAME= if value s" /None" PDF:NAME= EXT-DEFAULT exit then
   key s" /AIS" PDF:NAME= key s" /OP" PDF:NAME= or key s" /op" PDF:NAME= or key s" /SA" PDF:NAME= or
   if value s" false" STR:= EXT-DEFAULT exit then
   key s" /TK" PDF:NAME= if value s" true" STR:= value s" false" STR:= or EXT-DEFAULT
      value s" true" STR:= ext EXT-STATE-KNOCKOUT !
      32 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /OPM" PDF:NAME= if value PDF:UNSIGNED 0= EXT-DEFAULT exit then
   key s" /RI" PDF:NAME= if value s" /RelativeColorimetric" PDF:NAME= EXT-DEFAULT exit then
   key s" /D" PDF:NAME= if value s EXT-DASH ext EXT-STATE-PHASE ! ext EXT-STATE-DASH !
      256 ext EXT-STATE-CHANGED @ or ext EXT-STATE-CHANGED ! exit then
   key s" /TR" PDF:NAME= if value s" /Identity" PDF:NAME= EXT-DEFAULT exit then
   key s" /TR2" PDF:NAME=
   if value s" /Identity" PDF:NAME= value s" /Default" PDF:NAME= or EXT-DEFAULT exit then
   key s" /HT" PDF:NAME= key s" /BG2" PDF:NAME= or key s" /UCR2" PDF:NAME= or
   if value s" /Default" PDF:NAME= EXT-DEFAULT exit then
   key s" /SM" PDF:NAME= if value PDF:REAL dup 0.0 f< swap 1.0 f> or 0= EXT-DEFAULT exit then
   PDF:E-STREAM-FORM throw ;
: NAME-KEY ( str ^page-state -- str )
   {: raw:str s:^ :} raw 35 STR:COUNT-CHAR 0= if raw exit then
   s PAGE-STATE-NAME-BYTES @ {: bytes:^ :} bytes 0 VEC:RESIZE-N raw bytes PDF:NAME+ bytes VEC:BYTES ;
: EXT-CACHE ( str ^page-state -- ^ext-state )
   {: name:str s:^ :} s PAGE-STATE-EXT-STATES @ {: known:^ :}
   s PAGE-STATE-RESOURCES @ {: scope:str :}
   known VEC:COUNT 0 ?do known i VEC:AT @ {: old:^ :}
      old EXT-STATE-SCOPE @ scope STR:= old EXT-STATE-NAME @ name STR:= and if old unloop exit then loop
   scope s" /ExtGState" s GET s RESOLVED {: states:str :}
   states STR:LEN 0= if PDF:E-REFERENCE throw then states name s GET s RESOLVED {: raw:str :}
   raw STR:LEN 0= if PDF:E-REFERENCE throw then
   s PAGE-STATE-OWNER @ {: owner:^ :}
   owner ARENA:ALLOCATOR [type] ext-state ALLOC:NEW {: ext:^ :}
   scope ext EXT-STATE-SCOPE ! name owner ARENA:COPY ext EXT-STATE-NAME !
   raw s PAGE-STATE-DICT-CURSOR @ CURSOR:INIT
   s PAGE-STATE-DICT-CURSOR @ [: raw ext s EXT-MEMBER ;] PDF:DICT-EACH
   ext known VEC:PUSH ! ext ;
: EXT-APPLY ( ^PDF-CONTENT:operands ^page-state -- )
   {: o:^ s:^ :} 0 TASK:HALT-UNWIND o 1 COUNT= o 0 PDF-CONTENT:OPERAND {: name:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then name s NAME-KEY s EXT-CACHE {: ext:^ :}
   s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT {: paint:^ :} ext EXT-STATE-CHANGED @ {: changed:n :}
   changed 1 and 0<> if ext EXT-STATE-WIDTH @ paint PDF--GRAPHICS-STYLE:WIDTH ! then
   changed 2 and 0<> if ext EXT-STATE-CAP @ paint PDF--GRAPHICS-STYLE:CAP ! then
   changed 4 and 0<> if ext EXT-STATE-JOIN @ paint PDF--GRAPHICS-STYLE:JOIN ! then
   changed 8 and 0<> if ext EXT-STATE-MITER @ paint PDF--GRAPHICS-STYLE:MITER ! then
   changed 16 and 0<> if ext EXT-STATE-FLATNESS @ paint PDF--GRAPHICS-STYLE:FLATNESS ! then
   changed 32 and 0<> if s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then ext EXT-STATE-KNOCKOUT @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:KNOCKOUT ! then
   changed 64 and 0<> if ext EXT-STATE-STROKE-ALPHA @ paint PDF--GRAPHICS-STYLE:STROKE-ALPHA ! then
   changed 128 and 0<> if ext EXT-STATE-FILL-ALPHA @ paint PDF--GRAPHICS-STYLE:FILL-ALPHA ! then
   changed 256 and 0<> if s DROP-DASH ext EXT-STATE-DASH @ paint PDF--GRAPHICS-STYLE:DASH ! ext EXT-STATE-PHASE @ paint PDF--GRAPHICS-STYLE:PHASE ! then ;
: CHECK-SCOPE ( str ^page-state -- )
   {: scope:str s:^ :}
   scope s" /ExtGState" s GET STR:LEN 0<> s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:EXT-STATES !
   scope s" /ColorSpace" s GET s RESOLVED {: colors:str :}
   colors STR:LEN 0= colors s" null" STR:= or if exit then
   colors s" /DefaultGray" s" /DeviceGray" s DEFAULT-COLOR
   colors s" /DefaultRGB" s" /DeviceRGB" s DEFAULT-COLOR
   colors s" /DefaultCMYK" s" /DeviceCMYK" s DEFAULT-COLOR ;
: CHECK-PAGE ( ^PDF:page ^page-state -- )
   {: p:^ s:^ :}
   s PAGE-STATE-INDEX @ {: ix:^ :} s PAGE-STATE-CURSOR @ {: c:^ :}
   ix ix PDF:ROOT c PDF:OBJECT c PDF:VALUE s" /OCProperties" s REFUSE-MEMBER
   ix p PDF-PAGE:REF @ c PDF:OBJECT c PDF:VALUE {: raw:str :}
   raw s" /OC" s REFUSE-MEMBER raw s" /Group" s REFUSE-MEMBER
   p PDF-PAGE:RESOURCES @ s CHECK-SCOPE ;
: REF= ( PDF:reference PDF:reference -- bool )
   PDF-REFERENCE:UNMAKE {: b:n bg:n :} PDF-REFERENCE:UNMAKE {: a:n ag:n :} a b = ag bg = and ;
: FORM-MATRIX ( str ^page-state -- PDF-GRAPHICS:matrix )
   {: raw:str s:^ :}
   raw STR:LEN 0= if PDF-GRAPHICS:IDENTITY exit then
   s PAGE-STATE-CURSOR @ {: c:^ :}
   s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop s" ]" STR:= 0= if PDF:E-SYNTAX throw then PDF--GRAPHICS-MATRIX:MAKE ;

: BBOX ( str ^page-state -- box )
   {: raw:str s:^ :}
   raw STR:LEN 0= if PDF:E-SYNTAX throw then
   s PAGE-STATE-CURSOR @ {: c:^ :}
   s PAGE-STATE-INDEX @ raw c PDF:RESOLVE
   c PDF:TOKEN drop s" [" STR:= 0= if PDF:E-SYNTAX throw then
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL
   c PDF:TOKEN drop PDF:REAL c PDF:TOKEN drop PDF:REAL {: x0:r y0:r x1:r y1:r :}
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
: OBJECT-CACHE ( str ^page-state -- ^xobject )
   {: name:str s:^ :} s PAGE-STATE-OBJECTS @ {: objects:^ :}
   s PAGE-STATE-RESOURCES @ {: scope:str :}
   objects VEC:COUNT 0 ?do
      objects i VEC:AT @ {: old:^ :}
      old XOBJECT-SCOPE @ scope STR:= old XOBJECT-NAME @ name STR:= and if old unloop exit then
   loop
   scope s" /XObject" s GET name s GET {: raw:str :}
   raw STR:LEN 0= if PDF:E-REFERENCE throw then
   s PAGE-STATE-STRICT-PAINT @ if raw s" /OC" s REFUSE-MEMBER raw s" /Group" s REFUSE-MEMBER then
   raw s" /Subtype" s GET s RESOLVED {: kind:str :}
   raw s PAGE-STATE-CURSOR @ PDF:REF-OF {: ref:PDF:reference :}
   s PAGE-STATE-OWNER @ {: a:^ :}
   a ARENA:ALLOCATOR [type] xobject ALLOC:NEW {: row:^ :}
   scope row XOBJECT-SCOPE ! name a ARENA:COPY row XOBJECT-NAME !
   ref row XOBJECT-REF !
   kind s" /Image" PDF:NAME= if
      raw ref s IMAGE-OF row XOBJECT-IMAGE ! true row XOBJECT-IS-IMAGE !
   else
      kind s" /Form" PDF:NAME= 0= if PDF:E-STREAM-FORM throw then
      raw s" /BBox" s GET s BBOX row XOBJECT-BOUNDS !
      raw s" /Resources" s GET dup STR:LEN 0= if drop scope then row XOBJECT-RESOURCES !
      raw s" /Matrix" s GET s FORM-MATRIX row XOBJECT-TRANSFORM !
      false row XOBJECT-IS-IMAGE !
   then
   row objects VEC:PUSH ! row ;
: OBJECT-SPEC ( ^PDF-CONTENT:operands ^page-state -- ^xobject )
   {: o:^ s:^ :} 0 TASK:HALT-UNWIND
   o 1 COUNT= s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then
   o 0 PDF-CONTENT:OPERAND {: name:str kind:PDF:token-kind :}
   kind KIND 2 <> if PDF:E-SYNTAX throw then name s NAME-KEY s OBJECT-CACHE ;
: FORM-SPEC ( ^xobject ^page-state -- PDF:reference str PDF-GRAPHICS:matrix box )
   {: row:^ s:^ :} row XOBJECT-REF @ {: ref:PDF:reference :}
   s PAGE-STATE-ANCESTORS @ {: path:^ :}
   path VEC:COUNT 0 ?do path i VEC:AT @ ref REF= if PDF:E-REFERENCE throw then loop
   ref row XOBJECT-RESOURCES @ row XOBJECT-TRANSFORM @ row XOBJECT-BOUNDS @ ;
: FORM-START ( ^page-state str PDF-GRAPHICS:matrix box [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] ^ARENA:arena -- ^page-state PDF-GRAPHICS:matrix )
   {: parent:^ resources:str transform:PDF-GRAPHICS:matrix bounds:box paint a:^ :}
   parent PAGE-STATE-INDEX @ {: ix:^ :}
   ix resources parent PAGE-STATE-ANCESTORS @ parent PAGE-STATE-OBJECTS @ parent PAGE-STATE-OWNER @ a NEW {: s:^ :}
   parent PAGE-STATE-GRAPHICS @ s PAGE-STATE-GRAPHICS !
   parent PAGE-STATE-EXT-STATES @ s PAGE-STATE-EXT-STATES !
   parent PAGE-STATE-STRICT-PAINT @ s PAGE-STATE-STRICT-PAINT !
   s PAGE-STATE-STRICT-PAINT @ if resources s CHECK-SCOPE then
   s PAGE-STATE-GRAPHICS {: g:^ :}
   g PDF--TEXT-TEXT--STATE:CTM @ transform PDF-GRAPHICS:PRODUCT g PDF--TEXT-TEXT--STATE:CTM !
   s PAGE-STATE-PAINT-PATH @ {: path:^ :}
   g PDF--TEXT-TEXT--STATE:PAINT {: style:^ :} g PDF--TEXT-TEXT--STATE:CTM @ {: ctm:PDF-GRAPHICS:matrix :}
   path style ctm 8 paint execute
   ctm bounds BOX-UNMAKE path style paint PDF-GRAPHICS:CLIP-BOX
   s ctm ;
: FORM-DONE ( ^page-state PDF-GRAPHICS:matrix [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] -- )
   {: s:^ ctm:PDF-GRAPHICS:matrix paint :} s CHECK-END
   s PAGE-STATE-PAINT-PATH @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT ctm 16 paint execute ;
: FORM-IN ( ^page-state PDF:reference str PDF-GRAPHICS:matrix box [ str ^PDF-CONTENT:operands ^page-state -- ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] ^ARENA:arena -- )
   {: parent:^ ref:PDF:reference resources:str transform:PDF-GRAPHICS:matrix bounds:box dispatch paint a:^ :}
   parent resources transform bounds paint a FORM-START {: s:^ ctm:PDF-GRAPHICS:matrix :}
   s PAGE-STATE-INDEX @ ref [: s dispatch execute ;] PDF-CONTENT:STREAM-OPERATORS s ctm paint FORM-DONE ;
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
   op s" Q" STR:= if o 0 COUNT= s RESTORE s PAGE-STATE-PAINT-PATH @ g PDF--TEXT-TEXT--STATE:PAINT g PDF--TEXT-TEXT--STATE:CTM @ 16 paint execute exit then
   op s" cm" STR:= if g PDF--TEXT-TEXT--STATE:CTM @ o MAT PDF-GRAPHICS:PRODUCT g PDF--TEXT-TEXT--STATE:CTM ! exit then
   op s" gs" STR:= if o s EXT-APPLY exit then
   op s" d" STR:= if o s DASH-FIXED exit then
   op o g PDF--TEXT-TEXT--STATE:CTM @ g PDF--TEXT-TEXT--STATE:PAINT s PAGE-STATE-PAINT-PATH @ paint PDF-GRAPHICS:STEP if exit then
   op s" BT" STR:= if o 0 COUNT= s PAGE-STATE-INSIDE @ if PDF:E-SYNTAX throw then true s PAGE-STATE-INSIDE ! PDF-GRAPHICS:IDENTITY s PAGE-STATE-TEXT-MATRIX ! PDF-GRAPHICS:IDENTITY s PAGE-STATE-LINE-MATRIX ! exit then
   op s" ET" STR:= if o 0 COUNT= s TEXT-OPEN? false s PAGE-STATE-INSIDE ! exit then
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
   a ARENA:ALLOCATOR 0 [type] ^xobject VEC:NEW {: objects:^ :}
   ix p PDF-PAGE:RESOURCES @ path objects a a NEW {: s:^ :}
   ix p [: s resolve sink paint images check OP ;] PDF-CONTENT:OPERATORS-EACH s CHECK-END ;
: PAGE-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink paint images a:^ :}
   ix p resolve sink paint images [: drop ;] a CHECKED-IN ;
: TEXT-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink a:^ :}
   ix p resolve sink [: IGNORE-PAINT ;] [: 2drop PDF:E-STREAM-FORM throw ;] a PAGE-IN ;
public
\ Synchronous text and paint visitors share the current transform and
\ save/restore state. Paint flags 8 and 16 mark graphics scope entry/exit.
\ A font resolver maps a name and resource dictionary
\ to a stable ID. The glyph sink returns advance before horizontal scaling.
\ The check sees every operator, including nested Forms, before its effects.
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
: SHOW-MODE ( str -- n )
   {: op:str :}
   op s" Tj" STR:= if 0 exit then op s" TJ" STR:= if 1 exit then
   op s" '" STR:= if 2 exit then op S\" \"" STR:= if 3 exit then -1 ;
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
: FORM-STREAMED ( ^page-state PDF:reference str PDF-GRAPHICS:matrix box [ str ^PDF-CONTENT:stream ^page-state -- ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] ^ARENA:arena -- )
   {: parent:^ ref:PDF:reference resources:str transform:PDF-GRAPHICS:matrix bounds:box dispatch paint a:^ :}
   parent resources transform bounds paint a FORM-START {: s:^ ctm:PDF-GRAPHICS:matrix :}
   s a STREAM-INIT
   s PAGE-STATE-INDEX @ ref [: s dispatch execute ;] PDF-CONTENT:FORM-OPERATORS-STREAMED
   s ctm paint FORM-DONE ;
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
   op SHOW-MODE dup 0 >= if o swap s sink SHOW-STREAM exit then drop
   op s" d" STR:= if o s DASH-STREAM exit then
   \ Ignored operators, including marked-content property lists, need no
   \ materialised operands. The check has already made the caller's decision.
   op FIXED-ARITY dup 0< if drop op UNSUPPORTED? if PDF:E-STREAM-FORM throw then exit then
   o PDF-CONTENT:STREAM# <> if PDF:E-SYNTAX throw then
   s PAGE-STATE-STREAMING @ {: z:^ :} z STREAMING-OPERANDS @ {: fixed:^ :}
   o fixed z STREAMING-SCALAR @ z STREAMING-DECIMAL @ PDF-CONTENT:FIXED-OPERANDS
   op s" Do" STR:= if
      fixed s OBJECT-SPEC {: row:^ :}
      row XOBJECT-IS-IMAGE @ if row XOBJECT-IMAGE @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:CTM @ s PAGE-STATE-GRAPHICS PDF--TEXT-TEXT--STATE:PAINT images execute
      else row s [: [: resolve sink paint images check recurse ;] paint rot FORM-STREAMED ;] FORM-WITH then exit
   then
   op fixed s resolve sink paint [: 2drop PDF:E-STREAM-FORM throw ;] [: drop ;] OP ;
: STREAMED-IN ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] bool ^ARENA:arena -- )
   {: ix:^ p:^ resolve sink paint images check strict:bool a:^ :}
   a ARENA:ALLOCATOR 0 [type] PDF:reference VEC:NEW {: path:^ :}
   a ARENA:ALLOCATOR 0 [type] ^xobject VEC:NEW {: objects:^ :}
   ix p PDF-PAGE:RESOURCES @ path objects a a NEW {: s:^ :} s a STREAM-INIT
   strict s PAGE-STATE-STRICT-PAINT ! strict if p s CHECK-PAGE then
   ix p [: s resolve sink paint images check STREAMED-OP ;] PDF-CONTENT:OPERATORS-STREAMED s CHECK-END ;
public
\ Checked page visitor with bounded string and TJ operand storage. Glyph
\ input is delivered in even chunks (except the final chunk of a string).
\ The operator check runs before any of its effects, including nested Forms.
\ The image callback also borrows the current paint style (for stencils).
: PAGE-VISIT-PAINTED ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix ^PDF-GRAPHICS:style -- ] [ str -- ] -- )
   {: ix:^ p:^ resolve sink paint images check :} ARENA:NEW {: a:^ :}
   [: ix p resolve sink paint images check true a STREAMED-IN ;] [: a ARENA:RELEASE ;] finally ;
: PAGE-VISIT-STREAMED ( ^PDF:index ^PDF:page [ str str -- n ] [ str ^text-state PDF-GRAPHICS:matrix -- r ] [ ^PDF-GRAPHICS:path ^PDF-GRAPHICS:style PDF-GRAPHICS:matrix n -- ] [ image PDF-GRAPHICS:matrix -- ] [ str -- ] -- )
   {: ix:^ p:^ resolve sink paint images check :}
   ARENA:NEW {: a:^ :}
   [: ix p resolve sink paint [: drop images execute ;] check false a STREAMED-IN ;] [: a ARENA:RELEASE ;] finally ;
;package
