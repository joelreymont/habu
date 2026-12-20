\ markdown.f - package MARKDOWN: reads Markdown text into a tree of its
\ blocks and writes the tree as one JSON value.
\ >JSON reads CommonMark 0.31.2 blocks and inlines and three GitHub
\ Flavored Markdown (0.29-gfm) extensions: tables, strikethrough and task
\ list items. Blocks: paragraphs, ATX headings, block quotes, bullet and
\ ordered lists (tight or loose), fenced code, thematic breaks and tables.
\ Inlines: emphasis, strong emphasis, strikethrough (one or two tildes),
\ code spans, inline links, images, backslash escapes and hard and soft
\ line breaks. These stay literal text: setext headings (the underline
\ continues the paragraph), indented code (the line is paragraph text),
\ HTML blocks and inline HTML, autolinks, entity and numeric character
\ references, and reference links and their definitions. A link's title
\ is read and dropped. An image is a link run of its alt text; a link's
\ destination is kept as written, backslash escapes removed, and no
\ scheme is checked.
\ Text cut short reads as CommonMark reads it: an open fence is code to
\ the end, and an unmatched delimiter or bracket is literal.
\ The tree is a JSON array of blocks:
\   {"k":"p","runs":R}  {"k":"h","level":1..6,"runs":R}  {"k":"rule"}
\   {"k":"list","ordered":B,"start":N,"tight":B,"items":[I...]}
\      (start only when ordered); I is {"check":null|B,"parts":[...]}
\   {"k":"code","lang":S,"text":S}  (lang the info string's first word;
\      text the lines joined by LF)
\   {"k":"quote","parts":[...]}
\   {"k":"table","align":["l"|"c"|"r"|""...],"head":[R...],"rows":[[R...]]}
\      (a row holds its own cells, at most as many as the head; a row's
\      missing cells are empty)
\ R is an array of runs {"t":S} with "b", "i", "s" and "c" true for strong,
\ emphasis, strikethrough and code, and "href" in a link or image; a soft
\ break is an LF in a run's text, a hard break the run {"t":"\n","br":true}.
\ Every key but "start", "href", "br" and the marks is always written.
\ The cap n bounds how deeply blocks nest, a top-level block at depth 1:
\ a block quote or list item whose blocks would sit deeper than n does
\ not open, and its line is text of the block around it, so each line's
\ container match and the JSON a reader walks stay that shallow. The
\ text must be UTF-8: other bytes throw E-JSON-WRITE-BYTE with the
\ writer part-written.
\ BLOCKS, a line machine, reads the blocks: its state is the leaf a line
\ may go on (none, a paragraph, a fence, a table), its input what the line
\ is once the open containers have matched it. The inlines of each leaf are
\ read when the tree is written: a list of pieces, where emphasis follows
\ CommonMark's delimiter-run rules and links its bracket stack.
\ STORAGE CLASS. CALLER-OWNED: the writer is the caller's; >JSON holds an
\ arena of its own for the call and releases it on return or throw.

require src/lib/string.f
require src/lib/vector.f
require src/lib/arena.f
require src/lib/json/write.f
require src/lib/fsm.f
require src/lib/utf8-scalar.f
require src/lib/unicode/class.f
require src/lib/adt/nullable.f

package MARKDOWN
private

32 constant SP
9 constant TAB
10 constant LF
13 constant CR

\ ---- the tree ----------------------------------------------------------

ENUM kind DERIVE eq
   doc quote list item para heading fence table row rule ;ENUM

\ A block. A container's blocks hang from first and last; doc's parent
\ is doc.
STRUCTURE node DERIVE addr
   FIELD kind kind
   FIELD parent ^node
   FIELD first nullable<node>
   FIELD last nullable<node>
   FIELD next nullable<node>
   FIELD open bool
   FIELD top n      \ its first line, from 1
   FIELD end n      \ its last line
   FIELD depth n    \ the quotes and items its blocks sit in
   FIELD from n     \ a leaf's text in the pool, to `to`
   FIELD mid n      \ the LF ending a fence's info or a table's head
   FIELD to n
   FIELD level n
   FIELD ordered bool
   FIELD number n
   FIELD mark n     \ the bullet, ordinal delimiter or fence byte
   FIELD indent n   \ the marker's or fence's indent in its container
   FIELD width n    \ marker to content; a fence's length
;STRUCTURE

\ A container a line starts, added once the line's leaf is known.
STRUCTURE pending DERIVE addr
   FIELD quote bool
   FIELD ordered bool
   FIELD number n
   FIELD mark n
   FIELD indent n
   FIELD width n
;STRUCTURE

\ ---- the inlines ---------------------------------------------------------

ENUM part DERIVE eq
   text literal delim code soft hard mark-on mark-off
   link image link-end image-end ;ENUM
ENUM style em strong strike ;ENUM

\ A piece of a leaf's inlines, in order: text joins the text after it,
\ literal does not.
STRUCTURE piece DERIVE addr
   FIELD part part
   FIELD prev nullable<piece>
   FIELD next nullable<piece>
   FIELD from n      \ its bytes or destination, to `to`
   FIELD to n
   FIELD ch n        \ a delimiter run's character
   FIELD count n     \ how many of a delimiter run's bytes are left
   FIELD style style \ the style a mark-on starts or a mark-off ends
;STRUCTURE

\ A delimiter run that may open or close, on the delimiter stack.
STRUCTURE delim DERIVE addr
   FIELD piece ^piece
   FIELD prev nullable<delim>
   FIELD next nullable<delim>
   FIELD orig n
   FIELD opens bool
   FIELD closes bool
;STRUCTURE

\ An openers-bottom slot: the delimiter below which no opener is sought.
STRUCTURE floor DERIVE addr
   FIELD bottom nullable<delim>
;STRUCTURE

\ A `[` or `![` on the bracket stack; below is the delimiter under it.
STRUCTURE bracket DERIVE addr
   FIELD piece ^piece
   FIELD prev nullable<bracket>
   FIELD below nullable<delim>
   FIELD image bool
   FIELD number n   \ its place among the leaf's pushes, from 1
;STRUCTURE

\ The marks a run is written with; hfrom and hto hold its destination in
\ the bytes, hfrom -1 for none.
STRUCTURE look DERIVE addr
   FIELD b bool
   FIELD i bool
   FIELD s bool
   FIELD c bool
   FIELD hfrom n
   FIELD hto n
;STRUCTURE

\ One >JSON: the line being read, the open blocks, and the leaf whose
\ inlines are being read and written.
STRUCTURE md DERIVE addr
   FIELD text str
   FIELD cap n
   FIELD arena ^ARENA:arena
   FIELD scratch ^ARENA:arena
   FIELD out ^JSON:writer
   FIELD pool ^VEC:vector<u8>
   FIELD buf ^VEC:vector<u8>
   FIELD cell ^VEC:vector<u8>
   FIELD starts ^VEC:vector<pending>
   FIELD floors ^VEC:vector<floor>
   FIELD doc ^node
   FIELD tip ^node
   FIELD matched ^node \ the last open container the line matched
   FIELD all bool      \ the line matched every open container
   FIELD next n        \ where the next line starts
   FIELD line n        \ the line's number
   FIELD stop n        \ where the line ends
   FIELD off n         \ the cursor's byte
   FIELD col n         \ the cursor's column
   FIELD tab bool      \ the cursor is inside a tab
   FIELD nn n          \ the next byte past spaces and tabs
   FIELD nncol n       \ nn's column
   FIELD indent n      \ nncol less col
   FIELD blank bool    \ only spaces and tabs follow the cursor
   FIELD kill n        \ no thematic break starts before it
   FIELD mk-ordered bool  \ mk-: the list marker last read
   FIELD mk-number n
   FIELD mk-mark n
   FIELD sub str       \ the leaf's text
   FIELD pos n         \ the place in sub
   FIELD dfrom n       \ with dto, the destination LINK-TAIL? took
   FIELD dto n
   FIELD head nullable<piece>
   FIELD tail nullable<piece>
   FIELD delims nullable<delim>  \ the delimiter stack's top
   FIELD brackets nullable<bracket>  \ the bracket stack's top
   FIELD pushes n      \ the brackets the leaf has pushed
   FIELD dead n        \ no `[` numbered this or less opens a link
   FIELD em n          \ em to images: how many are open
   FIELD strong n
   FIELD strike n
   FIELD links n
   FIELD images n
   FIELD hfrom n       \ with hto, the outermost link's destination
   FIELD hto n
   FIELD snap look     \ the look an image's alt text keeps
   FIELD now look      \ the look of the text being written
   FIELD run look      \ the look of the run being written
   FIELD running bool  \ a run is open
;STRUCTURE

ARENA MDS md
ARENA NODES node
ARENA PIECES piece
ARENA DELIMS delim
ARENA BRACKETS bracket

\ ---- bytes ---------------------------------------------------------------

: BYTE@ ( str n -- u8 ) {: s:str i:n :} s STR:DATA i + c@ ;

: SLICE ( str n n -- str )
   {: s:str a:n e:n :}
   s STR:DATA a + e a - >str ;

: SAME? ( bool bool -- bool ) bool>n swap bool>n = ;

: SPACE? ( n -- bool ) {: c:n :} c SP = c TAB = or ;
: EOL? ( n -- bool ) {: c:n :} c LF = c CR = or ;
: WS-BYTE? ( n -- bool ) {: c:n :} c SPACE? c LF = or ;

\ ASCII punctuation, which a backslash escapes.
: ESCAPABLE? ( n -- bool )
   {: c:n :}
   c 33 >= c 47 <= and  c 58 >= c 64 <= and or
   c 91 >= c 96 <= and or  c 123 >= c 126 <= and or ;

\ The text with spaces, tabs and LFs cut from both ends.
: TRIM-WS ( str -- str )
   {: s:str :}
   0 begin dup s STR:LEN < if s over BYTE@ WS-BYTE? else false then
   while 1+ repeat {: a:n :}
   s STR:LEN begin dup a > if s over 1- BYTE@ WS-BYTE? else false then
   while 1- repeat {: e:n :}
   s a e SLICE ;

\ The text up to its first space or tab.
: FIRST-WORD ( str -- str )
   {: s:str :}
   0 begin dup s STR:LEN < if s over BYTE@ SPACE? 0= else false then
   while 1+ repeat {: e:n :}
   s 0 e SLICE ;

: DROP-LF ( str -- str )
   {: s:str :}
   s STR:LEN 0= if s exit then
   s s STR:LEN 1- BYTE@ LF = if s 0 s STR:LEN 1- SLICE exit then
   s ;

\ ---- the line cursor -----------------------------------------------------

\ The byte at i on the line, -1 at or past its end.
: PEEK ( ^md n -- n )
   {: md i:n :}
   i md MD-STOP @ >= if -1 exit then
   md MD-TEXT @ i BYTE@ ;

: NN@ ( ^md -- n ) dup MD-NN @ PEEK ;
: INDENTED? ( ^md -- bool ) MD-INDENT @ 3 > ;

: LINE$ ( ^md n n -- str ) {: md a:n e:n :} md MD-TEXT @ a e SLICE ;

\ How many c start at at.
: RUN ( ^md n n -- n )
   {: md at:n c:n :}
   at begin md over PEEK c = while 1+ repeat at - ;

\ Whether only spaces and tabs follow at.
: REST-BLANK? ( ^md n -- bool )
   {: md at:n :}
   at begin md over PEEK SPACE? while 1+ repeat md MD-STOP @ = ;

\ Where the bytes from at stop being c, a space or a tab.
: RULE-END ( ^md n n -- n )
   {: md at:n c:n :}
   at begin md over PEEK dup c = swap SPACE? or while 1+ repeat ;

\ How many c lie from at to the line's end.
: COUNT-OF ( ^md n n -- n )
   {: md at:n c:n :}
   0 md MD-STOP @ at ?do md i PEEK c = if 1+ then loop ;

\ Whether a line ends at i: at a CR, an LF or the text's end.
: AT-EOL? ( str n -- bool )
   {: s:str i:n :}
   i s STR:LEN >= if true exit then
   s i BYTE@ EOL? ;

\ Where the line after the ending at i starts.
: PAST-EOL ( str n -- n )
   {: s:str i:n :}
   i s STR:LEN >= if i exit then
   s i BYTE@ CR = i 1+ s STR:LEN < and if
      s i 1+ BYTE@ LF = if i 2 + exit then
   then i 1+ ;

\ Takes the next line: false at the text's end.
: NEXT-LINE? ( ^md -- bool )
   {: md :}
   md MD-TEXT @ {: s:str :}
   md MD-NEXT @ {: at:n :}
   at s STR:LEN >= if false exit then
   at begin s over AT-EOL? 0= while 1+ repeat {: stop:n :}
   stop md MD-STOP !  s stop PAST-EOL md MD-NEXT !
   at md MD-OFF !  0 md MD-COL !  false md MD-TAB !  0 md MD-KILL !
   1 md MD-LINE +!  md MD-STARTS @ 0 VEC:RESIZE-N  true ;

\ Finds the next byte from the cursor that is no space or tab.
: NONSPACE ( ^md -- )
   {: md :}
   md MD-OFF @ md MD-COL @
   begin over md swap PEEK dup SPACE? while
      TAB = if 4 over 4 mod - + else 1+ then swap 1+ swap
   repeat drop {: i:n c:n :}
   i md MD-NN !  c md MD-NNCOL !
   c md MD-COL @ - md MD-INDENT !
   i md MD-STOP @ = md MD-BLANK ! ;

: ADVANCE-NN ( ^md -- )
   {: md :}
   md MD-NN @ md MD-OFF !  md MD-NNCOL @ md MD-COL !
   false md MD-TAB ! ;

\ One step over a tab: by columns it may stop inside it.
: TAB-STEP ( ^md n bool -- n )
   {: md k:n cols:bool :}
   4 md MD-COL @ 4 mod - {: w:n :}
   cols 0= if
      false md MD-TAB !  w md MD-COL +!  1 md MD-OFF +!  k 1- exit
   then
   w k > {: part:bool :}
   part md MD-TAB !
   w k min {: by:n :}
   by md MD-COL +!
   part 0= if 1 md MD-OFF +! then
   k by - ;

: STEP ( ^md n bool -- n )
   {: md k:n cols:bool :}
   md md MD-OFF @ PEEK TAB = if md k cols TAB-STEP exit then
   false md MD-TAB !  1 md MD-OFF +!  1 md MD-COL +!  k 1- ;

\ Moves the cursor k bytes, or k columns when cols.
: ADVANCE ( ^md n bool -- )
   {: md k:n cols:bool :}
   k begin dup 0 > md md MD-OFF @ PEEK 0 >= and while
      md swap cols STEP
   repeat drop ;

\ ---- the pool --------------------------------------------------------------

: POOL ( ^md -- ^VEC:vector<u8> ) MD-POOL @ ;
: POOL-COUNT ( ^md -- n ) POOL VEC:COUNT ;
: POOL$ ( ^md n n -- str ) {: md a:n e:n :} md POOL VEC:BYTES a e SLICE ;
: POOL+ ( ^md str -- ) {: md s:str :} s md POOL VEC:APPEND ;
: POOL-BYTE+ ( ^md u8 -- ) {: md c:u8 :} c md POOL VEC:PUSH c! ;

\ Appends the rest of the line and an LF; a tab the cursor is inside
\ gives its columns left as spaces.
: ADD-LINE ( ^md -- )
   {: md :}
   md MD-TAB @ if
      1 md MD-OFF +!
      4 md MD-COL @ 4 mod - 0 ?do md SP POOL-BYTE+ loop
   then
   md md md MD-OFF @ md MD-STOP @ LINE$ POOL+
   md LF POOL-BYTE+ ;

\ ---- nodes -----------------------------------------------------------------

: IS? ( ^node kind -- bool ) swap NODE-KIND @ KIND-EQ ;
: DOC? ( ^node -- bool ) construct kind doc IS? ;
: QUOTE? ( ^node -- bool ) construct kind quote IS? ;
: LIST? ( ^node -- bool ) construct kind list IS? ;
: ITEM? ( ^node -- bool ) construct kind item IS? ;
: PARA? ( ^node -- bool ) construct kind para IS? ;
: HEADING? ( ^node -- bool ) construct kind heading IS? ;
: FENCE? ( ^node -- bool ) construct kind fence IS? ;
: TABLE? ( ^node -- bool ) construct kind table IS? ;

: CONTAINER? ( ^node -- bool )
   {: nd:^ :}
   nd DOC? nd QUOTE? or nd LIST? or nd ITEM? or ;

\ Whether a block of kind k may go in p.
: CAN-HOLD? ( ^node kind -- bool )
   {: p:^ k:kind :}
   k construct kind item KIND-EQ {: in-list:bool :}
   p LIST? if in-list exit then
   p CONTAINER? in-list 0= and ;

: APPEND-CHILD ( ^node ^node -- )
   {: p:^ c:^ :}
   p c NODE-PARENT !
   p NODE-LAST @ MATCH nullable
      none OF c NULLABLE:SOME p NODE-FIRST ! ENDOF
      some OF NODE-NEXT c NULLABLE:SOME swap ! ENDOF
   ;MATCH
   c NULLABLE:SOME p NODE-LAST ! ;

\ An item's or a list's last line: its last block's, else its first.
: LAST-END ( ^node -- n )
   {: nd:^ :}
   nd NODE-LAST @ MATCH nullable
      none OF nd NODE-TOP @ ENDOF
      some OF NODE-END @ ENDOF
   ;MATCH ;

\ Closes nd at line; its parent becomes the tip.
: FINALIZE ( ^md ^node n -- )
   {: md nd:^ line:n :}
   false nd NODE-OPEN !  line nd NODE-END !
   nd ITEM? nd LIST? or if nd LAST-END nd NODE-END ! then
   nd PARA? nd FENCE? or if md POOL-COUNT nd NODE-TO ! then
   nd NODE-PARENT @ md MD-TIP ! ;

: CLOSE-TIP ( ^md n -- ) {: md line:n :} md md MD-TIP @ line FINALIZE ;

\ A new open block of kind k in the tip, once the tip may hold it.
: ADD-CHILD ( ^md kind -- ^node )
   {: md k:kind :}
   begin md MD-TIP @ k CAN-HOLD? 0= while
      md md MD-LINE @ 1- CLOSE-TIP
   repeat
   md MD-ARENA @ NODES-NEW {: nd:^ :}
   k nd NODE-KIND !  true nd NODE-OPEN !  md MD-LINE @ nd NODE-TOP !
   md MD-TIP @ {: p:^ :}
   p nd APPEND-CHILD
   p NODE-DEPTH @  nd QUOTE? nd ITEM? or if 1+ then  nd NODE-DEPTH !
   nd md MD-TIP !  nd ;

\ ---- container starts --------------------------------------------------

\ Whether one more container fits under the cap.
: ROOM? ( ^md -- bool )
   {: md :}
   md MD-MATCHED @ NODE-DEPTH @ md MD-STARTS @ VEC:COUNT + 2 +
   md MD-CAP @ <= ;

: NEW-START ( ^md -- ^pending ) MD-STARTS @ VEC:PUSH ;

\ Takes `>` and one space or tab after it.
: TAKE-QUOTE ( ^md -- )
   {: md :}
   md ADVANCE-NN  md 1 false ADVANCE
   md md MD-OFF @ PEEK SPACE? if md 1 true ADVANCE then ;

: QUOTE-AHEAD? ( ^md -- bool )
   {: md :}
   md INDENTED? 0= md NN@ [char] > = and md ROOM? and ;

: QUOTE-START? ( ^md -- bool )
   {: md :}
   md QUOTE-AHEAD? 0= if false exit then
   md TAKE-QUOTE  true md NEW-START PENDING-QUOTE !  true ;

: BULLET ( ^md -- n )
   {: md :}
   md NN@ {: c:n :}
   c [char] - = c [char] + = or c [char] * = or 0= if 0 exit then
   false md MD-MK-ORDERED !  c md MD-MK-MARK !  1 ;

: DIGITS ( ^md n -- n )
   {: md at:n :}
   at begin md over PEEK STR:DIGIT? while 1+ repeat at - ;

: NUMBER ( ^md n n -- n )
   {: md at:n k:n :}
   0 at k + at ?do 10 * md i PEEK [char] 0 - + loop ;

\ An ordered marker's width, 1 to 9 digits and `.` or `)`; lead, when it
\ would interrupt a paragraph, takes only 1.
: ORDINAL ( ^md bool -- n )
   {: md lead:bool :}
   md MD-NN @ {: at:n :}
   md at DIGITS {: k:n :}
   k 1 < k 9 > or if 0 exit then
   md at k + PEEK {: c:n :}
   c [char] . <> c [char] ) <> and if 0 exit then
   md at k NUMBER {: v:n :}
   lead v 1 <> and if 0 exit then
   true md MD-MK-ORDERED !  v md MD-MK-NUMBER !  c md MD-MK-MARK !
   k 1+ ;

\ The width of a list marker that starts an item at nn, else 0; one that
\ would interrupt a paragraph needs text after it.
: MARKER ( ^md bool -- n )
   {: md lead:bool :}
   md INDENTED? if 0 exit then
   md BULLET dup 0= if drop md lead ORDINAL then {: w:n :}
   w 0= if 0 exit then
   md md MD-NN @ w + PEEK {: c:n :}
   c SPACE? c -1 = or 0= if 0 exit then
   lead md md MD-NN @ w + REST-BLANK? and if 0 exit then
   w ;

\ Takes the spaces after a marker, at most 5 columns: their columns.
: PAD-SPACES ( ^md -- n )
   {: md :}
   md MD-COL @ {: col0:n :}
   begin
      md 1 true ADVANCE
      md MD-COL @ col0 - 5 <  md md MD-OFF @ PEEK SPACE? and 0=
   until
   md MD-COL @ col0 - ;

\ An item's width past a marker w wide; the cursor ends at its content.
\ Five or more columns of spaces, or none, take one: the rest is content.
: ITEM-WIDTH ( ^md n -- n )
   {: md w:n :}
   md MD-COL @ md MD-OFF @ {: col0:n off0:n :}
   md PAD-SPACES {: k:n :}
   md md MD-OFF @ PEEK -1 = {: empty:bool :}
   k 5 < k 0 > and empty 0= and if w k + exit then
   col0 md MD-COL !  off0 md MD-OFF !  false md MD-TAB !
   md md MD-OFF @ PEEK SPACE? if md 1 true ADVANCE then
   w 1+ ;

: ITEM-START? ( ^md bool -- bool )
   {: md lead:bool :}
   md lead MARKER {: w:n :}
   w 0= if false exit then
   md ROOM? 0= if false exit then
   md NEW-START {: p:^ :}
   md MD-MK-ORDERED @ p PENDING-ORDERED !
   md MD-MK-NUMBER @ p PENDING-NUMBER !
   md MD-MK-MARK @ p PENDING-MARK !
   md MD-INDENT @ p PENDING-INDENT !
   md ADVANCE-NN  md w true ADVANCE
   md w ITEM-WIDTH p PENDING-WIDTH !  true ;

\ ---- leaf starts ---------------------------------------------------------

: ATX? ( ^md -- bool )
   {: md :}
   md INDENTED? if false exit then
   md md MD-NN @ [char] # RUN {: k:n :}
   k 1 < k 6 > or if false exit then
   md md MD-NN @ k + PEEK {: c:n :}
   c SPACE? c -1 = or ;

\ Where c is first found from at on the line, -1 when it is not.
: FIND-BYTE ( ^md n n -- n )
   {: md at:n c:n :}
   at begin md over PEEK dup c <> swap -1 <> and while 1+ repeat
   dup md MD-STOP @ = if drop -1 then ;

: FENCE-START? ( ^md -- bool )
   {: md :}
   md INDENTED? if false exit then
   md NN@ {: c:n :}
   c [char] ` <> c [char] ~ <> and if false exit then
   md md MD-NN @ c RUN {: k:n :}
   k 3 < if false exit then
   c [char] ~ = if true exit then
   md md MD-NN @ k + [char] ` FIND-BYTE 0< ;

\ A scan that finds none sets kill where it stopped: a later scan from
\ before there would stop there too.
: RULE? ( ^md -- bool )
   {: md :}
   md INDENTED? if false exit then
   md MD-NN @ {: at:n :}
   at md MD-KILL @ < if false exit then
   md NN@ {: c:n :}
   c [char] * = c [char] - = or c [char] _ = or 0= if
      at md MD-KILL !  false exit
   then
   md at c RULE-END {: e:n :}
   e md MD-STOP @ = if md at c COUNT-OF 2 > else false then
   dup 0= if e md MD-KILL ! then ;

\ A setext underline, which here goes on as paragraph text.
: SETEXT? ( ^md -- bool )
   {: md :}
   md INDENTED? if false exit then
   md NN@ {: c:n :}
   c [char] = <> c [char] - <> and if false exit then
   md MD-NN @ {: at:n :}
   md at md at c RUN + REST-BLANK? ;

\ ---- table rows ----------------------------------------------------------

: SKIP-BLANKS ( str n -- n )
   {: s:str at:n :}
   at begin dup s STR:LEN < if s over BYTE@ SPACE? else false then
   while 1+ repeat ;

\ One byte of a cell from i: where the next is and whether the cell goes
\ on; a `|` ends it, `\|` does not.
: CELL-STEP ( str n -- n bool )
   {: s:str i:n :}
   i s STR:LEN >= if i false exit then
   s i BYTE@ {: c:n :}
   c [char] | = if i false exit then
   c [char] \ = i 1+ s STR:LEN < and if
      s i 1+ BYTE@ [char] | = if i 2 + true exit then
   then i 1+ true ;

: CELL-END ( str n -- n )
   {: s:str at:n :}
   at true begin while s swap CELL-STEP repeat ;

\ Where a row's first cell starts: past a leading `|`.
: FIRST-CELL ( str -- n )
   {: s:str :}
   s STR:LEN 0= if 0 exit then
   s 0 BYTE@ [char] | <> if 0 exit then
   s 1 SKIP-BLANKS ;

\ The cell at at, trimmed, and where the next starts; false when no cell
\ is left. A `|` takes the spaces after it.
: NEXT-CELL ( str n -- str n bool )
   {: s:str at:n :}
   at s STR:LEN >= if s at at SLICE at false exit then
   s at CELL-END {: e:n :}
   s at e SLICE STR:TRIM {: c:str :}
   e s STR:LEN < if c s e 1+ SKIP-BLANKS true exit then
   c e true ;

\ One cell counted: the count and where the next starts.
: COUNT-STEP ( n n str -- n n bool )
   {: k:n at:n s:str :}
   s at NEXT-CELL {: c:str nx:n ok:bool :}
   ok if k 1+ nx true exit then
   k nx false ;

: CELL-COUNT ( str -- n )
   {: s:str :}
   0 s FIRST-CELL true begin while s COUNT-STEP repeat drop ;

\ Whether a cell is `-`s with an optional `:` at either end.
: ALIGN-CELL? ( str -- bool )
   {: s:str :}
   s STR:LEN {: e0:n :}
   e0 0= if false exit then
   s 0 BYTE@ [char] : = if 1 else 0 then {: a:n :}
   e0 a > s e0 1- BYTE@ [char] : = and if e0 1- else e0 then {: e:n :}
   a e >= if false exit then
   e a -  0 e a ?do s i BYTE@ [char] - = if 1+ then loop  = ;

\ One delimiter cell: the count so far, -1 once a cell is no delimiter.
: DELIM-STEP ( n n str -- n n bool )
   {: k:n at:n s:str :}
   s at NEXT-CELL {: c:str nx:n ok:bool :}
   ok 0= if k nx false exit then
   c ALIGN-CELL? 0= if -1 nx false exit then
   k 1+ nx true ;

\ A delimiter row's cell count, 0 when the row is none.
: ROW-DELIMS ( str -- n )
   {: s:str :}
   0 s FIRST-CELL true begin while s DELIM-STEP repeat drop 0 max ;

\ Where the open paragraph's last line starts in the pool.
: LAST-LINE ( ^md -- n )
   {: md :}
   md MD-TIP @ NODE-FROM @ {: from:n :}
   md POOL-COUNT 1-
   begin
      dup from > if md POOL VEC:BYTES over 1- BYTE@ LF <> else false then
   while 1- repeat ;

\ A delimiter row with as many cells as the paragraph's last line.
: DELIM? ( ^md -- bool )
   {: md :}
   md INDENTED? if false exit then
   md md MD-NN @ md MD-STOP @ LINE$ ROW-DELIMS {: k:n :}
   k 0= if false exit then
   md md LAST-LINE md POOL-COUNT 1- POOL$ CELL-COUNT k = ;

\ ---- what a line is ------------------------------------------------------

ENUM opening DERIVE eq blank text heading rule fence ;ENUM

\ Takes a container that starts at the cursor; lead when the line would
\ interrupt a paragraph.
: CONTAINER-START? ( ^md bool -- bool )
   {: md lead:bool :}
   md INDENTED? if false exit then
   md QUOTE-START? if true exit then
   md ATX? md FENCE-START? or md RULE? or if false exit then
   md lead ITEM-START? ;

\ The leaf the rest of the line starts.
: LEAF ( ^md -- opening )
   {: md :}
   md MD-BLANK @ if construct opening blank exit then
   md INDENTED? if construct opening text exit then
   md ATX? if construct opening heading exit then
   md FENCE-START? if construct opening fence exit then
   md RULE? if construct opening rule exit then
   construct opening text ;

\ Takes the containers the line starts, then answers its leaf.
: OPENING ( ^md bool -- opening )
   {: md lead:bool :}
   lead begin md NONSPACE md swap CONTAINER-START? while false repeat
   md LEAF ;

: STARTS? ( ^md -- bool ) MD-STARTS @ VEC:COUNT 0<> ;

\ Whether item nd holds the line: a blank one once nd has a block, else
\ one indented to its content; takes that indent.
: ITEM-HOLDS? ( ^md ^node -- bool )
   {: md nd:^ :}
   md MD-BLANK @ if
      nd NODE-FIRST @ NULLABLE:SOME? 0= if false exit then
      md ADVANCE-NN true exit
   then
   nd NODE-INDENT @ nd NODE-WIDTH @ + {: w:n :}
   md MD-INDENT @ w < if false exit then
   md w true ADVANCE true ;

: HOLDS? ( ^md ^node -- bool )
   {: md nd:^ :}
   md NONSPACE
   nd QUOTE? if
      md INDENTED? md NN@ [char] > <> or if false exit then
      md TAKE-QUOTE true exit
   then
   nd ITEM? if md nd ITEM-HOLDS? exit then
   true ;

\ The open container in nd, if any.
: OPEN-CONTAINER ( ^node -- nullable<node> )
   NODE-LAST @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF dup NODE-OPEN @ over CONTAINER? and
         if NULLABLE:SOME else drop NULLABLE:NONE then ENDOF
   ;MATCH ;

: MATCH-STEP ( ^md ^node -- ^node bool )
   {: md cur:^ :}
   cur OPEN-CONTAINER MATCH nullable
      none OF true md MD-ALL !  cur false ENDOF
      some OF dup md swap HOLDS? if true else
         drop false md MD-ALL !  cur false then ENDOF
   ;MATCH ;

\ Matches the open containers against the line, outermost first.
: MATCH-OPEN ( ^md -- )
   {: md :}
   md MD-DOC @ true begin while md swap MATCH-STEP repeat
   md MD-MATCHED ! ;

ENUM flow-line end blank text heading rule fence ;ENUM
ENUM para-line end blank text more heading rule fence delimiter ;ENUM
ENUM fence-line end blank text more close heading rule fence ;ENUM
ENUM table-line end blank text more heading rule fence ;ENUM

: >FLOW ( opening -- flow-line )
   MATCH opening
      blank OF construct flow-line blank ENDOF
      text OF construct flow-line text ENDOF
      heading OF construct flow-line heading ENDOF
      rule OF construct flow-line rule ENDOF
      fence OF construct flow-line fence ENDOF
   ;MATCH ;

\ Text with no container started goes on with the paragraph, lazily when
\ a container did not match.
: >PARA ( ^md opening -- para-line )
   {: md o:opening :}
   o MATCH opening
      blank OF construct para-line blank ENDOF
      text OF md STARTS? if construct para-line text
         else construct para-line more then ENDOF
      heading OF construct para-line heading ENDOF
      rule OF construct para-line rule ENDOF
      fence OF construct para-line fence ENDOF
   ;MATCH ;

: >FENCE ( opening -- fence-line )
   MATCH opening
      blank OF construct fence-line blank ENDOF
      text OF construct fence-line text ENDOF
      heading OF construct fence-line heading ENDOF
      rule OF construct fence-line rule ENDOF
      fence OF construct fence-line fence ENDOF
   ;MATCH ;

: >TABLE ( opening -- table-line )
   MATCH opening
      blank OF construct table-line blank ENDOF
      text OF construct table-line text ENDOF
      heading OF construct table-line heading ENDOF
      rule OF construct table-line rule ENDOF
      fence OF construct table-line fence ENDOF
   ;MATCH ;

: FLOW-LINE ( ^md -- flow-line )
   {: md :}
   md NEXT-LINE? 0= if construct flow-line end exit then
   md MATCH-OPEN  md false OPENING >FLOW ;

\ A line every open container holds, under an open paragraph: a start
\ that may interrupt it ends it, any other text goes on with it.
: PARA-GOES-ON ( ^md -- para-line )
   {: md :}
   md NONSPACE
   md MD-BLANK @ if construct para-line blank exit then
   md INDENTED? if construct para-line more exit then
   md QUOTE-AHEAD? md ATX? or md FENCE-START? or if
      md md true OPENING >PARA exit
   then
   md SETEXT? if construct para-line more exit then
   md RULE? if construct para-line rule exit then
   md true MARKER 0<> md ROOM? and if md md true OPENING >PARA exit then
   md DELIM? if construct para-line delimiter exit then
   construct para-line more ;

: PARA-LINE ( ^md -- para-line )
   {: md :}
   md NEXT-LINE? 0= if construct para-line end exit then
   md MATCH-OPEN
   md MD-ALL @ if md PARA-GOES-ON exit then
   md md false OPENING >PARA ;

: CLOSES-FENCE? ( ^md -- bool )
   {: md :}
   md MD-TIP @ {: f:^ :}
   md INDENTED? if false exit then
   md NN@ f NODE-MARK @ <> if false exit then
   md md MD-NN @ f NODE-MARK @ RUN {: k:n :}
   k f NODE-WIDTH @ < if false exit then
   md md MD-NN @ k + REST-BLANK? ;

\ Takes as many spaces as the fence is indented.
: SKIP-FENCE-INDENT ( ^md -- )
   {: md :}
   md MD-TIP @ NODE-INDENT @
   begin dup 0 > md md MD-OFF @ PEEK SPACE? and while
      md 1 true ADVANCE 1-
   repeat drop ;

: FENCE-LINE ( ^md -- fence-line )
   {: md :}
   md NEXT-LINE? 0= if construct fence-line end exit then
   md MATCH-OPEN
   md MD-ALL @ 0= if md false OPENING >FENCE exit then
   md NONSPACE
   md CLOSES-FENCE? if construct fence-line close exit then
   md SKIP-FENCE-INDENT  construct fence-line more ;

\ Text that starts no container and is not indented is a row.
: TABLE-LINE ( ^md -- table-line )
   {: md :}
   md NEXT-LINE? 0= if construct table-line end exit then
   md MATCH-OPEN
   md MD-ALL @ {: all:bool :}
   md false OPENING {: o:opening :}
   o construct opening text OPENING-EQ all and
   md STARTS? 0= and md INDENTED? 0= and
   if construct table-line more exit then
   o >TABLE ;

\ ---- what a line does ----------------------------------------------------

: SAME-LIST? ( ^md ^pending -- bool )
   {: md p:^ :}
   md MD-TIP @ {: t:^ :}
   t LIST? 0= if false exit then
   t NODE-ORDERED @ p PENDING-ORDERED @ SAME?
   t NODE-MARK @ p PENDING-MARK @ = and ;

: SET-MARKER ( ^node ^pending -- )
   {: nd:^ p:^ :}
   p PENDING-ORDERED @ nd NODE-ORDERED !
   p PENDING-NUMBER @ nd NODE-NUMBER !
   p PENDING-MARK @ nd NODE-MARK !
   p PENDING-INDENT @ nd NODE-INDENT !
   p PENDING-WIDTH @ nd NODE-WIDTH ! ;

: OPEN-START ( ^md ^pending -- )
   {: md p:^ :}
   p PENDING-QUOTE @ if md construct kind quote ADD-CHILD drop exit then
   md p SAME-LIST? 0= if
      md construct kind list ADD-CHILD p SET-MARKER
   then
   md construct kind item ADD-CHILD p SET-MARKER ;

\ Closes the open leaf and the containers the line did not match, then
\ opens the containers it starts.
: PREPARE ( ^md -- )
   {: md :}
   begin md MD-TIP @ md MD-MATCHED @ <> while
      md md MD-LINE @ 1- CLOSE-TIP
   repeat
   md MD-STARTS @ {: v:^ :}
   v VEC:COUNT 0 ?do md v i VEC:AT OPEN-START loop ;

: ADD-TEXT ( ^md -- ) dup ADVANCE-NN ADD-LINE ;
: CLOSE-FENCE ( ^md -- ) dup MD-LINE @ CLOSE-TIP ;

: OPEN-PARA ( ^md -- )
   {: md :}
   md PREPARE
   md POOL-COUNT  md construct kind para ADD-CHILD NODE-FROM !
   md ADD-TEXT ;

: ADD-RULE ( ^md -- )
   {: md :}
   md PREPARE
   md construct kind rule ADD-CHILD drop  md md MD-LINE @ CLOSE-TIP ;

\ Where a run of c ends going back from e, no further than a.
: BACK-RUN ( ^md n n n -- n )
   {: md a:n e:n c:n :}
   e begin dup a > if md over 1- PEEK c = else false then
   while 1- repeat ;

: BACK-SPACES ( ^md n n -- n )
   {: md a:n e:n :}
   e begin dup a > if md over 1- PEEK SPACE? else false then
   while 1- repeat ;

\ A heading's text from a: trimmed, without a closing run of `#`s.
: HEADING$ ( ^md n -- str )
   {: md a0:n :}
   a0 begin md over PEEK SPACE? while 1+ repeat {: a:n :}
   md a md MD-STOP @ BACK-SPACES {: e:n :}
   md a e [char] # BACK-RUN {: j:n :}
   j a = if md a a LINE$ exit then
   j e < md j 1- PEEK SPACE? and if
      md a  md a j BACK-SPACES  LINE$ exit
   then
   md a e LINE$ ;

: ADD-HEADING ( ^md -- )
   {: md :}
   md PREPARE
   md construct kind heading ADD-CHILD {: nd:^ :}
   md md MD-NN @ [char] # RUN {: k:n :}
   k nd NODE-LEVEL !
   md POOL-COUNT nd NODE-FROM !
   md md md MD-NN @ k + HEADING$ POOL+
   md POOL-COUNT nd NODE-TO !
   md md MD-LINE @ CLOSE-TIP ;

: OPEN-FENCE ( ^md -- )
   {: md :}
   md PREPARE
   md construct kind fence ADD-CHILD {: nd:^ :}
   md NN@ {: c:n :}
   md md MD-NN @ c RUN {: k:n :}
   c nd NODE-MARK !  k nd NODE-WIDTH !  md MD-INDENT @ nd NODE-INDENT !
   md ADVANCE-NN  md k false ADVANCE
   md POOL-COUNT nd NODE-FROM !
   md md md MD-OFF @ md MD-STOP @ LINE$ STR:TRIM POOL+
   md POOL-COUNT nd NODE-MID !
   md LF POOL-BYTE+ ;

\ The paragraph's last line becomes the table's head; lines before it
\ stay a paragraph.
: OPEN-TABLE ( ^md -- )
   {: md :}
   md MD-TIP @ {: p:^ :}
   md LAST-LINE {: from:n :}
   md POOL-COUNT 1- {: mid:n :}
   from p NODE-FROM @ > if
      md md MD-LINE @ 2 - CLOSE-TIP  from p NODE-TO !
      md construct kind table ADD-CHILD drop
      md MD-LINE @ 1- md MD-TIP @ NODE-TOP !
   else
      construct kind table p NODE-KIND !
   then
   md MD-TIP @ {: t:^ :}
   from t NODE-FROM !  mid t NODE-MID !
   md md md MD-NN @ md MD-STOP @ LINE$ POOL+
   md POOL-COUNT t NODE-TO ! ;

: ADD-ROW ( ^md -- )
   {: md :}
   md MD-ARENA @ NODES-NEW {: r:^ :}
   construct kind row r NODE-KIND !
   md MD-LINE @ dup r NODE-TOP !  r NODE-END !
   md POOL-COUNT r NODE-FROM !
   md md md MD-NN @ md MD-STOP @ LINE$ POOL+
   md POOL-COUNT r NODE-TO !
   md MD-TIP @ r APPEND-CHILD ;

: CLOSE-ALL ( ^md -- )
   {: md :}
   begin md MD-TIP @ md MD-DOC @ <> while
      md md MD-LINE @ CLOSE-TIP
   repeat ;

\ ended is the text's end, where every open block closes.
ENUM leaf flow para fence table ended ;ENUM

FSM:DEFINE BLOCKS ( ^md ) leaf flow-line
   IN flow  FLOW-LINE
      end      -            >ended
      blank    PREPARE      >flow
      text     OPEN-PARA    >para
      heading  ADD-HEADING  >flow
      rule     ADD-RULE     >flow
      fence    OPEN-FENCE   >fence
   IN para  PARA-LINE ( para-line )
      end      -            >ended
      blank    PREPARE      >flow
      text     OPEN-PARA    >para
      more     ADD-TEXT     >para
      heading  ADD-HEADING  >flow
      rule     ADD-RULE     >flow
      fence    OPEN-FENCE   >fence
      delimiter OPEN-TABLE  >table
   IN fence  FENCE-LINE ( fence-line )
      end      -            >ended
      blank    PREPARE      >flow
      text     OPEN-PARA    >para
      more     ADD-LINE     >fence
      close    CLOSE-FENCE  >flow
      heading  ADD-HEADING  >flow
      rule     ADD-RULE     >flow
      fence    OPEN-FENCE   >fence
   IN table  TABLE-LINE ( table-line )
      end      -            >ended
      blank    PREPARE      >flow
      text     OPEN-PARA    >para
      more     ADD-ROW      >table
      heading  ADD-HEADING  >flow
      rule     ADD-RULE     >flow
      fence    OPEN-FENCE   >fence
   FINAL ended  CLOSE-ALL
;DEFINE

\ ---- inline pieces -------------------------------------------------------

: BYTES ( ^md -- ^VEC:vector<u8> ) MD-BUF @ ;
: BYTES-COUNT ( ^md -- n ) BYTES VEC:COUNT ;
: BYTES$ ( ^md n n -- str )
   {: md a:n e:n :} md BYTES VEC:BYTES a e SLICE ;
: BYTE+ ( ^md u8 -- ) {: md c:u8 :} c md BYTES VEC:PUSH c! ;

\ The leaf's byte at i, -1 past its end.
: SUB@ ( ^md n -- n )
   {: md i:n :}
   i md MD-SUB @ STR:LEN >= if -1 exit then
   md MD-SUB @ i BYTE@ ;

: AT@ ( ^md -- n ) dup MD-POS @ SUB@ ;
: SUB$ ( ^md n n -- str ) {: md a:n e:n :} md MD-SUB @ a e SLICE ;

: NEW-PIECE ( ^md part -- ^piece )
   {: md p:part :}
   md MD-SCRATCH @ PIECES-NEW {: pc:^ :}
   p pc PIECE-PART !  pc ;

: APPEND-PIECE ( ^md ^piece -- )
   {: md pc:^ :}
   md MD-TAIL @ pc PIECE-PREV !
   md MD-TAIL @ MATCH nullable
      none OF pc NULLABLE:SOME md MD-HEAD ! ENDOF
      some OF PIECE-NEXT pc NULLABLE:SOME swap ! ENDOF
   ;MATCH
   pc NULLABLE:SOME md MD-TAIL ! ;

: PIECE+ ( ^md part -- ^piece )
   {: md p:part :}
   md p NEW-PIECE {: pc:^ :}
   md pc APPEND-PIECE  pc ;

: INSERT-AFTER ( ^md ^piece ^piece -- )
   {: md new:^ at:^ :}
   at NULLABLE:SOME new PIECE-PREV !
   at PIECE-NEXT @ dup new PIECE-NEXT !
   MATCH nullable
      none OF new NULLABLE:SOME md MD-TAIL ! ENDOF
      some OF PIECE-PREV new NULLABLE:SOME swap ! ENDOF
   ;MATCH
   new NULLABLE:SOME at PIECE-NEXT ! ;

: INSERT-BEFORE ( ^md ^piece ^piece -- )
   {: md new:^ at:^ :}
   at NULLABLE:SOME new PIECE-NEXT !
   at PIECE-PREV @ dup new PIECE-PREV !
   MATCH nullable
      none OF new NULLABLE:SOME md MD-HEAD ! ENDOF
      some OF PIECE-NEXT new NULLABLE:SOME swap ! ENDOF
   ;MATCH
   new NULLABLE:SOME at PIECE-PREV ! ;

: UNLINK ( ^md ^piece -- )
   {: md pc:^ :}
   pc PIECE-PREV @ pc PIECE-NEXT @ {: p nx :}
   p MATCH nullable
      none OF nx md MD-HEAD ! ENDOF
      some OF PIECE-NEXT nx swap ! ENDOF
   ;MATCH
   nx MATCH nullable
      none OF p md MD-TAIL ! ENDOF
      some OF PIECE-PREV p swap ! ENDOF
   ;MATCH ;

\ A piece over the bytes from a to e.
: RANGE-PIECE ( ^md n n part -- ^piece )
   {: md a:n e:n p:part :}
   md p PIECE+ {: pc:^ :}
   a pc PIECE-FROM !  e pc PIECE-TO !  pc ;

\ Joins the bytes from a to e to the last piece when that is text ending
\ at a.
: EXTEND? ( ^md n n -- bool )
   {: md a:n e:n :}
   md MD-TAIL @ MATCH nullable
      none OF false ENDOF
      some OF {: pc:^ :}
         pc PIECE-PART @ construct part text PART-EQ
         pc PIECE-TO @ a = and
         dup if e pc PIECE-TO ! then
      ENDOF
   ;MATCH ;

: TEXT+ ( ^md str -- )
   {: md s:str :}
   s STR:LEN 0= if exit then
   md BYTES-COUNT {: a:n :}
   s md BYTES VEC:APPEND
   md BYTES-COUNT {: e:n :}
   md a e EXTEND? if exit then
   md a e construct part text RANGE-PIECE drop ;

: LITERAL+ ( ^md str -- ^piece )
   {: md s:str :}
   md BYTES-COUNT {: a:n :}
   s md BYTES VEC:APPEND
   md a md BYTES-COUNT construct part literal RANGE-PIECE ;

\ ---- inline syntax ---------------------------------------------------------

: PLAIN? ( n -- bool )
   {: c:n :}
   c 0 >= c LF <> and c [char] \ <> and c [char] ` <> and
   c [char] * <> and c [char] _ <> and c [char] ~ <> and
   c [char] [ <> and c [char] ] <> and c [char] ! <> and ;

: PLAIN ( ^md -- )
   {: md :}
   md MD-POS @ {: at:n :}
   at 1+ begin md over SUB@ PLAIN? while 1+ repeat {: e:n :}
   md md at e SUB$ TEXT+  e md MD-POS ! ;

: SKIP-LEAD ( ^md -- )
   {: md :}
   md MD-POS @ begin md over SUB@ SPACE? while 1+ repeat md MD-POS ! ;

\ Cuts the spaces that end a text piece: how many.
: CUT-TEXT ( ^md ^piece -- n )
   {: md pc:^ :}
   pc PIECE-PART @ construct part text PART-EQ 0= if 0 exit then
   md pc PIECE-FROM @ pc PIECE-TO @ BYTES$ {: s:str :}
   s STR:LEN begin dup 0 > if s over 1- BYTE@ SP = else false then
   while 1- repeat {: e:n :}
   pc PIECE-FROM @ e + pc PIECE-TO !
   s STR:LEN e - ;

: CUT-SPACES ( ^md -- n )
   {: md :}
   md MD-TAIL @ MATCH nullable
      none OF 0 ENDOF
      some OF md swap CUT-TEXT ENDOF
   ;MATCH ;

\ A line ending: a hard break after two spaces or more, else a soft one.
: NEWLINE ( ^md -- )
   {: md :}
   1 md MD-POS +!
   md CUT-SPACES 1 > if construct part hard else construct part soft then
   md swap PIECE+ drop  md SKIP-LEAD ;

: BACKSLASH ( ^md -- )
   {: md :}
   md md MD-POS @ 1+ SUB@ {: c:n :}
   c LF = if
      2 md MD-POS +!  md construct part hard PIECE+ drop
      md SKIP-LEAD exit
   then
   c ESCAPABLE? if
      md md md MD-POS @ 1+ dup 1+ SUB$ TEXT+  2 md MD-POS +! exit
   then
   md s" \" TEXT+  1 md MD-POS +! ;

: SUB-RUN ( ^md n n -- n )
   {: md at:n c:n :}
   at begin md over SUB@ c = while 1+ repeat at - ;

\ The next run of backticks from at: where it starts and its length,
\ -1 and 0 when there is none.
: TICK-RUN ( ^md n -- n n )
   {: md at:n :}
   at begin md over SUB@ dup -1 <> swap [char] ` <> and while 1+ repeat
   {: s:n :}
   s md MD-SUB @ STR:LEN >= if -1 0 exit then
   s md s [char] ` SUB-RUN ;

\ From at: a run of exactly k backticks' start and false, or where to go
\ on and true; -1 and false when none is left.
: TICK-STEP ( ^md n n -- n bool )
   {: md at:n k:n :}
   md at TICK-RUN {: s:n m:n :}
   s 0< if -1 false exit then
   m k = if s false exit then
   s m + true ;

: CLOSING-TICKS ( ^md n n -- n )
   {: md at:n k:n :}
   at true begin while md swap k TICK-STEP repeat ;

: ALL-SPACES? ( ^md n n -- bool )
   {: md a:n e:n :}
   true e a ?do md BYTES i VEC:AT c@ SP <> if drop false then loop ;

\ One space goes from each end of a code span's text with both and
\ something else.
: STRIP-ONE ( ^md n n -- n n )
   {: md a:n e:n :}
   e a - 2 < if a e exit then
   md a e ALL-SPACES? if a e exit then
   md BYTES a VEC:AT c@ SP =  md BYTES e 1- VEC:AT c@ SP =  and
   if a 1+ e 1- exit then
   a e ;

\ A code span's text; its line endings are spaces.
: CODE+ ( ^md n n -- )
   {: md a:n e:n :}
   md BYTES-COUNT {: from:n :}
   md a e SUB$ md BYTES VEC:APPEND
   md BYTES-COUNT {: to:n :}
   to from ?do
      md BYTES i VEC:AT dup c@ LF = if SP swap c! else drop then
   loop
   md md from to STRIP-ONE construct part code RANGE-PIECE drop ;

: BACKTICKS ( ^md -- )
   {: md :}
   md MD-POS @ {: at:n :}
   md at [char] ` SUB-RUN {: k:n :}
   md at k + k CLOSING-TICKS {: e:n :}
   e 0< if md md at at k + SUB$ TEXT+  k md MD-POS +! exit then
   md at k + e CODE+  e k + md MD-POS ! ;

\ ---- delimiter runs ------------------------------------------------------

\ CommonMark's Unicode whitespace: Zs, tab, LF, FF and CR.
: WS? ( n -- bool )
   {: c:n :}
   c 128 < if c 9 = c 10 = or c 12 = or c 13 = or c 32 = or exit then
   c UNICODE-CLASS:WHITE-SPACE?
   c $85 <> and c $2028 <> and c $2029 <> and ;

\ CommonMark's Unicode punctuation, P and S: past ASCII, a scalar from
\ U+00A0 in no letter, mark, number, white-space or default-ignorable
\ class, so an unassigned or private-use scalar counts too.
: PUNCT? ( n -- bool )
   {: c:n :}
   c 128 < if c ESCAPABLE? exit then
   c $A0 < if false exit then
   c UNICODE-CLASS:SCALAR? 0= if false exit then
   c UNICODE-CLASS:LETTER? c UNICODE-CLASS:MARK? or
   c UNICODE-CLASS:NUMBER? or c UNICODE-CLASS:WHITE-SPACE? or
   c UNICODE-CLASS:DEFAULT-IGNORABLE? or 0= ;

: SCALAR-AT ( ^md n -- n )
   {: md at:n :}
   md MD-SUB @ at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF drop ENDOF
      raw-byte OF drop ENDOF
   ;MATCH ;

\ The scalar before at, LF at the start; a scalar is at most 4 bytes.
: SCALAR-BEFORE ( ^md n -- n )
   {: md at:n :}
   at 0= if LF exit then
   at 1- begin
      dup 0 > over at 4 - > and
      if md over SUB@ $C0 and $80 = else false then
   while 1- repeat
   md swap SCALAR-AT ;

: SCALAR-AFTER ( ^md n -- n )
   {: md at:n :}
   at md MD-SUB @ STR:LEN >= if LF exit then
   md at SCALAR-AT ;

: LEFT? ( n n -- bool )
   {: b:n a:n :}
   a WS? 0=  a PUNCT? 0= b WS? or b PUNCT? or  and ;

: RIGHT? ( n n -- bool )
   {: b:n a:n :}
   b WS? 0=  b PUNCT? 0= a WS? or a PUNCT? or  and ;

: OPENS? ( n n n -- bool )
   {: c:n b:n a:n :}
   b a LEFT? {: l:bool :}
   c [char] _ = if l  b a RIGHT? 0= b PUNCT? or  and exit then
   l ;

: CLOSES? ( n n n -- bool )
   {: c:n b:n a:n :}
   b a RIGHT? {: r:bool :}
   c [char] _ = if r  b a LEFT? 0= a PUNCT? or  and exit then
   r ;

: DCH ( ^delim -- n ) DELIM-PIECE @ PIECE-CH @ ;
: DCOUNT ( ^delim -- n ) DELIM-PIECE @ PIECE-COUNT @ ;

: PUSH-DELIM ( ^md ^piece bool bool -- )
   {: md pc:^ o:bool c:bool :}
   md MD-SCRATCH @ DELIMS-NEW {: d:^ :}
   pc d DELIM-PIECE !  pc PIECE-COUNT @ d DELIM-ORIG !
   o d DELIM-OPENS !  c d DELIM-CLOSES !
   md MD-DELIMS @ dup d DELIM-PREV !
   MATCH nullable
      none OF ENDOF
      some OF DELIM-NEXT d NULLABLE:SOME swap ! ENDOF
   ;MATCH
   d NULLABLE:SOME md MD-DELIMS ! ;

\ A run of `*`, `_` or `~`; tildes delimit only in runs of one or two.
: DELIM-RUN ( ^md -- )
   {: md :}
   md AT@ {: c:n :}
   md MD-POS @ {: at:n :}
   md at c SUB-RUN {: k:n :}
   md at SCALAR-BEFORE  md at k + SCALAR-AFTER {: b:n a:n :}
   md BYTES-COUNT {: from:n :}
   md at at k + SUB$ md BYTES VEC:APPEND
   md from md BYTES-COUNT construct part delim RANGE-PIECE {: pc:^ :}
   c pc PIECE-CH !  k pc PIECE-COUNT !
   k md MD-POS +!
   c b a OPENS?  c b a CLOSES? {: o:bool cl:bool :}
   o cl or  c [char] ~ <> k 3 < or  and if md pc o cl PUSH-DELIM then ;

\ ---- emphasis ----------------------------------------------------------------

\ The openers-bottom slots FLOOR picks from: 3 characters x 2 x 3.
18 constant FLOORS

\ The openers-bottom slot of a closer: by its character, whether it may
\ open and its length mod 3.
: FLOOR ( ^md ^delim -- ^nullable<delim> )
   {: md d:^ :}
   d DCH [char] * = if 0 else d DCH [char] _ = if 1 else 2 then then
   6 *  d DELIM-OPENS @ if 3 + then  d DELIM-ORIG @ 3 mod +
   md MD-FLOORS @ swap VEC:AT FLOOR-BOTTOM ;

: FILL-FLOORS ( ^md nullable<delim> -- )
   {: md bot :}
   md MD-FLOORS @ {: v:^ :}
   v VEC:COUNT 0 ?do bot v i VEC:AT FLOOR-BOTTOM ! loop ;

: REMOVE-DELIM ( ^md ^delim -- )
   {: md d:^ :}
   d DELIM-PREV @ d DELIM-NEXT @ {: p nx :}
   p MATCH nullable
      none OF ENDOF
      some OF DELIM-NEXT nx swap ! ENDOF
   ;MATCH
   nx MATCH nullable
      none OF p md MD-DELIMS ! ENDOF
      some OF DELIM-PREV p swap ! ENDOF
   ;MATCH ;

\ Whether o may open what c closes: the same character, and not the
\ rule of three's pair.
: FITS? ( ^delim ^delim -- bool )
   {: o:^ c:^ :}
   o DCH c DCH = o DELIM-OPENS @ and 0= if false exit then
   c DELIM-OPENS @ o DELIM-CLOSES @ or
   c DELIM-ORIG @ 3 mod 0<> and
   o DELIM-ORIG @ c DELIM-ORIG @ + 3 mod 0= and 0= ;

: OPENER-STEP
   ( nullable<delim> ^delim nullable<delim> nullable<delim> --
     nullable<delim> bool )
   {: o c:^ s1 s2 :}
   o s1 = o s2 = or if NULLABLE:NONE false exit then
   o MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF dup c FITS? if NULLABLE:SOME false
         else DELIM-PREV @ true then ENDOF
   ;MATCH ;

: OPENER ( ^md ^delim nullable<delim> -- nullable<delim> )
   {: md c:^ bot :}
   md c FLOOR @ {: s2 :}
   c DELIM-PREV @ true begin while c bot s2 OPENER-STEP repeat ;

: MARK-PIECE ( ^md part style -- ^piece )
   {: md p:part st:style :}
   md p NEW-PIECE {: pc:^ :}
   st pc PIECE-STYLE !  pc ;

\ Styles the pieces between o and c, dropping the delimiters between.
: WRAP ( ^md ^delim ^delim style -- )
   {: md o:^ c:^ st:style :}
   md md construct part mark-on st MARK-PIECE
   o DELIM-PIECE @ INSERT-AFTER
   md md construct part mark-off st MARK-PIECE
   c DELIM-PIECE @ INSERT-BEFORE
   o NULLABLE:SOME c DELIM-PREV !  c NULLABLE:SOME o DELIM-NEXT ! ;

\ Takes k characters from each run; a spent run goes. The closer to try
\ next.
: USE ( ^md ^delim ^delim n -- nullable<delim> )
   {: md o:^ c:^ k:n :}
   k negate o DELIM-PIECE @ PIECE-COUNT +!
   k negate c DELIM-PIECE @ PIECE-COUNT +!
   o DCOUNT 0= if md o DELIM-PIECE @ UNLINK  md o REMOVE-DELIM then
   c DCOUNT 0= if
      c DELIM-NEXT @  md c DELIM-PIECE @ UNLINK  md c REMOVE-DELIM exit
   then
   c NULLABLE:SOME ;

\ Tildes strike only when both runs are the same length.
: STRIKE ( ^md ^delim ^delim -- nullable<delim> )
   {: md o:^ c:^ :}
   o NULLABLE:SOME c DELIM-PREV !  c NULLABLE:SOME o DELIM-NEXT !
   c DELIM-NEXT @ {: nx :}
   o DCOUNT c DCOUNT = if
      md o c construct style strike WRAP
      md o DELIM-PIECE @ UNLINK  md c DELIM-PIECE @ UNLINK
   then
   md c REMOVE-DELIM  md o REMOVE-DELIM  nx ;

: MATCHED ( ^md ^delim ^delim -- nullable<delim> )
   {: md o:^ c:^ :}
   c DCH [char] ~ = if md o c STRIKE exit then
   o DCOUNT 2 >= c DCOUNT 2 >= and if 2 else 1 then {: k:n :}
   md o c k 2 = if construct style strong else construct style em then
   WRAP
   md o c k USE ;

: UNMATCHED ( ^md ^delim -- nullable<delim> )
   {: md c:^ :}
   c DELIM-NEXT @ {: nx :}
   c DELIM-PREV @ md c FLOOR !
   c DELIM-OPENS @ 0= if md c REMOVE-DELIM then
   nx ;

: CLOSER ( ^delim ^md nullable<delim> -- nullable<delim> )
   {: c:^ md bot :}
   c DELIM-CLOSES @ 0= if c DELIM-NEXT @ exit then
   md c bot OPENER MATCH nullable
      none OF md c UNMATCHED ENDOF
      some OF md swap c MATCHED ENDOF
   ;MATCH ;

: CLOSER-STEP ( nullable<delim> ^md nullable<delim> -- nullable<delim> )
   {: cur md bot :}
   cur MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF md bot CLOSER ENDOF
   ;MATCH ;

: DOWN-STEP ( nullable<delim> nullable<delim> -- nullable<delim> bool )
   {: cur bot :}
   cur MATCH nullable
      none OF cur false ENDOF
      some OF DELIM-PREV @ dup bot = if drop cur false else true then
      ENDOF
   ;MATCH ;

\ The lowest delimiter above bot.
: FIRST-ABOVE ( ^md nullable<delim> -- nullable<delim> )
   {: md bot :}
   md MD-DELIMS @ dup bot = if drop NULLABLE:NONE exit then
   true begin while bot DOWN-STEP repeat ;

\ CommonMark's process emphasis over the delimiters above bot, which it
\ then removes.
: PROCESS ( ^md nullable<delim> -- )
   {: md bot :}
   md bot FILL-FLOORS
   md bot FIRST-ABOVE
   begin dup NULLABLE:SOME? while md bot CLOSER-STEP repeat drop
   bot md MD-DELIMS !
   bot MATCH nullable
      none OF ENDOF
      some OF NULLABLE:NONE swap DELIM-NEXT ! ENDOF
   ;MATCH ;

\ ---- links -------------------------------------------------------------------

: OPEN-BRACKET ( ^md n bool -- )
   {: md k:n img:bool :}
   md md md MD-POS @ dup k + SUB$ LITERAL+ {: pc:^ :}
   k md MD-POS +!
   md MD-SCRATCH @ BRACKETS-NEW {: b:^ :}
   pc b BRACKET-PIECE !  img b BRACKET-IMAGE !
   1 md MD-PUSHES +!  md MD-PUSHES @ b BRACKET-NUMBER !
   md MD-DELIMS @ b BRACKET-BELOW !
   md MD-BRACKETS @ b BRACKET-PREV !
   b NULLABLE:SOME md MD-BRACKETS ! ;

: BANG ( ^md -- )
   {: md :}
   md md MD-POS @ 1+ SUB@ [char] [ = if md 2 true OPEN-BRACKET exit then
   md s" !" TEXT+  1 md MD-POS +! ;

: POP-BRACKET ( ^md -- )
   {: md :}
   md MD-BRACKETS @ MATCH nullable
      none OF ENDOF
      some OF BRACKET-PREV @ md MD-BRACKETS ! ENDOF
   ;MATCH ;

\ Spaces and tabs, at most one line ending, spaces and tabs.
: SPNL ( ^md n -- n )
   {: md at:n :}
   at begin md over SUB@ SPACE? while 1+ repeat
   md over SUB@ LF <> if exit then
   1+ begin md over SUB@ SPACE? while 1+ repeat ;

: ANGLE-STEP ( ^md n -- n bool )
   {: md i:n :}
   md i SUB@ {: c:n :}
   c [char] > = if i 1+ false exit then
   c 0< c LF = or c [char] < = or if -1 false exit then
   c [char] \ = if
      md i 1+ SUB@ dup 0< swap LF = or if -1 false exit then
      i 2 + true exit
   then
   i 1+ true ;

\ Past a destination in `<` and `>` at at, -1 when it is none.
: ANGLE-END ( ^md n -- n )
   {: md at:n :}
   at 1+ true begin while md swap ANGLE-STEP repeat ;

\ How deep a bare destination's parentheses nest, cmark's limit: one
\ deeper is no destination, which bounds each `](`'s scan.
32 constant PARENS

: BARE-STEP ( ^md n n -- n n bool )
   {: md i:n depth:n :}
   md i SUB@ {: c:n :}
   c [char] \ = md i 1+ SUB@ ESCAPABLE? and if i 2 + depth true exit then
   c [char] ( = if i 1+ depth 1+ dup PARENS <= exit then
   c [char] ) = if
      depth 1 < if i depth false exit then
      i 1+ depth 1- true exit
   then
   c 0< c 32 <= or c 127 = or if i depth false exit then
   i 1+ depth true ;

\ Where a destination from at ends, -1 when none is there.
: DEST-END ( ^md n -- n )
   {: md at:n :}
   md at SUB@ [char] < = if md at ANGLE-END exit then
   at 0 true begin while md rot rot BARE-STEP repeat {: e:n depth:n :}
   depth 0<> if -1 exit then
   e at = md e SUB@ [char] ) <> and if -1 exit then
   e ;

: TITLE-STEP ( ^md n n -- n bool )
   {: md i:n q:n :}
   md i SUB@ {: c:n :}
   c 0< if -1 false exit then
   c q = if i 1+ false exit then
   q [char] ) = c [char] ( = and if -1 false exit then
   c [char] \ = md i 1+ SUB@ 0 >= and if i 2 + true exit then
   i 1+ true ;

\ Past a title at p when whitespace comes before it, else p.
: TITLE-END ( ^md n n -- n )
   {: md p:n d:n :}
   p d = if p exit then
   md p SUB@ {: c:n :}
   c [char] " = c [char] ' = or if c else
      c [char] ( <> if p exit then [char] )
   then {: q:n :}
   p 1+ true begin while md swap q TITLE-STEP repeat
   dup 0< if drop p then ;

\ An inline link's `( destination title )` at the cursor: takes it and
\ keeps the destination in dfrom and dto.
: LINK-TAIL? ( ^md -- bool )
   {: md :}
   md MD-POS @ {: at:n :}
   md at SUB@ [char] ( <> if false exit then
   md at 1+ SPNL {: p1:n :}
   md p1 DEST-END {: d:n :}
   d 0< if false exit then
   md p1 SUB@ [char] < = if p1 1+ d 1- else p1 d then
   md MD-DTO !  md MD-DFROM !
   md md md d SPNL d TITLE-END SPNL {: p4:n :}
   md p4 SUB@ [char] ) <> if false exit then
   p4 1+ md MD-POS !  true ;

\ Appends the bytes with backslash escapes taken out, one step.
: UNESCAPE-STEP ( n ^md str -- n )
   {: i:n md s:str :}
   s i BYTE@ [char] \ = i 1+ s STR:LEN < and if
      s i 1+ BYTE@ ESCAPABLE? if md s i 1+ BYTE@ BYTE+ i 2 + exit then
   then
   md s i BYTE@ BYTE+ i 1+ ;

: UNESCAPE+ ( ^md str -- )
   {: md s:str :}
   0 begin dup s STR:LEN < while md s UNESCAPE-STEP repeat drop ;

: MAKE-LINK ( ^md ^bracket -- )
   {: md b:^ :}
   b BRACKET-PIECE @ {: pc:^ :}
   b BRACKET-IMAGE @ {: img:bool :}
   img if construct part image else construct part link then
   pc PIECE-PART !
   md BYTES-COUNT pc PIECE-FROM !
   md md md MD-DFROM @ md MD-DTO @ SUB$ UNESCAPE+
   md BYTES-COUNT pc PIECE-TO !
   md img if construct part image-end else construct part link-end then
   PIECE+ drop
   md b BRACKET-BELOW @ PROCESS
   md POP-BRACKET
   img 0= if b BRACKET-NUMBER @ md MD-DEAD ! then ;

\ No link holds a link: a `[` at or below a link's opens none.
: DEAD? ( ^md ^bracket -- bool )
   {: md b:^ :}
   b BRACKET-IMAGE @ 0=  b BRACKET-NUMBER @ md MD-DEAD @ <=  and ;

: CLOSE-WITH ( ^md ^bracket -- )
   {: md b:^ :}
   md b DEAD? if md s" ]" TEXT+  md POP-BRACKET exit then
   md LINK-TAIL? 0= if md POP-BRACKET  md s" ]" TEXT+ exit then
   md b MAKE-LINK ;

: CLOSE-BRACKET ( ^md -- )
   {: md :}
   1 md MD-POS +!
   md MD-BRACKETS @ MATCH nullable
      none OF md s" ]" TEXT+ ENDOF
      some OF md swap CLOSE-WITH ENDOF
   ;MATCH ;

: INLINE-STEP ( ^md -- )
   {: md :}
   md AT@ {: c:n :}
   c LF = if md NEWLINE exit then
   c [char] \ = if md BACKSLASH exit then
   c [char] ` = if md BACKTICKS exit then
   c [char] * = c [char] _ = or c [char] ~ = or if md DELIM-RUN exit then
   c [char] [ = if md 1 false OPEN-BRACKET exit then
   c [char] ! = if md BANG exit then
   c [char] ] = if md CLOSE-BRACKET exit then
   md PLAIN ;

\ Reads a leaf's inlines into pieces.
: PARSE-INLINE ( ^md str -- )
   {: md s:str :}
   md MD-SCRATCH @ ARENA:RESET
   md BYTES 0 VEC:RESIZE-N
   s md MD-SUB !  0 md MD-POS !
   NULLABLE:NONE md MD-HEAD !  NULLABLE:NONE md MD-TAIL !
   NULLABLE:NONE md MD-DELIMS !  NULLABLE:NONE md MD-BRACKETS !
   0 md MD-PUSHES !  0 md MD-DEAD !
   begin md MD-POS @ s STR:LEN < while md INLINE-STEP repeat
   md NULLABLE:NONE PROCESS ;

\ ---- runs --------------------------------------------------------------------

: OUT ( ^md -- ^JSON:writer ) MD-OUT @ ;

: LOOK! ( ^look bool bool bool bool -- )
   {: lk:^ b:bool i:bool s:bool c:bool :}
   b lk LOOK-B !  i lk LOOK-I !  s lk LOOK-S !  c lk LOOK-C ! ;

: LOOK= ( ^look ^look -- bool )
   {: x:^ y:^ :}
   x LOOK-B @ y LOOK-B @ SAME?  x LOOK-I @ y LOOK-I @ SAME? and
   x LOOK-S @ y LOOK-S @ SAME? and  x LOOK-C @ y LOOK-C @ SAME? and
   x LOOK-HFROM @ y LOOK-HFROM @ = and  x LOOK-HTO @ y LOOK-HTO @ = and ;

: LOOK-COPY ( ^look ^look -- )
   {: x:^ y:^ :}
   y x LOOK-B @ x LOOK-I @ x LOOK-S @ x LOOK-C @ LOOK!
   x LOOK-HFROM @ y LOOK-HFROM !  x LOOK-HTO @ y LOOK-HTO ! ;

\ The marks the open styles give.
: STYLED! ( ^md ^look bool -- )
   {: md lk:^ code:bool :}
   lk md MD-STRONG @ 0 >  md MD-EM @ 0 >  md MD-STRIKE @ 0 >  code LOOK! ;

\ The look of text written now; an image's alt text keeps the look it
\ had outside the image, without code.
: NOW! ( ^md bool -- )
   {: md code:bool :}
   md MD-NOW {: now:^ :}
   md MD-IMAGES @ 0 > if
      md MD-SNAP now LOOK-COPY  false now LOOK-C !
   else md now code STYLED! then
   md MD-LINKS @ 0 > if md MD-HFROM @ md MD-HTO @ else -1 -1 then
   now LOOK-HTO !  now LOOK-HFROM ! ;

: MARK+ ( ^md str bool -- )
   {: md k:str on:bool :}
   on if md OUT JSON:WRITE-COMMA k true JSON:WRITE-FIELD-BOOL drop then ;

: END-RUN ( ^md -- )
   {: md :}
   md MD-RUNNING @ 0= if exit then
   false md MD-RUNNING !
   md OUT JSON:WRITE-STRING-END drop
   md MD-RUN {: r:^ :}
   md s" b" r LOOK-B @ MARK+  md s" i" r LOOK-I @ MARK+
   md s" s" r LOOK-S @ MARK+  md s" c" r LOOK-C @ MARK+
   r LOOK-HFROM @ 0 >= if
      md OUT JSON:WRITE-COMMA s" href"
      md r LOOK-HFROM @ r LOOK-HTO @ BYTES$ JSON:WRITE-FIELD-S drop
   then
   md OUT JSON:WRITE-OBJECT-END drop ;

: START-RUN ( ^md -- )
   {: md :}
   md OUT JSON:WRITE-COMMA JSON:WRITE-OBJECT-START
   s" t" JSON:WRITE-KEY JSON:WRITE-STRING-START drop
   md MD-NOW md MD-RUN LOOK-COPY  true md MD-RUNNING ! ;

: SHOW ( ^md str bool -- )
   {: md s:str code:bool :}
   s STR:LEN 0= if exit then
   md code NOW!
   md MD-RUNNING @ md MD-NOW md MD-RUN LOOK= and 0= if
      md END-RUN  md START-RUN
   then
   md OUT s JSON:WRITE-STRING-PART drop ;

: HARD ( ^md -- )
   {: md :}
   md END-RUN
   md OUT JSON:WRITE-COMMA JSON:WRITE-OBJECT-START
   s" t" s\" \n" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" br" true JSON:WRITE-FIELD-BOOL
   JSON:WRITE-OBJECT-END drop ;

: STYLE+ ( ^md style n -- )
   {: md st:style k:n :}
   st MATCH style
      em OF k md MD-EM +! ENDOF
      strong OF k md MD-STRONG +! ENDOF
      strike OF k md MD-STRIKE +! ENDOF
   ;MATCH ;

\ The outermost link or image gives the destination.
: HREF-IN ( ^md ^piece -- )
   {: md pc:^ :}
   md MD-LINKS @ 0= if
      pc PIECE-FROM @ md MD-HFROM !  pc PIECE-TO @ md MD-HTO !
   then
   1 md MD-LINKS +! ;

: IMAGE-IN ( ^md -- )
   {: md :}
   md MD-IMAGES @ 0= if md md MD-SNAP false STYLED! then
   1 md MD-IMAGES +! ;

: PIECE$ ( ^md ^piece -- str )
   {: md pc:^ :}
   md pc PIECE-FROM @ pc PIECE-TO @ BYTES$ ;

: SHOW-PIECE ( ^md ^piece -- )
   {: md pc:^ :}
   pc PIECE-PART @ MATCH part
      text OF md md pc PIECE$ false SHOW ENDOF
      literal OF md md pc PIECE$ false SHOW ENDOF
      delim OF
         md md pc PIECE-FROM @ dup pc PIECE-COUNT @ + BYTES$ false SHOW
      ENDOF
      code OF md md pc PIECE$ true SHOW ENDOF
      soft OF md s\" \n" false SHOW ENDOF
      hard OF md HARD ENDOF
      mark-on OF md pc PIECE-STYLE @ 1 STYLE+ ENDOF
      mark-off OF md pc PIECE-STYLE @ -1 STYLE+ ENDOF
      link OF md pc HREF-IN ENDOF
      image OF md pc HREF-IN  md IMAGE-IN ENDOF
      link-end OF -1 md MD-LINKS +! ENDOF
      image-end OF -1 md MD-LINKS +!  -1 md MD-IMAGES +! ENDOF
   ;MATCH ;

: SHOW-STEP ( nullable<piece> ^md -- nullable<piece> )
   {: cur md :}
   cur MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF dup PIECE-NEXT @ swap md swap SHOW-PIECE ENDOF
   ;MATCH ;

\ Writes a leaf's text as an array of runs.
: RUNS ( ^md str -- )
   {: md s:str :}
   md s TRIM-WS PARSE-INLINE
   0 md MD-EM !  0 md MD-STRONG !  0 md MD-STRIKE !
   0 md MD-LINKS !  0 md MD-IMAGES !  false md MD-RUNNING !
   md OUT JSON:WRITE-ARRAY-START drop
   md MD-HEAD @ begin dup NULLABLE:SOME? while md SHOW-STEP repeat drop
   md END-RUN
   md OUT JSON:WRITE-ARRAY-END drop ;

\ ---- blocks ------------------------------------------------------------------

: KEY+ ( ^md str -- )
   {: md k:str :} md OUT JSON:WRITE-COMMA k JSON:WRITE-KEY drop ;

: FIELD-S ( ^md str str -- )
   {: md k:str v:str :}
   md OUT JSON:WRITE-COMMA k v JSON:WRITE-FIELD-S drop ;

: FIELD-B ( ^md str bool -- )
   {: md k:str v:bool :}
   md OUT JSON:WRITE-COMMA k v JSON:WRITE-FIELD-BOOL drop ;

: FIELD-N ( ^md str n -- )
   {: md k:str v:n :}
   md OUT JSON:WRITE-COMMA k v JSON:WRITE-FIELD-INT drop ;

: OBJECT ( ^md str -- )
   {: md k:str :}
   md OUT JSON:WRITE-COMMA JSON:WRITE-OBJECT-START drop
   md s" k" k FIELD-S ;

: ARRAY ( ^md str -- )
   {: md k:str :} md k KEY+  md OUT JSON:WRITE-ARRAY-START drop ;

: TEXT$ ( ^md ^node -- str )
   {: md nd:^ :} md nd NODE-FROM @ nd NODE-TO @ POOL$ ;

\ A paragraph left empty by a task marker is not written.
: PARA-OUT ( ^md ^node -- )
   {: md nd:^ :}
   md nd TEXT$ TRIM-WS {: s:str :}
   s STR:LEN 0= if exit then
   md s" p" OBJECT  md s" runs" KEY+  md s RUNS
   md OUT JSON:WRITE-OBJECT-END drop ;

: HEADING-OUT ( ^md ^node -- )
   {: md nd:^ :}
   md s" h" OBJECT  md s" level" nd NODE-LEVEL @ FIELD-N
   md s" runs" KEY+  md md nd TEXT$ RUNS
   md OUT JSON:WRITE-OBJECT-END drop ;

\ The text with backslash escapes taken out, in the bytes.
: UNESCAPED ( ^md str -- str )
   {: md s:str :}
   md BYTES 0 VEC:RESIZE-N  md s UNESCAPE+  md 0 md BYTES-COUNT BYTES$ ;

: FENCE-OUT ( ^md ^node -- )
   {: md nd:^ :}
   md s" code" OBJECT
   md s" lang"
   md md nd NODE-FROM @ nd NODE-MID @ POOL$ FIRST-WORD UNESCAPED FIELD-S
   md s" text" md nd NODE-MID @ 1+ nd NODE-TO @ POOL$ DROP-LF FIELD-S
   md OUT JSON:WRITE-OBJECT-END drop ;

\ ---- tables --------------------------------------------------------------

: ALIGN$ ( str -- str )
   {: s:str :}
   s STR:LEN 0= if s" " exit then
   s 0 BYTE@ [char] : =  s s STR:LEN 1- BYTE@ [char] : =
   {: l:bool r:bool :}
   l r and if s" c" exit then
   l if s" l" exit then
   r if s" r" exit then
   s" " ;

: ALIGN-STEP ( n ^md str -- n bool )
   {: at:n md s:str :}
   s at NEXT-CELL {: c:str nx:n ok:bool :}
   ok if md OUT JSON:WRITE-COMMA c ALIGN$ JSON:WRITE-STRING drop then
   nx ok ;

: ALIGNS ( ^md str -- )
   {: md s:str :}
   md s" align" ARRAY
   s FIRST-CELL true begin while md s ALIGN-STEP repeat drop
   md OUT JSON:WRITE-ARRAY-END drop ;

\ A cell's runs; `\|` is `|`.
: CELL-RUNS ( ^md str -- )
   {: md s:str :}
   md MD-CELL @ {: v:^ :}
   v 0 VEC:RESIZE-N
   s STR:LEN 0 ?do
      s i BYTE@ [char] \ = i 1+ s STR:LEN < and if
         s i 1+ BYTE@ [char] | <> if s i BYTE@ v VEC:PUSH c! then
      else s i BYTE@ v VEC:PUSH c! then
   loop
   md OUT JSON:WRITE-COMMA drop
   md v VEC:BYTES RUNS ;

\ The cell at at, if there is one: where the next starts and whether it
\ was there.
: CELL-OUT ( n ^md str -- n bool )
   {: at:n md s:str :}
   s at NEXT-CELL {: c:str nx:n ok:bool :}
   ok if md c CELL-RUNS then
   nx ok ;

: ROW-OUT ( ^md str n -- )
   {: md s:str cols:n :}
   md OUT JSON:WRITE-ARRAY-START drop
   s FIRST-CELL  cols 0 ?do md s CELL-OUT 0= if leave then loop drop
   md OUT JSON:WRITE-ARRAY-END drop ;

: ROW-STEP ( nullable<node> ^md n -- nullable<node> )
   {: cur md cols:n :}
   cur MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: r:^ :}
         md OUT JSON:WRITE-COMMA drop  md md r TEXT$ cols ROW-OUT
         r NODE-NEXT @
      ENDOF
   ;MATCH ;

: TABLE-OUT ( ^md ^node -- )
   {: md nd:^ :}
   md nd NODE-FROM @ nd NODE-MID @ POOL$ {: head:str :}
   md nd NODE-MID @ 1+ nd NODE-TO @ POOL$ {: row:str :}
   row CELL-COUNT {: cols:n :}
   md s" table" OBJECT
   md row ALIGNS
   md s" head" KEY+  md head cols ROW-OUT
   md s" rows" ARRAY
   nd NODE-FIRST @ begin dup NULLABLE:SOME? while md cols ROW-STEP repeat
   drop
   md OUT JSON:WRITE-ARRAY-END JSON:WRITE-OBJECT-END drop ;

\ ---- lists ---------------------------------------------------------------

\ Whether a blank line lies between nd and the block after it.
: GAP? ( ^node -- bool )
   {: nd:^ :}
   nd NODE-NEXT @ MATCH nullable
      none OF false ENDOF
      some OF NODE-TOP @ 1- nd NODE-END @ <> ENDOF
   ;MATCH ;

: ANY-STEP ( nullable<node> [ ^node -- bool ] -- nullable<node> bool )
   {: cur xt :}
   cur MATCH nullable
      none OF NULLABLE:NONE false ENDOF
      some OF dup NODE-NEXT @ swap xt execute ENDOF
   ;MATCH ;

\ Whether the test holds for a node from first on.
: ANY? ( nullable<node> [ ^node -- bool ] -- bool )
   {: first xt :}
   first false begin over NULLABLE:SOME? over 0= and while
      drop xt ANY-STEP
   repeat nip ;

: LOOSE-ITEM? ( ^node -- bool )
   {: it:^ :}
   it GAP? if true exit then
   it NODE-FIRST @ [: GAP? ;] ANY? ;

: TIGHT? ( ^node -- bool ) NODE-FIRST @ [: LOOSE-ITEM? ;] ANY? 0= ;

: LIST-HEAD ( ^md ^node -- )
   {: md nd:^ :}
   md s" list" OBJECT
   md s" ordered" nd NODE-ORDERED @ FIELD-B
   nd NODE-ORDERED @ if md s" start" nd NODE-NUMBER @ FIELD-N then
   md s" tight" nd TIGHT? FIELD-B
   md s" items" ARRAY ;

\ 1 checked, 0 unchecked, -1 no task; a first paragraph's `[ ]`, `[x]` or
\ `[X]` and the space or tab after it leave the paragraph.
: TASK-PARA ( ^md ^node -- n )
   {: md p:^ :}
   p PARA? 0= if -1 exit then
   md p TEXT$ {: s:str :}
   s STR:LEN 4 < if -1 exit then
   s 0 BYTE@ [char] [ <> s 2 BYTE@ [char] ] <> or if -1 exit then
   s 3 BYTE@ SPACE? 0= if -1 exit then
   s 1 BYTE@ {: c:n :}
   c SPACE? c [char] x = or c [char] X = or 0= if -1 exit then
   4 p NODE-FROM +!
   c SPACE? if 0 else 1 then ;

: ITEM-HEAD ( ^md ^node -- )
   {: md nd:^ :}
   md OUT JSON:WRITE-COMMA JSON:WRITE-OBJECT-START drop
   md s" check" KEY+
   nd NODE-FIRST @ MATCH nullable
      none OF -1 ENDOF
      some OF md swap TASK-PARA ENDOF
   ;MATCH {: t:n :}
   t 0< if md OUT JSON:WRITE-NULL drop
   else md OUT t 0 > JSON:WRITE-BOOL drop then
   md s" parts" ARRAY ;

\ ---- the walk ----------------------------------------------------------------

\ Writes nd, or a container's head: true when its blocks follow.
: ENTER ( ^md ^node -- bool )
   {: md nd:^ :}
   nd PARA? if md nd PARA-OUT false exit then
   nd HEADING? if md nd HEADING-OUT false exit then
   nd FENCE? if md nd FENCE-OUT false exit then
   nd TABLE? if md nd TABLE-OUT false exit then
   nd QUOTE? if md s" quote" OBJECT  md s" parts" ARRAY true exit then
   nd LIST? if md nd LIST-HEAD true exit then
   nd ITEM? if md nd ITEM-HEAD true exit then
   md s" rule" OBJECT  md OUT JSON:WRITE-OBJECT-END drop  false ;

: CLOSE-NODE ( ^md -- )
   OUT JSON:WRITE-ARRAY-END JSON:WRITE-OBJECT-END drop ;

\ The next node to write after nd: climbs while a node has no next,
\ closing each container it leaves; none at the document's end.
: AFTER ( ^md ^node -- nullable<node> )
   {: md nd:^ :}
   nd begin dup NODE-NEXT @ NULLABLE:SOME? 0= while
      NODE-PARENT @ dup DOC? if drop NULLABLE:NONE exit then
      md CLOSE-NODE
   repeat NODE-NEXT @ ;

: VISIT ( ^md ^node -- nullable<node> )
   {: md nd:^ :}
   md nd ENTER if
      nd NODE-FIRST @ dup NULLABLE:SOME? if exit then drop
      md CLOSE-NODE
   then
   md nd AFTER ;

: WALK-STEP ( nullable<node> ^md -- nullable<node> )
   {: cur md :}
   cur MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF md swap VISIT ENDOF
   ;MATCH ;

: WALK ( ^md -- )
   {: md :}
   md OUT JSON:WRITE-ARRAY-START drop
   md MD-DOC @ NODE-FIRST @
   begin dup NULLABLE:SOME? while md WALK-STEP repeat drop
   md OUT JSON:WRITE-ARRAY-END drop ;

\ ---- the read --------------------------------------------------------------

: NEW-MD ( str n ^JSON:writer ^ARENA:arena -- ^md )
   {: s:str cap:n w a:^ :}
   a MDS-NEW {: md:^ :}
   s md MD-TEXT !  cap md MD-CAP !  w md MD-OUT !  a md MD-ARENA !
   a ARENA:NEW-IN md MD-SCRATCH !
   a ARENA:ALLOCATOR {: al :}
   al VEC:NEW-BYTES md MD-POOL !
   al VEC:NEW-BYTES md MD-BUF !
   al VEC:NEW-BYTES md MD-CELL !
   al 0 [type] pending VEC:NEW md MD-STARTS !
   al FLOORS [type] floor VEC:NEW md MD-FLOORS !
   a NODES-NEW {: d:^ :}
   construct kind doc d NODE-KIND !  d d NODE-PARENT !  true d NODE-OPEN !
   d md MD-DOC !  d md MD-TIP !  d md MD-MATCHED !
   md ;

: READ-IN ( str n ^JSON:writer ^ARENA:arena -- )
   NEW-MD {: md:^ :}
   md construct leaf flow BLOCKS
   md WALK ;

public

\ Writes the text's blocks as one JSON array, nesting at most n deep.
: >JSON ( str n ^JSON:writer -- ^JSON:writer )
   {: s:str cap:n w :}
   ARENA:NEW {: a:^ :}
   [: s cap w a READ-IN ;] [: a ARENA:RELEASE ;] finally  w ;

;package
