\ html-stream.f - an HTML page read as events, package HTML-STREAM, with no
\ tree and no libxml2. SOURCE settles a page's encoding and gives its text in
\ UTF-8; NEXT steps a cursor over that text to each element's start, each text
\ and each element's end, in document order. SCAN gives the tags and texts as the
\ page writes them.
\ EVENTS. A cursor's names are in lower case, SCAN's as written. A start's
\ attributes are raw: ATTR finds one and TEXT reads its character references.
\ An element whose start is marked empty has no end event. A text marked raw,
\ such as a script's or a style's, has no references to read.
\ BLOCKS. Every element but a formatting one is a block here, span too. Blocks nest, as
\ in HTML:OPEN's tree of the page without its formatting tags, but that a formatting
\ element's end tag also ends an ordinary block begun in it, such as span: at once, or
\ with the block in it where that is not ordinary.
\ FORMATTING ELEMENTS are a, b, big, code, em, font, i, nobr, s, small, strike,
\ strong, tt and u. Each has one start, where its tag is, and one end, where the
\ HTML standard takes it out for good, and holds over each text between the two, in
\ whatever blocks: `<b>x<p>y</b>z` is b's start, x, p's start, y, b's end, z, p's
\ end. They overlap blocks and each other, so a reader keeps those open in a list,
\ and an end says by SERIAL which one it ends: an older b can end before a newer
\ one. DEPTH counts blocks alone.
\ A SERIAL names one open element at a time, and those of the formatting elements open
\ rise in the order they stand, the outermost first. The standard's end tag passes
\ eight blocks at most and has its element go on in the eighth. Where formatting
\ elements that stood in it then stand round it, they and it are told ended there and
\ begun again, and share out the serials they had in their new order.
\ A CELL (td, th, caption, object, applet, marquee or template) shuts out those whose
\ block has ended and that no text has brought back since: in `<p><b>T</p><table>
\ <tr><td>x` x is not bold, and a text behind the table is. MARKER says at its start
\ from which SERIAL on.
\ At a block's end the ends of the formatting elements that go with it come first,
\ the newest first, and at the page's all that are open end before html. Where
\ anything but blanks and comments follows `</html>`, they stay open past html's end
\ and may end with no block open. A formatting tag before the body waits for it, or
\ for a frameset.
\ WHERE THEY DIFFER from the standard's. A text has the formatting elements of the
\ tree as it stands when the text is read: an end tag that later moves the text's
\ block (`<a><b><i><u><s><div>x</a>`) changes no text already told. Where a block
\ here is not the standard's (HTML:OPEN's blocks: a page without a doctype, a table
\ part with no table or row, `<p/>`), its formatting elements follow the block here.
\ One whose block has ended still holds, by these events, over blanks straight in a
\ table and over raw text in the body (a script's, a style's, a title's). An object,
\ applet or marquee that another element's end closes ends here as with its own end tag.
\ The standard leaves its marker, so that the cell or caption round it clears that one
\ and not its own: in `<table><tr><td><b><object>x</table>y` y is bold there, not here.
\ WHERE OPEN DIFFERS. CR and CR LF stay as written, a boolean attribute without
\ a value is empty, a frameset's own text and the text after it are dropped, a
\ tag the page ends in gives no event, and neither a name's length nor the open
\ elements are limited.
\ STORAGE CLASS. CALLER-OWNED: the caller keeps the text whole while a cursor
\ reads it and closes each cursor, which holds its open elements and the events of
\ one tag or text, or those SEEK gathers, at most. The tables are only read after
\ load.
require src/lib/string.f
require src/lib/string-option.f
require src/lib/adt/option.f
require src/lib/embed.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/utf8-scalar.f
require src/lib/arena.f
require src/lib/heap.f
require src/lib/map.f
require src/lib/map-core.f
require src/lib/siphash.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/allocator.f
require src/lib/encoding.f
require src/lib/encoding/data.f
require src/lib/html/encoding.f
require src/lib/html-source.f

package HTML-STREAM
public
SUMTYPE stream-event
   VARIANT start str str bool ;VARIANT
   VARIANT end str ;VARIANT
   VARIANT text str bool ;VARIANT
;SUMTYPE

private
: S-BYTE ( str n -- n ) {: s:str i:n :}
   i s STR:LEN < if s STR:DATA i + c@ else -1 then ;
: S-SLICE ( str n n -- str ) {: s:str a:n b:n :} s a b a - STR:SLICE ;
: S-WHITE? ( n -- bool ) {: b:n :}
   b 9 = b 10 = or b 12 = or b 13 = or b 32 = or ;
: S-LETTER? ( n -- bool ) $20 or {: b:n :} b 97 >= b 122 <= and ;
: S-NAME-STOP? ( n -- bool ) {: b:n :}
   b S-WHITE? b [char] / = or b [char] > = or b 0< or ;
: S-ATTR-STOP? ( n -- bool ) dup [char] = = swap S-NAME-STOP? or ;
: S-TO ( str n [ n -- bool ] -- n ) {: s:str i:n stop :}
   i begin dup s STR:LEN < if dup s STR:DATA + c@ stop execute 0= else false then while 1+ repeat ;
: S-SPACES ( str n -- n ) [: S-WHITE? 0= ;] S-TO ;
: S-PREFIX? ( str n str -- bool ) {: s:str i:n t:str :}
   i t STR:LEN + s STR:LEN > if false exit then
   s i t STR:LEN STR:SLICE t STR:= ;
: S-PREFIX-CI? ( str n str -- bool ) {: s:str i:n t:str :}
   i t STR:LEN + s STR:LEN > if false exit then
   s i t STR:LEN STR:SLICE t STR:=CI ;
: S-FIND ( str n str -- n ) {: s:str i:n t:str :}
   \ Most lexical searches are one delimiter byte; the library's bounded
   \ byte index needs no two-way substring preprocessing.
   t STR:LEN 1 = if
      i 0< i s STR:LEN >= or if s STR:LEN exit then
      s i s STR:LEN i - STR:SLICE t STR:DATA c@ STR:INDEX-OF MATCH option
         none OF s STR:LEN ENDOF some OF IDX>N i + ENDOF ;MATCH exit
   then
   s t i STR:FIND-SUB-FROM MATCH option none OF s STR:LEN ENDOF some OF IDX>N ENDOF ;MATCH ;
: S-PASS ( str n str -- n ) {: s:str i:n t:str :}
   s i t S-FIND t STR:LEN + s STR:LEN min ;
: S-QUOTE? ( n -- bool ) dup [char] " = swap [char] ' = or ;
\ A quoted attribute ends only on its own quote; unquoted '/' is part of
\ the value. The state between attributes, not a trailing slash in a value,
\ is what identifies '/>'. A malformed tag at EOF is not emitted.
: S-VALUE-END ( str n -- n ) {: s:str i:n :}
   s i S-BYTE {: b:n :}
   b S-QUOTE? if s i 1+ [: b = ;] S-TO 1+ s STR:LEN min exit then
   s i [: dup S-WHITE? swap [char] > = or ;] S-TO ;
: S-ATTR-END ( str n -- n bool bool ) {: s:str i:n :}
   i begin
      {: p:n :} s p S-SPACES {: q:n :}
      s q S-BYTE {: b:n :}
      b 0< if q false false exit then
      b [char] > = if q 1+ false true exit then
      s q s" />" S-PREFIX? if q 2 + true true exit then
      b [char] / = if q 1+ else
         s q 1+ [: S-ATTR-STOP? ;] S-TO {: e:n :}
         s e S-SPACES {: k:n :}
         s k S-BYTE [char] = = if s k 1+ S-SPACES {: v:n :} s v S-VALUE-END else e then
      then
   again ;
: S-NAME ( str n -- str n ) {: s:str a:n :}
   s a [: S-NAME-STOP? ;] S-TO {: e:n :} s a e S-SLICE e ;
: S-RAW? ( str -- bool ) {: name:str :}
   name s" script" STR:=CI name s" style" STR:=CI or name s" xmp" STR:=CI or
   name s" iframe" STR:=CI or name s" noembed" STR:=CI or name s" noframes" STR:=CI or
   name s" plaintext" STR:=CI or ;
: S-RCDATA? ( str -- bool ) {: name:str :} name s" title" STR:=CI name s" textarea" STR:=CI or ;
\ Find the matching raw/RCDATA end tag, not a name prefix such as </scriptx>.
 : S-RAW-MATCH? ( str n str -- bool ) {: source:str at:n name:str :}
   source at name S-PREFIX-CI? if
      source at name STR:LEN + S-BYTE dup 0< 0= swap S-NAME-STOP? and
   else false then ;
: S-SCRIPT-END ( str n str -- n ) {: source:str i:n name:str :}
   i 0 begin
      {: at:n mode:n :}
      at source STR:LEN >= if at exit then
      source at S-BYTE [char] < = if
         mode 0= source at s" <!--" S-PREFIX? and if at 2 + 1 else
            source at s" </" S-PREFIX? if
               source at 2 + name S-RAW-MATCH? if
                  mode 2 = if at 2 + name STR:LEN + 1 else at exit then
               else at 1+ mode then
            else
               mode 1 = source at 1+ name S-RAW-MATCH? and if at 1+ name STR:LEN + 2 else at 1+ mode then
            then
         then
      else
         mode 0<> source at s" -->" S-PREFIX? and if at 3 + 0 else at 1+ mode then
      then
   again ;
: S-RAW-END ( str n str -- n ) {: source:str i:n name:str :}
   name s" plaintext" STR:=CI if source STR:LEN exit then
   name s" script" STR:=CI if source i name S-SCRIPT-END exit then
   i begin
      {: at:n :} source at s" </" S-FIND {: p:n :}
      p source STR:LEN = if p exit then
      source p 2 + name S-RAW-MATCH? if p exit then
      p 2 +
   again ;
: S-COMMENT-END ( str n -- n ) {: s:str i:n :}
   s i S-BYTE [char] > = if i 1+ exit then
   s i s" ->" S-PREFIX? if i 2 + exit then
   i begin
      {: p:n :} s p s" >" S-FIND {: e:n :}
      e s STR:LEN = if e exit then
      e i 2 + >= if s e 2 - s" -->" S-PREFIX? if e 1+ exit then then
      e i 3 + >= if s e 3 - s" --!>" S-PREFIX? if e 1+ exit then then
      e 1+
   again ;
: S-END ( str n -- str n bool ) {: s:str i:n :}
   s i 2 + S-NAME {: name:str e:n :}
   s e S-ATTR-END {: next:n empty:bool complete:bool :}
   name next complete ;
: S-START ( str n -- str str n bool bool ) {: s:str i:n :}
   s i 1+ S-NAME {: name:str e:n :}
   s e S-ATTR-END {: next:n empty:bool complete:bool :}
   name s e next S-SLICE next empty complete ;
: S-TEXT ( str n n bool [ &stream-event -- ] -- )
   {: s:str a:n b:n raw:bool emit :}
   a b < if s a b S-SLICE raw construct stream-event text emit execute then ;
: S-ELEMENT ( str n [ &stream-event -- ] -- n ) {: s:str i:n emit :}
   s i S-START {: name:str attrs:str next:n empty:bool complete:bool :}
   complete 0= if s STR:LEN exit then
   name attrs empty construct stream-event start emit execute
   empty 0= if name S-RAW? name S-RCDATA? or if
      s next name S-RAW-END {: e:n :}
      s next e name S-RAW? emit S-TEXT e exit
   then then
   next ;
: S-MARKUP ( str n [ &stream-event -- ] -- n ) {: s:str i:n emit :}
   s i s" <!--" S-PREFIX? if s i 4 + S-COMMENT-END exit then
   s i 1+ S-BYTE {: b:n :}
   b [char] ! = b [char] ? = or if s i 2 + s" >" S-PASS exit then
   b [char] / = if s i 2 + S-BYTE S-LETTER? if
      s i S-END {: name:str next:n complete:bool :}
      complete if name construct stream-event end emit execute then next exit
   then
      s i 2 + S-BYTE 0< if s i i 2 + false emit S-TEXT i 2 + exit then
      s i 2 + s" >" S-PASS exit
   then
   b S-LETTER? if s i emit S-ELEMENT exit then
   s i i 1+ false emit S-TEXT i 1+ ;
public
\ Lexical events, with comments/declarations skipped. A literal '<' that
\ does not begin a tag is text. Characters are emitted in source order.
: SCAN ( str [ &stream-event -- ] -- ) {: s:str emit :}
   0 begin dup s STR:LEN < while
      {: i:n :} s i s" <" S-FIND {: p:n :}
      s i p false emit S-TEXT
      p s STR:LEN < if s p emit S-MARKUP else p then
   repeat drop ;

private
\ The trie of named character references that tools/html/generate.f makes.
s" html/entities.bin" EMBED:DATA S-ENTITIES
: S-TABLE ( -- ^u8 ) S-ENTITIES cell+ BYTE-VIEW ;
: S-NODES ( -- n ) S-TABLE LE:U32@ ;
: S-NODE ( n -- ^u8 ) 8 * S-TABLE + 8 + ;
: S-EDGES ( -- ^u8 ) S-NODES S-NODE ;
: S-VALUES ( -- ^u8 ) S-EDGES S-TABLE 4 + LE:U32@ 4 * + ;
: S-EDGE ( n n -- n ) {: node:n byte:n :}
   node S-NODE LE:U32@ {: word:n :}
   word $FFFFFF and {: first:n :} word 24 rshift {: count:n :}
   0 count begin over over < while
      {: lo:n hi:n :} lo hi + 2 / {: mid:n :}
      S-EDGES first mid + 4 * + LE:U32@ {: edge:n :}
      edge 24 rshift {: key:n :}
      key byte = if edge $FFFFFF and exit then
      key byte < if mid 1+ hi else lo mid then
   repeat 2drop -1 ;
: S-ENTITY-VALUE ( n -- str ) S-NODE 4 + LE:U32@ {: word:n :}
   S-VALUES word $FFFFFF and + word 24 rshift >str ;
\ Longest matching named reference. Legacy no-semicolon spellings must not
\ be read from an attribute before an ASCII alphanumeric or '='.
: S-NAMED ( str n bool -- str n ) {: s:str i:n attr:bool :}
   i 0 i s" " begin
      {: at:n node:n best:n value:str :}
      node s at S-BYTE S-EDGE {: next:n :}
      next 0< if value best exit then
      next S-ENTITY-VALUE {: found:str :}
      found STR:LEN 0= if at 1+ next best value else
         attr s at S-BYTE [char] ; <> and
         s at 1+ S-BYTE dup STR:ALNUM? swap [char] = = or and
         if at 1+ next best value else at 1+ next at 1+ found then
      then
   again ;
: S-DIGIT ( n bool -- n ) {: b:n hex:bool :}
   hex if b STR:HEX-DIGIT? if b STR:HEX-DIGIT-VALUE else -1 then exit then
   b [char] 0 >= b [char] 9 <= and if b [char] 0 - else -1 then ;
: S-CP ( n -- n ) {: cp:n :}
   cp 0= cp UTF8:SCALAR? 0= or if $FFFD exit then
   cp $80 < cp $9F > or if cp exit then
   \ WHATWG numeric reference replacement table, including unmapped controls.
   cp case
      $80 of $20AC endof $82 of $201A endof $83 of $0192 endof
      $84 of $201E endof $85 of $2026 endof $86 of $2020 endof
      $87 of $2021 endof $88 of $02C6 endof $89 of $2030 endof
      $8A of $0160 endof $8B of $2039 endof $8C of $0152 endof
      $8E of $017D endof $91 of $2018 endof $92 of $2019 endof
      $93 of $201C endof $94 of $201D endof $95 of $2022 endof
      $96 of $2013 endof $97 of $2014 endof $98 of $02DC endof
      $99 of $2122 endof $9A of $0161 endof $9B of $203A endof
      $9C of $0153 endof $9E of $017E endof $9F of $0178 endof
      cp swap
   endcase ;
: S-NUMBER ( str n -- n n bool ) {: s:str i:n :}
   s i S-BYTE dup [char] x = swap [char] X = or {: hex:bool :}
   i hex if 1+ then {: a:n :}
   a 0 begin
      {: at:n cp:n :}
      s at S-BYTE hex S-DIGIT {: digit:n :}
      digit 0< if
         at a = if 0 i false exit then
         cp S-CP at s at S-BYTE [char] ; = if 1+ then true exit
      then
      at 1+ cp $10FFFF min hex if 16 else 10 then * digit + $110000 min
   again ;
: S-REF ( str n bool ^u8 [ &str -- ] -- n bool )
   {: s:str i:n attr:bool scratch:^ emit :}
   s i S-BYTE [char] # = if
      s i 1+ S-NUMBER {: cp:n next:n found:bool :}
      found 0= if i false exit then
      cp scratch UTF8:SCALAR! scratch - scratch swap >str emit execute next true exit
   then
   s i attr S-NAMED {: value:str next:n :}
   value STR:LEN 0= if i false exit then value emit execute next true ;
: S-DECODE ( str bool [ &str -- ] ^u8 -- ) {: s:str attr:bool emit scratch:^ :}
   0 begin dup s STR:LEN < while
      {: i:n :} s i s" &" S-FIND {: p:n :}
      p i > if s i p S-SLICE emit execute then
      p s STR:LEN >= if p else
         s p 1+ attr scratch emit S-REF {: next:n found:bool :}
         found if next else s p 1 STR:SLICE emit execute p 1+ then
      then
   repeat drop ;
public
\ Decode character references in text, or in an attribute when attr=true.
\ The sink consumes borrowed spans immediately (numeric replacements use
\ four bytes of scratch). No copy of the full text or attribute is made.
: TEXT ( str bool [ &str -- ] -- )
   4 MEM:BYTES-ALLOC-LEN [: drop S-DECODE ;] MEM:WITH-BYTES ;

private
: S-ATTRIBUTE ( str n -- str str n bool ) {: s:str i:n :}
   s i S-SPACES {: a:n :}
   s a S-BYTE {: b:n :}
   b 0< b [char] > = or s a s" />" S-PREFIX? or if s" " s" " a false exit then
   b [char] / = if s" " s" " a 1+ true exit then
   s a 1+ [: S-ATTR-STOP? ;] S-TO {: e:n :}
   s a e S-SLICE {: name:str :}
   s e S-SPACES {: k:n :}
   s k S-BYTE [char] = <> if name s" " e true exit then
   s k 1+ S-SPACES {: v:n :}
   s v S-BYTE S-QUOTE? if
      s v S-VALUE-END {: next:n :}
      name s v 1+ next 1- v 1+ max S-SLICE next true exit
   then
   s v S-VALUE-END {: next:n :}
   name s v next S-SLICE next true ;
public
\ The first matching attribute's raw value, and whether it exists. Only
\ the requested value need be decoded with TEXT; unused attributes never
\ acquire separate storage. Boolean names without a value read as empty here.
: ATTR ( str str -- str bool ) {: attrs:str want:str :}
   0 begin
      attrs swap S-ATTRIBUTE {: name:str value:str next:n more:bool :}
      more 0= if s" " false exit then
      name want STR:=CI if value true exit then
      next
   again ;

private
\ libxml2's repair table (data/html/PROVENANCE.md). ID 0 is an unknown element,
\ which closes nothing and has the lowest priority.
s" html/recovery.bin" EMBED:DATA S-RECOVERY
: R-TABLE ( -- ^u8 ) S-RECOVERY cell+ BYTE-VIEW ;
: R-COUNT ( -- n ) R-TABLE LE:U32@ ;
: R-ENTRY ( n -- ^u8 ) 12 * R-TABLE + 4 + ;
: R-MATRIX ( -- ^u8 ) R-COUNT R-ENTRY ;
: R-NAMES ( -- ^u8 ) R-MATRIX R-COUNT dup * + ;
: R-NAME ( n -- str ) R-ENTRY {: p:^ :} R-NAMES p 4 + LE:U16@ + p 6 + c@ >str ;
: R-RANK ( n -- n ) R-ENTRY 7 + c@ ;
: R-VOID? ( n -- bool ) R-ENTRY 8 + c@ 0<> ;
: R-CLOSE? ( n n -- bool ) R-COUNT rot * + R-MATRIX + c@ 0<> ;
: R-HASH ( str -- n ) {: name:str :}
   2166136261 name STR:LEN 0 ?do
      name STR:DATA i + c@ STR:ASCII-LOWER xor 16777619 * $FFFFFFFF and
   loop ;
: R-ID ( str -- n ) {: name:str :}
   name R-HASH {: hash:n :}
   1 R-COUNT begin over over < while
      {: lo:n hi:n :} lo hi + 2 / {: mid:n :}
      mid R-ENTRY LE:U32@ {: key:n :}
      key hash = if mid R-NAME name STR:=CI if mid else 0 then exit then
      key hash < if mid 1+ hi else lo mid then
   repeat 2drop 0 ;
public
\ A tag's ID in the table this build carries, 0 for a tag not in it.
: TAG-ID ( str -- n ) R-ID ;
: TAG-COUNT ( -- n ) R-COUNT ;
private
\ An unknown name with a capital is copied, and the copy lasts until the
\ cursor's next event after its element's end; a known name is the table's and
\ any other the page's.
: R-KEY ( str n ^ALLOC:allocator -- str bool ) {: spelling:str id:n al:^ :}
   id 0<> if id R-NAME false exit then
   spelling STR:LEN 0 ?do
      spelling STR:DATA i + c@ dup STR:ASCII-LOWER <> if
         al spelling STR:LEN ALLOC:BYTES drop {: p:^ :}
         spelling STR:LEN 0 ?do spelling STR:DATA i + c@ STR:ASCII-LOWER p i + c! loop
         p spelling STR:LEN >str true unloop exit
      then
   loop spelling false ;
\ A tag's kind and traits, as tools/html/generate.f writes them.
0 constant ORDINARY
1 constant FORMATTING
3 constant CELL-KIND
4 constant RAW
1 constant RECONSTRUCTS
2 constant TABLE-CONTEXT
4 constant TABLE-PART
: R-KIND ( n -- n ) R-ENTRY 9 + c@ ;
: R-TRAIT? ( n n -- bool ) {: id:n trait:n :} id R-ENTRY 10 + c@ trait and 0<> ;
s" a" R-ID constant A-ID
s" base" R-ID constant BASE-ID
s" body" R-ID constant BODY-ID
s" br" R-ID constant BR-ID
s" frame" R-ID constant FRAME-ID
s" frameset" R-ID constant FRAMESET-ID
s" head" R-ID constant HEAD-ID
s" html" R-ID constant HTML-ID
s" link" R-ID constant LINK-ID
s" meta" R-ID constant META-ID
s" nobr" R-ID constant NOBR-ID
s" noframes" R-ID constant NOFRAMES-ID
s" p" R-ID constant P-ID
s" script" R-ID constant SCRIPT-ID
s" select" R-ID constant SELECT-ID
s" style" R-ID constant STYLE-ID
s" table" R-ID constant TABLE-ID
s" title" R-ID constant TITLE-ID
\ order numbers frames and marks by their starts' serials. prior-changed and
\ prior-cell are the state's changed and cell from before the frame, and post its
\ slot among the marks, 0 where none was alive when it began.
STRUCTURE stream-frame DERIVE addr
   FIELD name str
   FIELD owned bool
   FIELD ident n
   FIELD previous n
   FIELD prior-rank n
   FIELD begun n
   FIELD prior-changed n
   FIELD prior-cell n
   FIELD post n
;STRUCTURE
\ free: the slot holds no mark. listed: in the standard's list. loose: out of it,
\ its element open. dead: a loose one's element ended, its slot still in the heap.
ENUM mark-state DERIVE eq free listed loose dead ;ENUM
STRUCTURE mark-link DERIVE addr
   FIELD older n
   FIELD newer n
;STRUCTURE
\ THE MACHINE. A mark is an open formatting element, and a post a block begun while
\ one was open. `ring` links them round ROOT: the standard's stack, oldest first,
\ then from `dormant` on the marks whose blocks have ended; `place` numbers them so, and
\ their serials rise along it. A mark stands in the block whose post is the nearest
\ before it. A move costs the marks it ends and a few steps more, at most the logarithm
\ of their number.
\ A start: the dormant marks stand, then the new one, last (M-START).
\ A block's start: its post goes before the dormant marks (R-POST); a cell's goes
\   after them, which shuts them out until the cell ends.
\ A block's end: its loose marks end and the listed are dormant (R-CLEAR); a cell's
\   all end (M-END-PAST), as all do when the page ends.
\ Reconstructing: only `dormant` moves (R-REBUILD).
\ An end tag (M-ADOPT): the agency's rounds pass the blocks over the mark, end all but
\   three of what stands between two and take an ordinary block there `out`: no tag
\   finds it, and it ends with the block in it. Then the mark ends and those over it
\   are dormant. After eight rounds it goes behind the eighth block's post, and where
\   that takes it past marks, at most three a round, they all are told again (M-SETTLE).
\ A second `a`: the first is `left`, out of the standard's stack and not of its
\   tree; it goes with what stands straight over it, a mark or a block (M-LEAVE).
\ The rule of three: the oldest of three alike becomes loose (M-NOAH).
\ `under` and `block` are the state's post and block before a post, `dormant` a cell's
\ shut-out marks.
\ The listed marks are linked by tag (`same`) and by the hash of tag and attributes
\ (`alike`, whose heads are the slots' alike-chain fields); the loose ones are a
\ pairing heap on the same links, the last in place on top; all but the left ones are
\ linked by tag (`named`). Marks with one tag and the same attributes have one
\ likeness, and brief is the shortest of those attributes as written that one of
\ them was compared by.
STRUCTURE stream-mark DERIVE addr
   FIELD ident n
   FIELD begun n
   FIELD ring mark-link
   FIELD state mark-state
   FIELD place n
   FIELD left bool
   FIELD attrs str
   FIELD brief str
   FIELD key n
   FIELD likeness n
   FIELD same mark-link
   FIELD named mark-link
   FIELD alike mark-link
   FIELD alike-chain n
   FIELD under n
   FIELD block n
   FIELD dormant n
   FIELD out bool
;STRUCTURE
\ Sixteen slots. place is the block's number and one, 0 where there is none.
STRUCTURE mark-block DERIVE addr
   FIELD place n
   FIELD held ^VEC:vector<stream-mark>
;STRUCTURE
\ phase is how far the page has come: 0 nothing, 1 a head, 2 a frameset and no
\ body, 3 a body. ending counts the open blocks that an end tag, or the source's
\ end, ends and whose ends are still to be told: one at a time, so a cursor copied
\ between two of them reads only those it asks for. closing: no event follows
\ html's end. outs counts the blocks taken out.
\ marks holds the slots' blocks, which blocks counts, and is null until the first
\ mark; a mark is named by its slot from 1, and 0 is none. A copy's marks is a hash
\ table of the blocks it has read a mark in, `taken` many, each a copy of its
\ original's. buckets is the number of the heads of the table of marks alike, and full
\ the slots that double them. standing has by tag the newest `named` mark and known,
\ for a formatting tag, the newest listed one. alive counts the marks, and
\ loose is the heap's top. post is the innermost block's post, or the nearest under
\ it, and block that of the innermost that is not ordinary, ROOT for none. cell is
\ the innermost cell's begun. changed is the least begun of a mark that changed in
\ the innermost block. waiting counts the tags that wait for the body,
\ waits-at is the first's byte and waits-after what events was there, -1 once a root
\ tag that means nothing came after it. events counts the events told. event-tag,
\ serial, marker and noted are of the event being told; marker is 0 where it is the
\ serial.
STRUCTURE stream-state DERIVE addr
   FIELD allocator ^ALLOC:allocator
   FIELD source str
   FIELD frames ^VEC:vector<stream-frame>
   FIELD parent ^stream-state
   FIELD prefix n
   FIELD names ^n
   FIELD borrowed-names ^n
   FIELD known ^VEC:vector<n>
   FIELD ranks ^VEC:vector<n>
   FIELD phase n
   FIELD discarded n
   FIELD ending n
   FIELD closing bool
   FIELD outs n
   FIELD retired ^VEC:vector<str>
   FIELD owned n
   FIELD marks ^VEC:vector<mark-block>
   FIELD blocks n
   FIELD taken n
   FIELD standing ^VEC:vector<n>
   FIELD mine ^VEC:vector<n>
   FIELD theirs ^VEC:vector<n>
   FIELD secret0 n
   FIELD secret1 n
   FIELD sip SIPHASH:state
   FIELD buckets n
   FIELD full n
   FIELD spare n
   FIELD alive n
   FIELD loose n
   FIELD dormant n
   FIELD post n
   FIELD block n
   FIELD cell n
   FIELD changed n
   FIELD events n
   FIELD waiting n
   FIELD waits-at n
   FIELD waits-after n
   FIELD event-tag n
   FIELD serial n
   FIELD marker n
   FIELD noted n
;STRUCTURE
\ What noted says at an element's end: that SEEK must read the element through. At
\ a start it is 0 where the page writes the start.
4 constant READ-THROUGH
$7FFFFFFFFFFFFFFF constant UNCHANGED
\ The slot `ring` begins and ends at.
1 constant ROOT
\ How far apart marks are placed: as many that stand at once fit as memory holds.
1 32 lshift constant STEP
: R-LOCAL ( ^stream-state -- n ) STREAM-STATE-FRAMES @ VEC:COUNT ;
: R-DEPTH ( ^stream-state -- n ) dup STREAM-STATE-PREFIX @ swap R-LOCAL + ;
: R-FRAME ( ^stream-state n -- ^stream-frame ) {: state:^ i:n :}
   state begin {: at:^ :}
      i at STREAM-STATE-PREFIX @ >= if at STREAM-STATE-FRAMES @ i at STREAM-STATE-PREFIX @ - VEC:AT exit then
      at STREAM-STATE-PARENT @
   again ;
: R-TOP ( ^stream-state -- ^stream-frame ) dup R-DEPTH 1- R-FRAME ;
: R-KNOWN ( ^stream-state n -- ^n ) {: state:^ id:n :} state STREAM-STATE-KNOWN @ id VEC:AT ;
: R-FIND-MAP ( ^n str -- option<n> ) {: map:^ name:str :}
   map NULL-PTR = if OPTION:NONE exit then map name MAP:GET ;
: R-OWNED-NAME ( ^stream-state str -- option<n> ) {: state:^ name:str :}
   state STREAM-STATE-NAMES @ name R-FIND-MAP MATCH option
      some OF OPTION:SOME exit ENDOF none OF ENDOF ;MATCH
   state STREAM-STATE-BORROWED-NAMES @ name R-FIND-MAP ;
\ A fork notes each inherited unknown name it closes, so the nearest state that
\ knows the name answers its newest open element.
: R-FIND-UNKNOWN ( ^stream-state str -- n ) {: state:^ name:str :}
   state begin {: at:^ :}
      at name R-OWNED-NAME MATCH option some OF exit ENDOF none OF ENDOF ;MATCH
      at STREAM-STATE-PARENT @ dup NULL-PTR = if drop 0 exit then
   again ;
: R-RANK-AT ( ^stream-state n -- ^n ) {: state:^ rank:n :} state STREAM-STATE-RANKS @ rank VEC:AT ;
: R-GIVE ( ^stream-state str -- ) {: state:^ name:str :}
   -1 state STREAM-STATE-OWNED +!
   state STREAM-STATE-RETIRED @ dup NULL-PTR = if drop state STREAM-STATE-ALLOCATOR @ name STR:DATA ALLOC:FREE else name swap VEC:PUSH ! then ;
: R-RETIRE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-RETIRED @ dup NULL-PTR = if drop exit then {: retired:^ :}
   retired VEC:COUNT 0 ?do state STREAM-STATE-ALLOCATOR @ retired i VEC:AT @ STR:DATA ALLOC:FREE loop
   retired 0 VEC:RESIZE ;
\ A mark that began at the order number differs now from what it was.
: R-TOUCH ( ^stream-state n -- ) swap STREAM-STATE-CHANGED {: order:n least:^ :} least @ order min least ! ;
: R-MARKED? ( ^stream-state -- bool ) STREAM-STATE-ALIVE @ 0<> ;
\ The serial of a start or a text told next.
: R-NEXT ( ^stream-state -- n ) STREAM-STATE-EVENTS @ 1+ ;
\ The event told next has the serial, an end that of its start.
: R-COUNT-IN ( ^stream-state n -- ) {: state:^ serial:n :}
   serial state STREAM-STATE-SERIAL ! 1 state STREAM-STATE-EVENTS +! ;
: R-SAY-TEXT ( ^stream-state str bool [ &stream-event -- ] -- ) {: state:^ text:str raw:bool emit :}
   state state R-NEXT R-COUNT-IN text raw construct stream-event text emit execute ;

\ ---- a mark's links ------------------------------------------------------

4 constant BLOCK-SHIFT
1 BLOCK-SHIFT lshift constant BLOCK
: M-NEW-BLOCK ( ^stream-state -- ^VEC:vector<stream-mark> )
   STREAM-STATE-ALLOCATOR @ BLOCK [type] stream-mark VEC:NEW-N ;
\ Where the state has the block with the number, or a copy would.
: M-HOME ( ^stream-state n -- ^mark-block ) {: state:^ at:n :}
   state STREAM-STATE-MARKS @ {: marks:^ :}
   state STREAM-STATE-PARENT @ NULL-PTR = if marks at VEC:AT exit then
   marks VEC:COUNT 1- {: mask:n :} state STREAM-STATE-SECRET1 @ 1 or at 1+ * 32 rshift begin
      mask and marks over VEC:AT {: home:^ :}
      home MARK-BLOCK-PLACE @ dup 0= swap at 1+ = or if drop home exit then 1+
   again ;
\ Makes room for one block more.
: M-WIDEN ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-MARKS @ {: marks:^ :}
   state STREAM-STATE-PARENT @ NULL-PTR = if marks VEC:PUSH drop exit then
   state STREAM-STATE-TAKEN {: taken:^ :} 1 taken +! taken @ 2 * marks VEC:COUNT <= if exit then
   state STREAM-STATE-ALLOCATOR @ marks VEC:COUNT 2 * [type] mark-block VEC:NEW-N state STREAM-STATE-MARKS !
   marks VEC:COUNT 0 ?do marks i VEC:AT {: from:^ :}
      from MARK-BLOCK-PLACE @ dup 0<> if 1- state swap M-HOME from @ swap ! else drop then
   loop marks VEC:DELETE ;
: M-OWN ( ^stream-state n -- ^VEC:vector<stream-mark> ) {: state:^ at:n :}
   state M-WIDEN state M-NEW-BLOCK {: own:^ :} at 1+ own MARK-BLOCK-MAKE state at M-HOME ! own ;
\ A copy takes the block of the nearest state that has it.
: M-TAKE ( ^stream-state n -- ^VEC:vector<stream-mark> ) {: state:^ at:n :}
   state at M-OWN {: own:^ :}
   state STREAM-STATE-PARENT @ begin dup at M-HOME MARK-BLOCK-HELD @ NULL-PTR = while STREAM-STATE-PARENT @ repeat
   at M-HOME MARK-BLOCK-HELD @ {: from:^ :}
   BLOCK 0 do from i VEC:AT @ own i VEC:AT ! loop own ;
\ A mark's address stays as it is.
: M-AT ( ^stream-state n -- ^stream-mark ) 1- {: state:^ slot:n :}
   slot BLOCK-SHIFT rshift {: at:n :}
   state STREAM-STATE-PARENT @ NULL-PTR = if state STREAM-STATE-MARKS @ at VEC:AT MARK-BLOCK-HELD @ else
      state at M-HOME MARK-BLOCK-HELD @ dup NULL-PTR = if drop state at M-TAKE then
   then slot BLOCK 1- and VEC:AT ;
: M-IS? ( ^stream-mark mark-state -- bool ) swap STREAM-MARK-STATE @ MARK-STATE-EQ ;
: M-LISTED? ( ^stream-mark -- bool ) construct mark-state listed M-IS? ;
: M-OLDER ( ^stream-state n -- n ) M-AT STREAM-MARK-RING MARK-LINK-OLDER @ ;
: M-NEWER ( ^stream-state n -- n ) M-AT STREAM-MARK-RING MARK-LINK-NEWER @ ;
\ Where the slot is, ROOT as the end.
: M-FAR ( ^stream-state n -- n ) {: state:^ m:n :}
   m ROOT = if state state ROOT M-OLDER M-AT STREAM-MARK-PLACE @ STEP 2 * + else state m M-AT STREAM-MARK-PLACE @ then ;
\ Makes room after the slot: spreads those after it over the first stretch wide
\ enough for its slots, the square of their number (Dietz and Sleator).
: M-SPREAD ( ^stream-state n -- ) {: state:^ low:n :}
   state low M-AT STREAM-MARK-PLACE @ {: base:n :}
   1 state low M-NEWER begin over dup * {: room:n :} state over M-FAR base - room <= while
      state swap M-NEWER swap 1+ swap
   repeat state swap M-FAR base - over / {: gap:n :} {: count:n :}
   state low M-NEWER count 1 ?do
      {: at:n :} base gap i * + state at M-AT STREAM-MARK-PLACE ! state at M-NEWER
   loop drop ;
\ Puts slot m in order straight before another.
: M-PUT ( ^stream-state n n -- ) {: state:^ next:n m:n :}
   state next M-AT {: high:^ :} high STREAM-MARK-RING MARK-LINK-OLDER @ {: older:n :}
   state older M-AT {: low:^ :} low STREAM-MARK-PLACE @ {: base:n :}
   next ROOT = if STEP 2 * else high STREAM-MARK-PLACE @ base - then {: gap:n :}
   gap 1 <= if state older M-SPREAD state next m RECURSE exit then
   state m M-AT {: mark:^ :} base gap 2 / + mark STREAM-MARK-PLACE !
   older mark STREAM-MARK-RING MARK-LINK-OLDER ! next mark STREAM-MARK-RING MARK-LINK-NEWER !
   m low STREAM-MARK-RING MARK-LINK-NEWER ! m high STREAM-MARK-RING MARK-LINK-OLDER ! ;
: M-PULL ( ^stream-state n -- ) {: state:^ m:n :}
   state m M-AT STREAM-MARK-RING {: at:^ :} at MARK-LINK-OLDER @ at MARK-LINK-NEWER @ {: older:n newer:n :}
   newer state older M-AT STREAM-MARK-RING MARK-LINK-NEWER !
   older state newer M-AT STREAM-MARK-RING MARK-LINK-OLDER !
   state STREAM-STATE-DORMANT {: dormant:^ :} dormant @ m = if newer dormant ! then ;
\ Links mark m in a chain as its newest, which tail holds.
: M-PUSH ( ^stream-state ^n n ^mark-link [ ^stream-mark -- ^mark-link ] -- )
   {: state:^ tail:^ m:n at:^ link :} tail @ {: older:n :}
   older at MARK-LINK-OLDER ! 0 at MARK-LINK-NEWER !
   older 0<> if m state older M-AT link execute MARK-LINK-NEWER ! then m tail ! ;
: M-BEFORE? ( ^stream-state n n -- bool ) {: state:^ a:n b:n :}
   state a M-AT STREAM-MARK-PLACE @ state b M-AT STREAM-MARK-PLACE @ < ;
: M-CUT ( ^stream-state ^n ^mark-link [ ^stream-mark -- ^mark-link ] -- )
   {: state:^ tail:^ at:^ link :} at MARK-LINK-OLDER @ at MARK-LINK-NEWER @ {: older:n newer:n :}
   older 0<> if newer state older M-AT link execute MARK-LINK-NEWER ! then
   newer 0<> if older state newer M-AT link execute MARK-LINK-OLDER ! else older tail ! then ;
\ A page cannot aim at a bucket: the state's secret is in the key of a tag with
\ attributes, and the tags without are few.
: M-ALIKE-TAIL ( ^stream-state ^stream-mark -- ^n ) {: state:^ mark:^ :}
   state mark STREAM-MARK-KEY @ state STREAM-STATE-BUCKETS @ 1- and 1+ M-AT STREAM-MARK-ALIKE-CHAIN ;
: M-GROUP ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state state mark M-ALIKE-TAIL m mark STREAM-MARK-ALIKE [: STREAM-MARK-ALIKE ;] M-PUSH ;
: M-NAME-TAIL ( ^stream-state ^stream-mark -- ^n ) STREAM-MARK-IDENT @ swap STREAM-STATE-STANDING @ swap VEC:AT ;
: M-UNFILE ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state state mark M-NAME-TAIL mark STREAM-MARK-NAMED [: STREAM-MARK-NAMED ;] M-CUT ;

\ ---- a mark's room --------------------------------------------------------

: M-SLOTS ( ^stream-state -- n ) STREAM-STATE-BLOCKS @ BLOCK * ;
\ A spare slot's next one is its newer.
: M-SPARE ( ^stream-state n -- ) {: state:^ m:n :}
   construct mark-state free state m M-AT STREAM-MARK-STATE !
   state STREAM-STATE-SPARE @ state m M-AT STREAM-MARK-RING MARK-LINK-NEWER ! m state STREAM-STATE-SPARE ! ;
: M-SLOT ( ^stream-state -- n ) {: state:^ :}
   state STREAM-STATE-SPARE @ {: m:n :} state m M-NEWER state STREAM-STATE-SPARE ! m ;
: M-EXTEND ( ^stream-state -- ) {: state:^ :}
   state M-SLOTS {: first:n :}
   state state STREAM-STATE-BLOCKS @ M-OWN drop 1 state STREAM-STATE-BLOCKS +!
   0 BLOCK 1- ?do state first i + 1+ M-SPARE -1 +loop ;
\ Empties a bucket and puts its marks, the oldest first, where the doubled
\ table has them.
: M-REFILE ( ^stream-state n -- ) {: state:^ slot:n :}
   state slot M-AT STREAM-MARK-ALIKE-CHAIN {: tail:^ :} tail @ 0 tail !
   0 swap begin dup 0<> while nip state over M-AT STREAM-MARK-ALIKE MARK-LINK-OLDER @ repeat drop
   begin dup 0<> while
      {: m:n :} state m M-AT {: mark:^ :} mark STREAM-MARK-ALIKE MARK-LINK-NEWER @ state m mark M-GROUP
   repeat drop ;
: M-DOUBLE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-BUCKETS {: buckets:^ :} buckets @ {: count:n :}
   count 2 * buckets ! count 4 * state STREAM-STATE-FULL !
   count 1+ 1 do state i M-REFILE loop ;
: M-VECTORS ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-ALLOCATOR @ {: al:^ :}
   al 0 [type] n VEC:NEW state STREAM-STATE-MINE !
   al 0 [type] n VEC:NEW state STREAM-STATE-THEIRS !
   al R-COUNT >U32 [type] n VEC:NEW state STREAM-STATE-STANDING !
   al state STREAM-STATE-PARENT @ NULL-PTR = if 0 else 4 then [type] mark-block VEC:NEW-N state STREAM-STATE-MARKS ! ;
: M-BEGIN ( ^stream-state -- ) {: state:^ :}
   state M-VECTORS BLOCK state STREAM-STATE-BUCKETS ! BLOCK 2 * state STREAM-STATE-FULL !
   MAP:HASH-KEY state STREAM-STATE-SECRET1 ! state STREAM-STATE-SECRET0 !
   state M-EXTEND state state M-SLOT M-AT {: root:^ :}
   ROOT root STREAM-MARK-RING MARK-LINK-OLDER ! ROOT root STREAM-MARK-RING MARK-LINK-NEWER ! ;
\ Makes sure of a spare slot.
: M-ROOM ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-MARKS @ NULL-PTR = if state M-BEGIN then
   state STREAM-STATE-SPARE @ 0<> if exit then
   state M-EXTEND state M-SLOTS state STREAM-STATE-FULL @ >= if state M-DOUBLE then ;
\ Before a body the page has no place for a formatting element but where the
\ body will be.
: M-EARLY? ( ^stream-state -- bool ) {: state:^ :}
   state R-DEPTH 0= if true exit then
   state STREAM-STATE-PHASE @ 3 >= if false exit then
   state R-TOP STREAM-FRAME-IDENT @ dup HTML-ID = swap HEAD-ID = or ;

\ ---- marks alike: one name and the same attributes --------------------------

: A-VALUE ( str n -- str ) S-ATTRIBUTE 2drop nip ;
\ The name's byte at an index in lower case, or -1 past its end.
: A-BYTE ( str n n -- n ) {: s:str a:n i:n :}
   s a i + S-BYTE {: b:n :}
   i 0<> if b S-ATTR-STOP? if -1 exit then then b >U8 STR:ASCII-LOWER ;
\ The order of two names, their case aside, read no further than the shorter one.
: A-ORDER ( str n str n -- n ) {: s:str a:n t:str b:n :}
   0 begin {: i:n :}
      s a i A-BYTE t b i A-BYTE {: x:n y:n :}
      x y - dup 0<> x 0< or if exit then drop i 1+
   again ;
: A-BEFORE? ( n n str -- bool ) {: a:n b:n attrs:str :}
   attrs a attrs b A-ORDER dup 0= if drop a b < else 0< then ;
\ Where the names of a start tag's attributes begin.
: A-FIND ( str ^VEC:vector<n> -- ) {: attrs:str v:^ :}
   v 0 VEC:RESIZE 0 begin attrs over S-ATTRIBUTE {: name:str value:str next:n more:bool :} more while
      name STR:LEN 0<> if attrs swap S-SPACES v VEC:PUSH ! else drop then next
   repeat drop ;
\ Of the attributes with one name the first stays.
: A-DISTINCT ( str ^VEC:vector<n> -- ) {: attrs:str v:^ :}
   1 v VEC:COUNT 1 ?do
      {: kept:n :} v i VEC:AT @ {: at:n :}
      attrs v kept 1- VEC:AT @ attrs at A-ORDER 0= if kept else at v kept VEC:AT ! kept 1+ then
   loop v swap VEC:RESIZE-N ;
\ The places of the start tag's attributes in A-ORDER, for the standard gives
\ their order no meaning.
: A-SORTED ( str ^VEC:vector<n> -- ) {: attrs:str v:^ :}
   attrs v A-FIND v VEC:COUNT 2 < if exit then
   v 0 VEC:AT v VEC:COUNT [: attrs A-BEFORE? ;] SORT:SORT!
   attrs v A-DISTINCT ;
\ Ends a name or a value in a key, so that none can seem a part of another: the
\ text OPEN takes can hold a 0 byte, but UTF-8 has no $FF.
$FF constant PART-END
: M-MIX-NAME ( ^SIPHASH:state str n -- ) {: hash:^ attrs:str at:n :}
   0 begin {: i:n :} attrs at i A-BYTE dup 0< 0= while >U8 hash swap SIPHASH:ABSORB-BYTE i 1+ repeat drop
   hash PART-END SIPHASH:ABSORB-BYTE ;
: A-PLAIN? ( str -- bool ) {: value:str :} value 0 s" &" S-FIND value STR:LEN = ;
: M-MIX-VALUE ( ^SIPHASH:state str -- ) {: hash:^ value:str :}
   value A-PLAIN? if hash value SIPHASH:ABSORB$ else value true [: hash swap SIPHASH:ABSORB$ ;] TEXT then
   hash PART-END SIPHASH:ABSORB-BYTE ;
\ A formatting mark's key.
: M-KEY ( ^stream-state n str -- n ) {: state:^ id:n attrs:str :}
   attrs STR:LEN 1 <= if id exit then
   state STREAM-STATE-MINE @ {: mine:^ :} state STREAM-STATE-SIP {: hash:^ :}
   hash state STREAM-STATE-SECRET0 @ state STREAM-STATE-SECRET1 @ SIPHASH:INIT hash id SIPHASH:ABSORB-WORD
   attrs mine A-SORTED mine VEC:COUNT 0= if id exit then
   mine VEC:COUNT 0 ?do
      mine i VEC:AT @ {: at:n :} hash attrs at M-MIX-NAME hash attrs at A-VALUE M-MIX-VALUE
   loop hash SIPHASH:FINISH ;
: A-READ ( str ^VEC:vector<u8> -- ) {: value:str v:^ :} value true [: v VEC:APPEND ;] TEXT ;
: A-BOTH? ( str str ^VEC:vector<u8> -- bool ) {: a:str b:str v:^ :}
   a v A-READ v VEC:COUNT {: k:n :} b v A-READ v VEC:BYTES {: both:str :}
   both 0 k S-SLICE both k both STR:LEN S-SLICE STR:= ;
: A-SAME-TEXT? ( ^ALLOC:allocator str str -- bool ) {: al:^ a:str b:str :}
   al VEC:NEW-BYTES {: v:^ :} [: a b v A-BOTH? ;] [: v VEC:DELETE ;] finally ;
: A-SAME-VALUE? ( ^ALLOC:allocator str str -- bool ) {: al:^ a:str b:str :}
   a b STR:= if true else al a b A-SAME-TEXT? then ;
: A-ALIKE? ( ^ALLOC:allocator str n str n -- bool ) {: al:^ a:str i:n b:str j:n :}
   a i b j A-ORDER 0= if al a i A-VALUE b j A-VALUE A-SAME-VALUE? else false then ;
: A-SAME-ALL? ( ^ALLOC:allocator str ^VEC:vector<n> str ^VEC:vector<n> -- bool ) {: al:^ a:str x:^ b:str y:^ :}
   x VEC:COUNT y VEC:COUNT <> if false exit then
   x VEC:COUNT 0 ?do al a x i VEC:AT @ b y i VEC:AT @ A-ALIKE? 0= if false unloop exit then loop true ;
: M-SAME-ATTRS? ( ^stream-state str str -- bool ) {: state:^ a:str b:str :}
   a b STR:= if true exit then
   state STREAM-STATE-MINE @ {: mine:^ :} state STREAM-STATE-THEIRS @ {: theirs:^ :}
   a mine A-SORTED b theirs A-SORTED state STREAM-STATE-ALLOCATOR @ a mine b theirs A-SAME-ALL? ;
\ Gives a new mark the likeness of a listed one with its tag and attributes, or its
\ own. The shorter attributes stand for both from then on, so long ones are
\ compared once, not with every mark after them.
: M-LIKEN ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   mark STREAM-MARK-ATTRS @ {: attrs:str :}
   attrs mark STREAM-MARK-BRIEF !
   state mark M-ALIKE-TAIL @ begin dup 0<> while
      state swap M-AT {: old:^ :} old STREAM-MARK-BRIEF @ {: brief:str :}
      old STREAM-MARK-KEY @ mark STREAM-MARK-KEY @ = old STREAM-MARK-IDENT @ mark STREAM-MARK-IDENT @ = and
      if state brief attrs M-SAME-ATTRS? else false then if
         old STREAM-MARK-LIKENESS @ mark STREAM-MARK-LIKENESS !
         brief STR:LEN attrs STR:LEN > if attrs old else brief mark then STREAM-MARK-BRIEF ! exit
      then old STREAM-MARK-ALIKE MARK-LINK-OLDER @
   repeat drop mark STREAM-MARK-BEGUN @ mark STREAM-MARK-LIKENESS ! ;
\ The third newest listed mark alike to a new one, or 0.
: M-THIRD ( ^stream-state ^stream-mark -- n ) {: state:^ new:^ :}
   new STREAM-MARK-LIKENESS @ {: like:n :}
   0 state new M-ALIKE-TAIL @ begin dup 0<> while
      {: seen:n at:n :} state at M-AT {: mark:^ :}
      mark STREAM-MARK-LIKENESS @ like = if seen 1+ else seen then
      dup 3 = if drop at exit then
      mark STREAM-MARK-ALIKE MARK-LINK-OLDER @
   repeat nip ;

\ ---- the loose marks --------------------------------------------------------

: M-CHILD ( ^stream-mark -- ^n ) STREAM-MARK-ALIKE MARK-LINK-OLDER ;
: M-SIBLING ( ^stream-mark -- ^n ) STREAM-MARK-ALIKE MARK-LINK-NEWER ;
: M-MELD ( ^stream-state n n -- n ) {: state:^ a:n b:n :}
   a 0= if b exit then b 0= if a exit then
   state a b M-BEFORE? if b a else a b then {: top:n low:n :}
   state top M-AT M-CHILD {: child:^ :} child @ state low M-AT M-SIBLING ! low child ! top ;
: M-HEAP-IN ( ^stream-state n -- ) {: state:^ m:n :}
   state m M-AT {: mark:^ :} 0 mark M-CHILD ! 0 mark M-SIBLING !
   state STREAM-STATE-LOOSE {: loose:^ :} state loose @ m M-MELD loose ! ;
\ Takes the first of a row of siblings off it.
: M-SPLIT ( ^stream-state n -- n n ) {: state:^ m:n :}
   m 0= if 0 0 exit then state m M-AT M-SIBLING {: next:^ :} m next @ 0 next ! ;
\ Siblings melded two by two, in a row.
: M-PAIRS ( ^stream-state n -- n ) {: state:^ row:n :}
   0 row begin dup 0<> while
      {: pairs:n at:n :} state at M-SPLIT {: a:n more:n :} state more M-SPLIT {: b:n rest:n :}
      state a b M-MELD {: top:n :} pairs state top M-AT M-SIBLING ! top rest
   repeat drop ;
: M-HEAP-OUT ( ^stream-state -- n ) {: state:^ :}
   state STREAM-STATE-LOOSE {: loose:^ :} loose @ {: top:n :}
   0 state state top M-AT M-CHILD @ M-PAIRS begin dup 0<> while
      {: whole:n row:n :} state row M-SPLIT {: a:n rest:n :} state whole a M-MELD rest
   repeat drop loose ! top ;

\ ---- a mark's start and end -------------------------------------------------

\ Out of the list.
: M-UNLIST ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state mark STREAM-MARK-BEGUN @ R-TOUCH construct mark-state loose mark STREAM-MARK-STATE !
   state state mark STREAM-MARK-IDENT @ R-KNOWN mark STREAM-MARK-SAME [: STREAM-MARK-SAME ;] M-CUT
   state state mark M-ALIKE-TAIL mark STREAM-MARK-ALIKE [: STREAM-MARK-ALIKE ;] M-CUT ;
: M-SAY-END ( ^stream-state ^stream-mark [ &stream-event -- ] -- ) {: state:^ mark:^ emit :}
   mark STREAM-MARK-IDENT @ {: id:n :} id state STREAM-STATE-EVENT-TAG ! READ-THROUGH state STREAM-STATE-NOTED !
   state mark STREAM-MARK-BEGUN @ R-COUNT-IN id R-NAME construct stream-event end emit execute ;
\ noted says whether the page writes the mark's tag here.
: M-SAY-START ( ^stream-state ^stream-mark n [ &stream-event -- ] -- ) {: state:^ mark:^ noted:n emit :}
   mark STREAM-MARK-IDENT @ {: id:n :} id state STREAM-STATE-EVENT-TAG ! noted state STREAM-STATE-NOTED !
   0 state STREAM-STATE-MARKER ! state mark STREAM-MARK-BEGUN @ R-COUNT-IN
   id R-NAME mark STREAM-MARK-ATTRS @ false construct stream-event start emit execute ;
\ One mark's element ends; those left under it stay.
: M-END-ONE ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   state m M-AT {: mark:^ :} state mark emit M-SAY-END
   state mark STREAM-MARK-BEGUN @ R-TOUCH state m M-PULL -1 state STREAM-STATE-ALIVE +!
   mark STREAM-MARK-LEFT @ 0= if state mark M-UNFILE then
   mark M-LISTED? if state mark M-UNLIST state m M-SPARE else construct mark-state dead mark STREAM-MARK-STATE ! then ;
\ A mark's element ends, and those left straight under it.
: M-END ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   m begin {: at:n :} state at M-OLDER {: under:n :} state at emit M-END-ONE
      under state under M-AT STREAM-MARK-LEFT @ 0= until drop ;
\ Ends the loose marks after the slot, the last first.
: M-END-LOOSE ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ low:n emit :}
   begin state STREAM-STATE-LOOSE @ dup 0<> if state low rot M-BEFORE? else drop false then while
      state STREAM-STATE-LOOSE @ {: m:n :}
      state m M-AT construct mark-state dead M-IS? 0= if state m emit M-END then
      state state M-HEAP-OUT M-SPARE
   repeat ;
\ Ends every mark after the post, the newest first.
: M-END-PAST ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ post:n emit :}
   begin state ROOT M-OLDER dup post <> while {: m:n :} state m emit M-END repeat drop
   state post emit M-END-LOOSE ;
\ The marks after the slot are dormant from now on.
: M-SLEEP ( ^stream-state n -- ) {: state:^ low:n :} state low M-NEWER state STREAM-STATE-DORMANT ! ;
\ The marks of the innermost block leave the standard's stack.
: R-CLEAR ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state R-MARKED? 0= if exit then
   state STREAM-STATE-POST @ {: post:n :} state post emit M-END-LOOSE state post M-SLEEP ;
\ The standard's "reconstruct the active formatting elements".
: R-REBUILD ( ^stream-state -- ) ROOT swap STREAM-STATE-DORMANT ! ;
: M-DORMANT? ( ^stream-state n -- bool ) {: state:^ m:n :}
   state STREAM-STATE-DORMANT @ {: first:n :} first ROOT = if false else state m first M-BEFORE? 0= then ;
\ The standard's current node, a mark or the innermost block's post.
: M-CURRENT ( ^stream-state -- n ) dup STREAM-STATE-DORMANT @ M-OLDER ;
\ The newest mark with the tag in the list after the last marker, or 0.
: M-LISTED ( ^stream-state n -- n ) {: state:^ id:n :}
   state id R-KNOWN @ dup 0<> if
      state over M-AT STREAM-MARK-BEGUN @ state STREAM-STATE-CELL @ <= if drop 0 then
   then ;
: M-NOAH ( ^stream-state ^stream-mark -- ) {: state:^ new:^ :}
   state new M-THIRD {: m:n :} m 0= if exit then state m M-AT {: mark:^ :}
   mark STREAM-MARK-BEGUN @ state STREAM-STATE-CELL @ <= if exit then
   state mark M-UNLIST state m M-HEAP-IN ;
: M-START ( ^stream-state n str n [ &stream-event -- ] -- ) {: state:^ id:n attrs:str noted:n emit :}
   state M-ROOM state id attrs M-KEY {: key:n :} state M-SLOT {: m:n :} state m M-AT {: mark:^ :}
   id mark STREAM-MARK-IDENT ! attrs mark STREAM-MARK-ATTRS ! key mark STREAM-MARK-KEY !
   state R-NEXT mark STREAM-MARK-BEGUN ! false mark STREAM-MARK-LEFT !
   state mark M-LIKEN state mark M-NOAH
   construct mark-state listed mark STREAM-MARK-STATE ! 1 state STREAM-STATE-ALIVE +!
   state state id R-KNOWN m mark STREAM-MARK-SAME [: STREAM-MARK-SAME ;] M-PUSH
   state state mark M-NAME-TAIL m mark STREAM-MARK-NAMED [: STREAM-MARK-NAMED ;] M-PUSH
   state m mark M-GROUP state ROOT m M-PUT state mark noted emit M-SAY-START ;

\ ---- frames ------------------------------------------------------------------

\ The newest open element with the name is the one at the place, 0 for none.
: R-FILE ( ^stream-state n str n -- ) {: state:^ place:n name:str id:n :}
   id 0<> if place state id R-KNOWN ! exit then
   state STREAM-STATE-NAMES @ {: names:^ :}
   place state STREAM-STATE-PREFIX @ > if place names name MAP:SET exit then
   names NULL-PTR <> if names name MAP:REMOVE drop then
   state STREAM-STATE-BORROWED-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM
   place state STREAM-STATE-BORROWED-NAMES @ name MAP:SET ;
: R-OUT? ( ^stream-state n -- bool ) {: state:^ place:n :}
   state place 1- R-FRAME STREAM-FRAME-POST @ dup 0<> if state swap M-AT STREAM-MARK-OUT @ else drop false then ;
\ The newest open element with the name that is not out, or 0. Those passed are
\ passed once.
: R-FOUND ( ^stream-state str n -- n ) {: state:^ name:str id:n :}
   id 0<> if state id R-KNOWN @ else state name R-FIND-UNKNOWN then
   state STREAM-STATE-OUTS @ 0= if exit then
   {: first:n :}
   first begin dup 0<> if state over R-OUT? else false then while 1- state swap R-FRAME STREAM-FRAME-PREVIOUS @ repeat
   dup first <> if state over name id R-FILE then ;
: R-ROOM ( ^stream-state n -- ) {: state:^ id:n :}
   state R-MARKED? if state M-ROOM then
   id 0= if state STREAM-STATE-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM then
   state STREAM-STATE-FRAMES @ state R-LOCAL 1+ VEC:RESERVE-N
   state STREAM-STATE-RETIRED @ dup NULL-PTR <> if
      dup VEC:COUNT state STREAM-STATE-OWNED @ + 1+ VEC:RESERVE-N else drop then ;
\ The post of a frame that begins.
: R-POST ( ^stream-state n -- n ) {: state:^ id:n :}
   state M-SLOT {: m:n :} state m M-AT {: at:^ :}
   id at STREAM-MARK-IDENT ! false at STREAM-MARK-LEFT ! false at STREAM-MARK-OUT !
   state STREAM-STATE-POST @ at STREAM-MARK-UNDER ! state STREAM-STATE-BLOCK @ at STREAM-MARK-BLOCK !
   state STREAM-STATE-DORMANT {: dormant:^ :}
   id R-KIND CELL-KIND = if
      dormant @ {: first:n :} first at STREAM-MARK-DORMANT !
      first ROOT <> if state first M-AT STREAM-MARK-BEGUN @ state STREAM-STATE-MARKER ! then ROOT dormant !
   then state dormant @ m M-PUT
   m state STREAM-STATE-POST ! id R-KIND ORDINARY <> if m state STREAM-STATE-BLOCK ! then m ;
: R-PUSH ( ^stream-state str bool n -- ) {: state:^ name:str owned:bool id:n :}
   state name id R-FOUND {: prev:n :}
   state id R-RANK R-RANK-AT @ {: prior:n :}
   state R-NEXT {: order:n :}
   name owned id prev prior order state STREAM-STATE-CHANGED @ state STREAM-STATE-CELL @
   state R-MARKED? if state id R-POST else 0 then
   STREAM-FRAME-MAKE state STREAM-STATE-FRAMES @ VEC:PUSH !
   UNCHANGED state STREAM-STATE-CHANGED !
   id R-KIND CELL-KIND = if order state STREAM-STATE-CELL ! then
   id 0<> if state R-DEPTH state id R-KNOWN ! else state R-DEPTH state STREAM-STATE-NAMES @ name MAP:SET then
   state R-DEPTH state id R-RANK R-RANK-AT ! ;
\ Ends the marks that go with the innermost frame, and html's when the page ends.
\ One taken out has none: those in it stand in the frame under it.
: R-EMPTY ( ^stream-state n n [ &stream-event -- ] -- ) {: state:^ id:n post:n emit :}
   post 0<> if state post M-AT STREAM-MARK-OUT @ if exit then then
   id R-KIND CELL-KIND = state STREAM-STATE-CLOSING @ id HTML-ID = and or if
      state state STREAM-STATE-POST @ emit M-END-PAST exit
   then
   state emit R-CLEAR post 0= if exit then
   state post M-OLDER {: under:n :} state under M-AT STREAM-MARK-LEFT @ if state under emit M-END then ;
: M-FORMAT? ( ^stream-state n -- bool ) M-AT STREAM-MARK-IDENT @ R-KIND FORMATTING = ;
\ Whether SEEK must read the frame that began at the order number through: it
\ changed a mark begun before it, or one begun in it goes on. None does where a post
\ stands last: the frame's own, or that of one round it.
: R-EFFECT ( ^stream-state n -- n ) {: state:^ order:n :}
   state STREAM-STATE-CHANGED @ order < if READ-THROUGH exit then
   state R-MARKED? 0= if 0 exit then
   state ROOT M-OLDER {: last:n :} state last M-FORMAT? 0= if 0 exit then
   state last M-AT STREAM-MARK-BEGUN @ order > if READ-THROUGH else 0 then ;
: R-LEAVE ( ^stream-state ^stream-frame [ &stream-event -- ] -- ) {: state:^ frame:^ emit :}
   frame STREAM-FRAME-IDENT @ frame STREAM-FRAME-POST @ {: id:n post:n :}
   state R-MARKED? if state id post emit R-EMPTY then
   frame STREAM-FRAME-PRIOR-CELL @ state STREAM-STATE-CELL !
   post 0<> if id R-KIND CELL-KIND = if state post M-AT STREAM-MARK-DORMANT @ state STREAM-STATE-DORMANT ! then then
   state frame STREAM-FRAME-BEGUN @ R-EFFECT state STREAM-STATE-NOTED ! ;
: R-UNPOST ( ^stream-state n -- ) {: state:^ m:n :}
   state m M-AT {: at:^ :} at STREAM-MARK-OUT @ if -1 state STREAM-STATE-OUTS +! else state m M-PULL then
   at STREAM-MARK-UNDER @ state STREAM-STATE-POST !
   state STREAM-STATE-BLOCK {: block:^ :} block @ m = if at STREAM-MARK-BLOCK @ block ! then
   state m M-SPARE ;
: R-POP ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state R-TOP {: frame:^ :} state frame emit R-LEAVE
   frame @ STREAM-FRAME-UNMAKE {: name:str owned:bool id:n prev:n prior:n order:n changed:n cell:n post:n :}
   id 0= state R-LOCAL 0= and if
      \ A borrowed name's remaining occurrence (including none) is remembered
      \ in the fork only. Repeated closes need not retraverse its parent.
      state STREAM-STATE-BORROWED-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM
   then
   id state STREAM-STATE-EVENT-TAG ! state order R-COUNT-IN name construct stream-event end emit execute
   state changed R-TOUCH
   id 0<> if prev state id R-KNOWN ! else
      state R-LOCAL 0<> if
         prev state STREAM-STATE-PREFIX @ > if prev state STREAM-STATE-NAMES @ name MAP:SET
         else state STREAM-STATE-NAMES @ name MAP:REMOVE drop then
      else prev state STREAM-STATE-BORROWED-NAMES @ name MAP:SET
      then
   then
   prior state id R-RANK R-RANK-AT !
   post 0<> if state post R-UNPOST then
   state R-LOCAL 0<> if
      state STREAM-STATE-FRAMES @ dup VEC:COUNT 1- VEC:RESIZE-N
      owned if state name R-GIVE then
   else -1 state STREAM-STATE-PREFIX +! then ;
: R-TOP-OUT? ( ^stream-state -- bool ) {: state:^ :}
   state STREAM-STATE-OUTS @ 0= if false else state state R-DEPTH R-OUT? then ;
\ Ends the innermost element, and those taken out under it.
: R-END-INNER ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   begin state emit R-POP state R-TOP-OUT? 0= until ;
: R-UNTIL ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ depth:n emit :}
   begin state R-DEPTH depth > while state emit R-POP repeat ;

\ ---- the adoption agency ----------------------------------------------------

\ The next post of a block that is not ordinary.
: M-BLOCK-OVER ( ^stream-state n -- n ) {: state:^ m:n :}
   m begin state swap M-NEWER state over M-AT STREAM-MARK-IDENT @ R-KIND dup ORDINARY <> swap FORMATTING <> and until ;
: M-PASS-OUT ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   true mark STREAM-MARK-OUT ! 1 state STREAM-STATE-OUTS +! state m M-PULL ;
\ Of what stands between two slots the nearest three under the upper one stay, if
\ they are listed marks.
: M-THIN ( ^stream-state n n [ &stream-event -- ] -- ) {: state:^ low:n high:n emit :}
   1 state high M-OLDER begin dup low <> while
      {: nth:n at:n :} state at M-AT {: mark:^ :} state at M-OLDER {: under:n :}
      mark STREAM-MARK-LEFT @ {: left:bool :}
      mark STREAM-MARK-IDENT @ R-KIND FORMATTING <> if state at mark M-PASS-OUT else
         mark M-LISTED? nth 3 <= and 0= if state at emit M-END-ONE then
      then nth left if else 1+ then under
   repeat 2drop ;
\ The rounds the agency makes over the mark, and the slot they bring it to.
: M-ROUNDS ( ^stream-state n [ &stream-event -- ] -- n n ) {: state:^ m:n emit :}
   state STREAM-STATE-BLOCK @ {: inner:n :}
   0 m begin {: count:n at:n :}
      at m = if state m inner M-BEFORE? else at inner <> then count 8 < and 0= if count at exit then
      state at M-BLOCK-OVER {: block:n :} state at block emit M-THIN count 1+ block
   again ;
\ Whether a mark is between the two slots, which the agency's rounds have thinned.
: M-BETWEEN? ( ^stream-state n n -- bool ) {: state:^ low:n high:n :}
   state high M-OLDER begin dup low <> while
      state over M-FORMAT? if drop true exit then state swap M-OLDER
   repeat drop false ;
\ Tells the mark and those between it and the post ended, the newest first.
: M-SAY-ENDS ( ^stream-state n n [ &stream-event -- ] -- ) {: state:^ m:n post:n emit :}
   post begin dup m <> while
      state swap M-OLDER {: at:n :} state at M-FORMAT? if state state at M-AT emit M-SAY-END then at
   repeat drop ;
\ Tells the marks from the slot on to m begun, the first with the serial m has and each
\ other with that of the one before it.
: M-SHARE ( ^stream-state n n [ &stream-event -- ] -- ) {: state:^ first:n m:n emit :}
   state m M-AT STREAM-MARK-BEGUN @ first begin
      {: serial:n at:n :} state at M-FORMAT? if
         state at M-AT {: mark:^ :} mark STREAM-MARK-BEGUN @ serial mark STREAM-MARK-BEGUN !
         state mark READ-THROUGH emit M-SAY-START
      else serial then
      at m <> while state at M-NEWER
   repeat drop ;
\ The mark stands first in the post's block from now on.
: M-SETTLE ( ^stream-state n n [ &stream-event -- ] -- ) {: state:^ m:n post:n emit :}
   state m M-OLDER state m M-NEWER state m post M-BETWEEN? {: under:n next:n passes:bool :}
   state state m M-AT STREAM-MARK-BEGUN @ R-TOUCH passes if state m post emit M-SAY-ENDS then
   state m M-PULL state state post M-NEWER m M-PUT passes if state next m emit M-SHARE then
   state under M-AT STREAM-MARK-LEFT @ if state under emit M-END then ;
\ The mark and all over it leave the standard's stack, none but ordinary blocks.
: M-DROP ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   begin state m state STREAM-STATE-POST @ M-BEFORE? while state emit R-POP repeat
   state m emit M-END-LOOSE state m M-SLEEP state m emit M-END ;
\ Whether a table or a select is open over the mark. A cell is not: a listed mark
\ comes after the last marker.
: M-BARRED-BY? ( ^stream-state n n -- bool ) {: state:^ m:n id:n :}
   state id R-KNOWN @ dup 0= if drop false exit then
   1- state swap R-FRAME STREAM-FRAME-POST @ dup 0= if drop false exit then
   state m rot M-BEFORE? ;
: M-ADOPT ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   state m M-DORMANT? if state m emit M-END exit then
   state m TABLE-ID M-BARRED-BY? state m SELECT-ID M-BARRED-BY? or if exit then
   state m emit M-ROUNDS {: count:n at:n :}
   count 8 = if state m at emit M-SETTLE exit then
   count 0= if state m emit M-DROP exit then
   begin state STREAM-STATE-POST @ at <> while state emit R-POP repeat
   state emit R-CLEAR state m emit M-END ;
\ A formatting element's end tag.
: R-UNFORMAT ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   state R-MARKED? 0= if exit then
   state M-CURRENT {: m:n :} state m M-AT {: mark:^ :}
   mark STREAM-MARK-IDENT @ id = if mark M-LISTED? 0= if state m emit M-DROP exit then then
   state id M-LISTED dup 0<> if {: e:n :} e m = if state e emit M-END else state e emit M-ADOPT then exit then drop
   state STREAM-STATE-STANDING @ id VEC:AT @ {: o:n :} o 0= if exit then
   state o state STREAM-STATE-BLOCK @ M-BEFORE? 0= if state o emit M-DROP then ;
\ The mark is out of the list and the standard's stack. What stands straight over
\ it is in its element still.
: M-LEAVE ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   state M-CURRENT m = if state m emit M-END exit then
   state m M-AT {: mark:^ :} state mark M-UNLIST state mark M-UNFILE
   true mark STREAM-MARK-LEFT ! state m M-HEAP-IN ;
\ An `a` ends the one the list has; one the eight rounds moved stays, as the
\ standard has it.
: R-SECOND-A ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state A-ID M-LISTED {: m:n :} m 0= if exit then
   state m M-OLDER {: under:n :} state A-ID emit R-UNFORMAT
   state m M-AT M-LISTED? state m M-OLDER under = and if state m emit M-LEAVE then ;
\ A formatting element's start tag. That it is written empty means nothing.
: R-FORMATTING ( ^stream-state n str n [ &stream-event -- ] -- ) {: state:^ id:n attrs:str noted:n emit :}
   id A-ID = if state emit R-SECOND-A then
   state R-REBUILD
   id NOBR-ID = if state id emit R-UNFORMAT state R-REBUILD then
   state id attrs noted emit M-START ;

\ ---- formatting tags before the body -------------------------------------------

\ The tag at the address waits: a formatting one, or `</br>` behind one. SEEK must read what is open through,
\ or the tag is lost.
: R-WAIT ( ^stream-state ^u8 -- ) {: state:^ tag:^ :}
   state STREAM-STATE-WAITING @ 0= if
      tag state STREAM-STATE-SOURCE @ STR:DATA - state STREAM-STATE-WAITS-AT !
      state STREAM-STATE-EVENTS @ state STREAM-STATE-WAITS-AFTER !
   then
   1 state STREAM-STATE-WAITING +! state 0 R-TOUCH ;
: R-REPLAY ( ^stream-state stream-event n [ &stream-event -- ] -- )
   {: state:^ event:stream-event noted:n emit :}
   event MATCH stream-event
      start OF {: name:str attrs:str slash:bool :} name R-ID {: id:n :}
         id R-KIND FORMATTING = if -1 state STREAM-STATE-WAITING +! state id attrs noted emit R-FORMATTING then ENDOF
      end OF R-ID {: id:n :}
         id R-KIND FORMATTING = if -1 state STREAM-STATE-WAITING +! state id emit R-UNFORMAT then
         id BR-ID = if -1 state STREAM-STATE-WAITING +! state R-REBUILD then ENDOF
      text OF 2drop ENDOF
   ;MATCH ;
\ Reads the tags that wait again, now that their elements have a place. What is
\ open then is read through by SEEK, for its own token may have begun them. One whose
\ tag waited past an event is not told where the page writes it.
: R-SETTLE ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-WAITING @ 0= if exit then
   state 0 R-TOUCH
   state STREAM-STATE-SOURCE @ {: source:str :}
   state STREAM-STATE-EVENTS @ state STREAM-STATE-WAITS-AFTER @ = if 0 else READ-THROUGH then {: noted:n :}
   state STREAM-STATE-WAITS-AT @ begin state STREAM-STATE-WAITING @ 0<> while
      source source rot s" <" S-FIND [: state swap noted emit R-REPLAY ;] S-MARKUP
   repeat drop ;

\ ---- end tags ------------------------------------------------------------------

\ Whether an element open over the place keeps an end tag from it.
: R-BARRED? ( ^stream-state n n -- bool ) {: state:^ place:n id:n :}
   8 id R-RANK 1+ ?do
      state i R-RANK-AT @ place > if true unloop exit then
   loop false ;
\ Whether nothing after the end tag with the name, as the page writes it, gives an
\ event.
: R-LAST? ( ^stream-state str -- bool ) {: state:^ spelling:str :}
   state STREAM-STATE-SOURCE @ {: source:str :}
   source spelling STR:DATA source STR:DATA - spelling STR:LEN + s" >" S-PASS
   begin source swap S-SPACES {: at:n :}
      at source STR:LEN >= if true exit then
      source at s" <!" S-PREFIX? source at s" <?" S-PREFIX? or while
      source at [: drop ;] S-MARKUP
   repeat false ;
: R-END ( ^stream-state str str n [ &stream-event -- ] -- ) {: state:^ spelling:str name:str id:n emit :}
   state name id R-FOUND {: count:n :}
   count 0= if exit then
   state count id R-BARRED? if exit then
   id HTML-ID = if state spelling R-LAST? state STREAM-STATE-CLOSING ! then
   state R-DEPTH count - 1+ state STREAM-STATE-ENDING ! ;
: R-ENDING? ( ^stream-state -- bool ) STREAM-STATE-ENDING @ 0<> ;
\ The innermost element's tag, 0 for none.
: R-INNER ( ^stream-state -- n ) {: state:^ :}
   state R-DEPTH 0= if 0 else state R-TOP STREAM-FRAME-IDENT @ then ;
: R-AUTO ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   begin state R-INNER id R-CLOSE? while state emit R-END-INNER repeat ;

\ ---- starts --------------------------------------------------------------------

\ What the start of an element with the tag does to the marks before it.
: R-MAKE-WAY ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   state R-MARKED? 0= if exit then
   id TABLE-PART R-TRAIT? if
      state R-INNER TABLE-CONTEXT R-TRAIT? if state emit R-CLEAR then
   then
   id RECONSTRUCTS R-TRAIT? id R-KIND ORDINARY = or if state R-REBUILD then ;
\ A body that begins behind an earlier one or a frameset takes in the marks that
\ stand straight in html: what is open round it is read through by SEEK.
: R-EMBODY ( ^stream-state str bool n -- ) {: state:^ name:str owned:bool id:n :}
   state R-MARKED? state R-DEPTH 1 = and {: takes:bool :}
   takes if state state STREAM-STATE-POST @ M-SLEEP then
   state name owned id R-PUSH
   takes if state 0 R-TOUCH state R-REBUILD then ;
: R-PHASE ( ^stream-state n -- ) {: state:^ phase:n :}
   state STREAM-STATE-PHASE @ phase max state STREAM-STATE-PHASE ! ;
: R-OPEN ( ^stream-state str n bool str bool [ &stream-event -- ] -- )
   {: state:^ name:str id:n owned:bool attrs:str empty:bool emit :}
   id HEAD-ID = if state 1 R-PHASE then
   id FRAMESET-ID = if state 2 R-PHASE then
   id BODY-ID = if state 3 R-PHASE then
   0 state STREAM-STATE-MARKER !
   empty 0= if state name owned id id BODY-ID = if R-EMBODY else R-PUSH then then
   id state STREAM-STATE-EVENT-TAG ! 0 state STREAM-STATE-NOTED ! state state R-NEXT R-COUNT-IN
   empty if
      [: name attrs true construct stream-event start emit execute ;]
      [: owned if state name R-GIVE then ;] finally exit
   then
   name attrs false construct stream-event start emit execute
   id BODY-ID = if state emit R-SETTLE then ;
: R-IMPLY ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   state id emit R-MAKE-WAY state id R-ROOM state id R-NAME id false s" " false emit R-OPEN ;
\ Begins a body at html's end for the tags that wait. What the page has after html
\ begins its own, as it does without such tags.
: R-SHELTER ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-PHASE @ {: phase:n :} 1 state STREAM-STATE-ENDING +!
   state BODY-ID emit R-IMPLY phase state STREAM-STATE-PHASE ! ;
\ Tells the next of the ends an end tag or the source's end brings. Tags that wait
\ when html ends get a body, but behind a frameset, which leaves a page none, they
\ are read straight in html.
: R-ENDS ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-WAITING @ 0<> if
      state R-TOP STREAM-FRAME-IDENT @ HTML-ID = if
         state STREAM-STATE-PHASE @ 2 <> if state emit R-SHELTER exit then
         state emit R-SETTLE
      then
   then
   -1 state STREAM-STATE-ENDING +! state emit R-POP
   state R-ENDING? 0= if state R-TOP-OUT? if 1 state STREAM-STATE-ENDING ! then then ;
\ The source's end. Tags that wait with no element open get html, where R-ENDS
\ finds them a place. Marks that html's own end tag left behind end with no block open.
: R-FINISH ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-WAITING @ 0<> state R-DEPTH 0= and if state HTML-ID emit R-IMPLY then
   state R-DEPTH 0= state R-MARKED? and if state ROOT emit M-END-PAST then
   true state STREAM-STATE-CLOSING ! state R-DEPTH state STREAM-STATE-ENDING ! ;
: R-HEAD? ( n -- bool ) {: id:n :}
   id SCRIPT-ID = id STYLE-ID = or id META-ID = or id LINK-ID = or id TITLE-ID = or id BASE-ID = or ;
: R-IMPLIED ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   id HTML-ID = if exit then
   state R-DEPTH 0= if state HTML-ID emit R-IMPLY then
   id HEAD-ID = id BODY-ID = or if exit then
   state R-DEPTH 1 <= if
      id R-HEAD? if state STREAM-STATE-PHASE @ 1 < if state HEAD-ID emit R-IMPLY then exit then
   then
   id FRAMESET-ID = if state emit R-SETTLE exit then
   id NOFRAMES-ID = id FRAME-ID = or if exit then
   state STREAM-STATE-PHASE @ 3 >= if true else state HEAD-ID R-KNOWN @ state BODY-ID R-KNOWN @ or 0<> then
   0= if state BODY-ID emit R-IMPLY exit then
   state STREAM-STATE-WAITING @ 0<> if id R-HEAD? 0= if state emit R-SETTLE then then ;
\ A root tag that means nothing. A reader that resumed at the tag of a mark that
\ waits would count it again.
: R-DISCARD ( ^stream-state n -- ) {: state:^ more:n :}
   more state STREAM-STATE-DISCARDED +! state STREAM-STATE-WAITING @ 0<> if -1 state STREAM-STATE-WAITS-AFTER ! then ;
 : R-START ( ^stream-state str str bool [ &stream-event -- ] -- ) {: state:^ spelling:str attrs:str slash:bool emit :}
   spelling R-ID {: id:n :}
   id R-KIND FORMATTING = if
      state M-EARLY? if state attrs STR:DATA id R-NAME STR:LEN 1+ - R-WAIT exit then
      state emit R-SETTLE state id attrs 0 emit R-FORMATTING exit
   then
   state id emit R-AUTO state id emit R-IMPLIED
   id HTML-ID = state R-DEPTH 0<> and
   id HEAD-ID = state R-DEPTH 1 <> and or
   id BODY-ID = state BODY-ID R-KNOWN @ 0<> and or if
      \ Misplaced html/head/body tags are discarded: one count pairs their
      \ later end tags, and a self-closing one still closes the current
      \ active element.
      state 1 R-DISCARD
      slash state R-DEPTH 0<> and if state emit R-END-INNER then exit
   then
   state id emit R-MAKE-WAY
   state id R-ROOM spelling id state STREAM-STATE-ALLOCATOR @ R-KEY {: name:str owned:bool :}
   owned if 1 state STREAM-STATE-OWNED +! then
   state name id owned attrs slash id R-VOID? or emit R-OPEN ;
\ Raw byte offset of the first character that is not decoded HTML whitespace.
: R-REF-WHITE ( str n -- n bool ) {: text:str at:n :}
   text at S-BYTE [char] # = if
      text at 1+ S-NUMBER {: cp:n next:n found:bool :}
      next found cp S-WHITE? and exit
   then
   text at false S-NAMED {: decoded:str next:n :}
   next decoded STR:LEN 0<> decoded 0 [: S-WHITE? 0= ;] S-TO decoded STR:LEN = and ;
: R-WHITE-END ( str -- n ) {: text:str :}
   0 begin
      text swap [: S-WHITE? 0= ;] S-TO {: at:n :}
      text at S-BYTE [char] & <> if at exit then
      text at 1+ R-REF-WHITE {: next:n white:bool :}
      white 0= if at exit then next
   again ;
\ Whether text is straight in a frameset, or after it before any body, where a
\ browser shows none. It drops the elements there too, with their text; that
\ text is kept here, as a person wrote it, and losing it is worse than showing
\ what a browser hides.
: R-FRAMED? ( ^stream-state -- bool ) {: state:^ :}
   state STREAM-STATE-PHASE @ 2 <> if false exit then
   state R-DEPTH 0= if true exit then
   state R-INNER dup FRAMESET-ID = swap HTML-ID = or ;
\ Blanks straight in a table or a part of it start no formatting element.
: R-BARE? ( ^stream-state str -- bool ) {: state:^ text:str :}
   state M-CURRENT state STREAM-STATE-POST @ <> if false exit then
   state R-INNER TABLE-CONTEXT R-TRAIT? 0= if false exit then
   text R-WHITE-END text STR:LEN = ;
: R-FORMAT-TEXT ( ^stream-state str [ &stream-event -- ] -- ) {: state:^ text:str emit :}
   state emit R-SETTLE
   state STREAM-STATE-DORMANT @ ROOT = if exit then
   state text R-BARE? 0= if state R-REBUILD then ;
: R-TEXT ( ^stream-state str bool [ &stream-event -- ] -- ) {: state:^ text:str raw:bool emit :}
   \ Raw and RCDATA parsing emits character data directly. In particular
   \ a script following an explicit head must never imply a body inside it.
   state R-DEPTH 0<> if state R-TOP STREAM-FRAME-IDENT @ R-KIND RAW = else false then if
      state text raw emit R-SAY-TEXT exit
   then
   raw if state R-REBUILD state text true emit R-SAY-TEXT exit then
   \ Once a body has been entered, ordinary character data cannot insert
   \ another body. Avoid decoding merely to classify such content.
   state STREAM-STATE-PHASE @ 3 >= state R-DEPTH 0<> and if
      \ A malformed second head may still be accepted after the first body;
      \ ordinary character data closes that head before being visible.
      state R-INNER HEAD-ID <> if
         state text emit R-FORMAT-TEXT
         state text false emit R-SAY-TEXT exit
      then
   then
   text R-WHITE-END {: first:n :}
   first text STR:LEN = if
      state R-DEPTH 0<> if state text false emit R-SAY-TEXT then exit
   then
   state R-DEPTH 0<> first 0<> and if
      state text 0 first STR:SLICE false emit R-SAY-TEXT
   then
   state R-FRAMED? if exit then
   state R-INNER HEAD-ID = if state P-ID emit R-AUTO then
   state P-ID emit R-IMPLIED
   state R-REBUILD
   state text first text STR:LEN S-SLICE false emit R-SAY-TEXT ;
: R-EVENT ( ^stream-state stream-event [ &stream-event -- ] -- ) {: state:^ event:stream-event emit :}
   event MATCH stream-event
      start OF {: name:str attrs:str slash:bool :} state name attrs slash emit R-START ENDOF
      end OF {: spelling:str :}
         state STREAM-STATE-DISCARDED @ 0<> if
            spelling s" html" STR:=CI spelling s" head" STR:=CI or spelling s" body" STR:=CI or if
               state -1 R-DISCARD exit
            then
         then
         spelling R-ID {: id:n :}
         id R-KIND FORMATTING = if
            state M-EARLY? if state spelling STR:DATA 2 - R-WAIT exit then
            state emit R-SETTLE state id emit R-UNFORMAT exit
         then
         \ The standard reads `</br>` as `<br>`; the br itself is not told.
         id BR-ID = if
            state STREAM-STATE-WAITING @ 0<> if state spelling STR:DATA 2 - R-WAIT exit then
            state BODY-ID R-KNOWN @ 0<> if state R-REBUILD then exit
         then
         spelling id state STREAM-STATE-ALLOCATOR @ R-KEY {: name:str owned:bool :}
         [: state spelling name id emit R-END ;] [: owned if state STREAM-STATE-ALLOCATOR @ name STR:DATA ALLOC:FREE then ;] finally
      ENDOF
      text OF {: value:str raw:bool :} state value raw emit R-TEXT ENDOF
   ;MATCH ;

: R-RELEASE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-NAMES @ dup NULL-PTR <> if BYTE-VIEW state STREAM-STATE-ALLOCATOR @ swap ALLOC:FREE else drop then
   state STREAM-STATE-BORROWED-NAMES @ dup NULL-PTR <> if BYTE-VIEW state STREAM-STATE-ALLOCATOR @ swap ALLOC:FREE else drop then
   state STREAM-STATE-FRAMES @ dup NULL-PTR <> if {: frames:^ :}
      frames VEC:COUNT 0 ?do frames i VEC:AT {: f:^ :}
         f STREAM-FRAME-OWNED @ if state STREAM-STATE-ALLOCATOR @ f STREAM-FRAME-NAME @ STR:DATA ALLOC:FREE then
      loop frames VEC:DELETE
   else drop then
   state STREAM-STATE-MARKS @ dup NULL-PTR <> if {: marks:^ :}
      marks VEC:COUNT 0 ?do marks i VEC:AT MARK-BLOCK-HELD @ VEC:DELETE loop marks VEC:DELETE
   else drop then
   state STREAM-STATE-MINE @ VEC:DELETE state STREAM-STATE-THEIRS @ VEC:DELETE state STREAM-STATE-STANDING @ VEC:DELETE
   state STREAM-STATE-KNOWN @ VEC:DELETE state STREAM-STATE-RANKS @ VEC:DELETE
   state R-RETIRE state STREAM-STATE-RETIRED @ VEC:DELETE ;
: R-ENDS-ALL ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   begin state R-ENDING? while state emit R-ENDS repeat ;
: R-NEW ( str ^stream-state -- ) {: source:str state:^ :}
   source state STREAM-STATE-SOURCE ! UNCHANGED state STREAM-STATE-CHANGED !
   ROOT state STREAM-STATE-DORMANT ! ROOT state STREAM-STATE-POST ! ROOT state STREAM-STATE-BLOCK ! ;
: R-READ ( str [ &stream-event -- ] ^ARENA:arena -- ) {: source:str emit arena:^ :}
   arena ARENA:ALLOCATOR [type] stream-state ALLOC:NEW {: state:^ :}
   HEAP:ALLOCATOR state STREAM-STATE-ALLOCATOR ! source state R-NEW
   [: HEAP:ALLOCATOR 0 [type] stream-frame VEC:NEW state STREAM-STATE-FRAMES !
      HEAP:ALLOCATOR R-COUNT >U32 [type] n VEC:NEW state STREAM-STATE-KNOWN !
   HEAP:ALLOCATOR 8 [type] n VEC:NEW state STREAM-STATE-RANKS !
      source [: state swap emit R-EVENT state emit R-ENDS-ALL ;] SCAN
      state emit R-FINISH state emit R-ENDS-ALL ;]
   [: state R-RELEASE ;] finally ;
public
\ Repaired HTML events. Names are canonical lower case for the lifetime of
\ each open element. Implied html/head/body, void tags and the closes of
\ html/recovery.bin are applied. The blocks nest and the formatting elements
\ overlap them; a cursor's SERIAL tells which one ends. Empty tags emit only a
\ start event.
: READ ( str [ &stream-event -- ] -- ) ['] R-READ ARENA:WITH ;

private
\ before counts the events before it.
STRUCTURE stream-queued DERIVE addr
   FIELD event stream-event
   FIELD depth n
   FIELD tag-id n
   FIELD noted n
   FIELD serial n
   FIELD marker n
   FIELD before n
;STRUCTURE
public
\ queue holds the events of the token at hand: own, or in a copy, until its
\ first fill or SEEK, the queue its original reads. kept is where SEEK gathers what
\ it read through, null until then.
STRUCTURE reader OPAQUE DERIVE addr
   FIELD allocator ^ALLOC:allocator
   FIELD source str
   FIELD position n
   FIELD token n
   FIELD token-phase n
   FIELD token-discarded n
   FIELD state ^stream-state
   FIELD queue ^VEC:vector<stream-queued>
   FIELD own ^VEC:vector<stream-queued>
   FIELD kept ^VEC:vector<stream-queued>
   FIELD offset n
   FIELD ended bool
;STRUCTURE
private
\ The byte a start tag begins at, of its name and what it holds after it.
: Q-TAG-AT ( ^reader str str -- n ) {: c:^ name:str attrs:str :}
   attrs STR:DATA PTR>N c READER-SOURCE @ STR:DATA PTR>N - name STR:LEN - 1- ;
\ A block's start and end are as deep as the block is, all else as deep as a child of
\ the innermost block.
: Q-EVENT ( ^reader stream-event -- ) {: c:^ event:stream-event :}
   c READER-STATE @ {: state:^ :} state R-DEPTH {: depth:n :}
   state STREAM-STATE-EVENT-TAG @ {: id:n :}
   event event MATCH stream-event
      start OF nip nip if depth else id R-KIND FORMATTING = if depth else depth 1- then then id ENDOF
      end OF drop id R-KIND FORMATTING = if depth else depth 1- then id ENDOF
      text OF 2drop depth 0 ENDOF
   ;MATCH state STREAM-STATE-NOTED @ state STREAM-STATE-SERIAL @ state STREAM-STATE-MARKER @
   state STREAM-STATE-EVENTS @ 1- STREAM-QUEUED-MAKE c READER-QUEUE @ VEC:PUSH ! ;
: Q-RAW ( ^reader stream-event -- ) {: c:^ event:stream-event :}
   c READER-STATE @ event [: c swap Q-EVENT ;] R-EVENT ;
\ The next token starts at byte i, or the source ends there: what SITE answers
\ at an end the token brings.
: Q-TOKEN ( ^reader n -- ) {: c:^ i:n :}
   c READER-STATE @ {: state:^ :} i c READER-TOKEN !
   state STREAM-STATE-PHASE @ c READER-TOKEN-PHASE ! state STREAM-STATE-DISCARDED @ c READER-TOKEN-DISCARDED ! ;
\ Where the text token from i ends, a tag or the source's end at p. The blanks
\ that head keeps of a text that ends it are a token before it.
: Q-TEXT-END ( ^reader n n -- n ) {: c:^ i:n p:n :}
   c READER-STATE @ {: state:^ :}
   state R-DEPTH 0= if p exit then
   state R-INNER HEAD-ID <> if p exit then
   c READER-SOURCE @ i p S-SLICE R-WHITE-END {: blanks:n :} blanks 0= if p else i blanks + then ;
\ No event is queued, and the next go into the reader's own queue.
: Q-EMPTY ( ^reader -- ) {: c:^ :}
   c READER-OWN @ dup 0 VEC:RESIZE c READER-QUEUE ! 0 c READER-OFFSET ! ;
\ Queues the next token's events, passing the tokens that bring none.
: Q-FILL ( ^reader -- ) {: c:^ :}
   c READER-STATE @ {: state:^ :} state R-RETIRE c Q-EMPTY
   begin state R-ENDING? if state [: c swap Q-EVENT ;] R-ENDS exit then
      c READER-ENDED @ if exit then
      c READER-SOURCE @ {: s:str :} c READER-POSITION @ {: i:n :} c i Q-TOKEN
      i s STR:LEN >= if
         state [: c swap Q-EVENT ;] R-FINISH
         true c READER-ENDED !
      else
         s i s" <" S-FIND {: p:n :}
         p i > if c i p Q-TEXT-END {: e:n :} s i e false [: c swap Q-RAW ;] S-TEXT e else s i [: c swap Q-RAW ;] S-MARKUP then c READER-POSITION !
      then
   c READER-QUEUE @ VEC:COUNT 0<> until ;
public
: ALLOCATOR ( ^reader -- ^ALLOC:allocator ) READER-ALLOCATOR @ ;
\ Ends the cursor; of its events' texts those in the page and a known tag's
\ name stay valid.
: CLOSE ( ^reader -- ) {: c:^ :}
   c READER-STATE @ dup NULL-PTR <> if {: state:^ :}
      state R-RELEASE c ALLOCATOR state ALLOC:DELETE
   else drop then
   c READER-OWN @ VEC:DELETE c READER-KEPT @ VEC:DELETE
   c ALLOCATOR c ALLOC:DELETE ;
private
: Q-INIT ( ^reader -- ^reader ) {: c:^ :}
   c ALLOCATOR {: al:^ :}
   al [type] stream-state ALLOC:NEW {: state:^ :}
   state c READER-STATE ! al state STREAM-STATE-ALLOCATOR ! c READER-SOURCE @ state R-NEW
   al 0 [type] stream-frame VEC:NEW state STREAM-STATE-FRAMES !
   al R-COUNT >U32 [type] n VEC:NEW state STREAM-STATE-KNOWN !
   al 8 [type] n VEC:NEW state STREAM-STATE-RANKS !
   al 0 [type] str VEC:NEW state STREAM-STATE-RETIRED !
   al 0 [type] stream-queued VEC:NEW dup c READER-OWN ! c READER-QUEUE !
   c ;
public
\ A cursor over borrowed UTF-8 bytes. At most the events of one start tag or
\ text, or one end, are queued.
: OPEN-WITH ( str ^ALLOC:allocator -- ^reader ) {: source:str al:^ :}
   al [type] reader ALLOC:NEW {: c:^ :}
   al c READER-ALLOCATOR ! source c READER-SOURCE !
   c [: Q-INIT ;] catch {: fault:n :}
   fault 0<> if drop c CLOSE fault throw then ;
: OPEN ( str -- ^reader ) HEAP:ALLOCATOR OPEN-WITH ;
: NEXT ( ^reader -- bool ) {: c:^ :}
   c READER-OFFSET @ c READER-QUEUE @ VEC:COUNT >= if
      c Q-FILL c READER-QUEUE @ VEC:COUNT 0= if false exit then
   then
   1 c READER-OFFSET +! true ;
private
: Q-CURRENT ( ^reader -- ^stream-queued ) {: c:^ :}
   c READER-QUEUE @ c READER-OFFSET @ 1- VEC:AT ;
public
\ The current event. Valid from a NEXT that answered true until the next NEXT or
\ SEEK.
: EVENT ( ^reader -- stream-event ) Q-CURRENT STREAM-QUEUED-EVENT @ ;
\ The blocks open round the event: round a block, for its start and end, and round
\ a child of the innermost one for a formatting element's and for a text.
: DEPTH ( ^reader -- n ) Q-CURRENT STREAM-QUEUED-DEPTH @ ;
: EVENT-TAG-ID ( ^reader -- n ) Q-CURRENT STREAM-QUEUED-TAG-ID @ ;
\ The event's ordinal among this source's, from 1. At an end that of its element's
\ start, 0 for one open where RESUME-WITH began; at the start of a formatting element
\ told again one that an end before it had.
: SERIAL ( ^reader -- n ) Q-CURRENT STREAM-QUEUED-SERIAL @ ;
\ At a start: the formatting elements with a SERIAL from this one up to the
\ element's own do not hold in the element. It is the element's own where all hold.
: MARKER ( ^reader -- n ) Q-CURRENT {: at:^ :} at STREAM-QUEUED-MARKER @ dup 0= if drop at STREAM-QUEUED-SERIAL @ then ;
\ A start's byte offset, repair phase, discarded root tags and the events before
\ it, in the order RESUME-WITH takes them. At an element's end, the place SEEK
\ passes the element to: the token that ends it, an end tag, a start tag that
\ implies the end, or the source's end. The phase is then 4 more where SEEK must
\ read the element through: a formatting element begun before it ended or changed
\ in it, or one begun in it goes on behind it. A text, and a start the page does
\ not write there, is E-STR-BOUNDS.
: SITE ( ^reader -- n n n n ) {: c:^ :}
   c Q-CURRENT {: at:^ :} at STREAM-QUEUED-BEFORE @ {: before:n :}
   c EVENT MATCH stream-event
      start OF {: name:str attrs:str empty:bool :}
         \ What a written start holds after its name ends in `>`.
         attrs STR:LEN 0= at STREAM-QUEUED-NOTED @ 0<> or if E-STR-BOUNDS throw then
         c name attrs Q-TAG-AT
         c READER-STATE @ STREAM-STATE-PHASE @ c READER-STATE @ STREAM-STATE-DISCARDED @ before ENDOF
      end OF drop c READER-TOKEN @
         c READER-TOKEN-PHASE @ at STREAM-QUEUED-NOTED @ +
         c READER-TOKEN-DISCARDED @ before ENDOF
      text OF 2drop E-STR-BOUNDS throw ENDOF
   ;MATCH ;
private
\ The reader goes on at a place SITE answered, with the elements open now.
: Q-PLACE ( ^reader n n n n -- ) {: c:^ pos:n phase:n discarded:n before:n :}
   c Q-EMPTY pos c READER-POSITION !
   c READER-STATE @ {: state:^ :} before state STREAM-STATE-EVENTS !
   phase state STREAM-STATE-PHASE ! discarded state STREAM-STATE-DISCARDED ! ;
: Q-END? ( ^stream-queued -- bool )
   STREAM-QUEUED-EVENT @ MATCH stream-event
      start OF 2drop drop false ENDOF end OF drop true ENDOF text OF 2drop false ENDOF
   ;MATCH ;
\ Keeps a formatting element's event, but an end straight behind its start takes it out.
: Q-KEEP ( ^reader -- ) {: c:^ :}
   c Q-CURRENT {: at:^ :} at STREAM-QUEUED-TAG-ID @ R-KIND FORMATTING <> if exit then
   c READER-KEPT @ {: kept:^ :} kept VEC:COUNT {: count:n :}
   count 0<> if kept count 1- VEC:AT STREAM-QUEUED-SERIAL @ at STREAM-QUEUED-SERIAL @ = else false then
   if at Q-END? else false then if kept count 1- VEC:RESIZE-N else at @ kept VEC:PUSH ! then ;
\ The depth of a kept event that is not told.
-1 constant UNTOLD
\ The serial of the kept event that is nth in order, -1 for none.
: Q-NTH ( ^VEC:vector<stream-queued> ^VEC:vector<n> n -- n ) {: kept:^ order:^ nth:n :}
   nth 0< nth order VEC:COUNT >= or if -1 else kept order nth VEC:AT @ VEC:AT STREAM-QUEUED-SERIAL @ then ;
: Q-BEFORE? ( n n ^VEC:vector<stream-queued> -- bool ) {: a:n b:n kept:^ :}
   kept a VEC:AT STREAM-QUEUED-SERIAL @ kept b VEC:AT STREAM-QUEUED-SERIAL @ - dup 0= if drop a b - then 0< ;
\ The kept events with one serial are ends and starts by turns: of them the first is told
\ if it is an end, and the last if it is a start.
: Q-SIFT ( ^VEC:vector<stream-queued> ^VEC:vector<n> -- ) {: kept:^ order:^ :}
   kept VEC:COUNT {: count:n :} count 0= if exit then
   order 0 VEC:RESIZE count 0 ?do i order VEC:PUSH ! loop
   order 0 VEC:AT count [: kept Q-BEFORE? ;] SORT:SORT!
   count 0 ?do
      kept order i VEC:AT @ VEC:AT {: at:^ :}
      kept order i at Q-END? if 1- else 1+ then Q-NTH at STREAM-QUEUED-SERIAL @ = if UNTOLD at STREAM-QUEUED-DEPTH ! then
   loop ;
\ The kept events are told next, at the depth, and then the rest of the queue.
: Q-SPLICE ( ^reader n -- ) {: c:^ depth:n :}
   c READER-KEPT @ {: kept:^ :} c READER-QUEUE @ {: queue:^ :}
   0 kept VEC:COUNT 0 ?do
      {: count:n :} kept i VEC:AT {: at:^ :}
      at STREAM-QUEUED-DEPTH @ UNTOLD = if count else
         depth at STREAM-QUEUED-DEPTH ! at @ kept count VEC:AT ! count 1+ then
   loop kept swap VEC:RESIZE-N
   queue VEC:COUNT c READER-OFFSET @ ?do queue i VEC:AT @ kept VEC:PUSH ! loop
   c READER-OWN @ c READER-KEPT ! kept c READER-OWN ! kept c READER-QUEUE ! 0 c READER-OFFSET ! ;
: Q-PASS ( ^reader n -- ) {: c:^ before:n :}
   c READER-KEPT @ NULL-PTR = if c ALLOCATOR 0 [type] stream-queued VEC:NEW c READER-KEPT ! then
   c READER-KEPT @ 0 VEC:RESIZE c DEPTH 1+ {: depth:n :}
   begin c Q-CURRENT STREAM-QUEUED-BEFORE @ 1+ before < if c NEXT else false then while c Q-KEEP repeat
   c READER-KEPT @ c READER-STATE @ STREAM-STATE-MINE @ Q-SIFT c depth Q-SPLICE ;
public
\ The reader, at a block's start, passes what the block holds: the next event is its
\ end, whose SITE a reader of the same source has answered. What the block's own
\ token opened in it, as a tag that implies it does, is closed untold. Where SITE has
\ it read through, the ends in it of the formatting elements begun before it and the
\ starts of those that go on behind it are told first, each with the SERIAL that
\ reading it all gives: one told again in it has both.
: SEEK ( ^reader n n n n -- ) {: c:^ pos:n phase:n discarded:n before:n :}
   phase READ-THROUGH and 0<> if c before Q-PASS exit then
   c READER-STATE @ c DEPTH 1+ [: drop ;] R-UNTIL
   c pos phase discarded before Q-PLACE ;
\ Known canonical names and source-backed bytes do not need retaining.
: STABLE-NAME? ( ^reader str -- bool ) {: c:^ name:str :}
   name R-ID 0<> if true exit then
   c READER-SOURCE @ {: source:str :}
   name STR:DATA PTR>N source STR:DATA PTR>N - {: offset:n :}
   offset 0< 0= offset name STR:LEN + source STR:LEN <= and ;
private
\ A block open where a reader resumes; its own attributes are not known, and its
\ serial is 0.
: Q-OPEN ( ^stream-state str n -- ) {: state:^ name:str id:n :}
   state id R-ROOM state name id false s" " false [: drop ;] R-OPEN
   0 state R-TOP STREAM-FRAME-BEGUN ! 0 state STREAM-STATE-CELL ! ;
: Q-RESUME ( ^reader n n n n n [ n -- str ] -- ^reader ) {: c:^ pos:n phase:n discarded:n before:n parents:n names :}
   c READER-STATE @ {: state:^ :}
   parents 0 ?do
      i names execute {: name:str :}
      state name name R-ID Q-OPEN
   loop c pos phase discarded before Q-PLACE c ;
public
\ Resume at an exact lexical start from SITE. `names` supplies its blocks, 0
\ through parents-1, the outermost first (borrowed until the cursor closes). The
\ formatting elements open there are the caller's: the cursor knows none of them, so
\ none of their ends is told, an end tag for one is passed by, and no MARKER shuts one
\ out. Where reading the page through ends one of them behind the start, this
\ cursor's SERIALs and SITEs run behind that reading's: neither goes to the other.
: RESUME-WITH ( str n n n n n [ n -- str ] ^ALLOC:allocator -- ^reader ) {: source:str pos:n phase:n discarded:n before:n parents:n names al:^ :}
   source al OPEN-WITH {: c:^ :}
   c [: pos phase discarded before parents names Q-RESUME ;] catch {: fault:n :}
   fault 0<> if drop c CLOSE fault throw then ;

: RESUME ( str n n n n n [ n -- str ] -- ^reader ) HEAP:ALLOCATOR RESUME-WITH ;

private
: Q-COPY-TAGS ( ^VEC:vector<n> ^VEC:vector<n> -- ) {: from:^ dest:^ :}
   R-COUNT 0 ?do from i VEC:AT @ dest i VEC:AT ! loop ;
: Q-COPY-COUNTS ( ^stream-state ^stream-state -- ) {: from:^ dest:^ :}
   from STREAM-STATE-PHASE @ dest STREAM-STATE-PHASE !
   from STREAM-STATE-DISCARDED @ dest STREAM-STATE-DISCARDED !
   from STREAM-STATE-ENDING @ dest STREAM-STATE-ENDING ! from STREAM-STATE-CLOSING @ dest STREAM-STATE-CLOSING !
   from STREAM-STATE-OUTS @ dest STREAM-STATE-OUTS ! from STREAM-STATE-CELL @ dest STREAM-STATE-CELL !
   from STREAM-STATE-CHANGED @ dest STREAM-STATE-CHANGED ! from STREAM-STATE-EVENTS @ dest STREAM-STATE-EVENTS !
   from STREAM-STATE-WAITING @ dest STREAM-STATE-WAITING !
   from STREAM-STATE-WAITS-AT @ dest STREAM-STATE-WAITS-AT !
   from STREAM-STATE-WAITS-AFTER @ dest STREAM-STATE-WAITS-AFTER ! ;
\ The copy's hash table is its original's, and doubles only once the copy's own
\ marks outnumber those.
: Q-COPY-MARKS ( ^stream-state ^stream-state -- ) {: from:^ dest:^ :}
   from STREAM-STATE-MARKS @ NULL-PTR = if exit then
   dest M-VECTORS from STREAM-STATE-BLOCKS @ dest STREAM-STATE-BLOCKS !
   from STREAM-STATE-SECRET0 @ dest STREAM-STATE-SECRET0 !
   from STREAM-STATE-SECRET1 @ dest STREAM-STATE-SECRET1 !
   from STREAM-STATE-BUCKETS @ dest STREAM-STATE-BUCKETS !
   from STREAM-STATE-FULL @ from M-SLOTS 2 * max dest STREAM-STATE-FULL !
   from STREAM-STATE-SPARE @ dest STREAM-STATE-SPARE ! from STREAM-STATE-ALIVE @ dest STREAM-STATE-ALIVE !
   from STREAM-STATE-LOOSE @ dest STREAM-STATE-LOOSE ! from STREAM-STATE-DORMANT @ dest STREAM-STATE-DORMANT !
   from STREAM-STATE-POST @ dest STREAM-STATE-POST ! from STREAM-STATE-BLOCK @ dest STREAM-STATE-BLOCK !
   from R-MARKED? if from STREAM-STATE-STANDING @ dest STREAM-STATE-STANDING @ Q-COPY-TAGS then ;
: Q-COPY ( ^reader ^reader -- ^reader ) {: old:^ new:^ :}
   old READER-POSITION @ new READER-POSITION ! old READER-ENDED @ new READER-ENDED !
   old READER-TOKEN @ new READER-TOKEN !
   old READER-TOKEN-PHASE @ new READER-TOKEN-PHASE ! old READER-TOKEN-DISCARDED @ new READER-TOKEN-DISCARDED !
   old READER-STATE @ {: from:^ :} new READER-STATE @ {: dest:^ :}
   from dest STREAM-STATE-PARENT ! from R-DEPTH dest STREAM-STATE-PREFIX !
   from dest Q-COPY-COUNTS from dest Q-COPY-MARKS
   from STREAM-STATE-KNOWN @ dest STREAM-STATE-KNOWN @ Q-COPY-TAGS
   8 0 ?do from i R-RANK-AT @ dest i R-RANK-AT ! loop
   old READER-QUEUE @ new READER-QUEUE ! old READER-OFFSET @ new READER-OFFSET !
   new ;

public
\ A look-ahead cursor, including the current event. The original must remain
\ untouched and open until this copy is closed: the copy reads its queued events
\ and its open elements. The copy may independently go forward and close.
: LOOK ( ^reader -- ^reader ) {: old:^ :}
   old READER-SOURCE @ old ALLOCATOR OPEN-WITH {: new:^ :}
   new [: old swap Q-COPY ;] catch {: fault:n :}
   fault 0<> if drop new CLOSE fault throw then ;

private
\ The encoding is settled by HTML:OPEN's rules. A UTF-8 page is not copied.
EXPORT HTML-SOURCE:CHOSEN
EXPORT HTML-SOURCE:DECODED
EXPORT HTML-SOURCE:BARRED-FROM
EXPORT HTML:UTF-16?
EXPORT HTML:PRAGMA
EXPORT HTML:META-READ
: D-UTF8 ( str -- str ) {: page:str :}
   page s\" \xEF\xBB\xBF" STR:STARTS-WITH? if page 3 page STR:LEN 3 - STR:SLICE else page then {: text:str :}
   text UTF8:VALID? 0= if HTML-SOURCE:E-BYTES throw then
   text 0 BARRED-FROM text STR:LEN <> if HTML-SOURCE:E-BYTES throw then text ;
: D-READ ( str ENCODING:encoding ^VEC:vector<u8> -- str ) {: page:str enc:ENCODING:encoding v:^ :}
   enc ENCODING-ENCODING:UTF-8 ENCODING-ENCODING:EQ if page D-UTF8 else page enc false v DECODED then
   {: text:str :}
   \ A second leading decoded BOM is consumed by the markup reader; further
   \ BOMs and embedded U+FEFF remain literal characters.
   text s\" \xEF\xBB\xBF" STR:STARTS-WITH? if text 3 text STR:LEN 3 - STR:SLICE else text then ;
\ The attribute's value, its character references read, appended.
: D-ATTR ( str str ^VEC:vector<u8> -- ) {: attrs:str name:str v:^ :}
   attrs name ATTR drop true [: v VEC:APPEND ;] TEXT ;
: D-META ( str ^VEC:vector<u8> -- option<ENCODING:encoding> ) {: attrs:str v:^ :}
   v 0 VEC:RESIZE attrs s" charset" v D-ATTR v VEC:BYTES ENCODING:LABEL MATCH option
      some OF OPTION:SOME exit ENDOF none OF ENDOF ;MATCH
   v 0 VEC:RESIZE attrs s" http-equiv" v D-ATTR v VEC:COUNT {: k:n :}
   attrs s" content" v D-ATTR v VEC:BYTES {: both:str :}
   both 0 k S-SLICE both k both STR:LEN S-SLICE PRAGMA ;
\ What the tag at a `<` declares, if it is a whole meta start tag.
: D-TAG ( str n ^VEC:vector<u8> -- option<ENCODING:encoding> ) {: text:str i:n v:^ :}
   text i 1+ s" meta" S-PREFIX-CI? 0= if OPTION:NONE exit then
   text i S-START {: name:str attrs:str next:n empty:bool complete:bool :}
   name s" meta" STR:=CI complete and if attrs v D-META else OPTION:NONE then ;
\ What the first meta element to declare an encoding names. Every meta start tag
\ S-MARKUP does not pass over is an element, so no repair is needed.
: D-METAS ( str ^VEC:vector<u8> -- option<ENCODING:encoding> ) {: text:str v:^ :}
   text 0 s" <" S-FIND begin dup text STR:LEN < while
      {: i:n :}
      text i v D-TAG MATCH option
         some OF META-READ OPTION:SOME exit ENDOF none OF ENDOF ;MATCH
      text text i [: drop ;] S-MARKUP s" <" S-FIND
   repeat drop OPTION:NONE ;
: D-DECLARED ( str ^ALLOC:allocator -- option<ENCODING:encoding> )
   VEC:NEW-BYTES {: text:str v:^ :}
   [: text v D-METAS ;] [: v VEC:DELETE ;] finally ;
public
\ Bytes and the served charset label (empty for none). UTF-8 may borrow the
\ original bytes; other encodings are transcoded into the caller's vector.
\ A tentative declaration is settled by the first real meta element, not
\ markup-looking text inside raw/RCDATA. No DOM is built in either pass.
: SOURCE ( str str ^VEC:vector<u8> -- str ) {: page:str label:str v:^ :}
   page label false CHOSEN {: enc:ENCODING:encoding certain:bool :}
   page enc v D-READ {: text:str :}
   certain enc UTF-16? or if text exit then
   text v VEC:ALLOCATOR D-DECLARED MATCH option
      none OF text ENDOF
      some OF {: declared:ENCODING:encoding :}
         enc declared ENCODING-ENCODING:EQ if text else page declared v D-READ then ENDOF
   ;MATCH ;
;package
