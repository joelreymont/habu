\ html-stream.f - an HTML page read as events, package HTML-STREAM, with no
\ tree and no libxml2. SOURCE settles a page's encoding and gives its text in
\ UTF-8; NEXT steps a cursor over that text to each element's start, each text
\ and each element's end, in document order: the elements HTML:OPEN's tree has
\ for the page without its formatting tags, those the page leaves out or
\ unclosed included, and the formatting elements the HTML standard's tree has.
\ SCAN gives the tags and texts as the page writes them.
\ EVENTS. A cursor's names are in lower case, SCAN's as written. A start's
\ attributes are raw: ATTR finds one and TEXT reads its character references.
\ An element whose start is marked empty has no end event. A text marked raw,
\ such as a script's or a style's, has no references to read.
\ FORMATTING ELEMENTS, such as b and a, overlap blocks: a text has over it those
\ the standard's tree has, told inside its innermost block, so an element is
\ told again, with its first start's attributes, in each block it goes on in:
\ `<b>x<p>y</b>z` is `<b>x</b><p><b>y</b>z</p>`. The open blocks are frames. A
\ mark is a formatting element, or an ordinary one begun in one. The marks are
\ the standard's stack between the frames, each placed by the count of frames
\ under it, and its list of active formatting elements (13.2.4.2, 13.2.4.3). A
\ block's start ends the marks' elements and its end takes its marks off the
\ stack; a text or an ordinary start puts the listed ones back on it
\ and tells those on it; an end tag runs the adoption agency (13.2.6.4.7),
\ which places a mark in the blocks over it one after the other. A mark with no
\ text is told where it leaves the stack, for it may be an anchor. A formatting
\ tag before the body waits for it, and is read where the body, or a frameset,
\ begins.
\ WHERE THEY DIFFER from the standard's. Blanks straight in a table start none.
\ Of more than three alike over a text three are told. All others over it are told
\ in each block, so a page's events, and the work where none is told, can number
\ its open formatting elements times its blocks. A text keeps what is over it when
\ it is read, where the agency later takes out the fourth and farther of those in a
\ mark it ends.
\ WHERE OPEN DIFFERS. CR and CR LF stay as written, a boolean attribute without
\ a value is empty, a frameset's own text and the text after it are dropped, a
\ tag the page ends in gives no event, and neither a name's length nor the open
\ elements are limited.
\ STORAGE CLASS. CALLER-OWNED: the caller keeps the text whole while a cursor
\ reads it and closes each cursor, which holds its open elements, the formatting
\ elements that go on, and the events of one tag or text at most. The tables are
\ only read after load.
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
\ order numbers frames and marks as they begin; the others hold what the state's
\ fields of those names held before the frame.
STRUCTURE stream-frame DERIVE addr
   FIELD name str
   FIELD owned bool
   FIELD ident n
   FIELD previous n
   FIELD prior-rank n
   FIELD begun n
   FIELD prior-changed n
   FIELD prior-showed n
   FIELD prior-cell n
;STRUCTURE
\ free: the slot holds no mark. idle: listed, and off the stack. held: on the
\ stack, its element not open. told: on the stack, its element open.
ENUM mark-state DERIVE eq free idle held told ;ENUM
STRUCTURE mark-link DERIVE addr
   FIELD older n
   FIELD newer n
;STRUCTURE
\ place counts the frames under it. events is how many were told before its tag,
\ cell the begun of the cell it began in, key the hash of an unknown name or, for
\ a formatting one, of its tag and attributes. The formatting marks with one tag
\ and the same attributes have one likeness, and brief is the shortest of those
\ attributes as written that one of them was compared by. Of more than three alike
\ on the stack all but three are hidden, which are not told. A left one is off the
\ standard's stack but not out of its tree: it goes with the frame or the mark
\ straight over it. A mark is linked on the stack, there among those not hidden,
\ in the list or, an ordinary one, among its like, by tag in the list, and by
\ name, if not left, on the stack. Three hash tables, whose heads are the slots'
\ chain fields, link those on the stack: by name the unknown ones, by key the
\ formatting ones, and by key again the `a`s not left, for only an `a` is left.
STRUCTURE stream-mark DERIVE addr
   FIELD name str
   FIELD owned bool
   FIELD ident n
   FIELD attrs str
   FIELD brief str
   FIELD key n
   FIELD likeness n
   FIELD begun n
   FIELD cell n
   FIELD place n
   FIELD events n
   FIELD state mark-state
   FIELD listed bool
   FIELD hidden bool
   FIELD left bool
   FIELD stack mark-link
   FIELD seen mark-link
   FIELD list mark-link
   FIELD same mark-link
   FIELD named mark-link
   FIELD alike mark-link
   FIELD twin mark-link
   FIELD name-chain n
   FIELD alike-chain n
   FIELD twin-chain n
;STRUCTURE
\ phase is how far the page has come: 0 nothing, 1 a head, 2 a frameset and no
\ body, 3 a body. ending counts the open elements that an end tag, or the
\ source's end, ends and whose ends are still to be told: one at a time, so a
\ cursor copied between two of them reads only those it asks for.
\ marks holds the slots in blocks and is null until the first mark; a mark is
\ named by its slot from 1, and 0 is none. A copy's block is null until it
\ reads a mark there, when it copies its original's. buckets is a hash table's
\ heads, and full the slots that double them. standing has by tag the newest on
\ the stack that is not left. top is the stack's newest, seen and base the
\ newest and the oldest of it not hidden, last the list's newest, inline the
\ newest ordinary mark, told the newest told one of told-count, and fresh the
\ newest no start was told of, fresh-from the begun of the oldest. changed and
\ showed are the least begun of a mark that changed, and that was first told,
\ in the innermost frame. waiting counts the formatting tags that wait for the
\ body, waits-at is the first's byte and waits-after what events was there.
\ events counts the events told and the root tags that meant nothing. event-tag
\ and noted are of the event being told.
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
   FIELD retired ^VEC:vector<str>
   FIELD owned n
   FIELD marks ^VEC:vector<^VEC:vector<stream-mark>>
   FIELD standing ^VEC:vector<n>
   FIELD mine ^VEC:vector<n>
   FIELD theirs ^VEC:vector<n>
   FIELD secret0 n
   FIELD secret1 n
   FIELD sip SIPHASH:state
   FIELD buckets n
   FIELD full n
   FIELD spare n
   FIELD top n
   FIELD seen n
   FIELD base n
   FIELD last n
   FIELD inline n
   FIELD told n
   FIELD told-count n
   FIELD fresh n
   FIELD fresh-from n
   FIELD clock n
   FIELD changed n
   FIELD showed n
   FIELD cell n
   FIELD events n
   FIELD waiting n
   FIELD waits-at n
   FIELD waits-after n
   FIELD event-tag n
   FIELD noted n
;STRUCTURE
\ What noted says at an element's end: that SEEK must read the element through,
\ or else that it first told marks begun before it, and that it leaves one begun
\ in it in the list. At a start it is 0 where the page writes the start.
4 constant READ-THROUGH
8 constant SHOWS
16 constant LEAVES
$7FFFFFFFFFFFFFFF constant UNCHANGED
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
: R-FOUND ( ^stream-state str n -- n ) {: state:^ name:str id:n :}
   id 0<> if state id R-KNOWN @ exit then
   state name R-FIND-UNKNOWN ;
: R-LIVE ( ^stream-state str -- n ) dup R-ID R-FOUND ;
: R-RANK-AT ( ^stream-state n -- ^n ) {: state:^ rank:n :} state STREAM-STATE-RANKS @ rank VEC:AT ;
: R-GIVE ( ^stream-state str -- ) {: state:^ name:str :}
   -1 state STREAM-STATE-OWNED +!
   state STREAM-STATE-RETIRED @ dup NULL-PTR = if drop state STREAM-STATE-ALLOCATOR @ name STR:DATA ALLOC:FREE else name swap VEC:PUSH ! then ;
: R-RETIRE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-RETIRED @ dup NULL-PTR = if drop exit then {: retired:^ :}
   retired VEC:COUNT 0 ?do state STREAM-STATE-ALLOCATOR @ retired i VEC:AT @ STR:DATA ALLOC:FREE loop
   retired 0 VEC:RESIZE ;
: R-TICK ( ^stream-state -- n ) STREAM-STATE-CLOCK {: clock:^ :} 1 clock +! clock @ ;
: R-LEAST ( ^n n -- ) {: least:^ order:n :} least @ order min least ! ;
\ A mark that began at the order number differs now from what it was.
: R-TOUCH ( ^stream-state n -- ) swap STREAM-STATE-CHANGED swap R-LEAST ;
\ The start of every mark on the stack is told of.
: R-SHOW ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-FRESH @ 0= if exit then
   state STREAM-STATE-SHOWED state STREAM-STATE-FRESH-FROM @ R-LEAST 0 state STREAM-STATE-FRESH ! ;

\ ---- a mark's links ------------------------------------------------------

4 constant BLOCK-SHIFT
1 BLOCK-SHIFT lshift constant BLOCK
: M-NEW-BLOCK ( ^stream-state -- ^VEC:vector<stream-mark> )
   STREAM-STATE-ALLOCATOR @ BLOCK [type] stream-mark VEC:NEW-N ;
\ The block where the nearest state that has it does.
: M-LENT ( ^stream-state n -- ^VEC:vector<stream-mark> ) {: state:^ at:n :}
   state begin {: from:^ :}
      from STREAM-STATE-MARKS @ at VEC:AT @ dup NULL-PTR <> if exit then
      drop from STREAM-STATE-PARENT @
   again ;
\ A copy takes the block as its own; the names stay the original's.
: M-TAKE ( ^stream-state n -- ^stream-mark ) {: state:^ slot:n :}
   slot BLOCK-SHIFT rshift {: at:n :} state at M-LENT {: from:^ :} state M-NEW-BLOCK {: own:^ :}
   BLOCK 0 do from i VEC:AT @ own i VEC:AT ! false own i VEC:AT STREAM-MARK-OWNED ! loop
   own state STREAM-STATE-MARKS @ at VEC:AT ! own slot BLOCK 1- and VEC:AT ;
\ A mark's address stays as it is.
: M-AT ( ^stream-state n -- ^stream-mark ) 1- {: state:^ slot:n :}
   state STREAM-STATE-MARKS @ slot BLOCK-SHIFT rshift VEC:AT @ {: block:^ :}
   block NULL-PTR = if state slot M-TAKE else block slot BLOCK 1- and VEC:AT then ;
: M-IS? ( ^stream-mark mark-state -- bool ) swap STREAM-MARK-STATE @ MARK-STATE-EQ ;
\ Links mark m, whose link is given, between two neighbours, 0 for none; tail
\ holds the newest.
: M-JOIN ( ^stream-state ^n n n n ^mark-link [ ^stream-mark -- ^mark-link ] -- )
   {: state:^ tail:^ older:n newer:n m:n at:^ link :}
   older at MARK-LINK-OLDER ! newer at MARK-LINK-NEWER !
   older 0<> if m state older M-AT link execute MARK-LINK-NEWER ! then
   newer 0<> if m state newer M-AT link execute MARK-LINK-OLDER ! else m tail ! then ;
: M-PUSH ( ^stream-state ^n n ^mark-link [ ^stream-mark -- ^mark-link ] -- )
   {: state:^ tail:^ m:n at:^ link :} state tail tail @ 0 m at link M-JOIN ;
: M-CUT ( ^stream-state ^n ^mark-link [ ^stream-mark -- ^mark-link ] -- )
   {: state:^ tail:^ at:^ link :} at MARK-LINK-OLDER @ at MARK-LINK-NEWER @ {: older:n newer:n :}
   older 0<> if newer state older M-AT link execute MARK-LINK-NEWER ! then
   newer 0<> if older state newer M-AT link execute MARK-LINK-OLDER ! else older tail ! then ;
: M-UNDER ( ^stream-state n -- n ) M-AT STREAM-MARK-STACK MARK-LINK-OLDER @ ;
: M-OVER ( ^stream-state n -- n ) M-AT STREAM-MARK-STACK MARK-LINK-NEWER @ ;
\ Puts mark m on the stack straight over another, 0 when the stack is empty.
: M-STACK-IN ( ^stream-state n n -- ) {: state:^ under:n m:n :}
   under 0= if 0 else state under M-OVER then {: over:n :}
   state state STREAM-STATE-TOP under over m state m M-AT STREAM-MARK-STACK [: STREAM-MARK-STACK ;] M-JOIN ;
: M-STACK-OUT ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state state STREAM-STATE-TOP mark STREAM-MARK-STACK [: STREAM-MARK-STACK ;] M-CUT ;
\ Seen over all others, a revealed one too: of marks alike it is not told which is
\ which.
: M-SEE ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state STREAM-STATE-SEEN {: tail:^ :}
   tail @ 0= if m state STREAM-STATE-BASE ! then
   state tail m mark STREAM-MARK-SEEN [: STREAM-MARK-SEEN ;] M-PUSH ;
: M-UNSEE ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   mark STREAM-MARK-SEEN {: at:^ :}
   at MARK-LINK-OLDER @ 0= if at MARK-LINK-NEWER @ state STREAM-STATE-BASE ! then
   state state STREAM-STATE-SEEN at [: STREAM-MARK-SEEN ;] M-CUT ;
: M-LATER ( ^stream-state n -- n ) M-AT STREAM-MARK-LIST MARK-LINK-NEWER @ ;
: M-LIST-IN ( ^stream-state n n -- ) {: state:^ after:n m:n :}
   after 0= if 0 else state after M-LATER then {: before:n :}
   state state STREAM-STATE-LAST after before m state m M-AT STREAM-MARK-LIST [: STREAM-MARK-LIST ;] M-JOIN ;
: M-LIST-OUT ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state state STREAM-STATE-LAST mark STREAM-MARK-LIST [: STREAM-MARK-LIST ;] M-CUT ;
\ A page cannot aim at a bucket: the state's secret is in the key of a name and
\ of a tag with attributes, and the tags without are few.
: M-HEAD ( ^stream-state n -- ^stream-mark ) {: state:^ key:n :}
   state key state STREAM-STATE-BUCKETS @ 1- and 1+ M-AT ;
: M-NAME-HASH ( ^stream-state str -- n ) {: state:^ name:str :}
   state STREAM-STATE-SECRET0 @ state STREAM-STATE-SECRET1 @ name SIPHASH:BYTES ;
\ The cell that names the newest mark with a tag, or with an unknown name's key,
\ and the two with a formatting mark's key.
: M-NAME-TAIL ( ^stream-state n n -- ^n ) {: state:^ id:n key:n :}
   id 0<> if state STREAM-STATE-STANDING @ id VEC:AT else state key M-HEAD STREAM-MARK-NAME-CHAIN then ;
: M-ALIKE-TAIL ( ^stream-state ^stream-mark -- ^n ) STREAM-MARK-KEY @ M-HEAD STREAM-MARK-ALIKE-CHAIN ;
: M-TWIN-TAIL ( ^stream-state ^stream-mark -- ^n ) STREAM-MARK-KEY @ M-HEAD STREAM-MARK-TWIN-CHAIN ;
: M-FILED ( ^stream-state ^stream-mark -- ^n ) {: state:^ mark:^ :}
   state mark STREAM-MARK-IDENT @ mark STREAM-MARK-KEY @ M-NAME-TAIL ;
\ A chain's marks stand in the stack's order.
: M-FILE ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state state mark M-FILED m mark STREAM-MARK-NAMED [: STREAM-MARK-NAMED ;] M-PUSH ;
: M-UNFILE ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state state mark M-FILED mark STREAM-MARK-NAMED [: STREAM-MARK-NAMED ;] M-CUT ;
: M-GROUP ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state state mark M-ALIKE-TAIL m mark STREAM-MARK-ALIKE [: STREAM-MARK-ALIKE ;] M-PUSH ;
: M-UNGROUP ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state state mark M-ALIKE-TAIL mark STREAM-MARK-ALIKE [: STREAM-MARK-ALIKE ;] M-CUT ;
: M-PAIR ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state state mark M-TWIN-TAIL m mark STREAM-MARK-TWIN [: STREAM-MARK-TWIN ;] M-PUSH ;
: M-UNPAIR ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   state state mark M-TWIN-TAIL mark STREAM-MARK-TWIN [: STREAM-MARK-TWIN ;] M-CUT ;

\ ---- a mark's room --------------------------------------------------------

: M-SLOTS ( ^stream-state -- n ) STREAM-STATE-MARKS @ VEC:COUNT BLOCK * ;
\ Another block of slots, each spare.
: M-EXTEND ( ^stream-state -- ) {: state:^ :}
   state M-SLOTS {: first:n :}
   state STREAM-STATE-MARKS @ VEC:PUSH {: at:^ :} state M-NEW-BLOCK at !
   BLOCK 1 do first i + 1+ state first i + M-AT STREAM-MARK-STACK MARK-LINK-NEWER ! loop
   first 1+ state STREAM-STATE-SPARE ! ;
\ Empties a bucket and puts its marks, the oldest first, where the doubled
\ table has them.
: M-MOVE ( ^stream-state ^n [ ^stream-mark -- ^mark-link ] [ ^stream-state n ^stream-mark -- ] -- )
   {: state:^ tail:^ link file :}
   tail @ 0 tail !
   0 swap begin dup 0<> while nip state over M-AT link execute MARK-LINK-OLDER @ repeat drop
   begin dup 0<> while
      {: m:n :} state m M-AT {: mark:^ :} mark link execute MARK-LINK-NEWER @ state m mark file execute
   repeat drop ;
: M-REFILE ( ^stream-state n -- ) {: state:^ slot:n :}
   state slot M-AT {: head:^ :}
   state head STREAM-MARK-NAME-CHAIN [: STREAM-MARK-NAMED ;] [: M-FILE ;] M-MOVE
   state head STREAM-MARK-ALIKE-CHAIN [: STREAM-MARK-ALIKE ;] [: M-GROUP ;] M-MOVE
   state head STREAM-MARK-TWIN-CHAIN [: STREAM-MARK-TWIN ;] [: M-PAIR ;] M-MOVE ;
: M-DOUBLE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-BUCKETS {: buckets:^ :} buckets @ {: count:n :}
   count 2 * buckets ! count 4 * state STREAM-STATE-FULL !
   count 1+ 1 do state i M-REFILE loop ;
: M-VECTORS ( ^stream-state n -- ) {: state:^ blocks:n :}
   state STREAM-STATE-ALLOCATOR @ {: al:^ :}
   al 0 [type] n VEC:NEW state STREAM-STATE-MINE !
   al 0 [type] n VEC:NEW state STREAM-STATE-THEIRS !
   al R-COUNT >U32 [type] n VEC:NEW state STREAM-STATE-STANDING !
   al blocks [type] ^VEC:vector<stream-mark> VEC:NEW-N state STREAM-STATE-MARKS ! ;
: M-BEGIN ( ^stream-state -- ) {: state:^ :}
   state 0 M-VECTORS BLOCK state STREAM-STATE-BUCKETS ! BLOCK 2 * state STREAM-STATE-FULL !
   MAP:HASH-KEY state STREAM-STATE-SECRET1 ! state STREAM-STATE-SECRET0 ! ;
\ Makes sure of a spare slot.
: M-ROOM ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-SPARE @ 0<> if exit then
   state STREAM-STATE-MARKS @ NULL-PTR = if state M-BEGIN then
   state M-EXTEND state M-SLOTS state STREAM-STATE-FULL @ >= if state M-DOUBLE then ;
: M-FREE ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   construct mark-state free mark STREAM-MARK-STATE !
   state STREAM-STATE-SPARE @ mark STREAM-MARK-STACK MARK-LINK-NEWER ! m state STREAM-STATE-SPARE !
   mark STREAM-MARK-OWNED @ if false mark STREAM-MARK-OWNED ! state mark STREAM-MARK-NAME @ R-GIVE then ;
\ Before a body the page has no place for a formatting element but where the
\ body will be.
: M-EARLY? ( ^stream-state -- bool ) {: state:^ :}
   state R-DEPTH 0= if true exit then
   state STREAM-STATE-PHASE @ 3 >= if false exit then
   state R-TOP STREAM-FRAME-IDENT @ dup HTML-ID = swap HEAD-ID = or ;
: M-PLACE ( ^stream-state -- n ) {: state:^ :}
   state M-EARLY? if 1 else state R-DEPTH then
   state STREAM-STATE-TOP @ dup 0<> if state swap M-AT STREAM-MARK-PLACE @ max else drop then ;
\ A new mark in a spare slot, in no chain yet.
: M-NEW ( ^stream-state str bool n str n -- n ) {: state:^ name:str owned:bool id:n attrs:str key:n :}
   state STREAM-STATE-SPARE @ {: m:n :} state m M-AT {: mark:^ :}
   mark STREAM-MARK-STACK MARK-LINK-NEWER @ state STREAM-STATE-SPARE !
   name mark STREAM-MARK-NAME ! owned mark STREAM-MARK-OWNED ! id mark STREAM-MARK-IDENT !
   attrs mark STREAM-MARK-ATTRS ! key mark STREAM-MARK-KEY !
   state R-TICK mark STREAM-MARK-BEGUN ! state STREAM-STATE-CELL @ mark STREAM-MARK-CELL !
   state STREAM-STATE-EVENTS @ mark STREAM-MARK-EVENTS !
   false mark STREAM-MARK-HIDDEN ! false mark STREAM-MARK-LISTED ! false mark STREAM-MARK-LEFT ! m ;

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
: A-READ ( str -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR VEC:NEW-BYTES {: value:str v:^ :} value true [: v VEC:APPEND ;] TEXT v ;
: A-SAME-TEXT? ( str str -- bool ) {: a:str b:str :}
   a A-READ {: read:^ :} b A-READ {: other:^ :}
   read VEC:BYTES other VEC:BYTES STR:= read VEC:DELETE other VEC:DELETE ;
: A-SAME-VALUE? ( str str -- bool ) {: a:str b:str :}
   a b STR:= if true else a b A-SAME-TEXT? then ;
: A-ALIKE? ( str n str n -- bool ) {: a:str i:n b:str j:n :}
   a i b j A-ORDER 0= if a i A-VALUE b j A-VALUE A-SAME-VALUE? else false then ;
: A-SAME-ALL? ( str ^VEC:vector<n> str ^VEC:vector<n> -- bool ) {: a:str x:^ b:str y:^ :}
   x VEC:COUNT y VEC:COUNT <> if false exit then
   x VEC:COUNT 0 ?do a x i VEC:AT @ b y i VEC:AT @ A-ALIKE? 0= if false unloop exit then loop true ;
: M-SAME-ATTRS? ( ^stream-state str str -- bool ) {: state:^ a:str b:str :}
   a b STR:= if true exit then
   state STREAM-STATE-MINE @ {: mine:^ :} state STREAM-STATE-THEIRS @ {: theirs:^ :}
   a mine A-SORTED b theirs A-SORTED a mine b theirs A-SAME-ALL? ;
\ Gives a new mark the likeness of one on the stack with its tag and attributes,
\ or its own. The shorter attributes stand for both from then on, so long ones
\ are compared once, not with every mark after them.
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
\ The nth newest mark of a likeness in the chain that ends at a mark, or 0.
: M-NTH ( ^stream-state n n n [ ^stream-mark -- ^mark-link ] -- n ) {: state:^ like:n tail:n nth:n link :}
   0 tail begin dup 0<> while
      {: seen:n at:n :} state at M-AT {: mark:^ :}
      mark STREAM-MARK-LIKENESS @ like = if seen 1+ else seen then
      dup nth = if drop at exit then
      mark link execute MARK-LINK-OLDER @
   repeat nip ;
\ Whether four alike or more stand, the mark among them.
: M-FOURTH? ( ^stream-state ^stream-mark -- bool ) {: state:^ mark:^ :}
   state mark STREAM-MARK-LIKENESS @ state mark M-ALIKE-TAIL @ 4 [: STREAM-MARK-ALIKE ;] M-NTH 0<> ;
\ The newest hidden mark alike, or 0. Only seen ones, at most three, are newer.
: M-HIDDEN ( ^stream-state ^stream-mark -- n ) {: state:^ mark:^ :}
   mark STREAM-MARK-LIKENESS @ {: like:n :}
   state mark M-ALIKE-TAIL @ begin dup 0<> while
      {: m:n :} state m M-AT {: at:^ :}
      at STREAM-MARK-LIKENESS @ like = at STREAM-MARK-HIDDEN @ and if m exit then
      at STREAM-MARK-ALIKE MARK-LINK-OLDER @
   repeat ;

\ ---- a mark's moves from state to state ------------------------------------

\ The mark that stands newest under a name, no left one, or 0.
: M-FIND ( ^stream-state str n -- n ) {: state:^ name:str id:n :}
   state STREAM-STATE-TOP @ 0= if 0 exit then
   id 0<> if state STREAM-STATE-STANDING @ id VEC:AT @ exit then
   state 0 state name M-NAME-HASH M-NAME-TAIL @ begin dup 0<> while
      {: m:n :} state m M-AT {: mark:^ :}
      mark STREAM-MARK-NAME @ name STR:= if m exit then mark STREAM-MARK-NAMED MARK-LINK-OLDER @
   repeat ;
\ Whether the mark stands in the innermost frame.
: M-INNER? ( ^stream-state n -- bool ) {: state:^ m:n :}
   m 0= if false else state m M-AT STREAM-MARK-PLACE @ state R-DEPTH >= then ;
\ It is told over the others from now on.
: M-REVEAL ( ^stream-state n -- ) {: state:^ m:n :}
   state m M-AT {: mark:^ :} false mark STREAM-MARK-HIDDEN !
   state mark STREAM-MARK-BEGUN @ R-TOUCH state m mark M-SEE ;
: M-A? ( ^stream-mark -- bool ) STREAM-MARK-IDENT @ A-ID = ;
\ A formatting mark joins those alike on the stack. Three of them are seen, or all
\ when they are fewer; it is hidden past the third, so that one begun in a cell
\ changes none outside it.
: M-MEET ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state m mark M-GROUP mark M-A? if state m mark M-PAIR then
   state mark M-FOURTH? dup mark STREAM-MARK-HIDDEN ! 0= if state m mark M-SEE then ;
: M-PART ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   mark STREAM-MARK-HIDDEN @ 0= if
      state mark M-UNSEE state mark M-HIDDEN dup 0<> if state swap M-REVEAL else drop then
   then state mark M-UNGROUP mark M-A? mark STREAM-MARK-LEFT @ 0= and if state mark M-UNPAIR then ;
\ The marks that stand for the standard's stack are found without the left one.
: M-LEAVE ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   true mark STREAM-MARK-LEFT ! state mark M-UNFILE state mark M-UNPAIR ;
\ idle to held, or a new mark to held.
: M-STAND ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   state M-PLACE mark STREAM-MARK-PLACE !
   state state STREAM-STATE-TOP m mark STREAM-MARK-STACK [: STREAM-MARK-STACK ;] M-PUSH
   state m mark M-FILE construct mark-state held mark STREAM-MARK-STATE !
   mark STREAM-MARK-IDENT @ R-KIND FORMATTING = if state m mark M-MEET else state m mark M-SEE then ;
\ held to told.
: M-TELL ( ^stream-state n ^stream-mark [ &stream-event -- ] -- ) {: state:^ m:n mark:^ emit :}
   mark STREAM-MARK-EVENTS @ state STREAM-STATE-EVENTS @ <> if READ-THROUGH else 0 then state STREAM-STATE-NOTED !
   mark STREAM-MARK-IDENT @ state STREAM-STATE-EVENT-TAG !
   construct mark-state told mark STREAM-MARK-STATE !
   m state STREAM-STATE-TOLD ! 1 state STREAM-STATE-TOLD-COUNT +!
   mark STREAM-MARK-NAME @ mark STREAM-MARK-ATTRS @ false construct stream-event start emit execute ;
\ told to held: the newest told mark's element ends.
: M-END ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state state STREAM-STATE-TOLD @ M-AT {: mark:^ :}
   READ-THROUGH state STREAM-STATE-NOTED ! mark STREAM-MARK-IDENT @ state STREAM-STATE-EVENT-TAG !
   mark STREAM-MARK-NAME @ construct stream-event end emit execute
   construct mark-state held mark STREAM-MARK-STATE !
   mark STREAM-MARK-SEEN MARK-LINK-OLDER @ state STREAM-STATE-TOLD ! -1 state STREAM-STATE-TOLD-COUNT +! ;
\ Ends the elements of the told marks down to this one.
: M-END-TO ( ^stream-state ^stream-mark [ &stream-event -- ] -- ) {: state:^ mark:^ emit :}
   begin mark construct mark-state told M-IS? while state emit M-END repeat ;
\ held to idle when the list has it, else to free.
: M-DROP ( ^stream-state n ^stream-mark -- ) {: state:^ m:n mark:^ :}
   mark STREAM-MARK-IDENT @ R-KIND FORMATTING = {: formatting:bool :}
   mark STREAM-MARK-LEFT @ 0= if state mark M-UNFILE then
   formatting if state mark M-PART else state mark M-UNSEE then state mark M-STACK-OUT
   mark STREAM-MARK-LISTED @ if construct mark-state idle mark STREAM-MARK-STATE ! exit then
   formatting 0= if state state STREAM-STATE-INLINE mark STREAM-MARK-LIST [: STREAM-MARK-LIST ;] M-CUT then
   state m mark M-FREE ;
: M-LEFT? ( ^stream-state n n -- bool ) {: state:^ m:n place:n :}
   m 0= if false exit then
   state m M-AT {: mark:^ :} mark STREAM-MARK-LEFT @ mark STREAM-MARK-PLACE @ place = and ;
\ The left marks at the place go, from the one straight under what has gone down.
: M-ORPHANS ( ^stream-state n n [ &stream-event -- ] -- ) {: state:^ m:n place:n emit :}
   m begin state over place M-LEFT? while
      {: at:n :} state at M-AT {: mark:^ :}
      mark STREAM-MARK-STACK MARK-LINK-OLDER @ state mark emit M-END-TO state at mark M-DROP
   repeat drop ;
\ Mark m leaves the stack, its element ended.
: M-GO ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   state m M-AT {: mark:^ :} mark STREAM-MARK-STACK MARK-LINK-OLDER @ mark STREAM-MARK-PLACE @ {: under:n place:n :}
   state mark emit M-END-TO state m mark M-DROP state under place emit M-ORPHANS ;
\ Out of the list: idle to free, and a mark on the stack is held or told on,
\ as an ordinary one is.
: M-UNLIST ( ^stream-state n -- ) {: state:^ m:n :}
   state m M-AT {: mark:^ :} state mark STREAM-MARK-BEGUN @ R-TOUCH
   state mark M-LIST-OUT false mark STREAM-MARK-LISTED !
   state state mark STREAM-MARK-IDENT @ R-KNOWN mark STREAM-MARK-SAME [: STREAM-MARK-SAME ;] M-CUT
   mark construct mark-state idle M-IS? if state m mark M-FREE then ;

\ ---- the formatting elements over what comes next --------------------------

\ The first idle mark after the last marker and the last standing one, or 0.
: M-IDLE ( ^stream-state -- n ) {: state:^ :}
   0 state STREAM-STATE-LAST @ begin
      dup 0= if drop exit then
      {: first:n m:n :} state m M-AT {: mark:^ :}
      mark STREAM-MARK-CELL @ state STREAM-STATE-CELL @ <> mark construct mark-state idle M-IS? 0= or if first exit then
      m mark STREAM-MARK-LIST MARK-LINK-OLDER @
   again ;
\ The standard's "reconstruct the active formatting elements", told of later.
: R-REBUILD ( ^stream-state -- ) {: state:^ :}
   state M-IDLE begin dup 0<> while
      {: m:n :} state m M-AT {: mark:^ :} state m mark M-STAND mark STREAM-MARK-LIST MARK-LINK-NEWER @
   repeat drop ;
: M-NEXT-SEEN ( ^stream-state n -- n ) M-AT STREAM-MARK-SEEN MARK-LINK-NEWER @ ;
\ Starts the element of every held mark that is not hidden.
: R-TELL ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state R-SHOW
   state STREAM-STATE-TOLD @ dup 0= if drop state STREAM-STATE-BASE @ else state swap M-NEXT-SEEN then
   begin dup 0<> while
      {: m:n :} state m M-AT {: mark:^ :} state m mark emit M-TELL mark STREAM-MARK-SEEN MARK-LINK-NEWER @
   repeat drop ;
: R-MARKED? ( ^stream-state -- bool ) {: state:^ :} state STREAM-STATE-TOP @ state STREAM-STATE-LAST @ or 0<> ;
: R-FORMAT ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :} state R-REBUILD state emit R-TELL ;
: R-SHUT ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   begin state STREAM-STATE-TOLD @ 0<> while state emit M-END repeat ;
\ The marks of the innermost frame leave the stack; what no start was told of is
\ told here first, so that an anchor is not lost.
: R-CLEAR ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-TOP @ 0= if exit then
   state state STREAM-STATE-FRESH @ M-INNER? if state emit R-TELL then
   state emit R-SHUT
   begin state state STREAM-STATE-TOP @ M-INNER? while state state STREAM-STATE-TOP @ emit M-GO repeat ;
\ Mark m and those over it leave the stack.
: M-DROP-TO ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   state STREAM-STATE-FRESH @ 0<> if state emit R-TELL then
   begin state STREAM-STATE-TOP @ {: top:n :} state top emit M-GO top m = until ;

\ ---- the adoption agency ----------------------------------------------------

: M-LAST-IN ( ^stream-state n -- n ) {: state:^ m:n :}
   state m M-AT STREAM-MARK-PLACE @ {: place:n :}
   m begin state over M-OVER dup 0<> if state over M-AT STREAM-MARK-PLACE @ place = else false then while nip repeat drop ;
\ Of the marks from m down to e the nearest three keep their places, an ordinary
\ one counted and dropped. Answers the nearest kept, or e.
: M-THIN ( ^stream-state n n [ &stream-event -- ] -- n ) {: state:^ e:n m:n emit :}
   e 1 m begin dup e <> while
      {: kept:n nth:n at:n :} state at M-AT {: mark:^ :}
      mark STREAM-MARK-STACK MARK-LINK-OLDER @ mark STREAM-MARK-LEFT @ {: under:n left:bool :}
      mark STREAM-MARK-LISTED @ nth 3 <= and if
         kept e = if at else kept then
      else
         mark STREAM-MARK-LISTED @ if state at M-UNLIST then
         state mark emit M-END-TO state at mark M-DROP kept
      then nth left if else 1+ then under
   repeat 2drop ;
\ One round of the algorithm: e, over its marks' nearest three, goes into the
\ first block open over it.
: M-LIFT ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ e:n emit :}
   state e M-AT {: mark:^ :} mark STREAM-MARK-STACK MARK-LINK-OLDER @ mark STREAM-MARK-PLACE @ {: under:n place:n :}
   state e state e M-LAST-IN emit M-THIN {: after:n :}
   after e <> if
      mark STREAM-MARK-HIDDEN @ 0= if state mark M-UNSEE state e mark M-SEE then
      state mark M-STACK-OUT state after e M-STACK-IN state mark M-LIST-OUT state after e M-LIST-IN
   then place 1+ mark STREAM-MARK-PLACE ! state under place emit M-ORPHANS ;
: M-LIFTS ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ e:n emit :}
   state R-DEPTH state e M-AT STREAM-MARK-PLACE @ - {: blocks:n :}
   blocks 8 min 0 ?do state e emit M-LIFT loop
   blocks 8 < if state e emit M-DROP-TO state e M-UNLIST then ;
\ The newest mark with the tag in the list after the last marker, or 0.
: M-LISTED ( ^stream-state n -- n ) {: state:^ id:n :}
   state id R-KNOWN @ dup 0<> if
      state over M-AT STREAM-MARK-CELL @ state STREAM-STATE-CELL @ <> if drop 0 then
   then ;
\ Whether a table or a select is open over the mark. A cell is not: a listed mark
\ comes after the last marker.
: M-BARRED? ( ^stream-state n -- bool ) {: state:^ m:n :}
   state m M-AT STREAM-MARK-PLACE @ {: place:n :}
   state TABLE-ID R-KNOWN @ place > state SELECT-ID R-KNOWN @ place > or ;
: M-ADOPT ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ e:n emit :}
   state e M-AT {: mark:^ :} mark construct mark-state idle M-IS? if state e M-UNLIST exit then
   state e M-BARRED? if exit then
   state STREAM-STATE-FRESH @ 0<> if state emit R-TELL then
   state mark emit M-END-TO
   state mark STREAM-MARK-BEGUN @ R-TOUCH state e emit M-LIFTS ;
\ Whether the standard's current node is a mark with the tag that the list lacks.
: M-CURRENT? ( ^stream-state n -- bool ) {: state:^ id:n :}
   state STREAM-STATE-TOP @ {: m:n :} state m M-INNER? 0= if false exit then
   state m M-AT {: mark:^ :} mark STREAM-MARK-IDENT @ id = mark STREAM-MARK-LISTED @ 0= and ;
\ A formatting element's end tag.
: R-UNFORMAT ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   state id M-CURRENT? if state state STREAM-STATE-TOP @ emit M-DROP-TO exit then
   state id M-LISTED dup 0<> if {: e:n :} state e emit M-ADOPT exit then drop
   id R-NAME {: name:str :} state name id M-FIND {: m:n :}
   state m M-INNER? if state m emit M-DROP-TO then ;
\ An `a` ends the one the list has. Behind a table that one is left: the tree has
\ it over what stands on it. One the eight rounds moved stays, as the standard
\ has it.
: R-SECOND-A ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state A-ID M-LISTED {: m:n :} m 0= if exit then
   state m M-AT {: mark:^ :} mark STREAM-MARK-PLACE @ {: place:n :}
   state A-ID emit R-UNFORMAT
   mark STREAM-MARK-PLACE @ place <> mark STREAM-MARK-LISTED @ 0= or if exit then
   state STREAM-STATE-FRESH @ 0<> if state emit R-TELL then
   state m M-UNLIST mark construct mark-state free M-IS? if exit then
   state mark M-LEAVE
   state m M-INNER? state m M-OVER 0= and if state m emit M-GO then ;
\ Of three in the list after the last marker that are alike to a new mark the
\ earliest leaves it. They are the newest of those on the stack.
: M-NOAH ( ^stream-state ^stream-mark -- ) {: state:^ mark:^ :}
   mark STREAM-MARK-LIKENESS @ {: like:n :}
   mark M-A? if state like state mark M-TWIN-TAIL @ 3 [: STREAM-MARK-TWIN ;] M-NTH
   else state like state mark M-ALIKE-TAIL @ 3 [: STREAM-MARK-ALIKE ;] M-NTH then {: third:n :} third 0= if exit then
   state third M-AT {: old:^ :}
   old STREAM-MARK-LISTED @ old STREAM-MARK-CELL @ state STREAM-STATE-CELL @ = and if state third M-UNLIST then ;
\ A new formatting mark in the list and on the stack.
: M-START ( ^stream-state n str -- ) {: state:^ id:n attrs:str :}
   state M-ROOM
   state id R-NAME false id attrs state id attrs M-KEY M-NEW {: m:n :}
   state m M-AT {: mark:^ :} state mark M-LIKEN state mark M-NOAH
   true mark STREAM-MARK-LISTED !
   state state STREAM-STATE-LAST m mark STREAM-MARK-LIST [: STREAM-MARK-LIST ;] M-PUSH
   state state id R-KNOWN m mark STREAM-MARK-SAME [: STREAM-MARK-SAME ;] M-PUSH state m mark M-STAND
   state STREAM-STATE-FRESH @ 0= if mark STREAM-MARK-BEGUN @ state STREAM-STATE-FRESH-FROM ! then
   m state STREAM-STATE-FRESH ! ;
\ A formatting element's start tag. That it is written empty means nothing.
: R-FORMATTING ( ^stream-state n str [ &stream-event -- ] -- ) {: state:^ id:n attrs:str emit :}
   id A-ID = if state emit R-SECOND-A then
   state R-REBUILD
   id NOBR-ID = if state id emit R-UNFORMAT state R-REBUILD then
   state id attrs M-START ;

\ ---- formatting tags before the body -------------------------------------------

\ The formatting tag at the address waits. SEEK must read what is open through,
\ or the tag is lost.
: R-WAIT ( ^stream-state ^u8 -- ) {: state:^ tag:^ :}
   state STREAM-STATE-WAITING @ 0= if
      tag state STREAM-STATE-SOURCE @ STR:DATA - state STREAM-STATE-WAITS-AT !
      state STREAM-STATE-EVENTS @ state STREAM-STATE-WAITS-AFTER !
   then
   1 state STREAM-STATE-WAITING +! state 0 R-TOUCH ;
\ A mark whose tag waited past an event is not told where the page writes it.
: R-LATE ( ^stream-state n str bool [ &stream-event -- ] -- ) {: state:^ id:n attrs:str passed:bool emit :}
   state id attrs emit R-FORMATTING
   passed if -1 state state STREAM-STATE-FRESH @ M-AT STREAM-MARK-EVENTS ! then ;
: R-REPLAY ( ^stream-state stream-event bool [ &stream-event -- ] -- )
   {: state:^ event:stream-event passed:bool emit :}
   event MATCH stream-event
      start OF {: name:str attrs:str slash:bool :} name R-ID {: id:n :}
         id R-KIND FORMATTING = if -1 state STREAM-STATE-WAITING +! state id attrs passed emit R-LATE then ENDOF
      end OF R-ID {: id:n :}
         id R-KIND FORMATTING = if -1 state STREAM-STATE-WAITING +! state id emit R-UNFORMAT then ENDOF
      text OF 2drop ENDOF
   ;MATCH ;
\ Reads the tags that wait again, now that their elements have a place. What is
\ open then is read through by SEEK, for its own token may have begun them.
: R-SETTLE ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-WAITING @ 0= if exit then
   state 0 R-TOUCH
   state STREAM-STATE-SOURCE @ {: source:str :}
   state STREAM-STATE-EVENTS @ state STREAM-STATE-WAITS-AFTER @ <> {: passed:bool :}
   state STREAM-STATE-WAITS-AT @ begin state STREAM-STATE-WAITING @ 0<> while
      source source rot s" <" S-FIND [: state swap passed emit R-REPLAY ;] S-MARKUP
   repeat drop ;

\ ---- frames ------------------------------------------------------------------

\ Whether an element with the tag opens as a mark: an ordinary one over a mark.
: R-MARK? ( ^stream-state n -- bool ) {: state:^ id:n :}
   state STREAM-STATE-TOP @ 0<> if id R-KIND ORDINARY = else false then ;
: R-ROOM ( ^stream-state n -- ) {: state:^ id:n :}
   state id R-MARK? if state M-ROOM else
      id 0= if state STREAM-STATE-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM then
      state STREAM-STATE-FRAMES @ state R-LOCAL 1+ VEC:RESERVE-N
   then
   state STREAM-STATE-RETIRED @ dup NULL-PTR <> if
      dup VEC:COUNT state STREAM-STATE-OWNED @ + 1+ VEC:RESERVE-N else drop then ;
\ A cell's order number stands for its marker in the list.
: R-PUSH ( ^stream-state str bool n -- ) {: state:^ name:str owned:bool id:n :}
   state name id R-FOUND {: prev:n :}
   state id R-RANK R-RANK-AT @ {: prior:n :}
   state R-TICK {: order:n :}
   name owned id prev prior order
   state STREAM-STATE-CHANGED @ state STREAM-STATE-SHOWED @ state STREAM-STATE-CELL @
   STREAM-FRAME-MAKE state STREAM-STATE-FRAMES @ VEC:PUSH !
   UNCHANGED state STREAM-STATE-CHANGED ! UNCHANGED state STREAM-STATE-SHOWED !
   id R-KIND CELL-KIND = if order state STREAM-STATE-CELL ! then
   id 0<> if state R-DEPTH state id R-KNOWN ! else state R-DEPTH state STREAM-STATE-NAMES @ name MAP:SET then
   state R-DEPTH state id R-RANK R-RANK-AT ! ;
\ Drops the list back to the marker of the cell with the order number.
: R-MARKER ( ^stream-state n -- ) {: state:^ cell:n :}
   begin state STREAM-STATE-LAST @ dup 0<> if state swap M-AT STREAM-MARK-CELL @ cell = else drop false then while
      state state STREAM-STATE-LAST @ M-UNLIST
   repeat ;
\ Whether the list's newest mark is the one the page begins after the order
\ number that the list still has, and is off the stack.
: R-LEAVES? ( ^stream-state n -- bool ) {: state:^ order:n :}
   state M-EARLY? if false exit then
   state state STREAM-STATE-LAST @ M-AT {: mark:^ :}
   mark STREAM-MARK-LIST MARK-LINK-OLDER @
   dup 0<> if state swap M-AT STREAM-MARK-BEGUN @ order < else drop true then
   mark STREAM-MARK-ATTRS @ STR:LEN 0<> and mark STREAM-MARK-STATE @ construct mark-state idle MARK-STATE-EQ and ;
\ What the frame with the order number did to the marks, as noted says it.
: R-EFFECT ( ^stream-state n -- n ) {: state:^ order:n :}
   state STREAM-STATE-CHANGED @ order < if READ-THROUGH exit then
   state STREAM-STATE-SHOWED @ order < if SHOWS else 0 then
   state STREAM-STATE-LAST @ dup 0= if drop exit then
   state swap M-AT STREAM-MARK-BEGUN @ order < if exit then
   state order R-LEAVES? if LEAVES or else drop READ-THROUGH then ;
\ A raw frame opens inside the told marks, any other ends those told in it.
: R-LEAVE ( ^stream-state ^stream-frame [ &stream-event -- ] -- ) {: state:^ frame:^ emit :}
   frame STREAM-FRAME-BEGUN @ {: begun:n :}
   state R-MARKED? if
      frame STREAM-FRAME-IDENT @ R-KIND RAW <> if
         state emit R-CLEAR state state STREAM-STATE-TOP @ state R-DEPTH 1- emit M-ORPHANS
      then
      state STREAM-STATE-CELL @ begun = if state begun R-MARKER then
   then
   state STREAM-STATE-CELL {: cell:^ :} cell @ begun = if frame STREAM-FRAME-PRIOR-CELL @ cell ! then
   state begun R-EFFECT state STREAM-STATE-NOTED ! ;
: R-POP ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state R-TOP {: frame:^ :} state frame emit R-LEAVE
   frame @ STREAM-FRAME-UNMAKE {: name:str owned:bool id:n prev:n prior:n order:n changed:n showed:n cell:n :}
   id 0= state R-LOCAL 0= and if
      \ A borrowed name's remaining occurrence (including none) is remembered
      \ in the fork only. Repeated closes need not retraverse its parent.
      state STREAM-STATE-BORROWED-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM
   then
   id state STREAM-STATE-EVENT-TAG ! name construct stream-event end emit execute
   state changed R-TOUCH state STREAM-STATE-SHOWED showed R-LEAST
   id 0<> if prev state id R-KNOWN ! else
      state R-LOCAL 0<> if
         prev state STREAM-STATE-PREFIX @ > if prev state STREAM-STATE-NAMES @ name MAP:SET
         else state STREAM-STATE-NAMES @ name MAP:REMOVE drop then
      else prev state STREAM-STATE-BORROWED-NAMES @ name MAP:SET
      then
   then
   prior state id R-RANK R-RANK-AT !
   state R-LOCAL 0<> if
      state STREAM-STATE-FRAMES @ dup VEC:COUNT 1- VEC:RESIZE-N
      owned if state name R-GIVE then
   else -1 state STREAM-STATE-PREFIX +! then ;
: R-UNTIL ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ depth:n emit :}
   begin state R-DEPTH depth > while state emit R-POP repeat ;
\ Whether an element open over the place keeps an end tag from it.
: R-BARRED? ( ^stream-state n n -- bool ) {: state:^ place:n id:n :}
   8 id R-RANK 1+ ?do
      state i R-RANK-AT @ place > if true unloop exit then
   loop false ;
\ The end tag of an ordinary mark ends the frames over it too.
: R-END-MARK ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ m:n emit :}
   state m M-INNER? if state m emit M-DROP-TO exit then
   state m M-AT {: mark:^ :} mark STREAM-MARK-PLACE @ {: place:n :}
   state place mark STREAM-MARK-IDENT @ R-BARRED? if exit then
   state m emit M-GO
   state R-DEPTH place - state STREAM-STATE-ENDING ! ;
: R-END ( ^stream-state str n [ &stream-event -- ] -- ) {: state:^ name:str id:n emit :}
   state name id M-FIND dup 0<> if {: m:n :} state m emit R-END-MARK exit then drop
   state name id R-FOUND {: count:n :}
   count 0= if exit then
   state count id R-BARRED? if exit then
   state R-DEPTH count - 1+ state STREAM-STATE-ENDING ! ;
: R-ENDING? ( ^stream-state -- bool ) STREAM-STATE-ENDING @ 0<> ;
\ The ordinary mark that is the innermost element but for formatting ones, or 0.
: R-INLINE ( ^stream-state -- n ) {: state:^ :}
   state STREAM-STATE-INLINE @ {: m:n :} state m M-INNER? if m else 0 then ;
\ The tag of the innermost element that is not a formatting one.
: R-INNER ( ^stream-state -- n ) {: state:^ :}
   state R-INLINE dup 0<> if state swap M-AT STREAM-MARK-IDENT @ exit then drop
   state R-DEPTH 0= if 0 else state R-TOP STREAM-FRAME-IDENT @ then ;
: R-END-INNER ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state R-INLINE {: m:n :} m 0<> if state m emit M-DROP-TO else state emit R-POP then ;
: R-AUTO ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   begin state R-INNER id R-CLOSE? while state emit R-END-INNER repeat ;

\ ---- starts --------------------------------------------------------------------

\ What the start of an element with the tag does to the marks before it.
: R-MAKE-WAY ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   state R-MARKED? 0= if exit then
   id TABLE-PART R-TRAIT? if
      state R-TOP STREAM-FRAME-IDENT @ TABLE-CONTEXT R-TRAIT?
      state state STREAM-STATE-TOP @ M-INNER? and if state emit R-CLEAR then
   then
   id RECONSTRUCTS R-TRAIT? if state R-REBUILD then
   id R-KIND case
      ORDINARY of state emit R-FORMAT endof
      RAW of id RECONSTRUCTS R-TRAIT? if state emit R-TELL then endof
      state emit R-SHUT
   endcase ;
\ Marks straight in html when a body opens, behind an earlier body or a frameset,
\ stand in that body and go with it: what is open round it is read through by SEEK.
: R-EMBODY ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-TOP @ dup 0= if drop exit then
   state over M-AT STREAM-MARK-PLACE @ 1 > if drop exit then
   state 0 R-TOUCH
   begin dup 0<> while {: m:n :} state R-DEPTH state m M-AT STREAM-MARK-PLACE ! state m M-UNDER repeat drop ;
: R-PHASE ( ^stream-state n -- ) {: state:^ phase:n :}
   state STREAM-STATE-PHASE @ phase max state STREAM-STATE-PHASE ! ;
: R-OPEN-MARK ( ^stream-state str bool n str [ &stream-event -- ] -- )
   {: state:^ name:str owned:bool id:n attrs:str emit :}
   state name owned id attrs id 0= if state name M-NAME-HASH else 0 then M-NEW {: m:n :}
   state m M-AT {: mark:^ :} state state STREAM-STATE-INLINE m mark STREAM-MARK-LIST [: STREAM-MARK-LIST ;] M-PUSH
   state m mark M-STAND state m mark emit M-TELL ;
: R-OPEN ( ^stream-state str n bool str bool [ &stream-event -- ] -- )
   {: state:^ name:str id:n owned:bool attrs:str empty:bool emit :}
   id HEAD-ID = if state 1 R-PHASE then
   id FRAMESET-ID = if state 2 R-PHASE then
   id BODY-ID = if state 3 R-PHASE then
   id state STREAM-STATE-EVENT-TAG ! 0 state STREAM-STATE-NOTED !
   empty if
      [: name attrs true construct stream-event start emit execute ;]
      [: owned if state name R-GIVE then ;] finally exit
   then
   state id R-MARK? if state name owned id attrs emit R-OPEN-MARK exit then
   state name owned id R-PUSH
   id BODY-ID = if state R-EMBODY then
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
   state STREAM-STATE-TOP @ 0<> if
      state R-TOP STREAM-FRAME-IDENT @ R-KIND RAW <> if
         state state STREAM-STATE-FRESH @ M-INNER? if state emit R-TELL then
         state STREAM-STATE-TOLD @ 0<> if state emit M-END exit then
      then
   then -1 state STREAM-STATE-ENDING +! state emit R-POP ;
\ The source's end. Tags that wait with no element open get html, where R-ENDS
\ finds them a place.
: R-FINISH ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state STREAM-STATE-WAITING @ 0<> state R-DEPTH 0= and if state HTML-ID emit R-IMPLY then
   state R-DEPTH state STREAM-STATE-ENDING ! ;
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
\ A root tag that means nothing. A mark begun before it is told after it, where a
\ reader that resumed at the mark's tag would count it again.
: R-DISCARD ( ^stream-state n -- ) {: state:^ more:n :}
   more state STREAM-STATE-DISCARDED +! 1 state STREAM-STATE-EVENTS +! ;
 : R-START ( ^stream-state str str bool [ &stream-event -- ] -- ) {: state:^ spelling:str attrs:str slash:bool emit :}
   spelling R-ID {: id:n :}
   id R-KIND FORMATTING = if
      state M-EARLY? if state attrs STR:DATA id R-NAME STR:LEN 1+ - R-WAIT exit then
      state emit R-SETTLE state id attrs emit R-FORMATTING exit
   then
   state id emit R-AUTO state id emit R-IMPLIED
   id HTML-ID = state R-DEPTH 0<> and
   id HEAD-ID = state R-DEPTH 1 <> state STREAM-STATE-INLINE @ 0<> or and or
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
   state state STREAM-STATE-TOP @ M-INNER? if false exit then
   state R-TOP STREAM-FRAME-IDENT @ TABLE-CONTEXT R-TRAIT? 0= if false exit then
   text R-WHITE-END text STR:LEN = ;
: R-FORMAT-TEXT ( ^stream-state str [ &stream-event -- ] -- ) {: state:^ text:str emit :}
   state emit R-SETTLE
   state R-MARKED? 0= if exit then
   state text R-BARE? 0= if state emit R-FORMAT then ;
: R-TEXT ( ^stream-state str bool [ &stream-event -- ] -- ) {: state:^ text:str raw:bool emit :}
   \ Raw and RCDATA parsing emits character data directly. In particular
   \ a script following an explicit head must never imply a body inside it.
   state R-DEPTH 0<> if state R-TOP STREAM-FRAME-IDENT @ R-KIND RAW = else false then if
      text raw construct stream-event text emit execute exit
   then
   raw if state emit R-FORMAT text true construct stream-event text emit execute exit then
   \ Once a body has been entered, ordinary character data cannot insert
   \ another body. Avoid decoding merely to classify such content.
   state STREAM-STATE-PHASE @ 3 >= state R-DEPTH 0<> and if
      \ A malformed second head may still be accepted after the first body;
      \ ordinary character data closes that head before being visible.
      state R-INNER HEAD-ID <> if
         state text emit R-FORMAT-TEXT
         text false construct stream-event text emit execute exit
      then
   then
   text R-WHITE-END {: first:n :}
   first text STR:LEN = if
      state R-DEPTH 0<> if text false construct stream-event text emit execute then exit
   then
   state R-DEPTH 0<> first 0<> and if
      text 0 first STR:SLICE false construct stream-event text emit execute
   then
   state R-FRAMED? if exit then
   state R-INNER HEAD-ID = if state P-ID emit R-AUTO then
   state P-ID emit R-IMPLIED
   state emit R-FORMAT
   text first text STR:LEN S-SLICE false construct stream-event text emit execute ;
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
         spelling id state STREAM-STATE-ALLOCATOR @ R-KEY {: name:str owned:bool :}
         [: state name id emit R-END ;] [: owned if state STREAM-STATE-ALLOCATOR @ name STR:DATA ALLOC:FREE then ;] finally
      ENDOF
      text OF {: value:str raw:bool :} state value raw emit R-TEXT ENDOF
   ;MATCH ;
: R-FREE-BLOCK ( ^stream-state ^VEC:vector<stream-mark> -- ) {: state:^ block:^ :}
   block NULL-PTR = if exit then
   BLOCK 0 do block i VEC:AT {: mark:^ :}
      mark STREAM-MARK-OWNED @ if state STREAM-STATE-ALLOCATOR @ mark STREAM-MARK-NAME @ STR:DATA ALLOC:FREE then
   loop block VEC:DELETE ;
: R-RELEASE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-NAMES @ dup NULL-PTR <> if BYTE-VIEW state STREAM-STATE-ALLOCATOR @ swap ALLOC:FREE else drop then
   state STREAM-STATE-BORROWED-NAMES @ dup NULL-PTR <> if BYTE-VIEW state STREAM-STATE-ALLOCATOR @ swap ALLOC:FREE else drop then
   state STREAM-STATE-FRAMES @ dup NULL-PTR <> if {: frames:^ :}
      frames VEC:COUNT 0 ?do frames i VEC:AT {: f:^ :}
         f STREAM-FRAME-OWNED @ if state STREAM-STATE-ALLOCATOR @ f STREAM-FRAME-NAME @ STR:DATA ALLOC:FREE then
      loop frames VEC:DELETE
   else drop then
   state STREAM-STATE-MARKS @ dup NULL-PTR <> if {: marks:^ :}
      marks VEC:COUNT 0 ?do state marks i VEC:AT @ R-FREE-BLOCK loop marks VEC:DELETE
   else drop then
   state STREAM-STATE-MINE @ VEC:DELETE state STREAM-STATE-THEIRS @ VEC:DELETE state STREAM-STATE-STANDING @ VEC:DELETE
   state STREAM-STATE-KNOWN @ VEC:DELETE state STREAM-STATE-RANKS @ VEC:DELETE
   state R-RETIRE state STREAM-STATE-RETIRED @ VEC:DELETE ;
: R-ENDS-ALL ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   begin state R-ENDING? while state emit R-ENDS repeat ;
: R-NEW ( str ^stream-state -- ) {: source:str state:^ :}
   source state STREAM-STATE-SOURCE !
   UNCHANGED state STREAM-STATE-CHANGED ! UNCHANGED state STREAM-STATE-SHOWED ! ;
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
\ html/recovery.bin are applied. Consumers may process the pairs
\ with a stack, never a document tree. Empty tags emit only a start event.
: READ ( str [ &stream-event -- ] -- ) ['] R-READ ARENA:WITH ;

private
STRUCTURE stream-queued DERIVE addr
   FIELD event stream-event
   FIELD depth n
   FIELD tag-id n
   FIELD noted n
;STRUCTURE
public
\ queue holds the events of the token at hand: own, or in a copy, until its
\ first fill or SEEK, the queue its original reads.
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
   FIELD offset n
   FIELD serial n
   FIELD ended bool
;STRUCTURE
private
\ The byte a start tag begins at, of its name and what it holds after it.
: Q-TAG-AT ( ^reader str str -- n ) {: c:^ name:str attrs:str :}
   attrs STR:DATA PTR>N c READER-SOURCE @ STR:DATA PTR>N - name STR:LEN - 1- ;
\ What noted says of an end, with the byte after that of the left mark's tag
\ in place of LEAVES.
: Q-NOTED ( ^reader -- n ) {: c:^ :}
   c READER-STATE @ {: state:^ :} state STREAM-STATE-NOTED @ {: noted:n :}
   noted LEAVES and 0= if noted exit then
   state state STREAM-STATE-LAST @ M-AT {: mark:^ :}
   c mark STREAM-MARK-NAME @ mark STREAM-MARK-ATTRS @ Q-TAG-AT 1+ LEAVES * noted SHOWS and + ;
: Q-ADD ( ^reader stream-event n n n -- ) {: c:^ event:stream-event depth:n id:n noted:n :}
   1 c READER-STATE @ STREAM-STATE-EVENTS +!
   event depth id noted STREAM-QUEUED-MAKE c READER-QUEUE @ VEC:PUSH ! ;
: Q-EVENT ( ^reader stream-event -- ) {: c:^ event:stream-event :}
   c READER-STATE @ {: state:^ :}
   state R-DEPTH state STREAM-STATE-TOLD-COUNT @ + {: depth:n :}
   state STREAM-STATE-EVENT-TAG @ {: id:n :}
   event MATCH stream-event
      start OF {: name:str attrs:str empty:bool :}
         c name attrs empty construct stream-event start
         depth empty 0= if 1- then id state STREAM-STATE-NOTED @ Q-ADD ENDOF
      end OF {: name:str :} c name construct stream-event end depth 1- id c Q-NOTED Q-ADD ENDOF
      text OF {: value:str raw:bool :} c value raw construct stream-event text depth 0 0 Q-ADD ENDOF
   ;MATCH ;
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
   c READER-OWN @ dup NULL-PTR <> if VEC:DELETE else drop then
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
   1 c READER-OFFSET +! 1 c READER-SERIAL +! true ;
private
: Q-CURRENT ( ^reader -- ^stream-queued ) {: c:^ :}
   c READER-QUEUE @ c READER-OFFSET @ 1- VEC:AT ;
public
\ Current event, its element-relative depth (text is one level deeper),
\ and its stable ordinal among this source's normalized events. Valid from a
\ NEXT that answered true until the next NEXT or SEEK.
: EVENT ( ^reader -- stream-event ) Q-CURRENT STREAM-QUEUED-EVENT @ ;
: DEPTH ( ^reader -- n ) Q-CURRENT STREAM-QUEUED-DEPTH @ ;
: EVENT-TAG-ID ( ^reader -- n ) Q-CURRENT STREAM-QUEUED-TAG-ID @ ;
: SERIAL ( ^reader -- n ) READER-SERIAL @ ;
\ A start's byte offset, repair phase, discarded root tags and the events before
\ it, in the order RESUME-WITH takes them. At an element's end, the place SEEK
\ passes the element to: the token that ends it, an end tag, a start tag that
\ implies the end, or the source's end. The phase then also says, for SEEK, what
\ the element did to the formatting elements round it: 4 more that it must be
\ read through; else 8 more that it was the first to tell those open round it,
\ and 16 times a byte's offset and one more that the tag there began one in it
\ which goes on behind it. A text, and a start the page does not write there, is
\ E-STR-BOUNDS.
: SITE ( ^reader -- n n n n ) {: c:^ :}
   c EVENT MATCH stream-event
      start OF {: name:str attrs:str empty:bool :}
         \ What a written start holds after its name ends in `>`.
         attrs STR:LEN 0= c Q-CURRENT STREAM-QUEUED-NOTED @ 0<> or if E-STR-BOUNDS throw then
         c name attrs Q-TAG-AT
         c READER-STATE @ STREAM-STATE-PHASE @ c READER-STATE @ STREAM-STATE-DISCARDED @ c READER-SERIAL @ 1- ENDOF
      end OF drop c READER-TOKEN @
         c READER-TOKEN-PHASE @ c Q-CURRENT STREAM-QUEUED-NOTED @ +
         c READER-TOKEN-DISCARDED @ c READER-SERIAL @ 1- ENDOF
      text OF 2drop E-STR-BOUNDS throw ENDOF
   ;MATCH ;
private
\ The reader goes on at a place SITE answered, with the elements open now.
: Q-PLACE ( ^reader n n n n -- ) {: c:^ pos:n phase:n discarded:n before:n :}
   c Q-EMPTY pos c READER-POSITION ! before c READER-SERIAL !
   c READER-STATE @ {: state:^ :} 1 state STREAM-STATE-EVENTS +!
   phase state STREAM-STATE-PHASE ! discarded state STREAM-STATE-DISCARDED ! ;
\ Begins the formatting element whose tag is at the byte. None before it that it
\ would end is open, for SITE has such an element read through.
: Q-LEFT ( ^reader n -- ) {: c:^ at:n :}
   c READER-SOURCE @ at S-START 2drop drop {: name:str attrs:str :}
   c READER-STATE @ {: state:^ :} state R-REBUILD state name R-ID attrs M-START ;
: Q-READ-TO ( ^reader n -- ) {: c:^ before:n :}
   begin c READER-SERIAL @ before < if c NEXT else false then while repeat ;
public
\ The reader, at an element's start, passes what the element holds: the next
\ event is its end, whose SITE a reader of the same source has answered. What
\ the element's own token opened in it, as a tag that implies it does, is
\ closed untold. An element is read through where SITE's numbers do not hold what
\ it did to the formatting elements round it.
: SEEK ( ^reader n n n n -- ) {: c:^ pos:n phase:n discarded:n before:n :}
   phase READ-THROUGH and 0<> if c before Q-READ-TO exit then
   c READER-STATE @ {: state:^ :}
   state c DEPTH 1+ [: drop ;] R-UNTIL
   state R-TOP STREAM-FRAME-IDENT @ R-KIND RAW <> if state [: drop ;] R-SHUT then
   c pos phase 3 and discarded before Q-PLACE
   phase LEAVES / dup 0<> if c swap 1- Q-LEFT else drop then
   phase SHOWS >= if state R-SHOW then ;
\ Known canonical names and source-backed bytes do not need retaining.
: STABLE-NAME? ( ^reader str -- bool ) {: c:^ name:str :}
   name R-ID 0<> if true exit then
   c READER-SOURCE @ {: source:str :}
   name STR:DATA PTR>N source STR:DATA PTR>N - {: offset:n :}
   offset 0< 0= offset name STR:LEN + source STR:LEN <= and ;
private
\ An element open where a reader resumes; its own attributes are not known.
: Q-OPEN ( ^stream-state str n -- ) {: state:^ name:str id:n :}
   id R-KIND FORMATTING = if state id s" " [: drop ;] R-FORMATTING state [: drop ;] R-TELL exit then
   state id [: drop ;] R-MAKE-WAY state id R-ROOM
   state name id false s" " false [: drop ;] R-OPEN ;
: Q-RESUME ( ^reader n n n n n [ n -- str ] -- ^reader ) {: c:^ pos:n phase:n discarded:n before:n parents:n names :}
   c pos phase discarded before Q-PLACE c READER-STATE @ {: state:^ :}
   parents 0 ?do
      i names execute {: name:str :}
      state name name R-ID Q-OPEN
   loop c ;
public
\ Resume at an exact lexical start from SITE. `names` supplies its canonical
\ ancestors, 0 through parents-1 (borrowed until the cursor closes). A formatting
\ element that goes on there without being open round it is not among them, so
\ the texts after it lack it.
: RESUME-WITH ( str n n n n n [ n -- str ] ^ALLOC:allocator -- ^reader ) {: source:str pos:n phase:n discarded:n before:n parents:n names al:^ :}
   source al OPEN-WITH {: c:^ :}
   c [: pos phase discarded before parents names Q-RESUME ;] catch {: fault:n :}
   fault 0<> if drop c CLOSE fault throw then ;

: RESUME ( str n n n n n [ n -- str ] -- ^reader ) HEAP:ALLOCATOR RESUME-WITH ;

private
: Q-COPY-COUNTS ( ^stream-state ^stream-state -- ) {: from:^ dest:^ :}
   from STREAM-STATE-CLOCK @ dest STREAM-STATE-CLOCK !
   from STREAM-STATE-CHANGED @ dest STREAM-STATE-CHANGED !
   from STREAM-STATE-SHOWED @ dest STREAM-STATE-SHOWED !
   from STREAM-STATE-WAITING @ dest STREAM-STATE-WAITING !
   from STREAM-STATE-WAITS-AT @ dest STREAM-STATE-WAITS-AT !
   from STREAM-STATE-WAITS-AFTER @ dest STREAM-STATE-WAITS-AFTER !
   from STREAM-STATE-CELL @ dest STREAM-STATE-CELL ! from STREAM-STATE-EVENTS @ dest STREAM-STATE-EVENTS ! ;
: Q-COPY-TAGS ( ^VEC:vector<n> ^VEC:vector<n> -- ) {: from:^ dest:^ :}
   R-COUNT 0 ?do from i VEC:AT @ dest i VEC:AT ! loop ;
\ The copy's hash tables are its original's, and double only once the copy's own
\ marks outnumber those.
: Q-COPY-TABLES ( ^stream-state ^stream-state -- ) {: from:^ dest:^ :}
   dest from STREAM-STATE-MARKS @ VEC:COUNT M-VECTORS
   from STREAM-STATE-SECRET0 @ dest STREAM-STATE-SECRET0 !
   from STREAM-STATE-SECRET1 @ dest STREAM-STATE-SECRET1 !
   from STREAM-STATE-BUCKETS @ dest STREAM-STATE-BUCKETS !
   from STREAM-STATE-FULL @ from M-SLOTS 2 * max dest STREAM-STATE-FULL !
   from STREAM-STATE-TOP @ 0<> if from STREAM-STATE-STANDING @ dest STREAM-STATE-STANDING @ Q-COPY-TAGS then ;
: Q-COPY-MARKS ( ^stream-state ^stream-state -- ) {: from:^ dest:^ :}
   from dest Q-COPY-COUNTS
   from STREAM-STATE-MARKS @ NULL-PTR = if exit then
   from dest Q-COPY-TABLES
   from STREAM-STATE-SPARE @ dest STREAM-STATE-SPARE ! from STREAM-STATE-TOP @ dest STREAM-STATE-TOP !
   from STREAM-STATE-SEEN @ dest STREAM-STATE-SEEN ! from STREAM-STATE-BASE @ dest STREAM-STATE-BASE !
   from STREAM-STATE-LAST @ dest STREAM-STATE-LAST ! from STREAM-STATE-INLINE @ dest STREAM-STATE-INLINE !
   from STREAM-STATE-FRESH @ dest STREAM-STATE-FRESH !
   from STREAM-STATE-FRESH-FROM @ dest STREAM-STATE-FRESH-FROM !
   from STREAM-STATE-TOLD @ dest STREAM-STATE-TOLD !
   from STREAM-STATE-TOLD-COUNT @ dest STREAM-STATE-TOLD-COUNT ! ;
: Q-COPY ( ^reader ^reader -- ^reader ) {: old:^ new:^ :}
   old READER-POSITION @ new READER-POSITION !
   old READER-SERIAL @ new READER-SERIAL ! old READER-ENDED @ new READER-ENDED !
   old READER-TOKEN @ new READER-TOKEN !
   old READER-TOKEN-PHASE @ new READER-TOKEN-PHASE ! old READER-TOKEN-DISCARDED @ new READER-TOKEN-DISCARDED !
   old READER-STATE @ {: from:^ :} new READER-STATE @ {: dest:^ :}
   from STREAM-STATE-PHASE @ dest STREAM-STATE-PHASE !
   from STREAM-STATE-DISCARDED @ dest STREAM-STATE-DISCARDED !
   from STREAM-STATE-ENDING @ dest STREAM-STATE-ENDING !
   from dest Q-COPY-MARKS
   from dest STREAM-STATE-PARENT ! from R-DEPTH dest STREAM-STATE-PREFIX !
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
