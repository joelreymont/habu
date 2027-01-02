\ html-stream.f - an HTML page read as events, package HTML-STREAM, with no
\ tree and no libxml2. SOURCE settles a page's encoding and gives its text in
\ UTF-8; NEXT steps a cursor over that text to each element's start, each text
\ and each element's end, in document order: the elements HTML:OPEN's tree has,
\ those the page leaves out or unclosed included. SCAN gives the tags and texts
\ as the page writes them.
\ EVENTS. A cursor's names are in lower case, SCAN's as written. A start's
\ attributes are raw: ATTR finds one and TEXT reads its character references.
\ An element whose start is marked empty has no end event. A text marked raw,
\ such as a script's or a style's, has no references to read.
\ WHERE OPEN DIFFERS. CR and CR LF stay as written, a boolean attribute without
\ a value is empty, a frameset's own text and the text after it are dropped, a
\ tag the page ends in gives no event, and neither a name's length nor the open
\ elements are limited.
\ STORAGE CLASS. CALLER-OWNED: the caller keeps the text whole while a cursor
\ reads it and closes each cursor, which holds its open elements and the events
\ of one tag or text at most. The tables are only read after load.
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
require src/lib/vector.f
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
STRUCTURE stream-frame DERIVE addr
   FIELD name str
   FIELD owned bool
   FIELD ident n
   FIELD previous n
   FIELD prior-rank n
;STRUCTURE
\ phase is how far the page has come: 0 nothing, 1 a head, 2 a frameset and no
\ body, 3 a body. ending counts the open elements that an end tag, or the
\ source's end, ends and whose ends are still to be told: one at a time, so a
\ cursor copied between two of them reads only those it asks for.
STRUCTURE stream-state DERIVE addr
   FIELD allocator ^ALLOC:allocator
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
;STRUCTURE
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
: R-ROOM ( ^stream-state n -- ) {: state:^ id:n :}
   id 0= if state STREAM-STATE-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM then
   state STREAM-STATE-FRAMES @ state R-LOCAL 1+ VEC:RESERVE-N
   state STREAM-STATE-RETIRED @ dup NULL-PTR <> if
      dup VEC:COUNT state R-LOCAL + 2 + VEC:RESERVE-N else drop then ;
: R-GIVE ( ^stream-state str -- ) {: state:^ name:str :}
   state STREAM-STATE-RETIRED @ dup NULL-PTR = if drop state STREAM-STATE-ALLOCATOR @ name STR:DATA ALLOC:FREE else name swap VEC:PUSH ! then ;
: R-RETIRE ( ^stream-state -- ) {: state:^ :}
   state STREAM-STATE-RETIRED @ dup NULL-PTR = if drop exit then {: retired:^ :}
   retired VEC:COUNT 0 ?do state STREAM-STATE-ALLOCATOR @ retired i VEC:AT @ STR:DATA ALLOC:FREE loop
   retired 0 VEC:RESIZE ;
: R-PUSH ( ^stream-state str bool n -- ) {: state:^ name:str owned:bool id:n :}
   state name id R-FOUND {: prev:n :}
   state id R-RANK R-RANK-AT @ {: prior:n :}
   name owned id prev prior STREAM-FRAME-MAKE state STREAM-STATE-FRAMES @ VEC:PUSH !
   id 0<> if state R-DEPTH state id R-KNOWN ! else state R-DEPTH state STREAM-STATE-NAMES @ name MAP:SET then
   state R-DEPTH state id R-RANK R-RANK-AT ! ;
: R-POP ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   state R-TOP @ STREAM-FRAME-UNMAKE {: name:str owned:bool id:n prev:n prior:n :}
   id 0= state R-LOCAL 0= and if
      \ A borrowed name's remaining occurrence (including none) is remembered
      \ in the fork only. Repeated closes need not retraverse its parent.
      state STREAM-STATE-BORROWED-NAMES state STREAM-STATE-ALLOCATOR @ MAP:ROOM
   then
   name construct stream-event end emit execute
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
: R-END ( ^stream-state str n -- ) {: state:^ name:str id:n :}
   state name id R-FOUND {: count:n :}
   count 0= if exit then
   8 id R-RANK 1+ ?do
      state i R-RANK-AT @ count > if unloop exit then
   loop
   state R-DEPTH count - 1+ state STREAM-STATE-ENDING ! ;
: R-ENDING? ( ^stream-state -- bool ) STREAM-STATE-ENDING @ 0<> ;
\ Tells the next of the ends an end tag or the source's end brings.
: R-ENDS ( ^stream-state [ &stream-event -- ] -- ) {: state:^ emit :}
   -1 state STREAM-STATE-ENDING +! state emit R-POP ;
: R-AUTO ( ^stream-state n [ &stream-event -- ] -- ) {: state:^ id:n emit :}
   begin state R-DEPTH 0<> if state R-TOP STREAM-FRAME-IDENT @ id R-CLOSE? else false then while
      state emit R-POP
   repeat ;
: R-OPEN ( ^stream-state str n bool str bool [ &stream-event -- ] -- )
   {: state:^ name:str id:n owned:bool attrs:str empty:bool emit :}
   name s" head" STR:= if state STREAM-STATE-PHASE @ 1 max state STREAM-STATE-PHASE ! then
   name s" frameset" STR:= if state STREAM-STATE-PHASE @ 2 max state STREAM-STATE-PHASE ! then
   name s" body" STR:= if state STREAM-STATE-PHASE @ 3 max state STREAM-STATE-PHASE ! then
   empty if
      [: name attrs true construct stream-event start emit execute ;]
      [: owned if state name R-GIVE then ;] finally exit
   then
   state name owned id R-PUSH
   name attrs false construct stream-event start emit execute ;
: R-IMPLY ( ^stream-state str [ &stream-event -- ] -- ) {: state:^ name:str emit :}
   state name R-ID R-ROOM state name name R-ID false s" " false emit R-OPEN ;
: R-HEAD? ( str -- bool ) {: s:str :}
   s s" script" STR:= s s" style" STR:= or s s" meta" STR:= or s s" link" STR:= or s s" title" STR:= or s s" base" STR:= or ;
: R-FRAMESET? ( str -- bool ) {: s:str :}
   s s" noframes" STR:= s s" frame" STR:= or s s" frameset" STR:= or ;
: R-IMPLIED ( ^stream-state str [ &stream-event -- ] -- ) {: state:^ name:str emit :}
   name s" html" STR:= if exit then
   state R-DEPTH 0= if state s" html" emit R-IMPLY then
   name s" head" STR:= name s" body" STR:= or if exit then
   state R-DEPTH 1 <= name R-HEAD? and if
      state STREAM-STATE-PHASE @ 1 < if state s" head" emit R-IMPLY then exit
   then
   name R-FRAMESET? state STREAM-STATE-PHASE @ 3 >= or if exit then
   state s" head" R-LIVE state s" body" R-LIVE or 0<> if exit then
   state s" body" emit R-IMPLY ;
 : R-START ( ^stream-state str str bool [ &stream-event -- ] -- ) {: state:^ spelling:str attrs:str slash:bool emit :}
   spelling R-ID {: id:n :} id 0<> if id R-NAME else spelling then {: tag:str :}
   state id emit R-AUTO state tag emit R-IMPLIED
   tag s" html" STR:= state R-DEPTH 0<> and
   tag s" head" STR:= state R-DEPTH 1 <> and or
   tag s" body" STR:= state s" body" R-LIVE 0<> and or if
      \ Misplaced html/head/body tags are discarded: one count pairs their
      \ later end tags, and a self-closing one still closes the current
      \ active element.
      1 state STREAM-STATE-DISCARDED +!
      slash state R-DEPTH 0<> and if state emit R-POP then exit
   then
   state id R-ROOM spelling id state STREAM-STATE-ALLOCATOR @ R-KEY {: name:str owned:bool :}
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
   state R-TOP STREAM-FRAME-NAME @ {: top:str :} top s" frameset" STR:= top s" html" STR:= or ;
: R-TEXT ( ^stream-state str bool [ &stream-event -- ] -- ) {: state:^ text:str raw:bool emit :}
   \ Raw and RCDATA parsing emits character data directly. In particular
   \ a script following an explicit head must never imply a body inside it.
   raw state R-DEPTH 0<> if state R-TOP STREAM-FRAME-NAME @ S-RCDATA? or then if
      text raw construct stream-event text emit execute exit
   then
   \ Once a body has been entered, ordinary character data cannot insert
   \ another body. Avoid decoding merely to classify such content.
   state STREAM-STATE-PHASE @ 3 >= state R-DEPTH 0<> and if
      \ A malformed second head may still be accepted after the first body;
      \ ordinary character data closes that head before being visible.
      state R-TOP STREAM-FRAME-NAME @ s" head" STR:= 0= if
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
   state R-DEPTH 0<> if state R-TOP STREAM-FRAME-NAME @ s" head" STR:= if state s" p" R-ID emit R-AUTO then then
   state s" p" emit R-IMPLIED
   text first text STR:LEN S-SLICE false construct stream-event text emit execute ;
: R-EVENT ( ^stream-state stream-event [ &stream-event -- ] -- ) {: state:^ event:stream-event emit :}
   event MATCH stream-event
      start OF {: name:str attrs:str slash:bool :} state name attrs slash emit R-START ENDOF
      end OF {: spelling:str :}
         state STREAM-STATE-DISCARDED @ 0<> if
            spelling s" html" STR:=CI spelling s" head" STR:=CI or spelling s" body" STR:=CI or if
               -1 state STREAM-STATE-DISCARDED +! exit
            then
         then
         spelling R-ID {: id:n :} spelling id state STREAM-STATE-ALLOCATOR @ R-KEY {: name:str owned:bool :}
         [: state name id R-END ;] [: owned if state STREAM-STATE-ALLOCATOR @ name STR:DATA ALLOC:FREE then ;] finally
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
   state STREAM-STATE-KNOWN @ dup NULL-PTR <> if VEC:DELETE else drop then
   state STREAM-STATE-RANKS @ dup NULL-PTR <> if VEC:DELETE else drop then
   state R-RETIRE state STREAM-STATE-RETIRED @ dup NULL-PTR <> if VEC:DELETE else drop then ;
: R-READ ( str [ &stream-event -- ] ^ARENA:arena -- ) {: source:str emit arena:^ :}
   arena ARENA:ALLOCATOR [type] stream-state ALLOC:NEW {: state:^ :}
   HEAP:ALLOCATOR state STREAM-STATE-ALLOCATOR !
   [: HEAP:ALLOCATOR 0 [type] stream-frame VEC:NEW state STREAM-STATE-FRAMES !
      HEAP:ALLOCATOR R-COUNT >U32 [type] n VEC:NEW state STREAM-STATE-KNOWN !
   HEAP:ALLOCATOR 8 [type] n VEC:NEW state STREAM-STATE-RANKS !
      source [: state swap emit R-EVENT begin state R-ENDING? while state emit R-ENDS repeat ;] SCAN
      state 0 emit R-UNTIL ;]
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
: Q-ADD ( ^reader stream-event n n -- ) {: c:^ event:stream-event depth:n id:n :}
   event depth id STREAM-QUEUED-MAKE c READER-QUEUE @ VEC:PUSH ! ;
: Q-EVENT ( ^reader stream-event -- ) {: c:^ event:stream-event :}
   c READER-STATE @ {: state:^ :} state R-DEPTH {: depth:n :}
   event MATCH stream-event
      start OF {: name:str attrs:str empty:bool :}
         c name attrs empty construct stream-event start depth empty 0= if 1- then
         empty if name R-ID else state R-TOP STREAM-FRAME-IDENT @ then Q-ADD ENDOF
      end OF {: name:str :} c name construct stream-event end depth 1- state R-TOP STREAM-FRAME-IDENT @ Q-ADD ENDOF
      text OF {: value:str raw:bool :} c value raw construct stream-event text depth 0 Q-ADD ENDOF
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
   state R-TOP STREAM-FRAME-NAME @ s" head" STR:= 0= if p exit then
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
         state R-DEPTH state STREAM-STATE-ENDING ! true c READER-ENDED !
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
   state c READER-STATE ! al state STREAM-STATE-ALLOCATOR !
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
\ implies the end, or the source's end. A text, and a start the page does not
\ write, is E-STR-BOUNDS.
: SITE ( ^reader -- n n n n ) {: c:^ :}
   c EVENT MATCH stream-event
      start OF {: name:str attrs:str empty:bool :}
         \ What a written start holds after its name ends in `>`.
         attrs STR:LEN 0= if E-STR-BOUNDS throw then
         attrs STR:DATA PTR>N c READER-SOURCE @ STR:DATA PTR>N - name STR:LEN - 1-
         c READER-STATE @ STREAM-STATE-PHASE @ c READER-STATE @ STREAM-STATE-DISCARDED @ c READER-SERIAL @ 1- ENDOF
      end OF drop c READER-TOKEN @ c READER-TOKEN-PHASE @ c READER-TOKEN-DISCARDED @ c READER-SERIAL @ 1- ENDOF
      text OF 2drop E-STR-BOUNDS throw ENDOF
   ;MATCH ;
private
\ The reader goes on at a place SITE answered, with the elements open now.
: Q-PLACE ( ^reader n n n n -- ) {: c:^ pos:n phase:n discarded:n before:n :}
   c Q-EMPTY pos c READER-POSITION ! before c READER-SERIAL !
   c READER-STATE @ {: state:^ :}
   phase state STREAM-STATE-PHASE ! discarded state STREAM-STATE-DISCARDED ! ;
public
\ The reader, at an element's start, passes what the element holds: the next
\ event is its end, whose SITE a reader of the same source has answered. What
\ the element's own token opened in it, as a tag that implies it does, is
\ closed untold.
: SEEK ( ^reader n n n n -- ) {: c:^ pos:n phase:n discarded:n before:n :}
   c READER-STATE @ c DEPTH 1+ [: drop ;] R-UNTIL
   c pos phase discarded before Q-PLACE ;
\ Known canonical names and source-backed bytes do not need retaining.
: STABLE-NAME? ( ^reader str -- bool ) {: c:^ name:str :}
   name R-ID 0<> if true exit then
   c READER-SOURCE @ {: source:str :}
   name STR:DATA PTR>N source STR:DATA PTR>N - {: offset:n :}
   offset 0< 0= offset name STR:LEN + source STR:LEN <= and ;
private
: Q-RESUME ( ^reader n n n n n [ n -- str ] -- ^reader ) {: c:^ pos:n phase:n discarded:n before:n parents:n names :}
   c pos phase discarded before Q-PLACE c READER-STATE @ {: state:^ :}
   parents 0 ?do
      i names execute {: name:str :}
      name R-ID {: id:n :} state id R-ROOM state name false id R-PUSH
   loop c ;
public
\ Resume at an exact lexical start from SITE. `names` supplies its canonical
\ ancestors, 0 through parents-1 (borrowed until the cursor closes).
: RESUME-WITH ( str n n n n n [ n -- str ] ^ALLOC:allocator -- ^reader ) {: source:str pos:n phase:n discarded:n before:n parents:n names al:^ :}
   source al OPEN-WITH {: c:^ :}
   c [: pos phase discarded before parents names Q-RESUME ;] catch {: fault:n :}
   fault 0<> if drop c CLOSE fault throw then ;

: RESUME ( str n n n n n [ n -- str ] -- ^reader ) HEAP:ALLOCATOR RESUME-WITH ;

private
: Q-COPY ( ^reader ^reader -- ^reader ) {: old:^ new:^ :}
   old READER-POSITION @ new READER-POSITION !
   old READER-SERIAL @ new READER-SERIAL ! old READER-ENDED @ new READER-ENDED !
   old READER-TOKEN @ new READER-TOKEN !
   old READER-TOKEN-PHASE @ new READER-TOKEN-PHASE ! old READER-TOKEN-DISCARDED @ new READER-TOKEN-DISCARDED !
   old READER-STATE @ {: from:^ :} new READER-STATE @ {: dest:^ :}
   from STREAM-STATE-PHASE @ dest STREAM-STATE-PHASE !
   from STREAM-STATE-DISCARDED @ dest STREAM-STATE-DISCARDED !
   from STREAM-STATE-ENDING @ dest STREAM-STATE-ENDING !
   from dest STREAM-STATE-PARENT ! from R-DEPTH dest STREAM-STATE-PREFIX !
   R-COUNT 0 ?do from i R-KNOWN @ dest i R-KNOWN ! loop
   8 0 ?do from i R-RANK-AT @ dest i R-RANK-AT ! loop
   old READER-QUEUE @ new READER-QUEUE ! old READER-OFFSET @ new READER-OFFSET !
   new ;

public
\ A look-ahead cursor, including the current event. The original must remain
\ untouched and open until this copy is closed: the copy reads its queued events
\ and its open elements. The copy may independently go forward and close.
: LOOK ( ^reader -- ^reader ) {: old:^ :}
   old READER-SOURCE @ old ALLOCATOR OPEN-WITH {: new:^ :} old new Q-COPY ;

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
