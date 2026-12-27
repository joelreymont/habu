\ excerpt.f - a tool's result given in parts: the part of a JSON object a
\ reply has room for, and the descriptor of a tool whose replies come so.
\
\ A part is the object with what stands before one place left out and what
\ stands from a later place on not reached. The walk goes over the object item
\ by item, a member or an element, in two phases, never back: SEEKING follows
\ a pointer to the first place, then every item is given until one has no
\ room. An item with none is divided, the walk going on inside it, when it is
\ longer than half the limit or nothing has been given yet; any other waits
\ whole for the next part. A container is written open only with the first item
\ given in it, so a part shows none emptied by the cut. An object's scalars
\ before the first place are repeated while they leave half the limit.
\ STORAGE CLASS. CALLER-OWNED: the caller owns the value's text, the pointer
\ and the writer; a walk's record and vectors live in scopes of its own,
\ released on return or throw. A descriptor lives in its caller's arena.

require src/lib/arena.f
require src/lib/memory.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/adt/option.f
require src/lib/fmt.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/copy.f
require src/lib/json/pointer.f
require src/lib/json/value.f

package MCP
private
package EXCERPT
private

\ A container open at the walk's item: the name it is written after, empty in
\ an array; the path's length before it; how many of its items are passed.
STRUCTURE level DERIVE addr
   FIELD name str
   FIELD object bool
   FIELD before n
   FIELD index n
;STRUCTURE

\ levels are the open containers, the first shown of them written; path is
\ the pointer to the last one, or, once cut, to the item with no room; token is
\ the pointer's next token, decoded, rest the pointer after it; given, whether
\ the part holds more than what it repeats.
STRUCTURE walk DERIVE addr
   FIELD writer ^JSON:writer
   FIELD limit n
   FIELD levels ^VEC:vector<level>
   FIELD path ^VEC:vector<u8>
   FIELD token ^VEC:vector<u8>
   FIELD rest str
   FIELD shown n
   FIELD seeking bool
   FIELD given bool
   FIELD cut bool
;STRUCTURE

: INNERMOST ( ^walk -- ^level ) {: w:^ :}
   w WALK-LEVELS @ {: v:^ :}
   v v VEC:COUNT 1- VEC:AT ;

\ Bytes appended to the path as a reference token's, ~ as ~0 and / as ~1.
: TOKEN+ ( str ^VEC:vector<u8> -- ) {: s:str path:^ :}
   s STR:LEN 0 ?do
      s STR:DATA i + 1 >str {: one:str :}
      one s" ~" STR:= if s" ~0" else one s" /" STR:= if s" ~1" else one then then
      path VEC:APPEND
   loop ;

\ The path led on to the last open container's item of that name.
: PATH+ ( str ^walk -- ) {: name:str w:^ :}
   w WALK-PATH @ {: path:^ :}
   s" /" path VEC:APPEND
   w INNERMOST LEVEL-OBJECT @ 0= if
      w INNERMOST LEVEL-INDEX @ FMT:INT$ path VEC:APPEND exit
   then
   name JSON:WRITTEN [: path TOKEN+ ;] JSON:WITH-STRING ;

\ A comma where one is due and an item's name.
: NAME+ ( str ^walk -- ) {: name:str w:^ :}
   w WALK-WRITER @ JSON:WRITE-COMMA
   name STR:LEN 0<> if name JSON:WRITE-RAW s" :" JSON:WRITE-RAW then drop ;

: NAME-SIZE ( str -- n ) STR:LEN dup 0<> if 1+ then ;

\ The open containers not written yet, each after its name.
: SHOW ( ^walk -- ) {: w:^ :}
   w WALK-LEVELS @ {: v:^ :}
   v VEC:COUNT w WALK-SHOWN @ ?do
      v i VEC:AT {: l:^ :}
      l LEVEL-NAME @ w NAME+
      w WALK-WRITER @ l LEVEL-OBJECT @
      if JSON:WRITE-OBJECT-START else JSON:WRITE-ARRAY-START then drop
   loop
   v VEC:COUNT w WALK-SHOWN ! ;

\ The bytes SHOW would write.
: UNSHOWN ( ^walk -- n ) {: w:^ :}
   w WALK-LEVELS @ {: v:^ :}
   0 v VEC:COUNT w WALK-SHOWN @ ?do
      v i VEC:AT LEVEL-NAME @ NAME-SIZE + 2 +
   loop ;

\ The container of that name entered.
: OPENED ( str JSON:value ^walk -- ) {: name:str v w:^ :}
   w WALK-PATH @ VEC:COUNT {: before:n :}
   w WALK-LEVELS @ VEC:COUNT 0<> if name w PATH+ then
   w WALK-LEVELS @ VEC:PUSH {: l:^ :}
   name l LEVEL-NAME !  v JSON:OBJECT? l LEVEL-OBJECT !
   before l LEVEL-BEFORE !  0 l LEVEL-INDEX ! ;

\ The last open container left: its end written where its start was, and the
\ path without it, but for a cut's.
: LEFT ( ^walk -- ) {: w:^ :}
   w WALK-LEVELS @ {: v:^ :}
   v VEC:COUNT 1- {: n:n :}
   n w WALK-SHOWN @ < if
      w WALK-WRITER @ w INNERMOST LEVEL-OBJECT @
      if JSON:WRITE-OBJECT-END else JSON:WRITE-ARRAY-END then drop
      n w WALK-SHOWN !
   then
   w WALK-CUT @ 0= if w WALK-PATH @ w INNERMOST LEVEL-BEFORE @ VEC:RESIZE-N then
   v n VEC:RESIZE-N ;

: GIVE ( str JSON:value ^walk -- ) {: name:str v w:^ :}
   w SHOW  name w NAME+  w WALK-WRITER @ v JSON:TEXT$ JSON:WRITE-RAW drop ;

\ The containers the walk goes into, each a frame on the machine stack.
1000 constant LEVELS-MAX

\ Whether the walk may go on inside a value: a container with an item.
: FILLED? ( JSON:value ^walk -- bool ) {: v w:^ :}
   w WALK-LEVELS @ VEC:COUNT LEVELS-MAX = if false exit then
   v JSON:OBJECT? if false v [: 2drop drop true false ;] JSON:EACH-MEMBER-WHILE exit then
   v JSON:ARRAY? if false v [: 2drop true false ;] JSON:EACH-WHILE exit then
   false ;

: ROOM? ( n ^walk -- bool ) {: size:n w:^ :}
   w WALK-WRITER @ JSON:WRITTEN$ STR:LEN w UNSHOWN + size + 1+  w WALK-LIMIT @ <= ;

: DIVIDED? ( JSON:value n ^walk -- bool ) {: v size:n w:^ :}
   v w FILLED? 0= if false exit then
   size 2 * w WALK-LIMIT @ >  w WALK-GIVEN @ 0=  or ;

\ An item given, divided or left for the next part: whether the walk goes on
\ inside it.
: MET ( str JSON:value ^walk -- bool ) {: name:str v w:^ :}
   name NAME-SIZE v JSON:TEXT$ STR:LEN + {: size:n :}
   size w ROOM? 0= if
      v size w DIVIDED? if true exit then
      w WALK-GIVEN @ if  name w PATH+  true w WALK-CUT !  false exit then
   then
   name v w GIVE  true w WALK-GIVEN !  false ;

\ The next token taken from the pointer.
: NEXT-TOKEN ( ^walk -- ) {: w:^ :}
   w WALK-REST @ w WALK-TOKEN @ JSON:POINTER-STEP drop w WALK-REST ! drop ;

\ Whether the item of that name is the one the pointer's next token names.
: LEADS? ( str ^walk -- bool ) {: name:str w:^ :}
   w WALK-TOKEN @ VEC:BYTES {: token:str :}
   w INNERMOST LEVEL-OBJECT @ if name JSON:WRITTEN token JSON:STRING= exit then
   token w INNERMOST LEVEL-INDEX @ 1+ JSON:POINTER-INDEX?
   swap w INNERMOST LEVEL-INDEX @ = and ;

\ A scalar before the first place, repeated while what is leaves half the
\ limit to what follows.
: REPEATED ( str JSON:value ^walk -- ) {: name:str v w:^ :}
   name NAME-SIZE v JSON:TEXT$ STR:LEN + w WALK-LIMIT @ 2 / + w ROOM?
   if name v w GIVE then ;

\ On the way to the first place: an item before it is left out, but for an
\ object's scalars; the item it is ends the way.
: SOUGHT ( str JSON:value ^walk -- bool ) {: name:str v w:^ :}
   name w LEADS? 0= if
      w INNERMOST LEVEL-OBJECT @  v JSON:OBJECT? v JSON:ARRAY? or 0=  and
      if name v w REPEATED then false exit
   then
   w WALK-REST @ STR:LEN 0= if false w WALK-SEEKING !  name v w MET exit then
   v w FILLED? 0= if E-JSON-POINTER throw then
   w NEXT-TOKEN true ;

\ What becomes of an item: the item, and whether the walk entered it.
: TAKEN ( str JSON:value ^walk -- JSON:value bool ) {: name:str v w:^ :}
   name v w  w WALK-SEEKING @ if SOUGHT else MET then {: inside:bool :}
   inside if name v w OPENED then
   v inside ;

\ The item passed; whether the walk goes on after it.
: PASSED? ( ^walk -- bool ) {: w:^ :}
   w WALK-CUT @ if false exit then
   1 w INNERMOST LEVEL-INDEX +!  true ;

\ Every item of the last open container met, until the cut. It is as deep as
\ the containers divided, at most as the text.
: INSIDE ( JSON:value ^walk -- ) {: v w:^ :}
   v JSON:OBJECT? if
      v [: swap JSON:TEXT$ swap w TAKEN if w RECURSE w LEFT else drop then w PASSED? ;]
      JSON:EACH-MEMBER-WHILE
   else
      v [: s" " swap w TAKEN if w RECURSE w LEFT else drop then w PASSED? ;] JSON:EACH-WHILE
   then
   w WALK-SEEKING @ if E-JSON-POINTER throw then ;

: WALKED ( ^JSON:writer JSON:value str n ^walk ^ARENA:arena -- )
   {: out:^ v from:str limit:n w:^ ar:^ :}
   out w WALK-WRITER !  limit w WALK-LIMIT !
   from w WALK-REST !  from STR:LEN 0<> w WALK-SEEKING !
   ar ARENA:ALLOCATOR 0 [type] level VEC:NEW w WALK-LEVELS !
   ar ARENA:ALLOCATOR VEC:NEW-BYTES w WALK-PATH !
   ar ARENA:ALLOCATOR VEC:NEW-BYTES w WALK-TOKEN !
   w WALK-SEEKING @ if w NEXT-TOKEN then
   s" " v w OPENED
   out JSON:WRITE-OBJECT-START drop  1 w WALK-SHOWN !
   v w INSIDE
   w WALK-CUT @ if out JSON:WRITE-COMMA s" more" w WALK-PATH @ VEC:BYTES JSON:WRITE-FIELD-S drop then
   w LEFT ;

public

\ Writes the object's part from the pointer's place on, empty for its start, within n
\ bytes but for `more`, the ends and a first item too long; no place is E-JSON-POINTER.
: WRITE ( ^JSON:writer JSON:value str n -- )
   [type] walk [: [: WALKED ;] ARENA:WITH ;] MEM:WITH-RECORD ;

private

: WRITE-NAME ( ^JSON:writer JSON:value -- ^JSON:writer )
   swap JSON:WRITE-COMMA swap [: JSON:WRITE-KEY ;] JSON:WITH-STRING ;

\ Whether a schema's member is one a part may break: its list of required
\ members, and oneOf, whose branches may differ in nothing else. A property
\ of either name is no array.
: LOST? ( JSON:value JSON:value -- bool ) {: name item :}
   name s" required" JSON:STRING= name s" oneOf" JSON:STRING= or
   item JSON:ARRAY? and ;

\ A schema copied without its LOST? members, at any depth.
: UNREQUIRED ( JSON:value ^JSON:writer -- ^JSON:writer )
   [: dup s" required" JSON:STRING= swap s" oneOf" JSON:STRING= or ;]
   [: 2dup LOST? if 2drop else -rot WRITE-NAME RECURSE then ;]
   JSON:COPY-EDITED ;

: SCHEMA-COPY ( JSON:value ^JSON:writer bool -- ^JSON:writer )
   if UNREQUIRED else JSON:COPY-VALUE then ;

\ An object schema's properties and one more after them.
: PROPERTIES+ ( ^JSON:writer JSON:value str str bool -- ^JSON:writer )
   {: listed name:str text:str bare:bool :}
   JSON:WRITE-OBJECT-START
   listed [: -rot WRITE-NAME bare SCHEMA-COPY ;] JSON:EACH-MEMBER
   JSON:WRITE-COMMA name text JSON:WRITE-FIELD-RAW JSON:WRITE-OBJECT-END ;

: SCHEMA-MEMBER ( ^JSON:writer JSON:value JSON:value str str bool -- ^JSON:writer )
   {: key item name:str text:str bare:bool :}
   bare key item LOST? and if exit then
   key WRITE-NAME
   key s" properties" JSON:STRING= if item name text bare PROPERTIES+ exit then
   item swap bare SCHEMA-COPY ;

\ An object schema with one more property, without its LOST? members when bare.
: PROPERTY+ ( ^JSON:writer JSON:value str str bool -- ^JSON:writer )
   {: schema name:str text:str bare:bool :}
   JSON:WRITE-OBJECT-START
   schema [: name text bare SCHEMA-MEMBER ;] JSON:EACH-MEMBER
   schema s" properties" JSON:FIND MATCH option
      some OF drop ENDOF
      none OF
         JSON:WRITE-COMMA s" properties" JSON:WRITE-KEY
         s" {}" JSON:WRITTEN name text bare PROPERTIES+
      ENDOF
   ;MATCH
   JSON:WRITE-OBJECT-END ;

: FROM-SCHEMA$ ( -- str )
   S\" {\"type\":\"string\",\"description\":\"Where to read on when a reply came in parts: the more of the last part, with the other arguments as they were. Leave it out to begin.\"}" ;

: MORE-SCHEMA$ ( bool -- str )
   if S\" {\"type\":\"string\",\"description\":\"Only in a reply that is one part of a longer one: call the tool again with the same arguments and from set to this to read on.\"}" exit then
   S\" {\"type\":\"string\",\"description\":\"Only in a reply that is one part of a longer one: read the rest with a tool that only reads, never by calling this one again.\"}" ;

\ An outputSchema that takes a part, a schema of anything but an object as the
\ member data of the object a result then is.
: OUTPUT ( ^JSON:writer JSON:value bool bool -- ^JSON:writer )
   {: schema whole:bool reads:bool :}
   whole if schema s" more" reads MORE-SCHEMA$ true PROPERTY+ exit then
   JSON:WRITE-OBJECT-START s" type" s" object" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" properties" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" more" reads MORE-SCHEMA$ JSON:WRITE-FIELD-RAW JSON:WRITE-COMMA
   s" data" JSON:WRITE-KEY schema swap UNREQUIRED
   JSON:WRITE-OBJECT-END JSON:WRITE-OBJECT-END ;

: DESCRIBED ( ^JSON:writer JSON:value JSON:value bool bool -- ^JSON:writer )
   {: name item whole:bool reads:bool :}
   name WRITE-NAME
   name s" outputSchema" JSON:STRING= if item whole reads OUTPUT exit then
   name s" inputSchema" JSON:STRING= reads and if item s" from" FROM-SCHEMA$ false PROPERTY+ exit then
   item swap JSON:COPY-VALUE ;

public

\ Whether the descriptor calls its tool one that only reads.
: READS? ( JSON:value -- bool )
   s" /annotations/readOnlyHint" JSON:AT MATCH option
      none OF false ENDOF
      some OF dup JSON:BOOL? if JSON:>BOOL else drop false then ENDOF
   ;MATCH ;

\ The descriptor of a tool whose replies come in parts, whole when its
\ outputSchema is of an object: a tool that only reads takes `from`, and
\ every result may hold `more` and lack any other member.
: DESCRIPTOR ( ^JSON:writer JSON:value bool -- )
   {: d whole:bool :}
   d READS? {: reads:bool :}
   JSON:WRITE-OBJECT-START
   d [: whole reads DESCRIBED ;] JSON:EACH-MEMBER
   JSON:WRITE-OBJECT-END drop ;

;package
;package
