\ mcp-part-test.f - results given in parts (MCP:PART-SIZE!), through
\ MCP:ANSWER: a result that has room, one cut between items and inside one,
\ what a part repeats and what it does not, names a pointer escapes, a result
\ that is no object, one that gives a name twice, the parts of one result
\ joined at every limit, each given whole and written in pieces; `from` on a tool that does more than read, no pointer
\ and naming no place, each a tool error; the arguments the body gets; what
\ tools/list shows; ADD-TOOL's rejections; and RESET.
\ Run: bin/hb --load src/lib/net/mcp-part-test.f

require src/lib/error.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/adt/option.f
require src/lib/log.f
require src/lib/test/assert.f
require src/lib/json.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/value.f
require src/lib/net/mcp.f

package MCP-PART-TEST
private

TYPED-VARIABLE ASK ^VEC:vector<u8>
TYPED-VARIABLE REPLY ^VEC:vector<u8>
TYPED-VARIABLE SEEN ^VEC:vector<u8>    \ the arguments the body got
TYPED-VARIABLE ASK-W JSON:writer
TYPED-VARIABLE GIVEN str               \ what the tools answer
variable LIMIT
variable RUNS
variable PIECED                        \ nonzero: the tools write GIVEN, else give it whole
variable ASKS                          \ the times the hook was asked

: KEPT ( str ^VEC:vector<u8> -- ) {: s:str v:^ :} v 0 VEC:RESIZE s v VEC:APPEND ;

: WRITE-GIVEN ( -- )
   GIVEN @ {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + s STR:LEN i - 5 min >str MCP:WRITE 5 +loop ;

: BODY ( str -- )
   SEEN @ KEPT  1 RUNS +!
   PIECED @ 0<> if WRITE-GIVEN else GIVEN @ MCP:RESULT then ;

: BLOCK$ ( -- str ) S\" {\"type\":\"text\",\"text\":\"a\"}" ;

\ GIVEN and one content block.
: BLOCK-BODY ( str -- )
   drop PIECED @ 0= if GIVEN @ S\" [{\"type\":\"text\",\"text\":\"a\"}]" MCP:RESULT-CONTENT exit then
   WRITE-GIVEN
   BLOCK$ {: b:str :}
   b STR:DATA 9 >str MCP:WRITE-CONTENT  b STR:DATA 9 + b STR:LEN 9 - >str MCP:WRITE-CONTENT ;

: TOOL$ ( -- str )
   s\" {\"name\":\"read\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"id\":{\"type\":\"integer\"}},\"required\":[\"id\"],\"additionalProperties\":false},\"outputSchema\":{\"type\":\"object\",\"properties\":{\"id\":{\"type\":\"integer\"},\"required\":{\"type\":\"boolean\"},\"lots\":{\"type\":\"array\",\"items\":{\"type\":\"object\",\"required\":[\"id\"]}}},\"required\":[\"id\",\"lots\"],\"oneOf\":[{\"required\":[\"total\"]},{\"required\":[\"next\"]}]},\"annotations\":{\"readOnlyHint\":true}}" ;

: LIST-TOOL$ ( -- str )
   s\" {\"name\":\"list\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"array\"},\"annotations\":{\"readOnlyHint\":true}}" ;

: SET-TOOL$ ( -- str )
   s\" {\"name\":\"set\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\",\"required\":[\"id\"]},\"annotations\":{\"readOnlyHint\":false}}" ;

: BLOCK-TOOL$ ( -- str )
   s\" {\"name\":\"block\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true}}" ;

: META ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-COMMA s" _meta" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" io.modelcontextprotocol/protocolVersion" s" 2026-07-28" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" io.modelcontextprotocol/clientInfo" s\" {\"name\":\"t\",\"version\":\"1\"}" JSON:WRITE-FIELD-RAW JSON:WRITE-COMMA
   s" io.modelcontextprotocol/clientCapabilities" s" {}" JSON:WRITE-FIELD-RAW
   JSON:WRITE-OBJECT-END ;

\ The reply's member the pointer names, its JSON text.
: SAID$ ( str -- str ) {: at:str :}
   REPLY @ VEC:BYTES JSON:PARSE at JSON:AT MATCH option
      none OF s" none" ENDOF
      some OF JSON:TEXT$ ENDOF
   ;MATCH ;

: SENT ( ^JSON:writer -- )
   META JSON:WRITE-OBJECT-END JSON:WRITE-OBJECT-END JSON:WRITTEN$ s" 1" REPLY @ MCP:ANSWER ;

: ASKED ( str -- ^JSON:writer ) {: method:str :}
   ASK-W ASK @ JSON:OPEN JSON:WRITE-OBJECT-START
   s" jsonrpc" s" 2.0" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" id" 1 JSON:WRITE-FIELD-INT JSON:WRITE-COMMA
   s" method" method JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" params" JSON:WRITE-KEY JSON:WRITE-OBJECT-START ;

\ The tool called with the arguments, an object's JSON text.
: CALLED ( str str -- ) {: name:str args:str :}
   s" tools/call" ASKED s" name" name JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" arguments" args JSON:WRITE-FIELD-RAW SENT ;

: RESULT$ ( -- str ) s" /result/structuredContent" SAID$ ;

\ The part from a place on, the arguments given as text.
: PART$ ( str str n -- str ) {: doc:str args:str limit:n :}
   doc GIVEN !  limit LIMIT !  s" read" args CALLED  RESULT$ ;

: LOTS$ ( -- str )
   s\" {\"id\":7,\"lots\":[{\"id\":1,\"brief\":[\"aa\",\"bb\"]},{\"id\":2,\"brief\":[\"cc\"]}],\"total\":2,\"next\":null}" ;

: WHOLE-CASE ( -- )
   s" a result with room, or no limit for its caller, comes whole" T-LABEL
   LOTS$ s\" {\"id\":1}" 500 PART$ LOTS$ T$=
   LOTS$ s\" {\"id\":1}" 0 PART$ LOTS$ T$=
   s" {}" s\" {\"id\":1}" 1 PART$ s" {}" T$= ;

\ 60 bytes hold the first lot but not the second, which waits whole.
: BETWEEN-CASE ( -- )
   s" a part ends before the item with no room and names it" T-LABEL
   LOTS$ s\" {\"id\":1}" 60 PART$
   s\" {\"id\":7,\"lots\":[{\"id\":1,\"brief\":[\"aa\",\"bb\"]}],\"more\":\"/lots/1\"}" T$=
   LOTS$ s\" {\"from\":\"/lots/1\",\"id\":1}" 60 PART$
   s\" {\"id\":7,\"lots\":[{\"id\":2,\"brief\":[\"cc\"]}],\"total\":2,\"more\":\"/next\"}" T$=
   SEEN @ VEC:BYTES s\" {\"id\":1}" T$=
   LOTS$ s\" {\"id\":1,\"from\":\"/next\"}" 60 PART$ s\" {\"id\":7,\"total\":2,\"next\":null}" T$= ;

\ 42 bytes hold no lot beside the id, so the first is divided, its brief, less
\ than half of them, waiting whole; a part repeats the scalars before its place
\ of the object and of the lot.
: INSIDE-CASE ( -- )
   s" an item longer than half the limit is divided" T-LABEL
   LOTS$ s\" {\"id\":1}" 42 PART$ s\" {\"id\":7,\"lots\":[{\"id\":1}],\"more\":\"/lots/0/brief\"}" T$=
   LOTS$ s\" {\"id\":1,\"from\":\"/lots/0/brief/1\"}" 52 PART$
   s\" {\"id\":7,\"lots\":[{\"id\":1,\"brief\":[\"bb\"]}],\"more\":\"/lots/1\"}" T$= ;

\ The note takes more than half of 48 bytes: given once, it is not repeated
\ before the rows.
: LONG-CASE ( -- )
   s" a text that would leave less than half the room is not repeated" T-LABEL
   s\" {\"id\":7,\"note\":\"a text of twenty-two bytes\",\"rows\":[11,12,13]}" {: doc:str :}
   doc s\" {\"id\":1}" 48 PART$
   s\" {\"id\":7,\"note\":\"a text of twenty-two bytes\",\"more\":\"/rows\"}" T$=
   doc s\" {\"id\":1,\"from\":\"/rows\"}" 48 PART$ s\" {\"id\":7,\"rows\":[11,12,13]}" T$= ;

\ A name's slash, tilde and quote are written in the pointer as RFC 6901 and
\ JSON have them, and lead back to the member.
: NAMES-CASE ( -- )
   s" a place's names are escaped" T-LABEL
   s\" {\"a/b\":[1,2],\"m~n\":[3,4],\"q\\\"r\":[5,6]}" {: doc:str :}
   doc s\" {\"id\":1}" 10 PART$ s\" {\"a/b\":[1],\"more\":\"/a~1b/1\"}" T$=
   doc s\" {\"id\":1,\"from\":\"/a~1b/1\"}" 10 PART$ s\" {\"a/b\":[2],\"more\":\"/m~0n/0\"}" T$=
   doc s\" {\"id\":1,\"from\":\"/m~0n/1\"}" 10 PART$ s\" {\"m~n\":[4],\"more\":\"/q\\\"r/0\"}" T$=
   doc s\" {\"id\":1,\"from\":\"/q\\\"r/1\"}" 10 PART$ s\" {\"q\\\"r\":[6]}" T$= ;

: ARRAY-CASE ( -- )
   s" a result that is no object is divided under data" T-LABEL
   s" [11,12,13]" GIVEN !  15 LIMIT !
   s" list" s" {}" CALLED  RESULT$ s\" {\"data\":[11,12],\"more\":\"/data/2\"}" T$=
   s" list" s\" {\"from\":\"/data/2\"}" CALLED  RESULT$ s\" {\"data\":[13]}" T$= ;

\ Its numbers count up from 1.
: MANY$ ( -- str )
   s\" {\"a\":1,\"b\":[[2,3],[],[4,[5,{}]],{\"c\":6,\"d\":{\"e\":7,\"f\":[8,9,10]},\"g\":11}],\"h\":12,\"i\":{\"j\":[13,14]},\"k\":[{\"l\":15},{\"l\":16,\"m\":[17]}],\"n\":18}" ;

variable LAST

\ A number not met yet is the one after the last met; a repeated one is not.
: MET ( n -- ) {: n:n :}
   n LAST @ <= if exit then
   n LAST @ 1+ T=  n LAST ! ;

: NUMBERS ( JSON:value -- ) {: v :}
   v JSON:ARRAY? if v [: RECURSE ;] JSON:EACH exit then
   v JSON:OBJECT? if v [: nip RECURSE ;] JSON:EACH-MEMBER exit then
   v JSON:NUMBER? if v JSON:>N MET then ;

TYPED-VARIABLE PLACE ^VEC:vector<u8>   \ `from` and the quotes round it, or empty

\ The part from PLACE on, its numbers met: whether another follows, PLACE its.
: PART-MET ( -- bool )
   s" tools/call" ASKED s" name" s" read" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" arguments" JSON:WRITE-KEY JSON:WRITE-OBJECT-START s" id" 1 JSON:WRITE-FIELD-INT
   PLACE @ VEC:COUNT 0<> if JSON:WRITE-COMMA s" from" PLACE @ VEC:BYTES JSON:WRITE-FIELD-RAW then
   JSON:WRITE-OBJECT-END SENT
   RESULT$ JSON:PARSE NUMBERS
   s" /result/structuredContent/more" SAID$ {: more:str :}
   more s" none" STR:= if false exit then
   more PLACE @ KEPT true ;

\ At every limit the parts, each started where the one before says, give every
\ number of the result, in its order.
: JOINED-CASE ( -- )
   s" the parts of a result give all it holds, in order" T-LABEL
   MANY$ GIVEN !
   MANY$ STR:LEN 2 + 1 do
      i LIMIT !  0 LAST !  PLACE @ 0 VEC:RESIZE
      begin PART-MET 0= until
      18 LAST @ T=
   loop ;

: ERROR$ ( -- str ) s" /result/content/0/text" SAID$ ;

: NO-PLACE ( str -- ) {: args:str :}
   s" read" args CALLED
   s" /result/isError" SAID$ s" true" T$=
   ERROR$ s\" \"arguments.from names no place in this reply: give the `more` of the part before, or leave `from` out to begin again\"" T$= ;

\ A pointer with no first slash or a bad escape is none; the others name a
\ member, an item or a value inside a scalar that is not there.
: LOST-CASE ( -- )
   s" a `from` that names no place is a tool error" T-LABEL
   LOTS$ GIVEN !  100 LIMIT !
   s\" {\"id\":1,\"from\":5}" NO-PLACE
   s\" {\"id\":1,\"from\":\"lots\"}" NO-PLACE
   s\" {\"id\":1,\"from\":\"/lots~2\"}" NO-PLACE
   s\" {\"id\":1,\"from\":\"/lost\"}" NO-PLACE
   s\" {\"id\":1,\"from\":\"/lots/2\"}" NO-PLACE
   s\" {\"id\":1,\"from\":\"/lots/id\"}" NO-PLACE
   s\" {\"id\":1,\"from\":\"/id/0\"}" NO-PLACE ;

: SET-CASE ( -- )
   s" a tool that writes gives a part and is not run again for the rest" T-LABEL
   LOTS$ GIVEN !  60 LIMIT !
   s" set" s" {}" CALLED  s" /result/structuredContent/more" SAID$ s\" \"/lots/1\"" T$=
   RUNS @ {: runs:n :}
   s" set" s\" {\"from\":\"/lots/1\"}" CALLED
   s" /result/isError" SAID$ s" true" T$=
   ERROR$ s\" \"arguments.from: this tool does more than read, so it is not called again to read on; read the rest with a tool that only reads\"" T$=
   RUNS @ runs T= ;

: LIST-CASE ( -- )
   s" tools/list shows from and more, and requires no member of a result" T-LABEL
   s" tools/list" ASKED s" cursor" s" null" JSON:WRITE-FIELD-RAW SENT
   s" /result/tools/0/inputSchema/properties/from/type" SAID$ s\" \"string\"" T$=
   s" /result/tools/0/inputSchema" SAID$
   s\" {\"type\":\"object\",\"properties\":{\"id\":{\"type\":\"integer\"},\"from\":{" STR:STARTS-WITH? TTRUE
   s" /result/tools/0/inputSchema" SAID$
   s\" }},\"required\":[\"id\"],\"additionalProperties\":false}" STR:ENDS-WITH? TTRUE
   s" /result/tools/0/outputSchema/properties/more/type" SAID$ s\" \"string\"" T$=
   s" /result/tools/0/outputSchema/properties/required" SAID$ s\" {\"type\":\"boolean\"}" T$=
   s" /result/tools/0/outputSchema/required" SAID$ s" none" T$=
   s" /result/tools/0/outputSchema/oneOf" SAID$ s" none" T$=
   s" /result/tools/0/outputSchema/properties/lots/items" SAID$ s\" {\"type\":\"object\"}" T$=
   s" /result/tools/1/outputSchema/properties/data" SAID$ s\" {\"type\":\"array\"}" T$=
   s" /result/tools/1/outputSchema/properties/more/type" SAID$ s\" \"string\"" T$=
   s" /result/tools/2/inputSchema" SAID$ s\" {\"type\":\"object\"}" T$=
   s" /result/tools/2/outputSchema/properties/more/type" SAID$ s\" \"string\"" T$= ;

: OWN-FROM$ ( -- str )
   s\" {\"name\":\"own\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"from\":{\"type\":\"string\"}}},\"outputSchema\":{\"type\":\"object\"}}" ;

: OWN-MORE$ ( -- str )
   s\" {\"name\":\"own\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\",\"properties\":{\"more\":{\"type\":\"string\"}}}}" ;

: REJECTED-CASE ( -- )
   s" ADD-TOOL rejects a tool's own from or more" T-LABEL
   [: OWN-FROM$ [: BODY ;] MCP:ADD-TOOL ;] MCP:E-SCHEMA TTHROWSQ
   [: OWN-MORE$ [: BODY ;] MCP:ADD-TOOL ;] MCP:E-SCHEMA TTHROWSQ
   s" PART-SIZE! rejects once a tool is there" T-LABEL
   [: [: 5 ;] MCP:PART-SIZE! ;] MCP:E-STATE TTHROWSQ ;

\ A name given twice would lead every `from` back to its first member.
: TWICE-CASE ( -- )
   s" a result to divide with a member given twice is an internal error" T-LABEL
   s\" {\"a\":[1,2],\"a\":[3,4],\"b\":5}" GIVEN !  14 LIMIT !
   s" read" s\" {\"id\":1}" CALLED  s" /error/code" SAID$ s" -32603" T$= ;

: DIVIDED-BLOCK ( -- str )
   LOTS$ GIVEN !  60 LIMIT !  s" block" s" {}" CALLED  s" /result" SAID$ ;

\ With a limit, or a `from`, the written result is the one given whole; without
\ either it goes as it is written, its structuredContent first.
: PIECED-CASE ( -- )
   s" a written result with content is divided as one given whole" T-LABEL
   0 PIECED !  DIVIDED-BLOCK PLACE @ KEPT
   1 PIECED !  0 ASKS !  DIVIDED-BLOCK PLACE @ VEC:BYTES T$=
   s" the hook is asked once a call" T-LABEL
   1 ASKS @ T=
   s" a written result with no limit for its caller goes as written" T-LABEL
   0 LIMIT !  s" block" s" {}" CALLED
   s" /result" SAID$ s\" {\"resultType\":\"complete\",\"structuredContent\":{" STR:STARTS-WITH? TTRUE
   s" /result/structuredContent" SAID$ LOTS$ T$=
   s" /result/content/0" SAID$ BLOCK$ T$=
   s" a written list with no limit for its caller goes under data" T-LABEL
   s" [11,12,13]" GIVEN !  s" list" s" {}" CALLED
   RESULT$ s\" {\"data\":[11,12,13]}" T$=
   0 PIECED ! ;

\ The cases of a result's parts, the same however the body gives it.
: PARTS-CASES ( -- )
   WHOLE-CASE BETWEEN-CASE INSIDE-CASE LONG-CASE NAMES-CASE ARRAY-CASE
   JOINED-CASE LOST-CASE SET-CASE TWICE-CASE ;

: RESET-CASE ( -- )
   s" RESET forgets the limit" T-LABEL
   MCP:RESET  s" test" s" 1" MCP:SERVER-INFO!
   TOOL$ [: BODY ;] MCP:ADD-TOOL
   LOTS$ s\" {\"id\":1}" 10 PART$ LOTS$ T$= ;

: RUN ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES ASK !  HEAP:ALLOCATOR VEC:NEW-BYTES REPLY !
   HEAP:ALLOCATOR VEC:NEW-BYTES SEEN !  HEAP:ALLOCATOR VEC:NEW-BYTES PLACE !
   T-RESET  MCP:RESET
   LOG:ERROR LOG:LEVEL!
   s" test" s" 1" MCP:SERVER-INFO!
   [: 1 ASKS +!  LIMIT @ ;] MCP:PART-SIZE!
   TOOL$ [: BODY ;] MCP:ADD-TOOL
   LIST-TOOL$ [: BODY ;] MCP:ADD-TOOL
   SET-TOOL$ [: BODY ;] MCP:ADD-TOOL
   BLOCK-TOOL$ [: BLOCK-BODY ;] MCP:ADD-TOOL
   PARTS-CASES  1 PIECED !  PARTS-CASES  0 PIECED !
   PIECED-CASE LIST-CASE REJECTED-CASE RESET-CASE
   T-REPORT ;

RUN
;package
s" mcp-part-test: ok" type cr
