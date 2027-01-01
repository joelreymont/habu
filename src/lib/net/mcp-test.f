\ mcp-test.f - MCP:HANDLE answered over a real loopback port: both eras' handshakes and
\ notifications, the protocol-version, _meta, Mcp-Method and Mcp-Name checks, the
\ transport check, unknown methods and tools, an unknown tool's name cut at 128 bytes, a
\ body's result and tool error, an object schema's result as structuredContent and a
\ non-object result under it, a result's _meta from RESULT-META in both eras and its
\ rejections, an image and an embedded resource from RESULT-CONTENT in both eras and a text
\ of the tool's own, an empty array of them and the rejections, bodies that give a bad
\ result or none, malformed envelopes, params, arguments and JSON, ping, tools/list showing each
\ descriptor as registered (annotations and _meta raw) with a non-object output schema's
\ wrapper in its place, and ADD-TOOL's rejections of a bad descriptor or inputSchema. Two
\ tools of one ADD-TOOL-NAMED body each answer the name the body is given. A
\ tools/call whose arguments, given or absent, break the inputSchema is a tool error that
\ runs no body, from HANDLE and from ANSWER, as is a day that does not exist against
\ format date from HANDLE; a number at an integer member reaches the body as its
\ digits; and params that name a member twice are
\ 400 -32600 with no id. ui:// resources: the resources capability, resources/list and
\ resources/read in both eras, a read's Mcp-Name, a read without _meta, an unknown uri
\ and one that is no string, an empty resources/templates/list, and ADD-RESOURCE's
\ rejections. A method ADD-METHOD registered answering its params through RESULT, one
\ answering METHOD-ERROR's code, message and data, one whose data is no object answered
\ -32603, a notification of one running no body, an ADD-CAPABILITY member in both eras'
\ capabilities, ADD-METHOD's rejections of a method Habu answers, one registered and
\ any while HTTP serves, and ADD-CAPABILITY's of a non-object, a member added and any
\ while HTTP serves. The info line a
\ tools/call and a resources/read log, without arguments, and, after MCP:LOG and
\ HTTP:LOG, each message's note on its request's access line with its outcome and no
\ arguments, and no line of its own, without HTTP:LOG its own line, ANSWER's line under the id its host gives, a method's error
\ with its message, a tool error given once the client left as client gone,
\ a body's throw with the reason it stated, a path, which its -32603
\ message, the code with its declared name and text, does not hold, the warn line
\ of an Mcp-Method, Mcp-Name or protocolVersion mismatch with both values, and of
\ a request with no MCP-Protocol-Version; last, at LOG:DEBUG, a tools/call's
\ arguments under its id, cut past 4096 bytes, and a tool error's text.
\ A chunked body past the route's cap is HTTP's 413, its line logged at info.
\ A 64 MiB tools/call answer leaves the resident set where it was once its
\ connection's task has sent it.
\ Results written in pieces: WRITE's and WRITE-CONTENT's reply against RESULT-CONTENT's in
\ both eras, small, past 1 MiB and with a blob encoded piece by piece, one under data, a
\ method's, ANSWER's; each word out of its order; a tool error and a throw before a piece
\ has gone, which are the whole reply, and after, which cut the answer and are logged so,
\ and a client gone between two pieces.
\ MCP:ANSWER into a vector holding old text: a tools/call written as HANDLE sends it,
\ a notification leaving it empty, a message that is not JSON-RPC or not JSON, an
\ unknown tool, a body's throw after its result written as -32603 in its place.
\ MCP's client against the same server and plain routes: TOOLS across pages, CALL's
\ result, one holding content blocks, isError, CALL-STRUCTURED's structuredContent, its
\ E-TOOL-ERROR stating an error result's text and its E-RESPONSE for a result without
\ an object structuredContent, CALL's E-BAD-REQUEST stating the server's JSON-RPC
\ error for an unknown tool and its E-SERVER-ERROR for a tool body's throw (-32603,
\ status 500), READ's result holding the widget's page and its logged E-BAD-REQUEST
\ for an unknown uri, REQUEST's result for a registered method, the params it was
\ given beside the _meta it adds, and its logged E-SERVER-ERROR stating a method's
\ JSON-RPC error, rejections, a reply past the first buffer, the request's first
\ room back after a call of 4 MiB of arguments and as much room for a method's params,
\ every buffer's first room back at the call after a large list, reply or error, an
\ answer read right until that call, timeouts of CALL and TOOLS, TOOLS's over
\ all its pages, the Mcp-Name encoding, event-stream replies, one that is not UTF-8 and
\ one whose event is a JSON-RPC error with the null id or MCP's -32020 (E-BAD-REQUEST),
\ a result naming isError twice, TOOLS's limit shared by its pages, CLOSE after a
\ halt mid-receive, a closed client
\ rejected once its entry is reused, REQUEST-STOP of TOOLS's second page, of an idle client
\ and of a CALL, after which CALL and TOOLS throw sending nothing, a client on the entry a
\ stopped one left calling normally, and REQUEST-STOP of a closed one. Then /mcp guarded
\ by BEARER:ADMIT?: VISIBLE! hiding a tool by the caller's claim from tools/list and
\ tools/call, and rejected while HTTP serves; a client's TOKEN!, E-DENIED for no token, an
\ empty one and a 403, E-UNAVAILABLE for a 503 event stream with no answering event, a
\ 503 JSON-RPC error for another request and a 429 whose body is not JSON-RPC,
\ E-RESPONSE for a 418, TOKEN! on plain http to a host that is not a loopback literal
\ and on a URL URI cannot read, and TOKEN! of a closed client.
\ Run: bin/hb --load src/lib/net/mcp-test.f

require src/lib/date.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/byte-buffer.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/test/stderr.f
require src/lib/memory.f
require src/lib/arena.f
require src/lib/span.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/task.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/adt/result.f
require src/lib/reason.f
require src/lib/base64.f
require src/lib/crypto/evp.f
require src/lib/crypto/jws-fixture.f
require src/lib/net/curl.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/mcp.f
require src/lib/net/bearer.f
require src/lib/net/test-bearer.f
require src/lib/net/http-arena.f
require src/lib/log.f
require src/lib/process-command.f
require src/lib/number/types.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/time.f

package MCP-TEST
private

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
200 constant STALL-MS               \ the idle a client that reads nothing is dropped after
$4000 constant CAP
TYPED-VARIABLE BODY ^VEC:vector<u8>
50 constant PAGE-MS                 \ /endless's delay before each page
300 constant LIST-MS                \ the TOOLS limit /endless runs past
\ The pages /endless sends before its last: the fewest whose delays alone pass
\ LIST-MS, so a client that limits each page alone gets the last page.
LIST-MS PAGE-MS / 1+ constant ENDLESS-PAGES
300 constant FIRST-PAGE-MS          \ /late's delay before its first page
250 constant LATE-PAGE-MS           \ /late's least delay before its second page
500 constant LATE-MS                \ the TOOLS limit /late runs past

TYPED-VARIABLE CFG HTTP:config

: SERVE-IDLE ( n n -- )
   {: port:n idle:n :}
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   idle >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

: SERVE-ON ( n -- ) IDLE-MS SERVE-IDLE ;

\ Expected texts, kept out of SB: OPEN-PATH builds each request's URL there.
CAP BUFFER: WANT
variable WANT-U
: W-RESET ( -- ) 0 WANT-U ! ;
: W+ ( str -- )
   {: s:str :}
   WANT-U @ s STR:LEN + CAP > if s" W+ past WANT" T-FAIL-AS exit then
   s STR:DATA WANT WANT-U @ + s STR:LEN BYTE-COPY
   WANT-U @ s STR:LEN + WANT-U ! ;
: W$ ( -- str ) WANT WANT-U @ >str ;

\ A route's body, built on the connection's task.
$100 constant NB-CAP
NB-CAP BUFFER: NB
variable NB-U
: NB+ ( str -- )
   {: s:str :}
   NB-U @ s STR:LEN + NB-CAP > if s" NB+ past NB" T-FAIL-AS exit then
   s STR:DATA NB NB-U @ + s STR:LEN BYTE-COPY
   NB-U @ s STR:LEN + NB-U ! ;

\ A JSON string past the client's first reply buffer ($1000 bytes).
$1400 constant BIG-U
BIG-U BUFFER: BIG
: BIG-FILL ( -- )
   BIG-U 1- 1 ?do 120 BIG i + c! loop  34 BIG c!  34 BIG BIG-U + 1- c! ;

\ A JSON string that takes a buffer past STACK-ABI:PAGE-BYTES, where BUF's block
\ is a mapping: a read of room given back faults, where a heap block's old bytes
\ could still read right.
$20000 constant SWELL-U
SWELL-U BUFFER: SWELL
: SWELL$ ( -- str ) SWELL SWELL-U >str ;
: SWELL-FILL ( -- )
   [char] x SWELL SWELL-U SPAN:MAKE SPAN:FILL
   34 SWELL c!  34 SWELL SWELL-U + 1- c! ;

TYPED-VARIABLE CLIENT MCP:client
TYPED-VARIABLE STALL-CLIENT MCP:client
TYPED-VARIABLE ROUTE-CLIENT MCP:client
\ A server waiter sets ENTERED as it starts waiting for RELEASED and LEFT once
\ it stops; a case that releases one SETTLEs, so the next case's ARM finds none.
variable ENTERED
variable STRICT-RAN                 \ set once strict's body runs
variable DATED-RAN                  \ set once dated's body runs
\ The text of what shape's RESULT, framed's RESULT-META and pictured's
\ RESULT-CONTENT threw, kept from the body's task.
$100 constant KEPT-CAP
KEPT-CAP BUFFER: SHAPE-TEXT
variable SHAPE-LEN
KEPT-CAP BUFFER: META-TEXT
variable META-LEN
KEPT-CAP BUFFER: BLOCKS-TEXT
variable BLOCKS-LEN

: KEPT= ( ^u8 ^n str -- ) {: buf:^ len:^ want:str :}
   buf len atomic@ >str want T$= ;
variable RELEASED
variable LEFT
variable CLOSED
variable PAGES-SENT                 \ the pages /endless has sent with a nextCursor
variable PAGES-END                  \ the PAGES-SENT at which /endless sends its last
variable CANCEL-CODE                \ what the cancelled TOOLS or CALL threw, 0 for none
1 constant RUNNING                  \ CANCEL-CODE until that call ends: no throw code
variable HITS                       \ the requests /counted has had
variable UNSUBSCRIBED               \ the events/unsubscribe bodies run
TASK:MIN-STACK TASK:TASK STALLER

: ARM ( -- ) 0 ENTERED atomic! 0 RELEASED atomic! 0 LEFT atomic! ;
: SETTLE ( -- ) [: LEFT atomic@ 0<> ;] TEST-WAIT:POLL ;

\ A setter's rejection throws: the case cannot make its request on that handle.
: OK ( CURL:status -- )
   MATCH CURL:status
      ok OF ENDOF
      failed OF drop CURL:E-STATE throw ENDOF
   ;MATCH ;

: BODY$ ( -- str ) BODY @ VEC:BYTES ;

\ The response's status, its body in BODY; -1 for a body past CAP, -2 for a
\ failed transfer.
: PERFORM ( CURL:handle -- n )
   BODY @ 0 VEC:RESIZE
   CAP >LEN BODY @ CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH ;


: ADD ( CURL:handle str -- CURL:handle )
   {: h:CURL:handle s:str :}
   h s CURL:HEADER+ OK h ;


: OPEN-PATH ( str str str -- CURL:handle )
   {: path:str kind:str accept:str :}
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop CURL:EMPTY-HANDLE ENDOF
   ;MATCH {: h:CURL:handle :}
   SB-RESET  s" http://127.0.0.1:" SB-APPEND  HTTP:PORT FMT:SB-U  path SB-APPEND
   h SB$ CURL:URL! OK
   h kind ADD accept ADD ;

: OPEN-WITH ( str str -- CURL:handle )
   {: kind:str accept:str :}
   s" /mcp" kind accept OPEN-PATH ;

: OPEN ( -- CURL:handle )
   s" Content-Type: application/json"
   s" Accept: application/json, text/event-stream" OPEN-WITH ;

: LEGACY ( -- CURL:handle ) OPEN s" MCP-Protocol-Version: 2025-11-25" ADD ;
: MODERN ( -- CURL:handle ) OPEN s" MCP-Protocol-Version: 2026-07-28" ADD ;


\ Posts the body: answers the status, the response's body in BODY.
: POST ( CURL:handle str -- n )
   {: h:CURL:handle s:str :}
   h s CURL:BODY! OK
   h PERFORM {: status:n :}
   h CURL:CLEANUP
   status ;


: ANSWERED ( n n str -- )
   {: status:n wanted:n want:str :}
   BODY$ want T$=
   status wanted T= ;

: META ( -- )
   S\" \"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\","
   SB-APPEND S\" \"io.modelcontextprotocol/clientCapabilities\":{}}" SB-APPEND ;


\ A code with its declared name and the text: `<code> <name>: <text>`.
: STATED-W+ ( str n -- )
   {: text:str code:n :}
   code FMT:INT$ W+  s"  " W+  code ERROR:NAME$ W+
   s" : " W+  text W+ ;

\ A code with its declared name and text.
: FAULT-W+ ( n -- )
   {: code:n :}
   code ERROR:TEXT$ code STATED-W+ ;

\ The -32603 response to the request id's throw of the code, with its
\ declared name and text, in W; the text is written as given, so it comes
\ JSON-escaped.
: FAULT-BODY ( n n -- str )
   {: id:n code:n :}
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" W+  id FMT:INT$ W+
   S\" ,\"error\":{\"code\":-32603,\"message\":\"" W+
   code FAULT-W+  S\" \"}}" W+  W$ ;

\ A message's throw answered by HANDLE as -32603, status 500.
: FAULTED ( n n n -- )
   {: status:n id:n code:n :}
   status 500 id code FAULT-BODY ANSWERED ;

: SERVER ( -- )
   S\" \"_meta\":{\"io.modelcontextprotocol/serverInfo\":" SB-APPEND
   S\" {\"name\":\"test-server\",\"version\":\"1.0\"}}" SB-APPEND ;

: GUIDE$ ( -- str ) S\" Echo text back.\n\"raw\" answers as given." ;

: GUIDE ( -- )
   S\" ,\"instructions\":\"Echo text back.\\n\\\"raw\\\" answers as given.\"" SB-APPEND ;

: W-SERVER ( -- )
   S\" \"_meta\":{\"io.modelcontextprotocol/serverInfo\":" W+
   S\" {\"name\":\"test-server\",\"version\":\"1.0\"}}" W+ ;


: LEGACY-INITIALIZE ( -- )
   s" legacy initialize answers the 2025-11-25 handshake with instructions and a host's capability" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":\"2025-11-25\"," SB-APPEND
   S\" \"capabilities\":{\"tools\":{},\"resources\":{},\"events\":{}}," SB-APPEND
   S\" \"serverInfo\":{\"name\":\"test-server\",\"version\":\"1.0\"}"
   SB-APPEND GUIDE S\" }}" SB-APPEND
   200 SB$ ANSWERED ;


: LEGACY-INITIALIZED ( -- )
   s" notifications/initialized is accepted with no body" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}" POST
   202 s" " ANSWERED ;


: MODERN-DISCOVER ( -- )
   s" modern server/discover answers versions, a host's capability, serverInfo, instructions and cache scope" T-LABEL
   MODERN s" Mcp-Method: server/discover" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":\"d\",\"method\":\"server/discover\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":\"d\",\"result\":{\"resultType\":\"complete\"," SB-APPEND
   S\" \"supportedVersions\":[\"2026-07-28\",\"2025-11-25\"]," SB-APPEND
   S\" \"capabilities\":{\"tools\":{},\"resources\":{},\"events\":{}}," SB-APPEND
   SERVER GUIDE S\" ,\"ttlMs\":0,\"cacheScope\":\"private\"}}" SB-APPEND
   200 SB$ ANSWERED ;


: UNSUPPORTED ( -- )
   s" an unknown MCP-Protocol-Version is -32022 with the supported versions" T-LABEL
   OPEN s" MCP-Protocol-Version: 2099-01-01" ADD
   S\" {\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32022," SB-APPEND
   S\" \"message\":\"Unsupported protocol version\",\"data\":{\"supported\":" SB-APPEND
   S\" [\"2026-07-28\",\"2025-11-25\"],\"requested\":\"2099-01-01\"}}}" SB-APPEND
   400 SB$ ANSWERED ;


\ A modern server/discover, id 3, under Mcp-Method tools/list; its status.
: METHOD-POST ( -- n )
   MODERN s" Mcp-Method: tools/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"server/discover\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST ;

: METHOD-MISMATCH ( -- )
   s" a modern Mcp-Method naming another method is -32020" T-LABEL
   METHOD-POST
   400 S\" {\"jsonrpc\":\"2.0\",\"id\":3,\"error\":{\"code\":-32020,\"message\":\"Header mismatch\"}}"
   ANSWERED ;


: UNACCEPTED ( -- )
   s" an Accept without text/event-stream is -32600" T-LABEL
   s" Content-Type: application/json" s" Accept: application/json" OPEN-WITH
   s" MCP-Protocol-Version: 2025-11-25" ADD
   S\" {\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"ping\"}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32600," SB-APPEND
   S\" \"message\":\"MCP requires JSON and both Accept types\"}}" SB-APPEND
   400 SB$ ANSWERED ;


: UNKNOWN-METHOD ( -- )
   s" an unknown method is 404 -32601 beside registered ones" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"prompts/list\"}" POST
   404 S\" {\"jsonrpc\":\"2.0\",\"id\":5,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}"
   ANSWERED ;


: ERA-METHODS ( -- )
   s" a modern ping is 404 -32601" T-LABEL
   MODERN s" Mcp-Method: ping" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":24,\"method\":\"ping\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   404 S\" {\"jsonrpc\":\"2.0\",\"id\":24,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}"
   ANSWERED
   s" a modern initialize is 404 -32601" T-LABEL
   MODERN s" Mcp-Method: initialize" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":25,\"method\":\"initialize\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   404 S\" {\"jsonrpc\":\"2.0\",\"id\":25,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}"
   ANSWERED
   s" a legacy server/discover is 404 -32601" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":26,\"method\":\"server/discover\",\"params\":{}}" POST
   404 S\" {\"jsonrpc\":\"2.0\",\"id\":26,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}"
   ANSWERED ;


\ events/list, registered by ADD-METHODS, answers its params.
: METHOD-ANSWERED ( -- )
   s" a registered method answers its body's result, read from its params" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":95,\"method\":\"events/list\",\"params\":{\"a\":1}}" POST
   200 S\" {\"jsonrpc\":\"2.0\",\"id\":95,\"result\":{\"a\":1}}" ANSWERED ;

: SUBSCRIBE ( n -- str )
   {: id:n :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND  id FMT:SB-U
   S\" ,\"method\":\"events/subscribe\",\"params\":{}}" SB-APPEND SB$ ;

: METHOD-FAILED ( -- )
   s" a registered method's METHOD-ERROR answers its code, message and data" T-LABEL
   LEGACY 96 SUBSCRIBE POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":96,\"error\":{\"code\":-32015," SB-APPEND
   S\" \"message\":\"Callback endpoint error\",\"data\":{\"reason\":\"timeout\"}}}" SB-APPEND
   200 SB$ ANSWERED ;

: METHOD-UNSHAPED ( -- )
   s" a registered method's METHOD-ERROR with data that is not an object is answered -32603" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":98,\"method\":\"events/unsubscribe\"}" POST
   98 MCP:E-SCHEMA FAULTED ;

\ The request after the notification runs the body once.
: METHOD-NOTIFIED ( -- )
   s" a notification named for a registered method gets no reply and runs no body" T-LABEL
   0 UNSUBSCRIBED atomic!
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"method\":\"events/unsubscribe\"}" POST
   202 s" " ANSWERED
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":99,\"method\":\"events/unsubscribe\"}" POST drop
   UNSUBSCRIBED atomic@ 1 T= ;


\ Reply 6 to a call of an unknown tool, for the name it names, in WANT.
: UNKNOWN-REPLY ( str -- str )
   {: name:str :}
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"error\":{\"code\":-32602," W+
   S\" \"message\":\"Unknown tool: " W+ name W+
   S\" ; if the client's list of test-server's tools names it," W+
   S\"  that list is out of date\"}}" W+ W$ ;

: UNKNOWN-TOOL ( -- )
   s" an unregistered tool is 400 -32602 naming it and the server" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\"name\":\"none\"}}" POST
   400 s" none" UNKNOWN-REPLY ANSWERED ;

: A-RUN ( -- ) 127 0 ?do s" a" SB-APPEND loop ;

\ 127 bytes, then a two-byte character over MCP's 128-byte cap.
: LONG-UNKNOWN ( -- )
   s" an unknown tool's name past 128 bytes is cut before the character crossing it" T-LABEL
   LEGACY
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\"name\":\"" SB-APPEND
   A-RUN S\" é\"}}" SB-APPEND SB$ POST
   SB-RESET A-RUN
   400 SB$ UNKNOWN-REPLY ANSWERED ;


: TOOL-ERROR ( -- )
   s" a body's RESULT-ERROR is an isError result" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":{\"name\":\"reject\"}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{\"content\":" SB-APPEND
   S\" [{\"type\":\"text\",\"text\":\"nope\"}],\"isError\":true}}" SB-APPEND
   200 SB$ ANSWERED ;


\ A tools/call of strict with id n and the params after its name, in SB.
: STRICT-CALL ( n str -- str )
   {: id:n rest:str :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"strict\"" SB-APPEND
   rest SB-APPEND S\" }}" SB-APPEND SB$ ;

: FILTERS ( -- str ) S\" ,\"arguments\":{\"filters\":\"x\"}" ;

\ strict's tool error for a filters member.
: FILTERS-TEXT ( -- str )
   s" arguments: expected only the member `filter`, found `filters`; rename it to `filter` or remove it" ;

\ A legacy tool error with id n and the text.
: ERROR-REPLY ( n str -- str )
   {: id:n text:str :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"result\":{\"content\":[{\"type\":\"text\",\"text\":\"" SB-APPEND
   text SB-APPEND S\" \"}],\"isError\":true}}" SB-APPEND SB$ ;

: STRICT-REJECTED ( -- )
   s" arguments outside the inputSchema are a tool error and the body does not run" T-LABEL
   LEGACY 70 FILTERS STRICT-CALL POST
   200 70 FILTERS-TEXT ERROR-REPLY ANSWERED
   STRICT-RAN atomic@ 0 T=
   s" absent arguments are checked as an empty object" T-LABEL
   LEGACY 71 s" " STRICT-CALL POST
   200 71 s" arguments: expected a member `filter`, found none; add `filter`" ERROR-REPLY
   ANSWERED
   STRICT-RAN atomic@ 0 T=
   s" arguments the inputSchema admits run the body" T-LABEL
   LEGACY 72 S\" ,\"arguments\":{\"filter\":\"x\"}" STRICT-CALL POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":72,\"result\":{\"content\":[]," SB-APPEND
   S\" \"structuredContent\":{\"data\":{\"ran\":true}},\"isError\":false}}" SB-APPEND
   200 SB$ ANSWERED
   STRICT-RAN atomic@ 1 T= ;

: WHOLE-DIGITS ( -- )
   s" a number at an integer member reaches the body as its digits" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":76,\"method\":\"tools/call\",\"params\":{\"name\":\"whole\",\"arguments\":{\"n\":56265.0}}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":76,\"result\":{\"content\":[]," SB-APPEND
   S\" \"structuredContent\":{\"data\":{\"n\":56265}},\"isError\":false}}" SB-APPEND
   200 SB$ ANSWERED ;

\ A legacy call of the named tool, with no arguments, answers {"name":<its name>}.
: NAMED-ANSWERED ( n str -- )
   {: id:n name:str :}
   LEGACY
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"" SB-APPEND name SB-APPEND
   S\" \",\"arguments\":{}}}" SB-APPEND SB$ POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"result\":{\"content\":[],\"structuredContent\":{\"name\":\"" SB-APPEND
   name SB-APPEND S\" \"},\"isError\":false}}" SB-APPEND
   200 SB$ ANSWERED ;

: NAMED-TOOLS ( -- )
   s" one ADD-TOOL-NAMED body gives left its own name" T-LABEL
   88 s" left" NAMED-ANSWERED
   s" one ADD-TOOL-NAMED body gives right its own name" T-LABEL
   89 s" right" NAMED-ANSWERED ;

: DATED-REJECTED ( -- )
   s" a day that does not exist against format date is a tool error and the body does not run" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":74,\"method\":\"tools/call\",\"params\":{\"name\":\"dated\",\"arguments\":{\"day\":\"2026-02-30\"}}}" POST
   200 74
   S\" arguments.day: expected a date as YYYY-MM-DD, found `\\\"2026-02-30\\\"`; send a day that exists as YYYY-MM-DD"
   ERROR-REPLY ANSWERED
   DATED-RAN atomic@ 0 T= ;


\ A modern call of echo with {"a":1}, in SB.
: ECHO-A1 ( -- str )
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/call\",\"params\":" SB-APPEND
   S\" {\"name\":\"echo\",\"arguments\":{\"a\":1}," SB-APPEND
   META S\" }}" SB-APPEND SB$ ;

: TOOL-RESULT ( -- )
   s" a modern call with a base64 Mcp-Name answers structuredContent.data" T-LABEL
   MODERN s" Mcp-Method: tools/call" ADD s" Mcp-Name: =?base64?ZWNobw==?=" ADD
   ECHO-A1 POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":8,\"result\":{\"resultType\":\"complete\"," SB-APPEND
   S\" \"content\":[]," SB-APPEND
   S\" \"structuredContent\":{\"data\":{\"a\":1}},\"isError\":false," SB-APPEND
   SERVER S\" }}" SB-APPEND
   200 SB$ ANSWERED ;


\ The -32600 reply to request 9 with jsonrpc "1.0".
: ENVELOPE-REPLY ( -- str )
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":9,\"error\":{\"code\":-32600," SB-APPEND
   S\" \"message\":\"a jsonrpc member that is not \\\"2.0\\\"\"}}" SB-APPEND SB$ ;

: BAD-ENVELOPE ( -- )
   s" a jsonrpc other than 2.0 is -32600 with the request's id and JSON-RPC's why" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"1.0\",\"id\":9,\"method\":\"ping\"}" POST
   400 ENVELOPE-REPLY ANSWERED ;

: NULL-ID ( -- )
   s" a request whose id is null is 400 -32600 with no id" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":null,\"method\":\"ping\"}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32600," SB-APPEND
   S\" \"message\":\"an id that is not a string or an integer\"}}" SB-APPEND
   400 SB$ ANSWERED ;

: RESPONSE-SENT ( -- )
   s" a response sent to the server is 400 -32600 with no id" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32600,\"message\":" SB-APPEND
   S\" \"a response, where MCP takes a request or a notification\"}}" SB-APPEND
   400 SB$ ANSWERED ;


: SHAPE-RESULT ( -- )
   s" an object schema's result is the structuredContent itself" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"tools/call\",\"params\":{\"name\":\"shape\"}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":21,\"result\":{\"content\":[]," SB-APPEND
   S\" \"structuredContent\":{\"sources\":[\"a\"]}," SB-APPEND
   S\" \"isError\":false}}" SB-APPEND
   200 SB$ ANSWERED ;


: SHAPE-NOT-OBJECT ( -- )
   s" a body under an object schema giving a non-object result is answered -32603" T-LABEL
   LEGACY
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":22,\"method\":\"tools/call\"," SB-APPEND
   S\" \"params\":{\"name\":\"shape\",\"arguments\":{\"flat\":true}}}" SB-APPEND SB$ POST
   s" result 1:1: expected a JSON object, as the tool's outputSchema has type `object`, found `[`; answer one JSON object"
   {: want:str :}
   22 MCP:E-SCHEMA FAULTED
   SHAPE-TEXT SHAPE-LEN want KEPT= ;


\ framed's arguments, its result's _meta, with space a modern result trims.
: SPACED ( -- str ) S\" { \"a\":1, \"b\":[2] }" ;


: LEGACY-FRAMED ( n str -- n )
   {: id:n args:str :}
   LEGACY
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"framed\",\"arguments\":" SB-APPEND
   args SB-APPEND S\" }}" SB-APPEND SB$ POST ;


: MODERN-FRAMED ( n str -- n )
   {: id:n args:str :}
   MODERN s" Mcp-Method: tools/call" ADD s" Mcp-Name: framed" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"framed\",\"arguments\":" SB-APPEND
   args SB-APPEND s" ," SB-APPEND META S\" }}" SB-APPEND SB$ POST ;


\ framed's reply to the given id through isError, in SB.
: FRAMED-RESULT ( n bool -- )
   {: id:n modern:bool :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"result\":{" SB-APPEND
   modern if S\" \"resultType\":\"complete\"," SB-APPEND then
   S\" \"content\":[],\"structuredContent\":{\"ok\":true},\"isError\":false" SB-APPEND ;


: META-LEGACY ( -- )
   s" a legacy result's _meta is RESULT-META's meta as given" T-LABEL
   24 SPACED LEGACY-FRAMED
   24 false FRAMED-RESULT S\" ,\"_meta\":" SB-APPEND SPACED SB-APPEND S\" }}" SB-APPEND
   200 SB$ ANSWERED ;


: META-MODERN ( -- )
   s" a modern result's _meta holds RESULT-META's members, then serverInfo" T-LABEL
   25 SPACED MODERN-FRAMED
   25 true FRAMED-RESULT
   S\" ,\"_meta\":{\"a\":1, \"b\":[2],\"io.modelcontextprotocol/serverInfo\":" SB-APPEND
   S\" {\"name\":\"test-server\",\"version\":\"1.0\"}}}}" SB-APPEND
   200 SB$ ANSWERED ;


: META-EMPTY ( -- )
   s" a modern result whose meta has no members holds serverInfo alone" T-LABEL
   26 s" { }" MODERN-FRAMED
   26 true FRAMED-RESULT s" ," SB-APPEND SERVER S\" }}" SB-APPEND
   200 SB$ ANSWERED ;


: META-NOT-OBJECT ( -- )
   s" RESULT-META meta that is not an object is answered -32603" T-LABEL
   s" meta 1:1: expected a JSON object, found `[`; write it as one object"
   {: want:str :}
   27 S\" {\"flat\":true}" LEGACY-FRAMED 27 MCP:E-SCHEMA FAULTED
   META-TEXT META-LEN want KEPT= ;


: META-REPEATED ( -- )
   s" RESULT-META meta that repeats a top-level key is answered -32603" T-LABEL
   29 S\" {\"twice\":true}" LEGACY-FRAMED
   29 MCP:E-SCHEMA FAULTED
   META-TEXT META-LEN
   S\" meta 1:8: expected each top-level member once, found `\"a\"`; remove the repeated member, keeping one"
   KEPT= ;


: META-SERVER-INFO ( -- )
   s" RESULT-META meta naming serverInfo, escaped, is answered -32603" T-LABEL
   28 S\" {\"io.modelcontextprotocol\\/serverInfo\":{}}" LEGACY-FRAMED
   28 MCP:E-SCHEMA FAULTED
   META-TEXT META-LEN
   S\" meta 1:2: expected no member `io.modelcontextprotocol/serverInfo`, found `\"io.modelcontextprotocol\\/server...`; remove it: the server writes its own"
   KEPT= ;


\ pictured's blocks: an image and an embedded resource's bytes, spaced as given.
: PAIR ( -- str )
   S\" [{\"type\":\"image\",\"data\":\"iVBORw0KGgo=\",\"mimeType\":\"image/png\"}, {\"type\":\"resource\",\"resource\":{\"uri\":\"zen://versions/7/original\",\"mimeType\":\"application/pdf\",\"blob\":\"JVBERi0=\"}} ]" ;

\ pictured's blocks for said: a text of the tool's own.
: OWN-TEXT ( -- str )
   S\" [{\"type\":\"text\",\"text\":\"500 of 568090 records\"}]" ;

\ The objects of a JSON array, as content holds them.
: INSIDE ( str -- str ) {: s:str :} s STR:DATA 1+ s STR:LEN 2 - >str ;

: PAIR-CONTENT ( -- str ) PAIR INSIDE ;


: PICTURED-CALL ( n str bool -- n )
   {: id:n args:str modern:bool :}
   modern if MODERN s" Mcp-Method: tools/call" ADD s" Mcp-Name: pictured" ADD else LEGACY then
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"pictured\",\"arguments\":" SB-APPEND
   args SB-APPEND
   modern if s" ," SB-APPEND META then
   S\" }}" SB-APPEND SB$ POST ;


\ pictured's reply to the given id, the content's objects as given, in SB.
: PICTURED-RESULT ( n bool str -- )
   {: id:n modern:bool blocks:str :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"result\":{" SB-APPEND
   modern if S\" \"resultType\":\"complete\"," SB-APPEND then
   S\" \"content\":[" SB-APPEND blocks SB-APPEND
   S\" ],\"structuredContent\":{\"ok\":true},\"isError\":false" SB-APPEND
   modern if s" ," SB-APPEND SERVER then
   S\" }}" SB-APPEND ;


: BLOCKS-LEGACY ( -- )
   s" a legacy result's content is RESULT-CONTENT's content blocks as given" T-LABEL
   41 S\" {\"pair\":1}" false PICTURED-CALL
   41 false PAIR-CONTENT PICTURED-RESULT
   200 SB$ ANSWERED ;


: BLOCKS-MODERN ( -- )
   s" a modern result's content is RESULT-CONTENT's content blocks as given" T-LABEL
   42 S\" {\"pair\":1}" true PICTURED-CALL
   42 true PAIR-CONTENT PICTURED-RESULT
   200 SB$ ANSWERED ;


: BLOCKS-OWN-TEXT ( -- )
   s" RESULT-CONTENT's text block is the whole content, its JSON structuredContent" T-LABEL
   45 S\" {\"said\":1}" true PICTURED-CALL
   45 true OWN-TEXT INSIDE PICTURED-RESULT
   200 SB$ ANSWERED ;


: BLOCKS-EMPTY ( -- )
   s" RESULT-CONTENT of an empty array gives the result RESULT gives" T-LABEL
   43 S\" {\"none\":1}" true PICTURED-CALL
   43 true s" " PICTURED-RESULT
   200 SB$ ANSWERED ;


: BLOCKS-REJECTED ( str str str -- )
   {: label:str args:str want:str :}
   label T-LABEL
   44 args false PICTURED-CALL 44 MCP:E-SCHEMA FAULTED
   BLOCKS-TEXT BLOCKS-LEN want KEPT= ;


: BLOCKS-REJECTIONS ( -- )
   s" RESULT-CONTENT of an object, not an array, is answered -32603"
   S\" {\"flat\":1}"
   s" content 1:1: expected a JSON array of content blocks, found `{`; write the blocks in an array"
   BLOCKS-REJECTED
   s" RESULT-CONTENT of an array holding a number after a block is answered -32603"
   S\" {\"scalar\":1}"
   s" content 1:29: expected a content block object, found `1`; write each block as an object"
   BLOCKS-REJECTED
   s" RESULT-CONTENT of an object without a type is answered -32603"
   S\" {\"untyped\":1}"
   s" content 1:13: expected a member `type`, found `}`; give the block its `type`"
   BLOCKS-REJECTED
   s" RESULT-CONTENT of an object whose type is a number is answered -32603"
   S\" {\"numbered\":1}"
   s" content 1:10: expected `type` as a string, found `5`; write `type` as a JSON string"
   BLOCKS-REJECTED
   s" RESULT-CONTENT of an object repeating its type is answered -32603"
   S\" {\"twice\":1}"
   s" content 1:24: expected one member `type`, found `5`; remove the repeated `type`"
   BLOCKS-REJECTED
   s" RESULT-CONTENT of a text that is not JSON is answered -32603"
   S\" {\"broken\":1}"
   s" content 1:10: expected a value, found the end of the input; write the rest of the document, closing each open array with `]` and object with `}`"
   BLOCKS-REJECTED ;


: BAD-JSON ( -- )
   s" a body that is not JSON is -32700 with no id" T-LABEL
   LEGACY S\" {\"jsonrpc\":" POST
   400 S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32700,\"message\":\"1:12: expected a value, found the end of the input; write the rest of the document, closing each open array with `]` and object with `}`\"}}"
   ANSWERED ;


\ The advertised outputSchema wrapping a declared schema that is not an object's.
: WRAPPER ( str -- )
   {: declared:str :}
   S\" \"outputSchema\":{\"type\":\"object\",\"properties\":{\"data\":" W+ declared W+
   S\" },\"required\":[\"data\"]}" W+ ;

: OUTPUT ( str -- ) WRAPPER S\" ,\"annotations\":{\"readOnlyHint\":" W+ ;

\ shape's declared output schema, advertised as declared.
: SOURCES ( -- str )
   S\" {\"typ\\u0065\":\"object\",\"properties\":{\"sources\":{\"type\":\"array\"}}}" ;

\ silent's declared output schema: no string "type" "object", so it is wrapped.
: NULLABLE ( -- str )
   S\" {\"type\":[\"object\",\"null\"],\"items\":{\"type\":\"object\"}}" ;

\ An app's tool, listed as registered: its outputSchema is an object's.
: WIDGET ( -- str )
   S\" {\"name\":\"widget\",\"description\":\"Show the widget.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true,\"destructiveHint\":false,\"openWorldHint\":false},\"_meta\":{\"ui\":{\"resourceUri\":\"ui://test/widget.html\",\"visibility\":[\"model\",\"app\"]},\"openai/fileParams\":[\"file\"]}}" ;

\ A tool whose escaped outputSchema key and non-object schema sit between members.
: PICKER ( -- str )
   S\" {\"name\":\"pick\",\"title\": \"Pick one\",\"n\": 1.5e0,\"tags\": [ \"a\" ],\"ok\": true,\"outputSch\\u0065ma\":{\"type\":\"string\"},\"inputSchema\":{\"type\":\"object\"},\"_meta\":{\"ui\":{\"visibility\":[\"app\"]}}}" ;

\ pick's entry, members as registered and the wrapper in its schema's place.
: PICK-ITEM ( -- )
   S\" {\"name\":\"pick\",\"title\":\"Pick one\",\"n\":1.5e0,\"tags\":[ \"a\" ],\"ok\":true," W+
   S\" {\"type\":\"string\"}" WRAPPER
   S\" ,\"inputSchema\":{\"type\":\"object\"},\"_meta\":{\"ui\":{\"visibility\":[\"app\"]}}}" W+ ;

\ A tool whose body gives a result with a _meta, listed as registered.
: FRAMED ( -- str )
   S\" {\"name\":\"framed\",\"description\":\"Answer with a _meta.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true}}" ;

\ A tool whose body gives a result with content blocks, listed as registered.
: PICTURED ( -- str )
   S\" {\"name\":\"pictured\",\"description\":\"Answer with content blocks.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true}}" ;

\ Two tools of one ADD-TOOL-NAMED body, listed as registered.
: LEFT-TOOL ( -- str )
   S\" {\"name\":\"left\",\"description\":\"Answer its name.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true}}" ;
: RIGHT-TOOL ( -- str )
   S\" {\"name\":\"right\",\"description\":\"Answer its name.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"},\"annotations\":{\"readOnlyHint\":true}}" ;

\ echo's entry, the first tools/list answers.
: ECHO-ITEM ( -- )
   S\" {\"name\":\"echo\"," W+
   S\" \"description\":\"Echo the arguments.\",\"inputSchema\":{\"type\":\"object\"}," W+
   s" {}" OUTPUT s" true}}" W+ ;

\ The open phase's tools after echo, as tools/list answers them.
: LATER-ITEMS ( -- )
   S\" {\"name\":\"reject\",\"description\":\"Reject every call.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\",\"properties\":{}}," W+
   s" {}" OUTPUT s" false}},{" W+
   S\" \"name\":\"raw\",\"description\":\"Answer text that is not JSON.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+
   s" {}" OUTPUT s" true}},{" W+
   S\" \"name\":\"silent\",\"description\":\"Never answer.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+
   NULLABLE OUTPUT s" true}},{" W+
   S\" \"name\":\"big\",\"description\":\"Answer a long string.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+
   S\" {\"type\":\"string\"}" OUTPUT s" true}},{" W+
   S\" \"name\":\"huge\",\"description\":\"Answer a 64 MiB string.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+
   S\" {\"type\":\"string\"}" OUTPUT s" true}},{" W+
   S\" \"name\":\"stall\",\"description\":\"Answer once released.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+
   s" {}" OUTPUT s" true}},{" W+
   S\" \"name\":\"shape\",\"description\":\"Answer sources.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"},\"outputSchema\":" W+ SOURCES W+
   S\" ,\"annotations\":{\"readOnlyHint\":true}}," W+ WIDGET W+ s" ," W+ PICK-ITEM
   s" ," W+ FRAMED W+ s" ," W+ PICTURED W+
   S\" ,{\"name\":\"keyed\",\"description\":\"Answer as the key in its arguments says.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+
   s" {}" OUTPUT s" true}},{" W+
   S\" \"name\":\"strict\",\"description\":\"Answer a filter.\",\"inputSchema\":" W+
   S\" {\"type\":\"object\",\"properties\":{\"filter\":{\"type\":\"string\"}}," W+
   S\" \"required\":[\"filter\"],\"additionalProperties\":false}," W+
   s" {}" OUTPUT s" true}},{" W+
   S\" \"name\":\"dated\",\"description\":\"Answer a day.\",\"inputSchema\":" W+
   S\" {\"type\":\"object\",\"properties\":{\"day\":{\"type\":\"string\",\"format\":\"date\"}}}," W+
   s" {}" OUTPUT s" true}},{" W+
   S\" \"name\":\"whole\",\"description\":\"Echo a whole number.\",\"inputSchema\":" W+
   S\" {\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}}}," W+
   s" {}" OUTPUT s" true}}" W+
   s" ," W+ LEFT-TOOL W+ s" ," W+ RIGHT-TOOL W+ ;

\ Every tool the open phase registers, as tools/list answers them, before the
\ array's end.
: TOOL-ITEMS ( -- ) s" [" W+ ECHO-ITEM s" ," W+ LATER-ITEMS ;

: TOOL-ARRAY ( -- ) TOOL-ITEMS s" ]" W+ ;


: LIST ( -- )
   s" tools/list shows each descriptor, a non-object outputSchema as the wrapper" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"tools/list\"}" POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":10,\"result\":{\"tools\":" W+
   TOOL-ARRAY s" }}" W+
   200 W$ ANSWERED ;


: MODERN-LIST ( -- )
   s" a modern tools/list adds resultType, cache scope and serverInfo" T-LABEL
   MODERN s" Mcp-Method: tools/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"tools/list\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":12,\"result\":{\"resultType\":\"complete\"," W+
   S\" \"tools\":" W+ TOOL-ARRAY S\" ,\"ttlMs\":0,\"cacheScope\":\"private\"," W+
   W-SERVER S\" }}" W+
   200 W$ ANSWERED ;


: ECHO-CALL ( n -- CURL:handle str )
   {: id:n :}
   MODERN s" Mcp-Method: tools/call" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"echo\"," SB-APPEND
   META S\" }}" SB-APPEND SB$ ;


\ A modern tools/call of echo, id 13, under Mcp-Name reject; its status.
: NAME-POST ( -- n )
   13 ECHO-CALL {: h:CURL:handle s:str :}
   h s" Mcp-Name: reject" ADD s POST ;

: NAME-MISMATCH ( -- )
   s" a modern Mcp-Name naming another tool is -32020" T-LABEL
   NAME-POST
   400 S\" {\"jsonrpc\":\"2.0\",\"id\":13,\"error\":{\"code\":-32020,\"message\":\"Header mismatch\"}}"
   ANSWERED ;


\ An Mcp-Name line of 3n A's in base64.
: A-HEADER ( n ^VEC:vector<u8> -- )
   {: n:n v:^ :}
   s" Mcp-Name: =?base64?" v VEC:APPEND
   n 0 ?do s" QUFB" v VEC:APPEND loop
   s" ?=" v VEC:APPEND ;

\ A modern tools/call, id 6, of a tool named 3n A's.
: A-BODY ( n ^VEC:vector<u8> -- )
   {: n:n v:^ :}
   S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\"name\":\"" v VEC:APPEND
   n 0 ?do s" AAA" v VEC:APPEND loop
   SB-RESET S\" \"," SB-APPEND META S\" }}" SB-APPEND
   SB$ v VEC:APPEND ;

\ The reply is the unknown tool's, -32602, only when the header decodes to the
\ body's name. The default head limit answers 431 before MCP could read the
\ header, so the case has a start of its own.
: NAME-LONG ( -- )
   HTTP:HEAD-CAP {: was:n :}
   $4000 HTTP:HEAD-CAP!
   0 SERVE-ON
   s" a base64 Mcp-Name of 7200 bytes is decoded whole" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: line:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: body:^ :}
   2400 line A-HEADER
   2400 body A-BODY
   MODERN s" Mcp-Method: tools/call" ADD line VEC:BYTES ADD
   body VEC:BYTES POST
   SB-RESET 128 0 ?do s" A" SB-APPEND loop
   400 SB$ UNKNOWN-REPLY ANSWERED
   line VEC:DELETE
   body VEC:DELETE
   HTTP:STOP
   was HTTP:HEAD-CAP! ;


: NAME-ABSENT ( -- )
   s" a modern tools/call without Mcp-Name is -32020" T-LABEL
   14 ECHO-CALL POST
   400 S\" {\"jsonrpc\":\"2.0\",\"id\":14,\"error\":{\"code\":-32020,\"message\":\"Header mismatch\"}}"
   ANSWERED ;


\ A modern tools/list, id 15, whose _meta protocolVersion is 2025-11-25; its
\ status.
: META-POST ( -- n )
   MODERN s" Mcp-Method: tools/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":15,\"method\":\"tools/list\",\"params\":{" SB-APPEND
   S\" \"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2025-11-25\"," SB-APPEND
   S\" \"io.modelcontextprotocol/clientCapabilities\":{}}}}" SB-APPEND SB$ POST ;

: META-MISMATCH ( -- )
   s" a _meta protocolVersion other than the header's is -32020" T-LABEL
   META-POST
   400 S\" {\"jsonrpc\":\"2.0\",\"id\":15,\"error\":{\"code\":-32020,\"message\":\"Header mismatch\"}}"
   ANSWERED ;


: NO-CAPABILITIES ( -- )
   s" a modern request without clientCapabilities is 400 -32602" T-LABEL
   MODERN s" Mcp-Method: tools/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":16,\"method\":\"tools/list\",\"params\":{" SB-APPEND
   S\" \"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}" SB-APPEND
   SB$ POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":16,\"error\":{\"code\":-32602," SB-APPEND
   S\" \"message\":\"Client capabilities required\"}}" SB-APPEND
   400 SB$ ANSWERED ;


: SCALAR-META ( -- )
   s" a modern request whose _meta is no object is 400 -32602 naming params._meta" T-LABEL
   MODERN s" Mcp-Method: tools/list" ADD
   S\" {\"jsonrpc\":\"2.0\",\"id\":85,\"method\":\"tools/list\",\"params\":{\"_meta\":5}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":85,\"error\":{\"code\":-32602,\"message\":" SB-APPEND
   S\" \"`params._meta`: expected a JSON object; send params._meta as one object\"}}" SB-APPEND
   400 SB$ ANSWERED ;

: NO-PARAMS ( -- )
   s" a modern request without params is 400 -32602" T-LABEL
   MODERN s" Mcp-Method: tools/list" ADD
   S\" {\"jsonrpc\":\"2.0\",\"id\":17,\"method\":\"tools/list\"}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":17,\"error\":{\"code\":-32602," SB-APPEND
   S\" \"message\":\"Protocol version required\"}}" SB-APPEND
   400 SB$ ANSWERED ;


: MODERN-NOTIFICATION ( -- )
   s" a modern notification is 400 -32600 with no id" T-LABEL
   MODERN s" Mcp-Method: tools/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"method\":\"tools/list\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   400 S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32600,\"message\":\"Request id required\"}}"
   ANSWERED ;


: LEGACY-NOTIFIED ( -- )
   s" a legacy notification named initialize is accepted with no body" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"method\":\"initialize\",\"params\":{}}" POST
   202 s" " ANSWERED ;


: ARGUMENTS-NOT-OBJECT ( -- )
   s" arguments that are not an object are 400 -32602" T-LABEL
   LEGACY
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":18,\"method\":\"tools/call\"," SB-APPEND
   S\" \"params\":{\"name\":\"echo\",\"arguments\":5}}" SB-APPEND SB$ POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":18,\"error\":{\"code\":-32602," SB-APPEND
   S\" \"message\":\"`arguments`: expected a JSON object; send arguments as one object\"}}" SB-APPEND
   400 SB$ ANSWERED ;

: PARAMS-NOT-OBJECT ( -- )
   s" legacy params that are not an object are 400 -32602 naming params" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":87,\"method\":\"ping\",\"params\":[1]}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":87,\"error\":{\"code\":-32602," SB-APPEND
   S\" \"message\":\"`params`: expected a JSON object; send params as one object\"}}" SB-APPEND
   400 SB$ ANSWERED ;

\ A legacy tools/call with id n whose params name `name` twice.
: NAME-TWICE ( n -- str )
   {: id:n :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"tools/call\",\"params\":{\"name\":\"echo\",\"name\":\"echo\"}}" SB-APPEND
   SB$ ;

\ The reader's text for NAME-TWICE's body, either side of the repeated name.
: TWICE-HEAD ( -- str )
   s" 1:72: expected a member name not used before in this object, found `" ;
: TWICE-TAIL ( -- str ) s" `; remove the repeated member" ;

: NAME-REPEATED ( -- )
   s" params naming name twice are 400 -32600 with no id and the reader's text" T-LABEL
   LEGACY 83 NAME-TWICE POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32600,\"message\":\"" SB-APPEND
   TWICE-HEAD SB-APPEND S\" \\\"name\\\"" SB-APPEND TWICE-TAIL SB-APPEND
   S\" \"}}" SB-APPEND
   400 SB$ ANSWERED ;


: NOT-JSON-RESULT ( -- )
   s" a body giving a result text that is not JSON is answered -32603" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":19,\"method\":\"tools/call\",\"params\":{\"name\":\"raw\"}}" POST
   19 E-JSON-READ-MALFORMED FAULTED ;


: SILENT ( -- )
   s" a body that never gives its result is answered -32603" T-LABEL
   LEGACY
   S\" {\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"tools/call\",\"params\":{\"name\":\"silent\"}}" POST
   20 MCP:E-STATE FAULTED ;


: PING ( -- )
   s" a legacy ping answers an empty result" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"ping\"}" POST
   200 S\" {\"jsonrpc\":\"2.0\",\"id\":11,\"result\":{}}" ANSWERED ;


\ The widget resource's descriptor, as resources/list answers it.
: WIDGET-RESOURCE ( -- str )
   S\" {\"uri\":\"ui://test/widget.html\",\"name\":\"widget\",\"mimeType\":\"text/html;profile=mcp-app\",\"description\":\"A test widget.\",\"_meta\":{\"ui\":{\"csp\":{\"resourceDomains\":[\"https://cdn.test\"]}}}}" ;

\ A resource without _meta, as resources/list answers it.
: PLAIN ( -- str )
   S\" {\"uri\":\"ui://test/plain.html\",\"name\":\"plain\",\"mimeType\":\"text/html\"}" ;

: RESOURCE-ITEMS ( -- ) WIDGET-RESOURCE W+ s" ," W+ PLAIN W+ ;

\ Its page: a quote and a newline show the text's escaping.
: PAGE ( -- str ) S\" <p class=\"note\">Hi</p>\n" ;

\ The widget's resources/read contents, after the result's opening brace.
: W-CONTENTS ( -- )
   S\" \"contents\":[{\"uri\":\"ui://test/widget.html\",\"mimeType\":\"text/html;profile=mcp-app\"," W+
   S\" \"_meta\":{\"ui\":{\"csp\":{\"resourceDomains\":[\"https://cdn.test\"]}}}," W+
   S\" \"text\":\"<p class=\\\"note\\\">Hi</p>\\n\"}]" W+ ;


: RESOURCES-LIST ( -- )
   s" legacy resources/list shows each descriptor as registered" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":30,\"method\":\"resources/list\"}" POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":30,\"result\":{\"resources\":[" W+
   RESOURCE-ITEMS s" ]}}" W+
   200 W$ ANSWERED ;


: MODERN-RESOURCES ( -- )
   s" a modern resources/list adds resultType, cache scope and serverInfo" T-LABEL
   MODERN s" Mcp-Method: resources/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"resources/list\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":31,\"result\":{\"resultType\":\"complete\"," W+
   S\" \"resources\":[" W+ RESOURCE-ITEMS S\" ],\"ttlMs\":0,\"cacheScope\":\"private\"," W+
   W-SERVER S\" }}" W+
   200 W$ ANSWERED ;


: RESOURCE-READ ( -- )
   s" legacy resources/read answers the page with the descriptor's uri, mimeType and _meta"
   T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":32,\"method\":\"resources/read\",\"params\":{\"uri\":\"ui://test/widget.html\"}}" POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":32,\"result\":{" W+ W-CONTENTS s" }}" W+
   200 W$ ANSWERED ;


: PLAIN-READ ( -- )
   s" resources/read of a descriptor without _meta answers uri, mimeType and text" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":38,\"method\":\"resources/read\",\"params\":{\"uri\":\"ui://test/plain.html\"}}" POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":38,\"result\":{\"contents\":[{" W+
   S\" \"uri\":\"ui://test/plain.html\",\"mimeType\":\"text/html\",\"text\":\"<p></p>\"}]}}" W+
   200 W$ ANSWERED ;


: WIDGET-READ ( n str -- n )
   {: id:n name:str :}
   MODERN s" Mcp-Method: resources/read" ADD name ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":" SB-APPEND id FMT:SB-U
   S\" ,\"method\":\"resources/read\",\"params\":{\"uri\":\"ui://test/widget.html\"," SB-APPEND
   META S\" }}" SB-APPEND SB$ POST ;


: MODERN-READ ( -- )
   s" a modern resources/read whose Mcp-Name names params.uri answers the page" T-LABEL
   33 s" Mcp-Name: ui://test/widget.html" WIDGET-READ
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":33,\"result\":{\"resultType\":\"complete\"," W+
   W-CONTENTS S\" ,\"ttlMs\":0,\"cacheScope\":\"private\"," W+ W-SERVER s" }}" W+
   200 W$ ANSWERED ;


: READ-MISMATCH ( -- )
   s" a modern Mcp-Name naming another resource is -32020" T-LABEL
   34 s" Mcp-Name: ui://test/other.html" WIDGET-READ
   400 S\" {\"jsonrpc\":\"2.0\",\"id\":34,\"error\":{\"code\":-32020,\"message\":\"Header mismatch\"}}"
   ANSWERED ;


: UNKNOWN-RESOURCE ( -- )
   s" an unregistered uri is 404 -32002 with the uri as data" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":35,\"method\":\"resources/read\",\"params\":{\"uri\":\"ui://test/none.html\"}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":35,\"error\":{\"code\":-32002," SB-APPEND
   S\" \"message\":\"Resource not found\",\"data\":{\"uri\":\"ui://test/none.html\"}}}" SB-APPEND
   404 SB$ ANSWERED ;


: URI-NOT-STRING ( -- )
   s" a resources/read uri that is no string is 400 -32602" T-LABEL
   LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":36,\"method\":\"resources/read\",\"params\":{\"uri\":5}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":36,\"error\":{\"code\":-32602," SB-APPEND
   S\" \"message\":\"`uri`: expected a JSON string; send the resource's uri as a string\"}}" SB-APPEND
   400 SB$ ANSWERED ;


: TEMPLATES ( -- )
   s" a modern resources/templates/list answers no templates" T-LABEL
   MODERN s" Mcp-Method: resources/templates/list" ADD
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":37,\"method\":\"resources/templates/list\",\"params\":{" SB-APPEND
   META S\" }}" SB-APPEND SB$ POST
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":37,\"result\":{\"resultType\":\"complete\"," W+
   S\" \"resourceTemplates\":[],\"ttlMs\":0,\"cacheScope\":\"private\"," W+ W-SERVER s" }}" W+
   200 W$ ANSWERED ;


: ADD-ECHO ( -- )
   S\" {\"name\":\"echo\",\"description\":\"Echo the arguments.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: MCP:RESULT ;] MCP:ADD-TOOL ;

: ADD-REJECT ( -- )
   S\" {\"name\":\"reject\",\"description\":\"Reject every call.\",\"inputSchema\":{\"type\":\"object\",\"properties\":{}},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":false}}"
   [: drop s" nope" MCP:RESULT-ERROR ;] MCP:ADD-TOOL ;

: ADD-RAW ( -- )
   S\" {\"name\":\"raw\",\"description\":\"Answer text that is not JSON.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop s" not json" MCP:RESULT ;] MCP:ADD-TOOL ;

: ADD-SILENT ( -- )
   S\" {\"name\":\"silent\",\"description\":\"Never answer.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":[\"object\",\"null\"],\"items\":{\"type\":\"object\"}},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop ;] MCP:ADD-TOOL ;

: ADD-BIG ( -- )
   S\" {\"name\":\"big\",\"description\":\"Answer a long string.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"string\"},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop BIG BIG-U >str MCP:RESULT ;] MCP:ADD-TOOL ;

\ 64 MiB of a JSON string, mapped and filled by HUGE-CASE for the time it runs.
$4000000 constant HUGE-BYTES
1 TYPED-BUFFER HUGE-TEXT SPAN:span<u8>

: ADD-HUGE ( -- )
   S\" {\"name\":\"huge\",\"description\":\"Answer a 64 MiB string.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"string\"},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop 0 HUGE-TEXT @ SPAN:$ MCP:RESULT ;] MCP:ADD-TOOL ;

: ADD-STALL ( -- )
   S\" {\"name\":\"stall\",\"description\":\"Answer once released.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop 1 ENTERED atomic!
      [: RELEASED atomic@ 0<> ;] TEST-WAIT:POLL
      1 LEFT atomic!
      s" {}" MCP:RESULT ;] MCP:ADD-TOOL ;

\ A tool whose arguments are one string filter.
: ADD-STRICT ( -- )
   S\" {\"name\":\"strict\",\"description\":\"Answer a filter.\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"filter\":{\"type\":\"string\"}},\"required\":[\"filter\"],\"additionalProperties\":false},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop 1 STRICT-RAN atomic! S\" {\"ran\":true}" MCP:RESULT ;] MCP:ADD-TOOL ;

\ A tool whose argument day, when given, is a date.
: ADD-DATED ( -- )
   S\" {\"name\":\"dated\",\"description\":\"Answer a day.\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"day\":{\"type\":\"string\",\"format\":\"date\"}}},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop 1 DATED-RAN atomic! S\" {\"ran\":true}" MCP:RESULT ;] MCP:ADD-TOOL ;

\ A tool that echoes its arguments, one integer n.
: ADD-WHOLE ( -- )
   S\" {\"name\":\"whole\",\"description\":\"Echo a whole number.\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"n\":{\"type\":\"integer\"}}},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: MCP:RESULT ;] MCP:ADD-TOOL ;

\ left's and right's body: its result is {"name":<the name it is given>}.
: NAMED-BODY ( str str -- )
   nip {: name:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: S\" {\"name\":\"" v VEC:APPEND  name v VEC:APPEND
      S\" \"}" v VEC:APPEND  v VEC:BYTES MCP:RESULT ;]
   [: v VEC:DELETE ;] finally ;

: ADD-NAMED ( -- )
   LEFT-TOOL [: NAMED-BODY ;] MCP:ADD-TOOL-NAMED
   RIGHT-TOOL [: NAMED-BODY ;] MCP:ADD-TOOL-NAMED ;

: ADD-LATE ( -- )
   S\" {\"name\":\"late\",\"description\":\"Registered while serving.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: MCP:RESULT ;] MCP:ADD-TOOL ;


\ Keeps code's text where a case on another task reads it.
: KEEP ( n ^u8 ^n -- ) {: code:n buf:^ len:^ :}
   code REASON:TEXT$ {: t:str :}
   t STR:LEN KEPT-CAP min {: u:n :}
   t STR:DATA buf u BYTE-COPY  u len atomic! ;

: SHAPE-TRY ( str -- )
   [: dup MCP:RESULT ;] catch {: code:n :} drop
   code SHAPE-TEXT SHAPE-LEN KEEP
   code 0<> if code throw then ;


: ADD-SHAPE ( -- )
   S\" {\"name\":\"shape\",\"description\":\"Answer sources.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"typ\\u0065\":\"object\",\"properties\":{\"sources\":{\"type\":\"array\"}}},\"annotations\":{\"readOnlyHint\":true}}"
   [: s" flat" STR:CONTAINS? if s" []" else S\" {\"sources\":[\"a\"]}" then SHAPE-TRY ;]
   MCP:ADD-TOOL ;


: ADD-WIDGET ( -- ) WIDGET [: MCP:RESULT ;] MCP:ADD-TOOL ;
: ADD-PICK ( -- ) PICKER [: MCP:RESULT ;] MCP:ADD-TOOL ;
: ADD-DESCRIBED ( str -- ) [: MCP:RESULT ;] MCP:ADD-TOOL ;

\ events/list answers its params; events/subscribe answers -32015 with data;
\ events/unsubscribe counts its run and gives METHOD-ERROR data that is no object.
: ADD-METHODS ( -- )
   s" events/list" [: MCP:METHOD-PARAMS MCP:RESULT ;] MCP:ADD-METHOD
   s" events/subscribe"
   [: -32015 s" Callback endpoint error" S\" {\"reason\":\"timeout\"}" MCP:METHOD-ERROR ;]
   MCP:ADD-METHOD
   s" events/unsubscribe"
   [: 1 UNSUBSCRIBED atomic-add drop  -32015 s" Callback endpoint error" s" []" MCP:METHOD-ERROR ;]
   MCP:ADD-METHOD
   s" events" s" {}" MCP:ADD-CAPABILITY ;

: ADD-EMPTY ( str -- ) [: s" {}" MCP:RESULT ;] MCP:ADD-METHOD ;


: META-TRY ( str -- )
   [: dup S\" {\"ok\":true}" swap MCP:RESULT-META ;] catch {: code:n :} drop
   code META-TEXT META-LEN KEEP
   code 0<> if code throw then ;


\ The meta the framed tool returns for its arguments: a request cannot repeat a
\ member, so `twice` asks for a meta that does.
: FRAMED-META ( str -- str )
   dup s" flat" STR:CONTAINS? if drop s" []" exit then
   dup s" twice" STR:CONTAINS? if drop S\" {\"a\":1,\"a\":2}" exit then ;

: ADD-FRAMED ( -- )
   FRAMED [: FRAMED-META META-TRY ;] MCP:ADD-TOOL ;


: BLOCKS-TRY ( str -- )
   [: dup S\" {\"ok\":true}" swap MCP:RESULT-CONTENT ;] catch {: code:n :} drop
   code BLOCKS-TEXT BLOCKS-LEN KEEP
   code 0<> if code throw then ;


: BLOCKS-OF ( str -- str )
   {: args:str :}
   args s" pair" STR:CONTAINS? if PAIR exit then
   args s" said" STR:CONTAINS? if OWN-TEXT exit then
   args s" none" STR:CONTAINS? if s" [ ]" exit then
   args s" flat" STR:CONTAINS? if S\" {\"type\":\"image\"}" exit then
   args s" scalar" STR:CONTAINS? if S\" [{\"type\":\"text\",\"text\":\"a\"},1]" exit then
   args s" untyped" STR:CONTAINS? if S\" [{\"data\":\"x\"}]" exit then
   args s" numbered" STR:CONTAINS? if S\" [{\"type\":5}]" exit then
   args s" twice" STR:CONTAINS? if S\" [{\"type\":\"text\",\"type\":5}]" exit then
   S\" [{\"type\":" ;


: ADD-PICTURED ( -- ) PICTURED [: BLOCKS-OF BLOCKS-TRY ;] MCP:ADD-TOOL ;


: ADD-PAGE ( str -- ) s" <p></p>" MCP:ADD-RESOURCE ;

\ The last E-SCHEMA's text is exactly the one given.
: SAID ( str -- ) {: want:str :}
   MCP:E-SCHEMA REASON:TEXT$ want T$=
   REASON:RELEASE ;

: RESOURCE-REJECTIONS ( -- )
   s" ADD-RESOURCE rejects a descriptor without a uri" T-LABEL
   [: S\" {\"name\":\"x\",\"mimeType\":\"text/html\"}" ADD-PAGE ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:35: expected a member `uri`, found `}`; add `uri`" SAID
   s" ADD-RESOURCE rejects an empty uri" T-LABEL
   [: S\" {\"uri\":\"\",\"name\":\"x\",\"mimeType\":\"text/html\"}" ADD-PAGE ;] MCP:E-SCHEMA TTHROWSQ
   S\" descriptor 1:8: expected `uri` as a non-empty string, found `\"\"`; give `uri` a value" SAID
   s" ADD-RESOURCE rejects a uri that is no string" T-LABEL
   [: S\" {\"uri\":5,\"name\":\"x\",\"mimeType\":\"text/html\"}" ADD-PAGE ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:8: expected `uri` as a string, found `5`; write `uri` as a JSON string" SAID
   s" ADD-RESOURCE rejects a descriptor without a name" T-LABEL
   [: S\" {\"uri\":\"ui://x\",\"mimeType\":\"text/html\"}" ADD-PAGE ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:39: expected a member `name`, found `}`; add `name`" SAID
   s" ADD-RESOURCE rejects a descriptor without a mimeType" T-LABEL
   [: S\" {\"uri\":\"ui://x\",\"name\":\"x\"}" ADD-PAGE ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:27: expected a member `mimeType`, found `}`; add `mimeType`" SAID
   s" ADD-RESOURCE rejects a text that is not UTF-8" T-LABEL
   [: S\" {\"uri\":\"ui://x\",\"name\":\"x\",\"mimeType\":\"text/html\"}"
      S\" <p>\xff</p>" MCP:ADD-RESOURCE ;] MCP:E-SCHEMA TTHROWSQ
   s" page 1:4: expected UTF-8 text, found byte $FF; encode the page as UTF-8" SAID
   s" ADD-RESOURCE rejects a registered uri, escaped" T-LABEL
   [: S\" {\"uri\":\"ui://test/widget\\u002ehtml\",\"name\":\"x\",\"mimeType\":\"text/html\"}"
      ADD-PAGE ;] MCP:E-DUPLICATE TTHROWSQ ;


: URL ( str -- str )
   {: path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U path SB-APPEND SB$ ;

: ASK ( str str -- str bool )
   {: name:str args:str :}
   CLIENT @ name args TIME:FOREVER MCP:CALL ;

: JSON-HEADER ( HTTP:response -- )
   s" Content-Type" s" application/json" HTTP:HEADER! ;

\ tools/list in three pages, the middle one empty.
: PAGED-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer JSON-HEADER
   asked HTTP:BODY$ S\" \"cursor\":\"p2\"" STR:CONTAINS? if
      answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[ ],\"nextCursor\":\"p3\"}}"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"cursor\":\"p3\"" STR:CONTAINS? if
      answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[{\"name\":\"b\"}]}}"
      HTTP:BODY! exit
   then
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[{\"name\":\"a\"}],\"nextCursor\":\"p2\"}}"
   HTTP:BODY! ;

\ A result naming the Mcp-Name header as it arrived.
: NAMES-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked s" Mcp-Name" HTTP:HEADER-OF$ drop {: v:str :}
   0 NB-U !
   S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"name\":\"" NB+ v NB+ S\" \"}}" NB+
   answer JSON-HEADER
   answer NB NB-U @ >str HTTP:BODY! ;

\ A notification, then for a call a ping with the client's id, then the
\ response. "none" starts with a priming event, "twice" ends with a stray.
: EVENTS-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer s" Content-Type" s" text/event-stream" HTTP:HEADER!
   asked HTTP:BODY$ S\" \"name\":\"twice\"" STR:CONTAINS? if
      answer S\" data: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[],\"isError\":false,\"isError\":true}}\n\ndata: x\n\n"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"name\":\"stray\"" STR:CONTAINS? if
      answer S\" data: x\n\ndata: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[],\"isError\":false}}\n\ndata: y\n\n"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"name\":\"bad\"" STR:CONTAINS? if
      answer s\" data: \xFF\n\n" HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"name\":\"null\"" STR:CONTAINS? if
      answer S\" data: {\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32600,\"message\":\"Invalid Request\"}}\n\n"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"name\":\"mismatch\"" STR:CONTAINS? if
      answer S\" data: {\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":-32020,\"message\":\"Header mismatch\"}}\n\n"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"name\":\"none\"" STR:CONTAINS? if
      answer S\" id: 0\ndata:\n\ndata: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/message\"}\n\n"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ S\" \"name\":\"bare\"" STR:CONTAINS? if
      answer S\" data: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[],\"structuredContent\":null,\"isError\":false}}\n\n"
      HTTP:BODY! exit
   then
   asked HTTP:BODY$ s" tools/list" STR:CONTAINS? if
      answer S\" data: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/message\"}\n\nevent: message\ndata: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[{\"name\":\"s\"}]}}\n\n"
      HTTP:BODY! exit
   then
   answer S\" data: {\"jsonrpc\":\"2.0\",\"method\":\"notifications/message\"}\n\ndata: {\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}\n\ndata: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[],\"isError\":false}}\n\n"
   HTTP:BODY! ;

: TWICE-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   answer JSON-HEADER
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[],\"isError\":false,\"isError\":true}}"
   HTTP:BODY! ;

\ Appends the response member for the request's body: SWELL in the list, in big's
\ result and in fail's error, small for any other.
: SWELL-MEMBER+ ( str ^VEC:vector<u8> -- )
   {: body:str out:^ :}
   body s" tools/list" STR:CONTAINS? if
      S\" \"result\":{\"tools\":[{\"name\":\"reject\"},{\"name\":" out VEC:APPEND
      SWELL$ out VEC:APPEND  s" }]}" out VEC:APPEND exit
   then
   body S\" \"name\":\"big\"" STR:CONTAINS? if
      S\" \"result\":{\"content\":" out VEC:APPEND
      SWELL$ out VEC:APPEND  s" }" out VEC:APPEND exit
   then
   body S\" \"name\":\"fail\"" STR:CONTAINS? if
      S\" \"error\":{\"code\":-32015,\"message\":" out VEC:APPEND
      SWELL$ out VEC:APPEND  s" }" out VEC:APPEND exit
   then
   body S\" \"name\":\"reject\"" STR:CONTAINS? if
      S\" \"result\":{\"content\":[{\"type\":\"text\",\"text\":\"nope\"}],\"isError\":true}"
      out VEC:APPEND exit
   then
   S\" \"result\":{\"content\":[]}" out VEC:APPEND ;

\ SWELL-MEMBER+'s response as an event stream, so the client holds it in its
\ reply and message buffers both.
: SWELL-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer s" Content-Type" s" text/event-stream" HTTP:HEADER!
   answer [:
      dup S\" data: {\"jsonrpc\":\"2.0\",\"id\":1," rot VEC:APPEND
      dup asked HTTP:BODY$ swap SWELL-MEMBER+
      S\" }\n\n" swap VEC:APPEND ;] HTTP:BYTES! ;

\ A page with a nextCursor after PAGE-MS until PAGES-SENT reaches PAGES-END, then
\ at once the last, empty page, so a client that held each page to its limit ends.
: ENDLESS-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   answer JSON-HEADER
   PAGES-SENT atomic@ PAGES-END atomic@ >= if
      answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[]}}" HTTP:BODY! exit
   then
   1 PAGES-SENT atomic-add drop
   mono-ns PAGE-MS TIME:NS-PER-MS * +
   [: dup mono-ns <= ;] TEST-WAIT:POLL drop
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[],\"nextCursor\":\"more\"}}"
   HTTP:BODY! ;

\ A first page with a nextCursor after FIRST-PAGE-MS, then the last, empty page
\ once RELEASED is set and LATE-PAGE-MS, past what LATE-MS leaves, has passed.
: LATE-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer JSON-HEADER
   asked HTTP:BODY$ S\" \"cursor\":\"late\"" STR:CONTAINS? if
      mono-ns LATE-PAGE-MS TIME:NS-PER-MS * +
      1 ENTERED atomic!
      [: dup mono-ns <= RELEASED atomic@ 0<> and ;] TEST-WAIT:POLL drop
      1 LEFT atomic!
      answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[]}}" HTTP:BODY! exit
   then
   mono-ns FIRST-PAGE-MS TIME:NS-PER-MS * +
   [: dup mono-ns <= ;] TEST-WAIT:POLL drop
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[],\"nextCursor\":\"late\"}}"
   HTTP:BODY! ;

\ A first page with a nextCursor at once, then the last, empty page once
\ RELEASED is set.
: HELD-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer JSON-HEADER
   asked HTTP:BODY$ S\" \"cursor\":\"held\"" STR:CONTAINS? if
      1 ENTERED atomic!
      [: RELEASED atomic@ 0<> ;] TEST-WAIT:POLL
      1 LEFT atomic!
      answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[]}}" HTTP:BODY! exit
   then
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[],\"nextCursor\":\"held\"}}"
   HTTP:BODY! ;

\ /mcp, counting each request in HITS.
: COUNTED-ROUTE ( HTTP:request HTTP:response -- )
   1 HITS atomic-add drop MCP:HANDLE ;

\ An empty tools/list answered once the test sets RELEASED.
: SLOW-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   [: RELEASED atomic@ 0<> ;] TEST-WAIT:POLL
   1 LEFT atomic!
   answer JSON-HEADER
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"tools\":[]}}" HTTP:BODY! ;


: CLIENT-LIST ( -- )
   s" TOOLS answers every tool object in order" T-LABEL
   CLIENT @ TIME:FOREVER MCP:TOOLS W-RESET TOOL-ARRAY W$ T$= ;

: CLIENT-RESULT ( -- )
   s" CALL answers the result object, isError false" T-LABEL
   s" echo" S\" {\"a\":1}" ASK TFALSE
   W-RESET S\" {\"resultType\":\"complete\",\"content\":[]," W+
   S\" \"structuredContent\":{\"data\":{\"a\":1}},\"isError\":false," W+
   W-SERVER s" }" W+ W$ T$= ;

: CLIENT-BLOCKS ( -- )
   s" CALL answers a result whose content holds RESULT-CONTENT's content blocks" T-LABEL
   s" pictured" S\" {\"pair\":1}" ASK TFALSE
   W-RESET S\" {\"resultType\":\"complete\",\"content\":[" W+ PAIR-CONTENT W+
   S\" ],\"structuredContent\":{\"ok\":true},\"isError\":false," W+
   W-SERVER s" }" W+ W$ T$= ;

: CLIENT-FAULT ( -- )
   s" CALL answers a tool error's result, isError true" T-LABEL
   s" reject" s" {}" ASK TTRUE
   W-RESET S\" {\"resultType\":\"complete\",\"content\":[{\"type\":\"text\",\"text\":\"nope\"}]," W+
   S\" \"isError\":true," W+ W-SERVER s" }" W+ W$ T$= ;

: CLIENT-STRUCTURED ( -- )
   s" CALL-STRUCTURED answers the result's structuredContent" T-LABEL
   CLIENT @ s" echo" S\" {\"a\":1}" TIME:FOREVER MCP:CALL-STRUCTURED
   S\" {\"data\":{\"a\":1}}" T$= ;

: CLIENT-READ ( -- )
   s" READ answers the result object, its contents' text the page" T-LABEL
   CLIENT @ s" ui://test/widget.html" TIME:FOREVER MCP:READ
   W-RESET S\" {\"resultType\":\"complete\"," W+
   W-CONTENTS S\" ,\"ttlMs\":0,\"cacheScope\":\"private\"," W+ W-SERVER s" }" W+ W$ T$= ;

: CLIENT-BIG ( -- )
   s" a result past the first reply buffer arrives whole" T-LABEL
   s" big" s" {}" ASK TFALSE
   W-RESET S\" {\"resultType\":\"complete\",\"content\":[]," W+
   S\" \"structuredContent\":{\"data\":" W+
   BIG BIG-U >str W+ S\" },\"isError\":false," W+ W-SERVER s" }" W+ W$ T$= ;

\ A client's entry, its request vector and buffers, their first room and the
\ writer of REQUEST's request.
EXPORT MCP:LIVE
EXPORT MCP:REQUEST-VEC
EXPORT MCP:REPLY-BUF
EXPORT MCP:LIST-BUF
EXPORT MCP:MESSAGE-BUF
EXPORT MCP:FIRST-CAP
EXPORT MCP:METHOD-REQUEST

$400000 constant LARGE-BYTES
\ {"t":"aaa..."} of LARGE-BYTES bytes; the caller releases it with
\ MEM:FREE-SPAN.
: LARGE-ARGS ( -- SPAN:span<u8> )
   LARGE-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: args :}
   [char] a args SPAN:FILL
   S\" {\"t\":\"" args SPAN:COPY
   S\" \"}" args LARGE-BYTES 2 - SPAN:SKIP SPAN:COPY
   args ;

: CLIENT-LARGE ( -- )
   s" a call with 4 MiB of arguments leaves the request its first room" T-LABEL
   LARGE-ARGS {: args :}
   s" /large" URL MCP:OPEN {: c:MCP:client :}
   c s" big" args SPAN:$ TIME:FOREVER MCP:CALL TFALSE drop
   c LIVE REQUEST-VEC VEC:CAP FIRST-CAP T=
   s" a method's request with 4 MiB of params takes no doubled room" T-LABEL
   c LIVE s" big" args SPAN:$ METHOD-REQUEST
   c LIVE REQUEST-VEC VEC:CAP LARGE-BYTES FIRST-CAP + <= TTRUE
   c MCP:CLOSE  args MEM:FREE-SPAN ;

create LOG-PATH PATH-CAP allot      \ a case's stderr capture file
variable LOG-PATH-U
create LOG-B BUF:HDR-BYTES allot    \ the capture file's bytes, read back
$A constant LF

: LOG-PATH$ ( -- str ) LOG-PATH LOG-PATH-U @ >str ;

: LOG-INIT ( -- )
   s" mcp-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" LOG-PATH FS:JOIN-PATH LOG-PATH-U !
   LOG-B 1 BUF:N>BLEN BUF:INIT ;

\ The capture file's first bytes, as many as it held at the call, valid until
\ the next read. Server tasks append to the file while a case reads it, so a
\ read to its end could find more bytes than its size gave room for.
: LOG$ ( -- str )
   LOG-PATH$ FS:FILE-SIZE {: size:n :}
   LOG-B BUF:CLEAR
   LOG-B size BUF:N>BLEN BUF:GROW SPAN:$ {: dst:str :}
   LOG-PATH$ 0 dst STR:DATA size FS:READ-AT
   LOG-B BUF:SPAN$ BUF:BLEN>N >str ;

\ Whether the text, a line past its stamp, is an info line of mcp or http.
: SERVED? ( str -- bool )
   {: t:str :}
   t s" Z info mcp: " STR:STARTS-WITH?
   t s" Z info http: " STR:STARTS-WITH? or ;

\ The capture's lines, less each `<stamp> info mcp: ` and `<stamp> info http: `
\ line: the server in this process logs one for each message it dispatches,
\ and, after LOGGED-CASES' HTTP:LOG, one for each request.
: LINES ( -- n )
   LOG$ {: s:str :}
   0 s STR:LEN 0 ?do
      s STR:DATA i + c@ LF = if 1+ then
      i 0= if true else s STR:DATA i 1- + c@ LF = then if
         s STR:DATA i DATE:TIME-LEN 1- + +  s STR:LEN i - DATE:TIME-LEN 1- - >str
         SERVED? if 1- then
      then
   loop ;

: CAPTURED ( [ -- ] -- )
   LOG-PATH$ STDERR:CAPTURE
   [: STDERR:;CAPTURE ;] finally ;

\ The capture holds one line: MCP's account of a reply from this server, with
\ the rest after the host.
: REPLY-LOGGED ( str -- )
   {: rest:str :}
   LINES 1 T=
   SB-RESET s"  error mcp: reply from 127.0.0.1:" SB-APPEND
   HTTP:PORT FMT:SB-U s"  " SB-APPEND rest SB-APPEND
   LOG$ SB$ STR:CONTAINS? TTRUE ;

\ The server shares this process's fd 2, so its lines land in the capture.
: SERVER-LOGGED ( -- )
   s" tools/call and resources/read log their method and name, not arguments"
   T-LABEL
   [: LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":40,\"method\":\"tools/call\",\"params\":{\"name\":\"echo\",\"arguments\":{\"secret\":\"kept\"}}}" POST 200 T=
      LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":41,\"method\":\"resources/read\",\"params\":{\"uri\":\"ui://test/widget.html\"}}" POST 200 T= ;]
   CAPTURED
   LOG$ S\"  info mcp: tools/call echo\n" STR:CONTAINS? TTRUE
   LOG$ S\"  info mcp: resources/read ui://test/widget.html\n" STR:CONTAINS? TTRUE
   LOG$ s" kept" STR:CONTAINS? TFALSE ;

: CLIENT-UNKNOWN ( -- )
   s" an unknown tool is E-BAD-REQUEST stating the server's -32602 and the client serves the next call"
   T-LABEL
   [: [: s" nosuch" s" {}" ASK drop drop ;] MCP:E-BAD-REQUEST TTHROWSQ ;] CAPTURED
   MCP:E-BAD-REQUEST REASON:TEXT$
   s" JSON-RPC error -32602: Unknown tool: nosuch; if the client's list of test-server's tools names it, that list is out of date"
   T$=
   REASON:RELEASE
   s" echo" s" {}" ASK TFALSE drop ;

: CLIENT-INTERNAL ( -- )
   s" a tool body's throw is E-SERVER-ERROR stating the server's -32603 at status 500" T-LABEL
   [: [: s" raw" s" {}" ASK drop drop ;] MCP:E-SERVER-ERROR TTHROWSQ ;] CAPTURED
   MCP:E-SERVER-ERROR REASON:TEXT$ s" JSON-RPC error -32603: -3900 E-JSON-READ-MALFORMED: a bare word, a bad byte or a trailing comma for a value"
   T$=
   REASON:RELEASE ;

: CLIENT-READ-UNKNOWN ( -- )
   s" READ of an unknown uri is E-BAD-REQUEST stating the server's -32002, logged, and the client serves the next call"
   T-LABEL
   [: [: CLIENT @ s" ui://test/none.html" TIME:FOREVER MCP:READ drop ;]
      MCP:E-BAD-REQUEST TTHROWSQ ;] CAPTURED
   MCP:E-BAD-REQUEST REASON:TEXT$ s" JSON-RPC error -32002: Resource not found" T$=
   REASON:RELEASE
   s" is a JSON-RPC error: JSON-RPC error -32002: Resource not found: status 404"
   REPLY-LOGGED
   s" echo" s" {}" ASK TFALSE drop ;

: CLIENT-REQUEST ( -- )
   s" REQUEST answers a registered method's result, the params it sent beside its _meta" T-LABEL
   CLIENT @ s" events/list" S\" {\"a\":1}" TIME:FOREVER MCP:REQUEST
   W-RESET S\" {\"a\":1,\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"," W+
   S\" \"io.modelcontextprotocol/clientCapabilities\":{}}}" W+ W$ T$= ;

: CLIENT-REQUEST-ERROR ( -- )
   s" REQUEST of a method answering a JSON-RPC error is E-SERVER-ERROR stating it, logged, and the client serves the next call"
   T-LABEL
   [: [: CLIENT @ s" events/subscribe" s" {}" TIME:FOREVER MCP:REQUEST drop ;]
      MCP:E-SERVER-ERROR TTHROWSQ ;] CAPTURED
   MCP:E-SERVER-ERROR REASON:TEXT$ s" JSON-RPC error -32015: Callback endpoint error" T$=
   REASON:RELEASE
   s" is a JSON-RPC error: JSON-RPC error -32015: Callback endpoint error: status 200"
   REPLY-LOGGED
   s" echo" s" {}" ASK TFALSE drop ;

: CLIENT-TOOL-ERROR ( -- )
   s" CALL-STRUCTURED of an error result is E-TOOL-ERROR stating content[0].text, logged" T-LABEL
   [: [: CLIENT @ s" reject" s" {}" TIME:FOREVER MCP:CALL-STRUCTURED drop ;]
      MCP:E-TOOL-ERROR TTHROWSQ ;] CAPTURED
   MCP:E-TOOL-ERROR REASON:TEXT$ s" nope" T$=
   REASON:RELEASE
   LINES 1 T=
   LOG$ s"  error mcp: tool reject answered an error result: nope" STR:CONTAINS? TTRUE ;

: CLIENT-TIMEOUT ( -- )
   s" a call past its limit is E-TRANSFER and the client serves the next call" T-LABEL
   ARM
   [: [: CLIENT @ s" stall" s" {}" 300 >MS MCP:CALL drop drop ;]
      MCP:E-TRANSFER TTHROWSQ ;] CAPTURED
   s" the call past its limit logs curl's timeout once, tagged mcp" T-LABEL
   LINES 1 T=
   SB-RESET s"  warn mcp: exchange with 127.0.0.1:" SB-APPEND
   HTTP:PORT FMT:SB-U s"  failed: curl 28: Timeout was reached" SB-APPEND
   LOG$ SB$ STR:CONTAINS? TTRUE
   1 RELEASED atomic!
   CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE drop SETTLE ;

: ROOM-FIRST ( ^n -- ) BUF:CAP@ BUF:BLEN>N FIRST-CAP T= ;

\ ROUTE-CLIENT holds no more than its first room.
: ROOMS-FIRST ( -- )
   ROUTE-CLIENT @ LIVE {: idx:n :}
   idx REQUEST-VEC VEC:CAP FIRST-CAP T=
   idx REPLY-BUF ROOM-FIRST
   idx LIST-BUF ROOM-FIRST
   idx MESSAGE-BUF ROOM-FIRST ;

: SWELL-SMALL ( -- )
   ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE
   S\" {\"content\":[]}" T$= ;

: SWELL-LIST ( -- str )
   ROUTE-CLIENT @ TIME:FOREVER MCP:TOOLS ;

\ The text is SWELL between the head and the tail.
: SWELLED ( str str str -- )
   {: got:str head:str tail:str :}
   got STR:LEN  head STR:LEN SWELL-U + tail STR:LEN +  T=
   got head STR:STARTS-WITH? TTRUE
   got STR:DATA head STR:LEN + SWELL-U >str SWELL$ STR:= TTRUE
   got tail STR:ENDS-WITH? TTRUE ;

\ CLIENT's calls between an answer and its reading take and give back room of
\ their own, which an answer in room given back too soon would share.
: CLIENT-ROOMS ( -- )
   s" /swell" URL MCP:OPEN ROUTE-CLIENT !
   s" the call after a large list leaves every buffer its first room" T-LABEL
   SWELL-LIST {: list:str :}
   s" big" s" {}" ASK TFALSE drop
   list S\" [{\"name\":\"reject\"},{\"name\":" s" }]" SWELLED
   SWELL-SMALL ROOMS-FIRST
   s" the call after a large reply leaves every buffer its first room" T-LABEL
   ROUTE-CLIENT @ s" big" s" {}" TIME:FOREVER MCP:CALL TFALSE {: reply:str :}
   s" big" s" {}" ASK TFALSE drop
   reply S\" {\"content\":" s" }" SWELLED
   SWELL-SMALL ROOMS-FIRST
   s" the call after a large error leaves every buffer its first room" T-LABEL
   [: [: ROUTE-CLIENT @ s" fail" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-SERVER-ERROR TTHROWSQ ;] CAPTURED
   REASON:RELEASE
   SWELL-SMALL ROOMS-FIRST
   s" a call that throws before it sends leaves every buffer its first room" T-LABEL
   SWELL-LIST drop
   [: ROUTE-CLIENT @ s" echo" s" {}" 0 >MS MCP:CALL drop drop ;]
   MCP:E-TRANSFER TTHROWSQ
   ROOMS-FIRST
   s" CALL-STRUCTURED logs the name it was given out of a large list" T-LABEL
   [: [: ROUTE-CLIENT @ SWELL-LIST STR:DATA 10 + 6 >str s" {}" TIME:FOREVER
         MCP:CALL-STRUCTURED drop ;] MCP:E-TOOL-ERROR TTHROWSQ ;] CAPTURED
   REASON:RELEASE
   LOG$ s"  error mcp: tool reject answered an error result: nope" STR:CONTAINS? TTRUE
   ROUTE-CLIENT @ MCP:CLOSE ;

8000001 constant PAST-CURL-INPUT          \ CURL_MAX_INPUT_LENGTH + 1

\ The capture of one call on a client of the URL, which must fail with one
\ logged line; valid until the next read.
: FAILED-ON ( str -- str )
   MCP:OPEN ROUTE-CLIENT !
   [: [: ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-TRANSFER TTHROWSQ ;] CAPTURED
   ROUTE-CLIENT @ MCP:CLOSE
   LINES 1 T=  LOG$ ;

: SECRET-CUT ( str -- )
   {: s:str :}
   s s"  warn mcp: exchange with 127.0.0.1:1 failed: curl " STR:CONTAINS? TTRUE
   s s" user" STR:CONTAINS? TFALSE
   s s" SECRET" STR:CONTAINS? TFALSE
   s s" api_key" STR:CONTAINS? TFALSE
   s s" /mcp" STR:CONTAINS? TFALSE ;

: HOST-HIDDEN ( str -- )
   {: s:str :}
   s s"  warn mcp: exchange failed: curl " STR:CONTAINS? TTRUE
   s s" user" STR:CONTAINS? TFALSE
   s s" PASS" STR:CONTAINS? TFALSE
   s s" WORD" STR:CONTAINS? TFALSE ;

\ Port 1 rejects the connection.
: CLIENT-SECRET ( -- )
   s" a failed exchange logs the URL's host, not its userinfo or query" T-LABEL
   s" http://user:SECRET@127.0.0.1:1/mcp?api_key=KEY" FAILED-ON SECRET-CUT
   s" an uppercase scheme's userinfo is cut too" T-LABEL
   s" HTTP://user:SECRET@127.0.0.1:1/mcp?api_key=KEY" FAILED-ON SECRET-CUT
   s" a password holding /, ? or # leaves the line without a host" T-LABEL
   s" http://user:PASS/WORD@127.0.0.1:1/mcp" FAILED-ON HOST-HIDDEN
   s" http://user:PASS?WORD@127.0.0.1:1/mcp" FAILED-ON HOST-HIDDEN
   s" http://user:PASS#WORD@127.0.0.1:1/mcp" FAILED-ON HOST-HIDDEN ;

\ http://u:LONGPW@127.0.0.1:1/ padded to PAST-CURL-INPUT bytes; the caller
\ releases it with MEM:FREE-SPAN.
: LONG-URL ( -- SPAN:span<u8> )
   PAST-CURL-INPUT MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: url :}
   [char] a url SPAN:FILL
   s" http://u:LONGPW@127.0.0.1:1/" url SPAN:COPY
   url ;

: CLIENT-LONG ( -- )
   s" a URL libcurl does not set logs curl 43 with its host, not its userinfo"
   T-LABEL
   LONG-URL {: url :}
   url SPAN:$ FAILED-ON {: s:str :}
   s s"  warn mcp: exchange with 127.0.0.1:1 failed: curl 43: "
   STR:CONTAINS? TTRUE
   s s" LONGPW" STR:CONTAINS? TFALSE
   url MEM:FREE-SPAN ;

: CLIENT-PAGES ( -- )
   s" TOOLS follows nextCursor across pages" T-LABEL
   s" /paged" URL MCP:OPEN {: paged:MCP:client :}
   paged TIME:FOREVER MCP:TOOLS S\" [{\"name\":\"a\"},{\"name\":\"b\"}]" T$=
   paged MCP:CLOSE ;

: CLIENT-NAMES ( -- )
   s" Mcp-Name is plain for visible ASCII, else base64" T-LABEL
   s" /names" URL MCP:OPEN {: named:MCP:client :}
   named s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE S\" {\"name\":\"echo\"}" T$=
   named s" say hi" s" {}" TIME:FOREVER MCP:CALL TFALSE
   S\" {\"name\":\"=?base64?c2F5IGhp?=\"}" T$=
   named MCP:CLOSE ;

: CLIENT-EVENTS ( -- )
   s" /events" URL MCP:OPEN ROUTE-CLIENT !
   s" TOOLS takes the response past a notification event" T-LABEL
   ROUTE-CLIENT @ TIME:FOREVER MCP:TOOLS S\" [{\"name\":\"s\"}]" T$=
   s" CALL takes the response past a notification and a request event" T-LABEL
   ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE
   S\" {\"content\":[],\"isError\":false}" T$=
   s" CALL takes the response past events that are not JSON-RPC" T-LABEL
   ROUTE-CLIENT @ s" stray" s" {}" TIME:FOREVER MCP:CALL TFALSE
   S\" {\"content\":[],\"isError\":false}" T$=
   s" a stream with no response is E-RESPONSE and the client serves the next call" T-LABEL
   [: [: ROUTE-CLIENT @ s" none" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-RESPONSE TTHROWSQ ;] CAPTURED
   s" has no event answering the request: status 200" REPLY-LOGGED
   ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE drop
   s" an event that is not UTF-8 is E-RESPONSE and the client serves the next call" T-LABEL
   [: [: ROUTE-CLIENT @ s" bad" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-RESPONSE TTHROWSQ ;] CAPTURED
   s" is an event stream that is not UTF-8: status 200" REPLY-LOGGED
   ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE drop
   s" an event holding a JSON-RPC -32600 error with the null id is E-BAD-REQUEST stating it" T-LABEL
   [: [: ROUTE-CLIENT @ s" null" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-BAD-REQUEST TTHROWSQ ;] CAPTURED
   MCP:E-BAD-REQUEST REASON:TEXT$ s" JSON-RPC error -32600: Invalid Request" T$=
   REASON:RELEASE
   s" an event holding MCP's -32020 error for the request is E-BAD-REQUEST stating it" T-LABEL
   [: [: ROUTE-CLIENT @ s" mismatch" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-BAD-REQUEST TTHROWSQ ;] CAPTURED
   MCP:E-BAD-REQUEST REASON:TEXT$ s" JSON-RPC error -32020: Header mismatch" T$=
   REASON:RELEASE
   s" CALL-STRUCTURED of a result without structuredContent is E-RESPONSE" T-LABEL
   [: [: ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL-STRUCTURED drop ;]
      MCP:E-RESPONSE TTHROWSQ ;] CAPTURED
   s" has no structuredContent: status 200" REPLY-LOGGED
   s" CALL-STRUCTURED of a structuredContent that is not an object is E-RESPONSE" T-LABEL
   [: [: ROUTE-CLIENT @ s" bare" s" {}" TIME:FOREVER MCP:CALL-STRUCTURED drop ;]
      MCP:E-RESPONSE TTHROWSQ ;] CAPTURED
   s" has a structuredContent that is not an object: status 200" REPLY-LOGGED
   ROUTE-CLIENT @ MCP:CLOSE ;

: CLIENT-TWICE ( -- )
   s" a reply naming isError twice is E-RESPONSE, logged with the reader's text" T-LABEL
   s" /twice" URL MCP:OPEN ROUTE-CLIENT !
   [: [: ROUTE-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-RESPONSE TTHROWSQ ;] CAPTURED
   W-RESET s" is not JSON-RPC: 1:64: expected a member name not used before in this object, " W+
   S\" found `\"isError\"`; remove the repeated member: status 200" W+
   W$ REPLY-LOGGED
   ROUTE-CLIENT @ MCP:CLOSE ;

: CLIENT-EVENT-TWICE ( -- )
   s" an event naming isError twice is E-RESPONSE, logged with the reader's text" T-LABEL
   s" /events" URL MCP:OPEN ROUTE-CLIENT !
   [: [: ROUTE-CLIENT @ s" twice" s" {}" TIME:FOREVER MCP:CALL drop drop ;]
      MCP:E-RESPONSE TTHROWSQ ;] CAPTURED
   W-RESET s" is not JSON-RPC: 1:64: expected a member name not used before in this object, " W+
   S\" found `\"isError\"`; remove the repeated member: status 200" W+
   W$ REPLY-LOGGED
   ROUTE-CLIENT @ MCP:CLOSE ;

: CLIENT-LIST-TIMEOUT ( -- )
   s" a tools/list past its limit is E-TRANSFER and the client serves the next call" T-LABEL
   ARM
   s" /slow" URL MCP:OPEN ROUTE-CLIENT !
   [: ROUTE-CLIENT @ 300 >MS MCP:TOOLS drop ;] MCP:E-TRANSFER TTHROWSQ
   1 RELEASED atomic!
   ROUTE-CLIENT @ TIME:FOREVER MCP:TOOLS s" []" T$=
   ROUTE-CLIENT @ MCP:CLOSE SETTLE ;

: CLIENT-LIST-PAGES-TIMEOUT ( -- )
   s" pages each inside its limit but past it together are E-TRANSFER" T-LABEL
   s" /endless" URL MCP:OPEN ROUTE-CLIENT !
   PAGES-SENT atomic@ ENDLESS-PAGES + PAGES-END atomic!
   [: ROUTE-CLIENT @ LIST-MS >MS MCP:TOOLS drop ;] MCP:E-TRANSFER TTHROWSQ
   s" the client then serves a TOOLS to the last page" T-LABEL
   0 PAGES-END atomic!
   ROUTE-CLIENT @ TIME:FOREVER MCP:TOOLS s" []" T$=
   ROUTE-CLIENT @ MCP:CLOSE ;

: CLIENT-LIST-LATE-PAGE ( -- )
   s" a page after a slow one gets only what is left of TOOLS's limit" T-LABEL
   ARM 1 RELEASED atomic!
   s" /late" URL MCP:OPEN ROUTE-CLIENT !
   [: ROUTE-CLIENT @ LATE-MS >MS MCP:TOOLS drop ;] MCP:E-TRANSFER TTHROWSQ
   s" the client then serves a TOOLS to the last page" T-LABEL
   ROUTE-CLIENT @ TIME:FOREVER MCP:TOOLS s" []" T$=
   ROUTE-CLIENT @ MCP:CLOSE SETTLE ;


: STALL-CALL ( -- ) STALL-CLIENT @ s" stall" s" {}" TIME:FOREVER MCP:CALL drop drop ;
: STALL-CLOSE ( -- ) STALL-CLIENT @ MCP:CLOSE 1 CLOSED atomic! ;
: STALL-WORK ( -- ) [: STALL-CALL ;] [: STALL-CLOSE ;] finally ;

\ The task halted inside CALL closes its client in its own cleanup.
: CLIENT-HALTED ( -- )
   s" CLOSE of a call halted mid-receive" T-LABEL
   ARM 0 CLOSED atomic!
   s" /mcp" URL MCP:OPEN STALL-CLIENT !
   ['] STALL-WORK STALLER TASK:ACTIVATE
   ENTERED 1 STALLER TEST-WAIT:FOR-CELL
   STALLER TASK:HALT
   STALLER TASK:JOIN MATCH result ok OF ENDOF err OF ENDOF ;MATCH E-TASK-NO-RESULT T=
   1 RELEASED atomic! SETTLE
   CLOSED atomic@ 1 T=
   s" CLOSE rejects a closed client" T-LABEL
   [: STALL-CLIENT @ MCP:CLOSE ;] MCP:E-STATE TTHROWSQ
   s" a closed client is rejected once OPEN reuses its entry" T-LABEL
   s" /mcp" URL MCP:OPEN CLIENT !
   [: STALL-CLIENT @ MCP:CLOSE ;] MCP:E-STATE TTHROWSQ
   CLIENT @ MCP:CLOSE ;

: CANCEL-STORE ( [ -- ] -- ) catch CANCEL-CODE atomic! ;
: CANCEL-CALL ( -- ) [: STALL-CALL ;] CANCEL-STORE ;
: CANCEL-TOOLS ( -- ) [: ROUTE-CLIENT @ TIME:FOREVER MCP:TOOLS drop ;] CANCEL-STORE ;

\ Runs the call on STALLER and stops the client once the server has its
\ request: the call ends E-TRANSFER while the server still holds it.
: CANCELLED ( [ -- ] MCP:client [ MCP:client -- ] -- )
   {: work who:MCP:client stop :}
   ARM RUNNING CANCEL-CODE atomic!
   work STALLER TASK:ACTIVATE
   ENTERED 1 STALLER TEST-WAIT:FOR-CELL
   who stop execute
   [: CANCEL-CODE atomic@ RUNNING <> ;] TEST-WAIT:POLL
   CANCEL-CODE atomic@ MCP:E-TRANSFER T=
   STALLER TASK:JOIN MATCH result ok OF drop ENDOF err OF drop ENDOF ;MATCH
   1 RELEASED atomic! SETTLE ;


\ The connection's task stays in /held's second page until RELEASED:
\ REQUEST-STOP ends the client's side alone.
: CLIENT-STOP-PAGE ( -- )
   s" REQUEST-STOP during TOOLS's second page ends it with E-TRANSFER"
   T-LABEL
   s" /held" URL MCP:OPEN ROUTE-CLIENT !
   ['] CANCEL-TOOLS ROUTE-CLIENT @ ['] MCP:REQUEST-STOP CANCELLED
   ROUTE-CLIENT @ MCP:CLOSE ;

: STOP-CALL ( -- ) STALL-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL drop drop ;
: STOP-TOOLS ( -- ) STALL-CLIENT @ TIME:FOREVER MCP:TOOLS drop ;

\ A stopped client's CALL and TOOLS throw at once: /counted has had no
\ request past the hits it had.
: STOP-REJECTED ( n -- )
   {: hits:n :}
   ['] STOP-CALL MCP:E-TRANSFER TTHROWSQ
   ['] STOP-TOOLS MCP:E-TRANSFER TTHROWSQ
   HITS atomic@ hits T= ;

\ Every entry is free, so the second OPEN gives the stopped client's entry.
: CLIENT-STOP ( -- )
   s" REQUEST-STOP of an idle client: CALL and TOOLS throw, sending nothing"
   T-LABEL
   0 HITS atomic!
   s" /counted" URL MCP:OPEN STALL-CLIENT !
   STALL-CLIENT @ MCP:REQUEST-STOP
   0 STOP-REJECTED
   STALL-CLIENT @ MCP:CLOSE
   s" a client OPEN gives the stopped one's entry calls normally" T-LABEL
   s" /counted" URL MCP:OPEN STALL-CLIENT !
   STALL-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE drop
   HITS atomic@ 1 T=
   s" REQUEST-STOP during a CALL ends it with E-TRANSFER" T-LABEL
   [: ['] CANCEL-CALL STALL-CLIENT @ ['] MCP:REQUEST-STOP CANCELLED ;] CAPTURED
   s" the stopped CALL logs nothing but the server's info line" T-LABEL
   LINES 0 T=
   s" then CALL and TOOLS throw, sending nothing" T-LABEL
   2 STOP-REJECTED
   STALL-CLIENT @ MCP:CLOSE
   s" REQUEST-STOP rejects a closed client" T-LABEL
   [: STALL-CLIENT @ MCP:REQUEST-STOP ;] MCP:E-STATE TTHROWSQ ;

: PASSED-CALL ( -- )
   [: STALL-CLIENT @ s" echo" s" {}" 0 >MS MCP:CALL drop drop ;]
   MCP:E-TRANSFER TTHROWSQ ;

: PASSED-TOOLS ( -- )
   [: STALL-CLIENT @ 0 >MS MCP:TOOLS drop ;] MCP:E-TRANSFER TTHROWSQ ;

: PASSED-READ ( -- )
   [: STALL-CLIENT @ s" ui://test/widget.html" 0 >MS MCP:READ drop ;]
   MCP:E-TRANSFER TTHROWSQ ;

\ A limit of 0 has passed: CALL, TOOLS and READ throw, and /counted has had
\ no request; a negative one, TIME:FOREVER, is no limit.
: CLIENT-PASSED ( -- )
   s" a limit of 0 is E-TRANSFER, sending nothing" T-LABEL
   0 HITS atomic!
   s" /counted" URL MCP:OPEN STALL-CLIENT !
   PASSED-CALL
   PASSED-TOOLS
   PASSED-READ
   HITS atomic@ 0 T=
   s" a CALL with no limit, TIME:FOREVER, completes" T-LABEL
   STALL-CLIENT @ s" echo" s" {}" TIME:FOREVER MCP:CALL TFALSE drop
   HITS atomic@ 1 T=
   STALL-CLIENT @ MCP:CLOSE ;

TYPED-VARIABLE NEVER MCP:client

\ Every entry is free, so a zero client must not match a free entry's 0.
: CLIENT-NEVER ( -- )
   s" CLOSE rejects a client OPEN never gave" T-LABEL
   [: NEVER @ MCP:CLOSE ;] MCP:E-STATE TTHROWSQ ;


: CLIENT-CASES ( -- )
   CURL:LOOP-START LOG-INIT SERVER-LOGGED
   s" /mcp" URL MCP:OPEN CLIENT !
   CLIENT-LIST CLIENT-RESULT CLIENT-BLOCKS CLIENT-FAULT CLIENT-STRUCTURED CLIENT-READ
   CLIENT-UNKNOWN CLIENT-INTERNAL CLIENT-READ-UNKNOWN CLIENT-REQUEST CLIENT-REQUEST-ERROR
   CLIENT-TOOL-ERROR
   CLIENT-BIG CLIENT-LARGE CLIENT-ROOMS CLIENT-TIMEOUT CLIENT-SECRET CLIENT-LONG CLIENT-PAGES
   CLIENT-NAMES CLIENT-EVENTS CLIENT-TWICE CLIENT-EVENT-TWICE CLIENT-LIST-TIMEOUT CLIENT-LIST-PAGES-TIMEOUT
   CLIENT-LIST-LATE-PAGE
   CLIENT @ MCP:CLOSE
   CLIENT-HALTED CLIENT-STOP-PAGE CLIENT-STOP CLIENT-PASSED CLIENT-NEVER
   s" no transfer is left in flight" T-LABEL
   [: CURL:LOOP-STOP ;] catch 0 T= ;


600 constant LIFE-S                 \ how far past now a token's exp lies
variable PORT                       \ the open phase's port, which /keys's URL names
$40 constant URL-CAP
URL-CAP BUFFER: KEYS-URL
variable KEYS-URL-U

$1000 constant TOKEN-CAP
TOKEN-CAP SPAN-BUFFER: TOKEN
variable TOKEN-U
$800 constant KEY-SET-CAP
KEY-SET-CAP SPAN-BUFFER: KEY-SET
variable KEY-SET-U

\ The bytes copied into the span at off; answers the offset past them.
: PUT ( str SPAN:span<u8> n -- n )
   {: s:str dest off:n :}
   s STR:DATA dest off s STR:LEN SPAN:SUB SPAN:$ STR:DATA s STR:LEN BYTE-COPY
   off s STR:LEN + ;

: KEY-SET+ ( str -- ) KEY-SET KEY-SET-U @ PUT KEY-SET-U ! ;
: KEY-SET$ ( -- str ) KEY-SET 0 KEY-SET-U @ SPAN:SUB SPAN:$ ;

: KEY-SET-FILL ( -- )
   0 KEY-SET-U !
   S\" {\"keys\":[{\"kty\":\"RSA\",\"kid\":\"a\",\"use\":\"sig\",\"alg\":\"RS256\",\"n\":\"" KEY-SET+
   JWS-FIXTURE:MODULUS$ KEY-SET+
   S\" \",\"e\":\"" KEY-SET+ JWS-FIXTURE:EXPONENT$ KEY-SET+
   S\" \"}]}" KEY-SET+ ;

: TOKEN+ ( str -- ) TOKEN TOKEN-U @ PUT TOKEN-U ! ;
: TOKEN$ ( -- str ) TOKEN 0 TOKEN-U @ SPAN:SUB SPAN:$ ;

: ENCODED+ ( str -- )
   TOKEN TOKEN-U @ TOKEN-CAP TOKEN-U @ - SPAN:SUB BASE64:ENCODE-URL
   TOKEN-U @ + TOKEN-U ! ;

\ The signature over TOKEN, in a vector this word makes and deletes, as the
\ token's third segment.
: SIGNATURE+ ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: JWS-FIXTURE:PEM$ TOKEN$ v CRYPTO:RS256-SIGN
      s" ." TOKEN+ v VEC:BYTES ENCODED+ ;]
   [: v VEC:DELETE ;] finally ;

\ A current token in TOKEN for the caller's azp and oid.
: MINT ( str str -- )
   {: azp:str oid:str :}
   SB-RESET S\" {\"iss\":\"https://issuer.test\",\"aud\":\"api://mcp-test\",\"exp\":" SB-APPEND
   epoch-seconds LIFE-S + FMT:SB-INT
   S\" ,\"azp\":\"" SB-APPEND azp SB-APPEND
   S\" \",\"oid\":\"" SB-APPEND oid SB-APPEND S\" \"}" SB-APPEND
   0 TOKEN-U !
   S\" {\"alg\":\"RS256\",\"kid\":\"a\"}" ENCODED+ s" ." TOKEN+ SB$ ENCODED+
   SIGNATURE+ ;

: ZEN ( -- ) s" zen-app" s" o-1" MINT ;
: OWNER ( -- ) s" owner-app" s" o-2" MINT ;

: BEARING ( CURL:handle -- CURL:handle )
   SB-RESET s" Authorization: Bearer " SB-APPEND TOKEN$ SB-APPEND SB$ ADD ;


: GUARDED-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked answer BEARER:ADMIT? if asked answer MCP:HANDLE then ;

: DENIED-ROUTE ( HTTP:request HTTP:response -- ) nip 403 HTTP:STATUS! ;
: BUSY-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   answer 503 HTTP:STATUS!  answer s" Content-Type" s" text/event-stream" HTTP:HEADER! ;
: ELSEWHERE-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   answer 503 HTTP:STATUS!  answer s" Content-Type" s" application/json" HTTP:HEADER!
   answer S\" {\"jsonrpc\":\"2.0\",\"id\":999,\"error\":{\"code\":-32603,\"message\":\"elsewhere\"}}"
   HTTP:BODY! ;
: LIMITED-ROUTE ( HTTP:request HTTP:response -- ) nip 429 HTTP:STATUS! ;
: TEAPOT-ROUTE ( HTTP:request HTTP:response -- )
   nip {: answer:HTTP:response :}
   answer 418 HTTP:STATUS!  answer s" short and stout" HTTP:BODY! ;
: KEYS-ROUTE ( HTTP:request HTTP:response -- ) nip KEY-SET$ HTTP:BODY! ;

\ Hides echo, the first tool listed, and secret from every caller but owner-app.
: OWNER-ONLY ( str -- bool )
   {: s:str :}
   s s" echo" STR:= s s" secret" STR:= or 0= if true exit then
   s" azp" BEARER:CLAIM$ 0= if drop false exit then
   s" owner-app" STR:= ;

: ADD-SECRET ( -- )
   S\" {\"name\":\"secret\",\"description\":\"Answer the owner.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop s" {}" MCP:RESULT ;] MCP:ADD-TOOL ;

\ A claim the caller lacks shows as an empty string.
: CLAIM+ ( str -- ) BEARER:CLAIM$ drop NB+ ;

: ADD-WHOAMI ( -- )
   S\" {\"name\":\"whoami\",\"description\":\"Answer the caller's claims.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: drop 0 NB-U !
      S\" {\"azp\":\"" NB+ s" azp" CLAIM+ S\" \",\"oid\":\"" NB+ s" oid" CLAIM+ S\" \"}" NB+
      NB NB-U @ >str MCP:RESULT ;] MCP:ADD-TOOL ;


: SECRET-ENTRY ( -- )
   S\" ,{\"name\":\"secret\",\"description\":\"Answer the owner.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+ s" {}" OUTPUT s" true}}" W+ ;

: WHOAMI-ENTRY ( -- )
   S\" ,{\"name\":\"whoami\",\"description\":\"Answer the caller's claims.\"," W+
   S\" \"inputSchema\":{\"type\":\"object\"}," W+ s" {}" OUTPUT s" true}}" W+ ;

: LIST-HEAD ( -- ) W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":10,\"result\":{\"tools\":[" W+ ;
: LIST-START ( -- ) LIST-HEAD ECHO-ITEM s" ," W+ LATER-ITEMS ;
: LISTED ( -- n ) LEGACY BEARING S\" {\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"tools/list\"}" POST ;

: HIDDEN-LIST ( -- )
   s" tools/list leaves out the tools the hook rejects the caller, the first listed among them" T-LABEL
   ZEN LISTED LIST-HEAD LATER-ITEMS WHOAMI-ENTRY s" ]}}" W+
   200 W$ ANSWERED ;

: HIDDEN-CALL ( -- )
   s" tools/call of a hidden tool answers as an unknown one" T-LABEL
   ZEN LEGACY BEARING
   S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\"name\":\"secret\"}}" POST
   400 s" secret" UNKNOWN-REPLY ANSWERED ;

: OWNER-LIST ( -- )
   s" tools/list shows the tool to the caller the hook admits" T-LABEL
   OWNER LISTED LIST-START SECRET-ENTRY WHOAMI-ENTRY s" ]}}" W+
   200 W$ ANSWERED ;

: OWNER-CALL ( -- )
   s" tools/call runs the tool for the caller the hook admits" T-LABEL
   OWNER LEGACY BEARING
   S\" {\"jsonrpc\":\"2.0\",\"id\":23,\"method\":\"tools/call\",\"params\":{\"name\":\"secret\"}}" POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":23,\"result\":{\"content\":[]," SB-APPEND
   S\" \"structuredContent\":{\"data\":{}},\"isError\":false}}" SB-APPEND
   200 SB$ ANSWERED ;


: WHOAMI-CALL ( -- ) CLIENT @ s" whoami" s" {}" TIME:FOREVER MCP:CALL drop drop ;

: CAPTURED-CALL ( -- ) ['] WHOAMI-CALL CAPTURED ;

\ A call on a client of the URL throws the code and logs one line, the rest
\ after the host.
: URL-THROWS ( str n str -- )
   {: s:str code:n rest:str :}
   s MCP:OPEN CLIENT !
   ['] CAPTURED-CALL code TTHROWSQ
   CLIENT @ MCP:CLOSE
   rest REPLY-LOGGED ;

: PATH-THROWS ( str n str -- )
   {: s:str code:n rest:str :}
   s URL code rest URL-THROWS ;

\ 203.0.113.1 is TEST-NET-3; the client is never called.
: INSECURE-TOKEN ( -- )
   s" TOKEN! on plain http to another host is E-INSECURE; an empty one is not" T-LABEL
   s" http://203.0.113.1/mcp" MCP:OPEN {: c:MCP:client :}
   [: c s" t" MCP:TOKEN! ;] MCP:E-INSECURE TTHROWSQ
   MCP:E-INSECURE REASON:TEXT$ s" found http to 203.0.113.1" STR:CONTAINS? TTRUE
   REASON:RELEASE
   c s" " MCP:TOKEN!
   c MCP:CLOSE
   s" TOKEN! on a URL URI cannot read throws URI's code through REASON" T-LABEL
   s" http://127.0.0.1@evil.example/mcp" MCP:OPEN {: u:MCP:client :}
   [: u s" t" MCP:TOKEN! ;] E-URI-HOST TTHROWSQ
   E-URI-HOST REASON:TEXT$ {: why:str :}
   why s" MCP:TOKEN!: the client's URL: " STR:STARTS-WITH? TTRUE
   REASON:RELEASE
   u s" " MCP:TOKEN!
   u MCP:CLOSE ;

: GUARDED-CLIENT ( -- )
   CURL:LOOP-START
   s" /mcp" URL MCP:OPEN CLIENT !
   s" a client without a token is E-DENIED" T-LABEL
   ['] CAPTURED-CALL MCP:E-DENIED TTHROWSQ
   s" rejected the client: status 401" REPLY-LOGGED
   s" TOKEN! sends the token on TOOLS and CALL" T-LABEL
   ZEN CLIENT @ TOKEN$ MCP:TOKEN!
   OWNER
   CLIENT @ TIME:FOREVER MCP:TOOLS
   W-RESET s" [" W+ LATER-ITEMS WHOAMI-ENTRY s" ]" W+ W$ T$=
   s" whoami" s" {}" ASK TFALSE
   W-RESET S\" {\"resultType\":\"complete\",\"content\":[]," W+
   S\" \"structuredContent\":{\"data\":{\"azp\":\"zen-app\",\"oid\":\"o-1\"}},\"isError\":false," W+
   W-SERVER s" }" W+ W$ T$=
   s" TOKEN! of an empty text sends none" T-LABEL
   CLIENT @ s" " MCP:TOKEN!
   ['] CAPTURED-CALL MCP:E-DENIED TTHROWSQ
   CLIENT @ MCP:CLOSE
   s" a 403 is E-DENIED" T-LABEL
   s" /denied" MCP:E-DENIED s" rejected the client: status 403" PATH-THROWS
   s" a 503 event stream with no event answering the request is E-UNAVAILABLE" T-LABEL
   s" /busy" MCP:E-UNAVAILABLE s" reports the server unavailable: status 503" PATH-THROWS
   s" a 503 JSON-RPC error for another request is E-UNAVAILABLE" T-LABEL
   s" /elsewhere" MCP:E-UNAVAILABLE s" reports the server unavailable: status 503" PATH-THROWS
   s" a 429 whose body is not JSON-RPC is E-UNAVAILABLE" T-LABEL
   s" /limited" MCP:E-UNAVAILABLE s" reports the server unavailable: status 429" PATH-THROWS
   s" a 418 is E-RESPONSE, logged with its body" T-LABEL
   s" /teapot" MCP:E-RESPONSE s" is not a success: status 418 body: short and stout" PATH-THROWS
   s" the log line leaves out the URL's userinfo" T-LABEL
   SB-RESET s" http://user:SECRET@127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U
   s" /denied" SB-APPEND SB$ MCP:E-DENIED s" rejected the client" URL-THROWS
   LOG$ s" user" STR:CONTAINS? TFALSE
   LOG$ s" SECRET" STR:CONTAINS? TFALSE
   INSECURE-TOKEN
   s" TOKEN! rejects a closed client" T-LABEL
   [: CLIENT @ s" t" MCP:TOKEN! ;] MCP:E-STATE TTHROWSQ
   s" no transfer is left in flight" T-LABEL
   [: CURL:LOOP-STOP ;] catch 0 T= ;


\ Keeps the open phase's port and names /keys on it, while HTTP serves.
: KEEP-PORT ( -- )
   HTTP:PORT PORT !
   s" /keys" URL {: s:str :}
   s STR:DATA KEYS-URL s STR:LEN BYTE-COPY s STR:LEN KEYS-URL-U ! ;

\ ISSUER! and VISIBLE! are rejected while HTTP serves, so the server starts again
\ on the port /keys's URL names: ADMIT? fetches /keys from this same server.
: PROTECTED-CASES ( -- )
   TEST-BEARER:NO-BOUNDS
   KEEP-PORT
   HTTP:STOP
   HTTP:ROUTES-RESET
   s" GET" s" /keys" [: KEYS-ROUTE ;] HTTP:ROUTE
   s" POST" s" /mcp" [: GUARDED-ROUTE ;] HTTP:ROUTE
   s" POST" s" /denied" [: DENIED-ROUTE ;] HTTP:ROUTE
   s" POST" s" /busy" [: BUSY-ROUTE ;] HTTP:ROUTE
   s" POST" s" /elsewhere" [: ELSEWHERE-ROUTE ;] HTTP:ROUTE
   s" POST" s" /limited" [: LIMITED-ROUTE ;] HTTP:ROUTE
   s" POST" s" /teapot" [: TEAPOT-ROUTE ;] HTTP:ROUTE
   KEY-SET-FILL
   s" https://issuer.test" s" api://mcp-test" KEYS-URL KEYS-URL-U @ >str BEARER:ISSUER!
   ['] OWNER-ONLY MCP:VISIBLE!
   ADD-SECRET ADD-WHOAMI
   PORT @ SERVE-ON
   s" VISIBLE! while HTTP serves throws E-STATE" T-LABEL
   [: ['] OWNER-ONLY MCP:VISIBLE! ;] MCP:E-STATE TTHROWSQ
   HIDDEN-LIST HIDDEN-CALL OWNER-LIST OWNER-CALL GUARDED-CLIENT ;


TYPED-VARIABLE REPLIES ^VEC:vector<u8>   \ SERVE-CASES makes and deletes it

\ MCP:ANSWER of the body's message into REPLIES holding a mark, so the reply
\ shows the mark when ANSWER does not clear it.
: ANSWER-ROUTE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   REPLIES @ {: v:^ :}
   v 0 VEC:RESIZE
   62 v VEC:PUSH c!
   asked HTTP:BODY$ s" view-7" v MCP:ANSWER
   answer JSON-HEADER
   answer v VEC:BYTES HTTP:BODY! ;

: ANSWER-OPEN ( -- CURL:handle )
   s" /answer" s" Content-Type: application/json" s" Accept: application/json"
   OPEN-PATH ;

: ANSWER-CALL ( -- )
   s" ANSWER of a tools/call writes the text HANDLE sends for it" T-LABEL
   MODERN s" Mcp-Method: tools/call" ADD s" Mcp-Name: echo" ADD
   ECHO-A1 POST 200 T=
   W-RESET BODY$ W+
   ANSWER-OPEN ECHO-A1 POST
   200 W$ ANSWERED ;

\ A modern call of strict with a filters member, in SB.
: STRICT-MODERN ( -- str )
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":73,\"method\":\"tools/call\",\"params\":" SB-APPEND
   S\" {\"name\":\"strict\"" SB-APPEND FILTERS SB-APPEND s" ," SB-APPEND
   META S\" }}" SB-APPEND SB$ ;

: ANSWER-STRICT ( -- )
   s" ANSWER of a call whose arguments break the inputSchema writes HANDLE's tool error" T-LABEL
   0 STRICT-RAN atomic!
   MODERN s" Mcp-Method: tools/call" ADD s" Mcp-Name: strict" ADD
   STRICT-MODERN POST
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":73,\"result\":{\"resultType\":\"complete\"," SB-APPEND
   S\" \"content\":[{\"type\":\"text\",\"text\":\"" SB-APPEND FILTERS-TEXT SB-APPEND
   S\" \"}],\"isError\":true," SB-APPEND SERVER S\" }}" SB-APPEND
   W-RESET SB$ W+
   200 W$ ANSWERED
   ANSWER-OPEN STRICT-MODERN POST
   200 W$ ANSWERED
   STRICT-RAN atomic@ 0 T= ;

: ANSWER-NOTIFIED ( -- )
   s" ANSWER of a notification empties the vector's old text" T-LABEL
   ANSWER-OPEN S\" {\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}" POST
   200 s" " ANSWERED ;

: ANSWER-ENVELOPE ( -- )
   s" ANSWER of a message that is not JSON-RPC writes -32600" T-LABEL
   ANSWER-OPEN S\" {\"jsonrpc\":\"1.0\",\"id\":9,\"method\":\"ping\"}" POST
   200 ENVELOPE-REPLY ANSWERED
   s" ANSWER of a message that is not JSON writes -32700" T-LABEL
   ANSWER-OPEN S\" {\"jsonrpc\":" POST
   200 S\" {\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32700,\"message\":\"1:12: expected a value, found the end of the input; write the rest of the document, closing each open array with `]` and object with `}`\"}}"
   ANSWERED ;

: ANSWER-UNKNOWN ( -- )
   s" ANSWER of a call of an unregistered tool writes -32602" T-LABEL
   ANSWER-OPEN
   S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\"name\":\"none\"}}" POST
   200 s" none" UNKNOWN-REPLY ANSWERED ;


\ A tool error whose text is in an arena released before the body returns.
: FREED-ERROR ( -- )
   s" freed text" {: t:str :}
   ARENA:NEW {: a:^ :}
   a t STR:LEN ARENA:ALLOC {: p:^ pu:n :}
   t STR:DATA p t STR:LEN BYTE-COPY
   p pu >str MCP:RESULT-ERROR
   a ARENA:RELEASE ;

\ The reason "stated" throws with: a server path no caller may be shown.
: STATED-PATH ( -- str ) s" /tmp/originals/41" ;

: KEYED-RESULT ( -- ) S\" {\"done\":true}" S\" {\"m\":1}" MCP:RESULT-META ;

TYPED-VARIABLE GONE-ASKED HTTP:request   \ /gone's request, which keyed's "gone" watches
variable GONE-ENTERED

\ A tool error once /gone's client has left, as a body that stops for a
\ departed client gives one.
: GONE-ERROR ( -- )
   1 GONE-ENTERED atomic!
   [: GONE-ASKED @ HTTP:CLIENT-GONE? ;] TEST-WAIT:POLL
   s" the client left" MCP:RESULT-ERROR ;

\ "freed" gives FREED-ERROR, "gone" GONE-ERROR, "stated" throws with STATED-PATH as
\ its reason, a "late" key (quoted: "later" holds late) throws after its result,
\ "now" answers at once.
: KEYED-BODY ( str -- )
   {: args:str :}
   args s" freed" STR:CONTAINS? if FREED-ERROR exit then
   args s" gone" STR:CONTAINS? if GONE-ERROR exit then
   args s" stated" STR:CONTAINS? if
      REASON:OPEN STATED-PATH REASON:APPEND MCP:E-STATE REASON:STOP
   then
   args S\" \"late\"" STR:CONTAINS? if KEYED-RESULT MCP:E-STATE throw then
   args s" now" STR:CONTAINS? if KEYED-RESULT exit then ;

: ADD-KEYED ( -- )
   S\" {\"name\":\"keyed\",\"description\":\"Answer as the key in its arguments says.\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{},\"annotations\":{\"readOnlyHint\":true}}"
   [: KEYED-BODY ;] MCP:ADD-TOOL ;

: KEYED-LEGACY ( str -- str )
   {: args:str :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"method\":\"tools/call\",\"params\":" SB-APPEND
   S\" {\"name\":\"keyed\",\"arguments\":" SB-APPEND args SB-APPEND S\" }}" SB-APPEND SB$ ;

: ANSWER-FAULT ( -- )
   s" ANSWER of a body's throw after its result writes -32603 in its place and returns" T-LABEL
   ANSWER-OPEN S\" {\"late\":1}" KEYED-LEGACY POST 200 60 MCP:E-STATE FAULT-BODY ANSWERED ;

: ANSWER-CASES ( -- )
   ANSWER-CALL ANSWER-STRICT ANSWER-NOTIFIED ANSWER-ENVELOPE ANSWER-UNKNOWN ANSWER-FAULT ;


: REQ-HEAD ( -- str ) s" Z info http: req " ;
: ANSWER-HEAD ( -- str ) s" Z info mcp: req " ;
: ERROR-HEAD ( -- str ) s" Z error mcp: req " ;
: DEBUG-HEAD ( -- str ) s" Z debug mcp: req " ;

\ Where the line holding the offset starts.
: LINE-START ( str -- n )
   {: s:str :}
   s STR:LEN begin dup 0 > while
      dup 1- s STR:DATA + c@ LF = if exit then
      1-
   repeat ;

\ Whether the text is digits and `-` after its `r`.
: REQ-ID? ( str -- bool )
   {: s:str :}
   s STR:LEN 2 < if false exit then
   s STR:DATA c@ [char] r <> if false exit then
   s STR:LEN 1 ?do
      s STR:DATA i + c@ dup [char] 0 >= over [char] 9 <= and swap [char] - = or
      0= if false unloop exit then
   loop true ;

\ Where the text holds the rest, or -1 after a failed check.
: REST-AT ( str str -- n )
   STR:FIND-SUB MATCH option
      some OF {: at:idx :} at IDX>N ENDOF
      none OF s" no line holds the rest" T-FAIL-AS -1 ENDOF
   ;MATCH ;

\ The id of the `<stamp><head><id>` line of the text that holds the offset,
\ the id running up to the offset.
: ID-AT$ ( ^u8 str n -- str )
   {: a:^ head:str at:n :}
   a at >str LINE-START DATE:TIME-LEN 1- + {: start:n :}
   a start + at start - >str head STR:STARTS-WITH? TTRUE
   start head STR:LEN + {: from:n :}
   a from + at from - 0 max >str ;

\ The id of the text's `<stamp><head><id><rest>` line, rest from the space
\ after the id through LF; empty when there is none.
: LINE-ID$ ( str str str -- str )
   {: s:str head:str rest:str :}
   s rest REST-AT {: at:n :}
   at 0< if s" " exit then
   s STR:DATA head at ID-AT$
   dup REQ-ID? TTRUE ;

\ How many digits start the text.
: DIGITS-LEN ( str -- n )
   {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ STR:DIGIT? 0= if i unloop exit then loop
   s STR:LEN ;

\ Whether the text starts ` in <digits> us` and LF.
: TIMED? ( str -- bool )
   {: s:str :}
   s"  in " {: in:str :}
   s in STR:STARTS-WITH? 0= if false exit then
   s STR:DATA in STR:LEN + s STR:LEN in STR:LEN - >str {: b:str :}
   b DIGITS-LEN {: len:n :}
   len 0= if false exit then
   b STR:DATA len + b STR:LEN len - >str S\"  us\n" STR:STARTS-WITH? ;

\ Where the text holds the rest followed by ` in <digits> us` and LF, or -1
\ after a failed check.
: TIMED-AT ( str str -- n )
   {: s:str rest:str :}
   s rest REST-AT {: at:n :}
   at 0< if -1 exit then
   at rest STR:LEN + {: end:n :}
   s STR:DATA end + s STR:LEN end - >str TIMED? TTRUE
   at ;

\ The id of the text's `<stamp><head><id><rest> in <n> us` line, rest from
\ the space after the id; empty when there is none.
: HEAD-ID$ ( str str str -- str )
   {: s:str head:str rest:str :}
   s rest TIMED-AT {: at:n :}
   at 0< if s" " exit then
   s STR:DATA head at ID-AT$ ;

\ HEAD-ID$ of the `<stamp> info mcp: req ` line ANSWER writes.
: INFO-ID$ ( str str -- str )
   {: s:str rest:str :}
   s ANSWER-HEAD rest HEAD-ID$ ;

: FROM ( str n -- str ) {: s:str n:n :} s STR:DATA n + s STR:LEN n - >str ;

\ The text past its start of the first text, digits and the second text,
\ and whether it starts so.
: PAST ( str str str -- str bool )
   {: s:str pre:str post:str :}
   s pre STR:STARTS-WITH? 0= if s false exit then
   s pre STR:LEN FROM {: b:str :}
   b DIGITS-LEN {: len:n :}
   b len FROM {: c:str :}
   len 0<> c post STR:STARTS-WITH? and 0= if s false exit then
   c post STR:LEN FROM true ;

\ Whether the text starts ` <digits> us in <digits> ms` and LF.
: NOTE-TIMED? ( str -- bool )
   s"  " s"  us in " PAST 0= if drop false exit then
   s" " S\"  ms\n" PAST nip ;

\ Where the text holds the rest followed by ` <digits> us in <digits> ms` and
\ LF, or -1 after a failed check.
: NOTE-AT ( str str -- n )
   {: s:str rest:str :}
   s rest REST-AT {: at:n :}
   at 0< if -1 exit then
   s at rest STR:LEN + FROM NOTE-TIMED? TTRUE
   at ;

\ The text up to its first space.
: FIRST-WORD ( str -- str )
   {: s:str :}
   s s"  " STR:FIND-SUB MATCH option
      some OF {: at:idx :} s STR:DATA at IDX>N >str ENDOF
      none OF s ENDOF
   ;MATCH ;

\ The id, `r` and its digits, of the text's `<stamp> info http: req <id> `
\ access line whose last note is the rest and the microseconds.
: REQ-ID$ ( str str -- str )
   {: s:str rest:str :}
   s rest NOTE-AT {: at:n :}
   at 0< if s" " else s STR:DATA REQ-HEAD at ID-AT$ FIRST-WORD then
   dup REQ-ID? TTRUE ;

\ The text's `<stamp> info http: req <id> ` access line from its head up to its
\ LF; empty after a failed check when there is none.
: ACCESS-LINE$ ( str str -- str )
   {: s:str id:str :}
   W-RESET REQ-HEAD W+ id W+ s"  " W+
   s W$ REST-AT {: at:n :}
   at 0< if s" " exit then
   s at FROM {: b:str :}
   b S\" \n" STR:FIND-SUB MATCH option
      some OF {: end:idx :} b STR:DATA end IDX>N >str ENDOF
      none OF b ENDOF
   ;MATCH ;

\ CAPTURED, kept open until it holds the rest: HTTP writes the request's
\ access line, its note included, after the answer the client reads.
: ACCESS-CAPTURED ( [ -- ] str -- )
   {: q rest:str :}
   [: q execute
      [: LOG$ rest STR:CONTAINS? ;] TEST-WAIT:POLL ;]
   CAPTURED ;

: REQ-LOGGED ( str -- )
   {: rest:str :}
   LOG$ rest REQ-ID$ drop ;

\ LOG$ holds the rest on a `<stamp> error mcp: req <id>` line.
: ERROR-LOGGED ( str -- )
   {: rest:str :}
   LOG$ ERROR-HEAD rest HEAD-ID$ REQ-ID? TTRUE ;

: ECHO-LEGACY ( -- str )
   S\" {\"jsonrpc\":\"2.0\",\"id\":80,\"method\":\"tools/call\",\"params\":{\"name\":\"echo\",\"arguments\":{\"a\":1}}}" ;

: LOGGED-ECHO ( -- )
   s" MCP:LOG logs a tools/call with ok" T-LABEL
   s" , mcp tools/call echo -> ok" {: rest:str :}
   [: LEGACY ECHO-LEGACY POST 200 T= ;] rest ACCESS-CAPTURED
   rest REQ-LOGGED
   LOG$ S\" Z info mcp: tools/call echo\n" STR:CONTAINS? TFALSE
   s" under HTTP:LOG a message's info account is its note alone" T-LABEL
   LOG$ ANSWER-HEAD STR:CONTAINS? TFALSE ;

\ Run before HTTP:LOG.
: LOGGED-OWN ( -- )
   s" without HTTP:LOG a message's info account is a line of its own" T-LABEL
   [: LEGACY ECHO-LEGACY POST 200 T= ;] CAPTURED
   LOG$ ANSWER-HEAD s"  tools/call echo -> ok" HEAD-ID$ REQ-ID? TTRUE ;

\ The text holds the rest on an info line and, under its id, a debug line
\ with the tool error's text.
: ERROR-TEXTED ( str str str -- )
   {: e:str rest:str text:str :}
   e rest REQ-ID$ {: id:str :}
   W-RESET s"  tool error: " W+ text W+ S\" \n" W+
   e DEBUG-HEAD W$ LINE-ID$ id T$= ;

: STRICT-ERROR ( -- ) LEGACY 81 FILTERS STRICT-CALL POST 200 T= ;

\ The rest of strict's access line.
: STRICT-REST ( -- str ) s" , mcp tools/call strict -> tool error" ;

: LOGGED-STRICT ( -- )
   s" MCP:LOG logs a schema rejection as a tool error" T-LABEL
   [: STRICT-ERROR ;] STRICT-REST ACCESS-CAPTURED
   STRICT-REST REQ-LOGGED
   LOG$ FILTERS-TEXT STR:CONTAINS? TFALSE ;

: LOGGED-UNKNOWN ( -- )
   s" MCP:LOG logs an unknown tool's JSON-RPC error" T-LABEL
   W-RESET s" , mcp tools/call none -> error -32602: Unknown tool: none; " W+
   s" if the client's list of test-server's tools names it, that list is out of date" W+
   W$ {: rest:str :}
   [: LEGACY S\" {\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\",\"params\":{\"name\":\"none\"}}" POST 400 T= ;]
   rest ACCESS-CAPTURED
   rest REQ-LOGGED ;

: LOGGED-TWICE ( -- )
   s" MCP:LOG logs params naming name twice as -32600 with no method and no text" T-LABEL
   s" , mcp - -> error -32600" {: rest:str :}
   [: LEGACY 84 NAME-TWICE POST 400 T= ;] rest ACCESS-CAPTURED
   rest REQ-LOGGED
   LOG$ TWICE-HEAD STR:CONTAINS? TFALSE ;

: LOGGED-METHOD ( -- )
   s" MCP:LOG logs a method's JSON-RPC error with its message" T-LABEL
   s" , mcp events/subscribe -> error -32015: Callback endpoint error" {: rest:str :}
   [: LEGACY 97 SUBSCRIBE POST 200 T= ;] rest ACCESS-CAPTURED
   rest REQ-LOGGED ;

: LOGGED-NOTIFIED ( -- )
   s" MCP:LOG logs a legacy notification as notified" T-LABEL
   s" , mcp notifications/initialized -> notified" {: rest:str :}
   [: LEGACY S\" {\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}" POST 202 T= ;]
   rest ACCESS-CAPTURED
   rest REQ-LOGGED ;

: FREED-CALL ( -- ) LEGACY S\" {\"freed\":1}" KEYED-LEGACY POST 200 T= ;

\ The rest of keyed's access line for FREED-CALL.
: FREED-REST ( -- str ) s" , mcp tools/call keyed -> tool error" ;

: LOGGED-FREED ( -- )
   s" MCP:LOG logs a tool error whose text the body freed" T-LABEL
   [: FREED-CALL ;] FREED-REST ACCESS-CAPTURED
   FREED-REST REQ-LOGGED
   LOG$ s" freed text" STR:CONTAINS? TFALSE ;

\ /mcp, its request kept in GONE-ASKED for keyed's "gone".
: GONE-ROUTE ( HTTP:request HTTP:response -- )
   over GONE-ASKED !  MCP:HANDLE ;

\ A TCP4 call's status, which must be ok.
: OK-TCP ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop s" a TCP4 call failed" T-FAIL-AS ENDOF
   ;MATCH ;

\ A call posted to /gone over a bare connection, which is left open and unread.
: GONE-OPEN ( str -- TCP4:connection )
   {: msg:str :}
   W-RESET S\" POST /gone HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n" W+
   S\" Accept: application/json, text/event-stream\r\nMCP-Protocol-Version: 2025-11-25\r\n" W+
   s" Content-Length: " W+  msg STR:LEN FMT:INT$ W+  S\" \r\n\r\n" W+  msg W+
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF TCP4:ERRNO>N throw ENDOF
   ;MATCH {: conn:TCP4:connection :}
   conn W$ TCP4:WRITE OK-TCP  conn ;

\ A call whose body sets GONE-ENTERED, its connection closed once the body runs.
: GONE-CALL ( str -- )
   0 GONE-ENTERED !
   GONE-OPEN {: conn:TCP4:connection :}
   [: GONE-ENTERED atomic@ 0<> ;] TEST-WAIT:POLL
   conn TCP4:CLOSE OK-TCP ;

\ The rest of keyed's access line for GONE-CALL, and its start, which the
\ capture waits for so that any other outcome fails.
: GONE-REST ( -- str ) s" , mcp tools/call keyed -> client gone" ;
: KEYED-HEAD ( -- str ) s" , mcp tools/call keyed -> " ;

: LOGGED-GONE ( -- )
   s" MCP:LOG logs a call whose client left as client gone, not its tool error" T-LABEL
   [: S\" {\"gone\":1}" KEYED-LEGACY GONE-CALL ;] KEYED-HEAD ACCESS-CAPTURED
   GONE-REST REQ-LOGGED ;

: LOGGED-LATE ( -- )
   s" MCP:LOG logs a throw after the result as a fault at error" T-LABEL
   [: LEGACY S\" {\"late\":1}" KEYED-LEGACY POST 60 MCP:E-STATE FAULTED ;]
   CAPTURED
   W-RESET S\"  tools/call keyed -> fault " W+
   MCP:E-STATE FAULT-W+
   W$ ERROR-LOGGED ;

: STATED-CALL ( -- )
   LEGACY S\" {\"stated\":1}" KEYED-LEGACY POST 60 MCP:E-STATE FAULTED ;

: LOGGED-STATED ( -- )
   s" a body's stated reason, a path, is its fault line's text, never its -32603 message" T-LABEL
   [: STATED-CALL ;] CAPTURED
   W-RESET S\"  tools/call keyed -> fault " W+
   STATED-PATH MCP:E-STATE STATED-W+
   W$ ERROR-LOGGED ;

\ A legacy POST to /capped, chunked: only its read finds the body past the cap.
: CAPPED ( -- CURL:handle )
   s" /capped" s" Content-Type: application/json"
   s" Accept: application/json, text/event-stream" OPEN-PATH
   s" MCP-Protocol-Version: 2025-11-25" ADD
   s" Transfer-Encoding: chunked" ADD ;

: LOGGED-CAPPED ( -- )
   s" a body past the route's cap is HTTP's 413, its line at info naming the rejection" T-LABEL
   s" , mcp - -> rejected 413" {: rest:str :}
   [: CAPPED ECHO-LEGACY POST 413 T= ;] rest ACCESS-CAPTURED
   BODY$ s" body_too_large" STR:CONTAINS? TTRUE
   rest REQ-LOGGED ;

: WARN-HEAD ( -- str ) s" Z warn mcp: req " ;

\ The capture holds one line but info ones: a warn line holding the rest
\ under a request's id.
: WARNED ( str -- )
   {: rest:str :}
   LINES 1 T=
   LOG$ WARN-HEAD rest LINE-ID$ drop ;

: LOGGED-METHOD-MISMATCH ( -- )
   s" MCP:LOG warns of an Mcp-Method other than the method, with both" T-LABEL
   [: METHOD-POST 400 T= ;] CAPTURED
   W-RESET S\"  header mismatch: Mcp-Method \"tools/list\" vs method " W+
   S\" \"server/discover\"\n" W+ W$ WARNED ;

: LOGGED-NAME-MISMATCH ( -- )
   s" MCP:LOG warns of an Mcp-Name other than params.name, with both" T-LABEL
   [: NAME-POST 400 T= ;] CAPTURED
   S\"  header mismatch: Mcp-Name \"reject\" vs name \"echo\"\n" WARNED ;

: LOGGED-META-MISMATCH ( -- )
   s" MCP:LOG warns of a _meta protocolVersion other than the header's, with both" T-LABEL
   [: META-POST 400 T= ;] CAPTURED
   W-RESET S\"  header mismatch: MCP-Protocol-Version \"2026-07-28\" vs " W+
   S\" io.modelcontextprotocol/protocolVersion \"2025-11-25\"\n" W+ W$ WARNED ;

\ A tools/list, id 27, with no MCP-Protocol-Version; its status.
: UNVERSIONED-POST ( -- n )
   OPEN S\" {\"jsonrpc\":\"2.0\",\"id\":27,\"method\":\"tools/list\"}" POST ;

: LOGGED-VERSION-ABSENT ( -- )
   s" MCP:LOG warns of a request other than initialize with no MCP-Protocol-Version" T-LABEL
   [: UNVERSIONED-POST 400 T= ;] CAPTURED
   S\"  header mismatch: MCP-Protocol-Version absent vs method \"tools/list\"\n" WARNED ;

: LOGGED-ANSWER ( -- )
   s" MCP:LOG logs ANSWER's message under the id its host gives" T-LABEL
   [: ANSWER-OPEN ECHO-A1 POST 200 T= ;] CAPTURED
   LOG$ s"  tools/call echo -> ok" INFO-ID$ s" view-7" T$= ;

\ An echo call whose arguments, {"b":<BIG>}, pass the 4096 bytes LOG writes of a text.
: LONG-CALL ( -- str )
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":82,\"method\":\"tools/call\",\"params\":" W+
   S\" {\"name\":\"echo\",\"arguments\":{\"b\":" W+ BIG BIG-U >str W+ s" }}}" W+ W$ ;

\ Echo called with {"a":1}, then with LONG-CALL's arguments; then strict's and
\ keyed's tool errors. HTTP writes a request's access line after the answer
\ the client reads: each wait holds the capture until a line the checks read.
: DEBUG-CALLS ( -- )
   LEGACY ECHO-LEGACY POST 200 T=
   [: LOG$ s" , mcp tools/call echo -> ok " STR:CONTAINS? ;] TEST-WAIT:POLL
   LEGACY LONG-CALL POST 200 T=
   STRICT-ERROR
   [: LOG$ STRICT-REST STR:CONTAINS? ;] TEST-WAIT:POLL
   FREED-CALL
   [: LOG$ FREED-REST STR:CONTAINS? ;] TEST-WAIT:POLL ;

: AT-DEBUG ( -- )
   LOG:DEBUG LOG:LEVEL!
   ['] DEBUG-CALLS [: LOG:INFO LOG:LEVEL! ;] finally ;

\ Last of LOGGED-CASES, under its MCP:LOG and HTTP:LOG: DEBUG-CALLS at
\ LOG:DEBUG.
: LOGGED-DEBUG ( -- )
   ['] AT-DEBUG CAPTURED
   LOG$ {: e:str :}
   s" at debug, MCP:LOG logs a tools/call's arguments under its id" T-LABEL
   e DEBUG-HEAD S\"  arguments {\"a\":1}\n" LINE-ID$ {: id:str :}
   e id ACCESS-LINE$ s" , mcp tools/call echo -> ok " STR:CONTAINS? TTRUE
   s" at debug, MCP:LOG cuts arguments past 4096 bytes and gives their length" T-LABEL
   \ The first 4096 bytes: `{"b":` and 4091 of BIG.
   W-RESET S\"  arguments {\"b\":" W+ BIG 4091 >str W+
   s"  [" W+ BIG-U 6 + FMT:INT$ W+ S\"  B]\n" W+
   e DEBUG-HEAD W$ LINE-ID$ drop
   s" at debug, MCP:LOG logs a schema rejection's text" T-LABEL
   e STRICT-REST FILTERS-TEXT ERROR-TEXTED
   s" at debug, MCP:LOG logs the text of a tool error the body freed" T-LABEL
   e FREED-REST s" freed text" ERROR-TEXTED ;

\ Results a body writes in pieces, in a server phase of their own.
TYPED-VARIABLE DOC ^VEC:vector<u8>       \ given's and written's structured result
TYPED-VARIABLE RAW ^VEC:vector<u8>       \ the bytes of the blob in their content
TYPED-VARIABLE WANTED ^VEC:vector<u8>    \ given's reply
TYPED-VARIABLE GOT ^VEC:vector<u8>       \ written's, or another written one's
variable PIECE-LEN                       \ the bytes of a piece of DOC

$800000 constant LONG-CAP
1000 constant ROW-LEN                    \ a row of DOC's, its quotes included

: MADE ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

\ DOC with so many rows, RAW with so many bytes.
: LENGTHS ( n n -- )
   {: rows:n bytes:n :}
   DOC @ {: d:^ :}
   d 0 VEC:RESIZE  S\" {\"rows\":[" d VEC:APPEND
   rows 0 ?do
      i 0<> if s" ," d VEC:APPEND then
      S\" \"" d VEC:APPEND  BIG 1+ ROW-LEN 2 - >str d VEC:APPEND  S\" \"" d VEC:APPEND
   loop
   s" ]}" d VEC:APPEND
   RAW @ 0 VEC:RESIZE
   bytes 0 ?do i $FF and >U8 RAW @ VEC:PUSH c! loop ;

: BLOB-HEAD ( -- str )
   S\" {\"type\":\"text\",\"text\":\"a\"},{\"type\":\"resource\",\"resource\":{\"uri\":\"zen://1\",\"blob\":\"" ;
: BLOB-TAIL ( -- str ) S\" \"}}" ;

\ The text through the sink in pieces of so many bytes.
: IN-PIECES ( str n [ str -- ] -- )
   {: text:str len:n out :}
   text STR:LEN 0 ?do
      text i FROM {: rest:str :}
      rest STR:DATA rest STR:LEN len min >str out execute
   len +loop ;

\ The content blocks given gives, into the vector.
: BLOB+ ( ^VEC:vector<u8> -- )
   {: v:^ :}
   BLOB-HEAD v VEC:APPEND  RAW @ VEC:BYTES v BASE64:ENCODE+  BLOB-TAIL v VEC:APPEND ;

: GIVEN-BODY ( str -- )
   drop MADE {: v:^ :}
   [: s" [" v VEC:APPEND  v BLOB+  s" ]" v VEC:APPEND
      DOC @ VEC:BYTES v VEC:BYTES MCP:RESULT-CONTENT ;]
   [: v VEC:DELETE ;] finally ;

3000 constant ENCODED-LEN                \ a multiple of 3, so a piece ends without `=`

: WRITTEN-BODY ( str -- )
   drop DOC @ VEC:BYTES PIECE-LEN @ [: MCP:WRITE ;] IN-PIECES
   BLOB-HEAD MCP:WRITE-CONTENT
   MADE {: v:^ :}
   [: RAW @ VEC:BYTES ENCODED-LEN
      [: v 0 VEC:RESIZE  v BASE64:ENCODE+  v VEC:BYTES MCP:WRITE-CONTENT ;] IN-PIECES ;]
   [: v VEC:DELETE ;] finally
   BLOB-TAIL MCP:WRITE-CONTENT ;

\ Writes past the 64 KiB HTTP holds, so the reply's head has gone.
: SENT-HEAD ( -- ) s" [" MCP:WRITE  SWELL$ MCP:WRITE ;

\ Writes until HTTP drops the client.
: SWELL-ON ( -- ) begin SWELL$ MCP:WRITE again ;

\ SWELL-ON once /gone's client has left.
: FLOOD ( -- )
   1 GONE-ENTERED atomic!
   [: GONE-ASKED @ HTTP:CLIENT-GONE? ;] TEST-WAIT:POLL
   SWELL-ON ;

: OUT-OF-ORDER ( str -- )
   {: args:str :}
   args s" whole" STR:CONTAINS? if s" {}" MCP:WRITE s" {}" MCP:RESULT exit then
   args s" meta" STR:CONTAINS? if s" {}" MCP:WRITE s" {}" s" {}" MCP:RESULT-META exit then
   args s" blocks" STR:CONTAINS? if s" {}" MCP:WRITE s" {}" s" []" MCP:RESULT-CONTENT exit then
   args s" after" STR:CONTAINS? if s" {}" MCP:RESULT s" {}" MCP:WRITE exit then
   args s" back" STR:CONTAINS? if
      s" {}" MCP:WRITE S\" {\"type\":\"x\"}" MCP:WRITE-CONTENT s" {}" MCP:WRITE exit
   then
   args s" first" STR:CONTAINS? if S\" {\"type\":\"x\"}" MCP:WRITE-CONTENT exit then
   args s" empty" STR:CONTAINS? if s" " MCP:WRITE s" " MCP:WRITE-CONTENT exit then ;

: PIECED-BODY ( str -- )
   {: args:str :}
   args s" echo" STR:CONTAINS? if args 4 [: MCP:WRITE ;] IN-PIECES exit then
   args s" flood" STR:CONTAINS? if FLOOD then
   args s" stall" STR:CONTAINS? if SWELL-ON then
   args s" sent" STR:CONTAINS? if SENT-HEAD else s" {" MCP:WRITE then
   args s" nope" STR:CONTAINS? if s" {" MCP:WRITE-CONTENT s" nope" MCP:RESULT-ERROR exit then
   MCP:E-INSECURE throw ;

\ events/written's body: its params in pieces, or a word out of order.
: METHOD-PIECES ( -- )
   MCP:METHOD-PARAMS {: params:str :}
   params 3 [: MCP:WRITE ;] IN-PIECES
   MCP:METHOD-PARAMS params T$=
   params s" whole" STR:CONTAINS? if s" {}" MCP:RESULT exit then
   params s" error" STR:CONTAINS? if -32015 s" x" s" {}" MCP:METHOD-ERROR exit then
   params s" nope" STR:CONTAINS? if s" nope" MCP:RESULT-ERROR exit then
   params s" blocks" STR:CONTAINS? if s" {}" MCP:WRITE-CONTENT exit then ;

: ADD-PIECES ( -- )
   S\" {\"name\":\"given\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"}}"
   [: GIVEN-BODY ;] MCP:ADD-TOOL
   S\" {\"name\":\"written\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{\"type\":\"object\"}}"
   [: WRITTEN-BODY ;] MCP:ADD-TOOL
   S\" {\"name\":\"ordered\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{}}"
   [: OUT-OF-ORDER ;] MCP:ADD-TOOL
   S\" {\"name\":\"pieced\",\"inputSchema\":{\"type\":\"object\"},\"outputSchema\":{}}"
   [: PIECED-BODY ;] MCP:ADD-TOOL
   s" events/written" [: METHOD-PIECES ;] MCP:ADD-METHOD ;

\ A call of the tool, id 60, in SB.
: NAMED-CALL ( str str bool -- str )
   {: name:str args:str modern:bool :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"method\":\"tools/call\",\"params\":{\"name\":\"" SB-APPEND
   name SB-APPEND S\" \",\"arguments\":" SB-APPEND args SB-APPEND
   modern if s" ," SB-APPEND META then
   S\" }}" SB-APPEND SB$ ;

\ The body posted, the reply's bytes into the vector: the status, -2 for a
\ transfer that failed or ended early.
: RECEIVED ( CURL:handle str ^VEC:vector<u8> -- n )
   {: h:CURL:handle body:str into:^ :}
   h body CURL:BODY! OK
   into 0 VEC:RESIZE
   h LONG-CAP >LEN into CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH {: status:n :}
   h CURL:CLEANUP  status ;

: TOOL-HANDLE ( str bool -- CURL:handle )
   {: name:str modern:bool :}
   modern 0= if LEGACY exit then
   W-RESET s" Mcp-Name: " W+ name W+
   MODERN s" Mcp-Method: tools/call" ADD W$ ADD ;

: TOOL-REPLY ( str bool ^VEC:vector<u8> -- )
   {: name:str modern:bool into:^ :}
   name modern TOOL-HANDLE  name s" {}" modern NAMED-CALL  into RECEIVED 200 T= ;

: MEMBER$ ( ^VEC:vector<u8> str -- str )
   {: v:^ at:str :}
   v VEC:BYTES JSON:PARSE at JSON:AT MATCH option
      none OF s" null" ENDOF
      some OF JSON:TEXT$ ENDOF
   ;MATCH ;

: SAME-MEMBER ( str -- )
   {: at:str :}
   WANTED @ at MEMBER$ GOT @ at MEMBER$ JSON:VALUE= TTRUE ;

\ The reply's whole text, id 60's.
: WRITTEN-REPLY ( bool -- str )
   {: modern:bool :}
   MADE {: v:^ :}
   [: v BLOB+
      SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"result\":{" SB-APPEND
      modern if S\" \"resultType\":\"complete\"," SB-APPEND then
      S\" \"structuredContent\":" SB-APPEND DOC @ VEC:BYTES SB-APPEND
      S\" ,\"content\":[" SB-APPEND v VEC:BYTES SB-APPEND S\" ],\"isError\":false" SB-APPEND
      modern if s" ," SB-APPEND SERVER then
      S\" }}" SB-APPEND ;] [: v VEC:DELETE ;] finally
   SB$ ;

: SAME-RESULT ( bool -- )
   {: modern:bool :}
   s" given" modern WANTED @ TOOL-REPLY
   s" written" modern GOT @ TOOL-REPLY
   WANTED @ s" /result/content/1/resource/blob" MEMBER$ STR:LEN 2 > TTRUE
   s" /result/structuredContent" SAME-MEMBER
   s" /result/content" SAME-MEMBER
   s" /result/isError" SAME-MEMBER ;

: PIECES-SMALL ( -- )
   1 20 LENGTHS  5 PIECE-LEN !
   s" a written result is the one RESULT-CONTENT gives, legacy" T-LABEL
   false SAME-RESULT  GOT @ VEC:BYTES false WRITTEN-REPLY T$=
   s" a written result is the one RESULT-CONTENT gives, modern" T-LABEL
   true SAME-RESULT  GOT @ VEC:BYTES true WRITTEN-REPLY T$= ;

: PIECES-LONG ( -- )
   1100 100000 LENGTHS  997 PIECE-LEN !
   s" a written result past 1 MiB, its pieces ending in strings, is the one given, legacy" T-LABEL
   false SAME-RESULT  GOT @ VEC:COUNT $100000 > TTRUE
   s" a written result past 1 MiB, its pieces ending in strings, is the one given, modern" T-LABEL
   true SAME-RESULT ;

: PIECES-DATA ( -- )
   s" a written result of a tool whose output is no object goes under data" T-LABEL
   s" pieced" false TOOL-HANDLE  s" pieced" S\" {\"echo\":[1,2]}" false NAMED-CALL POST
   200 S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"result\":{\"structuredContent\":{\"data\":{\"echo\":[1,2]}},\"content\":[],\"isError\":false}}"
   ANSWERED ;

: PARAMS-CALL ( str bool -- str )
   {: params:str modern:bool :}
   SB-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"method\":\"events/written\",\"params\":{" SB-APPEND
   params SB-APPEND
   modern if s" ," SB-APPEND META then
   s" }}" SB-APPEND SB$ ;

: PIECES-METHOD ( -- )
   s" a registered method writes its result" T-LABEL
   LEGACY S\" \"a\":[1,23]" false PARAMS-CALL POST
   200 S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"result\":{\"a\":[1,23]}}" ANSWERED
   MODERN s" Mcp-Method: events/written" ADD S\" \"a\":[1,23]" true PARAMS-CALL POST 200 T=
   W-RESET S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"result\":{\"a\":[1,23]," W+
   SB-RESET META S\" }}" SB-APPEND SB$ W+  BODY$ W$ T$= ;

: PIECES-ANSWER ( -- )
   s" ANSWER of a written result writes the text HANDLE sends for it" T-LABEL
   1 20 LENGTHS  5 PIECE-LEN !
   ANSWER-OPEN s" written" s" {}" true NAMED-CALL GOT @ RECEIVED 200 T=
   GOT @ VEC:BYTES true WRITTEN-REPLY T$=
   s" ANSWER of a throw after a WRITE writes -32603 in the pieces' place" T-LABEL
   ANSWER-OPEN s" pieced" S\" {\"throw\":1}" false NAMED-CALL POST
   200 60 MCP:E-INSECURE FAULT-BODY ANSWERED ;

: DISORDERED ( str str -- )
   {: label:str args:str :}
   label T-LABEL
   LEGACY s" ordered" args false NAMED-CALL POST 60 MCP:E-STATE FAULTED ;

: METHOD-DISORDERED ( str str -- )
   {: label:str params:str :}
   label T-LABEL
   LEGACY params false PARAMS-CALL POST 60 MCP:E-STATE FAULTED ;

: PIECES-ORDER ( -- )
   s" RESULT after a WRITE is E-STATE" S\" {\"whole\":1}" DISORDERED
   s" RESULT-META after a WRITE is E-STATE" S\" {\"meta\":1}" DISORDERED
   s" RESULT-CONTENT after a WRITE is E-STATE" S\" {\"blocks\":1}" DISORDERED
   s" WRITE after RESULT is E-STATE" S\" {\"after\":1}" DISORDERED
   s" WRITE after WRITE-CONTENT is E-STATE" S\" {\"back\":1}" DISORDERED
   s" WRITE-CONTENT before a WRITE is E-STATE" S\" {\"first\":1}" DISORDERED
   s" empty pieces alone give no result" S\" {\"empty\":1}" DISORDERED
   s" RESULT after a method's WRITE is E-STATE" S\" \"whole\":1" METHOD-DISORDERED
   s" METHOD-ERROR after a WRITE is E-STATE" S\" \"error\":1" METHOD-DISORDERED
   s" RESULT-ERROR after a method's WRITE is E-STATE" S\" \"nope\":1" METHOD-DISORDERED
   s" WRITE-CONTENT in a method's body is E-STATE" S\" \"blocks\":1" METHOD-DISORDERED ;

: PIECED-CALL ( str -- CURL:handle str ) LEGACY swap s" pieced" swap false NAMED-CALL ;

\ The client gets the head and what follows it, never the end or another answer.
: CUT-SHORT ( str -- )
   PIECED-CALL GOT @ RECEIVED -2 T=
   GOT @ VEC:BYTES {: got:str :}
   got S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"result\":{\"structuredContent\":{\"data\":[\"x" STR:STARTS-WITH? TTRUE
   got s" rror" STR:CONTAINS? TFALSE ;

: PIECES-GIVEN-UP ( -- )
   s" a tool error before any piece has gone is the whole reply" T-LABEL
   S\" {\"nope\":1}" PIECED-CALL POST
   200 S\" {\"jsonrpc\":\"2.0\",\"id\":60,\"result\":{\"content\":[{\"type\":\"text\",\"text\":\"nope\"}],\"isError\":true}}"
   ANSWERED
   s" a throw before any piece has gone is answered -32603" T-LABEL
   S\" {\"throw\":1}" PIECED-CALL POST 60 MCP:E-INSECURE FAULTED
   s" a tool error after a piece has gone cuts the answer" T-LABEL
   S\" {\"sent\":1,\"nope\":1}" CUT-SHORT
   s" a throw after a piece has gone cuts the answer" T-LABEL
   S\" {\"sent\":1,\"throw\":1}" CUT-SHORT ;

\ Tools are added while HTTP does not serve, and here, after tools/list's case.
: PIECES-CASES ( -- )
   HTTP:STOP
   HTTP:ROUTES-RESET
   s" POST" s" /mcp" [: MCP:HANDLE ;] HTTP:ROUTE
   s" POST" s" /answer" [: ANSWER-ROUTE ;] HTTP:ROUTE
   [: drop true ;] MCP:VISIBLE!
   ADD-PIECES
   MADE DOC !  MADE RAW !  MADE WANTED !  MADE GOT !
   0 SERVE-ON
   PIECES-SMALL PIECES-LONG PIECES-DATA PIECES-METHOD PIECES-ANSWER PIECES-ORDER
   PIECES-GIVEN-UP ;

: LOGGED-CUT ( -- )
   s" a cut answer's access line is unsent, its account the tool error" T-LABEL
   s"  200 unsent, mcp tools/call pieced -> tool error" {: rest:str :}
   [: S\" {\"sent\":1,\"nope\":1}" CUT-SHORT ;] rest ACCESS-CAPTURED
   rest REQ-LOGGED
   s" a throw that cuts an answer is logged as its fault" T-LABEL
   [: S\" {\"sent\":1,\"throw\":1}" CUT-SHORT ;] s"  200 unsent in " ACCESS-CAPTURED
   W-RESET s"  tools/call pieced -> fault " W+  MCP:E-INSECURE FAULT-W+
   W$ ERROR-LOGGED ;

: LOGGED-FLOOD ( -- )
   s" a client gone while pieces go is logged as client gone, no fault" T-LABEL
   s"  200 unsent, mcp tools/call pieced -> client gone" {: rest:str :}
   [: s" pieced" S\" {\"flood\":1}" false NAMED-CALL GONE-CALL ;]
   s" , mcp tools/call pieced -> " ACCESS-CAPTURED
   rest REQ-LOGGED
   LOG$ s" fault" STR:CONTAINS? TFALSE ;

1 LAYOUT-BUFFER STALLED TCP4:connection

\ The server again, for its short idle.
: LOGGED-STALLED ( -- )
   HTTP:STOP
   0 STALL-MS SERVE-IDLE
   s" a client that stops reading pieces is logged as client gone" T-LABEL
   s"  200 unread, mcp tools/call pieced -> client gone" {: rest:str :}
   [: s" pieced" S\" {\"stall\":1}" false NAMED-CALL GONE-OPEN 0 STALLED ! ;]
   s" , mcp tools/call pieced -> " ACCESS-CAPTURED
   0 STALLED @ TCP4:CLOSE OK-TCP
   rest REQ-LOGGED ;

\ The server again, with LOG and every tool visible, first without HTTP:LOG,
\ then with it: LOG and VISIBLE! are rejected while HTTP serves.
: LOGGED-CASES ( -- )
   HTTP:STOP
   HTTP:ROUTES-RESET
   s" POST" s" /mcp" [: MCP:HANDLE ;] HTTP:ROUTE
   s" POST" s" /answer" [: ANSWER-ROUTE ;] HTTP:ROUTE
   s" POST" s" /capped" 16 [: MCP:HANDLE ;] HTTP:ROUTE-CAPPED
   s" POST" s" /gone" [: GONE-ROUTE ;] HTTP:ROUTE
   [: drop true ;] MCP:VISIBLE!
   MCP:LOG
   0 SERVE-ON
   LOGGED-OWN
   HTTP:STOP
   HTTP:LOG
   0 SERVE-ON
   LOGGED-ECHO LOGGED-STRICT LOGGED-UNKNOWN LOGGED-METHOD LOGGED-TWICE LOGGED-NOTIFIED
   LOGGED-FREED LOGGED-GONE LOGGED-CUT LOGGED-FLOOD LOGGED-LATE LOGGED-STATED LOGGED-CAPPED LOGGED-ANSWER
   LOGGED-METHOD-MISMATCH LOGGED-NAME-MISMATCH LOGGED-META-MISMATCH LOGGED-VERSION-ABSENT
   LOGGED-DEBUG LOGGED-STALLED ;


\ Room to receive huge's answer: its text, raw in structuredContent, and the envelope.
HUGE-BYTES $1000 + constant HUGE-CAP
$4000 constant RSS-SLACK-KIB      \ 16 MiB

\ Off on Windows: it reads the resident set through /bin/ps.
HB-TARGET-WINDOWS? 0= [if]
\ This process's resident set in KiB, as ps reports it on macOS and Linux;
\ ru_maxrss is a peak and never shows memory given back.
: PS-RSS ( CMD:command -- n CMD:command )
   s" -o" CMD:ARG+  s" rss=" CMD:ARG+
   s" -p" CMD:ARG+  getpid FMT:INT$ CMD:ARG+
   s" /bin/ps" TIME:FOREVER 1 CMD:RUN
   CMD:OUT$ STR:TRIM STR:>NUMBER? MATCH option
      none OF E-PROC-OUTPUT throw ENDOF
      some OF ENDOF
   ;MATCH swap ;

\ huge's answer's status and length, received into a vector of its own.
: HUGE-POST ( -- n n )
   LEGACY {: h:CURL:handle :}
   h S\" {\"jsonrpc\":\"2.0\",\"id\":90,\"method\":\"tools/call\",\"params\":{\"name\":\"huge\",\"arguments\":{}}}"
   CURL:BODY! OK
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: got:^ :}
   h HUGE-CAP >LEN got CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH {: status:n :}
   h CURL:CLEANUP
   got VEC:COUNT {: len:n :}
   got VEC:DELETE
   status len ;

\ The connection's task gives the answer's room back after sending it, on its
\ own schedule, so the resident set is polled until it is back.
: RSS-BACK? ( n -- n bool )
   {: before:n :}
   before [: PS-RSS ;] CMD:WITH-COMMAND before - RSS-SLACK-KIB < ;

: HUGE-CASE ( -- )
   s" a 64 MiB answer leaves no room behind once its task has sent it" T-LABEL
   HUGE-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 HUGE-TEXT !
   0 HUGE-TEXT @ SPAN:$ STR:DATA {: text:^ :}
   HUGE-BYTES 1- 1 ?do 120 text i + c! loop
   34 text c!  34 text HUGE-BYTES + 1- c!
   [: PS-RSS ;] CMD:WITH-COMMAND {: before:n :}
   HUGE-POST {: status:n len:n :}
   status 200 T=
   len HUGE-BYTES > TTRUE
   before [: RSS-BACK? ;] TEST-WAIT:POLL drop
   0 HUGE-TEXT @ MEM:FREE-SPAN ;
[then]
HB-TARGET-WINDOWS? [if]
: HUGE-CASE ( -- ) ;
[then]

: SERVE-CASES ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW BODY !
   HTTP:ROUTES-RESET
   s" POST" s" /mcp" [: MCP:HANDLE ;] HTTP:ROUTE
   s" POST" s" /large" LARGE-BYTES 2 * [: MCP:HANDLE ;] HTTP:ROUTE-CAPPED
   s" POST" s" /paged" [: PAGED-ROUTE ;] HTTP:ROUTE
   s" POST" s" /names" [: NAMES-ROUTE ;] HTTP:ROUTE
   s" POST" s" /events" [: EVENTS-ROUTE ;] HTTP:ROUTE
   s" POST" s" /swell" [: SWELL-ROUTE ;] HTTP:ROUTE
   s" POST" s" /twice" [: TWICE-ROUTE ;] HTTP:ROUTE
   s" POST" s" /slow" [: SLOW-ROUTE ;] HTTP:ROUTE
   s" POST" s" /endless" [: ENDLESS-ROUTE ;] HTTP:ROUTE
   s" POST" s" /late" [: LATE-ROUTE ;] HTTP:ROUTE
   s" POST" s" /held" [: HELD-ROUTE ;] HTTP:ROUTE
   s" POST" s" /counted" [: COUNTED-ROUTE ;] HTTP:ROUTE
   s" POST" s" /answer" [: ANSWER-ROUTE ;] HTTP:ROUTE
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW REPLIES !
   s" test-server" s" 1.0" MCP:SERVER-INFO!
   GUIDE$ MCP:INSTRUCTIONS!
   BIG-FILL SWELL-FILL
   ADD-ECHO ADD-REJECT ADD-RAW ADD-SILENT ADD-BIG ADD-HUGE ADD-STALL ADD-SHAPE ADD-WIDGET ADD-PICK
   ADD-FRAMED ADD-PICTURED ADD-KEYED ADD-STRICT ADD-DATED ADD-WHOLE ADD-NAMED ADD-METHODS
   s" ADD-METHOD rejects a method Habu answers" T-LABEL
   [: s" tools/call" ADD-EMPTY ;] MCP:E-DUPLICATE TTHROWSQ
   s" ADD-METHOD rejects a registered method" T-LABEL
   [: s" events/list" ADD-EMPTY ;] MCP:E-DUPLICATE TTHROWSQ
   s" ADD-CAPABILITY rejects a value that is not an object" T-LABEL
   [: s" late" s" []" MCP:ADD-CAPABILITY ;] MCP:E-SCHEMA TTHROWSQ
   s" capability 1:1: expected a JSON object, found `[`; write it as one object" SAID
   s" ADD-CAPABILITY rejects a member added" T-LABEL
   [: s" events" s" {}" MCP:ADD-CAPABILITY ;] MCP:E-DUPLICATE TTHROWSQ
   s" ADD-TOOL rejects a descriptor without a name" T-LABEL
   [: S\" {\"inputSchema\":{},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:36: expected a member `name`, found `}`; add `name`" SAID
   s" ADD-TOOL rejects a descriptor whose name is not a string" T-LABEL
   [: S\" {\"name\":5,\"inputSchema\":{},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:9: expected `name` as a string, found `5`; write `name` as a JSON string" SAID
   s" ADD-TOOL rejects a descriptor without an inputSchema" T-LABEL
   [: S\" {\"name\":\"x\",\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:30: expected a member `inputSchema`, found `}`; add `inputSchema`" SAID
   s" ADD-TOOL rejects a descriptor whose inputSchema is not an object" T-LABEL
   [: S\" {\"name\":\"x\",\"inputSchema\":[],\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:27: expected `inputSchema` as a JSON object, found `[`; write `inputSchema` as an object" SAID
   s" ADD-TOOL rejects a descriptor without an outputSchema" T-LABEL
   [: S\" {\"name\":\"x\",\"inputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:29: expected a member `outputSchema`, found `}`; add `outputSchema`" SAID
   s" ADD-TOOL rejects a descriptor whose outputSchema is not an object" T-LABEL
   [: S\" {\"name\":\"x\",\"inputSchema\":{},\"outputSchema\":[]}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" outputSchema 1:1: expected a JSON object, found `[`; write it as one object" SAID
   s" ADD-TOOL rejects a descriptor repeating a top-level key, escaped" T-LABEL
   [: S\" {\"name\":\"x\",\"n\\u0061me\":\"y\",\"inputSchema\":{},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   S\" descriptor 1:13: expected each top-level member once, found `\"n\\u0061me\"`; remove the repeated member, keeping one" SAID
   s" ADD-TOOL rejects a descriptor that is not JSON" T-LABEL
   [: s" not json" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:1: expected `null`, found `not`; write the word in full and in lower case, or quote the text as a string" SAID
   s" ADD-TOOL rejects a registered name written with an escape" T-LABEL
   [: S\" {\"name\":\"\\u0065cho\",\"inputSchema\":{},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-DUPLICATE TTHROWSQ
   s" ADD-TOOL rejects a descriptor without a top-level name, one nested" T-LABEL
   [: S\" {\"inputSchema\":{\"name\":\"x\"},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   s" descriptor 1:46: expected a member `name`, found `}`; add `name`" SAID
   s" ADD-TOOL rejects an outputSchema repeating a top-level key" T-LABEL
   [: S\" {\"name\":\"t\",\"inputSchema\":{},\"outputSchema\":{\"type\":\"object\",\"type\":\"string\"}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   S\" outputSchema 1:18: expected each top-level member once, found `\"type\"`; remove the repeated member, keeping one" SAID
   s" ADD-TOOL rejects an inputSchema JSON-SCHEMA:COMPILE does not take" T-LABEL
   [: S\" {\"name\":\"t\",\"inputSchema\":{\"type\":\"object\",\"multipleOf\":2},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   SB-RESET s" inputSchema 1:18: expected one of `$schema`, `type`, `enum`, `minimum`, `maximum`, " SB-APPEND
   s" `minLength`, `maxLength`, `pattern`, `properties`, `required`, `additionalProperties`, " SB-APPEND
   s" `maxProperties`, `items`, `minItems`, `maxItems`, `uniqueItems`, `anyOf`, `oneOf`, " SB-APPEND
   s" `description`, `title`, `default`, `examples`, `deprecated`, `readOnly`, `writeOnly`, " SB-APPEND
   S\" `$comment`, `format`, `$ref`, `$defs`, found `\"multipleOf\"`; rename the member to one of those, or remove it" SB-APPEND
   SB$ SAID
   s" ADD-TOOL rejects an inputSchema that repeats a key" T-LABEL
   [: S\" {\"name\":\"t\",\"inputSchema\":{\"type\":\"object\",\"type\":\"string\"},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   S\" inputSchema 1:18: expected a member name not used before in this object, found `\"type\"`; remove the repeated member" SAID
   s" ADD-TOOL rejects an inputSchema without a type" T-LABEL
   [: S\" {\"name\":\"t\",\"inputSchema\":{},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   S\" inputSchema 1:2: expected a member `type`, found `}`; add `\"type\":\"object\"`" SAID
   s" ADD-TOOL rejects an inputSchema typed other than object" T-LABEL
   [: S\" {\"name\":\"t\",\"inputSchema\":{\"type\":\"array\"},\"outputSchema\":{}}" ADD-DESCRIBED ;] MCP:E-SCHEMA TTHROWSQ
   S\" inputSchema 1:9: expected `type` as `\"object\"`, found `\"array\"`; write `type` as `\"object\"`" SAID
   WIDGET-RESOURCE PAGE MCP:ADD-RESOURCE
   PLAIN ADD-PAGE
   RESOURCE-REJECTIONS
   NAME-LONG
   0 SERVE-ON
   s" ADD-TOOL rejects while HTTP serves" T-LABEL
   [: ADD-LATE ;] MCP:E-STATE TTHROWSQ
   s" ADD-RESOURCE rejects while HTTP serves" T-LABEL
   [: S\" {\"uri\":\"ui://late\",\"name\":\"late\",\"mimeType\":\"text/html\"}" ADD-PAGE ;]
   MCP:E-STATE TTHROWSQ
   s" ADD-METHOD rejects while HTTP serves" T-LABEL
   [: s" late/method" ADD-EMPTY ;] MCP:E-STATE TTHROWSQ
   s" ADD-CAPABILITY rejects while HTTP serves" T-LABEL
   [: s" late" s" {}" MCP:ADD-CAPABILITY ;] MCP:E-STATE TTHROWSQ
   s" INSTRUCTIONS! rejects while HTTP serves" T-LABEL
   [: GUIDE$ MCP:INSTRUCTIONS! ;] MCP:E-STATE TTHROWSQ
   LEGACY-INITIALIZE LEGACY-INITIALIZED MODERN-DISCOVER UNSUPPORTED
   METHOD-MISMATCH UNACCEPTED UNKNOWN-METHOD ERA-METHODS METHOD-ANSWERED METHOD-FAILED
   METHOD-UNSHAPED METHOD-NOTIFIED UNKNOWN-TOOL LONG-UNKNOWN TOOL-ERROR
   STRICT-REJECTED DATED-REJECTED WHOLE-DIGITS NAMED-TOOLS
   TOOL-RESULT SHAPE-RESULT SHAPE-NOT-OBJECT META-LEGACY META-MODERN META-EMPTY
   META-NOT-OBJECT META-REPEATED META-SERVER-INFO
   BLOCKS-LEGACY BLOCKS-MODERN BLOCKS-OWN-TEXT BLOCKS-EMPTY BLOCKS-REJECTIONS BAD-ENVELOPE NULL-ID RESPONSE-SENT
   BAD-JSON LIST PING
   MODERN-LIST NAME-MISMATCH NAME-ABSENT META-MISMATCH NO-CAPABILITIES SCALAR-META
   NO-PARAMS MODERN-NOTIFICATION LEGACY-NOTIFIED ARGUMENTS-NOT-OBJECT PARAMS-NOT-OBJECT
   NAME-REPEATED NOT-JSON-RESULT
   SILENT RESOURCES-LIST MODERN-RESOURCES RESOURCE-READ PLAIN-READ MODERN-READ READ-MISMATCH
   UNKNOWN-RESOURCE URI-NOT-STRING TEMPLATES HUGE-CASE
   ANSWER-CASES
   CLIENT-CASES
   PROTECTED-CASES
   PIECES-CASES
   LOGGED-CASES
   HTTP:STOP
   REPLIES @ VEC:DELETE ;

public

: MAIN ( -- )
   T-RESET
   SERVE-CASES T-REPORT ;

;package

MCP-TEST:MAIN
