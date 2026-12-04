\ mcp.f - an MCP server on Habu's HTTP server: the stateless, JSON-response form of
\ streamable HTTP for MCP 2026-07-28 with server/discover, and the 2025-11-25 initialize
\ flow. No session ID, no event stream. Before HTTP:START the host states its name with
\ SERVER-INFO!, any guidance for the model with INSTRUCTIONS!, each tool with ADD-TOOL as
\ the MCP Tool object tools/list shows, annotations and _meta included, each
\ resource, such as an app's ui:// page, with ADD-RESOURCE, each method of its own
\ with ADD-METHOD and each capability member beside tools and resources with
\ ADD-CAPABILITY. It authenticates each
\ request, validates its Origin (403 when one is present and not allowed) and passes it
\ to HANDLE; a route guarded by bearer tokens is ROUTES, in mcp-routes.f. HANDLE logs
\ each message it dispatches, a notification included, as one LOG:INFO line
\ `mcp: <method>`, then a tools/call's params.name or a resources/read's params.uri when it
\ is a string, written between its quotes as sent, never the arguments, without LOG;
\ with it, one line after the answer, `req <id> <method> <target> -> <outcome> in <n> us`, at
\ LOG ERROR for a fault and LOG INFO otherwise. id is the HTTP:REQUEST-ID$ of HANDLE's
\ request or the id ANSWER is given; method and target are as without LOG, `-` when no
\ method was read; n is whole microseconds from the request's start, ANSWER's entry or,
\ for FINISH's line, the holding request's start. outcome is `ok`, `tool error` (a schema
\ rejection's included), `error <code>: <message>` for a JSON-RPC error (UNKNOWN-TOOL's
\ included), `error <code>` alone for a body JSON-RPC does not read as a message, `held`
\ for a call HOLD kept, `notified` for a notification, `rejected <status>` for a body
\ read HTTP answers with its rejection, `unanswered` for one HTTP answers not at all,
\ or `fault <code> <name>: <text>` for a throw answered -32603: text is the reason
\ the throw stated, else the code's declared text; `<code>: <text>` with no declared
\ name, the code alone with no text either. The -32603 reply's message has the same
\ form with the declared text alone, never the stated reason, which may hold a path or
\ other internals no caller is shown. A tools/call with
\ params.arguments then writes `req <id> arguments <arguments>` at debug, as sent, and a
\ tool error and an unread body write `req <id> tool error: <text>` and
\ `req <id> error <code>: <text>` there: all may hold what an info line must not. A text
\ past 4096 bytes is cut at a character boundary and followed by ` [<n> B]`, n its length.
\ FINISH writes a held call's lines, with the id of the request that held it. ANSWER
\ answers one JSON-RPC message that came by another transport into a vector, as HANDLE
\ answers a 2026-07-28 request with no transport headers, its log lines included.
\ VISIBLE! hides a tool from a caller its hook rejects; it does not apply to resources,
\ which every caller may list and read. A tools/call of a tool the caller cannot call,
\ unknown or hidden, is -32602, as UNKNOWN-TOOL states.
\ DISPATCH answers a request of a method ADD-METHOD registered, after Habu's own
\ methods, by its body: the body reads the request's params with METHOD-PARAMS and
\ the caller's claims with BEARER:CLAIM$, and answers once, with RESULT or with
\ METHOD-ERROR's JSON-RPC error; its throw is answered -32603 as a tool body's is,
\ its message the code with its declared name and text,
\ and a notification of one gets no reply.
\ A tool body gets the arguments' object, borrowed for the call, and gives its
\ result once through RESULT, RESULT-META to give the result a _meta object, RESULT-CONTENT
\ to give the result's content blocks, or RESULT-ERROR for a tool error, rejected arguments
\ included; bodies may run at once on several HTTP workers. A body that must wait gives its
\ worker back: HOLD takes the call's connection and keeps the call in a row of the held
\ table, and the body returns with no result; later FINISH, on any request
\ worker, runs a quotation as that call's body and sends the response HANDLE
\ would have sent on the kept connection.
\ ADD-TOOL compiles the inputSchema with JSON-SCHEMA:COMPILE-ASSERTING, its
\ root typed "object", and a tools/call whose arguments break it is a tool
\ error before the body runs, its text `arguments` and VALID?'s. A tool
\ result's JSON goes only in structuredContent, as itself when its output
\ schema's "type" is "object"; any other schema describes that JSON as
\ structuredContent's "data", and tools/list shows that wrapper in the
\ schema's place. The client side, OPEN, TOOLS, CALL, CALL-STRUCTURED, READ
\ and CLOSE, speaks the 2026-07-28 era to one server over CURL and takes a
\ JSON or an event-stream reply. TOKEN! sets the bearer token a client sends,
\ and REQUEST-STOP stops the client from another task.
\ STORAGE CLASS. PROCESS-WIDE: the server info and instructions, tool, resource,
\ method and capability registries, the input schemas each compiled into an arena of
\ its own kept for the process, and the visibility hook, written before HTTP serves;
\ the held table, a
\ row per held call and its id's and its holding request id's BUFs: a row's phase is
\ read and written under its own lock, and a finishing row's other fields are its
\ finisher's; and the client table, a row per open client, read and written under its
\ own lock. TASK-LOCAL: each request worker's record of its message's state
\ (worker), made for the message and given back when it ends.
\ https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/streamable-http
\
\ The client. A client is a row of a process-wide table that grows with the
\ clients open; a free row's record holds an empty region and is reused. The
\ table is read and written only under LOCK, since growth moves it; a row's
\ record, taken from an arena when the row is made, and its region never move.
\ A client's value is the generation OPEN gave its row from a process-wide
\ count, and CLOSE clears the row's generation, so a closed client's value
\ names no row even after another OPEN reuses it. The region holds five BUFs:
\ the URL; the reply; the tool list TOOLS assembles; the response an
\ event-stream reply carried; and the token TOKEN! set, empty for none. The
\ record's request vector holds the request, then, once BODY! has copied it, a
\ header line, then a JSON-RPC error's text SERVER-TEXT built or an error
\ result's content[0].text CALL-STRUCTURED decoded, and is made and deleted
\ with the region's BUFs. The handle of the exchange in
\ flight, none between exchanges, and the row's run state,
\ which REQUEST-STOP sets from another task (ROW-RUN), are read and written
\ under LOCK. So is a record's region, except that its own client reads it
\ without LOCK: OPEN sets it only on a free row, and only that client's CLOSE
\ empties it.

require src/lib/string.f
require src/lib/string-option.f
require src/lib/span.f
require src/lib/base64.f
require src/lib/json.f
require src/lib/json-rpc.f
require src/lib/json-schema.f
require src/lib/log.f
require src/lib/fmt.f
require src/lib/memory.f
require src/lib/arena.f
require src/lib/utf8-scalar.f
require src/lib/adt/option.f
require src/lib/reason.f
require src/lib/uri.f
require src/core/rejection.f
require src/lib/byte-buffer.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/task.f
require src/lib/time.f
require src/lib/net/curl.f
require src/lib/net/event-stream.f
require src/lib/net/tcp4.f
require src/lib/net/http.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/json/value.f
require src/lib/fsm.f

package MCP
public
-9420 constant E-FIRST
-9439 constant E-LAST
-9421 s" an MCP word ran out of turn: SERVER-INFO!, INSTRUCTIONS!, LOG, ADD-TOOL, ADD-RESOURCE, VISIBLE!, ADD-METHOD, ADD-CAPABILITY, ORIGIN! or ROUTES while HTTP serves, HANDLE or ANSWER before SERVER-INFO!, ANSWER or FINISH off a request worker, a body that does not give its result exactly once, HOLD outside a tool's body before its result, METHOD-PARAMS or METHOD-ERROR outside a method's body before its result, RESULT-META, RESULT-CONTENT or RESULT-ERROR in one, FINISH of a call not held, or a client word given a closed client"
   ERROR:FAULT E-STATE
-9422 s" ADD-TOOL was given a registered name or ADD-RESOURCE a registered uri, compared decoded, ADD-METHOD a method Habu answers or one registered, or ADD-CAPABILITY a member Habu writes or one added"
   ERROR:CODE E-DUPLICATE
-9423 s" a client's request could not be sent or its reply received" ERROR:CODE E-TRANSFER
-9424 s" the server's reply, at a status neither E-DENIED's nor E-UNAVAILABLE's, is neither a JSON-RPC error for the request (E-BAD-REQUEST's or E-SERVER-ERROR's) nor a 2xx JSON-RPC success for it, or holds a result without its method's shape"
   ERROR:CODE E-RESPONSE
-9425 s" a descriptor, inputSchema, outputSchema, meta, result, content blocks, a page, an origin, a capability or an error's data outside what MCP takes: correct it where its reason text says"
   ERROR:CODE E-SCHEMA
-9426 s" the server rejected a client's call with 401 or 403" ERROR:CODE E-DENIED
-9427 s" the server answered a status CURL:UNAVAILABLE? accepts, with no JSON-RPC error for the request"
   ERROR:CODE E-UNAVAILABLE
-9428 s" a bearer token for a client whose URL is neither https nor http to a loopback IP literal: open the client on https"
   ERROR:CODE E-INSECURE
-9429 s" a tool answered an error result (isError true): its content[0].text is the stated reason, REASON:TEXT$" ERROR:CODE E-TOOL-ERROR
-9430 s" the server answered the request with a JSON-RPC error other than E-BAD-REQUEST's: its code and message are the stated reason, REASON:TEXT$"
   ERROR:CODE E-SERVER-ERROR
-9431 s" the server answered that the request itself is wrong (JSON-RPC -32700, -32600, -32601 or -32602, or MCP's -32002, -32020 or -32022): its code and message are the stated reason, REASON:TEXT$"
   ERROR:CODE E-BAD-REQUEST

\ A client of one server's endpoint, from OPEN until CLOSE.
NEWTYPE client

\ The most tool calls held at once.
256 constant MAX-HELD
\ A tool call HOLD kept: its value names one row of the held table from HOLD
\ until FINISH frees it.
NEWTYPE held
private
EXPORT URI:HTTP-READ

\ Thrown only through REASON, its text the why FAULTED answers.
-9420 s" input a client sent that MCP's params rules reject (JSON-RPC -32602 with its reason)" ERROR:CODE E-INPUT

0 constant MODERN            \ 2026-07-28
1 constant LEGACY            \ 2025-11-25

\ A message's stage: calling while a tool's body runs, method while a registered
\ method's does; sent once the reply began, which a throw replaces; holding once HOLD kept it.
ENUM stage DERIVE eq idle calling method sent holding ;ENUM
\ STAGES's events; call also resumes a held call's body under FINISH.
ENUM turn call invoke send hold ;ENUM

\ STAGES's SENSE: the step's input is the event it is given.
: TURN ( turn -- turn ) ;
: OUT-OF-TURN ( turn -- ) drop E-STATE throw ;

\ No OUT-OF-TURN line runs: a body's words test the stage and throw E-STATE before
\ they move it, and FAULTED answers a holding call without SEND.
FSM:DEFINE STAGES ( turn ) stage turn
   IN idle  TURN
      call    -            >calling
      invoke  -            >method
      send    -            >sent
      hold    OUT-OF-TURN  >idle
   IN calling  TURN
      call    OUT-OF-TURN  >calling
      invoke  OUT-OF-TURN  >calling
      send    -            >sent
      hold    -            >holding
   IN method  TURN
      call    OUT-OF-TURN  >method
      invoke  OUT-OF-TURN  >method
      send    -            >sent
      hold    OUT-OF-TURN  >method
   IN sent  TURN
      call    OUT-OF-TURN  >sent
      invoke  OUT-OF-TURN  >sent
      send    -            >sent
      hold    OUT-OF-TURN  >sent
   IN holding  TURN
      call    OUT-OF-TURN  >holding
      invoke  OUT-OF-TURN  >holding
      send    OUT-OF-TURN  >holding
      hold    OUT-OF-TURN  >holding
;DEFINE

0 constant DISCOVER-REPLY
1 constant INIT-REPLY
2 constant LIST-REPLY
3 constant CALL-REPLY
4 constant PING-REPLY
5 constant ERROR-REPLY
6 constant RESOURCES-REPLY
7 constant READ-REPLY
8 constant TEMPLATES-REPLY
9 constant STALE-REPLY       \ an error whose TEXT is the unknown tool's name
10 constant UNREAD-REPLY     \ an error whose TEXT is JSON-RPC's and may quote the message
11 constant METHOD-REPLY     \ a method's result, TEXT its JSON
12 constant FAILED-REPLY     \ a method's error, its data in DATA-TEXT

-32002 constant RESOURCE-MISSING
-32020 constant HEADER-MISMATCH
-32022 constant UNSUPPORTED-VERSION

TYPED-VARIABLE SERVER-NAME str
TYPED-VARIABLE SERVER-VERSION str
TYPED-VARIABLE INSTRUCTIONS str

\ The registry: a row to each tool, in ADD-TOOL order.
SCRATCH-VARIABLE TOOL-COUNT
DYNAMIC-BUFFER TOOL-NAME str                \ decoded
DYNAMIC-BUFFER TOOL-TEXT str                \ the descriptor
DYNAMIC-BUFFER TOOL-OUTPUT str              \ the descriptor's outputSchema
DYNAMIC-BUFFER TOOL-WHOLE bool              \ TOOL-OUTPUT's "type" is "object"
DYNAMIC-BUFFER TOOL-INPUT JSON-SCHEMA:schema \ the descriptor's inputSchema
DYNAMIC-BUFFER TOOL-BODY [ str -- ]

\ A row to each resource, in ADD-RESOURCE order.
SCRATCH-VARIABLE RESOURCE-COUNT
DYNAMIC-BUFFER RESOURCE-URI str             \ decoded
DYNAMIC-BUFFER RESOURCE-TEXT str            \ the descriptor
DYNAMIC-BUFFER RESOURCE-PAGE str

\ A row to each method, in ADD-METHOD order.
SCRATCH-VARIABLE METHOD-COUNT
DYNAMIC-BUFFER METHOD-NAME str              \ borrowed
DYNAMIC-BUFFER METHOD-BODY [ -- ]

\ A row to each capability member, in ADD-CAPABILITY order; both texts borrowed.
SCRATCH-VARIABLE CAPABILITY-COUNT
DYNAMIC-BUFFER CAPABILITY-NAME str
DYNAMIC-BUFFER CAPABILITY-TEXT str          \ a JSON object

: EVERY ( str -- bool ) drop true ;
TYPED-VARIABLE VISIBILITY [ str -- bool ]   \ VISIBLE!'s hook
' EVERY VISIBILITY !

variable LOGGING                              \ LOG's: nonzero once it ran

\ ADD-TOOL's and ADD-RESOURCE's: both run before HTTP serves.
TYPED-VARIABLE SCHEMA-READER JSON:cursor SCRATCH-ONLY

\ The message's carrier: response under HANDLE, whose connection HOLD may take
\ and whose 2025-11-25 notification is answered 202; vector under ANSWER and FINISH.
ENUM sink response vector ;ENUM

\ One message's state, the record RECORD answers. Its strs borrow the
\ request's body and headers.
STRUCTURE worker DERIVE addr
   FIELD reader JSON:cursor
   FIELD from HTTP:request
   FIELD to HTTP:response
   FIELD reply-to sink
   \ The writer a reply goes through when the sink is a vector: open on the
   \ caller's vector under ANSWER, on FINISHED under FINISH and KEPT-FAULT.
   FIELD answer-w JSON:writer
   FIELD id str           \ empty when the id is not known
   FIELD method str       \ JSON text, quotes kept
   FIELD params str       \ an object's JSON text, or empty
   FIELD era n
   FIELD stage stage
   FIELD reply n
   FIELD status n
   FIELD code n
   FIELD text str         \ an error's message, or a tool's result
   FIELD fault bool       \ the tool result is isError
   FIELD meta-text str    \ the tool result's _meta, or empty
   \ The content of a result that is not a tool error: content blocks and the
   \ commas between them, or empty.
   FIELD content-text str
   FIELD called n         \ the tool a tools/call runs
   FIELD opened n         \ the resource a resources/read reads
   FIELD data-text str    \ a method error's data
   FIELD asked str        \ an unsupported MCP-Protocol-Version
   FIELD holding n        \ the held row of a body HOLD kept
   \ The TIME:MONO-NS reading the message's microseconds count from.
   FIELD start n
   \ Where a held call's response is written, for HTTP:REPLY; NULL-PTR
   \ outside one.
   FIELD finished ^VEC:vector<u8>
   \ Where a fault's message, a -32603 reply's or a fault line's, is written.
   FIELD fault-texts ^VEC:vector<u8>
   \ Where a method error's message is copied for its log line, written after
   \ the body returns.
   FIELD error-texts ^VEC:vector<u8>
   \ Where a tools/call's arguments' violation is written.
   FIELD violations ^VEC:vector<u8>
   \ Where a tool error's text is copied for LOG's debug line.
   FIELD tool-errors ^VEC:vector<u8>
   \ A decoded Mcp-Name, no longer than the header block that carried it.
   BUFFER names HTTP:HEAD-CAP
;STRUCTURE

HEAP WORKERS worker
\ The calling task's record, set by WITH-RECORD for its message; NULL-PTR
\ outside one.
TASK:+USER OWN ^worker

\ The held table: a row is free, kept by HOLD, or finishing while FINISH runs.
\ A kept row holds the call's connection, era and tool, and its id's JSON text
\ in the row's own BUF, which stays for the row's next call.
ENUM keeping free kept finishing ;ENUM

STRUCTURE keep DERIVE addr
   FIELD phase keeping
   FIELD conn TCP4:connection
   FIELD era n
   FIELD tool n
   FIELD start n
;STRUCTURE

MAX-HELD TYPED-BUFFER KEEPS keep SCRATCH-ONLY
MAX-HELD BUF:HDR-BYTES * SCRATCH-BUFFER: KEEP-IDS
\ A held row's holding request's HTTP:REQUEST-ID$, in the row's own BUF.
MAX-HELD BUF:HDR-BYTES * SCRATCH-BUFFER: KEEP-REQS
TASK:FACILITY KEEP-LOCK
KEEP-LOCK TASK:FACILITY-INIT

CAST: >HELD ( n -- held )
CAST: HELD>N ( held -- n )

\ The calling message's record; E-STATE outside HANDLE, ANSWER or FINISH.
: RECORD ( -- ^worker ) OWN @ {: w:^ :} w NULL-PTR = if E-STATE throw then w ;

\ The vector in a record's cell deleted, the cell NULL-PTR again.
: DROP-VEC ( ^^VEC:vector<u8> -- )
   {: c:^ :}
   c @ VEC:DELETE
   NULL-PTR c ! ;

\ The record's message texts given back: each starts as none, so any one made
\ has grown past its start.
: DROP-TEXTS ( ^worker -- )
   {: w:^ :}
   w WORKER-FAULT-TEXTS DROP-VEC
   w WORKER-ERROR-TEXTS DROP-VEC
   w WORKER-VIOLATIONS DROP-VEC
   w WORKER-TOOL-ERRORS DROP-VEC ;

\ The message's record, made for it and given back with all it holds however it ends.
: WITH-RECORD ( [ -- ] -- )
   {: q :}
   OWN @ {: outer:^ :}
   WORKERS-NEW {: w:^ :}
   w OWN !
   q [: w DROP-TEXTS  w WORKER-FINISHED DROP-VEC  w WORKER-READER JSON:READ-DISPOSE
        w WORKERS-RELEASE  outer OWN ! ;] finally ;

: CURSOR ( -- ^JSON:cursor ) RECORD WORKER-READER ;
: ID$ ( -- str ) RECORD WORKER-ID @ ;
: METHOD$ ( -- str ) RECORD WORKER-METHOD @ ;
: PARAMS$ ( -- str ) RECORD WORKER-PARAMS @ ;
: TEXT$ ( -- str ) RECORD WORKER-TEXT @ ;
: LEGACY? ( -- bool ) RECORD WORKER-ERA @ LEGACY = ;
\ The record's stage moved by the event.
: MOVE-STAGE ( turn -- ) RECORD WORKER-STAGE @ STAGES-STEP drop RECORD WORKER-STAGE ! ;
\ Whether the record's stage is the one given.
: STAGE? ( stage -- bool ) RECORD WORKER-STAGE @ STAGE-EQ ;
\ Whether a registered method's body runs, before its result.
: METHOD? ( -- bool ) STAGE-METHOD STAGE? ;


\ A value's JSON text at the reader: a container whole, a string with quotes.
: RAW$ ( JSON:reader -- JSON:reader str )
   JSON:READ-TOKEN dup JSON:T-OBJ = over JSON:T-ARR = or if
      drop JSON:READ-VALUE-SPAN$ exit
   then
   JSON:T-STR = if
      JSON:READ-SPAN$ {: s:str :} s STR:DATA 1- s STR:LEN 2 + >str exit
   then
   JSON:READ-SPAN$ ;


\ The token kind of a non-empty JSON text's first value.
: KIND ( str -- n )
   {: text:str :}
   CURSOR text JSON:READ-INIT
   JSON:READ-NEXT {: k:n :}
   JSON:READ-CLOSE k ;

: OBJECT? ( str -- bool ) KIND JSON:T-OBJ = ;


\ Throws E-INPUT with `member`: expected <e>; <fix>.
: INPUT-ERROR ( str str str -- )
   {: ms:str es:str fs:str :}
   REASON:OPEN ms false REASON:QUOTE s" : " REASON:APPEND
   REASON:EXPECTED es REASON:APPEND REASON:FIX fs REASON:APPEND
   E-INPUT REASON:STOP ;

\ Throws E-INPUT with `name`: expected a JSON object; send name as one object.
: OBJECT-ERROR ( str -- )
   {: ns:str :}
   REASON:OPEN ns false REASON:QUOTE s" : " REASON:APPEND
   REASON:EXPECTED s" a JSON object" REASON:APPEND
   REASON:FIX s" send " REASON:APPEND ns REASON:APPEND s"  as one object" REASON:APPEND
   E-INPUT REASON:STOP ;

\ A member of the object called name and whether it is there; text that is
\ no object, empty included, is E-INPUT naming it.
: FIELD? ( str str str -- str bool )
   {: data:str ns:str key:str :}
   data STR:LEN 0= if ns OBJECT-ERROR then
   CURSOR data JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if JSON:READ-CLOSE ns OBJECT-ERROR then
   key JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE s" " false exit then
   RAW$ {: value:str :}
   JSON:READ-CLOSE value true ;

\ Whether a JSON text is a string that decodes to the wanted bytes.
: STRING= ( str str -- bool )
   {: raw:str wanted:str :}
   CURSOR raw JSON:READ-INIT
   JSON:READ-NEXT JSON:T-STR <> if JSON:READ-CLOSE false exit then
   wanted JSON:READ-STR-EQ? {: same:bool :}
   JSON:READ-CLOSE same ;

: METHOD= ( str -- bool ) METHOD$ swap STRING= ;


: BAD ( n n str -- )
   {: status:n code:n why:str :}
   status RECORD WORKER-STATUS !
   code RECORD WORKER-CODE !
   why RECORD WORKER-TEXT !
   ERROR-REPLY RECORD WORKER-REPLY ! ;

: GOOD ( n -- ) RECORD WORKER-REPLY !  200 RECORD WORKER-STATUS ! ;

\ Whether the record's reply is a JSON-RPC error.
: ERROR? ( -- bool )
   RECORD WORKER-REPLY @ {: kind:n :}
   kind ERROR-REPLY = kind STALE-REPLY = or kind UNREAD-REPLY = or
   kind FAILED-REPLY = or ;

: MISMATCH ( -- ) 400 HEADER-MISMATCH s" Header mismatch" BAD ;
: NO-METHOD ( -- ) 404 -32601 s" Method not found" BAD ;
: UNKNOWN-RESOURCE ( -- ) 404 RESOURCE-MISSING s" Resource not found" BAD ;

: SERVER-INFO ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" name" SERVER-NAME @ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" version" SERVER-VERSION @ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: INSTRUCTIONS-FIELD ( ^JSON:writer -- ^JSON:writer )
   INSTRUCTIONS @ STR:LEN 0= if exit then
   JSON:WRITE-COMMA s" instructions" INSTRUCTIONS @ JSON:WRITE-FIELD-S ;


\ An object's JSON text without its braces and the space around them.
: MEMBERS ( str -- str )
   STR:TRIM {: s:str :}
   s STR:DATA 1+ s STR:LEN 2 - >str STR:TRIM ;


\ _meta: the members of meta, empty or an object's text, then serverInfo.
: MODERN-META ( ^JSON:writer str -- ^JSON:writer )
   {: meta:str :}
   JSON:WRITE-COMMA s" _meta" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   meta STR:LEN 0<> if
      meta MEMBERS {: inner:str :}
      inner STR:LEN 0<> if inner JSON:WRITE-RAW JSON:WRITE-COMMA then
   then
   s" io.modelcontextprotocol/serverInfo" JSON:WRITE-KEY
   SERVER-INFO JSON:WRITE-OBJECT-END ;


: VERSIONS ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-ARRAY-START s" 2026-07-28" JSON:WRITE-STRING
   JSON:WRITE-COMMA s" 2025-11-25" JSON:WRITE-STRING JSON:WRITE-ARRAY-END ;


: CAPABILITIES ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-COMMA s" capabilities" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START s" tools" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END
   RESOURCE-COUNT @ 0<> if
      JSON:WRITE-COMMA s" resources" JSON:WRITE-KEY
      JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END
   then
   CAPABILITY-COUNT @ 0 ?do
      JSON:WRITE-COMMA i CAPABILITY-NAME @ i CAPABILITY-TEXT @ JSON:WRITE-FIELD-RAW
   loop
   JSON:WRITE-OBJECT-END ;


: PRIVATE-CACHE ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-COMMA s" ttlMs" 0 JSON:WRITE-FIELD-U
   JSON:WRITE-COMMA s" cacheScope" s" private" JSON:WRITE-FIELD-S ;


\ https://modelcontextprotocol.io/specification/2026-07-28/server/discover
: DISCOVER-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" resultType" s" complete" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" supportedVersions" JSON:WRITE-KEY VERSIONS
   CAPABILITIES s" " MODERN-META INSTRUCTIONS-FIELD PRIVATE-CACHE
   JSON:WRITE-OBJECT-END ;


: INIT-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" protocolVersion" s" 2025-11-25" JSON:WRITE-FIELD-S
   CAPABILITIES
   JSON:WRITE-COMMA s" serverInfo" JSON:WRITE-KEY SERVER-INFO
   INSTRUCTIONS-FIELD
   JSON:WRITE-OBJECT-END ;


: OUTPUT-SCHEMA ( ^JSON:writer n -- ^JSON:writer )
   TOOL-OUTPUT @ {: text:str :}
   s" outputSchema" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START s" type" s" object" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" properties" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START s" data" text JSON:WRITE-FIELD-RAW JSON:WRITE-OBJECT-END
   JSON:WRITE-COMMA s" required" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START s" data" JSON:WRITE-STRING JSON:WRITE-ARRAY-END
   JSON:WRITE-OBJECT-END ;


: WRITE-MEMBER ( JSON:reader ^JSON:writer n -- JSON:reader )
   {: w idx:n :}
   s" outputSchema" JSON:READ-STR-EQ? {: output:bool :}
   JSON:READ-SPAN$ {: key:str :}
   JSON:READ-NEXT drop RAW$ {: value:str :}
   output if w idx OUTPUT-SCHEMA drop exit then
   w key STR:DATA 1- key STR:LEN 2 + >str JSON:WRITE-RAW s" :" JSON:WRITE-RAW value JSON:WRITE-RAW drop ;


: TOOL-ENTRY ( ^JSON:writer n -- ^JSON:writer )
   {: w idx:n :}
   idx TOOL-TEXT @ {: text:str :}
   idx TOOL-WHOLE @ if w text JSON:WRITE-RAW exit then
   w JSON:WRITE-OBJECT-START drop
   CURSOR text JSON:READ-INIT JSON:READ-NEXT drop JSON:READ-NEXT drop
   w idx WRITE-MEMBER
   begin JSON:READ-NEXT JSON:T-KEY = while
      w JSON:WRITE-COMMA drop  w idx WRITE-MEMBER
   repeat JSON:READ-CLOSE
   w JSON:WRITE-OBJECT-END ;


\ Whether the request's caller may see and call the registered tool.
: SHOWN? ( n -- bool )
   TOOL-NAME @ VISIBILITY @ execute ;


: RESULT-START ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   LEGACY? 0= if
      s" resultType" s" complete" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   then ;

: CACHED-END ( ^JSON:writer -- ^JSON:writer )
   LEGACY? 0= if PRIVATE-CACHE s" " MODERN-META then
   JSON:WRITE-OBJECT-END ;


\ https://modelcontextprotocol.io/specification/2026-07-28/server/tools
: LIST-BODY ( ^JSON:writer -- ^JSON:writer )
   RESULT-START
   s" tools" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   false TOOL-COUNT @ 0 ?do
      i SHOWN? if
         if JSON:WRITE-COMMA then
         i TOOL-ENTRY true
      then
   loop drop
   JSON:WRITE-ARRAY-END CACHED-END ;


\ https://modelcontextprotocol.io/specification/2025-11-25/server/resources
: RESOURCES-BODY ( ^JSON:writer -- ^JSON:writer )
   RESULT-START
   s" resources" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   RESOURCE-COUNT @ 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      i RESOURCE-TEXT @ JSON:WRITE-RAW
   loop
   JSON:WRITE-ARRAY-END CACHED-END ;


\ The resource's text with its descriptor's uri and mimeType, strings ADD-RESOURCE
\ checked, and any _meta.
: READ-BODY ( ^JSON:writer -- ^JSON:writer )
   RECORD WORKER-OPENED @ {: idx:n :}
   idx RESOURCE-TEXT @ {: desc:str :}
   RESULT-START
   s" contents" JSON:WRITE-KEY JSON:WRITE-ARRAY-START JSON:WRITE-OBJECT-START
   s" uri" desc s" descriptor" s" uri" FIELD? drop JSON:WRITE-FIELD-RAW
   JSON:WRITE-COMMA s" mimeType"
   desc s" descriptor" s" mimeType" FIELD? drop JSON:WRITE-FIELD-RAW
   desc s" descriptor" s" _meta" FIELD? if
      {: meta:str :}
      JSON:WRITE-COMMA s" _meta" meta JSON:WRITE-FIELD-RAW
   else drop then
   JSON:WRITE-COMMA s" text" idx RESOURCE-PAGE @ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END JSON:WRITE-ARRAY-END CACHED-END ;


: TEMPLATES-BODY ( ^JSON:writer -- ^JSON:writer )
   RESULT-START s" resourceTemplates" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START JSON:WRITE-ARRAY-END CACHED-END ;


: TEXT-BLOCK ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START s" type" s" text" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" text" TEXT$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: RESULT-BLOCKS ( ^JSON:writer -- ^JSON:writer )
   RECORD WORKER-CONTENT-TEXT @ {: blocks:str :}
   blocks STR:LEN 0<> if blocks JSON:WRITE-RAW then ;


: CALL-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   LEGACY? 0= if
      s" resultType" s" complete" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   then
   s" content" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   RECORD WORKER-FAULT @ if TEXT-BLOCK else RESULT-BLOCKS then
   JSON:WRITE-ARRAY-END
   RECORD WORKER-FAULT @ 0= if
      JSON:WRITE-COMMA
      RECORD WORKER-CALLED @ TOOL-WHOLE @ if
         s" structuredContent" TEXT$ JSON:WRITE-FIELD-RAW
      else
         s" structuredContent" JSON:WRITE-KEY
         JSON:WRITE-OBJECT-START s" data" TEXT$ JSON:WRITE-FIELD-RAW JSON:WRITE-OBJECT-END
      then
   then
   JSON:WRITE-COMMA s" isError" RECORD WORKER-FAULT @ JSON:WRITE-FIELD-BOOL
   RECORD WORKER-META-TEXT @ {: meta:str :}
   LEGACY? if
      meta STR:LEN 0<> if JSON:WRITE-COMMA s" _meta" meta JSON:WRITE-FIELD-RAW then
   else meta MODERN-META then
   JSON:WRITE-OBJECT-END ;


: PING-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END ;


: RESULT-BODY ( ^JSON:writer -- ^JSON:writer )
   ID$ JSON:PARSE JSON-RPC:RESULT
   RECORD WORKER-REPLY @ {: kind:n :}
   kind DISCOVER-REPLY = if DISCOVER-BODY else
   kind INIT-REPLY = if INIT-BODY else
   kind LIST-REPLY = if LIST-BODY else
   kind CALL-REPLY = if CALL-BODY else
   kind RESOURCES-REPLY = if RESOURCES-BODY else
   kind READ-REPLY = if READ-BODY else
   kind TEMPLATES-REPLY = if TEMPLATES-BODY else
   kind METHOD-REPLY = if TEXT$ JSON:WRITE-RAW else PING-BODY
   then then then then then then then then
   JSON-RPC:END ;


\ -32022's data: the supported versions and the one requested.
: VERSION-DATA ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START s" supported" JSON:WRITE-KEY VERSIONS
   JSON:WRITE-COMMA s" requested" RECORD WORKER-ASKED @ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


\ -32002's data: the uri the request named, which READ-RESOURCE checked.
: URI-DATA ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" uri" PARAMS$ s" params" s" uri" FIELD? drop JSON:WRITE-FIELD-RAW
   JSON:WRITE-OBJECT-END ;


: ID-FIELD ( ^JSON:writer -- ^JSON:writer )
   ID$ {: id:str :}
   id STR:LEN 0= if exit then
   JSON:WRITE-COMMA s" id" id JSON:WRITE-FIELD-RAW ;


\ A STALE-REPLY's message, part by part: it names the tool and the server.
: STALE-PARTS ( R [ R str -- R ] -- R )
   {: q :}
   s" Unknown tool: " q execute
   TEXT$ q execute
   s" ; if the client's list of " q execute
   SERVER-NAME @ q execute
   s" 's tools names it, that list is out of date" q execute ;

: MESSAGE ( ^JSON:writer -- ^JSON:writer )
   s" message" JSON:WRITE-KEY
   RECORD WORKER-REPLY @ STALE-REPLY <> if TEXT$ JSON:WRITE-STRING exit then
   JSON:WRITE-STRING-START
   [: JSON:WRITE-STRING-PART ;] STALE-PARTS
   JSON:WRITE-STRING-END ;


\ An error reply. Both eras' schemas make its id optional and never null, so
\ an unknown id is left out; JSON-RPC:ERROR's null id is JSON-RPC's own rule.
: ERROR-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START s" jsonrpc" s" 2.0" JSON:WRITE-FIELD-S ID-FIELD
   JSON:WRITE-COMMA s" error" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" code" RECORD WORKER-CODE @ JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA MESSAGE
   RECORD WORKER-REPLY @ FAILED-REPLY = if
      JSON:WRITE-COMMA s" data" RECORD WORKER-DATA-TEXT @ JSON:WRITE-FIELD-RAW
   else
      RECORD WORKER-CODE @ UNSUPPORTED-VERSION = if
         JSON:WRITE-COMMA s" data" JSON:WRITE-KEY VERSION-DATA
      then
      RECORD WORKER-CODE @ RESOURCE-MISSING = if
         JSON:WRITE-COMMA s" data" JSON:WRITE-KEY URI-DATA
      then
   then
   JSON:WRITE-OBJECT-END JSON:WRITE-OBJECT-END ;


: RESPONSE-BODY ( ^JSON:writer -- ^JSON:writer )
   ERROR? if ERROR-BODY else RESULT-BODY then ;


\ The reply written where the message's sink takes it, in place of any reply
\ written before: a response's through HTTP:JSON!, a vector's through ANSWER-W.
: WRITE-REPLY ( -- )
   RECORD WORKER-REPLY-TO @ MATCH sink
      response OF RECORD WORKER-TO @ [: RESPONSE-BODY ;] HTTP:JSON! ENDOF
      vector OF RECORD WORKER-ANSWER-W JSON:RESET RESPONSE-BODY drop ENDOF
   ;MATCH ;

: SEND ( -- ) TURN-SEND MOVE-STAGE  WRITE-REPLY ;


\ A header's value when it arrived exactly once; otherwise empty and false.
: HEADER$ ( HTTP:request str -- str bool )
   {: asked:HTTP:request name:str :}
   asked name HTTP:HEADER-COUNT-OF 1 <> if s" " false exit then
   asked name HTTP:HEADER-OF$ ;


\ A media type without its parameters.
: MEDIA-ESSENCE ( str -- str )
   {: media:str :}
   media 59 STR:INDEX-OF MATCH option
      some OF IDX>N media STR:DATA swap >str ENDOF
      none OF media ENDOF
   ;MATCH STR:TRIM ;


\ Whether a comma-separated header value lists the media type.
: ACCEPT-HAS? ( str str -- bool )
   {: value:str wanted:str :}
   0 value STR:LEN 1+ 0 ?do
      i value STR:LEN = if true else value STR:DATA i + c@ 44 = then if
         {: start:n :}
         value STR:DATA start + i start - >str MEDIA-ESSENCE
         wanted STR:=CI if
            unloop true exit
         then
         i 1+
      then
   loop drop false ;


: ACCEPT? ( HTTP:request -- bool )
   s" Accept" HEADER$ 0= if drop false exit then
   {: value:str :}
   value s" application/json" ACCEPT-HAS?
   value s" text/event-stream" ACCEPT-HAS? and ;

: CONTENT-TYPE? ( HTTP:request -- bool )
   s" Content-Type" HEADER$ 0= if drop false exit then
   MEDIA-ESSENCE s" application/json" STR:=CI ;


\ A JSON body, and Accept offering both application/json and text/event-stream
\ though every answer is JSON.
: TRANSPORT? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked CONTENT-TYPE? asked ACCEPT? and if true exit then
   400 -32600 s" MCP requires JSON and both Accept types" BAD false ;


\ MCP ids are strings or integers, never null.
: MCP-ID? ( str -- bool )
   KIND {: k:n :}
   k JSON:T-STR = k JSON:T-INT = or ;


\ A request, or a notification with an empty id: params, when present, are an
\ object.
: CALL? ( str str str -- bool )
   {: id:str m:str p:str :}
   id STR:LEN 0<> if
      id MCP-ID? 0= if
         400 -32600 s" an id that is not a string or an integer" BAD
         false exit
      then
   then
   id RECORD WORKER-ID !
   m RECORD WORKER-METHOD !
   p RECORD WORKER-PARAMS !
   p STR:LEN 0<> if p OBJECT? 0= if s" params" OBJECT-ERROR then then
   true ;


\ A JSON-RPC response is no request: answered without an id.
: RESPONSE? ( JSON:value JSON:value -- bool )
   drop drop
   400 -32600 s" a response, where MCP takes a request or a notification" BAD
   false ;


\ The reader's code and why answer; its id is the reply's when it is an MCP
\ id, and its null id is unknown.
: INVALID? ( n str JSON:value -- bool )
   {: code:n why:str reply :}
   reply JSON:TEXT$ {: id:str :}
   id MCP-ID? if id RECORD WORKER-ID ! then
   400 code why BAD  UNREAD-REPLY RECORD WORKER-REPLY !  false ;


\ The text of params a message carries, empty for none.
: GIVEN$ ( option<JSON:value> -- str )
   MATCH option
      none OF s" " ENDOF
      some OF JSON:TEXT$ ENDOF
   ;MATCH ;


: ENVELOPE? ( str -- bool )
   {: body:str :}
   body JSON-RPC:>MESSAGE
   MATCH JSON-RPC:message
      request OF {: i m p :}
         i JSON:TEXT$ m JSON:TEXT$ p GIVEN$ CALL? ENDOF
      notification OF {: m p :}
         s" " m JSON:TEXT$ p GIVEN$ CALL? ENDOF
      success OF RESPONSE? ENDOF
      failure OF RESPONSE? ENDOF
      invalid OF {: why:^ wu:n reply :} why wu >str reply INVALID? ENDOF
   ;MATCH ;


\ A member of params._meta, and whether it is there.
: META ( str -- str bool )
   {: key:str :}
   PARAMS$ dup STR:LEN 0= if false exit then
   s" params" s" _meta" FIELD? 0= if false exit then
   s" params._meta" key FIELD? ;


\ Requests carry params._meta with protocolVersion and clientCapabilities: one
\ missing is -32602 (2026-07-28 basic "Per-request protocol fields"), a version
\ other than the header's -32020.
: MODERN? ( str -- bool )
   {: version:str :}
   s" io.modelcontextprotocol/protocolVersion" META 0= if
      drop 400 -32602 s" Protocol version required" BAD false exit
   then
   version STRING= 0= if MISMATCH false exit then
   s" io.modelcontextprotocol/clientCapabilities" META
   if OBJECT? else drop false then
   0= if 400 -32602 s" Client capabilities required" BAD false exit then
   true ;


: ERA? ( str -- bool )
   {: value:str :}
   value s" 2026-07-28" STR:= if
      MODERN RECORD WORKER-ERA ! value MODERN? exit
   then
   value s" 2025-11-25" STR:= if LEGACY RECORD WORKER-ERA ! true exit then
   value RECORD WORKER-ASKED !
   400 UNSUPPORTED-VERSION s" Unsupported protocol version" BAD false ;


\ The era from one MCP-Protocol-Version: 2026-07-28 also requires MODERN?;
\ 2025-11-25, or no header on initialize, is the legacy lifecycle
\ (https://modelcontextprotocol.io/specification/2025-11-25/basic/lifecycle).
: VERSION? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked s" MCP-Protocol-Version" HTTP:HEADER-COUNT-OF 1 > if MISMATCH false exit then
   asked s" MCP-Protocol-Version" HEADER$ if ERA? exit then
   drop
   s" initialize" METHOD= if LEGACY RECORD WORKER-ERA ! true exit then
   MISMATCH false ;


\ An Mcp-Name value, decoded into the worker's record when it is =?base64?...?=.
: DECODED-NAME$ ( str -- str )
   {: header:str :}
   header s" =?base64?" STR:STARTS-WITH? 0= if header exit then
   header STR:LEN 11 <
   header STR:DATA header STR:LEN 2 - + 2 >str s" ?=" STR:= 0=  or if
      s" Mcp-Name" s" an encoded name ending in `?=`"
      s" end the `=?base64?` name with `?=`" INPUT-ERROR
   then
   RECORD WORKER-NAMES {: room :}
   header STR:DATA 9 + header STR:LEN 11 - >str room BASE64:DECODE {: u:n :}
   room 0 SPAN:AT u >str ;


\ The codes of an Mcp-Name that is not a valid encoded name.
: NAME-FAULT? ( n -- bool )
   {: code:n :}
   code E-INPUT = code E-BASE64-FIRST <= code E-BASE64-LAST >= and or ;


\ A modern request's Mcp-Name names the params member at key, a string: the
\ messages are -32602's when the member is absent and when it is no string.
: NAME-HEADER? ( HTTP:request str str str -- bool )
   {: asked:HTTP:request key:str absent:str invalid:str :}
   PARAMS$ s" params" key FIELD? 0= if
      drop 400 -32602 absent BAD false exit
   then
   {: name:str :}
   name KIND JSON:T-STR <> if 400 -32602 invalid BAD false exit then
   asked s" Mcp-Name" HEADER$ 0= if drop MISMATCH false exit then
   [: DECODED-NAME$ ;] catch {: code:n :}
   code 0<> if
      code NAME-FAULT? 0= if code throw then
      drop MISMATCH false exit
   then
   name swap STRING= dup 0= if MISMATCH then ;


\ The modern era's Mcp-Method names the body's method, -32020 otherwise; a
\ tools/call's Mcp-Name names params.name, a resources/read's params.uri.
: HEADERS? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   LEGACY? if true exit then
   asked s" Mcp-Method" HEADER$ 0= if drop MISMATCH false exit then
   METHOD$ swap STRING= 0= if MISMATCH false exit then
   s" tools/call" METHOD= if
      asked s" name" s" Tool name required" s" Invalid tool name" NAME-HEADER? exit
   then
   s" resources/read" METHOD= if
      asked s" uri" s" Resource URI required" s" Invalid resource URI" NAME-HEADER? exit
   then
   true ;


\ The registered tool a JSON name text names, else -1.
: TOOL-OF ( str -- n )
   {: raw:str :}
   TOOL-COUNT @ 0 ?do
      raw i TOOL-NAME @ STRING= if i unloop exit then
   loop -1 ;


: ARGUMENTS ( -- str )
   PARAMS$ s" params" s" arguments" FIELD? 0= if drop s" {}" exit then
   dup OBJECT? 0= if
      s" arguments" OBJECT-ERROR
   then ;


\ A JSON string's text between its quotes, as sent, its escapes kept.
: UNQUOTED$ ( str -- str )
   {: s:str :}
   s STR:DATA 1+ s STR:LEN 2 - >str ;


128 constant NAME-MAX    \ MCP's longest tool name, in bytes

\ params.name, a string, between its quotes as sent, cut to NAME-MAX bytes at
\ a character's start.
: NAMED$ ( -- str )
   PARAMS$ s" params" s" name" FIELD? drop UNQUOTED$ {: name:str :}
   name STR:DATA name NAME-MAX UTF8:FIT >str ;


\ -32602 for a tool the caller cannot call, unknown or hidden: `Unknown tool:
\ <name>; if the client's list of <title>'s tools names it, that list is out of
\ date`, <title> serverInfo's name. TEXT borrows the name from the request,
\ and MESSAGE writes the message from it as the reply is written.
: UNKNOWN-TOOL ( -- )
   400 -32602 NAMED$ BAD  STALE-REPLY RECORD WORKER-REPLY ! ;


\ A held row's id BUF.
: KEEP-ID ( n -- ^n ) BUF:HDR-BYTES * KEEP-IDS + CELL-VIEW ;
: KEEP-REQ ( n -- ^n ) BUF:HDR-BYTES * KEEP-REQS + CELL-VIEW ;
: KEEP-REQ$ ( n -- str ) KEEP-REQ BUF:SPAN$ BUF:BLEN>N >str ;
: KEEP-UNLOCK ( -- ) KEEP-LOCK TASK:RELEASE ;

\ The text written into the BUF, which grows to hold it.
: TEXT-SET ( str ^n -- )
   {: s:str buf:^ :}
   s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:REPLACE ;

: KEEP-FREE? ( n -- bool )
   KEEPS KEEP-PHASE @ MATCH keeping
      free OF true ENDOF
      kept OF false ENDOF
      finishing OF false ENDOF
   ;MATCH ;

\ Under KEEP-LOCK: the first free row, or -1.
: FREE-KEEP ( -- n )
   MAX-HELD 0 ?do i KEEP-FREE? if i unloop exit then loop
   -1 ;

\ Under KEEP-LOCK: a free row kept for the worker's call, its connection
\ taken last, so a throw leaves the row free and the connection the worker's;
\ -1 when every row is kept.
: KEEP-CALL ( -- n )
   FREE-KEEP {: idx:n :}
   idx 0< if -1 exit then
   ID$ idx KEEP-ID TEXT-SET
   RECORD WORKER-TO @ HTTP:REQUEST-ID$ idx KEEP-REQ TEXT-SET
   RECORD WORKER-ERA @ idx KEEPS KEEP-ERA !
   RECORD WORKER-CALLED @ idx KEEPS KEEP-TOOL !
   RECORD WORKER-START @ idx KEEPS KEEP-START !
   RECORD WORKER-FROM @ HTTP:TAKE-OVER drop idx KEEPS KEEP-CONN !
   construct keeping kept idx KEEPS KEEP-PHASE !
   idx ;

\ The row's connection closed with no answer.
: CLOSE-KEPT ( n -- )
   KEEPS KEEP-CONN @ TCP4:CLOSE MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;

: FREE-KEPT ( n -- )
   {: idx:n :}
   KEEP-LOCK TASK:GET
   construct keeping free idx KEEPS KEEP-PHASE !
   KEEP-UNLOCK ;


: REGISTERED? ( str -- bool )
   {: name:str :}
   TOOL-COUNT @ 0 ?do
      name i TOOL-NAME @ STR:= if true unloop exit then
   loop false ;


: TOOLS-RESERVE ( n -- )
   {: n:n :}
   n TOOL-NAME-RESERVE
   n TOOL-TEXT-RESERVE
   n TOOL-OUTPUT-RESERVE
   n TOOL-WHOLE-RESERVE
   n TOOL-INPUT-RESERVE
   n TOOL-BODY-RESERVE ;

: RESOURCES-RESERVE ( n -- )
   {: n:n :}
   n RESOURCE-URI-RESERVE
   n RESOURCE-TEXT-RESERVE
   n RESOURCE-PAGE-RESERVE ;

\ E-SCHEMA's text names the text judged (descriptor, inputSchema, outputSchema, meta,
\ result, content or page), then the place in it; an origin's quotes the origin.

: PUT ( ^u8 ^u8 n -- ^u8 ) {: dst:^ src:^ u:n :}
   src dst u BYTE-COPY  dst u + ;

\ Throws E-SCHEMA with the name of the text judged, then the text.
: SAY ( str str -- )
   {: what:str text:str :}
   REASON:OPEN what REASON:APPEND s"  " REASON:APPEND text REASON:APPEND
   E-SCHEMA REASON:STOP ;

\ Rejects the reader's token in the text judged, given the expected text
\ and the fix: READ-REJECT's E-MEMBER text leaves as E-SCHEMA.
: REJECT ( JSON:reader str str str -- )
   {: what:str want:str fix:str :}
   [: want fix JSON:READ-REJECT ;]
   catch {: code:n :}
   code JSON:E-MEMBER = if what code REASON:TEXT$ SAY then
   code throw ;

\ Puts the text with the key between its first two backticks, "``".
: PUT-KEYED ( ^u8 ^u8 n ^u8 n -- ^u8 )
   {: dst:^ ta:^ tu:n ka:^ ku:n :}
   ta tu >str s" ``" STR:FIND-SUB MATCH option
      none OF tu ENDOF
      some OF IDX>N 1+ ENDOF
   ;MATCH {: at:n :}
   dst ta at PUT ka ku PUT ta at + tu at - PUT ;

: KEY-SCOPE ( JSON:reader ^u8 n ^u8 n ^u8 n ^u8 NUM:alloc-byte-len -- JSON:reader )
   drop {: ka:^ ku:n ea:^ eu:n fa:^ fu:n buf:^ :}
   buf ea eu ka ku PUT-KEYED {: fix:^ :}
   fix fa fu ka ku PUT-KEYED drop
   s" descriptor" buf eu ku + >str fix fu ku + >str REJECT ;

\ Rejects the reader's token in a descriptor, the key put as PUT-KEYED puts it.
: KEY-REJECT ( JSON:reader str str str -- )
   {: key:str want:str fix:str :}
   key STR:DATA key STR:LEN want STR:DATA want STR:LEN fix STR:DATA fix STR:LEN
   want STR:LEN fix STR:LEN + key STR:LEN 2 * + MEM:BYTES-ALLOC-LEN
   [: KEY-SCOPE ;] MEM:WITH-BYTES ;

\ An input's JSON fault leaves as E-SCHEMA, its text after the name of the text
\ judged; on any other code it returns, for the caller to throw on.
: SAY-FAULT ( str n -- )
   {: what:str code:n :}
   code JSON:INPUT-FAULT? if
      what code REASON:TEXT$ SAY
   then ;

\ A reader on the text's first token.
: FIRST-TOKEN ( str ^JSON:cursor -- JSON:reader )
   {: text:str reader :}
   reader text JSON:READ-INIT JSON:READ-NEXT drop ;

\ Whether a JSON text, read whole by reader, is an object; text that is not one
\ JSON value throws the reader's E-JSON-READ-* code.
: OBJECT-TEXT? ( str ^JSON:cursor -- bool )
   {: text:str reader :}
   reader text JSON:READ-INIT JSON:READ-NEXT JSON:T-OBJ = {: object:bool :}
   JSON:READ-FINISH object ;


\ Rejects the text's k-th top-level key, counted from 0, as a repeat.
: REPEAT-REJECT ( n str ^JSON:cursor str -- )
   {: k:n text:str reader what:str :}
   text reader FIRST-TOKEN
   k 0 ?do
      JSON:READ-NEXT drop JSON:READ-NEXT drop JSON:READ-SKIP-VALUE
   loop JSON:READ-NEXT drop
   what s" each top-level member once"
   s" remove the repeated member, keeping one" REJECT ;

: SHAPE-IN ( str ^JSON:cursor str -- )
   {: text:str reader what:str :}
   text reader OBJECT-TEXT? 0= if
      text reader FIRST-TOKEN what
      s" a JSON object" s" write it as one object" REJECT
   then
   text JSON:READ-REPEAT MATCH option
      none OF ENDOF
      some OF text reader what REPEAT-REJECT ENDOF
   ;MATCH ;

\ E-SCHEMA unless the text what names is one JSON object with no top-level key repeated
\ once decoded: JSON.parse keeps a repeated key's last value, so a client would read another.
: SHAPE ( str ^JSON:cursor str -- )
   {: text:str reader what:str :}
   [: text reader what SHAPE-IN ;] catch {: code:n :}
   what code SAY-FAULT
   code 0<> if code throw then ;


\ Whether a schema object's "type" is the string "object".
: WHOLE? ( str -- bool )
   {: text:str :}
   SCHEMA-READER text JSON:READ-INIT JSON:READ-NEXT drop
   s" type" JSON:READ-FIND-KEY if
      JSON:READ-TOKEN JSON:T-STR = if s" object" JSON:READ-STR-EQ? else false then
   else false then {: whole:bool :}
   JSON:READ-FINISH whole ;


\ The reader on the value of a top-level member of a descriptor SHAPE
\ admitted; an absent member is rejected at the descriptor's `}`.
: MEMBER-AT ( str str -- JSON:reader )
   {: text:str key:str :}
   text SCHEMA-READER FIRST-TOKEN
   key JSON:READ-FIND-KEY 0= if
      key s" a member ``" s" add ``" KEY-REJECT
   then ;

: PART ( str str -- str )
   MEMBER-AT RAW$ {: value:str :} JSON:READ-CLOSE value ;


: OBJECT-PART ( str str -- str )
   {: text:str key:str :}
   text key MEMBER-AT
   JSON:READ-TOKEN JSON:T-OBJ <> if
      key s" `` as a JSON object" s" write `` as an object" KEY-REJECT
   then
   RAW$ {: value:str :} JSON:READ-CLOSE value ;


\ The reader on a descriptor member's string value.
: STRING-AT ( str str -- JSON:reader )
   {: text:str key:str :}
   text key MEMBER-AT
   JSON:READ-TOKEN JSON:T-STR <> if
      key s" `` as a string" s" write `` as a JSON string" KEY-REJECT
   then ;

: REQUIRE-STRING ( str str -- )
   STRING-AT JSON:READ-CLOSE ;


\ Whether the reader's token is the JSON string "object".
: OBJECT-STRING? ( JSON:reader -- JSON:reader bool )
   JSON:READ-TOKEN JSON:T-STR = if
      s" object" JSON:READ-STR-EQ?
   else false then ;

\ Rejects an inputSchema whose root `type` is not "object", as MCP's Tool
\ type requires; an absent `type` at the root's `}`.
: OBJECT-ROOT ( str -- )
   SCHEMA-READER FIRST-TOKEN
   s" type" JSON:READ-FIND-KEY if
      OBJECT-STRING? if JSON:READ-CLOSE else
         s" inputSchema" S\" `type` as `\"object\"`"
         S\" write `type` as `\"object\"`" REJECT
      then
   else
      s" inputSchema" s" a member `type`"
      S\" add `\"type\":\"object\"`" REJECT
   then ;

\ A throw may leave row idx on the released arena: ADD-TOOL has not counted it.
: INPUT-SCHEMA ( str n -- )
   {: in:str idx:n :}
   ARENA:NEW {: ar:^ :}
   [: in JSON:PARSE ar JSON-SCHEMA:COMPILE-ASSERTING idx TOOL-INPUT !
      in OBJECT-ROOT ;] catch
   {: code:n :}
   code REASON:TEXT$ {: text:str :}
   code 0<> if ar ARENA:RELEASE then
   code JSON-SCHEMA:E-SCHEMA = if s" inputSchema" text SAY then
   s" inputSchema" code SAY-FAULT
   code 0<> if code throw then ;


\ The offset of the first byte UTF8:NEXT answers raw-byte for, else -1.
: BAD-BYTE ( str -- n ) {: s:str :}
   0 begin dup s STR:LEN < while
      s swap UTF8:NEXT MATCH UTF8:scalar-step
         scalar OF nip ENDOF
         raw-byte OF nip 1- exit ENDOF
      ;MATCH
   repeat drop -1 ;

: REQUIRE-UTF8 ( str -- ) {: page:str :}
   page BAD-BYTE {: at:n :}
   at 0 < if exit then
   REASON:OPEN s" page " REASON:APPEND
   page STR:DATA dup at + 1 1 0 REJECTION:POSITION drop REASON:AT
   REASON:EXPECTED s" UTF-8 text" REASON:APPEND
   REASON:FOUND page STR:DATA at + c@ REASON:BYTE
   REASON:FIX s" encode the page as UTF-8" REASON:APPEND
   E-SCHEMA REASON:STOP ;


: REGISTERED-URI? ( str -- bool )
   {: uri:str :}
   RESOURCE-COUNT @ 0 ?do
      uri i RESOURCE-URI @ STR:= if true unloop exit then
   loop false ;


: DECODE-COPY ( JSON:reader ^VEC:vector<u8> -- JSON:reader SPAN:span<u8> )
   {: v:^ :}
   v JSON:READ-STR {: s:str :}
   s STR:LEN MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: name :}
   s name SPAN:COPY  name ;

\ The storage is kept for the process, as the registry is; the descriptor passed SHAPE.
: DECODED-MEMBER ( str str [ str -- bool ] -- SPAN:span<u8> )
   {: text:str key:str registered? :}
   text key STRING-AT JSON:READ-SPAN$ STR:LEN {: ru:n :}
   ru 0= if
      key s" `` as a non-empty string" s" give `` a value" KEY-REJECT
   then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v DECODE-COPY ;] [: v VEC:DELETE ;] finally {: name :}
   JSON:READ-CLOSE
   name SPAN:$ registered? execute if name MEM:FREE-SPAN E-DUPLICATE throw then
   name ;


\ On a content block's open: E-SCHEMA unless it has a string "type" and no
\ second one, which a client would read instead; the reader moves past its close.
: BLOCK ( JSON:reader -- JSON:reader )
   JSON:READ-TOKEN JSON:T-OBJ <> if
      s" content" s" a content block object"
      s" write each block as an object" REJECT
   then
   s" type" JSON:READ-FIND-KEY 0= if
      s" content" s" a member `type`" s" give the block its `type`" REJECT
   then
   JSON:READ-TOKEN JSON:T-STR <> if
      s" content" s" `type` as a string"
      s" write `type` as a JSON string" REJECT
   then
   s" type" JSON:READ-FIND-KEY if
      s" content" s" one member `type`" s" remove the repeated `type`" REJECT
   then ;


: BLOCKS-IN ( str -- str )
   {: text:str :}
   CURSOR text JSON:READ-INIT
   JSON:READ-NEXT JSON:T-ARR <> if
      s" content" s" a JSON array of content blocks"
      s" write the blocks in an array" REJECT
   then
   JSON:READ-NEXT JSON:T-ARR-END = if JSON:READ-FINISH s" " exit then
   JSON:READ-SPAN$ STR:DATA {: first:^ :}
   begin BLOCK JSON:READ-NEXT JSON:T-ARR-END = until
   JSON:READ-SPAN$ STR:DATA {: close:^ :}
   JSON:READ-FINISH first close first - >str ;


\ The objects of a JSON array of MCP content blocks, from the first's open
\ through the space before the array's close; empty for an empty array.
: BLOCKS ( str -- str )
   [: BLOCKS-IN ;] catch {: code:n :}
   code 0= if exit then
   drop s" content" code SAY-FAULT  code throw ;


\ A result that is not one JSON object is rejected when the tool's
\ outputSchema has type object; text that is not JSON throws the reader's code.
: RESULT-SHAPE ( str -- ) {: text:str :}
   text CURSOR OBJECT-TEXT? if exit then
   RECORD WORKER-CALLED @ TOOL-WHOLE @ 0= if exit then
   text CURSOR FIRST-TOKEN s" result"
   s" a JSON object, as the tool's outputSchema has type `object`"
   s" answer one JSON object" REJECT ;


\ Rejects meta naming serverInfo at that key; meta passed SHAPE.
: NO-SERVER-INFO ( str -- ) {: meta:str :}
   meta CURSOR FIRST-TOKEN
   begin JSON:READ-NEXT JSON:T-KEY = while
      s" io.modelcontextprotocol/serverInfo" JSON:READ-STR-EQ? if
         s" meta" s" no member `io.modelcontextprotocol/serverInfo`"
         s" remove it: the server writes its own" REJECT
      then
      JSON:READ-NEXT drop JSON:READ-SKIP-VALUE
   repeat JSON:READ-CLOSE ;


\ Bodies run on several workers at once, so meta and blocks are read by the worker's CURSOR.
: RESULT! ( str str str bool -- )
   {: text:str meta:str extra:str fault:bool :}
   STAGE-CALLING STAGE? 0= if E-STATE throw then
   fault 0= if text RESULT-SHAPE then
   meta STR:LEN 0<> if
      meta CURSOR s" meta" SHAPE
      meta NO-SERVER-INFO
   then
   extra BLOCKS {: blocks:str :}
   text RECORD WORKER-TEXT !
   meta RECORD WORKER-META-TEXT !
   blocks RECORD WORKER-CONTENT-TEXT !
   fault RECORD WORKER-FAULT !
   CALL-REPLY GOOD SEND ;

\ The vector in a record's cell, made when the cell holds none.
: MADE-VEC ( ^^VEC:vector<u8> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ NULL-PTR = if HEAP:ALLOCATOR 0 [type] u8 VEC:NEW c ! then
   c @ ;

\ Under LOG the text is copied: its debug line is written after the body returns.
: TOOL-ERROR ( str -- )
   {: text:str :}
   LOGGING @ 0= if text s" " s" []" true RESULT! exit then
   RECORD WORKER-TOOL-ERRORS MADE-VEC {: v:^ :}
   v 0 VEC:RESIZE  text v VEC:APPEND
   v VEC:BYTES s" " s" []" true RESULT! ;

\ In a method's body, its result, written at once; text that is not one JSON
\ value throws the reader's code.
: METHOD-RESULT ( str -- )
   {: text:str :}
   text CURSOR OBJECT-TEXT? drop
   text RECORD WORKER-TEXT !
   METHOD-REPLY GOOD SEND ;

\ The worker's violation vector.
: VIOLATION ( -- ^VEC:vector<u8> ) RECORD WORKER-VIOLATIONS MADE-VEC ;

\ Whether the arguments satisfy the tool's inputSchema; false gives the tool
\ error `arguments` and the violation.
: ADMITTED? ( str n -- bool )
   {: args:str idx:n :}
   VIOLATION {: v:^ :}
   v 0 VEC:RESIZE  s" arguments" v VEC:APPEND
   args JSON:PARSE idx TOOL-INPUT @ v JSON-SCHEMA:VALID?
   dup if exit then
   v VEC:BYTES TOOL-ERROR ;


\ The body gives its result once, through RESULT, RESULT-META, RESULT-CONTENT or
\ RESULT-ERROR, before it returns, or HOLDs the call.
: RUN-TOOL ( -- )
   PARAMS$ s" params" s" name" FIELD? 0= if
      s" name" s" a member naming the tool" s" add `name` to params" INPUT-ERROR
   then
   dup KIND JSON:T-STR <> if
      s" name" s" a JSON string" s" send the tool's name as a string" INPUT-ERROR
   then
   TOOL-OF {: idx:n :}
   idx 0< if UNKNOWN-TOOL SEND exit then
   idx SHOWN? 0= if UNKNOWN-TOOL SEND exit then
   ARGUMENTS {: args:str :}
   idx RECORD WORKER-CALLED !
   TURN-CALL MOVE-STAGE
   args idx ADMITTED? 0= if exit then
   args idx TOOL-BODY @ execute
   STAGE-CALLING STAGE? if E-STATE throw then ;


\ The registered resource a JSON uri text names, else -1.
: RESOURCE-OF ( str -- n )
   {: raw:str :}
   RESOURCE-COUNT @ 0 ?do
      raw i RESOURCE-URI @ STRING= if i unloop exit then
   loop -1 ;


\ params.uri not a string is E-INPUT, which HANDLE answers -32602.
: READ-RESOURCE ( -- )
   PARAMS$ s" params" s" uri" FIELD? 0= if
      s" uri" s" a member naming the resource" s" add `uri` to params" INPUT-ERROR
   then
   dup KIND JSON:T-STR <> if
      s" uri" s" a JSON string" s" send the resource's uri as a string" INPUT-ERROR
   then
   RESOURCE-OF {: idx:n :}
   idx 0< if UNKNOWN-RESOURCE SEND exit then
   idx RECORD WORKER-OPENED !
   READ-REPLY GOOD SEND ;


: INITIALIZE ( -- )
   LEGACY? if INIT-REPLY GOOD else NO-METHOD then SEND ;

: DISCOVER ( -- )
   LEGACY? if NO-METHOD else DISCOVER-REPLY GOOD then SEND ;

\ Over HTTP a 2025-11-25 notification is accepted, 202 with no body, before
\ any method runs (2025-11-25 transports); 2026-07-28 takes only requests.
: HTTP-NOTIFIED ( -- )
   LEGACY? if RECORD WORKER-TO @ 202 HTTP:STATUS! exit then
   400 -32600 s" Request id required" BAD SEND ;

\ ANSWER's notification has no reply, as JSON-RPC's never has.
: NOTIFIED ( -- )
   RECORD WORKER-REPLY-TO @ MATCH sink
      response OF HTTP-NOTIFIED ENDOF
      vector OF ENDOF
   ;MATCH ;


4096 constant TEXT-MAX    \ the most bytes of one text on a LOG line

\ The text, or its first bytes up to TEXT-MAX cut at a character's start and
\ then ` [<n> B]`, n its length.
: TEXT-CUT+ ( str -- )
   {: s:str :}
   s STR:LEN TEXT-MAX <= if s LOG:TEXT+ exit then
   s TEXT-MAX UTF8:FIT {: cut:n :}
   s STR:DATA cut >str LOG:TEXT+
   s"  [" LOG:TEXT+  s STR:LEN LOG:INT+  s"  B]" LOG:TEXT+ ;


\ The params member that names what the method acts on; empty for none.
: TARGET-KEY$ ( -- str )
   s" tools/call" METHOD= if s" name" exit then
   s" resources/read" METHOD= if s" uri" exit then
   s" " ;


: TARGET+ ( -- )
   TARGET-KEY$ {: key:str :}
   key STR:LEN 0= PARAMS$ STR:LEN 0= or if exit then
   \ JSON-RPC's params may be an array, which FIELD? rejects.
   PARAMS$ KIND JSON:T-OBJ <> if exit then
   PARAMS$ s" params" key FIELD? 0= if drop exit then
   dup KIND JSON:T-STR <> if drop exit then
   s"  " LOG:TEXT+  UNQUOTED$ TEXT-CUT+ ;


: LOGGED ( -- )
   LOGGING @ 0<> if exit then
   LOG:INFO s" mcp" LOG:LINE
   METHOD$ UNQUOTED$ TEXT-CUT+  TARGET+
   LOG:;LINE ;


\ The method and target; `-` when no method was read.
: CALL+ ( -- )
   METHOD$ STR:LEN 0= if s" -" LOG:TEXT+ exit then
   METHOD$ UNQUOTED$ TEXT-CUT+  TARGET+ ;


\ Whether the reply SEND began is a tool error.
: TOOL-ERROR? ( -- bool ) RECORD WORKER-REPLY @ CALL-REPLY = RECORD WORKER-FAULT @ and ;

\ Whether the reply's text may quote the message's arguments.
: QUOTES? ( -- bool ) TOOL-ERROR? RECORD WORKER-REPLY @ UNREAD-REPLY = or ;

\ The reply SEND began, without its text.
: REPLY+ ( -- )
   TOOL-ERROR? if s" tool error" LOG:TEXT+ exit then
   ERROR? if s" error " LOG:TEXT+  RECORD WORKER-CODE @ LOG:INT+ exit then
   s" ok" LOG:TEXT+ ;

\ A failed reply's text.
: WHY+ ( -- )
   s" : " LOG:TEXT+
   RECORD WORKER-REPLY @ STALE-REPLY = if [: LOG:TEXT+ ;] STALE-PARTS exit then
   TEXT$ TEXT-CUT+ ;

\ The reason the throw stated, else the code's declared text.
: STATED$ ( str n -- str )
   {: why:str code:n :}
   why STR:LEN 0<> if why exit then
   code ERROR:TEXT$ ;

\ The worker's fault message for the code with the text: `<code> <name>: <text>`;
\ `<code>: <text>` with no declared name, the number alone with no text either.
: FAULT$ ( str n -- str )
   {: text:str code:n :}
   RECORD WORKER-FAULT-TEXTS MADE-VEC {: v:^ :}
   v 0 VEC:RESIZE  code FMT:INT$ v VEC:APPEND
   code ERROR:NAME$ {: name:str :}
   name STR:LEN 0<> if s"  " v VEC:APPEND  name v VEC:APPEND then
   name STR:LEN text STR:LEN or 0= if v VEC:BYTES exit then
   s" : " v VEC:APPEND  text v VEC:APPEND
   v VEC:BYTES ;

\ Whether the code is a body read HTTP:BODY$ did not complete before the
\ reply began, which HTTP answers with the read's rejection.
: READ-REJECTED? ( n -- bool )
   E-HTTP-BODY-READ = STAGE-IDLE STAGE? and ;

\ The record's outcome, given the reason the throw stated and the message's
\ fault or 0. A rejected body read is the status HTTP answers it with, never a
\ fault, and `unanswered` when HTTP answers nothing.
: OUTCOME+ ( str n -- )
   {: why:str code:n :}
   code READ-REJECTED? if
      RECORD WORKER-FROM @ HTTP:BODY-REJECTION {: status:n :}
      status 0= if s" unanswered" LOG:TEXT+ exit then
      s" rejected " LOG:TEXT+  status LOG:INT+ exit
   then
   code 0<> if s" fault " LOG:TEXT+  why code STATED$ code FAULT$ TEXT-CUT+ exit then
   STAGE-SENT STAGE? if
      REPLY+  ERROR? QUOTES? 0= and if WHY+ then exit
   then
   STAGE-HOLDING STAGE? if s" held" LOG:TEXT+ exit then
   s" notified" LOG:TEXT+ ;

\ `req <id> `, which opens each line under LOG.
: REQ+ ( str -- )
   {: id:str :}
   s" req " LOG:TEXT+  id LOG:TEXT+  s"  " LOG:TEXT+ ;

\ A tools/call's params.arguments as sent, when params is an object that has
\ them, under the id text.
: ARGUMENTS-LOGGED ( str -- )
   {: id:str :}
   METHOD$ STR:LEN 0= if exit then
   s" tools/call" METHOD= 0= if exit then
   PARAMS$ STR:LEN 0= if exit then
   PARAMS$ OBJECT? 0= if exit then
   PARAMS$ s" params" s" arguments" FIELD? 0= if drop exit then
   {: args:str :}
   LOG:DEBUG s" mcp" LOG:LINE  id REQ+
   s" arguments " LOG:TEXT+  args TEXT-CUT+
   LOG:;LINE ;

\ A text that may quote the message, under the id text, given the message's
\ fault or 0.
: WHY-LOGGED ( str n -- )
   {: id:str code:n :}
   code 0<> STAGE-SENT STAGE? 0= or if exit then
   QUOTES? 0= if exit then
   LOG:DEBUG s" mcp" LOG:LINE  id REQ+  REPLY+ WHY+  LOG:;LINE ;

\ ` in <n> us`, n the whole microseconds since the TIME:MONO-NS reading.
: ELAPSED+ ( n -- )
   s"  in " LOG:TEXT+  TIME:MONO-NS swap - 1000 / LOG:INT+  s"  us" LOG:TEXT+ ;

\ The level of the line for the message's fault or 0.
: LEVEL ( n -- LOG:level )
   {: code:n :}
   code 0= code READ-REJECTED? or if LOG:INFO exit then
   LOG:ERROR ;

\ With LOG, the message's line under the id text, given the reason the throw
\ stated and its fault or 0.
: MESSAGE-LOGGED ( str str n -- )
   {: id:str why:str code:n :}
   LOGGING @ 0= if exit then
   code LEVEL s" mcp" LOG:LINE  id REQ+
   CALL+  s"  -> " LOG:TEXT+  why code OUTCOME+
   RECORD WORKER-START @ ELAPSED+
   LOG:;LINE
   id ARGUMENTS-LOGGED
   id code WHY-LOGGED ;

\ With LOG, FINISH's line for the held row, under the id of the request
\ that held it, given the reason the quotation's throw stated and its code or 0.
: HELD-LOGGED ( n str n -- )
   {: idx:n why:str code:n :}
   LOGGING @ 0= if exit then
   idx KEEP-REQ$ {: id:str :}
   code LEVEL s" mcp" LOG:LINE  id REQ+
   s" tools/call " LOG:TEXT+
   idx KEEPS KEEP-TOOL @ TOOL-NAME @ LOG:TEXT+
   s"  -> " LOG:TEXT+  why code OUTCOME+
   idx KEEPS KEEP-START @ ELAPSED+
   LOG:;LINE
   id code WHY-LOGGED ;


\ The reply to the method Habu answers itself that the comparison finds the name to be, and
\ true; else a reply that does nothing, and false. The 2026-07-28 era has no ping.
: OWN-REPLY ( str [ str str -- bool ] -- [ -- ] bool )
   {: m:str same :}
   m s" initialize" same execute if [: INITIALIZE ;] true exit then
   m s" server/discover" same execute if [: DISCOVER ;] true exit then
   m s" tools/list" same execute if [: LIST-REPLY GOOD SEND ;] true exit then
   m s" ping" same execute if
      [: LEGACY? if PING-REPLY GOOD else NO-METHOD then SEND ;] true exit
   then
   m s" tools/call" same execute if [: RUN-TOOL ;] true exit then
   m s" resources/list" same execute if [: RESOURCES-REPLY GOOD SEND ;] true exit then
   m s" resources/read" same execute if [: READ-RESOURCE ;] true exit then
   m s" resources/templates/list" same execute if
      [: TEMPLATES-REPLY GOOD SEND ;] true exit
   then
   [: ;] false ;

\ Whether DISPATCH answers the method itself.
: OWN-METHOD? ( str -- bool ) [: STR:= ;] OWN-REPLY nip ;

: REGISTERED-METHOD? ( str -- bool )
   {: name:str :}
   METHOD-COUNT @ 0 ?do
      name i METHOD-NAME @ STR:= if true unloop exit then
   loop false ;

\ The registered method the request names, else -1.
: METHOD-OF ( -- n )
   METHOD-COUNT @ 0 ?do
      i METHOD-NAME @ METHOD= if i unloop exit then
   loop -1 ;

\ Whether ADD-CAPABILITY added the member.
: ADDED? ( str -- bool )
   {: name:str :}
   CAPABILITY-COUNT @ 0 ?do
      name i CAPABILITY-NAME @ STR:= if true unloop exit then
   loop false ;

\ The body gives its result once, through RESULT or METHOD-ERROR, before it returns.
: RUN-METHOD ( n -- )
   {: idx:n :}
   TURN-INVOKE MOVE-STAGE
   idx METHOD-BODY @ execute
   METHOD? if E-STATE throw then ;

: DISPATCH ( -- )
   LOGGED
   ID$ STR:LEN 0= if NOTIFIED exit then
   METHOD$ [: STRING= ;] OWN-REPLY if execute exit then drop
   METHOD-OF {: idx:n :}
   idx 0< if NO-METHOD SEND exit then
   idx RUN-METHOD ;


: PROCESS ( -- )
   RECORD WORKER-FROM @ {: asked:HTTP:request :}
   asked TRANSPORT? 0= if SEND exit then
   asked HTTP:BODY$ ENVELOPE? 0= if SEND exit then
   asked VERSION? 0= if SEND exit then
   asked HEADERS? 0= if SEND exit then
   DISPATCH ;


\ The reply's sink.
: OPENED-TO ( sink -- ) RECORD WORKER-REPLY-TO ! ;


\ The fault a message's caught code is, which its line names: none for
\ E-INPUT before the reply began, which FAULTED answers -32602.
: FAULT-OF ( n -- n )
   {: code:n :}
   STAGE-IDLE STAGE? code E-INPUT = and if 0 exit then
   code ;

\ The -32603 reply to the code, status 500, for the reply written next: its
\ message the code with its declared name and text, never the reason its
\ throw stated, which only the log line holds.
: INTERNAL ( n -- )
   {: code:n :}
   500 -32603 code ERROR:TEXT$ code FAULT$ BAD ;

\ The response ANSWER-W holds once the quotation has written it, sent on the
\ row's connection with the record's status under the id of the request that
\ held it; a throw closes the connection.
: KEPT-SEND ( n [ -- ] -- )
   {: idx:n q :}
   q catch {: code:n :}
   code 0<> if idx CLOSE-KEPT code throw then
   idx KEEPS KEEP-CONN @ idx KEEP-REQ$
   RECORD WORKER-STATUS @ s" application/json"
   RECORD WORKER-ANSWER-W JSON:WRITTEN$ HTTP:REPLY drop ;

\ The worker's vector for a held call's response.
: FINISH-VEC ( -- ^VEC:vector<u8> ) RECORD WORKER-FINISHED MADE-VEC ;

\ ANSWER-W closed and the held call's response vector given back, once sent.
: FINISH-CLOSE ( -- )
   RECORD WORKER-ANSWER-W JSON:CLOSE
   RECORD WORKER-FINISHED DROP-VEC ;

\ Under HANDLE: the connection HOLD took is now the message's sink, answered
\ from a vector by HTTP:REPLY as FINISH answers it.
: KEPT-FAULT ( n n -- )
   {: idx:n code:n :}
   construct sink vector RECORD WORKER-REPLY-TO !
   RECORD WORKER-ANSWER-W FINISH-VEC JSON:OPEN drop
   [: idx [: code INTERNAL WRITE-REPLY ;] KEPT-SEND ;] [: FINISH-CLOSE ;] finally ;

\ A body's throw after HOLD: the -32603 response goes on the connection HOLD
\ took, the stage stays at holding, and the row is freed.
: HELD-FAULT ( n -- )
   RECORD WORKER-HOLDING @ {: code:n idx:n :}
   [: idx code KEPT-FAULT ;] [: idx FREE-KEPT ;] finally ;

\ A caught code and its text: E-INPUT before the reply began is -32602 with the
\ text, a rejected body read throws on, any other is -32603 in any reply's place.
: FAULTED ( str n -- )
   {: why:str code:n :}
   code 0= if exit then
   code READ-REJECTED? if why code REASON:THROW then
   code FAULT-OF 0= if 400 -32602 why BAD SEND exit then
   STAGE-HOLDING STAGE? if code HELD-FAULT exit then
   code INTERNAL SEND ;


\ WORKER-SLOT's E-HTTP-HANDLE, on a task that is no request worker, as E-STATE.
: ON-WORKER ( -- )
   [: HTTP:WORKER-SLOT drop ;] catch {: code:n :}
   code 0= if exit then
   code E-HTTP-HANDLE = if E-STATE throw then
   code throw ;


\ Under KEEP-LOCK: whether the held row was kept, now finishing.
: CLAIM-ROW ( n -- bool )
   {: idx:n :}
   idx KEEPS KEEP-PHASE @ MATCH keeping
      free OF false ENDOF
      kept OF true ENDOF
      finishing OF false ENDOF
   ;MATCH {: ok:bool :}
   ok if construct keeping finishing idx KEEPS KEEP-PHASE ! then
   ok ;

\ The worker's record set as for the held call's body, its reply written into
\ FINISH-VEC.
: RESUME ( n -- )
   {: idx:n :}
   construct sink vector OPENED-TO
   idx KEEP-ID BUF:SPAN$ BUF:BLEN>N >str RECORD WORKER-ID !
   idx KEEPS KEEP-ERA @ RECORD WORKER-ERA !
   idx KEEPS KEEP-TOOL @ RECORD WORKER-CALLED !
   TURN-CALL MOVE-STAGE ;

\ The quotation run as the body; E-STATE when it gives no result.
: COMPOSE ( [ -- ] -- )
   execute
   STAGE-SENT STAGE? 0= if E-STATE throw then ;

\ The body's response written, or the -32603 reply to its throw.
: ANSWER-HELD ( n [ -- ] -- )
   {: idx:n q :}
   [: q COMPOSE ;] catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   idx why code HELD-LOGGED
   why code FAULTED ;

: SEND-HELD ( n [ -- ] -- )
   {: idx:n q :}
   idx [: idx q ANSWER-HELD ;] KEPT-SEND ;

\ The response sent on the row's connection.
: REPLY-HELD ( n [ -- ] -- )
   {: idx:n q :}
   idx RESUME
   RECORD WORKER-ANSWER-W FINISH-VEC JSON:OPEN drop
   [: idx q SEND-HELD ;] [: FINISH-CLOSE ;] finally ;


\ The message's envelope checked, then dispatched; the text is kept for catch.
: CARRIED ( str -- str )
   dup ENVELOPE? if DISPATCH else SEND then ;


\ The message answered into ANSWER-W, open on the caller's vector.
: VEC-ANSWER ( str str -- ) {: msg:str id:str :}
   [: msg CARRIED ;] catch {: code:n :} drop
   code REASON:TEXT$ {: why:str :}
   code FAULT-OF {: fault:n :}
   [: why code FAULTED ;] [: id why fault MESSAGE-LOGGED ;] finally ;

\ HANDLE's message answered, its reply written through HTTP:JSON!, and logged.
: RESPOND ( HTTP:response -- )
   {: answer:HTTP:response :}
   [: PROCESS ;] catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   code FAULT-OF {: fault:n :}
   [: why code FAULTED ;]
   [: answer HTTP:REQUEST-ID$ why fault MESSAGE-LOGGED ;] finally ;

\ The status of the reply HANDLE wrote; a 2025-11-25 notification, answered
\ 202 at once, and a held call have none.
: DELIVER ( HTTP:response -- )
   {: answer:HTTP:response :}
   STAGE-SENT STAGE? 0= if exit then
   answer RECORD WORKER-STATUS @ HTTP:STATUS! ;

public

\ The server's name and version in serverInfo. The texts are borrowed and
\ outlive the server, as literals do. E-STATE while HTTP serves.
: SERVER-INFO! ( str str -- )
   {: name:str version:str :}
   HTTP:RUNNING? if E-STATE throw then
   name SERVER-NAME !
   version SERVER-VERSION ! ;


\ Guidance for the model on using this server: "instructions" in initialize and
\ server/discover results, left out while the text is empty. The text is
\ borrowed and outlives the server, as literals do. E-STATE while HTTP serves.
: INSTRUCTIONS! ( str -- )
   HTTP:RUNNING? if E-STATE throw then
   INSTRUCTIONS ! ;


\ From the next HTTP:START on each message answered writes its LOG lines; it lasts
\ across STOP. E-STATE while HTTP serves.
: LOG ( -- )
   HTTP:RUNNING? if E-STATE throw then
   1 LOGGING ! ;


\ False hides the named tool from HANDLE's or ANSWER's caller as an unknown one; the
\ default admits every tool; it may ask BEARER:CLAIM$. _meta.ui.visibility ["app"]
\ keeps a tool listed but widget-only.
: VISIBLE! ( [ str -- bool ] -- )
   HTTP:RUNNING? if E-STATE throw then
   VISIBILITY ! ;


\ A borrowed MCP Tool descriptor, which must outlive the server, and its body. It needs a
\ non-empty string name and object schemas; an outputSchema typed "object" needs object results.
\ A built program keeps none: it adds them at run time.
: ADD-TOOL ( str [ str -- ] -- )
   {: desc:str body :}
   HTTP:RUNNING? if E-STATE throw then
   desc SCHEMA-READER s" descriptor" SHAPE
   desc s" inputSchema" OBJECT-PART {: input:str :}
   desc s" outputSchema" PART {: output:str :}
   output SCHEMA-READER s" outputSchema" SHAPE
   output WHOLE? {: whole:bool :}
   TOOL-COUNT @ {: idx:n :}
   idx 1+ TOOLS-RESERVE
   desc s" name" [: REGISTERED? ;] DECODED-MEMBER {: name :}
   [: input idx INPUT-SCHEMA ;] catch {: code:n :}
   code 0<> if name MEM:FREE-SPAN code throw then
   name SPAN:$ idx TOOL-NAME !
   desc idx TOOL-TEXT !
   output idx TOOL-OUTPUT !
   whole idx TOOL-WHOLE !
   body idx TOOL-BODY !
   idx 1+ TOOL-COUNT ! ;


\ A borrowed MCP Resource descriptor, with a non-empty string uri and string name and mimeType,
\ and the UTF-8 page resources/read answers; both must outlive the server. A built program
\ keeps none: it adds them at run time.
: ADD-RESOURCE ( str str -- )
   {: desc:str page:str :}
   HTTP:RUNNING? if E-STATE throw then
   desc SCHEMA-READER s" descriptor" SHAPE
   desc s" name" REQUIRE-STRING
   desc s" mimeType" REQUIRE-STRING
   page REQUIRE-UTF8
   RESOURCE-COUNT @ {: idx:n :}
   idx 1+ RESOURCES-RESERVE
   desc s" uri" [: REGISTERED-URI? ;] DECODED-MEMBER {: uri :}
   uri SPAN:$ idx RESOURCE-URI !
   desc idx RESOURCE-TEXT !
   page idx RESOURCE-PAGE !
   idx 1+ RESOURCE-COUNT ! ;


\ A body's result: one JSON value, a method's JSON-RPC result as given. E-STATE outside a body
\ or after its result; else the reader's E-JSON-READ-* code or E-SCHEMA, answered -32603.
: RESULT ( str -- )
   METHOD? if METHOD-RESULT exit then
   s" " s" []" false RESULT! ;

\ RESULT, plus the result's _meta object, which reaches the host's widget and not the
\ model (OpenAI Apps SDK); empty meta adds none, and E-SCHEMA names the meta it rejects.
: RESULT-META ( str str -- )
   s" []" false RESULT! ;


\ RESULT, plus a JSON array of MCP content blocks, such as a text of the tool's own, an
\ image or an embedded resource, that is the result's content as given; E-SCHEMA unless
\ blocks is one JSON array of objects, each with one string "type".
: RESULT-CONTENT ( str str -- )
   {: text:str extra:str :}
   text s" " extra false RESULT! ;


\ A body's tool error: the message as text content, isError true.
: RESULT-ERROR ( str -- ) TOOL-ERROR ;


\ A method's name, borrowed to outlive the server, and the body the file's header describes.
\ A method Habu answers, or one registered, is E-DUPLICATE; E-STATE while HTTP serves.
: ADD-METHOD ( str [ -- ] -- )
   {: name:str body :}
   HTTP:RUNNING? if E-STATE throw then
   name OWN-METHOD? name REGISTERED-METHOD? or if E-DUPLICATE throw then
   METHOD-COUNT @ {: idx:n :}
   idx 1+ METHOD-NAME-RESERVE
   idx 1+ METHOD-BODY-RESERVE
   name idx METHOD-NAME !
   body idx METHOD-BODY !
   idx 1+ METHOD-COUNT ! ;


\ In a method's body before its result: the request's params object, borrowed for the
\ call, `{}` when it has none.
: METHOD-PARAMS ( -- str )
   METHOD? 0= if E-STATE throw then
   PARAMS$ dup STR:LEN 0= if drop s" {}" then ;


\ A method body's JSON-RPC error in place of its result, status 200 over HTTP: code, message
\ and data, a JSON object, else E-SCHEMA. The message is copied for the line logged later.
: METHOD-ERROR ( n str str -- )
   {: code:n msg:str data:str :}
   METHOD? 0= if E-STATE throw then
   data CURSOR s" data" SHAPE
   RECORD WORKER-ERROR-TEXTS MADE-VEC {: v:^ :}
   v 0 VEC:RESIZE  msg v VEC:APPEND
   200 code v VEC:BYTES BAD
   data RECORD WORKER-DATA-TEXT !
   FAILED-REPLY RECORD WORKER-REPLY !
   SEND ;


\ A capabilities member after tools and resources: its name and JSON object value, both
\ borrowed to outlive the server. A non-object is E-SCHEMA, a name in use E-DUPLICATE.
: ADD-CAPABILITY ( str str -- )
   {: name:str value:str :}
   HTTP:RUNNING? if E-STATE throw then
   value SCHEMA-READER s" capability" SHAPE
   name s" tools" STR:= name s" resources" STR:= or
   name ADDED? or if E-DUPLICATE throw then
   CAPABILITY-COUNT @ {: idx:n :}
   idx 1+ CAPABILITY-NAME-RESERVE
   idx 1+ CAPABILITY-TEXT-RESERVE
   name idx CAPABILITY-NAME !
   value idx CAPABILITY-TEXT !
   idx 1+ CAPABILITY-COUNT ! ;


\ In a body before its result. True: the call's connection is taken and the
\ call kept, with its id, era and tool, until FINISH; the body returns with no
\ result, and a throw from it is answered -32603 on the connection and frees
\ the call. False, nothing kept, under ANSWER or when MAX-HELD calls are
\ held: the body gives its result as usual. Once the body has handed the held value on, it must not
\ throw: FINISH may have run by then and the row be another call's.
: HOLD ( -- held bool )
   ON-WORKER
   STAGE-CALLING STAGE? 0= if E-STATE throw then
   RECORD WORKER-REPLY-TO @ MATCH sink
      response OF false ENDOF
      vector OF true ENDOF
   ;MATCH if 0 >HELD false exit then
   KEEP-LOCK TASK:GET
   [: KEEP-CALL ;] [: KEEP-UNLOCK ;] finally {: idx:n :}
   idx 0< if 0 >HELD false exit then
   idx RECORD WORKER-HOLDING !
   TURN-HOLD MOVE-STAGE
   idx >HELD true ;


\ The held call's row, below MAX-HELD, by which a host keys rows of its own.
: HELD-SLOT ( held -- n ) HELD>N ;


\ On a request worker, not inside HANDLE or ANSWER: the quotation runs as
\ the held call's body, in its era, and gives its result once through RESULT,
\ RESULT-META, RESULT-CONTENT or RESULT-ERROR. The response HANDLE would have
\ sent goes out with HTTP:REPLY, which closes the connection; a peer that
\ left gets nothing. A quotation that gives no result is E-STATE, which, as
\ its throw, is answered -32603 as HANDLE answers it. The row is free again
\ on every way out.
: FINISH ( held [ -- ] -- )
   {: h q :}
   ON-WORKER
   h HELD>N {: idx:n :}
   KEEP-LOCK TASK:GET
   [: idx CLAIM-ROW ;] [: KEEP-UNLOCK ;] finally
   0= if E-STATE throw then
   [: [: idx q REPLY-HELD ;] WITH-RECORD ;] [: idx FREE-KEPT ;] finally ;


\ Answers one MCP request whose authentication and Origin the host has checked.
\ A malformed envelope is -32600, missing or malformed params -32602, invalid
\ JSON -32700. A body read HTTP:BODY$ does not complete leaves HANDLE as
\ E-HTTP-BODY-READ, its line at info, and HTTP answers the read's rejection.
\ Any other throw, a tool body's included, is -32603 Internal error, status
\ 500, its message the code with its declared name and text, in place of any
\ result; one while that reply is written leaves HANDLE.
\ E-STATE before SERVER-INFO!.
: HANDLE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   SERVER-NAME @ STR:LEN 0= if E-STATE throw then
   HTTP:WORKER-SLOT drop
   [: asked RECORD WORKER-FROM !
      answer RECORD WORKER-TO !
      answer HTTP:REQUEST-START-NS RECORD WORKER-START !
      construct sink response OPENED-TO
      answer RESPOND  answer DELIVER ;] WITH-RECORD ;


\ Answers one JSON-RPC message whose caller the host has authenticated and
\ which came by a transport other than HTTP, on a request worker: as HANDLE
\ answers a 2026-07-28 request, with no transport, version or header checks.
\ ANSWER empties the vector and writes the response's JSON text there, nothing for
\ a notification; a throw is answered -32603 as HANDLE answers it. Under MCP:LOG
\ the message's line names its request by the id the host gives.
\ The VISIBLE! hook is called with no HTTP request, so it judges by what the
\ host set for the message's caller: BEARER:CLAIM$ speaks only for a request
\ the worker serves. E-STATE before SERVER-INFO! and off a request worker.
: ANSWER ( str str ^VEC:vector<u8> -- ) {: msg:str id:str v:^ :}
   SERVER-NAME @ STR:LEN 0= if E-STATE throw then
   ON-WORKER
   [: TIME:MONO-NS RECORD WORKER-START !
      construct sink vector OPENED-TO
      MODERN RECORD WORKER-ERA !
      RECORD WORKER-ANSWER-W v JSON:OPEN drop
      [: msg id VEC-ANSWER ;] [: RECORD WORKER-ANSWER-W JSON:CLOSE ;] finally ;] WITH-RECORD ;


private

CAST: >CLIENT ( n -- client )
CAST: CLIENT>N ( client -- n )

\ What REPLY-MESSAGE's buffer holds.
ENUM found nothing stray response ;ENUM
ENUM reply-text
   VARIANT message FIELD text str ;VARIANT
   VARIANT absent FIELD why str ;VARIANT
;ENUM
\ A row's record, kept by the row for its next client: the cursor parses a
\ reply and the writer builds a request in request, the client's vector, NULL
\ for a free row; status is the HTTP status the last exchange ended with, and
\ stream whether its reply was an event stream, which sse decodes; region is
\ the client's memory, empty for a free row.
STRUCTURE peer DERIVE addr
   FIELD cursor JSON:cursor
   FIELD writer JSON:writer
   FIELD request ^VEC:vector<u8>
   FIELD status CURL:http-status
   FIELD stream bool
   FIELD sse SSE:state
   FIELD region SPAN:span<u8>
   FIELD found found
;STRUCTURE

ARENA PEERS peer
\ The rows' arena, null until the first GROW makes it and never released: the
\ rows live as long as the process.
TYPED-VARIABLE RECORDS ^ARENA:arena SCRATCH-ONLY

$1000 constant FIRST-CAP
0 constant URL-OFF
URL-OFF BUF:HDR-BYTES + constant REPLY-OFF
REPLY-OFF BUF:HDR-BYTES + constant LIST-OFF
LIST-OFF BUF:HDR-BYTES + constant MESSAGE-OFF
MESSAGE-OFF BUF:HDR-BYTES + constant TOKEN-OFF
TOKEN-OFF BUF:HDR-BYTES + constant REGION-BYTES

\ No task is live while this file loads, so the lock is made ready here.
TASK:FACILITY LOCK
LOCK TASK:FACILITY-INIT
SCRATCH-VARIABLE ROW-COUNT
\ The last generation drawn. A build keeps it, so a client its load opened
\ names no row of the program.
variable GENERATION
DYNAMIC-BUFFER ROW-PEER ^peer
DYNAMIC-BUFFER ROW-HANDLE option<CURL:handle>
\ A row's run state, changed only under LOCK: CLAIM makes it running and
\ REQUEST-STOP stopped, which only a reuse of the row ends.
ENUM run running stopped ;ENUM
DYNAMIC-BUFFER ROW-RUN run
DYNAMIC-BUFFER ROW-GEN n            \ an open row's generation, 0 for a free one

: ROW ( n -- ^peer ) LOCK TASK:GET ROW-PEER @ LOCK TASK:RELEASE ;
: REGION ( n -- SPAN:span<u8> ) ROW PEER-REGION @ ;
: HANDLE! ( option<CURL:handle> n -- ) LOCK TASK:GET ROW-HANDLE ! LOCK TASK:RELEASE ;

: STOPPED? ( run -- bool )
   MATCH run
      running OF false ENDOF
      stopped OF true ENDOF
   ;MATCH ;

\ Whether REQUEST-STOP has stopped the row.
: STOP@ ( n -- bool )
   LOCK TASK:GET ROW-RUN @ STOPPED? LOCK TASK:RELEASE ;

\ Throws E-TRANSFER, sending nothing, once REQUEST-STOP has stopped the row.
: REJECT-STOPPED ( n -- )
   {: idx:n :}
   LOCK TASK:GET
   idx ROW-RUN @ STOPPED? if LOCK TASK:RELEASE E-TRANSFER throw then
   LOCK TASK:RELEASE ;

\ The row's handle, left none in the same hold, so no other task can reach a
\ handle RETIRE is about to free.
: HANDLE-TAKE ( n -- option<CURL:handle> )
   {: idx:n :}
   LOCK TASK:GET
   idx ROW-HANDLE @
   OPTION:NONE idx ROW-HANDLE !
   LOCK TASK:RELEASE ;

: BUF-AT ( n n -- ^n )
   {: idx:n off:n :}
   idx REGION off BUF:HDR-BYTES SPAN:SUB SPAN:$ STR:DATA CELL-VIEW ;

: URL-BUF ( n -- ^n ) URL-OFF BUF-AT ;
: REQUEST-VEC ( n -- ^VEC:vector<u8> ) ROW PEER-REQUEST @ ;
: REPLY-BUF ( n -- ^n ) REPLY-OFF BUF-AT ;
: LIST-BUF ( n -- ^n ) LIST-OFF BUF-AT ;
: MESSAGE-BUF ( n -- ^n ) MESSAGE-OFF BUF-AT ;
: TOKEN-BUF ( n -- ^n ) TOKEN-OFF BUF-AT ;

: DECODER ( n -- SSE:decoder ) ROW PEER-SSE SSE:OPEN ;

: BUF$ ( ^n -- str ) BUF:SPAN$ BUF:BLEN>N >str ;
: BUF+ ( str ^n -- )
   {: s:str buf:^ :} s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: VEC$ ( ^VEC:vector<u8> -- str ) VEC:BYTES ;

\ The first free row, else -1; under LOCK.
: FREE-ROW ( -- n )
   ROW-COUNT @ 0 ?do
      i ROW-PEER @ PEER-REGION @ SPAN:LEN 0= if i unloop exit then
   loop -1 ;

\ A free row at the table's end; under LOCK.
: GROW ( -- )
   ROW-COUNT @ {: count:n :}
   count 1+ ROW-PEER-RESERVE
   count 1+ ROW-HANDLE-RESERVE
   count 1+ ROW-RUN-RESERVE
   count 1+ ROW-GEN-RESERVE
   RECORDS @ NULL-PTR = if ARENA:NEW RECORDS ! then
   RECORDS @ PEERS-NEW {: rec:^ :}
   NULL-PTR 0 SPAN:MAKE rec PEER-REGION !
   rec count ROW-PEER !
   0 count ROW-GEN !
   count 1+ ROW-COUNT ! ;

\ Draws the next generation into GENERATION and makes sure a row is free;
\ under LOCK.
: READY ( -- )
   GENERATION @ 1+ GENERATION !
   FREE-ROW 0< if GROW then ;

\ A client whose row now holds the region. When no row can be had, the region
\ is freed and the throw passes on.
: CLAIM ( SPAN:span<u8> -- client )
   {: region :}
   LOCK TASK:GET
   ['] READY catch {: code:n :}
   code 0<> if LOCK TASK:RELEASE region MEM:FREE-SPAN code throw then
   FREE-ROW {: idx:n :}
   GENERATION @ {: gen:n :}
   region idx ROW-PEER @ PEER-REGION !
   OPTION:NONE idx ROW-HANDLE !
   construct run running idx ROW-RUN !
   gen idx ROW-GEN !
   LOCK TASK:RELEASE
   gen >CLIENT ;

\ The row holding the generation, else -1; a free row's 0 is no generation.
\ Under LOCK.
: GEN-ROW ( n -- n )
   {: gen:n :}
   gen 1 < if -1 exit then
   ROW-COUNT @ 0 ?do
      i ROW-GEN @ gen = if i unloop exit then
   loop -1 ;

\ An open client's row, LOCK held: E-STATE, LOCK released, unless a row holds
\ the client's generation.
: HELD-ROW ( client -- n )
   CLIENT>N {: gen:n :}
   LOCK TASK:GET
   gen GEN-ROW {: idx:n :}
   idx 0< if LOCK TASK:RELEASE E-STATE throw then
   idx ;

\ An open client's row: E-STATE unless a row holds the client's generation.
: LIVE ( client -- n ) HELD-ROW LOCK TASK:RELEASE ;

: RELEASE ( n -- )
   {: idx:n :}
   idx URL-BUF BUF:DISPOSE
   idx REQUEST-VEC VEC:DELETE
   NULL-PTR idx ROW PEER-REQUEST !
   idx REPLY-BUF BUF:DISPOSE
   idx LIST-BUF BUF:DISPOSE
   idx MESSAGE-BUF BUF:DISPOSE
   idx TOKEN-BUF BUF:DISPOSE
   idx REGION {: region :}
   LOCK TASK:GET
   NULL-PTR 0 SPAN:MAKE idx ROW-PEER @ PEER-REGION !
   0 idx ROW-GEN !
   LOCK TASK:RELEASE
   region MEM:FREE-SPAN ;

\ The row's request vector, held before its room is reserved, so RELEASE
\ deletes it whatever the reserve does.
: MAKE-REQUEST ( n -- )
   {: idx:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   v idx ROW PEER-REQUEST !
   v FIRST-CAP VEC:RESERVE ;

\ Readies a claimed row's buffers and copies the URL; answers its operands.
: FILL-ROW ( n str -- n str )
   {: idx:n url:str :}
   idx URL-BUF FIRST-CAP BUF:N>BLEN BUF:INIT
   idx MAKE-REQUEST
   idx REPLY-BUF FIRST-CAP BUF:N>BLEN BUF:INIT
   idx LIST-BUF FIRST-CAP BUF:N>BLEN BUF:INIT
   idx MESSAGE-BUF FIRST-CAP BUF:N>BLEN BUF:INIT
   idx TOKEN-BUF FIRST-CAP BUF:N>BLEN BUF:INIT
   url idx URL-BUF BUF+
   idx url ;


: SCHEME-LEN ( str -- n )
   {: s:str :}
   s STR:LEN 8 < 0= if s STR:DATA 8 >str s" https://" STR:=CI if 8 exit then then
   s STR:LEN 7 < 0= if s STR:DATA 7 >str s" http://" STR:=CI if 7 exit then then
   0 ;

: AUTHORITY-BYTE? ( n -- bool )
   {: b:n :}
   b [char] / <> b [char] ? <> and b [char] # <> and ;

\ The URL's host and port, its userinfo cut; empty when an @ follows the
\ authority, where a password holding /, ? or # may have ended it early.
: HOST$ ( str -- str )
   {: s:str :}
   s SCHEME-LEN {: from:n :}
   from begin
      dup s STR:LEN < if dup s STR:DATA + c@ AUTHORITY-BYTE? else false then
   while 1+ repeat {: end:n :}
   s STR:DATA end + s STR:LEN end - >str s" @" STR:CONTAINS? if
      s STR:DATA 0 >str exit
   then
   from end from ?do s STR:DATA i + c@ [char] @ = if drop i 1+ then loop {: start:n :}
   s STR:DATA start + end start - >str ;

\ Curl's failure on the row's exchange, logged with the row's host, unless
\ REQUEST-STOP stopped the row: then the program ended it.
: CURL-FAULT ( CURL:code n -- )
   {: rc:CURL:code idx:n :}
   idx STOP@ if E-TRANSFER throw then
   idx URL-BUF BUF$ HOST$ {: host:str :}
   LOG:ERROR s" mcp" LOG:LINE  s" exchange" LOG:TEXT+
   host STR:LEN 0<> if s"  with " LOG:TEXT+  host LOG:TEXT+ then
   s"  failed: curl " LOG:TEXT+  rc CURL:CODE>N LOG:INT+
   s" : " LOG:TEXT+  rc CURL:ERROR$ LOG:TEXT+
   LOG:;LINE
   E-TRANSFER throw ;

\ The row's reply logged with what is wrong with it, then why when there is
\ a why, its status and its body.
: REPLY-LINE ( str str n -- )
   {: what:str why:str idx:n :}
   idx URL-BUF BUF$ HOST$ {: host:str :}
   idx REPLY-BUF BUF$ {: body:str :}
   LOG:ERROR s" mcp" LOG:LINE  s" reply" LOG:TEXT+
   host STR:LEN 0<> if s"  from " LOG:TEXT+  host LOG:TEXT+ then
   s"  " LOG:TEXT+  what LOG:TEXT+
   why STR:LEN 0<> if s" : " LOG:TEXT+  why LOG:TEXT+ then
   s" : status " LOG:TEXT+  idx ROW PEER-STATUS @ CURL:HTTP-STATUS>N LOG:INT+
   body STR:LEN 0<> if s"  body: " LOG:TEXT+  body LOG:TEXT+ then
   LOG:;LINE ;

: BAD-REPLY ( str n n -- )
   {: what:str idx:n code:n :}
   what s" " idx REPLY-LINE  code throw ;

: CHECK ( CURL:status n -- )
   {: idx:n :}
   MATCH CURL:status
      ok OF ENDOF
      failed OF idx CURL-FAULT ENDOF
   ;MATCH ;


\ Room in a BUF past the bytes it holds.
: ROOM ( ^n -- ^u8 n )
   {: buf:^ :}
   buf BUF$ {: held:str :}
   held STR:DATA held STR:LEN + buf BUF:CAP@ BUF:BLEN>N held STR:LEN - ;


\ Collects the end of a transfer CURL:CANCEL has stopped.
: DRAIN ( n CURL:handle -- )
   {: idx:n h:CURL:handle :}
   idx REPLY-BUF {: buf:^ :}
   begin
      h buf BUF:SPAN$ drop buf BUF:CAP@ BUF:BLEN>N >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF 2drop false ENDOF
         response OF drop true ENDOF
         failed OF drop true ENDOF
      ;MATCH
   until ;


\ Lets the row's exchange go: a transfer still in flight is cancelled and
\ drained, then its handle cleaned up, and a reader a throw left is disposed.
: RETIRE ( n -- )
   {: idx:n :}
   idx HANDLE-TAKE MATCH option
      none OF ENDOF
      some OF {: h:CURL:handle :}
         [: h CURL:CANCEL ;] catch {: code:n :}
         \ CANCEL's only E-STATE is a handle with no transfer in flight.
         code 0= if idx h DRAIN else
            code CURL:E-STATE <> if code throw then
         then
         h CURL:CLEANUP
      ENDOF
   ;MATCH
   idx ROW PEER-CURSOR JSON:READ-DISPOSE ;


: META-PARAM ( ^JSON:writer -- ^JSON:writer )
   s" _meta" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" io.modelcontextprotocol/protocolVersion" s" 2026-07-28" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" io.modelcontextprotocol/clientCapabilities" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END
   JSON:WRITE-OBJECT-END ;

\ The id of every request a client sends, as its JSON text.
: REQUEST-ID$ ( -- str ) s" 1" ;

\ A request with the request id and the method, up to the params' members.
: REQUEST-START ( ^JSON:writer str -- ^JSON:writer )
   {: m:str :}
   JSON:WRITE-OBJECT-START s" jsonrpc" s" 2.0" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" id" REQUEST-ID$ JSON:WRITE-FIELD-RAW
   JSON:WRITE-COMMA s" method" m JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" params" JSON:WRITE-KEY JSON:WRITE-OBJECT-START ;

: REQUEST-END ( ^JSON:writer -- ^JSON:writer )
   META-PARAM JSON:WRITE-OBJECT-END JSON:WRITE-OBJECT-END ;

: WRITER ( n -- ^JSON:writer )
   {: idx:n :}
   idx ROW PEER-WRITER idx REQUEST-VEC JSON:OPEN ;

\ tools/list from the cursor's JSON string, or from the start when it is empty.
: LIST-REQUEST ( n str -- )
   {: idx:n next:str :}
   idx WRITER s" tools/list" REQUEST-START
   next STR:LEN 0<> if s" cursor" next JSON:WRITE-FIELD-RAW JSON:WRITE-COMMA then
   REQUEST-END JSON:CLOSE ;

: CALL-REQUEST ( n str str -- )
   {: idx:n name:str args:str :}
   idx WRITER s" tools/call" REQUEST-START
   s" name" name JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" arguments" args JSON:WRITE-FIELD-RAW JSON:WRITE-COMMA
   REQUEST-END JSON:CLOSE ;

: READ-REQUEST ( n str -- )
   {: idx:n uri:str :}
   idx WRITER s" resources/read" REQUEST-START
   s" uri" uri JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   REQUEST-END JSON:CLOSE ;


: PLAIN-NAME? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ dup $21 < swap $7E > or if false unloop exit then
   loop true ;

\ The Mcp-Name line, built in the request vector: the name as it is when every
\ byte is visible ASCII, else =?base64?...?=.
: NAME-LINE ( n str -- str )
   {: idx:n name:str :}
   idx REQUEST-VEC {: v:^ :}
   v 0 VEC:RESIZE
   s" Mcp-Name: " v VEC:APPEND
   name PLAIN-NAME? if name v VEC:APPEND else
      s" =?base64?" v VEC:APPEND
      name v BASE64:ENCODE+
      s" ?=" v VEC:APPEND
   then
   v VEC$ ;

\ The Authorization line carrying the row's token, built in the request vector.
: BEARER-LINE ( n -- str )
   {: idx:n :}
   idx REQUEST-VEC {: v:^ :}
   v 0 VEC:RESIZE
   s" Authorization: Bearer " v VEC:APPEND
   idx TOKEN-BUF BUF$ v VEC:APPEND
   v VEC$ ;


\ A fresh handle, held by the row, posting the request vector to the URL; a
\ handle a halt left is retired first. E-TRANSFER once REQUEST-STOP stopped the row.
: PREPARE ( n str ms -- CURL:handle )
   {: idx:n line:str limit:ms :}
   idx RETIRE
   idx STOP@ if E-TRANSFER throw then
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF idx CURL-FAULT ENDOF
   ;MATCH {: h:CURL:handle :}
   h OPTION:SOME idx HANDLE!
   h idx URL-BUF BUF$ CURL:URL! idx CHECK
   h idx REQUEST-VEC VEC$ CURL:BODY! idx CHECK
   idx TOKEN-BUF BUF$ STR:LEN 0<> if h idx BEARER-LINE CURL:HEADER+ idx CHECK then
   h limit CURL:TIMEOUT! idx CHECK
   h s" Content-Type: application/json" CURL:HEADER+ idx CHECK
   h s" Accept: application/json, text/event-stream" CURL:HEADER+ idx CHECK
   h s" MCP-Protocol-Version: 2026-07-28" CURL:HEADER+ idx CHECK
   h line CURL:HEADER+ idx CHECK
   h ;


\ Whether a header line is Content-Type naming text/event-stream.
: EVENT-TYPE? ( str -- bool )
   {: s:str :}
   s 58 STR:INDEX-OF MATCH option
      none OF -1 ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: at:n :}
   at 0< if false exit then
   s STR:DATA at >str STR:TRIM s" Content-Type" STR:=CI 0= if false exit then
   s STR:DATA at + 1+ s STR:LEN at - 1- >str MEDIA-ESSENCE
   s" text/event-stream" STR:=CI ;

: EVENT-HEAD? ( str -- bool )
   {: s:str :}
   0 begin dup s STR:LEN < while
      {: at:n :}
      s STR:DATA at + s STR:LEN at - >str 10 STR:INDEX-OF MATCH option
         none OF s STR:LEN at - ENDOF
         some OF IDX>N ENDOF
      ;MATCH {: len:n :}
      s STR:DATA at + len >str EVENT-TYPE? if true exit then
      at len + 1+
   repeat drop false ;

\ Whether the finished reply is an event stream, by its header block.
: STREAM? ( CURL:handle -- bool )
   {: h:CURL:handle :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: h v CURL:HEADERS v VEC:BYTES EVENT-HEAD? ;]
   [: v VEC:DELETE ;] finally ;

\ The state is read and the transfer started in one LOCK hold: a REQUEST-STOP
\ before it is rejected here, one after it finds the transfer for CANCEL-ROW.
: QUEUE ( n CURL:handle -- CURL:status )
   {: idx:n h:CURL:handle :}
   LOCK TASK:GET
   idx ROW-RUN @ STOPPED? if LOCK TASK:RELEASE E-TRANSFER throw then
   [: h CURL:STREAM-START ;] [: LOCK TASK:RELEASE ;] finally ;


\ Starts the transfer and receives the whole reply into the reply buffer,
\ which grows with it: NEXT writes each chunk into the room past the bytes
\ received, and appending the chunk from where it lies keeps it. NEXT follows
\ STREAM-START with no PAUSE between, so NEXT reads a pending halt and gives
\ the transfer up.
: TRANSFER ( n CURL:handle -- )
   {: idx:n h:CURL:handle :}
   idx REPLY-BUF {: buf:^ :}
   buf BUF:CLEAR
   idx h QUEUE idx CHECK
   begin
      buf buf BUF:LEN@ BUF:BLEN>N 1+ BUF:N>BLEN BUF:ENSURE
      buf ROOM {: room:^ ru:n :}
      h room ru >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF nip LEN>N room swap >str buf BUF+ false ENDOF
         response OF idx ROW PEER-STATUS ! true ENDOF
         failed OF idx CURL-FAULT ENDOF
      ;MATCH
   until
   h STREAM? idx ROW PEER-STREAM ! ;

: LIST-EXCHANGE ( n ms -- n ms )
   {: idx:n limit:ms :}
   idx idx s" Mcp-Method: tools/list" limit PREPARE TRANSFER
   idx limit ;

\ The exchange of a request whose Mcp-Name names its target, a tools/call's
\ tool or a resources/read's uri, given its Mcp-Method line.
: NAMED-EXCHANGE ( n str str ms -- n str str ms )
   {: idx:n line:str name:str limit:ms :}
   idx line limit PREPARE {: h:CURL:handle :}
   h idx name NAME-LINE CURL:HEADER+ idx CHECK
   idx h TRANSFER
   idx line name limit ;

\ A guarded exchange's code: the row's exchange is let go whether or not it
\ threw, and a throw passes on, so the client serves its next call. A halt
\ passes catch by, leaving the row for CLOSE.
: SETTLE ( n n -- )
   {: idx:n code:n :}
   idx RETIRE
   code 0<> if code throw then ;


\ The id of a response, empty for any other message.
: RESPONSE-ID$ ( JSON-RPC:message -- str )
   MATCH JSON-RPC:message
      success OF drop JSON:TEXT$ ENDOF
      failure OF drop JSON:TEXT$ ENDOF
      request OF drop drop drop s" " ENDOF
      notification OF drop drop s" " ENDOF
      invalid OF 2drop 2drop s" " ENDOF
   ;MATCH ;

\ Empty data, which a server's priming event carries, is no message.
: >FOUND ( str -- found )
   {: s:str :}
   s STR:LEN 0= if construct found nothing exit then
   s JSON-RPC:>MESSAGE {: m :}
   m RESPONSE-ID$ REQUEST-ID$ STR:= if construct found response exit then
   m MATCH JSON-RPC:message
      invalid OF 2drop 2drop construct found stray ENDOF
      success OF 2drop construct found nothing ENDOF
      failure OF
         drop JSON:NULL? if construct found response else construct found nothing then
      ENDOF
      request OF drop 2drop construct found nothing ENDOF
      notification OF 2drop construct found nothing ENDOF
   ;MATCH ;

: FOUND! ( ^peer str found -- )
   {: rec:^ data:str k:found :}
   rec PEER-REGION @ SPAN:$ STR:DATA MESSAGE-OFF + CELL-VIEW {: buf:^ :}
   buf BUF:CLEAR data buf BUF+
   k rec PEER-FOUND ! ;

: WHILE-NOTHING ( ^peer str -- )
   {: rec:^ data:str :}
   data >FOUND {: k:found :}
   k MATCH found
      response OF rec data k FOUND! ENDOF
      stray OF rec data k FOUND! ENDOF
      nothing OF ENDOF
   ;MATCH ;

: WHILE-STRAY ( ^peer str -- )
   {: rec:^ data:str :}
   data >FOUND {: k:found :}
   k MATCH found
      response OF rec data k FOUND! ENDOF
      stray OF ENDOF
      nothing OF ENDOF
   ;MATCH ;

\ Keeps in the row's message buffer the first response to the request or error with
\ the null id, and until one comes, the first event that is not JSON-RPC.
: EVENT ( ^peer str str -- )
   {: rec:^ kind:str data:str :}
   rec PEER-FOUND @ MATCH found
      nothing OF rec data WHILE-NOTHING ENDOF
      stray OF rec data WHILE-STRAY ENDOF
      response OF ENDOF
   ;MATCH ;

\ Feeds the whole reply to the decoder and finishes it; answers its operands.
: DECODE ( SSE:decoder str ^peer -- SSE:decoder str ^peer )
   {: d:SSE:decoder reply:str rec:^ :}
   d reply rec [: EVENT ;] SSE:FEED
   d SSE:FINISH
   d reply rec ;

\ The reply's JSON-RPC text, its body or the event EVENT keeps, else why it has none.
: REPLY-MESSAGE ( n -- reply-text )
   {: idx:n :}
   idx REPLY-BUF BUF$ {: reply:str :}
   idx ROW PEER-STREAM @ 0= if reply construct reply-text message exit then
   idx MESSAGE-BUF {: buf:^ :}
   buf BUF:CLEAR
   idx ROW {: rec :}
   construct found nothing rec PEER-FOUND !
   idx DECODER {: d:SSE:decoder :}
   d reply rec [: DECODE ;] catch {: code:n :} drop drop drop
   \ Nothing since OPEN pauses, so a halt cannot skip this CLOSE.
   d SSE:CLOSE
   code SSE:E-UTF8 = if
      s" is an event stream that is not UTF-8" construct reply-text absent exit
   then
   code 0<> if code throw then
   rec PEER-FOUND @ MATCH found
      nothing OF s" has no event answering the request" construct reply-text absent ENDOF
      stray OF buf BUF$ construct reply-text message ENDOF
      response OF buf BUF$ construct reply-text message ENDOF
   ;MATCH ;


\ A member of a JSON object text: its text (a string with quotes), token kind
\ and whether it is there; no object is a logged E-RESPONSE.
: MEMBER ( n str str -- str n bool )
   {: idx:n data:str key:str :}
   idx ROW PEER-CURSOR data JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if
      JSON:READ-CLOSE
      s" has a result that is not a JSON object" idx E-RESPONSE BAD-REPLY
   then
   key JSON:READ-FIND-KEY 0= if
      JSON:READ-CLOSE s" " JSON:T-END false exit
   then
   JSON:READ-TOKEN {: k:n :} RAW$ {: value:str :}
   JSON:READ-CLOSE value k true ;

\ An error result's content[0].text, decoded into the row's request vector, and
\ whether its first content block has a string text.
: ERROR-TEXT ( n str -- str bool )
   {: idx:n result:str :}
   idx ROW PEER-CURSOR result JSON:READ-INIT JSON:READ-NEXT drop
   s" content" JSON:READ-FIND-KEY if JSON:READ-TOKEN JSON:T-ARR = else false then
   if JSON:READ-NEXT JSON:T-OBJ = else false then
   if s" text" JSON:READ-FIND-KEY else false then
   if JSON:READ-TOKEN JSON:T-STR = else false then
   if idx REQUEST-VEC JSON:READ-STR true else s" " false then
   {: text:str found:bool :}
   JSON:READ-CLOSE text found ;

\ The named tool's error result logged with its content[0].text, then
\ E-TOOL-ERROR stating that text, or that the result has none.
: ERROR-RESULT ( n str str -- )
   {: idx:n name:str result:str :}
   idx result ERROR-TEXT 0= if drop s" the error result has no content[0].text" then
   {: text:str :}
   LOG:ERROR s" mcp" LOG:LINE  s" tool " LOG:TEXT+  name LOG:TEXT+
   s"  answered an error result: " LOG:TEXT+  text LOG:TEXT+
   LOG:;LINE
   text E-TOOL-ERROR REASON:THROW ;


\ `JSON-RPC error <code>: <message>` of an error object, built in the row's
\ request vector.
: SERVER-TEXT ( n n JSON:value -- str )
   {: idx:n c:n e :}
   idx REQUEST-VEC {: v:^ :}
   v 0 VEC:RESIZE
   s" JSON-RPC error " v VEC:APPEND
   c FMT:INT$ v VEC:APPEND
   s" : " v VEC:APPEND
   e s" message" JSON:GET v JSON:APPEND-STRING
   v VEC$ ;

: SUCCESS-STATUS ( n -- )
   {: idx:n :}
   idx ROW PEER-STATUS @ {: status:CURL:http-status :}
   status CURL:UNAVAILABLE? if
      s" reports the server unavailable" idx E-UNAVAILABLE BAD-REPLY
   then
   status CURL:HTTP-STATUS>N {: code:n :}
   code 200 < code 299 > or if
      s" is not a success" idx E-RESPONSE BAD-REPLY
   then ;

\ Codes for a request wrong as sent, which fails the same when sent again unchanged.
: BAD-REQUEST? ( n -- bool )
   {: c:n :}
   c JSON-RPC:PARSE-ERROR =  c JSON-RPC:INVALID-REQUEST = or
   c JSON-RPC:METHOD-NOT-FOUND = or  c JSON-RPC:INVALID-PARAMS = or
   c RESOURCE-MISSING = or  c HEADER-MISMATCH = or  c UNSUPPORTED-VERSION = or ;

\ A JSON-RPC error, logged: the request's or the null id's as E-BAD-REQUEST or
\ E-SERVER-ERROR stating its code and message, another id's as E-UNAVAILABLE or E-RESPONSE.
: SERVER-ERROR ( n JSON:value JSON:value -- )
   {: idx:n id e :}
   id JSON:NULL? id JSON:TEXT$ REQUEST-ID$ STR:= or 0= if
      idx SUCCESS-STATUS  s" answers another request" idx E-RESPONSE BAD-REPLY
   then
   e s" code" JSON:GET JSON:>N {: c:n :}
   idx c e SERVER-TEXT {: text:str :}
   s" is a JSON-RPC error" text idx REPLY-LINE
   text  c BAD-REQUEST? if E-BAD-REQUEST else E-SERVER-ERROR then  REASON:THROW ;

\ The result text of a 2xx JSON-RPC success for the request; another reply is logged and
\ thrown: E-DENIED, else E-BAD-REQUEST or E-SERVER-ERROR, else E-UNAVAILABLE or E-RESPONSE.
: RESULT$ ( n -- str )
   {: idx:n :}
   idx ROW PEER-STATUS @ CURL:HTTP-STATUS>N {: code:n :}
   code 401 = code 403 = or if
      s" rejected the client" idx E-DENIED BAD-REPLY
   then
   idx REPLY-MESSAGE MATCH reply-text
      absent OF {: why:str :}
         idx SUCCESS-STATUS  why idx E-RESPONSE BAD-REPLY ENDOF
      message OF JSON-RPC:>MESSAGE MATCH JSON-RPC:message
         failure OF {: id e :} idx id e SERVER-ERROR ENDOF
         success OF {: id value :}
            idx SUCCESS-STATUS
            id JSON:TEXT$ REQUEST-ID$ STR:= 0= if
               s" answers another request" idx E-RESPONSE BAD-REPLY
            then
            value JSON:TEXT$ ENDOF
         request OF drop drop drop  idx SUCCESS-STATUS
            s" is a request, not a response" idx E-RESPONSE BAD-REPLY ENDOF
         notification OF drop drop  idx SUCCESS-STATUS
            s" is a notification, not a response" idx E-RESPONSE BAD-REPLY ENDOF
         invalid OF drop {: why:^ wu:n :} drop  idx SUCCESS-STATUS
            s" is not JSON-RPC" why wu >str idx REPLY-LINE
            E-RESPONSE throw ENDOF
      ;MATCH ENDOF
   ;MATCH ;


: GATHER ( n str -- )
   {: idx:n raw:str :}
   idx LIST-BUF {: buf:^ :}
   raw MEMBERS {: inner:str :}
   inner STR:LEN 0= if exit then
   buf BUF:LEN@ BUF:BLEN>N 1 > if 44 buf BUF:APPEND-BYTE then
   inner buf BUF+ ;

1000000 constant NS-PER-MS

\ What is left of a TOOLS limit taken at the MONO-NS reading, rounded down to
\ whole ms; E-TRANSFER when none is. No limit (0), and a negative one that
\ TIMEOUT! rejects, pass through.
: LEFT ( ms n -- ms )
   {: limit:ms start:n :}
   limit MS>N {: total:n :}
   total 0 <= if limit exit then
   TIME:MONO-NS start - NS-PER-MS 1 - + NS-PER-MS / {: spent:n :}
   total spent - dup 0 <= if E-TRANSFER throw then >MS ;

\ One page of tools/list from the cursor, its transfer within ms, the time its
\ TOOLS has left: answers the next page's cursor and true, or an empty text and
\ false after the last.
: PAGE ( n str ms -- str bool )
   {: idx:n next:str limit:ms :}
   idx next LIST-REQUEST
   idx limit [: LIST-EXCHANGE ;] catch {: code:n :} 2drop
   idx code SETTLE
   idx RESULT$ {: result:str :}
   idx result s" tools" MEMBER 0= if
      s" has no tools member" idx E-RESPONSE BAD-REPLY
   then
   JSON:T-ARR <> if
      s" has tools that are not an array" idx E-RESPONSE BAD-REPLY
   then
   {: tools:str :}
   idx result s" nextCursor" MEMBER {: more:bool :} {: k:n :}
   more if k JSON:T-STR <> if
      s" has a nextCursor that is not a string" idx E-RESPONSE BAD-REPLY
   then then
   idx tools GATHER
   more ;

\ Cancels the row's transfer in flight; under LOCK. CURL's E-STATE means no
\ transfer was in flight, not started or its end taken.
: CANCEL-ROW ( n -- )
   {: idx:n :}
   idx ROW-HANDLE @ MATCH option
      none OF ENDOF
      some OF {: h:CURL:handle :}
         [: h CURL:CANCEL ;] catch {: code:n :}
         code 0<> code CURL:E-STATE <> and if code throw then
      ENDOF
   ;MATCH ;

public

\ A client of the MCP endpoint at the URL, which is copied. Each exchange, a
\ CALL, a READ or one page of TOOLS, runs on a fresh CURL handle; connections
\ are reused through the CURL loop, which the caller has started
\ (CURL:LOOP-START) and keeps running while the client is used. Answers borrow
\ the client's buffers until its next TOOLS, CALL, CALL-STRUCTURED, READ or
\ CLOSE. A throw leaves the client ready for the next call. OPEN that throws
\ holds nothing.
: OPEN ( str -- client )
   {: url:str :}
   REGION-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: region :}
   0 region SPAN:FILL
   region CLAIM {: who:client :}
   who LIVE {: idx:n :}
   idx url [: FILL-ROW ;] catch {: code:n :} drop drop
   code 0<> if idx RELEASE code throw then
   who ;


\ Ends a client in any state a throw or a TASK:HALT left it in: a transfer
\ still in flight is cancelled and drained, then the handle, reader and buffers
\ go, the token and the request vector, which carries the Authorization line,
\ wiped first. A caller that must survive a halt keeps the client in its own
\ task storage and closes it in its own finally. E-STATE for a closed client.
: CLOSE ( client -- )
   LIVE {: idx:n :}
   idx RETIRE
   idx TOKEN-BUF BUF:WIPE
   \ RESIZE zeroes the bytes it cuts, and VEC keeps those past COUNT zero.
   idx REQUEST-VEC 0 VEC:RESIZE
   idx RELEASE ;


\ The token the client sends as `Authorization: Bearer <token>` on every
\ exchange until the next TOKEN! or CLOSE; the text is copied, the token it
\ replaces wiped, and an empty one sends none. A token holding CR or LF makes
\ each exchange throw CURL:E-OPERAND. E-STATE for a closed client. A nonempty
\ token on a client whose URL is not URI:SECURE? stores nothing: E-INSECURE,
\ or URI:ORIGIN's code for a URL it cannot read, each through REASON.
: TOKEN! ( client str -- )
   {: who:client token:str :}
   who LIVE {: idx:n :}
   token STR:LEN 0<> if
      idx URL-BUF BUF$ {: url:str :}
      url HTTP-READ {: s:n h:str p:n end:n code:n :}
      code 0<> if
         REASON:OPEN s" MCP:TOKEN!: the client's URL: " REASON:APPEND
         code ERROR:TEXT$ REASON:APPEND
         code REASON:STOP
      then
      url URI:SECURE? 0= if
         REASON:OPEN s" MCP:TOKEN!: the client's URL: " REASON:APPEND
         url URI:SECURE-REASON
         E-INSECURE REASON:STOP
      then
   then
   idx TOKEN-BUF {: buf:^ :}
   buf BUF:WIPE
   token buf BUF+ ;


\ Every tool the server lists, following nextCursor to the last page, as one JSON
\ array in order, the whole call within ms (0: no limit); E-TRANSFER past ms.
: TOOLS ( client ms -- str )
   {: who:client limit:ms :}
   TIME:MONO-NS {: start:n :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx LIST-BUF {: buf:^ :}
   buf BUF:CLEAR
   91 buf BUF:APPEND-BYTE
   s" " begin idx swap limit start LEFT PAGE while repeat drop
   93 buf BUF:APPEND-BYTE
   buf BUF$ ;


\ tools/call of the named tool with the arguments' JSON object, within ms for the
\ whole transfer (0: no limit): the result object's JSON text and its isError.
: CALL ( client str str ms -- str bool )
   {: who:client name:str args:str limit:ms :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx name args CALL-REQUEST
   idx s" Mcp-Method: tools/call" name limit [: NAMED-EXCHANGE ;] catch {: code:n :}
   drop drop drop drop
   idx code SETTLE
   idx RESULT$ {: result:str :}
   idx result s" isError" MEMBER if
      {: k:n :} drop
      k JSON:T-TRUE <> k JSON:T-FALSE <> and if
         s" has an isError that is not true or false" idx E-RESPONSE BAD-REPLY
      then
      k JSON:T-TRUE =
   else drop drop false then
   {: fault:bool :}
   result fault ;


\ CALL, answering the result's structuredContent JSON object as the server wrote
\ it, borrowed as CALL's result is. An error result is logged and is
\ E-TOOL-ERROR; a result without an object structuredContent is a logged
\ E-RESPONSE.
: CALL-STRUCTURED ( client str str ms -- str )
   {: who:client name:str args:str limit:ms :}
   who LIVE {: idx:n :}
   who name args limit CALL {: result:str fault:bool :}
   fault if idx name result ERROR-RESULT then
   idx result s" structuredContent" MEMBER 0= if
      s" has no structuredContent" idx E-RESPONSE BAD-REPLY
   then
   JSON:T-OBJ <> if
      s" has a structuredContent that is not an object" idx E-RESPONSE BAD-REPLY
   then ;


\ resources/read of the uri, within ms for the whole transfer (0: no limit): the
\ result object's JSON text, borrowed as CALL's result is.
: READ ( client str ms -- str )
   {: who:client uri:str limit:ms :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx uri READ-REQUEST
   idx s" Mcp-Method: resources/read" uri limit [: NAMED-EXCHANGE ;] catch {: code:n :}
   drop drop drop drop
   idx code SETTLE
   idx RESULT$ ;


\ From any task, stops the client until CLOSE: a TOOLS, CALL or READ whose transfer
\ has not ended throws E-TRANSFER, a later one at once, sending nothing. E-STATE once
\ closed.
: REQUEST-STOP ( client -- )
   HELD-ROW {: idx:n :}
   construct run stopped idx ROW-RUN !
   [: idx CANCEL-ROW ;] [: LOCK TASK:RELEASE ;] finally ;

;package
