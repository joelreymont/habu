\ mcp.f - an MCP server on Habu's HTTP server: the stateless, JSON-response form of
\ streamable HTTP for MCP 2026-07-28 with server/discover, and the 2025-11-25 initialize
\ flow. No session ID, no event stream. Before HTTP:START the host states its name with
\ SERVER-INFO!, any guidance for the model with INSTRUCTIONS!, each tool with ADD-TOOL or
\ ADD-TOOL-NAMED as the MCP Tool object tools/list shows, annotations and _meta included, each
\ resource, such as an app's ui:// page, with ADD-RESOURCE, each method of its own
\ with ADD-METHOD and each capability member beside tools and resources with
\ ADD-CAPABILITY. RESET forgets all of these, LOG, VISIBLE!'s and PART-SIZE!'s hooks and ORIGIN!'s
\ origins, so a host that stopped HTTP states them anew before it starts again. It authenticates each
\ request, validates its Origin (403 when one is present and not allowed) and passes it
\ to HANDLE; a route guarded by bearer tokens is ROUTES, in mcp-routes.f. HANDLE logs
\ each message it dispatches, a notification included, as one LOG:INFO line
\ `mcp: <method>`, then a tools/call's params.name or a resources/read's params.uri when it
\ is a string, written between its quotes as sent, never the arguments, without LOG;
\ with it, one account after the answer. HANDLE's account of a message that did not
\ fault is a note on its request's HTTP access line (HTTP:NOTE), `mcp <method> <target>
\ -> <outcome> <n> us`; without HTTP:LOG each account is a line of its own. A fault's
\ account, and each of ANSWER's, is a line of its own, `req <id> <method> <target>
\ -> <outcome> in <n> us`, at
\ LOG ERROR for a fault and LOG INFO otherwise. id is the HTTP:REQUEST-ID$ of HANDLE's
\ request or the id ANSWER is given; method and target are as without LOG, `-` when no
\ method was read; n is whole microseconds from the request's start or ANSWER's
\ entry. outcome is `ok`, `tool error` (a schema rejection's included), `error <code>:
\ <message>` for a JSON-RPC error (UNKNOWN-TOOL's included), `error <code>` alone for a
\ body JSON-RPC does not read as a message, `client gone` in place of any of these
\ for HANDLE's reply to a client that left before it (HTTP:CLIENT-GONE?) or stopped
\ reading a result in pieces, `notified` for a notification, `rejected <status>` for a
\ body read HTTP answers with its rejection, `unanswered` for one HTTP answers not at all,
\ or `fault <code> <name>: <text>` for a throw answered -32603: text is the reason
\ the throw stated, else the code's declared text; `<code>: <text>` with no declared
\ name, the code alone with no text either. The -32603 reply's message has the same
\ form with the declared text alone, never the stated reason, which may hold a path or
\ other internals no caller is shown. A tools/call with
\ params.arguments then writes `req <id> arguments <arguments>` at debug, as sent, and a
\ tool error and an unread body write `req <id> tool error: <text>` and
\ `req <id> error <code>: <text>` there: all may hold what an info line must not. A
\ -32020 reply writes, before its line, `req <id> header mismatch: <header> <sent> vs
\ <member> <text>` at warn: sent is the header's value between quotes, `absent` or
\ `given <n> times`; member is the body member the header must match, or method for
\ an MCP-Protocol-Version repeated, or absent on a method other than initialize; text
\ is that member's JSON text. A text past 4096 bytes is cut at a character boundary
\ and followed by ` [<n> B]`, n its length.
\ ANSWER answers one JSON-RPC message that came by another transport into a vector, as
\ HANDLE answers a 2026-07-28 request with no transport headers, its account a line of
\ its own.
\ PART-SIZE!'s hook says how many bytes of a result its caller reads: a longer one is
\ given in parts, whatever the tool. A part is an object that holds, in order, what the
\ result holds from a place on, whole values for as far as they have room, with the
\ scalars before that place of each object it stands in, while they leave half of those
\ bytes; its last member `more` is the RFC 6901 pointer the next part starts from, absent
\ from the last part. A tool whose annotations say readOnlyHint takes that pointer as its
\ argument `from`, which its body does not see; a call of any other tool with `from` is a
\ tool error, so reading on repeats no work. tools/list shows `from` and `more`, and an
\ outputSchema without its required lists, as a part may lack any member, and its oneOf,
\ whose branches those may tell apart. Content blocks and _meta are never divided.
\ VISIBLE! hides a tool from a caller its hook rejects; it does not apply to resources,
\ which every caller may list and read. A tools/call of a tool the caller cannot call,
\ unknown or hidden, is -32602, as UNKNOWN-TOOL states.
\ DISPATCH answers a request of a method ADD-METHOD registered, after Habu's own
\ methods, by its body: the body reads the request's params with METHOD-PARAMS and
\ the caller's claims with BEARER:CLAIM$, and answers once, with RESULT, with WRITE's
\ pieces or with METHOD-ERROR's JSON-RPC error; its throw is answered -32603 as a tool body's is,
\ its message the code with its declared name and text,
\ and a notification of one gets no reply.
\ A tool body gets the arguments' object, borrowed for the call, as sent but each number
\ its inputSchema types integer and not number written as its digits, and gives its
\ result once through RESULT, RESULT-META to give the result a _meta object, RESULT-CONTENT
\ to give the result's content blocks, or RESULT-ERROR for a tool error, rejected arguments
\ included; or in pieces, by WRITE and after it WRITE-CONTENT for its content blocks, which
\ HTTP sends as they come, so a long result is never held whole, unless PART-SIZE! divides
\ it. Until HTTP has sent the first of them a tool error or a throw takes their place; from
\ then on it cuts the answer, which ends inside its JSON as its connection closes, and its
\ account gives that outcome.
\ Bodies may run at once on several connection tasks. ADD-TOOL-NAMED registers
\ a tool as ADD-TOOL does, its body given after the arguments the tool's name as
\ registered, decoded and borrowed for the call, so one body can serve several tools.
\ ADD-TOOL compiles the inputSchema with JSON-SCHEMA:COMPILE-ASSERTING, its
\ root typed "object", and a tools/call whose arguments break it is a tool
\ error before the body runs, its text `arguments` and the violation. A tool
\ result's JSON goes only in structuredContent, as itself when its output
\ schema's "type" is "object"; any other schema describes that JSON as
\ structuredContent's "data", and tools/list shows that wrapper in the
\ schema's place. The client side, OPEN, TOOLS, CALL, CALL-STRUCTURED, READ,
\ REQUEST and CLOSE, speaks the 2026-07-28 era to one server over CURL and takes a
\ JSON or an event-stream reply. TOKEN! sets the bearer token a client sends,
\ and REQUEST-STOP stops the client from another task.
\ Cancellation. Under 2026-07-28 a client's disconnect is its request's cancellation
\ ("The server MUST treat a client disconnect as cancellation of that request"), so a
\ tool body that would stop asks HTTP:CLIENT-GONE? of the request its host's route was
\ given. Under 2025-11-25 a notifications/cancelled is accepted (202) and stops nothing:
\ it names only a request id, which collides across clients, and this server keeps no
\ sessions to tell them apart.
\ STORAGE CLASS. PROCESS-WIDE: the server info and instructions, tool, resource,
\ method and capability registries, the input schemas each compiled into an arena of
\ its own kept until RESET, the visibility and part-size hooks and ORIGIN!'s origins, written
\ before HTTP serves;
\ and the client table, an entry per open client, read and written under its own lock.
\ TASK-LOCAL: the record of the message a task answers, made for the
\ message and given back when it ends.
\ https://modelcontextprotocol.io/specification/2026-07-28/basic/transports/streamable-http
\
\ The client. A client is an entry of a process-wide table that grows with the
\ clients open; a free entry's record holds an empty region and is reused. The
\ table is read and written only under LOCK, since growth moves it; an entry's
\ record, taken from an arena when the entry is made, and its region never move.
\ A client's value is the generation OPEN gave its entry from a process-wide
\ count, and CLOSE clears the entry's generation, so a closed client's value
\ names no entry even after another OPEN reuses it. The region holds five BUFs:
\ the URL; the reply; the tool list TOOLS assembles; the response an
\ event-stream reply carried; and the token TOKEN! set, empty for none. The
\ record's request vector holds the request, then, once BODY! has copied it, a
\ header line, then a JSON-RPC error's text SERVER-TEXT built or an error
\ result's content[0].text CALL-STRUCTURED decoded, and is made and deleted
\ with the region's BUFs. The room a large exchange took is given back: the
\ request's in SETTLE; the reply's and its event's, which an answer borrows, in
\ the next exchange's TRANSFER; the list's in the next TOOLS or SETTLED-RESULT$;
\ and all three in SETTLE when the exchange threw. The handle of the exchange in
\ flight, none between exchanges, and the entry's run
\ state, which REQUEST-STOP sets from another task (ENTRY-RUN), are read and written
\ under LOCK. So is a record's region, except that its own client reads it
\ without LOCK: OPEN sets it only on a free entry, and only that client's CLOSE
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
require src/lib/json/pointer.f
require src/lib/json/value.f
require src/lib/fsm.f
require src/lib/net/mcp/excerpt.f

package MCP
public
-9420 constant E-FIRST
-9439 constant E-LAST
-9421 s" an MCP word ran out of turn: SERVER-INFO!, INSTRUCTIONS!, LOG, ADD-TOOL, ADD-TOOL-NAMED, ADD-RESOURCE, VISIBLE!, PART-SIZE!, ADD-METHOD, ADD-CAPABILITY, RESET, ORIGIN! or ROUTES while HTTP serves, PART-SIZE! after a tool, HANDLE or ANSWER before SERVER-INFO!, a body that does not give its result exactly once, WRITE after a result or after WRITE-CONTENT, WRITE-CONTENT before WRITE or in a method's body, METHOD-PARAMS or METHOD-ERROR outside a method's body before its result, RESULT-META, RESULT-CONTENT or RESULT-ERROR in one, or a client word given a closed client"
   ERROR:FAULT E-STATE
-9422 s" ADD-TOOL or ADD-TOOL-NAMED was given a registered name or ADD-RESOURCE a registered uri, compared decoded, ADD-METHOD a method Habu answers or one registered, or ADD-CAPABILITY a member Habu writes or one added"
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

private
EXPORT URI:HTTP-READ
EXPORT HTTP:CONN-OF-RESPONSE
EXPORT HTTP:BEGUN?
EXPORT HTTP:BROKEN?
EXPORT HTTP:CUT
EXPORT HTTP:DROP-BODY
EXPORT HTTP:JSON-TYPED
EXPORT HTTP:SEND-FAILED?

\ Thrown only through REASON, its text the why FAULTED answers.
-9420 s" input a client sent that MCP's params rules reject (JSON-RPC -32602 with its reason)" ERROR:CODE E-INPUT

0 constant MODERN            \ 2026-07-28
1 constant LEGACY            \ 2025-11-25

\ A message's stage: calling while a tool's body runs, method while a registered
\ method's does; writing once either gave a WRITE, writing-content once a tool's gave
\ a WRITE-CONTENT; sent once the reply is whole or cut; a throw replaces one HTTP has
\ not begun to send.
ENUM stage DERIVE eq idle calling method writing writing-content sent ;ENUM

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

\ A tool's body: ADD-TOOL's is plain, ADD-TOOL-NAMED's named.
ENUM tool-body
   VARIANT plain FIELD run [ &str -- ] ;VARIANT
   VARIANT named FIELD run-named [ &str &str -- ] ;VARIANT
;ENUM

\ The registry: an entry to each tool, in ADD-TOOL and ADD-TOOL-NAMED order.
SCRATCH-VARIABLE TOOL-COUNT
DYNAMIC-BUFFER TOOL-NAME str                \ decoded
DYNAMIC-BUFFER TOOL-TEXT str                \ the descriptor
DYNAMIC-BUFFER TOOL-OUTPUT str              \ the descriptor's outputSchema
DYNAMIC-BUFFER TOOL-WHOLE bool              \ TOOL-OUTPUT's "type" is "object"
DYNAMIC-BUFFER TOOL-INPUT JSON-SCHEMA:schema \ the descriptor's inputSchema
DYNAMIC-BUFFER TOOL-ARENA ^ARENA:arena      \ TOOL-INPUT's and, IN-PARTS?, TOOL-TEXT's
DYNAMIC-BUFFER TOOL-BODY tool-body

\ An entry to each resource, in ADD-RESOURCE order.
SCRATCH-VARIABLE RESOURCE-COUNT
DYNAMIC-BUFFER RESOURCE-URI str             \ decoded
DYNAMIC-BUFFER RESOURCE-TEXT str            \ the descriptor
DYNAMIC-BUFFER RESOURCE-PAGE str

\ An entry to each method, in ADD-METHOD order.
SCRATCH-VARIABLE METHOD-COUNT
DYNAMIC-BUFFER METHOD-NAME str              \ borrowed
DYNAMIC-BUFFER METHOD-BODY [ -- ]

\ An entry to each capability member, in ADD-CAPABILITY order; both texts borrowed.
SCRATCH-VARIABLE CAPABILITY-COUNT
DYNAMIC-BUFFER CAPABILITY-NAME str
DYNAMIC-BUFFER CAPABILITY-TEXT str          \ a JSON object

: EVERY ( str -- bool ) drop true ;
TYPED-VARIABLE VISIBILITY [ str -- bool ]   \ VISIBLE!'s hook
' EVERY VISIBILITY !

variable LOGGING                              \ LOG's: nonzero once it ran

: NO-LIMIT ( -- n ) 0 ;
TYPED-VARIABLE PART-SIZE [ -- n ]           \ PART-SIZE!'s hook
' NO-LIMIT PART-SIZE !
variable PARTING                            \ nonzero once PART-SIZE! ran

\ Whether results come in parts.
: IN-PARTS? ( -- bool ) PARTING @ 0<> ;

\ The origins ORIGIN! (mcp-routes.f) lists, one space apart; made at the first
\ ORIGIN!, so a built program keeps none.
TYPED-VARIABLE ORIGINS nullable<VEC:vector<u8>> SCRATCH-ONLY

\ REGISTER's and ADD-RESOURCE's: both run before HTTP serves.
TYPED-VARIABLE SCHEMA-READER JSON:cursor SCRATCH-ONLY
TYPED-VARIABLE DESCRIPTOR-W JSON:writer SCRATCH-ONLY   \ REGISTER's

\ The message's carrier: response under HANDLE, whose 2025-11-25 notification is
\ answered 202; vector under ANSWER.
ENUM sink response vector ;ENUM

\ One message's state, the record RECORD answers. Its strs borrow the
\ request's body and headers.
STRUCTURE exchange DERIVE addr
   FIELD reader JSON:cursor
   FIELD from HTTP:request
   FIELD to HTTP:response
   FIELD reply-to sink
   \ The writer a reply goes through when the sink is a vector: open on the
   \ caller's vector under ANSWER.
   FIELD answer-w JSON:writer
   FIELD id str           \ empty when the id is not known
   FIELD method str       \ JSON text, quotes kept
   FIELD params str       \ an object's JSON text, or empty
   \ A tools/call's params.arguments as sent, kept by ARGUMENTS for LOG's
   \ debug line; empty when it found none.
   FIELD arguments str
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
   \ The TIME:MONO-NS reading the message's microseconds count from.
   FIELD start n
   \ Where a fault's message, a -32603 reply's or a fault line's, is written.
   FIELD fault-texts nullable<VEC:vector<u8>>
   \ Where a method error's message is copied for the message's account, written
   \ after the body returns.
   FIELD error-texts nullable<VEC:vector<u8>>
   \ Where a tools/call's arguments are checked: `arguments`, then their
   \ violation, or the text ADMIT gives them when it rewrites a number.
   FIELD checked nullable<VEC:vector<u8>>
   \ Where a tool error's text is copied for LOG's debug line.
   FIELD tool-errors nullable<VEC:vector<u8>>
   \ A decoded Mcp-Name.
   FIELD names nullable<VEC:vector<u8>>
   \ Where HANDLE's note for its request's access line is written.
   FIELD note nullable<VEC:vector<u8>>
   \ IN-PARTS?, a tools/call's `from`, decoded, and its other arguments; the
   \ result as structuredContent has it, and the part of it given; and the
   \ writer of each in turn.
   FIELD place nullable<VEC:vector<u8>>
   FIELD others nullable<VEC:vector<u8>>
   FIELD wrapped nullable<VEC:vector<u8>>
   FIELD part nullable<VEC:vector<u8>>
   FIELD part-w JSON:writer
   \ The bytes PART-SIZE!'s hook said the caller reads, 0 for all.
   FIELD limit n
   \ KEEPING?, WRITE's pieces and, after a `[`, WRITE-CONTENT's; else written
   \ holds the reply's own text around them, which part-w writes.
   FIELD written nullable<VEC:vector<u8>>
   FIELD written-content nullable<VEC:vector<u8>>
;STRUCTURE

HEAP EXCHANGES exchange
\ The calling task's record, set by WITH-RECORD for its message; none
\ outside one.
TASK:+USER OWN nullable<exchange>

\ The calling message's record; E-STATE outside HANDLE or ANSWER.
: RECORD ( -- ^exchange )
   OWN @ MATCH nullable
      none OF E-STATE throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ The vector in a cell, made when the cell holds none.
: MADE-VEC ( ^nullable<VEC:vector<u8>> -- ^VEC:vector<u8> )
   {: c:^ :}
   c @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME c !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ The vector in a cell deleted, the cell none again.
: DROP-VEC ( ^nullable<VEC:vector<u8>> -- )
   {: c:^ :}
   c @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE c ! ;

\ The record's vectors given back, each one made or none.
: DROP-TEXTS ( ^exchange -- )
   {: w:^ :}
   w EXCHANGE-FAULT-TEXTS DROP-VEC
   w EXCHANGE-ERROR-TEXTS DROP-VEC
   w EXCHANGE-CHECKED DROP-VEC
   w EXCHANGE-TOOL-ERRORS DROP-VEC
   w EXCHANGE-NAMES DROP-VEC
   w EXCHANGE-NOTE DROP-VEC
   w EXCHANGE-PLACE DROP-VEC
   w EXCHANGE-OTHERS DROP-VEC
   w EXCHANGE-WRAPPED DROP-VEC
   w EXCHANGE-PART DROP-VEC
   w EXCHANGE-WRITTEN DROP-VEC
   w EXCHANGE-WRITTEN-CONTENT DROP-VEC ;

\ The message's record, made for it and given back with all it holds however it ends.
: WITH-RECORD ( [ -- ] -- )
   {: q :}
   OWN @ {: outer :}
   EXCHANGES-NEW {: w:^ :}
   w NULLABLE:SOME OWN !
   q [: w DROP-TEXTS  w EXCHANGE-READER JSON:READ-DISPOSE
        w EXCHANGES-RELEASE  outer OWN ! ;] finally ;

: CURSOR ( -- ^JSON:cursor ) RECORD EXCHANGE-READER ;
: ID$ ( -- str ) RECORD EXCHANGE-ID @ ;
: METHOD$ ( -- str ) RECORD EXCHANGE-METHOD @ ;
: PARAMS$ ( -- str ) RECORD EXCHANGE-PARAMS @ ;
: TEXT$ ( -- str ) RECORD EXCHANGE-TEXT @ ;
: LEGACY? ( -- bool ) RECORD EXCHANGE-ERA @ LEGACY = ;
\ Whether the record's stage is the one given.
: STAGE? ( stage -- bool ) RECORD EXCHANGE-STAGE @ STAGE-EQ ;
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
   status RECORD EXCHANGE-STATUS !
   code RECORD EXCHANGE-CODE !
   why RECORD EXCHANGE-TEXT !
   ERROR-REPLY RECORD EXCHANGE-REPLY ! ;

: GOOD ( n -- ) RECORD EXCHANGE-REPLY !  200 RECORD EXCHANGE-STATUS ! ;

\ Whether the record's reply is a JSON-RPC error.
: ERROR? ( -- bool )
   RECORD EXCHANGE-REPLY @ {: kind:n :}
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
   idx TOOL-WHOLE @ IN-PARTS? or if w text JSON:WRITE-RAW exit then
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
   RECORD EXCHANGE-OPENED @ {: idx:n :}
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
   RECORD EXCHANGE-CONTENT-TEXT @ {: blocks:str :}
   blocks STR:LEN 0<> if blocks JSON:WRITE-RAW then ;


\ isError and _meta, a tools/call result's last members, and its end.
: CALL-END ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-COMMA s" isError" RECORD EXCHANGE-FAULT @ JSON:WRITE-FIELD-BOOL
   RECORD EXCHANGE-META-TEXT @ {: meta:str :}
   LEGACY? if
      meta STR:LEN 0<> if JSON:WRITE-COMMA s" _meta" meta JSON:WRITE-FIELD-RAW then
   else meta MODERN-META then
   JSON:WRITE-OBJECT-END ;


: CALL-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   LEGACY? 0= if
      s" resultType" s" complete" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   then
   s" content" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   RECORD EXCHANGE-FAULT @ if TEXT-BLOCK else RESULT-BLOCKS then
   JSON:WRITE-ARRAY-END
   RECORD EXCHANGE-FAULT @ 0= if
      JSON:WRITE-COMMA
      RECORD EXCHANGE-CALLED @ TOOL-WHOLE @ IN-PARTS? or if
         s" structuredContent" TEXT$ JSON:WRITE-FIELD-RAW
      else
         s" structuredContent" JSON:WRITE-KEY
         JSON:WRITE-OBJECT-START s" data" TEXT$ JSON:WRITE-FIELD-RAW JSON:WRITE-OBJECT-END
      then
   then
   CALL-END ;


: PING-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START JSON:WRITE-OBJECT-END ;


: RESULT-HEAD ( ^JSON:writer -- ^JSON:writer ) ID$ JSON:PARSE JSON-RPC:RESULT ;

: RESULT-BODY ( ^JSON:writer -- ^JSON:writer )
   RESULT-HEAD
   RECORD EXCHANGE-REPLY @ {: kind:n :}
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
   JSON:WRITE-COMMA s" requested" RECORD EXCHANGE-ASKED @ JSON:WRITE-FIELD-S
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
   RECORD EXCHANGE-REPLY @ STALE-REPLY <> if TEXT$ JSON:WRITE-STRING exit then
   JSON:WRITE-STRING-START
   [: JSON:WRITE-STRING-PART ;] STALE-PARTS
   JSON:WRITE-STRING-END ;


\ An error reply. Both eras' schemas make its id optional and never null, so
\ an unknown id is left out; JSON-RPC:ERROR's null id is JSON-RPC's own rule.
: ERROR-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START s" jsonrpc" s" 2.0" JSON:WRITE-FIELD-S ID-FIELD
   JSON:WRITE-COMMA s" error" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" code" RECORD EXCHANGE-CODE @ JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA MESSAGE
   RECORD EXCHANGE-REPLY @ FAILED-REPLY = if
      JSON:WRITE-COMMA s" data" RECORD EXCHANGE-DATA-TEXT @ JSON:WRITE-FIELD-RAW
   else
      RECORD EXCHANGE-CODE @ UNSUPPORTED-VERSION = if
         JSON:WRITE-COMMA s" data" JSON:WRITE-KEY VERSION-DATA
      then
      RECORD EXCHANGE-CODE @ RESOURCE-MISSING = if
         JSON:WRITE-COMMA s" data" JSON:WRITE-KEY URI-DATA
      then
   then
   JSON:WRITE-OBJECT-END JSON:WRITE-OBJECT-END ;


: RESPONSE-BODY ( ^JSON:writer -- ^JSON:writer )
   ERROR? if ERROR-BODY else RESULT-BODY then ;


\ The bytes of `from`, empty for none.
: PLACE$ ( -- str )
   RECORD EXCHANGE-PLACE @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH ;

\ PART-SIZE!'s hook asked, once a call.
: ASK-LIMIT ( -- ) PART-SIZE @ execute RECORD EXCHANGE-LIMIT ! ;

\ Whether the pieces of a result are kept, to be divided into parts.
: KEEPING? ( -- bool )
   RECORD EXCHANGE-LIMIT @ 0<> PLACE$ STR:LEN 0<> or ;

\ Whether the reply is a tools/call's result, not a registered method's.
: TOOL? ( -- bool ) RECORD EXCHANGE-REPLY @ CALL-REPLY = ;

\ Writes the reply's own text, before, between and after the body's pieces.
: AROUND ( [ ^JSON:writer -- ^JSON:writer ] -- )
   {: text :}
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF
         RECORD EXCHANGE-TO @
         RECORD EXCHANGE-PART-W text execute JSON:WRITTEN$ HTTP:WRITE
         RECORD EXCHANGE-WRITTEN MADE-VEC 0 VEC:RESIZE
      ENDOF
      vector OF RECORD EXCHANGE-ANSWER-W text execute drop ENDOF
   ;MATCH ;

\ The status and the Content-Type an answer in pieces goes under, which an
\ error that takes their place keeps, in place of a body the route gave.
: OPEN-PIECES ( -- )
   RECORD EXCHANGE-TO @ {: answer:HTTP:response :}
   answer RECORD EXCHANGE-STATUS @ HTTP:STATUS!
   answer JSON-TYPED
   answer CONN-OF-RESPONSE DROP-BODY
   RECORD EXCHANGE-PART-W RECORD EXCHANGE-WRITTEN MADE-VEC JSON:OPEN drop ;

\ The reply begun with its text before the first piece.
: BEGIN-PIECES ( [ ^JSON:writer -- ^JSON:writer ] -- )
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF OPEN-PIECES ENDOF
      vector OF ENDOF
   ;MATCH AROUND ;

: BEGIN-KEPT ( -- ) s" [" RECORD EXCHANGE-WRITTEN-CONTENT MADE-VEC VEC:APPEND ;

\ Whether the tool's result goes under structuredContent's `data`.
: UNDER-DATA? ( -- bool ) RECORD EXCHANGE-CALLED @ TOOL-WHOLE @ 0= ;

: STRUCTURED-HEAD ( ^JSON:writer -- ^JSON:writer )
   RESULT-HEAD RESULT-START s" structuredContent" JSON:WRITE-KEY
   UNDER-DATA? if JSON:WRITE-OBJECT-START s" data" JSON:WRITE-KEY then ;

: CONTENT-HEAD ( ^JSON:writer -- ^JSON:writer )
   UNDER-DATA? if JSON:WRITE-OBJECT-END then
   JSON:WRITE-COMMA s" content" JSON:WRITE-KEY JSON:WRITE-ARRAY-START ;

: CONTENT-END ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-ARRAY-END CALL-END JSON-RPC:END ;


\ STAGES's events: a tool's body called, a method's invoked; a piece given by
\ WRITE or WRITE-CONTENT; the body's return; a whole reply sent, a result, an
\ error or a throw's.
ENUM turn call invoke write write-content return send ;ENUM

\ STAGES's SENSE: the step's input is the event it is given.
: TURN ( turn -- turn ) ;
: OUT-OF-TURN ( turn -- ) drop E-STATE throw ;

: BEGIN-TOOL ( turn -- )
   drop CALL-REPLY GOOD
   IN-PARTS? if ASK-LIMIT then
   KEEPING? if BEGIN-KEPT else [: STRUCTURED-HEAD ;] BEGIN-PIECES then ;

: BEGIN-METHOD ( turn -- )
   drop METHOD-REPLY GOOD [: RESULT-HEAD ;] BEGIN-PIECES ;

: BEGIN-CONTENT ( turn -- )
   drop TOOL? 0= if E-STATE throw then
   KEEPING? if exit then
   [: CONTENT-HEAD ;] AROUND ;

: END-RESULT ( turn -- )
   drop KEEPING? if exit then
   TOOL? if [: CONTENT-HEAD CONTENT-END ;] else [: JSON-RPC:END ;] then AROUND ;

: END-CONTENT ( turn -- )
   drop KEEPING? if exit then
   [: CONTENT-END ;] AROUND ;

\ Kept pieces are a result the body has yet to give, which GIVE-KEPT does.
: AFTER-PIECES ( turn -- stage )
   drop KEEPING? if STAGE-CALLING else STAGE-SENT then ;

\ The pieces make way for another reply: dropped while HTTP holds them all, else
\ the answer is cut, and WRITE-REPLY writes none.
: GIVE-UP ( turn -- )
   drop RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF
         RECORD EXCHANGE-TO @ CONN-OF-RESPONSE
         dup CUT if drop else DROP-BODY then
      ENDOF
      vector OF ENDOF
   ;MATCH ;

\ A throw is a send from whatever stage it left, as a tool error is from a tool's.
\ A body's whole result and METHOD-ERROR are one only from calling and method,
\ which their words test. A turn that throws leaves the stage.
\ No call or invoke comes but in idle, and no return there.
FSM:DEFINE STAGES ( turn ) stage turn
   IN idle  TURN
      call           -              >calling
      invoke         -              >method
      write          OUT-OF-TURN    >idle
      write-content  OUT-OF-TURN    >idle
      return         OUT-OF-TURN    >idle
      send           -              >sent
   IN calling  TURN
      call           OUT-OF-TURN    >calling
      invoke         OUT-OF-TURN    >calling
      write          BEGIN-TOOL     >writing
      write-content  OUT-OF-TURN    >calling
      return         OUT-OF-TURN    >calling
      send           -              >sent
   IN method  TURN
      call           OUT-OF-TURN    >method
      invoke         OUT-OF-TURN    >method
      write          BEGIN-METHOD   >writing
      write-content  OUT-OF-TURN    >method
      return         OUT-OF-TURN    >method
      send           -              >sent
   IN writing  TURN
      call           OUT-OF-TURN    >writing
      invoke         OUT-OF-TURN    >writing
      write          -              >writing
      write-content  BEGIN-CONTENT  >writing-content
      return         END-RESULT     AFTER-PIECES
      send           GIVE-UP        >sent
   IN writing-content  TURN
      call           OUT-OF-TURN    >writing-content
      invoke         OUT-OF-TURN    >writing-content
      write          OUT-OF-TURN    >writing-content
      write-content  -              >writing-content
      return         END-CONTENT    AFTER-PIECES
      send           GIVE-UP        >sent
   IN sent  TURN
      call           OUT-OF-TURN    >sent
      invoke         OUT-OF-TURN    >sent
      write          OUT-OF-TURN    >sent
      write-content  OUT-OF-TURN    >sent
      return         -              >sent
      send           -              >sent
;DEFINE

\ The record's stage moved by the event.
: MOVE-STAGE ( turn -- ) RECORD EXCHANGE-STAGE @ STAGES-STEP drop RECORD EXCHANGE-STAGE ! ;

\ A piece of the JSON text a body writes, to its vector when KEEPING?.
: PIECE ( str ^nullable<VEC:vector<u8>> -- )
   {: text:str kept:^ :}
   KEEPING? if text kept MADE-VEC VEC:APPEND exit then
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF RECORD EXCHANGE-TO @ text HTTP:WRITE ENDOF
      vector OF RECORD EXCHANGE-ANSWER-W text JSON:WRITE-RAW drop ENDOF
   ;MATCH ;


\ The reply written where the message's sink takes it, in place of any reply
\ written before: a response's through HTTP:JSON!, unless a cut answer's head has gone;
\ a vector's through ANSWER-W.
: WRITE-REPLY ( -- )
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF
         RECORD EXCHANGE-TO @ {: answer:HTTP:response :}
         answer CONN-OF-RESPONSE BROKEN? if exit then
         answer [: RESPONSE-BODY ;] HTTP:JSON!
      ENDOF
      vector OF RECORD EXCHANGE-ANSWER-W JSON:RESET RESPONSE-BODY drop ENDOF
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
   id RECORD EXCHANGE-ID !
   m RECORD EXCHANGE-METHOD !
   p RECORD EXCHANGE-PARAMS !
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
   id MCP-ID? if id RECORD EXCHANGE-ID ! then
   400 code why BAD  UNREAD-REPLY RECORD EXCHANGE-REPLY !  false ;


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


4096 constant TEXT-MAX    \ the most bytes of one text on a LOG line

\ The text through the sink, or its first bytes up to TEXT-MAX cut at a
\ character's start and then ` [<n> B]`, n its length.
: CUT-TO ( str [ str -- ] -- )
   {: s:str out :}
   s STR:LEN TEXT-MAX <= if s out execute exit then
   s TEXT-MAX UTF8:FIT {: cut:n :}
   s STR:DATA cut >str out execute
   s"  [" out execute  s STR:LEN FMT:INT$ out execute
   s"  B]" out execute ;

\ CUT-TO onto the open LOG line.
: TEXT-CUT+ ( str -- )  [: LOG:TEXT+ ;] CUT-TO ;


\ `req <id> `, which opens each line under LOG.
: REQ+ ( str -- )
   {: id:str :}
   s" req " LOG:TEXT+  id LOG:TEXT+  s"  " LOG:TEXT+ ;


\ The header's value between quotes when the request carries it once, else
\ `absent` or `given <n> times`.
: SENT+ ( str -- )
   {: name:str :}
   RECORD EXCHANGE-FROM @ {: asked:HTTP:request :}
   asked name HTTP:HEADER-COUNT-OF {: n:n :}
   n 0= if s" absent" LOG:TEXT+ exit then
   n 1 > if
      s" given " LOG:TEXT+  n LOG:INT+  s"  times" LOG:TEXT+ exit
   then
   asked name HTTP:HEADER-OF$ drop
   S\" \"" LOG:TEXT+  TEXT-CUT+  S\" \"" LOG:TEXT+ ;

\ MISMATCH of the header and the body member's JSON text, and its warn line.
: MISMATCHED ( str str str -- )
   {: header:str member:str text:str :}
   MISMATCH
   LOGGING @ 0= if exit then
   LOG:WARN s" mcp" LOG:LINE
   RECORD EXCHANGE-TO @ HTTP:REQUEST-ID$ REQ+
   s" header mismatch: " LOG:TEXT+  header LOG:TEXT+
   s"  " LOG:TEXT+  header SENT+
   s"  vs " LOG:TEXT+  member LOG:TEXT+
   s"  " LOG:TEXT+  text TEXT-CUT+
   LOG:;LINE ;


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
   {: given:str :}
   given version STRING= 0= if
      s" MCP-Protocol-Version" s" io.modelcontextprotocol/protocolVersion"
      given MISMATCHED false exit
   then
   s" io.modelcontextprotocol/clientCapabilities" META
   if OBJECT? else drop false then
   0= if 400 -32602 s" Client capabilities required" BAD false exit then
   true ;


: ERA? ( str -- bool )
   {: value:str :}
   value s" 2026-07-28" STR:= if
      MODERN RECORD EXCHANGE-ERA ! value MODERN? exit
   then
   value s" 2025-11-25" STR:= if LEGACY RECORD EXCHANGE-ERA ! true exit then
   value RECORD EXCHANGE-ASKED !
   400 UNSUPPORTED-VERSION s" Unsupported protocol version" BAD false ;


\ MISMATCH of an MCP-Protocol-Version repeated, or absent on a method other
\ than initialize.
: VERSION-MISMATCH ( -- )
   s" MCP-Protocol-Version" s" method" METHOD$ MISMATCHED ;


\ The era from one MCP-Protocol-Version: 2026-07-28 also requires MODERN?;
\ 2025-11-25, or no header on initialize, is the legacy lifecycle
\ (https://modelcontextprotocol.io/specification/2025-11-25/basic/lifecycle).
: VERSION? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   asked s" MCP-Protocol-Version" HTTP:HEADER-COUNT-OF 1 > if
      VERSION-MISMATCH false exit
   then
   asked s" MCP-Protocol-Version" HEADER$ if ERA? exit then
   drop
   s" initialize" METHOD= if LEGACY RECORD EXCHANGE-ERA ! true exit then
   VERSION-MISMATCH false ;


\ An Mcp-Name value, decoded into the message's record when it is =?base64?...?=.
: DECODED-NAME$ ( str -- str )
   {: header:str :}
   header s" =?base64?" STR:STARTS-WITH? 0= if header exit then
   header STR:LEN 11 <
   header STR:DATA header STR:LEN 2 - + 2 >str s" ?=" STR:= 0=  or if
      s" Mcp-Name" s" an encoded name ending in `?=`"
      s" end the `=?base64?` name with `?=`" INPUT-ERROR
   then
   RECORD EXCHANGE-NAMES MADE-VEC {: v:^ :}
   v 0 VEC:RESIZE
   header STR:DATA 9 + header STR:LEN 11 - >str v BASE64:DECODE+
   v VEC:BYTES ;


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
   asked s" Mcp-Name" HEADER$ 0= if
      drop s" Mcp-Name" key name MISMATCHED false exit
   then
   [: DECODED-NAME$ ;] catch {: code:n :}
   code 0<> if
      code NAME-FAULT? 0= if code throw then
      drop s" Mcp-Name" key name MISMATCHED false exit
   then
   name swap STRING= dup 0= if s" Mcp-Name" key name MISMATCHED then ;


: METHOD-MISMATCH ( -- ) s" Mcp-Method" s" method" METHOD$ MISMATCHED ;

\ The modern era's Mcp-Method names the body's method, -32020 otherwise; a
\ tools/call's Mcp-Name names params.name, a resources/read's params.uri.
: HEADERS? ( HTTP:request -- bool )
   {: asked:HTTP:request :}
   LEGACY? if true exit then
   asked s" Mcp-Method" HEADER$ 0= if drop METHOD-MISMATCH false exit then
   METHOD$ swap STRING= 0= if METHOD-MISMATCH false exit then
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
   dup RECORD EXCHANGE-ARGUMENTS !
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
   400 -32602 NAMED$ BAD  STALE-REPLY RECORD EXCHANGE-REPLY ! ;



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
   n TOOL-ARENA-RESERVE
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

: KEY-SCOPE ( JSON:reader ^u8 n ^u8 n ^u8 n ^u8 NUMBER:alloc-byte-len -- JSON:reader )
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

\ Entry idx's input schema, compiled into ar.
: INPUT-SCHEMA ( str n ^ARENA:arena -- )
   {: in:str idx:n ar:^ :}
   [: in JSON:PARSE ar JSON-SCHEMA:COMPILE-ASSERTING idx TOOL-INPUT !
      in OBJECT-ROOT ;] catch
   {: code:n :}
   code REASON:TEXT$ {: text:str :}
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

\ The storage is kept until RESET, as the registry is; the descriptor passed SHAPE.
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

\ A name or uri DECODED-MEMBER gave, given back.
: FREE-DECODED ( str -- ) {: s:str :}
   s STR:DATA s STR:LEN SPAN:MAKE MEM:FREE-SPAN ;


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
   RECORD EXCHANGE-CALLED @ TOOL-WHOLE @ 0= if exit then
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


\ Bodies run on several tasks at once, so meta and blocks are read by the record's CURSOR.
: RESULT! ( str str str bool -- )
   {: text:str meta:str extra:str fault:bool :}
   fault 0= if text RESULT-SHAPE then
   meta STR:LEN 0<> if
      meta CURSOR s" meta" SHAPE
      meta NO-SERVER-INFO
   then
   extra BLOCKS {: blocks:str :}
   text RECORD EXCHANGE-TEXT !
   meta RECORD EXCHANGE-META-TEXT !
   blocks RECORD EXCHANGE-CONTENT-TEXT !
   fault RECORD EXCHANGE-FAULT !
   CALL-REPLY GOOD SEND ;

\ Whether a tool's body may give a tool error: before its result, or in place of
\ the pieces it has written.
: UNFINISHED? ( -- bool )
   STAGE-CALLING STAGE? if true exit then
   STAGE-WRITING STAGE? STAGE-WRITING-CONTENT STAGE? or TOOL? and ;

\ Under LOG the text is copied: its debug line is written after the body returns.
: TOOL-ERROR ( str -- )
   {: text:str :}
   UNFINISHED? 0= if E-STATE throw then
   LOGGING @ 0= if text s" " s" []" true RESULT! exit then
   RECORD EXCHANGE-TOOL-ERRORS MADE-VEC {: v:^ :}
   v 0 VEC:RESIZE  text v VEC:APPEND
   v VEC:BYTES s" " s" []" true RESULT! ;

\ In a method's body, its result, written at once; text that is not one JSON
\ value throws the reader's code.
: METHOD-RESULT ( str -- )
   {: text:str :}
   text CURSOR OBJECT-TEXT? drop
   text RECORD EXCHANGE-TEXT !
   METHOD-REPLY GOOD SEND ;

\ The result as structuredContent has it.
: RESULT-OBJECT$ ( str -- str ) {: text:str :}
   RECORD EXCHANGE-CALLED @ TOOL-WHOLE @ if text exit then
   RECORD EXCHANGE-PART-W RECORD EXCHANGE-WRAPPED MADE-VEC JSON:OPEN
   JSON:WRITE-OBJECT-START s" data" text JSON:WRITE-FIELD-RAW JSON:WRITE-OBJECT-END
   JSON:WRITTEN$ ;

\ The result whole, or from the call's place on as far as its caller reads.
: PARTED$ ( str -- str ) {: text:str :}
   text RESULT-OBJECT$ {: all:str :}
   RECORD EXCHANGE-LIMIT @ dup 0= if drop all STR:LEN then {: limit:n :}
   PLACE$ STR:LEN 0= all STR:LEN limit <= and if all exit then
   RECORD EXCHANGE-PART-W RECORD EXCHANGE-PART MADE-VEC JSON:OPEN {: w:^ :}
   w all JSON:PARSE PLACE$ limit EXCERPT:WRITE
   w JSON:WRITTEN$ ;

: NO-PLACE ( -- )
   s" arguments.from names no place in this reply: give the `more` of the part before, or leave `from` out to begin again" TOOL-ERROR ;

\ A body's result, with its _meta and its content blocks, in parts of ASK-LIMIT's limit.
: DIVIDED ( str str str -- )
   {: text:str meta:str extra:str :}
   text RESULT-SHAPE
   [: text PARTED$ ;] catch {: code:n :}
   code E-JSON-POINTER = if drop NO-PLACE exit then
   code 0<> if code throw then
   meta extra false RESULT! ;

\ A body's result, with its _meta and its content blocks, in parts when IN-PARTS?.
: RESULT-PARTED ( str str str -- )
   STAGE-CALLING STAGE? 0= if E-STATE throw then
   IN-PARTS? if ASK-LIMIT DIVIDED else false RESULT! then ;

\ The result whose pieces were kept, given as RESULT-CONTENT gives one.
: GIVE-KEPT ( -- )
   RECORD EXCHANGE-WRITTEN-CONTENT MADE-VEC {: blocks:^ :}
   s" ]" blocks VEC:APPEND
   RECORD EXCHANGE-WRITTEN MADE-VEC VEC:BYTES s" " blocks VEC:BYTES DIVIDED ;

\ An argument other than `from`.
: OTHER-ARGUMENT ( ^JSON:writer JSON:value JSON:value -- ^JSON:writer )
   {: name item :}
   name s" from" JSON:STRING= if exit then
   JSON:WRITE-COMMA name JSON:TEXT$ JSON:WRITE-RAW s" :" JSON:WRITE-RAW
   item JSON:TEXT$ JSON:WRITE-RAW ;

\ The arguments without `from`, its place kept for the result, and whether
\ the tool may be called with them; false gives a tool error.
: PLACED? ( str n -- str bool )
   {: args:str idx:n :}
   IN-PARTS? 0= if args true exit then
   args s" arguments" s" from" FIELD? 0= if drop args true exit then {: from:str :}
   idx TOOL-TEXT @ JSON:WRITTEN EXCERPT:READS? 0= if
      s" arguments.from: this tool does more than read, so it is not called again to read on; read the rest with a tool that only reads"
      TOOL-ERROR args false exit
   then
   from KIND JSON:T-STR <> if NO-PLACE args false exit then
   RECORD EXCHANGE-PLACE MADE-VEC {: place:^ :}
   place 0 VEC:RESIZE  from JSON:WRITTEN [: place VEC:APPEND ;] JSON:WITH-STRING
   place VEC:BYTES JSON:POINTER? 0= if NO-PLACE args false exit then
   RECORD EXCHANGE-PART-W RECORD EXCHANGE-OTHERS MADE-VEC JSON:OPEN
   JSON:WRITE-OBJECT-START
   args JSON:WRITTEN [: OTHER-ARGUMENT ;] JSON:EACH-MEMBER
   JSON:WRITE-OBJECT-END JSON:WRITTEN$ true ;

\ The message's vector its tools/call's arguments are checked in.
: CHECKED ( -- ^VEC:vector<u8> ) RECORD EXCHANGE-CHECKED MADE-VEC ;

\ Whether the arguments satisfy the tool's inputSchema, with the text ADMIT
\ gives them; false gives the tool error `arguments` and the violation.
: ADMITTED? ( str n -- str bool )
   {: args:str idx:n :}
   CHECKED {: v:^ :}
   v 0 VEC:RESIZE  s" arguments" v VEC:APPEND
   args JSON:PARSE idx TOOL-INPUT @ v JSON-SCHEMA:ADMIT
   dup if exit then
   v VEC:BYTES TOOL-ERROR ;


: RUN-BODY ( str n -- )
   {: args:str idx:n :}
   idx TOOL-BODY @ MATCH tool-body
      plain OF {: run :} args run execute ENDOF
      named OF {: run :} args idx TOOL-NAME @ run execute ENDOF
   ;MATCH ;


\ The body gives its result once, before it returns, through RESULT, RESULT-META,
\ RESULT-CONTENT or RESULT-ERROR, or in WRITE's pieces.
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
   ARGUMENTS {: sent:str :}
   idx RECORD EXCHANGE-CALLED !
   TURN-CALL MOVE-STAGE
   sent idx PLACED? 0= if drop exit then
   idx ADMITTED? 0= if drop exit then
   idx RUN-BODY
   TURN-RETURN MOVE-STAGE
   STAGE-CALLING STAGE? if GIVE-KEPT then ;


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
   idx RECORD EXCHANGE-OPENED !
   READ-REPLY GOOD SEND ;


: INITIALIZE ( -- )
   LEGACY? if INIT-REPLY GOOD else NO-METHOD then SEND ;

: DISCOVER ( -- )
   LEGACY? if NO-METHOD else DISCOVER-REPLY GOOD then SEND ;

\ Over HTTP a 2025-11-25 notification is accepted, 202 with no body, before
\ any method runs (2025-11-25 transports); 2026-07-28 takes only requests.
: HTTP-NOTIFIED ( -- )
   LEGACY? if RECORD EXCHANGE-TO @ 202 HTTP:STATUS! exit then
   400 -32600 s" Request id required" BAD SEND ;

\ ANSWER's notification has no reply, as JSON-RPC's never has.
: NOTIFIED ( -- )
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF HTTP-NOTIFIED ENDOF
      vector OF ENDOF
   ;MATCH ;


\ The params member that names what the method acts on; empty for none.
: TARGET-KEY$ ( -- str )
   s" tools/call" METHOD= if s" name" exit then
   s" resources/read" METHOD= if s" uri" exit then
   s" " ;


: TARGET+ ( [ str -- ] -- )
   {: out :}
   TARGET-KEY$ {: key:str :}
   key STR:LEN 0= PARAMS$ STR:LEN 0= or if exit then
   \ JSON-RPC's params may be an array, which FIELD? rejects.
   PARAMS$ KIND JSON:T-OBJ <> if exit then
   PARAMS$ s" params" key FIELD? 0= if drop exit then
   dup KIND JSON:T-STR <> if drop exit then
   s"  " out execute  UNQUOTED$ out CUT-TO ;


: LOGGED ( -- )
   LOGGING @ 0<> if exit then
   LOG:INFO s" mcp" LOG:LINE
   METHOD$ UNQUOTED$ TEXT-CUT+  [: LOG:TEXT+ ;] TARGET+
   LOG:;LINE ;


\ The method and target, through the sink; `-` when no method was read.
: CALL+ ( [ str -- ] -- )
   {: out :}
   METHOD$ STR:LEN 0= if s" -" out execute exit then
   METHOD$ UNQUOTED$ out CUT-TO  out TARGET+ ;


\ Whether the reply SEND began is a tool error.
: TOOL-ERROR? ( -- bool ) RECORD EXCHANGE-REPLY @ CALL-REPLY = RECORD EXCHANGE-FAULT @ and ;

\ Whether the reply's text may quote the message's arguments.
: QUOTES? ( -- bool ) TOOL-ERROR? RECORD EXCHANGE-REPLY @ UNREAD-REPLY = or ;

\ The reply SEND began, without its text, through the sink.
: REPLY+ ( [ str -- ] -- )
   {: out :}
   TOOL-ERROR? if s" tool error" out execute exit then
   ERROR? if
      s" error " out execute
      RECORD EXCHANGE-CODE @ FMT:INT$ out execute exit
   then
   s" ok" out execute ;

\ A failed reply's text, through the sink.
: WHY+ ( [ str -- ] -- )
   {: out :}
   s" : " out execute
   RECORD EXCHANGE-REPLY @ STALE-REPLY = if
      [: out execute ;] STALE-PARTS exit
   then
   TEXT$ out CUT-TO ;

\ The reason the throw stated, else the code's declared text.
: STATED$ ( str n -- str )
   {: why:str code:n :}
   why STR:LEN 0<> if why exit then
   code ERROR:TEXT$ ;

\ The message's fault text for the code with the text: `<code> <name>: <text>`;
\ `<code>: <text>` with no declared name, the number alone with no text either.
: FAULT$ ( str n -- str )
   {: text:str code:n :}
   RECORD EXCHANGE-FAULT-TEXTS MADE-VEC {: v:^ :}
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

\ Whether HANDLE's client left before the reply could reach it; ANSWER's
\ message has no client to leave.
: GONE? ( -- bool )
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF RECORD EXCHANGE-FROM @ HTTP:CLIENT-GONE? ENDOF
      vector OF false ENDOF
   ;MATCH ;

\ Whether the code is that of a piece HTTP could not send: its client left or
\ stopped reading.
: UNSENT? ( n -- bool )
   {: code:n :}
   RECORD EXCHANGE-REPLY-TO @ MATCH sink
      response OF RECORD EXCHANGE-TO @ CONN-OF-RESPONSE code SEND-FAILED? ENDOF
      vector OF false ENDOF
   ;MATCH ;

\ The record's outcome through the sink, given the reason the throw stated and
\ the message's fault or 0. A rejected body read is the status HTTP answers it
\ with, never a fault, and `unanswered` when HTTP answers nothing. A reply
\ whose client left is `client gone`, whatever the reply was.
: OUTCOME+ ( str n [ str -- ] -- )
   {: why:str code:n out :}
   code READ-REJECTED? if
      RECORD EXCHANGE-FROM @ HTTP:BODY-REJECTION {: status:n :}
      status 0= if s" unanswered" out execute exit then
      s" rejected " out execute  status FMT:INT$ out execute exit
   then
   code UNSENT? if s" client gone" out execute exit then
   code 0<> if
      s" fault " out execute
      why code STATED$ code FAULT$ out CUT-TO exit
   then
   STAGE-SENT STAGE? if
      GONE? if s" client gone" out execute exit then
      out REPLY+  ERROR? QUOTES? 0= and if out WHY+ then exit
   then
   s" notified" out execute ;

\ A tools/call's params.arguments as sent, when ARGUMENTS found them, under the
\ id text.
: ARGUMENTS-LOGGED ( str -- )
   {: id:str :}
   RECORD EXCHANGE-ARGUMENTS @ {: args:str :}
   args STR:LEN 0= if exit then
   LOG:DEBUG s" mcp" LOG:LINE  id REQ+
   s" arguments " LOG:TEXT+  args TEXT-CUT+
   LOG:;LINE ;

\ A text that may quote the message, under the id text, given the message's
\ fault or 0.
: WHY-LOGGED ( str n -- )
   {: id:str code:n :}
   code 0<> STAGE-SENT STAGE? 0= or if exit then
   QUOTES? 0= if exit then
   LOG:DEBUG s" mcp" LOG:LINE  id REQ+
   [: LOG:TEXT+ ;] REPLY+  [: LOG:TEXT+ ;] WHY+
   LOG:;LINE ;

\ The whole microseconds since the message's TIME:MONO-NS reading.
: MICROS ( -- n )  TIME:MONO-NS RECORD EXCHANGE-START @ - 1000 / ;

\ ` in <n> us`, n the message's MICROS.
: ELAPSED+ ( -- )
   s"  in " LOG:TEXT+  MICROS LOG:INT+  s"  us" LOG:TEXT+ ;

\ Whether the account of the message is at info, given its fault or 0.
: INFO-LEVEL? ( n -- bool )
   {: code:n :}
   code 0= code READ-REJECTED? or code UNSENT? or ;

\ The level of the line for the message's fault or 0.
: LEVEL ( n -- LOG:level )
   INFO-LEVEL? if LOG:INFO exit then
   LOG:ERROR ;

\ `<method> <target> -> <outcome>` through the sink, given the reason the
\ throw stated and the message's fault or 0.
: SUMMARY+ ( str n [ str -- ] -- )
   {: why:str code:n out :}
   out CALL+  s"  -> " out execute  why code out OUTCOME+ ;

\ The message's line of its own under the id text, given the reason the throw
\ stated and its fault or 0.
: OWN-LINE ( str str n -- )
   {: id:str why:str code:n :}
   code LEVEL s" mcp" LOG:LINE  id REQ+
   why code [: LOG:TEXT+ ;] SUMMARY+  ELAPSED+
   LOG:;LINE ;

\ The message's note on its request's HTTP access line, `mcp <summary> <n>
\ us`, given the reason the throw stated and its fault or 0, and whether the
\ line took it.
: NOTED ( str n -- bool )
   {: why:str code:n :}
   RECORD EXCHANGE-NOTE MADE-VEC {: v:^ :}
   s" mcp " v VEC:APPEND
   why code [: v VEC:APPEND ;] SUMMARY+
   s"  " v VEC:APPEND  MICROS FMT:INT$ v VEC:APPEND  s"  us" v VEC:APPEND
   v VEC:BYTES HTTP:NOTE ;

\ NOTED, false when its room is rejected: the line of its own then carries
\ the account, and LOG keeps it or marks it lost.
: NOTED? ( str n -- bool )
   {: why:str code:n :}
   [: why code NOTED ;] catch {: failed:n :}
   failed 0<> if
      failed E-MEM-MAP <> if failed throw then
      drop false
   then ;

\ The debug lines that may quote the message, under the id text, given its
\ fault or 0.
: DEBUG-LOGGED ( str n -- )
   {: id:str code:n :}
   id ARGUMENTS-LOGGED
   id code WHY-LOGGED ;

\ With LOG, ANSWER's message's line under the id text, given the reason the
\ throw stated and its fault or 0.
: MESSAGE-LOGGED ( str str n -- )
   {: id:str why:str code:n :}
   LOGGING @ 0= if exit then
   id why code OWN-LINE
   id code DEBUG-LOGGED ;

\ With LOG, HANDLE's message's account: a note on its request's access line
\ at info, else, or when HTTP writes no note, a line under the id text, given
\ the reason the throw stated and its fault or 0.
: REQUEST-LOGGED ( str str n -- )
   {: id:str why:str code:n :}
   LOGGING @ 0= if exit then
   code INFO-LEVEL? if why code NOTED? else false then
   0= if id why code OWN-LINE then
   id code DEBUG-LOGGED ;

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

\ The body gives its result once, before it returns, through RESULT or METHOD-ERROR,
\ or in WRITE's pieces.
: RUN-METHOD ( n -- )
   {: idx:n :}
   TURN-INVOKE MOVE-STAGE
   idx METHOD-BODY @ execute
   TURN-RETURN MOVE-STAGE ;

: DISPATCH ( -- )
   LOGGED
   ID$ STR:LEN 0= if NOTIFIED exit then
   METHOD$ [: STRING= ;] OWN-REPLY if execute exit then drop
   METHOD-OF {: idx:n :}
   idx 0< if NO-METHOD SEND exit then
   idx RUN-METHOD ;


: PROCESS ( -- )
   RECORD EXCHANGE-FROM @ {: asked:HTTP:request :}
   asked TRANSPORT? 0= if SEND exit then
   asked HTTP:BODY$ ENVELOPE? 0= if SEND exit then
   asked VERSION? 0= if SEND exit then
   asked HEADERS? 0= if SEND exit then
   DISPATCH ;


\ The reply's sink.
: OPENED-TO ( sink -- ) RECORD EXCHANGE-REPLY-TO ! ;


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

\ A caught code and its text: E-INPUT before the reply began is -32602 with the
\ text, a rejected body read throws on, a piece whose client left is answered
\ nothing, any other is -32603 in place of any reply HTTP has not begun to send.
: FAULTED ( str n -- )
   {: why:str code:n :}
   code 0= if exit then
   code READ-REJECTED? if why code REASON:THROW then
   code UNSENT? if exit then
   code FAULT-OF 0= if 400 -32602 why BAD SEND exit then
   code INTERNAL SEND ;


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
   [: answer HTTP:REQUEST-ID$ why fault REQUEST-LOGGED ;] finally ;

\ The status of the reply HANDLE wrote; a 2025-11-25 notification, answered
\ 202 at once, has none, and an answer whose head has gone has sent its own.
: DELIVER ( HTTP:response -- )
   {: answer:HTTP:response :}
   STAGE-SENT STAGE? 0= if exit then
   answer CONN-OF-RESPONSE BEGUN? if exit then
   answer RECORD EXCHANGE-STATUS @ HTTP:STATUS! ;

\ Rejects a schema with a property of that name at its root, one PART-SIZE! gives tools.
: UNOWNED-IN ( str str -- )
   {: schema:str name:str :}
   schema JSON:PARSE s" properties" JSON:FIND MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH
   name JSON:FIND MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH
   s" no property of that name, as the server gives the tool its own" s" rename it" JSON:REJECT ;

: UNOWNED ( str str str -- )
   {: schema:str what:str name:str :}
   [: schema name UNOWNED-IN ;] catch {: code:n :}
   what code SAY-FAULT
   code 0<> if code throw then ;

\ A descriptor as tools/list shows it when IN-PARTS?, made in ar.
: IN-PARTS$ ( str str str bool ^ARENA:arena -- str )
   {: desc:str input:str output:str whole:bool ar:^ :}
   input s" inputSchema" s" from" UNOWNED
   whole if output s" outputSchema" s" more" UNOWNED then
   DESCRIPTOR-W ar ARENA:ALLOCATOR VEC:NEW-BYTES JSON:OPEN {: w:^ :}
   w desc JSON:PARSE whole EXCERPT:DESCRIPTOR
   w JSON:WRITTEN$ ;

\ ADD-TOOL's and ADD-TOOL-NAMED's registration of a descriptor and its body.
: REGISTER ( str tool-body -- )
   {: desc:str body:tool-body :}
   HTTP:RUNNING? if E-STATE throw then
   desc SCHEMA-READER s" descriptor" SHAPE
   desc s" inputSchema" OBJECT-PART {: input:str :}
   desc s" outputSchema" PART {: output:str :}
   output SCHEMA-READER s" outputSchema" SHAPE
   output WHOLE? {: whole:bool :}
   TOOL-COUNT @ {: idx:n :}
   idx 1+ TOOLS-RESERVE
   desc s" name" [: REGISTERED? ;] DECODED-MEMBER {: name :}
   [: ARENA:NEW ;] catch {: code:n :}
   code 0<> if drop name MEM:FREE-SPAN code throw then
   {: ar:^ :}
   [: input idx ar INPUT-SCHEMA
      name SPAN:$ idx TOOL-NAME !
      IN-PARTS? if desc input output whole ar IN-PARTS$ else desc then idx TOOL-TEXT !
      output idx TOOL-OUTPUT !
      whole idx TOOL-WHOLE !
      ar idx TOOL-ARENA !
      body idx TOOL-BODY !
      idx 1+ TOOL-COUNT ! ;]
   \ A throw or a halt before the count leaves entry idx on the released
   \ arena: no reader reaches an entry past TOOL-COUNT.
   [: TOOL-COUNT @ idx = if name MEM:FREE-SPAN  ar ARENA:RELEASE then ;]
   finally ;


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


\ From the next HTTP:START on each message answered is logged: HANDLE's info
\ account as a note on its request's access line under HTTP:LOG, else as a
\ line of its own; it lasts across STOP, until RESET. E-STATE while HTTP serves.
: LOG ( -- )
   HTTP:RUNNING? if E-STATE throw then
   1 LOGGING ! ;


\ False hides the named tool from HANDLE's or ANSWER's caller as an unknown one; the
\ default admits every tool; it may ask BEARER:CLAIM$. _meta.ui.visibility ["app"]
\ keeps a tool listed but widget-only.
: VISIBLE! ( [ str -- bool ] -- )
   HTTP:RUNNING? if E-STATE throw then
   VISIBILITY ! ;


\ How many bytes of a tool's structuredContent the caller of HANDLE's or ANSWER's request
\ reads, 0 for all of it; a longer result comes in parts. It may ask BEARER:CLAIM$. Given before
\ the first tool, since each tool's descriptor then says so; E-STATE after it and while
\ HTTP serves. No tool may have `from` among its inputSchema's root properties or `more`
\ among its outputSchema's.
: PART-SIZE! ( [ -- n ] -- )
   HTTP:RUNNING? TOOL-COUNT @ 0<> or if E-STATE throw then
   PART-SIZE !  1 PARTING ! ;


\ A borrowed MCP Tool descriptor, which must outlive the server, and its body. It needs a
\ non-empty string name and object schemas; an outputSchema typed "object" needs object results.
\ A built program keeps none: it adds them at run time.
: ADD-TOOL ( str [ &str -- ] -- )
   construct tool-body plain REGISTER ;


\ ADD-TOOL for a body that is also given the tool's name.
: ADD-TOOL-NAMED ( str [ &str &str -- ] -- )
   construct tool-body named REGISTER ;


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
\ or after its result or a WRITE; else the reader's E-JSON-READ-* code or E-SCHEMA, answered -32603.
: RESULT ( str -- )
   METHOD? if METHOD-RESULT exit then
   s" " s" []" RESULT-PARTED ;

\ RESULT, plus the result's _meta object, which reaches the host's widget and not the
\ model (OpenAI Apps SDK); empty meta adds none, and E-SCHEMA names the meta it rejects.
: RESULT-META ( str str -- )
   s" []" RESULT-PARTED ;


\ RESULT, plus a JSON array of MCP content blocks, such as a text of the tool's own, an
\ image or an embedded resource, that is the result's content as given; E-SCHEMA unless
\ blocks is one JSON array of objects, each with one string "type".
: RESULT-CONTENT ( str str -- )
   {: text:str extra:str :}
   text s" " extra RESULT-PARTED ;


\ A piece of the JSON text of a body's result, a tool's or a method's as RESULT takes it,
\ whose bytes are the caller's again once WRITE returns. It may end anywhere, inside a string
\ or a number too; an empty piece does nothing. The reply's head goes before the first piece
\ and its rest once the body returns. The text goes as written, never checked: a body whose
\ pieces do not join into one JSON value, an object where the outputSchema's type is object,
\ gives its client a bad reply. Only pieces PART-SIZE! divides are kept until the
\ body returns, then read as RESULT reads its own. E-STATE after a result or a WRITE-CONTENT;
\ a client that has gone, or read nothing for HTTP's idle, is HTTP:WRITE's
\ E-HTTP-BODY-WRITE, which the body lets pass.
: WRITE ( str -- )
   {: text:str :}
   text STR:LEN 0= if exit then
   TURN-WRITE MOVE-STAGE
   text RECORD EXCHANGE-WRITTEN PIECE ;


\ WRITE for a tool result's content blocks, after its last WRITE: their JSON text as it lies
\ between the array's brackets, commas included. E-STATE before a WRITE or in a method's body.
: WRITE-CONTENT ( str -- )
   {: text:str :}
   text STR:LEN 0= if exit then
   TURN-WRITE-CONTENT MOVE-STAGE
   text RECORD EXCHANGE-WRITTEN-CONTENT PIECE ;


\ A body's tool error: the message as text content, isError true. After a WRITE it takes
\ the pieces' place, or cuts the answer once HTTP has sent some.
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


\ In a method's body before its whole result: the request's params object, borrowed for the
\ call, `{}` when it has none.
: METHOD-PARAMS ( -- str )
   METHOD? STAGE-WRITING STAGE? TOOL? 0= and or 0= if E-STATE throw then
   PARAMS$ dup STR:LEN 0= if drop s" {}" then ;


\ A method body's JSON-RPC error in place of its result, status 200 over HTTP: code, message
\ and data, a JSON object, else E-SCHEMA. The message is copied for the account logged later.
: METHOD-ERROR ( n str str -- )
   {: code:n msg:str data:str :}
   METHOD? 0= if E-STATE throw then
   data CURSOR s" data" SHAPE
   RECORD EXCHANGE-ERROR-TEXTS MADE-VEC {: v:^ :}
   v 0 VEC:RESIZE  msg v VEC:APPEND
   200 code v VEC:BYTES BAD
   data RECORD EXCHANGE-DATA-TEXT !
   FAILED-REPLY RECORD EXCHANGE-REPLY !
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


\ Forgets what the host stated: the server info, the instructions, LOG, the
\ visibility hook, the part size, every tool, resource, method and capability member and
\ ORIGIN!'s origins, giving back what ADD-TOOL, ADD-TOOL-NAMED, ADD-RESOURCE and
\ ORIGIN! took, so a host that stopped HTTP states them again, as at load, and
\ starts it anew. No HANDLE or ANSWER may run meanwhile. E-STATE while HTTP serves.
: RESET ( -- )
   HTTP:RUNNING? if E-STATE throw then
   TOOL-COUNT @ 0 ?do
      i TOOL-NAME @ FREE-DECODED  i TOOL-ARENA @ ARENA:RELEASE
   loop
   RESOURCE-COUNT @ 0 ?do i RESOURCE-URI @ FREE-DECODED loop
   0 TOOL-COUNT !  0 RESOURCE-COUNT !  0 METHOD-COUNT !  0 CAPABILITY-COUNT !
   s" " SERVER-NAME !  s" " SERVER-VERSION !  s" " INSTRUCTIONS !
   0 LOGGING !  ['] EVERY VISIBILITY !
   0 PARTING !  ['] NO-LIMIT PART-SIZE !
   ORIGINS DROP-VEC ;


\ Answers one MCP request whose authentication and Origin the host has checked.
\ A malformed envelope is -32600, missing or malformed params -32602, invalid
\ JSON -32700. A body read HTTP:BODY$ does not complete leaves HANDLE as
\ E-HTTP-BODY-READ, its account at info, and HTTP answers the read's rejection.
\ Any other throw, a tool body's included, but a WRITE's whose client left, is
\ -32603 Internal error, status 500, its message the code with its declared name
\ and text, in place of any result, or cuts one in pieces HTTP has begun to send;
\ one while that reply is written leaves HANDLE.
\ E-STATE before SERVER-INFO!.
: HANDLE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   SERVER-NAME @ STR:LEN 0= if E-STATE throw then
   [: asked RECORD EXCHANGE-FROM !
      answer RECORD EXCHANGE-TO !
      answer HTTP:REQUEST-START-NS RECORD EXCHANGE-START !
      construct sink response OPENED-TO
      answer RESPOND  answer DELIVER ;] WITH-RECORD ;


\ Answers one JSON-RPC message whose caller the host has authenticated and
\ which came by a transport other than HTTP: as HANDLE
\ answers a 2026-07-28 request, with no transport, version or header checks.
\ ANSWER empties the vector and writes the response's JSON text there, nothing for
\ a notification; a throw is answered -32603 as HANDLE answers it. Under MCP:LOG
\ the message's line names its request by the id the host gives.
\ The VISIBLE! hook is called with no HTTP request, so it judges by what the
\ host set for the message's caller: BEARER:CLAIM$ speaks only for a request
\ the connection's task serves. E-STATE before SERVER-INFO!.
: ANSWER ( str str ^VEC:vector<u8> -- ) {: msg:str id:str v:^ :}
   SERVER-NAME @ STR:LEN 0= if E-STATE throw then
   [: TIME:MONO-NS RECORD EXCHANGE-START !
      construct sink vector OPENED-TO
      MODERN RECORD EXCHANGE-ERA !
      RECORD EXCHANGE-ANSWER-W v JSON:OPEN drop
      [: msg id VEC-ANSWER ;] [: RECORD EXCHANGE-ANSWER-W JSON:CLOSE ;] finally ;] WITH-RECORD ;


private

CAST: >CLIENT ( n -- client )
CAST: CLIENT>N ( client -- n )

\ What REPLY-MESSAGE's buffer holds.
ENUM found nothing stray response ;ENUM
ENUM reply-text
   VARIANT message FIELD text str ;VARIANT
   VARIANT absent FIELD why str ;VARIANT
;ENUM
\ An entry's record, kept by the entry for its next client: the cursor parses a
\ reply and the writer builds a request in request, the client's vector, none
\ for a free entry; status is the HTTP status the last exchange ended with, and
\ stream whether its reply was an event stream, which sse decodes; region is
\ the client's memory, empty for a free entry.
STRUCTURE peer DERIVE addr
   FIELD cursor JSON:cursor
   FIELD writer JSON:writer
   FIELD request nullable<VEC:vector<u8>>
   FIELD status CURL:http-status
   FIELD stream bool
   FIELD sse SSE:state
   FIELD region SPAN:span<u8>
   FIELD found found
;STRUCTURE

ARENA PEERS peer
\ The records' arena, none until the first GROW makes it and never released:
\ the records live as long as the process.
TYPED-VARIABLE RECORDS nullable<ARENA:arena> SCRATCH-ONLY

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
SCRATCH-VARIABLE ENTRY-COUNT
\ The last generation drawn. A build keeps it, so a client its load opened
\ names no entry of the program.
variable GENERATION
DYNAMIC-BUFFER ENTRY-PEER ^peer
DYNAMIC-BUFFER ENTRY-HANDLE option<CURL:handle>
\ An entry's run state, changed only under LOCK: CLAIM makes it running and
\ REQUEST-STOP stopped, which only a reuse of the entry ends.
ENUM run running stopped ;ENUM
DYNAMIC-BUFFER ENTRY-RUN run
DYNAMIC-BUFFER ENTRY-GEN n          \ an open entry's generation, 0 for a free one

: PEER-OF ( n -- ^peer ) LOCK TASK:GET ENTRY-PEER @ LOCK TASK:RELEASE ;
: REGION ( n -- SPAN:span<u8> ) PEER-OF PEER-REGION @ ;
: HANDLE! ( option<CURL:handle> n -- ) LOCK TASK:GET ENTRY-HANDLE ! LOCK TASK:RELEASE ;

: STOPPED? ( run -- bool )
   MATCH run
      running OF false ENDOF
      stopped OF true ENDOF
   ;MATCH ;

\ Whether REQUEST-STOP has stopped the entry.
: STOP@ ( n -- bool )
   LOCK TASK:GET ENTRY-RUN @ STOPPED? LOCK TASK:RELEASE ;

\ Throws E-TRANSFER, sending nothing, once REQUEST-STOP has stopped the entry.
: REJECT-STOPPED ( n -- )
   {: idx:n :}
   LOCK TASK:GET
   idx ENTRY-RUN @ STOPPED? if LOCK TASK:RELEASE E-TRANSFER throw then
   LOCK TASK:RELEASE ;

\ The entry's handle, left none in the same hold, so no other task can reach a
\ handle RETIRE is about to free.
: HANDLE-TAKE ( n -- option<CURL:handle> )
   {: idx:n :}
   LOCK TASK:GET
   idx ENTRY-HANDLE @
   OPTION:NONE idx ENTRY-HANDLE !
   LOCK TASK:RELEASE ;

: BUF-AT ( n n -- ^n )
   {: idx:n off:n :}
   idx REGION off BUF:HDR-BYTES SPAN:SUB SPAN:$ STR:DATA CELL-VIEW ;

: URL-BUF ( n -- ^n ) URL-OFF BUF-AT ;
: REQUEST-VEC ( n -- ^VEC:vector<u8> ) PEER-OF PEER-REQUEST MADE-VEC ;
: REPLY-BUF ( n -- ^n ) REPLY-OFF BUF-AT ;
: LIST-BUF ( n -- ^n ) LIST-OFF BUF-AT ;
: MESSAGE-BUF ( n -- ^n ) MESSAGE-OFF BUF-AT ;
: TOKEN-BUF ( n -- ^n ) TOKEN-OFF BUF-AT ;

: DECODER ( n -- SSE:decoder ) PEER-OF PEER-SSE SSE:OPEN ;

: BUF$ ( ^n -- str ) BUF:SPAN$ BUF:BLEN>N >str ;
: BUF+ ( str ^n -- )
   {: s:str buf:^ :} s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: VEC$ ( ^VEC:vector<u8> -- str ) VEC:BYTES ;

\ The first free entry, else -1; under LOCK.
: FREE-ENTRY ( -- n )
   ENTRY-COUNT @ 0 ?do
      i ENTRY-PEER @ PEER-REGION @ SPAN:LEN 0= if i unloop exit then
   loop -1 ;

\ The records' arena, made when RECORDS holds none.
: RECORDS-ARENA ( -- ^ARENA:arena )
   RECORDS @ MATCH nullable
      none OF ARENA:NEW dup NULLABLE:SOME RECORDS ! ENDOF
      some OF ENDOF
   ;MATCH ;

\ A free entry's region.
: EMPTY-REGION ( -- SPAN:span<u8> ) s" " STR:DATA 0 SPAN:MAKE ;

\ A free entry at the table's end; under LOCK.
: GROW ( -- )
   ENTRY-COUNT @ {: count:n :}
   count 1+ ENTRY-PEER-RESERVE
   count 1+ ENTRY-HANDLE-RESERVE
   count 1+ ENTRY-RUN-RESERVE
   count 1+ ENTRY-GEN-RESERVE
   RECORDS-ARENA PEERS-NEW {: rec:^ :}
   EMPTY-REGION rec PEER-REGION !
   rec count ENTRY-PEER !
   0 count ENTRY-GEN !
   count 1+ ENTRY-COUNT ! ;

\ Draws the next generation into GENERATION and makes sure an entry is free;
\ under LOCK.
: READY ( -- )
   GENERATION @ 1+ GENERATION !
   FREE-ENTRY 0< if GROW then ;

\ A client whose entry now holds the region. When no entry can be had, the region
\ is freed and the throw passes on.
: CLAIM ( SPAN:span<u8> -- client )
   {: region :}
   LOCK TASK:GET
   ['] READY catch {: code:n :}
   code 0<> if LOCK TASK:RELEASE region MEM:FREE-SPAN code throw then
   FREE-ENTRY {: idx:n :}
   GENERATION @ {: gen:n :}
   region idx ENTRY-PEER @ PEER-REGION !
   OPTION:NONE idx ENTRY-HANDLE !
   construct run running idx ENTRY-RUN !
   gen idx ENTRY-GEN !
   LOCK TASK:RELEASE
   gen >CLIENT ;

\ The entry holding the generation, else -1; a free entry's 0 is no generation.
\ Under LOCK.
: GEN-ENTRY ( n -- n )
   {: gen:n :}
   gen 1 < if -1 exit then
   ENTRY-COUNT @ 0 ?do
      i ENTRY-GEN @ gen = if i unloop exit then
   loop -1 ;

\ An open client's entry, LOCK held: E-STATE, LOCK released, unless an entry holds
\ the client's generation.
: HELD-ENTRY ( client -- n )
   CLIENT>N {: gen:n :}
   LOCK TASK:GET
   gen GEN-ENTRY {: idx:n :}
   idx 0< if LOCK TASK:RELEASE E-STATE throw then
   idx ;

\ An open client's entry: E-STATE unless an entry holds the client's generation.
: LIVE ( client -- n ) HELD-ENTRY LOCK TASK:RELEASE ;

: RELEASE ( n -- )
   {: idx:n :}
   idx URL-BUF BUF:DISPOSE
   idx PEER-OF PEER-REQUEST DROP-VEC
   idx REPLY-BUF BUF:DISPOSE
   idx LIST-BUF BUF:DISPOSE
   idx MESSAGE-BUF BUF:DISPOSE
   idx TOKEN-BUF BUF:DISPOSE
   idx REGION {: region :}
   LOCK TASK:GET
   EMPTY-REGION idx ENTRY-PEER @ PEER-REGION !
   0 idx ENTRY-GEN !
   LOCK TASK:RELEASE
   region MEM:FREE-SPAN ;

\ The entry's request vector, held before its room is reserved, so RELEASE
\ deletes it whatever the reserve does.
: MAKE-REQUEST ( n -- ) REQUEST-VEC FIRST-CAP VEC:RESERVE ;

\ Readies a claimed entry's buffers and copies the URL; answers its operands.
: FILL-ENTRY ( n str -- n str )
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

\ Curl's failure on the entry's exchange, logged with the entry's host as a
\ warning, since the caller may recover, unless REQUEST-STOP stopped the entry.
: CURL-FAULT ( CURL:code n -- )
   {: rc:CURL:code idx:n :}
   idx STOP@ if E-TRANSFER throw then
   idx URL-BUF BUF$ HOST$ {: host:str :}
   LOG:WARN s" mcp" LOG:LINE  s" exchange" LOG:TEXT+
   host STR:LEN 0<> if s"  with " LOG:TEXT+  host LOG:TEXT+ then
   s"  failed: curl " LOG:TEXT+  rc CURL:CODE>N LOG:INT+
   s" : " LOG:TEXT+  rc CURL:ERROR$ LOG:TEXT+
   LOG:;LINE
   E-TRANSFER throw ;

\ The entry's reply logged with what is wrong with it, then why when there is
\ a why, its status and its body.
: REPLY-LINE ( str str n -- )
   {: what:str why:str idx:n :}
   idx URL-BUF BUF$ HOST$ {: host:str :}
   idx REPLY-BUF BUF$ {: body:str :}
   LOG:ERROR s" mcp" LOG:LINE  s" reply" LOG:TEXT+
   host STR:LEN 0<> if s"  from " LOG:TEXT+  host LOG:TEXT+ then
   s"  " LOG:TEXT+  what LOG:TEXT+
   why STR:LEN 0<> if s" : " LOG:TEXT+  why LOG:TEXT+ then
   s" : status " LOG:TEXT+  idx PEER-OF PEER-STATUS @ CURL:HTTP-STATUS>N LOG:INT+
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


\ Empties the buffer and gives back its room past the first.
: FIRST-ROOM ( ^n -- )
   {: buf:^ :}
   buf BUF:CLEAR
   buf BUF:CAP@ BUF:BLEN>N FIRST-CAP <= if exit then
   buf FIRST-CAP BUF:N>BLEN BUF:RESIZE ;

\ FIRST-ROOM of the two buffers a result lies in.
: EMPTY-REPLY ( n -- )
   {: idx:n :}
   idx REPLY-BUF FIRST-ROOM
   idx MESSAGE-BUF FIRST-ROOM ;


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


\ Lets the entry's exchange go: a transfer still in flight is cancelled and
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
   idx PEER-OF PEER-CURSOR JSON:READ-DISPOSE ;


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
   idx PEER-OF PEER-WRITER idx REQUEST-VEC JSON:OPEN ;

\ tools/list from the cursor's JSON string, or from the start when it is empty.
: LIST-REQUEST ( n str -- )
   {: idx:n next:str :}
   idx WRITER s" tools/list" REQUEST-START
   next STR:LEN 0<> if s" cursor" next JSON:WRITE-FIELD-RAW JSON:WRITE-COMMA then
   REQUEST-END JSON:CLOSE ;

\ More than the bytes CALL-REQUEST and METHOD-REQUEST write around the caller's
\ JSON text: the arguments key, the _meta and the ends.
$100 constant CALL-REST

\ Room in the request vector for the caller's JSON text of u bytes and all
\ after it, so no write after it doubles the room.
: RESERVE-ARGS ( n n -- )
   {: idx:n u:n :}
   idx REQUEST-VEC {: v:^ :}
   v  v VEC:COUNT u + CALL-REST +  VEC:RESERVE-N ;

: CALL-REQUEST ( n str str -- )
   {: idx:n name:str args:str :}
   idx WRITER s" tools/call" REQUEST-START
   s" name" name JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   idx args STR:LEN RESERVE-ARGS
   s" arguments" args JSON:WRITE-FIELD-RAW JSON:WRITE-COMMA
   REQUEST-END JSON:CLOSE ;

: READ-REQUEST ( n str -- )
   {: idx:n uri:str :}
   idx WRITER s" resources/read" REQUEST-START
   s" uri" uri JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   REQUEST-END JSON:CLOSE ;

\ The method's request with the params object's members, then the _meta every
\ request carries.
: METHOD-REQUEST ( n str str -- )
   {: idx:n method:str params:str :}
   idx WRITER method REQUEST-START
   params MEMBERS {: inner:str :}
   idx inner STR:LEN RESERVE-ARGS
   inner STR:LEN 0<> if inner JSON:WRITE-RAW JSON:WRITE-COMMA then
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

\ The Authorization line carrying the entry's token, built in the request vector.
: BEARER-LINE ( n -- str )
   {: idx:n :}
   idx REQUEST-VEC {: v:^ :}
   v 0 VEC:RESIZE
   s" Authorization: Bearer " v VEC:APPEND
   idx TOKEN-BUF BUF$ v VEC:APPEND
   v VEC$ ;

\ The Mcp-Method line naming the method, built in the request vector.
: METHOD-LINE ( n str -- str )
   {: idx:n method:str :}
   idx REQUEST-VEC {: v:^ :}
   v 0 VEC:RESIZE
   s" Mcp-Method: " v VEC:APPEND
   method v VEC:APPEND
   v VEC$ ;


\ A fresh handle, held by the entry, posting the request vector to the URL with
\ the method's Mcp-Method line; a handle a halt left is retired first.
\ E-TRANSFER, sending nothing, once REQUEST-STOP stopped the entry or for a
\ limit of 0, which has passed; a negative limit sets none. A pending halt is
\ served first, before anything is sent, so every exchange is a halt point.
: PREPARE ( n str ms -- CURL:handle )
   {: idx:n method:str limit:ms :}
   0 TASK:HALT-UNWIND
   idx RETIRE
   idx STOP@ if E-TRANSFER throw then
   limit MS>N 0= if E-TRANSFER throw then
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
   h idx method METHOD-LINE CURL:HEADER+ idx CHECK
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
\ before it is rejected here, one after it finds the transfer for CANCEL-TRANSFER.
: QUEUE ( n CURL:handle -- CURL:status )
   {: idx:n h:CURL:handle :}
   LOCK TASK:GET
   idx ENTRY-RUN @ STOPPED? if LOCK TASK:RELEASE E-TRANSFER throw then
   [: h CURL:STREAM-START ;] [: LOCK TASK:RELEASE ;] finally ;


\ Starts the transfer and receives the whole reply into the reply buffer,
\ which grows with it: NEXT writes each chunk into the room past the bytes
\ received, and appending the chunk from where it lies keeps it. The answer
\ before it is let go only here, once the request and the headers have copied the
\ caller's texts and the page's cursor, which may lie in that answer.
: TRANSFER ( n CURL:handle -- )
   {: idx:n h:CURL:handle :}
   idx EMPTY-REPLY
   idx REPLY-BUF {: buf:^ :}
   idx h QUEUE idx CHECK
   begin
      buf buf BUF:LEN@ BUF:BLEN>N 1+ BUF:N>BLEN BUF:ENSURE
      buf ROOM {: room:^ ru:n :}
      h room ru >LEN CURL:NEXT
      MATCH CURL:chunk-result
         chunk OF nip LEN>N room swap >str buf BUF+ false ENDOF
         response OF idx PEER-OF PEER-STATUS ! true ENDOF
         failed OF idx CURL-FAULT ENDOF
      ;MATCH
   until
   h STREAM? idx PEER-OF PEER-STREAM ! ;

\ The exchange of a request of the method with no Mcp-Name; answers its operands.
: METHOD-EXCHANGE ( n str ms -- n str ms )
   {: idx:n method:str limit:ms :}
   idx idx method limit PREPARE TRANSFER
   idx method limit ;

\ The exchange of a request of the method whose Mcp-Name names its target, a
\ tools/call's tool or a resources/read's uri.
: NAMED-EXCHANGE ( n str str ms -- n str str ms )
   {: idx:n method:str name:str limit:ms :}
   idx method limit PREPARE {: h:CURL:handle :}
   h idx name NAME-LINE CURL:HEADER+ idx CHECK
   idx h TRANSFER
   idx method name limit ;

\ Gives back the request vector's room past the first, which a large request
\ took: RESIZE zeroes the bytes it cuts and VEC keeps those past COUNT zero,
\ so no byte given back holds the request.
: TRIM-REQUEST ( n -- )
   REQUEST-VEC {: v:^ :}
   v VEC:CAP FIRST-CAP <= if exit then
   v 0 VEC:RESIZE  v FIRST-CAP VEC:TRIM ;

\ A guarded exchange's code: the entry's exchange is let go and a large
\ request's room given back whether or not it threw, and a throw passes on, so
\ the client serves its next call; it answers nothing, so the other buffers'
\ room is given back at once. A halt passes catch by, leaving the entry
\ for CLOSE.
: SETTLE ( n n -- )
   {: idx:n code:n :}
   idx TRIM-REQUEST
   idx RETIRE
   code 0= if exit then
   idx EMPTY-REPLY
   idx LIST-BUF FIRST-ROOM
   code throw ;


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

\ Keeps in the entry's message buffer the first response to the request or error with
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
   idx PEER-OF PEER-STREAM @ 0= if reply construct reply-text message exit then
   idx MESSAGE-BUF {: buf:^ :}
   buf BUF:CLEAR
   idx PEER-OF {: rec :}
   construct found nothing rec PEER-FOUND !
   idx DECODER {: d:SSE:decoder :}
   d reply rec [: [: DECODE ;] [: d SSE:CLOSE ;] finally ;] catch nip nip nip
   {: code:n :}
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
   idx PEER-OF PEER-CURSOR data JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if
      JSON:READ-CLOSE
      s" has a result that is not a JSON object" idx E-RESPONSE BAD-REPLY
   then
   key JSON:READ-FIND-KEY 0= if
      JSON:READ-CLOSE s" " JSON:T-END false exit
   then
   JSON:READ-TOKEN {: k:n :} RAW$ {: value:str :}
   JSON:READ-CLOSE value k true ;

\ An error result's content[0].text, decoded into the entry's request vector, and
\ whether its first content block has a string text.
: ERROR-TEXT ( n str -- str bool )
   {: idx:n result:str :}
   idx PEER-OF PEER-CURSOR result JSON:READ-INIT JSON:READ-NEXT drop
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


\ `JSON-RPC error <code>: <message>` of an error object, built in the entry's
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
   idx PEER-OF PEER-STATUS @ {: status:CURL:http-status :}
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
   idx PEER-OF PEER-STATUS @ CURL:HTTP-STATUS>N {: code:n :}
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

\ The result of a CALL's, READ's or REQUEST's guarded exchange, from its code.
\ The list an earlier TOOLS answered is let go once the exchange has sent the
\ caller's texts, which may lie in it.
: SETTLED-RESULT$ ( n n -- str )
   {: idx:n code:n :}
   idx code SETTLE
   idx LIST-BUF FIRST-ROOM
   idx RESULT$ ;


: GATHER ( n str -- )
   {: idx:n raw:str :}
   idx LIST-BUF {: buf:^ :}
   raw MEMBERS {: inner:str :}
   inner STR:LEN 0= if exit then
   buf BUF:LEN@ BUF:BLEN>N 1 > if 44 buf BUF:APPEND-BYTE then
   inner buf BUF+ ;

\ One page of tools/list from the cursor, its transfer within ms, the time its
\ TOOLS has left: answers the next page's cursor and true, or an empty text and
\ false after the last.
: PAGE ( n str ms -- str bool )
   {: idx:n next:str limit:ms :}
   idx next LIST-REQUEST
   idx s" tools/list" limit [: METHOD-EXCHANGE ;] catch {: code:n :} drop 2drop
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

\ Cancels the entry's transfer in flight; under LOCK. CURL's E-STATE means no
\ transfer was in flight, not started or its end taken.
: CANCEL-TRANSFER ( n -- )
   {: idx:n :}
   idx ENTRY-HANDLE @ MATCH option
      none OF ENDOF
      some OF {: h:CURL:handle :}
         [: h CURL:CANCEL ;] catch {: code:n :}
         code 0<> code CURL:E-STATE <> and if code throw then
      ENDOF
   ;MATCH ;

public

\ A client of the MCP endpoint at the URL, which is copied. Each exchange, a
\ CALL, a READ, a REQUEST or one page of TOOLS, runs on a fresh CURL handle; connections
\ are reused through the CURL loop, which the caller has started
\ (CURL:LOOP-START) and keeps running while the client is used. Answers borrow
\ the client's buffers until its next TOOLS, CALL, CALL-STRUCTURED, READ,
\ REQUEST or CLOSE, which gives back the room a large answer took; the texts such
\ a call is given may lie in the answer it ends. A throw leaves the client ready
\ for the next call. OPEN that throws holds nothing.
: OPEN ( str -- client )
   {: url:str :}
   REGION-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: region :}
   0 region SPAN:FILL
   region CLAIM {: who:client :}
   who LIVE {: idx:n :}
   idx url [: FILL-ENTRY ;] catch {: code:n :} drop drop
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
\ array in order, the whole call within ms (negative: no limit); E-TRANSFER
\ past ms.
: TOOLS ( client ms -- str )
   {: who:client limit:ms :}
   limit TIME:DEADLINE {: deadline:n :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx LIST-BUF {: buf:^ :}
   buf FIRST-ROOM
   91 buf BUF:APPEND-BYTE
   s" " begin idx swap deadline TIME:LEFT PAGE while repeat drop
   93 buf BUF:APPEND-BYTE
   buf BUF$ ;


\ tools/call of the named tool with the arguments' JSON object, within ms for the
\ whole transfer (negative: no limit): the result object's JSON text and its
\ isError.
: CALL ( client str str ms -- str bool )
   {: who:client name:str args:str limit:ms :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx name args CALL-REQUEST
   idx s" tools/call" name limit [: NAMED-EXCHANGE ;] catch {: code:n :}
   drop drop drop drop
   idx code SETTLED-RESULT$ {: result:str :}
   idx result s" isError" MEMBER if
      {: k:n :} drop
      k JSON:T-TRUE <> k JSON:T-FALSE <> and if
         s" has an isError that is not true or false" idx E-RESPONSE BAD-REPLY
      then
      k JSON:T-TRUE =
   else drop drop false then
   {: fault:bool :}
   result fault ;


private

\ CALL-STRUCTURED under a name no buffer of the client holds, which ERROR-RESULT
\ still reads once the call has let the last answer go.
: STRUCTURED$ ( client str str ms -- str )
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

public

\ CALL, answering the result's structuredContent JSON object as the server wrote
\ it, borrowed as CALL's result is. An error result is logged and is
\ E-TOOL-ERROR; a result without an object structuredContent is a logged
\ E-RESPONSE.
: CALL-STRUCTURED ( client str str ms -- str )
   {: who:client name:str args:str limit:ms :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: kept:^ :}
   [: name kept VEC:APPEND  who kept VEC$ args limit STRUCTURED$ ;]
   [: kept VEC:DELETE ;] finally ;


\ resources/read of the uri, within ms for the whole transfer (negative: no
\ limit): the result object's JSON text, borrowed as CALL's result is.
: READ ( client str ms -- str )
   {: who:client uri:str limit:ms :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx uri READ-REQUEST
   idx s" resources/read" uri limit [: NAMED-EXCHANGE ;] catch {: code:n :}
   drop drop drop drop
   idx code SETTLED-RESULT$ ;


\ The JSON-RPC request of the method with the params' JSON object, which holds
\ no _meta of its own since REQUEST adds the one every request carries, within
\ ms for the whole transfer (negative: no limit): the result's JSON text,
\ borrowed as CALL's result is. It sends Mcp-Method and no Mcp-Name, which a
\ tools/call or resources/read needs: those are CALL's and READ's. A method
\ holding CR or LF throws CURL:E-OPERAND.
: REQUEST ( client str str ms -- str )
   {: who:client method:str params:str limit:ms :}
   who LIVE {: idx:n :}
   idx REJECT-STOPPED
   idx method params METHOD-REQUEST
   idx method limit [: METHOD-EXCHANGE ;] catch {: code:n :}
   drop drop drop
   idx code SETTLED-RESULT$ ;


\ From any task, stops the client until CLOSE: a TOOLS, CALL, READ or REQUEST
\ whose transfer has not ended throws E-TRANSFER, a later one at once, sending
\ nothing. E-STATE once closed.
: REQUEST-STOP ( client -- )
   HELD-ENTRY {: idx:n :}
   construct run stopped idx ENTRY-RUN !
   [: idx CANCEL-TRANSFER ;] [: LOCK TASK:RELEASE ;] finally ;

;package
