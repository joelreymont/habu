\ http-test.f - the HTTP/1.1 server answered over a real loopback port.
\ CURL is the client for ordinary responses; raw TCP4 sends what a well-behaved
\ client cannot and reads heads CURL does not hand back. A pinned raw head is
\ compared whole through build/http-transcript.txt.
\ HOST-PROPERTY and CHUNK-SIZE-PROPERTY draw Host values and chunk-size lines,
\ each part well formed or broken in one way, send each over a fresh
\ connection and check the answer against a model of the grammar built here:
\ 200 for a value it accepts, 400 for one it rejects, 413 for a size past the
\ body cap.
require src/lib/date.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/net/http-static.f
require src/lib/test/assert.f
require src/lib/test/wait.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/os-socket.f
require src/lib/net/tcp4.f
require src/lib/net/curl.f
require src/lib/json.f
require src/lib/num-types.f
require src/lib/span.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/memory.f
require src/lib/os-memory.f
HB-TARGET-LINUX? [if] require src/lib/os-limit.f [then]
require src/lib/net/http.f
require src/lib/fd.f
require src/lib/test/stderr.f
require src/lib/process.f
require src/lib/process-command.f
require src/lib/json/write.f
require src/lib/json/value.f
require src/lib/reason.f
require src/lib/adt/result.f
require src/lib/property.f

\ Test-image hooks: TEST-PREOPEN initializes START-READY first, so the real
\ startup initializer rejects after the job queue has opened.
package HTTP
public
: TEST-PREOPEN ( -- )
   0 START-READY TASK:SEMAPHORE-INIT ;

: TEST-UNINJECT ( -- )
   START-READY TASK:SEMAPHORE-DESTROY ;
;package

\ White-box reads no public word answers, defined into HTTP-TEST so HTTP's public
\ surface gains nothing. FILLED follows JOB-SLOTS, so the full-queue case still
\ leaves the listener holding one more if the queue grows.
package HTTP
: HTTP-TEST:TAKEN ( -- n )
   ACCEPTED-COUNT atomic@ ;
: HTTP-TEST:LEFT ( -- n )
   LEFT-COUNT atomic@ ;
: HTTP-TEST:LISTEN-FD ( -- fd ) LISTENER@ TCP4:LISTENER-FD ;
: HTTP-TEST:FILLED ( -- n ) JOB-SLOTS 1+ ;
: HTTP-TEST:ROWS ( -- n ) PARK-SLOTS ;
: HTTP-TEST:STOP-MARGIN-MS ( -- n ) STOP-MARGIN-MS ;
: HTTP-TEST:LINGER-MS ( -- n ) LINGER-MS ;
: HTTP-TEST:STOP-GRACE! ( n -- ) STOP-GRACE-MS ! ;
: HTTP-TEST:STOP-GRACE ( -- n ) STOP-GRACE-MS @ ;
\ The first worker's record, read while the server runs: a stop frees it.
: HTTP-TEST:LATE-UNTAKEN? ( -- bool ) 0 CREW @ LATE-LEFT@ UNTAKEN = ;
\ The calling worker's: an exit hook reads it before the stop frees it.
: HTTP-TEST:OWN-LATE-UNTAKEN? ( -- bool ) SELF-CONN LATE-LEFT@ UNTAKEN = ;
: HTTP-TEST:BODY-TAKEN ( -- n ) 0 CREW @ BODY-U@ ;
\ Bytes the first worker has read into its input since its connection began.
: HTTP-TEST:HEAD-TAKEN ( -- n ) 0 CREW @ IN-U@ ;
\ The one worker idle and nothing left for the listener to arm before it waits:
\ no job queued, no row taken, its accept and wake polls armed.
: HTTP-TEST:QUIET? ( -- bool )
   0 CREW @ CONN-SERVING-LIVE @ 0= JOB-N @ 0= and
   ACCEPT-ARMED @ 0<> and WAKE-ARMED @ 0<> and
   PARK-SLOTS 0 ?do i VACANT? and loop ;
\ Whether the first worker's last request found a route: READ-REQUEST clears
\ it once the next request's deadline has started.
: HTTP-TEST:ROUTED? ( -- bool ) 0 CREW @ ROUTE-AT@ 0 >= ;
\ LOG has no public undoing: the cases after ACCESS-LOG-CASE run without it.
: HTTP-TEST:UNLOG ( -- ) 0 LOGGING ! ;
;package

\ A claim takes AIO-LOCK, so holding it stalls every new POLL, as a loaded host
\ stalls a worker, while bytes still reach the socket.
package AIO
: HTTP-TEST:AIO-HOLD ( -- ) AIO-LOCK TASK:GET ;
: HTTP-TEST:AIO-FREE ( -- ) AIO-LOCK TASK:RELEASE ;
;package

package HTTP-TEST

private

$7F000001 constant LOOPBACK
1 constant ONE-WORKER
2 constant TWO-WORKERS
$1F4 constant IDLE-MS             \ short, so a keep-alive case ends the test
$4000 constant RES-CAP
$3000 constant REQ-CAP
$2800 constant BIG-HEADER-BYTES
$41 constant FILL-BYTE
$80 constant ETAG-CAP
$200001 constant LARGE-CAP        \ odd, and past 1 MiB
$100000 constant LARGE-CHUNK
$1388 constant LARGE-IDLE-MS
2500 constant PART-IDLE-MS         \ not whole seconds: a kept answer states 2
$2000 constant SCRIPT-CAP
10 constant LF
$2F constant SLASH
$2E constant DOT-BYTE
\ This file's own fixture throws, outside every lib block; E-BOOM is declared
\ so that a request-failure line names it.
-9990 s" the http test threw it" ERROR:CODE E-BOOM
-9991 constant E-HOOK
-9992 constant E-RENDER
-9993 constant E-HOOK-OTHER
-9994 constant E-EXIT-HOOK

TYPED-VARIABLE CFG HTTP:config

: SERVE-ON ( n n n n -- )
   {: address:n port:n workers:n idle:n :}
   address CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   workers CFG HTTP-CONFIG:WORKERS !
   idle >MS CFG HTTP-CONFIG:IDLE !
   CFG HTTP:START ;

CAST: BLEN>N ( NUM:byte-len -- n )

REQ-CAP SPAN-BUFFER: REQ-BUF
PATH-CAP SPAN-BUFFER: ROOT-BUF
PATH-CAP SPAN-BUFFER: TREE-BUF   \ the root of the big and linked static trees
create PATH-BUF PATH-CAP allot
ETAG-CAP SPAN-BUFFER: ETAG-BUF
SCRIPT-CAP SPAN-BUFFER: SCRIPT-BUF  \ the transcript this run captured
SCRIPT-CAP SPAN-BUFFER: WANT-BUF    \ the transcript this file expects
SCRIPT-CAP SPAN-BUFFER: BACK-BUF    \ the transcript read back from its file

: TEST-ALIGN8 ( -- )
   here FFI:>CELL 7 and 8 swap - 7 and allot ;

TEST-ALIGN8
variable ROOT-U
variable TREE-U
variable REQ-U
variable ETAG-U
variable SCRIPT-U
variable WANT-U
variable BOOM-HITS
variable THROWN                   \ entries into the controlled start hook
variable HOOK-FINISHED
variable HOOK-MODE                \ 0: pass, 1: one fails, 2: both fail, 3: gated
variable START-DONE
variable START-OBSERVED
variable FAILED-PORT
TASK:SEMAPHORE HOOK-READY
TASK:SEMAPHORE HOOK-GATE
TASK:SEMAPHORE GATE               \ holds the handler of /api/gate
TASK:MIN-STACK TASK:TASK HOOK-RELEASER
TASK:MIN-STACK TASK:TASK GATE-OPENER
variable PARKED
1 TYPED-BUFFER LARGE-SPAN SPAN:span<u8>
\ The last response's bytes; its room never falls below RES-CAP.
TYPED-VARIABLE RES ^VEC:vector<u8>
1 TYPED-BUFFER OLD-REQUEST HTTP:request
1 TYPED-BUFFER OWN-REQUEST HTTP:request


: ROOT$ ( -- str )
   ROOT-BUF ROOT-U @ SPAN:TAKE SPAN:$ ;


: RES$ ( -- str )
   RES @ VEC:BYTES ;


: RES-FROM ( n -- str ) {: at:n :}
   RES @ VEC:SPAN at SPAN:SKIP SPAN:$ ;


: REQ$ ( -- str )
   REQ-BUF REQ-U @ SPAN:TAKE SPAN:$ ;


: ETAG$ ( -- str )
   ETAG-BUF ETAG-U @ SPAN:TAKE SPAN:$ ;


: PING-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" service" s" http-test" JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: PING ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer [: PING-BODY ;] HTTP:JSON! ;


: FIRST-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" first" 1 JSON:WRITE-FIELD-INT
   JSON:WRITE-OBJECT-END ;


\ A second JSON! replaces the first's body and adds no second Content-Type.
: TWICE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer [: FIRST-BODY ;] HTTP:JSON!
   answer [: PING-BODY ;] HTTP:JSON! ;


: UNAUTHORIZED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 401 HTTP:STATUS! ;


: UNREGISTERED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 299 HTTP:STATUS! ;


: UNAVAILABLE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer s" Content-Type" s" application/json" HTTP:HEADER!
   answer s" X-Kept" s" yes" HTTP:HEADER!
   answer 503 s" unavailable" s" the database is unavailable" HTTP:ERROR! ;


: ITEM ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked s" id" HTTP:SEGMENT-OF$ {: id:str found:bool :}
   found 0= if answer 500 s" no_segment" s" the route bound no id" HTTP:ERROR! exit then
   asked HTTP:QUERY$ {: query:str :}
   asked s" host" HTTP:HEADER-OF$ {: got:str seen:bool :}
   got STR:DATA seen if got STR:LEN else 0 then >str {: host:str :}
   answer 200 HTTP:STATUS!
   answer [:
      JSON:WRITE-OBJECT-START
      s" id" id JSON:WRITE-FIELD-S
      JSON:WRITE-COMMA
      s" query" query JSON:WRITE-FIELD-S
      JSON:WRITE-COMMA
      s" host" host JSON:WRITE-FIELD-S
      JSON:WRITE-OBJECT-END
   ;] HTTP:JSON! ;


\ Made by the first request PARAMS answers; the case deletes it once answered.
TYPED-VARIABLE PARAM-VEC ^VEC:vector<u8>


: PARAM-TEXT ( str -- )
   PARAM-VEC @ VEC:APPEND ;


\ `key=[value] true`, or `key=[] false` for a parameter the query lacks.
: PARAM-ONE ( HTTP:request str -- )
   {: asked:HTTP:request key:str :}
   key PARAM-TEXT
   s" =[" PARAM-TEXT
   asked key PARAM-VEC @ HTTP:PARAM+ {: found:bool :}
   found if s" ] true" else s" ] false" then PARAM-TEXT ;


: PARAMS ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   PARAM-VEC @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] u8 VEC:NEW PARAM-VEC !
   then
   PARAM-VEC @ 0 VEC:RESIZE
   asked s" session" PARAM-ONE
   s" , " PARAM-TEXT
   asked s" b" PARAM-ONE
   s" , " PARAM-TEXT
   asked s" missing" PARAM-ONE
   answer PARAM-VEC @ VEC:BYTES HTTP:BODY!
   answer 200 HTTP:STATUS! ;


PTR-VARIABLE VERSION-A
variable VERSION-N

: VERSION-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" version" VERSION-A @ VERSION-N @ >str JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: ASKED-VERSION ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:VERSION$ {: version:str :}
   version STR:DATA VERSION-A !
   version STR:LEN VERSION-N !
   answer 200 HTTP:STATUS!
   answer [: VERSION-BODY ;] HTTP:JSON! ;


$40 constant TEXT-CAP
create TEXT-BUF TEXT-CAP allot
variable TEXT-N
variable ECHO-LEN
variable ECHO-HITS


: ECHO-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" bytes" ECHO-LEN @ JSON:WRITE-FIELD-U
   JSON:WRITE-OBJECT-END ;


: ECHO ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:BODY$ {: bytes:str :}
   1 ECHO-HITS atomic-add drop
   bytes STR:LEN ECHO-LEN !
   answer 200 HTTP:STATUS!
   answer [: ECHO-BODY ;] HTTP:JSON! ;


: LARGE-ECHO ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked 0 OLD-REQUEST !
   asked HTTP:BODY$ {: bytes:str :}
   bytes STR:LEN LARGE-CAP <> if E-BOOM throw then
   bytes STR:DATA c@ 32 <> if E-BOOM throw then
   bytes STR:DATA bytes STR:LEN 1- + c@ 32 <> if E-BOOM throw then
   answer bytes STR:DATA 1 >str HTTP:BODY!
   answer 200 HTTP:STATUS! ;


: OWN-FIELD ( ^JSON:writer -- ^JSON:writer )
   s" own" 0 OWN-REQUEST @ HTTP:SERVING? JSON:WRITE-FIELD-BOOL ;


: KEEP-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   OWN-FIELD
   JSON:WRITE-OBJECT-END ;


: CHECK-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" kept" 0 OLD-REQUEST @ HTTP:SERVING? JSON:WRITE-FIELD-BOOL
   JSON:WRITE-COMMA
   OWN-FIELD
   JSON:WRITE-OBJECT-END ;


: SERVING-KEEP ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked 0 OLD-REQUEST !
   asked 0 OWN-REQUEST !
   answer 200 HTTP:STATUS!
   answer [: KEEP-BODY ;] HTTP:JSON! ;


: SERVING-CHECK ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked 0 OWN-REQUEST !
   answer 200 HTTP:STATUS!
   answer [: CHECK-BODY ;] HTTP:JSON! ;


\ A body that is not JSON throws, and the worker's catch boundary answers 500.
: TEXT-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" text" TEXT-BUF TEXT-N @ >str JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: TEXT-COPY ( str -- n )
   {: text:str :}
   text TEXT-BUF TEXT-CAP SPAN:MAKE SPAN:COPY
   text STR:LEN ;


: READ-TEXT ( HTTP:request -- n ) {: asked:HTTP:request :}
   asked HTTP:BODY$ JSON:PARSE {: body :}
   body JSON:OBJECT? 0= if -1 exit then
   body s" text" JSON:FIND
   MATCH option
      none OF -2 ENDOF
      some OF [: TEXT-COPY ;] JSON:WITH-STRING ENDOF
   ;MATCH ;


: ANSWER-TEXT ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked READ-TEXT {: len:n :}
   len 0 < if answer 400 s" bad_json"
      s" the body is not an object carrying text" HTTP:ERROR! exit then
   len TEXT-N !
   answer 200 HTTP:STATUS!
   answer [: TEXT-BODY ;] HTTP:JSON! ;


$40 constant ID-TEXT-CAP
ID-TEXT-CAP BUFFER: ID-TEXT
TYPED-VARIABLE ID-TEXT-LEN len

: ID-TEXT+ ( str -- )
   ID-TEXT ID-TEXT-CAP ID-TEXT-LEN BUF-APPEND ;


\ CURRENT-ID$'s text, its flag as 1 or 0 and REQUEST-ID$, a space apart.
: ID-TEXT$ ( HTTP:response -- str ) {: answer:HTTP:response :}
   ID-TEXT-LEN BUF-RESET
   HTTP:CURRENT-ID$ {: id:str flag:bool :}
   id ID-TEXT+  s"  " ID-TEXT+
   flag if s" 1" else s" 0" then ID-TEXT+  s"  " ID-TEXT+
   answer HTTP:REQUEST-ID$ ID-TEXT+
   ID-TEXT ID-TEXT-LEN BUF-LEN@ >str ;


: CURRENT-ID ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer answer ID-TEXT$ HTTP:BODY! ;


: BOOM ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 BOOM-HITS +!
   E-BOOM throw ;


\ Throws with this worker's JSON writer open and half filled: the writer must be
\ closed and reopened empty, or the next answer would carry this one's fragment.
: BOOM-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" partial" s" yes" JSON:WRITE-FIELD-S
   E-BOOM throw ;


: BOOM-JSON ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 BOOM-HITS +!
   answer 200 HTTP:STATUS!
   answer [: BOOM-BODY ;] HTTP:JSON! ;


\ Rejects from a header alone, never asking for the body.
: ADMIT ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked s" authorization" HTTP:HEADER-COUNT-OF 0 > if asked answer ECHO exit then
   answer 401 HTTP:STATUS! ;


\ Answers the cookie the query names, or 404 when the request carries none.
: COOKIE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked asked HTTP:QUERY$ HTTP:COOKIE-OF$ {: value:str found:bool :}
   found 0= if answer 404 HTTP:STATUS! exit then
   answer 200 HTTP:STATUS!
   answer value HTTP:BODY! ;


1 TYPED-BUFFER SWALLOW-REQUEST HTTP:request
variable SWALLOWED

: SWALLOW-READ ( -- )
   0 SWALLOW-REQUEST @ HTTP:BODY$ drop ;


: SWALLOW ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 0 SWALLOW-REQUEST !
   [: SWALLOW-READ ;] catch SWALLOWED !
   answer 200 HTTP:STATUS!
   answer [: PING-BODY ;] HTTP:JSON! ;


variable FOREIGN-CODE             \ what BODY$ threw on the spawned task
variable TAKEN-CODE               \ what BODY$ threw after TAKE-OVER
1 TYPED-BUFFER PROBE-REQUEST HTTP:request
TASK:MIN-STACK TASK:TASK PROBE-TASK

: PROBE-READ ( -- )
   0 PROBE-REQUEST @ HTTP:BODY$ drop ;

: FOREIGN-READ ( -- )
   [: PROBE-READ ;] catch TASK:RETURN ;


: DROP-TCP-STATUS ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: BODY-PROBE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 0 PROBE-REQUEST !
   [: FOREIGN-READ ;] PROBE-TASK TASK:ACTIVATE
   PROBE-TASK TASK:JOIN
   MATCH result
      ok OF FOREIGN-CODE ! ENDOF
      err OF throw ENDOF
   ;MATCH
   asked HTTP:TAKE-OVER drop {: conn:TCP4:connection :}
   [: PROBE-READ ;] catch TAKEN-CODE !
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ Waits longer than the body timeout BODY-TIMEOUT-CASES sets before asking for
\ its body.
$514 constant LATE-READ-MS        \ that timeout, 1000 ms, and a margin of 300
variable LATE-ENTERED

: LATE-READ ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 LATE-ENTERED !
   LATE-READ-MS >MS TASK:SLEEP
   asked answer ECHO ;


\ Past 1 MiB: the writer's storage grows with the body.
$101000 constant BIG-VALUE-BYTES
create BIG-VALUE BIG-VALUE-BYTES allot
BIG-VALUE-BYTES 10 + constant BIG-ANSWER-BYTES   \ {"big":"<value>"}
BIG-ANSWER-BYTES $1000 + constant BIG-RES-CAP    \ room to see a longer answer
5 constant FILL-HEADERS
$400 constant FILL-HEADER-BYTES   \ five of them: past 2 KiB of lines, 4 KiB of head
300 constant LONG-SEGMENT-BYTES   \ past 256 decoded bytes


: FILL-BIG ( -- )
   BIG-VALUE-BYTES 0 ?do FILL-BYTE BIG-VALUE i + c! loop ;

FILL-BIG


: BIG-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" big" BIG-VALUE BIG-VALUE-BYTES >str JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: BIG-JSON ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer [: BIG-BODY ;] HTTP:JSON! ;


\ 64 MiB, mapped and filled by HUGE-JSON-CASE for the time it runs.
$4000000 constant HUGE-VALUE-BYTES
HUGE-VALUE-BYTES 10 + constant HUGE-ANSWER-BYTES   \ {"big":"<value>"}
HUGE-ANSWER-BYTES $1000 + constant HUGE-RES-CAP
1 TYPED-BUFFER HUGE-VALUE SPAN:span<u8>
$4000 constant RSS-SLACK-KIB      \ 16 MiB


: HUGE-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" big" 0 HUGE-VALUE @ SPAN:$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: HUGE-JSON ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer [: HUGE-BODY ;] HTTP:JSON! ;


: MANY-HEADERS ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   FILL-HEADERS 0 ?do
      answer s" X-Fill" BIG-VALUE FILL-HEADER-BYTES >str HTTP:HEADER!
   loop
   answer 200 HTTP:STATUS!
   answer [: PING-BODY ;] HTTP:JSON! ;


\ A caller's ON-ERROR hook: a JSON body of the code, the message and the request
\ id, carried to the body quotation in rows of the running worker's own slot.
HTTP:MAX-WORKERS TYPED-BUFFER ERR-ANSWER HTTP:response
HTTP:MAX-WORKERS TYPED-BUFFER ERR-CODE-A ^u8
HTTP:MAX-WORKERS TYPED-BUFFER ERR-CODE-N n
HTTP:MAX-WORKERS TYPED-BUFFER ERR-MESSAGE-A ^u8
HTTP:MAX-WORKERS TYPED-BUFFER ERR-MESSAGE-N n


: JSON-ERROR-BODY ( ^JSON:writer -- ^JSON:writer )
   HTTP:WORKER-SLOT {: idx:n :}
   JSON:WRITE-OBJECT-START
   s" code" idx ERR-CODE-A @ idx ERR-CODE-N @ >str JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" message" idx ERR-MESSAGE-A @ idx ERR-MESSAGE-N @ >str
   JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" request_id" idx ERR-ANSWER @ HTTP:REQUEST-ID$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: JSON-ERROR ( HTTP:response n str str -- )
   {: answer:HTTP:response status:n code:str message:str :}
   HTTP:WORKER-SLOT {: idx:n :}
   answer idx ERR-ANSWER !
   code STR:DATA idx ERR-CODE-A !
   code STR:LEN idx ERR-CODE-N !
   message STR:DATA idx ERR-MESSAGE-A !
   message STR:LEN idx ERR-MESSAGE-N !
   answer status HTTP:STATUS!
   answer [: JSON-ERROR-BODY ;] HTTP:JSON! ;


\ Only a path the build hashes may be cached for a year.
: IMMUTABLE-CACHE ( str -- str ) {: path:str :}
   path s" /_app/immutable/" STR:STARTS-WITH?
   if s" public, max-age=31536000, immutable" exit then
   s" no-cache" ;


: EXTENSION? ( str -- bool ) {: path:str :}
   path STR:LEN 0 ?do
      path STR:DATA path STR:LEN 1- i - + c@ {: byte:n :}
      byte SLASH = if false unloop exit then
      byte DOT-BYTE = if true unloop exit then
   loop
   false ;


\ A single-page application's client routes: anything outside /api/ whose last
\ segment names no file extension is answered with the one page.
: CLIENT-ROUTE ( str -- str ) {: path:str :}
   path s" /api/" STR:STARTS-WITH? if path STR:DATA 0 >str exit then
   path EXTENSION? if path STR:DATA 0 >str exit then
   s" /index.html" ;


: INSTALL-POLICY ( -- )
   [: JSON-ERROR ;] HTTP:ON-ERROR
   [: IMMUTABLE-CACHE ;] HTTP:CACHE-RULE!
   [: CLIENT-ROUTE ;] HTTP:FALLBACK-RULE! ;


\ An error hook that starts its answer and throws before finishing it. The
\ worker catches the throw itself: the client is answered in plain text with
\ the status it was owed and nothing of the header this hook added.
variable RENDERS

: RENDER-THROWS ( HTTP:response n str str -- )
   {: answer:HTTP:response status:n code:str message:str :}
   1 RENDERS atomic-add drop
   answer s" X-Hook" s" partial" HTTP:HEADER!
   E-RENDER throw ;


\ Every hook and the handler write one mark into the row of the worker they run
\ in, which is the only storage a live task may write, so the order of a
\ worker's own starts, requests and exits is read back from its row.
HTTP:MAX-WORKERS constant SLOTS
$10 constant TRACE-CAP

$61 constant MARK-START-1         \ 'a'
$62 constant MARK-START-2         \ 'b'
$72 constant MARK-REQUEST         \ 'r'
$74 constant MARK-THROWER         \ 't'
$78 constant MARK-EXIT-1          \ 'x'
$79 constant MARK-EXIT-2          \ 'y'
$7A constant MARK-EXIT-THROWS     \ 'z'

create TRACE-ROWS SLOTS TRACE-CAP * allot
SLOTS TYPED-BUFFER TRACE-U n


: TRACE-AT ( n -- ^u8 )
   TRACE-CAP * TRACE-ROWS + ;


: TRACE$ ( n -- str ) {: slot:n :}
   slot TRACE-AT slot TRACE-U @ >str ;


: TRACE+C ( n n -- ) {: byte:n slot:n :}
   slot TRACE-U @ 1+ TRACE-CAP > if E-BOOM throw then
   byte slot TRACE-AT slot TRACE-U @ + c!
   slot TRACE-U @ 1+ slot TRACE-U ! ;


: TRACE-RESET ( -- )
   SLOTS 0 ?do 0 i TRACE-U ! loop ;


: MARK ( n -- ) {: byte:n :}
   byte HTTP:WORKER-SLOT TRACE+C ;


: MARK-COUNT ( n n -- n ) {: slot:n byte:n :}
   0
   slot TRACE-U @ 0 ?do
      slot TRACE-AT i + c@ byte = if 1+ then
   loop ;


: START-1 ( -- )   MARK-START-1 MARK ;
: START-2 ( -- )   MARK-START-2 MARK ;
: EXIT-1 ( -- )    MARK-EXIT-1 MARK ;
: EXIT-2 ( -- )    MARK-EXIT-2 MARK ;

variable PROBE-EXIT
variable EXIT-HANDLE-CODE

: TRY-OLD-BODY ( -- )
   0 OLD-REQUEST @ HTTP:BODY$ drop ;

: PROBE-EXIT-HANDLE ( -- )
   PROBE-EXIT @ 0= if exit then
   [: TRY-OLD-BODY ;] catch EXIT-HANDLE-CODE ! ;


: EXIT-THROWS ( -- )
   MARK-EXIT-THROWS MARK
   E-EXIT-HOOK throw ;


: ENTER-HOOK ( -- n )
   MARK-THROWER MARK
   1 THROWN atomic-add ;


\ Mode 3 posts HOOK-READY whether entering threw or not, so RELEASE-HOOKS
\ never waits forever, and holds at HOOK-GATE only once entered.
: GATED-START ( -- )
   [: ENTER-HOOK drop ;] [: HOOK-READY TASK:SIGNAL-SEM ;] finally
   HOOK-GATE TASK:WAIT-SEM
   1 HOOK-FINISHED atomic-add drop ;


: HOOK-STATED$ ( -- str ) s" the start hook stated this" ;


\ The active fixture changes between servers, while registration remains fixed.
: START-THROWS ( -- )
   HOOK-MODE @ 3 = if GATED-START exit then
   ENTER-HOOK {: at:n :}
   HOOK-MODE @ case
      1 of at 0= if HOOK-STATED$ E-HOOK REASON:THROW then endof
      2 of at 0= if E-HOOK throw else E-HOOK-OTHER throw then endof
   endcase ;


$2710 constant PARK-MS            \ far past every stop bound
$2710 constant DEFAULT-GRACE-MS   \ a fresh load's stop grace
$12C constant SHORT-GRACE-MS      \ the grace of a case that waits it out


\ A case that waits out the grace shortens it while its server runs.
: SHORT-GRACE ( -- )
   SHORT-GRACE-MS HTTP-TEST:STOP-GRACE! ;

: DEFAULT-GRACE ( -- )
   DEFAULT-GRACE-MS HTTP-TEST:STOP-GRACE! ;


\ Never answers: the worker that takes this request is still inside the handler
\ when the stop comes, parked in an AIO wait as a worker serving a slow peer
\ is, which is the one thing a cooperative stop cannot wait out.
: PARK ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 0 OLD-REQUEST !
   1 PARKED !
   PARK-MS >MS AIO:TIMEOUT AIO:AWAIT
   MATCH AIO:outcome
      ready OF drop ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;


\ A semaphore wait, which holds no AIO record, until the case lets it answer.
: GATED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 PARKED !
   GATE TASK:WAIT-SEM
   answer 200 HTTP:STATUS! ;


: TRACE-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" trace" HTTP:WORKER-SLOT TRACE$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: TRACE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   MARK-REQUEST MARK
   answer 200 HTTP:STATUS!
   answer [: TRACE-BODY ;] HTTP:JSON! ;


: INSTALL-HOOKS ( -- )
   [: START-1 ;] HTTP:ON-WORKER-START
   [: START-2 ;] HTTP:ON-WORKER-START
   [: EXIT-1 ;] HTTP:ON-WORKER-EXIT
   [: EXIT-2 ;] HTTP:ON-WORKER-EXIT ;


: ADD-START-HOOK ( -- )
   [: START-1 ;] HTTP:ON-WORKER-START ;


: ADD-ERROR-HOOK ( -- )
   [: JSON-ERROR ;] HTTP:ON-ERROR ;


: INSTALL-ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /api/trace" [: TRACE ;] HTTP:ROUTE
   s" GET" s" /api/ping" [: PING ;] HTTP:ROUTE
   s" GET" s" /api/twice" [: TWICE ;] HTTP:ROUTE
   s" GET" s" /api/unauthorized" [: UNAUTHORIZED ;] HTTP:ROUTE
   s" GET" s" /api/unregistered" [: UNREGISTERED ;] HTTP:ROUTE
   s" GET" s" /api/unavailable" [: UNAVAILABLE ;] HTTP:ROUTE
   s" GET" s" /api/items/{id}" [: ITEM ;] HTTP:ROUTE
   s" GET" s" /api/params" [: PARAMS ;] HTTP:ROUTE
   s" GET" s" /api/version" [: ASKED-VERSION ;] HTTP:ROUTE
   s" POST" s" /api/echo" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /api/chat" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /api/mcp" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /api/uploads" 8 [: ECHO ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/tiny" 3 [: ECHO ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/empty" 0 [: ECHO ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/admit" [: ADMIT ;] HTTP:ROUTE
   s" GET" s" /api/cookie" [: COOKIE ;] HTTP:ROUTE
   s" POST" s" /api/swallow" 3 [: SWALLOW ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/body-probe" [: BODY-PROBE ;] HTTP:ROUTE
   s" POST" s" /api/late-read" [: LATE-READ ;] HTTP:ROUTE
   s" POST" s" /api/large-echo" [: LARGE-ECHO ;] HTTP:ROUTE
   s" GET" s" /api/serving-keep" [: SERVING-KEEP ;] HTTP:ROUTE
   s" GET" s" /api/serving-check" [: SERVING-CHECK ;] HTTP:ROUTE
   s" GET" s" /api/current-id" [: CURRENT-ID ;] HTTP:ROUTE
   s" GET" s" /api/boom" [: BOOM ;] HTTP:ROUTE
   s" GET" s" /api/boom-json" [: BOOM-JSON ;] HTTP:ROUTE
   s" POST" s" /api/answer" [: ANSWER-TEXT ;] HTTP:ROUTE
   s" GET" s" /api/big-json" [: BIG-JSON ;] HTTP:ROUTE
   s" GET" s" /api/huge-json" [: HUGE-JSON ;] HTTP:ROUTE
   s" GET" s" /api/many-headers" [: MANY-HEADERS ;] HTTP:ROUTE
   s" GET" s" /api/park" [: PARK ;] HTTP:ROUTE
   s" GET" s" /api/gate" [: GATED ;] HTTP:ROUTE ;


: UNDER-ROOT ( str -- n ) {: name:str :}
   ROOT$ name PATH-BUF FS:JOIN-PATH ;


: INDEX-TEXT$ ( -- str )
   S\" <!doctype html><title>http-test</title>\n" ;


: ASSET-TEXT$ ( -- str )
   S\" export const build = 1;\n" ;


: MAKE-STATIC ( -- )
   s" http-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir ROOT-BUF SPAN:COPY
   dir STR:LEN ROOT-U !
   s" index.html" UNDER-ROOT {: indexlen:n :}
   PATH-BUF indexlen >str INDEX-TEXT$ FS:WRITE-ALL
   s" _app" UNDER-ROOT {: applen:n :}
   PATH-BUF applen >str FS:MAKE-DIR
   s" _app/immutable" UNDER-ROOT {: immutablelen:n :}
   PATH-BUF immutablelen >str FS:MAKE-DIR
   s" _app/immutable/app.js" UNDER-ROOT {: assetlen:n :}
   PATH-BUF assetlen >str ASSET-TEXT$ FS:WRITE-ALL ;


: DROP-CURL-STATUS ( CURL:status -- )
   MATCH CURL:status
      ok OF ENDOF
      failed OF drop ENDOF
   ;MATCH ;


: OPEN-HANDLE ( -- CURL:handle )
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop CURL:EMPTY-HANDLE ENDOF
   ;MATCH ;


: URL-FOR ( str -- str ) {: path:str :}
   SB-RESET
   s" http://127.0.0.1:" SB-APPEND
   HTTP:PORT FMT:SB-U
   path SB-APPEND
   SB$ ;


28 constant CURLE-TIMED-OUT             \ CURLE_OPERATION_TIMEDOUT


\ libcurl answers 28 only when a wall-clock limit expired; these handles set
\ none, so it is the default 300 s connect timeout, met by a starved or stopped
\ process. A deadline is no assertion result: the wait names itself on stdout
\ and throws E-PROC-TIMEOUT.
: TAKE-INTO ( CURL:handle n ^VEC:vector<u8> -- n n )
   {: subject:CURL:handle cap:n into:^ :}
   subject cap >LEN into CURL:PERFORM
   MATCH CURL:fetch-result
      response OF {: status:CURL:http-status got:len :}
         status CURL:HTTP-STATUS>N got LEN>N ENDOF
      truncated OF drop drop -1 0 ENDOF
      failed OF {: rc:CURL:code :}
         SB-RESET
         s" http-test: libcurl code " SB-APPEND
         rc CURL:CODE>N FMT:SB-U
         S\" \n" SB-APPEND
         FD:STDERR FD>N SB$ write drop
         rc CURL:CODE>N CURLE-TIMED-OUT = if
            s" http-test TAKE-RESPONSE" TEST-WAIT:EXPIRED
         then
         -2 0 ENDOF
   ;MATCH ;


\ RES holds the whole body, or nothing when the status is negative.
: TAKE-RESPONSE ( CURL:handle -- n )
   RES @ 0 VEC:RESIZE
   RES-CAP RES @ TAKE-INTO drop {: status:n :}
   status 0 < if RES @ 0 VEC:RESIZE then
   status ;


: FETCH ( str str -- n ) {: method:str path:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject path URL-FOR CURL:URL! DROP-CURL-STATUS
   subject method STR:DATA method STR:LEN CURL:METHOD!
   DROP-CURL-STATUS
   subject TAKE-RESPONSE {: status:n :}
   subject CURL:CLEANUP
   status ;


: FETCH-IF-NONE-MATCH ( str str -- n )
   {: path:str etag:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject path URL-FOR CURL:URL! DROP-CURL-STATUS
   SB-RESET
   s" If-None-Match: " SB-APPEND
   etag SB-APPEND
   subject SB$ CURL:HEADER+ DROP-CURL-STATUS
   subject TAKE-RESPONSE {: status:n :}
   subject CURL:CLEANUP
   status ;


: POST-JSON ( str str -- n ) {: body:str path:str :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject path URL-FOR CURL:URL! DROP-CURL-STATUS
   subject s" Content-Type: application/json" CURL:HEADER+ DROP-CURL-STATUS
   subject body CURL:BODY! DROP-CURL-STATUS
   subject TAKE-RESPONSE {: status:n :}
   subject CURL:CLEANUP
   status ;


: RAW-OPEN ( -- TCP4:connection )
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop -1 TCP4:>CONNECTION ENDOF
   ;MATCH ;


\ A rejected request may be answered and the connection closed before the whole
\ request has been sent, so a short write is part of the case, not a failure.
: RAW-SEND ( TCP4:connection str -- )
   {: conn:TCP4:connection bytes:str :}
   conn bytes TCP4:WRITE DROP-TCP-STATUS ;


\ RES's room past COUNT n, up to RES-CAP, for one read; COUNT is RES-CAP
\ until the reader sets it back.
: RES-ROOM ( n -- str ) {: old:n :}
   RES @ RES-CAP VEC:ENSURE
   old RES-FROM ;


: RAW-READ-STEP ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   RES @ VEC:COUNT {: old:n :}
   conn old RES-ROOM str> TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N true ENDOF
      closed OF drop 0 false ENDOF
      failed OF drop 0 false ENDOF
   ;MATCH {: got:n more:bool :}
   RES @ old got + VEC:RESIZE
   more ;


\ Reads until the server closes the connection, which the idle deadline
\ guarantees even when the server would have kept it alive.
: RAW-DRAIN ( TCP4:connection -- ) {: conn:TCP4:connection :}
   RES @ 0 VEC:RESIZE
   begin
      RES @ VEC:COUNT RES-CAP >= if exit then
      conn RAW-READ-STEP 0= if exit then
   again ;


: RAW-EXCHANGE ( str -- ) {: bytes:str :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn bytes RAW-SEND
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS ;


1000000 constant NS-PER-MS


: RAW-AWAIT ( TCP4:connection -- )
   [: dup TCP4:READABLE?
      MATCH TCP4:ready-result
         ready OF true ENDOF
         idle OF false ENDOF
         failed OF drop true ENDOF
      ;MATCH ;] TEST-WAIT:POLL
   drop ;


: RAW-COLLECT ( TCP4:connection str -- bool )
   {: conn:TCP4:connection want:str :}
   RES @ 0 VEC:RESIZE
   begin
      RES$ want STR:CONTAINS? if true exit then
      RES @ VEC:COUNT RES-CAP >= if false exit then
      conn RAW-AWAIT
      conn RAW-READ-STEP 0= if RES$ want STR:CONTAINS? exit then
   again ;


: RAW-ASK ( str str -- bool ) {: bytes:str want:str :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn bytes RAW-SEND
   conn want RAW-COLLECT
   conn TCP4:CLOSE DROP-TCP-STATUS ;


: REQ-RESET ( -- )
   0 REQ-U ! ;


: REQ+ ( str -- ) {: bytes:str :}
   bytes REQ-BUF REQ-U @ SPAN:SKIP SPAN:COPY
   REQ-U @ bytes STR:LEN + REQ-U ! ;


: REQ-FILL ( n n -- ) {: byte:n count:n :}
   REQ-U @ count + REQ-CAP > if E-BOOM throw then
   count 0 ?do byte REQ-BUF REQ-U @ i + SPAN:U8! loop
   REQ-U @ count + REQ-U ! ;


: RAW-ONE ( str -- )
   REQ-RESET REQ+ REQ$ RAW-EXCHANGE ;


$32 constant SPLIT-MS             \ long enough for the worker to read the first write


\ The pause makes the server read the request in two fills.
: RAW-SPLIT ( str n -- )
   {: bytes:str cut:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn bytes STR:DATA cut >str RAW-SEND
   SPLIT-MS >MS TASK:SLEEP
   conn bytes STR:DATA cut + bytes STR:LEN cut - >str RAW-SEND
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS ;


: BEGINS? ( str -- bool ) {: want:str :}
   RES$ want STR:STARTS-WITH? ;


: HAS? ( str -- bool ) {: want:str :}
   RES$ want STR:CONTAINS? ;


: RESPONSES ( -- n )
   0
   RES @ VEC:COUNT 0 ?do
      i RES-FROM s" HTTP/1.1 " STR:STARTS-WITH? if 1+ then
   loop ;


: TAKE-ETAG ( -- )
   0 ETAG-U !
   RES$ s" ETag: " STR:FIND-SUB
   MATCH option
      some OF {: at:idx :} at IDX>N 6 + ENDOF
      none OF -1 ENDOF
   ;MATCH {: start:n :}
   start 0 < if exit then
   start RES-FROM s\" \r" STR:FIND-SUB
   MATCH option
      some OF {: stop:idx :} stop IDX>N ENDOF
      none OF 0 ENDOF
   ;MATCH {: len:n :}
   start RES-FROM STR:DATA len >str ETAG-BUF SPAN:COPY
   len ETAG-U ! ;


: SCRIPT$ ( -- str )
   SCRIPT-BUF SCRIPT-U @ SPAN:TAKE SPAN:$ ;


: SCRIPT+ ( str -- ) {: bytes:str :}
   bytes SCRIPT-BUF SCRIPT-U @ SPAN:SKIP SPAN:COPY
   SCRIPT-U @ bytes STR:LEN + SCRIPT-U ! ;


: SCRIPT+C ( n -- ) {: byte:n :}
   byte SCRIPT-BUF SCRIPT-U @ SPAN:U8!
   SCRIPT-U @ 1+ SCRIPT-U ! ;


: BLANK-LINE$ ( -- str )
   S\" \r\n\r\n" ;


: LENGTH-NAME$ ( -- str )
   s" Content-Length: " ;


: RES-SLICE ( n n -- str ) {: from:n to:n :}
   from RES-FROM STR:DATA to from - >str ;


\ Where the head line at `at` ends: its CR LF, or `to`.
: LINE-END ( n n -- n ) {: at:n to:n :}
   at RES-FROM S\" \r\n" STR:FIND-SUB
   MATCH option
      some OF {: off:idx :} off IDX>N at + to min ENDOF
      none OF to ENDOF
   ;MATCH ;


: COUNTS-BODY? ( str n -- bool ) {: line:str body:n :}
   line LENGTH-NAME$ STR:STARTS-WITH? 0= if false exit then
   LENGTH-NAME$ STR:LEN {: name:n :}
   line STR:DATA name + line STR:LEN name - >str
   body FMT:INT$ STR:= ;


: ID-NAME$ ( -- str )
   s" Request-Id: " ;


: NAMES-ID? ( str -- bool ) {: line:str :}
   line ID-NAME$ STR:STARTS-WITH? 0= if false exit then
   line STR:LEN ID-NAME$ STR:LEN > ;


\ A length equal to the body's is written <body> and a named request id <id>,
\ so no request id or its length reaches the transcript.
: LINE+ ( str n -- ) {: line:str body:n :}
   line body COUNTS-BODY? if
      LENGTH-NAME$ SCRIPT+ s" <body>" SCRIPT+
   else line NAMES-ID? if
      ID-NAME$ SCRIPT+ s" <id>" SCRIPT+
   else
      line SCRIPT+
   then then
   LF SCRIPT+C ;


: HEAD+ ( n n n -- ) {: from:n to:n body:n :}
   from
   begin
      {: at:n :}
      at to LINE-END {: end:n :}
      at end RES-SLICE body LINE+
      end to >= if exit then
      end 2 +
   again ;


: HEAD-START ( n -- n ) {: at:n :}
   at RES-FROM s" HTTP/1.1 " STR:FIND-SUB
   MATCH option
      some OF {: off:idx :} off IDX>N at + ENDOF
      none OF -1 ENDOF
   ;MATCH ;


: HEAD-END ( n -- n ) {: start:n :}
   start RES-FROM BLANK-LINE$ STR:FIND-SUB
   MATCH option
      some OF {: off:idx :} off IDX>N start + ENDOF
      none OF RES @ VEC:COUNT ENDOF
   ;MATCH ;


\ The bytes after the head ending at `stop`, up to the next
\ head or the end of what was read.
: BODY-LEN ( n -- n ) {: stop:n :}
   RES @ VEC:COUNT {: count:n :}
   stop BLANK-LINE$ STR:LEN + count min {: from:n :}
   from HEAD-START {: next:n :}
   next 0 < if count from - exit then
   next from - ;


\ The case's name, then the status line and headers of every response the last
\ raw exchange read, each followed by a blank line.
: TRANSCRIBE ( str -- ) {: name:str :}
   s" == " SCRIPT+ name SCRIPT+ LF SCRIPT+C
   0
   begin
      {: at:n :}
      at HEAD-START {: start:n :}
      start 0 < if exit then
      start HEAD-END {: stop:n :}
      start stop stop BODY-LEN HEAD+
      LF SCRIPT+C
      stop
   again ;


: WANT$ ( -- str )
   WANT-BUF WANT-U @ SPAN:TAKE SPAN:$ ;


: W ( str -- ) {: bytes:str :}
   bytes WANT-BUF WANT-U @ SPAN:SKIP SPAN:COPY
   WANT-U @ bytes STR:LEN + WANT-U !
   LF WANT-BUF WANT-U @ SPAN:U8!
   WANT-U @ 1+ WANT-U ! ;


: WANT-TRANSCRIPT ( -- )
   0 WANT-U !
   s" == json-route" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == json-twice" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == not-found" W
   s" HTTP/1.1 404 Not Found" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == not-allowed" W
   s" HTTP/1.1 405 Method Not Allowed" W
   s" Allow: GET" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == handler-fault" W
   s" HTTP/1.1 500 Internal Server Error" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == static-file" W
   s" HTTP/1.1 200 OK" W
   S\" ETag: \q959b733170daf59207c197e3a71d6fb20063009d923b1206cdf7bcb70075f561\q" W
   s" Cache-Control: no-cache" W
   s" Content-Type: text/html; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == static-not-modified" W
   s" HTTP/1.1 304 Not Modified" W
   S\" ETag: \q959b733170daf59207c197e3a71d6fb20063009d923b1206cdf7bcb70075f561\q" W
   s" Cache-Control: no-cache" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" " W
   s" == static-asset" W
   s" HTTP/1.1 200 OK" W
   S\" ETag: \qc813d0130320a76737eae33cecb7b0ed2053504fa4139c74e8f9536439fa57a3\q" W
   s" Cache-Control: no-cache" W
   s" Content-Type: text/javascript; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == bad-request" W
   s" HTTP/1.1 400 Bad Request" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == headers-too-large" W
   s" HTTP/1.1 431 Request Header Fields Too Large" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == body-too-large" W
   s" HTTP/1.1 413 Content Too Large" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == not-implemented" W
   s" HTTP/1.1 501 Not Implemented" W
   s" Content-Type: text/plain; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == chunked" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == keep-alive" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: keep-alive" W
   s" Keep-Alive: timeout=0" W
   s" Content-Length: <body>" W
   s" " W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == split-head-1" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == split-head-2" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == split-head-3" W
   s" HTTP/1.1 200 OK" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == policy-asset" W
   s" HTTP/1.1 200 OK" W
   S\" ETag: \qc813d0130320a76737eae33cecb7b0ed2053504fa4139c74e8f9536439fa57a3\q" W
   s" Cache-Control: public, max-age=31536000, immutable" W
   s" Content-Type: text/javascript; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == policy-client-route" W
   s" HTTP/1.1 200 OK" W
   S\" ETag: \q959b733170daf59207c197e3a71d6fb20063009d923b1206cdf7bcb70075f561\q" W
   s" Cache-Control: no-cache" W
   s" Content-Type: text/html; charset=utf-8" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == policy-not-found" W
   s" HTTP/1.1 404 Not Found" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == policy-bad-request" W
   s" HTTP/1.1 400 Bad Request" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W
   s" == policy-handler-fault" W
   s" HTTP/1.1 500 Internal Server Error" W
   s" Content-Type: application/json" W
   s" Request-Id: <id>" W
   s" Connection: close" W
   s" Content-Length: <body>" W
   s" " W ;


: WRITE-TRANSCRIPT ( -- )
   s" build" FS:MAKE-DIRS
   s" build/http-transcript.txt" SCRIPT$ FS:WRITE-ALL ;


\ The artifact as another reader will find it: read back from its file and
\ compared whole with the transcript this file expects.
: TRANSCRIPT-CASE ( -- )
   WRITE-TRANSCRIPT
   s" build/http-transcript.txt" BACK-BUF SPAN:$ str> FS:READ-ALL
   {: got:n :}
   WANT-TRANSCRIPT
   BACK-BUF got SPAN:TAKE SPAN:$ WANT$ T$= ;


\ A server reports each fault on fd 2 under the id its client is given. For one
\ server fd 2 is a file, read back while it runs or after the stop.
\ ERR-LINE fits E-BOOM's fault line; ERR-CAP the most lines a case reads back.
E-BOOM ERROR:TEXT$ STR:LEN $80 + constant ERR-LINE
$10 ERR-LINE * constant ERR-CAP

variable ERR-PATH-U
variable ERR-U
create ERR-PATH-BUF PATH-CAP allot
ERR-CAP SPAN-BUFFER: ERR-BUF


: ERR-PATH$ ( -- str )
   ERR-PATH-BUF ERR-PATH-U @ >str ;


: ERR$ ( -- str )
   ERR-BUF ERR-U @ SPAN:TAKE SPAN:$ ;


: ERR-PATH-MAKE ( -- )
   s" http-stderr" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" ERR-PATH-BUF FS:JOIN-PATH ERR-PATH-U ! ;


: READ-STDERR ( -- )
   ERR-PATH$ ERR-BUF SPAN:$ str> FS:READ-ALL ERR-U ! ;


: JSON-CASES ( -- )
   s" GET" s" /api/ping" FETCH 200 T=
   RES$ S\" {\qservice\q:\qhttp-test\q}" T$=
   S\" {\qtext\q:\qa\\\qb\q}" s" /api/answer" POST-JSON 200 T=
   RES$ S\" {\qtext\q:\qa\\\qb\q}" T$=
   S\" {\qother\q:1}" s" /api/answer" POST-JSON 400 T=
   s" bad_json: " HAS? TTRUE
   s" not json at all" s" /api/answer" POST-JSON 500 T=
   s" internal: " HAS? TTRUE
   s" GET" s" /api/items/a%20b?tier=top" FETCH 200 T=
   S\" \qid\q:\qa b\q" HAS? TTRUE
   S\" \qquery\q:\qtier=top\q" HAS? TTRUE
   S\" \qhost\q:\q127.0.0.1:" HAS? TTRUE
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" json-route" TRANSCRIBE
   s" GET" s" /api/twice" FETCH 200 T=
   RES$ S\" {\qservice\q:\qhttp-test\q}" T$=
   s\" GET /api/twice HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" json-twice" TRANSCRIBE ;


\ The first of two pairs named session answers, decoded; a pair with no "="
\ answers its empty value.
: PARAM-CASES ( -- )
   s" GET" s" /api/params?a=1&session=4f2c%2Dx+y&b&session=2" FETCH 200 T=
   RES$ s" session=[4f2c-x y] true, b=[] true, missing=[] false" T$=
   PARAM-VEC @ VEC:DELETE  NULL-PTR PARAM-VEC ! ;


\ The first cookie of the asked name answers, as sent; a pair with no "=" is
\ skipped, and a request with two Cookie headers carries none.
: COOKIE-CASE ( -- )
   s" among others" T-LABEL
   s\" GET /api/cookie?b HTTP/1.1\r\nHost: x\r\nCookie: a=1; bb=2; b=3\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 " BEGINS? TTRUE  RES$ s\" \r\n\r\n3" STR:ENDS-WITH? TTRUE
   s" not sent" T-LABEL
   s\" GET /api/cookie?x HTTP/1.1\r\nHost: x\r\nCookie: a=1; b=3\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 404 " BEGINS? TTRUE
   s" no Cookie" T-LABEL
   s\" GET /api/cookie?b HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 404 " BEGINS? TTRUE
   s" two Cookies" T-LABEL
   s\" GET /api/cookie?b HTTP/1.1\r\nHost: x\r\nCookie: b=1\r\nCookie: b=2\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 404 " BEGINS? TTRUE
   s" empty value" T-LABEL
   s\" GET /api/cookie?b HTTP/1.1\r\nHost: x\r\nCookie: a=1; b=\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 " BEGINS? TTRUE  s\" Content-Length: 0\r\n" HAS? TTRUE
   s" no =" T-LABEL
   s\" GET /api/cookie?b HTTP/1.1\r\nHost: x\r\nCookie: b; b=4\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 " BEGINS? TTRUE  RES$ s\" \r\n\r\n4" STR:ENDS-WITH? TTRUE
   T-LABEL-CLEAR ;


\ The default error answer is one line of text naming the code, the message and
\ the request id the fault is reported under.
: REJECTION-CASES ( -- )
   s" GET" s" /api/nothing" FETCH 404 T=
   s" not_found: no route answers this path (request r0-" BEGINS? TTRUE
   s" DELETE" s" /api/items/7" FETCH 405 T=
   s" method_not_allowed: " BEGINS? TTRUE
   s\" GET /api/nothing HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" not-found" TRANSCRIBE
   s\" DELETE /api/items/7 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" Allow: GET" HAS? TTRUE
   s" not-allowed" TRANSCRIBE ;


: REASON-CASES ( -- )
   s\" GET /api/unauthorized HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" HTTP/1.1 401 Unauthorized\r\n" BEGINS? TTRUE
   s\" GET /api/unregistered HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" HTTP/1.1 299 \r\n" BEGINS? TTRUE ;


\ An error answer replaces the body and the Content-* headers that describe
\ it, and keeps every other header the handler wrote.
: ERROR-HEADER-CASE ( -- )
   s\" GET /api/unavailable HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 503 " BEGINS? TTRUE
   RES$ s" Content-Type: " STR:COUNT-SUB 1 T=
   s\" Content-Type: text/plain; charset=utf-8\r\n" HAS? TTRUE
   s\" X-Kept: yes\r\n" HAS? TTRUE ;


\ A handler that throws is answered 500 and its worker - the only one this
\ server has - answers the next request whole.
: FAULT-CASE ( -- )
   0 BOOM-HITS !
   s" GET" s" /api/boom" FETCH 500 T=
   s" internal: the handler did not finish this request (request r0-" BEGINS? TTRUE
   BOOM-HITS @ 1 T=
   s" GET" s" /api/ping" FETCH 200 T=
   0 BOOM-HITS !
   s" GET" s" /api/boom-json" FETCH 500 T=
   s" internal: " BEGINS? TTRUE
   BOOM-HITS @ 1 T=
   s" GET" s" /api/ping" FETCH 200 T=
   RES$ S\" {\qservice\q:\qhttp-test\q}" T$=
   s\" GET /api/boom HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" handler-fault" TRANSCRIBE ;


\ A JSON body past 1 MiB arrives whole, and the worker answers the next
\ request from a cleared writer.
: BIG-ANSWER? ( str -- bool ) {: bytes:str :}
   bytes STR:LEN BIG-ANSWER-BYTES <> if false exit then
   bytes STR:DATA 8 >str S\" {\qbig\q:\q" STR:= 0= if false exit then
   bytes STR:DATA bytes STR:LEN + 2 - 2 >str S\" \q}" STR:=
   0= if false exit then
   bytes STR:DATA 8 + BIG-VALUE-BYTES >str
   BIG-VALUE BIG-VALUE-BYTES >str STR:= ;


: BIG-JSON-CASE ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: body:^ :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" /api/big-json" URL-FOR CURL:URL! DROP-CURL-STATUS
   subject BIG-RES-CAP body TAKE-INTO drop {: status:n :}
   subject CURL:CLEANUP
   status 200 T=
   body VEC:BYTES BIG-ANSWER? TTRUE
   body VEC:DELETE
   s" GET" s" /api/ping" FETCH 200 T=
   RES$ S\" {\qservice\q:\qhttp-test\q}" T$= ;


\ Off on Windows: it reads the resident set through /bin/ps.
HB-TARGET-WINDOWS? 0= [if]
\ This process's resident set in KiB, as ps reports it on macOS and Linux;
\ ru_maxrss is a peak and never shows memory given back.
: PS-RSS ( CMD:command -- n CMD:command )
   s" -o" CMD:ARG+  s" rss=" CMD:ARG+
   s" -p" CMD:ARG+  getpid FMT:INT$ CMD:ARG+
   s" /bin/ps" PROCESS:WAIT-FOREVER 1 CMD:RUN
   CMD:OUT$ STR:TRIM STR:>NUMBER? MATCH option
      none OF E-PROC-OUTPUT throw ENDOF
      some OF ENDOF
   ;MATCH swap ;


\ A 64 MiB answer leaves the resident set where it was once its request has
\ ended; the one worker serves the ping after that request.
: HUGE-JSON-CASE ( -- )
   HUGE-VALUE-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 HUGE-VALUE !
   0 HUGE-VALUE @ SPAN:$ STR:DATA {: value:^ :}
   HUGE-VALUE-BYTES 0 ?do FILL-BYTE value i + c! loop
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: body:^ :}
   [: PS-RSS ;] CMD:WITH-COMMAND {: before:n :}
   OPEN-HANDLE {: subject:CURL:handle :}
   subject s" /api/huge-json" URL-FOR CURL:URL! DROP-CURL-STATUS
   subject HUGE-RES-CAP body TAKE-INTO {: status:n got:n :}
   subject CURL:CLEANUP
   body VEC:DELETE
   s" GET" s" /api/ping" FETCH 200 T=
   [: PS-RSS ;] CMD:WITH-COMMAND {: after:n :}
   0 HUGE-VALUE @ MEM:FREE-SPAN
   status 200 T=
   got HUGE-ANSWER-BYTES T=
   after before - RSS-SLACK-KIB < TTRUE ;
[then]
HB-TARGET-WINDOWS? [if]
: HUGE-JSON-CASE ( -- ) ;
[then]


\ Response header lines past 2 KiB, and a head past 4 KiB, are sent whole,
\ before the body.
: MANY-HEADERS-CASE ( -- )
   s\" GET /api/many-headers HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   RES @ VEC:COUNT FILL-HEADERS FILL-HEADER-BYTES * > TTRUE
   S\" {\qservice\q:\qhttp-test\q}" HAS? TTRUE ;


\ A decoded path segment past 256 bytes reaches the handler whole.
: LONG-SEGMENT-CASE ( -- )
   REQ-RESET
   s" GET /api/items/" REQ+
   FILL-BYTE LONG-SEGMENT-BYTES REQ-FILL
   s\"  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qid\q:\q" HAS? TTRUE
   BIG-VALUE LONG-SEGMENT-BYTES >str HAS? TTRUE
   BIG-VALUE LONG-SEGMENT-BYTES 1+ >str HAS? TFALSE ;


\ The ETag a file is served with revalidates it: CURL sends it back and is
\ answered 304 with no body. With no rules installed every file is revalidated
\ and a path that names no file is the router's 404.
: STATIC-CASES ( -- )
   s\" GET /index.html HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s" Content-Type: text/html; charset=utf-8" HAS? TTRUE
   s" Cache-Control: no-cache" HAS? TTRUE
   TAKE-ETAG
   ETAG-U @ $42 T=
   s" static-file" TRANSCRIBE
   s" /index.html" ETAG$ FETCH-IF-NONE-MATCH 304 T=
   RES @ VEC:COUNT 0 T=
   REQ-RESET
   s\" GET /index.html HTTP/1.1\r\nHost: x\r\nIf-None-Match: " REQ+
   ETAG$ REQ+
   s\" \r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   s" static-not-modified" TRANSCRIBE
   s" GET" s" /_app/immutable/app.js" FETCH 200 T=
   RES$ ASSET-TEXT$ T$=
   s\" GET /_app/immutable/app.js HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" static-asset" TRANSCRIBE
   s" GET" s" /items/42" FETCH 404 T=
   s\" GET /_app/../index.html HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 400" BEGINS? TTRUE
   s" bad_path: " HAS? TTRUE ;


: MALFORMED-CASE ( -- )
   s\" GET\r\nHost: x\r\n\r\n" RAW-ONE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" bad_request: " HAS? TTRUE
   s" bad-request" TRANSCRIBE ;


: CONTROL-VALUE-CASE ( -- )
   s\" GET / HTTP/1.1\r\nHost: x\r\nX-Probe: a\nb\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" bad_request: " HAS? TTRUE
   s\" GET / HTTP/1.1\r\nHost: x\r\nX-Probe: a\rb\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" bad_request: " HAS? TTRUE
   s\" GET / HTTP/1.1\r\nHost: x\r\nX-Probe: a\zb\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" bad_request: " HAS? TTRUE ;


: HOST-REJECTED ( -- )
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" bad_request: " HAS? TTRUE ;


: HOST-SERVED ( -- )
   s" HTTP/1.1 200 OK" BEGINS? TTRUE ;


\ RFC 9112 3.2: an HTTP/1.1 request without exactly one Host is rejected before
\ any handler runs, while an HTTP/1.0 one may carry none.
: HOST-CASE ( -- )
   s\" GET /api/ping HTTP/1.1\r\nConnection: close\r\n\r\n" RAW-ONE
   s" no Host" T-LABEL HOST-REJECTED
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" two Hosts" T-LABEL HOST-REJECTED
   s\" GET /api/ping HTTP/1.0\r\n\r\n" RAW-ONE
   s" HTTP/1.0 without Host" T-LABEL HOST-SERVED
   T-LABEL-CLEAR ;


1000 constant PROPERTY-CASES
TYPED-VARIABLE PROPERTY-RUN PROP:config
variable GROUP-SUM
variable FIELD-AT
variable OCTET-SUM
variable OCTET-AT
variable V6-COUNT
variable V6-GAP
variable V6-TARGET

\ Rarely true, so most parts are well formed.
: ODD? ( -- bool )
   16 PROP:RND% 15 = ;

: PICK+ ( str -- )
   {: s:str :}
   s STR:DATA s STR:LEN PROP:RND% + c@ PROP:BUF-C+ ;

: HEX+ ( n -- )
   {: d:n :}
   d 10 < if d [char] 0 + PROP:BUF-C+ exit then
   2 PROP:RND% 0= if [char] a else [char] A then d + 10 - PROP:BUF-C+ ;

: HEX-DIGIT+ ( -- )
   16 PROP:RND% HEX+ ;

: MORE-HEX+ ( n n n -- )
   {: done:n most:n odds:n :}
   done begin dup most <  odds PROP:MORE?  and while
      HEX-DIGIT+ 1+
   repeat drop ;

: DECIMAL+ ( n -- )
   {: u:n :}
   u 9 > if u 10 / RECURSE then
   u 10 mod PROP:DIGIT+ ;

: BLANK+ ( -- )
   s\"  \t" PICK+ ;

: BAD-BYTE+ ( -- )
   2 PROP:RND% 0= if s\"  \"<>@/?#[]\\^`{|}\t%" PICK+ exit then
   2 PROP:RND% 0= if $7F else $C3 then PROP:BUF-C+ ;

: H16+ ( -- )
   ODD? if 2 PROP:RND% 0= if exit then 5 else 4 PROP:RND% 1+ then
   0 ?do HEX-DIGIT+ loop ;

: OCTET+ ( -- )
   4 PROP:RND% 3 = if
      4 PROP:RND% {: odd:n :}
      odd 0 = if s" 256" PROP:BUF+ then
      odd 1 = if s" 04" PROP:BUF+ then
      odd 2 = if s" 1000" PROP:BUF+ then
      exit
   then
   256 PROP:RND% DECIMAL+ ;

: QUAD+ ( -- )
   OCTET+
   ODD? if 2 PROP:RND% 0= if 2 else 4 then else 3 then
   0 ?do [char] . PROP:BUF-C+ OCTET+ loop ;

: COLON+ ( -- )
   ODD? if 2 PROP:RND% 0= if s" ::" else s" :::" then PROP:BUF+ exit then
   [char] : PROP:BUF-C+ ;

: V6-GROUP+ ( -- )
   V6-COUNT @ V6-GAP @ = if s" ::" PROP:BUF+ else V6-COUNT @ 0 > if COLON+ then then
   H16+
   V6-COUNT @ 1+ V6-COUNT ! ;

\ Groups gather toward the drawn count and run past it about one time in four.
: V6-MORE? ( -- bool )
   16 PROP:RND% {: r:n :}
   r 0= if false exit then
   V6-COUNT @ V6-TARGET @ <  r 5 <  or ;

\ Eight groups, or at most seven around a "::"; every bare count and half the
\ elided ones aim at that limit or one past it, a dotted quad standing for two.
: IPV6+ ( -- )
   2 PROP:RND% 0<> {: elided:bool :}
   4 PROP:RND% 0<> {: quad:bool :}
   elided if 2 PROP:RND% 0= if 7 2 PROP:RND% + else 8 PROP:RND% then
   else 8 2 PROP:RND% + then
   quad if 2 - 0 max then  V6-TARGET !
   elided if V6-TARGET @ 1+ PROP:RND% else -1 then V6-GAP !
   0 V6-COUNT !
   begin V6-MORE? while V6-GROUP+ repeat
   V6-GAP @ V6-COUNT @ >= if s" ::" PROP:BUF+ then
   quad if
      V6-COUNT @ 0 >  V6-GAP @ V6-COUNT @ <  and if [char] : PROP:BUF-C+ then
      QUAD+
   then ;

: FUTURE-BYTE+ ( -- )
   ODD? if BAD-BYTE+ exit then
   s" aZ09-._~!$&'()*+,;=:" PICK+ ;

: FUTURE+ ( -- )
   s" vV" PICK+
   ODD? 0= if HEX-DIGIT+  1 3 3 MORE-HEX+ then
   ODD? 0= if [char] . PROP:BUF-C+ then
   ODD? 0= if FUTURE-BYTE+ then
   begin 4 PROP:MORE? while FUTURE-BYTE+ repeat ;

: ESCAPE+ ( -- )
   [char] % PROP:BUF-C+
   ODD? if 2 PROP:RND% 0= if HEX-DIGIT+ else s" g0" PROP:BUF+ then exit then
   HEX-DIGIT+ HEX-DIGIT+ ;

: NAME-BYTE+ ( -- )
   ODD? if BAD-BYTE+ exit then
   8 PROP:RND% {: kind:n :}
   kind 4 < if s" abcxyzABCXYZ0189" PICK+ exit then
   kind 4 = if s" -._~" PICK+ exit then
   kind 5 = if s" !$&'()*+,;=" PICK+ exit then
   kind 6 = if ESCAPE+ exit then
   [char] . PROP:BUF-C+ ;

: REG-NAME+ ( -- )
   ODD? 0= if NAME-BYTE+ then
   begin 4 PROP:MORE? while NAME-BYTE+ repeat ;

: LITERAL+ ( -- )
   [char] [ PROP:BUF-C+
   4 PROP:RND% 3 = if FUTURE+ else IPV6+ then
   ODD? 0= if [char] ] PROP:BUF-C+ then ;

: PORT+ ( -- )
   3 PROP:RND% 0= if exit then
   [char] : PROP:BUF-C+
   begin 3 PROP:MORE? while 10 PROP:RND% PROP:DIGIT+ repeat
   ODD? if [char] a PROP:BUF-C+ then ;

\ A Host value: a reg-name, a dotted quad or an IP-literal, then a port.
: HOST+ ( -- )
   ODD? if BLANK+ then
   4 PROP:RND% {: kind:n :}
   kind 2 < if REG-NAME+ then
   kind 2 = if QUAD+ then
   kind 3 = if LITERAL+ then
   PORT+
   ODD? if BLANK+ then ;

: DIGIT? ( n -- bool )
   {: c:n :}
   c [char] 0 >= c [char] 9 <= and ;

: HEXDIG? ( n -- bool )
   {: c:n :}
   c DIGIT? if true exit then
   c [char] a >= c [char] f <= and  c [char] A >= c [char] F <= and  or ;

: ONE-OF? ( n str -- bool )
   {: c:n s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ c = if true unloop exit then loop
   false ;

\ RFC 3986 2.3 and 2.2.
: UNRESERVED? ( n -- bool )
   {: c:n :}
   c DIGIT? if true exit then
   c [char] a >= c [char] z <= and  c [char] A >= c [char] Z <= and  or if true exit then
   c s" -._~" ONE-OF? ;

: SUB-DELIM? ( n -- bool )
   s" !$&'()*+,;=" ONE-OF? ;

: EVERY-BYTE? ( str [ n -- bool ] -- bool )
   {: s:str test :}
   s STR:LEN 0 ?do s STR:DATA i + c@ test execute 0= if false unloop exit then loop
   true ;

\ The offset of the first byte c, or the length when there is none.
: UPTO ( str n -- n )
   {: s:str c:n :}
   s STR:LEN 0 ?do s STR:DATA i + c@ c = if i unloop exit then loop
   s STR:LEN ;

: TAIL ( str n -- str )
   {: s:str at:n :}
   s STR:DATA at + s STR:LEN at - >str ;

: HEAD ( str n -- str )
   {: s:str k:n :}
   s STR:DATA k >str ;

\ port = *DIGIT, after a ":".
: PORT-OK? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if true exit then
   s STR:DATA c@ [char] : <> if false exit then
   s 1 TAIL [: DIGIT? ;] EVERY-BYTE? ;

\ reg-name = *( unreserved / pct-encoded / sub-delims ), and not empty.
: REG-NAME-OK? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   0 begin dup s STR:LEN < while
      {: at:n :}
      s STR:DATA at + c@ {: c:n :}
      c [char] % = if
         at 2 + s STR:LEN >= if false exit then
         s at 1+ TAIL 2 HEAD [: HEXDIG? ;] EVERY-BYTE? 0= if false exit then
         at 3 +
      else
         c UNRESERVED? c SUB-DELIM? or 0= if false exit then
         at 1+
      then
   repeat
   drop true ;

\ dec-octet: 0 to 255 in decimal, no leading zero.
: OCTET-OK? ( str -- bool )
   {: s:str :}
   s STR:LEN 1 < s STR:LEN 3 > or if false exit then
   s [: DIGIT? ;] EVERY-BYTE? 0= if false exit then
   s STR:LEN 1 > s STR:DATA c@ [char] 0 = and if false exit then
   0 s STR:LEN 0 ?do 10 * s STR:DATA i + c@ [char] 0 - + loop
   256 < ;

\ IPv4address: four dec-octets split by ".".
: QUAD-OK? ( str -- bool )
   {: s:str :}
   0 OCTET-AT !  0 OCTET-SUM !
   s STR:LEN 1+ 0 ?do
      i s STR:LEN = if true else s STR:DATA i + c@ [char] . = then if
         s OCTET-AT @ TAIL i OCTET-AT @ - HEAD OCTET-OK? 0= if false unloop exit then
         OCTET-SUM @ 1+ OCTET-SUM !
         i 1+ OCTET-AT !
      then
   loop
   OCTET-SUM @ 4 = ;

: H16-OK? ( str -- bool )
   {: s:str :}
   s STR:LEN 1 < s STR:LEN 4 > or if false exit then
   s [: HEXDIG? ;] EVERY-BYTE? ;

\ What one field of a ":"-split run stands for: one group for h16, two for a
\ dotted quad where one may stand, else -1.
: FIELD-WORTH ( str bool -- n )
   {: f:str quad:bool :}
   f H16-OK? if 1 exit then
   quad if f QUAD-OK? if 2 exit then then
   -1 ;

\ The 16-bit groups a run of fields split by ":" stands for, or -1; only its
\ last field may be a dotted quad, and only when quad is true. An empty run
\ stands for none.
: RUN-GROUPS ( str bool -- n )
   {: s:str quad:bool :}
   s STR:LEN 0= if 0 exit then
   0 FIELD-AT !  0 GROUP-SUM !
   s STR:LEN 1+ 0 ?do
      i s STR:LEN = if true else s STR:DATA i + c@ [char] : = then if
         s FIELD-AT @ TAIL i FIELD-AT @ - HEAD
         i s STR:LEN = quad and FIELD-WORTH {: worth:n :}
         worth 0 < if -1 unloop exit then
         GROUP-SUM @ worth + GROUP-SUM !
         i 1+ FIELD-AT !
      then
   loop
   GROUP-SUM @ ;

\ The offset of the first "::", or -1.
: ELISION ( str -- n )
   {: s:str :}
   s STR:LEN 1 > if
      s STR:LEN 1- 0 ?do
         s STR:DATA i + c@ [char] : =  s STR:DATA i + 1+ c@ [char] : =  and if i unloop exit then
      loop
   then
   -1 ;

\ IPv6address (RFC 3986 3.2.2): eight groups, or fewer than eight around one
\ "::"; a dotted quad only last.
: IPV6-OK? ( str -- bool )
   {: s:str :}
   s ELISION {: at:n :}
   at 0 < if s true RUN-GROUPS 8 = exit then
   s at HEAD false RUN-GROUPS {: left:n :}
   s at 2 + TAIL true RUN-GROUPS {: right:n :}
   left 0 < right 0 < or if false exit then
   left right + 8 < ;

: FUTURE-BYTE? ( n -- bool )
   {: c:n :}
   c UNRESERVED? c SUB-DELIM? or c [char] : = or ;

\ IPvFuture past its "v": 1*HEXDIG "." 1*( unreserved / sub-delims / ":" ).
: FUTURE-OK? ( str -- bool )
   {: s:str :}
   s [char] . UPTO {: k:n :}
   k 0= k s STR:LEN = or if false exit then
   s k HEAD [: HEXDIG? ;] EVERY-BYTE? 0= if false exit then
   s k 1+ TAIL {: rest:str :}
   rest STR:LEN 0= if false exit then
   rest [: FUTURE-BYTE? ;] EVERY-BYTE? ;

: LITERAL-OK? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   s STR:DATA c@ s" vV" ONE-OF? if s 1 TAIL FUTURE-OK? exit then
   s IPV6-OK? ;

: BLANK? ( n -- bool )
   s\"  \t" ONE-OF? ;

\ How many blanks the text starts with.
: BLANKS-AT ( str -- n )
   {: s:str :}
   0 begin dup s STR:LEN < if dup s STR:DATA + c@ BLANK? else false then while 1+ repeat ;

: OWS-TRIMMED ( str -- str )
   {: s:str :}
   s BLANKS-AT {: a:n :}
   s STR:LEN begin dup a > if dup 1- s STR:DATA + c@ BLANK? else false then while 1- repeat
   {: b:n :}
   s STR:DATA a + b a - >str ;

\ Host = uri-host [ ":" port ] (RFC 9110 7.2, RFC 3986 3.2.2 and 3.2.3), its
\ blanks around it aside; an IPv4address is a reg-name too.
: HOST-OK? ( str -- bool )
   OWS-TRIMMED {: s:str :}
   s STR:LEN 0 > if s STR:DATA c@ [char] [ = else false then if
      s [char] ] UPTO {: k:n :}
      k s STR:LEN = if false exit then
      s 1 TAIL k 1- HEAD LITERAL-OK? 0= if false exit then
      s k 1+ TAIL PORT-OK? exit
   then
   s [char] : UPTO {: c:n :}
   s c HEAD REG-NAME-OK? 0= if false exit then
   s c TAIL PORT-OK? ;

: HOST-VALUE-OK? ( -- bool )
   PROP:BUF-RESET  s" Host: " PROP:BUF+  HOST+
   PROP:BUF$ {: line:str :}
   line PROP:NOTE
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\n" REQ+
   line REQ+
   s\" \r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   line 6 TAIL HOST-OK? if s" HTTP/1.1 200 OK" BEGINS? exit then
   s" HTTP/1.1 400 Bad Request" BEGINS?  s" bad_request: " HAS?  and ;

: PROPERTY-RESET ( -- )
   PROPERTY-CASES PROPERTY-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED PROPERTY-RUN PROP-CONFIG:SEED ! ;

: HOST-PROPERTY ( -- )
   PROPERTY-RESET
   s" Host values" T-LABEL
   PROPERTY-RUN [: HOST-VALUE-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;


: TAIL-BYTE+ ( -- )
   s\"  \t;=x\"g+" PICK+ ;

\ No significant digit, one to three, or seven to eighteen: a size is at most
\ $FFF or past the body cap.
: SIGNIFICANT+ ( -- )
   4 PROP:RND% {: kind:n :}
   kind 2 > if exit then
   15 PROP:RND% 1+ HEX+
   kind 2 < if 1 3 3 MORE-HEX+ exit then
   6 0 do HEX-DIGIT+ loop  7 18 8 MORE-HEX+ ;

\ Leading zeros and the significant digits, then blanks, an extension or stray
\ bytes; a stray byte may come first.
: SIZE-LINE+ ( -- )
   ODD? if TAIL-BYTE+ then
   begin 4 PROP:RND% 3 = while [char] 0 PROP:BUF-C+ repeat
   SIGNIFICANT+
   begin 3 PROP:MORE? while TAIL-BYTE+ repeat ;

: HEX-VALUE ( n -- n )
   {: c:n :}
   c DIGIT? if c [char] 0 - exit then
   c 32 or [char] a - 10 + ;

\ The value hex digits spell, or -1 past a cell.
: SIZE-VALUE ( str -- n )
   {: s:str :}
   0 begin dup s STR:LEN 1- < if dup s STR:DATA + c@ [char] 0 = else false then while 1+ repeat
   {: z:n :}
   s z TAIL {: t:str :}
   t STR:LEN 16 > if -1 exit then
   t STR:LEN 16 =  t STR:DATA c@ HEX-VALUE 7 >  and if -1 exit then
   0 t STR:LEN 0 ?do 16 * t STR:DATA i + c@ HEX-VALUE + loop ;

\ A size line's size (RFC 9112 7.1 as this server reads it): 1*HEXDIG that fit
\ a cell, then spaces and tabs, then a ";" extension or nothing; else -1.
: SIZE-OF ( str -- n )
   {: s:str :}
   0 begin dup s STR:LEN < if dup s STR:DATA + c@ HEXDIG? else false then while 1+ repeat
   {: k:n :}
   k 0= if -1 exit then
   s k TAIL {: rest:str :}
   rest BLANKS-AT {: b:n :}
   b rest STR:LEN < if rest STR:DATA b + c@ [char] ; <> if -1 exit then then
   s k HEAD SIZE-VALUE ;

\ A chunked body whose first size line is drawn: its data and the last chunk
\ follow a size the cap admits.
: CHUNK-SIZE-OK? ( -- bool )
   PROP:BUF-RESET SIZE-LINE+
   PROP:BUF$ {: line:str :}
   s" size line " PROP:NOTE  line PROP:NOTE
   line SIZE-OF {: size:n :}
   REQ-RESET
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" REQ+
   line REQ+  s\" \r\n" REQ+
   size 0 >  size HTTP:BODY-CAP <=  and if FILL-BYTE size REQ-FILL  s\" \r\n0\r\n" REQ+ then
   s\" \r\n" REQ+
   REQ$ RAW-EXCHANGE
   size 0 < if s" HTTP/1.1 400 Bad Request" BEGINS?  s" bad_request: " HAS?  and exit then
   size HTTP:BODY-CAP > if s" HTTP/1.1 413" BEGINS? exit then
   s" HTTP/1.1 200 OK" BEGINS? 0= if false exit then
   SB-RESET  S\" {\qbytes\q:" SB-APPEND  size FMT:SB-U  s" }" SB-APPEND
   SB$ HAS? ;

: CHUNK-SIZE-PROPERTY ( -- )
   PROPERTY-RESET
   s" chunk-size lines" T-LABEL
   PROPERTY-RUN [: CHUNK-SIZE-OK? ;] PROP:CHECK TTRUE
   T-LABEL-CLEAR ;


: BIG-HEADER-CASE ( -- )
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nX-Big: " REQ+
   FILL-BYTE BIG-HEADER-BYTES REQ-FILL
   s\" \r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   s" HTTP/1.1 431" BEGINS? TTRUE
   s" headers_too_large: " HAS? TTRUE
   s" headers-too-large" TRANSCRIBE ;


: BIG-BODY-CASE ( -- )
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 4000000\r\n\r\n" RAW-ONE
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   s" body-too-large" TRANSCRIBE ;


\ One byte over the body limit is the request reader's own rejection: 413, and
\ the worker takes the next request on a new connection.
: OVER-BODY-CASE ( -- )
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 1048577\r\n\r\n" RAW-ONE
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE ;


\ Route selection must reject an oversized body before a named path segment
\ is decoded.
: LONG-SEGMENT-BODY-CASE ( -- )
   REQ-RESET
   s" GET /api/items/" REQ+
   FILL-BYTE 257 REQ-FILL
   s\"  HTTP/1.1\r\nHost: x\r\nContent-Length: 1048577\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE ;


\ A transfer coding other than chunked is one this server does not implement.
: CODING-CASE ( -- )
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: gzip\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 501 Not Implemented" BEGINS? TTRUE
   s" not_implemented: " HAS? TTRUE
   s" not-implemented" TRANSCRIBE ;


: CHUNKED-CASE ( -- )
   REQ-RESET
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" REQ+
   s\" 5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:11}" HAS? TTRUE
   s" chunked" TRANSCRIBE ;


\ An odd configured limit catches exact and one-past comparisons for both
\ framings. The body is read through a real TCP connection and returned through
\ a borrowed BODY$ byte, so its mapping must live through SEND. The worker
\ retires that request only after SEND returns, so the old handle is probed
\ once the next exchange has closed: this server's one worker answers that only
\ after it has finished with the first request.
: LARGE-CONTENT-CASE ( -- )
   0 LARGE-SPAN @ SPAN:$ s" /api/large-echo" POST-JSON 200 T=
   RES$ s"  " T$=
   s\" POST /api/large-echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2097154\r\n\r\n" RAW-ONE
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   [: 0 OLD-REQUEST @ HTTP:BODY$ drop ;] HTTP:E-HANDLE TTHROWSQ
   s" GET" s" /api/ping" FETCH 200 T= ;


: LARGE-CHUNK-OPEN ( -- TCP4:connection )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/large-echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" RAW-SEND
   conn ;


: LARGE-CHUNK-FIRST ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn s\" 100000\r\n" RAW-SEND
   conn 0 LARGE-SPAN @ LARGE-CHUNK SPAN:TAKE SPAN:$ RAW-SEND
   conn s\" \r\n" RAW-SEND ;


: LARGE-CHUNK-CASE ( -- )
   LARGE-CHUNK-OPEN {: conn:TCP4:connection :}
   conn LARGE-CHUNK-FIRST
   conn s\" 100001\r\n" RAW-SEND
   conn 0 LARGE-SPAN @ LARGE-CHUNK 1+ SPAN:TAKE SPAN:$ RAW-SEND
   conn s\" \r\n0\r\n\r\n" RAW-SEND
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s"  " HAS? TTRUE
   [: 0 OLD-REQUEST @ HTTP:BODY$ drop ;] HTTP:E-HANDLE TTHROWSQ
   LARGE-CHUNK-OPEN {: over:TCP4:connection :}
   over LARGE-CHUNK-FIRST
   over s\" 100002\r\n" RAW-SEND
   over RAW-DRAIN
   over TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   LARGE-CHUNK-OPEN {: whole:TCP4:connection :}
   whole s\" 200001\r\n" RAW-SEND
   whole 0 LARGE-SPAN @ SPAN:$ RAW-SEND
   whole s\" \r\n0\r\n\r\n" RAW-SEND
   whole RAW-DRAIN
   whole TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   LARGE-CHUNK-OPEN {: too-big:TCP4:connection :}
   too-big s\" 8000000\r\n" RAW-SEND
   too-big RAW-DRAIN
   too-big TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" GET" s" /api/ping" FETCH 200 T= ;


\ The last window fill can contain the first bytes of the next request. Its
\ Content-Length body ends exactly where the declared length says it does.
: LARGE-PIPELINE-CASE ( -- )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/large-echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2097153\r\n\r\n" RAW-SEND
   conn 0 LARGE-SPAN @ SPAN:$ RAW-SEND
   conn s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-SEND
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS
   RESPONSES 2 T=
   S\" {\qservice\q:\qhttp-test\q}" HAS? TTRUE
   [: 0 OLD-REQUEST @ HTTP:BODY$ drop ;] HTTP:E-HANDLE TTHROWSQ ;


\ A partial body discarded on disconnect must leave its worker ready for
\ another request.
: LARGE-RECOVERY-CASE ( -- )
   LARGE-CHUNK-OPEN {: wrong:TCP4:connection :}
   wrong LARGE-CHUNK-FIRST
   wrong s\" X\r\n" RAW-SEND
   wrong RAW-DRAIN
   wrong TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 400" BEGINS? TTRUE
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2097153\r\n\r\n" RAW-SEND
   conn 0 LARGE-SPAN @ LARGE-CHUNK SPAN:TAKE SPAN:$ RAW-SEND
   conn TCP4:CLOSE DROP-TCP-STATUS
   s" GET" s" /api/ping" FETCH 200 T= ;


: LARGE-HANDLER-FAULT-CASE ( -- )
   33 0 LARGE-SPAN @ LARGE-CAP 1- SPAN:U8!
   0 LARGE-SPAN @ SPAN:$ s" /api/large-echo" POST-JSON 500 T=
   32 0 LARGE-SPAN @ LARGE-CAP 1- SPAN:U8!
   0 LARGE-SPAN @ SPAN:$ s" /api/large-echo" POST-JSON 200 T=
   RES$ s"  " T$= ;


\ Leading JSON whitespace forces the reader to traverse a grown body, then a
\ small parsed request checks that no old bytes remain in the worker's slot.
: LARGE-READER-CASE ( -- )
   32 0 LARGE-SPAN @ SPAN:FILL
   S\" {\qtext\q:\qok\q}" {: obj:str :}
   obj 0 LARGE-SPAN @ LARGE-CAP obj STR:LEN - obj STR:LEN SPAN:SUB
   SPAN:COPY
   0 LARGE-SPAN @ SPAN:$ s" /api/answer" POST-JSON 200 T=
   RES$ S\" {\qtext\q:\qok\q}" T$=
   S\" {\qtext\q:\qsmall\q}" s" /api/answer" POST-JSON 200 T=
   RES$ S\" {\qtext\q:\qsmall\q}" T$= ;


: LARGE-HALF ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2097153\r\n\r\n" RAW-SEND
   conn 0 LARGE-SPAN @ LARGE-CHUNK SPAN:TAKE SPAN:$ RAW-SEND ;


: ECONNRESET ( -- n ) HB-TARGET-MACOS? if 54 else $68 then ;


\ A server that closes with request bytes still unread, a timed-out or stopped
\ body, is reset by the kernel. It promises no answer there, so the reset is its
\ close too.
: CLOSED-WITHIN? ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   RES @ 0 VEC:RESIZE
   conn RAW-AWAIT
   conn 0 RES-ROOM str> TCP4:TRANSFER-BYTES TCP4:READ
   RES @ 0 VEC:RESIZE
   MATCH TCP4:read-result
      data OF drop false ENDOF
      closed OF drop true ENDOF
      failed OF TCP4:ERRNO>N ECONNRESET = ENDOF
   ;MATCH ;


\ A handler that rejects from a header is answered at once, with Connection:
\ close, however large a body the head declares: nothing waits for the bytes
\ the peer never sends. A body its handler reads in full keeps the connection.
: UNREAD-BODY-CASE ( -- )
   mono-ns {: began:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/admit HTTP/1.1\r\nHost: x\r\nContent-Length: 1000000\r\n\r\n" RAW-SEND
   conn S\" \r\n\r\n" RAW-COLLECT TTRUE
   mono-ns began - IDLE-MS NS-PER-MS * < TTRUE
   s" HTTP/1.1 401" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   s" GET" s" /api/ping" FETCH 200 T=
   REQ-RESET
   s\" POST /api/admit HTTP/1.1\r\nHost: x\r\nAuthorization: Bearer t\r\nContent-Length: 2\r\n\r\nok" REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 2 T=
   s" Connection: keep-alive" HAS? TTRUE ;


\ An HTTP/1.1 peer that expects 100-continue holds its body until the
\ handler's read sends the 100.
: CONTINUE-CASE ( -- )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nExpect: 100-Continue\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" RAW-SEND
   conn S\" \r\n\r\n" RAW-COLLECT TTRUE
   RES$ s\" HTTP/1.1 100 Continue\r\n\r\n" T$=
   conn s" ok" RAW-SEND
   conn S\" {\qbytes\q:2}" RAW-COLLECT TTRUE
   s" HTTP/1.1 200" BEGINS? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ An HTTP/1.0 request's expectation is ignored.
: CONTINUE-HTTP10-CASE ( -- )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/echo HTTP/1.0\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\nok" RAW-SEND
   conn S\" {\qbytes\q:2}" RAW-COLLECT TTRUE
   s" HTTP/1.1 100" BEGINS? TFALSE
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ A handler that answers without the body sends its final status, no 100.
: CONTINUE-UNREAD-CASE ( -- )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/admit HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n" RAW-SEND
   conn S\" \r\n\r\n" RAW-COLLECT TTRUE
   s" HTTP/1.1 401" BEGINS? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS ;


: CONTINUE-CASES ( -- )
   CONTINUE-CASE
   CONTINUE-HTTP10-CASE
   CONTINUE-UNREAD-CASE ;


\ A handler that catches its body read's throw still answers that read's
\ rejection, not the 200 it set after the catch.
: SWALLOW-CASE ( -- )
   0 SWALLOWED !
   REQ-RESET
   s\" POST /api/swallow HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" REQ+
   s\" 4\r\nabcd\r\n0\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   S\" {\qservice\q" HAS? TFALSE
   SWALLOWED @ 0 <> TTRUE ;


\ BODY$ is the handler's own: a spawned task gets E-HANDLE, the handler E-STATE
\ once it took the connection; the whole body is sent, so a missing rejection reads it.
: BODY-PROBE-CASE ( -- )
   0 FOREIGN-CODE !
   0 TAKEN-CODE !
   s\" POST /api/body-probe HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nok" RAW-ONE
   RES @ VEC:COUNT 0 T=
   FOREIGN-CODE @ HTTP:E-HANDLE T=
   TAKEN-CODE @ HTTP:E-STATE T= ;


: PARK-AWAIT ( -- )
   [: PARKED @ 0 <> ;] TEST-WAIT:POLL ;


$1388 constant STALL-BODY-MS      \ a body or head deadline far past a stop's own second
$3E8 constant STALL-STOP-MS       \ how long a stop may take with a body or head read waiting


\ A head its peer never finishes. The previous connection's input stays counted
\ until the worker takes this one, so the wait is for exactly these bytes. The
\ head's deadline is the idle one, set far off.
: STALLED-HEAD ( -- str ) s" GET /x HT" ;


: STALLED-HEAD-STOP ( -- )
   LOOPBACK 0 ONE-WORKER STALL-BODY-MS SERVE-ON
   RAW-OPEN {: part:TCP4:connection :}
   part STALLED-HEAD RAW-SEND
   [: HTTP-TEST:HEAD-TAKEN STALLED-HEAD STR:LEN = ;] TEST-WAIT:POLL
   mono-ns {: began:n :}
   HTTP:STOP
   s" a stop ends a head read its stalled peer holds" T-LABEL
   mono-ns began - STALL-STOP-MS NS-PER-MS * < TTRUE
   HTTP:KILLED-TASKS 0 T=
   HTTP:RUNNING? TFALSE
   part CLOSED-WITHIN? TTRUE
   part TCP4:CLOSE DROP-TCP-STATUS ;


\ Timeout and STOP can interrupt an allocated body. The same worker slot then
\ serves a fresh request after timeout; a stop ends a body read and a head read
\ its stalled peer holds at once, its deadline far off; a fresh pool serves
\ after STOP.
: LARGE-INTERRUPTED-CASES ( -- )
   TRACE-RESET
   1000 HTTP:BODY-TIMEOUT!
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   RAW-OPEN {: late:TCP4:connection :}
   late LARGE-HALF
   late CLOSED-WITHIN? TTRUE
   late TCP4:CLOSE DROP-TCP-STATUS
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   STALL-BODY-MS HTTP:BODY-TIMEOUT!
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   held LARGE-HALF
   [: HTTP-TEST:BODY-TAKEN 0 > ;] TEST-WAIT:POLL
   mono-ns {: began:n :}
   HTTP:STOP
   s" a stop ends a body read its stalled peer holds" T-LABEL
   mono-ns began - STALL-STOP-MS NS-PER-MS * < TTRUE
   HTTP:KILLED-TASKS 0 T=
   HTTP:RUNNING? TFALSE
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   STALLED-HEAD-STOP
   TRACE-RESET
   HTTP:BODY-CAP LARGE-CAP T=
   HTTP:BODY-TIMEOUT STALL-BODY-MS T=
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   0 HTTP:BODY-TIMEOUT! ;


\ A killed handler never reaches normal retirement. The exit hook
\ must see its saved handle retired before the body mapping is released.
: LARGE-EXIT-HANDLE-CASE ( -- )
   TRACE-RESET
   0 PARKED !
   0 EXIT-HANDLE-CODE !
   1 PROBE-EXIT !
   SHORT-GRACE
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   held s\" GET /api/park HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   PARK-AWAIT
   HTTP:STOP
   0 PROBE-EXIT !
   EXIT-HANDLE-CODE @ HTTP:E-HANDLE T=
   held TCP4:CLOSE DROP-TCP-STATUS
   DEFAULT-GRACE ;


: LARGE-BODY-CASES ( -- )
   TRACE-RESET
   [: PROBE-EXIT-HANDLE ;] HTTP:ON-WORKER-EXIT
   HTTP:BODY-CAP $100000 T=
   [: -1 HTTP:BODY-CAP! ;] HTTP:E-CAPACITY TTHROWSQ
   LARGE-CAP HTTP:BODY-CAP!
   HTTP:BODY-CAP LARGE-CAP T=
   LARGE-CAP MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 LARGE-SPAN !
   32 0 LARGE-SPAN @ SPAN:FILL
   LOOPBACK 0 ONE-WORKER LARGE-IDLE-MS SERVE-ON
   [: LARGE-CAP HTTP:BODY-CAP! ;] HTTP:E-STATE TTHROWSQ
   LARGE-CONTENT-CASE
   LARGE-CHUNK-CASE
   LARGE-PIPELINE-CASE
   TRACE-RESET
   LARGE-RECOVERY-CASE
   LARGE-HANDLER-FAULT-CASE
   LARGE-READER-CASE
   HTTP:STOP
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   HTTP:KILLED-TASKS 0 T=
   LARGE-INTERRUPTED-CASES
   LARGE-EXIT-HANDLE-CASE
   0 LARGE-SPAN @ MEM:FREE-SPAN
   HTTP:BODY-CAP LARGE-CAP T=
   0 HTTP:BODY-CAP!
   TRACE-RESET
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s"  " s" /api/echo" POST-JSON 413 T=
   s" " s" /api/echo" POST-JSON 200 T=
   RES$ S\" {\qbytes\q:0}" T$=
   HTTP:STOP
   $100000 HTTP:BODY-CAP!
   TRACE-RESET ;


: REJECTED-ROUTE-CAP ( -- )
   s" POST" s" /api/rejected" -1 [: ECHO ;] HTTP:ROUTE-CAPPED ;


: CAP-DEFAULT-CASE ( -- )
   s" abcd" s" /api/chat" POST-JSON 200 T=
   S\" {\qbytes\q:4}" HAS? TTRUE
   s" abcde" s" /api/chat" POST-JSON 413 T=
   s" abcde" s" /api/mcp" POST-JSON 413 T= ;


: CAP-EXPLICIT-CASE ( -- )
   s" 12345678" s" /api/uploads" POST-JSON 200 T=
   S\" {\qbytes\q:8}" HAS? TTRUE
   s" 123456789" s" /api/uploads" POST-JSON 413 T=
   s" abc" s" /api/tiny" POST-JSON 200 T=
   s" abcd" s" /api/tiny" POST-JSON 413 T=
   s" " s" /api/empty" POST-JSON 200 T=
   s" x" s" /api/empty" POST-JSON 413 T= ;


: CAP-FRAMING-CASE ( -- )
   s\" POST /api/tiny HTTP/1.1\r\nHost: x\r\nContent-Length: 4\r\n\r\n"
   s" HTTP/1.1 413" RAW-ASK TTRUE
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nabcd\r\n5\r\n"
   s" HTTP/1.1 413" RAW-ASK TTRUE ;


: CAP-ROUTING-CASE ( -- )
   s" abcd" s" /api/rejected" POST-JSON 404 T=
   s" abcd" s" /api/missing" POST-JSON 404 T=
   s" abcd" s" /api/ping" POST-JSON 405 T=
   s" GET" s" /api/ping" FETCH 200 T= ;


: KEEP-ALIVE-TIMEOUT-CASE ( -- )
   s" a kept answer states the idle in whole seconds" T-LABEL
   LOOPBACK 0 ONE-WORKER PART-IDLE-MS SERVE-ON
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 2 T=
   S\" Connection: keep-alive\r\nKeep-Alive: timeout=2\r\n" HAS? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   TRACE-RESET ;


\ The default is set after registration. One worker and one server answer all
\ cases; a rejection without body bytes must arrive before its body timeout.
: ROUTE-CAP-CASES ( -- )
   [: REJECTED-ROUTE-CAP ;] HTTP:E-CAPACITY TTHROWSQ
   4 HTTP:BODY-CAP!
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   CAP-DEFAULT-CASE
   CAP-EXPLICIT-CASE
   CAP-FRAMING-CASE
   CAP-ROUTING-CASE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   $100000 HTTP:BODY-CAP!
   TRACE-RESET ;


\ Headers and idle keep-alive use START's short deadline. A configured body
\ gets one longer deadline from its handler's first BODY$, however long the
\ handler waited before asking; progress cannot renew it.
: BODY-TIMEOUT-CASES ( -- )
   s" default body deadline" T-LABEL
   0 ECHO-HITS atomic!
   HTTP:BODY-TIMEOUT 0 T=
   [: -1 HTTP:BODY-TIMEOUT! ;] HTTP:E-CAPACITY TTHROWSQ
   HTTP:BODY-TIMEOUT 0 T=
   $7FFFFFFF HTTP:BODY-TIMEOUT!
   [: $80000000 HTTP:BODY-TIMEOUT! ;] HTTP:E-CAPACITY TTHROWSQ
   HTTP:BODY-TIMEOUT $7FFFFFFF T=
   0 HTTP:BODY-TIMEOUT!
   LOOPBACK 0 ONE-WORKER 200 SERVE-ON
   RAW-OPEN {: old:TCP4:connection :}
   old s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n" RAW-SEND
   300 >MS TASK:SLEEP
   old CLOSED-WITHIN? TTRUE
   old TCP4:CLOSE DROP-TCP-STATUS
   ECHO-HITS atomic@ 0 T=
   HTTP:STOP
   s" separate body deadline" T-LABEL
   1000 HTTP:BODY-TIMEOUT!
   HTTP:BODY-TIMEOUT 1000 T=
   LOOPBACK 0 ONE-WORKER 200 SERVE-ON
   [: -1 HTTP:BODY-TIMEOUT! ;] HTTP:E-STATE TTHROWSQ
   HTTP:BODY-TIMEOUT 1000 T=
   RAW-OPEN {: delayed:TCP4:connection :}
   delayed s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" RAW-SEND
   300 >MS TASK:SLEEP
   delayed s" ok" RAW-SEND
   delayed RAW-DRAIN
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   delayed TCP4:CLOSE DROP-TCP-STATUS
   ECHO-HITS atomic@ 1 T=
   s" progressing body expires" T-LABEL
   RAW-OPEN {: slow:TCP4:connection :}
   slow s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 32\r\n\r\n" RAW-SEND
   16 0 ?do
      slow s" x" RAW-SEND
      80 >MS TASK:SLEEP
   loop
   slow RAW-AWAIT
   slow TCP4:CLOSE DROP-TCP-STATUS
   ECHO-HITS atomic@ 1 T=
   s" body deadline starts at BODY$" T-LABEL
   \ The body's first byte waits in the socket until the handler asks, 1300 ms
   \ after the head, past a deadline counted from the head; the second comes
   \ only after the read took the first, so it is never inside a budget fixed
   \ from the head.
   0 LATE-ENTERED !
   RAW-OPEN {: late:TCP4:connection :}
   late s\" POST /api/late-read HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" RAW-SEND
   [: LATE-ENTERED @ 0<> ;] TEST-WAIT:POLL
   late s" o" RAW-SEND
   [: HTTP-TEST:BODY-TAKEN 0 > ;] TEST-WAIT:POLL
   late s" k" RAW-SEND
   late RAW-DRAIN
   late TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:2}" HAS? TTRUE
   s" idle client releases worker" T-LABEL
   s" GET" s" /api/ping" FETCH 200 T=
   RAW-OPEN {: idle:TCP4:connection :}
   idle s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   idle S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   mono-ns {: began:n :}
   s" GET" s" /api/ping" FETCH 200 T=
   mono-ns began - 900 NS-PER-MS * < TTRUE
   idle CLOSED-WITHIN? TTRUE
   idle TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   HTTP:BODY-TIMEOUT 1000 T=
   0 HTTP:BODY-TIMEOUT! ;


false [if] \ off until dot habu-add-the-checks-a49d054d
\ The error reply must describe the connection the worker closes.
: READ-FAULT-CASE ( -- )
   1 HTTP:TEST-READ-FAULT !
   [: HTTP:TEST-READ-FAULT-START ;] HTTP:ON-WORKER-START
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" RAW-ONE
   s" HTTP/1.1 500" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   0 HTTP:TEST-READ-FAULT ! ;
[then]


: KEEP-ALIVE-CASE ( -- )
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   s\" GET /api/items/7 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 2 T=
   s" Connection: keep-alive" HAS? TTRUE
   S\" {\qservice\q:\qhttp-test\q}" HAS? TTRUE
   S\" {\qid\q:\q7\q,\qquery\q:\q\q,\qhost\q:\qx\q}" HAS? TTRUE
   s" keep-alive" TRANSCRIBE ;


\ A connection the peer keeps open and says nothing more on is parked once
\ answered and closed by the server's own idle deadline, IDLE-MS past that
\ answer, without the peer asking for it.
: IDLE-CASE ( -- )
   RAW-OPEN {: quiet:TCP4:connection :}
   mono-ns {: began:n :}
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   quiet REQ$ RAW-SEND
   quiet S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   s" a parked connection idle past IDLE-MS is closed" T-LABEL
   quiet CLOSED-WITHIN? TTRUE
   mono-ns began - IDLE-MS NS-PER-MS * >= TTRUE
   quiet TCP4:CLOSE DROP-TCP-STATUS ;


: PING-KEPT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   conn S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE ;


\ The server's one worker parks a connection kept alive once it has answered
\ it, so another peer is served next; the parked one's next request, sent
\ after that, is answered.
: PARKED-REQUEST-CASE ( -- )
   RAW-OPEN {: kept:TCP4:connection :}
   kept PING-KEPT
   s" GET" s" /api/ping" FETCH 200 T=
   s" a parked connection's next request is answered" T-LABEL
   kept s\" GET /api/items/7 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-SEND
   kept S\" {\qid\q:\q7\q" RAW-COLLECT TTRUE
   kept TCP4:CLOSE DROP-TCP-STATUS ;


: PING-CLOSE$ ( -- str )
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" ;


\ ROUTED? turns false once the head's deadline has started. IDLE-MS past that,
\ the worker has read nothing, and with AIO-LOCK held its next read waits on a
\ POLL, so the head sent now is queued when it first reads past the deadline.
: STALL-PAST-DEADLINE ( TCP4:connection -- )
   {: conn:TCP4:connection :}
   [: HTTP-TEST:ROUTED? 0= ;] TEST-WAIT:POLL
   mono-ns IDLE-MS NS-PER-MS * +
   [: dup mono-ns < ;] TEST-WAIT:POLL drop
   conn PING-CLOSE$ RAW-SEND ;


\ The lock is taken before the connection opens, so the worker reads nothing of
\ it until the head's deadline has passed; the late budget then takes the head.
: LATE-HEAD-CASE ( -- )
   PING-CLOSE$ RAW-ONE
   [: HTTP-TEST:QUIET? ;] TEST-WAIT:POLL
   HTTP-TEST:AIO-HOLD
   RAW-OPEN {: late:TCP4:connection :}
   [: late STALL-PAST-DEADLINE ;] [: HTTP-TEST:AIO-FREE ;] finally
   s" a head queued when its deadline has passed is served from the late budget" T-LABEL
   late S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   HTTP-TEST:LATE-UNTAKEN? TFALSE
   late TCP4:CLOSE DROP-TCP-STATUS ;


: HEAD-CASE ( -- )
   s\" HEAD /index.html HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s" Content-Type: text/html; charset=utf-8" HAS? TTRUE
   S\" Content-Length: 40\r\n" HAS? TTRUE
   s" <!doctype html>" HAS? TFALSE
   RES$ S\" \r\n\r\n" STR:ENDS-WITH? TTRUE ;


: CLOSE-CASE ( -- )
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 1 T=
   s" Connection: close" HAS? TTRUE ;


\ A body that throws with its writer open leaves nothing behind: the same
\ worker, on the same connection, answers the next request with its whole body.
: WRITER-RECOVERY-CASE ( -- )
   REQ-RESET
   s\" GET /api/boom-json HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 2 T=
   s" internal: " HAS? TTRUE
   S\" \r\n\r\n{\qservice\q:\qhttp-test\q}" HAS? TTRUE
   s" partial" HAS? TFALSE ;


: SPLIT-PING ( n str -- )
   {: taken:n name:str :}
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" {: head:str :}
   head head STR:LEN BLANK-LINE$ STR:LEN - taken + RAW-SPLIT
   S\" {\qservice\q:\qhttp-test\q}" HAS? TTRUE
   name TRANSCRIBE ;


: SPLIT-HEAD-CASE ( -- )
   1 s" split-head-1" SPLIT-PING
   2 s" split-head-2" SPLIT-PING
   3 s" split-head-3" SPLIT-PING ;


\ Installing a hook or a rule on a running server is rejected, because every
\ worker already started would miss it.
: HOOK-LIVE-CASES ( -- )
   s" GET" s" /api/trace" FETCH 200 T=
   S\" {\qtrace\q:\qabr" HAS? TTRUE
   s" GET" s" /api/trace" FETCH 200 T=
   S\" {\qtrace\q:\qabr" HAS? TTRUE
   s" GET" s" /api/trace" FETCH 200 T=
   S\" {\qtrace\q:\qabr" HAS? TTRUE
   [: ADD-START-HOOK ;] HTTP:E-STATE TTHROWSQ
   [: ADD-ERROR-HOOK ;] HTTP:E-STATE TTHROWSQ ;


: ADD-LIVE-ROUTE ( -- )
   s" GET" s" /api/live" [: PING ;] HTTP:ROUTE ;


: PING-ANSWERS ( -- )
   s" GET" s" /api/ping" FETCH 200 T=
   RES$ S\" {\qservice\q:\qhttp-test\q}" T$= ;


: ROUTE-LIVE-CASES ( -- )
   s" a route added while serving" T-LABEL
   [: ADD-LIVE-ROUTE ;] HTTP:E-STATE TTHROWSQ
   PING-ANSWERS
   s" the routes reset while serving" T-LABEL
   [: HTTP:ROUTES-RESET ;] HTTP:E-STATE TTHROWSQ
   PING-ANSWERS ;


: GET-ROUTE ( str -- ) s" GET" swap [: PING ;] HTTP:ROUTE ;


: COVERED-CASE ( str str -- )
   {: label:str pattern:str :}
   label T-LABEL
   [: pattern GET-ROUTE ;] HTTP:E-ROUTE TTHROWSQ ;


: UNCOVERED-CASE ( str [ -- ] -- )
   {: label:str add :}
   label T-LABEL
   add catch 0 T= ;


\ A request takes the first route that matches: one an earlier route of its
\ method covers could never answer. Run before the file's routes are added.
: ROUTE-COVER-CASES ( -- )
   HTTP:ROUTES-RESET
   s" /items/{id}" GET-ROUTE
   s" a duplicate method and pattern is E-ROUTE" s" /items/{id}" COVERED-CASE
   s" a pattern differing only in a segment's name is E-ROUTE"
   s" /items/{key}" COVERED-CASE
   s" /items/new after /items/{id} is E-ROUTE" s" /items/new" COVERED-CASE
   HTTP:ROUTES-RESET
   s" /items/new" GET-ROUTE
   s" /items/{id} after /items/new is a route"
   [: s" /items/{id}" GET-ROUTE ;] UNCOVERED-CASE
   s" the same pattern under another method is a route"
   [: s" POST" s" /items/new" [: PING ;] HTTP:ROUTE ;] UNCOVERED-CASE
   HTTP:ROUTES-RESET ;


\ The one worker retires the kept request before it reads the next, so both the
\ check route and this task find the kept handle no longer served.
: SERVING-CASE ( -- )
   s" GET" s" /api/serving-keep" FETCH 200 T=
   RES$ S\" {\qown\q:true}" T$=
   s" GET" s" /api/serving-check" FETCH 200 T=
   RES$ S\" {\qkept\q:false,\qown\q:true}" T$=
   0 OLD-REQUEST @ HTTP:SERVING? TFALSE ;


\ Read after STOP, when every worker has ended: each worker ran both start hooks
\ once in order and both exit hooks once in reverse.
: HOOK-TRACE-CASES ( -- )
   0
   ONE-WORKER 0 ?do
      i TRACE$ s" ab" STR:STARTS-WITH? TTRUE
      i TRACE$ s" yx" STR:ENDS-WITH? TTRUE
      i MARK-START-1 MARK-COUNT 1 T=
      i MARK-START-2 MARK-COUNT 1 T=
      i MARK-EXIT-1 MARK-COUNT 1 T=
      i MARK-EXIT-2 MARK-COUNT 1 T=
      i MARK-REQUEST MARK-COUNT +
   loop
   3 T= ;


: POLICY-CASES ( -- )
   INSTALL-POLICY
   ROOT$ HTTP:STATIC-ROOT
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s" GET" s" /api/nothing" FETCH 404 T=
   RES$ S\" {\qcode\q:\qnot_found\q,\qmessage\q:\qno route answers this path\q,\qrequest_id\q:\qr0-1\q}" T$=
   s" GET" s" /items/42" FETCH 200 T=
   RES$ INDEX-TEXT$ T$=
   s\" GET /_app/immutable/app.js HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" policy-asset" TRANSCRIBE
   s\" GET /items/42 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" policy-client-route" TRANSCRIBE
   s\" GET /api/nothing HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" policy-not-found" TRANSCRIBE
   s\" GET\r\nHost: x\r\n\r\n" RAW-ONE
   S\" {\qcode\q:\qbad_request\q," HAS? TTRUE
   s" policy-bad-request" TRANSCRIBE
   s\" GET /api/boom HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   S\" {\qcode\q:\qinternal\q," HAS? TTRUE
   s" policy-handler-fault" TRANSCRIBE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T= ;


\ Over the server's own stop bound, far under a hang.
: STOP-CEILING-MS ( -- n )
   HTTP-TEST:STOP-GRACE HTTP-TEST:LINGER-MS +
   HTTP-TEST:STOP-MARGIN-MS + 1000 + ;


: PARKED-WORKER-CASE ( -- )
   TRACE-RESET
   0 PARKED !
   ROOT$ HTTP:STATIC-ROOT
   SHORT-GRACE
   LOOPBACK 0 TWO-WORKERS IDLE-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   REQ-RESET
   s\" GET /api/park HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   held REQ$ RAW-SEND
   PARK-AWAIT
   mono-ns {: began:n :}
   HTTP:STOP
   s" a stop waits out a running handler's grace, then kills it" T-LABEL
   mono-ns began - {: took:n :}
   took HTTP-TEST:STOP-GRACE NS-PER-MS * >= TTRUE
   took STOP-CEILING-MS NS-PER-MS * < TTRUE
   HTTP:RUNNING? TFALSE
   HTTP:KILLED-TASKS 1 T=
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL 1- T=
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   TRACE-RESET
   LOOPBACK 0 TWO-WORKERS IDLE-MS SERVE-ON
   s\" GET /api/version HTTP/1.0\r\nHost: x\r\n\r\n"
   S\" {\qversion\q:\qHTTP/1.0\q}" RAW-ASK TTRUE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   DEFAULT-GRACE ;


$3E8 constant IDLE-STOP-MS        \ accept wait and slack: LARGE-IDLE-MS / 5


\ A connection its peer keeps open, parked under an idle bound far past the
\ stop's, is closed by STOP as the listener leaves.
: IDLE-STOP-CASE ( -- )
   TRACE-RESET
   LOOPBACK 0 ONE-WORKER LARGE-IDLE-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   held REQ$ RAW-SEND
   held S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   mono-ns {: began:n :}
   HTTP:STOP
   s" STOP closes a parked connection within its bound" T-LABEL
   mono-ns began - IDLE-STOP-MS NS-PER-MS * < TTRUE
   HTTP:KILLED-TASKS 0 T=
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS ;


HTTP-TEST:ROWS TYPED-BUFFER KEPT-CONN TCP4:connection


: KEEP-ONE ( n -- ) {: at:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn at KEPT-CONN !
   conn PING-KEPT ;


\ Its own server: one worker parks the rows in order, and an idle bound far past
\ the case's keeps them parked while one more keep-alive request is answered.
: FULL-PARKING-CASE ( -- )
   TRACE-RESET
   LOOPBACK 0 ONE-WORKER LARGE-IDLE-MS SERVE-ON
   HTTP-TEST:ROWS 0 ?do i KEEP-ONE loop
   RAW-OPEN {: late:TCP4:connection :}
   late PING-KEPT
   s" a keep-alive answer with no parking row closes" T-LABEL
   s" Connection: close" HAS? TTRUE
   late CLOSED-WITHIN? TTRUE
   late TCP4:CLOSE DROP-TCP-STATUS
   s" and a parked connection still answers" T-LABEL
   0 KEPT-CONN @ PING-KEPT
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   HTTP-TEST:ROWS 0 ?do i KEPT-CONN @ TCP4:CLOSE DROP-TCP-STATUS loop ;


HTTP-TEST:FILLED TYPED-BUFFER QUEUED-CONN TCP4:connection
variable OPENED


\ Waits until the listener has taken n connections since its server started.
: TAKEN-AWAIT ( n -- )
   [: HTTP-TEST:TAKEN over >= ;] TEST-WAIT:POLL
   drop ;


: PEER-OPEN ( -- )
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF OPENED @ QUEUED-CONN ! 1 OPENED +! ENDOF
      failed OF drop ENDOF
   ;MATCH ;


\ Each peer opens once the listener has taken the one before: back to back they
\ would overflow the listen backlog, and the kernel may reset the peers past it.
: QUEUE-PEERS ( -- )
   0 OPENED !
   HTTP-TEST:TAKEN {: before:n :}
   HTTP-TEST:FILLED 0 ?do
      PEER-OPEN
      before OPENED @ + TAKEN-AWAIT
   loop ;


: CLOSED-PEERS ( -- n )
   0
   OPENED @ 0 ?do i QUEUED-CONN @ CLOSED-WITHIN? if 1+ then loop ;


: DROP-PEERS ( -- )
   OPENED @ 0 ?do i QUEUED-CONN @ TCP4:CLOSE DROP-TCP-STATUS loop ;


\ The trace rows the inherited hooks mark are emptied first.
: FULL-QUEUE-CASE ( -- )
   TRACE-RESET
   0 PARKED !
   SHORT-GRACE
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   REQ-RESET
   s\" GET /api/park HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   held REQ$ RAW-SEND
   PARK-AWAIT
   s" the listener takes every peer, the last one past a full queue" T-LABEL
   QUEUE-PEERS
   OPENED @ HTTP-TEST:FILLED T=
   \ The listener counts a peer taken before it queues it, so once it has
   \ taken the last, it has queued every one before.
   s" QUEUED counts the peers the full queue holds" T-LABEL
   HTTP:QUEUED HTTP-TEST:FILLED 1- T=
   mono-ns {: began:n :}
   HTTP:STOP
   s" a stop with the job queue full ends within its bound" T-LABEL
   mono-ns began - STOP-CEILING-MS NS-PER-MS * < TTRUE
   HTTP:KILLED-TASKS 1 T=
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL 1- T=
   HTTP:QUEUED 0 T=
   s" and every queued peer reads the end of its stream" T-LABEL
   CLOSED-PEERS HTTP-TEST:FILLED T=
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   DROP-PEERS
   DEFAULT-GRACE ;


$1000 constant CHUNK-BYTES
$1F4 constant SEND-ON-MS          \ past the linger deadline

create CHUNK-BUF CHUNK-BYTES allot
1 TYPED-BUFFER SENDER-CONN TCP4:connection
TASK:MIN-STACK TASK:TASK SENDER-TASK


\ Writes the bytes over and over until a write fails: the reset a close sends
\ a peer whose bytes are still unread.
: KEEP-SENDING ( str -- ) {: bytes:str :}
   0 SENDER-CONN @ {: conn:TCP4:connection :}
   begin
      conn bytes TCP4:WRITE
      MATCH TCP4:status
         ok OF ENDOF
         failed OF drop exit ENDOF
      ;MATCH
   again ;


: TASK-AWAIT ( ^n -- )
   [: dup TASK:DONE? ;] TEST-WAIT:POLL
   drop ;


\ A peer that reads its answer to the end of the stream and then keeps sending
\ is read until the linger deadline and no longer.
: SENDING-PEER-CASE ( -- )
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   RAW-OPEN {: conn:TCP4:connection :}
   conn 0 SENDER-CONN !
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   conn REQ$ RAW-SEND
   conn RAW-DRAIN
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   [: CHUNK-BUF CHUNK-BYTES >str KEEP-SENDING ;] SENDER-TASK TASK:ACTIVATE
   SEND-ON-MS >MS TASK:SLEEP
   HTTP:STOP
   s" the lingering worker ended itself" T-LABEL
   HTTP:KILLED-TASKS 0 T=
   SENDER-TASK TASK-AWAIT
   SENDER-TASK TASK:KILL
   conn TCP4:CLOSE DROP-TCP-STATUS ;


$1B58 constant FLOOD-EXTENSION    \ most of the input window
$3E8 constant FLOOD-IDLE-MS       \ far past the read of a flood's head
\ The first flood's late reading: its socket's queue at the deadline, up to a
\ 4 MiB macOS buffer at about 2 MB/s; under 160 KB measured on Linux arm64.
$BB8 constant FLOOD-MARGIN-MS
variable FLOOD-ENTERED            \ mono-ns as the flood's handler starts
variable FLOOD-GO
variable LOCK-HELD
variable EXIT-UNTAKEN             \ nonzero: the last worker to exit took no late budget
TASK:MIN-STACK TASK:TASK FLOOD-TASK
TASK:MIN-STACK TASK:TASK HOLD-TASK


\ Reads its body only once FLOOD-GO is set, so a held AIO-LOCK stalls that
\ read at its first fill, before it reads from the socket.
: FLOOD-READ ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   mono-ns FLOOD-ENTERED !
   [: FLOOD-GO @ 0<> ;] TEST-WAIT:POLL
   asked answer ECHO ;


: FLOOD-ROUTE ( -- )
   s" POST" s" /api/flood" [: FLOOD-READ ;] HTTP:ROUTE ;


: HOLD-UNTIL-STOP ( -- )
   HTTP-TEST:AIO-HOLD
   1 LOCK-HELD !
   [: [: HTTP:STOPPING? ;] TEST-WAIT:POLL ;] [: HTTP-TEST:AIO-FREE ;] finally ;


\ Waits until the flooding peer has ended, which the worker's close does, then
\ asserts the end came within the deadline and one buffer's parse of began.
: FLOOD-AWAIT ( n -- ) {: began:n :}
   FLOOD-TASK [: dup TASK:DONE? ;] TEST-WAIT:POLL drop
   mono-ns began -
   FLOOD-IDLE-MS FLOOD-MARGIN-MS + NS-PER-MS * < TTRUE ;


\ Leaves the flood's body read stalled behind the held AIO-LOCK past its
\ deadline, with nothing read late, until a stop frees the lock.
: STALL-LATE ( -- )
   [: FLOOD-ENTERED @ 0<> ;] TEST-WAIT:POLL
   [: HOLD-UNTIL-STOP ;] HOLD-TASK TASK:ACTIVATE
   [: LOCK-HELD @ 0<> ;] TEST-WAIT:POLL
   1 FLOOD-GO !
   \ the request's deadline started before its handler did
   [: FLOOD-ENTERED @ FLOOD-IDLE-MS NS-PER-MS * + mono-ns <= ;] TEST-WAIT:POLL ;


\ Opens a connection and floods it: a chunked head, then FLOOD-TASK writing
\ chunk lines faster than the worker reads, each carrying FLOOD-EXTENSION bytes
\ of extension and one byte of data, so neither the body cap nor the window ends
\ the request.
: FLOOD ( -- TCP4:connection n )
   RAW-OPEN {: conn:TCP4:connection :}
   mono-ns {: began:n :}
   conn 0 SENDER-CONN !
   conn s\" POST /api/flood HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n" RAW-SEND
   [: REQ$ KEEP-SENDING ;] FLOOD-TASK TASK:ACTIVATE
   conn began ;


\ Each worker's exit hook, run while the worker still holds its record.
: NOTE-LATE ( -- )
   HTTP-TEST:OWN-LATE-UNTAKEN? bool>n EXIT-UNTAKEN ! ;


\ The second flood, stalled past its deadline, ends at the stop: its worker
\ ends itself, reads nothing late and closes with no answer.
: FLOOD-CASE ( -- )
   FLOOD-ROUTE
   0 EXIT-UNTAKEN !
   [: NOTE-LATE ;] HTTP:ON-WORKER-EXIT
   LOOPBACK 0 ONE-WORKER FLOOD-IDLE-MS SERVE-ON
   REQ-RESET
   s" 1;" REQ+
   [char] a FLOOD-EXTENSION REQ-FILL
   s\" \r\nx\r\n" REQ+
   1 FLOOD-GO !
   FLOOD {: first:TCP4:connection began:n :}
   s" the flooded worker closes once it has read what arrived by its deadline" T-LABEL
   began FLOOD-AWAIT
   first TCP4:CLOSE DROP-TCP-STATUS
   0 FLOOD-GO !
   0 FLOOD-ENTERED !
   0 LOCK-HELD !
   FLOOD drop {: second:TCP4:connection :}
   STALL-LATE
   HTTP:STOP
   s" a stop ends the stalled flood unanswered, with nothing read late" T-LABEL
   HTTP:KILLED-TASKS 0 T=
   EXIT-UNTAKEN @ 0<> TTRUE
   FLOOD-TASK TASK-AWAIT
   HOLD-TASK TASK-AWAIT
   second RAW-DRAIN
   RES @ VEC:COUNT 0 T=
   FLOOD-TASK TASK:KILL
   HOLD-TASK TASK:KILL
   second TCP4:CLOSE DROP-TCP-STATUS ;


\ Every activated worker runs its exit hooks before the failed START throws.
: FAILED-TRACE ( -- )
   TWO-WORKERS 0 ?do
      i TRACE$ s" abt" STR:STARTS-WITH? TTRUE
      i TRACE$ s" zyx" STR:ENDS-WITH? TTRUE
      i MARK-REQUEST MARK-COUNT 0 T=
      i MARK-EXIT-1 MARK-COUNT 1 T=
      i MARK-EXIT-2 MARK-COUNT 1 T=
   loop ;


: START-TWO ( -- )
   LOOPBACK 0 TWO-WORKERS IDLE-MS SERVE-ON ;


: START-SAME-PORT ( -- )
   LOOPBACK FAILED-PORT @ TWO-WORKERS IDLE-MS SERVE-ON ;


\ Setup can fail after the queue opens. The failed start must release it and
\ its static tree, leaving the same port usable without a half-open pool.
: SETUP-REJECTION-CASE ( -- )
   1000 HTTP:BODY-TIMEOUT!
   ROOT$ HTTP:STATIC-ROOT
   HTTP:TEST-PREOPEN
   [: START-TWO ;] E-TASK-SEM-STATE TTHROWSQ
   HTTP:RUNNING? TFALSE
   HTTP:BODY-TIMEOUT 1000 T=
   HTTP:STATIC-COUNT 0 T=
   HTTP:PORT FAILED-PORT !
   HTTP:TEST-UNINJECT
   ROOT$ HTTP:STATIC-ROOT
   START-SAME-PORT
   HTTP:RUNNING? TTRUE
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   HTTP:KILLED-TASKS 0 T=
   HTTP:BODY-TIMEOUT 1000 T=
   0 HTTP:BODY-TIMEOUT! ;


\ An exit hook that throws, run first as the last registered, stops no earlier
\ hook in either worker; START throws the start hook's code with its text.
: THROWING-HOOK-CASE ( -- )
   TRACE-RESET
   0 THROWN !
   1 HOOK-MODE !
   [: START-THROWS ;] HTTP:ON-WORKER-START
   [: EXIT-THROWS ;] HTTP:ON-WORKER-EXIT
   ROOT$ HTTP:STATIC-ROOT
   [: START-TWO ;] E-HOOK TTHROWSQ
   E-HOOK REASON:TEXT$ HOOK-STATED$ T$=
   HTTP:RUNNING? TFALSE
   THROWN @ TWO-WORKERS T=
   HTTP:ENDED-TASKS 1 T=
   FAILED-TRACE
   HTTP:PORT FAILED-PORT !
   TRACE-RESET
   0 THROWN !
   2 HOOK-MODE !
   ROOT$ HTTP:STATIC-ROOT
   [: START-SAME-PORT ;] catch {: code:n :}
   code E-HOOK = code E-HOOK-OTHER = or TTRUE
   HTTP:RUNNING? TFALSE
   THROWN @ TWO-WORKERS T=
   FAILED-TRACE
   TRACE-RESET
   0 THROWN !
   0 HOOK-MODE !
   ROOT$ HTTP:STATIC-ROOT
   START-SAME-PORT
   HTTP:RUNNING? TTRUE
   s" GET" s" /api/trace" FETCH 200 T=
   RES$ S\" {\qtrace\q:\qabtr\q}" T$=
   HTTP:STOP
   HTTP:RUNNING? TFALSE
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   HTTP:KILLED-TASKS 0 T= ;


: RELEASE-HOOKS ( -- )
   HOOK-READY TASK:WAIT-SEM
   HOOK-READY TASK:WAIT-SEM
   50 >MS TASK:SLEEP
   START-DONE atomic@ START-OBSERVED !
   HOOK-GATE TASK:SIGNAL-SEM
   HOOK-GATE TASK:SIGNAL-SEM ;


: DROP-RELEASER-RESULT ( result<n,n> -- )
   MATCH result
      ok OF drop E-BOOM throw ENDOF
      err OF E-TASK-NO-RESULT <> if E-BOOM throw then ENDOF
   ;MATCH ;


\ The starter cannot return while either worker is held in its start hook.
: GATED-HOOK-CASE ( -- )
   TRACE-RESET
   0 THROWN !
   0 HOOK-FINISHED !
   3 HOOK-MODE !
   0 START-DONE atomic!
   1 START-OBSERVED !
   0 HOOK-READY TASK:SEMAPHORE-INIT
   0 HOOK-GATE TASK:SEMAPHORE-INIT
   ROOT$ HTTP:STATIC-ROOT
   [: RELEASE-HOOKS ;] HOOK-RELEASER TASK:ACTIVATE
   START-TWO
   1 START-DONE atomic!
   HOOK-RELEASER TASK:JOIN DROP-RELEASER-RESULT
   START-OBSERVED @ 0 T=
   HTTP:RUNNING? TTRUE
   THROWN @ TWO-WORKERS T=
   HOOK-FINISHED @ TWO-WORKERS T=
   s" GET" s" /api/trace" FETCH 200 T=
   HTTP:STOP
   HTTP:RUNNING? TFALSE
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   HTTP:KILLED-TASKS 0 T=
   HOOK-READY TASK:SEMAPHORE-DESTROY
   HOOK-GATE TASK:SEMAPHORE-DESTROY ;


\ An idle bound past what a deadline's nanoseconds hold still lets STOP wait out
\ a worker held in its handler until the stop is raised.
: SATURATED-STOP-CASE ( -- )
   0 PARKED !
   0 GATE TASK:SEMAPHORE-INIT
   LOOPBACK 0 ONE-WORKER 9223372036854 SERVE-ON
   RAW-OPEN {: gated:TCP4:connection :}
   gated s\" GET /api/gate HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-SEND
   PARK-AWAIT
   [: [: HTTP:STOPPING? ;] TEST-WAIT:POLL  GATE TASK:SIGNAL-SEM ;]
   GATE-OPENER TASK:ACTIVATE
   HTTP:STOP
   HTTP:RUNNING? TFALSE
   HTTP:KILLED-TASKS 0 T=
   GATE-OPENER TASK:JOIN DROP-RELEASER-RESULT
   gated TCP4:CLOSE DROP-TCP-STATUS
   GATE TASK:SEMAPHORE-DESTROY ;


: ERROR-HOOK-SERVER ( -- )
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s\" GET\r\nHost: x\r\n\r\n"
   s" error_hook: the error hook did not finish this answer (request r0-1)" RAW-ASK TTRUE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" Content-Type: text/plain; charset=utf-8" HAS? TTRUE
   s" X-Hook" HAS? TFALSE
   s\" GET /api/boom HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   s" error_hook: the error hook did not finish this answer (request r0-2)" RAW-ASK TTRUE
   s" HTTP/1.1 500 Internal Server Error" BEGINS? TTRUE
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   S\" {\qservice\q:\qhttp-test\q}" RAW-ASK TTRUE
   s\" POST /api/tiny HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nabcd\r\n0\r\n\r\n"
   s" error_hook: the error hook did not finish this answer (request r0-4)" RAW-ASK TTRUE
   s" HTTP/1.1 413" BEGINS? TTRUE
   HTTP:STOP ;


\ A handler that lets its failed body read's throw out is that read's rejection
\ alone: the hook runs once for it and no fault is logged.
: ERROR-HOOK-CASE ( -- )
   s" the error hook runs once per failure and each fault is logged" T-LABEL
   TRACE-RESET
   0 RENDERS !
   [: RENDER-THROWS ;] HTTP:ON-ERROR
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: ERROR-HOOK-SERVER ;] [: STDERR:;CAPTURE ;] finally
   HTTP:RUNNING? TFALSE
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   HTTP:KILLED-TASKS 0 T=
   READ-STDERR
   ERR$ s\"  error http: request r0-1 failed, throw -9992\n" STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r0-2 failed, throw -9990 HTTP-TEST:E-BOOM: the http test threw it\n"
   STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r0-2 failed, throw -9992\n" STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r0-4 failed, throw -9992\n" STR:CONTAINS? TTRUE
   ERR$ s" failed, throw -9347" STR:CONTAINS? TFALSE
   RENDERS @ 3 T= ;


\ The span past the decimal digits a span starts with.
: DIGITS-SKIP ( str -- str ) {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: c:n :}
      c [char] 0 < c [char] 9 > or if
         s STR:DATA i + s STR:LEN i - >str unloop exit
      then
   loop
   s STR:DATA s STR:LEN + 0 >str ;


\ True when s starts with `<want>in <digits> ms` and its LF.
: ACCESS-AT? ( str str -- bool ) {: s:str want:str :}
   s want STR:STARTS-WITH? 0= if false exit then
   s STR:DATA want STR:LEN + s STR:LEN want STR:LEN - >str {: at:str :}
   at s" in " STR:STARTS-WITH? 0= if false exit then
   at STR:DATA 3 + at STR:LEN 3 - >str DIGITS-SKIP {: rest:str :}
   rest STR:LEN at STR:LEN 3 - = if false exit then
   rest S\"  ms\n" STR:STARTS-WITH? ;


\ True when fd 2 holds `<want>in <ms> ms` and its LF.
: ACCESS? ( str -- bool ) {: want:str :}
   ERR$ {: err:str :}
   err STR:LEN 0 ?do
      err STR:DATA i + err STR:LEN i - >str want ACCESS-AT?
      if true unloop exit then
   loop
   false ;


: ACCESS-LINES ( -- n )
   ERR$ {: err:str :}
   0
   err STR:LEN 0 ?do
      err STR:DATA i + err STR:LEN i - >str s"  info http: "
      STR:STARTS-WITH? if 1+ then
   loop ;


$20 constant ID-CAP               \ room for one request id


: LOGGED-SERVER ( -- )
   TRACE-RESET
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s\" GET /api/items/p-secret?token=q-secret HTTP/1.1\r\nHost: x\r\nX-Secret: h-secret\r\nConnection: close\r\n\r\n" RAW-ONE
   s" an answer carries its request's id" T-LABEL
   RES$ S\" \r\nRequest-Id: r0-1\r\n" STR:CONTAINS? TTRUE
   s\" GET /api/nothing HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" GET\r\nHost: x\r\n\r\n" RAW-ONE
   s" an error answer carries its request's id" T-LABEL
   RES$ S\" \r\nRequest-Id: r0-3\r\n" STR:CONTAINS? TTRUE
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" POST /api/body-probe HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nok" RAW-ONE
   s\" HEAD /api/nothing HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nabcd\r\n5\r\n" RAW-ONE
   \ Its body stalls past the deadline, which is answered with nothing.
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabc" RAW-ONE
   HTTP:STOP ;


: UNLOGGED-CASE ( -- )
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LOGGED-SERVER ;] [: STDERR:;CAPTURE ;] finally
   READ-STDERR
   s" without HTTP:LOG a request writes no access line" T-LABEL
   ACCESS-LINES 0 T= ;


\ LOG is set only while no server runs: this case's own one-worker server
\ numbers the requests from 1, and the error bodies are JSON-ERROR's.
: ACCESS-LOG-CASE ( -- )
   [: JSON-ERROR ;] HTTP:ON-ERROR
   UNLOGGED-CASE
   HTTP:LOG
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LOGGED-SERVER ;] [: STDERR:;CAPTURE HTTP-TEST:UNLOG ;] finally
   READ-STDERR
   s" after HTTP:LOG every request read writes one access line" T-LABEL
   ACCESS-LINES 8 T=
   s" req r0-1 GET /api/items/{id} 200 53 B " ACCESS? TTRUE
   s" req r0-2 GET - 404 79 B " ACCESS? TTRUE
   s" req r0-3 - - 400 101 B " ACCESS? TTRUE
   s" req r0-4 POST /api/uploads 413 109 B " ACCESS? TTRUE
   s" req r0-5 POST /api/body-probe taken " ACCESS? TTRUE
   s" req r0-6 HEAD - 404 0 B " ACCESS? TTRUE
   s" req r0-7 POST /api/uploads 413 109 B " ACCESS? TTRUE
   s" req r0-8 POST /api/uploads unanswered " ACCESS? TTRUE
   ERR$ s" secret" STR:CONTAINS? TFALSE ;


$C0000201 constant TEST-NET-1     \ 192.0.2.1, reserved for documentation: no host holds it

variable HELD
variable HELD-PORT
variable REJECTED-ADDRESS
variable REJECTED-PORT
variable REJECTED-CODE


: HOLD ( -- )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N HELD ! ENDOF
      failed OF drop E-BOOM throw ENDOF
   ;MATCH
   HELD @ TCP4:>LISTENER 1 TCP4:LISTEN DROP-TCP-STATUS
   HELD @ TCP4:>LISTENER TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N HELD-PORT ! drop ENDOF
      failed OF drop E-BOOM throw ENDOF
   ;MATCH ;


: START-REJECTED ( -- )
   [: REJECTED-ADDRESS @ REJECTED-PORT @ ONE-WORKER IDLE-MS SERVE-ON ;]
   catch REJECTED-CODE ! ;


\ A start at that address and port with fd 2 captured, then the want text: the
\ line's part after the stamp, up to the errno, built in the string builder
\ once the capture and the start no longer use it.
: REJECTED-START ( n n str -- ) {: address:n port:n dotted:str :}
   address REJECTED-ADDRESS !
   port REJECTED-PORT !
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: START-REJECTED ;] [: STDERR:;CAPTURE ;] finally
   READ-STDERR
   SB-RESET
   s"  error http: bind to " SB-APPEND
   dotted SB-APPEND
   s" :" SB-APPEND  port FMT:SB-U
   s"  failed, errno " SB-APPEND ;


: REJECTED-LINE? ( -- bool )
   ERR$ {: err:str :}
   SB$ {: want:str :}
   DATE:TIME-LEN want STR:LEN + {: head:n :}
   err STR:LEN head 2 + < if false exit then
   err STR:DATA DATE:TIME-LEN + want STR:LEN >str
   want STR:= 0= if false exit then
   err S\" \n" STR:ENDS-WITH? 0= if false exit then
   err STR:DATA head + err STR:LEN head - 1- >str STR:DIGITS? ;


: REJECTED-LISTEN-CASE ( -- )
   HOLD
   LOOPBACK HELD-PORT @ s" 127.0.0.1" REJECTED-START
   ERR$ s" error http:" STR:COUNT-SUB 1 T=
   REJECTED-LINE? TTRUE
   REJECTED-CODE @ E-HTTP-SOCKET T=
   HTTP:RUNNING? TFALSE
   TEST-NET-1 HELD-PORT @ s" 192.0.2.1" REJECTED-START
   ERR$ s" error http:" STR:COUNT-SUB 1 T=
   REJECTED-LINE? TTRUE
   REJECTED-CODE @ E-HTTP-SOCKET T=
   HTTP:RUNNING? TFALSE
   HELD @ TCP4:>LISTENER TCP4:CLOSE-LISTENER DROP-TCP-STATUS ;


\ On Linux a listening socket shut down fails its next accept with EINVAL, which
\ breaks the listener: it ends its own body and STOP finds only the workers.
: BROKEN-LISTENER ( -- )
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   HTTP-TEST:LISTEN-FD FD>N OS-SOCKET:SHUT-RDWR OS-SOCKET:SHUTDOWN 0 T=
   [: HTTP:ENDED-TASKS 0 > ;] TEST-WAIT:POLL
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T= ;


: BROKEN-LISTENER-CASE ( -- )
   s" a listener whose accept breaks logs its errno" T-LABEL
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: BROKEN-LISTENER ;] [: STDERR:;CAPTURE ;] finally
   HTTP:RUNNING? TFALSE
   READ-STDERR
   ERR$ s\"  error http: listener stopped, accept failed, errno 22\n"
   STR:CONTAINS? TTRUE
   ERR$ s" error http:" STR:COUNT-SUB 1 T= ;


: SAID ( str -- ) HTTP:E-WORKERS REASON:TEXT$ swap T$= ;


: WORKERS-SAID ( n -- )
   {: count:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   s" HTTP:START's workers " text VEC:APPEND
   count FMT:INT$ text VEC:APPEND
   s" : expected 1 to " text VEC:APPEND
   HTTP:MAX-WORKERS FMT:INT$ text VEC:APPEND
   s" ; give how many request workers to run" text VEC:APPEND
   text VEC:BYTES SAID
   text VEC:DELETE ;

\ A worker count outside 1 to MAX-WORKERS and an idle deadline under 1 ms are
\ each rejected before anything opens, with the setting, its value and the fix.
: SETTINGS-CASE ( -- )
   [: LOOPBACK 0 0 IDLE-MS SERVE-ON ;] HTTP:E-WORKERS TTHROWSQ
   0 WORKERS-SAID
   [: LOOPBACK 0 HTTP:MAX-WORKERS 1+ IDLE-MS SERVE-ON ;] HTTP:E-WORKERS TTHROWSQ
   HTTP:MAX-WORKERS 1+ WORKERS-SAID
   [: LOOPBACK 0 ONE-WORKER 0 SERVE-ON ;] HTTP:E-WORKERS TTHROWSQ
   s" HTTP:START's idle 0 ms: expected at least 1 ms; give how long a connection may stay silent, 1 ms or more"
   SAID
   HTTP:RUNNING? TFALSE
   s" a fresh load's stop grace" T-LABEL
   HTTP-TEST:STOP-GRACE DEFAULT-GRACE-MS T= ;


40 constant BIG-DIRS
80 constant LONG-NAMES
$78 constant LONG-NAME-BYTES
$400001 constant BIG-FILE-BYTES
BIG-DIRS 2 * LONG-NAMES + 1+ constant BIG-FILES


: TREE$ ( -- str )
   TREE-BUF TREE-U @ SPAN:TAKE SPAN:$ ;


: NEW-TREE ( -- )
   s" http-static" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir TREE-BUF SPAN:COPY
   dir STR:LEN TREE-U ! ;


: TREE-UNDER ( str -- n ) {: name:str :}
   TREE$ name PATH-BUF FS:JOIN-PATH ;


: SB-FILE ( -- )
   SB$ TREE-UNDER {: len:n :}
   PATH-BUF len >str SB$ FS:WRITE-ALL ;


: BIG-DIR ( n -- ) {: d:n :}
   SB-RESET s" d" SB-APPEND d FMT:SB-U
   SB$ TREE-UNDER {: len:n :}
   PATH-BUF len >str FS:MAKE-DIR
   2 0 do
      SB-RESET s" d" SB-APPEND d FMT:SB-U s" /f" SB-APPEND i FMT:SB-U
      s" .txt" SB-APPEND SB-FILE
   loop ;


: LONG-NAME ( n -- ) {: k:n :}
   SB-RESET s" names/" SB-APPEND k FMT:SB-U
   begin SB$ STR:LEN LONG-NAME-BYTES 6 + < while $78 SB-APPEND-C repeat
   SB-FILE ;


: BIG-FILE ( -- )
   BIG-FILE-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN {: big :}
   s" big.bin" TREE-UNDER {: len:n :}
   PATH-BUF len >str big SPAN:$ FS:WRITE-ALL
   big MEM:FREE-SPAN ;


: MAKE-BIG ( -- )
   NEW-TREE
   BIG-DIRS 0 do i BIG-DIR loop
   s" names" TREE-UNDER {: len:n :}
   PATH-BUF len >str FS:MAKE-DIR
   LONG-NAMES 0 do i LONG-NAME loop
   BIG-FILE ;


: BIG-TREE-CASE ( -- )
   TRACE-RESET
   MAKE-BIG
   TREE$ HTTP:STATIC-ROOT
   s" every file of a tree past the former bounds" T-LABEL
   HTTP:STATIC-COUNT BIG-FILES T=
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s" GET" s" /d0/f0.txt" FETCH 200 T=
   RES$ s" d0/f0.txt" T$=
   s" a file in the last directory" T-LABEL
   s" GET" s" /d39/f1.txt" FETCH 200 T=
   RES$ s" d39/f1.txt" T$=
   s" a file over 4 MiB" T-LABEL
   s\" HEAD /big.bin HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" Content-Length: 4194305\r\n" HAS? TTRUE
   HTTP:STOP
   HTTP:STATIC-COUNT 0 T=
   TREE$ FS:REMOVE-TREE ;


\ A directory whose identity matches an ancestor's is a cycle and rejects the
\ root; links that reach a directory by another path are served under it.

: TREE-FILE ( str str -- ) {: name:str text:str :}
   name TREE-UNDER {: len:n :}
   PATH-BUF len >str text FS:WRITE-ALL ;


: TREE-DIR ( str -- )
   TREE-UNDER {: len:n :}
   PATH-BUF len >str FS:MAKE-DIR ;


: TREE-LINK ( str str -- ) {: target:str name:str :}
   name TREE-UNDER {: len:n :}
   target PATH-BUF len >str FS:MAKE-SYMLINK ;


: CYCLE-REJECTED ( -- )
   [: TREE$ HTTP:STATIC-ROOT ;] HTTP:E-STATIC TTHROWSQ
   HTTP:STATIC-COUNT 0 T=
   TREE$ FS:REMOVE-TREE
   NEW-TREE
   s" index.html" INDEX-TEXT$ TREE-FILE
   TREE$ HTTP:STATIC-ROOT
   HTTP:STATIC-COUNT 1 T=
   HTTP:STATIC-CLOSE
   TREE$ FS:REMOVE-TREE ;


: SELF-LINK-CASE ( -- )
   s" a link to the root is a cycle" T-LABEL
   NEW-TREE
   s" index.html" INDEX-TEXT$ TREE-FILE
   \ One level down, so the root's file loads before the cycle in any listing order.
   s" d" TREE-DIR
   s" .." s" d/a" TREE-LINK
   CYCLE-REJECTED ;


: TWO-SELF-LINKS-CASE ( -- )
   s" two links to the root are rejected, not walked" T-LABEL
   NEW-TREE
   s" index.html" INDEX-TEXT$ TREE-FILE
   s" ." s" a" TREE-LINK
   s" ." s" b" TREE-LINK
   CYCLE-REJECTED ;


: LINKED-TREE-CASE ( -- )
   TRACE-RESET
   NEW-TREE
   s" site" TREE-DIR
   s" elsewhere" TREE-DIR
   s" site/real" TREE-DIR
   s" site/index.html" INDEX-TEXT$ TREE-FILE
   s" elsewhere/page.txt" s" page" TREE-FILE
   s" site/real/x.txt" s" x" TREE-FILE
   s" ../elsewhere" s" site/linked" TREE-LINK
   s" real" s" site/one" TREE-LINK
   s" real" s" site/two" TREE-LINK
   s" site" TREE-UNDER {: len:n :}
   PATH-BUF len >str HTTP:STATIC-ROOT
   s" every file reached through a link that is no cycle" T-LABEL
   HTTP:STATIC-COUNT 5 T=
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   s" a symlinked directory is served under its link's path" T-LABEL
   s" GET" s" /linked/page.txt" FETCH 200 T=
   RES$ s" page" T$=
   s" two links to one sibling directory both serve" T-LABEL
   s" GET" s" /one/x.txt" FETCH 200 T=
   RES$ s" x" T$=
   s" GET" s" /two/x.txt" FETCH 200 T=
   RES$ s" x" T$=
   HTTP:STOP
   HTTP:STATIC-COUNT 0 T=
   TREE$ FS:REMOVE-TREE ;


variable LATER-U
variable LATER-STATUS             \ the status REPLY answers with
variable LATER-GONE               \ the peer closes before the task answers
variable LATER-TAKEN
variable LATER-ID-FLAG
variable LATER-GO
variable LATER-RESULT             \ 1 when REPLY answered true, 2 when false
variable LATER-SLOT-CODE
variable LATER-LONG               \ the content type is past the builder's room
variable LATER-CODE               \ what the task's answer threw
TYPED-VARIABLE LATER-WAY [ -- ]   \ how the task answers
1 TYPED-BUFFER LATER-CONN TCP4:connection
TASK:MIN-STACK TASK:TASK LATER-TASK
$40 constant LATER-CAP
LATER-CAP SPAN-BUFFER: LATER-BUF
SB-CAP SPAN-BUFFER: LONG-TYPE
variable LATER-ID-U
ID-CAP SPAN-BUFFER: LATER-ID-BUF
$100 constant LATER-WANT-CAP      \ room for one whole expected answer
variable LATER-WANT-U
LATER-WANT-CAP SPAN-BUFFER: LATER-WANT-BUF


: LATER$ ( -- str )
   LATER-BUF LATER-U @ SPAN:TAKE SPAN:$ ;


: LATER-ID$ ( -- str )
   LATER-ID-BUF LATER-ID-U @ SPAN:TAKE SPAN:$ ;


\ True once a write fails: the reset an end that has closed sends back.
: RESET-SEEN? ( TCP4:connection -- bool )
   s" x" TCP4:WRITE
   MATCH TCP4:status
      ok OF false ENDOF
      failed OF drop true ENDOF
   ;MATCH ;


: LATER-TYPE$ ( -- str )
   LATER-LONG @ 0<> if LONG-TYPE SPAN:$ exit then
   s" application/json" ;


: LATER-REPLY ( -- )
   0 LATER-CONN @ LATER-ID$
   LATER-STATUS @ LATER-TYPE$ LATER$ HTTP:REPLY
   if 1 else 2 then LATER-RESULT ! ;


: LATER-WRITE ( -- )
   0 LATER-CONN @ s" later" TCP4:WRITE DROP-TCP-STATUS
   0 LATER-CONN @ TCP4:CLOSE DROP-TCP-STATUS ;


: LATER-ANSWER ( -- )
   [: HTTP:WORKER-SLOT drop ;] catch LATER-SLOT-CODE !
   [: LATER-GO @ 0<> ;] TEST-WAIT:POLL
   LATER-GONE @ 0<> if
      0 LATER-CONN @ [: dup RESET-SEEN? ;] TEST-WAIT:POLL
      drop
   then
   LATER-WAY @ catch LATER-CODE ! ;


\ The request's body and id are the answer's, copied out: both end with the
\ handler.
: LATER ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:BODY$ {: bytes:str :}
   bytes LATER-BUF SPAN:COPY
   bytes STR:LEN LATER-U !
   answer HTTP:REQUEST-ID$ {: id:str :}
   id LATER-ID-BUF SPAN:COPY
   id STR:LEN LATER-ID-U !
   asked HTTP:TAKE-OVER drop 0 LATER-CONN !
   HTTP:CURRENT-ID$ bool>n LATER-ID-FLAG ! drop
   [: LATER-ANSWER ;] LATER-TASK TASK:ACTIVATE
   1 LATER-TAKEN ! ;


: LATER-ROUTE ( -- )
   s" POST" s" /api/later" [: LATER ;] HTTP:ROUTE ;


: LATER-ASK ( [ -- ] -- TCP4:connection )
   LATER-WAY !
   0 LATER-TAKEN !
   0 LATER-GO !
   0 LATER-GONE !
   0 LATER-RESULT !
   0 LATER-LONG !
   0 LATER-CODE !
   RAW-OPEN {: conn:TCP4:connection :}
   conn S\" POST /api/later HTTP/1.1\r\nHost: x\r\nContent-Length: 14\r\n\r\n{\qlater\q:true}"
   RAW-SEND
   [: LATER-TAKEN @ 0<> ;] TEST-WAIT:POLL
   conn ;


\ The task answers with REPLY and this status.
: REPLY-ASK ( n -- TCP4:connection )
   LATER-STATUS !
   [: LATER-REPLY ;] LATER-ASK ;


: LATER-WANT+ ( str -- ) {: s:str :}
   s LATER-WANT-BUF LATER-WANT-U @ SPAN:SKIP SPAN:COPY
   s STR:LEN LATER-WANT-U +! ;


\ The answer whose bytes are the first string, the request's id, the second.
: LATER-WANT$ ( str str -- str ) {: head:str tail:str :}
   0 LATER-WANT-U !
   head LATER-WANT+
   LATER-ID$ LATER-WANT+
   tail LATER-WANT+
   LATER-WANT-BUF LATER-WANT-U @ SPAN:TAKE SPAN:$ ;


: LATER-OK$ ( -- str )
   S\" HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nRequest-Id: "
   S\" \r\nContent-Length: 14\r\nConnection: close\r\n\r\n{\qlater\q:true}"
   LATER-WANT$ ;


: LATER-EMPTY$ ( -- str )
   S\" HTTP/1.1 204 No Content\r\nContent-Type: application/json\r\nRequest-Id: "
   S\" \r\nConnection: close\r\n\r\n" LATER-WANT$ ;


: TAKE-OVER-CASE ( -- )
   [: LATER-WRITE ;] LATER-ASK {: conn:TCP4:connection :}
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   S\" {\qservice\q:\qhttp-test\q}" RAW-ASK TTRUE
   1 LATER-GO !
   conn s" later" RAW-COLLECT TTRUE
   RES$ s" later" T$=
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   LATER-TASK TASK-AWAIT
   s" WORKER-SLOT on a task that is no worker" T-LABEL
   LATER-SLOT-CODE @ HTTP:E-HANDLE T= ;


\ A 204 answer carries no length and none of the body it was given.
: NO-CONTENT-CASE ( -- )
   s" REPLY 204 sends no length and no body" T-LABEL
   204 REPLY-ASK {: conn:TCP4:connection :}
   1 LATER-GO !
   conn LATER-EMPTY$ RAW-COLLECT TTRUE
   RES$ LATER-EMPTY$ T$=
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   LATER-TASK TASK-AWAIT
   LATER-RESULT @ 1 T= ;


\ A peer that reset the connection before its answer: REPLY answers false.
: GONE-PEER-CASE ( -- )
   s" REPLY to a peer that reset answers false" T-LABEL
   200 REPLY-ASK {: conn:TCP4:connection :}
   1 LATER-GONE !
   conn TCP4:CLOSE DROP-TCP-STATUS
   1 LATER-GO !
   LATER-TASK TASK-AWAIT
   LATER-RESULT @ 2 T= ;


\ A content type past the task's string builder throws, and REPLY still closes.
: LONG-TYPE-CASE ( -- )
   s" REPLY past the string builder throws and closes" T-LABEL
   200 REPLY-ASK {: conn:TCP4:connection :}
   1 LATER-LONG !
   1 LATER-GO !
   LATER-TASK TASK-AWAIT
   LATER-CODE @ E-STR-CAPACITY T=
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ A task halted while REPLY lingers on a peer that keeps its end open still
\ closes the connection. The half-close before the linger already ended the
\ peer's stream, so the reset its writes meet is what shows the close.
: HALTED-REPLY-CASE ( -- )
   s" a halted REPLY still closes the connection" T-LABEL
   200 REPLY-ASK {: conn:TCP4:connection :}
   1 LATER-GO !
   conn LATER-OK$ RAW-COLLECT TTRUE
   LATER-TASK TASK:HALT
   LATER-TASK TASK-AWAIT
   LATER-RESULT @ 0 T=
   conn [: dup RESET-SEEN? ;] TEST-WAIT:POLL
   TCP4:CLOSE DROP-TCP-STATUS ;


: TAKE-OVER-CASES ( -- )
   TAKE-OVER-CASE
   NO-CONTENT-CASE
   GONE-PEER-CASE
   LONG-TYPE-CASE
   HALTED-REPLY-CASE
   LATER-TASK TASK:KILL ;


: LOGGED-REPLY ( -- )
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   200 REPLY-ASK {: conn:TCP4:connection :}
   1 LATER-GO !
   conn LATER-OK$ RAW-COLLECT TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   LATER-TASK TASK-AWAIT
   HTTP:STOP ;


\ LOG is set only while no server runs, so this case runs its own server.
: REPLY-LOG-CASE ( -- )
   s" a REPLY answer's Request-Id is its access line's id" T-LABEL
   HTTP:LOG
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LOGGED-REPLY ;]
   [: STDERR:;CAPTURE HTTP-TEST:UNLOG LATER-TASK TASK:KILL ;] finally
   READ-STDERR
   LATER-ID$ s" r0-1" T$=
   s" req r0-1 POST /api/later taken " ACCESS? TTRUE ;


1 constant SAW-GONE               \ the client's close was seen
2 constant SAW-THERE              \ the bound passed with the client still there
5 constant WATCH-STEP-MS
100 constant THERE-MS             \ through which the client stays
variable WATCH-MS                 \ each watch's bound; 0 watches with none
variable FIRST-SEEN
variable WATCH-SEEN
variable WATCH-ENTERED
variable BODY-SENT

: WATCH ( HTTP:request -- n ) {: asked:HTTP:request :}
   mono-ns WATCH-MS @ NS-PER-MS * + {: deadline:n :}
   begin
      asked HTTP:CLIENT-GONE? if SAW-GONE exit then
      WATCH-MS @ 0<> mono-ns deadline >= and if SAW-THERE exit then
      WATCH-STEP-MS >MS TASK:SLEEP
   again ;


\ A bounded handler watches once before the client sends its body; the last
\ watch runs while that body waits unread, and the echo then reads it.
: WATCH-CLIENT ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   1 WATCH-ENTERED !
   WATCH-MS @ 0<> if asked WATCH FIRST-SEEN ! then
   [: BODY-SENT @ 0<> ;] TEST-WAIT:POLL
   asked WATCH WATCH-SEEN !
   asked answer ECHO ;


: WATCH-ROUTE ( -- )
   s" POST" s" /api/watch" [: WATCH-CLIENT ;] HTTP:ROUTE ;


: WATCH-RESET ( n -- )
   WATCH-MS !
   0 FIRST-SEEN !
   0 WATCH-SEEN !
   0 WATCH-ENTERED !
   0 BODY-SENT ! ;


: WATCH-AWAIT ( -- )
   [: WATCH-SEEN @ 0<> ;] TEST-WAIT:POLL ;


: CLIENT-CLOSED-CASE ( -- )
   s" CLIENT-GONE? sees a client that closed behind unread bytes" T-LABEL
   0 WATCH-RESET
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/watch HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n" RAW-SEND
   [: WATCH-ENTERED @ 0<> ;] TEST-WAIT:POLL
   conn s" ok" RAW-SEND
   conn TCP4:CLOSE DROP-TCP-STATUS
   1 BODY-SENT !
   WATCH-AWAIT
   WATCH-SEEN @ SAW-GONE T= ;


: CLIENT-THERE-CASE ( -- )
   s" CLIENT-GONE? keeps a connected client and its bytes" T-LABEL
   THERE-MS WATCH-RESET
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/watch HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" RAW-SEND
   [: FIRST-SEEN @ 0<> ;] TEST-WAIT:POLL
   conn s" ok" RAW-SEND
   1 BODY-SENT !
   WATCH-AWAIT
   FIRST-SEEN @ SAW-THERE T=
   WATCH-SEEN @ SAW-THERE T=
   conn S\" {\qbytes\q:2}" RAW-COLLECT TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS ;


: CLIENT-GONE-CASES ( -- )
   CLIENT-CLOSED-CASE
   CLIENT-THERE-CASE ;


variable CALL-ARG                 \ what the submitted call was given
variable CALL-CODE                \ what WORKER-SLOT threw there
variable CALL-SLOT                \ and the slot it gave
variable CALL-DONE

: NOTE-CALL ( n -- )
   CALL-ARG !
   [: HTTP:WORKER-SLOT CALL-SLOT ! ;] catch CALL-CODE !
   1 CALL-DONE atomic! ;


\ A call submitted from a task that is no worker runs on the server's one.
: SUBMIT-CASE ( -- )
   0 CALL-DONE atomic!
   -1 CALL-CODE !
   -1 CALL-SLOT !
   42 [: NOTE-CALL ;] HTTP:SUBMIT
   [: CALL-DONE atomic@ 0<> ;] TEST-WAIT:POLL
   s" SUBMIT runs its call on a worker" T-LABEL
   CALL-ARG @ 42 T=
   CALL-CODE @ 0 T=
   CALL-SLOT @ 0 T=
   s" CURRENT-ID$ after TAKE-OVER, on the handler's worker, is true" T-LABEL
   LATER-ID-FLAG @ 0<> TTRUE ;


: ID-FIELDS ( -- str str str )
   RES$ {: res:str :}
   res STR:SPACE 0 STR:SPLIT-NEXT drop {: one:str at:n :}
   res STR:SPACE at STR:SPLIT-NEXT drop {: two:str third:n :}
   one two
   res STR:SPACE third STR:SPLIT-NEXT 2drop ;


: SERVED-ID-CASE ( -- )
   s" CURRENT-ID$ on the serving worker is its request's id" T-LABEL
   s" GET" s" /api/current-id" FETCH 200 T=
   ID-FIELDS {: id:str flag:str req:str :}
   flag s" 1" T$=
   id req T$=
   req STR:LEN 0 > TTRUE ;


: OWN-TASK-ID-CASE ( -- )
   s" CURRENT-ID$ on a task that is no worker is empty and false" T-LABEL
   HTTP:CURRENT-ID$ TFALSE s" " T$= ;


variable CALL-ID-N                \ CURRENT-ID$'s length in the submitted call
variable CALL-ID-FLAG             \ and its flag, as bool>n

: NOTE-ID ( n -- )
   drop
   HTTP:CURRENT-ID$ bool>n CALL-ID-FLAG ! STR:LEN CALL-ID-N !
   1 CALL-DONE atomic! ;


: SUBMIT-ID-CASE ( -- )
   0 CALL-DONE atomic!
   -1 CALL-ID-N !
   -1 CALL-ID-FLAG !
   0 [: NOTE-ID ;] HTTP:SUBMIT
   [: CALL-DONE atomic@ 0<> ;] TEST-WAIT:POLL
   s" CURRENT-ID$ in a SUBMIT call is empty and false" T-LABEL
   CALL-ID-N @ 0 T=
   CALL-ID-FLAG @ 0 T= ;


: CURRENT-ID-CASES ( -- )
   SERVED-ID-CASE
   OWN-TASK-ID-CASE
   SUBMIT-ID-CASE ;


2 TYPED-BUFFER IDLE-CONN TCP4:connection
variable CALL-HUNG                \ whether either had hung up, as bool>n

\ Records, as the call runs, whether either kept connection has hung up: a
\ worker held in its IDLE-MS wait closes its connection before the call.
: STAMP-CALL ( n -- )
   drop
   0 IDLE-CONN @ TCP4:HUNG-UP? 1 IDLE-CONN @ TCP4:HUNG-UP? or
   bool>n CALL-HUNG !
   1 CALL-DONE atomic! ;


\ Two workers, each having answered a peer that keeps its connection open and
\ says nothing more: a call queued then runs while both connections are open.
: IDLE-CALL-CASE ( -- )
   TRACE-RESET
   LOOPBACK 0 TWO-WORKERS IDLE-MS SERVE-ON
   RAW-OPEN {: one:TCP4:connection :}
   RAW-OPEN {: two:TCP4:connection :}
   one PING-KEPT
   two PING-KEPT
   one 0 IDLE-CONN !
   two 1 IDLE-CONN !
   0 CALL-DONE atomic!
   -1 CALL-HUNG !
   0 [: STAMP-CALL ;] HTTP:SUBMIT
   [: CALL-DONE atomic@ 0<> ;] TEST-WAIT:POLL
   s" a call runs while both idle keep-alive connections are open" T-LABEL
   CALL-HUNG @ 0 T=
   one TCP4:CLOSE DROP-TCP-STATUS
   two TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T= ;


\ The address-space limit: Linux rejects a fresh mapping past it, so only
\ Linux runs the listener-throw case.
HB-TARGET-LINUX? [if]
variable SAVED-AS                 \ the soft limit the case restores
$1000 constant STATUS-CAP
STATUS-CAP SPAN-BUFFER: STATUS-BUF
\ Calls queued before the limit: the queue's next growth then maps 1 MiB a
\ column, past AS-HEADROOM, which still holds a log line's room.
$10000 constant FILL-CALLS
FILL-CALLS cells constant AS-HEADROOM

: AS-SOFT! ( n -- )
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET nip
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:SET ;

: AS-LIMIT! ( n -- ) {: soft:n :}
   [: soft AS-SOFT! ;] catch 0 T= ;


\ The bytes this process has mapped: /proc/self/statm's first field times the page size.
: MAPPED-BYTES ( -- n )
   s" /proc/self/statm" STATUS-BUF SPAN:$ str> FS:READ-ALL {: got:n :}
   STATUS-BUF got SPAN:TAKE SPAN:$ STR:SPACE 0 STR:SPLIT-NEXT 2drop
   STR:PARSE-POS MATCH option
      some OF ENDOF
      none OF 0 ENDOF
   ;MATCH OS-MEMORY:PAGE-SIZE * ;


: HELD-CALL ( n -- )
   drop
   1 CALL-DONE atomic!
   GATE TASK:WAIT-SEM ;


: NO-CALL ( n -- ) drop ;


\ Calls queued until one is rejected: its code.
: SUBMIT-UNTIL-REJECTED ( -- n )
   begin
      [: 0 [: NO-CALL ;] HTTP:SUBMIT ;] catch dup 0=
   while
      drop
   repeat ;


$3E8 constant SHUT-WAIT-MS        \ far past a loopback close made before the wait


\ The server closed the connection before the deadline, rather than leaving it
\ open with nothing to read.
: CLOSED-BY-SERVER? ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   conn SHUT-WAIT-MS >MS TCP4:READABLE-WITHIN?
   MATCH TCP4:ready-result
      ready OF conn CLOSED-WITHIN? ENDOF
      idle OF false ENDOF
      failed OF drop false ENDOF
   ;MATCH ;


\ Under the limit the peer's queueing is rejected: the job queue is full of
\ calls the one worker, held, has not taken, and its growth maps past it.
\ The listener closes the peer's connection before it leaves.
: LIMITED-PEER ( -- )
   MAPPED-BYTES {: mapped:n :}
   mapped 0 > TTRUE
   mapped AS-HEADROOM + AS-LIMIT!
   SUBMIT-UNTIL-REJECTED E-MEM-MAP T=
   RAW-OPEN {: peer:TCP4:connection :}
   [: HTTP-TEST:LEFT 0 > ;] TEST-WAIT:POLL
   peer CLOSED-BY-SERVER? TTRUE
   peer TCP4:CLOSE DROP-TCP-STATUS ;


: THROWING-LISTENER ( -- )
   0 GATE TASK:SEMAPHORE-INIT
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   0 CALL-DONE atomic!
   0 [: HELD-CALL ;] HTTP:SUBMIT
   [: CALL-DONE atomic@ 0<> ;] TEST-WAIT:POLL
   FILL-CALLS 0 ?do 0 [: NO-CALL ;] HTTP:SUBMIT loop
   [: OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET drop SAVED-AS ! ;] catch 0 T=
   [: LIMITED-PEER ;] [: SAVED-AS @ AS-LIMIT! ;] finally
   GATE TASK:SIGNAL-SEM
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL 1- T=
   GATE TASK:SEMAPHORE-DESTROY ;


: LISTENER-THROW-CASE ( -- )
   s" a listener that stops by a throw logs its code" T-LABEL
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: THROWING-LISTENER ;] [: STDERR:;CAPTURE ;] finally
   HTTP:RUNNING? TFALSE
   READ-STDERR
   ERR$ s"  error http: listener stopped, throw -3201 "
   STR:CONTAINS? TTRUE ;
[then]
HB-TARGET-LINUX? 0= [if]
: LISTENER-THROW-CASE ( -- ) ;
[then]


: LIFECYCLE ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW RES !
   RES @ RES-CAP VEC:RESERVE
   SETTINGS-CASE
   MAKE-STATIC
   ROUTE-COVER-CASES
   INSTALL-ROUTES
   LATER-ROUTE
   WATCH-ROUTE
   INSTALL-HOOKS
   0 SCRIPT-U !
   ROOT$ HTTP:STATIC-ROOT
   HTTP:STATIC-COUNT 2 T=
   LOOPBACK 0 ONE-WORKER IDLE-MS SERVE-ON
   HTTP:PORT 0 > TTRUE
   JSON-CASES
   REJECTION-CASES
   REASON-CASES
   ERROR-HEADER-CASE
   FAULT-CASE
   BIG-JSON-CASE
   HUGE-JSON-CASE
   MANY-HEADERS-CASE
   LONG-SEGMENT-CASE
   STATIC-CASES
   MALFORMED-CASE
   CONTROL-VALUE-CASE
   HOST-CASE
   BIG-HEADER-CASE
   BIG-BODY-CASE
   OVER-BODY-CASE
   LONG-SEGMENT-BODY-CASE
   CODING-CASE
   CHUNKED-CASE
   UNREAD-BODY-CASE
   CONTINUE-CASES
   SWALLOW-CASE
   BODY-PROBE-CASE
   KEEP-ALIVE-CASE
   CLOSE-CASE
   HEAD-CASE
   IDLE-CASE
   PARKED-REQUEST-CASE
   LATE-HEAD-CASE
   WRITER-RECOVERY-CASE
   SPLIT-HEAD-CASE
   HOOK-LIVE-CASES
   ROUTE-LIVE-CASES
   SERVING-CASE
   TAKE-OVER-CASES
   CLIENT-GONE-CASES
   SUBMIT-CASE
   CURRENT-ID-CASES
   PARAM-CASES
   COOKIE-CASE
   \ Last: their requests would lengthen the ids the transcript pins.
   HOST-PROPERTY
   CHUNK-SIZE-PROPERTY
   HTTP:STOP
   HTTP:ENDED-TASKS HTTP:TASK-TOTAL T=
   HTTP:KILLED-TASKS 0 T=
   HTTP:RUNNING? TFALSE
   HOOK-TRACE-CASES
   LARGE-BODY-CASES
   ROUTE-CAP-CASES
   KEEP-ALIVE-TIMEOUT-CASE
   BODY-TIMEOUT-CASES
   POLICY-CASES
   TRANSCRIPT-CASE
   BIG-TREE-CASE
   SELF-LINK-CASE
   TWO-SELF-LINKS-CASE
   LINKED-TREE-CASE
   PARKED-WORKER-CASE
   SATURATED-STOP-CASE
   IDLE-STOP-CASE
   FULL-PARKING-CASE
   IDLE-CALL-CASE
   FULL-QUEUE-CASE
   SENDING-PEER-CASE
   FLOOD-CASE
   ACCESS-LOG-CASE
   REPLY-LOG-CASE
   ERROR-HOOK-CASE
   LISTENER-THROW-CASE
   HB-TARGET-LINUX? if BROKEN-LISTENER-CASE then
   REJECTED-LISTEN-CASE
   SETUP-REJECTION-CASE
   THROWING-HOOK-CASE
   GATED-HOOK-CASE
   RES @ VEC:DELETE
   ROOT$ FS:REMOVE-TREE ;


T-RESET
LIFECYCLE
FS:CLEANUP-RUN
T-REPORT
s" http-test: ok" type LF emit

;package
