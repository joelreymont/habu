\ http-test.f - the HTTP/1.1 server answered over a real loopback port.
\ CURL is the client for ordinary responses; raw TCP4 sends what a well-behaved
\ client cannot and reads heads CURL does not hand back. A pinned raw head is
\ compared whole through a file in a temporary directory.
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
require src/lib/test/socket.f
require src/lib/prelude.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/fs-lock.f
require src/lib/ffi-abi.f
require src/lib/task.f
require src/lib/aio.f
require src/lib/os-socket.f
require src/lib/net/tcp4.f
require src/lib/net/unix.f
require src/os/env-base.f
require src/lib/net/curl.f
require src/lib/json.f
require src/lib/number/types.f
require src/lib/span.f
require src/lib/heap.f
require src/lib/allocator.f
require src/lib/vector.f
require src/lib/adt/nullable.f
require src/lib/memory.f
require src/lib/os-memory.f
require src/lib/time.f
HB-TARGET-LINUX? [if] require src/lib/os-limit.f [then]
HB-TARGET-LINUX? [if] require src/lib/fs-list.f [then]
require src/lib/net/http.f
require src/lib/fd.f
require src/lib/test/stderr.f
require src/lib/process.f
require src/lib/spawn.f
require src/lib/process-command.f
require src/lib/engine-candidate.f
require src/lib/json/write.f
require src/lib/json/value.f
require src/lib/reason.f
require src/lib/adt/result.f
require src/lib/property.f

\ Test-image hooks: TEST-PREOPEN initializes START-READY first, so the real
\ startup initializer rejects after the waker has opened.
package HTTP
public
: TEST-PREOPEN ( -- )
   0 START-READY TASK:SEMAPHORE-INIT ;

: TEST-UNINJECT ( -- )
   START-READY TASK:SEMAPHORE-DESTROY ;
;package

\ White-box reads no public word answers, defined into HTTP-TEST so HTTP's public
\ surface gains nothing.
package HTTP
: HTTP-TEST:TAKEN ( -- n )
   ACCEPTED-COUNT atomic@ ;
\ Connection tasks started since START.
: HTTP-TEST:STARTED ( -- n ) STARTED-COUNT atomic@ ;
\ The bytes a connection's start maps for its record's region.
: HTTP-TEST:SPAN-BYTES ( -- n ) SPAN-BYTES ;
\ The bytes of an answer's pieces that gather before they are sent.
: HTTP-TEST:ROOM ( -- n ) ROOM-CAP ;
: HTTP-TEST:STOP-GRACE! ( n -- ) STOP-GRACE-MS ! ;
: HTTP-TEST:REQUEST-LINGER! ( n -- ) REQUEST-LINGER-MS ! ;
: HTTP-TEST:STOP-GRACE ( -- n ) STOP-GRACE-MS @ ;
\ Tasks that have left since START, the listener among them.
: HTTP-TEST:LEFT ( -- n ) LEFT-COUNT atomic@ ;
\ Ends the grace of the stop under way, from another task than the stop's.
: HTTP-TEST:END-GRACE ( -- )
   0 STOP-GRACE-MS !
   HINT-STOPPER ;
\ The calling task's record: a handler or its task's exit cleanup reads it.
: HTTP-TEST:OWN-LATE-UNTAKEN? ( -- bool ) SELF-CONN LATE-LEFT@ UNTAKEN = ;
\ Bytes of its request's body the server has stored.
: HTTP-TEST:OWN-STORED ( -- n ) SELF-CONN BODY-U@ ;
\ The body timeout from now on, which a running server's body reads take at
\ their start and at each fill.
: HTTP-TEST:BODY-TIMEOUT! ( option<n> -- )
   BODY-TIMEOUT-MS ! ;
\ No body timeout, as before any BODY-TIMEOUT!: a body's window is IDLE-MS.
: HTTP-TEST:BODY-TIMEOUT-RESET ( -- )
   OPTION:NONE BODY-TIMEOUT-MS ! ;
\ Whether its socket holds bytes it has not read.
: HTTP-TEST:OWN-UNREAD? ( -- bool )
   SELF-CONN CONN-SERVING @ TCP4:UNREAD
   MATCH TCP4:queue-result
      queued OF BLEN>N 0 > ENDOF
      failed OF drop false ENDOF
   ;MATCH ;
\ Every wait for a request that begins from now on is bounded by n ms.
: HTTP-TEST:IDLE! ( n -- ) IDLE-MS ! ;
\ The rest read the newest live record, which the listener gives back once its
\ connection's task ends: the caller keeps that task from ending.
\ Its caller also keeps the request from ending: BODY-CLOSE deletes the vector
\ it reads.
: HTTP-TEST:BODY-TAKEN ( -- n )
   LIVE @ MATCH nullable
      none OF 0 ENDOF
      some OF BODY-U@ ENDOF
   ;MATCH ;
\ Bytes of its body read so far, those stored or those a drain dropped; 0 while
\ it is one of the first n connections accepted since START.
: HTTP-TEST:BODY-GOT ( n -- n ) {: first:n :}
   LIVE @ MATCH nullable
      none OF 0 ENDOF
      some OF dup CONN-NUMBER @ first >= if BODY-GOT else drop 0 then ENDOF
   ;MATCH ;
\ The end of its input window: each read raises it, and COMPACT lowers it when
\ it drops consumed bytes that follow the current head.
: HTTP-TEST:HEAD-TAKEN ( -- n )
   LIVE @ MATCH nullable
      none OF 0 ENDOF
      some OF IN-U@ ENDOF
   ;MATCH ;
\ Whether every connection's record has been given back.
: HTTP-TEST:NONE-LIVE? ( -- bool )
   LIVE @ MATCH nullable
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH ;
\ The listening socket, whose send buffer each connection it accepts copies.
: HTTP-TEST:LISTEN-FD ( -- fd ) LISTENER@ TCP4:LISTENER-FD ;
\ LOG has no public undoing: the cases after ACCESS-LOG-CASE run without it.
: HTTP-TEST:UNLOG ( -- ) 0 LOGGING ! ;
\ The record of the last request REFUSE answered, none until it runs; the
\ caller keeps that connection open while it reads the record, and that request
\ from ending while it reads what the request stored.
TYPED-VARIABLE REFUSER nullable<conn>
: HTTP-TEST:UNMARK ( -- ) NULLABLE:NONE REFUSER ! ;
: HTTP-TEST:MARK ( -- ) SELF-CONN NULLABLE:SOME REFUSER ! ;
: HTTP-TEST:REFUSED? ( -- bool )
   REFUSER @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;
\ Bytes of that request's body the server has read.
: HTTP-TEST:REFUSED-BODY ( -- n )
   REFUSER @ MATCH nullable
      none OF 0 ENDOF
      some OF BODY-GOT ENDOF
   ;MATCH ;
\ Bytes of that request's body the server has stored, which a drain leaves 0,
\ read while that request has not ended.
: HTTP-TEST:REFUSED-STORED ( -- n )
   REFUSER @ MATCH nullable
      none OF 0 ENDOF
      some OF BODY-U@ ENDOF
   ;MATCH ;
;package

package HTTP-TEST

private

$7F000001 constant LOOPBACK
$1F4 constant IDLE-MS             \ short: IDLE-CASE waits it out
\ The largest body timeout, as a head, body or idle deadline: past every stop's
\ bound, so a read it would end is ended by the stop or killed, never by it.
$7FFFFFFF constant FAR-MS
$3000 constant REQ-CAP
$2800 constant BIG-HEADER-BYTES
64000 constant LONG-TARGET-BYTES
LONG-TARGET-BYTES $1000 + constant RES-CAP   \ room for the target echoed whole
300000 constant LONG-RUN-BYTES    \ a call per byte overruns an 8 MiB stack
100 constant PIPELINED            \ pairs of requests, whose answers RES-CAP holds
$41 constant FILL-BYTE
$80 constant ETAG-CAP
$200001 constant LARGE-CAP        \ odd, and past 1 MiB
$100000 constant LARGE-CHUNK
3600500 constant PART-IDLE-MS      \ not whole seconds: a kept answer states 3600
$2000 constant SCRIPT-CAP
10 constant LF
$2F constant SLASH
$2E constant DOT-BYTE
\ This file's own fixture throws, outside every lib block; E-BOOM is declared
\ so that a request-failure line names it.
-9990 s" the http test threw it" ERROR:CODE E-BOOM
-9992 constant E-RENDER

TYPED-VARIABLE CFG HTTP:config

: CONFIG! ( n n n -- )
   {: address:n port:n idle:n :}
   address CFG HTTP-CONFIG:ADDRESS !
   port CFG HTTP-CONFIG:PORT !
   idle >MS CFG HTTP-CONFIG:IDLE !
   s" " CFG HTTP-CONFIG:UNIX ! ;

: SERVE-ON ( n n n -- )
   CONFIG! CFG HTTP:START ;

CAST: BLEN>N ( NUMBER:byte-len -- n )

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
variable FAILED-PORT
TASK:SEMAPHORE GATE               \ holds the handler of /api/gate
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


variable STATUS-UNSET
variable STATUS-SET

\ STATUS@ before any STATUS! and after STATUS! 302, kept for STATUS-READ-CASE.
: STATUS-PROBE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer HTTP:STATUS@ STATUS-UNSET !
   answer 302 HTTP:STATUS!
   answer HTTP:STATUS@ STATUS-SET ! ;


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


\ The nine segments the route binds, named a to i, each a field of its name.
: NINE-BODY ( ^JSON:writer HTTP:request -- ^JSON:writer ) {: asked:HTTP:request :}
   s" abcdefghi" {: names:str :}
   JSON:WRITE-OBJECT-START
   9 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      names STR:DATA i + 1 >str asked over HTTP:SEGMENT-OF$ drop
      JSON:WRITE-FIELD-S
   loop
   JSON:WRITE-OBJECT-END ;


: NINE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer 200 HTTP:STATUS!
   answer [: asked NINE-BODY ;] HTTP:JSON! ;


\ Made by the first request PARAMS answers; the case deletes it once answered.
TYPED-VARIABLE PARAM-VEC nullable<VEC:vector<u8>>


: PARAM-OUT ( -- ^VEC:vector<u8> )
   PARAM-VEC @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME PARAM-VEC !
      ENDOF
      some OF ENDOF
   ;MATCH ;


: PARAM-TEXT ( str -- )
   PARAM-OUT VEC:APPEND ;


\ `key=[value] true`, or `key=[] false` for a parameter the query lacks.
: PARAM-ONE ( HTTP:request str -- )
   {: asked:HTTP:request key:str :}
   key PARAM-TEXT
   s" =[" PARAM-TEXT
   asked key PARAM-OUT HTTP:PARAM+ {: found:bool :}
   found if s" ] true" else s" ] false" then PARAM-TEXT ;


: PARAMS ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   PARAM-OUT 0 VEC:RESIZE
   asked s" session" PARAM-ONE
   s" , " PARAM-TEXT
   asked s" b" PARAM-ONE
   s" , " PARAM-TEXT
   asked s" missing" PARAM-ONE
   answer PARAM-OUT VEC:BYTES HTTP:BODY!
   answer 200 HTTP:STATUS! ;


\ The body BYTES! appends from a vector the handler overwrites and deletes
\ before it returns, so a body borrowed from it would answer other bytes.
: OWNED-BYTES ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: src:^VEC:vector<u8> :}
   s" kept by the record" src VEC:APPEND
   answer [: src VEC:BYTES swap VEC:APPEND ;] HTTP:BYTES!
   src 0 VEC:RESIZE
   s" overwritten source" src VEC:APPEND
   src VEC:DELETE
   answer s" Content-Type" s" text/plain" HTTP:HEADER!
   answer 200 HTTP:STATUS! ;


\ What each rejected HEADER! in BAD-HEADERS threw, in its order, and the text
\ the first stated.
5 constant BAD-HEADER-N
BAD-HEADER-N TYPED-BUFFER BAD-HEADER-CODES n
TYPED-VARIABLE BAD-HEADER-TEXT nullable<VEC:vector<u8>>


: TRY-HEADER ( HTTP:response str str n -- )
   {: answer:HTTP:response name:str value:str at:n :}
   [: answer name value HTTP:HEADER! ;] catch {: code:n :}
   at 0= if code REASON:KEEP BAD-HEADER-TEXT ! then
   code at BAD-HEADER-CODES ! ;


: BAD-HEADERS ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer s" X-Bad" s\" a\rX-Forged: 1" 0 TRY-HEADER
   answer s" X-Bad" s\" a\nX-Forged: 1" 1 TRY-HEADER
   answer s" X-Bad" s\" a\zb" 2 TRY-HEADER
   answer s" " s" yes" 3 TRY-HEADER
   answer s" X Bad" s" yes" 4 TRY-HEADER
   answer s" X-Good" s" yes" HTTP:HEADER!
   answer 200 HTTP:STATUS! ;


\ An answer whose handler sets a Connection header naming close, spelt as given.
: CLOSE-ANSWER ( HTTP:response str str -- )
   {: answer:HTTP:response name:str value:str :}
   answer name value HTTP:HEADER!
   answer s" closed" HTTP:BODY!
   answer 200 HTTP:STATUS! ;


: HANDLER-CLOSE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer s" Connection" s" close" CLOSE-ANSWER ;


: HANDLER-CLOSE-CASED ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer s" connection" s" Close" CLOSE-ANSWER ;


TYPED-VARIABLE VERSION-SEEN str SCRATCH-ONLY

: VERSION-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" version" VERSION-SEEN @ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


\ Answers which socket the request came over, unix or tcp.
: VIA-SOCKET ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:UNIX? if s" unix" else s" tcp" then {: via:str :}
   answer 200 HTTP:STATUS!
   answer
   [: JSON:WRITE-OBJECT-START s" over" via JSON:WRITE-FIELD-S JSON:WRITE-OBJECT-END ;]
   HTTP:JSON! ;


: ASKED-VERSION ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:VERSION$ {: version:str :}
   version VERSION-SEEN !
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


\ A body that is not JSON throws, and the server's catch boundary answers 500.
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


variable START-SEEN
variable START-FLAG
variable START-WANT

: CURRENT-START ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   HTTP:CURRENT-START-NS bool>n START-FLAG ! START-SEEN !
   answer HTTP:REQUEST-START-NS START-WANT !
   answer 200 HTTP:STATUS! ;


: BOOM ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 BOOM-HITS +!
   E-BOOM throw ;


\ Throws with this connection's JSON writer open and half filled: the writer must be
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


\ Refuses from the head alone, as an upload refused for a conflict is, never
\ asking for the body.
: REFUSE ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   HTTP-TEST:MARK
   answer 409 HTTP:STATUS! ;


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


\ The texts a handler's catches read, a line each, for the client's task.
\ Its room is taken once, so no case's task gives the starved cases' heap a block.
TYPED-VARIABLE TOLD ^VEC:vector<u8>
$1000 constant TOLD-CAP

: TOLD+ ( n -- n ) {: code:n :}
   code 0= if code exit then
   code REASON:TEXT$ TOLD @ VEC:APPEND  s\" \n" TOLD @ VEC:APPEND
   code ;

: TOLD-RESET ( -- ) TOLD @ 0 VEC:RESIZE ;

: TELLS ( str -- ) TOLD @ VEC:BYTES swap T$=  TOLD-RESET ;

: STATE-SAID ( str -- ) HTTP:E-STATE REASON:TEXT$ swap T$= ;

: SERVING-SAID ( str -- ) {: call:str :}
   SB-RESET call SB-APPEND
   s"  while HTTP serves; call it before HTTP:START or after HTTP:STOP" SB-APPEND
   SB$ STATE-SAID ;


variable FOREIGN-CODE             \ what BODY$ threw on the spawned task
variable TAKEN-CODE               \ what BODY$ threw after TAKE-OVER
variable FOREIGN-READ-CODE        \ what READ threw on the spawned task
variable TAKEN-READ-CODE          \ what READ threw after TAKE-OVER
1 TYPED-BUFFER PROBE-REQUEST HTTP:request
TASK:MIN-STACK TASK:TASK PROBE-TASK

: PROBE-READ ( -- )
   0 PROBE-REQUEST @ HTTP:BODY$ drop ;

4 SPAN-BUFFER: PROBE-ROOM

: PROBE-PIECE ( -- )
   0 PROBE-REQUEST @ PROBE-ROOM HTTP:READ drop ;

: FOREIGN-READ ( -- )
   [: PROBE-PIECE ;] catch FOREIGN-READ-CODE !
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
   [: PROBE-READ ;] catch TOLD+ TAKEN-CODE !
   [: PROBE-PIECE ;] catch TOLD+ TAKEN-READ-CODE !
   conn TCP4:CLOSE DROP-TCP-STATUS ;


variable READ-BEGUN               \ nonzero: WATCHED-ECHO is about to ask for its body
variable READ-OVER                \ mono-ns after its body read ended, 0 before
variable UNWATCHED                \ nonzero: the client asks BODY-TAKEN no more

\ ECHO, its task kept from ending while the client asks HTTP-TEST:BODY-TAKEN.
: WATCHED-ECHO ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 READ-BEGUN !
   [: asked answer ECHO ;] catch {: code:n :}
   mono-ns READ-OVER !
   [: UNWATCHED @ 0<> ;] TEST-WAIT:POLL
   code 0<> if code throw then ;


$10000 constant PIECE-ROOM         \ past the server's input window
PIECE-ROOM SPAN-BUFFER: PIECE-BUF
23 constant LETTER-MOD             \ prime: a byte lost or doubled shows

\ The byte a body READ takes holds at an offset.
: LETTER ( n -- u8 )
   LETTER-MOD mod [char] a + >U8 ;


\ Whether the bytes are the pattern's from the offset on.
: LETTERS? ( str n -- bool ) {: bytes:str at:n :}
   bytes STR:LEN 0 ?do
      bytes STR:DATA i + c@ at i + LETTER <> if false unloop exit then
   loop
   true ;


\ READ into the front n bytes of PIECE-BUF.
: TAKE-PIECE ( HTTP:request n -- n )
   PIECE-BUF swap SPAN:TAKE HTTP:READ ;


\ The body read from an offset to its end through a span of the second number's
\ bytes, its length answered.
: TAKE-ALL ( HTTP:request n n -- n ) {: asked:HTTP:request from:n size:n :}
   from begin {: at:n :}
      asked size TAKE-PIECE {: got:n :}
      got 0= if at exit then
      PIECE-BUF got SPAN:TAKE SPAN:$ at LETTERS? 0= if E-BOOM throw then
      at got +
   again ;


: BYTES-ANSWER ( HTTP:response n -- ) {: answer:HTTP:response len:n :}
   len ECHO-LEN !
   answer 200 HTTP:STATUS!
   answer [: ECHO-BODY ;] HTTP:JSON! ;


\ The span's length the query gives.
: QUERY-SIZE ( HTTP:request -- n )
   HTTP:QUERY$ STR:PARSE-POS MATCH option
      some OF ENDOF
      none OF E-BOOM throw ENDOF
   ;MATCH ;


\ Takes its body through spans of the query's length, storing none of it; an
\ empty span and a call past the end each answer 0.
: BODY-PIECES ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 0 TAKE-PIECE 0<> if E-BOOM throw then
   asked 0 asked QUERY-SIZE TAKE-ALL {: len:n :}
   asked PIECE-ROOM TAKE-PIECE 0<> if E-BOOM throw then
   HTTP-TEST:OWN-STORED 0<> if E-BOOM throw then
   answer len BYTES-ANSWER ;


\ Takes three bytes of its body and no more.
: PART-READ ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   answer asked 3 TAKE-PIECE BYTES-ANSWER ;


variable FIRST-CODE                \ what the read that met the failure threw
variable NEXT-CODE                 \ what the next one threw
variable GIVEN                     \ the bytes READ gave before the failure

\ Catches its body read's throw, reads again and answers 200.
: CAUGHT-READ ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 3 TAKE-PIECE GIVEN !
   [: asked 3 3 TAKE-ALL drop ;] catch FIRST-CODE !
   [: asked 3 TAKE-PIECE drop ;] catch NEXT-CODE !
   answer 0 BYTES-ANSWER ;


variable WAY-CODE                  \ what the other way of reading threw

\ READ, then BODY$, then READ again.
: READ-FIRST ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 1 TAKE-PIECE {: got:n :}
   [: asked HTTP:BODY$ drop ;] catch TOLD+ WAY-CODE !
   answer got asked 9 TAKE-PIECE + BYTES-ANSWER ;


\ BODY$, then READ, then BODY$ again.
: BODY-FIRST ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked HTTP:BODY$ STR:LEN {: len:n :}
   [: asked 1 TAKE-PIECE drop ;] catch TOLD+ WAY-CODE !
   asked HTTP:BODY$ 0 LETTERS? 0= if E-BOOM throw then
   answer len asked HTTP:BODY$ STR:LEN + BYTES-ANSWER ;


\ Whether no body timeout is set, so a body's window is the server's idle.
: NO-BODY-TIMEOUT? ( -- bool )
   HTTP:BODY-TIMEOUT MATCH option
      none OF true ENDOF
      some OF drop false ENDOF
   ;MATCH ;

\ The body timeout set; a failure, and 0, when none is.
: BODY-MS ( -- n )
   HTTP:BODY-TIMEOUT MATCH option
      none OF T-FAIL 0 ENDOF
      some OF ENDOF
   ;MATCH ;


\ Asks for its body past the body timeout the server started with, counted
\ from the head, under a body timeout far off.
: LATE-READ ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   mono-ns BODY-MS TIME:NS-PER-MS * + {: expiry:n :}
   [: mono-ns expiry > ;] TEST-WAIT:POLL
   FAR-MS OPTION:SOME HTTP-TEST:BODY-TIMEOUT!
   asked answer WATCHED-ECHO ;


200 constant SHARED-MS            \ the idle of a server whose cases wait it out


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


\ 64 MiB, mapped by the case that sends it for the time it runs.
$4000000 constant HUGE-VALUE-BYTES
HUGE-VALUE-BYTES 10 + constant HUGE-ANSWER-BYTES   \ {"big":"<value>"}
HUGE-ANSWER-BYTES $1000 + constant HUGE-RES-CAP
1 TYPED-BUFFER HUGE-VALUE SPAN:span<u8>
variable HUGE-ENDED               \ set once the task of /api/huge-json has finished its request
variable HUGE-MEASURED            \ set to let that task end
$4000 constant RSS-SLACK-KIB      \ 16 MiB


: HUGE-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" big" 0 HUGE-VALUE @ SPAN:$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


\ The task's exit cleanup: what the request took is given back by now, and
\ what the connection holds is not, so the case sees a request that kept some.
: HUGE-HOLD ( -- )
   1 HUGE-ENDED atomic!
   [: HUGE-MEASURED atomic@ 0<> ;] TEST-WAIT:POLL ;


: HUGE-JSON ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   [: HUGE-HOLD ;] TASK:SELF TASK:AT-EXIT
   answer 200 HTTP:STATUS!
   answer [: HUGE-BODY ;] HTTP:JSON! ;


: MANY-HEADERS ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   FILL-HEADERS 0 ?do
      answer s" X-Fill" BIG-VALUE FILL-HEADER-BYTES >str HTTP:HEADER!
   loop
   answer 200 HTTP:STATUS!
   answer [: PING-BODY ;] HTTP:JSON! ;


\ A caller's ON-ERROR hook: a JSON body of the code, the message and the request
\ id, carried to the body quotation in slots of the connection's own task.
TASK:+USER ERR-ANSWER HTTP:response
TASK:+USER ERR-CODE-A ^u8
TASK:+USER ERR-CODE-N n
TASK:+USER ERR-MESSAGE-A ^u8
TASK:+USER ERR-MESSAGE-N n


: JSON-ERROR-BODY ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-OBJECT-START
   s" code" ERR-CODE-A @ ERR-CODE-N @ >str JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" message" ERR-MESSAGE-A @ ERR-MESSAGE-N @ >str
   JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" request_id" ERR-ANSWER @ HTTP:REQUEST-ID$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;


: JSON-ERROR ( HTTP:response n str str -- )
   {: answer:HTTP:response status:n code:str message:str :}
   answer ERR-ANSWER !
   code STR:DATA ERR-CODE-A !
   code STR:LEN ERR-CODE-N !
   message STR:DATA ERR-MESSAGE-A !
   message STR:LEN ERR-MESSAGE-N !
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
\ connection's task catches the throw itself: the client is answered in plain text with
\ the status it was owed and nothing of the header this hook added.
variable RENDERS

: RENDER-THROWS ( HTTP:response n str str -- )
   {: answer:HTTP:response status:n code:str message:str :}
   1 RENDERS atomic-add drop
   answer s" X-Hook" s" partial" HTTP:HEADER!
   E-RENDER throw ;


variable PROBE-EXIT
variable EXIT-HANDLE-CODE

: TRY-OLD-BODY ( -- )
   0 OLD-REQUEST @ HTTP:BODY$ drop ;

: PROBE-EXIT-HANDLE ( -- )
   PROBE-EXIT @ 0= if exit then
   [: TRY-OLD-BODY ;] catch EXIT-HANDLE-CODE ! ;


$2710 constant DEFAULT-GRACE-MS   \ a fresh load's stop grace
$C8 constant DEFAULT-REQUEST-LINGER-MS   \ a fresh load's request linger
$12C constant SHORT-GRACE-MS      \ the grace of a case that waits it out


\ Only for a stop whose one live connection is the task it kills: any other
\ task run late would be killed too.
: SHORT-GRACE ( -- )
   SHORT-GRACE-MS HTTP-TEST:STOP-GRACE! ;

: FAR-GRACE ( -- )
   FAR-MS HTTP-TEST:STOP-GRACE! ;

: DEFAULT-GRACE ( -- )
   DEFAULT-GRACE-MS HTTP-TEST:STOP-GRACE! ;

: FAR-REQUEST-LINGER ( -- )
   FAR-MS HTTP-TEST:REQUEST-LINGER! ;

: DEFAULT-REQUEST-LINGER ( -- )
   DEFAULT-REQUEST-LINGER-MS HTTP-TEST:REQUEST-LINGER! ;


: DROP-OPENER-RESULT ( result<n,n> -- )
   MATCH result
      ok OF drop E-BOOM throw ENDOF
      err OF E-TASK-NO-RESULT <> if E-BOOM throw then ENDOF
   ;MATCH ;


variable HELD-COUNT

\ Stops a server n of whose handlers never answer: the grace ends once every
\ other task, the listener among them, has left, however late it runs.
: HELD-STOP ( n -- )
   HELD-COUNT !
   FAR-GRACE
   [: [: HTTP-TEST:LEFT HTTP-TEST:TAKEN 1+ HELD-COUNT @ - >= ;] TEST-WAIT:POLL
      HTTP-TEST:END-GRACE ;]
   GATE-OPENER TASK:ACTIVATE
   HTTP:STOP
   GATE-OPENER TASK:JOIN DROP-OPENER-RESULT
   DEFAULT-GRACE ;


: FAR-WAIT ( -- )
   FAR-MS >MS AIO:TIMEOUT AIO:AWAIT
   MATCH AIO:outcome
      ready OF drop ENDOF
      timed-out OF ENDOF
      cancelled OF ENDOF
      rejected OF drop ENDOF
   ;MATCH ;


\ Never answers: the task that takes this request is still inside the handler
\ when the stop comes, parked in an AIO wait as a task serving a slow peer is,
\ which is the one thing a cooperative stop cannot wait out. The task's exit
\ cleanup probes the request's handle once the kill has unwound the request.
: PARK ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   asked 0 OLD-REQUEST !
   [: PROBE-EXIT-HANDLE ;] TASK:SELF TASK:AT-EXIT
   1 PARKED !
   FAR-WAIT ;


variable MET

\ Never answers, and its task's exit waits until two such exits have begun.
: MEET ( HTTP:request HTTP:response -- )
   2drop
   [: 1 MET atomic-add drop  [: MET atomic@ 2 >= ;] TEST-WAIT:POLL ;]
   TASK:SELF TASK:AT-EXIT
   1 PARKED atomic-add drop
   FAR-WAIT ;


\ A semaphore wait, which holds no AIO record, until the case lets it answer.
\ PARKED counts the handlers that have entered.
: GATED ( HTTP:request HTTP:response -- ) {: asked:HTTP:request answer:HTTP:response :}
   1 PARKED atomic-add drop
   GATE TASK:WAIT-SEM
   answer 200 HTTP:STATUS! ;


: ADD-ERROR-HOOK ( -- )
   [: JSON-ERROR ;] HTTP:ON-ERROR ;


variable LATE-BODY-BEGUN
variable LATE-BODY-SENT
variable BODY-UNTAKEN              \ nonzero: LATE-BODY's read took no late budget


\ Reads its body once the peer has sent it, under a body timeout of 0, whose
\ deadline has passed as the read begins; then answers the body.
: LATE-BODY ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   1 LATE-BODY-BEGUN !
   [: LATE-BODY-SENT @ 0<> ;] TEST-WAIT:POLL
   0 OPTION:SOME HTTP-TEST:BODY-TIMEOUT!
   asked HTTP:BODY$ {: bytes:str :}
   HTTP-TEST:OWN-LATE-UNTAKEN? bool>n BODY-UNTAKEN !
   answer bytes HTTP:BODY!
   answer 200 HTTP:STATUS! ;


variable NOTES-TAKEN               \ how many of NOTED's notes HTTP:NOTE took

\ PING with two notes on its access line.
: NOTED ( HTTP:request HTTP:response -- )
   s" first" HTTP:NOTE if 1 NOTES-TAKEN +! then
   s" second note" HTTP:NOTE if 1 NOTES-TAKEN +! then
   PING ;


$1388 constant NOTE-LEN            \ one long note: two pass the notes' bound
NOTE-LEN SPAN-BUFFER: NOTE-BUF
\ which of CAPPED's notes HTTP:NOTE took: 1, 2 and 4 the first, second and third
variable CAPPED-TAKEN

\ NOTE-LEN bytes of the one byte.
: LONG-NOTE ( u8 -- str )
   NOTE-BUF SPAN:FILL
   NOTE-BUF SPAN:$ ;


\ PING with two long notes and a short one: the second would pass the bound.
: CAPPED ( HTTP:request HTTP:response -- )
   [char] a LONG-NOTE HTTP:NOTE if 1 CAPPED-TAKEN +! then
   [char] b LONG-NOTE HTTP:NOTE if 2 CAPPED-TAKEN +! then
   s" short" HTTP:NOTE if 4 CAPPED-TAKEN +! then
   PING ;


\ PING on a connection whose wait for the next request is IDLE-MS: the head of
\ this one was read under the bound the server started with.
: SHORT-IDLE ( HTTP:request HTTP:response -- )
   IDLE-MS HTTP-TEST:IDLE!
   PING ;


: INSTALL-ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" GET" s" /api/ping" [: PING ;] HTTP:ROUTE
   s" GET" s" /api/short-idle" [: SHORT-IDLE ;] HTTP:ROUTE
   s" GET" s" /api/noted" [: NOTED ;] HTTP:ROUTE
   s" GET" s" /api/capped" [: CAPPED ;] HTTP:ROUTE
   s" GET" s" /api/twice" [: TWICE ;] HTTP:ROUTE
   s" GET" s" /api/unauthorized" [: UNAUTHORIZED ;] HTTP:ROUTE
   s" GET" s" /api/status-probe" [: STATUS-PROBE ;] HTTP:ROUTE
   s" GET" s" /api/unregistered" [: UNREGISTERED ;] HTTP:ROUTE
   s" GET" s" /api/unavailable" [: UNAVAILABLE ;] HTTP:ROUTE
   s" GET" s" /api/items/{id}" [: ITEM ;] HTTP:ROUTE
   s" GET" s" /api/nine/{a}/{b}/{c}/{d}/{e}/{f}/{g}/{h}/{i}" [: NINE ;] HTTP:ROUTE
   s" GET" s" /api/params" [: PARAMS ;] HTTP:ROUTE
   s" GET" s" /api/owned-bytes" [: OWNED-BYTES ;] HTTP:ROUTE
   s" GET" s" /api/bad-headers" [: BAD-HEADERS ;] HTTP:ROUTE
   s" GET" s" /api/handler-close" [: HANDLER-CLOSE ;] HTTP:ROUTE
   s" GET" s" /api/handler-close-cased" [: HANDLER-CLOSE-CASED ;] HTTP:ROUTE
   s" GET" s" /api/version" [: ASKED-VERSION ;] HTTP:ROUTE
   s" GET" s" /api/over" [: VIA-SOCKET ;] HTTP:ROUTE
   s" POST" s" /api/echo" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /api/chat" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /api/mcp" [: ECHO ;] HTTP:ROUTE
   s" POST" s" /api/uploads" 8 [: ECHO ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/tiny" 3 [: ECHO ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/empty" 0 [: ECHO ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/admit" [: ADMIT ;] HTTP:ROUTE
   s" POST" s" /api/refuse" [: REFUSE ;] HTTP:ROUTE
   s" POST" s" /api/refuse-tiny" 3 [: REFUSE ;] HTTP:ROUTE-CAPPED
   s" GET" s" /api/cookie" [: COOKIE ;] HTTP:ROUTE
   s" POST" s" /api/swallow" 3 [: SWALLOW ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/body-probe" [: BODY-PROBE ;] HTTP:ROUTE
   s" POST" s" /api/late-read" [: LATE-READ ;] HTTP:ROUTE
   s" POST" s" /api/body-pieces" [: BODY-PIECES ;] HTTP:ROUTE
   s" POST" s" /api/body-pieces-capped" 8 [: BODY-PIECES ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/part-read" [: PART-READ ;] HTTP:ROUTE
   s" POST" s" /api/caught-read" 8 [: CAUGHT-READ ;] HTTP:ROUTE-CAPPED
   s" POST" s" /api/read-first" [: READ-FIRST ;] HTTP:ROUTE
   s" POST" s" /api/body-first" [: BODY-FIRST ;] HTTP:ROUTE
   s" POST" s" /api/large-echo" [: LARGE-ECHO ;] HTTP:ROUTE
   s" GET" s" /api/serving-keep" [: SERVING-KEEP ;] HTTP:ROUTE
   s" GET" s" /api/serving-check" [: SERVING-CHECK ;] HTTP:ROUTE
   s" GET" s" /api/current-id" [: CURRENT-ID ;] HTTP:ROUTE
   s" GET" s" /api/current-start" [: CURRENT-START ;] HTTP:ROUTE
   s" GET" s" /api/boom" [: BOOM ;] HTTP:ROUTE
   s" GET" s" /api/boom-json" [: BOOM-JSON ;] HTTP:ROUTE
   s" POST" s" /api/answer" [: ANSWER-TEXT ;] HTTP:ROUTE
   s" POST" s" /api/late-body" [: LATE-BODY ;] HTTP:ROUTE
   s" GET" s" /api/big-json" [: BIG-JSON ;] HTTP:ROUTE
   s" GET" s" /api/huge-json" [: HUGE-JSON ;] HTTP:ROUTE
   s" GET" s" /api/many-headers" [: MANY-HEADERS ;] HTTP:ROUTE
   s" GET" s" /api/park" [: PARK ;] HTTP:ROUTE
   s" GET" s" /api/meet" [: MEET ;] HTTP:ROUTE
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
   RES @ old got + VEC:RESIZE-N
   more ;


\ Reads until the server closes the connection: the caller's last request is
\ one it does not keep the connection after.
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


: RAW-READY? ( TCP4:connection -- TCP4:connection bool )
   dup TCP4:READABLE?
   MATCH TCP4:ready-result
      ready OF true ENDOF
      idle OF false ENDOF
      failed OF drop true ENDOF
   ;MATCH ;


: RAW-AWAIT ( TCP4:connection -- )
   [: RAW-READY? ;] TEST-WAIT:POLL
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


: REQ-FILL ( u8 n -- ) {: byte:u8 count:n :}
   REQ-U @ count + REQ-CAP > if E-BOOM throw then
   count 0 ?do byte REQ-BUF REQ-U @ i + SPAN:U8! loop
   REQ-U @ count + REQ-U ! ;


: RAW-ONE ( str -- )
   REQ-RESET REQ+ REQ$ RAW-EXCHANGE ;


\ Bytes sent, then the sending side shut: a body they declare and do not hold
\ ends at that close, so a drain of it ends short and the answer goes.
: RAW-SHUT ( str -- ) {: bytes:str :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn bytes RAW-SEND
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-TCP-STATUS
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ The server reads the request in two fills: the bytes past the cut go once the
\ quotation answers true, which the caller chooses to show the server has read
\ those before it and to stay true until the rest arrive. A connection's start
\ counts once its record leads the live ones, so the quotation reads this one.
: RAW-SPLIT ( str n [ -- bool ] -- )
   {: bytes:str cut:n read? :}
   HTTP-TEST:STARTED {: before:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn bytes STR:DATA cut >str RAW-SEND
   [: HTTP-TEST:STARTED before > ;] TEST-WAIT:POLL
   read? TEST-WAIT:POLL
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


: SCRIPT+C ( u8 -- ) {: byte:u8 :}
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
   s" Keep-Alive: timeout=2147483" W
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


\ The artifact as another reader will find it: read back from its file and
\ compared whole with the transcript this file expects. The file is in a
\ directory of this run's own, as runs of this file may overlap.
: TRANSCRIPT-CASE ( -- )
   s" http-transcript" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" http-transcript.txt" PATH-BUF FS:JOIN-PATH {: len:n :}
   PATH-BUF len >str {: path:str :}
   path SCRIPT$ FS:WRITE-ALL
   path BACK-BUF SPAN:$ str> FS:READ-ALL
   {: got:n :}
   WANT-TRANSCRIPT
   BACK-BUF got SPAN:TAKE SPAN:$ WANT$ T$= ;


\ A server reports each fault on fd 2 under the id its client is given. For one
\ server fd 2 is a file, read back while it runs or after the stop.
\ ERR-LINE fits E-BOOM's fault line; ERR-CAP the most lines a case reads back,
\ and CAPPED's two long notes, should the line take both.
E-BOOM ERROR:TEXT$ STR:LEN $80 + constant ERR-LINE
$20 ERR-LINE * NOTE-LEN 2 * + constant ERR-CAP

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
   PARAM-VEC @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE PARAM-VEC ! ;


: OWNED-BYTES-CASE ( -- )
   s" GET" s" /api/owned-bytes" FETCH 200 T=
   RES$ s" kept by the record" T$= ;


\ A rejected header leaves the head as it was, and a rejected value's text
\ shows none of the value's bytes but the one at fault.
: BAD-HEADER-CASE ( -- )
   BAD-HEADER-N 0 ?do 0 i BAD-HEADER-CODES ! loop
   s\" GET /api/bad-headers HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" HTTP/1.1 200 OK\r\nX-Good: yes\r\nRequest-Id: " BEGINS? TTRUE
   BAD-HEADER-N 0 ?do i BAD-HEADER-CODES @ HTTP:E-HEADER T= loop
   BAD-HEADER-TEXT @ MATCH nullable
      none OF s" " ENDOF
      some OF VEC:BYTES ENDOF
   ;MATCH
   s" header `X-Bad`'s value: expected no CR, LF or NUL (RFC 9110 5.5), found byte $0D at offset 1; encode the value or drop the byte"
   T$=
   BAD-HEADER-TEXT @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH ;


\ A handler's close on a kept connection is the answer's one Connection line,
\ with no Keep-Alive, and the server answers nothing after it.
: HANDLER-CLOSE-ONE ( str -- ) {: head:str :}
   REQ-RESET
   head REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 1 T=
   RES$ s" Connection: " STR:COUNT-SUB 1 T=
   s\" Connection: close\r\n" HAS? TTRUE
   s" Keep-Alive: " HAS? TFALSE
   RES$ s\" \r\n\r\nclosed" STR:ENDS-WITH? TTRUE ;


: HANDLER-CLOSE-CASE ( -- )
   s" Connection: close" T-LABEL
   s\" GET /api/handler-close HTTP/1.1\r\nHost: x\r\n\r\n" HANDLER-CLOSE-ONE
   s" connection: Close" T-LABEL
   s\" GET /api/handler-close-cased HTTP/1.1\r\nHost: x\r\n\r\n" HANDLER-CLOSE-ONE
   T-LABEL-CLEAR ;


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
   s" not_found: no route answers this path (request r" BEGINS? TTRUE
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


\ A handler that throws is answered 500 and the server answers the next
\ request whole.
: FAULT-CASE ( -- )
   0 BOOM-HITS !
   s" GET" s" /api/boom" FETCH 500 T=
   s" internal: the handler did not finish this request (request r" BEGINS? TTRUE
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


\ A JSON body past 1 MiB arrives whole, and the next request is answered
\ whole.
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
   s" /bin/ps" TIME:FOREVER 1 CMD:RUN
   CMD:OUT$ STR:TRIM STR:>NUMBER? MATCH option
      none OF E-PROC-OUTPUT throw ENDOF
      some OF ENDOF
   ;MATCH swap ;


\ A 64 MiB answer leaves the resident set where it was once its request has
\ ended, and the server serves on.
: HUGE-JSON-CASE ( -- )
   0 HUGE-ENDED atomic!
   0 HUGE-MEASURED atomic!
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
   status 200 T=
   got HUGE-ANSWER-BYTES T=
   [: HUGE-ENDED atomic@ 0<> ;] TEST-WAIT:POLL
   [: PS-RSS ;] CMD:WITH-COMMAND {: after:n :}
   1 HUGE-MEASURED atomic!
   0 HUGE-VALUE @ MEM:FREE-SPAN
   after before - RSS-SLACK-KIB < TTRUE
   s" GET" s" /api/ping" FETCH 200 T= ;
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


\ A route binding nine segments answers each of them.
: NINE-SEGMENT-CASE ( -- )
   s\" GET /api/nine/1/2/3/4/5/6/7/8/9 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qa\q:\q1\q,\qb\q:\q2\q,\qc\q:\q3\q,\qd\q:\q4\q,\qe\q:\q5\q,\qf\q:\q6\q,\qg\q:\q7\q,\qh\q:\q8\q,\qi\q:\q9\q}" HAS? TTRUE ;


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


\ A POST to the echo route whose query holds the given bytes between a and b.
: TARGET-ASK ( str -- ) {: bytes:str :}
   REQ-RESET
   s" POST /api/echo?a" REQ+
   bytes REQ+
   s\" b HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE ;


: TARGET-REJECTED ( str -- )
   TARGET-ASK
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" bad_request: " HAS? TTRUE ;


\ RFC 9112 3.2: a target holds only bytes $21..$7E, so one holding another is
\ rejected before its route's handler runs; an escaped CR still parses.
: CONTROL-TARGET-CASE ( -- )
   0 ECHO-HITS atomic!
   s\" \x01" TARGET-REJECTED
   s\" \r" TARGET-REJECTED
   s\" \x7f" TARGET-REJECTED
   s\" \x80" TARGET-REJECTED
   ECHO-HITS atomic@ 0 T=
   s" %0D" TARGET-ASK
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   ECHO-HITS atomic@ 1 T= ;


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
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 4000000\r\n\r\n" RAW-SHUT
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   s" body-too-large" TRANSCRIBE ;


\ Route selection must reject an oversized body before a named path segment
\ is decoded.
: LONG-SEGMENT-BODY-CASE ( -- )
   REQ-RESET
   s" GET /api/items/" REQ+
   FILL-BYTE 257 REQ-FILL
   s\"  HTTP/1.1\r\nHost: x\r\nContent-Length: 1048577\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-SHUT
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
\ a borrowed BODY$ byte, so its mapping must live through SEND. The connection's
\ task retires that request only after SEND returns; the old handle is probed
\ once that connection has closed.
: LARGE-CONTENT-CASE ( -- )
   0 LARGE-SPAN @ SPAN:$ s" /api/large-echo" POST-JSON 200 T=
   RES$ s"  " T$=
   s\" POST /api/large-echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2097154\r\n\r\n" RAW-SHUT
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


\ A partial body discarded on disconnect must leave the server ready for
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
\ small parsed request checks that no old bytes remain in the connection's buffers.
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


\ Whether the server answered 408, then closed: a handler's body read its peer
\ left silent past the body's window.
: TIMED-OUT? ( TCP4:connection -- bool )
   RAW-DRAIN
   s" HTTP/1.1 408" BEGINS?  s" Connection: close" HAS?  and ;


\ Whether the server has written to the connection or closed it.
: ANSWERED? ( TCP4:connection -- bool )
   TCP4:READABLE?
   MATCH TCP4:ready-result
      ready OF true ENDOF
      idle OF false ENDOF
      failed OF drop true ENDOF
   ;MATCH ;


\ True once the server has answered, or has read n bytes of the body of a
\ connection accepted after the first m; the record is read only while no
\ answer has ended it.
: BODY-READ? ( TCP4:connection n n -- bool )
   {: conn:TCP4:connection n:n first:n :}
   conn ANSWERED? if true exit then
   first HTTP-TEST:BODY-GOT n >= ;


\ A head that declares a length past the route's cap, and the first 3 of its 6
\ bytes: once they are read, nothing is answered and none is stored.
: OVER-BODY-HALF ( -- TCP4:connection )
   HTTP-TEST:UNMARK
   HTTP-TEST:TAKEN {: first:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/refuse-tiny HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabc" RAW-SEND
   conn first [: 2dup 3 swap BODY-READ? ;] TEST-WAIT:POLL 2drop
   s" an over-cap body is read and dropped, with nothing answered until it ends" T-LABEL
   conn ANSWERED? TFALSE
   conn ANSWERED? 0= if HTTP-TEST:BODY-TAKEN 0 T= then
   conn ;


\ A length over the route's cap is the request reader's own rejection, from the
\ head, with no handler: 413 with Connection: close once the body is read, and
\ the server takes the next request on a new connection.
: OVER-BODY-CASE ( -- )
   OVER-BODY-HALF {: conn:TCP4:connection :}
   conn s" def" RAW-SEND
   s" an over-cap body that ends is answered 413, then closed, with no handler" T-LABEL
   conn S\" )\n" RAW-COLLECT TTRUE
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" body_too_large: " HAS? TTRUE
   s" Connection: close" HAS? TTRUE
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   HTTP-TEST:REFUSED? TFALSE
   T-LABEL-CLEAR
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE ;


\ An over-cap body its peer never finishes gets its 413 once the body deadline
\ passes, then the close.
: OVER-DEADLINE-CASE ( -- )
   OVER-BODY-HALF {: conn:TCP4:connection :}
   s" an over-cap body cut short by the body deadline is answered 413, then closed" T-LABEL
   conn RAW-DRAIN
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   HTTP-TEST:REFUSED? TFALSE
   T-LABEL-CLEAR ;


\ True once the server has answered, or has read n bytes of the body REFUSE
\ left unread; the record is read only while no answer has ended it.
: REFUSED-READ? ( TCP4:connection n -- bool ) {: conn:TCP4:connection n:n :}
   conn ANSWERED? if true exit then
   HTTP-TEST:REFUSED-BODY n >= ;


\ A handler that answers from the head leaves its body unread: nothing is sent
\ until the body is read, then the handler's answer, on a connection kept open.
: UNREAD-BODY-CASE ( -- )
   HTTP-TEST:UNMARK
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/refuse HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabc" RAW-SEND
   conn [: dup 3 REFUSED-READ? ;] TEST-WAIT:POLL drop
   conn ANSWERED? TFALSE
   conn s" def" RAW-SEND
   conn S\" \r\n\r\n" RAW-COLLECT TTRUE
   s" HTTP/1.1 409" BEGINS? TTRUE
   s" Connection: keep-alive" HAS? TTRUE
   conn s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-SEND
   conn RAW-DRAIN
   s" HTTP/1.1 200" HAS? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   HTTP-TEST:UNMARK
   REQ-RESET
   s\" POST /api/admit HTTP/1.1\r\nHost: x\r\nAuthorization: Bearer t\r\nContent-Length: 2\r\n\r\nok" REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 2 T=
   s" Connection: keep-alive" HAS? TTRUE ;


: DRAIN-CLOSED-EXCHANGE ( -- )
   HTTP-TEST:UNMARK
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/refuse HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabc" RAW-SEND
   conn [: dup 3 REFUSED-READ? ;] TEST-WAIT:POLL drop
   conn ANSWERED? TFALSE
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-TCP-STATUS
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS
   HTTP-TEST:UNMARK ;


\ A peer that closes mid-drain still gets the handler's answer, then the close,
\ and no fault is reported.
: DRAIN-CLOSED-CASE ( -- )
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: DRAIN-CLOSED-EXCHANGE ;] [: STDERR:;CAPTURE ;] finally
   READ-STDERR
   s" a peer that closes mid-drain is answered and closed, with no fault" T-LABEL
   s" HTTP/1.1 409" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   ERR$ s"  error " STR:COUNT-SUB 0 T=
   T-LABEL-CLEAR ;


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


\ BODY$ and READ are the handler's own: a spawned task gets E-HANDLE, the handler
\ E-STATE once it took the connection; the whole body is sent, so a missing
\ rejection reads it.
: BODY-PROBE-CASE ( -- )
   0 FOREIGN-CODE !
   0 TAKEN-CODE !
   0 FOREIGN-READ-CODE !
   0 TAKEN-READ-CODE !
   s\" POST /api/body-probe HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nok" RAW-ONE
   RES @ VEC:COUNT 0 T=
   FOREIGN-CODE @ HTTP:E-HANDLE T=
   TAKEN-CODE @ HTTP:E-STATE T=
   FOREIGN-READ-CODE @ HTTP:E-HANDLE T=
   TAKEN-READ-CODE @ HTTP:E-STATE T=
   s\" HTTP:BODY$ after HTTP:TAKE-OVER; use the connection and the bytes it gave\nHTTP:READ after HTTP:TAKE-OVER; use the connection and the bytes it gave\n"
   TELLS ;


: PARK-AWAIT ( -- )
   [: PARKED @ 0 <> ;] TEST-WAIT:POLL ;


\ A head its peer never finishes, on the only live connection, so the wait is
\ for exactly these bytes. The head's deadline is the idle one, set far off.
: STALLED-HEAD ( -- str ) s" GET /x HT" ;


: STALLED-HEAD-STOP ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: part:TCP4:connection :}
   part STALLED-HEAD RAW-SEND
   [: HTTP-TEST:HEAD-TAKEN STALLED-HEAD STR:LEN = ;] TEST-WAIT:POLL
   SHORT-GRACE
   HTTP:STOP
   DEFAULT-GRACE
   s" a stop waits to its bound for a head its stalled peer holds, then kills its reader" T-LABEL
   HTTP:KILLED-TASKS 1 T=
   HTTP:RUNNING? TFALSE
   part CLOSED-WITHIN? TTRUE
   part TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


\ A chunked body the handler left unread and its peer never finishes is dropped
\ as it is read, and the handler's answer goes once the body deadline passes,
\ with Connection: close.
: SHORT-DRAIN-CASE ( -- )
   HTTP-TEST:UNMARK
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/refuse HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n" RAW-SEND
   conn [: dup 5 REFUSED-READ? ;] TEST-WAIT:POLL drop
   s" a drain stores none of the body it reads" T-LABEL
   conn ANSWERED? TFALSE
   conn ANSWERED? 0= if HTTP-TEST:REFUSED-STORED 0 T= then
   s" a drain cut short by the body deadline sends the handler's answer, then closes" T-LABEL
   conn RAW-DRAIN
   s" HTTP/1.1 409" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   HTTP-TEST:UNMARK
   T-LABEL-CLEAR ;


\ A head that declares both a chunked coding and a length is rejected before its
\ framing passes, so the partial chunk after it is not drained: the 400 goes at
\ once, though the body deadline is far off, and the connection closes. The
\ chunk stops inside its size line: a new connection's record bounds a body at
\ zero, so a drain would refuse a whole size line at once, not wait for it.
: FRAMING-REJECT-CASE ( -- )
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/refuse HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n5" RAW-SEND
   s" a head rejected for its framing drains no body before its 400" T-LABEL
   conn RAW-DRAIN
   s" HTTP/1.1 400" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


\ Timeout and STOP can interrupt an allocated body. A fresh request is served
\ after a 408; a stop waits to its bound for a body read and a head read its
\ stalled peer holds, their deadlines far off, and kills each reader; a fresh
\ server serves after STOP.
: LARGE-INTERRUPTED-CASES ( -- )
   1000 HTTP:BODY-TIMEOUT!
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: late:TCP4:connection :}
   late LARGE-HALF
   late TIMED-OUT? TTRUE
   late TCP4:CLOSE DROP-TCP-STATUS
   SHORT-DRAIN-CASE
   OVER-DEADLINE-CASE
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   FAR-MS HTTP:BODY-TIMEOUT!
   LOOPBACK 0 FAR-MS SERVE-ON
   FRAMING-REJECT-CASE
   RAW-OPEN {: held:TCP4:connection :}
   held LARGE-HALF
   [: HTTP-TEST:BODY-TAKEN 0 > ;] TEST-WAIT:POLL
   SHORT-GRACE
   HTTP:STOP
   DEFAULT-GRACE
   s" a stop waits to its bound for a body its stalled peer holds, then kills its reader" T-LABEL
   HTTP:KILLED-TASKS 1 T=
   HTTP:RUNNING? TFALSE
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   STALLED-HEAD-STOP
   HTTP:BODY-CAP LARGE-CAP T=
   LOOPBACK 0 FAR-MS SERVE-ON
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   HTTP-TEST:BODY-TIMEOUT-RESET
   T-LABEL-CLEAR ;


\ A killed handler never reaches normal retirement. Its task's exit cleanup
\ must see its saved handle retired before the body mapping is released.
: LARGE-EXIT-HANDLE-CASE ( -- )
   0 PARKED !
   0 EXIT-HANDLE-CODE !
   1 PROBE-EXIT !
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   held s\" GET /api/park HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   PARK-AWAIT
   1 HELD-STOP
   0 PROBE-EXIT !
   s" a stop kills a held handler, whose exit can no longer read its request" T-LABEL
   HTTP:KILLED-TASKS 1 T=
   EXIT-HANDLE-CODE @ HTTP:E-HANDLE T=
   held TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


: LARGE-BODY-CASES ( -- )
   HTTP:BODY-CAP $100000 T=
   [: -1 HTTP:BODY-CAP! ;] HTTP:E-CAPACITY TTHROWSQ
   LARGE-CAP HTTP:BODY-CAP!
   LARGE-CAP MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 LARGE-SPAN !
   32 0 LARGE-SPAN @ SPAN:FILL
   LOOPBACK 0 FAR-MS SERVE-ON
   [: LARGE-CAP HTTP:BODY-CAP! ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:BODY-CAP!" SERVING-SAID
   LARGE-CONTENT-CASE
   LARGE-CHUNK-CASE
   LARGE-PIPELINE-CASE
   LARGE-RECOVERY-CASE
   LARGE-HANDLER-FAULT-CASE
   LARGE-READER-CASE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   LARGE-INTERRUPTED-CASES
   LARGE-EXIT-HANDLE-CASE
   0 LARGE-SPAN @ MEM:FREE-SPAN
   HTTP:BODY-CAP LARGE-CAP T=
   0 HTTP:BODY-CAP!
   LOOPBACK 0 FAR-MS SERVE-ON
   s"  " s" /api/echo" POST-JSON 413 T=
   s" " s" /api/echo" POST-JSON 200 T=
   RES$ S\" {\qbytes\q:0}" T$=
   HTTP:STOP
   $100000 HTTP:BODY-CAP! ;


\ A GET of /api/items/{id}, its target LONG-TARGET-BYTES long.
: LONG-TARGET-ASK ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: ask:^ :}
   s" GET /api/items/" ask VEC:APPEND
   LONG-TARGET-BYTES s" /api/items/" STR:LEN - 0 ?do
      FILL-BYTE ask VEC:PUSH c!
   loop
   s\"  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" ask VEC:APPEND
   ask VEC:BYTES RAW-EXCHANGE
   ask VEC:DELETE ;


: HEAD-CAP-CASE ( -- )
   s" HEAD-CAP! sets the request-head limit" T-LABEL
   HTTP:HEAD-CAP $1C00 T=
   [: 0 HTTP:HEAD-CAP! ;] HTTP:E-CAPACITY TTHROWSQ
   [: MEM-MAX-N 4 / 1+ HTTP:HEAD-CAP! ;] HTTP:E-CAPACITY TTHROWSQ
   LOOPBACK 0 FAR-MS SERVE-ON
   [: $10000 HTTP:HEAD-CAP! ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:HEAD-CAP!" SERVING-SAID
   LONG-TARGET-ASK
   s" HTTP/1.1 431" BEGINS? TTRUE
   HTTP:STOP
   $10000 HTTP:HEAD-CAP!
   LOOPBACK 0 FAR-MS SERVE-ON
   LONG-TARGET-ASK
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   RES$ FILL-BYTE STR:COUNT-CHAR
   LONG-TARGET-BYTES s" /api/items/" STR:LEN - T=
   HTTP:STOP
   $1C00 HTTP:HEAD-CAP!
   T-LABEL-CLEAR ;


: LONG-RUN+ ( u8 ^VEC:vector<u8> -- ) {: byte:u8 ask:^ :}
   LONG-RUN-BYTES 0 ?do byte ask VEC:PUSH c! loop ;


\ A GET whose one X-Blank value has the blanks on both its sides.
: BLANK-HEADER-ASK ( ^VEC:vector<u8> -- ) {: ask:^ :}
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\nX-Blank:" ask VEC:APPEND
   STR:SPACE ask LONG-RUN+
   s" x" ask VEC:APPEND
   STR:SPACE ask LONG-RUN+
   s\" \r\n\r\n" ask VEC:APPEND ;


: CHUNKED-HEAD$ ( -- str )
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" ;


\ A 5-byte chunked POST, its first size line led by that many zeros.
: ZEROS-ASK ( n ^VEC:vector<u8> -- ) {: zeros:n ask:^ :}
   CHUNKED-HEAD$ ask VEC:APPEND
   zeros 0 ?do [char] 0 ask VEC:PUSH c! loop
   s\" 5\r\nhello\r\n0\r\n\r\n" ask VEC:APPEND ;


\ Sends the request the quotation appends; RES$ is its answer.
: LONG-EXCHANGE ( [ ^VEC:vector<u8> -- ] -- ) {: fill :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: ask:^ :}
   ask fill execute
   ask VEC:BYTES RAW-EXCHANGE
   ask VEC:DELETE ;


\ The second chunk's size line, cut between its CR and LF: the server drops the
\ first chunk from its window before it reads the LF. It has read to the cut
\ once it holds the first chunk's byte and its window ends at "4\r", moved to
\ just past the head, where it waits for the LF.
: SPLIT-SIZE-LINE ( -- )
   REQ-RESET
   CHUNKED-HEAD$ REQ+
   s\" 1\r\na\r\n4\r" REQ+
   REQ-U @ {: cut:n :}
   s\" \nbcde\r\n0\r\n\r\n" REQ+
   REQ$ cut [:
      HTTP-TEST:BODY-TAKEN 1 =
      HTTP-TEST:HEAD-TAKEN CHUNKED-HEAD$ STR:LEN 2 + = and
   ;] RAW-SPLIT ;


: ECHOED-5 ( -- )
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:5}" HAS? TTRUE ;


: LONG-RUN-CASE ( -- )
   $100000 HTTP:HEAD-CAP!
   LOOPBACK 0 FAR-MS SERVE-ON
   s" a header value of blanks is trimmed at any length" T-LABEL
   [: BLANK-HEADER-ASK ;] LONG-EXCHANGE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s" a chunk-size line of zeros is read at any length" T-LABEL
   [: LONG-RUN-BYTES swap ZEROS-ASK ;] LONG-EXCHANGE
   ECHOED-5
   s" a chunk-size line split between its CR and LF is read" T-LABEL
   SPLIT-SIZE-LINE
   ECHOED-5
   HTTP:STOP
   $1C00 HTTP:HEAD-CAP!
   T-LABEL-CLEAR ;


: PING-ZEROS-ASK ( n ^VEC:vector<u8> -- ) {: zeros:n ask:^ :}
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" ask VEC:APPEND
   zeros ask ZEROS-ASK ;


\ A size line may take what the head leaves of its request's room: no more when
\ the buffer has it, no less behind another request.
: SIZE-LINE-CASE ( -- )
   s" a size line's limit is its request's, wherever that begins" T-LABEL
   HTTP:HEAD-CAP HTTP:STREAM-CAP + CHUNKED-HEAD$ STR:LEN -
   s\" 5\r\n" STR:LEN - {: most:n :}
   LOOPBACK 0 FAR-MS SERVE-ON
   [: most swap ZEROS-ASK ;] LONG-EXCHANGE
   ECHOED-5
   [: most 1+ swap ZEROS-ASK ;] LONG-EXCHANGE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   [: most swap PING-ZEROS-ASK ;] LONG-EXCHANGE
   RESPONSES 2 T=
   S\" {\qbytes\q:5}" HAS? TTRUE
   HTTP:STOP
   T-LABEL-CLEAR ;


\ Pairs sent as one run: a GET for item i, then a POST whose body looks like a
\ request line.
: PIPELINE-ASK ( ^VEC:vector<u8> -- ) {: ask:^ :}
   PIPELINED 0 ?do
      s" GET /api/items/" ask VEC:APPEND
      i FMT:INT$ ask VEC:APPEND
      s\"  HTTP/1.1\r\nHost: x\r\n\r\n" ask VEC:APPEND
      s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 18\r\n\r\n" ask VEC:APPEND
      s\" GET / HTTP/1.1\r\n\r\n" ask VEC:APPEND
   loop
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" ask VEC:APPEND ;


\ The offset past the text's first place in RES$ from the given one on, or -1.
: RES-PAST ( n str -- n ) {: from:n want:str :}
   from 0 < if -1 exit then
   RES$ want from STR:FIND-SUB-FROM
   MATCH option
      some OF IDX>N want STR:LEN + ENDOF
      none OF -1 ENDOF
   ;MATCH ;


\ The run is several times the input buffer; this limit puts the buffer's end
\ inside some heads and some bodies.
: PIPELINE-CASE ( -- )
   s" pipelined requests are answered in order across the buffer's end" T-LABEL
   $110 HTTP:HEAD-CAP!
   LOOPBACK 0 FAR-MS SERVE-ON
   [: PIPELINE-ASK ;] LONG-EXCHANGE
   RESPONSES PIPELINED 2 * 1+ T=
   0
   PIPELINED 0 ?do
      S\" \qid\q:\q" RES-PAST {: at:n :}
      at i FMT:INT$ RES-PAST {: past:n :}
      past at - i FMT:INT$ STR:LEN T=
      past S\" {\qbytes\q:18}" RES-PAST
   loop
   S\" {\qservice\q:\qhttp-test\q}" RES-PAST 0 > TTRUE
   HTTP:STOP
   $1C00 HTTP:HEAD-CAP!
   T-LABEL-CLEAR ;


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
   s\" POST /api/tiny HTTP/1.1\r\nHost: x\r\nContent-Length: 4\r\n\r\nabcd"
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
   LOOPBACK 0 PART-IDLE-MS SERVE-ON
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   REQ$ RAW-EXCHANGE
   RESPONSES 2 T=
   S\" Connection: keep-alive\r\nKeep-Alive: timeout=3600\r\n" HAS? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   T-LABEL-CLEAR ;


\ The default is set after registration. One server answers all cases; a chunk
\ past the cap is rejected without its bytes, before its body timeout.
: ROUTE-CAP-CASES ( -- )
   [: REJECTED-ROUTE-CAP ;] HTTP:E-CAPACITY TTHROWSQ
   4 HTTP:BODY-CAP!
   LOOPBACK 0 FAR-MS SERVE-ON
   CAP-DEFAULT-CASE
   CAP-EXPLICIT-CASE
   CAP-FRAMING-CASE
   CAP-ROUTING-CASE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   $100000 HTTP:BODY-CAP! ;


\ With no body timeout, a body whose peer goes silent mid-body ends once it has
\ been silent for the server's idle, SHARED-MS: its handler's read is answered
\ 408, then the connection closes.
: SILENT-BODY-CASE ( -- )
   s" a body silent past the server's idle is answered 408, then closed" T-LABEL
   0 ECHO-HITS atomic!
   LOOPBACK 0 SHARED-MS SERVE-ON
   mono-ns {: began:n :}
   RAW-OPEN {: old:TCP4:connection :}
   old s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\no" RAW-SEND
   old TIMED-OUT? TTRUE
   mono-ns began - SHARED-MS TIME:NS-PER-MS * >= TTRUE
   old TCP4:CLOSE DROP-TCP-STATUS
   ECHO-HITS atomic@ 0 T=
   HTTP:STOP
   T-LABEL-CLEAR ;


\ Sends the head of a request to a watched route and waits for its handler,
\ whose record is then the newest.
: WATCH-READ ( TCP4:connection str -- )
   0 READ-BEGUN !
   0 READ-OVER !
   0 UNWATCHED !
   RAW-SEND
   [: READ-BEGUN @ 0<> ;] TEST-WAIT:POLL ;


\ Waits until the server has read n bytes of the watched body, or no more of it.
: READ-AWAIT ( n -- )
   [: HTTP-TEST:BODY-TAKEN over >= READ-OVER @ 0<> or ;] TEST-WAIT:POLL
   drop ;


\ The body's read takes the window in force at BODY$, from BODY$: LATE-READ sets
\ a far one only once the 1 ms one START took has passed since the head.
: OWN-DEADLINE-CASE ( -- )
   s" body deadline starts at BODY$" T-LABEL
   1 HTTP:BODY-TIMEOUT!
   LOOPBACK 0 FAR-MS SERVE-ON
   [: -1 HTTP:BODY-TIMEOUT! ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:BODY-TIMEOUT!" SERVING-SAID
   BODY-MS 1 T=
   RAW-OPEN {: late:TCP4:connection :}
   late s\" POST /api/late-read HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" WATCH-READ
   late s" o" RAW-SEND
   1 READ-AWAIT
   late s" k" RAW-SEND
   1 UNWATCHED !
   late RAW-DRAIN
   late TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:2}" HAS? TTRUE
   HTTP:STOP
   HTTP-TEST:BODY-TIMEOUT-RESET
   T-LABEL-CLEAR ;


\ A body timeout of -1 sets no body deadline: a body sent past the server's
\ idle, SHARED-MS, is read whole.
: ENDLESS-BODY-CASE ( -- )
   s" a body timeout of -1 reads a body sent past the server's idle" T-LABEL
   -1 HTTP:BODY-TIMEOUT!
   0 ECHO-HITS atomic!
   LOOPBACK 0 SHARED-MS SERVE-ON
   mono-ns {: began:n :}
   RAW-OPEN {: late:TCP4:connection :}
   late s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" RAW-SEND
   [: mono-ns began - SHARED-MS 2 * TIME:NS-PER-MS * >= ;] TEST-WAIT:POLL
   late s" ok" RAW-SEND
   late RAW-DRAIN
   late TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:2}" HAS? TTRUE
   ECHO-HITS atomic@ 1 T=
   HTTP:STOP
   HTTP-TEST:BODY-TIMEOUT-RESET
   T-LABEL-CLEAR ;


\ A body timeout of 0 sets the body's deadline where its read begins: a body
\ whose second byte is not there then is answered 408.
: NOW-BODY-CASE ( -- )
   s" a body timeout of 0 reads only the bytes there as the read begins" T-LABEL
   0 HTTP:BODY-TIMEOUT!
   0 ECHO-HITS atomic!
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: part:TCP4:connection :}
   part s\" POST /api/chat HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\no" RAW-SEND
   part TIMED-OUT? TTRUE
   part TCP4:CLOSE DROP-TCP-STATUS
   ECHO-HITS atomic@ 0 T=
   HTTP:STOP
   HTTP-TEST:BODY-TIMEOUT-RESET
   T-LABEL-CLEAR ;


50 constant SLOW-MS
50 constant PACE-MS               \ the gap between a paced send's pieces
400 constant PACE-WINDOW-MS       \ a body timeout paced gaps stay under


\ Sends the bytes n at a time, each piece PACE-MS after the one before began,
\ the first PACE-MS after the mono-ns given; the widest span, in ns, from the
\ start of one piece's send, or that mono-ns, to the end of the next one's.
: PACE-SEND ( TCP4:connection str n n -- n )
   {: conn:TCP4:connection bytes:str size:n began:n :}
   0 began
   bytes STR:LEN 0 ?do {: widest:n last:n :}
      [: mono-ns last - PACE-MS TIME:NS-PER-MS * >= ;] TEST-WAIT:POLL
      mono-ns {: now:n :}
      conn bytes STR:DATA i + bytes STR:LEN i - size min >str RAW-SEND
      widest mono-ns last - max now
   size +loop
   drop ;


\ Sends a head, then its body n bytes at a time, PACE-MS apart, and reads the
\ answer. Nagle is off, so that no piece waits for a delayed ACK. A sender that
\ stalled for the window shows nothing, so the request is sent again.
: PACED-ASK ( str str n -- ) {: head:str body:str size:n :}
   begin
      RAW-OPEN {: paced:TCP4:connection :}
      paced true TCP4:NODELAY! DROP-TCP-STATUS
      mono-ns {: began:n :}
      paced head RAW-SEND
      paced body size began PACE-SEND {: widest:n :}
      paced RAW-DRAIN
      paced TCP4:CLOSE DROP-TCP-STATUS
      widest PACE-WINDOW-MS TIME:NS-PER-MS * >=
   while repeat ;


\ A body whose pieces come closer together than its body timeout is read whole,
\ though they take longer than it all told.
: PACED-BODY-CASE ( -- )
   s" a body that keeps coming is read whole past its body timeout" T-LABEL
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nContent-Length: 12\r\nConnection: close\r\n\r\n"
   s" twelve bytes" 1 PACED-ASK
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:12}" HAS? TTRUE
   T-LABEL-CLEAR ;


\ A chunked body whose size lines, chunk ends and trailer come in pieces closer
\ together than its body timeout is read whole, though its framing after the
\ last data byte alone takes longer than that.
: PACED-CHUNKED-CASE ( -- )
   s" a chunked body whose framing keeps coming is read whole" T-LABEL
   s\" POST /api/echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n"
   s\" 5\r\nhello\r\n7\r\n, world\r\n0\r\nX-Note: paced past the body timeout\r\n\r\n" 3 PACED-ASK
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   S\" {\qbytes\q:12}" HAS? TTRUE
   T-LABEL-CLEAR ;


\ Sends a byte every PACE-MS, n at most, until the server answers; whether it
\ did by PACE-MS after the last.
: PACE-UNTIL-ANSWERED ( TCP4:connection n -- bool ) {: conn:TCP4:connection n:n :}
   n 0 ?do
      mono-ns {: last:n :}
      conn s" x" RAW-SEND
      [: conn ANSWERED? mono-ns last - PACE-MS TIME:NS-PER-MS * >= or ;] TEST-WAIT:POLL
      conn ANSWERED? if true unloop exit then
   loop
   false ;


\ The drain before a 413 keeps the deadline its window set as it began: a
\ declared length past the cap whose bytes come closer together than the window
\ is answered 413 at that deadline, while they still come.
: OVER-PACED-CASE ( -- )
   s" an over-cap body that keeps coming is answered 413 at its window" T-LABEL
   RAW-OPEN {: big:TCP4:connection :}
   big true TCP4:NODELAY! DROP-TCP-STATUS
   mono-ns {: began:n :}
   big s\" POST /api/refuse-tiny HTTP/1.1\r\nHost: x\r\nContent-Length: 1000\r\n\r\n" RAW-SEND
   big PACE-WINDOW-MS 4 * PACE-MS / PACE-UNTIL-ANSWERED TTRUE
   mono-ns began - PACE-WINDOW-MS TIME:NS-PER-MS * >= TTRUE
   big RAW-DRAIN
   big TCP4:CLOSE DROP-TCP-STATUS
   s" HTTP/1.1 413" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   T-LABEL-CLEAR ;


\ A head keeps the absolute deadline the server's idle, SHARED-MS, sets: one
\ that never ends, sent a byte every PACE-MS, is closed unanswered.
: SLOW-HEAD-CASE ( -- )
   s" a head that keeps coming is closed at the server's idle" T-LABEL
   LOOPBACK 0 SHARED-MS SERVE-ON
   RAW-OPEN {: slow:TCP4:connection :}
   slow true TCP4:NODELAY! DROP-TCP-STATUS
   slow s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nX-Pad: " RAW-SEND
   slow SHARED-MS 4 * PACE-MS / PACE-UNTIL-ANSWERED TTRUE
   slow CLOSED-WITHIN? TTRUE
   slow TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   T-LABEL-CLEAR ;


50000 constant PIECES-BYTES        \ several windows
$4000 constant WINDOW-BYTES        \ a whole window, past what one fill takes

: LETTERS+ ( n n ^VEC:vector<u8> -- ) {: at:n len:n ask:^ :}
   len 0 ?do at i + LETTER ask VEC:PUSH c! loop ;


\ A POST head to the path, whose framing line is given.
: POST-HEAD+ ( str str ^VEC:vector<u8> -- ) {: path:str framing:str ask:^ :}
   s" POST " ask VEC:APPEND
   path ask VEC:APPEND
   s\"  HTTP/1.1\r\nHost: x\r\n" ask VEC:APPEND
   framing ask VEC:APPEND
   s\" \r\n\r\n" ask VEC:APPEND ;


: PING-CLOSE+ ( ^VEC:vector<u8> -- )
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" swap VEC:APPEND ;


: PIECES-PATH$ ( n -- str ) {: size:n :}
   SB-RESET s" /api/body-pieces?" SB-APPEND size FMT:SB-U SB$ ;


: SIZED-PIECES ( str ^VEC:vector<u8> -- ) {: path:str ask:^ :}
   path s" Content-Length: 50000" ask POST-HEAD+
   0 PIECES-BYTES ask LETTERS+
   ask PING-CLOSE+ ;


: CHUNK+ ( n n ^VEC:vector<u8> -- ) {: at:n len:n ask:^ :}
   SB-RESET len FMT:SB-HEX s\" \r\n" SB-APPEND SB$ ask VEC:APPEND
   at len ask LETTERS+
   s\" \r\n" ask VEC:APPEND ;


\ The k-th chunk's most bytes: from one to past a window.
: CHUNK-MOST ( n -- n ) dup * 500 * 1+ ;


: CHUNKED-PIECES ( str ^VEC:vector<u8> -- ) {: path:str ask:^ :}
   path s" Transfer-Encoding: chunked" ask POST-HEAD+
   0 0 begin {: k:n at:n :}
      at PIECES-BYTES <
   while
      k CHUNK-MOST PIECES-BYTES at - min {: len:n :}
      at len ask CHUNK+
      k 1+ at len +
   repeat
   s\" 0\r\nX-Note: end\r\n\r\n" ask VEC:APPEND
   ask PING-CLOSE+ ;


\ The answer about the body, then the ping's, on one connection.
: TOOK-THEN-PING ( str -- ) {: bytes:str :}
   RESPONSES 2 T=
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   bytes HAS? TTRUE
   s" Connection: keep-alive" HAS? TTRUE
   S\" {\qservice\q:\qhttp-test\q}" HAS? TTRUE ;


: SPAN-SIZE-CASE ( n -- ) {: size:n :}
   [: size PIECES-PATH$ swap SIZED-PIECES ;] LONG-EXCHANGE
   S\" {\qbytes\q:50000}" TOOK-THEN-PING
   [: size PIECES-PATH$ swap CHUNKED-PIECES ;] LONG-EXCHANGE
   S\" {\qbytes\q:50000}" TOOK-THEN-PING ;


: SPAN-SIZE-CASES ( -- )
   s" READ takes a body of several windows through a span of any length" T-LABEL
   1 SPAN-SIZE-CASE
   7 SPAN-SIZE-CASE
   WINDOW-BYTES SPAN-SIZE-CASE
   PIECE-ROOM SPAN-SIZE-CASE ;


\ A handler that stops midway leaves the rest to the server, which reads it
\ before the answer and keeps the connection.
: PART-READ-CASE ( -- )
   s" a body READ left midway is dropped and the next request answered" T-LABEL
   [: s" /api/part-read" swap SIZED-PIECES ;] LONG-EXCHANGE
   S\" {\qbytes\q:3}" TOOK-THEN-PING
   \ The first chunk holds one byte.
   [: s" /api/part-read" swap CHUNKED-PIECES ;] LONG-EXCHANGE
   S\" {\qbytes\q:1}" TOOK-THEN-PING ;


: CUT-HEAD$ ( -- str )
   s\" POST /api/body-pieces?3 HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n" ;


\ The body of five bytes cut, its pieces in order: a framing line, or data.
: EACH-CUT-PIECE ( [ str bool -- ] -- ) {: q :}
   s\" 4;x=y\r\n" false q execute
   s" abcd" true q execute
   s\" \r\n" false q execute
   s\" 1\r\n" false q execute
   s" e" true q execute
   s\" \r\n" false q execute
   s\" 0\r\n" false q execute
   s\" X-Note: v\r\n" false q execute
   s\" \r\n" false q execute ;


variable CUT-AT                    \ bytes of REQ$ before the piece
variable CUT-GOT                   \ body bytes before it

\ Sends the request cut there: the server has read to the cut once it took the
\ body bytes before it and its window holds just the line's part before it.
: CUT-CASE ( n n n -- ) {: cut:n part:n got:n :}
   REQ$ cut [:
      HTTP-TEST:HEAD-TAKEN CUT-HEAD$ STR:LEN part + =
      0 HTTP-TEST:BODY-GOT got = and
   ;] RAW-SPLIT
   ECHOED-5 ;


: CUT-PIECE ( str bool -- ) {: piece:str data?:bool :}
   piece STR:LEN 0 ?do
      CUT-AT @ i +  data? if 0 i else i 0 then  CUT-GOT @ +  CUT-CASE
   loop
   piece STR:LEN CUT-AT +!
   data? if piece STR:LEN CUT-GOT +! then ;


: CUT-CASES ( -- )
   s" READ takes a chunked body whose lines and CRLFs a fill cuts at any byte" T-LABEL
   REQ-RESET
   CUT-HEAD$ REQ+
   [: drop REQ+ ;] EACH-CUT-PIECE
   CUT-HEAD$ STR:LEN CUT-AT !
   0 CUT-GOT !
   [: CUT-PIECE ;] EACH-CUT-PIECE ;


: EMPTY-PIECES ( str str -- ) {: framing:str body:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: ask:^ :}
   s" /api/body-pieces?7" framing ask POST-HEAD+
   body ask VEC:APPEND
   ask PING-CLOSE+
   ask VEC:BYTES RAW-EXCHANGE
   ask VEC:DELETE
   S\" {\qbytes\q:0}" TOOK-THEN-PING ;


: EMPTY-READ-CASE ( -- )
   s" READ answers 0 for an empty body" T-LABEL
   s" Content-Length: 0" s" " EMPTY-PIECES
   s" X-Body: none" s" " EMPTY-PIECES
   s" Transfer-Encoding: chunked" s\" 0\r\n\r\n" EMPTY-PIECES ;


: ONE-WAY-CASE ( -- )
   s" a body is read by READ or by BODY$, never both" T-LABEL
   TOLD-RESET
   0 WAY-CODE !
   s\" POST /api/read-first HTTP/1.1\r\nHost: x\r\nContent-Length: 4\r\nConnection: close\r\n\r\nabcd" RAW-ONE
   S\" {\qbytes\q:4}" HAS? TTRUE
   WAY-CODE @ HTTP:E-STATE T=
   s\" HTTP:BODY$ after HTTP:READ; take a request's body by one of them\n" TELLS
   0 WAY-CODE !
   s\" POST /api/body-first HTTP/1.1\r\nHost: x\r\nContent-Length: 4\r\nConnection: close\r\n\r\nabcd" RAW-ONE
   S\" {\qbytes\q:8}" HAS? TTRUE
   WAY-CODE @ HTTP:E-STATE T=
   s\" HTTP:READ after HTTP:BODY$; take a request's body by one of them\n" TELLS ;


: CONTINUE-READ-CASE ( -- )
   s" the first READ sends the 100 its peer expects" T-LABEL
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/body-pieces?1 HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\nConnection: close\r\n\r\n" RAW-SEND
   conn S\" \r\n\r\n" RAW-COLLECT TTRUE
   RES$ s\" HTTP/1.1 100 Continue\r\n\r\n" T$=
   conn s" ab" RAW-SEND
   conn S\" {\qbytes\q:2}" RAW-COLLECT TTRUE
   s" HTTP/1.1 200" BEGINS? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ The chunked body, sent to a handler that lets its read's throw go and to one
\ that catches it: each is answered the status.
: FAILED-CHUNKS ( str str -- ) {: body:str status:str :}
   REQ-RESET
   s\" POST /api/body-pieces-capped?3 HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n" REQ+
   body REQ+
   REQ$ RAW-EXCHANGE
   status BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   0 GIVEN !  0 FIRST-CODE !  0 NEXT-CODE !
   REQ-RESET
   s\" POST /api/caught-read HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n" REQ+
   body REQ+
   REQ$ RAW-EXCHANGE
   status BEGINS? TTRUE
   GIVEN @ 3 T=
   FIRST-CODE @ E-HTTP-BODY-READ T=
   NEXT-CODE @ E-HTTP-BODY-READ T= ;


: FAILED-READ-CASES ( -- )
   s" a chunked body past the cap midway is 413 to a READ, caught or not" T-LABEL
   s\" 4\r\nabcd\r\n5\r\nefghi\r\n0\r\n\r\n" s" HTTP/1.1 413" FAILED-CHUNKS
   s" a malformed chunk is 400 to a READ, caught or not" T-LABEL
   s\" 4\r\nabcd\r\nX\r\n" s" HTTP/1.1 400" FAILED-CHUNKS
   s" a chunk with no CRLF behind it is 400 to a READ, caught or not" T-LABEL
   s\" 4\r\nabcdX\r\n0\r\n\r\n" s" HTTP/1.1 400" FAILED-CHUNKS
   s" a peer that closes midway is 400 to a READ" T-LABEL
   s\" POST /api/body-pieces?3 HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\n\r\nabcd" RAW-SHUT
   s" HTTP/1.1 400" BEGINS? TTRUE
   s" GET" s" /api/ping" FETCH 200 T= ;


: SILENT-READ-CASE ( -- )
   s" a body silent past its timeout is 408 to a READ" T-LABEL
   SLOW-MS HTTP:BODY-TIMEOUT!
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: part:TCP4:connection :}
   part s\" POST /api/body-pieces?3 HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\n\r\nabcd" RAW-SEND
   part TIMED-OUT? TTRUE
   part TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP-TEST:BODY-TIMEOUT-RESET ;


: READ-CASES ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   SPAN-SIZE-CASES
   PART-READ-CASE
   CUT-CASES
   EMPTY-READ-CASE
   ONE-WAY-CASE
   CONTINUE-READ-CASE
   FAILED-READ-CASES
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   SILENT-READ-CASE
   T-LABEL-CLEAR ;


: PING-KEPT ( TCP4:connection -- ) {: conn:TCP4:connection :}
   conn s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   conn S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE ;


: IDLE-PEER-CASE ( -- )
   s" an idle kept connection holds up no other peer" T-LABEL
   RAW-OPEN {: idle:TCP4:connection :}
   idle PING-KEPT
   s" GET" s" /api/ping" FETCH 200 T=
   idle PING-KEPT
   idle TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


: BODY-TIMEOUT-CASES ( -- )
   s" body timeout bounds" T-LABEL
   NO-BODY-TIMEOUT? TTRUE
   s" a negative body timeout is accepted" T-LABEL
   -1 HTTP:BODY-TIMEOUT!
   BODY-MS -1 T=
   s" body timeout bounds" T-LABEL
   FAR-MS 1+ HTTP:BODY-TIMEOUT!
   BODY-MS FAR-MS 1+ T=
   HTTP-TEST:BODY-TIMEOUT-RESET
   NO-BODY-TIMEOUT? TTRUE
   SILENT-BODY-CASE
   SLOW-HEAD-CASE
   OWN-DEADLINE-CASE
   ENDLESS-BODY-CASE
   NOW-BODY-CASE
   PACE-WINDOW-MS HTTP:BODY-TIMEOUT!
   LOOPBACK 0 FAR-MS SERVE-ON
   PACED-BODY-CASE
   PACED-CHUNKED-CASE
   OVER-PACED-CASE
   IDLE-PEER-CASE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   BODY-MS PACE-WINDOW-MS T=
   HTTP-TEST:BODY-TIMEOUT-RESET
   T-LABEL-CLEAR ;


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


\ A connection kept open by a peer that says nothing more is closed by the
\ server's own idle deadline, IDLE-MS past its answer at the soonest.
: IDLE-CASE ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: quiet:TCP4:connection :}
   mono-ns {: began:n :}
   REQ-RESET
   s\" GET /api/short-idle HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   quiet REQ$ RAW-SEND
   quiet S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   s" a kept connection idle past IDLE-MS is closed" T-LABEL
   quiet CLOSED-WITHIN? TTRUE
   mono-ns began - IDLE-MS TIME:NS-PER-MS * >= TTRUE
   quiet TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   T-LABEL-CLEAR ;


\ The body is sent only once its handler has started, so the head read cannot
\ take it.
: LATE-BODY-CASE ( -- )
   0 LATE-BODY-BEGUN !
   0 LATE-BODY-SENT !
   -1 BODY-UNTAKEN !
   RAW-OPEN {: late:TCP4:connection :}
   late s\" POST /api/late-body HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\nConnection: close\r\n\r\n" RAW-SEND
   [: LATE-BODY-BEGUN @ 0<> ;] TEST-WAIT:POLL
   late s" late body" RAW-SEND
   1 LATE-BODY-SENT !
   late RAW-DRAIN
   late TCP4:CLOSE DROP-TCP-STATUS
   HTTP-TEST:BODY-TIMEOUT-RESET
   s" a body queued when its deadline has passed is served from the late budget" T-LABEL
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   RES$ S\" \r\n\r\nlate body" STR:ENDS-WITH? TTRUE
   BODY-UNTAKEN @ 0 T=
   T-LABEL-CLEAR ;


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
\ connection answers the next request with its whole body.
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
   head STR:LEN BLANK-LINE$ STR:LEN - taken + {: cut:n :}
   \ A head read short of its blank line is never compacted: the window only
   \ grows until the rest arrive.
   head cut [: HTTP-TEST:HEAD-TAKEN cut >= ;] RAW-SPLIT
   S\" {\qservice\q:\qhttp-test\q}" HAS? TTRUE
   name TRANSCRIBE ;


: SPLIT-HEAD-CASE ( -- )
   1 s" split-head-1" SPLIT-PING
   2 s" split-head-2" SPLIT-PING
   3 s" split-head-3" SPLIT-PING ;


\ Installing an error hook on a running server is rejected: a server is set up
\ only while none runs.
: HOOK-LIVE-CASES ( -- )
   [: ADD-ERROR-HOOK ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:ON-ERROR" SERVING-SAID ;


: ADD-LIVE-ROUTE ( -- )
   s" GET" s" /api/live" [: PING ;] HTTP:ROUTE ;


: PING-ANSWERS ( -- )
   s" GET" s" /api/ping" FETCH 200 T=
   RES$ S\" {\qservice\q:\qhttp-test\q}" T$= ;


: ROUTE-LIVE-CASES ( -- )
   s" a route added while serving" T-LABEL
   [: ADD-LIVE-ROUTE ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:ROUTE" SERVING-SAID
   PING-ANSWERS
   s" the routes reset while serving" T-LABEL
   [: HTTP:ROUTES-RESET ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:ROUTES-RESET" SERVING-SAID
   PING-ANSWERS
   s" a tree given while serving" T-LABEL
   [: ROOT$ HTTP:STATIC-ROOT ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:STATIC-ROOT" SERVING-SAID
   T-LABEL-CLEAR ;


: GET-ROUTE ( str -- ) s" GET" swap [: PING ;] HTTP:ROUTE ;


: COVERED-CASE ( str str -- )
   {: label:str pattern:str :}
   label T-LABEL
   [: pattern GET-ROUTE ;] HTTP:E-ROUTE TTHROWSQ
   T-LABEL-CLEAR ;


: UNCOVERED-CASE ( str [ -- ] -- )
   {: label:str add :}
   label T-LABEL
   add catch 0 T=
   T-LABEL-CLEAR ;


\ Run before the file's routes are added.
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
   s" a method that is not a token is E-ROUTE" T-LABEL
   [: s\" G\r\nX" s" /items/old" [: PING ;] HTTP:ROUTE ;] HTTP:E-ROUTE TTHROWSQ
   HTTP:ROUTES-RESET
   T-LABEL-CLEAR ;


\ The connection's task retires the kept request before it reads the next, so
\ both the check route and this task find the kept handle no longer served.
: SERVING-CASE ( -- )
   s" GET" s" /api/serving-keep" FETCH 200 T=
   RES$ S\" {\qown\q:true}" T$=
   s" GET" s" /api/serving-check" FETCH 200 T=
   RES$ S\" {\qkept\q:false,\qown\q:true}" T$=
   0 OLD-REQUEST @ HTTP:SERVING? TFALSE ;


: POLICY-CASES ( -- )
   INSTALL-POLICY
   ROOT$ HTTP:STATIC-ROOT
   LOOPBACK 0 FAR-MS SERVE-ON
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


: PARKED-HANDLER-CASE ( -- )
   0 PARKED !
   ROOT$ HTTP:STATIC-ROOT
   SHORT-GRACE
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   REQ-RESET
   s\" GET /api/park HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   held REQ$ RAW-SEND
   PARK-AWAIT
   mono-ns {: began:n :}
   HTTP:STOP
   s" a stop waits out a running handler's grace, then kills it" T-LABEL
   mono-ns began - {: took:n :}
   took HTTP-TEST:STOP-GRACE TIME:NS-PER-MS * >= TTRUE
   HTTP:RUNNING? TFALSE
   HTTP:KILLED-TASKS 1 T=
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   FAR-GRACE
   LOOPBACK 0 FAR-MS SERVE-ON
   s\" GET /api/version HTTP/1.0\r\nHost: x\r\n\r\n"
   S\" {\qversion\q:\qHTTP/1.0\q}" RAW-ASK TTRUE
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   DEFAULT-GRACE
   T-LABEL-CLEAR ;


\ A connection its peer keeps open, waiting under an idle bound far past the
\ stop's, is closed by STOP.
: IDLE-STOP-CASE ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   held REQ$ RAW-SEND
   held S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   mono-ns {: began:n :}
   HTTP:STOP
   s" STOP closes an idle kept connection well inside its grace" T-LABEL
   mono-ns began - {: took:n :}
   took HTTP-TEST:STOP-GRACE TIME:NS-PER-MS * 2 / < TTRUE
   HTTP:KILLED-TASKS 0 T=
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


200 constant KEPT-COUNT            \ connections kept open at once
KEPT-COUNT TYPED-BUFFER KEPT-CONN TCP4:connection


: KEEP-ONE ( n -- ) {: at:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn at KEPT-CONN !
   conn PING-KEPT ;


\ Its own server: each kept connection waits on its own task, under an idle
\ bound far past the case's, and every one of them answers again.
: MANY-KEPT-CASE ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   KEPT-COUNT 0 ?do i KEEP-ONE loop
   s" every kept connection stays open" T-LABEL
   s" Connection: keep-alive" HAS? TTRUE
   s" and answers its next request" T-LABEL
   KEPT-COUNT 0 ?do i KEPT-CONN @ PING-KEPT loop
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   KEPT-COUNT 0 ?do i KEPT-CONN @ TCP4:CLOSE DROP-TCP-STATUS loop
   T-LABEL-CLEAR ;


$40 constant PEERS                 \ idle peers beside a handler that never answers
PEERS TYPED-BUFFER PEER-CONN TCP4:connection
variable OPENED


\ Waits until the listener has taken n connections since its server started.
: TAKEN-AWAIT ( n -- )
   [: HTTP-TEST:TAKEN over >= ;] TEST-WAIT:POLL
   drop ;


\ Stops the server once it has taken its one connection, slot 0 of KEPT-CONN,
\ whose client sends REQ only after the stop is raised and reads the answer
\ once STOP has returned.
: SEND-AFTER-STOP ( -- )
   [: [: HTTP:STOPPING? ;] TEST-WAIT:POLL  0 KEPT-CONN @ REQ$ RAW-SEND ;]
   GATE-OPENER TASK:ACTIVATE
   HTTP:STOP
   GATE-OPENER TASK:JOIN DROP-OPENER-RESULT
   HTTP:KILLED-TASKS 0 T=
   0 KEPT-CONN @ RAW-DRAIN
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s" Connection: close" HAS? TTRUE
   0 KEPT-CONN @ TCP4:CLOSE DROP-TCP-STATUS ;


\ Starts a server, opens slot 0 of KEPT-CONN to it, sends the bytes and waits
\ until the listener has taken it.
: OPEN-SENT ( str -- ) {: bytes:str :}
   LOOPBACK 0 FAR-MS SERVE-ON
   HTTP-TEST:TAKEN {: before:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn 0 KEPT-CONN !
   conn bytes RAW-SEND
   before 1+ TAKEN-AWAIT ;


: HALF-SENT-STOP-CASE ( -- )
   s\" GET /api/ping HTTP/1.1\r\nHo" OPEN-SENT
   REQ-RESET s\" st: x\r\n\r\n" REQ+
   s" a request half sent at a stop is answered, then closed" T-LABEL
   SEND-AFTER-STOP ;


: UNSENT-STOP-CASE ( -- )
   FAR-REQUEST-LINGER
   s" " OPEN-SENT
   REQ-RESET s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   s" a first request sent after a stop is answered" T-LABEL
   SEND-AFTER-STOP
   DEFAULT-REQUEST-LINGER ;


: KEPT-SENT-STOP-CASE ( -- )
   FAR-REQUEST-LINGER
   s" a next request sent on a kept connection after a stop is answered" T-LABEL
   REQ-RESET s\" GET /api/ping HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   REQ$ OPEN-SENT
   0 KEPT-CONN @ S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   SEND-AFTER-STOP
   DEFAULT-REQUEST-LINGER ;


: PEER-OPEN ( -- )
   LOOPBACK TCP4:ADDRESS HTTP:PORT TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF OPENED @ PEER-CONN ! 1 OPENED +! ENDOF
      failed OF drop ENDOF
   ;MATCH ;


\ Each peer opens once the listener has taken the one before: back to back they
\ could overflow the kernel's listen backlog, which may reset the peers past it.
: OPEN-PEERS ( -- )
   0 OPENED !
   HTTP-TEST:TAKEN {: before:n :}
   PEERS 0 ?do
      PEER-OPEN
      before OPENED @ + TAKEN-AWAIT
   loop ;


: CLOSED-PEERS ( -- n )
   0
   OPENED @ 0 ?do i PEER-CONN @ CLOSED-WITHIN? if 1+ then loop ;


: DROP-PEERS ( -- )
   OPENED @ 0 ?do i PEER-CONN @ TCP4:CLOSE DROP-TCP-STATUS loop ;


\ Peers that send nothing each wait on a task of their own while a handler
\ never answers; a stop ends them all without a kill and kills the handler.
: HELD-WITH-PEERS-CASE ( -- )
   0 PARKED !
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: held:TCP4:connection :}
   REQ-RESET
   s\" GET /api/park HTTP/1.1\r\nHost: x\r\n\r\n" REQ+
   held REQ$ RAW-SEND
   PARK-AWAIT
   s" the listener takes every peer while a handler holds its task" T-LABEL
   OPEN-PEERS
   OPENED @ PEERS T=
   1 HELD-STOP
   s" a stop with a held handler and idle peers kills only the handler" T-LABEL
   HTTP:KILLED-TASKS 1 T=
   s" and every peer reads the end of its stream" T-LABEL
   CLOSED-PEERS PEERS T=
   held CLOSED-WITHIN? TTRUE
   held TCP4:CLOSE DROP-TCP-STATUS
   DROP-PEERS
   T-LABEL-CLEAR ;


$1000 constant CHUNK-BYTES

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
   LOOPBACK 0 FAR-MS SERVE-ON
   RAW-OPEN {: conn:TCP4:connection :}
   conn 0 SENDER-CONN !
   REQ-RESET
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" REQ+
   conn REQ$ RAW-SEND
   conn RAW-DRAIN
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   [: CHUNK-BUF CHUNK-BYTES >str KEEP-SENDING ;] SENDER-TASK TASK:ACTIVATE
   [: HTTP-TEST:LEFT HTTP-TEST:TAKEN >= ;] TEST-WAIT:POLL
   HTTP:STOP
   s" the lingering task ended itself" T-LABEL
   HTTP:KILLED-TASKS 0 T=
   SENDER-TASK TASK-AWAIT
   SENDER-TASK TASK:KILL
   conn TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


$1B58 constant FLOOD-EXTENSION    \ most of what a size line may take
variable FLOOD-REJECTION           \ the status the read's end is answered with
TASK:MIN-STACK TASK:TASK FLOOD-TASK


\ ECHO under a body timeout of 0 once the flood has arrived, so its read, which
\ finds its deadline passed, finds bytes, and takes only those then queued.
: FLOODED ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   [: HTTP-TEST:OWN-UNREAD? ;] TEST-WAIT:POLL
   0 OPTION:SOME HTTP-TEST:BODY-TIMEOUT!
   [: asked answer ECHO ;] catch {: code:n :}
   asked HTTP:BODY-REJECTION FLOOD-REJECTION !
   code 0<> if code throw then ;


: FLOOD-ROUTE ( -- )
   s" POST" s" /api/flood" [: FLOODED ;] HTTP:ROUTE ;


\ Opens a connection and floods it: a chunked head, then FLOOD-TASK writing
\ chunk lines faster than the server reads, each carrying FLOOD-EXTENSION bytes
\ of extension and one byte of data, so neither the body cap nor the window ends
\ the request.
: FLOOD ( -- TCP4:connection )
   RAW-OPEN {: conn:TCP4:connection :}
   conn 0 SENDER-CONN !
   conn s\" POST /api/flood HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n" RAW-SEND
   [: REQ$ KEEP-SENDING ;] FLOOD-TASK TASK:ACTIVATE
   conn ;


\ The server's close ends the flooding peer. A cap would end the read with 413,
\ a peer's close with 400.
: FLOOD-CASE ( -- )
   -1 FLOOD-REJECTION !
   FLOOD-ROUTE
   LOOPBACK 0 FAR-MS SERVE-ON
   REQ-RESET
   s" 1;" REQ+
   [char] a FLOOD-EXTENSION REQ-FILL
   s\" \r\nx\r\n" REQ+
   FLOOD {: first:TCP4:connection :}
   s" the flooded connection closes once it has read what arrived by its deadline" T-LABEL
   FLOOD-TASK TASK-AWAIT
   HTTP-TEST:BODY-TIMEOUT-RESET
   FLOOD-REJECTION @ 408 T=
   first TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   FLOOD-TASK TASK:KILL
   T-LABEL-CLEAR ;


: START-ANY-PORT ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON ;


: START-SAME-PORT ( -- )
   LOOPBACK FAILED-PORT @ FAR-MS SERVE-ON ;


\ Setup can fail after the waker opens. The failed start must release it and
\ its static tree, leaving the same port usable.
: SETUP-REJECTION-CASE ( -- )
   1000 HTTP:BODY-TIMEOUT!
   ROOT$ HTTP:STATIC-ROOT
   HTTP:TEST-PREOPEN
   [: START-ANY-PORT ;] E-TASK-SEM-STATE TTHROWSQ
   HTTP:RUNNING? TFALSE
   BODY-MS 1000 T=
   HTTP:STATIC-COUNT 0 T=
   HTTP:PORT FAILED-PORT !
   HTTP:TEST-UNINJECT
   ROOT$ HTTP:STATIC-ROOT
   START-SAME-PORT
   HTTP:RUNNING? TTRUE
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   BODY-MS 1000 T=
   HTTP-TEST:BODY-TIMEOUT-RESET ;


: EADDRINUSE ( -- n ) HB-TARGET-MACOS? if 48 else 98 then ;


\ True when a bind of the loopback port fails with EADDRINUSE; one that
\ succeeds is closed.
: PORT-HELD? ( n -- bool ) {: port:n :}
   LOOPBACK TCP4:ADDRESS port TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:CLOSE-LISTENER DROP-TCP-STATUS false ENDOF
      failed OF TCP4:ERRNO>N EADDRINUSE = ENDOF
   ;MATCH ;


: SOCKET-SAID ( str -- ) HTTP:E-SOCKET REASON:TEXT$ swap T$= ;


\ The rejection of a START after BIND whose config names port n + 1.
: UNFIT-SAID ( n -- ) {: port:n :}
   SB-RESET s" HTTP:START after HTTP:BIND: expected the bound 127.0.0.1:" SB-APPEND
   port FMT:SB-U  s" , or its address with port 0, found 127.0.0.1:" SB-APPEND
   port 1+ FMT:SB-U  s" ; give START the address and port BIND took, or port 0" SB-APPEND
   SB$ SOCKET-SAID ;


\ BIND holds the port 0 chose until START serves it or STOP closes it, and is
\ rejected on a run that is not idle, naming that run.
: BIND-CASES ( -- )
   LOOPBACK 0 FAR-MS CONFIG!
   CFG HTTP:BIND
   HTTP:PORT {: chose:n :}
   s" BIND chooses a port and serves nothing" T-LABEL
   chose 0 > TTRUE
   HTTP:RUNNING? TFALSE
   s" a second BIND is rejected, naming the bound run" T-LABEL
   [: CFG HTTP:BIND ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:BIND: expected an idle server, found a bound one; call HTTP:STOP before binding again"
   STATE-SAID
   s" another bind of the port BIND holds fails with EADDRINUSE" T-LABEL
   chose PORT-HELD? TTRUE
   s" START after BIND naming another port is rejected, and the run stays bound" T-LABEL
   LOOPBACK chose 1+ FAR-MS CONFIG!
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   chose UNFIT-SAID
   HTTP:RUNNING? TFALSE
   chose PORT-HELD? TTRUE
   LOOPBACK 0 FAR-MS CONFIG!
   CFG HTTP:START
   s" START serves the port BIND chose" T-LABEL
   HTTP:PORT chose T=
   s" GET" s" /api/ping" FETCH 200 T=
   s" BIND while serving is rejected, naming the running run" T-LABEL
   [: CFG HTTP:BIND ;] HTTP:E-STATE TTHROWSQ
   s" HTTP:BIND: expected an idle server, found a running one; call HTTP:STOP before binding again"
   STATE-SAID
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   ROOT$ HTTP:STATIC-ROOT
   CFG HTTP:BIND
   HTTP:PORT {: again:n :}
   HTTP:STOP
   s" STOP after BIND alone closes the socket and empties the static tree" T-LABEL
   HTTP:RUNNING? TFALSE
   again PORT-HELD? TFALSE
   HTTP:STATIC-COUNT 0 T=
   T-LABEL-CLEAR ;


create SOCK-DIR PATH-CAP allot   variable SOCK-DIR-U
create SOCK-PATH PATH-CAP allot   variable SOCK-PATH-U
create LOCK-PATH PATH-CAP allot   variable LOCK-PATH-U

: SOCK$ ( -- str ) SOCK-PATH SOCK-PATH-U @ >str ;
: LOCK$ ( -- str ) LOCK-PATH LOCK-PATH-U @ >str ;


: SOCK-DIR! ( -- )
   TEST-SOCKET:DIR {: dir:str :}
   dir STR:DATA SOCK-DIR dir STR:LEN BYTE-COPY
   dir STR:LEN SOCK-DIR-U !
   SOCK-DIR SOCK-DIR-U @ >str s" http-test.sock" SOCK-PATH FS:JOIN-PATH
   SOCK-PATH-U !
   SOCK-DIR SOCK-DIR-U @ >str s" http-test.sock.lock" LOCK-PATH FS:JOIN-PATH
   LOCK-PATH-U ! ;


create LONG-SOCK PATH-CAP allot   variable LONG-SOCK-U

\ A path in the socket directory past what sun_path holds, though a file
\ name can be that long, and its lock's.
: LONG-SOCK$ ( -- str ) LONG-SOCK LONG-SOCK-U @ >str ;
: LONG-LOCK$ ( -- str )
   SB-RESET LONG-SOCK$ SB-APPEND s" .lock" SB-APPEND SB$ ;

: LONG-SOCK! ( -- )
   SOCK-DIR SOCK-DIR-U @ >str
   s" xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx.sock" LONG-SOCK FS:JOIN-PATH LONG-SOCK-U ! ;


create OPEN-DIR PATH-CAP allot   variable OPEN-DIR-U
create OPEN-SOCK PATH-CAP allot   variable OPEN-SOCK-U
create INNER-DIR PATH-CAP allot   variable INNER-DIR-U
create INNER-SOCK PATH-CAP allot   variable INNER-SOCK-U

\ open/s and open/in/s in the socket directory, each directory's mode the
\ case sets.
: OPEN-DIR$ ( -- str ) OPEN-DIR OPEN-DIR-U @ >str ;
: OPEN-SOCK$ ( -- str ) OPEN-SOCK OPEN-SOCK-U @ >str ;
: OPEN-LOCK$ ( -- str ) SB-RESET OPEN-SOCK$ SB-APPEND s" .lock" SB-APPEND SB$ ;
: INNER-DIR$ ( -- str ) INNER-DIR INNER-DIR-U @ >str ;
: INNER-SOCK$ ( -- str ) INNER-SOCK INNER-SOCK-U @ >str ;
: INNER-LOCK$ ( -- str ) SB-RESET INNER-SOCK$ SB-APPEND s" .lock" SB-APPEND SB$ ;

: OPEN-DIR! ( -- )
   SOCK-DIR SOCK-DIR-U @ >str s" open" OPEN-DIR FS:JOIN-PATH OPEN-DIR-U !
   OPEN-DIR$ s" s" OPEN-SOCK FS:JOIN-PATH OPEN-SOCK-U !
   OPEN-DIR$ s" in" INNER-DIR FS:JOIN-PATH INNER-DIR-U !
   INNER-DIR$ s" s" INNER-SOCK FS:JOIN-PATH INNER-SOCK-U ! ;


: WRITABLE-SAID ( -- )
   OPEN-DIR$ FS:ATOMIC-TARGET {: real:str :}
   SB-RESET s" the directory `" SB-APPEND  real SB-APPEND
   s" ` above the unix socket is writable by others; take group and other write from it, or make it sticky"
   SB-APPEND
   SB$ SOCKET-SAID ;


: OWN-SAID ( -- )
   OPEN-DIR$ FS:ATOMIC-TARGET {: real:str :}
   SB-RESET s" the directory `" SB-APPEND  real SB-APPEND
   s" ` holding the unix socket is writable by its group or others; make it writable only by its owner, as 0750 or 0700"
   SB-APPEND
   SB$ SOCKET-SAID ;


\ START on the path in the config is rejected before it makes a socket or lock
\ file.
: OPEN-REJECTED ( str str -- ) {: sock:str lock:str :}
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   HTTP:RUNNING? TFALSE
   sock FS:EXISTS? TFALSE
   lock FS:EXISTS? TFALSE ;


: OPEN-SERVED ( str str -- ) {: sock:str lock:str :}
   CFG HTTP:START
   HTTP:RUNNING? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   sock FS:REMOVE-FILE
   lock FS:REMOVE-FILE ;


\ The socket's own directory is rejected when its group or others may write
\ it, sticky or not, and served when they may only read and search it; a
\ directory above it others may write is served only when sticky.
: OPEN-DIR-CASES ( -- )
   OPEN-DIR!
   OPEN-DIR$ FS:MAKE-DIR
   LOOPBACK 0 FAR-MS CONFIG!
   OPEN-SOCK$ CFG HTTP-CONFIG:UNIX !
   s" a unix socket's own sticky directory others can write is rejected, and makes no lock file"
   T-LABEL
   OPEN-DIR$ $3FF FS:CHMOD-MODE
   OPEN-SOCK$ OPEN-LOCK$ OPEN-REJECTED
   OWN-SAID
   s" a unix socket's own directory its group can write is rejected" T-LABEL
   OPEN-DIR$ $1F8 FS:CHMOD-MODE
   OPEN-SOCK$ OPEN-LOCK$ OPEN-REJECTED
   OWN-SAID
   s" a unix socket's own directory its group can read and search is served" T-LABEL
   OPEN-DIR$ $1E8 FS:CHMOD-MODE
   OPEN-SOCK$ OPEN-LOCK$ OPEN-SERVED
   INNER-DIR$ FS:MAKE-DIR
   INNER-DIR$ $1C0 FS:CHMOD-MODE
   INNER-SOCK$ CFG HTTP-CONFIG:UNIX !
   s" a unix path under a directory others can write is rejected" T-LABEL
   OPEN-DIR$ $1FF FS:CHMOD-MODE
   INNER-SOCK$ INNER-LOCK$ OPEN-REJECTED
   WRITABLE-SAID
   s" a unix path in a 0700 directory under a sticky one others can write is served" T-LABEL
   OPEN-DIR$ $3FF FS:CHMOD-MODE
   INNER-SOCK$ INNER-LOCK$ OPEN-SERVED
   INNER-DIR$ FS:REMOVE-DIR
   OPEN-DIR$ FS:REMOVE-DIR ;


create LINK-W PATH-CAP allot   variable LINK-W-U
create LINK-L PATH-CAP allot   variable LINK-L-U
create LINK-SOCK PATH-CAP allot   variable LINK-SOCK-U
create DEEP-DIR PATH-CAP allot   variable DEEP-DIR-U
create DEEP-SOCK PATH-CAP allot   variable DEEP-SOCK-U

: LINK-W$ ( -- str ) LINK-W LINK-W-U @ >str ;
: LINK-L$ ( -- str ) LINK-L LINK-L-U @ >str ;
: LINK-SOCK$ ( -- str ) LINK-SOCK LINK-SOCK-U @ >str ;
: DEEP-DIR$ ( -- str ) DEEP-DIR DEEP-DIR-U @ >str ;
: DEEP-SOCK$ ( -- str ) DEEP-SOCK DEEP-SOCK-U @ >str ;
: LINK-LOCK$ ( -- str ) SB-RESET LINK-SOCK$ SB-APPEND s" .lock" SB-APPEND SB$ ;
: DEEP-LOCK$ ( -- str ) SB-RESET DEEP-SOCK$ SB-APPEND s" .lock" SB-APPEND SB$ ;


\ w/l/s, short, where l names a directory whose own name leaves its socket's
\ path no room in sun_path.
: LINKED! ( -- )
   SOCK-DIR SOCK-DIR-U @ >str {: dir:str :}
   dir s" w" LINK-W FS:JOIN-PATH LINK-W-U !
   LINK-W$ s" l" LINK-L FS:JOIN-PATH LINK-L-U !
   LINK-L$ s" s" LINK-SOCK FS:JOIN-PATH LINK-SOCK-U !
   dir s" dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd" DEEP-DIR FS:JOIN-PATH DEEP-DIR-U !
   DEEP-DIR$ s" s" DEEP-SOCK FS:JOIN-PATH DEEP-SOCK-U ! ;


: RESOLVED-LONG-SAID ( -- )
   DEEP-DIR$ FS:ATOMIC-TARGET {: real:str :}
   SB-RESET s" bind to " SB-APPEND  real SB-APPEND  s" /s" SB-APPEND
   s" , the resolved path of " SB-APPEND  LINK-SOCK$ SB-APPEND
   s"  failed, errno " SB-APPEND  FS:ENAMETOOLONG FMT:SB-U
   s" : " SB-APPEND  FS:ENAMETOOLONG FS:ERRNO$ SB-APPEND
   ERR$ SB$ STR:CONTAINS? TTRUE ;


: LINKED-START ( -- )
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ ;


\ The server acts on the path the directory check judged: a short path
\ through a link whose target leaves no room in sun_path is rejected, never
\ bound by its short spelling.
: LINKED-CASES ( -- )
   LINKED!
   LINK-W$ FS:MAKE-DIR
   DEEP-DIR$ FS:MAKE-DIR
   DEEP-DIR$ LINK-L$ FS:MAKE-SYMLINK
   s" a short unix path through a link to a deep directory is rejected, and makes no lock file"
   T-LABEL
   LOOPBACK 0 FAR-MS CONFIG!
   LINK-SOCK$ CFG HTTP-CONFIG:UNIX !
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LINKED-START ;] [: STDERR:;CAPTURE ;] finally
   READ-STDERR
   RESOLVED-LONG-SAID
   HTTP:RUNNING? TFALSE
   DEEP-SOCK$ FS:EXISTS? TFALSE
   DEEP-LOCK$ FS:EXISTS? TFALSE
   LINK-LOCK$ FS:EXISTS? TFALSE
   LINK-L$ FS:REMOVE-FILE
   LINK-W$ FS:REMOVE-DIR
   DEEP-DIR$ FS:REMOVE-DIR ;


create NAMED PATH-CAP allot   variable NAMED-U
create NAMED-LOCK PATH-CAP allot   variable NAMED-LOCK-U

: NAMED$ ( -- str ) NAMED NAMED-U @ >str ;
: NAMED-LOCK$ ( -- str ) NAMED-LOCK NAMED-LOCK-U @ >str ;


: NOT-NAMED-SAID ( -- )
   SB-RESET s" the unix path `" SB-APPEND  NAMED$ SB-APPEND
   s" ` names a directory, not a socket; end the path with the socket's name"
   SB-APPEND
   SB$ SOCKET-SAID ;


\ The unix path in NAMED is rejected as a directory's, and the lock file a
\ bind of it would take, `<dir>/.lock`, `<dir>/..lock` or `<dir>/...lock`, is
\ not made.
: NOT-NAMED-CASE ( -- )
   LOOPBACK 0 FAR-MS CONFIG!
   NAMED$ CFG HTTP-CONFIG:UNIX !
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   NOT-NAMED-SAID
   HTTP:RUNNING? TFALSE
   NAMED-LOCK$ FS:EXISTS? TFALSE ;


create NAMED-SUB PATH-CAP allot   variable NAMED-SUB-U

: NAMED-SUB$ ( -- str ) NAMED-SUB NAMED-SUB-U @ >str ;


\ `<sockdir>/`, `<sockdir>/.` and `<sockdir>/sub/..` name directories, not
\ sockets.
: DIRECTORY-NAME-CASES ( -- )
   SOCK-DIR SOCK-DIR-U @ >str {: dir:str :}
   s" a unix path ending in / is rejected, and makes no lock file" T-LABEL
   SB-RESET dir SB-APPEND s" /" SB-APPEND
   SB$ STR:DATA NAMED SB$ STR:LEN BYTE-COPY
   SB$ STR:LEN NAMED-U !
   dir s" .lock" NAMED-LOCK FS:JOIN-PATH NAMED-LOCK-U !
   NOT-NAMED-CASE
   s" a unix path ending in . is rejected, and makes no lock file" T-LABEL
   dir s" ." NAMED FS:JOIN-PATH NAMED-U !
   dir s" ..lock" NAMED-LOCK FS:JOIN-PATH NAMED-LOCK-U !
   NOT-NAMED-CASE
   s" a unix path ending in .. is rejected, and makes no lock file" T-LABEL
   dir s" sub" NAMED-SUB FS:JOIN-PATH NAMED-SUB-U !
   NAMED-SUB$ FS:MAKE-DIR
   NAMED-SUB$ s" .." NAMED FS:JOIN-PATH NAMED-U !
   NAMED-SUB$ s" ...lock" NAMED-LOCK FS:JOIN-PATH NAMED-LOCK-U !
   NOT-NAMED-CASE
   NAMED-SUB$ FS:REMOVE-DIR ;


\ The path's lock taken, as another server holds it: its descriptor.
: HOLD-LOCK ( -- fd )
   LOCK$ FS:OPEN-RDWR-NOFOLLOW {: fd:fd :}
   fd FS-LOCK:TRY TTRUE
   fd ;


: SOCK-INO ( -- n )
   SOCK$ FS:TRY-LSTAT 0= if 0 exit then
   FS:STAT-INO@ ;


: UNIX-CONFIG! ( -- )
   LOOPBACK 0 FAR-MS CONFIG!
   SOCK$ CFG HTTP-CONFIG:UNIX ! ;


\ A socket file at the path that no listener holds, as a server leaves one.
: STALE-SOCKET ( -- )
   SOCK$ UNIX:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:CLOSE-LISTENER DROP-TCP-STATUS ENDOF
      failed OF TCP4:ERRNO>N 0 T= ENDOF
   ;MATCH ;


: SOCKET-FILE? ( -- bool )
   SOCK$ FS:TRY-LSTAT 0= if false exit then
   FS:STAT-MODE@ FS:S-IFMT and $C000 = ;


: UNIX-REFUSED? ( -- bool )
   SOCK$ UNIX:CONNECT
   MATCH TCP4:connect-result
      connected OF TCP4:CLOSE DROP-TCP-STATUS false ENDOF
      failed OF drop true ENDOF
   ;MATCH ;


\ /api/over's answer over the unix socket, read into RES to its close.
: UNIX-OVER ( -- )
   SOCK$ UNIX:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop -1 TCP4:>CONNECTION ENDOF
   ;MATCH {: conn:TCP4:connection :}
   conn s\" GET /api/over HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
   RAW-SEND
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS ;


: OVER-UNIX? ( -- bool )
   UNIX-OVER RES$ s\" \r\n\r\n{\"over\":\"unix\"}" STR:ENDS-WITH? ;


: OVER-TCP ( -- )
   s" GET" s" /api/over" FETCH 200 T=
   RES$ s\" {\"over\":\"tcp\"}" T$= ;


\ A socket listening at the path, as another server's.
: LIVE-SOCKET ( -- TCP4:listener )
   SOCK$ UNIX:BIND
   MATCH TCP4:bind-result
      bound OF ENDOF
      failed OF TCP4:ERRNO>N 0 T= -1 TCP4:>LISTENER ENDOF
   ;MATCH
   dup 4 TCP4:LISTEN DROP-TCP-STATUS ;


\ Whether a connect to the path is accepted on the listener.
: STILL-ACCEPTS? ( TCP4:listener -- bool ) {: lis:TCP4:listener :}
   SOCK$ UNIX:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop false exit ENDOF
   ;MATCH {: peer:TCP4:connection :}
   lis TCP4:ACCEPT
   MATCH TCP4:accept-result
      accepted OF drop drop TCP4:CLOSE DROP-TCP-STATUS true ENDOF
      failed OF drop false ENDOF
   ;MATCH
   peer TCP4:CLOSE DROP-TCP-STATUS ;


: LISTENED-SAID ( -- )
   SB-RESET s" a server is listening at `" SB-APPEND  SOCK$ SB-APPEND
   s" `; stop that server, or give this one another unix path" SB-APPEND
   SB$ SOCKET-SAID ;


: NOT-SOCKET-SAID ( -- )
   SB-RESET s" expected a unix socket, or nothing, at `" SB-APPEND  SOCK$ SB-APPEND
   s" `, found a regular file; remove that file, or give the server another unix path"
   SB-APPEND
   SB$ SOCKET-SAID ;


: UNFIT-UNIX-SAID ( -- )
   SB-RESET s" HTTP:START after HTTP:BIND: expected the unix socket `" SB-APPEND
   SOCK$ SB-APPEND
   s" `, found no unix socket; give START the unix path BIND took" SB-APPEND
   SB$ SOCKET-SAID ;


\ The unix listener beside IPv4, from BIND or START to STOP.
: UNIX-CASES ( -- )
   SOCK-DIR!
   LONG-SOCK!
   s" a regular file at the unix path is rejected and kept, and nothing stays open" T-LABEL
   SOCK$ s" not a socket" FS:WRITE-ALL
   UNIX-CONFIG!
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   NOT-SOCKET-SAID
   SOCK$ FS:FILE? TTRUE
   HTTP:RUNNING? TFALSE
   HTTP:PORT PORT-HELD? TFALSE
   SOCK$ FS:REMOVE-FILE
   s" a unix path a server listens on is rejected and kept, and that server still accepts"
   T-LABEL
   LIVE-SOCKET {: other:TCP4:listener :}
   UNIX-CONFIG!
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   LISTENED-SAID
   HTTP:RUNNING? TFALSE
   HTTP:PORT PORT-HELD? TFALSE
   SOCKET-FILE? TTRUE
   other STILL-ACCEPTS? TTRUE
   other TCP4:CLOSE-LISTENER DROP-TCP-STATUS
   SOCK$ FS:REMOVE-FILE
   s" START replaces a stale socket file and serves the unix socket" T-LABEL
   STALE-SOCKET
   SOCKET-FILE? TTRUE
   UNIX-CONFIG!
   CFG HTTP:START
   OVER-UNIX? TTRUE
   s" HTTP:UNIX? is false over IPv4" T-LABEL
   OVER-TCP
   s" the unix socket's mode is 0666, its lock file's 0600" T-LABEL
   SOCK$ FS:STAT-MODE $1FF and $1B6 T=
   LOCK$ FS:STAT-MODE $1FF and $180 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   s" STOP closes the unix socket and leaves its file" T-LABEL
   UNIX-REFUSED? TTRUE
   SOCKET-FILE? TTRUE
   s" BIND holds both sockets" T-LABEL
   UNIX-CONFIG!
   CFG HTTP:BIND
   HTTP:PORT {: chose:n :}
   chose PORT-HELD? TTRUE
   UNIX-REFUSED? TFALSE
   s" STOP after BIND closes the unix socket and leaves its file" T-LABEL
   HTTP:STOP
   UNIX-REFUSED? TTRUE
   SOCKET-FILE? TTRUE
   UNIX-CONFIG!
   CFG HTTP:BIND
   HTTP:PORT {: rebound:n :}
   s" START after BIND naming no unix path is rejected, and the run stays bound" T-LABEL
   LOOPBACK 0 FAR-MS CONFIG!
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   UNFIT-UNIX-SAID
   HTTP:RUNNING? TFALSE
   rebound PORT-HELD? TTRUE
   s" START after BIND serves both sockets" T-LABEL
   UNIX-CONFIG!
   CFG HTTP:START
   HTTP:PORT rebound T=
   OVER-TCP
   OVER-UNIX? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   s" a unix path whose lock another server holds is rejected, its socket file untouched"
   T-LABEL
   HOLD-LOCK {: held:fd :}
   SOCK-INO {: ino:n :}
   ino 0<> TTRUE
   UNIX-CONFIG!
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   LISTENED-SAID
   HTTP:RUNNING? TFALSE
   HTTP:PORT PORT-HELD? TFALSE
   SOCK-INO ino T=
   held FD>N FS:CLOSE-FD drop
   SOCK$ FS:REMOVE-FILE
   LOCK$ FS:REMOVE-FILE
   s" a path too long for a unix socket is rejected and leaves no lock file" T-LABEL
   LOOPBACK 0 FAR-MS CONFIG!
   LONG-SOCK$ CFG HTTP-CONFIG:UNIX !
   [: CFG HTTP:START ;] HTTP:E-SOCKET TTHROWSQ
   HTTP:RUNNING? TFALSE
   LONG-LOCK$ FS:EXISTS? TFALSE
   OPEN-DIR-CASES
   LINKED-CASES
   DIRECTORY-NAME-CASES
   T-LABEL-CLEAR ;


\ An idle bound past what a deadline's nanoseconds hold still lets STOP wait out
\ a task held in its handler until the stop is raised.
: SATURATED-STOP-CASE ( -- )
   0 PARKED !
   0 GATE TASK:SEMAPHORE-INIT
   LOOPBACK 0 9223372036854 SERVE-ON
   RAW-OPEN {: gated:TCP4:connection :}
   gated s\" GET /api/gate HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   PARK-AWAIT
   [: [: HTTP:STOPPING? ;] TEST-WAIT:POLL  GATE TASK:SIGNAL-SEM ;]
   GATE-OPENER TASK:ACTIVATE
   HTTP:STOP
   HTTP:RUNNING? TFALSE
   HTTP:KILLED-TASKS 0 T=
   GATE-OPENER TASK:JOIN DROP-OPENER-RESULT
   gated RAW-DRAIN
   s" Connection: close" HAS? TTRUE
   gated TCP4:CLOSE DROP-TCP-STATUS
   GATE TASK:SEMAPHORE-DESTROY ;


100 constant GATED-COUNT           \ handlers inside /api/gate at once
GATED-COUNT 2 / constant STOP-GATED  \ of a stop's live connections, those in a handler


: GATE-ASK$ ( -- str )
   s\" GET /api/gate HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" ;


\ Opens KEPT-CONN slot at, asks for /api/gate on it, and waits until the
\ listener has taken it.
: GATED-ONE ( n n -- ) {: at:n before:n :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn at KEPT-CONN !
   conn GATE-ASK$ RAW-SEND
   before at + 1+ TAKEN-AWAIT ;


: GATED-AWAIT ( n -- )
   [: PARKED atomic@ over >= ;] TEST-WAIT:POLL
   drop ;


: OPEN-GATE ( n -- )
   0 ?do GATE TASK:SIGNAL-SEM loop ;


: GATED-START ( -- n )
   0 PARKED !
   0 GATE TASK:SEMAPHORE-INIT
   LOOPBACK 0 FAR-MS SERVE-ON
   HTTP-TEST:TAKEN ;


: CLOSE-KEPT ( n -- )
   0 ?do i KEPT-CONN @ TCP4:CLOSE DROP-TCP-STATUS loop ;


: KILLS-TOGETHER-CASE ( -- )
   0 PARKED !
   0 MET !
   LOOPBACK 0 FAR-MS SERVE-ON
   2 0 ?do
      RAW-OPEN {: conn:TCP4:connection :}
      conn i KEPT-CONN !
      conn s\" GET /api/meet HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   loop
   2 GATED-AWAIT
   2 HELD-STOP
   s" a stop halts every held handler before it waits for one" T-LABEL
   HTTP:KILLED-TASKS 2 T=
   MET atomic@ 2 T=
   2 CLOSE-KEPT
   T-LABEL-CLEAR ;


\ Every handler is inside its route before any answers: no count of tasks
\ below GATED-COUNT reaches that.
: SLOW-HANDLERS-CASE ( -- )
   GATED-START {: before:n :}
   GATED-COUNT 0 ?do i before GATED-ONE loop
   GATED-COUNT GATED-AWAIT
   s" every slow handler runs at once" T-LABEL
   PARKED atomic@ GATED-COUNT T=
   GATED-COUNT OPEN-GATE
   s" and each answers its client" T-LABEL
   GATED-COUNT 0 ?do
      i KEPT-CONN @ s" HTTP/1.1 200 OK" RAW-COLLECT TTRUE
   loop
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   GATED-COUNT CLOSE-KEPT
   GATE TASK:SEMAPHORE-DESTROY
   T-LABEL-CLEAR ;


\ Half of GATED-COUNT connections wait in a handler the stop lets answer,
\ half idle once answered; the stop ends them all and kills none.
: STOP-MANY ( -- )
   GATED-START {: before:n :}
   STOP-GATED 0 ?do i before GATED-ONE loop
   STOP-GATED GATED-AWAIT
   GATED-COUNT STOP-GATED ?do i KEEP-ONE loop
   [: [: HTTP:STOPPING? ;] TEST-WAIT:POLL  STOP-GATED OPEN-GATE ;]
   GATE-OPENER TASK:ACTIVATE
   HTTP:STOP
   s" a stop with many live connections kills no task" T-LABEL
   HTTP:RUNNING? TFALSE
   HTTP:KILLED-TASKS 0 T=
   GATE-OPENER TASK:JOIN DROP-OPENER-RESULT
   GATED-COUNT CLOSE-KEPT
   GATE TASK:SEMAPHORE-DESTROY
   T-LABEL-CLEAR ;


HB-TARGET-LINUX? [if]
variable LISTED

: LISTED+ ( str -- ) drop 1 LISTED +! ;

\ The names in a /proc/self directory; /proc/self/fd's include the one the
\ listing opens.
: LISTED-IN ( str -- n )
   0 LISTED !
   [: LISTED+ ;] FS-LIST:EACH
   LISTED @ ;

: THREADS ( -- n ) s" /proc/self/task" LISTED-IN ;
: DESCRIPTORS ( -- n ) s" /proc/self/fd" LISTED-IN ;

\ A pooled task record keeps its queue's descriptors for the next task
\ (TASK:QUEUE), so the second of two equal runs is the one measured. A joined
\ thread stays listed until the kernel has ended it.
: STOP-MANY-CASE ( -- )
   STOP-MANY
   DESCRIPTORS {: fds:n :}
   STOP-MANY
   s" and a second such run leaves no descriptor behind" T-LABEL
   DESCRIPTORS fds T=
   s" and no thread but the main one" T-LABEL T-LABEL.
   [: THREADS 1 = ;] TEST-WAIT:POLL
   T-LABEL-CLEAR ;
[then]
HB-TARGET-LINUX? 0= [if]
: STOP-MANY-CASE ( -- ) STOP-MANY ;
[then]


: ERROR-HOOK-SERVER ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   s\" GET\r\nHost: x\r\n\r\n"
   s" error_hook: the error hook did not finish this answer (request r0-1)" RAW-ASK TTRUE
   s" HTTP/1.1 400 Bad Request" BEGINS? TTRUE
   s" Content-Type: text/plain; charset=utf-8" HAS? TTRUE
   s" X-Hook" HAS? TFALSE
   s\" GET /api/boom HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   s" error_hook: the error hook did not finish this answer (request r1-1)" RAW-ASK TTRUE
   s" HTTP/1.1 500 Internal Server Error" BEGINS? TTRUE
   s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   S\" {\qservice\q:\qhttp-test\q}" RAW-ASK TTRUE
   s\" POST /api/tiny HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nabcd\r\n0\r\n\r\n"
   s" error_hook: the error hook did not finish this answer (request r3-1)" RAW-ASK TTRUE
   s" HTTP/1.1 413" BEGINS? TTRUE
   HTTP:STOP ;


\ A handler that lets its failed body read's throw out is that read's rejection
\ alone: the hook runs once for it and no fault is logged.
: ERROR-HOOK-CASE ( -- )
   s" the error hook runs once per failure and each fault is logged" T-LABEL
   0 RENDERS !
   [: RENDER-THROWS ;] HTTP:ON-ERROR
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: ERROR-HOOK-SERVER ;] [: STDERR:;CAPTURE ;] finally
   HTTP:RUNNING? TFALSE
   HTTP:KILLED-TASKS 0 T=
   READ-STDERR
   ERR$ s\"  error http: request r0-1 failed, throw -9992\n" STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r1-1 failed, throw -9990 HTTP-TEST:E-BOOM: the http test threw it\n"
   STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r1-1 failed, throw -9992\n" STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r3-1 failed, throw -9992\n" STR:CONTAINS? TTRUE
   ERR$ s" failed, throw -9347" STR:CONTAINS? TFALSE
   RENDERS @ 3 T=
   T-LABEL-CLEAR ;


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
   0 NOTES-TAKEN !
   0 CAPPED-TAKEN !
   SLOW-MS HTTP:BODY-TIMEOUT!
   LOOPBACK 0 FAR-MS SERVE-ON
   s\" GET /api/items/p-secret?token=q-secret HTTP/1.1\r\nHost: x\r\nX-Secret: h-secret\r\nConnection: close\r\n\r\n" RAW-ONE
   s" an answer carries its request's id" T-LABEL
   RES$ S\" \r\nRequest-Id: r0-1\r\n" STR:CONTAINS? TTRUE
   s\" GET /api/nothing HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" GET\r\nHost: x\r\n\r\n" RAW-ONE
   s" an error answer carries its request's id" T-LABEL
   RES$ S\" \r\nRequest-Id: r2-1\r\n" STR:CONTAINS? TTRUE
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nContent-Length: 9\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" POST /api/body-probe HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nok" RAW-ONE
   s\" HEAD /api/nothing HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nabcd\r\n5\r\n" RAW-ONE
   \ Its body stalls past the body timeout, which is answered 408.
   s\" POST /api/uploads HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabc" RAW-ONE
   \ One kept connection: a noted request, then a plain one.
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" GET /api/noted HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   conn S\" {\qservice\q:\qhttp-test\q}" RAW-COLLECT TTRUE
   conn s\" GET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   RAW-SEND
   conn RAW-DRAIN
   conn TCP4:CLOSE DROP-TCP-STATUS
   s\" GET /api/capped HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-ONE
   HTTP:STOP
   HTTP-TEST:BODY-TIMEOUT-RESET
   T-LABEL-CLEAR ;


: UNLOGGED-CASE ( -- )
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LOGGED-SERVER ;] [: STDERR:;CAPTURE ;] finally
   READ-STDERR
   s" without HTTP:LOG a request writes no access line" T-LABEL
   ACCESS-LINES 0 T=
   s" without HTTP:LOG, HTTP:NOTE writes nothing and answers false" T-LABEL
   NOTES-TAKEN @ 0 T=
   T-LABEL-CLEAR ;


\ True when CAPPED's access line holds its first note and `short` alone.
: CAPPED-LINE? ( -- bool )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" req r9-1 GET /api/capped 200 23 B, " v VEC:APPEND
   [char] a LONG-NOTE v VEC:APPEND
   s" , short " v VEC:APPEND
   v VEC:BYTES ACCESS?
   v VEC:DELETE ;


\ LOG is set only while no server runs: this case's own server numbers its
\ connections from 0, one request each but the ninth, which has two, and the
\ error bodies are JSON-ERROR's.
: ACCESS-LOG-CASE ( -- )
   [: JSON-ERROR ;] HTTP:ON-ERROR
   UNLOGGED-CASE
   HTTP:LOG
   s" on a task serving no request, HTTP:NOTE answers false" T-LABEL
   s" unserved" HTTP:NOTE TFALSE
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LOGGED-SERVER ;] [: STDERR:;CAPTURE HTTP-TEST:UNLOG ;] finally
   READ-STDERR
   s" after HTTP:LOG every request read writes one access line" T-LABEL
   ACCESS-LINES 11 T=
   s" req r0-1 GET /api/items/{id} 200 53 B " ACCESS? TTRUE
   s" req r1-1 GET - 404 79 B " ACCESS? TTRUE
   s" req r2-1 - - 400 101 B " ACCESS? TTRUE
   s" req r3-1 POST /api/uploads 413 109 B " ACCESS? TTRUE
   s" req r4-1 POST /api/body-probe taken " ACCESS? TTRUE
   s" req r5-1 HEAD - 404 0 B " ACCESS? TTRUE
   s" req r6-1 POST /api/uploads 413 109 B " ACCESS? TTRUE
   s" req r7-1 POST /api/uploads 408 112 B " ACCESS? TTRUE
   s" a handler's notes join its access line in order, before the time" T-LABEL
   s" req r8-1 GET /api/noted 200 23 B, first, second note " ACCESS? TTRUE
   s" HTTP:NOTE answers true when its text joined the access line" T-LABEL
   NOTES-TAKEN @ 2 T=
   s" the next request on the connection has none of them" T-LABEL
   s" req r8-2 GET /api/ping 200 23 B " ACCESS? TTRUE
   s" HTTP:NOTE drops a note past the bound, then takes a short one" T-LABEL
   CAPPED-TAKEN @ 5 T=
   CAPPED-LINE? TTRUE
   s" after HTTP:LOG no secret is written" T-LABEL
   ERR$ s" secret" STR:CONTAINS? TFALSE
   T-LABEL-CLEAR ;


\ Connection 0 sends nothing and is closed at IDLE-MS, 1 closes at once, 2 is
\ kept after its ping and closed at IDLE-MS. Every task has left before STOP,
\ so no line is a stop's.
: UNOPENED-SERVER ( -- )
   LOOPBACK 0 IDLE-MS SERVE-ON
   RAW-OPEN {: quiet:TCP4:connection :}
   quiet CLOSED-WITHIN? TTRUE
   quiet TCP4:CLOSE DROP-TCP-STATUS
   RAW-OPEN TCP4:CLOSE DROP-TCP-STATUS
   RAW-OPEN {: kept:TCP4:connection :}
   kept PING-KEPT
   kept CLOSED-WITHIN? TTRUE
   kept TCP4:CLOSE DROP-TCP-STATUS
   [: HTTP-TEST:LEFT HTTP-TEST:TAKEN >= ;] TEST-WAIT:POLL
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T= ;


: UNOPENED-CASE ( -- )
   HTTP:LOG
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: UNOPENED-SERVER ;] [: STDERR:;CAPTURE HTTP-TEST:UNLOG ;] finally
   READ-STDERR
   s" a connection that ends before its first request writes why" T-LABEL
   ACCESS-LINES 3 T=
   s"  info http: connection 0 ended before a request, the deadline passed "
   ACCESS? TTRUE
   s"  info http: connection 1 ended before a request, the peer closed "
   ACCESS? TTRUE
   ERR$ s" req r2-1 GET /api/ping 200 " STR:CONTAINS? TTRUE
   s" a kept connection idle after a request writes no such line" T-LABEL
   ERR$ s"  info http: connection 2 " STR:CONTAINS? TFALSE
   T-LABEL-CLEAR ;


$C0000201 constant TEST-NET-1     \ 192.0.2.1, reserved for documentation: no host holds it

variable HELD
variable HELD-PORT
variable REJECTED-ADDRESS
variable REJECTED-PORT
variable REJECTED-CODE


: BIND-HELD ( -- )
   LOOPBACK TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N HELD ! ENDOF
      failed OF drop E-BOOM throw ENDOF
   ;MATCH
   HELD @ TCP4:>LISTENER TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N HELD-PORT ! drop ENDOF
      failed OF drop E-BOOM throw ENDOF
   ;MATCH ;


: HOLD ( -- )
   BIND-HELD
   HELD @ TCP4:>LISTENER 1 TCP4:LISTEN DROP-TCP-STATUS ;


: START-REJECTED ( -- )
   [: REJECTED-ADDRESS @ REJECTED-PORT @ FAR-MS SERVE-ON ;]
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


\ The count of digits str opens with.
: LEAD-DIGITS ( str -- n ) {: s:str :}
   s STR:LEN 0 ?do s STR:DATA i + c@ DIGIT? 0= if i unloop exit then loop
   s STR:LEN ;

\ ERR$ is one line: the time, SB$, then an errno's number and its text.
: REJECTED-LINE? ( -- bool )
   ERR$ {: err:str :}
   SB$ {: want:str :}
   DATE:TIME-LEN want STR:LEN + {: head:n :}
   err STR:LEN head 2 + < if false exit then
   err STR:DATA DATE:TIME-LEN + want STR:LEN >str
   want STR:= 0= if false exit then
   err S\" \n" STR:ENDS-WITH? 0= if false exit then
   err STR:DATA head + err STR:LEN head - 1- >str {: tail:str :}
   tail LEAD-DIGITS {: k:n :}
   k 0= if false exit then
   0 k 0 ?do 10 * tail STR:DATA i + c@ [char] 0 - + loop {: e:n :}
   tail STR:DATA k + tail STR:LEN k - >str {: rest:str :}
   rest s" : " STR:STARTS-WITH? 0= if false exit then
   rest STR:DATA 2 + rest STR:LEN 2 - >str  e FS:ERRNO$ STR:= ;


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


\ Socket activation (sd_listen_fds(3)), which HTTP reads on POSIX: a child engine
\ per case, as LISTEN_PID names one process, runs test/fixtures/http-passed.f
\ with HELD as descriptor 3.
HB-TARGET-WINDOWS? 0= [if]
\ The child for its config's port n; the flag tells it a request waits on
\ HELD, which it answers before it restarts.
: PASSED-REQUEST ( n bool -- PROCESS:request ) {: port:n queued:bool :}
   ENGINE-CANDIDATE:PATH$ PROCESS:NEW
   s" --load" PROCESS:ARG  s" test/fixtures/http-passed.f" PROCESS:ARG
   s" HTTP_PASSED_PORT" port FMT:INT$ PROCESS:ENV
   queued if s" HTTP_PASSED_QUEUED" s" 1" PROCESS:ENV then
   3 >FD HELD @ >FD PROCESS:FD ;


\ The child's status, the head of its stderr kept for ERR$.
: PASSED-RUN ( PROCESS:request -- n )
   PROCESS-STDIO:NULL PROCESS-STDIO:NULL ERR-BUF PROCESS-STDIO:HEAD
   PROCESS:RUN {: e:len status :} drop
   e LEN>N ERR-U !
   status PROCESS:STATUS>RC RC>N ;


\ The child exited 0, its stderr written out when it did not; its status n.
: PASSED-OK ( n -- n ) {: rc:n :}
   rc 0<> if ERR$ type cr then
   rc 0 T=
   rc ;


\ The child's START was rejected with the text in its stderr.
: PASSED-REJECTED ( PROCESS:request str -- ) {: want:str :}
   PASSED-RUN {: rc:n :}
   ERR$ want STR:CONTAINS? {: found:bool :}
   found 0= if ERR$ type cr then
   found TTRUE
   rc 0 T<> ;


: HELD-CLOSE ( -- )
   HELD @ TCP4:>LISTENER TCP4:CLOSE-LISTENER DROP-TCP-STATUS ;


\ LISTEN_PID=1 names another process, so SOCKET-ACTIVATED stays off: it
\ would replace the entry with the child's own pid.
: FOREIGN-PASSED ( -- n )
   0 false PASSED-REQUEST
   s" LISTEN_PID" s" 1" PROCESS:ENV
   s" LISTEN_FDS" s" 1" PROCESS:ENV
   PASSED-RUN PASSED-OK ;


: FOREIGN-CASE ( -- )
   s" sockets passed to another process leave START to bind" T-LABEL
   HOLD
   FOREIGN-PASSED drop
   HELD-CLOSE ;
[then]

\ PROCESS:SOCKET-ACTIVATED is Linux only.
HB-TARGET-LINUX? [if]
: OWN-PASSED ( n bool -- PROCESS:request )
   PASSED-REQUEST PROCESS:SOCKET-ACTIVATED ;


: HELD-CONNECT ( -- TCP4:connection )
   LOOPBACK TCP4:ADDRESS HELD-PORT @ TCP4:PORT TCP4:CONNECT
   MATCH TCP4:connect-result
      connected OF ENDOF
      failed OF drop E-BOOM throw ENDOF
   ;MATCH ;


: PASSED-ASK ( -- str )
   s\" GET /passed HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" ;


\ The child answered the request queued before it started; a child that
\ failed answered nothing, which a read would wait for.
: QUEUED-ANSWERED ( TCP4:connection n -- ) {: conn:TCP4:connection rc:n :}
   rc 0<> if exit then
   conn RAW-DRAIN
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   RES$ s" passed" STR:ENDS-WITH? TTRUE ;


: QUEUED-CASE ( -- )
   s" requests queued on a passed socket, before START and in a STOP"
   T-LABEL
   HOLD
   HELD-CONNECT {: conn:TCP4:connection :}
   conn PASSED-ASK RAW-SEND
   HELD-PORT @ true OWN-PASSED PASSED-RUN PASSED-OK
   conn swap QUEUED-ANSWERED
   conn TCP4:CLOSE DROP-TCP-STATUS
   HELD-CLOSE ;


: UNLISTENED-CASE ( -- )
   s" a passed socket that is not listening is rejected" T-LABEL
   BIND-HELD
   HELD-PORT @ false OWN-PASSED s" not listening" PASSED-REJECTED
   HELD-CLOSE ;


\ The config's port one past the passed socket's.
: MISPLACED-CASE ( -- )
   s" a passed socket on another port than the config's is rejected" T-LABEL
   HOLD
   SB-RESET s" expected the socket systemd passed on 127.0.0.1:" SB-APPEND
   HELD-PORT @ 1+ FMT:SB-U  s" , found 127.0.0.1:" SB-APPEND
   HELD-PORT @ FMT:SB-U
   HELD-PORT @ 1+ false OWN-PASSED SB$ PASSED-REJECTED
   HELD-CLOSE ;


\ HELD as descriptor 4 too, so LISTEN_FDS counts two.
: TWO-FDS-CASE ( -- )
   s" two sockets passed are rejected" T-LABEL
   HOLD
   HELD-PORT @ false PASSED-REQUEST
   4 >FD HELD @ >FD PROCESS:FD
   PROCESS:SOCKET-ACTIVATED
   s" LISTEN_FDS=`2`" PASSED-REJECTED
   HELD-CLOSE ;


: ACTIVATED-CASES ( -- )
   QUEUED-CASE
   UNLISTENED-CASE
   MISPLACED-CASE
   TWO-FDS-CASE ;
[then]
HB-TARGET-LINUX? 0= [if]
: ACTIVATED-CASES ( -- ) ;
[then]

HB-TARGET-WINDOWS? 0= [if]
: PASSED-CASES ( -- )
   ACTIVATED-CASES
   FOREIGN-CASE ;
[then]
HB-TARGET-WINDOWS? [if]
: PASSED-CASES ( -- ) ;
[then]


: SAID ( str -- ) HTTP:E-IDLE REASON:TEXT$ swap T$= ;


\ An idle deadline under 1 ms is rejected before anything opens, with the
\ setting, its value and the fix.
: SETTINGS-CASE ( -- )
   [: LOOPBACK 0 0 SERVE-ON ;] HTTP:E-IDLE TTHROWSQ
   s" HTTP:START's idle 0 ms: expected at least 1 ms; give how long a connection may stay silent, 1 ms or more"
   SAID
   HTTP:RUNNING? TFALSE
   s" a fresh load's stop grace" T-LABEL
   HTTP-TEST:STOP-GRACE DEFAULT-GRACE-MS T=
   T-LABEL-CLEAR ;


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
   MAKE-BIG
   TREE$ HTTP:STATIC-ROOT
   s" every file of a tree past the former bounds" T-LABEL
   HTTP:STATIC-COUNT BIG-FILES T=
   LOOPBACK 0 FAR-MS SERVE-ON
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
   TREE$ FS:REMOVE-TREE
   T-LABEL-CLEAR ;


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
   CYCLE-REJECTED
   T-LABEL-CLEAR ;


: TWO-SELF-LINKS-CASE ( -- )
   s" two links to the root are rejected, not walked" T-LABEL
   NEW-TREE
   s" index.html" INDEX-TEXT$ TREE-FILE
   s" ." s" a" TREE-LINK
   s" ." s" b" TREE-LINK
   CYCLE-REJECTED
   T-LABEL-CLEAR ;


: LINKED-TREE-CASE ( -- )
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
   LOOPBACK 0 FAR-MS SERVE-ON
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
   TREE$ FS:REMOVE-TREE
   T-LABEL-CLEAR ;


variable LATER-U
variable LATER-STATUS             \ the status REPLY answers with
variable LATER-GONE               \ the peer closes before the task answers
variable LATER-TAKEN
variable LATER-ID-FLAG
variable LATER-GO
variable LATER-RESULT             \ 1 when REPLY answered true, 2 when false
variable LATER-CODE               \ what the task's answer threw
TYPED-VARIABLE LATER-WAY [ -- ]   \ how the task answers
1 TYPED-BUFFER LATER-CONN TCP4:connection
TASK:MIN-STACK TASK:TASK LATER-TASK
$40 constant LATER-CAP
LATER-CAP SPAN-BUFFER: LATER-BUF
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


: REPLY-WITH ( str -- ) {: body:str :}
   0 LATER-CONN @ LATER-ID$
   LATER-STATUS @ s" application/json" body HTTP:REPLY
   if 1 else 2 then LATER-RESULT ! ;


: LATER-REPLY ( -- )
   LATER$ REPLY-WITH ;


: HUGE-REPLY ( -- )
   0 HUGE-VALUE @ SPAN:$ REPLY-WITH ;


: CR-TYPE-REPLY ( -- )
   0 LATER-CONN @ LATER-ID$
   LATER-STATUS @ s\" text/plain\r\nX-Forged: 1" LATER$ HTTP:REPLY drop ;


: LATER-WRITE ( -- )
   0 LATER-CONN @ s" later" TCP4:WRITE DROP-TCP-STATUS
   0 LATER-CONN @ TCP4:CLOSE DROP-TCP-STATUS ;


: LATER-ANSWER ( -- )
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
   LATER-TASK TASK-AWAIT ;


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
   LATER-RESULT @ 1 T=
   T-LABEL-CLEAR ;


\ A peer that reset the connection before its answer: REPLY answers false.
: GONE-PEER-CASE ( -- )
   s" REPLY to a peer that reset answers false" T-LABEL
   200 REPLY-ASK {: conn:TCP4:connection :}
   1 LATER-GONE !
   conn TCP4:CLOSE DROP-TCP-STATUS
   1 LATER-GO !
   LATER-TASK TASK-AWAIT
   LATER-RESULT @ 2 T=
   T-LABEL-CLEAR ;


: CR-TYPE-CASE ( -- )
   s" REPLY of a content type with a CR throws and closes" T-LABEL
   200 LATER-STATUS !
   [: CR-TYPE-REPLY ;] LATER-ASK {: conn:TCP4:connection :}
   1 LATER-GO !
   LATER-TASK TASK-AWAIT
   LATER-CODE @ HTTP:E-HEADER T=
   conn CLOSED-WITHIN? TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


\ The peer reads the head and no more of a body far past what the sockets hold,
\ so the halt, however late, finds REPLY still writing. Bytes are left to read
\ before the stream's end, so the reset the peer's writes meet shows the close.
: HALTED-REPLY-CASE ( -- )
   s" a halted REPLY still closes the connection" T-LABEL
   HUGE-VALUE-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 HUGE-VALUE !
   200 LATER-STATUS !
   [: HUGE-REPLY ;] LATER-ASK {: conn:TCP4:connection :}
   1 LATER-GO !
   conn S\" Connection: close\r\n\r\n" RAW-COLLECT TTRUE
   LATER-TASK TASK:HALT
   LATER-TASK TASK-AWAIT
   LATER-RESULT @ 0 T=
   conn [: dup RESET-SEEN? ;] TEST-WAIT:POLL
   TCP4:CLOSE DROP-TCP-STATUS
   0 HUGE-VALUE @ MEM:FREE-SPAN
   T-LABEL-CLEAR ;


: TAKE-OVER-CASES ( -- )
   TAKE-OVER-CASE
   NO-CONTENT-CASE
   GONE-PEER-CASE
   CR-TYPE-CASE
   HALTED-REPLY-CASE
   LATER-TASK TASK:KILL ;


: LOGGED-REPLY ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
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
   s" req r0-1 POST /api/later taken " ACCESS? TTRUE
   T-LABEL-CLEAR ;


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
   mono-ns WATCH-MS @ TIME:NS-PER-MS * + {: deadline:n :}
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
   WATCH-SEEN @ SAW-GONE T=
   T-LABEL-CLEAR ;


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
   conn TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


: CLIENT-HALF-CASE ( -- )
   s" CLIENT-GONE? sees a client that shut its sending side and still reads" T-LABEL
   0 WATCH-RESET
   RAW-OPEN {: conn:TCP4:connection :}
   conn s\" POST /api/watch HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n" RAW-SEND
   [: WATCH-ENTERED @ 0<> ;] TEST-WAIT:POLL
   conn s" ok" RAW-SEND
   conn TCP4:SENDING TCP4:SHUTDOWN DROP-TCP-STATUS
   1 BODY-SENT !
   WATCH-AWAIT
   WATCH-SEEN @ SAW-GONE T=
   conn S\" {\qbytes\q:2}" RAW-COLLECT TTRUE
   conn TCP4:CLOSE DROP-TCP-STATUS
   T-LABEL-CLEAR ;


: CLIENT-GONE-CASES ( -- )
   CLIENT-CLOSED-CASE
   CLIENT-HALF-CASE
   CLIENT-THERE-CASE ;


\ Read after the take-over cases have run.
: TAKEN-ID-CASE ( -- )
   s" CURRENT-ID$ after TAKE-OVER, on the handler's task, is true" T-LABEL
   LATER-ID-FLAG @ 0<> TTRUE
   T-LABEL-CLEAR ;


: ID-FIELDS ( -- str str str )
   RES$ {: res:str :}
   res STR:SPACE 0 STR:SPLIT-NEXT drop {: one:str at:n :}
   res STR:SPACE at STR:SPLIT-NEXT drop {: two:str third:n :}
   one two
   res STR:SPACE third STR:SPLIT-NEXT 2drop ;


: SERVED-ID-CASE ( -- )
   s" CURRENT-ID$ on the serving task is its request's id" T-LABEL
   s" GET" s" /api/current-id" FETCH 200 T=
   ID-FIELDS {: id:str flag:str req:str :}
   flag s" 1" T$=
   id req T$=
   req STR:LEN 0 > TTRUE
   T-LABEL-CLEAR ;


: OWN-TASK-ID-CASE ( -- )
   s" CURRENT-ID$ on a task that serves no request is empty and false" T-LABEL
   HTTP:CURRENT-ID$ TFALSE s" " T$=
   T-LABEL-CLEAR ;


: STATUS-READ-CASE ( -- )
   s" STATUS@ answers 200 before STATUS! and 302 after STATUS! 302" T-LABEL
   s" GET" s" /api/status-probe" FETCH 302 T=
   STATUS-UNSET @ 200 T=
   STATUS-SET @ 302 T=
   T-LABEL-CLEAR ;


: CURRENT-ID-CASES ( -- )
   SERVED-ID-CASE
   OWN-TASK-ID-CASE
   TAKEN-ID-CASE ;


: SERVED-START-CASE ( -- )
   s" CURRENT-START-NS on the serving task is its request's start" T-LABEL
   mono-ns {: sent:n :}
   s" GET" s" /api/current-start" FETCH 200 T=
   START-FLAG @ 0<> TTRUE
   START-SEEN @ START-WANT @ T=
   START-SEEN @ sent >= TTRUE
   T-LABEL-CLEAR ;


: OWN-TASK-START-CASE ( -- )
   s" CURRENT-START-NS on a task that serves no request is 0 and false" T-LABEL
   HTTP:CURRENT-START-NS TFALSE 0 T=
   T-LABEL-CLEAR ;


: CURRENT-START-CASES ( -- )
   SERVED-START-CASE
   OWN-TASK-START-CASE ;


\ The address-space limit: Linux rejects a fresh mapping past it, so only
\ Linux runs the starved cases.
HB-TARGET-LINUX? [if]
variable SAVED-AS                 \ the soft limit the case restores
$1000 constant STATUS-CAP
STATUS-CAP SPAN-BUFFER: STATUS-BUF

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


\ The limit's room past what is mapped: a byte under the region every start
\ maps afresh. The kernel counts whole pages, so the region never fits, whatever
\ pools hold the start's record, stacks and thread.
: AS-HEADROOM ( -- n ) HTTP-TEST:SPAN-BYTES 1- ;


\ The peer is closed, or its connection started; START zeroed the count.
: SETTLED? ( TCP4:connection -- TCP4:connection bool )
   HTTP-TEST:STARTED 0<> if true else RAW-READY? then ;


: STARTED-UNDER ( n -- ) {: limit:n :}
   T-NEXT
   T-FAIL
   s" assert: a connection started under a limit of " type limit FMT:.INT
   s"  bytes, mapped " type MAPPED-BYTES FMT:.INT cr ;


\ One read of the connection into RES, past what RES holds: whether more may
\ come, and whether the read met the peer's end of stream.
: RAW-END-STEP ( TCP4:connection -- bool bool ) {: conn:TCP4:connection :}
   RES @ VEC:COUNT {: old:n :}
   conn old RES-ROOM str> TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N true false ENDOF
      closed OF BLEN>N false true ENDOF
      failed OF drop 0 false false ENDOF
   ;MATCH {: got:n more:bool eof:bool :}
   RES @ old got + VEC:RESIZE-N
   more eof ;


\ Reads the connection to its end into RES: true when the end is the peer's end
\ of stream, not a reset.
: RAW-TO-EOF ( TCP4:connection -- bool ) {: conn:TCP4:connection :}
   RES @ 0 VEC:RESIZE
   begin
      RES @ VEC:COUNT RES-CAP >= if false exit then
      conn RAW-AWAIT
      conn RAW-END-STEP swap 0= if exit then
      drop
   again ;


\ Under the limit a peer's connection cannot start: the listener answers it 500
\ and closes it. A start that went through fails the case at once.
: LIMITED-PEER ( -- )
   MAPPED-BYTES {: mapped:n :}
   mapped 0 > TTRUE
   mapped AS-HEADROOM + {: limit:n :}
   limit AS-LIMIT!
   RAW-OPEN {: peer:TCP4:connection :}
   peer [: SETTLED? ;] TEST-WAIT:POLL drop
   HTTP-TEST:STARTED 0= if
      peer RAW-TO-EOF TTRUE
      RES$ s\" HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\nConnection: close\r\n\r\n" T$=
   else
      limit STARTED-UNDER
   then
   peer TCP4:CLOSE DROP-TCP-STATUS ;


\ Once the limit is lifted the listener accepts again and the next peer is
\ answered.
: STARVED-LISTENER ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   [: OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET drop SAVED-AS ! ;] catch 0 T=
   [: LIMITED-PEER ;] [: SAVED-AS @ AS-LIMIT! ;] finally
   s" GET" s" /api/ping" FETCH 200 T=
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T= ;


variable LINES-FOUND


\ The line counted in LINES-FOUND when it holds the text and ends with the tail.
: LINE-WITH+ ( str str str -- ) {: line:str text:str tail:str :}
   line text STR:CONTAINS? line tail STR:ENDS-WITH? and
   if 1 LINES-FOUND +! then ;


\ The stderr lines that hold the text and end with the tail.
: LINES-WITH ( str str -- n ) {: text:str tail:str :}
   0 LINES-FOUND !
   ERR$ LF [: text tail LINE-WITH+ ;] STR:EACH-SPLIT
   LINES-FOUND @ ;


: STARVED-CONNECTION-CASE ( -- )
   s" a connection the server has no room for is answered 500, closed and logged"
   T-LABEL
   T-LABEL.
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: STARVED-LISTENER ;] [: STDERR:;CAPTURE ;] finally
   HTTP:RUNNING? TFALSE
   READ-STDERR
   ERR$ s"  error http: connection not started, throw " STR:COUNT-SUB 1 T=
   s"  error http: connection not started, throw " s" ; answered 500 and closed"
   LINES-WITH 1 T=
   T-LABEL-CLEAR ;


$100000 constant HOARD-MOST       \ the largest hoarded block, past every block a small request takes
$10 constant HOARD-LEAST          \ the heap's least block: none is left for an error's text
$400 constant FULL-DEADLINES      \ fills AIO's doubling heap; its next size is past the body vector's block, all a body within its inline room gives back
70000 constant STARVED-BODY-BYTES \ past the body vector's inline room: its read grows the vector
HTTP:BODY-START-CAP constant STARVING-BODY-BYTES \ the body vector's inline room: its read grows nothing

STRUCTURE hoarded DERIVE addr
   FIELD older nullable<hoarded>
;STRUCTURE
CAST: >HOARDED ( ^u8 -- ^hoarded )
TYPED-VARIABLE HOARD nullable<hoarded>


: HOARD+ ( n -- ) {: size:n :}
   HEAP:ALLOCATOR size ALLOC:BYTES drop >HOARDED {: block:^hoarded :}
   HOARD @ block HOARDED-OLDER !
   block NULLABLE:SOME HOARD ! ;


: HOARD-SIZE ( n -- ) {: size:n :}
   begin [: size HOARD+ ;] catch dup 0= while drop repeat
   dup E-MEM-MAP <> if throw then
   drop ;


\ From here the heap holds free only what the request gives back to it as it
\ ends.
: STARVE ( -- )
   0 AS-SOFT!
   HOARD-MOST
   begin dup HOARD-LEAST >= while dup HOARD-SIZE 2 / repeat
   drop ;


: FEED ( -- )
   SAVED-AS @ AS-LIMIT!
   begin HOARD @ MATCH nullable
      none OF exit ENDOF
      some OF
         dup HOARDED-OLDER @ HOARD !
         HEAP:ALLOCATOR swap ALLOC:DELETE
      ENDOF
   ;MATCH again ;


\ The handler holds every byte its request's Content-Length declared.
: BODY-WHOLE ( HTTP:request -- ) {: asked:HTTP:request :}
   asked s" content-length" HTTP:HEADER-OF$ drop STR:PARSE-POS
   MATCH option
      some OF ENDOF
      none OF -1 ENDOF
   ;MATCH
   asked HTTP:BODY$ STR:LEN <> if E-BOOM throw then ;


: STARVED-ANSWER ( HTTP:response -- )
   s" starved" HTTP:BODY!
   STARVE ;


\ A body within the vector's inline room gives back only the vector's block as
\ the request ends, which the next request's vector takes: a longer body there
\ finds no room to grow.
: STARVE-BODY ( HTTP:request HTTP:response -- )
   swap BODY-WHOLE
   STARVED-ANSWER ;


: ARM-DEADLINE ( -- )
   FAR-MS >MS AIO:TIMEOUT drop ;


\ Leaves the task's heap of armed deadlines full: its next AIO wait needs a
\ longer one.
: FILL-DEADLINES ( -- )
   FULL-DEADLINES 0 ?do ARM-DEADLINE loop ;


\ Its body is within the vector's inline room, so the request gives back only
\ the vector's block and the doubled deadline heap finds no room. Reading the
\ body may be an AIO wait too, so it comes before the fill.
: STARVE-WAIT ( HTTP:request HTTP:response -- )
   swap BODY-WHOLE
   FILL-DEADLINES
   STARVED-ANSWER ;


\ Its fault is the first AIO wait there is no room for.
: STARVE-FAULT ( HTTP:request HTTP:response -- )
   2drop
   FILL-DEADLINES
   STARVE
   begin ARM-DEADLINE again ;


\ The answer vector, longer than a thread's heap, holds the whole answer before
\ the heap is starved: its send needs no more room.
: STARVE-ANSWER ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer [: dup HUGE-VALUE-BYTES VEC:RESERVE  s" starved" swap VEC:APPEND ;] HTTP:BYTES!
   STARVE ;


: STARVE-ROUTES ( -- )
   s" POST" s" /api/starve-body" [: STARVE-BODY ;] HTTP:ROUTE
   s" POST" s" /api/starve-wait" [: STARVE-WAIT ;] HTTP:ROUTE
   s" POST" s" /api/starve-fault" [: STARVE-FAULT ;] HTTP:ROUTE
   s" GET" s" /api/starve-answer" [: STARVE-ANSWER ;] HTTP:ROUTE ;


: STARVED-HEADED ( str str n ^VEC:vector<u8> -- ) {: path:str headers:str len:n ask:^ :}
   s" POST " ask VEC:APPEND
   path ask VEC:APPEND
   s\"  HTTP/1.1\r\nHost: x\r\n" ask VEC:APPEND
   headers ask VEC:APPEND
   s" Content-Length: " ask VEC:APPEND
   len FMT:INT$ ask VEC:APPEND
   s\" \r\n\r\n" ask VEC:APPEND
   BIG-VALUE len >str ask VEC:APPEND ;


: STARVED-POST ( str ^VEC:vector<u8> -- ) {: path:str ask:^ :}
   path s" " STARVED-BODY-BYTES ask STARVED-HEADED ;


\ The peer asks for the close, so the fault's 500 closes the connection
\ however the drain of its body ends.
: STARVE-FAULT-ASK ( ^VEC:vector<u8> -- ) {: ask:^ :}
   s" /api/starve-fault" s\" Connection: close\r\n" STARVED-BODY-BYTES ask STARVED-HEADED ;


: STARVE-BODY-ASK ( ^VEC:vector<u8> -- ) {: ask:^ :}
   s" /api/starve-body" s" " STARVING-BODY-BYTES ask STARVED-HEADED
   s" /api/starve-body" ask STARVED-POST ;


: STARVE-WAIT-ASK ( ^VEC:vector<u8> -- ) {: ask:^ :}
   s" /api/starve-wait" s" " STARVING-BODY-BYTES ask STARVED-HEADED ;


: STARVE-ANSWER-ASK ( ^VEC:vector<u8> -- )
   s\" GET /api/starve-answer HTTP/1.1\r\nHost: x\r\n\r\n" swap VEC:APPEND ;


\ The ping's access line makes the buffer the task logs its later lines in.
\ RES holds what the server sends after the ping. The second quotation runs
\ once the ask is sent. Room comes back once the task, which may linger after
\ its half-close, has left.
: STARVED-EXCHANGE ( [ ^VEC:vector<u8> -- ] [ TCP4:connection -- ] -- )
   {: fill sent :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: ask:^VEC:vector<u8> :}
   ask fill execute
   RAW-OPEN {: conn:TCP4:connection :}
   conn PING-KEPT
   [: conn ask VEC:BYTES RAW-SEND  conn sent execute  conn RAW-DRAIN
      conn TCP4:CLOSE DROP-TCP-STATUS ;]
   [: [: HTTP-TEST:LEFT HTTP-TEST:TAKEN >= ;] TEST-WAIT:POLL  FEED ;] finally
   ask VEC:DELETE ;


: STARVED-READS ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   [: STARVE-BODY-ASK ;] [: drop ;] STARVED-EXCHANGE
   s" a request with no room for its body is answered 500 and closed" T-LABEL
   RESPONSES 2 T=
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s" starvedHTTP/1.1 500 Internal Server Error" HAS? TTRUE
   s" Connection: close" HAS? TTRUE
   s" Request-Id: r0-3" HAS? TTRUE
   s" GET" s" /api/ping" FETCH 200 T=
   [: STARVE-ANSWER-ASK ;]
   [: TCP4:SENDING TCP4:SHUTDOWN DROP-TCP-STATUS ;] STARVED-EXCHANGE
   s" an answer longer than a thread's heap is sent whole after the heap is starved" T-LABEL
   RESPONSES 1 T=
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   RES$ s" starved" STR:ENDS-WITH? TTRUE
   s" GET" s" /api/ping" FETCH 200 T=
   \ Its body is within the vector's inline room, so the request gives back only
   \ the vector's block: the kept connection's wait is held to no block larger.
   [: >r s" /api/starve-body" s" " STARVING-BODY-BYTES r> STARVED-HEADED ;]
   [: TCP4:SENDING TCP4:SHUTDOWN DROP-TCP-STATUS ;] STARVED-EXCHANGE
   s" a kept connection needs no room until a request begins" T-LABEL
   RESPONSES 1 T=
   RES$ s" starved" STR:ENDS-WITH? TTRUE
   [: STARVE-WAIT-ASK ;] [: drop ;] STARVED-EXCHANGE
   s" a failed wait for a request closes without an answer" T-LABEL
   RESPONSES 1 T=
   RES$ s" starved" STR:ENDS-WITH? TTRUE
   [: STARVE-FAULT-ASK ;] [: drop ;] STARVED-EXCHANGE
   s" a 500 for want of memory reaches a peer whose body is unread" T-LABEL
   RESPONSES 1 T=
   s" HTTP/1.1 500 Internal Server Error" BEGINS? TTRUE
   s" Request-Id: r6-2" HAS? TTRUE
   \ Part of a next request's head follows the wait's request: reading the rest
   \ is an AIO wait the full deadline heap has no room for, a throw inside
   \ READ-REQUEST on a kept connection.
   [: dup STARVE-WAIT-ASK  s\" GET /api/ping HTTP/1.1\r\n" swap VEC:APPEND ;]
   [: drop ;] STARVED-EXCHANGE
   s" a failed head read on a kept connection is answered 500 and closed" T-LABEL
   RESPONSES 2 T=
   s" HTTP/1.1 200 OK" BEGINS? TTRUE
   s" starvedHTTP/1.1 500 Internal Server Error" HAS? TTRUE
   s" Request-Id: r7-3" HAS? TTRUE
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   T-LABEL-CLEAR ;


: ERR-LINES ( str -- n ) ERR$ swap STR:COUNT-SUB ;

: STARVED-READ-CASE ( -- )
   STARVE-ROUTES
   ADD-ERROR-HOOK
   OS-LIMIT:ADDRESS-SPACE OS-LIMIT:GET drop SAVED-AS !
   HTTP:LOG
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: STARVED-READS ;] [: STDERR:;CAPTURE HTTP-TEST:UNLOG ;] finally
   READ-STDERR
   s" a failed read's access line names no other request" T-LABEL
   ACCESS-LINES 16 T=
   s" req r0-2 POST /api/starve-body 200 7 B " ACCESS? TTRUE
   s" req r0-3 POST /api/starve-body 500 " ERR-LINES 1 T=
   s" req r2-2 GET /api/starve-answer 200 7 B " ACCESS? TTRUE
   s" req r6-2 POST /api/starve-fault 500 " ERR-LINES 1 T=
   s" req r7-3 - - 500 " ERR-LINES 1 T=
   s" every failure is logged and the linger after a 500 fails none" T-LABEL
   s"  error http: request r0-3 failed, throw -3201 " ERR-LINES {: body:n :}
   s"  error http: request r6-2 failed, throw -3201 " ERR-LINES {: fault:n :}
   s"  error http: request r7-3 failed, throw -3201 " ERR-LINES {: head:n :}
   body 0 > TTRUE  fault 0 > TTRUE  head 0 > TTRUE
   s"  error http: connection failed, throw -3201 " ERR-LINES 1 T=
   s"  error " ERR-LINES body fault + head + 1+ T=
   T-LABEL-CLEAR ;
[then]
HB-TARGET-LINUX? 0= [if]
: STARVED-CONNECTION-CASE ( -- ) ;
: STARVED-READ-CASE ( -- ) ;
[then]


\ GET /api/pieces?<steps>: each letter of the query is one step of the handler,
\ in STEP. T before one keeps the code it throws, 0 for none, in TRIES and goes
\ on. The pieces are one run of PATTERN, so a byte lost or moved shows.
251 constant PATTERN-STEP         \ prime: no room or piece length repeats it
1 TYPED-BUFFER PATTERN SPAN:span<u8>
variable GIVEN-U                  \ body bytes the steps gave
variable TRYING
16 constant TRIES-MOST
TRIES-MOST TYPED-BUFFER TRIES n
variable TRIES-N
variable PIECES-DONE              \ raised as each such handler ends
1 TYPED-BUFFER PIECES-CONN TCP4:connection
variable PIECES-TOOK              \ set: the handler took PIECES-CONN and closes it
TYPED-VARIABLE GOT ^VEC:vector<u8> \ an answer longer than RES holds
variable GOT-ERRNO                \ what its last read failed with, 0 for none


: PATTERN$ ( n n -- str ) {: at:n len:n :}
   0 PATTERN @ at PATTERN-STEP mod len SPAN:SUB SPAN:$ ;


: PATTERN-MAKE ( -- )
   HTTP-TEST:ROOM 3 * PATTERN-STEP + {: len:n :}
   len MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 PATTERN !
   len 0 ?do i PATTERN-STEP mod >U8 0 PATTERN @ i SPAN:U8! loop ;


\ The body bytes one step gives.
: STEP-BYTES ( n -- n )
   HTTP-TEST:ROOM {: room:n :}
   case
      [char] o of 1 endof
      [char] f of 5 endof
      [char] s of room 1- endof
      [char] r of room endof
      [char] l of room 1+ endof
      [char] t of room 3 * endof
      [char] b of 5 endof
      0 swap
   endcase ;


: STEPS-BYTES ( str -- n ) {: steps:str :}
   0 steps STR:LEN 0 ?do steps STR:DATA i + c@ STEP-BYTES + loop ;


\ The length of every piece in the steps, and so many bytes more.
: STATE-LENGTH ( HTTP:request HTTP:response n -- )
   {: asked:HTTP:request answer:HTTP:response more:n :}
   asked HTTP:QUERY$ STEPS-BYTES more + {: len:n :}
   answer s" content-LENGTH" len FMT:INT$ HTTP:HEADER! ;


: GIVE ( HTTP:response n -- ) {: answer:HTTP:response len:n :}
   answer GIVEN-U @ len PATTERN$ HTTP:WRITE
   len GIVEN-U +! ;


\ Writes until a send fails.
: GIVE-ON ( HTTP:response -- ) {: answer:HTTP:response :}
   LARGE-CAP 0 ?do answer 0 HTTP-TEST:ROOM 3 * PATTERN$ HTTP:WRITE loop ;


: TAKE-PIECES ( HTTP:request -- )
   HTTP:TAKE-OVER drop 0 PIECES-CONN !
   1 PIECES-TOOK ! ;


: STEP ( HTTP:request HTTP:response n -- )
   {: asked:HTTP:request answer:HTTP:response c:n :}
   c STEP-BYTES 0<> c [char] b <> and if answer c STEP-BYTES GIVE exit then
   c case
      [char] e of answer s" " HTTP:WRITE endof
      [char] b of answer 0 5 PATTERN$ HTTP:BODY! endof
      [char] j of answer [: PING-BODY ;] HTTP:JSON! endof
      [char] y of answer [: s" bytes" swap VEC:APPEND ;] HTTP:BYTES! endof
      [char] x of answer 418 s" stop" s" the pieces are dropped" HTTP:ERROR! endof
      [char] h of answer s" X-Late" s" yes" HTTP:HEADER! endof
      [char] 2 of answer 200 HTTP:STATUS! endof
      [char] 3 of answer 304 HTTP:STATUS! endof
      [char] 4 of answer 204 HTTP:STATUS! endof
      [char] L of asked answer 0 STATE-LENGTH endof
      [char] M of asked answer 1 STATE-LENGTH endof
      [char] S of asked answer -1 STATE-LENGTH endof
      [char] H of answer s" Content-Length" s" 1000000000000" HTTP:HEADER! endof
      [char] N of answer s" Content-Length" s" 5x" HTTP:HEADER! endof
      [char] E of answer s" Content-Length" s" " HTTP:HEADER! endof
      [char] O of answer s" Content-Length" s" 99999999999999999999" HTTP:HEADER! endof
      [char] k of asked TAKE-PIECES endof
      [char] B of asked HTTP:BODY$ drop endof
      [char] R of asked 1 TAKE-PIECE drop endof
      [char] g of asked HTTP:CLIENT-GONE? drop endof
      [char] w of answer GIVE-ON endof
      [char] z of E-BOOM throw endof
   endcase ;


: TRIED+ ( n -- )
   TRIES-N @ TRIES !
   1 TRIES-N +! ;


: RUN-STEP ( HTTP:request HTTP:response n -- )
   {: asked:HTTP:request answer:HTTP:response c:n :}
   c [char] T = if 1 TRYING ! exit then
   TRYING @ 0= if asked answer c STEP exit then
   0 TRYING !
   [: asked answer c STEP ;] catch TOLD+ TRIED+ ;


: PIECES-END ( -- )
   PIECES-TOOK @ 0<> if 0 PIECES-CONN @ TCP4:CLOSE DROP-TCP-STATUS then
   1 PIECES-DONE +! ;


: PIECES ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   0 GIVEN-U ! 0 TRYING ! 0 TRIES-N ! 0 PIECES-TOOK !
   TOLD-RESET
   HTTP-TEST:MARK
   asked HTTP:QUERY$ {: steps:str :}
   [: steps STR:LEN 0 ?do asked answer steps STR:DATA i + c@ RUN-STEP loop ;]
   [: PIECES-END ;] finally ;


: PIECES-ROUTES ( -- )
   PATTERN-MAKE
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW GOT !
   s" GET" s" /api/pieces" [: PIECES ;] HTTP:ROUTE
   s" HEAD" s" /api/pieces" [: PIECES ;] HTTP:ROUTE
   s" POST" s" /api/pieces" [: PIECES ;] HTTP:ROUTE ;


: PIECES-FREE ( -- )
   GOT @ VEC:DELETE
   0 PATTERN @ MEM:FREE-SPAN ;


\ Whether the bytes are the pattern's first n.
: PATTERNED? ( str n -- bool ) {: bytes:str n:n :}
   bytes STR:LEN n <> if false exit then
   n 0 ?do
      bytes STR:DATA i + c@ i PATTERN-STEP mod <> if false unloop exit then
   loop
   true ;


\ By CURL, which holds the answer to its framing: the status, and the body in
\ GOT.
: GOT-FETCH ( str -- n ) {: path:str :}
   GOT @ 0 VEC:RESIZE
   OPEN-HANDLE {: subject:CURL:handle :}
   subject path URL-FOR CURL:URL! DROP-CURL-STATUS
   subject LARGE-CAP GOT @ TAKE-INTO drop
   subject CURL:CLEANUP ;


: PIECES-PATH ( str -- str ) {: steps:str :}
   REQ-RESET s" /api/pieces?" REQ+ steps REQ+ REQ$ ;


: PIECES-WHOLE ( str -- ) {: steps:str :}
   steps T-LABEL
   steps PIECES-PATH GOT-FETCH 200 T=
   GOT @ VEC:BYTES steps STEPS-BYTES PATTERNED? TTRUE
   T-LABEL-CLEAR ;


\ One read of n bytes at most behind what GOT holds; false at the end, whose
\ errno GOT-ERRNO keeps.
: GOT-READ ( TCP4:connection n -- bool ) {: conn:TCP4:connection most:n :}
   GOT @ VEC:COUNT {: old:n :}
   GOT @ old most + VEC:RESIZE-N
   0 GOT-ERRNO !
   conn GOT @ VEC:SPAN old SPAN:SKIP SPAN:$ str> TCP4:TRANSFER-BYTES TCP4:READ
   MATCH TCP4:read-result
      data OF BLEN>N true ENDOF
      closed OF drop 0 false ENDOF
      failed OF TCP4:ERRNO>N GOT-ERRNO ! 0 false ENDOF
   ;MATCH {: got:n more:bool :}
   GOT @ old got + VEC:RESIZE-N
   more ;


\ What the server still sends until it closes, behind what GOT holds.
: GOT-REST ( TCP4:connection -- ) {: conn:TCP4:connection :}
   begin conn RAW-AWAIT  conn RES-CAP GOT-READ 0= until
   conn TCP4:CLOSE DROP-TCP-STATUS ;


\ What the server sends until it closes, in GOT.
: GOT-DRAIN ( TCP4:connection -- )
   GOT @ 0 VEC:RESIZE
   GOT-REST ;


: GOT-RAW ( str -- ) {: bytes:str :}
   RAW-OPEN {: conn:TCP4:connection :}
   conn bytes RAW-SEND
   conn GOT-DRAIN ;


\ A request's method and steps, then its version and the rest of it.
: PIECES-RAW ( str str str -- ) {: method:str steps:str rest:str :}
   REQ-RESET
   method REQ+ s"  /api/pieces?" REQ+ steps REQ+ rest REQ+
   REQ$ GOT-RAW ;


: CLOSE-HEADERS ( -- str )
   s\"  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" ;


: HTTP10-HEADERS ( -- str )
   s\"  HTTP/1.0\r\nConnection: keep-alive\r\n\r\n" ;


: PIECES-GET ( str -- ) {: steps:str :}
   s" GET" steps CLOSE-HEADERS PIECES-RAW ;


: GOT$ ( -- str )  GOT @ VEC:BYTES ;


: GOT-HAS? ( str -- bool ) {: want:str :}
   GOT$ want STR:CONTAINS? ;


\ Where GOT's body begins: past the first empty line.
: BODY-AT ( -- n )
   GOT$ s\" \r\n\r\n" STR:FIND-SUB MATCH option
      some OF IDX>N 4 + ENDOF
      none OF GOT$ STR:LEN ENDOF
   ;MATCH ;


: GOT-HEAD$ ( -- str )
   GOT$ STR:DATA BODY-AT >str ;


: GOT-BODY$ ( -- str )
   GOT @ VEC:SPAN BODY-AT SPAN:SKIP SPAN:$ ;


: HEAD-COUNT ( str -- n ) {: want:str :}
   GOT-HEAD$ want STR:COUNT-SUB ;


: HEAD-HAS ( str -- ) {: want:str :}
   want HEAD-COUNT 1 T= ;


\ Every way a piece meets the room, chunked and under a stated length.
: PIECES-WHOLE-CASE ( -- )
   s" osrltofr" PIECES-WHOLE
   s" Losrltofr" PIECES-WHOLE
   s" tttfff" PIECES-WHOLE
   s" Lttofe" PIECES-WHOLE
   s" sosososlrer" PIECES-WHOLE
   s" Llssrt" PIECES-WHOLE
   s" ro" PIECES-WHOLE
   s" Lro" PIECES-WHOLE ;


\ The body of a chunked answer whose chunks hold the lengths a and b of the
\ pattern, 0 for no second one, is what follows its head.
: CHUNKS-ARE ( n str n str -- )
   {: a:n a-line:str b:n b-line:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: want:^VEC:vector<u8> :}
   a-line want VEC:APPEND  0 a PATTERN$ want VEC:APPEND
   b 0<> if b-line want VEC:APPEND  a b PATTERN$ want VEC:APPEND then
   s\" \r\n0\r\n\r\n" want VEC:APPEND
   GOT-BODY$ want VEC:BYTES STR:= TTRUE
   want VEC:DELETE ;


\ A full room is a chunk, and a piece longer than the room is one chunk with
\ what had gathered before it.
: PIECES-FRAMING-CASE ( -- )
   HTTP-TEST:ROOM {: room:n :}
   s" an answer in pieces past the room is chunked by the room" T-LABEL
   s" lf" PIECES-GET
   s\" Transfer-Encoding: chunked\r\n" HEAD-HAS
   s" Content-Length" HEAD-COUNT 0 T=
   room s\" 10000\r\n" 6 s\" \r\n6\r\n" CHUNKS-ARE
   s" a longer piece is one chunk with the bytes gathered before it" T-LABEL
   s" ft" PIECES-GET
   GOT-BODY$ s\" 30005\r\n" STR:STARTS-WITH? TTRUE
   GOT-BODY$ STR:LEN 7 room 3 * + 5 + 7 + T=
   s" tf" PIECES-GET
   room 3 * s\" 30000\r\n" 5 s\" \r\n5\r\n" CHUNKS-ARE
   s" under a stated length the pieces go as they are" T-LABEL
   s" Llf" PIECES-GET
   s" Transfer-Encoding" HEAD-COUNT 0 T=
   s\" Content-Length: 65542\r\n" HEAD-HAS
   s" ontent-" HEAD-COUNT 1 T=
   GOT-BODY$ room 6 + PATTERNED? TTRUE
   T-LABEL-CLEAR ;


\ Pieces that fit the room are one answer under the one length, and so is a body
\ that fills it.
: PIECES-SHORT-CASE ( -- )
   s" a short answer in pieces goes whole with its length" T-LABEL
   s" fehof" PIECES-GET
   s\" Content-Length: 11\r\n" HEAD-HAS
   s\" X-Late: yes\r\n" HEAD-HAS
   s" Transfer-Encoding" HEAD-COUNT 0 T=
   GOT-BODY$ 11 PATTERNED? TTRUE
   s" r" PIECES-GET
   s\" Content-Length: 65536\r\n" HEAD-HAS
   GOT-BODY$ HTTP-TEST:ROOM PATTERNED? TTRUE
   s" an empty piece alone is an empty body" T-LABEL
   s" e" PIECES-GET
   s\" Content-Length: 0\r\n" HEAD-HAS
   T-LABEL-CLEAR ;


: PIECES-HTTP10-CASE ( -- )
   s" an HTTP/1.0 answer in pieces ends at the close" T-LABEL
   s" GET" s" lf" HTTP10-HEADERS PIECES-RAW
   s" Transfer-Encoding" HEAD-COUNT 0 T=
   s" Content-Length" HEAD-COUNT 0 T=
   s\" Connection: close\r\n" HEAD-HAS
   GOT-BODY$ HTTP-TEST:ROOM 6 + PATTERNED? TTRUE
   GOT-ERRNO @ 0 T=
   s" one its handler's throw cuts ends in a reset" T-LABEL
   s" GET" s" lfz" HTTP10-HEADERS PIECES-RAW
   GOT-ERRNO @ ECONNRESET T=
   s" one cut short of the length it stated ends at the close" T-LABEL
   s" GET" s" Mlf" HTTP10-HEADERS PIECES-RAW
   GOT-BODY$ STR:LEN HTTP-TEST:ROOM T=
   GOT-ERRNO @ 0 T=
   T-LABEL-CLEAR ;


\ The head alone: what it says of the length, and no body.
: HEAD-ALONE ( str str str -- ) {: method:str steps:str line:str :}
   steps T-LABEL
   method steps CLOSE-HEADERS PIECES-RAW
   line HEAD-HAS
   GOT-BODY$ STR:LEN 0 T= ;


: PIECES-BODYLESS-CASE ( -- )
   s" HEAD" s" tfo" s\" Content-Length: 196614\r\n" HEAD-ALONE
   s" HEAD" s" fo" s\" Content-Length: 6\r\n" HEAD-ALONE
   s" HEAD" s" Mtf" s\" Content-Length: 196614\r\n" HEAD-ALONE
   s" HEAD" s" M" s\" Content-Length: 1\r\n" HEAD-ALONE
   s" GET" s" 3tf" s" HTTP/1.1 304 " HEAD-ALONE
   s" Content-Length" HEAD-COUNT 0 T=
   s" GET" s" 3M" s\" Content-Length: 1\r\n" HEAD-ALONE
   s" GET" s" 4Mtf" s" HTTP/1.1 204 " HEAD-ALONE
   s" Content-Length" HEAD-COUNT 0 T=
   s" GET" s" 3fT23tT2" s" HTTP/1.1 304 " HEAD-ALONE
   s" a status with a body cannot follow pieces dropped for one without" T-LABEL
   0 TRIES @ 0 T=  1 TRIES @ HTTP:E-STATE T=
   s\" HTTP:STATUS! gives a body to an answer whose HTTP:WRITE bytes a status without one dropped; set the status before the first HTTP:WRITE\n"
   TELLS
   s" f3f2f" PIECES-GET
   GOT-BODY$ 15 PATTERNED? TTRUE
   T-LABEL-CLEAR ;


\ Both answers of two requests sent at once come over the one connection.
: PIECES-KEPT ( str -- ) {: steps:str :}
   steps T-LABEL
   s" GET" steps
   s\"  HTTP/1.1\r\nHost: x\r\n\r\nGET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
   PIECES-RAW
   s\" Connection: keep-alive\r\n" HEAD-HAS
   GOT$ s" HTTP/1.1 200 OK" STR:COUNT-SUB 2 T=
   GOT$ S\" {\qservice\q:\qhttp-test\q}" STR:ENDS-WITH? TTRUE
   T-LABEL-CLEAR ;


: PIECES-KEPT-CASE ( -- )
   s" lf" PIECES-KEPT
   s" Llf" PIECES-KEPT
   s" ff" PIECES-KEPT ;


\ Every step tried threw the code.
: TRIES-ARE ( n -- ) {: code:n :}
   TRIES-N @ 0 > TTRUE
   TRIES-N @ 0 ?do i TRIES @ code T= loop ;


\ What the handler leaves unread of the request's body is read before the first
\ of its answer goes, and the connection is kept.
: PIECES-DRAIN ( str -- ) {: steps:str :}
   HTTP-TEST:UNMARK
   RAW-OPEN {: conn:TCP4:connection :}
   REQ-RESET s" POST /api/pieces?" REQ+ steps REQ+
   s\"  HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabc" REQ+
   conn REQ$ RAW-SEND
   conn [: dup 3 REFUSED-READ? ;] TEST-WAIT:POLL drop
   conn ANSWERED? TFALSE
   conn s\" defGET /api/ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-SEND
   conn GOT-DRAIN
   HTTP-TEST:UNMARK
   s\" Connection: keep-alive\r\n" HEAD-HAS
   GOT$ s" HTTP/1.1 200 OK" STR:COUNT-SUB 2 T= ;


: PIECES-DRAIN-CASE ( -- )
   s" an answer in pieces waits for the unread body" T-LABEL
   s" lf" PIECES-DRAIN
   s" an answer in pieces waits for the rest of a body READ began" T-LABEL
   s" RlTRf" PIECES-DRAIN
   TRIES-N @ 1 T=
   HTTP:E-STATE TRIES-ARE
   s\" HTTP:READ after the answer's first bytes went; call it before the first HTTP:WRITE\n"
   TELLS
   T-LABEL-CLEAR ;


\ The line TOLD holds for a call after the answer's first bytes, and for a
\ whole body after a piece.
: SENT+ ( str -- )
   SB-APPEND
   s\"  after the answer's first bytes went; call it before the first HTTP:WRITE\n"
   SB-APPEND ;

: PIECED+ ( str -- )
   SB-APPEND
   s\"  after HTTP:WRITE; give a body whole or in pieces, never both\n"
   SB-APPEND ;

: PIECED-BODIES+ ( -- )
   s" HTTP:BODY!" PIECED+  s" HTTP:JSON!" PIECED+  s" HTTP:BYTES!" PIECED+ ;

: WHOLE-TOLD ( -- )
   s\" HTTP:WRITE after a whole body; give a body whole or in pieces, never both\n"
   TELLS ;


: PIECES-STATE-CASE ( -- )
   s" once its first bytes went, nothing of an answer changes" T-LABEL
   s" lT2ThTxTbTjTyTkTBTRf" PIECES-GET
   TRIES-N @ 9 T=
   HTTP:E-STATE TRIES-ARE
   SB-RESET
   s" HTTP:STATUS!" SENT+  s" HTTP:HEADER!" SENT+  s" HTTP:ERROR!" SENT+
   PIECED-BODIES+
   s" HTTP:TAKE-OVER" SENT+  s" HTTP:BODY$" SENT+  s" HTTP:READ" SENT+
   SB$ TELLS
   HTTP-TEST:ROOM s\" 10000\r\n" 6 s\" \r\n6\r\n" CHUNKS-ARE
   s" a body is given whole or in pieces" T-LABEL
   s" fTbTjTyf" PIECES-GET
   TRIES-N @ 3 T=
   HTTP:E-STATE TRIES-ARE
   SB-RESET PIECED-BODIES+ SB$ TELLS
   GOT-BODY$ 10 PATTERNED? TTRUE
   s" bTf" PIECES-GET
   HTTP:E-STATE TRIES-ARE  WHOLE-TOLD
   s" jTf" PIECES-GET
   HTTP:E-STATE TRIES-ARE  WHOLE-TOLD
   s" yTf" PIECES-GET
   HTTP:E-STATE TRIES-ARE  WHOLE-TOLD
   GOT-BODY$ s" bytes" T$=
   s" a handler that took the connection writes no piece" T-LABEL
   s" kTf" PIECES-GET
   HTTP:E-STATE TRIES-ARE
   s\" HTTP:WRITE after HTTP:TAKE-OVER; use the connection and the bytes it gave\n"
   TELLS
   GOT$ STR:LEN 0 T=
   s" CLIENT-GONE? answers while the answer goes" T-LABEL
   s" lTg" PIECES-GET
   0 TRIES-ARE
   T-LABEL-CLEAR ;


: PIECES-LENGTH-CASE ( -- )
   s" Content-Length beside BODY! is one line" T-LABEL
   s" Lb" PIECES-GET
   s\" Content-Length: 5\r\n" HEAD-HAS
   s" ontent-" HEAD-COUNT 1 T=
   s" a length that is not digits is E-HEADER" T-LABEL
   s" TNTETOb" PIECES-GET
   TRIES-N @ 3 T=
   HTTP:E-HEADER TRIES-ARE
   s\" Content-Length: 5\r\n" HEAD-HAS
   T-LABEL-CLEAR ;


\ Answered 500 whole: the throw came before the first send.
: PIECES-500 ( str -- ) {: steps:str :}
   steps T-LABEL
   steps PIECES-GET
   s" HTTP/1.1 500 " HEAD-HAS
   GOT-BODY$ s" internal: the handler did not finish this request" STR:STARTS-WITH? TTRUE
   T-LABEL-CLEAR ;


\ Cut after its first n bytes: no end of body and no second answer.
: PIECES-CUT ( str n -- ) {: steps:str n:n :}
   steps T-LABEL
   steps PIECES-GET
   GOT$ s" HTTP/1.1 " STR:COUNT-SUB 1 T=
   s" HTTP/1.1 200 OK" HEAD-HAS
   GOT-BODY$ STR:LEN n T=
   GOT-ERRNO @ 0 T=
   T-LABEL-CLEAR ;


: PIECES-FAULT-CASE ( -- )
   HTTP-TEST:ROOM {: room:n :}
   s" ffz" PIECES-500
   s" Mfz" PIECES-500
   s" Mf" PIECES-500
   s" Sff" PIECES-500
   s" Mb" PIECES-500
   s" Sl" PIECES-500
   s" ffx" PIECES-GET
   s" an error answer drops the pieces and the length" T-LABEL
   s" HTTP/1.1 418 " HEAD-HAS
   GOT-BODY$ s" stop: the pieces are dropped (request r" STR:STARTS-WITH? TTRUE
   s" Mffx" PIECES-GET
   s" HTTP/1.1 418 " HEAD-HAS
   s" lfz" room 7 + PIECES-CUT
   s" Mlf" room PIECES-CUT
   s" Stf" room 3 * PIECES-CUT
   s" StTf" room 3 * PIECES-CUT
   s" a piece past the stated length is E-STATE" T-LABEL
   HTTP:E-STATE TRIES-ARE
   s\" HTTP:WRITE past the Content-Length HTTP:HEADER! stated, 196612; state the body's length, or none\n"
   TELLS
   T-LABEL-CLEAR ;


\ A body read that failed in the handler, which went on to answer: the client
\ gets that read's rejection.
: PIECES-REJECTED-CASE ( -- )
   s" a failed body read is answered, not the pieces after it" T-LABEL
   s" POST" s" TBl"
   s\"  HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n" PIECES-RAW
   s" HTTP/1.1 400 " HEAD-HAS
   GOT$ s" HTTP/1.1 " STR:COUNT-SUB 1 T=
   T-LABEL-CLEAR ;


: PIECES-CASES ( -- )
   PIECES-WHOLE-CASE
   PIECES-FRAMING-CASE
   PIECES-SHORT-CASE
   PIECES-HTTP10-CASE
   PIECES-BODYLESS-CASE
   PIECES-KEPT-CASE
   PIECES-DRAIN-CASE
   PIECES-STATE-CASE
   PIECES-LENGTH-CASE
   PIECES-FAULT-CASE
   PIECES-REJECTED-CASE ;


\ What the error hook answers: a page longer than the room, one past the length
\ it states, a short one that differs from it, or a page it throws out of.
ENUM error-page whole past differs cut ;ENUM
TYPED-VARIABLE ERROR-PAGE error-page


: STATE-3 ( HTTP:response -- ) s" Content-Length" s" 3" HTTP:HEADER! ;


: PIECES-ERROR ( HTTP:response n str str -- )
   {: answer:HTTP:response status:n code:str message:str :}
   answer status HTTP:STATUS!
   0 GIVEN-U !
   ERROR-PAGE @ MATCH error-page
      whole OF answer HTTP-TEST:ROOM 1+ GIVE  answer 5 GIVE ENDOF
      past OF answer STATE-3  answer HTTP-TEST:ROOM 1+ GIVE ENDOF
      differs OF answer STATE-3  answer 5 GIVE ENDOF
      cut OF answer HTTP-TEST:ROOM 1+ GIVE  1 throw ENDOF
   ;MATCH ;


\ That page's hook throws before its head has gone: the client gets the default.
: ERROR-DEFAULT ( error-page -- )
   ERROR-PAGE !
   s\" GET\r\nHost: x\r\n\r\n" GOT-RAW
   s" HTTP/1.1 400 " HEAD-HAS
   GOT-BODY$ s" error_hook: " STR:STARTS-WITH? TTRUE
   SB-RESET s" Content-Length: " SB-APPEND GOT-BODY$ STR:LEN FMT:SB-U
   SB$ HEAD-HAS
   s" ontent-Length" HEAD-COUNT 1 T= ;


: HOOKED ( str n -- ) {: path:str status:n :}
   path GOT-FETCH status T=
   GOT$ HTTP-TEST:ROOM 6 + PATTERNED? TTRUE ;


\ The hook answers the server's own rejections and a fault in pieces too.
: PIECES-HOOK-CASE ( -- )
   construct error-page whole ERROR-PAGE !
   [: PIECES-ERROR ;] HTTP:ON-ERROR
   LOOPBACK 0 FAR-MS SERVE-ON
   s" an error hook answers in pieces" T-LABEL
   s" /api/nothing" 404 HOOKED
   s" /api/boom" 500 HOOKED
   s" ffz" PIECES-PATH 500 HOOKED
   s\" POST /api/refuse-tiny HTTP/1.1\r\nHost: x\r\nContent-Length: 6\r\n\r\nabcdef" GOT-RAW
   s" HTTP/1.1 413 " HEAD-HAS
   HTTP-TEST:ROOM s\" 10000\r\n" 6 s\" \r\n6\r\n" CHUNKS-ARE
   s" a fault after a failed body read gets that read's rejection alone" T-LABEL
   s" POST" s" TBz"
   s\"  HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n" PIECES-RAW
   GOT$ s" HTTP/1.1 " STR:COUNT-SUB 1 T=
   s" HTTP/1.1 400 " HEAD-HAS
   s" a hook that throws leaves none of the length it stated" T-LABEL
   construct error-page past ERROR-DEFAULT
   construct error-page differs ERROR-DEFAULT
   s" a hook that throws once its answer has begun cuts it" T-LABEL
   construct error-page cut ERROR-PAGE !
   s\" GET /api/nothing HTTP/1.1\r\nHost: x\r\n\r\n" GOT-RAW
   GOT$ s" HTTP/1.1 " STR:COUNT-SUB 1 T=
   s" HTTP/1.1 404 " HEAD-HAS
   GOT-BODY$ STR:LEN HTTP-TEST:ROOM 7 + T=
   HTTP:STOP
   T-LABEL-CLEAR ;


\ The peer reads the head and leaves the body unread.
: PIECES-BEGUN ( str str -- TCP4:connection ) {: steps:str rest:str :}
   REQ-RESET s" GET /api/pieces?" REQ+ steps REQ+ rest REQ+
   RAW-OPEN {: conn:TCP4:connection :}
   conn REQ$ RAW-SEND
   conn s" HTTP/1.1 200 OK" RAW-COLLECT TTRUE
   conn ;


\ Then it closes.
: PIECES-LEFT ( str -- ) {: steps:str :}
   PIECES-DONE @ {: before:n :}
   steps CLOSE-HEADERS PIECES-BEGUN TCP4:CLOSE DROP-TCP-STATUS
   before [: dup PIECES-DONE @ < ;] TEST-WAIT:POLL drop ;


: STOP-AT-ONCE ( -- )
   HTTP-TEST:STOP-GRACE {: grace:n :}
   0 HTTP-TEST:STOP-GRACE!
   HTTP:STOP
   grace HTTP-TEST:STOP-GRACE! ;


: PIECES-STOP-CASE ( -- )
   s" a stop that ends an HTTP/1.0 answer in pieces resets it" T-LABEL
   LOOPBACK 0 FAR-MS SERVE-ON
   s" w" HTTP10-HEADERS PIECES-BEGUN {: conn:TCP4:connection :}
   STOP-AT-ONCE
   HTTP:KILLED-TASKS 1 T=
   conn GOT-DRAIN
   GOT-ERRNO @ ECONNRESET T=
   T-LABEL-CLEAR ;


: LOGGED-PIECES ( -- )
   LOOPBACK 0 FAR-MS SERVE-ON
   s" lf" PIECES-GET
   s" ff" PIECES-GET
   s" lfz" PIECES-GET
   s" Mlf" PIECES-GET
   s" w" PIECES-LEFT
   s" HTwTf" PIECES-LEFT
   s" WRITE to a peer that left throws E-HTTP-BODY-WRITE, and again after it" T-LABEL
   TRIES-N @ 2 T=
   E-HTTP-BODY-WRITE TRIES-ARE
   s" HEAD" s" tf" CLOSE-HEADERS PIECES-RAW
   s" lh" PIECES-GET
   s" w" CLOSE-HEADERS PIECES-BEGUN {: conn:TCP4:connection :}
   STOP-AT-ONCE
   conn TCP4:CLOSE DROP-TCP-STATUS
   s" a stop ends a handler whose peer has stopped reading" T-LABEL
   HTTP:KILLED-TASKS 1 T=
   T-LABEL-CLEAR ;


: PIECES-LOG-CASE ( -- )
   HTTP:LOG
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: LOGGED-PIECES ;] [: STDERR:;CAPTURE HTTP-TEST:UNLOG ;] finally
   READ-STDERR
   s" an answer in pieces is logged with the bytes given" T-LABEL
   s" req r0-1 GET /api/pieces 200 65542 B " ACCESS? TTRUE
   s" req r1-1 GET /api/pieces 200 10 B " ACCESS? TTRUE
   s" req r6-1 HEAD /api/pieces 200 0 B " ACCESS? TTRUE
   s" a cut answer is unsent, its handler's fault reported" T-LABEL
   s" req r2-1 GET /api/pieces 200 unsent " ACCESS? TTRUE
   s" req r3-1 GET /api/pieces 200 unsent " ACCESS? TTRUE
   s" req r7-1 GET /api/pieces 200 unsent " ACCESS? TTRUE
   s" req r8-1 GET /api/pieces 200 unsent " ACCESS? TTRUE
   ERR$ s"  error http: request r2-1 failed, throw -9990 " STR:CONTAINS? TTRUE
   ERR$ s\"  error http: request r3-1 failed, throw -9340 E-HTTP-STATE: HTTP:HEADER! stated a Content-Length of 65543 for a body of 65542 bytes; state the body's length, or none\n"
   STR:CONTAINS? TTRUE
   s" a handler that calls HEADER! after its first WRITE went is told so" T-LABEL
   ERR$ s\"  error http: request r7-1 failed, throw -9340 E-HTTP-STATE: HTTP:HEADER! after the answer's first bytes went; call it before the first HTTP:WRITE\n"
   STR:CONTAINS? TTRUE
   s" a peer that left is no fault" T-LABEL
   s" req r4-1 GET /api/pieces 200 unsent " ACCESS? TTRUE
   s" req r5-1 GET /api/pieces 200 unsent " ACCESS? TTRUE
   ERR$ s"  error " STR:COUNT-SUB 3 T=
   T-LABEL-CLEAR ;


\ A body, given whole, past what both ends' sockets hold.
: UNREAD-WHOLE ( HTTP:request HTTP:response -- )
   {: asked:HTTP:request answer:HTTP:response :}
   answer 0 HUGE-VALUE @ SPAN:$ HTTP:BODY!
   answer 200 HTTP:STATUS! ;


: UNREAD-ROUTES ( -- )
   s" GET" s" /api/unread" [: UNREAD-WHOLE ;] HTTP:ROUTE ;


\ Three peers that read nothing: of a whole answer, of one in pieces and of a
\ detached REPLY. Each keeps its connection until every task has left.
: UNREAD-SERVER ( -- )
   LOOPBACK 0 IDLE-MS SERVE-ON
   RAW-OPEN {: whole:TCP4:connection :}
   whole s\" GET /api/unread HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   [: HTTP-TEST:TAKEN 1 >= ;] TEST-WAIT:POLL
   PIECES-DONE @ {: before:n :}
   RAW-OPEN {: pieces:TCP4:connection :}
   pieces s\" GET /api/pieces?HTwTf HTTP/1.1\r\nHost: x\r\n\r\n" RAW-SEND
   [: HTTP-TEST:TAKEN 2 >= ;] TEST-WAIT:POLL
   200 LATER-STATUS !
   [: HUGE-REPLY ;] LATER-ASK {: later:TCP4:connection :}
   1 LATER-GO !
   s" a peer that reads nothing for the idle ends its handler's WRITE" T-LABEL
   before [: dup PIECES-DONE @ < ;] TEST-WAIT:POLL drop
   TRIES-N @ 2 T=
   E-HTTP-BODY-WRITE TRIES-ARE
   s" and a REPLY, which answers false" T-LABEL
   LATER-TASK TASK-AWAIT
   LATER-RESULT @ 2 T=
   s" each connection's task leaves and its record is given back" T-LABEL
   [: HTTP-TEST:LEFT 3 >= ;] TEST-WAIT:POLL
   [: HTTP-TEST:NONE-LIVE? ;] TEST-WAIT:POLL
   whole TCP4:CLOSE DROP-TCP-STATUS
   pieces TCP4:CLOSE DROP-TCP-STATUS
   later TCP4:CLOSE DROP-TCP-STATUS
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T= ;


: UNREAD-CASE ( -- )
   HUGE-VALUE-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN 0 HUGE-VALUE !
   HTTP:LOG
   ERR-PATH-MAKE
   ERR-PATH$ STDERR:CAPTURE
   [: UNREAD-SERVER ;]
   [: STDERR:;CAPTURE HTTP-TEST:UNLOG LATER-TASK TASK:KILL ;] finally
   0 HUGE-VALUE @ MEM:FREE-SPAN
   READ-STDERR
   s" an answer its client stopped reading is logged as unread" T-LABEL
   s" req r0-1 GET /api/unread 200 unread " ACCESS? TTRUE
   s" req r1-1 GET /api/pieces 200 unread " ACCESS? TTRUE
   s" req r2-1 POST /api/later taken " ACCESS? TTRUE
   s" and is no fault" T-LABEL
   ERR$ s"  error " STR:CONTAINS? TFALSE
   T-LABEL-CLEAR ;


HB-TARGET-WINDOWS? 0= [if]
2 constant TCP-MAXSEG             \ on Linux and macOS
1000 constant SLOW-SEGMENT        \ the longest segment the slow reader's server end sends
$10000 constant SLOW-SNDBUF       \ and its send buffer
$1000 constant SLOW-RCVBUF        \ the slow reader's receive buffer, pinned once it has connected
$10000 constant SLOW-FIRST        \ what it reads at once: the window it offered as it connected
$800 constant SLOW-BYTES          \ what it reads each PACE-MS after that
40 constant SLOW-READS
500 constant SLOW-IDLE-MS
4 SPAN-BUFFER: OPT-VAL


: SOCKET-OPT! ( fd n n n -- ) {: f:fd level:n opt:n val:n :}
   4 0 ?do val i 8 * rshift >U8 OPT-VAL i SPAN:U8! loop
   f FD>N level opt OPT-VAL SPAN:$ OS-SOCKET:OPTION! 0 T= ;


\ SLOW-READS reads of SLOW-BYTES at most, PACE-MS apart; the widest gap between
\ two, in ns.
: SLOW-READ ( TCP4:connection -- n ) {: conn:TCP4:connection :}
   0 mono-ns
   SLOW-READS 0 ?do {: widest:n last:n :}
      [: mono-ns last - PACE-MS TIME:NS-PER-MS * >= ;] TEST-WAIT:POLL
      mono-ns {: now:n :}
      conn SLOW-BYTES GOT-READ drop
      widest now last - max now
   loop
   drop ;


\ Its first read opens the server end's window to the 32 KiB it then sends at a
\ time. Past that a small buffer makes the client acknowledge every two or three
\ reads, while it takes 14 to free the server's buffer for one more send: its
\ reads show in the count of bytes unacknowledged well within the idle, and in
\ a send only past it. A client with a gap of a quarter of the idle shows
\ nothing, so it asks again.
: SLOW-ASK ( -- )
   begin
      RAW-OPEN {: conn:TCP4:connection :}
      conn TCP4:CONNECTION-FD OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-RCVBUF SLOW-RCVBUF SOCKET-OPT!
      conn s\" GET /api/pieces?Lttt HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" RAW-SEND
      GOT @ 0 VEC:RESIZE
      begin
         conn RAW-AWAIT
         conn RES-CAP GOT-READ 0=  GOT @ VEC:COUNT SLOW-FIRST >=  or
      until
      conn SLOW-READ {: widest:n :}
      conn GOT-REST
      widest 4 * SLOW-IDLE-MS TIME:NS-PER-MS * >=
   while repeat ;


: SLOW-READER-CASE ( -- )
   s" a client that reads a little at a time gets every byte" T-LABEL
   LOOPBACK 0 SLOW-IDLE-MS SERVE-ON
   HTTP-TEST:LISTEN-FD OS-SOCKET:SOL-SOCKET OS-SOCKET:SO-SNDBUF SLOW-SNDBUF SOCKET-OPT!
   HTTP-TEST:LISTEN-FD OS-SOCKET:IPPROTO-TCP TCP-MAXSEG SLOW-SEGMENT SOCKET-OPT!
   SLOW-ASK
   HTTP:STOP
   GOT-BODY$ HTTP-TEST:ROOM 9 * PATTERNED? TTRUE
   T-LABEL-CLEAR ;
[then]
HB-TARGET-WINDOWS? [if]
\ Winsock tells nothing of what a peer acknowledged, so a slow one is dropped.
: SLOW-READER-CASE ( -- ) ;
[then]


: LIFECYCLE ( -- )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW RES !
   RES @ RES-CAP VEC:RESERVE
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW TOLD !
   TOLD @ TOLD-CAP VEC:RESERVE
   SETTINGS-CASE
   MAKE-STATIC
   ROUTE-COVER-CASES
   INSTALL-ROUTES
   LATER-ROUTE
   WATCH-ROUTE
   PIECES-ROUTES
   UNREAD-ROUTES
   0 SCRIPT-U !
   ROOT$ HTTP:STATIC-ROOT
   HTTP:STATIC-COUNT 2 T=
   LOOPBACK 0 FAR-MS SERVE-ON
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
   CONTROL-TARGET-CASE
   HOST-CASE
   BIG-HEADER-CASE
   BIG-BODY-CASE
   OVER-BODY-CASE
   LONG-SEGMENT-BODY-CASE
   CODING-CASE
   CHUNKED-CASE
   UNREAD-BODY-CASE
   DRAIN-CLOSED-CASE
   CONTINUE-CASES
   SWALLOW-CASE
   BODY-PROBE-CASE
   KEEP-ALIVE-CASE
   CLOSE-CASE
   HEAD-CASE
   LATE-BODY-CASE
   WRITER-RECOVERY-CASE
   SPLIT-HEAD-CASE
   HOOK-LIVE-CASES
   ROUTE-LIVE-CASES
   SERVING-CASE
   TAKE-OVER-CASES
   CLIENT-GONE-CASES
   CURRENT-ID-CASES
   CURRENT-START-CASES
   STATUS-READ-CASE
   PARAM-CASES
   COOKIE-CASE
   OWNED-BYTES-CASE
   BAD-HEADER-CASE
   HANDLER-CLOSE-CASE
   NINE-SEGMENT-CASE
   PIECES-CASES
   \ Last: their requests would lengthen the ids the transcript pins.
   HOST-PROPERTY
   CHUNK-SIZE-PROPERTY
   HTTP:STOP
   HTTP:KILLED-TASKS 0 T=
   HTTP:RUNNING? TFALSE
   IDLE-CASE
   LARGE-BODY-CASES
   HEAD-CAP-CASE
   LONG-RUN-CASE
   SIZE-LINE-CASE
   PIPELINE-CASE
   READ-CASES
   ROUTE-CAP-CASES
   KEEP-ALIVE-TIMEOUT-CASE
   BODY-TIMEOUT-CASES
   POLICY-CASES
   TRANSCRIPT-CASE
   BIG-TREE-CASE
   SELF-LINK-CASE
   TWO-SELF-LINKS-CASE
   LINKED-TREE-CASE
   PARKED-HANDLER-CASE
   SATURATED-STOP-CASE
   IDLE-STOP-CASE
   HALF-SENT-STOP-CASE
   UNSENT-STOP-CASE
   KEPT-SENT-STOP-CASE
   MANY-KEPT-CASE
   KILLS-TOGETHER-CASE
   SLOW-HANDLERS-CASE
   STOP-MANY-CASE
   HELD-WITH-PEERS-CASE
   SENDING-PEER-CASE
   FLOOD-CASE
   PIECES-HOOK-CASE
   PIECES-STOP-CASE
   PIECES-LOG-CASE
   UNREAD-CASE
   SLOW-READER-CASE
   ACCESS-LOG-CASE
   UNOPENED-CASE
   REPLY-LOG-CASE
   ERROR-HOOK-CASE
   STARVED-CONNECTION-CASE
   STARVED-READ-CASE
   REJECTED-LISTEN-CASE
   SETUP-REJECTION-CASE
   BIND-CASES
   UNIX-CASES
   PASSED-CASES
   PIECES-FREE
   TOLD @ VEC:DELETE
   RES @ VEC:DELETE
   ROOT$ FS:REMOVE-TREE ;


T-RESET
LIFECYCLE
FS:CLEANUP-RUN
T-REPORT
s" http-test: ok" type LF emit

;package
