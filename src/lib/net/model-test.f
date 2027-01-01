\ model-test.f - MODEL's HTTP transport, input bounds and journal against one
\ in-process OpenAI- and Ollama-shaped peer on a loopback port. It takes two of
\ MODEL's private words with EXPORT, to look for a key left in them. Its key and
\ settings items live in a store the test binds with SECRET:STORE!, so no item
\ reaches the desktop store. The run's stderr goes to a file in a private temp
\ directory, where cases read MODEL's log lines. The first failed assertion ends
\ the run. A stop case, off Windows, runs a child engine of this file,
\ `-- MODE`, which waits on a call on its main thread until this process sends
\ it SIGTERM.
\ Run: bin/hb --load src/lib/net/model-test.f
require src/lib/aio.f
require src/lib/base64.f
require src/lib/byte-buffer.f
require src/lib/date.f
require src/lib/float32.f
require src/lib/float32-buffer.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fs-mutate.f
require src/lib/heap.f
require src/lib/json.f
require src/lib/memory.f
require src/lib/os-memory.f
require src/lib/reason.f
require src/lib/secret.f
require src/lib/span.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/task.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/test/stderr.f
require src/lib/test/wait.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/net/model.f
require src/lib/net/test-model.f
require src/lib/net/tcp4.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/fd.f
require src/lib/os-file.f
require src/lib/adt/result.f
require src/lib/net/agent.f
require src/lib/process.f
require src/lib/process-argv.f
require src/lib/signal.f
require src/lib/test/stop-child.f

package MODEL-FIXTURE
private
\ The store holds ITEMS items; an empty service marks a free one, since SECRET
\ rejects an empty identifier before calling the store.
8 constant ITEMS
64 constant ID-CAP
4096 constant VALUE-CAP
ITEMS ID-CAP * BUFFER: SERVICES
ITEMS ID-CAP * BUFFER: ACCOUNTS
ITEMS VALUE-CAP * BUFFER: VALUES
ITEMS TYPED-BUFFER SERVICE-US n
ITEMS TYPED-BUFFER ACCOUNT-US n
ITEMS TYPED-BUFFER VALUE-US n
variable READ-FAULT    \ the code each read throws, 0 for none
variable NEXT-FAULT    \ the code the next read alone throws, 0 for none
variable STORE-READS   \ how often the store was read

: SERVICE-AT ( n -- str ) {: i:n :} SERVICES i ID-CAP * + i SERVICE-US @ >str ;
: ACCOUNT-AT ( n -- str ) {: i:n :} ACCOUNTS i ID-CAP * + i ACCOUNT-US @ >str ;
: VALUE-AT ( n -- str ) {: i:n :} VALUES i VALUE-CAP * + i VALUE-US @ >str ;


\ The index of the item filed under service and account, or -1.
: FIND ( str str -- n )
   {: s:str a:str :}
   ITEMS 0 ?do
      i SERVICE-AT s STR:= i ACCOUNT-AT a STR:= and if i unloop exit then
   loop
   -1 ;


: FREE ( -- n )
   ITEMS 0 ?do i SERVICE-US @ 0= if i unloop exit then loop
   -1 ;


: STORE-READ ( str str ^VEC:vector<u8> -- bool )
   {: s:str a:str dest:^ :}
   1 STORE-READS +!
   READ-FAULT @ NEXT-FAULT @ or {: fault:n :}
   0 NEXT-FAULT !
   fault 0<> if fault throw then
   s a FIND {: i:n :}
   i 0< if false exit then
   i VALUE-AT dest VEC:APPEND
   true ;


: STORE-WRITE ( str str str -- )
   {: s:str a:str v:str :}
   s a FIND dup 0< if drop FREE then {: i:n :}
   i 0< s STR:LEN ID-CAP > or a STR:LEN ID-CAP > or v STR:LEN VALUE-CAP > or
   if SECRET:E-CONFIG throw then
   s STR:DATA SERVICES i ID-CAP * + s STR:LEN BYTE-COPY s STR:LEN i SERVICE-US !
   a STR:DATA ACCOUNTS i ID-CAP * + a STR:LEN BYTE-COPY a STR:LEN i ACCOUNT-US !
   v STR:DATA VALUES i VALUE-CAP * + v STR:LEN BYTE-COPY v STR:LEN i VALUE-US ! ;


: STORE-ERASE ( str str -- bool )
   FIND {: i:n :}
   i 0< if false exit then
   0 i SERVICE-US ! true ;

public

: ASSERT ( bool -- ) dup T-ASSERT 0= if T-REPORT then ;
: FAIL ( -- ) false ASSERT ;


\ The value, asserted a JSON object.
: OBJECT ( JSON:value -- JSON:value ) {: v :} v JSON:OBJECT? ASSERT v ;


\ The member of that name, asserted present.
: FOUND ( JSON:value str -- JSON:value )
   {: v key:str :}
   v key JSON:FIND MATCH option
      none OF FAIL v ENDOF
      some OF true ASSERT ENDOF
   ;MATCH ;


: HAS? ( JSON:value str -- bool )
   JSON:FIND MATCH option
      none OF false ENDOF
      some OF {: m :} true ENDOF
   ;MATCH ;


\ The member `key` of the JSON object a u.
: MEMBER ( str str -- JSON:value )
   {: s:str key:str :}
   s JSON:PARSE OBJECT key FOUND ;

\ Each store read throws the code until it is 0 again.
: READ-FAULT! ( n -- ) READ-FAULT ! ;
\ The next store read alone throws the code.
: NEXT-FAULT! ( n -- ) NEXT-FAULT ! ;
: STORE-READS@ ( -- n ) STORE-READS @ ;
: KEY-SERVICE$ ( -- str ) s" habu-test" ;
: KEY-ACCOUNT$ ( -- str ) s" model" ;
: KEY$ ( -- str ) s" local-test-key" ;
: SETTINGS-SERVICE$ ( -- str ) s" habu-test-settings" ;


\ Binds the store for the process and files KEY$ under the key's service and
\ account.
: STORE-INSTALL ( -- )
   [: STORE-READ ;] [: STORE-WRITE ;] [: STORE-ERASE ;] SECRET:STORE!
   KEY-SERVICE$ KEY-ACCOUNT$ KEY$ SECRET:WRITE ;


\ Files model, base-url base and api-key KEY$ under SETTINGS-SERVICE$.
: SETTINGS! ( str str -- )
   {: m:str b:str :}
   SETTINGS-SERVICE$ s" model" m SECRET:WRITE
   SETTINGS-SERVICE$ s" base-url" b SECRET:WRITE
   SETTINGS-SERVICE$ s" api-key" KEY$ SECRET:WRITE ;
;package


package MODEL-PEER
using MODEL-FIXTURE
private
create BASE-URL 64 allot
create OLLAMA-URL 64 allot
variable BASE-URL-U
variable OLLAMA-URL-U
variable CALLS
TYPED-VARIABLE BIG str
\ The last chat, count, compaction or embedding request body, or -1 after one
\ past SENT-CAP.
65536 constant SENT-CAP
create SENT-BODY SENT-CAP allot
variable SENT-U
\ The chat scenario FAIL-NEXT named for the next request, whatever its text,
\ on any route but Ollama's; none while its length is 0.
32 constant FAILURE-CAP
create FAILURE FAILURE-CAP allot
variable FAILURE-U
\ The Retry-After seconds that response names, none while its length is 0.
8 constant RETRY-CAP
create RETRY-AFTER RETRY-CAP allot
variable RETRY-AFTER-U
TASK:SEMAPHORE HELD
\ The handlers share this package's buffers, so one runs at a time
\ (ALONE); the held stream gives its turn up while it waits.
TASK:SEMAPHORE TURN
\ LET-GO lets a gated reply go, and the reply says it has gone.
TASK:SEMAPHORE GO
TASK:SEMAPHORE GONE
\ Each task's event stream and its writer, the stream made on the task's first
\ reply and deleted as it ends: a reply's bytes stay unchanged until its task
\ has sent them, after the turn is given up.
TASK:+USER STREAM-OUT nullable<VEC:vector<u8>>
TASK:+USER STREAM-W JSON:writer
create ECHO 256 allot
variable ECHO-U
variable IMAGES
\ The decoded inputs of one embedding request; the largest is 16384 bytes.
16384 constant RECEIVED-CAP
create RECEIVED RECEIVED-CAP allot
variable RECEIVED-U
\ The body bytes the last stream RAW-HEADED began has sent, chunk framing
\ aside.
variable RAW-SENT
\ How many inputs that request held.
variable RECEIVED-N
\ Three mebibytes of content: a reply grows with its data, whatever its size.
$300000 constant BIG-U
: BIG$ ( -- str ) BIG @ ;
\ Content of more than one 16 KiB read, all of which CURL holds once the
\ stream ends; its journal record, which holds it twice, fits CAPTURE-PUT's.
20000 constant MULTI-U
create MULTI MULTI-U allot
: MULTI$ ( -- str ) MULTI MULTI-U >str ;
: ECHO$ ( -- str ) ECHO ECHO-U @ >str ;
: RECEIVED$ ( -- str ) RECEIVED RECEIVED-U @ >str ;


: TAKE ( TASK:sem -- )
   {: s:TASK:sem :}
   [: s TASK:TRY-WAIT-SEM ;] TEST-WAIT:POLL ;


: AUTHORIZED? ( HTTP:request -- bool )
   s" Authorization" HTTP:HEADER-OF$ if
      {: key:str :}
      key s" Bearer local-test-key" STR:= key s" Bearer local-other-key" STR:= or
   else drop false then ;


\ Appends text to a buffer of cap bytes whose length is in the cell.
: APPEND ( str ^u8 n ^n -- )
   {: s:str buf:^ cap:n len:^ :}
   s buf len @ + cap len @ - SPAN:MAKE SPAN:COPY
   s STR:LEN len +! ;

: ECHO+ ( str -- )
   {: s:str :}
   ECHO-U @ s STR:LEN + 256 <= ASSERT
   s ECHO 256 ECHO-U APPEND ;


\ The value of the request body's member `key`.
: BODY-MEMBER ( HTTP:request str -- JSON:value )
   {: r:HTTP:request key:str :}
   r HTTP:BODY$ key MEMBER ;


\ Whether a request body names a service tier.
: TIERED? ( HTTP:request -- bool )
   HTTP:BODY$ JSON:PARSE OBJECT s" service_tier" HAS? ;


\ An array's first element; an empty array fails.
: FIRST ( JSON:value -- JSON:value )
   {: v :}
   v s" /0" JSON:AT MATCH option
      none OF FAIL v ENDOF
      some OF ENDOF
   ;MATCH ;


\ Whether an input element is a developer message.
: DEVELOPER? ( JSON:value -- bool )
   OBJECT s" role" JSON:FIND MATCH option
      none OF false ENDOF
      some OF s" developer" JSON:STRING= ENDOF
   ;MATCH ;


\ The input's user message: its first element, or the one after a leading
\ developer message.
: USER-MESSAGE ( JSON:value -- JSON:value )
   {: v :}
   v FIRST DEVELOPER? 0= if v FIRST exit then
   v s" /1" JSON:AT MATCH option
      none OF FAIL v ENDOF
      some OF ENDOF
   ;MATCH ;


\ The content array of a chat request's user input.
: CONTENT ( HTTP:request -- JSON:value )
   s" input" BODY-MEMBER USER-MESSAGE OBJECT s" content" FOUND ;


\ The text of a chat request's first part, escapes as written.
: FIRST-TEXT ( HTTP:request -- str )
   CONTENT FIRST OBJECT s" text" FOUND
   JSON:TEXT$ {: a:str :} a STR:DATA 1+ a STR:LEN 2 - >str ;


: INPUT-LINE ( JSON:value -- )
   {: s :}
   s JSON:STRING? ASSERT
   1 RECEIVED-N +!
   RECEIVED-U @ 0<> if
      RECEIVED-U @ RECEIVED-CAP < ASSERT
      10 RECEIVED RECEIVED-U @ + c! 1 RECEIVED-U +!
   then
   s [: RECEIVED RECEIVED-CAP RECEIVED-U APPEND ;] JSON:WITH-STRING ;


\ Decodes an embedding request's input array into RECEIVED, one input per line
\ in request order.
: INPUT-LINES ( HTTP:request -- )
   0 RECEIVED-U !
   0 RECEIVED-N !
   s" input" BODY-MEMBER {: v :}
   v JSON:ARRAY? ASSERT
   v [: INPUT-LINE ;] JSON:EACH ;


\ Echoes the decoded url of the content part when its type is input_image.
: PART+ ( JSON:value -- )
   {: p :}
   p OBJECT s" type" FOUND s" input_image" JSON:STRING= 0= if exit then
   p OBJECT s" image_url" FOUND {: url :}
   IMAGES @ 0<> if s" ," ECHO+ then
   S\" \q" ECHO+
   url [: ECHO 256 ECHO-U APPEND ;] JSON:WITH-STRING
   S\" \q" ECHO+
   1 IMAGES +! ;


\ The content {"images":[...]} echoing the request's image URLs in order.
: IMAGE-ECHO ( HTTP:request -- )
   0 ECHO-U ! 0 IMAGES !
   S\" {\qimages\q:[" ECHO+
   CONTENT [: OBJECT PART+ ;] JSON:EACH
   s" ]}" ECHO+ ;


\ The reply of a response still queued or running, or ended with no output.
: PENDING ( ^JSON:writer str str -- ^JSON:writer )
   {: id:str status:str :}
   s" {" JSON:WRITE-RAW
   s" id" id JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" status" status JSON:WRITE-FIELD-S
   S\" ,\qoutput\q:[]}" JSON:WRITE-RAW ;


\ Opens the data of an event of the type numbered n, after its type and number.
: EVENT-OPEN ( ^JSON:writer str n -- ^JSON:writer )
   {: type:str seq:n :}
   s" event: " JSON:WRITE-RAW type JSON:WRITE-RAW
   S\" \ndata: {" JSON:WRITE-RAW
   s" type" type JSON:WRITE-FIELD-S
   S\" ,\qsequence_number\q:" JSON:WRITE-RAW seq JSON:WRITE-U ;


: EVENT-CLOSE ( ^JSON:writer -- ^JSON:writer )
   S\" }\n\n" JSON:WRITE-RAW ;


\ EVENT-OPEN for an event that carries a response, which comes next.
: RESPONSE-OPEN ( ^JSON:writer str n -- ^JSON:writer )
   EVENT-OPEN S\" ,\qresponse\q:" JSON:WRITE-RAW ;


\ The created event of the response with the id.
: CREATED ( ^JSON:writer str -- ^JSON:writer )
   {: id:str :}
   s" response.created" 0 RESPONSE-OPEN id s" queued" PENDING EVENT-CLOSE ;


: GOING ( ^JSON:writer str -- ^JSON:writer )
   {: id:str :}
   s" response.in_progress" 1 RESPONSE-OPEN id s" in_progress" PENDING EVENT-CLOSE ;


\ The created and in_progress events of the response with the id.
: OPENING ( ^JSON:writer str -- ^JSON:writer )
   {: id:str :}
   id CREATED id GOING ;


\ OPENING, a delta numbered LAST-SEQ, then a keepalive.
2 constant LAST-SEQ
: PRELUDE ( ^JSON:writer str -- ^JSON:writer )
   OPENING
   s" response.output_text.delta" LAST-SEQ EVENT-OPEN
   S\" ,\qdelta\q:\q{\\\qans\q" JSON:WRITE-RAW EVENT-CLOSE
   s" keepalive" 9 EVENT-OPEN EVENT-CLOSE ;


: STREAM-GONE ( -- )
   STREAM-OUT @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE STREAM-OUT ! ;

: STREAM ( -- ^VEC:vector<u8> )
   STREAM-OUT @ MATCH nullable
      none OF
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME STREAM-OUT !
         [: STREAM-GONE ;] TASK:SELF TASK:AT-EXIT
      ENDOF
      some OF ENDOF
   ;MATCH ;

: STREAM-OPEN ( -- ^JSON:writer ) STREAM-W STREAM JSON:OPEN ;
: STREAM$ ( -- str ) STREAM VEC:BYTES ;


\ Answers with the written events as the whole body.
: STREAM! ( HTTP:response ^JSON:writer -- )
   JSON:CLOSE {: response:HTTP:response :}
   response s" Content-Type" s" text/event-stream" HTTP:HEADER!
   response STREAM$ HTTP:BODY! ;


\ A stream of resp_1 that ends with the terminal event of the type carrying
\ the response the body writes.
: STREAMED ( HTTP:response [ ^JSON:writer -- ^JSON:writer ] str -- )
   {: response:HTTP:response body type:str :}
   STREAM-OPEN s" resp_1" PRELUDE
   type LAST-SEQ 1+ RESPONSE-OPEN body execute EVENT-CLOSE
   response swap STREAM! ;


: RAW-WRITE ( TCP4:connection str -- )
   TCP4:WRITE
   MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N drop FAIL ENDOF
   ;MATCH ;


: CHUNK-SEND ( TCP4:connection -- )
   {: conn:TCP4:connection :}
   STREAM$ {: a:str :}
   SB-RESET a STR:LEN FMT:SB-HEX S\" \r\n" SB-APPEND
   conn SB$ RAW-WRITE
   conn a RAW-WRITE
   a STR:LEN RAW-SENT atomic-add drop
   conn S\" \r\n" RAW-WRITE ;


\ Takes the request's connection over, sends a chunked event-stream head with
\ the CRLF-ended header lines, then the written events as one chunk, left open.
: RAW-HEADED ( HTTP:request ^JSON:writer str -- TCP4:connection )
   {: lines:str :}
   JSON:CLOSE
   HTTP:TAKE-OVER drop {: conn:TCP4:connection :}
   0 RAW-SENT atomic!
   conn S\" HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n" RAW-WRITE
   lines STR:LEN 0<> if conn lines RAW-WRITE then
   conn S\" \r\n" RAW-WRITE
   conn CHUNK-SEND
   conn ;

: RAW-STREAM ( HTTP:request ^JSON:writer -- TCP4:connection )
   s" " RAW-HEADED ;


: RAW-CLOSE ( TCP4:connection -- )
   TCP4:CLOSE
   MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N drop FAIL ENDOF
   ;MATCH ;


\ Sends the written events as the next chunk of a stream RAW-HEADED began.
: RAW-CHUNK ( TCP4:connection ^JSON:writer -- ) JSON:CLOSE CHUNK-SEND ;


$20 constant EPIPE
: ECONNRESET ( -- n ) HB-TARGET-MACOS? if 54 else $68 then ;

\ The client settles at the terminal event and may hang up before this chunk.
: END-WRITE ( TCP4:connection -- )
   S\" 0\r\n\r\n" TCP4:WRITE
   MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N dup EPIPE = swap ECONNRESET = or 0= if FAIL then ENDOF
   ;MATCH ;


\ Ends a stream RAW-HEADED began with its last chunk, and closes it.
: RAW-END ( TCP4:connection -- ) dup END-WRITE RAW-CLOSE ;


50 constant PARTS-GAP-MS
: PARTS-GAP ( -- ) PARTS-GAP-MS >MS TASK:SLEEP ;


\ Waits, with the turn given up, for the client to close the connection, then
\ closes it.
: AWAIT-CLOSE ( TCP4:connection -- )
   {: conn:TCP4:connection :}
   TURN TASK:SIGNAL-SEM
   conn [: TCP4:CONNECTION-FD AIO:READABLE TIME:FOREVER AIO:WAIT-READY ;]
   [: TURN TASK:WAIT-SEM ;] finally
   MATCH AIO:readiness
      ready OF drop ENDOF
      timed-out OF FAIL ENDOF
      rejected OF drop FAIL ENDOF
   ;MATCH
   conn RAW-CLOSE ;

\ Signals HELD and keeps the connection open until the client closes it,
\ with the turn given up.
: HOLD-OPEN ( TCP4:connection -- )
   HELD TASK:SIGNAL-SEM AWAIT-CLOSE ;


\ Signals HELD and waits, with the turn given up, until LET-GO.
: GATE ( -- )
   HELD TASK:SIGNAL-SEM
   TURN TASK:SIGNAL-SEM
   [: GO TAKE GONE TASK:SIGNAL-SEM ;] [: TURN TASK:WAIT-SEM ;] finally ;


\ A reply's usage member, its fixed counts, after a member before it.
: FIXED-USAGE$ ( -- str )
   S\" ,\qusage\q:{\qinput_tokens\q:11,\qinput_tokens_details\q:{\qcached_tokens\q:4,\qcache_write_tokens\q:3,\qcache_write_tokens_details\q:{\qttl_30m_tokens\q:1,\qttl_12h_tokens\q:2}},\qoutput_tokens\q:6,\qoutput_tokens_details\q:{\qreasoning_tokens\q:2},\qtotal_tokens\q:17}" ;
: FIXED-USAGE ( ^JSON:writer -- ^JSON:writer ) FIXED-USAGE$ JSON:WRITE-RAW ;


\ A reply object's members through its first output item, a reasoning item.
: REPLY-HEAD ( ^JSON:writer str -- ^JSON:writer )
   {: status:str :}
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q," JSON:WRITE-RAW
   s" status" status JSON:WRITE-FIELD-S
   S\" ,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]}" JSON:WRITE-RAW ;


\ A completed reply whose message holds the text, the type of the message and
\ of its part after their other members, and the fixed usage.
: COMPLETED ( ^JSON:writer str -- ^JSON:writer )
   {: content:str :}
   s" completed" REPLY-HEAD
   S\" ,{\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{" JSON:WRITE-RAW
   s" text" content JSON:WRITE-FIELD-S
   S\" ,\qtype\q:\qoutput_text\q,\qannotations\q:[]}],\qtype\q:\qmessage\q}],\qincomplete_details\q:null,\qerror\q:null" JSON:WRITE-RAW
   FIXED-USAGE s" }" JSON:WRITE-RAW ;


: INCOMPLETE ( ^JSON:writer str -- ^JSON:writer )
   {: reason:str :}
   s" incomplete" REPLY-HEAD
   S\" ],\qincomplete_details\q:{" JSON:WRITE-RAW
   s" reason" reason JSON:WRITE-FIELD-S
   S\" },\qerror\q:null}" JSON:WRITE-RAW ;


: FAILED ( ^JSON:writer str str -- ^JSON:writer )
   {: code:str message:str :}
   s" failed" REPLY-HEAD
   S\" ],\qincomplete_details\q:null,\qerror\q:{" JSON:WRITE-RAW
   s" code" code JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" message" message JSON:WRITE-FIELD-S
   S\" }}" JSON:WRITE-RAW ;


\ A JSON object whose one string fills the n bytes at the address.
: PAD-FILL ( ^u8 n -- )
   {: a:^ u:n :}
   u 0 ?do [char] x a i + c! loop
   S\" {\qpad\q:\q" a u SPAN:MAKE SPAN:COPY
   S\" \q}" a u + 2 - 2 SPAN:MAKE SPAN:COPY ;


\ A 40-byte reason; the call names a reason of any length whole.
: LONG-FINISH$ ( -- str ) s" finish-reason-forty-bytes-long-for-tests" ;


: CHAT-RESPONSE ( ^JSON:writer -- ^JSON:writer )
   S\" {\qanswer\q:true}" COMPLETED ;


\ A completed reply's members through its output, whose message, type first,
\ holds {"answer":true}.
: TRUE-HEAD ( ^JSON:writer -- ^JSON:writer )
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qcompleted\q,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]},{\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\q{\\\qanswer\\\q:true}\q,\qannotations\q:[]}]}]" JSON:WRITE-RAW ;


: USAGE-RESPONSE ( ^JSON:writer -- ^JSON:writer )
   TRUE-HEAD FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A completed reply that holds {"answer":true} and a usage object with no
\ counts.
: EMPTY-USAGE-RESPONSE ( ^JSON:writer -- ^JSON:writer )
   TRUE-HEAD S\" ,\qusage\q:{}}" JSON:WRITE-RAW ;


\ A completed reply whose usage counts cached tokens but no cache writes.
: UNWRITTEN-RESPONSE ( ^JSON:writer -- ^JSON:writer )
   TRUE-HEAD
   S\" ,\qusage\q:{\qinput_tokens\q:11,\qinput_tokens_details\q:{\qcached_tokens\q:4},\qoutput_tokens\q:6,\qoutput_tokens_details\q:{\qreasoning_tokens\q:2},\qtotal_tokens\q:17}}" JSON:WRITE-RAW ;


\ A failed reply naming flex_unavailable whose response object carries usage
\ and the flex tier, which the call reads before the failure.
: FLEX-FAILED ( ^JSON:writer -- ^JSON:writer )
   s" failed" REPLY-HEAD
   S\" ],\qincomplete_details\q:null,\qerror\q:{\qcode\q:\qflex_unavailable\q,\qmessage\q:\qFlex processing is temporarily unavailable.\q}" JSON:WRITE-RAW
   FIXED-USAGE S\" ,\qservice_tier\q:\qflex\q}" JSON:WRITE-RAW ;


\ An incomplete reply cut at the output limit whose response object carries
\ usage, which the call reads before the cut.
: INCOMPLETE-USAGE ( ^JSON:writer -- ^JSON:writer )
   s" incomplete" REPLY-HEAD
   S\" ],\qincomplete_details\q:{\qreason\q:\qmax_output_tokens\q},\qerror\q:null" JSON:WRITE-RAW
   FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A response whose service_tier member is the JSON value text, naming the
\ model that served it and when it was created, with the fixed usage.
: TIERED-RESPONSE ( ^JSON:writer str -- ^JSON:writer )
   {: tier:str :}
   TRUE-HEAD
   S\" ,\qmodel\q:\qtest-generation-1127\q,\qcreated_at\q:1764201600" JSON:WRITE-RAW
   S\" ,\qservice_tier\q:" JSON:WRITE-RAW
   tier JSON:WRITE-RAW
   FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A reply cut at the output limit, its message holding the text streamed
\ before the cut.
: CUT$ ( -- str )
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qincomplete\q,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]},{\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qstatus\q:\qincomplete\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\q{\\\qans\q,\qannotations\q:[]}]}],\qincomplete_details\q:{\qreason\q:\qmax_output_tokens\q},\qerror\q:null}" ;


\ A completed reply whose message part is a refusal.
: REFUSAL$ ( -- str )
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qcompleted\q,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]},{\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qrefusal\q,\qrefusal\q:\qcannot comply\q}]}],\qincomplete_details\q:null,\qerror\q:null}" ;


\ A completed reply that holds {"answer":true} and no usage.
: NO-USAGE$ ( -- str )
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qcompleted\q,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]},{\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\q{\\\qanswer\\\q:true}\q,\qannotations\q:[]}]}],\qincomplete_details\q:null,\qerror\q:null}" ;


\ A completed reply whose content is not JSON.
: BAD-CONTENT$ ( -- str )
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qcompleted\q,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]},{\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\qnot JSON\q,\qannotations\q:[]}]}],\qincomplete_details\q:null,\qerror\q:null}" ;


\ A completed reply's members after its output, the fixed usage among them.
: REPLY-TAIL ( ^JSON:writer -- ^JSON:writer )
   S\" ],\qincomplete_details\q:null,\qerror\q:null" JSON:WRITE-RAW
   FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ Tool reply output items: reasoning with encrypted content, a function call,
\ a plain message, a refusal message and an item of a type no tools call reads.
: REASONING$ ( -- str )
   S\" {\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[],\qencrypted_content\q:\qgAAAAB\q}" ;
: FUNCTION-CALL$ ( -- str )
   S\" {\qtype\q:\qfunction_call\q,\qid\q:\qfc_1\q,\qcall_id\q:\qcall_1\q,\qname\q:\qlookup\q,\qarguments\q:\q{\\\qq\\\q:\\\qx\\\q}\q,\qstatus\q:\qcompleted\q}" ;
: TEXT-ITEM$ ( -- str )
   S\" {\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\q{\\\qanswer\\\q:true}\q,\qannotations\q:[]}]}" ;
: REFUSAL-ITEM$ ( -- str )
   S\" {\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qrefusal\q,\qrefusal\q:\qcannot comply\q}]}" ;
: OTHER-ITEM$ ( -- str )
   S\" {\qtype\q:\qweb_search_call\q,\qid\q:\qws_1\q,\qstatus\q:\qcompleted\q}" ;
\ The compaction item a chat request's own compaction opens its output with.
: COMPACTED$ ( -- str )
   S\" {\qtype\q:\qcompaction\q,\qid\q:\qcmp_1\q,\qencrypted_content\q:\qgAAAAC\q}" ;
\ Two web search calls with the sources they consulted, the second repeating
\ one of the first's and the first naming one by no URL.
: SEARCH-1$ ( -- str )
   S\" {\qtype\q:\qweb_search_call\q,\qid\q:\qws_1\q,\qstatus\q:\qcompleted\q,\qaction\q:{\qtype\q:\qsearch\q,\qquery\q:\qbeds\q,\qsources\q:[{\qtype\q:\qurl\q,\qurl\q:\qhttps://a.example/1\q},{\qtype\q:\qapi\q,\qname\q:\qoai-weather\q},{\qtype\q:\qurl\q,\qurl\q:\qhttps://b.example/2\q}]}}" ;
: SEARCH-2$ ( -- str )
   S\" {\qtype\q:\qweb_search_call\q,\qid\q:\qws_2\q,\qstatus\q:\qcompleted\q,\qaction\q:{\qtype\q:\qsearch\q,\qquery\q:\qbed maker\q,\qsources\q:[{\qtype\q:\qurl\q,\qurl\q:\qhttps://b.example/2\q},{\qtype\q:\qurl\q,\qurl\q:\qhttps://c.example/3\q}]}}" ;
\ A web search call that opened a page, naming it by its action's URL.
: SEARCH-3$ ( -- str )
   S\" {\qtype\q:\qweb_search_call\q,\qid\q:\qws_3\q,\qstatus\q:\qcompleted\q,\qaction\q:{\qtype\q:\qopen_page\q,\qurl\q:\qhttps://d.example/4\q}}" ;


\ A completed reply's members through its first output item, REASONING$.
: TOOL-HEAD ( ^JSON:writer -- ^JSON:writer )
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qcompleted\q,\qoutput\q:[" JSON:WRITE-RAW
   REASONING$ JSON:WRITE-RAW ;
: NEXT-ITEM ( ^JSON:writer str -- ^JSON:writer )
   {: a:str :}
   s" ," JSON:WRITE-RAW a JSON:WRITE-RAW ;


\ A message whose output_text holds the content and whose phase member, after
\ its content as the provider sends it, is the JSON value text.
: PHASED ( ^JSON:writer str str -- ^JSON:writer )
   {: content:str phase:str :}
   S\" ,{\qid\q:\qmsg_1\q,\qtype\q:\qmessage\q,\qstatus\q:\qcompleted\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qannotations\q:[]," JSON:WRITE-RAW
   s" text" content JSON:WRITE-FIELD-S
   S\" }],\qrole\q:\qassistant\q,\qphase\q:" JSON:WRITE-RAW
   phase JSON:WRITE-RAW
   s" }" JSON:WRITE-RAW ;


\ A progress note, a JSON object so that only its phase keeps it from being the
\ content, and the answer {"answer":true}.
: NOTE-MESSAGE ( ^JSON:writer -- ^JSON:writer )
   S\" {\qnote\q:\qI'll check the knowledge base.\q}" S\" \qcommentary\q" PHASED ;
: ANSWER-MESSAGE ( ^JSON:writer -- ^JSON:writer )
   S\" {\qanswer\q:true}" S\" \qfinal_answer\q" PHASED ;


\ A completed reply whose one message holds {"answer":true} under the phase,
\ a JSON value text.
: ONE-PHASE ( ^JSON:writer str -- ^JSON:writer )
   {: phase:str :}
   s" completed" REPLY-HEAD
   S\" {\qanswer\q:true}" phase PHASED
   REPLY-TAIL ;


: COMPLETED$ ( -- str ) s" response.completed" ;
: INCOMPLETE$ ( -- str ) s" response.incomplete" ;
: FAILED$ ( -- str ) s" response.failed" ;


\ An output_item.added event numbered n for the item, a JSON object text.
: ITEM-ADDED ( ^JSON:writer str n -- ^JSON:writer )
   {: item:str seq:n :}
   s" response.output_item.added" seq EVENT-OPEN
   S\" ,\qitem\q:" JSON:WRITE-RAW item JSON:WRITE-RAW EVENT-CLOSE ;


\ STREAMED for CUT$, adding a reasoning item and a commentary message before
\ the terminal event.
: CUT-STREAMED ( HTTP:response -- )
   {: response:HTTP:response :}
   STREAM-OPEN s" resp_1" PRELUDE
   S\" {\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]}"
   LAST-SEQ 1+ ITEM-ADDED
   S\" {\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qstatus\q:\qin_progress\q,\qrole\q:\qassistant\q,\qphase\q:\qcommentary\q,\qcontent\q:[]}"
   LAST-SEQ 2 + ITEM-ADDED
   INCOMPLETE$ LAST-SEQ 3 + RESPONSE-OPEN CUT$ JSON:WRITE-RAW EVENT-CLOSE
   response swap STREAM! ;


\ Answers a completed reply whose output is COMPACTED$, then the item.
: COMPACTED-OUTPUT! ( HTTP:response str -- )
   {: response:HTTP:response item:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: s" [" v VEC:APPEND COMPACTED$ v VEC:APPEND s" ," v VEC:APPEND
      item v VEC:APPEND s" ]" v VEC:APPEND
      response v VEC:BYTES TEST-MODEL:OUTPUT! ;]
   [: v VEC:DELETE ;] finally ;


\ Answers a tool scenario by its name, or answers false.
: TOOL-REPLY? ( HTTP:response str -- bool )
   {: response:HTTP:response s:str :}
   s s" compact-call" STR:= if
      response FUNCTION-CALL$ COMPACTED-OUTPUT! true exit
   then
   s s" compact-answer" STR:= if
      response TEXT-ITEM$ COMPACTED-OUTPUT! true exit
   then
   s s" tool-call" STR:= if
      response [: TOOL-HEAD FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;] COMPLETED$ STREAMED
      true exit
   then
   s s" tool-message" STR:= if
      response [: TOOL-HEAD TEXT-ITEM$ NEXT-ITEM FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   s s" tool-commentary" STR:= if
      response [: TOOL-HEAD NOTE-MESSAGE FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   s s" tool-only-commentary" STR:= if
      response [: TOOL-HEAD NOTE-MESSAGE REPLY-TAIL ;] COMPLETED$ STREAMED true exit
   then
   s s" tool-only-answer" STR:= if
      response [: TOOL-HEAD ANSWER-MESSAGE REPLY-TAIL ;] COMPLETED$ STREAMED true exit
   then
   s s" tool-only-refusal" STR:= if
      response [: TOOL-HEAD REFUSAL-ITEM$ NEXT-ITEM REPLY-TAIL ;] COMPLETED$ STREAMED true exit
   then
   s s" tool-answer" STR:= if
      response [: TOOL-HEAD ANSWER-MESSAGE FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   s s" tool-none" STR:= if
      response [: TOOL-HEAD REPLY-TAIL ;] COMPLETED$ STREAMED true exit
   then
   s s" tool-two" STR:= if
      response [: TOOL-HEAD FUNCTION-CALL$ NEXT-ITEM FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   s s" tool-refusal" STR:= if
      response [: TOOL-HEAD REFUSAL-ITEM$ NEXT-ITEM FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   s s" tool-other" STR:= if
      response [: TOOL-HEAD OTHER-ITEM$ NEXT-ITEM FUNCTION-CALL$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   s s" web-search" STR:= if
      response [: TOOL-HEAD SEARCH-1$ NEXT-ITEM SEARCH-2$ NEXT-ITEM SEARCH-3$ NEXT-ITEM TEXT-ITEM$ NEXT-ITEM REPLY-TAIL ;]
      COMPLETED$ STREAMED true exit
   then
   false ;


\ A 200 reply that is JSON, not an event stream.
: PLAIN$ ( -- str )
   S\" {\qid\q:\qresp_1\q,\qstatus\q:\qcompleted\q,\qoutput\q:[]}" ;
\ Event data the call cannot read: a type that is not a string, and a response
\ with no id.
: BAD-TYPE$ ( -- str ) S\" {\qtype\q:5,\qsequence_number\q:2}" ;
: NO-ID$ ( -- str )
   S\" {\qtype\q:\qresponse.created\q,\qsequence_number\q:0,\qresponse\q:{\qstatus\q:\qqueued\q,\qoutput\q:[]}}" ;
\ An error event's data with its code and message at its top, and under error.
: FLAT-ERROR$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qcode\q:\qserver_error\q,\qmessage\q:\qThe server had an error.\q,\qparam\q:null}" ;
: NESTED-ERROR$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qerror\q:{\qtype\q:\qserver_error\q,\qcode\q:\qserver_error\q,\qmessage\q:\qThe server had an error.\q,\qparam\q:null}}" ;
\ An error event whose error names no code, its code null at its top, and
\ absent under error.
: NULL-CODE$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qcode\q:null,\qmessage\q:\qUnable to verify model access right now. Please retry.\q,\qparam\q:null}" ;
: NO-CODE$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qerror\q:{\qtype\q:\qserver_error\q,\qmessage\q:\qUnable to verify model access right now. Please retry.\q,\qparam\q:null}}" ;
\ OpenAI's error event when the account's credits are spent, as it was sent.
: SPENT$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qerror\q:{\qmessage\q:\qYou have no credits remaining. Add credits to continue using the API at https://platform.openai.com/settings/organization/billing/.\q,\qtype\q:\qinsufficient_quota\q,\qparam\q:null,\qcode\q:\qcredit_balance_exhausted\q}}" ;
\ OpenAI's words for a key it rejects, the key masked, and an error event that
\ names one.
: BAD-KEY-TEXT$ ( -- str )
   s" Incorrect API key provided: rej****************************key. You can find your API key at https://platform.openai.com/account/api-keys." ;
: BAD-KEY$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qerror\q:{\qmessage\q:\qIncorrect API key provided: rej****************************key. You can find your API key at https://platform.openai.com/account/api-keys.\q,\qtype\q:\qinvalid_request_error\q,\qparam\q:null,\qcode\q:\qinvalid_api_key\q}}" ;
\ An error event that names a rate limit.
: RATE-LIMITED$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qsequence_number\q:2,\qerror\q:{\qtype\q:\qtokens\q,\qcode\q:\qrate_limit_exceeded\q,\qmessage\q:\qRate limit reached.\q,\qparam\q:null}}" ;
\ OpenAI's error event when its servers are overloaded.
: OVERLOADED$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qerror\q:{\qtype\q:\qservice_unavailable_error\q,\qcode\q:\qserver_is_overloaded\q,\qheaders\q:{\qx-retry-metadata\q:\qNO_MORE_RETRY\q,\qretry-after\q:\q6\q,\qretry-after-ms\q:\q6000\q},\qmessage\q:\qOur servers are currently overloaded. Please try again later.\q,\qparam\q:null},\qsequence_number\q:2}" ;
\ A server_is_overloaded event whose retry-after is a number.
: NUMBER-WAIT$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qerror\q:{\qtype\q:\qservice_unavailable_error\q,\qcode\q:\qserver_is_overloaded\q,\qheaders\q:{\qretry-after\q:6},\qmessage\q:\qoverloaded\q,\qparam\q:null},\qsequence_number\q:2}" ;
\ OpenAI's error event when the flex tier has no room for the request.
: FLEX-OUT$ ( -- str )
   S\" {\qtype\q:\qerror\q,\qerror\q:{\qtype\q:\qresource_unavailable\q,\qcode\q:\qflex_unavailable\q,\qheaders\q:{\qretry-after\q:\q300\q,\qretry-after-ms\q:\q300000\q,\qx-retry-metadata\q:\qNO_MORE_RETRY\q},\qmessage\q:\qFlex processing is temporarily unavailable. Please try again later or use standard processing.\q,\qparam\q:null},\qsequence_number\q:2}" ;
\ resp_1's created event, then an event whose data is not UTF-8. MODEL-TEST
\ writes the line logging it.
: BAD-UTF8$ ( -- str )
   S\" event: response.created\ndata: {\qtype\q:\qresponse.created\q,\qsequence_number\q:0,\qresponse\q:{\qid\q:\qresp_1\q,\qstatus\q:\qqueued\q,\qoutput\q:[]}}\n\ndata: \xff\n\n" ;


\ A stream whose last event's data is the text, after resp_1's opening events
\ when asked.
: BAD-STREAM ( HTTP:response str bool -- )
   {: response:HTTP:response s:str opened:bool :}
   STREAM-OPEN
   opened if s" resp_1" OPENING then
   s" data: " JSON:WRITE-RAW s JSON:WRITE-RAW S\" \n\n" JSON:WRITE-RAW
   response swap STREAM! ;


\ OpenAI's rejection of a chat or count request over the model's context.
: TOO-LARGE ( HTTP:response -- )
   {: response:HTTP:response :}
   response 400 HTTP:STATUS!
   response [: S\" {\qerror\q:{\qmessage\q:\qYour input exceeds the context window of this model.\q,\qtype\q:\qinvalid_request_error\q,\qparam\q:\qinput\q,\qcode\q:\qcontext_length_exceeded\q}}" JSON:WRITE-RAW ;] HTTP:JSON! ;


\ The rate-limit headers of a window of 500 requests and the tokens: their
\ limit, what is left and the reset.
: TOKEN-WINDOW! ( HTTP:response str str str -- )
   {: answer:HTTP:response limit:str left:str reset:str :}
   answer s" requests" s" 500" s" 499" s" 120ms" TEST-MODEL:RATE-LIMIT!
   answer s" tokens" limit left reset TEST-MODEL:RATE-LIMIT! ;

: WINDOW! ( HTTP:response str -- ) s" 29000" s" 6m0s" TOKEN-WINDOW! ;


\ The tokens meter head-gate's head reports.
: HEAD-GATE$ ( -- str )
   S\" x-ratelimit-limit-tokens: 3000\r\nx-ratelimit-remaining-tokens: 1500\r\nx-ratelimit-reset-tokens: 6m0s\r\n" ;


\ Writes the window the scenario names and answers whether it names one:
\ empty refills in 1 s, dry in DRY-MS, full has its whole limit left; pair has
\ room for a send of 1000, and for a second only once the first gives its own
\ back, however long that takes, as both pass its limit.
: WINDOW-HEADERS? ( HTTP:response str -- bool )
   {: answer:HTTP:response t:str :}
   t s" window-first" STR:= t s" window-same" STR:= or if
      answer s" 30000" WINDOW! true exit
   then
   t s" window-new" STR:= if
      answer s" 40000" WINDOW!
      answer s" project-tokens" s" 1000000" s" 999000" s" 1.5s"
      TEST-MODEL:RATE-LIMIT! true exit
   then
   t s" window-empty" STR:= if
      answer s" 1000" s" 0" s" 1s" TOKEN-WINDOW! true exit
   then
   t s" window-dry" STR:= if
      answer s" 1000" s" 0" s" 6m0s" TOKEN-WINDOW! true exit
   then
   t s" window-full" STR:= if
      answer s" 1000" s" 1000" s" 0s" TOKEN-WINDOW! true exit
   then
   t s" window-pair" STR:= if
      answer s" 1900" s" 1500" s" 6m0s" TOKEN-WINDOW! true exit
   then
   false ;

\ A valid reply that reports its window; a window scenario's name says how.
: WINDOW-REPLY? ( HTTP:response str -- bool )
   {: answer:HTTP:response t:str :}
   answer t WINDOW-HEADERS? 0= if false exit then
   answer [: CHAT-RESPONSE ;] COMPLETED$ STREAMED true ;


\ Responds as the scenario the text names, a chat request's first text.
: REPLY ( HTTP:request HTTP:response str -- )
   {: r:HTTP:request response:HTTP:response t:str :}
   response t TOOL-REPLY? if exit then
   response t WINDOW-REPLY? if exit then
   t s" image" STR:= if
      r IMAGE-ECHO
      response [: ECHO$ COMPLETED ;] COMPLETED$ STREAMED exit
   then
   t s" refusal" STR:= if response [: REFUSAL$ JSON:WRITE-RAW ;] COMPLETED$ STREAMED exit then
   t s" usage" STR:= if response [: USAGE-RESPONSE ;] COMPLETED$ STREAMED exit then
   t s" unwritten" STR:= if response [: UNWRITTEN-RESPONSE ;] COMPLETED$ STREAMED exit then
   t s" tiered" STR:= if response [: S\" \qflex\q" TIERED-RESPONSE ;] COMPLETED$ STREAMED exit then
   t s" tier-null" STR:= if response [: s" null" TIERED-RESPONSE ;] COMPLETED$ STREAMED exit then
   t s" tier-number" STR:= if response [: s" 7" TIERED-RESPONSE ;] COMPLETED$ STREAMED exit then
   t s" tier-empty" STR:= if response [: S\" \q\q" TIERED-RESPONSE ;] COMPLETED$ STREAMED exit then
   t s" length" STR:= if response CUT-STREAMED exit then
   t s" filtered" STR:= if
      response [: s" content_filter" INCOMPLETE ;] INCOMPLETE$ STREAMED
      exit
   then
   t s" long-finish" STR:= if
      response [: LONG-FINISH$ INCOMPLETE ;] INCOMPLETE$ STREAMED
      exit
   then
   t s" incomplete-usage" STR:= if
      response [: INCOMPLETE-USAGE ;] INCOMPLETE$ STREAMED exit
   then
   t s" bad-content" STR:= if
      response [: BAD-CONTENT$ JSON:WRITE-RAW ;] COMPLETED$ STREAMED exit
   then
   t s" no-usage" STR:= if
      response [: NO-USAGE$ JSON:WRITE-RAW ;] COMPLETED$ STREAMED exit
   then
   t s" empty-usage" STR:= if
      response [: EMPTY-USAGE-RESPONSE ;] COMPLETED$ STREAMED exit
   then
   t s" note-first" STR:= if
      response [: s" completed" REPLY-HEAD NOTE-MESSAGE ANSWER-MESSAGE REPLY-TAIL ;]
      COMPLETED$ STREAMED exit
   then
   t s" note-last" STR:= if
      response [: s" completed" REPLY-HEAD ANSWER-MESSAGE NOTE-MESSAGE REPLY-TAIL ;]
      COMPLETED$ STREAMED exit
   then
   t s" note-only" STR:= if
      response [: s" completed" REPLY-HEAD NOTE-MESSAGE REPLY-TAIL ;] COMPLETED$ STREAMED
      exit
   then
   t s" answer-twice" STR:= if
      response [: s" completed" REPLY-HEAD ANSWER-MESSAGE ANSWER-MESSAGE REPLY-TAIL ;]
      COMPLETED$ STREAMED exit
   then
   t s" phase-null" STR:= if response [: s" null" ONE-PHASE ;] COMPLETED$ STREAMED exit then
   t s" phase-other" STR:= if
      response [: S\" \qanalysis\q" ONE-PHASE ;] COMPLETED$ STREAMED exit
   then
   t s" answer-other" STR:= if
      response [: s" completed" REPLY-HEAD ANSWER-MESSAGE
         S\" {\qnote\q:true}" S\" \qanalysis\q" PHASED REPLY-TAIL ;]
      COMPLETED$ STREAMED exit
   then
   t s" failed-server" STR:= if
      response [: s" server_error" s" The server had an error." FAILED ;] FAILED$ STREAMED
      exit
   then
   t s" failed-size" STR:= if
      response [: s" context_length_exceeded" s" Your input exceeds the context window of this model." FAILED ;] FAILED$ STREAMED
      exit
   then
   t s" failed-other" STR:= if
      response [: s" invalid_prompt" s" bad prompt" FAILED ;] FAILED$ STREAMED exit
   then
   t s" failed-slow" STR:= if
      response [: s" slow_down" s" Slow down." FAILED ;] FAILED$ STREAMED exit
   then
   t s" failed-key" STR:= if
      response [: s" invalid_api_key" BAD-KEY-TEXT$ FAILED ;] FAILED$ STREAMED exit
   then
   \ A failed reply whose error's code is null.
   t s" failed-null" STR:= if
      response [:
         s" failed" REPLY-HEAD
         S\" ],\qincomplete_details\q:null,\qerror\q:{\qcode\q:null,\qmessage\q:\qUnable to verify model access right now. Please retry.\q}}" JSON:WRITE-RAW
      ;] FAILED$ STREAMED exit
   then
   t s" error-event" STR:= if response FLAT-ERROR$ true BAD-STREAM exit then
   t s" error-nested" STR:= if response NESTED-ERROR$ true BAD-STREAM exit then
   t s" error-null" STR:= if response NULL-CODE$ true BAD-STREAM exit then
   t s" error-no-code" STR:= if response NO-CODE$ true BAD-STREAM exit then
   t s" error-quota" STR:= if response SPENT$ true BAD-STREAM exit then
   t s" error-key" STR:= if response BAD-KEY$ true BAD-STREAM exit then
   t s" error-rate" STR:= if response RATE-LIMITED$ true BAD-STREAM exit then
   t s" error-overloaded" STR:= if response OVERLOADED$ true BAD-STREAM exit then
   t s" error-number-wait" STR:= if response NUMBER-WAIT$ true BAD-STREAM exit then
   t s" flex-out" STR:= if response FLEX-OUT$ true BAD-STREAM exit then
   \ flex-out to a request that names a service tier, else valid's reply.
   t s" flex-then" STR:= if
      r TIERED? if response FLEX-OUT$ true BAD-STREAM exit then
      response [: CHAT-RESPONSE ;] COMPLETED$ STREAMED exit
   then
   \ FLEX-FAILED to a request that names a service tier, else valid's reply.
   t s" flex-failed" STR:= if
      r TIERED? if response [: FLEX-FAILED ;] FAILED$ STREAMED exit then
      response [: CHAT-RESPONSE ;] COMPLETED$ STREAMED exit
   then
   \ flex-out to a request that names a service tier, else valid's reply
   \ once the gate lets it go.
   t s" flex-gate" STR:= if
      r TIERED? if response FLEX-OUT$ true BAD-STREAM exit then
      GATE
      response [: CHAT-RESPONSE ;] COMPLETED$ STREAMED exit
   then
   \ tiered's reply, served at flex, to a request that names a service tier
   \ once the gate lets it go, else valid's reply.
   t s" flex-gated" STR:= if
      r TIERED? if
         GATE
         response [: S\" \qflex\q" TIERED-RESPONSE ;] COMPLETED$ STREAMED exit
      then
      response [: CHAT-RESPONSE ;] COMPLETED$ STREAMED exit
   then
   \ flex-out's stream, left open: the client closes it at the error event.
   t s" flex-held" STR:= if
      r STREAM-OPEN s" resp_1" OPENING
      s" data: " JSON:WRITE-RAW FLEX-OUT$ JSON:WRITE-RAW S\" \n\n" JSON:WRITE-RAW
      RAW-STREAM AWAIT-CLOSE exit
   then
   \ flex-out to a request that names a service tier, else hold's stream.
   t s" flex-hold" STR:= if
      r TIERED? if response FLEX-OUT$ true BAD-STREAM exit then
      r STREAM-OPEN s" resp_hold" OPENING RAW-STREAM HOLD-OPEN exit
   then
   t s" plain-json" STR:= if response [: PLAIN$ JSON:WRITE-RAW ;] HTTP:JSON! exit then
   t s" bad-type" STR:= if response BAD-TYPE$ true BAD-STREAM exit then
   t s" no-id" STR:= if response NO-ID$ false BAD-STREAM exit then
   t s" bad-utf8" STR:= if STREAM-OPEN BAD-UTF8$ JSON:WRITE-RAW response swap STREAM! exit then
   \ The terminal event arrives and then the connection drops mid-body.
   t s" done-drop" STR:= if
      r STREAM-OPEN s" resp_1" PRELUDE
      COMPLETED$ LAST-SEQ 1+ RESPONSE-OPEN CHAT-RESPONSE EVENT-CLOSE RAW-STREAM RAW-CLOSE exit
   then
   \ valid's reply as resp_1's PRELUDE, then its terminal event, then its end,
   \ PARTS-GAP-MS apart.
   t s" parts" STR:= if
      r STREAM-OPEN s" resp_1" PRELUDE RAW-STREAM PARTS-GAP
      dup STREAM-OPEN COMPLETED$ LAST-SEQ 1+ RESPONSE-OPEN CHAT-RESPONSE
      EVENT-CLOSE RAW-CHUNK PARTS-GAP
      RAW-END exit
   then
   \ valid's reply, its head reporting 1500 of 3000 tokens left, as resp_1's
   \ PRELUDE, then the rest once the gate lets it go.
   t s" head-gate" STR:= if
      r STREAM-OPEN s" resp_1" PRELUDE HEAD-GATE$ RAW-HEADED GATE
      dup STREAM-OPEN COMPLETED$ LAST-SEQ 1+ RESPONSE-OPEN CHAT-RESPONSE
      EVENT-CLOSE RAW-CHUNK RAW-END exit
   then
   \ A keepalive and then a drop, before an event names the response.
   t s" early-drop" STR:= if
      r STREAM-OPEN s" keepalive" 0 EVENT-OPEN EVENT-CLOSE RAW-STREAM RAW-CLOSE exit
   then
   \ A keepalive, resp_1's OPENING, a keepalive and then a drop.
   t s" twice-drop" STR:= if
      r STREAM-OPEN s" keepalive" 0 EVENT-OPEN EVENT-CLOSE s" resp_1" OPENING
      s" keepalive" 2 EVENT-OPEN EVENT-CLOSE
      RAW-STREAM RAW-CLOSE exit
   then
   \ resp_1's PRELUDE and then a drop, before the response ends.
   t s" id-drop" STR:= if
      r STREAM-OPEN s" resp_1" PRELUDE RAW-STREAM RAW-CLOSE exit
   then
   \ resp_quiet's stream ends after its created event.
   t s" no-progress" STR:= if
      STREAM-OPEN s" resp_quiet" CREATED response swap STREAM! exit
   then
   \ The held stream sends its created and in_progress events, then stays
   \ open until the client closes it.
   t s" hold" STR:= if
      r STREAM-OPEN s" resp_hold" OPENING RAW-STREAM HOLD-OPEN exit
   then
   t s" http-error" STR:= if
      response 429 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qrate limit\q}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   t s" http-quota" STR:= if
      response 429 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qquota spent\q,\qcode\q:\qinsufficient_quota\q}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   t s" http-credit" STR:= if
      response 429 HTTP:STATUS!
      response [: SPENT$ JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   t s" http-busy" STR:= if
      response 503 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qoverloaded\q}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   t s" http-slow" STR:= if
      response 503 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qSlow down.\q,\qcode\q:\qslow_down\q,\qheaders\q:{\qretry-after\q:\q4\q}}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   t s" http-bad" STR:= if
      response 400 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qbad request\q}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   \ Ollama's error member is the message itself.
   t s" http-text" STR:= if
      response 404 HTTP:STATUS!
      response [: S\" {\qerror\q:\qmodel not found\q}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   \ OpenAI's reply for a model the key's project has no access to.
   t s" http-no-model" STR:= if
      response 403 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qno access to the model\q,\qcode\q:\qmodel_not_found\q}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   \ A FastAPI server's error names its reason outside an error member.
   t s" http-detail" STR:= if
      response 422 HTTP:STATUS!
      response [: S\" {\qdetail\q:\qbad field\q}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   \ A 401 for the address a known key is sent from.
   t s" http-address" STR:= if
      response 401 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qaddress not on the list\q,\qcode\q:\qip_not_authorized\q}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   t s" forbidden" STR:= if response 403 HTTP:STATUS! exit then
   t s" too-large" STR:= if response TOO-LARGE exit then
   t s" oversized" STR:= if response 413 HTTP:STATUS! exit then
   t s" big" STR:= if response [: BIG$ COMPLETED ;] COMPLETED$ STREAMED exit then
   t s" multi" STR:= if response [: MULTI$ COMPLETED ;] COMPLETED$ STREAMED exit then
   \ Every other scenario, the journal's long text included, starts "valid".
   t STR:DATA t STR:LEN 5 min >str s" valid" STR:= if
      response [: CHAT-RESPONSE ;] COMPLETED$ STREAMED exit
   then
   response 400 HTTP:STATUS! ;


\ Responds to a request, of any route, as the scenario FAIL-NEXT or FAIL-AFTER
\ named, once: true when one was named.
: FAILED-NEXT? ( HTTP:request HTTP:response -- bool )
   {: r:HTTP:request response:HTTP:response :}
   FAILURE-U atomic@ {: u:n :}
   u 0= if false exit then
   0 FAILURE-U atomic!
   RETRY-AFTER-U @ 0<> if
      response s" Retry-After" RETRY-AFTER RETRY-AFTER-U @ >str HTTP:HEADER!
   then
   r response FAILURE u >str REPLY
   true ;


: KEEP-BODY ( HTTP:request -- )
   HTTP:BODY$ {: a:str :}
   a STR:LEN SENT-CAP <= if a SENT-BODY SENT-CAP SPAN:MAKE SPAN:COPY a STR:LEN else -1 then
   SENT-U ! ;


: CHAT ( HTTP:request HTTP:response -- )
   {: r:HTTP:request response:HTTP:response :}
   1 CALLS atomic-add drop
   r KEEP-BODY
   \ A failure named comes before the key's check, so it can be how the
   \ provider tells a key it rejects.
   r response FAILED-NEXT? if exit then
   r AUTHORIZED? 0= if response 401 HTTP:STATUS! exit then
   r response r FIRST-TEXT REPLY ;


variable COUNTED-U    \ the byte length of the last count request's body


\ OpenAI's count reply; this peer's count is COUNTED-U, so two inputs count
\ apart and a test computes the count from SENT$.
: COUNTED ( ^JSON:writer -- ^JSON:writer )
   S\" {\qobject\q:\qresponse.input_tokens\q,\qinput_tokens\q:" JSON:WRITE-RAW
   COUNTED-U @ JSON:WRITE-U s" }" JSON:WRITE-RAW ;


\ Counts a request's input by its first text: too-large past the model's
\ context, any other its body's byte length.
: INPUT-TOKENS ( HTTP:request HTTP:response -- )
   {: r:HTTP:request response:HTTP:response :}
   1 CALLS atomic-add drop
   r KEEP-BODY
   r AUTHORIZED? 0= if response 401 HTTP:STATUS! exit then
   r response FAILED-NEXT? if exit then
   r FIRST-TEXT s" too-large" STR:= if response TOO-LARGE exit then
   r HTTP:BODY$ STR:LEN COUNTED-U !
   response [: COUNTED ;] HTTP:JSON! ;


variable COMPACTED-U    \ the byte length of the last compaction request's body
create KEPT 64 allot    \ the last compaction request's first text
variable KEPT-U
: KEPT$ ( -- str ) KEPT KEPT-U @ >str ;


\ A compaction reply's members through its output's opener.
: WINDOW-OPEN ( ^JSON:writer -- ^JSON:writer )
   S\" {\qid\q:\qcmp_1\q,\qobject\q:\qresponse.compaction\q,\qcreated_at\q:0,\qoutput\q:[" JSON:WRITE-RAW ;


\ A compaction reply's members through its output's first item, the kept user
\ message of KEPT$, as a provider keeps the user messages it compacts.
: WINDOW-HEAD ( ^JSON:writer -- ^JSON:writer )
   WINDOW-OPEN
   S\" {\qtype\q:\qmessage\q,\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\q" JSON:WRITE-RAW
   KEPT$ JSON:WRITE-RAW S\" \q}]}" JSON:WRITE-RAW ;


\ A compaction item after an item, whose content names COMPACTED-U, so two
\ inputs compact apart.
: COMPACTION-ITEM ( ^JSON:writer -- ^JSON:writer )
   S\" ,{\qtype\q:\qcompaction\q,\qid\q:\qcmp_item\q,\qencrypted_content\q:\qlen-" JSON:WRITE-RAW
   COMPACTED-U @ JSON:WRITE-U S\" \q}" JSON:WRITE-RAW ;


\ OpenAI's compaction reply: the kept message, then a compaction item.
: WINDOW ( ^JSON:writer -- ^JSON:writer )
   WINDOW-HEAD COMPACTION-ITEM s" ]" JSON:WRITE-RAW
   FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A compaction reply whose output holds no compaction item, naming flex as the
\ tier and test-compaction-1127 as the model that served it.
: NO-WINDOW ( ^JSON:writer -- ^JSON:writer )
   WINDOW-HEAD s" ]" JSON:WRITE-RAW
   FIXED-USAGE S\" ,\qmodel\q:\qtest-compaction-1127\q,\qservice_tier\q:\qflex\q}" JSON:WRITE-RAW ;


\ A compaction reply whose output is empty.
: EMPTY-WINDOW ( ^JSON:writer -- ^JSON:writer )
   WINDOW-OPEN s" ]" JSON:WRITE-RAW FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A compaction reply whose output holds a number after the kept message.
: NUMBER-WINDOW ( ^JSON:writer -- ^JSON:writer )
   WINDOW-HEAD s" ,7]" JSON:WRITE-RAW FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A compaction reply whose compaction item has a message after it.
: LATE-WINDOW ( ^JSON:writer -- ^JSON:writer )
   WINDOW-HEAD COMPACTION-ITEM
   S\" ,{\qtype\q:\qmessage\q,\qrole\q:\qassistant\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\qlate\q}]}]" JSON:WRITE-RAW
   FIXED-USAGE s" }" JSON:WRITE-RAW ;


\ A compaction reply whose window is whole and that carries no usage.
: UNCOUNTED-WINDOW ( ^JSON:writer -- ^JSON:writer )
   WINDOW-HEAD COMPACTION-ITEM s" ]}" JSON:WRITE-RAW ;


\ Compacts a request's input by its first text: too-large past the model's
\ context, the named bad windows into their writers, any other into WINDOW.
: COMPACTS ( HTTP:request HTTP:response -- )
   {: r:HTTP:request response:HTTP:response :}
   1 CALLS atomic-add drop
   r KEEP-BODY
   r AUTHORIZED? 0= if response 401 HTTP:STATUS! exit then
   r response FAILED-NEXT? if exit then
   r FIRST-TEXT {: t:str :}
   t s" too-large" STR:= if response TOO-LARGE exit then
   t STR:LEN 64 > if FAIL then
   t KEPT 64 SPAN:MAKE SPAN:COPY t STR:LEN KEPT-U !
   r HTTP:BODY$ STR:LEN COMPACTED-U !
   t s" bad-compact" STR:= if response [: NO-WINDOW ;] HTTP:JSON! exit then
   t s" empty-window" STR:= if response [: EMPTY-WINDOW ;] HTTP:JSON! exit then
   t s" number-window" STR:= if response [: NUMBER-WINDOW ;] HTTP:JSON! exit then
   t s" late-window" STR:= if response [: LATE-WINDOW ;] HTTP:JSON! exit then
   t s" no-usage-window" STR:= if response [: UNCOUNTED-WINDOW ;] HTTP:JSON! exit then
   response [: WINDOW ;] HTTP:JSON! ;


\ One vector whose first component is the input's byte length.
: LENGTH-VECTOR ( ^JSON:writer -- ^JSON:writer )
   S\" {\qobject\q:\qlist\q,\qdata\q:[{\qindex\q:0,\qembedding\q:[" JSON:WRITE-RAW
   RECEIVED-U @ JSON:WRITE-U
   s" ,0,0]}]}" JSON:WRITE-RAW ;


\ One vector per input, input k's first component k.
: INDEX-VECTORS ( ^JSON:writer -- ^JSON:writer )
   S\" {\qobject\q:\qlist\q,\qdata\q:[" JSON:WRITE-RAW
   RECEIVED-N @ 0 ?do
      i 0<> if s" ," JSON:WRITE-RAW then
      S\" {\qindex\q:" JSON:WRITE-RAW i JSON:WRITE-U
      S\" ,\qembedding\q:[" JSON:WRITE-RAW i JSON:WRITE-U
      s" ,0,0]}" JSON:WRITE-RAW
   loop
   s" ]}" JSON:WRITE-RAW ;


\ Ollama's reply to y inputs: input i's vector is i, 0, 0.
: OLLAMA-INDEX-VECTORS ( ^JSON:writer -- ^JSON:writer )
   S\" {\qembeddings\q:[" JSON:WRITE-RAW
   RECEIVED-N @ 0 ?do
      i 0<> if s" ," JSON:WRITE-RAW then
      s" [" JSON:WRITE-RAW i JSON:WRITE-U s" ,0,0]" JSON:WRITE-RAW
   loop
   s" ]}" JSON:WRITE-RAW ;


\ A vector's dimension count past any one provider's; the embedding past it
\ counts up from 0.
4096 constant WIDE-DIMS
: WIDE-VECTOR ( ^JSON:writer -- ^JSON:writer )
   S\" {\qobject\q:\qlist\q,\qdata\q:[{\qindex\q:0,\qembedding\q:[0" JSON:WRITE-RAW
   WIDE-DIMS 1 ?do s" ," JSON:WRITE-RAW i JSON:WRITE-U loop
   s" ]}]}" JSON:WRITE-RAW ;


\ Two base64 vectors out of index order, 0.4 0.5 0.6 then 0.1 0.2 0.3.
: BASE64-VECTORS ( ^JSON:writer -- ^JSON:writer )
   S\" {\qobject\q:\qlist\q,\qdata\q:[" JSON:WRITE-RAW
   S\" {\qembedding\q:\qzczMPgAAAD+amRk/\q,\qindex\q:1}," JSON:WRITE-RAW
   S\" {\qindex\q:0,\qembedding\q:\qzczMPc3MTD6amZk+\q}]," JSON:WRITE-RAW
   S\" \qusage\q:{\qprompt_tokens\q:2,\qtotal_tokens\q:2}}" JSON:WRITE-RAW ;


\ A reply of one vector at index 0 whose embedding is the JSON text v.
: ONE-VECTOR ( ^JSON:writer str -- ^JSON:writer )
   {: v:str :}
   S\" {\qobject\q:\qlist\q,\qdata\q:" JSON:WRITE-RAW
   S\" [{\qindex\q:0,\qembedding\q:" JSON:WRITE-RAW
   v JSON:WRITE-RAW
   s" }]}" JSON:WRITE-RAW ;


\ Answers the base64 vector a reply case names, true, or false for none.
: BASE64-CASE? ( HTTP:response str -- bool )
   {: response:HTTP:response s:str :}
   \ The first z escaped as \u007a: 0.1 0.2 0.3.
   s s" escaped" STR:= if
      response [: S\" \q\\u007aczMPc3MTD6amZk+\q" ONE-VECTOR ;] HTTP:JSON!
      true exit
   then
   \ Two values, 0.1 0.2.
   s s" b64-short" STR:= if
      response [: S\" \qzczMPc3MTD4=\q" ONE-VECTOR ;] HTTP:JSON! true exit
   then
   \ Four values, 0.1 0.2 0.3 0.4.
   s s" b64-long" STR:= if
      response [: S\" \qzczMPc3MTD6amZk+zczMPg==\q" ONE-VECTOR ;] HTTP:JSON!
      true exit
   then
   \ A character outside the base64 alphabet.
   s s" b64-bad" STR:= if
      response [: S\" \qzczMPc3MTD6amZk*\q" ONE-VECTOR ;] HTTP:JSON! true exit
   then
   \ 0.1, a quiet NaN ($7FC00000), 0.3.
   s s" b64-nan" STR:= if
      response [: S\" \qzczMPQAAwH+amZk+\q" ONE-VECTOR ;] HTTP:JSON! true exit
   then
   \ 0.1, positive infinity ($7F800000), 0.3.
   s s" b64-inf" STR:= if
      response [: S\" \qzczMPQAAgH+amZk+\q" ONE-VECTOR ;] HTTP:JSON! true exit
   then
   false ;


\ Responds by the request's inputs: a bound input is all x. The request asks
\ for base64; the replies that stay arrays stand for a provider ignoring it.
: EMBEDDINGS ( HTTP:request HTTP:response -- )
   {: r:HTTP:request response:HTTP:response :}
   1 CALLS atomic-add drop
   r KEEP-BODY
   r AUTHORIZED? 0= if response 401 HTTP:STATUS! exit then
   r response FAILED-NEXT? if exit then
   r s" encoding_format" BODY-MEMBER {: f :}
   f JSON:STRING? ASSERT
   f s" base64" JSON:STRING= ASSERT
   r INPUT-LINES RECEIVED$ {: i:str :}
   response i WINDOW-HEADERS? if
      response [: LENGTH-VECTOR ;] HTTP:JSON! exit
   then
   i STR:DATA i STR:LEN 1 min >str s" x" STR:= if
      response [: LENGTH-VECTOR ;] HTTP:JSON! exit
   then
   i STR:DATA i STR:LEN 1 min >str s" y" STR:= if
      response [: INDEX-VECTORS ;] HTTP:JSON! exit
   then
   i S\" one\ntwo" STR:= if
      \ The provider may list them out of order; index decides each slot.
      response [: BASE64-VECTORS ;] HTTP:JSON! exit
   then
   response i BASE64-CASE? if exit then
   i s" wide" STR:= if
      response [: WIDE-VECTOR ;] HTTP:JSON! exit
   then
   i s" wrong-dims" STR:= if
      response [: S\" {\qobject\q:\qlist\q,\qdata\q:[{\qembedding\q:[0.1,0.2],\qindex\q:0}]}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   \ One component past the three asked for.
   i s" long-dims" STR:= if
      response [: S\" {\qobject\q:\qlist\q,\qdata\q:[{\qembedding\q:[0.1,0.2,0.3,0.4],\qindex\q:0}]}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   i s" bad-data" STR:= if
      response [: S\" {\qobject\q:\qlist\q,\qdata\q:\qx\q,\qusage\q:{\qprompt_tokens\q:2,\qtotal_tokens\q:2}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   i s" wrong-index" STR:= if
      response [: S\" {\qobject\q:\qlist\q,\qdata\q:[{\qembedding\q:[0.1,0.2,0.3],\qindex\q:1}]}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   \ OpenAI's embeddings rejections for size name their cause only by the
   \ message: too-large in its older wording, too-long in its current one.
   i s" too-large" STR:= if
      response 400 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qThis model's maximum context length is 8192 tokens, however you requested 9000 tokens (9000 in your prompt; 0 for the completion). Please reduce your prompt; or completion length.\q,\qtype\q:\qinvalid_request_error\q,\qparam\q:null,\qcode\q:null}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   i s" too-long" STR:= if
      response 400 HTTP:STATUS!
      response [: S\" {\qerror\q:{\qmessage\q:\qInvalid 'input[0]': maximum input length is 8192 tokens.\q,\qtype\q:\qinvalid_request_error\q,\qparam\q:null,\qcode\q:null}}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   response 400 HTTP:STATUS! ;


\ Ollama's /api/embed: no Authorization header, truncation rejected and no
\ encoding asked for.
: OLLAMA ( HTTP:request HTTP:response -- )
   {: r:HTTP:request response:HTTP:response :}
   1 CALLS atomic-add drop
   r s" Authorization" HTTP:HEADER-OF$ {: a:str present:bool :}
   present if response 401 HTTP:STATUS! exit then
   r s" truncate" BODY-MEMBER JSON:TEXT$ s" false" STR:= ASSERT
   r HTTP:BODY$ s" encoding_format" STR:CONTAINS? 0= ASSERT
   r INPUT-LINES RECEIVED$ {: i:str :}
   i S\" one\ntwo" STR:= if
      response [: S\" {\qembeddings\q:[[0.1,0.2,0.3],[0,1,2]]}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   i STR:DATA i STR:LEN 1 min >str s" y" STR:= if
      response [: OLLAMA-INDEX-VECTORS ;] HTTP:JSON! exit
   then
   i s" bad-count" STR:= if
      response [: S\" {\qembeddings\q:[]}" JSON:WRITE-RAW ;] HTTP:JSON! exit
   then
   \ No reply: the connection stays open until the client closes it.
   i s" hold" STR:= if r HTTP:TAKE-OVER drop HOLD-OPEN exit then
   i s" bad-dims" STR:= if
      response [: S\" {\qembeddings\q:[[0,1]]}" JSON:WRITE-RAW ;] HTTP:JSON! exit
   then
   i s" bad-finite" STR:= if
      response [: S\" {\qembeddings\q:[[1e309,0,1]]}" JSON:WRITE-RAW ;] HTTP:JSON! exit
   then
   \ Finite as a double, past binary32's range.
   i s" bad-single" STR:= if
      response [: S\" {\qembeddings\q:[[1e39,0,1]]}" JSON:WRITE-RAW ;]
      HTTP:JSON! exit
   then
   \ 1 + 2^-24 + 10^-25, just past halfway from 1 to binary32's next value:
   \ read as binary64 first, it becomes the halfway point and ties to 1
   \ (dot habu-parse-model-f-ca95ad10).
   i s" past-half" STR:= if
      response [: S\" {\qembeddings\q:[[1.0000000596046447753906251,0,1]]}" JSON:WRITE-RAW ;]
      HTTP:JSON! exit
   then
   i s" too-large" STR:= if
      response 400 HTTP:STATUS!
      response [: S\" {\qerror\q:\qthe input length exceeds the context length\q}" JSON:WRITE-RAW ;] HTTP:JSON!
      exit
   then
   response 400 HTTP:STATUS! ;


: URL! ( ^u8 str -- n )
   {: dst:^ path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-INT path SB-APPEND
   SB$ {: a:str :}
   a STR:LEN 64 <= ASSERT
   a dst 64 SPAN:MAKE SPAN:COPY a STR:LEN ;


\ Runs the handler while no other handler runs.
: ALONE ( HTTP:request HTTP:response [ HTTP:request HTTP:response -- ] -- )
   TURN TASK:WAIT-SEM
   [: TURN TASK:SIGNAL-SEM ;] finally ;


TYPED-VARIABLE CFG HTTP:config
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late

: SERVER-CONFIG ( -- ^HTTP:config )
   $7F000001 CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG ;

public
EXPORT LONG-FINISH$
EXPORT REFUSAL$
EXPORT CUT$
EXPORT BAD-CONTENT$
EXPORT NO-USAGE$
EXPORT FIXED-USAGE$
EXPORT REASONING$
EXPORT FUNCTION-CALL$
EXPORT COMPACTED$
EXPORT BIG$
EXPORT MULTI$
EXPORT PLAIN$
EXPORT BAD-TYPE$
EXPORT FLAT-ERROR$
EXPORT NESTED-ERROR$
EXPORT NULL-CODE$
EXPORT SPENT$
EXPORT BAD-KEY-TEXT$
EXPORT BAD-KEY$
EXPORT FLEX-OUT$
EXPORT NO-ID$
EXPORT WIDE-DIMS
: BASE-URL$ ( -- str ) BASE-URL BASE-URL-U @ >str ;
: OLLAMA-URL$ ( -- str ) OLLAMA-URL OLLAMA-URL-U @ >str ;
\ Requests the peer received, rejected or served.
: CALLS@ ( -- n ) CALLS atomic@ ;
: RAW-SENT@ ( -- n ) RAW-SENT atomic@ ;
\ The last chat, count, compaction or embedding request the peer received;
\ one past SENT-CAP fails the test.
: SENT$ ( -- str ) SENT-U @ dup 0< if FAIL then SENT-BODY swap >str ;
\ Answers the next chat, count, compaction or OpenAI embedding request as the
\ chat scenario named, whatever its text, as a provider outage does, its
\ Retry-After the seconds' text, none when empty; the request after it as its
\ own text says.
: FAIL-AFTER ( str str -- )
   {: s:str seconds:str :}
   s STR:LEN 0= s STR:LEN FAILURE-CAP > or if FAIL exit then
   s FAILURE FAILURE-CAP SPAN:MAKE SPAN:COPY
   seconds RETRY-AFTER RETRY-CAP SPAN:MAKE SPAN:COPY
   seconds STR:LEN RETRY-AFTER-U !
   s STR:LEN FAILURE-U atomic! ;
: FAIL-NEXT ( str -- ) s" " FAIL-AFTER ;
\ Waits until the peer has sent the held response's in_progress event.
: AWAIT-HOLD ( -- ) HELD TAKE ;
\ Lets the reply flex-gate holds go, and returns once that reply has taken it,
\ so no later one can.
: LET-GO ( -- ) GO TASK:SIGNAL-SEM GONE TASK:WAIT-SEM ;
\ Asserts that no case has left a hold it did not await, which would answer a
\ later case's AWAIT-HOLD before its own reply is held.
: NONE-LEFT ( -- ) HELD TASK:TRY-WAIT-SEM 0= ASSERT ;


: START ( -- )
   BIG-U MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop BIG-U >str BIG !
   BIG @ STR:DATA BIG-U PAD-FILL
   MULTI MULTI-U PAD-FILL
   0 HELD TASK:SEMAPHORE-INIT
   1 TURN TASK:SEMAPHORE-INIT
   0 GO TASK:SEMAPHORE-INIT
   0 GONE TASK:SEMAPHORE-INIT
   0 CALLS atomic!
   HTTP:ROUTES-RESET
   s" POST" s" /responses" [: [: CHAT ;] ALONE ;] HTTP:ROUTE
   s" POST" s" /responses/input_tokens" [: [: INPUT-TOKENS ;] ALONE ;] HTTP:ROUTE
   s" POST" s" /responses/compact" [: [: COMPACTS ;] ALONE ;] HTTP:ROUTE
   s" POST" s" /embeddings" [: [: EMBEDDINGS ;] ALONE ;] HTTP:ROUTE
   s" POST" s" /api/embed" [: [: OLLAMA ;] ALONE ;] HTTP:ROUTE
   SERVER-CONFIG HTTP:START
   BASE-URL s" " URL! BASE-URL-U !
   OLLAMA-URL s" /api/embed" URL! OLLAMA-URL-U ! ;


: STOP ( -- )
   HTTP:STOP
   NONE-LEFT
   HELD TASK:SEMAPHORE-DESTROY
   TURN TASK:SEMAPHORE-DESTROY
   GO TASK:SEMAPHORE-DESTROY
   GONE TASK:SEMAPHORE-DESTROY
   BIG @ STR:DATA BIG-U MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;
;using
;package


package MODEL-TEST
using MODEL-FIXTURE
private
EXPORT MODEL:HASH-WORK
EXPORT MODEL:KEY-LINE-BUF
4 TYPED-BUFFER CALL MODEL:call
$10000 TASK:TASK WORK-TASK
TASK:SEMAPHORE STOP-READY
TASK:SEMAPHORE STOP-GO
TASK:SEMAPHORE LOCK-ENTERED
1 TYPED-BUFFER SETS MODEL:settings
\ A 16 KiB embedding input.
16384 constant PAD-U
create PAD PAD-U allot
\ "valid" and 20,000 bytes: a journal input past 16 KiB.
20005 constant JOURNAL-U
create JOURNAL-TEXT JOURNAL-U allot
create JOURNAL-INPUT 32768 allot
create JOURNAL-RECORD 65536 allot
variable JOURNAL-INPUT-U
variable JOURNAL-RECORD-U
variable JOURNAL-READY
\ A strict schema for {"answer":true}.
: SCHEMA$ ( -- str )
   S\" {\qtype\q:\qobject\q,\qadditionalProperties\q:false,\qproperties\q:{\qanswer\q:{\qtype\q:\qboolean\q}},\qrequired\q:[\qanswer\q]}" ;
: M ( -- ^MODEL:call ) 0 CALL ;
: TRUE-CONTENT$ ( -- str ) S\" {\qanswer\q:true}" ;
: CODE-OF ( n [ n -- n ] -- n ) catch {: code:n :} drop code ;
\ Runs xt as CODE-OF does; it must throw MODEL:E-CONFIG with the text want.
: CONFIG-SAYS ( n [ n -- n ] str -- )
   {: want:str :} CODE-OF {: code:n :}
   code REASON:TEXT$ {: ta:str :}
   code MODEL:E-CONFIG = ASSERT
   ta want T$= ;
variable CHAT-NS    \ TIME:MONO-NS as the last CHAT-CODE began
: CHAT-CODE ( -- n ) TIME:MONO-NS CHAT-NS ! M [: dup MODEL:CHAT drop ;] catch {: code:n :} drop code ;
: EMBED-CODE ( -- n ) M [: dup MODEL:EMBED ;] catch {: code:n :} drop code ;
: VECTOR-CODE ( -- n ) 0 [: drop 0 M MODEL:VECTOR@ drop 0 ;] CODE-OF ;
: PREP ( str -- )
   {: s:str :}
   M MODEL:PARTS-RESET s M MODEL:TEXT+ ;
: INPUTS ( str -- )
   {: s:str :}
   M MODEL:INPUT-RESET s M MODEL:INPUT+ ;
: CHAT ( -- ) s" valid" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT ;
: FAILS ( str n -- ) {: a:str want:n :} a PREP CHAT-CODE want = ASSERT ;
: INPUT-LEN ( n -- n ) {: u:n :} PAD u >str M MODEL:INPUT+ u ;
\ The deadline of an embedding whose case is not of one: none.
: UNTIMED ( -- n ) TIME:FOREVER MS>N ;
: DIMS ( n -- n ) {: d:n :} s" test-embedding" d UNTIMED M MODEL:EMBEDDING-MODEL! d ;


: XS ( ^u8 n -- ) {: a:^ u:n :} u 0 ?do [char] x a i + c! loop ;


$A constant LF
create LOG-PATH PATH-CAP allot      \ the run's stderr capture file
variable LOG-PATH-U
create LOG-B BUF:HDR-BYTES allot    \ the capture file's bytes, read back
create REJECTED-BASE 64 allot        \ a base URL whose port nothing listens on
variable REJECTED-BASE-U

: LOG-PATH$ ( -- str ) LOG-PATH LOG-PATH-U @ >str ;
: REJECTED-BASE$ ( -- str ) REJECTED-BASE REJECTED-BASE-U @ >str ;


: LOG-INIT ( -- )
   s" model-test" FS:MKTEMP-DIR {: dir:str :}
   dir FS:CLEANUP-TREE+
   dir s" stderr.txt" LOG-PATH FS:JOIN-PATH LOG-PATH-U !
   LOG-B 1 BUF:N>BLEN BUF:INIT ;


\ The whole capture file, valid until the next read. A short read is the
\ harness failing, not a check: it throws E-FS-IO.
: LOG$ ( -- str )
   LOG-PATH$ FS:FILE-SIZE {: size:n :}
   LOG-B BUF:CLEAR
   LOG-B size BUF:N>BLEN BUF:GROW SPAN:$ {: dst:str :}
   LOG-PATH$ dst STR:DATA dst STR:LEN FS:READ-ALL size <> if E-FS-IO throw then
   LOG-B BUF:SPAN$ BUF:BLEN>N >str ;


: LINES ( -- n )
   LOG$ {: a:str :}
   0 a STR:LEN 0 ?do a STR:DATA i + c@ LF = if 1+ then loop ;


\ Whether a captured line, after its stamp, passes the test against the text.
: LOGGED-BY? ( str [ str str -- bool ] -- bool )
   {: want:str pred :}
   LOG$ {: a:str :}
   0 a STR:LEN 0 ?do
      a STR:DATA i + c@ LF = if
         i over - over a STR:DATA swap + swap >str want pred execute if drop true unloop exit then
         drop i 1+
      then
   loop drop false ;


\ Where a failed send's line says it went, which PLACE+ appends to SB: the
\ note's text, then the base and path SB-LINE was given.
create PLACE-TEXT 256 allot
variable PLACE-U
create NOTE-TEXT 64 allot
variable NOTE-U
: PLACE-ADD ( str -- )
   {: s:str :}
   PLACE-U @ s STR:LEN + 256 <= ASSERT
   s PLACE-TEXT PLACE-U @ + 256 PLACE-U @ - SPAN:MAKE SPAN:COPY
   s STR:LEN PLACE-U +! ;


\ SB holds a log line's text up to its code: ` <level> model: <kind> <model> `;
\ the place is `<base><path>`, with no note.
: SB-LINE ( str str str str -- )
   {: level:str who:str base:str path:str :}
   SB-RESET s"  " SB-APPEND level SB-APPEND s"  model: " SB-APPEND
   who SB-APPEND s"  " SB-APPEND
   0 PLACE-U ! base PLACE-ADD path PLACE-ADD
   0 NOTE-U ! ;


\ The place's note.
: PLACE-NOTE ( str -- )
   {: note:str :}
   note STR:LEN 64 <= ASSERT
   note NOTE-TEXT 64 SPAN:MAKE SPAN:COPY
   note STR:LEN NOTE-U ! ;


\ The place after a failed send's numbers: `, [<note>: ]<base><path>`.
: PLACE+ ( -- )
   s" , " SB-APPEND
   NOTE-U @ 0<> if NOTE-TEXT NOTE-U @ >str SB-APPEND s" : " SB-APPEND then
   PLACE-TEXT PLACE-U @ >str SB-APPEND ;


\ The size of a reply's body as a failed send's line names it.
: BODY+ ( str -- ) s"  body " SB-APPEND STR:LEN FMT:SB-INT s"  B" SB-APPEND ;


: CHAT-LINE ( str -- )
   {: level:str :}
   level s" chat test-generation" MODEL-PEER:BASE-URL$ s" /responses" SB-LINE ;


: EMBED-LINE ( str -- )
   {: level:str :}
   level s" embed test-embedding" MODEL-PEER:BASE-URL$ s" /embeddings" SB-LINE ;


\ CHAT-LINE for a reply that named its response id.
: CHAT-ID-LINE ( str -- )
   {: level:str :}
   level s" chat test-generation" MODEL-PEER:BASE-URL$ s" /responses resp_1" SB-LINE ;


\ The index past the digits in the text from the index.
: DIGITS-PAST ( str n -- n )
   {: text:str at:n :}
   at begin dup text STR:LEN < while
      dup text STR:DATA + c@ STR:DIGIT? 0= if exit then 1+
   repeat ;


\ The value of the text's digits from the index to the end index.
: DIGITS-VALUE ( str n n -- n )
   {: text:str at:n end:n :}
   0 end at ?do 10 * text STR:DATA i + c@ [char] 0 - + loop ;


\ Whether the digits from the index to the end index count at most the ms
\ since CHAT-NS.
: SINCE-CHAT? ( str n n -- bool )
   DIGITS-VALUE TIME:MONO-NS CHAT-NS @ - 1000000 / <= ;


\ Whether the pattern holds a * before a `)` at the index.
: MESSAGE-STAR? ( str n -- bool )
   {: want:str at:n :}
   at 1+ want STR:LEN >= if false exit then
   want STR:DATA at + c@ [char] * =
   want STR:DATA at 1+ + c@ [char] ) = and ;


\ How long a start of the text the pattern matches, -1 for none: a # in it
\ matches one or more digits, an @ one or more digits counting at most the ms
\ since CHAT-NS, a * before a `)` any text up to the next `)`, any other byte
\ itself. A * stands for libcurl's message between parentheses, whose wording
\ is libcurl's and which holds no `)`.
: PATTERN-LEN ( str str -- n )
   {: text:str want:str :}
   0 want STR:LEN 0 ?do
      want i MESSAGE-STAR? if
         begin
            dup text STR:LEN >= if drop -1 unloop exit then
            dup text STR:DATA + c@ [char] ) <>
         while 1+ repeat
      else want STR:DATA i + c@ [char] # = if
         text over DIGITS-PAST tuck = if drop -1 unloop exit then
      else want STR:DATA i + c@ [char] @ = if
         text over DIGITS-PAST
         2dup = if 2drop -1 unloop exit then
         2dup text -rot SINCE-CHAT? 0= if 2drop -1 unloop exit then
         nip
      else
         dup text STR:LEN >= if drop -1 unloop exit then
         dup text STR:DATA + c@ want STR:DATA i + c@ <>
         if drop -1 unloop exit then
         1+
      then then then
   loop ;


\ A captured line after its stamp; the line is at least a stamp long.
: UNSTAMPED ( str -- str )
   {: line:str :}
   line STR:DATA DATE:TIME-LEN + line STR:LEN DATE:TIME-LEN - >str ;


\ Whether a captured line, after its stamp, is the pattern.
: PATTERN-LINE? ( str str -- bool )
   {: line:str want:str :}
   line STR:LEN DATE:TIME-LEN < if false exit then
   line UNSTAMPED {: text:str :}
   text want PATTERN-LEN text STR:LEN = ;


\ Whether a line with the pattern was captured.
: LOGGED? ( str -- bool ) [: PATTERN-LINE? ;] LOGGED-BY? ;


\ A failed check prints the capture, which the failed run's exit deletes.
: SB-LOGGED ( -- )
   SB$ LOGGED? dup 0= if SB$ type cr LOG$ type then ASSERT ;


\ The head and tail of a transport failure's part for a loopback connection,
\ new or reused as the text says, at HTTP/1.1 with status 200; the body bytes
\ go between them.
: CONNECTION-HEAD+ ( str -- )
   {: how:str :}
   s" ; connection # " SB-APPEND how SB-APPEND
   s" , HTTP/1.1, status 200, " SB-APPEND ;
: CONNECTION-TAIL+ ( -- ) s"  B received, first byte after # ms" SB-APPEND ;

\ The part for a new connection, with the bytes the peer's last raw stream
\ sent.
: NEW-CONNECTION+ ( -- )
   s" new" CONNECTION-HEAD+ MODEL-PEER:RAW-SENT@ FMT:SB-INT CONNECTION-TAIL+ ;


\ Curl 18's text, then libcurl's message for a chunked reply cut short,
\ unchecked.
: CUT+ ( -- ) 18 CURL:>CODE CURL:ERROR$ SB-APPEND s"  (*)" SB-APPEND ;


\ The line of a sent chat at the level, its code and reply, then its ms and
\ place.
: CHAT-LOGGED ( str str -- )
   {: level:str tail:str :}
   level CHAT-LINE tail SB-APPEND s"  in # ms" SB-APPEND PLACE+ SB-LOGGED ;


\ CHAT-LOGGED for a reply that named its response id.
: CHAT-ID-LOGGED ( str str -- )
   {: level:str tail:str :}
   level CHAT-ID-LINE tail SB-APPEND s"  in # ms" SB-APPEND PLACE+ SB-LOGGED ;


\ The event counts of a stream PRELUDE wrote.
: PRELUDE-EVENTS$ ( -- str )
   s" ; events response.created=1 response.in_progress=1 response.output_text.delta=1 keepalive=1" ;


\ Appends to SB the events of a stream STREAMED wrote, which ends with an
\ event of the type, and when its first output came.
: STREAM-TAIL ( str -- )
   {: type:str :}
   PRELUDE-EVENTS$ SB-APPEND s"  " SB-APPEND type SB-APPEND
   s" =1; first output after @ ms" SB-APPEND ;


\ STREAM-TAIL for the stream MODEL-PEER:CUT-STREAMED wrote.
: CUT-TAIL ( -- )
   PRELUDE-EVENTS$ SB-APPEND
   s"  response.output_item.added/reasoning=1" SB-APPEND
   s"  response.output_item.added/message/commentary=1" SB-APPEND
   s"  response.incomplete=1; first output after @ ms" SB-APPEND ;


\ SB-LOGGED for a stream STREAMED wrote, which ends with an event of the type,
\ then the place.
: STREAMED-LOGGED ( str -- ) STREAM-TAIL PLACE+ SB-LOGGED ;


\ The body logs no line.
: QUIET ( [ -- ] -- )
   LINES {: before:n :}
   execute
   LINES before = dup 0= if LOG$ type then ASSERT ;


: FIXTURE-KEY ( -- ) KEY-SERVICE$ KEY-ACCOUNT$ M MODEL:API-KEY! ;


\ Opens call n against the peer with the fixture key, system text and schema.
: SETUP-CALL ( n -- )
   MODEL-PEER:NONE-LEFT
   CALL {: c:^ :}
   c MODEL:OPEN
   MODEL-PEER:BASE-URL$ c MODEL:BASE-URL!
   s" test-generation" c MODEL:GENERATION-MODEL!
   s" test-embedding" 3 UNTIMED c MODEL:EMBEDDING-MODEL!
   KEY-SERVICE$ KEY-ACCOUNT$ c MODEL:API-KEY!
   s" Read source evidence." c MODEL:SYSTEM!
   SCHEMA$ c MODEL:SCHEMA! ;


: SETUP ( -- ) 0 SETUP-CALL ;


: IMAGE ( -- )
   s" image" PREP
   s" image/png" s" hello" M MODEL:IMAGE+
   M MODEL:JOURNAL-INPUT$
   S\" {\qtype\q:\qimage\q,\qmedia_type\q:\qimage/png\q,\qsha256\q:\q2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824\q}"
   STR:CONTAINS? ASSERT
   M MODEL:CHAT S\" {\qimages\q:[\qdata:image/png;base64,aGVsbG8=\q]}" STR:= ASSERT ;


: PICTURE-SENT ( ^VEC:vector<u8> ^VEC:vector<u8> n -- )
   {: raw:^ want:^ u:n :}
   raw u VEC:EXTEND-N drop
   u 0 ?do i 251 mod >U8 raw i VEC:AT c! loop
   S\" \qdata:image/png;base64," want VEC:APPEND
   raw VEC:BYTES want BASE64:ENCODE+
   S\" \q" want VEC:APPEND
   s" valid" PREP
   s" image/png" raw VEC:BYTES M MODEL:IMAGE+
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:SENT$ want VEC:BYTES STR:CONTAINS? ASSERT ;

\ Sends a picture of n bytes, which the peer receives whole as its base64.
: PICTURE ( n -- )
   {: u:n :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: raw:^ :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: want:^ :}
   [: raw want u PICTURE-SENT ;]
   [: raw VEC:DELETE want VEC:DELETE ;] finally ;

\ 3n, 3n+1 and 3n+2 bytes, past the 16384 libcurl reads of a body at a time.
: PICTURES ( -- ) 20001 PICTURE 20002 PICTURE 20003 PICTURE ;


: SERVICE$ ( -- str ) KEY-SERVICE$ ;
\ The second key item's account.
: ACCOUNT$ ( -- str ) s" model-store" ;
: STORE ( str -- ) {: v:str :} SERVICE$ ACCOUNT$ v SECRET:WRITE ;
: STORED-FAILS ( str -- ) STORE s" valid" MODEL:E-KEY FAILS ;


\ A line at the level for a failed key read: the code's name, then the key's
\ service and account and why.
: KEY-LOGGED ( str str str -- )
   {: level:str code:str why:str :}
   level CHAT-LINE code SB-APPEND
   s"  key service " SB-APPEND SERVICE$ SB-APPEND
   s" , account " SB-APPEND ACCOUNT$ SB-APPEND
   s" : " SB-APPEND why SB-APPEND PLACE+ SB-LOGGED ;


\ The store rejects the key read with the code, which the call throws and its
\ line names at the level.
: REJECTED-READ ( n str str str -- )
   {: code:n level:str name:str why:str :}
   code READ-FAULT!
   s" valid" code FAILS
   0 READ-FAULT!
   level name why KEY-LOGGED ;


: STORE-REJECTIONS ( -- )
   SECRET:E-ACCESS s" error" s" SECRET:E-ACCESS" s" access denied"
   REJECTED-READ
   SECRET:E-UNAVAILABLE s" warn" s" SECRET:E-UNAVAILABLE"
   s" store unavailable" REJECTED-READ
   SECRET:E-CONFIG s" error" s" SECRET:E-CONFIG"
   s" store not set up, or service or account invalid" REJECTED-READ ;


\ A missing item and the store's rejections, then the peer's key, then an empty
\ and a non-printable value, each logged unsent with the key and why; then a
\ 4096-byte value that is accepted and sent: the peer's 401 rejects it, also
\ E-KEY.
: KEY-CASES ( -- )
   SERVICE$ ACCOUNT$ M MODEL:API-KEY!
   s" valid" MODEL:E-KEY FAILS
   s" error" s" MODEL:E-KEY" s" not found" KEY-LOGGED
   STORE-REJECTIONS
   s" local-test-key" STORE
   CHAT
   s" " STORED-FAILS
   s" error" s" MODEL:E-KEY" s" empty" KEY-LOGGED
   s\" local\x01test-key" STORED-FAILS
   s" error" s" MODEL:E-KEY" s" not printable" KEY-LOGGED
   PAD 4096 XS
   PAD 4096 >str STORE
   s" valid" MODEL:E-KEY FAILS
   M MODEL:HTTP-STATUS 401 = ASSERT ;


\ API-KEY! reads a second item; the fixture key is then back in force.
: STORE-KEY ( -- ) KEY-CASES FIXTURE-KEY ;


\ Call 1 opened ready to chat, with no key item named.
: KEYLESS-CALL ( -- ^MODEL:call )
   1 CALL {: c:^ :}
   c MODEL:OPEN
   MODEL-PEER:BASE-URL$ c MODEL:BASE-URL!
   s" test-generation" c MODEL:GENERATION-MODEL!
   s" Read source evidence." c MODEL:SYSTEM!
   SCHEMA$ c MODEL:SCHEMA!
   c MODEL:PARTS-RESET s" valid" c MODEL:TEXT+
   c ;
: KEYLESS-TEXT$ ( -- str )
   s" expected an API key item named by API-KEY!, found an empty text; pass API-KEY! the service and account of the store item holding the key" ;

\ A chat of a call with no key item named sends nothing.
: KEYLESS-CHAT ( -- )
   MODEL-PEER:CALLS@ {: before:n :}
   KEYLESS-CALL {: c:^ :}
   0 [: drop 1 CALL MODEL:CHAT drop 0 ;] KEYLESS-TEXT$ CONFIG-SAYS
   c MODEL:CLOSE
   MODEL-PEER:CALLS@ before = ASSERT ;

\ AWAIT throws the key item's rejection START kept with its own text, not the
\ text of a rejection the task met since.
: KEYLESS-AWAIT ( -- )
   KEYLESS-CALL {: c:^ :}
   c MODEL:START
   0 [: -1 M MODEL:MAX-OUTPUT! ;] CODE-OF MODEL:E-CONFIG = ASSERT
   0 [: drop 1 CALL MODEL:AWAIT 0 ;] KEYLESS-TEXT$ CONFIG-SAYS
   c MODEL:CLOSE ;


: EMPTY-IMAGE ( n -- n ) s" image/png" s" " M MODEL:IMAGE+ ;
: TEXT-IMAGE ( n -- n ) s" text/plain" s" hello" M MODEL:IMAGE+ ;
: HIDDEN-IMAGE ( n -- n ) S\" text/\xE2\x80\xAEplain" s" hello" M MODEL:IMAGE+ ;


: INVALID-IMAGE ( -- )
   M MODEL:PARTS-RESET
   0 [: EMPTY-IMAGE ;]
   s" expected IMAGE+'s image bytes, found an empty text; pass the image file's bytes"
   CONFIG-SAYS
   0 [: TEXT-IMAGE ;]
   s" expected IMAGE+'s media type image/png, image/jpeg, image/webp or image/gif, found `text/plain`; pass one of those media types"
   CONFIG-SAYS
   0 [: HIDDEN-IMAGE ;]
   s" expected IMAGE+'s media type image/png, image/jpeg, image/webp or image/gif, found `text/U+202Eplain`; pass one of those media types"
   CONFIG-SAYS ;


\ The content of a request of the TEXT+ part "valid" and the CACHE-TEXT+ part
\ "kept".
: CACHED-CONTENT$ ( -- str )
   S\" [{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q},{\qtype\q:\qinput_text\q,\qtext\q:\qkept\q,\qprompt_cache_breakpoint\q:{\qmode\q:\qexplicit\q}}]" ;


\ The breakpoint member goes on the CACHE-TEXT+ part only.
: CACHE-TEXT ( -- )
   s" valid" PREP
   s" kept" M MODEL:CACHE-TEXT+
   M MODEL:JOURNAL-INPUT$
   S\" [{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q},{\qtype\q:\qinput_text\q,\qtext\q:\qkept\q}]"
   STR:CONTAINS? ASSERT
   M MODEL:CHAT drop
   MODEL-PEER:SENT$ CACHED-CONTENT$ STR:CONTAINS? ASSERT ;


: VALID-CHAT ( n -- n ) s" valid" PREP M MODEL:CHAT drop ;
: INVALID-SCHEMA ( -- )
   s" {bad" M MODEL:SCHEMA!
   [:
      0 [: VALID-CHAT ;]
      s" SCHEMA!'s schema 1:2: expected a member name or `}`, found `bad`; write the member's name in double quotes, or close the object with `}`"
      CONFIG-SAYS
   ;] QUIET
   SCHEMA$ M MODEL:SCHEMA! ;


: REPLIES ( -- )
   s" refusal" MODEL:E-REFUSED FAILS
   s" error" CHAT-ID-LINE s" MODEL:E-REFUSED status 200" SB-APPEND
   MODEL-PEER:REFUSAL$ BODY+ s"  in # ms" SB-APPEND
   s" response.completed" STREAMED-LOGGED
   LOG$ MODEL-PEER:REFUSAL$ STR:CONTAINS? 0= ASSERT
   s" length" MODEL:E-INCOMPLETE FAILS
   M MODEL:INCOMPLETE-REASON$ s" max_output_tokens" STR:= ASSERT
   s" warn" CHAT-ID-LINE
   s" MODEL:E-INCOMPLETE in # ms incomplete max_output_tokens" SB-APPEND
   CUT-TAIL PLACE+ SB-LOGGED
   s" filtered" MODEL:E-INCOMPLETE FAILS
   M MODEL:INCOMPLETE-REASON$ s" content_filter" STR:= ASSERT
   s" long-finish" MODEL:E-INCOMPLETE FAILS
   M MODEL:INCOMPLETE-REASON$ MODEL-PEER:LONG-FINISH$ STR:= ASSERT
   s" bad-content" MODEL:E-RESPONSE FAILS
   M MODEL:INCOMPLETE-REASON$ STR:LEN 0= ASSERT
   s" error" CHAT-ID-LINE s" MODEL:E-RESPONSE status 200" SB-APPEND
   MODEL-PEER:BAD-CONTENT$ BODY+ s"  in # ms" SB-APPEND
   s" response.completed" STREAMED-LOGGED
   s" note-first" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" note-last" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" phase-null" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" note-only" MODEL:E-RESPONSE FAILS
   s" answer-twice" MODEL:E-RESPONSE FAILS
   s" phase-other" MODEL:E-RESPONSE FAILS
   s" answer-other" MODEL:E-RESPONSE FAILS
   s" failed-server" MODEL:E-UNAVAILABLE FAILS
   s" warn" CHAT-ID-LINE
   s" MODEL:E-UNAVAILABLE status 200 code server_error: The server had an error. in # ms" SB-APPEND
   s" response.failed" STREAMED-LOGGED
   s" http-quota" MODEL:E-QUOTA FAILS
   s" error" s" MODEL:E-QUOTA status 429 code insufficient_quota: quota spent" CHAT-LOGGED
   s" http-credit" MODEL:E-QUOTA FAILS
   s" failed-size" MODEL:E-CAPACITY FAILS
   s" failed-other" MODEL:E-HTTP FAILS
   M MODEL:ERROR$ s" bad prompt" STR:= ASSERT
   s" error" CHAT-ID-LINE
   s" MODEL:E-HTTP status 200 code invalid_prompt: bad prompt in # ms" SB-APPEND
   s" response.failed" STREAMED-LOGGED
   s" error-event" MODEL:E-UNAVAILABLE FAILS
   M MODEL:ERROR$ s" The server had an error." STR:= ASSERT
   s" warn" CHAT-ID-LINE
   s" MODEL:E-UNAVAILABLE status 200 code server_error: The server had an error." SB-APPEND
   MODEL-PEER:FLAT-ERROR$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   PLACE+ SB-LOGGED
   s" error-nested" MODEL:E-UNAVAILABLE FAILS
   M MODEL:ERROR$ s" The server had an error." STR:= ASSERT
   s" error-null" MODEL:E-UNAVAILABLE FAILS
   M MODEL:ERROR$ s" Unable to verify model access right now. Please retry." STR:= ASSERT
   s" warn" CHAT-ID-LINE
   s" MODEL:E-UNAVAILABLE status 200: Unable to verify model access right now. Please retry." SB-APPEND
   MODEL-PEER:NULL-CODE$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   PLACE+ SB-LOGGED
   s" error-no-code" MODEL:E-UNAVAILABLE FAILS
   s" failed-null" MODEL:E-UNAVAILABLE FAILS
   s" error-quota" MODEL:E-QUOTA FAILS
   s" error" CHAT-ID-LINE
   s" MODEL:E-QUOTA status 200 code credit_balance_exhausted: You have no credits remaining. Add credits to continue using the API at https://platform.openai.com/settings/organization/billing/." SB-APPEND
   MODEL-PEER:SPENT$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   PLACE+ SB-LOGGED
   s" error-key" MODEL:E-KEY FAILS
   s" failed-key" MODEL:E-KEY FAILS
   s" error-rate" MODEL:E-UNAVAILABLE FAILS
   s" error-overloaded" MODEL:E-UNAVAILABLE FAILS
   s" big" PREP M MODEL:CHAT MODEL-PEER:BIG$ STR:= ASSERT
   s" http-bad" MODEL:E-HTTP FAILS
   M MODEL:HTTP-STATUS 400 = ASSERT
   M MODEL:ERROR$ s" bad request" STR:= ASSERT
   s" error" s" MODEL:E-HTTP status 400: bad request" CHAT-LOGGED
   CHAT M MODEL:ERROR$ STR:LEN 0= ASSERT
   0 [: drop s" http-text" PREP M MODEL:CHAT drop 0 ;]
   s" expected a generation model the provider serves, found `test-generation`; pass GENERATION-MODEL! or PURPOSE-MODEL! a model the provider serves: it answered status 404"
   CONFIG-SAYS
   M MODEL:HTTP-STATUS 404 = ASSERT
   M MODEL:ERROR$ s" model not found" STR:= ASSERT
   s" error" s" MODEL:E-CONFIG status 404: unknown configured model" CHAT-LOGGED
   0 [: drop s" http-no-model" PREP M MODEL:CHAT drop 0 ;]
   s" expected a generation model the provider serves, found `test-generation`; pass GENERATION-MODEL! or PURPOSE-MODEL! a model the provider serves: it answered status 403"
   CONFIG-SAYS
   M MODEL:HTTP-STATUS 403 = ASSERT
   s" error" s" MODEL:E-CONFIG status 403: unknown configured model" CHAT-LOGGED
   s" http-detail" MODEL:E-HTTP FAILS
   s" error" CHAT-LINE s" MODEL:E-HTTP status 422" SB-APPEND
   S\" {\qdetail\q:\qbad field\q}" BODY+ s"  in # ms" SB-APPEND PLACE+ SB-LOGGED
   s" forbidden" MODEL:E-KEY FAILS
   M MODEL:HTTP-STATUS 403 = ASSERT
   s" error" CHAT-LINE s" MODEL:E-KEY key service " SB-APPEND
   KEY-SERVICE$ SB-APPEND s" , account " SB-APPEND KEY-ACCOUNT$ SB-APPEND
   s" : rejected by the provider status 403 in # ms" SB-APPEND PLACE+ SB-LOGGED
   \ A fault before sending reports no earlier call's status: a builder's,
   \ and one in a chat call made again over the same parts.
   INVALID-IMAGE
   M MODEL:HTTP-STATUS 0= ASSERT
   s" forbidden" MODEL:E-KEY FAILS
   s" {bad" M MODEL:SCHEMA!
   [: CHAT-CODE MODEL:E-CONFIG = ASSERT ;] QUIET
   M MODEL:HTTP-STATUS 0= ASSERT
   SCHEMA$ M MODEL:SCHEMA!
   s" too-large" MODEL:E-CAPACITY FAILS
   M MODEL:HTTP-STATUS 400 = ASSERT
   s" warn" s" MODEL:E-CAPACITY status 400 code context_length_exceeded: Your input exceeds the context window of this model." CHAT-LOGGED
   s" oversized" MODEL:E-CAPACITY FAILS
   M MODEL:HTTP-STATUS 413 = ASSERT
   M MODEL:ERROR$ STR:LEN 0= ASSERT ;


\ A live reply with no usage is E-RESPONSE stated "no usage", and its line
\ names the model, the provider's URL and the missing usage.
: UNCOUNTED-REPLY ( -- )
   s" no-usage" PREP
   TIME:MONO-NS CHAT-NS !
   M [: dup MODEL:CHAT drop ;] catch {: code:n :}
   code REASON:TEXT$ {: said:str :}
   drop
   code MODEL:E-RESPONSE = ASSERT
   said s" no usage" T$=
   s" error" CHAT-ID-LINE s" MODEL:E-RESPONSE status 200" SB-APPEND
   MODEL-PEER:NO-USAGE$ BODY+ s"  in # ms no usage" SB-APPEND
   s" response.completed" STREAMED-LOGGED ;


\ A live reply whose usage counts no input token is E-RESPONSE.
: EMPTY-USAGE ( -- ) s" empty-usage" MODEL:E-RESPONSE FAILS ;


\ A stream that ends before the response ends the call; one that drops after
\ it does not.
: EARLY-ENDS ( -- )
   s" done-drop" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   M MODEL:HTTP-STATUS 200 = ASSERT
   s" early-drop" MODEL:E-TRANSPORT FAILS
   s" warn" CHAT-LINE s" MODEL:E-TRANSPORT in # ms curl 18: " SB-APPEND
   CUT+ NEW-CONNECTION+
   s" ; events keepalive=1; no output" SB-APPEND
   PLACE+ SB-LOGGED
   s" id-drop" MODEL:E-TRANSPORT FAILS
   s" warn" CHAT-ID-LINE s" MODEL:E-TRANSPORT in # ms curl 18: " SB-APPEND
   CUT+ NEW-CONNECTION+
   PRELUDE-EVENTS$ SB-APPEND s" ; first output after @ ms" SB-APPEND
   PLACE+ SB-LOGGED
   s" twice-drop" MODEL:E-TRANSPORT FAILS
   s" warn" CHAT-ID-LINE s" MODEL:E-TRANSPORT in # ms curl 18: " SB-APPEND
   CUT+ NEW-CONNECTION+
   s" ; events keepalive=2 response.created=1 response.in_progress=1; no output" SB-APPEND
   PLACE+ SB-LOGGED
   s" no-progress" MODEL:E-TRANSPORT FAILS
   s" warn" s" chat test-generation" MODEL-PEER:BASE-URL$ s" /responses resp_quiet" SB-LINE
   s" MODEL:E-TRANSPORT status 200" SB-APPEND
   S\" {\qid\q:\qresp_quiet\q,\qstatus\q:\qqueued\q,\qoutput\q:[]}" BODY+
   s"  in # ms; connection # new, HTTP/1.1, #" SB-APPEND CONNECTION-TAIL+
   s" ; events response.created=1; no output" SB-APPEND PLACE+ SB-LOGGED ;


\ SB holds the log line's text up to its code; the line has the unusable
\ reply's status 200, the size of its body s, its ms, then the tail and place.
: BODY-LOGGED ( str str -- )
   {: s:str tail:str :}
   s" MODEL:E-RESPONSE status 200" SB-APPEND s BODY+ s"  in # ms" SB-APPEND
   tail SB-APPEND PLACE+ SB-LOGGED ;


\ A reply the call cannot read is logged by its size, an event that is not
\ UTF-8 by its chunk's.
: UNREADABLE ( -- )
   s" plain-json" MODEL:E-RESPONSE FAILS
   s" error" CHAT-LINE MODEL-PEER:PLAIN$ s" " BODY-LOGGED
   s" bad-type" MODEL:E-RESPONSE FAILS
   s" error" CHAT-ID-LINE MODEL-PEER:BAD-TYPE$
   s" ; events response.created=1 response.in_progress=1; no output" BODY-LOGGED
   s" no-id" MODEL:E-RESPONSE FAILS
   s" error" CHAT-LINE MODEL-PEER:NO-ID$ s" ; events response.created=1; no output" BODY-LOGGED
   s" bad-utf8" MODEL:E-RESPONSE FAILS
   s" error" CHAT-ID-LINE
   S\" event: response.created\x0adata: {\qtype\q:\qresponse.created\q,\qsequence_number\q:0,\qresponse\q:{\qid\q:\qresp_1\q,\qstatus\q:\qqueued\q,\qoutput\q:[]}}\x0a\x0adata: \xff\x0a\x0a"
   s" ; events response.created=1; no output" BODY-LOGGED ;


\ A socket bound to a free loopback port.
: BOUND-FD ( -- n )
   $7F000001 TCP4:ADDRESS 0 TCP4:PORT TCP4:BIND
   MATCH TCP4:bind-result
      bound OF TCP4:LISTENER>N ENDOF
      failed OF TCP4:ERRNO>N drop FAIL -1 ENDOF
   ;MATCH ;

: PORT-OF ( n -- n )
   TCP4:>LISTENER TCP4:LOCAL
   MATCH TCP4:endpoint-result
      endpoint OF TCP4:PORT>N swap TCP4:ADDRESS>N drop ENDOF
      failed OF TCP4:ERRNO>N drop FAIL 0 ENDOF
   ;MATCH ;

: TCP4-OK ( TCP4:status -- )
   MATCH TCP4:status
      ok OF ENDOF
      failed OF TCP4:ERRNO>N drop FAIL ENDOF
   ;MATCH ;

: CLOSE-FD ( n -- ) TCP4:>LISTENER TCP4:CLOSE-LISTENER TCP4-OK ;

\ A loopback port nothing listens on: bound, then closed.
: CLOSED-PORT ( -- n )
   BOUND-FD {: fd:n :}
   fd PORT-OF
   fd CLOSE-FD ;

\ A loopback port whose listener n takes connections and accepts none.
: SILENT-PORT ( -- n n )
   BOUND-FD {: fd:n :}
   fd TCP4:>LISTENER 1 TCP4:LISTEN TCP4-OK
   fd fd PORT-OF ;


\ A rejected connection is the transport's failure, logged with libcurl's code
\ 7, its text and libcurl's message.
: REJECTED ( -- )
   SB-RESET s" http://127.0.0.1:" SB-APPEND CLOSED-PORT FMT:SB-INT
   SB$ {: a:str :}
   a STR:LEN 64 <= ASSERT
   a REJECTED-BASE 64 SPAN:MAKE SPAN:COPY a STR:LEN REJECTED-BASE-U !
   REJECTED-BASE$ M MODEL:BASE-URL!
   s" valid" MODEL:E-TRANSPORT FAILS
   MODEL-PEER:BASE-URL$ M MODEL:BASE-URL!
   s" warn" s" chat test-generation" REJECTED-BASE$ s" /responses" SB-LINE
   s" MODEL:E-TRANSPORT in # ms curl 7: " SB-APPEND 7 CURL:>CODE CURL:ERROR$ SB-APPEND
   s"  (*); connection #, request never sent" SB-APPEND PLACE+ SB-LOGGED ;


: CHAT-WORK ( -- )
   M MODEL:CHAT drop
   0 TASK:RETURN ;


: CANCELLED ( -- )
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF MODEL:E-CANCELLED = ASSERT ENDOF
   ;MATCH ;


\ Starts the hold scenario's call on the worker and waits until the peer has
\ sent its in_progress event.
: HOLD ( -- )
   s" hold" PREP
   ['] CHAT-WORK WORK-TASK TASK:ACTIVATE
   MODEL-PEER:AWAIT-HOLD ;


: CANCELLATION ( -- )
   HOLD
   M MODEL:CANCEL ASSERT
   CANCELLED
   M MODEL:CANCEL 0= ASSERT ;


\ The first CHAT has returned before STOP-READY is signalled. The worker
\ cannot begin either following call until the main task releases STOP-GO.
: STOP-WORK ( -- )
   CHAT-CODE {: first-code:n :}
   STOP-READY TASK:SIGNAL-SEM
   STOP-GO TASK:WAIT-SEM
   first-code 0<> if first-code throw then
   CHAT-CODE MODEL:E-CANCELLED = ASSERT
   EMBED-CODE MODEL:E-CANCELLED = ASSERT
   0 TASK:RETURN ;


\ A stop between calls rejects both following calls without a provider call.
: STOP-BETWEEN ( -- )
   s" valid" PREP
   0 STOP-READY TASK:SEMAPHORE-INIT
   0 STOP-GO TASK:SEMAPHORE-INIT
   ['] STOP-WORK WORK-TASK TASK:ACTIVATE
   STOP-READY TASK:WAIT-SEM
   MODEL-PEER:CALLS@ {: calls:n :}
   s" stopped-chat" PREP
   s" stopped-embed" INPUTS
   M MODEL:REQUEST-STOP
   M MODEL:CANCEL 0= ASSERT
   STOP-GO TASK:SIGNAL-SEM
   WORK-TASK TASK:JOIN MATCH result
      ok OF 0= ASSERT ENDOF
      err OF drop FAIL ENDOF
   ;MATCH
   MODEL-PEER:CALLS@ calls = ASSERT
   STOP-GO TASK:SEMAPHORE-DESTROY
   STOP-READY TASK:SEMAPHORE-DESTROY ;


: STOP-ACTIVE ( -- )
   HOLD
   M MODEL:REQUEST-STOP
   CANCELLED
   CHAT-CODE MODEL:E-CANCELLED = ASSERT ;


\ REQUEST-LAST in flight keeps the reply; the next CHAT sends nothing.
: LAST-ACTIVE ( -- )
   s" flex-gate" PREP M MODEL:START
   MODEL-PEER:AWAIT-HOLD
   M MODEL:REQUEST-LAST
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ {: calls:n :}
   s" valid" PREP CHAT-CODE MODEL:E-CANCELLED = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT ;


\ The count, asserted some and that count.
: SOME-IS ( option<n> n -- )
   {: want:n :}
   MATCH option
      none OF FAIL ENDOF
      some OF want = ASSERT ENDOF
   ;MATCH ;


\ The count, asserted none.
: NONE-IS ( option<n> -- )
   MATCH option
      none OF ENDOF
      some OF drop FAIL ENDOF
   ;MATCH ;


\ The last call's cache writes, asserted none in total and per lifetime.
: NO-WRITES ( -- )
   M MODEL:CACHE-WRITE-TOKENS NONE-IS
   M MODEL:CACHE-WRITE-30M-TOKENS NONE-IS
   M MODEL:CACHE-WRITE-12H-TOKENS NONE-IS ;


\ A reply whose usage details its cache writes answers them in total and per
\ lifetime; one whose usage gives none answers none.
: WRITE-COUNTS ( -- )
   s" usage" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   M MODEL:CACHE-WRITE-TOKENS 3 SOME-IS
   M MODEL:CACHE-WRITE-30M-TOKENS 1 SOME-IS
   M MODEL:CACHE-WRITE-12H-TOKENS 2 SOME-IS
   s" unwritten" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   M MODEL:CACHED-TOKENS 4 = ASSERT
   NO-WRITES ;


\ A call stopped before its request reports no counts, not the last reply's.
: STOPPED-COUNTS ( -- )
   s" usage" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   M MODEL:INPUT-TOKENS 11 = ASSERT
   M MODEL:OUTPUT-TOKENS 6 = ASSERT
   M MODEL:REASONING-TOKENS 2 = ASSERT
   M MODEL:CACHE-WRITE-TOKENS 3 SOME-IS
   M MODEL:REQUEST-STOP
   CHAT-CODE MODEL:E-CANCELLED = ASSERT
   M MODEL:INPUT-TOKENS 0 = ASSERT
   M MODEL:CACHED-TOKENS 0 = ASSERT
   M MODEL:OUTPUT-TOKENS 0 = ASSERT
   M MODEL:REASONING-TOKENS 0 = ASSERT
   NO-WRITES ;


\ A reply rejected after its usage was read reports that usage.
: REJECTED-COUNTS ( -- )
   s" incomplete-usage" MODEL:E-INCOMPLETE FAILS
   M MODEL:INPUT-TOKENS 11 = ASSERT
   M MODEL:CACHED-TOKENS 4 = ASSERT
   M MODEL:OUTPUT-TOKENS 6 = ASSERT
   M MODEL:REASONING-TOKENS 2 = ASSERT ;


\ The vector is three binary32 values with these bits.
: VECTOR-IS ( str n n n -- )
   {: s:str x:n y:n z:n :}
   s STR:LEN 12 = ASSERT
   s STR:DATA F32-BUF:LOAD x = ASSERT
   s STR:DATA 4 + F32-BUF:LOAD y = ASSERT
   s STR:DATA 8 + F32-BUF:LOAD z = ASSERT ;


: EMBEDDINGS ( -- )
   s" one" INPUTS
   s" two" M MODEL:INPUT+
   M MODEL:EMBED
   0 M MODEL:VECTOR@ $3DCCCCCD $3E4CCCCD $3E99999A VECTOR-IS
   1 M MODEL:VECTOR@ $3ECCCCCD $3F000000 $3F19999A VECTOR-IS ;


\ Finishes the request for `text` with JOURNAL-INPUT$.
: PREPARE ( str -- ) PREP M MODEL:JOURNAL-INPUT$ drop ;


\ With no journal, CHAT sends the request JOURNAL-INPUT$ finished once and
\ consumes it: a second CHAT has no request and is E-STATE. EMBED, PURPOSE! and
\ SYSTEM! discard a finished request, so the CHAT after them is E-STATE too.
: PREPARED-CHAT ( -- )
   MODEL-PEER:CALLS@ {: before:n :}
   s" valid" PREPARE
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   CHAT-CODE MODEL:E-STATE = ASSERT
   s" valid" PREPARE
   s" x" INPUTS M MODEL:EMBED
   CHAT-CODE MODEL:E-STATE = ASSERT
   s" valid" PREPARE
   s" assemble" M MODEL:PURPOSE!
   CHAT-CODE MODEL:E-STATE = ASSERT
   s" valid" PREPARE
   s" Read source evidence." M MODEL:SYSTEM!
   CHAT-CODE MODEL:E-STATE = ASSERT ;


: START-CODE ( -- n ) 0 [: drop M MODEL:START 0 ;] CODE-OF ;
: AWAIT-CODE ( -- n ) 0 [: drop M MODEL:AWAIT 0 ;] CODE-OF ;
: CONTENT-CODE ( -- n ) 0 [: drop M MODEL:CONTENT$ drop 0 ;] CODE-OF ;
: STATE-IS ( n [ n -- n ] -- ) CODE-OF MODEL:E-STATE = ASSERT ;
: SERVE-CODE ( -- n ) 0 [: drop M MODEL:SERVE drop 0 ;] CODE-OF ;
\ The longest one wait between tries; a transfer's bytes or end wake the
\ task sooner.
100 constant SERVE-WAIT-MS
: SERVE-PAUSE ( -- ) SERVE-WAIT-MS >MS TASK:WAIT-MS drop ;


: SERVED ( ^MODEL:call -- )
   {: c:^ :}
   begin c MODEL:SERVE 0= while
      SERVE-PAUSE
   repeat ;


\ START sends the request JOURNAL-INPUT$ finished, else the one built since
\ PARTS-RESET; CONTENT$ reads only the chat AWAIT last ended.
: STARTED-CALLS ( -- )
   CHAT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   AWAIT-CODE MODEL:E-STATE = ASSERT
   s" valid" PREPARE
   AWAIT-CODE MODEL:E-STATE = ASSERT
   CONTENT-CODE MODEL:E-STATE = ASSERT
   MODEL-PEER:CALLS@ {: before:n :}
   M MODEL:START M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   s" valid" PREP
   M MODEL:START M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 2 + = ASSERT
   s" one" INPUTS
   s" two" M MODEL:INPUT+
   M MODEL:START-EMBED M MODEL:AWAIT
   0 M MODEL:VECTOR@ $3DCCCCCD $3E4CCCCD $3E99999A VECTOR-IS
   1 M MODEL:VECTOR@ $3ECCCCCD $3F000000 $3F19999A VECTOR-IS
   CONTENT-CODE MODEL:E-STATE = ASSERT ;


\ A started call rejects the words that send, prepare, set or close it, and
\ CONTENT$; CANCEL cuts it, so AWAIT throws E-CANCELLED at once.
: HELD-START ( -- )
   s" hold" PREP M MODEL:START MODEL-PEER:AWAIT-HOLD
   START-CODE MODEL:E-STATE = ASSERT
   0 [: drop M MODEL:START-EMBED 0 ;] STATE-IS
   CHAT-CODE MODEL:E-STATE = ASSERT
   EMBED-CODE MODEL:E-STATE = ASSERT
   0 [: drop M MODEL:JOURNAL-INPUT$ drop 0 ;] STATE-IS
   CONTENT-CODE MODEL:E-STATE = ASSERT
   0 [: drop s" Read source evidence." M MODEL:SYSTEM! 0 ;] STATE-IS
   0 [: drop s" assemble" M MODEL:PURPOSE! 0 ;] STATE-IS
   0 [: drop M MODEL:CLOSE 0 ;] STATE-IS
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   CONTENT-CODE MODEL:E-STATE = ASSERT
   AWAIT-CODE MODEL:E-STATE = ASSERT ;


\ A fault before the transfer lands the call in START, which still returns;
\ AWAIT throws it.
: LANDED-START ( -- )
   SERVICE$ s" missing" M MODEL:API-KEY!
   MODEL-PEER:CALLS@ {: calls:n :}
   s" valid" PREP M MODEL:START
   M MODEL:CANCEL 0= ASSERT
   START-CODE MODEL:E-STATE = ASSERT
   AWAIT-CODE MODEL:E-KEY = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   FIXTURE-KEY ;


\ A provider's rejection of a started chat or embed is AWAIT's fault, the code
\ CHAT or EMBED throws for it, and leaves no content of the chat before it.
: FAILED-START ( -- )
   s" too-large" PREP CHAT-CODE {: c:n :}
   c MODEL:E-CAPACITY = ASSERT
   CHAT
   s" too-large" PREP M MODEL:START
   AWAIT-CODE c = ASSERT
   CONTENT-CODE MODEL:E-STATE = ASSERT
   CHAT
   s" too-large" INPUTS M MODEL:START-EMBED
   AWAIT-CODE MODEL:E-CAPACITY = ASSERT
   CONTENT-CODE MODEL:E-STATE = ASSERT ;


create KEPT 65536 allot    \ the request body the peer received before a resend
variable KEPT-U
: KEPT$ ( -- str ) KEPT KEPT-U @ >str ;
\ Keeps the body of the last request the peer received.
: KEEP-SENT ( -- )
   MODEL-PEER:SENT$ {: a:str :}
   a KEPT 65536 SPAN:MAKE SPAN:COPY a STR:LEN KEPT-U ! ;
\ The peer received the body it received before the resend.
: SENT-AGAIN ( -- ) MODEL-PEER:SENT$ KEPT$ STR:= ASSERT ;
: RETRY ( -- ) s" retry" M MODEL:PURPOSE! ;


\ The chat request built under RETRY, which the peer answers as `scenario`,
\ throws `code`; then RETRY and CHAT send the same body once more, and the
\ peer's reply to it is returned.
: RESENT ( str n -- )
   {: s:str code:n :}
   MODEL-PEER:CALLS@ {: before:n :}
   s MODEL-PEER:FAIL-NEXT
   CHAT-CODE code = ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   KEEP-SENT
   RETRY M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 2 + = ASSERT
   SENT-AGAIN ;


\ A chat that faults keeps its request, finished by JOURNAL-INPUT$ or built,
\ whether the provider answered with an error or cut the stream: PURPOSE! and
\ CHAT send it again byte for byte, and the chat that succeeds uses it up. A
\ key fault sends nothing, so its resend is the one request the peer receives.
: FAILED-RESENT ( -- )
   RETRY s" valid" PREPARE s" http-error" MODEL:E-UNAVAILABLE RESENT
   CHAT-CODE MODEL:E-STATE = ASSERT
   RETRY s" valid" PREP s" early-drop" MODEL:E-TRANSPORT RESENT
   CHAT-CODE MODEL:E-STATE = ASSERT
   SERVICE$ s" missing" M MODEL:API-KEY!
   MODEL-PEER:CALLS@ {: before:n :}
   RETRY s" valid" PREP CHAT-CODE MODEL:E-KEY = ASSERT
   MODEL-PEER:CALLS@ before = ASSERT
   FIXTURE-KEY
   RETRY M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT ;


\ A failing send's line names the work by the call's note, before its code;
\ the note changes no request the peer receives.
: NOTED-FAILURE ( -- )
   CHAT KEEP-SENT
   s" job 7 extract step-3" M MODEL:LOG-NOTE!
   CHAT SENT-AGAIN
   s" http-bad" MODEL:E-HTTP FAILS
   s" error" CHAT-LINE s" job 7 extract step-3" PLACE-NOTE
   s" MODEL:E-HTTP status 400: bad request in # ms" SB-APPEND PLACE+ SB-LOGGED
   s" " M MODEL:LOG-NOTE! ;


\ A negative resend wait is rejected.
: NEGATIVE-WAIT ( n -- n ) -1 M MODEL:RESEND-WAIT! ;
: NEGATIVE-SETTINGS ( -- )
   0 [: NEGATIVE-WAIT ;]
   s" expected RESEND-WAIT!'s ms of 0 or more, found `-1`; pass the ms to rest before a resend, or 0 for none"
   CONFIG-SAYS ;


\ SERVE rejects a call not started; a started call answers true once it lands
\ and again until AWAIT ends it, and a fault before the transfer lands it.
: SERVED-CALL ( -- )
   CHAT
   SERVE-CODE MODEL:E-STATE = ASSERT
   s" valid" PREPARE
   SERVE-CODE MODEL:E-STATE = ASSERT
   MODEL-PEER:CALLS@ {: before:n :}
   M MODEL:START M SERVED
   M MODEL:SERVE ASSERT
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   SERVE-CODE MODEL:E-STATE = ASSERT
   SERVICE$ s" missing" M MODEL:API-KEY!
   s" valid" PREP M MODEL:START
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-KEY = ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   FIXTURE-KEY ;


: SERVE-WORK ( -- ) M MODEL:SERVE drop 0 TASK:RETURN ;
: AWAIT-WORK ( -- ) M MODEL:AWAIT 0 TASK:RETURN ;


\ The work task's run ended with E-STATE.
: STATE-WORK ( -- )
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF MODEL:E-STATE = ASSERT ENDOF
   ;MATCH ;


\ SERVE and AWAIT of a started call are E-STATE on a task that did not start
\ it; its starter then lands, ends and closes it.
: STARTER-ONLY ( -- )
   MODEL-PEER:CALLS@ {: before:n :}
   s" valid" PREP M MODEL:START
   ['] SERVE-WORK WORK-TASK TASK:ACTIVATE STATE-WORK
   ['] AWAIT-WORK WORK-TASK TASK:ACTIVATE STATE-WORK
   M SERVED
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   M MODEL:CLOSE ;


\ SERVE never waits for a held stream; after CANCEL the call lands and AWAIT
\ throws E-CANCELLED.
: HELD-SERVE ( -- )
   s" hold" PREP M MODEL:START MODEL-PEER:AWAIT-HOLD
   M MODEL:SERVE 0= ASSERT
   M MODEL:SERVE 0= ASSERT
   M MODEL:CANCEL ASSERT
   M SERVED
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SERVE-CODE MODEL:E-STATE = ASSERT ;


: START-CHAT ( str ^MODEL:call -- )
   {: s:str c:^ :}
   c MODEL:PARTS-RESET
   s c MODEL:TEXT+
   c MODEL:START ;


\ Bit i is set once call i's SERVE has answered true.
variable LANDED
: SERVE-BIT ( n -- ) {: i:n :} i CALL MODEL:SERVE if LANDED @ 1 i lshift or LANDED ! then ;


\ Serves calls 0 to 3 once each. True once calls 1, 2 and 3 have each answered
\ true, whatever the held call 0 did; a landed call 0 FAILs at MANY-CALLS's cancel.
: ROUND ( -- bool )
   0 SERVE-BIT 1 SERVE-BIT 2 SERVE-BIT 3 SERVE-BIT
   LANDED @ 14 and 14 = ;


: ROUNDS ( -- )
   0 LANDED !
   begin ROUND 0= while
      SERVE-PAUSE
   repeat ;


\ One task serves four started calls in rounds: three land while the held one
\ stays out, and each ends with its own result.
: MANY-CALLS ( -- )
   1 SETUP-CALL 2 SETUP-CALL 3 SETUP-CALL
   MODEL-PEER:CALLS@ {: before:n :}
   s" hold" M START-CHAT MODEL-PEER:AWAIT-HOLD
   s" valid" 1 CALL START-CHAT
   2 CALL MODEL:INPUT-RESET
   s" one" 2 CALL MODEL:INPUT+
   s" two" 2 CALL MODEL:INPUT+
   2 CALL MODEL:START-EMBED
   s" valid" 3 CALL START-CHAT
   ROUNDS
   M MODEL:CANCEL ASSERT
   M SERVED
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   1 CALL MODEL:AWAIT
   1 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   2 CALL MODEL:AWAIT
   0 2 CALL MODEL:VECTOR@ $3DCCCCCD $3E4CCCCD $3E99999A VECTOR-IS
   1 2 CALL MODEL:VECTOR@ $3ECCCCCD $3F000000 $3F19999A VECTOR-IS
   3 CALL MODEL:AWAIT
   3 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 4 + = ASSERT
   1 CALL MODEL:CLOSE 2 CALL MODEL:CLOSE 3 CALL MODEL:CLOSE ;


\ A reply spoiled mid-stream is the served call's fault, the code CHAT throws.
: SPOILED-SERVE ( -- )
   s" bad-utf8" PREP CHAT-CODE {: c:n :}
   c MODEL:E-RESPONSE = ASSERT
   s" bad-utf8" PREP M MODEL:START M SERVED
   AWAIT-CODE c = ASSERT
   CONTENT-CODE MODEL:E-STATE = ASSERT ;


\ A malformed embeddings reply fails the call and leaves no vectors.
: EMBED-ERROR ( str -- )
   INPUTS
   EMBED-CODE MODEL:E-RESPONSE = ASSERT
   VECTOR-CODE MODEL:E-STATE = ASSERT ;

\ EMBED-ERROR, the call's E-RESPONSE stated with the text want.
: EMBED-SAYS ( str str -- )
   {: s:str want:str :}
   s INPUTS
   M [: dup MODEL:EMBED ;] catch {: code:n :}
   code REASON:TEXT$ {: said:str :}
   drop
   code MODEL:E-RESPONSE = ASSERT
   said want T$=
   VECTOR-CODE MODEL:E-STATE = ASSERT ;


\ An escaped base64 vector reads as the plain one; a short, long, malformed,
\ NaN or infinite one fails the call, a short or long one stating its length.
: BASE64-CASES ( -- )
   s" escaped" INPUTS
   M MODEL:EMBED
   0 M MODEL:VECTOR@ $3DCCCCCD $3E4CCCCD $3E99999A VECTOR-IS
   s" b64-short"
   s" expected a vector of 3 components (12 bytes), found 8 bytes" EMBED-SAYS
   s" b64-long"
   s" expected a vector of 3 components (12 bytes), found 16 bytes" EMBED-SAYS
   s" b64-bad" EMBED-ERROR
   s" b64-nan" EMBED-ERROR
   s" b64-inf" EMBED-ERROR ;


\ A short or long vector fails the call stating both lengths, which its line
\ names too.
: SHORT-SAYS$ ( -- str ) s" expected a vector of 3 components, found 2" ;
: BAD-VECTORS ( -- )
   s" wrong-dims" SHORT-SAYS$ EMBED-SAYS
   s" error" EMBED-LINE s" MODEL:E-RESPONSE status 200" SB-APPEND
   S\" {\qobject\q:\qlist\q,\qdata\q:[{\qembedding\q:[0.1,0.2],\qindex\q:0}]}" BODY+
   s"  in # ms " SB-APPEND SHORT-SAYS$ SB-APPEND PLACE+ SB-LOGGED
   s" long-dims" s" expected a vector of 3 components, found 4" EMBED-SAYS
   s" wrong-index" INPUTS
   EMBED-CODE MODEL:E-RESPONSE = ASSERT ;


\ The provider's rejection for size fails the call with its status.
: EMBED-TOO-LARGE ( -- )
   s" too-large" INPUTS
   EMBED-CODE MODEL:E-CAPACITY = ASSERT
   M MODEL:HTTP-STATUS 400 = ASSERT
   s" too-long" INPUTS
   EMBED-CODE MODEL:E-CAPACITY = ASSERT
   0 [: s" " INPUTS ;] CODE-OF MODEL:E-CONFIG = ASSERT
   M MODEL:HTTP-STATUS 0= ASSERT ;


\ An embed with no input is E-CONFIG.
: NO-INPUT-EMBED ( -- )
   M MODEL:INPUT-RESET
   0 [: drop M MODEL:EMBED 0 ;]
   s" expected at least one input, found `0`; add each text to embed with INPUT+"
   CONFIG-SAYS ;


\ An embed the provider fails keeps its inputs: EMBED sends the same body
\ again.
: EMBED-RESENT ( -- )
   s" x" INPUTS
   s" http-error" MODEL-PEER:FAIL-NEXT
   EMBED-CODE MODEL:E-UNAVAILABLE = ASSERT
   KEEP-SENT
   EMBED-CODE 0= ASSERT
   SENT-AGAIN ;


\ A 16 KiB input reaches the provider whole; VECTOR@ takes an input's index,
\ INPUT+ no empty text; past MODEL:INPUT-MAX an OpenAI call sends nothing.
: INPUT-BOUNDS ( -- )
   PAD PAD-U XS
   M MODEL:INPUT-RESET
   PAD-U INPUT-LEN drop
   M MODEL:EMBED
   0 M MODEL:VECTOR@ PAD-U s>f F32:NARROW 0 0 VECTOR-IS
   0 [: drop 1 M MODEL:VECTOR@ drop 0 ;]
   s" expected VECTOR@'s index of 0 or more below the input count 1, found `1`; pass the index of an input INPUT+ added"
   CONFIG-SAYS
   M MODEL:INPUT-RESET
   0 [: INPUT-LEN ;]
   s" expected INPUT+'s input, found an empty text; pass a text of 1 byte or more"
   CONFIG-SAYS
   MODEL:INPUT-MAX 1+ 0 ?do 1 INPUT-LEN drop loop
   MODEL-PEER:CALLS@ {: calls:n :}
   EMBED-CODE MODEL:E-CAPACITY = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT ;


\ A call of MODEL:INPUT-MAX inputs reaches the provider in one request, and
\ each input's vector is read by its index.
: INPUT-MAX-EMBED ( -- )
   M MODEL:INPUT-RESET
   MODEL:INPUT-MAX 0 ?do s" y" M MODEL:INPUT+ loop
   MODEL-PEER:CALLS@ {: calls:n :}
   M MODEL:EMBED
   MODEL-PEER:CALLS@ calls 1+ = ASSERT
   MODEL:INPUT-MAX 0 ?do
      i M MODEL:VECTOR@ i s>f F32:NARROW 0 0 VECTOR-IS
   loop ;


\ The vector is the WIDE-VECTOR components, 0 up, as binary32 values.
: WIDE-IS ( str -- )
   {: s:str :}
   s STR:LEN MODEL-PEER:WIDE-DIMS 4 * = ASSERT
   MODEL-PEER:WIDE-DIMS 0 ?do
      s STR:DATA i 4 * + F32-BUF:LOAD i s>f F32:NARROW = ASSERT
   loop ;


\ The embeds that follow run at three.
: DIMS-BOUNDS ( -- )
   0 [: DIMS ;]
   s" expected an embedding dimension count of 1 or more, found `0`; pass the length of the model's vectors"
   CONFIG-SAYS
   1 DIMS drop
   MODEL-PEER:WIDE-DIMS DIMS drop
   s" wide" INPUTS
   M MODEL:EMBED
   0 M MODEL:VECTOR@ WIDE-IS
   3 DIMS drop ;


\ An empty generation model is rejected naming the setting.
: EMPTY-GENERATION ( n -- n ) s" " M MODEL:GENERATION-MODEL! ;
: GENERATION-REJECTED ( -- )
   0 [: EMPTY-GENERATION ;]
   s" expected GENERATION-MODEL!'s model, found an empty text; pass a text of 1 byte or more"
   CONFIG-SAYS ;


\ The call answers the embedding model it was last given.
: EMBEDDING-NAMED ( -- )
   s" named-embedding" 3 UNTIMED M MODEL:EMBEDDING-MODEL!
   M MODEL:EMBEDDING-MODEL$ s" named-embedding" STR:= ASSERT
   3 DIMS drop
   M MODEL:EMBEDDING-MODEL$ s" test-embedding" STR:= ASSERT ;


\ Rejected bases: another scheme, no host, a blank, a trailing slash, and
\ userinfo, a query or a fragment, which could carry a credential.
: FTP-BASE ( n -- n ) s" ftp://x" M MODEL:BASE-URL! ;
: BARE-BASE ( n -- n ) s" http://" M MODEL:BASE-URL! ;
: BLANK-BASE ( n -- n ) s" http://x y" M MODEL:BASE-URL! ;
: SLASH-BASE ( n -- n ) s" http://x/" M MODEL:BASE-URL! ;
: USER-BASE ( n -- n ) s" https://user:token@x" M MODEL:BASE-URL! ;
: KEY-BASE ( n -- n ) s" https://host/v1?key=SECRETKEY" M MODEL:BASE-URL! ;
: FRAGMENT-BASE ( n -- n ) s" https://u:p@host/v1#k=S" M MODEL:BASE-URL! ;
: HASH-USER-BASE ( n -- n ) s" https://user:SECRET#@host" M MODEL:BASE-URL! ;
: QUERY-AT-BASE ( n -- n ) s" https://host/v1?email=me@example.com&key=SECRET" M MODEL:BASE-URL! ;
: USER-OLLAMA ( n -- n ) s" http://user:token@x/api/embed" s" bge-m3" s" bge-m3" 3 60000 M MODEL:OLLAMA! ;
: BASES ( -- )
   0 [: FTP-BASE ;] CODE-OF MODEL:E-CONFIG = ASSERT
   0 [: BARE-BASE ;] CODE-OF MODEL:E-CONFIG = ASSERT
   0 [: BLANK-BASE ;] CODE-OF MODEL:E-CONFIG = ASSERT
   0 [: SLASH-BASE ;] CODE-OF MODEL:E-CONFIG = ASSERT
   0 [: USER-BASE ;]
   s" expected BASE-URL!'s http or https base with no trailing slash, userinfo, query or fragment, found `https://<redacted>@x`; pass the provider's base, as https://api.openai.com/v1, or an empty text for OpenAI's"
   CONFIG-SAYS
   0 [: KEY-BASE ;]
   s" expected BASE-URL!'s http or https base with no trailing slash, userinfo, query or fragment, found `https://host/v1?<redacted>`; pass the provider's base, as https://api.openai.com/v1, or an empty text for OpenAI's"
   CONFIG-SAYS
   0 [: FRAGMENT-BASE ;]
   s" expected BASE-URL!'s http or https base with no trailing slash, userinfo, query or fragment, found `https://<redacted>@host/v1#<redacted>`; pass the provider's base, as https://api.openai.com/v1, or an empty text for OpenAI's"
   CONFIG-SAYS
   0 [: HASH-USER-BASE ;]
   s" expected BASE-URL!'s http or https base with no trailing slash, userinfo, query or fragment, found `https://<redacted>@<redacted>`; pass the provider's base, as https://api.openai.com/v1, or an empty text for OpenAI's"
   CONFIG-SAYS
   0 [: QUERY-AT-BASE ;]
   s" expected BASE-URL!'s http or https base with no trailing slash, userinfo, query or fragment, found `https://<redacted>@<redacted>`; pass the provider's base, as https://api.openai.com/v1, or an empty text for OpenAI's"
   CONFIG-SAYS
   0 [: USER-OLLAMA ;]
   s" expected OLLAMA!'s http or https endpoint with no trailing slash, userinfo, query or fragment, found `http://<redacted>@x/api/embed`; pass the Ollama server's embed URL, as http://localhost:11434/api/embed"
   CONFIG-SAYS ;


\ A hit requires the stored journal input, so a hit is that exact request.
: JOURNAL-GET ( n str ^VEC:vector<u8> -- bool )
   {: ctx:n input:str out:^ :}
   JOURNAL-READY @ 0= if false exit then
   input JOURNAL-INPUT JOURNAL-INPUT-U @ >str STR:= ASSERT
   JOURNAL-RECORD JOURNAL-RECORD-U @ >str out VEC:APPEND
   true ;


: JOURNAL-PUT ( n str str -- )
   {: ctx:n input:str record:str :}
   JOURNAL-READY @ 0= ASSERT
   input STR:LEN 32768 <= record STR:LEN 65536 <= and ASSERT
   input JOURNAL-INPUT 32768 SPAN:MAKE SPAN:COPY
   input STR:LEN JOURNAL-INPUT-U !
   record JOURNAL-RECORD 65536 SPAN:MAKE SPAN:COPY
   record STR:LEN JOURNAL-RECORD-U !
   true JOURNAL-READY ! ;


\ A journal that never hits and keeps the last input and record put.
: CAPTURE-GET ( n str ^VEC:vector<u8> -- bool ) drop drop drop false ;


: CAPTURE-PUT ( n str str -- )
   {: ctx:n input:str record:str :}
   input STR:LEN 32768 <= record STR:LEN 65536 <= and ASSERT
   input JOURNAL-INPUT 32768 SPAN:MAKE SPAN:COPY
   input STR:LEN JOURNAL-INPUT-U !
   record JOURNAL-RECORD 65536 SPAN:MAKE SPAN:COPY
   record STR:LEN JOURNAL-RECORD-U ! ;


: CAPTURE ( -- )
   0 [: CAPTURE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   0 JOURNAL-RECORD-U ! ;
: RECORD$ ( -- str ) JOURNAL-RECORD JOURNAL-RECORD-U @ >str ;
: INPUT$ ( -- str ) JOURNAL-INPUT JOURNAL-INPUT-U @ >str ;


\ The value of the journal record's usage member `key`.
: USAGE ( str -- JSON:value )
   {: key:str :}
   RECORD$ s" usage" MEMBER key FOUND ;


: STR-IS ( JSON:value str -- ) JSON:STRING= ASSERT ;
: INT-IS ( JSON:value n -- )
   {: v want:n :}
   v JSON:TEXT$ want FMT:INT$ STR:= ASSERT ;
: NULL-IS ( JSON:value -- ) JSON:NULL? ASSERT ;


\ A recorder that numbers what it records from 1, keeps the last record
\ and the last rejected id; with RECORDER-FAIL set, recording throws E-RECORDER.
-9960 constant E-RECORDER        \ this file's own fixture rejection, outside every lib block
create RECORDER-TEXT 65536 allot
variable RECORDER-U
variable RECORDS-MADE
variable REJECTED-ID
variable RECORDER-FAIL


: TEST-RECORD ( n str -- n )
   {: ctx:n record:str :}
   RECORDER-FAIL @ if E-RECORDER throw then
   record STR:LEN 65536 <= ASSERT
   record RECORDER-TEXT 65536 SPAN:MAKE SPAN:COPY
   record STR:LEN RECORDER-U !
   1 RECORDS-MADE +!
   RECORDS-MADE @ ;


: TEST-REJECT ( n n -- ) nip REJECTED-ID ! ;
: TEST-RECORDER ( -- ) 0 [: TEST-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER! ;
: RECORDER$ ( -- str ) RECORDER-TEXT RECORDER-U @ >str ;
\ The value of the last record's member `key`.
: RECORDED ( str -- JSON:value ) {: key:str :} RECORDER$ key MEMBER ;
: BLANK-PURPOSE ( n -- n ) s"  " M MODEL:PURPOSE! ;
: PURPOSE ( -- ) s" assemble" M MODEL:PURPOSE! ;
\ The first generation record's prefix hash, 64 hex digits.
create HASH 64 allot
: KEEP-HASH ( str -- )
   {: s:str :}
   s HASH 64 SPAN:MAKE SPAN:COPY s STR:LEN 64 = ASSERT ;


\ Signals LOCK-ENTERED, then waits, as on a database lock, until halted.
: LOCK-WAIT ( -- )
   LOCK-ENTERED TASK:SIGNAL-SEM
   begin TASK:PAUSE TASK:WAIT again ;


variable LOCK-RUNS    \ the runs of a locked callback begun
variable LOCK-ENDS    \ the runs of a locked callback ended


\ A locked callback's first run waits as LOCK-WAIT does, where a halt cuts
\ it; a later one halts its own task, the worker, and pauses, where only a
\ deferred halt lets it end.
: LOCK-ONCE ( -- )
   1 LOCK-RUNS +!
   LOCK-RUNS @ 1 = if LOCK-WAIT else WORK-TASK TASK:HALT TASK:PAUSE then
   1 LOCK-ENDS +! ;


: LOCKED-PUT ( n str str -- ) drop drop drop LOCK-ONCE ;
: LOCKED-RECORD ( n str -- n ) drop drop LOCK-ONCE 1 ;


\ The locked callback ran twice, the second run to its end.
: RAN-OWED ( -- )
   LOCK-RUNS @ 2 = ASSERT
   LOCK-ENDS @ 1 = ASSERT ;


\ A halt of the worker's chat while a locked callback waits ends it, the
\ callback cut; the call still owes that run; the worker then runs next, the
\ call's AWAIT or CLOSE.
: LOCK-HALTED ( [ -- ] -- )
   {: next :}
   0 LOCK-RUNS ! 0 LOCK-ENDS !
   ['] CHAT-WORK WORK-TASK TASK:ACTIVATE
   LOCK-ENTERED TASK:WAIT-SEM
   WORK-TASK TASK:HALT
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF drop ENDOF
   ;MATCH
   LOCK-RUNS @ 1 = ASSERT
   LOCK-ENDS @ 0= ASSERT
   next WORK-TASK TASK:ACTIVATE ;


\ AWAIT, halted while it runs the owed callback, ends the run, then throws
\ E-CANCELLED; CLOSE runs nothing more.
: AWAITED ( -- )
   ['] AWAIT-WORK LOCK-HALTED
   CANCELLED
   RAN-OWED
   M MODEL:CLOSE
   RAN-OWED ;


: CLOSE-WORK ( -- ) M MODEL:CLOSE 0 TASK:RETURN ;


\ CLOSE with no AWAIT, halted while it runs the owed callback, ends the run.
: CLOSED ( -- )
   ['] CLOSE-WORK LOCK-HALTED
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH
   RAN-OWED ;


\ A halt while the journal put waits, the recorder having returned: the owed
\ run puts again and records nothing more.
: PUT-HALT ( -- )
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   0 [: CAPTURE-GET ;] [: LOCKED-PUT ;] M MODEL:JOURNAL!
   TEST-RECORDER
   RECORDS-MADE @ {: records:n :}
   PURPOSE s" valid" PREP
   AWAITED
   RECORDS-MADE @ records 1+ = ASSERT
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


: LOCKED-RECORDER ( -- )
   0 [: LOCKED-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER! ;


\ A halt while the recorder waits.
: RECORD-HALT ( -- )
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   LOCKED-RECORDER
   PURPOSE s" valid" PREP
   AWAITED
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


\ A halt while the recorder waits, the call then closed with no AWAIT.
: RECORD-HALT-CLOSED ( -- )
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   LOCKED-RECORDER
   PURPOSE s" valid" PREP
   CLOSED
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


: LOCKED-CAPTURE ( n str str -- ) CAPTURE-PUT LOCK-ONCE ;


\ A halt while a rejection's journal put waits: the owed put journals the
\ send's rejection, not the cut.
: REJECTION-PUT-HALT ( -- )
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   0 [: CAPTURE-GET ;] [: LOCKED-CAPTURE ;] M MODEL:JOURNAL!
   PURPOSE s" too-large" PREP
   AWAITED
   RECORD$ s" rejection" MEMBER s" capacity" STR-IS
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


\ A locked recorder whose run again after the cut throws E-RECORDER.
: FAILING-RECORD ( n str -- n )
   drop drop
   LOCK-RUNS @ 0<> if E-RECORDER throw then
   LOCK-ONCE 1 ;


\ Starts a served call whose recorder a halt cuts, its run again failing,
\ then runs the worker's next.
: RECORD-FAILED ( [ -- ] -- )
   {: next :}
   0 [: FAILING-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   PURPOSE s" valid" PREP
   next LOCK-HALTED ;


\ AWAIT, its recorder failing when run again, still throws E-CANCELLED;
\ RECORD-FAULT holds the recorder's fault.
: RECORD-FAULT-AWAITED ( -- )
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   ['] AWAIT-WORK RECORD-FAILED
   CANCELLED
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   M MODEL:CLOSE
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


\ CLOSE with no AWAIT, its recorder failing when run again, frees the call,
\ then throws the recorder's fault.
: RECORD-FAULT-CLOSED ( -- )
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   ['] CLOSE-WORK RECORD-FAILED
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF E-RECORDER = ASSERT ENDOF
   ;MATCH
   M MODEL:OPEN M MODEL:CLOSE
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


: STATED$ ( -- str ) s" cannot open the record store" ;
\ A recorder that throws E-RECORDER with a text, as a failing store does.
: STATED-RECORD ( n str -- n ) drop drop STATED$ E-RECORDER REASON:THROW ;


\ RECORD-FAULT$ gives the text the recorder's fault was thrown with, and is
\ empty once a call records.
: RECORD-FAULT-TEXT ( -- )
   0 [: STATED-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   PURPOSE s" valid" E-RECORDER FAILS
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   M MODEL:RECORD-FAULT$ STATED$ STR:= ASSERT
   false RECORDER-FAIL ! TEST-RECORDER
   PURPOSE CHAT
   M MODEL:RECORD-FAULT$ STR:LEN 0= ASSERT
   M MODEL:CLOSE ;


variable PAUSED-RECORDS
: PAUSE-RECORD ( n str -- n ) drop drop TASK:PAUSE 1 PAUSED-RECORDS +! 1 ;


\ A halt that came during the transfer ends the recorder at its first pause;
\ the call lands E-CANCELLED, and its AWAIT runs the recorder again.
: PENDING-HALT ( -- )
   0 PAUSED-RECORDS !
   0 [: PAUSE-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   PURPOSE
   HOLD
   WORK-TASK TASK:HALT
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF drop ENDOF
   ;MATCH
   PAUSED-RECORDS @ 0= ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   PAUSED-RECORDS @ 1 = ASSERT
   M MODEL:CLOSE ;


\ A journal that never hits and counts its puts in ARRIVED-PUTS.
variable ARRIVED-PUTS
: COUNTED-PUT ( n str str -- ) CAPTURE-PUT 1 ARRIVED-PUTS +! ;
: COUNTED-JOURNAL ( -- )
   0 ARRIVED-PUTS !
   0 [: CAPTURE-GET ;] [: COUNTED-PUT ;] M MODEL:JOURNAL! ;


\ A halt while the starter waits on the transfer cuts the call as CANCEL does:
\ E-CANCELLED, one cancelled record, nothing journalled; another task closes it.
: HALTED-STARTER ( -- )
   TEST-RECORDER false RECORDER-FAIL !
   COUNTED-JOURNAL
   PURPOSE
   RECORDS-MADE @ {: before:n :}
   HOLD
   WORK-TASK TASK:HALT
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF drop ENDOF
   ;MATCH
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   RECORDS-MADE @ before 1+ = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   ARRIVED-PUTS @ 0= ASSERT
   M MODEL:CLOSE ;


variable ARRIVED-SERVE
variable ARRIVED-PHASE         \ 1 once the worker's transfer ended untaken
: ENDED-UNTAKEN ( -- )
   M MODEL-CALL:TRANSPORT @ MATCH option
      none OF FAIL ENDOF
      some OF {: h:CURL:handle :}
         begin h CURL:ENDED? 0= while 1 >MS TASK:SLEEP repeat
      ENDOF
   ;MATCH ;
\ Starts the chat and, serving no halt, sleeps until its transfer has ended
\ untaken and it is halted; then takes it by SERVE or AWAIT (ARRIVED-SERVE).
: ARRIVED-WORK ( -- )
   M MODEL:START
   ENDED-UNTAKEN 1 ARRIVED-PHASE atomic!
   begin TASK:HALTED? 0= while 1 >MS TASK:SLEEP repeat
   ARRIVED-SERVE @ if M MODEL:SERVE drop else M MODEL:AWAIT then
   0 TASK:RETURN ;

\ A halt pending at the take of a fully arrived answer is served after it: the
\ call lands ok, recorded and journalled once, and its worker still ends halted.
: ARRIVED-HALT ( str str bool -- )
   {: text:str want:str serve:bool :}
   TEST-RECORDER false RECORDER-FAIL !
   COUNTED-JOURNAL
   PURPOSE text PREP
   serve ARRIVED-SERVE ! 0 ARRIVED-PHASE !
   RECORDS-MADE @ {: before:n :}
   ['] ARRIVED-WORK WORK-TASK TASK:ACTIVATE
   ARRIVED-PHASE 1 WORK-TASK TEST-WAIT:FOR-CELL
   WORK-TASK TASK:HALT
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF drop ENDOF
   ;MATCH
   ARRIVED-PUTS @ 1 = ASSERT
   RECORDS-MADE @ before 1+ = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" input_tokens" RECORDED 11 INT-IS
   s" output_tokens" RECORDED 6 INT-IS
   M MODEL:AWAIT
   M MODEL:CONTENT$ want STR:= ASSERT
   M MODEL:CLOSE ;

: ARRIVED-HALTS ( -- )
   SETUP s" valid" TRUE-CONTENT$ false ARRIVED-HALT
   SETUP s" valid" TRUE-CONTENT$ true ARRIVED-HALT
   SETUP s" multi" MODEL-PEER:MULTI$ false ARRIVED-HALT
   SETUP s" multi" MODEL-PEER:MULTI$ true ARRIVED-HALT ;


\ A call asking the text records the time to its transfer's end, at most
\ t1 - t0, not to its landing LATE-MS later, and its start as a whole number
\ of ms since the epoch between e0, before it starts, and e1, after its AWAIT.
300 constant LATE-MS
\ Call 1's chat runs on its transport, the handle of the transfer in flight.
: TRANSFER-END ( -- )
   1 CALL MODEL-CALL:TRANSPORT @ MATCH option
      none OF FAIL ENDOF
      some OF {: h:CURL:handle :}
         begin h CURL:ENDED? 0= while TASK:WAIT repeat
      ENDOF
   ;MATCH ;
\ Whole ms from t0 to t1; duration_ms truncates its span the same way.
: SPAN-MS ( n n -- n ) swap - 1000000 / ;
\ The wall clock's ms since the epoch, truncated as started_at is.
: EPOCH-MS ( -- n ) epoch-ns 1000000 / ;
\ The record's started_at, written as a whole number.
: STARTED-AT ( -- n )
   s" started_at" RECORDED {: v :}
   v JSON:>N {: at:n :}
   v at INT-IS
   at ;
: DURATION-AT-END ( str -- )
   {: text:str :}
   1 SETUP-CALL
   TEST-RECORDER
   0 [: TEST-RECORD ;] [: TEST-REJECT ;] 1 CALL MODEL:RECORDER!
   false RECORDER-FAIL !
   s" assemble" 1 CALL MODEL:PURPOSE!
   EPOCH-MS {: e0:n :}
   TIME:MONO-NS {: t0:n :}
   text 1 CALL START-CHAT
   TRANSFER-END
   TIME:MONO-NS {: t1:n :}
   LATE-MS >MS TASK:SLEEP
   1 CALL MODEL:AWAIT
   EPOCH-MS {: e1:n :}
   1 CALL MODEL:CALL-ID RECORDS-MADE @ = ASSERT
   s" duration_ms" RECORDED JSON:>N dup 0 >= ASSERT
   t0 t1 SPAN-MS <= ASSERT
   STARTED-AT {: at:n :}
   at e0 >= ASSERT
   at e1 <= ASSERT
   1 CALL MODEL:CLOSE ;


\ Every request dispatched to the backend is recorded once, served or failed,
\ under the purpose set for it; a call rejected before dispatch is not. Its
\ journal record names the call's kind, configured model and the reply's usage
\ counts, null for each the reply omits, and no usage when the reply has none.
\ Generation records share a prefix hash across user text; another system text
\ changes it. A recording fault fails a successful call after its reply is
\ journaled, so the same call then replays with no provider call, and it stays
\ behind the fault of a failed one.
: RECORDED-CALLS ( -- )
   CAPTURE
   TEST-RECORDER
   0 RECORDS-MADE ! 0 REJECTED-ID ! false RECORDER-FAIL !
   0 [: BLANK-PURPOSE ;]
   s" expected a purpose with a byte other than a blank or a control, found ` `; name what the call is for"
   CONFIG-SAYS
   MODEL-PEER:CALLS@ {: calls:n :}
   [: s" valid" MODEL:E-STATE FAILS ;] QUIET
   MODEL-PEER:CALLS@ calls = ASSERT
   RECORDS-MADE @ 0= ASSERT
   SERVICE$ s" missing" M MODEL:API-KEY!
   PURPOSE s" valid" MODEL:E-KEY FAILS
   MODEL-PEER:CALLS@ calls = ASSERT
   RECORDS-MADE @ 0= ASSERT
   FIXTURE-KEY
   PURPOSE
   s" usage" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   RECORDS-MADE @ 1 = ASSERT
   M MODEL:CALL-ID 1 = ASSERT
   s" kind" RECORDED s" generation" STR-IS
   s" backend" RECORDED s" openai" STR-IS
   s" model" RECORDED s" test-generation" STR-IS
   s" purpose" RECORDED s" assemble" STR-IS
   s" outcome" RECORDED s" ok" STR-IS
   s" fault" RECORDED NULL-IS
   s" http_status" RECORDED 200 INT-IS
   s" incomplete_reason" RECORDED NULL-IS
   s" input_tokens" RECORDED 11 INT-IS
   s" cached_tokens" RECORDED 4 INT-IS
   s" cache_write_tokens" RECORDED 3 INT-IS
   s" cache_write_30m_tokens" RECORDED 1 INT-IS
   s" cache_write_12h_tokens" RECORDED 2 INT-IS
   s" output_tokens" RECORDED 6 INT-IS
   s" reasoning_tokens" RECORDED 2 INT-IS
   s" prefix_hash" RECORDED [: KEEP-HASH ;] JSON:WITH-STRING
   RECORD$ s" call_id" MEMBER 1 INT-IS
   s" kind" USAGE s" generation" STR-IS
   s" model" USAGE s" test-generation" STR-IS
   s" input_tokens" USAGE 11 INT-IS
   s" cached_tokens" USAGE 4 INT-IS
   s" cache_write_tokens" USAGE 3 INT-IS
   s" cache_write_30m_tokens" USAGE 1 INT-IS
   s" cache_write_12h_tokens" USAGE 2 INT-IS
   s" output_tokens" USAGE 6 INT-IS
   s" reasoning_tokens" USAGE 2 INT-IS
   s" usage" MODEL:E-STATE FAILS
   s" read-pdf" M MODEL:PURPOSE!
   s" http-error" MODEL:E-UNAVAILABLE FAILS
   M MODEL:HTTP-STATUS 429 = ASSERT
   s" warn" s" MODEL:E-UNAVAILABLE status 429: rate limit" CHAT-LOGGED
   RECORDS-MADE @ 2 = ASSERT
   s" purpose" RECORDED s" read-pdf" STR-IS
   s" outcome" RECORDED s" failed" STR-IS
   s" fault" RECORDED MODEL:E-UNAVAILABLE INT-IS
   s" http_status" RECORDED 429 INT-IS
   s" incomplete_reason" RECORDED NULL-IS
   s" prefix_hash" RECORDED HASH 64 >str STR-IS
   s" prefix_bytes" RECORDED s" test-generation" STR:LEN
   s" Read source evidence." STR:LEN + SCHEMA$ STR:LEN + INT-IS
   M MODEL:RECORD-FAULT 0= ASSERT
   \ A call that got no reply records no HTTP status, not zero.
   PURPOSE REJECTED
   RECORDS-MADE @ 3 = ASSERT
   s" fault" RECORDED MODEL:E-TRANSPORT INT-IS
   s" http_status" RECORDED NULL-IS
   s" embed" M MODEL:PURPOSE!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   RECORDS-MADE @ 4 = ASSERT
   s" kind" RECORDED s" embedding" STR-IS
   s" purpose" RECORDED s" embed" STR-IS
   s" incomplete_reason" RECORDED NULL-IS
   s" kind" USAGE s" embedding" STR-IS
   s" model" USAGE s" test-embedding" STR-IS
   s" input_tokens" USAGE 2 INT-IS
   s" cached_tokens" USAGE NULL-IS
   s" cache_write_tokens" USAGE NULL-IS
   s" cache_write_30m_tokens" USAGE NULL-IS
   s" cache_write_12h_tokens" USAGE NULL-IS
   s" output_tokens" USAGE NULL-IS
   s" reasoning_tokens" USAGE NULL-IS
   s" Read other evidence." M MODEL:SYSTEM!
   PURPOSE CHAT
   s" prefix_hash" RECORDED HASH 64 >str JSON:STRING= 0= ASSERT
   s" Read source evidence." M MODEL:SYSTEM!
   M MODEL:REJECTED
   REJECTED-ID @ 5 = ASSERT
   true RECORDER-FAIL !
   false JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   PURPOSE s" valid" E-RECORDER FAILS
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   MODEL-PEER:CALLS@ {: sent:n :}
   PURPOSE CHAT
   MODEL-PEER:CALLS@ sent = ASSERT
   CAPTURE
   PURPOSE s" http-error" MODEL:E-UNAVAILABLE FAILS
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   false RECORDER-FAIL !
   PURPOSE CHAT
   M MODEL:RECORD-FAULT 0= ASSERT
   PURPOSE s" length" MODEL:E-INCOMPLETE FAILS
   s" incomplete_reason" RECORDED s" max_output_tokens" STR-IS
   s" outcome" RECORDED s" failed" STR-IS
   \ A warm's reply its output limit cut ended as meant: recorded warm, the
   \ call still ending E-INCOMPLETE; the next call is no warm.
   M MODEL:WARM!
   PURPOSE s" length" MODEL:E-INCOMPLETE FAILS
   s" outcome" RECORDED s" warm" STR-IS
   s" fault" RECORDED MODEL:E-INCOMPLETE INT-IS
   PURPOSE s" length" MODEL:E-INCOMPLETE FAILS
   s" outcome" RECORDED s" failed" STR-IS
   \ A reply whose vectors fail records its usage counts.
   s" embed" M MODEL:PURPOSE!
   s" bad-data" INPUTS
   EMBED-CODE MODEL:E-RESPONSE = ASSERT
   s" fault" RECORDED MODEL:E-RESPONSE INT-IS
   s" input_tokens" RECORDED 2 INT-IS ;


\ The value of the last request's member `key`.
: SENT ( str -- JSON:value ) {: key:str :} MODEL-PEER:SENT$ key MEMBER ;
\ The value of the journal input's configuration member `key`.
: CONFIG ( str -- JSON:value )
   {: key:str :}
   INPUT$ s" configuration" MEMBER key FOUND ;
\ The last chat request's reasoning effort.
: SENT-EFFORT ( -- JSON:value ) s" reasoning" SENT s" effort" FOUND ;
\ Neither the last chat request nor its journal input names an effort.
: NO-EFFORT ( -- )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" reasoning" HAS? 0= ASSERT
   INPUT$ s" configuration" MEMBER s" effort" HAS? 0= ASSERT ;
\ A chat request is not stored, carries the system text as its instructions
\ and asks for an answer in the configured JSON schema.
: CHAT-REQUEST ( -- )
   CHAT
   s" store" SENT JSON:TEXT$ s" false" STR:= ASSERT
   s" stream" SENT JSON:TEXT$ s" true" STR:= ASSERT
   s" instructions" SENT s" Read source evidence." STR-IS
   s" text" SENT s" format" FOUND
   s" type" FOUND s" json_schema" STR-IS ;
create PURPOSE-NAME 1 allot
\ A one-letter purpose from "a"; its model and effort do not matter.
: NTH-PURPOSE ( n -- )
   [char] a + >U8 PURPOSE-NAME c!
   PURPOSE-NAME 1 >str s" entry-model" s" " s" " M MODEL:PURPOSE-MODEL! ;
: SAME-PURPOSE ( n -- n ) s" extract" s" again" s" " s" " M MODEL:PURPOSE-MODEL! ;
: EMPTY-MODEL ( n -- n ) s" y" s" " s" " s" " M MODEL:PURPOSE-MODEL! ;


\ An effort reaches the request, the journal input and the record only when
\ set. A purpose's entry sets the model and effort of that purpose's calls
\ alone, however many purposes there are; a repeated purpose is rejected.
: EFFORTS ( -- )
   CAPTURE
   TEST-RECORDER
   s" high" M MODEL:EFFORT!
   PURPOSE CHAT
   SENT-EFFORT s" high" STR-IS
   s" effort" CONFIG s" high" STR-IS
   s" effort" RECORDED s" high" STR-IS
   s" " M MODEL:EFFORT!
   PURPOSE CHAT
   NO-EFFORT
   s" effort" RECORDED NULL-IS
   s" extract" s" other-model" s" low" s" " M MODEL:PURPOSE-MODEL!
   s" extract" M MODEL:PURPOSE! CHAT
   s" model" SENT s" other-model" STR-IS
   SENT-EFFORT s" low" STR-IS
   s" model" CONFIG s" other-model" STR-IS
   s" effort" CONFIG s" low" STR-IS
   s" model" RECORDED s" other-model" STR-IS
   s" effort" RECORDED s" low" STR-IS
   PURPOSE CHAT
   s" model" SENT s" test-generation" STR-IS
   NO-EFFORT
   s" model" RECORDED s" test-generation" STR-IS
   0 [: SAME-PURPOSE ;]
   s" expected a purpose with no entry yet, found `extract`; give each purpose one PURPOSE-MODEL! entry"
   CONFIG-SAYS
   0 [: EMPTY-MODEL ;] CODE-OF MODEL:E-CONFIG = ASSERT
   16 0 ?do i NTH-PURPOSE loop
   s" z" s" last-model" s" " s" " M MODEL:PURPOSE-MODEL!
   s" z" M MODEL:PURPOSE! CHAT
   s" model" SENT s" last-model" STR-IS
   s" a" M MODEL:PURPOSE! CHAT
   s" model" SENT s" entry-model" STR-IS ;


\ A purpose's effort is its entry's, an empty one included, else the call's.
: PURPOSE-EFFORTS ( -- )
   s" extract" s" entry-model" s" xhigh" s" " M MODEL:PURPOSE-MODEL!
   s" plain" s" entry-model" s" " s" " M MODEL:PURPOSE-MODEL!
   s" extract" M MODEL:PURPOSE-EFFORT$ s" xhigh" T$=
   s" plain" M MODEL:PURPOSE-EFFORT$ s" " T$=
   s" other" M MODEL:PURPOSE-EFFORT$ s" " T$=
   s" medium" M MODEL:EFFORT!
   s" other" M MODEL:PURPOSE-EFFORT$ s" medium" T$=
   s" plain" M MODEL:PURPOSE-EFFORT$ s" " T$= ;


\ The last request names no prompt cache key.
: NO-CACHE-KEY ( -- )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" prompt_cache_key" HAS? 0= ASSERT ;
32768 constant KEYLESS-CAP
create KEYLESS KEYLESS-CAP allot
variable KEYLESS-U


\ A cache key reaches every chat request while set and no embedding request;
\ the journal input is the same with or without it.
: CACHE-KEYS ( -- )
   CAPTURE
   PURPOSE CHAT
   NO-CACHE-KEY
   INPUT$ {: a:str :}
   a KEYLESS KEYLESS-CAP SPAN:MAKE SPAN:COPY a STR:LEN KEYLESS-U !
   s" test:extract:7" M MODEL:CACHE-KEY!
   PURPOSE CHAT
   s" prompt_cache_key" SENT s" test:extract:7" STR-IS
   INPUT$ KEYLESS KEYLESS-U @ >str STR:= ASSERT
   PURPOSE CHAT
   s" prompt_cache_key" SENT s" test:extract:7" STR-IS
   s" embed" M MODEL:PURPOSE!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   NO-CACHE-KEY
   s" " M MODEL:CACHE-KEY!
   PURPOSE CHAT
   NO-CACHE-KEY ;


\ The last request names no prompt cache mode.
: NO-CACHE-MODE ( -- )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" prompt_cache_options" HAS? 0= ASSERT ;


\ A cache mode reaches every chat request while set and no embedding
\ request; the journal input is the same with or without it.
: CACHE-MODES ( -- )
   CAPTURE
   PURPOSE CHAT
   NO-CACHE-MODE
   INPUT$ {: a:str :}
   a KEYLESS KEYLESS-CAP SPAN:MAKE SPAN:COPY a STR:LEN KEYLESS-U !
   s" explicit" M MODEL:CACHE-MODE!
   PURPOSE CHAT
   s" prompt_cache_options" SENT OBJECT s" mode" FOUND s" explicit" STR-IS
   INPUT$ KEYLESS KEYLESS-U @ >str STR:= ASSERT
   PURPOSE CHAT
   s" prompt_cache_options" SENT OBJECT s" mode" FOUND s" explicit" STR-IS
   s" embed" M MODEL:PURPOSE!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   NO-CACHE-MODE
   s" " M MODEL:CACHE-MODE!
   PURPOSE CHAT
   NO-CACHE-MODE ;


\ Neither the last request nor its journal input names an output limit.
: NO-MAX-OUTPUT ( -- )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" max_output_tokens" HAS? 0= ASSERT
   INPUT$ s" configuration" MEMBER s" max_output_tokens" HAS? 0= ASSERT ;
\ The last request's output limit is the JSON number n.
: MAX-OUTPUT-IS ( n -- )
   {: n:n :}
   s" max_output_tokens" SENT {: v :}
   v JSON:INTEGER? ASSERT
   v JSON:TEXT$ n FMT:INT$ STR:= ASSERT ;
: NEGATIVE-MAX-OUTPUT ( n -- n ) -1 M MODEL:MAX-OUTPUT! ;


\ An output limit reaches every chat request and its journal input while set
\ and no embedding request. 0 sends none and a negative limit is rejected.
: MAX-OUTPUTS ( -- )
   CAPTURE
   PURPOSE CHAT
   NO-MAX-OUTPUT
   9200 M MODEL:MAX-OUTPUT!
   PURPOSE CHAT
   9200 MAX-OUTPUT-IS
   s" max_output_tokens" CONFIG 9200 INT-IS
   PURPOSE CHAT
   9200 MAX-OUTPUT-IS
   s" embed" M MODEL:PURPOSE!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   NO-MAX-OUTPUT
   0 M MODEL:MAX-OUTPUT!
   PURPOSE CHAT
   NO-MAX-OUTPUT
   0 [: NEGATIVE-MAX-OUTPUT ;]
   s" expected MAX-OUTPUT!'s count of 0 or more, found `-1`; pass the most output tokens, or 0 for no limit"
   CONFIG-SAYS
   PURPOSE CHAT
   NO-MAX-OUTPUT ;


\ Neither the last request nor its journal input names compaction.
: NO-COMPACTION ( -- )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" context_management" HAS? 0= ASSERT
   INPUT$ s" configuration" MEMBER s" context_management" HAS? 0= ASSERT ;
\ The compaction member naming a threshold of 5000.
: COMPACT-5000$ ( -- str )
   S\" [{\qtype\q:\qcompaction\q,\qcompact_threshold\q:5000}]" ;
: SHORT-COMPACT ( n -- n ) 999 M MODEL:COMPACT-AT! ;


\ A compaction threshold reaches every chat request and its journal input
\ while set and no embedding request, so the same chat request journals
\ differently with and without one. 0 sends none and one below the
\ provider's least, 1000, is rejected.
: COMPACT-ATS ( -- )
   CAPTURE
   PURPOSE CHAT
   NO-COMPACTION
   5000 M MODEL:COMPACT-AT!
   PURPOSE CHAT
   s" context_management" SENT JSON:TEXT$ COMPACT-5000$ STR:= ASSERT
   s" context_management" CONFIG JSON:TEXT$ COMPACT-5000$ STR:= ASSERT
   s" embed" M MODEL:PURPOSE!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   NO-COMPACTION
   0 M MODEL:COMPACT-AT!
   PURPOSE CHAT
   NO-COMPACTION
   0 [: SHORT-COMPACT ;]
   s" expected COMPACT-AT!'s count of 0, or of at least 1000, the provider's least, found `999`; pass the input tokens to compact past, at least 1000, or 0 for none"
   CONFIG-SAYS
   PURPOSE CHAT
   NO-COMPACTION ;


\ The last chat request names no service tier.
: NO-TIER ( -- )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" service_tier" HAS? 0= ASSERT ;


variable SENDS-AT    \ MODEL-PEER:CALLS@ at RESEND-MARK
variable RECORDS-AT     \ RECORDS-MADE at RESEND-MARK
: RESEND-MARK ( -- ) MODEL-PEER:CALLS@ SENDS-AT ! RECORDS-MADE @ RECORDS-AT ! ;
: SENDS-SINCE ( -- n ) MODEL-PEER:CALLS@ SENDS-AT @ - ;
: RECORDS-SINCE ( -- n ) RECORDS-MADE @ RECORDS-AT @ - ;
50 constant NAP-MS    \ how long NAP-RECORD holds a tier-out's record
variable NAP-NS       \ TIME:MONO-NS as that hold ended
variable NAP-AT       \ EPOCH-MS then
variable RECORD-NS    \ TIME:MONO-NS as NAP-RECORD last received a record
\ A recorder that holds the first record since RESEND-MARK, a tier-out's, NAP-MS
\ before the resend begins, and notes when that hold ended.
: NAP-RECORD ( n str -- n )
   TIME:MONO-NS RECORD-NS !
   TEST-RECORD
   RECORDS-SINCE 1 = if
      NAP-MS >MS TASK:SLEEP
      TIME:MONO-NS NAP-NS !  EPOCH-MS NAP-AT !
   then ;
\ A recorder that stops the call as it records; the first record since
\ RESEND-MARK is a FLEX-FAILED tier-out's, with its served tier and usage.
: STOP-RECORD ( n str -- n )
   NAP-RECORD
   RECORDS-SINCE 1 = if
      s" outcome" RECORDED s" tier_unavailable" STR-IS
      s" service_tier" RECORDED s" flex" STR-IS
      s" input_tokens" RECORDED 11 INT-IS
   then
   M MODEL:REQUEST-STOP ;
\ The last record is of a resend that never went out: a start but no HTTP
\ status, first byte, tier, bytes, usage or incomplete reason, timed from its
\ own begin: it starts no sooner than NAP-RECORD's hold ended, and lasts at
\ most from then to its record.
: UNSENT-RECORD ( -- )
   s" http_status" RECORDED NULL-IS
   s" first_byte_ms" RECORDED NULL-IS
   s" requested_tier" RECORDED NULL-IS
   s" service_tier" RECORDED NULL-IS
   s" request_bytes" RECORDED 0 INT-IS
   s" input_tokens" RECORDED NULL-IS
   s" cached_tokens" RECORDED NULL-IS
   s" cache_write_tokens" RECORDED NULL-IS
   s" cache_write_30m_tokens" RECORDED NULL-IS
   s" cache_write_12h_tokens" RECORDED NULL-IS
   s" output_tokens" RECORDED NULL-IS
   s" reasoning_tokens" RECORDED NULL-IS
   s" incomplete_reason" RECORDED NULL-IS
   s" duration_ms" RECORDED JSON:>N NAP-NS @ RECORD-NS @ SPAN-MS <= ASSERT
   STARTED-AT NAP-AT @ >= ASSERT ;
\ A recorder that makes every key read after the tier-out's record, the first
\ since RESEND-MARK, fail SECRET:E-ACCESS.
: DENY-RECORD ( n str -- n )
   NAP-RECORD
   RECORDS-SINCE 1 = if
      s" outcome" RECORDED s" tier_unavailable" STR-IS
      SECRET:E-ACCESS READ-FAULT!
   then ;
variable CUT-RAN       \ whether CUT-RECORD has CANCELled
variable CUT-ANSWER    \ CUT-RECORD's CANCEL answer
\ A recorder that CANCELs M and throws E-RECORDER as it records the first
\ record, a tier-out's, with its CANCEL's answer, then records every record after.
: CUT-RECORD ( n str -- n )
   CUT-RAN @ 0= if
      true CUT-RAN !
      M MODEL:CANCEL CUT-ANSWER !
      E-RECORDER throw
   then
   TEST-RECORD ;
\ A recorder that records one call and fails every one after it.
: ONCE-RECORD ( n str -- n ) TEST-RECORD true RECORDER-FAIL ! ;
variable LOOKUPS    \ COUNT-GET's lookups
\ A journal that never hits and counts its lookups.
: COUNT-GET ( n str ^VEC:vector<u8> -- bool ) CAPTURE-GET 1 LOOKUPS +! ;
\ A journal that never hits and stops the call at its second lookup, a
\ resend's after its tier-out's record.
: STOP-GET ( n str ^VEC:vector<u8> -- bool )
   COUNT-GET
   LOOKUPS @ 2 = if
      RECORDS-SINCE 1 = ASSERT
      s" outcome" RECORDED s" tier_unavailable" STR-IS
      M MODEL:REQUEST-STOP
   then ;
\ A new call in place of a stopped one, recording, its tier flex.
: RENEW ( -- )
   M MODEL:CLOSE
   SETUP
   CAPTURE
   TEST-RECORDER
   s" flex" M MODEL:SERVICE-TIER! ;


\ Serves M, each SERVE answering false, until the peer has had n requests
\ since RESEND-MARK.
: SERVE-TO ( n -- )
   {: n:n :}
   true begin SENDS-SINCE n < while
      M MODEL:SERVE 0= and
      SERVE-PAUSE
   repeat ASSERT ;


\ SB holds the warning of a send the peer answers with FLEX-OUT$ that goes
\ again with no tier.
: TIER-OUT-LINE ( -- )
   s" warn" CHAT-ID-LINE
   s" MODEL:E-TIER status 200 code flex_unavailable: Flex processing is temporarily unavailable. Please try again later or use standard processing." SB-APPEND
   MODEL-PEER:FLEX-OUT$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   PLACE+ s" ; sent again with no tier" SB-APPEND ;


\ With TIER-RESEND! a call that ends E-TIER at a tier it named is sent once
\ more naming none, after TIER-OUT-LINE's warning, each send recorded and
\ looked up in the journal: CHAT and AWAIT give the second send's reply,
\ CALL-ID names its record, 0 when it has none, and SERVE answers false while it
\ is out, the tier the call's or a purpose's. A CANCEL then ends the call
\ E-CANCELLED. A second E-TIER, a failed recorder or a stopped call ends it, a
\ failed key read or a stop before the resend goes out with a failed or
\ cancelled record after the tier_unavailable one that describes that unsent
\ resend. A CANCEL as the tier-out's recorder runs and throws ends it
\ E-CANCELLED with a cancelled record. Off, or with no tier named, E-TIER ends
\ the call after one request. It leaves the call open with the setting off
\ and its tier flex, recording as TIERS does.
: TIER-RESENDS ( -- )
   true M MODEL:TIER-RESEND!
   0 [: COUNT-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   0 LOOKUPS !
   TIER-OUT-LINE SB$ LOGGED? 0= ASSERT
   RESEND-MARK
   PURPOSE s" flex-then" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 2 = ASSERT
   SB-LOGGED
   RECORDS-SINCE 2 = ASSERT
   LOOKUPS @ 2 = ASSERT
   M MODEL:CALL-ID RECORDS-MADE @ = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" requested_tier" RECORDED NULL-IS
   NO-TIER
   CAPTURE
   0 [: ONCE-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   RESEND-MARK
   PURPOSE s" flex-then" E-RECORDER FAILS
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   M MODEL:CALL-ID 0= ASSERT
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   false RECORDER-FAIL !
   TEST-RECORDER
   RESEND-MARK
   PURPOSE s" flex-gate" PREP M MODEL:START
   2 SERVE-TO
   MODEL-PEER:AWAIT-HOLD
   M MODEL:SERVE 0= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" tier_unavailable" STR-IS
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   RESEND-MARK
   PURPOSE s" flex-hold" PREP M MODEL:START
   2 SERVE-TO
   MODEL-PEER:AWAIT-HOLD
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" tier_unavailable" STR-IS
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   RESEND-MARK
   PURPOSE s" flex-out" MODEL:E-TIER FAILS
   SENDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" tier_unavailable" STR-IS
   s" requested_tier" RECORDED NULL-IS
   s" flexed" s" test-generation" s" " s" flex" M MODEL:PURPOSE-MODEL!
   s" " M MODEL:SERVICE-TIER!
   RESEND-MARK
   s" flexed" M MODEL:PURPOSE!
   s" flex-then" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" requested_tier" RECORDED NULL-IS
   s" purpose" RECORDED s" flexed" STR-IS
   NO-TIER
   RESEND-MARK
   PURPOSE s" flex-out" MODEL:E-TIER FAILS
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" tier_unavailable" STR-IS
   s" requested_tier" RECORDED NULL-IS
   s" flex" M MODEL:SERVICE-TIER!
   true RECORDER-FAIL !
   RESEND-MARK
   PURPOSE s" flex-then" MODEL:E-TIER FAILS
   SENDS-SINCE 1 = ASSERT
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   false RECORDER-FAIL !
   \ A CANCEL as the tier-out's recorder runs, which then throws, records
   \ cancelled.
   0 [: CUT-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   false CUT-RAN !
   false CUT-ANSWER !
   RESEND-MARK
   PURPOSE s" flex-then" MODEL:E-CANCELLED FAILS
   CUT-RAN @ 0<> ASSERT
   CUT-ANSWER @ 0<> ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   M MODEL:CALL-ID RECORDS-MADE @ = ASSERT
   TEST-RECORDER
   false M MODEL:TIER-RESEND!
   RESEND-MARK
   PURPOSE s" flex-then" MODEL:E-TIER FAILS
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   \ A resend whose key read fails records tier_unavailable, then failed.
   true M MODEL:TIER-RESEND!
   0 [: DENY-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   RESEND-MARK
   PURPOSE s" flex-failed" SECRET:E-ACCESS FAILS
   0 READ-FAULT!
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" failed" STR-IS
   s" fault" RECORDED SECRET:E-ACCESS INT-IS
   UNSENT-RECORD
   M MODEL:CALL-ID RECORDS-MADE @ = ASSERT
   \ A stop after the tier-out lands and before the resend begins records
   \ tier_unavailable, then cancelled. A stop stays with the call: RENEW gives
   \ the next case and the rest of TIERS a new one.
   true M MODEL:TIER-RESEND!
   0 [: STOP-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   RESEND-MARK
   PURPOSE s" flex-failed" MODEL:E-CANCELLED FAILS
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   UNSENT-RECORD
   M MODEL:CALL-ID RECORDS-MADE @ = ASSERT
   RENEW
   \ So does a stop after the resend begins and before it is sent.
   true M MODEL:TIER-RESEND!
   0 [: STOP-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   0 [: NAP-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   0 LOOKUPS !
   RESEND-MARK
   PURPOSE s" flex-failed" MODEL:E-CANCELLED FAILS
   SENDS-SINCE 1 = ASSERT
   LOOKUPS @ 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   UNSENT-RECORD
   M MODEL:CALL-ID RECORDS-MADE @ = ASSERT
   RENEW ;


\ The last chat request names flex.
: FLEX-TIER ( -- )
   MODEL-PEER:SENT$ s" service_tier" MEMBER s" flex" STR-IS ;

\ Call n on a model of this test's own, naming flex with TIER-RESEND! on.
: FLEX-CALL ( n -- )
   dup SETUP-CALL CALL {: c:^ :}
   s" test-own-tier" c MODEL:GENERATION-MODEL!
   s" flex" c MODEL:SERVICE-TIER!
   true c MODEL:TIER-RESEND!
   s" assemble" c MODEL:PURPOSE! ;

\ Call n's flex chat of the text, served valid.
: FLEX-CHAT ( str n -- )
   CALL {: s:str c:^ :}
   s" assemble" c MODEL:PURPOSE!
   c MODEL:PARTS-RESET s c MODEL:TEXT+
   c MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT ;

\ SB holds the start of the info line of FLEX-CALL's send that the reply
\ names the tier of and that lands with the outcome, through its first byte.
: SENT-LINE ( str str -- )
   {: tier:str outcome:str :}
   SB-RESET s"  info model: assemble test-own-tier tier " SB-APPEND
   tier SB-APPEND s"  " SB-APPEND outcome SB-APPEND
   s"  in # ms, held 0 ms, first byte # ms" SB-APPEND ;

\ A call's tier depends on its own sends alone. Call 0's flex send is turned
\ away and sent again naming none; call 3's next send, held at the peer, and
\ call 1's, served at once, name flex all the same. Each send's info line
\ shows how long after dispatch its stream's first output came, and the
\ turn-away's shows none. MODEL:LOG stays on for the process, so this case
\ runs last, on call 3, as ENDED-UNCHARGED leaves call 2 started.
: OWN-TIER ( -- )
   MODEL:LOG
   0 FLEX-CALL
   1 FLEX-CALL
   3 FLEX-CALL
   RESEND-MARK
   s" flex-then" 0 FLEX-CHAT
   SENDS-SINCE 2 = ASSERT
   NO-TIER
   3 CALL {: c:^ :}
   s" flex-gated" c START-CHAT
   MODEL-PEER:AWAIT-HOLD
   FLEX-TIER
   RESEND-MARK
   s" tiered" 1 FLEX-CHAT
   SENDS-SINCE 1 = ASSERT
   FLEX-TIER
   MODEL-PEER:LET-GO
   c MODEL:AWAIT
   c MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   s" none" s" tier_unavailable" SENT-LINE
   s" , no output, # B sent, resend 0" SB-APPEND
   SB-LOGGED
   s" none" s" ok" SENT-LINE
   s" , first output # ms, # B sent, # input tokens" SB-APPEND
   s" , # cached tokens, # output tokens" SB-APPEND
   s" , # reasoning tokens, resend 0" SB-APPEND
   SB-LOGGED
   M MODEL:CLOSE
   1 CALL MODEL:CLOSE
   c MODEL:CLOSE ;


\ A service tier reaches a generation request only when set. The record
\ names the tier the reply names, NULL when it names none or is null, and the
\ tier a generation request sent, NULL when it sent none; an embedding sends
\ none whatever tier generation requests, and names none after a tiered reply. An
\ empty or non-string reply tier is rejected. A tier with no room fails E-TIER
\ and records tier_unavailable, at its error event even while the peer holds
\ the stream open. A purpose's entry sets the tier of that
\ purpose's calls in place of the call's, an empty one sending none. The
\ record names the model and creation time a reply names, and NULL for each
\ after a reply that names neither.
: TIERS ( -- )
   CAPTURE
   TEST-RECORDER
   PURPOSE CHAT
   NO-TIER
   s" service_tier" RECORDED NULL-IS
   s" requested_tier" RECORDED NULL-IS
   s" flex" M MODEL:SERVICE-TIER!
   PURPOSE CHAT
   s" service_tier" SENT s" flex" STR-IS
   s" service_tier" RECORDED NULL-IS
   s" requested_tier" RECORDED s" flex" STR-IS
   PURPOSE s" http-error" MODEL:E-UNAVAILABLE FAILS
   s" service_tier" RECORDED NULL-IS
   s" requested_tier" RECORDED s" flex" STR-IS
   PURPOSE s" flex-out" MODEL:E-TIER FAILS
   M MODEL:ERROR$ s" Flex processing is temporarily unavailable. Please try again later or use standard processing." STR:= ASSERT
   s" error" CHAT-ID-LINE
   s" MODEL:E-TIER status 200 code flex_unavailable: Flex processing is temporarily unavailable. Please try again later or use standard processing." SB-APPEND
   MODEL-PEER:FLEX-OUT$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   PLACE+ SB-LOGGED
   s" outcome" RECORDED s" tier_unavailable" STR-IS
   s" fault" RECORDED MODEL:E-TIER INT-IS
   s" http_status" RECORDED 200 INT-IS
   s" requested_tier" RECORDED s" flex" STR-IS
   s" service_tier" RECORDED NULL-IS
   PURPOSE s" flex-held" MODEL:E-TIER FAILS
   s" outcome" RECORDED s" tier_unavailable" STR-IS
   s" http_status" RECORDED 200 INT-IS
   TIER-RESENDS
   s" auto" M MODEL:SERVICE-TIER!
   PURPOSE s" tiered" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" service_tier" SENT s" auto" STR-IS
   s" service_tier" RECORDED s" flex" STR-IS
   s" requested_tier" RECORDED s" auto" STR-IS
   s" served_model" RECORDED s" test-generation-1127" STR-IS
   s" served_at" RECORDED 1764201600 INT-IS
   s" embed" M MODEL:PURPOSE!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   s" kind" RECORDED s" embedding" STR-IS
   s" service_tier" RECORDED NULL-IS
   s" requested_tier" RECORDED NULL-IS
   PURPOSE s" tier-null" PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" service_tier" RECORDED NULL-IS
   s" requested_tier" RECORDED s" auto" STR-IS
   PURPOSE s" tier-number" MODEL:E-RESPONSE FAILS
   PURPOSE s" tier-empty" MODEL:E-RESPONSE FAILS
   s" " M MODEL:SERVICE-TIER!
   PURPOSE CHAT
   NO-TIER
   s" service_tier" RECORDED NULL-IS
   s" requested_tier" RECORDED NULL-IS
   s" served_model" RECORDED NULL-IS
   s" served_at" RECORDED NULL-IS
   s" flex" M MODEL:SERVICE-TIER!
   s" reason" s" test-generation" s" " s" priority" M MODEL:PURPOSE-MODEL!
   s" translate" s" test-generation" s" " s" " M MODEL:PURPOSE-MODEL!
   s" reason" M MODEL:PURPOSE! CHAT
   s" service_tier" SENT s" priority" STR-IS
   s" requested_tier" RECORDED s" priority" STR-IS
   s" translate" M MODEL:PURPOSE! CHAT
   NO-TIER
   s" requested_tier" RECORDED NULL-IS
   PURPOSE CHAT
   s" service_tier" SENT s" flex" STR-IS
   s" requested_tier" RECORDED s" flex" STR-IS ;


: LONG-CHAT ( -- )
   PURPOSE JOURNAL-TEXT JOURNAL-U >str PREP
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT ;


\ Keeps only the journaled record's configuration and an incomplete rejection,
\ a record with no reply and no call id.
: BARE-REJECTION ( -- )
   RECORD$ s" configuration" MEMBER OBJECT JSON:TEXT$ {: a:str :}
   SB-RESET S\" {\qconfiguration\q:" SB-APPEND a SB-APPEND
   S\" ,\qrejection\q:\qincomplete\q}" SB-APPEND
   SB$ JOURNAL-RECORD 65536 SPAN:MAKE SPAN:COPY
   SB$ STR:LEN JOURNAL-RECORD-U ! ;


\ A journal hit, here of a journal input past 16 KiB, returns the stored
\ content; it sends nothing and records nothing, and restores the call id its
\ live call recorded, so a rejection of the replayed reply marks that record. A
\ service tier set after the live call is not journal input, so the call
\ still replays.
: REPLAYED-CALLS ( -- )
   TEST-RECORDER
   s" valid" JOURNAL-TEXT 5 SPAN:MAKE SPAN:COPY
   JOURNAL-TEXT 5 + JOURNAL-U 5 - XS
   false JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   LONG-CHAT
   M MODEL:CALL-ID {: id:n :}
   RECORDS-MADE @ {: made:n :}
   MODEL-PEER:CALLS@ {: calls:n :}
   s" flex" M MODEL:SERVICE-TIER!
   LONG-CHAT
   MODEL-PEER:CALLS@ calls = ASSERT
   RECORDS-MADE @ made = ASSERT
   M MODEL:CALL-ID id = ASSERT
   0 REJECTED-ID !
   M MODEL:REJECTED
   REJECTED-ID @ id = ASSERT
   \ START lands a journal hit at once: no request, no record, the live call's id.
   PURPOSE JOURNAL-TEXT JOURNAL-U >str PREP M MODEL:START
   M MODEL:CANCEL 0= ASSERT
   M MODEL:AWAIT
   MODEL-PEER:CALLS@ calls = ASSERT
   RECORDS-MADE @ made = ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   M MODEL:CALL-ID id = ASSERT
   \ A rejection its live call journaled replays with no request and no line.
   false JOURNAL-READY !
   PURPOSE s" too-large" MODEL:E-CAPACITY FAILS
   MODEL-PEER:CALLS@ {: rejected:n :}
   [: PURPOSE s" too-large" MODEL:E-CAPACITY FAILS ;] QUIET
   MODEL-PEER:CALLS@ rejected = ASSERT
   \ A cut reply's record holds the provider's reply as received, the text
   \ streamed before the cut included, and the call's id. It replays as the
   \ cut, and so does a record holding neither.
   false JOURNAL-READY !
   PURPOSE s" length" MODEL:E-INCOMPLETE FAILS
   M MODEL:CALL-ID {: cut:n :}
   cut 0<> ASSERT
   RECORD$ s" rejection" MEMBER s" incomplete" STR-IS
   RECORD$ s" response" MEMBER MODEL-PEER:CUT$ STR-IS
   RECORD$ s" call_id" MEMBER cut INT-IS
   MODEL-PEER:CALLS@ {: sent:n :}
   [: PURPOSE s" length" MODEL:E-INCOMPLETE FAILS ;] QUIET
   BARE-REJECTION
   [: PURPOSE s" length" MODEL:E-INCOMPLETE FAILS ;] QUIET
   MODEL-PEER:CALLS@ sent = ASSERT
   s" " M MODEL:SERVICE-TIER! ;


: FAILING-PUT ( n str str -- ) drop drop drop E-RECORDER throw ;


\ A journal put that throws while journaling a rejection is the call's fault.
: REJECTION-PUT-FAULT ( -- )
   false JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: FAILING-PUT ;] M MODEL:JOURNAL!
   PURPOSE s" too-large" E-RECORDER FAILS ;


create ASKED 32768 allot    \ the journal input JOURNAL-INPUT$ last answered
variable ASKED-U
: ASKED$ ( -- str ) ASKED ASKED-U @ >str ;
\ Finishes the request for `text` and keeps the journal input it answers.
: ASK ( str -- )
   PREP M MODEL:JOURNAL-INPUT$ {: a:str :}
   a ASKED 32768 SPAN:MAKE SPAN:COPY a STR:LEN ASKED-U ! ;
: REPLAYED ( ^MODEL:call -- ^MODEL:call ) {: c :} RECORD$ c MODEL:REPLAY drop c ;
: REPLAY-CODE ( -- n ) M [: REPLAYED ;] catch {: code:n :} drop code ;
: ADD-TEXT ( ^MODEL:call -- ^MODEL:call ) {: c :} s" x" c MODEL:TEXT+ c ;
: OPEN-REPLAY ( ^MODEL:call -- ^MODEL:call )
   {: c :}
   s" [" c MODEL:REPLAY drop c ;


: INSTRUCTED? ( -- bool )
   MODEL-PEER:SENT$ JSON:PARSE OBJECT s" instructions" HAS? ;
\ The developer message CACHE-SYSTEM! of the fixture's system text sends.
: DEVELOPER$ ( -- str )
   S\" {\qrole\q:\qdeveloper\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qRead source evidence.\q,\qprompt_cache_breakpoint\q:{\qmode\q:\qexplicit\q}}]}" ;
\ Whether the sent input opens with DEVELOPER$, then a comma and the text t.
: MARKED-INPUT? ( str -- bool )
   {: t:str :}
   s" input" SENT JSON:TEXT$ {: in:str :}
   DEVELOPER$ STR:LEN {: d:n :}
   in STR:LEN d 2 + t STR:LEN + < if false exit then
   in STR:DATA 1+ d >str DEVELOPER$ STR:=
   in STR:DATA d 1+ + c@ [char] , = and
   in STR:DATA d 2 + + t STR:LEN >str t STR:= and ;


\ CACHE-SYSTEM! sends the instructions marked, first in the input, and journals
\ as SYSTEM! does, after which the instructions member is sent again.
: CACHE-SYSTEM ( -- )
   s" Read source evidence." M MODEL:CACHE-SYSTEM!
   s" valid" ASK
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   INSTRUCTED? 0= ASSERT
   S\" {\qrole\q:\quser\q" MARKED-INPUT? ASSERT
   s" Read source evidence." M MODEL:SYSTEM!
   s" valid" PREP
   M MODEL:JOURNAL-INPUT$ ASKED$ STR:= ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   INSTRUCTED? ASSERT ;


\ A caller that looks its journal up itself reads the journal input of the
\ finished request with no request sent, then either sends exactly that
\ request with CHAT or restores a saved record with REPLAY, which sends and
\ records nothing and restores the call id the record was saved from. The
\ pending purpose's entry reaches that input. REPLAY needs a request
\ JOURNAL-INPUT$ finished and not yet consumed or discarded by a builder.
: CALLER-JOURNAL ( -- )
   CAPTURE
   TEST-RECORDER
   MODEL-PEER:CALLS@ {: before:n :}
   PURPOSE s" valid" ASK
   MODEL-PEER:CALLS@ before = ASSERT
   M MODEL:JOURNAL-INPUT$ ASKED$ STR:= ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   INPUT$ ASKED$ STR:= ASSERT
   M MODEL:CALL-ID {: id:n :}
   RECORDS-MADE @ {: made:n :}
   MODEL-PEER:CALLS@ {: calls:n :}
   PURPOSE s" valid" ASK
   RECORD$ M MODEL:REPLAY TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   RECORDS-MADE @ made = ASSERT
   M MODEL:CALL-ID id = ASSERT
   M [: dup MODEL:JOURNAL-INPUT$ drop ;] catch {: code:n :} drop code MODEL:E-STATE = ASSERT
   PURPOSE s" valid" PREP
   REPLAY-CODE MODEL:E-STATE = ASSERT
   PURPOSE s" valid" ASK
   M [: ADD-TEXT ;] catch {: code:n :} drop code MODEL:E-STATE = ASSERT
   REPLAY-CODE MODEL:E-STATE = ASSERT
   s" reason" s" test-generation" s" low" s" " M MODEL:PURPOSE-MODEL!
   s" reason" M MODEL:PURPOSE! s" valid" ASK
   ASKED$ s" configuration" MEMBER s" effort" FOUND s" low" STR-IS
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" effort" RECORDED s" low" STR-IS
   \ A record that is not JSON replays as E-RESPONSE.
   PURPOSE s" valid" ASK
   M [: OPEN-REPLAY ;] catch {: bad:n :} drop
   bad MODEL:E-RESPONSE = ASSERT
   \ A saved rejection replays as the rejection, with no request and no line, and
   \ keeps the request, which JOURNAL-INPUT$ answers again.
   PURPOSE s" too-large" MODEL:E-CAPACITY FAILS
   MODEL-PEER:CALLS@ {: rejected:n :}
   PURPOSE s" too-large" ASK
   [: REPLAY-CODE MODEL:E-CAPACITY = ASSERT ;] QUIET
   MODEL-PEER:CALLS@ rejected = ASSERT
   PURPOSE M MODEL:JOURNAL-INPUT$ ASKED$ STR:= ASSERT ;


create GET-PURPOSE 64 allot    \ M's PURPOSE$ as PURPOSE-GET last ran
variable GET-PURPOSE-U
create PUT-PURPOSE 64 allot    \ M's PURPOSE$ as PURPOSE-PUT last ran
variable PUT-PURPOSE-U
\ A journal getter that never hits and keeps M's purpose.
: PURPOSE-GET ( n str ^VEC:vector<u8> -- bool )
   drop drop drop
   M MODEL:PURPOSE$ {: s:str :}
   s STR:LEN 64 <= ASSERT
   s GET-PURPOSE 64 SPAN:MAKE SPAN:COPY
   s STR:LEN GET-PURPOSE-U !
   false ;
\ A journal put that keeps M's purpose.
: PURPOSE-PUT ( n str str -- )
   drop drop drop
   M MODEL:PURPOSE$ {: s:str :}
   s STR:LEN 64 <= ASSERT
   s PUT-PURPOSE 64 SPAN:MAKE SPAN:COPY
   s STR:LEN PUT-PURPOSE-U ! ;
\ Chats under purpose p: PURPOSE$ answers it once JOURNAL-INPUT$ finished
\ the request, and so it does to the journal's get and put.
: PURPOSE-HEARD ( str -- )
   {: p:str :}
   0 GET-PURPOSE-U ! 0 PUT-PURPOSE-U !
   p M MODEL:PURPOSE! s" valid" ASK
   M MODEL:PURPOSE$ p STR:= ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   GET-PURPOSE GET-PURPOSE-U @ >str p STR:= ASSERT
   PUT-PURPOSE PUT-PURPOSE-U @ >str p STR:= ASSERT ;
\ A journal get and put read the purpose of the request they receive.
: JOURNAL-PURPOSE ( -- )
   0 [: PURPOSE-GET ;] [: PURPOSE-PUT ;] M MODEL:JOURNAL!
   s" assemble" PURPOSE-HEARD
   s" reason" PURPOSE-HEARD ;


TYPED-VARIABLE RECORD-W JSON:writer

\ Makes the kept record its origin, configuration and content, with the reply
\ as its response.
: RECORD-AS ( str JSON:value ^VEC:vector<u8> -- )
   {: reply:str rec v:^ :}
   RECORD-W v JSON:OPEN JSON:WRITE-OBJECT-START
   s" origin" rec s" origin" FOUND JSON:TEXT$ JSON:WRITE-FIELD-RAW
   JSON:WRITE-COMMA s" configuration"
   rec s" configuration" FOUND JSON:TEXT$ JSON:WRITE-FIELD-RAW
   JSON:WRITE-COMMA s" response" reply JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" content" rec s" content" FOUND JSON:TEXT$ JSON:WRITE-FIELD-RAW
   JSON:WRITE-OBJECT-END JSON:CLOSE
   v VEC:BYTES {: b:str :}
   b JOURNAL-RECORD 65536 SPAN:MAKE SPAN:COPY
   b STR:LEN JOURNAL-RECORD-U ! ;


\ The reply, which ends with FIXED-USAGE$ and its closing brace, without the
\ usage.
: UNCOUNTED ( str -- str )
   {: reply:str :}
   MODEL-PEER:FIXED-USAGE$ {: u:str :}
   reply STR:LEN u STR:LEN - 1- {: kept:n :}
   kept 0 > ASSERT
   reply STR:DATA kept + u STR:LEN >str u STR:= ASSERT
   reply STR:DATA kept + u STR:LEN + c@ [char] } = ASSERT
   reply STR:DATA kept >str ;


\ Keeps the kept record with the usage cut from its reply, as a record saved
\ from a reply that carried none.
: UNCOUNTED-RECORD ( -- )
   RECORD$ JSON:PARSE OBJECT {: rec :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: r:^ :}
   [:
      rec s" response" FOUND [: UNCOUNTED r VEC:APPEND ;] JSON:WITH-STRING
      s" }" r VEC:APPEND
      r VEC:BYTES rec v RECORD-AS
   ;] [: v VEC:DELETE r VEC:DELETE ;] finally ;


create GOT 32768 allot    \ the journal input KEEP-GET last received
variable GOT-U
variable GOT-NS           \ TIME:MONO-NS as KEEP-GET last ran
: GOT$ ( -- str ) GOT GOT-U @ >str ;
\ A journal getter that never hits and keeps the input it receives and when.
: KEEP-GET ( n str ^VEC:vector<u8> -- bool )
   {: ctx:n input:str out:^ :}
   input STR:LEN 32768 <= ASSERT
   input GOT 32768 SPAN:MAKE SPAN:COPY input STR:LEN GOT-U !
   TIME:MONO-NS GOT-NS !
   false ;


\ A recorded, journaled chat that faults records a failed record; PURPOSE! and
\ CHAT then send the same body, which the journal looks up and puts under the
\ same input it looked the first try up under, and record an ok record.
: RECORDED-RESEND ( -- )
   TEST-RECORDER
   0 [: KEEP-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   RECORDS-MADE @ {: made:n :}
   MODEL-PEER:CALLS@ {: calls:n :}
   PURPOSE s" valid" ASK
   s" http-error" MODEL-PEER:FAIL-NEXT
   CHAT-CODE MODEL:E-UNAVAILABLE = ASSERT
   MODEL-PEER:CALLS@ calls 1+ = ASSERT
   RECORDS-MADE @ made 1+ = ASSERT
   s" purpose" RECORDED s" assemble" STR-IS
   s" outcome" RECORDED s" failed" STR-IS
   GOT$ ASKED$ STR:= ASSERT
   KEEP-SENT
   0 GOT-U ! 0 JOURNAL-INPUT-U !
   PURPOSE M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ calls 2 + = ASSERT
   RECORDS-MADE @ made 2 + = ASSERT
   s" purpose" RECORDED s" assemble" STR-IS
   s" outcome" RECORDED s" ok" STR-IS
   GOT$ ASKED$ STR:= ASSERT
   INPUT$ ASKED$ STR:= ASSERT
   SENT-AGAIN ;


TYPED-VARIABLE TAKEN ^VEC:vector<u8>   \ what M's recorder took
variable TOOK                          \ whether REPLY-RECORD last answered true
variable TAKE-ID                       \ the call id the last take named
\ The record taken for call id into TAKEN, whose `>` goes.
: TAKE ( n -- ) dup TAKE-ID ! TAKEN @ M MODEL:REPLY-RECORD TOOK ! ;
: TAKEN$ ( -- str ) TAKEN @ VEC:BYTES ;
: TAKE-RESET ( -- )
   TAKEN @ 0 VEC:RESIZE s" >" TAKEN @ VEC:APPEND
   false TOOK ! 0 TAKE-ID ! 0 LOCK-RUNS ! 0 LOCK-ENDS ! ;
\ A recorder that takes its send's record as TEST-RECORD's call; the text it
\ was handed is unchanged after.
: TAKE-RECORD ( n str -- n )
   {: ctx:n record:str :}
   ctx record TEST-RECORD {: id:n :}
   id TAKE
   record RECORDER$ STR:= ASSERT
   id ;
\ A recorder that takes the record its put gets, then throws.
: TAKE-THROW ( n str -- n ) drop drop 0 TAKE E-RECORDER throw ;
: TAKING ( [ n str -- n ] -- )
   {: record :}
   0 record [: TEST-REJECT ;] M MODEL:RECORDER! TAKE-RESET ;


\ The request the last chat kept, asked for again, has the input t.
: KEPT-INPUT ( str -- ) {: t:str :}
   PURPOSE M MODEL:JOURNAL-INPUT$ t STR:= ASSERT ;


\ The chat request `text` ends in `code`, 0 for none.
: ENDS ( str n -- )
   {: s:str code:n :} PURPOSE s PREP CHAT-CODE code = ASSERT ;


\ A recorder that never asks has the put run. One that takes its record has
\ none: it took what the put was given for the same reply under the same id.
\ One that takes it and throws has the put run, given that record.
: TAKEN-AS-PUT ( str n -- )
   {: s:str code:n :}
   COUNTED-JOURNAL TEST-RECORDER
   s code ENDS
   ARRIVED-PUTS @ 1 = ASSERT
   -1 RECORDS-MADE +!
   [: TAKE-RECORD ;] TAKING
   s code ENDS
   ARRIVED-PUTS @ 1 = ASSERT
   TOOK @ ASSERT
   M MODEL:CALL-ID TAKE-ID @ = ASSERT
   M MODEL:RECORD-FAULT 0= ASSERT
   TAKEN$ RECORD$ STR:= ASSERT
   code 0<> if INPUT$ KEPT-INPUT then
   [: TAKE-THROW ;] TAKING
   s code 0= if E-RECORDER else code then ENDS
   ARRIVED-PUTS @ 2 = ASSERT
   TOOK @ ASSERT
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   TAKEN$ RECORD$ STR:= ASSERT
   INPUT$ KEPT-INPUT ;


\ A call other than a chat that a recorder takes the record of has no put: it
\ took what the put was given for the same reply under the same id.
: KIND-TAKEN ( [ -- ] -- )
   {: call :}
   COUNTED-JOURNAL TEST-RECORDER
   PURPOSE call execute
   ARRIVED-PUTS @ 1 = ASSERT
   -1 RECORDS-MADE +!
   [: TAKE-RECORD ;] TAKING
   PURPOSE call execute
   ARRIVED-PUTS @ 1 = ASSERT
   TOOK @ ASSERT
   TAKEN$ RECORD$ STR:= ASSERT ;


\ The recorder ran once, asked for its record and got none.
: TOOK-NONE ( -- )
   TAKE-ID @ RECORDS-MADE @ = ASSERT
   TOOK @ 0= ASSERT
   TAKEN$ STR:LEN 0= ASSERT ;


\ A send the journal keeps nothing of gives its recorder no record, and the
\ chat's request is asked for again under the input it was sent under.
: TAKEN-NONE ( str n -- )
   {: s:str code:n :}
   TAKE-RESET
   s ASK
   s code ENDS
   TOOK-NONE
   ASKED$ KEPT-INPUT ;


\ REPLY-RECORD is E-STATE while no recorder of the call runs.
: TAKE-CODE ( -- n ) 0 [: TAKE 0 ;] CODE-OF ;
variable PUT-TAKE    \ what TAKE-CODE gave in a put
: TAKE-PUT ( n str str -- ) drop drop drop TAKE-CODE PUT-TAKE ! ;


\ A record a recorder took replays as the one a put got: the call id it
\ names, no request, no recorder run.
: TAKEN-REPLAYS ( -- )
   [: TAKE-RECORD ;] TAKING
   s" valid" 0 ENDS
   RECORDS-MADE @ {: made:n :}
   MODEL-PEER:CALLS@ {: calls:n :}
   0 TAKE-ID !
   PURPOSE s" valid" ASK
   TAKEN$ M MODEL:REPLAY TRUE-CONTENT$ STR:= ASSERT
   M MODEL:CALL-ID made = ASSERT
   RECORDS-MADE @ made = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   TAKE-ID @ 0= ASSERT
   TAKE-CODE MODEL:E-STATE = ASSERT ;


\ M's recorder takes the record its journal's put gets and no put runs; a
\ send that leaves none gives none.
: TAKEN-RECORDS ( -- )
   false RECORDER-FAIL !
   s" valid" 0 TAKEN-AS-PUT
   s" length" MODEL:E-INCOMPLETE TAKEN-AS-PUT
   s" too-large" MODEL:E-CAPACITY TAKEN-AS-PUT
   [: EMBEDDINGS ;] KIND-TAKEN
   s" kind" RECORDED s" embedding" STR-IS
   [: s" valid" PREP M MODEL:COUNT-INPUT drop ;] KIND-TAKEN
   s" kind" RECORDED s" input_tokens" STR-IS
   [: s" valid" PREP M MODEL:COMPACT ;] KIND-TAKEN
   s" kind" RECORDED s" compaction" STR-IS
   COUNTED-JOURNAL
   [: TAKE-RECORD ;] TAKING
   s" plain-json" MODEL:E-RESPONSE TAKEN-NONE
   s" http-error" MODEL:E-UNAVAILABLE TAKEN-NONE
   TAKE-RESET
   PURPOSE HOLD
   M MODEL:CANCEL ASSERT
   CANCELLED
   TOOK-NONE
   ARRIVED-PUTS @ 0= ASSERT
   TAKEN-REPLAYS
   0 PUT-TAKE !
   0 [: CAPTURE-GET ;] [: TAKE-PUT ;] M MODEL:JOURNAL!
   TEST-RECORDER
   s" valid" 0 ENDS
   PUT-TAKE @ MODEL:E-STATE = ASSERT ;


\ With no journal a recorder gets no record.
: UNJOURNALED-TAKE ( -- )
   [: TAKE-RECORD ;] TAKING
   s" valid" 0 ENDS
   TOOK-NONE ;


: LOCKED-TAKE ( n str -- n ) drop drop LOCK-ONCE 1 TAKE 1 ;
: TAKE-LOCKED ( n str -- n ) drop drop 1 TAKE LOCK-ONCE 1 ;


\ An owed recorder that no task runs gives no record.
: OWED-TAKE ( -- ) TAKE-CODE MODEL:E-STATE = ASSERT AWAIT-WORK ;


\ A halt cuts M's recorder at its first run; its run again takes the record
\ and leaves nothing owed, and no put runs.
: TAKE-HALTED ( [ n str -- n ] -- )
   {: record :}
   0 LOCK-ENTERED TASK:SEMAPHORE-INIT
   COUNTED-JOURNAL
   record TAKING
   PURPOSE s" valid" PREP
   ['] OWED-TAKE LOCK-HALTED CANCELLED RAN-OWED M MODEL:CLOSE RAN-OWED
   TOOK @ ASSERT
   ARRIVED-PUTS @ 0= ASSERT
   LOCK-ENTERED TASK:SEMAPHORE-DESTROY ;


\ A recorder cut after it took the record takes the same bytes again.
: TAKE-CUT ( -- )
   [: LOCKED-TAKE ;] TAKE-HALTED
   TAKEN$ {: once:str :}
   once KEPT 65536 SPAN:MAKE SPAN:COPY once STR:LEN KEPT-U !
   KEPT$ s" call_id" MEMBER 1 INT-IS
   SETUP
   [: TAKE-LOCKED ;] TAKE-HALTED
   TAKEN$ KEPT$ STR:= ASSERT ;


EXPORT MODEL:TAKE-PREPARED   \ whether JOURNAL-INPUT$ left the call a request to send
create JUDGED 32768 allot          \ the request JUDGE last read
variable JUDGED-U
: JUDGED$ ( -- str ) JUDGED JUDGED-U @ >str ;
\ A reject that reads the judged chat's request, the same twice.
: JUDGE ( n n -- )
   drop drop
   M MODEL:JOURNAL-INPUT$ {: s:str :}
   s JUDGED 32768 SPAN:MAKE SPAN:COPY s STR:LEN JUDGED-U !
   M MODEL:JOURNAL-INPUT$ JUDGED$ STR:= ASSERT ;
: JUDGE-THROW ( n n -- ) JUDGE E-RECORDER throw ;
: REJECT-CODE ( -- n ) 0 [: drop M MODEL:REJECTED 0 ;] CODE-OF ;


\ REJECTED, ending in `code`, reads the request t of M's last chat and leaves
\ nothing prepared.
: JUDGES ( str n -- )
   {: t:str code:n :}
   0 JUDGED-U !
   REJECT-CODE code = ASSERT
   t STR:LEN 0<> ASSERT
   JUDGED$ t STR:= ASSERT
   M TAKE-PREPARED 0= ASSERT ;

\ REJECTED's reject gets E-STATE in place of a request.
: UNJUDGED ( -- ) REJECT-CODE MODEL:E-STATE = ASSERT ;


\ The chat `text`, ending in `code`, has its record taken, and its reject
\ reads the request the journal looked up.
: TAKEN-JUDGED ( str n -- )
   0 GOT-U ! ENDS GOT$ 0 JUDGES ;


\ A chat the reject judged keeps its reply and is used up.
: USED-UP ( -- )
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   PURPOSE CHAT-CODE MODEL:E-STATE = ASSERT ;


\ The rejects of chats sent again, each looked up again: at the standard
\ tier, and after a rest.
: RESENT-JUDGED ( -- )
   s" flex" M MODEL:SERVICE-TIER! true M MODEL:TIER-RESEND!
   RESEND-MARK
   s" flex-then" 0 TAKEN-JUDGED
   SENDS-SINCE 2 = ASSERT
   s" " M MODEL:SERVICE-TIER! false M MODEL:TIER-RESEND!
   60000 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   s" valid" 0 TAKEN-JUDGED
   SENDS-SINCE 2 = ASSERT
   0 M MODEL:RESEND-WAIT! ;


\ The rejects of a chat whose put ran, then of it replayed by the journal and
\ by REPLAY, whose input the call holds.
: HELD-JUDGED ( -- )
   0 [: TEST-RECORD ;] [: JUDGE ;] M MODEL:RECORDER!
   s" valid" 0 ENDS
   INPUT$ GOT$ STR:= ASSERT
   INPUT$ 0 JUDGES
   USED-UP
   true JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   MODEL-PEER:CALLS@ {: calls:n :}
   s" valid" 0 ENDS
   INPUT$ 0 JUDGES
   PURPOSE s" valid" ASK
   RECORD$ M MODEL:REPLAY TRUE-CONTENT$ STR:= ASSERT
   ASKED$ 0 JUDGES
   USED-UP
   MODEL-PEER:CALLS@ calls = ASSERT ;


\ In the recorder's reject JOURNAL-INPUT$ gives the request of the chat judged,
\ however it was sent and ended, or is E-STATE: once a setter ran, the next
\ request was built or finished, or a count ran since that chat.
: JUDGED-CHATS ( -- )
   SETUP
   \ Its lines name it, so the cases that count theirs do not find them.
   s" judged" M MODEL:LOG-NOTE!
   0 [: TAKE-RECORD ;] [: JUDGE ;] M MODEL:RECORDER!
   PURPOSE s" valid" ASK
   M MODEL:CHAT drop
   ASKED$ 0 JUDGES
   0 [: KEEP-GET ;] [: COUNTED-PUT ;] M MODEL:JOURNAL!
   0 ARRIVED-PUTS !
   s" valid" 0 TAKEN-JUDGED
   USED-UP
   s" length" MODEL:E-INCOMPLETE TAKEN-JUDGED
   GOT$ KEPT-INPUT
   s" too-large" MODEL:E-CAPACITY TAKEN-JUDGED
   s" plain-json" MODEL:E-RESPONSE TAKEN-JUDGED
   PURPOSE HOLD
   M MODEL:CANCEL ASSERT
   CANCELLED
   GOT$ 0 JUDGES
   RESENT-JUDGED
   s" reason" s" test-generation" s" low" s" " M MODEL:PURPOSE-MODEL!
   s" reason" M MODEL:PURPOSE! s" valid" PREP M MODEL:CHAT drop
   GOT$ s" configuration" MEMBER s" effort" FOUND s" low" STR-IS
   GOT$ 0 JUDGES
   s" valid" 0 ENDS
   s" Read source evidence." M MODEL:SYSTEM!
   UNJUDGED
   s" valid" 0 ENDS
   s" length" PREP UNJUDGED
   s" length" MODEL:E-INCOMPLETE ENDS
   PURPOSE UNJUDGED
   s" valid" 0 ENDS
   PURPOSE s" length" ASK UNJUDGED
   PURPOSE s" valid" PREP M MODEL:COUNT-INPUT drop UNJUDGED
   0 [: TAKE-RECORD ;] [: JUDGE-THROW ;] M MODEL:RECORDER!
   s" valid" 0 ENDS
   GOT$ E-RECORDER JUDGES
   ARRIVED-PUTS @ 0= ASSERT
   HELD-JUDGED
   M MODEL:CLOSE ;


: TAKES ( -- )
   HEAP:ALLOCATOR VEC:NEW-BYTES TAKEN !
   [:
      SETUP UNJOURNALED-TAKE TAKEN-RECORDS
      M MODEL:CLOSE
      SETUP TAKE-CUT
      JUDGED-CHATS
   ;] [: TAKEN @ VEC:DELETE ;] finally ;


\ Serves M until the call rests; a SERVE that lands it fails the test at once.
: SERVE-TO-REST ( -- )
   begin M MODEL:RESEND-DUE 0= while
      M MODEL:SERVE 0= ASSERT
      SERVE-PAUSE
   repeat ;


\ Cancels M from another task once the AWAIT is parked.
: CANCEL-WORK ( -- )
   TEST-WAIT:MAIN-PARKS
   M MODEL:CANCEL bool>n TASK:RETURN ;


\ Takes every hint pending on this task's park.
: DRAIN-HINTS ( -- ) begin 0 >MS TASK:WAIT-MS 0= until ;


\ AWAITs M, which lands E-CANCELLED, and joins the work task, its answer
\ passing the test. The AWAIT's park took the wake, which leaves no hint
\ pending on this task.
: AWAIT-WOKEN ( [ n -- bool ] -- )
   {: test :}
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   WORK-TASK TASK:JOIN MATCH result
      ok OF test execute ASSERT ENDOF
      err OF drop FAIL ENDOF
   ;MATCH
   0 >MS TASK:WAIT-MS 0= ASSERT ;


variable MATCHES   \ COUNT-BY's count
\ How many captured lines, after their stamps, pass the test against SB.
: COUNT-BY ( [ str str -- bool ] -- n )
   {: pred :}
   0 MATCHES !
   LOG$ {: a:str :}
   0 a STR:LEN 0 ?do
      a STR:DATA i + c@ LF = if
         i over - over a STR:DATA swap + swap >str SB$ pred execute if 1 MATCHES +! then
         drop i 1+
      then
   loop drop MATCHES @ ;


\ How many captured lines are SB's pattern.
: SB-COUNT ( -- n ) [: PATTERN-LINE? ;] COUNT-BY ;


\ A count now k more than `same`, and LINES k more than `before`.
: NEW-LINES ( n n n n -- )
   {: now:n same:n before:n k:n :}
   LINES before k + = now same k + = and
   dup 0= if SB$ type cr LOG$ type then ASSERT ;


\ SB-COUNT is one more than `same` and LINES one more than `before`.
: ONE-LINE ( n n -- )
   {: same:n before:n :}
   SB-COUNT same before 1 NEW-LINES ;


variable REST-LOW    \ the rest REST-LINE? looks for: its ms, at least this,
variable REST-HIGH   \ at most this,
variable REST-NTH    \ and the resend it names
: REST-IS ( n n n -- ) REST-NTH ! REST-HIGH ! REST-LOW ! ;


\ The index past the literal the text holds at the index, -1 for none or when
\ the index is -1.
: AFTER ( str n str -- n )
   {: text:str at:n lit:str :}
   at 0 < if -1 exit then
   text STR:DATA at + text STR:LEN at - >str lit STR:STARTS-WITH? 0= if -1 exit then
   at lit STR:LEN + ;


\ Whether the text ends at the index with PLACE+'s place.
: PLACED? ( str n -- bool )
   {: text:str at:n :}
   text at s" , " AFTER {: to:n :}
   NOTE-U @ 0<> if
      text text to NOTE-TEXT NOTE-U @ >str AFTER s" : " AFTER
   else to then {: from:n :}
   text from PLACE-TEXT PLACE-U @ >str AFTER text STR:LEN = ;


\ The index past one or more digits at the index, -1 for none.
: NUMBER-END ( str n -- n )
   {: text:str at:n :}
   at 0 < if -1 exit then
   text at DIGITS-PAST {: end:n :}
   end at = if -1 exit then
   end ;


\ Whether a captured line, after its stamp, is the pattern, then REST-IS's
\ rest, `, rests <ms> ms before resend <nth>, <sum> ms in rests` with sum at
\ least ms, then PLACE+'s place.
: REST-LINE? ( str str -- bool )
   {: line:str want:str :}
   line STR:LEN DATE:TIME-LEN < if false exit then
   line UNSTAMPED {: text:str :}
   text text want PATTERN-LEN s" , rests " AFTER {: ms-at:n :}
   text ms-at NUMBER-END {: ms-end:n :}
   ms-end 0 < if false exit then
   text ms-at ms-end DIGITS-VALUE {: ms:n :}
   ms REST-LOW @ < ms REST-HIGH @ > or if false exit then
   text ms-end s"  ms before resend " AFTER {: nth-at:n :}
   text nth-at NUMBER-END {: nth-end:n :}
   nth-end 0 < if false exit then
   text nth-at nth-end DIGITS-VALUE REST-NTH @ <> if false exit then
   text nth-end s" , " AFTER {: sum-at:n :}
   text sum-at NUMBER-END {: sum-end:n :}
   sum-end 0 < if false exit then
   text sum-at sum-end DIGITS-VALUE ms < if false exit then
   text text sum-end s"  ms in rests" AFTER PLACED? ;


: REST-COUNT ( -- n ) [: REST-LINE? ;] COUNT-BY ;


\ REST-COUNT is one more than `same` and LINES one more than `before`.
: ONE-REST ( n n -- )
   {: same:n before:n :}
   REST-COUNT same before 1 NEW-LINES ;


\ Whether a captured line, after its stamp, is the pattern, then the wait for
\ another key, `, waits for another key, <sum> ms in rests` with REST-IS's ms
\ as the sum, then PLACE+'s place.
: WAIT-LINE? ( str str -- bool )
   {: line:str want:str :}
   line STR:LEN DATE:TIME-LEN < if false exit then
   line UNSTAMPED {: text:str :}
   text text want PATTERN-LEN s" , waits for another key, " AFTER {: sum-at:n :}
   text sum-at NUMBER-END {: sum-end:n :}
   sum-end 0 < if false exit then
   text sum-at sum-end DIGITS-VALUE {: sum:n :}
   sum REST-LOW @ < sum REST-HIGH @ > or if false exit then
   text text sum-end s"  ms in rests" AFTER PLACED? ;


: WAIT-COUNT ( -- n ) [: WAIT-LINE? ;] COUNT-BY ;


\ WAIT-COUNT is one more than `same` and LINES one more than `before`.
: ONE-WAIT ( n n -- )
   {: same:n before:n :}
   WAIT-COUNT same before 1 NEW-LINES ;


: NOTE$ ( -- str ) s" job 9 assemble" ;


\ SB holds a chat line at the level, then the text; its place names NOTE$.
: NOTED ( str str -- )
   {: level:str tail:str :}
   level CHAT-LINE NOTE$ PLACE-NOTE
   tail SB-APPEND ;


\ NOTED for a reply that named its response id.
: ID-NOTED ( str str -- )
   {: level:str tail:str :}
   level CHAT-ID-LINE NOTE$ PLACE-NOTE
   tail SB-APPEND ;


\ The last record's send was throttled, or holds no throttled member.
: THROTTLED ( -- ) s" throttled" RECORDED JSON:TEXT$ s" true" STR:= ASSERT ;
: UNTHROTTLED ( -- ) RECORDER$ JSON:PARSE OBJECT s" throttled" HAS? 0= ASSERT ;


\ Starts M's chat, which the provider answers 503 with the longest
\ Retry-After, so only a wake ends the AWAIT's park: it is recorded failed,
\ not throttled, and rests started, SERVE answering false and sending
\ nothing, and the work task CANCELs it. The AWAIT's park takes the CANCEL's
\ wake. Answers REST-COUNT and LINES from before the start.
: CANCELLED-REST ( -- n n )
   REST-COUNT LINES
   DRAIN-HINTS
   RESEND-MARK
   s" http-busy" s" 900" MODEL-PEER:FAIL-AFTER
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" failed" STR-IS
   UNTHROTTLED
   M MODEL:RESEND-DUE {: due:n :}
   M MODEL:SERVE 0= ASSERT
   M MODEL:RESEND-DUE due = ASSERT
   SENDS-SINCE 1 = ASSERT
   ['] CANCEL-WORK WORK-TASK TASK:ACTIVATE
   [: 0<> ;] AWAIT-WOKEN ;


\ With RESEND-WAIT! a chat the provider answers 503 is recorded failed, its
\ one line names the note and the rest, and it rests started: SERVE answers
\ false and sends nothing until it is due, and a CANCEL from another task
\ wakes the AWAIT parked on it, which ends at once with a cancelled record
\ and no line.
: RESTS-CANCELLED ( -- )
   60000 M MODEL:RESEND-WAIT!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms, unavailable" NOTED
   900000 901000 1 REST-IS
   CANCELLED-REST {: same:n before:n :}
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   M MODEL:RESEND-DUE 0= ASSERT
   same before ONE-REST ;


\ With a 1 s wait and a Retry-After of 1 s, an AWAIT entered before the due
\ time waits for it: the resend's journal lookup, which comes before its
\ dispatch, runs at or after it. AWAIT gives the reply to the same body, its
\ flex tier included, looked up and put under the same journal input.
: RESTS-AWAITED ( -- )
   s" flex" M MODEL:SERVICE-TIER!
   1000 M MODEL:RESEND-WAIT!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms, unavailable" NOTED
   1000 2000 1 REST-IS
   REST-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   s" http-busy" s" 1" MODEL-PEER:FAIL-AFTER
   PURPOSE s" valid" ASK
   M MODEL:START
   SERVE-TO-REST
   same before ONE-REST
   GOT$ ASKED$ STR:= ASSERT
   KEEP-SENT
   0 GOT-U ! 0 GOT-NS ! 0 JOURNAL-INPUT-U !
   M MODEL:RESEND-DUE {: due:n :}
   due 0<> ASSERT
   M MODEL:AWAIT
   GOT-NS @ due >= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" purpose" RECORDED s" assemble" STR-IS
   SENT-AGAIN
   GOT$ ASKED$ STR:= ASSERT
   INPUT$ ASKED$ STR:= ASSERT
   same before ONE-REST
   s" " M MODEL:SERVICE-TIER! ;


\ With RESEND-WAIT! off the 503 ends the call, with its one warning line.
: RESTS-OFF ( -- )
   0 M MODEL:RESEND-WAIT!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms" NOTED PLACE+
   SB-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" MODEL:E-UNAVAILABLE FAILS
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" failed" STR-IS
   same before ONE-LINE
   M MODEL:RESEND-DUE 0= ASSERT ;


: RESTS ( -- )
   TEST-RECORDER
   0 [: KEEP-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   NOTE$ M MODEL:LOG-NOTE!
   RESTS-CANCELLED RESTS-AWAITED RESTS-OFF
   s" " M MODEL:LOG-NOTE! ;


variable LANDED-CANCELLED   \ CANCELLING-RECORD's CANCEL answer
\ A recorder that records the call, then CANCELs M after the first record since
\ RESEND-MARK: it runs in ACCOUNT, after the send has landed and before the
\ tier and resend machines sense it.
: CANCELLING-RECORD ( n str -- n )
   TEST-RECORD
   RECORDS-SINCE 1 = if M MODEL:CANCEL LANDED-CANCELLED ! then ;


\ Starts the chat PREP built and serves it to AWAIT, M's recorder CANCELLING-RECORD;
\ the AWAIT's fault, at once.
: CANCELLED-LANDING ( -- n )
   0 [: CANCELLING-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   false LANDED-CANCELLED !
   M MODEL:START
   AWAIT-CODE
   TEST-RECORDER ;


\ A CANCEL of a send that landed with a 503, RESEND-WAIT! on, before the call
\ rests answers true and keeps it from resting: AWAIT throws E-CANCELLED at
\ once, the failed record followed by a cancelled one, nothing is sent again,
\ and the send's failure line, naming the note, is written once. With
\ RESEND-WAIT! off the send would not be sent again: the CANCEL answers false
\ and AWAIT throws the send's own fault, with the same one line.
: LANDED-CANCEL ( -- )
   NOTE$ M MODEL:LOG-NOTE!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms" NOTED PLACE+
   60000 M MODEL:RESEND-WAIT!
   SB-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP CANCELLED-LANDING MODEL:E-CANCELLED = ASSERT
   LANDED-CANCELLED @ 0<> ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   M MODEL:RESEND-DUE 0= ASSERT
   same before ONE-LINE
   0 M MODEL:RESEND-WAIT!
   SB-COUNT LINES {: again:n after:n :}
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP CANCELLED-LANDING MODEL:E-UNAVAILABLE = ASSERT
   LANDED-CANCELLED @ 0= ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" failed" STR-IS
   again after ONE-LINE
   s" " M MODEL:LOG-NOTE! ;


\ With RESEND-WAIT! a send whose key read the store rejects sends nothing and
\ rests: its one line names the note, the key's service, account and reason
\ and the rest. Sent again when due and rejected the same way, it writes one
\ more such line, of the next resend, and no failure line; once the store
\ answers, the resend is served.
: KEY-RESTS ( -- )
   TEST-RECORDER
   1 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   SERVICE$ ACCOUNT$ M MODEL:API-KEY!
   KEY$ STORE
   s" warn" s" SECRET:E-UNAVAILABLE key service " NOTED
   SERVICE$ SB-APPEND s" , account " SB-APPEND ACCOUNT$ SB-APPEND
   s" : store unavailable, secret" SB-APPEND
   0 1 2 REST-IS REST-COUNT {: again:n :}
   0 1 1 REST-IS REST-COUNT LINES {: same:n before:n :}
   SECRET:E-UNAVAILABLE READ-FAULT!
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   M MODEL:RESEND-DUE {: due:n :}
   due 0<> ASSERT
   same before ONE-REST
   begin mono-ns due < while 1 >MS TASK:SLEEP repeat
   M MODEL:SERVE 0= ASSERT
   M MODEL:RESEND-DUE {: next:n :}
   next 0<> next due <> and ASSERT
   0 1 2 REST-IS again before 1+ ONE-REST
   SENDS-SINCE 0= ASSERT
   RECORDS-SINCE 0= ASSERT
   0 READ-FAULT!
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   LINES before 2 + = ASSERT
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE!
   FIXTURE-KEY ;


\ A note longer than the 64 KiB a pipe holds on macOS and Linux, so a line
\ that carries it is written into a pipe nobody drains only in part.
262144 constant LONG-U
create LONG-NOTE LONG-U allot
\ How many of the note's bytes in a row CUT-REST-WORK reads before it CANCELs.
1024 constant NOTE-RUN
create PIPE-BYTE 1 allot
create PIPE-CHUNK 4096 allot
variable PIPE-R      \ the read end of the pipe fd 2 writes to
variable SAVED-ERR   \ fd 2's capture file while the pipe holds fd 2

: PIPE-IN ( -- fd ) PIPE-R @ >FD ;


\ Sends fd 2 into a new pipe, keeping its capture file aside.
: ERR-TO-PIPE ( -- )
   FD:PIPE-PAIR {: r:fd w:fd :}
   r FD>N PIPE-R !
   FD:STDERR FD:DUPLICATE FD>N SAVED-ERR !
   w FD:STDERR!
   w FD>N OS-FILE:CLOSE ;


\ Gives fd 2 its capture file back, which ends the pipe for its reader.
: ERR-BACK ( -- )
   SAVED-ERR @ >FD FD:STDERR!
   SAVED-ERR @ OS-FILE:CLOSE ;


: PIPE-BYTE@ ( -- n )
   PIPE-IN PIPE-BYTE 1 SPAN:MAKE FD:READ-EXACT MATCH FD:fill
      full OF ENDOF
      eof OF drop FAIL ENDOF
   ;MATCH
   PIPE-BYTE c@ ;


\ Reads the pipe until NOTE-RUN of the note's bytes in a row: the line that
\ carries it is then being written, held until the pipe is drained.
: NOTE-REACHED ( -- )
   0 begin
      PIPE-BYTE@ [char] x = if 1+ else drop 0 then
      dup NOTE-RUN >=
   until drop ;


\ Reads the pipe to its end.
: PIPE-DRAIN ( -- )
   begin
      PIPE-IN PIPE-CHUNK 4096 SPAN:MAKE FD:READ-EXACT MATCH FD:fill
         full OF false ENDOF
         eof OF drop true ENDOF
      ;MATCH
   until ;


\ CANCELs M while its starter writes the rest line, then drains the pipe.
: CUT-REST-WORK ( -- )
   NOTE-REACHED
   M MODEL:CANCEL bool>n {: answer:n :}
   PIPE-DRAIN
   answer TASK:RETURN ;


\ Serves M until it lands or rests; answers whether it landed.
: SERVE-SETTLED ( -- bool )
   begin M MODEL:SERVE 0= while
      M MODEL:RESEND-DUE 0<> if false exit then
      SERVE-PAUSE
   repeat true ;


\ A CANCEL after the 503 send was sensed for a rest, and before the rest's
\ start was published, lands the call E-CANCELLED in that SERVE, so a caller
\ never parks on it. The CANCEL comes while the starter writes the rest line,
\ its note longer than the pipe fd 2 then goes to; MODEL runs no callback in
\ that window.
: CUT-REST ( -- )
   TEST-RECORDER
   LONG-NOTE LONG-U XS
   60000 M MODEL:RESEND-WAIT!
   LONG-NOTE LONG-U >str M MODEL:LOG-NOTE!
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   ERR-TO-PIPE
   ['] CUT-REST-WORK WORK-TASK TASK:ACTIVATE
   SERVE-SETTLED {: landed:bool :}
   ERR-BACK
   WORK-TASK TASK:JOIN MATCH result
      ok OF 0<> ASSERT ENDOF
      err OF drop FAIL ENDOF
   ;MATCH
   PIPE-R @ OS-FILE:CLOSE
   landed ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   M MODEL:RESEND-DUE 0= ASSERT
   s" " M MODEL:LOG-NOTE!
   0 M MODEL:RESEND-WAIT! ;


\ Starts M's chat, serves it until it rests, then waits for STOP-GO and
\ AWAITs it.
: REST-AWAIT-WORK ( -- )
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   STOP-READY TASK:SIGNAL-SEM
   STOP-GO TASK:WAIT-SEM
   M MODEL:AWAIT
   0 TASK:RETURN ;


\ CANCELs and AWAITs M on the task that started it; returns AWAIT's fault.
: CANCEL-AWAIT-WORK ( -- )
   M MODEL:CANCEL drop
   AWAIT-CODE TASK:RETURN ;


\ A halt of a resting call's starter, pending as it AWAITs the due rest, is
\ served before the resend begins: nothing is looked up or sent and the call
\ stays resting, until its starter CANCELs and AWAITs it E-CANCELLED.
: HALT-AT-DUE ( -- )
   TEST-RECORDER
   0 [: KEEP-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   1 M MODEL:RESEND-WAIT!
   0 STOP-READY TASK:SEMAPHORE-INIT
   0 STOP-GO TASK:SEMAPHORE-INIT
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   ['] REST-AWAIT-WORK WORK-TASK TASK:ACTIVATE
   STOP-READY TASK:WAIT-SEM
   M MODEL:RESEND-DUE {: due:n :}
   due 0<> ASSERT
   0 GOT-U !
   begin mono-ns due < while 1 >MS TASK:SLEEP repeat
   WORK-TASK TASK:HALT
   STOP-GO TASK:SIGNAL-SEM
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF drop ENDOF
   ;MATCH
   M MODEL:RESEND-DUE due = ASSERT
   GOT-U @ 0= ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   ['] CANCEL-AWAIT-WORK WORK-TASK TASK:ACTIVATE
   WORK-TASK TASK:JOIN MATCH result
      ok OF MODEL:E-CANCELLED = ASSERT ENDOF
      err OF drop FAIL ENDOF
   ;MATCH
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   0 M MODEL:RESEND-WAIT!
   STOP-READY TASK:SEMAPHORE-DESTROY
   STOP-GO TASK:SEMAPHORE-DESTROY ;


\ A CANCEL of a resting call answers true and SERVE lands it E-CANCELLED; a
\ second CANCEL then answers true too, and records nothing more.
: CANCELLED-TWICE ( -- )
   TEST-RECORDER
   60000 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   M MODEL:CANCEL ASSERT
   M MODEL:SERVE ASSERT
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   0 M MODEL:RESEND-WAIT! ;


: UNAVAILABLE-GET ( n str ^VEC:vector<u8> -- bool )
   drop drop drop SECRET:E-UNAVAILABLE throw ;


\ With RESEND-WAIT! on, a journal lookup that throws SECRET:E-UNAVAILABLE
\ sends nothing, does not rest and writes no line: AWAIT throws the fault.
: LOOKUP-FAULT ( -- )
   0 [: UNAVAILABLE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   60000 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   LINES {: before:n :}
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   M MODEL:RESEND-DUE 0= ASSERT
   M MODEL:SERVE ASSERT
   AWAIT-CODE SECRET:E-UNAVAILABLE = ASSERT
   SENDS-SINCE 0= ASSERT
   LINES before = ASSERT
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE!
   0 [: CAPTURE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL! ;


: UNAVAILABLE-PUT ( n str str -- )
   drop drop drop SECRET:E-UNAVAILABLE throw ;


\ With RESEND-WAIT! on, a served send whose journal put throws
\ SECRET:E-UNAVAILABLE does not rest and is not sent again: AWAIT throws the
\ put's fault.
: PUT-FAULT ( -- )
   0 [: CAPTURE-GET ;] [: UNAVAILABLE-PUT ;] M MODEL:JOURNAL!
   60000 M MODEL:RESEND-WAIT!
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-SETTLED ASSERT
   M MODEL:RESEND-DUE 0= ASSERT
   AWAIT-CODE SECRET:E-UNAVAILABLE = ASSERT
   SENDS-SINCE 1 = ASSERT
   0 M MODEL:RESEND-WAIT!
   0 [: CAPTURE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL! ;


variable GET-CANCELLED   \ CANCEL-GET's CANCEL answer
\ A journal getter that CANCELs M, started with nothing sent, and misses.
: CANCEL-GET ( n str ^VEC:vector<u8> -- bool )
   drop drop drop M MODEL:CANCEL GET-CANCELLED ! false ;


\ A CANCEL before a send's failure lands keeps the failure's one line: the
\ journal lookup CANCELs the call, then its key read finds no key. AWAIT
\ throws E-CANCELLED, and the line names the note, the code and the key.
: CUT-KEY ( -- )
   0 [: CANCEL-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   SERVICE$ s" missing" M MODEL:API-KEY!
   NOTE$ M MODEL:LOG-NOTE!
   s" error" CHAT-LINE NOTE$ PLACE-NOTE
   s" MODEL:E-KEY key service " SB-APPEND SERVICE$ SB-APPEND
   s" , account missing: not found" SB-APPEND PLACE+
   SB-COUNT LINES {: same:n before:n :}
   false GET-CANCELLED !
   RESEND-MARK
   PURPOSE s" valid" PREP CHAT-CODE MODEL:E-CANCELLED = ASSERT
   GET-CANCELLED @ 0<> ASSERT
   SENDS-SINCE 0= ASSERT
   same before ONE-LINE
   s" " M MODEL:LOG-NOTE!
   FIXTURE-KEY
   0 [: CAPTURE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL! ;


\ A key the store reads and the provider rejects (401) is E-KEY, and its one
\ line names the key's service and account and that the provider rejected it.
: PROVIDER-KEY ( -- )
   SERVICE$ ACCOUNT$ M MODEL:API-KEY!
   s" rejected-key" STORE
   NOTE$ M MODEL:LOG-NOTE!
   s" error" CHAT-LINE NOTE$ PLACE-NOTE
   s" MODEL:E-KEY key service " SB-APPEND SERVICE$ SB-APPEND
   s" , account " SB-APPEND ACCOUNT$ SB-APPEND
   s" : rejected by the provider status 401 in # ms" SB-APPEND PLACE+
   SB-COUNT LINES {: same:n before:n :}
   PURPOSE s" valid" MODEL:E-KEY FAILS
   M MODEL:HTTP-STATUS 401 = ASSERT
   same before ONE-LINE
   s" " M MODEL:LOG-NOTE!
   KEY$ STORE
   FIXTURE-KEY ;


\ Starts M's chat with a 60 s RESEND-WAIT!. It rests on its first send, with
\ `sends` requests since RESEND-MARK and one line, SB's text then the rest;
\ a CANCEL then lands it E-CANCELLED with no more lines.
: RESTS-ON ( n -- )
   {: sends:n :}
   0 1000 1 REST-IS
   REST-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   SENDS-SINCE sends = ASSERT
   same before ONE-REST
   M MODEL:CANCEL ASSERT
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   same before ONE-REST ;


\ Starts M's chat of the text with a 60 s RESEND-WAIT!. It lands with the
\ code after `sends` requests since RESEND-MARK and does not rest; its one
\ line passes the counter's test against SB.
: SETTLES-ON ( str n [ -- n ] n -- )
   {: s:str code:n counted sends:n :}
   TIME:MONO-NS CHAT-NS !
   counted execute LINES {: same:n before:n :}
   RESEND-MARK
   PURPOSE s PREP M MODEL:START
   SERVE-SETTLED ASSERT
   M MODEL:RESEND-DUE 0= ASSERT
   AWAIT-CODE code = ASSERT
   SENDS-SINCE sends = ASSERT
   counted execute same before 1 NEW-LINES ;


\ A WARM! chat its output limit cuts, as SETTLES-ON starts it: it lands
\ E-INCOMPLETE after one send and writes no line.
: WARM-SETTLES ( -- )
   TIME:MONO-NS CHAT-NS !
   LINES {: before:n :}
   RESEND-MARK
   M MODEL:WARM!
   PURPOSE s" length" PREP M MODEL:START
   SERVE-SETTLED ASSERT
   AWAIT-CODE MODEL:E-INCOMPLETE = ASSERT
   SENDS-SINCE 1 = ASSERT
   LINES before = ASSERT ;


\ NOTED, then the fixture key's service and ", account ": a key fault's line
\ up to the account.
: KEY-NOTED ( str str -- )
   NOTED KEY-SERVICE$ SB-APPEND s" , account " SB-APPEND ;


\ A rest line's class, then what it says of a fault a person must settle.
: PERSON+ ( str -- )
   s" , " SB-APPEND SB-APPEND
   s" , a person must act, then the call goes on by itself" SB-APPEND ;


\ Waits until M's rest is due, and answers when it was.
: REST-OVER ( -- n )
   M MODEL:RESEND-DUE {: due:n :}
   begin mono-ns due < while 1 >MS TASK:SLEEP repeat
   due ;


\ Waits until M's rest is due, then serves the resend until it rests too.
: SERVE-RESENT ( -- )
   REST-OVER drop
   M MODEL:SERVE 0= ASSERT
   SERVE-TO-REST ;


\ Starts M's chat with a 1 ms RESEND-WAIT!. Broken before each, its first two
\ sends rest, `sends` requests each, the first with an error line and the
\ next with a warning, each `line`'s text for the level; mended, the third is
\ served and writes no line.
: RESTS-TWICE ( [ str -- ] [ -- ] [ -- ] n -- )
   {: line broken mended sends:n :}
   1 M MODEL:RESEND-WAIT!
   s" error" line execute  0 1 1 REST-IS
   REST-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   broken execute
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   same before ONE-REST
   s" warn" line execute  0 1 2 REST-IS
   REST-COUNT {: again:n :}
   broken execute
   SERVE-RESENT
   again before 1+ ONE-REST
   SENDS-SINCE sends 2 * = ASSERT
   mended execute
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE sends 2 * 1+ = ASSERT
   LINES before 2 + = ASSERT
   60000 M MODEL:RESEND-WAIT! ;


: QUOTA-LINE ( str -- )
   s" MODEL:E-QUOTA status 429 code insufficient_quota: quota spent in # ms" NOTED
   s" quota" PERSON+ ;


: CREDIT-LINE ( str -- )
   s" MODEL:E-QUOTA status 200 code credit_balance_exhausted: You have no credits remaining. Add credits to continue using the API at https://platform.openai.com/settings/organization/billing/." ID-NOTED
   MODEL-PEER:SPENT$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   s" quota" PERSON+ ;


: DENIED-LINE ( str -- )
   s" SECRET:E-ACCESS key service " KEY-NOTED
   KEY-ACCOUNT$ SB-APPEND s" : access denied" SB-APPEND
   s" key" PERSON+ ;


: REJECTED-LINE ( str -- )
   s" MODEL:E-KEY key service " KEY-NOTED ACCOUNT$ SB-APPEND
   s" : rejected by the provider status 401 in # ms" SB-APPEND
   s" key" PERSON+ ;


\ The line of a key rejected inside a response of status 200, up to the
\ provider's message.
: TOLD-KEY ( str -- )
   s" MODEL:E-KEY key service " ID-NOTED KEY-SERVICE$ SB-APPEND
   s" , account " SB-APPEND ACCOUNT$ SB-APPEND
   s" : rejected by the provider status 200 code invalid_api_key: " SB-APPEND
   MODEL-PEER:BAD-KEY-TEXT$ SB-APPEND ;


: EVENT-KEY-LINE ( str -- )
   TOLD-KEY MODEL-PEER:BAD-KEY$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   s" key" PERSON+ ;


: FAILED-KEY-LINE ( str -- )
   TOLD-KEY s"  in # ms" SB-APPEND s" response.failed" STREAM-TAIL
   s" key" PERSON+ ;


\ A 401 that names another code than an unknown key's.
: ADDRESS-LINE ( str -- )
   s" MODEL:E-KEY key service " KEY-NOTED ACCOUNT$ SB-APPEND
   s" : rejected by the provider status 401 code ip_not_authorized: address not on the list in # ms" SB-APPEND
   s" key" PERSON+ ;


: FORBIDDEN-LINE ( str -- )
   s" MODEL:E-KEY key service " KEY-NOTED ACCOUNT$ SB-APPEND
   s" : rejected by the provider status 403 in # ms" SB-APPEND
   s" key" PERSON+ ;


\ The line of a refused key a send read again and kept from leaving.
: KEPT-KEY-LINE ( str -- )
   s" MODEL:E-KEY key service " KEY-NOTED ACCOUNT$ SB-APPEND
   s" : rejected by the provider" SB-APPEND
   s" key" PERSON+ ;


: WRONG$ ( -- str ) s" rejected-key" ;
: WRONG2$ ( -- str ) s" second-rejected-key" ;


\ Every byte of the text is 0.
: BLANK? ( str -- bool )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ 0<> if false unloop exit then
   loop true ;


\ M keeps no byte of the key it last read, where it read and hashed it.
: KEY-WIPED ( -- )
   M HASH-WORK SHA256-CTX-BYTES 96 + >str BLANK? ASSERT
   M KEY-LINE-BUF VEC:COUNT 0= ASSERT ;


SHA256-CTX-BYTES 96 + BUFFER: DIGEST-WORK
\ The SHA-256 hex of the text, until the next.
: DIGEST$ ( str -- str )
   {: s:str :}
   DIGEST-WORK SHA256-CTX-BYTES + {: d:^ :}
   DIGEST-WORK s d SHA256-IN
   d d 32 + SHA256>HEX
   d 32 + 64 >str ;


\ Neither a line nor the last record holds the key or its digest, as bytes or
\ as hex.
: KEY-UNTOLD ( str -- )
   {: key:str :}
   LOG$ key STR:CONTAINS? 0= ASSERT
   RECORDER$ key STR:CONTAINS? 0= ASSERT
   key DIGEST$ {: hex:str :}
   LOG$ hex STR:CONTAINS? 0= ASSERT
   RECORDER$ hex STR:CONTAINS? 0= ASSERT
   DIGEST-WORK SHA256-CTX-BYTES + 32 >str {: d:str :}
   LOG$ d STR:CONTAINS? 0= ASSERT
   RECORDER$ d STR:CONTAINS? 0= ASSERT ;


\ Waits until M's rest is due and serves it: M looks at its key, rests on with
\ a later due, and has posted this task's park. Answers mono-ns before it.
: LOOKED ( -- n )
   REST-OVER {: due:n :}
   DRAIN-HINTS
   mono-ns
   M MODEL:SERVE 0= ASSERT
   M MODEL:RESEND-DUE due > ASSERT
   0 >MS TASK:WAIT-MS ASSERT
   KEY-WIPED ;
: LOOKS ( n -- ) 0 ?do LOOKED drop loop ;


\ A look at the key that puts the next one ms later.
: LOOKS-IN ( n -- )
   {: ms:n :}
   LOOKED {: t0:n :}
   M MODEL:RESEND-DUE {: due:n :}
   due t0 - ms 1000000 * >= ASSERT
   due mono-ns - ms 1000000 * <= ASSERT ;


\ Starts M's recorded chat, which the provider refuses its key and which rests
\ with one line, `line`'s text for an error; `told` stores the key and has the
\ peer refuse it. Answers LINES from before the start.
: REFUSED-START ( [ str -- ] [ str -- ] -- n )
   {: line told :}
   TEST-RECORDER
   s" error" line execute
   WAIT-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   WRONG$ told execute
   PURPOSE s" valid" PREP M MODEL:START
   KEY-WIPED
   SERVE-TO-REST
   same before ONE-WAIT
   before ;


\ M has sent n requests and recorded each since RESEND-MARK, and written n
\ lines past `before`.
: SENT-TIMES ( n n -- )
   {: before:n n:n :}
   SENDS-SINCE n = ASSERT
   RECORDS-SINCE n = ASSERT
   LINES before n + = ASSERT ;


\ The provider refuses a key it does not know, as `line` and `told` say. The
\ call sends once, then looks at the store many times with no request, line or
\ record. Another key is sent once, refused with a warning, and waited out the
\ same way; a third is served. No line or record tells a key.
: KEY-WAITS ( [ str -- ] [ str -- ] -- )
   {: line told :}
   1 M MODEL:RESEND-WAIT!
   0 1 1 REST-IS
   line told REFUSED-START {: before:n :}
   20 LOOKS
   before 1 SENT-TIMES
   WRONG$ KEY-UNTOLD
   s" warn" line execute  20 22 2 REST-IS
   WAIT-COUNT {: again:n :}
   WRONG2$ told execute
   SERVE-RESENT
   again before 1+ ONE-WAIT
   20 LOOKS
   before 2 SENT-TIMES
   WRONG2$ KEY-UNTOLD
   KEY$ STORE
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 3 = ASSERT
   RECORDS-SINCE 3 = ASSERT
   LINES before 2 + = ASSERT
   M MODEL:RESENDS 2 = ASSERT
   KEY$ KEY-UNTOLD
   60000 M MODEL:RESEND-WAIT! ;


\ A step past M's rest that rests it again reads the store once, however short
\ the new rest: a fault read ahead would be told once the store answers.
: READ-ONCE ( -- )
   STORE-READS@ {: before:n :}
   SERVE-RESENT
   STORE-READS@ before 1+ = ASSERT ;


\ The store stops answering while the call waits for another key: the call
\ says so, and once the store answers with the refused key again it waits on.
: KEY-STORE-AWAY ( -- )
   1 M MODEL:RESEND-WAIT!
   0 1 1 REST-IS
   [: REJECTED-LINE ;] [: STORE ;] REFUSED-START {: before:n :}
   3 LOOKS
   s" warn" s" SECRET:E-UNAVAILABLE key service " KEY-NOTED ACCOUNT$ SB-APPEND
   s" : store unavailable, secret" SB-APPEND
   0 1 2 REST-IS
   REST-COUNT {: same:n :}
   SECRET:E-UNAVAILABLE READ-FAULT!
   READ-ONCE
   same before 1+ ONE-REST
   19 0 ?do READ-ONCE loop
   0 READ-FAULT!
   20 LOOKS
   SENDS-SINCE 1 = ASSERT
   LINES before 21 + = ASSERT
   \ The provider away between two reads of the store does not lose the key.
   KEY$ STORE
   s" http-busy" MODEL-PEER:FAIL-NEXT
   SERVE-RESENT
   SENDS-SINCE 2 = ASSERT
   WRONG$ STORE
   20 LOOKS
   SENDS-SINCE 2 = ASSERT
   LINES before 22 + = ASSERT
   KEY$ STORE
   AWAIT-CODE 0= ASSERT
   SENDS-SINCE 3 = ASSERT
   60000 M MODEL:RESEND-WAIT! ;


\ A code the store's read throws once, at a look, lands the call at that
\ SERVE and is AWAIT's: a stop hook's would be lost if the call read again.
: KEY-LOOK-THROWN ( -- )
   1 M MODEL:RESEND-WAIT!
   0 1 1 REST-IS
   [: REJECTED-LINE ;] [: STORE ;] REFUSED-START drop
   REST-OVER drop
   E-RECORDER NEXT-FAULT!
   M MODEL:SERVE ASSERT
   AWAIT-CODE E-RECORDER = ASSERT
   SENDS-SINCE 1 = ASSERT
   60000 M MODEL:RESEND-WAIT! ;


\ A recorder that records the call, then puts the refused key back: it runs in
\ ACCOUNT, after a send has landed and before the tier machine sends again.
: SPOILING-RECORD ( n str -- n ) TEST-RECORD WRONG$ STORE ;


\ The refused key is back between a send that ends E-TIER and its standard
\ one, which no look comes before: that send reads it and does not leave, and
\ the call waits for another key, sent at the standard tier.
: KEY-BACK ( -- )
   1 M MODEL:RESEND-WAIT!
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   0 [: SPOILING-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   RESEND-MARK
   WRONG$ STORE
   PURPOSE s" flex-then" PREP M MODEL:START
   SERVE-TO-REST
   3 LOOKS
   s" warn" KEPT-KEY-LINE  3 5 2 REST-IS
   WAIT-COUNT LINES {: same:n before:n :}
   KEY$ STORE
   SERVE-RESENT
   WAIT-COUNT same 1+ = ASSERT
   LINES before 2 + = ASSERT
   10 LOOKS
   SENDS-SINCE 2 = ASSERT
   LINES before 2 + = ASSERT
   KEY$ STORE
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 3 = ASSERT
   s" requested_tier" RECORDED NULL-IS
   KEY$ STORE
   TEST-RECORDER
   false M MODEL:TIER-RESEND!
   s" " M MODEL:SERVICE-TIER!
   60000 M MODEL:RESEND-WAIT! ;


\ The looks come 1 s, then 2 s apart, and from 1 s again once another key was
\ refused. A CANCEL while the call waits lands it E-CANCELLED with no request.
: KEY-LOOKS-CUT ( -- )
   60000 M MODEL:RESEND-WAIT!
   0 1000 1 REST-IS
   [: REJECTED-LINE ;] [: STORE ;] REFUSED-START {: before:n :}
   1000 LOOKS-IN
   2000 LOOKS-IN
   WRONG2$ STORE
   SERVE-RESENT
   1000 LOOKS-IN
   before 2 SENT-TIMES
   M MODEL:CANCEL ASSERT
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   M MODEL:RESEND-DUE 0= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 3 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   LINES before 2 + = ASSERT ;


\ A key the provider does not know, told with a 401, a stream's error event or
\ a failed response, is sent once and waited out (KEY-WAITS). A new START
\ sends it again.
: KEY-MENDED ( -- )
   SERVICE$ ACCOUNT$ M MODEL:API-KEY!
   [: REJECTED-LINE ;] [: STORE ;] KEY-WAITS
   [: EVENT-KEY-LINE ;] [: STORE s" error-key" MODEL-PEER:FAIL-NEXT ;] KEY-WAITS
   [: FAILED-KEY-LINE ;] [: STORE s" failed-key" MODEL-PEER:FAIL-NEXT ;] KEY-WAITS
   KEY-STORE-AWAY
   KEY-LOOK-THROWN
   KEY-BACK
   KEY-LOOKS-CUT
   0 1000 1 REST-IS
   [: REJECTED-LINE ;] [: STORE ;] REFUSED-START drop
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   KEY$ STORE
   [: ADDRESS-LINE ;] [: s" http-address" MODEL-PEER:FAIL-NEXT ;] [: ;] 1
   RESTS-TWICE
   [: FORBIDDEN-LINE ;] [: s" forbidden" MODEL-PEER:FAIL-NEXT ;] [: ;] 1
   RESTS-TWICE
   FIXTURE-KEY ;


\ What M answers of its refused key once the store holds the text.
: REFUSED? ( str -- bool ) STORE M MODEL:KEY-REFUSED? ;


\ KEY-REFUSED? while M's chat rests on a refused key, on another refused after
\ it, and while the chat is sent again, held by the peer.
: ASKED-SENDING ( -- )
   1 M MODEL:RESEND-WAIT!
   0 1 1 REST-IS
   [: REJECTED-LINE ;] [: STORE ;] REFUSED-START drop
   WRONG$ REFUSED? ASSERT
   WRONG2$ REFUSED? 0= ASSERT
   SERVE-RESENT
   WRONG$ REFUSED? 0= ASSERT
   WRONG2$ REFUSED? ASSERT
   KEY$ STORE
   s" hold" MODEL-PEER:FAIL-NEXT
   REST-OVER drop
   M MODEL:SERVE 0= ASSERT
   MODEL-PEER:AWAIT-HOLD
   M MODEL:RESEND-DUE 0= ASSERT
   WRONG2$ REFUSED? 0= ASSERT
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   60000 M MODEL:RESEND-WAIT! ;


\ KEY-REFUSED? after a refusal of a key the provider does not know, by what
\ the store holds then; of a call never started, after a served one and after a
\ refusal of another kind. It sends nothing.
: KEY-ASKED ( -- )
   1 SETUP-CALL
   1 CALL MODEL:KEY-REFUSED? 0= ASSERT
   1 CALL MODEL:CLOSE
   SERVICE$ ACCOUNT$ M MODEL:API-KEY!
   0 M MODEL:RESEND-WAIT!
   RESEND-MARK
   WRONG$ STORE
   PURPOSE s" valid" MODEL:E-KEY FAILS
   WRONG$ REFUSED? ASSERT
   KEY-WIPED
   WRONG2$ REFUSED? 0= ASSERT
   WRONG$ REFUSED? ASSERT
   E-RECORDER NEXT-FAULT!
   [: M MODEL:KEY-REFUSED? drop ;] E-RECORDER TTHROWSQ
   KEY-WIPED
   WRONG$ REFUSED? ASSERT
   KEY$ REFUSED? 0= ASSERT
   SENDS-SINCE 1 = ASSERT
   PURPOSE s" valid" PREP CHAT-CODE 0= ASSERT
   KEY$ REFUSED? 0= ASSERT
   WRONG$ REFUSED? 0= ASSERT
   KEY$ STORE
   s" http-address" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" MODEL:E-KEY FAILS
   KEY$ REFUSED? 0= ASSERT
   SENDS-SINCE 3 = ASSERT
   60000 M MODEL:RESEND-WAIT!
   ASKED-SENDING
   FIXTURE-KEY ;


\ A call that rested on a 503 before its quota was spent has its error line
\ at its first rest on the quota.
: LATE-ALERT ( -- )
   1 M MODEL:RESEND-WAIT!
   s" error" QUOTA-LINE  0 1 2 REST-IS
   REST-COUNT LINES {: same:n before:n :}
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   s" http-quota" MODEL-PEER:FAIL-NEXT
   SERVE-RESENT
   same before 1+ ONE-REST
   AWAIT-CODE 0= ASSERT
   60000 M MODEL:RESEND-WAIT! ;


\ With RESEND-WAIT! on, a send that fails for want of the transport or the
\ key's store rests, its one line a rest line. So does one the provider
\ refuses for its account or key, a spent quota (a 429 or an error in a
\ stream) or a rejected key (KEY-MENDED), and one
\ whose key store refuses the read, until a person has settled it. A missing
\ key and a store that is not set up settle after no send with their one error
\ line, as do a model the provider does not serve (a 404, or a 403 coded
\ model_not_found), a rejection, a bad request, or an incomplete answer after
\ one, each with its one failure line, but for a warm's answer its output limit
\ cut.
: WHAT-RESTS ( -- )
   60000 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   s" early-drop" MODEL-PEER:FAIL-NEXT
   s" warn" s" MODEL:E-TRANSPORT in # ms curl 18: " NOTED
   \ The call runs after SB is built, so its bytes are any count; it reuses
   \ the connection the call before it left open.
   CUT+ s" reused" CONNECTION-HEAD+ s" #" SB-APPEND CONNECTION-TAIL+
   s" ; events keepalive=1; no output, transport" SB-APPEND
   1 RESTS-ON
   SECRET:E-UNAVAILABLE READ-FAULT!
   s" warn" s" SECRET:E-UNAVAILABLE key service " KEY-NOTED
   KEY-ACCOUNT$ SB-APPEND s" : store unavailable, secret" SB-APPEND
   0 RESTS-ON
   [: DENIED-LINE ;] [: SECRET:E-ACCESS READ-FAULT! ;] [: 0 READ-FAULT! ;] 0
   RESTS-TWICE
   SECRET:E-CONFIG READ-FAULT!
   s" error" s" SECRET:E-CONFIG key service " KEY-NOTED
   KEY-ACCOUNT$ SB-APPEND
   s" : store not set up, or service or account invalid" SB-APPEND PLACE+
   s" valid" SECRET:E-CONFIG [: SB-COUNT ;] 0 SETTLES-ON
   0 READ-FAULT!
   [: QUOTA-LINE ;] [: s" http-quota" MODEL-PEER:FAIL-NEXT ;] [: ;] 1
   RESTS-TWICE
   [: CREDIT-LINE ;] [: s" error-quota" MODEL-PEER:FAIL-NEXT ;] [: ;] 1
   RESTS-TWICE
   KEY-MENDED
   KEY-ASKED
   LATE-ALERT
   KEY-SERVICE$ s" missing" M MODEL:API-KEY!
   s" error" s" MODEL:E-KEY key service " KEY-NOTED
   s" missing: not found" SB-APPEND PLACE+
   s" valid" MODEL:E-KEY [: SB-COUNT ;] 0 SETTLES-ON
   FIXTURE-KEY
   s" error" s" MODEL:E-REFUSED status 200" ID-NOTED
   MODEL-PEER:REFUSAL$ BODY+ s"  in # ms" SB-APPEND s" response.completed" STREAM-TAIL PLACE+
   s" refusal" MODEL:E-REFUSED [: SB-COUNT ;] 1 SETTLES-ON
   s" error" s" MODEL:E-CONFIG status 404: unknown configured model in # ms" NOTED PLACE+
   s" http-text" MODEL:E-CONFIG [: SB-COUNT ;] 1 SETTLES-ON
   s" error" s" MODEL:E-CONFIG status 403: unknown configured model in # ms" NOTED PLACE+
   s" http-no-model" MODEL:E-CONFIG [: SB-COUNT ;] 1 SETTLES-ON
   s" error" s" MODEL:E-HTTP status 400: bad request in # ms" NOTED PLACE+
   s" http-bad" MODEL:E-HTTP [: SB-COUNT ;] 1 SETTLES-ON
   s" warn" s" MODEL:E-INCOMPLETE in # ms incomplete max_output_tokens" ID-NOTED
   CUT-TAIL PLACE+
   s" length" MODEL:E-INCOMPLETE [: SB-COUNT ;] 1 SETTLES-ON
   \ A warm (WARM!) its output limit cut writes no line.
   WARM-SETTLES
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE! ;


\ With RESEND-WAIT! on, a 503 send whose recorder fails does not rest: AWAIT
\ throws the send's fault, RECORD-FAULT keeps the recorder's, and the one
\ line is the send's failure line.
: UNRECORDED-REST ( -- )
   TEST-RECORDER
   60000 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms" NOTED PLACE+
   SB-COUNT LINES {: same:n before:n :}
   true RECORDER-FAIL !
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-SETTLED ASSERT
   M MODEL:RESEND-DUE 0= ASSERT
   AWAIT-CODE MODEL:E-UNAVAILABLE = ASSERT
   false RECORDER-FAIL !
   M MODEL:RECORD-FAULT E-RECORDER = ASSERT
   SENDS-SINCE 1 = ASSERT
   same before ONE-LINE
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE! ;


\ A recorder that records the call, then has the peer answer the next send
\ 503 after the first record since RESEND-MARK.
: BUSY-RECORD ( n str -- n )
   TEST-RECORD
   RECORDS-SINCE 1 = if s" http-busy" MODEL-PEER:FAIL-NEXT then ;


\ With RESEND-WAIT! a resend the provider answers 503 again rests again:
\ each failed send writes its one rest line, naming its resend, and no failure
\ line, and the third send is served.
: RESTS-AGAIN ( -- )
   0 [: BUSY-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   1 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms, unavailable" NOTED
   0 1 2 REST-IS REST-COUNT {: again:n :}
   0 1 1 REST-IS REST-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 3 = ASSERT
   RECORDS-SINCE 3 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   REST-COUNT same 1+ = ASSERT
   0 1 2 REST-IS again before 1+ ONE-REST
   TEST-RECORDER
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE! ;


\ Starts M's chat, which the peer answers once as the scenario with the
\ Retry-After, and serves it until it rests with a line of the note and
\ REST-IS's rest; answers mono-ns before the start and RESEND-DUE.
: RESTED ( str str -- n n )
   {: s:str seconds:str :}
   NOTE$ M MODEL:LOG-NOTE!
   60000 M MODEL:RESEND-WAIT!
   s" warn" s" MODEL:E-UNAVAILABLE status 429: rate limit in # ms, throttled" NOTED
   REST-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   s seconds MODEL-PEER:FAIL-AFTER
   mono-ns
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   M MODEL:RESEND-DUE
   same before ONE-REST ;


\ CANCELs the resting M, which lands E-CANCELLED with one send since
\ RESEND-MARK, its cancelled record not throttled.
: REST-CUT ( -- )
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   UNTHROTTLED
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE! ;


\ A 429 with the Retry-After rests ms to a second more, and its record is
\ throttled.
: RETRY-RESTS ( str n -- )
   {: seconds:str ms:n :}
   ms ms 1000 + 1 REST-IS
   s" http-error" seconds RESTED {: t0:n due:n :}
   due t0 - ms 1000000 * >= ASSERT
   due mono-ns - ms 1000 + 1000000 * <= ASSERT
   THROTTLED
   REST-CUT ;


\ A Retry-After is rested whole, but past 15 minutes as 15 minutes.
: RETRY-AFTER-REST ( -- )
   s" 2" 2000 RETRY-RESTS
   s" 9999999" 900000 RETRY-RESTS ;


\ Starts M's chat, which the peer answers once as the scenario with the
\ Retry-After; it rests E-UNAVAILABLE, ms to a second more.
: RESTS-FROM ( str str n -- )
   {: s:str seconds:str ms:n :}
   NOTE$ M MODEL:LOG-NOTE!
   60000 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s seconds MODEL-PEER:FAIL-AFTER
   mono-ns {: t0:n :}
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   M MODEL:RESEND-DUE {: due:n :}
   due t0 - ms 1000000 * >= ASSERT
   due mono-ns - ms 1000 + 1000000 * <= ASSERT
   s" fault" RECORDED MODEL:E-UNAVAILABLE INT-IS ;


\ RESTS-FROM, its record not throttled.
: EVENT-RESTS ( str str n -- ) RESTS-FROM UNTHROTTLED REST-CUT ;


\ An overloaded event whose headers ask 6 s rests that, or the HTTP header's
\ Retry-After when that is longer; a retry-after that is a number asks none.
: EVENT-REST ( -- )
   s" error-overloaded" s" " 6000 EVENT-RESTS
   s" error-overloaded" s" 8" 8000 EVENT-RESTS
   s" error-number-wait" s" " 0 EVENT-RESTS ;


\ A 503 whose body's error is coded slow_down rests the wait its headers ask,
\ and its record is throttled.
: SLOW-BODY ( -- )
   s" http-slow" s" " 4000 RESTS-FROM
   THROTTLED
   REST-CUT ;


\ A 429 with no Retry-After rests at most 1 s first.
: FIRST-REST ( -- )
   0 1000 1 REST-IS
   s" http-error" s" " RESTED {: t0:n due:n :}
   due mono-ns - 1000 1000000 * <= ASSERT
   THROTTLED
   REST-CUT ;


\ A failed response coded slow_down rests, its record throttled, and is sent
\ again; the served resend's record is not. The records name each send's resend,
\ neither held, and the call answers its one resend.
: SLOW-DOWN ( -- )
   1 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s" failed-slow" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   RECORDS-SINCE 1 = ASSERT
   s" outcome" RECORDED s" failed" STR-IS
   s" http_status" RECORDED 200 INT-IS
   s" resend" RECORDED 0 INT-IS
   THROTTLED
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" resend" RECORDED 1 INT-IS
   s" held_ms" RECORDED 0 INT-IS
   M MODEL:RESENDS 1 = ASSERT
   M MODEL:HELD-MS 0= ASSERT
   UNTHROTTLED
   0 M MODEL:RESEND-WAIT! ;


\ Stops M from another task once the AWAIT is parked.
: STOP-WORK-LATER ( -- )
   TEST-WAIT:MAIN-PARKS
   M MODEL:REQUEST-STOP
   0 TASK:RETURN ;


\ Opens M again, as the stop stays with the call, and starts its chat, which
\ rests on a 503 with the longest Retry-After; the work task REQUEST-STOPs
\ it. The AWAIT's park takes the stop's wake. Answers REST-COUNT and LINES
\ from before the start.
: STOPPED-REST ( -- n n )
   M MODEL:CLOSE SETUP
   TEST-RECORDER
   60000 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   REST-COUNT LINES
   DRAIN-HINTS
   RESEND-MARK
   s" http-busy" s" 900" MODEL-PEER:FAIL-AFTER
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   ['] STOP-WORK-LATER WORK-TASK TASK:ACTIVATE
   [: 0= ;] AWAIT-WOKEN ;


\ A REQUEST-STOP from another task during a rest wakes the AWAIT parked on
\ it, which lands the call E-CANCELLED at once with one cancelled record;
\ the send's rest line, naming the note, is the call's one line.
: STOP-REST ( -- )
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms, unavailable" NOTED
   900000 901000 1 REST-IS
   STOPPED-REST {: same:n before:n :}
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   same before ONE-REST ;


\ REQUEST-LAST on a resting call lands it E-CANCELLED at its next SERVE.
: LAST-REST ( -- )
   M MODEL:CLOSE SETUP
   TEST-RECORDER
   60000 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s" http-busy" s" 60" MODEL-PEER:FAIL-AFTER
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   M MODEL:REQUEST-LAST
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS ;


\ REQUEST-STOP on a call that rests on a spent quota lands it E-CANCELLED at
\ its next SERVE.
: QUOTA-STOP ( -- )
   M MODEL:CLOSE SETUP
   TEST-RECORDER
   60000 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s" http-quota" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-TO-REST
   M MODEL:REQUEST-STOP
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   \ Stopping a call does not clear the account's exhaustion. Recover it
   \ through an actual probe before the next independent fixture.
   M MODEL:CLOSE SETUP
   s" valid" M START-CHAT
   M MODEL:RESEND-DUE 0<> ASSERT
   M MODEL:AWAIT M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT ;


\ A REQUEST-STOP from another task while the call waits for another key wakes
\ the AWAIT parked on it, which lands it E-CANCELLED with a cancelled record.
\ The longest Retry-After keeps the AWAIT parked, away from its next look at
\ the key, until the stop comes.
: KEY-STOP ( -- )
   M MODEL:CLOSE SETUP
   SERVICE$ ACCOUNT$ M MODEL:API-KEY!
   NOTE$ M MODEL:LOG-NOTE!
   60000 M MODEL:RESEND-WAIT!
   900000 901000 1 REST-IS
   [: EVENT-KEY-LINE ;]
   [: STORE s" error-key" s" 900" MODEL-PEER:FAIL-AFTER ;]
   REFUSED-START {: before:n :}
   DRAIN-HINTS
   ['] STOP-WORK-LATER WORK-TASK TASK:ACTIVATE
   [: 0= ;] AWAIT-WOKEN
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   LINES before 1+ = ASSERT
   KEY$ STORE ;


\ A line naming a resend, whatever SB holds.
: RESEND-LINE? ( str str -- bool ) drop s" before resend" STR:CONTAINS? ;
\ REQUEST-LAST as a send in flight fails 503 under RESEND-WAIT!: no rest
\ line and no resend, E-CANCELLED.
: LAST-SENT-REST ( -- )
   M MODEL:CLOSE SETUP
   TEST-RECORDER
   60000 M MODEL:RESEND-WAIT!
   [: RESEND-LINE? ;] COUNT-BY {: rests:n :}
   RESEND-MARK
   s" http-busy" s" 60" MODEL-PEER:FAIL-AFTER
   PURPOSE s" valid" PREP M MODEL:START
   M MODEL:REQUEST-LAST
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   [: RESEND-LINE? ;] COUNT-BY rests = ASSERT ;


\ With TIER-RESEND! on, a CANCEL of a send that landed E-TIER at the flex
\ tier, before the tier machine senses it, answers true and keeps it from
\ being sent again: AWAIT throws E-CANCELLED, the tier_unavailable record
\ followed by a cancelled one, and the send's warning that it goes again,
\ naming the note, is written once and stands, as a rest's line does.
: LANDED-TIER-CANCEL ( -- )
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   NOTE$ M MODEL:LOG-NOTE!
   s" warn" s" MODEL:E-TIER status 200 code flex_unavailable: Flex processing is temporarily unavailable. Please try again later or use standard processing."
   ID-NOTED MODEL-PEER:FLEX-OUT$ BODY+ s"  in # ms" SB-APPEND
   s" ; events response.created=1 response.in_progress=1 error=1; no output" SB-APPEND
   PLACE+ s" ; sent again with no tier" SB-APPEND
   SB-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   PURPOSE s" flex-then" PREP CANCELLED-LANDING MODEL:E-CANCELLED = ASSERT
   LANDED-CANCELLED @ 0<> ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS
   same before ONE-LINE
   s" " M MODEL:LOG-NOTE!
   false M MODEL:TIER-RESEND! ;


\ REQUEST-LAST as a flex send ends E-TIER: no standard send, E-CANCELLED.
: TIER-LAST ( -- )
   RENEW
   true M MODEL:TIER-RESEND!
   RESEND-MARK
   PURPOSE s" flex-then" PREP M MODEL:START
   M MODEL:REQUEST-LAST
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" cancelled" STR-IS ;


\ REQUEST-LAST runs in the journal get of the LAST-AT-th send.
variable LAST-GETS
variable LAST-AT
: LAST-GET ( n str ^VEC:vector<u8> -- bool )
   drop drop drop
   1 LAST-GETS +!
   LAST-GETS @ LAST-AT @ = if M MODEL:REQUEST-LAST then
   false ;
\ REQUEST-LAST in a journal get that hits lands the call E-CANCELLED.
: LAST-HIT ( n str ^VEC:vector<u8> -- bool ) M MODEL:REQUEST-LAST JOURNAL-GET ;
: REPLAY-LAST ( -- )
   RENEW
   false JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   PURPOSE CHAT
   0 [: LAST-HIT ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 0= ASSERT ;
\ REQUEST-LAST after the first send began, before it left: none leaves.
: FIRST-LAST-UNSENT ( -- )
   RENEW
   0 LAST-GETS ! 1 LAST-AT !
   0 [: LAST-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   SENDS-SINCE 0 = ASSERT ;


\ With TIER-RESEND! and RESEND-WAIT! on, a send that ends E-TIER at the flex
\ tier is sent again at the standard tier; when that send fails 503 the call
\ rests, with one rest line, and is sent again at the standard tier, naming
\ none, and served.
: TIER-REST ( -- )
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   1 M MODEL:RESEND-WAIT!
   NOTE$ M MODEL:LOG-NOTE!
   0 [: BUSY-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   s" warn" s" MODEL:E-UNAVAILABLE status 503: overloaded in # ms, unavailable" NOTED
   0 1 1 REST-IS
   REST-COUNT LINES {: same:n before:n :}
   RESEND-MARK
   PURPOSE s" flex-then" PREP M MODEL:START
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 3 = ASSERT
   RECORDS-SINCE 3 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" requested_tier" RECORDED NULL-IS
   NO-TIER
   LINES before 2 + = ASSERT
   REST-COUNT same 1+ = ASSERT
   TEST-RECORDER
   0 M MODEL:RESEND-WAIT!
   s" " M MODEL:LOG-NOTE!
   false M MODEL:TIER-RESEND! ;


\ With RESEND-WAIT! on, a send at the flex tier that fails 503 rests and is
\ sent again at the flex tier, its record naming it, and served.
: REST-TIER ( -- )
   TEST-RECORDER
   s" flex" M MODEL:SERVICE-TIER!
   1 M MODEL:RESEND-WAIT!
   RESEND-MARK
   s" http-busy" MODEL-PEER:FAIL-NEXT
   PURPOSE s" valid" PREP M MODEL:START
   AWAIT-CODE 0= ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   SENDS-SINCE 2 = ASSERT
   RECORDS-SINCE 2 = ASSERT
   s" outcome" RECORDED s" ok" STR-IS
   s" requested_tier" RECORDED s" flex" STR-IS
   s" service_tier" SENT s" flex" STR-IS
   0 M MODEL:RESEND-WAIT! ;


\ A recorder that records the call, then, at the first record since RESEND-MARK,
\ signals STOP-READY and waits for STOP-GO in the kernel, where a halt is not
\ served: the starter's halt is pending as ACCOUNT returns.
: HALT-RECORD ( n str -- n )
   TEST-RECORD
   RECORDS-SINCE 1 = if STOP-READY TASK:SIGNAL-SEM STOP-GO TASK:WAIT-SEM then ;


\ With TIER-RESEND! on, a halt of the starter pending once a send that landed
\ E-TIER at the flex tier is recorded keeps it from being sent again at the
\ standard tier: the starter unwinds, the call landed E-TIER, so a CANCEL
\ then answers false and AWAIT throws E-TIER.
: TIER-HALT ( -- )
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   0 [: HALT-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   0 STOP-READY TASK:SEMAPHORE-INIT
   0 STOP-GO TASK:SEMAPHORE-INIT
   RESEND-MARK
   PURPOSE s" flex-then" PREP
   ['] CHAT-WORK WORK-TASK TASK:ACTIVATE
   STOP-READY TASK:WAIT-SEM
   WORK-TASK TASK:HALT
   STOP-GO TASK:SIGNAL-SEM
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop FAIL ENDOF
      err OF drop ENDOF
   ;MATCH
   SENDS-SINCE 1 = ASSERT
   RECORDS-SINCE 1 = ASSERT
   M MODEL:CANCEL 0= ASSERT
   AWAIT-CODE MODEL:E-TIER = ASSERT
   TEST-RECORDER
   STOP-READY TASK:SEMAPHORE-DESTROY
   STOP-GO TASK:SEMAPHORE-DESTROY
   false M MODEL:TIER-RESEND! ;


: TIER-PUT ( n str str -- )
   drop drop drop MODEL:E-TIER throw ;


\ With TIER-RESEND! on and the flex tier named, a served send whose journal
\ put throws MODEL:E-TIER lands with that fault and is not sent again at the
\ standard tier.
: TIER-PUT-FAULT ( -- )
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   0 [: CAPTURE-GET ;] [: TIER-PUT ;] M MODEL:JOURNAL!
   RESEND-MARK
   PURPOSE s" valid" PREP M MODEL:START
   SERVE-SETTLED ASSERT
   AWAIT-CODE MODEL:E-TIER = ASSERT
   SENDS-SINCE 1 = ASSERT
   0 [: CAPTURE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   false M MODEL:TIER-RESEND! ;


\ HEAP:ALLOCATOR's record seen through a view, so a case can fail the
\ allocations the starter makes as a resend begins.
-9968 constant E-INJECT    \ this file's own fixture rejection, outside every lib block
STRUCTURE allocator-view OPAQUE DERIVE addr
   FIELD state ^u8
   FIELD allocate [ ^u8 n -- ^u8 ]
   FIELD resize [ ^u8 ^u8 n n -- ^u8 ]
   FIELD free [ ^u8 ^u8 -- ]
;STRUCTURE
CAST: >VIEW ( ^ALLOC:allocator -- ^allocator-view )
TYPED-VARIABLE HEAP-SAVED allocator-view
variable INJECT-TASK    \ the task whose allocations INJECTING fails
variable INJECT-STAGE   \ 1 armed, 2 begin failed, 3 its outcome's text failed

\ On INJECT-TASK, fails the first allocation of a page's bytes, the shrink of
\ the content buffer a resend's begin makes, stating MULTI$ as its text; then
\ the allocation of that text's bytes, which keeping it as the outcome makes.
: INJECTING ( ^u8 n -- ^u8 )
   {: st:^ bytes:n :}
   TASK:SELF-N INJECT-TASK @ = if
      INJECT-STAGE @ 1 = bytes OS-MEMORY:PAGE-SIZE = and if
         2 INJECT-STAGE !  MODEL-PEER:MULTI$ E-INJECT REASON:THROW
      then
      INJECT-STAGE @ 2 = bytes MODEL-PEER:MULTI$ STR:LEN = and if
         3 INJECT-STAGE !  E-INJECT throw
      then
   then
   st bytes HEAP-SAVED ALLOCATOR-VIEW-ALLOCATE @ execute ;

: INJECT ( -- )
   TASK:SELF-N INJECT-TASK !
   1 INJECT-STAGE !
   HEAP:ALLOCATOR >VIEW {: heap:^ :}
   heap ALLOCATOR-VIEW-ALLOCATE @ HEAP-SAVED ALLOCATOR-VIEW-ALLOCATE !
   ['] INJECTING heap ALLOCATOR-VIEW-ALLOCATE ! ;

: UNINJECTED ( -- )
   HEAP-SAVED ALLOCATOR-VIEW-ALLOCATE @
   HEAP:ALLOCATOR >VIEW ALLOCATOR-VIEW-ALLOCATE ! ;

\ A recorder that arms INJECTING as it records the first record since
\ RESEND-MARK, a tier-out's, before the standard send begins.
: INJECT-RECORD ( n str -- n )
   TEST-RECORD
   RECORDS-SINCE 1 = if INJECT then ;

\ States MULTI$ in a throw this task catches, so the task's text cells hold
\ its bytes and stating it again allocates nothing.
: STATE-MULTI ( -- )
   [: MODEL-PEER:MULTI$ E-INJECT REASON:THROW ;] catch E-INJECT = ASSERT ;

\ Cancels M from another task, M's AWAIT not running.
: GATED-CANCEL ( -- )
   M MODEL:CANCEL drop
   0 TASK:RETURN ;

\ With TIER-RESEND! on, a standard send whose begin faults, and whose fault's
\ text then cannot be kept as the outcome, throws out of CHAT; the call's gate
\ is released, so a CANCEL of the call from another task ends, and AWAIT then
\ throws the begin's fault.
: TIER-BEGIN-THROW ( -- )
   PURPOSE s" multi" PREP M MODEL:CHAT drop
   STATE-MULTI STATE-MULTI
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   0 [: INJECT-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   RESEND-MARK
   PURPOSE s" flex-then" PREP CHAT-CODE
   UNINJECTED
   E-INJECT = ASSERT
   INJECT-STAGE @ 3 = ASSERT
   SENDS-SINCE 1 = ASSERT
   ['] GATED-CANCEL WORK-TASK TASK:ACTIVATE
   [: WORK-TASK TASK:DONE? ;] TEST-WAIT:POLL
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop FAIL ENDOF
   ;MATCH
   AWAIT-CODE E-INJECT = ASSERT
   TEST-RECORDER
   false M MODEL:TIER-RESEND! ;


\ M's recorder lets call 1's held reply go and serves call 1 until it lands,
\ taking its hints, and M is sent again at no tier: the round's park returns
\ at once.
variable GATE-OPENED   \ whether the gate let call 1's reply go
\ Takes the hints already posted, so none wakes the round's park.
: GATE-DRAIN ( -- ) begin 0 >MS TASK:WAIT-MS 0= until ;
\ Lets call 1's held reply go, the first time only, and serves call 1 until
\ it lands.
: GATE-WAIT ( -- )
   GATE-OPENED @ 0= if
      true GATE-OPENED !
      MODEL-PEER:LET-GO
      begin 1 CALL MODEL:SERVE 0= while TASK:WAIT repeat
      GATE-DRAIN
   then ;
: GATE-RECORD ( n str -- n ) GATE-WAIT TEST-RECORD ;
: TIER-LOST-WAKE ( -- )
   1 SETUP-CALL
   false RECORDER-FAIL !
   false GATE-OPENED !
   true M MODEL:TIER-RESEND!
   s" flex" M MODEL:SERVICE-TIER!
   0 [: GATE-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   s" flex-gate" 1 CALL START-CHAT
   MODEL-PEER:AWAIT-HOLD
   PURPOSE s" flex-gate" PREP M MODEL:START
   true begin
      1 CALL MODEL:SERVE 0= and
      M MODEL:SERVE 0= and
      GATE-OPENED @ 0=
   while SERVE-PAUSE repeat
   ASSERT
   TASK:WAIT
   1 CALL MODEL:SERVE ASSERT
   1 CALL MODEL:AWAIT
   1 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:AWAIT-HOLD
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   false M MODEL:TIER-RESEND!
   s" " M MODEL:SERVICE-TIER!
   1 CALL MODEL:CLOSE ;


\ As TIER-LOST-WAKE, but M's send is answered 503 under RESEND-WAIT! and M
\ rests: the round's park returns at once.
: REST-LOST-WAKE ( -- )
   1 SETUP-CALL
   false RECORDER-FAIL !
   false GATE-OPENED !
   60000 M MODEL:RESEND-WAIT!
   0 [: GATE-RECORD ;] [: TEST-REJECT ;] M MODEL:RECORDER!
   s" flex-gate" 1 CALL START-CHAT
   MODEL-PEER:AWAIT-HOLD
   s" http-busy" s" 60" MODEL-PEER:FAIL-AFTER
   PURPOSE s" valid" PREP M MODEL:START
   true begin
      1 CALL MODEL:SERVE 0= and
      M MODEL:SERVE 0= and
      GATE-OPENED @ 0=
   while SERVE-PAUSE repeat
   ASSERT
   M MODEL:RESEND-DUE 0<> ASSERT
   TASK:WAIT
   1 CALL MODEL:SERVE ASSERT
   1 CALL MODEL:AWAIT
   1 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   M MODEL:CANCEL ASSERT
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   0 M MODEL:RESEND-WAIT!
   1 CALL MODEL:CLOSE ;


\ As TIER-LOST-WAKE, but M's journal get at START lets the reply go and lands
\ call 1: the park after M's START returns at once.
: GATE-GET ( n str ^VEC:vector<u8> -- bool ) drop drop drop GATE-WAIT false ;
: START-LOST-WAKE ( -- )
   1 SETUP-CALL
   false GATE-OPENED !
   0 [: GATE-GET ;] [: CAPTURE-PUT ;] M MODEL:JOURNAL!
   s" flex-gate" 1 CALL START-CHAT
   MODEL-PEER:AWAIT-HOLD
   1 CALL MODEL:SERVE 0= ASSERT
   PURPOSE s" flex-gate" PREP M MODEL:START
   M MODEL:SERVE 0= ASSERT
   TASK:WAIT
   1 CALL MODEL:SERVE ASSERT
   1 CALL MODEL:AWAIT
   1 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:AWAIT-HOLD
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   1 CALL MODEL:CLOSE ;


\ The user message of the part "valid" as a chat request writes it.
: HEAD$ ( -- str )
   S\" {\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}]}" ;


\ A journal input's members through its instructions and the key naming its
\ form, into SB.
: INPUT-HEAD ( str -- )
   {: key:str :}
   SB-RESET
   S\" {\qkind\q:\qgeneration\q,\qconfiguration\q:{\qbackend\q:\qopenai-responses\q," SB-APPEND
   S\" \qmodel\q:\qtest-generation\q,\qendpoint\q:\q" SB-APPEND
   MODEL-PEER:BASE-URL$ SB-APPEND
   S\" /responses\q},\qinstructions\q:\qRead source evidence.\q,\q" SB-APPEND
   key SB-APPEND S\" \q:" SB-APPEND ;


\ A request's members through its head message of the one text part, into SB.
: REQUEST-HEAD ( str -- )
   {: s:str :}
   SB-RESET
   S\" {\qmodel\q:\qtest-generation\q,\qstore\q:false,\qstream\q:true," SB-APPEND
   S\" \qinstructions\q:\qRead source evidence.\q,\qinput\q:[" SB-APPEND
   S\" {\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\q" SB-APPEND
   s SB-APPEND S\" \q}]}" SB-APPEND ;


\ A schema call's members from the end of its input up to its last, into SB.
: SCHEMA-FORMAT ( -- )
   S\" ],\qtext\q:{\qformat\q:{\qtype\q:\qjson_schema\q,\qname\q:\qanswer\q," SB-APPEND
   S\" \qstrict\q:true,\qschema\q:" SB-APPEND
   SCHEMA$ SB-APPEND
   s" }}" SB-APPEND ;


\ The body of a schema call of the part "valid", into SB.
: SCHEMA-REQUEST ( -- )
   s" valid" REQUEST-HEAD SCHEMA-FORMAT s" }" SB-APPEND ;


\ A call with parts and no items: its journal input, by which a saved record
\ is found, and its sent body, byte for byte.
: PINNED ( -- )
   s" valid" ASK
   s" schema" INPUT-HEAD SCHEMA$ SB-APPEND
   S\" ,\qparts\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}]}" SB-APPEND
   ASKED$ SB$ STR:= ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SCHEMA-REQUEST
   MODEL-PEER:SENT$ SB$ STR:= ASSERT ;


\ History items in OpenAI's shapes; OUTPUT$ keeps a space between members.
: CALLED$ ( -- str )
   S\" {\qtype\q:\qfunction_call\q,\qcall_id\q:\qcall_1\q,\qname\q:\qlookup\q,\qarguments\q:\q{}\q}" ;
: OUTPUT$ ( -- str )
   S\" {\qtype\q:\qfunction_call_output\q, \qcall_id\q:\qcall_1\q,\qoutput\q:\qfound\q}" ;
: USER-ITEM$ ( -- str )
   S\" {\qtype\q:\qmessage\q,\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}]}" ;
: ITEM ( str -- ) M MODEL:ITEM+ ;
: ADD-ITEM ( str ^MODEL:call -- str ^MODEL:call )
   {: s:str c :}
   s c MODEL:ITEM+ s c ;
: ITEM-CODE ( str -- n )
   M [: ADD-ITEM ;] catch {: code:n :} drop drop code ;
\ The value is exactly these source bytes.
: RAW-IS ( JSON:value str -- )
   {: want:str :}
   JSON:TEXT$ want STR:= ASSERT ;


\ ITEM+ before PARTS-RESET, after CHAT or after JOURNAL-INPUT$ is E-STATE, the
\ last dropping the request as a builder does; no part or item is E-CONFIG.
: ITEM-TURNS ( -- )
   CALLED$ ITEM-CODE MODEL:E-STATE = ASSERT
   CHAT
   CALLED$ ITEM-CODE MODEL:E-STATE = ASSERT
   s" valid" ASK
   CALLED$ ITEM-CODE MODEL:E-STATE = ASSERT
   REPLAY-CODE MODEL:E-STATE = ASSERT
   M MODEL:PARTS-RESET
   CALLED$ ITEM-CODE 0= ASSERT
   M MODEL:PARTS-RESET
   0 [: drop M MODEL:CHAT drop 0 ;]
   s" expected at least one part or item, found `0`; add a part with TEXT+ or IMAGE+, or an item with ITEM+"
   CONFIG-SAYS ;


\ Items follow the head message of the parts in the order added, verbatim in
\ the request and in the journal input's `items`, after `parts`.
: ITEM-ORDER ( -- )
   M MODEL:PARTS-RESET CALLED$ ITEM s" valid" M MODEL:TEXT+ OUTPUT$ ITEM
   M MODEL:JOURNAL-INPUT$ {: a:str :}
   SB-RESET
   S\" ,\qparts\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}],\qitems\q:[" SB-APPEND
   CALLED$ SB-APPEND s" ," SB-APPEND OUTPUT$ SB-APPEND s" ]}" SB-APPEND
   a SB$ STR:ENDS-WITH? ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SB-RESET s" [" SB-APPEND HEAD$ SB-APPEND s" ," SB-APPEND
   CALLED$ SB-APPEND s" ," SB-APPEND OUTPUT$ SB-APPEND s" ]" SB-APPEND
   s" input" SENT SB$ RAW-IS ;


\ A call of items alone sends them as its whole input; its journal input names
\ no part.
: ITEMS-ONLY ( -- )
   M MODEL:PARTS-RESET USER-ITEM$ ITEM
   M MODEL:JOURNAL-INPUT$ {: a:str :}
   SB-RESET S\" ,\qparts\q:[],\qitems\q:[" SB-APPEND
   USER-ITEM$ SB-APPEND s" ]}" SB-APPEND
   a SB$ STR:ENDS-WITH? ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SB-RESET s" [" SB-APPEND USER-ITEM$ SB-APPEND s" ]" SB-APPEND
   s" input" SENT SB$ RAW-IS ;


: ARRAY-ITEM ( n -- n ) s" []" ITEM ;
\ An item that is not exactly one JSON object is E-CONFIG and adds nothing.
: ITEM-REJECTIONS ( -- )
   s" valid" PREP CALLED$ ITEM
   s" " ITEM-CODE MODEL:E-CONFIG = ASSERT
   0 [: ARRAY-ITEM ;]
   s" ITEM+'s item 1:1: expected an object, found `[`; pass one JSON object"
   CONFIG-SAYS
   S\" \qx\q" ITEM-CODE MODEL:E-CONFIG = ASSERT
   s" {}{}" ITEM-CODE MODEL:E-CONFIG = ASSERT
   s" {" ITEM-CODE MODEL:E-CONFIG = ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SB-RESET s" [" SB-APPEND HEAD$ SB-APPEND s" ," SB-APPEND
   CALLED$ SB-APPEND s" ]" SB-APPEND
   s" input" SENT SB$ RAW-IS ;


\ One strict function tool in OpenAI's shape.
: TOOLS$ ( -- str )
   S\" [{\qtype\q:\qfunction\q,\qname\q:\qlookup\q,\qdescription\q:\qLooks a term up.\q,\qparameters\q:{\qtype\q:\qobject\q,\qproperties\q:{\qq\q:{\qtype\q:\qstring\q}},\qrequired\q:[\qq\q],\qadditionalProperties\q:false},\qstrict\q:true}]" ;
: TOOLS ( -- ) TOOLS$ M MODEL:TOOLS! ;


\ The body of a tools call of the part "tool-call", its tool choice the text,
\ into SB.
: CHOICE-REQUEST ( str -- )
   {: choice:str :}
   s" tool-call" REQUEST-HEAD
   S\" ],\qtools\q:" SB-APPEND TOOLS$ SB-APPEND
   S\" ,\qtool_choice\q:\q" SB-APPEND choice SB-APPEND
   S\" \q,\qparallel_tool_calls\q:false," SB-APPEND
   S\" \qinclude\q:[\qreasoning.encrypted_content\q]}" SB-APPEND ;


: TOOLS-REQUEST ( -- ) s" required" CHOICE-REQUEST ;


\ The output array of the peer's reply to "tool-call", into SB.
: TOOL-OUTPUT ( -- )
   SB-RESET s" [" SB-APPEND MODEL-PEER:REASONING$ SB-APPEND
   s" ," SB-APPEND MODEL-PEER:FUNCTION-CALL$ SB-APPEND s" ]" SB-APPEND ;


\ A tools call sends its tools verbatim, one required call, encrypted reasoning
\ and no text format; OUTPUT$ is the reply's output array, the content empty.
: TOOLS-BODY ( -- )
   TOOLS s" tool-call" PREP
   M MODEL:CHAT STR:LEN 0= ASSERT
   TOOLS-REQUEST MODEL-PEER:SENT$ SB$ STR:= ASSERT
   TOOL-OUTPUT M MODEL:OUTPUT$ SB$ STR:= ASSERT ;


\ The last of SCHEMA! and TOOLS! decides the call's form.
: FORM-LAST ( -- )
   TOOLS SCHEMA$ M MODEL:SCHEMA!
   CHAT
   SCHEMA-REQUEST MODEL-PEER:SENT$ SB$ STR:= ASSERT ;


: TOOLS-CODE ( str -- n ) M MODEL:TOOLS! s" tool-call" PREP CHAT-CODE ;
: NUMBER-TOOL ( n -- n ) s" [1]" M MODEL:TOOLS! s" tool-call" PREP M MODEL:CHAT drop ;


\ Tools other than one non-empty JSON array of objects, and neither schema nor
\ tools, are E-CONFIG at CHAT with no request sent; that call has no output.
: TOOLS-REJECTIONS ( -- )
   MODEL-PEER:CALLS@ {: before:n :}
   s" {}" TOOLS-CODE MODEL:E-CONFIG = ASSERT
   s" []" TOOLS-CODE MODEL:E-CONFIG = ASSERT
   0 [: NUMBER-TOOL ;]
   s" TOOLS!'s tools 1:2: expected an object, found `1`; pass one JSON array of one or more tool objects"
   CONFIG-SAYS
   S\" \q\q" TOOLS-CODE MODEL:E-CONFIG = ASSERT
   s" [{},1]" TOOLS-CODE MODEL:E-CONFIG = ASSERT
   s" [{}][]" TOOLS-CODE MODEL:E-CONFIG = ASSERT
   s" [{}" TOOLS-CODE MODEL:E-CONFIG = ASSERT
   1 CALL {: c:^ :}
   c MODEL:OPEN
   MODEL-PEER:BASE-URL$ c MODEL:BASE-URL!
   s" test-generation" c MODEL:GENERATION-MODEL!
   KEY-SERVICE$ KEY-ACCOUNT$ c MODEL:API-KEY!
   s" Read source evidence." c MODEL:SYSTEM!
   c MODEL:PARTS-RESET s" valid" c MODEL:TEXT+
   c [: dup MODEL:CHAT drop ;] catch {: chat-code:n :} drop chat-code MODEL:E-CONFIG = ASSERT
   c [: dup MODEL:OUTPUT$ drop ;] catch {: output-code:n :} drop output-code MODEL:E-STATE = ASSERT
   c MODEL:CLOSE
   MODEL-PEER:CALLS@ before = ASSERT ;


\ A tools reply of commentary and one call is that call, OUTPUT$ holding the
\ message before it, its phase included.
: TOOL-COMMENTARY ( -- )
   TOOLS s" tool-commentary" PREP
   M MODEL:CHAT STR:LEN 0= ASSERT
   M MODEL:OUTPUT$ JSON:PARSE {: v :}
   v s" /1/phase" JSON:AT MATCH option
      none OF false ENDOF
      some OF s" commentary" JSON:STRING= ENDOF
   ;MATCH ASSERT
   v s" /2" JSON:AT MATCH option
      none OF false ENDOF
      some OF JSON:TEXT$ MODEL-PEER:FUNCTION-CALL$ STR:= ENDOF
   ;MATCH ASSERT ;


\ A tools reply of anything but one function call, beside commentary at most,
\ is E-RESPONSE, a rejection E-REFUSED; a schema call's reply of one call has no answer: E-RESPONSE.
: TOOL-REPLIES ( -- )
   TOOLS
   s" tool-message" MODEL:E-RESPONSE FAILS
   s" tool-answer" MODEL:E-RESPONSE FAILS
   s" tool-only-commentary" MODEL:E-RESPONSE FAILS
   s" tool-only-answer" MODEL:E-RESPONSE FAILS
   s" tool-none" MODEL:E-RESPONSE FAILS
   s" tool-two" MODEL:E-RESPONSE FAILS
   s" tool-other" MODEL:E-RESPONSE FAILS
   s" tool-refusal" MODEL:E-REFUSED FAILS
   SCHEMA$ M MODEL:SCHEMA!
   s" tool-call" MODEL:E-RESPONSE FAILS ;


: OPTIONAL-ON ( n -- n ) M MODEL:TOOL-OPTIONAL! ;


\ Chats with the part and asserts a reply with no content and count items.
: ITEMS-ARE ( str n -- )
   {: s:str count:n :}
   s PREP  M MODEL:CHAT STR:LEN 0= ASSERT
   0 M MODEL:OUTPUT$ JSON:PARSE [: drop 1+ ;] JSON:EACH count = ASSERT ;


\ TOOL-OPTIONAL! sends the tool choice auto, in a chat and in a count, and
\ names it in the journal input. The reply is then one call, whatever message
\ stands beside it, or a message and no call, OUTPUT$ holding its items; one
\ with neither or with two calls is E-RESPONSE, a refusal E-REFUSED. The next
\ TOOLS! requires a call again. Without tools it is E-CONFIG.
: OPTIONAL-REPLIES ( -- )
   TOOLS M MODEL:TOOL-OPTIONAL! s" tool-call" PREP
   M MODEL:CHAT STR:LEN 0= ASSERT
   s" auto" CHOICE-REQUEST MODEL-PEER:SENT$ SB$ STR:= ASSERT
   s" tool-only-answer" 2 ITEMS-ARE
   s" tool-only-commentary" 2 ITEMS-ARE
   s" tool-answer" 3 ITEMS-ARE
   s" tool-none" MODEL:E-RESPONSE FAILS
   s" tool-two" MODEL:E-RESPONSE FAILS
   s" tool-other" MODEL:E-RESPONSE FAILS
   s" tool-only-refusal" MODEL:E-REFUSED FAILS
   s" tool-call" PREP M MODEL:COUNT-INPUT drop
   s" tool_choice" SENT s" auto" STR-IS
   s" tool-call" PREP
   M MODEL:JOURNAL-INPUT$ S\" ,\qtool_choice\q:\qauto\q,\qparts\q:" STR:CONTAINS? ASSERT
   TOOLS s" tool-call" PREP M MODEL:CHAT drop
   TOOLS-REQUEST MODEL-PEER:SENT$ SB$ STR:= ASSERT
   SCHEMA$ M MODEL:SCHEMA!
   0 [: OPTIONAL-ON ;]
   s" expected tools set by TOOLS!, found `SCHEMA!'s schema`; pass the call's tools to TOOLS! before TOOL-OPTIONAL!"
   CONFIG-SAYS ;


\ A reply opened by the compaction its request asked for: a tools reply of
\ the compaction and one call is that call, OUTPUT$ holding both in order,
\ and a schema reply's content is its message's.
: COMPACTED-REPLIES ( -- )
   TOOLS s" compact-call" PREP
   M MODEL:CHAT STR:LEN 0= ASSERT
   SB-RESET s" [" SB-APPEND MODEL-PEER:COMPACTED$ SB-APPEND
   s" ," SB-APPEND MODEL-PEER:FUNCTION-CALL$ SB-APPEND s" ]" SB-APPEND
   M MODEL:OUTPUT$ SB$ STR:= ASSERT
   SCHEMA$ M MODEL:SCHEMA!
   s" compact-answer" PREP
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT ;


\ A tools call's journal input names its tools where a schema call's names its
\ schema, then its parts and items.
: TOOLS-JOURNAL ( -- )
   TOOLS
   M MODEL:PARTS-RESET s" valid" M MODEL:TEXT+ CALLED$ ITEM
   M MODEL:JOURNAL-INPUT$ {: a:str :}
   s" tools" INPUT-HEAD TOOLS$ SB-APPEND
   S\" ,\qparts\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}],\qitems\q:[" SB-APPEND
   CALLED$ SB-APPEND s" ]}" SB-APPEND
   a SB$ STR:= ASSERT ;


\ A web search call's body: its schema, the provider's web search and the
\ sources asked for, into SB.
: SEARCH-REQUEST ( -- )
   s" web-search" REQUEST-HEAD SCHEMA-FORMAT
   S\" ,\qtools\q:[{\qtype\q:\qweb_search\q}]," SB-APPEND
   S\" \qinclude\q:[\qweb_search_call.action.sources\q]}" SB-APPEND ;


: SEARCH-ON ( n -- n ) M MODEL:WEB-SEARCH! ;
: SOURCE+ ( str -- ) SB-APPEND s" |" SB-APPEND ;


\ WEB-SEARCH! offers the provider's web search with the schema, asks for its
\ searches' sources and names it in the journal input; SEARCHES counts the
\ reply's web search calls and SOURCES hands each URL they consulted once, in
\ order: a search's sources and the page an open_page action read.
: SEARCH-BODY ( -- )
   SCHEMA$ M MODEL:SCHEMA! M MODEL:WEB-SEARCH!
   s" web-search" PREP
   M MODEL:JOURNAL-INPUT$ {: a:str :}
   s" schema" INPUT-HEAD SCHEMA$ SB-APPEND
   S\" ,\qweb_search\q:true,\qparts\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qweb-search\q}]}" SB-APPEND
   a SB$ STR:= ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   SEARCH-REQUEST MODEL-PEER:SENT$ SB$ STR:= ASSERT
   M MODEL:SEARCHES 3 = ASSERT
   SB-RESET M [: SOURCE+ ;] MODEL:SOURCES
   SB$ s" https://a.example/1|https://b.example/2|https://c.example/3|https://d.example/4|" STR:= ASSERT ;


\ SCHEMA! sets the form without web search, so a call sends neither member;
\ WEB-SEARCH! after TOOLS! is E-CONFIG.
: SEARCH-CLEARED ( -- )
   M MODEL:WEB-SEARCH! SCHEMA$ M MODEL:SCHEMA!
   CHAT
   SCHEMA-REQUEST MODEL-PEER:SENT$ SB$ STR:= ASSERT
   M MODEL:SEARCHES 0= ASSERT
   TOOLS
   0 [: SEARCH-ON ;]
   s" expected a schema set by SCHEMA!, found `TOOLS!'s tools`; pass the reply's JSON schema to SCHEMA! before WEB-SEARCH!"
   CONFIG-SAYS ;


\ WEB-SEARCH! on a call with no schema set is E-CONFIG.
: SEARCH-UNSET ( -- )
   1 CALL {: c:^ :}
   c MODEL:OPEN
   0 [: drop 1 CALL MODEL:WEB-SEARCH! 0 ;]
   s" expected a schema set by SCHEMA!, found an empty text; pass the reply's JSON schema to SCHEMA! before WEB-SEARCH!"
   CONFIG-SAYS
   c MODEL:CLOSE ;


\ A web search call's record counts its reply's web search calls; a call
\ without web search records no count.
: SEARCH-RECORDED ( -- )
   TEST-RECORDER
   SCHEMA$ M MODEL:SCHEMA! M MODEL:WEB-SEARCH!
   PURPOSE s" web-search" PREP
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" web_searches" RECORDED 3 INT-IS
   SCHEMA$ M MODEL:SCHEMA!
   PURPOSE CHAT
   RECORDER$ JSON:PARSE OBJECT s" web_searches" HAS? 0= ASSERT ;


\ The record a tools call saved holds empty content and replays with no
\ request and the same output.
: TOOLS-REPLAY ( -- )
   CAPTURE
   TOOLS s" tool-call" PREP
   M MODEL:CHAT STR:LEN 0= ASSERT
   RECORD$ s" content" MEMBER s" " STR-IS
   MODEL-PEER:CALLS@ {: calls:n :}
   s" tool-call" ASK
   RECORD$ M MODEL:REPLAY STR:LEN 0= ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   TOOL-OUTPUT M MODEL:OUTPUT$ SB$ STR:= ASSERT ;


: COUNT-CODE ( ^MODEL:call -- n )
   [: dup MODEL:COUNT-INPUT drop ;] catch {: code:n :} drop code ;


\ A count body's members through its instructions and the head message of the
\ one text part, the effort high, into SB.
: COUNT-HEAD ( str -- )
   {: s:str :}
   SB-RESET
   S\" {\qmodel\q:\qtest-generation\q,\qreasoning\q:{\qeffort\q:\qhigh\q}," SB-APPEND
   S\" \qinstructions\q:\qRead source evidence.\q,\qinput\q:[" SB-APPEND
   S\" {\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\q" SB-APPEND
   s SB-APPEND S\" \q}]}" SB-APPEND ;


\ A count sends the members the count endpoint accepts in the chat body's
\ order, with no store, stream, include, service_tier, prompt_cache_key,
\ prompt_cache_options, max_output_tokens or context_management: a tools
\ call its tools, one required call and no parallel calls, a schema call its
\ text format, a search call its text format and the web search tool. It
\ answers the peer's count, the body's length.
: COUNT-BODY ( -- )
   TOOLS s" high" M MODEL:EFFORT!
   s" test:count" M MODEL:CACHE-KEY! s" flex" M MODEL:SERVICE-TIER!
   s" explicit" M MODEL:CACHE-MODE!
   9200 M MODEL:MAX-OUTPUT! 5000 M MODEL:COMPACT-AT!
   s" tool-call" PREP CALLED$ ITEM
   M MODEL:COUNT-INPUT {: tools-n:n :}
   s" tool-call" COUNT-HEAD s" ," SB-APPEND CALLED$ SB-APPEND
   S\" ],\qtools\q:" SB-APPEND TOOLS$ SB-APPEND
   S\" ,\qtool_choice\q:\qrequired\q,\qparallel_tool_calls\q:false}" SB-APPEND
   MODEL-PEER:SENT$ SB$ STR:= ASSERT
   tools-n MODEL-PEER:SENT$ STR:LEN = ASSERT
   SCHEMA$ M MODEL:SCHEMA!
   s" valid" PREP
   M MODEL:COUNT-INPUT {: schema-n:n :}
   s" valid" COUNT-HEAD
   S\" ],\qtext\q:{\qformat\q:{\qtype\q:\qjson_schema\q,\qname\q:\qanswer\q," SB-APPEND
   S\" \qstrict\q:true,\qschema\q:" SB-APPEND SCHEMA$ SB-APPEND s" }}}" SB-APPEND
   MODEL-PEER:SENT$ SB$ STR:= ASSERT
   schema-n MODEL-PEER:SENT$ STR:LEN = ASSERT
   M MODEL:WEB-SEARCH! s" valid" PREP
   M MODEL:COUNT-INPUT drop
   s" valid" COUNT-HEAD SCHEMA-FORMAT
   S\" ,\qtools\q:[{\qtype\q:\qweb_search\q}]}" SB-APPEND
   MODEL-PEER:SENT$ SB$ STR:= ASSERT
   SCHEMA$ M MODEL:SCHEMA!
   s" " M MODEL:EFFORT! s" " M MODEL:CACHE-KEY! s" " M MODEL:SERVICE-TIER!
   s" " M MODEL:CACHE-MODE!
   0 M MODEL:MAX-OUTPUT! 0 M MODEL:COMPACT-AT! ;


create COUNTED 32768 allot    \ the input member of the last count body kept
variable COUNTED-U
: COUNTED$ ( -- str ) COUNTED COUNTED-U @ >str ;


\ A count leaves its request built: the CHAT after it sends the counted input
\ byte for byte and reads the tools reply as any tools call does.
: COUNT-THEN-CHAT ( -- )
   TOOLS s" tool-call" PREP CALLED$ ITEM
   M MODEL:COUNT-INPUT drop
   s" input" SENT JSON:TEXT$ {: a:str :}
   a STR:LEN 32768 <= ASSERT
   a COUNTED 32768 SPAN:MAKE SPAN:COPY a STR:LEN COUNTED-U !
   M MODEL:CHAT STR:LEN 0= ASSERT
   s" input" SENT COUNTED$ RAW-IS
   TOOL-OUTPUT M MODEL:OUTPUT$ SB$ STR:= ASSERT
   SCHEMA$ M MODEL:SCHEMA! ;


\ A count's journal input is a generation input's with kind input_tokens and
\ the count endpoint; its record holds empty content and the recorder records
\ it as kind input_tokens. The same count again replays from the journal with
\ no request and no record and answers the same count. A journaled CHAT then sends
\ the counted request unrebuilt, under the journal input a fresh build gives.
\ The recorder stays until OPEN, so the call is opened again for the cases after.
: COUNT-JOURNAL ( -- )
   CAPTURE
   TEST-RECORDER
   0 RECORDS-MADE ! false RECORDER-FAIL !
   PURPOSE s" valid" PREP
   M MODEL:COUNT-INPUT {: tokens:n :}
   tokens MODEL-PEER:SENT$ STR:LEN = ASSERT
   RECORDS-MADE @ 1 = ASSERT
   s" kind" RECORDED s" input_tokens" STR-IS
   RECORD$ s" content" MEMBER s" " STR-IS
   SB-RESET
   S\" {\qkind\q:\qinput_tokens\q,\qconfiguration\q:{\qbackend\q:\qopenai-responses\q," SB-APPEND
   S\" \qmodel\q:\qtest-generation\q,\qendpoint\q:\q" SB-APPEND
   MODEL-PEER:BASE-URL$ SB-APPEND
   S\" /responses/input_tokens\q},\qinstructions\q:\qRead source evidence.\q,\qschema\q:" SB-APPEND
   SCHEMA$ SB-APPEND
   S\" ,\qparts\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}]}" SB-APPEND
   INPUT$ SB$ STR:= ASSERT
   MODEL-PEER:CALLS@ {: calls:n :}
   true JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   PURPOSE s" valid" PREP
   M MODEL:COUNT-INPUT tokens = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   RECORDS-MADE @ 1 = ASSERT
   CAPTURE
   PURPOSE M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   PURPOSE s" valid" ASK
   ASKED$ INPUT$ STR:= ASSERT
   M MODEL:CLOSE SETUP ;


\ A request JOURNAL-INPUT$ finished is not counted: COUNT-INPUT is E-STATE and
\ sends nothing, and the finished request still sends with CHAT or replays.
: COUNT-PREPARED ( -- )
   CAPTURE
   MODEL-PEER:CALLS@ {: before:n :}
   s" valid" ASK
   M COUNT-CODE MODEL:E-STATE = ASSERT
   MODEL-PEER:CALLS@ before = ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   s" valid" ASK
   M COUNT-CODE MODEL:E-STATE = ASSERT
   RECORD$ M MODEL:REPLAY TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT ;


\ OpenAI's rejection of a count over the model's context is E-CAPACITY.
: COUNT-TOO-LARGE ( -- )
   s" too-large" PREP
   M COUNT-CODE MODEL:E-CAPACITY = ASSERT ;


\ A count the provider fails keeps its request: COUNT-INPUT sends the same
\ body again.
: COUNT-RESENT ( -- )
   s" valid" PREP
   s" http-error" MODEL-PEER:FAIL-NEXT
   M COUNT-CODE MODEL:E-UNAVAILABLE = ASSERT
   KEEP-SENT
   M COUNT-CODE 0= ASSERT
   SENT-AGAIN ;


\ A count has no content: CONTENT$ and OUTPUT$ after it are E-STATE. A count
\ with no request built, as after a CHAT, is E-STATE, and one of a call with
\ neither schema nor tools E-CONFIG, each sending nothing.
: COUNT-RESULT ( -- )
   s" valid" PREP M MODEL:COUNT-INPUT drop
   CONTENT-CODE MODEL:E-STATE = ASSERT
   M [: dup MODEL:OUTPUT$ drop ;] catch {: code:n :} drop code MODEL:E-STATE = ASSERT
   CHAT
   MODEL-PEER:CALLS@ {: before:n :}
   M COUNT-CODE MODEL:E-STATE = ASSERT
   1 CALL {: c:^ :}
   c MODEL:OPEN
   MODEL-PEER:BASE-URL$ c MODEL:BASE-URL!
   s" test-generation" c MODEL:GENERATION-MODEL!
   KEY-SERVICE$ KEY-ACCOUNT$ c MODEL:API-KEY!
   s" Read source evidence." c MODEL:SYSTEM!
   c MODEL:PARTS-RESET s" valid" c MODEL:TEXT+
   0 [: drop 1 CALL MODEL:COUNT-INPUT drop 0 ;]
   s" expected a reply form set by SCHEMA! or TOOLS!, found an empty text; pass the reply's JSON schema to SCHEMA! or its tools to TOOLS!"
   CONFIG-SAYS
   c MODEL:CLOSE
   MODEL-PEER:CALLS@ before = ASSERT ;


: COMPACT-CODE ( ^MODEL:call -- n )
   [: dup MODEL:COMPACT ;] catch {: code:n :} drop code ;


\ The window the peer answers a compaction whose first text is t and whose
\ body is n bytes, into SB.
: WINDOW ( str n -- )
   {: t:str body-u:n :}
   SB-RESET
   S\" [{\qtype\q:\qmessage\q,\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\q" SB-APPEND
   t SB-APPEND
   S\" \q}]},{\qtype\q:\qcompaction\q,\qid\q:\qcmp_item\q,\qencrypted_content\q:\qlen-" SB-APPEND
   body-u FMT:SB-U S\" \q}]" SB-APPEND ;


\ A compaction sends exactly model, prompt_cache_key, service_tier,
\ instructions and input: no tools, reasoning, text, store, stream, include or
\ prompt_cache_options.
: COMPACT-BODY ( -- )
   TOOLS s" high" M MODEL:EFFORT!
   s" test:compact" M MODEL:CACHE-KEY! s" flex" M MODEL:SERVICE-TIER!
   s" explicit" M MODEL:CACHE-MODE!
   s" valid" PREP CALLED$ ITEM
   M MODEL:COMPACT
   SB-RESET
   S\" {\qmodel\q:\qtest-generation\q,\qprompt_cache_key\q:\qtest:compact\q," SB-APPEND
   S\" \qservice_tier\q:\qflex\q,\qinstructions\q:\qRead source evidence.\q,\qinput\q:[" SB-APPEND
   S\" {\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}]}," SB-APPEND
   CALLED$ SB-APPEND s" ]}" SB-APPEND
   MODEL-PEER:SENT$ SB$ STR:= ASSERT
   s" " M MODEL:EFFORT! s" " M MODEL:CACHE-KEY! s" " M MODEL:SERVICE-TIER!
   s" " M MODEL:CACHE-MODE!
   SCHEMA$ M MODEL:SCHEMA! ;


\ A count after a compaction under CACHE-SYSTEM!, whose input has items and no
\ parts, sends the marked message directly before the window's items.
: COMPACT-MARKED ( -- )
   s" Read source evidence." M MODEL:CACHE-SYSTEM!
   s" valid" PREP CALLED$ ITEM
   M MODEL:COMPACT
   MODEL-PEER:SENT$ STR:LEN {: body-u:n :}
   M MODEL:COUNT-INPUT drop
   INSTRUCTED? 0= ASSERT
   s" valid" body-u WINDOW
   SB$ STR:DATA 1+ SB$ STR:LEN 1- >str MARKED-INPUT? ASSERT
   s" Read source evidence." M MODEL:SYSTEM! ;


\ A compaction leaves its window as the call's finished input: a TOOLS! after
\ it keeps it, the count and the CHAT after it send the window byte for byte
\ with the tools set, and the CHAT reads the tools reply as any tools call.
: COMPACT-THEN-CHAT ( -- )
   TOOLS s" tool-call" PREP CALLED$ ITEM OUTPUT$ ITEM
   M MODEL:COUNT-INPUT drop
   M MODEL:COMPACT
   MODEL-PEER:SENT$ STR:LEN {: body-u:n :}
   TOOLS
   M MODEL:COUNT-INPUT drop
   s" tool-call" body-u WINDOW s" input" SENT SB$ RAW-IS
   M MODEL:CHAT STR:LEN 0= ASSERT
   s" tool-call" body-u WINDOW s" input" SENT SB$ RAW-IS
   s" tools" SENT TOOLS$ RAW-IS
   TOOL-OUTPUT M MODEL:OUTPUT$ SB$ STR:= ASSERT
   SCHEMA$ M MODEL:SCHEMA! ;


\ A compaction's journal input is kind compaction with the compact endpoint,
\ the parts and items as built and no effort, schema or tools; its record holds
\ empty content and a configuration with no effort, and the recorder records it
\ as kind compaction with the reply's usage and no effort. The same compaction
\ again replays from the journal with no request, after which
\ GENERATION-CONFIG$ still carries the effort, and leaves the live window,
\ which the count after it sends. The recorder stays until OPEN, so the call
\ is opened again for the cases after.
: COMPACT-JOURNAL ( -- )
   CAPTURE
   TEST-RECORDER
   0 RECORDS-MADE ! false RECORDER-FAIL !
   s" high" M MODEL:EFFORT!
   PURPOSE s" valid" PREP CALLED$ ITEM
   M MODEL:COMPACT
   MODEL-PEER:SENT$ STR:LEN {: body-u:n :}
   RECORDS-MADE @ 1 = ASSERT
   s" kind" RECORDED s" compaction" STR-IS
   s" effort" RECORDED NULL-IS
   RECORD$ s" configuration" MEMBER s" effort" HAS? 0= ASSERT
   s" input_tokens" RECORDED 11 INT-IS
   s" kind" USAGE s" compaction" STR-IS
   s" input_tokens" USAGE 11 INT-IS
   RECORD$ s" content" MEMBER s" " STR-IS
   SB-RESET
   S\" {\qkind\q:\qcompaction\q,\qconfiguration\q:{\qbackend\q:\qopenai-responses\q," SB-APPEND
   S\" \qmodel\q:\qtest-generation\q,\qendpoint\q:\q" SB-APPEND
   MODEL-PEER:BASE-URL$ SB-APPEND
   S\" /responses/compact\q},\qinstructions\q:\qRead source evidence.\q," SB-APPEND
   S\" \qparts\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qvalid\q}],\qitems\q:[" SB-APPEND
   CALLED$ SB-APPEND s" ]}" SB-APPEND
   INPUT$ SB$ STR:= ASSERT
   MODEL-PEER:CALLS@ {: calls:n :}
   true JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   PURPOSE s" valid" PREP CALLED$ ITEM
   M MODEL:COMPACT
   MODEL-PEER:CALLS@ calls = ASSERT
   M MODEL:GENERATION-CONFIG$ s" effort" MEMBER s" high" STR-IS
   CAPTURE
   PURPOSE M MODEL:COUNT-INPUT drop
   s" valid" body-u WINDOW s" input" SENT SB$ RAW-IS
   M MODEL:CLOSE SETUP ;


\ A journal hit of a compaction record whose reply carries no usage takes its
\ window with no request.
: UNCOUNTED-REPLAY ( -- )
   CAPTURE
   PURPOSE s" valid" PREP CALLED$ ITEM
   M MODEL:COMPACT
   UNCOUNTED-RECORD
   MODEL-PEER:CALLS@ {: calls:n :}
   true JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   PURPOSE s" valid" PREP CALLED$ ITEM
   M MODEL:COMPACT
   MODEL-PEER:CALLS@ calls = ASSERT
   false JOURNAL-READY ! CAPTURE ;


\ A request JOURNAL-INPUT$ finished is not compacted: COMPACT is E-STATE and
\ sends nothing, and the finished request still sends with CHAT.
: COMPACT-PREPARED ( -- )
   CAPTURE
   MODEL-PEER:CALLS@ {: before:n :}
   s" valid" ASK
   M COMPACT-CODE MODEL:E-STATE = ASSERT
   MODEL-PEER:CALLS@ before = ASSERT
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT ;


\ OpenAI's rejection of a compaction over the model's context is E-CAPACITY.
: COMPACT-TOO-LARGE ( -- )
   s" too-large" PREP
   M COMPACT-CODE MODEL:E-CAPACITY = ASSERT ;


\ A compaction the provider fails keeps its request: COMPACT sends the same
\ body again.
: COMPACT-RESENT ( -- )
   s" valid" PREP
   s" http-error" MODEL-PEER:FAIL-NEXT
   M COMPACT-CODE MODEL:E-UNAVAILABLE = ASSERT
   KEEP-SENT
   M COMPACT-CODE 0= ASSERT
   SENT-AGAIN ;


\ A compaction has no content: CONTENT$ and OUTPUT$ after it are E-STATE, and
\ its usage is the reply's. A call with neither schema nor tools compacts. A
\ compaction with no request built, as after a CHAT, is E-STATE and sends
\ nothing.
: COMPACT-RESULT ( -- )
   s" valid" PREP M MODEL:COMPACT
   CONTENT-CODE MODEL:E-STATE = ASSERT
   M [: dup MODEL:OUTPUT$ drop ;] catch {: code:n :} drop code MODEL:E-STATE = ASSERT
   M MODEL:INPUT-TOKENS 11 = ASSERT
   M MODEL:CACHED-TOKENS 4 = ASSERT
   M MODEL:OUTPUT-TOKENS 6 = ASSERT
   M MODEL:REASONING-TOKENS 2 = ASSERT
   1 CALL {: c:^ :}
   c MODEL:OPEN
   MODEL-PEER:BASE-URL$ c MODEL:BASE-URL!
   s" test-generation" c MODEL:GENERATION-MODEL!
   KEY-SERVICE$ KEY-ACCOUNT$ c MODEL:API-KEY!
   s" Read source evidence." c MODEL:SYSTEM!
   c MODEL:PARTS-RESET s" valid" c MODEL:TEXT+
   c COMPACT-CODE 0= ASSERT
   c MODEL:CLOSE
   CHAT
   MODEL-PEER:CALLS@ {: before:n :}
   M COMPACT-CODE MODEL:E-STATE = ASSERT
   MODEL-PEER:CALLS@ before = ASSERT ;


\ The count after a compaction that failed E-RESPONSE sends the input as built:
\ one user message of the text.
: UNTOUCHED ( str -- )
   {: t:str :}
   M MODEL:COUNT-INPUT drop
   SB-RESET
   S\" [{\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\q" SB-APPEND
   t SB-APPEND S\" \q}]}]" SB-APPEND
   s" input" SENT SB$ RAW-IS ;


\ A compaction of the text whose reply is E-RESPONSE leaves the input as built.
: BAD-WINDOW ( str -- )
   {: s:str :}
   s PREP
   M COMPACT-CODE MODEL:E-RESPONSE = ASSERT
   s UNTOUCHED ;


\ A compaction reply with no compaction item is E-RESPONSE and is recorded; the
\ recorder stays until OPEN, so the call is opened again for the cases after.
: COMPACT-REPLY ( -- )
   CAPTURE
   TEST-RECORDER
   0 RECORDS-MADE ! false RECORDER-FAIL !
   s" auto" M MODEL:SERVICE-TIER!
   PURPOSE s" bad-compact" PREP
   M COMPACT-CODE MODEL:E-RESPONSE = ASSERT
   RECORDS-MADE @ 1 = ASSERT
   s" input_tokens" RECORDED 11 INT-IS
   s" requested_tier" RECORDED s" auto" STR-IS
   s" service_tier" RECORDED s" flex" STR-IS
   s" served_model" RECORDED s" test-compaction-1127" STR-IS
   s" served_at" RECORDED 0 INT-IS
   PURPOSE s" bad-compact" UNTOUCHED
   M MODEL:CLOSE SETUP ;


\ A compaction reply with a bad window, or with no usage, is E-RESPONSE and
\ leaves the input as built.
: COMPACT-WINDOWS ( -- )
   s" empty-window" BAD-WINDOW
   s" number-window" BAD-WINDOW
   s" late-window" BAD-WINDOW
   s" no-usage-window" BAD-WINDOW ;


\ Both producer configurations name this base.
: BASE-IS ( str -- )
   {: want:str :}
   M MODEL:GENERATION-CONFIG$ s" base_url" MEMBER want STR-IS
   M MODEL:EMBEDDING-CONFIG$ s" base_url" MEMBER want STR-IS ;


: OPENAI-GET ( n str ^VEC:vector<u8> -- bool )
   {: ctx:n input:str out:^ :}
   input s" configuration" MEMBER
   s" endpoint" FOUND
   s" https://api.openai.com/v1/responses" STR-IS
   JOURNAL-RECORD JOURNAL-RECORD-U @ >str out VEC:APPEND
   true ;


\ Producer configurations name the effective base. An empty base restores
\ OpenAI's: the journal input names its chat route and the hit returns content
\ with no provider call. The record it returns is a live call's to the peer,
\ captured first.
: OPENAI-BASE ( -- )
   MODEL-PEER:BASE-URL$ BASE-IS
   s" valid" JOURNAL-TEXT 5 SPAN:MAKE SPAN:COPY
   JOURNAL-TEXT 5 + JOURNAL-U 5 - XS
   CAPTURE
   JOURNAL-TEXT JOURNAL-U >str PREP
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   s" " M MODEL:BASE-URL!
   s" https://api.openai.com/v1" BASE-IS
   0 [: OPENAI-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   MODEL-PEER:CALLS@ {: calls:n :}
   JOURNAL-TEXT JOURNAL-U >str PREP
   M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT ;


: IDENTITY$ ( -- str ) s" 7907646426070047a77226ac3e684fbbe8410524f7b4a74d02837e43f2146bab" ;


: OLLAMA-ON ( str n n -- )
   {: url:str d:n deadline:n :}
   url s" bge-m3:567m" IDENTITY$ d deadline M MODEL:OLLAMA! ;

: OLLAMA-AT ( n n -- )
   {: d:n deadline:n :}
   MODEL-PEER:OLLAMA-URL$ d deadline OLLAMA-ON ;

: OLLAMA-DIMS ( n -- n ) {: d:n :} d UNTIMED OLLAMA-AT d ;


\ With RESEND-WAIT! on, a held embedding reply ends the call at its 300 ms
\ deadline, not before it, E-TIMEOUT after its one send, with no rest. A send
\ the deadline cuts before its request has left whole, as on a busy host,
\ rests and goes again, so a rest here means the peer has had no request.
: DEADLINE-ENDS ( -- )
   3 300 OLLAMA-AT
   60000 M MODEL:RESEND-WAIT!
   s" hold" INPUTS
   RESEND-MARK
   mono-ns {: t0:n :}
   M MODEL:START-EMBED
   begin SERVE-SETTLED 0= while
      SENDS-SINCE 0= ASSERT
      REST-OVER drop
   repeat
   AWAIT-CODE MODEL:E-TIMEOUT = ASSERT
   mono-ns t0 - 300 1000000 * >= ASSERT
   MODEL-PEER:AWAIT-HOLD
   SENDS-SINCE 1 = ASSERT
   0 M MODEL:RESEND-WAIT! ;


\ 32 MB: a listener that accepts nothing takes the headers, never all of it.
$2000000 constant STALL-U
: STALL-INPUT ( -- )
   STALL-U MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: a:^ :}
   [char] x a STALL-U SPAN:MAKE SPAN:FILL
   a STALL-U >str INPUTS
   a STALL-U MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES ;

\ An embedding whose body is never sent whole ends at its 300 ms deadline
\ E-TRANSPORT: the provider never had the request.
: STALL-ENDS ( -- )
   SILENT-PORT {: fd:n port:n :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND port FMT:SB-INT
   s" /api/embed" SB-APPEND SB$ 3 300 OLLAMA-ON
   0 M MODEL:RESEND-WAIT!
   STALL-INPUT
   EMBED-CODE MODEL:E-TRANSPORT = ASSERT
   fd CLOSE-FD ;


\ With RESEND-WAIT! on, an embedding whose connection is refused rests, is
\ sent again and rests again; a CANCEL then lands it E-CANCELLED.
: REFUSED-RESTS ( -- )
   SB-RESET s" http://127.0.0.1:" SB-APPEND CLOSED-PORT FMT:SB-INT
   s" /api/embed" SB-APPEND
   SB$ s" bge-m3:567m" IDENTITY$ 3 UNTIMED M MODEL:OLLAMA!
   1 M MODEL:RESEND-WAIT!
   s" one" INPUTS
   M MODEL:START-EMBED
   SERVE-TO-REST
   M MODEL:RESEND-DUE {: due:n :}
   begin M MODEL:RESEND-DUE due = while
      M MODEL:SERVE drop SERVE-PAUSE
   repeat
   SERVE-TO-REST
   M MODEL:RESEND-DUE due > ASSERT
   M MODEL:CANCEL ASSERT
   M MODEL:SERVE ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   0 M MODEL:RESEND-WAIT!
   3 OLLAMA-DIMS drop ;


\ A rejected OLLAMA! keeps the configured endpoint.
: EMPTY-OLLAMA ( n -- n )
   {: n:n :}
   s" http://127.0.0.1:9/api/embed" s" " IDENTITY$ 3 60000 M MODEL:OLLAMA! n ;

\ An Ollama call of more than MODEL:INPUT-MAX inputs, OpenAI's limit, reaches
\ Ollama in one request, and each input's vector is read by its index.
: OLLAMA-PAST-INPUT-MAX ( -- )
   M MODEL:INPUT-RESET
   MODEL:INPUT-MAX 1+ 0 ?do s" y" M MODEL:INPUT+ loop
   MODEL-PEER:CALLS@ {: calls:n :}
   M MODEL:EMBED
   MODEL-PEER:CALLS@ calls 1+ = ASSERT
   MODEL:INPUT-MAX 1+ 0 ?do
      i M MODEL:VECTOR@ i s>f F32:NARROW 0 0 VECTOR-IS
   loop ;


: OLLAMA-CASES ( -- )
   3 OLLAMA-DIMS drop
   M MODEL:EMBEDDING-CONFIG$ s" identity" MEMBER IDENTITY$ STR-IS
   0 [: EMPTY-OLLAMA ;] s" expected OLLAMA!'s model, found an empty text; pass a text of 1 byte or more" CONFIG-SAYS
   s" one" INPUTS
   s" two" M MODEL:INPUT+
   M MODEL:EMBED
   0 M MODEL:VECTOR@ $3DCCCCCD $3E4CCCCD $3E99999A VECTOR-IS
   1 M MODEL:VECTOR@ 0 $3F800000 $40000000 VECTOR-IS
   s" bad-count" EMBED-ERROR
   s" bad-dims" EMBED-ERROR
   s" bad-finite" EMBED-ERROR
   s" bad-single" EMBED-ERROR
   s" past-half" INPUTS
   M MODEL:EMBED
   0 M MODEL:VECTOR@ $3F800001 0 $3F800000 VECTOR-IS
   s" too-large" INPUTS
   EMBED-CODE MODEL:E-CAPACITY = ASSERT
   M MODEL:HTTP-STATUS 400 = ASSERT
   OLLAMA-PAST-INPUT-MAX
   DEADLINE-ENDS
   STALL-ENDS
   REFUSED-RESTS
   0 [: OLLAMA-DIMS ;] CODE-OF MODEL:E-CONFIG = ASSERT ;


: SPACE-ID$ ( -- str ) s" text-embedding-3-small@openai" ;
create KEY-TEXT 512 allot     \ the embedding key before an identity
variable KEY-U

: KEEP-KEY ( -- )
   M MODEL:EMBEDDING-CONFIG$ {: s:str :}
   s STR:LEN 512 <= ASSERT
   s KEY-TEXT 512 SPAN:MAKE SPAN:COPY
   s STR:LEN KEY-U ! ;

: KEY-KEPT? ( -- bool )
   M MODEL:EMBEDDING-CONFIG$ KEY-TEXT KEY-U @ >str STR:= ;

: KEY-MEMBER ( str -- JSON:value )
   {: k:str :} M MODEL:EMBEDDING-CONFIG$ k MEMBER ;

: KEY-HAS? ( str -- bool )
   {: k:str :} M MODEL:EMBEDDING-CONFIG$ JSON:PARSE OBJECT k HAS? ;


\ An OpenAI embedding's key names the identity set in place of its base URL;
\ an empty identity leaves the key as it was.
: IDENTITY-KEY ( -- )
   s" an embedding's key names its identity, not its base" T-LABEL
   KEEP-KEY
   SPACE-ID$ M MODEL:EMBEDDING-IDENTITY!
   s" identity" KEY-MEMBER SPACE-ID$ STR-IS
   s" base_url" KEY-HAS? 0= ASSERT
   s" " M MODEL:EMBEDDING-IDENTITY!
   KEY-KEPT? ASSERT
   T-LABEL-CLEAR ;


\ EMBEDDING-MODEL! clears the identity, OLLAMA!'s too: the key names the
\ base URL again.
: IDENTITY-CLEARED ( -- )
   s" EMBEDDING-MODEL! clears an embedding's identity" T-LABEL
   SPACE-ID$ M MODEL:EMBEDDING-IDENTITY!
   3 DIMS drop
   KEY-KEPT? ASSERT
   3 OLLAMA-DIMS drop
   3 DIMS drop
   KEY-KEPT? ASSERT
   T-LABEL-CLEAR ;


: OLLAMA-IDENTITY ( n -- n ) SPACE-ID$ M MODEL:EMBEDDING-IDENTITY! ;
: OLLAMA-UNIDENTIFIED ( n -- n ) s" " M MODEL:EMBEDDING-IDENTITY! ;
: UNMODELLED-IDENTITY ( n -- n ) SPACE-ID$ 1 CALL MODEL:EMBEDDING-IDENTITY! ;

\ EMBEDDING-IDENTITY! before EMBEDDING-MODEL!, or on a call OLLAMA!
\ configured, is E-STATE; Ollama's identity stays.
: IDENTITY-ORDER ( -- )
   s" EMBEDDING-IDENTITY! is E-STATE unless EMBEDDING-MODEL! came first" T-LABEL
   1 CALL MODEL:OPEN
   0 [: UNMODELLED-IDENTITY ;] CODE-OF MODEL:E-STATE = ASSERT
   1 CALL MODEL:CLOSE
   3 OLLAMA-DIMS drop
   0 [: OLLAMA-IDENTITY ;] CODE-OF MODEL:E-STATE = ASSERT
   0 [: OLLAMA-UNIDENTIFIED ;] CODE-OF MODEL:E-STATE = ASSERT
   s" identity" KEY-MEMBER IDENTITY$ STR-IS
   3 DIMS drop
   T-LABEL-CLEAR ;


\ An embedding's journal input and record carry its identity, and a journal
\ hit restores the key the live call had.
: IDENTITY-JOURNAL ( -- )
   s" an embedding's journal input and record carry its identity" T-LABEL
   SPACE-ID$ M MODEL:EMBEDDING-IDENTITY!
   false JOURNAL-READY !
   0 [: JOURNAL-GET ;] [: JOURNAL-PUT ;] M MODEL:JOURNAL!
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   INPUT$ s" configuration" MEMBER s" identity" FOUND SPACE-ID$ STR-IS
   RECORD$ s" configuration" MEMBER s" identity" FOUND SPACE-ID$ STR-IS
   MODEL-PEER:CALLS@ {: calls:n :}
   s" one" INPUTS s" two" M MODEL:INPUT+ M MODEL:EMBED
   MODEL-PEER:CALLS@ calls = ASSERT
   s" identity" KEY-MEMBER SPACE-ID$ STR-IS
   s" base_url" KEY-HAS? 0= ASSERT
   T-LABEL-CLEAR ;


: ST ( -- ^MODEL:settings ) 0 SETS ;
: SVC$ ( -- str ) SETTINGS-SERVICE$ ;
: FILE ( str str -- ) {: a:str v:str :} SVC$ a v SECRET:WRITE ;
: UNFILE ( str -- ) {: s:str :} SVC$ s SECRET:ERASE drop ;
: ST-OPEN ( n -- n ) SVC$ ST MODEL:SETTINGS-OPEN ;
: ST-APPLY ( n -- n ) ST M MODEL:SETTINGS-APPLY ;
: ST-SERVICE ( n -- n ) ST MODEL:SETTINGS-SERVICE$ drop ;
: ST-MODEL ( n -- n ) ST MODEL:SETTINGS-MODEL$ drop ;
: ST-BASE ( n -- n ) ST MODEL:SETTINGS-BASE$ drop ;
: GEN-IS ( str str -- )
   {: k:str want:str :}
   M MODEL:GENERATION-CONFIG$ k MEMBER want STR-IS ;


\ Opens the settings, checks that they read base, applies them to the call
\ and closes them.
: APPLIED ( str -- )
   SVC$ ST MODEL:SETTINGS-OPEN
   ST MODEL:SETTINGS-BASE$ swap STR:= ASSERT
   ST M MODEL:SETTINGS-APPLY
   ST MODEL:SETTINGS-CLOSE ;


\ Settings filed under their own service point a freshly opened call at their
\ model, base and key item, which stay in force after the settings close: the
\ call goes through the peer. Open settings read back the filed service,
\ model and base, an absent base-url as empty. A second OPEN, and an APPLY or
\ read after CLOSE, are E-STATE; an absent base-url gives OpenAI's; a missing
\ model or an ftp base is E-CONFIG and leaves the settings closed.
: SETTINGS-CASES ( -- )
   M MODEL:OPEN
   SVC$ ST MODEL:SETTINGS-OPEN
   0 [: ST-OPEN ;] CODE-OF MODEL:E-STATE = ASSERT
   ST MODEL:SETTINGS-SERVICE$ SVC$ STR:= ASSERT
   ST MODEL:SETTINGS-MODEL$ s" settings-generation" STR:= ASSERT
   ST MODEL:SETTINGS-BASE$ MODEL-PEER:BASE-URL$ STR:= ASSERT
   ST M MODEL:SETTINGS-APPLY
   ST MODEL:SETTINGS-CLOSE
   0 [: ST-APPLY ;] CODE-OF MODEL:E-STATE = ASSERT
   0 [: ST-SERVICE ;] CODE-OF MODEL:E-STATE = ASSERT
   0 [: ST-MODEL ;] CODE-OF MODEL:E-STATE = ASSERT
   0 [: ST-BASE ;] CODE-OF MODEL:E-STATE = ASSERT
   s" Read source evidence." M MODEL:SYSTEM!
   SCHEMA$ M MODEL:SCHEMA!
   CHAT
   s" model" s" settings-generation" GEN-IS
   s" base_url" MODEL-PEER:BASE-URL$ GEN-IS
   s" base-url" UNFILE
   s" " APPLIED
   s" base_url" s" https://api.openai.com/v1" GEN-IS
   s" base-url" s" ftp://x" FILE
   0 [: ST-OPEN ;]
   s" expected a service whose base-url item holds a base BASE-URL! takes, found `habu-test-settings`; file an http or https base with no trailing slash, userinfo, query or fragment in the service's base-url item, or erase the item"
   CONFIG-SAYS
   0 [: ST-APPLY ;] CODE-OF MODEL:E-STATE = ASSERT
   s" base-url" UNFILE
   s" model" UNFILE
   0 [: ST-OPEN ;] CODE-OF MODEL:E-CONFIG = ASSERT
   0 [: ST-APPLY ;] CODE-OF MODEL:E-STATE = ASSERT
   M MODEL:CLOSE ;


: SETTINGS ( -- )
   s" settings-generation" MODEL-PEER:BASE-URL$ SETTINGS!
   SETTINGS-CASES ;


\ Settings opened under an empty service are rejected before any store read.
: UNNAMED-OPEN ( n -- n ) s" " ST MODEL:SETTINGS-OPEN ;
: UNNAMED-SETTINGS ( -- )
   0 [: UNNAMED-OPEN ;]
   s" expected SETTINGS-OPEN's service, found an empty text; pass a text of 1 byte or more"
   CONFIG-SAYS ;


\ While a limit is set, a count and a compaction send and journal none, a
\ negative limit keeps the earlier one, and setting one drops a prepared request.
: MAX-OUTPUT-KINDS ( -- )
   CAPTURE
   9200 M MODEL:MAX-OUTPUT!
   0 [: NEGATIVE-MAX-OUTPUT ;] CODE-OF MODEL:E-CONFIG = ASSERT
   PURPOSE CHAT
   9200 MAX-OUTPUT-IS
   PURPOSE s" valid" PREP M MODEL:COUNT-INPUT drop
   NO-MAX-OUTPUT
   PURPOSE M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT
   9200 MAX-OUTPUT-IS
   s" max_output_tokens" CONFIG 9200 INT-IS
   PURPOSE s" valid" PREP CALLED$ ITEM M MODEL:COMPACT
   NO-MAX-OUTPUT
   0 M MODEL:MAX-OUTPUT!
   PURPOSE s" valid" PREPARE
   9200 M MODEL:MAX-OUTPUT!
   CHAT-CODE MODEL:E-STATE = ASSERT
   0 M MODEL:MAX-OUTPUT! ;


\ The window lines logged so far.
: WINDOW-LINES ( -- n ) LOG$ s"  info model: window " STR:COUNT-SUB ;

: WINDOW-CHAT ( str -- ) PREP M MODEL:CHAT TRUE-CONTENT$ STR:= ASSERT ;

: WINDOW-LOGGED ( str -- )
   {: limits:str :}
   SB-RESET s"  info model: window test-generation: limit " SB-APPEND
   limits SB-APPEND SB-LOGGED ;

\ A chat whose reply reports its window logs the window's limits at its first
\ report and when one changes; a reply that reports none logs no window line.
: RATE-WINDOWS ( -- )
   WINDOW-LINES {: before:n :}
   s" window-first" WINDOW-CHAT
   s" 30000 tokens, 500 requests" WINDOW-LOGGED
   s" window-same" WINDOW-CHAT
   WINDOW-LINES before 1+ = ASSERT
   s" window-new" WINDOW-CHAT
   s" 40000 tokens, 500 requests, 1000000 project tokens" WINDOW-LOGGED
   CHAT
   WINDOW-LINES before 2 + = ASSERT ;


\ The held lines logged so far.
: HELD-LINES ( -- n ) LOG$ s"  held for its window in " STR:COUNT-SUB ;

\ Opens call n for paced chats of 1000 tokens to test-pacing, a model whose
\ window no other case reports or throttles.
: PACED-CALL ( n -- )
   dup SETUP-CALL CALL {: c:^ :}
   s" test-pacing" c MODEL:GENERATION-MODEL!
   1000 c MODEL:MAX-OUTPUT!
   true c MODEL:PACE! ;

\ An unpaced chat on M whose reply reports the window the scenario names.
: REPORTS ( str -- )
   false M MODEL:PACE!
   WINDOW-CHAT
   true M MODEL:PACE! ;

\ What window-dry's reset gives, 6m0s.
360000 constant DRY-MS

\ The due of a send held for window-dry, asked for after t0: DRY-MS after the
\ peer's report.
: DRY-DUE ( n n -- )
   {: due:n t0:n :}
   due t0 - DRY-MS 1000000 * >= ASSERT
   due mono-ns - DRY-MS 1000000 * <= ASSERT ;

\ M's due has not come, but its window has room again: the SERVE that finds
\ it so sends it.
: M-LEAVES ( -- )
   M MODEL:SERVE drop
   M MODEL:RESEND-DUE 0= ASSERT ;

\ SB's line, so far to the model's name, for a send of 1000 tokens held until
\ window-full was reported.
: HELD-LOGGED ( -- )
   s"  held for its window in # ms, " SB-APPEND
   s" 1000 tokens, tokens 1000 of 1000, requests 499 of 500" SB-APPEND
   SB-LOGGED ;

\ How long a case leaves a held chat held, to find it in the ms answered.
50 constant KEPT-MS
: KEEP-HELD ( -- )
   mono-ns KEPT-MS 1000000 * + {: ends:n :}
   begin mono-ns ends >= until ;

\ A held chat's record and call answer the ms it was held, at least the time
\ it was kept so and at most its own, as its first send.
: HELD-RECORDED ( -- )
   s" window-dry" REPORTS
   1 PACED-CALL
   1 CALL {: c:^ :}
   0 [: TEST-RECORD ;] [: TEST-REJECT ;] c MODEL:RECORDER!
   s" assemble" c MODEL:PURPOSE!
   mono-ns {: t0:n :}
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0<> ASSERT
   KEEP-HELD
   s" window-full" REPORTS
   c MODEL:AWAIT
   s" held_ms" RECORDED JSON:>N {: held:n :}
   held KEPT-MS >= ASSERT
   held t0 mono-ns SPAN-MS <= ASSERT
   c MODEL:HELD-MS held = ASSERT
   s" resend" RECORDED 0 INT-IS
   c MODEL:CLOSE ;

\ A paced chat its window is short for is held, unsent, until the window has
\ room, here by a report of another call's, then sent with its held line; an
\ unpaced one is sent at once.
: PACED-HELD ( -- )
   HELD-LINES {: before:n :}
   1 PACED-CALL
   1 CALL {: c:^ :}
   false c MODEL:PACE!
   mono-ns {: t0:n :}
   s" window-dry" REPORTS
   MODEL-PEER:CALLS@ {: calls:n :}
   s" valid" PREP M MODEL:START
   M MODEL:RESEND-DUE t0 DRY-DUE
   M MODEL:SERVE 0= ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   s" window-full" c START-CHAT c MODEL:AWAIT
   c MODEL:CLOSE
   M-LEAVES
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ calls 2 + = ASSERT
   SB-RESET s"  info model: test-pacing" SB-APPEND HELD-LOGGED
   HELD-LINES before 1+ = ASSERT
   s" window-dry" REPORTS
   false M MODEL:PACE!
   s" valid" PREP M MODEL:START
   M MODEL:RESEND-DUE 0= ASSERT
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   HELD-LINES before 1+ = ASSERT
   true M MODEL:PACE!
   HELD-RECORDED ;

\ Whether window-empty's 1 s has passed since t0.
: REFILLED? ( n -- bool ) mono-ns swap - 1000 1000000 * >= ;

\ A window refills by itself: an AWAIT of a paced chat sends it no sooner than
\ window-empty's reset after the report.
: REFILL-AWAITED ( -- )
   mono-ns {: t0:n :}
   s" window-empty" REPORTS
   s" valid" PREP M MODEL:START
   M MODEL:AWAIT
   t0 REFILLED? ASSERT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT ;

\ Two paced chats on a window with room for one: the second is held while
\ the first's reply head has not come, and sent once the first has landed.
: PAIR-HELD ( -- )
   s" window-pair" REPORTS
   1 PACED-CALL
   1 CALL {: c:^ :}
   s" flex-gate" PREP M MODEL:START
   M MODEL:RESEND-DUE 0= ASSERT
   MODEL-PEER:AWAIT-HOLD
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0<> ASSERT
   c MODEL:SERVE 0= ASSERT
   c MODEL:RESEND-DUE 0<> ASSERT
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:SERVE drop
   c MODEL:RESEND-DUE 0= ASSERT
   c MODEL:AWAIT
   c MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:CLOSE ;

\ How many other keys report while one key's send is out.
65 constant OTHER-KEYS

\ An unpaced chat on the call to model test-key-<n>, whose reply reports a
\ window.
: OTHER-KEY ( n ^MODEL:call -- )
   {: n:n c:^ :}
   SB-RESET s" test-key-" SB-APPEND n FMT:SB-INT
   SB$ c MODEL:GENERATION-MODEL!
   s" window-first" c START-CHAT c MODEL:AWAIT
   c MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT ;

\ A window keeps its limits and its charges out while other keys report:
\ a paced chat on a window with room for one stays held behind the one out.
: WINDOWS-KEPT ( -- )
   s" window-pair" REPORTS
   1 PACED-CALL
   1 CALL {: c:^ :}
   false c MODEL:PACE!
   s" flex-gate" PREP M MODEL:START
   M MODEL:RESEND-DUE 0= ASSERT
   MODEL-PEER:AWAIT-HOLD
   OTHER-KEYS 0 ?do i c OTHER-KEY loop
   s" test-pacing" c MODEL:GENERATION-MODEL!
   true c MODEL:PACE!
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0<> ASSERT
   c MODEL:SERVE 0= ASSERT
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:SERVE drop
   c MODEL:RESEND-DUE 0= ASSERT
   c MODEL:AWAIT
   c MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:CLOSE ;

\ A paced chat's charge comes back at its reply head: while the first of two
\ chats on a window with room for one still streams, the second is sent.
: HEAD-RETURNED ( -- )
   s" window-pair" REPORTS
   1 PACED-CALL
   1 CALL {: c:^ :}
   WINDOW-LINES {: before:n :}
   s" head-gate" PREP M MODEL:START
   M MODEL:RESEND-DUE 0= ASSERT
   MODEL-PEER:AWAIT-HOLD
   [: M MODEL:SERVE drop WINDOW-LINES before > ;] TEST-WAIT:POLL
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0= ASSERT
   MODEL-PEER:LET-GO
   M MODEL:AWAIT
   M MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:AWAIT
   c MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:CLOSE ;

\ Lands paced call 3 behind call 2's gated chat, whose charge heads the
\ task's charges, and ends once the peer holds call 2's reply.
: GATED-WORK ( -- )
   500 3 CALL MODEL:MAX-OUTPUT!
   s" valid" 3 CALL START-CHAT
   s" flex-gate" 2 CALL START-CHAT
   MODEL-PEER:AWAIT-HOLD
   3 CALL MODEL:AWAIT
   3 CALL MODEL:CLOSE
   0 TASK:RETURN ;

\ A task that ends with a paced chat still started gives its charge back: a
\ chat on a window with room for one is then sent at once. Call 2 stays
\ started for good, as its task left it.
: ENDED-UNCHARGED ( -- )
   s" window-pair" REPORTS
   1 PACED-CALL 2 PACED-CALL 3 PACED-CALL
   1 CALL {: c:^ :}
   ['] GATED-WORK WORK-TASK TASK:ACTIVATE
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop FAIL ENDOF
   ;MATCH
   MODEL-PEER:LET-GO
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0= ASSERT
   c MODEL:AWAIT
   c MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   c MODEL:CLOSE ;

: AWAIT-CODE-1 ( -- n ) 0 [: drop 1 CALL MODEL:AWAIT 0 ;] CODE-OF ;

\ A paced chat held for a dry window lands E-CANCELLED at once, with no
\ record and nothing sent, when CANCELled, and on another call when stopped.
: HELD-CANCELLED ( -- )
   s" window-dry" REPORTS
   TEST-RECORDER
   1 PACED-CALL
   1 CALL {: c:^ :}
   0 [: TEST-RECORD ;] [: TEST-REJECT ;] c MODEL:RECORDER!
   RECORDS-MADE @ {: made:n :}
   MODEL-PEER:CALLS@ {: calls:n :}
   PURPOSE s" valid" PREP M MODEL:START
   M MODEL:RESEND-DUE 0<> ASSERT
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   s" assemble" c MODEL:PURPOSE!
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0<> ASSERT
   c MODEL:REQUEST-STOP
   AWAIT-CODE-1 MODEL:E-CANCELLED = ASSERT
   RECORDS-MADE @ made = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   c MODEL:CLOSE ;

\ REQUEST-LAST on a held chat lands it E-CANCELLED at its next SERVE.
: HELD-LAST ( -- )
   PURPOSE s" window-dry" REPORTS
   1 PACED-CALL
   1 CALL {: c:^ :}
   MODEL-PEER:CALLS@ {: calls:n :}
   s" assemble" c MODEL:PURPOSE!
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0<> ASSERT
   c MODEL:REQUEST-LAST
   c MODEL:SERVE ASSERT
   AWAIT-CODE-1 MODEL:E-CANCELLED = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   c MODEL:CLOSE ;

\ A held chat CANCELled after KEPT-MS lands with no record and answers the ms
\ it was held, at least that.
: CANCELLED-HOLD-MS ( -- )
   PURPOSE s" window-dry" REPORTS
   1 PACED-CALL
   1 CALL {: c:^ :}
   0 [: TEST-RECORD ;] [: TEST-REJECT ;] c MODEL:RECORDER!
   RECORDS-MADE @ {: made:n :}
   s" assemble" c MODEL:PURPOSE!
   s" valid" c START-CHAT
   c MODEL:RESEND-DUE 0<> ASSERT
   KEEP-HELD
   c MODEL:CANCEL ASSERT
   AWAIT-CODE-1 MODEL:E-CANCELLED = ASSERT
   RECORDS-MADE @ made = ASSERT
   c MODEL:HELD-MS KEPT-MS >= ASSERT
   c MODEL:CLOSE ;

\ The embedding cases run after HELD-CANCELLED installed M's recorder, so each
\ send names its PURPOSE.

\ Gives M the embedding model so named, of 3 dimensions.
: EMBED-MODEL ( str -- ) 3 UNTIMED M MODEL:EMBEDDING-MODEL! ;

\ An unpaced embedding on M whose reply reports the window the scenario names.
: EMBED-REPORTS ( str -- )
   false M MODEL:PACE!
   INPUTS PURPOSE M MODEL:EMBED
   true M MODEL:PACE! ;

\ How many x make an embedding input whose send charges a whole window of
\ 1000 tokens.
4000 constant WHOLE-U

\ Builds M's embedding of WHOLE-U bytes and starts it.
: START-WHOLE ( -- )
   PAD WHOLE-U XS
   PAD WHOLE-U >str INPUTS
   PURPOSE M MODEL:START-EMBED ;

: WHOLE-VECTOR ( -- )
   0 M MODEL:VECTOR@ WHOLE-U s>f F32:NARROW 0 0 VECTOR-IS ;

\ A paced embedding that a window with no room charges whole is held, unsent,
\ until the window has room, here by a report of another call's, then sent
\ with its held line; an AWAIT of one sends it no sooner than window-empty's
\ reset after the report.
: EMBED-HELD ( -- )
   s" test-embed-held" EMBED-MODEL
   1 SETUP-CALL
   1 CALL {: c:^ :}
   s" test-embed-held" 3 UNTIMED c MODEL:EMBEDDING-MODEL!
   HELD-LINES {: before:n :}
   mono-ns {: t0:n :}
   s" window-dry" EMBED-REPORTS
   MODEL-PEER:CALLS@ {: calls:n :}
   START-WHOLE
   M MODEL:RESEND-DUE t0 DRY-DUE
   M MODEL:SERVE 0= ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   c MODEL:INPUT-RESET s" window-full" c MODEL:INPUT+
   c MODEL:EMBED
   c MODEL:CLOSE
   M-LEAVES
   M MODEL:AWAIT
   WHOLE-VECTOR
   MODEL-PEER:CALLS@ calls 2 + = ASSERT
   SB-RESET s"  info model: test-embed-held" SB-APPEND HELD-LOGGED
   HELD-LINES before 1+ = ASSERT
   mono-ns {: t1:n :}
   s" window-empty" EMBED-REPORTS
   START-WHOLE
   M MODEL:AWAIT
   t1 REFILLED? ASSERT
   WHOLE-VECTOR ;

\ A paced embedding answered 429 with a Retry-After of 10 minutes holds the
\ next paced embedding, unsent, for those.
: EMBED-THROTTLED ( -- )
   s" test-embed-throttled" EMBED-MODEL
   s" x" INPUTS
   s" http-error" s" 600" MODEL-PEER:FAIL-AFTER
   mono-ns {: t0:n :}
   PURPOSE EMBED-CODE MODEL:E-UNAVAILABLE = ASSERT
   MODEL-PEER:CALLS@ {: calls:n :}
   PURPOSE M MODEL:START-EMBED
   M MODEL:RESEND-DUE {: due:n :}
   due t0 - 600000 1000000 * >= ASSERT
   due mono-ns - 600000 1000000 * <= ASSERT
   M MODEL:SERVE 0= ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT
   M MODEL:CANCEL ASSERT
   AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   MODEL-PEER:CALLS@ calls = ASSERT ;

\ Paced Ollama embeddings, whose replies report no window, are each sent at
\ once and log no window.
: UNREPORTED-EMBEDS ( -- )
   3 OLLAMA-DIMS drop
   WINDOW-LINES {: before:n :}
   s" one" INPUTS
   s" two" M MODEL:INPUT+
   2 0 ?do
      PURPOSE M MODEL:START-EMBED
      M MODEL:RESEND-DUE 0= ASSERT
      M MODEL:AWAIT
      0 M MODEL:VECTOR@ $3DCCCCCD $3E4CCCCD $3E99999A VECTOR-IS
   loop
   WINDOW-LINES before = ASSERT ;

: PACING ( -- )
   PACED-HELD REFILL-AWAITED PAIR-HELD WINDOWS-KEPT HEAD-RETURNED ENDED-UNCHARGED
   HELD-CANCELLED HELD-LAST
   CANCELLED-HOLD-MS
   EMBED-HELD EMBED-THROTTLED UNREPORTED-EMBEDS ;

\ One exhausted account covers independent model calls. Only the first
\ due probe can reach the peer; another refusal lengthens the shared rest,
\ while a successful probe lets the other calls proceed.
: QUOTA-ACCOUNT ( -- )
   s" quota: resolved credential shared across model and item aliases" T-LABEL
   1 SETUP-CALL 2 SETUP-CALL 3 SETUP-CALL
   KEY-SERVICE$ s" alias-model-account" KEY$ SECRET:WRITE
   KEY-SERVICE$ s" alias-model-account" 1 CALL MODEL:API-KEY!
   s" another-model" 1 CALL MODEL:GENERATION-MODEL!
   s" third-model" 2 CALL MODEL:GENERATION-MODEL!
   4000 M MODEL:RESEND-WAIT!
   4000 1 CALL MODEL:RESEND-WAIT!
   4000 2 CALL MODEL:RESEND-WAIT!
   MODEL-PEER:CALLS@ {: before:n :}
   s" error-quota" s" 3" MODEL-PEER:FAIL-AFTER
   mono-ns {: began:n :}
   s" valid" M START-CHAT SERVE-TO-REST
   M MODEL:RESEND-DUE began - 3000000000 >= ASSERT
   s" valid" 1 CALL START-CHAT  s" valid" 2 CALL START-CHAT
   1 CALL MODEL:RESEND-DUE 0<> ASSERT
   2 CALL MODEL:RESEND-DUE 0<> ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   s" quota: a held call can cancel without a send or record" T-LABEL
   RECORDS-MADE @ {: recorded:n :}
   0 [: TEST-RECORD ;] [: TEST-REJECT ;] 3 CALL MODEL:RECORDER!
   s" assemble" 3 CALL MODEL:PURPOSE!
   s" valid" 3 CALL START-CHAT
   3 CALL MODEL:CANCEL ASSERT
   [: 3 CALL MODEL:AWAIT ;] catch MODEL:E-CANCELLED = ASSERT
   RECORDS-MADE @ recorded = ASSERT
   MODEL-PEER:CALLS@ before 1+ = ASSERT
   s" quota: a different resolved credential is independent" T-LABEL
   3 CALL MODEL:CLOSE 3 SETUP-CALL
   KEY-SERVICE$ s" other-model-account" s" local-other-key" SECRET:WRITE
   KEY-SERVICE$ s" other-model-account" 3 CALL MODEL:API-KEY!
   s" valid" 3 CALL START-CHAT
   3 CALL MODEL:RESEND-DUE 0= ASSERT
   3 CALL MODEL:AWAIT 3 CALL MODEL:CLOSE
   MODEL-PEER:CALLS@ before 2 + = ASSERT
   s" quota: a waiting call resolves its credential again before dispatch" T-LABEL
   3 SETUP-CALL
   KEY-SERVICE$ s" rotating-model-account" KEY$ SECRET:WRITE
   KEY-SERVICE$ s" rotating-model-account" 3 CALL MODEL:API-KEY!
   s" valid" 3 CALL START-CHAT
   3 CALL MODEL:RESEND-DUE 0<> ASSERT
   KEY-SERVICE$ s" rotating-model-account" s" local-other-key" SECRET:WRITE
   REST-OVER drop
   3 CALL MODEL:AWAIT 3 CALL MODEL:CLOSE
   MODEL-PEER:CALLS@ before 3 + = ASSERT
   s" quota: one failed probe extends the shared rest" T-LABEL
   s" http-quota" MODEL-PEER:FAIL-NEXT
   mono-ns {: sent:n :}
   1 CALL MODEL:SERVE drop
   2 CALL MODEL:SERVE 0= ASSERT
   M MODEL:SERVE 0= ASSERT
   begin 1 CALL MODEL:RESEND-DUE 0= while
      1 CALL MODEL:SERVE 0= ASSERT SERVE-PAUSE
   repeat
   1 CALL MODEL:RESEND-DUE sent - 2000000000 >= ASSERT
   MODEL-PEER:CALLS@ before 4 + = ASSERT
   s" quota: a successful probe releases other calls" T-LABEL
   M MODEL:CANCEL ASSERT  AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   2 CALL MODEL:AWAIT
   2 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   1 CALL MODEL:AWAIT
   1 CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= ASSERT
   MODEL-PEER:CALLS@ before 6 + = ASSERT
   1 CALL MODEL:CLOSE  2 CALL MODEL:CLOSE
   0 M MODEL:RESEND-WAIT! T-LABEL-CLEAR ;

$10000 TASK:TASK QUOTA-TASK
TASK:SEMAPHORE QUOTA-START
TASK:SEMAPHORE QUOTA-READY
variable QUOTA-HELD-COUNT

: QUOTA-WORK ( n -- )
   {: i:n :}
   QUOTA-START TASK:WAIT-SEM
   s" valid" i CALL START-CHAT
   i CALL MODEL:RESEND-DUE 0<> if 1 QUOTA-HELD-COUNT atomic-add drop then
   QUOTA-READY TASK:SIGNAL-SEM
   i CALL MODEL:AWAIT
   i CALL MODEL:CONTENT$ TRUE-CONTENT$ STR:= bool>n TASK:RETURN ;

: PROBE-ONE ( -- ) 1 QUOTA-WORK ;
: PROBE-TWO ( -- ) 2 QUOTA-WORK ;

: QUOTA-JOIN ( ^n -- )
   TASK:JOIN MATCH result
      ok OF 0<> ASSERT ENDOF
      err OF drop FAIL ENDOF
   ;MATCH ;

\ A pair of independent task starters races for an expired account rest.
\ The peer holds its first reply; the other starter cannot dispatch until
\ that probe succeeds, even though its own configured item is an alias.
: QUOTA-CONCURRENT ( -- )
   s" quota: independent tasks compete for one recovery probe" T-LABEL
   1 SETUP-CALL 2 SETUP-CALL
   KEY-SERVICE$ s" alias-model-account" 1 CALL MODEL:API-KEY!
   4000 M MODEL:RESEND-WAIT!
   MODEL-PEER:CALLS@ {: before:n :}
   s" http-quota" MODEL-PEER:FAIL-NEXT
   s" valid" M START-CHAT SERVE-TO-REST
   REST-OVER drop
   M MODEL:CANCEL ASSERT AWAIT-CODE MODEL:E-CANCELLED = ASSERT
   0 QUOTA-START TASK:SEMAPHORE-INIT
   0 QUOTA-READY TASK:SEMAPHORE-INIT
   0 QUOTA-HELD-COUNT atomic!
   s" flex-gate" MODEL-PEER:FAIL-NEXT
   ['] PROBE-ONE WORK-TASK TASK:ACTIVATE
   ['] PROBE-TWO QUOTA-TASK TASK:ACTIVATE
   QUOTA-START TASK:SIGNAL-SEM  QUOTA-START TASK:SIGNAL-SEM
   QUOTA-READY TASK:WAIT-SEM  QUOTA-READY TASK:WAIT-SEM
   MODEL-PEER:AWAIT-HOLD
   MODEL-PEER:CALLS@ before 2 + = ASSERT
   s" quota: exactly one task waits while the probe is in flight" T-LABEL
   QUOTA-HELD-COUNT atomic@ 1 = ASSERT
   s" quota: the other task proceeds after the probe succeeds" T-LABEL
   MODEL-PEER:LET-GO
   WORK-TASK QUOTA-JOIN QUOTA-TASK QUOTA-JOIN
   MODEL-PEER:CALLS@ before 3 + = ASSERT
   1 CALL MODEL:CLOSE 2 CALL MODEL:CLOSE
   QUOTA-START TASK:SEMAPHORE-DESTROY QUOTA-READY TASK:SEMAPHORE-DESTROY T-LABEL-CLEAR ;


: CASES ( -- )
   SETUP
   M MODEL:CANCEL 0= ASSERT
   BASES CHAT-REQUEST IMAGE PICTURES STORE-KEY KEYLESS-CHAT KEYLESS-AWAIT
   INVALID-IMAGE CACHE-TEXT
   CACHE-SYSTEM
   INVALID-SCHEMA
   REPLIES UNCOUNTED-REPLY EMPTY-USAGE EARLY-ENDS UNREADABLE REJECTED [: CANCELLATION ;] QUIET
   EMBEDDINGS BAD-VECTORS BASE64-CASES EMBED-TOO-LARGE NO-INPUT-EMBED EMBED-RESENT INPUT-BOUNDS
   INPUT-MAX-EMBED
   DIMS-BOUNDS GENERATION-REJECTED EMBEDDING-NAMED
   STOP-BETWEEN
   M MODEL:CLOSE
   SETUP
   CHAT EMBEDDINGS PREPARED-CHAT
   [: STARTED-CALLS HELD-START ;] QUIET LANDED-START FAILED-START
   FAILED-RESENT NOTED-FAILURE NEGATIVE-SETTINGS
   SERVED-CALL STARTER-ONLY SETUP [: HALTED-STARTER ;] QUIET ARRIVED-HALTS
   SETUP HELD-SERVE MANY-CALLS SPOILED-SERVE
   STOP-ACTIVE
   M MODEL:CLOSE
   SETUP LAST-ACTIVE
   M MODEL:CLOSE
   SETUP WRITE-COUNTS REJECTED-COUNTS STOPPED-COUNTS
   M MODEL:CLOSE
   SETUP s" valid" DURATION-AT-END
   M MODEL:CLOSE
   SETUP s" parts" DURATION-AT-END
   M MODEL:CLOSE
   SETUP PUT-HALT SETUP RECORD-HALT SETUP RECORD-HALT-CLOSED
   SETUP REJECTION-PUT-HALT SETUP RECORD-FAULT-AWAITED
   SETUP RECORD-FAULT-CLOSED SETUP RECORD-FAULT-TEXT SETUP PENDING-HALT
   TAKES
   SETUP RECORDED-CALLS REPLAYED-CALLS REJECTION-PUT-FAULT CALLER-JOURNAL
   JOURNAL-PURPOSE
   RECORDED-RESEND RESTS LANDED-CANCEL KEY-RESTS
   CUT-REST HALT-AT-DUE CANCELLED-TWICE
   LOOKUP-FAULT PUT-FAULT CUT-KEY PROVIDER-KEY
   WHAT-RESTS UNRECORDED-REST RESTS-AGAIN RETRY-AFTER-REST EVENT-REST SLOW-BODY
   FIRST-REST SLOW-DOWN STOP-REST LAST-REST QUOTA-STOP KEY-STOP
   LAST-SENT-REST
   M MODEL:CLOSE
   SETUP QUOTA-ACCOUNT
   M MODEL:CLOSE
   SETUP QUOTA-CONCURRENT
   M MODEL:CLOSE
   SETUP ITEM-TURNS ITEM-ORDER ITEMS-ONLY ITEM-REJECTIONS PINNED
   M MODEL:CLOSE
   SETUP TOOLS-BODY FORM-LAST TOOLS-REJECTIONS TOOL-COMMENTARY TOOL-REPLIES OPTIONAL-REPLIES COMPACTED-REPLIES
   TOOLS-JOURNAL TOOLS-REPLAY
   SEARCH-BODY SEARCH-CLEARED SEARCH-UNSET SEARCH-RECORDED
   M MODEL:CLOSE
   SETUP COUNT-BODY COUNT-THEN-CHAT COUNT-JOURNAL COUNT-PREPARED COUNT-TOO-LARGE COUNT-RESENT COUNT-RESULT
   M MODEL:CLOSE
   SETUP COMPACT-BODY COMPACT-MARKED COMPACT-THEN-CHAT COMPACT-JOURNAL UNCOUNTED-REPLAY COMPACT-PREPARED COMPACT-TOO-LARGE COMPACT-RESENT COMPACT-RESULT COMPACT-REPLY COMPACT-WINDOWS
   M MODEL:CLOSE
   SETUP PURPOSE-EFFORTS
   M MODEL:CLOSE
   SETUP EFFORTS CACHE-KEYS CACHE-MODES MAX-OUTPUTS MAX-OUTPUT-KINDS COMPACT-ATS
   M MODEL:CLOSE
   SETUP TIERS LANDED-TIER-CANCEL TIER-REST REST-TIER TIER-HALT TIER-PUT-FAULT
   TIER-BEGIN-THROW TIER-LAST REPLAY-LAST FIRST-LAST-UNSENT
   M MODEL:CLOSE
   SETUP TIER-LOST-WAKE
   M MODEL:CLOSE
   SETUP REST-LOST-WAKE
   M MODEL:CLOSE
   SETUP START-LOST-WAKE
   M MODEL:CLOSE
   SETUP OPENAI-BASE
   M MODEL:CLOSE
   SETUP RATE-WINDOWS
   M MODEL:CLOSE
   0 PACED-CALL PACING
   M MODEL:CLOSE
   SETUP OLLAMA-CASES
   M MODEL:CLOSE
   SETUP IDENTITY-KEY IDENTITY-CLEARED IDENTITY-ORDER IDENTITY-JOURNAL
   M MODEL:CLOSE
   SETTINGS UNNAMED-SETTINGS
   OWN-TIER ;


: PEERED ( -- )
   MODEL-PEER:START
   ['] CASES [: MODEL-PEER:STOP ;] finally ;


: CAPTURED ( -- )
   LOG-PATH$ STDERR:CAPTURE
   ['] PEERED [: STDERR:;CAPTURE ;] finally ;


\ ---- a stop heard while the main thread waits on a call --------------------
\ A stop child, `-- MODE`, catches stops, sets PROCESS:STOP-FD and its hook,
\ then calls on its main thread inside CURL's loop, and TERM-TASK writes
\ `ready` once the main thread is parked on the call. `silent` waits on a
\ listener that never answers and `rest` rests on the peer's 900 s
\ Retry-After, each hook dying of SIGTERM; `chat` and `agent` rest so too,
\ their hook throwing TERM-CODE out of MODEL:CHAT or AGENT:RUN; `cancel`
\ rests so too, its hook parking until TERM-TASK CANCELs the call, so the
\ hook takes the wake CANCEL posts and returns.
-12345 constant TERM-CODE
: TERM-TEXT$ ( -- str ) s" model-test: the hook's text" ;
$10000 TASK:TASK TERM-TASK
TYPED-VARIABLE TERM-CALL ^MODEL:call  \ the call TERM-TASK watches
variable TERM-RESTS                   \ whether it waits for the call's rest
variable TERM-PARKING                 \ atomic: TERM-PARK took the signal

: TERM-DIE ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF {: sig:n :} s" model-test: signal" sig SIGNAL:DIE-OF ENDOF
      timeout OF ENDOF
   ;MATCH ;

: TERM-THROW ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF drop TERM-TEXT$ TERM-CODE REASON:THROW ENDOF
      timeout OF ENDOF
   ;MATCH ;

\ Takes the signal, then parks until a wake and returns.
: TERM-PARK ( -- )
   SIGNAL:TAKE MATCH SIGNAL:signal-result
      signal OF drop 1 TERM-PARKING atomic! TASK:WAIT ENDOF
      timeout OF ENDOF
   ;MATCH ;

: TERM-HOOK ( str -- ) {: mode:str :}
   SIGNAL:CATCH-STOPS
   mode s" chat" STR:= mode s" agent" STR:= or if
      [: TERM-THROW ;] is PROCESS:STOP
   else mode s" cancel" STR:= if
      [: TERM-PARK ;] is PROCESS:STOP
   else [: TERM-DIE ;] is PROCESS:STOP then then
   SIGNAL:FD FD>N PROCESS:STOP-FD ! ;

\ `ready` once the main thread is parked on TERM-CALL, its rest begun first
\ where TERM-RESTS asks.
: TERM-READY ( -- )
   TERM-RESTS @ if [: TERM-CALL @ MODEL:RESEND-DUE 0<> ;] TEST-WAIT:POLL then
   TEST-WAIT:MAIN-PARKS
   1 s" ready" write drop ;

: TERM-WATCH ( -- )
   TERM-READY
   0 TASK:RETURN ;

: TERM-WATCHED ( ^MODEL:call bool -- ) {: c rests:bool :}
   c TERM-CALL !  rests TERM-RESTS !
   [: TERM-WATCH ;] TERM-TASK TASK:ACTIVATE ;

\ As TERM-WATCH, then CANCELs the call once TERM-PARK is parked.
: TERM-CANCEL-WATCH ( -- )
   TERM-READY
   [: TERM-PARKING atomic@ 0<> ;] TEST-WAIT:POLL
   TEST-WAIT:MAIN-PARKS
   TERM-CALL @ MODEL:CANCEL drop
   0 TASK:RETURN ;

: TERM-JOINED ( -- )
   TERM-TASK TASK:JOIN MATCH result
      ok OF drop ENDOF
      err OF drop ENDOF
   ;MATCH ;

\ Whether the call is idle: SERVE refuses it E-STATE.
: TERM-IDLE? ( ^MODEL:call -- bool ) {: c :}
   [: c MODEL:SERVE drop ;] catch MODEL:E-STATE = ;

\ The call rests on the peer's next reply, 503 with a 900 s Retry-After.
: TERM-RESTING ( ^MODEL:call -- ) {: c :}
   60000 c MODEL:RESEND-WAIT!
   s" http-busy" s" 900" MODEL-PEER:FAIL-AFTER ;

: TERM-SILENT ( -- )
   SILENT-PORT {: fd:n port:n :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND port FMT:SB-INT
   SB$ M MODEL:BASE-URL!
   M false TERM-WATCHED
   s" valid" PREP M MODEL:CHAT drop ;

: TERM-REST ( -- )
   M TERM-RESTING
   M true TERM-WATCHED
   s" valid" PREP M MODEL:CHAT drop ;

: TERM-CHAT ( -- )
   M TERM-RESTING
   M true TERM-WATCHED
   s" valid" PREP
   [: M MODEL:CHAT drop ;] catch {: code:n :}
   code REASON:TEXT$ TERM-TEXT$ STR:= {: told:bool :}
   TERM-JOINED
   s" MODEL:CHAT throws the code of a hook that throws in its rest" T-LABEL
   code TERM-CODE T=
   s" ... with the text the hook stated" T-LABEL
   told TTRUE
   s" ... with the call idle" T-LABEL
   M TERM-IDLE? TTRUE ;

\ A hook that took CANCEL's wake leaves the rest at once, not at its due.
: TERM-CANCEL ( -- )
   M TERM-RESTING
   M TERM-CALL !  true TERM-RESTS !
   [: TERM-CANCEL-WATCH ;] TERM-TASK TASK:ACTIVATE
   s" valid" PREP
   [: M MODEL:CHAT drop ;] catch {: code:n :}
   TERM-JOINED
   s" MODEL:CHAT throws E-CANCELLED once a parked hook took CANCEL's wake"
   T-LABEL
   code MODEL:E-CANCELLED T=
   s" ... with the call idle" T-LABEL
   M TERM-IDLE? TTRUE ;

: TERM-DONE ( n str -- bool str ) drop drop true s" done" ;

\ An agent on the peer, with one tool, that the run's first reply rests.
: TERM-AGENT-MADE ( -- ^AGENT:agent )
   s" gpt-6.1-terra" s" low" 1000000 42 AGENT:OPEN {: a :}
   a AGENT:CALL {: c :}
   MODEL-PEER:BASE-URL$ c MODEL:BASE-URL!
   KEY-SERVICE$ KEY-ACCOUNT$ c MODEL:API-KEY!
   s" assemble" a AGENT:PURPOSE!
   s" Read source evidence." a AGENT:SYSTEM+
   s" valid" a AGENT:PART+
   s" done" s" Ends." SCHEMA$ [: TERM-DONE ;] AGENT-ENDING:FINISHED a AGENT:TOOL+
   c TERM-RESTING
   a ;

: TERM-AGENT ( -- )
   TERM-AGENT-MADE {: a :}
   a AGENT:CALL true TERM-WATCHED
   [: a [: drop ;] AGENT:RUN drop ;] catch {: code:n :}
   TERM-JOINED
   s" AGENT:RUN throws the code of a hook that throws in its call's rest" T-LABEL
   code TERM-CODE T=
   s" ... with the call idle" T-LABEL
   a AGENT:CALL TERM-IDLE? TTRUE
   a AGENT:CLOSE ;

: TERM-CASE ( str -- ) {: mode:str :}
   mode s" silent" STR:= if TERM-SILENT exit then
   mode s" rest" STR:= if TERM-REST exit then
   mode s" chat" STR:= if TERM-CHAT exit then
   mode s" cancel" STR:= if TERM-CANCEL exit then
   TERM-AGENT ;

: TERM-PEERED ( str -- ) {: mode:str :}
   MODEL-PEER:START
   [: SETUP mode TERM-CASE M MODEL:CLOSE ;] [: MODEL-PEER:STOP ;] finally ;

: TERM-CHILD ( str -- ) {: mode:str :}
   mode TERM-HOOK
   STORE-INSTALL
   [: mode TERM-PEERED ;] CURL:WITH-LOOP ;


\ The stop child in mode, captured, its `ready` read.
: TERM-START ( str -- ) {: mode:str :}
   PROC-ARGV-RESET
   s" --load" PROC-ARGV+  s" src/lib/net/model-test.f" PROC-ARGV+
   s" --" PROC-ARGV+  mode PROC-ARGV+
   TEST-STOP-CHILD:START ;

\ A child in mode, which dies of SIGTERM, ends of it. Its wait rests 900 s or
\ has no reply to end it, so dying of the signal within HANG-MS shows the
\ signal ended it; how fast is no claim, the host's load sets it.
: TERM-ENDS ( str str -- ) {: mode:str label:str :}
   mode TERM-START
   TEST-STOP-CHILD:SEND-ENDS {: e:PROCESS:ending :}
   label T-LABEL
   e TEST-STOP-CHILD:SIGNAL-OF SIGNAL:SIGTERM =
   dup TTRUE TEST-STOP-CHILD:SHOW
   e TEST-STOP-CHILD:END
   T-LABEL-CLEAR ;

\ A child in mode, whose hook throws or returns, passes its own checks: its
\ exit 0 is the claim, and the shutdown after them is timed by HANG-MS alone.
: TERM-THROWS ( str str -- ) {: mode:str label:str :}
   mode TERM-START
   TEST-STOP-CHILD:SEND-ENDS {: e:PROCESS:ending :}
   label T-LABEL
   e TEST-STOP-CHILD:EXIT-OF 0 = dup TTRUE TEST-STOP-CHILD:SHOW
   e TEST-STOP-CHILD:END
   T-LABEL-CLEAR ;

\ Off on Windows, where CURL's loop takes no STOP-FD and no SIGTERM is sent.
: TEST-TERM ( -- )
   HB-TARGET-WINDOWS? if exit then
   s" silent" s" a SIGTERM ends a child waiting on a reply of that signal" TERM-ENDS
   s" rest" s" a SIGTERM ends a child whose call rests of that signal" TERM-ENDS
   s" chat" s" a hook that throws in a rest leaves MODEL:CHAT, the child's checks passing" TERM-THROWS
   s" agent" s" a hook that throws in a rest leaves AGENT:RUN, the child's checks passing" TERM-THROWS
   s" cancel" s" a hook that takes a CANCEL's wake ends the rest, the child's checks passing" TERM-THROWS ;


public
: RUN ( -- )
   T-RESET
   SCRIPT-ARGC 0 > if 0 SCRIPT-ARGV$ TERM-CHILD T-REPORT exit then
   TEST-TERM
   STORE-INSTALL
   LOG-INIT
   [: CAPTURED ;] CURL:WITH-LOOP
   LOG$ KEY$ STR:CONTAINS? 0= ASSERT
   LOG-B BUF:DISPOSE
   s" model-test: " type T-CASES FMT:.INT s"  checks" type cr
   T-REPORT ;
;using
;package

MODEL-TEST:RUN
