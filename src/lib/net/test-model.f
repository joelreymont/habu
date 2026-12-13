\ test-model.f - a model server's replies for tests, never a production one:
\ each public word answers one request on Habu's HTTP server as OpenAI's API
\ does. COMPLETED!, WRITTEN!, INCOMPLETE!, REFUSAL! and OUTPUT! answer a
\ POST /responses as it streams it, an event stream of response resp_1's
\ created and in_progress events and then the terminal event carrying the
\ reply; WRITTEN-OUTPUT! and LONG-OUTPUT! answer as OUTPUT! does with other
\ usage; CUT! sends those two events alone. COMPLETED+, WRITTEN+,
\ INCOMPLETE+, REFUSAL+, OUTPUT+, WRITTEN-OUTPUT+, LONG-OUTPUT+ and CUT+
\ append the stream each sends to a vector, for a server other than Habu's. Each terminal reply carries
\ fixed usage, input 11 tokens (4 cached), output 6 (2 reasoning), total 17,
\ so a test may assert them; WRITTEN!'s and WRITTEN-OUTPUT!'s add 3 tokens
\ written to the cache, 1 kept for 30 minutes and 2 for 12 hours, and
\ LONG-OUTPUT!'s input is 300000 tokens in place of 11. RATE-LIMIT! adds a rate-limit
\ meter's headers to a reply before one of them sends it. EMBEDDINGS! answers
\ a POST /embeddings with one JSON object of each input's vector and 11
\ prompt tokens.
\ The host routes the request to its own handler and calls them there.
\ STORAGE CLASS. TASK-LOCAL: a reply body and its writer, whose vector a task's
\ first reply makes and its end releases, the main thread's kept by the
\ process; a body stays there, as HTTP:BODY! borrows it, until the task's
\ next reply. A stream a + word appends, a rate-limit header's name, and an
\ embeddings reply's binary32 bytes and their base64, are made on the heap and
\ released on return or throw.
\ https://platform.openai.com/docs/api-reference/responses-streaming

require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/task.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/net/http.f
require src/lib/net/http-request.f
require src/lib/net/http-arena.f
require src/lib/net/http-response.f
require src/lib/json/write.f
require src/lib/base64.f
require src/lib/float32.f
require src/lib/float32-buffer.f

package TEST-MODEL
private

TASK:+USER REPLY-CELL nullable<VEC:vector<u8>>
TASK:+USER WRITER JSON:writer

: TASK-END ( -- )
   REPLY-CELL @ MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   NULLABLE:NONE REPLY-CELL ! ;

\ The task's reply vector, made at its first use. The main thread has no
\ end to release at.
: REPLY ( -- ^VEC:vector<u8> )
   REPLY-CELL @ MATCH nullable
      none OF
         TASK:SELF-N 0<> if ['] TASK-END TASK:SELF TASK:AT-EXIT then
         HEAP:ALLOCATOR 0 [type] u8 VEC:NEW dup NULLABLE:SOME REPLY-CELL !
      ENDOF
      some OF ENDOF
   ;MATCH ;

: REPLY$ ( -- str ) REPLY VEC:BYTES ;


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


: PENDING ( ^JSON:writer str -- ^JSON:writer )
   {: status:str :}
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q," JSON:WRITE-RAW
   s" status" status JSON:WRITE-FIELD-S
   S\" ,\qoutput\q:[]}" JSON:WRITE-RAW ;


\ A reply object's members through its first output item, a reasoning item.
: REPLY-HEAD ( ^JSON:writer str -- ^JSON:writer )
   {: status:str :}
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q," JSON:WRITE-RAW
   s" status" status JSON:WRITE-FIELD-S
   S\" ,\qoutput\q:[{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]}" JSON:WRITE-RAW ;


: USAGE-OPEN ( ^JSON:writer -- ^JSON:writer )
   S\" ,\qusage\q:{\qinput_tokens\q:11,\qinput_tokens_details\q:{\qcached_tokens\q:4" JSON:WRITE-RAW ;


: USAGE-CLOSE ( ^JSON:writer -- ^JSON:writer )
   S\" },\qoutput_tokens\q:6,\qoutput_tokens_details\q:{\qreasoning_tokens\q:2},\qtotal_tokens\q:17}" JSON:WRITE-RAW ;


: LONG-USAGE ( ^JSON:writer -- ^JSON:writer )
   S\" ,\qusage\q:{\qinput_tokens\q:300000,\qinput_tokens_details\q:{\qcached_tokens\q:4" JSON:WRITE-RAW
   S\" },\qoutput_tokens\q:6,\qoutput_tokens_details\q:{\qreasoning_tokens\q:2},\qtotal_tokens\q:300006}" JSON:WRITE-RAW ;


: USAGE ( ^JSON:writer -- ^JSON:writer ) USAGE-OPEN USAGE-CLOSE ;


: WRITTEN-USAGE ( ^JSON:writer -- ^JSON:writer )
   USAGE-OPEN
   S\" ,\qcache_write_tokens\q:3,\qcache_write_tokens_details\q:{\qttl_30m_tokens\q:1,\qttl_12h_tokens\q:2}" JSON:WRITE-RAW
   USAGE-CLOSE ;


\ A reply's message item, up to its one content part.
: MESSAGE-OPEN ( ^JSON:writer -- ^JSON:writer )
   S\" ,{\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qrole\q:\qassistant\q,\qcontent\q:[{" JSON:WRITE-RAW ;


\ A reply's message item from its one content part, and the members after
\ the output up to the usage.
: MESSAGE-CLOSE ( ^JSON:writer -- ^JSON:writer )
   S\" }]}],\qincomplete_details\q:null,\qerror\q:null" JSON:WRITE-RAW ;


\ A completed reply up to its usage, its message holding the text.
: TEXT-REPLY ( ^JSON:writer str -- ^JSON:writer )
   {: text:str :}
   s" completed" REPLY-HEAD MESSAGE-OPEN
   S\" \qtype\q:\qoutput_text\q," JSON:WRITE-RAW
   s" text" text JSON:WRITE-FIELD-S
   S\" ,\qannotations\q:[]" JSON:WRITE-RAW
   MESSAGE-CLOSE ;


: COMPLETED-REPLY ( ^JSON:writer str -- ^JSON:writer )
   TEXT-REPLY USAGE s" }" JSON:WRITE-RAW ;


: WRITTEN-REPLY ( ^JSON:writer str -- ^JSON:writer )
   TEXT-REPLY WRITTEN-USAGE s" }" JSON:WRITE-RAW ;


: INCOMPLETE-REPLY ( ^JSON:writer str -- ^JSON:writer )
   {: reason:str :}
   s" incomplete" REPLY-HEAD
   S\" ],\qincomplete_details\q:{" JSON:WRITE-RAW
   s" reason" reason JSON:WRITE-FIELD-S
   S\" },\qerror\q:null" JSON:WRITE-RAW USAGE
   s" }" JSON:WRITE-RAW ;


: REFUSAL-REPLY ( ^JSON:writer str -- ^JSON:writer )
   {: text:str :}
   s" completed" REPLY-HEAD MESSAGE-OPEN
   S\" \qtype\q:\qrefusal\q," JSON:WRITE-RAW
   s" refusal" text JSON:WRITE-FIELD-S
   MESSAGE-CLOSE USAGE s" }" JSON:WRITE-RAW ;


\ A completed reply whose output is the JSON array, up to its usage.
: OUTPUT-HEAD ( ^JSON:writer str -- ^JSON:writer )
   {: items:str :}
   S\" {\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qcompleted\q,\qoutput\q:" JSON:WRITE-RAW
   items JSON:WRITE-RAW
   S\" ,\qincomplete_details\q:null,\qerror\q:null" JSON:WRITE-RAW ;


: OUTPUT-REPLY ( ^JSON:writer str -- ^JSON:writer )
   OUTPUT-HEAD USAGE s" }" JSON:WRITE-RAW ;


: WRITTEN-OUTPUT-REPLY ( ^JSON:writer str -- ^JSON:writer )
   OUTPUT-HEAD WRITTEN-USAGE s" }" JSON:WRITE-RAW ;


: LONG-OUTPUT-REPLY ( ^JSON:writer str -- ^JSON:writer )
   OUTPUT-HEAD LONG-USAGE s" }" JSON:WRITE-RAW ;


\ Empties the vector and writes into it the events before the terminal one.
: OPENED ( ^VEC:vector<u8> -- ^JSON:writer )
   WRITER swap JSON:OPEN
   s" response.created" 0 RESPONSE-OPEN s" queued" PENDING EVENT-CLOSE
   s" response.in_progress" 1 RESPONSE-OPEN s" in_progress" PENDING EVENT-CLOSE ;


\ Appends to the vector what the quotation writes into an empty one.
: APPENDED ( ^VEC:vector<u8> [ ^VEC:vector<u8> -- ] -- )
   {: dest:^ write :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v write execute  v VEC:BYTES dest VEC:APPEND ;]
   [: v VEC:DELETE ;] finally ;


\ Appends the stream whose terminal event, of the type, carries the reply the
\ quotation writes with the text.
: STREAMED+ ( str [ ^JSON:writer str -- ^JSON:writer ] str ^VEC:vector<u8> -- )
   {: text:str body type:str dest:^ :}
   dest [: OPENED type 2 RESPONSE-OPEN text body execute EVENT-CLOSE JSON:CLOSE ;]
   APPENDED ;


\ Answers with the bytes the quotation appends to an empty vector.
: SENT ( HTTP:response [ ^VEC:vector<u8> -- ] -- )
   {: answer:HTTP:response write :}
   REPLY 0 VEC:RESIZE  REPLY write execute
   answer s" Content-Type" s" text/event-stream" HTTP:HEADER!
   answer REPLY$ HTTP:BODY! ;


\ The header x-ratelimit-<part>-<meter> with the value.
: METER-HEADER! ( HTTP:response str str str -- )
   {: answer:HTTP:response part:str meter:str value:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}
   [:
      s" x-ratelimit-" v VEC:APPEND part v VEC:APPEND
      s" -" v VEC:APPEND meter v VEC:APPEND
      answer v VEC:BYTES value HTTP:HEADER!
   ;] [: v VEC:DELETE ;] finally ;


: NUMBERS ( ^JSON:writer n -- ^JSON:writer )
   {: dims:n :}
   s" [1" JSON:WRITE-RAW
   dims 1 ?do s" ,0" JSON:WRITE-RAW loop
   s" ]" JSON:WRITE-RAW ;


\ The vector as little-endian binary32, in base64, appended to text.
: PACKED+ ( n ^VEC:vector<u8> -- )
   {: dims:n text:^ :}
   HEAP:ALLOCATOR dims 4 * [type] u8 VEC:NEW-N {: raw:^ :}
   [: 1 s>f F32:NARROW raw VEC:BYTES STR:DATA F32-BUF:STORE
      raw VEC:BYTES text BASE64:ENCODE+ ;]
   [: raw VEC:DELETE ;] finally ;


\ Each of n inputs' item, its embedding as the quotation writes it.
: DATA ( ^JSON:writer n [ ^JSON:writer -- ^JSON:writer ] -- ^JSON:writer )
   {: count:n vector :}
   S\" \qdata\q:[" JSON:WRITE-RAW
   count 0 ?do
      i 0 > if JSON:WRITE-COMMA then
      S\" {\qobject\q:\qembedding\q,\qindex\q:" JSON:WRITE-RAW i JSON:WRITE-U
      S\" ,\qembedding\q:" JSON:WRITE-RAW vector execute
      s" }" JSON:WRITE-RAW
   loop
   s" ]" JSON:WRITE-RAW ;


: MODEL-FIELD ( ^JSON:writer str -- ^JSON:writer )
   {: name:str :}
   s" model" name JSON:WRITE-FIELD-S ;


: EMBEDDINGS-REPLY ( HTTP:response JSON:value n [ ^JSON:writer -- ^JSON:writer ] -- )
   {: answer:HTTP:response body count:n vector :}
   WRITER REPLY JSON:OPEN
   S\" {\qobject\q:\qlist\q," JSON:WRITE-RAW
   count vector DATA JSON:WRITE-COMMA
   body s" model" JSON:GET [: MODEL-FIELD ;] JSON:WITH-STRING
   S\" ,\qusage\q:{\qprompt_tokens\q:11,\qtotal_tokens\q:11}}" JSON:WRITE-RAW
   JSON:CLOSE
   answer s" Content-Type" s" application/json" HTTP:HEADER!
   answer REPLY$ HTTP:BODY! ;


: PACKED-REPLY ( HTTP:response JSON:value n n -- )
   {: answer:HTTP:response body count:n dims:n :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   [: dims text PACKED+
      answer body count [: text VEC:BYTES JSON:WRITE-STRING ;]
      EMBEDDINGS-REPLY ;]
   [: text VEC:DELETE ;] finally ;


\ One input for a string, else one per element of the array.
: INPUTS ( JSON:value -- n )
   {: input :}
   input JSON:STRING? if 1 exit then
   0 input [: drop 1+ ;] JSON:EACH ;


: BASE64? ( JSON:value -- bool )
   s" encoding_format" JSON:FIND MATCH option
      none OF false ENDOF
      some OF s" base64" JSON:STRING= ENDOF
   ;MATCH ;

public

\ Appends a stream ending in a completed reply whose message holds the text.
: COMPLETED+ ( str ^VEC:vector<u8> -- )
   {: text:str dest:^ :}
   text [: COMPLETED-REPLY ;] s" response.completed" dest STREAMED+ ;


\ Appends a stream ending in a completed reply whose message holds the text,
\ as COMPLETED+ appends it, whose usage adds cache writes.
: WRITTEN+ ( str ^VEC:vector<u8> -- )
   {: text:str dest:^ :}
   text [: WRITTEN-REPLY ;] s" response.completed" dest STREAMED+ ;


\ Appends a stream ending in an incomplete reply with the reason.
: INCOMPLETE+ ( str ^VEC:vector<u8> -- )
   {: reason:str dest:^ :}
   reason [: INCOMPLETE-REPLY ;] s" response.incomplete" dest STREAMED+ ;


\ Appends a stream cut before its reply: it ends cleanly with no terminal event.
: CUT+ ( ^VEC:vector<u8> -- )
   [: OPENED JSON:CLOSE ;] APPENDED ;


\ Appends a stream ending in a completed reply whose message part is a
\ refusal with the text.
: REFUSAL+ ( str ^VEC:vector<u8> -- )
   {: text:str dest:^ :}
   text [: REFUSAL-REPLY ;] s" response.completed" dest STREAMED+ ;


\ Appends a stream ending in a completed reply whose output is exactly the
\ JSON array.
: OUTPUT+ ( str ^VEC:vector<u8> -- )
   {: items:str dest:^ :}
   items [: OUTPUT-REPLY ;] s" response.completed" dest STREAMED+ ;


\ Appends OUTPUT+'s stream, whose usage adds cache writes.
: WRITTEN-OUTPUT+ ( str ^VEC:vector<u8> -- )
   {: items:str dest:^ :}
   items [: WRITTEN-OUTPUT-REPLY ;] s" response.completed" dest STREAMED+ ;


\ Appends OUTPUT+'s stream, whose usage counts 300000 input tokens.
: LONG-OUTPUT+ ( str ^VEC:vector<u8> -- )
   {: items:str dest:^ :}
   items [: LONG-OUTPUT-REPLY ;] s" response.completed" dest STREAMED+ ;


: COMPLETED! ( HTTP:response str -- )
   {: text:str :} [: text swap COMPLETED+ ;] SENT ;


: WRITTEN! ( HTTP:response str -- )
   {: text:str :} [: text swap WRITTEN+ ;] SENT ;


: INCOMPLETE! ( HTTP:response str -- )
   {: reason:str :} [: reason swap INCOMPLETE+ ;] SENT ;


: CUT! ( HTTP:response -- )
   [: CUT+ ;] SENT ;


: REFUSAL! ( HTTP:response str -- )
   {: text:str :} [: text swap REFUSAL+ ;] SENT ;


: OUTPUT! ( HTTP:response str -- )
   {: items:str :} [: items swap OUTPUT+ ;] SENT ;


: WRITTEN-OUTPUT! ( HTTP:response str -- )
   {: items:str :} [: items swap WRITTEN-OUTPUT+ ;] SENT ;


: LONG-OUTPUT! ( HTTP:response str -- )
   {: items:str :} [: items swap LONG-OUTPUT+ ;] SENT ;


\ A count of the request's input tokens, the reply OpenAI gives at
\ /responses/input_tokens: one JSON object, no event stream and no usage.
: INPUT-TOKENS! ( HTTP:response n -- )
   {: answer:HTTP:response tokens:n :}
   WRITER REPLY JSON:OPEN
   S\" {\qobject\q:\qresponse.input_tokens\q,\qinput_tokens\q:" JSON:WRITE-RAW
   tokens JSON:WRITE-U s" }" JSON:WRITE-RAW
   JSON:CLOSE
   answer s" Content-Type" s" application/json" HTTP:HEADER!
   answer REPLY$ HTTP:BODY! ;


\ A compaction of the request's input, the reply OpenAI gives at
\ /responses/compact: one JSON object, no event stream, whose output is
\ exactly the JSON array and whose usage is the terminal replies' own.
: COMPACTION! ( HTTP:response str -- )
   {: answer:HTTP:response items:str :}
   WRITER REPLY JSON:OPEN
   S\" {\qid\q:\qcmp_1\q,\qobject\q:\qresponse.compaction\q,\qcreated_at\q:0,\qoutput\q:" JSON:WRITE-RAW
   items JSON:WRITE-RAW USAGE s" }" JSON:WRITE-RAW
   JSON:CLOSE
   answer s" Content-Type" s" application/json" HTTP:HEADER!
   answer REPLY$ HTTP:BODY! ;


\ The request's embeddings: per input one vector of n dimensions, n 1 or
\ more, 1 then zeros, base64 when its encoding_format asks for it, else numbers.
: EMBEDDINGS! ( HTTP:response HTTP:request n -- )
   {: answer:HTTP:response asked:HTTP:request dims:n :}
   asked HTTP:BODY$ JSON:PARSE {: body :}
   body s" input" JSON:GET INPUTS {: count:n :}
   body BASE64? if answer body count dims PACKED-REPLY exit then
   answer body count [: dims NUMBERS ;] EMBEDDINGS-REPLY ;


\ Adds the headers x-ratelimit-limit-, -remaining- and -reset- with the meter's
\ name, such as requests or tokens, holding the limit, the remaining and the
\ reset texts as OpenAI writes them, such as 500, 499 and 120ms.
: RATE-LIMIT! ( HTTP:response str str str str -- )
   {: answer:HTTP:response meter:str limit:str left:str reset:str :}
   answer s" limit" meter limit METER-HEADER!
   answer s" remaining" meter left METER-HEADER!
   answer s" reset" meter reset METER-HEADER! ;

;package
