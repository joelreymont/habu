\ test-model-test.f - MODEL's calls against a loopback HTTP server whose
\ routes answer through TEST-MODEL: a completed reply gives its text, and
\ COMPLETED+ appends to a vector the body COMPLETED! answers;
\ JSON escapes included; an incomplete one MODEL:E-INCOMPLETE with its reason;
\ a stream cut before its reply MODEL:E-TRANSPORT; a refusal MODEL:E-REFUSED;
\ a tool reply answers its output array whole; a
\ count answers the input tokens the server counted; a compaction's usage
\ reaches the call; an embeddings reply answers each input's vector, in
\ numbers to a request that names no encoding and in base64 to one that asks
\ for it, as MODEL:EMBED reads it; a completed reply with cache writes
\ gives the same text and counts and records its cache writes;
\ a halt in the recorder leaves the call free to close, which runs it again.
\ Every key item reads as one key from a store the test binds with
\ SECRET:STORE!, so none reaches the desktop store.
\ Run: bin/hb --load src/lib/net/test-model-test.f

require src/lib/net/http-router.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/span.f
require src/lib/fmt.f
require src/lib/aio.f
require src/lib/secret.f
require src/lib/task.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/net/model.f
require src/lib/net/test-model.f
require src/lib/adt/result.f
require src/lib/json.f
require src/lib/json/value.f

package TEST-MODEL-TEST
private

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late

TYPED-VARIABLE CFG HTTP:config

: SERVER-CONFIG ( -- ^HTTP:config )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG ;

1 TYPED-BUFFER CALL MODEL:call
: M ( -- ^MODEL:call ) 0 CALL ;

$10000 TASK:TASK WORK-TASK
TASK:SEMAPHORE IN-REC
TASK:SEMAPHORE GO

: KEY$ ( -- str ) s" test-model-key" ;
: TEXT$ ( -- str ) S\" {\qanswer\q:\qsay \\\qhi\\\q\q}" ;
: REASON$ ( -- str ) s" max_output_tokens" ;

: SCHEMA$ ( -- str )
   S\" {\qtype\q:\qobject\q,\qproperties\q:{\qanswer\q:{\qtype\q:\qstring\q}},\qrequired\q:[\qanswer\q]}" ;
: TOOLS$ ( -- str )
   S\" [{\qtype\q:\qfunction\q,\qname\q:\qlookup\q,\qparameters\q:{\qtype\q:\qobject\q,\qproperties\q:{}}}]" ;
: TOOL-OUTPUT$ ( -- str )
   S\" [{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]},{\qtype\q:\qfunction_call\q,\qid\q:\qfc_1\q,\qcall_id\q:\qcall_1\q,\qname\q:\qlookup\q,\qarguments\q:\q{}\q,\qstatus\q:\qcompleted\q}]" ;


: WINDOW$ ( -- str )
   S\" [{\qtype\q:\qmessage\q,\qrole\q:\quser\q,\qcontent\q:[{\qtype\q:\qinput_text\q,\qtext\q:\qkept\q}]},{\qtype\q:\qcompaction\q,\qid\q:\qcmp_item\q,\qencrypted_content\q:\qsealed\q}]" ;


\ Every item holds KEY$.
: STORE-READ ( str str ^VEC:vector<u8> -- bool )
   {: dest:^ :}
   drop drop
   KEY$ dest VEC:APPEND
   true ;


: STORE-WRITE ( str str str -- )
   drop drop drop SECRET:E-CONFIG throw ;


: STORE-ERASE ( str str -- bool )
   drop drop SECRET:E-CONFIG throw ;


: ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" POST" s" /completed/responses" [: nip TEXT$ TEST-MODEL:COMPLETED! ;] HTTP:ROUTE
   s" POST" s" /written/responses" [: nip TEXT$ TEST-MODEL:WRITTEN! ;] HTTP:ROUTE
   s" POST" s" /incomplete/responses" [: nip REASON$ TEST-MODEL:INCOMPLETE! ;] HTTP:ROUTE
   s" POST" s" /cut/responses" [: nip TEST-MODEL:CUT! ;] HTTP:ROUTE
   s" POST" s" /refusal/responses" [: nip s" cannot comply" TEST-MODEL:REFUSAL! ;] HTTP:ROUTE
   s" POST" s" /tools/responses" [: nip TOOL-OUTPUT$ TEST-MODEL:OUTPUT! ;] HTTP:ROUTE
   s" POST" s" /count/responses/input_tokens" [: nip 11 TEST-MODEL:INPUT-TOKENS! ;] HTTP:ROUTE
   s" POST" s" /compact/responses/compact" [: nip WINDOW$ TEST-MODEL:COMPACTION! ;] HTTP:ROUTE
   s" POST" s" /embeddings" [: swap 3 TEST-MODEL:EMBEDDINGS! ;] HTTP:ROUTE ;


: AT ( str -- )
   {: path:str :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U path SB-APPEND
   SB$ M MODEL:BASE-URL!
   M MODEL:PARTS-RESET
   s" Reply." M MODEL:TEXT+ ;


: SETUP ( -- )
   M MODEL:OPEN
   s" test-generation" M MODEL:GENERATION-MODEL!
   s" test-model" s" key" M MODEL:API-KEY!
   s" Reply in JSON." M MODEL:SYSTEM!
   SCHEMA$ M MODEL:SCHEMA! ;


: COMPLETED ( -- )
   s" a completed reply gives its text" T-LABEL
   s" /completed" AT
   M MODEL:CHAT TEXT$ T$=
   s" a completed reply's usage reaches the call" T-LABEL
   M MODEL:INPUT-TOKENS 11 T=
   M MODEL:CACHED-TOKENS 4 T= ;


: INCOMPLETE ( -- )
   s" an incomplete reply is E-INCOMPLETE with its reason" T-LABEL
   s" /incomplete" AT
   [: M MODEL:CHAT drop ;] MODEL:E-INCOMPLETE TTHROWSQ
   M MODEL:INCOMPLETE-REASON$ REASON$ T$= ;


: CUT ( -- )
   s" a stream cut before its reply is E-TRANSPORT" T-LABEL
   s" /cut" AT
   [: M MODEL:CHAT drop ;] MODEL:E-TRANSPORT TTHROWSQ ;


: REFUSAL ( -- )
   s" a refusal is E-REFUSED" T-LABEL
   s" /refusal" AT
   [: M MODEL:CHAT drop ;] MODEL:E-REFUSED TTHROWSQ ;


: TOOLS ( -- )
   s" a tool reply answers its output array whole" T-LABEL
   TOOLS$ M MODEL:TOOLS!
   s" /tools" AT
   M MODEL:CHAT STR:LEN 0 T=
   M MODEL:OUTPUT$ TOOL-OUTPUT$ T$=
   SCHEMA$ M MODEL:SCHEMA! ;


\ The call is a schema call, as SETUP and TOOLS leave it.
: COUNTED ( -- )
   s" a count answers the input tokens the server counted" T-LABEL
   s" /count" AT
   M MODEL:COUNT-INPUT 11 T= ;


\ A one-part schema call, as COUNTED leaves it.
: COMPACTED ( -- )
   s" a compaction's usage reaches the call" T-LABEL
   s" /compact" AT
   M MODEL:COMPACT
   M MODEL:INPUT-TOKENS 11 T= ;


\ 1, 0, 0 as little-endian binary32.
: UNIT$ ( -- str ) S\" \x00\x00\x80\x3F\x00\x00\x00\x00\x00\x00\x00\x00" ;


: EMBEDDED ( -- )
   s" an embedding call answers each input's vector" T-LABEL
   s" " AT
   s" test-embedding" 3 60000 M MODEL:EMBEDDING-MODEL!
   M MODEL:INPUT-RESET
   s" one" M MODEL:INPUT+
   s" two" M MODEL:INPUT+
   M MODEL:EMBED
   0 M MODEL:VECTOR@ UNIT$ T$=
   1 M MODEL:VECTOR@ UNIT$ T$= ;


\ A setter's failure throws: the case cannot make its request on that handle.
: OK ( CURL:status -- )
   MATCH CURL:status
      ok OF ENDOF
      failed OF drop CURL:E-STATE throw ENDOF
   ;MATCH ;


: NUMBERS-BODY$ ( -- str )
   S\" {\qmodel\q:\qtest-embedding\q,\qinput\q:[\qone\q,\qtwo\q]}" ;


\ The status of a POST of the body to the path, the reply's body appended to v.
: POSTED ( str str ^VEC:vector<u8> -- n )
   {: path:str body:str v:^ :}
   CURL:INIT MATCH CURL:init-result
      ready OF ENDOF
      failed OF drop CURL:EMPTY-HANDLE ENDOF
   ;MATCH {: h:CURL:handle :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U
   path SB-APPEND
   h SB$ CURL:URL! OK
   h s" Content-Type: application/json" CURL:HEADER+ OK
   h body CURL:BODY! OK
   h $1000 >LEN v CURL:PERFORM MATCH CURL:fetch-result
      response OF drop CURL:HTTP-STATUS>N ENDOF
      truncated OF drop drop -1 ENDOF
      failed OF drop -2 ENDOF
   ;MATCH
   h CURL:CLEANUP ;


\ The text of the value the pointer names in the reply, empty for none.
: AT$ ( str str -- str )
   {: reply:str ptr:str :}
   reply JSON:PARSE ptr JSON:AT MATCH option
      none OF s" " ENDOF
      some OF JSON:TEXT$ ENDOF
   ;MATCH ;


: NUMBERED-IN ( ^VEC:vector<u8> -- )
   {: v:^ :}
   s" /embeddings" NUMBERS-BODY$ v POSTED {: status:n :}
   status 200 T=
   status 200 <> if exit then
   v VEC:BYTES s" /data/1/index" AT$ s" 1" T$=
   v VEC:BYTES s" /data/1/embedding" AT$ s" [1,0,0]" T$= ;


: NUMBERED ( -- )
   s" a request naming no encoding answers numbers" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v NUMBERED-IN ;] [: v VEC:DELETE ;] finally ;


: PACKED-BODY$ ( -- str )
   S\" {\qmodel\q:\qtest-embedding\q,\qencoding_format\q:\qbase64\q,\qinput\q:\qone\q}" ;


: PACKED-IN ( ^VEC:vector<u8> -- )
   {: v:^ :}
   s" /embeddings" PACKED-BODY$ v POSTED {: status:n :}
   status 200 T=
   status 200 <> if exit then
   v VEC:BYTES s" /data/0/embedding" AT$ S\" \qAACAPwAAAAAAAAAA\q" T$=
   v VEC:BYTES s" /data/1" AT$ s" " T$= ;


: PACKED ( -- )
   s" a string input asking for base64 answers one base64 vector" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v PACKED-IN ;] [: v VEC:DELETE ;] finally ;


\ Each vector starts with the same bytes, so the comparison shows an append.
: APPENDED-IN ( ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: sent:^ made:^ :}
   s" head" sent VEC:APPEND  s" head" made VEC:APPEND
   s" /completed/responses" s" {}" sent POSTED 200 T=
   TEXT$ made TEST-MODEL:COMPLETED+
   sent VEC:BYTES made VEC:BYTES T$= ;


: APPENDED ( -- )
   s" COMPLETED+ appends the body COMPLETED! answers" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: sent:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: made:^ :}
   [: sent made APPENDED-IN ;] [: sent VEC:DELETE  made VEC:DELETE ;] finally ;


\ The vector the recorder copies the call's record into.
TYPED-VARIABLE KEPT ^VEC:vector<u8>


: KEEP ( n str -- n )
   {: ctx:n rec:str :}
   rec KEPT @ VEC:APPEND
   1 ;


: WRITTEN-IN ( ^VEC:vector<u8> -- )
   {: v:^ :}
   v KEPT !
   s" /written" AT
   0 [: KEEP ;] [: 2drop ;] M MODEL:RECORDER!
   s" probe" M MODEL:PURPOSE!
   M MODEL:CHAT TEXT$ T$=
   M MODEL:INPUT-TOKENS 11 T=
   M MODEL:CACHED-TOKENS 4 T=
   M MODEL:OUTPUT-TOKENS 6 T=
   M MODEL:REASONING-TOKENS 2 T=
   v VEC:BYTES s" /cache_write_tokens" AT$ s" 3" T$=
   v VEC:BYTES s" /cache_write_30m_tokens" AT$ s" 1" T$=
   v VEC:BYTES s" /cache_write_12h_tokens" AT$ s" 2" T$= ;


\ The recorder stays installed, so HALTED, which installs its own, follows.
: WRITTEN ( -- )
   s" a reply with cache writes records them" T-LABEL
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   [: v WRITTEN-IN ;] [: v VEC:DELETE ;] finally ;


variable RECORDS   \ the recorder's runs begun


\ The first run waits where the halt cuts it; CLOSE's run again of the cut
\ recorder returns at once.
: RECORD ( n str -- n )
   drop drop
   1 RECORDS +!
   RECORDS @ 1 = if
      IN-REC TASK:SIGNAL-SEM
      GO TASK:WAIT-SEM
      TASK:PAUSE
   then
   7 ;


: WORK ( -- )
   [: M MODEL:CHAT drop ;] catch
   {: code:n :}
   IN-REC TASK:SIGNAL-SEM
   code 0<> if code throw then
   0 TASK:RETURN ;


: HALTED ( -- )
   s" a halt in the recorder leaves the call free to close, which runs it again" T-LABEL
   s" /completed" AT
   0 [: RECORD ;] [: 2drop ;] M MODEL:RECORDER!
   s" probe" M MODEL:PURPOSE!
   0 IN-REC TASK:SEMAPHORE-INIT
   0 GO TASK:SEMAPHORE-INIT
   0 RECORDS !
   ['] WORK WORK-TASK TASK:ACTIVATE
   IN-REC TASK:WAIT-SEM
   WORK-TASK TASK:HALT
   GO TASK:SIGNAL-SEM
   WORK-TASK TASK:JOIN MATCH result
      ok OF drop T-FAIL ENDOF
      err OF E-TASK-NO-RESULT T= ENDOF
   ;MATCH
   [: M MODEL:CLOSE ;] catch 0 T=
   RECORDS @ 2 T=
   [: M MODEL:CLOSE ;] MODEL:E-STATE TTHROWSQ
   IN-REC TASK:SEMAPHORE-DESTROY
   GO TASK:SEMAPHORE-DESTROY ;


: CASES ( -- )
   [: STORE-READ ;] [: STORE-WRITE ;] [: STORE-ERASE ;] SECRET:STORE!
   [: ROUTES
      SERVER-CONFIG HTTP:START
      SETUP
      COMPLETED INCOMPLETE CUT REFUSAL TOOLS COUNTED COMPACTED
      NUMBERED PACKED APPENDED EMBEDDED WRITTEN HALTED
      HTTP:STOP ;] CURL:WITH-LOOP ;

T-RESET
CASES
T-REPORT

;package
