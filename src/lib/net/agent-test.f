\ agent-test.f - AGENT's runs against a loopback HTTP server whose routes
\ answer each request of a run, in turn, through TEST-MODEL's replies: a
\ run whose first turn calls a tool, whose body sees the context and the
\ arguments, and whose second calls a finishing tool, each request sending
\ the one before it whole, the system text first and the run's text after
\ it; its report lines, tokens and spend, cache writes in each, from the
\ replies' fixed usage; each tool answer ending with a line of the run's
\ spend against its limit; an unknown tool answered with the tools' names, the
\ run going on; a spend at its limit ending the run limited; a halting
\ tool's text as the ending's reason; a turn past the long-context line
\ charged at the long-context rates; a failed call's tokens charged before
\ it throws; TOOL+'s texts copied; every request asking the provider to
\ compact past the long-context line less a tool text's bound; a reply that
\ compacted said on its turn's line, the next request sending the system
\ text, the run's text, then the compaction item and what follows it, and
\ the turn after only appending; a tool's text past the bound sent as its
\ head and its tail, cut on UTF-8 boundaries, with a note of the bytes cut
\ between them; RUN answering each run's outcome; TRANSCRIPT!'s word given
\ a run's calls, answers and ending in order, the last answer of a run its
\ limit ends and the call of a tool that throws among them; a halt
\ of the run's task while its call rests leaving CLOSE nothing to throw, and
\ one while its journal put waits leaving CLOSE to throw the fault of that
\ put run again;
\ a lead and its worker on two models at two efforts, their lines, entries,
\ tokens and spend told apart, the entries of both handed the lead's
\ context; a worker that stops, its reason the lead's
\ answer, and a second call that succeeds; arguments setup refuses; a limit
\ the worker reaches, and one the lead's own turn reaches, ending the lead
\ with no further request; a worker's failed call charged to the lead and
\ the worker freed; a reply the provider cut asked again unchanged, in a
\ lead and in its worker, its turn charged and its line naming the reason,
\ and cuts ending a run at its limit; any other incomplete reply throwing;
\ commentary beside a call sent back with it, in its place; every request
\ leaving the call to the model; a message that calls no tool sent back with
\ an item asking for a call, charged, its line and entry saying so, once
\ before a call and twice in a row, and messages ending a run at its limit;
\ OPEN's and WORKER+'s rejections; and DIGEST$, the SHA-256 of the system
\ text then the tools as sent, the same for two agents alike, changed by the
\ system text, a tool's description or its schema, never by PART+; and
\ TURNING and SETTLING as spec/AgentTable.tla and spec/AgentCloseTable.tla
\ hold them.
\ Every key item reads as one key from a store the test binds with
\ SECRET:STORE!, so none reaches the desktop store.
\ Run: bin/hb --load src/lib/net/agent-test.f

require src/lib/net/http-router.f
require src/lib/net/http-arena.f
require src/lib/net/http-request.f
require src/lib/net/http-response.f
require src/lib/test/assert.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/secret.f
require src/lib/task.f
require src/lib/time.f
require src/lib/adt/result.f
require src/lib/test/wait.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/net/model.f
require src/lib/net/test-model.f
require src/lib/net/agent.f
require src/lib/test-fsm.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/string-option.f
require src/lib/utf8-scalar.f
require src/lib/reason.f

package AGENT-TEST
EXPORT MODEL:RECEIPT
EXPORT MODEL:RECEIPT-QUOTA-WAITING
EXPORT MODEL-CALL:GATE
private

$7F000001 constant LOOPBACK
$7FFFFFFF constant IDLE-MS          \ 24 days: no request comes late
42 constant CTX
1000000 constant LIMIT              \ micro-dollars: a dollar

TYPED-VARIABLE CFG HTTP:config

: SERVER-CONFIG ( -- ^HTTP:config )
   LOOPBACK CFG HTTP-CONFIG:ADDRESS !
   0 CFG HTTP-CONFIG:PORT !
   IDLE-MS >MS CFG HTTP-CONFIG:IDLE !
   CFG ;

: KEY$ ( -- str ) s" agent-test-key" ;

\ The budget and direct-stop fixtures use their own accounts.
: STORE-READ ( str str ^VEC:vector<u8> -- bool )
   {: service:str name:str dest:^ :}
   name s" quota-budget" STR:= if s" agent-test-budget-key" else
      name s" quota-stop" STR:= if s" agent-test-stop-key" else KEY$ then
   then dest VEC:APPEND true ;

: STORE-WRITE ( str str str -- )
   drop drop drop SECRET:E-CONFIG throw ;

: STORE-ERASE ( str str -- bool )
   drop drop SECRET:E-CONFIG throw ;


\ ---- what the server saw and the run reported ----

variable STEP                       \ the requests of this run answered
TYPED-VARIABLE FIRST-SENT ^VEC:vector<u8>   \ the run's first request body
TYPED-VARIABLE SECOND-SENT ^VEC:vector<u8>  \ and its second,
TYPED-VARIABLE THIRD-SENT ^VEC:vector<u8>   \ third
TYPED-VARIABLE FOURTH-SENT ^VEC:vector<u8>  \ and fourth
TYPED-VARIABLE LINES ^VEC:vector<u8>        \ the report's lines, each ended
variable SEEN-CTX                   \ the context LOOK's body got
TYPED-VARIABLE SEEN-ARGS ^VEC:vector<u8>    \ and its arguments
TYPED-VARIABLE ABOUT ^VEC:vector<u8>        \ look's description, overwritten
TYPED-VARIABLE SPILT ^VEC:vector<u8>        \ the text spill answers
TYPED-VARIABLE ENTRIES ^VEC:vector<u8>      \ the transcript's, each ended
variable OTHER-CTX                  \ entries handed a context not CTX
TYPED-VARIABLE DIGESTS ^VEC:vector<u8>      \ DIGEST$'s answers, end to end
TYPED-VARIABLE GOT ^VEC:vector<u8>          \ a request's string, decoded

: BYTES-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: EMPTIED ( ^VEC:vector<u8> -- ) 0 VEC:RESIZE ;

: FRESH ( -- )
   0 STEP !  -1 SEEN-CTX !  0 OTHER-CTX !
   FIRST-SENT @ EMPTIED  SECOND-SENT @ EMPTIED
   THIRD-SENT @ EMPTIED  FOURTH-SENT @ EMPTIED
   LINES @ EMPTIED  SEEN-ARGS @ EMPTIED  ENTRIES @ EMPTIED ;

: REPORT ( str -- ) LINES @ VEC:APPEND  s\" \n" LINES @ VEC:APPEND ;

: ENTER ( n str -- )
   {: ctx:n s:str :}
   ctx CTX <> if 1 OTHER-CTX +! then
   s ENTRIES @ VEC:APPEND  s\" \n" ENTRIES @ VEC:APPEND ;

\ The request's body kept by its place in the run.
: SEEN ( HTTP:request -- ) {: q:HTTP:request :}
   STEP @ 0= if q HTTP:BODY$ FIRST-SENT @ VEC:APPEND then
   STEP @ 1 = if q HTTP:BODY$ SECOND-SENT @ VEC:APPEND then
   STEP @ 2 = if q HTTP:BODY$ THIRD-SENT @ VEC:APPEND then
   STEP @ 3 = if q HTTP:BODY$ FOURTH-SENT @ VEC:APPEND then
   1 STEP +! ;


\ ---- replies ----

\ One call of the named tool, with the arguments, appended.
: CALL+ ( str str ^VEC:vector<u8> -- ) {: name:str args:str v:^ :}
   S\" {\qtype\q:\qfunction_call\q,\qid\q:\qfc_1\q,\qcall_id\q:\qcall_" v VEC:APPEND
   name v VEC:APPEND S\" \q,\qname\q:\q" v VEC:APPEND name v VEC:APPEND
   S\" \q,\qarguments\q:" v VEC:APPEND args v VEC:APPEND
   S\" ,\qstatus\q:\qcompleted\q}" v VEC:APPEND ;

\ A reply's output: a reasoning item and one call of the named tool, with
\ the arguments.
: CALLED ( str str ^VEC:vector<u8> -- str ) {: name:str args:str v:^ :}
   v EMPTIED
   S\" [{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]}," v VEC:APPEND
   name args v CALL+  s" ]" v VEC:APPEND
   v VEC:BYTES ;

: COMPACTION$ ( -- str )
   S\" {\qtype\q:\qcompaction\q,\qid\q:\qcmp_1\q,\qencrypted_content\q:\qenc\q}" ;

\ A reply's output that compacted: a compaction item, then one call of the
\ named tool, with the arguments.
: COMPACTED ( str str ^VEC:vector<u8> -- str ) {: name:str args:str v:^ :}
   v EMPTIED
   s" [" v VEC:APPEND  COMPACTION$ v VEC:APPEND  s" ," v VEC:APPEND
   name args v CALL+  s" ]" v VEC:APPEND
   v VEC:BYTES ;

: COMMENTARY$ ( -- str )
   S\" {\qtype\q:\qmessage\q,\qid\q:\qmsg_1\q,\qstatus\q:\qcompleted\q,\qrole\q:\qassistant\q,\qphase\q:\qcommentary\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\qLooking.\q,\qannotations\q:[]}]}" ;

\ A reply's output of commentary, then one call of the named tool, with the
\ arguments.
: SPOKEN ( str str ^VEC:vector<u8> -- str ) {: name:str args:str v:^ :}
   v EMPTIED
   s" [" v VEC:APPEND  COMMENTARY$ v VEC:APPEND  s" ," v VEC:APPEND
   name args v CALL+  s" ]" v VEC:APPEND
   v VEC:BYTES ;

: ANSWER$ ( -- str )
   S\" {\qtype\q:\qmessage\q,\qid\q:\qmsg_2\q,\qstatus\q:\qcompleted\q,\qrole\q:\qassistant\q,\qphase\q:\qfinal_answer\q,\qcontent\q:[{\qtype\q:\qoutput_text\q,\qtext\q:\qNot done.\q,\qannotations\q:[]}]}" ;

TYPED-VARIABLE OUT ^VEC:vector<u8>

\ A reply's output of one answer message and no call.
: ANSWER-ONLY$ ( -- str )
   OUT @ EMPTIED
   s" [" OUT @ VEC:APPEND  ANSWER$ OUT @ VEC:APPEND  s" ]" OUT @ VEC:APPEND
   OUT @ VEC:BYTES ;

: LOOK-ARGS$ ( -- str ) S\" \q{\\\qq\\\q:\\\qx\\\q}\q" ;
: NO-ARGS$ ( -- str ) S\" \q{}\q" ;

: LOOK-CALL$ ( -- str ) s" look" LOOK-ARGS$ OUT @ CALLED ;
: DONE-CALL$ ( -- str ) s" done" NO-ARGS$ OUT @ CALLED ;
: STOP-CALL$ ( -- str ) s" stop" NO-ARGS$ OUT @ CALLED ;
: NOSUCH-CALL$ ( -- str ) s" nosuch" NO-ARGS$ OUT @ CALLED ;
: BRIEF-CALL$ ( -- str ) s" brief" LOOK-ARGS$ OUT @ CALLED ;
: COMPACTED-LOOK$ ( -- str ) s" look" LOOK-ARGS$ OUT @ COMPACTED ;
: SPOKEN-LOOK$ ( -- str ) s" look" LOOK-ARGS$ OUT @ SPOKEN ;
: SPILL-CALL$ ( -- str ) s" spill" NO-ARGS$ OUT @ CALLED ;

\ look, then done with cache writes.
: TWO ( HTTP:request HTTP:response -- ) {: q:HTTP:request r:HTTP:response :}
   STEP @ {: k:n :}  q SEEN
   k 0= if r LOOK-CALL$ TEST-MODEL:OUTPUT! exit then
   r DONE-CALL$ TEST-MODEL:WRITTEN-OUTPUT! ;

\ a tool no agent has, then done.
: ASTRAY ( HTTP:request HTTP:response -- ) {: q:HTTP:request r:HTTP:response :}
   STEP @ {: k:n :}  q SEEN
   k 0= if r NOSUCH-CALL$ TEST-MODEL:OUTPUT! exit then
   r DONE-CALL$ TEST-MODEL:OUTPUT! ;

\ spill, then done.
: SPILLS ( HTTP:request HTTP:response -- ) {: q:HTTP:request r:HTTP:response :}
   STEP @ {: k:n :}  q SEEN
   k 0= if r SPILL-CALL$ TEST-MODEL:OUTPUT! exit then
   r DONE-CALL$ TEST-MODEL:OUTPUT! ;

: LOOKS ( HTTP:request HTTP:response -- ) swap SEEN LOOK-CALL$ TEST-MODEL:OUTPUT! ;
: STOPS ( HTTP:request HTTP:response -- ) swap SEEN STOP-CALL$ TEST-MODEL:OUTPUT! ;
: LONG ( HTTP:request HTTP:response -- ) swap SEEN DONE-CALL$ TEST-MODEL:LONG-OUTPUT! ;
: FAILS ( HTTP:request HTTP:response -- )
   swap SEEN s" max_output_tokens" TEST-MODEL:INCOMPLETE! ;
\ A stream cut before its reply, which a call rests on under RESEND-WAIT!
\ for at least the minute its Retry-After asks, so HALTED's halt, sent once
\ the rest is seen, comes while it rests.
: CUTS ( HTTP:request HTTP:response -- )
   swap SEEN  dup s" Retry-After" s" 60" HTTP:HEADER!  TEST-MODEL:CUT! ;

: QUOTA-REFUSED ( HTTP:response -- ) {: r :}
   r 429 HTTP:STATUS!
   r s\" {\qerror\q:{\qmessage\q:\qquota spent\q,\qcode\q:\qinsufficient_quota\q}}" HTTP:BODY! ;

: QUOTA-RECOVERY ( HTTP:request HTTP:response -- ) {: q r :}
   STEP @ {: k:n :} q SEEN
   k 0= k 2 = or if r QUOTA-REFUSED exit then
   k 1 = if r LOOK-CALL$ TEST-MODEL:OUTPUT! exit then
   r DONE-CALL$ TEST-MODEL:WRITTEN-OUTPUT! ;

: QUOTA-ALWAYS ( HTTP:request HTTP:response -- )
   swap SEEN dup s" Retry-After" s" 5" HTTP:HEADER! QUOTA-REFUSED ;

: QUOTA-BILLED ( HTTP:request HTTP:response -- ) {: q:HTTP:request r:HTTP:response :}
   q SEEN
   r s" Content-Type" s" text/event-stream" HTTP:HEADER!
   r S\" event: response.created\ndata: {\qtype\q:\qresponse.created\q,\qsequence_number\q:0,\qresponse\q:{\qid\q:\qresp_1\q,\qstatus\q:\qqueued\q,\qoutput\q:[]}}\n\nevent: response.failed\ndata: {\qtype\q:\qresponse.failed\q,\qsequence_number\q:1,\qresponse\q:{\qid\q:\qresp_1\q,\qstatus\q:\qfailed\q,\qoutput\q:[],\qerror\q:{\qcode\q:\qinsufficient_quota\q,\qmessage\q:\qquota spent\q},\qusage\q:{\qinput_tokens\q:11,\qinput_tokens_details\q:{\qcached_tokens\q:4},\qoutput_tokens\q:6,\qoutput_tokens_details\q:{\qreasoning_tokens\q:2},\qtotal_tokens\q:17}}}\n\n" HTTP:BODY! ;

\ The reply of a run's request k when the script's k-th letter is b for
\ brief, l for look, m for look after commentary, a for an answer message
\ and no call, d for done, s for stop,
\ f for a reply out of output tokens, x for a filtered one and c for one cut
\ at its messages.
: SCRIPTED ( HTTP:request HTTP:response str -- )
   {: q:HTTP:request r:HTTP:response script:str :}
   STEP @ {: k:n :}  q SEEN
   script STR:DATA k + c@ {: c:n :}
   c [char] b = if r BRIEF-CALL$ TEST-MODEL:OUTPUT! then
   c [char] l = if r LOOK-CALL$ TEST-MODEL:OUTPUT! then
   c [char] m = if r SPOKEN-LOOK$ TEST-MODEL:OUTPUT! then
   c [char] a = if r ANSWER-ONLY$ TEST-MODEL:OUTPUT! then
   c [char] d = if r DONE-CALL$ TEST-MODEL:OUTPUT! then
   c [char] s = if r STOP-CALL$ TEST-MODEL:OUTPUT! then
   c [char] f = if r s" max_output_tokens" TEST-MODEL:INCOMPLETE! then
   c [char] x = if r s" content_filter" TEST-MODEL:INCOMPLETE! then
   c [char] c = if r s" max_messages" TEST-MODEL:INCOMPLETE! then ;

\ look, look in a reply that compacted, look, then done.
: SQUEEZES ( HTTP:request HTTP:response -- ) {: q:HTTP:request r:HTTP:response :}
   STEP @ {: k:n :}  q SEEN
   k 1 = if r COMPACTED-LOOK$ TEST-MODEL:OUTPUT! exit then
   k 3 = if r DONE-CALL$ TEST-MODEL:OUTPUT! exit then
   r LOOK-CALL$ TEST-MODEL:OUTPUT! ;

: FREE-CUT$ ( -- str )
   S\" event: response.incomplete\ndata: {\qtype\q:\qresponse.incomplete\q,\qsequence_number\q:0,\qresponse\q:{\qid\q:\qresp_1\q,\qobject\q:\qresponse\q,\qstatus\q:\qincomplete\q,\qoutput\q:[],\qincomplete_details\q:{\qreason\q:\qmax_messages\q},\qerror\q:null,\qusage\q:null}}\n\n" ;

\ A cut reply with no usage, then done.
: FREE-CUT ( HTTP:request HTTP:response -- ) {: q:HTTP:request r:HTTP:response :}
   q SEEN
   STEP @ 1 > if r DONE-CALL$ TEST-MODEL:OUTPUT! exit then
   r s" Content-Type" s" text/event-stream" HTTP:HEADER!
   r FREE-CUT$ HTTP:BODY! ;

: ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" POST" s" /free/responses" [: FREE-CUT ;] HTTP:ROUTE
   s" POST" s" /two/responses" [: TWO ;] HTTP:ROUTE
   s" POST" s" /astray/responses" [: ASTRAY ;] HTTP:ROUTE
   s" POST" s" /looks/responses" [: LOOKS ;] HTTP:ROUTE
   s" POST" s" /stops/responses" [: STOPS ;] HTTP:ROUTE
   s" POST" s" /long/responses" [: LONG ;] HTTP:ROUTE
   s" POST" s" /fails/responses" [: FAILS ;] HTTP:ROUTE
   s" POST" s" /cuts/responses" [: CUTS ;] HTTP:ROUTE
   s" POST" s" /squeezes/responses" [: SQUEEZES ;] HTTP:ROUTE
   s" POST" s" /spills/responses" [: SPILLS ;] HTTP:ROUTE
   s" POST" s" /tiers/responses" [: s" bldd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /again/responses" [: s" bsbdd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /unfit/responses" [: s" bd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /broke/responses" [: s" bldd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /breaks/responses" [: s" bf" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /cut/responses" [: s" lcd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /cut-tiers/responses" [: s" cbcdd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /speaks/responses" [: s" md" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /tells/responses" [: s" ald" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /tells-twice/responses" [: s" aad" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /tells-on/responses" [: s" aaaa" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /filtered/responses" [: s" xd" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /cut-on/responses" [: s" cccc" SCRIPTED ;] HTTP:ROUTE
   s" POST" s" /quota-recovery/responses" [: QUOTA-RECOVERY ;] HTTP:ROUTE
   s" POST" s" /quota-always/responses" [: QUOTA-ALWAYS ;] HTTP:ROUTE
   s" POST" s" /quota-billed/responses" [: QUOTA-BILLED ;] HTTP:ROUTE ;


\ ---- the agent ----

: LOOK ( n str -- bool str )
   SEEN-ARGS @ VEC:APPEND  SEEN-CTX !
   true s" seen x" ;

: DONE ( n str -- bool str ) drop drop true s" built" ;
: STOP ( n str -- bool str ) drop drop true s" no account here" ;
: SPILL ( n str -- bool str ) drop drop true SPILT @ VEC:BYTES ;

: SCHEMA$ ( -- str )
   S\" {\qtype\q:\qobject\q,\qproperties\q:{},\qadditionalProperties\q:false}" ;

: SYSTEM$ ( -- str ) s" You build fetchers." ;
: PART$ ( -- str ) s" Platform name: Example" ;

\ look's description from a vector that is overwritten once TOOL+ has it.
: LOOK+ ( ^AGENT:agent -- ) {: a :}
   ABOUT @ EMPTIED  s" Looks." ABOUT @ VEC:APPEND
   s" look" ABOUT @ VEC:BYTES SCHEMA$ [: LOOK ;] AGENT-ENDING:MORE a AGENT:TOOL+
   ABOUT @ EMPTIED  s" Gone.." ABOUT @ VEC:APPEND ;

: TOOLED ( ^AGENT:agent -- ) {: a :}
   a LOOK+
   s" done" s" Ends." SCHEMA$ [: DONE ;] AGENT-ENDING:FINISHED a AGENT:TOOL+
   s" stop" s" Halts." SCHEMA$ [: STOP ;] AGENT-ENDING:HALTED a AGENT:TOOL+ ;

\ The agent's calls sent to the path on the server, and its texts and tools.
: FITTED ( str ^AGENT:agent -- ) {: path:str a :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U path SB-APPEND
   SB$ a AGENT:CALL MODEL:BASE-URL!
   s" agent-test" s" key" a AGENT:CALL MODEL:API-KEY!
   s" agent test" a AGENT:PURPOSE!
   SYSTEM$ a AGENT:SYSTEM+  PART$ a AGENT:PART+
   a TOOLED ;

\ An agent on gpt-6.1-terra whose calls go to the path on the server.
: MADE ( str n -- ^AGENT:agent ) {: path:str limit:n :}
   s" gpt-6.1-terra" s" low" limit CTX AGENT:OPEN {: a :}
   path a FITTED
   a ;

\ The outcome's place in AGENT:outcome, for T=.
: OUTCOME# ( AGENT:outcome -- n )
   MATCH AGENT:outcome
      done OF 0 ENDOF
      stopped OF 1 ENDOF
      limited OF 2 ENDOF
   ;MATCH ;

\ RUN answered the outcome wanted.
: ANSWERED ( AGENT:outcome AGENT:outcome -- ) {: got want :}
   s" RUN answers how the run ended" T-LABEL
   got OUTCOME# want OUTCOME# T= ;

\ The run of an agent on the path, its report kept in LINES, its outcome
\ the one wanted.
: RAN ( str n AGENT:outcome [ ^AGENT:agent -- ] -- )
   {: path:str limit:n want check :}
   FRESH
   path limit MADE {: a :}
   [: a [: REPORT ;] AGENT:RUN want ANSWERED  a check execute ;]
   [: a AGENT:CLOSE ;] finally ;


\ ---- cases ----

\ The text of the value the pointer names in the JSON text, empty for none.
: AT$ ( str str -- str ) {: text:str ptr:str :}
   text JSON:PARSE ptr JSON:AT MATCH option
      none OF s" " ENDOF
      some OF JSON:TEXT$ ENDOF
   ;MATCH ;

: INPUT$ ( ^VEC:vector<u8> -- str ) VEC:BYTES s" /input" AT$ ;

\ The one request's input array, open, starts the other's.
: APPENDED? ( ^VEC:vector<u8> ^VEC:vector<u8> -- bool ) {: v:^ w:^ :}
   v INPUT$ {: one:str :}
   one STR:LEN 0= if false exit then
   w INPUT$ one 0 one STR:LEN 1- STR:SLICE STR:STARTS-WITH? ;

\ The compaction the request asks for: past the long-context line, 272000
\ tokens, less a tool text's bound, 32000.
: CONTEXT$ ( -- str )
   S\" [{\qtype\q:\qcompaction\q,\qcompact_threshold\q:240000}]" ;

: ASKS-COMPACTION ( ^VEC:vector<u8> -- )
   VEC:BYTES s" /context_management" AT$ CONTEXT$ T$= ;

: TWO-LINES$ ( -- str )
   S\" turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2 done: 11 input, 4 cached, 3 cache-write, 6 output tokens, $0.000077 spent\ndone after 2 turns: 22 input, 8 cached, 3 cache-write, 12 output tokens, $0.000077 spent\n" ;

\ 7 input, 4 cached and 6 output tokens at terra's rates, then 4 input, 4
\ cached, 1 written for 30 minutes, 2 for 12 hours and 6 output: pico-dollars.
37200000 40450000 + constant TWO-SPEND

: TWO-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" the tool's body sees the context and the arguments" T-LABEL
   SEEN-CTX @ CTX T=
   SEEN-ARGS @ VEC:BYTES S\" {\qq\q:\qx\q}" T$=
   s" TOOL+ copies its texts" T-LABEL
   FIRST-SENT @ VEC:BYTES s" /tools/0/description" AT$ S\" \qLooks.\q" T$=
   s" the second request sends the first's input whole" T-LABEL
   FIRST-SENT @ SECOND-SENT @ APPENDED? TTRUE
   s" the system text goes first and the run's text after it" T-LABEL
   FIRST-SENT @ VEC:BYTES s" /input/0/content/0/text" AT$
   S\" \qYou build fetchers.\q" T$=
   FIRST-SENT @ VEC:BYTES s" /input/1/content/0/text" AT$
   S\" \qPlatform name: Example\q" T$=
   s" the report lines follow the usage, cache writes included" T-LABEL
   LINES @ VEC:BYTES TWO-LINES$ T$=
   s" the tokens and spend count every class, cache writes included" T-LABEL
   a AGENT:TURNS 2 T=  a AGENT:INPUT-TOKENS 22 T=
   a AGENT:CACHED-TOKENS 8 T=  a AGENT:OUTPUT-TOKENS 12 T=
   a AGENT:CACHE-WRITE-TOKENS 3 T=  a AGENT:SPEND TWO-SPEND T=
   s" a run that never compacted names no compacting turn" T-LABEL
   a AGENT:COMPACTED-TURN 0 T= ;

: TWICE ( -- ) s" /two" LIMIT AGENT-OUTCOME:DONE [: TWO-CHECKED ;] RAN ;

: ASTRAY-OUTPUT$ ( -- str )
   S\" \qno tool is named nosuch; the tools are look done stop\\nspent $0.000037 of $1.000000\q" ;

: ASTRAY-LINES$ ( -- str )
   S\" turn 1 nosuch: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\ndone after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent\n" ;

: ASTRAY-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" an unknown tool is answered and the run goes on" T-LABEL
   a AGENT:TURNS 2 T=
   SECOND-SENT @ VEC:BYTES s" /input/4/output" AT$ ASTRAY-OUTPUT$ T$=
   LINES @ VEC:BYTES ASTRAY-LINES$ T$= ;

: ASTRAYED ( -- )
   s" /astray" LIMIT AGENT-OUTCOME:DONE [: ASTRAY-CHECKED ;] RAN ;

: LIMIT-LINES$ ( -- str )
   S\" turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nlimited after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent of the $0.000001 limit\n" ;

: LIMIT-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a spend at the limit ends the run limited" T-LABEL
   a AGENT:TURNS 1 T=
   LINES @ VEC:BYTES LIMIT-LINES$ T$= ;

: LIMITED ( -- ) s" /looks" 1 AGENT-OUTCOME:LIMITED [: LIMIT-CHECKED ;] RAN ;

: STOP-LINES$ ( -- str )
   S\" turn 1 stop: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nstopped after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent; the reason: no account here\n" ;

: STOP-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a halting tool's text is the ending's reason" T-LABEL
   a AGENT:TURNS 1 T=
   LINES @ VEC:BYTES STOP-LINES$ T$= ;

: STOPPED ( -- )
   s" /stops" LIMIT AGENT-OUTCOME:STOPPED [: STOP-CHECKED ;] RAN ;

\ 299996 input, 4 cached and 6 output tokens at terra's long-context rates,
\ in pico-dollars.
299996 2000000 * 4 100000 * + 6 7500000 * + constant LONG-SPEND

: LONG-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a turn past the long-context line is charged at its rates" T-LABEL
   a AGENT:INPUT-TOKENS 300000 T=
   a AGENT:SPEND LONG-SPEND T= ;

: LENGTHY ( -- ) s" /long" LIMIT AGENT-OUTCOME:DONE [: LONG-CHECKED ;] RAN ;

: FAILED ( -- )
   s" a call that fails throws and its tokens are charged" T-LABEL
   FRESH  s" /fails" LIMIT MADE {: a :}
   [: [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-INCOMPLETE TTHROWSQ
      a AGENT:TURNS 1 T=  a AGENT:INPUT-TOKENS 11 T=
      a AGENT:SPEND 37200000 T= ;]
   [: a AGENT:CLOSE ;] finally ;

: SQUEEZE-LINES$ ( -- str )
   S\" turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2 look, compacted: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nturn 3 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000111 spent\nturn 4 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000148 spent\ndone after 4 turns: 44 input, 16 cached, 0 cache-write, 24 output tokens, $0.000148 spent\n" ;

: THIRD$ ( str -- str ) THIRD-SENT @ VEC:BYTES swap AT$ ;

: SQUEEZE-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" every request asks the provider to compact past the line" T-LABEL
   FIRST-SENT @ ASKS-COMPACTION  SECOND-SENT @ ASKS-COMPACTION
   THIRD-SENT @ ASKS-COMPACTION  FOURTH-SENT @ ASKS-COMPACTION
   s" a turn whose reply compacted says so on its line" T-LABEL
   LINES @ VEC:BYTES SQUEEZE-LINES$ T$=
   a AGENT:TURNS 4 T=
   s" the agent names the turn whose reply compacted" T-LABEL
   a AGENT:COMPACTED-TURN 2 T=
   s" the next request sends the system and run texts, then the window from the compaction" T-LABEL
   s" /input/0/content/0/text" THIRD$ S\" \qYou build fetchers.\q" T$=
   s" /input/1/content/0/text" THIRD$ S\" \qPlatform name: Example\q" T$=
   s" /input/2" THIRD$ COMPACTION$ T$=
   s" /input/3/type" THIRD$ S\" \qfunction_call\q" T$=
   s" /input/3/name" THIRD$ S\" \qlook\q" T$=
   s" /input/4/output" THIRD$ S\" \qseen x\\nspent $0.000074 of $1.000000\q" T$=
   s" /input/5" THIRD$ s" " T$=
   s" a turn after the compaction only appends" T-LABEL
   THIRD-SENT @ FOURTH-SENT @ APPENDED? TTRUE ;

: SQUEEZED ( -- )
   s" /squeezes" LIMIT AGENT-OUTCOME:DONE [: SQUEEZE-CHECKED ;] RAN ;

\ A text past the bound, 32000 bytes, that opens and closes with markers.
\ Half of the bound less the note's 200 bytes is 15900: a three-byte
\ character spans the head's cut, byte 15900, and another the tail's
\ start, 15900 bytes from the end, 24100.
40000 constant SPILT-LEN

: FILLED ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   begin v VEC:COUNT n < while s" a" v VEC:APPEND repeat ;

: SPILT-MADE ( -- ) SPILT @ {: v:^ :}
   v EMPTIED  s" <head>" v VEC:APPEND
   15899 v FILLED  s" €" v VEC:APPEND
   24099 v FILLED  s" €" v VEC:APPEND
   SPILT-LEN 6 - v FILLED  s" <tail>" v VEC:APPEND ;

\ The string at the pointer in the request's JSON text, decoded.
: STRING-AT ( ^VEC:vector<u8> str -- str ) {: q:^ ptr:str :}
   GOT @ EMPTIED
   q VEC:BYTES JSON:PARSE ptr JSON:AT MATCH option
      none OF ENDOF
      some OF GOT @ JSON:APPEND-STRING ENDOF
   ;MATCH
   GOT @ VEC:BYTES ;

\ The head ends before the first character, at 15899, and the tail starts
\ after the second, at 24102: 8203 bytes cut.
: SPILL-CHECKED ( -- )
   SECOND-SENT @ s" /input/4/output" STRING-AT {: t:str :}
   s" a long tool text keeps its head and its tail, the spend line after it" T-LABEL
   t s" <head>" STR:STARTS-WITH? TTRUE
   t s\" <tail>\nspent $0.000037 of $1.000000" STR:ENDS-WITH? TTRUE
   s" the note between them says how many bytes were cut" T-LABEL
   t s\" \n[8203 bytes cut here]\n" STR:CONTAINS? TTRUE
   s" the cut text is UTF-8 and within the bound" T-LABEL
   t UTF8:VALID? TTRUE
   t STR:LEN s\" \nspent $0.000037 of $1.000000" STR:LEN - 32000 <= TTRUE ;

: SPILLED ( -- )
   FRESH  SPILT-MADE  s" /spills" LIMIT MADE {: a :}
   s" spill" s" Spills." SCHEMA$ [: SPILL ;] AGENT-ENDING:MORE a AGENT:TOOL+
   [: a [: REPORT ;] AGENT:RUN AGENT-OUTCOME:DONE ANSWERED SPILL-CHECKED ;]
   [: a AGENT:CLOSE ;] finally ;

: SPEAK-CHECKED ( ^AGENT:agent -- ) drop
   s" commentary beside a call goes back unchanged, before the call" T-LABEL
   SECOND-SENT @ VEC:BYTES s" /input/2" AT$ COMMENTARY$ T$=
   SECOND-SENT @ VEC:BYTES s" /input/3/name" AT$ S\" \qlook\q" T$=
   SECOND-SENT @ VEC:BYTES s" /input/4/output" AT$
   S\" \qseen x\\nspent $0.000037 of $1.000000\q" T$= ;

: SPOKE ( -- ) s" /speaks" LIMIT AGENT-OUTCOME:DONE [: SPEAK-CHECKED ;] RAN ;


\ ---- the transcript ----

\ An agent whose transcript goes to ENTRIES, with a spill tool of the body.
: NOTED ( str n [ n str -- bool str ] -- ^AGENT:agent )
   {: path:str limit:n body :}
   FRESH  path limit MADE {: a :}
   s" spill" s" Spills." SCHEMA$ body AGENT-ENDING:MORE a AGENT:TOOL+
   [: ENTER ;] a AGENT:TRANSCRIPT!
   a ;

: QUOTES ( n str -- bool str ) drop drop true s\" said \qx\q\nnext" ;
: THROWS ( n str -- bool str ) drop drop SECRET:E-CONFIG throw ;

: WHOLE$ ( -- str )
   S\" {\qturn\q:1,\qtool\q:\qspill\q,\qarguments\q:\q{}\q}\n{\qturn\q:1,\qanswer\q:\qsaid \\\qx\\\q\\nnext\\nspent $0.000037 of $1.000000\q}\n{\qturn\q:2,\qtool\q:\qdone\q,\qarguments\q:\q{}\q}\n{\qturn\q:2,\qanswer\q:\qbuilt\\nspent $0.000074 of $1.000000\q}\n{\qended\q:\qdone after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent\q}\n" ;

: WHOLE ( -- )
   s" /spills" LIMIT [: QUOTES ;] NOTED {: a :}
   [: a [: REPORT ;] AGENT:RUN AGENT-OUTCOME:DONE ANSWERED
      s" the transcript is the run's calls, answers and ending, in order" T-LABEL
      ENTRIES @ VEC:BYTES WHOLE$ T$= ;]
   [: a AGENT:CLOSE ;] finally ;

: CUT-SHORT$ ( -- str )
   S\" {\qturn\q:1,\qtool\q:\qlook\q,\qarguments\q:\q{\\\qq\\\q:\\\qx\\\q}\q}\n{\qturn\q:1,\qanswer\q:\qseen x\\nspent $0.000037 of $0.000001\q}\n{\qended\q:\qlimited after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent of the $0.000001 limit\q}\n" ;

: CUT-SHORT ( -- )
   s" /looks" 1 [: QUOTES ;] NOTED {: a :}
   [: a [: REPORT ;] AGENT:RUN AGENT-OUTCOME:LIMITED ANSWERED
      s" the last answer of a run its limit ends is in the transcript" T-LABEL
      ENTRIES @ VEC:BYTES CUT-SHORT$ T$= ;]
   [: a AGENT:CLOSE ;] finally ;

: THROWN$ ( -- str )
   S\" {\qturn\q:1,\qtool\q:\qspill\q,\qarguments\q:\q{}\q}\n" ;

: THROWN ( -- )
   s" the call of a tool that throws is in the transcript" T-LABEL
   s" /spills" LIMIT [: THROWS ;] NOTED {: a :}
   [: [: a [: REPORT ;] AGENT:RUN drop ;] SECRET:E-CONFIG TTHROWSQ
      ENTRIES @ VEC:BYTES THROWN$ T$= ;]
   [: a AGENT:CLOSE ;] finally ;


\ ---- a lead and its worker ----

TYPED-VARIABLE SHARED str           \ the path both agents' calls go to
variable BRIEF-CTX                  \ the context setup got
TYPED-VARIABLE BRIEF ^VEC:vector<u8>     \ and its arguments
TYPED-VARIABLE UNFIT bool           \ whether setup refuses them
TYPED-VARIABLE WORKER ^AGENT:agent  \ the last worker setup got, for its address

: SETUP ( n str ^AGENT:agent -- bool str ) {: ctx:n args:str w :}
   w WORKER !  ctx BRIEF-CTX !  BRIEF @ EMPTIED  args BRIEF @ VEC:APPEND
   UNFIT @ if false s" the brief names no site" exit then
   SHARED @ w FITTED
   true s" " ;

\ The worker's own last text, which must reach the lead before it closes.
: JUDGED ( n AGENT:outcome ^AGENT:agent -- bool str ) {: ctx:n ended w :}
   ended MATCH AGENT:outcome
      done OF true w AGENT:LAST-ANSWER ENDOF
      stopped OF false w AGENT:LAST-ANSWER ENDOF
      limited OF false s" out of money" ENDOF
   ;MATCH ;

\ A lead on gpt-6-sol at high whose brief tool runs a gpt-6.1-terra at low.
: LEAD ( str n bool -- ^AGENT:agent ) {: path:str limit:n unfit:bool :}
   FRESH  path SHARED !  unfit UNFIT !
   s" gpt-6-sol" s" high" limit CTX AGENT:OPEN {: a :}
   path a FITTED
   s" brief" s" Briefs." SCHEMA$ s" gpt-6.1-terra" s" low"
   [: SETUP ;] [: JUDGED ;] a AGENT:WORKER+
   [: ENTER ;] a AGENT:TRANSCRIPT!
   a ;

: LED ( str n bool AGENT:outcome [ ^AGENT:agent -- ] -- )
   {: path:str limit:n unfit:bool want check :}
   path limit unfit LEAD {: a :}
   [: a [: REPORT ;] AGENT:RUN want ANSWERED  a check execute ;]
   [: a AGENT:CLOSE ;] finally ;

\ The request's model and effort are those wanted.
: ASKED ( ^VEC:vector<u8> str str -- ) {: q:^ model:str effort:str :}
   q VEC:BYTES s" /model" AT$ model T$=
   q VEC:BYTES s" /reasoning/effort" AT$ effort T$= ;

: SOL-ASKED ( ^VEC:vector<u8> -- ) S\" \qgpt-6-sol\q" S\" \qhigh\q" ASKED ;
: TERRA-ASKED ( ^VEC:vector<u8> -- )
   S\" \qgpt-6.1-terra\q" S\" \qlow\q" ASKED ;

\ 7 input, 4 cached and 6 output tokens, in pico-dollars.
74800000 constant SOL-TURN
37200000 constant TERRA-TURN

: TIER-LINES$ ( -- str )
   S\" brief: turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nbrief: turn 2 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nbrief: done after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent\nturn 1 brief: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nturn 2 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000149 spent\ndone after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000149 spent; its workers 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent; $0.000224 in all\n" ;

: TIER-ENTRIES$ ( -- str )
   S\" {\qturn\q:1,\qtool\q:\qbrief\q,\qarguments\q:\q{\\\qq\\\q:\\\qx\\\q}\q}\n{\qworker\q:\qbrief\q,\qturn\q:1,\qtool\q:\qlook\q,\qarguments\q:\q{\\\qq\\\q:\\\qx\\\q}\q}\n{\qworker\q:\qbrief\q,\qturn\q:1,\qanswer\q:\qseen x\\nspent $0.000037 of $0.999925\q}\n{\qworker\q:\qbrief\q,\qturn\q:2,\qtool\q:\qdone\q,\qarguments\q:\q{}\q}\n{\qworker\q:\qbrief\q,\qturn\q:2,\qanswer\q:\qbuilt\\nspent $0.000074 of $0.999925\q}\n{\qworker\q:\qbrief\q,\qended\q:\qdone after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent\q}\n{\qturn\q:1,\qanswer\q:\qbuilt\\nspent $0.000149 of $1.000000\q}\n{\qturn\q:2,\qtool\q:\qdone\q,\qarguments\q:\q{}\q}\n{\qturn\q:2,\qanswer\q:\qbuilt\\nspent $0.000224 of $1.000000\q}\n{\qended\q:\qdone after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000149 spent; its workers 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent; $0.000224 in all\q}\n" ;

: TIERS-COUNTED ( ^AGENT:agent -- ) {: a :}
   s" the agent's words count its own turns" T-LABEL
   a AGENT:TURNS 2 T=  a AGENT:INPUT-TOKENS 22 T=
   a AGENT:SPEND SOL-TURN 2 * T=
   s" WORKERS counts the workers'" T-LABEL
   a AGENT:WORKERS {: t :}
   t AGENT-TALLY:TURNS @ 2 T=  t AGENT-TALLY:INPUT @ 22 T=
   t AGENT-TALLY:CACHED @ 8 T=  t AGENT-TALLY:WRITTEN @ 0 T=
   t AGENT-TALLY:OUTPUT @ 12 T=  t AGENT-TALLY:SPEND @ TERRA-TURN 2 * T= ;

: TIERS-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" each request carries its own agent's model and effort" T-LABEL
   FIRST-SENT @ SOL-ASKED  SECOND-SENT @ TERRA-ASKED
   THIRD-SENT @ TERRA-ASKED  FOURTH-SENT @ SOL-ASKED
   s" setup and the worker's tools see the lead's context" T-LABEL
   BRIEF-CTX @ CTX T=  SEEN-CTX @ CTX T=
   s" setup sees the call's arguments" T-LABEL
   BRIEF @ VEC:BYTES S\" {\qq\q:\qx\q}" T$=
   s" the worker's answer is the lead's call's output" T-LABEL
   FOURTH-SENT @ s" /input/4/output" STRING-AT
   s\" built\nspent $0.000149 of $1.000000" T$=
   s" a worker's lines name its tool" T-LABEL
   LINES @ VEC:BYTES TIER-LINES$ T$=
   s" a worker's entries stand between its call and the answer" T-LABEL
   ENTRIES @ VEC:BYTES TIER-ENTRIES$ T$=
   s" the lead's entries and its worker's come with the lead's context" T-LABEL
   OTHER-CTX @ 0 T=
   a TIERS-COUNTED ;

: TIERED ( -- )
   s" /tiers" LIMIT false AGENT-OUTCOME:DONE [: TIERS-CHECKED ;] LED ;

: AGAIN-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a stopped worker's reason reaches the lead" T-LABEL
   THIRD-SENT @ s" /input/4/output" STRING-AT
   s\" no account here\nspent $0.000112 of $1.000000" T$=
   s" a second call runs a new worker, and its success goes on" T-LABEL
   FOURTH-SENT @ TERRA-ASKED
   FOURTH-SENT @ s" /input/2" STRING-AT s" " T$=
   ENTRIES @ VEC:BYTES
   S\" {\qturn\q:2,\qanswer\q:\qbuilt\\nspent $0.000224 of $1.000000\q}\n"
   STR:CONTAINS? TTRUE
   STEP @ 5 T=  a AGENT:TURNS 3 T=
   a AGENT:WORKERS AGENT-TALLY:TURNS @ 2 T= ;

: REBRIEFED ( -- )
   s" /again" LIMIT false AGENT-OUTCOME:DONE [: AGAIN-CHECKED ;] LED ;

: UNFIT-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" arguments setup refuses are answered with its text" T-LABEL
   SECOND-SENT @ s" /input/4/output" STRING-AT
   s\" the brief names no site\nspent $0.000074 of $1.000000" T$=
   s" and no worker runs" T-LABEL
   SECOND-SENT @ SOL-ASKED  STEP @ 2 T=
   a AGENT:WORKERS AGENT-TALLY:TURNS @ 0 T= ;

: UNFITTED ( -- )
   s" /unfit" LIMIT true AGENT-OUTCOME:DONE [: UNFIT-CHECKED ;] LED ;

: BROKE-LINES$ ( -- str )
   S\" brief: turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nbrief: limited after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent of the $0.000025 limit\nturn 1 brief: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nlimited after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent; its workers 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent; $0.000112 in all of the $0.000100 limit\n" ;

: BROKE-CHECKED ( ^AGENT:agent -- ) drop
   s" a limit the worker reaches ends the lead with no further request" T-LABEL
   STEP @ 2 T=
   LINES @ VEC:BYTES BROKE-LINES$ T$=
   ENTRIES @ VEC:BYTES
   S\" {\qturn\q:1,\qanswer\q:\qout of money\\nspent $0.000112 of $0.000100\q}\n"
   STR:CONTAINS? TTRUE ;

: SPENT-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a lead whose own turn reaches the limit runs no worker" T-LABEL
   STEP @ 1 T=  a AGENT:WORKERS AGENT-TALLY:TURNS @ 0 T= ;

: BROKE ( -- )
   s" /broke" 100 false AGENT-OUTCOME:LIMITED [: BROKE-CHECKED ;] LED
   s" /broke" 1 false AGENT-OUTCOME:LIMITED [: SPENT-CHECKED ;] LED ;

: BREAKS ( -- )
   s" a worker's failed call throws from the lead's RUN, charged" T-LABEL
   s" /breaks" LIMIT false LEAD {: a :}
   [: [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-INCOMPLETE TTHROWSQ
      a AGENT:SPEND SOL-TURN T=
      a AGENT:WORKERS AGENT-TALLY:INPUT @ 11 T=
      a AGENT:WORKERS AGENT-TALLY:SPEND @ TERRA-TURN T= ;]
   [: a AGENT:CLOSE ;] finally ;

\ The heap gives an address out again only once it was freed, so a later
\ worker at the first one's shows that one freed, its call before it.
: BREAKS-FREED ( -- )
   BREAKS  WORKER @ {: first :}
   false 8 0 ?do BREAKS  WORKER @ first = or loop
   s" the worker of a failed call is freed" T-LABEL TTRUE ;


\ ---- replies that call no tool ----

: GO-ON$ ( -- str )
   S\" {\qrole\q:\quser\q,\qcontent\q:\qNo tool was called. The work goes on until a tool ends it: call a tool.\q}" ;

\ The request leaves it to the model whether to call a tool.
: ASKS-AUTO ( ^VEC:vector<u8> -- )
   VEC:BYTES s" /tool_choice" AT$ S\" \qauto\q" T$= ;

: TELL-LINES$ ( -- str )
   S\" turn 1, no tool called: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nturn 3 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000111 spent\ndone after 3 turns: 33 input, 12 cached, 0 cache-write, 18 output tokens, $0.000111 spent\n" ;

: TELL-ENTRIES$ ( -- str )
   S\" {\qturn\q:1,\qmessage\q:\qNot done.\q}\n{\qturn\q:2,\qtool\q:\qlook\q,\qarguments\q:\q{\\\qq\\\q:\\\qx\\\q}\q}\n" ;

: TELL-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" every request leaves the call to the model" T-LABEL
   FIRST-SENT @ ASKS-AUTO  SECOND-SENT @ ASKS-AUTO  THIRD-SENT @ ASKS-AUTO
   s" a message without a call goes back, then an item asking for a call" T-LABEL
   FIRST-SENT @ SECOND-SENT @ APPENDED? TTRUE
   SECOND-SENT @ VEC:BYTES s" /input/2" AT$ ANSWER$ T$=
   SECOND-SENT @ VEC:BYTES s" /input/3" AT$ GO-ON$ T$=
   SECOND-SENT @ VEC:BYTES s" /input/4" AT$ s" " T$=
   s" the turn after the call only appends" T-LABEL
   SECOND-SENT @ THIRD-SENT @ APPENDED? TTRUE
   s" its turn is charged, its line and entry say so, and the run goes on" T-LABEL
   LINES @ VEC:BYTES TELL-LINES$ T$=
   ENTRIES @ VEC:BYTES TELL-ENTRIES$ STR:STARTS-WITH? TTRUE
   a AGENT:TURNS 3 T=  a AGENT:SPEND TERRA-TURN 3 * T= ;

: TELL-TWICE-CHECKED ( ^AGENT:agent -- ) drop
   s" two messages in a row each go back, each with its item" T-LABEL
   STEP @ 3 T=  SECOND-SENT @ THIRD-SENT @ APPENDED? TTRUE
   THIRD-SENT @ VEC:BYTES s" /input/4" AT$ ANSWER$ T$=
   THIRD-SENT @ VEC:BYTES s" /input/5" AT$ GO-ON$ T$= ;

: TELL-ON-LINES$ ( -- str )
   S\" turn 1, no tool called: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2, no tool called: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nlimited after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent of the $0.000050 limit\n" ;

: TELL-ON-CHECKED ( ^AGENT:agent -- ) drop
   s" messages until the limit end the run limited" T-LABEL
   STEP @ 2 T=  LINES @ VEC:BYTES TELL-ON-LINES$ T$= ;

: TOLD ( -- )
   FRESH  s" /tells" LIMIT MADE {: a :}
   [: [: ENTER ;] a AGENT:TRANSCRIPT!
      a [: REPORT ;] AGENT:RUN AGENT-OUTCOME:DONE ANSWERED  a TELL-CHECKED ;]
   [: a AGENT:CLOSE ;] finally
   s" /tells-twice" LIMIT AGENT-OUTCOME:DONE [: TELL-TWICE-CHECKED ;] RAN
   s" /tells-on" 50 AGENT-OUTCOME:LIMITED [: TELL-ON-CHECKED ;] RAN ;


\ ---- replies the provider cuts ----

: CUT-LINES$ ( -- str )
   S\" turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2, reply cut (max_messages): 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nturn 3 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000111 spent\ndone after 3 turns: 33 input, 12 cached, 0 cache-write, 18 output tokens, $0.000111 spent\n" ;

: CUT-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a cut reply is charged, its line says why, and the run goes on" T-LABEL
   LINES @ VEC:BYTES CUT-LINES$ T$=
   a AGENT:TURNS 3 T=  a AGENT:SPEND TERRA-TURN 3 * T=
   s" the turn after a cut reply sends the same request" T-LABEL
   THIRD-SENT @ VEC:BYTES SECOND-SENT @ VEC:BYTES T$= ;

: CUT-TIER-LINES$ ( -- str )
   S\" turn 1, reply cut (max_messages): 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nbrief: turn 1, reply cut (max_messages): 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nbrief: turn 2 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nbrief: done after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent\nturn 2 brief: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000149 spent\nturn 3 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000224 spent\ndone after 3 turns: 33 input, 12 cached, 0 cache-write, 18 output tokens, $0.000224 spent; its workers 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent; $0.000298 in all\n" ;

: CUT-TIERS-CHECKED ( ^AGENT:agent -- ) drop
   s" a lead and its worker each ask again after a cut reply" T-LABEL
   LINES @ VEC:BYTES CUT-TIER-LINES$ T$=
   SECOND-SENT @ VEC:BYTES FIRST-SENT @ VEC:BYTES T$=
   FOURTH-SENT @ VEC:BYTES THIRD-SENT @ VEC:BYTES T$= ;

: CUT-ON-LINES$ ( -- str )
   S\" turn 1, reply cut (max_messages): 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2, reply cut (max_messages): 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\nlimited after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent of the $0.000050 limit\n" ;

: CUT-ON-CHECKED ( ^AGENT:agent -- ) drop
   s" replies cut until the limit end the run limited" T-LABEL
   STEP @ 2 T=  LINES @ VEC:BYTES CUT-ON-LINES$ T$= ;

: FILTERED ( -- )
   s" a reply incomplete for another reason throws, asked once" T-LABEL
   FRESH  s" /filtered" LIMIT MADE {: a :}
   [: [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-INCOMPLETE TTHROWSQ
      STEP @ 1 T= ;]
   [: a AGENT:CLOSE ;] finally ;

: UNCHARGED ( -- )
   s" a cut reply that cost nothing throws, asked once" T-LABEL
   FRESH  s" /free" LIMIT MADE {: a :}
   [: [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-INCOMPLETE TTHROWSQ
      STEP @ 1 T= ;]
   [: a AGENT:CLOSE ;] finally ;

: STATED ( -- )
   s" a failed call's stated text leaves the run with its code" T-LABEL
   s" gpt-6.1-terra" s" low" LIMIT CTX AGENT:OPEN {: a :}
   [: PART$ a AGENT:PART+  a TOOLED
      [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-CONFIG TTHROWSQ
      MODEL:E-CONFIG REASON:TEXT$ STR:LEN 0<> TTRUE ;]
   [: a AGENT:CLOSE ;] finally ;

: CUT-AGAIN ( -- )
   s" /cut" LIMIT AGENT-OUTCOME:DONE [: CUT-CHECKED ;] RAN
   s" /cut-tiers" LIMIT false AGENT-OUTCOME:DONE [: CUT-TIERS-CHECKED ;] LED
   s" /cut-on" 50 AGENT-OUTCOME:LIMITED [: CUT-ON-CHECKED ;] RAN ;


\ ---- a halt while the call rests ----

$10000 TASK:TASK RUN-TASK
TYPED-VARIABLE HELD ^AGENT:agent    \ the agent RUN-TASK runs
variable CLOSE-CODE                 \ what its CLOSE threw, 0 for nothing

: CLOSE-KEPT ( -- ) [: HELD @ AGENT:CLOSE ;] catch CLOSE-CODE ! ;

\ The agent run and closed on the task that starts its call, as MODEL asks.
: REST-WORK ( -- )
   [: HELD @ [: REPORT ;] AGENT:RUN drop ;] [: CLOSE-KEPT ;] finally
   0 TASK:RETURN ;

: RESTED? ( -- bool ) HELD @ AGENT:CALL MODEL:RESEND-DUE 0<> ;

\ The run's task halted while its call rests; CLOSE settles the call.
: HALTED ( -- )
   FRESH  -1 CLOSE-CODE !
   s" /cuts" LIMIT MADE HELD !
   60000 HELD @ AGENT:CALL MODEL:RESEND-WAIT!
   [: REST-WORK ;] RUN-TASK TASK:ACTIVATE
   [: RESTED? ;] TEST-WAIT:POLL
   RUN-TASK TASK:HALT
   s" a halt while the call rests ends the run's task" T-LABEL
   RUN-TASK TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF drop true ENDOF
   ;MATCH TTRUE
   s" CLOSE settles the call a halt left resting, throwing nothing" T-LABEL
   CLOSE-CODE @ 0 T= ;

TASK:SEMAPHORE PUT-ENTERED          \ signalled once the first put waits
variable PUTS                       \ the journal puts begun

: MISSES ( n str ^VEC:vector<u8> -- bool ) drop drop drop false ;

\ The first put waits, as on a database lock, until its task is halted; the
\ put run again fails.
: PUT-HELD ( n str str -- ) drop drop drop
   1 PUTS +!
   PUTS @ 1 > if SECRET:E-UNAVAILABLE throw then
   PUT-ENTERED TASK:SIGNAL-SEM
   begin TASK:PAUSE TASK:WAIT again ;

\ The run's task halted while its journal put waits; CLOSE runs the put
\ again and throws its fault.
: PUT-FAULTED ( -- )
   FRESH  -1 CLOSE-CODE !  0 PUTS !
   0 PUT-ENTERED TASK:SEMAPHORE-INIT
   s" /looks" LIMIT MADE HELD !
   0 [: MISSES ;] [: PUT-HELD ;] HELD @ AGENT:CALL MODEL:JOURNAL!
   [: REST-WORK ;] RUN-TASK TASK:ACTIVATE
   PUT-ENTERED TASK:WAIT-SEM
   RUN-TASK TASK:HALT
   s" a halt while the journal put waits ends the run's task" T-LABEL
   RUN-TASK TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF drop true ENDOF
   ;MATCH TTRUE
   s" CLOSE throws the fault of the put a halt cut, run again" T-LABEL
   PUTS @ 2 T=  CLOSE-CODE @ SECRET:E-UNAVAILABLE T=
   PUT-ENTERED TASK:SEMAPHORE-DESTROY ;

: REFUSED ( -- )
   s" OPEN rejects a model with no price and a limit not above zero" T-LABEL
   [: s" gpt-x" s" low" LIMIT CTX AGENT:OPEN AGENT:CLOSE ;] AGENT:E-PRICE TTHROWSQ
   [: s" gpt-6-sol" s" low" 0 CTX AGENT:OPEN AGENT:CLOSE ;] AGENT:E-LIMIT TTHROWSQ
   s" WORKER+ rejects a model with no price" T-LABEL
   s" /tiers" LIMIT false LEAD {: a :}
   [: [: s" more" s" Briefs." SCHEMA$ s" gpt-x" s" low"
         [: SETUP ;] [: JUDGED ;] a AGENT:WORKER+ ;] AGENT:E-PRICE TTHROWSQ ;]
   [: a AGENT:CLOSE ;] finally ;

\ An agent of the system text, a look tool of the description and schema,
\ the done tool and the part: its DIGEST$ appended to DIGESTS.
: DIGEST+ ( str str str str -- ) {: sys:str about:str schema:str part:str :}
   s" gpt-6.1-terra" s" low" LIMIT CTX AGENT:OPEN {: a :}
   [: sys a AGENT:SYSTEM+  part a AGENT:PART+
      s" look" about schema [: LOOK ;] AGENT-ENDING:MORE a AGENT:TOOL+
      s" done" s" Ends." SCHEMA$ [: DONE ;] AGENT-ENDING:FINISHED a AGENT:TOOL+
      a AGENT:DIGEST$ DIGESTS @ VEC:APPEND ;] [: a AGENT:CLOSE ;] finally ;

\ Digest k of DIGESTS.
: DIGEST# ( n -- str ) 64 * DIGESTS @ VEC:BYTES swap 64 STR:SLICE ;

\ SYSTEM$ then the tools DIGEST+ gives, as sent, hashed by sha256sum.
: KNOWN-DIGEST$ ( -- str )
   s" 43dc5bfa07e207d61a31c4430dfa120d9276abf1e63b20f997e9f762957ecfdc" ;

: OTHER-SCHEMA$ ( -- str )
   S\" {\qtype\q:\qobject\q,\qproperties\q:{},\qrequired\q:[],\qadditionalProperties\q:false}" ;

: DIGESTED ( -- )
   SYSTEM$ s" Looks." SCHEMA$ PART$ DIGEST+
   SYSTEM$ s" Looks." SCHEMA$ PART$ DIGEST+
   s" You build scrapers." s" Looks." SCHEMA$ PART$ DIGEST+
   SYSTEM$ s" Looks around." SCHEMA$ PART$ DIGEST+
   SYSTEM$ s" Looks." OTHER-SCHEMA$ PART$ DIGEST+
   SYSTEM$ s" Looks." SCHEMA$ s" Platform name: Other" DIGEST+
   s" DIGEST$ hashes the system text, then the tools as sent, in hex" T-LABEL
   0 DIGEST# KNOWN-DIGEST$ T$=
   s" DIGEST$ is the same for two agents of the same texts and tools" T-LABEL
   1 DIGEST# 0 DIGEST# T$=
   s" DIGEST$ changes with the system text" T-LABEL
   2 DIGEST# 0 DIGEST# T$<>
   s" DIGEST$ changes with a tool's description" T-LABEL
   3 DIGEST# 0 DIGEST# T$<>
   s" DIGEST$ changes with a tool's schema" T-LABEL
   4 DIGEST# 0 DIGEST# T$<>
   s" DIGEST$ leaves out the run's own part" T-LABEL
   5 DIGEST# 0 DIGEST# T$= ;

\ The tables are their spec modules whole, so the specs model the code's.
: TABLES ( -- )
   s" TURNING is the table spec/AgentTable.tla holds" T-LABEL
   s" src/lib/net/agent.f" s" TURNING" s" Agent" TEST-FSM:TABLE-IS-MODEL
   s" SETTLING is the table spec/AgentCloseTable.tla holds" T-LABEL
   s" src/lib/net/agent.f" s" SETTLING" s" AgentClose"
   TEST-FSM:TABLE-IS-MODEL ;

variable QUOTA-NOTICES
variable QUOTA-CALLS
variable QUOTA-DEADLINE
TASK:SEMAPHORE QUOTA-ENTERED

: QUOTA-NOTICED ( n ^MODEL:call -- ) {: ctx:n c :}
   ctx CTX T=  c MODEL:QUOTA-REST-MS 0 > TTRUE
   1 QUOTA-NOTICES +! ;

: QUOTA-RESUMED ( -- )
   FRESH 0 QUOTA-NOTICES !
   s" /quota-recovery" LIMIT MADE {: a :}
   [: [: QUOTA-NOTICED ;] a AGENT:QUOTA!
      [: ENTER ;] a AGENT:TRANSCRIPT!
      a [: REPORT ;] AGENT:RUN AGENT-OUTCOME:DONE ANSWERED
      s" initial and later quota refusal keep each wire input and tool" T-LABEL
      QUOTA-NOTICES @ 2 T=  STEP @ 4 T=
      FIRST-SENT @ VEC:BYTES SECOND-SENT @ VEC:BYTES T$=
      THIRD-SENT @ VEC:BYTES FOURTH-SENT @ VEC:BYTES T$=
      SEEN-ARGS @ VEC:BYTES S\" {\qq\q:\qx\q}" T$=
      LINES @ VEC:BYTES TWO-LINES$ T$=
      ENTRIES @ VEC:BYTES S\" \qtool\q:\qlook\q" STR:COUNT-SUB 1 T=
      ENTRIES @ VEC:BYTES S\" \qended\q:" STR:COUNT-SUB 1 T=
      a AGENT:TURNS 2 T= a AGENT:INPUT-TOKENS 22 T=
      a AGENT:SPEND TWO-SPEND T= ;]
   [: a AGENT:CLOSE ;] finally ;

: QUOTA-PARKED ( n ^MODEL:call -- ) {: ctx:n c :}
   c MODEL:QUOTA-REST-MS 1000000 * TIME:MONO-NS + QUOTA-DEADLINE !
   STEP @ QUOTA-CALLS ! QUOTA-ENTERED TASK:SIGNAL-SEM ;

: QUOTA-HALTED ( -- )
   FRESH -1 CLOSE-CODE !
   0 QUOTA-ENTERED TASK:SEMAPHORE-INIT
   s" /quota-always" LIMIT MADE HELD !
   [: QUOTA-PARKED ;] HELD @ AGENT:QUOTA!
   [: REST-WORK ;] RUN-TASK TASK:ACTIVATE
   QUOTA-ENTERED TASK:WAIT-SEM
   RUN-TASK TASK:HALT
   s" a quota park is cooperatively halted without another request" T-LABEL
   RUN-TASK TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF drop true ENDOF
   ;MATCH TTRUE
   CLOSE-CODE @ 0 T=  STEP @ QUOTA-CALLS @ T=
   TIME:MONO-NS QUOTA-DEADLINE @ < TTRUE
   QUOTA-ENTERED TASK:SEMAPHORE-DESTROY ;

: QUOTA-DEFAULT ( -- )
   FRESH s" /quota-always" LIMIT MADE {: a :}
   [: s" an unopted agent fails immediately on an exhausted account" T-LABEL
      [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-QUOTA TTHROWSQ
      STEP @ 1 T= ;]
   [: a AGENT:CLOSE ;] finally ;

: QUOTA-WAITER? ( -- bool )
   HELD @ AGENT:CALL {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c RECEIPT RECEIPT-QUOTA-WAITING @ ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

: QUOTA-STOPPED ( -- )
   FRESH -1 CLOSE-CODE !
   0 QUOTA-ENTERED TASK:SEMAPHORE-INIT
   s" /quota-always" LIMIT MADE HELD !
   s" agent-test" s" quota-stop" HELD @ AGENT:CALL MODEL:API-KEY!
   [: QUOTA-PARKED ;] HELD @ AGENT:QUOTA!
   [: REST-WORK ;] RUN-TASK TASK:ACTIVATE
   QUOTA-ENTERED TASK:WAIT-SEM
   [: QUOTA-WAITER? ;] TEST-WAIT:POLL
   HELD @ AGENT:CALL MODEL:REQUEST-STOP
   s" a direct call stop wakes the idle quota waiter before its deadline" T-LABEL
   RUN-TASK TASK:JOIN MATCH result
      ok OF drop false ENDOF
      err OF MODEL:E-CANCELLED = ENDOF
   ;MATCH TTRUE
   TIME:MONO-NS QUOTA-DEADLINE @ < TTRUE
   CLOSE-CODE @ 0 T= STEP @ QUOTA-CALLS @ T=
   QUOTA-ENTERED TASK:SEMAPHORE-DESTROY ;

: QUOTA-BUDGET ( -- )
   FRESH 0 QUOTA-NOTICES !
   s" /quota-billed" 1 MADE {: a :}
   s" agent-test" s" quota-budget" a AGENT:CALL MODEL:API-KEY!
   [: [: QUOTA-NOTICED ;] a AGENT:QUOTA!
      s" a billed quota refusal exhausts the actual run budget" T-LABEL
      [: a [: REPORT ;] AGENT:RUN drop ;] MODEL:E-QUOTA TTHROWSQ
      STEP @ 1 T= QUOTA-NOTICES @ 0 T=
      a AGENT:TURNS 1 T= a AGENT:SPEND 37200000 T= ;]
   [: a AGENT:CLOSE ;] finally ;

: MADE-ALL ( -- )
   BYTES-NEW FIRST-SENT !  BYTES-NEW SECOND-SENT !  BYTES-NEW LINES !
   BYTES-NEW SEEN-ARGS !  BYTES-NEW OUT !  BYTES-NEW ABOUT !
   BYTES-NEW THIRD-SENT !  BYTES-NEW FOURTH-SENT !
   BYTES-NEW SPILT !  BYTES-NEW GOT !  BYTES-NEW ENTRIES !
   BYTES-NEW BRIEF !  BYTES-NEW DIGESTS ! ;

: CASES ( -- )
   MADE-ALL
   [: STORE-READ ;] [: STORE-WRITE ;] [: STORE-ERASE ;] SECRET:STORE!
   [: ROUTES
      SERVER-CONFIG HTTP:START
      TWICE ASTRAYED LIMITED STOPPED LENGTHY FAILED SQUEEZED
      SPILLED SPOKE WHOLE CUT-SHORT THROWN
      TIERED REBRIEFED UNFITTED BROKE BREAKS-FREED TOLD CUT-AGAIN FILTERED UNCHARGED
      STATED HALTED PUT-FAULTED REFUSED DIGESTED TABLES
      QUOTA-RESUMED QUOTA-DEFAULT QUOTA-HALTED QUOTA-STOPPED QUOTA-BUDGET
      HTTP:STOP ;] CURL:WITH-LOOP ;

T-RESET
CASES
T-REPORT

;package
