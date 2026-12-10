\ agent-test.f - AGENT's runs against a loopback HTTP server whose routes
\ answer each request of a run, in turn, through TEST-MODEL's replies: a
\ run whose first turn calls a tool, whose body sees the context and the
\ arguments, and whose second calls a finishing tool, each request sending
\ the one before it whole, the system text first and the run's text after
\ it; its report lines, tokens and spend, cache writes in each, from the
\ replies' fixed usage; an unknown tool answered with the tools' names, the
\ run going on; a spend at its limit ending the run limited; a halting
\ tool's text as the ending's reason; a turn past the long-context line
\ charged at the long-context rates; a failed call's tokens charged before
\ it throws; TOOL+'s texts copied; and OPEN's rejections.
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
require src/lib/vector.f
require src/lib/heap.f
require src/lib/net/curl.f
require src/lib/net/http.f
require src/lib/net/model.f
require src/lib/net/test-model.f
require src/lib/net/agent.f
require src/lib/json.f
require src/lib/json/value.f

package AGENT-TEST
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


\ ---- what the server saw and the run reported ----

variable STEP                       \ the requests of this run answered
TYPED-VARIABLE FIRST-SENT ^VEC:vector<u8>   \ the run's first request body
TYPED-VARIABLE SECOND-SENT ^VEC:vector<u8>  \ and its second
TYPED-VARIABLE LINES ^VEC:vector<u8>        \ the report's lines, each ended
variable SEEN-CTX                   \ the context LOOK's body got
TYPED-VARIABLE SEEN-ARGS ^VEC:vector<u8>    \ and its arguments
TYPED-VARIABLE ABOUT ^VEC:vector<u8>        \ look's description, overwritten

: BYTES-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: EMPTIED ( ^VEC:vector<u8> -- ) 0 VEC:RESIZE ;

: FRESH ( -- )
   0 STEP !  -1 SEEN-CTX !
   FIRST-SENT @ EMPTIED  SECOND-SENT @ EMPTIED
   LINES @ EMPTIED  SEEN-ARGS @ EMPTIED ;

: REPORT ( str -- ) LINES @ VEC:APPEND  s\" \n" LINES @ VEC:APPEND ;

\ The request's body kept by its place in the run.
: SEEN ( HTTP:request -- ) {: q:HTTP:request :}
   STEP @ 0= if q HTTP:BODY$ FIRST-SENT @ VEC:APPEND then
   STEP @ 1 = if q HTTP:BODY$ SECOND-SENT @ VEC:APPEND then
   1 STEP +! ;


\ ---- replies ----

\ A reply's output: a reasoning item and one call of the named tool, with
\ the arguments.
: CALLED ( str str ^VEC:vector<u8> -- str ) {: name:str args:str v:^ :}
   v EMPTIED
   S\" [{\qtype\q:\qreasoning\q,\qid\q:\qrs_1\q,\qsummary\q:[]}," v VEC:APPEND
   S\" {\qtype\q:\qfunction_call\q,\qid\q:\qfc_1\q,\qcall_id\q:\qcall_" v VEC:APPEND
   name v VEC:APPEND S\" \q,\qname\q:\q" v VEC:APPEND name v VEC:APPEND
   S\" \q,\qarguments\q:" v VEC:APPEND args v VEC:APPEND
   S\" ,\qstatus\q:\qcompleted\q}]" v VEC:APPEND
   v VEC:BYTES ;

TYPED-VARIABLE OUT ^VEC:vector<u8>

: LOOK-ARGS$ ( -- str ) S\" \q{\\\qq\\\q:\\\qx\\\q}\q" ;
: NO-ARGS$ ( -- str ) S\" \q{}\q" ;

: LOOK-CALL$ ( -- str ) s" look" LOOK-ARGS$ OUT @ CALLED ;
: DONE-CALL$ ( -- str ) s" done" NO-ARGS$ OUT @ CALLED ;
: STOP-CALL$ ( -- str ) s" stop" NO-ARGS$ OUT @ CALLED ;
: NOSUCH-CALL$ ( -- str ) s" nosuch" NO-ARGS$ OUT @ CALLED ;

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

: LOOKS ( HTTP:request HTTP:response -- ) swap SEEN LOOK-CALL$ TEST-MODEL:OUTPUT! ;
: STOPS ( HTTP:request HTTP:response -- ) swap SEEN STOP-CALL$ TEST-MODEL:OUTPUT! ;
: LONG ( HTTP:request HTTP:response -- ) swap SEEN DONE-CALL$ TEST-MODEL:LONG-OUTPUT! ;
: FAILS ( HTTP:request HTTP:response -- )
   swap SEEN s" max_output_tokens" TEST-MODEL:INCOMPLETE! ;

: ROUTES ( -- )
   HTTP:ROUTES-RESET
   s" POST" s" /two/responses" [: TWO ;] HTTP:ROUTE
   s" POST" s" /astray/responses" [: ASTRAY ;] HTTP:ROUTE
   s" POST" s" /looks/responses" [: LOOKS ;] HTTP:ROUTE
   s" POST" s" /stops/responses" [: STOPS ;] HTTP:ROUTE
   s" POST" s" /long/responses" [: LONG ;] HTTP:ROUTE
   s" POST" s" /fails/responses" [: FAILS ;] HTTP:ROUTE ;


\ ---- the agent ----

: LOOK ( n str -- bool str )
   SEEN-ARGS @ VEC:APPEND  SEEN-CTX !
   true s" seen x" ;

: DONE ( n str -- bool str ) drop drop true s" built" ;
: STOP ( n str -- bool str ) drop drop true s" no account here" ;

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

\ An agent on gpt-6.1-terra whose calls go to the path on the server.
: MADE ( str n -- ^AGENT:agent ) {: path:str limit:n :}
   s" gpt-6.1-terra" s" low" limit CTX AGENT:OPEN {: a :}
   SB-RESET s" http://127.0.0.1:" SB-APPEND HTTP:PORT FMT:SB-U path SB-APPEND
   SB$ a AGENT:CALL MODEL:BASE-URL!
   s" agent-test" s" key" a AGENT:CALL MODEL:API-KEY!
   s" agent test" a AGENT:PURPOSE!
   SYSTEM$ a AGENT:SYSTEM+  PART$ a AGENT:PART+
   a TOOLED
   a ;

\ The run of an agent on the path, its report kept in LINES.
: RAN ( str n [ ^AGENT:agent -- ] -- ) {: path:str limit:n check :}
   FRESH
   path limit MADE {: a :}
   [: a [: REPORT ;] AGENT:RUN  a check execute ;]
   [: a AGENT:CLOSE ;] finally ;


\ ---- cases ----

\ The text of the value the pointer names in the JSON text, empty for none.
: AT$ ( str str -- str ) {: text:str ptr:str :}
   text JSON:PARSE ptr JSON:AT MATCH option
      none OF s" " ENDOF
      some OF JSON:TEXT$ ENDOF
   ;MATCH ;

: INPUT$ ( ^VEC:vector<u8> -- str ) VEC:BYTES s" /input" AT$ ;

\ The first request's input array, open, starts the second's.
: APPENDED? ( -- bool )
   FIRST-SENT @ INPUT$ {: one:str :}
   one STR:LEN 0= if false exit then
   SECOND-SENT @ INPUT$ one 0 one STR:LEN 1- STR:SLICE STR:STARTS-WITH? ;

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
   APPENDED? TTRUE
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
   a AGENT:CACHE-WRITE-TOKENS 3 T=  a AGENT:SPEND TWO-SPEND T= ;

: TWICE ( -- ) s" /two" LIMIT [: TWO-CHECKED ;] RAN ;

: ASTRAY-OUTPUT$ ( -- str )
   S\" \qno tool is named nosuch; the tools are look done stop\q" ;

: ASTRAY-LINES$ ( -- str )
   S\" turn 1 nosuch: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nturn 2 done: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000074 spent\ndone after 2 turns: 22 input, 8 cached, 0 cache-write, 12 output tokens, $0.000074 spent\n" ;

: ASTRAY-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" an unknown tool is answered and the run goes on" T-LABEL
   a AGENT:TURNS 2 T=
   SECOND-SENT @ VEC:BYTES s" /input/4/output" AT$ ASTRAY-OUTPUT$ T$=
   LINES @ VEC:BYTES ASTRAY-LINES$ T$= ;

: ASTRAYED ( -- ) s" /astray" LIMIT [: ASTRAY-CHECKED ;] RAN ;

: LIMIT-LINES$ ( -- str )
   S\" turn 1 look: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nlimited after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent of the $0.000001 limit\n" ;

: LIMIT-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a spend at the limit ends the run limited" T-LABEL
   a AGENT:TURNS 1 T=
   LINES @ VEC:BYTES LIMIT-LINES$ T$= ;

: LIMITED ( -- ) s" /looks" 1 [: LIMIT-CHECKED ;] RAN ;

: STOP-LINES$ ( -- str )
   S\" turn 1 stop: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent\nstopped after 1 turns: 11 input, 4 cached, 0 cache-write, 6 output tokens, $0.000037 spent; the reason: no account here\n" ;

: STOP-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a halting tool's text is the ending's reason" T-LABEL
   a AGENT:TURNS 1 T=
   LINES @ VEC:BYTES STOP-LINES$ T$= ;

: STOPPED ( -- ) s" /stops" LIMIT [: STOP-CHECKED ;] RAN ;

\ 299996 input, 4 cached and 6 output tokens at terra's long-context rates,
\ in pico-dollars.
299996 2000000 * 4 100000 * + 6 7500000 * + constant LONG-SPEND

: LONG-CHECKED ( ^AGENT:agent -- ) {: a :}
   s" a turn past the long-context line is charged at its rates" T-LABEL
   a AGENT:INPUT-TOKENS 300000 T=
   a AGENT:SPEND LONG-SPEND T= ;

: LENGTHY ( -- ) s" /long" LIMIT [: LONG-CHECKED ;] RAN ;

: FAILED ( -- )
   s" a call that fails throws and its tokens are charged" T-LABEL
   FRESH  s" /fails" LIMIT MADE {: a :}
   [: [: a [: REPORT ;] AGENT:RUN ;] MODEL:E-INCOMPLETE TTHROWSQ
      a AGENT:TURNS 1 T=  a AGENT:INPUT-TOKENS 11 T=
      a AGENT:SPEND 37200000 T= ;]
   [: a AGENT:CLOSE ;] finally ;

: REFUSED ( -- )
   s" OPEN rejects a model with no price and a limit not above zero" T-LABEL
   [: s" gpt-x" s" low" LIMIT CTX AGENT:OPEN AGENT:CLOSE ;] AGENT:E-PRICE TTHROWSQ
   [: s" gpt-6-sol" s" low" 0 CTX AGENT:OPEN AGENT:CLOSE ;] AGENT:E-LIMIT TTHROWSQ ;

: MADE-ALL ( -- )
   BYTES-NEW FIRST-SENT !  BYTES-NEW SECOND-SENT !  BYTES-NEW LINES !
   BYTES-NEW SEEN-ARGS !  BYTES-NEW OUT !  BYTES-NEW ABOUT ! ;

: CASES ( -- )
   MADE-ALL
   [: STORE-READ ;] [: STORE-WRITE ;] [: STORE-ERASE ;] SECRET:STORE!
   [: ROUTES
      SERVER-CONFIG HTTP:START
      TWICE ASTRAYED LIMITED STOPPED LENGTHY FAILED REFUSED
      HTTP:STOP ;] CURL:WITH-LOOP ;

T-RESET
CASES
T-REPORT

;package
