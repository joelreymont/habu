\ agent.f - package AGENT, a Habu library: an agent loop on MODEL. OPEN
\ makes an agent of a model, an effort, a spending limit and the caller's
\ context; the caller configures its MODEL call (CALL) with MODEL's own
\ setters, such as API-KEY!, CACHE-KEY!, PACE! and RESEND-WAIT!, adds the
\ text every run of its kind shares (SYSTEM+), this run's own text (PART+)
\ and its tools (TOOL+); RUN runs its turns until a tool's success ends the
\ run, or the spend reaches the limit, hands its caller one line per turn
\ and one for the ending, and answers the run's outcome; CLOSE frees it.
\ AGENT keeps the call's model, effort, compaction threshold, system text,
\ tools, input and purpose (PURPOSE!); the caller sets none of them on the
\ call.
\ The prompt is laid out for the provider's prompt cache: the shared text is
\ the cached system text, then this run's text, then the window, the items
\ sent so far, to which each turn appends. A turn sends the window with
\ the tools, takes the reply's one function call, runs its tool's body with
\ the context and the call's JSON arguments, and appends the call and the
\ tool's text, one past TEXT-CAP bytes cut to its head and its tail, where
\ a failure's error usually is. A tool answers whether it succeeded; its
\ success leads to its ending: more turns, finished, or halted, whose
\ report carries the tool's text as its reason. A call naming no tool the
\ agent has is answered with the tools' names, and the run goes on.
\ TRANSCRIPT! gives the caller the run's transcript, a JSON object a call:
\ {"turn":N,"tool":"...","arguments":"..."} before the call's tool runs, the
\ arguments the string the model wrote; {"turn":N,"answer":"..."} with the
\ tool's text as the window took it; {"ended":"..."} with the ending's line.
\ The provider compacts a request whose input passes LONG-LINE less
\ TEXT-CAP: its reply opens with a compaction item, which carries the
\ window before it, so the window keeps that item and what follows it, the
\ system text and this run's text staying in front, and the turn's line
\ says it compacted.
\ A turn's tokens are charged at OpenAI's Standard-tier prices for the
\ model, each class the reply's usage reports at its own rate: input,
\ cached input, input written to the cache for 30 minutes or for 12 hours,
\ and output; a turn whose input passes LONG-LINE tokens at the
\ long-context rates.
\ Test: src/lib/net/agent-test.f.
\ STORAGE CLASS. CALLER-OWNED: an agent and everything it holds, its call,
\ texts and tools copied in, from OPEN to CLOSE. PROCESS-WIDE: the rate
\ table, written at load.
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/fsm.f
require src/lib/utf8-scalar.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/net/model.f

package AGENT

public

-10230 constant E-FIRST
-10239 constant E-LAST
-10230 s" the agent knows no price for the model" ERROR:CODE E-PRICE
-10231 s" an agent's spending limit is not above zero" ERROR:CODE E-LIMIT

\ What a tool's success leads to: more turns, or the run's ending.
ENUM ending more finished halted ;ENUM

\ How a run ended: a tool finished it, a tool halted it, or the spend
\ reached the limit.
ENUM outcome done stopped limited ;ENUM

\ A tool text of at most TEXT-CAP bytes enters the window whole; a longer one is cut.
32000 constant TEXT-CAP

private

\ A spend is in pico-dollars: tokens times a price per million tokens.
1000000 constant PICO-PER-MICRO

\ A request of more input tokens than this is billed at long-context rates.
272000 constant LONG-LINE

200 constant BODY-ROOM          \ the bytes kept free under TEXT-CAP for the note on a cut text

\ asking: a turn is due; done, stopped and limited: the ending.
ENUM stage asking done stopped limited ;ENUM
\ A turn's outcome: more turns, a finishing or halting tool, or the spend
\ at the limit.
ENUM turn-input more finished halted spent ;ENUM

\ Micro-dollars per million tokens of input, cached input, input written to
\ the cache for 30 minutes and for 12 hours, and output.
STRUCTURE rates DERIVE addr
   FIELD input n
   FIELD cached n
   FIELD write-30m n
   FIELD write-12h n
   FIELD output n
;STRUCTURE

6 TYPED-BUFFER RATE-TABLE rates

: RATES! ( n n n n n n -- )
   {: k:n in:n ca:n w30:n w12:n out:n :}
   k RATE-TABLE {: r :}
   in r RATES-INPUT !  ca r RATES-CACHED !
   w30 r RATES-WRITE-30M !  w12 r RATES-WRITE-12H !
   out r RATES-OUTPUT ! ;

\ OpenAI's Standard tier (developers.openai.com/api/docs/pricing): a model's
\ short-context rates at an even index, its long-context rates after them.
0 1000000 50000 1250000 2500000 5000000 RATES!
1 2000000 100000 2500000 5000000 7500000 RATES!
2 2000000 200000 2500000 5000000 10000000 RATES!
3 4000000 400000 5000000 10000000 15000000 RATES!
4 10000000 1000000 12500000 25000000 50000000 RATES!
5 20000000 2000000 25000000 50000000 75000000 RATES!

\ The table's index of the model's short-context rates, -1 for none.
: RATED ( str -- n ) {: m:str :}
   m s" gpt-6.1-terra" STR:= if 0 exit then
   m s" gpt-6-sol" STR:= if 2 exit then
   m s" gpt-6-astra" STR:= if 4 exit then
   -1 ;

\ A tool: where its name, description and argument schema end in the agent's
\ texts, each from where the one before ends; its body; its success's ending.
STRUCTURE tool DERIVE addr
   FIELD from n
   FIELD name-end n
   FIELD about-end n
   FIELD schema-end n
   FIELD body [ n str -- bool str ]
   FIELD ends ending
;STRUCTURE

public

STRUCTURE agent OPAQUE DERIVE addr
   FIELD call ^MODEL:call
   FIELD ctx n                      \ the caller's, given to each tool body
   FIELD report [ str -- ]          \ RUN's caller's, given each line
   FIELD transcript [ str -- ]      \ the caller's, given each entry
   FIELD ended outcome              \ the run's, set by its ending
   FIELD turns n
   FIELD limit n                    \ pico-dollars
   FIELD rated n                    \ the short-context rates' index
   FIELD input n                    \ the turns' tokens of each class
   FIELD cached n
   FIELD written n
   FIELD output n
   FIELD spend n                    \ pico-dollars
   FIELD last-input n               \ the last turn's tokens
   FIELD last-cached n
   FIELD last-written n
   FIELD last-output n
   FIELD system ^VEC:vector<u8>     \ the text every run of a kind shares
   FIELD part ^VEC:vector<u8>       \ this run's own text
   FIELD purpose ^VEC:vector<u8>    \ what each send is for
   FIELD texts ^VEC:vector<u8>      \ the tools' texts, end to end
   FIELD tools ^VEC:vector<tool>
   FIELD items ^VEC:vector<u8>      \ the window's items, end to end
   FIELD ends ^VEC:vector<n>        \ each item's end in items
   FIELD item ^VEC:vector<u8>       \ an item, the tools or an entry being written
   FIELD tool ^VEC:vector<u8>       \ the last function call's name,
   FIELD call-id ^VEC:vector<u8>    \ its id
   FIELD args ^VEC:vector<u8>       \ and its arguments
   FIELD text ^VEC:vector<u8>       \ an unknown tool's answer
   FIELD cut ^VEC:vector<u8>        \ a tool's text cut to TEXT-CAP
   FIELD said ^VEC:vector<u8>       \ the last tool text the window took
   FIELD line ^VEC:vector<u8>       \ a line for report
   FIELD jw JSON:writer
;STRUCTURE

private

HEAP AGENT-MEM agent
HEAP CALL-MEM MODEL:call


\ ---- texts ----

: BYTES-NEW ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;
: CELLS-NEW ( -- ^VEC:vector<n> ) HEAP:ALLOCATOR 0 [type] n VEC:NEW ;
: TOOLS-NEW ( -- ^VEC:vector<tool> ) HEAP:ALLOCATOR 0 [type] tool VEC:NEW ;
: GONE ( ^VEC:vector<t> -- ) dup NULL-PTR = if drop exit then VEC:DELETE ;

: EMPTIED ( ^VEC:vector<u8> -- ) 0 VEC:RESIZE ;
: TEXT$ ( ^agent -- str ) AGENT-TEXT @ VEC:BYTES ;
: SAID ( str ^agent -- ) AGENT-TEXT @ VEC:APPEND ;

\ Dollars to six places of the spend, pico-dollars.
: DOLLARS+ ( n ^VEC:vector<u8> -- ) {: pico:n v:^ :}
   pico PICO-PER-MICRO / {: micro:n :}
   s" $" v VEC:APPEND
   micro PICO-PER-MICRO / FMT:INT$ v VEC:APPEND
   s" ." v VEC:APPEND
   micro PICO-PER-MICRO mod 6 FMT:PAD$ v VEC:APPEND ;

\ Whether byte n of the text continues a UTF-8 sequence.
: CONTINUES? ( str n -- bool ) swap STR:DATA + c@ $C0 and $80 = ;

\ The longest length, at most n, that ends the text on a UTF-8 boundary.
: BOUNDARY ( str n -- n ) {: s:str n:n :}
   n s STR:LEN >= if s STR:LEN exit then
   n begin dup 0 > if s over CONTINUES? else false then while 1- repeat ;

\ The first byte, at or after n, that starts a UTF-8 sequence, or the
\ text's length.
: NEXT-START ( str n -- n ) {: s:str n:n :}
   n begin dup s STR:LEN < if s over CONTINUES? else false then while 1+ repeat ;


\ ---- the tools ----

: TOOL-OF ( ^agent n -- ^tool ) swap AGENT-TOOLS @ swap VEC:AT ;
: TOOL-COUNT ( ^agent -- n ) AGENT-TOOLS @ VEC:COUNT ;

\ The agent's texts from byte n to byte n.
: TEXT-AT ( ^agent n n -- str ) {: a from:n end:n :}
   a AGENT-TEXTS @ VEC:BYTES from end from - STR:SLICE ;

: NAME$ ( ^agent n -- str ) {: a k:n :}
   a k TOOL-OF {: t :}
   a t TOOL-FROM @ t TOOL-NAME-END @ TEXT-AT ;

: ABOUT$ ( ^agent n -- str ) {: a k:n :}
   a k TOOL-OF {: t :}
   a t TOOL-NAME-END @ t TOOL-ABOUT-END @ TEXT-AT ;

: SCHEMA$ ( ^agent n -- str ) {: a k:n :}
   a k TOOL-OF {: t :}
   a t TOOL-ABOUT-END @ t TOOL-SCHEMA-END @ TEXT-AT ;

\ The index of the agent's tool so named, -1 for none.
: TOOL-INDEX ( str ^agent -- n ) {: s:str a :}
   a TOOL-COUNT 0 ?do
      a i NAME$ s STR:= if i unloop exit then
   loop -1 ;

\ Tool k, as one of OpenAI's strict function tools.
: TOOL-WRITTEN ( ^JSON:writer ^agent n -- ^JSON:writer ) {: a k:n :}
   JSON:WRITE-OBJECT-START
   s" type" s" function" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" name" a k NAME$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" description" a k ABOUT$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" parameters" a k SCHEMA$ JSON:WRITE-FIELD-RAW
   JSON:WRITE-COMMA s" strict" true JSON:WRITE-FIELD-BOOL
   JSON:WRITE-OBJECT-END ;

\ The tools offered, as OpenAI's strict function tools, into the item vector.
: TOOLS$ ( ^agent -- str ) {: a :}
   a AGENT-JW a AGENT-ITEM @ JSON:OPEN
   JSON:WRITE-ARRAY-START
   a TOOL-COUNT 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      a i TOOL-WRITTEN
   loop
   JSON:WRITE-ARRAY-END JSON:CLOSE
   a AGENT-ITEM @ VEC:BYTES ;


\ ---- the transcript ----

\ An entry of the transcript, one JSON object, opened in the item vector.
: ENTRY ( ^agent -- ^JSON:writer ) {: a :}
   a AGENT-JW a AGENT-ITEM @ JSON:OPEN JSON:WRITE-OBJECT-START ;

\ The entry ended and handed to the transcript's word.
: ENTERED ( ^JSON:writer ^agent -- ) {: a :}
   JSON:WRITE-OBJECT-END JSON:CLOSE
   a AGENT-ITEM @ VEC:BYTES a AGENT-TRANSCRIPT @ execute ;

: TURN-ENTRY ( ^agent -- ^JSON:writer ) {: a :}
   a ENTRY s" turn" a AGENT-TURNS @ JSON:WRITE-FIELD-U JSON:WRITE-COMMA ;

: CALL-ENTERED ( ^agent -- ) {: a :}
   a TURN-ENTRY
   s" tool" a AGENT-TOOL @ VEC:BYTES JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" arguments" a AGENT-ARGS @ VEC:BYTES JSON:WRITE-FIELD-S
   a ENTERED ;

: ANSWER-ENTERED ( ^agent -- ) {: a :}
   a TURN-ENTRY
   s" answer" a AGENT-SAID @ VEC:BYTES JSON:WRITE-FIELD-S
   a ENTERED ;

: ENDING-ENTERED ( ^agent -- ) {: a :}
   a ENTRY
   s" ended" a AGENT-LINE @ VEC:BYTES JSON:WRITE-FIELD-S
   a ENTERED ;


\ ---- the window ----

: WINDOW+ ( str ^agent -- ) {: s:str a :}
   s a AGENT-ITEMS @ VEC:APPEND
   a AGENT-ITEMS @ VEC:COUNT a AGENT-ENDS @ VEC:PUSH ! ;

\ Item k of the window.
: ITEM$ ( ^agent n -- str ) {: a k:n :}
   a AGENT-ENDS @ {: e:^ :}
   k 0= if 0 else e k 1- VEC:AT @ then {: from:n :}
   a AGENT-ITEMS @ VEC:BYTES from e k VEC:AT @ from - STR:SLICE ;

\ The note between a cut text's head and tail: n bytes left out.
: NOTE+ ( n ^VEC:vector<u8> -- ) {: n:n v:^ :}
   s\" \n[" v VEC:APPEND  n FMT:INT$ v VEC:APPEND
   s\"  bytes cut here]\n" v VEC:APPEND ;

\ The text's bytes before head and from tail on, the note between them.
: HEAD-TAIL ( str n n ^VEC:vector<u8> -- ) {: s:str head:n tail:n v:^ :}
   v EMPTIED  s 0 head STR:SLICE v VEC:APPEND
   tail head - v NOTE+
   s tail s STR:LEN tail - STR:SLICE v VEC:APPEND ;

\ The tool's text, one past TEXT-CAP kept as its head and its tail, each
\ half of what the note leaves and cut on a UTF-8 boundary, with the note
\ between them; one that is not UTF-8 is replaced by a text saying that.
: CAPPED ( str ^agent -- str ) {: s:str a :}
   s UTF8:VALID? 0= if s" the tool answered a text that is not UTF-8" exit then
   s STR:LEN TEXT-CAP <= if s exit then
   TEXT-CAP BODY-ROOM - 2 / {: half:n :}
   a AGENT-CUT @ {: v:^ :}
   s  s half BOUNDARY  s s STR:LEN half - NEXT-START  v HEAD-TAIL
   v VEC:BYTES ;

\ The text kept as the last the window took.
: KEPT ( str ^agent -- ) AGENT-SAID @ dup EMPTIED VEC:APPEND ;

\ The tool's text appended to the window as the call's output, then entered
\ in the transcript; the flag passes through.
: ANSWERED ( bool str ^agent -- bool ) {: ok:bool s:str a :}
   s a CAPPED {: t:str :}
   t a KEPT
   a AGENT-JW a AGENT-ITEM @ JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" type" s" function_call_output" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" call_id" a AGENT-CALL-ID @ VEC:BYTES JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" output" t JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END JSON:CLOSE
   a AGENT-ITEM @ VEC:BYTES a WINDOW+
   a ANSWER-ENTERED
   ok ;


\ ---- a turn ----

: WRITES ( option<n> -- n )
   MATCH option none OF 0 ENDOF some OF ENDOF ;MATCH ;

\ The rates the turn of n input tokens is billed at.
: BILLED ( ^agent n -- ^rates ) {: a in:n :}
   a AGENT-RATED @ in LONG-LINE > if 1+ then RATE-TABLE ;

\ The price, in pico-dollars, of the tokens of each class at the rates:
\ uncached input, cached, written for 30 minutes and for 12 hours, output.
: PRICE ( n n n n n ^rates -- n ) {: in:n ca:n w30:n w12:n out:n r :}
   in r RATES-INPUT @ *  ca r RATES-CACHED @ * +
   w30 r RATES-WRITE-30M @ * +  w12 r RATES-WRITE-12H @ * +
   out r RATES-OUTPUT @ * + ;

: TALLIED ( n n n n ^agent -- ) {: in:n ca:n w:n out:n a :}
   in a AGENT-LAST-INPUT !  ca a AGENT-LAST-CACHED !
   w a AGENT-LAST-WRITTEN !  out a AGENT-LAST-OUTPUT !
   in a AGENT-INPUT +!  ca a AGENT-CACHED +!
   w a AGENT-WRITTEN +!  out a AGENT-OUTPUT +! ;

\ The last turn's tokens added to the agent's and their price to its spend.
: CHARGED ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   c MODEL:INPUT-TOKENS {: in:n :}
   c MODEL:CACHED-TOKENS {: ca:n :}
   c MODEL:CACHE-WRITE-30M-TOKENS WRITES {: w30:n :}
   c MODEL:CACHE-WRITE-12H-TOKENS WRITES {: w12:n :}
   c MODEL:OUTPUT-TOKENS {: out:n :}
   in ca w30 w12 + out a TALLIED
   in ca - w30 - w12 - ca w30 w12 out a in BILLED PRICE
   a AGENT-SPEND +! ;

\ The purpose set for the call's next request.
: PURPOSED ( ^agent -- ) {: a :}
   a AGENT-PURPOSE @ VEC:BYTES {: p:str :}
   p STR:LEN 0<> if p a AGENT-CALL @ MODEL:PURPOSE! then ;

: WINDOW-ADDED ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   a AGENT-ENDS @ VEC:COUNT 0 ?do a i ITEM$ c MODEL:ITEM+ loop ;

\ The purpose, this run's text and the window built as the call's request.
: BUILT ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   a PURPOSED  c MODEL:PARTS-RESET
   a AGENT-PART @ VEC:BYTES {: t:str :}
   t STR:LEN 0<> if t c MODEL:TEXT+ then
   a WINDOW-ADDED ;

\ The request built and sent and the reply awaited; its tokens are charged
\ however the call ends.
: SENT ( ^agent -- ) {: a :}
   a BUILT
   [: a AGENT-CALL @ MODEL:CHAT drop ;] [: a CHARGED ;] finally ;

\ Whether the item's type is the string.
: TYPED? ( JSON:value str -- bool ) {: v t:str :}
   v s" type" JSON:FIND MATCH option
      none OF false ENDOF
      some OF t JSON:STRING= ENDOF
   ;MATCH ;

: CALL? ( JSON:value -- bool ) s" function_call" TYPED? ;
: COMPACTION? ( JSON:value -- bool ) s" compaction" TYPED? ;

: WINDOW-EMPTIED ( ^agent -- ) {: a :}
   a AGENT-ITEMS @ EMPTIED  a AGENT-ENDS @ 0 VEC:RESIZE ;

: CALL-COPIED ( JSON:value ^agent -- ) {: v a :}
   v s" name" JSON:GET a AGENT-TOOL @ JSON:APPEND-STRING
   v s" call_id" JSON:GET a AGENT-CALL-ID @ JSON:APPEND-STRING
   v s" arguments" JSON:GET a AGENT-ARGS @ JSON:APPEND-STRING ;

\ The item appended to the window, a compaction item in place of the
\ items before it, which it carries; answers whether it was one.
: ITEM-TAKEN ( JSON:value ^agent -- bool ) {: v a :}
   v COMPACTION? {: compacted:bool :}
   compacted if a WINDOW-EMPTIED then
   v JSON:TEXT$ a WINDOW+
   v CALL? if v a CALL-COPIED then
   compacted ;

\ Each item of the reply taken into the window, its one function call's
\ name, id and arguments kept; answers whether the reply compacted.
: TAKEN ( ^agent -- bool ) {: a :}
   a AGENT-TOOL @ EMPTIED  a AGENT-CALL-ID @ EMPTIED
   a AGENT-ARGS @ EMPTIED
   false a AGENT-CALL @ MODEL:OUTPUT$ JSON:PARSE
   [: ( bool JSON:value -- bool ) a ITEM-TAKEN or ;] JSON:EACH ;

: UNKNOWN ( ^agent -- bool str ) {: a :}
   a AGENT-TEXT @ EMPTIED
   s" no tool is named " a SAID a AGENT-TOOL @ VEC:BYTES a SAID
   s" ; the tools are" a SAID
   a TOOL-COUNT 0 ?do s"  " a SAID a i NAME$ a SAID loop
   false a TEXT$ ;

\ The call's tool run and its text appended: the tool's ending when it
\ succeeds, else more.
: TOOL-RUN ( ^agent -- ending ) {: a :}
   a AGENT-TOOL @ VEC:BYTES a TOOL-INDEX {: k:n :}
   k 0< if a UNKNOWN a ANSWERED drop construct ending more exit then
   a AGENT-CTX @ a AGENT-ARGS @ VEC:BYTES
   a k TOOL-OF TOOL-BODY @ execute
   a ANSWERED if a k TOOL-OF TOOL-ENDS @ else construct ending more then ;

: LINE-NEW ( ^agent -- ^VEC:vector<u8> ) AGENT-LINE @ dup EMPTIED ;
: REPORTED ( ^agent -- ) {: a :}
   a AGENT-LINE @ VEC:BYTES a AGENT-REPORT @ execute ;

\ Tokens of input, cached input, input written to the cache and output.
: TOKENS+ ( n n n n ^VEC:vector<u8> -- )
   {: in:n ca:n w:n out:n v:^ :}
   in FMT:INT$ v VEC:APPEND s"  input, " v VEC:APPEND
   ca FMT:INT$ v VEC:APPEND s"  cached, " v VEC:APPEND
   w FMT:INT$ v VEC:APPEND s"  cache-write, " v VEC:APPEND
   out FMT:INT$ v VEC:APPEND s"  output tokens, " v VEC:APPEND ;

\ The last call's tokens and the spend so far.
: LAST-SPENT+ ( ^agent ^VEC:vector<u8> -- ) {: a v:^ :}
   a AGENT-LAST-INPUT @ a AGENT-LAST-CACHED @
   a AGENT-LAST-WRITTEN @ a AGENT-LAST-OUTPUT @ v TOKENS+
   a AGENT-SPEND @ v DOLLARS+ s"  spent" v VEC:APPEND ;

\ The turn's line, which says whether its reply compacted.
: TURN-REPORTED ( bool ^agent -- ) {: compacted:bool a :}
   a LINE-NEW {: v:^ :}
   s" turn " v VEC:APPEND a AGENT-TURNS @ FMT:INT$ v VEC:APPEND
   s"  " v VEC:APPEND a AGENT-TOOL @ VEC:BYTES v VEC:APPEND
   compacted if s" , compacted" v VEC:APPEND then
   s" : " v VEC:APPEND
   a v LAST-SPENT+
   a REPORTED ;

: LIMITED? ( ^agent -- bool ) dup AGENT-SPEND @ swap AGENT-LIMIT @ >= ;

\ More turns, spent once the spend reaches the limit.
: GOING ( ^agent -- turn-input ) {: a :}
   a LIMITED? if construct turn-input spent exit then
   construct turn-input more ;

\ A tool's ending, more going on as GOING says.
: SENSED ( ending ^agent -- turn-input ) {: e a :}
   e MATCH ending
      more OF a GOING ENDOF
      finished OF construct turn-input finished ENDOF
      halted OF construct turn-input halted ENDOF
   ;MATCH ;

: TURN ( ^agent -- turn-input ) {: a :}
   1 a AGENT-TURNS +!
   a SENT  a TAKEN {: compacted:bool :}
   a CALL-ENTERED
   a TOOL-RUN  compacted a TURN-REPORTED  a SENSED ;

\ The ending's line entered in the transcript and reported.
: END-REPORTED ( ^agent -- ) dup ENDING-ENTERED REPORTED ;

\ The ending's line: what ended the run, then its turns, tokens and spend.
: ENDED ( str ^agent -- ) {: what:str a :}
   a LINE-NEW {: v:^ :}
   what v VEC:APPEND s"  after " v VEC:APPEND
   a AGENT-TURNS @ FMT:INT$ v VEC:APPEND
   s"  turns: " v VEC:APPEND
   a AGENT-INPUT @ a AGENT-CACHED @
   a AGENT-WRITTEN @ a AGENT-OUTPUT @ v TOKENS+
   a AGENT-SPEND @ v DOLLARS+ s"  spent" v VEC:APPEND ;

: DONE-ENDED ( ^agent -- ) {: a :}
   construct outcome done a AGENT-ENDED !
   s" done" a ENDED  a END-REPORTED ;

: STOP-ENDED ( ^agent -- ) {: a :}
   construct outcome stopped a AGENT-ENDED !
   s" stopped" a ENDED
   s" ; the reason: " a AGENT-LINE @ VEC:APPEND
   a AGENT-SAID @ VEC:BYTES a AGENT-LINE @ VEC:APPEND
   a END-REPORTED ;

: LIMIT-ENDED ( ^agent -- ) {: a :}
   construct outcome limited a AGENT-ENDED !
   s" limited" a ENDED
   s"  of the " a AGENT-LINE @ VEC:APPEND
   a AGENT-LIMIT @ a AGENT-LINE @ DOLLARS+
   s"  limit" a AGENT-LINE @ VEC:APPEND
   a END-REPORTED ;


\ An agent asks turn after turn until a tool finishes or halts the run, or
\ until the spend after a turn reaches the limit.
FSM:DEFINE TURNING ( ^agent ) stage turn-input
   IN asking  TURN
      more      -   >asking
      finished  -   >done
      halted    -   >stopped
      spent     -   >limited
   FINAL done     DONE-ENDED
   FINAL stopped  STOP-ENDED
   FINAL limited  LIMIT-ENDED
;DEFINE


\ ---- making and freeing an agent ----

: PRICE-REFUSED ( str -- ) {: m:str :}
   REASON:OPEN s" no price is known for model " REASON:APPEND
   m REASON:APPEND
   s" ; the agent prices gpt-6.1-terra, gpt-6-sol and gpt-6-astra"
   REASON:APPEND E-PRICE REASON:STOP ;

: LIMIT-REFUSED ( n -- ) {: limit:n :}
   REASON:OPEN s" a limit of " REASON:APPEND limit FMT:INT$ REASON:APPEND
   s"  micro-dollars; give one above zero" REASON:APPEND
   E-LIMIT REASON:STOP ;

: VECTORS-MADE ( ^agent -- ) {: a :}
   BYTES-NEW a AGENT-SYSTEM !  BYTES-NEW a AGENT-PART !
   BYTES-NEW a AGENT-PURPOSE !  BYTES-NEW a AGENT-TEXTS !
   TOOLS-NEW a AGENT-TOOLS !
   BYTES-NEW a AGENT-ITEMS !  CELLS-NEW a AGENT-ENDS !
   BYTES-NEW a AGENT-ITEM !  BYTES-NEW a AGENT-TOOL !
   BYTES-NEW a AGENT-CALL-ID !  BYTES-NEW a AGENT-ARGS !
   BYTES-NEW a AGENT-TEXT !  BYTES-NEW a AGENT-CUT !
   BYTES-NEW a AGENT-SAID !  BYTES-NEW a AGENT-LINE ! ;

\ The call made, opened and given the model, effort and compaction line;
\ one MODEL:OPEN refuses is freed here, one made is the agent's.
: CALL-MADE ( str str ^agent -- ) {: model:str effort:str a :}
   CALL-MEM-NEW {: c :}
   [: c MODEL:OPEN ;] catch {: code:n :}
   code 0<> if c CALL-MEM-RELEASE code throw then
   c a AGENT-CALL !
   model c MODEL:GENERATION-MODEL!
   effort c MODEL:EFFORT!
   \ Less TEXT-CAP, the most a tool's text adds; the reply's own items,
   \ which nothing bounds, can still take the next request past LONG-LINE.
   LONG-LINE TEXT-CAP - c MODEL:COMPACT-AT! ;

\ The agent's vectors freed.
: VECTORS-FREED ( ^agent -- ) {: a :}
   a AGENT-SYSTEM @ GONE  a AGENT-PART @ GONE
   a AGENT-PURPOSE @ GONE  a AGENT-TEXTS @ GONE
   a AGENT-TOOLS @ GONE
   a AGENT-ITEMS @ GONE  a AGENT-ENDS @ GONE
   a AGENT-ITEM @ GONE  a AGENT-TOOL @ GONE
   a AGENT-CALL-ID @ GONE  a AGENT-ARGS @ GONE
   a AGENT-TEXT @ GONE  a AGENT-CUT @ GONE
   a AGENT-SAID @ GONE  a AGENT-LINE @ GONE ;

\ AWAITs the call when CANCEL marks it, answering what AWAIT throws but the
\ E-CANCELLED the mark asked for, such as a cut record's or put's failure.
: SETTLED ( ^MODEL:call -- n ) {: c :}
   c MODEL:CANCEL 0= if 0 exit then
   [: c MODEL:AWAIT ;] catch  dup MODEL:E-CANCELLED = if drop 0 then ;

\ The call settled and closed whatever SETTLED answers; then SETTLED's
\ code, if any, thrown.
: CLOSED ( ^MODEL:call -- ) {: c :}
   c SETTLED {: code :}  c MODEL:CLOSE
   code 0<> if code throw then ;

\ The call closed by CLOSED, and its record freed even when CLOSED throws.
: CALL-FREED ( ^MODEL:call -- ) {: c :}
   c NULL-PTR = if exit then
   [: c CLOSED ;] [: c CALL-MEM-RELEASE ;] finally ;

\ Whatever the agent made closed and freed, and the agent with it.
: FREED ( ^agent -- ) {: a :}
   [: a AGENT-CALL @ CALL-FREED ;]
   [: a VECTORS-FREED  a AGENT-MEM-RELEASE ;] finally ;

\ The system text and the tools handed to the call.
: PREPARED ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   a AGENT-SYSTEM @ VEC:BYTES {: s:str :}
   s STR:LEN 0<> if s c MODEL:CACHE-SYSTEM! then
   a TOOLS$ c MODEL:TOOLS! ;

public

\ An agent of the model at the effort, whose run ends once a turn brings its
\ spend to the limit, in micro-dollars, and whose tools each get the context.
\ A limit not above zero is E-LIMIT and a model with no price E-PRICE, each
\ stating what it refused; nothing is left made after a throw.
: OPEN ( str str n n -- ^agent )
   {: model:str effort:str limit:n ctx:n :}
   limit 0 <= if limit LIMIT-REFUSED then
   model RATED {: k:n :}
   k 0< if model PRICE-REFUSED then
   AGENT-MEM-NEW {: a :}
   k a AGENT-RATED !  ctx a AGENT-CTX !
   [: ( str -- ) drop ;] a AGENT-TRANSCRIPT !
   limit PICO-PER-MICRO * a AGENT-LIMIT !
   [: a VECTORS-MADE  model effort a CALL-MADE ;] catch {: code:n :}
   code 0<> if a FREED code throw then
   a ;

\ The agent's MODEL call, for the caller's settings before RUN.
: CALL ( ^agent -- ^MODEL:call ) AGENT-CALL @ ;

\ What each of the agent's sends is for, as MODEL:PURPOSE! takes it; a
\ purpose MODEL rejects throws its rejection here.
: PURPOSE! ( str ^agent -- ) {: s:str a :}
   s a AGENT-CALL @ MODEL:PURPOSE!
   a AGENT-PURPOSE @ dup EMPTIED  s swap VEC:APPEND ;

\ Text appended to what every run of the agent's kind shares; a run needs it.
: SYSTEM+ ( str ^agent -- ) AGENT-SYSTEM @ VEC:APPEND ;

\ Text appended to this run's own part, sent after the shared text; a run needs one.
: PART+ ( str ^agent -- ) AGENT-PART @ VEC:APPEND ;

\ A tool of the name, description and JSON schema of its arguments, whose
\ body takes the context and the call's JSON arguments and answers whether
\ it succeeded and its text, and whose success leads to the ending. The
\ texts are copied.
: TOOL+ ( str str str [ n str -- bool str ] ending ^agent -- )
   {: name:str about:str schema:str body ends a :}
   a AGENT-TEXTS @ {: v:^ :}
   a AGENT-TOOLS @ VEC:PUSH {: t :}
   v VEC:COUNT t TOOL-FROM !
   name v VEC:APPEND  v VEC:COUNT t TOOL-NAME-END !
   about v VEC:APPEND  v VEC:COUNT t TOOL-ABOUT-END !
   schema v VEC:APPEND  v VEC:COUNT t TOOL-SCHEMA-END !
   body t TOOL-BODY !  ends t TOOL-ENDS ! ;

\ The word that gets the run's transcript, set before RUN: each call hands it
\ one JSON object with no line end, valid until the word returns.
: TRANSCRIPT! ( [ str -- ] ^agent -- ) AGENT-TRANSCRIPT ! ;

\ The agent's turns run to their outcome, which RUN answers: done, stopped or
\ limited; each turn's line, then the ending's, is handed to the word. A
\ MODEL failure throws, its tokens charged. An agent runs once: after RUN
\ returns or throws, CLOSE it. A task that may be halted CLOSEs it in a
\ finally around RUN: only RUN's task can settle the call a halt left started.
: RUN ( ^agent [ str -- ] -- outcome ) {: a report :}
   report a AGENT-REPORT !
   a PREPARED
   a construct stage asking TURNING
   a AGENT-ENDED @ ;

: TURNS ( ^agent -- n ) AGENT-TURNS @ ;
: INPUT-TOKENS ( ^agent -- n ) AGENT-INPUT @ ;
: CACHED-TOKENS ( ^agent -- n ) AGENT-CACHED @ ;
\ The input tokens written to the cache, for either lifetime.
: CACHE-WRITE-TOKENS ( ^agent -- n ) AGENT-WRITTEN @ ;
: OUTPUT-TOKENS ( ^agent -- n ) AGENT-OUTPUT @ ;
\ The spend so far, in pico-dollars.
: SPEND ( ^agent -- n ) AGENT-SPEND @ ;

: CLOSE ( ^agent -- ) FREED ;

;package
