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
\ a failure's error usually is, then a line of the run's spend, its
\ workers' included, against its limit, "spent $3.320000 of $6.000000". A
\ tool answers whether it succeeded; its success leads to its ending: more
\ turns, finished, or halted, whose report carries the tool's text as its
\ reason. A call naming no tool the agent has is answered with the tools'
\ names, and the run goes on.
\ A reply may be a message that calls no tool (MODEL:TOOL-OPTIONAL!): made to
\ call one, a model that wants to end there can reason on until the provider
\ cuts its reply. A message ends nothing: the window takes the reply, then a
\ user item saying that the work goes on until a tool ends it, and the next
\ turn is asked. Its line says so, "turn 3, no tool called: ...".
\ TRANSCRIPT! gives the caller the run's transcript: each entry, a JSON
\ object, is handed to its word after the agent's context. A call:
\ {"turn":N,"tool":"...","arguments":"..."} before the call's tool runs, the
\ arguments the string the model wrote; {"turn":N,"answer":"..."} with the
\ answer as the window took it, its spend line included;
\ {"turn":N,"message":"..."} with the text of a reply that called no tool;
\ {"ended":"..."} with the ending's line.
\ WORKER+ adds a tool whose body is another agent, so that one model, the
\ lead, can brief a second and judge its work. Each call of it opens a
\ worker of the tool's own model and effort, with the lead's context and
\ what is left of its limit, has the caller's setup give it its texts,
\ tools and call settings, runs it to its outcome, has the caller's answer
\ turn that into the call's answer, and closes it. A worker's lines go to
\ the lead's report word after the tool's name, "NAME: turn 1 ...", and its
\ entries to the lead's transcript word, opening with "worker":"NAME". Its
\ turns and tokens are charged to the lead's WORKERS as they are spent, and
\ the limit holds the lead's own spend and theirs together.
\ The provider compacts a request whose input passes LONG-LINE less
\ TEXT-CAP: its reply opens with a compaction item, which carries the
\ window before it, so the window keeps that item and what follows it, the
\ system text and this run's text staying in front, and the turn's line
\ says it compacted.
\ The provider can cut a reply short of its function call after about 100
\ items of reasoning, with the reason max_messages. Nothing of such a reply
\ enters the window: its turn is counted and charged, its line names the
\ reason, "turn 3, reply cut (max_messages): ...", and the next turn asks the
\ same again. Only the limit bounds how often, so a cut that cost nothing
\ throws; so does the turn after a cut on a call with a journal, which finds
\ the cut there. A reply incomplete for any other reason throws, as MODEL's
\ other failures do.
\ QUOTA! lets a background run wait on its account and retry the same
\ request without repeating a tool or counting an unbilled refusal as a turn.
\ A turn's tokens are charged at OpenAI's Standard-tier prices for the
\ model, each class the reply's usage reports at its own rate: input,
\ cached input, input written to the cache for 30 minutes or for 12 hours,
\ and output; a turn whose input passes LONG-LINE tokens at the
\ long-context rates.
\ Test: src/lib/net/agent-test.f.
\ STORAGE CLASS. CALLER-OWNED: an agent and everything it holds, its call,
\ texts and tools copied in, from OPEN to CLOSE. PROCESS-WIDE: the rate
\ table and the word a worker's call runs, written at load.
require src/lib/error.f
require src/lib/string.f
require src/lib/fmt.f
require src/lib/reason.f
require src/lib/heap.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f
require src/lib/fsm.f
require src/lib/utf8-scalar.f
require src/lib/json.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/adt/option.f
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

\ asking: a turn is due; running: a plain tool's body runs; working: a
\ worker runs; done, stopped, limited and failed: the ending.
ENUM stage asking running working done stopped limited failed ;ENUM
\ A reply by what it calls: a plain tool, a worker tool, a worker tool at
\ the limit, an unknown tool, or none; cut, charged or free; or a failure.
ENUM reply plain worker ungiven unknown message cut free failed ;ENUM
\ What a plain tool's run leads to: its ending, or its failure.
ENUM ran more finished halted failed ;ENUM
\ What a worker's run leads to: more turns, or its failure.
ENUM worked more failed ;ENUM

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

public

\ What some turns used.
STRUCTURE tally DERIVE addr
   FIELD turns n
   FIELD input n                    \ tokens
   FIELD cached n                   \ input tokens read from the cache
   FIELD written n                  \ input tokens written to it
   FIELD output n                   \ tokens
   FIELD spend n                    \ pico-dollars
;STRUCTURE

MUTUAL tool agent
\ A tool: where its name, description and argument schema, and a worker
\ tool's model and effort, end in the agent's texts, each from where the one
\ before ends; then its body and its success's ending, or for a worker tool,
\ whose success leads to more turns, its setup and answer.
STRUCTURE tool OPAQUE DERIVE addr
   FIELD from n
   FIELD name-end n
   FIELD about-end n
   FIELD schema-end n
   FIELD model-end n
   FIELD effort-end n
   FIELD works bool                 \ whether it is a worker tool
   FIELD body [ n str -- bool str ]
   FIELD ends ending
   FIELD setup [ n str ^agent -- bool str ]
   FIELD answer [ n outcome ^agent -- bool str ]
;STRUCTURE
STRUCTURE agent OPAQUE DERIVE addr
   FIELD call ^MODEL:call
   FIELD ctx n                      \ the caller's, given to each tool body and entry
   FIELD report [ str -- ]          \ RUN's caller's, given each line
   FIELD transcript [ n str -- ]    \ the caller's, given the context and each entry
   FIELD quota option<[ n ^MODEL:call -- ]>  \ the optional background wait notice
   FIELD ended outcome              \ the run's, set by its ending
   FIELD lead nullable<agent>       \ the agent a worker works for
   FIELD mark ^VEC:vector<u8>       \ a worker's tool's name, empty for no worker
   FIELD limit n                    \ pico-dollars
   FIELD rated n                    \ the short-context rates' index
   FIELD last tally                 \ the last turn
   FIELD own tally                  \ the agent's own turns
   FIELD compacted n                \ the own turn whose reply last compacted the window, 0 for none
   FIELD workers tally              \ its workers' turns, and their workers'
   FIELD system ^VEC:vector<u8>     \ the text every run of a kind shares
   FIELD part ^VEC:vector<u8>       \ this run's own text
   FIELD purpose ^VEC:vector<u8>    \ what each send is for
   FIELD texts ^VEC:vector<u8>      \ the tools' texts, end to end
   FIELD tools ^VEC:vector<tool>
   FIELD items ^VEC:vector<u8>      \ the window's items, end to end
   FIELD ends ^VEC:vector<n>        \ each item's end in items
   FIELD item ^VEC:vector<u8>       \ an item, the tools, an entry or a worker's line
   FIELD tool ^VEC:vector<u8>       \ the last function call's name,
   FIELD call-id ^VEC:vector<u8>    \ its id
   FIELD args ^VEC:vector<u8>       \ and its arguments
   FIELD text ^VEC:vector<u8>       \ an unknown tool's answer, or a message's text
   FIELD cut ^VEC:vector<u8>        \ a tool's cut text, then the call's output
   FIELD said ^VEC:vector<u8>       \ the last tool text the window took
   FIELD line ^VEC:vector<u8>       \ a line for report
   FIELD digest ^VEC:vector<u8>     \ DIGEST$'s: the tools, then the digest
   FIELD fault n                    \ the code a turn or the settling last caught
   FIELD why ^VEC:vector<u8>        \ and the text its throw stated
   FIELD jw JSON:writer
;STRUCTURE
;MUTUAL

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

: MODEL$ ( ^agent n -- str ) {: a k:n :}
   a k TOOL-OF {: t :}
   a t TOOL-SCHEMA-END @ t TOOL-MODEL-END @ TEXT-AT ;

: EFFORT$ ( ^agent n -- str ) {: a k:n :}
   a k TOOL-OF {: t :}
   a t TOOL-MODEL-END @ t TOOL-EFFORT-END @ TEXT-AT ;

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

\ The tools offered, as OpenAI's strict function tools, into the vector.
: TOOLS$ ( ^VEC:vector<u8> ^agent -- str ) {: v:^ a :}
   a AGENT-JW v JSON:OPEN
   JSON:WRITE-ARRAY-START
   a TOOL-COUNT 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      a i TOOL-WRITTEN
   loop
   JSON:WRITE-ARRAY-END JSON:CLOSE
   v VEC:BYTES ;

32 constant DIGEST-LEN              \ the bytes of a SHA-256
64 constant HEX-LEN                 \ and of its hex

\ The scratch bytes hold the context, then the digest; the tools are fed from
\ the digest vector before its hex replaces them.
: DIGESTED ( ^agent ^u8 NUMBER:alloc-byte-len -- ) drop {: a ctx:^ :}
   ctx SHA256-CTX-BYTES + {: dg:^ :}
   a AGENT-DIGEST @ {: v:^ :}
   ctx SHA256-BEGIN
   ctx a AGENT-SYSTEM @ VEC:BYTES SHA256-FEED
   ctx v a TOOLS$ SHA256-FEED
   ctx dg SHA256-END
   v EMPTIED
   dg v HEX-LEN VEC:EXTEND SPAN:$ STR:DATA SHA256>HEX ;


\ ---- the transcript ----

: MARK$ ( ^agent -- str ) AGENT-MARK @ VEC:BYTES ;

\ An entry of the transcript, one JSON object, opened in the item vector,
\ a worker's with its mark.
: ENTRY ( ^agent -- ^JSON:writer ) {: a :}
   a AGENT-JW a AGENT-ITEM @ JSON:OPEN JSON:WRITE-OBJECT-START
   a MARK$ STR:LEN 0= if exit then
   s" worker" a MARK$ JSON:WRITE-FIELD-S JSON:WRITE-COMMA ;

\ The entry ended and handed to the transcript's word with the context.
: ENTERED ( ^JSON:writer ^agent -- ) {: a :}
   JSON:WRITE-OBJECT-END JSON:CLOSE
   a AGENT-CTX @ a AGENT-ITEM @ VEC:BYTES
   a AGENT-TRANSCRIPT @ execute ;

: TURN-ENTRY ( ^agent -- ^JSON:writer ) {: a :}
   a ENTRY s" turn" a AGENT-OWN AGENT-TALLY:TURNS @ JSON:WRITE-FIELD-U JSON:WRITE-COMMA ;

: CALL-ENTERED ( ^agent -- ) {: a :}
   a TURN-ENTRY
   s" tool" a AGENT-TOOL @ VEC:BYTES JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" arguments" a AGENT-ARGS @ VEC:BYTES JSON:WRITE-FIELD-S
   a ENTERED ;

: ANSWER-ENTERED ( str ^agent -- ) {: s:str a :}
   a TURN-ENTRY
   s" answer" s JSON:WRITE-FIELD-S
   a ENTERED ;

: MESSAGE-ENTERED ( ^agent -- ) {: a :}
   a TURN-ENTRY
   s" message" a TEXT$ JSON:WRITE-FIELD-S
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

\ The agent's own spend and its workers', which the limit holds together.
: WHOLE-SPEND ( ^agent -- n ) {: a :}
   a AGENT-OWN AGENT-TALLY:SPEND @  a AGENT-WORKERS AGENT-TALLY:SPEND @ + ;

\ The kept text, then a line of the whole spend against the limit.
: SPEND-ADDED ( ^agent -- str ) {: a :}
   a AGENT-CUT @ {: v:^ :}
   v EMPTIED  a AGENT-SAID @ VEC:BYTES v VEC:APPEND
   s\" \nspent " v VEC:APPEND  a WHOLE-SPEND v DOLLARS+
   s"  of " v VEC:APPEND  a AGENT-LIMIT @ v DOLLARS+
   v VEC:BYTES ;

\ The tool's text kept, then, with the spend line, appended to the window as
\ the call's output and entered in the transcript; the flag passes through.
: ANSWERED ( bool str ^agent -- bool ) {: ok:bool s:str a :}
   s a CAPPED a KEPT
   a SPEND-ADDED {: t:str :}
   a AGENT-JW a AGENT-ITEM @ JSON:OPEN
   JSON:WRITE-OBJECT-START
   s" type" s" function_call_output" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" call_id" a AGENT-CALL-ID @ VEC:BYTES JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" output" t JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END JSON:CLOSE
   a AGENT-ITEM @ VEC:BYTES a WINDOW+
   t a ANSWER-ENTERED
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

\ The last reply's turn, its tokens and their price, as the last tally.
: METERED ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   c MODEL:INPUT-TOKENS {: in:n :}
   c MODEL:CACHED-TOKENS {: ca:n :}
   c MODEL:CACHE-WRITE-30M-TOKENS WRITES {: w30:n :}
   c MODEL:CACHE-WRITE-12H-TOKENS WRITES {: w12:n :}
   c MODEL:OUTPUT-TOKENS {: out:n :}
   a AGENT-LAST {: t :}
   1 t AGENT-TALLY:TURNS !
   in t AGENT-TALLY:INPUT !  ca t AGENT-TALLY:CACHED !
   w30 w12 + t AGENT-TALLY:WRITTEN !  out t AGENT-TALLY:OUTPUT !
   in ca - w30 - w12 - ca w30 w12 out a in BILLED PRICE
   t AGENT-TALLY:SPEND ! ;

\ The first tally added to the second.
: TALLIED ( ^tally ^tally -- ) {: t sum :}
   t AGENT-TALLY:TURNS @ sum AGENT-TALLY:TURNS +!
   t AGENT-TALLY:INPUT @ sum AGENT-TALLY:INPUT +!
   t AGENT-TALLY:CACHED @ sum AGENT-TALLY:CACHED +!
   t AGENT-TALLY:WRITTEN @ sum AGENT-TALLY:WRITTEN +!
   t AGENT-TALLY:OUTPUT @ sum AGENT-TALLY:OUTPUT +!
   t AGENT-TALLY:SPEND @ sum AGENT-TALLY:SPEND +! ;

\ A worker's turn added to its lead's workers, and on to that one's lead.
: LEAD-CHARGED ( ^tally nullable<agent> -- )
   MATCH nullable
      none OF drop ENDOF
      some OF {: t lead :}
         t lead AGENT-WORKERS TALLIED
         t lead AGENT-LEAD @ RECURSE
      ENDOF
   ;MATCH ;

\ The last turn added to the agent's own and to the leads' above it.
: CHARGE ( ^agent -- ) {: a :}
   a AGENT-LAST a AGENT-OWN TALLIED
   a AGENT-LAST a AGENT-LEAD @ LEAD-CHARGED ;

: CHARGED ( ^agent -- ) dup METERED CHARGE ;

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

\ Keeps n, a code just caught, and the text its throw stated, which
\ REASON:TEXT$ answers only until the task's next throw.
: FAULT! ( n ^agent -- ) {: code:n a :}
   code REASON:TEXT$ {: t:str :}
   code a AGENT-FAULT !
   a AGENT-WHY @ {: v:^ :}
   v EMPTIED  t v VEC:APPEND ;

\ The agent's fault thrown again with its text.
: FAILED ( ^agent -- ) {: a :}
   a AGENT-WHY @ VEC:BYTES a AGENT-FAULT @ REASON:THROW ;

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

\ Whether the reply taken called a tool.
: CALLED? ( ^agent -- bool ) AGENT-CALL-ID @ VEC:COUNT 0<> ;

\ The texts of a message's parts appended to the agent's text.
: MESSAGE-SAID ( JSON:value ^agent -- ) {: v a :}
   v s" message" TYPED? 0= if exit then
   v s" content" JSON:GET
   [: s" text" JSON:GET a AGENT-TEXT @ JSON:APPEND-STRING ;] JSON:EACH ;

: GO-ON$ ( -- str )
   s\" {\"role\":\"user\",\"content\":\"No tool was called. The work goes on until a tool ends it: call a tool.\"}" ;

\ The messages of a reply that called no tool entered in the transcript, and
\ the user item that asks for a call appended to the window.
: MESSAGE-ANSWERED ( ^agent -- ) {: a :}
   a AGENT-TEXT @ EMPTIED
   a AGENT-CALL @ MODEL:OUTPUT$ JSON:PARSE [: a MESSAGE-SAID ;] JSON:EACH
   a MESSAGE-ENTERED
   GO-ON$ a WINDOW+ ;

: UNKNOWN ( ^agent -- bool str ) {: a :}
   a AGENT-TEXT @ EMPTIED
   s" no tool is named " a SAID a AGENT-TOOL @ VEC:BYTES a SAID
   s" ; the tools are" a SAID
   a TOOL-COUNT 0 ?do s"  " a SAID a i NAME$ a SAID loop
   false a TEXT$ ;

\ The index of the tool the reply called, -1 for none the agent has.
: CALLED-TOOL ( ^agent -- n ) dup AGENT-TOOL @ VEC:BYTES swap TOOL-INDEX ;

: LINE-NEW ( ^agent -- ^VEC:vector<u8> ) AGENT-LINE @ dup EMPTIED ;

\ The line, a worker's after its mark.
: LINE$ ( ^agent -- str ) {: a :}
   a MARK$ STR:LEN 0= if a AGENT-LINE @ VEC:BYTES exit then
   a AGENT-ITEM @ {: v:^ :}
   v EMPTIED  a MARK$ v VEC:APPEND  s" : " v VEC:APPEND
   a AGENT-LINE @ VEC:BYTES v VEC:APPEND
   v VEC:BYTES ;

: REPORTED ( ^agent -- ) dup LINE$ swap AGENT-REPORT @ execute ;

\ The tally's tokens of input, cached input, input written to the cache and
\ output.
: TOKENS+ ( ^tally ^VEC:vector<u8> -- ) {: t v:^ :}
   t AGENT-TALLY:INPUT @ FMT:INT$ v VEC:APPEND s"  input, " v VEC:APPEND
   t AGENT-TALLY:CACHED @ FMT:INT$ v VEC:APPEND s"  cached, " v VEC:APPEND
   t AGENT-TALLY:WRITTEN @ FMT:INT$ v VEC:APPEND
   s"  cache-write, " v VEC:APPEND
   t AGENT-TALLY:OUTPUT @ FMT:INT$ v VEC:APPEND
   s"  output tokens, " v VEC:APPEND ;

: SPENT+ ( ^tally ^VEC:vector<u8> -- ) {: t v:^ :}
   t AGENT-TALLY:SPEND @ v DOLLARS+  s"  spent" v VEC:APPEND ;

\ The turn's line opened with its number.
: TURN-LINE ( ^agent -- ^VEC:vector<u8> ) {: a :}
   a LINE-NEW {: v:^ :}
   s" turn " v VEC:APPEND
   a AGENT-OWN AGENT-TALLY:TURNS @ FMT:INT$ v VEC:APPEND
   v ;

\ The turn's line ended with its tokens and the agent's own spend so far,
\ and reported.
: LINE-ENDED ( ^agent -- ) {: a :}
   a AGENT-LINE @ {: v:^ :}
   s" : " v VEC:APPEND
   a AGENT-LAST v TOKENS+  a AGENT-OWN v SPENT+
   a REPORTED ;

\ Whether the reply of the agent's last own turn compacted the window.
: COMPACTING? ( ^agent -- bool ) {: a :}
   a AGENT-COMPACTED @ a AGENT-OWN AGENT-TALLY:TURNS @ = ;

\ The line of a turn whose reply was whole: the tool it called, or that it
\ called none, and whether it compacted.
: TURN-REPORTED ( ^agent -- ) {: a :}
   a TURN-LINE {: v:^ :}
   a CALLED? if s"  " v VEC:APPEND a AGENT-TOOL @ VEC:BYTES
   else s" , no tool called" then v VEC:APPEND
   a COMPACTING? if s" , compacted" v VEC:APPEND then
   a LINE-ENDED ;

\ The line of a turn whose reply was cut, and the provider's reason.
: CUT-REPORTED ( ^agent -- ) {: a :}
   a TURN-LINE {: v:^ :}
   s" , reply cut (" v VEC:APPEND
   a AGENT-CALL @ MODEL:INCOMPLETE-REASON$ v VEC:APPEND
   s" )" v VEC:APPEND
   a LINE-ENDED ;

: LEFT ( ^agent -- n ) dup AGENT-LIMIT @ swap WHOLE-SPEND - ;
: LIMITED? ( ^agent -- bool ) LEFT 0 <= ;

\ The whole reply taken into the window and its call entered, as the reply
\ by what it called.
: WHOLE ( ^agent -- reply ) {: a :}
   a TAKEN if a AGENT-OWN AGENT-TALLY:TURNS @ a AGENT-COMPACTED ! then
   a CALLED? 0= if construct reply message exit then
   a CALL-ENTERED
   a CALLED-TOOL {: k:n :}
   k 0< if construct reply unknown exit then
   a k TOOL-OF TOOL-WORKS @ 0= if construct reply plain exit then
   a LIMITED? if construct reply ungiven exit then
   construct reply worker ;

\ A quota refusal billed no logical turn when no tokens were used.
: QUOTA-CHARGED ( ^agent -- ) {: a :}
   a METERED  a AGENT-LAST {: t :}
   t AGENT-TALLY:INPUT @ t AGENT-TALLY:OUTPUT @ or
   t AGENT-TALLY:CACHED @ or t AGENT-TALLY:WRITTEN @ or 0<> if
      a CHARGE
   then ;

: SENT ( ^agent -- n ) {: a :}
   0 a AGENT-FAULT !
   [: [: a AGENT-CALL @ MODEL:CHAT drop ;] catch
      dup 0<> if dup a FAULT! then ;]
   [: a AGENT-FAULT @ MODEL:E-QUOTA = if a QUOTA-CHARGED
      else a CHARGED then ;] finally ;


\ The idle model call retains the failed input; retry the request, never
\ the prior tool or the agent run. The notice is given before parking.
: ASK-QUOTA ( ^agent [ n ^MODEL:call -- ] -- ) {: a notice :}
   begin a SENT {: code:n :}
      code 0= if exit then
      code MODEL:E-QUOTA <> a LIMITED? or if a FAILED then
      a AGENT-CALL @ {: c :}
      a AGENT-CTX @ c notice execute
      c MODEL:QUOTA-WAIT  a PURPOSED
   again ;

\ The request built and sent and the reply awaited, its tokens charged
\ however the call ends; a failure throws.
: ASK ( ^agent -- reply ) {: a :}
   a BUILT
   a AGENT-QUOTA @ MATCH option
      none OF [: a AGENT-CALL @ MODEL:CHAT drop ;] [: a CHARGED ;] finally ENDOF
      some OF a swap ASK-QUOTA ENDOF
   ;MATCH
   a WHOLE ;

\ The caught failure as a reply: E-INCOMPLETE at max_messages is cut when
\ charged and recorded, free when it cost nothing; any other is failed.
: CUT-SENSED ( n ^agent -- reply ) {: code:n a :}
   a AGENT-CALL @ {: c :}
   code MODEL:E-INCOMPLETE <> if construct reply failed exit then
   c MODEL:INCOMPLETE-REASON$ s" max_messages" STR:= 0= if
      construct reply failed exit
   then
   a AGENT-LAST AGENT-TALLY:SPEND @ 0 <= if construct reply free exit then
   c MODEL:RECORD-FAULT 0<> if construct reply failed exit then
   construct reply cut ;

: ASKED ( ^agent -- reply ) {: a :}
   [: a ASK ;] catch {: r code:n :}
   code 0= if r exit then
   code a FAULT!  code a CUT-SENSED ;

\ A tool's ending as what its run leads to.
: >RAN ( ending -- ran )
   MATCH ending
      more OF construct ran more ENDOF
      finished OF construct ran finished ENDOF
      halted OF construct ran halted ENDOF
   ;MATCH ;

\ The plain tool the reply called run, its text answered and the turn
\ reported: its ending when it succeeded, else more.
: BODY-RUN ( ^agent -- ran ) {: a :}
   a a CALLED-TOOL TOOL-OF {: t :}
   a AGENT-CTX @ a AGENT-ARGS @ VEC:BYTES t TOOL-BODY @ execute
   a ANSWERED  a TURN-REPORTED
   if t TOOL-ENDS @ >RAN else construct ran more then ;

: BODY-RAN ( ^agent -- ran ) {: a :}
   [: a BODY-RUN ;] catch {: r code:n :}
   code 0= if r exit then
   code a FAULT!  construct ran failed ;

\ The called worker run as the call's body: more, or failed for a throw;
\ deferred, as a worker runs the turns that call it.
defer WORKED ( ^agent -- worked )

\ A worker tool called with the spend at the limit: no worker runs.
: UNGIVEN ( ^agent -- ) {: a :}
   false s" the spending limit is reached; no worker ran" a ANSWERED drop
   a TURN-REPORTED ;

: UNKNOWN-ANSWERED ( ^agent -- ) {: a :}
   a UNKNOWN a ANSWERED drop  a TURN-REPORTED ;

: MESSAGE-TAKEN ( ^agent -- ) dup MESSAGE-ANSWERED TURN-REPORTED ;

\ After a turn that ends nothing: another, until the spend is at the limit.
: GOING ( ^agent -- stage )
   LIMITED? if construct stage limited else construct stage asking then ;

\ The ending's line entered in the transcript and reported.
: END-REPORTED ( ^agent -- ) dup ENDING-ENTERED REPORTED ;

\ The tally's turns, tokens and spend.
: TALLY+ ( ^tally ^VEC:vector<u8> -- ) {: t v:^ :}
   t AGENT-TALLY:TURNS @ FMT:INT$ v VEC:APPEND  s"  turns: " v VEC:APPEND
   t v TOKENS+  t v SPENT+ ;

\ The workers' tally and the whole spend, when a worker took a turn.
: WORKERS+ ( ^agent ^VEC:vector<u8> -- ) {: a v:^ :}
   a AGENT-WORKERS AGENT-TALLY:TURNS @ 0= if exit then
   s" ; its workers " v VEC:APPEND  a AGENT-WORKERS v TALLY+
   s" ; " v VEC:APPEND  a WHOLE-SPEND v DOLLARS+  s"  in all" v VEC:APPEND ;

\ The ending's line: what ended the run, then its turns, tokens and spend,
\ and its workers'.
: ENDED ( str ^agent -- ) {: what:str a :}
   a LINE-NEW {: v:^ :}
   what v VEC:APPEND s"  after " v VEC:APPEND
   a AGENT-OWN v TALLY+  a v WORKERS+ ;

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


\ A failure ends the run failed, which throws it; a halt is no input, as no
\ catch sees it.
FSM:DEFINE TURNING ( ^agent ) stage reply
   IN asking  ASKED
      plain    -                 >running
      worker   -                 >working
      ungiven  UNGIVEN           >limited
      unknown  UNKNOWN-ANSWERED  GOING
      message  MESSAGE-TAKEN     GOING
      cut      CUT-REPORTED      GOING
      free     -                 >failed
      failed   -                 >failed
   IN running  BODY-RAN ( ran )
      more      -  GOING
      finished  -  >done
      halted    -  >stopped
      failed    -  >failed
   IN working  WORKED ( worked )
      more      -  GOING
      failed    -  >failed
   FINAL done     DONE-ENDED
   FINAL stopped  STOP-ENDED
   FINAL limited  LIMIT-ENDED
   FINAL failed   FAILED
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
   BYTES-NEW a AGENT-MARK !
   BYTES-NEW a AGENT-SYSTEM !  BYTES-NEW a AGENT-PART !
   BYTES-NEW a AGENT-PURPOSE !  BYTES-NEW a AGENT-TEXTS !
   TOOLS-NEW a AGENT-TOOLS !
   BYTES-NEW a AGENT-ITEMS !  CELLS-NEW a AGENT-ENDS !
   BYTES-NEW a AGENT-ITEM !  BYTES-NEW a AGENT-TOOL !
   BYTES-NEW a AGENT-CALL-ID !  BYTES-NEW a AGENT-ARGS !
   BYTES-NEW a AGENT-TEXT !  BYTES-NEW a AGENT-CUT !
   BYTES-NEW a AGENT-SAID !  BYTES-NEW a AGENT-LINE !
   BYTES-NEW a AGENT-DIGEST !  BYTES-NEW a AGENT-WHY ! ;

\ The call made, opened and given the model, effort and compaction line;
\ one MODEL:OPEN refuses is freed here, one made is the agent's.
: CALL-MADE ( str str ^agent -- ) {: model:str effort:str a :}
   CALL-MEM-NEW {: c :}
   [: c MODEL:OPEN ;] catch {: code:n :}
   code 0<> if c CALL-MEM-RELEASE code throw then
   c a AGENT-CALL !
   model c MODEL:GENERATION-MODEL!
   effort c MODEL:EFFORT!
   \ Less TEXT-CAP, the most a tool's text adds; the spend line after it and
   \ the reply's unbounded items can take the next request past LONG-LINE.
   LONG-LINE TEXT-CAP - c MODEL:COMPACT-AT! ;

\ The agent's vectors freed.
: VECTORS-FREED ( ^agent -- ) {: a :}
   a AGENT-MARK @ GONE
   a AGENT-SYSTEM @ GONE  a AGENT-PART @ GONE
   a AGENT-PURPOSE @ GONE  a AGENT-TEXTS @ GONE
   a AGENT-TOOLS @ GONE
   a AGENT-ITEMS @ GONE  a AGENT-ENDS @ GONE
   a AGENT-ITEM @ GONE  a AGENT-TOOL @ GONE
   a AGENT-CALL-ID @ GONE  a AGENT-ARGS @ GONE
   a AGENT-TEXT @ GONE  a AGENT-CUT @ GONE
   a AGENT-SAID @ GONE  a AGENT-LINE @ GONE
   a AGENT-DIGEST @ GONE  a AGENT-WHY @ GONE ;

\ marking: CANCEL marks a call still started; awaiting: AWAIT lands the
\ marked call; closed and faulted: CLOSE frees it.
ENUM settle marking awaiting closed faulted ;ENUM
\ CANCEL's answer: nothing to mark, or marked.
ENUM mark clear marked ;ENUM
\ AWAIT's end: returned or E-CANCELLED, as the mark asked, or another
\ fault, such as a cut record's or put's.
ENUM await cancelled faulted ;ENUM

: MARKED ( ^agent -- mark )
   AGENT-CALL @ MODEL:CANCEL if construct mark marked exit then
   construct mark clear ;

: AWAITED ( ^agent -- await ) {: a :}
   [: a AGENT-CALL @ MODEL:AWAIT ;] catch {: code:n :}
   code 0= if construct await cancelled exit then
   code a FAULT!
   code MODEL:E-CANCELLED = if construct await cancelled exit then
   construct await faulted ;

: CALL-CLOSED ( ^agent -- ) AGENT-CALL @ MODEL:CLOSE ;

\ The call closed, then AWAIT's fault thrown with its text; a failure of
\ CLOSE's own is thrown in its place.
: CALL-FAULTED ( ^agent -- ) dup CALL-CLOSED FAILED ;

\ A call the agent is done with, a halt's included, settled so that
\ MODEL:CLOSE never meets it started.
FSM:DEFINE SETTLING ( ^agent ) settle mark
   IN marking  MARKED
      clear   -  >closed
      marked  -  >awaiting
   IN awaiting  AWAITED ( await )
      cancelled  -  >closed
      faulted    -  >faulted
   FINAL closed   CALL-CLOSED
   FINAL faulted  CALL-FAULTED
;DEFINE

\ The call's record freed, none when MADE made no call.
: CALL-RELEASED ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   c NULL-PTR = if exit then
   c CALL-MEM-RELEASE ;

\ The call settled, none when MADE made no call.
: CALL-SETTLED ( ^agent -- ) {: a :}
   a AGENT-CALL @ NULL-PTR = if exit then
   a construct settle marking SETTLING ;

\ The call settled, then whatever the agent made freed, and the agent with
\ it, however settling ends.
: FREED ( ^agent -- ) {: a :}
   [: a CALL-SETTLED ;]
   [: a CALL-RELEASED  a VECTORS-FREED  a AGENT-MEM-RELEASE ;] finally ;

\ The system text and the tools handed to the call.
: PREPARED ( ^agent -- ) {: a :}
   a AGENT-CALL @ {: c :}
   a AGENT-SYSTEM @ VEC:BYTES {: s:str :}
   s STR:LEN 0<> if s c MODEL:CACHE-SYSTEM! then
   a AGENT-ITEM @ a TOOLS$ c MODEL:TOOLS!  c MODEL:TOOL-OPTIONAL! ;

\ The model's index in the rate table; one with no price is E-PRICE.
: PRICED ( str -- n ) {: model:str :}
   model RATED  dup 0< if model PRICE-REFUSED then ;

\ An agent of the model, effort, limit in pico-dollars and context.
: MADE ( str str n n -- ^agent )
   {: model:str effort:str limit:n ctx:n :}
   model PRICED {: k:n :}
   AGENT-MEM-NEW {: a :}
   k a AGENT-RATED !  ctx a AGENT-CTX !  limit a AGENT-LIMIT !
   0 a AGENT-COMPACTED !
   [: ( n str -- ) drop drop ;] a AGENT-TRANSCRIPT !
   OPTION:NONE a AGENT-QUOTA !
   [: a VECTORS-MADE  model effort a CALL-MADE ;] catch {: code:n :}
   code 0<> if a FREED code throw then
   a ;

\ The agent's turns run to their outcome.
: RAN ( ^agent -- outcome ) {: a :}
   a PREPARED
   a construct stage asking TURNING
   a AGENT-ENDED @ ;


\ ---- a worker ----

\ The worker's mark: tool k's name, after the lead's own mark if it has one.
: WORKER-MARKED ( ^agent n ^agent -- ) {: a k:n w :}
   w AGENT-MARK @ {: v:^ :}
   a MARK$ STR:LEN 0<> if a MARK$ v VEC:APPEND s" : " v VEC:APPEND then
   a k NAME$ v VEC:APPEND ;

\ The worker of tool k put under the lead, which its turns, lines and
\ entries go to.
: JOINED ( ^agent n ^agent -- ) {: a k:n w :}
   a NULLABLE:SOME w AGENT-LEAD !
   a AGENT-REPORT @ w AGENT-REPORT !
   a AGENT-TRANSCRIPT @ w AGENT-TRANSCRIPT !
   a k w WORKER-MARKED ;

\ The worker given what the call asks by tool k's setup, which answers
\ false and a text when it refuses the arguments.
: SET-UP ( ^agent n ^agent -- bool str ) {: a k:n w :}
   a AGENT-CTX @ a AGENT-ARGS @ VEC:BYTES w
   a k TOOL-OF TOOL-SETUP @ execute ;

\ The worker set up, joined to the lead and run, and tool k's answer of its
\ outcome, or setup's refusal.
: WORKER-RUN ( ^agent n ^agent -- bool str ) {: a k:n w :}
   a k w SET-UP {: ok:bool why:str :}
   ok 0= if false why exit then
   a k w JOINED
   a AGENT-CTX @ w RAN w
   a k TOOL-OF TOOL-ANSWER @ execute ;

\ WORKER-SENSED's body: the called worker run and freed, its answer
\ appended first, as the answer's text may be the worker's.
: WORKER-CALLED ( ^agent -- worked ) {: a :}
   a CALLED-TOOL {: k:n :}
   a k MODEL$ a k EFFORT$ a LEFT a AGENT-CTX @ MADE {: w :}
   [: a k w WORKER-RUN a ANSWERED drop ;] [: w FREED ;] finally
   a TURN-REPORTED  construct worked more ;

: WORKER-SENSED ( ^agent -- worked ) {: a :}
   [: a WORKER-CALLED ;] catch {: r code:n :}
   code 0= if r exit then
   code a FAULT!  construct worked failed ;

: WORKED! ( -- ) [: WORKER-SENSED ;] is WORKED ;
WORKED!


\ ---- adding a tool ----

\ A tool of the name, description and schema, copied, pushed on the agent's.
: TOOL-NEW ( str str str ^agent -- ^tool )
   {: name:str about:str schema:str a :}
   a AGENT-TEXTS @ {: v:^ :}
   a AGENT-TOOLS @ VEC:PUSH {: t :}
   v VEC:COUNT t TOOL-FROM !
   name v VEC:APPEND  v VEC:COUNT t TOOL-NAME-END !
   about v VEC:APPEND  v VEC:COUNT t TOOL-ABOUT-END !
   schema v VEC:APPEND  v VEC:COUNT t TOOL-SCHEMA-END !
   t ;

public

\ An agent of the model at the effort, whose run ends once a turn brings its
\ spend, its workers' included, to the limit, in micro-dollars, and whose
\ tools each get the context.
\ A limit not above zero is E-LIMIT and a model with no price E-PRICE, each
\ stating what it refused; nothing is left made after a throw.
: OPEN ( str str n n -- ^agent )
   {: model:str effort:str limit:n ctx:n :}
   limit 0 <= if limit LIMIT-REFUSED then
   model effort limit PICO-PER-MICRO * ctx MADE ;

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
   name about schema a TOOL-NEW {: t :}
   false t TOOL-WORKS !
   body t TOOL-BODY !  ends t TOOL-ENDS ! ;

\ The SHA-256, in lowercase hex, of the system text then the tools as a send
\ writes them, PART+'s text left out; it lasts until the next DIGEST$ or CLOSE.
: DIGEST$ ( ^agent -- str ) {: a :}
   a SHA256-CTX-BYTES DIGEST-LEN + MEM:BYTES-ALLOC-LEN
   [: DIGESTED ;] MEM:WITH-BYTES
   a AGENT-DIGEST @ VEC:BYTES ;

\ A tool of the name, description and JSON schema of its arguments, whose body
\ is a worker of the agent, its lead: an agent of the model at the effort,
\ opened at each call with the lead's context and what is left of its limit,
\ and closed however the call ends. A call whose own turn reached the limit
\ opens none and runs neither setup nor answer. setup takes the context, the
\ call's JSON arguments and the worker, gives it its call settings, texts and
\ tools, and answers true and a text nobody reads, or false and the text that
\ refuses the arguments: that text is the failed call's answer, and no worker
\ runs. answer takes the context, the worker's outcome and the worker, whose
\ LAST-ANSWER is its reason when it stopped, and answers whether the call
\ succeeded and its text. Either way the lead goes on, unless the spend has
\ reached the limit. The texts are copied; a model with no price is E-PRICE.
: WORKER+
   ( str str str str str [ n str ^agent -- bool str ]
     [ n outcome ^agent -- bool str ] ^agent -- )
   {: name:str about:str schema:str model:str effort:str setup answer a :}
   model PRICED drop
   name about schema a TOOL-NEW {: t :}
   a AGENT-TEXTS @ {: v:^ :}
   model v VEC:APPEND  v VEC:COUNT t TOOL-MODEL-END !
   effort v VEC:APPEND  v VEC:COUNT t TOOL-EFFORT-END !
   true t TOOL-WORKS !  construct ending more t TOOL-ENDS !
   setup t TOOL-SETUP !  answer t TOOL-ANSWER ! ;

\ The word that gets the run's transcript, set before RUN: each call hands it
\ the agent's context, a worker's its lead's, then one JSON object with no
\ line end, valid until the word returns.
: TRANSCRIPT! ( [ n &str -- ] ^agent -- ) AGENT-TRANSCRIPT ! ;

\ A background caller may opt in to wait for exhausted account credits.
\ The notice gets the caller context and the idle model call after each
\ typed refusal, before the shared account gate parks the same request.
\ It must leave the model call and its retained input unchanged.
\ With no notice installed, RUN throws E-QUOTA as for any other fault.
: QUOTA! ( [ n ^MODEL:call -- ] ^agent -- )
   swap OPTION:SOME swap AGENT-QUOTA ! ;

\ The agent's turns run to their outcome, which RUN answers: done, stopped or
\ limited; each turn's line, then the ending's, is handed to the word. A
\ failed MODEL call, a worker's too, throws with its tokens charged, unless
\ QUOTA! waits out the account within the spending limit. A stop hook's
\ code passes on, the call idle; a cut reply is asked again.
\ An agent runs once: after RUN returns or throws, CLOSE it. A task that may
\ be halted CLOSEs it in a finally around RUN: only RUN's task can settle the
\ call a halt left started.
: RUN ( ^agent [ &str -- ] -- outcome ) {: a report :}
   report a AGENT-REPORT !  a RAN ;

\ The text the last tool answered, cut as the window took it, without the
\ spend line: a stopped run's reason. It lasts until the next turn or CLOSE.
: LAST-ANSWER ( ^agent -- str ) AGENT-SAID @ VEC:BYTES ;

\ The agent's own turns, their tokens and their spend, no worker's among them.
: TURNS ( ^agent -- n ) AGENT-OWN AGENT-TALLY:TURNS @ ;
: INPUT-TOKENS ( ^agent -- n ) AGENT-OWN AGENT-TALLY:INPUT @ ;
: CACHED-TOKENS ( ^agent -- n ) AGENT-OWN AGENT-TALLY:CACHED @ ;
\ The input tokens written to the cache, for either lifetime.
: CACHE-WRITE-TOKENS ( ^agent -- n ) AGENT-OWN AGENT-TALLY:WRITTEN @ ;
: OUTPUT-TOKENS ( ^agent -- n ) AGENT-OWN AGENT-TALLY:OUTPUT @ ;
\ The spend so far, in pico-dollars.
: SPEND ( ^agent -- n ) AGENT-OWN AGENT-TALLY:SPEND @ ;

\ The agent's own turn whose reply last compacted its window, 0 where none
\ has: from that turn on, the window holds no tool text of a turn before it.
: COMPACTED-TURN ( ^agent -- n ) AGENT-COMPACTED @ ;

\ What its workers' turns used so far, all together, read until CLOSE.
: WORKERS ( ^agent -- ^tally ) AGENT-WORKERS ;

: CLOSE ( ^agent -- ) FREED ;

;package
