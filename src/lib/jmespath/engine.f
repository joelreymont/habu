\ engine.f - what JMESPATH:SEARCH evaluates with: the stack of visits it
\ runs, and the values it reads and builds. A file of package JMESPATH
\ (src/lib/jmespath.f).
\
\ The evaluation is a machine on a stack of visits, so nothing recurses as
\ deep as the expression nests. A visit is one node's evaluation over the
\ value @ names there; its step says where it is. Each turn runs the top
\ visit's step, which either pushes a visit of an operand, its own step
\ moved on to take that operand's result, or pops itself and leaves its
\ result for the visit below. A node whose result is its last operand's
\ (a chain, a pipe, the right side of `||` and `&&`) becomes that operand's
\ visit in place, so a chain of any length takes one visit. A popped visit
\ is kept for the next push.
\ Each allocation in the search's scratch but the engine's own and its
\ visits' goes through the engine's allocator, which counts it against the
\ budget first.

require src/lib/string.f
require src/lib/fmt.f
require src/lib/allocator.f
require src/lib/arena.f
require src/lib/reason.f
require src/lib/vector.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/jmespath/node.f
require src/lib/jmespath/lex.f

package JMESPATH
private

\ input: the value @ names. step: 0 at the start, then how far it is.
\ left: a comparison's left result. items: the values a projection or
\ filter runs on, a call's arguments, or a multi-hash's pairs' results;
\ idx the next one's index. out: the text of the list or object being
\ built. child: a multi-list's or multi-hash's element, or a call's
\ argument, being evaluated. elements: the values a call's expression
\ runs on; keys: its results.
STRUCTURE visit DERIVE addr
   FIELD node ^node
   FIELD input JSON:value
   FIELD step n
   FIELD left JSON:value
   FIELD items ^VEC:vector<JSON:value>
   FIELD idx n
   FIELD out ^VEC:vector<u8>
   FIELD child ^node
   FIELD elements ^VEC:vector<JSON:value>
   FIELD keys ^VEC:vector<JSON:value>
   FIELD outer ^visit
;STRUCTURE

\ top: the innermost visit. spare: popped visits, linked by outer. result:
\ what the visit popped last answered. writer: a function's string's.
\ scratch: the counting allocator over the arena's. budget: the most bytes
\ the search may ask its scratch for; spent: those it has asked for.
STRUCTURE engine DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD scratch ALLOC:allocator
   FIELD budget n
   FIELD spent n
   FIELD top ^visit
   FIELD spare ^visit
   FIELD result JSON:value
   FIELD null JSON:value
   FIELD yes JSON:value
   FIELD no JSON:value
   FIELD writer JSON:writer
;STRUCTURE

ARENA VISITS visit
ARENA ENGINES engine

: OP-A ( ^visit -- ^node ) VISIT-NODE @ NODE-A @ ;
: OP-B ( ^visit -- ^node ) VISIT-NODE @ NODE-B @ ;
: OP-C ( ^visit -- ^node ) VISIT-NODE @ NODE-C @ ;
: INPUT ( ^visit -- JSON:value ) VISIT-INPUT @ ;
: STEP@ ( ^visit -- n ) VISIT-STEP @ ;
: RESULT ( ^engine -- JSON:value ) ENGINE-RESULT @ ;
: NULL ( ^engine -- JSON:value ) ENGINE-NULL @ ;

: BOOL ( ^engine bool -- JSON:value ) {: g:^ b:bool :}
   b if g ENGINE-YES @ exit then
   g ENGINE-NO @ ;

\ ---- the stack of visits --------------------------------------------------

: FRESH ( ^engine -- ^visit ) {: g:^ :}
   g ENGINE-SPARE @ {: j:^ :}
   j NULL-PTR = if g ENGINE-ARENA @ VISITS-NEW exit then
   j VISIT-OUTER @ g ENGINE-SPARE !
   j ;

\ Pushes a visit of the node over the value.
: ENTER ( ^engine ^node JSON:value -- ) {: g:^ nd:^ v :}
   g FRESH {: j:^ :}
   nd j VISIT-NODE !  v j VISIT-INPUT !  0 j VISIT-STEP !
   g ENGINE-TOP @ j VISIT-OUTER !
   j g ENGINE-TOP ! ;

\ Moves the visit to step s and pushes a visit of the node over the value.
: DESCEND ( ^engine ^visit n ^node JSON:value -- ) {: g:^ j:^ s:n nd:^ v :}
   s j VISIT-STEP !
   g nd v ENTER ;

\ Pops the top visit, which answers the value.
: RETURN ( ^engine JSON:value -- ) {: g:^ v :}
   g ENGINE-TOP @ {: j:^ :}
   j VISIT-OUTER @ g ENGINE-TOP !
   g ENGINE-SPARE @ j VISIT-OUTER !
   j g ENGINE-SPARE !
   v g ENGINE-RESULT ! ;

\ The visit becomes one of the node over the value.
: TAIL ( ^visit ^node JSON:value -- ) {: j:^ nd:^ v :}
   nd j VISIT-NODE !  v j VISIT-INPUT !  0 j VISIT-STEP ! ;

\ ---- values ---------------------------------------------------------------

\ Whether an array's or object's text holds nothing but white space.
: EMPTY-CONTAINER? ( str -- bool ) {: t:str :}
   1 begin t STR:DATA over + c@ WS? while 1+ repeat
   t STR:DATA swap + c@ {: c:n :}
   c [char] ] = c [char] } = or ;

\ False for null, false, and an empty string, array or object.
: TRUTHY? ( JSON:value -- bool ) {: v :}
   v JSON:TEXT$ {: t:str :}
   t STR:DATA c@ {: b:n :}
   b [char] n = b [char] f = or if false exit then
   b [char] " = if t STR:LEN 2 > exit then
   b [char] [ = b [char] { = or if t EMPTY-CONTAINER? 0= exit then
   true ;

: NEW-ITEMS ( ^engine -- ^VEC:vector<JSON:value> )
   ENGINE-SCRATCH 0 [type] JSON:value VEC:NEW ;

: ELEMENTS ( ^engine JSON:value -- ^VEC:vector<JSON:value> ) {: g:^ v :}
   g NEW-ITEMS {: items:^ :}
   v [: items VEC:PUSH ! ;] JSON:EACH
   items ;

: MEMBER-VALUES ( ^engine JSON:value -- ^VEC:vector<JSON:value> )
   {: g:^ v :}
   g NEW-ITEMS {: items:^ :}
   v [: items VEC:PUSH ! drop ;] JSON:EACH-MEMBER
   items ;

\ ---- the scratch ----------------------------------------------------------

CAST: >ENGINE ( ^u8 -- ^engine )

: OVER-BUDGET ( ^engine -- ) {: g:^ :}
   REASON:OPEN  REASON:EXPECTED  s" at most " REASON:APPEND
   g ENGINE-BUDGET @ FMT:INT$ REASON:APPEND
   s"  bytes of scratch" REASON:APPEND
   REASON:FOUND  s" more" REASON:APPEND
   REASON:FIX  s" give the search a larger budget" REASON:APPEND
   E-LIMIT REASON:STOP ;

\ Counts len bytes as spent, or throws past the budget.
: CHARGE ( ^engine n -- ) {: g:^ len:n :}
   len  g ENGINE-BUDGET @ g ENGINE-SPENT @ -  > if g OVER-BUDGET then
   len g ENGINE-SPENT +! ;

: BASE ( ^engine -- ^ALLOC:allocator ) ENGINE-ARENA @ ARENA:ALLOCATOR ;

: SCRATCH-ALLOC ( ^u8 n -- ^u8 ) {: st:^ len:n :}
   st >ENGINE {: g:^ :}
   g len CHARGE
   g BASE len ALLOC:BYTES drop ;

: SCRATCH-RESIZE ( ^u8 ^u8 n n -- ^u8 ) {: st:^ p:^ old:n new:n :}
   st >ENGINE {: g:^ :}
   g new CHARGE
   g BASE p old new ALLOC:RESIZE drop ;

: SCRATCH-FREE ( ^u8 ^u8 -- ) {: st:^ p:^ :}
   st >ENGINE BASE p ALLOC:FREE ;

\ Fills the engine's allocator: each allocation and resize counts its full
\ size, freed or not, and a free refunds nothing. Its rejection is E-LIMIT,
\ which each catch an allocation in the search unwinds through rethrows.
: COUNTING ( ^engine -- ) {: g:^ :}
   g BYTE-VIEW
   [: SCRATCH-ALLOC ;] [: SCRATCH-RESIZE ;] [: SCRATCH-FREE ;]
   g ENGINE-SCRATCH ALLOC:INIT ;

\ ---- built text -----------------------------------------------------------

\ A list's or object's text, opened with the str.
: OPEN-OUT ( ^engine str -- ^VEC:vector<u8> ) {: g:^ open:str :}
   g ENGINE-SCRATCH VEC:NEW-BYTES {: out:^ :}
   open out VEC:APPEND
   out ;

: SEPARATE ( ^VEC:vector<u8> -- ) {: out:^ :}
   out VEC:COUNT 1 > if s" ," out VEC:APPEND then ;

: ADD ( JSON:value ^VEC:vector<u8> -- ) {: v out:^ :}
   out SEPARATE
   v JSON:TEXT$ out VEC:APPEND ;

: ADD-SOME ( JSON:value ^VEC:vector<u8> -- ) {: v out:^ :}
   v JSON:NULL? if exit then
   v out ADD ;

\ The text closed with the str, read as the value it holds. Nothing is
\ appended to it after, so the value's text stays where it is.
: CLOSED ( ^VEC:vector<u8> str -- JSON:value ) {: out:^ close:str :}
   close out VEC:APPEND
   out VEC:BYTES JSON:PARSE ;

;package
