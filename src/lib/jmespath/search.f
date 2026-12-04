\ search.f - JMESPATH:SEARCH, an expression's tree evaluated over a JSON
\ value. A file of package JMESPATH (src/lib/jmespath.f).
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

require src/lib/error.f
require src/lib/string.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/reason.f
require src/lib/adt/option.f
require src/lib/json/value.f
require src/lib/json/equal.f
require src/lib/jmespath/node.f
require src/lib/jmespath/lex.f

package JMESPATH
private

\ input: the value @ names. step: 0 at the start, then how far it is.
\ left: a comparison's left result. items: the values a projection or
\ filter runs on, idx the next one's index. out: the text of the list or
\ object being built. child: a multi-list's or multi-hash's element being
\ evaluated.
STRUCTURE visit DERIVE addr
   FIELD node ^node
   FIELD input JSON:value
   FIELD step n
   FIELD left JSON:value
   FIELD items ^VEC:vector<JSON:value>
   FIELD idx n
   FIELD out ^VEC:vector<u8>
   FIELD child ^node
   FIELD outer ^visit
;STRUCTURE

\ top: the innermost visit. spare: popped visits, linked by outer. result:
\ what the visit popped last answered.
STRUCTURE engine DERIVE addr
   FIELD arena ^ARENA:arena
   FIELD top ^visit
   FIELD spare ^visit
   FIELD result JSON:value
   FIELD null JSON:value
   FIELD yes JSON:value
   FIELD no JSON:value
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
   ENGINE-ARENA @ ARENA:ALLOCATOR 0 [type] JSON:value VEC:NEW ;

: ELEMENTS ( ^engine JSON:value -- ^VEC:vector<JSON:value> ) {: g:^ v :}
   g NEW-ITEMS {: items:^ :}
   v [: items VEC:PUSH ! ;] JSON:EACH
   items ;

: MEMBER-VALUES ( ^engine JSON:value -- ^VEC:vector<JSON:value> )
   {: g:^ v :}
   g NEW-ITEMS {: items:^ :}
   v [: items VEC:PUSH ! drop ;] JSON:EACH-MEMBER
   items ;

\ A list's or object's text, opened with the str.
: OPEN-OUT ( ^engine str -- ^VEC:vector<u8> ) {: g:^ open:str :}
   g ENGINE-ARENA @ ARENA:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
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

\ ---- index and slice ------------------------------------------------------

\ The element at i, from the end when i is below 0; null past either end.
\ The elements' list goes at the arena's cut, as no value lies in it.
: ELEMENT ( ^engine JSON:value n -- JSON:value ) {: g:^ v i:n :}
   g ENGINE-ARENA @ ARENA:MARK {: mark:n :}
   g v ELEMENTS {: items:^ :}
   items VEC:COUNT {: count:n :}
   i 0< if i count + else i then {: k:n :}
   k 0< k count >= or if g NULL else items k VEC:AT @ then {: found :}
   g ENGINE-ARENA @ mark ARENA:CUT
   found ;

: INDEX-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j INPUT {: v :}
   v JSON:ARRAY? 0= if g g NULL RETURN exit then
   g  g v j VISIT-NODE @ NODE-INDEX @ ELEMENT  RETURN ;

\ An endpoint e given for a list of len elements: from the end when below
\ 0, and held to the list's bounds, one place outside them in step's
\ direction.
: ADJUST ( n n n -- n ) {: e:n len:n step:n :}
   e 0< if e len + else e then {: m:n :}
   m 0< if step 0< if -1 exit then 0 exit then
   m len >= if step 0< if len 1- exit then len exit then
   m ;

: ENDPOINT ( option<n> n n n -- n ) {: given len:n step:n default:n :}
   given MATCH option
      none OF default ENDOF
      some OF len step ADJUST ENDOF
   ;MATCH ;

\ Whether i, moving by step, is short of stop.
: BEFORE? ( n n n -- bool ) {: i:n stop:n step:n :}
   step 0 > if i stop < exit then
   i stop > ;

\ i moved by step, or stop when that reaches or passes stop; the
\ difference never leaves a cell, as both lie within the list's bounds.
: ONWARD ( n n n -- n ) {: i:n stop:n step:n :}
   step 0 > if stop i - step > if i step + exit then stop exit then
   stop i - step < if i step + exit then
   stop ;

: SLICED ( ^engine ^node JSON:value -- JSON:value ) {: g:^ nd:^ v :}
   g v ELEMENTS {: items:^ :}
   items VEC:COUNT {: len:n :}
   nd NODE-STEP @ {: step:n :}
   step 0< if len 1- -1 else 0 len then {: first:n last:n :}
   nd NODE-START @ len step first ENDPOINT {: i:n :}
   nd NODE-STOP @ len step last ENDPOINT {: stop:n :}
   g s" [" OPEN-OUT {: out:^ :}
   i begin dup stop step BEFORE? while
      items over VEC:AT @ out ADD
      stop step ONWARD
   repeat drop
   out s" ]" CLOSED ;

: SLICE-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j INPUT {: v :}
   v JSON:ARRAY? 0= if g g NULL RETURN exit then
   g  g j VISIT-NODE @ v SLICED  RETURN ;

\ ---- projections and filters ----------------------------------------------

\ The values a projection or filter runs on, NULL-PTR when v is no object
\ for a projection of values, or no array for the others.
: SOURCE-ITEMS ( ^engine ^node JSON:value -- ^VEC:vector<JSON:value> )
   {: g:^ nd:^ v :}
   nd NODE-KIND @ KIND-VALUES KIND-EQ if
      v JSON:OBJECT? if g v MEMBER-VALUES exit then
      NULL-PTR exit
   then
   v JSON:ARRAY? if g v ELEMENTS exit then
   NULL-PTR ;

\ Takes a's result v: false, having answered null, when there is nothing to
\ run on; else the items and the list's text are open, at step 2.
: OPEN-ITEMS ( ^engine ^visit JSON:value -- bool ) {: g:^ j:^ v :}
   g j VISIT-NODE @ v SOURCE-ITEMS {: items:^ :}
   items NULL-PTR = if g g NULL RETURN false exit then
   items j VISIT-ITEMS !  0 j VISIT-IDX !
   g s" [" OPEN-OUT j VISIT-OUT !
   2 j VISIT-STEP !
   true ;

: ITEM ( ^visit -- JSON:value ) {: j:^ :}
   j VISIT-ITEMS @ j VISIT-IDX @ VEC:AT @ ;

: MORE? ( ^visit -- bool ) {: j:^ :}
   j VISIT-IDX @ j VISIT-ITEMS @ VEC:COUNT < ;

: FINISH ( ^engine ^visit -- ) {: g:^ j:^ :}
   g  j VISIT-OUT @ s" ]" CLOSED  RETURN ;

: PROJECT-NEXT ( ^engine ^visit -- ) {: g:^ j:^ :}
   j MORE? 0= if g j FINISH exit then
   j ITEM {: v :}
   1 j VISIT-IDX +!
   g j OP-B v ENTER ;

\ projection and values: b over each item, its non-null results kept.
: PROJECTION-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ {: s:n :}
   s 0= if g j 1 j OP-A j INPUT DESCEND exit then
   s 1 = if
      g j g RESULT OPEN-ITEMS 0= if exit then
   else
      g RESULT j VISIT-OUT @ ADD-SOME
   then
   g j PROJECT-NEXT ;

\ Step 2: c over the next item; step 3: b over an item c held for.
: FILTER-NEXT ( ^engine ^visit -- ) {: g:^ j:^ :}
   j MORE? 0= if g j FINISH exit then
   g j 2 j OP-C j ITEM DESCEND ;

: KEEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   g RESULT TRUTHY? if g j 3 j OP-B j ITEM DESCEND exit then
   1 j VISIT-IDX +!
   g j FILTER-NEXT ;

: FILTER-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ {: s:n :}
   s 0= if g j 1 j OP-A j INPUT DESCEND exit then
   s 1 = if g j g RESULT OPEN-ITEMS if g j FILTER-NEXT then exit then
   s 2 = if g j KEEP exit then
   g RESULT j VISIT-OUT @ ADD-SOME
   1 j VISIT-IDX +!
   g j FILTER-NEXT ;

\ Appends an element, or each element of a list.
: FLATTEN-ONE ( JSON:value ^VEC:vector<u8> -- ) {: v out:^ :}
   v JSON:ARRAY? if v [: out ADD ;] JSON:EACH exit then
   v out ADD ;

: FLATTEN-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ 0= if g j 1 j OP-A j INPUT DESCEND exit then
   g RESULT {: v :}
   v JSON:ARRAY? 0= if g g NULL RETURN exit then
   g s" [" OPEN-OUT {: out:^ :}
   v [: out FLATTEN-ONE ;] JSON:EACH
   g  out s" ]" CLOSED  RETURN ;

\ ---- multi-select ---------------------------------------------------------

: HASH? ( ^visit -- bool )
   VISIT-NODE @ NODE-KIND @ KIND-MULTI-HASH KIND-EQ ;

\ The child's result joins the text: a hidden pair's does not.
: ADD-CHILD ( ^engine ^visit -- ) {: g:^ j:^ :}
   j VISIT-OUT @ {: out:^ :}
   j HASH? 0= if g RESULT out ADD exit then
   j VISIT-CHILD @ {: pair:^ :}
   pair NODE-HIDDEN @ if exit then
   pair NODE-VALUE @ out ADD
   s" :" out VEC:APPEND
   g RESULT JSON:TEXT$ out VEC:APPEND ;

: CHILD-NEXT ( ^engine ^visit -- ) {: g:^ j:^ :}
   j VISIT-CHILD @ {: nd:^ :}
   nd NULL-PTR <> if g nd j INPUT ENTER exit then
   g  j VISIT-OUT @  j HASH? if s" }" else s" ]" then  CLOSED  RETURN ;

\ multi-list and multi-hash: each element over the input, null over null.
: MULTI-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ 0= if
      j INPUT JSON:NULL? if g g NULL RETURN exit then
      g  j HASH? if s" {" else s" [" then  OPEN-OUT j VISIT-OUT !
      j VISIT-NODE @ NODE-FIRST @ j VISIT-CHILD !
      1 j VISIT-STEP !
   else
      g j ADD-CHILD
      j VISIT-CHILD @ NODE-NEXT @ j VISIT-CHILD !
   then
   g j CHILD-NEXT ;

\ ---- operators ------------------------------------------------------------

\ chain: b over a's result.
: CHAIN-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ 0= if g j 1 j OP-A j INPUT DESCEND exit then
   j j OP-B g RESULT TAIL ;

\ sub: a chain that answers null when a does.
: SUB-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ 0= if g j 1 j OP-A j INPUT DESCEND exit then
   g RESULT JSON:NULL? if g g NULL RETURN exit then
   j j OP-B g RESULT TAIL ;

\ either answers a's result when it is truthy, both when it is not; else
\ b over the input.
: LOGIC-STEP ( ^engine ^visit bool -- ) {: g:^ j:^ want:bool :}
   j STEP@ 0= if g j 1 j OP-A j INPUT DESCEND exit then
   g RESULT TRUTHY? bool>n want bool>n = if g g RESULT RETURN exit then
   j j OP-B j INPUT TAIL ;

: NEGATION-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ 0= if g j 1 j OP-A j INPUT DESCEND exit then
   g  g g RESULT TRUTHY? 0= BOOL  RETURN ;

: HOLDS? ( relation n -- bool ) {: rel c:n :}
   rel MATCH relation
      equal OF c 0= ENDOF
      unequal OF c 0<> ENDOF
      less OF c 0< ENDOF
      less-equal OF c 0 <= ENDOF
      greater OF c 0 > ENDOF
      greater-equal OF c 0 >= ENDOF
   ;MATCH ;

: EQUALITY? ( relation -- bool ) {: rel :}
   rel MATCH relation
      equal OF true ENDOF
      unequal OF true ENDOF
      less OF false ENDOF
      less-equal OF false ENDOF
      greater OF false ENDOF
      greater-equal OF false ENDOF
   ;MATCH ;

\ == and != hold on any two values, by JSON:VALUE=; an order holds only
\ between numbers, by value, and is null for any other pair.
: COMPARED ( ^engine JSON:value JSON:value relation -- JSON:value )
   {: g:^ a b rel :}
   rel EQUALITY? if
      g  rel  a JSON:TEXT$ b JSON:TEXT$ JSON:VALUE= if 0 else 1 then
      HOLDS? BOOL exit
   then
   a JSON:NUMBER? b JSON:NUMBER? and 0= if g NULL exit then
   a JSON:TEXT$ b JSON:TEXT$ JSON:NUMBER-COMPARE MATCH option
      none OF g NULL ENDOF
      some OF {: c:n :} g rel c HOLDS? BOOL ENDOF
   ;MATCH ;

: COMPARE-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ {: s:n :}
   s 0= if g j 1 j OP-A j INPUT DESCEND exit then
   s 1 = if
      g RESULT j VISIT-LEFT !
      g j 2 j OP-B j INPUT DESCEND exit
   then
   g  g j VISIT-LEFT @ g RESULT j VISIT-NODE @ NODE-RELATION @ COMPARED
   RETURN ;

\ COMPILE refuses every call, so no function's visit runs.
: FUNCTION-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   REASON:OPEN
   s" expected a function JMESPATH implements, found " REASON:APPEND
   j VISIT-NODE @ NODE-NAME @ REASON:SHOWN REASON:QUOTE
   E-UNKNOWN-FUNCTION REASON:STOP ;

\ & starts only a function's argument, which a function that takes an
\ expression reads unevaluated; any other function's argument is rejected.
: EXPREF-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   REASON:OPEN
   s" expected a value, found an expression reference" REASON:APPEND
   E-INVALID-TYPE REASON:STOP ;

\ ---- the machine ----------------------------------------------------------

: LOOKUP-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j INPUT {: v :}
   v JSON:OBJECT? 0= if g g NULL RETURN exit then
   v j VISIT-NODE @ NODE-NAME @ JSON:FIND MATCH option
      none OF g NULL ENDOF
      some OF ENDOF
   ;MATCH {: found :}
   g found RETURN ;

: TURN ( ^engine -- ) {: g:^ :}
   g ENGINE-TOP @ {: j:^ :}
   j VISIT-NODE @ {: nd:^ :}
   nd NODE-KIND @ MATCH kind
      identity OF g j INPUT RETURN ENDOF
      lookup OF g j LOOKUP-STEP ENDOF
      literal OF g nd NODE-VALUE @ RETURN ENDOF
      index OF g j INDEX-STEP ENDOF
      slice OF g j SLICE-STEP ENDOF
      chain OF g j CHAIN-STEP ENDOF
      sub OF g j SUB-STEP ENDOF
      projection OF g j PROJECTION-STEP ENDOF
      values OF g j PROJECTION-STEP ENDOF
      filter OF g j FILTER-STEP ENDOF
      flatten OF g j FLATTEN-STEP ENDOF
      either OF g j true LOGIC-STEP ENDOF
      both OF g j false LOGIC-STEP ENDOF
      negation OF g j NEGATION-STEP ENDOF
      compare OF g j COMPARE-STEP ENDOF
      multi-list OF g j MULTI-STEP ENDOF
      multi-hash OF g j MULTI-STEP ENDOF
      pair OF j j OP-A j INPUT TAIL ENDOF
      function OF g j FUNCTION-STEP ENDOF
      expref OF g j EXPREF-STEP ENDOF
   ;MATCH ;

: DRIVE ( ^ARENA:arena expr JSON:value ^VEC:vector<u8> -- )
   {: a:^ e v out:^ :}
   a ENGINES-NEW {: g:^ :}
   a g ENGINE-ARENA !
   s" null" JSON:PARSE g ENGINE-NULL !
   s" true" JSON:PARSE g ENGINE-YES !
   s" false" JSON:PARSE g ENGINE-NO !
   g  e EXPR-UNMAKE  v ENTER
   begin g ENGINE-TOP @ NULL-PTR <> while g TURN repeat
   g RESULT JSON:TEXT$ out VEC:APPEND ;

public

\ Appends the JSON text of the expression's result over the value to the
\ vector, `null` when nothing matches. Every value along the way is a
\ JSON:value: one the expression passes through views the caller's text, so
\ it keeps its text, number lexemes and white space included; a literal
\ views the tree's arena; a list or object the expression builds is compact
\ text written into the search's scratch arena and read back, so a value
\ built inside another is copied and read once per level that holds it.
\ The scratch is one ARENA:WITH, freed on return or throw; it grows with
\ the work. The expression and the value are only read, so many tasks may
\ search one expression at once. An error the specification names at run
\ time throws its code with a REASON text.
: SEARCH ( expr JSON:value ^VEC:vector<u8> -- ) {: e v out:^ :}
   [: e v out DRIVE ;] ARENA:WITH ;

;package
