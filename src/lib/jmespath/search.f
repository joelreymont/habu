\ search.f - JMESPATH:SEARCH, an expression's tree evaluated over a JSON
\ value: the step of each kind of node, run on engine.f's stack of visits.
\ A file of package JMESPATH (src/lib/jmespath.f).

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
require src/lib/jmespath/engine.f
require src/lib/jmespath/functions.f

package JMESPATH
private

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

\ A multi-list's child's result joins its text. A multi-hash's joins its
\ results, in pair order: the hash writes its text when its pairs are
\ done, since a key's first pair takes its last pair's result.
: ADD-CHILD ( ^engine ^visit -- ) {: g:^ j:^ :}
   j HASH? if g RESULT j VISIT-ITEMS @ VEC:PUSH ! exit then
   g RESULT j VISIT-OUT @ ADD ;

\ A visible pair's key and the result of the pair it takes.
: ADD-PAIR ( ^visit ^node -- ) {: j:^ pair:^ :}
   pair NODE-HIDDEN @ if exit then
   j VISIT-OUT @ {: out:^ :}
   pair NODE-VALUE @ out ADD
   s" :" out VEC:APPEND
   j VISIT-ITEMS @ pair NODE-LATEST @ VEC:AT @
   JSON:TEXT$ out VEC:APPEND ;

: HASH-TEXT ( ^visit -- ) {: j:^ :}
   j VISIT-NODE @ NODE-FIRST @
   begin dup NULL-PTR <> while
      j over ADD-PAIR  NODE-NEXT @
   repeat drop ;

: CHILD-NEXT ( ^engine ^visit -- ) {: g:^ j:^ :}
   j VISIT-CHILD @ {: nd:^ :}
   nd NULL-PTR <> if g nd j INPUT ENTER exit then
   j HASH? if
      j HASH-TEXT
      g  j VISIT-OUT @ s" }" CLOSED  RETURN exit
   then
   g  j VISIT-OUT @ s" ]" CLOSED  RETURN ;

\ multi-list and multi-hash: each element over the input, null over null.
: MULTI-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ 0= if
      j INPUT JSON:NULL? if g g NULL RETURN exit then
      g  j HASH? if s" {" else s" [" then  OPEN-OUT j VISIT-OUT !
      j HASH? if g NEW-ITEMS j VISIT-ITEMS ! then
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

\ The comparison node's relation over a and b. == and != hold on any two
\ values, by DIFFERS; an order holds only between numbers, by value, and
\ is null for any other pair. A number whose exponent no cell holds throws
\ E-INVALID-VALUE at the operator.
: COMPARED ( ^engine JSON:value JSON:value ^node -- JSON:value )
   {: g:^ a b nd:^ :}
   nd NODE-RELATION @ {: rel :}
   rel EQUALITY? if
      g  rel  nd a JSON:TEXT$ b JSON:TEXT$ DIFFERS  HOLDS? BOOL exit
   then
   a JSON:NUMBER? b JSON:NUMBER? and 0= if g NULL exit then
   nd a JSON:TEXT$ b JSON:TEXT$ NUMBER-ORDER {: c:n :} g rel c HOLDS? BOOL ;

: COMPARE-STEP ( ^engine ^visit -- ) {: g:^ j:^ :}
   j STEP@ {: s:n :}
   s 0= if g j 1 j OP-A j INPUT DESCEND exit then
   s 1 = if
      g RESULT j VISIT-LEFT !
      g j 2 j OP-B j INPUT DESCEND exit
   then
   g  g j VISIT-LEFT @ g RESULT j VISIT-NODE @ COMPARED
   RETURN ;

\ COMPILE admits & only as a call's argument, which the call reads
\ unevaluated or rejects, so no visit of an expression reference runs.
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

: DRIVE ( ^ARENA:arena expr JSON:value n ^VEC:vector<u8> -- )
   {: a:^ e v most:n out:^ :}
   a ENGINES-NEW {: g:^ :}
   a g ENGINE-ARENA !
   g COUNTING  most g ENGINE-BUDGET !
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
\ views the tree's arena; a list, object, string or number the expression
\ or a function builds is compact text written into the search's scratch
\ arena and read back, so a value built inside another is copied and read
\ once per level that holds it.
\ n is the most bytes the search may ask its scratch for in total: each
\ allocation and each resize counts its full size before it is made, freed
\ or not, and a view passed through counts nothing. Past n, the search
\ throws E-LIMIT with a REASON text naming n. The engine and its visits, at
\ most one per level of the expression's nesting, are not counted, nor the
\ scratch JSON:PARSE, JSON:VALUE=, the JSON readers' cursors and
\ SORT:STABLE-SORT! take and free within one call, which grows with the
\ value that call reads.
\ The scratch is one ARENA:WITH, freed on return or throw. The expression
\ and the value are only read, so many tasks may search one expression at
\ once. An error the specification names at run time throws its code with
\ a REASON text; one about one operation starts `at N: `, N the offset of
\ its function's name or of its comparison's operator.
: SEARCH ( expr JSON:value n ^VEC:vector<u8> -- ) {: e v most:n out:^ :}
   [: e v most out DRIVE ;] ARENA:WITH ;

;package
