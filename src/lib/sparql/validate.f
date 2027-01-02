\ Scope restrictions from SPARQL 1.1 sections 18.2.1 and 19.8;
\ expression-only uses never introduce bindings. A walker follows a
\ left-leaning chain of operators or UNIONs in a loop and recurses only where
\ the parser recursed, so the parser's nesting bound bounds it.
\ Every set of variables lives in one log of additions. A variable's place in
\ a set is how long its last addition to it made the log, 0 for none. A set is
\ opened at a mark, the log's length then, and holds the variables whose place
\ is past the mark. So a group's variables join those of the group around it,
\ opened before it, by staying in the log, and a set costs what is added to
\ it, whatever the query holds besides. An addition keeps the place it
\ replaces, which UNDONE gives back.
\ The log lies in the work arena, so a word that cuts it takes back the
\ additions past its mark.

require src/lib/sparql/pattern.f
require src/lib/sparql/syntax.f
require src/lib/sparql/terms.f
require src/lib/sparql/expression.f
require src/lib/sparql/iri.f
require src/lib/sparql/lex.f
require src/lib/sparql-term.f
require src/lib/fmt.f
require src/lib/allocator.f
require src/lib/adt/nullable.f
require src/lib/vector.f
require src/lib/unicode/visible.f
require src/lib/utf8-scalar.f

package SPARQL
private

\ The sets a variable has a place in.
0 constant SCOPED  \ in scope
1 constant KEYED  \ named by GROUP BY or, in a grouped query, its VALUES
2 constant PROJECTED  \ selected by name, not by `*`; a grouped ASK's, in scope
3 constant SETS

\ The cells each variable has in the places: its place in each set, then the
\ last query whose STAR-NAMES listed it.
SETS 1+ constant STRIDE

\ Adds pattern n's variables to SCOPED.
defer SCOPE ( ^syntax n -- )
\ Checks query n, whose own variables stay in SCOPED.
defer QUERY-SCOPE ( ^syntax n -- )

: VAR-COUNT ( ^syntax -- n ) SYNTAX-VARIABLES @ ;

\ Empties every set; runs before a word that adds to one or reads one.
: NEW-SETS ( ^syntax -- )
   {: state :}
   state SYNTAX-WORK @ ARENA:ALLOCATOR state VAR-COUNT 1+ STRIDE *
      [type] u32 VEC:NEW-N state SYNTAX-PLACES !
   NULLABLE:NONE state SYNTAX-ADDITION !  0 state SYNTAX-ADDITIONS ! ;

\ The mark of a set opened here.
: SET-MARK ( ^syntax -- n ) SYNTAX-ADDITIONS @ ;

\ Adds variable number k to the set from the mark.
: ADD-NUMBER ( ^syntax n n n -- )
   {: state set:n mark:n k:n :}
   k STRIDE * set + {: slot:n :}
   state SYNTAX-PLACES @ slot VEC:AT {: at:^ :}
   at @ {: before :}
   before mark > if exit then
   state SYNTAX-WORK @ ARENA:ALLOCATOR [type] addition ALLOC:NEW {: new :}
   state SYNTAX-ADDITION @ new ADDITION-OLDER !
   slot >U32 new ADDITION-SLOT !  before new ADDITION-BEFORE !
   new NULLABLE:SOME state SYNTAX-ADDITION !
   1 state SYNTAX-ADDITIONS +!  state SYNTAX-ADDITIONS @ >U32 at ! ;

\ Runs the action on each addition past the mark, newest first.
: EACH-ADDED ( R ^syntax n [ R ^addition -- R ] -- R )
   {: state mark:n action :}
   state SYNTAX-ADDITION @ state SYNTAX-ADDITIONS @ begin dup mark > while
      {: newest count:n :}
      newest MATCH nullable
         none OF NULLABLE:NONE 0 ENDOF
         some OF {: new :}
            new action execute  new ADDITION-OLDER @ count 1-
         ENDOF
      ;MATCH
   repeat 2drop ;

: TAKE-BACK ( ^syntax ^addition -- )
   {: state new :}
   new ADDITION-BEFORE @ state SYNTAX-PLACES @ new ADDITION-SLOT @ VEC:AT !
   new ADDITION-OLDER @ state SYNTAX-ADDITION ! ;

\ Runs the action on node n, then takes back what it added to any set.
: UNDONE ( ^syntax n [ ^syntax n -- ] -- )
   {: state node:n action :}
   state SYNTAX-WORK @ {: work:^ :}
   work ARENA:MARK {: room:n :}
   state SET-MARK {: mark:n :}
   state node action execute
   state mark [: state swap TAKE-BACK ;] EACH-ADDED
   mark state SYNTAX-ADDITIONS !
   work room ARENA:CUT ;

\ The number of variable node n.
: NUMBER@ ( ^syntax n -- n ) NODE-VALUE@ ;

\ The cell of variable node n's place in the set.
: PLACE-IN ( ^syntax n n -- ^u32 )
   {: state set:n name:n :}
   state SYNTAX-PLACES @ state name NUMBER@ STRIDE * set + VEC:AT ;

\ Whether the set from the mark holds variable node n.
: MEMBER? ( ^syntax n n n -- bool )
   {: state set:n mark:n name:n :}
   state set name PLACE-IN @ mark > ;

\ Adds node n where it is a variable.
: SCOPE-ADD ( ^syntax n n n -- )
   {: state set:n mark:n name:n :}
   state name NODE-K N-VAR <> if exit then
   state set mark state name NUMBER@ ADD-NUMBER ;

\ Adds the list's variables.
: LIST-ADD ( ^syntax n n n -- )
   {: state set:n mark:n list:n :}
   list begin dup 0<> while
      {: at:n :}
      state set mark state at NODE-A@ SCOPE-ADD
      state at NODE-B@
   repeat drop ;

\ `use a new variable instead of ?x` for variable node n.
: FRESH-FIX ( ^syntax n -- str )
   {: state name:n :}
   state s" use a new variable instead of ?"
      state state name TEXT$ FIX-NAME JOIN$ ;

: CHECK-FRESH ( ^syntax n n n -- )
   {: state set:n mark:n name:n :}
   state set mark name MEMBER? if
      state name s" a variable not already in scope"
         state name FRESH-FIX REJECT-NODE
   then ;

: FRESH-VAR ( ^syntax n n n -- )
   {: state set:n mark:n name:n :}
   state set mark name CHECK-FRESH  state set mark name SCOPE-ADD ;

: UNIQUE-NAMES ( ^syntax n -- )
   {: state list:n :}
   state SET-MARK {: mark:n :}
   list begin dup 0<> while
      {: current:n :}
      state SCOPED mark state current NODE-A@ FRESH-VAR
      state current NODE-B@
   repeat drop ;

STRUCTURE link DERIVE addr FIELD node n FIELD next nullable<link> ;STRUCTURE

\ The left spine below node n through nodes of the two kinds: those nodes
\ as a list in the syntax's work arena, deepest first, and the node below
\ the deepest.
: SPINE ( ^syntax n n n -- nullable<link> n )
   {: state top:n first:n second:n :}
   state SYNTAX-WORK @ ARENA:ALLOCATOR {: al:^ :}
   NULLABLE:NONE top begin
      state over NODE-K dup first = swap second = or
   while
      {: list node:n :}
      al [type] link ALLOC:NEW {: at:^ :}
      node at LINK-NODE !  list at LINK-NEXT !
      at NULLABLE:SOME state node NODE-A@
   repeat ;

\ The links after the first, the first's node and true; else 0 and false.
: NEXT-LINK ( nullable<link> -- nullable<link> n bool )
   MATCH nullable
      none OF NULLABLE:NONE 0 false ENDOF
      some OF {: at:^ :} at LINK-NEXT @ at LINK-NODE @ true ENDOF
   ;MATCH ;

: BLANK-LABEL ( ^syntax n n -- )
   {: state term:n bgp:n :}
   state term NODE-K N-BNODE <> if exit then
   state term NODE-FLAGS@ F-GENERATED and 0<> if exit then
   state term TEXT$ {: label:str :}
   state label NAME-HASH {: hash:n :}
   state N-BNODE label hash HASHED-NAME {: first:n :}
   first 0= if
      state term bgp NODE-VALUE! state hash term +FIRST-NAME exit
   then
   state first NODE-VALUE@ bgp <> if
      state term s" a blank node label not used in another group"
         s" rename the label" REJECT-NODE
   then ;

: TRIPLE-LABELS ( ^syntax n n -- )
   {: state triple:n bgp:n :}
   state state triple NODE-A@ bgp BLANK-LABEL
   state state triple NODE-C@ bgp BLANK-LABEL ;

\ Runs the action on each leaf of expression n, left to right; its answer is
\ walked next unless 0, then a call's ORDER BY conditions.
: WALK ( R ^syntax n [ R ^syntax n -- R n ] -- R )
   {: state expression:n action :}
   state SYNTAX-WORK @ {: work:^ :}
   work ARENA:MARK {: mark:n :}
   state expression N-BINARY N-ALIAS SPINE {: spine leaf:n :}
   state leaf NODE-K N-LIST = if
      leaf begin dup 0<> while
         {: list:n :}
         state state list NODE-A@ action recurse
         state list NODE-B@
      repeat drop
   else
      state leaf action execute {: operand:n :}
      operand 0<> if
         state operand action recurse
         state leaf NODE-K N-CALL = if
            state state leaf NODE-C@ action recurse
         then
      then
   then
   spine begin NEXT-LINK while
      {: rest node:n :}
      state node NODE-K N-BINARY = if
         state state node NODE-B@ action recurse
      then rest
   repeat 2drop
   work mark ARENA:CUT ;

: AGGREGATE-CALL? ( ^syntax n -- bool )
   {: state leaf:n :}
   state leaf NODE-K N-CALL <> if false exit then
   state leaf AGGREGATE? ;

\ A leaf's operand; 0 for EXISTS, whose group is a scope of its own.
: OPERAND ( ^syntax n -- n )
   {: state leaf:n :}
   state leaf NODE-K {: kind:n :}
   kind N-CALL = if
      state leaf EXISTS-CALL? if 0 exit then
   then
   kind N-CALL = kind N-UNARY = or kind N-ORDER = or if
      state leaf NODE-A@
   else 0 then ;

\ Checks pattern n, whose variables nothing around it sees.
: SCOPE-ALONE ( ^syntax n -- ) [: SCOPE ;] UNDONE ;

: EXISTS-SCOPE ( ^syntax n -- )
   {: state leaf:n :}
   state leaf NODE-K N-CALL <> if exit then
   state leaf EXISTS-CALL? if
      state state leaf NODE-A@ SCOPE-ALONE
   then ;

: PLAIN-LEAF ( ^syntax n -- n )
   {: state leaf:n :}
   state leaf AGGREGATE-CALL? if
      state leaf s" an expression without an aggregate"
         s" use aggregates only in SELECT, HAVING and ORDER BY, unnested"
         REJECT-NODE
   then
   state leaf EXISTS-SCOPE state leaf OPERAND ;

: OUTPUT-LEAF ( ^syntax n -- n )
   {: state leaf:n :}
   state leaf AGGREGATE-CALL? if
      state state leaf NODE-A@ [: PLAIN-LEAF ;] WALK
      state state leaf NODE-C@ [: PLAIN-LEAF ;] WALK 0 exit
   then
   state leaf PLAIN-LEAF ;

\ Checks an expression that may hold aggregates where the flag is true.
: EXPRESSION-CHECK ( ^syntax n bool -- )
   if [: OUTPUT-LEAF ;] WALK else [: PLAIN-LEAF ;] WALK then ;

: TRIPLE-SCOPE ( ^syntax n n -- )
   {: state mark:n triple:n :}
   state SCOPED mark state triple NODE-A@ SCOPE-ADD
   state SCOPED mark state triple NODE-B@ SCOPE-ADD
   state SCOPED mark state triple NODE-C@ SCOPE-ADD ;

\ The objects of list n as those of triples whose subject and predicate
\ are already in.
: OBJECTS-SCOPE ( ^syntax n n n -- )
   {: state mark:n list:n bgp:n :}
   list begin dup 0<> while
      {: cell:n :} state cell NODE-A@ {: object:n :}
      state object bgp BLANK-LABEL
      state SCOPED mark object SCOPE-ADD
      state cell NODE-B@
   repeat drop ;

\ A triple, an N-OBJECTS or an N-COLLECTION as its triples; a member's
\ blank node, rdf:first, rdf:rest and rdf:nil add no label or name.
: TRIPLES-SCOPE ( ^syntax n n n -- )
   {: state mark:n pattern:n bgp:n :}
   state pattern NODE-K N-COLLECTION = if
      state mark state pattern NODE-A@ bgp OBJECTS-SCOPE exit
   then
   state pattern bgp TRIPLE-LABELS
   state mark pattern TRIPLE-SCOPE
   state pattern NODE-K N-OBJECTS <> if exit then
   state mark state pattern NODE-D@ bgp OBJECTS-SCOPE ;

: BIND-SCOPE ( ^syntax n n -- )
   {: state mark:n binding:n :}
   state state binding NODE-A@ false EXPRESSION-CHECK
   state SCOPED mark state binding NODE-B@ FRESH-VAR ;

: GROUP-SCOPE ( ^syntax n -- )
   {: state group:n :}
   state SET-MARK {: mark:n :}
   0 state group NODE-A@ begin dup 0<> while
      {: bgp:n list:n :}
      state list NODE-A@ {: pattern:n :}
      state pattern NODE-K {: kind:n :}
      kind N-TRIPLE = kind N-OBJECTS = or kind N-COLLECTION = or if
         bgp 0= if pattern else bgp then {: current:n :}
         state mark pattern current TRIPLES-SCOPE current
      else
         kind N-BIND = if
            state mark pattern BIND-SCOPE 0
         else
            state pattern SCOPE
            kind N-FILTER = if bgp else 0 then
         then
      then state list NODE-B@
   repeat 2drop ;

: UNION-SCOPE ( ^syntax n -- )
   {: state pattern:n :}
   state pattern N-UNION N-UNION SPINE {: spine leaf:n :}
   state leaf SCOPE
   spine begin NEXT-LINK while
      {: rest node:n :}
      state state node NODE-B@ SCOPE rest
   repeat 2drop ;

: GRAPH-SCOPE ( ^syntax n -- )
   {: state pattern:n :}
   state SET-MARK {: mark:n :}
   state state pattern NODE-B@ SCOPE
   state SCOPED mark state pattern NODE-A@ SCOPE-ADD ;

\ A subquery's scope is what it projects.
: SUBQUERY-SCOPE ( ^syntax n -- )
   {: state query:n :}
   state SET-MARK {: mark:n :}
   state query [: QUERY-SCOPE ;] UNDONE
   state SCOPED mark state query QUERY-NAMES LIST-ADD ;

: PATTERN-SCOPE ( ^syntax n -- )
   {: state pattern:n :}
   state pattern NODE-K case
      N-GROUP of state pattern GROUP-SCOPE endof
      N-OPTIONAL of state state pattern NODE-A@ SCOPE endof
      N-UNION of state pattern UNION-SCOPE endof
      N-GRAPH of state pattern GRAPH-SCOPE endof
      N-MINUS of state state pattern NODE-A@ SCOPE-ALONE endof
      N-FILTER of
         state state pattern NODE-A@ false EXPRESSION-CHECK
      endof
      N-VALUES of state state pattern NODE-A@ UNIQUE-NAMES endof
      \ N-SELECT: a group adds its own triples and BINDs and the parser makes
      \ no other pattern.
      state pattern SUBQUERY-SCOPE
   endcase ;

\ Each aggregate call is reached once: the parser shares no nodes and the
\ walk stops at an aggregate.
: AGGREGATE-LEAF ( n ^syntax n -- n n )
   {: found:n state leaf:n :}
   state leaf AGGREGATE-CALL? if state leaf found CONS 0 exit then
   found state leaf OPERAND ;

: COLLECT-AGGREGATES ( n ^syntax n -- n )
   [: AGGREGATE-LEAF ;] WALK ;

: FIND-AGGREGATES ( ^syntax n -- n )
   {: state query:n :}
   0 state state query NODE-A@ COLLECT-AGGREGATES
   state query NODE-D@ begin dup 0<> while
      {: found:n list:n :} state list NODE-A@ {: modifier:n :}
      state modifier NODE-K dup N-HAVING = swap N-ORDER = or if
         found state state modifier NODE-A@ COLLECT-AGGREGATES
      else found then state list NODE-B@
   repeat drop ;

\ Adds GROUP BY's names to KEYED and its aliases to SCOPED, from their marks.
: GROUPED-NAMES ( ^syntax n n n -- )
   {: state expressions:n scope:n keys:n :}
   expressions begin dup 0<> while
      {: list:n :}
      state list NODE-A@ {: expression:n :}
      state expression false EXPRESSION-CHECK
      state expression NODE-K N-ALIAS = if
         state expression NODE-B@ {: name:n :}
         state SCOPED scope name FRESH-VAR
         state KEYED keys name SCOPE-ADD
      else
         state KEYED keys expression SCOPE-ADD
      then state list NODE-B@
   repeat drop ;

\ The `(E AS ?x)` of list selects that names variable node n, else 0.
: ALIAS-OF ( ^syntax n n -- n )
   {: state selects:n name:n :}
   state name NUMBER@ {: k:n :}
   selects begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if
         state state e NODE-B@ NUMBER@ k = if e exit then
      then state list NODE-B@
   repeat ;

: CODEPOINT-ESCAPE ( n ^VEC:vector<u8> -- )
   {: cp:n out :}
   cp $FFFF <= if
      s" \u" out VEC:APPEND  cp 4 FMT:HEX-WIDTH$ out VEC:APPEND exit
   then
   s" \U" out VEC:APPEND  cp 8 FMT:HEX-WIDTH$ out VEC:APPEND ;

\ Whether the token's character at the offset is written as its escape.
: ESCAPED? ( str n n -- bool )
   {: token:str at:n cp:n :}
   cp UNICODE-VISIBLE:HIDDEN? if true exit then
   token at SPARQL-TERM:JOINED-U? ;

\ Appends the token's character at offset n, a byte outside UTF-8 as it
\ is; answers the offset after it.
: TOKEN-CHAR ( str n ^VEC:vector<u8> -- n )
   {: token:str at:n out :}
   token at UTF8:NEXT MATCH UTF8:scalar-step
      scalar OF ENDOF
      raw-byte OF nip -1 swap ENDOF
   ;MATCH {: cp:n next:n :}
   token at cp ESCAPED? if cp out CODEPOINT-ESCAPE next exit then
   token STR:DATA at +  next at -  >str out VEC:APPEND  next ;

\ Whether the token is a comparison, written with a space each side: a < and
\ a > with only IRI bytes between read as an IRI.
: COMPARE-OP? ( str -- bool )
   {: token:str :}
   token s" <" STR:= token s" <=" STR:= or
   token s" >" STR:= or token s" >=" STR:= or ;

: TOKEN+ ( str bool ^VEC:vector<u8> -- )
   {: token:str spaced:bool out :}
   spaced out VEC:COUNT 0<> and if s"  " out VEC:APPEND then
   0 begin dup token STR:LEN < while token swap out TOKEN-CHAR repeat
   drop ;

\ The slice's tokens as query text on one line, one space parting two where
\ white space or a comment does, and the first and last tokens' kinds.
: TOKENS$ ( ^syntax str -- str n n )
   {: state text:str :}
   state SYNTAX-SOURCE @ STR:DATA {: base :}
   text STR:DATA base - {: start:n :}
   start text STR:LEN + {: past:n :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out :}
   state start LEX-AT TOKEN-KIND @ {: first:n :}
   text STR:DATA false 0 start begin dup past < while
      {: prior after:bool kind:n at:n :}
      state at LEX-AT {: token :}  token TOKEN-TEXT @ {: word:str :}
      word COMPARE-OP? {: cmp:bool :}
      word  prior word STR:DATA <>  after or  cmp or  out TOKEN+
      word str> +  cmp  token TOKEN-KIND @  state SYNTAX-POSITION @
   repeat drop nip nip {: last:n :} out VEC:BYTES first last ;

\ `replace it with E` for the `(E AS ?x)` node n, `(E)` where an operator
\ heads E or a - beside it could join its first or last token to a neighbour.
: ALIAS-FIX ( ^syntax n -- str )
   {: state alias:n :}
   state  state alias TEXT$ TOKENS$ {: e:str first:n last:n :}
   state state alias NODE-A@ NODE-K {: k:n :}
   k N-BINARY = k N-UNARY = or
   last T-NAME = or  last T-LANG = or  last T-WORD = or
   first T-NAME = or  e s" !" STR:STARTS-WITH? or if
      state  state s" (" e JOIN$  s" )" JOIN$
   else e then {: shown:str :}
   state s" replace it with " shown JOIN$ ;

\ ALIAS-FIX's fix where list selects names variable node n, which HAVING
\ runs before; else `add ?x to GROUP BY or wrap it in SAMPLE(?x)`.
: GROUP-FIX ( ^syntax n n -- str )
   {: state name:n selects:n :}
   state selects name ALIAS-OF {: alias:n :}
   alias 0<> if state alias ALIAS-FIX exit then
   state state name TEXT$ FIX-NAME {: var:str :}
   state s" add ?" var JOIN$
   state swap s"  to GROUP BY or wrap it in SAMPLE(?" JOIN$
   state swap var JOIN$
   state swap s" )" JOIN$ ;

\ Rejects leaf n where it is a variable the test fails, its fix from the
\ SELECT list selects, 0 for none; answers what WALK walks next.
: GROUPED-LEAF ( ^syntax n [ n -- bool ] n -- n )
   {: state leaf:n test selects:n :}
   state leaf NODE-K N-VAR = if
      leaf test execute 0= if
         state leaf s" a variable in GROUP BY or in an aggregate"
            state leaf selects GROUP-FIX REJECT-NODE
      then
   then
   state leaf AGGREGATE-CALL? if 0 else state leaf OPERAND then ;

\ Rejects a variable outside aggregates that fails the test.
: CHECK-GROUPED ( ^syntax n [ n -- bool ] n -- )
   {: state expression:n test selects:n :}
   state expression [: test selects GROUPED-LEAF ;] WALK ;

\ Whether GROUP BY, which added to KEYED between the marks, names variable
\ node n.
: GROUP-KEY? ( ^syntax n n n -- bool )
   {: state name:n keys:n grouped:n :}
   state KEYED name PLACE-IN @ {: place:n :}
   place keys > place grouped <= and ;

\ Whether KEYED or PROJECTED, each from its mark, holds variable node n.
: KEY-OR-PROJECTED? ( ^syntax n n n -- bool )
   {: state name:n keys:n projected:n :}
   state KEYED keys name MEMBER?  state PROJECTED projected name MEMBER? or ;

\ The list's first node of kind k, 0 for none.
: KIND-NODE ( ^syntax n n -- n )
   {: state list:n k:n :}
   list begin dup 0<> while
      {: at:n :} state at NODE-A@ {: node:n :}
      state node NODE-K k = if node exit then
      state at NODE-B@
   repeat drop 0 ;

: GROUP-BY-NODE ( ^syntax n -- n )
   {: state query:n :} state state query NODE-D@ N-GROUPBY KIND-NODE ;

\ Counts the addition where it is the variable's first to the set from the mark.
: COUNT-MEMBER ( n ^addition n n -- n )
   {: new set:n mark:n :}
   new ADDITION-SLOT @ STRIDE mod set =
   new ADDITION-BEFORE @ mark <= and if 1+ then ;

\ How many variables the set from the mark holds.
: MEMBER-COUNT ( ^syntax n n -- n )
   {: state set:n mark:n :}
   0 state mark [: set mark COUNT-MEMBER ;] EACH-ADDED ;

\ Whether node n is a variable the set from the mark holds and query n has
\ not listed, which it then has.
: STARRED? ( ^syntax n n n n -- bool )
   {: state query:n set:n mark:n node:n :}
   state node NODE-K N-VAR <> if false exit then
   state set mark node MEMBER? 0= if false exit then
   state SETS node PLACE-IN {: at:^ :}
   at @ query <>  query >U32 at ! ;

\ The variables `*` selects from the set from the mark, in order of first use.
\ Each has a node after the query's own.
: STAR-NAMES ( ^syntax n n n -- n )
   {: state query:n set:n mark:n :}
   0 query state set mark MEMBER-COUNT begin dup 0<> while
      {: list:n node:n count:n :}
      state query set mark node STARRED? if
         state node list CONS node 1+ count 1-
      else list node 1+ count then
   repeat 2drop state swap REVERSE ;

\ The set's variables as a fix writes them, `?a ?b`, in order of first use.
\ A first pass sizes the text, so its bytes are written once.
: VARS-FIX ( ^syntax n n n -- str )
   {: state query:n set:n mark:n :}
   state query set mark STAR-NAMES {: names:n :}
   names 0= if s" " exit then
   0 names begin dup 0<> while
      {: sum:n list:n :}
      sum  state  state state list NODE-A@ TEXT$  FIX-NAME STR:LEN + 2 +
      state list NODE-B@
   repeat drop 1- {: size:n :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR size ALLOC:BYTES drop {: out :}
   0 names begin dup 0<> while
      {: at:n list:n :}
      at 0<> if 32 out at + c! at 1+ else at then {: from:n :}
      [char] ? out from + c!
      state  state state list NODE-A@ TEXT$  FIX-NAME str> {: text width:n :}
      text out from 1+ + width BYTE-COPY
      from 1+ width +  state list NODE-B@
   repeat 2drop  out size >str ;

\ Whether the query uses the variable of the name.
: USED? ( ^syntax str -- bool )
   {: state name:str :}
   state N-VAR name FIRST-NAME 0<> ;

\ The first of the names n, n1, n2 ... the query does not use.
: UNUSED-NAME ( ^syntax -- str )
   {: state :}
   s" n" 1 begin {: name:str k:n :}
      state name USED? 0= if name exit then
      state s" n" k FMT:INT$ JOIN$ k 1+
   again ;

\ The fix of `*` in a grouped query: the variables it may select, else a
\ count under a name the query does not use.
: STAR-FIX ( ^syntax n n -- str )
   {: state query:n keys:n :}
   state KEYED keys MEMBER-COUNT 0= if
      state s" replace * with (COUNT(*) AS ?" state UNUSED-NAME JOIN$
      state swap s" )" JOIN$ exit
   then state s" replace * with " state query KEYED keys VARS-FIX JOIN$ ;

\ The projected variables become the query's names in projection order
\ and join PROJECTED, as an expression may use the names projected before it.
: PROJECT-SCOPE ( ^syntax n n n n bool -- )
   {: state query:n scope:n keys:n projected:n aggregate:bool :}
   state query NODE-FLAGS@ F-STAR and 0<> if
      aggregate if
         state state query QUERY-STAR
            s" SELECT with named variables in a grouped query"
            state query keys STAR-FIX REJECT-TOKEN
      then
      state query state query SCOPED scope STAR-NAMES QUERY-NAMES! exit
   then
   0 state query NODE-A@ begin dup 0<> while
      {: names:n list:n :}
      state list NODE-A@ {: expression:n :}
      state expression true EXPRESSION-CHECK
      aggregate if
         state expression
         [: state swap keys projected KEY-OR-PROJECTED? ;] 0 CHECK-GROUPED
      then
      state expression NODE-K N-ALIAS = if
         state expression NODE-B@ {: name:n :}
         state SCOPED scope name CHECK-FRESH
         state PROJECTED projected name FRESH-VAR
         state name names CONS
      else
         state PROJECTED projected expression MEMBER? if names else
            state PROJECTED projected expression SCOPE-ADD
            state expression names CONS
         then
      then state list NODE-B@
   repeat drop {: names:n :}
   state query state names REVERSE QUERY-NAMES! ;

\ Adds the variable of an addition to SCOPED to PROJECTED from the mark.
: PROJECT-ADDED ( ^syntax ^addition n -- )
   {: state new projected:n :}
   new ADDITION-SLOT @ STRIDE /mod {: set:n k:n :}
   set SCOPED = if state PROJECTED projected k ADD-NUMBER then ;

\ Adds the variables SCOPED holds from the first mark to PROJECTED.
: PROJECT-SCOPED ( ^syntax n n -- )
   {: state scope:n projected:n :}
   state scope [: state swap projected PROJECT-ADDED ;] EACH-ADDED ;

: QUERY-MODIFIERS ( ^syntax n n n n bool -- )
   {: state query:n keys:n grouped:n projected:n aggregate:bool :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: modifier:n :}
      state modifier NODE-K dup N-ORDER = swap N-HAVING = or if
         state modifier NODE-A@ {: expression:n :}
         state expression true EXPRESSION-CHECK
         aggregate if
            state expression
            state modifier NODE-K N-ORDER = if
               [: state swap keys projected KEY-OR-PROJECTED? ;] 0
            else
               [: state swap keys grouped GROUP-KEY? ;] state query NODE-A@
            then
            CHECK-GROUPED
         then
      then state list NODE-B@
   repeat drop ;

\ Whether leaf n may differ between solutions equal on the names.
: GROUP-VARIES? ( ^syntax n -- bool )
   {: state leaf:n :}
   state leaf NODE-K {: kind:n :}
   kind N-CALL <> if false exit then
   state leaf AGGREGATE? state leaf EXISTS-CALL? or state leaf
   VOLATILE-CALL? or ;

\ Clears the flag at a variable the test is false of or a leaf that
\ GROUP-VARIES?.
: SAME-LEAF ( bool ^syntax n [ n -- bool ] -- bool n )
   {: same:bool state leaf:n test :}
   state leaf NODE-K N-VAR = if leaf test execute same and 0 exit then
   state leaf GROUP-VARIES? if false 0 exit then
   same state leaf OPERAND ;

\ Flags query n F-ORDER-VARIES by the names it selects, which the set holds
\ from the mark.
: FLAG-ORDER ( ^syntax n n n -- )
   {: state query:n set:n mark:n :}
   true state query NODE-D@ begin dup 0<> while
      {: named:bool list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K N-ORDER = if
         named state state m NODE-A@
         [: [: >r state set mark r> MEMBER? ;] SAME-LEAF ;] WALK
      else named then state list NODE-B@
   repeat drop
   if exit then state state query QUERY-INFO F-ORDER-VARIES NODE-FLAGS! ;

\ Whether solutions equal on the names query n, a SELECT DISTINCT, selects are
\ equal on ORDER BY's keys.
: ORDER-NAMED? ( ^syntax n -- bool )
   {: state query:n :}
   state state query QUERY-INFO NODE-FLAGS@ F-ORDER-VARIES and 0= ;

: HOLDS-KIND? ( ^syntax n n -- bool ) KIND-NODE 0<> ;

\ Whether each GROUP BY key of query n is a variable, or a `(E AS ?k)`,
\ whose name the set holds from the mark.
: KEYS-NAMED? ( ^syntax n n n -- bool )
   {: state query:n set:n mark:n :}
   state query GROUP-BY-NODE {: by:n :}
   by 0= if true exit then
   state by NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: key:n :}
      state key NODE-K N-ALIAS = if state key NODE-B@ else key then
      {: name:n :}
      state name NODE-K N-VAR <> if false exit then
      state set mark name MEMBER? 0= if false exit then
      state list NODE-B@
   repeat drop true ;

\ Whether query n groups, by keys the set holds from the mark, and no trailing
\ VALUES joins its groups: one solution each, distinct on the set's names.
: GROUPS-DISTINCT? ( ^syntax n n n -- bool )
   {: state query:n set:n mark:n :}
   state query QUERY-VALUES@ 0<> if false exit then
   state query GROUP-BY-NODE 0= state query QUERY-AGGREGATES 0= and if
      false exit
   then state query set mark KEYS-NAMED? ;

\ The one subquery group n holds, in nested groups or not, beside FILTERs
\ and BINDs alone, which neither repeat a solution; else 0.
: LONE-SUBQUERY ( ^syntax n -- n )
   {: state group:n :}
   0 state group NODE-A@ begin dup 0<> while
      {: found:n list:n :} state list NODE-A@ {: pattern:n :}
      state pattern NODE-K {: kind:n :}
      kind N-FILTER = kind N-BIND = or if found else
         found 0<> if 0 exit then
         kind N-SELECT = if pattern else
            kind N-GROUP = if state pattern RECURSE else 0 then
         then dup 0= if exit then
      then state list NODE-B@
   repeat drop ;

\ Whether query n, without trailing VALUES, groups by keys it projects or,
\ ungrouped, reads alone one subquery that does and projects its keys; the set
\ holds the names it projects from the mark.
: DISTINCT-ALREADY? ( ^syntax n n n bool -- bool )
   {: state query:n set:n mark:n aggregate:bool :}
   aggregate if state query set mark GROUPS-DISTINCT? exit then
   state query QUERY-VALUES@ 0<> if false exit then
   state state query NODE-B@ LONE-SUBQUERY {: sub:n :}
   sub 0= if false exit then
   state sub set mark KEYS-NAMED? 0= if false exit then
   state SET-MARK {: own:n :}
   state PROJECTED own state sub QUERY-NAMES LIST-ADD
   state sub PROJECTED own GROUPS-DISTINCT? ;

\ Clears query n's F-DISTINCT where it is DISTINCT-ALREADY?.
: DROP-DISTINCT ( ^syntax n n n bool -- )
   {: state query:n set:n mark:n aggregate:bool :}
   state query set mark aggregate DISTINCT-ALREADY? if
      state query state query NODE-FLAGS@ F-DISTINCT invert and NODE-FLAGS!
   then ;

\ Turns SELECT DISTINCT of variables not already distinct into GROUP BY of
\ them, grouping a union branch by branch on native columns before terms.
: DISTINCT-GROUPS ( ^syntax n bool -- )
   {: state query:n aggregate:bool :}
   aggregate state query NODE-K N-SELECT <> or if exit then
   state query NODE-FLAGS@ {: flags:n :}
   flags F-DISTINCT and 0= flags F-STAR and 0<> or if exit then
   state query QUERY-VALUES@ 0<> if exit then
   state state query NODE-D@ N-HAVING HOLDS-KIND? if exit then
   state state query NODE-A@ N-ALIAS HOLDS-KIND? if exit then
   state query ORDER-NAMED? 0= if exit then
   state N-GROUPBY state query QUERY-NAMES UNARY-NODE {: by:n :}
   state state query QUERY-NAMES NODE-A@ {: first:n :}
   state by state first NODE-TOKEN@ NODE-TOKEN!
   state query state by state query NODE-D@ CONS NODE-D!
   state query flags F-DISTINCT invert and NODE-FLAGS! ;

\ Makes query n, a SELECT DISTINCT, one that groups or needs no DISTINCT where
\ it can; its names in scope and projected are past the marks.
: REWRITE-DISTINCT ( ^syntax n n n bool -- )
   {: state query:n scope:n projected:n aggregate:bool :}
   state query NODE-FLAGS@ {: flags:n :}
   flags F-DISTINCT and 0= if exit then
   flags F-STAR and 0<> if SCOPED scope else PROJECTED projected then
   {: set:n mark:n :}
   state query set mark FLAG-ORDER
   state query [: set mark aggregate DROP-DISTINCT ;] UNDONE
   state query aggregate DISTINCT-GROUPS ;

\ Drops a subquery's ORDER BY with no slice once checked, and the aggregates
\ only it calls, but not those that alone make the solutions one group.
: DROP-UNREAD-ORDER ( ^syntax n -- )
   {: state query:n :}
   query state SYNTAX-ROOT @ = if exit then
   state query NODE-D@ {: list:n :}
   state list N-LIMIT HOLDS-KIND? state list N-OFFSET HOLDS-KIND? or if
      exit
   then
   state list N-ORDER HOLDS-KIND? 0= if exit then
   0 list begin dup 0<> while
      {: prev:n at:n :} state at NODE-B@ {: next:n :}
      state state at NODE-A@ NODE-K N-ORDER = if
         prev 0= if state query next NODE-D! else state prev next NODE-B! then
         prev
      else at then next
   repeat 2drop
   state query FIND-AGGREGATES {: kept:n :}
   kept 0<> state query GROUP-BY-NODE 0<> or if
      state query kept QUERY-AGGREGATES!
   then ;

: CHECK-QUERY ( ^syntax n -- )
   {: state query:n :}
   state SET-MARK {: scope:n :}
   state state query NODE-B@ SCOPE
   state query GROUP-BY-NODE {: grouping:n :}
   state query FIND-AGGREGATES {: aggregates:n :}
   state query aggregates QUERY-AGGREGATES!
   aggregates 0<> grouping 0<> or {: aggregate:bool :}
   state SET-MARK {: keys:n :}
   grouping 0<> if
      state state grouping NODE-A@ scope keys GROUPED-NAMES
   then
   state SET-MARK {: grouped:n :}
   state query QUERY-VALUES@ {: data:n :}
   data 0<> if
      state data SCOPE
      aggregate if state KEYED keys state data NODE-A@ LIST-ADD then
   then
   state SET-MARK {: projected:n :}
   state query NODE-K N-SELECT = if
      state query scope keys projected aggregate PROJECT-SCOPE
   else
      \ ORDER BY of a grouped ASK may name what is in scope.
      aggregate if state scope projected PROJECT-SCOPED then
   then
   state query keys grouped projected aggregate QUERY-MODIFIERS
   state query DROP-UNREAD-ORDER
   state query scope projected aggregate REWRITE-DISTINCT ;

: INSTALL-VALIDATION ( -- )
   ['] PATTERN-SCOPE is SCOPE
   ['] CHECK-QUERY is QUERY-SCOPE ;

INSTALL-VALIDATION

;package
