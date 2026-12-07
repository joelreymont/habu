\ An expression under a name, BIND's or SELECT's: its identity, its SQL,
\ its aggregate and the CTE that evaluates it.
\
\ A BIND's variable is its expression, written at each read however many
\ there are: computing it once in a lateral join measured 0.4% faster on
\ Zen's corpus, 1% on its statement with the most copies. One
\ that calls RAND, UUID, STRUUID or
\ a value-building function outside an aggregate, or that PostgreSQL
\ would plan as more than MOST-COPIED bytes, is a column of a derived
\ table of the bindings so far: each solution then evaluates a building
\ call once, which its share of the byte limit counts on. Each of the
\ group's FILTERs whose every variable, an EXISTS's included, those
\ bindings bind always and that calls no RAND, UUID or STRUUID holds in
\ that table, which no condition outside it reaches: there it keeps the
\ same rows, and such a variable keeps its value through the items after.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/siphash.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-arms.f

package SPARQL
private

\ The bytes a read of a BIND's variable may copy, doubled by a BIND read
\ twice; a chain of 100 LATERAL BINDs took PostgreSQL's planner 2.9 GB.
4096 constant MOST-COPIED

\ An ORDER BY or GROUP BY key's expression and its EXPRESSION-HASH.
STRUCTURE hashed DERIVE addr FIELD node n FIELD digest n ;STRUCTURE

: HEADED? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K {: k:n :}
   k N-CALL = k N-UNARY = or k N-BINARY = or
   k N-LIST = or k N-ORDER = or 0= if false exit then
   state node VOLATILE-CALL? 0= ;

\ Whether nodes a and b of one kind are one head by text and flags; a node
\ that is not HEADED? is one with no other.
: SAME-HEAD? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   state a HEADED? 0= if false exit then
   state a TEXT$ state b TEXT$ STR:=
   state a NODE-FLAGS@ state b NODE-FLAGS@ = and ;

\ Whether expressions a and b are one: one term, or one head over parts that
\ are one.
: SAME-EXPRESSION? ( ^plan n n -- bool )
   {: plan a:n b:n :}
   a b = if true exit then
   plan TREE {: state :}
   a 0= b 0= or if false exit then
   state a NODE-K {: k:n :}
   state b NODE-K k <> if false exit then
   k N-UNDEF <= if plan a b SAME-NODE? exit then
   state a b SAME-HEAD? 0= if false exit then
   plan state a NODE-A@ state b NODE-A@ RECURSE 0= if false exit then
   plan state a NODE-B@ state b NODE-B@ RECURSE 0= if false exit then
   plan state a NODE-C@ state b NODE-C@ RECURSE ;

\ Absorbs expression e, or 0, so that expressions SAME-EXPRESSION? finds
\ one absorb the same words.
: ABSORB-EXPRESSION ( ^plan ^SIPHASH:state n -- )
   {: plan sip e:n :}
   e 0= if sip -1 SIPHASH:ABSORB-WORD exit then
   plan TREE {: state :}
   state e NODE-K {: k:n :}
   k N-UNDEF <= if
      sip k SIPHASH:ABSORB-WORD
      state e VARIABLE? if sip state e TEXT$ ABSORB-TEXT exit then
      sip e SIPHASH:ABSORB-WORD exit
   then
   state e HEADED? 0= if sip e SIPHASH:ABSORB-WORD exit then
   sip k SIPHASH:ABSORB-WORD sip state e TEXT$ ABSORB-TEXT
   sip state e NODE-FLAGS@ SIPHASH:ABSORB-WORD
   plan sip state e NODE-A@ RECURSE
   plan sip state e NODE-B@ RECURSE
   plan sip state e NODE-C@ RECURSE ;

: EXPRESSION-HASH ( ^plan n -- n )
   {: plan e:n :}
   plan PLAN-STRINGS INTERNS-HASH {: sip :}
   plan sip e ABSORB-EXPRESSION sip SIPHASH:FINISH ;

\ Whether seen holds an expression one with e; adds e if not.
: SEEN? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ e:n :}
   plan e EXPRESSION-HASH {: h:n :}
   seen VEC:COUNT 0 ?do
      seen i VEC:AT HASHED-DIGEST @ h = if
         plan seen i VEC:AT HASHED-NODE @ e SAME-EXPRESSION? if
            true unloop exit
         then
      then
   loop
   seen VEC:PUSH {: k:^ :} e k HASHED-NODE ! h k HASHED-DIGEST ! false ;

\ A vector of keys, room for those of the list.
: NEW-SEEN ( ^plan n -- ^VEC:vector<hashed> )
   {: plan list:n :}
   plan AL 0 [type] hashed VEC:NEW {: seen:^ :}
   seen plan TREE list LIST-LENGTH VEC:RESERVE seen ;

\ Appends the expression's SQL over the relation's bindings through the
\ substitution to v, its scope as long-lived as v's texts.
: +EXPRESSION ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ e:n :}
   plan PLAN-SCOPE @ {: outer:^ :}
   plan PLAN-OUT @ {: out:^ :}
   v REL-TEXTS @ TEXTS-AL @ {: al:^ :}
   al plan r RELATION-BINDINGS @ SEEN plan PLAN-SCOPE !
   v plan PLAN-OUT ! plan e SQL-EXPRESSION
   outer plan PLAN-SCOPE ! out plan PLAN-OUT ! ;

: EXPRESSION-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ e:n :}
   plan NEW-SQL {: v:^ :} plan v r e +EXPRESSION v ;

\ The index of the plan's aggregate that is one with the call of hash h,
\ or -1.
: HASHED-AGGREGATE ( ^plan n n -- n )
   {: plan call:n h:n :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT AGGREGATE-DIGEST @ h = if
         plan as i VEC:AT AGGREGATE-NODE @ call SAME-EXPRESSION? if
            i unloop exit
         then
      then
   loop -1 ;

\ The index of the plan's aggregate that is one with expression e, or -1.
: FIND-AGGREGATE ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e AGGREGATE-CALL? 0= if -1 exit then
   plan e plan e EXPRESSION-HASH HASHED-AGGREGATE ;

\ Whether shape k may hold a blank node: it holds any term.
: BLANKS? ( ^plan n -- bool )
   SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF true ENDOF
      uris OF false ENDOF
      literals OF drop false ENDOF
   ;MATCH ;

\ Whether no term the store holds is a blank node: a term slot holds a
\ uri or a literal, and a query makes no blank node.
: BLANKLESS? ( ^plan -- bool )
   {: plan :}
   plan PLAN-STORE @ STORE-SHAPES @ VEC:COUNT 0 ?do
      plan i BLANKS? if false unloop exit then
   loop true ;

\ The variable the IF call's condition tests with BOUND, else -1.
: BOUND-TESTED ( ^plan n -- n )
   {: plan call:n :}
   plan TREE {: state :}
   state state call NODE-A@ NODE-A@ {: test:n :}
   state test NODE-K N-CALL <> if -1 exit then
   state test s" BOUND" CALL-IS? 0= if -1 exit then
   plan state state test NODE-A@ NODE-A@ FOUND-VAR ;

\ Whether expression e over r's bindings always has a value, variable given
\ counted bound (-1 for none); STR of a blank node is NULL.
: SURE-GIVEN? ( ^plan ^relation n n -- bool )
   {: plan r:^ e:n given:n :}
   plan TREE {: state :}
   state e CONSTANT? if true exit then
   plan r e BOUND? if true exit then
   given -1 > plan e FOUND-VAR given = and if true exit then
   state e NODE-K N-CALL = if
      state e NODE-A@ {: args:n :}
      state e s" COALESCE" CALL-IS? if
         args begin dup 0<> while
            {: each:n :}
            plan r state each NODE-A@ given RECURSE if true exit then
            state each NODE-B@
         repeat drop
      then
      state e s" STR" CALL-IS? if
         plan BLANKLESS? 0= if false exit then
         plan r state args NODE-A@ given RECURSE exit
      then
      state e s" IF" CALL-IS? if
         state args NODE-B@ {: rest:n :}
         state rest NODE-A@ state state rest NODE-B@ NODE-A@
         {: a:n b:n :}
         plan e BOUND-TESTED {: v:n :}
         v 0< if false exit then
         plan r b given RECURSE 0= if false exit then
         plan r a v RECURSE exit
      then
   then
   plan e FIND-AGGREGATE {: k:n :}
   k 0< if false exit then
   plan PLAN-AGGREGATES @ k VEC:AT AGGREGATE-ALWAYS @ ;

: SURE? ( ^plan ^relation n -- bool ) -1 SURE-GIVEN? ;

\ Answers a binding of its own: VALUE-OF's may be in r's bindings. It and
\ its scope are in the work arena; mark before the call, cut once it is read.
: VALUE-OVER ( ^plan ^relation n -- ^binding )
   {: plan r:^ e:n :}
   plan PLAN-SCOPE @ {: outer:^ :}
   plan WORK-AL plan r RELATION-BINDINGS @ SEEN plan PLAN-SCOPE !
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e FORM-OF VALUED? work mark ARENA:CUT
   if plan e VALUE-OF else NULL-PTR then {: o:^ :}
   outer plan PLAN-SCOPE !
   plan WORK-AL [type] binding ALLOC:NEW {: b:^ :}
   o NULL-PTR <> if
      b o TAKE o BINDING-ALWAYS @ b BINDING-ALWAYS ! b exit
   then
   b -1 GENERIC plan r e EXPRESSION-SQL s" " SET-BINDING b ;

: BIND-SPREAD ( ^VEC:vector<binding> n n ^spread ^rel -- )
   {: list:^ var:n shape:n sp:^ x:^ :}
   list var shape x s" " BIND sp list LAST BINDING-SPREAD ! ;

\ Appends a binding of var to x, of o's value's shape and spread; o may
\ be list's, which the append can move.
: BIND-VALUE ( ^VEC:vector<binding> n ^binding ^rel -- )
   {: list:^ var:n o:^ x:^ :}
   list var o BINDING-SHAPE @ o BINDING-SPREAD @ x BIND-SPREAD ;

: +COPIED ( ^plan ^relation n ^binding -- )
   {: plan r:^ var:n o:^ :}
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v o BINDING-SQL @ +REL v s" )" +SQL
   r RELATION-BINDINGS @ var o v BIND-VALUE ;

\ Appends ` x AS aK` for each of the plan's aggregates, after a comma
\ where a column precedes it.
: +AGGREGATE-COLUMNS ( ^plan ^rel bool -- )
   {: plan out:^ more:bool :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      more i 0<> or if out s" ," +SQL then
      out s"  " +SQL out as i VEC:AT AGGREGATE-SQL @ +REL
      out s"  AS a" +SQL out i +INT
   loop ;

\ Points the plan's aggregates at their columns under the alias.
: RENAME-AGGREGATES ( ^plan str -- )
   {: plan alias:str :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      plan NEW-SQL {: c:^ :}
      c alias +SQL c s" .a" +SQL c i +INT
      c as i VEC:AT AGGREGATE-SQL !
   loop ;

\ t, a derived table, read through a materialized CTE: PostgreSQL runs it
\ once where it may rerun t per joined row, and copies no column of it.
: THROUGH-CTE ( ^plan ^rel -- ^rel )
   {: plan t:^ :}
   plan NEW-SQL {: out:^ :}
   out s" (WITH c AS MATERIALIZED " +TEXT out t +REL
   out s"  SELECT * FROM c)" +TEXT out ;

\ r's solutions as a materialized CTE's table; with grouped, the plan's
\ aggregates too. Its select list names each live binding of r again, so a
\ chain of k evaluated aliases names O(k^2) columns; MOST bounds k.
: CTE-TABLE ( ^plan ^relation bool -- ^rel )
   {: plan r:^ grouped:bool :}
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT plan out r +SELECT-LIST
   grouped if plan out true +AGGREGATE-COLUMNS then
   plan out r +FROM-WHERE out s" )" +TEXT plan out THROUGH-CTE ;

\ r reads its solutions, var bound to value o, through a CTE, not a
\ LATERAL or OFFSET 0 table; its columns' terms and parts copy nothing.
: +EVALUATED ( ^plan ^relation n ^binding bool -- )
   {: plan r:^ var:n o:^ grouped:bool :}
   r RELATION-BINDINGS @ {: cols:^ :}
   cols var o o BINDING-SQL @ BIND-VALUE
   plan r grouped CTE-TABLE plan NEW-SQL {: t:^ from:^ :}
   plan t from +AS {: alias:str :}
   plan alias cols RELABEL
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      0 b BINDING-SQL @ REL-COPIES ! 0 b BINDING-SPREAD @ SET-PART-COPIES
   loop
   grouped if plan alias RENAME-AGGREGATES then
   from plan NEW-CLAUSE cols r INIT-RELATION ;

\ +EVALUATED of r's bindings read after item it, NULL-PTR an Extend step;
\ false, binding nothing, where no later reader or the substitution reads.
: +LIVE-EVALUATED ( ^plan ^item ^relation n ^binding -- bool )
   {: plan it:^ r:^ var:n o:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED
   plan var LIVE? plan plan PLAN-OUTER @ var BOUND-IN NULL-PTR <> or
   {: kept:bool :}
   kept if plan r DROP-DEAD then
   work mark ARENA:CUT
   kept if plan r var o it NULL-PTR = +EVALUATED then kept ;

\ The bytes of the spread's parts' sql and their copies, 0 for no spread.
: PART-BYTES ( ^spread -- n )
   {: sp:^ :} sp NULL-PTR = if 0 exit then
   0 sp PART-COUNT 0 ?do
      sp i PART-AT SPREAD-PART-SQL @ dup NULL-PTR = if drop
      else dup SQL-LEN swap COPIES + + then
   loop ;

\ Binds ?x of `(e AS ?x)` or BIND(e AS ?x), item it, in r, applying the
\ group's filters it can before an evaluated one.
: +ALIAS ( ^plan ^item ^relation n ^VEC:vector<n> -- )
   {: plan it:^ r:^ e:n filters:^ :}
   plan TREE {: state :}
   plan state e NODE-B@ VAR {: var:n :}
   state e NODE-A@ {: value:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r value VALUE-OVER {: o:^ :} o BINDING-SQL @ {: x:^ :}
   state value VOLATILE? state value BUILT? or
   x SQL-LEN x COPIES + o BINDING-SPREAD @ PART-BYTES + MOST-COPIED > or if
      plan r filters +EARLY-FILTERS
      plan it r var o +LIVE-EVALUATED
   else plan r var o +COPIED true then
   work mark ARENA:CUT 0= if exit then
   r RELATION-BINDINGS @ LAST {: b:^ :}
   plan r value SURE? b BINDING-ALWAYS !
   plan b r RELATION-WHERE @ +OUTER ;

;package
