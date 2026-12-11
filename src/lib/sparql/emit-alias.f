\ An expression under a name, BIND's or SELECT's: its identity, its SQL,
\ its aggregate and the table that evaluates it.
\
\ A BIND's variable is its expression, written at each read. One that calls
\ a value-building function outside an aggregate, or that is too long to copy
\ into each read, is a column of a lateral `(SELECT e AS vK, ... OFFSET 0)` on
\ the FROM: each solution evaluates a building call once, which its share of
\ the byte limit counts on. So is one that computes a value, can raise no
\ error, calls no EXISTS and is read twice or more after it.
\ Without OFFSET 0 PostgreSQL pulls the subquery up and copies e into each
\ reader. A run of such values, a query's SELECT expressions or BINDs
\ with only FILTERs between them, shares one lateral; a value that reads
\ one of them, or a copy of one, opens the next.
\
\ One whose value is a variable, or an IF settled to one, is a copy of that
\ variable's binding as it stands there, however long its SQL.
\
\ PostgreSQL may run a lateral below a join, a semi or anti join or a
\ condition before it, so its building calls would count rows these drop.
\ A building value's lateral therefore joins a stand, r's solutions so far
\ as one table `(SELECT ... OFFSET 0)`, unless r has no condition and its
\ FROM is a stand or nothing, then laterals; the CTE below is a stand too.
\
\ A copied value that calls EXISTS outside an aggregate becomes a stand's
\ column before the first value that reads it; one that can raise no error and
\ is read twice or more after it, a FILTER's whole conjunct that is its variable
\ not counted, at the run's end too, unless a copy the stand would evaluate can
\ raise. So a row evaluates that EXISTS once, hashed where PostgreSQL can hash
\ it. A FILTER applied before the stand, or where none is made, reads a copy: a
\ whole conjunct stays a semi join or a subplan, and any other read evaluates
\ the EXISTS again. The run's stand comes after the FILTERs that may apply early
\ and the conjuncts that are such a value's variable, less the FILTERs these
\ make whole. After a value r is quiet, settled with no condition and no FILTER
\ pending, where it makes a stand reading a copied EXISTS value or r already is
\ one: a building value after it then makes no stand.
\
\ A value's reads count up to the first fence after it, past which they read
\ one column of a table and count once together: a later BIND that is volatile,
\ reads a copied EXISTS value or builds, unless r is quiet with only BINDs
\ between; a walk neither end of which is given, from an end bound there, whose
\ rest is a CTE; a union that may join by arms or an OPTIONAL that may join
\ branch by branch, each through a CTE of the solutions so far; with the value
\ bound always, a joined item meeting it; and the run's table: its volatile
\ one, pending past the value, at the first item past the run's BINDs; else
\ its stand, where an EXISTS value read twice waits and no binding before it,
\ value of the run from it on or column of the joined items and walks after
\ the run can raise, at the first item past those joined items and walks;
\ either at the group's end where no item follows. A
\ FILTER the fence's site applies before its table reads a copy and counts in
\ full; at a walk or union, which its run's order may move, it is one that
\ may apply over the bindings of the whole run.
\
\ Values that call RAND, UUID or STRUUID are columns of a derived table of
\ the bindings so far, one table for a run of them, read through a
\ materialized CTE: PostgreSQL may run a lateral once or serve it from a
\ Memoize cache, which would give rows one value. The run ends before a
\ value that builds, reads one of its values or a copied EXISTS value, or
\ would be a lateral's column, before a FILTER that may apply early reads
\ one, and at a variable the substitution binds; a value copied in the run
\ is a column of the table too. Each of the group's FILTERs that may apply
\ early holds in that table, or in a stand, which no condition outside it
\ reaches. A volatile value that calls EXISTS reads a stand, whose row that
\ EXISTS's own draws read.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/parse.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/siphash.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-arms.f

package SPARQL
private

\ In idle and lateral r's FROM is a stand or none, then laterals; in open and
\ open-lateral it may hold more; volatile and both bind values no CTE has yet.
ENUM run-state idle lateral open open-lateral volatile both ;ENUM

\ A run's state, set only by NEW-EXTENSION and the words below; its open
\ lateral's text, alias and the variables reading it; its volatile variables;
\ its copied variables that call EXISTS and are no stand's columns yet, and of
\ those the ones that can raise no error, read twice or more.
STRUCTURE extension DERIVE addr
   FIELD state run-state
   FIELD lateral ^rel FIELD alias str FIELD inside nullable<VEC:vector<n>>
   FIELD volatile nullable<VEC:vector<n>> FIELD asked nullable<VEC:vector<n>>
   FIELD twice nullable<VEC:vector<n>>
;STRUCTURE

: LATERAL-OPEN? ( ^extension -- bool )
   EXTENSION-STATE @ MATCH run-state
      idle OF false ENDOF  lateral OF true ENDOF
      open OF false ENDOF  open-lateral OF true ENDOF
      volatile OF false ENDOF  both OF true ENDOF
   ;MATCH ;

: VOLATILE-PENDING? ( ^extension -- bool )
   EXTENSION-STATE @ MATCH run-state
      idle OF false ENDOF  lateral OF false ENDOF
      open OF false ENDOF  open-lateral OF false ENDOF
      volatile OF true ENDOF  both OF true ENDOF
   ;MATCH ;

: SETTLED? ( ^extension -- bool )
   EXTENSION-STATE @ MATCH run-state
      idle OF true ENDOF  lateral OF true ENDOF
      open OF false ENDOF  open-lateral OF false ENDOF
      volatile OF false ENDOF  both OF false ENDOF
   ;MATCH ;

: LATERAL-OPENED ( ^extension -- )
   {: ext:^ :} ext EXTENSION-STATE @ MATCH run-state
      idle OF RUN-STATE-LATERAL ENDOF  lateral OF RUN-STATE-LATERAL ENDOF
      open OF RUN-STATE-OPEN-LATERAL ENDOF
      open-lateral OF RUN-STATE-OPEN-LATERAL ENDOF
      volatile OF RUN-STATE-BOTH ENDOF  both OF RUN-STATE-BOTH ENDOF
   ;MATCH ext EXTENSION-STATE ! ;

: LATERAL-CLOSED ( ^extension -- )
   {: ext:^ :} ext EXTENSION-STATE @ MATCH run-state
      idle OF RUN-STATE-IDLE ENDOF  lateral OF RUN-STATE-IDLE ENDOF
      open OF RUN-STATE-OPEN ENDOF  open-lateral OF RUN-STATE-OPEN ENDOF
      volatile OF RUN-STATE-VOLATILE ENDOF  both OF RUN-STATE-VOLATILE ENDOF
   ;MATCH ext EXTENSION-STATE ! ;

: VOLATILE-BOUND ( ^extension -- )
   {: ext:^ :} ext EXTENSION-STATE @ MATCH run-state
      idle OF RUN-STATE-VOLATILE ENDOF  lateral OF RUN-STATE-BOTH ENDOF
      open OF RUN-STATE-VOLATILE ENDOF  open-lateral OF RUN-STATE-BOTH ENDOF
      volatile OF RUN-STATE-VOLATILE ENDOF  both OF RUN-STATE-BOTH ENDOF
   ;MATCH ext EXTENSION-STATE ! ;

: STAND-MADE ( ^extension -- )
   {: ext:^ :} ext EXTENSION-STATE @ MATCH run-state
      idle OF RUN-STATE-IDLE ENDOF  lateral OF RUN-STATE-LATERAL ENDOF
      open OF RUN-STATE-IDLE ENDOF  open-lateral OF RUN-STATE-LATERAL ENDOF
      volatile OF RUN-STATE-IDLE ENDOF  both OF RUN-STATE-LATERAL ENDOF
   ;MATCH ext EXTENSION-STATE !
   INDEXES ext EXTENSION-ASKED !  INDEXES ext EXTENSION-TWICE ! ;

: JOIN-MADE ( ^extension -- )
   {: ext:^ :} ext EXTENSION-STATE @ MATCH run-state
      idle OF RUN-STATE-OPEN ENDOF  lateral OF RUN-STATE-OPEN-LATERAL ENDOF
      open OF RUN-STATE-OPEN ENDOF
      open-lateral OF RUN-STATE-OPEN-LATERAL ENDOF
      volatile OF RUN-STATE-VOLATILE ENDOF  both OF RUN-STATE-BOTH ENDOF
   ;MATCH ext EXTENSION-STATE ! ;

\ A vector of keys, room for those of the list.
: NEW-SEEN ( ^plan n -- ^VEC:vector<hashed> )
   {: plan list:n :}
   plan AL 0 [type] hashed VEC:NEW {: seen:^ :}
   seen plan TREE list LIST-LENGTH VEC:RESERVE seen ;

\ Appends the expression's SQL over the relation's bindings through the
\ substitution to v, its scope as long-lived as v's texts.
: +EXPRESSION ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ e:n :}
   plan PLAN-SCOPE @ {: outer :}
   plan PLAN-OUT @ {: out:^ :}
   v REL-TEXTS @ TEXTS-AL @ {: al:^ :}
   al plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   v plan PLAN-OUT ! plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: m0:n :} plan e FORM-OF {: f:^ :}
   work ARENA:MARK {: m1:n :} plan e f TERM-OF+ plan m0 m1 DROP-FORMS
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
         plan TREE as i VEC:AT AGGREGATE-NODE @ call SAME-EXPRESSION? if
            i unloop exit
         then
      then
   loop -1 ;

\ Keeps index k of the plan's aggregates for the call PARSE made.
: KEEP-AGGREGATE ( ^plan n n -- )
   {: plan call:n k:n :}
   plan PLAN-NUMBERS @ {: numbers:^ :}
   call numbers VEC:COUNT < if k 1+ >U16 numbers call VEC:AT ! then ;

\ The index kept for the aggregate call, or -1 where none is kept or the
\ plan's aggregate there is not one with it: another query's index.
: KEPT-AGGREGATE ( ^plan n -- n )
   {: plan call:n :}
   plan PLAN-NUMBERS @ {: numbers:^ :}
   call numbers VEC:COUNT < 0= if -1 exit then
   numbers call VEC:AT @ 1- {: k:n :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   k 0< k as VEC:COUNT < 0= or if -1 exit then
   plan TREE as k VEC:AT AGGREGATE-NODE @ call SAME-EXPRESSION?
   if k else -1 then ;

\ The index of the plan's aggregate that is one with expression e, or -1.
\ A call no kept index answers is hashed: one equal to an aggregate of the
\ plan but not among its query's calls.
: FIND-AGGREGATE ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e AGGREGATE-CALL? 0= if -1 exit then
   plan e KEPT-AGGREGATE {: k:n :}
   k -1 > if k exit then
   plan e plan TREE e EXPRESSION-HASH HASHED-AGGREGATE ;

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
   state test OP-BOUND OP? 0= if -1 exit then
   plan state state test NODE-A@ NODE-A@ FOUND-VAR ;

\ Whether e over bs always has a value, variable given (-1 for none) and each
\ name known marks counted bound; STR of a blank node is NULL.
: SURE-GIVEN? ( ^plan ^VEC:vector<binding> n n nullable<u8> -- bool )
   {: plan bs:^ e:n given:n known :}
   plan TREE {: state :}
   state e CONSTANT? if true exit then
   plan bs e BINDS-NODE? if true exit then
   given -1 > plan e FOUND-VAR given = and if true exit then
   known MATCH nullable
      none OF ENDOF
      some OF {: names:^ :}
         state e NODE-K N-VAR = if
            names state e NODE-VALUE@ + c@ 0<> if true exit then
         then
      ENDOF
   ;MATCH
   state e NODE-K N-CALL = if
      state e NODE-A@ {: args:n :}
      state e OP-COALESCE OP? if
         args begin dup 0<> while
            {: each:n :}
            plan bs state each NODE-A@ given known RECURSE if true exit then
            state each NODE-B@
         repeat drop
      then
      state e OP-STR OP? if
         plan BLANKLESS? 0= if false exit then
         plan bs state args NODE-A@ given known RECURSE exit
      then
      state e OP-IF OP? if
         state args NODE-B@ {: rest:n :}
         state rest NODE-A@ state state rest NODE-B@ NODE-A@
         {: a:n b:n :}
         plan e BOUND-TESTED {: v:n :}
         v 0< if false exit then
         known MATCH nullable
            none OF false ENDOF
            some OF plan v NAME-NUMBER + c@ 0<> ENDOF
         ;MATCH
         plan bs v BINDS-ALWAYS? or 0= if
            plan bs b given known RECURSE 0= if false exit then
         then
         plan bs a v known RECURSE exit
      then
   then
   plan e FIND-AGGREGATE {: k:n :}
   k 0< if false exit then
   plan PLAN-AGGREGATES @ k VEC:AT AGGREGATE-ALWAYS @ ;

: SURE? ( ^plan ^relation n -- bool )
   swap RELATION-BINDINGS @ swap -1 NULLABLE:NONE SURE-GIVEN? ;

\ In the work arena, as its scope is: mark before the call, cut once read.
: VALUE-OVER ( ^plan ^relation n -- ^binding )
   {: plan r:^ e:n :}
   plan PLAN-SCOPE @ {: outer :}
   plan WORK-AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan WORK-AL [type] binding ALLOC:NEW {: b:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e FORM-OF {: f:^ :} work ARENA:MARK {: m1:n :}
   f VALUED? if
      plan e f b VALUE-AT plan mark m1 DROP-FORMS
      outer plan PLAN-SCOPE ! b exit
   then
   plan NEW-SQL {: v:^ :} plan PLAN-OUT @ {: out:^ :}
   v plan PLAN-OUT ! plan e f TERM-OF+ out plan PLAN-OUT !
   plan mark m1 DROP-FORMS outer plan PLAN-SCOPE !
   plan TREE e CONSTANT? if plan e TERM-TEXT else s" " then {: term:str :}
   b -1 GENERIC v term SET-BINDING b ;

\ A copy, in the work arena, of the binding e reads where it is a variable
\ or an IF settled to one, over r's bindings.
: VARIABLE-OVER ( ^plan ^relation n -- nullable<binding> )
   {: plan r:^ e:n :} plan TREE {: state :}
   state e VARIABLE? 0= if
      state e NODE-K N-CALL <> if NULLABLE:NONE exit then
      state e OP-IF OP? 0= if NULLABLE:NONE exit then
   then
   plan PLAN-SCOPE @ {: outer :}
   plan WORK-AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan e plan e FORM-OF RESOLVED nip nip {: o :}
   outer plan PLAN-SCOPE !
   o MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         plan WORK-AL [type] binding ALLOC:NEW {: b:^ :} @ b ! b NULLABLE:SOME
      ENDOF
   ;MATCH ;

: BIND-SPREAD ( ^VEC:vector<binding> n n nullable<spread> ^rel -- )
   {: list:^ var:n shape:n sp x:^ :}
   list var shape x s" " BIND sp list LAST BINDING-SPREAD ! ;

\ Appends a binding of var to x, of o's value's shape and spread; o may
\ be list's, which the append can move.
: BIND-VALUE ( ^VEC:vector<binding> n ^binding ^rel -- )
   {: list:^ var:n o:^ x:^ :}
   o BINDING-TERM @ {: term:str :}
   list var o BINDING-SHAPE @ o BINDING-SPREAD @ x BIND-SPREAD
   term list LAST BINDING-TERM ! ;

: +COPIED ( ^plan ^relation n ^binding -- )
   {: plan r:^ var:n o:^ :}
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v o BINDING-SQL @ +REL v s" )" +SQL
   r RELATION-BINDINGS @ var o v BIND-VALUE ;

\ r keeps the bindings read after item it or by value and becomes a stand;
\ it NULL-PTR, an Extend step, puts the plan's aggregates in the stand too.
: +STAND ( ^plan ^item ^relation n -- str )
   {: plan it:^ r:^ value:n :}
   plan it r value DROP-BEFORE-NODE  plan r it NULL-PTR = AS-STAND ;

\ The conjuncts of e's `&&` chain that are var, added to l's uncounted.
: +BARE-CONJUNCTS ( ^plan ^later n n -- )
   {: plan l:^ e:n var:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan l state e NODE-A@ var RECURSE plan l state e NODE-B@ var RECURSE
      exit
   then
   plan e var READS-VAR? if
      plan l LATER-UNCOUNTED @ e +WORK-INDEX l LATER-UNCOUNTED !
   then ;

\ Whether a variable at or below node n is one of the list.
: READS-OF? ( ^plan nullable<VEC:vector<n>> n -- bool )
   {: plan list top:n :}
   list LEN 0= if false exit then
   plan top [: list swap NUMBER-LISTED? ;] READS-ANY? ;

\ Whether the end's value is given, as GIVEN? says, a variable the frame has
\ not yet met being none.
: MET-GIVEN? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if true exit then
   plan node FOUND-VAR 0< if false exit then
   plan node GIVEN? ;

\ Whether walk end n is a variable r binds always, an unfolded joined item
\ of items before at binds, or var with sure.
: END-BOUND? ( ^plan ^VEC:vector<item> n ^relation n bool n -- bool )
   {: plan items:^ at:n r:^ var:n sure:bool end:n :}
   plan end FOUND-VAR {: v:n :}
   v 0< if false exit then
   plan r end BOUND? if true exit then
   sure v var = and if true exit then
   at 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x JOINED-ITEM? and if
         x ITEM-COLUMNS @ MATCH nullable
            none OF false ENDOF
            some OF v FIND-VAR -1 > ENDOF
         ;MATCH
         if true unloop exit then
      then
   loop false ;

\ The variables of the copied EXISTS values a later value may reread: those
\ of asked, and var when exists; in the work arena.
: REREADABLE ( ^plan nullable<VEC:vector<n>> n bool -- nullable<VEC:vector<n>> )
   {: plan asked var:n exists:bool :}
   INDEXES asked MATCH nullable
      none OF ENDOF
      some OF {: vs:^ :}
         vs VEC:COUNT 0 ?do plan swap vs i VEC:AT @ +WORK-INDEX loop
      ENDOF
   ;MATCH
   exists if plan swap var +WORK-INDEX then ;

\ The index of the first unfolded item past it that is no BIND, else the
\ count; none is with it not among the items.
: PAST-BINDS ( ^VEC:vector<item> ^item -- n )
   {: items:^ it:^ :}
   false items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x it = if drop true else
         dup x ITEM-FOLDED @ 0= and x ITEM-KIND @ KIND-BIND KIND-EQ 0= and
         if drop i unloop exit then
      then
   loop drop items VEC:COUNT ;

\ An EXISTS call ends the walk found; the walk skips an aggregate call, which
\ a copy reads as a column of the grouped SELECT.
: COPIED-EXISTS ( bool ^syntax n -- bool n )
   {: found:bool state leaf:n :}
   state leaf AGGREGATE-CALL? if found 0 exit then
   found state leaf EXISTS-LEAF ;

\ Whether e, an EXISTS's group included, can raise over the scope: a built
\ text, a REGEX or a variable whose value can; an aggregate is a column.
: RAISES? ( ^plan ^layer n -- bool )
   {: plan scope:^ top:n :} plan TREE {: state :}
   top begin dup 0<> while
      {: e:n :}
      state e VARIABLE? if
         plan e plan PLAN-FRAME @ FIND-IN {: var:n :}
         var 0< if false exit then
         plan scope NULLABLE:SOME var LOOKUP MATCH nullable
            none OF false ENDOF
            some OF BINDING-RAISES? ENDOF
         ;MATCH exit
      then
      state e NODE-K N-CALL = if
         plan e FIND-AGGREGATE 0< 0= if false exit then
         state e BUILT? state e OP-REGEX OP? or if true exit then
      then
      state e NODE-PARTS {: one:n two:n three:n next:n :}
      plan scope one RECURSE if true exit then
      plan scope two RECURSE if true exit then
      plan scope three RECURSE if true exit then
      next
   repeat drop false ;

: RAISING? ( ^VEC:vector<binding> -- bool )
   {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-RAISES? if true unloop exit then
   loop false ;

\ Whether the run's end makes a stand, as CLOSE-ASKED decides: waits, a copied
\ EXISTS value read twice, and no binding of r can raise.
: STAND-AHEAD? ( ^relation bool -- bool )
   {: r:^ waits:bool :}
   waits 0= if false exit then
   r RELATION-BINDINGS @ RAISING? 0= ;

\ Whether e over r's bindings can raise, as its copy bound there would.
: RAISES-OVER? ( ^plan ^relation n -- bool )
   {: plan r:^ e:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL plan r RELATION-BINDINGS @ SEEN e RAISES?
   work mark ARENA:CUT ;

: COLUMNS-RAISE? ( ^item -- bool )
   {: x:^ :}
   x ITEM-COLUMNS @ MATCH nullable
      none OF false ENDOF
      some OF RAISING? ENDOF
   ;MATCH ;

\ The end of the joined items and walks from index at on, where the run's
\ stand, if any, is made.
: JOINS-END ( ^VEC:vector<item> n -- n )
   {: items:^ at:n :}
   items VEC:COUNT at ?do
      items i VEC:AT {: x:^ :}
      x JOINED-ITEM? x ITEM-KIND @ KIND-PATH KIND-EQ or 0= if i unloop exit then
   loop items VEC:COUNT ;

\ Whether a stand closes the run whose BINDs end before index end: no value of
\ it or column joined after it can raise, and STAND-AHEAD? holds of twice.
: STAND-AT-END? ( ^plan ^VEC:vector<item> ^relation n bool -- bool )
   {: plan items:^ r:^ end:n twice:bool :}
   plan TREE {: state :}
   end 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x ITEM-KIND @ KIND-BIND KIND-EQ and if
         state x ITEM-NODE @ NODE-A@ {: value:n :}
         plan r value RAISES-OVER? if false unloop exit then
      then
   loop
   items end JOINS-END end ?do
      items i VEC:AT COLUMNS-RAISE? if false unloop exit then
   loop r twice STAND-AHEAD? ;

\ Whether a SELECT expression from the top level's cell on can raise over r's
\ bindings.
: SELECT-RAISES? ( ^plan ^relation -- bool )
   {: plan r:^ :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL plan r RELATION-BINDINGS @ SEEN {: scope:^ :}
   false plan TOP-LEVEL LEVEL-CELL @ begin over 0= over 0<> and while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if
         drop plan scope state e NODE-A@ RAISES?
      then
      state list NODE-B@
   repeat drop work mark ARENA:CUT ;

\ The bindings r has once the unfolded joined items of items before at but
\ index but (-1 for none) join it, var's always with sure; in the work arena.
: JOINED-BINDINGS ( ^plan ^VEC:vector<item> n n ^relation n bool
      -- ^VEC:vector<binding> )
   {: plan items:^ at:n but:n r:^ var:n sure:bool :}
   plan WORK-AL r RELATION-BINDINGS @ COPY-SCOPE {: bs:^ :}
   bs var FIND-VAR {: own:n :}
   sure own -1 > and if true bs own VEC:AT BINDING-ALWAYS! then
   at 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x JOINED-ITEM? and i but <> and if
         x ITEM-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF {: cols:^ :}
               cols VEC:COUNT 0 ?do
                  cols i VEC:AT {: c:^ :}
                  bs c BINDING-VAR @ FIND-VAR {: k:n :}
                  k 0< if c bs COPY-BINDING else
                     c BINDING-ALWAYS? if true bs k VEC:AT BINDING-ALWAYS! then
                  then
               loop
            ENDOF
         ;MATCH
      then
   loop bs ;

: KNOWN-VALUE? ( ^plan ^VEC:vector<binding> n ^u8 -- bool )
   {: plan bs:^ e:n known:^ :}
   plan bs e -1 known NULLABLE:SOME SURE-GIVEN? if true exit then
   plan TREE {: state :}
   state e NODE-K N-CALL <> if false exit then
   state e OP-IF OP? 0= if false exit then
   plan bs state e 1 ARGUMENT@ known RECURSE if true exit then
   plan bs state e 2 ARGUMENT@ known RECURSE ;

\ Marks in known, a byte per syntax name, var with sure and each BIND but it
\ before index end whose value, or an IF value's arm, is sure over bs and known.
: RUN-KNOWN ( ^plan ^VEC:vector<item> ^item ^VEC:vector<binding> n bool n ^u8
      -- )
   {: plan items:^ it:^ bs:^ var:n sure:bool end:n known:^ :}
   plan TREE {: state :}
   sure if 1 known plan var NAME-NUMBER + c! then
   end 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x it <> and x ITEM-KIND @ KIND-BIND KIND-EQ and if
         x ITEM-NODE @ {: b:n :}
         plan bs state b NODE-A@ known KNOWN-VALUE? if
            1 known state state b NODE-B@ NODE-VALUE@ + c!
         then
      then
   loop ;

\ The FILTERs of filters EARLY-OVER? holds for over what the substitution and
\ the items before hi but f may bind always, var with sure; in the work arena.
: EARLY-AT ( ^plan ^VEC:vector<item> ^item ^relation n bool ^VEC:vector<n> n n
      -- nullable<VEC:vector<n>> )
   {: plan items:^ it:^ r:^ var:n sure:bool filters:^ f:n hi:n :}
   filters VEC:COUNT 0= if INDEXES exit then
   plan TREE {: state :}
   plan items hi f r var sure JOINED-BINDINGS {: bs:^ :}
   state VAR-COUNT 1+ {: len:n :}
   plan WORK-AL len ALLOC:BYTES drop {: known:^ :}
   hi 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x ITEM-KIND @ KIND-PATH KIND-EQ and i f <> and if
         x ITEM-NODE @ {: t:n :}
         state t NODE-A@ {: s:n :} state t NODE-C@ {: o:n :}
         state s NODE-K N-VAR = if 1 known state s NODE-VALUE@ + c! then
         state o NODE-K N-VAR = if 1 known state o NODE-VALUE@ + c! then
      then
   loop
   plan known 1 SUBSTITUTED-NAMES!
   plan items it bs var sure hi known RUN-KNOWN
   \ A known name passes ALL-BOUND? as one whose byte is 0.
   plan WORK-AL len ALLOC:BYTES drop {: names:^ :}
   plan SCOPE-NAMES names len BYTE-COPY
   len 0 ?do known i + c@ 0<> if 0 names i + c! then loop
   INDEXES filters VEC:COUNT 0 ?do
      filters i VEC:AT @ {: g:n :}
      plan bs names g EARLY-OVER? if plan swap g +WORK-INDEX then
   loop ;

\ The first unfolded item but it past which var is a table's column, the count
\ for the group's end, 0 for the SELECT's stand, else -1; and EARLY-AT's list.
: FENCE-ITEM ( ^plan ^item ^relation n bool nullable<VEC:vector<n>> bool bool
      bool ^VEC:vector<n> -- n nullable<VEC:vector<n>> )
   {: plan it:^ r:^ var:n sure:bool asked quiet:bool twice:bool table:bool
      filters:^ :}
   plan TREE {: state :}
   plan TOP-LEVEL LEVEL-ITEMS @ MATCH nullable
      none OF
         table if 0 INDEXES exit then
         r twice STAND-AHEAD? 0= if -1 INDEXES exit then
         plan r SELECT-RAISES? if -1 else 0 then INDEXES exit
      ENDOF
      some OF ENDOF
   ;MATCH {: items:^ :}
   items it PAST-BINDS {: joins:n :}
   items joins JOINS-END {: made:n :}
   \ The index from which var is a table's column, -1 for none: with table, the
   \ run's joins, by which its volatile table is made; else made, for a stand.
   table if joins else
      plan items r joins twice STAND-AT-END? if made else -1 then
   then {: once:n :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x it <> and if
         \ The end of the items whose bindings x's site applies FILTERs over,
         \ -1 for a site that applies none, -2 for no fence.
         once -1 > i once < 0= and if once else
         x ITEM-KIND @ KIND-BIND KIND-EQ if
            state x ITEM-NODE @ NODE-A@ {: value:n :}
            state value BUILT? i joins > quiet 0= or and
            state value VOLATILE? or  plan asked value READS-OF? or
            if i else -2 then
         else x ITEM-KIND @ KIND-PATH KIND-EQ if
            x ITEM-NODE @ {: t:n :}
            state t NODE-A@ {: s:n :} state t NODE-C@ {: o:n :}
            plan s MET-GIVEN? plan o MET-GIVEN? or if false else
               plan items i r var sure s END-BOUND?
               plan items i r var sure o END-BOUND? or
            then if items i JOINS-END else -2 then
         else x ITEM-KIND @ KIND-OPTIONAL KIND-EQ if
            plan x MAY-BY-BRANCH? if i else -2 then
         else
            plan x UNION? if
               plan x plan items i -1 r var sure JOINED-BINDINGS MAY-BY-ARMS?
            else x LATE-UNION? plan x DISTRIBUTABLE? and if
               plan x plan items i -1 r var sure JOINED-BINDINGS PROBED-ALWAYS?
            else false then then
            if items i JOINS-END else
               x JOINED-ITEM? sure and if
                  x ITEM-COLUMNS @ MATCH nullable
                     none OF false ENDOF
                     some OF var FIND-VAR -1 > ENDOF
                  ;MATCH
               else false then
               if -1 else -2 then
            then
         then then then then {: hi:n :}
         hi -1 > if
            i plan items it r var sure filters i hi EARLY-AT unloop exit
         then
         hi -1 = if i INDEXES unloop exit then
      then
   loop
   once 0< if -1 INDEXES exit then
   items VEC:COUNT plan items it r var sure filters items VEC:COUNT once EARLY-AT ;

\ Whether var is read after the marked point or bound in an outer layer.
: READ-LATER? ( ^plan n -- bool )
   {: plan var:n :}
   plan var LIVE? plan plan PLAN-OUTER @ var BOUND-IN NULLABLE:SOME? or ;

\ Whether var is read after item it, NULL-PTR an Extend step, or by the
\ substitution, and its reads as copies of r's value, bare's conjuncts not.
: LATER-READS ( ^plan ^item ^relation n ^VEC:vector<n> nullable<VEC:vector<n>>
      bool bool bool bool bool -- bool n )
   {: plan it:^ r:^ var:n filters:^ asked bare:bool sure:bool quiet:bool
      twice:bool table:bool :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL [type] later ALLOC:NEW {: l:^ :}
   INDEXES l LATER-UNCOUNTED !
   bare if
      filters VEC:COUNT 0 ?do
         plan l plan TREE filters i VEC:AT @ NODE-A@ var +BARE-CONJUNCTS
      loop
   then
   plan it r var sure plan asked var bare REREADABLE quiet twice table
   filters FENCE-ITEM
   l LATER-EARLY !  l LATER-FENCE !
   l NULLABLE:SOME plan PLAN-LATER !
   plan it NEEDED  NULLABLE:NONE plan PLAN-LATER !
   plan var READ-LATER?
   plan var READS-AFTER {: kept:bool reads:n :}
   work mark ARENA:CUT kept reads ;

\ The bytes a read of each part of the spread that is no bare column
\ writes and copies, 0 for no spread.
: PART-BYTES ( ^plan nullable<spread> -- n )
   {: plan s :} s MATCH nullable none OF 0 exit ENDOF some OF ENDOF ;MATCH
   {: sp:^ :}
   plan WORK-AL NEW-TRANSIENT NEW-REL {: v:^ :}
   sp PART-COUNT 0 ?do
      sp i PART-AT {: p:^ :}
      p SPREAD-PART-SOURCE @ MATCH part-source
         named OF 2drop false ENDOF
         guarded OF drop true ENDOF
         written OF drop true ENDOF
      ;MATCH if plan v p sp SPREAD-ALIAS @ +PART-UNDER then
   loop v SQL-LEN v COPIES + ;

\ Whether a read of o would copy more than MOST-COPIED bytes.
: WIDE? ( ^plan ^binding -- bool )
   {: plan o:^ :} o BINDING-SQL @ {: x:^ :}
   x SQL-LEN x COPIES + plan o BINDING-SPREAD @ PART-BYTES + MOST-COPIED > ;

\ In the fold's region, else in the work arena, which the caller marks before
\ and cuts back after the run's last close.
: NEW-EXTENSION ( ^plan ^relation -- ^extension )
   {: plan r:^ :}
   plan PLAN-REGION @ MATCH nullable
      none OF plan WORK-AL ENDOF
      some OF drop plan AL ENDOF
   ;MATCH
   [type] extension ALLOC:NEW {: ext:^ :}
   r RELATION-FROM @ EMPTY? if RUN-STATE-IDLE else RUN-STATE-OPEN then
   ext EXTENSION-STATE !
   NULL-PTR ext EXTENSION-LATERAL !  s" " ext EXTENSION-ALIAS !
   INDEXES ext EXTENSION-INSIDE !  INDEXES ext EXTENSION-VOLATILE !
   INDEXES ext EXTENSION-ASKED !  INDEXES ext EXTENSION-TWICE !
   ext ;

\ Whether a filter that may apply to r now reads one of the run's volatile
\ values.
: EARLY-READS-VOLATILE? ( ^plan ^relation ^VEC:vector<n> ^extension -- bool )
   {: plan r:^ filters:^ ext:^ :}
   ext VOLATILE-PENDING? 0= filters VEC:COUNT 0= or if false exit then
   ext EXTENSION-VOLATILE @ {: vs :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan SCOPE-NAMES {: names:^ :}
   false filters VEC:COUNT 0 ?do
      filters i VEC:AT @ {: f:n :}
      plan vs state f NODE-A@ READS-OF? if plan r names f EARLY? or then
   loop work mark ARENA:CUT ;

: +INSIDE ( ^plan ^extension n -- )
   {: plan ext:^ var:n :}
   plan ext EXTENSION-INSIDE @ var +INDEX ext EXTENSION-INSIDE ! ;

\ Writes the open lateral, if any, into r's FROM.
: CLOSE-LATERAL ( ^plan ^relation ^extension -- )
   {: plan r:^ ext:^ :}
   ext LATERAL-OPEN? 0= if exit then
   ext EXTENSION-LATERAL @ {: t:^ :}
   t s"  OFFSET 0)" +SQL
   r s"  CROSS JOIN LATERAL " +JOIN 1 r +TABLES
   t r RELATION-FROM @ ext EXTENSION-ALIAS @ +AS-OF
   INDEXES ext EXTENSION-INSIDE !  ext LATERAL-CLOSED ;

\ Where the run holds volatile values, r keeps the bindings read after item
\ it or by node n as one CTE's columns, with grouped the plan's aggregates.
: CLOSE-VOLATILE ( ^plan ^item ^relation n ^extension bool -- )
   {: plan it:^ r:^ node:n ext:^ grouped:bool :}
   ext VOLATILE-PENDING? 0= if exit then
   plan r ext CLOSE-LATERAL
   plan it r node DROP-BEFORE-NODE
   plan r grouped MATERIALIZED
   INDEXES ext EXTENSION-VOLATILE !  ext STAND-MADE ;

\ r binds var to value o as a column of the run's open lateral, opened
\ here if none is; its reads copy nothing.
: +LATERAL ( ^plan ^relation ^extension n ^binding -- )
   {: plan r:^ ext:^ var:n o:^ :}
   ext LATERAL-OPEN? if ext EXTENSION-LATERAL @ s" ," +SQL
   else
      plan NEW-SQL {: t:^ :} t s" (SELECT" +SQL t ext EXTENSION-LATERAL !
      plan NEXT-ALIAS ext EXTENSION-ALIAS !  ext LATERAL-OPENED
   then
   r RELATION-BINDINGS @ {: cols:^ :}
   cols var o o BINDING-SQL @ BIND-VALUE  cols LAST {: b:^ :}
   plan ext EXTENSION-LATERAL @ b b BINDING-SHAPE @ +COLUMN
   plan b ext EXTENSION-ALIAS @ b SET-COLUMN
   0 b BINDING-SQL @ REL-COPIES!  0 b BINDING-SPREAD @ SET-PART-COPIES
   plan ext var +INSIDE ;

\ Binds var in r as a copy of the variable e is or settles to; whether e is one.
: +VARIABLE ( ^plan ^relation ^extension n n -- bool )
   {: plan r:^ ext:^ var:n e:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r e VARIABLE-OVER MATCH nullable
      none OF work mark ARENA:CUT false exit ENDOF
      some OF ENDOF
   ;MATCH {: o:^ :}
   r RELATION-BINDINGS @ {: cols:^ :}
   o cols COPY-BINDING  cols LAST {: b:^ :}  var b BINDING-VAR !
   ext EXTENSION-INSIDE @ o BINDING-VAR @ NUMBER-LISTED? if
      plan ext var +INSIDE
   then
   work mark ARENA:CUT
   plan b r RELATION-WHERE @ false +OUTER true ;

\ Whether a read of e over r's bindings, settled to no variable, would copy
\ more than MOST-COPIED bytes.
: WIDE-COPY? ( ^plan ^relation n -- bool )
   {: plan r:^ e:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r e VARIABLE-OVER NULLABLE:SOME? if work mark ARENA:CUT false exit then
   plan plan r e VALUE-OVER WIDE?  work mark ARENA:CUT ;

\ Whether e over r's bindings evaluates something: it settles to no variable,
\ constant, test answer or aggregate's column, and some solution binds it.
: COMPUTED? ( ^plan ^relation n -- bool )
   {: plan r:^ e:n :} plan TREE {: state :}
   plan PLAN-SCOPE @ {: outer :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan e plan e FORM-OF RESOLVED {: x:n f:^ o :}
   outer plan PLAN-SCOPE !
   o NULLABLE:SOME? f FORM-UNBOUND? or state x CONSTANT? or
   plan x FIND-AGGREGATE -1 > or
   plan r RELATION-BINDINGS @ x SETTLED-IN V-UNSURE <> or 0=
   work mark ARENA:CUT ;

\ Adds to r's WHERE each conjunct of e's `&&` chain that is the variable of a
\ value of ext's read twice, LATER-READS's uncounted; whether all are.
: +BARE-TESTS ( ^plan ^relation ^extension n -- bool )
   {: plan r:^ ext:^ e:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan r ext state e NODE-A@ RECURSE
      plan r ext state e NODE-B@ RECURSE and exit
   then
   plan e FOUND-VAR {: v:n :}
   v 0< if false exit then
   ext EXTENSION-TWICE @ v NUMBER-LISTED? 0= if false exit then
   plan r RELATION-BINDINGS @ e false r RELATION-WHERE @ +TEST true ;

\ The variables of the list whose values no column of r holds.
: UNHELD ( ^plan ^relation nullable<VEC:vector<n>> -- nullable<VEC:vector<n>> )
   {: plan r:^ list :}
   list MATCH nullable none OF INDEXES exit ENDOF some OF ENDOF ;MATCH
   {: vars:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   INDEXES vars VEC:COUNT 0 ?do
      vars i VEC:AT @ {: v:n :}
      bs v FIND-VAR {: k:n :}
      k -1 > if bs k VEC:AT BINDING-COLUMN? else false then
      0= if plan swap v +INDEX then
   loop ;

\ At a run's end r becomes a stand of the copied EXISTS values read twice
\ that no column holds, unless a copy can raise; item it, NULL-PTR for an
\ Extend step, folded last.
: CLOSE-ASKED ( ^plan ^item ^relation ^VEC:vector<n> ^extension -- )
   {: plan it:^ r:^ filters:^ ext:^ :}
   plan r ext EXTENSION-TWICE @ UNHELD ext EXTENSION-TWICE !
   r ext EXTENSION-TWICE @ LEN 0<> STAND-AHEAD? 0= if
      INDEXES ext EXTENSION-TWICE ! exit
   then
   0 filters VEC:COUNT 0 ?do
      filters i VEC:AT @ {: f:n :}
      plan r ext plan TREE f NODE-A@ +BARE-TESTS 0= if
         f over filters swap VEC:AT ! 1+
      then
   loop filters swap VEC:RESIZE
   plan r filters NULLABLE:SOME false +EARLY-FILTERS
   plan r ext CLOSE-LATERAL
   plan it r 0 +STAND drop  ext STAND-MADE ;

\ Binds ?x of `(e AS ?x)`, item it NULL-PTR, or BIND(e AS ?x), item it, in
\ r if read after it; one lateral's columns cannot read each other, so e
\ reading the open one closes it.
: +ALIAS ( ^plan ^item ^relation n ^VEC:vector<n> ^extension -- )
   {: plan it:^ r:^ e:n filters:^ ext:^ :}
   plan TREE {: state :}
   plan state e NODE-B@ VAR {: var:n :}
   state e NODE-A@ {: value:n :}
   state value VOLATILE? {: volatile:bool :}
   state value BUILT? volatile 0= and {: builds:bool :}
   it NULL-PTR = {: grouped:bool :}
   false state value [: COPIED-EXISTS ;] WALK {: exists:bool :}
   plan ext EXTENSION-ASKED @ value READS-OF? {: rereads:bool :}
   \ Whether a table is made before this value, emptying twice: the pending
   \ volatile one, which it reads or is too wide to copy, or a reread's stand.
   ext VOLATILE-PENDING? {: held:bool :}
   held if
      plan ext EXTENSION-VOLATILE @ value READS-OF? rereads or
      dup 0= volatile builds or 0= and if plan r value WIDE-COPY? or then
   else rereads then {: closes:bool :}
   \ Whether r is quiet after this value.
   filters VEC:COUNT 0= volatile 0= and
   rereads ext SETTLED? r RELATION-WHERE @ CLAUSE-EMPTY? and or and
   {: quiet:bool :}
   rereads if INDEXES else ext EXTENSION-ASKED @ then {: asked :}
   closes 0= ext EXTENSION-TWICE @ LEN 0<> and {: twice:bool :}
   plan it r var filters asked exists plan r value SURE? quiet twice
   held closes 0= and LATER-READS
   {: kept:bool reads:n :}
   kept 0= if exit then
   volatile if false state value [: EXISTS-LEAF ;] WALK else false then
   {: asks:bool :}
   plan PLAN-ROW @ {: enclosing:str :}
   closes if plan it r value ext grouped CLOSE-VOLATILE then
   \ A settled IF that builds is a copy, bound here with no stand; one that
   \ reads a copied EXISTS value copies the stand's column, bound below.
   rereads 0= if plan r ext var value +VARIABLE if exit then then
   builds asks or
   volatile if plan r filters ext EARLY-READS-VOLATILE? or then if
      plan it r value ext grouped CLOSE-VOLATILE
   then
   volatile builds or rereads or if
      filters VEC:COUNT {: pending:n :}
      pending 0<> if plan r filters NULLABLE:SOME false +EARLY-FILTERS then
      builds if
         ext SETTLED? 0= r RELATION-WHERE @ CLAUSE-EMPTY? 0= or
         filters VEC:COUNT pending <> or
      else asks then rereads ext EXTENSION-ASKED @ LEN 0<> and or if
         plan r ext CLOSE-LATERAL
         plan it r value +STAND asks if plan PLAN-ROW ! else drop then
         ext STAND-MADE
      then
   then
   rereads if plan r ext var value +VARIABLE if
      enclosing plan PLAN-ROW ! exit
   then then
   \ After the stand and any close for width, which make r's values columns:
   \ a value named before either would be a lateral it alone reads.
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   volatile builds or exists or reads 2 < or if false else
      plan r value RAISES-OVER? 0=
      dup if drop plan r value COMPUTED? then
   then {: named:bool :}
   volatile builds or 0= ext VOLATILE-PENDING? and named and if
      plan it r value ext grouped CLOSE-VOLATILE
   then
   plan WORK-AL 1 [type] n VEC:NEW {: own:^ :} value own 0 VEC:AT !
   plan it r own NAME-REREAD
   plan r value VALUE-OVER {: o:^ :}
   enclosing plan PLAN-ROW !
   plan ext EXTENSION-INSIDE @ value READS-OF? {: inside:bool :}
   plan r value SURE? {: sure:bool :}
   volatile if
      plan r RELATION-WHERE @ +ENCLOSING
      plan it r 0 DROP-BEFORE-NODE
      r RELATION-BINDINGS @ var o o BINDING-SQL @ BIND-VALUE
      plan ext EXTENSION-VOLATILE @ var +INDEX ext EXTENSION-VOLATILE !
      ext VOLATILE-BOUND
      plan plan PLAN-OUTER @ var LOOKUP NULLABLE:SOME? if
         \ Past the table the substitution reads var, which no mark counts.
         plan it r state e NODE-B@ ext grouped CLOSE-VOLATILE
      then
   else builds named or plan o WIDE? or if
      inside if plan r ext CLOSE-LATERAL then
      plan r ext var o +LATERAL
   else
      plan r value RAISES-OVER? {: raises:bool :}
      plan r var o +COPIED  raises r RELATION-BINDINGS @ LAST BINDING-RAISES!
      inside if plan ext var +INSIDE then
      exists if
         plan ext EXTENSION-ASKED @ var +INDEX ext EXTENSION-ASKED !
         raises 0= reads 1 > and if
            plan ext EXTENSION-TWICE @ var +INDEX ext EXTENSION-TWICE !
         then
      then
   then then
   work mark ARENA:CUT
   r RELATION-BINDINGS @ LAST {: b:^ :}
   sure b BINDING-ALWAYS!
   plan b r RELATION-WHERE @ false +OUTER ;

;package
