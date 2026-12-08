\ An expression under a name, BIND's or SELECT's: its identity, its SQL,
\ its aggregate and the table that evaluates it.
\
\ A BIND's variable is its expression, written at each read however many
\ there are: computing it once in a lateral join measured 0.4% faster on
\ Zen's corpus, 1% on its statement with the most copies. One that calls
\ a value-building function outside an aggregate, or that is too long
\ to copy into each read, is a column of a lateral
\ `(SELECT e AS vK, ... OFFSET 0)` on the FROM: each solution evaluates a
\ building call once, which its share of the byte limit counts on.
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
\ column before the first value that reads it, so a row evaluates that EXISTS
\ once, hashed where PostgreSQL can hash it. A FILTER applied before that
\ value, or where no value reads it, reads a copy: a whole conjunct stays a
\ semi or anti join, and any other read evaluates the EXISTS again.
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
require src/lib/sparql/emit-arms.f

package SPARQL
private

\ In idle and lateral r's FROM is a stand or none, then laterals; in open and
\ open-lateral it may hold more; volatile and both bind values no CTE has yet.
ENUM run-state idle lateral open open-lateral volatile both ;ENUM

\ A run's state, set only by NEW-EXTENSION and the words below; its open
\ lateral's text, alias and the variables reading it; its volatile variables;
\ its copied variables that call EXISTS and are no stand's columns yet.
STRUCTURE extension DERIVE addr
   FIELD state run-state
   FIELD lateral ^rel FIELD alias str FIELD inside nullable<VEC:vector<n>>
   FIELD volatile nullable<VEC:vector<n>> FIELD asked nullable<VEC:vector<n>>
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
   ;MATCH ext EXTENSION-STATE !  INDEXES ext EXTENSION-ASKED ! ;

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
         plan TREE as i VEC:AT AGGREGATE-NODE @ call SAME-EXPRESSION? if
            i unloop exit
         then
      then
   loop -1 ;

\ The index of the plan's aggregate that is one with expression e, or -1.
: FIND-AGGREGATE ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e AGGREGATE-CALL? 0= if -1 exit then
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
      state e OP-COALESCE OP? if
         args begin dup 0<> while
            {: each:n :}
            plan r state each NODE-A@ given RECURSE if true exit then
            state each NODE-B@
         repeat drop
      then
      state e OP-STR OP? if
         plan BLANKLESS? 0= if false exit then
         plan r state args NODE-A@ given RECURSE exit
      then
      state e OP-IF OP? if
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

\ In the work arena, as its scope is: mark before the call, cut once read.
: VALUE-OVER ( ^plan ^relation n -- ^binding )
   {: plan r:^ e:n :}
   plan PLAN-SCOPE @ {: outer :}
   plan WORK-AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan WORK-AL [type] binding ALLOC:NEW {: b:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e FORM-OF {: f:^ :} work ARENA:MARK {: m1:n :}
   f VALUED? {: valued:bool :}
   valued if plan e f b VALUE-AT plan mark m1 DROP-FORMS
   else work mark ARENA:CUT then
   outer plan PLAN-SCOPE ! valued if b exit then
   plan TREE e CONSTANT? if plan e TERM-TEXT else s" " then {: term:str :}
   b -1 GENERIC plan r e EXPRESSION-SQL term SET-BINDING b ;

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

\ Whether var is read after item it, NULL-PTR an Extend step, or the
\ substitution reads it.
: READ-AFTER? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it ITEM-NEEDED
   plan var LIVE? plan plan PLAN-OUTER @ var BOUND-IN NULLABLE:SOME? or
   {: kept:bool :}
   work mark ARENA:CUT kept ;

\ READ-AFTER? of the variable of node n without making it: one not yet made is
\ bound nowhere, so read after where its name is marked read.
: NAME-READ-AFTER? ( ^plan ^item n -- bool )
   {: plan it:^ node:n :}
   plan node plan PLAN-FRAME @ FIND-IN {: var:n :}
   var 0< 0= if plan it var READ-AFTER? exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it ITEM-NEEDED
   plan PLAN-MARKS @ plan TREE node NODE-VALUE@ NAME-MARKED?
   work mark ARENA:CUT ;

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

: NEW-EXTENSION ( ^plan ^relation -- ^extension )
   {: plan r:^ :}
   plan AL [type] extension ALLOC:NEW {: ext:^ :}
   r RELATION-FROM @ EMPTY? if RUN-STATE-IDLE else RUN-STATE-OPEN then
   ext EXTENSION-STATE !
   NULL-PTR ext EXTENSION-LATERAL !  s" " ext EXTENSION-ALIAS !
   INDEXES ext EXTENSION-INSIDE !  INDEXES ext EXTENSION-VOLATILE !
   INDEXES ext EXTENSION-ASKED !
   ext ;

\ Whether a variable at or below node n is one of the list.
: READS-OF? ( ^plan nullable<VEC:vector<n>> n -- bool )
   {: plan list top:n :}
   list LEN 0= if false exit then
   plan top [: list swap INDEXED? ;] READS-ANY? ;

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
   r s"  CROSS JOIN LATERAL " +JOIN
   t r RELATION-FROM @ ext EXTENSION-ALIAS @ +AS-OF
   INDEXES ext EXTENSION-INSIDE !  ext LATERAL-CLOSED ;

\ r reads its solutions through one CTE, the open lateral joined first,
\ where the run holds volatile values; with grouped the plan's aggregates.
: CLOSE-VOLATILE ( ^plan ^relation ^extension bool -- )
   {: plan r:^ ext:^ grouped:bool :}
   ext VOLATILE-PENDING? 0= if exit then
   plan r ext CLOSE-LATERAL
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
   ext EXTENSION-INSIDE @ o BINDING-VAR @ INDEXED? if
      plan ext var +INSIDE
   then
   work mark ARENA:CUT
   plan b r RELATION-WHERE @ +OUTER true ;

\ An EXISTS call ends the walk found; the walk skips an aggregate call, which
\ a copy reads as a column of the grouped SELECT.
: COPIED-EXISTS ( bool ^syntax n -- bool n )
   {: found:bool state leaf:n :}
   state leaf AGGREGATE-CALL? if found 0 exit then
   found state leaf EXISTS-LEAF ;

\ Whether the variable of BIND item x, after it in items, is read after x as
\ of x's fold: the items from it up to x count folded, an OPTIONAL set aside
\ not.
: READ-AFTER-FOLD? ( ^plan ^VEC:vector<item> ^item ^item -- bool )
   {: plan items:^ it:^ x:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] ^item VEC:NEW {: flips:^ :}
   false items VEC:COUNT 0 ?do
      items i VEC:AT {: y:^ :}
      y x = if drop false else y it = or then
      dup y ITEM-FOLDED @ 0= and if
         plan y SET-ASIDE? 0= if y flips VEC:PUSH ! true y ITEM-FOLDED ! then
      then
   loop drop
   plan x plan TREE x ITEM-NODE @ NODE-B@ NAME-READ-AFTER?
   flips VEC:COUNT 0 ?do false flips i VEC:AT @ ITEM-FOLDED ! loop
   work mark ARENA:CUT ;

\ A node at or below n that reads the variable, as READS-VAR? asks, else 0.
: READING-NODE ( ^plan n n -- n )
   {: plan top:n var:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      plan node var READS-VAR? if node exit then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan one var RECURSE dup 0<> if exit then drop
      plan two var RECURSE dup 0<> if exit then drop
      plan three var RECURSE dup 0<> if exit then drop
      next
   repeat ;

\ Appends to out the nodes of list.
: +NODES ( nullable<VEC:vector<n>> ^VEC:vector<n> -- )
   {: list out:^ :}
   list MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: ns:^ :}
   ns VEC:COUNT 0 ?do ns i VEC:AT @ out VEC:PUSH ! loop ;

\ Appends to out, for each column of item x, the node at or below value that
\ reads it, where one does.
: +COLUMN-NODES ( ^plan ^item n ^VEC:vector<n> -- )
   {: plan x:^ value:n out:^ :}
   x ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan value cols i VEC:AT BINDING-VAR @ READING-NODE {: at:n :}
      at 0<> if at out VEC:PUSH ! then
   loop ;

\ In the work arena, node value and what the folding level reads after BIND item
\ it; the solution reads at the WHERE's top, else value's reads also read below.
: BIND-READS ( ^plan ^item ^relation n -- ^VEC:vector<n> )
   {: plan it:^ r:^ value:n :}
   plan TREE {: state :}
   plan WORK-AL 1 [type] n VEC:NEW {: out:^ :} value out 0 VEC:AT !
   plan TOP-LEVEL LEVEL-ITEMS @ MATCH nullable
      none OF ENDOF
      some OF {: items:^ :}
         items VEC:COUNT 0 ?do
            items i VEC:AT {: x:^ :}
            x ITEM-KIND @ {: k:kind :} x ITEM-NODE @ {: node:n :}
            x it = x ITEM-FOLDED @ or 0= if
               k KIND-BIND KIND-EQ if
                  plan items it x READ-AFTER-FOLD? if
                     state node NODE-A@ out VEC:PUSH !
                  then
               else k KIND-PATH KIND-EQ if
                  state node NODE-A@ out VEC:PUSH !
                  state node NODE-C@ out VEC:PUSH !
               else
                  plan x value out +COLUMN-NODES
                  k KIND-OPTIONAL KIND-EQ if x ITEM-FILTERS @ out +NODES then
               then then
            then
         loop
      ENDOF
   ;MATCH
   plan GROUP-FILTERS out +NODES
   plan PLAN-LEVELS @ {: ls:^ :}
   ls ls VEC:COUNT 2 - VEC:AT LEVEL-KIND @ EDGE-SELECT EDGE-EQ if
      plan PLAN-SOLUTION-READS @ SOLUTION-READS-AFTER @ {: as:^ :}
      as VEC:COUNT 0 ?do as i VEC:AT @ out VEC:PUSH ! loop
   else
      r RELATION-BINDINGS @ {: bs:^ :}
      bs VEC:COUNT 0 ?do
         bs i VEC:AT BINDING-VAR @ {: var:n :}
         plan value var READING-NODE {: at:n :}
         at 0<> if plan var READ-BELOW? if at out VEC:PUSH ! then then
      loop
   then out ;

\ Binds ?x of `(e AS ?x)`, read after by reads and the copies from the kth on,
\ or with reads none BIND(e AS ?x), item it, in r if read after it; one
\ lateral's columns cannot read each other, so e reading the open one closes
\ it.
: +ALIAS ( ^plan ^item ^relation n ^VEC:vector<n> nullable<VEC:vector<n>>
      nullable<VEC:vector<n>> n ^extension -- )
   {: plan it:^ r:^ e:n filters:^ reads copies k:n ext:^ :}
   plan TREE {: state :}
   plan state e NODE-B@ VAR {: var:n :}
   state e NODE-A@ {: value:n :}
   state value VOLATILE? {: volatile:bool :}
   state value BUILT? volatile 0= and {: builds:bool :}
   it NULL-PTR = {: grouped:bool :}
   plan it var READ-AFTER? 0= if exit then
   volatile if false state value [: EXISTS-LEAF ;] WALK else false then
   {: asks:bool :}
   plan ext EXTENSION-ASKED @ value READS-OF? {: rereads:bool :}
   plan PLAN-ROW @ {: enclosing:str :}
   plan ext EXTENSION-VOLATILE @ value READS-OF? if
      plan r ext grouped CLOSE-VOLATILE
   then
   \ A settled IF that builds is a copy, bound here with no stand; one that
   \ reads a copied EXISTS value copies the stand's column, bound below.
   rereads 0= if plan r ext var value +VARIABLE if exit then then
   builds asks or rereads or
   volatile if plan r filters ext EARLY-READS-VOLATILE? or then if
      plan r ext grouped CLOSE-VOLATILE
   then
   volatile builds or rereads or if
      filters VEC:COUNT {: pending:n :}
      plan r filters NULLABLE:SOME +EARLY-FILTERS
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
   \ After the stand, whose bindings are columns, not merged values: a value
   \ named before it would be a lateral the stand alone reads.
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 1 [type] n VEC:NEW {: own:^ :} value own 0 VEC:AT !
   reads MATCH nullable
      none OF plan it r value BIND-READS ENDOF
      some OF {: rs:^ :}
         copies MATCH nullable
            none OF rs ENDOF
            some OF {: cs:^ :} plan rs cs k AND-LATER ENDOF
         ;MATCH
      ENDOF
   ;MATCH {: fs:^ :}
   plan r own fs NAME-REREAD
   plan r value VALUE-OVER
   volatile builds or 0= ext VOLATILE-PENDING? and if
      plan over WIDE? if
         drop work mark ARENA:CUT  plan r ext grouped CLOSE-VOLATILE
         plan r value VALUE-OVER
      then
   then {: o:^ :}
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
         plan r ext grouped CLOSE-VOLATILE
      then
   else builds plan o WIDE? or if
      inside if plan r ext CLOSE-LATERAL then
      plan r ext var o +LATERAL
   else
      plan r var o +COPIED
      inside if plan ext var +INSIDE then
      false state value [: COPIED-EXISTS ;] WALK if
         plan ext EXTENSION-ASKED @ var +INDEX ext EXTENSION-ASKED !
      then
   then then
   work mark ARENA:CUT
   r RELATION-BINDINGS @ LAST {: b:^ :}
   sure b BINDING-ALWAYS!
   plan b r RELATION-WHERE @ +OUTER ;

;package
