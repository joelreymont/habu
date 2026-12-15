\ Path walks: their seeds, node tests and node CTE, steps and recursive
\ CTE.
\
\ A walk, of `p+`, `p*` or `p?`, is a WITH RECURSIVE CTE of p's steps from its
\ seeds, UNION (distinct) so a cycle ends. The seeds are a constant end, one a
\ pending FILTER(?v = term) pins to the term, which the answer binds it to,
\ for `*` and `?` only where an item of the group makes that end a node, the
\ terms of a VALUES of the group that binds an end always, which the VALUES
\ then meets, or one the substitution binds always, its value, else the
\ distinct values of an end the solutions so far bind always, which are then
\ written once, with each group FILTER those solutions settle, as a CTE both
\ read, else every subject and object in the active graph for `*` and `?`;
\ from none of these the first steps of `+` and `*` are all of p's, and `*`'s
\ seeds answer only at length zero. From the object end the walk steps
\ backwards.
\ A rest walk is spent where only the set of solutions is read, they bind
\ the seed's variable alone, and neither the far end nor anything after the
\ walk reads it: its rows carry no seed, its CTE of the solutions is read by
\ its seeds alone, and its answer, the far ends, replaces the solutions, so
\ the walk holds each end once, not each pair.
\ In an EXISTS that CTE is read whole for each outer row, with every EXISTS in
\ it, so a nest's work multiplies by level. Where EACH-SEED? holds, which
\ needs an index that finds each step's rows from the seed, each solution
\ joins instead, by LATERAL, a walk that holds its own WITH and starts from its
\ seed, a given end: a test stops at its first row. Solutions of the seed alone
\ are made distinct, so each seed walks once; wider ones walk as they come, a
\ repeated seed again, as a DISTINCT would read every solution before the
\ first walk.
\ A walk from constants or a VALUES in an EXISTS or MINUS, reading no outer
\ variable, answers alike for each outer row. Joined, each row scans the
\ closure to its first match; tested by `(keys) IN (SELECT keys FROM t) IS
\ TRUE` it is read once, hashed where PostgreSQL's estimate of it fits its
\ hash memory, the VALUES it stands for folded with it. IS TRUE keeps
\ PostgreSQL from pulling the IN up into a join that scans it per row again.
\ From a given end, unless the steps are a CTE, the first steps are the steps
\ compiled from that end: each source meets it in its own column, and one
\ whose column cannot hold it is left out. Only `*` and `?` write its seeds,
\ which answer it at length zero. Other first steps join the seeds plainly to
\ each base relation of the steps, a union's branch by branch, so PostgreSQL
\ estimates them from the seeds. Where each source the steps read meets their
\ start bare and an index finds it in one, a further step, and a first step
\ over a source union the steps read whole with two sources in a row of one
\ `from`, which read apart would scan that table once each, is a LATERAL
\ subquery ending OFFSET 0, one read per row from the step's start, its unions
\ met in their arms, since a join clause probes no arm with a WHERE:
\ PostgreSQL takes the work table at ten times the first steps and would
\ hash-join all the pairs. Other steps may read a materialized CTE or a join
\ that no index serves from their start: they join plainly, read once per
\ iteration, where a LATERAL would read them once per row.
\ `*` and `?` add each seed as its own end: by UNION ALL in a walk from each
\ seed, whose rows are only tested and may repeat; else by UNION, except that
\ `*` from a given end, or from another unless spent, adds it by UNION ALL
\ beside the walk's rows whose end is not the given end's value, or not their
\ seed, so that an EXISTS or a LIMIT need not wait for the whole walk; `?`'s
\ rows, not recursive, would need a DISTINCT, which reads them all.
\ A walk's steps, when its operand has a walk in it, are a CTE at the
\ statement's WITH, which reads no scope, so a nested path writes each walk
\ once; the active graph's subjects and objects are one CTE there, which the
\ seeds of every walk from every node read. A walk within an anchor reads its
\ pairs from a statement CTE that probes the operand once from each anchor
\ node.
\ The node test and the node CTE leave out a column read that implies another of
\ the active graph (one FROM item, one column under shapes of one root, every
\ column the other tests non-null tested too), the first of equal ones kept,
\ and the kept reads at one column of one description source's records are
\ one read of those records, testing for each other `cols` one of its columns
\ set. A FROM item's constants, of the term reads whose rows pass alike, are one
\ list, each term once, read when a row of it passes their tests: one VALUES
\ branch and one `IN (...) AND EXISTS (...)` test, not a scan per constant.
\ Where one of the steps' start and end forms is a term, the CTE carries n, the
\ end in the start form, converted once per end so that a step compares columns,
\ not a term the host parses per pair scanned; where the steps hold an, the
\ start's columns of the end's root, each branch's when they are a union, a
\ further step compares an with the end instead, and the first step an with the
\ seed when the seeds' form is of that root, or, where the steps are a CTE,
\ with the root's `in` of a given term only those columns may hold. Where a
\ relation's an is one guarded part, the steps hold its bare column as an and
\ its guard as ag, `true` in the others, and a step tests ag beside an, which
\ the column's index serves.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/hashmap.f
require src/lib/sparql/iri.f
require src/lib/sparql/pattern.f
require src/lib/sparql/expression.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/region.f
require src/lib/sort.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-arms.f

package SPARQL
private

\ The term c where x is the variable var and c an UNTYPED? constant, whose
\ `=` is term equality; else 0.
: PINNED-BY ( ^plan n n n -- n )
   {: plan x:n c:n var:n :}
   plan x FOUND-VAR var <> if 0 exit then
   plan c UNTYPED? if c else 0 then ;

\ The end where it is a constant, else the term a pending FILTER(?v = term)
\ of the group pins it to; else 0.
: CONSTANT-END ( ^plan n -- n )
   {: plan end:n :}
   plan TREE {: state :}
   state end VARIABLE? 0= if end exit then
   plan GROUP-FILTERS MATCH nullable none OF 0 exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   plan end FOUND-VAR {: var:n :}
   var 0< if 0 exit then
   fs VEC:COUNT 0 ?do
      state fs i VEC:AT @ NODE-A@ {: e:n :}
      state e OP-EQ OP? if
         state e NODE-A@ state e NODE-B@ {: a:n b:n :}
         plan a b var PINNED-BY plan b a var PINNED-BY max {: c:n :}
         c 0<> if c unloop exit then
      then
   loop 0 ;

\ The index of variable var's column in the VALUES node.
: VALUES-COLUMN ( ^plan n n -- n )
   {: plan node:n var:n :}
   plan TREE {: state :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      plan state list NODE-A@ FOUND-VAR var = if k exit then
      k 1+ state list NODE-B@
   repeat 2drop -1 ;

\ Whether the item is a VALUES of rows that binds var always, to terms.
: VALUES-BINDS? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   it ITEM-KIND @ KIND-VALUES KIND-EQ 0= if false exit then
   plan TREE it ITEM-NODE @ NODE-B@ 0= if false exit then
   it ITEM-COLUMNS @ MATCH nullable
      none OF false ENDOF
      some OF plan swap var BINDS-ALWAYS? ENDOF
   ;MATCH ;

\ Whether an item VALUES-BINDS? the end, a variable not given; sets the
\ walk's values and column to that VALUES column where one does.
: VALUES-SEED? ( ^plan ^VEC:vector<item> n ^walk -- bool )
   {: plan items:^ end:n w:^ :}
   plan end FOUND-VAR {: var:n :}
   var 0< if false exit then
   plan end GIVEN? if false exit then
   items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      plan it var VALUES-BINDS? if
         it ITEM-NODE @ {: node:n :} node w WALK-VALUES !
         plan node var VALUES-COLUMN w WALK-COLUMN !
         true unloop exit
      then
   loop false ;

: PLUS? ( ^walk -- bool ) WALK-OP @ OP-ONE-OR-MORE = ;

\ Whether the walk steps more than once: it is not `?`.
: MORE? ( ^walk -- bool ) WALK-OP @ OP-ZERO-OR-ONE <> ;

\ Whether the source is in the active graph and its p can hold the IRI at
\ node.
: IRI-FITS? ( ^plan n ^source -- bool )
   {: plan node:n src:^ :}
   plan src GRAPH-FITS? plan node src SOURCE-P @ TERM-FITS? and ;

\ Whether record r's column at slot end is read bare, of root k, any where k
\ is -1; a `cols` entry is read with the others.
: BARE-SLOT? ( ^plan n n n -- bool )
   {: plan r:n end:n k:n :}
   plan r end RECORD-SLOT {: sl:^ :}
   sl SLOT-GUARD @ STR:LEN 0<> if false exit then
   sl SLOT-DIGEST @ STR:LEN 0<> if false exit then
   sl SLOT-LOOKUP? if false exit then
   plan r SOURCE@ SOURCE-ORIGIN @ {: o:^ :}
   o ORIGIN-END @ o ORIGIN-FIRST @ ?do
      plan i end RECORD-SLOT SLOT-COL @ sl SLOT-COL @ STR:= 0=
      if false unloop exit then
   loop
   k 0< plan sl SLOT-SHAPE @ ROOT k = or ;

\ Whether each IRI-FITS? source meets the start, s or o where back, bare, and
\ whether a term or an index finds it there: in each if every, else in one.
: IRI-START ( ^plan n bool bool -- bool bool )
   {: plan node:n back:bool every:bool :}
   back if 2 else 0 then {: end:n :}
   every false -1 plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan i SOURCE@ {: src:^ :}
      plan node src IRI-FITS? if
         {: found:bool terms:bool k:n :}
         src end SOURCE-SLOT {: sl:^ :}
         sl SLOT-TERM? if
            k -1 > if false false unloop exit then
            found every 0= or true k
         else
            terms if false false unloop exit then
            plan i end k BARE-SLOT? 0= if false false unloop exit then
            found sl SLOT-INDEXED? every if and else or then
            false plan sl SLOT-SHAPE @ ROOT
         then
      then
   loop 2drop true swap ;

\ IRI-START over path n's steps, an alternative's start found in both arms if
\ every, else in either; no index serves a walk's pairs or a CTE.
: PATH-START ( ^plan n bool bool -- bool bool )
   {: plan path:n back:bool every:bool :}
   plan TREE {: state :}
   state path NODE-K N-PATH <> if plan path back every IRI-START exit then
   state path WALK? state path NEGATED? or if false false exit then
   state path OP-INVERSE OP? if
      plan state path NODE-A@ back 0= every RECURSE exit
   then
   plan state path NODE-A@ back every RECURSE {: a-bare:bool a-found:bool :}
   plan state path NODE-B@ back every RECURSE {: b-bare:bool b-found:bool :}
   a-bare b-bare and a-found b-found
   state path OP-ALTERNATIVE OP? every 0= and if or else and then ;

\ Whether path n's steps meet their start bare and a term or an index finds it.
: INDEXED-STEPS? ( ^plan n bool bool -- bool ) PATH-START and ;

\ Whether a step from the walk's ends is a LATERAL subquery: within no anchor,
\ where all sources its steps read meet their start bare, an index in one.
: PROBED? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   w WALK-WITHIN @ NULLABLE:SOME? if false exit then
   plan w WALK-OPERAND @ w WALK-INVERSE @ false INDEXED-STEPS? ;

\ Sets the walk's seed, far end and direction, and its probed by PROBED?
\ in graph g, its item's.
: SEED! ( ^plan str ^walk n n bool bool -- )
   {: plan g:str w:^ seed:n far:n inverse:bool rest:bool :}
   seed w WALK-SEED ! far w WALK-FAR !
   inverse w WALK-INVERSE ! rest w WALK-REST !
   plan PLAN-GRAPH @ {: around:str :} g plan PLAN-GRAPH !
   plan w PROBED? w WALK-PROBED !  around plan PLAN-GRAPH ! ;

: WALK-CTE-NAME ( ^plan ^walk str -- str )
   {: plan w:^ s:str :} plan TREE w WALK-NAME @ s JOIN$ ;

\ The variable's native shape in the list, else generic.
: SHAPE-OF ( ^plan ^VEC:vector<binding> n -- n )
   {: plan bs:^ var:n :}
   plan bs var FIND-PLACE {: k:n :}
   k 0< if GENERIC exit then
   bs k VEC:AT BINDING-SHAPE @ dup 0< if drop GENERIC then ;

\ Appends variable var's column of derived table name, bs its bindings;
\ `name.vK` where bs does not bind var.
: +VAR-COLUMN ( ^plan ^rel str ^VEC:vector<binding> n -- )
   {: plan v:^ name:str bs:^ var:n :}
   plan bs var FIND-PLACE {: k:n :}
   k 0< if v name var +NAME-OF exit then
   plan v name bs k VEC:AT +COLUMN-READ ;

\ A value of the shape at sql, a leaf of its bytes, outside any scope.
: VALUE ( ^plan n str -- ^binding )
   {: plan shape:n s:str :}
   plan NEW-SQL {: v:^ :} v s +SQL
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   b -1 shape v s" " SET-BINDING b ;

\ A given end's value: the constant, or the substitution's binding.
: GIVEN ( ^plan n -- ^binding )
   {: plan node:n :}
   plan node OUTER-ALWAYS MATCH nullable
      none OF plan node CONSTANT-VALUE ENDOF
      some OF ENDOF
   ;MATCH ;

\ Appends the variable's value in the list in the form, then as.
: +PAIR ( ^plan ^rel ^VEC:vector<binding> n n str -- )
   {: plan v:^ bs:^ var:n form:n as:str :}
   bs var FIND-VAR {: k:n :}
   k 0< if v s" NULL::jsonb" +SQL else plan v bs k VEC:AT form +VALUE then
   v as +SQL ;

\ Sets a rel of the steps' query text as the walk's pairs; PAIRS-CTE makes it
\ a statement CTE where the walk is once: its operand walks, or it is within.
: PAIRS! ( ^plan ^walk str -- )
   {: plan w:^ t:str :}
   plan TREE w WALK-OPERAND @ WALKED? w WALK-WITHIN @ NULLABLE:SOME? or
   w WALK-ONCE !
   [: plan TEXTS t TEXT-REL w WALK-PAIRS ! ;] {: make :}
   w WALK-ONCE @ if plan make IN-STATEMENT else make execute then ;

\ Makes a once walk's pairs CTE nameP, which each step would otherwise walk
\ again, its text growing exponentially, or probe again from each anchor node.
: PAIRS-CTE ( ^plan ^walk -- )
   {: plan w:^ :}
   w WALK-ONCE @ 0= if exit then
   plan plan w s" p" WALK-CTE-NAME CTE-AS-MATERIALIZED w WALK-PAIRS @
   +STATEMENT-CTE {: p:^ :}
   plan TEXTS p NAME-REL w WALK-PAIRS ! ;

\ The guarded slot of the part of b, a binding of the steps' start, of
\ spread sp, of shape x's root, where it is sp's one such part.
: AN-PART ( ^plan n ^binding ^spread -- nullable<slot> )
   {: plan x:n b:^ sp:^ :}
   plan b BINDING-SHAPE @ x ONE-ROOT? if NULLABLE:NONE exit then
   plan x sp LONE-ROOT {: k:n :}
   k 0< if NULLABLE:NONE exit then
   sp k PART-AT PART-SLOT ;

\ The end's root's columns b, a binding of the steps' start, reads, or its
\ constant in them; with g, an AN-PART's bare column, its guard appended to g.
: AN ( ^plan n ^binding ^rel -- ^rel )
   {: plan end:n b:^ g:^ :}
   g NULL-PTR <> if
      b BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF {: sp:^ :}
            plan end b sp AN-PART MATCH nullable
               none OF ENDOF
               some OF {: sl:^ :}
                  sp SPREAD-ALIAS @ {: alias:str :}
                  plan g alias sl SLOT-GUARD @ +COL
                  plan NEW-SQL {: a:^ :}
                  plan a sl alias NULL-PTR +UNGUARDED-SQL a exit
               ENDOF
            ;MATCH
         ENDOF
      ;MATCH
      g s" true" +SQL
   then
   plan NEW-SQL {: v:^ :}
   plan b BINDING-SHAPE @ end ONE-ROOT? if v b +BINDING v exit then
   b BINDING-SHAPE @ KNOWN = if plan v b plan end ROOT +KNOWN-PART v exit then
   b BINDING-SPREAD @ MATCH nullable
      none OF v ENDOF
      some OF {: sp:^ :} plan end sp ROOT-COLUMNS ENDOF
   ;MATCH ;

\ AN of relation r's binding of the start's variable var, with g, empty
\ where r binds none.
: REL-AN ( ^plan n n ^relation ^rel -- ^rel )
   {: plan end:n var:n r:^ g:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if plan NEW-SQL exit then
   plan end bs k VEC:AT g AN ;

\ Whether a column of kind x, holding term s when known, cannot hold
\ term t or is of the end's root.
: ROOT-FOR? ( ^plan n n str str -- bool )
   {: plan end:n x:n s:str t:str :}
   plan x s KNOWN t KINDS-COMPATIBLE? 0= if true exit then
   plan x end ONE-ROOT? ;

\ Whether of the columns b, a binding of the steps' start, reads, only
\ those of the end's root may hold term t.
: HELD? ( ^plan n str ^binding -- bool )
   {: plan end:n t:str b:^ :}
   b BINDING-SPREAD @ MATCH nullable
      none OF
         plan end b BINDING-SHAPE @ b BINDING-TERM @ t ROOT-FOR? exit
      ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp PART-COUNT 0 ?do
      sp i PART-AT SPREAD-PART-SHAPE @ {: x:n :}
      plan end x s" " t ROOT-FOR? 0= if false unloop exit then
   loop true ;

\ Sets in rs the root of shape x, which b, a binding of the steps' start,
\ reads, and in hs where HELD? holds of it and t, unless t is empty.
: +START-ROOT ( ^plan ^n ^n str ^binding n -- )
   {: plan rs:^ hs:^ t:str b:^ x:n :}
   x 0< if exit then
   plan x ROOT {: root:n :}
   rs root BIT-SET? if exit then
   rs root +BIT
   t STR:LEN 0= if exit then
   plan root t b HELD? if hs root +BIT then ;

\ +START-ROOT of each shape AN picks columns of b by: its own and its
\ spread's parts'.
: +START-ROOTS ( ^plan ^n ^n str ^binding -- )
   {: plan rs:^ hs:^ t:str b:^ :}
   plan rs hs t b b BINDING-SHAPE @ +START-ROOT
   b BINDING-SPREAD @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: sp:^ :}
   sp PART-COUNT 0 ?do
      plan rs hs t b sp i PART-AT SPREAD-PART-SHAPE @ +START-ROOT
   loop ;

\ Sets bits to new where first holds, else to the bits both hold.
: FOLD-BITS ( ^plan ^n ^n bool -- )
   {: plan bits:^ new:^ first:bool :}
   plan BIT-CELLS 0 ?do
      new i cells + @ {: x:n :} bits i cells + {: at:^ :}
      first if x else at @ x and then at !
   loop ;

\ Folds relation r of the steps, number k, into the walk's roots, guards and
\ helds; the helds stay clear where the seed's term t is empty.
: +WALK-ROOTS ( n ^VEC:vector<binding> ^plan ^walk str -- )
   {: k:n bs:^ plan w:^ t:str :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL NEW-BITS {: rs:^ :}
   plan plan WORK-AL NEW-BITS {: hs:^ :}
   bs w WALK-A @ FIND-VAR {: x:n :}
   x -1 > if
      bs x VEC:AT {: b:^ :}
      plan rs hs t b +START-ROOTS
      b BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF {: sp:^ :}
            sp PART-COUNT 0 ?do
               sp i PART-AT SPREAD-PART-SHAPE @ {: y:n :}
               plan y b sp AN-PART NULLABLE:SOME? if
                  w WALK-GUARDS @ plan y ROOT +BIT
               then
            loop
         ENDOF
      ;MATCH
   then
   plan w WALK-ROOTS @ rs k 0= FOLD-BITS
   plan w WALK-HELDS @ hs k 0= FOLD-BITS
   work mark ARENA:CUT ;

\ The seed's term where it is a given known term, else empty. A constant's
\ text is a work-arena copy: as a parameter it would number before the steps'.
: HELD-SEED ( ^plan ^walk -- str )
   {: plan w:^ :}
   w WALK-SEED @ {: node:n :}
   plan node GIVEN? 0= if s" " exit then
   plan node OUTER-ALWAYS MATCH nullable
      none OF plan node TERM-JSON plan WORK-ARENA ARENA:COPY ENDOF
      some OF {: b:^ :}
         b BINDING-SHAPE @ KNOWN = if b BINDING-TERM @ else s" " then
      ENDOF
   ;MATCH ;

\ Folds the steps' relation r, or the branches it keeps, into the walk's
\ roots and helds.
: FOLD-ROOTS ( ^plan ^walk ^relation -- )
   {: plan w:^ r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan w HELD-SEED {: t:str :}
   r RELATION-BRANCHES @ MATCH nullable
      none OF 0 r RELATION-BINDINGS @ plan w t +WALK-ROOTS ENDOF
      some OF
         BRANCHES-SOURCE @ MATCH branch-source
            kept OF {: bs:^ :}
               bs VEC:COUNT 0 ?do
                  i bs i VEC:AT RELATION-BINDINGS @ plan w t +WALK-ROOTS
               loop
            ENDOF
            item OF drop ENDOF
         ;MATCH
      ENDOF
   ;MATCH
   work mark ARENA:CUT ;

\ Sets whether the steps hold an and ag and whether the seed is a given term
\ only an may hold: the end's root's bits in the walk's roots, guards and helds.
: ROOTS! ( ^plan ^walk ^relation -- )
   {: plan w:^ r:^ :}
   false w WALK-ROOTED ! false w WALK-HELD ! false w WALK-GUARDED !
   w WALK-END @ {: end:n :}
   end 0< w WALK-START @ GENERIC <> or if exit then
   r RELATION-BRANCHES @ MATCH nullable
      none OF true ENDOF
      some OF
         BRANCHES-SOURCE @ MATCH branch-source
            kept OF drop true ENDOF
            item OF drop false ENDOF
         ;MATCH
      ENDOF
   ;MATCH
   if plan w r FOLD-ROOTS then
   plan end ROOT {: root:n :}
   w WALK-ROOTS @ root BIT-SET? w WALK-ROOTED !
   w WALK-HELDS @ root BIT-SET? w WALK-HELD !
   w WALK-GUARDS @ root BIT-SET? w WALK-GUARDED ! ;

\ The relation of the walk's steps from n to a fresh b, b to n when inverse;
\ a walk in them writes its CTEs in the statement's WITH, where nameP is.
: STEPS-AT ( ^plan ^walk n -- ^relation )
   {: plan w:^ n:n :}
   plan TREE ANONYMOUS {: b:n :}
   w WALK-INVERSE @ if b n else n b then {: x:n y:n :}
   plan w WALK-NODE @ x w WALK-OPERAND @ y TRIPLE-NODE {: t:n :}
   plan t GROUP-NODE {: g:n :}
   plan PLAN-HOME @ {: home:^ :} plan PLAN-CTES @ plan PLAN-HOME !
   plan EDGE-STEPS t NULLABLE:NONE NULLABLE:NONE PUSH-LEVEL
   \ Steps from the seed are written whole: only the pairs' branches are read.
   n w WALK-SEED @ <> if w NULLABLE:SOME plan TOP-LEVEL LEVEL-WALK ! then
   plan g NULLABLE:NONE CLOSED {: r:^ :}
   plan POP-LEVEL
   home plan PLAN-HOME !
   r RELATION-EMPTY? 0= if plan b VAR w WALK-B ! then r ;

\ The walk's steps, fresh a to b, b to a when inverse: their relation,
\ their ends' forms and whether they hold an; WRITE-STEPS writes them.
: STEPS ( ^plan ^walk -- )
   {: plan w:^ :}
   plan TREE ANONYMOUS {: a:n :}
   plan plan AL NEW-BITS w WALK-ROOTS !
   plan plan AL NEW-BITS w WALK-HELDS !
   plan plan AL NEW-BITS w WALK-GUARDS !
   plan a VAR {: av:n :} av w WALK-A !
   plan w a STEPS-AT {: rp:^ :}
   rp RELATION-EMPTY? if
      GENERIC w WALK-START ! GENERIC w WALK-END !
      NULLABLE:NONE w WALK-STEPS !
      plan w s" (SELECT NULL::jsonb AS a,NULL::jsonb AS b WHERE false)"
         PAIRS! exit
   then
   rp RELATION-BINDINGS @ {: bs:^ :}
   w WALK-B @ {: bv:n :}
   plan bs av SHAPE-OF w WALK-START ! plan bs bv SHAPE-OF w WALK-END !
   plan w rp ROOTS!
   rp NULLABLE:SOME w WALK-STEPS !
   plan w s" " PAIRS! w WALK-PAIRS @ w WALK-BODY ! ;

\ RELABEL, the column rels made in ts.
: RELABEL-IN ( ^plan str ^VEC:vector<binding> ^texts -- )
   {: plan alias:str cols:^ ts:^ :}
   plan PLAN-LEAVES @ {: leaves:^ :} ts plan PLAN-LEAVES !
   plan alias cols RELABEL leaves plan PLAN-LEAVES ! ;

\ r becomes table t of cols, whose rels held holds; answers the region of r's
\ columns. Kept, t stays whole to PostgreSQL: its columns read no union.
: RETABLED ( ^plan ^rel ^VEC:vector<binding> ^relation ^region bool -- ^region )
   {: plan t:^ cols:^ r:^ held:^ kept:bool :}
   plan OWN-REGION {: next:^ :}
   \ r's new WHERE and relabelled bindings outlive the walk's region.
   plan AL {: al:^ :} r RELATION-WHERE @ CLAUSE-AL @ plan PLAN-AL !
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan t from +AS {: alias:str :}
   plan alias cols next REGION-ALLOCATOR NEW-TRANSIENT RELABEL-IN
   kept if cols KEPT-WHOLE then
   \ The table's text and the relabel read r's column rels out of held.
   held NULL-PTR <> if held END-REGION then
   al plan PLAN-AL !
   from where cols r INIT-RELATION 1 r +TABLES next ;

\ The plan's renaming, made at the first ask by the statement's allocator,
\ as it outlives a region.
: RENAMING-OF ( ^plan -- ^renaming )
   {: plan :}
   plan PLAN-RENAMING @ MATCH nullable
      none OF
         plan PLAN-STATEMENT @ TEXTS-AL @ NEW-RENAMING
         dup NULLABLE:SOME plan PLAN-RENAMING !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ Each binding's variable K becomes the one the renaming pairs vK with at
\ place s, 0 a's or 1 b's.
: RENAME-VARS ( ^renaming n ^VEC:vector<binding> -- )
   {: rn:^ s:n cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR {: v:^ :}
      rn s v @ 2 * 1+ PAIRED 2 / >U32 v !
   loop ;

\ r's solutions, derived table t, become CTE nameR, else e's nameR, whose
\ columns the plan's renaming pairs with r's; r then reads it. Answers
\ r's columns' region.
: REST ( ^plan ^walk ^relation ^region ^rel nullable<walk> -- ^region )
   {: plan w:^ r:^ held:^ t:^ e :}
   r RELATION-BINDINGS @ {: cols:^ :}
   e NULLABLE:SOME? 0= if
      plan w s" r" WALK-CTE-NAME {: n:str :}
      plan SQL-AL w WALK-CTES @ n CTE-AS-PLAIN t +CTE w WALK-R !
   then
   w WALK-R @ {: c:^ :}
   \ A column of e's nameR is named by e's variable.
   e NULLABLE:SOME? {: shared:bool :}
   shared if plan RENAMING-OF 1 cols RENAME-VARS then
   plan plan TEXTS c NAME-REL cols r held shared RETABLED
   shared if plan RENAMING-OF 0 cols RENAME-VARS then ;

\ The given end's value, the seeds' form its shape where it has one. A known
\ term stays one: `*` and `?` answer it even where no shape's `in` takes it.
: GIVEN-KIND ( ^plan ^walk -- ^binding )
   {: plan w:^ :}
   plan w WALK-SEED @ GIVEN {: b:^ :}
   b BINDING-SHAPE @ dup 0< if drop GENERIC then w WALK-KIND ! b ;

\ Appends the given end's value as k, in the seeds' form.
: GIVEN-SEEDS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   plan w GIVEN-KIND {: b:^ :}
   plan v b w WALK-KIND @ +VALUE v s"  AS k" +SQL ;

\ Whether the walk's first steps are all its steps: `+` or `*` from no given
\ end, no VALUES and no end the solutions so far bind always.
: PAIR-SEEDED? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   w MORE? w WALK-REST @ 0= and w WALK-VALUES @ 0= and
   plan w WALK-SEED @ GIVEN? 0= and ;

\ Whether the walk's first steps are the steps compiled from its given end:
\ its pairs are not a CTE.
: GIVEN-START? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   w WALK-ONCE @ 0= plan w WALK-SEED @ GIVEN? and ;

\ Triples n q x and x q n of fresh variables at the walk's node, and n's
\ variable: a node of a source is n in either.
: NODE-TRIPLES ( ^plan ^walk -- n n n )
   {: plan w:^ :}
   plan TREE {: state :}
   state ANONYMOUS {: n:n :}
   state ANONYMOUS {: q:n :}
   state ANONYMOUS {: x:n :}
   plan w WALK-NODE @ n q x TRIPLE-NODE
   plan w WALK-NODE @ x q n TRIPLE-NODE plan n VAR ;

\ Whether lookups x and y give one value: none, or one F2 on one c2 through
\ one key column.
: ONE-LOOKUP? ( nullable<key> nullable<key> -- bool )
   {: x y :}
   x MATCH nullable
      none OF y NULLABLE:SOME? 0= ENDOF
      some OF {: a:^ :}
         y MATCH nullable
            none OF false ENDOF
            some OF {: b:^ :}
               a KEY-COL @ b KEY-COL @ STR:=
               a KEY-FROM @ b KEY-FROM @ STR:= and
               a KEY-ON @ b KEY-ON @ STR:= and
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Whether two slots of one FROM item read one column: of one name, one
\ `guard` and one lookup.
: SAME-COL? ( ^slot ^slot -- bool )
   {: a:^ b:^ :}
   a SLOT-COL @ b SLOT-COL @ STR:= 0= if false exit then
   a SLOT-GUARD @ b SLOT-GUARD @ STR:= 0= if false exit then
   a SLOT-KEY @ LOOKUP-OF b SLOT-KEY @ LOOKUP-OF ONE-LOOKUP? ;

\ Slot sl's column as a walk tells it apart, in the work arena: its `col`,
\ else the guard's CASE or the `lookup`'s subquery around it.
: READ-COL$ ( ^plan ^slot -- str )
   {: plan sl:^ :}
   sl SLOT-GUARD @ {: g:str :}
   g STR:LEN 0<> if
      plan WORK-AL 0 [type] u8 VEC:NEW {: v:^ :}
      s" CASE WHEN " v VEC:APPEND g v VEC:APPEND s"  THEN " v VEC:APPEND
      sl SLOT-COL @ v VEC:APPEND s"  END" v VEC:APPEND v VEC:BYTES exit
   then
   sl SLOT-KEY @ LOOKUP-OF MATCH nullable
      none OF sl SLOT-COL @ exit ENDOF
      some OF ENDOF
   ;MATCH {: k:^ :}
   plan WORK-AL 0 [type] u8 VEC:NEW {: v:^ :}
   s" (SELECT a." v VEC:APPEND sl SLOT-COL @ v VEC:APPEND
   s"  FROM " v VEC:APPEND k KEY-FROM @ v VEC:APPEND
   s"  AS a WHERE a." v VEC:APPEND k KEY-ON @ v VEC:APPEND
   s"  = " v VEC:APPEND k KEY-COL @ v VEC:APPEND
   s" )" v VEC:APPEND v VEC:BYTES ;

\ Whether slot a is sl's column and may hold NULL.
: NULLABLE-ON? ( ^slot ^slot -- bool )
   {: a:^ sl:^ :}
   a sl SAME-COL? a SLOT-NOTNULL? 0= and ;

\ Slot sl's column, READ-COL$, where one of a b c may hold NULL there and
\ the end's `=` does not read it, end the end's slot; else s" ".
: TESTED-COL ( ^plan ^slot ^slot ^slot ^slot ^slot -- str )
   {: plan a:^ b:^ c:^ sl:^ end:^ :}
   sl SLOT-COL @ STR:LEN 0= sl end SAME-COL? or if s" " exit then
   a sl NULLABLE-ON? b sl NULLABLE-ON? or c sl NULLABLE-ON? or
   if plan sl READ-COL$ else s" " then ;

\ Read (r, e)'s columns tested IS NOT NULL by slot of record r, s" " none.
: READ-TESTS ( ^plan n n -- str str str )
   {: plan r:n e:n :}
   plan r 0 RECORD-SLOT plan r 1 RECORD-SLOT plan r 2 RECORD-SLOT
   {: a:^ b:^ c:^ :}
   e 0= if a else e 1 = if b else c then then {: end:^ :}
   plan a b c a end TESTED-COL plan a b c b end TESTED-COL
   plan a b c c end TESTED-COL ;

: COL-IN? ( str str str str -- bool )
   {: col:str p:str q:str w:str :}
   col STR:LEN 0= col p STR:= or col q STR:= or col w STR:= or ;

\ Whether each non-empty column of the first three is one of the last three.
: COLS-WITHIN? ( str str str str str str -- bool )
   {: a:str b:str c:str p:str q:str w:str :}
   a p q w COL-IN? b p q w COL-IN? and c p q w COL-IN? and ;

\ Whether read (r, e) tests IS NOT NULL every column read (j, f) tests.
: TESTS-WITHIN? ( ^plan n n n n -- bool )
   {: plan r:n e:n j:n f:n :}
   plan j f READ-TESTS plan r e READ-TESTS COLS-WITHIN? ;

\ Whether read (r, e) is in the active graph and its end can hold a
\ value of the kind.
: NODE-SLOT? ( ^plan n n n -- bool )
   {: plan r:n e:n kind:n :}
   plan plan r SOURCE@ GRAPH-FITS? 0= if false exit then
   plan r e RECORD-SLOT SLOT-KIND {: x:n s:str :}
   plan x s kind s" " KINDS-COMPATIBLE? ;

: TESTS@ ( ^VEC:vector<str> n -- str str str )
   {: tests:^ x:n :}
   tests x 3 * VEC:AT @ tests x 3 * 1+ VEC:AT @ tests x 3 * 2 + VEC:AT @ ;

\ Whether read x implies read y of its run that is earlier or does not imply x.
: ABSORBED? ( ^VEC:vector<str> n n -- bool )
   {: tests:^ x:n y:n :}
   tests y TESTS@ tests x TESTS@ COLS-WITHIN? 0= if false exit then
   y x < if true exit then
   tests x TESTS@ tests y TESTS@ COLS-WITHIN? 0= ;

\ Read k is end e = k mod 2 * 2 of record r = k / 2.
: READ-REC ( n -- n ) 2 / ;
: READ-END ( n -- n ) 2 mod 2 * ;

: READ-SHAPE@ ( ^plan n -- n )
   {: plan k:n :} plan k READ-REC k READ-END RECORD-SLOT SLOT-KIND drop ;

STRUCTURE run-key DERIVE addr
   FIELD from str  \ its read's origin's `from`, in the store
   FIELD col str
   FIELD root n
;STRUCTURE

\ Read k's key, its column READ-COL$; its shape is 0 or more.
: RUN-KEY ( ^plan n -- str str n )
   {: plan k:n :}
   plan k READ-REC k READ-END RECORD-SLOT {: sl:^ :}
   plan k READ-REC SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @
   plan sl READ-COL$ plan sl SLOT-KIND drop ROOT ;

: READ-KEY< ( ^VEC:vector<run-key> n n -- bool )
   {: keys:^ x:n y:n :}
   keys x VEC:AT {: p:^ :} keys y VEC:AT {: q:^ :}
   p RUN-KEY-FROM @ q RUN-KEY-FROM @ {: a:str b:str :}
   a b ONE-SQL? 0= if a b STR:< exit then
   p RUN-KEY-COL @ q RUN-KEY-COL @ {: c:str d:str :}
   c d STR:= 0= if c d STR:< exit then
   p RUN-KEY-ROOT @ q RUN-KEY-ROOT @ {: u:n v:n :}
   u v <> if u v < exit then x y < ;

: SAME-KEY? ( ^VEC:vector<run-key> n n -- bool )
   {: keys:^ x:n y:n :}
   keys x VEC:AT {: p:^ :} keys y VEC:AT {: q:^ :}
   p RUN-KEY-FROM @ q RUN-KEY-FROM @ ONE-SQL?
   p RUN-KEY-COL @ q RUN-KEY-COL @ STR:= and
   p RUN-KEY-ROOT @ q RUN-KEY-ROOT @ = and ;

\ The end of the run of order's reads from k of one key.
: KEY-RUN-END ( ^VEC:vector<run-key> ^VEC:vector<n> n -- n )
   {: keys:^ order:^ k:n :}
   order k VEC:AT @ {: x:n :}
   order VEC:COUNT k 1+ ?do
      keys x order i VEC:AT @ SAME-KEY? 0= if i unloop exit then
   loop order VEC:COUNT ;

\ Whether read x is absorbed by another read of order's run lo..hi.
: RUN-ABSORBED? ( ^VEC:vector<str> ^VEC:vector<n> n n n -- bool )
   {: tests:^ order:^ lo:n hi:n x:n :}
   hi lo ?do
      tests x order i VEC:AT @ ABSORBED? if true unloop exit then
   loop false ;

\ Marks in reds each read of order's run lo..hi absorbed by another.
: MARK-RUN ( ^VEC:vector<str> ^VEC:vector<n> n n ^VEC:vector<u8> -- )
   {: tests:^ order:^ lo:n hi:n reds:^ :}
   hi lo ?do
      order i VEC:AT @ {: x:n :}
      tests order lo hi x RUN-ABSORBED? if 1 reds x VEC:AT c! then
   loop ;

: +RUN-KEY ( ^plan ^VEC:vector<run-key> ^VEC:vector<n> n -- )
   {: plan keys:^ order:^ k:n :}
   plan k RUN-KEY keys k VEC:AT {: p:^ :}
   p RUN-KEY-ROOT ! p RUN-KEY-COL ! p RUN-KEY-FROM !
   k order VEC:PUSH ! ;

\ A byte per read, in the work arena, 1 for a column read the header's
\ rule leaves out; only the reads of one SAME-KEY? run imply each other.
: REDUNDANT-READS ( ^plan -- ^VEC:vector<u8> )
   {: plan :}
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 2 * {: n:n :}
   plan WORK-AL n [type] u8 VEC:NEW-N {: reds:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL n [type] run-key VEC:NEW-N {: keys:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: order:^ :}
   plan WORK-AL n 3 * [type] str VEC:NEW-N {: tests:^ :}
   n 0 ?do
      plan i READ-REC i READ-END READ-TESTS
      tests i 3 * 2 + VEC:AT ! tests i 3 * 1+ VEC:AT ! tests i 3 * VEC:AT !
      plan i READ-SHAPE@ 0 >= plan plan i READ-REC SOURCE@ GRAPH-FITS? and
      if plan keys order i +RUN-KEY then
   loop
   order VEC:COUNT {: len:n :}
   order 0 VEC:AT len [: keys -rot READ-KEY< ;] SORT:SORT!
   0 begin dup len < while
      {: lo:n :} keys order lo KEY-RUN-END {: hi:n :}
      tests order lo hi reds MARK-RUN hi
   repeat drop work mark ARENA:CUT reds ;

\ Whether read (r, e) reads its end from a term, not a column.
: TERM-READ? ( ^plan n n -- bool )
   RECORD-SLOT SLOT-KIND drop KNOWN = ;

\ Whether the node test and the node CTE write read (r, e) for the kind:
\ a column read reds does not mark.
: NODE-READ? ( ^plan ^VEC:vector<u8> n n n -- bool )
   {: plan reds:^ r:n e:n kind:n :}
   plan r e kind NODE-SLOT? 0= if false exit then
   plan r e TERM-READ? if false exit then
   reds r 2 * e 2 / + VEC:AT c@ 0= ;

\ Whether NODE-READ? keeps read (j, e) and it reads s's slot at e.
: SAME-READ? ( ^plan ^VEC:vector<u8> n n n n -- bool )
   {: plan reds:^ s:n j:n e:n kind:n :}
   plan reds j e kind NODE-READ? 0= if false exit then
   plan s e RECORD-SLOT plan j e RECORD-SLOT SAME-SLOT? ;

\ Whether NODE-READ? keeps read (s, e) and no earlier record of its
\ origin has a SAME-READ? with it: s leads its NODE-RECS.
: NODE-LEAD? ( ^plan ^VEC:vector<u8> n n n -- bool )
   {: plan reds:^ s:n e:n kind:n :}
   plan reds s e kind NODE-READ? 0= if false exit then
   s plan s SOURCE@ SOURCE-ORIGIN @ ORIGIN-FIRST @ ?do
      plan reds s i e kind SAME-READ? if false unloop exit then
   loop true ;

\ The records of s's origin from s on with a SAME-READ? at e, in the
\ plan's allocator: one read of them all, s first where it leads them.
: NODE-RECS ( ^plan ^VEC:vector<u8> n n n -- ^VEC:vector<n> )
   {: plan reds:^ s:n e:n kind:n :}
   plan AL 0 [type] n VEC:NEW {: out:^ :} s out VEC:PUSH !
   plan s SOURCE@ SOURCE-ORIGIN @ ORIGIN-END @ s 1+ ?do
      plan reds s i e kind SAME-READ? if i out VEC:PUSH ! then
   loop out ;

\ Term reads of one FROM item whose row tests match: read (rec, end) the
\ first, terms their terms, each once.
STRUCTURE term-list DERIVE addr
   FIELD rec n
   FIELD end n
   FIELD terms ^VEC:vector<str>
;STRUCTURE

\ Whether reads (r, e) and (j, f) read one FROM item and test the same
\ columns IS NOT NULL: a row passes both or neither.
: ROWS-ALIKE? ( ^plan n n n n -- bool )
   {: plan r:n e:n j:n f:n :}
   plan r SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @
   plan j SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @ ONE-SQL?
   0= if false exit then
   plan r e j f TESTS-WITHIN? plan j f r e TESTS-WITHIN? and ;

\ Adds read (r, e)'s term to the list whose reads its rows pass alike, a
\ new one when none is, unless the list holds the term.
: +TERM-LIST ( ^plan ^VEC:vector<term-list> n n -- )
   {: plan lists:^ r:n e:n :}
   plan r e RECORD-SLOT SLOT-KIND {: x:n t:str :}
   lists VEC:COUNT 0 ?do
      lists i VEC:AT {: l:^ :}
      plan r e l TERM-LIST-REC @ l TERM-LIST-END @ ROWS-ALIKE? if
         l TERM-LIST-TERMS @ {: ts:^ :}
         ts t LISTED? 0= if t ts VEC:PUSH ! then
         unloop exit
      then
   loop
   lists VEC:PUSH {: l:^ :}
   r l TERM-LIST-REC ! e l TERM-LIST-END !
   plan AL 0 [type] str VEC:NEW {: ts:^ :}
   t ts VEC:PUSH ! ts l TERM-LIST-TERMS ! ;

\ The term lists of the active graph's term reads whose end can hold a
\ value of the kind.
: TERM-LISTS ( ^plan n -- ^VEC:vector<term-list> )
   {: plan kind:n :}
   plan AL 0 [type] term-list VEC:NEW {: lists:^ :}
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan i 0 kind NODE-SLOT? plan i 0 TERM-READ? and if
         plan lists i 0 +TERM-LIST
      then
      plan i 2 kind NODE-SLOT? plan i 2 TERM-READ? and if
         plan lists i 2 +TERM-LIST
      then
   loop lists ;

\ Appends `EXISTS (SELECT 1 FROM ... WHERE ...)`, whether a row gives the
\ list's reads their triples, down's for a subject, up's for an object.
: +ROW-EXISTS ( ^plan ^term-list n n ^rel -- )
   {: plan l:^ down:n up:n out:^ :}
   l TERM-LIST-END @ 0= if down else up then {: triple:n :}
   plan
   [: >r plan triple NULL-PTR plan l TERM-LIST-REC @ RECORD r> false
      NULL-PTR 0 SOURCE-BRANCH ;]
   [: out s" EXISTS (SELECT 1" +TEXT plan out rot +FROM-WHERE
      out s" )" +TEXT false ;] ONCE drop ;

\ r becomes the list's node CTE branch `FROM (VALUES (t1),...) AS c(k)
\ WHERE EXISTS (...)`, var bound to `c.k::jsonb`, the cast written once.
: LIST-BRANCH ( ^plan ^term-list n n n ^relation -- )
   {: plan l:^ down:n up:n var:n r:^ :}
   l TERM-LIST-TERMS @ {: ts:^ :}
   plan NEW-SQL {: from:^ :}
   from s" (VALUES " +TEXT
   ts VEC:COUNT 0 ?do
      i 0<> if from s" ," +SQL then
      from s" (" +SQL from ts i VEC:AT @ +TERM-STRING from s" )" +SQL
   loop from s" ) AS c(k)" +SQL
   plan NEW-SQL {: test:^ :} plan l down up test +ROW-EXISTS
   plan NEW-CLAUSE {: where:^ :} plan where test +CONDITION
   plan 1 NEW-BINDINGS {: bs:^ :}
   bs var GENERIC plan TEXTS s" c.k::jsonb" TEXT-REL s" " BIND
   from where bs r INIT-RELATION 1 r +TABLES ;

\ r becomes the triple's branch over the records, binding only the
\ listed variables it binds always.
: NODE-BRANCH ( ^relation ^plan n ^VEC:vector<n> ^VEC:vector<n> -- )
   {: r:^ plan triple:n recs:^ kept:^ :}
   plan triple NULL-PTR recs r false NULL-PTR 0 SOURCE-BRANCH
   plan kept r RELATION-BINDINGS @ KEEP-READ r RELATION-BINDINGS ! ;

\ NODE-BRANCH's bindings alone.
: NODE-BINDINGS ( ^plan n ^VEC:vector<n> ^VEC:vector<n>
      -- ^VEC:vector<binding> )
   {: plan triple:n recs:^ kept:^ :}
   plan kept plan triple NULL-PTR recs 0 SOURCE-BINDINGS KEEP-READ ;

: NODE-ONCE ( n ^plan [ ^relation -- ] [ n ^relation -- ] -- n )
   {: n:n plan build q :}
   plan build [: n swap q execute false ;] ONCE drop n 1+ ;

\ NODE-ONCE of the triple's branch over read (s, e)'s NODE-RECS where s
\ leads them.
: NODE-RECS-ONCE ( n ^plan ^VEC:vector<u8> n n n ^VEC:vector<n>
      [ n ^relation -- ] -- n )
   {: n:n plan reds:^ s:n e:n triple:n kept:^ q :}
   plan reds s e GENERIC NODE-LEAD? 0= if n exit then
   n plan [: plan triple plan reds s e GENERIC NODE-RECS kept
      NODE-BRANCH ;] q NODE-ONCE ;

\ NODE-RECS-ONCE of the branch's bindings alone.
: NODE-RECS-BINDINGS ( n ^plan ^VEC:vector<u8> n n n ^VEC:vector<n>
      [ n ^VEC:vector<binding> -- ] -- n )
   {: n:n plan reds:^ s:n e:n triple:n kept:^ q :}
   plan reds s e GENERIC NODE-LEAD? 0= if n exit then
   plan [: plan triple plan reds s e GENERIC NODE-RECS kept NODE-BINDINGS ;]
   [: n swap q execute false ;] ONCE-BINDINGS drop n 1+ ;

\ Runs recs on each read of the active graph's sources and q on each term
\ list's node branch and its index, one alive at a time; answers their
\ count.
: EACH-NODE ( ^plan n n n ^VEC:vector<n> ^VEC:vector<term-list>
      ^VEC:vector<u8> [ n ^plan ^VEC:vector<u8> n n n ^VEC:vector<n> -- n ]
      [ n ^relation -- ] -- n )
   {: plan down:n up:n var:n kept:^ lists:^ reds:^ recs q :}
   0 plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan reds i 0 down kept recs execute
      plan reds i 2 up kept recs execute
   loop
   lists VEC:COUNT 0 ?do
      lists i VEC:AT {: l:^ :}
      plan [: >r plan l down up var r> LIST-BRANCH ;] q NODE-ONCE
   loop ;

\ The node branches as one UNION ALL derived table, its columns in the plan's
\ allocator, and their count; a column's form is final after every branch.
: NODE-TABLE ( ^plan n n n ^VEC:vector<n> ^VEC:vector<term-list>
      ^VEC:vector<u8> -- ^rel ^VEC:vector<binding> n )
   {: plan down:n up:n var:n kept:^ lists:^ reds:^ :}
   plan AL 0 BINDINGS-IN {: cols:^ :}
   [: >r 0= >r plan cols r> false r> plan TEXTS +BRANCH-COLUMNS ;] {: fold :}
   plan down up var kept lists reds [: fold NODE-RECS-BINDINGS ;]
   [: RELATION-BINDINGS @ fold execute ;] EACH-NODE {: count:n :}
   plan cols END-COLUMNS
   plan NEW-SQL {: out:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 1 [type] ^chain VEC:NEW 0 VEC:AT {: ch:^ :}
   NULL-PTR ch !
   out s" (" +TEXT
   [: plan out cols false ch +UNION-BRANCH ;] {: branch :}
   plan down up var kept lists reds [: branch NODE-RECS-ONCE ;] branch
   EACH-NODE drop
   out s" )" +TEXT
   work mark ARENA:CUT
   out cols count ;

\ Appends to the statement's WITH the active graph's node CTE, k its column;
\ answers it, none when no source is in the graph, and k's form.
: NODE-CTE ( ^plan ^walk -- nullable<cte> n )
   {: plan w:^ :}
   plan w NODE-TRIPLES {: down:n up:n var:n :}
   plan AL 0 [type] n VEC:NEW {: kept:^ :} var kept VEC:PUSH !
   plan GENERIC TERM-LISTS {: lists:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan REDUNDANT-READS {: reds:^ :}
   plan down up var kept lists reds NODE-TABLE
   {: t:^ cols:^ count:n :}
   count 0= if work mark ARENA:CUT NULLABLE:NONE GENERIC exit then
   work mark ARENA:CUT
   plan NEXT-ALIAS {: name:str :}
   plan TEXTS s" (SELECT " TEXT-REL {: body:^ :}
   plan body s" n" cols var +VAR-COLUMN body s"  AS k FROM " +TEXT
   body t +REL body s"  AS n)" +TEXT
   plan name CTE-AS-PLAIN body +STATEMENT-CTE NULLABLE:SOME
   plan cols var SHAPE-OF ;

\ The active graph's node CTE and k's form, written by the first walk
\ that seeds from every node there and read by the later ones.
: NODES ( ^plan ^walk -- nullable<cte> n )
   {: plan w:^ :}
   plan PLAN-SETS @ {: sets:^ :}
   sets VEC:COUNT 0 ?do
      sets i VEC:AT {: set:^ :}
      set NODE-SET-GRAPH @ plan PLAN-GRAPH @ STR:= if
         set NODE-SET-CTE @ set NODE-SET-KIND @ unloop exit
      then
   loop
   sets VEC:PUSH {: set:^ :}
   plan PLAN-GRAPH @ set NODE-SET-GRAPH !
   plan [: plan w NODE-CTE set NODE-SET-KIND ! set NODE-SET-CTE ! ;]
      IN-STATEMENT
   set NODE-SET-CTE @ set NODE-SET-KIND @ ;

\ r becomes the triple's branch over the records, var's slot meeting k
\ inside it for the column's index; that `=` drops its NULL.
: EXISTS-BRANCH ( ^relation ^plan n ^VEC:vector<n> n ^binding -- )
   {: r:^ plan triple:n recs:^ var:n k:^ :}
   plan triple NULL-PTR recs r false NULL-PTR 0 SOURCE-BRANCH
   r RELATION-BINDINGS @ {: bs:^ :}
   bs bs var FIND-VAR VEC:AT {: b:^ :}
   plan b k SAME-SQL {: same:^ :}
   plan r RELATION-WHERE @ same b BINDING-SQL @ NULLABLE:SOME
   k BINDING-SQL @ NULLABLE:SOME +STRICT ;

\ Appends ` OR `-joined `EXISTS (SELECT 1 FROM ... WHERE ...)` of the
\ triple over the NODE-RECS s leads at e, var's slot meeting k.
: +EXISTS ( ^plan ^VEC:vector<u8> n n n n n ^binding ^rel -- )
   {: plan reds:^ s:n e:n kind:n triple:n var:n k:^ out:^ :}
   plan reds s e kind NODE-LEAD? 0= if exit then
   plan [: plan triple plan reds s e kind NODE-RECS var k EXISTS-BRANCH ;]
   [: out s"  OR " +SEP out s" EXISTS (SELECT 1" +TEXT
      plan out rot +FROM-WHERE out s" )" +TEXT false ;] ONCE drop ;

\ Appends ` OR `-joined `(k IN (t1,...) AND EXISTS (...))` of the list,
\ each term in k's form: the shape's `in` of it where k is native.
: +LIST-TEST ( ^plan ^term-list n n ^binding ^rel -- )
   {: plan l:^ down:n up:n k:^ out:^ :}
   k BINDING-SHAPE @ {: shape:n :}
   l TERM-LIST-TERMS @ {: ts:^ :}
   out s"  OR " +SEP out s" (" +SQL out k +BINDING out s"  IN (" +SQL
   ts VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      shape 0< if out ts i VEC:AT @ +TERM-LITERAL
      else
         out plan shape SHAPE@ SHAPE-IN @ +OPEN-CALL
         out ts i VEC:AT @ +TERM-LITERAL out s" )" +SQL
      then
   loop
   out s" ) AND " +SQL plan l down up out +ROW-EXISTS out s" )" +SQL ;

\ That `x.k` of the walk's kind is an active-graph node: an EXISTS per
\ NODE-RECS and a test per term list, else `false`.
: NEW-NODE-TEST ( ^plan ^walk -- ^rel )
   {: plan w:^ :}
   w WALK-KIND @ {: kind:n :}
   plan kind s" x.k" VALUE {: k:^ :}
   plan w NODE-TRIPLES {: down:n up:n var:n :}
   plan NEW-SQL {: t:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan REDUNDANT-READS {: reds:^ :}
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan reds i 0 kind down var k t +EXISTS
      plan reds i 2 kind up var k t +EXISTS
   loop work mark ARENA:CUT
   plan kind TERM-LISTS {: lists:^ :}
   lists VEC:COUNT 0 ?do plan lists i VEC:AT down up k t +LIST-TEST loop
   t EMPTY? if t s" false" +TEXT then t ;

\ NEW-NODE-TEST's rel for the active graph and the walk's kind, built once
\ for both: every walk's text is the same, its key always `x.k`.
: NODE-SQL ( ^plan ^walk -- ^rel )
   {: plan w:^ :}
   plan PLAN-TESTS @ {: tests:^ :}
   tests VEC:COUNT 0 ?do
      tests i VEC:AT {: t:^ :}
      t NODE-TEST-GRAPH @ plan PLAN-GRAPH @ STR:=
      t NODE-TEST-KIND @ w WALK-KIND @ = and if
         t NODE-TEST-TEST @ unloop exit
      then
   loop
   tests VEC:PUSH {: t:^ :}
   plan PLAN-GRAPH @ t NODE-TEST-GRAPH ! w WALK-KIND @ t NODE-TEST-KIND !
   plan [: plan w NEW-NODE-TEST t NODE-TEST-TEST ! ;] IN-STATEMENT
   t NODE-TEST-TEST @ ;

\ Whether the node is variable var; asking interns nothing.
: VAR-IS? ( ^plan n n -- bool )
   {: plan node:n var:n :}
   plan node FOUND-VAR {: found:n :}
   found 0< 0= found var = and ;

\ Whether the item binds var to a node of its graph: a joined triple's
\ subject or object, or a walk's end when none is given: one answers itself.
: NODE-END? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   plan TREE {: state :}
   it ITEM-NODE @ {: triple:n :}
   it ITEM-KIND @ KIND-PATH-WALK KIND-EQ if
      plan state triple NODE-A@ GIVEN? plan state triple NODE-C@ GIVEN? or
      if false exit then
   else it JOINED-TRIPLE? 0= if false exit then then
   plan state triple NODE-A@ var VAR-IS?
   plan state triple NODE-C@ var VAR-IS? or ;

\ Whether an item of the walk's graph binds var to a node there: one before
\ index at, or a joined triple before to, which the run joins too.
: NODE? ( ^plan ^VEC:vector<item> n n n -- bool )
   {: plan items:^ var:n at:n to:n :}
   items at VEC:AT ITEM-GRAPH @ {: graph:str :}
   to 0 ?do
      items i VEC:AT {: it:^ :}
      i at < it JOINED-TRIPLE? or it ITEM-GRAPH @ graph STR:= and if
         plan it var NODE-END? if true unloop exit then
      then
   loop false ;

\ The walk of the triple at index at of a run ending before to, its name left
\ to JOIN-WALK, from the first seed the header lists that it has, the
\ subject's before the object's.
: NEW-WALK ( ^plan ^VEC:vector<item> n n n ^relation -- ^walk )
   {: plan items:^ at:n to:n triple:n r:^ :}
   plan TREE {: state :}
   items at VEC:AT ITEM-GRAPH @ {: g:str :}
   plan AL [type] walk ALLOC:NEW {: w:^ :}
   plan PLAN-ANCHOR @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: a:^ :}
         a ANCHOR-BOUNDS @ a ANCHOR-GROUP @ plan TOP-LEVEL LEVEL-NODE @ = and
         if a NULLABLE:SOME else NULLABLE:NONE then
      ENDOF
   ;MATCH w WALK-WITHIN !
   triple w WALK-NODE !
   state triple NODE-B@ {: path:n :}
   state path NODE-OP@ w WALK-OP !
   state path NODE-A@ w WALK-OPERAND !
   state triple NODE-A@ {: s:n :} state triple NODE-C@ {: o:n :}
   w PLUS? 0= {: zero:bool :}
   plan s CONSTANT-END dup 0<> state s VARIABLE? and zero and if
      plan items plan s VAR at to NODE? 0= if drop 0 then
   then {: cs:n :}
   plan o CONSTANT-END dup 0<> state o VARIABLE? and zero and if
      plan items plan o VAR at to NODE? 0= if drop 0 then
   then {: co:n :}
   cs 0<> if plan g w cs o false false SEED! w exit then
   co 0<> if plan g w co s true false SEED! w exit then
   plan items s w VALUES-SEED? if plan g w s o false false SEED! w exit then
   plan items o w VALUES-SEED? if plan g w o s true false SEED! w exit then
   plan s GIVEN? if plan g w s o false false SEED! w exit then
   plan o GIVEN? if plan g w o s true false SEED! w exit then
   plan r s BOUND? if plan g w s o false true SEED! w exit then
   plan r o BOUND? if plan g w o s true true SEED! w exit then
   plan g w s o false false SEED! w ;

\ Ends in out the seeds opened by `k FROM (SELECT `: the graph's nodes alone.
: +NODES-ONLY ( ^plan ^walk ^rel -- )
   {: plan w:^ out:^ :}
   out s" ) AS x WHERE (" +TEXT out plan w NODE-SQL +REL out s" )" +TEXT ;

\ Appends to out the values r binds the seed to; unless they are r's alone,
\ only the graph's nodes: a seed answers itself at length zero.
: REST-SEEDS ( ^plan ^walk ^relation ^rel -- )
   {: plan w:^ r:^ out:^ :}
   w WALK-VAR @ {: var:n :}
   plan r RELATION-BINDINGS @ var SHAPE-OF w WALK-KIND !
   w WALK-R @ {: c:^ :} c CTE-NAME @ {: n:str :}
   \ Read once more here, nameR is kept whole: r's columns read no union.
   r RELATION-BINDINGS @ KEPT-WHOLE
   w WALK-NODED @ if
      plan out n r RELATION-BINDINGS @ var +VAR-COLUMN
      out s"  AS k FROM " +TEXT out c +CTE-NAME exit
   then
   out s" k FROM (SELECT " +TEXT
   plan out n r RELATION-BINDINGS @ var +VAR-COLUMN
   out s"  AS k FROM " +TEXT out c +CTE-NAME plan w out +NODES-ONLY ;

\ Appends to the rel the active graph's nodes as k, none when no source
\ is in the graph.
: NODE-SEEDS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   plan w NODES w WALK-KIND ! MATCH nullable
      none OF v s" NULL::jsonb AS k WHERE false" +SQL ENDOF
      some OF {: c:^ :} v s" k FROM " +SQL v c +CTE-NAME ENDOF
   ;MATCH ;

\ Appends `(t),...`, the terms of the walk's VALUES column, in GENERIC form.
: +VALUES-ROWS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   plan TREE {: state :} w WALK-COLUMN @ {: col:n :}
   false state w WALK-VALUES @ NODE-B@ begin dup 0<> while
      {: more:bool list:n :}
      more if v s" ," +SQL then
      state state list NODE-A@ col ROW-CELL {: t:n :}
      v s" (" +SQL plan v plan t CONSTANT-VALUE GENERIC +VALUE v s" )" +SQL
      true state list NODE-B@
   repeat 2drop ;

\ Appends the walk's VALUES column's terms as k; for `*` and `?`, only the
\ graph's nodes: a variable seed answers only a node at length zero.
: VALUES-SEEDS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   GENERIC w WALK-KIND !
   v s" k FROM (SELECT * FROM (VALUES " +TEXT plan w v +VALUES-ROWS
   v s" ) AS v(k)" +TEXT
   w PLUS? if v s" ) AS x" +TEXT else plan w v +NODES-ONLY then ;

\ Adds to the walk's CTEs nameS, the distinct seeds k of the walk; for `+`,
\ only where nameW joins it.
: SEEDS ( ^plan ^walk ^relation -- )
   {: plan w:^ r:^ :}
   w PLUS? plan w PAIR-SEEDED? and if w WALK-START @ w WALK-KIND ! exit then
   w PLUS? plan w GIVEN-START? and if plan w GIVEN-KIND drop exit then
   plan TEXTS s" (SELECT DISTINCT " TEXT-REL {: body:^ :}
   plan w WALK-SEED @ GIVEN? if
      w WALK-EACH @ w WALK-NODED @ 0= and if
         body s" k FROM (SELECT " +TEXT plan w body GIVEN-SEEDS
         plan w body +NODES-ONLY
      else plan w body GIVEN-SEEDS then
   else w WALK-VALUES @ 0<> if plan w body VALUES-SEEDS
   else w WALK-REST @ if plan w r body REST-SEEDS
   else plan w body NODE-SEEDS then then then
   body s" )" +TEXT
   plan w s" s" WALK-CTE-NAME {: n:str :}
   plan SQL-AL w WALK-CTES @ n CTE-AS-PLAIN body +CTE
   w WALK-S ! ;

\ Appends the join to pairs p on c: plainly where plain, else a LATERAL
\ subquery ending OFFSET 0.
: +STEP ( ^rel ^rel bool ^rel -- )
   {: out:^ p:^ plain:bool c:^ :}
   plain if out s"  JOIN " +TEXT
   else out s"  CROSS JOIN LATERAL (SELECT * FROM " +TEXT then
   out p +REL out s"  AS p" +TEXT
   plain if out s"  ON " +TEXT else out s"  WHERE " +TEXT then
   c EMPTY? if out s" true" +TEXT else out c +REL then
   plain 0= if out s"  OFFSET 0) AS p" +TEXT then ;

\ Appends `,` and the step end p.b in the steps' start form.
: +KEY ( ^plan ^rel ^walk -- )
   {: plan v:^ w:^ :}
   w WALK-START @ {: start:n :}
   v s" ," +SQL
   start 0< if
      plan v plan w WALK-END @ s" p.b" VALUE start +VALUE
   else v plan start SHAPE@ SHAPE-IN @ s" p.b" +CALL then ;

\ Whether a step from a binding of shape at reads p.an: the steps hold an
\ and at is of the end's root.
: AN-AT? ( ^plan ^walk n -- bool )
   {: plan w:^ at:n :}
   w WALK-ROOTED @ plan at w WALK-END @ ONE-ROOT? and ;

\ A step's pairs p start at at: `p.an = at`, which an index serves, where
\ AN-AT? holds, else p.a meets at.
: STEP-FROM ( ^plan ^walk ^binding -- ^rel )
   {: plan w:^ at:^ :}
   plan w at BINDING-SHAPE @ AN-AT? if
      plan plan plan w WALK-END @ ROOT s" p.an" VALUE at SAME-SQL {: c:^ :}
      w WALK-GUARDED @ 0= if c exit then
      plan NEW-SQL {: v:^ :} v s" p.ag" +SQL
      c EMPTY? 0= if v s"  AND " +SQL v c +REL then v exit
   then
   plan plan w WALK-START @ s" p.a" VALUE at SAME-SQL ;

\ The shape of the seed as the first step meets it: the seeds' form, or
\ the end's root where the seed is a term only an may hold.
: SEED-SHAPE ( ^plan ^walk -- n )
   {: plan w:^ :}
   w WALK-HELD @ 0= if w WALK-KIND @ exit then
   plan w WALK-END @ ROOT ;

\ The seed as the first step meets it: s.k, or the root's `in` of it.
: SEED-AT ( ^plan ^walk -- ^binding )
   {: plan w:^ :}
   plan w SEED-SHAPE {: shape:n :}
   w WALK-HELD @ 0= if plan shape s" s.k" VALUE exit then
   plan NEW-SQL {: v:^ :}
   v plan shape SHAPE@ SHAPE-IN @ s" s.k" +CALL
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   b -1 shape v s" " SET-BINDING b ;

\ Whether a further step starts from n, the end in the start form: one of
\ the steps' forms is a term and they hold no an.
: KEY? ( ^walk -- bool )
   {: w:^ :}
   w WALK-START @ 0< w WALK-END @ 0< xor
   w MORE? and w WALK-ROOTED @ 0= and ;

\ The shape of the end a further step starts from.
: NEXT-SHAPE ( ^walk -- n )
   {: w:^ :} w KEY? if w WALK-START @ else w WALK-END @ then ;

\ The end a further step starts from: w.n where KEY?, else w.e.
: NEXT-AT ( ^plan ^walk -- ^binding )
   {: plan w:^ :}
   plan w NEXT-SHAPE w KEY? if s" w.n" else s" w.e" then VALUE ;

\ Whether the first steps join the seeds to the pairs.
: SEEDS-JOINED? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan w PAIR-SEEDED? 0= plan w GIVEN-START? 0= and ;

\ Whether a step reads p.an: the first or a further one.
: AN-READ? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan w SEEDS-JOINED? if
      plan w plan w SEED-SHAPE AN-AT? if true exit then
   then
   w MORE? 0= if false exit then
   plan w w NEXT-SHAPE AN-AT? ;

\ Whether the walk's first ends or a step reads p.a.
: A-READ? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan w PAIR-SEEDED? if true exit then
   plan w SEEDS-JOINED? if
      plan w plan w SEED-SHAPE AN-AT? 0= if true exit then
   then
   w MORE? 0= if false exit then
   plan w w NEXT-SHAPE AN-AT? 0= ;

\ Appends branch r, number k, of the walk's steps: `SELECT [a,]b[,an[,ag]]`,
\ the columns a reader reads, named in branch 0, and r's FROM and WHERE.
: +PAIRS ( n ^relation ^plan ^walk ^rel -- )
   {: k:n r:^ plan w:^ v:^ :}
   k 0<> if v s"  UNION ALL " +SQL then
   r RELATION-BINDINGS @ {: bs:^ :}
   v s" SELECT " +SQL
   plan w A-READ? if
      plan v bs w WALK-A @ w WALK-START @
      k 0= if s"  AS a," else s" ," then +PAIR
   then
   plan v bs w WALK-B @ w WALK-END @ k 0= if s"  AS b" else s" " then +PAIR
   plan w AN-READ? if
      w WALK-GUARDED @ if plan NEW-SQL else NULL-PTR then {: g:^ :}
      v s" ," +SQL v plan w WALK-END @ w WALK-A @ r g REL-AN +REL
      k 0= if v s"  AS an" +SQL then
      g NULL-PTR <> if
         v s" ," +SQL v g +REL k 0= if v s"  AS ag" +SQL then
      then
   then plan v r +FROM-WHERE ;

\ Adds to r's WHERE that the step's subject is the anchor's value at; a
\ branch that binds no subject is left as it is.
: +WITHIN ( ^plan ^walk ^relation ^binding -- )
   {: plan w:^ r:^ at:^ :}
   w WALK-INVERSE @ if w WALK-B @ else w WALK-A @ then {: s:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs s FIND-VAR {: k:n :}  k 0< if exit then
   plan r RELATION-WHERE @ plan bs k VEC:AT at SAME-SQL +CONDITION ;

\ Writes the steps into the walk's body after SEEDS, whose form SEED-SHAPE
\ reads: one branch per pass holding an; within an anchor, LATERAL from its rows.
: WRITE-STEPS ( ^plan ^walk -- )
   {: plan w:^ :}
   w WALK-STEPS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: rp:^ :}
   w WALK-BODY @ {: v:^ :}
   v s" (" +SQL
   w WALK-WITHIN @ MATCH nullable
      none OF NULL-PTR ENDOF
      some OF {: a:^ :}
         plan NEXT-ALIAS {: alias:str :}
         v s" SELECT p.* FROM " +SQL a ANCHOR-TABLE @ v alias +AS-OF
         v s"  CROSS JOIN LATERAL (" +SQL
         plan alias a ANCHOR-COLS @ ALIASED 0 VEC:AT
      ENDOF
   ;MATCH {: at:^ :}
   [: at NULL-PTR <> if plan w rot at +WITHIN else drop then ;] {: within :}
   w WALK-ROOTED @ if rp RELATION-BRANCHES @ else NULLABLE:NONE then
   MATCH nullable
      none OF plan rp WRITE-WHOLE rp within execute 0 rp plan w v +PAIRS ENDOF
      some OF {: b:^ :}
         plan b WRITE-KEPT
         plan b [: dup within execute plan w v +PAIRS false ;] ANY-OF drop
      ENDOF
   ;MATCH
   at NULL-PTR <> if v s"  OFFSET 0) AS p" +TEXT then
   v s" )" +TEXT ;

\ Whether nameW carries the seed k, which a part reads: it is not given
\ and the walk is not spent.
: SEED-READ? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan w WALK-SEED @ GIVEN? 0= w WALK-SPENT @ 0= and ;

\ Appends `SELECT [k,]e[,n] FROM ` and its item: the start, p.a where all, else
\ s.k where SEED-READ?, the end p.b, then the pairs AS p where all, else nameS
\ AS s.
: +FIRST-HEAD ( ^plan ^walk ^rel bool -- )
   {: plan w:^ v:^ all:bool :}
   v s" SELECT " +SQL
   all if v s" p.a AS k," +SQL
   else plan w SEED-READ? if v s" s.k AS k," +SQL then then
   v s" p.b AS e" +SQL w KEY? if plan v w +KEY v s"  AS n" +SQL then
   v s"  FROM " +SQL
   all if v w WALK-PAIRS @ +REL v s"  AS p" +TEXT exit then
   v w WALK-S @ +CTE-NAME v s"  AS s" +SQL ;

\ Appends, after UNION ALL where written, the seeds joined by c to the steps'
\ pairs: each branch's where they keep a union not written whole over fused
\ sources.
: +FIRST-ARMS ( ^plan ^walk ^rel nullable<relation> ^rel bool -- )
   {: plan w:^ v:^ steps c:^ written:bool :}
   steps MATCH nullable
      none OF ENDOF
      some OF {: r:^ :}
         w WALK-ONCE @ 0= if
            r RELATION-BRANCHES @ MATCH nullable
               none OF ENDOF
               some OF {: b:^ :}
                  \ A union written whole joins its fused sources once; one
                  \ left unjoined, a rooted walk's, splits like its steps.
                  b BRANCHES-SOURCE @ MATCH branch-source
                     kept OF drop false ENDOF
                     item OF
                        b BRANCHES-COLUMNS @ NULLABLE:SOME? if drop false
                        else plan swap FUSES? then
                     ENDOF
                  ;MATCH 0= if
                     plan b [: swap 0<> written or >r >r
                        plan w v r> NULLABLE:SOME c r> RECURSE false ;]
                     ANY-OF drop exit
                  then
               ENDOF
            ;MATCH
         then
      ENDOF
   ;MATCH
   written if v s"  UNION ALL " +SQL then
   plan w v false +FIRST-HEAD
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ Only the walk's own steps may be none, so none reads its pairs.
   steps MATCH nullable
      none OF w WALK-PAIRS @ false ENDOF
      some OF {: sr:^ :}
         w WALK-STEPS @ MATCH nullable none OF false ENDOF some OF sr = ENDOF
         ;MATCH {: top:bool :}
         top if w WALK-PAIRS @ else plan WORK-AL NEW-TRANSIENT NEW-REL then
         {: q:^ :}
         top 0= if
            q s" (" +SQL 0 sr plan w q +PAIRS q s" )" +TEXT
         then
         q sr RELATION-TABLE @ STR:LEN 0= w WALK-PROBED @ and
      ENDOF
   ;MATCH {: p:^ lateral:bool :}
   v p lateral 0= c +STEP
   work mark ARENA:CUT ;

\ Appends `SELECT p.b AS e[,n]` from the steps from the given end, compiled
\ with it, AS p. That compile sets the walk's b, which is put back.
: +GIVEN-STEPS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   w WALK-B @ {: b:n :}
   \ A walk is one pattern: its pairs counted these reads, the nest's
   \ included, and more.
   plan PLAN-READS @ {: reads:n :} 0 plan PLAN-READS !
   plan PLAN-NEST-READS @ {: nested:n :} 0 plan PLAN-NEST-READS !
   plan w w WALK-SEED @ STEPS-AT {: r:^ :}
   reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
   v s" SELECT p.b AS e" +SQL w KEY? if plan v w +KEY v s"  AS n" +SQL then
   v s"  FROM (SELECT " +SQL
   r RELATION-EMPTY? if
      plan v w WALK-END @ +NULL v s"  AS b WHERE false" +SQL
   else
      plan r WRITE-WHOLE
      plan v r RELATION-BINDINGS @ w WALK-B @ w WALK-END @ s"  AS b" +PAIR
      plan v r +FROM-WHERE
   then v s" ) AS p" +SQL
   b w WALK-B ! ;

\ Appends nameW's first steps: all the pairs where PAIR-SEEDED?, the steps
\ from the given end where GIVEN-START?, else the seeds joined to each
\ branch of the steps, UNION ALL.
: +FIRST-STEPS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   plan w PAIR-SEEDED? if
      plan w v true +FIRST-HEAD exit
   then
   plan w GIVEN-START? if plan w v +GIVEN-STEPS exit then
   plan w v w WALK-STEPS @ plan w plan w SEED-AT STEP-FROM false +FIRST-ARMS ;

\ Adds nameW([k,]e[, n]) to the walk's CTEs: the seed k where SEED-READ?, and
\ the ends e of one step for `?`, else of each further step, UNION (distinct).
: WALK-CTE ( ^plan ^walk -- )
   {: plan w:^ :}
   plan w SEED-READ? {: k:bool :}
   plan NEW-SQL {: v:^ :}
   plan SQL-AL plan w s" w" WALK-CTE-NAME CTE-AS-PLAIN true v NEW-CTE {: c:^ :}
   c w WALK-W !
   v s" (" +SQL plan w v +FIRST-STEPS
   w MORE? if
      v s"  UNION SELECT " +SQL k if v s" w.k," +SQL then
      v s" p.b" +SQL w KEY? if plan v w +KEY then
      v s"  FROM " +SQL v c +CTE-NAME v s"  AS w" +SQL
      w WALK-PROBED @ 0= {: plain:bool :}
      v w WALK-PAIRS @ plain plan w plan w NEXT-AT STEP-FROM +STEP
   then v s" )" +TEXT
   w WALK-CTES @ c LIST-CTE ;

\ An end of the walk whose value in a part is b: a constant meets b; a
\ variable's first end is a column of the form, a later one meets it.
: +END ( ^plan n ^binding n ^VEC:vector<binding> ^VEC:vector<binding>
      ^rel ^clause bool -- )
   {: plan node:n b:^ form:n seen:^ cols:^ list:^ cond:^ first:bool :}
   plan TREE node VARIABLE? 0= if
      plan b plan node CONSTANT-VALUE SAME-SQL {: eq:^ :}
      plan cond eq b BINDING-SQL @ NULLABLE:SOME NULLABLE:NONE +STRICT exit
   then
   plan node VAR {: var:n :}
   seen var FIND-VAR {: k:n :}
   k -1 > if
      seen k VEC:AT {: s:^ :} plan s b SAME-SQL {: eq:^ :}
      plan cond eq s BINDING-SQL @ NULLABLE:SOME b BINDING-SQL @ NULLABLE:SOME
      +STRICT exit
   then
   b seen COPY-BINDING var >U32 seen LAST BINDING-VAR !
   cols var form plan PLAN-EMPTY @ s" " BIND
   list s" ," +SEP plan list b form +VALUE
   first if list s"  AS " +SQL list var +NAME then ;

\ The seed's end where a FILTER pins it to the constant the walk seeds
\ from, which the answer binds it to; else 0.
: PINNED-END ( ^plan ^walk -- n )
   {: plan w:^ :}
   plan TREE {: state :}
   w WALK-NODE @ {: triple:n :}
   w WALK-INVERSE @ if state triple NODE-C@ else state triple NODE-A@ then
   {: end:n :}
   end w WALK-SEED @ = if 0 else end then ;

\ Appends `SELECT ... FROM t WHERE ...`, a part of the walk's answer from k to
\ e, the end in the form, its WHERE also holding c; answers its columns.
: +PART ( ^plan ^walk ^cte ^binding ^binding n ^rel ^rel bool
      -- ^VEC:vector<binding> )
   {: plan w:^ t:^ k:^ e:^ form:n c:^ v:^ first:bool :}
   \ The seed and the far end bind at most one variable each.
   plan 2 NEW-BINDINGS {: seen:^ :} plan 2 NEW-BINDINGS {: cols:^ :}
   plan NEW-SQL {: list:^ :} plan NEW-CLAUSE {: cond:^ :}
   plan w SEED-READ? if
      plan w WALK-SEED @ k w WALK-KIND @ seen cols list cond first +END
   then
   plan w PINNED-END {: pin:n :}
   pin 0<> if
      plan pin plan w WALK-SEED @ GIVEN w WALK-KIND @ seen cols list cond
      first +END
   then
   plan w WALK-FAR @ e form seen cols list cond first +END
   plan cond c +CONDITION
   v s" SELECT " +SQL v list +REL v s"  FROM " +SQL v t +CTE-NAME
   plan v cond +WHERE cols ;

\ r in parentheses and, where union, its record opened meeting no row, else -1:
\ a walk's answer meets the row only once it is joined.
: PARENS ( ^plan ^rel bool -- ^rel n )
   {: plan r:^ union:bool :}
   plan TEXTS s" (" TEXT-REL {: out:^ :}
   union if plan out -1 false +SCREEN else -1 then {: k:n :}
   out r +REL out s" )" +TEXT out k ;

\ The walk's answer and its columns; a spent walk's holds its far ends alone;
\ an end is native where the seeds and the steps' ends share a shape.
: ANSWER ( ^plan ^walk -- ^rel ^VEC:vector<binding> )
   {: plan w:^ :}
   w WALK-KIND @ {: kind:n :} w WALK-END @ {: end:n :}
   w PLUS? kind end = or if end else GENERIC then {: form:n :}
   plan NEW-SQL {: v:^ :}
   w WALK-EACH @ if v w WALK-CTES @ CTES-FIRST @ +WITH then
   plan w PAIR-SEEDED? if w WALK-START @ else kind then {: ks:n :}
   plan ks s" k" VALUE {: k:^ :} plan end s" e" VALUE {: e:^ :}
   w PLUS? 0= w MORE? and w WALK-EACH @ 0= and
   plan w SEED-READ? plan w WALK-SEED @ GIVEN? or and {: apart:bool :}
   apart if plan NEW-SQL else plan PLAN-EMPTY @ then {: c:^ :}
   apart if
      plan w SEED-READ? if
         plan c k form +VALUE c s"  <> " +SQL plan c e form +VALUE
      else
         \ The walk's UNION keeps its ends distinct, and this test drops the
         \ one end equal to the given seed, so UNION ALL repeats no row.
         plan e plan w WALK-SEED @ GIVEN SAME-SQL {: eq:^ :}
         c s" (" +SQL eq EMPTY? if c s" true" +SQL else c eq +REL then
         c s" ) IS NOT TRUE" +SQL
      then
   then
   plan w w WALK-W @ k e form c v true +PART
      {: cols:^ :}
   w PLUS? 0= if
      apart w WALK-EACH @ or
      if v s"  UNION ALL " +SQL else v s"  UNION " +SQL then
      plan w w WALK-S @ plan kind s" k" VALUE
         plan kind s" k" VALUE form plan PLAN-EMPTY @ v false +PART drop
   then
   \ PostgreSQL never pulls up a UNION, nor a UNION ALL under the walk's WITH.
   plan v apart PARENS {: rec:n :}
   rec -1 > if plan cols rec RECORD-COLUMNS then cols ;

\ Whether paths a and b are one path: one operator over equal operands, or
\ one term, which the query holds once.
: SAME-PATH? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   a b = if true exit then
   a 0= b 0= or if false exit then
   state a NODE-K {: k:n :}
   state b NODE-K k <> if false exit then
   k N-PATH = if
      state a NODE-OP@ state b NODE-OP@ <> if false exit then
   else k N-LIST <> if false exit then then
   state state a NODE-A@ state b NODE-A@ RECURSE 0= if false exit then
   state state a NODE-B@ state b NODE-B@ RECURSE ;

\ A bound over the keys of the names tK and vK the plan has written.
: KEY-CAP ( ^plan -- n )
   {: plan :} plan PLAN-SERIAL @ plan PLAN-VARIABLES @ VEC:COUNT max 1+ 2 * ;

\ The walk's digest, of t, its nameR's text, taken at the first ask.
: DIGEST-OF ( ^plan ^walk ^rel -- n )
   {: plan w:^ t:^ :}
   w WALK-DIGEST @ {: d:n :} d 0<> if d exit then
   plan PLAN-CURSORS @ t NAMELESS-DIGEST dup w WALK-DIGEST ! ;

\ Whether rest walk b's nameR, of text t, is a's but for names, the
\ renaming taking a's seed's column to b's, in a store that writes no name
\ the renaming would take.
: ONE-REST? ( ^plan ^walk ^walk ^rel -- bool )
   {: plan a:^ b:^ t:^ :}
   plan PLAN-STORE @ STORE-NAMES @ if false exit then
   plan a a WALK-R @ CTE-BODY @ DIGEST-OF plan b t DIGEST-OF <>
   if false exit then
   plan RENAMING-OF {: rn:^ :}
   plan PLAN-CURSORS @ rn plan KEY-CAP a WALK-R @ CTE-BODY @ t RENAMED=
   0= if false exit then
   rn 0 a WALK-VAR @ 2 * 1+ PAIRED b WALK-VAR @ 2 * 1+ = ;

\ Whether shared walks a and b write one nameR, nameP, nameS and nameW,
\ names aside; t is b's rest.
: SAME-WALK? ( ^plan ^walk ^walk ^rel -- bool )
   {: plan a:^ b:^ t:^ :}
   a WALK-KEY @ b WALK-KEY @ <> if false exit then
   plan TREE {: state :}
   a WALK-OP @ b WALK-OP @ <> if false exit then
   a WALK-INVERSE @ b WALK-INVERSE @ xor if false exit then
   a WALK-REST @ b WALK-REST @ xor if false exit then
   a WALK-NODED @ b WALK-NODED @ xor if false exit then
   a WALK-SPENT @ b WALK-SPENT @ xor if false exit then
   a WALK-VALUES @ b WALK-VALUES @ <> if false exit then
   a WALK-COLUMN @ b WALK-COLUMN @ <> if false exit then
   a WALK-GRAPH @ b WALK-GRAPH @ STR:= 0= if false exit then
   a WALK-WITHIN @ b WALK-WITHIN @ <> if false exit then
   a WALK-SEED @ {: x:n :} b WALK-SEED @ {: y:n :}
   x y = state x VARIABLE? state y VARIABLE? and or 0= if false exit then
   state a WALK-OPERAND @ b WALK-OPERAND @ SAME-PATH? 0= if false exit then
   a WALK-REST @ 0= if true exit then
   plan a b t ONE-REST? ;

\ h with n taken in.
: KEY-MIX ( n n -- n ) xor HM:HASH64 ;

\ h with path p taken in as SAME-PATH? compares it: its operators and
\ lists in order, and each other node, which the query holds once.
: PATH-KEY ( ^syntax n n -- n )
   {: state h:n p:n :}
   p 0= if h exit then
   state p NODE-K {: k:n :}
   k N-PATH = k N-LIST = or 0= if h p KEY-MIX exit then
   h k KEY-MIX k N-PATH = if state p NODE-OP@ KEY-MIX then
   state swap state p NODE-A@ RECURSE
   state swap state p NODE-B@ RECURSE ;

\ A digest of what SAME-WALK? compares of the shared walk but its rest's
\ text, and of that rest's k columns.
: WALK-KEY-OF ( ^plan ^walk n -- n )
   {: plan w:^ k:n :}
   plan TREE {: state :}
   w WALK-OP @ 4 lshift
   w WALK-INVERSE @ if 1 or then
   w WALK-REST @ if 2 or then
   w WALK-NODED @ if 4 or then
   w WALK-SPENT @ if 8 or then
   HM:HASH64 k KEY-MIX
   w WALK-SEED @ {: x:n :} state x VARIABLE? if -1 else x then KEY-MIX
   w WALK-VALUES @ KEY-MIX w WALK-COLUMN @ KEY-MIX
   w WALK-WITHIN @ MATCH nullable none OF 0 ENDOF some OF PTR>N ENDOF ;MATCH
   KEY-MIX
   w WALK-GRAPH @ FNV
   state swap w WALK-OPERAND @ PATH-KEY ;

\ The walk written before that the shared walk equals, whose CTEs and
\ answer's forms it takes, else none; t, of k columns, would be its nameR,
\ whose columns the plan's renaming then pairs with that walk's.
: SHARE ( ^plan ^walk ^rel n -- nullable<walk> )
   {: plan w:^ t:^ k:n :}
   plan PLAN-GRAPH @ w WALK-GRAPH !
   plan w k WALK-KEY-OF w WALK-KEY !
   plan PLAN-WALKS @ {: ws:^ :}
   plan PLAN-WALK-INDEX @ ws VEC:COUNT w WALK-KEY @
   [: ws swap 1- VEC:AT @ plan swap w t SAME-WALK? ;] FIND-ENTRY {: at:n :}
   at 0= if NULLABLE:NONE exit then
   ws at 1- VEC:AT @ {: e:^ :}
   w PLUS? 0= if e WALK-S @ w WALK-S ! then
   w WALK-REST @ if e WALK-R @ w WALK-R ! then
   e WALK-W @ w WALK-W ! e WALK-KIND @ w WALK-KIND !
   e WALK-START @ w WALK-START ! e WALK-END @ w WALK-END !
   e NULLABLE:SOME ;

\ A copy of the walk in the plan's allocator, which SHARE reads after a
\ region the walk is in ends.
: KEPT-WALK ( ^plan ^walk -- ^walk )
   {: plan w:^ :}
   plan AL [type] walk ALLOC:NEW {: c:^ :}
   w BYTE-VIEW c BYTE-VIEW [type] walk width>n BYTE-COPY c ;

\ Past 8 walks an index costs least, measured at 4 to 48 of them: within
\ 2 in 10,000 of the fewest instructions and at the least peak at each.
8 constant WALK-SCAN-MOST

\ Lists a copy of the shared walk among those SHARE finds.
: KEEP-WALK ( ^plan ^walk -- )
   {: plan w:^ :}
   plan PLAN-WALKS @ {: ws:^ :}
   plan [: plan w KEPT-WALK ws VEC:PUSH ! ;] IN-STATEMENT
   ws VEC:COUNT WALK-SCAN-MOST > if
      plan PLAN-WALK-INDEX plan PLAN-STATEMENT @ TEXTS-AL @ ws VEC:COUNT
      w WALK-KEY @ [: ws swap 1- VEC:AT @ WALK-KEY @ ;] INDEX-NEWEST
   then ;

\ r's column rels, which only r holds, copied out of held into the
\ leaves, and held ended.
: KEEP-COLUMNS ( ^plan ^relation ^region -- )
   {: plan r:^ held:^ :}
   held NULL-PTR = if exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :} plan PLAN-LEAVES @ NEW-REL {: v:^ :}
      v b BINDING-SQL @ +REL v b BINDING-SQL !
   loop held END-REGION ;

\ Whether node n may answer apart where its text is read twice: it calls
\ something volatile or names a variable the substitution binds.
: VARIES? ( ^plan n -- bool )
   {: plan n:n :}
   plan TREE n VOLATILE? if true exit then
   plan n [: plan plan PLAN-OUTER @ rot BOUND-IN NULLABLE:SOME? ;] READS-ANY? ;

\ Whether FILTER node's EXISTS group is one ITEMS added to level l's items.
: MERGED-FILTER? ( ^plan ^level n -- bool )
   {: plan l:^ node:n :}
   plan TREE node EXISTS-GROUP {: g:n :}
   g 0= if false exit then
   l [: g = ;] SOME-MERGED? ;

\ Whether a FILTER of group g, or of a group or GRAPH in it, that the fold
\ applied VARIES?, but one whose group ITEMS added to level l's items;
\ GROUP-FILTERS holds those still pending.
: FILTERS-VARY? ( ^plan ^level n -- bool )
   {: plan l:^ g:n :}
   plan TREE {: state :}
   state g NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K {: k:n :}
      k N-FILTER = if
         plan l node MERGED-FILTER? if false else
            plan GROUP-FILTERS node NUMBER-LISTED? 0=
            plan node VARIES? and
         then
      else k N-GROUP = if plan l node RECURSE
      else k N-GRAPH = if plan l state node NODE-B@ RECURSE
      else false then then then
      if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether an item folded into the group's relation or a FILTER applied to
\ it VARIES?, those of the groups ITEMS added to its items included.
: HELD-VARIES? ( ^plan ^VEC:vector<item> -- bool )
   {: plan items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ if
         plan x ITEM-NODE @ VARIES? if true unloop exit then
      then
   loop
   plan TOP-LEVEL {: l:^ :}
   plan l l LEVEL-NODE @ FILTERS-VARY? if true exit then
   l [: plan l rot FILTERS-VARY? ;] SOME-MERGED? ;

\ Whether the walk's CTEs answer alike wherever read, so the statement's
\ WITH holds them once: of a rest walk, HELD-VARIES? fails of items; else
\ the substitution gives no seed.
: SHAREABLE? ( ^plan ^walk ^VEC:vector<item> -- bool )
   {: plan w:^ items:^ :}
   w WALK-REST @ if plan items HELD-VARIES? 0= exit then
   plan w WALK-SEED @ OUTER-ALWAYS NULLABLE:SOME? 0= ;

\ Notes the rest walk's seed variable and whether its seeds are r's alone:
\ for `+`, in the group ONCE+ compiles, or where NODE? holds of item at.
: REST-SEED ( ^plan ^VEC:vector<item> n n ^walk -- )
   {: plan items:^ at:n to:n w:^ :}
   plan w WALK-SEED @ VAR {: var:n :} var w WALK-VAR !
   plan TOP-LEVEL LEVEL-NODE @ plan PLAN-ONCE @ = {: once:bool :}
   w PLUS? once or plan items var at to NODE? or w WALK-NODED ! ;

\ Whether r binds var, neither the seed nor substituted.
: REST-VAR? ( ^plan ^relation n n -- bool )
   {: plan r:^ var:n seed:n :}
   var seed = if false exit then
   plan var SUBSTITUTED? if false exit then
   r RELATION-BINDINGS @ var FIND-VAR -1 > ;

\ Whether FILTER f reads a REST-VAR? of r.
: READS-REST? ( ^plan n ^relation n -- bool )
   {: plan f:n r:^ seed:n :}
   plan plan TREE f NODE-A@ [: plan r rot seed REST-VAR? ;] READS-ANY? ;

\ Whether JOIN-EACH takes walk w at at: r binds its seed natively;
\ HELD-VARIES?; an index finds its start in every source.
: EACH-SEED? ( ^plan ^VEC:vector<item> n ^walk ^relation -- bool )
   {: plan items:^ at:n w:^ r:^ :}
   plan w WALK-SEED @ VAR {: seed:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b BINDING-VAR @ seed = b BINDING-SHAPE @ GENERIC = and
      if false unloop exit then
   loop
   plan items HELD-VARIES? 0= if false exit then
   plan PLAN-GRAPH @ {: around:str :}
   items at VEC:AT ITEM-GRAPH @ plan PLAN-GRAPH !
   plan w WALK-OPERAND @ w WALK-INVERSE @ true INDEXED-STEPS?
   around plan PLAN-GRAPH ! ;

\ The distinct values of r's binding b as a derived table.
: DISTINCT-OF ( ^plan ^binding ^relation -- ^rel )
   {: plan b:^ r:^ :}
   plan NEW-SQL {: out:^ :}
   out s" (SELECT DISTINCT" +TEXT plan out b b BINDING-SHAPE @ true +COLUMN-AS
   plan out r +FROM-WHERE out s" )" +TEXT out ;

\ The distinct values of r's one binding, the walk's seed, as a derived table.
: SEED-TABLE ( ^plan ^relation -- ^rel )
   {: plan r:^ :}
   plan r RELATION-BINDINGS @ 0 VEC:AT r DISTINCT-OF ;

\ r's solutions as a derived table of its bindings' columns.
: SOLUTION-TABLE ( ^plan ^relation -- ^rel )
   {: plan r:^ :} plan NEW-SQL {: out:^ :} out s" (" +TEXT plan out r +SELECT out s" )" +TEXT out ;

\ A layer of r's bindings over the substitution.
: SOLUTION-LAYER ( ^plan ^relation -- ^layer )
   {: plan r:^ :}
   r RELATION-BINDINGS @ {: rs:^ :}
   plan AL rs VEC:COUNT BINDINGS-IN {: bs:^ :}
   rs VEC:COUNT 0 ?do rs i VEC:AT bs COPY-BINDING loop
   plan AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! plan PLAN-OUTER @ l LAYER-UNDER ! l ;

\ JOIN-WALK of the walk w at index at in items, which EACH-SEED? takes.
: JOIN-EACH ( ^plan ^VEC:vector<item> n n ^walk ^relation ^region -- ^region )
   {: plan items:^ at:n to:n w:^ r:^ held:^ :}
   true w WALK-EACH !
   \ NODE? reads the substitution the seed is not in yet.
   plan items at to w REST-SEED
   plan PLAN-GRAPH @ {: around:str :}
   plan NEXT-ALIAS w WALK-NAME !
   plan SQL-AL NEW-CTES w WALK-CTES !
   \ r's FROM holds the texts after the regions around the walk end.
   plan TEXTS {: was:^ :} plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan r UNSUBSTITUTE  r RELATION-BINDINGS @ VEC:COUNT 1 = {: alone:bool :}
   plan alone if plan r SEED-TABLE else plan r SOLUTION-TABLE then
   r RELATION-BINDINGS @ r held alone RETABLED {: next:^ :}
   plan r SOLUTION-LAYER {: l:^ :}
   plan PLAN-OUTER @ {: outer :}
   plan l NULLABLE:SOME PUSH-OUTER {: binders:n base:n :}
   \ A FILTER of the seed alone tests each solution's seed, read as its
   \ substitution, before its walk.
   plan r plan GROUP-FILTERS +EARLY-FILTERS  plan r SETTLE-WHERE
   items at VEC:AT ITEM-GRAPH @ plan PLAN-GRAPH !
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan PLAN-OWNER @ {: owner:n :}
   plan w STEPS  owner plan PLAN-OWNER !
   plan w PAIRS-CTE  plan w r SEEDS
   plan w WRITE-STEPS  plan w WALK-CTE
   plan PLAN-SCREENS @ screens VEC:RESIZE-N  owner plan PLAN-OWNER !
   plan w ANSWER {: t:^ cols:^ :}
   plan t cols SUBSTITUTED {: a:^ :}
   plan outer binders base POP-OUTER
   was plan PLAN-TEXTS !  around plan PLAN-GRAPH !
   plan a false cols 1 r 0 NULL-PTR l NULLABLE:SOME NULLABLE:NONE false false
   false false false false false -1 JOIN-LATERAL drop
   \ Behind OFFSET 0 a test reads each seed's walk as it comes, to its first
   \ match; else PostgreSQL may hash it once as if no seed changed it.
   plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan NEW-SQL {: t:^ :} t s" (" +TEXT plan t r +SELECT t s"  OFFSET 0)" +TEXT
   plan t r RELATION-BINDINGS @ r next true RETABLED  was plan PLAN-TEXTS ! ;

\ The walk's VALUES item where it is not folded yet, else NULL-PTR.
: SEED-ITEM ( ^VEC:vector<item> ^walk -- ^item )
   {: items:^ w:^ :}
   w WALK-VALUES @ {: node:n :}
   node 0= if NULL-PTR exit then
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-NODE @ node = x ITEM-FOLDED @ 0= and if x unloop exit then
   loop NULL-PTR ;

\ Whether r binds always each variable of cols it binds, one at least.
: KEYED? ( ^plan ^VEC:vector<binding> ^relation -- bool )
   {: plan cols:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   false cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR -1 > if
         plan bs var BINDS-ALWAYS? 0= if drop false unloop exit then
         drop true
      then
   loop ;

\ Whether a variable of cols that r does not bind is LIVE?.
: READ-NEW? ( ^plan ^VEC:vector<binding> ^relation -- bool )
   {: plan cols:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR 0< if plan var LIVE? if true unloop exit then then
   loop false ;

\ Whether a column of VALUES item x but the seed's is bound in r or LIVE?.
: VALUES-HELD? ( ^plan ^item ^relation n -- bool )
   {: plan x:^ r:^ seed:n :}
   x ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: xs:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT BINDING-VAR @ {: var:n :}
      var seed <> if
         bs var FIND-VAR -1 > plan var LIVE? or if true unloop exit then
      then
   loop false ;

\ Whether, walk item it and x, its VALUES item or NULL-PTR, folded, nothing
\ reads a variable of cols r lacks nor VALUES-HELD? holds; x stays folded so.
: UNREAD? ( ^plan ^item ^VEC:vector<binding> ^relation ^item n -- bool )
   {: plan it:^ cols:^ r:^ x:^ seed:n :}
   x NULL-PTR <> {: absorb:bool :}
   absorb if true x ITEM-FOLDED ! then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it NEEDED
   plan cols r READ-NEW?  absorb if plan x r seed VALUES-HELD? or then 0=
   work mark ARENA:CUT
   dup 0= absorb and if false x ITEM-FOLDED ! then ;

\ Whether r meets the walk's answer, of columns cols, on plain keys it binds
\ always, and nothing after the meet reads a column r lacks.
: KEYS-ONLY? ( ^plan ^VEC:vector<item> ^item ^walk ^VEC:vector<binding>
      ^relation -- bool )
   {: plan items:^ it:^ w:^ cols:^ r:^ :}
   plan cols OUTER-BINDS? if false exit then
   plan r RELATION-BINDINGS @ cols KEYS-PLAIN? 0= if false exit then
   plan cols r KEYED? 0= if false exit then
   plan w WALK-SEED @ FOUND-VAR {: seed:n :}
   plan it cols r items w SEED-ITEM seed UNREAD? ;

\ Whether TEST-ANSWER tests the walk's answer, of columns cols.
: TESTED? ( ^plan ^VEC:vector<item> ^item ^walk ^VEC:vector<binding>
      ^relation -- bool )
   {: plan items:^ it:^ w:^ cols:^ r:^ :}
   plan EXISTS-ONLY? 0= if false exit then
   w WALK-VALUES @ 0= plan TREE w WALK-SEED @ VARIABLE? and
   if false exit then
   plan items it w cols r KEYS-ONLY? ;

\ Tests the walk's answer t, of columns cols, in r's WHERE by the hashed IN.
: TEST-ANSWER ( ^plan ^rel ^VEC:vector<binding> ^relation -- )
   {: plan t:^ cols:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan NEXT-ALIAS {: alias:str :} plan alias cols ALIASED {: gs:^ :}
   plan NEW-SQL {: body:^ :}
   body s" (SELECT " +SQL plan body bs gs true +MEMBER-KEYS
   body s"  FROM " +SQL t body alias +AS-OF body s" )" +SQL
   plan bs gs body r +KEYS-IN  plan r plan bs cols SETTLED FORGET-ALL ;

\ Whether rest walk w of item it is spent: SET-ONLY?, r binds the seed's
\ variable alone, and nothing reads it once the item has folded, the far
\ end included.
: SPENT? ( ^plan ^item ^walk ^relation -- bool )
   {: plan it:^ w:^ r:^ :}
   plan SET-ONLY? 0= if false exit then
   w WALK-VAR @ {: var:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 1 <> if false exit then
   bs 0 VEC:AT BINDING-VAR @ var <> if false exit then
   plan w WALK-FAR @ var VAR-IS? if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it NEEDED  plan var LIVE? 0=
   work mark ARENA:CUT ;

\ bs, then the bindings of cols whose variables bs lacks, copied in al.
: MEET-SCOPE ( ^ALLOC:allocator ^VEC:vector<binding> ^VEC:vector<binding>
      -- ^VEC:vector<binding> )
   {: al:^ bs:^ cols:^ :}
   bs al bs VEC:COUNT cols VEC:COUNT + COPY-BINDINGS {: scope:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ FIND-VAR 0< if c scope COPY-BINDING then
   loop scope ;

\ Whether FILTER f reads a variable of cols that r does not bind.
: MEET-FILTER? ( ^plan n ^VEC:vector<binding> ^relation -- bool )
   {: plan f:n cols:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan plan TREE f NODE-A@
   [: dup cols swap FIND-VAR -1 > swap bs swap FIND-VAR 0< and ;] READS-ANY? ;

\ Whether SEMI-ANSWER tests r's rows by the walk's answer, of columns cols: the
\ solutions are a set and only the FILTERs it moves read the columns r lacks.
: SEMI? ( ^plan ^VEC:vector<item> ^item ^walk ^VEC:vector<binding>
      ^relation -- ^VEC:vector<bool> bool )
   {: plan items:^ it:^ w:^ cols:^ r:^ :}
   plan SET-ONLY? 0= if NULL-PTR false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: al:^ :}
   plan GROUP-FILTERS MATCH nullable
      none OF NULL-PTR INDEXES ENDOF
      some OF {: fs:^ :}
         al al NEW-TRANSIENT NEW-REL plan al CLAUSE-IN
         al r RELATION-BINDINGS @ cols MEET-SCOPE RELATION-IN {: s:^ :}
         plan plan AL s fs [: plan swap cols r MEET-FILTER? ;] EARLY-FLAGS
         {: early:^ :}
         early INDEXES fs VEC:COUNT 0 ?do
            early i VEC:AT @ if plan swap fs i VEC:AT @ +WORK-INDEX then
         loop
      ENDOF
   ;MATCH {: early:^ meet :}
   al [type] later ALLOC:NEW {: l:^ :}
   INDEXES l LATER-UNCOUNTED !  -1 l LATER-FENCE !  meet l LATER-EARLY !
   plan PLAN-LATER @ {: was :}  l NULLABLE:SOME plan PLAN-LATER !
   early plan items it w cols r KEYS-ONLY?
   was plan PLAN-LATER !  work mark ARENA:CUT ;

\ Tests r's rows by `EXISTS (SELECT 1 FROM t WHERE keys AND FILTERs)`, t the
\ walk's answer, of columns cols, bare so PostgreSQL may pull it up as a semi
\ join; marked a SubPlan, as nothing shows it surely does.
: SEMI-ANSWER ( ^plan ^rel ^VEC:vector<binding> ^relation ^VEC:vector<bool>
      n -- )
   {: plan t:^ cols:^ r:^ early:^ n:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan NEXT-ALIAS {: alias:str :} plan alias cols ALIASED {: gs:^ :}
   plan NEW-SQL {: from:^ :} t from alias +AS-OF
   plan NEW-CLAUSE {: where:^ :}
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: g:^ :}
      bs g BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if plan bs k VEC:AT g where +MEETS drop then
   loop
   plan from where plan AL bs gs MEET-SCOPE RELATION-OF {: s:^ :}
   plan GROUP-FILTERS MATCH nullable
      none OF ENDOF
      some OF {: fs:^ :} plan s fs early +FLAGGED-FILTERS ENDOF
   ;MATCH
   plan n plan PLAN-SCREENS @ VEC:COUNT where SUBPLAN-REACH FILL-OPEN
   plan PLAN-SCREENS @ n VEC:RESIZE-N
   plan NEW-SQL {: v:^ :}
   v s" EXISTS (SELECT 1 FROM " +SQL v from +REL plan v where +WHERE
   v s" )" +SQL v +SUBPLAN
   plan r RELATION-WHERE @ v true plan bs MARK-ALL +TESTED
   plan r SETTLE-WHERE  plan r plan bs cols SETTLED FORGET-ALL ;

\ Joins to r the walk at index at in items, of a run ending before index to;
\ a spent walk's answer replaces r's rows; a TESTED? or SEMI? one tests them.
: JOIN-WALK ( ^plan ^VEC:vector<item> n n ^relation ^region -- ^region )
   {: plan items:^ at:n to:n r:^ held:^ :}
   items at VEC:AT {: it:^ :}
   plan items at to it ITEM-NODE @ r NEW-WALK {: w:^ :}
   \ A meet records r's columns in r's WHERE, which outlasts held.
   w WALK-REST @ if
      plan ROW-FREE? 0= plan EXISTS-ONLY? and if
         \ A pending FILTER keeps the variables it reads from DROP-BEFORE, so
         \ one reading a REST-VAR? applies first.
         plan w WALK-SEED @ VAR {: seed:n :}
         plan r plan GROUP-FILTERS [: plan swap r seed READS-REST? ;]
         +EARLY-FILTERS-IF  plan r SETTLE-WHERE  plan it r DROP-BEFORE
         plan items at w r EACH-SEED? if
            plan items at to w r held JOIN-EACH exit
         then
      then
      plan r plan GROUP-FILTERS +EARLY-FILTERS  plan r SETTLE-WHERE
      plan it r DROP-BEFORE plan items at to w REST-SEED
      plan it w r SPENT? w WALK-SPENT !
   else plan r held KEEP-COLUMNS then
   \ The group's FILTERs compile in its graph, the walk in its item's.
   plan PLAN-GRAPH @ {: outer:str :} it ITEM-GRAPH @ plan PLAN-GRAPH !
   plan w items SHAREABLE? w WALK-SHARED !
   \ The statement's WITH holds a shared walk's CTEs, which a lateral scans
   \ whole for each row.
   w WALK-SHARED @ if true r RELATION-WHOLE! plan PLAN-CTES @
   else plan PLAN-HOME @ then w WALK-CTES !
   \ The WITH is written after the regions around the walk end.
   plan TEXTS {: was:^ :} plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   w WALK-REST @ if plan r SUBSELECT VEC:COUNT else NULL-PTR 0 then
   {: body:^ cols:n :}
   w WALK-SHARED @ if plan w body cols SHARE else NULLABLE:NONE then {: e :}
   e NULLABLE:SOME? 0= {: own:bool :}
   \ No outside test reaches the walk's CTEs: their records are cut.
   plan PLAN-OWNER @ {: owner:n :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   own if
      plan NEXT-ALIAS w WALK-NAME !
      plan w STEPS
      owner plan PLAN-OWNER !
      plan w PAIRS-CTE
   then
   w WALK-REST @ if plan w r held body e REST
   else NULL-PTR then {: next:^ :}
   own if
      plan w r SEEDS
      plan w WRITE-STEPS  plan w WALK-CTE
      plan PLAN-SCREENS @ screens VEC:RESIZE-N  owner plan PLAN-OWNER !
   then
   was plan PLAN-TEXTS !
   own w WALK-SHARED @ and if plan w KEEP-WALK then
   outer plan PLAN-GRAPH !
   plan PLAN-SCREENS @ VEC:COUNT {: answer:n :}
   plan w ANSWER {: t:^ cols:^ :}
   plan items it w cols r TESTED? if
      plan t cols r TEST-ANSWER  plan PLAN-SCREENS @ answer VEC:RESIZE-N
      next exit
   then
   plan t cols SUBSTITUTED {: a:^ :}
   w WALK-SPENT @ if
      \ r's FROM and columns outlive the walk's region.
      r RELATION-WHERE @ CLAUSE-AL @ cols COPY-SCOPE {: kept:^ :}
      plan PLAN-STATEMENT @ plan PLAN-TEXTS !
      plan a kept r next false RETABLED  was plan PLAN-TEXTS ! exit
   then
   plan items it w cols r SEMI? {: early:^ semi:bool :}
   semi if plan a cols r early answer SEMI-ANSWER next exit then
   plan a false cols 1 r 0 NULL-PTR JOIN-TABLE drop next ;

\ Joins the walk at index at in items to r, planned in a region of its own;
\ takes and answers the region holding r's columns, NULL-PTR for none.
: WALK-STEP ( ^plan ^VEC:vector<item> n n ^relation ^region -- ^region )
   {: plan items:^ at:n to:n r:^ held:^ :}
   plan AL {: al:^ :} plan PLAN-REGION @ {: enclosing :}
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR plan PLAN-AL ! rg NULLABLE:SOME plan PLAN-REGION !
   plan items at to r held JOIN-WALK
   al plan PLAN-AL ! enclosing plan PLAN-REGION !
   rg END-REGION ;

;package
