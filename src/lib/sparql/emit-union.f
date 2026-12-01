\ A source union's branches: who may read them in each branch, building
\ them and their UNION ALL.
\
\ A chain of UNIONs is one UNION ALL derived table of its groups that are not
\ statically empty, written again at each read: as a
\ CTE PostgreSQL plans it per read alike, or materialized loses its probes.
\
\ A triple read from several description sources is a
\ union of one branch per source.
\
\ A source union's branches are never kept: each use builds them from the
\ union's item under the FILTERs its group had when it started, one at a time,
\ or together in a region scoped to the step that reads them together: an
\ OPTIONAL joined branch by branch, a join by arms, or a grouped union's counts.
\ Its first pass folds its columns. A step after its fold may read its branches
\ only where it is its group's one joined item: the group is an OPTIONAL's, or
\ has no FILTER and is a walk's steps or, where the query groups and may group
\ per branch, its WHERE or a union, GRAPH or path member in the WHERE or in
\ nested groups the WHERE joins. There the fold joins the union's table empty,
\ and each step that reads the relation whole, not branch by branch, writes it
\ first; one that reads only the branches leaves it empty and unread. Elsewhere
\ its fold builds its branches again, to write its table or to join by arms.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sort.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-table.f

package SPARQL
private

\ The query's GROUP BY keys, 0 for none.
: KEY-LIST ( ^syntax n -- n )
   {: state query:n :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if 0 else state grouping NODE-A@ then ;

\ How many aggregate calls and GROUP BY keys the query has.
: PER-BRANCH ( ^plan n -- n )
   {: plan query:n :}
   plan TREE {: state :}
   state state query QUERY-AGGREGATES LIST-LENGTH
   state state query KEY-LIST LIST-LENGTH + ;

\ An EXISTS call ends the walk found; any other leaf walks on.
: EXISTS-LEAF ( bool ^syntax n -- bool n )
   {: found:bool state leaf:n :}
   state leaf NODE-K N-CALL = if
      state leaf EXISTS-CALL? if true 0 exit then
   then found state leaf OPERAND ;

\ Whether an expression of the list calls EXISTS.
: EXISTS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :}
      false state state each NODE-A@ [: EXISTS-LEAF ;] WALK
      if true exit then
      state each NODE-B@
   repeat drop false ;

\ Whether the query may group a union of n branches per branch, writing each
\ key and aggregate per branch.
: BY-BRANCHES? ( ^plan n n -- bool )
   {: plan query:n branches:n :}
   branches 2 < if false exit then
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   state query KEY-LIST {: keys:n :}
   state calls EXISTS-IN? state keys EXISTS-IN? or if false exit then
   plan query PER-BRANCH branches * MOST > 0= ;

\ Whether the query groups, by aggregates or GROUP BY.
: GROUPS? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES 0<> state query GROUP-BY-NODE 0<> or ;

\ Whether the query GROUPS? and may group a union of n branches per
\ branch.
: GROUPS-BRANCHES? ( ^plan n n -- bool )
   {: plan query:n k:n :}
   plan query GROUPS? 0= if false exit then
   plan query k BY-BRANCHES? ;

\ The query whose solutions level l compiles, else 0.
: LEVEL-QUERY ( ^level -- n )
   {: l:^ :}
   l LEVEL-KIND @ MATCH edge
      group OF 0 ENDOF
      minus OF 0 ENDOF
      exists OF 0 ENDOF
      steps OF 0 ENDOF
      select OF l LEVEL-NODE @ ENDOF
   ;MATCH ;

\ Whether level l is a query's, and it GROUPS-BRANCHES? of n.
: LEVEL-GROUPS? ( ^plan ^level n -- bool )
   {: plan l:^ k:n :}
   l LEVEL-QUERY {: query:n :}
   query 0= if false exit then
   plan query k GROUPS-BRANCHES? ;

\ The index of the level whose group made level k's items: below k
\ while a joined nested group's are its enclosing group's.
: ITEMS-LEVEL ( ^plan n -- n )
   {: plan k:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   k begin
      dup 0 > if
         dup ls swap VEC:AT LEVEL-ITEMS @
         over 1- ls swap VEC:AT LEVEL-ITEMS @ =
      else false then
   while 1- repeat ;

\ BRANCHES-READ? of the item of a group that is a part of level k's
\ group; bare when the item's group has no FILTER.
: PART-READ? ( ^plan n ^item bool -- bool )
   {: plan k:n it:^ bare:bool :}
   plan TREE {: state :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls k VEC:AT LEVEL-CELL @ {: cell:n :}
   state state cell NODE-A@ NODE-K {: kind:n :}
   kind N-OPTIONAL = if true exit then
   kind N-GROUP = bare 0= or if false exit then
   plan k ITEMS-LEVEL {: owner:n :}
   owner 0= if false exit then
   plan ls owner 1- VEC:AT plan it ORIGIN-COUNT LEVEL-GROUPS? ;

\ Whether a step after the union item's fold may read its branches; the
\ header says which.
: BRANCHES-READ? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: t:n :} ls t VEC:AT {: top:^ :}
   top LEVEL-ITEMS @ {: items:^ :}
   items VEC:COUNT 1 <> if false exit then
   items 0 VEC:AT ITEM-MODE @ 0<> t 0= or if false exit then
   top LEVEL-FILTERS @ VEC:COUNT 0= {: bare:bool :}
   ls t 1- VEC:AT {: b:^ :}
   b LEVEL-KIND @ MATCH edge
      group OF plan t 1- it bare PART-READ? ENDOF
      minus OF false ENDOF
      exists OF false ENDOF
      steps OF bare ENDOF
      select OF
         plan b LEVEL-NODE @ plan it ORIGIN-COUNT GROUPS-BRANCHES?
         bare and
      ENDOF
   ;MATCH ;

\ Branch b also reads the triple over the records from its row u: their
\ `rows` c, then their slots after the subject, met in b's bindings.
: +ROW-SLOTS ( ^plan n ^VEC:vector<n> ^relation -- )
   {: plan triple:n recs:^ b:^ :}
   b RELATION-WHERE @ {: where:^ :}
   plan plan recs 0 VEC:AT @ SOURCE@ where +ROWS-OK
   plan WORK-AL 2 BINDINGS-IN {: occs:^ :}
   plan triple recs s" u" occs where 1 SLOTS-SQL
   plan b RELATION-BINDINGS @ occs where false MEET-ALL ;

\ The records of the item's live choices, in the work arena; a description
\ source's records are contiguous, so each is one run.
: LIVE-RECORDS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: recs:^ :}
   recs it LIVE-COUNT VEC:RESERVE
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if c CHOICE-SOURCE @ recs VEC:PUSH ! then
   loop recs ;

: ROWS< ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
   plan y SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @ STR:< ;

\ Whether record x comes before y by `rows` F, then ascending.
: RECORD< ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x y ROWS< plan y x ROWS< 0= x y < and or ;

\ The item's live records by their `rows` F, then ascending, in the work
\ arena; a folded item's Fs differ, so each F is one run.
: ROW-RECORDS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :}
   plan it LIVE-RECORDS {: recs:^ :}
   recs 0 VEC:AT recs VEC:COUNT [: plan -rot RECORD< ;] SORT:SORT! recs ;

\ The end of the run of recs from k read from one description source.
: RUN-STOP ( ^plan ^VEC:vector<n> n -- n )
   {: plan recs:^ k:n :}
   plan recs k VEC:AT @ SOURCE@ SOURCE-ORIGIN @ {: o:^ :}
   recs VEC:COUNT k 1+ ?do
      plan recs i VEC:AT @ SOURCE@ SOURCE-ORIGIN @ o <> if i unloop exit then
   loop recs VEC:COUNT ;

\ Records from..to of recs, in the work arena.
: RUN-COPY ( ^plan ^VEC:vector<n> n n -- ^VEC:vector<n> )
   {: plan recs:^ from:n to:n :}
   plan WORK-AL to from - [type] n VEC:NEW {: run:^ :}
   to from ?do recs i VEC:AT @ run i from - VEC:AT ! loop run ;

\ Branch b, whose first record is src, reads each rows union folded into the
\ item from its one run of src's F, which pruning leaves, in its rs entry.
: +JOINED ( ^plan ^item ^VEC:vector<^VEC:vector<n>> ^source ^relation -- )
   {: plan it:^ rs:^ src:^ b:^ :}
   src SOURCE-ORIGIN @ ORIGIN-ROWS @ {: f:str :}
   0 it ITEM-JOINED @ begin dup NULL-PTR <> while
      {: j:n x:^ :}
      rs j VEC:AT @ {: recs:^ :}
      0 recs VEC:COUNT
      [: plan recs rot VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
         f STR:< ;]
      SORT:PARTITION-POINT {: k:n :}
      plan x ITEM-NODE @ plan recs k plan recs k RUN-STOP RUN-COPY b +ROW-SLOTS
      j 1+ x ITEM-JOINED @
   repeat 2drop ;

\ Branch b over recs k..stop, of a rows union where rows holds, under the
\ FILTERs of its item's group, with room for `more` bindings and rs's.
: RUN-BRANCH
   ( n n ^plan ^item ^VEC:vector<n> ^VEC:vector<^VEC:vector<n>> ^relation bool
     n bool -- )
   {: k:n stop:n plan it:^ recs:^ rs:^ b:^ rows:bool more:n bare:bool :}
   plan PLAN-COLLECTED @ {: outer:^ :}
   it ITEM-COLLECTED @ plan PLAN-COLLECTED !
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan recs k stop RUN-COPY {: run:^ :}
   plan it ITEM-NODE @ run b rows more bare SOURCE-BRANCH
   plan it rs plan run 0 VEC:AT @ SOURCE@ b +JOINED
   work mark ARENA:CUT
   outer plan PLAN-COLLECTED ! ;

\ The row records of each rows union folded into the item, in the work
\ arena, and the bindings a branch has room for beyond its own.
: JOINED-RECORDS ( ^plan ^item -- ^VEC:vector<^VEC:vector<n>> n )
   {: plan it:^ :}
   plan WORK-AL 0 [type] ^VEC:vector<n> VEC:NEW {: rs:^ :}
   0 it ITEM-JOINED @ begin dup NULL-PTR <> while
      {: x:^ :} plan x ITEM-NODE @ 1 OCCURRENCES +
      plan x ROW-RECORDS rs VEC:PUSH !
      x ITEM-JOINED @
   repeat drop {: more:n :} rs more ;

\ The item's branches in tx.
: BRANCHES ( ^plan ^item ^texts -- ^VEC:vector<relation> )
   {: plan it:^ tx:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it JOINED-RECORDS {: rs:^ more:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   tx TEXTS-AL @ 0 [type] relation VEC:NEW {: branches:^ :}
   branches plan it ORIGIN-COUNT VEC:RESERVE
   plan tx [:
      0 begin dup recs VEC:COUNT < while
         dup plan recs rot RUN-STOP tuck
         plan it recs rs branches VEC:PUSH false more false RUN-BRANCH
      repeat drop ;] IN-TEXTS
   work mark ARENA:CUT branches ;

\ Runs q with the plan's allocator and texts on a relation build makes with
\ those of a region of its own, ended after q; answers q's answer. Regions nest.
: ONCE ( ^plan [ ^relation -- ] [ ^relation -- bool ] -- bool )
   {: plan build q :}
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   ts TEXTS-AL @ [type] relation ALLOC:NEW {: b:^ :}
   plan ts [: b build execute ;] IN-TEXTS
   b q execute
   rg END-REGION ;

\ Runs q on each branch, bindings alone if bare, of a rows union where rows
\ holds, and its first record's index, one alive at a time, till q answers true.
: ANY-BRANCH ( ^plan ^item bool bool [ n ^relation -- bool ] -- bool )
   {: plan it:^ rows:bool bare:bool q :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it JOINED-RECORDS {: rs:^ more:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   false 0 begin over 0= over recs VEC:COUNT < and while
      nip {: k:n :} plan recs k RUN-STOP {: stop:n :}
      plan [: >r k stop plan it recs rs r> rows more bare RUN-BRANCH ;]
      [: k swap q execute ;] ONCE stop
   repeat drop
   work mark ARENA:CUT ;

\ Appends branch b, at record k, of the union of columns cols to out, its
\ WHERE a column ok where ok holds; ch holds the NULL chain.
: +UNION-BRANCH ( n ^relation ^plan ^rel ^VEC:vector<binding> bool
      ^^chain -- )
   {: k:n b:^ plan out:^ cols:^ ok:bool ch:^ :}
   k 0<> if out s"  UNION ALL " +TEXT then
   plan out b cols s" " ok ch @ +BRANCH ch ! ;

\ Appends `(`, the item's branches by one ANY-BRANCH pass as the union of
\ columns cols, and `)`; where ok holds, of a rows union, WHERE column ok.
: +UNION-OF ( ^plan ^rel ^item ^VEC:vector<binding> bool -- )
   {: plan out:^ it:^ cols:^ ok:bool :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 1 [type] ^chain VEC:NEW 0 VEC:AT {: ch:^ :}
   NULL-PTR ch !
   out s" (" +TEXT
   plan it ok false [: plan out cols ok ch +UNION-BRANCH false ;]
   ANY-BRANCH drop
   out s" )" +TEXT
   work mark ARENA:CUT ;

\ Writes the union's table t unless it is NULL-PTR or written: of source
\ union item u by +UNION-OF where u is one, else of the branches.
: WRITE-UNION ( ^plan ^rel ^VEC:vector<relation> ^item -- )
   {: plan t:^ branches:^ u:^ :}
   t NULL-PTR = if exit then
   t EMPTY? 0= if exit then
   u NULL-PTR <> if
      plan t u u ITEM-UNION-COLUMNS @ false +UNION-OF exit
   then
   plan t branches plan branches COLUMNS false +UNION-TEXT ;

\ Writes the union tables r reads whole, its branches' before its own,
\ which reads them.
: WRITE-WHOLE ( ^plan ^relation -- )
   {: plan r:^ :}
   r RELATION-BRANCHES @ {: bs:^ :}
   r RELATION-UNION-ITEM @ {: u:^ :}
   u NULL-PTR = bs NULL-PTR <> and if
      bs VEC:COUNT 0 ?do plan bs i VEC:AT RECURSE loop
   then plan r RELATION-UNION-TABLE @ bs u WRITE-UNION ;

\ The branches of source union item u, built into tx, where u is one,
\ else the branches bs; u's branches are read, so it is no rows union.
: BRANCHES-OF ( ^plan ^VEC:vector<relation> ^item ^texts
      -- ^VEC:vector<relation> )
   {: plan bs:^ u:^ tx:^ :}
   u NULL-PTR = if bs exit then
   plan u tx BRANCHES ;

\ Runs q on each branch of u by one ANY-BRANCH pass, read so no rows union,
\ else of bs, until q answers true; q's number is 0 for the first branch.
: ANY-OF ( ^plan ^VEC:vector<relation> ^item [ n ^relation -- bool ]
      -- bool )
   {: plan bs:^ u:^ q :}
   u NULL-PTR <> if plan u false false q ANY-BRANCH exit then
   bs LEN 0 ?do
      i bs i VEC:AT q execute if true unloop exit then
   loop false ;

\ Joins a union item: empty where BRANCHES-READ?, else the union of its
\ branches; the group tests a rows union's ok column.
: UNION-SQL ( ^plan ^item bool ^relation -- )
   {: plan it:^ rows:bool group:^ :}
   group RELATION-FROM @ s"  CROSS JOIN " +SEP
   it ITEM-UNION-COLUMNS @ {: cols:^ :}
   plan it BRANCHES-READ? if
      plan NEW-SQL {: t:^ :}
      t group RELATION-UNION-TABLE !
      plan t cols group JOIN-TABLE drop exit
   then
   plan NEW-SQL {: t:^ :} plan t it cols rows +UNION-OF
   plan t cols group JOIN-TABLE {: alias:str :}
   rows 0= if exit then
   plan NEW-SQL {: ok:^ :}
   ok alias +SQL ok s" .ok" +SQL plan group RELATION-WHERE @ ok +NAMED ;

;package
