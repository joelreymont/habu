\ A source union's branches: who may read them in each branch, building
\ them and their UNION ALL.
\
\ A chain of UNIONs is one UNION ALL derived table of its groups that are not
\ statically empty, written again at each read: as a
\ CTE PostgreSQL plans it per read alike, or materialized loses its probes.
\
\ A triple read from several description sources is a union of one branch
\ per source. Where that union is no rows union, a run of two or more of
\ them over one FROM text that meet the rest of the query alike is one read
\ of it: the conditions they share once, then, where each has conditions of
\ its own, the OR of those, each written once, so PostgreSQL may probe an
\ index per source, then a LATERAL VALUES row per source of its own
\ conditions and its columns. A column the run meets the query by is
\ written once, outside the rows, so a join on it keeps its index probe.
\ Sources of one `rows` F under other `where` or `scope` tests share that
\ FROM text too. One joins a run of another table only where it writes the
\ subqueries the run shares and no other: a shared one PostgreSQL runs once
\ and may skip the run by; one in the rows it plans per row and OR arm.
\ Branches meet alike where each variable another item of the group or of a
\ group enclosing it binds, the sub-SELECT around them projects, or a walk
\ starts at where its steps' union column for it is native, is bound in all
\ of them to one text in one shape with no spread, always in all or in none,
\ or to a constant in each.
\
\ A source union's branches are never kept: each use builds them from the
\ union's item under the FILTERs its group had when it started and the VALUES
\ joined around that group, one at a time, or together in a region scoped to the step
\ that reads them together: an OPTIONAL joined branch by branch, a join by
\ arms, a grouped union's counts, or a union whose runs fuse, built a branch at
\ a time in two passes. Its first pass folds its columns. A step after its fold
\ may read its branches only where it is its group's one joined item: the
\ group is an OPTIONAL's, or has no FILTER and is a walk's pairs, a group of a
\ UNION or GRAPH that may join by arms, or, where the query groups and may
\ group per branch, its WHERE or a union, GRAPH or path member in the WHERE or
\ in nested groups the WHERE joins. There the fold leaves the union's table
\ unjoined, and each step that reads the relation whole, not branch by branch,
\ joins it first; one that reads only the branches never builds it. Elsewhere
\ its fold builds its branches again, to write its table or to join by arms.

require src/lib/sparql/store.f
require src/lib/sparql/parse.f
require src/lib/sparql/syntax.f
require src/lib/sparql/pattern.f
require src/lib/vector.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sort.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-reads.f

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

\ Whether an expression of the list calls EXISTS.
: EXISTS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :}
      false state state each NODE-A@ [: EXISTS-LEAF ;] WALK
      if true exit then
      state each NODE-B@
   repeat drop false ;

\ Whether an aggregate or GROUP BY key of the query calls EXISTS.
: CALLS-EXISTS? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state state query QUERY-AGGREGATES EXISTS-IN?
   state state query KEY-LIST EXISTS-IN? or ;

\ Whether the query may group a union of n branches per branch, writing each
\ key and aggregate per branch.
: BY-BRANCHES? ( ^plan n n -- bool )
   {: plan query:n branches:n :}
   branches 2 < if false exit then
   plan query CALLS-EXISTS? if false exit then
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

\ Whether level l is a query's, and it GROUPS-BRANCHES? of n.
: LEVEL-GROUPS? ( ^plan ^level n -- bool )
   {: plan l:^ k:n :}
   l LEVEL-QUERY {: query:n :}
   query 0= if false exit then
   plan query k GROUPS-BRANCHES? ;

\ Node n's naming key: a variable's number, past those a generated blank's
\ serial; 0 for any other node, a labelled blank included.
: NAMING-KEY ( ^plan n -- n )
   {: plan node:n :}
   plan TREE {: state :}
   state node VARIABLE? 0= if 0 exit then
   state node NODE-NAME drop {: name:n :}
   name 0 > if name exit then
   name 0< if state VAR-COUNT name - else 0 then ;

\ Whether a node at or below node top, outside EXISTS call skip (0 for none),
\ names variable node var, by name, so it holds before the plan registers them.
: HOLDS-VAR? ( ^plan n n n -- bool )
   {: plan top:n skip:n var:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      node skip = if false exit then
      state node var ONE-NAME? if true exit then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan one skip var RECURSE if true exit then
      plan two skip var RECURSE if true exit then
      plan three skip var RECURSE if true exit then
      next
   repeat drop false ;

\ Adds delta to the count of each naming key met in HOLDS-VAR?'s walk from
\ top; a key past the counts, named after they were made, is skipped.
: +NAME-COUNTS ( ^plan ^VEC:vector<u32> n n -- )
   {: plan counts:^ top:n delta:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :} plan node NAMING-KEY {: k:n :}
      k 0<> k counts VEC:COUNT < and
      if counts k VEC:AT {: c:^ :} c @ delta + >U32 c ! then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan counts one delta RECURSE
      plan counts two delta RECURSE
      plan counts three delta RECURSE next
   repeat drop ;

\ The plan's key counts, made and counted at the first call; query counts each
\ naming but the trailing VALUES', which joins outside every group.
: QUERY-COUNTS ( ^plan -- ^key-counts )
   {: plan :}
   plan PLAN-COUNTS @ MATCH nullable none OF ENDOF some OF exit ENDOF ;MATCH
   plan TREE {: state :}
   state VAR-COUNT state SYNTAX-SERIAL @ + 1+ {: keys:n :}
   plan SYNTAX-AL {: al:^ :}
   al [type] key-counts ALLOC:NEW {: c:^ :}
   al keys [type] u32 VEC:NEW-N {: query:^ :}  query c KEY-COUNTS-QUERY !
   al keys [type] u32 VEC:NEW-N c KEY-COUNTS-MEMBERS !
   plan PLAN-EXISTS @ if
      state state SYNTAX-ROOT @ NODE-PARTS drop {: one:n two:n three:n :}
      plan query one 1 +NAME-COUNTS
      plan query two 1 +NAME-COUNTS
      plan query three 1 +NAME-COUNTS
   then
   c NULLABLE:SOME plan PLAN-COUNTS !  c ;

\ Whether a member of the group other than a FILTER names variable node
\ var.
: MEMBER-HOLDS? ( ^plan n n -- bool )
   {: plan group:n var:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K N-FILTER <> if
         plan node 0 var HOLDS-VAR? if true exit then
      then state list NODE-B@
   repeat drop false ;

\ Adds delta to counts for the namings of each member of the group but its
\ FILTERs.
: +MEMBER-COUNTS ( ^plan ^VEC:vector<u32> n n -- )
   {: plan counts:^ group:n delta:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K N-FILTER <> if plan counts node delta +NAME-COUNTS then
      state list NODE-B@
   repeat drop ;

\ Whether a member names var where MEMBERS-HOLD? needs one, var in EXISTS call
\ e or 0; members counts the members' namings, query those outside e.
: NAME-HELD? ( ^plan ^VEC:vector<u32> ^VEC:vector<u32> n n n -- bool )
   {: plan members:^ query:^ group:n var:n e:n :}
   plan var NAMING-KEY {: k:n :}
   k 0= k members VEC:COUNT >= or if
      e 0= if true else plan plan TREE SYNTAX-ROOT @ e var HOLDS-VAR? then
      if plan group var MEMBER-HOLDS? else true then exit
   then
   e 0<> if query k VEC:AT @ 0= if true exit then then
   members k VEC:AT @ 0<> ;

\ Whether a non-FILTER member of the group names each variable at or below
\ top but one only its outermost EXISTS names; top is in EXISTS call ex, or 0.
: MEMBERS-HOLD? ( ^plan ^VEC:vector<u32> ^VEC:vector<u32> n n n -- bool )
   {: plan members:^ query:^ group:n top:n ex:n :}
   plan TREE {: state :}
   ex top true begin over 0<> over and while
      drop {: e:n node:n :}
      state node VARIABLE?
      if plan members query group node e NAME-HELD? else true then
      {: ok:bool :}
      ok e 0= and state node EXISTS-CALL? and if node else e then {: inner:n :}
      inner e <> if plan query inner -1 +NAME-COUNTS then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      ok if plan members query group one inner RECURSE else false then
      dup if drop plan members query group two inner RECURSE then
      dup if drop plan members query group three inner RECURSE then
      {: held:bool :} inner next held
   repeat nip {: e:n held:bool :}
   e ex <> if plan query e 1 +NAME-COUNTS then held ;

\ Whether the member joins an arm as SPARQL joins its group: a triple, a BIND,
\ or a FILTER whose every variable a non-FILTER member or only its EXISTS names.
: EXACT-MEMBER? ( ^plan ^VEC:vector<u32> ^VEC:vector<u32> n n -- bool )
   {: plan members:^ query:^ group:n node:n :}
   plan TREE node NODE-K {: k:n :}
   k N-FILTER = if
      plan members query group plan TREE node NODE-A@ 0 MEMBERS-HOLD? exit
   then
   k N-TRIPLE = k N-OBJECTS = or k N-COLLECTION = or k N-BIND = or ;

\ Whether each member of the group is an EXACT-MEMBER? or a GRAPH whose
\ group is one in turn; the group's FILTERs are checked before its GRAPH groups.
: EXACT-MEMBERS? ( ^plan n -- bool )
   {: plan group:n :}
   plan TREE {: state :}
   plan QUERY-COUNTS {: c:^ :}
   c KEY-COUNTS-MEMBERS @ {: members:^ :}  c KEY-COUNTS-QUERY @ {: query:^ :}
   state group HOLDS-FILTER? {: filtered:bool :}
   filtered if plan members group 1 +MEMBER-COUNTS then
   true state group NODE-A@ begin 2dup 0<> and while
      nip {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K N-FILTER =
      if plan members query group node EXACT-MEMBER? else true then
      state list NODE-B@
   repeat drop {: exact:bool :}
   filtered if plan members group -1 +MEMBER-COUNTS then
   exact 0= if false exit then
   true state group NODE-A@ begin 2dup 0<> and while
      nip {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K {: k:n :}
      k N-GRAPH = if plan state node NODE-B@ RECURSE else
         k N-FILTER =
         if true else plan members query group node EXACT-MEMBER? then
      then
      state list NODE-B@
   repeat drop ;

\ How many branches b has: its source union item's sources where it has one,
\ else its kept branches.
: BRANCH-COUNT ( ^plan ^branches -- n )
   {: plan b:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF VEC:COUNT ENDOF
      item OF {: u:^ :} plan u ORIGIN-COUNT ENDOF
   ;MATCH ;

\ Whether a relation of bs binds var.
: BOUND-IN? ( ^VEC:vector<relation> n -- bool )
   {: bs:^ var:n :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-BINDINGS @ var FIND-VAR -1 >
      if true unloop exit then
   loop false ;

\ Whether a branch of b binds var: of a source union item, a column of its
\ union's columns, else of the kept branches' bindings.
: MADE? ( ^branches n -- bool )
   {: b:^ var:n :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF var BOUND-IN? ENDOF
      item OF ITEM-UNION-COLUMNS @ var FIND-COLUMN -1 > ENDOF
   ;MATCH ;

\ The branches of its union r is, two or more with constants added: no
\ condition, and each binding no branch makes is known; else none.
: CARRIES? ( ^plan ^relation -- nullable<branches> )
   {: plan r:^ :}
   r RELATION-BRANCHES @ MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan b BRANCH-COUNT 2 < if NULLABLE:NONE exit then
   r RELATION-WHERE @ CLAUSE-EMPTY? 0= if NULLABLE:NONE exit then
   r RELATION-BINDINGS @ {: own:^ :}
   own VEC:COUNT 0 ?do
      own i VEC:AT {: c:^ :}
      b c BINDING-VAR @ MADE? 0= c BINDING-SHAPE @ KNOWN <> and
      if NULLABLE:NONE unloop exit then
   loop b NULLABLE:SOME ;

\ How many leaves FLAT lists for b's kept branches, or BRANCH-COUNT's for a
\ source union's, whose branches carry none.
: FLAT-COUNT ( ^plan ^branches -- n )
   {: plan b:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF ENDOF
      item OF {: u:^ :} plan u ORIGIN-COUNT exit ENDOF
   ;MATCH {: given:^ :}
   0 given VEC:COUNT 0 ?do
      plan given i VEC:AT CARRIES? MATCH nullable
         none OF 1 ENDOF
         some OF plan swap BRANCH-COUNT ENDOF
      ;MATCH +
   loop ;

\ How many branches a union of b groups per branch, 0 for none; a lone
\ branch, with none to group apart from, counts the branches it carries.
: UNION-COUNT ( ^plan nullable<branches> -- n )
   {: plan nb:nullable<branches> :}
   nb MATCH nullable
      none OF 0 ENDOF
      some OF {: b:^ :}
         plan b BRANCH-COUNT dup 1 = if drop plan b FLAT-COUNT then
      ENDOF
   ;MATCH ;

\ UNION-COUNT of the union item's branches, a source union's sources.
: ITEM-COUNT ( ^plan ^item -- n )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-UNION KIND-EQ if plan it ORIGIN-COUNT exit then
   plan it ITEM-BRANCHES @ UNION-COUNT ;

\ BRANCHES-READ? of the item of a group that is a part of level k's
\ group; bare when the item's group has no FILTER.
: PART-READ? ( ^plan n ^item bool -- bool )
   {: plan k:n it:^ bare:bool :}
   plan TREE {: state :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls k VEC:AT {: l:^ :}
   state state l LEVEL-CELL @ NODE-A@ NODE-K {: kind:n :}
   kind N-OPTIONAL = if true exit then
   kind N-GROUP = bare 0= or if false exit then
   l LEVEL-ARMS @ if true exit then
   ls k ITEMS-LEVEL {: owner:n :}
   owner 0= if false exit then
   plan ls owner 1- VEC:AT plan it ITEM-COUNT LEVEL-GROUPS? ;

\ Whether a step after the union item's fold may read its branches; the
\ header says which.
: BRANCHES-READ? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: t:n :} ls t VEC:AT {: top:^ :}
   top LEVEL-ITEMS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: items:^ :}
   items VEC:COUNT 1 <> if false exit then
   items 0 VEC:AT JOINED-ITEM? 0= t 0= or if false exit then
   top LEVEL-FILTERS @ LEN 0= {: bare:bool :}
   ls t 1- VEC:AT {: b:^ :}
   b LEVEL-KIND @ MATCH edge
      group OF plan t 1- it bare PART-READ? ENDOF
      minus OF false ENDOF
      exists OF false ENDOF
      semi OF false ENDOF
      steps OF bare b LEVEL-WALK @ NULLABLE:SOME? and ENDOF
      select OF
         plan b LEVEL-NODE @ plan it ITEM-COUNT GROUPS-BRANCHES?
         bare and
      ENDOF
   ;MATCH ;

\ A branch of bindings bs and where also reads triple item x over the
\ records from its row u: `rows` c and IN lists matched, then their slots
\ after the subject, met in bs.
: +ROW-SLOTS ( ^plan ^item ^VEC:vector<n> ^VEC:vector<binding>
      nullable<clause> -- )
   {: plan x:^ recs:^ bs:^ where:nullable<clause> :}
   plan recs 0 VEC:AT @ SOURCE@ {: src:^ :}
   plan src plan src SOURCE-ORIGIN @ ROWS-TEST where false +ROWS-OK
   plan x recs READER-OF {: rd:^ :}
   plan rd s" u" NULL-PTR where +SLOT-IN
   plan WORK-AL 2 BINDINGS-IN {: occs:^ :}
   plan rd s" u" NULL-PTR occs where 1 SLOTS-SQL
   plan rd s" u" NULL-PTR where 1 +LIMITS
   plan bs occs where false MEET-ALL ;

\ The records of the item's live choices, in the work arena; a description
\ source's records are contiguous, so each is one run.
: LIVE-RECORDS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: recs:^ :}
   recs it LIVE-COUNT VEC:RESERVE-N
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if c CHOICE-SOURCE @ recs VEC:PUSH ! then
   loop recs ;

: ROWS< ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
   plan y SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @ STR:< ;

: FROM< ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @
   plan y SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @ STR:< ;

\ Whether record x comes before y by `rows` F, then `from`, then ascending;
\ one origin's records share both texts, so they are not compared.
: RECORD< ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x SOURCE@ SOURCE-ORIGIN @ plan y SOURCE@ SOURCE-ORIGIN @ =
   if x y < exit then
   plan x y ROWS< if true exit then
   plan y x ROWS< if false exit then
   plan x y FROM< if true exit then
   plan y x FROM< if false exit then
   x y < ;

\ recs sorted in place by their `rows` F, then `from`, then ascending.
: BY-ROWS ( ^plan ^VEC:vector<n> -- ^VEC:vector<n> )
   {: plan recs:^ :}
   recs 0 VEC:AT recs VEC:COUNT [: plan -rot RECORD< ;] SORT:SORT! recs ;

\ The item's live records by BY-ROWS, in the work arena; a folded item's
\ Fs differ, so each F is one run.
: ROW-RECORDS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :} plan plan it LIVE-RECORDS BY-ROWS ;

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
   plan WORK-AL to from - [type] n VEC:NEW-N {: run:^ :}
   to from ?do recs i VEC:AT @ run i from - VEC:AT ! loop run ;

\ Branch b, whose first record is src, reads each rows union folded into the
\ item from its one run of src's F, which pruning leaves, in its rs entry.
: +JOINED ( ^plan ^item ^VEC:vector<^VEC:vector<n>> ^source
      ^VEC:vector<binding> nullable<clause> -- )
   {: plan it:^ rs:^ src:^ bs:^ where:nullable<clause> :}
   src SOURCE-ORIGIN @ ORIGIN-ROWS @ {: f:str :}
   0 it ITEM-JOINED @ begin dup MATCH nullable
      none OF false ENDOF
      some OF nip {: j:n x:^ :}
         rs j VEC:AT @ {: recs:^ :}
         0 recs VEC:COUNT
         [: plan recs rot VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
            f STR:< ;]
         SORT:PARTITION-POINT {: k:n :}
         plan x plan recs k plan recs k RUN-STOP RUN-COPY bs where +ROW-SLOTS
         j 1+ x ITEM-JOINED @ true
      ENDOF
   ;MATCH while repeat 2drop ;

\ Branch b over recs k..stop, of a rows union with `rows` c where rows
\ holds, under the FILTERs of its item's group, room for `more` and rs's.
: RUN-BRANCH
   ( n n ^plan ^item ^VEC:vector<n> ^VEC:vector<^VEC:vector<n>> ^relation bool
     ^rel n -- )
   {: k:n stop:n plan it:^ recs:^ rs:^ b:^ rows:bool c:^ more:n :}
   plan PLAN-COLLECTED @ {: outer :}
   it ITEM-COLLECTED @ plan PLAN-COLLECTED !
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan recs k stop RUN-COPY {: run:^ :}
   plan it ITEM-NODE @ it run b rows c more SOURCE-BRANCH
   plan it rs plan run 0 VEC:AT @ SOURCE@
   b RELATION-BINDINGS @ b RELATION-WHERE @ NULLABLE:SOME +JOINED
   work mark ARENA:CUT
   outer plan PLAN-COLLECTED ! ;

\ The bindings alone of the branch over recs k..stop of a rows union, under
\ the FILTERs of its item's group, room for `more` and rs's.
: RUN-BINDINGS ( n n ^plan ^item ^VEC:vector<n> ^VEC:vector<^VEC:vector<n>> n
      -- ^VEC:vector<binding> )
   {: k:n stop:n plan it:^ recs:^ rs:^ more:n :}
   plan PLAN-COLLECTED @ {: outer :}
   it ITEM-COLLECTED @ plan PLAN-COLLECTED !
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan recs k stop RUN-COPY {: run:^ :}
   plan it ITEM-NODE @ it run more SOURCE-BINDINGS {: bs:^ :}
   plan it rs plan run 0 VEC:AT @ SOURCE@ bs NULLABLE:NONE +JOINED
   work mark ARENA:CUT
   outer plan PLAN-COLLECTED ! bs ;

\ The row records of each rows union folded into the item, in the work
\ arena, and the bindings a branch has room for beyond its own.
: JOINED-RECORDS ( ^plan ^item -- ^VEC:vector<^VEC:vector<n>> n )
   {: plan it:^ :}
   plan WORK-AL 0 [type] ^VEC:vector<n> VEC:NEW {: rs:^ :}
   0 it ITEM-JOINED @ begin dup MATCH nullable
      none OF false ENDOF
      some OF nip {: x:^ :}
         3 1 do x i PART-CLASS PART-VAR = if 1+ then loop
         plan x ROW-RECORDS rs VEC:PUSH !
         x ITEM-JOINED @ true
      ENDOF
   ;MATCH while repeat drop {: more:n :} rs more ;

\ The origin of record k of recs.
: RECORD-ORIGIN ( ^plan ^VEC:vector<n> n -- ^origin )
   {: plan recs:^ k:n :} plan recs k VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ;

\ Whether rows, records sorted by their `rows` F or NULL-PTR for none, holds
\ a record that gives record k of recs's F under another `from`.
: ROWS-SHARED? ( ^plan ^VEC:vector<n> n ^VEC:vector<n> -- bool )
   {: plan recs:^ k:n rows:^ :}
   rows NULL-PTR = if false exit then
   plan recs k RECORD-ORIGIN {: o:^ :}
   o ORIGIN-ROWS @ {: f:str :} o ORIGIN-FROM @ {: g:str :}
   f STR:LEN 0= if false exit then
   0 rows VEC:COUNT
   [: plan rows rot RECORD-ORIGIN ORIGIN-ROWS @ f STR:< ;]
   SORT:PARTITION-POINT {: lo:n :}
   lo rows VEC:COUNT
   [: plan rows rot RECORD-ORIGIN ORIGIN-ROWS @ f swap STR:< 0= ;]
   SORT:PARTITION-POINT {: hi:n :}
   \ By F, then `from`: another `from`'s records lie at an end of F's.
   plan rows lo RECORD-ORIGIN ORIGIN-FROM @ g ONE-SQL? 0=
   plan rows hi 1- RECORD-ORIGIN ORIGIN-FROM @ g ONE-SQL? 0= or ;

\ The `rows` c of the run at record k by ROWS-TEST, or c where its text
\ is w, c's.
: RUN-TEST ( ^plan ^VEC:vector<n> n str ^rel -- str ^rel )
   {: plan recs:^ k:n w:str c:^ :}
   plan recs k RECORD-ORIGIN {: o:^ :}
   o ORIGIN-WHERE @ {: v:str :}
   v w STR:= if w c exit then
   v plan o ROWS-TEST ;

\ Pushes to bs the branch of each run of recs, with room for `more` and rs's,
\ by ROWS-SHARED? of rows; runs with one `rows` c text share one c.
: +RUN-BRANCHES ( ^plan ^item ^VEC:vector<n> ^VEC:vector<^VEC:vector<n>>
      ^VEC:vector<n> ^VEC:vector<relation> n -- )
   {: plan it:^ recs:^ rs:^ rows:^ bs:^ more:n :}
   s" " NULL-PTR 0 begin dup recs VEC:COUNT < while
      {: w:str c:^ k:n :}
      plan recs k RUN-STOP {: stop:n :}
      plan recs k rows ROWS-SHARED? {: on:bool :}
      on if plan recs k w c RUN-TEST else w c then {: v:str d:^ :}
      k stop plan it recs rs bs VEC:PUSH on
      on if d else NULL-PTR then more RUN-BRANCH
      v d stop
   repeat 2drop drop ;

\ The item's branches in tx; a run whose `rows` F ROWS-SHARED? holds over
\ rows, NULL-PTR for none, reads F, so a scan of F may count it with others.
: BRANCHES ( ^plan ^item ^texts ^VEC:vector<n> -- ^VEC:vector<relation> )
   {: plan it:^ tx:^ rows:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it JOINED-RECORDS {: rs:^ more:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   tx TEXTS-AL @ 0 [type] relation VEC:NEW {: branches:^ :}
   branches plan it ORIGIN-COUNT VEC:RESERVE-N
   plan tx [: plan it recs rs rows branches more +RUN-BRANCHES ;] IN-TEXTS
   work mark ARENA:CUT branches ;

\ Runs q with the plan's allocator and texts on a relation build makes with
\ those of a region of its own, ended after q; answers q's answer. Regions nest.
: ONCE ( ^plan [ ^relation -- ] [ ^relation -- bool ] -- bool )
   {: plan build q :}
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   ts TEXTS-AL @ [type] relation ALLOC:NEW {: b:^ :}
   plan ts [: b build execute ;] IN-TEXTS
   b q execute
   rg END-REGION ;

\ ONCE of the bindings build answers.
: ONCE-BINDINGS ( ^plan [ -- ^VEC:vector<binding> ]
      [ ^VEC:vector<binding> -- bool ] -- bool )
   {: plan build q :}
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   plan ts build IN-TEXTS-BINDINGS q execute
   rg END-REGION ;

\ Runs q on each branch of a rows union where rows holds, and its first
\ record's index, one alive at a time, till q answers true.
: ANY-BRANCH ( ^plan ^item bool [ n ^relation -- bool ] -- bool )
   {: plan it:^ rows:bool q :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it JOINED-RECORDS {: rs:^ more:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   false 0 begin over 0= over recs VEC:COUNT < and while
      nip {: k:n :} plan recs k RUN-STOP {: stop:n :}
      plan [: >r k stop plan it recs rs r> rows
         rows if plan plan recs k RECORD-ORIGIN ROWS-TEST
         else NULL-PTR then more RUN-BRANCH ;]
      [: k swap q execute ;] ONCE stop
   repeat drop
   work mark ARENA:CUT ;

\ Runs q on the bindings alone of each branch of a rows union, and its
\ first record's index, one alive at a time, till q answers true.
: ANY-BINDINGS ( ^plan ^item [ n ^VEC:vector<binding> -- bool ] -- bool )
   {: plan it:^ q :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it JOINED-RECORDS {: rs:^ more:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   false 0 begin over 0= over recs VEC:COUNT < and while
      nip {: k:n :} plan recs k RUN-STOP {: stop:n :}
      plan [: k stop plan it recs rs more RUN-BINDINGS ;]
      [: k swap q execute ;] ONCE-BINDINGS stop
   repeat drop
   work mark ARENA:CUT ;

\ Appends branch b, at record k, of the union of columns cols to out, its
\ WHERE a column ok where ok holds; ch holds the NULL chain.
: +UNION-BRANCH ( n ^relation ^plan ^rel ^VEC:vector<binding> bool
      ^^chain -- )
   {: k:n b:^ plan out:^ cols:^ ok:bool ch:^ :}
   plan out b cols s" " ok k ch @ +BRANCH ch ! ;

\ Whether bindings a and o read one text in one shape, spread and
\ always alike.
: SAME-BINDING? ( ^plan ^binding ^binding -- bool )
   {: plan a:^ o:^ :}
   a BINDING-SHAPE @ o BINDING-SHAPE @ <> if false exit then
   a BINDING-ALWAYS? o BINDING-ALWAYS? xor if false exit then
   a BINDING-SPREAD @ o BINDING-SPREAD @ SAME-SPREAD? 0= if false exit then
   plan PLAN-CURSORS @ a BINDING-SQL @ o BINDING-SQL @ REL= ;

\ Whether bindings a and o of one variable are both constants.
: CONSTANTS? ( ^binding ^binding -- bool )
   {: a:^ o:^ :}
   a BINDING-SHAPE @ KNOWN = o BINDING-SHAPE @ KNOWN = and ;

\ Whether bindings as and bs meet each variable of shared alike: both
\ SAME-BINDING? or both constants.
: ALIKE? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      ^VEC:vector<binding> -- bool )
   {: plan shared:^ as:^ bs:^ :}
   shared VEC:COUNT 0 ?do
      shared i VEC:AT BINDING-VAR @ {: var:n :}
      as var FIND-VAR {: x:n :} bs var FIND-VAR {: y:n :}
      x 0< y 0< or if false unloop exit then
      as x VEC:AT {: p:^ :} bs y VEC:AT {: q:^ :}
      p q CONSTANTS? 0= if
         plan p q SAME-BINDING? 0= if false unloop exit then
      then
   loop true ;

\ Whether item x is another than it and no MINUS.
: OTHER-ITEM? ( ^item ^item -- bool )
   {: x:^ it:^ :} x it <> x ITEM-KIND @ KIND-MINUS KIND-EQ 0= and ;

\ Whether an item of items OTHER-ITEM? than it binds var.
: BOUND-ELSEWHERE? ( nullable<VEC:vector<item>> ^item n -- bool )
   {: list it:^ var:n :}
   list MATCH nullable none OF false exit ENDOF some OF ENDOF ;MATCH
   {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x it OTHER-ITEM? if
         x ITEM-COLUMNS @ var FIND-COLUMN -1 > if true unloop exit then
      then
   loop false ;

\ Whether a member of list n is the variable numbered k.
: LIST-NAMED? ( ^syntax n n -- bool )
   {: state list:n k:n :}
   list begin dup 0<> while
      {: cell:n :} state state cell NODE-A@ k NUMBER-NAMED? if true exit then
      state cell NODE-B@
   repeat drop false ;

\ Whether the query projects var's name.
: PROJECTS? ( ^plan n n -- bool )
   {: plan query:n var:n :}
   plan TREE {: state :}
   state state query QUERY-NAMES plan var NAME-NUMBER LIST-NAMED? ;

\ Whether pattern n binds var outside a FILTER, MINUS or BIND.
: PATTERN-BINDS? ( ^plan n n -- bool )
   {: plan part:n var:n :}
   plan TREE {: state :}
   plan var NAME-NUMBER {: k:n :}
   state part NODE-K {: kind:n :}
   kind N-TRIPLE = kind N-OBJECTS = or if
      3 0 do
         state state part i PART k NUMBER-NAMED? if true unloop exit then
      loop
      kind N-OBJECTS <> if false exit then
      state state part NODE-D@ k LIST-NAMED? exit
   then
   kind N-COLLECTION = kind N-VALUES = or if
      state state part NODE-A@ k LIST-NAMED? exit
   then
   kind N-GROUP = if
      state part NODE-A@ begin dup 0<> while
         {: list:n :} plan state list NODE-A@ var RECURSE if true exit then
         state list NODE-B@
      repeat drop false exit
   then
   kind N-UNION = if
      plan state part NODE-A@ var RECURSE if true exit then
      plan state part NODE-B@ var RECURSE exit
   then
   kind N-OPTIONAL = if plan state part NODE-A@ var RECURSE exit then
   kind N-GRAPH = if
      state state part NODE-A@ k NUMBER-NAMED? if true exit then
      plan state part NODE-B@ var RECURSE exit
   then
   kind N-SELECT = if plan part var PROJECTS? exit then
   false ;

\ The variable level l's walk starts at, as the steps' compile numbered it,
\ where l compiles that walk's steps from a fresh node; else -1.
: STEPS-START ( ^plan ^level -- n )
   {: plan l:^ :}
   l LEVEL-WALK @ MATCH nullable none OF -1 exit ENDOF some OF ENDOF ;MATCH
   {: w:^ :}
   plan TREE {: state :} l LEVEL-NODE @ {: t:n :}
   w WALK-INVERSE @ if state t NODE-C@ else state t NODE-A@ then
   plan swap FOUND-VAR ;

\ Whether a pattern after level l's cell binds var, where the cell is a part
\ of its group the patterns after it join: a triple, a nested group, GRAPH or
\ UNION; of a walk's steps, item, whether var is their STEPS-START, at which
\ the walk joins them to its seeds or to the step before, and item's union
\ column for var is native.
: BOUND-AFTER? ( ^plan ^level ^item n -- bool )
   {: plan l:^ it:^ var:n :}
   plan TREE {: state :}
   l LEVEL-KIND @ MATCH edge
      group OF true ENDOF
      minus OF false ENDOF
      exists OF false ENDOF
      semi OF false ENDOF
      steps OF
         plan l STEPS-START var <> if false exit then
         it ITEM-UNION-COLUMNS @ MATCH nullable
            none OF false exit ENDOF
            some OF ENDOF
         ;MATCH {: cols:^ :} cols var FIND-VAR {: k:n :}
         k 0< if false exit then
         cols k VEC:AT {: c:^ :}
         c BINDING-SHAPE @ -1 > c BINDING-SPREAD @ NULLABLE:SOME? 0= and exit
      ENDOF
      select OF false ENDOF
   ;MATCH 0= if false exit then
   l LEVEL-CELL @ {: cell:n :}
   state state cell NODE-A@ NODE-K {: kind:n :}
   kind N-TRIPLE = kind N-OBJECTS = or kind N-GROUP = or kind N-GRAPH = or
   kind N-UNION = or 0= if false exit then
   state cell NODE-B@ begin dup 0<> while
      {: list:n :} plan state list NODE-A@ var PATTERN-BINDS?
      if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether another item of a level down to the innermost sub-SELECT binds var,
\ or a level is BOUND-AFTER?, or that sub-SELECT projects var.
: BOUND-AROUND? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- begin dup 0< 0= while
      {: k:n :} ls k VEC:AT {: l:^ :}
      l LEVEL-QUERY {: query:n :}
      query 0<> k 0 > and if plan query var PROJECTS? exit then
      l LEVEL-ITEMS @ it var BOUND-ELSEWHERE? if true exit then
      plan l it var BOUND-AFTER? if true exit then
      k 1-
   repeat drop false ;

\ The item's BOUND-AROUND? columns, in the work arena; called while its group
\ folds, its levels on the stack.
: JOINED-VARS ( ^plan ^item -- ^VEC:vector<binding> )
   {: plan it:^ :}
   plan WORK-AL 0 BINDINGS-IN {: list:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF list exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      plan it c BINDING-VAR @ BOUND-AROUND? if c list COPY-BINDING then
   loop list ;

\ Whether two consecutive description sources of the item's live choices
\ give one `rows` F or one `from`, so a run of its branches may fuse.
: FUSES? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   NULL-PTR cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c ORIGIN {: prev:^ o:^ :}
         prev NULL-PTR <> prev o <> and if
            prev ORIGIN-ROWS @ {: f:str :}
            f STR:LEN 0<> f o ORIGIN-ROWS @ STR:= and
            prev ORIGIN-FROM @ o ORIGIN-FROM @ ONE-SQL? or
            if true unloop exit then
         then o
      then
   loop drop false ;

\ Branch b's conditions shared does not write and needs shared does not
\ have, and all its reads, a clause of the work arena.
: OWN ( ^plan ^relation ^clause -- ^clause )
   {: plan b:^ shared:^ :}
   plan plan WORK-AL CLAUSE-IN {: c:^ :}
   plan c b RELATION-WHERE @ shared +UNWRITTEN c ;

\ Runs q on each branch of recs from up to to, built by build one alive at
\ a time, and its first record's index.
: EACH-BRANCH
      ( ^plan ^VEC:vector<n> n n [ n n ^relation -- ] [ n ^relation -- ] -- )
   {: plan recs:^ from:n to:n build q :}
   from begin dup to < while
      {: k:n :} plan recs k RUN-STOP {: stop:n :}
      plan [: >r k stop r> build execute ;]
      [: k swap q execute false ;] ONCE drop stop
   repeat drop ;

\ Pass 1's open run of branches of one FROM text: its table, and its FROM
\ and what all since share, in its region.
STRUCTURE fusing DERIVE addr
   FIELD region ^region  \ NULL-PTR while no run is open
   FIELD from ^rel
   FIELD table str  \ its branches' table, empty once two differ
   FIELD common ^VEC:vector<^condition>
   FIELD needs ^VEC:vector<^col>  \ written ones
   FIELD most n  \ CLAUSE-WRITES of its branch with the most
   FIELD least n  \ CLAUSE-WRITES of its branch with the fewest
   FIELD count n  \ its branches so far
   FIELD shared ^VEC:vector<binding>  \ the variables its branches meet alike
   FIELD meet ^VEC:vector<binding>  \ its first branch's COPY-MEET
;STRUCTURE

\ A run of branches of one FROM text, from the run before it to record stop.
STRUCTURE from-run DERIVE addr
   FIELD stop n
   FIELD from ^rel
   FIELD shared ^clause  \ what all write; NULL-PTR: each written whole
   FIELD ok bool  \ whether its VALUES rows carry ok
   FIELD own bool  \ whether each branch has a condition of its own
   FIELD meet ^VEC:vector<binding>  \ written outside its VALUES rows
;STRUCTURE

\ A copy of the rel in the texts.
: COPY-REL ( ^texts ^rel -- ^rel )
   {: ts:^ a:^ :} ts NEW-REL {: c:^ :} c a +REL c ;

\ The clause's conditions copied into the texts, less those whose digest
\ comes from their address, which another build may reuse.
: COPY-CONDITIONS ( ^texts ^clause -- ^VEC:vector<^condition> )
   {: ts:^ w:^ :}
   ts TEXTS-AL @ {: al:^ :} al 0 [type] ^condition VEC:NEW {: cs:^ :}
   w CLAUSE-CONDITIONS @ VEC:COUNT 1+ 1 ?do
      w i CONDITION-OF {: e:^ :} e CONDITION-SQL @ {: a:^ :}
      e CONDITION-DIGEST @ {: h:n :}
      h a OWN-DIGEST <> if
         al [type] condition ALLOC:NEW {: d:^ :}
         ts a COPY-REL d CONDITION-SQL ! h d CONDITION-DIGEST !
         e CONDITION-TERM @ d CONDITION-TERM ! d cs VEC:PUSH !
      then
   loop cs ;

\ How many conditions and written needs the clause has.
: CLAUSE-WRITES ( ^clause -- n )
   {: w:^ :}
   w CLAUSE-CONDITIONS @ VEC:COUNT w CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do cs i VEC:AT WRITES-NEED? if 1+ then loop ;

\ The col's `present` column copied into the texts, NULL-PTR for none.
: COPY-PRESENT ( ^texts ^col -- ^rel )
   {: ts:^ n:^ :}
   n COL-PRESENT @ {: p:^ :}
   p NULL-PTR = if NULL-PTR exit then ts p COPY-REL ;

\ The needs the clause writes, copied into the texts.
: COPY-NEEDS ( ^texts ^clause -- ^VEC:vector<^col> )
   {: ts:^ w:^ :}
   ts TEXTS-AL @ {: al:^ :} al 0 [type] ^col VEC:NEW {: ns:^ :}
   w CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: n:^ :}
      n WRITES-NEED? if
         ts n COL-SQL @ COPY-REL {: a:^ :}
         al a n COL-DIGEST @ NEW-COL {: e:^ :}
         ts n COPY-PRESENT e COL-PRESENT ! e ns VEC:PUSH !
      then
   loop ns ;

\ Appends binding o, of no spread, copied into the texts, to the list.
: +MEET-COPY ( ^texts ^VEC:vector<binding> ^binding -- )
   {: ts:^ list:^ o:^ :}
   list o BINDING-VAR @ o BINDING-SHAPE @ ts o BINDING-SQL @ COPY-REL
   s" " BIND list LAST {: c:^ :}
   o BINDING-ALWAYS? c BINDING-ALWAYS! o BINDING-COLUMN? c BINDING-COLUMN!
   o BINDING-RAISES? c BINDING-RAISES! o BINDING-INDEXED? c BINDING-INDEXED! ;

\ Branch b's bindings of the variables of shared with no spread, copied
\ into the texts: a spread is its branch's own, so no other branch's
\ binding is ALIKE? to one with a spread.
: COPY-MEET ( ^texts ^VEC:vector<binding> ^relation -- ^VEC:vector<binding> )
   {: ts:^ shared:^ b:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   ts TEXTS-AL @ shared VEC:COUNT BINDINGS-IN {: list:^ :}
   shared VEC:COUNT 0 ?do
      bs shared i VEC:AT BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: o:^ :}
         o BINDING-SPREAD @ NULLABLE:SOME? 0= if ts list o +MEET-COPY then
      then
   loop list ;

\ Opens p's run at branch b, b's FROM, conditions, written needs and
\ COPY-MEET copied into a region of the run's own, and b's table.
: OPEN-RUN ( ^plan ^fusing ^relation -- )
   {: plan p:^ b:^ :}
   plan OWN-REGION {: rg:^ :} rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   rg p FUSING-REGION ! 1 p FUSING-COUNT !
   b RELATION-WHERE @ {: w:^ :}
   ts b RELATION-FROM @ COPY-REL p FUSING-FROM !
   b RELATION-TABLE @ p FUSING-TABLE !
   ts p FUSING-SHARED @ b COPY-MEET p FUSING-MEET !
   ts w COPY-CONDITIONS p FUSING-COMMON !
   ts w COPY-NEEDS p FUSING-NEEDS !
   w CLAUSE-WRITES dup p FUSING-MOST ! p FUSING-LEAST ! ;

\ Keeps of the needs ns those the clause also writes.
: NARROW-NEEDS ( ^plan ^VEC:vector<^col> ^clause -- )
   {: plan ns:^ w:^ :}
   0 ns VEC:COUNT 0 ?do
      ns i VEC:AT @ {: n:^ :}
      plan w n COL-SQL @ n COL-DIGEST @ FIND-COL MATCH nullable
         none OF false ENDOF
         some OF WRITES-NEED? ENDOF
      ;MATCH if n over ns swap VEC:AT ! 1+ then
   loop ns swap VEC:RESIZE-N ;

\ Keeps of p's common conditions those branch b's WHERE writes, and of its
\ needs those that WHERE writes; counts b.
: NARROW-COMMON ( ^plan ^fusing ^relation -- )
   {: plan p:^ b:^ :}
   b RELATION-WHERE @ {: w:^ :} p FUSING-COMMON @ {: cs:^ :}
   0 cs VEC:COUNT 0 ?do
      cs i VEC:AT @ {: e:^ :}
      plan w e CONDITION-SQL @ e CONDITION-DIGEST @ WRITES? if e over cs swap VEC:AT ! 1+ then
   loop cs swap VEC:RESIZE-N
   plan p FUSING-NEEDS @ w NARROW-NEEDS
   w CLAUSE-WRITES {: writes:n :}
   writes p FUSING-MOST @ max p FUSING-MOST !
   writes p FUSING-LEAST @ min p FUSING-LEAST !
   1 p FUSING-COUNT +! ;

\ p's common conditions and needs as a clause, copied out of its region.
: SHARED-COPY ( ^plan ^fusing -- ^clause )
   {: plan p:^ :}
   plan NEW-CLAUSE {: c:^ :} p FUSING-COMMON @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT @ {: e:^ :}
      plan c plan TEXTS e CONDITION-SQL @ COPY-REL e CONDITION-DIGEST @
      e CONDITION-TERM @ e CONDITION-EXACT @ +LISTED
   loop
   p FUSING-NEEDS @ {: ns:^ :}
   ns VEC:COUNT 0 ?do
      ns i VEC:AT @ {: n:^ :}
      plan c plan TEXTS n COL-SQL @ COPY-REL n COL-DIGEST @
      plan TEXTS n COPY-PRESENT +NEED
   loop c ;

\ p's meet less its constants, which may differ by branch, copied into
\ the plan's texts.
: RUN-MEET ( ^plan ^fusing -- ^VEC:vector<binding> )
   {: plan p:^ :}
   p FUSING-MEET @ {: ms:^ :} plan TEXTS {: ts:^ :}
   ts TEXTS-AL @ ms VEC:COUNT BINDINGS-IN {: list:^ :}
   ms VEC:COUNT 0 ?do
      ms i VEC:AT {: o:^ :}
      o BINDING-SHAPE @ KNOWN <> if ts list o +MEET-COPY then
   loop list ;

\ Ends p's open run, if any, at record stop as the last of runs, fused
\ where it has two branches or more.
: CLOSE-RUN ( ^plan ^fusing n ^VEC:vector<from-run> -- )
   {: plan p:^ stop:n runs:^ :}
   p FUSING-REGION @ {: rg:^ :}
   rg NULL-PTR = if exit then
   runs VEC:PUSH {: r:^ :} stop r FROM-RUN-STOP ! NULL-PTR r FROM-RUN-SHARED !
   p FUSING-COUNT @ 1 > if
      plan TEXTS p FUSING-FROM @ COPY-REL r FROM-RUN-FROM !
      plan p SHARED-COPY r FROM-RUN-SHARED !
      plan p RUN-MEET {: meet:^ :} meet r FROM-RUN-MEET !
      p FUSING-COMMON @ VEC:COUNT p FUSING-NEEDS @ VEC:COUNT + {: common:n :}
      \ Distinct conditions and needs: a branch has none of its own where its
      \ count is the common one.
      p FUSING-MOST @ common <> r FROM-RUN-OK !
      p FUSING-LEAST @ common <> r FROM-RUN-OWN !
   then rg END-REGION NULL-PTR p FUSING-REGION ! ;

\ How many conditions of the clause hold a subquery.
: CLAUSE-SELECTS ( ^clause -- n )
   {: w:^ :}
   0 w CLAUSE-CONDITIONS @ VEC:COUNT 1+ 1 ?do
      w i CONDITION-OF CONDITION-SQL @ SELECTS? if 1+ then
   loop ;

\ Whether the clause writes the subqueries p's branches share and no other.
: SHARES-SELECTS? ( ^plan ^fusing ^clause -- bool )
   {: plan p:^ w:^ :}
   p FUSING-COMMON @ {: cs:^ :}
   0 cs VEC:COUNT 0 ?do
      cs i VEC:AT @ {: e:^ :}
      e CONDITION-SQL @ SELECTS? if
         plan w e CONDITION-SQL @ e CONDITION-DIGEST @ WRITES? 0=
         if drop false unloop exit then 1+
      then
   loop w CLAUSE-SELECTS = ;

\ Whether branch b reads the FROM of p's run, meets its shared variables alike
\ and, unless same (of its table), writes its shared subqueries and no other.
: JOINS-RUN? ( ^plan ^fusing ^relation bool -- bool )
   {: plan p:^ b:^ same:bool :}
   plan PLAN-CURSORS @ p FUSING-FROM @ b RELATION-FROM @ REL=
   0= if false exit then
   same 0= if
      plan p b RELATION-WHERE @ SHARES-SELECTS? 0= if false exit then
   then plan p FUSING-SHARED @ p FUSING-MEET @ b RELATION-BINDINGS @ ALIKE? ;

\ Pass 1 at branch b, record k: narrows p's run where b JOINS-RUN?, else
\ ends it at k and opens one at b.
: PROBE-BRANCH ( ^plan ^fusing ^VEC:vector<from-run> n ^relation -- )
   {: plan p:^ runs:^ k:n b:^ :}
   p FUSING-REGION @ NULL-PTR <> if
      p FUSING-TABLE @ b RELATION-TABLE @ STR:= {: same:bool :}
      plan p b same JOINS-RUN? if
         same 0= if s" " p FUSING-TABLE ! then
         plan p b NARROW-COMMON exit
      then
   then plan p k runs CLOSE-RUN plan p b OPEN-RUN ;

\ The runs of recs' branches, each built by build, of AL and TEXTS, each
\ run's branches meeting shared alike.
: FROM-RUNS ( ^plan ^VEC:vector<n> [ n n ^relation -- ]
      ^VEC:vector<binding> -- ^VEC:vector<from-run> )
   {: plan recs:^ build shared:^ :}
   plan AL 0 [type] from-run VEC:NEW {: runs:^ :}
   plan WORK-AL [type] fusing ALLOC:NEW {: p:^ :} NULL-PTR p FUSING-REGION !
   shared p FUSING-SHARED !
   plan recs 0 recs VEC:COUNT build
   [: >r >r plan p runs r> r> PROBE-BRANCH ;] EACH-BRANCH
   plan p recs VEC:COUNT runs CLOSE-RUN runs ;

\ Appends branch b as a VALUES row of v: its OWN clause where r's rows
\ carry ok, then its columns cols; that clause, parenthesized in a rel of
\ ts, added to ors unless ors is NULL-PTR or writes it.
: +OWN-ROW ( ^plan ^rel ^clause ^from-run ^relation ^VEC:vector<binding>
      ^texts -- )
   {: plan v:^ ors:^ r:^ b:^ cols:^ ts:^ :}
   r FROM-RUN-OK @ if plan b r FROM-RUN-SHARED @ OWN else NULL-PTR then
   {: own:^ :}
   plan v own b cols +VALUES-ROW
   ors NULL-PTR = if exit then
   ts NEW-REL {: a:^ :}
   a s" (" +SQL plan a own +CLAUSE a s" )" +SQL plan ors a +CONDITION ;

\ Appends branch b, at record j of run r from record k, as +OWN-ROW of v,
\ ors and cols.
: +FUSED-ROW ( n ^relation ^plan ^rel ^clause ^from-run n
      ^VEC:vector<binding> -- )
   {: j:n b:^ plan v:^ ors:^ r:^ k:n cols:^ :}
   j k <> if v s" , " +SQL then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ ors outlives the row's transient texts.
   plan TEXTS {: ts:^ :}
   plan plan WORK-AL NEW-TRANSIENT [: plan v ors r b cols ts +OWN-ROW ;]
   IN-TEXTS work mark ARENA:CUT ;

\ Adds to the clause the OR of the conditions of ors.
: +ANY-OF ( ^plan ^clause ^clause -- )
   {: plan c:^ ors:^ :}
   plan NEW-SQL {: d:^ :} d s" (" +SQL
   ors CLAUSE-CONDITIONS @ VEC:COUNT 1+ 1 ?do
      i 1 > if d s"  OR " +SQL then d ors i CONDITION-OF CONDITION-SQL @ +REL
   loop d s" )" +SQL plan c d +CONDITION ;

\ Appends run r's branches of recs, from record k, each built by build, as
\ one branch at k of the union of columns cols: the header's VALUES form.
: +FUSED-RUN ( ^plan ^rel ^VEC:vector<n> n ^from-run [ n n ^relation -- ]
      ^VEC:vector<binding> ^^chain -- )
   {: plan out:^ recs:^ k:n r:^ build cols:^ ch:^ :}
   r FROM-RUN-SHARED @ {: shared:^ :} r FROM-RUN-MEET @ {: meet:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL cols VEC:COUNT BINDINGS-IN {: rest:^ :}
   cols VEC:COUNT 0 ?do cols i VEC:AT rest COPY-BINDING loop
   plan meet rest DROP-MET
   \ A VALUES row needs a column, so one of none keeps ok.
   rest VEC:COUNT 0= r FROM-RUN-OK @ or r FROM-RUN-OK !
   r FROM-RUN-OWN @ if plan NEW-CLAUSE else NULL-PTR then {: ors:^ :}
   plan NEW-SQL {: v:^ :} v r FROM-RUN-FROM @ +VIEW
   v s"  CROSS JOIN LATERAL (VALUES " +TEXT
   plan recs k r FROM-RUN-STOP @ build
   [: plan v ors r k rest +FUSED-ROW ;] EACH-BRANCH
   ors NULL-PTR <> if plan shared ors +ANY-OF then
   plan v shared rest r FROM-RUN-OK @ VALUES-RELATION {: u:^ :}
   u RELATION-BINDINGS @ {: bs:^ :}
   meet VEC:COUNT 0 ?do meet i VEC:AT bs COPY-BINDING loop
   k u plan out cols false ch +UNION-BRANCH work mark ARENA:CUT ;

\ Appends recs' branches, each built by build twice, as the union of columns
\ cols, one arm a run of those meeting shared alike; answers the arm count.
: +BY-RUNS ( ^plan ^rel ^VEC:vector<n> [ n n ^relation -- ]
      ^VEC:vector<binding> ^VEC:vector<binding> ^^chain -- n )
   {: plan out:^ recs:^ build cols:^ shared:^ ch:^ :}
   plan recs build shared FROM-RUNS {: runs:^ :}
   0 runs VEC:COUNT 0 ?do
      {: k:n :} runs i VEC:AT {: r:^ :}
      r FROM-RUN-SHARED @ NULL-PTR = if
         plan recs k r FROM-RUN-STOP @ build
         [: plan out cols false ch +UNION-BRANCH ;] EACH-BRANCH
      else plan out recs k r build cols ch +FUSED-RUN then
      r FROM-RUN-STOP @
   loop drop runs VEC:COUNT ;

\ Appends the item's union of columns cols, its runs meeting alike its joined
\ columns, else JOINED-VARS; answers whether it wrote two arms or more.
: +FUSED-UNION ( ^plan ^rel ^item ^VEC:vector<binding> -- bool )
   {: plan out:^ it:^ cols:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   it ITEM-BRANCHES @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF BRANCHES-JOINED @ ENDOF
   ;MATCH
   MATCH nullable none OF plan it JOINED-VARS ENDOF some OF ENDOF ;MATCH
   {: shared:^ :}
   plan WORK-AL 1 [type] ^chain VEC:NEW 0 VEC:AT {: ch:^ :}
   NULL-PTR ch !
   plan WORK-AL 1 [type] n VEC:NEW 0 VEC:AT {: arms:^ :}
   plan it JOINED-RECORDS {: rs:^ more:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   plan OWN-REGION {: rg:^ :} rg REGION-ALLOCATOR NEW-TRANSIENT {: tx:^ :}
   out s" (" +TEXT
   plan tx [:
      plan out recs [: >r plan it recs rs r> false NULL-PTR more
         RUN-BRANCH ;]
      cols shared ch +BY-RUNS arms ! ;] IN-TEXTS
   out s" )" +TEXT
   arms @ 1 > rg END-REGION work mark ARENA:CUT ;

\ Appends the item's union of columns cols, fused where FUSES? holds and ok
\ not; rows: its arms read the source's rows; ok: each arm's WHERE is its
\ column ok. Answers whether two arms or more.
: +UNION-OF ( ^plan ^rel ^item ^VEC:vector<binding> bool bool -- bool )
   {: plan out:^ it:^ cols:^ rows:bool ok:bool :}
   ok 0= if plan it FUSES? if plan out it cols +FUSED-UNION exit then then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 1 [type] ^chain VEC:NEW 0 VEC:AT {: ch:^ :}
   NULL-PTR ch !
   plan WORK-AL 1 [type] bool VEC:NEW 0 VEC:AT {: many:^ :}
   false many !
   out s" (" +TEXT
   plan it rows [: over 0<> many @ or many !
      plan out cols ok ch +UNION-BRANCH false ;]
   ANY-BRANCH drop
   out s" )" +TEXT
   many @ work mark ARENA:CUT ;

\ Whether scope binds a variable of cols always to a known term, an end
\ PostgreSQL pushes into each branch.
: KNOWN-END? ( ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: cols:^ scope:^ :}
   cols VEC:COUNT 0 ?do
      scope cols i VEC:AT BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         scope k VEC:AT {: x:^ :}
         x BINDING-SHAPE @ KNOWN = x BINDING-ALWAYS? and
         if true unloop exit then
      then
   loop false ;

\ Whether the union of groups of branches b is a CTE where its fold joins
\ it; WHOLE-FROM asks more of a whole read.
: ONCE? ( ^branches -- bool )
   {: b:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF VEC:COUNT 2 < ENDOF
      item OF drop true ENDOF
   ;MATCH if false exit then
   b BRANCHES-ONCE @ ;

\ The union of groups t, of branches b and columns cols, read whole in
\ scope: a CTE where ONCE? holds and scope binds none of cols always to a
\ known term.
: WHOLE-FROM ( ^plan ^rel ^branches ^VEC:vector<binding> ^VEC:vector<binding>
      -- ^rel )
   {: plan t:^ b:^ cols:^ scope:^ :}
   b ONCE? 0= if t exit then
   cols scope KNOWN-END? if t exit then
   plan t ONCE-TABLE ;

\ Joins the union of branches b a fold left unjoined, its kept branches'
\ first, into from under a new alias; scope's bindings of its columns become
\ its table's and meet its meets in where, none for no conditions.
: WHOLE-OF ( ^plan ^branches ^rel ^VEC:vector<binding> nullable<clause> -- )
   {: plan b:^ from:^ scope:^ where:nullable<clause> :}
   b BRANCHES-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   NULLABLE:NONE b BRANCHES-COLUMNS !
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF {: bs:^ :}
         bs VEC:COUNT 0 ?do
            bs i VEC:AT {: kr:^ :}
            kr RELATION-BRANCHES @ MATCH nullable
               none OF ENDOF
               some OF {: kb:^ :}
                  plan kb kr RELATION-FROM @ kr RELATION-BINDINGS @
                  kr RELATION-WHERE @ NULLABLE:SOME RECURSE 1 kr +TABLES
               ENDOF
            ;MATCH
         loop
         plan NEW-SQL {: t:^ :}
         plan t bs cols false +UNION-TEXT plan t b cols scope WHOLE-FROM
         {: w:^ :} w w t = bs VEC:COUNT 1 > and w t <>
      ENDOF
      item OF {: u:^ :}
         plan NEW-SQL {: t:^ :} plan t u cols false false +UNION-OF t swap
         false
      ENDOF
   ;MATCH {: whole:^ many:bool cte:bool :}
   plan NEXT-ALIAS {: alias:str :}
   many if
      plan whole from alias b BRANCHES-SCREEN @ plan cols PUSHED-BINDS?
      false +SCREENED  from s"  AS " +TEXT from alias +TEXT
   else whole from alias +AS-OF -1 then {: rec:n :}
   \ scope may have dropped a column's variable, and may bind others.
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      scope c BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         plan scope k VEC:AT alias c SET-COLUMN
         cte if false scope k VEC:AT BINDING-INDEXED! then
         rec -1 > if plan scope k VEC:AT rec RECORD-COLUMN then
      then
   loop
   b BRANCHES-MEETS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: ms:^ :}
   NULLABLE:NONE b BRANCHES-MEETS !
   plan scope ms where false MEET-ALL ;

\ WHOLE-OF r's union.
: WRITE-WHOLE ( ^plan ^relation -- )
   {: plan r:^ :}
   r RELATION-BRANCHES @ MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         plan b r RELATION-FROM @ r RELATION-BINDINGS @
         r RELATION-WHERE @ NULLABLE:SOME WHOLE-OF 1 r +TABLES
      ENDOF
   ;MATCH ;

\ Joins the unions b's kept branches left unjoined, owned by b's record.
: WRITE-KEPT ( ^plan ^branches -- )
   {: plan b:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF {: bs:^ :}
         plan PLAN-OWNER @ {: owner:n :}
         b BRANCHES-SCREEN @ dup 0< if drop owner then plan PLAN-OWNER !
         bs VEC:COUNT 0 ?do plan bs i VEC:AT WRITE-WHOLE loop
         owner plan PLAN-OWNER !
      ENDOF
      item OF drop ENDOF
   ;MATCH ;

\ b's branches: where b has a source union item, its branches built into
\ tx, reading `rows` F as BRANCHES says where share holds; else the kept ones.
: BRANCHES-OF ( ^plan ^branches ^texts bool -- ^VEC:vector<relation> )
   {: plan b:^ tx:^ share:bool :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF exit ENDOF
      item OF ENDOF
   ;MATCH {: u:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   share if plan u ROW-RECORDS else NULL-PTR then {: rows:^ :}
   plan u tx rows BRANCHES
   work mark ARENA:CUT ;

\ Runs q on each of b's branches, an item's by one ANY-BRANCH pass as no rows
\ union, until q answers true; q's number is 0 for the first branch.
: ANY-OF ( ^plan ^branches [ n ^relation -- bool ] -- bool )
   {: plan b:^ q :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF ENDOF
      item OF {: u:^ :} plan u false q ANY-BRANCH exit ENDOF
   ;MATCH {: bs:^ :}
   bs VEC:COUNT 0 ?do
      i bs i VEC:AT q execute if true unloop exit then
   loop false ;

\ Leaves the union's table unjoined, b keeping its columns cols, which r,
\ binding nothing yet, binds as copies until a whole read joins it.
: UNJOINED ( ^branches ^VEC:vector<binding> ^relation -- )
   {: b:^ cols:^ r:^ :}
   cols NULLABLE:SOME b BRANCHES-COLUMNS !
   r RELATION-BINDINGS @ {: scope:^ :}
   cols VEC:COUNT 0 ?do cols i VEC:AT scope COPY-BINDING loop ;

\ Whether the marker below the groups compiling is, as joined says, a semi
\ join's or a MINUS's level, or a kept EXISTS's.
: EXISTS-LEVEL? ( ^plan bool -- bool )
   {: plan joined:bool :}
   plan MARKER {: k:n :}
   k 0< if false exit then
   plan PLAN-LEVELS @ k VEC:AT LEVEL-KIND @
   joined 0= if EDGE-EXISTS EDGE-EQ exit then
   dup EDGE-SEMI EDGE-EQ swap EDGE-MINUS EDGE-EQ or ;

\ Whether a kept EXISTS's level is below the compile at any depth, so that
\ PostgreSQL runs the text once for each row around that EXISTS.
: KEPT-AROUND? ( ^plan -- bool )
   PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT LEVEL-KIND @ EDGE-EXISTS EDGE-EQ if true unloop exit then
   loop false ;

\ Whether the pattern is a VALUES binding a variable, or a triple with a
\ constant subject or object.
: CONSTANT-PATTERN? ( ^syntax n -- bool )
   {: state p:n :}
   state p NODE-K {: kind:n :}
   kind N-VALUES = if state p NODE-A@ 0<> exit then
   kind N-TRIPLE = kind N-OBJECTS = or 0= if false exit then
   state p 0 PART {: s:n :}  state p 2 PART {: o:n :}
   state s CONSTANT? state o CONSTANT? or ;

\ Whether a constant or a VALUES list binds the query's solutions: its
\ trailing VALUES or a CONSTANT-PATTERN? of its WHERE group.
: QUERY-BOUND? ( ^plan n -- bool )
   {: plan query:n :}
   query 0= if false exit then
   plan TREE {: state :}
   state query QUERY-VALUES@ 0<> if true exit then
   state state query NODE-B@ NODE-A@ begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ CONSTANT-PATTERN? if true exit then
      state list NODE-B@
   repeat drop false ;

\ The query of the nearest select level below level k, else 0.
: QUERY-BELOW ( ^VEC:vector<level> n -- n )
   {: ls:^ k:n :}
   k 1- begin dup 0< 0= while
      ls over VEC:AT LEVEL-QUERY {: q:n :}
      q 0<> if drop q exit then
      1-
   repeat drop 0 ;

\ Whether the probes of a semi join at level k are bounded: the nearest kept
\ EXISTS holding it has FACT-BOUND, or none does and its query QUERY-BOUND?.
: KEPT-BOUND? ( ^plan n -- bool )
   {: plan k:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   k 1- begin
      dup 0< if drop plan ls k QUERY-BELOW QUERY-BOUND? exit then
      ls over VEC:AT LEVEL-KIND @ EDGE-EXISTS EDGE-EQ 0=
   while 1- repeat
   ls swap VEC:AT LEVEL-FACTS @ FACT-BOUND and 0<> ;

\ A layer over the substitution of the group's always bindings of cols'
\ variables: a union folded late in a kept level or a probed walk's further
\ steps meets them in its arms, inside any fence, and nowhere else; one
\ folded early, before an unlinked driver, in the group's WHERE, as a
\ lateral would read it once per row so far.
: MET-LAYER ( ^plan ^VEC:vector<binding> ^relation -- nullable<layer> )
   {: plan cols:^ group:^ :}
   cols VEC:COUNT 0= if NULLABLE:NONE exit then
   group RELATION-BINDINGS @ {: scope:^ :}
   plan scope FINDER {: f :}
   plan WORK-AL 0 BINDINGS-IN {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      plan f scope var FIND-BY {: k:n :}
      k -1 > plan var SUBSTITUTED? 0= and if
         scope k VEC:AT {: x:^ :}
         x BINDING-ALWAYS? if x bs COPY-BINDING then
      then
   loop
   bs VEC:COUNT 0= if NULLABLE:NONE exit then
   plan WORK-AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! plan PLAN-OUTER @ l LAYER-UNDER ! l NULLABLE:SOME ;

\ Whether a union at a tested MINUS level, which may be screened, meets a
\ column an earlier item of its group binds: a screened union takes no join
\ clause, so its arms meet it.
: SCREENED-MINUS? ( ^plan ^VEC:vector<binding> ^relation -- bool )
   {: plan cols:^ group:^ :}
   plan MARKER {: k:n :}
   k 0< if false exit then
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   l LEVEL-KIND @ EDGE-MINUS EDGE-EQ 0= if false exit then
   l LEVEL-TESTED @ 0= if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan cols group MET-LAYER NULLABLE:SOME?
   work mark ARENA:CUT ;

\ The substitution's maybe bindings of cols' variables the group does not
\ bind, which a kept level's arms leave to JOIN-LATERAL; none where none is.
: HELD ( ^plan ^VEC:vector<binding> ^relation
      -- nullable<VEC:vector<binding>> )
   {: plan cols:^ group:^ :}
   group RELATION-BINDINGS @ {: scope:^ :}
   plan scope FINDER {: f :}
   plan WORK-AL 0 BINDINGS-IN {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      plan f scope var FIND-BY 0< if
         plan plan PLAN-OUTER @ var LOOKUP MATCH nullable
            none OF ENDOF
            some OF {: u:^ :}
               u BINDING-ALWAYS? 0= if u bs COPY-BINDING then
            ENDOF
         ;MATCH
      then
   loop
   bs VEC:COUNT 0= if NULLABLE:NONE else bs NULLABLE:SOME then ;

\ The layer a kept level's arms meet: met where nothing is held, else met's
\ bindings over the substitution's others of cols' variables, over nothing.
: ARMS-LAYER ( ^plan ^VEC:vector<binding> nullable<layer>
      nullable<VEC:vector<binding>> -- nullable<layer> )
   {: plan cols:^ met held :}
   held MATCH nullable
      none OF met exit ENDOF
      some OF ENDOF
   ;MATCH {: hs:^ :}
   plan WORK-AL 0 BINDINGS-IN {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      hs var FIND-VAR 0< if
         plan plan PLAN-OUTER @ var LOOKUP MATCH nullable
            none OF ENDOF
            some OF bs COPY-BINDING ENDOF
         ;MATCH
      then
   loop
   plan WORK-AL [type] layer ALLOC:NEW {: sub:^ :}
   bs sub LAYER-BINDINGS ! NULLABLE:NONE sub LAYER-UNDER !
   met MATCH nullable
      none OF sub NULLABLE:SOME ENDOF
      some OF LAYER-BINDINGS @ {: ms:^ :}
         plan WORK-AL [type] layer ALLOC:NEW {: l:^ :}
         ms l LAYER-BINDINGS ! sub NULLABLE:SOME l LAYER-UNDER !
         l NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ Whether var is bound outside the union: by the substitution, the group's
\ scope or another item.
: BOUND-OUTSIDE? ( ^plan ^item ^relation n -- bool )
   {: plan it:^ group:^ var:n :}
   plan plan PLAN-OUTER @ var BOUND-IN NULLABLE:SOME? if true exit then
   group RELATION-BINDINGS @ var FIND-VAR -1 > if true exit then
   plan TOP-LEVEL LEVEL-ITEMS @ it var BOUND-ELSEWHERE? ;

\ A layer of bs over under, in the work arena.
: OVER-LAYER ( ^plan ^layer ^VEC:vector<binding> -- ^layer )
   {: plan under:^ bs:^ :}
   plan WORK-AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! under NULLABLE:SOME l LAYER-UNDER ! l ;

\ The scope a FILTER of the group meets once the union joins it: cols over
\ the other items' columns over the group's, over the substitution.
: JOINED-SCOPE ( ^plan ^item ^VEC:vector<binding> ^relation -- ^layer )
   {: plan it:^ cols:^ group:^ :}
   plan WORK-AL plan group RELATION-BINDINGS @ SEEN
   plan TOP-LEVEL LEVEL-ITEMS @ MATCH nullable
      none OF ENDOF
      some OF {: items:^ :}
         items VEC:COUNT 0 ?do
            items i VEC:AT {: x:^ :}
            x it OTHER-ITEM? if
               x ITEM-COLUMNS @ MATCH nullable
                  none OF ENDOF
                  some OF {: xs:^ :} plan swap xs OVER-LAYER ENDOF
               ;MATCH
            then
         loop
      ENDOF
   ;MATCH plan swap cols OVER-LAYER ;

\ Whether `=` or sameTerm e of form f compares the columns of IRIs of one
\ root.
: IRIS-EQUAL? ( ^plan n ^form -- bool )
   {: plan e:n f:^ :}
   plan TREE e OP-EQ OP? if plan e f PAIR-CLASS IRIS >= exit then
   plan e f SAME-IRIS? ;

\ Whether node e is a variable bound outside the union.
: OUTSIDE-VAR? ( ^plan ^item ^relation n -- bool )
   {: plan it:^ group:^ e:n :}
   plan e FOUND-VAR {: var:n :}
   var 0< if false exit then
   plan it group var BOUND-OUTSIDE? ;

\ Whether test e has a conjunct, through `&&` alone, that is IRIS-EQUAL? of
\ an INDEXED-VAR? and an OUTSIDE-VAR?, its form in PLAN-SCOPE.
: PROBES? ( ^plan ^item ^VEC:vector<binding> ^relation n -- bool )
   {: plan it:^ cols:^ group:^ e:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan it cols group state e NODE-A@ RECURSE if true exit then
      plan it cols group state e NODE-B@ RECURSE exit
   then
   state e EQUAL-OPERANDS {: a:n b:n :}
   a 0= if false exit then
   plan cols a INDEXED-VAR? plan it group b OUTSIDE-VAR? and
   plan cols b INDEXED-VAR? plan it group a OUTSIDE-VAR? and or
   0= if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan e plan e FORM-OF IRIS-EQUAL? work mark ARENA:CUT ;

\ Whether a FILTER of the group PROBES? in the scope it meets once the union
\ joins it.
: FILTER-PROBED? ( ^plan ^item ^VEC:vector<binding> ^relation -- bool )
   {: plan it:^ cols:^ group:^ :}
   plan GROUP-FILTERS MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   plan TREE {: state :}
   plan PLAN-SCOPE @ {: outer :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it cols group JOINED-SCOPE NULLABLE:SOME plan PLAN-SCOPE !
   false fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      plan it cols group state f NODE-A@ PROBES?
      if drop true leave then
   loop outer plan PLAN-SCOPE ! work mark ARENA:CUT ;

\ Whether a column of cols an index serves meets a binding outside the union
\ (the substitution's, the group's, another item's), or FILTER-PROBED? holds.
: ARM-PROBED? ( ^plan ^item ^VEC:vector<binding> ^relation -- bool )
   {: plan it:^ cols:^ group:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      c INDEX-SERVES? if
         plan it group c BINDING-VAR @ BOUND-OUTSIDE?
         if true unloop exit then
      then
   loop plan it cols group FILTER-PROBED? ;

\ Whether bindings bs meet one of scope's bare: a column an index serves
\ against a native value.
: MEETS-BARE? ( ^plan nullable<layer> ^VEC:vector<binding> -- bool )
   {: plan scope bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      plan scope b BINDING-VAR @ BOUND-IN MATCH nullable
         none OF false ENDOF
         some OF BINDING-SHAPE @ -1 > ENDOF
      ;MATCH b INDEX-SERVES? and if true unloop exit then
   loop false ;

\ Whether r's rows were each found by index per outer row: r held a union
\ whose arms did, or binds a variable of the substitution bare.
: ROWS-MET? ( ^plan ^relation -- bool )
   {: plan r:^ :}
   r RELATION-MET? if true exit then
   plan plan PLAN-OUTER @ r RELATION-BINDINGS @ MEETS-BARE? ;

\ The columns of the source union r leaves unjoined; none where it has none.
: LATE-COLUMNS ( ^relation -- nullable<VEC:vector<binding>> )
   RELATION-BRANCHES @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: b:^ :}
         b BRANCHES-SOURCE @ MATCH branch-source
            kept OF drop NULLABLE:NONE ENDOF
            item OF drop b BRANCHES-COLUMNS @ ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Whether the union item's arms each met the substitution bare. A source
\ union's columns keep the substituted variable, which RAISE sees.
: MEETS-ROW? ( ^item -- bool )
   ITEM-BRANCHES @ MATCH nullable
      none OF false exit ENDOF
      some OF BRANCHES-SOURCE @ ENDOF
   ;MATCH MATCH branch-source
      kept OF ENDOF
      item OF drop false exit ENDOF
   ;MATCH {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-MET? 0= if false unloop exit then
   loop true ;

\ Whether an arm of the kept union item is RELATION-SUBSTITUTED?, so the
\ union's rows read the enclosing row.
: ARM-SUBSTITUTED? ( ^item -- bool )
   ITEM-BRANCHES @ MATCH nullable
      none OF false exit ENDOF
      some OF BRANCHES-SOURCE @ ENDOF
   ;MATCH MATCH branch-source
      kept OF ENDOF
      item OF drop false exit ENDOF
   ;MATCH {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-SUBSTITUTED? if true unloop exit then
   loop false ;

\ Whether arm r binds each variable of met it binds only by its LATE-COLUMNS,
\ which meet the row in the arm: no link outside the arms tests met.
: LATE-MET? ( nullable<layer> ^relation -- bool )
   {: met r:^ :}
   met MATCH nullable
      none OF true exit ENDOF
      some OF LAYER-BINDINGS @ ENDOF
   ;MATCH {: ms:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   r LATE-COLUMNS {: late :}
   ms VEC:COUNT 0 ?do
      ms i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR -1 > if
         late MATCH nullable
            none OF true ENDOF
            some OF var FIND-VAR 0< ENDOF
         ;MATCH if false unloop exit then
      then
   loop true ;

\ Whether the marker below the groups compiling is a kept EXISTS's level or
\ one nested in it, which PostgreSQL runs per outer row, and no MINUS's.
: UNDER-KEPT? ( ^plan -- bool )
   {: plan :}
   plan MARKER {: k:n :}
   k 0< if false exit then
   plan PLAN-LEVELS @ {: ls:^ :}
   ls k VEC:AT LEVEL-KIND @ EDGE-MINUS EDGE-EQ if false exit then
   false k 1+ 0 ?do ls i VEC:AT LEVEL-KIND @ EDGE-EXISTS EDGE-EQ or loop ;

\ Whether a level below the top compiles the further steps of a walk whose
\ steps are probed.
: STEPS-PROBED? ( ^plan -- bool )
   {: plan :} plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- 0 ?do
      ls i VEC:AT {: l:^ :}
      l LEVEL-KIND @ EDGE-STEPS EDGE-EQ if
         l LEVEL-WALK @ MATCH nullable
            none OF ENDOF
            some OF WALK-PROBED @ if true unloop exit then ENDOF
         ;MATCH
      then
   loop false ;

\ Whether group union b meets the rows so far, found by index per outer row of
\ a kept EXISTS or of a probed walk's steps, in its arms, each arm bare.
: IN-ARMS? ( ^plan ^branches ^VEC:vector<binding> ^relation -- bool )
   {: plan b:^ cols:^ group:^ :}
   plan STEPS-PROBED? 0= if
      plan UNDER-KEPT? 0= if false exit then
      plan group ROWS-MET? 0= if false exit then
   then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan cols group MET-LAYER {: met :}
   met NULLABLE:SOME? if met else plan PLAN-OUTER @ then {: scope :}
   plan cols group HELD NULLABLE:SOME? if false else
      plan b [: nip dup RELATION-BINDINGS @
         plan scope rot MEETS-BARE? 0= swap
         met swap LATE-MET? 0= or ;] ANY-OF 0=
   then work mark ARENA:CUT ;

\ Whether the substitution meets a column of cols an index serves: the arms read
\ by it, and FILTERs inside their fence would only cut their row estimates.
: ARMS-MEET? ( ^plan ^VEC:vector<binding> -- bool )
   {: plan cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      c INDEX-SERVES? if
         plan plan PLAN-OUTER @ c BINDING-VAR @ BOUND-IN NULLABLE:SOME?
         if true unloop exit then
      then
   loop false ;

\ A layer, nothing under it, binding union column a of cols to a copy of
\ the substitution's binding of b: a's column generic and indexed in every
\ arm, b's native, always bound and, unless same, of IRIs alone, as `=` is
\ sameTerm only on IRIs; else none.
: EQUAL-MEET ( ^plan ^VEC:vector<binding> bool n n -- nullable<layer> )
   {: plan cols:^ same:bool a:n b:n :}
   plan a FOUND-VAR {: z:n :}  plan b FOUND-VAR {: m:n :}
   z 0< m 0< or if NULLABLE:NONE exit then
   cols z FIND-VAR {: k:n :}
   k 0< if NULLABLE:NONE exit then
   cols m FIND-VAR -1 > if NULLABLE:NONE exit then
   cols k VEC:AT {: c:^ :}
   c BINDING-INDEXED? 0= if NULLABLE:NONE exit then
   c BINDING-SHAPE @ -1 > if NULLABLE:NONE exit then
   plan plan PLAN-OUTER @ m LOOKUP MATCH nullable
      none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: u:^ :}
   u BINDING-SHAPE @ 0< if NULLABLE:NONE exit then
   u BINDING-ALWAYS? 0= if NULLABLE:NONE exit then
   same 0= if
      plan u BINDING-SHAPE @ IRIS? 0= if NULLABLE:NONE exit then
   then
   plan WORK-AL 0 BINDINGS-IN {: bs:^ :}
   u bs COPY-BINDING  z >U32 bs LAST BINDING-VAR !
   plan WORK-AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS !  NULLABLE:NONE l LAYER-UNDER !
   l NULLABLE:SOME ;

\ EQUAL-MEET of the first group FILTER that is `=` or sameTerm of two
\ variables, either way round, that FILTER taken out of GROUP-FILTERS.
: FILTER-MEET ( ^plan ^VEC:vector<binding> -- nullable<layer> )
   {: plan cols:^ :}
   plan GROUP-FILTERS MATCH nullable none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: fs:^ :}
   plan TREE {: state :}
   fs VEC:COUNT 0 ?do
      state fs i VEC:AT @ NODE-A@ {: x:n :}
      state x OP-SAMETERM OP? {: same:bool :}
      state x EQUAL-OPERANDS {: a:n b:n :}
      a 0<> if
         plan cols same a b EQUAL-MEET {: m0 :}
         m0 NULLABLE:SOME? if m0
         else plan cols same b a EQUAL-MEET then {: m :}
         m NULLABLE:SOME? if
            fs VEC:COUNT 1- i ?do
               fs i 1+ VEC:AT @ fs i VEC:AT !
            loop
            fs fs VEC:COUNT 1- VEC:RESIZE-N  m unloop exit
         then
      then
   loop NULLABLE:NONE ;

\ Runs w, writing a union's arms of cols under the layer they meet: given
\ where some, pushed even where joined; else none where joined, else met
\ if meets and held if kept; answers w's flag, met, held and ARMS-MEET?.
: WRITE-ARMS ( ^plan ^VEC:vector<binding> ^relation bool bool
      bool nullable<layer> [ -- bool ] -- bool nullable<layer>
      nullable<VEC:vector<binding>> bool )
   {: plan cols:^ group:^ joined:bool kept:bool meets:bool given
      w :}
   given NULLABLE:SOME? if given
   else meets if plan cols group MET-LAYER
   else NULLABLE:NONE then then {: met :}
   kept if plan cols group HELD else NULLABLE:NONE then
   {: held :}
   plan cols met held ARMS-LAYER {: arms :}
   plan PLAN-OUTER @ {: outer :}
   joined arms NULLABLE:SOME? or {: moved:bool :}
   joined given NULLABLE:SOME? 0= and if NULLABLE:NONE else arms then
   {: pushed :}
   moved if plan pushed PUSH-OUTER else 0 0 then
   {: binders:n base:n :}
   plan cols ARMS-MEET? {: probed:bool :}
   w execute
   moved if plan outer binders base POP-OUTER then met held probed ;

\ Joins a union item of union columns cols, or leaves it unjoined where
\ UNION-START gave it branches, which keep its JOINED-VARS; early where it
\ folds before an unlinked driver; pushes where the group holds a FILTER
\ PostgreSQL pushes into its arms.
: UNION-SQL ( ^plan ^item ^VEC:vector<binding> bool bool ^relation bool -- )
   {: plan it:^ cols:^ rows:bool early:bool group:^ pushes:bool :}
   it ITEM-BRANCHES @ MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
         plan AL plan it JOINED-VARS COPY-SCOPE NULLABLE:SOME
         b BRANCHES-JOINED !
         work mark ARENA:CUT
         b cols group UNJOINED exit
      ENDOF
   ;MATCH
   \ An arm meeting the outer row stops PostgreSQL joining an EXISTS and is
   \ scanned per row under a MINUS: joined, t's branches meet no substitution.
   \ A union a sibling meets at a screened MINUS level is kept instead.
   plan cols group SCREENED-MINUS? {: screened:bool :}
   plan true EXISTS-LEVEL? screened 0= and {: joined:bool :}
   \ A semi join scans an arm with a WHERE whole per row; PostgreSQL, with no
   \ statistics for a union's columns, misjudges a probe of one without.
   plan MARKER {: k:n :}
   joined k plan PLAN-LEVELS @ VEC:COUNT 2 - = and if
      plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
      l LEVEL-KIND @ EDGE-SEMI EDGE-EQ
      plan TREE dup l LEVEL-NODE @ NODE-A@ FILTER-CALLS-EXISTS? 0= and
      plan it FUSES? 0= and  plan k KEPT-BOUND? and
      plan it cols group ARM-PROBED? and
   else false then {: flat:bool :}
   rows flat or {: ok:bool :}
   plan false EXISTS-LEVEL? screened or {: kept:bool :}
   plan NEW-SQL {: t:^ :}
   kept plan STEPS-PROBED? or early 0= and {: meets:bool :}
   joined kept 0= and meets 0= and
   if plan cols FILTER-MEET else NULLABLE:NONE then {: given :}
   plan cols group joined kept meets given
   [: plan t it cols rows ok +UNION-OF ;] WRITE-ARMS
   {: many:bool met held probed:bool :}
   it ITEM-READS @ {: reads:n :}
   plan t false cols 1 group reads plan cols reads ALL-INDEXED met held
   joined many ok false false kept probed and pushes -1
   JOIN-LATERAL drop ;

;package
