\ A union joined by arms, and an OPTIONAL joined branch by branch.
\
\ An OPTIONAL whose group's solutions are a union's, each branch binding always
\ a variable the bindings so far bind always, joins
\ branch by branch, never as a rows union: the FROM becomes a UNION ALL, under a
\ materialized CTE of the bindings so far, each row numbered, of a materialized
\ CTE of the branches joined to it, under the FILTERs written once over the
\ joins' UNION ALL behind `OFFSET 0`, which keeps PostgreSQL from planning a
\ copy in each join, and of its rows whose number that CTE does not carry, so
\ each branch is read once.
\ Both CTEs are at the statement's WITH, as PostgreSQL plans a derived
\ table's own WITH again at each level around it; where the rows may read a
\ row around the statement, they are the derived table's own WITH.
\ A branch on whose every pair its constants or shapes make the FILTERs
\ false or an error is left out; with none left the rows stay as they are.
\ Where the bindings so far bind always each variable they share with the
\ union, that CTE is the branches' arms, grouped as a joined union's are
\ below, under the FILTERs. Each join meets the variables both sides
\ bind always by a strict `=`, which PostgreSQL can hash or merge;
\ a LEFT JOIN's ON meets a variable a branch leaves unbound by
\ `IS NULL OR`, which it can neither hash nor merge nor push into a branch,
\ so it tests every pair of a row on the left and a row of the union.
\
\ So does an OPTIONAL with a volatile FILTER beside a pattern, its group one
\ branch where it is no union's: that CTE then tests the volatile conjuncts
\ over the fenced pairs, grouped arms' included, once each pair. In a LEFT JOIN's
\ ON PostgreSQL would test one that reads the group's side alone in its scan.
\
\ A union joined by arms has the bindings so far as a CTE at the statement's
\ WITH and is a UNION ALL of arms: PostgreSQL plans each arm's join itself, an
\ index probe or a hash. The CTE's rows carry each pending FILTER that may apply
\ early.
\ An arm joins the CTE to the branches of one FROM item that meet alike each
\ variable they share with it, at least one not to a constant; those of two
\ tables only where the subqueries all of each table's write are the same, so
\ that each stays in the arm's WHERE, run once. One branch is
\ `SELECT c.*, <columns> FROM <CTE> AS c CROSS JOIN <FROM> WHERE <its WHERE and
\ meet>`; several are `... CROSS JOIN LATERAL (VALUES (<ok>, <columns>), ...) AS
\ x(ok, ...) WHERE <meet> AND <shared> AND x.ok`, a row per branch: shared the
\ tests every branch's WHERE writes, there so PostgreSQL prunes the FROM's scan
\ by them, which it does not from VALUES rows; ok the rest of the branch's
\ WHERE and its constants' tests of the CTE's row, and no ok where no row has
\ a rest. The columns are the bindings the
\ branches add that something after the union reads. The CTE is at the WITH,
\ since one inside the union's derived table would stop PostgreSQL flattening
\ the union. Rows one source read gives are inlined with the FILTERs they
\ carry, so PostgreSQL plans each arm's scan with its statistics, in parallel
\ workers too; any others, several items' included, are materialized, computed
\ once, since inlined into each arm their joins are planned again there and
\ lose their index probes, though PostgreSQL then runs the arms in one process.
\ Within one LATE loop an arms table straight after another keeps that one's
\ alias, whose columns r's bindings already read, so none is relabelled; its
\ CTE reads `alias.*`, so a star's text and compile grow with its unions,
\ never as their square. That CTE, materialized, holds every column of the
\ first arms table under the alias and of each union's since, those of
\ bindings r has dropped included, while they number at most twice the SQL
\ columns r's bindings hold; past that it names r's columns, and the CTEs
\ after count from those.

require src/lib/sparql/store.f
require src/lib/sparql/parse.f
require src/lib/sparql/syntax.f
require src/lib/sparql/expression.f
require src/lib/vector.f
require src/lib/sort.f
require src/lib/sparql/iri.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f

package SPARQL
private

\ Whether the scope binds always a variable bs binds always.
: ANCHORED? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: plan scope:^ bs:^ :}
   bs VEC:COUNT 0= if false exit then
   plan scope FINDER {: f :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      o BINDING-ALWAYS? k -1 > and if
         scope k VEC:AT BINDING-ALWAYS? if true unloop exit then
      then
   loop false ;

\ Whether the OPTIONAL joins branch by branch: it TESTS-PAIRS?, or its union
\ group has two or more branches, each ANCHORED? in the scope: by a source
\ union's always columns, else by a pass over them.
: BY-BRANCH? ( ^plan ^item ^VEC:vector<binding> -- bool )
   {: plan it:^ scope:^ :}
   plan it TESTS-PAIRS? if true exit then
   it ITEM-BRANCHES @ MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan b BRANCH-COUNT 2 < if false exit then
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF drop ENDOF
      item OF ITEM-UNION-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF plan scope rot ANCHORED? if true exit then ENDOF
         ;MATCH
      ENDOF
   ;MATCH
   plan b [: nip RELATION-BINDINGS @ plan scope rot ANCHORED? 0= ;] ANY-OF 0= ;

\ Whether BY-BRANCH? may hold of the OPTIONAL whatever the scope binds.
: MAY-BY-BRANCH? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan it TESTS-PAIRS? if true exit then
   it ITEM-BRANCHES @ MATCH nullable
      none OF false ENDOF
      some OF plan swap BRANCH-COUNT 1 > ENDOF
   ;MATCH ;

\ Appends branch b's FROM to r's, and to r's WHERE b's WHERE, its meeting
\ with r's bindings and what the FILTERs imply; r's bindings take b's.
: +MET-BRANCH ( ^plan nullable<VEC:vector<n>> ^relation ^relation -- )
   {: plan filters b:^ r:^ :}
   b RELATION-FROM @ {: bf:^ :}
   bf EMPTY? 0= if
      r s"  CROSS JOIN " +JOIN r RELATION-FROM @ bf +VIEW
   then
   b RELATION-TABLES @ r +TABLES
   r RELATION-WHERE @ {: where:^ :} r RELATION-BINDINGS @ {: scope:^ :}
   plan where b RELATION-WHERE @ ABSORB
   plan scope b RELATION-BINDINGS @ where NULLABLE:SOME false MEET-ALL
   plan scope filters where +IMPLIED-FILTERS ;

\ Branch b joined to the CTE of columns cols, under alias c, under what
\ the FILTERs imply; the relation, WHERE and bindings of the allocator.
: JOINED-BRANCH ( ^plan ^ALLOC:allocator nullable<VEC:vector<n>> ^relation
      ^cte str ^VEC:vector<binding> -- ^relation )
   {: plan al:^ filters b:^ cte:^ c:str cols:^ :}
   plan NEW-SQL {: from:^ :} plan al CLAUSE-IN {: where:^ :}
   plan TEXTS cte NAME-REL from c +AS-OF
   plan al c cols b RELATION-BINDINGS @ VEC:COUNT ALIASED-IN {: scope:^ :}
   al from where scope RELATION-IN {: r:^ :} 1 r +TABLES
   plan filters b r +MET-BRANCH r ;

\ Whether b binds a variable of shared to a constant, which tests the
\ CTE's row alone.
: CONSTANT-SHARED? ( ^VEC:vector<binding> ^binding -- bool )
   {: shared:^ b:^ :}
   b BINDING-SHAPE @ KNOWN <> if false exit then
   shared b BINDING-VAR @ FIND-VAR -1 > ;

\ b's bindings met with a work-arena copy of head, the CTE's shared columns
\ under b's alias; ok takes b's WHERE and constant meets, where the rest.
: MET ( ^plan ^relation ^VEC:vector<binding> ^clause nullable<clause>
      -- ^VEC:vector<binding> )
   {: plan b:^ head:^ ok:^ where:nullable<clause> :}
   plan WORK-AL head VEC:COUNT b RELATION-BINDINGS @ VEC:COUNT +
   BINDINGS-IN {: scope:^ :}
   head VEC:COUNT 0 ?do head i VEC:AT scope COPY-BINDING loop
   plan ok b RELATION-WHERE @ ABSORB
   b RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: o:^ :}
      head o CONSTANT-SHARED? if ok NULLABLE:SOME else where then
      {: w:nullable<clause> :}
      plan scope o w false MEET
   loop scope ;

\ Branch b MET under alias c of the CTE, over the CTE and b's FROM, its
\ WHERE the meet; and the shared columns under c. Work arena.
: LEAD-MET ( ^plan ^relation ^cte str ^VEC:vector<binding> ^clause
      -- ^relation ^VEC:vector<binding> )
   {: plan b:^ cte:^ c:str shared:^ ok:^ :}
   plan NEW-SQL {: from:^ :}
   plan TEXTS cte NAME-REL from c +AS-OF
   plan plan WORK-AL CLAUSE-IN {: where:^ :}
   plan plan WORK-AL c shared 0 ALIASED-IN {: head:^ :}
   plan b head ok where NULLABLE:SOME MET {: scope:^ :}
   plan ok where +READS
   plan WORK-AL from where scope RELATION-IN {: r:^ :}
   b r TABLES-TO 1 r +TABLES
   r s"  CROSS JOIN " +JOIN from b RELATION-FROM @ +VIEW r head ;

\ Branch b MET in the work arena with head, leader MET m's shared columns,
\ over m's FROM and WHERE, whose reads ok takes: by ONE-MEET? b's meet is m's.
: LED-MET ( ^plan ^relation ^relation ^VEC:vector<binding> ^clause
      -- ^relation )
   {: plan b:^ m:^ head:^ ok:^ :}
   m RELATION-WHERE @ {: meet:^ :}
   plan b head ok NULLABLE:NONE MET {: scope:^ :}
   plan ok meet +READS
   plan WORK-AL m RELATION-FROM @ meet scope RELATION-IN {: r:^ :}
   m RELATION-JOINED? r RELATION-JOINED!
   m RELATION-PARENS? r RELATION-PARENS! m r TABLES-TO r ;

\ Group leader k's arm under alias c of the CTE: the header's VALUES form of
\ its METs.
: GROUP-ARM ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n ^cte str
      ^VEC:vector<binding> ^VEC:vector<binding> -- ^relation )
   {: plan bs:^ lead:^ k:n cte:^ c:str shared:^ cols:^ :}
   plan WORK-ARENA {: work:^ :}
   plan WORK-AL [type] fusing ALLOC:NEW {: p:^ :} shared p FUSING-SHARED !
   plan p bs k VEC:AT OPEN-RUN
   lead VEC:COUNT k 1+ ?do
      lead i VEC:AT @ k = if plan p bs i VEC:AT NARROW-COMMON then
   loop
   plan WORK-AL 1 [type] ^clause VEC:NEW 0 VEC:AT {: cell:^ :}
   plan plan WORK-AL NEW-TRANSIENT [: plan p SHARED-COPY cell ! ;] IN-TEXTS
   cell @ {: all:^ :} p FUSING-REGION @ END-REGION
   plan plan WORK-AL CLAUSE-IN {: ok:^ :}
   plan bs k VEC:AT cte c shared ok LEAD-MET {: m:^ head:^ :}
   plan plan WORK-AL CLAUSE-IN {: own:^ :} plan own ok all +UNWRITTEN
   \ Rows carry ok where one writes more than all; by ONE-MEET? each row meets
   \ constants where the leader's does. A VALUES row needs a column.
   p FUSING-MOST @ all CLAUSE-WRITES <> own CLAUSE-WRITES 0<> or
   cols VEC:COUNT 0= or {: kept:bool :}
   m RELATION-FROM @ {: from:^ :}
   m s"  CROSS JOIN LATERAL (VALUES " +JOIN
   plan from kept if own else NULL-PTR then m cols +VALUES-ROW
   lead VEC:COUNT k 1+ ?do
      lead i VEC:AT @ k = if
         from s" , " +SQL
         work ARENA:MARK {: mark:n :}
         plan plan WORK-AL CLAUSE-IN {: led:^ :}
         plan bs i VEC:AT m head led LED-MET {: e:^ :}
         plan plan WORK-AL CLAUSE-IN {: rest:^ :} plan rest led all +UNWRITTEN
         plan from kept if rest else NULL-PTR then e cols +VALUES-ROW
         work mark ARENA:CUT
      then
   loop
   m RELATION-WHERE @ {: where:^ :} plan where all ABSORB
   plan from where cols kept VALUES-RELATION {: g:^ :}
   m g TABLES-TO 1 g +TABLES g ;

\ The rows of CTE all, columns cols, whose rn CTE met lacks, in rn order, by a
\ count per rn: no join to misplan; whole rows as n.*, which no column shadows.
: UNMET ( ^plan ^cte ^cte ^VEC:vector<binding> -- ^relation )
   {: plan all:^ met:^ cols:^ :}
   plan NEXT-ALIAS {: c:str :} plan NEXT-ALIAS {: m:str :}
   plan NEW-SQL {: t:^ :}
   t s" (SELECT (w.r).* FROM (SELECT u.r, count(*) OVER (PARTITION BY u.rn)"
   +SQL t s"  AS k FROM (SELECT n.*::record AS r, n.rn FROM " +SQL
   t all +CTE-NAME
   t s"  AS n UNION ALL SELECT NULL, " +SQL t m +SQL t s" .rn FROM " +SQL
   t met +CTE-NAME t s"  AS " +SQL t m +SQL
   t s" ) AS u) AS w WHERE w.k = 1)" +SQL
   plan NEW-SQL {: from:^ :} t from c +AS-OF
   plan from plan NEW-CLAUSE plan c cols ALIASED RELATION-OF {: ur:^ :}
   1 ur +TABLES ur ;

\ Whether the node is a variable r binds always.
: BOUND? ( ^plan ^relation n -- bool )
   {: plan r:^ node:n :} plan r RELATION-BINDINGS @ node BINDS-NODE? ;

\ +SCOPE-READS of level l's group and of each group ITEMS added to its
\ items.
: +LEVEL-SCOPE ( ^plan ^level -- )
   {: plan l:^ :}
   plan l LEVEL-NODE @ +SCOPE-READS
   l [: plan swap +SCOPE-READS false ;] SOME-MERGED? drop ;

\ A byte per syntax name, in the work arena, nonzero for each a pattern
\ of the folding group, or of the group holding it as an OPTIONAL, or of
\ a group ITEMS added to that group's items, binds and no substitution
\ fixes; replaces the plan's marks.
: SCOPE-NAMES ( ^plan -- ^u8 )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: top:n :}
   ls top VEC:AT LEVEL-NODE @ plan PLAN-OPTIONAL @ = if top 1- else top then
   ls swap VEC:AT {: l:^ :}
   plan NEW-MARKS plan l +LEVEL-SCOPE plan -SUBSTITUTED
   plan PLAN-MARKS @ MARKS-NAMES @ ;

: EARLY? ( ^plan ^relation ^u8 n -- bool )
   {: plan r:^ names:^ f:n :} plan r RELATION-BINDINGS @ names f EARLY-OVER? ;

\ Whether each of filters is EARLY? over r and test holds, in al.
: EARLY-FLAGS ( ^plan ^ALLOC:allocator ^relation ^VEC:vector<n> [ n -- bool ]
      -- ^VEC:vector<bool> )
   {: plan al:^ r:^ filters:^ test :}
   plan WORK-ARENA {: work:^ :}
   al filters VEC:COUNT [type] bool VEC:NEW-N {: early:^ :}
   work ARENA:MARK {: inner:n :}
   plan SCOPE-NAMES {: names:^ :}
   filters VEC:COUNT 0 ?do
      filters i VEC:AT @ {: f:n :}
      plan r names f EARLY? if f test execute else false then
      early i VEC:AT !
   loop work inner ARENA:CUT early ;

\ Applies to r's WHERE the filters early flags; filters keeps the rest.
: +FLAGGED-FILTERS ( ^plan ^relation ^VEC:vector<n> ^VEC:vector<bool> -- )
   {: plan r:^ filters:^ early:^ :}
   filters VEC:COUNT {: pending:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-FILTERING @ {: was :}  r NULLABLE:SOME plan PLAN-FILTERING !
   plan PLAN-EXISTS @ if
      0 pending 0 ?do
         filters i VEC:AT @ {: f:n :}
         early i VEC:AT @ if
            plan r RELATION-BINDINGS @ f r RELATION-WHERE @ +ROW-FILTER
         else f over filters swap VEC:AT ! 1+ then
      loop
   else
      0 pending 0 ?do
         filters i VEC:AT @ {: f:n :}
         early i VEC:AT @ if
            plan r RELATION-BINDINGS @ f false r RELATION-WHERE @ +FILTER
         else f over filters swap VEC:AT ! 1+ then
      loop
   then filters swap VEC:RESIZE-N
   was plan PLAN-FILTERING !
   work mark ARENA:CUT ;

\ Applies to r's WHERE the filters EARLY? and test hold for. Decides all
\ first: a nested EXISTS compiles without this level's names in the arena.
: +EARLY-FILTERS-IF ( ^plan ^relation nullable<VEC:vector<n>> [ n -- bool ]
      -- )
   {: plan r:^ list test :}
   list MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: filters:^ :}
   filters VEC:COUNT 0= if exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL r filters test EARLY-FLAGS {: early:^ :}
   plan r filters early +FLAGGED-FILTERS
   work mark ARENA:CUT ;

: +EARLY-FILTERS ( ^plan ^relation nullable<VEC:vector<n>> -- )
   [: drop true ;] +EARLY-FILTERS-IF ;

\ What a LATE loop's last union left r's FROM as: arms, its arms table of count
\ SQL columns alone under alias.
ENUM last-union
   VARIANT other ;VARIANT
   VARIANT arms FIELD alias str FIELD count n ;VARIANT
;ENUM

\ Whether the CTE that reads an arms table of count SQL columns names those
\ of a relation width SQL columns wide.
: WIDE-ARMS? ( n n -- bool ) {: count:n width:n :} count width 2 * > ;

\ Whether HOISTED writes `alias.*`: last is an arms table WIDE-ARMS? does
\ not hold of.
: ARMS-STAR? ( ^plan last-union -- bool )
   {: plan last:last-union :}
   last MATCH last-union
      other OF false ENDOF
      arms OF {: alias:str count:n :}
         count plan LOOP-READS LOOP-READS-WIDTH @ WIDE-ARMS? 0=
      ENDOF
   ;MATCH ;

\ r's solutions as a derived table: `alias.*` of the last union's arms
\ table where ARMS-STAR?, else SUBSELECT's.
: HOISTED ( ^plan ^relation last-union -- ^rel )
   {: plan r:^ last:last-union :}
   last MATCH last-union
      other OF plan r SUBSELECT drop ENDOF
      arms OF {: alias:str count:n :}
         plan last ARMS-STAR? if
            plan NEW-SQL dup s" (SELECT " +TEXT dup alias +SQL dup s" .*" +SQL
            dup plan swap r +FROM-WHERE dup s" )" +TEXT
         else plan r SUBSELECT drop then
      ENDOF
   ;MATCH ;

\ The SQL columns of HOISTED's table of r.
: HOISTED-WIDTH ( ^plan ^relation last-union -- n )
   {: plan r:^ last:last-union :}
   r RELATION-BINDINGS @ SQL-WIDTH {: width:n :}
   last MATCH last-union
      other OF width ENDOF
      arms OF {: alias:str count:n :}
         plan last ARMS-STAR? if count else width then
      ENDOF
   ;MATCH ;

\ Appends to the plan's ctes r's solutions as a CTE written as given;
\ answers it and its SQL columns.
: HOIST ( ^plan ^relation cte-as last-union -- ^cte n )
   {: plan r:^ as:cte-as last:last-union :}
   plan NEXT-ALIAS {: name:str :}
   plan r last HOISTED-WIDTH {: width:n :}
   plan plan PLAN-STATEMENT @ [: plan r last HOISTED ;] IN-TEXTS-REL
   {: body:^ :} plan name as body +STATEMENT-CTE width ;

\ Appends to the plan's ctes r's distinct solutions as a materialized CTE;
\ answers it.
: HOIST-DISTINCT ( ^plan ^relation -- ^cte )
   {: plan r:^ :}
   plan NAMING-ALIAS {: name:str :}
   plan plan PLAN-STATEMENT @ [:
      plan NEW-SQL dup s" (SELECT DISTINCT * FROM " +TEXT
      dup plan r SUBSELECT drop +REL dup s"  AS p)" +TEXT
   ;] IN-TEXTS-REL {: body:^ :}
   plan name CTE-AS-MATERIALIZED body +STATEMENT-CTE ;

\ r's bindings of the variables of columns cols, in r's order, in the work
\ arena. r binds each variable once, so a column's place names its binding.
: SHARED ( ^plan ^VEC:vector<binding> ^relation -- ^VEC:vector<binding> )
   {: plan cols:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL 0 BINDINGS-IN {: list:^ :}
   cols VEC:COUNT 0= if list exit then
   plan bs FINDER {: f :}
   plan WORK-AL cols VEC:COUNT [type] n VEC:NEW-N {: at:^ :}
   cols VEC:COUNT 0 ?do
      plan f bs cols i VEC:AT BINDING-VAR @ FIND-BY at i VEC:AT !
   loop
   at 0 VEC:AT at VEC:COUNT [: < ;] SORT:SORT!
   -1 at VEC:COUNT 0 ?do
      at i VEC:AT @ {: k:n :}
      k over > if bs k VEC:AT list COPY-BINDING then drop k
   loop drop list ;

\ Whether one meet joins branches a and b to the CTE: shared ALIKE? in both,
\ at least one of its variables not a constant.
: ONE-MEET? ( ^plan ^VEC:vector<binding> ^relation ^relation -- bool )
   {: plan shared:^ a:^ b:^ :}
   a RELATION-BINDINGS @ {: as:^ :}
   plan shared as b RELATION-BINDINGS @ ALIKE? 0= if false exit then
   shared VEC:COUNT 0 ?do
      as as shared i VEC:AT BINDING-VAR @ FIND-VAR VEC:AT
      BINDING-SHAPE @ KNOWN <> if true unloop exit then
   loop false ;

\ The first group leader before branch k that reads k's FROM item, passes
\ test and is k's ONE-MEET?, else k.
: LEADER ( ^plan ^VEC:vector<relation> ^VEC:vector<n>
      ^VEC:vector<binding> n [ n -- bool ] -- n )
   {: plan bs:^ lead:^ shared:^ k:n test :}
   plan PLAN-CURSORS @ {: cs:^ :}
   bs k VEC:AT {: b:^ :}
   k 0 ?do
      bs i VEC:AT {: a:^ :}
      lead i VEC:AT @ i = if
         cs a RELATION-FROM @ b RELATION-FROM @ REL= if
            i test execute if
               plan shared a b ONE-MEET? if i unloop exit then
            then
         then
      then
   loop k ;

\ Whether each branch of the group branch k leads writes the condition.
: GROUP-WRITES? ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n ^condition
      -- bool )
   {: plan bs:^ lead:^ k:n e:^ :}
   lead VEC:COUNT k ?do
      lead i VEC:AT @ k = if
         plan bs i VEC:AT RELATION-WHERE @
         e CONDITION-SQL @ e CONDITION-DIGEST @ WRITES?
         0= if false unloop exit then
      then
   loop true ;

\ Whether group k writes in each branch every subquery group j does.
: HAS-SELECTS? ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n n -- bool )
   {: plan bs:^ lead:^ k:n j:n :}
   bs j VEC:AT RELATION-WHERE @ {: w:^ :}
   w CLAUSE-CONDITIONS @ VEC:COUNT 1+ 1 ?do
      w i CONDITION-OF {: e:^ :}
      e CONDITION-SQL @ SELECTS? if
         plan bs lead j e GROUP-WRITES? if
            plan bs lead k e GROUP-WRITES? 0= if false unloop exit then
         then
      then
   loop true ;

\ Whether groups k and j each write in each branch the same subqueries.
: SAME-SELECTS? ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n n -- bool )
   {: plan bs:^ lead:^ k:n j:n :}
   plan bs lead k j HAS-SELECTS? plan bs lead j k HAS-SELECTS? and ;

\ Puts the branches of the group branch k leads in the group j leads.
: REGROUP ( ^VEC:vector<n> n n -- )
   {: lead:^ k:n j:n :}
   lead VEC:COUNT k ?do
      lead i VEC:AT @ k = if j lead i VEC:AT ! then
   loop ;

\ The leader of each branch's group, in the work arena: the groups of one
\ table first, then those of two that write the same subqueries as one.
: LEADERS ( ^plan ^VEC:vector<relation> ^VEC:vector<binding>
      -- ^VEC:vector<n> )
   {: plan bs:^ shared:^ :}
   plan WORK-AL bs VEC:COUNT [type] n VEC:NEW-N {: lead:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-TABLE @ {: t:str :}
      plan bs lead shared i [: bs swap VEC:AT RELATION-TABLE @ t STR:= ;]
      LEADER lead i VEC:AT !
   loop
   bs VEC:COUNT 0 ?do
      lead i VEC:AT @ i = if
         i {: k:n :}
         plan bs lead shared k
         [: >r plan bs lead k r> SAME-SELECTS? ;]
         LEADER {: j:n :} j k <> if lead k j REGROUP then
      then
   loop lead ;

\ How many branches the group branch k leads holds.
: GROUP-SIZE ( ^VEC:vector<n> n -- n )
   {: lead:^ k:n :}
   0 lead VEC:COUNT 0 ?do lead i VEC:AT @ k = if 1+ then loop ;

\ How many branches lead their group.
: GROUP-COUNT ( ^VEC:vector<n> -- n )
   {: lead:^ :}
   0 lead VEC:COUNT 0 ?do lead i VEC:AT @ i = if 1+ then loop ;

\ The arm of the group branch k leads, under alias c of the CTE: a branch
\ alone joined to it, several a GROUP-ARM. Work arena.
: ARM ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n ^cte str
      ^VEC:vector<binding> ^VEC:vector<binding> -- ^relation )
   {: plan bs:^ lead:^ k:n cte:^ c:str shared:^ cols:^ :}
   lead k GROUP-SIZE 1 = if
      plan plan WORK-AL INDEXES bs k VEC:AT cte c shared JOINED-BRANCH
   else plan bs lead k cte c shared cols GROUP-ARM then ;

\ The arms' UNION ALL as a derived table, a group's ARM built, written and cut
\ at a time: each arm the CTE's width SQL columns under its alias, then cols;
\ screen: the union's record, else -1. Answers the table and its union's
\ record, -1 for one group.
: ARMS-TABLE ( ^plan ^VEC:vector<relation> ^VEC:vector<n> ^cte n
      ^VEC:vector<binding> ^VEC:vector<binding> n -- ^rel n )
   {: plan bs:^ lead:^ cte:^ width:n shared:^ cols:^ screen:n :}
   lead GROUP-COUNT {: groups:n :}
   plan groups TAKE-ALIASES {: first:n :}
   plan WORK-ARENA {: work:^ :}
   plan NEW-SQL {: out:^ :}
   plan shared PUSHED-BINDS? plan cols PUSHED-BINDS? or {: meets:bool :}
   out s" (" +TEXT
   groups 1 > if plan out screen meets +SCREEN else -1 then {: rec:n :}
   NULL-PTR first lead VEC:COUNT 0 ?do
      lead i VEC:AT @ i = if
         {: ch:^ g:n :}
         g first <> if out s"  UNION ALL " +TEXT then
         plan g ALIAS-AT {: c:str :}
         work ARENA:MARK {: mark:n :}
         plan bs lead i cte c shared cols ARM {: a:^ :}
         plan out a c width cols g first = ch +ARM {: nc:^ :}
         work mark ARENA:CUT nc g 1+
      then
   loop drop drop out s" )" +TEXT out rec ;

\ The substitution's binding of the end when it binds it always, none for a
\ variable the frame has not met; asking interns nothing.
: OUTER-ALWAYS ( ^plan n -- nullable<binding> )
   {: plan node:n :}
   plan node FOUND-VAR {: var:n :}
   var 0< if NULLABLE:NONE exit then
   plan plan PLAN-OUTER @ var BOUND-IN MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         dup BINDING-ALWAYS? if NULLABLE:SOME else drop NULLABLE:NONE then
      ENDOF
   ;MATCH ;

\ Whether the end's value is given: a constant, or a variable the
\ substitution binds always.
: GIVEN? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if true exit then
   plan node OUTER-ALWAYS NULLABLE:SOME? ;

\ The branches of the item where it is a group union that may join by arms,
\ else none.
: GROUP-BRANCHES ( ^item -- nullable<branches> )
   {: it:^ :}
   it ITEM-KIND @ KIND-UNION KIND-EQ it ITEM-PROBES @ NULLABLE:SOME? 0= or
   if NULLABLE:NONE exit then
   it ITEM-BRANCHES @ ;

\ Whether the item is a source union, or a group union that may join by arms.
: LATE-UNION? ( ^item -- bool )
   {: it:^ :}
   it ITEM-KIND @ KIND-UNION KIND-EQ it GROUP-BRANCHES NULLABLE:SOME? or ;

\ Whether the item is a triple whose live choices come from
\ several description sources.
: UNION? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if false exit then
   plan it ORIGIN-COUNT 1 > ;

\ Whether every description source of the item's live choices gives `rows`.
: ROWS-SOURCES? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
         STR:LEN 0=
         if false unloop exit then
      then
   loop true ;

\ Whether the union item is a rows union: ROWS-SOURCES?, and no step after
\ its fold reads its branches.
: ROWS-UNION? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-UNION KIND-EQ 0= if false exit then
   plan it ROWS-SOURCES? 0= if false exit then
   plan it BRANCHES-READ? 0= ;

\ Whether the item, as a union of its sources, may join by arms: the text
\ reads no row, it is no rows union and neither end is given.
: UNION-BY-ARMS? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan ROW-FREE? 0= if false exit then
   plan it ROWS-SOURCES? plan it BRANCHES-READ? 0= and if false exit then
   plan it 0 ITEM-PART GIVEN?
   plan it 2 ITEM-PART GIVEN? or 0= ;

\ Whether the item with probes may join by arms whatever it is joined to;
\ an item other than a union needs only a text that reads no row.
: DISTRIBUTABLE? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-PROBES @ NULLABLE:SOME? 0= if false exit then
   it ITEM-KIND @ KIND-UNION KIND-EQ 0= if plan ROW-FREE? exit then
   plan it UNION-BY-ARMS? ;

\ Whether the triple of several sources may join by arms once it is a union:
\ an end a variable bs binds always.
: MAY-BY-ARMS? ( ^plan ^item ^VEC:vector<binding> -- bool )
   {: plan it:^ bs:^ :}
   plan it UNION-BY-ARMS? 0= if false exit then
   plan bs it 0 ITEM-PART BINDS-NODE? plan bs it 2 ITEM-PART BINDS-NODE? or ;

\ Whether the item joins as a driver: joined, not folded yet, and no union
\ that joins by arms.
: DRIVER? ( ^item -- bool )
   {: it:^ :}
   it JOINED-ITEM? it LATE-UNION? 0= and it ITEM-FOLDED @ 0= and ;

\ The level's one folded item, else NULL-PTR.
: LONE-FOLDED ( ^level -- ^item )
   LEVEL-ITEMS @ MATCH nullable none OF NULL-PTR exit ENDOF some OF ENDOF
   ;MATCH {: items:^ :}
   NULL-PTR items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ if
         dup NULL-PTR <> if drop NULL-PTR unloop exit then
         drop x
      then
   loop ;

\ Whether the group's relation holds one item alone, a source read.
: LONE-SCAN? ( ^plan -- bool )
   {: plan :}
   plan TOP-LEVEL LONE-FOLDED {: d:^ :}
   d NULL-PTR = if false exit then
   d ITEM-KIND @ KIND-TRIPLE KIND-EQ ;

\ r, judged while columns cols were counted, forgets its bindings of them the
\ loop reads not; answers r's SQL width, n where it forgets none.
: LOOP-AFTER ( ^plan ^loop-reads ^VEC:vector<binding> ^relation n -- n )
   {: plan x:^ cols:^ r:^ width:n :}
   false cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      plan x var LOOP-LIVE? 0= if
         plan r RELATION-BINDINGS @ var FIND-PLACE -1 > if
            plan r var FORGET drop true
         then
      then
   loop if r RELATION-BINDINGS @ SQL-WIDTH else width then ;

\ Joins the union item into r by arms, with the union's columns read off the
\ branches: r reads the arms' UNION ALL, under the last union's arms alias
\ where it has one, own columns first, less settled ones; screen: the union's
\ record, else -1.
: DISTRIBUTE ( ^plan ^item ^VEC:vector<binding> ^VEC:vector<relation>
      ^relation last-union n -- last-union )
   {: plan it:^ cols:^ bs:^ r:^ last:last-union screen:n :}
   plan GROUP-FILTERS LEN {: had:n :}
   plan r plan GROUP-FILTERS +EARLY-FILTERS  plan r SETTLE-WHERE
   plan LOOP-READS {: x:^ :}
   \ Only an early FILTER compiles a group between unions; one moved changes
   \ the loop reads, found afresh then; else only the last union's columns die.
   last MATCH last-union
      other OF plan x r LOOP-BEFORE ENDOF
      arms OF 2drop
         plan GROUP-FILTERS LEN had <> if
            plan x r LOOP-BEFORE r RELATION-BINDINGS @ SQL-WIDTH
         else plan x x LOOP-READS-COLS @ r x LOOP-READS-WIDTH @ LOOP-AFTER then
         x LOOP-READS-WIDTH !
      ENDOF
   ;MATCH
   plan LONE-SCAN? if CTE-AS-INLINED else CTE-AS-MATERIALIZED then
   {: as:cte-as :}
   plan r as last HOIST {: cte:^ hoisted:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan cols r SHARED {: shared:^ :}
   plan bs shared LEADERS {: lead:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   \ A column a branch leaves unbound is NULL in its arm; one the CTE binds
   \ is the CTE's, which a branch binding it meets.
   plan plan WORK-AL plan WORK-AL NEW-TRANSIENT bs COLUMNS-IN
   {: added:^ :}
   plan x it added LOOP-UNREAD
   plan scope added SETTLED {: done :}
   plan scope added DROP-MET
   plan bs lead cte hoisted shared added screen ARMS-TABLE {: t:^ rec:n :}
   plan NEW-SQL {: from:^ :}
   \ r's width before the arms' columns join.
   last MATCH last-union
      other OF
         plan t from +AS dup plan swap scope RELABEL scope SQL-WIDTH
      ENDOF
      arms OF drop {: was:str :} plan +READ t from was +AS-OF was
         x LOOP-READS-WIDTH @
      ENDOF
   ;MATCH {: alias:str before:n :}
   added VEC:COUNT 0 ?do
      scope VEC:PUSH {: o:^ :} plan o alias added i VEC:AT SET-COLUMN
      rec -1 > if plan o rec RECORD-COLUMN then
   loop
   from plan NEW-CLAUSE scope r INIT-RELATION 1 r +TABLES
   added SQL-WIDTH {: aw:n :}
   plan r done FORGET-ALL
   done MATCH nullable
      none OF before aw + ENDOF
      some OF drop r RELATION-BINDINGS @ SQL-WIDTH ENDOF
   ;MATCH x LOOP-READS-WIDTH !  cols x LOOP-READS-COLS !
   alias hoisted aw + LAST-UNION-ARMS work mark ARENA:CUT ;

\ Whether bs binds always each variable it shares with columns cols.
: SHARES-ALWAYS? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: plan cols:^ bs:^ :}
   cols VEC:COUNT 0= if true exit then
   plan bs FINDER {: f :}
   cols VEC:COUNT 0 ?do
      plan f bs cols i VEC:AT BINDING-VAR @ FIND-BY {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-ALWAYS? 0= if false unloop exit then
      then
   loop true ;

\ Whether bs shares the item's variables always and a branch reads one of
\ bs's keys; a generic key is a term, which a native binding reads by `in`.
\ An item of no columns shares none.
: PROBED-ALWAYS? ( ^plan ^item ^VEC:vector<binding> -- bool )
   {: plan it:^ bs:^ :}
   it ITEM-COLUMNS @ MATCH nullable
      none OF ENDOF
      some OF {: cols:^ :} plan cols bs SHARES-ALWAYS? 0= if false exit then
      ENDOF
   ;MATCH
   it ITEM-PROBES @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: xs:^ :}
   xs VEC:COUNT 0= if false exit then
   plan bs FINDER {: f :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT {: x:^ :}
      plan f bs x PROBE-VAR @ FIND-BY {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-SHAPE @ {: form:n :}
         form GENERIC = if true unloop exit then
         form 0< 0= if
            x PROBE-ROOTS @ plan form ROOT BIT-SET?
            if true unloop exit then
         then
      then
   loop false ;

\ Whether the item joins r by arms: never in a probed walk's steps, where
\ each row would read the arms' tables whole.
: DISTRIBUTED? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan STEPS-PROBED? if false exit then
   plan it DISTRIBUTABLE? 0= if false exit then
   plan it r RELATION-BINDINGS @ PROBED-ALWAYS? ;

\ The value code of test e on every pair of the scope, the outer rows
\ binding what the scope does not: V-UNSURE where no binding settles it.
: SETTLED-IN ( ^plan ^VEC:vector<binding> n -- n )
   {: plan scope:^ e:n :}
   plan TREE {: state :}
   state e OP-NOT OP? if plan scope state e NODE-A@ RECURSE NOT-TEST exit then
   state e OP-AND OP? state e OP-OR OP? or if
      plan scope state e NODE-A@ RECURSE plan scope state e NODE-B@ RECURSE
      state e OP-AND OP? if AND-TEST else OR-TEST then exit
   then
   plan e TEST-CALL {: call:n :}
   state e NODE-K N-CALL = state e OP-BOUND OP? and if e else call then
   {: at:n :}
   at 0= if V-UNSURE exit then
   state at 0 ARGUMENT@ {: v:n :}
   state v VARIABLE? 0= if V-UNSURE exit then
   plan v FOUND-VAR {: var:n :}
   var 0< if V-UNSURE exit then
   scope var FIND-VAR {: k:n :}
   k -1 > if scope k VEC:AT NULLABLE:SOME
   else plan plan PLAN-OUTER @ var BOUND-IN then
   MATCH nullable
      none OF call 0= if V-FALSE else V-ERROR then exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   b BINDING-ALWAYS? 0= if V-UNSURE exit then
   call 0= if V-TRUE exit then
   b BINDING-SHAPE @ {: shape:n :}
   shape 0< if V-UNSURE exit then
   plan e shape SHAPE-TEST$ ANSWER-CHOICE {: c:n :}
   c 1 = if V-TRUE exit then
   c 2 = if V-FALSE else V-UNSURE then ;

\ Whether conjunct e of a FILTER's `&&` chain is false or an error on every
\ pair of the scope.
: CONJUNCT-FAILS? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan scope:^ e:n :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan scope state e NODE-A@ RECURSE if true exit then
      plan scope state e NODE-B@ RECURSE exit
   then
   plan e TEST-VAR {: var:n :}
   var -1 > if scope var FIND-VAR else -1 then {: k:n :}
   k -1 > if
      scope k VEC:AT {: b:^ :}
      b BINDING-ALWAYS? b BINDING-TERM @ STR:LEN 0<> and if
         plan e b BINDING-TERM @ TERM-OUT? exit
      then
   then
   plan scope e SETTLED-IN {: c:n :}
   c V-FALSE = c V-ERROR = or ;

\ Whether the FILTERs are false or an error on each pair of the scope.
: FAILS-IN? ( ^plan ^VEC:vector<binding> nullable<VEC:vector<n>> -- bool )
   {: plan scope:^ list :}
   list MATCH nullable none OF false exit ENDOF some OF ENDOF ;MATCH
   {: filters:^ :}
   filters VEC:COUNT 0 ?do
      plan scope plan TREE filters i VEC:AT @ NODE-A@ CONJUNCT-FAILS?
      if true unloop exit then
   loop false ;

\ The arms' text, columns cols and rn, as a derived table of the pairs that
\ pass the other conjuncts where whole is set, the volatile where TESTS-PAIRS?.
: PASSED ( ^plan ^item ^rel ^VEC:vector<binding> bool -- ^rel )
   {: plan it:^ arms:^ cols:^ whole:bool :}
   plan it TESTS-PAIRS? {: pairs:bool :}
   whole it ITEM-FILTERS @ LEN 0<> and {: tests:bool :}
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT t arms +REL
   pairs tests or 0= if t s" )" +TEXT t exit then
   t s"  OFFSET 0)" +TEXT
   plan NEW-SQL {: out:^ :} plan NEW-CLAUSE {: where:^ :}
   out s" (SELECT * FROM " +TEXT
   plan t out +AS {: row:str :}
   plan row cols ALIASED {: scope:^ :}
   tests if plan scope it ITEM-FILTERS @ s" " where +FILTERS then
   pairs if plan scope it ITEM-FILTERS @ row where +FILTERS then
   plan out where +WHERE out s" )" +TEXT out ;

\ A materialized CTE for JOIN-MET to fill and list. The record is the
\ statement's, as a need may outlive the body of one r's own WITH holds.
: MET-CTE ( ^plan str -- ^cte )
   {: plan name:str :}
   plan ROW-FREE? if plan PLAN-STATEMENT @ else plan TEXTS then NEW-REL
   {: body:^ :}
   plan PLAN-STATEMENT @ TEXTS-AL @ name CTE-AS-MATERIALIZED false body
   NEW-CTE ;

\ r becomes met's rows UNION ALL all's UNMET rows, CTEs all of t and met of the
\ arms that pass, r's own where it reads an enclosing row; whole: no FILTER in arms.
: JOIN-MET ( ^plan ^item ^relation ^rel ^cte ^cte ^VEC:vector<relation>
      ^VEC:vector<str> bool -- )
   {: plan it:^ r:^ t:^ all:^ met:^ arms:^ nums:^ whole:bool :}
   r RELATION-BINDINGS @ {: cols:^ :}
   arms VEC:COUNT {: k:n :}
   plan all met cols UNMET {: un:^ :}
   plan arms un +RELATION
   plan it arms whole DROP-AFTER
   plan arms COLUMNS {: ucols:^ :}
   plan NEW-SQL {: mb:^ :}
   NULL-PTR k 0 ?do
      {: ch:^ :}
      plan mb arms i VEC:AT ucols nums i VEC:AT @ false i ch +BRANCH
   loop drop
   plan NEW-SQL {: mf:^ :}
   plan plan TEXTS met NAME-REL ucols mf +TABLE {: mcols:^ :}
   plan AL 0 [type] relation VEC:NEW {: outs:^ :}
   plan mf plan NEW-CLAUSE mcols RELATION-OF {: mr:^ :} 1 mr +TABLES
   plan outs mr +RELATION
   plan outs un +RELATION
   plan it mb ucols whole PASSED {: pass:^ :}
   all CTE-BODY @ t +REL met CTE-BODY @ pass +REL
   plan ROW-FREE? {: free:bool :}
   free if plan PLAN-CTES @ else plan SQL-AL NEW-CTES then {: cs:^ :}
   cs all +LIST-CTE cs met +LIST-CTE
   plan NEW-SQL {: u:^ :} free 0= if u cs CTES-FIRST @ +WITH then
   plan u outs ucols false +UNION-ALL
   plan NEW-SQL {: out:^ :}
   \ Free, the union reads no enclosing row, so it meets none.
   out s" (" +TEXT free if plan out -1 false +SCREEN else -1 then {: rec:n :}
   out u +REL out s" )" +TEXT
   plan NEW-SQL {: from:^ :}
   plan out ucols from +TABLE {: bound:^ :}
   rec -1 > if
      bound VEC:COUNT 0 ?do plan bound i VEC:AT rec RECORD-COLUMN loop
   then
   from plan NEW-CLAUSE bound r INIT-RELATION 1 r +TABLES ;

\ Adds to arms the ARMS-TABLE of the union's branches bs, of record screen,
\ over the CTE of width SQL columns under an alias, its WHERE the OPTIONAL's
\ FILTERs, and to nums its rn. By that WHERE's reach it settles the record
\ ARMS-TABLE opens, whose screen holds every arm, else the item's.
: +GROUPED-ARMS ( ^plan ^item ^VEC:vector<binding> ^relation
      ^VEC:vector<relation> ^cte n ^VEC:vector<relation> ^VEC:vector<str> n
      -- )
   {: plan it:^ cols:^ r:^ bs:^ cte:^ width:n arms:^ nums:^ screen:n :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan cols r SHARED {: shared:^ :}
   plan bs shared LEADERS {: lead:^ :}
   plan plan WORK-AL plan WORK-AL NEW-TRANSIENT bs COLUMNS-IN
   {: added:^ :}
   plan it added DROP-UNREAD
   plan scope added DROP-MET
   plan PLAN-SCREENS @ VEC:COUNT {: before:n :}
   plan bs lead cte width shared added screen ARMS-TABLE {: t:^ rec:n :}
   plan NEW-SQL {: from:^ :}
   plan t from +AS {: a:str :}
   plan plan AL a scope added VEC:COUNT ALIASED-IN {: occs:^ :}
   added VEC:COUNT 0 ?do
      occs VEC:PUSH {: o:^ :} plan o a added i VEC:AT SET-COLUMN
      rec -1 > if plan o rec RECORD-COLUMN then
   loop work mark ARENA:CUT
   plan from plan NEW-CLAUSE occs RELATION-OF {: g:^ :} 1 g +TABLES
   plan PLAN-FILTERING @ {: was :}  g NULLABLE:SOME plan PLAN-FILTERING !
   plan occs it ITEM-FILTERS @ s" " g RELATION-WHERE @ +FILTERS
   was plan PLAN-FILTERING !
   g RELATION-WHERE @ SUBPLAN-REACH {: far:reach :}
   plan PLAN-SCREENS @ VEC:COUNT {: after:n :}
   after before > if plan before after far SETTLE
   else plan it ITEM-FIRST-SCREEN @ it ITEM-END-SCREEN @ far SETTLE then
   plan arms g +RELATION
   plan TREE a s" .rn" JOIN$ nums VEC:PUSH ! ;

\ The OPTIONAL's group, of columns cols and no union's, becomes a union of it
\ alone; answers its branches and the item's columns.
: ONE-BRANCH
   ( ^plan ^item ^VEC:vector<binding> -- ^branches ^VEC:vector<binding> )
   {: plan it:^ cols:^ :}
   it ITEM-WHERE @ MATCH nullable
      none OF
         plan NEW-SQL {: from:^ :}
         plan it ITEM-TABLE @ cols from +TABLE {: made:^ :}
         made NULLABLE:SOME it ITEM-COLUMNS !
         from it ITEM-TABLE ! plan NEW-CLAUSE dup NULLABLE:SOME it ITEM-WHERE !
         made
      ENDOF
      some OF cols ENDOF
   ;MATCH {: where:^ now:^ :}
   plan AL 0 [type] relation VEC:NEW {: bs:^ :}
   plan it ITEM-TABLE @ where now RELATION-OF {: b:^ :}
   it ITEM-TABLES @ 1 max b +TABLES plan bs b +RELATION
   plan AL bs BRANCH-SOURCE-KEPT NEW-BRANCHES
   dup NULLABLE:SOME it ITEM-BRANCHES !
   now ;

\ LeftJoin of a union, its arms grouped as a joined union's, else one per
\ branch, a branch's WHERE settling the item's screen records by its reach;
\ each joins CTE all of r, whose join a branch's own CTE would lose.
: BY-BRANCH ( ^plan ^item ^VEC:vector<binding> ^relation -- )
   {: plan it:^ own:^ r:^ :}
   plan r plan GROUP-FILTERS +EARLY-FILTERS  plan r SETTLE-WHERE
   plan it r DROP-BEFORE
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r s" row_number() OVER ()" +NUMBERED {: width:n :}
   t s" )" +TEXT
   r RELATION-BINDINGS @ {: cols:^ :}
   plan plan NEXT-ALIAS MET-CTE {: all:^ :}
   plan plan NAMING-ALIAS MET-CTE {: met:^ :}
   plan AL 0 [type] relation VEC:NEW {: arms:^ :}
   plan AL 0 [type] str VEC:NEW {: nums:^ :}
   it ITEM-BRANCHES @ MATCH nullable
      none OF plan it own ONE-BRANCH ENDOF
      some OF own ENDOF
   ;MATCH {: b:^ ics:^ :}
   plan b WRITE-KEPT
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF drop NULL-PTR ENDOF
      item OF drop plan OWN-REGION ENDOF
   ;MATCH {: rg:^ :}
   rg NULL-PTR <> if rg REGION-ALLOCATOR NEW-TRANSIENT else NULL-PTR then
   {: ts:^ :}
   plan b ts false BRANCHES-OF {: bs:^ :}
   bs VEC:COUNT 0 ?do plan bs i VEC:AT UNSUBSTITUTE loop
   plan ics r RELATION-BINDINGS @ SHARES-ALWAYS? {: grouped:bool :}
   grouped if
      plan it ics r bs all width arms nums b BRANCHES-SCREEN @
      +GROUPED-ARMS
   else
      bs VEC:COUNT 0 ?do
         plan NEXT-ALIAS {: c:str :}
         plan plan AL it ITEM-FILTERS @ bs i VEC:AT all c cols JOINED-BRANCH
         {: a:^ :}
         plan a RELATION-BINDINGS @ it ITEM-FILTERS @ FAILS-IN? 0= if
            plan it ITEM-FIRST-SCREEN @ it ITEM-END-SCREEN @
            a RELATION-WHERE @ SUBPLAN-REACH SETTLE
            plan arms a +RELATION
            plan TREE c s" .rn" JOIN$ nums VEC:PUSH !
         then
      loop
   then
   arms VEC:COUNT 0= if rg NULL-PTR <> if rg END-REGION then exit then
   plan it r t all met arms nums grouped 0= JOIN-MET
   rg NULL-PTR <> if rg END-REGION then ;

;package
