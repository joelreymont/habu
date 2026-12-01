\ A union joined by arms, and an OPTIONAL joined branch by branch.
\
\ An OPTIONAL whose group's solutions are a union's, each branch binding always
\ a variable the bindings so far bind always, joins
\ branch by branch, never as a rows union: the FROM becomes a UNION ALL, under a
\ materialized CTE of the bindings so far, each row numbered, of a materialized
\ CTE of each branch joined to it, the FILTERs in each join, and of its rows
\ whose number that CTE does not carry, so each branch is read once.
\ Where the bindings so far bind always each variable they share with the
\ union, that CTE is the branches' arms, grouped as a joined union's are
\ below, under the FILTERs. Each join meets the variables both sides
\ bind always by a strict `=`, which PostgreSQL can hash or merge;
\ a LEFT JOIN's ON meets a variable a branch leaves unbound by
\ `IS NULL OR`, which it tests row by row,
\ running the union once per row on the left.
\
\ A union joined by arms has the bindings so far as a CTE at the statement's
\ WITH and is a UNION ALL of arms: PostgreSQL plans each arm's join itself, an
\ index probe or a hash. The CTE's rows carry each pending FILTER whose
\ variables they bind always and that calls no RAND, UUID or STRUUID. An arm
\ joins the CTE to the branches of one FROM item that meet it alike: each shared
\ variable bound in all of them to one text in one shape, spread and always, or
\ to a constant in each, and at least one not to a constant. One branch is
\ `SELECT c.*, <columns> FROM <CTE> AS c CROSS JOIN <FROM> WHERE <its WHERE and
\ meet>`; several are `... CROSS JOIN LATERAL (VALUES (<ok>, <columns>), ...) AS
\ x(ok, ...) WHERE <meet> AND x.ok`, a row per branch, its ok the branch's WHERE
\ and its constants' tests of the CTE's row. The columns are the bindings the
\ branches add that something after the union reads. The CTE is at the WITH,
\ since one inside the union's derived table would stop PostgreSQL flattening
\ the union. Rows one item gives, a source read with no constant end, are
\ inlined with the FILTERs they carry, so PostgreSQL plans each arm's scan, in
\ parallel workers too; any others, several items' included, are materialized,
\ computed once, since inlined into each arm their joins are planned again there
\ and lose their index probes, though PostgreSQL then runs the arms in one
\ process.

require src/lib/sparql/parse.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/sparql/iri.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f

package SPARQL
private

\ Whether the scope binds always a variable bs binds always.
: ANCHORED? ( ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: scope:^ bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR {: k:n :}
      o BINDING-ALWAYS @ k -1 > and if
         scope k VEC:AT BINDING-ALWAYS @ if true unloop exit then
      then
   loop false ;

\ Whether every branch of the OPTIONAL's union group is ANCHORED? in the
\ scope: by a source union's always columns, else by a pass over its branches.
: BY-BRANCH? ( ^plan ^item ^VEC:vector<binding> -- bool )
   {: plan it:^ scope:^ :}
   it ITEM-BRANCHES @ {: bs:^ :} it ITEM-UNION-ITEM @ {: u:^ :}
   plan bs u BRANCH-COUNT 0= if false exit then
   u NULL-PTR <> if
      scope u ITEM-UNION-COLUMNS @ ANCHORED? if true exit then
   then
   plan bs u [: nip RELATION-BINDINGS @ scope swap ANCHORED? 0= ;] ANY-OF 0= ;

\ Appends branch b's FROM to from, and to where its WHERE, its meeting
\ with the scope and the FILTERs; the scope takes b's bindings.
: +MET-BRANCH ( ^plan ^VEC:vector<n> ^relation ^VEC:vector<binding> ^rel
      ^clause -- )
   {: plan filters:^ b:^ scope:^ from:^ where:^ :}
   b RELATION-FROM @ {: bf:^ :}
   bf EMPTY? 0= if
      from s"  CROSS JOIN " +SEP from bf +VIEW
   then
   plan where b RELATION-WHERE @ ABSORB
   plan scope b RELATION-BINDINGS @ where false MEET-ALL
   plan scope filters where +OPTIONAL-FILTERS ;

\ Branch b joined to CTE name of columns cols, under alias c, under the
\ FILTERs; the relation, WHERE and bindings of the allocator.
: JOINED-BRANCH ( ^plan ^ALLOC:allocator ^VEC:vector<n> ^relation str str
      ^VEC:vector<binding> -- ^relation )
   {: plan al:^ filters:^ b:^ name:str c:str cols:^ :}
   plan NEW-SQL {: from:^ :} plan al CLAUSE-IN {: where:^ :}
   plan TEXTS name TEXT-REL from c +AS-OF
   plan al c cols b RELATION-BINDINGS @ VEC:COUNT ALIASED-IN {: scope:^ :}
   plan filters b scope from where +MET-BRANCH
   al from where scope RELATION-IN ;

\ Whether b binds a variable of shared to a constant, which tests the
\ CTE's row alone.
: CONSTANT-SHARED? ( ^VEC:vector<binding> ^binding -- bool )
   {: shared:^ b:^ :}
   b BINDING-SHAPE @ KNOWN <> if false exit then
   shared b BINDING-VAR @ FIND-VAR -1 > ;

\ b's bindings met with a work-arena copy of head, the CTE's shared columns
\ under b's alias; ok takes b's WHERE and constant meets, where the rest.
: MET ( ^plan ^relation ^VEC:vector<binding> ^clause ^clause
      -- ^VEC:vector<binding> )
   {: plan b:^ head:^ ok:^ where:^ :}
   plan WORK-AL head VEC:COUNT b RELATION-BINDINGS @ VEC:COUNT +
   BINDINGS-IN {: scope:^ :}
   head VEC:COUNT 0 ?do head i VEC:AT scope COPY-BINDING loop
   plan ok b RELATION-WHERE @ ABSORB
   b RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: o:^ :}
      head o CONSTANT-SHARED? if ok else where then {: w:^ :}
      plan scope o w false MEET
   loop scope ;

\ Branch b MET under alias c of CTE name, over the CTE and b's FROM, its
\ WHERE the meet; and the shared columns under c. Work arena.
: LEAD-MET ( ^plan ^relation str str ^VEC:vector<binding> ^clause
      -- ^relation ^VEC:vector<binding> )
   {: plan b:^ name:str c:str shared:^ ok:^ :}
   plan NEW-SQL {: from:^ :}
   plan TEXTS name TEXT-REL from c +AS-OF
   from s"  CROSS JOIN " +TEXT from b RELATION-FROM @ +VIEW
   plan plan WORK-AL CLAUSE-IN {: where:^ :}
   plan plan WORK-AL c shared 0 ALIASED-IN {: head:^ :}
   plan b head ok where MET {: scope:^ :}
   plan ok where +READS
   plan WORK-AL from where scope RELATION-IN head ;

\ Branch b MET in the work arena with head, leader MET m's shared columns,
\ over m's FROM and WHERE, whose reads ok takes: by ONE-MEET? b's meet is m's.
: LED-MET ( ^plan ^relation ^relation ^VEC:vector<binding> ^clause
      -- ^relation )
   {: plan b:^ m:^ head:^ ok:^ :}
   m RELATION-WHERE @ {: meet:^ :}
   plan b head ok NULL-PTR MET {: scope:^ :}
   plan ok meet +READS
   plan WORK-AL m RELATION-FROM @ meet scope RELATION-IN ;

\ Appends clause ok as one condition, `true` for none.
: +OK ( ^plan ^rel ^clause -- )
   {: plan out:^ ok:^ :}
   out SQL-LEN {: len:n :} plan out ok +CLAUSE
   out SQL-LEN len = if out s" true" +SQL then ;

\ Appends `(<ok's +OK>, <cols as the union presents m>)`.
: +VALUES-ROW ( ^plan ^rel ^clause ^relation ^VEC:vector<binding> -- )
   {: plan out:^ ok:^ m:^ cols:^ :}
   out s" (" +SQL plan out ok +OK
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan m cols PRESENTED RELATION-BINDINGS @ {: vs:^ :}
   vs VEC:COUNT 0 ?do
      out s" , " +SQL
      vs i VEC:AT {: v:^ :} plan out v v BINDING-SHAPE @ +VALUE
   loop work mark ARENA:CUT out s" )" +SQL ;

\ Appends ` AS x(ok, <cols' names>)`.
: +VALUES-NAMES ( ^rel str ^VEC:vector<binding> -- )
   {: out:^ x:str cols:^ :}
   out s"  AS " +TEXT out x +TEXT out s" (ok" +SQL
   cols VEC:COUNT 0 ?do
      out s" , " +SQL out cols i VEC:AT BINDING-VAR @ +NAME
   loop out s" )" +SQL ;

\ The arm of group leader k under alias c of CTE name: the header's VALUES
\ form over k's MET bound to x's cols, each led MET cut after its row.
: GROUP-ARM ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n str str
      ^VEC:vector<binding> ^VEC:vector<binding> -- ^relation )
   {: plan bs:^ lead:^ k:n name:str c:str shared:^ cols:^ :}
   plan WORK-ARENA {: work:^ :}
   plan plan WORK-AL CLAUSE-IN {: ok:^ :}
   plan bs k VEC:AT name c shared ok LEAD-MET {: m:^ head:^ :}
   m RELATION-FROM @ {: from:^ :}
   from s"  CROSS JOIN LATERAL (VALUES " +TEXT
   plan from ok m cols +VALUES-ROW
   lead LEN k 1+ ?do
      lead i VEC:AT @ k = if
         from s" , " +SQL
         work ARENA:MARK {: mark:n :}
         plan plan WORK-AL CLAUSE-IN {: led:^ :}
         plan bs i VEC:AT m head led LED-MET {: e:^ :}
         plan from led e cols +VALUES-ROW
         work mark ARENA:CUT
      then
   loop from s" )" +SQL
   plan NEXT-ALIAS {: x:str :} from x cols +VALUES-NAMES
   plan NEW-SQL {: flag:^ :} flag x +SQL flag s" .ok" +SQL
   m RELATION-WHERE @ {: where:^ :} plan where flag +NAMED
   plan WORK-AL from where plan plan WORK-AL x cols 0 ALIASED-IN
   RELATION-IN ;

\ The outer rows, CTE name of columns cols, that meet no branch: those
\ whose row number rn no row of CTE met carries.
: UNMET ( ^plan str str ^VEC:vector<binding> -- ^relation )
   {: plan name:str met:str cols:^ :}
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan plan TEXTS name TEXT-REL cols from +TABLE-ALIAS {: scope:^ c:str :}
   plan NEXT-ALIAS {: m:str :}
   plan NEW-SQL {: v:^ :}
   v s" NOT EXISTS (SELECT 1 FROM " +SQL v met +SQL
   v s"  AS " +SQL v m +SQL v s"  WHERE " +SQL
   v m +SQL v s" .rn = " +SQL v c +SQL v s" .rn)" +SQL
   plan where v +CONDITION
   plan from where scope RELATION-OF ;

\ Whether the list binds variable n always.
: BINDS-ALWAYS? ( ^VEC:vector<binding> n -- bool )
   {: bs:^ var:n :}
   bs var FIND-VAR {: k:n :}
   k 0< if false exit then bs k VEC:AT BINDING-ALWAYS @ ;

\ Whether the node is a variable r binds always.
: BOUND? ( ^plan ^relation n -- bool )
   {: plan r:^ node:n :}
   plan node FOUND-VAR {: var:n :}
   var 0< if false exit then
   r RELATION-BINDINGS @ var BINDS-ALWAYS? ;

\ Whether each variable at or below node n is one r binds always.
: ALL-BOUND? ( ^plan ^relation n -- bool )
   {: plan r:^ top:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      state node VARIABLE? if
         plan r node BOUND? 0= if false exit then
      then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan r one RECURSE 0= if false exit then
      plan r two RECURSE 0= if false exit then
      plan r three RECURSE 0= if false exit then
      next
   repeat drop true ;

\ Applies to r's WHERE each of the filters whose variables r binds
\ always and that calls no RAND, UUID or STRUUID; keeps the others.
: +EARLY-FILTERS ( ^plan ^relation ^VEC:vector<n> -- )
   {: plan r:^ filters:^ :}
   plan TREE {: state :}
   0 filters VEC:COUNT 0 ?do
      filters i VEC:AT @ {: f:n :}
      state f NODE-A@ {: x:n :}
      state x VOLATILE? 0= plan r x ALL-BOUND? and if
         plan r RELATION-BINDINGS @ f r RELATION-WHERE @ +FILTER
      else f over filters swap VEC:AT ! 1+ then
   loop filters swap VEC:RESIZE ;

\ Appends to the plan's ctes r's solutions as a CTE written as given;
\ answers its name.
: HOIST ( ^plan ^relation cte-as -- str )
   {: plan r:^ as:cte-as :}
   plan NEXT-ALIAS {: name:str :}
   plan [: plan AL plan PLAN-CTES @ name as false plan r SUBSELECT drop +CTE ;]
      IN-STATEMENT name ;

\ r's bindings of the item's variables, in the work arena.
: SHARED ( ^plan ^item ^relation -- ^VEC:vector<binding> )
   {: plan it:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   plan WORK-AL 0 BINDINGS-IN {: list:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      cols b BINDING-VAR @ FIND-VAR -1 > if b list COPY-BINDING then
   loop list ;

\ Whether bindings a and o read one text in one shape, spread and
\ always alike.
: SAME-BINDING? ( ^plan ^binding ^binding -- bool )
   {: plan a:^ o:^ :}
   a BINDING-SHAPE @ o BINDING-SHAPE @ <> if false exit then
   a BINDING-ALWAYS @ o BINDING-ALWAYS @ xor if false exit then
   a BINDING-SPREAD @ o BINDING-SPREAD @ <> if false exit then
   plan PLAN-CURSORS @ a BINDING-SQL @ o BINDING-SQL @ REL= ;

\ Whether bindings a and o of one variable are both constants.
: CONSTANTS? ( ^binding ^binding -- bool )
   {: a:^ o:^ :}
   a BINDING-SHAPE @ KNOWN = o BINDING-SHAPE @ KNOWN = and ;

\ Whether one meet joins branches a and b to the CTE: each shared variable
\ SAME-BINDING? in both, at least one, or a constant in both.
: ONE-MEET? ( ^plan ^VEC:vector<binding> ^relation ^relation -- bool )
   {: plan shared:^ a:^ b:^ :}
   a RELATION-BINDINGS @ {: as:^ :} b RELATION-BINDINGS @ {: bs:^ :}
   false shared VEC:COUNT 0 ?do
      shared i VEC:AT BINDING-VAR @ {: var:n :}
      as var FIND-VAR {: x:n :} bs var FIND-VAR {: y:n :}
      x 0< y 0< or if drop false unloop exit then
      as x VEC:AT {: p:^ :} bs y VEC:AT {: q:^ :}
      p q CONSTANTS? 0= if
         plan p q SAME-BINDING? 0= if drop false unloop exit then
         drop true
      then
   loop ;

\ The first group leader before branch k that reads k's FROM item and is
\ k's ONE-MEET?, else k.
: LEADER ( ^plan ^VEC:vector<relation> ^VEC:vector<n>
      ^VEC:vector<binding> n -- n )
   {: plan bs:^ lead:^ shared:^ k:n :}
   plan PLAN-CURSORS @ {: cs:^ :}
   bs k VEC:AT {: b:^ :}
   k 0 ?do
      bs i VEC:AT {: a:^ :}
      lead i VEC:AT @ i = if
         cs a RELATION-FROM @ b RELATION-FROM @ REL=
         if plan shared a b ONE-MEET? if i unloop exit then then
      then
   loop k ;

\ The leader of each branch's group, in the work arena.
: LEADERS ( ^plan ^VEC:vector<relation> ^VEC:vector<binding>
      -- ^VEC:vector<n> )
   {: plan bs:^ shared:^ :}
   plan WORK-AL bs VEC:COUNT [type] n VEC:NEW {: lead:^ :}
   bs VEC:COUNT 0 ?do
      plan bs lead shared i LEADER lead i VEC:AT !
   loop lead ;

\ How many branches the group branch k leads holds.
: GROUP-SIZE ( ^VEC:vector<n> n -- n )
   {: lead:^ k:n :}
   0 lead LEN 0 ?do lead i VEC:AT @ k = if 1+ then loop ;

\ How many branches lead their group.
: GROUP-COUNT ( ^VEC:vector<n> -- n )
   {: lead:^ :}
   0 lead LEN 0 ?do lead i VEC:AT @ i = if 1+ then loop ;

\ The arm of the group branch k leads, under alias c of CTE name: a branch
\ alone joined to it, several a GROUP-ARM. Work arena.
: ARM ( ^plan ^VEC:vector<relation> ^VEC:vector<n> n str str
      ^VEC:vector<binding> ^VEC:vector<binding> -- ^relation )
   {: plan bs:^ lead:^ k:n name:str c:str shared:^ cols:^ :}
   lead k GROUP-SIZE 1 = if
      plan plan WORK-AL INDEXES bs k VEC:AT name c shared JOINED-BRANCH
   else plan bs lead k name c shared cols GROUP-ARM then ;

\ The arms' UNION ALL as a derived table, one group's ARM built, written and
\ cut at a time: each arm every column of the CTE under its alias, then cols.
: ARMS-TABLE ( ^plan ^VEC:vector<relation> ^VEC:vector<n> str
      ^VEC:vector<binding> ^VEC:vector<binding> -- ^rel )
   {: plan bs:^ lead:^ name:str shared:^ cols:^ :}
   plan lead GROUP-COUNT TAKE-ALIASES {: first:n :}
   plan WORK-ARENA {: work:^ :}
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT
   NULL-PTR first lead LEN 0 ?do
      lead i VEC:AT @ i = if
         {: ch:^ g:n :}
         g first <> if out s"  UNION ALL " +TEXT then
         plan g ALIAS-AT {: c:str :}
         work ARENA:MARK {: mark:n :}
         plan bs lead i name c shared cols ARM {: a:^ :}
         plan out a c cols ch +ARM {: nc:^ :}
         work mark ARENA:CUT nc g 1+
      then
   loop drop drop out s" )" +TEXT out ;

\ The substitution's binding of the end when it binds it always, else
\ NULL-PTR.
: OUTER-ALWAYS ( ^plan n -- ^binding )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if NULL-PTR exit then
   plan plan PLAN-OUTER @ plan node VAR LOOKUP {: b:^ :}
   b NULL-PTR = if b exit then
   b BINDING-ALWAYS @ if b else NULL-PTR then ;

\ Whether the end's value is given: a constant, or a variable the
\ substitution binds always.
: GIVEN? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if true exit then
   plan node OUTER-ALWAYS NULL-PTR <> ;

: DRIVER? ( ^item -- bool )
   {: it:^ :}
   it ITEM-MODE @ 0= it ITEM-UNION @ 0= and ;

\ The level's one folded item, else NULL-PTR.
: LONE-FOLDED ( ^level -- ^item )
   LEVEL-ITEMS @ {: items:^ :}
   NULL-PTR items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ if
         dup NULL-PTR <> if drop NULL-PTR unloop exit then
         drop x
      then
   loop ;

\ Whether the group's relation holds one item alone: a source read, no
\ end given.
: LONE-SCAN? ( ^plan -- bool )
   {: plan :}
   plan TOP-LEVEL LONE-FOLDED {: d:^ :}
   d NULL-PTR = if false exit then
   d DRIVER? 0= if false exit then
   d FIRST-LIVE 0< if false exit then
   plan TREE {: state :}
   d ITEM-NODE @ {: triple:n :}
   plan state triple NODE-A@ GIVEN?
   plan state triple NODE-C@ GIVEN? or 0= ;

\ Joins the union item into r by arms, with the union's columns read off the
\ branches: r reads the arms' UNION ALL, own columns first, less settled ones.
: DISTRIBUTE ( ^plan ^item ^VEC:vector<relation> ^relation -- )
   {: plan it:^ bs:^ r:^ :}
   plan r plan GROUP-FILTERS +EARLY-FILTERS
   plan it r DROP-BEFORE
   plan LONE-SCAN? if CTE-AS-INLINED else CTE-AS-MATERIALIZED then
   {: as:cte-as :}
   plan r as HOIST {: name:str :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it r SHARED {: shared:^ :}
   plan bs shared LEADERS {: lead:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   \ Each branch binds every variable of the triple, and a MET one the CTE
   \ does not share as its branch does: the meet copies it.
   plan plan WORK-AL bs COLUMNS-IN {: cols:^ :}
   plan it cols DROP-UNREAD
   plan scope cols SETTLED {: done:^ :}
   scope cols DROP-MET
   plan bs lead name shared cols ARMS-TABLE {: t:^ :}
   plan NEW-SQL {: from:^ :}
   plan t from +AS {: alias:str :}
   plan alias scope RELABEL
   cols VEC:COUNT 0 ?do
      plan scope VEC:PUSH alias cols i VEC:AT SET-COLUMN
   loop
   from plan NEW-CLAUSE scope r INIT-RELATION
   r done FORGET-ALL work mark ARENA:CUT ;

\ Whether r binds always each variable it shares with the item.
: SHARES-ALWAYS? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      bs cols i VEC:AT BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-ALWAYS @ 0= if false unloop exit then
      then
   loop true ;

\ r becomes `(WITH name AS MATERIALIZED (t), met AS MATERIALIZED (<arms,
\ numbered by nums>) <met's rows> UNION ALL <name's UNMET rows>)`.
: JOIN-MET ( ^plan ^item ^relation ^rel str str ^VEC:vector<relation>
      ^VEC:vector<str> -- )
   {: plan it:^ r:^ t:^ name:str met:str arms:^ nums:^ :}
   r RELATION-BINDINGS @ {: cols:^ :}
   arms VEC:COUNT {: k:n :}
   plan name met cols UNMET {: un:^ :}
   plan arms un +RELATION
   plan it arms DROP-AFTER
   plan arms COLUMNS {: ucols:^ :}
   plan NEW-SQL {: mb:^ :}
   mb s" (" +TEXT
   NULL-PTR k 0 ?do
      {: ch:^ :}
      i 0<> if mb s"  UNION ALL " +TEXT then
      plan mb arms i VEC:AT ucols nums i VEC:AT @ false ch +BRANCH
   loop drop mb s" )" +TEXT
   plan NEW-SQL {: mf:^ :}
   plan plan TEXTS met TEXT-REL ucols mf +TABLE {: mcols:^ :}
   plan AL 0 [type] relation VEC:NEW {: outs:^ :}
   plan outs plan mf plan NEW-CLAUSE mcols RELATION-OF +RELATION
   plan outs un +RELATION
   plan SQL-AL NEW-CTES {: ws:^ :}
   plan SQL-AL ws name CTE-AS-MATERIALIZED false t +CTE
   plan SQL-AL ws met CTE-AS-MATERIALIZED false mb +CTE
   plan NEW-SQL {: u:^ :}
   ws CTES-FIRST @ u REL-WITH !
   plan u outs ucols false +UNION-ALL
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT out u +REL out s" )" +TEXT
   plan NEW-SQL {: from:^ :}
   plan out ucols from +TABLE {: bound:^ :}
   from plan NEW-CLAUSE bound r INIT-RELATION ;

\ Adds to arms the ARMS-TABLE of the union's branches bs over CTE name
\ under an alias, its WHERE the OPTIONAL's FILTERs, and to nums its rn.
: +GROUPED-ARMS ( ^plan ^item ^relation ^VEC:vector<relation> str
      ^VEC:vector<relation> ^VEC:vector<str> -- )
   {: plan it:^ r:^ bs:^ name:str arms:^ nums:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it r SHARED {: shared:^ :}
   plan bs shared LEADERS {: lead:^ :}
   plan plan WORK-AL bs COLUMNS-IN {: added:^ :}
   plan it added DROP-UNREAD
   scope added DROP-MET
   plan bs lead name shared added ARMS-TABLE {: t:^ :}
   plan NEW-SQL {: from:^ :}
   plan t from +AS {: a:str :}
   plan plan AL a scope added VEC:COUNT ALIASED-IN {: occs:^ :}
   added VEC:COUNT 0 ?do
      plan occs VEC:PUSH a added i VEC:AT SET-COLUMN
   loop work mark ARENA:CUT
   plan NEW-CLAUSE {: where:^ :}
   plan occs it ITEM-FILTERS @ where +OPTIONAL-FILTERS
   plan arms plan from where occs RELATION-OF +RELATION
   plan TREE a s" .rn" JOIN$ nums VEC:PUSH ! ;

\ LeftJoin of a union, its arms grouped as a joined union's, else one per
\ branch; each joins CTE name of r, whose join a branch's own CTE would lose.
: BY-BRANCH ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   plan r plan GROUP-FILTERS +EARLY-FILTERS
   plan it r DROP-BEFORE
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r s" row_number() OVER ()" +NUMBERED t s" )" +TEXT
   r RELATION-BINDINGS @ {: cols:^ :}
   plan NEXT-ALIAS {: name:str :} plan NEXT-ALIAS {: met:str :}
   plan AL 0 [type] relation VEC:NEW {: arms:^ :}
   plan AL 0 [type] str VEC:NEW {: nums:^ :}
   it ITEM-UNION-ITEM @ {: u:^ :}
   u NULL-PTR <> if
      plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   else NULL-PTR then {: rg:^ :}
   rg NULL-PTR <> if rg REGION-ALLOCATOR NEW-TRANSIENT else NULL-PTR then
   {: ts:^ :}
   plan it ITEM-BRANCHES @ u ts BRANCHES-OF {: bs:^ :}
   plan it r SHARES-ALWAYS? if
      plan it r bs name arms nums +GROUPED-ARMS
   else
      bs VEC:COUNT 0 ?do
         plan NEXT-ALIAS {: c:str :}
         plan plan AL it ITEM-FILTERS @ bs i VEC:AT name c cols JOINED-BRANCH
         {: a:^ :}
         plan arms a +RELATION
         plan TREE c s" .rn" JOIN$ nums VEC:PUSH !
      loop
   then
   plan it r t name met arms nums JOIN-MET
   rg NULL-PTR <> if rg END-REGION then ;

;package
