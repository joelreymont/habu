\ A group's members as items: closed groups, union flattening, GRAPH,
\ OPTIONAL, MINUS, BIND, VALUES and path expansion.
\
\ A nested group, and a GRAPH of a named graph's IRI, with no OPTIONAL, MINUS
\ or BIND directly in it, and no FILTER there but one over variables its
\ triples name with no EXISTS or volatile call, adds its items to its
\ parent's and its FILTERs to the parent's level, join being associative:
\ such a FILTER holds of a joined row as of the group's row in it. So does a
\ nested group that is the only pattern of the group being folded (not an
\ OPTIONAL's) or of such a nested group, its FILTERs joining the parent's:
\ Filter(F2, Join(Z, Filter(F1, P))) is Filter(F1 && F2, P). Any other
\ nested group is a derived table.
\
\ In the group an EXISTS call compiles, a FILTER that is one positive EXISTS
\ adds that call's group's items and FILTERs in its place, and so does such
\ a FILTER of a group added, where neither group calls anything volatile,
\ the call's group holds only FILTERs and triples, each of no path or a
\ walk, each variable its triples or those of such FILTERs in it name is
\ bound by a triple of the parent or named nowhere else in it, and each such
\ blank node is named nowhere else in it. Only existence is read, so
\ EXISTS{A FILTER EXISTS{B}} is EXISTS{A B}, and no other part of A reads a
\ value B alone binds. PostgreSQL plans a nest of sub-SELECTs in memory that
\ grows with the square of its depth; one group it plans in linear memory.
\ A B of no walk merges only where a FILTER of its own holds an EXISTS as a
\ conjunct, not under `||` or `!`: merging B then removes a level PostgreSQL
\ would plan. Such a B holding none stays an EXISTS, which PostgreSQL probes
\ once per row of A and stops at the first match, where joined it would read
\ every match. A B holding a walk merges, nesting an EXISTS or not, only
\ into the group ONCE+ compiles, unsubstituted, and only where each `*` or
\ `?` of B between two variables or blank nodes has an end a triple of A
\ names: from a term the EXISTS substitutes such a walk answers the term at
\ length zero, graph node or not, where joined it answers only nodes.
\
\ UNION being associative, a branch of a chain of UNIONs that is itself only
\ a UNION, a path that is one or a GRAPH, alone in its group or in nested
\ groups, adds its branches to the chain in its place: a GRAPH those of its
\ group in each graph it reads, its variable bound to the graph. A GRAPH that
\ is an item is such a chain. Where the chain is all that a query's WHERE
\ holds, a GRAPH of a variable keeps a table per graph instead: a grouped
\ query groups each apart, the variable being one constant there.
\
\ A FILTER's or HAVING's conjunct that calls RAND, UUID or STRUUID is tested
\ in the WHERE over a stand of the group's solutions: beside a join PostgreSQL
\ would test one that reads a single table at its scan, once for every solution
\ a row is in. It may rerun a derived table per row it joins, so where anything
\ joins the solutions kept, they are read through a materialized CTE. In an
\ EXISTS the test also reads the enclosing row.
\
\ Where a union's counts merge per FROM item, a branch whose solutions are
\ another union's with constants added, such as GRAPH's
\ variable bound to its graph, counts as that union's branches, each
\ binding the constants.
\
\ A one-variable VALUES of distinct untyped terms whose variable ends no
\ walk, or a VALUES with no rows, as its first variable's, meets an item of
\ its group before it, or after it with no OPTIONAL, MINUS or BIND between.
\ Of each variable's such VALUES in the group, the first that a GRAPH of the
\ variable meets picks: each GRAPH of the variable in the group reads only
\ the named graphs it lists, one the store lacks adding no branch, and one
\ with rows joins no table: GRAPH binds the variable always and the terms
\ are distinct, so the join is that restriction; one with no rows joins its
\ empty table. Else one with rows that a triple reading the variable through
\ records of one source meets is `?v IN (terms)`, unless it opens, FILTERs
\ aside, a group whose items no other's take, the substitution leaves its
\ variable unbound and the triples right after it do not read the variable:
\ then it joins as its table.
\
\ A one-row VALUES in a SELECT's WHERE, not nested in it, writes no column
\ for a variable that no node but the SELECT's projection names: the
\ projection writes the cell, its parameter, in its place, and UNDEF leaves
\ the variable unbound. PostgreSQL plans each column at every step it
\ passes; a constant read once is not copied. With no column left, the
\ VALUES adds no item: one empty solution is the identity of a join.
\
\ An OPTIONAL's group with a FROM item and no union's branches joins as its
\ FROM, in parentheses when it holds several items, its WHERE in the ON,
\ unless it meets a maybe variable in a lateral (emit-fold.f); any other is
\ a derived table, unless its union's branches join branch by branch. Each
\ constant it binds always, and each of its BINDs' values but a
\ copy of a column it binds always, unless already NULL wherever that FROM's
\ columns are, is NULL on the rows the LEFT JOIN extends: a constant `CASE
\ WHEN c IS NOT NULL THEN constant END`, c a column of that FROM it binds
\ always, where that CASE is short enough to copy into each read; any other a
\ column of a lateral table on that FROM. One-row laterals in a chain of
\ explicit joins grow PostgreSQL's planning memory with the cube of their
\ number.
\
\ A triple whose verb is a path expands before shape inference: `^p`
\ swaps subject and object, `p/q` is two triples joined on a fresh
\ variable, which no column carries once both are folded, `p|q|r` one
\ UNION of its members, however `|` nests; `!(...)` matches the sources
\ whose predicate is none of its IRIs, its inverse members with subject
\ and object swapped, a UNION when it has both, and a member's such UNION
\ is part of its `|`'s.

require src/lib/sparql/store.f
require src/lib/sparql/parse.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/pattern.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/region.f
require src/lib/adt/option.f
require src/lib/hashmap.f
require src/lib/fmt.f
require src/lib/sparql/iri.f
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

package SPARQL
private

\ A source union item's branches as BRANCHES builds them, one at a time:
\ its live records, the row records of each rows union folded into it and
\ the bindings they take room for, and the records it reads `rows` F by.
STRUCTURE runs DERIVE addr
   FIELD item ^item
   FIELD recs ^VEC:vector<n>
   FIELD joined ^VEC:vector<^VEC:vector<n>>
   FIELD more n
   FIELD rows ^VEC:vector<n>
;STRUCTURE

\ What a leaf's scan reads: a FROM, its first FROM item's table, empty where
\ unknown, and whether it joins more than one.
STRUCTURE scan DERIVE addr
   FIELD rel ^rel  FIELD table str  FIELD joined bool
;STRUCTURE

\ A branch of a union, as FLAT lists it; the constants the branch carrying it
\ adds, NULL-PTR for none; its scan.
STRUCTURE leaf DERIVE addr
   FIELD branch ^relation  FIELD constants ^VEC:vector<binding>
   FIELD scan ^scan
   \ Where the leaf reads a `rows` F: its triple and the records BRANCHES
   \ reads F by, its F branch built anew by FORM; else NULL-PTR.
   FIELD triple ^item  FIELD pool ^VEC:vector<n>
   \ Where FORM builds its branch anew from a source union item: the item's
   \ runs and the branch's first record among them, its branch NULL-PTR;
   \ else NULL-PTR.
   FIELD runs ^runs  FIELD first n
;STRUCTURE

\ The group before its FILTERs, and the FILTERs; with any, the union tables
\ it reads whole are written, since a FILTER leaves its solutions no union's.
: FILTERED-GROUP ( ^plan n nullable<VEC:vector<item>>
      -- ^relation ^VEC:vector<n> )
   {: plan group:n given :}
   plan group given GROUP-SQL {: r:^ filters:^ :}
   filters VEC:COUNT 0<> if
      plan r WRITE-WHOLE NULLABLE:NONE r RELATION-BRANCHES !
   then r filters ;

\ Whether the level's group has a pattern beside its cell's that can add rows.
: ROWS-BESIDE? ( ^syntax ^level -- bool )
   {: state l:^ :}
   l LEVEL-CELL @ {: cell:n :}
   state l LEVEL-NODE @ NODE-A@ begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-K {: k:n :}
      list cell <> k N-FILTER <> and k N-BIND <> and k N-MINUS <> and
      if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether a pattern around the compiling groups or a trailing VALUES joins them;
\ an EXISTS reads the enclosing row, so runs per solution; a slice is in a CTE.
: JOINS-MORE? ( ^plan -- bool )
   {: plan :}
   plan TREE {: state :} plan PLAN-LEVELS @ {: ls:^ :}
   false ls VEC:COUNT 0 ?do
      ls i VEC:AT {: l:^ :} l LEVEL-NODE @ {: node:n :}
      l LEVEL-KIND @ MATCH edge
         group OF state l ROWS-BESIDE? or ENDOF
         minus OF ENDOF
         exists OF drop false ENDOF
         semi OF drop false ENDOF
         steps OF ENDOF
         select OF
            state node SLICED? 0= and  state node QUERY-VALUES@ 0<> or
         ENDOF
      ;MATCH
   loop ;

\ r keeps the solutions passing the FILTERs, or with grouped its HAVING, the
\ volatile ones as the file header says; a WHERE false before them empties r.
: TESTED ( ^plan ^relation ^VEC:vector<n> bool -- )
   {: plan r:^ filters:^ grouped:bool :}
   \ Under an empty marker level the scan counts only what reads r after the
   \ FILTERs.
   plan EDGE-GROUP 0 plan AL 0 [type] item VEC:NEW NULLABLE:SOME
   NULLABLE:NONE PUSH-LEVEL
   plan NULL-PTR r filters NAME-REREAD  plan POP-LEVEL
   filters NULLABLE:SOME {: fs :}
   plan PLAN-FILTERING @ {: was :}  r NULLABLE:SOME plan PLAN-FILTERING !
   plan r RELATION-BINDINGS @ fs s" " r RELATION-WHERE @ +FILTERS
   plan r RELATION-WHERE @ HOLDS-FALSE? if true r RELATION-EMPTY!
   else plan TREE fs ANY-VOLATILE? if
      plan r filters DROP-OUTSIDE  plan r grouped AS-STAND {: row:str :}
      plan r RELATION-BINDINGS @ fs row r RELATION-WHERE @ +FILTERS
      plan JOINS-MORE? if plan r grouped MATERIALIZED then
   then then
   was plan PLAN-FILTERING ! ;

\ The group with its FILTERs on all its bindings, settling by its WHERE's reach
\ the records it opened; an empty group compiles no FILTER.
: CLOSED ( ^plan n nullable<VEC:vector<item>> -- ^relation )
   {: plan group:n given :}
   plan PLAN-SCREENS @ VEC:COUNT {: first:n :}
   plan group given FILTERED-GROUP {: r:^ filters:^ :}
   r RELATION-EMPTY? if r exit then
   plan r filters false TESTED
   plan first plan PLAN-SCREENS @ VEC:COUNT r RELATION-WHERE @ SUBPLAN-REACH
   SETTLE r ;

\ The group without its FILTERs, which an OPTIONAL's ON applies, leaving the
\ ON to settle by its reach the records the group opened.
: UNTESTED ( ^plan n nullable<VEC:vector<item>> -- ^relation )
   {: plan group:n given :} plan group given GROUP-SQL drop ;

\ A copy of the columns in the allocator: a sql rel not lasting the compile
\ in the texts, a spread copied, no VALUES keys, the rest as is.
: COPY-COLUMNS ( ^VEC:vector<binding> ^ALLOC:allocator ^texts
      -- ^VEC:vector<binding> )
   {: cols:^ al:^ ts:^ :}
   al cols VEC:COUNT BINDINGS-IN {: copy:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT copy COPY-BINDING copy LAST {: b:^ :}
      NULLABLE:NONE b BINDING-DATA !
      b BINDING-SQL @ {: sql:^ :}
      sql LASTING? 0= if
         ts NEW-REL {: v:^ :} v sql +REL v b BINDING-SQL !
      then
      b BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF al swap COPY-SPREAD NULLABLE:SOME b BINDING-SPREAD ! ENDOF
      ;MATCH
   loop copy ;

\ A copy of bs in the allocator with room for n bindings; spreads and
\ VALUES keys copied, rels and slots shared.
: COPY-BINDINGS ( ^VEC:vector<binding> ^ALLOC:allocator n
      -- ^VEC:vector<binding> )
   {: bs:^ al:^ n:n :}
   al n BINDINGS-IN {: copy:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT copy COPY-BINDING copy LAST {: b:^ :}
      b BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF al swap COPY-SPREAD NULLABLE:SOME b BINDING-SPREAD ! ENDOF
      ;MATCH
      b BINDING-DATA @ MATCH nullable
         none OF ENDOF
         some OF al swap COPY-DATA NULLABLE:SOME b BINDING-DATA ! ENDOF
      ;MATCH
   loop copy ;

\ A relation of the allocator: r's FROM and flags, copies of its WHERE and
\ bindings; all its FILTERs and its EXISTS read, none of the rest of r.
: COPY-FILTERED ( ^ALLOC:allocator ^relation -- ^relation )
   {: al:^ r:^ :}
   al r RELATION-WHERE @ COPY-CLAUSE {: where:^ :}
   r RELATION-BINDINGS @ {: rb:^ :}
   rb al rb VEC:COUNT COPY-BINDINGS {: bs:^ :}
   al r RELATION-FROM @ where bs RELATION-IN {: c:^ :}
   r RELATION-FLAGS c@ c RELATION-FLAGS c! r c TABLES-TO c ;

\ The item's columns; a carrier's, its head's.
: HEAD-COLUMNS ( ^item -- nullable<VEC:vector<binding>> )
   {: it:^ :}
   it ITEM-TRAIL @ MATCH nullable
      none OF it ITEM-COLUMNS @ ENDOF
      some OF 0 VEC:AT ITEM-COLUMNS @ ENDOF
   ;MATCH ;

\ to, maybe from, gets from's table, subject and lasting trail, and copies in
\ al its WHERE, FILTERs and cols, with room kept for a scope that adopts them.
: COPY-FIELDS ( ^ALLOC:allocator ^item nullable<VEC:vector<binding>> ^item
      -- )
   {: al:^ from:^ cols:nullable<VEC:vector<binding>> to:^ :}
   from ITEM-WHERE @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF al swap COPY-CLAUSE NULLABLE:SOME ENDOF
   ;MATCH to ITEM-WHERE !
   cols MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: bs:^ :} bs al bs VEC:CAP COPY-BINDINGS NULLABLE:SOME ENDOF
   ;MATCH to ITEM-COLUMNS !
   from ITEM-FILTERS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF al swap [type] n COPY-VEC NULLABLE:SOME ENDOF
   ;MATCH to ITEM-FILTERS !
   from ITEM-TABLE @ to ITEM-TABLE ! from ITEM-SUBJECT @ to ITEM-SUBJECT !
   from ITEM-TABLES @ to ITEM-TABLES !
   from ITEM-WHOLE @ to ITEM-WHOLE !
   from ITEM-TRAIL @ to ITEM-TRAIL ! ;

\ to gets every field of from, its WHERE, FILTERs, choices and columns
\ copied in al; a carrier's columns are its head's, already lasting.
: LASTING-STEP ( ^ALLOC:allocator ^item ^item -- )
   {: al:^ from:^ to:^ :}
   from @ to !
   from ITEM-TRAIL @ MATCH nullable
      none OF al from from ITEM-COLUMNS @ to COPY-FIELDS ENDOF
      some OF
         0 VEC:AT ITEM-COLUMNS @ {: head :}
         al from NULLABLE:NONE to COPY-FIELDS  head to ITEM-COLUMNS !
      ENDOF
   ;MATCH
   al from ITEM-CHOICES @ [type] choice COPY-VEC to ITEM-CHOICES ! ;

\ COPY-FIELDS with from's columns.
: COPY-OPTIONAL ( ^ALLOC:allocator ^item ^item -- )
   {: al:^ from:^ to:^ :} al from from ITEM-COLUMNS @ to COPY-FIELDS ;

\ A nested group as a derived table, its FILTERs only where tested, with
\ its columns, tables and emptiness; the frame ends once they are copied.
: GROUP-FRAME ( ^plan n ^VEC:vector<item> bool
      -- ^rel ^VEC:vector<binding> n bool )
   {: plan group:n given:^ tested:bool :}
   plan PLAN-REGION @ {: enclosing :}
   plan PLAN-LEAF-REGION @ {: outer :}
   plan NESTED-REGION {: rg:^ :} plan outer REGION-IN {: lr:^ :}
   plan AL {: al:^ :} plan PLAN-LEAVES @ {: leaves:^ :}
   plan PLAN-MERGES @ VEC:COUNT {: merges:n :}
   rg REGION-ALLOCATOR plan PLAN-AL !
   lr REGION-ALLOCATOR NEW-FRAMED plan PLAN-LEAVES !
   rg NULLABLE:SOME plan PLAN-REGION ! lr NULLABLE:SOME plan PLAN-LEAF-REGION !
   plan group given NULLABLE:SOME tested if CLOSED else UNTESTED then
   {: r:^ :}
   r RELATION-EMPTY? {: empty:bool :}
   empty if plan NEW-SQL r RELATION-BINDINGS @
   else plan r WRITE-WHOLE plan r SUBSELECT then {: t:^ cols:^ :}
   r RELATION-TABLES @ {: tables:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: wal:^ :}
   cols wal wal NEW-TRANSIENT COPY-COLUMNS {: kept:^ :}
   al plan PLAN-AL ! leaves plan PLAN-LEAVES ! enclosing plan PLAN-REGION !
   outer plan PLAN-LEAF-REGION !
   plan merges CUT-MERGES
   lr END-REGION rg END-REGION
   kept al leaves COPY-COLUMNS {: copy:^ :}
   work mark ARENA:CUT
   t copy tables empty ;

\ Adds a copy of r, not statically empty, to the branches.
: +RELATION ( ^plan ^VEC:vector<relation> ^relation -- )
   {: plan branches:^ r:^ :}
   branches VEC:PUSH {: c:^ :}
   r RELATION-FROM @ r RELATION-WHERE @ r RELATION-BINDINGS @
   c INIT-RELATION
   r RELATION-TABLE @ c RELATION-TABLE !
   r RELATION-BRANCHES @ c RELATION-BRANCHES !
   r RELATION-JOINED? c RELATION-JOINED!
   r RELATION-PARENS? c RELATION-PARENS!
   r RELATION-MET? c RELATION-MET!
   r RELATION-SUBSTITUTED? c RELATION-SUBSTITUTED!
   r c TABLES-TO
   r FOLDED-TRIPLE c RELATION-TRIPLE !
   r RELATION-READ @ c RELATION-READ !
   false c RELATION-EMPTY! ;

\ A copy in the allocator of triple or source union item x, without its
\ columns: its branches are built from its node and choices. Nor does it
\ keep x's live records, which x's allocator holds.
: COPY-SOURCES ( ^ALLOC:allocator ^item -- ^item )
   {: al:^ x:^ :}
   al [type] item ALLOC:NEW {: c:^ :} x @ c !
   al x ITEM-CHOICES @ [type] choice COPY-VEC c ITEM-CHOICES !
   NULLABLE:NONE c ITEM-COLUMNS !
   NULLABLE:NONE c ITEM-LIVE !  false c ITEM-LISTED ! c ;

: COPY-PROBES ( ^plan ^ALLOC:allocator ^VEC:vector<probe>
      -- ^VEC:vector<probe> )
   {: plan al:^ xs:^ :}
   al xs [type] probe COPY-VEC {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :} plan al NEW-BITS {: to:^ :}
      c PROBE-ROOTS @ BYTE-VIEW to BYTE-VIEW plan BIT-CELLS cells BYTE-COPY
      to c PROBE-ROOTS !
   loop cs ;

\ A copy in the allocator of a list of bindings, none for none.
: COPY-LIST ( ^ALLOC:allocator nullable<VEC:vector<binding>>
      -- nullable<VEC:vector<binding>> )
   {: al:^ list :}
   list MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: bs:^ :} bs al bs VEC:COUNT COPY-BINDINGS NULLABLE:SOME ENDOF
   ;MATCH ;

\ d takes copies of b's joined columns and meets.
: COPY-MET ( ^ALLOC:allocator ^branches ^branches -- )
   {: al:^ b:^ d:^ :}
   al b BRANCHES-JOINED @ COPY-LIST d BRANCHES-JOINED !
   al b BRANCHES-MEETS @ COPY-LIST d BRANCHES-MEETS ! ;

\ A copy of b and its source union item u: alone in a union's group, the
\ item is joined to no rows union and is not apart.
: COPY-SOURCE-UNION ( ^plan ^ALLOC:allocator ^branches ^item -- ^branches )
   {: plan al:^ b:^ u:^ :}
   al u COPY-SOURCES {: c:^ :}
   u ITEM-COLLECTED @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF al swap [type] n COPY-VEC NULLABLE:SOME ENDOF
   ;MATCH c ITEM-COLLECTED !
   u ITEM-PROBES @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF plan al rot COPY-PROBES NULLABLE:SOME ENDOF
   ;MATCH c ITEM-PROBES !
   al u ITEM-UNION-COLUMNS @ COPY-LIST {: cols :}
   cols c ITEM-UNION-COLUMNS !
   al c BRANCH-SOURCE-ITEM NEW-BRANCHES {: d:^ :}
   b BRANCHES-SCREEN @ d BRANCHES-SCREEN !
   d NULLABLE:SOME c ITEM-BRANCHES ! cols d BRANCHES-COLUMNS !
   al b BRANCHES-MEETS @ COPY-LIST d BRANCHES-MEETS !
   plan u FUSES? if al b BRANCHES-JOINED @ COPY-LIST d BRANCHES-JOINED ! then
   d ;

\ r's WHERE, bindings and triple are replaced by copies in the allocator.
: COPY-OWN-PARTS ( ^ALLOC:allocator ^relation -- )
   {: al:^ r:^ :}
   al r RELATION-WHERE @ COPY-CLAUSE r RELATION-WHERE !
   r RELATION-BINDINGS @ {: bs:^ :}
   bs al bs VEC:COUNT COPY-BINDINGS r RELATION-BINDINGS !
   r RELATION-TRIPLE @ MATCH held-triple
      none OF HELD-TRIPLE-NONE ENDOF
      lone OF al swap COPY-SOURCES HELD-TRIPLE-LONE ENDOF
      unfolded OF al swap COPY-SOURCES HELD-TRIPLE-UNFOLDED ENDOF
      keyed OF al swap COPY-SOURCES HELD-TRIPLE-KEYED ENDOF
   ;MATCH r RELATION-TRIPLE ! ;

\ A copy in al of the branches; kept relations are copied down to their own
\ branches.
: COPY-BRANCHES ( ^plan ^ALLOC:allocator nullable<branches>
      -- nullable<branches> )
   {: plan al:^ bs:nullable<branches> :}
   bs MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: b:^ :}
         b BRANCHES-SOURCE @ MATCH branch-source
            kept OF {: ks:^ :}
               al 0 [type] relation VEC:NEW {: cs:^ :}
               cs ks VEC:COUNT VEC:RESERVE-N
               ks VEC:COUNT 0 ?do
                  cs VEC:PUSH {: c:^ :} ks i VEC:AT @ c !  al c COPY-OWN-PARTS
                  plan al c RELATION-BRANCHES @ RECURSE c RELATION-BRANCHES !
               loop
               al cs BRANCH-SOURCE-KEPT NEW-BRANCHES {: d:^ :}
               al b BRANCHES-COLUMNS @ COPY-LIST d BRANCHES-COLUMNS !
               al b d COPY-MET  b BRANCHES-ONCE @ d BRANCHES-ONCE !
               b BRANCHES-SCREEN @ d BRANCHES-SCREEN !  d
            ENDOF
            item OF {: u:^ :} plan al b u COPY-SOURCE-UNION ENDOF
         ;MATCH NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ r's parts, its branches included, are replaced by copies in the allocator.
: COPY-PARTS ( ^plan ^ALLOC:allocator ^relation -- )
   {: plan al:^ r:^ :}
   al r COPY-OWN-PARTS
   plan al r RELATION-BRANCHES @ COPY-BRANCHES r RELATION-BRANCHES ! ;

\ The group's only part, else 0.
: SOLE-PART ( ^syntax n -- n )
   {: state group:n :}
   state group NODE-A@ {: list:n :}
   list 0= if 0 exit then
   state list NODE-B@ 0<> if 0 exit then
   state list NODE-A@ ;

\ Whether the group's only part is a UNION, whose relation keeps its
\ branches.
: SOLE-UNION? ( ^syntax n -- bool )
   {: state group:n :}
   state group SOLE-PART {: part:n :}
   part 0<> if state part NODE-K N-UNION = else false then ;

: KEEPS-BUILT? ( ^relation -- bool )
   RELATION-BRANCHES @ MATCH nullable
      none OF false ENDOF
      some OF
         BRANCHES-SOURCE @ MATCH branch-source
            kept OF drop true ENDOF
            item OF drop false ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Joins r, not statically empty, with x's variable bound to its graph.
: +GRAPH-VAR ( ^plan ^relation ^graph-var -- )
   {: plan r:^ x:^ :}
   x GRAPH-VAR-TERM @ {: t:str :} plan x GRAPH-VAR-NODE @ VAR {: v:n :}
   \ Meeting a variable that r binds adds to r's WHERE, or while r's union
   \ is unjoined to its branches' meets.
   r RELATION-BINDINGS @ v FIND-VAR -1 > {: binds:bool :}
   binds if HELD-TRIPLE-NONE r RELATION-TRIPLE ! then
   plan 0 NEW-BINDINGS {: own:^ :}
   own v KNOWN plan t TERM-LITERAL t BIND true own LAST BINDING-LITERAL!
   plan own LAST r RELATION-WHERE @ false +OUTER
   r RELATION-BRANCHES @ MATCH nullable
      none OF false ENDOF
      some OF {: b:^ :}
         binds if b BRANCHES-COLUMNS @ NULLABLE:SOME? else false then
         dup if
            b BRANCHES-MEETS @ MATCH nullable
               none OF own NULLABLE:SOME b BRANCHES-MEETS ! ENDOF
               some OF own LAST swap COPY-BINDING ENDOF
            ;MATCH
         then
      ENDOF
   ;MATCH {: pending:bool :}
   plan r RELATION-BINDINGS @ own
   pending if NULLABLE:NONE else r RELATION-WHERE @ NULLABLE:SOME then
   false MEET-ALL ;

\ The group as a branch: CLOSED and, unless statically empty, joined with the
\ variables of the GRAPHs around it at the top level.
: BRANCH ( ^plan n nullable<VEC:vector<item>> -- ^relation )
   {: plan group:n given :}
   plan group given CLOSED {: r:^ :}
   r RELATION-EMPTY? if r exit then
   plan PLAN-LEVELS @ VEC:COUNT 1- {: top:n :}
   plan PLAN-GRAPHS @ begin MATCH nullable
      none OF r exit ENDOF
      some OF {: x:^ :}
         x GRAPH-VAR-LEVEL @ top <> if r exit then
         plan r x +GRAPH-VAR x GRAPH-VAR-UNDER @
      ENDOF
   ;MATCH again ;

\ Adds the group's BRANCH unless it is empty. own never ends where r keeps
\ the branches it built; else r's parts go out via the work arena first.
: +REGION-GROUP ( ^plan ^VEC:vector<relation> n nullable<VEC:vector<item>> -- )
   {: plan branches:^ group:n given :}
   plan AL {: al:^ :} plan PLAN-REGION @ {: enclosing :}
   plan NESTED-REGION {: own:^ :}
   own REGION-ALLOCATOR plan PLAN-AL ! own NULLABLE:SOME plan PLAN-REGION !
   plan group given BRANCH {: r:^ :}
   al plan PLAN-AL ! enclosing plan PLAN-REGION !
   r RELATION-EMPTY? if own END-REGION exit then
   r KEEPS-BUILT? if plan branches r +RELATION exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL [type] relation ALLOC:NEW {: w:^ :} r @ w !
   plan plan WORK-AL w COPY-PARTS own END-REGION
   plan branches w +RELATION
   plan al branches dup VEC:COUNT 1- VEC:AT COPY-PARTS
   work mark ARENA:CUT ;

\ Marks in bound, a byte per binding of r, each binding of r that b binds
\ too.
: MARK-BOUND ( ^relation ^relation ^VEC:vector<u8> -- )
   {: r:^ b:^ bound:^ :}
   r RELATION-BINDINGS @ {: own:^ :} b RELATION-BINDINGS @ {: bs:^ :}
   own VEC:COUNT 0 ?do
      bs own i VEC:AT BINDING-VAR @ FIND-VAR -1 > if 1 bound i VEC:AT c! then
   loop ;

\ The bindings of r that bound does not mark, then its branches' meets, in
\ the work arena; NULL-PTR for none.
: CONSTANTS ( ^plan ^relation ^VEC:vector<u8> -- ^VEC:vector<binding> )
   {: plan r:^ bound:^ :}
   r RELATION-BINDINGS @ {: own:^ :}
   NULL-PTR own VEC:COUNT 0 ?do
      own i VEC:AT {: c:^ :}
      bound i VEC:AT c@ 0= if
         dup NULL-PTR = if drop plan WORK-AL 0 BINDINGS-IN then
         c over COPY-BINDING
      then
   loop
   r RELATION-BRANCHES @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   b BRANCHES-MEETS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: ms:^ :}
   dup NULL-PTR = if drop plan WORK-AL 0 BINDINGS-IN then
   ms VEC:COUNT 0 ?do ms i VEC:AT over COPY-BINDING loop ;

\ No binding of r marked, in the work arena.
: NEW-BOUND ( ^plan ^relation -- ^VEC:vector<u8> )
   {: plan r:^ :}
   plan WORK-AL r RELATION-BINDINGS @ VEC:COUNT [type] u8 VEC:NEW-N ;

\ The bindings of r that no relation of bs binds, in the work arena;
\ NULL-PTR for none.
: UNBOUND ( ^plan ^relation ^VEC:vector<relation> -- ^VEC:vector<binding> )
   {: plan r:^ bs:^ :}
   plan r NEW-BOUND {: bound:^ :}
   bs VEC:COUNT 0 ?do r bs i VEC:AT bound MARK-BOUND loop
   plan r bound CONSTANTS ;

\ b with constants cs: b itself for NULL-PTR, else a work-arena relation; a
\ constant whose variable is bound meets it in a copy of b's WHERE, else shared.
: CARRIED ( ^plan ^relation ^VEC:vector<binding> -- ^relation )
   {: plan b:^ cs:^ :}
   cs NULL-PTR = if b exit then
   plan WORK-AL {: al:^ :} al 0 BINDINGS-IN {: list:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do bs i VEC:AT list COPY-BINDING loop
   b RELATION-WHERE @ {: own:^ :}
   false cs VEC:COUNT 0 ?do
      cs i VEC:AT BINDING-VAR @ {: v:n :}
      bs v FIND-VAR -1 > or
   loop
   if plan al CLAUSE-IN dup plan swap own ABSORB else own then
   {: where:^ :}
   plan list cs where NULLABLE:SOME false MEET-ALL
   al [type] relation ALLOC:NEW {: c:^ :}
   b RELATION-FROM @ where list c INIT-RELATION
   b RELATION-JOINED? c RELATION-JOINED!
   b RELATION-PARENS? c RELATION-PARENS!
   b RELATION-READ @ c RELATION-READ ! b c TABLES-TO c ;

\ A scan in al of r's FROM, table and whether it joins.
: NEW-SCAN ( ^ALLOC:allocator ^relation -- ^scan )
   {: al:^ r:^ :}
   al [type] scan ALLOC:NEW {: s:^ :}
   r RELATION-FROM @ s SCAN-REL !  r RELATION-TABLE @ s SCAN-TABLE !
   r RELATION-JOINED? s SCAN-JOINED ! s ;

\ Adds to flat the leaf of branch b, which may be NULL-PTR, with constants
\ cs and scan s; answers it.
: +LEAF ( ^VEC:vector<leaf> ^relation ^VEC:vector<binding> ^scan -- ^leaf )
   {: flat:^ b:^ cs:^ s:^ :}
   flat VEC:PUSH {: f:^ :} b f LEAF-BRANCH ! cs f LEAF-CONSTANTS !
   s f LEAF-SCAN ! NULL-PTR f LEAF-TRIPLE ! NULL-PTR f LEAF-POOL !
   NULL-PTR f LEAF-RUNS ! f ;

\ Adds r's branches bs to flat, each with r's constants.
: +CARRIED ( ^plan ^VEC:vector<leaf> ^relation ^VEC:vector<relation> -- )
   {: plan flat:^ r:^ bs:^ :}
   plan r bs UNBOUND {: cs:^ :}
   bs VEC:COUNT 0 ?do
      flat bs i VEC:AT cs plan WORK-AL bs i VEC:AT NEW-SCAN +LEAF drop
   loop ;

\ Appends to recs the item's live records whose origin gives a `rows` F.
: +LIVE ( ^plan ^item ^VEC:vector<n> -- )
   {: plan it:^ recs:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         c CHOICE-SOURCE @ {: k:n :}
         plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @ STR:LEN 0<>
         if k recs VEC:PUSH ! then
      then
   loop ;

\ The live records giving a `rows` F, by BY-ROWS in the work arena, of each
\ given relation's source union item where it CARRIES? and of its triple;
\ NULL-PTR for none.
: LEAF-RECORDS ( ^plan ^VEC:vector<relation> -- ^VEC:vector<n> )
   {: plan given:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: pool:^ :}
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? MATCH nullable
         none OF ENDOF
         some OF
            BRANCHES-SOURCE @ MATCH branch-source
               kept OF drop ENDOF
               item OF plan swap pool +LIVE ENDOF
            ;MATCH
         ENDOF
      ;MATCH
      r HELD-ITEM MATCH nullable
         none OF ENDOF
         some OF plan swap pool +LIVE ENDOF
      ;MATCH
   loop
   pool VEC:COUNT 0= if NULL-PTR exit then
   plan pool BY-ROWS ;

\ Whether ROWS-SHARED? holds over pool, NULL-PTR for none, for triple t: its
\ live records are one source's, so the first answers for all.
: READS-ROWS? ( ^plan ^item ^VEC:vector<n> -- bool )
   {: plan t:^ pool:^ :}
   pool NULL-PTR = if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan t LIVE-RECORDS 0 pool ROWS-SHARED?
   work mark ARENA:CUT ;

\ The branches of t in a region of their own, which reads F where
\ READS-ROWS? held over pool; the caller ends the region.
: F-BRANCHES ( ^plan ^item ^VEC:vector<n> -- ^VEC:vector<relation> ^region )
   {: plan t:^ pool:^ :}
   plan OWN-REGION {: rg:^ :}
   plan t rg REGION-ALLOCATOR NEW-TRANSIENT pool BRANCHES rg ;

\ Branch b of rs at record k, as BRANCHES builds it.
: BUILD-RUN ( ^plan ^runs n ^relation -- )
   {: plan rs:^ k:n b:^ :}
   rs RUNS-RECS @ {: recs:^ :}
   plan recs k RUN-STOP {: stop:n :}
   plan recs k rs RUNS-ROWS @ ROWS-SHARED? {: on:bool :}
   on if plan plan recs k RECORD-ORIGIN ROWS-TEST else NULL-PTR then
   {: c:^ :}
   k stop plan rs RUNS-ITEM @ recs rs RUNS-JOINED @ b on c rs RUNS-MORE @
   RUN-BRANCH ;

\ The branch of rs at record k in a region of its own; the caller ends the
\ region.
: RUN-FORM ( ^plan ^runs n -- ^relation ^region )
   {: plan rs:^ k:n :}
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   ts TEXTS-AL @ [type] relation ALLOC:NEW {: b:^ :}
   plan ts [: plan rs k b BUILD-RUN ;] IN-TEXTS b rg ;

\ Leaf f's branch with its constants, CARRIED's in the work arena, and the
\ region holding it, ended by END-FORM: a leaf of runs or reading F gets its
\ branch built anew, so no leaf holds one.
: FORM ( ^plan ^leaf -- ^relation ^region )
   {: plan f:^ :}
   f LEAF-RUNS @ {: rs:^ :}
   rs NULL-PTR <> if
      plan rs f LEAF-FIRST @ RUN-FORM {: b:^ rg:^ :}
      plan b f LEAF-CONSTANTS @ CARRIED rg exit
   then
   f LEAF-TRIPLE @ {: t:^ :}
   t NULL-PTR = if
      plan f LEAF-BRANCH @ f LEAF-CONSTANTS @ CARRIED NULL-PTR exit
   then
   plan t f LEAF-POOL @ F-BRANCHES {: bs:^ rg:^ :}
   plan bs 0 VEC:AT plan f LEAF-BRANCH @ bs UNBOUND CARRIED rg ;

: END-FORM ( ^region -- ) dup NULL-PTR = if drop exit then END-REGION ;

\ A scan in tx of a copy of b's FROM, b's table and whether it joins.
: KEPT-SCAN ( ^texts ^relation -- ^scan )
   {: tx:^ b:^ :}
   tx TEXTS-AL @ [type] scan ALLOC:NEW {: s:^ :}
   tx NEW-REL {: from:^ :} from b RELATION-FROM @ +VIEW
   from s SCAN-REL !  b RELATION-TABLE @ s SCAN-TABLE !
   b RELATION-JOINED? s SCAN-JOINED ! s ;

\ last where it reads b's FROM and table, else KEPT-SCAN's of b.
: SCAN-FOR ( ^plan nullable<scan> ^relation ^texts -- ^scan )
   {: plan last b:^ tx:^ :}
   last MATCH nullable
      none OF ENDOF
      some OF {: s:^ :}
         plan PLAN-CURSORS @ s SCAN-REL @ b RELATION-FROM @ REL=
         s SCAN-TABLE @ b RELATION-TABLE @ STR:= and
         if s exit then
      ENDOF
   ;MATCH tx b KEPT-SCAN ;

\ The scan of the last leaf of flat, none where it has none.
: SCAN-LAST ( ^VEC:vector<leaf> -- nullable<scan> )
   {: flat:^ :}
   flat VEC:COUNT {: n:n :}
   n 0 > if flat n 1- VEC:AT LEAF-SCAN @ NULLABLE:SOME else NULLABLE:NONE then ;

\ Adds r to flat; where READS-ROWS? and r's triple has one branch, which
\ reads F, the leaf scans that branch's FROM, shared with the leaf before.
: +KEPT ( ^plan ^VEC:vector<leaf> ^relation ^VEC:vector<n> ^texts -- )
   {: plan flat:^ r:^ pool:^ tx:^ :}
   r HELD-ITEM MATCH nullable
      none OF ENDOF
      some OF {: t:^ :}
         plan t pool READS-ROWS? if
            plan t pool F-BRANCHES {: bs:^ rg:^ :}
            bs VEC:COUNT 1 = if
               plan flat SCAN-LAST bs 0 VEC:AT tx SCAN-FOR {: s:^ :}
               flat r NULL-PTR s +LEAF {: f:^ :}
               t f LEAF-TRIPLE ! pool f LEAF-POOL !
               rg END-REGION exit
            then rg END-REGION
         then
      ENDOF
   ;MATCH
   flat r NULL-PTR plan WORK-AL r NEW-SCAN +LEAF drop ;

\ The runs of source union item u, in the work arena, reading `rows` F as
\ BRANCHES-OF's share does.
: NEW-RUNS ( ^plan ^item -- ^runs )
   {: plan u:^ :}
   plan WORK-AL [type] runs ALLOC:NEW {: rs:^ :}
   u rs RUNS-ITEM ! plan u LIVE-RECORDS rs RUNS-RECS !
   plan u JOINED-RECORDS rs RUNS-MORE ! rs RUNS-JOINED !
   plan u ROW-RECORDS rs RUNS-ROWS ! rs ;

\ Adds a leaf of runs per branch of source union item u, each built in a
\ region ended before the next is built, its scan's FROM kept in tx, shared
\ with the leaf before; given r, the relation carrying them, each with r's
\ constants, which their bindings mark one branch at a time.
: +RUN-LEAVES ( ^plan ^VEC:vector<leaf> ^item ^relation ^texts -- )
   {: plan flat:^ u:^ r:^ tx:^ :}
   plan u NEW-RUNS {: rs:^ :} rs RUNS-RECS @ {: recs:^ :}
   r NULL-PTR <> if plan r NEW-BOUND else NULL-PTR then {: bound:^ :}
   flat VEC:COUNT {: first:n :}
   0 begin dup recs VEC:COUNT < while
      {: k:n :}
      plan rs k RUN-FORM {: b:^ rg:^ :}
      plan flat SCAN-LAST b tx SCAN-FOR {: s:^ :}
      flat NULL-PTR NULL-PTR s +LEAF {: f:^ :}
      rs f LEAF-RUNS ! k f LEAF-FIRST !
      bound NULL-PTR <> if r b bound MARK-BOUND then
      rg END-REGION
      plan recs k RUN-STOP
   repeat drop
   bound NULL-PTR = if exit then
   plan r bound CONSTANTS {: cs:^ :}
   flat VEC:COUNT first ?do cs flat i VEC:AT LEAF-CONSTANTS ! loop ;

\ b's leaves, in the work arena, their scans kept in tx: a source union
\ item's branches by +RUN-LEAVES; else each kept branch's, where it
\ CARRIES? its union's branches with its constants, by +RUN-LEAVES where a
\ source union item builds them, else +CARRIED; any other +KEPT adds.
\ Writes the union tables the leaves read whole.
: FLAT ( ^plan ^branches ^texts bool -- ^VEC:vector<leaf> )
   {: plan b:^ tx:^ shared:bool :}
   plan WORK-AL 0 [type] leaf VEC:NEW {: flat:^ :}
   flat plan b FLAT-COUNT VEC:RESERVE-N
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF ENDOF
      item OF {: u:^ :} plan flat u NULL-PTR tx +RUN-LEAVES flat exit ENDOF
   ;MATCH {: given:^ :}
   shared if plan given LEAF-RECORDS else NULL-PTR then {: pool:^ :}
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? MATCH nullable
         none OF plan r WRITE-WHOLE plan flat r pool tx +KEPT ENDOF
         some OF {: rb:^ :}
            rb BRANCHES-SOURCE @ MATCH branch-source
               kept OF {: ks:^ :}
                  plan rb WRITE-KEPT plan flat r ks +CARRIED
               ENDOF
               item OF {: ru:^ :} plan flat ru r tx +RUN-LEAVES ENDOF
            ;MATCH
         ENDOF
      ;MATCH
   loop flat ;

\ b's kept branches, each that CARRIES? as its union's branches with its
\ constants, in the work arena; a source union's branches built into tx.
\ Writes the union tables the leaves read whole.
: LEAVES ( ^plan ^branches ^texts -- ^VEC:vector<relation> )
   {: plan b:^ tx:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF ENDOF
      item OF {: u:^ :} plan u tx NULL-PTR BRANCHES exit ENDOF
   ;MATCH {: given:^ :}
   plan WORK-AL 0 [type] relation VEC:NEW {: bs:^ :}
   bs plan b FLAT-COUNT VEC:RESERVE-N
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? MATCH nullable
         none OF plan r WRITE-WHOLE plan bs r +RELATION ENDOF
         some OF {: rb:^ :} plan rb WRITE-KEPT
            plan rb tx true BRANCHES-OF {: us:^ :}
            plan r us UNBOUND {: cs:^ :}
            us VEC:COUNT 0 ?do
               plan bs plan us i VEC:AT cs CARRIED +RELATION
            loop
         ENDOF
      ;MATCH
   loop bs ;

\ Adds source union u's probes to the item's.
: +UNION-PROBES ( ^plan ^item ^item -- )
   {: plan it:^ u:^ :}
   it ITEM-PROBES @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: xs:^ :}
   u ITEM-PROBES @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: us:^ :}
   us VEC:COUNT 0 ?do
      us i VEC:AT {: x:^ :}
      plan xs x PROBE-VAR @ PROBE-OF PROBE-ROOTS @ {: to:^ :}
      x PROBE-ROOTS @ {: from:^ :}
      plan BIT-CELLS 0 ?do
         to i cells + {: c:^ :} c @ from i cells + @ or c !
      loop
   loop ;

\ Gives the item the probes of its FLAT leaves, those of its kept branches
\ given: of a branch that carries a source union, that union's.
: LEAF-PROBES ( ^plan ^item ^VEC:vector<relation> -- )
   {: plan it:^ given:^ :}
   plan AL 0 [type] probe VEC:NEW NULLABLE:SOME it ITEM-PROBES !
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? MATCH nullable
         none OF plan it r RELATION-BINDINGS @ +PROBES ENDOF
         some OF
            BRANCHES-SOURCE @ MATCH branch-source
               kept OF {: bs:^ :}
                  bs VEC:COUNT 0 ?do
                     plan it bs i VEC:AT RELATION-BINDINGS @ +PROBES
                  loop
               ENDOF
               item OF {: u:^ :} plan it u +UNION-PROBES ENDOF
            ;MATCH
         ENDOF
      ;MATCH
   loop ;

\ The node's branches, none statically empty, as the item's branches and their
\ UNION ALL's columns, its screen record k's arms; with exact, its leaves'
\ probes: it may join by arms.
: UNION-CHILD ( ^plan ^VEC:vector<item> n ^VEC:vector<relation> bool n -- )
   {: plan items:^ node:n branches:^ exact:bool k:n :}
   branches VEC:COUNT 0= if
      plan items node plan NEW-SQL plan 0 NEW-BINDINGS 0 true CHILD-ITEM exit
   then plan items node NULL-PTR plan branches COLUMNS 1 false CHILD-ITEM
   branches VEC:COUNT plan PLAN-SCREENS @ k VEC:AT SCREEN-ARMS !
   plan AL branches BRANCH-SOURCE-KEPT NEW-BRANCHES {: b:^ :}
   k b BRANCHES-SCREEN !
   items dup VEC:COUNT 1- VEC:AT {: it:^ :} b NULLABLE:SOME it ITEM-BRANCHES !
   exact if plan it branches LEAF-PROBES then ;

\ Whether a row of the one-variable VALUES holds the term.
: HOLDS-TERM? ( ^plan n str -- bool )
   {: plan node:n t:str :}
   plan TREE {: state :}
   state node NODE-B@ begin dup 0<> while
      {: list:n :}
      plan state state list NODE-A@ NODE-A@ t TERM-SAME?
      if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether GRAPH g reads source k's named graph: an IRI's own; for a
\ variable, any, or one the VALUES picks lists unless picks is 0.
: READS? ( ^plan n n n -- bool )
   {: plan g:n picks:n k:n :}
   plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-GRAPH @ {: t:str :}
   plan TREE g VARIABLE? 0= if
      plan g t TERM-SAME? exit
   then
   picks 0= if true exit then
   plan picks t HOLDS-TERM? ;

\ Binds the GRAPH's variable, where it has one, to graph t.
: GRAPH-TERM! ( str nullable<graph-var> -- )
   {: t:str x :}
   x MATCH nullable none OF ENDOF some OF t swap GRAPH-VAR-TERM ! ENDOF ;MATCH ;

\ Runs q in each graph a GRAPH reads, that graph active and, where its name
\ is a variable, bound to it in the top level's branches; picks is READS?'s.
: EACH-GRAPH ( ^plan n n [ -- ] -- )
   {: plan node:n picks:n q :}
   plan TREE node NODE-A@ {: g:n :}
   plan PLAN-GRAPH @ {: outer:str :}
   plan PLAN-GRAPHS @ {: under :}
   plan PLAN-GRAPH-STAMP @ {: stamp:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan TREE g VARIABLE? if
      plan WORK-AL [type] graph-var ALLOC:NEW NULLABLE:SOME
   else NULLABLE:NONE then {: x :}
   x MATCH nullable
      none OF ENDOF
      some OF {: gv:^ :}
         g gv GRAPH-VAR-NODE ! under gv GRAPH-VAR-UNDER !
         plan PLAN-LEVELS @ VEC:COUNT 1- gv GRAPH-VAR-LEVEL !
         x plan PLAN-GRAPHS !
         1 plan PLAN-STAMP +! plan PLAN-STAMP @ plan PLAN-GRAPH-STAMP !
      ENDOF
   ;MATCH
   plan PLAN-STORE @ STORE-GRAPHS @ {: firsts:^ :}
   firsts VEC:COUNT 0 ?do
      firsts i VEC:AT @ {: k:n :}
      plan g picks k READS? if
         plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-GRAPH @ {: t:str :}
         t plan PLAN-GRAPH ! t x GRAPH-TERM! q execute
      then
   loop
   outer plan PLAN-GRAPH ! under plan PLAN-GRAPHS !
   stamp plan PLAN-GRAPH-STAMP !
   work mark ARENA:CUT ;

: AS-IS? ( ^relation -- bool )
   {: r:^ :}
   r RELATION-BRANCHES @ NULLABLE:SOME? 0= r RELATION-FROM @ EMPTY? 0= and ;

\ Appends to binds each BIND of the group: one in a nested group or GRAPH
\ is a derived table's column.
: +BINDS ( ^plan n ^VEC:vector<n> -- )
   {: plan group:n binds:^ :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-BIND = if part binds VEC:PUSH ! then
      state list NODE-B@
   repeat drop ;

\ Whether BIND node bind's value, r's binding b, is NULL wherever the group
\ matched nothing: a copy of a variable r binds always, by none of the binds.
: NULL-COPY? ( ^plan ^VEC:vector<n> ^relation n ^binding -- bool )
   {: plan binds:^ r:^ bind:n b:^ :}
   plan TREE {: state :}
   state bind NODE-A@ {: e:n :}
   state e VARIABLE? 0= if false exit then
   plan e VAR {: var:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT {: v:^ :}
   v BINDING-ALWAYS? 0= if false exit then
   \ A maybe b may copy the substitution's value, one ranked below v a
   \ constant: an item after the BIND gave the variable v's column.
   b BINDING-ALWAYS? 0= b RANK v RANK < or if false exit then
   binds VEC:COUNT 0 ?do
      plan state binds i VEC:AT @ NODE-B@ VAR var = if false unloop exit then
   loop true ;

\ Whether the binding is a constant on every row, so not NULL where a LEFT
\ JOIN extends it; one bound maybe is a nested OPTIONAL's column.
: KNOWN-ALWAYS? ( ^binding -- bool )
   {: b:^ :} b BINDING-SHAPE @ KNOWN = b BINDING-ALWAYS? and ;

\ Whether r's binding k is NULL wherever r's FROM's columns are and no BIND of
\ binds copies into it what is not a FROM-COLUMN? of r bound before it.
: FROM-COLUMN? ( ^plan ^VEC:vector<n> ^relation n -- bool )
   {: plan binds:^ r:^ k:n :}
   r RELATION-BINDINGS @ k VEC:AT {: b:^ :}
   b BINDING-COLUMN? b BINDING-WITNESSED? or 0= if false exit then
   plan TREE {: state :}
   binds VEC:COUNT 0 ?do
      binds i VEC:AT @ {: bind:n :}
      plan state bind NODE-B@ VAR b BINDING-VAR @ = if
         state bind NODE-A@ {: e:n :}
         state e VARIABLE? 0= if
            state e NODE-K N-CALL <> if true unloop exit then
            state e OP-IF OP? 0= if true unloop exit then
         then
         plan PLAN-SCOPE @ {: outer :}
         plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
         plan WORK-AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME
         plan PLAN-SCOPE !
         plan e plan e FORM-OF RESOLVED nip {: v:n o :}
         outer plan PLAN-SCOPE ! work mark ARENA:CUT
         o MATCH nullable
            none OF true unloop exit ENDOF
            some OF drop ENDOF
         ;MATCH
         r RELATION-BINDINGS @ plan v VAR FIND-VAR {: j:n :}
         j -1 > j k < and if plan binds r j RECURSE else false then
         unloop exit
      then
   loop true ;

\ r's KNOWN-ALWAYS? bindings and its BINDs' but a NULL-COPY?, less each
\ FROM-COLUMN?.
: LATERAL-PICKS ( ^plan n ^relation -- ^VEC:vector<^binding> )
   {: plan group:n r:^ :}
   plan TREE {: state :}
   plan WORK-AL 0 [type] n VEC:NEW {: binds:^ :}
   plan group binds +BINDS
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: picks:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b KNOWN-ALWAYS? if plan binds r i FROM-COLUMN? 0= else false then
      if b picks VEC:PUSH ! then
   loop
   binds VEC:COUNT 0 ?do
      binds i VEC:AT @ {: bind:n :}
      bs plan state bind NODE-B@ VAR FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         b KNOWN-ALWAYS? plan binds r k FROM-COLUMN? or
         plan binds r bind b NULL-COPY? or 0=
         if b picks VEC:PUSH ! then
      then
   loop picks ;

\ The shortest of r's columns it binds always, none of picks and no spread:
\ NULL just where a LEFT JOIN extends r's FROM; NULL-PTR for none.
: WITNESS ( ^relation ^VEC:vector<^binding> -- ^binding )
   {: r:^ picks:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   NULL-PTR bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b BINDING-ALWAYS? b BINDING-COLUMN? and
      b BINDING-SPREAD @ NULLABLE:SOME? 0= and
      picks VEC:COUNT 0 ?do picks i VEC:AT @ b <> and loop
      if dup NULL-PTR = if drop b else dup COPIED b COPIED > if drop b then then
      then
   loop ;

\ The texts GUARDED writes before w, between w and b, and after b.
: GUARD-TEXTS ( -- str str str )
   s" CASE WHEN " s"  IS NOT NULL THEN " s"  END" ;

\ The bytes GUARD-TEXTS add to a read.
: GUARD-BYTES ( -- n ) GUARD-TEXTS STR:LEN swap STR:LEN + swap STR:LEN + ;

\ b, a constant, becomes NULL wherever w is.
: GUARDED ( ^plan ^binding ^binding -- )
   {: plan w:^ b:^ :} GUARD-TEXTS {: head:str mid:str tail:str :}
   plan NEW-SQL {: v:^ :}
   v head +SQL v w +BINDING v mid +SQL v b +BINDING v tail +SQL
   v b false SET-SQL true b BINDING-WITNESSED! ;

\ r reads its LATERAL-PICKS NULL with it on rows a LEFT JOIN extends.
: LATERAL-VALUES ( ^plan n ^relation -- )
   {: plan group:n r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan group r LATERAL-PICKS {: picks:^ :}
   r picks WITNESS {: w:^ :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: rest:^ :}
   picks VEC:COUNT 0 ?do
      picks i VEC:AT @ {: b:^ :}
      w NULL-PTR <> b BINDING-TERM @ STR:LEN 0<> and
      b BINDING-SPREAD @ NULLABLE:SOME? 0= and
      if w COPIED b COPIED + GUARD-BYTES + MOST-COPIED > 0= else false then
      if plan w b GUARDED else b rest VEC:PUSH ! then
   loop
   rest VEC:COUNT 0<> if
      plan r rest s" )" plan NEXT-ALIAS +LATERAL-COLUMNS
   then work mark ARENA:CUT ;

\ The item becomes r as it is: its FROM, its bindings and its WHERE; answers
\ its columns, r's bindings.
: AS-IS! ( ^relation ^item -- ^VEC:vector<binding> )
   {: r:^ it:^ :}
   r RELATION-FROM @ it ITEM-TABLE !
   r RELATION-WHERE @ NULLABLE:SOME it ITEM-WHERE !
   r RELATION-BINDINGS @ dup NULLABLE:SOME it ITEM-COLUMNS !
   r RELATION-TABLES @ it ITEM-TABLES ! ;

\ Adds to the columns, as maybe, those of the trail's items after its first
\ they lack.
: +TRAIL-COLUMNS ( ^VEC:vector<binding> ^VEC:vector<item> -- )
   {: cols:^ items:^ :}
   items VEC:COUNT 1 ?do
      items i VEC:AT ITEM-COLUMNS @ MATCH nullable
         none OF ENDOF
         some OF {: as:^ :}
            as VEC:COUNT 0 ?do
               as i VEC:AT {: b:^ :}
               cols b BINDING-VAR @ FIND-VAR 0< if
                  b cols COPY-BINDING false cols LAST BINDING-ALWAYS!
               then
            loop
         ENDOF
      ;MATCH
   loop ;

\ The OPTIONAL of the unfolded or keyed group r of triple x, its columns
\ the variables r keeps once folded, its subject x's where r is unfolded.
: UNFOLDED-ITEM ( ^plan ^VEC:vector<item> n ^relation ^item ^VEC:vector<n>
      -- )
   {: plan items:^ node:n r:^ x:^ filters:^ :}
   plan items node KIND-OPTIONAL NEW-ITEM {: it:^ :}
   x ITEM-COLUMNS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         plan swap UNSUBSTITUTED {: cols:^ :}
         r RELATION-TRAIL @ MATCH nullable
            none OF ENDOF
            some OF {: items:^ :} cols items +TRAIL-COLUMNS ENDOF
         ;MATCH cols NULLABLE:SOME
      ENDOF
   ;MATCH it ITEM-COLUMNS !
   filters NULLABLE:SOME it ITEM-FILTERS !
   r RELATION-TRIPLE @ MATCH held-triple
      none OF x 0 ITEM-PART ENDOF
      lone OF drop x 0 ITEM-PART ENDOF
      unfolded OF drop x 0 ITEM-PART ENDOF
      keyed OF drop 0 ENDOF
   ;MATCH it ITEM-SUBJECT !
   r NULLABLE:SOME it ITEM-UNFOLDED ! ;

\ r's FROM in parentheses, which make its items one table reference; a
\ FROM joined only by `lookup` joins, each with its own ON, needs none.
: JOINED-TABLE ( ^plan ^relation -- ^rel )
   {: plan r:^ :}
   plan NEW-SQL {: t:^ :}
   t s" (" +SQL t r RELATION-FROM @ +REL t s" )" +SQL t ;

\ Whether the group's parts are FILTERs and one triple whose verb is no
\ path.
: ONE-TRIPLE? ( ^syntax n -- bool )
   {: state group:n :}
   0 state group NODE-A@ begin dup 0<> while
      {: k:n list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K {: kind:n :}
      kind N-FILTER = if k else
         kind N-TRIPLE = if
            state state part NODE-B@ NODE-K N-PATH <>
         else false then
         if k 1+ else k 2 + then
      then state list NODE-B@
   repeat drop 1 = ;

\ Whether the group's first part is a triple whose verb is no path and the
\ rest OPTIONALs.
: TRIPLE-FIRST? ( ^syntax n -- bool )
   {: state group:n :}
   state group NODE-A@ {: list:n :}
   list 0= if false exit then
   state list NODE-A@ {: first:n :}
   state first NODE-K N-TRIPLE <> if false exit then
   state state first NODE-B@ NODE-K N-PATH = if false exit then
   state list NODE-B@ begin dup 0<> while
      {: rest:n :}
      state state rest NODE-A@ NODE-K N-OPTIONAL <> if false exit then
      state rest NODE-B@
   repeat drop true ;

\ Whether the group's parts are one or more triples whose verb is no path,
\ then one or more OPTIONALs, and nothing else.
: CHAIN-SHAPE? ( ^syntax n -- bool )
   {: state group:n :}
   0 0 state group NODE-A@ begin dup 0<> while
      {: triples:n optionals:n list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-OPTIONAL = if triples optionals 1+ else
         state part NODE-K N-TRIPLE <> optionals 0<> or if false exit then
         state state part NODE-B@ NODE-K N-PATH = if false exit then
         triples 1+ optionals
      then state list NODE-B@
   repeat drop 0<> swap 0<> and ;

\ The subject of the OPTIONAL's group r when the group is ONE-TRIPLE? and
\ r keeps one row, read by a unique subject slot, of a variable; else 0.
: ROW-SUBJECT ( ^plan n ^relation -- n )
   {: plan group:n r:^ :}
   plan TREE {: state :}
   r RELATION-ROWS @ MATCH nullable none OF 0 exit ENDOF some OF ENDOF ;MATCH
   {: rows:^ :}
   rows VEC:COUNT 1 <> if 0 exit then
   state group ONE-TRIPLE? 0= if 0 exit then
   rows 0 VEC:AT SUBJECT-ROW-NODE @ {: s:n :}
   state s NODE-K N-VAR = if s else 0 then ;

\ The OPTIONAL's item fields of its group r and the FILTERs r has not
\ applied: r as it is where r keeps a union's branches or joins AS-IS?,
\ else a derived table.
: PLAIN-FIELDS ( ^plan n ^relation ^VEC:vector<n> bool ^item -- )
   {: plan group:n r:^ filters:^ as-is:bool it:^ :}
   r RELATION-BRANCHES @ NULLABLE:SOME? if r it AS-IS! drop
   else as-is if
      plan group r LATERAL-VALUES r it AS-IS! drop
      r RELATION-PARENS? if plan r JOINED-TABLE it ITEM-TABLE ! then
   else
      plan r SUBSELECT NULLABLE:SOME it ITEM-COLUMNS ! it ITEM-TABLE !
   then then
   \ PostgreSQL pulls a plain subselect up as it does r's FROM.
   r RELATION-TABLES @ it ITEM-TABLES !
   r RELATION-WHOLE? it ITEM-WHOLE !
   filters NULLABLE:SOME it ITEM-FILTERS !
   r RELATION-BRANCHES @ it ITEM-BRANCHES !
   plan group r ROW-SUBJECT it ITEM-SUBJECT ! ;

\ The carrier of a chain whose head r folded alone: its trail the head, then
\ the parts, in the statement's lasting allocator, which no frame copies out.
\ Its columns, which the enclosing group reads, copy their spreads: a fence
\ over the chain renames the trail's spreads in place.
: CARRIER-FIELDS
   ( ^plan n ^relation ^VEC:vector<n> bool ^VEC:vector<item> ^item -- )
   {: plan group:n r:^ filters:^ as-is:bool parts:^ it:^ :}
   plan AL 0 [type] item VEC:NEW {: xs:^ :}
   xs parts VEC:COUNT 1+ VEC:RESERVE-N
   plan xs group KIND-OPTIONAL PUSH-ITEM {: h:^ :}
   plan group r filters as-is h PLAIN-FIELDS
   h ITEM-TABLES @ 0 +
   parts VEC:COUNT 0 ?do
      parts i VEC:AT {: x:^ :} x ITEM-TABLES @ +  x @ xs VEC:PUSH !
   loop 65535 min >U16 it ITEM-TABLES !
   h ITEM-COLUMNS @ MATCH nullable
      none OF plan 0 NEW-BINDINGS ENDOF
      some OF {: hs:^ :} hs plan AL hs VEC:CAP COPY-BINDINGS ENDOF
   ;MATCH {: cols:^ :}
   cols xs +TRAIL-COLUMNS cols NULLABLE:SOME it ITEM-COLUMNS !
   h ITEM-TABLE @ it ITEM-TABLE !  NULLABLE:NONE it ITEM-WHERE !
   false it ITEM-WHOLE !  filters NULLABLE:SOME it ITEM-FILTERS !
   NULLABLE:NONE it ITEM-BRANCHES !  0 it ITEM-SUBJECT !
   plan PLAN-STATEMENT @ TEXTS-AL @ {: lasting:^ :}
   lasting xs VEC:COUNT [type] item VEC:NEW-N {: ys:^ :}
   xs VEC:COUNT 0 ?do lasting xs i VEC:AT ys i VEC:AT LASTING-STEP loop
   ys NULLABLE:SOME it ITEM-TRAIL ! ;

\ PLAIN-FIELDS, or CARRIER-FIELDS where r holds a chain's parts.
: OPTIONAL-FIELDS ( ^plan n ^relation ^VEC:vector<n> bool ^item -- )
   {: plan group:n r:^ filters:^ as-is:bool it:^ :}
   r RELATION-TRAIL @ MATCH nullable
      none OF plan group r filters as-is it PLAIN-FIELDS ENDOF
      some OF {: parts:^ :} plan group r filters as-is parts it CARRIER-FIELDS
      ENDOF
   ;MATCH ;

\ COPY-OPTIONAL, with copies in al of from's branches too.
: COPY-BRANCHED ( ^plan ^ALLOC:allocator ^item ^item -- )
   {: plan al:^ from:^ to:^ :}
   al from to COPY-OPTIONAL
   plan al from ITEM-BRANCHES @ COPY-BRANCHES to ITEM-BRANCHES ! ;

\ s becomes a copy in al of t, an OPTIONAL after an unfolded group's
\ triple, but for the group t keeps unfolded.
: COPY-TRAILING ( ^plan ^ALLOC:allocator ^item ^item -- )
   {: plan al:^ t:^ s:^ :}
   al t s LASTING-STEP  NULLABLE:NONE s ITEM-UNFOLDED !
   plan al t ITEM-BRANCHES @ COPY-BRANCHES s ITEM-BRANCHES ! ;

\ A copy in al of r, whose lone triple x stays unfolded or keyed, of x with
\ its columns, and of r's trail, each OPTIONAL in it with the group it keeps
\ unfolded; r's FROM is of the leaves, which outlast the frame.
: COPY-UNFOLDED ( ^plan ^ALLOC:allocator ^relation ^item
      -- ^relation ^item )
   {: plan al:^ r:^ x:^ :}
   al [type] relation ALLOC:NEW {: c:^ :} r @ c !
   HELD-TRIPLE-NONE c RELATION-TRIPLE !  plan al c COPY-PARTS
   al x COPY-SOURCES {: y:^ :}
   al x ITEM-COLUMNS @ COPY-LIST y ITEM-COLUMNS !
   r RELATION-TRIPLE @ MATCH held-triple
      none OF y HELD-TRIPLE-UNFOLDED ENDOF
      lone OF drop y HELD-TRIPLE-UNFOLDED ENDOF
      unfolded OF drop y HELD-TRIPLE-UNFOLDED ENDOF
      keyed OF drop y HELD-TRIPLE-KEYED ENDOF
   ;MATCH c RELATION-TRIPLE !
   r RELATION-TRAIL @ MATCH nullable
      none OF c y exit ENDOF
      some OF ENDOF
   ;MATCH {: ts:^ :}
   al ts VEC:COUNT [type] item VEC:NEW-N {: cs:^ :}  y @ cs 0 VEC:AT !
   ts VEC:COUNT 1 ?do
      ts i VEC:AT {: t:^ :} cs i VEC:AT {: s:^ :}
      plan al t s COPY-TRAILING
      t ITEM-UNFOLDED @ MATCH nullable
         none OF ENDOF
         some OF {: g:^ :}
            g RELATION-TRIPLE @ MATCH held-triple
               none OF ENDOF
               lone OF drop ENDOF
               unfolded OF {: gx:^ :}
                  plan al g gx RECURSE drop NULLABLE:SOME s ITEM-UNFOLDED !
               ENDOF
               keyed OF {: gx:^ :}
                  plan al g gx RECURSE drop NULLABLE:SOME s ITEM-UNFOLDED !
               ENDOF
            ;MATCH
         ENDOF
      ;MATCH
   loop cs NULLABLE:SOME c RELATION-TRAIL !  c y ;

\ The item's group opened the screen records of index first to before last.
: SCREENS-OPENED ( n n ^item -- )
   {: first:n last:n it:^ :}
   first >U32 it ITEM-FIRST-SCREEN !  last >U32 it ITEM-END-SCREEN ! ;

\ The OPTIONAL's group folds in a region that ends once what its item
\ keeps is copied out; only a SOLE-UNION? group folds unframed, in the
\ enclosing region.
: OPTIONAL-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan PLAN-OPTIONAL @ {: outer:n :}
   plan TREE node NODE-A@ {: group:n :}
   plan AL {: al:^ :} plan PLAN-REGION @ {: enclosing :}
   plan TREE group SOLE-UNION? if NULLABLE:NONE else
      plan NESTED-REGION dup REGION-ALLOCATOR plan PLAN-AL !
      NULLABLE:SOME dup plan PLAN-REGION !
   then {: nested :}
   group plan PLAN-OPTIONAL !
   plan PLAN-SCREENS @ VEC:COUNT {: first:n :}
   plan group items NULLABLE:SOME GROUP-SQL {: r:^ filters:^ :}
   plan PLAN-SCREENS @ VEC:COUNT {: last:n :}
   outer plan PLAN-OPTIONAL !
   r RELATION-EMPTY? 0= if r AS-IS? else false then {: as-is:bool :}
   nested MATCH nullable
      none OF
         r RELATION-EMPTY? if exit then
         plan items node KIND-OPTIONAL NEW-ITEM {: it:^ :}
         first last it SCREENS-OPENED
         plan group r filters as-is it OPTIONAL-FIELDS exit
      ENDOF
      some OF ENDOF
   ;MATCH {: rg:^ :}
   r RELATION-EMPTY? if
      al plan PLAN-AL ! enclosing plan PLAN-REGION ! rg END-REGION exit
   then
   r RELATION-BRANCHES @ NULLABLE:SOME? if
      plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
      plan WORK-AL {: wal:^ :}
      wal [type] item ALLOC:NEW {: w:^ :}
      plan group r filters as-is w OPTIONAL-FIELDS
      plan wal w w COPY-BRANCHED
      al plan PLAN-AL ! enclosing plan PLAN-REGION ! rg END-REGION
      plan items node KIND-OPTIONAL NEW-ITEM {: it:^ :}
      first last it SCREENS-OPENED  plan al w it COPY-BRANCHED
      work mark ARENA:CUT exit
   then
   r RELATION-TRIPLE @ MATCH held-triple
      none OF NULLABLE:NONE ENDOF
      lone OF drop NULLABLE:NONE ENDOF
      unfolded OF NULLABLE:SOME ENDOF
      keyed OF NULLABLE:SOME ENDOF
   ;MATCH MATCH nullable
      none OF ENDOF
      some OF {: x:^ :}
         al plan PLAN-AL ! enclosing plan PLAN-REGION !
         plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
         plan WORK-AL {: wal:^ :}
         plan wal r x COPY-UNFOLDED {: w:^ wx:^ :}
         wal filters [type] n COPY-VEC {: wf:^ :}
         rg END-REGION
         plan al w wx COPY-UNFOLDED {: c:^ cx:^ :}
         al wf [type] n COPY-VEC {: cf:^ :}
         plan items node c cx cf UNFOLDED-ITEM
         first last items dup VEC:COUNT 1- VEC:AT SCREENS-OPENED
         work mark ARENA:CUT exit
      ENDOF
   ;MATCH
   enclosing MATCH nullable
      none OF
         plan AL [type] item ALLOC:NEW {: w:^ :}
         plan group r filters as-is w OPTIONAL-FIELDS
         al plan PLAN-AL ! enclosing plan PLAN-REGION !
         plan items node KIND-OPTIONAL NEW-ITEM {: it:^ :}
         first last it SCREENS-OPENED
         al w it COPY-OPTIONAL rg END-REGION exit
      ENDOF
      some OF drop ENDOF
   ;MATCH
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: wal:^ :}
   wal [type] item ALLOC:NEW {: w:^ :}
   plan group r filters as-is w OPTIONAL-FIELDS
   wal w w COPY-OPTIONAL
   al plan PLAN-AL ! enclosing plan PLAN-REGION ! rg END-REGION
   plan items node KIND-OPTIONAL NEW-ITEM {: it:^ :}
   first last it SCREENS-OPENED  al w it COPY-OPTIONAL
   work mark ARENA:CUT ;

\ OPTIONAL-ITEM; the item it adds gets ITEM-READS, its group's reads, or 0
\ where the group's fold appended a CTE to a WITH.
: COUNTED-OPTIONAL ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   items VEC:COUNT {: at:n :} plan TABLE-MARK {: reads:n added:n :}
   plan items node OPTIONAL-ITEM
   items VEC:COUNT at = if exit then
   \ The item itself is one of the reads.
   plan ADDED-CTES added = if plan PLAN-READS @ 1- reads - else 0 then
   items at VEC:AT ITEM-READS ! ;

\ Whether a name is marked both in m and in the plan's marks; a blank
\ node shares nothing, as its label is its group's alone.
: MET? ( ^plan ^marks -- bool )
   {: plan m:^ :}
   m MARKS-NAMES @ {: a:^ :} plan PLAN-MARKS @ MARKS-NAMES @ {: b:^ :}
   plan TREE VAR-COUNT 1+ 0 ?do
      a i + c@ 0<> b i + c@ 0<> and if true unloop exit then
   loop false ;

\ No fold's bindings hold a substituted name: unmarks each in the plan's marks.
: -SUBSTITUTED ( ^plan -- )
   {: plan :} plan plan PLAN-MARKS @ MARKS-NAMES @ 0 SUBSTITUTED-NAMES! ;

\ Whether the MINUS's group binds a name the items before it bind and the
\ substitution does not; a MINUS that shares none removes nothing.
: MINUS-SHARES? ( ^plan n -- bool )
   {: plan node:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NEW-MARKS plan PLAN-MARKS @ {: built:^ :}
   plan plan TOP-LEVEL +ITEMS-BUILT
   plan -SUBSTITUTED
   plan NEW-MARKS plan plan TREE node NODE-A@ +SCOPE-READS
   plan built MET?
   work mark ARENA:CUT ;

\ The MINUS as an item, its group compiled where it folds (MINUS-STEP).
: MINUS-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan node MINUS-SHARES? 0= if exit then
   plan items node KIND-MINUS NEW-ITEM drop ;

\ BIND: an item whose place in the fold is its Extend.
: BIND-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan items node KIND-BIND NEW-ITEM drop ;

\ `v<var>k<set>`, the data table's column of variable var's keys in set s.
: KEY-COLUMN$ ( ^plan n n -- str )
   {: plan var:n s:n :}
   plan TREE {: state :}
   state s" v" var FMT:INT$ JOIN$ {: a:str :}
   state a s" k" JOIN$ {: b:str :}
   state b s FMT:INT$ JOIN$ ;

\ Appends to ks the key column of set s for variable var, its cells one key
\ each where one.
: +SET-KEY ( ^plan ^VEC:vector<data-key> n n bool -- )
   {: plan ks:^ var:n s:n one:bool :}
   plan AL [type] key ALLOC:NEW {: key:^ :}
   plan var s KEY-COLUMN$ key KEY-COL ! s key KEY-SET !
   s" " key KEY-FROM ! s" " key KEY-ON !
   s" " key KEY-SLOT-COL !
   ks VEC:PUSH {: e:^ :} key e DATA-KEY-KEY ! one e DATA-KEY-ONE ! ;

\ Set ms's entry in PLAN-TERM-PLACES for the constant named name.
: TERM-PLACE ( ^VEC:vector<member> str -- n )
   {: ms:^ name:str :}
   ms VEC:COUNT 0= if 0 exit then
   ms name FIND-MEMBER {: m:n :}
   m ms VEC:COUNT = if s" {}" else ms m VEC:AT MEMBER-KEYS @ then
   {: keys:str :}
   keys s" {}" STR:= if 0 else m 1+ then 2 *
   keys ONE-ELEMENT? if 0 else 1 then or ;

\ Where term t's entries in PLAN-TERM-PLACES start, made at its first ask:
\ they read only its key name and PLAN-MEMBERS, which a plan never changes.
: TERM-PLACES ( ^plan n -- n )
   {: plan t:n :}
   plan PLAN-TERM-STARTS @ NULL-PTR = if
      plan SYNTAX-AL plan TREE SYNTAX-NODES @ SEG-COUNT [type] u32 VEC:NEW-N
      plan PLAN-TERM-STARTS !
      plan SYNTAX-AL 0 [type] u32 VEC:NEW plan PLAN-TERM-PLACES !
   then
   plan PLAN-TERM-STARTS @ t VEC:AT {: at:^ :}
   at @ 0<> if at @ 1- exit then
   plan PLAN-TERM-PLACES @ {: kept:^ :}
   kept VEC:COUNT {: start:n :}
   plan t KEY-NAME drop {: name:str :}
   plan PLAN-MEMBERS @ {: sets:^ :}
   sets VEC:COUNT 0 ?do
      sets i VEC:AT @ name TERM-PLACE >U32 kept VEC:PUSH !
   loop
   start 1+ >U32 at ! start ;

\ Where set i lists term t, of row idx, with keys other than `{}`, puts its
\ place + 1 in found's i of count rows, made then; many's i 1 where not one key.
: +TERM-PLACES ( ^plan n n n ^u8 ^VEC:vector<nullable<VEC:vector<u32>>> -- )
   {: plan t:n idx:n count:n many found:^ :}
   plan t TERM-PLACES {: start:n :}
   plan PLAN-TERM-PLACES @ {: kept:^ :}
   found VEC:COUNT 0 ?do
      kept start i + VEC:AT @ {: e:n :}
      e 1 and 0<> if 1 >U8 many i + c! then
      e 1 rshift {: place:n :}
      place 0<> if
         found i VEC:AT {: at:^ :}
         at @ MATCH nullable
            none OF
               plan AL count [type] u32 VEC:NEW-N dup NULLABLE:SOME at !
            ENDOF
            some OF ENDOF
         ;MATCH {: p:^ :}
         place >U32 p idx VEC:AT !
      then
   loop ;

\ Column k's key columns, of variable var, where each term but UNDEF has a
\ key name, each column's places pushed to places; a set lacks one where it
\ lists none of them with keys.
: COLUMN-KEYS
   ( ^plan n n n ^VEC:vector<^VEC:vector<u32>> -- nullable<data-keys> )
   {: plan rows:n k:n var:n places:^ :}
   plan PLAN-STORE @ STORE-KEYS @ VEC:COUNT {: sets:n :}
   sets 0= if NULLABLE:NONE exit then
   plan rows k [: plan TREE swap NAMED? ;] ALL-CELLS? 0= if
      NULLABLE:NONE exit
   then
   plan TREE {: state :}
   state rows LIST-LENGTH {: count:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR sets ALLOC:BYTES drop {: many :}
   work ARENA:ALLOCATOR sets [type] nullable<VEC:vector<u32>> VEC:NEW-N
   {: found:^ :}
   0 rows begin dup 0<> while
      {: idx:n list:n :}
      state state list NODE-A@ k ROW-CELL {: t:n :}
      state t NODE-K N-UNDEF <> if
         plan t idx count many found +TERM-PLACES
      then
      idx 1+ state list NODE-B@
   repeat 2drop
   plan AL 0 [type] data-key VEC:NEW {: ks:^ :}
   sets 0 ?do
      found i VEC:AT @ MATCH nullable
         none OF ENDOF
         some OF
            places VEC:PUSH ! plan ks var i many i + c@ 0= +SET-KEY
         ENDOF
      ;MATCH
   loop
   work mark ARENA:CUT
   ks VEC:COUNT 0= if NULLABLE:NONE exit then
   plan AL [type] data-keys ALLOC:NEW {: d:^ :}
   ks d DATA-KEYS-KEYS ! rows d DATA-KEYS-ROWS ! k d DATA-KEYS-COLUMN !
   d NULLABLE:SOME ;

\ The query whose WHERE compiles, the nearest SELECT level's; 0 for none.
: COMPILING-QUERY ( ^plan -- n )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   0 ls VEC:COUNT begin over 0= over 0 > and while
      nip 1- {: k:n :} ls k VEC:AT LEVEL-QUERY k
   repeat drop ;

\ By name number, how many variable nodes the syntax holds, at most 255, in
\ the work arena.
: NAME-COUNTS ( ^plan -- ^VEC:vector<u8> )
   {: plan :}
   plan TREE {: state :}
   state VAR-COUNT 1+ {: names:n :}
   plan WORK-AL names [type] u8 VEC:NEW-N {: counts:^ :}
   state SYNTAX-NODES @ SEG-COUNT 0 ?do
      state i NODE-K N-VAR = if
         state i NODE-VALUE@ {: k:n :}
         k names < if
            counts k VEC:AT {: c:^ :}
            c c@ 255 < if c c@ 1+ >U8 c c! then
         then
      then
   loop counts ;

\ The node of list n's member numbered k, else 0.
: NAMED-NODE ( ^syntax n n -- n )
   {: state list:n k:n :}
   list begin dup 0<> while
      {: cell:n :} state cell NODE-A@ {: m:n :}
      state m k NUMBER-NAMED? if m exit then
      state cell NODE-B@
   repeat ;

\ Whether node is a member of list n.
: MEMBER-NODE? ( ^syntax n n -- bool )
   {: state list:n node:n :}
   list begin dup 0<> while
      {: cell:n :} state cell NODE-A@ node = if true exit then
      state cell NODE-B@
   repeat drop false ;

\ In the work arena, per column of VALUES node: 1 where the file header writes
\ its cell in query's projection, else 0; none where none is, or for query 0.
: PROJECTED-CELLS ( ^plan n n -- nullable<VEC:vector<u8>> )
   {: plan query:n node:n :}
   plan TREE {: state :}
   query 0= if NULLABLE:NONE exit then
   state query NODE-K N-SELECT <> if NULLABLE:NONE exit then
   state node NODE-B@ {: rows:n :}
   rows 0= if NULLABLE:NONE exit then
   state rows NODE-B@ 0<> if NULLABLE:NONE exit then
   state  state state query NODE-B@ NODE-A@  node MEMBER-NODE?
   0= if NULLABLE:NONE exit then
   state query QUERY-NAMES {: names:n :}
   state query NODE-FLAGS@ F-STAR and 0= {: named:bool :}
   state node NODE-A@ {: header:n :}
   plan WORK-AL state header LIST-LENGTH [type] u8 VEC:NEW-N {: cells:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NAME-COUNTS {: counts:^ :}
   false 0 header begin dup 0<> while
      {: any:bool k:n list:n :} state list NODE-A@ {: h:n :}
      state h NODE-VALUE@ {: m:n :}
      state names m NAMED-NODE {: p:n :}
      \ once: the reads m has when the header is its one read; a named
      \ projection adds one, `*` names a node the count already holds.
      p 0<> if 1 named if 1+ then else 0 then {: once:n :}
      once 0<> counts m VEC:AT c@ once = and {: cell:bool :}
      cell if 1 else 0 then >U8 cells k VEC:AT c!
      any cell or  k 1+  state list NODE-B@
   repeat 2drop work mark ARENA:CUT
   0= if NULLABLE:NONE else cells NULLABLE:SOME then ;

\ Whether PROJECTED-CELLS cells marks column k.
: PROJECTED-CELL? ( nullable<VEC:vector<u8>> n -- bool )
   {: cells:nullable<VEC:vector<u8>> k:n :}
   cells MATCH nullable
      none OF false ENDOF
      some OF k VEC:AT c@ 0<> ENDOF
   ;MATCH ;

\ The data block's columns but those cells marks: each variable a term,
\ always bound unless an UNDEF is in its column, with its COLUMN-KEYS; and
\ their key columns' places, by column and key. A marked one's variable
\ still counts its read here, where a rejection points.
: DATA-COLUMNS ( ^plan n nullable<VEC:vector<u8>> -- ^VEC:vector<binding>
      ^VEC:vector<^VEC:vector<u32>> )
   {: plan node:n cells:nullable<VEC:vector<u8>> :}
   plan TREE {: state :}
   state node NODE-B@ {: rows:n :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   plan AL 0 [type] ^VEC:vector<u32> VEC:NEW {: places:^ :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      plan state list NODE-A@ VAR {: var:n :}
      cells k PROJECTED-CELL? 0= if
         cols var GENERIC plan PLAN-EMPTY @ s" " BIND
         cols LAST {: b:^ :}
         state rows k UNDEF-AT? 0= b BINDING-ALWAYS!
         plan rows k b BINDING-VAR @ places COLUMN-KEYS b BINDING-DATA !
      then
      k 1+ state list NODE-B@
   repeat 2drop cols places ;

\ Appends `,` and the keys of term t, in row idx, for key column e of
\ places p: an array, `[1]` of it for one key, NULL for UNDEF.
: +KEYS-CELL ( ^plan ^rel n n ^data-key ^VEC:vector<u32> -- )
   {: plan v:^ t:n idx:n e:^ p:^ :}
   v s" ," +SQL
   plan TREE t NODE-K N-UNDEF = if v s" NULL" +SQL exit then
   e DATA-KEY-KEY @ {: key:^ :}
   p idx VEC:AT @ {: m:n :}
   m 0= if s" {}" else
      plan PLAN-MEMBERS @ key KEY-SET @ VEC:AT @ m 1- VEC:AT MEMBER-KEYS @
   then {: keys:str :}
   e DATA-KEY-ONE @ {: one:bool :}
   one if v s" (" +SQL then
   plan keys key v +KEYS-ARRAY
   one if v s" )[1]" +SQL then ;

\ Appends the cells of the row, row idx, of the key columns of d, j the
\ first's in places; answers the next's.
: +DATA-CELLS ( ^plan ^rel n n ^data-keys ^VEC:vector<^VEC:vector<u32>>
      n -- n )
   {: plan v:^ row:n idx:n d:^ places:^ j:n :}
   plan TREE row d DATA-KEYS-COLUMN @ ROW-CELL {: t:n :}
   d DATA-KEYS-KEYS @ {: ks:^ :}
   ks VEC:COUNT 0 ?do
      plan v t idx ks i VEC:AT places j i + VEC:AT @ +KEYS-CELL
   loop j ks VEC:COUNT + ;

\ Appends the cells of the row, row idx, of each key column of cols, of
\ DATA-COLUMNS' places.
: +KEY-CELLS ( ^plan ^rel n n ^VEC:vector<binding>
      ^VEC:vector<^VEC:vector<u32>> -- )
   {: plan v:^ row:n idx:n cols:^ places:^ :}
   0 cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-DATA @ MATCH nullable
         none OF ENDOF
         some OF {: j:n d:^ :} plan v row idx d places j +DATA-CELLS ENDOF
      ;MATCH
   loop drop ;

\ Appends the row `(t,...)`, row idx, each term but those cells marks a
\ parameter, UNDEF NULL, then its key cells.
: +DATA-ROW ( ^plan ^rel n n ^VEC:vector<binding> nullable<VEC:vector<u8>>
      ^VEC:vector<^VEC:vector<u32>> -- )
   {: plan v:^ row:n idx:n cols:^ cells:nullable<VEC:vector<u8>>
      places:^ :}
   plan TREE {: state :}
   v s" (" +SQL
   false 0 row begin dup 0<> while
      {: more:bool k:n list:n :} state list NODE-A@ {: term:n :}
      cells k PROJECTED-CELL? if more else
         more if v s" ," +SQL then
         state term NODE-K N-UNDEF = if v s" NULL::jsonb" +SQL
         else plan v term +TERM-ARG then true
      then
      k 1+ state list NODE-B@
   repeat 2drop drop plan v row idx cols places +KEY-CELLS v s" )" +SQL ;

\ Appends `,` and the name of each key column of cols; answers their
\ count.
: +KEY-NAMES ( ^rel ^VEC:vector<binding> -- n )
   {: v:^ cols:^ :}
   0 cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-DATA @ MATCH nullable
         none OF ENDOF
         some OF
            DATA-KEYS-KEYS @ {: ks:^ :}
            ks VEC:COUNT 0 ?do
               v s" ," +SQL v ks i VEC:AT DATA-KEY-KEY @ KEY-COL @ +SQL
            loop ks VEC:COUNT +
         ENDOF
      ;MATCH
   loop ;

\ The data block as a derived table of cols, `(SELECT * FROM (VALUES ...)
\ AS d(vK,...,vKkS,...))`, without the cells cells marks; with no columns,
\ one empty solution per row.
: DATA-TABLE ( ^plan n ^VEC:vector<binding> nullable<VEC:vector<u8>>
      ^VEC:vector<^VEC:vector<u32>> -- ^rel )
   {: plan node:n cols:^ cells:nullable<VEC:vector<u8>> places:^ :}
   plan TREE {: state :}
   state node NODE-B@ {: rows:n :}
   plan NEW-SQL {: v:^ :}
   cols VEC:COUNT 0= if
      v s" (SELECT FROM generate_series(1," +SQL
      v state rows LIST-LENGTH +INT v s" ))" +SQL
      v exit
   then
   v s" (SELECT * FROM (VALUES " +SQL
   0 rows begin dup 0<> while
      {: idx:n list:n :}
      list rows <> if v s" ," +SQL then
      plan v state list NODE-A@ idx cols cells places +DATA-ROW
      idx 1+ state list NODE-B@
   repeat 2drop
   v s" ) AS d(" +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      v cols i VEC:AT BINDING-VAR @ +NAME
   loop v cols +KEY-NAMES cols VEC:COUNT + plan swap CHECK-WIDTH
   v s" ))" +SQL v ;

\ VALUES: its data block as a joined derived table, without the columns
\ the projection writes; one with no rows is statically empty, and one row
\ with no column left, one empty solution, adds no item.
: VALUES-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan COMPILING-QUERY node PROJECTED-CELLS
   {: cells:nullable<VEC:vector<u8>> :}
   plan node cells DATA-COLUMNS {: cols:^ places:^ :}
   plan TREE node NODE-B@ {: rows:n :}
   rows 0= if
      plan items node plan NEW-SQL cols 0 true CHILD-ITEM
   else
      cols VEC:COUNT 0=  plan TREE rows NODE-B@ 0=  and if
         work mark ARENA:CUT exit
      then
      plan plan node cols cells places DATA-TABLE cols SUBSTITUTED {: t:^ :}
      plan items node t cols 1 false CHILD-ITEM
   then work mark ARENA:CUT
   items dup VEC:COUNT 1- VEC:AT {: it:^ :}
   KIND-VALUES it ITEM-KIND !  true it ITEM-WHOLE ! ;

\ Runs q on x, a variable and its term for each cell of a VALUES in query's
\ WHERE that PROJECTED-CELLS marks, no UNDEF, whose variable bs lacks.
: EACH-CELL ( n ^plan n ^VEC:vector<binding> [ n n n -- n ] -- n )
   {: plan query:n bs:^ q :}
   plan TREE {: state :}
   state state query NODE-B@ NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K N-VALUES = if
         plan query node PROJECTED-CELLS MATCH nullable
            none OF ENDOF
            some OF {: cells:^ :}
               0 state node NODE-A@ state state node NODE-B@ NODE-A@
               begin over 0<> while
                  {: k:n h:n c:n :} state c NODE-A@ {: t:n :}
                  cells k VEC:AT c@ 0<> state t NODE-K N-UNDEF <> and if
                     plan state h NODE-A@ VAR {: var:n :}
                     bs var FIND-VAR 0< if var t q execute then
                  then
                  k 1+ state h NODE-B@ state c NODE-B@
               repeat 2drop drop
            ENDOF
         ;MATCH
      then state list NODE-B@
   repeat drop ;

\ r binds each variable EACH-CELL finds to the cell, in room reserved first
\ so that no push moves the bindings.
: +CELL-BINDINGS ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   0 plan query bs [: 2drop 1+ ;] EACH-CELL  work mark ARENA:CUT
   bs swap bs VEC:COUNT + VEC:RESERVE-N
   0 plan query bs
   [: plan swap TERM-ARG bs -rot GENERIC swap s" " BIND ;] EACH-CELL drop
   work mark ARENA:CUT ;

\ A VALUES its IN filter lowers, as an item that only narrows: columns would
\ number its variable before later triples' and rename the SQL's columns.
: NARROWING-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan items node KIND-NARROWING PUSH-ITEM {: it:^ :}
   plan 0 NEW-BINDINGS NULLABLE:SOME it ITEM-COLUMNS !
   true it -1 NEW-CHOICE CHOICE-ALIVE ! ;

\ Drops the narrowing items, the others kept in order.
: DROP-NARROWING ( ^VEC:vector<item> -- )
   {: items:^ :}
   [type] item width>n {: w:n :}
   0 items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it ITEM-KIND @ KIND-NARROWING KIND-EQ 0= if
         dup i <> if it BYTE-VIEW over items swap VEC:AT BYTE-VIEW w BYTE-COPY then 1+
      then
   loop items swap VEC:RESIZE-N ;

\ Whether each one-term row's term is untyped and no two rows hold one;
\ reading makes one node per term, so a set of term node indexes finds repeats.
: DISTINCT-TERMS? ( ^plan n -- bool )
   {: plan rows:n :}
   plan TREE {: state :}
   0 rows begin dup 0<> while
      {: k:n list:n :}
      plan state state list NODE-A@ NODE-A@ UNTYPED? 0= if false exit then
      k 1+  state list NODE-B@
   repeat drop {: n:n :}
   n 2 * 1 begin 2dup > while 2 * repeat nip {: cap:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL cap [type] n VEC:NEW-N 0 VEC:AT {: keys:^ :}
   plan WORK-AL cap [type] n VEC:NEW-N 0 VEC:AT {: used:^ :}
   rows begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-A@ {: t:n :}
      keys used cap t HM:PROBE cells {: at:n :}
      used at + @ 0<> if work mark ARENA:CUT false exit then
      1 used at + !  t keys at + !
      state list NODE-B@
   repeat drop work mark ARENA:CUT true ;

: VAR-NAMED? ( ^syntax n str -- bool )
   {: state node:n name:str :}
   state node NODE-K N-VAR <> if false exit then
   state node TEXT$ name STR:= ;

\ Whether pattern n, a triple or one with more objects, names the variable.
: BINDS? ( ^syntax n str -- bool )
   {: state t:n name:str :}
   state t NODE-K {: k:n :}
   k N-TRIPLE <> k N-OBJECTS <> and if false exit then
   state state t NODE-A@ name VAR-NAMED? if true exit then
   state state t NODE-B@ name VAR-NAMED? if true exit then
   state state t NODE-C@ name VAR-NAMED? if true exit then
   k N-OBJECTS <> if false exit then
   state t NODE-D@ begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ name VAR-NAMED? if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether item n's solutions depend on the variables bound before it.
: ORDERED? ( ^syntax n -- bool )
   NODE-K dup N-OPTIONAL = over N-MINUS = or swap N-BIND = or ;

\ Whether test holds of a node of the path above any negated set.
: SOME-NODE? ( ^syntax n [ ^syntax n -- bool ] -- bool )
   {: state path:n test :}
   path begin {: node:n :}
      state node NODE-K N-PATH <> if false exit then
      state node test execute if true exit then
      state node NEGATED? if false exit then
      state node NODE-B@ dup 0<> if
         state swap test RECURSE if true exit then
      else drop then
      state node NODE-A@
   again ;

\ Whether the path has a walk in it.
: WALKED? ( ^syntax n -- bool ) [: WALK? ;] SOME-NODE? ;

\ Whether pattern n has a walk with the variable at an end.
: WALK-END? ( ^syntax n str -- bool )
   {: state t:n name:str :}
   state t name BINDS? 0= if false exit then
   state state t NODE-B@ WALKED? ;

\ Whether an N-SELECT at or below top, in an EXISTS's group too, has
\ F-ORDERED.
: READ-ORDERED? ( ^syntax n -- bool )
   {: state top:n :}
   top begin dup 0<> while
      state over NODE-FLAGS@ F-ORDERED and 0<> if drop true exit then
      state swap NODE-PARTS nip nip nip
   repeat drop false ;

\ Whether expression e is the same at each read and is no fence: it calls no
\ RAND, UUID, STRUUID or EXISTS and builds no value.
: PLAIN-VALUE? ( ^syntax n -- bool )
   {: state e:n :}
   state e VOLATILE? state e BUILT? or if false exit then
   false state e [: EXISTS-LEAF ;] WALK 0= ;

\ Whether each expression of the list, an alias's own, is a PLAIN-VALUE?.
: PLAIN-VALUES? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: at:n :} state at NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if state e NODE-A@ else e then
      state swap PLAIN-VALUE? 0= if false exit then
      state at NODE-B@
   repeat drop true ;

\ Whether the query's modifiers and projection give the same rows at each
\ read: no ORDER BY, slice or aggregate but COUNT.
: PLAIN-QUERY? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :} state m NODE-K {: k:n :}
      k N-HAVING = if
         state state m NODE-A@ PLAIN-VALUES? 0= if false exit then
      else k N-GROUPBY <> if false exit then then
      state list NODE-B@
   repeat drop
   state query READ-ORDERED? if false exit then
   state state query QUERY-AGGREGATES PLAIN-VALUES? 0= if false exit then
   state state query KEY-LIST PLAIN-VALUES? 0= if false exit then
   state query NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if
         state state e NODE-A@ PLAIN-VALUE? 0= if false exit then
      then state list NODE-B@
   repeat drop true ;

\ Whether `=` on a column of pattern node's table may reach an index, each
\ read giving the same rows: a triple, FILTER, BIND, group, UNION, GRAPH or
\ sub-SELECT.
: PLAIN-PATTERN? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE {: state :}
   state node NODE-K {: k:n :}
   k N-TRIPLE = k N-OBJECTS = or if state state node NODE-B@ WALKED? 0= exit then
   k N-SELECT = if
      plan node PLAIN-QUERY? 0= if false exit then
      plan state node NODE-B@ RECURSE exit
   then
   k N-FILTER = if
      state state node NODE-A@ VOLATILE? 0= state node READ-ORDERED? 0= and exit
   then
   k N-BIND = if state state node NODE-A@ PLAIN-VALUE? exit then
   k N-GRAPH = if plan state node NODE-B@ RECURSE exit then
   k N-UNION = if
      plan state node NODE-A@ RECURSE plan state node NODE-B@ RECURSE and exit
   then
   k N-GROUP <> if false exit then
   state node NODE-A@ begin dup 0<> while
      {: list:n :} plan state list NODE-A@ RECURSE 0= if false exit then
      state list NODE-B@
   repeat drop true ;

\ Whether the query projects var as itself, as a key of its GROUP BY where
\ it groups.
: PROJECTS-PLAIN? ( ^plan n n -- bool )
   {: plan query:n var:n :}
   plan TREE {: state :} plan var NAME-NUMBER {: k:n :}
   state query NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if
         state state e NODE-B@ k NUMBER-NAMED? if false exit then
      then state list NODE-B@
   repeat drop
   plan query GROUPS? if state state query KEY-LIST k LIST-NAMED? exit then
   plan query var PROJECTS? ;

\ Whether a triple of each branch of pattern node names var, through a
\ PLAIN-PATTERN? sub-SELECT that projects it plain too.
: NAMES? ( ^plan n n -- bool )
   {: plan node:n var:n :}
   plan TREE {: state :}
   state node NODE-K {: k:n :}
   k N-TRIPLE = k N-OBJECTS = or if plan node var PATTERN-BINDS? exit then
   k N-SELECT = if
      plan node PLAIN-PATTERN? 0= if false exit then
      plan node var PROJECTS-PLAIN? 0= if false exit then
      plan state node NODE-B@ var RECURSE exit
   then
   k N-GRAPH = if plan state node NODE-B@ var RECURSE exit then
   k N-UNION = if
      plan state node NODE-A@ var RECURSE
      plan state node NODE-B@ var RECURSE and exit
   then
   k N-GROUP <> if false exit then
   state node NODE-A@ begin dup 0<> while
      {: list:n :} plan state list NODE-A@ var RECURSE if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether test holds of some part of triple t, a list's objects included.
: SOME-PART? ( ^syntax n [ n -- bool ] -- bool )
   {: state t:n test :}
   3 0 do
      state t i PART test execute if true unloop exit then
   loop
   state t NODE-K N-OBJECTS <> if false exit then
   state t NODE-D@ begin dup 0<> while
      {: cell:n :} state cell NODE-A@ test execute if true exit then
      state cell NODE-B@
   repeat drop false ;

\ Whether a triple of the group names the variable numbered k.
: TRIPLE-NAMES? ( ^syntax n n -- bool )
   {: state group:n k:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K {: kind:n :}
      kind N-TRIPLE = kind N-OBJECTS = or if
         state node [: state swap k NUMBER-NAMED? ;] SOME-PART?
         if true exit then
      then
      state list NODE-B@
   repeat drop false ;

\ Whether ok and the leaf is no EXISTS call, nor a variable no triple of
\ the group names; what WALK walks next.
: NAMED-LEAF ( bool ^syntax n n -- bool n )
   {: ok:bool state leaf:n group:n :}
   state leaf NODE-K {: k:n :}
   k N-CALL = if state leaf EXISTS-CALL? if false 0 exit then then
   k N-VAR = if state group state leaf NODE-VALUE@ TRIPLE-NAMES? ok and
   else ok then
   state leaf OPERAND ;

\ Whether the group's patterns are all joined, as the header says. A FILTER
\ with an EXISTS keeps the group apart, as the EXISTS reads the group's
\ active graph, and so does one with a volatile call, which draws once per
\ row it tests.
: JOINED? ( ^syntax n -- bool )
   {: state group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K {: k:n :}
      k N-OPTIONAL = k N-MINUS = or k N-BIND = or if false exit then
      k N-FILTER = if
         state node NODE-A@ {: e:n :}
         state e VOLATILE? if false exit then
         true state e [: group NAMED-LEAF ;] WALK 0= if false exit then
      then
      state list NODE-B@
   repeat drop true ;

\ Whether ITEMS adds the nested group's items to top's: JOINED? admits
\ it, or it ends a chain of SOLE-GROUPs from top, no OPTIONAL's group.
: MERGED? ( ^plan n n -- bool )
   {: plan top:n node:n :}
   plan TREE {: state :}
   state node JOINED? if true exit then
   top plan PLAN-OPTIONAL @ = if false exit then
   top begin state swap SOLE-GROUP dup 0<> while
      dup node = if drop true exit then
   repeat drop false ;

\ Whether member x is a triple of a walk.
: WALK-TRIPLE? ( ^syntax n -- bool )
   {: state x:n :}
   state x NODE-K N-TRIPLE <> if false exit then
   state x NODE-B@ {: verb:n :}
   state verb NODE-K N-PATH <> if false exit then
   state verb WALK? ;

\ Whether test holds of an end of each triple of the group whose path is
\ a `*` or `?` between two variables or blank nodes.
: ZERO-ENDS? ( ^syntax n [ n -- bool ] -- bool )
   {: state group:n test :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x WALK-TRIPLE? if
         state x NODE-A@ {: s:n :} state x NODE-C@ {: o:n :}
         state state x NODE-B@ OP-ONE-OR-MORE OP? 0=
         state s VARIABLE? and state o VARIABLE? and if
            s test execute o test execute or 0= if false exit then
         then
      then
      state list NODE-B@
   repeat drop true ;

\ The group of the call where FILTER node is one positive EXISTS, that
\ group of FILTERs and triples, each of no path or WALK-TRIPLE?, else 0.
: EXISTS-GROUP ( ^syntax n -- n )
   {: state node:n :}
   state node NODE-K N-FILTER <> if 0 exit then
   state node NODE-A@ {: e:n :}
   state e NODE-K N-CALL <> if 0 exit then
   state e OP-EXISTS OP? 0= if 0 exit then
   state e NODE-A@ {: g:n :}
   state g NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K {: k:n :}
      k N-TRIPLE = k N-OBJECTS = or if
         state state x NODE-B@ NODE-K N-PATH = if
            state x WALK-TRIPLE? 0= if 0 exit then
         then
      else k N-FILTER <> if 0 exit then then
      state list NODE-B@
   repeat drop g ;

\ Whether e is a positive EXISTS call or a conjunct of e's `&&` chain is.
: EXISTS-CONJUNCT? ( ^syntax n -- bool )
   {: state e:n :}
   state e OP-AND OP? if
      state state e NODE-A@ RECURSE if true exit then
      state state e NODE-B@ RECURSE exit
   then
   state e OP-EXISTS OP? ;

\ Whether a FILTER of group holds EXISTS-CONJUNCT?.
: NESTS-EXISTS? ( ^syntax n -- bool )
   {: state group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = if
         state state x NODE-A@ EXISTS-CONJUNCT? if true exit then
      then
      state list NODE-B@
   repeat drop false ;

\ Whether a triple of group has a path.
: GROUP-WALKS? ( ^syntax n -- bool )
   {: state group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-TRIPLE = if
         state state x NODE-B@ NODE-K N-PATH = if true exit then
      then
      state list NODE-B@
   repeat drop false ;

\ Whether g, the EXISTS-GROUP of a FILTER of group top, merges as the
\ header says, walks whether into the group ONCE+ compiles.
: MERGES? ( ^syntax n n bool -- bool )
   {: state top:n g:n walks:bool :}
   state g GROUP-WALKS? 0= if state g NESTS-EXISTS? exit then
   walks 0= if false exit then
   state g [: state swap VARIABLE-NUMBER state top rot TRIPLE-NAMES? ;]
   ZERO-ENDS? ;

\ Whether x is no variable or blank node, a variable a triple of top names,
\ or named by no item of top but node, whose namings others counts.
: NAME-KEPT? ( n ^plan ^VEC:vector<u32> n n -- bool )
   {: x:n plan others:^ top:n node:n :}
   plan TREE {: state :}
   state x VARIABLE? 0= if true exit then
   state x VARIABLE-NUMBER {: k:n :}
   k 0<> if state top k TRIPLE-NAMES? if true exit then then
   plan x NAMING-KEY {: key:n :}
   key 0<> key others VEC:COUNT < and if others key VEC:AT @ 0= exit then
   state top NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: y:n :}
      y node <> if plan y 0 x HOLDS-VAR? if false exit then then
      state list NODE-B@
   repeat drop true ;

\ Whether NAME-KEPT? holds of each part of the triples of g, an
\ EXISTS-GROUP, and of those of each EXISTS-GROUP of its FILTERs that
\ MERGES?, which ITEMS may add too.
: NAMES-KEPT? ( ^plan ^VEC:vector<u32> n n n bool -- bool )
   {: plan others:^ top:n node:n g:n walks:bool :}
   plan TREE {: state :}
   state g NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = if
         state x EXISTS-GROUP {: inner:n :}
         inner 0<> if state g inner walks MERGES? else false then if
            plan others top node inner walks RECURSE 0= if false exit then
         then
      else
         state x [: plan others top node NAME-KEPT? 0= ;] SOME-PART?
         if false exit then
      then
      state list NODE-B@
   repeat drop true ;

\ Adds delta to counts for the namings of each item of top but node.
: +OTHER-COUNTS ( ^plan ^VEC:vector<u32> n n n -- )
   {: plan counts:^ top:n node:n delta:n :}
   plan TREE {: state :}
   state top NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: y:n :}
      y node <> if plan counts y delta +NAME-COUNTS then
      state list NODE-B@
   repeat drop ;

\ Whether ITEMS adds the group of FILTER node's EXISTS to top's, top the
\ group of an EXISTS call or of one merged into it, as the header says;
\ walks whether top is, or is merged into, the group ONCE+ compiles.
: EXISTS-MERGED? ( ^plan n n bool -- bool )
   {: plan top:n node:n walks:bool :}
   plan TREE top VOLATILE? if false exit then
   plan TREE node EXISTS-GROUP {: g:n :}
   g 0= if false exit then
   plan TREE top g walks MERGES? 0= if false exit then
   plan QUERY-COUNTS KEY-COUNTS-MEMBERS @ {: others:^ :}
   plan others top node 1 +OTHER-COUNTS
   plan others top node g walks NAMES-KEPT? {: kept:bool :}
   plan others top node -1 +OTHER-COUNTS  kept ;

\ The index of the source whose named graph a GRAPH <iri> of a joined
\ group makes active, else -1.
: JOINED-GRAPH ( ^plan n -- n )
   {: plan node:n :}
   plan TREE {: state :}
   state node NODE-A@ {: g:n :}
   state g VARIABLE? state state node NODE-B@ JOINED? 0= or
   if -1 exit then
   plan PLAN-STORE @ STORE-GRAPHS @ {: firsts:^ :}
   firsts VEC:COUNT 0 ?do
      firsts i VEC:AT @ {: k:n :}
      plan g 0 k READS? if k unloop exit then
   loop -1 ;

\ Whether a pattern of the group, or of a group or GRAPH group ITEMS
\ merges into top's items, has a walk with the variable at an end.
: WALK-ENDED? ( ^plan n n str -- bool )
   {: plan top:n group:n name:str :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node name WALK-END? if true exit then
      state node NODE-K N-GROUP = if
         plan top node MERGED? if
            plan top node name RECURSE if true exit then
         then
      then
      state node NODE-K N-GRAPH = if
         plan node JOINED-GRAPH 0< 0= if
            plan top state node NODE-B@ name RECURSE if true exit then
         then
      then
      state list NODE-B@
   repeat drop false ;

\ Appends to vs each VALUES of the group and of the groups and GRAPH groups
\ ITEMS merges into top's items.
: +GROUP-VALUES ( ^plan n n ^VEC:vector<n> -- )
   {: plan top:n group:n vs:^ :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K case
         N-VALUES of node vs VEC:PUSH ! endof
         N-GROUP of
            plan top node MERGED? if plan top node vs RECURSE then
         endof
         N-GRAPH of
            plan node JOINED-GRAPH 0< 0= if
               plan top state node NODE-B@ vs RECURSE
            then
         endof
      endcase
      state list NODE-B@
   repeat drop ;

\ Past 4 groups an index costs least, measured at 8 to 64 of them.
4 constant GATHERED-SCAN-MOST

\ The group's +GROUP-VALUES, made at its first ask: MERGED? tests PLAN-OPTIONAL
\ against it, equal at each ask or none, as +JOINED-VALUES stops at an OPTIONAL.
: GATHERED@ ( ^plan n -- nullable<VEC:vector<n>> )
   {: plan group:n :}
   plan PLAN-GATHERED @ MATCH nullable
      none OF
         plan SYNTAX-AL 0 [type] gathered VEC:NEW
         dup NULLABLE:SOME plan PLAN-GATHERED !
      ENDOF
      some OF ENDOF
   ;MATCH {: all:^ :}
   plan PLAN-GATHERED-INDEX @ all VEC:COUNT group
   [: all swap 1- VEC:AT GATHERED-GROUP @ group = ;] FIND-ENTRY {: at:n :}
   at 0<> if all at 1- VEC:AT GATHERED-VALUES @ exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: made:^ :}
   plan group group made +GROUP-VALUES
   made VEC:COUNT 0= if NULLABLE:NONE
   else plan SYNTAX-AL made [type] n COPY-VEC NULLABLE:SOME
   then {: vs:nullable<VEC:vector<n>> :}
   work mark ARENA:CUT
   all VEC:PUSH {: g:^ :}
   group g GATHERED-GROUP !  vs g GATHERED-VALUES !
   all VEC:COUNT GATHERED-SCAN-MOST > if
      plan PLAN-GATHERED-INDEX plan SYNTAX-AL all VEC:COUNT group
      [: all swap 1- VEC:AT GATHERED-GROUP @ ;] INDEX-NEWEST
   then vs ;

: +LEVEL-VALUES ( ^plan ^level ^VEC:vector<n> -- )
   {: plan o:^ vs:^ :}
   plan o LEVEL-NODE @ GATHERED@ MATCH nullable
      none OF ENDOF
      some OF {: es:^ :}
         es VEC:COUNT 0 ?do es i VEC:AT @ vs VEC:PUSH ! loop
      ENDOF
   ;MATCH ;

\ Appends to vs each VALUES joined around the top level's group, out to an
\ OPTIONAL or a marker: where apart, those past a UNION or GRAPH, else the rest.
: +JOINED-VALUES ( ^plan ^VEC:vector<n> bool -- )
   {: plan vs:^ apart:bool :}
   plan TREE {: state :}
   plan PLAN-LEVELS @ {: ls:^ :}
   false ls VEC:COUNT 1- begin dup 0 > while
      1- {: parted:bool k:n :}
      ls k VEC:AT {: l:^ :}
      l LEVEL-KIND @ EDGE-GROUP EDGE-EQ 0= if exit then
      state state l LEVEL-CELL @ NODE-A@ NODE-K {: kind:n :}
      kind N-OPTIONAL = if exit then
      ls k ITEMS-LEVEL {: owner:n :}
      kind N-GROUP <> parted or {: now:bool :}
      apart if now else now 0= then
      if plan ls owner VEC:AT vs +LEVEL-VALUES then now owner
   repeat 2drop ;

\ The part of triple n that names the variable, else -1.
: NAMED-PART ( ^syntax n str -- n )
   {: state t:n name:str :}
   3 0 do
      state state t i PART name VAR-NAMED? if i unloop exit then
   loop -1 ;

\ Whether triple n, verb no path, names the variable at a part that records
\ of one source holding it read, where its IN lowers.
: ONE-SOURCE-READS? ( ^plan n str -- bool )
   {: plan t:n name:str :}
   plan TREE {: state :}
   state t NODE-K {: kind:n :}
   kind N-TRIPLE <> kind N-OBJECTS <> and if false exit then
   state state t NODE-B@ NODE-K N-PATH = if false exit then
   state t name NAMED-PART {: k:n :}
   k 0< if false exit then
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan t PART-TESTS {: parts:^ :}
   INDEXES
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan parts i -1 HOLDS-PARTS? if plan swap i +WORK-INDEX then
   loop MATCH nullable
      none OF false ENDOF
      some OF {: recs:^ :} plan recs 0 RUN-STOP recs VEC:COUNT = ENDOF
   ;MATCH
   work mark ARENA:CUT ;

\ Whether item n is a GRAPH of the variable.
: GRAPH-OF? ( ^plan n str -- bool )
   {: plan node:n name:str :}
   plan TREE {: state :}
   state node NODE-K N-GRAPH <> if false exit then
   state state node NODE-A@ name VAR-NAMED? ;

\ Whether an item of the group before list cell at, or after it with no
\ ORDERED? item between, meets test for the variable.
: NEAR? ( ^plan n n str [ ^plan n str -- bool ] -- bool )
   {: plan group:n at:n name:str test :}
   plan TREE {: state :}
   state group NODE-A@ begin dup at <> while
      {: list:n :}
      plan state list NODE-A@ name test execute if true exit then
      state list NODE-B@
   repeat
   state swap NODE-B@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: item:n :}
      plan item name test execute if true exit then
      state item ORDERED? if false exit then
      state list NODE-B@
   repeat drop false ;

\ The name of the VALUES' first variable.
: VALUES-VAR$ ( ^syntax n -- str )
   {: state node:n :} state state state node NODE-A@ NODE-A@ TEXT$ ;

\ Whether the VALUES has one variable, which ends no walk of top, and
\ its rows are distinct untyped terms.
: TERMS-ONLY? ( ^plan n n -- bool )
   {: plan top:n node:n :}
   plan TREE {: state :}
   state node NODE-A@ {: names:n :}
   state names NODE-B@ 0<> if false exit then
   state node NODE-B@ {: rows:n :}
   rows 0= if false exit then
   plan rows DISTINCT-TERMS? 0= if false exit then
   plan top top state node VALUES-VAR$ WALK-ENDED? 0= ;

\ Whether the VALUES at list cell at is of the variable, has no rows, is
\ known or TERMS-ONLY? admits it, and a GRAPH of the variable meets it.
: PICKS? ( ^plan n n n str n -- bool )
   {: plan top:n group:n at:n name:str known:n :}
   plan TREE {: state :}
   state at NODE-A@ {: v:n :}
   state v NODE-K N-VALUES <> if false exit then
   state v VALUES-VAR$ name STR:= 0= if false exit then
   state v NODE-B@ 0<> v known <> and if
      plan top v TERMS-ONLY? 0= if false exit then
   then
   plan group at name [: GRAPH-OF? ;] NEAR? ;

\ The group's first VALUES of the variable that PICKS? admits, else 0;
\ known is 0 or a VALUES that TERMS-ONLY? admitted for top.
: PICKER ( ^plan n n str n -- n )
   {: plan top:n group:n name:str known:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :}
      plan top group list name known PICKS?
      if state list NODE-A@ exit then
      state list NODE-B@
   repeat drop 0 ;

\ The VALUES whose graphs alone GRAPH node's variable can be, else 0.
: GRAPH-PICKS ( ^plan n n n -- n )
   {: plan top:n group:n node:n :}
   plan TREE {: state :}
   state node NODE-A@ {: g:n :}
   state g NODE-K N-VAR <> if 0 exit then
   plan top group state g TEXT$ 0 PICKER ;

\ The FILTER `?v IN (t, ...)` of the one-variable VALUES' terms, placed
\ at the VALUES.
: IN-FILTER ( ^plan n -- n )
   {: plan node:n :}
   plan TREE {: state :}
   state node 0 COLUMN-TERMS {: terms:n :}
   state state node NODE-A@ NODE-A@ {: var:n :}
   state node NODE-TOKEN@ {: at:n :}
   state N-BINARY s" IN" var terms at OPERATOR-NODE {: e:n :}
   state N-FILTER e UNARY-NODE {: f:n :}
   state f at NODE-TOKEN! f ;

\ Whether a triple of the block of triples after list cell at, FILTERs
\ aside, names the variable name.
: BLOCK-BINDS? ( ^syntax n str -- bool )
   {: state at:n name:str :}
   state at NODE-B@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: p:n :}
      state p NODE-K {: k:n :}
      k N-FILTER <> if
         k N-TRIPLE <> k N-OBJECTS <> and if false exit then
         state p name BINDS? if true exit then
      then
      state list NODE-B@
   repeat drop false ;

\ Whether the VALUES at cell at opens top's own group, FILTERs aside, no
\ triple of the block of triples after it names its variable, and the
\ substitution leaves that variable unbound.
: OPENS-GROUP? ( ^plan n n n n -- bool )
   {: plan top:n group:n at:n node:n :}
   plan TREE {: state :}
   group top <> if false exit then
   state group NODE-A@ begin dup at <> while
      {: list:n :}
      state state list NODE-A@ NODE-K N-FILTER <> if false exit then
      state list NODE-B@
   repeat drop
   state at state node VALUES-VAR$ BLOCK-BINDS? if false exit then
   plan state state node NODE-A@ NODE-A@ FOUND-VAR {: var:n :}
   var 0< if true exit then
   plan plan PLAN-OUTER @ var BOUND-IN NULLABLE:SOME? 0= ;

\ VALUES at cell at, as the file header says: no item, `?v IN (terms)` or
\ its joined table.
: +VALUES ( ^plan n n n n ^VEC:vector<item> ^VEC:vector<n> -- )
   {: plan top:n group:n at:n node:n items:^ filters:^ :}
   plan top node TERMS-ONLY? if
      plan TREE node VALUES-VAR$ {: name:str :}
      plan top group name node PICKER node = if exit then
      plan group at name [: ONE-SOURCE-READS? ;] NEAR?
      plan top group at node OPENS-GROUP? 0= and if
         plan node IN-FILTER filters VEC:PUSH !
         plan items node NARROWING-ITEM exit
      then
   then plan items node VALUES-ITEM ;

: GROUP-NODE ( ^plan n -- n )
   {: plan triple:n :}
   plan TREE {: state :}
   state N-GROUP ADD-NODE {: g:n :}
   state g state triple NODE-TOKEN@ NODE-TOKEN!
   state triple 0 CONS state g rot NODE-A! g ;

\ The directions of !(...)'s members: 1 for a forward one, 2 for an inverse
\ one, 3 for both.
: WAYS ( ^syntax n -- n )
   {: state path:n :}
   0 state path NODE-A@ begin dup 0<> while
      {: ways:n list:n :}
      state state list NODE-A@ OP-INVERSE OP? if 2 else 1 then ways or
      state list NODE-B@
   repeat drop ;

\ s !(...) o's triple of its members of one direction, the inverse ones'
\ with s and o swapped (SPARQL 1.1 section 18.2.2.9).
: ONE-WAY ( ^plan n n n n bool -- n )
   {: plan at:n s:n path:n o:n inverse:bool :}
   plan TREE {: state :}
   state N-PATH s" !" state state path NODE-A@ inverse MEMBERS 0 at
   OPERATOR-NODE {: p:n :}
   inverse if plan at o p s else plan at s p o then TRIPLE-NODE ;

\ Whether the path's triple is a UNION of others: `|`, or !(...) of both
\ directions or its inverse; the parser moves `^` inside `|`.
: UNION-PATH? ( ^syntax n -- bool )
   {: state path:n :}
   state path OP-INVERSE OP? if state state path NODE-A@ RECURSE exit then
   state path NEGATED? if state path WAYS 3 = exit then
   state path OP-ALTERNATIVE OP? ;

\ The members of path's `|` chain.
: CHAIN-MEMBERS ( ^syntax n -- n )
   {: state path:n :}
   state path OP-ALTERNATIVE OP? 0= if 1 exit then
   state state path NODE-A@ RECURSE state state path NODE-B@ RECURSE + ;

\ Union u, 0 for none, and the triple's group.
: +MEMBER ( ^plan n n -- n )
   {: plan u:n triple:n :}
   plan triple GROUP-NODE {: g:n :}
   u 0= if g exit then
   plan TREE N-UNION u g BINARY-NODE ;

\ Union u, 0 for none, and the groups of s m o for each member m of path, a
\ UNION-PATH? in it giving its own, in written order, nested left as a
\ written UNION.
: MEMBERS-UNION ( ^plan n n n n n -- n )
   {: plan u:n at:n s:n path:n o:n :}
   plan TREE {: state :}
   state path UNION-PATH? 0= if
      plan u plan at s path o TRIPLE-NODE +MEMBER exit
   then
   state path OP-INVERSE OP? if
      plan u at o state path NODE-A@ s RECURSE exit
   then
   state path NEGATED? if
      plan u plan at s path o false ONE-WAY +MEMBER {: v:n :}
      plan v plan at s path o true ONE-WAY +MEMBER exit
   then
   plan u at s state path NODE-A@ o RECURSE {: v:n :}
   plan v at s state path NODE-B@ o RECURSE ;

\ The UNION s path o is, its path a UNION-PATH?.
: PATH-UNION ( ^plan n n n n -- n )
   {: plan at:n s:n path:n o:n :}
   plan TREE {: state :}
   \ Each member reads at least once: reject a long chain before it is built.
   state path OP-ALTERNATIVE OP? if
      plan state path CHAIN-MEMBERS CHECK-READS
   then plan 0 at s path o MEMBERS-UNION ;

\ The UNION the triple of a UNION-PATH? is.
: TRIPLE-UNION ( ^plan n -- n )
   {: plan t:n :}
   plan TREE {: state :}
   plan t state t NODE-A@ state t NODE-B@ state t NODE-C@ PATH-UNION ;

\ The UNION, the GRAPH, with tables of an IRI, or the triple of a UNION-PATH?
\ whose solutions are the group's, alone in it or in the groups each alone in
\ the one before, else 0.
: WHOLE-UNION ( ^syntax n bool -- n )
   {: state group:n tables:bool :}
   group begin
      state swap SOLE-PART {: part:n :}
      part 0= if 0 exit then
      state part NODE-K {: kind:n :}
      kind N-UNION = if part exit then
      kind N-GRAPH = if
         state state part NODE-A@ VARIABLE? tables and if 0 else part then exit
      then
      kind N-TRIPLE = if
         state state part NODE-B@ UNION-PATH? if part else 0 then exit
      then
      kind N-GROUP <> if 0 exit then part
   again ;

\ Whether each branch +CHAIN makes of the chain of UNIONs, or the lone group,
\ at node joins its arm as SPARQL joins it, as a path's triples do.
: EXACT-ARMS? ( ^plan n bool -- bool )
   {: plan node:n tables:bool :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   state node N-UNION N-UNION SPINE {: spine leaf:n :}
   true leaf spine begin
      {: exact:bool group:n next :}
      state group tables WHOLE-UNION {: part:n :}
      part 0= if plan group EXACT-MEMBERS? else
         state part NODE-K case
            N-UNION of plan part tables RECURSE endof
            N-GRAPH of plan state part NODE-B@ tables RECURSE endof
            true swap
         endcase
      then exact and
      next NEXT-LINK while
      {: rest node:n :} state node NODE-B@ rest
   repeat 2drop
   work mark ARENA:CUT ;

\ Whether a GRAPH item of node may join by arms. A JOINED-GRAPH is no item:
\ nested ones would each test the group below for an answer nothing reads.
: GRAPH-ARMS? ( ^plan n -- bool )
   {: plan node:n :}
   plan node JOINED-GRAPH 0< 0= if false exit then
   plan plan TREE node NODE-B@ plan 0 WHOLE-WHERE? EXACT-ARMS? ;

\ Sets the top level's cell to list and its arms, which the list's UNION or
\ GRAPH item and PART-READ? both read, so a UNION chain is walked once.
: TOP-CELL! ( n ^plan -- )
   {: list:n plan :}
   plan TREE {: state :}
   state list NODE-A@ {: node:n :}
   plan TOP-LEVEL {: l:^ :}
   list l LEVEL-CELL ! OTHERS-UNASKED l LEVEL-OTHERS !
   state node NODE-K case
      N-UNION of plan node plan 0 WHOLE-WHERE? EXACT-ARMS? endof
      N-GRAPH of plan node GRAPH-ARMS? endof
      false swap
   endcase l LEVEL-ARMS ! ;

\ Before an arm of a chain: popped upper marks end, so UPPER-ARM after it
\ revives only those the arm popped.
: UPPER-START ( ^plan -- )
   {: plan :}
   plan PLAN-UPPER @ MATCH nullable
      none OF ENDOF
      some OF {: lm:^ :}
         lm LOWER-MARKS-UNDER @ 0< if -1 lm LOWER-MARKS-UNDER ! then
      ENDOF
   ;MATCH ;

\ Between two arms of a chain at level top: upper marks up to top popped in
\ the arm hold again, as only the GRAPHs around change there.
: UPPER-ARM ( ^plan -- )
   {: plan :}
   plan PLAN-LEVELS @ VEC:COUNT 1- {: top:n :}
   plan PLAN-UPPER @ MATCH nullable
      none OF ENDOF
      some OF {: lm:^ :}
         lm LOWER-MARKS-UNDER @ -2 top - = if top lm LOWER-MARKS-UNDER ! then
      ENDOF
   ;MATCH ;

\ Adds the branches of the chain of UNIONs, or the lone group, at node; it
\ recurses once per group the parser nests and once for a path's alternatives.
: +CHAIN ( ^plan ^VEC:vector<relation> n ^VEC:vector<item> bool -- )
   {: plan branches:^ node:n given:^ tables:bool :}
   plan TREE {: state :}
   plan PLAN-NODE @ {: was:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   state node N-UNION N-UNION SPINE {: spine leaf:n :}
   1 spine begin NEXT-LINK while drop swap 1+ swap repeat 2drop
   branches swap branches VEC:COUNT + VEC:RESERVE-N
   leaf spine begin
      {: group:n next :}
      state group tables WHOLE-UNION {: part:n :}
      \ WHOLE-UNION answers a SOLE-UNION?'s UNION, so a group it answers 0
      \ for takes a region of its own.
      plan UPPER-START
      part 0= if plan branches group given NULLABLE:SOME +REGION-GROUP else
         part plan PLAN-NODE !
         state part NODE-K case
            N-UNION of plan branches part given tables RECURSE endof
            N-GRAPH of
               plan part 0
               [: plan branches state part NODE-B@ given tables RECURSE ;]
               EACH-GRAPH
            endof
            plan branches plan part TRIPLE-UNION given tables RECURSE
         endcase
         was plan PLAN-NODE !
      then
      next NEXT-LINK while
      plan UPPER-ARM
      {: rest node:n :} state node NODE-B@ rest
   repeat 2drop
   \ A GRAPH arm reading no graph pushes no level to pop the marks revived
   \ before it.
   plan PLAN-UPPER @ plan PLAN-LEVELS @ VEC:COUNT LOWER-POPPED
   work mark ARENA:CUT ;

\ A stack of its own: what the group takes from the enclosing region while
\ it is open must outlast it.
: UNIONS-REGION ( ^plan -- ^region )
   {: plan :}
   plan PLAN-UNIONS @ MATCH nullable
      none OF
         plan PLAN-REGION @ MATCH nullable
            none OF plan OWN-REGION ENDOF
            some OF LENT-REGION ENDOF
         ;MATCH dup NULLABLE:SOME plan PLAN-UNIONS !
      ENDOF
      some OF ENDOF
   ;MATCH ;

\ A chain of UNIONs as one UNION ALL table at node at, its groups compiled with
\ exact as the level's arms, since a path's chain is no cell's node.
: UNION-ITEM ( ^plan ^VEC:vector<item> n n bool -- )
   {: plan items:^ at:n node:n exact:bool :}
   plan TOP-LEVEL LEVEL-ARMS @ {: arms:bool :}
   exact plan TOP-LEVEL LEVEL-ARMS !
   plan AL {: al:^ :} plan PLAN-REGION @ {: enclosing :}
   plan UNIONS-REGION {: u:^ :}
   u REGION-ALLOCATOR plan PLAN-AL ! u NULLABLE:SOME plan PLAN-REGION !
   plan AL 0 [type] relation VEC:NEW {: branches:^ :}
   plan TABLE-MARK {: reads:n added:n :}
   plan OPEN-SCREEN {: k:n :}  plan PLAN-OWNER @ {: owner:n :}
   k plan PLAN-OWNER !
   plan branches node items plan 0 WHOLE-WHERE? +CHAIN
   arms plan TOP-LEVEL LEVEL-ARMS !  owner plan PLAN-OWNER !
   plan items at branches exact k UNION-CHILD
   al plan PLAN-AL ! enclosing plan PLAN-REGION !
   plan items reads added plan node PLAIN-PATTERN? +TABLE-READS ;

\ GRAPH g { P } (SPARQL 1.1 section 18.5), each branch keeping its columns'
\ forms; picks, unless 0, is the VALUES whose graphs alone g can be.
: GRAPH-ITEM ( ^plan ^VEC:vector<item> n n bool -- )
   {: plan items:^ node:n picks:n exact:bool :}
   plan TREE {: state :}
   state node NODE-B@ {: group:n :}
   plan AL {: al:^ :} plan PLAN-REGION @ {: enclosing :}
   plan UNIONS-REGION {: u:^ :}
   u REGION-ALLOCATOR plan PLAN-AL ! u NULLABLE:SOME plan PLAN-REGION !
   plan AL 0 [type] relation VEC:NEW {: branches:^ :}
   state state node NODE-A@ VARIABLE?
   if plan picks WHOLE-WHERE? else false then {: tables:bool :}
   plan TABLE-MARK {: reads:n added:n :}
   plan OPEN-SCREEN {: k:n :}  plan PLAN-OWNER @ {: owner:n :}
   k plan PLAN-OWNER !
   plan node picks
   [: tables if plan branches group items NULLABLE:SOME +REGION-GROUP
      else plan branches group items false +CHAIN then ;] EACH-GRAPH
   owner plan PLAN-OWNER !
   plan items node branches exact k UNION-CHILD
   al plan PLAN-AL ! enclosing plan PLAN-REGION !
   plan items reads added plan node PLAIN-PATTERN? +TABLE-READS ;

\ A `+`, `*` or `?` triple, a walk the group joins after its joined items.
: WALK-ITEM ( ^plan ^VEC:vector<item> n -- )
   KIND-PATH-WALK NEW-ITEM drop ;

\ The flag and the first item not yet tested, after testing the items from
\ there: a joined item with no live choice leaves the group empty.
: EMPTIED ( bool n ^VEC:vector<item> -- bool n )
   {: dead:bool from:n items:^ :}
   dead items VEC:COUNT from ?do
      items i VEC:AT {: it:^ :} it JOINED-ITEM? it LIVE-COUNT 0= and or
   loop items VEC:COUNT ;

\ s path o expanded into items, none after one empties the group; the plan
\ records each `/`'s fresh variable.
: EXPAND ( bool n ^plan ^VEC:vector<item> n n n n -- bool n )
   {: plan items:^ at:n s:n path:n o:n :}
   plan TREE {: state :}
   state path NODE-K N-PATH <> if
      plan items plan at s path o TRIPLE-NODE TRIPLE-ITEM exit
   then
   state path UNION-PATH? if
      plan at s path o PATH-UNION {: u:n :}
      plan items at u plan u false EXACT-ARMS? UNION-ITEM exit
   then
   state path NODE-A@ {: x:n :}
   state path NODE-B@ {: y:n :}
   state path OP-INVERSE OP? if plan items at o x s RECURSE exit then
   state path OP-SEQUENCE OP? if
      state ANONYMOUS {: f:n :}
      plan items at s x f RECURSE
      items EMPTIED over 0= if plan items at f y o RECURSE then
      plan [: plan plan PLAN-FRESH @ plan f VAR +INDEX plan PLAN-FRESH ! ;]
         IN-STATEMENT exit
   then
   state path NEGATED? if
      state path WAYS 2 = {: inverse:bool :}
      plan items plan at s path o inverse ONE-WAY TRIPLE-ITEM exit
   then
   plan items plan at s path o TRIPLE-NODE WALK-ITEM ;

\ Whether the innermost level that is not a group's reads only existence.
: EXISTS-ONLY? ( ^plan -- bool )
   {: plan :}
   plan MARKER {: k:n :}
   k 0< if false exit then
   plan PLAN-LEVELS @ k VEC:AT LEVEL-KIND @ MATCH edge
      group OF false ENDOF
      minus OF true ENDOF
      exists OF true ENDOF
      semi OF true ENDOF
      steps OF false ENDOF
      select OF false ENDOF
   ;MATCH ;

\ Whether only the set of solutions is read, not how often each comes; a
\ volatile call would give each repeat its own value, so its own row.
: SET-ONLY? ( ^plan -- bool )
   {: plan :}
   plan EXISTS-ONLY? if true exit then
   plan MARKER {: k:n :}
   k 0< if false exit then
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   l LEVEL-KIND @ EDGE-SELECT EDGE-EQ 0= if false exit then
   l LEVEL-NODE @ {: query:n :}
   plan TREE query NODE-FLAGS@ {: flags:n :}
   flags F-VOLATILE and 0<> if false exit then
   plan query GROUPS? if plan TREE query QUERY-AGGREGATES 0= exit then
   flags F-DISTINCT and 0<> flags F-STAR and 0= and ;

\ Whether node o is a variable no other node names.
: ALONE? ( ^syntax n -- bool )
   {: state o:n :}
   state o NODE-K N-VAR <> if false exit then
   state o NODE-VALUE@ {: k:n :}
   state SYNTAX-NODES @ SEG-COUNT 0 ?do
      i o <> state i NODE-K N-VAR = and if
         state i NODE-VALUE@ k = if false unloop exit then
      then
   loop true ;

\ Whether only the set of solutions is read and the triple's object is
\ ALONE?, so x p+ ?y holds exactly where x p ?y does.
: ONE-STEP? ( ^plan n -- bool )
   {: plan triple:n :}
   plan SET-ONLY? 0= if false exit then
   plan TREE dup triple NODE-C@ ALONE? ;

\ A `+` verb ONE-STEP? holds for is its operand taken once.
: PATTERN-ITEM ( bool n ^plan ^VEC:vector<item> n -- bool n )
   {: plan items:^ triple:n :}
   plan TREE {: state :}
   state triple NODE-B@ {: verb:n :}
   state verb NODE-K N-PATH <> if plan items triple TRIPLE-ITEM exit then
   state verb OP-ONE-OR-MORE OP? if plan triple ONE-STEP? else false then
   if state verb NODE-A@ else verb then {: path:n :}
   plan items triple state triple NODE-A@ path state triple NODE-C@
   EXPAND ;

\ The triple of s p and each object, a further one at its list cell, up to
\ one that empties the group.
: OBJECTS-ITEMS ( bool n ^plan ^VEC:vector<item> n -- bool n )
   {: plan items:^ run:n :}
   plan TREE {: state :}
   state run NODE-A@ state run NODE-B@ {: s:n p:n :}
   state run NODE-C@ {: first:n :}
   first plan TOP-LEVEL LEVEL-OBJECT !
   plan items plan run s p first TRIPLE-NODE PATTERN-ITEM
   state run NODE-D@ begin dup 0<> while
      {: cell:n :} items EMPTIED over if 0 else
         state cell NODE-A@ {: o:n :}
         o plan TOP-LEVEL LEVEL-OBJECT !
         plan items plan cell s p o TRIPLE-NODE PATTERN-ITEM
         state cell NODE-B@
      then
   repeat drop ;

\ The object of the member's rdf:rest triple: the next member's blank
\ node, else the run's rdf:nil.
: REST-OBJECT ( ^syntax n n -- n )
   {: state run:n cell:n :}
   state cell NODE-D@ {: next:n :}
   next 0<> if next exit then
   state run NODE-D@ ;

\ Each member's rdf:first and rdf:rest triples, at its list cell, up to one
\ that empties the group.
: COLLECTION-ITEMS ( bool n ^plan ^VEC:vector<item> n -- bool n )
   {: plan items:^ run:n :}
   plan TREE {: state :}
   state run NODE-B@ state run NODE-C@ {: first:n rest:n :}
   state run NODE-A@ {: head:n :}
   state state head NODE-VALUE@ CELL head
   begin dup 0<> while
      {: b:n cell:n :} items EMPTIED over if 0 0 else
         state cell NODE-A@ {: m:n :}
         plan items plan cell b first m TRIPLE-NODE PATTERN-ITEM
         items EMPTIED over if 0 0 else
            state run cell REST-OBJECT {: next:n :}
            plan items plan cell b rest next TRIPLE-NODE PATTERN-ITEM
            next state cell NODE-B@
         then
      then
   repeat 2drop ;

\ Records group g on the level that made the items ITEMS adds to.
: +MERGED ( ^plan n -- )
   {: plan g:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls ls ls VEC:COUNT 1- ITEMS-LEVEL VEC:AT {: l:^ :}
   l LEVEL-MERGED @ MATCH nullable
      none OF
         plan AL 0 [type] n VEC:NEW dup NULLABLE:SOME l LEVEL-MERGED !
      ENDOF
      some OF ENDOF
   ;MATCH {: gs:^ :}
   g gs VEC:PUSH ! ;

\ Whether test holds of some group ITEMS added to level l's items.
: SOME-MERGED? ( ^level [ n -- bool ] -- bool )
   {: l:^ test :}
   l LEVEL-MERGED @ MATCH nullable
      none OF false ENDOF
      some OF {: gs:^ :}
         gs VEC:COUNT 0 ?do
            gs i VEC:AT @ test execute if true unloop exit then
         loop false
      ENDOF
   ;MATCH ;

\ The group's items and FILTERs up to an item that leaves it empty, and
\ whether one did; a joined group, GRAPH group or merged EXISTS group in it
\ adds its own to top's.
: ITEMS ( ^plan n n ^VEC:vector<item> ^VEC:vector<n> -- bool )
   {: plan top:n group:n items:^ filters:^ :}
   plan TREE {: state :}
   plan PLAN-GRAPH @ {: outer:str :}
   plan PLAN-NODE @ {: was:n :}
   false state group NODE-A@ begin over 0= over 0<> and while
      nip {: list:n :} state list NODE-A@ {: node:n :}
      list plan TOP-CELL!  node plan PLAN-NODE !
      false items VEC:COUNT  state node NODE-K case
         N-TRIPLE of plan items node PATTERN-ITEM endof
         N-OBJECTS of plan items node OBJECTS-ITEMS endof
         N-COLLECTION of plan items node COLLECTION-ITEMS endof
         N-GROUP of
            plan top node MERGED? if
               2drop
               plan EDGE-GROUP node items NULLABLE:SOME
               filters NULLABLE:SOME PUSH-LEVEL
               plan top node items filters RECURSE items VEC:COUNT
               plan POP-LEVEL
            else
               plan TABLE-MARK {: reads:n added:n :}
               plan PLAN-SCREENS @ VEC:COUNT {: first:n :}
               plan items node plan node items true GROUP-FRAME
               plan PLAN-SCREENS @ VEC:COUNT {: last:n :} CHILD-ITEM
               first last items dup VEC:COUNT 1- VEC:AT SCREENS-OPENED
               plan items reads added plan node PLAIN-PATTERN? +TABLE-READS
            then
         endof
         N-UNION of
            plan items node node plan TOP-LEVEL LEVEL-ARMS @ UNION-ITEM
         endof
         N-OPTIONAL of plan items node COUNTED-OPTIONAL endof
         N-MINUS of plan items node MINUS-ITEM endof
         N-GRAPH of
            plan node JOINED-GRAPH {: k:n :}
            k 0< if
               plan items node plan top group node GRAPH-PICKS
               plan TOP-LEVEL LEVEL-ARMS @ GRAPH-ITEM
            else
               plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-GRAPH @
               plan PLAN-GRAPH !
               state node NODE-B@ {: inner:n :}
               2drop
               plan EDGE-GROUP inner items NULLABLE:SOME
               filters NULLABLE:SOME PUSH-LEVEL
               plan top inner items filters RECURSE items VEC:COUNT
               plan POP-LEVEL
               outer plan PLAN-GRAPH !
            then
         endof
         N-BIND of plan items node BIND-ITEM endof
         N-VALUES of plan top group list node items filters +VALUES endof
         N-SELECT of plan items node SUBQUERY-ITEM endof
         N-FILTER of
            group plan PLAN-MERGING @ = if
               plan group node top plan PLAN-ONCE @ = EXISTS-MERGED?
            else false then
            if
               2drop  plan TREE node EXISTS-GROUP {: g:n :}
               plan g +MERGED
               plan EDGE-GROUP g items NULLABLE:SOME
               filters NULLABLE:SOME PUSH-LEVEL
               g plan PLAN-MERGING !
               plan top g items filters RECURSE items VEC:COUNT
               group plan PLAN-MERGING !  plan POP-LEVEL
            else node filters VEC:PUSH ! then
         endof
      endcase
      items EMPTIED drop
      state list NODE-B@
   repeat drop  was plan PLAN-NODE ! ;

;package
