\ A group's members as items: closed groups, union flattening, GRAPH,
\ OPTIONAL, MINUS, BIND, VALUES and path expansion.
\
\ A nested group, and a GRAPH of a named graph's IRI, with no OPTIONAL, MINUS,
\ BIND or FILTER directly in it adds its items to its
\ parent's, join being associative. So does a nested group that is the
\ only pattern of the group being folded (not an OPTIONAL's) or of such a
\ nested group, its FILTERs joining the parent's: Filter(F2, Join(Z,
\ Filter(F1, P))) is Filter(F1 && F2, P). Any other nested group is a
\ derived table.
\
\ Where a union's counts merge per FROM item, a branch whose solutions are
\ another union's with constants added, such as GRAPH's
\ variable bound to its graph, counts as that union's branches, each
\ binding the constants.
\
\ A one-variable VALUES of distinct untyped terms whose variable ends no
\ walk meets an item of its group before it, or after it with no OPTIONAL,
\ MINUS or BIND between. Of each variable's such VALUES in the group, the
\ first that a GRAPH of the variable meets joins no table, and each GRAPH of
\ the variable in the group reads only the named graphs it lists, one the
\ store lacks adding no branch: GRAPH binds the variable always and the
\ terms are distinct, so the join is that restriction. Else one that a
\ triple reading the variable from one slot meets is `?v IN (terms)`.
\
\ An OPTIONAL's group with a FROM item, no BIND, no union's branches and no
\ known binding joins as its FROM, in parentheses when it holds several items,
\ its WHERE in the ON; any other is a derived table.
\
\ A triple whose verb is a path expands before shape inference: `^p`
\ swaps subject and object, `p/q` is two triples joined on a fresh
\ variable, which no column carries once both are folded, `p|q|r` one
\ UNION of its members, however `|` nests; `!(...)` matches the sources
\ whose predicate is none of its IRIs, its inverse members with subject
\ and object swapped, a UNION when it has both.

require src/lib/sparql/store.f
require src/lib/sparql/syntax.f
require src/lib/sparql/parse.f
require src/lib/vector.f
require src/lib/sparql/pattern.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/region.f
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

package SPARQL
private

\ A branch of a union, as FLAT lists it; the constants the branch carrying it
\ adds, NULL-PTR for none; the FROM and table its scan reads.
STRUCTURE leaf DERIVE addr
   FIELD branch ^relation  FIELD constants ^VEC:vector<binding>
   FIELD scan ^relation
   \ Where the leaf reads a `rows` F: its triple and the records BRANCHES
   \ reads F by, its F branch built anew by FORM; else NULL-PTR.
   FIELD triple ^item  FIELD pool ^VEC:vector<n>
;STRUCTURE

\ The group with its FILTERs on all its bindings; a FILTER leaves its
\ solutions no union's.
: CLOSED ( ^plan n ^VEC:vector<item> -- ^relation )
   {: plan group:n given:^ :}
   plan group given GROUP-SQL {: r:^ filters:^ :}
   filters VEC:COUNT 0<> if
      plan r WRITE-WHOLE NULL-PTR r RELATION-BRANCHES !
   then
   filters VEC:COUNT 0 ?do
      plan r RELATION-BINDINGS @ filters i VEC:AT @ r RELATION-WHERE @
         +FILTER
   loop r ;

\ A copy of the spread and its parts in the allocator.
: COPY-SPREAD ( ^ALLOC:allocator ^spread -- ^spread )
   {: al:^ sp:^ :}
   al sp PART-COUNT [type] spread-part VEC:NEW {: ps:^ :}
   sp PART-COUNT 0 ?do
      sp i PART-AT {: p:^ :} ps i VEC:AT {: c:^ :}
      p SPREAD-PART-SHAPE @ c SPREAD-PART-SHAPE !
      p SPREAD-PART-TEXT @ c SPREAD-PART-TEXT !
      p SPREAD-PART-SQL @ c SPREAD-PART-SQL !
   loop
   al [type] spread ALLOC:NEW {: c:^ :}
   sp SPREAD-ALIAS @ c SPREAD-ALIAS ! ps c SPREAD-PARTS ! c ;

\ A copy of the columns in the allocator: a sql rel not lasting the compile
\ in the texts, a spread copied, no VALUES keys, the rest as is.
: COPY-COLUMNS ( ^VEC:vector<binding> ^ALLOC:allocator ^texts
      -- ^VEC:vector<binding> )
   {: cols:^ al:^ ts:^ :}
   al cols VEC:COUNT BINDINGS-IN {: copy:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT copy COPY-BINDING copy LAST {: b:^ :}
      NULL-PTR b BINDING-DATA !
      b BINDING-SQL @ {: sql:^ :}
      sql LASTING? 0= if
         ts NEW-REL {: v:^ :} v sql +REL v b BINDING-SQL !
      then
      b BINDING-SPREAD @ {: sp:^ :}
      sp NULL-PTR <> if al sp COPY-SPREAD b BINDING-SPREAD ! then
   loop copy ;

\ A nested group as a derived table, its columns and whether it is empty,
\ in a frame ended once the columns are copied out via the work arena.
: GROUP-FRAME ( ^plan n ^VEC:vector<item>
      -- ^rel ^VEC:vector<binding> bool )
   {: plan group:n given:^ :}
   plan PLAN-REGION @ {: enclosing:^ :}
   enclosing NULL-PTR = if
      plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   else enclosing SUB-REGION then {: rg:^ :}
   plan AL {: al:^ :} plan PLAN-LEAVES @ {: leaves:^ :}
   plan PLAN-MERGES @ VEC:COUNT {: merges:n :}
   rg REGION-ALLOCATOR plan PLAN-AL !
   rg REGION-ALLOCATOR NEW-FRAMED plan PLAN-LEAVES !
   rg plan PLAN-REGION !
   plan group given CLOSED {: r:^ :}
   r RELATION-EMPTY? {: empty:bool :}
   empty if plan NEW-SQL r RELATION-BINDINGS @
   else plan r WRITE-WHOLE plan r SUBSELECT then {: t:^ cols:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: wal:^ :}
   cols wal wal NEW-TRANSIENT COPY-COLUMNS {: kept:^ :}
   al plan PLAN-AL ! leaves plan PLAN-LEAVES ! enclosing plan PLAN-REGION !
   plan PLAN-MERGES @ merges VEC:RESIZE
   rg END-REGION
   kept al leaves COPY-COLUMNS {: copy:^ :}
   work mark ARENA:CUT
   t copy empty ;

\ Adds a copy of r, not statically empty, to the branches.
: +RELATION ( ^plan ^VEC:vector<relation> ^relation -- )
   {: plan branches:^ r:^ :}
   branches VEC:PUSH {: c:^ :}
   r RELATION-FROM @ r RELATION-WHERE @ r RELATION-BINDINGS @
   c INIT-RELATION
   r RELATION-TABLE @ c RELATION-TABLE !
   r RELATION-BRANCHES @ c RELATION-BRANCHES !
   r RELATION-JOINED? c RELATION-JOINED!
   r RELATION-TRIPLE @ c RELATION-TRIPLE !
   false c RELATION-EMPTY! ;

\ Adds the group to the branches unless it is statically empty.
: +GROUP ( ^plan ^VEC:vector<relation> n ^VEC:vector<item> -- )
   {: plan branches:^ group:n given:^ :}
   plan group given CLOSED {: r:^ :}
   r RELATION-EMPTY? if exit then
   plan branches r +RELATION ;

\ The bindings of r that no relation of bs binds, in the work arena;
\ NULL-PTR for none.
: CONSTANTS ( ^plan ^relation ^VEC:vector<relation>
      -- ^VEC:vector<binding> )
   {: plan r:^ bs:^ :}
   r RELATION-BINDINGS @ {: own:^ :}
   NULL-PTR own VEC:COUNT 0 ?do
      own i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ BOUND-IN? 0= if
         dup NULL-PTR = if drop plan WORK-AL 0 BINDINGS-IN then
         c over COPY-BINDING
      then
   loop ;

\ The leaf's branch binding its constants too: the branch itself where
\ it has none, else a relation in the work arena.
: CARRIED ( ^plan ^leaf -- ^relation )
   {: plan f:^ :}
   f LEAF-BRANCH @ {: b:^ :} f LEAF-CONSTANTS @ {: cs:^ :}
   cs NULL-PTR = if b exit then
   plan WORK-AL {: al:^ :} al 0 BINDINGS-IN {: list:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do bs i VEC:AT list COPY-BINDING loop
   cs VEC:COUNT 0 ?do cs i VEC:AT list COPY-BINDING loop
   al [type] relation ALLOC:NEW {: c:^ :}
   b RELATION-FROM @ b RELATION-WHERE @ list c INIT-RELATION
   b RELATION-JOINED? c RELATION-JOINED! c ;

: +LEAF ( ^VEC:vector<leaf> ^relation ^VEC:vector<binding> -- )
   {: flat:^ b:^ cs:^ :}
   flat VEC:PUSH {: f:^ :} b f LEAF-BRANCH ! cs f LEAF-CONSTANTS !
   b f LEAF-SCAN ! NULL-PTR f LEAF-TRIPLE ! NULL-PTR f LEAF-POOL ! ;

\ Appends a copy of leaf f to ls.
: +SAME-LEAF ( ^VEC:vector<leaf> ^leaf -- )
   {: ls:^ f:^ :}
   ls VEC:PUSH {: c:^ :}
   f LEAF-BRANCH @ c LEAF-BRANCH ! f LEAF-CONSTANTS @ c LEAF-CONSTANTS !
   f LEAF-SCAN @ c LEAF-SCAN ! f LEAF-TRIPLE @ c LEAF-TRIPLE !
   f LEAF-POOL @ c LEAF-POOL ! ;

\ Adds r's branches bs to flat, each with r's constants.
: +CARRIED ( ^plan ^VEC:vector<leaf> ^relation ^VEC:vector<relation> -- )
   {: plan flat:^ r:^ bs:^ :}
   plan r bs CONSTANTS {: cs:^ :}
   bs VEC:COUNT 0 ?do flat bs i VEC:AT cs +LEAF loop ;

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
      plan r CARRIES? if
         r RELATION-BRANCHES @ BRANCHES-ITEM @ {: u:^ :}
         u NULL-PTR <> if plan u pool +LIVE then
      then
      r RELATION-TRIPLE @ {: t:^ :}
      t NULL-PTR <> if plan t pool +LIVE then
   loop
   pool VEC:COUNT 0= if NULL-PTR exit then
   plan pool BY-ROWS ;

\ Whether ROWS-SHARED? holds over pool, NULL-PTR for none, for r's triple: its
\ live records are one source's, so the first answers for all.
: READS-ROWS? ( ^plan ^relation ^VEC:vector<n> -- bool )
   {: plan r:^ pool:^ :}
   r RELATION-TRIPLE @ {: t:^ :}
   t NULL-PTR = pool NULL-PTR = or if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan t LIVE-RECORDS 0 pool ROWS-SHARED?
   work mark ARENA:CUT ;

\ The branches of t in a region of their own, which reads F where
\ READS-ROWS? held over pool; the caller ends the region.
: F-BRANCHES ( ^plan ^item ^VEC:vector<n> -- ^VEC:vector<relation> ^region )
   {: plan t:^ pool:^ :}
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   plan t rg REGION-ALLOCATOR NEW-TRANSIENT pool BRANCHES rg ;

\ Leaf f's branch with its constants, CARRIED's in the work arena, and the
\ region holding it, ended by END-FORM: a leaf reading F gets its F branch
\ built anew, so no leaf holds one.
: FORM ( ^plan ^leaf -- ^relation ^region )
   {: plan f:^ :}
   f LEAF-TRIPLE @ {: t:^ :}
   t NULL-PTR = if plan f CARRIED NULL-PTR exit then
   plan t f LEAF-POOL @ F-BRANCHES {: bs:^ rg:^ :}
   plan WORK-AL 0 [type] leaf VEC:NEW {: one:^ :}
   plan one f LEAF-BRANCH @ bs +CARRIED
   plan one 0 VEC:AT CARRIED rg ;

: END-FORM ( ^region -- ) dup NULL-PTR = if drop exit then END-REGION ;

\ A relation in tx of b's FROM, table and whether it joins, for a scan.
: KEPT-SCAN ( ^texts ^relation -- ^relation )
   {: tx:^ b:^ :}
   tx TEXTS-AL @ [type] relation ALLOC:NEW {: c:^ :}
   tx NEW-REL {: from:^ :} from b RELATION-FROM @ +VIEW
   from NULL-PTR NULL-PTR c INIT-RELATION
   b RELATION-TABLE @ c RELATION-TABLE !
   b RELATION-JOINED? c RELATION-JOINED! c ;

\ last where it reads b's FROM and table, else KEPT-SCAN's of b; last may be
\ NULL-PTR.
: SCAN-FOR ( ^plan ^relation ^relation ^texts -- ^relation )
   {: plan last:^ b:^ tx:^ :}
   last NULL-PTR <> if
      plan PLAN-CURSORS @ last RELATION-FROM @ b RELATION-FROM @ REL=
      last RELATION-TABLE @ b RELATION-TABLE @ STR:= and
      if last exit then
   then tx b KEPT-SCAN ;

\ Adds r to flat; where READS-ROWS? and r's triple has one branch, which
\ reads F, the leaf scans that branch's FROM, shared with the leaf before.
: +KEPT ( ^plan ^VEC:vector<leaf> ^relation ^VEC:vector<n> ^texts -- )
   {: plan flat:^ r:^ pool:^ tx:^ :}
   flat r NULL-PTR +LEAF
   plan r pool READS-ROWS? 0= if exit then
   r RELATION-TRIPLE @ {: t:^ :}
   plan t pool F-BRANCHES {: bs:^ rg:^ :}
   bs VEC:COUNT 1 = if
      flat VEC:COUNT {: n:n :}
      n 1 > if flat n 2 - VEC:AT LEAF-SCAN @ else NULL-PTR then {: last:^ :}
      flat n 1- VEC:AT {: f:^ :}
      plan last bs 0 VEC:AT tx SCAN-FOR f LEAF-SCAN !
      t f LEAF-TRIPLE ! pool f LEAF-POOL !
   then rg END-REGION ;

\ b's kept branches' leaves, in the work arena: one that CARRIES? gives its
\ union's branches in tx, with its constants; any other +KEPT adds.
: FLAT ( ^plan ^branches ^texts bool -- ^VEC:vector<leaf> )
   {: plan b:^ tx:^ shared:bool :}
   b BRANCHES-KEPT @ {: given:^ :}
   shared if plan given LEAF-RECORDS else NULL-PTR then {: pool:^ :}
   plan WORK-AL 0 [type] leaf VEC:NEW {: flat:^ :}
   flat plan b FLAT-COUNT VEC:RESERVE
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? if
         plan r RELATION-BRANCHES @ tx true BRANCHES-OF
         {: bs:^ :} plan flat r bs +CARRIED
      else plan r WRITE-WHOLE plan flat r pool tx +KEPT then
   loop flat ;

\ The item's FLAT leaves, each CARRIED, in the work arena; a source
\ union's branches built into tx.
: LEAVES ( ^plan ^item ^texts -- ^VEC:vector<relation> )
   {: plan it:^ tx:^ :}
   plan it ITEM-BRANCHES @ tx false FLAT {: flat:^ :}
   plan WORK-AL 0 [type] relation VEC:NEW {: bs:^ :}
   bs flat VEC:COUNT VEC:RESERVE
   flat VEC:COUNT 0 ?do plan bs plan flat i VEC:AT CARRIED +RELATION loop
   bs ;

\ Adds source union u's probes to the item's.
: +UNION-PROBES ( ^plan ^item ^item -- )
   {: plan it:^ u:^ :}
   it ITEM-PROBES @ {: xs:^ :}
   u ITEM-PROBES @ {: us:^ :}
   us VEC:COUNT 0 ?do
      us i VEC:AT {: x:^ :}
      plan xs x PROBE-VAR @ PROBE-OF PROBE-ROOTS @ {: to:^ :}
      x PROBE-ROOTS @ {: from:^ :}
      plan BIT-CELLS 0 ?do
         to i cells + {: c:^ :} c @ from i cells + @ or c !
      loop
   loop ;

\ Gives the item the probes of its FLAT leaves: of a branch that carries a
\ source union, that union's.
: LEAF-PROBES ( ^plan ^item -- )
   {: plan it:^ :}
   plan AL 0 [type] probe VEC:NEW it ITEM-PROBES !
   it ITEM-BRANCHES @ BRANCHES-KEPT @ {: given:^ :}
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? if
         r RELATION-BRANCHES @ {: b:^ :}
         b BRANCHES-ITEM @ {: u:^ :}
         u NULL-PTR <> if plan it u +UNION-PROBES
         else
            b BRANCHES-KEPT @ {: bs:^ :}
            bs VEC:COUNT 0 ?do plan it bs i VEC:AT +PROBES loop
         then
      else plan it r +PROBES then
   loop ;

\ The branches, none statically empty, as one UNION ALL derived table
\ and as the item's branches.
: UNION-CHILD ( ^plan ^VEC:vector<item> ^VEC:vector<relation> -- )
   {: plan items:^ branches:^ :}
   branches VEC:COUNT 0= if
      plan items plan NEW-SQL plan 0 NEW-BINDINGS true CHILD-ITEM exit
   then plan items plan branches false UNION-TABLE false CHILD-ITEM
   plan AL branches NULL-PTR NEW-BRANCHES
   items dup VEC:COUNT 1- VEC:AT ITEM-BRANCHES ! ;

\ A chain of UNIONs: one UNION ALL derived table of its groups, with its
\ leaves' probes where exact says it may join by arms.
: UNION-ITEM ( ^plan ^VEC:vector<item> n bool -- )
   {: plan items:^ node:n exact:bool :}
   plan TREE {: state :}
   plan AL 0 [type] relation VEC:NEW {: branches:^ :}
   state node N-UNION N-UNION SPINE {: spine:^ leaf:n :}
   1 spine begin dup NULL-PTR <> while swap 1+ swap LINK-NEXT @ repeat drop
   branches swap VEC:RESERVE
   plan branches leaf items +GROUP
   spine begin dup NULL-PTR <> while
      {: at:^ :}
      plan branches state at LINK-NODE @ NODE-B@ items +GROUP
      at LINK-NEXT @
   repeat drop
   plan items branches UNION-CHILD
   branches VEC:COUNT 0= if exit then
   exact 0= if exit then
   plan items dup VEC:COUNT 1- VEC:AT LEAF-PROBES ;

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
      plan g KEEP-TERM drop plan g t TERM-SAME? exit
   then
   picks 0= if true exit then
   plan picks t HOLDS-TERM? ;

\ The GRAPH's group with source k's graph active, a variable g joined with
\ that graph, to the branches unless statically empty.
: +GRAPH ( ^plan ^VEC:vector<relation> n n ^VEC:vector<item> -- )
   {: plan branches:^ node:n k:n given:^ :}
   plan TREE {: state :}
   plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-GRAPH @ {: t:str :}
   plan PLAN-GRAPH @ {: outer:str :}
   t plan PLAN-GRAPH !
   plan state node NODE-B@ given CLOSED {: r:^ :}
   outer plan PLAN-GRAPH !
   r RELATION-EMPTY? if exit then
   state node NODE-A@ {: g:n :}
   state g VARIABLE? if
      plan g VAR {: v:n :}
      \ Meeting a g that r binds adds to r's WHERE.
      r RELATION-BINDINGS @ v FIND-VAR -1 >
      if NULL-PTR r RELATION-TRIPLE ! then
      plan 0 NEW-BINDINGS {: own:^ :}
      own v KNOWN plan t TERM-LITERAL t BIND
      plan own LAST r RELATION-WHERE @ +OUTER
      plan r RELATION-BINDINGS @ own r RELATION-WHERE @ false MEET-ALL
   then plan branches r +RELATION ;

\ GRAPH g { P } (SPARQL 1.1 section 18.5): P with each named graph g can be
\ active, a variable g bound to it; a branch keeps its columns' forms.
\ picks, unless 0, is the VALUES whose graphs alone g can be.
: GRAPH-ITEM ( ^plan ^VEC:vector<item> n n -- )
   {: plan items:^ node:n picks:n :}
   plan TREE node NODE-A@ {: g:n :}
   plan AL 0 [type] relation VEC:NEW {: branches:^ :}
   plan PLAN-STORE @ STORE-GRAPHS @ {: firsts:^ :}
   firsts VEC:COUNT 0 ?do
      firsts i VEC:AT @ {: k:n :}
      plan g picks k READS? if plan branches node k items +GRAPH then
   loop plan items branches UNION-CHILD ;

\ Whether an OPTIONAL of the items binds b's variable, which b reads
\ through several columns: each later meeting repeats b's COALESCE.
: MET-SPREAD? ( ^VEC:vector<item> ^binding -- bool )
   {: items:^ b:^ :}
   b BINDING-SPREAD @ NULL-PTR = if false exit then
   items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it ITEM-KIND @ KIND-OPTIONAL KIND-EQ if
         it ITEM-COLUMNS @ b BINDING-VAR @ FIND-VAR -1 >
         if true unloop exit then
      then
   loop false ;

\ Whether r joins as it is: no BIND, no union's branches, a FROM item, and
\ each binding NULL on rows a LEFT JOIN extends, none MET-SPREAD? in items.
: AS-IS? ( ^VEC:vector<item> ^relation -- bool )
   {: items:^ r:^ :}
   r RELATION-BIND? r RELATION-BRANCHES @ NULL-PTR <> or if false exit then
   r RELATION-FROM @ EMPTY? if false exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b BINDING-SHAPE @ KNOWN = if false unloop exit then
      items b MET-SPREAD? if false unloop exit then
   loop true ;

\ An OPTIONAL's or MINUS's group as it is: its FROM, its bindings and its
\ WHERE.
: AS-IS-ITEM ( ^plan ^VEC:vector<item> ^relation kind -- ^item )
   {: plan items:^ r:^ k:kind :}
   plan items 0 k NEW-ITEM {: it:^ :}
   r RELATION-FROM @ it ITEM-TABLE ! r RELATION-WHERE @ it ITEM-WHERE !
   r RELATION-BINDINGS @ it ITEM-COLUMNS ! it ;

\ r's FROM in parentheses, which make its items one table reference.
: JOINED-TABLE ( ^plan ^relation -- ^rel )
   {: plan r:^ :}
   plan NEW-SQL {: t:^ :}
   t s" (" +SQL t r RELATION-FROM @ +VIEW t s" )" +SQL t ;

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

\ The subject of the OPTIONAL's group r when the group is ONE-TRIPLE? and
\ r keeps one row, read by a unique subject slot, of a variable; else 0.
: ROW-SUBJECT ( ^plan n ^relation -- n )
   {: plan group:n r:^ :}
   plan TREE {: state :}
   r RELATION-ROWS @ LEN 1 <> if 0 exit then
   state group ONE-TRIPLE? 0= if 0 exit then
   r RELATION-ROWS @ 0 VEC:AT SUBJECT-ROW-NODE @ {: s:n :}
   state s NODE-K N-VAR = if s else 0 then ;

\ The OPTIONAL node's group narrowed by the given items: its relation and
\ the FILTERs it has not applied.
: OPTIONAL-GROUP ( ^plan n ^VEC:vector<item>
      -- ^relation ^VEC:vector<n> )
   {: plan node:n given:^ :}
   plan PLAN-OPTIONAL @ {: outer:n :}
   plan TREE node NODE-A@ {: group:n :}
   group plan PLAN-OPTIONAL !
   plan group given GROUP-SQL
   outer plan PLAN-OPTIONAL ! ;

\ The OPTIONAL item's FILTERs, branches and subject, of its group's
\ relation r and the FILTERs r has not applied.
: OPTIONAL-REST ( ^plan ^item n ^relation ^VEC:vector<n> -- )
   {: plan it:^ group:n r:^ filters:^ :}
   filters it ITEM-FILTERS !
   r RELATION-BRANCHES @ it ITEM-BRANCHES !
   plan group r ROW-SUBJECT it ITEM-SUBJECT ! ;

\ Whether a node at or below node top is the variable numbered key.
: NAMES? ( ^plan n n -- bool )
   {: plan top:n key:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      state node NODE-K N-VAR = if
         state node NODE-VALUE@ key = if true exit then
      then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan one key RECURSE if true exit then
      plan two key RECURSE if true exit then
      plan three key RECURSE if true exit then
      next
   repeat drop false ;

\ A group's bits closed: 4 where a FILTER reads the variable and none of
\ the group's triples binds it, else whether they bind it.
: CLOSE-BITS ( n -- n )
   {: bits:n :}
   bits 4 and 0<> if 4 exit then
   bits 3 and 2 = if 4 exit then
   bits 1 and ;

\ How part holds variable key: 1 a triple or a GRAPH's name binds it, 2 a
\ FILTER reads it, 4 another pattern names it, else 0; a GRAPH ORs inner.
: PART-BITS ( ^plan n n n -- n )
   {: plan part:n key:n inner:n :}
   plan TREE {: state :}
   state part NODE-K {: kind:n :}
   kind N-GRAPH = if
      plan state part NODE-A@ key NAMES? if 1 else 0 then
      inner or exit
   then
   plan part key NAMES? 0= if 0 exit then
   kind N-TRIPLE = kind N-OBJECTS = or kind N-COLLECTION = or
   if 1 exit then
   kind N-FILTER = if 2 else 4 then ;

\ 1 where key's only names are triples or GRAPHs binding it and FILTERs of
\ a group binding it, 0 where nothing names it, else 4.
: HOLDS ( ^plan n n -- n )
   {: plan group:n key:n :}
   plan TREE {: state :}
   0 state group NODE-A@ begin dup 0<> while
      {: bits:n list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-GRAPH = if
         plan state part NODE-B@ key RECURSE
      else 0 then {: inner:n :}
      bits plan part key inner PART-BITS or
      state list NODE-B@
   repeat drop CLOSE-BITS ;

\ Whether substituting variable key into an OPTIONAL's group equals its
\ join; a key below 1 never does.
: MANDATORY? ( ^plan n n -- bool )
   {: plan group:n key:n :}
   key 1 < if false exit then
   plan group key HOLDS 1 = ;

\ Whether binding b substitutes into the OPTIONAL's group as the join does:
\ bound on every row, to no KNOWN term, by no outer layer.
: SUBSTITUTES? ( ^plan n ^binding -- bool )
   {: plan group:n b:^ :}
   b BINDING-ALWAYS @ 0= if false exit then
   b BINDING-SHAPE @ KNOWN = if false exit then
   b BINDING-VAR @ {: var:n :}
   plan plan PLAN-OUTER @ var LOOKUP NULL-PTR <> if false exit then
   plan group plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ MANDATORY? ;

\ Whether the joined item it has a column that SUBSTITUTES? into group.
: BINDS-INTO? ( ^plan n ^item -- bool )
   {: plan group:n it:^ :}
   it JOINED-ITEM? 0= if false exit then
   it ITEM-COLUMNS @ {: cs:^ :}
   cs NULL-PTR = if false exit then
   cs VEC:COUNT 0 ?do
      plan group cs i VEC:AT SUBSTITUTES? if true unloop exit then
   loop false ;

\ Whether the fold compiles an OPTIONAL's group again, correlating it
\ where it can; never while a group compiles PLAN-PLAIN.
: QUALIFIES? ( ^plan ^VEC:vector<item> n -- bool )
   {: plan items:^ group:n :}
   plan PLAN-PLAIN @ if false exit then
   items VEC:COUNT 0 ?do
      plan group items i VEC:AT BINDS-INTO? if true unloop exit then
   loop false ;

\ Whether the rel or a rel it holds has a WITH.
: HOLDS-CTE? ( ^rel -- bool )
   {: t:^ :}
   t REL-WITH @ NULL-PTR <> if true exit then
   t REL-FIRST @ begin dup NULL-PTR <> while
      {: p:^ :} p PIECE-REL @ {: ch:^ :}
      ch NULL-PTR <> if ch RECURSE if true exit then then
      t p NEXT-PIECE
   repeat drop false ;

\ r's FROM as it joins as it is: in parentheses where r joined.
: AS-IS-TABLE ( ^plan ^relation -- ^rel )
   {: plan r:^ :}
   r RELATION-JOINED? if plan r JOINED-TABLE else r RELATION-FROM @ then ;

\ How an OPTIONAL's group r joins: as it is, its FROM, WHERE and bindings,
\ else as a derived table with no WHERE.
: SHAPE ( ^plan ^VEC:vector<item> ^relation
      -- ^rel ^clause ^VEC:vector<binding> )
   {: plan items:^ r:^ :}
   items r AS-IS? 0= if
      plan r SUBSELECT {: t:^ cols:^ :} t NULL-PTR cols exit
   then
   plan r AS-IS-TABLE r RELATION-WHERE @ r RELATION-BINDINGS @ ;

\ Whether the OPTIONAL's group r SHAPE joins is a derived table PostgreSQL
\ cannot probe by the solutions so far: no FROM as it is, or one with a CTE.
: SEALED? ( ^plan ^VEC:vector<item> ^relation -- bool )
   {: plan items:^ r:^ :}
   items r AS-IS? 0= if true exit then
   plan r AS-IS-TABLE HOLDS-CTE? ;

CAST: >SCRATCH ( ^u8 -- ^scratch )

\ Releases the scratch's arena unless released, as the query's arena is cut
\ after a rejection.
: DROP-SCRATCH ( ^u8 -- ) >SCRATCH SCRATCH-ARENA @ ARENA:RELEASE ;

\ The plan's scratch, made by its first call in the query's arena.
: PLAN-SCRATCH-OF ( ^plan -- ^scratch )
   {: plan :}
   plan PLAN-SCRATCH @ dup NULL-PTR <> if exit then drop
   plan TREE SYNTAX-ARENA @
   [type] scratch width>n [: DROP-SCRATCH ;] ARENA:ALLOC-DISPOSE
   drop >SCRATCH {: sc:^ :}
   NULL-PTR sc SCRATCH-ARENA ! sc plan PLAN-SCRATCH ! sc ;

\ Opens the scratch for a PLAN-PLAIN compile: an arena and region of its
\ own, its texts and statement the region's, as GROUP-FRAME frames a group.
: OPEN-SCRATCH ( ^plan -- ^scratch )
   {: plan :}
   plan PLAN-SCRATCH-OF {: sc:^ :}
   plan TREE SYNTAX-ARENA @ ARENA:NEW-IN {: own:^ :} own sc SCRATCH-ARENA !
   NULL-PTR sc SCRATCH-SPARE !
   own ARENA:ALLOCATOR sc SCRATCH-SPARE NEW-REGION {: rg:^ :}
   rg sc SCRATCH-REGION !
   plan AL sc SCRATCH-AL !
   plan PLAN-LEAVES @ sc SCRATCH-LEAVES !
   plan PLAN-REGION @ sc SCRATCH-ENCLOSING !
   plan TEXTS sc SCRATCH-TEXTS ! plan PLAN-STATEMENT @ sc SCRATCH-STATEMENT !
   plan PLAN-READS @ sc SCRATCH-READS !
   plan PLAN-VARIABLES @ VEC:COUNT sc SCRATCH-VARS !
   plan PLAN-CHOICES @ sc SCRATCH-CHOICES !
   plan PLAN-SERIAL @ sc SCRATCH-SERIAL !
   plan PLAN-CTES @ CTES-LAST @ sc SCRATCH-CTE !
   plan PLAN-WALKS @ VEC:COUNT sc SCRATCH-WALKS !
   plan PLAN-SETS @ VEC:COUNT sc SCRATCH-SETS !
   plan PLAN-TESTS @ VEC:COUNT sc SCRATCH-TESTS !
   plan PLAN-MERGES @ VEC:COUNT sc SCRATCH-MERGES !
   rg REGION-ALLOCATOR plan PLAN-AL !
   rg REGION-ALLOCATOR NEW-FRAMED plan PLAN-LEAVES !
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   ts plan PLAN-TEXTS ! ts plan PLAN-STATEMENT !
   rg plan PLAN-REGION ! true plan PLAN-PLAIN ! sc ;

\ Puts the plan back as sc found it, keeping the variables the compile
\ added and their reads, which a compile again finds and counts no more.
: CLOSE-SCRATCH ( ^plan ^scratch -- )
   {: plan sc:^ :}
   false plan PLAN-PLAIN !
   sc SCRATCH-AL @ plan PLAN-AL ! sc SCRATCH-LEAVES @ plan PLAN-LEAVES !
   sc SCRATCH-ENCLOSING @ plan PLAN-REGION !
   sc SCRATCH-TEXTS @ plan PLAN-TEXTS !
   sc SCRATCH-STATEMENT @ plan PLAN-STATEMENT !
   plan PLAN-VARIABLES @ VEC:COUNT sc SCRATCH-VARS @ -
   sc SCRATCH-READS @ + plan PLAN-READS !
   sc SCRATCH-CHOICES @ plan PLAN-CHOICES !
   sc SCRATCH-SERIAL @ plan PLAN-SERIAL !
   plan PLAN-CTES @ {: list:^ :} sc SCRATCH-CTE @ {: last:^ :}
   last list CTES-LAST !
   last NULL-PTR = if NULL-PTR list CTES-FIRST !
   else NULL-PTR last CTE-NEXT ! then
   plan PLAN-WALKS @ sc SCRATCH-WALKS @ VEC:RESIZE
   plan PLAN-SETS @ sc SCRATCH-SETS @ VEC:RESIZE
   plan PLAN-TESTS @ sc SCRATCH-TESTS @ VEC:RESIZE
   plan PLAN-MERGES @ sc SCRATCH-MERGES @ VEC:RESIZE ;

\ Releases the scratch's arena, its region with it.
: END-SCRATCH ( ^scratch -- )
   {: sc:^ :}
   sc SCRATCH-ARENA @ ARENA:RELEASE NULL-PTR sc SCRATCH-ARENA ! ;

\ The list copied in the allocator.
: COPY-LIST ( ^ALLOC:allocator ^VEC:vector<n> -- ^VEC:vector<n> )
   {: al:^ list:^ :}
   al list LEN [type] n VEC:NEW {: out:^ :}
   list LEN 0 ?do list i VEC:AT @ out i VEC:AT ! loop out ;

\ Each binding's variable, its shape and whether it binds always, in al.
: BARE-COLUMNS ( ^ALLOC:allocator ^VEC:vector<binding>
      -- ^VEC:vector<binding> )
   {: al:^ cols:^ :}
   al cols VEC:COUNT BINDINGS-IN {: out:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      out b BINDING-VAR @ b BINDING-SHAPE @ NULL-PTR s" " BIND
      b BINDING-ALWAYS @ out LAST BINDING-ALWAYS !
   loop out ;

\ Pushes the variable of each binding that binds always.
: +ALWAYS-VARS ( ^VEC:vector<n> ^VEC:vector<binding> -- )
   {: vs:^ bs:^ :}
   bs NULL-PTR = if exit then
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b BINDING-ALWAYS @ if b BINDING-VAR @ vs VEC:PUSH ! then
   loop ;

\ The anchors of branches b, every branch built, in the plan's allocator;
\ NULL-PTR for fewer than two branches.
: NEW-ANCHORS ( ^plan ^branches -- ^anchors )
   {: plan b:^ :}
   plan b BRANCH-COUNT 2 < if NULL-PTR exit then
   plan AL {: al:^ :}
   al [type] anchors ALLOC:NEW {: a:^ :}
   al 0 [type] n VEC:NEW {: vs:^ :} al 0 [type] n VEC:NEW {: ends:^ :}
   vs a ANCHORS-VARS ! ends a ANCHORS-ENDS ! NULL-PTR a ANCHORS-UNION !
   b BRANCHES-ITEM @ {: u:^ :}
   u NULL-PTR <> if
      al 0 [type] n VEC:NEW {: us:^ :}
      us u ITEM-UNION-COLUMNS @ +ALWAYS-VARS us a ANCHORS-UNION !
   then
   plan b [: nip RELATION-BINDINGS @ vs swap +ALWAYS-VARS
      vs VEC:COUNT ends VEC:PUSH ! false ;] ANY-OF drop a ;

\ A copy of anchors a in the allocator, NULL-PTR for none.
: COPY-ANCHORS ( ^ALLOC:allocator ^anchors -- ^anchors )
   {: al:^ a:^ :}
   a NULL-PTR = if NULL-PTR exit then
   al [type] anchors ALLOC:NEW {: c:^ :}
   al a ANCHORS-VARS @ COPY-LIST c ANCHORS-VARS !
   al a ANCHORS-ENDS @ COPY-LIST c ANCHORS-ENDS !
   a ANCHORS-UNION @ {: us:^ :}
   us NULL-PTR = if NULL-PTR else al us COPY-LIST then c ANCHORS-UNION ! c ;

\ The OPTIONAL item of a group that QUALIFIES?: its first compile's columns'
\ variables, FILTERs, subject and anchors copied out, its scratch released.
: FIRST-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan TOP-LEVEL LEVEL-CELL @ {: cell:n :}
   plan TREE node NODE-A@ {: group:n :}
   plan OPEN-SCRATCH {: sc:^ :}
   plan node items OPTIONAL-GROUP {: r:^ filters:^ :}
   r RELATION-EMPTY? if plan sc CLOSE-SCRATCH sc END-SCRATCH exit then
   plan items r SEALED? {: sealed:bool :}
   sealed if plan r RELATION-BRANCHES @ NEW-ANCHORS else NULL-PTR then
   {: a:^ :}
   plan group r ROW-SUBJECT {: subject:n :}
   plan sc CLOSE-SCRATCH
   plan items 0 KIND-OPTIONAL NEW-ITEM {: it:^ :}
   plan AL {: al:^ :}
   NULL-PTR it ITEM-TABLE ! NULL-PTR it ITEM-WHERE !
   al r RELATION-BINDINGS @ BARE-COLUMNS it ITEM-COLUMNS !
   al filters COPY-LIST it ITEM-FILTERS !
   NULL-PTR it ITEM-BRANCHES ! subject it ITEM-SUBJECT ! cell it ITEM-CELL !
   true it ITEM-LATERAL ! sealed it ITEM-SEALED !
   al a COPY-ANCHORS it ITEM-ANCHORS !
   sc END-SCRATCH ;

\ OPTIONAL { P }: P less the FILTERs the LeftJoin holds; P that QUALIFIES?
\ compiles PLAN-PLAIN for its kind, columns and reads, leaving nothing else.
: OPTIONAL-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan TREE node NODE-A@ {: group:n :}
   plan items group QUALIFIES? if plan items node FIRST-ITEM exit then
   plan TOP-LEVEL LEVEL-CELL @ {: cell:n :}
   plan node items OPTIONAL-GROUP {: r:^ filters:^ :}
   r RELATION-EMPTY? if exit then
   plan items r SHAPE {: table:^ where:^ cols:^ :}
   plan items 0 KIND-OPTIONAL NEW-ITEM {: it:^ :}
   table it ITEM-TABLE ! where it ITEM-WHERE ! cols it ITEM-COLUMNS !
   cell it ITEM-CELL ! false it ITEM-LATERAL !
   plan it group r filters OPTIONAL-REST ;

\ A copy of the items before it, which narrowed its group as ITEMS built
\ it; NULL-PTR, narrowing nothing, where it is none of them.
: ITEMS-BEFORE ( ^plan ^VEC:vector<item> ^item -- ^VEC:vector<item> )
   {: plan items:^ it:^ :}
   [type] item width>n {: w:n :}
   plan AL 0 [type] item VEC:NEW {: before:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x it = if before unloop exit then
      x BYTE-VIEW before VEC:PUSH BYTE-VIEW w BYTE-COPY
   loop NULL-PTR ;

\ The OPTIONAL item it, its group compiled again under l and the items
\ before it; false, joining nothing, where that group is empty.
: CORRELATE ( ^plan ^item ^layer -- bool )
   {: plan it:^ l:^ :}
   false it ITEM-LATERAL !
   it ITEM-CELL @ {: cell:n :}
   plan TREE cell NODE-A@ {: node:n :}
   plan TOP-LEVEL {: top:^ :}
   top LEVEL-CELL @ {: was:n :} top LEVEL-ARMS @ {: arms:bool :}
   plan top LEVEL-ITEMS @ it ITEMS-BEFORE {: given:^ :}
   cell plan TOP-CELL!
   plan PLAN-OUTER @ {: outer:^ :} plan PLAN-GRAPH @ {: graph:str :}
   l NULL-PTR <> if l plan PLAN-OUTER ! then
   it ITEM-GRAPH @ plan PLAN-GRAPH !
   plan node given OPTIONAL-GROUP {: r:^ filters:^ :}
   outer plan PLAN-OUTER ! graph plan PLAN-GRAPH !
   plan TOP-LEVEL {: back:^ :}
   was back LEVEL-CELL ! arms back LEVEL-ARMS !
   r RELATION-EMPTY? if false exit then
   l NULL-PTR <> if plan r SUBSELECT {: t:^ cols:^ :} t NULL-PTR cols
   else
      given NULL-PTR = if plan AL 0 [type] item VEC:NEW else given then
      plan swap r SHAPE
   then
   it ITEM-COLUMNS ! it ITEM-WHERE ! it ITEM-TABLE !
   plan it plan TREE node NODE-A@ r filters OPTIONAL-REST true ;

: MINUS-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan EDGE-MINUS node NULL-PTR NULL-PTR PUSH-LEVEL
   plan plan TREE node NODE-A@ items CLOSED {: r:^ :}
   plan POP-LEVEL
   r RELATION-EMPTY? if exit then
   plan items r KIND-MINUS AS-IS-ITEM drop ;

\ BIND: an item whose place in the fold is its Extend.
: BIND-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan items node KIND-BIND NEW-ITEM drop ;

\ The constant's keys in key set k, their SQL array literal.
: TERM-KEYS ( ^plan n n -- str )
   {: plan t:n k:n :}
   plan k t KEYS-AMONG ;

\ `v<var>k<set>`, the data table's column of variable var's keys in set s.
: KEY-COLUMN$ ( ^plan n n -- str )
   {: plan var:n s:n :}
   plan TREE {: state :}
   state s" v" var FMT:INT$ JOIN$ {: a:str :}
   state a s" k" JOIN$ {: b:str :}
   state b s FMT:INT$ JOIN$ ;

\ Appends to ks the key column of set s for column k of the rows, which
\ holds variable var, unless the set lists none of its terms.
: +SET-KEY ( ^plan ^VEC:vector<data-key> n n n n -- )
   {: plan ks:^ rows:n k:n var:n s:n :}
   plan rows k [: plan swap s TERM-KEYS s" {}" STR:= ;] ALL-CELLS?
   if exit then
   plan AL [type] key ALLOC:NEW {: key:^ :}
   plan var s KEY-COLUMN$ key KEY-COL ! s key KEY-SET !
   s" " key KEY-FROM ! s" " key KEY-ON !
   s" " key KEY-SLOT-COL !
   ks VEC:PUSH {: e:^ :} key e DATA-KEY-KEY !
   plan rows k [: plan swap s TERM-KEYS ONE-ELEMENT? ;] ALL-CELLS?
   e DATA-KEY-ONE ! ;

\ Column k's key columns, of variable var, where each of its terms but
\ UNDEF has a key name; NULL-PTR for none.
: COLUMN-KEYS ( ^plan n n n -- ^data-keys )
   {: plan rows:n k:n var:n :}
   plan rows k [: plan TREE swap NAMED? ;] ALL-CELLS? 0= if
      NULL-PTR exit
   then
   plan AL 0 [type] data-key VEC:NEW {: ks:^ :}
   plan PLAN-STORE @ STORE-KEYS @ VEC:COUNT 0 ?do
      plan ks rows k var i +SET-KEY
   loop
   ks VEC:COUNT 0= if NULL-PTR exit then
   plan AL [type] data-keys ALLOC:NEW {: d:^ :}
   ks d DATA-KEYS-KEYS ! rows d DATA-KEYS-ROWS ! k d DATA-KEYS-COLUMN ! d ;

\ The data block's columns: each variable a term, always bound unless an
\ UNDEF is in its column, with its COLUMN-KEYS.
: DATA-COLUMNS ( ^plan n -- ^VEC:vector<binding> )
   {: plan node:n :}
   plan TREE {: state :}
   state node NODE-B@ {: rows:n :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      cols plan state list NODE-A@ VAR GENERIC plan PLAN-EMPTY @ s" " BIND
      cols LAST {: b:^ :}
      state rows k UNDEF-AT? 0= b BINDING-ALWAYS !
      plan rows k b BINDING-VAR @ COLUMN-KEYS b BINDING-DATA !
      k 1+ state list NODE-B@
   repeat 2drop cols ;

\ Appends `,` and the term's keys for key column e: an array, `[1]` of it
\ for one key, NULL for UNDEF.
: +KEYS-CELL ( ^plan ^rel n ^data-key -- )
   {: plan v:^ t:n e:^ :}
   v s" ," +SQL
   plan TREE t NODE-K N-UNDEF = if v s" NULL" +SQL exit then
   e DATA-KEY-ONE @ {: one:bool :}
   one if v s" (" +SQL then
   plan t e DATA-KEY-KEY @ v +KEY-ARRAY
   one if v s" )[1]" +SQL then ;

\ Appends the row's cells of each key column of cols.
: +KEY-CELLS ( ^plan ^rel n ^VEC:vector<binding> -- )
   {: plan v:^ row:n cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-DATA @ {: d:^ :}
      d NULL-PTR <> if
         plan TREE row d DATA-KEYS-COLUMN @ ROW-CELL {: t:n :}
         d DATA-KEYS-KEYS @ {: ks:^ :}
         ks VEC:COUNT 0 ?do plan v t ks i VEC:AT +KEYS-CELL loop
      then
   loop ;

\ Appends the row `(t,...)`, each term a parameter, UNDEF NULL, then its
\ key cells.
: +DATA-ROW ( ^plan ^rel n ^VEC:vector<binding> -- )
   {: plan v:^ row:n cols:^ :}
   plan TREE {: state :}
   v s" (" +SQL
   row begin dup 0<> while
      {: list:n :} state list NODE-A@ {: term:n :}
      list row <> if v s" ," +SQL then
      state term NODE-K N-UNDEF = if v s" NULL::jsonb" +SQL
      else plan v term +TERM-ARG then
      state list NODE-B@
   repeat drop plan v row cols +KEY-CELLS v s" )" +SQL ;

\ Appends `,` and the name of each key column of cols.
: +KEY-NAMES ( ^rel ^VEC:vector<binding> -- )
   {: v:^ cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-DATA @ {: d:^ :}
      d NULL-PTR <> if
         d DATA-KEYS-KEYS @ {: ks:^ :}
         ks VEC:COUNT 0 ?do
            v s" ," +SQL v ks i VEC:AT DATA-KEY-KEY @ KEY-COL @ +SQL
         loop
      then
   loop ;

\ The data block as a derived table, `(SELECT * FROM (VALUES ...) AS
\ d(vK,...,vKkS,...))`; with no variables, one empty solution per row.
: DATA-TABLE ( ^plan n ^VEC:vector<binding> -- ^rel )
   {: plan node:n cols:^ :}
   plan TREE {: state :}
   state node NODE-B@ {: rows:n :}
   plan NEW-SQL {: v:^ :}
   cols VEC:COUNT 0= if
      v s" (SELECT FROM generate_series(1," +SQL
      v state rows LIST-LENGTH +INT v s" ))" +SQL
      v exit
   then
   v s" (SELECT * FROM (VALUES " +SQL
   rows begin dup 0<> while
      {: list:n :}
      list rows <> if v s" ," +SQL then
      plan v state list NODE-A@ cols +DATA-ROW
      state list NODE-B@
   repeat drop
   v s" ) AS d(" +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      v cols i VEC:AT BINDING-VAR @ +NAME
   loop v cols +KEY-NAMES v s" ))" +SQL v ;

\ VALUES: its data block as a joined derived table; one with no rows is
\ statically empty.
: VALUES-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan node DATA-COLUMNS {: cols:^ :}
   plan TREE node NODE-B@ 0= if
      plan items plan NEW-SQL cols true CHILD-ITEM
   else
      plan plan node cols DATA-TABLE cols SUBSTITUTED {: t:^ :}
      plan items t cols false CHILD-ITEM
   then items dup VEC:COUNT 1- VEC:AT {: it:^ :}
   node it ITEM-DATA ! KIND-VALUES it ITEM-KIND ! ;

\ A VALUES its IN filter lowers, as an item that only narrows: columns would
\ number its variable before later triples' and rename the SQL's columns.
: NARROWING-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan items 0 KIND-NARROWING PUSH-ITEM {: it:^ :}
   NULL-PTR it ITEM-TABLE ! plan 0 NEW-BINDINGS it ITEM-COLUMNS !
   true it -1 NEW-CHOICE CHOICE-ALIVE !
   node it ITEM-DATA ! ;

\ Drops the narrowing items, the others kept in order.
: DROP-NARROWING ( ^VEC:vector<item> -- )
   {: items:^ :}
   [type] item width>n {: w:n :}
   0 items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it ITEM-KIND @ KIND-NARROWING KIND-EQ 0= if
         it BYTE-VIEW over items swap VEC:AT BYTE-VIEW w BYTE-COPY 1+
      then
   loop items swap VEC:RESIZE ;

\ Whether each one-term row's term is untyped and no two rows hold one;
\ reading makes one node per term, so a set of term node indexes finds repeats.
: DISTINCT-TERMS? ( ^plan n -- bool )
   {: plan rows:n :}
   plan TREE {: state :}
   0 rows begin dup 0<> while
      {: k:n list:n :} k 1+  state list NODE-B@
   repeat drop {: n:n :}
   n 2 * 1 begin 2dup > while 2 * repeat nip {: cap:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL cap [type] n VEC:NEW 0 VEC:AT {: keys:^ :}
   plan WORK-AL cap [type] n VEC:NEW 0 VEC:AT {: used:^ :}
   rows begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-A@ {: t:n :}
      plan t UNTYPED? 0= if work mark ARENA:CUT false exit then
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

\ Whether the path has a walk in it.
: WALKED? ( ^syntax n -- bool )
   {: state path:n :}
   path begin {: node:n :}
      state node NODE-K N-PATH <> if false exit then
      state node TEXT$ {: op:str :}
      op s" +" STR:= op s" *" STR:= or op s" ?" STR:= or if true exit then
      op s" !" STR:= if false exit then
      state node NODE-B@ dup 0<> if
         state swap RECURSE if true exit then
      else drop then
      state node NODE-A@
   again ;

\ Whether pattern n has a walk with the variable at an end.
: WALK-END? ( ^syntax n str -- bool )
   {: state t:n name:str :}
   state t name BINDS? 0= if false exit then
   state state t NODE-B@ WALKED? ;

\ Whether the group's patterns are all joined.
: JOINED? ( ^syntax n -- bool )
   {: state group:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ NODE-K {: k:n :}
      k N-OPTIONAL = k N-MINUS = or k N-BIND = or k N-FILTER = or
      if false exit then
      state list NODE-B@
   repeat drop true ;

\ The nested group that is the group's only pattern, the rest FILTERs,
\ else 0.
: SOLE-GROUP ( ^syntax n -- n )
   {: state group:n :}
   0 state group NODE-A@ begin dup 0<> while
      {: found:n list:n :} state list NODE-A@ {: node:n :}
      state node NODE-K {: k:n :}
      k N-FILTER = if found else
         k N-GROUP = found 0= and 0= if 0 exit then
         node
      then
      state list NODE-B@
   repeat drop ;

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

\ The part of triple n that names the variable, else -1.
: NAMED-PART ( ^syntax n str -- n )
   {: state t:n name:str :}
   3 0 do
      state state t i PART name VAR-NAMED? if i unloop exit then
   loop -1 ;

\ Whether triple n, verb no path, names the variable at a part that records
\ of one source holding it read from one slot, where its IN lowers.
: ONE-SLOT-READS? ( ^plan n str -- bool )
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
   loop {: recs:^ :}
   recs LEN 0<> if plan recs 0 RUN-STOP recs LEN = else false then
   if plan plan t recs NEW-READER k ONE-SLOT? else false then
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

\ Whether the VALUES at list cell at is of the variable, TERMS-ONLY?
\ admits it, and a GRAPH of the variable meets it.
: PICKS? ( ^plan n n n str -- bool )
   {: plan top:n group:n at:n name:str :}
   plan TREE {: state :}
   state at NODE-A@ {: v:n :}
   state v NODE-K N-VALUES <> if false exit then
   state v VALUES-VAR$ name STR:= 0= if false exit then
   plan top v TERMS-ONLY? 0= if false exit then
   plan group at name [: GRAPH-OF? ;] NEAR? ;

\ The group's first VALUES of the variable that PICKS? admits, else 0.
: PICKER ( ^plan n n str -- n )
   {: plan top:n group:n name:str :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :}
      plan top group list name PICKS?
      if state list NODE-A@ exit then
      state list NODE-B@
   repeat drop 0 ;

\ The VALUES whose graphs alone GRAPH node's variable can be, else 0.
: GRAPH-PICKS ( ^plan n n n -- n )
   {: plan top:n group:n node:n :}
   plan TREE {: state :}
   state node NODE-A@ {: g:n :}
   state g NODE-K N-VAR <> if 0 exit then
   plan top group state g TEXT$ PICKER ;

\ The FILTER `?v IN (t, ...)` of the one-variable VALUES' terms, placed
\ at the VALUES.
: IN-FILTER ( ^plan n -- n )
   {: plan node:n :}
   plan TREE {: state :}
   0 state node NODE-B@ begin dup 0<> while
      {: tail:n list:n :}
      state state state list NODE-A@ NODE-A@ tail CONS
      state list NODE-B@
   repeat drop state swap REVERSE {: terms:n :}
   state state node NODE-A@ NODE-A@ {: var:n :}
   state N-BINARY s" IN" var terms OPERATOR-NODE {: e:n :}
   state N-FILTER e UNARY-NODE {: f:n :}
   state node NODE-TOKEN@ {: at:n :}
   state e at NODE-TOKEN! state f at NODE-TOKEN! f ;

\ VALUES at cell at: nothing where it picks its variable's graphs,
\ `?v IN (terms)` where a triple it meets reads ?v from one slot, else
\ its joined table.
: +VALUES ( ^plan n n n n ^VEC:vector<item> ^VEC:vector<n> -- )
   {: plan top:n group:n at:n node:n items:^ filters:^ :}
   plan top node TERMS-ONLY? if
      plan TREE node VALUES-VAR$ {: name:str :}
      plan top group name PICKER node = if exit then
      plan group at name [: ONE-SLOT-READS? ;] NEAR? if
         plan node IN-FILTER filters VEC:PUSH !
         plan items node NARROWING-ITEM exit
      then
   then plan items node VALUES-ITEM ;

\ A triple node s p o, placed at node at's token.
: TRIPLE-NODE ( ^plan n n n n -- n )
   {: plan at:n s:n p:n o:n :}
   plan TREE {: state :}
   state N-TRIPLE s p BINARY-NODE {: t:n :}
   state t o NODE-C!
   state t state at NODE-TOKEN@ NODE-TOKEN! t ;

: GROUP-NODE ( ^plan n -- n )
   {: plan triple:n :}
   plan TREE {: state :}
   state N-GROUP ADD-NODE {: g:n :}
   state triple 0 CONS state g rot NODE-A! g ;

\ The two triples' groups as a UNION item.
: ALTERNATIVE ( ^plan ^VEC:vector<item> n n -- )
   {: plan items:^ left:n right:n :}
   plan TREE N-UNION plan left GROUP-NODE plan right GROUP-NODE
      BINARY-NODE {: u:n :}
   plan items u plan u EXACT-ARMS? UNION-ITEM ;

\ s !(...) o: the forward members' triple, the inverse members' with s
\ and o swapped, or a UNION of the two (SPARQL 1.1 section 18.2.2.9).
: NEGATED-ITEM ( ^plan ^VEC:vector<item> n n n n -- )
   {: plan items:^ at:n s:n path:n o:n :}
   plan TREE {: state :}
   state path NODE-A@ {: list:n :}
   state list false MEMBERS {: ahead:n :}
   state list true MEMBERS {: back:n :}
   state N-PATH s" !" ahead 0 OPERATOR-NODE {: fwd:n :}
   state N-PATH s" !" back 0 OPERATOR-NODE {: inv:n :}
   back 0= if plan items plan at s fwd o TRIPLE-NODE TRIPLE-ITEM exit then
   ahead 0= if plan items plan at o inv s TRIPLE-NODE TRIPLE-ITEM exit then
   plan items plan at s fwd o TRIPLE-NODE plan at o inv s TRIPLE-NODE
   ALTERNATIVE ;

\ The members of path's `|` chain.
: CHAIN-MEMBERS ( ^syntax n -- n )
   {: state path:n :}
   state path s" |" OPERATOR? 0= if 1 exit then
   state state path NODE-A@ RECURSE state state path NODE-B@ RECURSE + ;

\ Union u, 0 for none, and the groups of s m o for each member m of
\ path's `|` chain, in written order, nested left as a written UNION.
: PATH-UNION ( ^plan n n n n n -- n )
   {: plan u:n at:n s:n path:n o:n :}
   plan TREE {: state :}
   state path s" |" OPERATOR? if
      plan u at s state path NODE-A@ o RECURSE {: v:n :}
      plan v at s state path NODE-B@ o RECURSE exit
   then
   plan plan at s path o TRIPLE-NODE GROUP-NODE {: g:n :}
   u 0= if g exit then
   state N-UNION u g BINARY-NODE ;

\ A `+`, `*` or `?` triple, a walk the group joins after its joined items.
: WALK-ITEM ( ^plan ^VEC:vector<item> n -- )
   KIND-PATH NEW-ITEM drop ;

\ s path o expanded into items; the plan records each `/`'s fresh variable.
: EXPAND ( ^plan ^VEC:vector<item> n n n n -- )
   {: plan items:^ at:n s:n path:n o:n :}
   plan TREE {: state :}
   state path NODE-K N-PATH <> if
      plan items plan at s path o TRIPLE-NODE TRIPLE-ITEM exit
   then
   state path NODE-A@ {: x:n :}
   state path NODE-B@ {: y:n :}
   state path s" ^" OPERATOR? if plan items at o x s RECURSE exit then
   state path s" /" OPERATOR? if
      state ANONYMOUS {: f:n :}
      plan items at s x f RECURSE
      plan items at f y o RECURSE
      plan [: plan plan PLAN-FRESH @ plan f VAR +INDEX plan PLAN-FRESH ! ;]
         IN-STATEMENT exit
   then
   state path s" |" OPERATOR? if
      \ Each member reads at least once: reject a long chain before it is built.
      plan state path CHAIN-MEMBERS CHECK-READS
      plan 0 at s path o PATH-UNION {: u:n :}
      plan items u plan u EXACT-ARMS? UNION-ITEM exit
   then
   state path NEGATED? if plan items at s path o NEGATED-ITEM exit then
   plan items plan at s path o TRIPLE-NODE WALK-ITEM ;

: PATTERN-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ triple:n :}
   plan TREE {: state :}
   state triple NODE-B@ {: verb:n :}
   state verb NODE-K N-PATH <> if plan items triple TRIPLE-ITEM exit then
   plan items triple state triple NODE-A@ verb state triple NODE-C@
   EXPAND ;

\ The triple of s p and each object, a further one at its list cell.
: OBJECTS-ITEMS ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ run:n :}
   plan TREE {: state :}
   state run NODE-A@ state run NODE-B@ {: s:n p:n :}
   state run NODE-C@ {: first:n :}
   first plan TOP-LEVEL LEVEL-OBJECT !
   plan items plan run s p first TRIPLE-NODE PATTERN-ITEM
   state run NODE-D@ begin dup 0<> while
      {: cell:n :} state cell NODE-A@ {: o:n :}
      o plan TOP-LEVEL LEVEL-OBJECT !
      plan items plan cell s p o TRIPLE-NODE PATTERN-ITEM
      state cell NODE-B@
   repeat drop ;

\ The object of the member's rdf:rest triple: the next member's blank
\ node, else the run's rdf:nil.
: REST-OBJECT ( ^syntax n n -- n )
   {: state run:n cell:n :}
   state cell NODE-D@ {: next:n :}
   next 0<> if next exit then
   state run NODE-D@ ;

\ Each member's rdf:first and rdf:rest triples, at its list cell.
: COLLECTION-ITEMS ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ run:n :}
   plan TREE {: state :}
   state run NODE-B@ state run NODE-C@ {: first:n rest:n :}
   state run NODE-A@ {: head:n :}
   state state head NODE-VALUE@ CELL head
   begin dup 0<> while
      {: b:n cell:n :} state cell NODE-A@ {: m:n :}
      plan items plan cell b first m TRIPLE-NODE PATTERN-ITEM
      state run cell REST-OBJECT {: next:n :}
      plan items plan cell b rest next TRIPLE-NODE PATTERN-ITEM
      next state cell NODE-B@
   repeat 2drop ;

\ The group's items and FILTERs; top is the group GROUP folds, to whose
\ items a joined group or GRAPH group in it adds its own.
: ITEMS ( ^plan n n ^VEC:vector<item> ^VEC:vector<n> -- )
   {: plan top:n group:n items:^ filters:^ :}
   plan TREE {: state :}
   plan PLAN-GRAPH @ {: outer:str :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: node:n :}
      list plan TOP-CELL!
      state node NODE-K case
         N-TRIPLE of plan items node PATTERN-ITEM endof
         N-OBJECTS of plan items node OBJECTS-ITEMS endof
         N-COLLECTION of plan items node COLLECTION-ITEMS endof
         N-GROUP of
            plan top node MERGED? if
               plan EDGE-GROUP node items filters PUSH-LEVEL
               plan top node items filters RECURSE
               plan POP-LEVEL
            else plan items plan node items GROUP-FRAME CHILD-ITEM then
         endof
         N-UNION of
            plan items node plan TOP-LEVEL LEVEL-ARMS @ UNION-ITEM
         endof
         N-OPTIONAL of plan items node OPTIONAL-ITEM endof
         N-MINUS of plan items node MINUS-ITEM endof
         N-GRAPH of
            plan node JOINED-GRAPH {: k:n :}
            k 0< if
               plan items node plan top group node GRAPH-PICKS GRAPH-ITEM
            else
               plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-GRAPH @
               plan PLAN-GRAPH !
               state node NODE-B@ {: inner:n :}
               plan EDGE-GROUP inner items filters PUSH-LEVEL
               plan top inner items filters RECURSE
               plan POP-LEVEL
               outer plan PLAN-GRAPH !
            then
         endof
         N-BIND of plan items node BIND-ITEM endof
         N-VALUES of plan top group list node items filters +VALUES endof
         N-SELECT of plan items node SUBQUERY-ITEM endof
         \ N-FILTER: a group holds no other pattern.
         node filters VEC:PUSH !
      endcase
      state list NODE-B@
   repeat drop ;

;package
