\ emit.f - a parsed query compiled to one PostgreSQL statement on the native
\ columns the store describes. Its parameters are the query's constants and
\ names; no query text enters the statement. The description's texts, a
\ slot's `term`, a source's `graph` and a key set's keys, are string
\ literals: the host wrote them, store.f checked them, and as parameters
\ they would grow with the description past the 65,535 one call takes.
\
\ A relation is a FROM list and a WHERE, usable as a FROM item, and, for
\ each variable in scope, a binding: always bound or maybe, and its form,
\ a native column of one shape or a JSONB term, GENERIC or KNOWN (a term
\ the compiler knows).
\
\ A group's triple pattern matches its candidate sources: those whose
\ slots hold the pattern's constants, a column's shape by its `holds`, and
\ whose graph is the active graph's. Shape inference keeps a candidate
\ only while each of its always-bound variables meets a live candidate of
\ every other joined item binding it always (one shape, or a part and its
\ root; a shape and a term it holds; two terms that are one), to a
\ fixpoint; a joined item left with none makes the group empty, with no
\ SQL. A variable a joined VALUES column with no UNDEF, or a BIND of a
\ constant, fixes to a set of terms narrows as those constants would:
\ before shape inference a joined triple loses each candidate whose slot
\ at that variable holds none of them. Before shape inference a joined
\ triple loses each candidate whose `cols` entry has `only` {k, N} once
\ an IRI i is pinned in column k of its row, N does not list i and
\ another entry's `only` on k of the slot lists it: the triple's own
\ constant at a slot keyed on k pins it, and so does that of another
\ joined triple of its subject whose every candidate reads the row by the
\ same unique subject slot. A nested group's items
\ are narrowed with its parent's joined items before it, as one group,
\ the parent's items keeping their choices; an EXISTS group, a subquery
\ and a walk step are narrowed alone. A pattern's candidates
\ group by the description source they were read from: one group is that
\ source's FROM item, several a UNION ALL of one branch per group, and
\ where a group's candidates read several columns at a slot, a variable
\ binds their COALESCE, a native binding meets it through the columns of
\ its root, and a constant is held by one of them. A pattern of one such
\ group whose subject slot is a unique column reads the row an
\ earlier pattern of its subject reads from that source's FROM item by
\ that column. A rows union, one every source of which gives `rows` and
\ whose branches no step after its fold reads, has each branch read the
\ source's `rows` F alone, with no WHERE: its conditions, the `rows` column
\ first, are its column ok, which the group tests beside the meets on the
\ union's columns. PostgreSQL pulls into a union's append only a branch of
\ one table with no WHERE, so it can probe or hash such a union; it has no
\ arms. Two rows unions of one run on one subject variable read one row of
\ each F, as one union with a branch per F, where each source's subject
\ slot is a unique column, neither reads two sources of one F, and any two
\ sources across them share F and subject slot or hold no subject in
\ common. A nested group, and a GRAPH of a named graph's IRI, with no
\ OPTIONAL, MINUS, BIND or FILTER directly in it adds its items to its
\ parent's, join being associative. So does a nested group that is the
\ only pattern of the group being folded (not an OPTIONAL's) or of such a
\ nested group, its FILTERs joining the parent's: Filter(F2, Join(Z,
\ Filter(F1, P))) is Filter(F1 && F2, P). Any other nested group is a
\ derived table. A chain of UNIONs is one UNION ALL derived table of its
\ groups that are not statically empty, written again at each read: as a
\ CTE PostgreSQL plans it per read alike, or materialized loses its
\ probes. Where a union's counts merge per FROM item, a branch whose
\ solutions are another union's with constants added, such as GRAPH's
\ variable bound to its graph, counts as that union's branches, each
\ binding the constants. A union's column is
\ native where every branch binding it has a shape of one root, the
\ root's where they differ, NULL where a branch does not bind it. A
\ subquery is a derived table of its projection; its variables are a
\ frame of their own.
\
\ A group folds its items in order (SPARQL 1.1 section 18.2.2.6) into one
\ FROM of CROSS JOINs: a joined item meets the bindings so far in the
\ WHERE, an OPTIONAL is a LEFT JOIN whose ON holds the meeting and the
\ OPTIONAL's FILTERs, a MINUS is a correlated NOT EXISTS. An OPTIONAL of
\ the statement's WHERE whose group is one triple, no path, reading one
\ row by a unique subject slot of a variable the solutions so far bind
\ always, and FILTERs reading only its variables and theirs bound always,
\ joins after the slice of a SELECT with LIMIT or OFFSET that neither
\ groups nor is DISTINCT, where nothing after it reads a variable it adds
\ but as a projected name: it extends each solution by at most one row,
\ and PostgreSQL never moves a LIMIT below a join. An OPTIONAL's
\ group with an OPTIONAL in it, no BIND and no KNOWN binding joins as its
\ own FROM in parentheses, its WHERE in the ON; any other is a derived
\ table. An OPTIONAL whose group's solutions are a union's, each branch
\ binding always a variable the bindings so far bind always, joins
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
\ running the union once per row on the left. A BIND's variable is its
\ expression, written at each read; one that calls RAND, UUID, STRUUID or
\ a value-building function outside an aggregate, or that PostgreSQL
\ would plan as more than MOST-COPIED bytes, is a column of a derived
\ table of the bindings so far: each solution then evaluates a building
\ call once, which its share of the byte limit counts on. Each of the
\ group's FILTERs whose every variable, an EXISTS's included, those
\ bindings bind always and that calls no RAND, UUID or STRUUID holds in
\ that table, which no condition outside it reaches: there it keeps the
\ same rows, and such a variable keeps its value through the items after.
\ A VALUES is a joined derived table of its data block's terms, or `?v IN
\ (terms)` where RESTRICTS? holds. The joined
\ items up to the next OPTIONAL, MINUS or BIND fold in connected order,
\ next the first written of those that share a variable with the bindings
\ so far and have a given end, a derived table having one, else share one,
\ else have a given end, else of all, as PostgreSQL plans together only
\ join_collapse_limit FROM items, in written order. A triple read from
\ several description sources is a union of one branch per source. Where
\ it is no rows union, the bindings so far bind always every variable it shares
\ with them (an arm shows the CTE's value, where a maybe binding needs the first
\ bound of the two), a branch binds one of those natively, of its root or
\ through its shape's `in` for a term (else every arm hashes), no EXISTS
\ around it substitutes a binding, which a CTE at the WITH cannot read,
\ and it has no given subject or object, which PostgreSQL pushes into each
\ branch itself, those bindings become a CTE at the statement's WITH and the
\ union a UNION ALL of arms: PostgreSQL plans each arm's join itself, an
\ index probe or a hash. The CTE's rows carry each pending FILTER whose
\ variables they bind always and that calls no RAND, UUID or STRUUID. An arm
\ joins the CTE to the branches of one FROM item that meet it alike: each
\ shared variable bound in all of them to one text in one shape, spread and
\ always, or to a constant in each, and at least one not to a constant. One
\ branch is `SELECT c.*, <columns> FROM <CTE> AS c CROSS JOIN <FROM> WHERE
\ <its WHERE and meet>`; several are `... CROSS JOIN LATERAL (VALUES (<ok>,
\ <columns>), ...) AS x(ok, ...) WHERE <meet> AND x.ok`, a row per branch,
\ its ok the branch's WHERE and its constants' tests of the CTE's row. The
\ columns are the bindings the branches add that something after the
\ union reads. Such a union folds before a joined item sharing no
\ variable with the bindings so far, whose rows would multiply the CTE's;
\ any other union folds after the joined items up to the next OPTIONAL,
\ MINUS or BIND, one not joined by arms as one derived table. The CTE is
\ at the WITH, since one inside the union's derived table would stop
\ PostgreSQL flattening the union. Rows one item gives, a source read
\ with no constant end, are inlined with the FILTERs they carry, so
\ PostgreSQL plans each arm's scan, in parallel workers too; any others,
\ several items' included, are materialized, computed once, since inlined
\ into each arm their joins are planned again there and lose their index
\ probes, though PostgreSQL then runs the arms in one process. Two always
\ bindings of a variable meet as equal, a native one the anchor: native
\ `=` within a shape and between a part and a shape it is within, `col =
\ in(term)` against a term, JSONB `=` between terms. A maybe binding
\ meets also where either is NULL, and the variable is then the first
\ bound of the two. Each condition is written once, a volatile one
\ (RAND, UUID, STRUUID) at each writing. A constant IRI predicate at a
\ slot keyed on column k and a constant object at a column whose `pair` is
\ on k are one pair match, `call(k, col) = ANY(call(keys, in(term)))`, so
\ PostgreSQL estimates them from the pair's statistics, not as two
\ independent clauses. A subject's row reads its source's `unscoped` FROM
\ item where it has one when the triple that opens it, or a later driver
\ of its run before the first one UNLINKED? holds of, holds a constant IRI
\ or plain string through a key, a variable its group's keyed IN list
\ limits there, with that list's key match, or a constant subject at one
\ column, a subject under an EXISTS that `from` holds it; so PostgreSQL's
\ estimate multiplies in no clause of `from` that the constant makes
\ redundant. Any other triple that reads the row reads it as it is.
\ A slot's column that may hold NULL is tested `IS NOT NULL` at the end of
\ its WHERE or ON, unless an `=` of that WHERE or ON reads it (a meeting, an
\ IN's `=`s, a constant, a key match, a pair match, an equality a FILTER
\ implies) or a FILTER's conjunct there compares the column itself natively,
\ not as an IN list's member, since PostgreSQL would count the column's null
\ fraction twice; a FILTER's other text is not read. The group's other
\ FILTERs read the folded bindings. An
\ expression has two SQL forms, its term, JSONB, and its test, an SQL
\ boolean; a FILTER and HAVING hold its test, all else its term. A
\ comparison (`=`, `!=`, `<`, `<=`, `>`, `>=`, IN or NOT IN of a list)
\ lowers to SQL's own on the native columns, which an index on the
\ column (a date's, one on its `day`) serves, when one operand is a
\ natively bound variable and all are numbers, all strings, all
\ instants, all times or all dates: a variable bound to a column of a
\ numeric shape holding xsd:integer and xsd:decimal or an xsd:integer or
\ xsd:decimal literal, a variable bound to a text shape holding
\ xsd:string or a literal with no language tag and no datatype but
\ xsd:string, a variable bound to a timestamptz shape holding
\ xsd:dateTime or an xsd:dateTime literal, a variable bound to a time
\ shape holding xsd:time or an xsd:time literal whose zone is none, `Z`,
\ `+00:00` or `-00:00`, or one variable bound to a shape with a `day`
\ holding no datatype but xsd:date, xsd:gYear and xsd:gYearMonth,
\ compared as its `day`, and xsd:date literals; two date variables stay
\ generic: the generic call finds a year's or month's term equal to
\ itself, its `day` NULL. An instant or date literal is read by
\ sparql.instant, as the generic call reads it: a value without a zone
\ as UTC's, where a cast reads it in the session's zone; a time literal
\ by sparql.time_of_day. A date compares as date with timestamp, never
\ timestamptz, which reads the session's zone; a year's or month's `day`
\ is NULL, as the generic call is. Strings order by code point, as
\ SPARQL's do: COLLATE "C", which only an index COLLATE "C" serves; `=`,
\ `!=`, IN and NOT IN take the columns' one deterministic collation,
\ under which strings are equal exactly when their code points are, so
\ an index on the column serves them. A lowered comparison answers as
\ the generic call does; an unbound operand and an ill-typed number,
\ instant, time or date are NULL in both. Each other conjunct of such a
\ test that is `=` of a natively bound variable and an IRI or a plain or
\ language-tagged string, either way round, IN a list of only those, or
\ sameTerm of it and any constant also adds the native equality it
\ implies. A keyed native binding's implied equality with an IRI or a
\ plain string is its key match, one for an IN list, which a lowered `=`
\ or IN of it adds too. The test stays and decides.
\
\ [NOT] EXISTS substitutes the solution it reads (SPARQL 1.1 section
\ 18.6): each binding of a variable that solution binds meets its binding
\ once, where it is made: a slot, GRAPH's variable, BIND's, a VALUES or
\ subquery column, a walk's end. A variable it binds always is no slot's
\ variable. A FILTER's and a BIND's expression read their scope through the
\ substitution, and a nested EXISTS substitutes that scope, the innermost
\ solution first.
\
\ A triple whose verb is a path expands before shape inference: `^p`
\ swaps subject and object, `p/q` is two triples joined on a fresh
\ variable, which no column carries once both are folded, `p|q|r` one
\ UNION of its members, however `|` nests; `!(...)` matches the sources
\ whose predicate is none of its IRIs, its inverse members with subject
\ and object swapped, a UNION when it has both. `p+`, `p*` and `p?` are walks,
\ each folded after the joined items up to the next OPTIONAL, MINUS or
\ BIND, or, with an end the solutions so far bind always, before the
\ first of those items, in connected order, that shares no variable
\ with them, whose cross product the seeds would read: a WITH
\ RECURSIVE CTE of p's steps from its seeds, UNION (distinct) so a
\ cycle ends. The seeds are a constant end or one the
\ substitution binds always, its value, else the distinct values of
\ an end the solutions so far bind always, which are then written once as
\ a CTE both read, else every subject of p's steps for `+` and every
\ subject and object in the active graph for `*` and `?`; from the
\ object end the walk steps backwards. `*` and `?` add each seed as its
\ own end. A walk's steps, when its operand has a walk in it, are a CTE
\ at the statement's WITH, which reads no scope, so a nested path writes
\ each walk once; the active graph's subjects and objects are one CTE
\ there, which the seeds of every walk from every node read. The node test
\ and the node CTE leave out a column read that implies another of the
\ active graph (one FROM item, one column under shapes of one root, every
\ column the other tests non-null tested too), the first of equal ones
\ kept. A FROM item's constants, of the term reads whose rows pass alike,
\ are one list, each term once, read when a row of it passes their tests:
\ one VALUES branch and one `IN (...) AND EXISTS (...)` test, not a scan per
\ constant. Where one of the steps' start and end forms is a term, the CTE
\ carries n, the end in the start form, converted once per end so that a
\ step compares columns, not a term the host parses per pair scanned; where
\ the steps hold an, the start's columns of the end's root, each branch's
\ when they are a union, a further step compares an with the end instead,
\ and the first step an with the seed when the seeds' form is of that root,
\ or with the root's `in` of a given term only those columns may hold.
\
\ The CTE a union's arms join, a walk's rest, those of a union joined
\ branch by branch and an evaluated BIND's or SELECT expression's, writes
\ only the bindings read after it, decided from the items built and the
\ syntax still ahead; an evaluated variable nothing reads and no
\ substitution meets has no CTE.
\
\ A query that GROUP BY or an aggregate groups reads its groups, a derived
\ table grouped on its keys' anchors, native where native, whose columns
\ hold the aggregates and whose HAVING holds its conditions. SUM, AVG,
\ MIN and MAX without DISTINCT of a variable bound always to a column of
\ a numeric shape holding xsd:integer and xsd:decimal, and MIN and MAX of
\ one of a text shape holding xsd:string, aggregate the column: SUM and
\ AVG are sparql.number of its sum and of that over the count, in SPARQL's
\ datatype, an integer 0 for no solution, and MIN and MAX the shape's
\ `out` of its min or max, text compared COLLATE "C". Any other goes
\ through its runtime aggregate, or any_value for SAMPLE, DISTINCT always,
\ which holds one term or one running total per group, DISTINCT dropping
\ duplicates of sparql.normalize of the operand. GROUP_CONCAT is
\ string_agg beside sparql.concat_bound, which raises past its share of
\ the byte limit. A query with a GROUP_CONCAT groups a derived table of
\ its solutions whose columns hold every GROUP_CONCAT's operand term, each
\ of its ORDER BY keys and every group key's term, which the aggregates,
\ the GROUP BY and the grouped SELECT read: each is evaluated once, so a
\ volatile key or operand gives one value to every reader. A
\ GROUP_CONCAT DISTINCT reads a derived table above that one whose
\ row_number over its group's keys and sparql.normalize of its value,
\ in ORDER BY's order, keeps each value's first row: string_agg's
\ DISTINCT compares value text, merging "a" with "a"@en. Where the
\ grouped solutions are one union's of two or more branches and no key or
\ aggregate calls EXISTS, each branch groups on its own, on its keys'
\ anchors as the whole query does, and presents its columns as the
\ union's columns do. Where every aggregate is COUNT without DISTINCT,
\ every GROUP BY key binds a variable and two of the branches' sources
\ read one FROM item with keys equal in text and shape root, the
\ partial counts regroup, those alike counted in one scan, each filtered
\ by its conditions. Else, where a GROUP BY variable binds each branch
\ always to a term no other branch binds it to, each group lies in one
\ branch: the branches' groups are the groups, and a WHERE over them
\ holds the conditions. Else, where every aggregate is COUNT, MIN, MAX or
\ SAMPLE without DISTINCT and every GROUP BY key binds a variable, the
\ branches' partial groups regroup: COUNT sums its counts, 0 for none;
\ MIN and MAX take the first of their partials in ORDER BY's order,
\ which an unbound leads as in the whole, or where the union's column is
\ native the min or max of their native partials, and SAMPLE any bound
\ one; a branch with no solution keeps no partial. SUM and AVG add
\ doubles one by one, so regrouping changes their answer, and DISTINCT
\ meets across branches: those group the whole union. A trailing VALUES
\ joins the solutions that leaves. SELECT's expressions bind as
\ BIND's do, over the solutions, each a maybe binding but an always bound
\ aggregate's: COUNT's, a native SUM's, and with GROUP BY, whose every
\ group has a solution, MIN's, MAX's or SAMPLE's of a variable the
\ grouped solutions bind always. DISTINCT groups the projected columns. ORDER
\ BY's keys number the solutions, and the number orders the slice, the running
\ byte total and the document. The projection is one derived table, which the
\ document or a subquery reads.
\ A source union's branches are never kept: each use builds them from the
\ union's item under the FILTERs its group had when it started, one at a
\ time, or together in a region scoped to the step that reads them together:
\ BY-BRANCH, a join by arms, or a grouped union's counts. Its first pass
\ folds its columns. A step after its fold may read its branches only where
\ it is its group's one joined item:
\ the group is an OPTIONAL's, or has no FILTER and is a walk's steps or,
\ where the query groups and may group per branch, its WHERE or a union,
\ GRAPH or path member in the WHERE or in nested groups the WHERE joins.
\ There the fold joins the union's table empty, and each step that reads
\ the relation whole, not branch by branch, writes it first; one that
\ reads only the branches leaves it empty and unread. Elsewhere its fold
\ builds its branches again, to write its table or to join by arms.
\ STORAGE CLASS. CALLER-OWNED: everything lives in the syntax's arena, a
\ step's scratch in its work arena, an unkept branch, an EXISTS's
\ records and a nested group's in blocks of the syntax's arena later
\ regions reuse: a nested group's frame ends once its parent has copied
\ its columns out.

require src/lib/sparql/parse.f
require src/lib/sparql/store.f
require src/lib/json/write.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/statement.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-fold.f
require src/lib/sparql/emit-aggregate.f
require src/lib/sparql/emit-branch-aggregate.f

package SPARQL
private

\ The query's LIMIT and OFFSET.
: SLICE-SQL ( ^plan n ^rel -- )
   {: plan query:n v:^ :}
   plan TREE {: state :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K {: kind:n :}
      kind N-LIMIT = kind N-OFFSET = or if
         kind N-LIMIT = if v s"  LIMIT " +SQL else v s"  OFFSET " +SQL then
         plan v state m NODE-VALUE@ +NUMBER-ARG
         v s" ::bigint" +SQL
      then state list NODE-B@
   repeat drop ;

\ SELECT's expressions in order, so a later one reads an earlier one's
\ variable.
: EXTEND ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW {: filters:^ :}
   state query NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      list plan TOP-LEVEL LEVEL-CELL !
      state e NODE-K N-ALIAS = if
         plan NULL-PTR r e filters +ALIAS
      then
      state list NODE-B@
   repeat drop ;

\ ORDER BY's keys over the scope; empty without ORDER BY.
: ORDER-KEYS ( ^plan n ^relation -- ^rel )
   {: plan query:n r:^ :}
   plan r plan TREE query NODE-D@ CONDITION-KEYS ;

\ SELECT's projected variable nodes.
: NAMES ( ^plan n -- ^VEC:vector<n> )
   {: plan query:n :}
   plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW {: names:^ :}
   state query QUERY-NAMES begin dup 0<> while
      {: list:n :} state list NODE-A@ names VEC:PUSH !
      state list NODE-B@
   repeat drop names ;

\ The document before its first binding.
: HEAD-JSON ( ^plan ^VEC:vector<n> -- str )
   {: plan names:^ :}
   plan plan WRITER
   JSON:WRITE-OBJECT-START s" head" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START s" vars" JSON:WRITE-KEY JSON:WRITE-ARRAY-START
   names VEC:COUNT 0 ?do
      i 0<> if JSON:WRITE-COMMA then
      plan TREE names i VEC:AT @ TEXT$ JSON:WRITE-STRING
   loop
   JSON:WRITE-ARRAY-END JSON:WRITE-OBJECT-END JSON:WRITE-COMMA
   s" results" JSON:WRITE-KEY JSON:WRITE-OBJECT-START
   s" bindings" JSON:WRITE-KEY JSON:WRITE-ARRAY-START WRITER$ ;

\ Whether a projected variable is maybe bound.
: MAYBE? ( ^plan ^VEC:vector<binding> ^VEC:vector<n> -- bool )
   {: plan bs:^ names:^ :}
   names VEC:COUNT 0 ?do
      bs plan names i VEC:AT @ VAR FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-ALWAYS @ 0= if true unloop exit then
      then
   loop false ;

\ PostgreSQL passes a function 100 arguments at most.
50 constant OBJECT-PAIRS

\ Appends what separates an object's next pair from the n before it.
: +NEXT-PAIR ( ^rel n -- )
   {: v:^ n:n :}
   n 0= if exit then
   n OBJECT-PAIRS mod 0= if v s" )||jsonb_build_object(" +SQL exit then
   v s" ," +SQL ;

\ A binding object of the projected variables bound in the relation; an
\ unbound one's NULL member is stripped.
: +OBJECT ( ^plan ^relation ^VEC:vector<n> ^rel -- )
   {: plan r:^ names:^ v:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs names MAYBE? {: maybe:bool :}
   maybe if v s" jsonb_strip_nulls(" +SQL else v s" (" +SQL then
   v s" jsonb_build_object(" +SQL
   0 names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      bs plan node VAR FIND-VAR {: k:n :}
      k -1 > if
         dup v swap +NEXT-PAIR 1+
         plan v plan TREE node TEXT$ +TEXT-ARG v s" ," +SQL
         plan v bs k VEC:AT +TERM
      then
   loop drop v s" ))::text" +SQL ;

\ The projected columns, native where native, made distinct by GROUP BY; with
\ ORDER BY's keys each keeps its first place, column i, answered, else empty.
: DISTINCT-SQL ( ^plan ^relation ^VEC:vector<n> ^rel -- ^relation ^rel )
   {: plan r:^ names:^ keys:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan NEW-RELATION {: d:^ :}
   d RELATION-BINDINGS @ {: ds:^ :}
   plan NEXT-ALIAS {: alias:str :}
   plan NEW-SQL {: inner:^ :} plan NEW-SQL {: cols:^ :}
   names VEC:COUNT 0 ?do
      bs plan names i VEC:AT @ VAR FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         b BINDING-VAR @ {: var:n :}
         inner s" ," +SEP plan inner b b BINDING-SHAPE @ +COLUMN
         cols s" ," +SEP cols s" p" var +NAME-OF
         b ds COPY-BINDING
         plan alias var COLUMN-OF ds LAST SET-SQL
      then
   loop
   d RELATION-FROM @ {: from:^ :}
   from s" (SELECT " +TEXT from cols +REL
   keys EMPTY? 0= if
      cols EMPTY? 0= if from s" ," +TEXT then
      from s" min(p.i) AS i" +TEXT
      inner s" ," +SEP inner s"  row_number() OVER (ORDER BY " +SQL
      inner keys +REL inner s" ) AS i" +SQL
   then
   from s"  FROM (SELECT" +TEXT from inner +REL
   plan from r +FROM-WHERE from s" ) AS p" +TEXT
   cols EMPTY? 0= if
      from s"  GROUP BY " +TEXT from cols +REL
   else from s"  HAVING count(*)>0" +TEXT then
   from s" ) AS " +TEXT from alias +TEXT
   plan NEW-SQL {: c:^ :}
   keys EMPTY? 0= if c alias +SQL c s" .i" +SQL then d c ;

\ Appends ` x AS vK` for each projected variable r binds, K the variable
\ of its name in frame into, and answers them as columns.
: +PROJECTED ( ^plan ^relation ^VEC:vector<n> n ^rel
      -- ^VEC:vector<binding> )
   {: plan r:^ names:^ into:n v:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   names VEC:COUNT 0 ?do
      names i VEC:AT @ {: node:n :}
      bs plan node VAR FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT cols COPY-BINDING cols LAST {: c:^ :}
         plan node into VAR-IN c BINDING-VAR !
         cols VEC:COUNT 1 > if v s" ," +SQL then
         plan v c c BINDING-SHAPE @ +COLUMN
      then
   loop cols ;

\ Appends ` x AS vK` for each binding of r the items read that cols
\ lacks, and adds it to cols: the items join after the slice.
: +CARRIED-COLUMNS ( ^plan ^relation ^VEC:vector<^item>
      ^VEC:vector<binding> ^rel -- )
   {: plan r:^ late:^ cols:^ v:^ :}
   late LEN 0= if exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NEW-MARKS
   plan late +AFTER-SLICE-READS
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :} b BINDING-VAR @ {: var:n :}
      plan var LIVE? cols var FIND-VAR 0< and if
         b cols COPY-BINDING cols LAST {: c:^ :}
         cols VEC:COUNT 1 > if v s" ," +SQL then
         plan v c c BINDING-SHAPE @ +COLUMN
      then
   loop work mark ARENA:CUT ;

\ The solutions of r the query projects, as a derived table of the
\ projected variables in frame into, native where native: grouped,
\ extended, made distinct, ordered and sliced. With ORDER BY its column i
\ is a solution's place, DISTINCT's rank or row_number over the keys.
\ Its columns carry what the items, which join after the slice, read.
: SELECTED ( ^plan n ^relation n ^VEC:vector<^item>
      -- ^rel ^VEC:vector<binding> bool )
   {: plan query:n r:^ into:n late:^ :}
   plan query NAMES {: names:^ :}
   plan query r GROUPS {: s:^ :}
   plan query s EXTEND
   plan query s ORDER-KEYS {: keys:^ :}
   plan NEW-SQL {: w:^ :}
   plan TREE query NODE-FLAGS@ F-DISTINCT and 0<> if
      plan s names keys DISTINCT-SQL dup
   else
      keys EMPTY? 0= if
         w s" row_number() OVER (ORDER BY " +SQL
         w keys +REL w s" )" +SQL
      then s w keys
   then {: d:^ rank:^ order:^ :}
   plan NEW-SQL {: v:^ :}
   v s" (SELECT" +SQL
   plan d names into v +PROJECTED {: cols:^ :}
   plan d late cols v +CARRIED-COLUMNS
   rank EMPTY? 0= if
      cols VEC:COUNT 0<> if v s" ," +SQL then
      v s"  " +SQL v rank +REL v s"  AS i" +SQL
   then
   plan v d +FROM-WHERE
   order EMPTY? 0= if v s"  ORDER BY " +SQL v order +REL then
   plan query v SLICE-SQL
   v s" )" +SQL
   v cols rank EMPTY? 0= ;

\ A statement whose document, its head (parameter k) and `]}}`, passes the
\ byte limit whatever it holds.
: OVERSIZE ( ^rel n n -- )
   {: v:^ k:n bytes:n :}
   v s" SELECT sparql.within(octet_length(" +SQL v k +PARAMETER
   v s" )+3," +SQL v bytes +INT v s" )::text" +SQL ;

\ The document is the head, the bindings joined by commas and `]}}`; each
\ binding passes its running byte total, in the bindings' order, through
\ sparql.within.
: SELECT-SQL ( ^plan n ^relation -- ^rel )
   {: plan query:n r:^ :}
   plan query NAMES {: names:^ :}
   plan names HEAD-JSON {: head:str :}
   plan head STRING-PARAMETER {: ha:n :}
   head STR:LEN 3 + {: fixed:n :}
   plan PLAN-STORE @ STORE-LIMIT @ {: bytes:n :}
   plan NEW-SQL {: v:^ :}
   fixed bytes > if v ha bytes OVERSIZE v exit then
   plan PLAN-AFTER-SLICE @ {: late:^ :}
   plan query r plan PLAN-FRAME @ late SELECTED
      {: t:^ cols:^ ranked:bool :}
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan from where plan t cols from +TABLE RELATION-OF {: p:^ :}
   late VEC:COUNT 0 ?do plan late i VEC:AT @ p OPTIONAL-STEP loop
   v s" SELECT " +SQL v ha +PARAMETER
   v s" ||coalesce(string_agg(r.b,',' ORDER BY r.n),'')||']}}'" +SQL
   v s"  FROM (SELECT q.b,sparql.within(" +SQL v fixed 1- +INT
   v s" +sum(octet_length(q.b)+1) OVER (" +SQL
   ranked if v s" ORDER BY q.i " +SQL then
   v s" ROWS UNBOUNDED PRECEDING)," +SQL
   v bytes +INT v s" ) AS n FROM (SELECT " +SQL
   plan p names v +OBJECT v s"  AS b" +SQL
   ranked if v s" ,i" +SQL then
   plan v p +FROM-WHERE v s" ) AS q) AS r" +TEXT v ;

: ASK-SQL ( ^plan n ^relation -- ^rel )
   {: plan query:n r:^ :}
   plan query r GROUPS {: s:^ :}
   plan NEW-SQL {: v:^ :}
   v s" SELECT a.d FROM (SELECT " +SQL
   plan v s\" {\"head\":{},\"boolean\":" +TEXT-ARG
   v s" ||CASE WHEN EXISTS(SELECT" +SQL
   plan v s +FROM-WHERE
   plan query v SLICE-SQL
   v s" ) THEN 'true}' ELSE 'false}' END AS d) AS a" +SQL
   v s"  WHERE sparql.within(octet_length(a.d)," +SQL
   v plan PLAN-STORE @ STORE-LIMIT @ +INT
   v s" ) IS NOT NULL" +SQL v ;

\ The query's group with its FILTERs. A statically empty group answers no
\ solution: its WHERE is false.
: SOLUTIONS ( ^plan n -- ^relation )
   {: plan query:n :}
   plan TREE {: state :}
   plan state query NODE-B@ NULL-PTR CLOSED {: r:^ :}
   r RELATION-EMPTY @ if
      plan r RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
   then r ;

\ { SELECT ... }: its projection, a derived table, joins the group. It reads
\ no outer aggregate, and its variables are a frame of their own.
: SELECT-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ query:n :}
   plan PLAN-FRAME @ {: outer:n :}
   plan PLAN-SCOPE @ {: scope:^ :}
   plan PLAN-OUT @ {: out:^ :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   plan AL 0 [type] aggregate VEC:NEW plan PLAN-AGGREGATES !
   1 plan PLAN-SERIAL +! plan PLAN-SERIAL @ plan PLAN-FRAME !
   plan EDGE-SELECT query NULL-PTR NULL-PTR PUSH-LEVEL
   plan query plan query SOLUTIONS outer NULL-PTR SELECTED drop
      {: t:^ cols:^ :}
   plan POP-LEVEL
   outer plan PLAN-FRAME ! scope plan PLAN-SCOPE !
   out plan PLAN-OUT ! as plan PLAN-AGGREGATES !
   plan items plan t cols SUBSTITUTED cols false CHILD-ITEM ;

\ The statement: the plan's CTEs, then the query's text.
: STATEMENT ( ^plan -- ^rel )
   {: plan :}
   plan TREE {: state :}
   state SYNTAX-ROOT @ {: query:n :}
   state query NODE-K {: kind:n :}
   plan EDGE-SELECT query NULL-PTR NULL-PTR PUSH-LEVEL
   plan query SOLUTIONS {: r:^ :}
   kind N-SELECT = if plan query r SELECT-SQL
   else plan query r ASK-SQL then {: t:^ :}
   plan POP-LEVEL
   plan PLAN-CTES @ CTES-FIRST @ t REL-WITH ! t ;

\ The values one solution builds hold at most so many times the store's
\ byte limit, shared among the query's value-building calls.
16 constant BUILT-LIMITS

: BUILDING-CALLS ( ^syntax -- n )
   {: state :}
   0 state SYNTAX-NODES @ SEG-COUNT 1 ?do
      state i BUILDS? if 1+ then
   loop ;

\ Each building call's share of the byte limit: the limit for up to
\ BUILT-LIMITS calls, else that many limits over the calls, rounded
\ down without overflowing a cell.
: CALL-SHARE ( n n -- n )
   {: bytes:n calls:n :}
   calls BUILT-LIMITS <= if bytes exit then
   bytes calls / BUILT-LIMITS *
   bytes calls mod BUILT-LIMITS * calls / + ;

\ Appends the query's statement, counted first so the arena holds no copy; the
\ quotation gets each parameter's type and its text, valid until it returns.
: EMIT ( ^syntax ^store ^VEC:vector<u8> [ str n -- ] -- )
   {: state store:^ sql:^ params :}
   state SYNTAX-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al [type] plan ALLOC:NEW {: plan:^ :}
   al state SYNTAX-NODES @ SEG-COUNT 4 * ALLOC:BYTES drop
      plan PLAN-NUMBERS !
   state plan PLAN-SYNTAX ! store plan PLAN-STORE ! al plan PLAN-AL !
   store STORE-LIMIT @ state BUILDING-CALLS CALL-SHARE
      plan PLAN-SHARE !
   al NEW-CTES plan PLAN-CTES ! al NEW-TEXTS plan PLAN-TEXTS !
   plan TEXTS plan PLAN-STATEMENT ! plan TEXTS plan PLAN-LEAVES !
   plan NEW-SQL plan PLAN-EMPTY !
   al [type] binding ALLOC:NEW plan PLAN-COLUMN !
   state SYNTAX-ARENA @ NEW-WRITER plan PLAN-WRITER !
   al [type] n SEG-NEW plan PLAN-ARGUMENTS !
   al [type] argument SEG-NEW plan PLAN-TEXTED !
   al 0 [type] name VEC:NEW plan PLAN-VARIABLES !
   al state NEW-HEADS plan PLAN-HEADS !
   NULL-PTR plan PLAN-OUTER ! NULL-PTR plan PLAN-REGION !
   al 0 [type] aggregate VEC:NEW plan PLAN-AGGREGATES !
   al 0 [type] u8 VEC:NEW plan PLAN-KEY-NAME !
   plan PLAN-STRINGS {: strings:^ :}
   strings state SYNTAX-ARENA @ INTERNS-INIT
   al 0 [type] node-set VEC:NEW plan PLAN-SETS !
   al 0 [type] node-test VEC:NEW plan PLAN-TESTS !
   al 0 [type] ^walk VEC:NEW plan PLAN-WALKS !
   al 0 [type] ^item VEC:NEW plan PLAN-AFTER-SLICE !
   al 0 [type] merged VEC:NEW plan PLAN-MERGES !
   al 0 [type] bool VEC:NEW plan PLAN-BOUND !
   INDEXES plan PLAN-FRESH !
   al NEW-CURSORS plan PLAN-CURSORS !
   al 0 [type] level VEC:NEW plan PLAN-LEVELS !
   NULL-PTR plan PLAN-COLLECTED !
   plan STATEMENT {: r:^ :}
   al NULL-PTR NEW-SINK {: count:^ :}
   count r WRITE-REL
   sql  sql VEC:COUNT count SINK-COUNT @ +  VEC:RESERVE
   al sql NEW-SINK r WRITE-REL
   plan PLAN-ARGUMENTS @ {: args:^ :}
   args SEG-COUNT 0 ?do
      plan i 1+ PARAMETER-NODE {: node:n :}
      node 0<> if plan node TERM-JSON JSONB-OID
      else plan i 1+ PARAMETER-TEXT TEXT-OID then
      params execute
   loop ;

: INSTALL-EMIT ( -- )
   ['] GROUP is GROUP-SQL ['] SELECT-ITEM is SUBQUERY-ITEM ;

INSTALL-EMIT

\ Emits a fork of the query on the store, read with the scratch cut back
\ to its mark before the emit.
: COMPILE-FORK ( ^syntax str ^VEC:vector<u8> [ str n -- ] n -- )
   {: state:^ store:str sql:^ params scratch:n :}
   state SYNTAX-WORK @ {: work:^ :}
   state SYNTAX-FORK {: fork:^ :}
   store state SYNTAX-ARENA @ work READ-IN {: st:^ :}
   work scratch ARENA:CUT
   fork st sql params EMIT ;

\ Compiles in frames of the query's arena and of its scratch, both cut on
\ return, so the parse's bytes and position stay as they were.
: COMPILE-IN ( ^syntax str ^VEC:vector<u8> [ str n -- ] -- )
   {: state:^ store:str sql:^ params :}
   state SYNTAX-ARENA @ {: arena:^ :}
   state SYNTAX-WORK @ {: work:^ :}
   arena ARENA:MARK {: at:n :}
   work ARENA:MARK {: scratch:n :}
   [: state store sql params scratch COMPILE-FORK ;]
   [: work scratch ARENA:CUT  arena at ARENA:CUT ;] finally ;

;package
