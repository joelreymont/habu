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
require src/lib/fmt.f
require src/lib/map.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/vector.f
require src/lib/sparql/iri.f
require src/lib/map-core.f
require src/lib/sparql/pattern.f
require src/lib/sparql/expression.f
require src/lib/sparql/validate.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sparql/lex.f
require src/lib/siphash.f
require src/lib/hashmap.f
require src/lib/sparql/terms.f
require src/lib/sort.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-binding.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-prune.f
require src/lib/sparql/emit-triple.f
require src/lib/sparql/emit-narrow.f
require src/lib/sparql/emit-table.f
require src/lib/sparql/emit-union.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/emit-item.f
require src/lib/sparql/emit-reads.f
require src/lib/sparql/emit-arms.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-walk.f
require src/lib/sparql/emit-fold.f

package SPARQL
private

\ A union's leaves, the columns they are presented as, each one's GROUP BY
\ text and roots (NULL-PTR without GROUP BY), and 1 per leaf ALIKE took.
STRUCTURE keyed DERIVE addr
   FIELD leaves ^VEC:vector<leaf>
   FIELD cols ^VEC:vector<binding>
   FIELD keys ^VEC:vector<^rel>
   FIELD roots ^VEC:vector<n>  \ leaf-major, each key's KEY-ROOT
   FIELD done ^VEC:vector<u8>
;STRUCTURE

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

\ Appends `ROW(...)` of the anchors of the relation's named variables: a
\ blank node or a path's middle variable is no part of a solution.
: +ROW ( ^plan ^rel ^relation -- )
   {: plan v:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan PLAN-VARIABLES @ {: vars:^ :}
   v s" ROW(" +SQL
   false bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      vars b BINDING-VAR @ VEC:AT NAME-KEY @ 0 > if
         if v s" ," +SQL then v b +BINDING true
      then
   loop drop v s" )" +SQL ;

\ Appends COUNT's operand: `*`, the named variables' row for DISTINCT *, a
\ bound variable's anchor, native when native, else the expression's term.
: +COUNTED ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ {: flags:n :}
   flags F-STAR and 0<> if
      flags F-DISTINCT and 0= if v s" *" +SQL exit then
      plan v r +ROW exit
   then
   state state call NODE-A@ NODE-A@ {: e:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   state e NODE-K N-VAR = if
      bs plan e VAR FIND-VAR {: k:n :}
      k -1 > if v bs k VEC:AT +BINDING exit then
   then v plan r e EXPRESSION-SQL +REL ;

\ Appends GROUP_CONCAT's SEPARATOR, the literal node, or zero for its
\ default, a space.
: +SEPARATOR ( ^plan ^rel n -- )
   {: plan v:^ sep:n :}
   sep 0= if plan v s"  " +TEXT-ARG exit then
   plan v plan TREE sep TEXT$ +TEXT-ARG ;

\ The binding in r of the call's operand, a variable r binds.
: OPERAND-BINDING ( ^plan ^relation n -- ^binding )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs bs plan state state call NODE-A@ NODE-A@ VAR FIND-VAR VEC:AT ;

\ Appends the value of the call's operand in r.
: +OPERAND ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   v plan r call OPERAND-BINDING +BINDING ;

\ The shape the call reads natively over r, else -1: SUM, AVG, MIN or
\ MAX without DISTINCT of a variable r binds always to a column of a
\ NUMBERS? shape, or MIN or MAX of a STRINGS? one.
: NATIVE-SHAPE ( ^plan ^relation n -- n )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> if -1 exit then
   state call s" SUM AVG MIN MAX" CALL-IN? 0= if -1 exit then
   plan r state state call NODE-A@ NODE-A@ BOUND? 0= if -1 exit then
   plan r call OPERAND-BINDING BINDING-SHAPE @ {: k:n :}
   k 0< if -1 exit then
   plan k NUMBERS? if k exit then
   state call s" MIN MAX" CALL-IN? plan k STRINGS? and if k exit then
   -1 ;

\ SUM over column c: its datatype decimal where a value has a fractional
\ digit, else integer, and 0 for none.
: SUM-SQL ( ^plan ^rel -- ^rel )
   {: plan c:^ :}
   plan NEW-SQL {: v:^ :}
   v s" sparql.number(coalesce(" +SQL v s" sum" c +APPLY
   v s" ,0),CASE WHEN max(" +SQL v s" min_scale" c +APPLY
   v s" )>0 THEN 'decimal' ELSE 'integer' END)" +SQL v ;

\ AVG over column c as sparql.avg answers it: the sum's canonical
\ value over the count, unbound where the sum's text is past the 16,383
\ bytes sparql.numeric reads, an integer 0 for no value.
: AVG-SQL ( ^plan ^rel -- ^rel )
   {: plan c:^ :}
   plan NEW-SQL {: cnt:^ :} cnt s" count" c +APPLY
   plan NEW-SQL {: total:^ :} total s" sum" c +APPLY
   plan NEW-SQL {: v:^ :}
   v s" sparql.number(CASE WHEN " +SQL v cnt +SPLICE
   v s" =0 THEN 0 WHEN octet_length(" +SQL
   v s" sparql.format_decimal" total +APPLY
   v s" )<=16383 THEN " +SQL v s" trim_scale" total +APPLY
   v s" /" +SQL v cnt +SPLICE v s"  END,CASE WHEN " +SQL v cnt +SPLICE
   v s" =0 THEN 'integer' ELSE 'decimal' END)" +SQL v ;

\ The call's min or max of column c of shape k, text by code point.
: EXTREME-SQL ( ^plan n n ^rel -- ^rel )
   {: plan call:n k:n c:^ :}
   plan NEW-SQL {: v:^ :}
   plan TREE call s" MIN" CALL-IS? {: least:bool :}
   least if v s" min(" +SQL else v s" max(" +SQL then
   v c +SPLICE
   plan k STRINGS? if v s\"  COLLATE \"C\"" +SQL then
   v s" )" +SQL v ;

\ The call over column c of shape k, as NATIVE-SHAPE found it.
: NATIVE-SQL ( ^plan n n ^rel -- ^rel )
   {: plan call:n k:n c:^ :}
   plan TREE {: state :}
   state call s" SUM" CALL-IS? if plan c SUM-SQL exit then
   state call s" AVG" CALL-IS? if plan c AVG-SQL exit then
   plan call k c EXTREME-SQL {: e:^ :}
   plan NEW-SQL {: v:^ :}
   v plan k SHAPE@ SHAPE-OUT @ e +APPLY v ;

\ Whether m is an ORDER BY condition whose expression seen does not
\ hold; that expression joins seen.
: NEW-KEY? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ m:n :}
   plan TREE {: state :}
   state m NODE-K N-ORDER <> if false exit then
   plan seen state m NODE-A@ SEEN? 0= ;

\ Appends ORDER BY condition m's key over r.
: +ORDER-TERM ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ m:n :}
   v s" sparql.order(" +SQL
   v plan r plan TREE m NODE-A@ EXPRESSION-SQL +REL v s" )" +SQL ;

\ Appends ` DESC` where ORDER BY condition m is descending.
: +DESC ( ^syntax ^rel n -- )
   {: state v:^ m:n :}
   state m NODE-FLAGS@ F-DESC and 0<> if v s"  DESC" +SQL then ;

\ List n's ORDER BY keys over r, `,`-joined. An expression an earlier key
\ sorts by adds none: rows that tie on that key hold one value for it.
: CONDITION-KEYS ( ^plan ^relation n -- ^rel )
   {: plan r:^ list:n :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         v s" ," +SEP plan v r m +ORDER-TERM state v m +DESC
      then state each NODE-B@
   repeat drop v ;

\ Appends prefix and node k, the name of a column of CONCAT-ROWS.
: +NODE-COLUMN ( ^rel str n -- )
   {: v:^ prefix:str k:n :} v prefix +SQL v k +INT ;

\ List n's ORDER BY keys as CONDITION-KEYS writes them, each read from
\ CONCAT-ROWS's column `oK` of condition node K.
: ORDER-COLUMNS ( ^plan n -- ^rel )
   {: plan list:n :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         v s" ," +SEP v s" o" m +NODE-COLUMN state v m +DESC
      then state each NODE-B@
   repeat drop v ;

\ The aggregate of a call neither COUNT, GROUP_CONCAT nor native, up to
\ `(`: its runtime aggregate, or any_value for SAMPLE.
: FOLD$ ( ^syntax n -- str )
   {: state call:n :}
   state call s" SUM" CALL-IS? if s" sparql.sum(" exit then
   state call s" AVG" CALL-IS? if s" sparql.avg(" exit then
   state call s" MIN" CALL-IS? if s" sparql.min(" exit then
   state call s" MAX" CALL-IS? if s" sparql.max(" exit then
   s" any_value(" ;

\ Whether the call is a GROUP_CONCAT DISTINCT.
: FIRSTS? ( ^syntax n -- bool )
   {: state call:n :}
   state call NODE-FLAGS@ F-DISTINCT and 0<>
   state call s" GROUP_CONCAT" CALL-IS? and ;

\ Appends the call's operand term over r, DISTINCT sparql.normalize of
\ it for DISTINCT.
: +FOLD-OPERAND ( ^plan ^rel ^relation n -- )
   {: plan v:^ r:^ call:n :}
   plan TREE {: state :}
   state call NODE-FLAGS@ F-DISTINCT and 0<> {: unique:bool :}
   unique if v s" DISTINCT sparql.normalize(" +SQL then
   v plan r state state call NODE-A@ NODE-A@ EXPRESSION-SQL +REL
   unique if v s" )" +SQL then ;

\ Ends GROUP_CONCAT's arguments: its ORDER BY where it has one, `)`,
\ and for FIRSTS? the filter on its column `fK` of call node K.
: +CONCAT-END ( ^plan ^rel n -- )
   {: plan v:^ call:n :}
   plan TREE {: state :}
   state call NODE-C@ {: conditions:n :}
   conditions 0<> if
      v s"  ORDER BY " +SQL v plan conditions ORDER-COLUMNS +REL
   then v s" )" +SQL
   state call FIRSTS? 0= if exit then
   v s"  FILTER (WHERE " +SQL v s" f" call +NODE-COLUMN
   v s" =1)" +SQL ;

\ Appends GROUP_CONCAT's separator and the plan's share of the byte limit.
: +CONCAT-ARGS ( ^plan ^rel n -- )
   {: plan v:^ sep:n :}
   v s" ," +SQL plan v sep +SEPARATOR
   v s" ," +SQL v plan PLAN-SHARE @ +INT ;

\ GROUP_CONCAT over CONCAT-ROWS's columns. sparql.concat_bound is
\ written first: an aggregate that sorts its own input is fed in
\ statement order.
: CONCAT-SQL ( ^plan n -- ^rel )
   {: plan call:n :}
   plan TREE call NODE-B@ {: sep:n :}
   plan NEW-SQL {: v:^ :}
   v s" CASE WHEN sparql.concat_bound(" +SQL
   v s" c" call +NODE-COLUMN
   plan v sep +CONCAT-ARGS plan v call +CONCAT-END
   v s"  THEN sparql.term(coalesce(string_agg(" +SQL
   v s" c" call +NODE-COLUMN v s" ->>'value'," +SQL
   plan v sep +SEPARATOR plan v call +CONCAT-END
   v s" ,'')) END" +SQL v ;

\ The call's aggregate over r.
: FOLD-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   state call s" GROUP_CONCAT" CALL-IS? if plan call CONCAT-SQL exit then
   plan NEW-SQL {: v:^ :}
   v state call FOLD$ +SQL plan v r call +FOLD-OPERAND v s" )" +SQL v ;

\ The aggregate call over the relation: COUNT is count, a NATIVE-SHAPE
\ one native; any other goes through FOLD-SQL.
: CALL-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ call:n :}
   plan TREE {: state :}
   plan r call NATIVE-SHAPE {: k:n :}
   state call s" COUNT" CALL-IS? k -1 > or 0= if
      plan r call FOLD-SQL exit
   then
   plan NEW-SQL {: v:^ :}
   k -1 > if
      plan v r call +OPERAND plan call k v NATIVE-SQL exit
   then
   v s" sparql.number(count(" +SQL
   state call NODE-FLAGS@ F-DISTINCT and 0<> if v s" DISTINCT " +SQL then
   plan v r call +COUNTED v s" ),'integer')" +SQL v ;

\ Whether every group of r's solutions binds the aggregate call.
: BOUND-CALL? ( ^plan n ^relation n -- bool )
   {: plan query:n r:^ call:n :}
   plan TREE {: state :}
   state call s" COUNT" CALL-IS? if true exit then
   state call s" SUM" CALL-IS? plan r call NATIVE-SHAPE -1 > and if
      true exit
   then
   state query GROUP-BY-NODE 0= if false exit then
   state call s" MIN MAX SAMPLE" CALL-IN? 0= if false exit then
   plan r state state call NODE-A@ NODE-A@ BOUND? ;

\ The call of hash h over the relation, a new aggregate of the plan.
: +AGGREGATE ( ^plan n ^relation n n -- )
   {: plan query:n r:^ call:n h:n :}
   plan r call CALL-SQL {: sql:^ :}
   plan PLAN-AGGREGATES @ VEC:PUSH {: a:^ :}
   call a AGGREGATE-NODE ! h a AGGREGATE-DIGEST ! sql a AGGREGATE-SQL !
   plan query r call BOUND-CALL? a AGGREGATE-ALWAYS !
   plan r call NATIVE-SHAPE a AGGREGATE-NATIVE ! ;

\ The query's aggregates over the relation, into the plan, one for calls
\ that are one.
: AGGREGATES ( ^plan n ^relation -- )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   plan AL 0 [type] aggregate VEC:NEW {: as:^ :}
   as state calls LIST-LENGTH VEC:RESERVE  as plan PLAN-AGGREGATES !
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan call EXPRESSION-HASH {: h:n :}
      plan call h HASHED-AGGREGATE 0< if plan query r call h +AGGREGATE then
      state list NODE-B@
   repeat drop ;

\ Adds the test of each expression of the list over the scope to v.
: CONDITIONS ( ^plan n ^relation ^clause -- )
   {: plan list:n r:^ v:^ :}
   plan TREE {: state :}
   list begin dup 0<> while
      {: each:n :}
      plan r RELATION-BINDINGS @ state each NODE-A@ v +TEST
      state each NODE-B@
   repeat drop ;

\ Adds HAVING's conditions over the scope to v.
: HAVING-SQL ( ^plan n ^relation ^clause -- )
   {: plan query:n r:^ v:^ :}
   plan TREE {: state :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K N-HAVING = if plan state m NODE-A@ r v CONDITIONS then
      state list NODE-B@
   repeat drop ;

\ The node of GROUP BY key e's term: an alias's expression, else e when
\ e is no variable and seen does not hold it, else 0.
: KEY-NODE ( ^plan ^VEC:vector<hashed> n -- n )
   {: plan seen:^ e:n :}
   plan TREE {: state :}
   state e NODE-K N-ALIAS = if state e NODE-A@ exit then
   state e NODE-K N-VAR = if 0 exit then
   plan seen e SEEN? if 0 else e then ;

\ Key expression x's term over r: where concat, its column `kK` of
\ node K in CONCAT-ROWS.
: KEY-TERM ( ^plan ^relation n bool -- ^rel )
   {: plan r:^ x:n concat:bool :}
   concat 0= if plan r x EXPRESSION-SQL exit then
   plan NEW-SQL {: v:^ :} v s" k" x +NODE-COLUMN v ;

\ GROUP BY key e: a bound variable binds its anchor in g, `(e AS ?v)` ?v
\ to e's term; another expression's term goes to keys unless seen has it.
: GROUP-KEY ( ^plan ^relation ^relation ^VEC:vector<hashed> n ^rel
      bool -- )
   {: plan r:^ g:^ seen:^ e:n keys:^ concat:bool :}
   plan TREE {: state :}
   g RELATION-BINDINGS @ {: gs:^ :}
   plan seen e KEY-NODE {: x:n :}
   state e NODE-K N-ALIAS = if
      plan state e NODE-B@ VAR {: var:n :}
      gs var GENERIC plan r x concat KEY-TERM s" " BIND
      plan r x SURE? gs LAST BINDING-ALWAYS ! exit
   then
   state e NODE-K N-VAR <> if
      x 0= if exit then
      keys s" ," +SEP keys plan r x concat KEY-TERM +REL exit
   then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs plan e VAR FIND-VAR {: k:n :}
   k 0< gs plan e VAR FIND-VAR -1 > or if exit then
   bs k VEC:AT gs COPY-BINDING gs LAST UNKEYED ;

: GROUP-KEYS ( ^plan n ^relation ^relation ^rel bool -- )
   {: plan exprs:n r:^ g:^ keys:^ concat:bool :}
   plan TREE {: state :}
   plan exprs NEW-SEEN {: seen:^ :}
   exprs begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      plan r g seen e keys concat GROUP-KEY
      state list NODE-B@
   repeat drop ;

\ Points g's bindings and the plan's aggregates at their columns under
\ the alias.
: RENAME ( ^plan str ^relation -- )
   {: plan alias:str g:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      gs i VEC:AT {: b:^ :}
      plan alias b BINDING-VAR @ COLUMN-OF b SET-SQL
   loop
   plan alias RENAME-AGGREGATES ;

\ Appends `SELECT` g's columns and the aggregates `FROM` r, grouped by
\ keys and kept by having.
: +GROUPED-SELECT ( ^plan ^rel ^relation ^relation
      ^rel ^clause -- )
   {: plan out:^ r:^ g:^ keys:^ having:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   out s" SELECT" +SQL
   gs VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      gs i VEC:AT {: b:^ :} plan out b b BINDING-SHAPE @ +COLUMN
   loop
   plan out gs VEC:COUNT 0<> +AGGREGATE-COLUMNS
   plan out r +FROM-WHERE
   keys EMPTY? 0= if out s"  GROUP BY " +TEXT out keys +REL then
   having CLAUSE-EMPTY? if exit then
   out s"  HAVING " +TEXT plan out having +CLAUSE ;

\ Closes the derived table in from under a new alias, whose columns then
\ bind g's variables and hold the aggregates.
: CLOSE-GROUPS ( ^plan ^rel ^relation -- )
   {: plan from:^ g:^ :}
   plan NEXT-ALIAS {: alias:str :}
   from s" ) AS " +TEXT from alias +TEXT
   plan alias g RENAME ;

\ g's FROM item: the grouped SELECT of g's keys and the aggregates over r.
: GROUPS-FROM ( ^plan ^relation ^relation ^rel
      ^clause -- )
   {: plan r:^ g:^ keys:^ having:^ :}
   g RELATION-FROM @ {: from:^ :}
   from s" (" +TEXT plan from r g keys having +GROUPED-SELECT
   plan from g CLOSE-GROUPS ;

: +KEY-COLUMNS ( ^rel ^relation -- )
   {: keys:^ g:^ :}
   g RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      keys s" ," +SEP keys gs i VEC:AT +BINDING
   loop ;

\ Whether a call of the list is a GROUP_CONCAT.
: CONCATS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: call:n :}
      state call s" GROUP_CONCAT" CALL-IS? if true exit then
      state each NODE-B@
   repeat drop false ;

\ GROUP BY's keys over r: g's bindings, the other keys' terms to keys;
\ each term KEY-TERM's, concat where the query has a GROUP_CONCAT.
: KEYS-OF ( ^plan n ^relation ^relation ^rel -- )
   {: plan query:n r:^ g:^ keys:^ :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if exit then
   state state query QUERY-AGGREGATES CONCATS-IN? {: concat:bool :}
   plan state grouping NODE-A@ r g keys concat GROUP-KEYS ;

\ Appends `,` x `AS` the column of prefix and node k to terms, and `,`
\ that column to names.
: +DERIVED ( ^rel ^rel ^rel str n -- )
   {: terms:^ names:^ x:^ prefix:str k:n :}
   terms s" ," +SEP terms x +REL
   terms s"  AS " +SQL terms prefix k +NODE-COLUMN
   names s" ," +SEP names prefix k +NODE-COLUMN ;

\ Appends the term over r of each GROUP BY key KEY-TERM reads from a
\ column.
: +KEY-TERMS ( ^plan n ^relation ^rel ^rel -- )
   {: plan query:n r:^ terms:^ names:^ :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if exit then
   state grouping NODE-A@ {: exprs:n :}
   plan exprs NEW-SEEN {: seen:^ :}
   exprs begin dup 0<> while
      {: list:n :} plan seen state list NODE-A@ KEY-NODE {: x:n :}
      x 0<> if
         terms names plan r x EXPRESSION-SQL s" k" x +DERIVED
      then state list NODE-B@
   repeat drop ;

\ Appends list n's ORDER BY keys over r as ORDER-COLUMNS reads them.
: +ORDER-TERMS ( ^plan ^relation n ^rel ^rel -- )
   {: plan r:^ list:n terms:^ names:^ :}
   plan TREE {: state :}
   plan list NEW-SEEN {: seen:^ :}
   list begin dup 0<> while
      {: each:n :} state each NODE-A@ {: m:n :}
      plan seen m NEW-KEY? if
         plan NEW-SQL {: x:^ :} plan x r m +ORDER-TERM
         terms names x s" o" m +DERIVED
      then state each NODE-B@
   repeat drop ;

\ Appends GROUP_CONCAT's operand term over r, as its column `cK` of
\ call node K, and its ORDER BY keys.
: +CONCAT-TERM ( ^plan ^relation n ^rel ^rel -- )
   {: plan r:^ call:n terms:^ names:^ :}
   plan TREE {: state :}
   state state call NODE-A@ NODE-A@ {: e:n :}
   terms names plan r e EXPRESSION-SQL s" c" call +DERIVED
   plan r state call NODE-C@ terms names +ORDER-TERMS ;

\ Whether the call is a GROUP_CONCAT no call of seen is one with; it
\ joins seen.
: NEW-CONCAT? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ call:n :}
   plan seen call SEEN? 0=
   plan TREE call s" GROUP_CONCAT" CALL-IS? and ;

\ Appends the terms over r of the list's GROUP_CONCAT calls, one for
\ calls that are one, as AGGREGATES keeps them.
: +CONCAT-TERMS ( ^plan n ^relation ^rel ^rel -- )
   {: plan calls:n r:^ terms:^ names:^ :}
   plan TREE {: state :}
   plan calls NEW-SEEN {: seen:^ :}
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan seen call NEW-CONCAT? if
         plan r call terms names +CONCAT-TERM
      then state list NODE-B@
   repeat drop ;

\ Whether a call of the list is FIRSTS?.
: FIRSTS-IN? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: each:n :} state state each NODE-A@ FIRSTS? if true exit then
      state each NODE-B@
   repeat drop false ;

\ Appends a FIRSTS? call's column `fK` of call node K: 1 on the first
\ row of each group's value, in its ORDER BY's order, the group's keys
\ parts.
: +FIRST ( ^plan ^rel ^rel n -- )
   {: plan v:^ parts:^ call:n :}
   plan TREE call NODE-C@ {: conditions:n :}
   v s"  row_number() OVER (PARTITION BY " +SQL
   parts EMPTY? 0= if v parts +REL v s" ," +SQL then
   v s" sparql.normalize(" +SQL v s" c" call +NODE-COLUMN
   v s" )" +SQL
   conditions 0<> if
      v s"  ORDER BY " +SQL v plan conditions ORDER-COLUMNS +REL
   then v s" ) AS " +SQL v s" f" call +NODE-COLUMN ;

\ Appends `,` and the column of each FIRSTS? call of the query over s,
\ CONCAT-ROWS's, one for calls that are one, to v.
: +FIRST-COLUMNS ( ^plan n ^relation ^rel -- )
   {: plan query:n s:^ v:^ :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES {: calls:n :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: parts:^ :}
   plan query s g parts KEYS-OF parts g +KEY-COLUMNS
   plan calls NEW-SEEN {: seen:^ :}
   calls begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      plan seen call NEW-CONCAT? state call FIRSTS? and if
         v s" ," +SQL plan v parts call +FIRST
      then state list NODE-B@
   repeat drop ;

\ r's solutions beside cols, `,`-joined `x AS name` items, a derived
\ table. OFFSET 0 keeps PostgreSQL from copying the items into readers.
: DERIVED ( ^plan ^relation ^rel -- ^relation )
   {: plan r:^ cols:^ :}
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r +SELECT-LIST
   r RELATION-BINDINGS @ VEC:COUNT 0<> if t s" ," +SQL then
   t s"  " +SQL t cols +REL plan t r +FROM-WHERE
   t s"  OFFSET 0)" +TEXT
   plan NEW-SQL {: from:^ :}
   plan t r RELATION-BINDINGS @ from +TABLE {: bs:^ :}
   plan from plan NEW-CLAUSE bs RELATION-OF {: s:^ :}
   r RELATION-EMPTY @ s RELATION-EMPTY ! s ;

\ r's solutions with the columns KEY-TERM and CONCAT-SQL read, a derived
\ table, and above it the FIRSTS? calls' columns where the query has
\ one; r itself when no call is a GROUP_CONCAT.
: CONCAT-ROWS ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan TREE query QUERY-AGGREGATES {: calls:n :}
   plan TREE calls CONCATS-IN? 0= if r exit then
   plan NEW-SQL {: terms:^ :} plan NEW-SQL {: names:^ :}
   plan query r terms names +KEY-TERMS
   plan calls r terms names +CONCAT-TERMS
   plan r terms DERIVED {: s:^ :}
   plan TREE calls FIRSTS-IN? 0= if s exit then
   plan query s names +FIRST-COLUMNS
   plan s names DERIVED ;

\ g's FROM item over r, with HAVING. A GROUP BY that leaves no key still
\ answers no group for no solution.
: GROUPS-OF ( ^plan n ^relation ^relation ^rel -- )
   {: plan query:n r:^ g:^ keys:^ :}
   plan NEW-CLAUSE {: having:^ :}
   plan query g having HAVING-SQL
   keys g +KEY-COLUMNS
   plan TREE query GROUP-BY-NODE 0<> keys EMPTY? and if
      plan having plan TEXTS s" count(*)>0" TEXT-REL +CONDITION
   then
   plan r g keys having GROUPS-FROM ;

\ Appends COUNT's bare count of the call over u.
: +BARE-COUNT ( ^plan ^rel ^relation n -- )
   {: plan v:^ u:^ call:n :}
   v s" count(" +SQL plan v u call +COUNTED v s" )" +SQL ;

\ The aggregate call over u; when partial, COUNT's bare count and the
\ native min or max of a call native in shape k.
: PART-SQL ( ^plan ^relation n bool n -- ^rel )
   {: plan u:^ call:n partial:bool k:n :}
   plan NEW-SQL {: v:^ :}
   partial k -1 > and if
      plan v u call +OPERAND plan call k v EXTREME-SQL exit
   then
   partial plan TREE call s" COUNT" CALL-IS? and 0= if
      plan u call CALL-SQL exit
   then
   plan v u call +BARE-COUNT v ;

\ Points the plan's aggregates at their SQL over u.
: PARTS ( ^plan ^relation bool -- )
   {: plan u:^ partial:bool :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan u a AGGREGATE-NODE @ partial a AGGREGATE-NATIVE @ PART-SQL
      a AGGREGATE-SQL !
   loop ;

\ Branch b's binding of g's variable where b binds it native, else g.
: BRANCH-KEY ( ^relation ^binding -- ^binding )
   {: b:^ g:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs g BINDING-VAR @ FIND-VAR {: k:n :}
   k 0< if g exit then
   bs k VEC:AT {: n:^ :}
   n BINDING-SHAPE @ -1 > if n else g then ;

: +BRANCH-KEYS ( ^rel ^relation ^relation -- )
   {: keys:^ b:^ gb:^ :}
   gb RELATION-BINDINGS @ {: gs:^ :}
   gs VEC:COUNT 0 ?do
      keys s" ," +SEP keys b gs i VEC:AT BRANCH-KEY +BINDING
   loop ;

\ Branch b as cols present it, as CONCAT-ROWS reads it, and gb, read for its
\ bindings; keys gets KEYS-OF's terms, then each gb column, BRANCH-KEY's
\ unless the query has a GROUP_CONCAT.
: KEY-BRANCH ( ^plan n ^relation ^VEC:vector<binding> ^rel
      -- ^relation ^relation )
   {: plan query:n b:^ cols:^ keys:^ :}
   plan TREE {: state :}
   plan query plan b cols PRESENTED CONCAT-ROWS
   {: u:^ :}
   plan WORK-AL {: al:^ :} al [type] relation ALLOC:NEW {: gb:^ :}
   u RELATION-FROM @ u RELATION-WHERE @ al 0 BINDINGS-IN gb INIT-RELATION
   plan query u gb keys KEYS-OF
   state state query QUERY-AGGREGATES CONCATS-IN? if
      keys gb +KEY-COLUMNS
   else keys b gb +BRANCH-KEYS then u gb ;

\ Appends the groups of keys over u's FROM and WHERE, gb's columns and
\ the aggregates' SQL; without a key, u with no solution has none.
: +KEYED-GROUPS ( ^plan ^rel ^relation ^relation ^rel -- )
   {: plan from:^ u:^ gb:^ keys:^ :}
   plan NEW-CLAUSE {: having:^ :}
   keys EMPTY? if
      plan having plan TEXTS s" count(*)>0" TEXT-REL +CONDITION
   then
   plan from u gb keys having +GROUPED-SELECT ;

\ Appends branch b's groups, b as the union of r's columns presents it.
: +GROUPED-BRANCH ( ^plan n ^rel ^relation ^relation bool -- )
   {: plan query:n from:^ b:^ r:^ partial:bool :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan NEW-SQL {: keys:^ :}
   plan query b r RELATION-BINDINGS @ keys KEY-BRANCH {: u:^ gb:^ :}
   plan u partial PARTS
   plan from u gb keys +KEYED-GROUPS
   work mark ARENA:CUT ;

\ Appends branch b, number k, as +GROUPED-BRANCH in a region of its own; the
\ aggregates it leaves there are set again before any read.
: +BRANCH-GROUPS ( n ^relation ^plan n ^rel ^relation bool -- )
   {: k:n b:^ plan query:n from:^ r:^ partial:bool :}
   k 0<> if from s"  UNION ALL " +TEXT then
   plan b WRITE-WHOLE
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   plan rg REGION-ALLOCATOR NEW-TRANSIENT
   [: plan query from b r partial +GROUPED-BRANCH ;] IN-TEXTS
   rg END-REGION ;

: COUNTS-ONLY? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES begin dup 0<> while
      {: list:n :}
      state state list NODE-A@ s" COUNT" CALL-IS? 0= if false exit then
      state list NODE-B@
   repeat drop true ;

\ How many roots ks holds per leaf.
: STRIDE ( ^keyed -- n )
   {: ks:^ :}
   ks KEYED-ROOTS @ LEN ks KEYED-LEAVES @ LEN / ;

\ Whether leaves a and b of ks have equal roots, key by key.
: SAME-ROOTS? ( ^keyed n n -- bool )
   {: ks:^ a:n b:n :}
   ks KEYED-ROOTS @ {: rs:^ :} ks STRIDE {: m:n :}
   m 0 ?do
      rs a m * i + VEC:AT @  rs b m * i + VEC:AT @
      <> if false unloop exit then
   loop true ;

\ Whether leaves i and j of ls read one FROM item, by its text.
: ONE-FROM? ( ^plan ^VEC:vector<leaf> n n -- bool )
   {: plan ls:^ i:n j:n :}
   ls i VEC:AT LEAF-BRANCH @ RELATION-FROM @ {: a:^ :}
   ls j VEC:AT LEAF-BRANCH @ RELATION-FROM @ {: b:^ :}
   plan PLAN-CURSORS @ a b REL= ;

: SHARE-FROM? ( ^plan ^VEC:vector<leaf> -- bool )
   {: plan ls:^ :}
   ls LEN 0 ?do
      ls LEN i 1+ ?do
         plan ls j i ONE-FROM? if true unloop unloop exit then
      loop
   loop false ;

\ Whether leaves i and j of ks are ONE-FROM? and, where they are keyed,
\ group by one text, each key native in both under one root or in neither.
: ONE-SCAN? ( ^plan ^keyed n n -- bool )
   {: plan ks:^ i:n j:n :}
   plan ks KEYED-LEAVES @ i j ONE-FROM? 0= if false exit then
   plan PLAN-CURSORS @ {: cs:^ :} ks KEYED-KEYS @ {: keys:^ :}
   keys NULL-PTR = if true exit then
   cs keys i VEC:AT @ keys j VEC:AT @ REL= 0= if false exit then
   ks i j SAME-ROOTS? ;

\ r's bindings of the variables the query's aggregate calls and GROUP BY
\ keys read, in the work arena; the plan's marks stay as they were.
: READ-COLUMNS ( ^plan n ^relation -- ^VEC:vector<binding> )
   {: plan query:n r:^ :}
   plan PLAN-MARKS @ {: saved:^ :} plan NEW-MARKS
   plan plan TREE query QUERY-AGGREGATES +NODE-READS
   plan plan TREE query GROUP-BY-NODE +NODE-READS
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL bs VEC:COUNT BINDINGS-IN {: cols:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      plan b BINDING-VAR @ LIVE? if b cols COPY-BINDING then
   loop saved plan PLAN-MARKS ! cols ;

\ The shape root of branch b's binding of g's variable where b binds it
\ native, else -1.
: KEY-ROOT ( ^plan ^relation ^binding -- n )
   {: plan b:^ g:^ :}
   b g BRANCH-KEY {: k:^ :}
   k g = if -1 exit then
   plan k BINDING-SHAPE @ ROOT ;

\ Zeroed roots for each GROUP BY key of the query in each of k leaves.
: NEW-ROOTS ( ^plan n n -- ^VEC:vector<n> )
   {: plan query:n k:n :}
   plan TREE {: state :}
   state state state query GROUP-BY-NODE NODE-A@ LIST-LENGTH {: m:n :}
   plan WORK-AL m k * [type] n VEC:NEW ;

\ Leaf k's key text into t and its keys' roots into ks, read before the
\ leaf's cut.
: KEYED-LEAF ( ^plan n ^keyed ^rel n -- )
   {: plan query:n ks:^ t:^ k:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan ks KEYED-LEAVES @ k VEC:AT CARRIED {: b:^ :}
   plan query b ks KEYED-COLS @ t KEY-BRANCH nip
   RELATION-BINDINGS @ {: gs:^ :}
   ks KEYED-ROOTS @ {: rs:^ :} k ks STRIDE * {: at:n :}
   gs VEC:COUNT 0 ?do
      plan b gs i VEC:AT KEY-ROOT rs at i + VEC:AT !
   loop work mark ARENA:CUT ;

\ Leaves ls of r and READ-COLUMNS of r, in the work arena; with a GROUP
\ BY, each leaf's key text, in the statement's texts so it outlasts its
\ leaf's cut, and its keys' roots.
: KEYED-BRANCHES ( ^plan n ^relation ^VEC:vector<leaf> -- ^keyed )
   {: plan query:n r:^ ls:^ :}
   plan WORK-AL {: al:^ :} al [type] keyed ALLOC:NEW {: ks:^ :}
   plan query r READ-COLUMNS {: cols:^ :} cols ks KEYED-COLS !
   ls ks KEYED-LEAVES !  al ls LEN [type] u8 VEC:NEW ks KEYED-DONE !
   plan TREE query GROUP-BY-NODE 0= if ks exit then
   al ls LEN [type] ^rel VEC:NEW {: keys:^ :} keys ks KEYED-KEYS !
   plan query ls LEN NEW-ROOTS ks KEYED-ROOTS !
   ls LEN 0 ?do
      plan NEW-SQL {: t:^ :} t keys i VEC:AT !
      plan query ks t i KEYED-LEAF
   loop ks ;

\ Marks done leaf k and each leaf after it that ONE-SCAN? finds alike,
\ and answers how many they are.
: ALIKE ( ^plan ^keyed n -- n )
   {: plan ks:^ k:n :}
   ks KEYED-DONE @ {: done:^ :}
   0 ks KEYED-LEAVES @ LEN k ?do
      plan ks k i ONE-SCAN? if 1 done i VEC:AT c! 1+ then
   loop ;

\ Appends a's count over leaf f as cols present it, filtered by f's
\ conditions where it has some; the presentation is cut after.
: +FILTERED ( ^plan ^rel ^VEC:vector<binding> ^leaf ^aggregate -- )
   {: plan v:^ cols:^ f:^ a:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan f CARRIED cols PRESENTED {: u:^ :}
   plan v u a AGGREGATE-NODE @ +BARE-COUNT
   u RELATION-WHERE @ {: c:^ :}
   c CLAUSE-EMPTY? 0= if
      v s"  FILTER (WHERE " +SQL plan v c +CLAUSE v s" )" +SQL
   then work mark ARENA:CUT ;

\ Points each aggregate at the sum of its filtered counts, as cols present
\ them, over leaf k and the leaves after it that ONE-SCAN? finds alike.
: SUMS ( ^plan ^VEC:vector<binding> ^keyed n -- )
   {: plan cols:^ ks:^ k:n :}
   plan PLAN-AGGREGATES @ {: as:^ :} ks KEYED-LEAVES @ {: ls:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :} plan NEW-SQL {: v:^ :}
      ls LEN k ?do
         plan ks k i ONE-SCAN? if
            v s" +" +SEP  plan v cols ls i VEC:AT a +FILTERED
         then
      loop v a AGGREGATE-SQL !
   loop ;

\ The OR of the conditions of leaf k and the leaves after it that
\ ONE-SCAN? finds alike, each in parentheses; empty when one has none.
: OR-WHERE ( ^plan ^keyed n -- ^rel )
   {: plan ks:^ k:n :}
   plan NEW-SQL {: v:^ :} ks KEYED-LEAVES @ {: ls:^ :}
   ls LEN k ?do
      plan ks k i ONE-SCAN? if
         ls i VEC:AT LEAF-BRANCH @ RELATION-WHERE @ {: c:^ :}
         c CLAUSE-EMPTY? if plan NEW-SQL unloop exit then
         v s"  OR " +SEP  v s" (" +SQL plan v c +CLAUSE v s" )" +SQL
      then
   loop v ;

\ Leaf k's group, its gb and keys: PARTS of a lone leaf, else SUMS, run
\ before leaf k is presented, and the OR-WHERE.
: SCAN-OF ( ^plan n ^VEC:vector<binding> ^keyed n ^rel
      -- ^relation ^relation )
   {: plan query:n cols:^ ks:^ k:n keys:^ :}
   plan ks k ALIKE 1 > {: many:bool :}
   many if plan cols ks k SUMS then
   plan ks KEYED-LEAVES @ k VEC:AT CARRIED {: b:^ :}
   plan query b cols keys KEY-BRANCH {: u:^ gb:^ :}
   many 0= if plan u true PARTS u gb exit then
   plan NEW-CLAUSE {: w:^ :} plan ks k OR-WHERE {: cond:^ :}
   plan w cond +CONDITION
   plan WORK-AL [type] relation ALLOC:NEW {: s:^ :}
   u RELATION-FROM @ w u RELATION-BINDINGS @ s INIT-RELATION s gb ;

\ Appends the partial SELECT of leaf k and the leaves ALIKE takes with
\ it as cols present them.
: +SCAN ( ^plan n ^rel ^VEC:vector<binding> ^keyed n -- )
   {: plan query:n from:^ cols:^ ks:^ k:n :}
   plan NEW-SQL {: keys:^ :}
   plan query cols ks k keys SCAN-OF {: s:^ gb:^ :}
   plan from s gb keys +KEYED-GROUPS ;

\ Appends the partial counts of ks's leaves, a UNION ALL of one partial
\ SELECT per FROM item and keys, each under a mark cut after it.
: +SCANS ( ^plan n ^rel ^keyed -- )
   {: plan query:n from:^ ks:^ :}
   plan WORK-ARENA {: work:^ :}
   ks KEYED-COLS @ {: cols:^ :} ks KEYED-DONE @ {: done:^ :}
   false done LEN 0 ?do
      done i VEC:AT c@ 0= if
         if from s"  UNION ALL " +TEXT then
         work ARENA:MARK {: m:n :}
         plan query from cols ks i +SCAN
         work m ARENA:CUT true
      then
   loop drop ;

: SHARES-SCAN? ( ^plan ^keyed n -- bool )
   {: plan ks:^ k:n :}
   ks KEYED-LEAVES @ LEN k 1+ ?do
      plan ks k i ONE-SCAN? if true unloop exit then
   loop false ;

\ KEYED-BRANCHES of FLAT of bs, made once two leaves are ONE-FROM?, where
\ two are ONE-SCAN?; else NULL-PTR.
: SCANNED ( ^plan n ^relation ^VEC:vector<relation> ^texts -- ^keyed )
   {: plan query:n r:^ bs:^ tx:^ :}
   plan bs tx FLAT {: ls:^ :}
   plan ls SHARE-FROM? 0= if NULL-PTR exit then
   plan query r ls KEYED-BRANCHES {: ks:^ :}
   ks KEYED-LEAVES @ LEN 0 ?do
      plan ks i SHARES-SCAN? if ks unloop exit then
   loop NULL-PTR ;

\ Appends `(` and the groups of r's branches, of bs or union item u, by one
\ ANY-OF pass; given ks, their partial counts per FROM item and keys.
: +BRANCHES ( ^plan n ^rel ^relation ^VEC:vector<relation> ^item bool
      ^keyed -- )
   {: plan query:n from:^ r:^ bs:^ u:^ partial:bool ks:^ :}
   from s" (" +TEXT
   ks NULL-PTR <> if plan query from ks +SCANS exit then
   plan bs u [: plan query from r partial +BRANCH-GROUPS false ;] ANY-OF
   drop ;

\ The aggregate call over the partials in column c: the sum of COUNT's
\ counts, the min or max of the native partials of a call native in
\ shape k, else the aggregate of the partial terms.
: COMBINED-SQL ( ^plan n ^rel n -- ^rel )
   {: plan call:n c:^ k:n :}
   plan TREE {: state :}
   k -1 > if plan call k c NATIVE-SQL exit then
   plan NEW-SQL {: v:^ :}
   state call s" COUNT" CALL-IS? if
      v s" sparql.number(coalesce(sum(" +SQL v c +SPLICE
      v s" ),0),'integer')" +SQL v exit
   then
   v state call FOLD$ +SQL v c +SPLICE v s" )" +SQL v ;

\ Points each aggregate at its combination over the partials it names.
: COMBINE ( ^plan -- )
   {: plan :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT {: a:^ :}
      plan a AGGREGATE-NODE @ a AGGREGATE-SQL @ a AGGREGATE-NATIVE @
      COMBINED-SQL a AGGREGATE-SQL !
   loop ;

\ The groups of r's branches, of bs or source union item u, each grouped
\ on its own, HAVING over them.
: SPLIT ( ^plan n ^relation ^VEC:vector<relation> ^item -- ^relation )
   {: plan query:n r:^ bs:^ u:^ :}
   plan NEW-RELATION {: g:^ :}
   plan query r g plan NEW-SQL KEYS-OF
   plan query r AGGREGATES
   g RELATION-FROM @ {: from:^ :}
   plan query from r bs u false NULL-PTR +BRANCHES
   plan from g CLOSE-GROUPS
   plan query g g RELATION-WHERE @ HAVING-SQL g ;

\ The groups of the partial groups of r's branches, of bs or source union
\ item u, combined; given ks, the partials are +SCANS of ks.
: COMBINED ( ^plan n ^relation ^VEC:vector<relation> ^item ^keyed
      -- ^relation )
   {: plan query:n r:^ bs:^ u:^ ks:^ :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: keys:^ :}
   plan query r g keys KEYS-OF
   plan query r AGGREGATES
   plan NEW-RELATION {: p:^ :}
   p RELATION-FROM @ {: from:^ :}
   plan query from r bs u true ks +BRANCHES
   plan from g CLOSE-GROUPS
   plan COMBINE
   plan query p g keys GROUPS-OF g ;

\ Whether r's union may group per branch.
: BRANCHED? ( ^plan n ^relation -- bool )
   {: plan query:n r:^ :}
   plan query
   plan r RELATION-BRANCHES @ r RELATION-UNION-ITEM @ BRANCH-COUNT
   BY-BRANCHES? ;

\ Whether each kept branch of bs binds var always to a term no other
\ binds it to.
: APART? ( ^plan ^VEC:vector<relation> n -- bool )
   {: plan bs:^ var:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ One entry per branch fills it half at most.
   work bs LEN 2 * >COUNT MAP:IN {: terms:^ :}
   plan bs NULL-PTR [: nip var terms UNSHARED? 0= ;] ANY-OF 0=
   work mark ARENA:CUT ;

\ Whether source union item u records var among its apart variables.
: APART-IN? ( ^item n -- bool )
   {: u:^ var:n :}
   u ITEM-APART @ {: ap:^ :}
   ap LEN 0 ?do
      ap i VEC:AT @ var = if true unloop exit then
   loop false ;

\ Whether a GROUP BY variable is apart in r's branches: as source union
\ item u records, else APART? in bs.
: SPLIT? ( ^plan n ^VEC:vector<relation> ^item -- bool )
   {: plan query:n bs:^ u:^ :}
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if false exit then
   state grouping NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-VAR = if
         plan e VAR {: var:n :}
         u NULL-PTR <> if u var APART-IN? else plan bs var APART? then
         if true exit then
      then state list NODE-B@
   repeat drop false ;

\ Whether partial groups regroup to the same answer: a GROUP BY key must
\ bind a variable, which a partial keeps.
: COMBINES? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-AGGREGATES begin dup 0<> while
      {: list:n :} state list NODE-A@ {: call:n :}
      state call NODE-FLAGS@ F-DISTINCT and 0<> if false exit then
      state call s" COUNT MIN MAX SAMPLE" CALL-IN? 0= if false exit then
      state list NODE-B@
   repeat drop
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if true exit then
   state grouping NODE-A@ begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-K {: kind:n :}
      kind N-VAR <> kind N-ALIAS <> and if false exit then
      state list NODE-B@
   repeat drop true ;

\ The groups of r's branches, of bs or source union item u, by SPLIT where
\ split, else by COMBINED with no scan; else NULL-PTR.
: EACH-GROUPED ( ^plan n ^relation ^VEC:vector<relation> ^item bool
      -- ^relation )
   {: plan query:n r:^ bs:^ u:^ split:bool :}
   split if plan query r bs u SPLIT exit then
   plan query COMBINES? if plan query r bs u NULL-PTR COMBINED exit then
   NULL-PTR ;

\ COMBINED of SCANNED's counts of r's branches, of bs or union item u, built
\ in a region; else the groups EACH-GROUPED answers from that region.
: SCAN-GROUPED ( ^plan n ^relation ^VEC:vector<relation> ^item
      -- ^relation )
   {: plan query:n r:^ bs:^ u:^ :}
   plan query PER-BRANCH
   plan bs u FLAT-COUNT * MOST > if NULL-PTR exit then
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   plan bs u ts BRANCHES-OF {: given:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan query r given ts SCANNED {: ks:^ :}
   ks NULL-PTR <> if plan query r bs u ks COMBINED
   else plan query r given NULL-PTR plan query bs u SPLIT? EACH-GROUPED then
   work mark ARENA:CUT rg END-REGION ;

\ The groups of r's branches, of bs or source union item u, each on its
\ own, where that answers as grouping the whole union does; else NULL-PTR.
: BRANCH-GROUPED ( ^plan n ^relation ^VEC:vector<relation> ^item
      -- ^relation )
   {: plan query:n r:^ bs:^ u:^ :}
   plan query COMBINES? plan query COUNTS-ONLY? and if
      plan query r bs u SCAN-GROUPED {: g:^ :}
      g NULL-PTR <> if g exit then
   then plan query r bs u plan query bs u SPLIT? EACH-GROUPED ;

\ The groups over r's solutions: BRANCH-GROUPED's where r is a union's,
\ else r's grouped whole.
: GROUPED ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan query r BRANCHED? if
      plan query r r RELATION-BRANCHES @ r RELATION-UNION-ITEM @
      BRANCH-GROUPED {: g:^ :}
      g NULL-PTR <> if g exit then
   then
   plan r WRITE-WHOLE plan query r CONCAT-ROWS {: s:^ :}
   plan NEW-RELATION {: g:^ :} plan NEW-SQL {: keys:^ :}
   plan query s g keys KEYS-OF
   plan query s AGGREGATES
   plan query s g keys GROUPS-OF g ;

\ Joins the trailing VALUES' data block with s; no rows is no solution.
: JOIN-VALUES ( ^plan ^relation n -- )
   {: plan s:^ node:n :}
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   plan items node VALUES-ITEM
   items 0 VEC:AT {: it:^ :}
   it LIVE-COUNT 0= if
      plan s RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
      exit
   then
   plan items 0 1 s JOIN-STEP ;

\ The solutions SELECT and ASK read: the groups when GROUP BY or an
\ aggregate groups the query, else r's solutions that HAVING keeps, joined
\ with the trailing VALUES.
: GROUPS ( ^plan n ^relation -- ^relation )
   {: plan query:n r:^ :}
   plan TREE {: state :}
   plan query GROUPS? if
      plan query r GROUPED
   else plan query r r RELATION-WHERE @ HAVING-SQL r then {: s:^ :}
   state query QUERY-VALUES@ {: data:n :}
   data 0<> if plan s data JOIN-VALUES then s ;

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
