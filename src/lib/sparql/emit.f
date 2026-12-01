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
\ A slot's column that may hold
\ NULL is tested `IS NOT NULL` at the end of its WHERE or ON, unless an `=`
\ of that WHERE or
\ ON reads it (a meeting, an IN's `=`s, a constant, a key match, a pair
\ match, an equality a FILTER implies), since PostgreSQL would count the
\ column's null fraction twice; a FILTER's own text is not read. The
\ group's other FILTERs read the folded bindings. An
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
\ BY-BRANCH, a join by arms, or a grouped union's counts. Its first
\ pass folds its columns and writes its table unless WAITS?. A step after its
\ fold may read its branches only where it is its group's one joined item:
\ the group is an OPTIONAL's, or has no FILTER and is a walk's steps or,
\ where the query groups and may group per branch, its WHERE or a union,
\ GRAPH or path member in the WHERE or in nested groups the WHERE joins.
\ There the fold joins the union's table empty, and each step that reads
\ the relation whole, not branch by branch, writes it first; one that
\ reads only the branches leaves it empty and unread. One that may join by
\ arms and shares a variable with its run is built again by its fold, to
\ write its table or to join by arms.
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

package SPARQL
private

-1 constant GENERIC
-2 constant KNOWN

\ The bytes a read of a BIND's variable may copy. A BIND read twice by the
\ next doubles them; as LATERAL items PostgreSQL pulls up, a chain of 100
\ each read once took its planner 2.9 GB.
4096 constant MOST-COPIED

\ The parameters one PostgreSQL call takes.
65535 constant PARAMETERS

\ A parameter with a text: 0 and a string, or a term node and the JSON
\ TERM-TEXT copied.
STRUCTURE argument DERIVE addr FIELD node n FIELD text str ;STRUCTURE

\ A variable: NODE-NAME's key and label, and its frame: 0 for the query's
\ own, a subquery's serial for its own.
STRUCTURE name DERIVE addr
   FIELD key n FIELD label str FIELD frame n
   FIELD prev n  \ the variable with its key made before it, else -1
;STRUCTURE

\ A GENERIC binding's columns: slot k of the records under the alias, at
\ most one non-null in a row.
STRUCTURE spread DERIVE addr
   FIELD recs ^VEC:vector<n>
   FIELD slot n
   FIELD alias str
;STRUCTURE

\ Nothing appends to sql once it is stored, and copies are set only on a
\ rel no other binding holds.
STRUCTURE binding DERIVE addr
   FIELD var n
   FIELD shape n  \ a native column's shape, else GENERIC or KNOWN
   FIELD sql ^rel
   FIELD term str  \ a KNOWN term's text
   FIELD always bool
   FIELD spread ^spread  \ a GENERIC binding's columns, else NULL-PTR
   FIELD key ^key  \ sql's slot's key, else NULL-PTR
   FIELD alias str  \ the FROM item key is read under, empty with no key
;STRUCTURE

\ A scope's layer of bindings over the one under it, NULL-PTR outermost; no
\ layer changes under another.
STRUCTURE layer DERIVE addr
   FIELD bindings ^VEC:vector<binding>
   FIELD under ^layer
;STRUCTURE

\ A variable's maybe bindings LOOKUP merged: the COALESCE's left and right
\ operands' sql and shape, and the merged binding.
STRUCTURE merged DERIVE addr
   FIELD var n
   FIELD left ^rel
   FIELD left-shape n
   FIELD right ^rel
   FIELD right-shape n
   FIELD binding ^binding
;STRUCTURE

\ A row the FROM reads once under the alias: of the FROM item `from`, by
\ a unique column slot, for the subject node.
STRUCTURE subject-row DERIVE addr
   FIELD node n
   FIELD from str
   FIELD slot slot
   FIELD alias str
;STRUCTURE

STRUCTURE col DERIVE addr
   FIELD sql ^rel  FIELD len n  FIELD next ^col
;STRUCTURE

\ digest: sql's REL-HASH, or its address where its text names an alias
\ made for it, is volatile or is compared with no other condition.
STRUCTURE condition DERIVE addr
   FIELD sql ^rel  FIELD digest n  FIELD next ^condition
;STRUCTURE

\ A WHERE, ON or HAVING.
STRUCTURE clause DERIVE addr
   \ A piece per condition, its separator then the condition as its child.
   FIELD text ^rel
   \ Its conditions in a ring, NULL-PTR for none, the last added, whose
   \ next is the first.
   FIELD last ^condition
   \ Columns a strict condition of it drops a NULL of, each the first len
   \ bytes of sql.
   FIELD reads ^col
   FIELD needs ^col  \ columns to test IS NOT NULL, oldest first
   FIELD al ^ALLOC:allocator  \ of it, its conditions and its columns
;STRUCTURE

\ One way an item matches: a source's index, or -1 for a derived table.
STRUCTURE choice DERIVE addr
   FIELD source n
   FIELD alive bool
;STRUCTURE

\ A variable some branch of a union item binds natively, and a bit per store
\ shape: bit k is set where a key of root k can probe such a branch.
STRUCTURE probe DERIVE addr FIELD var n FIELD roots ^n ;STRUCTURE

\ rows are NULL-PTR until the first is kept; branches are a UNION/GRAPH
\ chain's when its solutions are the relation's, else NULL-PTR.
MUTUAL relation item
STRUCTURE relation DERIVE addr
   FIELD from ^rel
   FIELD where ^clause
   FIELD bindings ^VEC:vector<binding>
   FIELD rows ^VEC:vector<subject-row>
   FIELD empty bool
   FIELD branches ^VEC:vector<relation>
   \ The source union item whose branches are these solutions', else
   \ NULL-PTR.
   FIELD union-item ^item
   \ The union's table the fold joined into from empty, until a step writes
   \ it; NULL-PTR where the fold wrote it or joined none.
   FIELD union-table ^rel
   FIELD optional bool  \ an OPTIONAL LEFT JOINed into from
   FIELD bind bool  \ a BIND bound a variable here
;STRUCTURE

\ A group's item: a triple's or BIND's node, or zero and a derived table.
\ A triple's columns are its variables by part, made with its first choice.
STRUCTURE item DERIVE addr
   FIELD node n
   FIELD data n  \ a VALUES's node, else 0
   \ Zero for a joined item, else N-OPTIONAL, N-MINUS, N-BIND or N-PATH.
   FIELD mode n
   FIELD table ^rel  \ NULL-PTR for a VALUES that only narrows
   FIELD columns ^VEC:vector<binding>
   FIELD filters ^VEC:vector<n>  \ an OPTIONAL's
   FIELD choices ^VEC:vector<choice>  \ in record order
   FIELD graph str  \ the active graph's term
   FIELD union bool  \ whether UNION? holds of it once pruned
   \ A UNION/GRAPH chain's, an OPTIONAL's when its group's solutions are
   \ a chain's, else NULL-PTR.
   FIELD branches ^VEC:vector<relation>
   \ The source union item whose branches are these solutions', else
   \ NULL-PTR; a union item read by branch points at itself.
   FIELD union-item ^item
   \ A union's: the FILTERs pending in its group when it started, which
   \ its branches build under; else NULL-PTR.
   FIELD collected ^VEC:vector<n>
   \ An OPTIONAL's group's, or a union's written on its first pass, else
   \ NULL-PTR.
   FIELD union-table ^rel
   \ An OPTIONAL's or MINUS's group's WHERE when the group joins as it is,
   \ else NULL-PTR.
   FIELD where ^clause
   FIELD folded bool  \ its step has joined it to the group's relation
   \ The next rows union folded into this item's chain, else NULL-PTR; the
   \ chain's first item binds their columns after its own.
   FIELD joined ^item
   FIELD union-columns ^VEC:vector<binding>  \ a union's, else NULL-PTR
   FIELD probes ^VEC:vector<probe>  \ a union's, else NULL-PTR
   \ A union's read by branch as its query's WHERE: the GROUP BY variables
   \ each branch binds always to a KNOWN term no other binds; else NULL-PTR.
   FIELD apart ^VEC:vector<n>
   \ An OPTIONAL's ROW-SUBJECT, else 0.
   FIELD subject n
;STRUCTURE
;MUTUAL

\ A walk's triple, the end it starts from (seed) and the end it reaches
\ (far); its CTEs are named name and a letter.
STRUCTURE walk DERIVE addr
   FIELD node n
   FIELD seed n
   FIELD far n
   FIELD inverse bool
   FIELD rest bool
   FIELD op str
   FIELD operand n
   FIELD name str
   FIELD pairs ^rel  \ the steps' table
   FIELD steps ^relation  \ the steps' relation, NULL-PTR when empty
   FIELD a n  \ the variable of the steps' first end
   FIELD b n  \ the variable of the steps' second end
   FIELD body ^rel  \ the steps' query, which pairs reads or names
   FIELD once bool  \ pairs is a CTE
   FIELD start n  \ the form of the steps' first end
   FIELD end n  \ the form of the steps' second end
   FIELD rooted bool  \ the steps hold an, the start's columns of the end's root
   FIELD held bool  \ the seed is a given term only an may hold
   \ Bit k, one per store shape, set where every relation of the steps
   \ binds the start to columns of root k, as AN picks them.
   FIELD roots ^n
   \ Bit k set where, in every relation, root k is the start's and HELD?
   \ holds of the seed, a given KNOWN term, for end root k.
   FIELD helds ^n
   FIELD kind n  \ the seeds' form
   FIELD ctes ^ctes
   FIELD shared bool  \ its CTEs are the statement's
   FIELD graph str  \ a shared walk's active graph
;STRUCTURE

\ What a level stands for: a group, or a marker around the compile of a
\ MINUS's group, an EXISTS's, a walk's steps or a query's solutions.
ENUM edge group minus exists steps select ;ENUM

\ A pattern enclosing the one compiling. A marker's items and filters
\ are NULL-PTR.
STRUCTURE level DERIVE addr
   FIELD kind edge
   \ The group; a marker's MINUS, EXISTS call, steps' triple or query.
   FIELD node n
   \ The group's list cell ITEMS compiles, a query's projection cell
   \ EXTEND compiles, else 0.
   FIELD cell n
   FIELD object n  \ the object OBJECTS-ITEMS compiles, else 0
   \ A joined nested group's are its enclosing group's.
   FIELD items ^VEC:vector<item>
   FIELD filters ^VEC:vector<n>
   FIELD walk ^walk  \ the walk whose steps it compiles, else NULL-PTR
;STRUCTURE

\ What a CTE point reads after it: by syntax number the depth of the
\ frame reading a name, 0 for none; by variable whether a `_:` name is.
STRUCTURE marks DERIVE addr
   FIELD names ^u8
   FIELD blanks ^u8
   FIELD depth n  \ the frame NEEDED marks; at the end, the CTE point's
   FIELD all bool  \ that frame reads every variable
;STRUCTURE

\ An IRI a joined triple puts in the row `row` reads by a unique
\ subject slot, in the column `row`'s slot is keyed on.
STRUCTURE pin DERIVE addr
   FIELD row ^source
   FIELD slot n
   FIELD iri n
;STRUCTURE

\ A subject node's pins; the verdict at k*3+j says whether they leave
\ record k's slot j's `only` entry empty: 0 undecided, 1 no, 2 yes.
STRUCTURE pinned DERIVE addr
   FIELD subject n
   FIELD pins ^VEC:vector<pin>
   FIELD verdicts ^VEC:vector<u8>
;STRUCTURE

\ An aggregate call node and its SQL. Nothing appends to sql once it is
\ stored.
STRUCTURE aggregate DERIVE addr
   FIELD node n
   FIELD digest n  \ the node's EXPRESSION-HASH
   FIELD sql ^rel  \ the call within the grouped query, its column above
   FIELD always bool  \ no group leaves it unbound
   FIELD native n  \ the shape whose column it reads natively, else -1
;STRUCTURE

\ A branch of a union, as FLAT lists it, and the constants the branch
\ carrying it adds, NULL-PTR for none.
STRUCTURE leaf DERIVE addr
   FIELD branch ^relation  FIELD constants ^VEC:vector<binding>
;STRUCTURE

\ A union's leaves, the columns they are presented as, each one's GROUP BY
\ text and roots (NULL-PTR without GROUP BY), and 1 per leaf ALIKE took.
STRUCTURE keyed DERIVE addr
   FIELD leaves ^VEC:vector<leaf>
   FIELD cols ^VEC:vector<binding>
   FIELD keys ^VEC:vector<^rel>
   FIELD roots ^VEC:vector<n>  \ leaf-major, each key's KEY-ROOT
   FIELD done ^VEC:vector<u8>
;STRUCTURE

\ An ORDER BY or GROUP BY key's expression and its EXPRESSION-HASH.
STRUCTURE hashed DERIVE addr FIELD node n FIELD digest n ;STRUCTURE

\ Whether a constant node is an IRI and, if not, its datatype IRI.
STRUCTURE known-term DERIVE addr FIELD uri bool FIELD datatype str ;STRUCTURE

\ An active graph's every subject and object: the statement's CTE name
\ of them, empty when no source is in the graph, and the form of its k.
STRUCTURE node-set DERIVE addr
   FIELD graph str
   FIELD name str
   FIELD kind n
;STRUCTURE

\ An active graph's node test for a key of form kind: the rel NODE-SQL
\ answers for them.
STRUCTURE node-test DERIVE addr
   FIELD graph str
   FIELD kind n
   FIELD test ^rel
;STRUCTURE

\ An expression is written to out and reads the bindings in scope and the
\ aggregates.
STRUCTURE plan DERIVE addr
   FIELD syntax ^syntax
   FIELD store ^store
   FIELD share n  \ the bytes each value-building call's value may hold
   \ Parameter k's value: a term node, or the invert of its place in texted.
   FIELD arguments ^segs<n>
   FIELD texted ^segs<argument>  \ the parameters with a text
   FIELD strings interns  \ the string parameters' numbers by text
   \ 4 B per node PARSE made: its term's parameter number, 0 for none.
   FIELD numbers ^u8
   FIELD variables ^VEC:vector<name>
   \ At VAR-COUNT less a key, the newest variable with that key, else -1.
   FIELD heads ^VEC:vector<n>
   FIELD reads n  \ MOST bounds it
   FIELD choices n  \ MOST-CHOICES bounds it
   FIELD serial n
   FIELD frame n  \ the variables'
   FIELD graph str  \ the active graph's text, empty for the default graph
   FIELD out ^rel
   FIELD scope ^layer
   FIELD outer ^layer  \ the substitution, NULL-PTR outside EXISTS
   \ The innermost frame's or EXISTS's, NULL-PTR outside both.
   FIELD region ^region
   FIELD ctes ^ctes  \ the statement's
   FIELD aggregates ^VEC:vector<aggregate>
   FIELD constant known-term  \ NODE-KNOWN's, refilled by each call
   FIELD key-name ^VEC:vector<u8>  \ KEY-NAME's, refilled by each call
   FIELD sets ^VEC:vector<node-set>  \ the node CTEs written, one per graph
   FIELD tests ^VEC:vector<node-test>  \ built, one per graph and key kind
   \ The shared walks written, none equal to another: a walk read several
   \ times, or on each outer row of a subquery, is computed once.
   FIELD walks ^VEC:vector<^walk>
   \ COALESCED-PAIR's merged bindings; a frame's close drops those made in
   \ it, since a cut rel's address may be reused.
   FIELD merges ^VEC:vector<merged>
   \ The statement's texts, or while a union's branches build in a region,
   \ that region's transient texts.
   FIELD texts ^texts
   \ The texts COLUMN-OF makes its rels in: the statement's, the
   \ innermost frame's framed texts, or while REST relabels, scratch texts.
   FIELD leaves ^texts
   \ AL's: the syntax's arena's; while BRANCHES, GROUP-FRAME or EXISTS+ runs
   \ in a region, the region's.
   FIELD al ^ALLOC:allocator
   FIELD statement ^texts  \ texts outside every region
   \ Blocks a region used, for later regions.
   FIELD spare ^block
   FIELD writer ^JSON:writer
   \ While CONNECT orders a run, the variables each solution has.
   FIELD bound ^VEC:vector<bool>
   FIELD empty ^rel  \ shared by every placeholder binding
   \ Refilled for each derived table column met into a scope; MEET keeps
   \ no pointer to it.
   FIELD column ^binding
   FIELD fresh ^VEC:vector<n>  \ the variables EXPAND joins `x/y` on
   FIELD cursors ^cursors
   \ The patterns enclosing the one compiling, outermost first.
   FIELD levels ^VEC:vector<level>
   FIELD marks ^marks  \ in the work arena until the CTE point cuts it
   \ The folding group's FILTERs as GROUP collected them, NULL-PTR
   \ outside a group's fold.
   FIELD collected ^VEC:vector<n>
   FIELD optional n  \ the group OPTIONAL-ITEM compiles, else 0
   \ The OPTIONALs FOLD set aside to join after the slice, in fold order.
   FIELD after-slice ^VEC:vector<^item>
;STRUCTURE

defer SQL-EXPRESSION ( ^plan n -- )
\ The expression as an SQL boolean, its effective boolean value.
defer SQL-TEST ( ^plan n -- )
\ A group's `{ SELECT ... }`, the node, as a joined item.
defer SUBQUERY-ITEM ( ^plan ^VEC:vector<item> n -- )
\ A group's relation before its FILTERs, and the FILTER nodes; the
\ given items, which may be NULL-PTR, narrow it.
defer GROUP-SQL ( ^plan n ^VEC:vector<item> -- ^relation ^VEC:vector<n> )
\ An EXISTS or NOT EXISTS call as an SQL boolean.
defer EXISTS-SQL ( ^plan n -- )

: TREE ( ^plan -- ^syntax ) PLAN-SYNTAX @ ;

: AL ( ^plan -- ^ALLOC:allocator ) PLAN-AL @ ;

: WORK-ARENA ( ^plan -- ^ARENA:arena ) TREE SYNTAX-WORK @ ;

\ A pushed level stays until the word that pushed it pops it.
: PUSH-LEVEL ( ^plan edge n ^VEC:vector<item> ^VEC:vector<n> -- )
   {: plan kind:edge node:n items:^ filters:^ :}
   plan PLAN-LEVELS @ VEC:PUSH {: l:^ :}
   kind l LEVEL-KIND ! node l LEVEL-NODE !
   items l LEVEL-ITEMS ! filters l LEVEL-FILTERS !
   NULL-PTR l LEVEL-WALK ! ;

: POP-LEVEL ( ^plan -- )
   PLAN-LEVELS @ dup VEC:COUNT 1- VEC:RESIZE ;

\ Valid until the next push.
: TOP-LEVEL ( ^plan -- ^level )
   PLAN-LEVELS @ dup VEC:COUNT 1- VEC:AT ;

\ The folding group's pending FILTERs, which FOLD-ALL is given.
: GROUP-FILTERS ( ^plan -- ^VEC:vector<n> ) TOP-LEVEL LEVEL-FILTERS @ ;

\ A record made here is read only until the word that asked for it
\ returns; that word, or one around it, cuts the work arena back.
: WORK-AL ( ^plan -- ^ALLOC:allocator ) WORK-ARENA ARENA:ALLOCATOR ;

: TEXTS ( ^plan -- ^texts ) PLAN-TEXTS @ ;

\ TEXTS's allocator: a rel's WITH list lives as long as the rel.
: SQL-AL ( ^plan -- ^ALLOC:allocator ) TEXTS TEXTS-AL @ ;

\ Runs q with TEXTS ts and AL its allocator, then puts both back.
: IN-TEXTS ( ^plan ^texts [ -- ] -- )
   {: plan ts:^ q :}
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   ts TEXTS-AL @ plan PLAN-AL ! ts plan PLAN-TEXTS !
   q execute al plan PLAN-AL ! was plan PLAN-TEXTS ! ;

\ Runs q with AL and TEXTS the statement's, for what the plan reads after
\ the region q may run in ends.
: IN-STATEMENT ( ^plan [ -- ] -- )
   {: plan q :}
   plan plan PLAN-STATEMENT @ q IN-TEXTS ;

: NEW-SQL ( ^plan -- ^rel ) TEXTS NEW-REL ;

\ An empty clause of the allocator; its text is a rel of TEXTS.
: CLAUSE-IN ( ^plan ^ALLOC:allocator -- ^clause )
   {: plan al:^ :}
   al [type] clause ALLOC:NEW {: c:^ :}
   plan NEW-SQL c CLAUSE-TEXT !
   NULL-PTR c CLAUSE-LAST ! NULL-PTR c CLAUSE-READS !
   NULL-PTR c CLAUSE-NEEDS ! al c CLAUSE-AL ! c ;

: NEW-CLAUSE ( ^plan -- ^clause ) dup AL CLAUSE-IN ;

: CLAUSE-EMPTY? ( ^clause -- bool )
   {: c:^ :}
   c CLAUSE-TEXT @ EMPTY? c CLAUSE-NEEDS @ NULL-PTR = and ;

: NEW-COL ( ^ALLOC:allocator ^rel n -- ^col )
   {: al:^ sql:^ k:n :}
   al [type] col ALLOC:NEW {: c:^ :}
   sql c COL-SQL ! k c COL-LEN ! NULL-PTR c COL-NEXT ! c ;

\ Records that a strict condition of the clause reads the first n bytes
\ of sql.
: +CLAUSE-READ ( ^plan ^clause ^rel n -- )
   {: plan c:^ sql:^ k:n :}
   c CLAUSE-AL @ sql k NEW-COL {: r:^ :}
   c CLAUSE-READS @ r COL-NEXT ! r c CLAUSE-READS ! ;

: REL-HASH ( ^plan ^rel -- n )
   {: plan a:^ :}
   plan WORK-ARENA plan PLAN-STRINGS INTERNS-KEY a DIGEST ;

\ A ring of one condition, whose digest is h.
: NEW-CONDITION ( ^ALLOC:allocator ^rel n -- ^condition )
   {: al:^ a:^ h:n :}
   al [type] condition ALLOC:NEW {: e:^ :}
   a e CONDITION-SQL ! h e CONDITION-DIGEST ! e e CONDITION-NEXT ! e ;

\ The clause's first condition, NULL-PTR for none.
: FIRST-CONDITION ( ^clause -- ^condition )
   CLAUSE-LAST @ dup NULL-PTR <> if CONDITION-NEXT @ then ;

\ The condition after e in the ring whose last is last, NULL-PTR after
\ it.
: NEXT-CONDITION ( ^condition ^condition -- ^condition )
   {: last:^ e:^ :}
   e last = if NULL-PTR else e CONDITION-NEXT @ then ;

\ Adds the condition, whose digest is h, to the clause.
: +LISTED ( ^plan ^clause ^rel n -- )
   {: plan c:^ a:^ h:n :}
   c CLAUSE-AL @ a h NEW-CONDITION {: e:^ :} c CLAUSE-LAST @ {: last:^ :}
   last NULL-PTR <> if
      last CONDITION-NEXT @ e CONDITION-NEXT ! e last CONDITION-NEXT !
   then e c CLAUSE-LAST !
   c CLAUSE-TEXT @ {: t:^ :} t s"  AND " +SEP t a +REL ;

\ Whether a condition from first through last, NULL-PTR for none, has
\ digest h and writes the rel's text.
: WRITES? ( ^plan ^condition ^condition ^rel n -- bool )
   {: plan first:^ last:^ a:^ h:n :}
   first begin dup NULL-PTR <> while
      {: e:^ :}
      e CONDITION-DIGEST @ h = if
         plan PLAN-CURSORS @ e CONDITION-SQL @ a REL= if true exit then
      then last e NEXT-CONDITION
   repeat drop false ;

\ Adds the VOLATILE? condition to the clause without comparing it with
\ the others: each of its calls is its own evaluation.
: +FRESH ( ^plan ^clause ^rel -- )
   {: plan c:^ a:^ :} plan c a a PTR>N +LISTED ;

\ Adds the condition, whose text names an alias made for it, to the
\ clause: it equals no other, aliases being unique within a compile.
: +NAMED ( ^plan ^clause ^rel -- )
   {: plan c:^ a:^ :} plan c a a PTR>N +LISTED ;

\ Adds the condition to the clause unless it is empty or a condition of
\ the clause writes its text.
: +CONDITION ( ^plan ^clause ^rel -- )
   {: plan c:^ a:^ :}
   a EMPTY? if exit then
   plan a REL-HASH {: h:n :}
   plan c FIRST-CONDITION c CLAUSE-LAST @ a h WRITES? if exit then
   plan c a h +LISTED ;

\ Adds the strict condition a, which drops a NULL of the whole of x and
\ of y, NULL-PTR for none; they are read even when a repeats.
: +STRICT ( ^plan ^clause ^rel ^rel ^rel -- )
   {: plan c:^ a:^ x:^ y:^ :}
   a EMPTY? if exit then
   plan c a +CONDITION
   x NULL-PTR <> if plan c x x SQL-LEN +CLAUSE-READ then
   y NULL-PTR <> if plan c y y SQL-LEN +CLAUSE-READ then ;

\ Adds the condition of a constant or key match, whose first n bytes are
\ the column it drops a NULL of.
: +HELD ( ^plan ^clause ^rel n -- )
   {: plan c:^ a:^ k:n :}
   plan c a +CONDITION plan c a k +CLAUSE-READ ;

\ Whether the column writes sql's text, whose digest is h.
: COL-WRITES? ( ^plan ^col ^rel n -- bool )
   {: plan col:^ sql:^ h:n :}
   plan col COL-SQL @ REL-HASH h <> if false exit then
   plan PLAN-CURSORS @ col COL-SQL @ sql REL= ;

\ Adds the column to those to test IS NOT NULL unless it is one already.
: +NEED ( ^plan ^clause ^rel -- )
   {: plan c:^ sql:^ :}
   c NULL-PTR = if exit then
   plan sql REL-HASH {: h:n :}
   NULL-PTR c CLAUSE-NEEDS @ begin dup NULL-PTR <> while
      nip {: n:^ :}
      plan n sql h COL-WRITES? if exit then
      n n COL-NEXT @
   repeat drop {: tail:^ :}
   c CLAUSE-AL @ sql sql SQL-LEN NEW-COL {: n:^ :}
   tail NULL-PTR = if n c CLAUSE-NEEDS !
   else n tail COL-NEXT ! then ;

\ Adds the inner clause's reads to the clause's.
: +READS ( ^plan ^clause ^clause -- )
   {: plan c:^ inner:^ :}
   inner CLAUSE-READS @ begin dup NULL-PTR <> while
      {: r:^ :} plan c r COL-SQL @ r COL-LEN @ +CLAUSE-READ r COL-NEXT @
   repeat drop ;

\ Adds each condition of the inner clause to the clause unless one the
\ clause held on entry writes its text; the inner clause decided between
\ its own. Its reads and needs join the clause's.
: ABSORB ( ^plan ^clause ^clause -- )
   {: plan c:^ inner:^ :}
   c FIRST-CONDITION {: first:^ :} c CLAUSE-LAST @ {: held:^ :}
   inner FIRST-CONDITION begin dup NULL-PTR <> while
      {: e:^ :} e CONDITION-SQL @ {: a:^ :}
      e CONDITION-DIGEST @ {: h:n :}
      plan first held a h WRITES? 0= if plan c a h +LISTED then
      inner CLAUSE-LAST @ e NEXT-CONDITION
   repeat drop
   plan c inner +READS
   inner CLAUSE-NEEDS @ begin dup NULL-PTR <> while
      {: n:^ :} plan c n COL-SQL @ +NEED n COL-NEXT @
   repeat drop ;

\ Whether a strict condition of the clause reads the column n.
: CLAUSE-READ? ( ^plan ^clause ^col -- bool )
   {: plan c:^ n:^ :}
   c CLAUSE-READS @ begin dup NULL-PTR <> while
      {: r:^ :}
      r COL-LEN @ n COL-LEN @ = if
         plan PLAN-CURSORS @ r COL-SQL @ r COL-LEN @ n COL-SQL @ HEAD=
         if true exit then
      then r COL-NEXT @
   repeat drop false ;

\ Appends to out the clause as it is now, then the null test of each
\ column to test that no strict condition of it reads.
: +CLAUSE ( ^plan ^rel ^clause -- )
   {: plan out:^ c:^ :}
   c CLAUSE-TEXT @ {: t:^ :} out t +VIEW
   t EMPTY? c CLAUSE-NEEDS @ begin dup NULL-PTR <> while
      {: n:^ :}
      plan c n CLAUSE-READ? 0= if
         0= if out s"  AND " +SQL then
         out n COL-SQL @ +SPLICE out s"  IS NOT NULL" +SQL false
      then n COL-NEXT @
   repeat drop drop ;

\ Appends ` WHERE ` and the clause as it is now, unless it is empty.
: +WHERE ( ^plan ^rel ^clause -- )
   {: plan out:^ c:^ :}
   c CLAUSE-EMPTY? if exit then
   out s"  WHERE " +TEXT plan out c +CLAUSE ;

: +INT ( ^rel n -- ) FMT:INT$ +SQL ;

\ Appends `vK`, variable K's column in a derived table.
: +NAME ( ^rel n -- ) {: v:^ var:n :} v s" v" +SQL v var +INT ;

\ Appends `alias.vK`.
: +NAME-OF ( ^rel str n -- )
   {: v:^ alias:str var:n :} v alias +SQL v s" ." +SQL v var +NAME ;

: SQL+ ( ^plan str -- ) {: plan a:str :} plan PLAN-OUT @ a +SQL ;

: WRITER ( ^plan -- ^JSON:writer )
   PLAN-WRITER @ JSON:RESET ;

\ The writer's text, copied at its length: the next write reuses the writer.
: WRITER$ ( ^plan ^JSON:writer -- str )
   {: plan w :}
   plan TREE w JSON:WRITTEN$ COPY$ ;

: TYPE$ ( ^syntax n -- str )
   NODE-K N-IRI = if s" uri" else s" literal" then ;

\ A headed IRI's term, its value written as the head's bytes then the text.
: HEADED-TERM ( ^JSON:writer ^syntax n -- ^JSON:writer )
   {: writer state term:n :}
   writer JSON:WRITE-OBJECT-START
   s" type" s" uri" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" value" JSON:WRITE-KEY JSON:WRITE-STRING-START
   state term HEAD$ JSON:WRITE-STRING-PART
   state term TEXT$ JSON:WRITE-STRING-PART
   JSON:WRITE-STRING-END JSON:WRITE-OBJECT-END ;

: WRITE-TERM ( ^JSON:writer ^syntax n -- ^JSON:writer )
   {: writer state term:n :}
   state term NODE-C@ 0<> if writer state term HEADED-TERM exit then
   writer state term TYPE$ state term TEXT$ TERM-START
   state term NODE-B@ dup 0<> if
      {: language:n :}
      s" xml:lang" state language TEXT$ +TERM-MEMBER
   else drop state term NODE-A@ dup 0<> if
      state swap IRI$ {: dtype:str :}
      dtype s" http://www.w3.org/2001/XMLSchema#string" STR:= 0= if
         s" datatype" dtype +TERM-MEMBER
      then
   else drop then then JSON:WRITE-OBJECT-END ;

\ The literal node's datatype IRI.
: NODE-DATATYPE$ ( ^syntax n -- str )
   {: state term:n :}
   state term NODE-B@ 0<> if
      s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" exit
   then
   state term NODE-A@ {: datatype:n :}
   datatype 0= if s" http://www.w3.org/2001/XMLSchema#string" exit then
   state datatype IRI$ ;

\ The IRI or literal node's JSON text, valid until the plan's writer is
\ next used.
: TERM-JSON ( ^plan n -- str )
   {: plan node:n :}
   plan WRITER plan TREE node WRITE-TERM JSON:WRITTEN$ ;

\ The IRI or literal node's term, valid until the next call.
: NODE-KNOWN ( ^plan n -- ^known-term )
   {: plan node:n :}
   plan TREE {: state :}
   plan PLAN-CONSTANT {: term:^ :}
   state node NODE-K N-IRI = {: uri:bool :}
   uri term KNOWN-TERM-URI !
   uri if s" " else state node NODE-DATATYPE$ then
   term KNOWN-TERM-DATATYPE ! term ;

\ Rejects the whole query: what it may have at most, and the fix.
: TOO-MANY ( ^plan str str -- )
   {: plan most:str fix:str :}
   plan TREE dup SYNTAX-SOURCE @ str> nip most fix REJECT-TOKEN ;

: PARAMETER@ ( ^plan n -- ^n )
   {: plan k:n :} plan PLAN-ARGUMENTS @ k 1- SEG-AT ;

\ Parameter k's text, empty for a term TERM-TEXT has not copied.
: PARAMETER-TEXT ( ^plan n -- str )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if s" " exit then
   plan PLAN-TEXTED @ v invert SEG-AT ARGUMENT-TEXT @ ;

\ Parameter k's term node, 0 for a string.
: PARAMETER-NODE ( ^plan n -- n )
   {: plan k:n :}
   plan k PARAMETER@ @ {: v:n :}
   v 0< 0= if v exit then
   plan PLAN-TEXTED @ v invert SEG-AT ARGUMENT-NODE @ ;

\ Appends the node, 0 for a string, and the text to texted; the value of
\ their parameter.
: +TEXTED ( ^plan n str -- n )
   {: plan node:n text:str :}
   plan PLAN-TEXTED @ {: all:^ :}
   all SEG-PUSH {: a:^ :}
   node a ARGUMENT-NODE ! text a ARGUMENT-TEXT !
   all SEG-COUNT 1- invert ;

\ A new parameter of the value; its number.
: NEW-PARAMETER ( ^plan n -- n )
   {: plan v:n :}
   plan PLAN-ARGUMENTS @ {: args:^ :}
   args SEG-COUNT PARAMETERS = if
      plan s" at most 65535 parameters, shared by its constants, names and answer texts"
         s" split the query" TOO-MANY
   then
   v args SEG-PUSH ! args SEG-COUNT ;

\ The term node's parameter number in this compile, given at its first use.
: TERM-PARAMETER ( ^plan n -- n )
   {: plan node:n :}
   plan PLAN-NUMBERS @ node ENTRY {: at :}
   at LE:U32@ {: k:n :}
   k 0<> if k exit then
   plan node NEW-PARAMETER {: new:n :}
   new at LE:U32! new ;

\ The IRI or literal node's JSON text, copied once into its parameter's
\ argument: it lives as long as the plan.
: TERM-TEXT ( ^plan n -- str )
   {: plan node:n :}
   plan node TERM-PARAMETER {: k:n :}
   plan k PARAMETER-TEXT {: had:str :}
   had STR:LEN 0<> if had exit then
   plan TREE plan node TERM-JSON COPY$ {: text:str :}
   plan node text +TEXTED plan k PARAMETER@ ! text ;

: ABSORB-TEXT ( ^SIPHASH:state str -- )
   {: sip text:str :}
   sip text STR:LEN SIPHASH:ABSORB-WORD sip text SIPHASH:ABSORB$ ;

: STRING-HASH ( ^plan str -- n )
   {: plan text:str :}
   plan PLAN-STRINGS INTERNS-HASH {: sip :}
   sip text ABSORB-TEXT sip SIPHASH:FINISH ;

\ The string's parameter number, added on its first use. The text must
\ live as long as the plan.
: STRING-PARAMETER ( ^plan str -- n )
   {: plan text:str :}
   plan PLAN-STRINGS {: table:^ :}
   table plan text STRING-HASH
      [: plan swap PARAMETER-TEXT text STR:= ;]
      INTERNED {: found:n :}
   found 0<> if found exit then
   plan plan 0 text +TEXTED NEW-PARAMETER {: k:n :}
   table k
      [: plan swap PARAMETER-TEXT plan swap STRING-HASH ;]
      +INTERN k ;

\ PostgreSQL's pg_type OID of text.
25 constant TEXT-OID

\ PostgreSQL's pg_type OID of jsonb.
3802 constant JSONB-OID

\ Appends parameter k, `$k`.
: +PARAMETER ( ^rel n -- )
   {: v:^ k:n :} v s" $" +SQL v k +INT ;

\ Appends the term node's parameter, JSONB.
: +TERM-ARG ( ^plan ^rel n -- )
   {: plan v:^ node:n :} v plan node TERM-PARAMETER +PARAMETER ;

\ A leaf of the term node's parameter, JSONB.
: TERM-ARG ( ^plan n -- ^rel )
   {: plan node:n :} plan NEW-SQL {: v:^ :} plan v node +TERM-ARG v ;

\ Appends the text inside an E'' literal, each `\` and `'` doubled: `\'`
\ is rejected under backslash_quote off and unsafe in a multibyte encoding.
: +ESCAPED ( ^rel str -- )
   {: v:^ t:str :}
   0 t STR:LEN 0 ?do
      t STR:DATA i + c@ {: b:n :}
      b [char] \ = b [char] ' = or if
         {: from:n :} v t from i 1+ from - STR:SLICE +SQL
         b v +BYTE c! i 1+
      then
   loop {: from:n :}
   v t from t STR:LEN from - STR:SLICE +SQL ;

\ Appends the description's JSON term as an E'' literal, untyped.
: +TERM-STRING ( ^rel str -- )
   {: v:^ t:str :} v s" E'" +SQL v t +ESCAPED v s" '" +SQL ;

\ Appends the description's JSON term as a literal, JSONB.
: +TERM-LITERAL ( ^rel str -- )
   {: v:^ t:str :} v t +TERM-STRING v s" ::jsonb" +SQL ;

\ A leaf of the description's JSON term as a literal.
: TERM-LITERAL ( ^plan str -- ^rel )
   {: plan t:str :} plan NEW-SQL {: v:^ :} v t +TERM-LITERAL v ;

\ Appends the string's parameter, text.
: +TEXT-ARG ( ^plan ^rel str -- )
   {: plan v:^ text:str :} v plan text STRING-PARAMETER +PARAMETER ;

: STRING+ ( ^plan str -- )
   {: plan a:str :} plan plan PLAN-OUT @ a +TEXT-ARG ;

\ Appends the number's parameter, text.
: +NUMBER-ARG ( ^plan ^rel n -- )
   {: plan v:^ value:n :}
   plan v plan TREE s" " value FMT:INT$ JOIN$ +TEXT-ARG ;

: VARIABLE? ( ^syntax n -- bool )
   NODE-K dup N-VAR = swap N-BNODE = or ;

\ A variable or blank node's name: a variable's number, at least 1, or minus
\ a made blank node's serial, with no label; else 0 and the blank's label.
: NODE-NAME ( ^syntax n -- n str )
   {: state node:n :}
   state node NODE-K N-VAR = if state node NODE-VALUE@ s" " exit then
   state node NODE-FLAGS@ F-GENERATED and 0<> if
      state node NODE-VALUE@ negate s" " exit
   then 0 state node TEXT$ ;

\ Whether nodes a and b are one variable or blank node's.
: ONE-NAME? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   state a NODE-K state b NODE-K <> if false exit then
   state a VARIABLE? 0= if false exit then
   state a NODE-NAME state b NODE-NAME {: ka:n la:str kb:n lb:str :}
   ka kb = la lb STR:= and ;

\ Whether the node is a path of the operator.
: OPERATOR? ( ^syntax n str -- bool )
   {: state node:n op:str :}
   state node NODE-K N-PATH <> if false exit then
   state node TEXT$ op STR:= ;

: NEGATED? ( ^syntax n -- bool ) s" !" OPERATOR? ;

\ Rejects the query when n reads more than those so far pass MOST.
: CHECK-READS ( ^plan n -- )
   {: plan more:n :}
   plan PLAN-READS @ more + MOST > if
      plan MOST-TEXT TOO-MANY
   then ;

\ Counts one more read.
: +READ ( ^plan -- )
   {: plan :} plan 1 CHECK-READS 1 plan PLAN-READS +! ;

\ Choices a compile builds, one per record a pattern fits;
\ so many fit in the 1 MiB a compile maps.
2048 constant MOST-CHOICES

\ Rejects the query when n choices more than those so far pass
\ MOST-CHOICES, else counts them.
: +CANDIDATES ( ^plan n -- )
   {: plan fit:n :}
   plan PLAN-CHOICES @ fit + MOST-CHOICES > if
      plan s" at most 2048 sources matched, counted once per pattern"
         s" state predicates so that fewer sources match" TOO-MANY
   then fit plan PLAN-CHOICES +! ;

\ Heads with room for each key the syntax holds so far, all -1.
: NEW-HEADS ( ^ALLOC:allocator ^syntax -- ^VEC:vector<n> )
   {: al:^ state :}
   state VAR-COUNT state SYNTAX-SERIAL @ + 1+ {: room:n :}
   al room [type] n VEC:NEW {: heads:^ :}
   room 0 ?do -1 heads i VEC:AT ! loop heads ;

\ The newest variable with the key, or -1.
: KEY-HEAD ( ^plan n -- n )
   {: plan key:n :}
   plan TREE VAR-COUNT key - {: at:n :}
   plan PLAN-HEADS @ {: heads:^ :}
   at heads VEC:COUNT < if heads at VEC:AT @ else -1 then ;

\ The variable of the node in the frame, or -1, along its key's chain.
: FIND-IN ( ^plan n n -- n )
   {: plan node:n frame:n :}
   plan TREE node NODE-NAME {: key:n label:str :}
   plan PLAN-VARIABLES @ {: vars:^ :}
   plan key KEY-HEAD
   begin dup 0 >= while
      vars over VEC:AT {: v:^ :}
      v NAME-FRAME @ frame =
      v NAME-LABEL @ label STR:= and if exit then
      drop v NAME-PREV @
   repeat ;

\ Makes variable k, the newest, the head of its key's chain.
: LINK-VAR ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-VARIABLES @ k VEC:AT {: v:^ :}
   plan TREE VAR-COUNT v NAME-KEY @ - {: at:n :}
   plan PLAN-HEADS @ {: heads:^ :}
   begin heads VEC:COUNT at <= while -1 heads VEC:PUSH ! repeat
   heads at VEC:AT {: head:^ :}
   head @ v NAME-PREV !  k head ! ;

\ The variable of the node in the frame, added if new.
: VAR-IN ( ^plan n n -- n )
   {: plan node:n frame:n :}
   plan node frame FIND-IN {: k:n :}
   k 0 >= if k exit then
   plan +READ
   plan PLAN-VARIABLES @ {: vars:^ :}
   vars VEC:PUSH {: v:^ :}
   plan TREE node NODE-NAME v NAME-LABEL ! v NAME-KEY ! frame v NAME-FRAME !
   plan vars VEC:COUNT 1- LINK-VAR
   vars VEC:COUNT 1- ;

: VAR ( ^plan n -- n )
   {: plan node:n :}
   plan node plan PLAN-FRAME @ VAR-IN ;

\ A leaf of `alias.vK`.
: COLUMN-OF ( ^plan str n -- ^rel )
   {: plan alias:str var:n :}
   plan PLAN-LEAVES @ NEW-REL {: v:^ :} v alias var +NAME-OF v ;

\ The number of the first of count new aliases, each counted a read.
: TAKE-ALIASES ( ^plan n -- n )
   {: plan count:n :}
   count 0 ?do plan +READ loop
   plan PLAN-SERIAL @ 1+ count plan PLAN-SERIAL +! ;

\ The alias of number k, `tK`.
: ALIAS-AT ( ^plan n -- str )
   {: plan k:n :} plan TREE s" t" k FMT:INT$ JOIN$ ;

: NEXT-ALIAS ( ^plan -- str ) dup 1 TAKE-ALIASES ALIAS-AT ;

: LEN ( ^VEC:vector<t> -- n )
   dup NULL-PTR = if drop 0 exit then VEC:COUNT ;

\ No bindings, with room for n.
: BINDINGS-IN ( ^ALLOC:allocator n -- ^VEC:vector<binding> )
   {: al:^ k:n :}
   al 0 [type] binding VEC:NEW {: list:^ :}
   list k VEC:RESERVE list ;

: NEW-BINDINGS ( ^plan n -- ^VEC:vector<binding> )
   {: plan k:n :} plan AL k BINDINGS-IN ;

\ r becomes the FROM, the WHERE and the bindings, with no rows, no
\ branches, no OPTIONAL and no BIND; its emptiness stays.
: INIT-RELATION ( ^rel ^clause ^VEC:vector<binding> ^relation -- )
   {: from:^ where:^ bs:^ r:^ :}
   from r RELATION-FROM ! where r RELATION-WHERE !
   bs r RELATION-BINDINGS !
   NULL-PTR r RELATION-ROWS ! NULL-PTR r RELATION-BRANCHES !
   NULL-PTR r RELATION-UNION-ITEM ! NULL-PTR r RELATION-UNION-TABLE !
   false r RELATION-OPTIONAL ! false r RELATION-BIND ! ;

: RELATION-IN ( ^ALLOC:allocator ^rel ^clause ^VEC:vector<binding>
      -- ^relation )
   {: al:^ from:^ where:^ bs:^ :}
   al [type] relation ALLOC:NEW {: r:^ :}
   from where bs r INIT-RELATION r ;

: RELATION-OF ( ^plan ^rel ^clause ^VEC:vector<binding>
      -- ^relation )
   {: plan from:^ where:^ bs:^ :} plan AL from where bs RELATION-IN ;

\ A relation of an empty FROM, WHERE and bindings.
: NEW-RELATION ( ^plan -- ^relation )
   {: plan :}
   plan plan NEW-SQL plan NEW-CLAUSE plan 0 NEW-BINDINGS RELATION-OF ;

\ b reads no slot's key.
: UNKEYED ( ^binding -- )
   {: b:^ :} NULL-PTR b BINDING-KEY ! s" " b BINDING-ALIAS ! ;

\ b binds var in the shape to sql and the term, always, through no key.
: SET-BINDING ( ^binding n n ^rel str -- )
   {: b:^ var:n shape:n sql:^ term:str :}
   var b BINDING-VAR ! shape b BINDING-SHAPE !
   sql b BINDING-SQL ! term b BINDING-TERM !
   true b BINDING-ALWAYS ! NULL-PTR b BINDING-SPREAD ! b UNKEYED ;

\ Appends a binding as SET-BINDING fills it.
: BIND ( ^VEC:vector<binding> n n ^rel str -- )
   {: list:^ var:n shape:n sql:^ term:str :}
   list VEC:PUSH var shape sql term SET-BINDING ;

\ The index of variable n's first binding in the list, or -1.
: FIND-VAR ( ^VEC:vector<binding> n -- n )
   {: list:^ var:n :}
   list VEC:COUNT 0 ?do
      list i VEC:AT BINDING-VAR @ var = if i unloop exit then
   loop -1 ;

: NEW-LAYER ( ^plan ^VEC:vector<binding> ^layer -- ^layer )
   {: plan bs:^ under:^ :}
   plan AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! under l LAYER-UNDER ! l ;

\ Whether any layer of the scope binds a variable.
: BINDS-ANY? ( ^layer -- bool )
   begin dup NULL-PTR <> while
      dup LAYER-BINDINGS @ VEC:COUNT 0<> if drop true exit then
      LAYER-UNDER @
   repeat drop false ;

: SHAPE@ ( ^plan n -- ^shape )
   {: plan k:n :} plan PLAN-STORE @ STORE-SHAPES @ k VEC:AT ;

: SOURCE@ ( ^plan n -- ^source )
   {: plan k:n :} plan PLAN-STORE @ STORE-SOURCES @ k VEC:AT ;

\ Appends `f(a)`.
: +CALL ( ^rel str str -- )
   {: v:^ f:str a:str :}
   v f +SQL v s" (" +SQL v a +SQL v s" )" +SQL ;

\ Appends `f(` the rel `)`.
: +APPLY ( ^rel str ^rel -- )
   {: v:^ f:str a:^ :}
   v f +SQL v s" (" +SQL v a +SPLICE v s" )" +SQL ;

\ Appends the binding's value.
: +BINDING ( ^rel ^binding -- ) BINDING-SQL @ +SPLICE ;

\ Appends `f(` the binding's value `)`.
: +CALL-OF ( ^rel str ^binding -- )
   {: v:^ f:str b:^ :}
   v f +SQL v s" (" +SQL v b +BINDING v s" )" +SQL ;

\ Appends `f(` the term node's parameter `)`.
: +CALL-TERM ( ^plan ^rel str n -- )
   {: plan v:^ f:str node:n :}
   v f +SQL v s" (" +SQL plan v node +TERM-ARG v s" )" +SQL ;

\ Appends the binding's value as a JSONB term.
: +TERM ( ^plan ^rel ^binding -- )
   {: plan v:^ b:^ :}
   b BINDING-SHAPE @ {: shape:n :}
   shape 0< if v b +BINDING exit then
   v plan shape SHAPE@ SHAPE-OUT @ b +CALL-OF ;

\ The shape's root: itself when it is within none.
: ROOT ( ^plan n -- n ) SHAPE@ SHAPE-ROOT @ ;

\ Whether x and y are shapes of one root.
: ONE-ROOT? ( ^plan n n -- bool )
   {: plan x:n y:n :}
   x 0< y 0< or if false exit then
   plan x ROOT plan y ROOT = ;

\ The form of x and y, shapes of one root: their shape, else the root.
: UNITED ( ^plan n n -- n )
   {: plan x:n y:n :}
   x y = if x else plan x ROOT then ;

: LISTED$? ( ^VEC:vector<datatype> str -- bool )
   {: list:^ w:str :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ w STR:= if true unloop exit then
   loop false ;

\ Whether shape k holds the term.
: HOLDS? ( ^plan n ^known-term -- bool )
   {: plan k:n term:^ :}
   plan k SHAPE@ SHAPE-HOLDS @ MATCH holds
      any OF true ENDOF
      uris OF term KNOWN-TERM-URI @ ENDOF
      literals OF {: list:^ :}
         term KNOWN-TERM-URI @ if false
         else list term KNOWN-TERM-DATATYPE @ LISTED$? then
      ENDOF
   ;MATCH ;

\ A KNOWN term's text is TERM-START's members, then `xml:lang` or `datatype`;
\ a value writes `"` as `\"`, and a tag or datatype holds no `"` or `\`.
: TEXT-KNOWN ( ^plan str -- ^known-term )
   {: plan t:str :}
   plan PLAN-CONSTANT {: term:^ :}
   t s\" {\"type\":\"uri\"" STR:STARTS-WITH? {: uri:bool :}
   uri term KNOWN-TERM-URI !
   uri if s" " term KNOWN-TERM-DATATYPE ! term exit then
   t STR:LEN 2 - {: close:n :}  \ the last string's closing `"`
   close begin 1- t STR:DATA over + c@ [char] " = until {: open:n :}
   t 0 open 1+ STR:SLICE {: before:str :}
   before s\" ,\"datatype\":\"" STR:ENDS-WITH? if
      t open 1+ close open - 1- STR:SLICE
   else before s\" ,\"xml:lang\":\"" STR:ENDS-WITH? if
      s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
   else s" http://www.w3.org/2001/XMLSchema#string" then then
   term KNOWN-TERM-DATATYPE ! term ;

\ Whether shape k holds the KNOWN term.
: HOLDS-KNOWN? ( ^plan n str -- bool )
   {: plan k:n t:str :}
   plan k plan t TEXT-KNOWN HOLDS? ;

\ Whether shape x is within shape y, directly or through parts.
: WITHIN? ( ^plan n n -- bool )
   {: plan x:n y:n :}
   plan x SHAPE@ SHAPE-PARENT @
   begin dup 0< 0= while
      dup y = if drop true exit then
      plan swap SHAPE@ SHAPE-PARENT @
   repeat drop false ;

\ Whether shape x, term s and shape y, term t can hold one term: equal terms,
\ a shape and a term it holds, a shape and itself or one it is within.
: KINDS-COMPATIBLE? ( ^plan n str n str -- bool )
   {: plan x:n s:str y:n t:str :}
   x GENERIC = y GENERIC = or if true exit then
   x KNOWN = y KNOWN = and if s t STR:= exit then
   x KNOWN = if plan y s HOLDS-KNOWN? exit then
   y KNOWN = if plan x t HOLDS-KNOWN? exit then
   x y = if true exit then
   plan x y WITHIN? plan y x WITHIN? or ;

: COMPATIBLE? ( ^plan ^binding ^binding -- bool )
   {: plan a:^ b:^ :}
   plan a BINDING-SHAPE @ a BINDING-TERM @ b BINDING-SHAPE @ b BINDING-TERM @
   KINDS-COMPATIBLE? ;

\ A binding's rank as an anchor: native, then KNOWN, then GENERIC.
: RANK ( ^binding -- n )
   BINDING-SHAPE @ {: shape:n :}
   shape -1 > if 2 exit then
   shape KNOWN = if 1 else 0 then ;

: LAST ( ^VEC:vector<binding> -- ^binding ) dup VEC:COUNT 1- VEC:AT ;

: COPY-BINDING ( ^binding ^VEC:vector<binding> -- )
   {: b:^ list:^ :}
   list b BINDING-VAR @ b BINDING-SHAPE @ b BINDING-SQL @
   b BINDING-TERM @ BIND list LAST {: c:^ :}
   b BINDING-ALWAYS @ c BINDING-ALWAYS !
   b BINDING-SPREAD @ c BINDING-SPREAD !
   b BINDING-KEY @ c BINDING-KEY ! b BINDING-ALIAS @ c BINDING-ALIAS ! ;

: COPY-SCOPE ( ^plan ^VEC:vector<binding> -- ^VEC:vector<binding> )
   {: plan scope:^ :}
   plan scope VEC:COUNT NEW-BINDINGS {: copy:^ :}
   scope VEC:COUNT 0 ?do scope i VEC:AT copy COPY-BINDING loop copy ;

: SLOT@ ( ^source n -- slot )
   {: src:^ k:n :}
   k 0= if src SOURCE-S @ @ exit then
   k 1 = if src SOURCE-P @ @ exit then
   src SOURCE-O @ @ ;

\ The column's shape and no term, or KNOWN and the term's text.
: SLOT-KIND ( slot -- n str )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :} shape s" " ENDOF
      term OF {: t:str :} KNOWN t ENDOF
   ;MATCH ;

\ Appends the slot under the alias: its column, or its term's reference.
: +SLOT-SQL ( ^rel slot str -- )
   {: v:^ sl alias:str :}
   sl MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :}
         v alias +SQL v s" ." +SQL v c +SQL
      ENDOF
      term OF {: t:str :} v t +TERM-LITERAL ENDOF
   ;MATCH ;

: RECORD-SLOT ( ^plan n n -- slot )
   {: plan r:n k:n :} plan r SOURCE@ k SLOT@ ;

: SLOT-SHAPE ( ^plan ^VEC:vector<n> n n -- n )
   {: plan recs:^ j:n k:n :}
   plan recs j VEC:AT @ k RECORD-SLOT SLOT-KIND drop ;

\ The spread's columns whose shape is one root with shape x: one alone,
\ several in COALESCE, empty for none.
: ROOT-COLUMNS ( ^plan n ^spread -- ^rel )
   {: plan x:n sp:^ :}
   sp SPREAD-RECS @ {: recs:^ :} sp SPREAD-SLOT @ {: k:n :}
   plan NEW-SQL {: cs:^ :}
   0 recs LEN 0 ?do
      plan plan recs i k SLOT-SHAPE x ONE-ROOT? if
         cs s" ," +SEP 1+
         cs plan recs i VEC:AT @ k RECORD-SLOT
         sp SPREAD-ALIAS @ +SLOT-SQL
      then
   loop 2 < if cs exit then
   plan NEW-SQL {: v:^ :} v s" COALESCE(" +SQL
   v cs +SPLICE v s" )" +SQL v ;

\ The condition that bindings a and o, higher-ranked first, hold one term:
\ empty if one, `false` if none fits; native meets GENERIC by its root.
: SAME-SQL ( ^plan ^binding ^binding -- ^rel )
   {: plan a:^ o:^ :}
   plan a o COMPATIBLE? 0= if plan TEXTS s" false" TEXT-REL exit then
   plan PLAN-CURSORS @ a BINDING-SQL @ o BINDING-SQL @ REL= if
      plan NEW-SQL exit
   then
   a BINDING-SHAPE @ KNOWN = o BINDING-SHAPE @ KNOWN = and if
      plan NEW-SQL exit
   then
   a RANK o RANK < if o a else a o then {: x:^ y:^ :}
   x BINDING-SHAPE @ {: shape:n :}
   plan NEW-SQL {: v:^ :}
   v x +BINDING v s"  = " +SQL
   shape -1 > y BINDING-SHAPE @ 0< and if
      y BINDING-SPREAD @ {: sp:^ :}
      sp NULL-PTR = if
         v plan shape SHAPE@ SHAPE-IN @ y +CALL-OF v exit
      then
      plan shape sp ROOT-COLUMNS {: cs:^ :}
      cs EMPTY? if plan TEXTS s" false" TEXT-REL exit then
      v cs +REL
   else v y +BINDING then v ;

\ The constant's value, a binding outside any scope.
: CONSTANT-VALUE ( ^plan n -- ^binding )
   {: plan node:n :}
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   b -1 KNOWN plan node TERM-ARG plan node TERM-TEXT SET-BINDING b ;

: +NULL-OR ( ^rel ^binding -- )
   {: v:^ b:^ :}
   b BINDING-ALWAYS @ if exit then
   v b +BINDING v s"  IS NULL OR " +SQL ;

\ Adds to where that s and o meet: one term, or a maybe one NULL.
\ Answers whether that is a strict `=`, which drops a NULL of either.
: +MEETS ( ^plan ^binding ^binding ^clause -- bool )
   {: plan s:^ o:^ where:^ :}
   plan s o SAME-SQL {: eq:^ :}
   eq EMPTY? if false exit then
   s BINDING-ALWAYS @ o BINDING-ALWAYS @ and if
      plan where eq s BINDING-SQL @ o BINDING-SQL @ +STRICT true exit
   then
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v s +NULL-OR v o +NULL-OR v eq +REL v s" )" +SQL
   plan where v +CONDITION false ;

\ s takes o's sql and what describes it.
: TAKE ( ^binding ^binding -- )
   {: s:^ o:^ :}
   o BINDING-SHAPE @ s BINDING-SHAPE !
   o BINDING-SQL @ s BINDING-SQL !
   o BINDING-SPREAD @ s BINDING-SPREAD !
   o BINDING-TERM @ s BINDING-TERM !
   o BINDING-KEY @ s BINDING-KEY ! o BINDING-ALIAS @ s BINDING-ALIAS ! ;

\ b reads sql, which its spread and key do not describe.
: SET-SQL ( ^rel ^binding -- )
   {: sql:^ b:^ :}
   sql b BINDING-SQL ! NULL-PTR b BINDING-SPREAD ! b UNKEYED ;

\ s becomes the first bound of maybe bindings s and o: native where their
\ shapes share a root, of the root where they differ, else a term.
: COALESCED ( ^plan ^binding ^binding -- )
   {: plan s:^ o:^ :}
   s BINDING-SHAPE @ {: x:n :} o BINDING-SHAPE @ {: y:n :}
   plan NEW-SQL {: v:^ :}
   v s" COALESCE(" +SQL
   plan x y ONE-ROOT? if
      v s +BINDING v s" ," +SQL v o +BINDING
      plan x y UNITED s BINDING-SHAPE !
   else
      plan v s +TERM v s" ," +SQL plan v o +TERM
      GENERIC s BINDING-SHAPE !
   then
   v s" )" +SQL v s SET-SQL ;

\ s becomes its variable's value once o joins it; under an OPTIONAL o's
\ side may be missing.
: MERGE ( ^plan ^binding ^binding bool -- )
   {: plan s:^ o:^ optional:bool :}
   o BINDING-ALWAYS @ optional 0= and {: sure:bool :}
   s BINDING-ALWAYS @ if
      sure o RANK s RANK > and if s o TAKE then exit
   then
   sure if s o TAKE true s BINDING-ALWAYS ! exit then
   plan s o COALESCED ;

\ A copy of b in AL, COALESCED with o.
: COALESCED-COPY ( ^plan ^binding ^binding -- ^binding )
   {: plan b:^ o:^ :}
   plan 1 NEW-BINDINGS {: m:^ :}
   b m COPY-BINDING m LAST {: s:^ :}
   plan s o COALESCED s ;

\ COALESCED-COPY of maybe bindings b and o, made once in the statement
\ where both operands' rels STAYS?.
: COALESCED-PAIR ( ^plan ^binding ^binding -- ^binding )
   {: plan b:^ o:^ :}
   b BINDING-SQL @ STAYS? o BINDING-SQL @ STAYS? and 0= if
      plan b o COALESCED-COPY exit
   then
   plan PLAN-MERGES @ {: ms:^ :}
   ms VEC:COUNT 0 ?do
      ms i VEC:AT {: e:^ :}
      e MERGED-VAR @ b BINDING-VAR @ =
      e MERGED-LEFT @ b BINDING-SQL @ = and
      e MERGED-LEFT-SHAPE @ b BINDING-SHAPE @ = and
      e MERGED-RIGHT @ o BINDING-SQL @ = and
      e MERGED-RIGHT-SHAPE @ o BINDING-SHAPE @ = and if
         e MERGED-BINDING @ unloop exit
      then
   loop
   ms VEC:PUSH {: e:^ :}
   b BINDING-VAR @ e MERGED-VAR !
   b BINDING-SQL @ e MERGED-LEFT ! b BINDING-SHAPE @ e MERGED-LEFT-SHAPE !
   o BINDING-SQL @ e MERGED-RIGHT ! o BINDING-SHAPE @ e MERGED-RIGHT-SHAPE !
   plan [: plan b o COALESCED-COPY e MERGED-BINDING ! ;] IN-STATEMENT
   e MERGED-BINDING @ ;

\ b's variable's binding once o joins it, as MERGE would leave b: o where
\ b would take it, b where b stays, else COALESCED-PAIR's.
: JOINED ( ^plan ^binding ^binding -- ^binding )
   {: plan b:^ o:^ :}
   o BINDING-ALWAYS @ if
      b BINDING-ALWAYS @ 0= o RANK b RANK > or if o else b then exit
   then
   b BINDING-ALWAYS @ if b exit then
   plan b o COALESCED-PAIR ;

\ Variable n's binding in the scope, NULL-PTR where no layer binds it; the
\ first layer binding it joins its bindings into the under's answer.
: LOOKUP ( ^plan ^layer n -- ^binding )
   {: plan scope:^ var:n :}
   scope begin dup NULL-PTR <> while
      {: l:^ :}
      l LAYER-BINDINGS @ {: bs:^ :}
      bs var FIND-VAR {: k:n :}
      k -1 > if
         plan l LAYER-UNDER @ var RECURSE {: b:^ :}
         b NULL-PTR = if bs k VEC:AT exit then
         b bs VEC:COUNT k ?do
            bs i VEC:AT {: o:^ :}
            o BINDING-VAR @ var = if plan swap o JOINED then
         loop exit
      then
      l LAYER-UNDER @
   repeat drop NULL-PTR ;

\ Joins o into the scope, its condition to where unless that is NULL-PTR;
\ an OPTIONAL's ON drops no row of the scope.
: MEET ( ^plan ^VEC:vector<binding> ^binding ^clause bool -- )
   {: plan scope:^ o:^ where:^ optional:bool :}
   scope o BINDING-VAR @ FIND-VAR {: k:n :}
   k 0< if
      o scope COPY-BINDING
      optional if false scope LAST BINDING-ALWAYS ! then exit
   then
   scope k VEC:AT {: s:^ :}
   where NULL-PTR <> if plan s o where +MEETS drop then
   plan s o optional MERGE ;

: MEET-ALL ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      ^clause bool -- )
   {: plan scope:^ list:^ where:^ optional:bool :}
   list VEC:COUNT 0 ?do
      plan scope list i VEC:AT where optional MEET
   loop ;

\ The occurrences joined into one binding per variable, their conditions
\ to where, with room for n more.
: JOINS ( ^plan ^VEC:vector<binding> ^clause n
      -- ^VEC:vector<binding> )
   {: plan list:^ where:^ more:n :}
   plan list VEC:COUNT more + NEW-BINDINGS {: scope:^ :}
   plan scope list where false MEET-ALL scope ;

\ The triple's subject, predicate or object.
: PART ( ^syntax n n -- n )
   {: state triple:n k:n :}
   k 0= if state triple NODE-A@ exit then
   k 1 = if state triple NODE-B@ exit then
   state triple NODE-C@ ;

\ How many of the triple's parts are variables.
: TRIPLE-VARS ( ^syntax n -- n )
   {: state triple:n :}
   0 3 0 do state state triple i PART VARIABLE? if 1+ then loop ;

\ A leaf of the slot under the alias.
: SLOT-SQL ( ^plan slot str -- ^rel )
   {: plan sl alias:str :} plan NEW-SQL {: v:^ :} v sl alias +SLOT-SQL v ;

: TERM-SAME? ( ^plan n str -- bool )
   {: plan node:n t:str :} plan node TERM-JSON t STR:= ;

\ Whether a member of the list of IRI nodes is the term.
: LISTED? ( ^plan n str -- bool )
   {: plan list:n t:str :}
   list begin dup 0<> while
      {: each:n :}
      plan plan TREE each NODE-A@ t TERM-SAME? if true exit then
      plan TREE each NODE-B@
   repeat drop false ;

\ Whether the slot holds a predicate outside the list: any column, or a
\ term not in it.
: OUTSIDE? ( ^plan n slot -- bool )
   {: plan list:n sl :}
   sl MATCH slot
      column OF 2drop 2drop 2drop drop true ENDOF
      term OF {: t:str :} plan list t LISTED? 0= ENDOF
   ;MATCH ;

\ The IRIs of !(...)'s members of one direction, `^p` giving p.
: MEMBERS ( ^syntax n bool -- n )
   {: state list:n inverse:bool :}
   0 list begin dup 0<> while
      {: each:n :}
      state each NODE-A@ {: m:n :}
      state m s" ^" OPERATOR? inverse xor 0= if
         inverse if state m NODE-A@ else m then
         state swap rot CONS
      then
      state each NODE-B@
   repeat drop ;

\ The key set the key names.
: KEY-SET@ ( ^plan ^key -- ^key-set )
   {: plan k:^ :}
   plan PLAN-STORE @ STORE-KEYS @ k KEY-SET @ VEC:AT ;

\ The buffer holds a headed IRI's name.
: TERM-NAME ( ^syntax n ^VEC:vector<u8> -- str bool )
   {: state node:n buf:^ :}
   state node NODE-K N-IRI = if
      state node NODE-C@ 0= if state node TEXT$ true exit then
      buf 0 VEC:RESIZE
      state node HEAD$ buf VEC:APPEND state node TEXT$ buf VEC:APPEND
      buf VEC:BYTES true exit
   then
   state node NODE-K N-LITERAL <> if s" " false exit then
   state node TEXT$ state node NODE-DATATYPE$
   s" http://www.w3.org/2001/XMLSchema#string" STR:= ;

\ The constant's key set name (an IRI's whole text, headed if headed, or a
\ plain xsd:string's lexical form) until the next call, and whether it has one.
: KEY-NAME ( ^plan n -- str bool )
   {: plan node:n :}
   plan TREE node plan PLAN-KEY-NAME @ TERM-NAME ;

\ Runs the quotation on each IRI and literal node of the query.
: EACH-TERM ( ^syntax [ n -- ] -- )
   {: state each :}
   state SYNTAX-INTERNS {: table:^ :}
   table INTERNS-SLOTS @ {: slots :}
   slots NULL-PTR = if exit then
   table INTERNS-MASK @ 1+ 0 ?do
      slots i ENTRY LE:U32@ {: node:n :}
      node 0<> if node each execute then
   loop ;

\ Runs the quotation on each constant's name (TERM-NAME), valid until the
\ next, then frees the terms' table: resets work, where a compile frames.
: TERM-NAMES ( ^syntax [ str -- ] -- )
   {: state named :}
   state SYNTAX-WORK @ {: work:^ :}
   work ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   state [: state swap buf TERM-NAME if named execute else drop then ;]
   EACH-TERM
   work ARENA:RESET ;

\ Whether the node is a constant the key's set lists.
: LISTED-KEY? ( ^plan n ^key -- bool )
   {: plan node:n k:^ :}
   plan node KEY-NAME {: name:str has:bool :}
   has 0= if false exit then
   plan k KEY-SET@ name SET-LISTS? ;

\ Whether a constant of the pattern fits the slot: a column whose shape
\ holds it and whose key set, if it has a key, lists it; or the slot's
\ own term; a predicate !(...) of IRIs, a slot outside them.
: FITS? ( ^plan n slot -- bool )
   {: plan node:n sl :}
   plan TREE node NEGATED? if
      plan plan TREE node NODE-A@ sl OUTSIDE? exit
   then
   sl MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :}
         plan shape plan node NODE-KNOWN HOLDS?
         k MATCH nullable
            none OF ENDOF
            some OF {: key:^ :} plan node key LISTED-KEY? and ENDOF
         ;MATCH
      ENDOF
      term OF {: t:str :} plan node t TERM-SAME? ENDOF
   ;MATCH ;

: GRAPH-FITS? ( ^plan ^source -- bool )
   {: plan src:^ :}
   src SOURCE-ORIGIN @ ORIGIN-GRAPH @ plan PLAN-GRAPH @ STR:= ;

\ The part of the triple holding its kind'th variable.
: VAR-PART ( ^syntax n n -- n )
   {: state triple:n kind:n :}
   0 3 0 do
      state state triple i PART VARIABLE? if
         dup kind = if drop i unloop exit then 1+
      then
   loop drop -1 ;

\ The shape and term choice c gives the item's kind'th column: a derived
\ table's own, else its source's slot at the triple's part.
: KIND@ ( ^plan ^item ^choice n -- n str )
   {: plan it:^ c:^ kind:n :}
   c CHOICE-SOURCE @ 0< if
      it ITEM-COLUMNS @ kind VEC:AT {: b:^ :}
      b BINDING-SHAPE @ b BINDING-TERM @ exit
   then
   plan c CHOICE-SOURCE @ SOURCE@
   plan TREE it ITEM-NODE @ kind VAR-PART SLOT@ SLOT-KIND ;

\ Whether every column of column k's variable can meet it under choice c.
: MEETS? ( ^plan ^item ^choice n -- bool )
   {: plan it:^ c:^ k:n :}
   it ITEM-COLUMNS @ {: cols:^ :}
   cols k VEC:AT BINDING-VAR @ {: var:n :}
   plan it c k KIND@ {: y:n t:str :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ var = if
         plan plan it c i KIND@ y t KINDS-COMPATIBLE? 0= if
            false unloop exit
         then
      then
   loop true ;

\ Whether a variable repeated in the item's columns meets itself under
\ choice c.
: CONSISTENT? ( ^plan ^item ^choice -- bool )
   {: plan it:^ c:^ :}
   it ITEM-COLUMNS @ VEC:COUNT 0 ?do
      plan it c i MEETS? 0= if false unloop exit then
   loop true ;

\ Whether the substitution binds the variable always to a term shape y and
\ term t cannot hold.
: CLASHES? ( ^plan n n str -- bool )
   {: plan var:n y:n t:str :}
   plan plan PLAN-OUTER @ var LOOKUP {: o:^ :}
   o NULL-PTR = if false exit then
   o BINDING-ALWAYS @
   plan o BINDING-SHAPE @ o BINDING-TERM @ y t KINDS-COMPATIBLE? 0= and ;

: SUBSTITUTABLE? ( ^plan ^item ^choice -- bool )
   {: plan it:^ c:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan cols i VEC:AT BINDING-VAR @ plan it c i KIND@ CLASHES? if
         false unloop exit
      then
   loop true ;

\ The item's choice of source k, alive.
: NEW-CHOICE ( ^item n -- ^choice )
   {: it:^ k:n :}
   it ITEM-CHOICES @ VEC:PUSH {: c:^ :}
   k c CHOICE-SOURCE ! true c CHOICE-ALIVE ! c ;

\ The triple's variables by part, each bound always.
: TRIPLE-COLUMNS ( ^plan n -- ^VEC:vector<binding> )
   {: plan triple:n :}
   plan TREE {: state :}
   plan state triple TRIPLE-VARS NEW-BINDINGS {: cols:^ :}
   3 0 do
      state triple i PART {: node:n :}
      state node VARIABLE? if
         cols plan node VAR GENERIC plan PLAN-EMPTY @ s" " BIND
      then
   loop cols ;

\ Whether source k holds triple n's graph and every constant part.
: HOLDS-TRIPLE? ( ^plan n n -- bool )
   {: plan triple:n k:n :}
   plan k SOURCE@ {: src:^ :}
   plan src GRAPH-FITS? 0= if false exit then
   plan TREE {: state :}
   3 0 do
      state triple i PART {: node:n :}
      state node VARIABLE? 0= if
         plan node src i SLOT@ FITS? 0= if false unloop exit then
      then
   loop true ;

\ Whether source k holds the item's triple's graph and every constant part.
: TRIPLE-FITS? ( ^plan ^item n -- bool )
   {: plan it:^ k:n :} plan it ITEM-NODE @ k HOLDS-TRIPLE? ;

\ The number of the list's records from lo to before hi that fit the
\ triple.
: FITTING ( ^plan ^item ^VEC:vector<n> n n -- n )
   {: plan it:^ list:^ lo:n hi:n :}
   0 hi lo ?do
      plan it list i VEC:AT @ TRIPLE-FITS? if 1+ then
   loop ;

\ Adds source k as the triple's choice when it fits.
: TRIPLE-CHOICE ( ^plan ^item n -- )
   {: plan it:^ k:n :}
   plan it k TRIPLE-FITS? 0= if exit then
   it ITEM-NODE @ {: triple:n :}
   it ITEM-COLUMNS @ NULL-PTR = if
      plan triple TRIPLE-COLUMNS it ITEM-COLUMNS !
   then
   it k NEW-CHOICE {: c:^ :}
   plan it c CONSISTENT? plan it c SUBSTITUTABLE? and c CHOICE-ALIVE ! ;

\ Pushes an item of the node, counting no read.
: PUSH-ITEM ( ^plan ^VEC:vector<item> n -- ^item )
   {: plan items:^ node:n :}
   items VEC:PUSH {: it:^ :}
   node it ITEM-NODE ! 0 it ITEM-DATA ! 0 it ITEM-MODE !
   NULL-PTR it ITEM-COLUMNS !
   plan PLAN-GRAPH @ it ITEM-GRAPH !
   NULL-PTR it ITEM-BRANCHES ! NULL-PTR it ITEM-UNION-ITEM !
   NULL-PTR it ITEM-COLLECTED !
   NULL-PTR it ITEM-UNION-TABLE ! NULL-PTR it ITEM-WHERE !
   NULL-PTR it ITEM-JOINED ! NULL-PTR it ITEM-UNION-COLUMNS !
   NULL-PTR it ITEM-PROBES ! NULL-PTR it ITEM-APART !
   plan AL 0 [type] choice VEC:NEW it ITEM-CHOICES ! it ;

: NEW-ITEM ( ^plan ^VEC:vector<item> n -- ^item )
   {: plan items:^ node:n :}
   plan +READ plan items node PUSH-ITEM ;

\ Whether the merge of a's run ending before at and b's ending before bt
\ takes a's k-th record before b's m-th.
: FIRST? ( ^VEC:vector<n> n n ^VEC:vector<n> n n -- bool )
   {: a:^ k:n at:n b:^ m:n bt:n :}
   m bt = if true exit then
   k at = if false exit then
   a k VEC:AT @ b m VEC:AT @ < ;

\ Tries a's records from af to before at and b's from bf to before bt, two
\ runs in record order, merged.
: TRY-MERGED ( ^plan ^item ^VEC:vector<n> n n ^VEC:vector<n> n n -- )
   {: plan it:^ a:^ af:n at:n b:^ bf:n bt:n :}
   at af - bt bf - + {: n:n :}
   plan it a af at FITTING plan it b bf bt FITTING + {: fit:n :}
   plan fit +CANDIDATES
   it ITEM-CHOICES @ fit VEC:RESERVE
   af n 0 ?do
      {: k:n :}
      bf af + i + k - {: m:n :}
      a k at b m bt FIRST? if
         plan it a k VEC:AT @ TRIPLE-CHOICE k 1+
      else
         plan it b m VEC:AT @ TRIPLE-CHOICE k
      then
   loop drop ;

\ Tries the records whose `p` can be the IRI: its term's run of the store's
\ terms, and the columns.
: TRY-IRI ( ^plan ^item n -- )
   {: plan it:^ node:n :}
   plan PLAN-STORE @ {: st:^ :}
   st STORE-TERMS @ {: terms:^ :}
   st STORE-COLUMNS @ {: columns:^ :}
   plan node TERM-JSON {: t:str :}
   0 terms VEC:COUNT [: terms swap VEC:AT @ st swap P-TEXT t STR:< ;]
   SORT:PARTITION-POINT {: lo:n :}
   lo terms VEC:COUNT [: terms swap VEC:AT @ st swap P-TEXT t STR:= ;]
   SORT:PARTITION-POINT {: hi:n :}
   plan it terms lo hi columns 0 columns VEC:COUNT TRY-MERGED ;

: TRIPLE-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ triple:n :}
   plan items triple NEW-ITEM {: it:^ :}
   plan TREE {: state :}
   state triple NODE-B@ {: p:n :}
   state p NODE-K N-IRI = if plan it p TRY-IRI exit then
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT {: n:n :}
   0 n 0 ?do plan it i TRIPLE-FITS? if 1+ then loop {: fit:n :}
   plan fit +CANDIDATES
   it ITEM-CHOICES @ fit VEC:RESERVE
   n 0 ?do plan it i TRIPLE-CHOICE loop ;

\ A joined derived table with its columns, the item's one choice.
: CHILD-ITEM ( ^plan ^VEC:vector<item> ^rel ^VEC:vector<binding> bool
      -- )
   {: plan items:^ t:^ cols:^ empty:bool :}
   plan items 0 NEW-ITEM {: it:^ :}
   t it ITEM-TABLE ! cols it ITEM-COLUMNS !
   empty 0= it -1 NEW-CHOICE CHOICE-ALIVE ! ;

: LIVE-COUNT ( ^item -- n )
   ITEM-CHOICES @ {: cs:^ :}
   0 cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if 1+ then
   loop ;

\ An index list is NULL-PTR until its first push, which makes it.
: INDEXES ( -- ^VEC:vector<n> ) NULL-PTR ;

: +INDEX-IN ( ^ALLOC:allocator ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: al:^ list:^ k:n :}
   list NULL-PTR = if al 0 [type] n VEC:NEW else list then
   {: out:^ :} k out VEC:PUSH ! out ;

: +INDEX ( ^plan ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan list:^ k:n :} plan AL list k +INDEX-IN ;

: +WORK-INDEX ( ^plan ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan list:^ k:n :} plan WORK-AL list k +INDEX-IN ;

: INDEXED? ( ^VEC:vector<n> n -- bool )
   {: list:^ k:n :}
   list LEN 0 ?do
      list i VEC:AT @ k = if true unloop exit then
   loop false ;

\ A kind as KIND@ answers it: a shape, then a term where KNOWN.
STRUCTURE kind-key DERIVE addr
   FIELD shape n
   FIELD term str
;STRUCTURE

\ A kind a site's choices take, how many of them are live, and the site's
\ place in its domain's sites.
STRUCTURE tally DERIVE addr
   FIELD kind kind-key
   FIELD live n
   FIELD place n
;STRUCTURE

\ A variable, its sites, and their tallies ordered by KEY<, then site.
STRUCTURE domain DERIVE addr
   FIELD var n
   FIELD sites ^VEC:vector<n>
   FIELD queued bool
   FIELD holdings ^VEC:vector<^tally>
;STRUCTURE

\ Where an item binds a variable always, its kind'th column: held, a tally
\ per kind, and sorted, the item's choice numbers, both ascending by KEY<.
STRUCTURE site DERIVE addr
   FIELD item ^item
   FIELD kind n
   FIELD first n  \ the item's first site; an item's sites are consecutive
   FIELD domain n
   FIELD held ^VEC:vector<tally>
   FIELD index ^VEC:vector<n>  \ each choice's tally's index in held
   FIELD sorted ^VEC:vector<n>
;STRUCTURE

\ The queue's domains from head on are unswept; keys is CLASSIFY's scratch.
STRUCTURE pruning DERIVE addr
   FIELD plan ^plan
   FIELD sites ^VEC:vector<site>
   FIELD domains ^VEC:vector<domain>
   FIELD queue ^VEC:vector<n>
   FIELD head n
   FIELD keys ^VEC:vector<kind-key>
;STRUCTURE

: SITE@ ( ^pruning n -- ^site )
   {: w:^ k:n :} w PRUNING-SITES @ k VEC:AT ;

: DOMAIN@ ( ^pruning n -- ^domain )
   {: w:^ k:n :} w PRUNING-DOMAINS @ k VEC:AT ;

: NEW-PRUNING ( ^plan -- ^pruning )
   {: plan :}
   plan WORK-AL {: al:^ :}
   al [type] pruning ALLOC:NEW {: w:^ :}
   plan w PRUNING-PLAN !
   al 0 [type] site VEC:NEW w PRUNING-SITES !
   al 0 [type] domain VEC:NEW w PRUNING-DOMAINS ! w ;

\ The index of the variable's domain, new on its first use.
: DOMAIN-OF ( ^pruning n -- n )
   {: w:^ var:n :}
   w PRUNING-DOMAINS @ {: ds:^ :}
   ds VEC:COUNT {: k:n :}
   k 0 ?do
      ds i VEC:AT DOMAIN-VAR @ var = if i unloop exit then
   loop
   ds VEC:PUSH {: d:^ :}
   var d DOMAIN-VAR ! k ;

: +SITE ( ^pruning ^item n n n -- )
   {: w:^ it:^ kind:n var:n first:n :}
   w PRUNING-SITES @ {: sites:^ :}
   w var DOMAIN-OF {: d:n :}
   w d DOMAIN@ {: dom:^ :}
   w PRUNING-PLAN @ dom DOMAIN-SITES @ sites VEC:COUNT +WORK-INDEX
   dom DOMAIN-SITES !
   sites VEC:PUSH {: s:^ :}
   it s SITE-ITEM ! kind s SITE-KIND ! first s SITE-FIRST !
   d s SITE-DOMAIN ! ;

: +SITES ( ^pruning ^item -- )
   {: w:^ it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0= if exit then
   w PRUNING-SITES @ VEC:COUNT {: first:n :}
   it ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      b BINDING-ALWAYS @ if w it i b BINDING-VAR @ first +SITE then
   loop ;

: SHARED? ( ^pruning ^site -- bool )
   {: w:^ s:^ :}
   w s SITE-DOMAIN @ DOMAIN@ DOMAIN-SITES @ LEN 1 > ;

\ The most choices a shared site's item has.
: MOST-SHARED ( ^pruning -- n )
   {: w:^ :}
   0 w PRUNING-SITES @ VEC:COUNT 0 ?do
      w i SITE@ {: s:^ :}
      w s SHARED? if s SITE-ITEM @ ITEM-CHOICES @ VEC:COUNT max then
   loop ;

: +SCRATCH ( ^pruning -- )
   {: w:^ :}
   w PRUNING-PLAN @ WORK-AL {: al:^ :}
   w MOST-SHARED {: len:n :}
   al len [type] kind-key VEC:NEW w PRUNING-KEYS ! ;

: KEY@ ( ^kind-key -- n str )
   {: k:^ :} k KIND-KEY-SHAPE @ k KIND-KEY-TERM @ ;

: KEY! ( ^kind-key n str -- )
   {: k:^ y:n s:str :} y k KIND-KEY-SHAPE ! s k KIND-KEY-TERM ! ;

: KEY< ( n str n str -- bool )
   {: x:n s:str y:n t:str :}
   x y <> if x y < exit then
   s t STR:< ;

\ Whether choice a's key sorts before choice b's.
: ORDER< ( ^VEC:vector<kind-key> n n -- bool )
   {: keys:^ a:n b:n :}
   keys a VEC:AT KEY@ keys b VEC:AT KEY@ KEY< ;

\ Fills keys with each choice's kind and makes the site's sorted;
\ answers the choice count.
: SORT-KEYS ( ^pruning ^site -- n )
   {: w:^ s:^ :}
   w PRUNING-PLAN @ {: plan :}
   s SITE-ITEM @ {: it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT {: len:n :}
   w PRUNING-KEYS @ {: keys:^ :}
   plan WORK-AL len [type] n VEC:NEW {: sorted:^ :}
   sorted s SITE-SORTED !
   len 0 ?do
      keys i VEC:AT plan it cs i VEC:AT s SITE-KIND @ KIND@ KEY!
      i sorted i VEC:AT !
   loop
   sorted 0 VEC:AT len [: keys -rot ORDER< ;] SORT:SORT!
   len ;

\ Whether the j'th choice in the site's sorted starts a run of equal keys.
: RUN-START? ( ^pruning ^site n -- bool )
   {: w:^ s:^ j:n :}
   j 0= if true exit then
   s SITE-SORTED @ {: sorted:^ :}
   w PRUNING-KEYS @ sorted j 1- VEC:AT @ sorted j VEC:AT @ ORDER< ;

: CLASSIFY ( ^pruning ^site -- )
   {: w:^ s:^ :}
   w s SORT-KEYS {: len:n :}
   0 len 0 ?do w s i RUN-START? if 1+ then loop {: runs:n :}
   w PRUNING-PLAN @ WORK-AL {: al:^ :}
   al runs [type] tally VEC:NEW {: held:^ :}
   al len [type] n VEC:NEW {: index:^ :}
   held s SITE-HELD ! index s SITE-INDEX !
   w PRUNING-KEYS @ {: keys:^ :}
   s SITE-SORTED @ {: sorted:^ :}
   -1 len 0 ?do
      sorted i VEC:AT @ {: ch:n :}
      w s i RUN-START? if
         1+ dup held swap VEC:AT {: t:^ :}
         t TALLY-KIND keys ch VEC:AT KEY@ KEY!
      then
      dup index ch VEC:AT !
   loop drop ;

: COUNT-LIVE ( ^pruning ^site -- )
   {: w:^ s:^ :}
   s SITE-ITEM @ ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if
         1 s SITE-HELD @ s SITE-INDEX @ i VEC:AT @ VEC:AT TALLY-LIVE +!
      then
   loop ;

: EACH-SHARED ( ^pruning [ ^pruning ^site -- ] -- )
   {: w:^ q :}
   w PRUNING-SITES @ VEC:COUNT 0 ?do
      w w i SITE@ SHARED? if w w i SITE@ q execute then
   loop ;

: ENQUEUE ( ^pruning n -- )
   {: w:^ k:n :}
   w k DOMAIN@ {: d:^ :}
   d DOMAIN-QUEUED @ if exit then
   true d DOMAIN-QUEUED !
   w PRUNING-PLAN @ w PRUNING-QUEUE @ k +WORK-INDEX
   w PRUNING-QUEUE ! ;

\ Whether a live kind of the site is compatible with the key.
: SITE-SUPPORTS? ( ^pruning ^site n str -- bool )
   {: w:^ s:^ y:n t:str :}
   s SITE-HELD @ {: held:^ :}
   held VEC:COUNT 0 ?do
      held i VEC:AT {: o:^ :}
      o TALLY-LIVE @ 0<> if
         w PRUNING-PLAN @ o TALLY-KIND KEY@ y t KINDS-COMPATIBLE? if
            true unloop exit
         then
      then
   loop false ;

\ Counts choice ch out of the site.
: LOSE ( ^pruning ^site n -- )
   {: w:^ s:^ ch:n :}
   s SITE-HELD @ s SITE-INDEX @ ch VEC:AT @ VEC:AT TALLY-LIVE {: live:^ :}
   -1 live +!
   live @ 0= if w s SITE-DOMAIN @ ENQUEUE then ;

\ Kills choice ch of the site's item.
: KILL ( ^pruning ^site n -- )
   {: w:^ s:^ ch:n :}
   s SITE-ITEM @ {: it:^ :}
   false it ITEM-CHOICES @ ch VEC:AT CHOICE-ALIVE !
   w PRUNING-SITES @ VEC:COUNT s SITE-FIRST @ ?do
      w i SITE@ {: o:^ :}
      o SITE-ITEM @ it <> if unloop exit then
      w o SHARED? if w o ch LOSE then
   loop ;

\ The tally of the j'th choice in the site's sorted.
: SORTED-TALLY ( ^site n -- ^tally )
   {: s:^ j:n :}
   s SITE-HELD @ s SITE-INDEX @ s SITE-SORTED @ j VEC:AT @ VEC:AT @ VEC:AT ;

\ Kills the tally's live choices by walking their run in the site's
\ sorted, found by binary search.
: KILL-AT ( ^pruning ^site ^tally -- )
   {: w:^ s:^ t:^ :}
   t TALLY-LIVE @ 0= if exit then
   s SITE-ITEM @ ITEM-CHOICES @ {: cs:^ :}
   s SITE-SORTED @ {: sorted:^ :}
   t TALLY-KIND KEY@ {: y:n u:str :}
   sorted VEC:COUNT {: len:n :}
   0 len [: s swap SORTED-TALLY TALLY-KIND KEY@ y u KEY< ;]
   SORT:PARTITION-POINT
   len swap ?do
      s i SORTED-TALLY t <> if unloop exit then
      sorted i VEC:AT @ {: ch:n :}
      cs ch VEC:AT CHOICE-ALIVE @ if w s ch KILL then
   loop ;

: NTH-SITE ( ^pruning ^domain n -- ^site )
   {: w:^ d:^ k:n :} w d DOMAIN-SITES @ k VEC:AT @ SITE@ ;

\ Puts the k'th site's tallies into hs from j; answers the index after them.
: +SITE-TALLIES ( ^site n ^VEC:vector<^tally> n -- n )
   {: s:^ k:n hs:^ j:n :}
   s SITE-HELD @ {: held:^ :}
   held VEC:COUNT 0 ?do
      held i VEC:AT {: t:^ :}
      k t TALLY-PLACE ! t hs j i + VEC:AT !
   loop j held VEC:COUNT + ;

\ Fills hs with the sites' helds in site order, and b with their runs'
\ starts and then hs's count.
: +RUNS ( ^pruning ^domain ^VEC:vector<^tally> ^VEC:vector<n> -- )
   {: w:^ d:^ hs:^ b:^ :}
   d DOMAIN-SITES @ LEN {: len:n :}
   0 len 0 ?do
      dup b i VEC:AT ! {: j:n :}
      w d i NTH-SITE i hs j +SITE-TALLIES
   loop b len VEC:AT ! ;

: TALLY< ( ^tally ^tally -- bool )
   {: a:^ b:^ :} a TALLY-KIND KEY@ b TALLY-KIND KEY@ KEY< ;

\ Whether the merge of src's runs [i, mid) and [j, hi) takes i next.
: TAKE-LEFT? ( ^VEC:vector<^tally> n n n n -- bool )
   {: src:^ i:n mid:n j:n hi:n :}
   i mid < 0= if false exit then
   j hi < 0= if true exit then
   src j VEC:AT @ src i VEC:AT @ TALLY< 0= ;

\ Merges src's runs [lo, mid) and [mid, hi) into dst from lo.
: MERGE-RUNS ( ^VEC:vector<^tally> ^VEC:vector<^tally> n n n -- )
   {: src:^ dst:^ lo:n mid:n hi:n :}
   lo mid hi lo ?do
      2dup {: a:n c:n :}
      src a mid c hi TAKE-LEFT? if
         src a VEC:AT @ dst i VEC:AT ! swap 1+ swap
      else
         src c VEC:AT @ dst i VEC:AT ! 1+
      then
   loop 2drop ;

\ Merges the r runs b bounds in pairs from src into dst, an odd last run
\ as is; makes b the merged runs' bounds and answers their count.
: MERGE-PASS ( ^VEC:vector<n> n ^VEC:vector<^tally>
      ^VEC:vector<^tally> -- n )
   {: b:^ r:n src:^ dst:^ :}
   r 1+ 2 / {: half:n :}
   half 0 ?do
      b i 2 * VEC:AT @ {: lo:n :}
      b i 2 * 1+ VEC:AT @ {: mid:n :}
      b i 2 * 2 + r min VEC:AT @ {: hi:n :}
      src dst lo mid hi MERGE-RUNS
      lo b i VEC:AT !
   loop
   b r VEC:AT @ b half VEC:AT ! half ;

\ Merges the r runs b bounds, from src and dst in turn; answers the one
\ holding them merged.
: MERGE-ALL ( ^VEC:vector<n> n ^VEC:vector<^tally>
      ^VEC:vector<^tally> -- ^VEC:vector<^tally> )
   {: b:^ r:n src:^ dst:^ :}
   r 2 < if src exit then
   b b r src dst MERGE-PASS dst src RECURSE ;

\ Merges the sites' helds once, the left run first on equal keys: held
\ never changes after CLASSIFY.
: +HOLDINGS ( ^pruning ^domain -- )
   {: w:^ d:^ :}
   d DOMAIN-SITES @ LEN {: len:n :}
   0 len 0 ?do w d i NTH-SITE SITE-HELD @ VEC:COUNT + loop {: all:n :}
   w PRUNING-PLAN @ {: plan :}
   plan WORK-AL all [type] ^tally VEC:NEW {: hs:^ :}
   hs d DOMAIN-HOLDINGS !
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL len 1+ [type] n VEC:NEW {: b:^ :}
   plan WORK-AL all [type] ^tally VEC:NEW {: tmp:^ :}
   w d hs b +RUNS
   b len hs tmp MERGE-ALL tmp = if
      all 0 ?do tmp i VEC:AT @ hs i VEC:AT ! loop
   then work mark ARENA:CUT ;

: +SHARED-HOLDINGS ( ^pruning -- )
   {: w:^ :}
   w PRUNING-DOMAINS @ {: ds:^ :}
   ds VEC:COUNT 0 ?do
      ds i VEC:AT {: d:^ :}
      d DOMAIN-SITES @ LEN 1 > if w d +HOLDINGS then
   loop ;

\ The end of the run of equal keys in hs that starts at lo.
: SAME-KEY-END ( ^VEC:vector<^tally> n -- n )
   {: hs:^ lo:n :}
   hs lo VEC:AT @ TALLY-KIND KEY@ {: y:n t:str :}
   hs VEC:COUNT lo 1+ ?do
      y t hs i VEC:AT @ TALLY-KIND KEY@ KEY< if i unloop exit then
   loop hs VEC:COUNT ;

: RUN-LIVE ( ^VEC:vector<^tally> n n -- n )
   {: hs:^ lo:n hi:n :}
   0 hi lo ?do hs i VEC:AT @ TALLY-LIVE @ 0<> if 1+ then loop ;

\ The k'th site's tally in the run [j, hi) of hs when the run starts with it,
\ else NULL-PTR.
: RUN-TALLY ( ^VEC:vector<^tally> n n n -- ^tally )
   {: hs:^ j:n hi:n k:n :}
   j hi < 0= if NULL-PTR exit then
   hs j VEC:AT @ {: t:^ :}
   t TALLY-PLACE @ k = if t else NULL-PTR then ;

\ Whether the k'th site has no live tally of the key (u, else NULL-PTR) and
\ no live kind compatible with it.
: LACKS? ( ^pruning ^domain ^tally n n str -- bool )
   {: w:^ d:^ u:^ k:n y:n t:str :}
   u NULL-PTR <> if u TALLY-LIVE @ 0<> if false exit then then
   w w d k NTH-SITE y t SITE-SUPPORTS? 0= ;

: UNSUPPORTED? ( ^pruning ^domain n n -- bool )
   {: w:^ d:^ lo:n hi:n :}
   d DOMAIN-HOLDINGS @ {: hs:^ :}
   hs lo VEC:AT @ TALLY-KIND KEY@ {: y:n t:str :}
   lo d DOMAIN-SITES @ LEN 0 ?do
      {: j:n :} hs j hi i RUN-TALLY {: u:^ :}
      w d u i y t LACKS? if true unloop exit then
      u NULL-PTR <> if j 1+ else j then
   loop drop false ;

: KILL-RUN ( ^pruning ^domain n n -- )
   {: w:^ d:^ lo:n hi:n :}
   hi lo ?do
      d DOMAIN-HOLDINGS @ i VEC:AT @ {: u:^ :}
      w w d u TALLY-PLACE @ NTH-SITE u KILL-AT
   loop ;

\ A key live at every site supports itself.
: SWEEP-RUN ( ^pruning ^domain n n -- )
   {: w:^ d:^ lo:n hi:n :}
   d DOMAIN-HOLDINGS @ lo hi RUN-LIVE {: live:n :}
   live 0= live d DOMAIN-SITES @ LEN = or if exit then
   w d lo hi UNSUPPORTED? if w d lo hi KILL-RUN then ;

\ Kills the choices giving the variable an unsupported kind, judging each
\ key once; a kill that ends a live count requeues d, so d is judged again.
: SWEEP ( ^pruning ^domain -- )
   {: w:^ d:^ :}
   false d DOMAIN-QUEUED !
   d DOMAIN-HOLDINGS @ {: hs:^ :}
   0 begin dup hs VEC:COUNT < while
      hs over SAME-KEY-END {: lo:n hi:n :} w d lo hi SWEEP-RUN hi
   repeat drop ;

: DRAIN ( ^pruning -- )
   {: w:^ :}
   begin w PRUNING-HEAD @ w PRUNING-QUEUE @ LEN < while
      w PRUNING-QUEUE @ w PRUNING-HEAD @ VEC:AT @ {: k:n :}
      w w k DOMAIN@ SWEEP
      1 w PRUNING-HEAD +!
   repeat ;

\ Runs q on each item, then on each given item; given may be NULL-PTR.
: EACH-ITEM ( ^VEC:vector<item> ^VEC:vector<item> [ ^item -- ] -- )
   {: items:^ given:^ q :}
   items VEC:COUNT 0 ?do items i VEC:AT q execute loop
   given LEN 0 ?do given i VEC:AT q execute loop ;

\ Kills each choice another item, given ones included, cannot support,
\ until none changes; its scratch lives in the work arena until it
\ returns.
: PRUNE ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- )
   {: plan items:^ given:^ :}
   items VEC:COUNT given LEN + 2 < if exit then
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan NEW-PRUNING {: w:^ :}
   items given [: w swap +SITES ;] EACH-ITEM
   w +SCRATCH
   w [: CLASSIFY ;] EACH-SHARED
   w [: COUNT-LIVE ;] EACH-SHARED
   w +SHARED-HOLDINGS
   w [: SITE-DOMAIN @ ENQUEUE ;] EACH-SHARED
   w DRAIN work mark ARENA:CUT ;

\ The description source the choice's record was read from.
: ORIGIN ( ^plan ^choice -- ^origin )
   CHOICE-SOURCE @ SOURCE@ SOURCE-ORIGIN @ ;

\ How many description sources the item's live choices read; one source's
\ are consecutive.
: ORIGIN-COUNT ( ^plan ^item -- n )
   {: plan it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   0 NULL-PTR cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if plan c ORIGIN tuck <> if swap 1+ swap then then
   loop drop ;

\ The records of the item's live choices read from description source
\ origin, in the work arena.
: LIVE-OF ( ^plan ^item ^origin -- ^VEC:vector<n> )
   {: plan it:^ origin:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   INDEXES cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c ORIGIN origin = if
            plan swap c CHOICE-SOURCE @ +WORK-INDEX
         then
      then
   loop ;

\ Whether a joined item has no live choice.
: DEAD? ( ^VEC:vector<item> -- bool )
   {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it ITEM-MODE @ 0= it LIVE-COUNT 0= and if true unloop exit then
   loop false ;

\ b's sql reads spread sp, or the slot keyed by k under alias.
: DESCRIBED ( ^binding ^spread ^key str -- )
   {: b:^ sp:^ k:^ alias:str :}
   sp b BINDING-SPREAD ! k b BINDING-KEY ! alias b BINDING-ALIAS ! ;

\ Binds var into occs (spread sp, key k as al, NULL-PTR none), alone where the
\ substitution binds it always, and meets that; nl: the column may hold NULL.
: OCCUR ( ^plan ^VEC:vector<binding> n n ^rel str ^spread ^key str
      bool ^clause -- )
   {: plan occs:^ var:n shape:n sql:^ t:str sp:^ k:^ al:str nl:bool w:^ :}
   plan plan PLAN-OUTER @ var LOOKUP {: o:^ :}
   o NULL-PTR = if
      occs var shape sql t BIND occs LAST sp k al DESCRIBED
      nl if plan w sql +NEED then exit
   then
   o BINDING-ALWAYS @ if
      plan AL [type] binding ALLOC:NEW dup var shape sql t SET-BINDING
   else occs var shape sql t BIND occs LAST then {: b:^ :}
   b sp k al DESCRIBED
   w NULL-PTR = if exit then
   plan b o w +MEETS 0= nl and
   plan PLAN-CURSORS @ sql o BINDING-SQL @ REL= 0= and
   if plan w sql +NEED then ;

\ Adds to where that b meets the substitution's binding of its variable.
: +OUTER ( ^plan ^binding ^clause -- )
   {: plan b:^ where:^ :}
   plan plan PLAN-OUTER @ b BINDING-VAR @ LOOKUP {: o:^ :}
   o NULL-PTR = if exit then
   plan b o where +MEETS drop ;

\ The column slot's key, none for a term slot.
: SLOT-KEY ( slot -- nullable<key> )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :} k ENDOF
      term OF drop NULLABLE:NONE ENDOF
   ;MATCH ;

\ Whether the slot is a column keyed on column k.
: KEYED-ON? ( slot str -- bool )
   {: sl k:str :}
   sl SLOT-KEY MATCH nullable
      none OF false ENDOF
      some OF {: key:^ :} key KEY-COL @ k STR:= ENDOF
   ;MATCH ;

\ The column slot's `pair`, none for a term slot.
: SLOT-PAIR ( slot -- nullable<pair> )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :} r ENDOF
      term OF drop NULLABLE:NONE ENDOF
   ;MATCH ;

\ Whether slot q has a `pair` on the column slot p is keyed on.
: PAIRED-ON? ( slot slot -- bool )
   {: p q :}
   q SLOT-PAIR MATCH nullable
      none OF false ENDOF
      some OF {: r:^ :} p r PAIR-COL @ KEYED-ON? ENDOF
   ;MATCH ;

\ Appends the constant's keys in the key's set, `E'<keys>'::<type>`.
: +KEY-ARRAY ( ^plan n ^key ^rel -- )
   {: plan node:n k:^ where:^ :}
   plan k KEY-SET@ {: set:^ :}
   plan node KEY-NAME drop {: name:str :}
   where s" E'" +SQL
   where set name KEYS$ +ESCAPED
   where s" '::" +SQL where set KEY-SET-TYPE @ +SQL ;

: +KEY-COL ( ^rel ^key str -- )
   {: where:^ k:^ alias:str :}
   where alias +SQL where s" ." +SQL where k KEY-COL @ +SQL ;

\ Appends `<alias>.<col> = ANY(E'<keys>'::<type>)`, the constant's keys, to
\ where; answers where's length up to the column's end.
: +KEY-MATCH ( ^plan n ^key str ^rel -- n )
   {: plan node:n k:^ alias:str where:^ :}
   where k alias +KEY-COL where SQL-LEN
   where s"  = ANY(" +SQL plan node k where +KEY-ARRAY where s" )" +SQL ;

\ Whether a slot keyed by key in the shape holds constant c through the
\ key: c has a key name (KEY-NAME) and the shape holds it.
: KEY-HOLDS? ( ^plan ^key n n -- bool )
   {: plan key:^ shape:n c:n :}
   key NULL-PTR = if false exit then
   plan c KEY-NAME nip 0= if false exit then
   plan shape plan c NODE-KNOWN HOLDS? ;

\ Whether native binding k holds constant c through its key.
: KEY-FITS? ( ^plan ^binding n -- bool )
   {: plan k:^ c:n :}
   plan k BINDING-KEY @ k BINDING-SHAPE @ c KEY-HOLDS? ;

\ Whether c has a key name or is a term the shape does not hold: a member
\ of an IN list a slot keyed in the shape matches through its keys.
: KEYABLE? ( ^plan n n -- bool )
   {: plan shape:n c:n :}
   plan c KEY-NAME nip if true exit then
   plan shape plan c NODE-KNOWN HOLDS? 0= ;

\ Whether key is a key and each member of the list is KEYABLE? in the
\ shape: a slot keyed by key in the shape matches the list by its keys.
: KEYED-LIST? ( ^plan ^key n n -- bool )
   {: plan key:^ shape:n list:n :}
   key NULL-PTR = if false exit then
   list begin dup 0<> while
      {: each:n :}
      plan shape plan TREE each NODE-A@ KEYABLE? 0= if false exit then
      plan TREE each NODE-B@
   repeat drop true ;

\ Appends constant c's keys in key's set, their array literal's elements,
\ after `,` unless the rel is empty; nothing where KEY-HOLDS? fails.
: +KEYS-OF ( ^plan ^key n n ^rel -- )
   {: plan key:^ shape:n c:n v:^ :}
   plan key shape c KEY-HOLDS? 0= if exit then
   plan key KEY-SET@ plan c KEY-NAME drop KEYS$ {: t:str :}
   t STR:LEN 2 - {: len:n :}
   len 0= if exit then
   v s" ," +SEP v t 1 len STR:SLICE +ESCAPED ;

\ Appends that the slot keyed by key in the shape, under alias, is in the
\ list: `<alias>.<col> = ANY(E'{<keys>}'::<type>)`, `false` for no keys.
: +KEYED-IN ( ^plan ^key n str n ^rel -- )
   {: plan key:^ shape:n alias:str list:n v:^ :}
   plan NEW-SQL {: keys:^ :}
   list begin dup 0<> while
      {: each:n :}
      plan key shape plan TREE each NODE-A@ keys +KEYS-OF
      plan TREE each NODE-B@
   repeat drop
   keys EMPTY? if v s" false" +SQL exit then
   v key alias +KEY-COL v s"  = ANY(E'{" +SQL
   v keys +REL v s" }'::" +SQL
   v plan key KEY-SET@ KEY-SET-TYPE @ +SQL v s" )" +SQL ;

\ Appends to where that the column slot holds none of the IRIs of the
\ predicate !(...), `(col IN (...)) IS NOT TRUE`, nothing for none. A
\ member outside the shape has a NULL `in`, which `IS NOT TRUE` reads as
\ not matched.
: +NOT-IN ( ^plan n slot str ^rel -- )
   {: plan node:n sl alias:str where:^ :}
   plan TREE node NODE-A@ {: list:n :}
   list 0= if exit then
   sl SLOT-KIND {: shape:n t:str :}
   plan shape SHAPE@ SHAPE-IN @ {: f:str :}
   where s" (" +SQL where sl alias +SLOT-SQL where s"  IN (" +SQL
   list begin dup 0<> while
      {: each:n :}
      plan where f plan TREE each NODE-A@ +CALL-TERM
      plan TREE each NODE-B@ dup 0<> if where s" ," +SQL then
   repeat drop where s" )) IS NOT TRUE" +SQL ;

\ Appends to where that the column slot holds the constant, through its
\ key when it has one; for a predicate !(...), a predicate other than its
\ IRIs. Answers where's length up to the end of the column it reads.
: +CONSTANT ( ^plan n slot str ^rel -- n )
   {: plan node:n sl alias:str where:^ :}
   plan TREE node NEGATED? 0= if
      sl SLOT-KEY MATCH nullable
         none OF ENDOF
         some OF {: k:^ :}
            plan node k alias where +KEY-MATCH exit
         ENDOF
      ;MATCH
   then
   sl SLOT-KIND {: shape:n t:str :}
   plan shape SHAPE@ SHAPE-IN @ {: f:str :}
   where sl alias +SLOT-SQL where SQL-LEN {: k:n :}
   plan TREE node NEGATED? 0= if
      where s"  = " +SQL
      plan where f node +CALL-TERM k exit
   then
   where s"  IS NOT NULL" +SQL
   plan TREE node NODE-A@ 0= if k exit then
   where s"  AND " +SQL plan node sl alias where +NOT-IN k ;

\ The constant a column slot holds, to where; a negated one tests the
\ column at the end of where.
: +HELD-CONSTANT ( ^plan n slot str ^clause -- )
   {: plan node:n sl alias:str where:^ :}
   where NULL-PTR = if exit then
   plan NEW-SQL {: v:^ :}
   plan TREE node NEGATED? if
      plan where plan sl alias SLOT-SQL +NEED
      plan node sl alias v +NOT-IN plan where v +CONDITION exit
   then
   plan node sl alias v +CONSTANT {: k:n :} plan where v k +HELD ;

\ Appends the pair match of the predicate IRI's keys under key k and the
\ object constant at slot sl.
: +PAIR-MATCH ( ^plan n n ^key slot ^pair str ^rel -- )
   {: plan pred:n obj:n k:^ sl r:^ alias:str v:^ :}
   sl SLOT-KIND drop {: shape:n :}
   r PAIR-CALL @ {: f:str :}
   v f +SQL v s" (" +SQL v k alias +KEY-COL
   v s" , " +SQL v sl alias +SLOT-SQL
   v s" ) = ANY(" +SQL v f +SQL v s" (" +SQL
   plan pred k v +KEY-ARRAY v s" , " +SQL
   plan v plan shape SHAPE@ SHAPE-IN @ obj +CALL-TERM v s" ))" +SQL ;

\ Adds to where the pair match of the triple's predicate, keyed by k,
\ and its object at slot sl, which drops a NULL of both columns.
: +PAIR-AT ( ^plan n ^key slot str ^clause -- )
   {: plan triple:n k:^ sl alias:str where:^ :}
   plan TREE {: state :}
   plan NEW-SQL {: v:^ :} plan NEW-SQL {: x:^ :}
   x k alias +KEY-COL
   sl SLOT-PAIR MATCH nullable
      none OF ENDOF
      some OF {: r:^ :}
         plan state triple 1 PART state triple 2 PART k sl r alias v
         +PAIR-MATCH
      ENDOF
   ;MATCH
   plan where v x plan sl alias SLOT-SQL +STRICT ;

\ Adds to where the triple's constant predicate and object, at the
\ records' slots that PAIRED? pairs, as one condition.
: +PAIRED ( ^plan n ^VEC:vector<n> str ^clause -- )
   {: plan triple:n recs:^ alias:str where:^ :}
   where NULL-PTR = if exit then
   recs 0 VEC:AT @ {: r:n :}
   plan r 1 RECORD-SLOT SLOT-KEY MATCH nullable
      none OF ENDOF
      some OF {: k:^ :}
         plan triple k plan r 2 RECORD-SLOT alias where +PAIR-AT
      ENDOF
   ;MATCH ;

\ The column slot's key, NULL-PTR for none.
: KEY-OF ( slot -- ^key )
   SLOT-KEY MATCH nullable
      none OF NULL-PTR ENDOF
      some OF ENDOF
   ;MATCH ;

\ A variable's occurrence of the slot under alias to occs, through the
\ slot's key when it has one; a constant a column holds, to where.
: +SLOT ( ^plan n slot str ^VEC:vector<binding> ^clause -- )
   {: plan node:n sl alias:str occs:^ where:^ :}
   sl SLOT-KIND {: shape:n t:str :}
   plan TREE node VARIABLE? if
      plan sl alias SLOT-SQL {: sql:^ :}
      shape -1 >  sl SLOT-NOTNULL? 0=  and {: null:bool :}
      sl KEY-OF {: k:^ :}
      k NULL-PTR = if s" " else alias then {: al:str :}
      plan occs plan node VAR shape sql t NULL-PTR k al null where
      OCCUR exit
   then
   shape -1 > if plan node sl alias where +HELD-CONSTANT then ;

: SLOT-COL ( slot -- str )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :} c ENDOF
      term OF drop s" " ENDOF
   ;MATCH ;

\ Whether two slots of one FROM item are one: a column of one name and
\ shape, or a term of one description source.
: SAME-SLOT? ( slot slot -- bool )
   {: a b :}
   a SLOT-COL b SLOT-COL STR:=
   a SLOT-KIND drop b SLOT-KIND drop = and ;

\ Whether a record of the list has record r's slot k.
: SLOT-LISTED? ( ^plan ^VEC:vector<n> n n -- bool )
   {: plan list:^ r:n k:n :}
   plan r k RECORD-SLOT {: sl :}
   list LEN 0 ?do
      plan list i VEC:AT @ k RECORD-SLOT sl SAME-SLOT? if
         true unloop exit
      then
   loop false ;

\ Of the records, the first of each different slot k: one record is its
\ own, else a list in the work arena.
: DISTINCT-AT ( ^plan ^VEC:vector<n> n -- ^VEC:vector<n> )
   {: plan recs:^ k:n :}
   recs LEN 1 = if recs exit then
   INDEXES recs LEN 0 ?do
      recs i VEC:AT @ {: r:n :}
      {: out:^ :}
      plan out r k SLOT-LISTED? if out
      else plan out r +WORK-INDEX then
   loop ;

\ The form of the records' columns at slot k: their one shape, the root
\ of shapes of one root that differ, else GENERIC.
: COLUMNS-FORM ( ^plan ^VEC:vector<n> n -- n )
   {: plan recs:^ k:n :}
   plan recs 0 k SLOT-SHAPE
   recs LEN 1 ?do
      {: form:n :} plan recs i k SLOT-SHAPE {: y:n :}
      plan form y ONE-ROOT? 0= if GENERIC unloop exit then
      plan form y UNITED
   loop ;

\ The records' columns at slot k under the alias as one value of their
\ form, a leaf: COALESCE of the columns, or of their terms for GENERIC.
: COALESCE-COLUMNS ( ^plan ^VEC:vector<n> n str -- n ^rel )
   {: plan recs:^ k:n alias:str :}
   plan recs k COLUMNS-FORM {: form:n :}
   plan NEW-SQL {: v:^ :}
   v s" COALESCE(" +SQL
   recs LEN 0 ?do
      i 0<> if v s" ," +SQL then
      plan recs i VEC:AT @ k RECORD-SLOT {: sl :}
      form 0< if
         v plan plan recs i k SLOT-SHAPE SHAPE@ SHAPE-OUT @ +SQL
         v s" (" +SQL v sl alias +SLOT-SQL v s" )" +SQL
      else v sl alias +SLOT-SQL then
   loop v s" )" +SQL form v ;

\ Appends to where what one column slot needs for the node: not null for
\ a variable, the constant held otherwise.
: +COLUMN-COND ( ^plan n slot str ^rel -- )
   {: plan node:n sl alias:str where:^ :}
   plan TREE node VARIABLE? if
      where sl alias +SLOT-SQL where s"  IS NOT NULL" +SQL exit
   then
   where s" (" +SQL plan node sl alias where +CONSTANT drop
   where s" )" +SQL ;

\ Adds to where `(c1 OR ...)`, each the need of one of the records'
\ columns at slot k.
: +ANY-COLUMN ( ^plan n ^VEC:vector<n> n str ^clause -- )
   {: plan node:n recs:^ k:n alias:str where:^ :}
   where NULL-PTR = if exit then
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL
   recs LEN 0 ?do
      i 0<> if v s"  OR " +SQL then
      plan recs i VEC:AT @ k RECORD-SLOT {: sl :}
      plan node sl alias v +COLUMN-COND
   loop v s" )" +SQL plan where v +CONDITION ;

\ The list copied where AL allocates.
: KEEP-LIST ( ^plan ^VEC:vector<n> -- ^VEC:vector<n> )
   {: plan list:^ :}
   plan AL list LEN [type] n VEC:NEW {: out:^ :}
   list LEN 0 ?do list i VEC:AT @ out i VEC:AT ! loop out ;

\ Slot k over several columns: a variable binds their COALESCE, and one
\ of them is not null or holds the constant. A spread keeps its own copy
\ of recs, which may be in the work arena.
: +COLUMNS ( ^plan n ^VEC:vector<n> n str ^VEC:vector<binding>
      ^clause -- )
   {: plan node:n recs:^ k:n alias:str occs:^ where:^ :}
   plan TREE node VARIABLE? if
      plan recs k alias COALESCE-COLUMNS {: form:n sql:^ :}
      NULL-PTR form 0< if
         drop plan AL [type] spread ALLOC:NEW {: sp:^ :}
         plan recs KEEP-LIST sp SPREAD-RECS !
         k sp SPREAD-SLOT !
         alias sp SPREAD-ALIAS ! sp
      then {: sp:^ :}
      plan occs plan node VAR form sql s" " sp NULL-PTR s" " false where
      OCCUR
   then
   plan node recs k alias where +ANY-COLUMN ;

\ How many of the triple's variable parts from part first on OCCUR binds
\ into occs: those the substitution does not always bind.
: OCCURRENCES ( ^plan n n -- n )
   {: plan triple:n first:n :}
   plan TREE {: state :}
   0 3 first do
      state triple i PART {: node:n :}
      state node VARIABLE? if
         plan plan PLAN-OUTER @ plan node VAR LOOKUP {: o:^ :}
         o NULL-PTR = if 1+ else o BINDING-ALWAYS @ 0= if 1+ then then
      then
   loop ;

\ Whether the records read the triple's constant IRI predicate and constant
\ object at one slot each, the object's paired on the predicate's key column.
: PAIRED? ( ^plan n ^VEC:vector<n> -- bool )
   {: plan triple:n recs:^ :}
   plan TREE {: state :}
   state state triple 1 PART NODE-K N-IRI <> if false exit then
   state state triple 2 PART VARIABLE? if false exit then
   plan recs 1 DISTINCT-AT LEN 1 <> if false exit then
   plan recs 2 DISTINCT-AT LEN 1 <> if false exit then
   recs 0 VEC:AT @ {: r:n :}
   plan r 1 RECORD-SLOT plan r 2 RECORD-SLOT PAIRED-ON? ;

\ The triple's part k for the records under the alias: one slot where
\ they read one column or term there, else their several columns.
: +PART-SQL ( ^plan n ^VEC:vector<n> n str ^VEC:vector<binding>
      ^clause -- )
   {: plan triple:n recs:^ k:n alias:str occs:^ where:^ :}
   plan TREE triple k PART {: node:n :}
   plan recs k DISTINCT-AT {: cols:^ :}
   cols LEN 1 = if
      plan node plan cols 0 VEC:AT @ k RECORD-SLOT alias occs where
      +SLOT exit
   then plan node cols k alias occs where +COLUMNS ;

\ The triple's slots from part first on for the records, of one description
\ source, under the alias. A paired predicate's condition is its object's.
: SLOTS-SQL ( ^plan n ^VEC:vector<n> str ^VEC:vector<binding>
      ^clause n -- )
   {: plan triple:n recs:^ alias:str occs:^ where:^ first:n :}
   plan triple recs PAIRED? {: paired:bool :}
   3 first do
      paired i 0<> and if
         i 2 = if plan triple recs alias where +PAIRED then
      else plan triple recs i alias occs where +PART-SQL then
   loop ;

: +FROM ( ^rel str str -- )
   {: from:^ item:str alias:str :}
   from s"  CROSS JOIN " +SEP from item +TEXT
   from s"  AS " +TEXT from alias +TEXT ;

: SLOT-UNIQUE? ( slot -- bool )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :} u ENDOF
      term OF drop false ENDOF
   ;MATCH ;

\ Whether the records read part k from one slot.
: ONE-SLOT? ( ^plan ^VEC:vector<n> n -- bool )
   {: plan recs:^ k:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan recs k DISTINCT-AT LEN work mark ARENA:CUT 1 = ;

\ Whether the records read one subject slot, a unique column.
: UNIQUE-SUBJECT? ( ^plan ^VEC:vector<n> -- bool )
   {: plan recs:^ :}
   plan recs 0 ONE-SLOT? 0= if false exit then
   plan recs 0 VEC:AT @ 0 RECORD-SLOT SLOT-UNIQUE? ;

\ Whether the node is an infix expression of the operator.
: INFIX? ( ^syntax n str -- bool )
   {: state node:n op:str :}
   state node NODE-K N-BINARY <> if false exit then
   state node TEXT$ op STR:= ;

: CONSTANT? ( ^syntax n -- bool )
   NODE-K dup N-IRI = swap N-LITERAL = or ;

\ Whether the node is a constant that `=` finds equal to no other term.
: UNTYPED? ( ^plan n -- bool )
   {: plan node:n :}
   plan TREE {: state :}
   state node CONSTANT? 0= if false exit then
   state node NODE-K N-IRI = if true exit then
   state node NODE-B@ 0<> if true exit then
   state node NODE-DATATYPE$ s" http://www.w3.org/2001/XMLSchema#string" STR:= ;

\ Whether the list of expressions is not empty and each is UNTYPED?.
: ALL-UNTYPED? ( ^plan n -- bool )
   {: plan list:n :}
   list 0= if false exit then
   list begin dup 0<> while
      {: each:n :}
      plan plan TREE each NODE-A@ UNTYPED? 0= if false exit then
      plan TREE each NODE-B@
   repeat drop true ;

: HAS-KEY? ( slot -- bool )
   SLOT-KEY MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ Whether +CONSTANT matches a constant of the triple through a key, or
\ PAIRED? pairs it: the records read it from one slot with a key.
: PINS-KEY? ( ^plan n ^VEC:vector<n> -- bool )
   {: plan triple:n recs:^ :}
   plan TREE {: state :}
   3 0 do
      plan state triple i PART KEY-NAME nip
      plan recs i ONE-SLOT? and
      plan recs 0 VEC:AT @ i RECORD-SLOT HAS-KEY? and
      if true unloop exit then
   loop false ;

\ The list of a conjunct of test e, through `&&` alone, that is `v IN
\ (list)`, ALL-UNTYPED? and KEYED-LIST? for key and the shape; 0 for none.
: CONJUNCT-IN ( ^plan n n ^key n -- n )
   {: plan e:n v:n key:^ shape:n :}
   plan TREE {: state :}
   state e s" &&" INFIX? if
      plan state e NODE-A@ v key shape RECURSE
      dup 0<> if exit then drop
      plan state e NODE-B@ v key shape RECURSE exit
   then
   state e s" IN" INFIX? 0= if 0 exit then
   state e NODE-A@ {: a:n :}
   state a VARIABLE? 0= if 0 exit then
   state a v ONE-NAME? 0= if 0 exit then
   state e NODE-B@ {: list:n :}
   plan list ALL-UNTYPED? 0= if 0 exit then
   plan key shape list KEYED-LIST? if list else 0 then ;

\ The list of CONJUNCT-IN in a FILTER of the folding group, 0 for none.
: GROUP-IN ( ^plan n ^key n -- n )
   {: plan v:n key:^ shape:n :}
   plan PLAN-COLLECTED @ {: fs:^ :}
   fs LEN 0 ?do
      plan plan TREE fs i VEC:AT @ NODE-A@ v key shape CONJUNCT-IN
      dup 0<> if unloop exit then drop
   loop 0 ;

\ The part of the triple holding a variable the records read from one
\ slot with a key, and the list GROUP-IN finds for it; -1 and 0 for none.
: KEYED-IN-SLOT ( ^plan n ^VEC:vector<n> -- n n )
   {: plan triple:n recs:^ :}
   plan TREE {: state :}
   3 0 do
      state triple i PART {: v:n :}
      state v VARIABLE? plan recs i ONE-SLOT? and
      plan recs 0 VEC:AT @ i RECORD-SLOT HAS-KEY? and if
         plan recs 0 VEC:AT @ i RECORD-SLOT {: sl :}
         plan v sl KEY-OF sl SLOT-KIND drop GROUP-IN {: list:n :}
         list 0<> if i list unloop exit then
      then
   loop -1 0 ;

\ Whether the triple's subject is a constant the records read from one
\ column.
: PINS-SUBJECT? ( ^plan n ^VEC:vector<n> -- bool )
   {: plan triple:n recs:^ :}
   plan TREE dup triple 0 PART VARIABLE? if false exit then
   plan recs 0 ONE-SLOT? 0= if false exit then
   plan recs 0 VEC:AT @ 0 RECORD-SLOT SLOT-KIND drop -1 > ;

\ Adds to where that `from` holds the triple's constant subject, which
\ makes the source's `unscoped` rows of that subject `from`'s.
: +SUBJECT-EXISTS ( ^plan n ^source ^clause -- )
   {: plan triple:n src:^ where:^ :}
   plan TREE triple 0 PART {: node:n :}
   src SOURCE-S @ @ {: sl :}
   plan sl SLOT-KIND drop SHAPE@ SHAPE-IN @ {: f:str :}
   plan NEW-SQL {: v:^ :}
   v s" EXISTS (SELECT FROM " +SQL
   v src SOURCE-ORIGIN @ ORIGIN-FROM @ +TEXT
   v s"  AS x WHERE " +TEXT v sl s" x" +SLOT-SQL v s"  = " +SQL
   plan v f node +CALL-TERM v s" )" +SQL plan where v +CONDITION ;

\ Adds to where that slot k the records read under alias is a member of
\ the list, its key match, which makes the source's `unscoped` rows
\ `from`'s.
: +SLOT-IN ( ^plan ^VEC:vector<n> n n str ^clause -- )
   {: plan recs:^ k:n list:n alias:str where:^ :}
   plan recs 0 VEC:AT @ k RECORD-SLOT {: sl :}
   sl KEY-OF {: key:^ :}
   plan NEW-SQL {: v:^ :}
   plan key sl SLOT-KIND drop alias list v +KEYED-IN
   plan where v plan sl alias SLOT-SQL NULL-PTR +STRICT ;

\ A triple that reads a FROM item under one alias, and its records.
STRUCTURE reader DERIVE addr
   FIELD triple n
   FIELD recs ^VEC:vector<n>
;STRUCTURE

: +READER ( n ^VEC:vector<n> ^VEC:vector<reader> -- )
   {: triple:n recs:^ rs:^ :}
   rs VEC:PUSH {: r:^ :}
   triple r READER-TRIPLE ! recs r READER-RECS ! ;

\ The triple over the records as the one reader, in the work arena.
: NEW-READERS ( ^plan n ^VEC:vector<n> -- ^VEC:vector<reader> )
   {: plan triple:n recs:^ :}
   plan WORK-AL 0 [type] reader VEC:NEW {: rs:^ :}
   triple recs rs +READER rs ;

\ The first reader the test holds of, else NULL-PTR.
: FIRST-READER ( ^plan ^VEC:vector<reader>
      [ ^plan n ^VEC:vector<n> -- bool ] -- ^reader )
   {: plan rs:^ test :}
   rs VEC:COUNT 0 ?do
      rs i VEC:AT {: r:^ :}
      plan r READER-TRIPLE @ r READER-RECS @ test execute
      if r unloop exit then
   loop NULL-PTR ;

\ Writes the FROM item a row's readers read through: the source's
\ `unscoped` where any is PINS-KEY?, KEYED-IN-SLOT or PINS-SUBJECT?.
: +TRIPLE-FROM ( ^plan ^VEC:vector<reader> str ^rel ^clause -- )
   {: plan rs:^ alias:str from:^ where:^ :}
   plan rs 0 VEC:AT READER-RECS @ 0 VEC:AT @ SOURCE@ {: src:^ :}
   src SOURCE-ORIGIN @ ORIGIN-UNSCOPED @ {: wide:str :}
   src SOURCE-ORIGIN @ ORIGIN-FROM @ {: own:str :}
   wide STR:LEN 0= if from own alias +FROM exit then
   plan rs [: PINS-KEY? ;] FIRST-READER NULL-PTR <> if
      from wide alias +FROM exit
   then
   plan rs [: KEYED-IN-SLOT drop -1 > ;] FIRST-READER {: kr:^ :}
   kr NULL-PTR <> if
      kr READER-RECS @ {: krecs:^ :}
      plan kr READER-TRIPLE @ krecs KEYED-IN-SLOT {: k:n list:n :}
      from wide alias +FROM plan krecs k list alias where +SLOT-IN exit
   then
   plan rs [: PINS-SUBJECT? ;] FIRST-READER {: sr:^ :}
   sr NULL-PTR = if from own alias +FROM exit then
   from wide alias +FROM
   plan sr READER-TRIPLE @ src where +SUBJECT-EXISTS ;

\ Whether two nodes are one variable, or constants that are one term.
: SAME-NODE? ( ^plan n n -- bool )
   {: plan a:n b:n :}
   plan TREE a VARIABLE? {: var:bool :}
   plan TREE b VARIABLE? var xor if false exit then
   var if plan TREE a b ONE-NAME? exit then
   a b = ;

\ Whether the node is an operator, call, list cell or ORDER BY condition
\ but a call of RAND, UUID or STRUUID, which is new at each call.
: HEADED? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K {: k:n :}
   k N-CALL = k N-UNARY = or k N-BINARY = or
   k N-LIST = or k N-ORDER = or 0= if false exit then
   state node s" RAND UUID STRUUID" CALL-IN? 0= ;

\ Whether nodes a and b of one kind are one head by text and flags; a node
\ that is not HEADED? is one with no other.
: SAME-HEAD? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   state a HEADED? 0= if false exit then
   state a TEXT$ state b TEXT$ STR:=
   state a NODE-FLAGS@ state b NODE-FLAGS@ = and ;

\ Whether expressions a and b are one: terms SAME-NODE? finds one, or one
\ head over parts that are one.
: SAME-EXPRESSION? ( ^plan n n -- bool )
   {: plan a:n b:n :}
   a b = if true exit then
   plan TREE {: state :}
   a 0= b 0= or if false exit then
   state a NODE-K {: k:n :}
   state b NODE-K k <> if false exit then
   k N-UNDEF <= if plan a b SAME-NODE? exit then
   state a b SAME-HEAD? 0= if false exit then
   plan state a NODE-A@ state b NODE-A@ RECURSE 0= if false exit then
   plan state a NODE-B@ state b NODE-B@ RECURSE 0= if false exit then
   plan state a NODE-C@ state b NODE-C@ RECURSE ;

\ Absorbs expression e, or 0, so that expressions SAME-EXPRESSION? finds
\ one absorb the same words.
: ABSORB-EXPRESSION ( ^plan ^SIPHASH:state n -- )
   {: plan sip e:n :}
   e 0= if sip -1 SIPHASH:ABSORB-WORD exit then
   plan TREE {: state :}
   state e NODE-K {: k:n :}
   k N-UNDEF <= if
      sip k SIPHASH:ABSORB-WORD
      state e VARIABLE? if sip state e TEXT$ ABSORB-TEXT exit then
      sip e SIPHASH:ABSORB-WORD exit
   then
   state e HEADED? 0= if sip e SIPHASH:ABSORB-WORD exit then
   sip k SIPHASH:ABSORB-WORD sip state e TEXT$ ABSORB-TEXT
   sip state e NODE-FLAGS@ SIPHASH:ABSORB-WORD
   plan sip state e NODE-A@ RECURSE
   plan sip state e NODE-B@ RECURSE
   plan sip state e NODE-C@ RECURSE ;

: EXPRESSION-HASH ( ^plan n -- n )
   {: plan e:n :}
   plan PLAN-STRINGS INTERNS-HASH {: sip :}
   plan sip e ABSORB-EXPRESSION sip SIPHASH:FINISH ;

\ Whether seen holds an expression one with e; adds e if not.
: SEEN? ( ^plan ^VEC:vector<hashed> n -- bool )
   {: plan seen:^ e:n :}
   plan e EXPRESSION-HASH {: h:n :}
   seen VEC:COUNT 0 ?do
      seen i VEC:AT HASHED-DIGEST @ h = if
         plan seen i VEC:AT HASHED-NODE @ e SAME-EXPRESSION? if
            true unloop exit
         then
      then
   loop
   seen VEC:PUSH {: k:^ :} e k HASHED-NODE ! h k HASHED-DIGEST ! false ;

\ A vector of keys, room for those of the list.
: NEW-SEEN ( ^plan n -- ^VEC:vector<hashed> )
   {: plan list:n :}
   plan AL 0 [type] hashed VEC:NEW {: seen:^ :}
   seen plan TREE list LIST-LENGTH VEC:RESERVE seen ;

\ Whether the row is the source's by its subject slot for the node.
: ROW-OF? ( ^plan ^subject-row n ^source -- bool )
   {: plan row:^ node:n src:^ :}
   row SUBJECT-ROW-FROM @ src SOURCE-ORIGIN @ ORIGIN-FROM @ STR:=
   0= if false exit then
   row SUBJECT-ROW-SLOT @ src SOURCE-S @ @ SAME-SLOT? 0= if
      false exit
   then
   plan row SUBJECT-ROW-NODE @ node SAME-NODE? ;

\ The group's row the records read for the subject node, else -1.
: FIND-ROW ( ^plan n ^VEC:vector<n> ^relation -- n )
   {: plan node:n recs:^ group:^ :}
   plan recs UNIQUE-SUBJECT? 0= if -1 exit then
   plan recs 0 VEC:AT @ SOURCE@ {: src:^ :}
   group RELATION-ROWS @ {: rows:^ :}
   rows LEN 0 ?do
      plan rows i VEC:AT node src ROW-OF? if i unloop exit then
   loop -1 ;

\ The column slot's `only`, none for a term slot.
: SLOT-ONLY ( slot -- nullable<key> )
   MATCH slot
      column OF {: c:str shape:n k o r u:bool nn:bool :} o ENDOF
      term OF drop NULLABLE:NONE ENDOF
   ;MATCH ;

\ Whether the slot's `only` is on column k and lists the node.
: ONLY-LISTS? ( ^plan slot str n -- bool )
   {: plan sl k:str node:n :}
   sl SLOT-ONLY MATCH nullable
      none OF false ENDOF
      some OF {: o:^ :}
         o KEY-COL @ k STR:= plan node o LISTED-KEY? and
      ENDOF
   ;MATCH ;

\ Whether one of the slots the description source's slot j reads to has
\ an `only` on column k that lists the node.
: ORIGIN-LISTS? ( ^plan ^origin n str n -- bool )
   {: plan org:^ j:n k:str node:n :}
   org ORIGIN-END @ org ORIGIN-FIRST @ ?do
      plan  plan i j RECORD-SLOT  k node ONLY-LISTS?
      if true unloop exit then
   loop false ;

\ Whether the node, pinned on r's row, leaves r's entry o at slot j empty.
: EXCLUDES? ( ^plan ^source n ^key n -- bool )
   {: plan r:^ j:n o:^ node:n :}
   plan TREE node NODE-K N-IRI <> if false exit then
   plan node o LISTED-KEY? if false exit then
   plan r SOURCE-ORIGIN @ j o KEY-COL @ node ORIGIN-LISTS? ;

\ Whether the triple pins, at a slot of r keyed on o's column, an IRI
\ that leaves r's entry o at slot j empty.
: OWN-PIN? ( ^plan n ^source n ^key -- bool )
   {: plan triple:n r:^ j:n o:^ :}
   3 0 do
      r i SLOT@ o KEY-COL @ KEYED-ON? if
         plan r j o plan TREE triple i PART EXCLUDES?
         if true unloop exit then
      then
   loop false ;

\ Whether record ra reads r's row through a unique subject slot, with
\ slot m keyed on column k.
: ROW-SLOT? ( ^source ^source n str -- bool )
   {: ra:^ r:^ m:n k:str :}
   ra SOURCE-ORIGIN @ ORIGIN-FROM @ r SOURCE-ORIGIN @ ORIGIN-FROM @ STR:=
   0= if false exit then
   ra SOURCE-S @ @ r SOURCE-S @ @ SAME-SLOT?
   ra SOURCE-S @ @ SLOT-UNIQUE? and
   ra m SLOT@ k KEYED-ON? and ;

\ Whether every live choice of the item reads r's row, slot m keyed on
\ column k.
: SHARES-ROW? ( ^plan ^item ^source n str -- bool )
   {: plan a:^ r:^ m:n k:str :}
   a ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ r m k ROW-SLOT? 0= if
            false unloop exit
         then
      then
   loop true ;

: JOINED-TRIPLE? ( ^item -- bool )
   {: it:^ :} it ITEM-MODE @ 0= it ITEM-NODE @ 0<> and ;

\ The source of the item's first live choice, else -1.
: FIRST-LIVE ( ^item -- n )
   ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if c CHOICE-SOURCE @ unloop exit then
   loop -1 ;

: PUSH-PIN ( ^VEC:vector<pin> ^source n n -- )
   {: pins:^ ra:^ m:n iri:n :}
   pins VEC:PUSH {: p:^ :}
   ra p PIN-ROW !  m p PIN-SLOT !  iri p PIN-IRI ! ;

\ Whether a pin has the IRI and reads ra's row by a slot keyed on
\ column k.
: SAME-PIN? ( ^plan ^VEC:vector<pin> ^source str n -- bool )
   {: plan pins:^ ra:^ k:str iri:n :}
   pins VEC:COUNT 0 ?do
      pins i VEC:AT {: p:^ :}
      plan p PIN-IRI @ iri SAME-NODE?
      p PIN-ROW @ ra p PIN-SLOT @ k ROW-SLOT? and
      if true unloop exit then
   loop false ;

\ The subject node's `pinned`, none when it has no pins.
: FIND-PINNED ( ^plan ^VEC:vector<pinned> n -- nullable<pinned> )
   {: plan pinned:^ subj:n :}
   pinned VEC:COUNT 0 ?do
      pinned i VEC:AT {: g:^ :}
      plan g PINNED-SUBJECT @ subj SAME-NODE? if
         g NULLABLE:SOME unloop exit
      then
   loop NULLABLE:NONE ;

\ A new `pinned` of the subject node, no pins and every verdict 0.
: NEW-PINNED ( ^plan ^VEC:vector<pinned> n -- ^pinned )
   {: plan pinned:^ subj:n :}
   pinned VEC:PUSH {: g:^ :}
   subj g PINNED-SUBJECT !
   plan WORK-AL 0 [type] pin VEC:NEW g PINNED-PINS !
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 3 * {: n:n :}
   plan WORK-AL n [type] u8 VEC:NEW g PINNED-VERDICTS !
   g ;

\ The subject node's `pinned`, made when none.
: PINNED-FOR ( ^plan ^VEC:vector<pinned> n -- ^pinned )
   {: plan pinned:^ subj:n :}
   plan pinned subj FIND-PINNED MATCH nullable
      none OF plan pinned subj NEW-PINNED ENDOF
      some OF ENDOF
   ;MATCH ;

\ Pushes the pin into the subject's pins unless an equal pin, one that
\ kills exactly the choices this one would, is there.
: ADD-PIN ( ^plan ^VEC:vector<pinned> n ^source n str n -- )
   {: plan pinned:^ subj:n ra:^ m:n k:str iri:n :}
   plan pinned subj PINNED-FOR PINNED-PINS @ {: pins:^ :}
   plan pins ra k iri SAME-PIN? 0= if pins ra m iri PUSH-PIN then ;

\ Pins the IRI at slot m of triple a among its subject's pins when every
\ live choice of a reads ra's row, slot m keyed on its column there.
: +PIN ( ^plan ^VEC:vector<pinned> ^item ^source n -- )
   {: plan pinned:^ a:^ ra:^ m:n :}
   plan TREE {: state :}
   state a ITEM-NODE @ m PART {: iri:n :}
   state iri NODE-K N-IRI <> if exit then
   state a ITEM-NODE @ 0 PART {: subj:n :}
   ra m SLOT@ SLOT-KEY MATCH nullable
      none OF ENDOF
      some OF {: key:^ :}
         plan a ra m key KEY-COL @ SHARES-ROW? if
            plan pinned subj ra m key KEY-COL @ iri ADD-PIN
         then
      ENDOF
   ;MATCH ;

\ Pins the triple's IRIs through the record of its first live choice.
: +PINS ( ^plan ^VEC:vector<pinned> ^item -- )
   {: plan pinned:^ a:^ :}
   a FIRST-LIVE {: k:n :}
   k 0< if exit then
   plan k SOURCE@ {: ra:^ :}
   3 0 do plan pinned a ra i +PIN loop ;

\ The pins of the joined triples, given ones included, one `pinned`
\ per subject.
: PINS ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- ^VEC:vector<pinned> )
   {: plan items:^ given:^ :}
   plan WORK-AL 0 [type] pinned VEC:NEW {: pinned:^ :}
   items given [:
      dup JOINED-TRIPLE? if plan pinned rot +PINS else drop then
   ;] EACH-ITEM pinned ;

\ Whether the pin puts in r's row an IRI that leaves r's entry o at
\ slot j empty.
: PIN-EXCLUDES? ( ^plan ^pin ^source n ^key -- bool )
   {: plan p:^ r:^ j:n o:^ :}
   p PIN-ROW @ r p PIN-SLOT @ o KEY-COL @ ROW-SLOT? 0= if
      false exit
   then
   plan r j o p PIN-IRI @ EXCLUDES? ;

\ Whether one of the pins leaves r's entry o at slot j empty.
: PINS-EXCLUDE? ( ^plan ^pinned ^source n ^key -- bool )
   {: plan g:^ r:^ j:n o:^ :}
   g PINNED-PINS @ {: pins:^ :}
   pins VEC:COUNT 0 ?do
      plan pins i VEC:AT r j o PIN-EXCLUDES?
      if true unloop exit then
   loop false ;

\ Whether the subject's pins leave record k's entry o at slot j empty,
\ decided at the first call and kept.
: VERDICT? ( ^plan ^pinned n n ^key -- bool )
   {: plan g:^ k:n j:n o:^ :}
   g PINNED-VERDICTS @ k 3 * j + VEC:AT {: v:^ :}
   v c@ 0= if
      plan g plan k SOURCE@ j o PINS-EXCLUDE? if 2 else 1 then v c!
   then
   v c@ 2 = ;

\ Whether item b's own constant, or one of its subject's pins g,
\ leaves record k's entry o at slot j empty.
: PINNED-OUT? ( ^plan nullable<pinned> ^item n n ^key -- bool )
   {: plan g b:^ k:n j:n o:^ :}
   plan b ITEM-NODE @ plan k SOURCE@ j o OWN-PIN? if true exit then
   g MATCH nullable
      none OF false ENDOF
      some OF {: p:^ :} plan p k j o VERDICT? ENDOF
   ;MATCH ;

\ Whether item b's own constants or its subject's pins g
\ leave an `only` entry of record k, b's, empty.
: UNFILLED? ( ^plan nullable<pinned> ^item n -- bool )
   {: plan g b:^ k:n :}
   plan k SOURCE@ {: r:^ :}
   3 0 do
      i {: j:n :}
      r j SLOT@ SLOT-ONLY MATCH nullable
         none OF false ENDOF
         some OF {: o:^ :} plan g b k j o PINNED-OUT? ENDOF
      ;MATCH
      if true unloop exit then
   loop false ;

\ Kills each live choice of b its own constants or the pins of its
\ subject leave empty.
: DROP-CHOICES ( ^plan ^VEC:vector<pinned> ^item -- )
   {: plan pinned:^ b:^ :}
   b FIRST-LIVE 0< if exit then
   plan TREE b ITEM-NODE @ 0 PART {: subj:n :}
   plan pinned subj FIND-PINNED {: g :}
   b ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan g b c CHOICE-SOURCE @ UNFILLED?
         if false c CHOICE-ALIVE ! then
      then
   loop ;

\ Kills the choices of the items and the given items an `only` leaves
\ empty, by pins taken before any kill; the pins live in the work arena
\ until it returns.
: DROP-UNFILLED ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- )
   {: plan items:^ given:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items given PINS {: pinned:^ :}
   items given [:
      dup JOINED-TRIPLE? if plan pinned rot DROP-CHOICES else drop then
   ;] EACH-ITEM work mark ARENA:CUT ;

\ Whether a row of the data block holds UNDEF in column k.
: UNDEF-AT? ( ^syntax n n -- bool )
   {: state rows:n k:n :}
   rows begin dup 0<> while
      {: list:n :} state list NODE-A@
      k 0 ?do state swap NODE-B@ loop {: cell:n :}
      state state cell NODE-A@ NODE-K N-UNDEF = if true exit then
      state list NODE-B@
   repeat drop false ;

\ A VALUES item's column or, with no item and column -1, a BIND's constant
\ term, fixing a variable; next indexes the variable's next fix, else -1.
STRUCTURE fix DERIVE addr
   FIELD item ^item
   FIELD column n
   FIELD term n
   FIELD next n
   \ A VALUES fix's: per store slot, 0 until found, then 1 when a term of
   \ its column fits the slot, else 2; NULL-PTR until first read.
   FIELD verdicts ^VEC:vector<u8>
;STRUCTURE

\ The fixes NARROW reads: heads holds each variable's first fix, else -1.
STRUCTURE fixes DERIVE addr
   FIELD heads ^VEC:vector<n>
   FIELD list ^VEC:vector<fix>
;STRUCTURE

\ Adds a fix of variable v as its first.
: +FIX ( ^fixes n ^item n n -- )
   {: fx:^ v:n f:^ k:n term:n :}
   fx FIXES-LIST @ {: list:^ :}
   fx FIXES-HEADS @ v VEC:AT {: head:^ :}
   list VEC:PUSH {: x:^ :}
   f x FIX-ITEM ! k x FIX-COLUMN ! term x FIX-TERM !
   head @ x FIX-NEXT ! NULL-PTR x FIX-VERDICTS !
   list VEC:COUNT 1- head ! ;

\ The variable node n is, -1 for another node or a name no pattern has.
: FOUND-VAR ( ^plan n -- n )
   {: plan node:n :}
   plan TREE node VARIABLE? 0= if -1 exit then
   plan node plan PLAN-FRAME @ FIND-IN ;

\ Adds the fixes of VALUES item f: each column with no UNDEF of a
\ variable the frame has.
: +DATA-FIXES ( ^plan ^fixes ^item -- )
   {: plan fx:^ f:^ :}
   plan TREE {: state :}
   f ITEM-DATA @ {: node:n :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      plan state list NODE-A@ FOUND-VAR {: v:n :}
      v 0 >= if
         state state node NODE-B@ k UNDEF-AT? 0= if
            fx v f k 0 +FIX
         then
      then
      k 1+ state list NODE-B@
   repeat 2drop ;

\ Adds the fix of BIND item b when it binds a constant.
: +BIND-FIX ( ^plan ^fixes ^item -- )
   {: plan fx:^ b:^ :}
   plan TREE {: state :}
   b ITEM-NODE @ {: node:n :}
   state node NODE-A@ {: value:n :}
   state value CONSTANT? 0= if exit then
   plan state node NODE-B@ FOUND-VAR {: v:n :}
   v 0< if exit then
   fx v NULL-PTR -1 value +FIX ;

: +FIXES ( ^plan ^fixes ^item -- )
   {: plan fx:^ it:^ :}
   it ITEM-DATA @ 0<> if plan fx it +DATA-FIXES exit then
   it ITEM-MODE @ N-BIND = if plan fx it +BIND-FIX then ;

\ The fixes of the VALUES and BINDs of the items and the given items, in
\ the work arena.
: FIXES ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- ^fixes )
   {: plan items:^ given:^ :}
   plan WORK-AL {: al:^ :}
   al [type] fixes ALLOC:NEW {: fx:^ :}
   plan PLAN-VARIABLES @ VEC:COUNT {: n:n :}
   al n [type] n VEC:NEW {: heads:^ :}
   n 0 ?do -1 heads i VEC:AT ! loop
   heads fx FIXES-HEADS !
   al 0 [type] fix VEC:NEW fx FIXES-LIST !
   items given [: >r plan fx r> +FIXES ;] EACH-ITEM fx ;

\ Whether a term in column k of the data block's rows fits the slot.
: COLUMN-FITS? ( ^plan n n slot -- bool )
   {: plan node:n k:n sl :}
   plan TREE {: state :}
   state node NODE-B@ begin dup 0<> while
      {: rows:n :} state rows NODE-A@
      k 0 ?do state swap NODE-B@ loop {: cell:n :}
      plan state cell NODE-A@ sl FITS? if true exit then
      state rows NODE-B@
   repeat drop false ;

\ The store's slots, three per source.
: SLOTS ( ^plan -- n ) PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 3 * ;

\ The VALUES fix's verdicts, made zero at the first call in the work
\ arena, with the fix.
: VERDICTS ( ^plan ^fix -- ^VEC:vector<u8> )
   {: plan x:^ :}
   x FIX-VERDICTS @ {: had:^ :}
   had NULL-PTR <> if had exit then
   plan WORK-AL plan SLOTS [type] u8 VEC:NEW {: vs:^ :}
   vs x FIX-VERDICTS ! vs ;

\ Whether a term of fix x's column fits the slot, store slot at; found
\ once per fix and slot.
: COLUMN-HOLDS? ( ^plan ^fix n slot -- bool )
   {: plan x:^ at:n sl :}
   x FIX-ITEM @ {: f:^ :}
   plan x VERDICTS at VEC:AT {: v:^ :}
   v c@ 0<> if v c@ 1 = exit then
   plan f ITEM-DATA @ x FIX-COLUMN @ sl COLUMN-FITS? {: fits:bool :}
   fits if 1 else 2 then v c! fits ;

\ Whether fix x leaves the slot, store slot at, holding none of its terms.
: FIX-OUT? ( ^plan ^fix n slot -- bool )
   {: plan x:^ at:n sl :}
   x FIX-ITEM @ NULL-PTR = if plan x FIX-TERM @ sl FITS? 0= exit then
   plan x at sl COLUMN-HOLDS? 0= ;

\ Whether a fix of variable v leaves the slot, store slot at, holding none
\ of its terms.
: VAR-OUT? ( ^plan ^fixes n n slot -- bool )
   {: plan fx:^ v:n at:n sl :}
   fx FIXES-HEADS @ v VEC:AT @ begin dup 0 >= while
      fx FIXES-LIST @ swap VEC:AT {: x:^ :}
      plan x at sl FIX-OUT? if true exit then
      x FIX-NEXT @
   repeat drop false ;

\ Whether a fix of a variable of triple b leaves choice c's slot at its
\ part holding none of the fix's terms.
: UNFIXED? ( ^plan ^fixes ^item ^choice -- bool )
   {: plan fx:^ b:^ c:^ :}
   c CHOICE-SOURCE @ {: k:n :}
   plan k SOURCE@ {: r:^ :}
   b ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan TREE b ITEM-NODE @ i VAR-PART {: part:n :}
      plan fx cols i VEC:AT BINDING-VAR @ k 3 * part + r part SLOT@
      VAR-OUT? if true unloop exit then
   loop false ;

\ Kills each live choice of b UNFIXED? holds of.
: DROP-UNFIXED-CHOICES ( ^plan ^fixes ^item -- )
   {: plan fx:^ b:^ :}
   b ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan fx b c UNFIXED? if false c CHOICE-ALIVE ! then
      then
   loop ;

\ Kills each choice of the items and the given items UNFIXED? holds of;
\ the fixes live in the work arena until it returns.
: DROP-UNFIXED ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- )
   {: plan items:^ given:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items given FIXES {: fx:^ :}
   fx FIXES-LIST @ VEC:COUNT 0<> if
      items given [:
         dup JOINED-TRIPLE? if
            >r plan fx r> DROP-UNFIXED-CHOICES
         else drop then
      ;] EACH-ITEM
   then work mark ARENA:CUT ;

: +ALIVE ( ^VEC:vector<u8> ^item -- )
   {: flags:^ it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT CHOICE-ALIVE @ if 1 else 0 then flags VEC:PUSH c!
   loop ;

\ One byte per choice of the items, in order, 1 where it is alive.
: ALIVE-FLAGS ( ^plan ^VEC:vector<item> -- ^VEC:vector<u8> )
   {: plan items:^ :}
   plan WORK-AL 0 [type] u8 VEC:NEW {: flags:^ :}
   items LEN 0 ?do flags items i VEC:AT +ALIVE loop flags ;

\ Sets the item's choices alive by the flags from k on; the index after.
: RESTORE-CHOICES ( ^VEC:vector<u8> n ^item -- n )
   {: flags:^ k:n it:^ :}
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      flags k i + VEC:AT c@ 0<> cs i VEC:AT CHOICE-ALIVE !
   loop k cs VEC:COUNT + ;

\ Sets the items' choices alive by the flags ALIVE-FLAGS gave.
: RESTORE-ALIVE ( ^VEC:vector<item> ^VEC:vector<u8> -- )
   {: items:^ flags:^ :}
   0 items LEN 0 ?do
      flags swap items i VEC:AT RESTORE-CHOICES
   loop drop ;

\ Narrows the items as one group with the given items, which may be
\ NULL-PTR; the given items keep their choices.
: NARROW ( ^plan ^VEC:vector<item> ^VEC:vector<item> -- )
   {: plan items:^ given:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan given ALIVE-FLAGS {: flags:^ :}
   plan items given DROP-UNFIXED
   plan items given DROP-UNFILLED plan items given PRUNE
   given flags RESTORE-ALIVE work mark ARENA:CUT ;

\ The group's rows, made at the first kept.
: ROWS ( ^plan ^relation -- ^VEC:vector<subject-row> )
   {: plan group:^ :}
   group RELATION-ROWS @ dup NULL-PTR = if
      drop plan AL 0 [type] subject-row VEC:NEW
      dup group RELATION-ROWS !
   then ;

\ Keeps the row the records read under the alias for the subject node
\ when their subject slot is unique.
: KEEP-ROW ( ^plan n ^VEC:vector<n> str ^relation -- )
   {: plan node:n recs:^ alias:str group:^ :}
   plan recs UNIQUE-SUBJECT? 0= if exit then
   plan recs 0 VEC:AT @ SOURCE@ {: src:^ :}
   plan group ROWS VEC:PUSH {: row:^ :}
   node row SUBJECT-ROW-NODE !
   src SOURCE-ORIGIN @ ORIGIN-FROM @ row SUBJECT-ROW-FROM !
   src SOURCE-S @ @ row SUBJECT-ROW-SLOT !
   alias row SUBJECT-ROW-ALIAS ! ;

\ The records of the item's live choices of its first description
\ source, in the work arena.
: LIVE-RECS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan x:^ :}
   x ITEM-CHOICES @ {: cs:^ :}
   NULL-PTR cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if drop plan c ORIGIN leave then
   loop {: origin:^ :}
   plan x origin LIVE-OF ;

\ The records JOIN-STEP reads the item by when it is a triple not folded
\ of one description source, else NULL-PTR.
: JOINED-RECS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan x:^ :}
   x ITEM-FOLDED @ x ITEM-MODE @ 0<> or x ITEM-NODE @ 0= or if
      NULL-PTR exit
   then
   plan x ORIGIN-COUNT 1 <> if NULL-PTR exit then
   plan x LIVE-RECS ;

\ Adds the item to the readers when FIND-ROW finds the group's row k for
\ its records.
: +ROW-READER ( ^plan ^item n ^relation ^VEC:vector<reader> -- )
   {: plan x:^ k:n group:^ rs:^ :}
   plan x JOINED-RECS {: recs:^ :}
   recs NULL-PTR = if exit then
   x ITEM-NODE @ {: triple:n :}
   plan TREE triple 0 PART {: node:n :}
   plan node recs group FIND-ROW k <> if exit then
   triple recs rs +READER ;

\ The readers of the group's last kept row: the triple, then each later
\ driver of its run whose subject is its variable, which r keeps it for.
: READERS ( ^plan ^VEC:vector<item> n n ^VEC:vector<n> ^relation
      -- ^VEC:vector<reader> )
   {: plan items:^ at:n to:n recs:^ group:^ :}
   items at VEC:AT ITEM-NODE @ {: triple:n :}
   plan triple recs NEW-READERS {: rs:^ :}
   plan recs UNIQUE-SUBJECT? 0= if rs exit then
   plan TREE {: state :}
   state state triple 0 PART VARIABLE? 0= if rs exit then
   group RELATION-ROWS @ LEN 1- {: k:n :}
   to at 1+ ?do plan items i VEC:AT k group rs +ROW-READER loop rs ;

\ A pattern whose live choices are records of one description source, and
\ its occurrences: it reads its subject's row in the group, else joins it.
: SINGLE-SQL ( ^plan ^VEC:vector<item> n n ^VEC:vector<n> ^relation
      -- ^VEC:vector<binding> )
   {: plan items:^ at:n to:n recs:^ group:^ :}
   items at VEC:AT ITEM-NODE @ {: triple:n :}
   group RELATION-WHERE @ {: where:^ :}
   plan TREE triple 0 PART {: node:n :}
   plan node recs group FIND-ROW {: k:n :}
   k -1 > if
      plan plan triple 1 OCCURRENCES NEW-BINDINGS {: occs:^ :}
      group RELATION-ROWS @ k VEC:AT SUBJECT-ROW-ALIAS @ {: kept:str :}
      plan triple recs kept occs where 1 SLOTS-SQL occs exit
   then
   plan plan triple 0 OCCURRENCES NEW-BINDINGS {: occs:^ :}
   plan NEXT-ALIAS {: alias:str :}
   plan node recs alias group KEEP-ROW
   plan items at to recs group READERS {: rs:^ :}
   plan rs alias group RELATION-FROM @ where +TRIPLE-FROM
   plan triple recs alias occs where 0 SLOTS-SQL occs ;

\ Adds the source's `rows` c under u to where.
: +ROWS-OK ( ^plan ^source ^clause -- )
   {: plan src:^ where:^ :}
   where NULL-PTR = if exit then
   plan NEW-SQL {: v:^ :}
   v s" u." +SQL v src SOURCE-ORIGIN @ ORIGIN-WHERE @ +SQL
   plan where v +CONDITION ;

\ Writes the source's `rows` F as u, and its c first in where.
: +ROWS-FROM ( ^plan ^source ^rel ^clause -- )
   {: plan src:^ from:^ where:^ :}
   from src SOURCE-ORIGIN @ ORIGIN-ROWS @ s" u" +FROM
   plan src where +ROWS-OK ;

\ Branch r, its own relation, of the triple over one source's records, room
\ for n more bindings; reads `rows` F where rows holds; bindings alone if bare.
: SOURCE-BRANCH ( ^plan n ^VEC:vector<n> ^relation bool n bool -- )
   {: plan triple:n recs:^ r:^ rows:bool more:n bare:bool :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   bare if NULL-PTR NULL-PTR
   else plan NEW-SQL plan NEW-CLAUSE then {: from:^ where:^ :}
   bare 0= if
      rows if plan plan recs 0 VEC:AT @ SOURCE@ from where +ROWS-FROM
      else plan plan triple recs NEW-READERS s" u" from where +TRIPLE-FROM then
   then
   \ Room for one occurrence of each part.
   plan WORK-AL 3 BINDINGS-IN {: occs:^ :}
   plan triple recs s" u" occs where 0 SLOTS-SQL
   from where plan occs where more JOINS r INIT-RELATION
   work mark ARENA:CUT ;

\ Record k alone.
: RECORD ( ^plan n -- ^VEC:vector<n> )
   {: plan k:n :}
   plan INDEXES k +INDEX ;

\ The bytes a column of the binding copies: its value and the copies
\ behind it.
: COPIED ( ^binding -- n ) BINDING-SQL @ dup SQL-LEN swap COPIES + ;

\ Folds branch b, the first where first holds, into the union's columns:
\ one per variable some branch binds, always only where every branch's is.
: +BRANCH-COLUMNS ( ^plan ^VEC:vector<binding> bool ^relation -- )
   {: plan cols:^ first:bool b:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ FIND-VAR {: k:n :}
      k 0< if false c BINDING-ALWAYS !
      else
         bs k VEC:AT {: y:^ :}
         y BINDING-ALWAYS @ 0= if false c BINDING-ALWAYS ! then
         c BINDING-SHAPE @ {: form:n :} y BINDING-SHAPE @ {: t:n :}
         form GENERIC <> if
            plan form t ONE-ROOT? if plan form t UNITED else GENERIC then
            c BINDING-SHAPE !
         then
         c BINDING-SQL @ {: v:^ :} v REL-COPIES @ y COPIED max v REL-COPIES !
      then
   loop
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: y:^ :}
      cols y BINDING-VAR @ FIND-VAR 0< if
         y BINDING-SHAPE @ {: t:n :} t 0< if GENERIC else t then {: form:n :}
         cols y BINDING-VAR @ form plan NEW-SQL s" " BIND
         first y BINDING-ALWAYS @ and cols LAST BINDING-ALWAYS !
         y COPIED cols LAST BINDING-SQL @ REL-COPIES !
      then
   loop ;

\ The cells of a set of one bit per store shape.
: BIT-CELLS ( ^plan -- n ) PLAN-STORE @ STORE-SHAPES @ VEC:COUNT 64 / 1+ ;

\ A set of one bit per store shape, all clear.
: NEW-BITS ( ^plan ^ALLOC:allocator -- ^n )
   {: plan al:^ :}
   al plan BIT-CELLS cells ALLOC:BYTES drop CELL-VIEW ;

\ Bit k of the set: its cell and its mask.
: BIT-OF ( ^n n -- ^n n )
   {: bits:^ k:n :} bits k 64 / cells + 1 k 64 mod lshift ;

: BIT-SET? ( ^n n -- bool ) BIT-OF swap @ and 0<> ;

: +BIT ( ^n n -- ) BIT-OF over @ or swap ! ;

\ The list's record of var, added with no root set when missing.
: PROBE-OF ( ^plan ^VEC:vector<probe> n -- ^probe )
   {: plan xs:^ var:n :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT {: x:^ :}
      x PROBE-VAR @ var = if x unloop exit then
   loop
   xs VEC:PUSH {: x:^ :} var x PROBE-VAR !
   plan plan AL NEW-BITS x PROBE-ROOTS ! x ;

: +PROBES ( ^plan ^item ^relation -- )
   {: plan it:^ b:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   it ITEM-PROBES @ {: xs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-SHAPE @ {: t:n :}
         t 0< 0= if
            plan xs var PROBE-OF PROBE-ROOTS @ plan t ROOT +BIT
         then
      then
   loop ;

\ The union's columns, of the allocator.
: COLUMNS-IN ( ^plan ^ALLOC:allocator ^VEC:vector<relation>
      -- ^VEC:vector<binding> )
   {: plan al:^ branches:^ :}
   al 0 BINDINGS-IN {: cols:^ :}
   branches VEC:COUNT 0 ?do
      plan cols i 0= branches i VEC:AT +BRANCH-COLUMNS
   loop cols ;

: COLUMNS ( ^plan ^VEC:vector<relation> -- ^VEC:vector<binding> )
   {: plan branches:^ :} plan plan AL branches COLUMNS-IN ;

\ Leaves r the bindings of the listed variables it binds always.
: KEEP-READ ( ^plan ^VEC:vector<n> ^relation -- )
   {: plan vars:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   vars LEN 0 ?do
      bs vars i VEC:AT @ FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         b BINDING-ALWAYS @ if b cols COPY-BINDING then
      then
   loop cols r RELATION-BINDINGS ! ;

\ s takes every field of o.
: MOVE-BINDING ( ^binding ^binding -- )
   {: s:^ o:^ :}
   o BINDING-VAR @ s BINDING-VAR ! s o TAKE
   o BINDING-ALWAYS @ s BINDING-ALWAYS ! ;

\ r drops its binding of the variable; the later bindings move down.
: FORGET ( ^relation n -- )
   {: r:^ var:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   bs VEC:COUNT 1- k ?do bs i VEC:AT bs i 1+ VEC:AT MOVE-BINDING loop
   bs bs VEC:COUNT 1- VEC:RESIZE ;

\ The variables EXPAND made that both the scope and occs bind: occs is
\ the second of the two items that mention each, so nothing reads it later.
: SETTLED ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      -- ^VEC:vector<n> )
   {: plan scope:^ occs:^ :}
   plan PLAN-FRESH @ {: fresh:^ :}
   INDEXES occs VEC:COUNT 0 ?do
      occs i VEC:AT BINDING-VAR @ {: var:n :}
      fresh var INDEXED? if
         scope var FIND-VAR -1 > if plan swap var +INDEX then
      then
   loop ;

: FORGET-ALL ( ^relation ^VEC:vector<n> -- )
   {: r:^ vars:^ :}
   vars LEN 0 ?do r vars i VEC:AT @ FORGET loop ;

\ Appends ` FROM ` with r's FROM as it is now, since it may grow.
: +FROM-OF ( ^rel ^relation -- )
   {: out:^ r:^ :}
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? 0= if out s"  FROM " +TEXT out from +VIEW then ;

\ Appends ` FROM ` and ` WHERE ` with r's FROM and WHERE as they are
\ now, since either may grow.
: +FROM-WHERE ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   out r +FROM-OF plan out r RELATION-WHERE @ +WHERE ;

\ Appends the binding's value in form shape: native as it is, else a term.
: +VALUE ( ^plan ^rel ^binding n -- )
   {: plan v:^ b:^ shape:n :}
   shape 0< if plan v b +TERM else v b +BINDING then ;

\ Appends ` x AS vK`, the binding as a column of form shape.
: +COLUMN ( ^plan ^rel ^binding n -- )
   {: plan v:^ b:^ shape:n :}
   v s"  " +SQL plan v b shape +VALUE
   v s"  AS " +SQL v b BINDING-VAR @ +NAME ;

\ Appends NULL typed as form shape.
: +NULL ( ^plan ^rel n -- )
   {: plan v:^ shape:n :}
   shape 0< if v s" NULL::jsonb" +SQL
   else v plan shape SHAPE@ SHAPE-IN @ s" NULL::jsonb" +CALL then ;

\ Appends `SELECT columns`, the relation's bindings.
: +SELECT-LIST ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   out s" SELECT" +SQL
   bs VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      bs i VEC:AT {: b:^ :}
      plan out b b BINDING-SHAPE @ +COLUMN
   loop ;

\ Appends `SELECT columns FROM ... WHERE ...`, the relation's solutions.
: +SELECT ( ^plan ^rel ^relation -- )
   {: plan out:^ r:^ :}
   plan out r +SELECT-LIST plan out r +FROM-WHERE ;

\ The same with x, their row number, as a last column rn. No variable's
\ column takes the name rn.
: +NUMBERED ( ^plan ^rel ^relation str -- )
   {: plan out:^ r:^ x:str :}
   plan out r +SELECT-LIST
   r RELATION-BINDINGS @ VEC:COUNT 0<> if out s" ," +SQL then
   out s"  " +SQL out x +SQL out s"  AS rn" +SQL
   plan out r +FROM-WHERE ;

\ Binds var to what the union's column of form shape holds in branch b:
\ b's value in that form, NULL where b binds none, a rel of ts.
: +PRESENTED ( ^plan ^texts ^VEC:vector<binding> ^relation n n -- )
   {: plan ts:^ list:^ b:^ var:n shape:n :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   ts NEW-REL {: v:^ :}
   k 0< if plan v shape +NULL else plan v bs k VEC:AT shape +VALUE then
   list var shape v s" " BIND
   k 0< if false list LAST BINDING-ALWAYS ! exit then
   bs k VEC:AT BINDING-ALWAYS @ list LAST BINDING-ALWAYS ! ;

\ Branch b as the union of columns cols presents it, u and its values
\ in the work arena: the values are of transient texts.
: PRESENTED ( ^plan ^relation ^VEC:vector<binding> -- ^relation )
   {: plan b:^ cols:^ :}
   plan WORK-AL {: al:^ :}
   al NEW-TEXTS {: ts:^ :} LIFETIME-SCRATCH ts TEXTS-LIFETIME !
   al [type] relation ALLOC:NEW {: u:^ :}
   b RELATION-FROM @ b RELATION-WHERE @ al cols VEC:COUNT BINDINGS-IN
   u INIT-RELATION
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      plan ts u RELATION-BINDINGS @ b c BINDING-VAR @
         c BINDING-SHAPE @ +PRESENTED
   loop u ;

\ The NULL chain of presented columns cs, a rel of out's texts: piece k
\ is column k as a branch binding none of it writes it, `, NULL AS vK`.
: NULL-CHAIN ( ^plan ^rel ^VEC:vector<binding> -- ^rel )
   {: plan out:^ cs:^ :}
   out REL-TEXTS @ NEW-REL {: ch:^ :}
   cs VEC:COUNT 0 ?do
      i 0<> if ch s" ," +SQL then
      cs i VEC:AT {: c:^ :}
      ch s"  " +SQL plan ch c BINDING-SHAPE @ +NULL
      ch s"  AS " +SQL ch c BINDING-VAR @ +NAME ch NULL-PTR END-OPEN
   loop ch ;

\ Appends `, x AS vK`, presented column k, with no comma before column 0.
: +COLUMN-AT ( ^plan ^rel ^VEC:vector<binding> n -- )
   {: plan out:^ cs:^ k:n :}
   k 0<> if out s" ," +SQL then
   cs k VEC:AT {: c:^ :} plan out c c BINDING-SHAPE @ +COLUMN ;

: NTH-PIECE ( ^rel n -- ^piece )
   {: r:^ k:n :} r REL-FIRST @ k 0 ?do r swap NEXT-PIECE loop ;

\ The bytes of the rel's pieces k up to j.
: RUN-BYTES ( ^rel n n -- n )
   {: r:^ k:n j:n :}
   0 r k NTH-PIECE j k - 0 ?do
      {: m:n p:^ :} m p PIECE-TEXT @ STR:LEN + r p NEXT-PIECE
   loop drop ;

\ The first of the columns cs from k on that bindings bs bind, else
\ their count.
: RUN-END ( ^VEC:vector<binding> ^VEC:vector<binding> n -- n )
   {: bs:^ cs:^ k:n :}
   cs VEC:COUNT k ?do
      bs cs i VEC:AT BINDING-VAR @ FIND-VAR -1 > if i unloop exit then
   loop cs VEC:COUNT ;

\ Appends presented columns k up to j, none of which the branch binds: a
\ view of their NULL chain pieces if longer than its rel and piece.
: +RUN ( ^plan ^rel ^VEC:vector<binding> ^rel n n -- )
   {: plan out:^ cs:^ ch:^ k:n j:n :}
   ch k j RUN-BYTES [type] rel width>n [type] piece width>n + > if
      out ch ch k NTH-PIECE ch j 1- NTH-PIECE 0 +SPAN exit
   then
   j k ?do plan out cs i +COLUMN-AT loop ;

\ Appends the columns of u, branch b presented, from k on, and answers
\ the NULL chain: ch, else made on the first column b binds none of.
: +PRESENTED-LIST ( ^plan ^rel ^relation ^relation n ^rel -- ^rel )
   {: plan out:^ b:^ u:^ from:n ch:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   u RELATION-BINDINGS @ {: cs:^ :}
   ch from begin dup cs VEC:COUNT < while
      {: c:^ k:n :}
      bs cs k RUN-END {: j:n :}
      j k = if plan out cs k +COLUMN-AT c k 1+
      else
         c NULL-PTR = if plan out cs NULL-CHAIN else c then {: nc:^ :}
         plan out cs nc k j +RUN nc j
      then
   repeat drop ;

\ Appends what follows a branch's cols columns: x as rn unless empty, then
\ u's FROM and WHERE, the WHERE as ok where ok holds.
: +TAIL ( ^plan ^rel ^relation n str bool -- )
   {: plan out:^ u:^ cols:n x:str ok:bool :}
   x STR:LEN 0<> if
      cols 0<> if out s" ," +SQL then
      out s"  " +SQL out x +SQL out s"  AS rn" +SQL
   then
   ok if
      cols 0<> x STR:LEN 0<> or if out s" ," +SQL then
      out s"  (" +SQL plan out u RELATION-WHERE @ +CLAUSE
      out s" ) AS ok" +SQL out u +FROM-OF
   else plan out u +FROM-WHERE then ;

\ Appends `SELECT <cols> FROM ... WHERE ...` of r as cols presents it, x as
\ rn unless empty, the WHERE as ok where ok holds; answers the NULL chain.
: +BRANCH ( ^plan ^rel ^relation ^VEC:vector<binding> str bool ^rel
      -- ^rel )
   {: plan out:^ r:^ cols:^ x:str ok:bool ch:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan r cols PRESENTED {: u:^ :}
   out s" SELECT" +SQL
   plan out r u 0 ch +PRESENTED-LIST {: nc:^ :}
   plan out u cols VEC:COUNT x ok +TAIL
   work mark ARENA:CUT nc ;

\ The term wrapper of a native value of var in shape: open and close are
\ `SHAPE-OUT(` and `)` once its column ends a term, else empty.
STRUCTURE wrap DERIVE addr
   FIELD var n
   FIELD shape n
   FIELD open ^rel
   FIELD close ^rel
;STRUCTURE

\ The wrap of b's variable and shape, pushed when missing with empty open
\ and close rels of out's texts, so +REL links them.
: WRAP-OF ( ^rel ^binding ^VEC:vector<wrap> -- ^wrap )
   {: out:^ b:^ ws:^ :}
   b BINDING-VAR @ {: var:n :} b BINDING-SHAPE @ {: shape:n :}
   ws VEC:COUNT 0 ?do
      ws i VEC:AT {: w:^ :}
      w WRAP-VAR @ var = w WRAP-SHAPE @ shape = and if w unloop exit then
   loop
   ws VEC:PUSH {: x:^ :} var x WRAP-VAR ! shape x WRAP-SHAPE !
   out REL-TEXTS @ {: ts:^ :}
   ts NEW-REL x WRAP-OPEN ! ts NEW-REL x WRAP-CLOSE ! x ;

\ Appends b's value in the running form: a native value of a native form
\ between its wrap's open and close, which CLOSE-FORMS fills.
: +OPEN-VALUE ( ^plan ^rel ^binding n ^VEC:vector<wrap> -- )
   {: plan out:^ b:^ form:n ws:^ :}
   form 0< b BINDING-SHAPE @ 0< or if plan out b form +VALUE exit then
   out b ws WRAP-OF {: w:^ :}
   out w WRAP-OPEN @ +REL out b +BINDING out w WRAP-CLOSE @ +REL ;

\ Appends `SELECT <cols> FROM ... WHERE ...` of b in cols' running forms;
\ b's binding k is column k: every branch binds the same variables in order.
: +OPEN-BRANCH ( ^plan ^rel ^relation ^VEC:vector<binding>
      ^VEC:vector<wrap> bool -- )
   {: plan out:^ b:^ cols:^ ws:^ ok:bool :}
   b RELATION-BINDINGS @ {: bs:^ :}
   out s" SELECT" +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if out s" ," +SQL then
      cols i VEC:AT {: c:^ :}
      out s"  " +SQL plan out bs i VEC:AT c BINDING-SHAPE @ ws +OPEN-VALUE
      out s"  AS " +SQL out c BINDING-VAR @ +NAME
   loop
   plan out b cols VEC:COUNT s" " ok +TAIL ;

\ Folds branch b, at index k, into the columns cols and appends it to
\ out, after ` UNION ALL ` unless it is the first.
: +FOLDED ( n ^relation ^plan ^rel ^VEC:vector<binding>
      ^VEC:vector<wrap> bool -- )
   {: k:n b:^ plan out:^ cols:^ ws:^ ok:bool :}
   plan cols k 0= b +BRANCH-COLUMNS
   k 0<> if out s"  UNION ALL " +TEXT then
   plan out b cols ws ok +OPEN-BRANCH ;

\ Fills the wraps of each column that ended a term.
: CLOSE-FORMS ( ^plan ^VEC:vector<binding> ^VEC:vector<wrap> -- )
   {: plan cols:^ ws:^ :}
   ws VEC:COUNT 0 ?do
      ws i VEC:AT {: w:^ :}
      cols cols w WRAP-VAR @ FIND-VAR VEC:AT BINDING-SHAPE @ 0< if
         w WRAP-OPEN @ {: v:^ :}
         v plan w WRAP-SHAPE @ SHAPE@ SHAPE-OUT @ +SQL v s" (" +SQL
         w WRAP-CLOSE @ s" )" +SQL
      then
   loop ;

\ Appends `SELECT alias.*, <cols> FROM ... WHERE ...`: the CTE's columns,
\ then arm a's as cols presents them; answers the NULL chain.
: +ARM ( ^plan ^rel ^relation str ^VEC:vector<binding> ^rel -- ^rel )
   {: plan out:^ a:^ alias:str cols:^ ch:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan a cols PRESENTED {: u:^ :}
   u RELATION-BINDINGS @ {: bs:^ :}
   out s" SELECT " +SQL out alias +SQL out s" .*" +SQL
   bs VEC:COUNT 0<> if
      out s" ," +SQL
      bs 0 VEC:AT {: b:^ :} plan out b b BINDING-SHAPE @ +COLUMN
   then
   plan out a u 1 ch +PRESENTED-LIST {: nc:^ :}
   plan out u +FROM-WHERE
   work mark ARENA:CUT nc ;

\ Appends the branches as the union of columns cols presents them, each
\ WHERE a column ok where ok holds.
: +UNION-ALL ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding> bool
      -- )
   {: plan out:^ branches:^ cols:^ ok:bool :}
   NULL-PTR branches VEC:COUNT 0 ?do
      {: ch:^ :}
      i 0<> if out s"  UNION ALL " +TEXT then
      plan out branches i VEC:AT cols s" " ok ch +BRANCH
   loop drop ;

\ Appends the branches as one UNION ALL derived table of columns cols, as
\ +UNION-ALL writes them.
: +UNION-TEXT ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding>
      bool -- )
   {: plan out:^ branches:^ cols:^ ok:bool :}
   out s" (" +TEXT plan out branches cols ok +UNION-ALL out s" )" +TEXT ;

\ The branches as one UNION ALL derived table, as +UNION-ALL writes them,
\ and its columns.
: UNION-TABLE ( ^plan ^VEC:vector<relation> bool
      -- ^rel ^VEC:vector<binding> )
   {: plan branches:^ ok:bool :}
   plan branches COLUMNS {: cols:^ :}
   plan NEW-SQL {: out:^ :}
   plan out branches cols ok +UNION-TEXT out cols ;

\ The relation as a derived table, and its columns.
: SUBSELECT ( ^plan ^relation -- ^rel ^VEC:vector<binding> )
   {: plan r:^ :}
   plan NEW-SQL {: out:^ :}
   out s" (" +TEXT plan out r +SELECT out s" )" +TEXT
   out r RELATION-BINDINGS @ ;

\ Appends derived table t under the alias to from.
: +AS-OF ( ^rel ^rel str -- )
   {: t:^ from:^ alias:str :}
   from t +REL from s"  AS " +TEXT from alias +TEXT ;

\ Appends the derived table under a new alias to from; answers the alias.
: +AS ( ^plan ^rel ^rel -- str )
   {: plan t:^ from:^ :}
   plan NEXT-ALIAS {: alias:str :} t from alias +AS-OF alias ;

\ b binds column c of the derived table under alias, each leaf's copies
\ what c copies; b may be c.
: SET-COLUMN ( ^plan ^binding str ^binding -- )
   {: plan b:^ alias:str c:^ :}
   c BINDING-VAR @ {: var:n :}
   c BINDING-ALWAYS @ {: always:bool :} c COPIED {: copied:n :}
   b var c BINDING-SHAPE @ plan alias var COLUMN-OF
      c BINDING-TERM @ SET-BINDING
   always b BINDING-ALWAYS !
   copied b BINDING-SQL @ REL-COPIES ! ;

\ Each binding of cols becomes, in place, its column of the derived table
\ under alias.
: RELABEL ( ^plan str ^VEC:vector<binding> -- )
   {: plan alias:str cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :} plan c alias c SET-COLUMN
   loop ;

\ The columns cols of a derived table under alias as bindings there, of
\ the allocator, with room for n bindings beyond them.
: ALIASED-IN ( ^plan ^ALLOC:allocator str ^VEC:vector<binding> n
      -- ^VEC:vector<binding> )
   {: plan al:^ alias:str cols:^ k:n :}
   al cols VEC:COUNT k + BINDINGS-IN {: occs:^ :}
   cols VEC:COUNT 0 ?do
      plan occs VEC:PUSH alias cols i VEC:AT SET-COLUMN
   loop occs ;

: ALIASED ( ^plan str ^VEC:vector<binding> -- ^VEC:vector<binding> )
   {: plan alias:str cols:^ :} plan plan AL alias cols 0 ALIASED-IN ;

\ Appends the derived table under a new alias to from and answers its
\ columns as bindings there, and the alias.
: +TABLE-ALIAS ( ^plan ^rel ^VEC:vector<binding> ^rel
      -- ^VEC:vector<binding> str )
   {: plan t:^ cols:^ from:^ :}
   plan t from +AS {: alias:str :}
   plan alias cols ALIASED alias ;

: +TABLE ( ^plan ^rel ^VEC:vector<binding> ^rel
      -- ^VEC:vector<binding> )
   +TABLE-ALIAS drop ;

\ b's variable may be missing on a row.
: MAY-MISS ( ^binding -- ) false swap BINDING-ALWAYS ! ;

\ The list drops its bindings of the variables the scope binds; the
\ others keep their order.
: DROP-MET ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR 0< if
         list over VEC:AT o MOVE-BINDING 1+
      then
   loop list swap VEC:RESIZE ;

\ The list keeps only its bindings of the variables the scope binds, in
\ their order.
: KEEP-MET ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR -1 > if
         list over VEC:AT o MOVE-BINDING 1+
      then
   loop list swap VEC:RESIZE ;

\ The list's bindings move up behind copies of the scope's.
: SCOPE-FIRST ( ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: scope:^ list:^ :}
   scope VEC:COUNT {: s:n :} list VEC:COUNT {: m:n :}
   list s m + VEC:RESIZE
   m 0 ?do
      m 1- i - {: k:n :}
      list s k + VEC:AT list k VEC:AT MOVE-BINDING
   loop
   s 0 ?do list i VEC:AT scope i VEC:AT MOVE-BINDING loop ;

\ Meets the optional list into r's bindings as MEET-ALL does; a list longer
\ than the scope is consumed: r adopts it, the scope's bindings first.
: ADOPT-ALL ( ^plan ^relation ^VEC:vector<binding> ^clause -- )
   {: plan r:^ list:^ where:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   list VEC:COUNT scope VEC:COUNT <= if
      plan scope list where true MEET-ALL exit
   then
   list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR -1 > if
         plan scope o where true MEET
      else o MAY-MISS then
   loop
   scope list DROP-MET scope list SCOPE-FIRST
   list r RELATION-BINDINGS ! ;

\ Appends the OPTIONAL's derived table under a new alias to r's FROM; its
\ columns, rewritten in place, meet r's bindings in on and r may adopt them.
: ADOPT-TABLE ( ^plan ^rel ^VEC:vector<binding> ^relation
      ^clause -- )
   {: plan t:^ cols:^ r:^ on:^ :}
   plan t r RELATION-FROM @ +AS {: alias:str :}
   plan alias cols RELABEL plan r cols on ADOPT-ALL ;

\ Joins the derived table into r under the alias it answers, less what it
\ SETTLED; columns meet by the plan's column binding: the item's stay for LATE.
: JOIN-TABLE ( ^plan ^rel ^VEC:vector<binding> ^relation -- str )
   {: plan t:^ cols:^ r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan scope cols SETTLED {: done:^ :}
   plan t r RELATION-FROM @ +AS {: alias:str :}
   plan PLAN-COLUMN @ {: b:^ :}
   cols VEC:COUNT 0 ?do
      plan b alias cols i VEC:AT SET-COLUMN
      plan scope b r RELATION-WHERE @ false MEET
   loop r done FORGET-ALL alias ;

\ The derived table's rows whose columns meet the substitution.
: SUBSTITUTED ( ^plan ^rel ^VEC:vector<binding> -- ^rel )
   {: plan t:^ cols:^ :}
   plan PLAN-OUTER @ BINDS-ANY? 0= if t exit then
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan t cols from +TABLE {: occs:^ :}
   occs VEC:COUNT 0 ?do plan occs i VEC:AT where +OUTER loop
   where CLAUSE-EMPTY? if t exit then
   plan NEW-SQL {: out:^ :}
   out s" (SELECT * FROM " +TEXT out from +REL plan out where +WHERE
   out s" )" +TEXT out ;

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

\ Whether the query may group a union of n branches per branch, which
\ writes each key and aggregate per branch: none may call EXISTS; their
\ copies stay in MOST.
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
\ item from its one run of src's F, which PRUNE leaves, in its rs entry.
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

\ Runs q with the plan's AL and TEXTS on a relation build makes with those
\ of a region of its own, ended after q; answers q's answer. Regions nest.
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
: +UNION-BRANCH ( n ^relation ^plan ^rel ^VEC:vector<binding> bool ^^rel
      -- )
   {: k:n b:^ plan out:^ cols:^ ok:bool ch:^ :}
   k 0<> if out s"  UNION ALL " +TEXT then
   plan out b cols s" " ok ch @ +BRANCH ch ! ;

\ Appends `(`, the item's branches by one ANY-BRANCH pass as the union of
\ columns cols, and `)`; where ok holds, of a rows union, WHERE column ok.
: +UNION-OF ( ^plan ^rel ^item ^VEC:vector<binding> bool -- )
   {: plan out:^ it:^ cols:^ ok:bool :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 1 [type] ^rel VEC:NEW 0 VEC:AT {: ch:^ :}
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

\ Joins a union item: empty where BRANCHES-READ?, else the table UNION-START
\ wrote unless it may join by arms; the group tests a rows union's ok column.
: UNION-SQL ( ^plan ^item bool ^relation -- )
   {: plan it:^ rows:bool group:^ :}
   group RELATION-FROM @ s"  CROSS JOIN " +SEP
   it ITEM-UNION-COLUMNS @ {: cols:^ :}
   plan it BRANCHES-READ? if
      plan NEW-SQL {: t:^ :}
      t group RELATION-UNION-TABLE !
      plan t cols group JOIN-TABLE drop exit
   then
   it ITEM-UNION-TABLE @ {: first:^ :}
   first NULL-PTR = if
      plan NEW-SQL {: out:^ :} plan out it cols rows +UNION-OF out
   else first then {: t:^ :}
   plan t cols group JOIN-TABLE {: alias:str :}
   rows 0= if exit then
   plan NEW-SQL {: ok:^ :}
   ok alias +SQL ok s" .ok" +SQL plan group RELATION-WHERE @ ok +NAMED ;

\ A layer of the scope's own bindings over the substitution, with no
\ condition: each slot meets it.
: SEEN ( ^plan ^VEC:vector<binding> -- ^layer )
   {: plan scope:^ :} plan scope plan PLAN-OUTER @ NEW-LAYER ;

\ Whether the datatypes are iri and other alone.
: ONLY$? ( ^VEC:vector<datatype> str str -- bool )
   {: list:^ iri:str other:str :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ {: d:str :}
      d iri STR:= d other STR:= or 0= if false unloop exit then
   loop list iri LISTED$? list other LISTED$? and ;

\ Whether the datatypes are xsd:date, xsd:gYear and xsd:gYearMonth alone.
: DATES$? ( ^VEC:vector<datatype> -- bool )
   {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ {: d:str :}
      d s" http://www.w3.org/2001/XMLSchema#date" STR:=
      d s" http://www.w3.org/2001/XMLSchema#gYear" STR:= or
      d s" http://www.w3.org/2001/XMLSchema#gYearMonth" STR:= or
      0= if false unloop exit then
   loop true ;

\ Whether shape k has type t and holds iri and other literals alone.
: CLASS? ( ^plan n str str str -- bool )
   {: plan k:n t:str iri:str other:str :}
   plan k SHAPE@ {: y:^ :}
   y SHAPE-TYPE @ t STR:=CI 0= if false exit then
   y SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF false ENDOF
      literals OF iri other ONLY$? ENDOF
   ;MATCH ;

\ Whether shape k holds xsd:integer and xsd:decimal, its values numeric.
\ A float or double column stays generic: its native sum raises on
\ overflow, where sparql.sum answers unbound, and its min and max do
\ not tell -0 from 0, which ORDER BY's order does.
: NUMBERS? ( ^plan n -- bool )
   s" numeric" s" http://www.w3.org/2001/XMLSchema#integer"
   s" http://www.w3.org/2001/XMLSchema#decimal" CLASS? ;

\ Whether shape k holds strings, its values text.
: STRINGS? ( ^plan n -- bool )
   s" text" s" http://www.w3.org/2001/XMLSchema#string"
   s" http://www.w3.org/2001/XMLSchema#string" CLASS? ;

\ Whether shape k holds xsd:dateTime alone, its values instants.
: INSTANTS? ( ^plan n -- bool )
   s" timestamptz" s" http://www.w3.org/2001/XMLSchema#dateTime"
   s" http://www.w3.org/2001/XMLSchema#dateTime" CLASS? ;

\ Whether shape k holds xsd:time alone, its values times of day.
: TIMES? ( ^plan n -- bool )
   s" time" s" http://www.w3.org/2001/XMLSchema#time"
   s" http://www.w3.org/2001/XMLSchema#time" CLASS? ;

\ Whether shape k has a `day` and holds the datatypes DATES$? admits,
\ its values dates.
: DAYS? ( ^plan n -- bool )
   SHAPE@ {: y:^ :}
   y SHAPE-DAY @ STR:LEN 0= if false exit then
   y SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF false ENDOF
      literals OF DATES$? ENDOF
   ;MATCH ;

\ The expression's binding, a variable's in the plan's scope, when
\ native; else NULL-PTR.
: NATIVE-VAR ( ^plan n -- ^binding )
   {: plan e:n :}
   plan TREE e NODE-K N-VAR <> if NULL-PTR exit then
   plan plan PLAN-SCOPE @ plan e VAR LOOKUP {: b:^ :}
   b NULL-PTR = if b exit then
   b BINDING-SHAPE @ 0< if NULL-PTR else b then ;

\ The classes of a comparison's operands that compare natively.
1 constant NUMERIC
2 constant TEXTUAL
3 constant INSTANT
4 constant DAY
5 constant TIME

\ Whether the time has no zone or UTC's, which keeps it on its day; an
\ ill-formed one that passes is NULL natively and generically.
: UTC-TIME? ( str -- bool )
   {: t:str :}
   t s" Z" STR:ENDS-WITH? t s" +00:00" STR:ENDS-WITH? or
   t s" -00:00" STR:ENDS-WITH? or if true exit then
   t STR:LEN 6 < if true exit then
   t STR:DATA t STR:LEN + 6 - c@ {: c:n :}
   c [char] + <> c [char] - <> and ;

\ The literal's class, 0 for none.
: LITERAL-CLASS ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e NODE-K N-LITERAL <> if 0 exit then
   plan e NODE-KNOWN KNOWN-TERM-DATATYPE @ {: d:str :}
   d s" http://www.w3.org/2001/XMLSchema#integer" STR:=
   d s" http://www.w3.org/2001/XMLSchema#decimal" STR:= or
   if NUMERIC exit then
   d s" http://www.w3.org/2001/XMLSchema#string" STR:=
   if TEXTUAL exit then
   d s" http://www.w3.org/2001/XMLSchema#dateTime" STR:=
   if INSTANT exit then
   d s" http://www.w3.org/2001/XMLSchema#date" STR:=
   if DAY exit then
   d s" http://www.w3.org/2001/XMLSchema#time" STR:=
   plan TREE e TEXT$ UTC-TIME? and if TIME else 0 then ;

\ Operand e's class: a natively bound variable's shape's, else a
\ literal's.
: OPERAND-CLASS ( ^plan n -- n )
   {: plan e:n :}
   plan e NATIVE-VAR {: b:^ :}
   b NULL-PTR = if plan e LITERAL-CLASS exit then
   b BINDING-SHAPE @ {: y:n :}
   plan y NUMBERS? if NUMERIC exit then
   plan y STRINGS? if TEXTUAL exit then
   plan y INSTANTS? if INSTANT exit then
   plan y DAYS? if DAY exit then
   plan y TIMES? if TIME else 0 then ;

\ Folds operand e into class c of the operands before it, -1 before the
\ first: 0 once two differ or one has none.
: JOIN-CLASS ( ^plan n n -- n )
   {: plan c:n e:n :}
   plan e OPERAND-CLASS {: x:n :}
   c 0< if x exit then
   c x = if c else 0 then ;

\ The binding of the comparison's first natively bound operand, else
\ NULL-PTR.
: PAIR-NATIVE ( ^plan n -- ^binding )
   {: plan e:n :} plan TREE {: state :}
   plan state e NODE-A@ NATIVE-VAR dup NULL-PTR <> if exit then drop
   plan state e NODE-B@ NATIVE-VAR ;

\ The class the comparison's operands share, else 0, as for no natively
\ bound operand or two for DAY.
: PAIR-CLASS ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   plan e PAIR-NATIVE NULL-PTR = if 0 exit then
   plan plan -1 state e NODE-A@ JOIN-CLASS state e NODE-B@ JOIN-CLASS
   {: c:n :}
   c DAY <> if c exit then
   plan state e NODE-A@ NATIVE-VAR NULL-PTR =
   plan state e NODE-B@ NATIVE-VAR NULL-PTR = or if c else 0 then ;

\ The binding of the first natively bound operand of `a IN (list)`,
\ else NULL-PTR.
: IN-NATIVE ( ^plan n -- ^binding )
   {: plan e:n :} plan TREE {: state :}
   plan state e NODE-A@ NATIVE-VAR dup NULL-PTR <> if exit then drop
   state e NODE-B@ begin dup 0<> while
      {: each:n :}
      plan state each NODE-A@ NATIVE-VAR dup NULL-PTR <> if exit then
      drop state each NODE-B@
   repeat drop NULL-PTR ;

\ How many of `a IN (list)`'s operands are natively
\ bound.
: NATIVES ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   plan state e NODE-A@ NATIVE-VAR NULL-PTR <> if 1 else 0 then
   state e NODE-B@ begin dup 0<> while
      {: c:n each:n :}
      plan state each NODE-A@ NATIVE-VAR NULL-PTR <>
      if c 1 + else c then state each NODE-B@
   repeat drop ;

\ The class `a IN (list)`'s operands share, else 0, as for an empty
\ list (SQL's IN takes none), no natively bound operand, or two for DAY.
: IN-CLASS ( ^plan n -- n )
   {: plan e:n :} plan TREE {: state :}
   state e NODE-B@ 0= if 0 exit then
   plan e IN-NATIVE NULL-PTR = if 0 exit then
   plan -1 state e NODE-A@ JOIN-CLASS
   state e NODE-B@ begin dup 0<> while
      {: c:n each:n :}
      plan c state each NODE-A@ JOIN-CLASS state each NODE-B@
   repeat drop {: c:n :}
   c DAY = plan e NATIVES 1 > and if 0 else c then ;

\ Appends `f(` the term node's value `,` its datatype `)`: SQL reader f
\ of a literal's value, such as sparql.instant.
: +READ-LITERAL ( ^plan ^rel str n -- )
   {: plan v:^ f:str e:n :}
   v f +SQL v s" (" +SQL plan v e +TERM-ARG v s" ->>'value'," +SQL
   plan v e +TERM-ARG v s" ->>'datatype')" +SQL ;

\ Appends operand e of class c: a variable's column or `day`; a number
\ through sparql.numeric, as k's `in` is NULL for a term k's shape lacks.
: +NATIVE ( ^plan ^rel n ^binding n -- )
   {: plan v:^ c:n k:^ e:n :}
   plan e NATIVE-VAR {: b:^ :}
   b NULL-PTR <> c DAY = and if
      v plan b BINDING-SHAPE @ SHAPE@ SHAPE-DAY @ b +CALL-OF exit
   then
   b NULL-PTR <> if v b +BINDING exit then
   c NUMERIC = if plan v s" sparql.numeric" e +CALL-TERM exit then
   c INSTANT = if plan v s" sparql.instant" e +READ-LITERAL exit then
   c TIME = if plan v s" sparql.time_of_day" e +READ-LITERAL exit then
   c DAY = if
      v s" timezone('UTC'," +SQL plan v s" sparql.instant" e +READ-LITERAL
      v s" )" +SQL exit
   then
   plan v plan k BINDING-SHAPE @ SHAPE@ SHAPE-IN @ e +CALL-TERM ;

\ Appends that native binding k is constant c: where KEY-FITS?, the key
\ match the store makes the same; c's parameter is numbered even for `false`.
: +FIXED-TERM ( ^plan ^rel ^binding n -- )
   {: plan v:^ k:^ c:n :}
   plan k c KEY-FITS? if
      plan c k BINDING-KEY @ k BINDING-ALIAS @ v +KEY-MATCH drop exit
   then
   plan c TERM-PARAMETER drop
   k BINDING-SHAPE @ {: shape:n :}
   plan shape plan c NODE-KNOWN HOLDS? 0= if v s" false" +SQL exit then
   v k +BINDING v s"  = " +SQL
   plan v plan shape SHAPE@ SHAPE-IN @ c +CALL-TERM ;

: FIXED-SQL ( ^plan ^binding n -- ^rel )
   {: plan k:^ c:n :} plan NEW-SQL {: v:^ :} plan v k c +FIXED-TERM v ;

\ Appends that binding k is a member of the list, `(<fixed> OR ...)`.
: +FIXED-OR ( ^plan ^binding n ^rel -- )
   {: plan k:^ list:n v:^ :}
   v s" (" +SQL
   list begin dup 0<> while
      {: each:n :}
      each list <> if v s"  OR " +SQL then
      plan v k plan TREE each NODE-A@ +FIXED-TERM
      plan TREE each NODE-B@
   repeat drop v s" )" +SQL ;

\ Adds that variable e is constant c, when they are such and e native;
\ where keyed is set, only as the key match KEY-FITS? allows.
: +FIXED ( ^plan n n bool ^clause -- )
   {: plan e:n c:n keyed:bool where:^ :}
   plan TREE c CONSTANT? 0= if exit then
   plan e NATIVE-VAR {: k:^ :}
   k NULL-PTR = if exit then
   keyed plan k c KEY-FITS? 0= and if exit then
   plan where plan k c FIXED-SQL k BINDING-SQL @ NULL-PTR +STRICT ;

: +FIXED-EITHER ( ^plan n n bool ^clause -- )
   {: plan a:n b:n keyed:bool where:^ :}
   plan a b keyed where +FIXED plan b a keyed where +FIXED ;

\ A lowered comparison (PAIR-CLASS) is its own native equality, so it
\ adds only a key match.
: +EQUAL-FIXED ( ^plan n ^clause -- )
   {: plan e:n where:^ :}
   plan TREE e NODE-A@ {: a:n :} plan TREE e NODE-B@ {: b:n :}
   plan a UNTYPED? plan b UNTYPED? or 0= if exit then
   plan a b plan e PAIR-CLASS 0<> where +FIXED-EITHER ;

: +SAME-FIXED ( ^plan n ^clause -- )
   {: plan call:n where:^ :}
   plan TREE {: state :}
   state call NODE-A@ {: list:n :}
   plan state list NODE-A@ state state list NODE-B@ NODE-A@
      false where +FIXED-EITHER ;

\ Adds that native a of `a IN (list)` is one of its UNTYPED? constants: a key
\ match where KEYED-LIST?, else, unless IN-CLASS lowers it, +FIXED-TERM ORed.
: +IN-FIXED ( ^plan n ^clause -- )
   {: plan e:n where:^ :}
   plan TREE {: state :}
   state e NODE-B@ {: list:n :}
   plan list ALL-UNTYPED? 0= if exit then
   plan state e NODE-A@ NATIVE-VAR {: k:^ :}
   k NULL-PTR = if exit then
   k BINDING-KEY @ {: key:^ :} k BINDING-SHAPE @ {: shape:n :}
   plan key shape list KEYED-LIST? {: keyed:bool :}
   keyed 0= plan e IN-CLASS 0<> and if exit then
   plan NEW-SQL {: v:^ :}
   keyed if plan key shape k BINDING-ALIAS @ list v +KEYED-IN
   else plan k list v +FIXED-OR then
   plan where v k BINDING-SQL @ NULL-PTR +STRICT ;

\ Adds the native equalities the test's conjuncts imply.
: +IMPLIED ( ^plan n ^clause -- )
   {: plan e:n where:^ :}
   plan TREE {: state :}
   state e s" &&" INFIX? if
      plan state e NODE-A@ where RECURSE
      plan state e NODE-B@ where RECURSE exit
   then
   state e s" =" INFIX? if plan e where +EQUAL-FIXED exit then
   state e s" IN" INFIX? if plan e where +IN-FIXED exit then
   state e NODE-K N-CALL <> if exit then
   state e s" SAMETERM" CALL-IS? if plan e where +SAME-FIXED then ;

\ Whether PARSE marked node n volatile.
: VOLATILE? ( ^syntax n -- bool ) NODE-FLAGS@ F-VOLATILE and 0<> ;

\ Whether node n, evaluated in place, makes a BUILDS? call; its own
\ query's aggregate calls are columns of the grouped SELECT.
: BUILT? ( ^syntax n -- bool ) NODE-FLAGS@ F-BUILDS and 0<> ;

\ Adds the expression's test, then the equalities it implies.
: +TEST ( ^plan ^VEC:vector<binding> n ^clause -- )
   {: plan scope:^ e:n where:^ :}
   plan PLAN-SCOPE @ {: outer:^ :}
   plan PLAN-OUT @ {: out:^ :}
   plan NEW-SQL {: v:^ :}
   plan scope SEEN plan PLAN-SCOPE ! v plan PLAN-OUT !
   plan e SQL-TEST out plan PLAN-OUT !
   plan TREE e VOLATILE? if plan where v +FRESH
   else plan where v +CONDITION then
   plan e where +IMPLIED outer plan PLAN-SCOPE ! ;

: +FILTER ( ^plan ^VEC:vector<binding> n ^clause -- )
   {: plan scope:^ filter:n where:^ :}
   plan scope plan TREE filter NODE-A@ where +TEST ;

\ The group with its FILTERs on all its bindings; a FILTER leaves its
\ solutions no union's.
: CLOSED ( ^plan n ^VEC:vector<item> -- ^relation )
   {: plan group:n given:^ :}
   plan group given GROUP-SQL {: r:^ filters:^ :}
   filters VEC:COUNT 0<> if
      plan r WRITE-WHOLE NULL-PTR r RELATION-BRANCHES !
      NULL-PTR r RELATION-UNION-ITEM !
   then
   filters VEC:COUNT 0 ?do
      plan r RELATION-BINDINGS @ filters i VEC:AT @ r RELATION-WHERE @
         +FILTER
   loop r ;

\ A nested group: its relation as a derived table.
: GROUP-ITEM ( ^plan ^VEC:vector<item> ^relation -- )
   {: plan items:^ r:^ :}
   r RELATION-EMPTY @ if
      plan items plan NEW-SQL r RELATION-BINDINGS @ true CHILD-ITEM
      exit
   then plan r WRITE-WHOLE plan items plan r SUBSELECT false CHILD-ITEM ;

\ A copy of the columns in the allocator: a sql rel not LASTING? as a rel
\ of the texts, a spread and its recs copied, the rest as they are.
: COPY-COLUMNS ( ^VEC:vector<binding> ^ALLOC:allocator ^texts
      -- ^VEC:vector<binding> )
   {: cols:^ al:^ ts:^ :}
   al cols VEC:COUNT BINDINGS-IN {: copy:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT copy COPY-BINDING copy LAST {: b:^ :}
      b BINDING-SQL @ {: sql:^ :}
      sql LASTING? 0= if
         ts NEW-REL {: v:^ :} v sql +REL v b BINDING-SQL !
      then
      b BINDING-SPREAD @ {: sp:^ :}
      sp NULL-PTR <> if
         al [type] spread ALLOC:NEW {: c:^ :}
         sp SPREAD-SLOT @ c SPREAD-SLOT ! sp SPREAD-ALIAS @ c SPREAD-ALIAS !
         sp SPREAD-RECS @ {: recs:^ :}
         al recs LEN [type] n VEC:NEW {: rs:^ :}
         recs LEN 0 ?do recs i VEC:AT @ rs i VEC:AT ! loop
         rs c SPREAD-RECS ! c b BINDING-SPREAD !
      then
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
   r RELATION-EMPTY @ {: empty:bool :}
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

\ Adds a copy of r, not statically empty, to the branches; the copy keeps
\ r's union: its chain's branches, or its source union's item and table.
: +RELATION ( ^plan ^VEC:vector<relation> ^relation -- )
   {: plan branches:^ r:^ :}
   branches VEC:PUSH {: c:^ :}
   r RELATION-FROM @ r RELATION-WHERE @ r RELATION-BINDINGS @
   c INIT-RELATION
   r RELATION-BRANCHES @ c RELATION-BRANCHES !
   r RELATION-UNION-ITEM @ c RELATION-UNION-ITEM !
   r RELATION-UNION-TABLE @ c RELATION-UNION-TABLE !
   false c RELATION-EMPTY ! ;

\ Adds the group to the branches unless it is statically empty.
: +GROUP ( ^plan ^VEC:vector<relation> n ^VEC:vector<item> -- )
   {: plan branches:^ group:n given:^ :}
   plan group given CLOSED {: r:^ :}
   r RELATION-EMPTY @ if exit then
   plan branches r +RELATION ;

\ How many branches a solutions' union has: its source union item's
\ sources where it has one, else its kept branches.
: BRANCH-COUNT ( ^plan ^VEC:vector<relation> ^item -- n )
   {: plan bs:^ u:^ :}
   u NULL-PTR <> if plan u ORIGIN-COUNT else bs LEN then ;

\ Whether a branch binds var: of a source union item, a column of its
\ union's columns, else of the kept branches' bindings.
: MADE? ( ^VEC:vector<relation> ^item n -- bool )
   {: bs:^ u:^ var:n :}
   u NULL-PTR <> if
      u ITEM-UNION-COLUMNS @ var FIND-VAR -1 > exit
   then
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-BINDINGS @ var FIND-VAR -1 >
      if true unloop exit then
   loop false ;

\ Whether r is its union's two or more branches with constants added: no
\ condition, and each binding no branch makes is KNOWN.
: CARRIES? ( ^plan ^relation -- bool )
   {: plan r:^ :}
   r RELATION-BRANCHES @ {: bs:^ :}
   r RELATION-UNION-ITEM @ {: u:^ :}
   plan bs u BRANCH-COUNT 2 < if false exit then
   r RELATION-WHERE @ CLAUSE-EMPTY? 0= if false exit then
   r RELATION-BINDINGS @ {: own:^ :}
   own VEC:COUNT 0 ?do
      own i VEC:AT {: b:^ :}
      bs u b BINDING-VAR @ MADE? 0= b BINDING-SHAPE @ KNOWN <> and
      if false unloop exit then
   loop true ;

\ The bindings of r that none of its union's branches makes, in the
\ work arena; NULL-PTR for none.
: CONSTANTS ( ^plan ^relation -- ^VEC:vector<binding> )
   {: plan r:^ :}
   r RELATION-BRANCHES @ {: bs:^ :}
   r RELATION-UNION-ITEM @ {: u:^ :}
   r RELATION-BINDINGS @ {: own:^ :}
   NULL-PTR own VEC:COUNT 0 ?do
      own i VEC:AT {: c:^ :}
      bs u c BINDING-VAR @ MADE? 0= if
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
   b RELATION-FROM @ b RELATION-WHERE @ list c INIT-RELATION c ;

: +LEAF ( ^VEC:vector<leaf> ^relation ^VEC:vector<binding> -- )
   {: flat:^ b:^ cs:^ :}
   flat VEC:PUSH {: f:^ :} b f LEAF-BRANCH ! cs f LEAF-CONSTANTS ! ;

\ Adds r's branches bs to flat, each with r's constants.
: +CARRIED ( ^plan ^VEC:vector<leaf> ^relation ^VEC:vector<relation> -- )
   {: plan flat:^ r:^ bs:^ :}
   plan r CONSTANTS {: cs:^ :}
   bs VEC:COUNT 0 ?do flat bs i VEC:AT cs +LEAF loop ;

\ How many leaves FLAT lists for the given branches, or BRANCH-COUNT's for
\ source union item u, whose branches carry none.
: FLAT-COUNT ( ^plan ^VEC:vector<relation> ^item -- n )
   {: plan given:^ u:^ :}
   u NULL-PTR <> if plan given u BRANCH-COUNT exit then
   0 given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? if
         plan r RELATION-BRANCHES @ r RELATION-UNION-ITEM @ BRANCH-COUNT
      else 1 then +
   loop ;

\ The given branches' leaves, in the work arena: the branches of each that
\ CARRIES?, BRANCHES-OF into tx, with its constants, else the branch itself.
: FLAT ( ^plan ^VEC:vector<relation> ^texts -- ^VEC:vector<leaf> )
   {: plan given:^ tx:^ :}
   plan WORK-AL 0 [type] leaf VEC:NEW {: flat:^ :}
   flat plan given NULL-PTR FLAT-COUNT VEC:RESERVE
   given VEC:COUNT 0 ?do
      given i VEC:AT {: r:^ :}
      plan r CARRIES? if
         plan r RELATION-BRANCHES @ r RELATION-UNION-ITEM @ tx BRANCHES-OF
         {: bs:^ :} plan flat r bs +CARRIED
      else plan r WRITE-WHOLE flat r NULL-PTR +LEAF then
   loop flat ;

\ The branches, none statically empty, as one UNION ALL derived table
\ and as the item's branches.
: UNION-CHILD ( ^plan ^VEC:vector<item> ^VEC:vector<relation> -- )
   {: plan items:^ branches:^ :}
   branches VEC:COUNT 0= if
      plan items plan NEW-SQL plan 0 NEW-BINDINGS true CHILD-ITEM exit
   then plan items plan branches false UNION-TABLE false CHILD-ITEM
   branches items dup VEC:COUNT 1- VEC:AT ITEM-BRANCHES ! ;

\ A chain of UNIONs: one UNION ALL derived table of its groups.
: UNION-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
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
   plan items branches UNION-CHILD ;

\ Whether GRAPH g reads source k's named graph: any for a variable g, an
\ IRI's own.
: READS? ( ^plan n n -- bool )
   {: plan g:n k:n :}
   plan TREE g VARIABLE? if true exit then
   plan g plan k SOURCE@ SOURCE-ORIGIN @ ORIGIN-GRAPH @ TERM-SAME? ;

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
   r RELATION-EMPTY @ if exit then
   state node NODE-A@ {: g:n :}
   state g VARIABLE? if
      plan 0 NEW-BINDINGS {: own:^ :}
      own plan g VAR KNOWN plan t TERM-LITERAL t BIND
      plan own LAST r RELATION-WHERE @ +OUTER
      plan r RELATION-BINDINGS @ own r RELATION-WHERE @ false MEET-ALL
   then plan branches r +RELATION ;

\ GRAPH g { P } (SPARQL 1.1 section 18.5): P with each named graph that g
\ can be active, a variable g bound to it. One branch is a derived table
\ that keeps its columns' forms.
: GRAPH-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan TREE node NODE-A@ {: g:n :}
   plan AL 0 [type] relation VEC:NEW {: branches:^ :}
   plan PLAN-STORE @ STORE-GRAPHS @ {: firsts:^ :}
   firsts VEC:COUNT 0 ?do
      firsts i VEC:AT @ {: k:n :}
      plan g k READS? if plan branches node k items +GRAPH then
   loop
   branches VEC:COUNT 1 = if
      plan items branches 0 VEC:AT GROUP-ITEM exit
   then plan items branches UNION-CHILD ;

\ An OPTIONAL's group as a derived table.
: SIDE-ITEM ( ^plan ^VEC:vector<item> ^relation -- ^item )
   {: plan items:^ r:^ :}
   plan items 0 NEW-ITEM {: it:^ :}
   N-OPTIONAL it ITEM-MODE !
   plan r SUBSELECT it ITEM-COLUMNS ! it ITEM-TABLE ! it ;

\ Whether an OPTIONAL of the items binds b's variable, which b reads
\ through several columns: each later meeting repeats b's COALESCE.
: MET-SPREAD? ( ^VEC:vector<item> ^binding -- bool )
   {: items:^ b:^ :}
   b BINDING-SPREAD @ NULL-PTR = if false exit then
   items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it ITEM-MODE @ N-OPTIONAL = if
         it ITEM-COLUMNS @ b BINDING-VAR @ FIND-VAR -1 >
         if true unloop exit then
      then
   loop false ;

\ Whether r's FROM holds a join, each binding is NULL on a row a LEFT JOIN
\ extends with NULLs and none is MET-SPREAD? in the group's items so far.
: AS-IS? ( ^VEC:vector<item> ^relation -- bool )
   {: items:^ r:^ :}
   r RELATION-OPTIONAL @ 0= r RELATION-BIND @ or if false exit then
   r RELATION-BRANCHES @ NULL-PTR <> if false exit then
   r RELATION-UNION-ITEM @ NULL-PTR <> if false exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      b BINDING-SHAPE @ KNOWN = if false unloop exit then
      items b MET-SPREAD? if false unloop exit then
   loop true ;

\ An OPTIONAL's or MINUS's group as it is: its FROM, its bindings and its
\ WHERE.
: AS-IS-ITEM ( ^plan ^VEC:vector<item> ^relation n -- ^item )
   {: plan items:^ r:^ mode:n :}
   plan items 0 NEW-ITEM {: it:^ :}
   mode it ITEM-MODE !
   r RELATION-FROM @ it ITEM-TABLE ! r RELATION-WHERE @ it ITEM-WHERE !
   r RELATION-BINDINGS @ it ITEM-COLUMNS ! it ;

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

\ OPTIONAL { P }: P before the FILTERs it has not applied, which the
\ LeftJoin holds, and the branches of P's solutions when they are a union's.
: OPTIONAL-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan PLAN-OPTIONAL @ {: outer:n :}
   plan TREE node NODE-A@ {: group:n :}
   group plan PLAN-OPTIONAL !
   plan group items GROUP-SQL {: r:^ filters:^ :}
   outer plan PLAN-OPTIONAL !
   r RELATION-EMPTY @ if exit then
   items r AS-IS? if plan items r N-OPTIONAL AS-IS-ITEM
   else plan items r SIDE-ITEM then
   {: it:^ :} filters it ITEM-FILTERS !
   r RELATION-BRANCHES @ it ITEM-BRANCHES !
   r RELATION-UNION-ITEM @ it ITEM-UNION-ITEM !
   r RELATION-UNION-TABLE @ it ITEM-UNION-TABLE !
   plan group r ROW-SUBJECT it ITEM-SUBJECT ! ;

: MINUS-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan EDGE-MINUS node NULL-PTR NULL-PTR PUSH-LEVEL
   plan plan TREE node NODE-A@ items CLOSED {: r:^ :}
   plan POP-LEVEL
   r RELATION-EMPTY @ if exit then
   plan items r N-MINUS AS-IS-ITEM drop ;

\ BIND: an item whose place in the fold is its Extend.
: BIND-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   N-BIND plan items node NEW-ITEM ITEM-MODE ! ;

\ The data block's columns: each variable a term, always bound unless an
\ UNDEF is in its column.
: DATA-COLUMNS ( ^plan n -- ^VEC:vector<binding> )
   {: plan node:n :}
   plan TREE {: state :}
   plan 0 NEW-BINDINGS {: cols:^ :}
   0 state node NODE-A@ begin dup 0<> while
      {: k:n list:n :}
      cols plan state list NODE-A@ VAR GENERIC plan PLAN-EMPTY @ s" " BIND
      state state node NODE-B@ k UNDEF-AT? 0= cols LAST BINDING-ALWAYS !
      k 1+ state list NODE-B@
   repeat 2drop cols ;

\ Appends the row `(t,...)`, each term a parameter, UNDEF NULL.
: +DATA-ROW ( ^plan ^rel n -- )
   {: plan v:^ row:n :}
   plan TREE {: state :}
   v s" (" +SQL
   row begin dup 0<> while
      {: list:n :} state list NODE-A@ {: term:n :}
      list row <> if v s" ," +SQL then
      state term NODE-K N-UNDEF = if v s" NULL::jsonb" +SQL
      else plan v term +TERM-ARG then
      state list NODE-B@
   repeat drop v s" )" +SQL ;

\ The data block as a derived table, `(SELECT * FROM (VALUES ...) AS
\ d(vK,...))`; with no variables, one empty solution per row.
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
      plan v state list NODE-A@ +DATA-ROW
      state list NODE-B@
   repeat drop
   v s" ) AS d(" +SQL
   cols VEC:COUNT 0 ?do
      i 0<> if v s" ," +SQL then
      v cols i VEC:AT BINDING-VAR @ +NAME
   loop v s" ))" +SQL v ;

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
   then node items dup VEC:COUNT 1- VEC:AT ITEM-DATA ! ;

\ A VALUES its IN filter lowers, as an item that only narrows: columns would
\ number its variable before later triples' and rename the SQL's columns.
: NARROWING-ITEM ( ^plan ^VEC:vector<item> n -- )
   {: plan items:^ node:n :}
   plan items 0 PUSH-ITEM {: it:^ :}
   NULL-PTR it ITEM-TABLE ! plan 0 NEW-BINDINGS it ITEM-COLUMNS !
   true it -1 NEW-CHOICE CHOICE-ALIVE !
   node it ITEM-DATA ! ;

: NARROWING? ( ^item -- bool )
   {: it:^ :} it ITEM-DATA @ 0<> it ITEM-TABLE @ NULL-PTR = and ;

\ Drops the items NARROWING? holds of, the others kept in order.
: DROP-NARROWING ( ^VEC:vector<item> -- )
   {: items:^ :}
   [type] item width>n {: w:n :}
   0 items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it NARROWING? 0= if
         it BYTE-VIEW over items swap VEC:AT BYTE-VIEW w BYTE-COPY 1+
      then
   loop items swap VEC:RESIZE ;

\ Whether each one-term row's term is UNTYPED? and no two rows hold one;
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
      plan g k READS? if k unloop exit then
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
\ of one source (HOLDS-TRIPLE?) read from one slot, where its IN lowers.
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
   INDEXES
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan t i HOLDS-TRIPLE? if plan swap i +WORK-INDEX then
   loop {: recs:^ :}
   recs LEN 0<> if plan recs 0 RUN-STOP recs LEN = else false then
   if plan recs k ONE-SLOT? else false then
   work mark ARENA:CUT ;

\ Whether a triple of the group before list cell at, or after it with no
\ ORDERED? item between, reads the variable from one slot.
: BOUND-NEAR? ( ^plan n n str -- bool )
   {: plan group:n at:n name:str :}
   plan TREE {: state :}
   state group NODE-A@ begin dup at <> while
      {: list:n :}
      plan state list NODE-A@ name ONE-SLOT-READS? if true exit then
      state list NODE-B@
   repeat
   state swap NODE-B@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: item:n :}
      plan item name ONE-SLOT-READS? if true exit then
      state item ORDERED? if false exit then
      state list NODE-B@
   repeat drop false ;

\ Whether the one-variable VALUES at cell at, of distinct UNTYPED? terms, is
\ `?v IN (terms)`: ?v ends no walk of top, a near triple reads it at one slot.
: RESTRICTS? ( ^plan n n n n -- bool )
   {: plan top:n group:n at:n node:n :}
   plan TREE {: state :}
   state node NODE-A@ {: names:n :}
   state names NODE-B@ 0<> if false exit then
   state node NODE-B@ {: rows:n :}
   rows 0= if false exit then
   plan rows DISTINCT-TERMS? 0= if false exit then
   state state names NODE-A@ TEXT$ {: name:str :}
   plan top top name WALK-ENDED? if false exit then
   plan group at name BOUND-NEAR? ;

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
   plan items u UNION-ITEM ;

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
   NEW-ITEM N-PATH swap ITEM-MODE ! ;

\ s path o expanded into items: `^` swaps s and o, `/` joins two triples
\ on a fresh variable, which the plan records, a `|` chain is one UNION.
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
      plan items plan 0 at s path o PATH-UNION UNION-ITEM exit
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
      list plan TOP-LEVEL LEVEL-CELL !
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
         N-UNION of plan items node UNION-ITEM endof
         N-OPTIONAL of plan items node OPTIONAL-ITEM endof
         N-MINUS of plan items node MINUS-ITEM endof
         N-GRAPH of
            plan node JOINED-GRAPH {: k:n :}
            k 0< if plan items node GRAPH-ITEM else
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
         N-VALUES of
            plan top group list node RESTRICTS? if
               plan node IN-FILTER filters VEC:PUSH !
               plan items node NARROWING-ITEM
            else plan items node VALUES-ITEM then
         endof
         N-SELECT of plan items node SUBQUERY-ITEM endof
         \ N-FILTER: a group holds no other pattern.
         node filters VEC:PUSH !
      endcase
      state list NODE-B@
   repeat drop ;

\ Joins item at, a derived table or a triple of one description source,
\ into r less SETTLED; the drivers after it before index to join this r.
: JOIN-STEP ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ at:n to:n r:^ :}
   items at VEC:AT {: it:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   it ITEM-NODE @ 0<> if
      plan WORK-ARENA {: work:^ :}
      work ARENA:MARK {: mark:n :}
      plan it LIVE-RECS {: recs:^ :}
      plan items at to recs r SINGLE-SQL {: occs:^ :}
      plan scope occs SETTLED {: done:^ :}
      plan scope occs r RELATION-WHERE @ false MEET-ALL
      r done FORGET-ALL
      work mark ARENA:CUT exit
   then
   r RELATION-FROM @ {: from:^ :}
   from s"  CROSS JOIN " +SEP
   plan it ITEM-TABLE @ it ITEM-COLUMNS @ r JOIN-TABLE drop ;

\ Appends the OPTIONAL's table to r's FROM, its columns meeting r's bindings
\ in on: a group in parentheses, its WHERE in on, else a derived table.
: +OPTIONAL-TABLE ( ^plan ^item ^relation ^clause -- )
   {: plan it:^ r:^ on:^ :}
   it ITEM-WHERE @ {: where:^ :}
   where NULL-PTR = if
      plan it ITEM-TABLE @ it ITEM-COLUMNS @ r on ADOPT-TABLE exit
   then
   r RELATION-FROM @ {: from:^ :}
   from s" (" +TEXT from it ITEM-TABLE @ +VIEW from s" )" +TEXT
   plan r it ITEM-COLUMNS @ on ADOPT-ALL
   plan on where ABSORB ;

\ Adds to where the FILTERs, an OPTIONAL's, on the scope's bindings.
: +OPTIONAL-FILTERS ( ^plan ^VEC:vector<binding> ^VEC:vector<n> ^clause
      -- )
   {: plan scope:^ filters:^ where:^ :}
   filters LEN 0 ?do
      plan scope filters i VEC:AT @ where +FILTER
   loop ;

\ Marks for a CTE point in the work arena, the outermost frame depth 1.
: NEW-MARKS ( ^plan -- )
   {: plan :}
   plan WORK-AL {: al:^ :}
   al [type] marks ALLOC:NEW {: m:^ :}
   al plan TREE VAR-COUNT 1+ ALLOC:BYTES drop m MARKS-NAMES !
   al plan PLAN-VARIABLES @ VEC:COUNT ALLOC:BYTES drop m MARKS-BLANKS !
   1 m MARKS-DEPTH ! false m MARKS-ALL !
   m plan PLAN-MARKS ! ;

: +NUMBER-READ ( ^plan n -- )
   {: plan k:n :}
   plan PLAN-MARKS @ {: m:^ :}
   m MARKS-DEPTH @ m MARKS-NAMES @ k + c! ;

: +BLANK-READ ( ^plan n -- )
   {: plan var:n :} 1 plan PLAN-MARKS @ MARKS-BLANKS @ var + c! ;

: BLANK-VAR? ( ^plan n -- bool )
   {: plan var:n :}
   plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ 1 < ;

\ The syntax number of a variable's name.
: NAME-NUMBER ( ^plan n -- n )
   {: plan var:n :}
   plan PLAN-VARIABLES @ var VEC:AT NAME-KEY @ ;

: +VAR-READ ( ^plan n -- )
   {: plan var:n :}
   plan var BLANK-VAR? if plan var +BLANK-READ exit then
   plan plan var NAME-NUMBER +NUMBER-READ ;

\ Marks a variable or blank node read; another term reads nothing.
: +TERM-READ ( ^plan n -- )
   {: plan node:n :}
   plan TREE node NODE-K {: kind:n :}
   kind N-VAR = if plan plan TREE node NODE-VALUE@ +NUMBER-READ exit then
   kind N-BNODE <> if exit then
   plan node plan PLAN-FRAME @ FIND-IN {: var:n :}
   var -1 > if plan var +BLANK-READ then ;

\ Whether node n is COUNT(DISTINCT *), which reads every variable.
: ALL-COUNTED? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K N-CALL <> if false exit then
   state node NODE-FLAGS@ {: flags:n :}
   flags F-STAR and 0<> flags F-DISTINCT and 0<> and ;

: +NAMES-READ ( ^plan n -- )
   {: plan query:n :}
   plan TREE {: state :}
   state query QUERY-NAMES begin dup 0<> while
      {: list:n :} plan state list NODE-A@ +TERM-READ
      state list NODE-B@
   repeat drop ;

\ Marks each variable at or below node n read, an EXISTS's group's too,
\ but of a subquery only its names and of an alias only its expression.
: +NODE-READS ( ^plan n -- )
   {: plan top:n :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      plan node +TERM-READ
      state node ALL-COUNTED? if true plan PLAN-MARKS @ MARKS-ALL ! then
      state node NODE-K {: kind:n :}
      kind N-SELECT = if plan node +NAMES-READ then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      kind N-SELECT = if 0 else
         kind N-ALIAS <> if plan one RECURSE then
         plan two RECURSE plan three RECURSE next
      then
   repeat drop ;

\ Marks the variables pattern n binds that the bindings around it meet;
\ MINUS and FILTER bind none.
: +SCOPE-READS ( ^plan n -- )
   {: plan part:n :}
   plan TREE {: state :}
   state part NODE-K case
      N-GROUP of
         state part NODE-A@ begin dup 0<> while
            {: list:n :} plan state list NODE-A@ RECURSE
            state list NODE-B@
         repeat drop
      endof
      N-UNION of
         plan state part NODE-A@ RECURSE plan state part NODE-B@ RECURSE
      endof
      N-OPTIONAL of plan state part NODE-A@ RECURSE endof
      N-GRAPH of
         plan state part NODE-A@ +TERM-READ
         plan state part NODE-B@ RECURSE
      endof
      N-BIND of plan state part NODE-B@ +TERM-READ endof
      N-SELECT of plan part +NAMES-READ endof
      N-MINUS of endof
      N-FILTER of endof
      \ A triple, an object list, a collection or a VALUES.
      plan part +NODE-READS
   endcase ;

: +GROUP-FILTER-READS ( ^plan n -- )
   {: plan group:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-FILTER = if plan part +NODE-READS then
      state list NODE-B@
   repeat drop ;

\ Marks what a part after the one compiling reads of it.
: +PART-READS ( ^plan n -- )
   {: plan part:n :}
   plan TREE {: state :}
   state part NODE-K case
      N-OPTIONAL of
         plan part +SCOPE-READS
         plan state part NODE-A@ +GROUP-FILTER-READS
      endof
      N-MINUS of plan state part NODE-A@ +SCOPE-READS endof
      N-BIND of plan state part NODE-A@ +NODE-READS endof
      N-FILTER of plan part +NODE-READS endof
      plan part +SCOPE-READS
   endcase ;

: +FILTER-READS ( ^plan ^VEC:vector<n> -- )
   {: plan fs:^ :}
   fs LEN 0 ?do plan fs i VEC:AT @ +NODE-READS loop ;

: +COLUMN-READS ( ^plan ^VEC:vector<binding> -- )
   {: plan cols:^ :}
   cols LEN 0 ?do plan cols i VEC:AT BINDING-VAR @ +VAR-READ loop ;

: +ENDS-READ ( ^plan n -- )
   {: plan triple:n :}
   plan TREE {: state :}
   plan state triple NODE-A@ +TERM-READ
   plan state triple NODE-C@ +TERM-READ ;

\ Marks what the item reads as it folds: a walk's ends, a BIND's
\ expression, else its columns and an OPTIONAL's FILTERs.
: +ITEM-READS ( ^plan ^item -- )
   {: plan it:^ :}
   it ITEM-MODE @ {: mode:n :}
   mode N-PATH = if plan it ITEM-NODE @ +ENDS-READ exit then
   mode N-BIND = if
      plan plan TREE it ITEM-NODE @ NODE-A@ +NODE-READS exit
   then
   plan it ITEM-COLUMNS @ +COLUMN-READS
   mode N-OPTIONAL = if plan it ITEM-FILTERS @ +FILTER-READS then ;

\ Marks what an item built around the pattern compiling reads of it: an
\ OPTIONAL's columns, a BIND's variable, a MINUS nothing, else as folding.
: +BUILT-READS ( ^plan ^item -- )
   {: plan it:^ :}
   it ITEM-MODE @ {: mode:n :}
   mode N-MINUS = if exit then
   mode N-BIND = if
      plan plan TREE it ITEM-NODE @ NODE-B@ +TERM-READ exit
   then
   mode N-OPTIONAL = if plan it ITEM-COLUMNS @ +COLUMN-READS exit then
   plan it +ITEM-READS ;

: +ITEMS-BUILT ( ^plan ^level -- )
   {: plan l:^ :}
   l LEVEL-ITEMS @ {: items:^ :}
   items LEN 0 ?do plan items i VEC:AT +BUILT-READS loop ;

\ Marks object o of a path triple or object list when it is the subject.
: +PATH-AHEAD ( ^plan n n -- )
   {: plan part:n o:n :}
   plan TREE {: state :}
   state state part NODE-B@ NODE-K N-PATH <> if exit then
   state state part NODE-A@ o ONE-NAME? if plan o +TERM-READ then ;

\ Marks the subject and the objects after object o of an object list,
\ which its later triples read, while one remains.
: +OBJECTS-AHEAD ( ^plan n n -- )
   {: plan run:n object:n :}
   plan TREE {: state :}
   state run NODE-A@ {: s:n :}
   state run NODE-C@ object =
   state run NODE-D@ begin dup 0<> while
      {: seen:bool cell:n :} state cell NODE-A@ {: o:n :}
      seen if plan o +TERM-READ plan s +TERM-READ then
      seen o object = or state cell NODE-B@
   repeat 2drop ;

\ Marks the later reads of the part a level compiles: an object list's,
\ a path triple's object that is its subject, a GRAPH's g.
: +PART-AHEAD ( ^plan ^level -- )
   {: plan l:^ :}
   plan TREE {: state :}
   state l LEVEL-CELL @ NODE-A@ {: part:n :}
   state part NODE-K {: kind:n :}
   kind N-GRAPH = if plan state part NODE-A@ +TERM-READ exit then
   kind N-TRIPLE = if plan part state part NODE-C@ +PATH-AHEAD exit then
   kind N-OBJECTS <> if exit then
   l LEVEL-OBJECT @ {: o:n :}
   plan part o +OBJECTS-AHEAD plan part o +PATH-AHEAD ;

: +PARTS-AFTER ( ^plan ^level -- )
   {: plan l:^ :}
   plan TREE {: state :}
   state l LEVEL-CELL @ NODE-B@ begin dup 0<> while
      {: list:n :} plan state list NODE-A@ +PART-READS
      state list NODE-B@
   repeat drop ;

\ Marks what a group around the pattern compiling reads of it.
: +AROUND-READS ( ^plan ^level -- )
   {: plan l:^ :}
   plan l +ITEMS-BUILT
   plan l LEVEL-FILTERS @ +FILTER-READS
   plan l +PARTS-AFTER plan l +PART-AHEAD ;

\ Marks what the folding group reads after item it: its items neither
\ folded nor it, and its pending FILTERs.
: +FOLD-READS ( ^plan ^level ^item -- )
   {: plan l:^ it:^ :}
   l LEVEL-ITEMS @ {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :}
      x ITEM-FOLDED @ 0= x it <> and if plan x +ITEM-READS then
   loop
   plan l LEVEL-FILTERS @ +FILTER-READS ;

: +PROJECTION-READS ( ^plan n -- )
   {: plan list:n :}
   plan TREE {: state :}
   list begin dup 0<> while
      {: cell:n :} state cell NODE-A@ {: e:n :}
      state e NODE-K N-ALIAS = if plan e +NODE-READS then
      state cell NODE-B@
   repeat drop ;

\ Marks what the query's modifiers read: ORDER BY's, and unless only
\ that, GROUP BY's and HAVING's.
: +MODIFIER-READS ( ^plan n bool -- )
   {: plan query:n every:bool :}
   plan TREE {: state :}
   state query NODE-D@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: m:n :}
      state m NODE-K {: k:n :}
      k N-GROUPBY = k N-HAVING = or {: grouping:bool :}
      k N-LIMIT = k N-OFFSET = or {: slice:bool :}
      grouping every and grouping slice or 0= or if
         plan m +NODE-READS
      then state list NODE-B@
   repeat drop ;

\ Marks what a query reads after the pattern compiling: its expressions,
\ modifiers and trailing VALUES, or at a projection the later ones and ORDER BY.
: +QUERY-READS ( ^plan ^level -- )
   {: plan l:^ :}
   plan TREE {: state :}
   l LEVEL-NODE @ {: query:n :}
   l LEVEL-CELL @ {: cell:n :}
   cell 0= if
      plan state query NODE-A@ +PROJECTION-READS
      plan query true +MODIFIER-READS
      plan state query QUERY-VALUES@ +NODE-READS exit
   then
   plan state cell NODE-B@ +PROJECTION-READS
   plan query false +MODIFIER-READS ;

\ Enters a subquery's frame: each projected name read outside is read
\ inside, every one with DISTINCT; then the query's own reads.
: +SUBQUERY-READS ( ^plan ^level -- )
   {: plan l:^ :}
   plan TREE {: state :}
   plan PLAN-MARKS @ {: m:^ :}
   l LEVEL-NODE @ {: query:n :}
   m MARKS-DEPTH @ {: d:n :} m MARKS-ALL @ {: all:bool :}
   d 1+ m MARKS-DEPTH ! false m MARKS-ALL !
   state query QUERY-NAMES begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-VALUE@ {: k:n :}
      m MARKS-NAMES @ k + c@ d = all or if plan k +NUMBER-READ then
      state list NODE-B@
   repeat drop
   state query NODE-FLAGS@ F-DISTINCT and 0<> if
      plan query +NAMES-READ
   then plan l +QUERY-READS ;

\ Whether the reads of a level of the kind stop the scan for those
\ around it: a marker of what a CTE point there has already met.
: STOP? ( edge -- bool )
   MATCH edge
      group OF false ENDOF
      minus OF true ENDOF
      exists OF true ENDOF
      steps OF true ENDOF
      select OF false ENDOF
   ;MATCH ;

\ The level the scan stops at: the innermost STOP? one, else the
\ outermost.
: STOP-LEVEL ( ^plan -- n )
   PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- begin
      dup 0 > if dup ls swap VEC:AT LEVEL-KIND @ STOP? 0= else false then
   while 1- repeat ;

\ Marks what the OPTIONALs set aside to join after the slice read.
: +AFTER-SLICE-READS ( ^plan ^VEC:vector<^item> -- )
   {: plan late:^ :}
   late VEC:COUNT 0 ?do plan late i VEC:AT @ +ITEM-READS loop ;

\ Marks what the scan's last level reads: a walk's steps their ends, a
\ MINUS the items built before it, the statement its query's reads and
\ what joins after its slice.
: +LOW-READS ( ^plan n -- )
   {: plan low:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls low VEC:AT {: l:^ :}
   l LEVEL-KIND @ MATCH edge
      group OF ENDOF
      minus OF plan ls low 1- VEC:AT +ITEMS-BUILT ENDOF
      exists OF ENDOF
      steps OF plan l LEVEL-NODE @ +ENDS-READ ENDOF
      select OF
         plan l LEVEL-NODE @ +NAMES-READ plan l +QUERY-READS
         plan plan PLAN-AFTER-SLICE @ +AFTER-SLICE-READS
      ENDOF
   ;MATCH ;

\ Marks what a level above the scan's last reads, the innermost folding.
: +LEVEL-READS ( ^plan ^level bool ^item -- )
   {: plan l:^ inner:bool it:^ :}
   l LEVEL-KIND @ MATCH edge
      group OF
         inner if plan l it +FOLD-READS else plan l +AROUND-READS then
      ENDOF
      minus OF ENDOF
      exists OF ENDOF
      steps OF ENDOF
      select OF plan l +SUBQUERY-READS ENDOF
   ;MATCH ;

\ Marks what is read once the item, NULL-PTR for an Extend step, has
\ folded: the levels down to the scan's last, outermost first.
: NEEDED ( ^plan ^item -- )
   {: plan it:^ :}
   plan NEW-MARKS
   plan STOP-LEVEL {: low:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 1- {: top:n :}
   plan low +LOW-READS
   top 1+ low 1+ ?do plan ls i VEC:AT i top = it +LEVEL-READS loop ;

\ Whether the variable is read after the CTE point NEEDED marked; a
\ fresh one is until SETTLED drops it.
: LIVE? ( ^plan n -- bool )
   {: plan var:n :}
   plan PLAN-FRESH @ var INDEXED? if true exit then
   plan PLAN-MARKS @ {: m:^ :}
   plan var BLANK-VAR? if m MARKS-BLANKS @ var + c@ 0<> exit then
   m MARKS-ALL @ if true exit then
   m MARKS-NAMES @ plan var NAME-NUMBER + c@ m MARKS-DEPTH @ = ;

: DROP-DEAD ( ^plan ^relation -- )
   {: plan r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   INDEXES bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      plan var LIVE? 0= if plan swap var +WORK-INDEX then
   loop r swap FORGET-ALL ;

\ r drops the bindings unread once item it, which reads them, has folded.
: DROP-BEFORE ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED plan it +ITEM-READS plan r DROP-DEAD
   work mark ARENA:CUT ;

\ Each relation drops the bindings unread once item it has folded.
: DROP-AFTER ( ^plan ^item ^VEC:vector<relation> -- )
   {: plan it:^ rs:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED
   rs VEC:COUNT 0 ?do plan rs i VEC:AT DROP-DEAD loop
   work mark ARENA:CUT ;

\ The list keeps only its bindings read once item it has folded, or by
\ an OPTIONAL's FILTERs as it folds, in order.
: DROP-UNREAD ( ^plan ^item ^VEC:vector<binding> -- )
   {: plan it:^ list:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED
   it ITEM-MODE @ N-OPTIONAL = if plan it ITEM-FILTERS @ +FILTER-READS then
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan o BINDING-VAR @ LIVE? if list over VEC:AT o MOVE-BINDING 1+ then
   loop list swap VEC:RESIZE
   work mark ARENA:CUT ;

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
\ scope: by a source union's always columns, else by an ANY-OF pass.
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
\ branches: r reads the arms' UNION ALL, its own columns first, less SETTLED.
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
   \ does not share as its branch does: MEET copies it.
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

\ LeftJoin: P LEFT JOINs the FROM, ON P meeting the scope and P's FILTERs,
\ unless it joins BY-BRANCH. An empty FROM is one empty row.
: OPTIONAL-STEP ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   plan it r RELATION-BINDINGS @ BY-BRANCH? if plan it r BY-BRANCH exit then
   plan it ITEM-UNION-TABLE @ it ITEM-BRANCHES @ it ITEM-UNION-ITEM @
   WRITE-UNION
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? if
      plan plan TEXTS s" (SELECT)" TEXT-REL from +AS drop
   then
   from s"  LEFT JOIN " +TEXT true r RELATION-OPTIONAL !
   plan NEW-CLAUSE {: on:^ :}
   plan it r on +OPTIONAL-TABLE
   plan r RELATION-BINDINGS @ it ITEM-FILTERS @ on +OPTIONAL-FILTERS
   from s"  ON " +TEXT
   on CLAUSE-EMPTY? if from s" true" +TEXT exit then
   plan from on +CLAUSE ;

\ How the scope shares a variable with the list: 0 not at all, 1 where
\ both sides are bound, 2 with both sides always bound.
: SHARING ( ^VEC:vector<binding> ^VEC:vector<binding> -- n )
   {: scope:^ list:^ :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         scope k VEC:AT BINDING-ALWAYS @ o BINDING-ALWAYS @ and if
            drop 2 unloop exit
         then drop 1
      then
   loop ;

: +NOT-NULL ( ^rel ^binding -- )
   {: v:^ b:^ :}
   b BINDING-ALWAYS @ if exit then
   v s"  AND " +SEP v b +BINDING v s"  IS NOT NULL" +SQL ;

\ Adds to where that some variable of occs the scope binds is bound on
\ both sides.
: +BOUND-BOTH ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      ^clause -- )
   {: plan scope:^ occs:^ where:^ :}
   plan NEW-SQL {: any:^ :}
   occs VEC:COUNT 0 ?do
      occs i VEC:AT {: o:^ :}
      scope o BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         plan NEW-SQL {: both:^ :}
         both scope k VEC:AT +NOT-NULL both o +NOT-NULL
         any s"  OR " +SEP any s" (" +SQL
         any both +REL any s" )" +SQL
      then
   loop
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v any +REL v s" )" +SQL plan where v +CONDITION ;

\ Minus: NOT EXISTS a row of P that meets the scope with a shared
\ variable bound on both sides; nothing when no variable can be.
: MINUS-STEP ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   scope cols SHARING {: sharing:n :}
   sharing 0= if exit then
   \ Cuts the item's own column list: nothing reads it after.
   scope cols KEEP-MET
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL [type] relation ALLOC:NEW {: u:^ :}
   it ITEM-TABLE @ it ITEM-WHERE @ cols u INIT-RELATION
   plan u SUBSELECT {: t:^ ts:^ :}
   plan NEW-SQL {: v:^ :}
   v s" NOT EXISTS (SELECT 1 FROM " +SQL
   plan t ts v +TABLE {: occs:^ :}
   work mark ARENA:CUT
   plan NEW-CLAUSE {: cond:^ :}
   plan plan scope COPY-SCOPE occs cond false MEET-ALL
   sharing 1 = if plan scope occs cond +BOUND-BOTH then
   plan v cond +WHERE v s" )" +SQL
   \ Its text names the alias made for its own SUBSELECT.
   plan r RELATION-WHERE @ v +NAMED ;

\ The expression's SQL over the relation's bindings through the
\ substitution, a rel.
: EXPRESSION-SQL ( ^plan ^relation n -- ^rel )
   {: plan r:^ e:n :}
   plan PLAN-SCOPE @ {: outer:^ :}
   plan PLAN-OUT @ {: out:^ :}
   plan NEW-SQL {: v:^ :}
   plan r RELATION-BINDINGS @ SEEN plan PLAN-SCOPE ! v plan PLAN-OUT !
   plan e SQL-EXPRESSION
   outer plan PLAN-SCOPE ! out plan PLAN-OUT ! v ;

\ The index of the plan's aggregate that is one with the call of hash h,
\ or -1.
: HASHED-AGGREGATE ( ^plan n n -- n )
   {: plan call:n h:n :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      as i VEC:AT AGGREGATE-DIGEST @ h = if
         plan as i VEC:AT AGGREGATE-NODE @ call SAME-EXPRESSION? if
            i unloop exit
         then
      then
   loop -1 ;

\ The index of the plan's aggregate that is one with expression e, or -1.
: FIND-AGGREGATE ( ^plan n -- n )
   {: plan e:n :}
   plan TREE e AGGREGATE-CALL? 0= if -1 exit then
   plan e plan e EXPRESSION-HASH HASHED-AGGREGATE ;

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
   state test s" BOUND" CALL-IS? 0= if -1 exit then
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
      state e s" COALESCE" CALL-IS? if
         args begin dup 0<> while
            {: each:n :}
            plan r state each NODE-A@ given RECURSE if true exit then
            state each NODE-B@
         repeat drop
      then
      state e s" STR" CALL-IS? if
         plan BLANKLESS? 0= if false exit then
         plan r state args NODE-A@ given RECURSE exit
      then
      state e s" IF" CALL-IS? if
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

\ Binds the variable to the expression itself, `(x)`, x a piece.
: +COPIED ( ^plan ^relation n ^rel -- )
   {: plan r:^ var:n x:^ :}
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v x +REL v s" )" +SQL
   r RELATION-BINDINGS @ var GENERIC v s" " BIND ;

\ Appends ` x AS aK` for each of the plan's aggregates, after a comma
\ where a column precedes it.
: +AGGREGATE-COLUMNS ( ^plan ^rel bool -- )
   {: plan out:^ more:bool :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      more i 0<> or if out s" ," +SQL then
      out s"  " +SQL out as i VEC:AT AGGREGATE-SQL @ +SPLICE
      out s"  AS a" +SQL out i +INT
   loop ;

\ Points the plan's aggregates at their columns under the alias.
: RENAME-AGGREGATES ( ^plan str -- )
   {: plan alias:str :}
   plan PLAN-AGGREGATES @ {: as:^ :}
   as VEC:COUNT 0 ?do
      plan NEW-SQL {: c:^ :}
      c alias +SQL c s" .a" +SQL c i +INT
      c as i VEC:AT AGGREGATE-SQL !
   loop ;

\ r's solutions as a materialized CTE's table; with grouped, the plan's
\ aggregates too.
: CTE-TABLE ( ^plan ^relation bool -- ^rel )
   {: plan r:^ grouped:bool :}
   plan NEW-SQL {: out:^ :}
   out s" (WITH c AS MATERIALIZED (" +TEXT plan out r +SELECT-LIST
   grouped if plan out true +AGGREGATE-COLUMNS then
   plan out r +FROM-WHERE out s" ) SELECT * FROM c)" +TEXT out ;

\ PostgreSQL runs a materialized CTE once, but may rerun a LATERAL or OFFSET 0
\ table per joined row, so r reads a CTE, whose column leaves copy nothing.
: +EVALUATED ( ^plan ^relation n ^rel bool -- )
   {: plan r:^ var:n x:^ grouped:bool :}
   r RELATION-BINDINGS @ {: cols:^ :}
   cols var GENERIC x s" " BIND
   plan r grouped CTE-TABLE plan NEW-SQL {: t:^ from:^ :}
   plan t cols from +TABLE-ALIAS {: bs:^ alias:str :}
   bs VEC:COUNT 0 ?do 0 bs i VEC:AT BINDING-SQL @ REL-COPIES ! loop
   grouped if plan alias RENAME-AGGREGATES then
   from plan NEW-CLAUSE bs r INIT-RELATION ;

\ +EVALUATED of r's bindings read after item it (NULL-PTR: an Extend step,
\ whose expressions may read the plan's aggregates); false, binding
\ nothing, when neither a later reader nor the substitution does.
: +LIVE-EVALUATED ( ^plan ^item ^relation n ^rel -- bool )
   {: plan it:^ r:^ var:n x:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan it NEEDED
   plan var LIVE? plan plan PLAN-OUTER @ var LOOKUP NULL-PTR <> or
   {: kept:bool :}
   kept if plan r DROP-DEAD then
   work mark ARENA:CUT
   kept if plan r var x it NULL-PTR = +EVALUATED then kept ;

\ Binds ?x of `(e AS ?x)` or BIND(e AS ?x), item it, in r, applying the
\ group's filters it can before an evaluated one.
: +ALIAS ( ^plan ^item ^relation n ^VEC:vector<n> -- )
   {: plan it:^ r:^ e:n filters:^ :}
   plan TREE {: state :}
   plan state e NODE-B@ VAR {: var:n :}
   state e NODE-A@ {: value:n :}
   plan r value EXPRESSION-SQL {: x:^ :}
   state value VOLATILE? state value BUILT? or
   x SQL-LEN x COPIES + MOST-COPIED > or if
      plan r filters +EARLY-FILTERS
      plan it r var x +LIVE-EVALUATED 0= if exit then
   else plan r var x +COPIED then
   r RELATION-BINDINGS @ LAST {: b:^ :}
   plan r value SURE? b BINDING-ALWAYS !
   plan b r RELATION-WHERE @ +OUTER ;

\ Whether the query is a SELECT with LIMIT or OFFSET that neither GROUPS?
\ nor is DISTINCT.
: PLAIN-SLICE? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query NODE-K N-SELECT <> if false exit then
   plan query GROUPS? if false exit then
   state query NODE-FLAGS@ F-DISTINCT and 0<> if false exit then
   false state query NODE-D@ begin dup 0<> while
      {: list:n :} state state list NODE-A@ NODE-K {: kind:n :}
      kind N-LIMIT = kind N-OFFSET = or or state list NODE-B@
   repeat drop ;

\ The item's columns, each bound always, then r's bindings, as a relation
\ in the work arena.
: HELD-RELATION ( ^plan ^item ^relation -- ^relation )
   {: plan it:^ r:^ :}
   it ITEM-COLUMNS @ {: cols:^ :} r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL {: al:^ :}
   al cols VEC:COUNT bs VEC:COUNT + BINDINGS-IN {: held:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT held COPY-BINDING true held LAST BINDING-ALWAYS !
   loop
   bs VEC:COUNT 0 ?do bs i VEC:AT held COPY-BINDING loop
   al NULL-PTR NULL-PTR held RELATION-IN ;

\ Whether each variable the OPTIONAL's FILTERs read is its column or one
\ r binds always: an item after it may bind any other.
: FILTERS-HELD? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it ITEM-FILTERS @ {: fs:^ :}
   fs LEN 0= if true exit then
   plan it r HELD-RELATION {: h:^ :}
   fs LEN 0 ?do
      plan h plan TREE fs i VEC:AT @ NODE-A@ ALL-BOUND? 0=
      if false unloop exit then
   loop true ;

\ Whether no variable of item it that r does not bind always is read
\ after it but as a projected name.
: ADDED-UNREAD? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   plan NEW-MARKS
   plan ls 0 VEC:AT +QUERY-READS plan ls 1 VEC:AT it +FOLD-READS
   it ITEM-COLUMNS @ {: cols:^ :} r RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var BINDS-ALWAYS? 0= plan var LIVE? and
      if false unloop exit then
   loop true ;

\ Whether the OPTIONAL, item it of the statement's WHERE, joins after a
\ PLAIN-SLICE?: its ROW-SUBJECT is a variable r binds always, its
\ FILTERs FILTERS-HELD? and its variables ADDED-UNREAD?.
: AFTER-SLICE? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 2 <> it ITEM-SUBJECT @ 0= or if false exit then
   plan ls 0 VEC:AT LEVEL-NODE @ PLAIN-SLICE? 0= if false exit then
   plan r it ITEM-SUBJECT @ BOUND? 0= if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it r FILTERS-HELD? if plan it r ADDED-UNREAD? else false then
   work mark ARENA:CUT ;

\ Whether r joined the item: an OPTIONAL AFTER-SLICE? holds of is set
\ aside, and SELECT-SQL joins it.
: FOLD ( ^plan ^item ^relation ^VEC:vector<n> -- bool )
   {: plan it:^ r:^ filters:^ :}
   it ITEM-MODE @ {: mode:n :}
   mode N-OPTIONAL = if
      plan it r AFTER-SLICE? if
         it plan PLAN-AFTER-SLICE @ VEC:PUSH ! false exit
      then plan it r OPTIONAL-STEP true exit
   then
   mode N-MINUS = if plan it r MINUS-STEP true exit then
   mode N-BIND = if
      plan it r it ITEM-NODE @ filters +ALIAS
      true r RELATION-BIND !
   then true ;

: SEED! ( ^walk n n bool bool -- )
   {: w:^ seed:n far:n inverse:bool rest:bool :}
   seed w WALK-SEED ! far w WALK-FAR !
   inverse w WALK-INVERSE ! rest w WALK-REST ! ;

\ The walk of the triple: from a given end, else from an end r binds
\ always, the subject first; else from every node.
: NEW-WALK ( ^plan n ^relation -- ^walk )
   {: plan triple:n r:^ :}
   plan TREE {: state :}
   plan AL [type] walk ALLOC:NEW {: w:^ :}
   triple w WALK-NODE !
   state triple NODE-B@ {: path:n :}
   state path TEXT$ w WALK-OP !
   state path NODE-A@ w WALK-OPERAND !
   plan NEXT-ALIAS w WALK-NAME !
   state triple NODE-A@ {: s:n :} state triple NODE-C@ {: o:n :}
   plan s GIVEN? if w s o false false SEED! w exit then
   plan o GIVEN? if w o s true false SEED! w exit then
   plan r s BOUND? if w s o false true SEED! w exit then
   plan r o BOUND? if w o s true true SEED! w exit then
   w s o false false SEED! w ;

: PLUS? ( ^walk -- bool ) WALK-OP @ s" +" STR:= ;

: WALK-CTE-NAME ( ^plan ^walk str -- str )
   {: plan w:^ s:str :} plan TREE w WALK-NAME @ s JOIN$ ;

\ The variable's native shape in the list, else GENERIC.
: SHAPE-OF ( ^VEC:vector<binding> n -- n )
   {: bs:^ var:n :}
   bs var FIND-VAR {: k:n :}
   k 0< if GENERIC exit then
   bs k VEC:AT BINDING-SHAPE @ dup 0< if drop GENERIC then ;

\ A value of the shape at sql, a leaf of its bytes, outside any scope.
: VALUE ( ^plan n str -- ^binding )
   {: plan shape:n s:str :}
   plan NEW-SQL {: v:^ :} v s +SQL
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   b -1 shape v s" " SET-BINDING b ;

\ A given end's value: the constant, or the substitution's binding.
: GIVEN ( ^plan n -- ^binding )
   {: plan node:n :}
   plan node OUTER-ALWAYS {: b:^ :}
   b NULL-PTR = if plan node CONSTANT-VALUE else b then ;

\ Appends the variable's value in the list in the form, ` AS ` and name.
: +PAIR ( ^plan ^rel ^VEC:vector<binding> n n str -- )
   {: plan v:^ bs:^ var:n form:n name:str :}
   bs var FIND-VAR {: k:n :}
   k 0< if v s" NULL::jsonb" +SQL else plan v bs k VEC:AT form +VALUE then
   v s"  AS " +SQL v name +SQL ;

\ Sets a rel of the steps' query text as the walk's pairs, until PAIRS-CTE,
\ which makes the rel a CTE of the statement where the walk is once.
: PAIRS! ( ^plan ^walk str -- )
   {: plan w:^ t:str :}
   plan TREE w WALK-OPERAND @ WALKED? w WALK-ONCE !
   [: plan TEXTS t TEXT-REL w WALK-PAIRS ! ;] {: make :}
   w WALK-ONCE @ if plan make IN-STATEMENT else make execute then ;

\ Makes the walk's pairs CTE nameP when its operand has a walk in it, which
\ each step would otherwise walk again, its text growing exponentially.
: PAIRS-CTE ( ^plan ^walk -- )
   {: plan w:^ :}
   w WALK-ONCE @ 0= if exit then
   plan w s" p" WALK-CTE-NAME {: n:str :}
   plan [: plan AL plan PLAN-CTES @ n CTE-AS-MATERIALIZED false w WALK-PAIRS @
      +CTE ;] IN-STATEMENT
   plan TEXTS n TEXT-REL w WALK-PAIRS ! ;

\ The columns of the end's root that b, a binding of the steps' start,
\ reads: b when native of that root, else its spread's, if any.
: AN ( ^plan n ^binding -- ^rel )
   {: plan end:n b:^ :}
   plan NEW-SQL {: v:^ :}
   plan b BINDING-SHAPE @ end ONE-ROOT? if v b +BINDING v exit then
   b BINDING-SPREAD @ {: sp:^ :}
   sp NULL-PTR = if v exit then
   plan end sp ROOT-COLUMNS ;

\ AN of relation r's binding of the start's variable var, empty where r
\ binds none.
: REL-AN ( ^plan n n ^relation -- ^rel )
   {: plan end:n var:n r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if plan NEW-SQL exit then
   plan end bs k VEC:AT AN ;

\ Whether a column of kind x, holding term s when KNOWN, cannot hold
\ term t or is of the end's root.
: ROOT-FOR? ( ^plan n n str str -- bool )
   {: plan end:n x:n s:str t:str :}
   plan x s KNOWN t KINDS-COMPATIBLE? 0= if true exit then
   plan x end ONE-ROOT? ;

\ Whether of the columns b, a binding of the steps' start, reads, only
\ those of the end's root may hold term t.
: HELD? ( ^plan n str ^binding -- bool )
   {: plan end:n t:str b:^ :}
   b BINDING-SPREAD @ {: sp:^ :}
   sp NULL-PTR = if
      plan end b BINDING-SHAPE @ b BINDING-TERM @ t ROOT-FOR? exit
   then
   sp SPREAD-RECS @ {: recs:^ :} sp SPREAD-SLOT @ {: k:n :}
   recs LEN 0 ?do
      plan recs i VEC:AT @ k RECORD-SLOT SLOT-KIND {: x:n s:str :}
      plan end x s t ROOT-FOR? 0= if false unloop exit then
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
\ spread's slots'.
: +START-ROOTS ( ^plan ^n ^n str ^binding -- )
   {: plan rs:^ hs:^ t:str b:^ :}
   plan rs hs t b b BINDING-SHAPE @ +START-ROOT
   b BINDING-SPREAD @ {: sp:^ :}
   sp NULL-PTR = if exit then
   sp SPREAD-RECS @ {: recs:^ :} sp SPREAD-SLOT @ {: k:n :}
   recs LEN 0 ?do
      plan rs hs t b plan recs i k SLOT-SHAPE +START-ROOT
   loop ;

\ Sets bits to new where first holds, else to the bits both hold.
: FOLD-BITS ( ^plan ^n ^n bool -- )
   {: plan bits:^ new:^ first:bool :}
   plan BIT-CELLS 0 ?do
      new i cells + @ {: x:n :} bits i cells + {: at:^ :}
      first if x else at @ x and then at !
   loop ;

\ Folds relation r of the steps, number k, into the walk's roots and its
\ helds, which stay clear where the seed's term t is empty.
: +WALK-ROOTS ( n ^relation ^plan ^walk str -- )
   {: k:n r:^ plan w:^ t:str :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan plan WORK-AL NEW-BITS {: rs:^ :}
   plan plan WORK-AL NEW-BITS {: hs:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs w WALK-A @ FIND-VAR {: x:n :}
   x -1 > if plan rs hs t bs x VEC:AT +START-ROOTS then
   plan w WALK-ROOTS @ rs k 0= FOLD-BITS
   plan w WALK-HELDS @ hs k 0= FOLD-BITS
   work mark ARENA:CUT ;

\ The seed's term where it is a given KNOWN term, else empty. A constant's
\ text is a work-arena copy: TERM-TEXT would number it before the steps'.
: HELD-SEED ( ^plan ^walk -- str )
   {: plan w:^ :}
   w WALK-SEED @ {: node:n :}
   plan node GIVEN? 0= if s" " exit then
   plan node OUTER-ALWAYS {: b:^ :}
   b NULL-PTR = if plan node TERM-JSON plan WORK-ARENA ARENA:COPY exit then
   b BINDING-SHAPE @ KNOWN = if b BINDING-TERM @ else s" " then ;

\ Folds the steps' relation r, or the branches it keeps, into the walk's
\ roots and helds.
: FOLD-ROOTS ( ^plan ^walk ^relation -- )
   {: plan w:^ r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan w HELD-SEED {: t:str :}
   r RELATION-BRANCHES @ {: bs:^ :}
   bs NULL-PTR = if 0 r plan w t +WALK-ROOTS
   else bs LEN 0 ?do i bs i VEC:AT plan w t +WALK-ROOTS loop then
   work mark ARENA:CUT ;

\ Sets whether the steps hold an and whether the seed is a given term
\ only an may hold: the end's root's bits in the walk's roots and helds,
\ which a source union's first pass folds, else this word.
: ROOTS! ( ^plan ^walk ^relation -- )
   {: plan w:^ r:^ :}
   false w WALK-ROOTED ! false w WALK-HELD !
   w WALK-END @ {: end:n :}
   end 0< w WALK-START @ GENERIC <> or if exit then
   r RELATION-UNION-ITEM @ NULL-PTR = if plan w r FOLD-ROOTS then
   plan end ROOT {: root:n :}
   w WALK-ROOTS @ root BIT-SET? w WALK-ROOTED !
   w WALK-HELDS @ root BIT-SET? w WALK-HELD ! ;

\ The walk's steps, fresh a to b, b to a when inverse: their relation,
\ their ends' forms and whether they hold an; WRITE-STEPS writes them.
: STEPS ( ^plan ^walk -- )
   {: plan w:^ :}
   plan TREE {: state :}
   state ANONYMOUS {: a:n :} state ANONYMOUS {: b:n :}
   w WALK-INVERSE @ if b a else a b then {: x:n y:n :}
   plan w WALK-NODE @ x w WALK-OPERAND @ y TRIPLE-NODE {: t:n :}
   plan t GROUP-NODE {: g:n :}
   plan plan AL NEW-BITS w WALK-ROOTS !
   plan plan AL NEW-BITS w WALK-HELDS !
   plan EDGE-STEPS t NULL-PTR NULL-PTR PUSH-LEVEL
   w plan TOP-LEVEL LEVEL-WALK !
   plan g NULL-PTR CLOSED {: rp:^ :}
   plan POP-LEVEL
   rp RELATION-EMPTY @ if
      GENERIC w WALK-START ! GENERIC w WALK-END !
      NULL-PTR w WALK-STEPS !
      plan w s" (SELECT NULL::jsonb AS a,NULL::jsonb AS b WHERE false)"
         PAIRS! exit
   then
   rp RELATION-BINDINGS @ {: bs:^ :}
   plan a VAR {: av:n :} plan b VAR {: bv:n :}
   av w WALK-A ! bv w WALK-B !
   bs av SHAPE-OF w WALK-START ! bs bv SHAPE-OF w WALK-END !
   plan w rp ROOTS!
   rp w WALK-STEPS !
   plan w s" " PAIRS! w WALK-PAIRS @ w WALK-BODY ! ;

\ r's solutions, less the bindings unread once the walk item folds,
\ become CTE nameR, which r then reads; its bindings are leaves of ts.
: REST ( ^plan ^item ^walk ^relation ^texts -- )
   {: plan it:^ w:^ r:^ ts:^ :}
   plan it r DROP-BEFORE
   plan r SUBSELECT {: t:^ cols:^ :}
   plan w s" r" WALK-CTE-NAME {: n:str :}
   plan SQL-AL w WALK-CTES @ n CTE-AS-PLAIN false t +CTE
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan plan TEXTS n TEXT-REL from +AS {: alias:str :}
   plan PLAN-LEAVES @ {: leaves:^ :} ts plan PLAN-LEAVES !
   plan alias cols RELABEL leaves plan PLAN-LEAVES !
   from where cols r INIT-RELATION ;

\ Appends the given end's value as k, native where it has a shape. A KNOWN
\ term stays one: `*` and `?` answer it even where no shape's `in` takes it.
: GIVEN-SEEDS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   plan w WALK-SEED @ GIVEN {: b:^ :}
   b BINDING-SHAPE @ dup 0< if drop GENERIC then {: kind:n :}
   kind w WALK-KIND !
   plan v b kind +VALUE v s"  AS k" +SQL ;

\ Whether SEEDS takes the seeds from the steps' first ends: `+` from no
\ given end and no end the solutions so far bind always.
: PAIR-SEEDED? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   w PLUS? w WALK-REST @ 0= and
   plan w WALK-SEED @ GIVEN? 0= and ;

: PAIR-SEEDS ( ^walk ^rel -- )
   {: w:^ out:^ :}
   w WALK-START @ w WALK-KIND !
   out s" p.a AS k FROM " +TEXT
   out w WALK-PAIRS @ +REL out s"  AS p" +TEXT ;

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

\ Whether the slot is column c and may hold NULL.
: NULLABLE-ON? ( slot str -- bool )
   {: sl c:str :}
   sl MATCH slot
      column OF {: col:str shape:n k o r u:bool nn:bool :}
         col c STR:= nn 0= and
      ENDOF
      term OF drop false ENDOF
   ;MATCH ;

\ Slot sl's column where one of a b c may hold NULL there and the end's
\ `=` does not read it, ec the end's column; else s" ".
: TESTED-COL ( slot slot slot slot str -- str )
   {: a b c sl ec:str :}
   sl SLOT-COL {: col:str :}
   col STR:LEN 0= col ec STR:= or if s" " exit then
   a col NULLABLE-ON? b col NULLABLE-ON? or c col NULLABLE-ON? or
   if col else s" " then ;

\ Read (r, e)'s columns tested IS NOT NULL by slot of record r, s" " none.
: READ-TESTS ( ^plan n n -- str str str )
   {: plan r:n e:n :}
   plan r 0 RECORD-SLOT plan r 1 RECORD-SLOT plan r 2 RECORD-SLOT {: a b c :}
   e 0= if a else e 1 = if b else c then then SLOT-COL {: ec:str :}
   a b c a ec TESTED-COL a b c b ec TESTED-COL a b c c ec TESTED-COL ;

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
   FIELD from str
   FIELD col str
   FIELD root n
;STRUCTURE

\ Read k's key; its shape is 0 or more.
: RUN-KEY ( ^plan n -- str str n )
   {: plan k:n :}
   plan k READ-REC k READ-END RECORD-SLOT {: sl :}
   plan k READ-REC SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @ sl SLOT-COL
   plan sl SLOT-KIND drop ROOT ;

: READ-KEY< ( ^VEC:vector<run-key> n n -- bool )
   {: keys:^ x:n y:n :}
   keys x VEC:AT {: p:^ :} keys y VEC:AT {: q:^ :}
   p RUN-KEY-FROM @ q RUN-KEY-FROM @ {: a:str b:str :}
   a b STR:= 0= if a b STR:< exit then
   p RUN-KEY-COL @ q RUN-KEY-COL @ {: c:str d:str :}
   c d STR:= 0= if c d STR:< exit then
   p RUN-KEY-ROOT @ q RUN-KEY-ROOT @ {: u:n v:n :}
   u v <> if u v < exit then x y < ;

: SAME-KEY? ( ^VEC:vector<run-key> n n -- bool )
   {: keys:^ x:n y:n :}
   keys x VEC:AT {: p:^ :} keys y VEC:AT {: q:^ :}
   p RUN-KEY-FROM @ q RUN-KEY-FROM @ STR:=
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
   plan WORK-AL n [type] u8 VEC:NEW {: reds:^ :}
   plan WORK-AL n [type] run-key VEC:NEW {: keys:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: order:^ :}
   plan WORK-AL n 3 * [type] str VEC:NEW {: tests:^ :}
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
   repeat drop reds ;

\ Whether read (r, e) reads its end from a term, not a column.
: TERM-READ? ( ^plan n n -- bool )
   RECORD-SLOT SLOT-KIND drop KNOWN = ;

\ Whether the node test and the node CTE write read (r, e) for the kind
\ on its own: a column read reds does not mark.
: NODE-READ? ( ^plan ^VEC:vector<u8> n n n -- bool )
   {: plan reds:^ r:n e:n kind:n :}
   plan r e kind NODE-SLOT? 0= if false exit then
   plan r e TERM-READ? if false exit then
   reds r 2 * e 2 / + VEC:AT c@ 0= ;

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
   plan j SOURCE@ SOURCE-ORIGIN @ ORIGIN-FROM @ STR:=
   0= if false exit then
   plan r e j f TESTS-WITHIN? plan j f r e TESTS-WITHIN? and ;

: TERM-LISTED? ( ^VEC:vector<str> str -- bool )
   {: ts:^ t:str :}
   ts VEC:COUNT 0 ?do ts i VEC:AT @ t STR:= if true unloop exit then loop
   false ;

\ Adds read (r, e)'s term to the list whose reads its rows pass alike, a
\ new one when none is, unless the list holds the term.
: +TERM-LIST ( ^plan ^VEC:vector<term-list> n n -- )
   {: plan lists:^ r:n e:n :}
   plan r e RECORD-SLOT SLOT-KIND {: x:n t:str :}
   lists VEC:COUNT 0 ?do
      lists i VEC:AT {: l:^ :}
      plan r e l TERM-LIST-REC @ l TERM-LIST-END @ ROWS-ALIKE? if
         l TERM-LIST-TERMS @ {: ts:^ :}
         ts t TERM-LISTED? 0= if t ts VEC:PUSH ! then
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
   [: >r plan triple plan l TERM-LIST-REC @ RECORD r> false 0 false
      SOURCE-BRANCH ;]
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
   from where bs r INIT-RELATION ;

\ r becomes the triple's branch over source s's records, binding only the
\ listed variables it binds always.
: NODE-BRANCH ( ^relation ^plan n n ^VEC:vector<n> -- )
   {: r:^ plan triple:n s:n kept:^ :}
   plan triple plan s RECORD r false 0 false SOURCE-BRANCH
   plan kept r KEEP-READ ;

: NODE-ONCE ( n ^plan [ ^relation -- ] [ n ^relation -- ] -- n )
   {: n:n plan build q :}
   plan build [: n swap q execute false ;] ONCE drop n 1+ ;

\ Runs q on each node branch of the active graph and its index, one alive
\ at a time: a branch per read NODE-READ? keeps, then per term list, each
\ binding only var; answers their count.
: EACH-NODE ( ^plan n n n ^VEC:vector<n> ^VEC:vector<term-list>
      ^VEC:vector<u8> [ n ^relation -- ] -- n )
   {: plan down:n up:n var:n kept:^ lists:^ reds:^ q :}
   0 plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      i {: s:n :}
      plan reds s 0 GENERIC NODE-READ? if
         plan [: plan down s kept NODE-BRANCH ;] q NODE-ONCE
      then
      plan reds s 2 GENERIC NODE-READ? if
         plan [: plan up s kept NODE-BRANCH ;] q NODE-ONCE
      then
   loop
   lists VEC:COUNT 0 ?do
      lists i VEC:AT {: l:^ :}
      plan [: >r plan l down up var r> LIST-BRANCH ;] q NODE-ONCE
   loop ;

\ The node branches as one UNION ALL derived table, written in one pass,
\ its columns, of AL, and the branches' count.
: NODE-TABLE ( ^plan n n n ^VEC:vector<n> ^VEC:vector<term-list>
      ^VEC:vector<u8> -- ^rel ^VEC:vector<binding> n )
   {: plan down:n up:n var:n kept:^ lists:^ reds:^ :}
   plan NEW-SQL {: out:^ :}
   plan AL 0 BINDINGS-IN {: cols:^ :}
   plan AL 0 [type] wrap VEC:NEW {: ws:^ :}
   out s" (" +TEXT
   plan down up var kept lists reds
   [: plan out cols ws false +FOLDED ;] EACH-NODE {: count:n :}
   out s" )" +TEXT
   plan cols ws CLOSE-FORMS
   out cols count ;

\ Appends to the statement's WITH the CTE of the active graph's nodes,
\ k their column; answers its name and k's form, empty when no source
\ is in the graph.
: NODE-CTE ( ^plan ^walk -- str n )
   {: plan w:^ :}
   plan w NODE-TRIPLES {: down:n up:n var:n :}
   plan INDEXES var +INDEX {: kept:^ :}
   plan GENERIC TERM-LISTS {: lists:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan REDUNDANT-READS {: reds:^ :}
   plan down up var kept lists reds NODE-TABLE
   {: t:^ cols:^ count:n :}
   count 0= if work mark ARENA:CUT s" " GENERIC exit then
   work mark ARENA:CUT
   plan NEXT-ALIAS {: name:str :}
   plan TEXTS s" (SELECT " TEXT-REL {: body:^ :}
   body s" n" var +NAME-OF body s"  AS k FROM " +TEXT
   body t +REL body s"  AS n)" +TEXT
   plan AL plan PLAN-CTES @ name CTE-AS-PLAIN false body +CTE
   name cols var SHAPE-OF ;

\ The active graph's node CTE and k's form, written by the first walk
\ that seeds from every node there and read by the later ones.
: NODES ( ^plan ^walk -- str n )
   {: plan w:^ :}
   plan PLAN-SETS @ {: sets:^ :}
   sets VEC:COUNT 0 ?do
      sets i VEC:AT {: set:^ :}
      set NODE-SET-GRAPH @ plan PLAN-GRAPH @ STR:= if
         set NODE-SET-NAME @ set NODE-SET-KIND @ unloop exit
      then
   loop
   sets VEC:PUSH {: set:^ :}
   plan PLAN-GRAPH @ set NODE-SET-GRAPH !
   plan [: plan w NODE-CTE set NODE-SET-KIND ! set NODE-SET-NAME ! ;]
      IN-STATEMENT
   set NODE-SET-NAME @ set NODE-SET-KIND @ ;

\ r becomes the triple's branch over record rec, var's slot meeting k
\ inside it for the column's index; that `=` drops its NULL.
: EXISTS-BRANCH ( ^relation ^plan n n n ^binding -- )
   {: r:^ plan triple:n rec:n var:n k:^ :}
   plan triple plan rec RECORD r false 0 false SOURCE-BRANCH
   r RELATION-BINDINGS @ {: bs:^ :}
   bs bs var FIND-VAR VEC:AT {: b:^ :}
   plan b k SAME-SQL {: same:^ :}
   plan r RELATION-WHERE @ same b BINDING-SQL @ k BINDING-SQL @ +STRICT ;

\ Appends ` OR `-joined `EXISTS (SELECT 1 FROM ... WHERE ...)` of the
\ triple over record rec, var's slot meeting k.
: +EXISTS ( ^plan n n n ^binding ^rel -- )
   {: plan triple:n rec:n var:n k:^ out:^ :}
   plan [: plan triple rec var k EXISTS-BRANCH ;]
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
         out plan shape SHAPE@ SHAPE-IN @ +SQL out s" (" +SQL
         out ts i VEC:AT @ +TERM-LITERAL out s" )" +SQL
      then
   loop
   out s" ) AND " +SQL plan l down up out +ROW-EXISTS out s" )" +SQL ;

\ That `x.k` of the walk's kind is an active-graph node: an EXISTS per
\ read NODE-READ? keeps and a test per term list, else `false`.
: NEW-NODE-TEST ( ^plan ^walk -- ^rel )
   {: plan w:^ :}
   w WALK-KIND @ {: kind:n :}
   plan kind s" x.k" VALUE {: k:^ :}
   plan w NODE-TRIPLES {: down:n up:n var:n :}
   plan NEW-SQL {: t:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan REDUNDANT-READS {: reds:^ :}
   plan PLAN-STORE @ STORE-SOURCES @ VEC:COUNT 0 ?do
      plan reds i 0 kind NODE-READ? if plan down i var k t +EXISTS then
      plan reds i 2 kind NODE-READ? if plan up i var k t +EXISTS then
   loop work mark ARENA:CUT
   plan kind TERM-LISTS {: lists:^ :}
   lists VEC:COUNT 0 ?do plan lists i VEC:AT down up k t +LIST-TEST loop
   t EMPTY? if t s" false" +TEXT then t ;

\ NEW-NODE-TEST's rel for the active graph and the walk's kind, built
\ once for both: its text is the same for every walk, since the key is
\ always `x.k`.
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

\ Whether the node is variable var.
: VAR-IS? ( ^plan n n -- bool )
   {: plan node:n var:n :}
   plan TREE node VARIABLE? 0= if false exit then
   plan node VAR var = ;

\ Whether the item binds var to a node of its graph: a joined triple's
\ subject or object, or a walk's end when none is given: one answers itself.
: NODE-END? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   plan TREE {: state :}
   it ITEM-NODE @ {: triple:n :}
   it ITEM-MODE @ N-PATH = if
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

\ Appends to out the values r binds the seed to; for `*` and `?`, unless
\ NODE? holds, only the graph's nodes: a seed answers itself at length zero.
: REST-SEEDS ( ^plan ^VEC:vector<item> n n ^walk ^relation ^rel -- )
   {: plan items:^ at:n to:n w:^ r:^ out:^ :}
   plan w WALK-SEED @ VAR {: var:n :}
   r RELATION-BINDINGS @ var SHAPE-OF w WALK-KIND !
   plan w s" r" WALK-CTE-NAME {: n:str :}
   w PLUS? plan items var at to NODE? or if
      out n var +NAME-OF out s"  AS k FROM " +TEXT out n +TEXT exit
   then
   out s" k FROM (SELECT " +TEXT out n var +NAME-OF
   out s"  AS k FROM " +TEXT out n +TEXT out s" ) AS x" +TEXT
   out s"  WHERE (" +TEXT out plan w NODE-SQL +REL out s" )" +TEXT ;

\ Appends to the rel the active graph's nodes as k, none when no source
\ is in the graph.
: NODE-SEEDS ( ^plan ^walk ^rel -- )
   {: plan w:^ v:^ :}
   plan w NODES {: t:str kind:n :}
   kind w WALK-KIND !
   t STR:LEN 0= if v s" NULL::jsonb AS k WHERE false" +SQL exit then
   v s" k FROM " +SQL v t +SQL ;

\ Adds to the walk's CTEs nameS, the distinct seeds k the walk at index
\ at in items, in a run ending before index to, starts from.
: SEEDS ( ^plan ^VEC:vector<item> n n ^walk ^relation -- )
   {: plan items:^ at:n to:n w:^ r:^ :}
   plan TEXTS s" (SELECT DISTINCT " TEXT-REL {: body:^ :}
   plan w WALK-SEED @ GIVEN? if plan w body GIVEN-SEEDS
   else plan w PAIR-SEEDED? if w body PAIR-SEEDS
   else w WALK-REST @ if plan items at to w r body REST-SEEDS
   else plan w body NODE-SEEDS then then then
   body s" )" +TEXT
   plan w s" s" WALK-CTE-NAME {: n:str :}
   plan SQL-AL w WALK-CTES @ n CTE-AS-PLAIN false body +CTE ;

\ Appends to the rel the join to the walk's pairs p on the condition,
\ `true` when empty: ` JOIN nameP AS p ON` it, else ` CROSS JOIN LATERAL
\ (SELECT * FROM` the query ` AS p WHERE` it ` OFFSET 0) AS p`. The fence
\ keeps PostgreSQL from flattening the lookup into a hash join that scans
\ every pair on each step: a 1,000-node `p+` took 1.1 s that way.
: +STEP ( ^rel ^walk ^rel -- )
   {: out:^ w:^ c:^ :}
   w WALK-ONCE @ {: once:bool :}
   once if out s"  JOIN " +TEXT
   else out s"  CROSS JOIN LATERAL (SELECT * FROM " +TEXT then
   out w WALK-PAIRS @ +REL out s"  AS p" +TEXT
   once if out s"  ON " +TEXT else out s"  WHERE " +TEXT then
   c EMPTY? if out s" true" +TEXT else out c +REL then
   once 0= if out s"  OFFSET 0) AS p" +TEXT then ;

\ Appends ` AS n`, the step end p.b in the steps' start form.
: +KEY ( ^plan ^rel ^walk -- )
   {: plan v:^ w:^ :}
   w WALK-START @ {: start:n :}
   v s" ," +SQL
   start 0< if
      plan v plan w WALK-END @ s" p.b" VALUE start +VALUE
   else v plan start SHAPE@ SHAPE-IN @ s" p.b" +CALL then
   v s"  AS n" +SQL ;

\ Whether a step from at reads p.an: the steps hold an and at's shape is
\ of the end's root.
: AN-AT? ( ^plan ^walk ^binding -- bool )
   {: plan w:^ at:^ :}
   w WALK-ROOTED @ plan at BINDING-SHAPE @ w WALK-END @ ONE-ROOT? and ;

\ A step's pairs p start at at: `p.an = at`, which an index serves, where
\ AN-AT? holds, else p.a meets at.
: STEP-FROM ( ^plan ^walk ^binding -- ^rel )
   {: plan w:^ at:^ :}
   plan w at AN-AT? if
      plan plan plan w WALK-END @ ROOT s" p.an" VALUE at SAME-SQL exit
   then
   plan plan w WALK-START @ s" p.a" VALUE at SAME-SQL ;

\ The seed as the first step meets it: s.k in the seeds' form, or the
\ end's root's `in` of it where it is a term only an may hold.
: SEED-AT ( ^plan ^walk -- ^binding )
   {: plan w:^ :}
   w WALK-HELD @ 0= if plan w WALK-KIND @ s" s.k" VALUE exit then
   plan w WALK-END @ ROOT {: root:n :}
   plan NEW-SQL {: v:^ :}
   v plan root SHAPE@ SHAPE-IN @ s" s.k" +CALL
   plan AL [type] binding ALLOC:NEW {: b:^ :}
   b -1 root v s" " SET-BINDING b ;

\ Whether the walk steps more than once: it is not `?`.
: MORE? ( ^walk -- bool ) WALK-OP @ s" ?" STR:= 0= ;

\ Whether a further step starts from n, the end in the start form: one of
\ the steps' forms is a term and they hold no an.
: KEY? ( ^walk -- bool )
   {: w:^ :}
   w WALK-START @ 0< w WALK-END @ 0< xor
   w MORE? and w WALK-ROOTED @ 0= and ;

\ The end a further step starts from: w.n where KEY?, else w.e.
: NEXT-AT ( ^plan ^walk -- ^binding )
   {: plan w:^ :}
   w KEY? if plan w WALK-START @ s" w.n" VALUE exit then
   plan w WALK-END @ s" w.e" VALUE ;

\ Whether a step reads p.an: the first or a further one.
: AN-READ? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan w plan w SEED-AT AN-AT? if true exit then
   w MORE? 0= if false exit then
   plan w plan w NEXT-AT AN-AT? ;

\ Whether PAIR-SEEDS or a step reads p.a.
: A-READ? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan w PAIR-SEEDED? if true exit then
   plan w plan w SEED-AT AN-AT? 0= if true exit then
   w MORE? 0= if false exit then
   plan w plan w NEXT-AT AN-AT? 0= ;

\ Appends `SELECT [a,]b[,an]`, the columns a reader reads, and r's FROM
\ and WHERE: r's steps from variable x to y.
: +PAIRS ( ^plan ^walk ^rel ^relation n n -- )
   {: plan w:^ v:^ r:^ x:n y:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   v s" SELECT " +SQL
   plan w A-READ? if plan v bs x w WALK-START @ s" a," +PAIR then
   plan v bs y w WALK-END @ s" b" +PAIR
   plan w AN-READ? if
      v s" ," +SQL v plan w WALK-END @ x r REL-AN +REL
      v s"  AS an" +SQL
   then plan v r +FROM-WHERE ;

\ Writes the steps `(SELECT [a,]b[,an] ...)` into the walk's body after SEEDS,
\ whose form SEED-AT reads: holding an, one ANY-OF pass's branch each.
: WRITE-STEPS ( ^plan ^walk -- )
   {: plan w:^ :}
   w WALK-STEPS @ {: rp:^ :}
   rp NULL-PTR = if exit then
   w WALK-BODY @ {: v:^ :}
   w WALK-A @ {: av:n :} w WALK-B @ {: bv:n :}
   rp RELATION-BRANCHES @ rp RELATION-UNION-ITEM @ {: bs:^ u:^ :}
   v s" (" +SQL
   w WALK-ROOTED @ 0= bs NULL-PTR = u NULL-PTR = and or if
      plan rp WRITE-WHOLE plan w v rp av bv +PAIRS
   else
      plan bs u [: >r 0<> if v s"  UNION ALL " +SQL then
         plan w v r> av bv +PAIRS false ;] ANY-OF drop
   then v s" )" +TEXT ;

\ Whether nameW carries the seed k, which a part reads: it is not given.
: SEED-READ? ( ^plan ^walk -- bool )
   {: plan w:^ :} plan w WALK-SEED @ GIVEN? 0= ;

\ Adds nameW([k,]e[, n]) to the walk's CTEs: the seed k where SEED-READ?, and
\ the ends e of one step for `?`, else of each further step, UNION (distinct).
: WALK-CTE ( ^plan ^walk -- )
   {: plan w:^ :}
   plan w SEED-READ? {: k:bool :}
   plan w s" s" WALK-CTE-NAME {: s:str :}
   plan w s" w" WALK-CTE-NAME {: n:str :}
   plan NEW-SQL {: v:^ :}
   v s" (SELECT " +SQL k if v s" s.k AS k," +SQL then
   v s" p.b AS e" +SQL w KEY? if plan v w +KEY then
   v s"  FROM " +SQL v s +SQL v s"  AS s" +SQL
   v w plan w plan w SEED-AT STEP-FROM +STEP
   w MORE? if
      v s"  UNION SELECT " +SQL k if v s" w.k," +SQL then
      v s" p.b" +SQL w KEY? if plan v w +KEY then
      v s"  FROM " +SQL v n +SQL v s"  AS w" +SQL
      v w plan w plan w NEXT-AT STEP-FROM +STEP
   then v s" )" +TEXT
   plan SQL-AL w WALK-CTES @ n CTE-AS-PLAIN true v +CTE ;

\ An end of the walk whose value in a part is b: a constant meets b; a
\ variable's first end is a column of the form, a later one meets it.
: +END ( ^plan n ^binding n ^VEC:vector<binding> ^VEC:vector<binding>
      ^rel ^clause -- )
   {: plan node:n b:^ form:n seen:^ cols:^ list:^ cond:^ :}
   plan TREE node VARIABLE? 0= if
      plan b plan node CONSTANT-VALUE SAME-SQL {: eq:^ :}
      plan cond eq b BINDING-SQL @ NULL-PTR +STRICT exit
   then
   plan node VAR {: var:n :}
   seen var FIND-VAR {: k:n :}
   k -1 > if
      seen k VEC:AT {: s:^ :} plan s b SAME-SQL {: eq:^ :}
      plan cond eq s BINDING-SQL @ b BINDING-SQL @ +STRICT exit
   then
   b seen COPY-BINDING var seen LAST BINDING-VAR !
   cols var form plan PLAN-EMPTY @ s" " BIND
   list s" ," +SEP plan list b form +VALUE
   list s"  AS " +SQL list var +NAME ;

\ Appends `SELECT ... FROM t WHERE ...`, a part of the walk's answer
\ whose start is k and end e, the end in the form; answers its columns.
: +PART ( ^plan ^walk str ^binding ^binding n ^rel
      -- ^VEC:vector<binding> )
   {: plan w:^ t:str k:^ e:^ form:n v:^ :}
   plan 0 NEW-BINDINGS {: seen:^ :} plan 0 NEW-BINDINGS {: cols:^ :}
   plan NEW-SQL {: list:^ :} plan NEW-CLAUSE {: cond:^ :}
   plan w SEED-READ? if
      plan w WALK-SEED @ k w WALK-KIND @ seen cols list cond +END
   then
   plan w WALK-FAR @ e form seen cols list cond +END
   v s" SELECT " +SQL v list +REL v s"  FROM " +SQL v t +SQL
   plan v cond +WHERE cols ;

\ Gives the rel the walk's CTE list as its WITH; the final write writes
\ the list as it then stands.
: WALK-WITH! ( ^walk ^rel -- )
   {: w:^ r:^ :}
   w WALK-CTES @ CTES-FIRST @ r REL-WITH ! ;

: PARENS ( ^plan ^rel -- ^rel )
   {: plan r:^ :}
   plan TEXTS s" (" TEXT-REL {: out:^ :}
   out r +REL out s" )" +TEXT out ;

\ The walk's answer as a derived table and its columns: its rows, and
\ for `*` and `?` each seed as its own end, the zero-length path. An end
\ is native where the seeds and the steps' ends share a shape.
: ANSWER ( ^plan ^walk -- ^rel ^VEC:vector<binding> )
   {: plan w:^ :}
   w WALK-KIND @ {: kind:n :} w WALK-END @ {: end:n :}
   w PLUS? kind end = or if end else GENERIC then {: form:n :}
   plan NEW-SQL {: v:^ :}
   plan w plan w s" w" WALK-CTE-NAME plan kind s" k" VALUE plan end s" e" VALUE
      form v +PART {: cols:^ :}
   w PLUS? 0= if
      v s"  UNION " +SQL
      plan w plan w s" s" WALK-CTE-NAME plan kind s" k" VALUE
         plan kind s" k" VALUE form v +PART drop
   then
   w WALK-REST @ w WALK-SHARED @ or 0= if w v WALK-WITH! then
   plan v PARENS cols ;

\ r, reading nameR joined with the walk, becomes one derived table under
\ the walk's CTEs.
: WRAP ( ^plan ^walk ^relation -- )
   {: plan w:^ r:^ :}
   plan NEW-SQL {: c:^ :}
   w c WALK-WITH! plan c r +SELECT
   plan c PARENS {: out:^ :}
   r RELATION-BINDINGS @ {: cols:^ :}
   plan NEW-SQL {: from:^ :} plan NEW-CLAUSE {: where:^ :}
   plan out from +AS {: alias:str :}
   plan alias cols RELABEL from where cols r INIT-RELATION ;

\ Whether the walk reads no outer binding: it has no rest and an empty
\ substitution, so its seed is a constant or not given.
: SHAREABLE? ( ^plan ^walk -- bool )
   {: plan w:^ :}
   w WALK-REST @ if false exit then
   plan PLAN-OUTER @ BINDS-ANY? 0= ;

\ Whether paths a and b are one path: one operator over equal operands, or
\ one term, which the query holds once.
: SAME-PATH? ( ^syntax n n -- bool )
   {: state a:n b:n :}
   a b = if true exit then
   a 0= b 0= or if false exit then
   state a NODE-K {: k:n :}
   state b NODE-K k <> if false exit then
   k N-PATH = if
      state a TEXT$ state b TEXT$ STR:= 0= if false exit then
   else k N-LIST <> if false exit then then
   state state a NODE-A@ state b NODE-A@ RECURSE 0= if false exit then
   state state a NODE-B@ state b NODE-B@ RECURSE ;

\ Whether shared walks a and b write one nameP, nameS and nameW, names
\ aside: one walk from one seed, a constant or none, in one graph.
: SAME-WALK? ( ^plan ^walk ^walk -- bool )
   {: plan a:^ b:^ :}
   plan TREE {: state :}
   a WALK-OP @ b WALK-OP @ STR:= 0= if false exit then
   a WALK-INVERSE @ b WALK-INVERSE @ xor if false exit then
   a WALK-GRAPH @ b WALK-GRAPH @ STR:= 0= if false exit then
   a WALK-SEED @ {: x:n :} b WALK-SEED @ {: y:n :}
   x y = state x VARIABLE? state y VARIABLE? and or 0= if false exit then
   state a WALK-OPERAND @ b WALK-OPERAND @ SAME-PATH? ;

\ Whether the shared walk is equal to one written before; if so, it takes
\ that one's CTE names and the forms its answer reads.
: SHARE ( ^plan ^walk -- bool )
   {: plan w:^ :}
   plan PLAN-GRAPH @ w WALK-GRAPH !
   plan PLAN-WALKS @ {: ws:^ :}
   ws VEC:COUNT 0 ?do
      ws i VEC:AT @ {: e:^ :}
      plan e w SAME-WALK? if
         e WALK-NAME @ w WALK-NAME ! e WALK-KIND @ w WALK-KIND !
         e WALK-START @ w WALK-START ! e WALK-END @ w WALK-END !
         true unloop exit
      then
   loop false ;

\ A copy of the walk in AL, which SHARE reads after a region the walk is in
\ ends.
: KEPT-WALK ( ^plan ^walk -- ^walk )
   {: plan w:^ :}
   plan AL [type] walk ALLOC:NEW {: c:^ :}
   w BYTE-VIEW c BYTE-VIEW [type] walk width>n BYTE-COPY c ;

\ Joins to r the walk at index at in items, of a run ending before index to,
\ its ends meeting the substitution; r then drops the variables SETTLED by it.
: WALK-STEP ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ at:n to:n r:^ :}
   items at VEC:AT {: it:^ :}
   plan it ITEM-NODE @ r NEW-WALK {: w:^ :}
   \ REST makes its leaves in rg: WRAP copies them before rg ends.
   w WALK-REST @ if
      plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   else NULL-PTR then {: rg:^ :}
   plan w SHAREABLE? w WALK-SHARED !
   w WALK-SHARED @ if plan PLAN-CTES @ else plan SQL-AL NEW-CTES then
      w WALK-CTES !
   w WALK-SHARED @ if plan w SHARE else false then 0= if
      [: plan w STEPS
         plan w PAIRS-CTE
         w WALK-REST @ if
            plan it w r rg REGION-ALLOCATOR NEW-TRANSIENT REST
         then
         plan items at to w r SEEDS
         plan w WRITE-STEPS
         plan w WALK-CTE ;] {: write :}
      \ The statement's CTEs hold the steps' and seeds' rels.
      w WALK-SHARED @ if
         plan [: write execute plan w KEPT-WALK plan PLAN-WALKS @ VEC:PUSH ! ;]
            IN-STATEMENT
      else write execute then
   then
   plan w ANSWER {: t:^ cols:^ :}
   plan t cols SUBSTITUTED {: a:^ :}
   r RELATION-FROM @ {: from:^ :}
   from s"  CROSS JOIN " +SEP
   plan a cols r JOIN-TABLE drop
   w WALK-REST @ if plan w r WRAP rg END-REGION then ;

\ Whether the walk item has an end r binds always.
: BOUND-END? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan TREE {: state :}
   it ITEM-NODE @ {: triple:n :}
   plan r state triple NODE-A@ BOUND?
   plan r state triple NODE-C@ BOUND? or ;

\ Whether the item is a joined triple whose live choices come from
\ several description sources.
: UNION? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-MODE @ 0<> it ITEM-NODE @ 0= or if false exit then
   plan it ORIGIN-COUNT 1 > ;

\ Whether the union item is a rows union: every description source of its
\ live choices gives `rows`, and no step after its fold reads its branches.
: ROWS-UNION? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-UNION @ 0= if false exit then
   it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
         STR:LEN 0=
         if false unloop exit then
      then
   loop plan it BRANCHES-READ? 0= ;

\ A column's shape index: ROW-HEADS admits only unique column subjects.
: SUBJECT-SHAPE ( ^plan n -- n ) SOURCE@ SOURCE-S @ @ SLOT-KIND drop ;

: SUBJECT< ( ^plan n n -- bool )
   {: plan x:n y:n :} plan x SUBJECT-SHAPE plan y SUBJECT-SHAPE < ;

\ One live record of each description source of the item, sorted by
\ SUBJECT<, in the work arena; NULL-PTR when they cannot read one row each.
: ROW-HEADS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :}
   plan it LIVE-RECORDS {: recs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: hs:^ :}
   hs plan it ORIGIN-COUNT VEC:RESERVE
   0 begin dup recs VEC:COUNT < while
      {: k:n :}
      plan recs k RUN-STOP {: stop:n :}
      plan recs k VEC:AT @ SOURCE@ SOURCE-S @ @ {: first :}
      stop k ?do
         plan recs i VEC:AT @ SOURCE@ SOURCE-S @ @ {: s :}
         s SLOT-UNIQUE? 0= s first SAME-SLOT? 0= or
         if NULL-PTR unloop exit then
      loop
      recs k VEC:AT @ hs VEC:PUSH ! stop
   repeat drop
   hs VEC:COUNT {: n:n :}
   n 2 < if hs exit then
   hs 0 VEC:AT n [: plan -rot ROWS< ;] SORT:SORT!
   n 1 ?do
      plan hs i 1- VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @
      plan hs i VEC:AT @ SOURCE@ SOURCE-ORIGIN @ ORIGIN-ROWS @ STR:=
      if NULL-PTR unloop exit then
   loop
   hs 0 VEC:AT n [: plan -rot SUBJECT< ;] SORT:SORT! hs ;

\ Whether each head of hs (sorted by SUBJECT<) of subject shape s reads x's
\ `rows` F and subject slot; heads' Fs differ, so the scan ends by the second.
: ROW-AT? ( ^plan ^VEC:vector<n> n n -- bool )
   {: plan hs:^ x:n s:n :}
   plan x SOURCE@ {: r:^ :}
   hs VEC:COUNT {: n:n :}
   0 n [: plan hs rot VEC:AT @ SUBJECT-SHAPE s < ;] SORT:PARTITION-POINT
   begin dup n < while
      {: k:n :}
      hs k VEC:AT @ {: h:n :}
      plan h SUBJECT-SHAPE s <> if true exit then
      plan h SOURCE@ {: y:^ :}
      y SOURCE-ORIGIN @ ORIGIN-ROWS @ r SOURCE-ORIGIN @ ORIGIN-ROWS @ STR:=
      y SOURCE-S @ @ r SOURCE-S @ @ SAME-SLOT? and 0= if false exit then
      k 1+
   repeat drop true ;

\ Whether ROW-AT? holds at shape s and each shape s is within; s may be
\ -1, no shape.
: ROWS-ABOVE? ( ^plan ^VEC:vector<n> n n -- bool )
   {: plan hs:^ x:n s:n :}
   s begin dup 0< 0= while
      {: t:n :}
      plan hs x t ROW-AT? 0= if false exit then
      plan t SHAPE@ SHAPE-PARENT @
   repeat drop true ;

\ The item's ROW-HEADS when it can fold with another: a rows union whose
\ subject is a variable; else NULL-PTR.
: FOLD-HEADS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :}
   it ITEM-UNION @ 0= if NULL-PTR exit then
   plan TREE {: state :}
   state it ITEM-NODE @ 0 PART {: subject:n :}
   state subject VARIABLE? 0= if NULL-PTR exit then
   plan it ROWS-UNION? 0= if NULL-PTR exit then
   plan it ROW-HEADS ;

\ Whether rows unions a and b, with heads ha and hb, read one row per F for
\ one subject: any subject shapes one or within the other have one F and slot.
: SAME-ROW? ( ^plan ^item ^item ^VEC:vector<n> ^VEC:vector<n> -- bool )
   {: plan a:^ b:^ ha:^ hb:^ :}
   plan TREE {: state :}
   plan state a ITEM-NODE @ 0 PART state b ITEM-NODE @ 0 PART SAME-NODE?
   0= if false exit then
   ha VEC:COUNT 0 ?do
      ha i VEC:AT @ {: x:n :}
      plan hb x plan x SUBJECT-SHAPE ROWS-ABOVE? 0= if false unloop exit then
   loop
   hb VEC:COUNT 0 ?do
      hb i VEC:AT @ {: y:n :}
      plan ha y plan plan y SUBJECT-SHAPE SHAPE@ SHAPE-PARENT @ ROWS-ABOVE?
      0= if false unloop exit then
   loop true ;

\ Links rows union b at the end of the chain a starts.
: JOIN-ROW ( ^item ^item -- )
   {: a:^ b:^ :}
   a begin dup ITEM-JOINED @ NULL-PTR <> while ITEM-JOINED @ repeat
   b swap ITEM-JOINED ! true b ITEM-FOLDED ! ;

\ The first item from up to at, not folded, that SAME-ROW? holds of with
\ item at, else NULL-PTR; hs holds each item's FOLD-HEADS from from.
: ROW-TARGET
   ( ^plan ^VEC:vector<item> ^VEC:vector<^VEC:vector<n>> n n -- ^item )
   {: plan items:^ hs:^ from:n at:n :}
   hs at from - VEC:AT @ {: hb:^ :}
   hb NULL-PTR = if NULL-PTR exit then
   items at VEC:AT {: b:^ :}
   at from ?do
      items i VEC:AT {: a:^ :}
      hs i from - VEC:AT @ {: ha:^ :}
      ha NULL-PTR <> a ITEM-FOLDED @ 0= and if
         plan a b ha hb SAME-ROW? if a unloop exit then
      then
   loop NULL-PTR ;

\ Each chain's first item binds its chain's columns, its own first.
: JOIN-COLUMNS ( ^plan ^item -- )
   {: plan it:^ :}
   it ITEM-JOINED @ NULL-PTR = it ITEM-FOLDED @ or if exit then
   0 it begin dup NULL-PTR <> while
      {: x:^ :} x ITEM-COLUMNS @ VEC:COUNT + x ITEM-JOINED @
   repeat drop {: k:n :}
   plan k NEW-BINDINGS {: cols:^ :}
   it begin dup NULL-PTR <> while
      {: x:^ :} x ITEM-COLUMNS @ {: xc:^ :}
      xc VEC:COUNT 0 ?do xc i VEC:AT cols COPY-BINDING loop
      x ITEM-JOINED @
   repeat drop
   cols it ITEM-COLUMNS ! ;

\ Folds each later rows union of items from..to into the first SAME-ROW?
\ holds with: that one's branches read the two from one row of each F.
: JOIN-ROWS ( ^plan ^VEC:vector<item> n n -- )
   {: plan items:^ from:n to:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL to from - [type] ^VEC:vector<n> VEC:NEW {: hs:^ :}
   to from ?do plan items i VEC:AT FOLD-HEADS hs i from - VEC:AT ! loop
   to from ?do
      plan items hs from i ROW-TARGET {: a:^ :}
      a NULL-PTR <> if a items i VEC:AT JOIN-ROW then
   loop
   work mark ARENA:CUT
   to from ?do plan items i VEC:AT JOIN-COLUMNS loop ;

\ Whether r SHARES-ALWAYS? with the item and a branch reads one of r's keys:
\ a GENERIC key is a term, which any native binding reads through `in`.
: PROBED-ALWAYS? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan it r SHARES-ALWAYS? 0= if false exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   it ITEM-PROBES @ {: xs:^ :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT {: x:^ :}
      bs x PROBE-VAR @ FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-SHAPE @ {: form:n :}
         form GENERIC = if true unloop exit then
         form 0< 0= if
            x PROBE-ROOTS @ plan form ROOT BIT-SET?
            if true unloop exit then
         then
      then
   loop false ;

\ Whether the union item may join by arms whatever it is joined to.
: DISTRIBUTABLE? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-OUTER @ BINDS-ANY? if false exit then
   plan it ROWS-UNION? if false exit then
   plan TREE {: state :}
   it ITEM-NODE @ {: triple:n :}
   plan state triple NODE-A@ GIVEN?
   plan state triple NODE-C@ GIVEN? or 0= ;

\ Whether the union item joins r by arms, as the header says when.
: DISTRIBUTED? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan it DISTRIBUTABLE? 0= if false exit then
   plan it r PROBED-ALWAYS? ;

\ Joins the union item into r, by arms where DISTRIBUTED? holds, else as
\ one derived table; r then drops the variables SETTLED by it.
: UNION-STEP ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   plan it r DISTRIBUTED? 0= if
      plan it plan it ROWS-UNION? r UNION-SQL exit
   then
   plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   {: rg:^ :}
   plan it rg REGION-ALLOCATOR NEW-TRANSIENT BRANCHES {: bs:^ :}
   plan it bs r DISTRIBUTE
   rg END-REGION ;

\ The inputs a run's waiting unions and walks fold on: before a driver
\ UNLINKED? holds of, and at the run's end.
ENUM fold-on unlinked end ;ENUM

\ The one place a waiting union or walk's fold is decided: at end every
\ one; at unlinked a union DISTRIBUTED? or a walk BOUND-END? of r.
: READY? ( ^plan ^item fold-on ^relation -- bool )
   {: plan it:^ input:fold-on r:^ :}
   it ITEM-FOLDED @ if false exit then
   input MATCH fold-on
      unlinked OF
         it ITEM-UNION @ if plan it r DISTRIBUTED?
         else plan it r BOUND-END? then
      ENDOF
      end OF true ENDOF
   ;MATCH ;

\ Folds each walk among items from..to that READY? takes on the input,
\ under its item's graph.
: WALKS ( ^plan ^VEC:vector<item> n n fold-on ^relation -- )
   {: plan items:^ from:n to:n input:fold-on r:^ :}
   plan PLAN-GRAPH @ {: outer:str :}
   to from ?do
      items i VEC:AT {: it:^ :}
      it ITEM-MODE @ N-PATH = if
         plan it input r READY? if
            it ITEM-GRAPH @ plan PLAN-GRAPH !
            plan items i to r WALK-STEP
            outer plan PLAN-GRAPH !
            true it ITEM-FOLDED !
         then
      then
   loop ;

\ Folds each union among items from..to that READY? takes on the input,
\ then WALKS on it.
: LATE ( ^plan ^VEC:vector<item> n n fold-on ^relation -- )
   {: plan items:^ from:n to:n input:fold-on r:^ :}
   to from ?do
      items i VEC:AT {: it:^ :}
      it ITEM-UNION @ if
         plan it input r READY? if
            plan it r UNION-STEP true it ITEM-FOLDED !
         then
      then
   loop
   plan items from to input r WALKS ;

\ Marks each variable the list binds always.
: +ALWAYS ( ^VEC:vector<binding> ^VEC:vector<bool> -- )
   {: list:^ bound:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: b:^ :}
      b BINDING-ALWAYS @ if
         true bound b BINDING-VAR @ VEC:AT !
      then
   loop ;

\ Marks in the plan's bound, until the next call, each variable r or a layer
\ binds always; an inner layer's binding is always where an outer one is.
: BOUND-NOW ( ^plan ^relation -- ^VEC:vector<bool> )
   {: plan r:^ :}
   plan PLAN-BOUND @ {: bound:^ :}
   bound 0 VEC:RESIZE
   bound plan PLAN-VARIABLES @ VEC:COUNT VEC:RESIZE
   plan PLAN-OUTER @ begin dup NULL-PTR <> while
      dup LAYER-BINDINGS @ bound +ALWAYS LAYER-UNDER @
   repeat drop
   r RELATION-BINDINGS @ bound +ALWAYS bound ;

: GIVEN-END? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-NODE @ {: triple:n :}
   triple 0= if true exit then
   plan TREE {: state :}
   plan state triple NODE-A@ GIVEN? if true exit then
   plan state triple NODE-C@ GIVEN? ;

\ For each item: 1 when it has a given end, 0 when not, -1 for a walk.
: ENDS ( ^plan ^VEC:vector<item> -- ^VEC:vector<n> )
   {: plan items:^ :}
   INDEXES items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      it ITEM-MODE @ N-PATH = if -1
      else plan it GIVEN-END? if 1 else 0 then then
      {: end:n :} plan swap end +WORK-INDEX
   loop ;

: SHARES? ( ^item ^VEC:vector<bool> -- bool )
   {: it:^ bound:^ :}
   it ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      bound cols i VEC:AT BINDING-VAR @ VEC:AT @ if
         true unloop exit
      then
   loop false ;

\ The first item of the highest rank, -1 in ends out of the running.
: NEXT-ITEM
      ( ^VEC:vector<item> ^VEC:vector<n> ^VEC:vector<bool> -- n )
   {: items:^ ends:^ bound:^ :}
   -1 -1 items VEC:COUNT 0 ?do
      ends i VEC:AT @ {: end:n :}
      end -1 > if
         items i VEC:AT bound SHARES? if end 2 + else end then
         {: best:n at:n rank:n :}
         rank best > if rank i else best at then
      then
   loop nip ;

: COPY-ITEM ( ^item ^item -- )
   {: from:^ to:^ :} from @ to ! ;

\ Copies of items from..to.
: COPY-RUN ( ^plan ^VEC:vector<item> n n -- ^VEC:vector<item> )
   {: plan items:^ from:n to:n :}
   plan WORK-AL 0 [type] item VEC:NEW {: run:^ :}
   run to from - VEC:RESERVE
   to from ?do items i VEC:AT run VEC:PUSH COPY-ITEM loop run ;

\ Puts the joined items among from..to, r's next items, in connected order
\ from a work-arena run of their copies; a walk keeps its place.
: CONNECT ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ from:n to:n r:^ :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items from to COPY-RUN {: run:^ :}
   plan run ENDS {: ends:^ :}
   plan r BOUND-NOW {: bound:^ :}
   to from ?do
      items i VEC:AT {: place:^ :}
      place ITEM-MODE @ 0= if
         run ends bound NEXT-ITEM {: k:n :}
         run k VEC:AT {: it:^ :}
         it place COPY-ITEM
         it ITEM-COLUMNS @ bound +ALWAYS
         -1 ends k VEC:AT !
      then
   loop work mark ARENA:CUT ;

\ Whether the item shares no variable with r's bindings so far.
: UNLINKED? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it plan r BOUND-NOW SHARES? 0= ;

\ The first driver after item at, of a run ending before to, that
\ UNLINKED? will hold of, before which LATE may rebuild r; else to.
: LINKED-END ( ^plan ^VEC:vector<item> n n ^relation -- n )
   {: plan items:^ at:n to:n r:^ :}
   plan r BOUND-NOW {: bound:^ :}
   items at VEC:AT ITEM-COLUMNS @ bound +ALWAYS
   to at 1+ ?do
      items i VEC:AT {: x:^ :}
      x DRIVER? if
         x bound SHARES? 0= if i unloop exit then
         x ITEM-COLUMNS @ bound +ALWAYS
      then
   loop to ;

\ Whether an end of walk w is a variable of the item's columns.
: END-SHARED? ( ^plan ^item ^item -- bool )
   {: plan w:^ it:^ :}
   plan TREE {: state :}
   w ITEM-NODE @ {: triple:n :}
   it ITEM-COLUMNS @ {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      plan state triple NODE-A@ FOUND-VAR var =
      plan state triple NODE-C@ FOUND-VAR var = or if true unloop exit then
   loop false ;

\ Whether r or a run item from..to binds always a variable of item k, a walk
\ by its ends as it keeps no columns; else no fold makes k DISTRIBUTED?.
: LINKED? ( ^plan ^VEC:vector<item> n n n ^relation -- bool )
   {: plan items:^ k:n from:n to:n r:^ :}
   plan r BOUND-NOW {: bound:^ :}
   items k VEC:AT {: it:^ :}
   to from ?do
      items i VEC:AT {: x:^ :}
      i k <> if
         x ITEM-MODE @ N-PATH = if
            plan x it END-SHARED? if true unloop exit then
         else x ITEM-COLUMNS @ bound +ALWAYS then
      then
   loop
   it bound SHARES? ;

\ Counts the union item's reads, one per source after the first for it
\ and each rows union joined into its chain; rejects past MOST.
: +UNION-READS ( ^plan ^item -- )
   {: plan it:^ :}
   1 it ITEM-JOINED @ begin dup NULL-PTR <> while
      swap 1+ swap ITEM-JOINED @
   repeat drop {: per:n :}
   plan it ORIGIN-COUNT 1- per * {: reads:n :}
   plan reads CHECK-READS reads plan PLAN-READS +! ;

\ Valid until the next push.
: UNDER-LEVEL ( ^plan -- ^level ) PLAN-LEVELS @ dup VEC:COUNT 2 - VEC:AT ;

\ The walk whose steps the level under the top compiles, else NULL-PTR;
\ sets its start's variable, found as their compile numbered it.
: STEPS-WALK ( ^plan -- ^walk )
   {: plan :}
   plan UNDER-LEVEL {: l:^ :}
   l LEVEL-WALK @ {: w:^ :}
   w NULL-PTR = if w exit then
   plan TREE {: state :} l LEVEL-NODE @ {: t:n :}
   w WALK-INVERSE @ if state t NODE-C@ else state t NODE-A@ then
   plan swap FOUND-VAR w WALK-A ! w ;

\ Whether a later step builds union item k's branches, so its first pass
\ writes no table: BRANCHES-READ?, or it may join by arms and is LINKED?.
: WAITS? ( ^plan ^VEC:vector<item> n n n ^relation -- bool )
   {: plan items:^ k:n from:n to:n r:^ :}
   items k VEC:AT {: it:^ :}
   plan it BRANCHES-READ? if true exit then
   plan it DISTRIBUTABLE? 0= if false exit then
   plan items k from to r LINKED? ;

\ Whether branch b binds var always to a term terms lacks, which joins it;
\ the terms outlive the branch.
: UNSHARED? ( ^relation n ^n -- bool )
   {: b:^ var:n terms:^ :}
   b RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT {: x:^ :}
   x BINDING-SHAPE @ KNOWN <> x BINDING-ALWAYS @ 0= or if false exit then
   x BINDING-TERM @ {: t:str :}
   terms t MAP:HAS? if false exit then
   0 terms t MAP:SET true ;

\ A GROUP BY variable and the terms a union's branches so far bind it to,
\ while UNSHARED? holds of each; terms is NULL-PTR after.
STRUCTURE unshared DERIVE addr FIELD var n FIELD terms ^n ;STRUCTURE

\ Drops each variable of xs that UNSHARED? does not hold of in branch b.
: +UNSHARED ( ^VEC:vector<unshared> ^relation -- )
   {: xs:^ b:^ :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT {: x:^ :} x UNSHARED-TERMS @ {: terms:^ :}
      terms NULL-PTR <> if
         b x UNSHARED-VAR @ terms UNSHARED? 0=
         if NULL-PTR x UNSHARED-TERMS ! then
      then
   loop ;

\ Folds branch b, number k, of the union item into its probes and its
\ columns cols, and into xs unless it is NULL-PTR.
: +BRANCH-OF ( n ^relation ^plan ^item ^VEC:vector<binding>
      ^VEC:vector<unshared> -- )
   {: k:n b:^ plan it:^ cols:^ xs:^ :}
   plan it b +PROBES
   plan cols k 0= b +BRANCH-COLUMNS
   xs NULL-PTR <> if xs b +UNSHARED then ;

\ Where the item is read by branch and its group is a select's WHERE, which
\ alone groups its branches, that select's GROUP BY variables; else NULL-PTR.
: NEW-UNSHARED ( ^plan ^item -- ^VEC:vector<unshared> )
   {: plan it:^ :}
   it ITEM-UNION-ITEM @ it <> if NULL-PTR exit then
   plan UNDER-LEVEL LEVEL-QUERY {: query:n :}
   query 0= if NULL-PTR exit then
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if NULL-PTR exit then
   plan WORK-ARENA {: work:^ :} plan it ORIGIN-COUNT 2 * {: cap:n :}
   plan WORK-AL 0 [type] unshared VEC:NEW {: xs:^ :}
   state grouping NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-VAR = if
         xs VEC:PUSH {: x:^ :} plan e VAR x UNSHARED-VAR !
         \ One term per branch fills it half at most.
         work cap >COUNT MAP:IN x UNSHARED-TERMS !
      then state list NODE-B@
   repeat drop
   xs VEC:COUNT 0= if NULL-PTR else xs then ;

\ Folds the union item's probes, its columns into cols and the roots of a
\ walk whose steps read it by one pass; of an item read by branch, records
\ which GROUP BY variables are apart.
: UNION-COLUMNS ( ^plan ^item bool ^VEC:vector<binding> -- )
   {: plan it:^ rows:bool cols:^ :}
   plan it BRANCHES-READ? if plan STEPS-WALK else NULL-PTR then {: w:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   w NULL-PTR = if s" " else plan w HELD-SEED then {: t:str :}
   plan it NEW-UNSHARED {: xs:^ :}
   plan it rows true [: w NULL-PTR <> if 2dup plan w t +WALK-ROOTS then
      plan it cols xs +BRANCH-OF false ;] ANY-BRANCH drop
   xs NULL-PTR <> if
      plan AL 0 [type] n VEC:NEW {: ap:^ :} ap it ITEM-APART !
      xs VEC:COUNT 0 ?do
         xs i VEC:AT {: x:^ :}
         x UNSHARED-TERMS @ NULL-PTR <> if x UNSHARED-VAR @ ap VEC:PUSH ! then
      loop
   then
   work mark ARENA:CUT ;

\ The union item's table, written by one pass that also folds its probes
\ and its columns into cols.
: WRITE-FIRST ( ^plan ^item bool ^VEC:vector<binding> -- ^rel )
   {: plan it:^ rows:bool cols:^ :}
   plan NEW-SQL {: out:^ :}
   plan AL 0 [type] wrap VEC:NEW {: ws:^ :}
   out s" (" +TEXT
   plan it rows false [: dup plan it rot +PROBES
      plan out cols ws rows +FOLDED false ;]
   ANY-BRANCH drop
   out s" )" +TEXT plan cols ws CLOSE-FORMS out ;

\ Counts item k's reads and folds its probes and columns, pointing it at
\ itself where BRANCHES-READ?; unless WAITS?, writes its table.
: UNION-START ( ^plan ^VEC:vector<item> n n n ^relation -- )
   {: plan items:^ k:n from:n to:n r:^ :}
   items k VEC:AT {: it:^ :}
   plan PLAN-COLLECTED @ it ITEM-COLLECTED !
   plan it +UNION-READS
   plan AL 0 [type] probe VEC:NEW it ITEM-PROBES !
   plan it ROWS-UNION? {: rows:bool :}
   plan it BRANCHES-READ? if it it ITEM-UNION-ITEM ! then
   plan AL 0 BINDINGS-IN {: cols:^ :} cols it ITEM-UNION-COLUMNS !
   plan items k from to r WAITS?
   if plan it rows cols UNION-COLUMNS exit then
   plan it rows cols WRITE-FIRST it ITEM-UNION-TABLE ! ;

\ Folds the run from..to in connected order once its rows unions are joined and
\ its unions started: LATE before each driver UNLINKED? holds of, and at end.
: RUN ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ from:n to:n r:^ :}
   plan items from to r CONNECT
   plan items from to JOIN-ROWS
   to from ?do
      items i VEC:AT {: it:^ :}
      it ITEM-UNION @ it ITEM-FOLDED @ 0= and if
         plan items i from to r UNION-START
      then
   loop
   to from ?do
      items i VEC:AT {: it:^ :}
      it DRIVER? if
         plan it r UNLINKED? if
            plan items from to FOLD-ON-UNLINKED r LATE
         then
         plan items i to r LINKED-END {: end:n :}
         plan items i end r JOIN-STEP
         true it ITEM-FOLDED !
      then
   loop
   plan items from to FOLD-ON-END r LATE ;

\ Folds the items run by run: joins commute; a left join, a minus and an
\ Extend read the solutions so far, so each ends a run.
: FOLD-ALL ( ^plan ^VEC:vector<item> ^relation ^VEC:vector<n>
      -- )
   {: plan items:^ r:^ filters:^ :}
   0 items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      plan it UNION? it ITEM-UNION !
      it ITEM-MODE @ {: mode:n :}
      mode 0<> mode N-PATH <> and if
         plan items rot i r RUN
         plan it r filters FOLD it ITEM-FOLDED ! i 1+
      then
   loop
   plan items rot items VEC:COUNT r RUN ;

\ r's solutions are a union's when r folded that one joined item alone;
\ else r reads the items' branches whole.
: KEEP-BRANCHES ( ^plan ^VEC:vector<item> ^relation -- )
   {: plan items:^ r:^ :}
   items VEC:COUNT 1 = if items 0 VEC:AT ITEM-MODE @ 0= else false then
   if
      items 0 VEC:AT {: it:^ :}
      it ITEM-BRANCHES @ r RELATION-BRANCHES !
      it ITEM-UNION-ITEM @ r RELATION-UNION-ITEM ! exit
   then
   items VEC:COUNT 0 ?do
      items i VEC:AT ITEM-BRANCHES @ {: bs:^ :}
      bs NULL-PTR <> if
         bs VEC:COUNT 0 ?do plan bs i VEC:AT WRITE-WHOLE loop
      then
   loop ;

\ The group's items folded in order, and its FILTERs the fold has not applied.
: GROUP ( ^plan n ^VEC:vector<item> -- ^relation ^VEC:vector<n> )
   {: plan group:n given:^ :}
   plan PLAN-COLLECTED @ {: outer:^ :}
   NULL-PTR plan PLAN-COLLECTED !
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   plan AL 0 [type] n VEC:NEW {: filters:^ :}
   plan EDGE-GROUP group items filters PUSH-LEVEL
   plan group group items filters ITEMS
   plan items given NARROW
   items DROP-NARROWING
   plan NEW-RELATION {: r:^ :}
   items DEAD? r RELATION-EMPTY !
   r RELATION-EMPTY @ 0= if
      \ The fold only drops FILTERs, so an empty list stays as collected.
      filters VEC:COUNT 0= if filters else plan filters KEEP-LIST then
      plan PLAN-COLLECTED !
      plan items r filters FOLD-ALL plan items r KEEP-BRANCHES
   then
   outer plan PLAN-COLLECTED !
   plan POP-LEVEL r filters ;

\ [NOT] EXISTS (SELECT 1 ...) of the relation in a new rel of the
\ statement's texts.
: EXISTS-REL ( ^plan ^relation bool -- ^rel )
   {: plan r:^ negated:bool :}
   plan PLAN-STATEMENT @ NEW-REL {: v:^ :}
   negated if v s" NOT " +SQL then
   v s" EXISTS (SELECT 1" +SQL
   plan v r +FROM-WHERE v s" )" +SQL v ;

\ [NOT] EXISTS (SELECT 1 ...) of the call's group, the scope its
\ substitution, written in the statement's texts; its records in a region.
: EXISTS+ ( ^plan n -- )
   {: plan call:n :}
   plan PLAN-OUT @ {: out:^ :}
   plan PLAN-OUTER @ {: outer:^ :}
   plan PLAN-REGION @ {: enclosing:^ :}
   enclosing NULL-PTR = if
      plan TREE SYNTAX-ARENA @ ARENA:ALLOCATOR plan PLAN-SPARE NEW-REGION
   else enclosing SUB-REGION then {: rg:^ :}
   rg plan PLAN-REGION !
   plan PLAN-SCOPE @ plan PLAN-OUTER !
   plan TREE call s" NOT EXISTS" CALL-IS? {: negated:bool :}
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   rg REGION-ALLOCATOR plan PLAN-AL ! plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan EDGE-EXISTS call NULL-PTR NULL-PTR PUSH-LEVEL
   plan plan TREE call NODE-A@ NULL-PTR CLOSED
   plan POP-LEVEL
   outer plan PLAN-OUTER !
   dup RELATION-EMPTY @ {: empty:bool :}
   empty if
      drop negated if out s" true" +SQL else out s" false" +SQL then
   else plan swap negated EXISTS-REL out swap +REL then
   al plan PLAN-AL ! was plan PLAN-TEXTS !
   enclosing plan PLAN-REGION !
   rg END-REGION ;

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
   ['] GROUP is GROUP-SQL ['] EXISTS+ is EXISTS-SQL
   ['] SELECT-ITEM is SUBQUERY-ITEM ;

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
