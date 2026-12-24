\ A group's fold: its join, OPTIONAL and MINUS steps, the OPTIONAL after a
\ slice, rows unions, connected order, GROUP and EXISTS.
\
\ A rows union, one every source of which gives `rows` and whose branches no
\ step after its fold reads, has each branch read the
\ source's `rows` F alone, with no WHERE: its conditions, the `rows` column
\ first, are its column ok, which the group tests beside the meets on the
\ union's columns; an arm of more than one FROM item keeps its WHERE, its ok
\ true. PostgreSQL pulls into a union's append only a branch of one table
\ with no WHERE, so it can probe or hash such a union; it has no arms. Two
\ rows unions of one run on one subject variable read one row of each F, as
\ one union with a branch per F, where each source's subject slot is a
\ unique column, neither reads two sources of one F, and any two sources
\ across them share F and subject slot or hold no subject in common.
\
\ A group folds its items in order (SPARQL 1.1 section 18.2.2.6) into one
\ FROM of CROSS JOINs: a joined item meets the bindings so far in the
\ WHERE, or a triple or a derived table whose `=` reaches an index of it in
\ its own FROM item, an OPTIONAL is a LEFT JOIN whose
\ ON holds the meeting and the
\ OPTIONAL's FILTERs, a MINUS is a correlated NOT EXISTS. Where the bindings
\ so far bind maybe a variable the OPTIONAL's group binds always, in a column
\ an index serves, and `=` on it reaches a read of the group in each of its
\ solutions, the LEFT JOIN is to a lateral of the group's derived table that
\ meets it as a triple's FROM item does (emit-binding.f), so a row that binds
\ it finds the group's rows by index; the ON tests the meeting again with the
\ FILTERs on the rows the lateral found, so a row on the left it found none
\ for keeps its one row.
\ `=` reaches the read of a triple, one or several, that binds the variable
\ by no walk, beside a nested OPTIONAL or a FILTER, every branch's of a
\ union, then written in the lateral rather than as a CTE, and a
\ sub-SELECT's that projects the variable unsliced. A CTE the group's fold
\ appends to a WITH, a volatile or building call but in the OPTIONAL's own
\ FILTERs, an EXISTS in a BIND or a projection, a sub-SELECT at any depth,
\ in an EXISTS too, that is sliced or whose value depends on read order
\ (SAMPLE, GROUP_CONCAT, MIN, MAX, SUM, AVG), and a nested OPTIONAL where an
\ EXISTS or MINUS around the OPTIONAL substitutes a binding or is volatile
\ stop it, and such an OPTIONAL's text is the LEFT JOIN's alone. The
\ lateral writes the group once more for each meeting, and its derived
\ table takes an alias where the group would join as it is, so an
\ OPTIONAL takes one only where these reads keep the reads so far within
\ MOST; else it is a plain LEFT JOIN. A merged value of
\ the bindings so far that the item binds maybe, or that an OPTIONAL binds,
\ is named before the item joins; so is one an EXISTS's substitution merges
\ that the group's FILTERs read, which each of its lookups merges again, and
\ one an OPTIONAL's FILTERs read more than once. A value an OPTIONAL's
\ group or meeting merges that its FILTERs read more than once is named on
\ its side of the LEFT JOIN, by a lateral reading the bindings so far on the
\ left: the ON tests the FILTERs only on the rows the group matched. An
\ OPTIONAL whose group is a triple ?s p ?o, no path and no FILTER, whose
\ subject the bindings so far read a row of by the unique subject slot the
\ triple reads, p a constant at a term and ?o a variable they do not bind,
\ at column slots with no `key` (a key column may hold a key where the slot
\ has no value, which a negated key test would read as a value), entries of
\ one `cols` of which a row holds at most one, joins no table: ?o is that
\ column of the row, NULL where it holds none, as the row is the triple's
\ one match. At a slot whose `key` has a `lookup` it LEFT JOINs only that
\ lookup, a join of its own ON the `on` and a value: ?o is the value and
\ its key the `on`, NULL together. OPTIONALs after the triple in the group,
\ none joined by branch, each binding ?o always and reading no variable but
\ ?s the bindings so far S bind, then fold into S, meeting ?o strictly:
\ LeftJoin(S, LeftJoin(T, A)) is LeftJoin(LeftJoin(S, T), A) where A
\ matches nothing T did not and shares with S only T's variables. A group
\ that may be so read stays unfolded until the OPTIONAL's turn, which folds
\ it where it reads no row. Two or more such OPTIONALs in a row, or with
\ OPTIONALs not joined by branch between them, share a row the bindings so
\ far read none of where their subject is bound always, by those bindings
\ or by an EXISTS's substitution, and each reads a variable no OPTIONAL
\ before it binds: the first is a LEFT JOIN of the row ON its subject slot
\ alone and each reads its column, NULL where the subject has no row, as
\ where the row holds none. Another OPTIONAL of the statement's WHERE whose
\ group is one triple, no path, reading one row by a unique subject slot of
\ a variable the solutions so far bind always, and FILTERs, none volatile,
\ reading only its variables and theirs bound always, joins after the slice
\ of a SELECT with LIMIT or OFFSET that neither groups nor is DISTINCT,
\ where nothing after it reads a variable it adds but as a projected name:
\ it extends each solution by at most one row, and PostgreSQL never moves a
\ LIMIT below a join. Those that share a row join after the slice only
\ where each of them may, and share it there. An OPTIONAL whose group is
\ one triple, no path and no FILTER, of one source with `rows` read by no
\ unique subject slot, whose subject is a key slot holding a variable the
\ items before it bind always, stays unfolded until its turn too, unless its
\ enclosing group is an OPTIONAL's of triples then OPTIONALs, whose parts a
\ chain joins. At the turn, where the bindings so far bind that variable
\ always and by key, the group folds with that binding: F is read by the key
\ in a LATERAL fence and the group's WHERE, the meeting with it, is the LEFT
\ JOIN's ON. Else the group folds as it would where it compiles.
\
\ An OPTIONAL whose group is triples, no path and no source union, then
\ OPTIONALs, and nothing else, is a chain, by the same identity with A
\ strict on T: it holds where each name of B, the names the items before
\ it bind but those an EXISTS's substitution fixes, that a part reads, T
\ reads too, and T reads some name neither B nor an EXISTS's substitution
\ fixes; where the compile gates, T reads no name B binds on some rows only,
\ which a step would meet by an OR. Its group folds T alone, and the level
\ that joins it walks its trail in pre-order: T, then each part, a part that
\ is a chain from its own T on.
\ A part meets its T's variables marked always for its step, so strictly,
\ and ON also its T's first variable new to the level bound, an unspread
\ one first, unless it binds one of them always. Its steps are placed by
\ a fence machine of the chain's own, as sibling OPTIONALs are by theirs.
\
\ The items up to the next OPTIONAL, MINUS or BIND, a run, are joined and fold
\ in connected order, next the first written of those that bind always a
\ variable the bindings so far bind and have a given end, a derived table
\ having one, else bind one, else have a given end, else of all, as
\ PostgreSQL plans together only join_collapse_limit FROM items, in written
\ order. A triple's end, though not a fetch's or a walk's own, is given too
\ where a FILTER of the group sets it `=` to a constant or IN constants, as a
\ one-variable VALUES becomes: written after the level, unless the fence
\ holding the triple alone binds that variable, the FILTER cuts the
\ triple's rows only in the level's head, so a run started elsewhere may
\ leave it in a fence and cost by the rows of its start. An end a BIND before
\ the run sets to a constant is given too, a walk's but not a fetch's own:
\ one value in every row, it links no item to the rows the run starts from.
\ The substitution gives a variable one value per row, as a probed walk's
\ start does in its further steps, so an item linked only through such
\ variables on a part an index serves multiplies the rows so far: it, and a
\ union each of whose arms meets the substitution bare, comes after the items
\ that bind always a variable the rows so far bind and before the others. A
\ substituted end no index serves is not given: it reads the table whole per
\ row. A walk with a given end ranks as a triple of its ends. Another comes
\ after the items that bind always a variable the bindings so far bind and
\ before the others where they bind an end of it, else after all.
\ Of the others, one that variables the items bind always lead from to a
\ walk with no given end comes before one they lead to none; then, after the
\ given end, one on a walk's subject's side before one on its object's, as
\ such a walk is seeded from its subject where both are bound. So the
\ solutions a walk is seeded from, a CTE, hold no item of the run that
\ variables the items bind always do not lead to from its seed, whose rows
\ would multiply them, unless that item's own walk folds first. A sub-SELECT
\ one of whose variables an item of the run, not a sub-SELECT, binds always,
\ `=` on its column reaching an index, where that item has a given end or a
\ variable the bindings so far, the substitution or, in a sub-SELECT's body,
\ that sub-SELECT's projection binds, is held on those variables alone and
\ ranks as a walk, a waiting union binding one folding just before it;
\ joined LATERAL, it meets inside each value bound by then, so its body reads
\ by index at any depth. A body counts its sub-SELECT's projection as bound,
\ as the level holding that sub-SELECT meets it inside; one held by no item
\ meets none. In a kept EXISTS a derived table is held so too, after the
\ item that binds its column, and looked up there per row.
\
\ Fetches come last in their run, in written order, each followed by the
\ items it carries. A fetch is a triple of one source whose constant
\ predicate's key set member has a fan of rows at most twice its subjects,
\ with no given end, its subject a variable that a triple with a fan written
\ before it binds always, and its object a variable no FILTER of the group
\ tests alone and nothing outside its fence reads: the bindings so far, an
\ item of the group after the run or a BIND there, or every other item of
\ each enclosing level; each other item of the run holding that object,
\ which it carries, is no walk and holds no variable another item of the
\ run holds or that is read outside; and another item of the run not
\ holding that object has a given end, a type its row matches or a FILTER
\ on its variables alone, or the run is of the statement's WHERE, a SELECT
\ with a LIMIT and no ORDER BY, GROUP BY or DISTINCT. It opens a fence of
\ its own, which the items it carries join after it, a fetch among them
\ too. Inside it PostgreSQL estimates one row per outer row, which the fan
\ holds within twice; a join of both sides it would estimate from
\ table-wide counts.
\
\ In a run of a kept EXISTS or a MINUS, a grouped sub-SELECT reading no
\ outer row, each of whose columns is a key the run binds always or its
\ own, read by nothing outside it but FILTERs on its columns alone, comes
\ last and joins nothing: the run's keys are tested by `(keys) IN (WITH c
\ AS MATERIALIZED (SELECT keys FROM G WHERE its FILTERs) SELECT * FROM c)
\ IS TRUE`. Joined, G is computed again for each outer row; the IN is
\ hashed once. IS TRUE keeps PostgreSQL from pulling the IN up into a
\ join, and the CTE from copying it into each UNION ALL branch of the run,
\ which builds G once per branch. A key pair that does not meet as two
\ values joins G after the run instead.
\
\ A union that is no rows union joins by arms where the bindings so far
\ bind always every variable it shares with them (an arm shows the CTE's
\ value, where a maybe binding needs the first bound of the two), a branch
\ binds one of those natively, of its root or through its shape's `in` for
\ a term (else every arm hashes), no EXISTS or MINUS around it substitutes
\ a binding or is volatile, as a CTE at the WITH reads no enclosing row and
\ that row already cuts r, and it has no given subject or object, which
\ PostgreSQL pushes into each branch itself; any other union is one derived
\ table. Each union that meets the first two conditions, joined by arms or
\ not, folds before the first joined item, in connected order, that shares
\ no variable with the solutions so far, whose rows would multiply the
\ arms' CTE; any other union folds after the joined items up to the next
\ walk, a sub-SELECT it binds as above, or the run's end. In a probed walk's
\ steps the walk's start counts as bound: each step meets it per row.
\
\ A UNION of groups each holding only triples, BINDs, GRAPHs of such groups
\ and FILTERs reading only variables its other members name joins by arms as
\ such a union does, given end or not: its arms read each group, or the
\ branches of a group whose solutions are a union's. Join distributes over
\ Union (SPARQL 1.1 section 18.5). It folds where a union of sources does,
\ by arms or as one derived table. Any other UNION of groups is a materialized
\ CTE at the WITH, joined by name unless joined LATERAL as below, where it has
\ two or more kept branches, reads no enclosing row (no EXISTS or MINUS around
\ it substitutes a binding or is volatile), is in no walk's steps, has no given
\ end and meets no maybe binding in its own FROM item or as the group of an
\ OPTIONAL's lateral, which a CTE, being no index, would read whole for each
\ row; else it is one derived table.
\ PostgreSQL cannot pull such a union up into the query, so where it
\ estimates one outer row it may put the derived table inside a Nested Loop
\ with no Material node and evaluate the whole union again for each outer
\ row; a CTE is evaluated once. A CTE hides from PostgreSQL what it would
\ push into each branch: a walk's steps meet each walked row's start there,
\ and a given end is a column the bindings so far bind always to a known
\ term, a BIND or a one-row VALUES of the group fixes, or a group FILTER sets
\ `=` to a constant, sameTerm to an untyped one or IN constants, as a
\ one-variable VALUES becomes. A union of one kept branch is no UNION ALL and
\ stays a derived table.
\ A union of groups that is no CTE, where its arms meet no row of a kept
\ level, joins LATERAL and ungated where a column of it binds a variable
\ the bindings so far bind always, and binds it maybe, or always at a column
\ an index serves in each branch with no given end, no branch reading it
\ behind a fence and not every branch reading a variable the substitution
\ binds always, where the level runs per outer row or a branch joins two or
\ more tables: each branch binding the variable meets
\ that binding in its own WHERE, by `=` where it binds it always, else by
\ `IS NULL OR`, which PostgreSQL pushes into a union in the branch but tests
\ above an OPTIONAL's LEFT JOIN; a branch leaving it unbound keeps its rows.
\ A union that would be a CTE is so joined only where each branch binding a
\ variable met so binds one of them always, unfenced, at a column an index
\ serves; the branches binding none are then that CTE, run once and read as
\ the lateral's last branch, `UNION ALL SELECT * FROM` it.
\ Met in the group's WHERE, `IS NULL OR` reads the whole union, and so does
\ `=`, which PostgreSQL pushes into no branch it plans as a subquery, such
\ as one joining two tables. The lateral runs every branch again for each
\ row so far; a CTE runs each once. Of an always column it pays only where
\ `=` probes the index there: PostgreSQL pushes a given end into each branch
\ already; past a fence's OFFSET 0, `=` leaves the fenced table scanned
\ whole for each row; a union whose every branch meets the outer row is
\ found by it, once per outer row, and hashed against the rows so far, but
\ a branch that does not is read whole for each outer row; and a union of
\ one-table branches at a level PostgreSQL joins it flattens, probing or
\ hashing each branch as it plans best, where the lateral rules out a hash.
\
\ A group of two or more items, compiled with the enclosing items so far
\ and holding a union that is no rows union or an OPTIONAL that joins by
\ branch, first joins its reach, unless an EXISTS or MINUS around it
\ substitutes a binding: a statement CTE of the distinct values of V, the
\ variables the triples of the group's first run of joined items bind that
\ the enclosing items' single-source triples bind too, or that an
\ enclosing sub-SELECT reading no enclosing row and in no walk's steps
\ binds always. Its body
\ replays those enclosing triples, joined to the reach of the enclosing
\ group where one shares a variable, and reads each such sub-SELECT that
\ binds a variable of V from a materialized CTE at the WITH, which the
\ enclosing group then reads too, so PostgreSQL computes it once and its
\ rows are the same in both.
\ Every solution so far extends a solution of those items, so the reach
\ holds every value a row of the group needs to meet them; its columns are
\ distinct and bound always, so joining it multiplies no row and is a
\ semi-join, under Join, LeftJoin and Minus alike. The fences, the
\ by-branch CTE, the hoisted arms and a union's derived table, then read
\ only met rows. V comes from the first run only: on a variable first
\ bound after a nested OPTIONAL, the reach would cut that OPTIONAL's
\ matches, and each row it then left unbound would be one the group never
\ had.
\
\ The group's other FILTERs read the folded bindings.
\
\ Fences. A level holds at most WIDEST-WINDOW tables, counting each item's
\ ITEM-MOST, the `lookup` joins its step writes and each EXISTS conjunct
\ PostgreSQL pulls up from its WHERE or an OPTIONAL's ON, one that reads the
\ enclosing row, counted as it is written; one past it is written apart,
\ closed by OFFSET 0. The first inner
\ item that would pass it opens a fence, which every later inner item of the
\ stretch joins until it would pass FENCE-TABLES, when the next opens with
\ it whatever its size. An item that brings no table joins r, unless a fence is
\ open and it binds a variable the fence binds or reads a `lookup` it joined.
\ A fence's items meet r through copies of r's bindings and read copies of
\ r's kept rows, and of the `lookup` joins on them, through r's aliases; a
\ `lookup` the fence joins on such a row is in its copy alone. Closed, it
\ joins r as `CROSS JOIN LATERAL (SELECT … OFFSET 0) AS tK` of the columns
\ read after it, and the rows it keeps are read past it through tK. A fence
\ closes at each stretch's end; walks, arms unions and BINDs join r.
\ A group FILTER calling nothing volatile nor EXISTS whose variables a
\ closing fence alone binds always, none a SubPlan's column, which the level
\ settles by, is written in that fence's WHERE, not the level's, so it cuts
\ its readers wherever they land.
\ PostgreSQL rewrites each lateral of a level once per subquery it pulls up
\ there, so the first fence that takes r past WIDEST-WINDOW first closes
\ r's head, its FROM so far, into one plain `(SELECT …) AS tK` it pulls up
\ once: r's kept rows, and the `lookup` joins the head holds on them, are
\ read past it through tK; a need the head writes on a column it does not
\ pass up, of a kept row or a `lookup` it holds, moves to r's WHERE as that
\ column of tK where a later item reads the row's subject; a `lookup` joined
\ later is read where it is joined. A level whose WHERE holds an outer gate's
\ test keeps its head at every later fence: no condition leaves a WHERE.
\ Each join of a chain of laterals carries every column joined below it,
\ so planning memory grows with the square of a level's items. An inner
\ item's fence machine: shut, an item that fits joins r; grouped, the open
\ lateral group, a fence of r whose FROM starts empty, which it joins in r's
\ place; in r or in a group, the open fence. One past WIDEST-WINDOW when shut
\ or grouped, or past FENCE-TABLES when a fence is open, closes that fence
\ into r or its group and opens one: in the open group while it holds fewer
\ than WIDEST-WINDOW tables, else, that group closed into r, in r while r's
\ FROM holds fewer than WIDEST-WINDOW items, whatever joined them but a
\ `lookup`, a closed head one, else in a new group. A fetch's end closes its
\ fence only; a stretch's end or an arms union closes the fence, then the
\ group, into r. Groups do not nest.
\ An OPTIONAL is placed as one table, its group one table reference however
\ many it joins: a fence around one derived table only adds a plan level.
\ It joins r, unless it would pass WIDEST-WINDOW and joins not branch by
\ branch: then it opens a fence of copies of r's bindings, whose FROM is one
\ empty row, which each OPTIONAL right after it joins too, one set aside past
\ the slice skipped, until one would pass FENCE-TABLES or joins branch by
\ branch; closed, the fence joins r. Its machine: shut, an OPTIONAL
\ FENCED-OPTIONAL? opens it and joins it, any other joins r; open, one
\ JOINS-FENCE? joins it, any other closes it and is placed as when shut. An
\ OPTIONAL whose table PostgreSQL scans whole for each row a lateral gives
\ it, a subquery it plans apart (it groups, is distinct, sorts or slices),
\ a VALUES list, a CTE the statement holds, a join of one or a group
\ holding a UNION, whose branches it runs again per row, joins r, never a
\ fence.
\ Joined, a group written as is adds its tables to what it joined, since
\ PostgreSQL pulls a plain subselect up, so a later OPTIONAL past the window
\ fences; a derived table adds one. An OPTIONAL's group, folded where it
\ compiles, where it was unfolded or as a trail read from a kept row,
\ opens no such fence: a chain's would nest, each listing every variable
\ bound beneath it.
\
\ An EXISTS that is a whole WHERE conjunct, not negated, is a semi join, one
\ PostgreSQL pulls up, where it is tested under a semi join or a query's
\ solutions (not in the FILTER of an OPTIONAL, unmerged group, UNION branch,
\ MINUS or walk), its group calls nothing volatile, and its facts hold:
\ shaped, own, and where it is tested under a semi join, not far; and, inside a
\ kept EXISTS or a MINUS, its group holds no EXISTS or MINUS. Else it is kept. A
\ source union of a semi join's own group, never a MINUS's, writes its arms'
\ WHERE as ok, as a rows union does, where it does not fuse (a fused union has
\ no ok), no FILTER of the group calls EXISTS (each pulled-up arm would copy
\ that test), a column of it an index serves meets a binding outside it, or a
\ FILTER of the group equates it with one, and the nearest kept EXISTS whose
\ level holds the semi join's has a pattern reading a variable bound outside it,
\ or, where none does, a constant or VALUES list binds the query's solutions; a
\ nested group's branch testing ok is no append member.
\ EXISTS-FACTS finds them in one walk of the statement that binds
\ each variable by SPARQL's scope at the depth of the context that binds it
\ first: the root, a sub-SELECT body, which hides those around it, or an
\ EXISTS group; past grouping, a query's keys alone are bound, but its
\ aggregates read its body; a BIND copying a variable binds at the copied
\ one's depth, so reading the copy reads it. Own: a variable read below the
\ call is first bound by its parent context; far: one is first bound further
\ out. Shaped: the level's group, with the groups merged into it and its
\ joined GRAPHs' groups, has exactly one triple pattern, of no path, and no
\ walk is below the level outside nested EXISTS; no item before that triple
\ binds a variable bound outside; no OPTIONAL, building BIND or BIND reading
\ EXISTS follows an item that does; no OPTIONAL, UNION, unmerged group,
\ unjoined GRAPH or sub-SELECT's projection reads one or holds an EXISTS; and
\ no BIND whose value is no variable, builds nothing and is not volatile reads
\ one, directly, through a BIND of the level copying one, or below an EXISTS.
\ An EXISTS, or a NOT EXISTS that is no whole conjunct, whose group calls
\ nothing volatile and holds only triples, paths, UNIONs, FILTERs and groups
\ that are no sub-SELECT is written, where a part reads no variable bound
\ outside at any level, as the AND of an EXISTS per part, NOT of it for a NOT
\ EXISTS, those parts first, each with its own facts:
\ items sharing a variable or blank node the substitution binds not always
\ are one part, and a FILTER joins the parts whose variables it reads, else
\ the first item's that is no FILTER. PostgreSQL runs a part reading no
\ enclosing row once per statement, as an InitPlan, while a correlated EXISTS
\ it does not pull up is a SubPlan run again for each outer row.
\
\ An EXISTS written in the WHERE of a relation below WIDEST-WINDOW tables,
\ of a group that calls nothing volatile, whose FILTERs read no variable the
\ scope binds but the key, is answered once where the key is a variable the
\ relation binds always and either the group's members but its FILTERs are
\ each a walk with a constant at one end and the key at the other, or they
\ and those of the EXISTS FILTERs merged into the group compiled are walks
\ forming one chain from the key: each other variable is named by exactly
\ two of them and otherwise only by FILTERs, and the scope binds none; a
\ walk between two variables is a `+`, or a `*` or `?` one of whose ends the
\ EXISTS substitutes: the key, or in a group merged a variable a triple of
\ the group it merges into names; the chain ends at a constant, at a `+`'s
\ object no other node names, or, in a chain of two links or more, at one the
\ scope does not bind where each link walks the end link's operand, which
\ holds no sequence, from its subject toward the end, an index finds that
\ operand's sources by subject, the relation reads no enclosing row or WITH,
\ and the statement calls nothing volatile and holds no sub-SELECT that is
\ sliced or whose aggregate depends on read order.
\ The relation LEFT JOINs a materialized CTE of SELECT DISTINCT
\ the key WHERE the group, compiled under no substitution, ON it meeting the
\ relation's, and the EXISTS is whether it matched. At an end other nodes
\ name, the group first folds a materialized CTE of the nodes the keys
\ reach by the end link's operand, and its walks step only from those
\ nodes. A walk to a constant is seeded from it whatever the row, and the
\ walks of a chain fold from that end, each above it a spent rest walk, so
\ each is walked once; correlated in a FROM subquery, an EXISTS is a SubPlan
\ PostgreSQL runs for each outer row, hashed only while its estimate fits
\ hash memory, which a join need not.
\
\ A NOT EXISTS not answered once, written in the WHERE of a relation r on the
\ same conditions but the group's form, heads a keyed nest where its group
\ holds in its FILTERs a further NOT EXISTS, each NOT EXISTS of the nest a
\ level and none an EXISTS: a NOT EXISTS holds only once its group's every row
\ is read, so correlated levels multiply per path, where an EXISTS stops at
\ its first row. The first reads exactly one variable at or below its group
\ (its key) that the scope binds, which r binds always, and each other exactly
\ one bound outside its group, which a member of the group of the level
\ holding it names in each solution; each group calls nothing volatile. A
\ level is tested once per distinct key, where each correlated level would run
\ once per row above it. The statement's WITH gains materialized CTEs: r's
\ distinct keys; for a level holding further levels, its group's rows from its
\ keys, compiled once unsubstituted with its FILTERs but those holding an
\ EXISTS, projecting its key and what those FILTERs read; each further level's
\ keys, distinct over its holder's rows. Then from the deepest up a level's
\ set: of a holder, its distinct keys among its rows passing its EXISTS
\ FILTERs, each further level a membership of its key in that level's set; of
\ a last level, its keys with an EXISTS of its group keyed by the key, which
\ stops at its first row. A holder's member tested only for existence, a
\ triple with no constant end sharing one variable alone with the rest of
\ the level, which is its key or bound by the other members in each solution,
\ at an end an index finds it by, is a FILTER EXISTS of it: a last level whose
\ set is built first, a SubPlan per key fenced by OFFSET 0, and the holder's
\ NOT EXISTS levels take their keys from its rows that pass it. A FILTER at a
\ level's group's top reads only that group and the key, so it holds wherever
\ the group is read; a level whose key a MINUS or BIND member, or a FILTER,
\ BIND, MINUS or OPTIONAL below a member, names is not keyed. Each level is
\ that membership, with no OFFSET 0: a set of distinct keys built once. A level
\ is keyed only where a triple of its group, not a path, or a VALUES with no
\ UNDEF in the key's column names its key in each solution: a row leaving the
\ key unbound meets every key, and a key only a FILTER or a walk reads is met
\ beside every row of the group. A level holding further levels is not keyed
\ where two members of its group but FILTERs and MINUSes name a variable but
\ its key that one may leave unbound, as any may but a member naming it in each
\ solution or a BIND of a constant, with no member before it naming the
\ variable in each solution: its set reads every row of its group, where a NOT
\ EXISTS stops at a row's first, and each row leaving the variable unbound
\ joins every row of the other.
\ A nest in a query or sub-SELECT that stops at its first rows, an ASK or a
\ LIMIT with no ORDER BY, GROUP BY or aggregate, is not keyed: its sets are
\ built whole before its first row. A sub-SELECT with none of the three
\ stops where the query reading it lazily does.
\ Where r's group joins the key to a constant, or to a variable its FILTERs
\ fix or r binds to one, a holder's rows are a LATERAL per key and a last
\ level's EXISTS a SubPlan per key, each fenced by OFFSET 0, so each level
\ reads only what its keys reach, never a hashed scan of whole tables.
\ A nest whose first set or every second level's set is statically empty
\ keeps the form it has without sets, which nothing then reads.

require src/lib/sparql/store.f
require src/lib/map.f
require src/lib/sparql/syntax.f
require src/lib/vector.f
require src/lib/map-core.f
require src/lib/hashmap.f
require src/lib/sparql/expression.f
require src/lib/sparql/pattern.f
require src/lib/sparql/validate.f
require src/lib/sparql/parse.f
require src/lib/sparql/statement.f
require src/lib/sparql/region.f
require src/lib/sparql/write.f
require src/lib/sort.f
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
require src/lib/sparql/emit-arms.f
require src/lib/sparql/emit-alias.f
require src/lib/sparql/emit-walk.f

package SPARQL
private

\ Whether `=` on the table item's column of var reaches an index of its
\ text: it has reads, is no hoisted read, its column of var is indexed, and
\ NAMES? var projected plain.
: INDEXED-COLUMN? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   it ITEM-READS @ 0= it ITEM-HOISTED @ or if false exit then
   it ITEM-COLUMNS @ MATCH nullable
      none OF ENDOF
      some OF {: cs:^ :} cs var FIND-VAR {: k:n :}
         k 0< if false exit then cs k VEC:AT BINDING-INDEXED? 0= if false exit then
      ENDOF
   ;MATCH
   plan it ITEM-NODE @ var NAMES? ;

\ INDEXED-COLUMN? of each of the table item's columns cols, in the work
\ arena; NULL-PTR where reads is 0, for which TABLE-GATES makes no gate.
: INDEXED ( ^plan ^item ^VEC:vector<binding> n -- ^VEC:vector<bool> )
   {: plan it:^ cols:^ reads:n :}
   reads 0= if NULL-PTR exit then
   plan WORK-AL cols VEC:COUNT [type] bool VEC:NEW-N {: ix:^ :}
   cols VEC:COUNT 0 ?do
      plan it cols i VEC:AT BINDING-VAR @ INDEXED-COLUMN? ix i VEC:AT !
   loop ix ;

\ The tables the item brings to a relation whose row k it reads, -1 for
\ none: a triple 0 for a row, else 1; any other item at least 1.
: ITEM-MOST ( ^item n -- n )
   {: it:^ k:n :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if it ITEM-TABLES @ 1 max exit then
   k 0< if 1 else 0 then ;

: SUB-SELECT? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-TABLE KIND-EQ 0= if false exit then
   plan TREE it ITEM-NODE @ NODE-K N-SELECT = ;

\ Whether the group at node top holds a node of the kind outside an EXISTS
\ or MINUS, which PostgreSQL plans apart.
: GROUP-HOLDS? ( ^syntax n n -- bool )
   {: state top:n kind:n :}
   top begin dup 0<> while
      {: e:n :} state e NODE-K {: k:n :}
      k kind = if true exit then
      k N-MINUS = if false exit then
      k N-CALL = if state e EXISTS-CALL? if false exit then then
      state e NODE-PARTS {: one:n two:n three:n next:n :}
      state one kind RECURSE if true exit then
      state two kind RECURSE if true exit then
      state three kind RECURSE if true exit then
      next
   repeat drop false ;

\ Whether pattern x of an OPTIONAL's group, top where of the group itself,
\ whose FILTERs the ON tests, stops `=` reaching the group's reads.
: STOPS-EQ? ( ^plan n bool -- bool )
   {: plan x:n top:bool :} plan TREE {: state :}
   state x NODE-K {: kind:n :} state x NODE-FLAGS@ {: flags:n :}
   kind N-FILTER = if top 0= flags F-VOLATILE and 0<> and exit then
   flags F-VOLATILE F-BUILDS or and 0<> if true exit then
   kind N-BIND = if false state state x NODE-A@ [: EXISTS-LEAF ;] WALK exit then
   kind N-OPTIONAL = plan ROW-FREE? 0= and ;

\ Whether `=` on the variable reaches a triple's read in each solution of
\ pattern n, top the OPTIONAL's group; the header says which patterns.
: REACHED? ( ^plan n n bool -- bool )
   {: plan part:n var:n top:bool :}
   plan TREE {: state :} state part NODE-K {: kind:n :}
   kind N-TRIPLE = kind N-OBJECTS = or if
      plan part var PATTERN-BINDS? state state part NODE-B@ WALKED? 0= and exit
   then
   kind N-GRAPH = if plan state part NODE-B@ var false RECURSE exit then
   kind N-UNION = if
      plan state part NODE-A@ var false RECURSE 0= if false exit then
      plan state part NODE-B@ var false RECURSE exit
   then
   kind N-SELECT = if
      plan part var PROJECTS? 0= state part SLICED? or if false exit then
      state state part NODE-A@ EXISTS-IN? if false exit then
      plan state part NODE-B@ var false RECURSE exit
   then
   kind N-GROUP <> if false exit then
   false state part NODE-A@ begin dup 0<> while
      {: found:bool list:n :} state list NODE-A@ {: x:n :}
      plan x top STOPS-EQ? if false exit then
      found plan x var false RECURSE or
      state list NODE-B@
   repeat drop ;

\ Whether a node at or below top names the variable numbered k; where minus,
\ only one under a MINUS.
: NAMED-BELOW? ( ^syntax n n bool -- bool )
   {: state top:n k:n minus:bool :}
   top begin dup 0<> while
      {: node:n :}
      minus if
         state node NODE-K N-MINUS = if
            state node k false RECURSE if true exit then
         then
      else state node k NUMBER-NAMED? if true exit then then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      state one k minus RECURSE if true exit then
      state two k minus RECURSE if true exit then
      state three k minus RECURSE if true exit then
      next
   repeat drop false ;

\ Whether pattern part binds var in each solution by a triple or path end,
\ joined through groups, union branches, GRAPH bodies and sub-SELECTs.
: JOINS-ALWAYS? ( ^plan n n -- bool )
   {: plan part:n var:n :}
   plan TREE {: state :} state part NODE-K {: kind:n :}
   kind N-TRIPLE = kind N-OBJECTS = or if plan part var PATTERN-BINDS? exit then
   kind N-GRAPH = if plan state part NODE-B@ var RECURSE exit then
   kind N-UNION = if
      plan state part NODE-A@ var RECURSE 0= if false exit then
      plan state part NODE-B@ var RECURSE exit
   then
   kind N-SELECT = if
      plan part var PROJECTS? 0= if false exit then
      plan state part NODE-B@ var RECURSE exit
   then
   kind N-GROUP <> if false exit then
   state part NODE-A@ begin dup 0<> while
      {: list:n :} plan state list NODE-A@ var RECURSE if true exit then
      state list NODE-B@
   repeat drop false ;

\ REACHED? of pattern part, top false, but past a nested OPTIONAL after a
\ member of its group that JOINS-ALWAYS? var.
: REACHES? ( ^plan n n -- bool )
   {: plan part:n var:n :}
   plan TREE {: state :} state part NODE-K {: kind:n :}
   kind N-TRIPLE = kind N-OBJECTS = or if
      plan part var PATTERN-BINDS? state state part NODE-B@ WALKED? 0= and exit
   then
   kind N-GRAPH = if plan state part NODE-B@ var RECURSE exit then
   kind N-UNION = if
      plan state part NODE-A@ var RECURSE 0= if false exit then
      plan state part NODE-B@ var RECURSE exit
   then
   kind N-SELECT = if
      plan part var PROJECTS? 0= state part SLICED? or if false exit then
      state state part NODE-A@ EXISTS-IN? if false exit then
      plan state part NODE-B@ var RECURSE exit
   then
   kind N-GROUP <> if false exit then
   false false state part NODE-A@ begin dup 0<> while
      {: found:bool bound:bool list:n :} state list NODE-A@ {: x:n :}
      bound state x NODE-K N-OPTIONAL = and if
         state x NODE-FLAGS@ F-VOLATILE F-BUILDS or and 0<>
      else plan x false STOPS-EQ? then
      if false exit then
      found plan x var RECURSE or
      bound plan x var JOINS-ALWAYS? or
      state list NODE-B@
   repeat drop drop ;

\ Whether each read of var in pattern part is a join's; seen where part is
\ an OPTIONAL's group whose left binds var always, as its FILTERs read it.
: READS-JOIN? ( ^plan n n bool -- bool )
   {: plan part:n var:n seen:bool :}
   plan TREE {: state :} state part NODE-K {: kind:n :}
   plan var NAME-NUMBER {: k:n :}
   kind N-TRIPLE = kind N-OBJECTS = or if true exit then
   kind N-GRAPH = if
      state state part NODE-A@ k NUMBER-NAMED? if false exit then
      plan state part NODE-B@ var false RECURSE exit
   then
   kind N-UNION = if
      plan state part NODE-A@ var false RECURSE 0= if false exit then
      plan state part NODE-B@ var false RECURSE exit
   then
   kind N-SELECT = if
      plan part var PROJECTS? 0= if true exit then
      plan state part NODE-B@ var false RECURSE exit
   then
   kind N-GROUP <> if state part k false NAMED-BELOW? 0= exit then
   seen plan part var JOINS-ALWAYS? or {: binds:bool :}
   false state part NODE-A@ begin dup 0<> while
      {: bound:bool list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K {: xk:n :}
      state x k false NAMED-BELOW? if
         state x k true NAMED-BELOW? if false exit then
         xk N-FILTER = if binds 0= if false exit then
         else xk N-BIND = if bound 0= if false exit then
         else xk N-OPTIONAL = if
            bound 0= if false exit then
            plan state x NODE-A@ var true RECURSE 0= if false exit then
         else plan x var false RECURSE 0= if false exit then
         then then then
      then
      bound plan x var JOINS-ALWAYS? or
      state list NODE-B@
   repeat drop drop true ;

\ Whether `=` on var REACHES? a triple's read in each solution of pattern
\ part, and each read of var in part READS-JOIN?: var bound always in its scope.
: JOINED-READS? ( ^plan n n -- bool )
   {: plan part:n var:n :}
   plan part var REACHES? 0= if false exit then
   plan part var false READS-JOIN? ;

\ Whether part's table may be looked up by column o: bound always, served
\ by an index, unfenced, not substituted, and every read of it JOINED-READS?.
: LOOKABLE? ( ^plan ^binding n -- bool )
   {: plan o:^ part:n :}
   o BINDING-ALWAYS? 0= o BINDING-FENCED? or o INDEX-SERVES? 0= or
   if false exit then
   o BINDING-VAR @ {: var:n :}
   plan var SUBSTITUTED? if false exit then
   plan part var JOINED-READS? ;

\ Whether the scope looks pattern part's table up by its column o: o is
\ LOOKABLE? and the scope binds its variable always, in one form.
: LOOKS-UP? ( ^plan ^binding ^VEC:vector<binding> n -- bool )
   {: plan o:^ scope:^ part:n :}
   plan o part LOOKABLE? 0= if false exit then
   plan scope o BINDING-VAR @ FIND-PLACE {: k:n :}
   k 0< if false exit then
   scope k VEC:AT {: s:^ :}
   s BINDING-ALWAYS? 0= if false exit then
   s BINDING-SHAPE @ o BINDING-SHAPE @ <> if false exit then
   plan plan s o SAME-SQL TESTABLE? ;

\ Whether var is the start of a probed walk whose further steps compile.
: STEPS-START? ( ^plan n -- bool )
   {: plan var:n :} plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT {: l:^ :}
      l LEVEL-KIND @ EDGE-STEPS EDGE-EQ if
         l LEVEL-WALK @ MATCH nullable
            none OF ENDOF
            some OF
               WALK-PROBED @ plan l STEPS-START var = and
               if true unloop exit then
            ENDOF
         ;MATCH
      then
   loop false ;

\ Whether var has one value per row from outside the run: the
\ substitution's, or a probed walk's start in its further steps.
: ROW-GIVEN? ( ^plan n -- bool )
   {: plan var:n :}
   plan var SUBSTITUTED? if true exit then
   plan var STEPS-START? ;

\ Whether r's rows read the enclosing row: r binds a variable ROW-GIVEN? or
\ is RELATION-SUBSTITUTED?; rows that read none are the same for every row.
: ROWS-READ-OUTER? ( ^plan ^relation -- bool )
   {: plan r:^ :}
   r RELATION-SUBSTITUTED? if true exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      plan bs i VEC:AT BINDING-VAR @ ROW-GIVEN? if true unloop exit then
   loop false ;

\ In a kept EXISTS whose rows ROWS-READ-OUTER?, which of the table item's
\ columns cols r LOOKS-UP? its node by; NULL-PTR where none does.
: LOOKED-COLUMNS ( ^plan ^item ^VEC:vector<binding> ^relation
      -- ^VEC:vector<bool> )
   {: plan it:^ cols:^ r:^ :}
   plan KEPT-AROUND? 0= if NULL-PTR exit then
   plan r ROWS-READ-OUTER? 0= if NULL-PTR exit then
   r RELATION-BINDINGS @ {: scope:^ :}
   plan WORK-AL cols VEC:COUNT [type] bool VEC:NEW-N {: ix:^ :}
   false cols VEC:COUNT 0 ?do
      plan cols i VEC:AT scope it ITEM-NODE @ LOOKS-UP?
      dup ix i VEC:AT ! or
   loop 0= if NULL-PTR exit then ix ;

\ The CTE list a group compiled now writes to: the statement's where
\ ROW-FREE?, else a new one its EXISTS or MINUS writes as its own WITH.
: NEW-HOME ( ^plan -- ^ctes )
   {: plan :}
   plan ROW-FREE? if plan PLAN-CTES @ exit then
   plan PLAN-STATEMENT @ TEXTS-AL @ NEW-CTES ;

\ The first CTE of a home NEW-HOME made, none where it is the statement's.
: HOME-FIRST ( ^plan ^ctes -- nullable<cte> )
   {: plan home:^ :}
   home plan PLAN-CTES @ = if NULLABLE:NONE exit then home CTES-FIRST @ ;

\ The flags a body planned apart sets for itself, saved around it.
STRUCTURE body-flags
   FIELD screened bool FIELD unmet bool FIELD term-met bool FIELD probed bool
;STRUCTURE

: BODY-ENTER ( ^plan -- body-flags )
   {: plan :}
   plan PLAN-SCREENED @ plan PLAN-UNMET @ plan PLAN-TERM-MET @
   plan PLAN-PROBED @ BODY-FLAGS-MAKE
   false plan PLAN-SCREENED !  false plan PLAN-UNMET !
   false plan PLAN-TERM-MET !  false plan PLAN-PROBED ! ;

\ Restores the flags BODY-ENTER saved; the body's own are read before.
: BODY-LEAVE ( ^plan body-flags -- )
   {: plan f :}
   f BODY-FLAGS-UNMAKE {: screened:bool unmet:bool met:bool probed:bool :}
   screened plan PLAN-SCREENED !  unmet plan PLAN-UNMET !
   met plan PLAN-TERM-MET !  probed plan PLAN-PROBED ! ;

\ The item's group node compiled again with r's looked columns substituted:
\ its table (none where empty), columns, layer and open screen records.
: PINNED-TABLE ( ^plan ^item n ^VEC:vector<item> n ^VEC:vector<binding>
      ^relation ^VEC:vector<bool> bool
      -- nullable<rel> ^VEC:vector<binding> nullable<layer> n n )
   {: plan it:^ node:n items:^ at:n cols:^ r:^ looked:^ tested:bool :}
   r RELATION-BINDINGS @ {: scope:^ :}
   \ The layer outlives the region: JOIN-LATERAL reads it. LOOKS-UP? looks up
   \ only by a binding r has always, as a layer's are.
   plan AL 0 BINDINGS-IN {: bs:^ :}
   cols VEC:COUNT 0 ?do
      looked i VEC:AT @ if
         scope plan scope cols i VEC:AT BINDING-VAR @ FIND-PLACE VEC:AT
         bs COPY-BINDING
      then
   loop
   plan AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! plan PLAN-OUTER @ l LAYER-UNDER !
   plan PLAN-REGION @ {: enclosing :} plan NESTED-REGION {: a:^ :}
   a NULLABLE:SOME plan PLAN-REGION !
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   a REGION-ALLOCATOR plan PLAN-AL ! plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan AL at [type] item VEC:NEW-N {: before:^ :}
   at 0 ?do items i VEC:AT @ before i VEC:AT ! loop
   \ The level is found again by index: pushes may move the levels.
   plan PLAN-LEVELS @ VEC:COUNT 1- {: top:n :}
   plan PLAN-LEVELS @ top VEC:AT LEVEL-ITEMS @ {: was-items :}
   before NULLABLE:SOME plan PLAN-LEVELS @ top VEC:AT LEVEL-ITEMS !
   plan PLAN-OUTER @ {: outer :}
   plan l NULLABLE:SOME PUSH-OUTER {: binders:n base:n :}
   plan PLAN-HOME @ {: was-home:^ :} plan NEW-HOME {: home:^ :}
   home plan PLAN-HOME !
   plan PLAN-GRAPH @ {: graph:str :} it ITEM-GRAPH @ plan PLAN-GRAPH !
   plan PLAN-FILTERING @ {: level :}  NULLABLE:NONE plan PLAN-FILTERING !
   \ The group's first compile counted its reads, the nest's included.
   plan PLAN-READS @ {: reads:n :} 0 plan PLAN-READS !
   plan PLAN-NEST-READS @ {: nested:n :} 0 plan PLAN-NEST-READS !
   plan PLAN-UNJOINED @ {: held:bool :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan PLAN-OWNER @ {: owner:n :}
   plan BODY-ENTER {: flags :}
   plan node before tested GROUP-FRAME nip {: t:^ new:^ empty:bool :}
   plan flags BODY-LEAVE
   \ The caller's WHERE or ON settles the records the group opened; an empty
   \ table's are never written.
   empty if plan PLAN-SCREENS @ screens VEC:RESIZE-N then
   plan PLAN-SCREENS @ VEC:COUNT {: opened:n :}
   owner plan PLAN-OWNER !
   held plan PLAN-UNJOINED !
   reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
   level plan PLAN-FILTERING !  graph plan PLAN-GRAPH !
   was-home plan PLAN-HOME !
   plan outer binders base POP-OUTER
   was-items plan PLAN-LEVELS @ top VEC:AT LEVEL-ITEMS !
   plan home HOME-FIRST {: first :}
   empty if NULLABLE:NONE
   else first NULLABLE:SOME? if
         plan NEW-SQL {: v:^ :}
         v s" (" +SQL v first +WITH v s" SELECT * FROM " +SQL
         t v plan NEXT-ALIAS +AS-OF v s" )" +SQL v
      else t then NULLABLE:SOME
   then
   al plan PLAN-AL ! was plan PLAN-TEXTS ! enclosing plan PLAN-REGION !
   \ Copied out through the work arena: a's end frees what al took after it.
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL {: wal:^ :}
   new wal wal NEW-TRANSIENT COPY-COLUMNS {: copy:^ :}
   a END-REGION
   copy al plan PLAN-LEAVES @ COPY-COLUMNS {: kept:^ :}
   work mark ARENA:CUT kept l NULLABLE:SOME screens opened ;

\ Whether table item it is a group compiled from its own node at ITEMS: a
\ reach's or anchor's node is a level's group, its table another's.
: OWN-GROUP? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-NODE @ {: node:n :}
   plan TREE node NODE-K N-GROUP <> if false exit then
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT LEVEL-NODE @ node = if false unloop exit then
   loop true ;

\ Drops the open records first to before last, of a compile whose SQL is
\ never written, so nothing fills them.
: DROP-SCREENS ( ^plan n n -- )
   {: plan first:n last:n :}
   plan PLAN-SCREENS @ {: ss:^ :}
   last first ?do
      ss i VEC:AT {: s:^ :}
      s SCREEN-FATE @ FATE-OPEN FATE-EQ
      if FATE-DROPPED s SCREEN-FATE ! then
   loop ;

: TABLE-STEP
   ( ^plan ^VEC:vector<item> n ^VEC:vector<binding> ^relation bool -- )
   {: plan items:^ at:n cols:^ r:^ select:bool :}
   items at VEC:AT {: it:^ :}
   plan it cols r LOOKED-COLUMNS {: looked:^ :}
   looked NULL-PTR <> if
      plan it OWN-GROUP? if
         \ Tested: a group's FILTERs belong in its table.
         plan it it ITEM-NODE @ items at cols r looked true PINNED-TABLE
         2drop {: table new:^ met :}
         plan it ITEM-FIRST-SCREEN @ it ITEM-END-SCREEN @ DROP-SCREENS
         table MATCH nullable
            \ No row of a statically empty table matches.
            none OF
               plan r RELATION-WHERE @ plan TEXTS s" false" TEXT-REL
               +CONDITION
            ENDOF
            some OF {: t:^ :}
               it ITEM-WHOLE @ if true r RELATION-WHOLE! then
               \ No gate: the substitution writes each pin inside, and r
               \ keeps its binding of each.
               plan t false new it -1 ITEM-MOST r 0 NULL-PTR met NULLABLE:NONE
               false false false false false false false -1 JOIN-LATERAL drop
            ENDOF
         ;MATCH exit
      then
      it ITEM-WHOLE @ if true r RELATION-WHOLE! then
      \ No gate: inside OFFSET 0 each row's values are parameters of the read.
      plan it ITEM-TABLE @ false cols it -1 ITEM-MOST r 0 looked
      NULLABLE:NONE NULLABLE:NONE false false false true true false false -1
      JOIN-LATERAL drop exit
   then
   it ITEM-READS @ {: reads:n :}
   select if plan TREE dup it ITEM-NODE @ NODE-B@ N-SELECT GROUP-HOLDS?
   else false then {: nests:bool :}
   it ITEM-WHOLE @ if true r RELATION-WHOLE! then
   plan it ITEM-TABLE @ false cols it -1 ITEM-MOST r reads
   plan it cols reads INDEXED NULLABLE:NONE NULLABLE:NONE
   false false false select nests false false -1 JOIN-LATERAL drop ;

\ Whether each member of the list is a constant.
: ALL-CONSTANT? ( ^syntax n -- bool )
   {: state list:n :}
   list begin dup 0<> while
      {: at:n :}
      state state at NODE-A@ CONSTANT? 0= if false exit then
      state at NODE-B@
   repeat drop true ;

\ Whether a conjunct of e, through `&&`, is `=` of an operand ok holds of and
\ a constant, or IN of it and constants.
: FIXES-WHERE? ( ^plan n [ n -- bool ] -- bool )
   {: plan e:n ok :}
   plan TREE {: state :}
   state e OP-AND OP? if
      plan state e NODE-A@ ok RECURSE if true exit then
      plan state e NODE-B@ ok RECURSE exit
   then
   state e OP-IN OP? if
      state state e NODE-B@ ALL-CONSTANT? 0= if false exit then
      state e NODE-A@ ok execute exit
   then
   state e OP-EQ OP? 0= if false exit then
   state e NODE-A@ state e NODE-B@ {: a:n b:n :}
   state b CONSTANT? if a ok execute exit then
   state a CONSTANT? if b ok execute exit then
   false ;

\ Whether a conjunct of e fixes variable v to constants, which a VALUES of it
\ becomes.
: EQUALS-CONSTANT? ( ^plan n n -- bool )
   {: plan v:n e:n :}
   plan e [: plan swap FOUND-VAR v = ;] FIXES-WHERE? ;

\ Whether a FILTER of the folding group fixes variable v, -1 for none, to
\ constants as EQUALS-CONSTANT? says.
: FILTER-FIXED? ( ^plan n -- bool )
   {: plan v:n :}
   v 0< if false exit then
   plan GROUP-FILTERS MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   plan TREE {: state :}
   fs VEC:COUNT 0 ?do
      plan v state fs i VEC:AT @ NODE-A@ EQUALS-CONSTANT? if true unloop exit then
   loop false ;

\ Whether the fixes give v a constant PostgreSQL pushes into each branch: a
\ BIND's or equality's term, or a one-row VALUES column; not a verdict.
: FIXED-TERM? ( ^plan ^fixes n -- bool )
   {: plan fx:^ v:n :}
   plan TREE {: state :}
   fx v FIRST-FIX begin dup 0 >= while
      fx FIXES-LIST @ swap VEC:AT {: x:^ :}
      x FIX-KIND @ BY-TERM = if true exit then
      x FIX-ITEM @ MATCH nullable
         none OF false ENDOF
         some OF
            ITEM-NODE @ {: node:n :}
            state state node NODE-B@ LIST-LENGTH 1 =
         ENDOF
      ;MATCH if true exit then
      x FIX-NEXT @
   repeat drop false ;

\ Whether var has a given end: r binds it always to a known term, or a
\ BIND, a one-row VALUES or a FILTER of the group fixes it to constants.
: GIVEN-VAR? ( ^plan ^fixes n ^relation -- bool )
   {: plan fx:^ var:n r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :} bs var FIND-VAR {: k:n :}
   k -1 > if bs k VEC:AT KNOWN-ALWAYS? if true exit then then
   plan var FILTER-FIXED? if true exit then
   plan fx var FIXED-TERM? ;

\ Whether a column of union columns cols has a given end.
: GIVEN-COLUMN? ( ^plan ^fixes ^VEC:vector<binding> ^relation -- bool )
   {: plan fx:^ cols:^ r:^ :}
   false cols VEC:COUNT 0 ?do
      plan fx cols i VEC:AT BINDING-VAR @ r GIVEN-VAR? if drop true leave then
   loop ;

\ Whether the group union of columns cols, folded into r, is row-free, in
\ no walk's steps and has no given end, as the header's rule asks.
: FOLD-ONCE? ( ^plan ^fixes ^VEC:vector<binding> ^relation -- bool )
   {: plan fx:^ cols:^ r:^ :}
   plan ROW-FREE? 0= if false exit then
   plan IN-STEPS? if false exit then
   plan fx cols r GIVEN-COLUMN? 0= ;

\ Whether no kept branch of bs reads its binding of var behind a fence.
: UNFENCED? ( ^VEC:vector<relation> n -- bool )
   {: bs:^ var:n :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-BINDINGS @ {: xs:^ :} xs var FIND-VAR {: k:n :}
      k -1 > if xs k VEC:AT BINDING-FENCED? if false unloop exit then then
   loop true ;

\ Whether every branch of union node reads variable var.
: EVERY-READ? ( ^plan n n -- bool )
   {: plan node:n var:n :}
   plan TREE node NODE-K N-UNION = if
      plan plan TREE node NODE-A@ var RECURSE
      plan plan TREE node NODE-B@ var RECURSE and exit
   then
   plan node var NODE-READ-COUNT 0<> ;

\ Whether every branch of union item it reads a variable the substitution
\ binds always.
: MEETS-OUTER? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-OUTER @ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: l:^ :} l LAYER-BINDINGS @ {: bs:^ :}
            bs VEC:COUNT 0 ?do
               bs i VEC:AT {: x:^ :}
               x BINDING-ALWAYS? if
                  plan it ITEM-NODE @ x BINDING-VAR @ EVERY-READ?
                  if true unloop exit then
               then
            loop l LAYER-UNDER @ true
         ENDOF
      ;MATCH
   while repeat drop false ;

\ Whether always column c of kept branches bs, folded into r, is probed in
\ each branch met inside: indexed, with no given end and unfenced.
: PROBED-COLUMN? ( ^plan ^fixes ^VEC:vector<relation> ^binding ^relation
      -- bool )
   {: plan fx:^ bs:^ c:^ r:^ :}
   c INDEX-SERVES? 0= if false exit then
   c BINDING-VAR @ {: var:n :}
   plan fx var r GIVEN-VAR? if false exit then
   bs var UNFENCED? ;

\ Valid until the next push.
: UNDER-LEVEL ( ^plan -- ^level ) PLAN-LEVELS @ dup VEC:COUNT 2 - VEC:AT ;

\ Whether the run's level runs once per outer row: a kept EXISTS or a
\ MINUS.
: PER-ROW? ( ^plan -- bool )
   dup PLAN-LEVELS @ VEC:COUNT 2 < if drop false exit then
   UNDER-LEVEL LEVEL-KIND @ dup EDGE-EXISTS EDGE-EQ swap EDGE-MINUS EDGE-EQ
   or ;

\ Whether a kept branch of bs joins two or more FROM items.
: JOINED-BRANCH? ( ^VEC:vector<relation> -- bool )
   {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT RELATION-JOINED? if true unloop exit then
   loop false ;

\ MET-LAYER of the columns of kept branches b that bind their variable maybe
\ or that the header's rule probes; none for a source union's.
: PUSHED ( ^plan ^fixes ^item ^branches ^VEC:vector<binding> ^relation
      -- nullable<layer> )
   {: plan fx:^ it:^ b:^ cols:^ r:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF ENDOF
      item OF drop NULLABLE:NONE exit ENDOF
   ;MATCH {: bs:^ :}
   plan it MEETS-OUTER? 0=
   plan PER-ROW? bs JOINED-BRANCH? or and {: probes:bool :}
   plan WORK-AL 0 BINDINGS-IN {: ms:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      c BINDING-ALWAYS? 0= if true
      else probes if plan fx bs c r PROBED-COLUMN? else false then then
      if c ms COPY-BINDING then
   loop plan ms r MET-LAYER ;

\ Adds to branch kr's WHERE that its binding of each variable of ps meets ps's.
: +MEET-INSIDE ( ^plan ^relation ^VEC:vector<binding> -- )
   {: plan kr:^ ps:^ :}
   kr RELATION-BINDINGS @ {: bs:^ :}
   ps VEC:COUNT 0 ?do
      ps i VEC:AT {: x:^ :}
      bs x BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > if plan bs k VEC:AT x kr RELATION-WHERE @ +MEETS drop then
   loop ;

\ Whether branch kr binds a variable of ps.
: BINDS-PUSHED? ( ^relation ^VEC:vector<binding> -- bool )
   {: kr:^ ps:^ :}
   kr RELATION-BINDINGS @ {: bs:^ :}
   ps VEC:COUNT 0 ?do
      bs ps i VEC:AT BINDING-VAR @ FIND-VAR -1 > if true unloop exit then
   loop false ;

\ Whether each kept branch of b binding a variable of pushed's binds one
\ always, unfenced, at a column an index serves; false for none.
: PROBES-MET? ( ^branches nullable<layer> -- bool )
   {: b:^ pushed :}
   pushed MATCH nullable
      none OF false exit ENDOF
      some OF LAYER-BINDINGS @ ENDOF
   ;MATCH {: ps:^ :}
   b BRANCHES-SOURCE @ MATCH branch-source
      kept OF ENDOF
      item OF drop false exit ENDOF
   ;MATCH {: bs:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: kr:^ :} kr RELATION-BINDINGS @ {: xs:^ :}
      kr ps BINDS-PUSHED? if
         false ps VEC:COUNT 0 ?do
            ps i VEC:AT BINDING-VAR @ {: var:n :} xs var FIND-VAR {: k:n :}
            k -1 > if
               xs k VEC:AT dup BINDING-ALWAYS? over INDEX-SERVES? and
               swap BINDING-FENCED? 0= and
               if drop true leave then
            then
         loop
         0= if false unloop exit then
      then
   loop true ;

\ +UNION-TEXT of kept branches bs, those binding none of ps's variables in
\ one statement CTE, which no `=` enters: no index serves cols.
: +FREE-LAST ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding>
      ^VEC:vector<binding> -- )
   {: plan t:^ bs:^ cols:^ ps:^ :}
   plan WORK-AL 0 [type] relation VEC:NEW {: met:^ :}
   plan WORK-AL 0 [type] relation VEC:NEW {: free:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: kr:^ :}
      kr @ kr ps BINDS-PUSHED? if met else free then VEC:PUSH !
   loop
   free VEC:COUNT 0= if plan t bs cols false +UNION-TEXT exit then
   cols VEC:COUNT 0 ?do false cols i VEC:AT BINDING-INDEXED! loop
   plan NEW-SQL {: f:^ :} plan f free cols false +UNION-TEXT
   t s" (" +TEXT plan t met cols false +UNION-ALL
   t s"  UNION ALL SELECT * FROM " +SQL t plan f ONCE-TABLE +REL
   t s" )" +TEXT ;

\ +UNION-TEXT of kept branches bs, each meeting pushed's bindings inside, in
\ a copy of its WHERE that is its own again after; once: by +FREE-LAST.
: +PUSHED-TEXT ( ^plan ^rel ^VEC:vector<relation> ^VEC:vector<binding>
      nullable<layer> bool -- )
   {: plan t:^ bs:^ cols:^ pushed once:bool :}
   pushed MATCH nullable
      none OF plan t bs cols false +UNION-TEXT exit ENDOF
      some OF LAYER-BINDINGS @ ENDOF
   ;MATCH {: ps:^ :}
   plan WORK-AL bs VEC:COUNT [type] ^clause VEC:NEW-N {: was:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: kr:^ :} kr RELATION-WHERE @ {: w:^ :}
      w was i VEC:AT !
      plan AL w COPY-CLAUSE kr RELATION-WHERE !
      plan kr ps +MEET-INSIDE
   loop
   once if plan t bs cols ps +FREE-LAST
   else plan t bs cols false +UNION-TEXT then
   bs VEC:COUNT 0 ?do was i VEC:AT @ bs i VEC:AT RELATION-WHERE ! loop ;

\ Joins the group union item into r: unjoined where BRANCHES-READ?, LATERAL
\ where PUSHED and, if ONCE?, PROBES-MET?, else a CTE where ONCE?, ungated.
: GROUP-UNION-STEP ( ^plan ^item ^branches ^VEC:vector<binding> ^relation -- )
   {: plan it:^ b:^ cols:^ r:^ :}
   plan plan TOP-LEVEL LEVEL-ITEMS @ NULLABLE:NONE plan GROUP-FILTERS FIXES
   {: fx:^ :}
   plan fx cols r FOLD-ONCE? b BRANCHES-ONCE !
   plan it BRANCHES-READ? if b cols r UNJOINED exit then
   plan b cols r IN-ARMS? {: in:bool :}
   b ONCE? {: once:bool :}
   in if NULLABLE:NONE else plan fx it b cols r PUSHED then {: asked :}
   once if b asked PROBES-MET? else true then
   if asked else NULLABLE:NONE then {: pushed :}
   pushed NULLABLE:SOME? {: push:bool :}
   plan ADDED-CTES {: added:n :}
   plan NEW-SQL {: t:^ :}
   plan cols r false in in NULLABLE:NONE [: plan b WRITE-KEPT
      b BRANCHES-SOURCE @ MATCH branch-source
         kept OF dup VEC:COUNT 1 > swap plan t rot cols pushed once
            +PUSHED-TEXT
         ENDOF
         item OF plan t rot cols false false +UNION-OF ENDOF
      ;MATCH ;] WRITE-ARMS drop {: many:bool met held :}
   \ A CTE the branches made is no index, and a pushed union reads r, so a
   \ gate's materialized copy of it runs per row: no gate copies either.
   plan ADDED-CTES added = push 0= and if it ITEM-READS @ else 0 then
   {: reads:n :}
   plan t once push 0= and cols 1 r reads
   plan it cols reads INDEXED push if pushed else met then held
   false many false false false false false b BRANCHES-SCREEN @
   JOIN-LATERAL drop
   it MEETS-ROW? if true r RELATION-MET! then
   it ARM-SUBSTITUTED? if true r RELATION-SUBSTITUTED! then ;

\ Gives each binding of the scope that took an occurrence's spread a copy
\ in AL: the work arena's next cut ends the occurrences' spreads.
: KEEP-SPREADS ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- )
   {: plan scope:^ occs:^ :}
   false occs VEC:COUNT 0 ?do
      occs i VEC:AT BINDING-SPREAD @ NULLABLE:SOME? or
   loop 0= if exit then
   plan scope FINDER {: f :}
   occs VEC:COUNT 0 ?do
      occs i VEC:AT {: o:^ :}
      o BINDING-SPREAD @ MATCH nullable
         none OF ENDOF
         some OF {: sp:^ :}
            plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
            k -1 > if
               scope k VEC:AT {: b:^ :}
               b BINDING-SPREAD @ sp NULLABLE:SOME SAME-SPREAD? if
                  plan AL sp COPY-SPREAD NULLABLE:SOME b BINDING-SPREAD !
               then
            then
         ENDOF
      ;MATCH
   loop ;

\ Joins rd's occurrences into r's bindings, their conditions to its WHERE but
\ for those r's FROM tests.
: MEET-READ ( ^plan ^reader ^VEC:vector<binding> ^relation -- )
   {: plan rd:^ occs:^ r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   r RELATION-WHERE @ NULLABLE:SOME {: where:nullable<clause> :}
   occs VEC:COUNT 0= if exit then
   plan scope FINDER {: f :}
   occs VEC:COUNT 0 ?do
      occs i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      k 0< if false else r rd i scope k VEC:AT BINDING-SQL @ MET-INSIDE? then
      {: met:bool :}
      plan scope o k met if NULLABLE:NONE else where then false MEET-AT
   loop ;

\ Each value of r that the item's arms, one per description source, would
\ each write becomes a stand first.
: ARM-STANDS ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   plan it ORIGIN-COUNT 2 < if exit then
   it ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: cols:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      plan bs cols i VEC:AT BINDING-VAR @ FIND-PLACE {: k:n :}
      k -1 > if plan r bs k VEC:AT +VALUE-STAND then
   loop ;

\ Whether r binds variable var, -1 for none, always to one constant term.
: BINDS-CONSTANT? ( ^plan ^relation n -- bool )
   {: plan r:^ var:n :}
   var 0< if false exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs var FIND-PLACE {: k:n :}
   k 0< if false exit then
   bs k VEC:AT CONSTANT-BINDING? ;

\ Sets anchored on r's binding of triple end at's variable where other is a
\ constant, or a variable the folding group's FILTERs fix or r binds to one.
: ANCHOR-END ( ^plan ^relation n n -- )
   {: plan r:^ at:n other:n :}
   plan TREE {: state :}
   at 0= other 0= or if exit then
   state at VARIABLE? 0= if exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   bs plan at FOUND-VAR FIND-VAR {: k:n :}
   k 0< if exit then
   state other VARIABLE? if
      plan other FOUND-VAR {: v:n :}
      plan v FILTER-FIXED? plan r v BINDS-CONSTANT? or 0= if exit then
   then
   true bs k VEC:AT BINDING-ANCHORED! ;

\ Sets anchored on r's binding of joined triple item it's variable ends
\ where ANCHOR-END says, once the item joined r.
: ANCHOR-ITEM ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   it JOINED-TRIPLE? 0= if exit then
   it 0 ITEM-PART it 2 ITEM-PART {: s:n o:n :}
   plan r s o ANCHOR-END  plan r o s ANCHOR-END ;

\ Joins item at into r less settled variables, the drivers after it before
\ index to join this r; a triple through by, none for no record, at row k.
: JOIN-STEP
   ( ^plan ^VEC:vector<item> n n nullable<reader> n ^relation -- )
   {: plan items:^ at:n to:n by:nullable<reader> k:n r:^ :}
   items at VEC:AT {: it:^ :}
   plan it r ARM-STANDS
   r RELATION-BINDINGS @ {: scope:^ :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ if
      plan WORK-ARENA {: work:^ :}
      work ARENA:MARK {: mark:n :}
      by MATCH nullable
         \ No record: no solution, as JOIN-VALUES writes for no row.
         none OF
            plan r RELATION-WHERE @ plan TEXTS s" false" TEXT-REL +CONDITION
         ENDOF
         some OF {: rd:^ :}
            plan items at to rd k r SINGLE-SQL {: occs:^ :}
            plan scope occs SETTLED {: done :}
            plan rd occs r MEET-READ
            plan r done FORGET-ALL
            plan scope occs KEEP-SPREADS
            plan it r ANCHOR-ITEM
         ENDOF
      ;MATCH
      work mark ARENA:CUT exit
   then
   \ Path and bind items, which have no columns, join elsewhere.
   it ITEM-COLUMNS @ MATCH nullable
      none OF ENDOF
      some OF {: cols:^ :}
         it ITEM-BRANCHES @ MATCH nullable
            none OF
               plan items at cols r it ITEM-HELD @ plan it SUB-SELECT? and
               TABLE-STEP
            ENDOF
            some OF plan it rot cols r GROUP-UNION-STEP ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ The scope the OPTIONAL's FILTERs read, made in al: LeftJoin tests them on
\ the rows the group matched, so its columns are bound as the group binds them.
: FILTER-SCOPE ( ^plan ^item ^VEC:vector<binding> ^VEC:vector<binding>
      ^ALLOC:allocator -- ^VEC:vector<binding> )
   {: plan it:^ cols:^ scope:^ al:^ :}
   it ITEM-FILTERS @ LEN 0= if scope exit then
   al scope COPY-SCOPE {: seen:^ :}
   plan seen cols NULLABLE:NONE false MEET-ALL seen ;

\ The OPTIONAL's derived table: its group's FROM and WHERE, or for a union's
\ branches their SELECT, which joins the union's table where left unjoined.
: SIDE-TABLE ( ^plan ^item ^VEC:vector<binding> -- ^rel )
   {: plan it:^ cols:^ :}
   it ITEM-BRANCHES @ MATCH nullable
      none OF
         it ITEM-TABLE @ {: t:^ :}
         it ITEM-WHERE @ NULLABLE:SOME? 0= if t exit then
         plan t it ITEM-WHERE @ cols DERIVED-TABLE drop exit
      ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   it ITEM-TABLE @ {: from:^ :} it ITEM-WHERE @ {: where:nullable<clause> :}
   plan b from cols where WHOLE-OF
   plan from where cols DERIVED-TABLE drop
   work mark ARENA:CUT ;

\ Names list's merged values on u, the OPTIONAL's side of the LEFT JOIN,
\ which is made of t in the work arena when none and list holds any, under
\ the item's WHERE, of no conditions where it has none.
: MET-FROM ( ^plan ^item ^VEC:vector<binding> ^rel str nullable<relation>
      ^VEC:vector<^binding> -- nullable<relation> )
   {: plan it:^ cols:^ t:^ alias:str u list:^ :}
   list VEC:COUNT 0= if u exit then
   u MATCH nullable
      none OF
         plan NEW-SQL {: from:^ :}
         alias STR:LEN 0= if from t +REL else t from alias +AS-OF then
         it ITEM-WHERE @ MATCH nullable
            none OF plan plan WORK-AL CLAUSE-IN ENDOF
            some OF ENDOF
         ;MATCH {: where:^ :}
         plan WORK-AL from where cols RELATION-IN
      ENDOF
      some OF ENDOF
   ;MATCH {: side:^ :}
   plan side list NAME-MERGES side NULLABLE:SOME ;

\ In the work arena, scope's merged values, of variables bs binds or with own
\ does not, read twice; without own, only the ON's reads count.
: SEEN-MERGES ( ^plan ^item ^VEC:vector<binding> ^VEC:vector<binding>
      ^VEC:vector<binding> bool -- ^VEC:vector<^binding> )
   {: plan it:^ cols:^ bs:^ scope:^ own:bool :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: out:^ :}
   it ITEM-FILTERS @ MATCH nullable none OF out exit ENDOF some OF ENDOF ;MATCH
   {: fs:^ :}
   fs VEC:COUNT 0= if out exit then
   plan WORK-AL 0 [type] ^binding VEC:NEW {: ms:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: ns:^ :}
   plan scope scope VEC:COUNT LIST-FINDER {: scope-f :}
   cols scope = if scope-f else plan cols cols VEC:COUNT LIST-FINDER then
   {: cols-f :}
   scope VEC:COUNT 0 ?do
      scope i VEC:AT {: b:^ :} b BINDING-VAR @ {: var:n :}
      b NAMEABLE? if
         plan scope-f scope var FIND-BY i =  plan bs var FIND-PLACE -1 > own xor and
         plan cols-f cols var FIND-BY -1 > and if
            plan fs var FILTER-READ-COUNT {: c:n :}
            own if 0 else 1 then c <
            if b ms VEC:PUSH !  c ns VEC:PUSH ! then
         then
      then
   loop plan scope-f END-FINDER  cols scope <> if plan cols-f END-FINDER then
   out ms VEC:COUNT VEC:RESERVE-N
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   false ns VEC:COUNT 0 ?do ns i VEC:AT @ 1 = or loop
   if plan it NEEDED then
   ms VEC:COUNT 0 ?do
      ms i VEC:AT @ {: b:^ :} ns i VEC:AT @ {: c:n :}
      c 1 > if true else plan b BINDING-VAR @ READS-AFTER 0<> then
      if b out VEC:PUSH ! then
   loop
   work mark ARENA:CUT out ;

\ Whether no solution of pattern n, a group's part, binds the variable: a
\ BIND of another, or a pattern that PATTERN-BINDS? it not.
: BINDS-NONE? ( ^plan n n -- bool )
   {: plan part:n var:n :} plan TREE {: state :}
   state part NODE-K N-BIND = if
      state state part NODE-B@ plan var NAME-NUMBER NUMBER-NAMED? 0= exit
   then
   plan part var PATTERN-BINDS? 0= ;

\ Whether `=` on the variable reaches a triple's read in each solution of
\ pattern n that binds it, top the OPTIONAL's group: of a union, in each
\ branch; of a group, in each part that binds it, none stopping it as in
\ REACHED?; of any other pattern, by REACHED?.
: BOUND-REACHED? ( ^plan n n bool -- bool )
   {: plan part:n var:n top:bool :}
   plan TREE {: state :} state part NODE-K {: kind:n :}
   kind N-UNION = if
      plan state part NODE-A@ var false RECURSE 0= if false exit then
      plan state part NODE-B@ var false RECURSE exit
   then
   kind N-GROUP = if
      state part NODE-A@ begin dup 0<> while
         {: list:n :} state list NODE-A@ {: x:n :}
         plan x top STOPS-EQ? if false exit then
         plan x var false RECURSE 0= if false exit then
         state list NODE-B@
      repeat drop true exit
   then
   plan part var BINDS-NONE? if true exit then
   plan part var false REACHED? ;

\ Whether the OPTIONAL gates its meeting of column o with the scope's binding:
\ one always, one maybe, an index serving o, `=` reaching the group's reads.
: GATE-COLUMN? ( ^plan ^item ^VEC:vector<binding> ^binding -- bool )
   {: plan it:^ scope:^ o:^ :}
   plan scope o BINDING-VAR @ FIND-PLACE {: k:n :}
   k 0< if false exit then
   scope k VEC:AT {: s:^ :}
   plan TREE it ITEM-NODE @ NODE-A@ {: part:n :}
   o BINDING-ALWAYS? if
      plan s o GATE-MEETING NULLABLE:SOME? 0= if false exit then
      plan part o BINDING-VAR @ true REACHED? exit
   then
   \ The scope's always s against the maybe o: the gate +COLUMN-GATE writes.
   s BINDING-ALWAYS? 0= o INDEX-SERVES? 0= or if false exit then
   plan plan s o SAME-SQL TESTABLE? 0= if false exit then
   plan part o BINDING-VAR @ true BOUND-REACHED? ;

\ Whether the OPTIONAL's table tests its meetings itself: a gated compile, its
\ group no CTE nor order-dependent sub-SELECT, a GATE-COLUMN?, reads in MOST.
: GATED-OPTIONAL? ( ^plan ^item ^VEC:vector<binding> ^VEC:vector<binding>
      -- bool )
   {: plan it:^ cols:^ scope:^ :}
   plan PLAN-GATING @ GATING-UNGATED GATING-EQ if false exit then
   plan TREE dup it ITEM-NODE @ NODE-A@ READ-ORDERED? if false exit then
   it ITEM-READS @ {: reads:n :}
   reads 0= if false exit then
   0 cols VEC:COUNT 0 ?do
      plan it scope cols i VEC:AT GATE-COLUMN? if 1+ then
   loop {: n:n :}
   n 0= if false exit then
   it ITEM-BRANCHES @ NULLABLE:SOME? 0= it ITEM-WHERE @ NULLABLE:SOME? and
   if 1 else 0 then plan PLAN-READS @ + reads n * + MOST <= ;

\ Whether `=` or sameTerm e compares a variable with itself.
: SELF-EQUAL? ( ^syntax n -- bool )
   {: state e:n :}
   state e OP-EQ OP? if
      state state e NODE-A@ state e NODE-B@ ONE-NAME? exit
   then
   state e OP-SAMETERM OP? 0= if false exit then
   state state e 0 ARGUMENT@ state e 1 ARGUMENT@ ONE-NAME? ;

\ Whether kind or DATATYPE test e holds of every value its argument's
\ binding in bs can take, by that binding's shape.
: SHAPE-SETTLED? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan bs:^ e:n :}
   plan e TEST-CALL {: call:n :}
   call 0= if false exit then
   plan plan TREE call 0 ARGUMENT@ FOUND-VAR {: var:n :}
   var 0< if false exit then
   bs var FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT BINDING-SHAPE @ {: shape:n :}
   shape 0< if false exit then
   plan e shape SHAPE-TEST$ s" true" STR:= ;

\ Whether a conjunct of test e on variables bound always keeps some rows and
\ drops others; SELF-EQUAL? drops only NaNs, too few to be worth a copy.
: CUTS? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan bs:^ e:n :} plan TREE {: state :}
   state e REPEATED? if false exit then
   state e OP-AND OP? if
      plan bs state e NODE-A@ RECURSE if true exit then
      plan bs state e NODE-B@ RECURSE exit
   then
   state e VOLATILE? if false exit then
   plan e [: drop true ;] READS-ANY? 0= if false exit then
   state e OP-BOUND OP? if false exit then
   plan bs e SHAPE-SETTLED? if false exit then
   state e SELF-EQUAL? 0= ;

\ Adds to own FILTER f's conjuncts that call nothing volatile; answers the
\ conditions own gained, none unless f's test CUTS?.
: +OWN-FILTER ( ^plan ^VEC:vector<binding> n ^clause -- n )
   {: plan bs:^ f:n own:^ :}
   own CLAUSE-CONDITIONS @ VEC:COUNT {: was:n :}
   plan bs f false own +FILTER
   plan bs plan TREE f NODE-A@ CUTS? 0= if 0 exit then
   own CLAUSE-CONDITIONS @ VEC:COUNT was - ;

\ Sums +OWN-FILTER over the FILTERs on what bs binds always, but one with
\ EXISTS, which compiles a group; each FILTER is still written where it is.
: +OWN-FILTERS ( ^plan ^VEC:vector<binding> nullable<VEC:vector<n>> ^clause
      -- n )
   {: plan bs:^ list own:^ :}
   plan TREE {: state :}
   list MATCH nullable
      none OF 0 exit ENDOF
      some OF ENDOF
   ;MATCH {: fs:^ :}
   0 fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :} state f NODE-A@ {: e:n :}
      false state e [: EXISTS-LEAF ;] WALK 0=
      if plan bs NULL-PTR e ALL-BOUND? else false then
      if plan bs f own +OWN-FILTER + then
   loop ;

\ ROW-LAST: item, or where +OWN-FILTERS answers a condition, one materialized
\ copy under the alias of item's rows the readers' own tests hold of.
: FILTERED-COPY ( ^plan ^rel str ^VEC:vector<^reader> -- ^rel )
   {: plan item:^ alias:str rs:^ :}
   plan GROUP-FILTERS LEN 0= if item exit then
   plan NEW-CLAUSE {: own:^ :}
   plan plan rs alias own OWN-SLOTS plan GROUP-FILTERS own +OWN-FILTERS
   0= if item exit then
   plan plan item own COPY-BODY alias GATE-COPY ;

\ Gates column o, which the scope's s binds always and o maybe, on o: its
\ value is the gate's left, and own gains `o IS NULL`, true in the last
\ branch, so its copy holds only the rows that meet every outer row.
: +COLUMN-GATE ( ^plan ^binding ^binding ^VEC:vector<gate> ^clause -- )
   {: plan s:^ o:^ gates:^ own:^ :}
   gates VEC:PUSH {: g:^ :}
   o BINDING-SQL @ g GATE-LEFT ! plan s o SAME-SQL g GATE-SAME !
   s BINDING-SQL @ g GATE-RIGHT !
   plan NEW-SQL {: v:^ :} v o +BINDING v s"  IS NULL" +SQL
   plan own v +OWN-TEST ;

\ The OPTIONAL's table t under the alias as a lateral testing what cols meet of
\ r, gated on r's value, made a stand first where r binds it maybe and the
\ column always, or on a GATE-COLUMN? r binds always; its last branch reads
\ one copy of t, cut by +OWN-FILTERS and each such column's `IS NULL`.
: GATED-SIDE ( ^plan ^item ^rel str ^VEC:vector<binding> ^relation -- ^rel )
   {: plan it:^ t:^ alias:str cols:^ r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan plan WORK-AL CLAUSE-IN {: strict:^ :}
   plan WORK-AL 0 [type] gate VEC:NEW {: gates:^ :}
   plan NEW-CLAUSE {: own:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: o:^ :}
      plan scope o BINDING-VAR @ FIND-PLACE {: k:n :}
      k -1 > if
         scope k VEC:AT {: s:^ :}
         s BINDING-ALWAYS? o BINDING-ALWAYS? 0= and if
            plan it scope o GATE-COLUMN? if plan s o gates own +COLUMN-GATE then
         else
            s BINDING-ALWAYS? if true else plan it scope o GATE-COLUMN? then
            if
               s BINDING-ALWAYS? 0= o BINDING-ALWAYS? and if
                  plan r s +VALUE-STAND
               then
               plan s o strict gates INSIDE drop
            then
         then
      then
   loop
   plan NEW-SQL {: x:^ :} t x alias +AS-OF
   gates VEC:COUNT 0= if x exit then
   \ +GATED writes the group once more for each gate.
   plan it ITEM-READS @ gates VEC:COUNT * COUNT-READS
   own CLAUSE-CONDITIONS @ VEC:COUNT {: nulls:n :}
   plan  plan cols it ITEM-FILTERS @ own +OWN-FILTERS  nulls +
   0= if t else plan x own COPY-BODY then  alias GATE-COPY {: last:^ :}
   plan NEW-SQL {: out:^ :}
   out s" LATERAL " +SQL
   plan out x last alias strict gates plan cols PUSHED-BINDS? +GATED drop out ;

\ Whether r looks the OPTIONAL's group up: a kept EXISTS, rows that
\ ROWS-READ-OUTER?, a group of several unordered reads that LOOKS-UP?.
: OPTIONAL-LOOKUP? ( ^plan ^item ^VEC:vector<binding> ^relation -- bool )
   {: plan it:^ cols:^ r:^ :}
   plan KEPT-AROUND? 0= it ITEM-READS @ 0= or if false exit then
   plan r ROWS-READ-OUTER? 0= if false exit then
   r RELATION-BINDINGS @ {: scope:^ :}
   plan it TESTS-PAIRS? if false exit then
   plan TREE {: state :} state it ITEM-NODE @ NODE-A@ {: group:n :}
   state group READ-ORDERED? if false exit then
   it ITEM-BRANCHES @ NULLABLE:SOME? 0= state group ONE-TRIPLE? and
   if false exit then
   cols VEC:COUNT 0 ?do
      plan cols i VEC:AT scope group LOOKS-UP? if true unloop exit then
   loop false ;

\ The OPTIONAL's group from PINNED-TABLE under alias, with its columns and
\ screen records; else the unpinned ones, on made false.
: PIN-OPTIONAL ( ^plan ^item nullable<VEC:vector<item>> n ^VEC:vector<binding>
      ^relation ^rel str ^clause -- ^rel ^VEC:vector<binding> n n )
   {: plan it:^ items at:n cols:^ r:^ t:^ alias:str on:^ :}
   it ITEM-FIRST-SCREEN @ it ITEM-END-SCREEN @ {: own:n own-end:n :}
   items MATCH nullable
      none OF t cols own own-end exit ENDOF
      some OF ENDOF
   ;MATCH {: before:^ :}
   plan TREE it ITEM-NODE @ NODE-A@ {: group:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL cols VEC:COUNT [type] bool VEC:NEW-N {: looked:^ :}
   cols VEC:COUNT 0 ?do
      plan cols i VEC:AT bs group LOOKS-UP? looked i VEC:AT !
   loop
   \ Untested: the ON applies the OPTIONAL's FILTERs.
   plan it group before at cols r looked false PINNED-TABLE rot drop
   {: table new:^ first:n last:n :}
   table MATCH nullable
      none OF
         plan on plan TEXTS s" false" TEXT-REL +CONDITION
         t cols own own-end
      ENDOF
      some OF {: p:^ :}
         plan own own-end DROP-SCREENS
         plan alias new RELABEL  p new first last
      ENDOF
   ;MATCH ;

\ Appends `LEFT JOIN` and the OPTIONAL's table to r's FROM, its meetings in
\ on; answers FILTER-SCOPE, a lateral's closing text and its screen records.
: +OPTIONAL-TABLE ( ^plan ^item nullable<VEC:vector<item>> n
      ^VEC:vector<binding> ^relation ^clause ^ALLOC:allocator
      -- ^VEC:vector<binding> nullable<rel> n n )
   {: plan it:^ items at:n cols:^ r:^ on:^ al:^ :}
   r RELATION-FROM @ {: from:^ :} r RELATION-BINDINGS @ {: bs:^ :}
   items MATCH nullable
      \ An OPTIONAL past the slice is never looked up: no EXISTS is around.
      none OF false ENDOF
      some OF drop plan it cols r OPTIONAL-LOOKUP? ENDOF
   ;MATCH {: looks:bool :}
   \ Asked before RELABEL makes cols the side table's columns.
   plan it cols bs GATED-OPTIONAL? {: gates:bool :}
   it ITEM-BRANCHES @ MATCH nullable
      none OF gates looks or if NULLABLE:NONE else it ITEM-WHERE @ then ENDOF
      some OF {: b:^ :}
         \ A CTE would hide the branches from `=`.
         gates looks or if false b BRANCHES-ONCE ! then NULLABLE:NONE
      ENDOF
   ;MATCH {: view:nullable<clause> :}
   view MATCH nullable
      none OF
         plan it cols SIDE-TABLE plan NEXT-ALIAS {: side:^ named:str :}
         plan named cols RELABEL
         looks 0= gates and if plan it side named cols r GATED-SIDE s" "
         else side named then looks
      ENDOF
      some OF drop it ITEM-TABLE @ s" " false ENDOF
   ;MATCH {: t:^ alias:str looked:bool :}
   \ No equality is written for a pinned column: r keeps its binding of each.
   looked if plan it items at cols r t alias on PIN-OPTIONAL
   else t cols it ITEM-FIRST-SCREEN @ it ITEM-END-SCREEN @ then
   {: table:^ list:^ first:n last:n :}
   \ RELABEL left a pinned table's columns nothing to name: only the FILTER
   \ scope names over it, read by the ON within the lateral.
   plan it list table alias NULLABLE:NONE plan list bs false MERGED-AGAIN
   MET-FROM {: met :}
   plan it list table alias met plan it list bs list true SEEN-MERGES MET-FROM
   {: own :}
   \ After MET-FROM, whose NAME-MERGES renames in place the bindings scope
   \ copies; before ADOPT-ALL, which consumes a list longer than bs.
   plan it list bs al FILTER-SCOPE {: scope:^ :}
   plan it list table alias own plan it list bs scope false SEEN-MERGES MET-FROM
   {: u :}
   looked if
      r s"  LEFT JOIN LATERAL (SELECT " +JOIN
      from alias +SQL from s" .* FROM " +SQL
   else r s"  LEFT JOIN " +JOIN then
   u MATCH nullable
      none OF
         alias STR:LEN 0= if from table +REL else table from alias +AS-OF then
      ENDOF
      some OF {: side:^ :} from plan side JOINED-TABLE +REL ENDOF
   ;MATCH
   \ A group's FROM as it is brings its tables, a derived table one.
   view MATCH nullable
      none OF 1 ENDOF
      some OF drop it ITEM-TABLES @ ENDOF
   ;MATCH
   u MATCH nullable none OF ENDOF some OF RELATION-TABLES @ + ENDOF ;MATCH
   r +TABLES
   plan r list on ADOPT-ALL
   view MATCH nullable
      none OF ENDOF
      some OF {: where:^ :} plan on where ABSORB ENDOF
   ;MATCH scope
   looked if
      plan NEW-SQL {: x:^ :}
      x s"  OFFSET 0) AS " +SQL x alias +SQL x s"  ON true" +SQL x NULLABLE:SOME
   else NULLABLE:NONE then first last ;

\ Writes the ON of r's LEFT JOIN to from, made in al, testing a guard's value
\ bound; by its reach it settles the records its table's group opened.
: +ON ( ^plan ^item nullable<VEC:vector<item>> n ^VEC:vector<binding>
      ^relation ^rel ^ALLOC:allocator nullable<binding> -- )
   {: plan it:^ items at:n cols:^ r:^ from:^ al:^ guard:nullable<binding> :}
   plan al CLAUSE-IN {: on:^ :}
   \ The table's scratch ends before +FILTERS, whose EXISTS compiles the
   \ next level; what +FILTERS reads of the table, on and seen, is in al.
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it items at cols r on al +OPTIONAL-TABLE
   {: seen:^ tail first:n last:n :}
   work mark ARENA:CUT
   plan PLAN-FILTERING @ {: was :}  r NULLABLE:SOME plan PLAN-FILTERING !
   plan seen it ITEM-FILTERS @ s" " on +FILTERS
   was plan PLAN-FILTERING !
   guard MATCH nullable
      none OF ENDOF
      some OF {: b:^ :}
         plan PLAN-OUT @ {: out:^ :}
         plan NEW-SQL {: v:^ :} v plan PLAN-OUT !
         plan b +IS-BOUND out plan PLAN-OUT !
         plan on v +OWN-TEST
      ENDOF
   ;MATCH
   plan first last on SUBPLAN-REACH SETTLE
   tail MATCH nullable
      none OF
         from s"  ON " +TEXT
         on CLAUSE-EMPTY? if from s" true" +TEXT else plan from on +CLAUSE then
      ENDOF
      some OF {: x:^ :}
         on CLAUSE-EMPTY? 0= if from s"  WHERE " +TEXT plan from on +CLAUSE then
         from x +REL
      ENDOF
   ;MATCH ;

\ LeftJoin: P LEFT JOINs the FROM, ON P meeting the scope, P's FILTERs and
\ the guard bound, where there is one. An empty FROM is one empty row.
: OPTIONAL-LEFT ( ^plan ^item nullable<VEC:vector<item>> n
      ^VEC:vector<binding> ^relation nullable<binding> -- )
   {: plan it:^ items at:n cols:^ r:^ guard:nullable<binding> :}
   r RELATION-FROM @ {: from:^ :}
   from EMPTY? if
      plan plan TEXTS s" (SELECT)" TEXT-REL from +AS drop 1 r +TABLES
   then
   plan r cols true NAME-MET
   it ITEM-FILTERS @ MATCH nullable
      none OF ENDOF
      some OF {: fs:^ :} plan it r fs NAME-REREAD ENDOF
   ;MATCH
   \ on is read only until the ON is written: outside any region it goes in
   \ one of its own, inside one in AL, as r's bindings grow while on is live.
   plan PLAN-REGION @ MATCH nullable
      none OF
         plan OWN-REGION {: rg:^ :}
         plan it items at cols r from rg REGION-ALLOCATOR guard +ON
         rg END-REGION
      ENDOF
      some OF drop plan it items at cols r from plan AL guard +ON ENDOF
   ;MATCH ;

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

\ Whether the OPTIONAL joins branch by branch: it TESTS-PAIRS?, or 2+ branches
\ are ANCHORED? in r's scope, unless in a kept EXISTS r's rows ROWS-READ-OUTER?.
: BY-BRANCH? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan it TESTS-PAIRS? if true exit then
   plan KEPT-AROUND? plan r ROWS-READ-OUTER? and if false exit then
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

\ LeftJoin: OPTIONAL-LEFT, unless P joins branch by branch.
: OPTIONAL-STEP ( ^plan ^item nullable<VEC:vector<item>> n
      ^VEC:vector<binding> ^relation -- )
   {: plan it:^ items at:n cols:^ r:^ :}
   plan it r BY-BRANCH?
   if plan it cols r BY-BRANCH exit then
   plan it items at cols r NULLABLE:NONE OPTIONAL-LEFT ;

\ Whether record rec reads p at a term and o at a column slot with no `key`,
\ a `lookup` key or a guard: that column, or the lookup's, is o, NULL for none.
: OBJECT-SLOT? ( ^plan n -- bool )
   {: plan rec:n :}
   plan rec 1 RECORD-SLOT SLOT-KIND drop 0< 0= if false exit then
   plan rec 2 RECORD-SLOT {: sl:^ :}
   sl SLOT-KIND drop 0< if false exit then
   sl SLOT-KEY @ NULLABLE:SOME? 0=  sl SLOT-GUARD @ STR:LEN 0<>  or
   sl SLOT-LOOKUP? or ;

\ Whether the reader's triple has a constant predicate and a variable object
\ the outer layers do not bind, and each of its records is OBJECT-SLOT?.
: OBJECT-COLUMN? ( ^plan ^reader -- bool )
   {: plan rd:^ :}
   rd 2 READER-CLASS PART-VAR <> if false exit then
   rd 1 READER-CLASS PART-VAR = if false exit then
   rd READER-RECS @ {: recs:^ :}
   recs VEC:COUNT 0 ?do
      plan recs i VEC:AT @ OBJECT-SLOT? 0= if false unloop exit then
   loop
   plan plan PLAN-OUTER @ plan rd 2 READER-PART VAR BOUND-IN NULLABLE:SOME? 0= ;

\ Binds the reader's object, maybe, to its column of r's row, or a `lookup`
\ slot's to the lookup's own join: key and value NULL together.
: +ROW-OBJECT ( ^plan ^reader ^relation ^subject-row -- )
   {: plan rd:^ r:^ row:^ :}
   row SUBJECT-ROW-ALIAS @ {: alias:str :}
   plan 1 NEW-BINDINGS {: occs:^ :}
   plan rd READER-RECS @ 0 VEC:AT @ 2 RECORD-SLOT {: sl:^ :}
   sl SLOT-KEY @ LOOKUP-OF MATCH nullable
      none OF plan rd alias NULL-PTR occs NULLABLE:NONE 1 SLOTS-SQL ENDOF
      some OF {: k:^ :}
         plan sl k LOOKUP-SLOT {: ls:^ e:^ :}
         plan plan r row true JOINS-THROUGH k alias e sl SLOT-COL @
         +OPTIONAL-LOOKUP {: a:str :}
         plan rd 2 READER-PART ls a NULL-PTR occs NULLABLE:NONE +SLOT
      ENDOF
   ;MATCH
   plan r RELATION-BINDINGS @ occs NULLABLE:NONE true MEET-ALL ;

\ The triple of the OPTIONAL's group while the group is unfolded.
: UNFOLDED-TRIPLE ( ^item -- nullable<item> )
   ITEM-UNFOLDED @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF
         RELATION-TRIPLE @ MATCH held-triple
            none OF NULLABLE:NONE ENDOF
            lone OF drop NULLABLE:NONE ENDOF
            unfolded OF NULLABLE:SOME ENDOF
            keyed OF drop NULLABLE:NONE ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ The unfolded OPTIONAL's triple x as a reader, in the work arena; none
\ where it reads no record.
: UNFOLDED-READER ( ^plan ^item -- nullable<reader> )
   {: plan x:^ :}
   plan x LIVE-RECS MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: recs:^ :} plan x recs READER-OF NULLABLE:SOME ENDOF
   ;MATCH ;

: UNFOLDED-OBJECT ( ^plan ^item -- n ) 2 ITEM-PART VAR ;

\ The unfolded OPTIONAL's group's `trail`.
: UNFOLDED-TRAIL ( ^item -- nullable<VEC:vector<item>> )
   ITEM-UNFOLDED @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF RELATION-TRAIL @ ENDOF
   ;MATCH ;

\ Whether OPTIONAL a reads, by its columns or FILTERs, a variable of bs
\ but subject variable s.
: SHARES-SCOPE? ( ^plan ^item ^VEC:vector<binding> n -- bool )
   {: plan a:^ bs:^ s:n :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT BINDING-VAR @ {: var:n :}
      var s <> if
         a ITEM-COLUMNS @ var FIND-COLUMN -1 > if true unloop exit then
         a ITEM-FILTERS @ MATCH nullable
            none OF ENDOF
            some OF {: fs:^ :}
               fs VEC:COUNT 0 ?do
                  plan fs i VEC:AT @ var NODE-READ-COUNT 0<>
                  if true unloop unloop exit then
               loop
            ENDOF
         ;MATCH
      then
   loop false ;

\ Whether r binds the object of the unfolded OPTIONAL it's triple x, or any
\ variable but the subject that an OPTIONAL after x reads.
: OBJECT-BOUND? ( ^plan ^item ^item ^relation -- bool )
   {: plan it:^ x:^ r:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs plan x UNFOLDED-OBJECT FIND-PLACE -1 > if true exit then
   it UNFOLDED-TRAIL MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: items:^ :}
   plan it ITEM-SUBJECT @ VAR {: s:n :}
   items VEC:COUNT 1 ?do
      plan items i VEC:AT bs s SHARES-SCOPE? if true unloop exit then
   loop false ;

\ FOLD-OPTIONAL, which folds the OPTIONALs after a triple by itself.
defer TRAIL-OPTIONAL ( ^plan ^VEC:vector<item> n ^VEC:vector<binding>
   ^relation bool -- bool )

: FOLD-TRAIL ( ^plan ^VEC:vector<item> ^relation -- )
   {: plan items:^ r:^ :}
   plan PLAN-UNFOLDING @ {: was :}  r NULLABLE:SOME plan PLAN-UNFOLDING !
   items VEC:COUNT 1 ?do
      items i VEC:AT ITEM-COLUMNS @ MATCH nullable
         none OF ENDOF
         some OF {: cols:^ :} plan items i cols r false TRAIL-OPTIONAL drop ENDOF
      ;MATCH
   loop
   was plan PLAN-UNFOLDING ! ;

\ Folds the OPTIONALs after triple x into r, x's object bound always until
\ they have; the rows they keep go, as no maybe subject may read a row.
: TRAIL-FOLD ( ^plan ^item ^item ^relation -- )
   {: plan it:^ x:^ r:^ :}
   it UNFOLDED-TRAIL MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: items:^ :}
   plan x UNFOLDED-OBJECT {: o:n :}
   r RELATION-BINDINGS @ dup o FIND-VAR VEC:AT true swap BINDING-ALWAYS!
   r RELATION-ROWS @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH {: kept:n :}
   plan items r FOLD-TRAIL
   r RELATION-BINDINGS @ dup o FIND-VAR VEC:AT false swap BINDING-ALWAYS!
   r RELATION-ROWS @ MATCH nullable
      none OF ENDOF
      some OF kept VEC:RESIZE-N ENDOF
   ;MATCH ;

\ LeftJoin of the unfolded OPTIONAL it of triple x, read from a row r keeps;
\ answers whether r kept one that gives it.
: ROW-OPTIONAL ( ^plan ^item ^item ^relation -- bool )
   {: plan it:^ x:^ r:^ :}
   plan it x r OBJECT-BOUND? if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan x UNFOLDED-READER MATCH nullable
      none OF -1 ENDOF
      some OF {: rd:^ :}
         plan rd r true FIND-ROW {: at:n :}
         \ FIND-ROW finds none in no rows.
         r RELATION-ROWS @ MATCH nullable
            none OF ENDOF
            some OF {: rows:^ :}
               at -1 > if
                  plan rd r  rows at VEC:AT  +ROW-OBJECT
               then
            ENDOF
         ;MATCH at
      ENDOF
   ;MATCH {: k:n :}
   work mark ARENA:CUT
   k 0< if false exit then
   plan it x r TRAIL-FOLD true ;

\ LEFT JOINs by its subject alone the row triple x of it's group g reads,
\ kept as a maybe row; r stays as it is where x reads no record.
: ROW-STEP ( ^plan ^item nullable<VEC:vector<item>> n ^relation ^item
      ^relation -- )
   {: plan it:^ items at:n g:^ x:^ r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan x UNFOLDED-READER MATCH nullable
      none OF false ENDOF
      some OF {: rd:^ :}
         plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ {: src:^ :}
         plan src NEXT-READ-ALIAS {: alias:str :}
         plan g src ROW-TEST-SCOPED alias false +READ-FROM
         plan rd 0 alias NULL-PTR g RELATION-BINDINGS @ g RELATION-WHERE @
         NULLABLE:SOME +PART-SQL
         plan g UNSUBSTITUTE
         g it AS-IS! {: cols:^ :}  plan it items at cols r OPTIONAL-STEP
         plan rd alias r KEEP-ROW {: row:^ :}  true row SUBJECT-ROW-MAYBE !
         plan rd r row +ROW-OBJECT true
      ENDOF
   ;MATCH {: read:bool :}
   work mark ARENA:CUT
   read if plan it x r TRAIL-FOLD then ;

\ LeftJoin of the OPTIONAL: one still unfolded reads its row, joined first
\ where r keeps none.
: OPTIONAL-JOIN ( ^plan ^item nullable<VEC:vector<item>> n
      ^VEC:vector<binding> ^relation -- )
   {: plan it:^ items at:n cols:^ r:^ :}
   it ITEM-UNFOLDED @ MATCH nullable
      none OF ENDOF
      some OF {: g:^ :}
         g RELATION-TRIPLE @ MATCH held-triple
            none OF ENDOF
            lone OF drop ENDOF
            unfolded OF {: x:^ :}
               plan it x r ROW-OPTIONAL 0= if
                  plan it items at g x r ROW-STEP
               then exit
            ENDOF
            keyed OF drop ENDOF
         ;MATCH
      ENDOF
   ;MATCH plan it items at cols r OPTIONAL-STEP ;

\ How the scope shares a variable with the list: 0 never, 1 on some rows, 2
\ on every row; 1 for one the outer layers bind, which bind it maybe.
: SHARING ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- n )
   {: plan scope:^ list:^ :}
   list VEC:COUNT 0= if 0 exit then
   plan scope FINDER {: f :}
   0 list VEC:COUNT 0 ?do
      list i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      k -1 > if
         scope k VEC:AT BINDING-ALWAYS? o BINDING-ALWAYS? and
         plan plan PLAN-OUTER @ o BINDING-VAR @ BOUND-IN NULLABLE:SOME? 0= and
         if drop 2 unloop exit then drop 1
      then
   loop ;

: +NOT-NULL ( ^rel ^binding -- )
   {: v:^ b:^ :}
   b BINDING-ALWAYS? if exit then
   v s"  AND " +SEP v b +BINDING v s"  IS NOT NULL" +SQL ;

\ Adds to where that some variable of occs the scope binds is bound on
\ both sides and unbound in the outer layers, which bind it maybe.
: +BOUND-BOTH ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      ^clause -- )
   {: plan scope:^ occs:^ where:^ :}
   plan NEW-SQL {: any:^ :}
   occs VEC:COUNT 0<> if plan scope FINDER else NULLABLE:NONE then {: f :}
   occs VEC:COUNT 0 ?do
      occs i VEC:AT {: o:^ :}
      plan plan PLAN-OUTER @ o BINDING-VAR @ LOOKUP {: u :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      k -1 > if
         plan NEW-SQL {: both:^ :}
         u MATCH nullable
            none OF ENDOF
            some OF {: ub:^ :} both ub +BINDING both s"  IS NULL" +SQL ENDOF
         ;MATCH
         both scope k VEC:AT +NOT-NULL both o +NOT-NULL
         any s"  OR " +SEP any s" (" +SQL
         any both +REL any s" )" +SQL
      then
   loop
   plan NEW-SQL {: v:^ :}
   v s" (" +SQL v any +REL v s" )" +SQL plan where v +CONDITION ;

\ Whether scope has a binding k, bound maybe, whose variable the outer layers
\ do not bind: a variable MINUS-MEETS may gate.
: INNER-MAYBE? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan scope:^ k:n :}
   k 0< if false exit then
   scope k VEC:AT {: s:^ :}
   s BINDING-ALWAYS? if false exit then
   plan plan PLAN-OUTER @ s BINDING-VAR @ BOUND-IN NULLABLE:SOME? 0= ;

\ MEET-ALL of the MINUS item's occs into scope, its conditions to cond, but
\ in a gated compile through +GATE-MEETS into gates for an occurrence
\ INNER-MAYBE? and GATE-COLUMN? take; answers the occurrences scope shares
\ that it did not take.
: MINUS-MEETS ( ^plan ^item ^VEC:vector<binding> ^VEC:vector<binding>
      ^clause ^VEC:vector<outer-gate> -- n )
   {: plan it:^ scope:^ occs:^ cond:^ gates:^ :}
   plan PLAN-GATING @ GATING-GATED GATING-EQ {: gated:bool :}
   plan scope scope VEC:COUNT occs VEC:COUNT + LIST-FINDER {: f :}
   0 occs VEC:COUNT 0 ?do
      occs i VEC:AT {: o:^ :}
      plan f scope o BINDING-VAR @ FIND-BY {: k:n :}
      gated if plan scope k INNER-MAYBE? else false then
      if plan it scope o GATE-COLUMN? else false then
      if
         scope k VEC:AT {: s:^ :}
         plan s o cond s gates +GATE-MEETS drop plan s o false MERGE
      else
         k -1 > if 1+ then
         plan scope o k cond NULLABLE:SOME false MEET-AT
      then
   loop plan f END-FINDER ;

\ Appends `EXISTS (`, with where it is no NULL-PTR, `SELECT 1 FROM `, from
\ and +PIECE-WHERE's piece p of cond, ending in ` OFFSET 0` when once.
: +MINUS-PIECE ( ^plan ^rel ^rel ^rel ^clause ^VEC:vector<n>
      ^VEC:vector<gate> ^VEC:vector<n> n bool -- )
   {: plan v:^ from:^ with:^ cond:^ at:^ gs:^ ls:^ p:n once:bool :}
   v s" EXISTS (" +SQL with NULL-PTR <> if v with +REL then
   v s" SELECT 1 FROM " +SQL v from +REL
   plan v cond at gs ls p +PIECE-WHERE
   once if v s"  OFFSET 0" +SQL then v s" )" +SQL ;

\ Whether MINUS-MEETS may gate an occurrence of the list's: a gated compile
\ with an INNER-MAYBE? variable of the list's.
: MINUS-GATES? ( ^plan ^VEC:vector<binding> ^VEC:vector<binding> -- bool )
   {: plan scope:^ list:^ :}
   plan PLAN-GATING @ GATING-GATED GATING-EQ 0= if false exit then
   false list VEC:COUNT 0 ?do
      plan scope plan scope list i VEC:AT BINDING-VAR @ FIND-PLACE INNER-MAYBE?
      or
   loop ;

\ Appends the group's FROM items t to from, or its solutions as a derived
\ table where it has none; answers its columns and the WHERE for the meets.
: +MINUS-FROM ( ^plan ^rel nullable<clause> ^VEC:vector<binding> ^rel
      -- ^VEC:vector<binding> ^clause )
   {: plan t:^ where cols:^ from:^ :}
   t EMPTY? 0= if
      from t +REL cols
      where MATCH nullable
         none OF plan NEW-CLAUSE ENDOF
         some OF ENDOF
      ;MATCH exit
   then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan t where cols DERIVED-TABLE {: d:^ ds:^ :}
   plan d ds from +TABLE work mark ARENA:CUT plan NEW-CLAUSE ;

\ Whether a triple binds var, at no end of a path that may match zero
\ length, and no member of the group but its triples and FILTERs names var.
: MINUS-SHARED? ( ^plan n n -- bool )
   {: plan group:n var:n :}
   plan TREE {: state :}
   false state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K {: k:n :}
      k N-TRIPLE = k N-OBJECTS = or if
         state part NODE-B@ {: p:n :}
         state p NODE-K N-PATH = if state p MATCHES-EMPTY? 0= else true then
         plan part var PATTERN-BINDS? and or
      else
         k N-FILTER <> if
            plan part [: var = ;] READS-ANY? if drop false exit then
         then
      then
      state list NODE-B@
   repeat drop ;

\ A layer over the substitution of r's bindings bound always whose variable
\ is MINUS-SHARED? and no substitution binds: bound on both sides of every
\ pair, it is compatible where equal; none where none is.
: MINUS-LAYER ( ^plan n ^relation -- nullable<layer> )
   {: plan group:n r:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   plan AL 0 BINDINGS-IN {: bs:^ :}
   scope VEC:COUNT 0 ?do
      scope i VEC:AT {: x:^ :} x BINDING-VAR @ {: var:n :}
      x BINDING-ALWAYS? plan plan var NAME-NUMBER OUTER-NAMED? 0= and
      plan var BLANK-VAR? 0= and if
         plan group var MINUS-SHARED? if x bs COPY-BINDING then
      then
   loop
   bs VEC:COUNT 0= if NULLABLE:NONE exit then
   plan AL [type] layer ALLOC:NEW {: l:^ :}
   bs l LAYER-BINDINGS ! plan PLAN-OUTER @ l LAYER-UNDER ! l NULLABLE:SOME ;

\ Minus: NOT EXISTS a row of P that meets the scope with a shared variable
\ bound on both sides, apart as a negated EXISTS; nothing when none can be.
\ The group compiles here, against the items before it as at ITEMS, with
\ MINUS-LAYER as the substitution.
: MINUS-STEP ( ^plan ^VEC:vector<item> n ^relation -- )
   {: plan items:^ at:n r:^ :}
   items at VEC:AT {: it:^ :} it ITEM-NODE @ {: node:n :}
   plan TREE node NODE-A@ {: group:n :}
   \ As in EXISTS+, the group's rels are a's, its leaves the statement's.
   plan PLAN-REGION @ {: enclosing :} plan NESTED-REGION {: a:^ :}
   a NULLABLE:SOME plan PLAN-REGION !
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   a REGION-ALLOCATOR plan PLAN-AL ! plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan AL at [type] item VEC:NEW-N {: before:^ :}
   at 0 ?do items i VEC:AT @ before i VEC:AT ! loop
   \ The level is found again by index: pushes may move the levels.
   plan PLAN-LEVELS @ VEC:COUNT 1- {: top:n :}
   plan PLAN-LEVELS @ top VEC:AT LEVEL-ITEMS @ {: was-items :}
   before NULLABLE:SOME plan PLAN-LEVELS @ top VEC:AT LEVEL-ITEMS !
   plan group r MINUS-LAYER {: layer :}
   plan PLAN-OUTER @ {: outer :}
   layer NULLABLE:SOME? if plan layer PUSH-OUTER else 0 0 then
   {: binders:n base:n :}
   plan PLAN-HOME @ {: was-home:^ :} plan NEW-HOME {: home:^ :}
   home plan PLAN-HOME !
   plan PLAN-GRAPH @ {: graph:str :} it ITEM-GRAPH @ plan PLAN-GRAPH !
   plan PLAN-FILTERING @ {: level :}  NULLABLE:NONE plan PLAN-FILTERING !
   plan TABLE-MARK {: reads:n added:n :} plan PLAN-NEST-READS @ {: nested:n :}
   plan PLAN-UNJOINED @ {: held:bool :} false plan PLAN-UNJOINED !
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan PLAN-OWNER @ {: owner:n :}
   \ The body is planned apart: its screens are not the parent's.
   plan BODY-ENTER {: flags :}
   plan EDGE-MINUS node NULLABLE:NONE NULLABLE:NONE PUSH-LEVEL
   plan TREE group TESTS? plan TOP-LEVEL LEVEL-TESTED !
   plan group before NULLABLE:SOME CLOSED {: g:^ :}
   plan POP-LEVEL  plan flags BODY-LEAVE
   plan PLAN-SCREENS @ screens VEC:RESIZE-N  owner plan PLAN-OWNER !
   plan PLAN-UNJOINED @ {: holds:bool :}
   \ ITEM-READS: the group's reads, or 0 where its fold appended a CTE.
   plan ADDED-CTES added = if plan PLAN-READS @ reads - else 0 then
   it ITEM-READS !
   level plan PLAN-FILTERING !  graph plan PLAN-GRAPH !
   was-home plan PLAN-HOME !
   layer NULLABLE:SOME? if plan outer binders base POP-OUTER then
   was-items plan PLAN-LEVELS @ top VEC:AT LEVEL-ITEMS !
   g RELATION-EMPTY? if
      held plan PLAN-UNJOINED !
      reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
      al plan PLAN-AL ! was plan PLAN-TEXTS ! enclosing plan PLAN-REGION !
      a END-REGION exit
   then
   held holds or plan PLAN-UNJOINED !  holds it ITEM-UNJOINED !
   g RELATION-BINDINGS @ {: cols:^ :}
   plan home HOME-FIRST {: first :}
   first NULLABLE:SOME? if plan NEW-SQL dup first +WITH else NULL-PTR then
   {: with:^ :}
   r RELATION-BINDINGS @ {: scope:^ :}
   \ A substituted variable is shared, bound on both sides.
   plan scope cols SHARING layer NULLABLE:SOME? if 2 max then {: sharing:n :}
   sharing 0= if
      reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
      al plan PLAN-AL ! was plan PLAN-TEXTS ! enclosing plan PLAN-REGION !
      a END-REGION exit
   then
   \ Cuts the group's own column list: nothing reads it after.
   plan scope cols KEEP-MET
   plan scope cols MINUS-GATES? it ITEM-READS @ 0<> and {: gating:bool :}
   \ Only a CASE writes the table more than once, so takes it apart; with
   \ no gate it is written straight into the NOT EXISTS.
   plan NEW-SQL {: from:^ :}
   gating 0= if
      from s" NOT EXISTS (" +SQL with NULL-PTR <> if from with +REL then
      from s" SELECT 1 FROM " +SQL
   then
   plan g RELATION-FROM @ g RELATION-WHERE @ NULLABLE:SOME cols from +MINUS-FROM
   {: occs:^ cond:^ :}
   plan WORK-AL 0 [type] outer-gate VEC:NEW {: recs:^ :}
   plan it plan WORK-AL scope COPY-SCOPE occs cond recs MINUS-MEETS {: rest:n :}
   \ Where every shared variable is gated, no row that binds none can share.
   sharing 1 = rest 0= and {: sole:bool :}
   sole 0= sharing 1 = and if plan scope occs cond +BOUND-BOTH then
   plan cond recs MET-GATES {: ats:^ gs:^ :} plan gs GATE-LEADERS {: ls:^ :}
   0 gs VEC:COUNT 0 ?do ls i VEC:AT @ i = if 1+ then loop {: k:n :}
   it ITEM-READS @ k sole if 1- then * {: more:n :}
   gating if plan NEW-SQL else from then {: v:^ :}
   k 0<> gating and plan cond HOLDS-FALSE? 0= and
   plan PLAN-READS @ more + MOST <= and if
      plan more COUNT-READS
      v s" NOT " +SQL
      \ A one-WHEN CASE whose ELSE is false is its THEN, a whole conjunct.
      k 1 = sole and if plan v from with cond ats gs ls 0 true +MINUS-PIECE
      else
         \ PostgreSQL plans a piece under CASE twice, and so all it holds.
         plan v gs ls [: dup gs VEC:COUNT = sole and
            if drop v s" false" +SQL
            else >r plan v from with cond ats gs ls r> it ITEM-UNJOINED @
               +MINUS-PIECE
            then
         ;] +GATE-CASE true plan PLAN-UNJOINED !
      then
   else
      sole if plan scope occs cond +BOUND-BOTH then
      gating if
         v s" NOT EXISTS (" +SQL with NULL-PTR <> if v with +REL then
         v s" SELECT 1 FROM " +SQL v from +REL
      then
      \ OFFSET 0 keeps it a probe per row: pulled up, PostgreSQL plans the anti
      \ join from estimates, and corpus M-4 reads 76 million rows, not 41,991.
      plan v cond +WHERE v s"  OFFSET 0)" +SQL
   then
   v +SUBPLAN
   al plan PLAN-AL ! was plan PLAN-TEXTS ! enclosing plan PLAN-REGION !
   \ r's WHERE grows only once a, nested in its region, ends.
   a END-REGION
   \ Its text names aliases made for it alone.
   plan r RELATION-WHERE @ v +NAMED ;

\ Whether the query is a SELECT with LIMIT or OFFSET that neither groups
\ nor is DISTINCT.
: PLAIN-SLICE? ( ^plan n -- bool )
   {: plan query:n :}
   plan TREE {: state :}
   state query NODE-K N-SELECT <> if false exit then
   plan query GROUPS? if false exit then
   state query NODE-FLAGS@ F-DISTINCT and 0<> if false exit then
   state query SLICED? ;

\ The item's columns, each bound always, then r's bindings, in the work
\ arena.
: HELD-BINDINGS ( ^plan ^item ^relation -- ^VEC:vector<binding> )
   {: plan it:^ r:^ :}
   it ITEM-COLUMNS @ {: cols :} r RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-AL {: al:^ :}
   al cols LEN bs VEC:COUNT + BINDINGS-IN {: held:^ :}
   cols MATCH nullable
      none OF ENDOF
      some OF {: cs:^ :}
         cs VEC:COUNT 0 ?do
            cs i VEC:AT held COPY-BINDING true held LAST BINDING-ALWAYS!
         loop
      ENDOF
   ;MATCH
   bs VEC:COUNT 0 ?do bs i VEC:AT held COPY-BINDING loop held ;

\ Whether the OPTIONAL's FILTERs may wait for the items after it: none is
\ volatile, and each reads only its columns and those r binds always.
: FILTERS-HELD? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it ITEM-FILTERS @ {: fs :}
   fs LEN 0= if true exit then
   plan TREE fs ANY-VOLATILE? if false exit then
   plan it r HELD-BINDINGS {: h:^ :}
   fs MATCH nullable none OF true exit ENDOF some OF ENDOF ;MATCH {: es:^ :}
   es VEC:COUNT 0 ?do
      plan h NULL-PTR plan TREE es i VEC:AT @ NODE-A@ ALL-BOUND? 0=
      if false unloop exit then
   loop true ;

\ Whether no variable of item it that r does not bind always is read
\ after it but as a projected name.
: ADDED-UNREAD? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   plan NEW-MARKS
   plan ls 0 VEC:AT +QUERY-READS plan ls 1 VEC:AT it +FOLD-READS
   it ITEM-COLUMNS @ MATCH nullable none OF true exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :} r RELATION-BINDINGS @ {: bs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      plan bs var BINDS-ALWAYS? 0= plan var LIVE? and
      if false unloop exit then
   loop true ;

\ Whether the OPTIONAL, item it of the statement's WHERE, joins after a
\ PLAIN-SLICE?.
: AFTER-SLICE? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 2 <> it ITEM-SUBJECT @ 0= or if false exit then
   plan ls 0 VEC:AT LEVEL-NODE @ PLAIN-SLICE? 0= if false exit then
   plan r it ITEM-SUBJECT @ BOUND? 0= if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it r FILTERS-HELD? if plan it r ADDED-UNREAD? else false then
   work mark ARENA:CUT ;

\ Whether x, an unfolded OPTIONAL of triple t, would read from the row a
\ variable r does not bind.
: READS-ROW? ( ^plan ^item ^item ^subject-row ^relation -- bool )
   {: plan x:^ t:^ row:^ r:^ :}
   plan TREE row SUBJECT-ROW-NODE @ x ITEM-SUBJECT @ SAME-NODE?
   0= if false exit then
   plan x t r OBJECT-BOUND? if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan t UNFOLDED-READER MATCH nullable
      none OF false ENDOF
      some OF {: rd:^ :}
         row plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ ROW-SOURCE?
      ENDOF
   ;MATCH work mark ARENA:CUT ;

\ Whether the item is an OPTIONAL whose join keeps the rows before it: one
\ joined by branch reads them in a CTE.
: KEEPS-ROWS? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-OPTIONAL KIND-EQ 0= if false exit then
   plan it TESTS-PAIRS? if false exit then
   it ITEM-BRANCHES @ MATCH nullable
      none OF true ENDOF
      some OF plan swap BRANCH-COUNT 2 < ENDOF
   ;MATCH ;

\ Where the run of KEEPS-ROWS? items from item at ends.
: OPTIONALS-END ( ^plan ^VEC:vector<item> n -- n )
   {: plan items:^ at:n :}
   items VEC:COUNT at ?do
      plan items i VEC:AT KEEPS-ROWS? 0= if i unloop exit then
   loop items VEC:COUNT ;

\ The row the unfolded OPTIONAL of triple t reads, under no alias, in the
\ work arena; none where it reads no record.
: UNFOLDED-ROW ( ^plan ^item -- nullable<subject-row> )
   {: plan t:^ :}
   plan WORK-AL [type] subject-row ALLOC:NEW {: row:^ :}
   plan t UNFOLDED-READER MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: rd:^ :} plan rd s" " row ROW! row NULLABLE:SOME ENDOF
   ;MATCH ;

\ The OPTIONAL at, and where it is unfolded those after it that share with
\ it a row r does not keep, in the work arena.
: SHARERS ( ^plan ^VEC:vector<item> n ^relation -- ^VEC:vector<^item> )
   {: plan items:^ at:n r:^ :}
   items at VEC:AT {: it:^ :}
   plan WORK-AL 0 [type] ^item VEC:NEW {: ss:^ :}
   it ss VEC:PUSH !
   it UNFOLDED-TRIPLE MATCH nullable
      none OF ss exit ENDOF
      some OF ENDOF
   ;MATCH {: t:^ :}
   plan it t r OBJECT-BOUND? if ss exit then
   it ITEM-SUBJECT @ {: s:n :}
   plan r s BOUND? plan plan s VAR SUBSTITUTED? or 0= if ss exit then
   plan t UNFOLDED-ROW MATCH nullable none OF ss exit ENDOF some OF ENDOF
   ;MATCH {: row:^ :}
   plan NEW-MARKS plan it ITEM-COLUMNS @ +COLUMN-READS
   plan items at OPTIONALS-END at 1+ ?do
      items i VEC:AT {: x:^ :}
      x UNFOLDED-TRIPLE MATCH nullable
         none OF ENDOF
         some OF {: xt:^ :}
            plan x xt row r READS-ROW? if
               plan plan xt UNFOLDED-OBJECT LIVE? 0= if x ss VEC:PUSH ! then
            then
         ENDOF
      ;MATCH
      plan x ITEM-COLUMNS @ +COLUMN-READS
   loop ss ;

: ALL-AFTER-SLICE? ( ^plan ^VEC:vector<^item> ^relation -- bool )
   {: plan ss:^ r:^ :}
   ss VEC:COUNT 0 ?do
      plan ss i VEC:AT @ r AFTER-SLICE? 0= if false unloop exit then
   loop true ;

\ A column's shape index: ROW-HEADS admits only unique column subjects.
: SUBJECT-SHAPE ( ^plan n -- n ) SOURCE@ SOURCE-S @ SLOT-KIND drop ;

: SUBJECT< ( ^plan n n -- bool )
   {: plan x:n y:n :} plan x SUBJECT-SHAPE plan y SUBJECT-SHAPE < ;

\ One live record of each description source of the item, sorted by
\ SUBJECT<, in the work arena; NULL-PTR when they cannot read one row each.
: ROW-HEADS ( ^plan ^item -- ^VEC:vector<n> )
   {: plan it:^ :}
   plan it LIVE-RECORDS {: recs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: hs:^ :}
   hs plan it ORIGIN-COUNT VEC:RESERVE-N
   0 begin dup recs VEC:COUNT < while
      {: k:n :}
      plan recs k RUN-STOP {: stop:n :}
      plan recs k VEC:AT @ SOURCE@ SOURCE-S @ {: first:^ :}
      stop k ?do
         plan recs i VEC:AT @ SOURCE@ SOURCE-S @ {: s:^ :}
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
      y SOURCE-S @ r SOURCE-S @ SAME-SLOT? and 0= if false exit then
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
   it ITEM-KIND @ KIND-UNION KIND-EQ 0= if NULL-PTR exit then
   it 0 PART-CLASS PART-VAR <> if NULL-PTR exit then
   plan it ROWS-UNION? 0= if NULL-PTR exit then
   plan it ROW-HEADS ;

\ Whether rows unions a and b, with heads ha and hb, read one row per F for
\ one subject: any subject shapes one or within the other have one F and slot.
: SAME-ROW? ( ^plan ^item ^item ^VEC:vector<n> ^VEC:vector<n> -- bool )
   {: plan a:^ b:^ ha:^ hb:^ :}
   plan TREE a 0 ITEM-PART b 0 ITEM-PART SAME-NODE? 0= if false exit then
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
   a begin dup ITEM-JOINED @ MATCH nullable
      none OF false ENDOF
      some OF nip true ENDOF
   ;MATCH while repeat
   b NULLABLE:SOME swap ITEM-JOINED ! true b ITEM-FOLDED ! ;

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
   it ITEM-JOINED @ NULLABLE:SOME? 0= it ITEM-FOLDED @ or if exit then
   0 it NULLABLE:SOME begin dup MATCH nullable
      none OF false ENDOF
      some OF nip {: x:^ :}
         x ITEM-COLUMNS @ LEN + x ITEM-JOINED @ true
      ENDOF
   ;MATCH while repeat drop {: k:n :}
   plan k NEW-BINDINGS {: cols:^ :}
   it NULLABLE:SOME begin dup MATCH nullable
      none OF false ENDOF
      some OF nip {: x:^ :}
         x ITEM-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF {: xc:^ :}
               xc VEC:COUNT 0 ?do xc i VEC:AT cols COPY-BINDING loop
            ENDOF
         ;MATCH x ITEM-JOINED @ true
      ENDOF
   ;MATCH while repeat drop
   cols NULLABLE:SOME it ITEM-COLUMNS ! ;

\ Folds each later rows union of items from..to into the first SAME-ROW?
\ holds with: that one's branches read the two from one row of each F.
: JOIN-ROWS ( ^plan ^VEC:vector<item> n n -- )
   {: plan items:^ from:n to:n :}
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan WORK-AL to from - [type] ^VEC:vector<n> VEC:NEW-N {: hs:^ :}
   to from ?do plan items i VEC:AT FOLD-HEADS hs i from - VEC:AT ! loop
   to from ?do
      plan items hs from i ROW-TARGET {: a:^ :}
      a NULL-PTR <> if a items i VEC:AT JOIN-ROW then
   loop
   work mark ARENA:CUT
   to from ?do plan items i VEC:AT JOIN-COLUMNS loop ;

\ Joins the union item into r by arms over its branches b, none for a source
\ union; the arms read no union table, so the item keeps no branches.
: ARMS-STEP ( ^plan ^item nullable<branches> ^VEC:vector<binding> ^relation
      last-union -- last-union )
   {: plan it:^ b:nullable<branches> cols:^ r:^ last:last-union :}
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR NEW-TRANSIENT {: ts:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-OWNER @ {: owner:n :}
   b MATCH nullable
      none OF plan it ts NULL-PTR BRANCHES -1 ENDOF
      some OF {: g:^ :}
         g BRANCHES-SCREEN @ dup 0< if drop owner then plan PLAN-OWNER !
         plan g ts LEAVES g BRANCHES-SCREEN @
      ENDOF
   ;MATCH {: bs:^ screen:n :}  owner plan PLAN-OWNER !
   plan it cols bs r last screen ts rg DISTRIBUTE
   work mark ARENA:CUT
   NULLABLE:NONE it ITEM-BRANCHES ! ;

\ Gives the source union item's branches each VALUES its group joins as a
\ table and each that +JOINED-VALUES finds not apart.
: +BESIDE ( ^plan ^item -- )
   {: plan it:^ :}
   it ITEM-COLLECTED @ MATCH nullable
      none OF plan AL 0 [type] n VEC:NEW ENDOF
      some OF plan AL swap [type] n COPY-VEC ENDOF
   ;MATCH {: es:^ :}
   plan TOP-LEVEL LEVEL-ITEMS @ MATCH nullable
      none OF ENDOF
      some OF {: items:^ :}
         items VEC:COUNT 0 ?do
            items i VEC:AT {: x:^ :}
            x ITEM-KIND @ KIND-VALUES KIND-EQ if
               x ITEM-NODE @ es VEC:PUSH !
            then
         loop
      ENDOF
   ;MATCH plan es false +JOINED-VALUES es NULLABLE:SOME it ITEM-COLLECTED ! ;

\ A fence's relation and its own region, in which the relation and this
\ record live.
STRUCTURE open-fence DERIVE addr FIELD rel ^relation FIELD region ^region
;STRUCTURE

\ The fence past WIDEST-WINDOW a level's inner items join, none while none
\ is open; the lateral group it opens in, none while none is; and the
\ fold's last item, none before one.
STRUCTURE fence DERIVE addr
   FIELD open nullable<open-fence> FIELD group nullable<open-fence>
   FIELD last nullable<item>
;STRUCTURE

\ In the work arena, below the marks the fold's steps cut back to.
: NEW-FENCE ( ^plan -- ^fence )
   WORK-AL [type] fence ALLOC:NEW {: f:^ :}
   NULLABLE:NONE f FENCE-OPEN !  NULLABLE:NONE f FENCE-GROUP !
   NULLABLE:NONE f FENCE-LAST ! f ;

\ The record of a fence that keeps the rows from had on, its list after own
\ columns: its aliases from the lowest of theirs on, its columns none yet.
: NEW-KEPT-FENCE ( ^plan ^VEC:vector<subject-row> n n -- ^kept-fence )
   {: plan rows:^ had:n own:n :}
   rows had VEC:AT SUBJECT-ROW-ALIAS @ ALIAS-NUMBER
   rows VEC:COUNT had ?do
      rows i VEC:AT SUBJECT-ROW-ALIAS @ ALIAS-NUMBER min
   loop {: low:n :}
   plan PLAN-STATEMENT @ {: ts:^ :}
   ts TEXTS-AL @ {: al:^ :}
   al [type] rows-read ALLOC:NEW {: rd:^ :}
   NULLABLE:NONE rd ROWS-READ-NEXT !  -1 rd ROWS-READ-NUMBER !
   NULLABLE:NONE rd ROWS-READ-FIRST !  NULLABLE:NONE rd ROWS-READ-LAST !
   ts NEW-REL rd ROWS-READ-LIST !
   al [type] kept-fence ALLOC:NEW {: kf:^ :}
   low kf KEPT-FENCE-LOW !  own kf KEPT-FENCE-OWN !  rd kf KEPT-FENCE-READS !
   NULLABLE:NONE kf KEPT-FENCE-HEADS !  kf ;

\ r keeps each of a fence's rows past the rows r kept; answers the fence's
\ record of its aliases from the lowest kept on, its list after own columns,
\ none where it keeps none. The `lookup` joins on those rows are out of r's
\ scope: r joins its own. Their pairs, made in AL, outlive the fence's region.
: KEEP-FENCE-ROWS ( ^plan nullable<VEC:vector<subject-row>> ^relation n
      -- nullable<kept-fence> )
   {: plan from r:^ own:n :}
   from MATCH nullable none OF NULLABLE:NONE exit ENDOF some OF ENDOF
   ;MATCH {: rows:^ :}
   \ r keeps no row while a fence is open: an item that joins it brings no
   \ table.
   r RELATION-ROWS @ MATCH nullable
      none OF 0 ENDOF
      some OF VEC:COUNT ENDOF
   ;MATCH {: had:n :}
   rows VEC:COUNT had = if NULLABLE:NONE exit then
   plan r ROWS {: kept:^ :}
   rows VEC:COUNT had ?do
      rows i VEC:AT {: x:^ :} kept VEC:PUSH {: y:^ :}
      x SUBJECT-ROW-NODE @ y SUBJECT-ROW-NODE !
      x SUBJECT-ROW-NUMBER @ y SUBJECT-ROW-NUMBER !
      x SUBJECT-ROW-FROM @ y SUBJECT-ROW-FROM !
      x SUBJECT-ROW-SLOT @ y SUBJECT-ROW-SLOT !
      x SUBJECT-ROW-ALIAS @ y SUBJECT-ROW-ALIAS !
      x SUBJECT-ROW-MAYBE @ y SUBJECT-ROW-MAYBE !
      x SUBJECT-ROW-KEYED @ y SUBJECT-ROW-KEYED !
      NULLABLE:NONE y SUBJECT-ROW-KEYS !
      x SUBJECT-ROW-PAIRS @ y SUBJECT-ROW-PAIRS !
      x SUBJECT-ROW-OUTER @ y SUBJECT-ROW-OUTER !
   loop
   plan rows had own NEW-KEPT-FENCE NULLABLE:SOME ;

\ t, a fence's SELECT, lists after its own columns those the kept fence's
\ readers read past it.
: +KEPT-LIST ( ^rel nullable<kept-fence> -- )
   {: t:^ kept :}
   kept MATCH nullable
      none OF ENDOF
      some OF KEPT-FENCE-READS @ ROWS-READ-LIST @ NULLABLE:SOME t swap END-OPEN
      ENDOF
   ;MATCH ;

\ The kept fence, closed under the alias, becomes the plan's newest.
: +KEPT-FENCE ( ^plan nullable<kept-fence> str -- )
   {: plan kept alias:str :}
   kept MATCH nullable
      none OF ENDOF
      some OF {: kf:^ :}
         alias kf KEPT-FENCE-ALIAS !
         alias ALIAS-NUMBER 1- kf KEPT-FENCE-NUMBER !
         plan PLAN-FENCES @ kf KEPT-FENCE-NEXT !  kept plan PLAN-FENCES !
      ENDOF
   ;MATCH ;

\ Whether r's WHERE holds an outer gate's test, which an EXISTS split's
\ pieces rewrite in place.
: GATE-TESTED? ( ^plan ^relation -- bool )
   {: plan r:^ :}
   plan PLAN-OUTER-GATES @ MATCH nullable
      none OF false exit ENDOF some OF ENDOF
   ;MATCH {: recs:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r RELATION-WHERE @ recs MET-GATES nip VEC:COUNT 0<>
   work mark ARENA:CUT ;

\ Marks the `lookup` joins on the rows held by the head they are joined in.
: HOLD-JOINS ( nullable<VEC:vector<subject-row>> -- )
   MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: rows:^ :}
   rows VEC:COUNT 0 ?do
      rows i VEC:AT SUBJECT-ROW-KEYS @ MATCH nullable
         none OF ENDOF
         some OF {: keys:^ :}
            keys VEC:COUNT 0 ?do true keys i VEC:AT KEY-JOIN-HELD ! loop
         ENDOF
      ;MATCH
   loop ;

\ Whether a head's SELECT writes b's column as b reads it: no spread, no
\ term.
: AS-READ? ( ^binding -- bool )
   {: b:^ :}
   b BINDING-SPREAD @ NULLABLE:SOME? 0= b BINDING-SHAPE @ 0< 0= and ;

\ The place from 1 in cols of the first binding AS-READ? that writes sql's
\ text, else 0.
: PASS-PLACE ( ^plan ^VEC:vector<binding> ^rel -- n )
   {: plan cols:^ sql:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      b AS-READ? if
         plan PLAN-CURSORS @ b BINDING-SQL @ sql REL=
         if i 1+ unloop exit then
      then
   loop 0 ;

\ Unsets the need e of clause c where cols pass up its column, and its
\ `present` column where it has one, pushing to out their PASS-PLACE
\ places, 0 for no `present` column.
: LIFT-NEED ( ^plan ^clause ^VEC:vector<binding> ^VEC:vector<n> ^col -- )
   {: plan c:^ cols:^ out:^ e:^ :}
   e COL-PRESENT @ {: p:^ :}
   plan cols e COL-SQL @ PASS-PLACE {: k:n :}
   p NULL-PTR = if 0 else plan cols p PASS-PLACE then {: q:n :}
   k 0= q 0= p NULL-PTR <> and or if exit then
   false e COL-NEED !  -1 c CLAUSE-NEEDS +!
   k out VEC:PUSH !  q out VEC:PUSH ! ;

\ LIFT-NEED of each need clause c writes.
: LIFT-NEEDS ( ^plan ^clause ^VEC:vector<binding> ^VEC:vector<n> -- )
   {: plan c:^ cols:^ out:^ :}
   c CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: e:^ :}
      e WRITES-NEED? if plan c cols out e LIFT-NEED then
   loop ;

\ Needs in clause c each column of cols at the places LIFT-NEEDS pushed.
: +LIFTED ( ^plan ^clause ^VEC:vector<binding> ^VEC:vector<n> -- )
   {: plan c:^ cols:^ ps:^ :}
   ps VEC:COUNT 0 ?do
      cols ps i VEC:AT @ 1- VEC:AT BINDING-SQL @ {: sql:^ :}
      ps i 1+ VEC:AT @ {: q:n :}
      q 0= if NULL-PTR else cols q 1- VEC:AT BINDING-SQL @ then {: pres:^ :}
      plan c sql plan sql REL-HASH pres +NEED
   2 +loop ;

\ Records in kept, where some, the columns cols' head selects as they read.
: +HEAD-COLUMNS ( ^plan nullable<kept-fence> ^VEC:vector<binding> -- )
   {: plan kept cols:^ :}
   kept MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: kf:^ :}
   plan PLAN-STATEMENT @ TEXTS-AL @ {: al:^ :}
   al 0 [type] head-column VEC:NEW {: hs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      b AS-READ? cols i REPEATS? 0= and if
         hs VEC:PUSH {: h:^ :}
         al VEC:NEW-BYTES {: v:^ :}  b BINDING-SQL @ {: sql:^ :}
         v sql SQL-LEN VEC:RESERVE-N v sql WRITE-REL v VEC:BYTES
         h HEAD-COLUMN-SQL !
         al b BINDING-VAR @ VAR-NAME h HEAD-COLUMN-NAME !
      then
   loop hs NULLABLE:SOME kf KEPT-FENCE-HEADS ! ;

\ The text of the column sql, `at.col`, in the work arena, as at and col,
\ and whether it has that form.
: COL-PARTS ( ^plan ^rel -- str str bool )
   {: plan sql:^ :}
   plan WORK-AL 0 [type] u8 VEC:NEW {: v:^ :}  v sql WRITE-REL
   v VEC:BYTES [char] . STR:CUT ;

\ Whether a read past a closing head of a column of one of rows, live where
\ a later item reads its subject, writes the column sql as a column of the
\ head.
: HEAD-READ? ( ^plan ^VEC:vector<subject-row> ^VEC:vector<bool> ^rel -- bool )
   {: plan rows:^ live:^ sql:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan sql COL-PARTS {: at:str col:str dot:bool :}
   false dot if
      rows VEC:COUNT 0 ?do
         live i VEC:AT @ if plan rows i VEC:AT at ROW-READ-AT? or then
      loop
   then work mark ARENA:CUT ;

\ r drops the bindings unread once item it has folded; answers, for each of
\ r's rows, whether an item from it on reads the row's subject.
: DROP-ROWS-READ ( ^plan ^item ^relation -- ^VEC:vector<bool> )
   {: plan it:^ r:^ :}
   r RELATION-ROWS @ {: rows :}
   rows MATCH nullable none OF 0 ENDOF some OF VEC:COUNT ENDOF ;MATCH {: k:n :}
   plan WORK-AL k [type] bool VEC:NEW-N {: live:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it NEEDED plan it +ITEM-READS
   rows MATCH nullable
      none OF ENDOF
      some OF {: kept:^ :}
         k 0 ?do
            plan kept i VEC:AT SUBJECT-ROW-NODE @ FOUND-VAR {: var:n :}
            var -1 > if plan var READ-LATER? else false then live i VEC:AT !
         loop
      ENDOF
   ;MATCH
   plan r DROP-DEAD work mark ARENA:CUT live ;

\ Unsets each need clause c writes where HEAD-READ? holds of its column and
\ of its `present` column where it has one, pushing it to out.
: MOVE-NEEDS ( ^plan ^clause nullable<VEC:vector<subject-row>>
      ^VEC:vector<bool> ^VEC:vector<^col> -- )
   {: plan c:^ rows live:^ out:^ :}
   rows MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: kept:^ :}
   c CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: e:^ :} e COL-PRESENT @ {: p:^ :}
      e WRITES-NEED? if
         plan kept live e COL-SQL @ HEAD-READ?
         p NULL-PTR = if true else plan kept live p HEAD-READ? then and if
            false e COL-NEED !  -1 c CLAUSE-NEEDS +!  e out VEC:PUSH !
         then
      then
   loop ;

\ Closed head g's column, under the alias, that holds the column sql: a new
\ text.
: HEAD-COL ( ^plan ^kept-fence str ^rel -- ^rel )
   {: plan g:^ alias:str sql:^ :}
   plan sql COL-PARTS drop {: at:str col:str :}
   plan g at col 0 FENCE-PLACE {: c:str n:n :}
   plan NEW-SQL {: v:^ :} v alias c n +AT-COL v ;

\ Needs in clause c, through closed head kept under the alias, each column
\ MOVE-NEEDS pushed to moved, by its `present` column where it has one.
: +MOVED ( ^plan ^clause nullable<kept-fence> str ^VEC:vector<^col> -- )
   {: plan c:^ kept alias:str moved:^ :}
   kept MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: g:^ :}
   moved VEC:COUNT 0 ?do
      moved i VEC:AT @ {: e:^ :} e COL-PRESENT @ {: p:^ :}
      plan g alias e COL-SQL @ HEAD-COL {: sql:^ :}
      p NULL-PTR = if NULL-PTR else plan g alias p HEAD-COL then {: pres:^ :}
      plan c sql plan sql REL-HASH pres +NEED
   loop ;

\ The record of a closing head that keeps rows, its list after own columns;
\ none where it keeps none.
: HEAD-KEPT ( ^plan nullable<VEC:vector<subject-row>> n
      -- nullable<kept-fence> )
   {: plan rows own:n :}
   rows MATCH nullable none OF NULLABLE:NONE exit ENDOF some OF ENDOF
   ;MATCH {: v:^ :}
   v VEC:COUNT 0= if NULLABLE:NONE exit then
   plan v 0 own NEW-KEPT-FENCE NULLABLE:SOME ;

\ r's FROM so far becomes the head `(SELECT …) AS tK` of the columns read
\ from item it on; r keeps its rows, subjects and count of tables.
: CLOSE-HEAD ( ^plan ^item ^relation -- )
   {: plan it:^ r:^ :}
   r RELATION-FROM @ EMPTY? if true r RELATION-CLOSED! exit then
   plan r GATE-TESTED? if true r RELATION-CLOSED! exit then
   plan it r DROP-ROWS-READ {: live:^ :}
   r RELATION-ROWS @ {: rows :}
   r RELATION-SUBJECTS @ {: subjects :}  r RELATION-TABLES @ {: tables:n :}
   r RELATION-BINDINGS @ {: cols:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: lift:^ :}
   plan r RELATION-WHERE @ cols lift LIFT-NEEDS
   plan WORK-AL 0 [type] ^col VEC:NEW {: moved:^ :}
   plan r RELATION-WHERE @ rows live moved MOVE-NEEDS
   plan NEW-SQL {: t:^ :}
   t s" (" +TEXT plan t r +SELECT-ONCE {: own:n :}
   plan rows own HEAD-KEPT {: kept :}
   t kept +KEPT-LIST  plan t r +FROM-WHERE t s" )" +TEXT
   plan NAMING-ALIAS {: alias:str :}
   plan NEW-SQL {: from:^ :} t from alias +AS-OF
   plan kept cols +HEAD-COLUMNS  plan alias cols RELABEL-ONCE
   from plan NEW-CLAUSE cols r INIT-RELATION
   plan r RELATION-WHERE @ cols lift +LIFTED
   plan r RELATION-WHERE @ kept alias moved +MOVED
   rows dup HOLD-JOINS r RELATION-ROWS !  subjects r RELATION-SUBJECTS !
   tables r RELATION-TABLES !  true r RELATION-CLOSED!
   plan kept alias +KEPT-FENCE ;

\ Closes r's head where more, the tables the item opening a fence counts,
\ takes r past WIDEST-WINDOW.
: CLOSE-FULL-HEAD ( ^plan ^item ^relation n -- )
   {: plan it:^ r:^ more:n :}
   r RELATION-CLOSED? 0= r RELATION-TABLES @ more + WIDEST-WINDOW > and if
      plan it r CLOSE-HEAD
   then ;

\ An empty fence of r, binding nothing, holding copies of r's kept rows and
\ their `lookup` joins, in a region of its own: its items take from AL,
\ whose stack would end with the fence what they took.
: NEW-OPEN ( ^plan ^item ^relation n -- ^open-fence )
   {: plan it:^ r:^ more:n :}
   plan it r more CLOSE-FULL-HEAD
   plan OWN-REGION {: rg:^ :}
   rg REGION-ALLOCATOR {: al:^ :}
   al r RELATION-FROM @ REL-TEXTS @ NEW-REL plan al CLAUSE-IN
   al 0 BINDINGS-IN RELATION-IN {: g:^ :}
   r RELATION-ROWS @ MATCH nullable
      none OF ENDOF
      some OF
         al swap [type] subject-row COPY-VEC {: rows:^ :}
         rows VEC:COUNT 0 ?do
            rows i VEC:AT {: row:^ :}
            row SUBJECT-ROW-KEYS @ MATCH nullable
               none OF ENDOF
               some OF
                  al swap [type] key-join COPY-VEC NULLABLE:SOME
                  row SUBJECT-ROW-KEYS !
               ENDOF
            ;MATCH
         loop rows NULLABLE:SOME g RELATION-ROWS !
      ENDOF
   ;MATCH
   al [type] open-fence ALLOC:NEW {: o:^ :}
   g o OPEN-FENCE-REL !  rg o OPEN-FENCE-REGION ! o ;

\ NEW-OPEN's fence, f's open one.
: OPEN-FENCE ( ^plan ^item ^fence ^relation n -- ^relation )
   {: plan it:^ f:^ r:^ more:n :}
   plan it r more NEW-OPEN {: o:^ :}
   o NULLABLE:SOME f FENCE-OPEN !  o OPEN-FENCE-REL @ ;

\ Unsets each need g's WHERE writes that r's WHERE tests: r's WHERE filters
\ each row of r's FROM, which joins g, so the test is written once, in r's.
: SHARED-NEEDS ( ^plan ^relation ^relation -- )
   {: plan g:^ r:^ :}
   g RELATION-WHERE @ {: c:^ :}  r RELATION-WHERE @ {: w:^ :}
   c CLAUSE-COLS @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: e:^ :}
      e WRITES-NEED? if
         plan w e COL-SQL @ e COL-DIGEST @ NEEDS? if
            false e COL-NEED !  -1 c CLAUSE-NEEDS +!
         then
      then
   loop ;

\ Whether bindings bs hold variable number var as a SubPlan's column.
: SUBPLAN-VAR? ( ^VEC:vector<binding> n -- bool )
   {: bs:^ var:n :} bs var FIND-VAR {: k:n :}
   k 0< if false exit then bs k VEC:AT BINDING-SQL @ SUBPLAN? ;

\ g is the closing fence, r the relation it joins.
: +FENCE-FILTERS ( ^plan ^relation ^relation -- )
   {: plan g:^ r:^ :}
   plan GROUP-FILTERS MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   fs VEC:COUNT 0= if exit then
   plan TREE {: state :}
   g RELATION-BINDINGS @ {: gs:^ :}  r RELATION-BINDINGS @ {: rs:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL fs VEC:COUNT [type] bool VEC:NEW-N {: own:^ :}
   fs VEC:COUNT 0 ?do
      state fs i VEC:AT @ NODE-A@ {: e:n :}
      state e VOLATILE? 0= if false state e [: EXISTS-LEAF ;] WALK 0=
      else false then
      if plan gs NULL-PTR e ALL-BOUND? else false then
      if plan e [: rs swap FIND-VAR -1 > ;] READS-ANY? 0= else false then
      if plan e [: gs swap SUBPLAN-VAR? ;] READS-ANY? 0= else false then
      if plan e [: drop true ;] READS-ANY? else false then
      own i VEC:AT !
   loop
   plan g fs own +FLAGGED-FILTERS  work mark ARENA:CUT ;

\ r joins o's fence g, ending its region, as a LATERAL, OFFSET 0, of g's
\ columns r binds otherwise, or lacks and reads later, then its kept rows';
\ last is the fold's last item. g and the items folded into it end here, so
\ the bindings r gains own what they borrowed from them and become their
\ columns in place. g's own FILTERs are written in it first, so no read
\ of theirs is counted after it.
: JOIN-OPEN ( ^plan ^open-fence nullable<item> ^relation -- )
   {: plan o:^ last r:^ :}
   o OPEN-FENCE-REL @ {: g:^ :} o OPEN-FENCE-REGION @ {: rg:^ :}
   plan g r +FENCE-FILTERS
   r RELATION-BINDINGS @ {: scope:^ :} scope VEC:COUNT {: base:n :}
   g RELATION-BINDINGS @ {: bs:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] ^binding VEC:NEW {: miss:^ :}
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :}
      scope b BINDING-VAR @ FIND-VAR 0< if b miss VEC:PUSH ! then
   loop
   \ g binds only after an item folds: the type's none arm is never met.
   miss VEC:COUNT 0 > if
      last MATCH nullable
         none OF plan NEW-MARKS ENDOF some OF plan swap NEEDED ENDOF
      ;MATCH
   then
   miss VEC:COUNT 0 ?do
      miss i VEC:AT @ {: b:^ :} b BINDING-VAR @ {: var:n :}
      \ A list may bind a variable twice: r takes the first.
      scope var FIND-VAR 0< if
         plan var READ-LATER? if b scope COPY-BINDING then
      then
   loop
   plan WORK-AL 0 [type] ^binding VEC:NEW {: own:^ :}
   scope VEC:COUNT base ?do scope i VEC:AT own VEC:PUSH ! loop
   bs VEC:COUNT 0 ?do
      bs i VEC:AT {: b:^ :} scope b BINDING-VAR @ FIND-VAR {: k:n :}
      k -1 > k base < and if
         scope k VEC:AT {: s:^ :}
         b BINDING-SQL @ s BINDING-SQL @ <>
         b BINDING-ALWAYS? s BINDING-ALWAYS? xor or if
            s b TAKE b BINDING-ALWAYS? s BINDING-ALWAYS! s own VEC:PUSH !
         then
      then
   loop
   plan own LATERAL-SELECT {: t:^ width:n :}
   plan g RELATION-ROWS @ r width KEEP-FENCE-ROWS {: kept :}
   t kept +KEPT-LIST  plan g r SHARED-NEEDS
   plan t g +FROM-WHERE t s"  OFFSET 0)" +SQL
   plan NAMING-ALIAS {: alias:str :}
   plan kept alias +KEPT-FENCE
   plan r own scope VEC:COUNT base - t alias +LATERAL-SELECT
   own VEC:COUNT 0 ?do true own i VEC:AT @ BINDING-FENCED! loop
   work mark ARENA:CUT rg END-REGION ;

\ f's open fence joins its group, or r where none is open.
: CLOSE-INNER ( ^plan ^fence ^relation -- )
   {: plan f:^ r:^ :}
   f FENCE-OPEN @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: o:^ :} NULLABLE:NONE f FENCE-OPEN !
   f FENCE-GROUP @ MATCH nullable
      none OF plan o f FENCE-LAST @ r JOIN-OPEN ENDOF
      some OF {: p:^ :} plan o f FENCE-LAST @ p OPEN-FENCE-REL @ JOIN-OPEN
      ENDOF
   ;MATCH ;

\ f's open fence joins its group, or r where none is open; then the group
\ joins r.
: CLOSE-FENCE ( ^plan ^fence ^relation -- )
   {: plan f:^ r:^ :}
   plan f r CLOSE-INNER
   f FENCE-GROUP @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: p:^ :} NULLABLE:NONE f FENCE-GROUP !
   plan p f FENCE-LAST @ r JOIN-OPEN ;

\ Fence g, given a copy of r's binding of each of the item's columns g lacks.
: FENCE-SHARE ( ^item ^relation ^relation -- ^relation )
   {: it:^ g:^ r:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF g exit ENDOF some OF ENDOF ;MATCH
   {: cols:^ :}
   r RELATION-BINDINGS @ {: rs:^ :}  g RELATION-BINDINGS @ {: gs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      gs var FIND-VAR 0< if
         rs var FIND-VAR {: k:n :}
         k 0< 0= if rs k VEC:AT gs COPY-BINDING then
      then
   loop g ;

\ The relation f's items join outside a fence: f's open group, given r's
\ bindings of item it's columns, else r.
: BASE-FOR ( ^item ^fence ^relation -- ^relation )
   {: it:^ f:^ r:^ :}
   f FENCE-GROUP @ MATCH nullable
      none OF r ENDOF
      some OF OPEN-FENCE-REL @ it swap r FENCE-SHARE ENDOF
   ;MATCH ;

\ Where f's next fence opens, item it counting more tables: in r while r's
\ FROM, its head closed, holds fewer than WIDEST-WINDOW
\ items, its joins and its first, else in f's group, a new one where none
\ is open or the open one holds WIDEST-WINDOW fences.
: GROUP-FOR ( ^plan ^item ^fence ^relation n -- ^relation )
   {: plan it:^ f:^ r:^ more:n :}
   f FENCE-GROUP @ MATCH nullable
      none OF ENDOF
      some OF OPEN-FENCE-REL @ RELATION-TABLES @ WIDEST-WINDOW < if
            it f r BASE-FOR exit
         then plan f r CLOSE-FENCE
      ENDOF
   ;MATCH
   plan it r more CLOSE-FULL-HEAD
   r RELATION-JOINS c@ 1+ WIDEST-WINDOW < if r exit then
   plan it r more NEW-OPEN {: o:^ :}  o NULLABLE:SOME f FENCE-GROUP !
   \ Its FROM starts empty: no fence closes its head.
   true o OPEN-FENCE-REL @ RELATION-CLOSED!  it f r BASE-FOR ;

\ Whether part k's read of slot sl's `lookup` turns on its variable being
\ read after item it: a constant's is its negation, a nullable slot's always.
: LIVE-ASKED? ( ^plan ^item n ^slot -- bool )
   {: plan it:^ k:n sl:^ :}
   plan TREE it k ITEM-PART VARIABLE? 0= if false exit then
   sl SLOT-KIND drop -1 > sl SLOT-NOTNULL? 0= and 0= ;

\ Whether item it's step in r or fence g, if any, reads part k's `lookup` of
\ sl: a variable read later, bound, met or in VALUES; a constant if negated.
: LOOKUP-READ? ( ^plan ^item n ^slot ^relation nullable<relation> -- bool )
   {: plan it:^ k:n sl:^ r:^ g:nullable<relation> :}
   it k ITEM-PART {: node:n :}
   plan TREE node VARIABLE? 0= if plan TREE node NEGATED? exit then
   plan it k sl LIVE-ASKED? 0= if true exit then
   plan node VAR {: var:n :}
   plan var READ-LATER? if true exit then
   r RELATION-BINDINGS @ var FIND-VAR -1 > if true exit then
   g MATCH nullable
      none OF ENDOF
      some OF RELATION-BINDINGS @ var FIND-VAR -1 > if true exit then ENDOF
   ;MATCH
   3 0 ?do
      i k <> plan TREE it i ITEM-PART VARIABLE? and if
         plan it i ITEM-PART VAR var = if true unloop exit then
      then
   loop
   plan PLAN-COLLECTED @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: es:^ :}
   es VEC:COUNT 0 ?do
      es i VEC:AT @ {: e:n :}
      plan TREE e NODE-K N-VALUES = if
         plan e node VARIABLE-SET NULL-PTR <> if true unloop exit then
      then
   loop false ;

\ The keys joined so far into the FROM item of r's row k, none for no
\ row, -1, or none joined yet.
: KEPT-KEYS ( ^relation n -- nullable<VEC:vector<key-join>> )
   {: r:^ k:n :}
   k 0< if NULLABLE:NONE exit then
   r RELATION-ROWS @ MATCH nullable
      none OF NULLABLE:NONE exit ENDOF some OF ENDOF
   ;MATCH k VEC:AT SUBJECT-ROW-KEYS @ ;

\ A part's one slot and that slot's `lookup` key.
STRUCTURE lookup-part DERIVE addr FIELD slot ^slot FIELD key ^key ;STRUCTURE

\ Part k's slot and key when the reader reads it from one slot with a
\ `lookup`, none else: a part of several slots reads it by a subquery.
: PART-LOOKUP ( ^plan ^reader n -- nullable<lookup-part> )
   {: plan rd:^ k:n :}
   plan rd k SLOTS-AT {: cols:^ :}
   cols VEC:COUNT 1 <> if NULLABLE:NONE exit then
   plan cols 0 VEC:AT @ k RECORD-SLOT {: sl:^ :}
   sl SLOT-KEY @ LOOKUP-OF MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: key:^ :}
         plan WORK-AL [type] lookup-part ALLOC:NEW {: lp:^ :}
         sl lp LOOKUP-PART-SLOT !  key lp LOOKUP-PART-KEY !  lp NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ The part's slot when the keys had have not joined its `lookup`, else none.
: UNJOINED-SLOT ( nullable<lookup-part> nullable<VEC:vector<key-join>>
      -- nullable<slot> )
   {: part:nullable<lookup-part> had:nullable<VEC:vector<key-join>> :}
   part MATCH nullable none OF NULLABLE:NONE exit ENDOF some OF ENDOF ;MATCH
   {: lp:^ :}
   had MATCH nullable
      none OF false ENDOF
      some OF lp LOOKUP-PART-KEY @ KEY-INDEX nip NULLABLE:SOME? ENDOF
   ;MATCH if NULLABLE:NONE else lp LOOKUP-PART-SLOT @ NULLABLE:SOME then ;

\ What ITEM-LOOKUPS reads of a triple item in any relation: its reader, its
\ predicate's and object's PART-LOOKUP, and NEEDED's marks once made.
STRUCTURE lookups DERIVE addr
   FIELD reader ^reader
   FIELD pred nullable<lookup-part> FIELD obj nullable<lookup-part>
   FIELD marks nullable<marks>
;STRUCTURE

\ Triple item it's lookups in the work arena, none but with live records.
: LOOKUPS-OF ( ^plan ^item -- nullable<lookups> )
   {: plan it:^ :}
   plan it LIVE-RECS MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: recs:^ :}
         plan it recs READER-OF {: rd:^ :}
         plan WORK-AL [type] lookups ALLOC:NEW {: ls:^ :}
         rd ls LOOKUPS-READER !
         plan rd 1 PART-LOOKUP ls LOOKUPS-PRED !
         plan rd 2 PART-LOOKUP ls LOOKUPS-OBJ !
         NULLABLE:NONE ls LOOKUPS-MARKS !  ls NULLABLE:SOME
      ENDOF
   ;MATCH ;

: LOOKUPS-ROW ( ^plan ^lookups ^relation -- n )
   {: plan ls:^ r:^ :}
   plan ls LOOKUPS-READER @ r false FIND-ROW ;

: LOOKUPS>READER ( nullable<lookups> -- nullable<reader> )
   MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF LOOKUPS-READER @ NULLABLE:SOME ENDOF
   ;MATCH ;

\ NEEDED of item it, its marks made at the first ask and made the
\ plan's again at a later one, as another item's may have replaced them.
: LOOKUPS-NEEDED ( ^plan ^item ^lookups -- )
   {: plan it:^ ls:^ :}
   ls LOOKUPS-MARKS @ MATCH nullable
      none OF
         plan it NEEDED  plan PLAN-MARKS @ NULLABLE:SOME ls LOOKUPS-MARKS !
      ENDOF
      some OF plan PLAN-MARKS ! ENDOF
   ;MATCH ;

\ The `lookup` joins item it's step writes in r or fence g: one per part
\ LOOKUP-READ? holds of that row k of g, else of r, lacks.
: ITEM-LOOKUPS ( ^plan ^item nullable<lookups> n ^relation
      nullable<relation> -- n )
   {: plan it:^ l:nullable<lookups> k:n r:^ g:nullable<relation> :}
   l MATCH nullable none OF 0 exit ENDOF some OF ENDOF ;MATCH {: ls:^ :}
   g MATCH nullable none OF r ENDOF some OF ENDOF ;MATCH k KEPT-KEYS
   {: had:nullable<VEC:vector<key-join>> :}
   ls LOOKUPS-PRED @ had UNJOINED-SLOT {: ps:nullable<slot> :}
   ls LOOKUPS-OBJ @ had UNJOINED-SLOT {: os:nullable<slot> :}
   ps MATCH nullable
      none OF false ENDOF some OF {: sl:^ :} plan it 1 sl LIVE-ASKED? ENDOF
   ;MATCH
   os MATCH nullable
      none OF false ENDOF some OF {: sl:^ :} plan it 2 sl LIVE-ASKED? ENDOF
   ;MATCH or if plan it ls LOOKUPS-NEEDED then
   0 ps MATCH nullable
      none OF ENDOF
      some OF {: sl:^ :} plan it 1 sl r g LOOKUP-READ? if 1+ then ENDOF
   ;MATCH
   os MATCH nullable
      none OF ENDOF
      some OF {: sl:^ :} plan it 2 sl r g LOOKUP-READ? if 1+ then ENDOF
   ;MATCH ;

\ A new fence item it opens in f where GROUP-FOR places it, more tables
\ counted against r and l's joins there; and the row of it l's reader reads.
: OPEN-FOR ( ^plan ^item ^fence ^relation nullable<lookups> n
      -- ^relation n )
   {: plan it:^ f:^ r:^ l:nullable<lookups> more:n :}
   plan it f r more GROUP-FOR {: p:^ :}
   it  plan it f p more OPEN-FENCE  p FENCE-SHARE {: n:^ :}
   l MATCH nullable
      none OF -1 ENDOF some OF {: ls:^ :} plan ls n LOOKUPS-ROW ENDOF
   ;MATCH {: k:n :}
   plan it l k p n NULLABLE:SOME ITEM-LOOKUPS n +TABLES n k ;

\ The relation inner item it joins by the header's Fences, r or f's group in
\ its place or f's fence, lookup joins counted; and the row l's reader reads.
: FENCE-JOIN ( ^plan ^item ^fence ^relation nullable<lookups>
      -- ^relation n )
   {: plan it:^ f:^ r:^ l:nullable<lookups> :}
   it f r BASE-FOR {: b:^ :}
   l MATCH nullable
      none OF -1 ENDOF some OF {: ls:^ :} plan ls b LOOKUPS-ROW ENDOF
   ;MATCH {: kb:n :}
   f FENCE-OPEN @ MATCH nullable
      none OF
         plan it l kb b NULLABLE:NONE ITEM-LOOKUPS {: m:n :}
         it kb ITEM-MOST m + {: add:n :}
         add 0= b RELATION-TABLES @ add + WIDEST-WINDOW > 0= or if
            m b +TABLES b kb exit
         then add
      ENDOF
      some OF OPEN-FENCE-REL @ {: g:^ :}
         it kb ITEM-MOST 0= if plan it l kb b NULLABLE:NONE ITEM-LOOKUPS 0= if
            it ITEM-COLUMNS @ MATCH nullable
               none OF b kb exit ENDOF
               some OF {: cols:^ :}
                  g RELATION-BINDINGS @ {: gs:^ :}
                  true cols VEC:COUNT 0 ?do
                     cols i VEC:AT BINDING-VAR @ {: var:n :}
                     gs var FIND-VAR -1 > if drop false leave then
                  loop if b kb exit then
               ENDOF
            ;MATCH
         then then
         l MATCH nullable
            none OF -1 ENDOF some OF {: ls:^ :} plan ls g LOOKUPS-ROW ENDOF
         ;MATCH {: kg:n :}
         plan it l kg b g NULLABLE:SOME ITEM-LOOKUPS {: m:n :}
         g RELATION-TABLES @ {: k:n :}
         k 0= k it kg ITEM-MOST + m + FENCE-TABLES > 0= or if
            m g +TABLES it g b FENCE-SHARE kg exit
         then
         plan f r CLOSE-INNER 1
      ENDOF
   ;MATCH {: more:n :}
   plan it f r l more OPEN-FOR ;

\ FENCE-JOIN's relation for item it, which has no lookups, its work in the
\ work arena cut after.
: FENCE-FOR ( ^plan ^item ^fence ^relation -- ^relation )
   {: plan it:^ f:^ r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it f r NULLABLE:NONE FENCE-JOIN drop  work mark ARENA:CUT ;

\ JOIN-STEP of triple item at into FENCE-JOIN's relation, its lookups and
\ their reader made once in the work arena, cut after.
: FENCE-STEP ( ^plan ^VEC:vector<item> n n ^fence ^relation -- )
   {: plan items:^ at:n end:n f:^ r:^ :}
   items at VEC:AT {: it:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it LOOKUPS-OF {: l:nullable<lookups> :}
   plan it f r l FENCE-JOIN {: g:^ k:n :}
   plan items at end l LOOKUPS>READER k g JOIN-STEP
   work mark ARENA:CUT ;

\ Whether the group holds a FILTER that PostgreSQL pushes into a union's arms:
\ over cols and outer values alone, calling nothing volatile nor EXISTS.
: PUSHES? ( ^plan ^VEC:vector<binding> -- bool )
   {: plan cols:^ :}
   plan GROUP-FILTERS MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-MARKS @ {: was:^ :}
   plan SCOPE-NAMES {: names:^ :}
   false fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      plan cols names f EARLY-OVER? if
         false state state f NODE-A@ [: EXISTS-LEAF ;] WALK 0= or
      then
   loop work mark ARENA:CUT  was plan PLAN-MARKS ! ;

\ Joins union item it by arms into r where DISTRIBUTED? holds, f's fence and
\ group closed first, else as one table into FENCE-FOR's relation, its group
\ for the step; early where it folds before an unlinked driver.
: JOIN-UNION ( ^plan ^item nullable<branches> ^VEC:vector<binding> ^fence
      ^relation last-union bool -- last-union )
   {: plan it:^ b:nullable<branches> cols:^ f:^ r:^ last:last-union
      early:bool :}
   plan it r ARM-STANDS
   plan it r DISTRIBUTED? if
      plan f r CLOSE-FENCE  r NULLABLE:SOME it ITEM-GROUP !
      plan it b cols r last ARMS-STEP  NULLABLE:NONE it ITEM-GROUP !
      plan it r ANCHOR-ITEM exit
   then
   plan r last KEEP-BODY
   plan it f r FENCE-FOR {: u:^ :}  u NULLABLE:SOME it ITEM-GROUP !
   b MATCH nullable
      none OF
         \ A source union's table is of the columns UNION-START gave it.
         it ITEM-UNION-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF {: ucols:^ :}
               plan it ROWS-UNION? {: rows:bool :}
               rows 0= if plan it +BESIDE then
               plan it ucols rows early u plan ucols PUSHES?
               UNION-SQL
            ENDOF
         ;MATCH
      ENDOF
      some OF plan it rot cols u GROUP-UNION-STEP ENDOF
   ;MATCH NULLABLE:NONE it ITEM-GROUP !  plan it u ANCHOR-ITEM
   LAST-UNION-OTHER ;

\ The inputs a stretch's waiting unions fold on: before the driver that
\ starts a stretch, one UNLINKED? holds of or another, and at its end.
ENUM fold-on
   VARIANT unlinked FIELD driver ^item ;VARIANT
   VARIANT linked FIELD driver ^item ;VARIANT
   VARIANT end ;VARIANT
;ENUM

\ Whether the union item, by arms or not, folds before an unlinked driver:
\ the header's first two conditions. The third binds only arms, which no
\ union under an EXISTS or MINUS substituting a binding or volatile joins by.
: UNION-EARLY? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan it r RELATION-BINDINGS @ PROBED-ALWAYS? ;

\ Whether the variable is bound always before the next item, r the rows
\ so far.
: BOUND-NOW? ( ^plan ^relation n -- bool )
   {: plan r:^ var:n :}
   plan var ROW-GIVEN? if true exit then
   plan r RELATION-BINDINGS @ var BINDS-ALWAYS? ;

\ A stamp no variable carries yet, the links sized to every variable.
: NEW-LINKS ( ^plan -- n )
   {: plan :}
   plan PLAN-LINKS @ plan PLAN-VARIABLES @ VEC:COUNT VEC:RESIZE-N
   plan PLAN-STAMP @ 1+ dup plan PLAN-STAMP ! ;

\ Gives stamp s to each variable the list binds always.
: +LINKS ( ^VEC:vector<binding> ^VEC:vector<n> n -- )
   {: list:^ links:^ s:n :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: b:^ :}
      b BINDING-ALWAYS? if s links b BINDING-VAR @ VEC:AT ! then
   loop ;

\ Whether the variable carries stamp s or is BOUND-NOW?.
: LINKS? ( ^plan ^relation n n -- bool )
   {: plan r:^ var:n s:n :}
   plan PLAN-LINKS @ var VEC:AT @ s = if true exit then
   plan r var BOUND-NOW? ;

\ Whether `=` on slot sl reaches its index where its variable meets u, the
\ substitution's or none: indexed, no `lookup`, and a `digest` the meet tests.
: SLOT-SERVED? ( ^plan ^slot nullable<binding> -- bool )
   {: plan sl:^ u :}
   sl SLOT-INDEXED? 0= sl SLOT-LOOKUP? or if false exit then
   sl SLOT-DIGEST @ STR:LEN 0= if true exit then
   u MATCH nullable
      none OF false ENDOF
      some OF {: o:^ :}
         \ The slot's binding as the meet reads it, sql and alias unwritten.
         plan WORK-AL [type] binding ALLOC:NEW {: b:^ :}
         sl SLOT-KIND {: shape:n t:str :}
         b o BINDING-VAR @ shape plan PLAN-EMPTY @ t SET-BINDING
         sl NULLABLE:SOME b BINDING-SLOT ! sl SLOT-DIGEST @ b BINDING-DIGEST !
         plan b o DIGEST-MET?
      ENDOF
   ;MATCH ;

\ Whether `=` on the joined triple's part k, its columns unbound yet, reaches an
\ index in each run of live choices by its one slot; several meet by COALESCE.
: SERVED-PART? ( ^plan ^item n -- bool )
   {: plan it:^ k:n :}
   plan it k ITEM-PART OUTER-ALWAYS {: u :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan it LIVE-RECORDS {: recs:^ :}
   true 0 begin over over recs VEC:COUNT < and while
      nip {: j:n :} plan recs j RUN-STOP {: stop:n :}
      plan plan recs j stop RUN-COPY k DISTINCT-AT {: cols:^ :}
      cols VEC:COUNT 1 = if
         plan plan cols 0 VEC:AT @ k RECORD-SLOT u SLOT-SERVED?
      else false then
      stop
   repeat drop
   work mark ARENA:CUT ;

\ Whether an index serves var's link to the outer row on some part of the item,
\ or the item is no joined triple.
: SERVED-LINK? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   it JOINED-TRIPLE? 0= if true exit then
   3 0 do
      plan it i ITEM-PART FOUND-VAR var = if
         plan it i SERVED-PART? if true unloop exit then
      then
   loop false ;

\ Whether the item's part k is given: a constant, or a variable the
\ substitution binds always on a part an index serves.
: GIVEN-PART? ( ^plan ^item n -- bool )
   {: plan it:^ k:n :}
   it k ITEM-PART {: node:n :}
   plan TREE node VARIABLE? 0= if true exit then
   plan node OUTER-ALWAYS NULLABLE:SOME? 0= if false exit then
   plan it k SERVED-PART? ;

\ Whether the item has a given end, as a run's order counts it: any but a joined
\ triple, which needs an end GIVEN-PART?, FILTER-FIXED? or r BINDS-CONSTANT?.
: GIVEN-END? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it JOINED-TRIPLE? 0= if true exit then
   plan it 0 GIVEN-PART? if true exit then
   plan it 2 GIVEN-PART? if true exit then
   plan it 0 ITEM-PART FOUND-VAR  plan it 2 ITEM-PART FOUND-VAR {: s:n o:n :}
   plan s FILTER-FIXED? if true exit then
   plan o FILTER-FIXED? if true exit then
   plan r s BINDS-CONSTANT? if true exit then  plan r o BINDS-CONSTANT? ;

: WALK-ITEM? ( ^item -- bool ) ITEM-KIND @ KIND-PATH-WALK KIND-EQ ;

\ Whether ENDS ranks the run item as a joined triple: it is not a walk, or
\ is one with a given end, ranked as a triple of its ends.
: TRIPLE-RANKED? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it WALK-ITEM? 0= if true exit then
   plan TREE it ITEM-NODE @ {: state triple:n :}
   state triple NODE-A@ state triple NODE-C@ {: s:n o:n :}
   plan s GIVEN? if true exit then
   plan o GIVEN? if true exit then
   plan r plan s FOUND-VAR BINDS-CONSTANT? if true exit then
   plan r plan o FOUND-VAR BINDS-CONSTANT? ;

\ Runs act on the walk's end node where it is a variable, always bound.
: END-VAR ( ^plan n [ n bool -- ] -- )
   {: plan end:n act :}
   plan TREE end VARIABLE? if plan end VAR true act execute then ;

\ Runs act on each variable the run item binds, and whether it does always.
: EACH-VAR ( ^plan ^item [ n bool -- ] -- )
   {: plan it:^ act :}
   it WALK-ITEM? if
      plan TREE it ITEM-NODE @ {: state triple:n :}
      plan state triple NODE-A@ act END-VAR
      plan state triple NODE-C@ act END-VAR exit
   then
   it ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: b:^ :}
      b BINDING-VAR @ b BINDING-ALWAYS? act execute
   loop ;

\ The root of x in a forest of parents, a root its own; halves x's path.
: FOREST-ROOT ( ^VEC:vector<n> n -- n )
   {: up:^ x:n :}
   x begin up over VEC:AT {: p:^ :} p @ over <> while
      drop up p @ VEC:AT @ dup p !
   repeat ;

: JOIN-ROOTS ( ^VEC:vector<n> n n -- )
   {: up:^ x:n y:n :}
   up x FOREST-ROOT up up y FOREST-ROOT VEC:AT ! ;

\ A run's place in CONNECT: the item at it, and the place whose item goes
\ to it.
STRUCTURE place DERIVE addr FIELD item ^item FIELD source n ;STRUCTURE

\ The run's forest: the plan's variables, then the run's items, each
\ TRIPLE-RANKED? one linked to the variables it binds always.
: FOREST ( ^plan ^VEC:vector<place> ^relation -- ^VEC:vector<n> )
   {: plan run:^ r:^ :}
   plan PLAN-VARIABLES @ VEC:COUNT {: vars:n :}
   plan WORK-AL vars run VEC:COUNT + [type] n VEC:NEW-N {: up:^ :}
   up VEC:COUNT 0 ?do i up i VEC:AT ! loop
   run VEC:COUNT 0 ?do
      vars i + {: x:n :} run i VEC:AT PLACE-ITEM @ {: it:^ :}
      plan it r TRIPLE-RANKED? if
         plan it [: if up x rot JOIN-ROOTS else drop then ;] EACH-VAR
      then
   loop up ;

\ Runs act on the subject and object variables of each walk of the run with
\ no given end.
: EACH-OPEN-WALK ( ^plan ^VEC:vector<place> ^relation [ n n -- ] -- )
   {: plan run:^ r:^ act :}
   plan TREE {: state :}
   run VEC:COUNT 0 ?do
      run i VEC:AT PLACE-ITEM @ {: it:^ :}
      plan it r TRIPLE-RANKED? 0= if
         it ITEM-NODE @ {: triple:n :}
         state triple NODE-A@ state triple NODE-C@ {: s:n o:n :}
         plan s VAR plan o VAR act execute
      then
   loop ;

\ Adds more to the rank of each TRIPLE-RANKED? item whose root's mark is
\ want.
: +MARKED ( ^plan ^VEC:vector<place> ^relation ^VEC:vector<n> ^VEC:vector<n>
      ^VEC:vector<bool> bool n -- )
   {: plan run:^ r:^ up:^ es:^ marks:^ want:bool more:n :}
   up VEC:COUNT run VEC:COUNT - {: vars:n :}
   run VEC:COUNT 0 ?do
      plan run i VEC:AT PLACE-ITEM @ r TRIPLE-RANKED? if
         marks up vars i + FOREST-ROOT VEC:AT @ want xor 0=
         if more es i VEC:AT +! then
      then
   loop ;

\ Marks the object's root where the subject's is another.
: +FAR ( ^VEC:vector<n> ^VEC:vector<bool> n n -- )
   {: up:^ far:^ s:n o:n :}
   up o FOREST-ROOT {: root:n :}
   up s FOREST-ROOT root <> if true far root VEC:AT ! then ;

\ Ranks TRIPLE-RANKED? items by walks with no given end: 1 higher unless
\ items lead to one's object, not subject; 4 higher where items, such walks
\ too, lead to one.
: +WALKED ( ^plan ^VEC:vector<place> ^relation ^VEC:vector<n> -- )
   {: plan run:^ r:^ es:^ :}
   plan WORK-AL {: al:^ :}
   plan run r FOREST {: up:^ :}
   al up VEC:COUNT [type] bool VEC:NEW-N {: far:^ :}
   plan run r [: up far 2swap +FAR ;] EACH-OPEN-WALK
   plan run r up es far false 1 +MARKED
   plan run r [: up -rot JOIN-ROOTS ;] EACH-OPEN-WALK
   al up VEC:COUNT [type] bool VEC:NEW-N {: walked:^ :}
   plan run r [: drop up swap FOREST-ROOT walked swap VEC:AT true swap ! ;]
   EACH-OPEN-WALK
   plan run r up es walked true 4 +MARKED ;

\ Each item's rank while it shares no bound variable: 0 for a walk with no
\ given end; for a TRIPLE-RANKED? item 1, 2 more with a given end, and what
\ +WALKED adds.
: ENDS ( ^plan ^VEC:vector<place> ^relation -- ^VEC:vector<n> )
   {: plan run:^ r:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: es:^ :}
   false run VEC:COUNT 0 ?do
      run i VEC:AT PLACE-ITEM @ {: it:^ :}
      plan it r TRIPLE-RANKED? if
         plan it r GIVEN-END? if 3 else 1 then
      else 0 then
      es VEC:PUSH !  it WALK-ITEM? or
   loop if plan run r es +WALKED then es ;

\ Bands over an ENDS rank, which stays below OUTER-LINKED: OUTER-LINKED where
\ only SERVED-LINK? ROW-GIVEN? variables link the item, LINKED where rows do.
9 constant OUTER-LINKED
OUTER-LINKED 2 * constant LINKED
OUTER-LINKED 3 * constant RANK-COUNT

: SHARES? ( ^plan ^item ^relation n -- bool )
   {: plan it:^ r:^ s:n :}
   it ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan r cols i VEC:AT BINDING-VAR @ s LINKS? if true unloop exit then
   loop false ;

\ An item holding a variable: its index, and the variable's next holding,
\ 1-based, 0 for none.
STRUCTURE holding DERIVE addr FIELD item n FIELD next n ;STRUCTURE

\ CONNECT's items by rank, and the spare REORDER moves each cycle through.
STRUCTURE ranking DERIVE addr
   FIELD ranks ^VEC:vector<n>  \ each item's rank, -1 once picked
   FIELD bits ^VEC:vector<n>  \ each item's bit in its rank's cells
   FIELD span n  \ cells per rank in bits
   \ Each variable's first holding not yet raised, 0 for none.
   FIELD heads ^VEC:vector<n>
   FIELD holdings ^VEC:vector<holding>
   FIELD held-kind ^VEC:vector<bool>  \ each item's HELD-KIND?
   FIELD spare item
;STRUCTURE

: RANK-CELLS ( ^ranking n -- ^n )
   {: rk:^ r:n :} rk RANKING-BITS @ r rk RANKING-SPAN @ * VEC:AT ;

: +RANK ( ^ranking n n -- )
   {: rk:^ k:n r:n :}
   r rk RANKING-RANKS @ k VEC:AT !  rk r RANK-CELLS k +BIT ;

\ Clears item k's bit in its rank's cells.
: -RANK ( ^ranking n -- )
   {: rk:^ k:n :}
   rk RANKING-RANKS @ k VEC:AT @ {: r:n :}
   rk r RANK-CELLS k BIT-OF invert over @ and swap ! ;

\ The first set bit of the n cells, -1 where none is.
: FIRST-BIT ( ^n n -- n )
   {: bits:^ w:n :}
   w 0 ?do
      bits i cells + @ {: x:n :}
      x 0<> if i 64 * x trailing-zeros + unloop exit then
   loop -1 ;

\ The first item, in run order, of the highest rank.
: NEXT-ITEM ( ^ranking -- n )
   {: rk:^ :}
   RANK-COUNT 0 do
      rk RANK-COUNT 1- i - RANK-CELLS rk RANKING-SPAN @ FIRST-BIT {: k:n :}
      k -1 > if k unloop exit then
   loop -1 ;

\ Puts item k first among the items that hold var; the first such item puts
\ var on held.
: +HOLDING ( ^ranking n n ^VEC:vector<n> -- )
   {: rk:^ k:n var:n held:^ :}
   rk RANKING-HEADS @ var VEC:AT {: head:^ :}
   head @ 0= if var held VEC:PUSH ! then
   rk RANKING-HOLDINGS @ {: hs:^ :}
   hs VEC:PUSH {: h:^ :}
   k h HOLDING-ITEM !  head @ h HOLDING-NEXT !  hs VEC:COUNT head ! ;

\ The variables the items hold, at most: a walk's two ends, or columns.
: HELD-COUNT ( ^VEC:vector<place> -- n )
   {: run:^ :}
   0 run VEC:COUNT 0 ?do
      run i VEC:AT PLACE-ITEM @ {: it:^ :}
      it WALK-ITEM? if 2 else it ITEM-COLUMNS @ LEN then +
   loop ;

\ Binds var: each item k in the running that binds it always, ranks below
\ band and that ok holds of moves to band, keeping its ENDS rank.
: RAISE-WHERE ( ^ranking n n [ n -- bool ] -- )
   {: rk:^ var:n band:n ok :}
   rk RANKING-HEADS @ var VEC:AT {: head:^ :}
   head @ begin dup 0 > while
      rk RANKING-HOLDINGS @ swap 1- VEC:AT {: h:^ :}
      h HOLDING-ITEM @ {: k:n :}
      rk RANKING-RANKS @ k VEC:AT @ {: r:n :}
      r -1 > r band < and if
         k ok execute if rk k -RANK  rk k r OUTER-LINKED mod band + +RANK then
      then
      h HOLDING-NEXT @
   repeat drop 0 head ! ;

: RAISE ( ^ranking n n -- ) [: drop true ;] RAISE-WHERE ;

\ Whether a column of the item is a variable the sub-SELECT whose body
\ compiles projects.
: PROJECTED? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-SELECTING @ {: query:n :}
   query 0= if false exit then
   it ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      plan query cols i VEC:AT BINDING-VAR @ PROJECTS?
      if true unloop exit then
   loop false ;

\ Whether the item has a given end, a column r or the substitution binds
\ always, or a column the sub-SELECT whose body compiles projects.
: BINDER? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   plan it r GIVEN-END? plan it r plan NEW-LINKS SHARES? or
   plan it PROJECTED? or ;

\ Whether FILTER expression e fixes to constants an end of a triple of group
\ node (a path is a triple too), which narrows that read.
: FIXES-ANY? ( ^plan n n -- bool )
   {: plan e:n group:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-TRIPLE = if
         plan state part NODE-A@ FOUND-VAR {: a:n :}
         a 0 >= if plan a e EQUALS-CONSTANT? if true exit then then
         plan state part NODE-C@ FOUND-VAR {: c:n :}
         c 0 >= if plan c e EQUALS-CONSTANT? if true exit then then
      then
      state list NODE-B@
   repeat drop false ;

\ Whether a conjunct of FILTER e fixes a given variable to constants, which
\ PostgreSQL tests once per row above the group's reads.
: FIXES-GIVEN? ( ^plan n -- bool )
   {: plan e:n :}
   plan e [: plan swap OUTER-ALWAYS NULLABLE:SOME? ;] FIXES-WHERE? ;

\ Whether pattern node reads its tables by a given end or only where a FILTER
\ fixes a given variable; BIND and VALUES read none; a group needs one part.
: NARROW? ( ^plan n bool -- bool )
   {: plan node:n reach:bool :}
   plan TREE {: state :}
   state node NODE-K {: k:n :}
   k N-TRIPLE = if
      state node NODE-A@ state node NODE-C@ {: a:n c:n :}
      reach if plan a GIVEN? plan c GIVEN? or exit then
      state a VARIABLE? 0= state c VARIABLE? 0= or exit
   then
   k N-BIND = k N-VALUES = or if true exit then
   \ The substitution meets a sub-SELECT's columns, never its body's reads.
   k N-SELECT = if plan state node NODE-B@ false RECURSE exit then
   k N-GRAPH = if plan state node NODE-B@ reach RECURSE exit then
   k N-UNION = if
      plan state node NODE-A@ reach RECURSE
      plan state node NODE-B@ reach RECURSE and exit
   then
   k N-GROUP <> if false exit then
   state node NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-FILTER = if
         plan state part NODE-A@ node FIXES-ANY?
         reach if plan state part NODE-A@ FIXES-GIVEN? or then
      else plan part reach RECURSE then
      if true exit then
      state list NODE-B@
   repeat drop false ;

\ Whether HOLD-TABLE holds the item: a sub-SELECT, or in a kept EXISTS an
\ unhoisted table; a union only if an arm not NARROW? would read all per row.
: HELD-KIND? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan it SUB-SELECT? if true exit then
   plan KEPT-AROUND? 0= it ITEM-HOISTED @ or if false exit then
   it ITEM-KIND @ KIND-TABLE KIND-EQ 0= if false exit then
   it ITEM-BRANCHES @ NULLABLE:SOME? 0= if true exit then
   plan it ITEM-NODE @ true NARROW? 0= ;

\ Whether `=` on held item it's column of var reaches a read: INDEXED-COLUMN?
\ for a sub-SELECT, else LOOKABLE?.
: HOLDS-ON? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   plan it SUB-SELECT? if plan it var INDEXED-COLUMN? exit then
   it ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cs:^ :}
   cs var FIND-VAR {: k:n :}
   k 0< if false exit then
   plan cs k VEC:AT it ITEM-NODE @ LOOKABLE? ;

\ Whether an item of the run but k, none HELD-KIND?, holds var always and
\ is a BINDER? of r.
: HELD-ELSEWHERE? ( ^plan ^ranking ^VEC:vector<place> ^relation n n -- bool )
   {: plan rk:^ run:^ r:^ var:n k:n :}
   rk RANKING-HEADS @ var VEC:AT @ begin dup 0 > while
      rk RANKING-HOLDINGS @ swap 1- VEC:AT {: h:^ :}
      h HOLDING-ITEM @ {: x:n :}
      run x VEC:AT PLACE-ITEM @ {: it:^ :}
      x k <> rk RANKING-HELD-KIND @ x VEC:AT @ 0= and if
         plan it r BINDER? if true exit then
      then h HOLDING-NEXT @
   repeat drop false ;

\ Holds HELD-KIND? item k as a walk on each variable it HOLDS-ON? that another
\ binds, else on each bound always; TABLE-STEP alone decides a lookup.
: HOLD-TABLE ( ^plan ^ranking ^VEC:vector<place> ^relation n
      ^VEC:vector<n> -- )
   {: plan rk:^ run:^ r:^ k:n held:^ :}
   run k VEC:AT PLACE-ITEM @ {: it:^ :}
   0 it ITEM-COLUMNS @ MATCH nullable
      none OF ENDOF
      some OF {: cols:^ :}
         cols VEC:COUNT 0 ?do
            cols i VEC:AT BINDING-VAR @ {: var:n :}
            plan var SUBSTITUTED? 0= plan it var HOLDS-ON? and
            plan rk run r var k HELD-ELSEWHERE? and
            if rk k var held +HOLDING 1+ then
         loop
      ENDOF
   ;MATCH
   0<> dup it ITEM-HELD ! if rk k -RANK rk k 0 +RANK
   else plan it [: if rk k rot held +HOLDING else drop then ;] EACH-VAR then ;

\ Whether item d is held and the item a BINDER? of r that binds always a
\ variable of d that d HOLDS-ON?.
: BINDS-HELD? ( ^plan ^item ^item ^relation -- bool )
   {: plan it:^ d:^ r:^ :}
   d ITEM-HELD @ 0= if false exit then
   plan it r BINDER? 0= if false exit then
   it ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: bs:^ :}
   d ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: var:n :}
      bs var FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT BINDING-ALWAYS? plan d var HOLDS-ON? and
         if true unloop exit then
      then
   loop false ;

\ The one place a waiting union's fold is decided: at end every one; before
\ a driver one that BINDS-HELD? it, and one UNION-EARLY? of r where the
\ driver is unlinked.
: READY? ( ^plan ^item fold-on ^relation -- bool )
   {: plan it:^ input:fold-on r:^ :}
   it ITEM-FOLDED @ if false exit then
   input MATCH fold-on
      unlinked OF {: d:^ :}
         plan it r UNION-EARLY? plan it d r BINDS-HELD? or
      ENDOF
      linked OF {: d:^ :} plan it d r BINDS-HELD? ENDOF
      end OF true ENDOF
   ;MATCH ;

: AT-ITEM ( ^plan ^item -- ) ITEM-NODE @ swap PLAN-NODE ! ;

\ Folds the walks at items from..end of a run ending before index to;
\ nothing else changes r's columns between two folds.
: WALKS ( ^plan ^VEC:vector<item> n n n ^relation -- )
   {: plan items:^ from:n end:n to:n r:^ :}
   plan PLAN-NODE @ {: was:n :}
   NULL-PTR end from ?do
      {: held:^ :}
      items i VEC:AT {: it:^ :}
      plan it AT-ITEM
      plan items i to r held WALK-STEP
      true it ITEM-FOLDED !
   loop {: last:^ :} was plan PLAN-NODE !
   plan r last KEEP-COLUMNS ;

\ Folds each union among items from..to that READY? takes on the input;
\ nothing else changes r between two, so each starts where the last left r.
: LATE ( ^plan ^VEC:vector<item> n n fold-on ^fence ^relation -- )
   {: plan items:^ from:n to:n input:fold-on f:^ r:^ :}
   plan PLAN-NODE @ {: was:n :}
   LAST-UNION-OTHER to from ?do
      items i VEC:AT {: it:^ :}
      \ Path and bind items, which have no columns, are no unions.
      it ITEM-COLUMNS @ MATCH nullable
         none OF ENDOF
         some OF {: cols:^ :}
            it LATE-UNION? if
               plan it input r READY? if
                  {: last:last-union :}
                  plan it AT-ITEM
                  input MATCH fold-on
                     unlinked OF drop true ENDOF
                     linked OF drop false ENDOF
                     end OF false ENDOF
                  ;MATCH {: early:bool :}
                  plan it it GROUP-BRANCHES cols f r last early JOIN-UNION
                  it NULLABLE:SOME f FENCE-LAST !  true it ITEM-FOLDED !
               then
            then
         ENDOF
      ;MATCH
   loop plan r rot KEEP-BODY  plan f r CLOSE-FENCE
   was plan PLAN-NODE ! ;

\ The run's work-arena ranking, HELD-KIND? items last; raised: a MEETS-ROW?
\ union, ROW-GIVEN? variables where SERVED-LINK?, other non-constant BOUND-NOW?.
: NEW-RANKING ( ^plan ^VEC:vector<place> ^relation -- ^ranking )
   {: plan run:^ r:^ :}
   plan WORK-AL {: al:^ :}
   al [type] ranking ALLOC:NEW {: rk:^ :}
   plan run r ENDS {: es:^ :} es rk RANKING-RANKS !
   run VEC:COUNT 64 / 1+ {: w:n :}  w rk RANKING-SPAN !
   al w RANK-COUNT * [type] n VEC:NEW-N rk RANKING-BITS !
   al plan PLAN-VARIABLES @ VEC:COUNT [type] n VEC:NEW-N rk RANKING-HEADS !
   al run VEC:COUNT [type] bool VEC:NEW-N {: kinds:^ :}
   kinds rk RANKING-HELD-KIND !
   run HELD-COUNT {: most:n :}
   al 0 [type] holding VEC:NEW {: hs:^ :}
   hs most VEC:RESERVE-N  hs rk RANKING-HOLDINGS !
   al 0 [type] n VEC:NEW {: held:^ :}  held most VEC:RESERVE-N
   run VEC:COUNT 0 ?do
      i {: k:n :}
      run k VEC:AT PLACE-ITEM @ {: it:^ :}
      es k VEC:AT @ it MEETS-ROW? if OUTER-LINKED + then {: rank:n :}
      rk k rank +RANK
      plan it HELD-KIND? dup kinds k VEC:AT !  0= if
         plan it [: if rk k rot held +HOLDING else drop then ;] EACH-VAR
      then
   loop
   run VEC:COUNT 0 ?do
      kinds i VEC:AT @ if plan rk run r i held HOLD-TABLE then
   loop
   held VEC:COUNT 0 ?do
      held i VEC:AT @ {: var:n :}
      plan var ROW-GIVEN? if
         rk var OUTER-LINKED
         [: plan run rot VEC:AT PLACE-ITEM @ var SERVED-LINK? ;] RAISE-WHERE
      else plan r RELATION-BINDINGS @ var BINDS-ALWAYS?
         plan r var BINDS-CONSTANT? 0= and
         if rk var LINKED RAISE then
      then
   loop rk ;

\ Takes the picked item out of the running and binds the variables it binds
\ always, as its join will.
: PICKED ( ^plan ^ranking ^VEC:vector<place> n -- )
   {: plan rk:^ run:^ k:n :}
   rk k -RANK  -1 rk RANKING-RANKS @ k VEC:AT !
   plan run k VEC:AT PLACE-ITEM @
   [: if rk swap LINKED RAISE else drop then ;] EACH-VAR ;

: COPY-ITEM ( ^item ^item -- )
   {: from:^ to:^ :} from @ to ! ;

\ The places of items from..to, in the work arena.
: PLACES ( ^plan ^VEC:vector<item> n n -- ^VEC:vector<place> )
   {: plan items:^ from:n to:n :}
   plan WORK-AL to from - [type] place VEC:NEW-N {: run:^ :}
   to from ?do
      items i VEC:AT run i from - VEC:AT PLACE-ITEM !
   loop run ;

\ Copies into place k the item at its source, the spare for place j, and
\ makes k its own source; gives the place emptied.
: FILL ( ^VEC:vector<place> ^item n n -- n )
   {: run:^ spare:^ j:n k:n :}
   run k VEC:AT {: at:^ :}
   at PLACE-SOURCE @ {: src:n :}  k at PLACE-SOURCE !
   src j = if spare else run src VEC:AT PLACE-ITEM @ then
   at PLACE-ITEM @ COPY-ITEM src ;

\ Moves into each place the item at its source, a cycle at a time through
\ the spare, so an item already in place is not copied.
: REORDER ( ^VEC:vector<place> ^item -- )
   {: run:^ spare:^ :}
   run VEC:COUNT 0 ?do
      run i VEC:AT PLACE-SOURCE @ i <> if
         run i VEC:AT PLACE-ITEM @ spare COPY-ITEM
         i begin {: k:n :} run spare i k FILL dup i = until drop
      then
   loop ;

\ The key set every live choice of the item keys its predicate slot on, -1
\ where one is unkeyed or two differ.
: PREDICATE-SET ( ^plan ^item -- n )
   {: plan it:^ :}
   -1 it ITEM-CHOICES @ {: cs:^ :}
   cs VEC:COUNT 0 ?do
      cs i VEC:AT {: c:^ :}
      c CHOICE-ALIVE @ if
         plan c CHOICE-SOURCE @ SOURCE@ SOURCE-P @ SLOT-KEY @ MATCH nullable
            none OF -1 ENDOF
            some OF KEY-SET @ ENDOF
         ;MATCH {: s:n :}
         s 0< if drop -1 unloop exit then
         dup -1 > over s <> and if drop -1 unloop exit then
         drop s
      then
   loop ;

\ The triple item's fan: its constant predicate's member's in PREDICATE-SET,
\ none where the keys text gives none.
: ITEM-FAN ( ^plan ^item -- nullable<fan> )
   {: plan it:^ :}
   plan PLAN-FANS @ MATCH nullable none OF NULLABLE:NONE exit ENDOF some OF ENDOF
   ;MATCH {: sets:^ :}
   it 1 ITEM-PART {: p:n :}
   plan TREE p CONSTANT? 0= if NULLABLE:NONE exit then
   plan p KEY-NAME nip 0= if NULLABLE:NONE exit then
   plan it PREDICATE-SET {: s:n :}
   s 0< if NULLABLE:NONE exit then
   sets s VEC:AT @ MATCH nullable none OF NULLABLE:NONE exit ENDOF some OF ENDOF
   ;MATCH {: fans:^ :}
   plan s p MEMBER-PLACE {: m:n :}
   m fans VEC:COUNT < if fans m VEC:AT @ else NULLABLE:NONE then ;

\ Whether the item holds the variable: at a walk's end, else as a column.
: ITEMS-HOLD? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   it WALK-ITEM? if
      plan TREE it ITEM-NODE @ {: state triple:n :}
      plan state triple NODE-A@ FOUND-VAR var =
      plan state triple NODE-C@ FOUND-VAR var = or exit
   then
   it ITEM-COLUMNS @ MATCH nullable
      none OF false ENDOF
      some OF var FIND-VAR -1 > ENDOF
   ;MATCH ;

\ How many of the run's items hold each variable, in the work arena.
: HOLDERS ( ^plan ^VEC:vector<place> -- ^VEC:vector<n> )
   {: plan run:^ :}
   plan WORK-AL plan PLAN-VARIABLES @ VEC:COUNT [type] n VEC:NEW-N {: hs:^ :}
   run VEC:COUNT 0 ?do
      plan run i VEC:AT PLACE-ITEM @ [: drop hs swap VEC:AT 1 swap +! ;] EACH-VAR
   loop hs ;

\ Whether var is read outside a fence of a run ending before item to: by r,
\ the substitution, items from to or an outer group's patterns and BINDs.
: READ-OUTSIDE? ( ^plan ^relation ^VEC:vector<item> n n -- bool )
   {: plan r:^ items:^ to:n var:n :}
   r RELATION-BINDINGS @ var FIND-VAR -1 > if true exit then
   plan var SUBSTITUTED? if true exit then
   plan TREE {: state :}
   items VEC:COUNT to ?do
      items i VEC:AT {: x:^ :}
      x ITEM-KIND @ KIND-BIND KIND-EQ if
         plan state x ITEM-NODE @ NODE-A@ [: var = ;] READS-ANY?
      else plan x var ITEMS-HOLD? then
      if true unloop exit then
      x ITEM-KIND @ KIND-OPTIONAL KIND-EQ if
         x ITEM-FILTERS @ MATCH nullable
            none OF ENDOF
            some OF {: fs:^ :}
               fs VEC:COUNT 0 ?do
                  plan state fs i VEC:AT @ NODE-A@ [: var = ;] READS-ANY?
                  if true unloop unloop exit then
               loop
            ENDOF
         ;MATCH
      then
   loop
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 2 - begin dup 0< 0= while
      {: k:n :} ls k VEC:AT {: l:^ :}
      l LEVEL-QUERY {: query:n :}
      query 0<> k 0 > and if
         plan query var PROJECTS? 0= if false exit then
      then
      l LEVEL-CELL @ {: cell:n :}
      l LEVEL-KIND @ EDGE-GROUP EDGE-EQ cell 0<> and l LEVEL-NODE @ 0<> and if
         state l LEVEL-NODE @ NODE-A@ begin dup 0<> while
            {: list:n :} state list NODE-A@ {: part:n :}
            list cell = if false else
               state part NODE-K N-BIND = if
                  plan state part NODE-A@ [: var = ;] READS-ANY?
               else plan part var PATTERN-BINDS? then
            then
            if true exit then
            state list NODE-B@
         repeat drop
      then
      k 1-
   repeat drop false ;

\ Whether item c, holding obj, is no walk and holds no other variable
\ another item holds (hs counts holders) or that is READ-OUTSIDE?.
: CARRIABLE? ( ^plan ^item ^relation ^VEC:vector<n> ^VEC:vector<item> n n
      -- bool )
   {: plan c:^ r:^ hs:^ items:^ to:n obj:n :}
   c WALK-ITEM? if false exit then
   c ITEM-COLUMNS @ MATCH nullable none OF true exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT BINDING-VAR @ {: v:n :}
      v obj <> if
         hs v VEC:AT @ 1 > plan r items to v READ-OUTSIDE? or
         if false unloop exit then
      then
   loop true ;

\ Whether a triple item before item b, with a fan, binds variable s always.
: BOUND-BEFORE? ( ^plan ^VEC:vector<place> n n -- bool )
   {: plan run:^ b:n s:n :}
   b 0 ?do
      run i VEC:AT PLACE-ITEM @ {: a:^ :}
      a JOINED-TRIPLE? if
         a ITEM-COLUMNS @ MATCH nullable
            none OF false ENDOF
            some OF plan swap s BINDS-ALWAYS? ENDOF
         ;MATCH
         if plan a ITEM-FAN NULLABLE:SOME? if true unloop exit then then
      then
   loop false ;

\ Whether a FILTER of the group reads a variable and none that out holds of.
: FILTERS-ONLY? ( ^plan [ n -- bool ] -- bool )
   {: plan out :}
   plan GROUP-FILTERS MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   plan TREE {: state :}
   fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      state f NODE-K N-FILTER = if
         state f NODE-A@ {: e:n :}
         plan e [: drop true ;] READS-ANY? plan e out READS-ANY? 0= and
         if true unloop exit then
      then
   loop false ;

\ Whether a type match moved into the item's row.
: TYPE-MATCHED? ( ^plan ^item -- bool )
   {: plan it:^ :}
   plan PLAN-TYPE-MATCHES @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT TYPE-MATCH-TRIPLE @ it ITEM-NODE @ = if true unloop exit then
   loop false ;

\ Whether the item is restricted: a given end, a type its row matches, or a
\ FILTER of the group on its variables alone.
: RESTRICTED? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it WALK-ITEM? if plan it r TRIPLE-RANKED? exit then
   plan it r GIVEN-END? if true exit then
   plan it TYPE-MATCHED? if true exit then
   it ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   plan [: cols swap FIND-VAR 0< ;] FILTERS-ONLY? ;

\ Whether the folding group is the statement's WHERE, of a SELECT with a
\ LIMIT and no ORDER BY, GROUP BY or DISTINCT.
: BARE-LIMIT? ( ^plan -- bool )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 2 <> if false exit then
   ls 0 VEC:AT LEVEL-NODE @ {: query:n :}
   plan TREE {: state :}
   state query NODE-K N-SELECT <> if false exit then
   state query NODE-D@ {: list:n :}
   state list N-LIMIT HOLDS-KIND? 0= if false exit then
   state list N-ORDER HOLDS-KIND? if false exit then
   state query NODE-FLAGS@ F-DISTINCT and 0<> if false exit then
   plan query GROUPS? 0= ;

\ Whether place k's item is RESTRICTED?, asked once and kept in rs: 0 until
\ asked, else 1 for false and 2 for true.
: RUN-RESTRICTED? ( ^plan ^VEC:vector<place> ^relation ^VEC:vector<n> n
      -- bool )
   {: plan run:^ r:^ rs:^ k:n :}
   rs k VEC:AT {: at:^ :}
   at @ 0= if
      plan run k VEC:AT PLACE-ITEM @ r RESTRICTED? if 2 else 1 then at !
   then
   at @ 2 = ;

\ Whether item b of the run is a fetch by the header's rule, the items it
\ would carry and what reads its object outside aside: FETCHES tests those.
: FETCH? ( ^plan ^VEC:vector<place> ^relation n ^VEC:vector<n> -- bool )
   {: plan run:^ r:^ b:n rs:^ :}
   run b VEC:AT PLACE-ITEM @ {: it:^ :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if false exit then
   plan it 0 ITEM-PART GIVEN? plan it 2 ITEM-PART GIVEN? or if false exit then
   plan it 0 ITEM-PART FOUND-VAR  plan it 2 ITEM-PART FOUND-VAR {: s:n o:n :}
   s o = if false exit then
   plan it ITEM-FAN MATCH nullable none OF false exit ENDOF some OF ENDOF ;MATCH
   {: e:^ :}
   e FAN-ROWS @ e FAN-SUBJECTS @ 2 * > if false exit then
   plan run b s BOUND-BEFORE? 0= if false exit then
   plan [: o <> ;] FILTERS-ONLY? if false exit then
   plan BARE-LIMIT? if true exit then
   run VEC:COUNT 0 ?do
      i b <> if
         plan run i VEC:AT PLACE-ITEM @ o ITEMS-HOLD? 0= if
            plan run r rs i RUN-RESTRICTED? if true unloop exit then
         then
      then
   loop false ;

\ Whether every item but b holding variable obj is CARRIABLE?.
: ALL-CARRIABLE? ( ^plan ^VEC:vector<place> n ^relation ^VEC:vector<n>
      ^VEC:vector<item> n n -- bool )
   {: plan run:^ b:n r:^ hs:^ items:^ to:n obj:n :}
   run VEC:COUNT 0 ?do
      i b <> if
         run i VEC:AT PLACE-ITEM @ {: c:^ :}
         plan c obj ITEMS-HOLD? if
            plan c r hs items to obj CARRIABLE? 0= if false unloop exit then
         then
      then
   loop true ;

\ os, made in the work arena where none, each item -1, with item k's k.
: +FETCH ( ^plan ^VEC:vector<place> n nullable<VEC:vector<n>>
      -- nullable<VEC:vector<n>> )
   {: plan run:^ k:n os :}
   os MATCH nullable
      none OF
         plan WORK-AL run VEC:COUNT [type] n VEC:NEW-N
         dup VEC:COUNT 0 ?do -1 over i VEC:AT ! loop
      ENDOF
      some OF ENDOF
   ;MATCH {: v:^ :}
   k v k VEC:AT !  v NULLABLE:SOME ;

\ Each item's carrier, the place of the fetch that carries it, else -1, a
\ fetch its own; none where the run has no fetch or the keys text no fan.
\ A fetch another carries is none. The first item is never one: no item
\ before it binds its subject.
: FETCHES ( ^plan ^VEC:vector<place> ^relation ^VEC:vector<item> n
      -- nullable<VEC:vector<n>> )
   {: plan run:^ r:^ items:^ to:n :}
   plan WORK-AL run VEC:COUNT [type] n VEC:NEW-N {: rs:^ :}
   NULLABLE:NONE run VEC:COUNT 1 ?do
      plan run r i rs FETCH? if
         plan r items to plan run i VEC:AT PLACE-ITEM @ 2 ITEM-PART FOUND-VAR
         READ-OUTSIDE? 0= if {: os :} plan run i os +FETCH then
      then
   loop
   MATCH nullable none OF NULLABLE:NONE exit ENDOF some OF ENDOF ;MATCH
   {: os:^ :}
   plan run HOLDERS {: hs:^ :}
   false run VEC:COUNT 0 ?do
      os i VEC:AT @ i = if
         i {: k:n :}
         plan run k VEC:AT PLACE-ITEM @ 2 ITEM-PART FOUND-VAR {: o:n :}
         plan run k r hs items to o ALL-CARRIABLE? if
            run VEC:COUNT 0 ?do
               i k <> plan run i VEC:AT PLACE-ITEM @ o ITEMS-HOLD? and if k os i VEC:AT ! then
            loop
            drop true
         else -1 os k VEC:AT ! then
      then
   loop
   if os NULLABLE:SOME else NULLABLE:NONE then ;

\ Takes each fetch and each item it carries, those os places, out of the
\ ranking; answers how many.
: UNRANK ( ^ranking ^VEC:vector<n> -- n )
   {: rk:^ os:^ :}
   0 os VEC:COUNT 0 ?do
      os i VEC:AT @ -1 > if rk i -RANK  -1 rk RANKING-RANKS @ i VEC:AT !  1+ then
   loop ;

\ Gives the places from at on each fetch of the run, in run order, followed
\ by the items it carries, and sets each fetch's ITEM-FETCH.
: PLACE-FETCHES ( ^VEC:vector<place> ^VEC:vector<n> n -- )
   {: run:^ os:^ at:n :}
   at run VEC:COUNT 0 ?do
      os i VEC:AT @ i = if
         {: here:n :}  i {: k:n :}
         k run here VEC:AT PLACE-SOURCE !
         here 1+ run VEC:COUNT 0 ?do
            os i VEC:AT @ k = i k <> and if
               {: next:n :} i run next VEC:AT PLACE-SOURCE ! next 1+
            then
         loop
         \ ITEM-FETCH counts at most MOST items; the run positions are native counts.
         dup here - >U16 run k VEC:AT PLACE-ITEM @ ITEM-FETCH !
      then
   loop drop ;

\ Puts items from..to, the run r joins next, walks included, in the header's
\ connected order: the one word that decides a run's order. Fetches and the
\ items they carry take no rank.
: CONNECT ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ from:n to:n r:^ :}
   to from - 2 < if exit then
   \ Gives each variable only walks name its number before vectors by it.
   to from ?do
      items i VEC:AT {: it:^ :}
      it WALK-ITEM? if plan it [: 2drop ;] EACH-VAR then
   loop
   plan WORK-ARENA {: work:^ :}
   work ARENA:MARK {: mark:n :}
   plan items from to PLACES {: run:^ :}
   plan PLAN-FANS @ NULLABLE:SOME? if plan run r items to FETCHES
   else NULLABLE:NONE then
   {: owners :}
   plan run r NEW-RANKING {: rk:^ :}
   owners MATCH nullable none OF 0 ENDOF some OF rk swap UNRANK ENDOF ;MATCH
   {: held:n :}
   run VEC:COUNT held - 0 ?do
      rk NEXT-ITEM {: k:n :}
      k run i VEC:AT PLACE-SOURCE !
      plan rk run k PICKED
   loop
   owners MATCH nullable
      none OF ENDOF
      some OF run swap run VEC:COUNT held - PLACE-FETCHES ENDOF
   ;MATCH
   run rk RANKING-SPARE REORDER  work mark ARENA:CUT ;

\ Whether no column of the item LINKS? at s.
: UNLINKED? ( ^plan ^item ^relation n -- bool ) SHARES? 0= ;

\ The first driver after item at, before to, that shares no variable
\ BOUND-NOW? or bound always by the drivers from at before it; else to.
: LINKED-END ( ^plan ^VEC:vector<item> n n ^relation -- n )
   {: plan items:^ at:n to:n r:^ :}
   plan NEW-LINKS {: s:n :}
   plan PLAN-LINKS @ {: links:^ :}
   items at VEC:AT ITEM-COLUMNS @ MATCH nullable
      none OF ENDOF
      some OF links s +LINKS ENDOF
   ;MATCH
   to at 1+ ?do
      items i VEC:AT {: x:^ :}
      x DRIVER? if
         plan x r s SHARES? 0= if i unloop exit then
         x ITEM-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF links s +LINKS ENDOF
         ;MATCH
      then
   loop to ;

\ Whether a waiting union among items from..to BINDS-HELD? driver d.
: HELD-WAITS? ( ^plan ^VEC:vector<item> n n ^item ^relation -- bool )
   {: plan items:^ from:n to:n d:^ r:^ :}
   d ITEM-HELD @ 0= if false exit then
   to from ?do
      items i VEC:AT {: x:^ :}
      x LATE-UNION? x ITEM-FOLDED @ 0= and if
         plan x d r BINDS-HELD? if true unloop exit then
      then
   loop false ;

\ The end LINKED-END finds of the stretch of drivers from at, none of which
\ but at is UNLINKED?; LATE folds first, on whether at is. A held driver
\ a waiting union binds is linked: that union folds first and binds it.
: STRETCH ( ^plan ^VEC:vector<item> n n n ^fence ^relation -- n )
   {: plan items:^ from:n at:n to:n f:^ r:^ :}
   items at VEC:AT {: d:^ :}
   plan d r plan NEW-LINKS UNLINKED? plan items from to d r HELD-WAITS? 0= and
   if d FOLD-ON-UNLINKED else d FOLD-ON-LINKED then {: input :}
   plan items from to input f r LATE
   plan items at to r LINKED-END ;

\ Sets the union item's ITEM-READS, one per source for it and each rows union
\ joined into its chain, and counts those past its first source's.
: +UNION-READS ( ^plan ^item -- )
   {: plan it:^ :}
   1 it ITEM-JOINED @ begin dup MATCH nullable
      none OF false ENDOF
      some OF nip swap 1+ swap ITEM-JOINED @ true ENDOF
   ;MATCH while repeat drop {: per:n :}
   plan it ORIGIN-COUNT {: n:n :}
   n per * it ITEM-READS !
   plan n 1- per * COUNT-READS ;

\ The walk whose pairs the level under the top compiles.
: STEPS-WALK ( ^plan -- nullable<walk> ) UNDER-LEVEL LEVEL-WALK @ ;

\ Whether branch bindings bs bind var always to a term terms lacks, which
\ joins it; the terms outlive the branch.
: UNSHARED? ( ^VEC:vector<binding> n ^n -- bool )
   {: bs:^ var:n terms:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT {: x:^ :}
   x BINDING-SHAPE @ KNOWN <> x BINDING-ALWAYS? 0= or if false exit then
   x BINDING-TERM @ {: t:str :}
   terms t MAP:HAS? if false exit then
   0 terms t MAP:SET true ;

\ A GROUP BY variable and the terms a union's branches so far bind it to,
\ while UNSHARED? holds of each; terms is NULL-PTR after.
STRUCTURE unshared DERIVE addr FIELD var n FIELD terms ^n ;STRUCTURE

\ Drops each variable of xs that UNSHARED? does not hold of in branch
\ bindings bs.
: +UNSHARED ( ^VEC:vector<unshared> ^VEC:vector<binding> -- )
   {: xs:^ bs:^ :}
   xs VEC:COUNT 0 ?do
      xs i VEC:AT {: x:^ :} x UNSHARED-TERMS @ {: terms:^ :}
      terms NULL-PTR <> if
         bs x UNSHARED-VAR @ terms UNSHARED? 0=
         if NULL-PTR x UNSHARED-TERMS ! then
      then
   loop ;

\ The binding of var in bs where its shape is native, else NULL-PTR.
: NATIVE-OF ( ^VEC:vector<binding> n -- ^binding )
   {: bs:^ var:n :}
   bs var FIND-VAR {: k:n :}
   k 0< if NULL-PTR exit then
   bs k VEC:AT {: b:^ :}
   b BINDING-SHAPE @ -1 > if b else NULL-PTR then ;

: KEY-GROUPS? ( ^binding -- bool ) BINDING-KEY@ LOOKUP-OF NULLABLE:SOME? ;

\ Whether bs binds var natively by a key with a `lookup`.
: LOOKUP-VAR? ( ^VEC:vector<binding> n -- bool )
   NATIVE-OF dup NULL-PTR <> if KEY-GROUPS? else drop false then ;

\ Whether branch bindings bs bind a variable of xs natively by a key with a
\ `lookup`.
: LOOKUP-IN? ( ^VEC:vector<unshared> ^VEC:vector<binding> -- bool )
   {: xs:^ bs:^ :}
   xs VEC:COUNT 0 ?do
      bs xs i VEC:AT UNSHARED-VAR @ LOOKUP-VAR?
      if true unloop exit then
   loop false ;

\ Folds branch bindings bs, number k, of the union item into its probes
\ and its columns cols, and, unless xs is NULL-PTR, into xs and the item's
\ `lookup`.
: +BRANCH-OF ( n ^VEC:vector<binding> ^plan ^item ^VEC:vector<binding>
      ^VEC:vector<unshared> -- )
   {: k:n bs:^ plan it:^ cols:^ xs:^ :}
   plan it bs +PROBES
   plan cols k 0= plan IN-STEPS? 0= bs plan TEXTS +BRANCH-COLUMNS
   xs NULL-PTR <> if
      xs bs +UNSHARED
      xs bs LOOKUP-IN? if true it ITEM-LOOKUP ! then
   then ;

\ Where the item is read by branch and its group is a select's WHERE, which
\ alone groups its branches, that select's GROUP BY variables; else NULL-PTR.
: NEW-UNSHARED ( ^plan ^item -- ^VEC:vector<unshared> )
   {: plan it:^ :}
   it ITEM-BRANCHES @ NULLABLE:SOME? 0= if NULL-PTR exit then
   plan UNDER-LEVEL LEVEL-QUERY {: query:n :}
   query 0= if NULL-PTR exit then
   plan TREE {: state :}
   state query GROUP-BY-NODE {: grouping:n :}
   grouping 0= if NULL-PTR exit then
   plan WORK-ARENA {: work:^ :} plan it ORIGIN-COUNT 2 * {: cap:n :}
   plan PLAN-STRINGS INTERNS-KEY {: k0:n k1:n :}
   plan WORK-AL 0 [type] unshared VEC:NEW {: xs:^ :}
   state grouping NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: e:n :}
      state e NODE-K N-VAR = if
         xs VEC:PUSH {: x:^ :} plan e VAR x UNSHARED-VAR !
         \ One term per branch fills it half at most.
         work ARENA:ALLOCATOR cap >COUNT k0 k1 MAP:IN-KEYED
         x UNSHARED-TERMS !
      then state list NODE-B@
   repeat drop
   xs VEC:COUNT 0= if NULL-PTR else xs then ;

\ Folds the union item's probes, its columns into cols and a one-pass walk's
\ roots; read by branch, it records which GROUP BY variables are apart.
: UNION-COLUMNS ( ^plan ^item ^VEC:vector<binding> -- )
   {: plan it:^ cols:^ :}
   plan it BRANCHES-READ? if plan STEPS-WALK else NULLABLE:NONE then {: w :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   w MATCH nullable
      none OF s" " ENDOF
      some OF plan swap HELD-SEED ENDOF
   ;MATCH {: t:str :}
   plan it NEW-UNSHARED {: xs:^ :}
   plan it [: w MATCH nullable
         none OF ENDOF
         some OF >r 2dup plan r> t +WALK-ROOTS ENDOF
      ;MATCH
      plan it cols xs +BRANCH-OF false ;] ANY-BINDINGS drop
   plan cols END-COLUMNS
   xs NULL-PTR <> if
      plan AL 0 [type] n VEC:NEW {: ap:^ :} ap NULLABLE:SOME it ITEM-APART !
      xs VEC:COUNT 0 ?do
         xs i VEC:AT {: x:^ :}
         x UNSHARED-TERMS @ NULL-PTR <> if x UNSHARED-VAR @ ap VEC:PUSH ! then
      loop
   then
   work mark ARENA:CUT ;

\ Counts the union item's reads and folds its probes and columns, giving it
\ branches built from it where a step after its fold reads them.
: UNION-START ( ^plan ^item -- )
   {: plan it:^ :}
   plan PLAN-COLLECTED @ it ITEM-COLLECTED !
   plan it +UNION-READS
   plan AL 0 [type] probe VEC:NEW NULLABLE:SOME it ITEM-PROBES !
   plan it BRANCHES-READ? if
      plan AL it BRANCH-SOURCE-ITEM NEW-BRANCHES
      NULLABLE:SOME it ITEM-BRANCHES !
   then
   plan AL 0 BINDINGS-IN {: cols:^ :} cols NULLABLE:SOME it ITEM-UNION-COLUMNS !
   plan it cols UNION-COLUMNS ;

\ Joins fetch item at, the drivers before index end joining this r, into a
\ fence of f's of its own, then the items it carries not yet folded; f's
\ group stays open.
: FETCH-STEP ( ^plan ^VEC:vector<item> n n ^fence ^relation -- )
   {: plan items:^ at:n end:n f:^ r:^ :}
   items at VEC:AT {: it:^ :}
   plan f r CLOSE-INNER
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ if plan it LOOKUPS-OF else NULLABLE:NONE
   then {: l:nullable<lookups> :}
   plan it f r l 1 OPEN-FOR {: g:^ k:n :}
   plan items at end l LOOKUPS>READER k g JOIN-STEP
   work mark ARENA:CUT
   it NULLABLE:SOME f FENCE-LAST !  true it ITEM-FOLDED !
   at it ITEM-FETCH @ + at 1+ ?do
      items i VEC:AT {: c:^ :}
      c ITEM-FOLDED @ 0= if
         plan c AT-ITEM
         c ITEM-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF {: cols:^ :}
               c LATE-UNION? if
                  plan c c GROUP-BRANCHES cols f r LAST-UNION-OTHER false
                  JOIN-UNION plan r rot KEEP-BODY
               else c ITEM-KIND @ KIND-TRIPLE KIND-EQ if
                  plan items i end f r FENCE-STEP
               else
                  plan items i end NULLABLE:NONE -1 plan c f r FENCE-FOR
                  JOIN-STEP
               then then
            ENDOF
         ;MATCH
         c NULLABLE:SOME f FENCE-LAST !  true c ITEM-FOLDED !
      then
   loop
   plan f r CLOSE-INNER ;

\ Folds the joined items from..to: LATE before each driver that starts a
\ stretch, one UNLINKED? or a held item a waiting union binds, and at end; a
\ fence closes before either.
: FOLD-JOINED ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ from:n to:n r:^ :}
   plan PLAN-NODE @ {: was:n :}
   plan NEW-FENCE {: f:^ :}
   \ The loop carries the end of the stretch the drivers are in.
   from to from ?do
      items i VEC:AT {: it:^ :}
      it DRIVER? if
         plan it AT-ITEM
         dup i > 0= plan items from to it r HELD-WAITS? or if
            drop plan f r CLOSE-FENCE plan items from i to f r STRETCH
         then
         dup {: end:n :}
         it ITEM-FETCH @ 0<> if plan items i end f r FETCH-STEP else
            it ITEM-KIND @ KIND-TRIPLE KIND-EQ if
               plan items i end f r FENCE-STEP
            else
               plan items i end NULLABLE:NONE -1 plan it f r FENCE-FOR
               JOIN-STEP
            then
            it NULLABLE:SOME f FENCE-LAST !  true it ITEM-FOLDED !
         then
      then
   loop drop
   was plan PLAN-NODE !
   plan f r CLOSE-FENCE
   plan items from to FOLD-ON-END f r LATE ;

\ The first item after index at, before to, that is a walk where at's is
\ not, or the reverse; else to.
: ALIKE-END ( ^VEC:vector<item> n n -- n )
   {: items:^ at:n to:n :}
   items at VEC:AT WALK-ITEM? {: walk:bool :}
   to at 1+ ?do
      items i VEC:AT WALK-ITEM? walk xor if i unloop exit then
   loop to ;

\ Whether the item is a grouped sub-SELECT, live and not volatile, that
\ reads no outer row.
: MEMBER-SHAPED? ( ^plan ^item -- bool )
   {: plan g:^ :}
   g ITEM-KIND @ KIND-TABLE KIND-EQ 0= if false exit then
   plan TREE g ITEM-NODE @ {: state node:n :}
   state node NODE-K N-SELECT <> if false exit then
   g LIVE-COUNT 0= state node VOLATILE? or if false exit then
   plan node GROUPS? 0= if false exit then
   g ITEM-COLUMNS @ MATCH nullable
      none OF false ENDOF
      some OF plan swap OUTER-BINDS? 0= ENDOF
   ;MATCH ;

\ Whether run item x binds var always.
: BINDS-VAR? ( ^plan ^item n -- bool )
   {: plan x:^ var:n :}
   x WALK-ITEM? if plan x var ITEMS-HOLD? exit then
   x ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols var FIND-VAR {: k:n :}
   k -1 > if cols k VEC:AT BINDING-ALWAYS? else false then ;

\ Whether an item of from..to but g binds var always, and is no
\ MEMBER-SHAPED? one where shaped is set; else whether it holds var.
: OTHER-HOLDS? ( ^plan ^item ^VEC:vector<item> n n n bool -- bool )
   {: plan g:^ items:^ from:n to:n var:n shaped:bool :}
   to from ?do
      items i VEC:AT {: x:^ :}
      x g <> if
         shaped if
            plan x MEMBER-SHAPED? 0= if plan x var BINDS-VAR? else false then
         else plan x var ITEMS-HOLD? then
         if true unloop exit then
      then
   loop false ;

\ Whether FILTER expression e may compile over G's columns cols alone: it
\ reads no other variable, calls nothing volatile and no EXISTS.
: MOVABLE? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan cols:^ e:n :}
   plan TREE {: state :}
   state e VOLATILE? if false exit then
   false state e [: EXISTS-LEAF ;] WALK if false exit then
   plan e [: cols swap FIND-VAR 0< ;] READS-ANY? 0= ;

\ Whether each group FILTER reading var is MOVABLE? over cols.
: FILTERS-MOVE? ( ^plan ^VEC:vector<binding> n -- bool )
   {: plan cols:^ var:n :}
   plan GROUP-FILTERS MATCH nullable none OF true exit ENDOF some OF ENDOF
   ;MATCH {: fs:^ :}
   fs VEC:COUNT 0 ?do
      plan TREE fs i VEC:AT @ NODE-A@ {: e:n :}
      plan e [: var = ;] READS-ANY? if
         plan cols e MOVABLE? 0= if false unloop exit then
      then
   loop true ;

\ Whether g of the run from..to is the header's hashed item: each column a
\ key or g's alone, one key at least.
: MEMBERSHIP? ( ^plan ^item ^VEC:vector<item> n n ^relation -- bool )
   {: plan g:^ items:^ from:n to:n r:^ :}
   plan g MEMBER-SHAPED? 0= if false exit then
   g ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   false cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :} c BINDING-VAR @ {: var:n :}
      c BINDING-ALWAYS? if
         plan r var BOUND-NOW?
         plan g items from to var true OTHER-HOLDS? or
      else false then
      if drop true else
         plan g items from to var false OTHER-HOLDS?
         plan r items to var READ-OUTSIDE? or
         plan cols var FILTERS-MOVE? 0= or
         if drop false unloop exit then
      then
   loop ;

\ Gives the places from p on, in run order, the items whose mark is want.
: +SOURCES ( ^VEC:vector<place> ^VEC:vector<bool> bool n -- n )
   {: run:^ ms:^ want:bool p:n :}
   p ms VEC:COUNT 0 ?do
      ms i VEC:AT @ want xor 0= if
         i over run swap VEC:AT PLACE-SOURCE ! 1+
      then
   loop ;

\ Moves the run's MEMBERSHIP? items, in written order, to its end; answers
\ where they start, to for none.
: MEMBERS-LAST ( ^plan ^VEC:vector<item> n n ^relation -- n )
   {: plan items:^ from:n to:n r:^ :}
   plan PER-ROW? 0= if to exit then
   false to from ?do plan items i VEC:AT MEMBER-SHAPED? or loop
   0= if to exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL to from - [type] bool VEC:NEW-N {: ms:^ :}
   0 to from ?do
      plan items i VEC:AT items from to r MEMBERSHIP?
      dup ms i from - VEC:AT ! if 1+ then
   loop {: count:n :}
   count 0<> if
      plan items from to PLACES {: run:^ :}
      run ms true  run ms false 0 +SOURCES  +SOURCES drop
      run plan WORK-AL [type] item ALLOC:NEW REORDER
   then
   work mark ARENA:CUT to count - ;

\ The group FILTERs reading a column of gs that bs does not bind, in the
\ work arena, taken out of GROUP-FILTERS.
: MOVED-FILTERS ( ^plan ^VEC:vector<binding> ^VEC:vector<binding>
      -- nullable<VEC:vector<n>> )
   {: plan bs:^ gs:^ :}
   plan GROUP-FILTERS MATCH nullable none OF NULLABLE:NONE exit ENDOF
      some OF ENDOF
   ;MATCH {: fs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: moved:^ :}
   0 fs VEC:COUNT 0 ?do
      fs i VEC:AT @ {: f:n :}
      plan plan TREE f NODE-A@
      [: dup gs swap FIND-VAR -1 > swap bs swap FIND-VAR 0< and ;] READS-ANY?
      if f moved VEC:PUSH ! else f over fs swap VEC:AT ! 1+ then
   loop fs swap VEC:RESIZE-N  moved NULLABLE:SOME ;

\ Tests MEMBERSHIP? item g's keys in r's WHERE by one hash, as the header
\ says, or joins g where a key pair is not KEYS-PLAIN?.
: MEMBER-STEP ( ^plan ^VEC:vector<item> n ^relation -- )
   {: plan items:^ at:n r:^ :}
   items at VEC:AT {: g:^ :}
   plan g AT-ITEM  true g ITEM-FOLDED !
   g ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs cols KEYS-PLAIN? 0= if
      plan items at cols r plan g SUB-SELECT? TABLE-STEP exit
   then
   plan NEXT-ALIAS {: alias:str :}  plan alias cols ALIASED {: gs:^ :}
   plan NEW-CLAUSE {: where:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan gs plan bs gs MOVED-FILTERS s" " where +FILTERS
   work mark ARENA:CUT
   plan NEW-SQL {: t:^ :}
   t s" (SELECT " +SQL plan t bs gs true +MEMBER-KEYS t s"  FROM " +SQL
   g ITEM-TABLE @ t alias +AS-OF plan t where +WHERE t s" )" +SQL
   g ITEM-HOISTED @ plan TREE g ITEM-NODE @ SLICED? or
   if t else plan t THROUGH-CTE then {: body:^ :}
   plan bs gs body r +KEYS-IN ;

\ Folds the run from..to in connected order once its rows unions are joined
\ and its unions started, its MEMBERSHIP? items last.
: RUN ( ^plan ^VEC:vector<item> n n ^relation -- )
   {: plan items:^ from:n to:n r:^ :}
   plan PLAN-NODE @ {: was:n :}
   plan items from to r MEMBERS-LAST {: last:n :}
   plan items from last r CONNECT
   plan items from last JOIN-ROWS
   last from ?do
      items i VEC:AT {: it:^ :}
      it ITEM-KIND @ KIND-UNION KIND-EQ it ITEM-FOLDED @ 0= and if
         plan it AT-ITEM  plan it UNION-START
      then
   loop
   was plan PLAN-NODE !
   from begin dup last < while
      {: at:n :}
      items at last ALIKE-END {: end:n :}
      items at VEC:AT WALK-ITEM? if plan items at end last r WALKS
      else plan items at end r FOLD-JOINED then end
   repeat drop
   last to < if
      plan PLAN-NODE @
      to last ?do plan items i r MEMBER-STEP loop
      plan PLAN-NODE !
   then
   plan r ROWS-MET? r RELATION-MET!
   plan r UNSUBSTITUTE ;

\ Folds the OPTIONAL's group g's unfolded triple x, then the OPTIONALs
\ after it, under none of the enclosing group's FILTERs.
: FOLD-TRIPLE ( ^plan ^item ^relation ^item -- )
   {: plan it:^ g:^ x:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 1 [type] item VEC:NEW {: one:^ :}
   x one 0 VEC:AT COPY-ITEM
   plan PLAN-COLLECTED @ {: outer :}
   it ITEM-FILTERS @ plan PLAN-COLLECTED !
   plan one 0 1 g RUN
   g RELATION-TRAIL @ MATCH nullable
      none OF ENDOF
      some OF plan swap g FOLD-TRAIL ENDOF
   ;MATCH
   outer plan PLAN-COLLECTED !
   work mark ARENA:CUT ;

\ Copies into g r's binding of the subject of keyed triple x, read by rd,
\ where the subject is KEY-SLOT? and the binding always bound and by key.
: SEED-PART ( ^plan ^reader ^item ^relation ^relation -- )
   {: plan rd:^ x:^ g:^ r:^ :}
   plan rd 0 KEY-SLOT? 0= if exit then
   x 0 ITEM-PART {: node:n :}
   plan TREE node NODE-K N-VAR <> if exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs plan node VAR FIND-PLACE {: at:n :}
   at 0< if exit then
   bs at VEC:AT {: b:^ :}
   b BINDING-ALWAYS? b BINDING-BY-KEY? and 0= if exit then
   b g RELATION-BINDINGS @ COPY-BINDING ;

\ Seeds g, whose keyed triple is x, with r's binding of the subject
\ KEY-FENCE keys x's read by.
: SEED-KEY ( ^plan ^item ^relation ^relation -- )
   {: plan x:^ g:^ r:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan x LIVE-RECS MATCH nullable
      none OF ENDOF
      some OF {: recs:^ :}
         plan x recs READER-OF {: rd:^ :} plan rd x g r SEED-PART
      ENDOF
   ;MATCH work mark ARENA:CUT ;

\ Folds the OPTIONAL's group g where it is unfolded or keyed, a keyed one
\ seeded from r, and makes the item that group as it is; answers its
\ columns.
: FOLD-UNFOLDED ( ^plan ^item ^relation ^relation -- ^VEC:vector<binding> )
   {: plan it:^ g:^ r:^ :}
   g RELATION-TRIPLE @ MATCH held-triple
      none OF ENDOF
      lone OF drop ENDOF
      unfolded OF {: x:^ :} plan it g x FOLD-TRIPLE ENDOF
      keyed OF {: x:^ :} plan x g r SEED-KEY  plan it g x FOLD-TRIPLE ENDOF
   ;MATCH
   g it AS-IS! {: cols:^ :}
   g RELATION-PARENS? if plan g JOINED-TABLE it ITEM-TABLE ! then
   g FOLDED-TRIPLE g RELATION-TRIPLE !  NULLABLE:NONE it ITEM-UNFOLDED ! cols ;

: SET-ASIDE ( ^plan ^VEC:vector<^item> -- )
   {: plan ss:^ :}
   plan PLAN-AFTER-SLICE @ {: late:^ :}
   ss VEC:COUNT 0 ?do ss i VEC:AT @ late VEC:PUSH ! loop ;

\ Whether the unfolded OPTIONALs hold any OPTIONAL after their triple, which
\ may extend a solution by more than one row.
: ANY-TRAIL? ( ^VEC:vector<^item> -- bool )
   {: ss:^ :}
   ss VEC:COUNT 0 ?do
      ss i VEC:AT @ UNFOLDED-TRAIL NULLABLE:SOME? if true unloop exit then
   loop false ;

\ Whether the OPTIONAL, placed as one table, opens a fence of r's; never
\ for one PostgreSQL scans whole or whose group holds a UNION, nor in an
\ OPTIONAL's group folded where it compiles, unfolded or as a trail.
: FENCED-OPTIONAL? ( ^plan ^item ^relation -- bool )
   {: plan it:^ r:^ :}
   it ITEM-WHOLE @ if false exit then
   plan TREE it ITEM-NODE @ N-UNION GROUP-HOLDS? if false exit then
   plan TOP-LEVEL LEVEL-NODE @ plan PLAN-OPTIONAL @ = if false exit then
   plan PLAN-UNFOLDING @ MATCH nullable
      none OF ENDOF
      some OF r = if false exit then ENDOF
   ;MATCH
   plan it r BY-BRANCH? if false exit then
   r RELATION-TABLES @ 1+ WIDEST-WINDOW > ;

\ Whether item x, placed as one table, joins OPTIONALs' fence g; never a
\ carrier, whose steps the machine places one by one.
: JOINS-FENCE? ( ^plan ^item ^relation -- bool )
   {: plan x:^ g:^ :}
   x ITEM-KIND @ KIND-OPTIONAL KIND-EQ 0= if false exit then
   x ITEM-WHOLE @ if false exit then
   plan TREE x ITEM-NODE @ N-UNION GROUP-HOLDS? if false exit then
   x ITEM-TRAIL @ NULLABLE:SOME? if false exit then
   x ITEM-COLUMNS @ NULLABLE:SOME? 0= if false exit then
   plan x g BY-BRANCH? if false exit then
   g RELATION-TABLES @ 1+ FENCE-TABLES > 0= ;

\ An OPTIONALs' fence of r that OPTIONAL it opens, OPEN-FENCE's with copies
\ of r's bindings, which an OPTIONAL's ON and FILTERs read, and one empty row
\ as its FROM, no table and no read.
: OPTIONALS-FENCE ( ^plan ^item ^fence ^relation -- ^relation )
   {: plan it:^ f:^ r:^ :}
   plan it f r 1 OPEN-FENCE {: g:^ :}
   r RELATION-BINDINGS @ {: rs:^ :}  g RELATION-BINDINGS @ {: gs:^ :}
   rs VEC:COUNT 0 ?do rs i VEC:AT gs COPY-BINDING loop
   plan TEXTS s" (SELECT)" TEXT-REL g RELATION-FROM @ plan NAMING-ALIAS +AS-OF g ;

\ The relation OPTIONAL it joins, r or f's fence by the header's machine.
: OPTIONAL-FENCE ( ^plan ^item ^fence ^relation -- ^relation )
   {: plan it:^ f:^ r:^ :}
   f FENCE-OPEN @ MATCH nullable
      none OF ENDOF
      some OF OPEN-FENCE-REL @ {: g:^ :}
         plan it g JOINS-FENCE? if g exit then
         plan f r CLOSE-FENCE
      ENDOF
   ;MATCH
   plan it r FENCED-OPTIONAL? if plan it f r OPTIONALS-FENCE else r then ;

\ Marks always each binding of bs of a variable of us, its head's columns,
\ that bs binds maybe; answers their variables, in the work arena.
: MARK-ALWAYS ( ^plan ^VEC:vector<n> ^VEC:vector<binding> -- ^VEC:vector<n> )
   {: plan us:^ bs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: vs:^ :}
   us VEC:COUNT 0 ?do
      us i VEC:AT @ {: var:n :} bs var FIND-VAR {: k:n :}
      k -1 > if
         bs k VEC:AT {: b:^ :}
         b BINDING-ALWAYS? 0= if
            true b BINDING-ALWAYS!  var vs VEC:PUSH !
         then
      then
   loop vs ;

\ A copy of bs's binding of variable g, which the step's columns grow bs
\ past, in the work arena; none for -1 or where bs binds none.
: GUARD-OF ( ^plan ^VEC:vector<binding> n -- nullable<binding> )
   {: plan bs:^ g:n :}
   g 0< if NULLABLE:NONE exit then
   bs g FIND-VAR {: k:n :}
   k 0< if NULLABLE:NONE exit then
   plan WORK-AL 1 BINDINGS-IN {: one:^ :}
   bs k VEC:AT one COPY-BINDING  one 0 VEC:AT NULLABLE:SOME ;

\ Pushes to vs the variable of each column of cols bs lacks, spread or
\ unspread as spread says.
: +NEW-VARS ( ^VEC:vector<binding> ^VEC:vector<binding> bool ^VEC:vector<n>
      -- )
   {: cols:^ bs:^ spread:bool vs:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      bs c BINDING-VAR @ FIND-VAR 0<
      c BINDING-SPREAD @ NULLABLE:SOME? spread xor 0= and
      if c BINDING-VAR @ vs VEC:PUSH ! then
   loop ;

\ Joins step x where the machine places it, ON also guard g (-1: none) bound,
\ us marked always, after the items in joined, then pushes x to joined;
\ answers, in work, x's column variables and those s lacked.
: CHAIN-STEP ( ^plan ^item ^VEC:vector<n> n ^fence ^relation
      ^VEC:vector<item> -- ^VEC:vector<n> ^VEC:vector<n> )
   {: plan x:^ us:^ g:n f:^ r:^ joined:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: xs:^ :}
   plan WORK-AL 0 [type] n VEC:NEW {: new:^ :}
   x ITEM-COLUMNS @ MATCH nullable
      \ An OPTIONAL that binds nothing joins nothing, as in FOLD.
      none OF xs new exit ENDOF
      some OF ENDOF
   ;MATCH {: cols:^ :}
   plan x f r OPTIONAL-FENCE {: s:^ :}
   s RELATION-BINDINGS @ {: bs:^ :}
   \ OPTIONAL-LEFT may consume cols and replace s's bindings, so the variables
   \ are read before it and the marks cleared on s's bindings after it.
   cols VEC:COUNT 0 ?do cols i VEC:AT BINDING-VAR @ xs VEC:PUSH ! loop
   cols bs false new +NEW-VARS  cols bs true new +NEW-VARS
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan us bs MARK-ALWAYS {: vs:^ :}
   plan x joined NULLABLE:SOME joined VEC:COUNT cols s  plan bs g GUARD-OF
   OPTIONAL-LEFT  x @ joined VEC:PUSH !
   s RELATION-BINDINGS @ {: after:^ :}
   vs VEC:COUNT 0 ?do
      after dup vs i VEC:AT @ FIND-VAR VEC:AT false swap BINDING-ALWAYS!
   loop
   work mark ARENA:CUT
   x NULLABLE:SOME f FENCE-LAST !  xs new ;

\ Part p's guard among new, its head's new variables, unspread first: -1
\ where p binds one always or there is none, else the first.
: PART-GUARD ( ^plan ^item ^VEC:vector<n> -- n )
   {: plan p:^ new:^ :}
   new VEC:COUNT 0= if -1 exit then
   p ITEM-COLUMNS @ MATCH nullable
      none OF -1 exit ENDOF
      some OF {: ps:^ :}
         new VEC:COUNT 0 ?do
            plan ps new i VEC:AT @ BINDS-ALWAYS? if -1 unloop exit then
         loop
      ENDOF
   ;MATCH
   new 0 VEC:AT @ ;

\ Joins it, a carrier or a plain part under head variables us and guard g
\ (-1: none), to r a step at a time in the file header's pre-order, each
\ step through CHAIN-STEP with joined.
: CHAIN-JOIN ( ^plan ^item ^VEC:vector<n> n ^fence ^relation
      ^VEC:vector<item> -- )
   {: plan it:^ us:^ g:n f:^ r:^ joined:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   it ITEM-TRAIL @ MATCH nullable
      none OF plan it us g f r joined CHAIN-STEP 2drop ENDOF
      some OF {: xs:^ :}
         plan xs 0 VEC:AT us g f r joined CHAIN-STEP {: hs:^ new:^ :}
         xs VEC:COUNT 1 ?do
            xs i VEC:AT {: p:^ :}
            plan p hs plan p new PART-GUARD f r joined RECURSE
         loop
      ENDOF
   ;MATCH work mark ARENA:CUT ;

\ How many steps CHAIN-JOIN joins of it: its trail's head and each part's.
: CHAIN-STEPS ( ^item -- n )
   {: it:^ :}
   it ITEM-TRAIL @ MATCH nullable
      none OF 1 ENDOF
      some OF {: xs:^ :}
         1 xs VEC:COUNT 1 ?do xs i VEC:AT RECURSE + loop
      ENDOF
   ;MATCH ;

\ LeftJoin of carrier it at items, its steps placed by a fence machine of
\ their own, each compiled after items[0..at) and the steps joined before it.
: FOLD-CHAIN ( ^plan ^VEC:vector<item> n ^relation -- )
   {: plan items:^ at:n r:^ :}
   items at VEC:AT {: it:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan NEW-FENCE {: f:^ :}
   \ Room for every step: a push that moved the block would leave it in what
   \ CHAIN-JOIN's and CHAIN-STEP's cuts free.
   plan WORK-AL 0 [type] item VEC:NEW {: joined:^ :}
   joined at it CHAIN-STEPS + VEC:RESERVE-N
   at 0 ?do items i VEC:AT @ joined VEC:PUSH ! loop
   plan it  plan WORK-AL 0 [type] n VEC:NEW  -1 f r joined CHAIN-JOIN
   true it ITEM-FOLDED !  plan f r CLOSE-FENCE  work mark ARENA:CUT ;

\ Whether r joined the OPTIONAL at; one set aside, where slice and none of
\ those that share its row is ANY-TRAIL?, joins after the slice, with them.
: FOLD-OPTIONAL ( ^plan ^VEC:vector<item> n ^VEC:vector<binding> ^relation
      bool -- bool )
   {: plan items:^ at:n cols:^ r:^ slice:bool :}
   items at VEC:AT {: it:^ :}
   it ITEM-FOLDED @ if true exit then
   plan it SET-ASIDE? if false exit then
   it ITEM-TRAIL @ NULLABLE:SOME? if plan items at r FOLD-CHAIN true exit then
   it ITEM-UNFOLDED @ {: unfolded:nullable<relation> :}
   it UNFOLDED-TRIPLE MATCH nullable
      none OF ENDOF
      some OF {: x:^ :} plan it x r ROW-OPTIONAL if true exit then ENDOF
   ;MATCH
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan items at r SHARERS {: ss:^ :}
   slice unfolded NULLABLE:SOME? if ss ANY-TRAIL? 0= else true then and
   {: may:bool :}
   ss VEC:COUNT 1 = if
      unfolded MATCH nullable
         none OF cols ENDOF
         some OF plan it rot r FOLD-UNFOLDED ENDOF
      ;MATCH
   else cols then {: joined:^ :}
   may if plan ss r ALL-AFTER-SLICE? else false then {: late:bool :}
   late if plan ss SET-ASIDE then
   work mark ARENA:CUT
   late if false exit then
   work ARENA:MARK {: kept:n :}
   plan NEW-FENCE {: f:^ :}
   plan it f r OPTIONAL-FENCE {: g:^ :}
   g r = if
      work kept ARENA:CUT  plan it items NULLABLE:SOME at joined r OPTIONAL-JOIN
      true exit
   then
   plan it items NULLABLE:SOME at joined g OPTIONAL-JOIN
   true it ITEM-FOLDED !  it NULLABLE:SOME f FENCE-LAST !
   items VEC:COUNT at 1+ ?do
      items i VEC:AT {: x:^ :}
      plan x g JOINS-FENCE? 0= if leave then
      x ITEM-COLUMNS @ MATCH nullable
         none OF false ENDOF
         some OF {: xs:^ :} plan items i xs g slice RECURSE ENDOF
      ;MATCH if true x ITEM-FOLDED !  x NULLABLE:SOME f FENCE-LAST ! then
   loop
   plan f r CLOSE-FENCE  work kept ARENA:CUT true ;

: INSTALL-FOLD ( -- )
   ['] FOLD-OPTIONAL is TRAIL-OPTIONAL ['] FILTERED-COPY is ROW-LAST ;

INSTALL-FOLD

\ Whether r joined item at.
: FOLD ( ^plan ^VEC:vector<item> n ^relation ^VEC:vector<n> ^extension
      -- bool )
   {: plan items:^ at:n r:^ filters:^ ext:^ :}
   items at VEC:AT {: it:^ :}
   it ITEM-KIND @ {: k:kind :}
   k KIND-MINUS KIND-EQ if plan items at r MINUS-STEP true exit then
   it ITEM-COLUMNS @ MATCH nullable
      \ Path and bind items have no columns.
      none OF
         k KIND-BIND KIND-EQ if
            plan it r it ITEM-NODE @ filters ext +ALIAS
         then
      ENDOF
      some OF {: cols:^ :}
         k KIND-OPTIONAL KIND-EQ if
            plan items at cols r true FOLD-OPTIONAL exit
         then
      ENDOF
   ;MATCH true ;

\ CLOSE-ASKED for the run whose item end - 1 folded last, if any did.
: CLOSE-RUN-ASKED ( ^plan ^VEC:vector<item> n ^relation ^VEC:vector<n>
      ^extension -- )
   {: plan items:^ end:n r:^ filters:^ ext:^ :}
   end 0= if exit then
   plan items end 1- VEC:AT r filters ext CLOSE-ASKED ;

\ Folds the items run by run: joins commute, but a left join, minus or Extend
\ reads the solutions so far; a lateral closes before more joins, a stand after.
: FOLD-ALL ( ^plan ^VEC:vector<item> ^relation ^VEC:vector<n>
      -- )
   {: plan items:^ r:^ filters:^ :}
   plan PLAN-FOLDING @ {: saved:folding :}
   r FOLDING-JOINING plan PLAN-FOLDING !
   plan PLAN-NODE @ {: was:n :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan r NEW-EXTENSION {: ext:^ :}
   0 items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      plan it UNION? if KIND-UNION it ITEM-KIND ! then
      it JOINED-ITEM? 0= it WALK-ITEM? 0= and if
         it ITEM-KIND @ KIND-BIND KIND-EQ 0= over i <> or {: ends:bool :}
         ends if
            \ A pending volatile table follows the BIND folded last.
            ext VOLATILE-PENDING? if
               dup 1- items swap VEC:AT plan swap r 0 ext false CLOSE-VOLATILE
            then
            plan r ext CLOSE-LATERAL
            ext JOIN-MADE
         then
         plan items rot i r RUN
         ends if plan items i r filters ext CLOSE-RUN-ASKED then
         plan it AT-ITEM
         plan items i r filters ext FOLD it ITEM-FOLDED !
         was plan PLAN-NODE !  i 1+
      then
   loop
   ext VOLATILE-PENDING? if
      dup 1- items swap VEC:AT plan swap r 0 ext false CLOSE-VOLATILE
   then
   plan r ext CLOSE-LATERAL
   plan items rot items VEC:COUNT r RUN
   plan items items VEC:COUNT r filters ext CLOSE-RUN-ASKED
   plan PLAN-FOLDING @ MATCH folding
      outside OF ENDOF
      joining OF drop ENDOF
      indexed OF nip {: x:^ :} plan x NULLABLE:SOME END-FINDER ENDOF
   ;MATCH saved plan PLAN-FOLDING !
   work mark ARENA:CUT ;

\ r's solutions are a union's when r folded that one joined item alone.
: KEEP-BRANCHES ( ^VEC:vector<item> ^relation -- )
   {: items:^ r:^ :}
   items VEC:COUNT 1 <> if exit then
   items 0 VEC:AT {: it:^ :}
   it JOINED-ITEM? if it ITEM-BRANCHES @ r RELATION-BRANCHES ! then ;

\ Ends the group's union region, unless r keeps the branches it holds: then
\ it lasts as r does, with the region r is in, or the compile at the top.
: END-UNIONS ( ^plan ^relation -- )
   {: plan r:^ :}
   plan PLAN-UNIONS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: u:^ :}
   r RELATION-BRANCHES @ MATCH nullable
      none OF u END-REGION exit ENDOF
      some OF drop ENDOF
   ;MATCH
   plan PLAN-REGION @ MATCH nullable
      none OF ENDOF
      some OF u swap ADOPT-REGION ENDOF
   ;MATCH ;

\ The items' one item where it is a triple.
: LONE-TRIPLE ( ^VEC:vector<item> -- nullable<item> )
   {: items:^ :}
   items VEC:COUNT 1 <> if NULLABLE:NONE exit then
   items 0 VEC:AT {: it:^ :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ
   if it NULLABLE:SOME else NULLABLE:NONE then ;

\ Whether two or more items hold a fence: a union that is no rows union, as
\ none of them reads its branches, or an OPTIONAL that joins by branch.
: FENCED? ( ^plan ^VEC:vector<item> -- bool )
   {: plan items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: it:^ :}
      plan it UNION? if plan it ROWS-SOURCES? 0= else
         it ITEM-KIND @ KIND-OPTIONAL KIND-EQ
         if plan it KEEPS-ROWS? 0= else false then
      then if true unloop exit then
   loop false ;

\ The end of FOLD-ALL's first run of the items: a narrowing item, which
\ GROUP drops before the fold, ends none.
: FIRST-RUN ( ^VEC:vector<item> -- n )
   {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT RUN-ITEM? 0= if i unloop exit then
   loop items VEC:COUNT ;

\ Moves the last item to the front, the others kept in order.
: LAST-FIRST ( ^VEC:vector<item> -- )
   {: items:^ :}
   items VEC:COUNT {: k:n :}
   items VEC:PUSH drop
   items k 1- VEC:AT items k VEC:AT COPY-ITEM
   k 1- 0 ?do
      items k 2 - i - VEC:AT items k 1- i - VEC:AT COPY-ITEM
   loop
   items k VEC:AT items 0 VEC:AT COPY-ITEM
   items k VEC:RESIZE-N ;

\ Whether a reach replays the given item: a joined triple of one
\ description source.
: REPLAYED? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if false exit then
   plan it ORIGIN-COUNT 1 = ;

\ Whether a replayed item of given binds variable n.
: GIVEN-HOLDS? ( ^plan ^VEC:vector<item> n -- bool )
   {: plan given:^ var:n :}
   given VEC:COUNT 0 ?do
      given i VEC:AT {: g:^ :}
      plan g REPLAYED? if
         g ITEM-COLUMNS @ var FIND-COLUMN -1 > if true unloop exit then
      then
   loop false ;

\ Whether a replayed item of given binds a variable of the list.
: GIVEN-SHARES? ( ^plan ^VEC:vector<item> ^VEC:vector<binding> -- bool )
   {: plan given:^ list:^ :}
   list VEC:COUNT 0 ?do
      plan given list i VEC:AT BINDING-VAR @ GIVEN-HOLDS?
      if true unloop exit then
   loop false ;

\ Whether the item is a sub-SELECT a reach may read: live, and reading no
\ enclosing row and in no walk's steps, as a CTE at the WITH must.
: READ-SELECT? ( ^plan ^item -- bool )
   {: plan it:^ :}
   it ITEM-KIND @ KIND-TABLE KIND-EQ 0= if false exit then
   plan TREE it ITEM-NODE @ NODE-K N-SELECT <> if false exit then
   it LIVE-COUNT 0= if false exit then
   plan ROW-FREE? plan IN-STEPS? 0= and ;

\ Whether the item is a READ-SELECT? that binds variable n always.
: SELECT-HOLDS? ( ^plan ^item n -- bool )
   {: plan it:^ var:n :}
   plan it READ-SELECT? 0= if false exit then
   it ITEM-COLUMNS @ MATCH nullable none OF false exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols var FIND-VAR {: k:n :}
   k 0< if false exit then
   cols k VEC:AT BINDING-ALWAYS? ;

\ Whether an item of given SELECT-HOLDS? variable n.
: GIVEN-SELECTS? ( ^plan ^VEC:vector<item> n -- bool )
   {: plan given:^ var:n :}
   given VEC:COUNT 0 ?do
      plan given i VEC:AT var SELECT-HOLDS? if true unloop exit then
   loop false ;

\ Whether the item SELECT-HOLDS? a variable of the list.
: SELECTS-ANY? ( ^plan ^item ^VEC:vector<binding> -- bool )
   {: plan it:^ list:^ :}
   list VEC:COUNT 0 ?do
      plan it list i VEC:AT BINDING-VAR @ SELECT-HOLDS?
      if true unloop exit then
   loop false ;

\ Adds to vs each column of the item that a replayed item of given binds,
\ or an item of given SELECT-HOLDS?, each variable once.
: +REACH-VARS ( ^plan ^VEC:vector<item> ^item ^VEC:vector<binding> -- )
   {: plan given:^ it:^ vs:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0 ?do
      cols i VEC:AT {: c:^ :}
      c BINDING-VAR @ {: var:n :}
      vs var FIND-VAR 0< if
         plan given var GIVEN-HOLDS? plan given var GIVEN-SELECTS? or
         if c vs COPY-BINDING then
      then
   loop ;

\ The reach's variables, in the work arena: those the triples of the
\ items' first run bind that a replayed item of given binds, or an item of
\ given SELECT-HOLDS?.
: REACH-VARS ( ^plan ^VEC:vector<item> ^VEC:vector<item>
      -- ^VEC:vector<binding> )
   {: plan given:^ items:^ :}
   plan WORK-AL 0 BINDINGS-IN {: vs:^ :}
   items FIRST-RUN 0 ?do
      items i VEC:AT {: it:^ :}
      it JOINED-TRIPLE? if plan given it vs +REACH-VARS then
   loop vs ;

\ The level whose group made level k's given items, else -1.
: OWNER ( ^plan n -- n )
   {: plan k:n :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls k VEC:AT LEVEL-GIVEN @ {: given :}
   k 0 ?do
      k 1- i - {: j:n :}
      ls j VEC:AT LEVEL-ITEMS @ given SAME-LIST?
      if ls j ITEMS-LEVEL unloop exit then
   loop -1 ;

\ Adds the owner level's reach, its columns above, to the items where a
\ replayed item of given shares a variable with it.
: +OWNER-REACH ( ^plan n nullable<VEC:vector<binding>> ^VEC:vector<item>
      ^VEC:vector<item> -- )
   {: plan owner:n above given:^ items:^ :}
   above MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH {: cols:^ :}
   plan PLAN-LEVELS @ owner VEC:AT {: l:^ :}
   l LEVEL-REACH-CTE @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: c:^ :}
   plan given cols GIVEN-SHARES? 0= if exit then
   plan items l LEVEL-NODE @ plan TEXTS c NAME-REL cols
   1 false CHILD-ITEM ;

\ Adds to the items a read of sub-SELECT g of columns cols by the name of a
\ materialized CTE at the WITH holding its table, made on g's first read,
\ which g then reads in place of its table.
: +SELECT-READ ( ^plan ^VEC:vector<item> ^item ^VEC:vector<binding> -- )
   {: plan items:^ g:^ cols:^ :}
   g ITEM-HOISTED @ 0= if
      plan g ITEM-TABLE @ ONCE-TABLE g ITEM-TABLE !  true g ITEM-HOISTED !
      true g ITEM-WHOLE !
   then
   plan items g ITEM-NODE @ g ITEM-TABLE @
   cols plan AL cols VEC:COUNT COPY-BINDINGS 1 false CHILD-ITEM ;

\ Adds to the items each replayed item of given, under its graph, and a
\ read of each item of given that SELECTS-ANY? of vs.
: +REPLAYS ( ^plan ^VEC:vector<item> ^VEC:vector<binding>
      ^VEC:vector<item> -- )
   {: plan given:^ vs:^ items:^ :}
   plan PLAN-GRAPH @ {: outer:str :}
   given VEC:COUNT 0 ?do
      given i VEC:AT {: g:^ :}
      plan g REPLAYED? if
         g ITEM-GRAPH @ plan PLAN-GRAPH !
         plan items g ITEM-NODE @ TRIPLE-ITEM
      then
      \ SELECTS-ANY? holds of no item of no columns.
      g ITEM-COLUMNS @ MATCH nullable
         none OF ENDOF
         some OF {: cols:^ :}
            plan g vs SELECTS-ANY? if plan items g cols +SELECT-READ then
         ENDOF
      ;MATCH
   loop outer plan PLAN-GRAPH ! ;

\ Level k's reach of vs: the owner's reach and the given items folded as a
\ group; its columns, and its CTE, none where statically empty.
: REACH-FOLD ( ^plan n n nullable<VEC:vector<binding>> ^VEC:vector<item>
      ^VEC:vector<binding>
      -- ^VEC:vector<binding> nullable<cte> )
   {: plan k:n owner:n above given:^ vs:^ :}
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   l LEVEL-NODE @ {: node:n :}
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   \ At most the owner's reach and one item per given item.
   items  given VEC:COUNT 1+  VEC:RESERVE-N
   plan AL 0 [type] n VEC:NEW {: filters:^ :}
   plan EDGE-GROUP node items NULLABLE:SOME
   filters NULLABLE:SOME PUSH-LEVEL
   plan owner above given items +OWNER-REACH
   plan given vs items +REPLAYS
   plan items NULLABLE:NONE filters NARROW
   items DROP-NARROWING
   plan PLAN-STATEMENT @ {: st:^ :}
   items DEAD? if
      plan POP-LEVEL st TEXTS-AL @ 0 BINDINGS-IN NULLABLE:NONE exit
   then
   plan NEW-RELATION {: r:^ :}
   plan PLAN-FROM-SCREEN @ {: first:n :}
   plan PLAN-SCREENS @ VEC:COUNT plan PLAN-FROM-SCREEN !
   plan PLAN-COLLECTED @ {: outer :}
   filters NULLABLE:SOME plan PLAN-COLLECTED !
   plan items r filters FOLD-ALL
   outer plan PLAN-COLLECTED !  first plan PLAN-FROM-SCREEN !
   plan vs r RELATION-BINDINGS @ KEEP-MET
   plan r HOIST-DISTINCT {: c:^ :}
   r RELATION-BINDINGS @ st TEXTS-AL @ st COPY-COLUMNS
   plan POP-LEVEL c NULLABLE:SOME ;

\ Sets level k's reach of vs as REACH-FOLD makes it of given, folding in a
\ region of its own, and answers its columns; its CTE and columns go to the
\ statement's texts, which outlive it.
: REACH-BODY ( ^plan n n nullable<VEC:vector<binding>> ^VEC:vector<item>
      ^VEC:vector<binding> -- ^VEC:vector<binding> )
   {: plan k:n owner:n above given:^ vs:^ :}
   plan PLAN-REGION @ {: enclosing :}
   plan NESTED-REGION {: rg:^ :}
   rg NULLABLE:SOME plan PLAN-REGION !
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   rg REGION-ALLOCATOR plan PLAN-AL ! plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan k owner above given vs REACH-FOLD {: cols:^ c :}
   al plan PLAN-AL ! was plan PLAN-TEXTS !
   enclosing plan PLAN-REGION !
   rg END-REGION
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   cols NULLABLE:SOME l LEVEL-REACH ! c l LEVEL-REACH-CTE ! cols ;

\ Level k's reach is empty; answers its columns.
: NO-REACH ( ^plan n -- ^VEC:vector<binding> )
   {: plan k:n :}
   plan PLAN-STATEMENT @ TEXTS-AL @ 0 BINDINGS-IN {: cols:^ :}
   cols NULLABLE:SOME plan PLAN-LEVELS @ k VEC:AT LEVEL-REACH ! cols ;

\ The one place a level's reach goes from unasked to empty or made; answers
\ its columns. A child group asks before NARROW, which keeps every variable
\ a first run binds.
: REACH ( ^plan n -- ^VEC:vector<binding> )
   {: plan k:n :}
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   l LEVEL-REACH @ MATCH nullable none OF ENDOF some OF exit ENDOF ;MATCH
   l LEVEL-GIVEN @ MATCH nullable none OF plan k NO-REACH exit ENDOF some OF
   ENDOF ;MATCH {: given:^ :}
   plan PLAN-OUTER @ BINDS-ANY? if plan k NO-REACH exit then
   plan k OWNER {: owner:n :}
   owner -1 > if plan owner RECURSE NULLABLE:SOME else NULLABLE:NONE then
   {: above :}
   \ No items bind no variable.
   l LEVEL-ITEMS @ MATCH nullable none OF plan k NO-REACH exit ENDOF some OF
   ENDOF ;MATCH {: items:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan given items REACH-VARS {: vs:^ :}
   vs VEC:COUNT 0= if plan k NO-REACH
   else plan k owner above given vs REACH-BODY then
   work mark ARENA:CUT ;

: +REACH ( ^plan ^VEC:vector<item> -- )
   {: plan items:^ :}
   items VEC:COUNT 2 < if exit then
   plan items FENCED? 0= if exit then
   plan PLAN-LEVELS @ VEC:COUNT 1- {: k:n :}
   plan k REACH {: cols:^ :}
   cols VEC:COUNT 0= if exit then
   plan PLAN-LEVELS @ k VEC:AT {: l:^ :}
   l LEVEL-REACH-CTE @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: c:^ :}
   plan items l LEVEL-NODE @ plan TEXTS c NAME-REL cols
   1 false CHILD-ITEM
   items LAST-FIRST ;

\ Puts first group n's anchor, its column renamed to the variable of n's
\ frame; GROUP adds it before it chooses a fold, so each branch reads it.
: +ANCHOR ( ^plan n ^VEC:vector<item> -- )
   {: plan n:n items:^ :}
   plan PLAN-ANCHOR @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: a:^ :}
   a ANCHOR-GROUP @ n <> if exit then
   plan NEXT-ALIAS {: alias:str :}
   plan alias a ANCHOR-COLS @ ALIASED 0 VEC:AT {: b:^ :}
   plan 1 NEW-BINDINGS {: cols:^ :}  b cols COPY-BINDING  cols LAST {: c:^ :}
   plan a ANCHOR-NODE @ VAR >U32 c BINDING-VAR !
   plan NEW-SQL {: v:^ :}
   v s" (SELECT" +TEXT plan v c c BINDING-SHAPE @ +COLUMN
   v s"  FROM " +TEXT a ANCHOR-TABLE @ v alias +AS-OF v s" )" +TEXT
   plan items n v cols 1 false CHILD-ITEM
   items LAST-FIRST ;

\ Whether each item after triple x, items 1 on, binds x's object always and
\ KEEPS-ROWS?: a join by branch tests the enclosing group's FILTERs early.
: OBJECT-MET? ( ^plan ^item ^VEC:vector<item> -- bool )
   {: plan x:^ items:^ :}
   plan x 2 ITEM-PART VAR {: o:n :}
   items VEC:COUNT 1 ?do
      items i VEC:AT {: a:^ :}
      plan a KEEPS-ROWS? 0= if false unloop exit then
      a ITEM-COLUMNS @ MATCH nullable
         none OF false ENDOF
         some OF plan swap o BINDS-ALWAYS? ENDOF
      ;MATCH 0= if false unloop exit then
   loop true ;

\ The OPTIONAL's group's triple where ROW-OPTIONAL may read it from the
\ enclosing row, by the file header's rule; else none.
: ROW-TRIPLE ( ^plan n ^VEC:vector<item> -- nullable<item> )
   {: plan group:n items:^ :}
   plan TREE {: state :}
   plan PLAN-OPTIONAL @ group <> state group TRIPLE-FIRST? 0= or
   if NULLABLE:NONE exit then
   items VEC:COUNT 0= if NULLABLE:NONE exit then
   items 0 VEC:AT {: x:^ :}
   x ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if NULLABLE:NONE exit then
   plan x ORIGIN-COUNT 1 <> if NULLABLE:NONE exit then
   state x 0 ITEM-PART NODE-K N-VAR <> if NULLABLE:NONE exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   \ A triple of no record reads no row.
   plan x LIVE-RECS MATCH nullable
      none OF false ENDOF
      some OF {: recs:^ :}
         plan x recs READER-OF {: rd:^ :}
         plan rd UNIQUE-SUBJECT? if plan rd OBJECT-COLUMN? else false then
      ENDOF
   ;MATCH work mark ARENA:CUT 0= if NULLABLE:NONE exit then
   plan x items OBJECT-MET? if x NULLABLE:SOME else NULLABLE:NONE then ;

\ How many of the items lead as triples.
: LEAD-TRIPLES ( ^VEC:vector<item> -- n )
   {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if i unloop exit then
   loop items VEC:COUNT ;

\ Marks the names the level's items bind on every row: a walk's ends, the
\ always columns of the others but an OPTIONAL, MINUS or BIND.
: +ALWAYS-BUILT ( ^plan ^level -- )
   {: plan l:^ :}
   l LEVEL-ITEMS @ MATCH nullable none OF exit ENDOF some OF ENDOF ;MATCH
   {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: x:^ :} x ITEM-KIND @ {: k:kind :}
      k KIND-PATH-WALK KIND-EQ if plan x ITEM-NODE @ +ENDS-READ then
      k KIND-OPTIONAL KIND-EQ k KIND-MINUS KIND-EQ or k KIND-BIND KIND-EQ or
      k KIND-PATH-WALK KIND-EQ or 0= if
         x ITEM-COLUMNS @ MATCH nullable
            none OF ENDOF
            some OF {: cs:^ :}
               cs VEC:COUNT 0 ?do
                  cs i VEC:AT {: c:^ :}
                  c BINDING-ALWAYS? if plan c BINDING-VAR @ +VAR-READ then
               loop
            ENDOF
         ;MATCH
      then
   loop ;

\ Whether the level enclosing the top one is an OPTIONAL's group of
\ CHAIN-SHAPE?, whose OPTIONALs may join as a chain's parts.
: CHAIN-PART? ( ^plan -- bool )
   {: plan :}
   plan TREE {: state :} plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 3 < if false exit then
   ls dup VEC:COUNT 2 - VEC:AT LEVEL-NODE @ {: e:n :}
   ls dup VEC:COUNT 3 - VEC:AT {: l:^ :}
   l LEVEL-KIND @ EDGE-GROUP EDGE-EQ 0= l LEVEL-CELL @ 0= or
   if false exit then
   state l LEVEL-CELL @ NODE-A@ {: part:n :}
   state part NODE-K N-OPTIONAL <> state part NODE-A@ e <> or
   if false exit then
   state e CHAIN-SHAPE? ;

\ Whether the subject of triple x, read by rd, is KEY-SLOT? and a variable
\ marked in always.
: ALWAYS-KEY? ( ^plan ^reader ^item ^marks -- bool )
   {: plan rd:^ x:^ always:^ :}
   plan rd 0 KEY-SLOT? 0= if false exit then
   x 0 ITEM-PART {: node:n :}
   plan TREE node NODE-K N-VAR <> if false exit then
   plan node VAR {: var:n :}
   plan var BLANK-VAR? if false exit then
   always plan var NAME-NUMBER NAME-MARKED? ;

\ Whether triple x of one origin, read by rd, reads that origin's `rows`
\ by a subject key slot other than a unique subject, holding a variable the
\ enclosing level's items bind always.
: KEYED-READ? ( ^plan ^reader ^item -- bool )
   {: plan rd:^ x:^ :}
   plan rd READER-RECS @ 0 VEC:AT @ SOURCE@ SOURCE-ORIGIN @
   ORIGIN-ROWS @ STR:LEN 0= if false exit then
   plan rd UNIQUE-SUBJECT? if false exit then
   plan PLAN-MARKS @ {: was:^ :}
   plan PLAN-LEVELS @ dup VEC:COUNT 2 - VEC:AT {: l:^ :}
   plan NEW-MARKS plan PLAN-MARKS @ {: always:^ :}
   plan l +ALWAYS-BUILT  was plan PLAN-MARKS !
   plan rd x always ALWAYS-KEY? ;

\ The OPTIONAL's group's triple whose read may be keyed at its turn by the
\ bindings so far, by the file header's rule; else none.
: KEY-TRIPLE ( ^plan n ^VEC:vector<item> -- nullable<item> )
   {: plan group:n items:^ :}
   plan TREE {: state :}
   plan PLAN-OPTIONAL @ group <> if NULLABLE:NONE exit then
   \ One part, so no FILTER.
   state group ONE-TRIPLE? 0= if NULLABLE:NONE exit then
   state state group NODE-A@ NODE-B@ 0<> if NULLABLE:NONE exit then
   items VEC:COUNT 1 <> if NULLABLE:NONE exit then
   items 0 VEC:AT {: x:^ :}
   x ITEM-KIND @ KIND-TRIPLE KIND-EQ 0= if NULLABLE:NONE exit then
   plan x ORIGIN-COUNT 1 <> if NULLABLE:NONE exit then
   plan CHAIN-PART? if NULLABLE:NONE exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan x LIVE-RECS MATCH nullable
      none OF false ENDOF
      some OF {: recs:^ :} plan plan x recs READER-OF x KEYED-READ? ENDOF
   ;MATCH work mark ARENA:CUT
   if x NULLABLE:SOME else NULLABLE:NONE then ;

\ Whether the group's names hold a chain to B by the file header's terms.
: CHAIN-NAMES? ( ^plan n -- bool )
   {: plan group:n :}
   plan TREE {: state :} plan PLAN-MARKS @ {: was:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan PLAN-LEVELS @ dup VEC:COUNT 2 - VEC:AT {: l:^ :}
   plan NEW-MARKS plan PLAN-MARKS @ {: built:^ :}
   plan l +ITEMS-BUILT  plan -SUBSTITUTED
   plan NEW-MARKS plan PLAN-MARKS @ {: sub:^ :}
   plan sub MARKS-NAMES @ 1 SUBSTITUTED-NAMES!
   plan NEW-MARKS plan PLAN-MARKS @ {: always:^ :}
   plan l +ALWAYS-BUILT
   plan PLAN-GATING @ GATING-UNGATED GATING-EQ {: ungated:bool :}
   plan NEW-MARKS plan PLAN-MARKS @ {: head:^ :}
   plan NEW-MARKS plan PLAN-MARKS @ {: parts:^ :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: part:n :}
      state part NODE-K N-OPTIONAL = if parts else head then plan PLAN-MARKS !
      plan part +NODE-READS
      state list NODE-B@
   repeat drop
   true false state VAR-COUNT 1+ 0 ?do
      {: ok:bool found:bool :}
      built i NAME-MARKED? {: in:bool :} head i NAME-MARKED? {: read:bool :}
      always i NAME-MARKED? ungated or {: strict:bool :}
      ok  parts i NAME-MARKED? in and read 0= and 0= and
      in read and strict 0= and 0= and
      found  read in 0= and sub i NAME-MARKED? 0= and  or
   loop and
   work mark ARENA:CUT  was plan PLAN-MARKS ! ;

\ Whether the OPTIONAL's group is a chain the file header describes; RUN,
\ which folds its head, folds no source union.
: CHAIN-TRAIL? ( ^plan n ^VEC:vector<item> -- bool )
   {: plan group:n items:^ :}
   plan PLAN-OPTIONAL @ group <> if false exit then
   plan TREE group CHAIN-SHAPE? 0= if false exit then
   items LEAD-TRIPLES {: lead:n :}
   lead 0= lead items VEC:COUNT = or if false exit then
   lead 0 ?do plan items i VEC:AT UNION? if false unloop exit then loop
   items VEC:COUNT lead ?do
      items i VEC:AT {: a:^ :}
      plan a KEEPS-ROWS? 0= if false unloop exit then
      a ITEM-UNFOLDED @ NULLABLE:SOME? a ITEM-BRANCHES @ NULLABLE:SOME? or
      if false unloop exit then
   loop
   plan group CHAIN-NAMES? ;

\ PLAN-COLLECTED of the top level's group, whose FILTERs the fold drops.
: COLLECTED ( ^plan ^VEC:vector<n> -- ^VEC:vector<n> )
   {: plan filters:^ :}
   plan AL filters [type] n COPY-VEC {: es:^ :}
   plan es true +JOINED-VALUES es ;

\ Folds the group's items into r: a chain's head alone, else all of them
\ under filters, the group's FILTERs.
: FOLD-GROUP ( ^plan n ^VEC:vector<item> ^VEC:vector<n> ^relation -- )
   {: plan group:n items:^ filters:^ r:^ :}
   plan group items CHAIN-TRAIL? if
      \ The head folds alone; the parts join where the carrier does.
      items LEAD-TRIPLES {: lead:n :}
      plan filters COLLECTED NULLABLE:SOME plan PLAN-COLLECTED !
      plan items 0 lead r RUN
      plan AL items VEC:COUNT lead - [type] item VEC:NEW-N {: parts:^ :}
      items VEC:COUNT lead ?do
         items i VEC:AT parts i lead - VEC:AT COPY-ITEM
      loop parts NULLABLE:SOME r RELATION-TRAIL !
   else
      plan items +REACH
      filters VEC:COUNT 0= {: bare:bool :}
      plan filters COLLECTED NULLABLE:SOME plan PLAN-COLLECTED !
      plan items r filters FOLD-ALL items r KEEP-BRANCHES
      bare if
         items LONE-TRIPLE MATCH nullable
            none OF HELD-TRIPLE-NONE ENDOF
            some OF HELD-TRIPLE-LONE ENDOF
         ;MATCH r RELATION-TRIPLE !
      then
   then ;

\ Takes the alias of keyed triple x's read where its group compiles, so the
\ read counts in the OPTIONAL's reads as a fold there would count it.
: KEEP-ALIAS ( ^plan ^item -- )
   {: plan x:^ :}
   plan x LIVE-RECS MATCH nullable
      none OF ENDOF
      some OF {: recs:^ :}
         plan plan recs 0 VEC:AT @ SOURCE@ NEXT-READ-ALIAS x ITEM-ALIAS !
      ENDOF
   ;MATCH ;

\ The group's items folded in order and its FILTERs the fold has not applied;
\ an empty group's are those met before it was known empty.
: GROUP ( ^plan n nullable<VEC:vector<item>> -- ^relation ^VEC:vector<n> )
   {: plan group:n given :}
   plan PLAN-COLLECTED @ {: outer :}
   plan PLAN-NODE @ {: was:n :} plan PLAN-UNIONS @ {: unions :}
   plan PLAN-FROM-SCREEN @ {: first:n :}
   NULLABLE:NONE plan PLAN-COLLECTED !  group plan PLAN-NODE !
   NULLABLE:NONE plan PLAN-UNIONS !
   plan PLAN-SCREENS @ VEC:COUNT plan PLAN-FROM-SCREEN !
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   \ Exact when each pattern makes one item; else the vector grows on.
   items  plan TREE dup group NODE-A@ PATTERNS-LENGTH  VEC:RESERVE-N
   plan AL 0 [type] n VEC:NEW {: filters:^ :}
   plan EDGE-GROUP group items NULLABLE:SOME
   filters NULLABLE:SOME PUSH-LEVEL
   given plan TOP-LEVEL LEVEL-GIVEN !
   plan group group items filters ITEMS {: dead:bool :}
   dead 0= if
      plan items given filters NARROW items DROP-NARROWING
      plan group items +ANCHOR
   then
   plan NEW-RELATION {: r:^ :}
   dead if true else items DEAD? then r RELATION-EMPTY!
   r RELATION-EMPTY? 0= if
      plan group items ROW-TRIPLE MATCH nullable
         none OF
            plan group items KEY-TRIPLE MATCH nullable
               none OF plan group items filters r FOLD-GROUP ENDOF
               some OF {: x:^ :}
                  x HELD-TRIPLE-KEYED r RELATION-TRIPLE !  plan x KEEP-ALIAS
               ENDOF
            ;MATCH
         ENDOF
         some OF
            HELD-TRIPLE-UNFOLDED r RELATION-TRIPLE !
            items VEC:COUNT 1 > if items NULLABLE:SOME r RELATION-TRAIL ! then
         ENDOF
      ;MATCH
   then
   plan r END-UNIONS
   outer plan PLAN-COLLECTED !  was plan PLAN-NODE !  unions plan PLAN-UNIONS !
   first plan PLAN-FROM-SCREEN !  plan POP-LEVEL r filters ;

\ The FILTERs compiled over r's copy in b, made in a's place once a ends,
\ so r and the filters reach b through the work arena. No rel of wr is in a:
\ each is lasting, in leaves opened before a, or copied out of a's texts by
\ COPY-CLAUSE.
: FILTER-COPY ( ^plan ^relation ^VEC:vector<n> ^region nullable<region>
      -- ^relation ^region )
   {: plan r:^ filters:^ a:^ enclosing :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL r COPY-FILTERED plan WORK-AL filters [type] n COPY-VEC
   {: wr:^ wfs:^ :}
   a END-REGION
   enclosing plan PLAN-REGION ! plan NESTED-REGION {: b:^ :}
   b REGION-ALLOCATOR plan PLAN-AL !
   plan AL wr COPY-FILTERED plan AL wfs [type] n COPY-VEC {: c:^ fs:^ :}
   work mark ARENA:CUT
   b NULLABLE:SOME plan PLAN-REGION !
   plan c fs false TESTED c b ;

\ Names each value r merges from the substitution that r's FILTERs read,
\ those of every EXISTS below included; they are scanned once r merges one.
: NAME-SUBSTITUTED ( ^plan ^relation ^VEC:vector<n> -- )
   {: plan r:^ fs:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan AL 0 [type] ^binding VEC:NEW {: ms:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan bs VAR-ENDS {: ends:^ :}
   false bs VEC:COUNT 0 ?do
      bs i VEC:AT {: o:^ :} o BINDING-VAR @ {: var:n :}
      ends var VEC:AT {: e:^ :} e @ {: end:n :}
      end 0<> o BINDING-ALWAYS? 0= and if
         plan plan plan PLAN-OUTER @ var LOOKUP bs i end var true
         LAYER-BINDING {: m:^ :}
         m o <> m BINDING-MERGED? and if
            dup 0= if drop plan fs SCAN-FILTERS true then
            plan fs var FILTERS-READ? if m ms VEC:PUSH ! then
         then
      then
      0 >U16 e !
   loop drop work mark ARENA:CUT
   plan r ms NAME-MERGES ;

\ EXISTS-FACTS' walk. By variable number, depths holds 0 where unbound, else
\ the depth it is bound at, from 1.
STRUCTURE scope-walk DERIVE addr
   FIELD depths ^VEC:vector<n>
   FIELD log ^VEC:vector<n>  \ number and former depths pairs, to restore
   FIELD hits ^VEC:vector<n>  \ by depth, the tick of the newest read there
   FIELD found ^VEC:vector<n>  \ EXISTS call and bits pairs, bits not 0
   FIELD tick n
   FIELD low n  \ the least depth read since the innermost reset
   FIELD walks n  FIELD calls n
   FIELD base n  \ the innermost sub-SELECT body's depth; those below are hidden
   FIELD depth n
   FIELD top n  \ the EXISTS group whose level is walked, 0 outside any
   FIELD triples n  FIELD bound bool  FIELD bad bool
   FIELD target n  \ the EXISTS call whose parts are walked in its place
   FIELD parts nullable<VEC:vector<n>>  \ the target's parts' calls
;STRUCTURE

\ The context depth of variable node's visible binding, 0 for none.
: BOUND-DEPTH ( ^plan ^scope-walk n -- n )
   {: plan w:^ node:n :}
   w SCOPE-WALK-DEPTHS @ plan TREE node NODE-VALUE@ VEC:AT @ {: d:n :}
   d w SCOPE-WALK-BASE @ < if 0 else d then ;

: FACT-READ ( ^plan ^scope-walk n -- )
   {: plan w:^ node:n :}
   plan w node BOUND-DEPTH {: d:n :}
   d 0= if exit then
   1 w SCOPE-WALK-TICK +!  w SCOPE-WALK-TICK @ w SCOPE-WALK-HITS @ d VEC:AT !
   w SCOPE-WALK-LOW @ d min w SCOPE-WALK-LOW ! ;

\ Reads variable node where a visible binding has it, else binds it at
\ context depth d, the walk's where d is 0; any other node is left.
: FACT-BIND ( ^plan ^scope-walk n n -- )
   {: plan w:^ node:n d:n :}
   plan TREE node NODE-K N-VAR <> if exit then
   plan w node BOUND-DEPTH 0<> if plan w node FACT-READ exit then
   plan TREE node NODE-VALUE@ {: k:n :}
   w SCOPE-WALK-DEPTHS @ k VEC:AT {: at:^ :}
   w SCOPE-WALK-LOG @ {: log:^ :}
   k log VEC:PUSH !  at @ log VEC:PUSH !
   d 0= if w SCOPE-WALK-DEPTH @ else d then at ! ;

\ Restores the depths of the bindings logged since entry at.
: FACT-UNDO ( ^scope-walk n -- )
   {: w:^ at:n :}
   w SCOPE-WALK-LOG @ {: log:^ :}
   begin log VEC:COUNT at > while
      log VEC:COUNT 2 - {: k:n :}
      log k 1+ VEC:AT @  w SCOPE-WALK-DEPTHS @ log k VEC:AT @ VEC:AT !
      log k VEC:RESIZE-N
   repeat ;

\ Enters context depth d, the least depth read reset to d.
: FACT-DEPTH ( ^scope-walk n -- )
   {: w:^ d:n :}
   d w SCOPE-WALK-DEPTH !  d w SCOPE-WALK-LOW !
   w SCOPE-WALK-HITS @ {: hits:^ :}
   begin hits VEC:COUNT d > 0= while 0 hits VEC:PUSH ! repeat ;

\ Binds node's variables and counts a walk; of the level where level says,
\ counts its triples and notes it where it binds a variable bound outside.
: FACT-ITEM ( ^plan ^scope-walk n bool -- )
   {: plan w:^ node:n level:bool :}
   plan TREE {: state :}
   state node NODE-K {: kind:n :}
   kind N-VALUES = {: values:bool :}  kind N-COLLECTION = {: run:bool :}
   level values 0= and if
      w SCOPE-WALK-BOUND @ state state node NODE-B@ NODE-K N-PATH = or
      kind N-OBJECTS = or if true w SCOPE-WALK-BAD ! then
      run 0= if 1 w SCOPE-WALK-TRIPLES +! then
   then
   w SCOPE-WALK-LOW @ {: low:n :}
   w SCOPE-WALK-DEPTH @ w SCOPE-WALK-LOW !
   values run or if
      \ A collection member is two triples, its rdf:first and rdf:rest.
      state node NODE-A@ begin dup 0<> while
         {: list:n :} plan w state list NODE-A@ 0 FACT-BIND
         level run and if 2 w SCOPE-WALK-TRIPLES +! then
         state list NODE-B@
      repeat drop
   else
      plan w state node NODE-A@ 0 FACT-BIND
      state node NODE-B@ {: p:n :}
      plan w p 0 FACT-BIND
      state p WALKED? if 1 w SCOPE-WALK-WALKS +! then
      plan w state node NODE-C@ 0 FACT-BIND
      state node NODE-K N-OBJECTS = if
         state node NODE-D@ begin dup 0<> while
            {: list:n :} plan w state list NODE-A@ 0 FACT-BIND
            state list NODE-B@
         repeat drop
      then
   then
   level w SCOPE-WALK-LOW @ w SCOPE-WALK-DEPTH @ < and
   if true w SCOPE-WALK-BOUND ! then
   w SCOPE-WALK-LOW @ low min w SCOPE-WALK-LOW ! ;

\ The parts' calls the walk takes in place of EXISTS call node, none where
\ it takes the call.
: FACT-PARTS ( ^scope-walk n -- nullable<VEC:vector<n>> )
   {: w:^ node:n :}
   node w SCOPE-WALK-TARGET @ = if w SCOPE-WALK-PARTS @
   else NULLABLE:NONE then ;

\ Walks node, an item of the level where mode is 1, its group where 2, a
\ group merged into that one's items where 3 and its FILTERs where 4.
: FACT-WALK ( ^plan ^scope-walk n n -- )
   {: plan w:^ node:n mode:n :}
   node 0= if exit then
   plan TREE {: state :} state node NODE-K {: kind:n :}
   w SCOPE-WALK-DEPTH @ {: e:n :}
   w SCOPE-WALK-LOW @ {: low:n :} w SCOPE-WALK-CALLS @ {: calls:n :}
   \ A FROM part of the level, which may read no variable bound outside.
   mode 1 = if
      kind N-OPTIONAL = kind N-UNION = or kind N-SELECT = or
      kind N-GROUP = if plan w SCOPE-WALK-TOP @ node MERGED? 0= or then
      kind N-GRAPH = if plan node JOINED-GRAPH 0< or then
   else false then {: part:bool :}
   part if e w SCOPE-WALK-LOW ! 0 else mode then {: inner:n :}
   kind N-OPTIONAL = mode 1 = and w SCOPE-WALK-BOUND @ and
   if true w SCOPE-WALK-BAD ! then
   kind N-ASK = if N-SELECT else kind then case
      N-VAR of plan w node FACT-READ true endof
      N-CALL of
         state node AGGREGATE? state node EXISTS-CALL? dup if
            w node FACT-PARTS {: ps :}
            ps NULLABLE:SOME? if ps LEN else 1 then 0 ?do
               ps MATCH nullable
                  none OF node ENDOF
                  some OF i VEC:AT @ ENDOF
               ;MATCH {: call:n :}
               w SCOPE-WALK-TOP @ w SCOPE-WALK-TRIPLES @
               w SCOPE-WALK-BOUND @ w SCOPE-WALK-BAD @ w SCOPE-WALK-WALKS @
               {: top:n triples:n bound:bool bad:bool walks:n :}
               w SCOPE-WALK-LOG @ VEC:COUNT w SCOPE-WALK-TICK @
               {: at:n tick:n :}
               1 w SCOPE-WALK-CALLS +!  w e 1+ FACT-DEPTH
               state call NODE-A@ {: g:n :}
               g w SCOPE-WALK-TOP !  0 w SCOPE-WALK-TRIPLES !
               false w SCOPE-WALK-BOUND !  false w SCOPE-WALK-BAD !
               plan w g 2 RECURSE
               w SCOPE-WALK-BAD @ 0= w SCOPE-WALK-TRIPLES @ 1 = and
               w SCOPE-WALK-WALKS @ walks = and
               w SCOPE-WALK-HITS @ e VEC:AT @ tick > and if
                  FACT-SHAPED FACT-OWN or
                  w SCOPE-WALK-LOW @ e < if FACT-FAR or then
               else 0 then
               w SCOPE-WALK-BOUND @ if FACT-BOUND or then {: bits:n :}
               bits 0<> if
                  w SCOPE-WALK-FOUND @ {: found:^ :}
                  call found VEC:PUSH !  bits found VEC:PUSH !
               then
               top w SCOPE-WALK-TOP !  triples w SCOPE-WALK-TRIPLES !
               bound w SCOPE-WALK-BOUND !  bad w SCOPE-WALK-BAD !
               walks w SCOPE-WALK-WALKS !  e w SCOPE-WALK-DEPTH !
               w at FACT-UNDO
            loop
         then or
      endof
      N-GROUP of
         inner 0<> if 1 else 0 then {: m:n :}
         \ As ITEMS, the level's EXISTS group and those merged into it walk
         \ the group of a FILTER EXISTS-MERGED? admits in its place; the
         \ facts are of a call written whole, so outside ONCE+.
         mode 2 = node w SCOPE-WALK-TOP @ = and mode 2 > or {: joins:bool :}
         \ A FILTER reads what its whole group binds.
         mode 4 <> if
            state node NODE-A@ begin dup 0<> while
               {: list:n :} state list NODE-A@ {: p:n :}
               state p NODE-K N-FILTER <> if plan w p m RECURSE
               else
                  joins if plan node p false EXISTS-MERGED? else false then
                  if plan w state p EXISTS-GROUP 3 RECURSE then
               then
               state list NODE-B@
            repeat drop
         then
         mode 3 <> if
            state node NODE-A@ begin dup 0<> while
               {: list:n :} state list NODE-A@ {: p:n :}
               state p NODE-K N-FILTER = if
                  joins if plan node p false EXISTS-MERGED? else false then
                  if plan w state p EXISTS-GROUP 4 RECURSE
                  else plan w state p NODE-A@ 0 RECURSE then
               then
               state list NODE-B@
            repeat drop
         then true
      endof
      N-OPTIONAL of plan w state node NODE-A@ 0 RECURSE true endof
      N-ALIAS of
         plan w state node NODE-A@ 0 RECURSE
         plan w state node NODE-B@ 0 FACT-BIND true
      endof
      N-UNION of
         plan w state node NODE-A@ 0 RECURSE
         plan w state node NODE-B@ 0 RECURSE true
      endof
      N-MINUS of
         w SCOPE-WALK-LOG @ VEC:COUNT {: at:n :}
         plan w state node NODE-A@ 0 RECURSE  w at FACT-UNDO true
      endof
      N-GRAPH of
         plan w state node NODE-A@ 0 FACT-BIND
         plan w state node NODE-B@ inner 0<> if 2 else 0 then RECURSE true
      endof
      N-TRIPLE of plan w node inner 0<> FACT-ITEM true endof
      N-OBJECTS of plan w node inner 0<> FACT-ITEM true endof
      N-COLLECTION of plan w node inner 0<> FACT-ITEM true endof
      N-VALUES of plan w node inner 0<> FACT-ITEM true endof
      N-BIND of
         state node NODE-A@ {: value:n :}
         e w SCOPE-WALK-LOW !  plan w value 0 RECURSE
         w SCOPE-WALK-LOW @ e < {: reads:bool :}
         state value NODE-K N-VAR = {: copy:bool :}
         state value BUILT? {: builds:bool :}
         inner 0<> if
            w SCOPE-WALK-BOUND @ builds w SCOPE-WALK-CALLS @ calls <> or and
            copy builds or state value VOLATILE? or 0= reads and or
            if true w SCOPE-WALK-BAD ! then
         then
         plan w state node NODE-B@ copy if plan w value BOUND-DEPTH else 0 then
         FACT-BIND true
      endof
      N-SELECT of
         w SCOPE-WALK-BASE @ w SCOPE-WALK-LOG @ VEC:COUNT {: base:n at:n :}
         w e 1+ FACT-DEPTH  e 1+ w SCOPE-WALK-BASE !
         plan w state node NODE-B@ 0 RECURSE
         plan node GROUPS? if
            state node QUERY-AGGREGATES begin dup 0<> while
               {: list:n :} state state list NODE-A@ NODE-PARTS
               {: one:n two:n three:n next:n :}
               plan w one 0 RECURSE  plan w two 0 RECURSE
               plan w three 0 RECURSE  plan w next 0 RECURSE
               state list NODE-B@
            repeat drop
            state node GROUP-BY-NODE {: by:n :}
            plan w by 0 RECURSE
            plan WORK-AL 0 [type] n VEC:NEW {: keys:^ :}
            by 0<> if
               state by NODE-A@ begin dup 0<> while
                  {: list:n :} state list NODE-A@ {: key:n :}
                  state key NODE-K N-ALIAS = if state key NODE-B@ else key then
                  {: var:n :}
                  state var NODE-K N-VAR = if
                     plan w var BOUND-DEPTH 0<> if var keys VEC:PUSH ! then
                  then
                  state list NODE-B@
               repeat drop
            then
            w at FACT-UNDO
            keys VEC:COUNT 0 ?do plan w keys i VEC:AT @ 0 FACT-BIND loop
         then
         \ GROUP BY and HAVING lead the modifiers, then the trailing VALUES
         \ joins; the projection's aliases bind after it and before ORDER BY.
         state node NODE-D@ begin
            dup 0<> if
               state over NODE-A@ state swap NODE-K
               dup N-GROUPBY = swap N-HAVING = or
            else false then
         while
            {: list:n :} state list NODE-A@ {: m:n :}
            state m NODE-K N-HAVING = if plan w m 0 RECURSE then
            state list NODE-B@
         repeat {: rest:n :}
         plan w state node QUERY-VALUES@ 0 RECURSE
         plan w state node NODE-A@ 0 RECURSE
         plan w rest 0 RECURSE
         w at FACT-UNDO  base w SCOPE-WALK-BASE !  e w SCOPE-WALK-DEPTH !
         state node QUERY-NAMES begin dup 0<> while
            {: list:n :} plan w state list NODE-A@ 0 FACT-BIND
            state list NODE-B@
         repeat drop true
      endof
      false swap
   endcase
   0= if
      node begin dup 0<> while
         {: x:n :} state x NODE-PARTS {: one:n two:n three:n next:n :}
         plan w one 0 RECURSE  plan w two 0 RECURSE  plan w three 0 RECURSE
         next 0<> if state next NODE-K kind = else false then
         if next else plan w next 0 RECURSE 0 then
      repeat drop
   then
   part if
      w SCOPE-WALK-LOW @ e < w SCOPE-WALK-CALLS @ calls <> or
      if true w SCOPE-WALK-BAD ! then
   then
   w SCOPE-WALK-LOW @ low min w SCOPE-WALK-LOW ! ;

\ The EXISTS calls and their bits, in pairs, bits not 0, by a walk of the
\ statement in the work arena that takes target's parts in its place.
: FACTS-WALK ( ^plan n nullable<VEC:vector<n>> -- ^VEC:vector<n> )
   {: plan target:n parts :}
   plan TREE {: state :}
   plan WORK-AL {: al:^ :}
   al [type] scope-walk ALLOC:NEW {: w:^ :}
   al state VAR-COUNT 1+ [type] n VEC:NEW-N w SCOPE-WALK-DEPTHS !
   al 0 [type] n VEC:NEW w SCOPE-WALK-LOG !
   al 1 [type] n VEC:NEW w SCOPE-WALK-HITS !
   al 0 [type] n VEC:NEW w SCOPE-WALK-FOUND !
   0 w SCOPE-WALK-TICK !  0 w SCOPE-WALK-LOW !  0 w SCOPE-WALK-WALKS !
   0 w SCOPE-WALK-CALLS !  0 w SCOPE-WALK-BASE !
   0 w SCOPE-WALK-DEPTH !  0 w SCOPE-WALK-TOP !  0 w SCOPE-WALK-TRIPLES !
   false w SCOPE-WALK-BOUND !  false w SCOPE-WALK-BAD !
   target w SCOPE-WALK-TARGET !  parts w SCOPE-WALK-PARTS !
   plan w state SYNTAX-ROOT @ 0 FACT-WALK
   w SCOPE-WALK-FOUND @ ;

\ The facts of each EXISTS call, found in one walk of the statement, as
\ PLAN-FACTS; a call it lacks has none.
: EXISTS-FACTS ( ^plan -- )
   {: plan :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan 0 NULLABLE:NONE FACTS-WALK {: found:^ :}
   \ At most half full.
   found VEC:COUNT 1 begin 2dup > while 2 * repeat nip {: cap:n :}
   plan PLAN-STATEMENT @ TEXTS-AL @ {: lasting:^ :}
   lasting [type] map ALLOC:NEW {: m:^ :}
   lasting cap [type] n VEC:NEW-N 0 VEC:AT m MAP-KEYS !
   lasting cap [type] n VEC:NEW-N 0 VEC:AT m MAP-VALUES !
   cap m MAP-CAP !
   found VEC:COUNT 0 ?do
      found i VEC:AT @ {: call:n :}
      m MAP-KEYS @ m MAP-VALUES @ cap call HM:PROBE cells {: at:n :}
      call m MAP-KEYS @ at + !  found i 1+ VEC:AT @ m MAP-VALUES @ at + !
   2 +loop
   m NULLABLE:SOME plan PLAN-FACTS !
   work mark ARENA:CUT ;

\ Whether e is x or a conjunct of x's `&&` chain.
: CONJUNCT-OF? ( ^syntax n n -- bool )
   {: state x:n e:n :}
   x e = if true exit then
   state x OP-AND OP? 0= if false exit then
   state state x NODE-A@ e RECURSE if true exit then
   state state x NODE-B@ e RECURSE ;

\ Whether the conjunct tested is of a FILTER the top level's group has yet
\ to apply: one applied early, during the group's fold.
: EARLY-FILTER? ( ^plan -- bool )
   {: plan :}
   plan PLAN-LEVELS @ VEC:COUNT 0= if false exit then
   plan TREE {: state :} plan PLAN-CONJUNCT @ {: c:n :}
   plan GROUP-FILTERS MATCH nullable
      none OF false ENDOF
      some OF {: fs:^ :}
         false fs VEC:COUNT 0 ?do
            state state fs i VEC:AT @ NODE-A@ c CONJUNCT-OF? or
         loop
      ENDOF
   ;MATCH ;

\ Whether the conjunct tested is placed where PostgreSQL may pull up an
\ EXISTS, and whether that is under a semi join.
: EXISTS-PLACE ( ^plan -- bool bool )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   \ An early FILTER is placed where its group tests its late ones.
   ls VEC:COUNT  plan EARLY-FILTER? if 1- then {: k:n :}
   k 0= if true false exit then
   ls k 1- VEC:AT LEVEL-KIND @ MATCH edge
      group OF false false ENDOF
      minus OF false false ENDOF
      exists OF true false ENDOF
      semi OF true true ENDOF
      steps OF false false ENDOF
      select OF true false ENDOF
   ;MATCH ;

\ Whether a level is a kept EXISTS's or a MINUS's, whose body is planned apart.
: KEPT-LEVEL? ( ^plan -- bool )
   {: plan :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT 0 ?do
      ls i VEC:AT LEVEL-KIND @ {: kind:edge :}
      kind EDGE-EXISTS EDGE-EQ kind EDGE-MINUS EDGE-EQ or
      if true unloop exit then
   loop false ;

\ EDGE-SEMI where a call's bits hold shaped and own, not far where semi, and
\ its group nests no test or no level is a kept EXISTS's or a MINUS's.
: FACTS-EDGE ( ^plan n n bool -- edge )
   {: plan bits:n group:n semi:bool :}
   bits FACT-SHAPED and 0<> bits FACT-OWN and 0<> and
   semi 0= bits FACT-FAR and 0= or and
   0= if EDGE-EXISTS exit then
   plan TREE group TESTS? 0= if EDGE-SEMI exit then
   plan KEPT-LEVEL? if EDGE-EXISTS else EDGE-SEMI then ;

\ The bits of the call written whole, running EXISTS-FACTS first if none ran.
: CALL-FACTS ( ^plan n -- n )
   {: plan call:n :}
   plan PLAN-FACTS @ NULLABLE:SOME? 0= if plan EXISTS-FACTS then
   plan call FACT-BITS ;

\ EDGE-SEMI where PostgreSQL surely pulls up the call's EXISTS, a whole WHERE
\ conjunct, unnegated; a row reader on a full level is fenced; else EDGE-EXISTS.
: JOINED-EXISTS? ( ^plan n bool bool -- edge )
   {: plan call:n conjunct:bool row:bool :}
   plan TREE {: state :}
   conjunct 0= state state call NODE-A@ VOLATILE? or if EDGE-EXISTS exit then
   row if
      plan PLAN-FILTERING @ MATCH nullable
         none OF false ENDOF
         some OF RELATION-TABLES @ WIDEST-WINDOW < 0= ENDOF
      ;MATCH if EDGE-EXISTS exit then
   then
   plan EXISTS-PLACE {: placed:bool semi:bool :}
   placed 0= if EDGE-EXISTS exit then
   plan plan call CALL-FACTS state call NODE-A@ semi FACTS-EDGE ;

\ The bits of each of the parts' calls, by a walk that takes them in the
\ split call's place, into bits.
: PART-FACTS ( ^plan n ^VEC:vector<n> ^VEC:vector<n> -- )
   {: plan call:n parts:^ bits:^ :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan call parts NULLABLE:SOME FACTS-WALK {: found:^ :}
   parts VEC:COUNT 0 ?do
      parts i VEC:AT @ bits i VEC:AT {: part:n at:^ :}
      found VEC:COUNT 0 ?do
         found i VEC:AT @ part = if found i 1+ VEC:AT @ at ! then
      2 +loop
   loop
   work mark ARENA:CUT ;

\ Whether node is a triple, path, UNION, FILTER or group that is no sub-SELECT.
: PART-ITEM? ( ^syntax n -- bool )
   {: state node:n :}
   state node NODE-K {: k:n :}
   k N-GROUP = if
      state node NODE-A@ {: list:n :}
      list 0= if true exit then
      state state list NODE-A@ NODE-K N-SELECT <> exit
   then
   k N-TRIPLE = k N-OBJECTS = or k N-UNION = or k N-FILTER = or ;

\ Whether an EXISTS group may split: nothing volatile, each item a
\ PART-ITEM?, and two or more items that are no FILTER.
: EXISTS-SPLITS? ( ^syntax n -- bool )
   {: state group:n :}
   0 state group NODE-A@ begin dup 0<> while
      {: count:n list:n :} state list NODE-A@ {: x:n :}
      state x PART-ITEM? 0= if false exit then
      state x NODE-K N-FILTER = if count else count 1+ then
      state list NODE-B@
   repeat drop 1 > dup if drop state group VOLATILE? 0= then ;

\ EXISTS-PARTS' state. By item of the group, its label, the least item of
\ its part, and 1 where it reads a variable the scope binds, by label once
\ LABEL-READS has run.
STRUCTURE split DERIVE addr
   FIELD labels ^VEC:vector<n>  FIELD reads ^VEC:vector<n>
   FIELD firsts ^VEC:vector<n>  \ by variable, 1 + its first item no FILTER
   FIELD blanks ^VEC:vector<n>  \ blank node and item pairs, no FILTER's
   FIELD first n  \ the first item no FILTER
   FIELD joined bool  \ whether the FILTER walked joined a part
;STRUCTURE

\ Joins the parts of items a and b.
: JOIN-PARTS ( ^split n n -- )
   {: sp:^ a:n b:n :}
   true sp SPLIT-JOINED !
   sp SPLIT-LABELS @ {: ls:^ :}
   ls a VEC:AT @ ls b VEC:AT @ {: x:n y:n :}
   x y min x y max {: low:n high:n :}
   ls VEC:COUNT 0 ?do ls i VEC:AT @ high = if low ls i VEC:AT ! then loop ;

\ Joins item k to the first item no FILTER that reads node's variable or
\ blank node; an item no FILTER is that first where none is.
: +PART-LINK ( ^plan ^split n n bool -- )
   {: plan sp:^ node:n k:n filter:bool :}
   plan TREE {: state :}
   state node NODE-K N-VAR = if
      sp SPLIT-FIRSTS @ state node NODE-VALUE@ VEC:AT {: at:^ :}
      at @ 0<> if sp at @ 1- k JOIN-PARTS exit then
      filter 0= if k 1+ at ! then exit
   then
   sp SPLIT-BLANKS @ {: bs:^ :}
   bs VEC:COUNT 0 ?do
      state bs i VEC:AT @ node ONE-NAME? if
         sp bs i 1+ VEC:AT @ k JOIN-PARTS unloop exit
      then
   2 +loop
   filter 0= if node bs VEC:PUSH !  k bs VEC:PUSH ! then ;

\ Links the variable or blank node at node, of item k, unless the scope
\ binds it always; marks k where the scope binds it.
: +PART-VAR ( ^plan ^split n n bool -- )
   {: plan sp:^ node:n k:n filter:bool :}
   plan node FOUND-VAR {: var:n :}
   var 0< if NULLABLE:NONE else plan plan PLAN-SCOPE @ var BOUND-IN then MATCH nullable
      none OF true ENDOF
      some OF {: b:^ :}
         1 sp SPLIT-READS @ k VEC:AT !  b BINDING-ALWAYS? 0=
      ENDOF
   ;MATCH if plan sp node k filter +PART-LINK then ;

\ +PART-VAR of each variable and blank node at or below node top.
: +ITEM-LINKS ( ^plan ^split n n bool -- )
   {: plan sp:^ top:n k:n filter:bool :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :}
      state node VARIABLE? if plan sp node k filter +PART-VAR then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan sp one k filter RECURSE  plan sp two k filter RECURSE
      plan sp three k filter RECURSE  next
   repeat drop ;

\ Links the items that are no FILTER, or the FILTERs where filters says; a
\ FILTER that joins no part joins the first item's that is no FILTER.
: SPLIT-LINKS ( ^plan ^split ^VEC:vector<n> bool -- )
   {: plan sp:^ items:^ filters:bool :}
   plan TREE {: state :}
   items VEC:COUNT 0 ?do
      items i VEC:AT @ {: x:n :}
      state x NODE-K N-FILTER = filters xor 0= if
         false sp SPLIT-JOINED !
         plan sp x i filters +ITEM-LINKS
         filters sp SPLIT-JOINED @ 0= and
         if sp sp SPLIT-FIRST @ i JOIN-PARTS then
      then
   loop ;

\ Marks each part's label where an item of the part reads a variable the
\ scope binds; a label is at or before each of its items.
: LABEL-READS ( ^split -- )
   {: sp:^ :}
   sp SPLIT-LABELS @ {: ls:^ :} sp SPLIT-READS @ {: rs:^ :}
   ls VEC:COUNT 0 ?do
      rs i VEC:AT @ 0<> if 1 rs ls i VEC:AT @ VEC:AT ! then
   loop ;

\ Whether part l, labelled by its least item, reads a variable the scope
\ binds.
: PART-READS? ( ^split n -- bool )
   swap SPLIT-READS @ swap VEC:AT @ 0<> ;

\ An EXISTS call, placed at token at, of a group of list's items.
: LIST-CALL ( ^syntax n n -- n )
   {: state list:n at:n :}
   state N-GROUP ADD-NODE {: g:n :}
   state g list NODE-A!  state g at NODE-TOKEN!
   state N-CALL s" EXISTS" g 0 at OPERATOR-NODE ;

\ An EXISTS call, placed at call's token, of a group of part l's items in
\ the order written.
: PART-CALL ( ^plan ^split ^VEC:vector<n> n n -- n )
   {: plan sp:^ items:^ l:n call:n :}
   plan TREE {: state :} sp SPLIT-LABELS @ {: ls:^ :}
   0 items VEC:COUNT 0 ?do
      items VEC:COUNT 1- i - {: k:n :}
      ls k VEC:AT @ l = if state items k VEC:AT @ rot CONS then
   loop {: list:n :}
   state list state call NODE-TOKEN@ LIST-CALL ;

\ Adds to parts the call of each part, by least item, that reads a
\ variable the scope binds where bound says, else of each other.
: +PART-CALLS ( ^plan ^split ^VEC:vector<n> n bool ^VEC:vector<n> -- )
   {: plan sp:^ items:^ call:n bound:bool parts:^ :}
   sp SPLIT-LABELS @ {: ls:^ :}
   items VEC:COUNT 0 ?do
      ls i VEC:AT @ i = if
         sp i PART-READS? bound xor 0= if
            plan sp items i call PART-CALL parts VEC:PUSH !
         then
      then
   loop ;

\ The number of parts, each labelled by its least item.
: SPLIT-COUNT ( ^split -- n )
   SPLIT-LABELS @ {: ls:^ :}
   0 ls VEC:COUNT 0 ?do ls i VEC:AT @ i = if 1+ then loop ;

\ Whether a part reads no variable bound outside.
: SPLIT-FREE? ( ^split -- bool )
   {: sp:^ :}
   sp SPLIT-LABELS @ {: ls:^ :}
   false ls VEC:COUNT 0 ?do
      ls i VEC:AT @ i = if sp i PART-READS? 0= or then
   loop ;

\ The calls of the parts of EXISTS call, of group, as the file header says,
\ where there are two or more and one reads no variable bound outside, and
\ how many come first reading none; the group EXISTS-SPLITS?.
: EXISTS-PARTS ( ^plan n n -- nullable<VEC:vector<n>> n )
   {: plan call:n group:n :}
   plan TREE {: state :} plan WORK-AL {: al:^ :}
   al 0 [type] n VEC:NEW {: items:^ :}
   al [type] split ALLOC:NEW {: sp:^ :}
   -1 sp SPLIT-FIRST !
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      sp SPLIT-FIRST @ 0< state x NODE-K N-FILTER <> and
      if items VEC:COUNT sp SPLIT-FIRST ! then
      x items VEC:PUSH !  state list NODE-B@
   repeat drop
   items VEC:COUNT {: count:n :}
   al count [type] n VEC:NEW-N sp SPLIT-LABELS !
   al count [type] n VEC:NEW-N sp SPLIT-READS !
   al state VAR-COUNT 1+ [type] n VEC:NEW-N sp SPLIT-FIRSTS !
   al 0 [type] n VEC:NEW sp SPLIT-BLANKS !
   count 0 ?do i sp SPLIT-LABELS @ i VEC:AT ! loop
   plan sp items false SPLIT-LINKS  plan sp items true SPLIT-LINKS
   sp LABEL-READS
   sp SPLIT-COUNT 2 < if NULLABLE:NONE 0 exit then
   sp SPLIT-FREE? 0= if NULLABLE:NONE 0 exit then
   plan AL 0 [type] n VEC:NEW {: parts:^ :}
   plan sp items call false parts +PART-CALLS  parts VEC:COUNT {: free:n :}
   plan sp items call true parts +PART-CALLS
   parts NULLABLE:SOME free ;

\ What an EXISTS body's screen records ask of its parent: nothing probed, cut;
\ written apart, fill the probed and cut; pulled up, pass the probed on open.
ENUM body-duty cut fill pass ;ENUM

\ A body's duty, of whether a join in it probes unions and it is pulled up.
: BODY-DUTY ( bool bool -- body-duty )
   {: probed:bool joined:bool :}
   probed 0= if BODY-DUTY-CUT exit then
   joined if BODY-DUTY-PASS else BODY-DUTY-FILL then ;

\ Does the duty for the body's records from screens on; a pass drops each
\ open one no join probes, which nothing fills.
: RUN-BODY-DUTY ( ^plan n body-duty -- )
   {: plan screens:n duty :}
   plan PLAN-SCREENS @ {: ss:^ :}
   duty MATCH body-duty
      cut OF ss screens VEC:RESIZE-N ENDOF
      fill OF
         plan screens ss VEC:COUNT REACH-PROBED FILL-OPEN
         ss screens VEC:RESIZE-N
      ENDOF
      pass OF
         true plan PLAN-PROBED !
         ss VEC:COUNT screens ?do
            ss i VEC:AT {: s:^ :}
            s SCREEN-FATE @ FATE-OPEN FATE-EQ s SCREEN-PROBED @ 0= and
            if FATE-DROPPED s SCREEN-FATE ! then
         loop
      ENDOF
   ;MATCH ;

\ What a term-keyed semi join pulled up asks of the FROM's unions it probes:
\ kept levels above screen them now; else the parent, once its form is known.
ENUM probe-duty none settle mark ;ENUM

\ The duty of a body pulled up where joined, met by built terms where term-met.
: PROBE-DUTY ( ^plan bool bool -- probe-duty )
   {: plan joined:bool term-met:bool :}
   joined term-met and 0= if PROBE-DUTY-NONE exit then
   plan KEPT-LEVEL? if PROBE-DUTY-SETTLE else PROBE-DUTY-MARK then ;

\ Compiles call's group as an EXISTS body in a nested region, left the plan's
\ until the caller restores its allocator, texts and region and ends it.
: EXISTS-BODY ( ^plan n n edge n -- ^relation ^region body-flags
      nullable<VEC:vector<outer-gate>> ^ctes n bool )
   {: plan call:n group:n edge facts:n :}
   plan PLAN-OUTER @ {: outer :}
   plan PLAN-REGION @ {: enclosing :}
   plan TREE group FILTER-CALLS-EXISTS? {: copy:bool :}
   plan PLAN-SUBPLANS @ {: counted:n :}
   plan PLAN-UNJOINED @ {: held:bool :} false plan PLAN-UNJOINED !
   plan PLAN-PUSHED @ {: was-pushed :}
   plan PLAN-FIRST-SCREEN @ {: was-first:n :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan PLAN-OWNER @ {: owner:n :}
   plan PLAN-FILTERING @ {: level :}  NULLABLE:NONE plan PLAN-FILTERING !
   plan PLAN-MERGING @ {: merging:n :}  group plan PLAN-MERGING !
   plan NESTED-REGION {: a:^ :}
   a NULLABLE:SOME plan PLAN-REGION !
   plan plan PLAN-SCOPE @ PUSH-OUTER {: binders:n base:n :}
   plan PLAN-OUTER @ plan PLAN-PUSHED !  screens plan PLAN-FIRST-SCREEN !
   plan BODY-ENTER {: flags :}
   plan PLAN-HOME @ {: was-home:^ :}
   \ The list outlives a, which FILTER-COPY ends before the WITH is written.
   plan NEW-HOME {: home:^ :}
   home plan PLAN-HOME !
   plan PLAN-OUTER-GATES @ {: was-gates :}
   plan PLAN-GATING @ GATING-GATED GATING-EQ if
      \ Records are added in a's nested regions, which are cut: the vector
      \ lives in the statement's text allocator.
      plan PLAN-STATEMENT @ TEXTS-AL @ 0 [type] outer-gate VEC:NEW
      NULLABLE:SOME
   else NULLABLE:NONE then plan PLAN-OUTER-GATES !
   plan PLAN-READS @ plan PLAN-NEST-READS @ {: reads:n nested:n :}
   a REGION-ALLOCATOR plan PLAN-AL ! plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan edge call NULLABLE:NONE NULLABLE:NONE PUSH-LEVEL
   facts plan TOP-LEVEL LEVEL-FACTS !
   copy if
      plan plan group NULLABLE:NONE FILTERED-GROUP
      over RELATION-EMPTY? if drop nip a
      else
         \ The WHERE written is the body's, whose records start at screens.
         plan PLAN-FROM-SCREEN @ {: from-screen:n :}
         screens plan PLAN-FROM-SCREEN !
         2dup plan -rot NAME-SUBSTITUTED a enclosing FILTER-COPY
         from-screen plan PLAN-FROM-SCREEN !
         over RELATION-WHERE @ SUBPLAN-REACH {: far:reach :}
         plan screens plan PLAN-SCREENS @ VEC:COUNT far SETTLE
      then
   else plan group NULLABLE:NONE CLOSED a then
   {: r:^ rg:^ :}
   plan PLAN-SCREENED @ plan PLAN-UNMET @ plan PLAN-TERM-MET @
   plan PLAN-PROBED @
   {: screened:bool unmet:bool term-met:bool probed:bool :}
   was-pushed plan PLAN-PUSHED !  was-first plan PLAN-FIRST-SCREEN !
   plan flags BODY-LEAVE
   plan POP-LEVEL  level plan PLAN-FILTERING !  merging plan PLAN-MERGING !
   owner plan PLAN-OWNER !
   plan outer binders base POP-OUTER was-home plan PLAN-HOME !
   plan PLAN-OUTER-GATES @ {: recs :} was-gates plan PLAN-OUTER-GATES !
   plan PLAN-READS @ {: compiled:n :} compiled reads - {: body:n :}
   plan PLAN-UNJOINED @ {: holds:bool :}
   r RELATION-EMPTY? if
      plan PLAN-SCREENS @ screens VEC:RESIZE-N
      \ The group compiled its members' subqueries, but none is written.
      held plan PLAN-UNJOINED !  counted plan PLAN-SUBPLANS !
      reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
   else held holds or plan PLAN-UNJOINED ! then
   r rg screened unmet term-met probed BODY-FLAGS-MAKE recs home body holds ;

\ Appends EXISTS of call's group, NOT where negated, the scope its
\ substitution; whether the group has no solution.
: +EXISTS-OF ( ^plan n n bool bool bool edge n bool -- bool )
   {: plan call:n group:n conjunct:bool anti:bool row:bool edge facts:n
      negated:bool :}
   plan PLAN-OUT @ {: out:^ :}
   plan PLAN-REGION @ {: enclosing :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan PLAN-FILTERING @ {: level :}
   plan group [: dup plan plan PLAN-SCOPE @ rot BOUND-IN NULLABLE:SOME?
      swap plan plan PLAN-OUTER @ rot BOUND-IN NULLABLE:SOME? or ;]
   READS-ANY? {: correlated:bool :}
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   plan call group edge facts EXISTS-BODY
   {: r:^ rg:^ flags recs home:^ body:n holds:bool :}
   flags BODY-FLAGS-UNMAKE
   {: screened:bool unmet:bool term-met:bool probed:bool :}
   r RELATION-EMPTY? {: empty:bool :}
   \ PostgreSQL plans nothing of an EXISTS written as true or false.
   empty if
      negated if out s" true" +SQL else out s" false" +SQL then
   else
      negated if out s" NOT " +SQL then
      1 plan PLAN-SUBPLANS +!
      plan home HOME-FIRST {: first :}
      first NULLABLE:SOME? if plan NEW-SQL dup first +WITH else NULL-PTR then
      {: with:^ :}
      r RELATION-FROM @ {: from:^ :} r RELATION-WHERE @ {: where:^ :}
      plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
      recs MATCH nullable
         none OF plan WORK-AL 0 [type] outer-gate VEC:NEW ENDOF
         some OF ENDOF
      ;MATCH {: rs:^ :}
      plan where rs MET-GATES {: at:^ gs:^ :} plan gs GATE-LEADERS {: ls:^ :}
      0 gs VEC:COUNT 0 ?do ls i VEC:AT @ i = if 1+ then loop {: k:n :}
      k 0<>
      plan PLAN-READS @ body k * + MOST <= and if
         plan body k * COUNT-READS
         \ A piece under CASE is no whole conjunct.
         first NULLABLE:SOME? 0= {: apart:bool :}
         plan out gs ls [: >r out s" EXISTS (" +SQL
            with NULL-PTR <> if out with +REL then out s" SELECT 1" +SQL
            from EMPTY? 0= if out s"  FROM " +SQL out from +REL then
            plan out where at gs ls r> +PIECE-WHERE
            apart holds and if out s"  OFFSET 0" +SQL then out s" )" +SQL
         ;] +GATE-CASE
         \ An uncorrelated EXISTS runs once, as an InitPlan: unmarked.
         correlated if out +SUBPLAN then
         apart if true plan PLAN-UNJOINED ! then
         plan screens probed false BODY-DUTY RUN-BODY-DUTY
      else
         conjunct first NULLABLE:SOME? or 0= {: apart:bool :}
         false conjunct row and first NULLABLE:SOME? 0= and if
            level MATCH nullable
               none OF ENDOF
               some OF {: lr:^ :}
                  lr RELATION-TABLES @ WIDEST-WINDOW <
                  if 1 lr +TABLES else drop true then
               ENDOF
            ;MATCH
         then {: past:bool :}
         \ OFFSET 0 stops a pull-up and the hashed alternative; kept, the row's value
         \ reaches each screen, which pays only where every screened union meets it.
         apart holds anti or and past or
         screened unmet 0= and conjunct and first NULLABLE:SOME? 0= and or
         {: fence:bool :}
         \ A whole-conjunct semi EXISTS with no WITH or OFFSET 0 is pulled
         \ up as a join; an uncorrelated one is an InitPlan, run once.
         with NULL-PTR = conjunct and fence 0= and edge EDGE-SEMI EDGE-EQ and
         {: joined:bool :}
         out s" EXISTS (" +SQL
         with NULL-PTR <> if out with +REL then
         out s" SELECT 1" +SQL
         from EMPTY? 0= if out s"  FROM " +SQL out from +REL then
         plan out where +WHERE
         fence if out s"  OFFSET 0" +SQL then
         apart anti 0= and if true plan PLAN-UNJOINED ! then
         out s" )" +SQL
         joined 0= correlated and if out +SUBPLAN then
         \ Planned apart for its first row, a term-keyed semi join is made unique and
         \ probes a FROM's bare union per row; screened, the union is read once.
         plan joined term-met PROBE-DUTY MATCH probe-duty
            none OF ENDOF
            settle OF plan plan PLAN-FROM-SCREEN @ screens REACH-EVERY SETTLE ENDOF
            mark OF
               plan plan PLAN-FROM-SCREEN @ screens MARK-PROBED
               true plan PLAN-PROBED !
            ENDOF
         ;MATCH
         plan screens probed joined BODY-DUTY RUN-BODY-DUTY
      then
      work mark ARENA:CUT
   then
   al plan PLAN-AL ! was plan PLAN-TEXTS !
   enclosing plan PLAN-REGION !
   rg END-REGION empty ;

\ +EXISTS-OF of the call's group, NOT where the call is NOT EXISTS.
: +EXISTS-CALL ( ^plan n n bool bool bool edge n -- bool )
   {: plan call:n group:n conjunct:bool anti:bool row:bool edge facts:n :}
   plan call group conjunct anti row edge facts
   plan TREE call OP-NOT-EXISTS OP? +EXISTS-OF ;

\ The tables counted on the level the conjunct tested filters, 0 for none.
: FILTERING-TABLES ( ^plan -- u16 )
   PLAN-FILTERING @ MATCH nullable
      none OF 0 >U16 ENDOF
      some OF RELATION-TABLES @ ENDOF
   ;MATCH ;

\ Gives the level the conjunct tested filters its tables count n again.
: FILTERING-TABLES! ( ^plan u16 -- )
   {: plan n:u16 :}
   plan PLAN-FILTERING @ MATCH nullable
      none OF ENDOF
      some OF n swap RELATION-TABLES ! ENDOF
   ;MATCH ;

\ Appends call's split: the AND of the parts' EXISTS, each a whole conjunct
\ where conjunct says, the first free reading no variable bound outside.
: PARTS+ ( ^plan n bool ^VEC:vector<n> n -- )
   {: plan call:n conjunct:bool parts:^ free:n :}
   plan TREE call OP-NOT-EXISTS OP? {: negated:bool :}
   plan AL parts VEC:COUNT [type] n VEC:NEW-N {: bits:^ :}
   conjunct if plan EXISTS-PLACE else false false then
   {: placed:bool semi:bool :}
   plan call parts bits PART-FACTS
   plan PLAN-UNJOINED @ plan PLAN-SUBPLANS @ {: held:bool counted:n :}
   plan FILTERING-TABLES plan PLAN-NEST-READS @ {: tables:u16 nested:n :}
   plan PLAN-READS @ {: reads:n :}
   plan PLAN-OUT @ {: out:^ :} plan NEW-SQL {: v:^ :} v plan PLAN-OUT !
   negated if v s" NOT (" +SQL else v s" (" +SQL then
   false parts VEC:COUNT 0 ?do
      {: empty:bool :}
      i 0<> if v s"  AND " +SQL then
      parts i VEC:AT @ {: part:n :}
      placed if
         plan bits i VEC:AT @ plan TREE part NODE-A@ semi FACTS-EDGE
      else EDGE-EXISTS then {: edge :}
      plan part plan TREE part NODE-A@ conjunct false i free < 0= edge
      bits i VEC:AT @ +EXISTS-CALL
      {: none:bool :} empty none or
   loop {: empty:bool :}
   out plan PLAN-OUT !
   empty 0= if v s" )" +SQL out v +REL exit then
   \ As where the whole group has no solution: the parts are not written.
   held plan PLAN-UNJOINED !  counted plan PLAN-SUBPLANS !
   reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
   plan tables FILTERING-TABLES!
   negated if out s" true" +SQL else out s" false" +SQL then ;

\ Appends call's EXISTS or NOT EXISTS, of group, of its parts where it
\ splits, each a whole conjunct where conjunct says; whether it did.
: SPLIT+ ( ^plan n n bool -- bool )
   {: plan call:n group:n conjunct:bool :}
   plan TREE group EXISTS-SPLITS? 0= if false exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan call group EXISTS-PARTS  work mark ARENA:CUT {: free:n :}
   MATCH nullable
      none OF false ENDOF
      some OF {: parts:^ :} plan call conjunct parts free PARTS+ true ENDOF
   ;MATCH ;

\ A key of an EXISTS answered once: the variable node its SELECT projects
\ and the scope's variable it meets.
STRUCTURE once-key DERIVE addr
   FIELD own n  FIELD outer n
   \ The end link's triple node where the chain's end is neither alone nor
   \ bound by the scope, else 0.
   FIELD end n
;STRUCTURE

: SCOPE-BOUND? ( ^plan n -- bool )
   {: plan var:n :}
   plan plan PLAN-SCOPE @ var BOUND-IN NULLABLE:SOME? ;

\ The variable node at an end of triple x, a walk whose other end is a
\ constant; 0 for any other node.
: WALK-END-VAR ( ^syntax n -- n )
   {: state x:n :}
   state x WALK-TRIPLE? 0= if 0 exit then
   state x NODE-A@ {: s:n :} state x NODE-C@ {: o:n :}
   state s VARIABLE? state o VARIABLE? xor 0= if 0 exit then
   state s VARIABLE? if s else o then {: v:n :}
   state v NODE-K N-VAR = if v else 0 then ;

: MEETS-KEY? ( ^once-key n -- bool )
   {: k:^ var:n :}
   k ONCE-KEY-OUTER @ var = ;

\ The scope's variable of variable node v where the scope's own layer
\ binds it always, else -1.
: KEY-VAR ( ^plan n -- n )
   {: plan v:n :}
   plan v FOUND-VAR {: var:n :}
   var 0< if -1 exit then
   plan PLAN-SCOPE @ MATCH nullable
      none OF -1 ENDOF
      some OF LAYER-BINDINGS @ {: bs:^ :}
         bs var FIND-VAR {: at:n :}
         at 0< if -1 exit then
         bs at VEC:AT BINDING-ALWAYS? if var else -1 then
      ENDOF
   ;MATCH ;

\ Sets k, unless set, to node v where v is a variable KEY-VAR finds; false
\ where k holds another.
: +END-KEY ( ^plan ^once-key n -- bool )
   {: plan k:^ v:n :}
   plan TREE v NODE-K N-VAR <> if true exit then
   plan v KEY-VAR {: var:n :}
   var 0< if true exit then
   k var MEETS-KEY? if true exit then
   k ONCE-KEY-OUTER @ 0< 0= if false exit then
   v k ONCE-KEY-OWN !  var k ONCE-KEY-OUTER ! true ;

\ Sets k, unless set, to member x's key: its WALK-END-VAR where KEY-VAR
\ finds it; false where x has none or k holds another.
: +ONCE-KEY ( ^plan ^once-key n -- bool )
   {: plan k:^ x:n :}
   plan TREE x WALK-END-VAR {: v:n :}
   v 0= if false exit then
   plan v KEY-VAR 0< if false exit then
   plan k v +END-KEY ;

\ Whether the scope binds var and k does not meet it.
: UNKEYED? ( ^plan ^once-key n -- bool )
   {: plan k:^ var:n :}
   plan var SCOPE-BOUND? k var MEETS-KEY? 0= and ;

\ Pushes to links the members of group but its FILTERs, and those of the
\ group of each FILTER EXISTS-MERGED? admits where ONCE+ compiles; false
\ where one is no WALK-TRIPLE?.
: +CHAIN-LINKS ( ^plan n ^VEC:vector<n> -- bool )
   {: plan group:n links:^ :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = if
         plan group x true EXISTS-MERGED? if
            plan state x EXISTS-GROUP links RECURSE 0= if false exit then
         then
      else
         state x WALK-TRIPLE? 0= if false exit then
         x links VEC:PUSH !
      then state list NODE-B@
   repeat drop true ;

\ Of the links but the one at index at, how many name variable number v
\ at an end, and the index of the last.
: NAMING ( ^syntax ^VEC:vector<n> n n -- n n )
   {: state links:^ v:n at:n :}
   0 -1 links VEC:COUNT 0 ?do
      links i VEC:AT @ {: x:n :}
      i at <> state state x NODE-A@ v NUMBER-NAMED?
      state state x NODE-C@ v NUMBER-NAMED? or and
      if drop 1+ i then
   loop ;

\ The end of triple x other than the one naming variable number v; 0
\ where both name it.
: FAR-END ( ^syntax n n -- n )
   {: state x:n v:n :}
   state x NODE-A@ {: s:n :} state x NODE-C@ {: o:n :}
   state s v NUMBER-NAMED? 0= if s exit then
   state o v NUMBER-NAMED? if 0 else o then ;

\ Whether the left links not yet taken go on as one chain from variable v,
\ reached by link at (-1: none); sets k's end where another node names it.
: LINKS-CHAIN? ( ^plan ^once-key ^VEC:vector<n> n n n -- bool )
   {: plan k:^ links:^ v:n at:n left:n :}
   plan TREE {: state :}
   state links v at NAMING {: count:n next:n :}
   count 1 <> if false exit then
   links next VEC:AT @ {: x:n :}
   state x v FAR-END {: o:n :}
   o 0= if false exit then
   state o VARIABLE? 0= if left 1 = exit then
   state o NODE-K N-VAR <> if false exit then
   state o NODE-VALUE@ {: w:n :}
   plan o FOUND-VAR {: var:n :}
   var 0< 0= if plan var SCOPE-BOUND? else false then {: bound:bool :}
   state links w next NAMING drop 0= if
      state state x NODE-B@ OP-ONE-OR-MORE OP?
      left 1 = and state x NODE-C@ o = and 0= if false exit then
      state o ALONE? if true exit then
      bound links VEC:COUNT 2 < or if false exit then
      x k ONCE-KEY-END ! true exit
   then
   bound if false exit then
   plan k links w next left 1- RECURSE ;

\ Whether each link walks the end link's operand, which holds no sequence,
\ from the key to an object of its own, never the key, indexed by subject.
: ONE-WAY? ( ^plan ^once-key ^VEC:vector<n> -- bool )
   {: plan k:^ links:^ :}
   plan TREE {: state :}
   state state k ONCE-KEY-END @ NODE-B@ NODE-A@ {: e:n :}
   state e [: OP-SEQUENCE OP? ;] SOME-NODE? if false exit then
   state k ONCE-KEY-OWN @ NODE-VALUE@ {: key:n :}
   links VEC:COUNT 0 ?do
      links i VEC:AT @ {: x:n :}
      state state state x NODE-B@ NODE-A@ e SAME-PATH? 0=
      state state x NODE-C@ key NUMBER-NAMED? or if false unloop exit then
      state state x NODE-C@ VARIABLE-NUMBER {: v:n :}
      links VEC:COUNT i 1+ ?do
         state state links i VEC:AT @ NODE-C@ v NUMBER-NAMED?
         if false unloop unloop exit then
      loop
   loop
   plan e false true INDEXED-STEPS? ;

\ Whether the relation's FROM and WHERE, read again at the statement's
\ WITH, read the same rows, on the conditions the file header gives.
: REPLAYS? ( ^plan -- bool )
   {: plan :}
   plan TREE {: state :}
   plan ROW-FREE?
   plan PLAN-HOME @ plan PLAN-CTES @ = and
   state state SYNTAX-ROOT @ VOLATILE? 0= and
   state state state SYNTAX-ROOT @ NODE-B@ READ-ORDERED? 0= and ;

\ Sets k to the key of a chain the group's links form; whether they do.
: CHAIN-KEY? ( ^plan ^once-key n -- bool )
   {: plan k:^ group:n :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: links:^ :}
   plan group links +CHAIN-LINKS
   links VEC:COUNT 0 ?do
      links i VEC:AT @ {: x:n :}
      plan k state x NODE-A@ +END-KEY and
      plan k state x NODE-C@ +END-KEY and
   loop
   k ONCE-KEY-OUTER @ 0< 0= and
   dup if
      drop state k ONCE-KEY-OWN @ NODE-VALUE@ {: key:n :}
      state group [: state swap key NUMBER-NAMED? ;] ZERO-ENDS?
      plan k links key -1 links VEC:COUNT LINKS-CHAIN? and
      dup k ONCE-KEY-END @ 0<> and if
         drop plan k links ONE-WAY? plan REPLAYS? and
      then
   then
   work mark ARENA:CUT ;

\ Whether the group's members but its FILTERs are each a walk WALK-END-VAR
\ keys alike; sets k to that key.
: ENDS-KEY? ( ^plan ^once-key n -- bool )
   {: plan k:^ group:n :}
   plan TREE {: state :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER <> if
         plan k x +ONCE-KEY 0= if false exit then
      then state list NODE-B@
   repeat drop
   k ONCE-KEY-OUTER @ 0< 0= ;

\ The key of the group's EXISTS where it is answered once, as the file
\ header says; none where it is not.
: ONCE-KEY ( ^plan n -- nullable<once-key> )
   {: plan group:n :}
   plan TREE {: state :}
   state group VOLATILE? if NULLABLE:NONE exit then
   plan AL [type] once-key ALLOC:NEW {: k:^ :}
   -1 k ONCE-KEY-OUTER !
   plan k group ENDS-KEY? 0= if
      -1 k ONCE-KEY-OUTER !
      plan k group CHAIN-KEY? 0= if NULLABLE:NONE exit then
   then
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = if
         plan x [: plan k rot UNKEYED? ;] READS-ANY?
         if NULLABLE:NONE exit then
      then state list NODE-B@
   repeat drop
   k NULLABLE:SOME ;

\ A SELECT DISTINCT of the variable nodes of list names over the group, at
\ its token.
: ONCE-SELECT ( ^plan n n -- n )
   {: plan group:n names:n :}
   plan TREE {: state :}
   state N-SELECT NEW-QUERY {: query:n :}
   state query state group NODE-TOKEN@ NODE-TOKEN!
   state query F-DISTINCT NODE-FLAGS!
   state query names NODE-A!  state query names QUERY-NAMES!
   state query group NODE-B! query ;

\ Whether a join on r's FROM reaches the scope's own layer: r has a FROM,
\ the layer is r's bindings, no OPTIONAL's copy, and no volatile EXISTS's row.
: ROW-SCOPE? ( ^plan ^relation -- bool )
   {: plan r:^ :}
   r RELATION-FROM @ EMPTY? if false exit then
   plan PLAN-ROW @ STR:LEN 0<> if false exit then
   plan PLAN-SCOPE @ MATCH nullable
      none OF false ENDOF
      some OF LAYER-BINDINGS @ r RELATION-BINDINGS @ = ENDOF
   ;MATCH ;

\ Group n's anchor at k's end, none where statically empty. Its keys replay
\ r's FROM and WHERE, since a statement CTE reads no row of r.
: KEY-NODES ( ^plan n ^relation ^once-key -- nullable<anchor> )
   {: plan n:n r:^ k:^ :}
   plan TREE {: state :}
   k ONCE-KEY-OWN @ {: key:n :}  k ONCE-KEY-END @ {: x:n :}
   state x NODE-C@ {: end:n :}
   state N-PATH s" *" state state x NODE-B@ NODE-A@ 0 state SYNTAX-CURSOR @
      OPERATOR-NODE {: star:n :}
   plan key key star end TRIPLE-NODE {: t:n :}
   plan t GROUP-NODE {: g:n :}
   plan g state end 0 CONS ONCE-SELECT {: q:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs bs k ONCE-KEY-OUTER @ FIND-VAR VEC:AT {: b:^ :}
   plan PLAN-ANCHOR @ {: anchor :}  plan PLAN-ONCE @ {: once:n :}
   plan PLAN-OUTER @ {: outer :}  plan PLAN-MERGING @ {: merging:n :}
   plan PLAN-REGION @ {: enclosing :}
   plan NESTED-REGION {: rg:^ :}
   rg NULLABLE:SOME plan PLAN-REGION !
   plan AL {: al:^ :} plan TEXTS {: was:^ :}
   rg REGION-ALLOCATOR plan PLAN-AL ! plan PLAN-STATEMENT @ plan PLAN-TEXTS !
   plan AL 1 BINDINGS-IN {: cols:^ :}  b cols COPY-BINDING
   plan AL [type] anchor ALLOC:NEW {: a:^ :}
   g a ANCHOR-GROUP !  plan b r DISTINCT-OF a ANCHOR-TABLE !
   cols a ANCHOR-COLS !  key a ANCHOR-NODE !  false a ANCHOR-BOUNDS !
   a NULLABLE:SOME plan PLAN-ANCHOR !  g plan PLAN-ONCE !
   NULLABLE:NONE plan PLAN-OUTER !  0 plan PLAN-MERGING !
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   plan items q SUBQUERY-ITEM
   anchor plan PLAN-ANCHOR !  once plan PLAN-ONCE !
   outer plan PLAN-OUTER !  merging plan PLAN-MERGING !
   plan PLAN-STATEMENT @ {: st:^ :}
   items 0 VEC:AT {: it:^ :}
   it ITEM-COLUMNS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: cs:^ :}
         cs VEC:COUNT 0= if NULLABLE:NONE else
            st TEXTS-AL @ [type] anchor ALLOC:NEW {: d:^ :}
            n d ANCHOR-GROUP !  plan it ITEM-TABLE @ ONCE-TABLE d ANCHOR-TABLE !
            cs st TEXTS-AL @ st COPY-COLUMNS d ANCHOR-COLS !
            end d ANCHOR-NODE !  true d ANCHOR-BOUNDS !  d NULLABLE:SOME
         then
      ENDOF
   ;MATCH {: answer :}
   al plan PLAN-AL ! was plan PLAN-TEXTS !
   enclosing plan PLAN-REGION !
   rg END-REGION answer ;

\ Compiles ONCE-SELECT's query unsubstituted under k's anchor, merging its
\ group's EXISTS, walks too; LEFT JOINs r ON the key; appends if matched. A
\ group with no solution binds no key: nothing of it is written.
: ONCE+ ( ^plan n ^relation bool ^once-key -- )
   {: plan query:n r:^ negated:bool k:^ :}
   plan TREE query NODE-B@ {: group:n :}
   plan PLAN-OUT @ {: out:^ :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan PLAN-UNJOINED @ plan PLAN-SUBPLANS @ {: held:bool counted:n :}
   plan PLAN-READS @ plan PLAN-NEST-READS @ {: reads:n nested:n :}
   k ONCE-KEY-END @ 0<> if plan group r k KEY-NODES else NULLABLE:NONE then
   {: anchor :}
   plan PLAN-ANCHOR @ {: around :}  anchor plan PLAN-ANCHOR !
   plan PLAN-OUTER @ {: outer :}  NULLABLE:NONE plan PLAN-OUTER !
   plan PLAN-MERGING @ {: merging:n :}  plan PLAN-ONCE @ {: once:n :}
   group plan PLAN-MERGING !  group plan PLAN-ONCE !
   plan AL 0 [type] item VEC:NEW {: items:^ :}
   plan items query SUBQUERY-ITEM  outer plan PLAN-OUTER !
   merging plan PLAN-MERGING !  once plan PLAN-ONCE !  around plan PLAN-ANCHOR !
   items 0 VEC:AT {: it:^ :}
   it ITEM-COLUMNS @ MATCH nullable none OF exit ENDOF some OF ENDOF
   ;MATCH {: cols:^ :}
   cols VEC:COUNT 0= if
      plan PLAN-SCREENS @ screens VEC:RESIZE-N
      held plan PLAN-UNJOINED !  counted plan PLAN-SUBPLANS !
      reads plan PLAN-READS !  nested plan PLAN-NEST-READS !
      negated if out s" true" +SQL else out s" false" +SQL then exit
   then
   plan it ITEM-TABLE @ THROUGH-CTE {: body:^ :}
   plan NEXT-ALIAS {: alias:str :}
   plan alias cols ALIASED 0 VEC:AT {: g:^ :}
   r RELATION-FROM @ {: from:^ :}
   r s"  LEFT JOIN " +JOIN  body from alias +AS-OF
   plan NEW-CLAUSE {: on:^ :}
   r RELATION-BINDINGS @ {: bs:^ :}
   plan bs bs g BINDING-VAR @ FIND-VAR VEC:AT g on +MEETS drop
   from s"  ON " +TEXT  plan from on +CLAUSE  1 r +TABLES
   negated if out s" NOT " +SQL then  plan g +IS-BOUND ;

\ A keyed nest's level: its call and group, a node of the variable it reads
\ from outside, and its holder's index in the levels, -1 for the first.
STRUCTURE nest-level DERIVE addr
   FIELD call n  FIELD group n  FIELD node n  FIELD parent n
;STRUCTURE

\ Pushes to nodes each variable node at or below top whose number none
\ there has.
: +VAR-NODES ( ^plan n ^VEC:vector<n> -- )
   {: plan top:n nodes:^ :} plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :} state node NODE-K N-SELECT = if
         state node QUERY-NAMES begin dup 0<> while
            {: list:n :} plan state list NODE-A@ nodes RECURSE
            state list NODE-B@
         repeat drop 0
      else
         state node NODE-K N-VAR = if
            false nodes VEC:COUNT 0 ?do
               state nodes i VEC:AT @ NODE-VALUE@ state node NODE-VALUE@ = or
            loop 0= if node nodes VEC:PUSH ! then
         then
         state node NODE-PARTS {: one:n two:n three:n next:n :}
         plan one nodes RECURSE  plan two nodes RECURSE
         plan three nodes RECURSE  next
      then
   repeat drop ;

\ Whether a member of the group, FILTERs aside, names variable number k.
: MEMBER-NAMES? ( ^plan n n -- bool )
   {: plan group:n k:n :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: nodes:^ :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER <> if plan x nodes +VAR-NODES then
      state list NODE-B@
   repeat drop
   false nodes VEC:COUNT 0 ?do
      state nodes i VEC:AT @ NODE-VALUE@ k = or
   loop work mark ARENA:CUT ;

\ Whether variable node v is bound outside the group of level at: by a
\ member of a level's group above it, or by the scope.
: NEST-OUTSIDE? ( ^plan ^VEC:vector<nest-level> n n -- bool )
   {: plan levels:^ at:n v:n :}
   at 0< if
      plan v FOUND-VAR {: var:n :}
      var 0< if false exit then
      plan plan PLAN-SCOPE @ var BOUND-IN NULLABLE:SOME?
      plan plan PLAN-OUTER @ var BOUND-IN NULLABLE:SOME? or exit
   then
   levels at VEC:AT {: l:^ :}
   plan l NEST-LEVEL-GROUP @ plan TREE v NODE-VALUE@ MEMBER-NAMES?
   if true exit then
   plan levels l NEST-LEVEL-PARENT @ v RECURSE ;

\ Whether a triple of each branch of pattern node, its verb a path only where
\ paths, or a VALUES with no UNDEF in its column names variable number k.
: NAMED-ALWAYS? ( ^syntax n n bool -- bool )
   {: state node:n k:n paths:bool :}
   state node NODE-K {: kind:n :}
   kind N-VALUES = if
      0 state node NODE-A@ begin dup 0<> while
         {: i:n list:n :}
         state state list NODE-A@ k NUMBER-NAMED? if
            state state node NODE-B@ i UNDEF-AT? 0= exit
         then
         i 1+ state list NODE-B@
      repeat 2drop false exit
   then
   kind N-TRIPLE = kind N-OBJECTS = or if
      paths 0= state state node 1 PART NODE-K N-PATH = and if false exit then
      3 0 do
         state state node i PART k NUMBER-NAMED? if true unloop exit then
      loop
      kind N-OBJECTS <> if false exit then
      state state node NODE-D@ k LIST-NAMED? exit
   then
   kind N-UNION = if
      state state node NODE-A@ k paths RECURSE
      state state node NODE-B@ k paths RECURSE and exit
   then
   kind N-GROUP <> if false exit then
   state node NODE-A@ begin dup 0<> while
      {: list:n :} state state list NODE-A@ k paths RECURSE if true exit then
      state list NODE-B@
   repeat drop false ;

\ Pushes to calls an EXISTS call ending the walk found; any other leaf
\ walks on.
: +CALL-LEAF ( ^VEC:vector<n> ^syntax n -- ^VEC:vector<n> n )
   {: calls:^ state leaf:n :}
   state leaf NODE-K N-CALL = if
      state leaf EXISTS-CALL? if leaf calls VEC:PUSH ! calls 0 exit then
   then calls state leaf OPERAND ;

\ Whether a variable node of nodes has number k.
: NAMED-IN? ( ^syntax ^VEC:vector<n> n -- bool )
   {: state nodes:^ k:n :}
   false nodes VEC:COUNT 0 ?do state nodes i VEC:AT @ NODE-VALUE@ k = or loop ;

\ Whether a FILTER, BIND or MINUS at or below pattern top, or an OPTIONAL
\ below where the walk began (top too if below), names k, outside sub-SELECTs.
: SCOPED-READ? ( ^plan n n bool -- bool )
   {: plan top:n k:n below:bool :}
   plan TREE {: state :}
   top begin dup 0<> while
      {: node:n :} state node NODE-K {: kind:n :}
      kind N-FILTER = kind N-BIND = or kind N-MINUS = or
      kind N-OPTIONAL = below node top <> or and or if
         plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
         plan WORK-AL 0 [type] n VEC:NEW {: nodes:^ :}
         plan node nodes +VAR-NODES
         state nodes k NAMED-IN? {: reads:bool :}  work mark ARENA:CUT
         reads exit
      then
      kind N-SELECT = if false exit then
      state node NODE-PARTS {: one:n two:n three:n next:n :}
      plan one k true RECURSE if true exit then
      plan two k true RECURSE if true exit then
      plan three k true RECURSE if true exit then
      next
   repeat drop false ;

\ Whether a level of group may be keyed by key node v, as the file header
\ says.
: KEYED-AT? ( ^plan n n -- bool )
   {: plan group:n v:n :}
   plan TREE {: state :}
   state v NODE-VALUE@ {: k:n :}
   state group k false NAMED-ALWAYS? 0= if false exit then
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER <> if
         plan x k false SCOPED-READ? if false exit then
      then state list NODE-B@
   repeat drop true ;

\ Whether the query, or the sub-SELECT whose body compiles, stops at its first
\ rows: the innermost ASK or query level that orders, groups or limits decides.
: STOPS-EARLY? ( ^plan -- bool )
   {: plan :}
   plan TREE {: state :}
   plan PLAN-LEVELS @ {: ls:^ :}
   ls VEC:COUNT begin dup 0<> while
      1- {: k:n :}  ls k VEC:AT LEVEL-QUERY {: query:n :}
      query 0<> if
         state query NODE-K N-ASK = if true exit then
         state query NODE-D@ {: list:n :}
         state list N-ORDER HOLDS-KIND? plan query GROUPS? or
         if false exit then
         state list N-LIMIT HOLDS-KIND? if true exit then
      then k
   repeat drop false ;

\ The node of the one variable member shares with the rest of group or the
\ key node where member is tested only for existence, else 0.
: TESTED-END ( ^plan n n n -- n )
   {: plan group:n member:n key:n :}
   plan TREE {: state :}
   state member NODE-K N-TRIPLE <> if 0 exit then
   state member 0 PART {: s:n :}  state member 2 PART {: o:n :}
   state s VARIABLE? state o VARIABLE? and
   state state member 1 PART VARIABLE? 0= and 0= if 0 exit then
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: rest:^ :}  key rest VEC:PUSH !
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      x member <> if plan x rest +VAR-NODES then
      state list NODE-B@
   repeat drop
   plan WORK-AL 0 [type] n VEC:NEW {: own:^ :}  plan member own +VAR-NODES
   0 0 own VEC:COUNT 0 ?do
      own i VEC:AT @ {: x:n :}
      state rest state x NODE-VALUE@ NAMED-IN? if drop x swap 1+ swap then
   loop {: count:n v:n :}
   work mark ARENA:CUT
   count 1 <> if 0 exit then
   state v NODE-VALUE@ {: k:n :}
   k state key NODE-VALUE@ = state group NODE-A@ begin dup 0<> while
      {: seen:bool list:n :} state list NODE-A@ {: x:n :}
      x member <> if state x k true NAMED-ALWAYS? else false then seen or
      state list NODE-B@
   repeat drop {: named:bool :}
   named 0= if 0 exit then
   state s NODE-VALUE@ state v NODE-VALUE@ = {: forward:bool :}
   forward if s else o then {: end:n :}
   plan state member 1 PART forward 0= true INDEXED-STEPS? if end else 0 then ;

\ Where level at holds further levels, puts a FILTER of its EXISTS in place
\ of a member tested only for existence; levels gains it as a positive leaf.
: +TESTED-LEVEL ( ^plan ^VEC:vector<nest-level> n -- )
   {: plan levels:^ at:n :}
   plan TREE {: state :}
   levels at VEC:AT {: l:^ :}
   l NEST-LEVEL-GROUP @ {: group:n :}  l NEST-LEVEL-CALL @ {: call:n :}
   l NEST-LEVEL-NODE @ {: key:n :}
   0 0 state group NODE-A@ begin dup 0<> while
      {: member:n v:n list:n :}
      v 0= if
         state list NODE-A@ {: x:n :}  plan group x key TESTED-END {: y:n :}
         y 0<> if x y else member v then
      else member v then
      state list NODE-B@
   repeat drop {: member:n v:n :}
   v 0= if exit then
   state call NODE-TOKEN@ {: token:n :}
   state state member 0 CONS token LIST-CALL {: c:n :}
   state N-FILTER ADD-NODE {: f:n :}
   state f c NODE-A!  state f token NODE-TOKEN!
   0 state group NODE-A@ begin dup 0<> while
      {: kept:n list:n :} state list NODE-A@ {: x:n :}
      x member = if f else x then {: y:n :}  state y kept CONS
      state list NODE-B@
   repeat drop {: kept:n :}
   state N-GROUP ADD-NODE {: g:n :}
   state g state group NODE-TOKEN@ NODE-TOKEN!
   state g state kept REVERSE NODE-A!  g l NEST-LEVEL-GROUP !
   levels VEC:PUSH {: p:^ :}
   c p NEST-LEVEL-CALL !  state c NODE-A@ p NEST-LEVEL-GROUP !
   v p NEST-LEVEL-NODE !  at p NEST-LEVEL-PARENT ! ;

\ Whether two members of group but FILTERs and MINUSes name a variable but
\ key node v that one of them binds maybe, as the file header says.
: JOINS-MAYBE? ( ^plan n n -- bool )
   {: plan group:n v:n :}
   plan TREE {: state :}
   plan WORK-ARENA {: work:^ :} work ARENA:MARK {: mark:n :}
   plan WORK-AL 0 [type] n VEC:NEW {: vars:^ :}  plan group vars +VAR-NODES
   false vars VEC:COUNT 0 ?do
      state vars i VEC:AT @ NODE-VALUE@ {: k:n :}
      k state v NODE-VALUE@ <> if
         false false 0 state group NODE-A@ begin dup 0<> while
            {: sure:bool maybe:bool count:n list:n :}
            state list NODE-A@ {: x:n :}  state x NODE-K {: kind:n :}
            work ARENA:MARK {: here:n :}
            plan WORK-AL 0 [type] n VEC:NEW {: nodes:^ :}
            plan x nodes +VAR-NODES
            kind N-FILTER <> kind N-MINUS <> and state nodes k NAMED-IN? and
            {: names:bool :}
            work here ARENA:CUT
            kind N-BIND = if names state state x NODE-A@ CONSTANT? and
            else state x k true NAMED-ALWAYS? then {: always:bool :}
            names sure 0= and always 0= and maybe or {: open:bool :}
            sure always or  open  count names if 1+ then
            state list NODE-B@
         repeat drop rot drop {: opened:bool many:n :}
         opened many 1 > and or
      then
   loop work mark ARENA:CUT ;

\ Pushes to levels call's level below parent, those its group's FILTERs'
\ calls make and +TESTED-LEVEL's; whether each is keyed.
: NEST-LEVELS? ( ^plan ^VEC:vector<nest-level> n n n -- bool )
   {: plan levels:^ call:n group:n parent:n :}
   plan TREE {: state :}
   state call OP-NOT-EXISTS OP? 0= if false exit then
   state group VOLATILE? if false exit then
   parent 0< plan STOPS-EARLY? and if false exit then
   plan AL 0 [type] n VEC:NEW {: nodes:^ :}
   plan group nodes +VAR-NODES
   0 0 nodes VEC:COUNT 0 ?do
      nodes i VEC:AT @ {: v:n :}
      plan levels parent v NEST-OUTSIDE? if drop v swap 1+ swap then
   loop {: count:n node:n :}
   count 1 <> if false exit then
   parent 0< if plan node KEY-VAR 0< if false exit then
   else
      state levels parent VEC:AT NEST-LEVEL-GROUP @
      state node NODE-VALUE@ true NAMED-ALWAYS? 0= if false exit then
   then
   plan group node KEYED-AT? 0= if false exit then
   levels VEC:PUSH {: l:^ :}
   call l NEST-LEVEL-CALL !  group l NEST-LEVEL-GROUP !
   node l NEST-LEVEL-NODE !  parent l NEST-LEVEL-PARENT !
   levels VEC:COUNT 1- {: at:n :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = if
         plan AL 0 [type] n VEC:NEW state state x NODE-A@ [: +CALL-LEAF ;] WALK
         {: calls:^ :}
         calls VEC:COUNT 0 ?do
            calls i VEC:AT @ {: c:n :}
            plan levels c state c NODE-A@ at RECURSE
            0= if false unloop exit then
         loop
      then state list NODE-B@
   repeat drop
   levels VEC:COUNT at 1+ > if
      plan group node JOINS-MAYBE? if false exit then
      plan levels at +TESTED-LEVEL
   then true ;

\ Whether FILTER x holds an EXISTS call.
: EXISTS-FILTER? ( ^plan n -- bool )
   {: plan x:n :}
   plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW state state x NODE-A@ [: +CALL-LEAF ;] WALK
   VEC:COUNT 0<> ;

\ A group of the group's members but its FILTERs that hold an EXISTS call.
: BARE-GROUP ( ^plan n -- n )
   {: plan group:n :}
   plan TREE {: state :}
   0 state group NODE-A@ begin dup 0<> while
      {: kept:n list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = plan x EXISTS-FILTER? and
      if kept else state x kept CONS then
      state list NODE-B@
   repeat drop {: kept:n :}
   state N-GROUP ADD-NODE {: g:n :}
   state g state group NODE-TOKEN@ NODE-TOKEN!
   state g state kept REVERSE NODE-A! g ;

\ What answer makes of the relation make builds in frame f under anchor a,
\ unsubstituted; their region ends once answer has copied out what it keeps.
\ The texts' region is their own: a nested group's end on rg's would cut them.
: KEY-TABLE ( ^plan n n n nullable<anchor> [ -- ^relation ]
      [ ^relation n -- nullable<anchor> ] -- nullable<anchor> )
   {: plan group:n names:n f:n a make answer :}
   plan group names ONCE-SELECT {: q:n :}
   plan PLAN-ANCHOR @ {: around :}  plan PLAN-ONCE @ {: once:n :}
   plan PLAN-OUTER @ {: outer :}  plan PLAN-MERGING @ {: merging:n :}
   plan PLAN-FILTERING @ {: level :}
   plan PLAN-FRAME @ {: frame:n :}  plan PLAN-SCOPE @ {: scope :}
   plan PLAN-OUT @ {: out:^ :}  plan PLAN-WHOLE @ {: whole:n :}
   plan PLAN-SELECTING @ {: selecting:n :}
   plan PLAN-FROM-SCREEN @ {: first:n :}
   plan PLAN-REGION @ {: enclosing :}
   plan NESTED-REGION {: rg:^ :}
   rg NULLABLE:SOME plan PLAN-REGION !
   plan AL {: al:^ :}  plan TEXTS {: was:^ :}
   plan PLAN-MERGES @ VEC:COUNT {: merges:n :}
   rg REGION-ALLOCATOR plan PLAN-AL !
   plan OWN-REGION {: tr:^ :}  tr REGION-ALLOCATOR NEW-FRAMED plan PLAN-TEXTS !
   a plan PLAN-ANCHOR !  0 plan PLAN-ONCE !
   NULLABLE:NONE plan PLAN-OUTER !  0 plan PLAN-MERGING !
   NULLABLE:NONE plan PLAN-FILTERING !  q plan PLAN-SELECTING !
   f plan PLAN-FRAME !
   plan EDGE-SELECT q NULLABLE:NONE NULLABLE:NONE PUSH-LEVEL
   plan PLAN-SCREENS @ VEC:COUNT plan PLAN-FROM-SCREEN !
   make execute {: r:^ :}
   plan plan TREE names NODE-A@ FOUND-VAR {: var:n :}
   plan POP-LEVEL
   around plan PLAN-ANCHOR !  once plan PLAN-ONCE !
   outer plan PLAN-OUTER !  merging plan PLAN-MERGING !
   level plan PLAN-FILTERING !  selecting plan PLAN-SELECTING !
   scope plan PLAN-SCOPE !
   out plan PLAN-OUT !  whole plan PLAN-WHOLE !  first plan PLAN-FROM-SCREEN !
   \ answer reads its variables in f.
   r var answer execute {: set :}  frame plan PLAN-FRAME !
   al plan PLAN-AL !  was plan PLAN-TEXTS !  enclosing plan PLAN-REGION !
   plan merges CUT-MERGES
   tr END-REGION rg END-REGION set ;

\ The index of var's binding in r, -1 where r is statically empty or leaves
\ var unbound.
: BOUND-AT ( ^relation n -- n )
   {: r:^ var:n :}
   r RELATION-EMPTY? var 0< or if -1 exit then
   r RELATION-BINDINGS @ var FIND-VAR ;

\ An anchor of the statement's texts on the materialized CTE of t, its
\ columns cols.
: SET-ANCHOR ( ^plan ^rel ^VEC:vector<binding> -- nullable<anchor> )
   {: plan t:^ cols:^ :}
   plan PLAN-STATEMENT @ {: st:^ :}
   st TEXTS-AL @ [type] anchor ALLOC:NEW {: d:^ :}
   plan t ONCE-TABLE d ANCHOR-TABLE !
   cols st TEXTS-AL @ st COPY-COLUMNS d ANCHOR-COLS !
   0 d ANCHOR-GROUP !  0 d ANCHOR-NODE !  false d ANCHOR-BOUNDS !
   d NULLABLE:SOME ;

\ The set of the distinct values of var over r; none where BOUND-AT is -1.
: KEY-DISTINCT ( ^plan ^relation n -- nullable<anchor> )
   {: plan r:^ var:n :}
   r var BOUND-AT {: k:n :}
   k 0< if NULLABLE:NONE exit then
   r RELATION-BINDINGS @ k VEC:AT {: b:^ :}
   plan AL 1 BINDINGS-IN {: cols:^ :}  b cols COPY-BINDING
   plan plan b r DISTINCT-OF cols SET-ANCHOR ;

\ The rows of r projecting var and each variable a FILTER of tests reads;
\ none where BOUND-AT is -1.
: KEY-ROWS ( ^plan ^relation n ^VEC:vector<n> -- nullable<anchor> )
   {: plan r:^ var:n tests:^ :}
   r var BOUND-AT {: key:n :}
   key 0< if NULLABLE:NONE exit then
   r RELATION-BINDINGS @ {: bs:^ :}
   plan AL bs VEC:COUNT BINDINGS-IN {: cols:^ :}
   bs VEC:COUNT 0 ?do
      i {: k:n :}
      k key = tests VEC:COUNT 0 ?do
         plan tests i VEC:AT @ [: bs swap FIND-VAR k = ;] READS-ANY? or
      loop if bs k VEC:AT cols COPY-BINDING then
   loop
   plan NEW-SQL {: out:^ :}  out s" (SELECT" +TEXT
   cols VEC:COUNT 0 ?do
      i 0<> if out s" ," +TEXT then
      cols i VEC:AT {: c:^ :}  plan out c c BINDING-SHAPE @ true +COLUMN-AS
   loop
   plan out r +FROM-WHERE  out s" )" +TEXT
   plan out cols SET-ANCHOR ;

\ A relation of the rows of g's table.
: ANCHOR-ROWS ( ^plan ^anchor -- ^relation )
   {: plan g:^ :}
   plan NEXT-ALIAS {: alias:str :}
   plan NEW-SQL {: from:^ :}  g ANCHOR-TABLE @ from alias +AS-OF
   plan from plan NEW-CLAUSE plan alias g ANCHOR-COLS @ ALIASED RELATION-OF
   {: r:^ :}  1 r +TABLES r ;

\ Appends g, a body EXISTS-BODY compiled with home, as a fenced SELECT whose
\ list xt writes; does the body's duty for the screens from screens on.
: +KEYED-BODY ( ^plan ^rel ^relation ^ctes body-flags n [ ^rel -- ] -- )
   {: plan t:^ g:^ home:^ flags screens:n list :}
   plan home HOME-FIRST {: first :}
   first NULLABLE:SOME? if plan NEW-SQL dup first +WITH t swap +REL then
   t s" SELECT" +SQL  t list execute
   g RELATION-FROM @ {: f:^ :}
   f EMPTY? 0= if t s"  FROM " +SQL t f +REL then
   plan t g RELATION-WHERE @ +WHERE  t s"  OFFSET 0)" +SQL
   flags BODY-FLAGS-UNMAKE {: screened:bool unmet:bool met:bool probed:bool :}
   plan screens probed false BODY-DUTY RUN-BODY-DUTY ;

\ The rows of a's table for which call's group has a solution, node's variable
\ bound to the row's key: one EXISTS per key, fenced where kept.
: KEY-EXISTS ( ^plan n n ^anchor bool -- ^relation )
   {: plan call:n node:n a:^ kept:bool :}
   plan a ANCHOR-ROWS {: r:^ :}
   plan node VAR >U32 r RELATION-BINDINGS @ 0 VEC:AT BINDING-VAR !
   plan PLAN-SCOPE @ {: scope :}  plan PLAN-OUT @ {: out:^ :}
   plan PLAN-CONJUNCT @ {: conjunct:n :}  0 plan PLAN-CONJUNCT !
   plan AL plan r RELATION-BINDINGS @ SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan NEW-SQL {: v:^ :}  v plan PLAN-OUT !
   kept if
      plan PLAN-REGION @ {: enclosing :}  plan AL {: al:^ :}
      plan TEXTS {: was:^ :}
      plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
      plan call plan TREE call NODE-A@ EDGE-EXISTS plan call CALL-FACTS
      EXISTS-BODY
      {: g:^ rg:^ flags recs home:^ body:n holds:bool :}
      g RELATION-EMPTY? {: none:bool :}
      none 0= if
         v s" EXISTS (" +SQL
         plan v g home flags screens [: s"  1" +SQL ;] +KEYED-BODY
         v +SUBPLAN  1 plan PLAN-SUBPLANS +!
      then
      al plan PLAN-AL !  was plan PLAN-TEXTS !  enclosing plan PLAN-REGION !
      rg END-REGION  none
   else
      plan call plan TREE call NODE-A@ true false true
      plan call true true JOINED-EXISTS? plan call CALL-FACTS false +EXISTS-OF
   then {: empty:bool :}
   out plan PLAN-OUT !  scope plan PLAN-SCOPE !  conjunct plan PLAN-CONJUNCT !
   empty if true r RELATION-EMPTY! r exit then
   plan r RELATION-WHERE @ v +CONDITION r ;

\ The rows of a's table, each beside group's rows with node's variable bound
\ to the row's key; its columns are the key and each variable tests read.
: KEY-LATERAL ( ^plan n n n ^anchor ^VEC:vector<n> -- ^relation )
   {: plan call:n group:n node:n a:^ tests:^ :}
   plan a ANCHOR-ROWS {: r:^ :}
   plan node VAR {: key:n :}
   r RELATION-BINDINGS @ {: bs:^ :}  key >U32 bs 0 VEC:AT BINDING-VAR !
   plan PLAN-SCOPE @ {: scope :}  plan PLAN-OUT @ {: out:^ :}
   plan PLAN-CONJUNCT @ {: conjunct:n :}  0 plan PLAN-CONJUNCT !
   plan AL plan bs SEEN NULLABLE:SOME plan PLAN-SCOPE !
   plan NEW-SQL {: t:^ :}  t plan PLAN-OUT !
   \ The body's region ends before r is read, and its end would cut what r's
   \ region gains meanwhile: the columns are the statement's.
   plan PLAN-STATEMENT @ {: st:^ :}  st TEXTS-AL @ 0 BINDINGS-IN {: cols:^ :}
   plan PLAN-REGION @ {: enclosing :}  plan AL {: al:^ :}
   plan TEXTS {: was:^ :}
   plan PLAN-SCREENS @ VEC:COUNT {: screens:n :}
   plan call group EDGE-EXISTS plan call CALL-FACTS EXISTS-BODY
   {: g:^ rg:^ flags recs home:^ body:n holds:bool :}
   out plan PLAN-OUT !  scope plan PLAN-SCOPE !  conjunct plan PLAN-CONJUNCT !
   g RELATION-EMPTY? {: empty:bool :}
   empty if s" " else plan NEXT-ALIAS then {: alias:str :}
   empty 0= if
      g RELATION-BINDINGS @ {: gs:^ :}
      gs VEC:COUNT 0 ?do
         gs i VEC:AT {: b:^ :}  b BINDING-VAR @ {: var:n :}
         false tests VEC:COUNT 0 ?do
            plan tests i VEC:AT @ [: var = ;] READS-ANY? or
         loop var key <> and if b cols COPY-BINDING then
      loop
      t s" (" +SQL
      plan t g home flags screens [:
         cols VEC:COUNT 0 ?do
            i 0<> if dup s" ," +SQL then
            plan over cols i VEC:AT dup BINDING-SHAPE @ +COLUMN
         loop drop ;] +KEYED-BODY
      st TEXTS-AL @ plan PLAN-AL !
      cols VEC:COUNT 0 ?do
         cols i VEC:AT {: c:^ :}  plan c alias c SET-COLUMN
      loop
   then
   al plan PLAN-AL !  was plan PLAN-TEXTS !  enclosing plan PLAN-REGION !
   rg END-REGION
   empty if true r RELATION-EMPTY! r exit then
   cols VEC:COUNT 0 ?do cols i VEC:AT bs COPY-BINDING loop
   r s"  CROSS JOIN LATERAL " +JOIN 1 r +TABLES
   t r RELATION-FROM @ alias +AS-OF r ;

\ g's rows that pass the FILTERs tests.
: TESTED-ROWS ( ^plan ^anchor ^VEC:vector<n> -- ^relation )
   {: plan g:^ tests:^ :}
   plan g ANCHOR-ROWS {: r:^ :}
   plan PLAN-SCREENS @ VEC:COUNT {: first:n :}
   plan r tests false TESTED
   plan first plan PLAN-SCREENS @ VEC:COUNT r RELATION-WHERE @ SUBPLAN-REACH
   SETTLE r ;

\ A names list of node, then of each variable node the FILTERs tests read
\ that a member of group names, each name once.
: ROW-NAMES ( ^plan n n ^VEC:vector<n> -- n )
   {: plan group:n node:n tests:^ :}
   plan TREE {: state :}
   plan AL 0 [type] n VEC:NEW {: nodes:^ :}  node nodes VEC:PUSH !
   tests VEC:COUNT 0 ?do plan tests i VEC:AT @ nodes +VAR-NODES loop
   0 nodes VEC:COUNT 1 ?do
      {: rest:n :} nodes i VEC:AT @ {: x:n :}
      plan group state x NODE-VALUE@ MEMBER-NAMES?
      if state x rest CONS else rest then
   loop {: rest:n :}
   state node rest CONS ;

\ Level at's key set among a's keys, none where statically empty; its levels'
\ sets first. Its compiles share a frame, so G's columns are its variables.
: LEVEL-SET ( ^plan ^VEC:vector<nest-level> n ^anchor bool
      -- nullable<anchor> )
   {: plan levels:^ at:n a:^ given:bool :}
   plan TREE {: state :}
   levels at VEC:AT {: l:^ :}
   l NEST-LEVEL-GROUP @ {: group:n :}  l NEST-LEVEL-NODE @ {: node:n :}
   1 plan PLAN-SERIAL +! plan PLAN-SERIAL @ {: frame:n :}
   false levels VEC:COUNT at 1+ ?do
      levels i VEC:AT NEST-LEVEL-PARENT @ at = or
   loop 0= if
      state l NEST-LEVEL-CALL @ OP-NOT-EXISTS OP? 0= given or {: kept:bool :}
      plan group state node 0 CONS frame NULLABLE:NONE
      [: plan l NEST-LEVEL-CALL @ node a kept KEY-EXISTS ;]
      [: plan -rot plan AL 0 [type] n VEC:NEW KEY-ROWS ;] KEY-TABLE exit
   then
   \ The levels below at, positive ones first.
   plan AL 0 [type] n VEC:NEW {: order:^ :}
   2 0 do
      i 0= {: first:bool :}
      levels VEC:COUNT at 1+ ?do
         levels i VEC:AT {: c:^ :}
         c NEST-LEVEL-PARENT @ at =
         state c NEST-LEVEL-CALL @ OP-NOT-EXISTS OP? first xor and
         if i order VEC:PUSH ! then
      loop
   loop
   plan AL 0 [type] n VEC:NEW {: tests:^ :}
   plan AL 0 [type] n VEC:NEW {: passed:^ :}
   state group NODE-A@ begin dup 0<> while
      {: list:n :} state list NODE-A@ {: x:n :}
      state x NODE-K N-FILTER = plan x EXISTS-FILTER? and if
         x tests VEC:PUSH !
         false order VEC:COUNT 0 ?do
            levels order i VEC:AT @ VEC:AT NEST-LEVEL-CALL @ {: c:n :}
            state c OP-NOT-EXISTS OP? 0= state x NODE-A@ c = and or
         loop if x passed VEC:PUSH ! then
      then
      state list NODE-B@
   repeat drop
   plan group BARE-GROUP {: bare:n :}
   given if
      plan bare plan group node tests ROW-NAMES frame NULLABLE:NONE
      [: plan l NEST-LEVEL-CALL @ bare node a tests KEY-LATERAL ;]
   else
      node a ANCHOR-NODE !  bare a ANCHOR-GROUP !
      plan bare plan group node tests ROW-NAMES frame a NULLABLE:SOME
      [: plan bare NULLABLE:NONE CLOSED ;]
   then
   [: plan -rot tests KEY-ROWS ;] KEY-TABLE {: rows :}
   order VEC:COUNT 0 ?do
      order i VEC:AT @ {: k:n :}  levels k VEC:AT {: c:^ :}
      state c NEST-LEVEL-CALL @ OP-NOT-EXISTS OP? passed VEC:COUNT 0<> and
      {: tested:bool :}
      rows MATCH nullable
         none OF NULLABLE:NONE ENDOF
         some OF {: g:^ :}
            plan bare state c NEST-LEVEL-NODE @ 0 CONS frame NULLABLE:NONE
            tested if [: plan g passed TESTED-ROWS ;]
            else [: plan g ANCHOR-ROWS ;] then
            [: plan -rot KEY-DISTINCT ;] KEY-TABLE
            MATCH nullable
               none OF NULLABLE:NONE ENDOF
               some OF {: r:^ :} plan levels k r given RECURSE ENDOF
            ;MATCH
         ENDOF
      ;MATCH {: set :}
      plan PLAN-NESTS @ VEC:PUSH {: s:^ :}
      c NEST-LEVEL-CALL @ s NEST-SET-CALL !
      c NEST-LEVEL-NODE @ s NEST-SET-NODE !  set s NEST-SET-SET !
   loop
   rows MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: g:^ :}
         plan bare state node 0 CONS frame NULLABLE:NONE
         [: plan g tests TESTED-ROWS ;]
         [: plan -rot KEY-DISTINCT ;] KEY-TABLE
      ENDOF
   ;MATCH ;

: ANCHOR-GIVEN? ( ^plan ^relation n -- bool )
   {: plan r:^ var:n :}
   r RELATION-BINDINGS @ {: bs:^ :}
   bs var FIND-VAR {: k:n :}
   k 0< if false exit then
   bs k VEC:AT BINDING-ANCHORED? ;

\ Whether the list holds the CTE.
: CTE-LISTED? ( ^ctes ^cte -- bool )
   {: list:^ c:^ :}
   list CTES-FIRST @ begin
      MATCH nullable
         none OF false exit ENDOF
         some OF {: x:^ :} x c = if true exit then x CTE-NEXT @ ENDOF
      ;MATCH
   again ;

\ Whether the list holds each CTE the rel, or a rel it links, reads.
: LISTS-READS? ( ^ctes ^rel -- bool )
   {: list:^ r:^ :}
   r REL-NEEDS@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: d:^ :}
            d NEED-CTE @ MATCH nullable
               none OF ENDOF
               some OF list swap CTE-LISTED? 0= if false exit then ENDOF
            ;MATCH
            d NEED-NEXT @ true
         ENDOF
      ;MATCH
   while repeat drop
   r REL-FIRST@ begin
      MATCH nullable
         none OF NULLABLE:NONE false ENDOF
         some OF {: p:^ :}
            p PIECE-REL @ MATCH nullable
               none OF ENDOF
               some OF list swap RECURSE 0= if false exit then ENDOF
            ;MATCH
            r p NEXT-PIECE true
         ENDOF
      ;MATCH
   while repeat drop true ;

\ Writes the key sets of call's nest where it is keyed, as the file header
\ says, r's keys those of the scope's binding r replays at the WITH. A CTE
\ r reads that the WITH lists only later, as an OPTIONAL arm's union does,
\ leaves the nest unkeyed: the key set, listed now, could not read it.
: NEST-SETS ( ^plan n n -- )
   {: plan call:n group:n :}
   plan PLAN-FILTERING @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: r:^ :}
   plan r ROW-SCOPE? r RELATION-TABLES @ WIDEST-WINDOW < and plan REPLAYS? and
   0= if exit then
   plan AL 0 [type] nest-level VEC:NEW {: levels:^ :}
   plan levels call group -1 NEST-LEVELS? 0= if exit then
   levels VEC:COUNT 2 < if exit then
   levels 0 VEC:AT NEST-LEVEL-NODE @ {: node:n :}
   plan node FOUND-VAR {: key:n :}
   plan TEXTS {: was:^ :}  plan PLAN-STATEMENT @ {: st:^ :}
   st plan PLAN-TEXTS !
   r RELATION-BINDINGS @ {: bs:^ :}
   bs bs key FIND-VAR VEC:AT {: b:^ :}
   plan b r DISTINCT-OF {: keys:^ :}
   plan PLAN-CTES @ keys LISTS-READS? 0= if was plan PLAN-TEXTS ! exit then
   st TEXTS-AL @ [type] anchor ALLOC:NEW {: a:^ :}
   plan keys ONCE-TABLE a ANCHOR-TABLE !
   st TEXTS-AL @ 1 BINDINGS-IN {: cols:^ :}  b cols COPY-BINDING
   cols a ANCHOR-COLS !  false a ANCHOR-BOUNDS !
   plan PLAN-NESTS @ {: sets:^ :}  sets VEC:COUNT {: from:n :}
   plan levels 0 a plan r key ANCHOR-GIVEN? LEVEL-SET {: set :}
   false sets VEC:COUNT from ?do
      sets i VEC:AT {: s:^ :}
      levels VEC:COUNT 1 ?do
         levels i VEC:AT {: l:^ :}
         l NEST-LEVEL-PARENT @ 0= l NEST-LEVEL-CALL @ s NEST-SET-CALL @ = and
         s NEST-SET-SET @ NULLABLE:SOME? and or
      loop
   loop {: live:bool :}
   set NULLABLE:SOME? live and 0= if
      sets from VEC:RESIZE-N  was plan PLAN-TEXTS ! exit
   then
   sets VEC:PUSH {: s:^ :}
   call s NEST-SET-CALL !  node s NEST-SET-NODE !  set s NEST-SET-SET !
   was plan PLAN-TEXTS ! ;

\ Appends call's EXISTS as its key's membership in its key set, where it
\ has one and the scope binds the key; whether it did.
: NEST-MEMBER+ ( ^plan n -- bool )
   {: plan call:n :}
   plan TREE {: state :}
   plan PLAN-NESTS @ {: sets:^ :}
   -1 sets VEC:COUNT 0 ?do
      sets i VEC:AT NEST-SET-CALL @ call = if drop i then
   loop {: at:n :}
   at 0< if false exit then
   sets at VEC:AT {: s:^ :}
   plan s NEST-SET-NODE @ FOUND-VAR {: var:n :}
   var 0< if false exit then
   plan plan PLAN-SCOPE @ var BOUND-IN MATCH nullable
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: b:^ :}
   plan PLAN-OUT @ {: out:^ :}
   state call OP-NOT-EXISTS OP? {: negated:bool :}
   s NEST-SET-SET @ MATCH nullable
      none OF negated if out s" true" +SQL else out s" false" +SQL then ENDOF
      some OF {: d:^ :}
         plan NEXT-ALIAS {: alias:str :}
         plan alias d ANCHOR-COLS @ ALIASED 0 VEC:AT {: g:^ :}
         plan NEW-CLAUSE {: on:^ :}  plan b g on +MEETS drop
         negated if out s" NOT " +SQL then
         out s" EXISTS (SELECT 1 FROM " +SQL  d ANCHOR-TABLE @ out alias +AS-OF
         plan out on +WHERE  out s" )" +SQL
      ENDOF
   ;MATCH true ;

\ Appends call's EXISTS as the file header says: a keyed nest's membership,
\ answered once, of its parts where it splits, or whole, the first that may.
: EXISTS+ ( ^plan n -- )
   {: plan call:n :}
   plan TREE {: state :}
   state call NODE-A@ {: group:n :}
   plan call NEST-MEMBER+ if exit then
   plan group ONCE-KEY MATCH nullable
      none OF ENDOF
      some OF {: k:^ :}
         plan PLAN-FILTERING @ MATCH nullable
            none OF ENDOF
            some OF {: r:^ :}
               plan r ROW-SCOPE? r RELATION-TABLES @ WIDEST-WINDOW < and if
                  plan plan group state k ONCE-KEY-OWN @ 0 CONS ONCE-SELECT r
                  state call OP-NOT-EXISTS OP? k ONCE+ exit
               then
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH
   plan call group NEST-SETS
   plan call NEST-MEMBER+ if exit then
   plan PLAN-CONJUNCT @ {: c:n :}
   c 0<> if state c WHOLE-EXISTS else 0 false then
   {: whole:n empty:bool :}
   \ A negated whole conjunct is kept apart: an anti join may rescan its
   \ inner rows per row, unparameterized.
   whole call = empty and {: anti:bool :}
   whole call = anti 0= and {: conjunct:bool :}
   anti 0= if plan call group conjunct SPLIT+ if exit then then
   conjunct dup if
      drop plan group [: plan plan PLAN-SCOPE @ rot BOUND-IN NULLABLE:SOME? ;] READS-ANY?
   then {: row:bool :}
   plan call conjunct row JOINED-EXISTS? {: edge :}
   plan call group conjunct anti row edge plan call CALL-FACTS +EXISTS-CALL
   drop ;

;package
