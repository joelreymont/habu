\ store.f - the store description a host reads once with READ-STORE into
\ the records the compiler walks, and the keys text each compile reads.
\ The description is a JSON object:
\ `bytes`, an integer above 0 written without a fraction or exponent, the
\ byte limit; `shapes`, an object naming
\ each shape `{"in": f, "out": f, "holds": h, "type": t, "day": f}`, f a
\ SQL function called as f(x), `in` from a term to the shape's native
\ value, NULL and never an error for every term that is no value's `out`,
\ and `out` back, NULL for NULL, h, optional,
\ "uri" or an array of datatype IRIs (a plain literal's is xsd:string, a
\ language-tagged one's rdf:langString), absent for any term, t,
\ optional, a string, the SQL type of its native values, as a key set's
\ type names its array's, and `day`, optional, from a native value to
\ a `date`, NULL for a value whose term is no xsd:date; or `{"within":
\ name}`, a part of shape name, taking its `in`, `out`, `holds`, `type`
\ and `day`; a chain of `within` ends at a shape that has none, its
\ root. A part's optional `values`, a non-empty array of distinct strings
\ without U+0000, each a constant's text as the keys text writes it and
\ listed by the nearest shape up its chain that lists any: the part holds
\ exactly the terms of its parent whose text it lists, so no typed or
\ language-tagged literal. A shape of type numeric holding xsd:integer and
\ xsd:decimal holds the integer term for a whole value and the decimal one
\ otherwise, so its values are finite, and their text is at most 16,383 bytes;
\ one of type timestamptz holding xsd:dateTime holds, for each value, a term
\ whose sparql.instant is that value, so its values are finite; one of type
\ time holding xsd:time holds, for each value, a term
\ whose sparql.time_of_day is that value; one of type boolean holding
\ xsd:boolean holds the xsd:boolean literal `true` for true and `false`
\ for false; one with a `day` holds, for
\ each value whose term is an xsd:date, a term whose sparql.instant is
\ the midnight UTC of its `day`; one of type text holding xsd:string holds the
\ plain literal of its text. The columns of shapes of type text share one
\ collation, and it is deterministic. Different shapes hold disjoint terms
\ unless one is within the other, directly or through parts; parts of one parent
\ are disjoint. Optionally `keys`, an object naming each key set t, a
\ SQL array type whose elements `,` delimits (every built-in type but box).
\ Optionally `parameterized`, an array naming key sets of `keys`: a statement
\ takes such a set's keys as a parameter, so statements differing only in them
\ share one text; it writes the others' keys as literals for the planner.
\ `sources`, an array of triple sources `{"from", "graph", "s", "p", "o"}`:
\ `from` a SQL FROM item the statement aliases, `graph` null for the default
\ graph or a uri term, and each slot `{"col": c, "shape": name}`, c a SQL
\ column name of `from`, emitted as written, holding native values of a shape
\ in `shapes`, or `{"term": t}`, a constant uri or literal term. In s or p, as
\ an RDF subject or predicate is an IRI, a term is a uri and a column's or
\ `cols` entry's shape lists no datatype in `holds`. A datatype, in `holds` or
\ a term, is an IRI: no byte of it is a space, a control byte or one of
\ "\<>{}|^`. A source whose own tests are boolean columns of one SQL table
\ gives, in place of `from`, `rows`, `{"from": F, "where": c, "scope": d}`,
\ F a SQL FROM item the statement aliases and c and d, d optional, those
\ columns: its `from` is F's rows where c and d are true. A statement that
\ fixes its `indexed` subject slot, or a column its `follows` lists, by
\ constants reads F by that comparison and by c, unless it writes c into a
\ column it filters the read's rows by, and may read it by constants it gives
\ other columns of that row too, and tests d after the read; one that fixes
\ it by a column of a read so fixed may. A read that several sources of F
\ share, as a count per graph's, reads F by the comparison and any such
\ constants alone and tests each source's c after the read. PostgreSQL can
\ probe a union of such sources by index only where it plans each F as one
\ table with no row test, and columns of shapes of one root have one SQL type
\ in every F.
\ Of F's rows where c is true, d is true in each whose column k, of a slot
\ keyed on k, of a `cols` entry keyed on k whose `guard`, if it has one, is
\ true there, or of the `carries` of a slot whose value the row holds in F's
\ subject column or in a column its `follows` lists, holds one of the key
\ set's keys, and in each whose subject column holds a value that the subject
\ column of a row of a source with `scope`, its c and d true, holds; a
\ statement reads such rows without testing d. `rows`' optional `"implies":
\ [c1, ...]` lists boolean columns of F, each true in every row of F where c,
\ and d where given, are true; a statement may read a row so tested as another
\ source's without testing the listed columns.
\ `rows`' optional `"follows": [k1, ...]`, given with `scope`, lists columns
\ of F other than its subject column, each read by a slot or `cols` entry of
\ the source's `p` or `o`, for which the subject column's rule holds: of F's
\ rows where c is true, d is true in each whose column ki holds a value that
\ the subject column of a row of a source with `scope`, its c and d true,
\ holds; a statement reads such rows without testing d.
\ `rows`' optional `"scan": S` is a SQL FROM item with F's columns whose rows
\ where c is true, and d where given, are F's rows where they are true, each
\ column F's value; a statement reads S of a source with `scope` only where it
\ tests d. The statement's own groups and distinct solutions read S in place
\ of F where every row of the source's `from` reaches them, no test above them
\ but one reading an aggregate narrows their rows, and no reader stops before
\ the last.
\ Every source reading F, by `from` or `rows`, names one S, or none does.
\ A source's optional `"table"`, a string that is not empty, names the table
\ its rows come from, a name no statement holds. Two sources of one table
\ whose `s` slots are one column, `unique` in each, read for one subject the
\ same row where each holds it, each column a `key` or `guard` of either names
\ holding one value in both: a host names one table for two sources only
\ where this holds, and an `only` holds across them. A source without `table`
\ is of the table its `from` text names, with `rows` the `from` built of F, c
\ and d.
\ A column slot's optional `"key": {"col": k, "set": name}` names a key set in
\ `keys`: a row holds constant c in the slot exactly where column k of
\ `from` is one of c's keys, and a constant the set does not list is in no
\ row of the slot. A key's optional `"lookup": {"from": F2, "on": c2}` names
\ another SQL FROM item F2 the statement aliases, with at most one row per
\ value of its column c2: the slot's `col` is then F2's, and in a row of `from`
\ whose column k holds x the slot's value is that column of F2's row whose c2
\ is x; where k is NULL or F2 has no such row, the slot has no value there. A
\ subject slot has no `lookup`. A keyed slot's shape holds only IRIs or only
\ xsd:string literals, the terms a key set can list. A column slot's
\ optional `"unique"`, a boolean, is true where no two rows of `from`, nor with
\ `rows` two rows of F, hold one value in the column, and its optional
\ `"notnull"`, a boolean, true where no row of `from` holds NULL in it. A
\ column slot's optional `"indexed"`, a boolean, is true where an index of
\ `from`, with `rows` of F for the source's rows, finds the rows whose column
\ holds a given value as a statement compares it, through `digest` where the
\ slot has one; absent or false, it says nothing. A
\ column slot's or a `cols` entry's optional `"present": c` names a boolean
\ column of `from`, true exactly in the rows where the slot's column holds a
\ value, false elsewhere, never NULL: where the conditions on the slot's own
\ row test the column `IS NOT NULL`, they test c instead, which a statistic
\ on c can estimate. A column slot's optional `"carries": {"p": t, "graph": g,
\ "key": {"col": k, "set": name}}` names a key set in `keys`, t, a uri term as
\ `{"term": t}` writes it, and g, optional, a graph as a source's `graph`
\ writes it, without it the slot's own: in each row of `from`, and with `rows`
\ in each row of F whatever its c and d hold, whose column holds x, the union
\ of that graph's sources whose s is a `unique` column slot, p the term t and
\ o a keyed slot, or a `cols` whose entries are keyed, holds (x, t, y) exactly
\ where the row's column k, in an entry where its `guard`, if it has one, is
\ true, is one of y's keys in the set, y a constant; `rows`' F holds column
\ k too.
\ A column slot's or a `cols` entry's optional `"digest": f`, f a SQL
\ function name, holds where f(x) = f(y) is true wherever x = y is, for values
\ of the column: where a statement requires `column = v` in SQL, v a constant's
\ or a term's value or one a filter computes once for the statement, or
\ the column one of constants' values, and no key or pair match tests it,
\ it also compares f(column) with f(v), so an index on f(column) finds the
\ rows. Its optional `"fragments": f`, f a SQL function name, holds where
\ f(NULL, false) is NULL and f(x, false) @> f(l, true) is true for every text
\ x that contains l, with or without lower or upper COLLATE "pg_unicode_fast"
\ applied to either, a NULL f(l, true) saying nothing: a text match of the
\ column with a literal l holding a byte above 0x7F also tests it, so an index
\ on f(column, false) finds the rows.
\ A slot `{"cols": [e1, e2, ...]}` lists two or more
\ column slots without `carries` or `notnull`, its entries: at most
\ one of them holds a value in a row, and it holds the slot's value; a row
\ where none does holds no triple. An entry holds its column's value, NULL
\ being none; an entry of an `o` slot's `cols` with the optional `"guard": g`,
\ g a boolean column of `from`, holds it only in the rows where g is true, so
\ its column may hold a value where g is not and another entry holds the
\ slot's. Such a value of c, its column, is a native value of the shape's root
\ too, which the shape's functions, `digest` and `pair` answer without an
\ error: PostgreSQL may call them on c before it tests g. A statement reads the
\ entry in the source's one FROM item and matches a constant there as
\ `g AND c = v`. Its optional `"notnull"`, a boolean, is true where every row
\ of `from` holds a value in one of its entries. A `carries` beside `cols`
\ holds for the slot's value, whichever entry holds it. An entry of an `o`
\ slot's `cols` may have a `key` {"col": k, "set": name} without `lookup`; an
\ entry of an `s` or `p` slot's has none. A row holds constant c in a keyed
\ entry exactly where its `guard`, if it has one, is true and column k is one
\ of c's keys in the set, and a constant the set does not list is in no row of
\ the entry: a statement matches such a constant as `g AND k = <keys>`, or by
\ `g` and a `pair` where one pairs it.
\ An entry's optional `"only": {"col": k, "set": name}` names a key set in
\ `keys`, whose keys go unread: in a row of `from` that holds an IRI i in
\ a slot or `cols` entry keyed on column k, where its `guard`, if it has one,
\ is true, of the same table, where the set of some entry of this slot lists
\ i, the slot's value is in an entry whose set lists i; an IRI none of them
\ lists says nothing. An
\ entry's optional `"pair": {"col": k, "call": f}`, f a SQL function
\ name: in a row of `from`, f(k, c), c the entry's column, is an element
\ of f(K, v) exactly where column k is one of K and c holds v, K an array
\ of the type of a key set on k and v a native value of the entry's
\ shape; any read of the row may give the IRI whose keys are K, and several
\ values v join their f(K, v) with `||`. A host declares `pair` only where
\ an index and statistics on f(k, c) exist.
\ Optionally `ordered`, an array of SQL function names: each f holds where
\ f(x) <= f(v) is true wherever x <= v is, and f(x) >= f(v) wherever x >= v
\ is, x a value of a column whose `digest` is f and v a value a statement
\ compares with it in SQL; a name no slot's `digest` gives says nothing.
\ `keys` and `shapes` come before `sources`, and no object holds a member the
\ format does not name.
\ A column name is one part, a function name parts joined by `.`, and a
\ type name parts joined by `.`, then optionally `(n)` or `(n,m)`, n and m
\ digits, then any number of `[]`, nothing between; a part is an identifier
\ or a non-empty "…" name, as read below. No FROM item holds a parameter
\ reference: the compile numbers the statement's parameters from $1. A
\ description not in the format is the host's defect, rejected with
\ JSON:E-MEMBER at its place.
\ A FROM item closes each parenthesis it opens and no other. One that is a
\ name, or a call of one or more arguments, each a '…' string holding
\ neither `''` nor `\` or a token that starts with a digit, which `label =>`
\ may precede and `::type` follow, is written where it is read. Any other is
\ written once at the statement's head as `(SELECT * FROM F)`, where no
\ column or qualifier of the statement's is in scope, and read by name;
\ PostgreSQL plans it in place unless it calls a volatile function, which
\ makes it one evaluation per statement.
\ The keys text is a JSON object naming key sets of `keys`, each `{c: a}`,
\ c a constant's text: an IRI, or the lexical form of a plain xsd:string
\ literal (written `"x"` or `"x"^^xsd:string`), and a, a string, c's keys
\ as PostgreSQL writes a one-dimensional array with lower bound 1, no
\ element NULL, or in its place `{"keys": a, "ends": [r, s]}`, which adds
\ c's fan: its rows r and distinct subjects s, whole numbers from 0; a
\ language-tagged or otherwise typed literal is never listed, and a set the
\ text leaves out lists no constant. A keys text not in this form, or
\ naming a set `keys` does not declare, a set twice or a constant twice in
\ one set, is rejected the same way.
\ A SQL text is read for parameter references forward from its start in
\ the states of PostgreSQL's lexer, scan.l, with standard_conforming_strings
\ on, its default: an identifier, a letter, `_` or a byte past 127 then
\ those, digits and `$`; '…' with '' doubled, and E'…', a backslash
\ escaping the next byte, where the `E` starts a token (B'…', X'…', N'…'
\ and U&'…' read as '…'), each continued by a `'` after whitespace holding
\ a line break; "…" with "" doubled, and U&"…" as it; $tag$…$tag$; `--` to
\ the line's end; nested `/* */`. None holds a reference; elsewhere `$` and
\ digits is one. A SQL text ends outside any quote or comment, since the
\ statement goes on after it.
\ STORAGE CLASS. CALLER-OWNED: the store lives in the arena READ-STORE is
\ given, a keys text's members and their fans in the compile's; their spans
\ lie there or borrow the text read, which outlives them.

require src/lib/arena.f
require src/lib/vector.f
require src/lib/allocator.f
require src/lib/string.f
require src/lib/map.f
require src/lib/json/write.f
require src/lib/memory.f
require src/lib/adt/option.f
require src/lib/adt/nullable.f
require src/lib/json/read.f
require src/lib/map-core.f
require src/lib/sort.f
require src/lib/sparql/lex.f
require src/lib/sparql-term.f
require src/lib/sparql/iri.f
require src/lib/sparql/write.f

package SPARQL

STRUCTURE datatype DERIVE addr FIELD iri str ;STRUCTURE

\ The terms a shape holds: any, the uris, or the literals of its datatypes.
ENUM holds
   VARIANT any ;VARIANT
   VARIANT uris ;VARIANT
   VARIANT literals FIELD datatypes ^VEC:vector<datatype> ;VARIANT
;ENUM

\ What a shape's values are, fixed by its type and the literals it holds.
ENUM class DERIVE eq none numbers strings booleans instants times ;ENUM

STRUCTURE fan DERIVE addr
   FIELD rows n
   FIELD subjects n
;STRUCTURE

\ A key set member's name and the SQL array literal of its keys.
STRUCTURE member DERIVE addr FIELD name str FIELD keys str ;STRUCTURE

\ root is the shape's own index, or for a part its parent's root; parent
\ indexes the shape it is within, -1 for a root.
STRUCTURE shape DERIVE addr
   FIELD in str
   FIELD out str
   FIELD holds holds
   FIELD type str
   FIELD class class
   FIELD day str
   FIELD root n
   FIELD parent n
   \ The texts its terms are limited to, as members with empty keys
   \ sorted by name; none for no limit.
   FIELD values nullable<VEC:vector<member>>
;STRUCTURE

STRUCTURE key-set DERIVE addr
   FIELD name str
   FIELD type str
   FIELD parameterized bool  \ whether `parameterized` names the set
;STRUCTURE

\ set indexes the store's key sets.
STRUCTURE key DERIVE addr
   FIELD col str
   FIELD set n
   \ The `lookup`'s FROM item and its column, both empty for none.
   FIELD from str
   FIELD on str
   FIELD part n  \ its slot's, 1 p or 2 o; 0 for a subject's, an `only` or a `cols` entry's
   FIELD slot-col str  \ its slot's col where part is set, else empty
   \ The `lookup` item's place in the store's heads, -1 for one written where
   \ it is read; 0 and unread in a key without a `lookup`.
   FIELD lookup-head n
;STRUCTURE

STRUCTURE pair DERIVE addr FIELD col str FIELD call str ;STRUCTURE

\ A `carries`: its p term's text, its key and its graph's text, empty for the
\ default graph.
STRUCTURE carry DERIVE addr
   FIELD p str
   FIELD key ^key
   FIELD graph str
;STRUCTURE

\ shape indexes the store's shapes. A term slot's text is its term's, its
\ other fields empty, none, false or 0; a column slot's text is empty.
STRUCTURE slot DERIVE addr
   FIELD col str
   FIELD shape n
   FIELD key nullable<key>
   FIELD only nullable<key>
   FIELD pair nullable<pair>
   FIELD unique bool
   FIELD indexed bool
   FIELD notnull bool
   FIELD digest str  \ empty for none
   FIELD fragments str  \ empty for none
   FIELD present str  \ empty for none
   FIELD carries nullable<carry>
   FIELD guard str  \ a `cols` entry's `guard`, empty for none
   FIELD text str
;STRUCTURE

: SLOT-TERM? ( ^slot -- bool ) SLOT-TEXT @ STR:LEN 0<> ;

: SLOT-NOTNULL? ( ^slot -- bool ) SLOT-NOTNULL @ ;

: SLOT-UNIQUE? ( ^slot -- bool ) SLOT-UNIQUE @ ;

: SLOT-INDEXED? ( ^slot -- bool ) SLOT-INDEXED @ ;

\ Where a `rows` call's F holds a string literal, its quotes included.
STRUCTURE call-string DERIVE addr FIELD from n FIELD end n ;STRUCTURE

\ An F that is one function call whose arguments hold a string literal, and
\ those literals in order.
STRUCTURE rows-call DERIVE addr
   FIELD text str
   FIELD strings ^VEC:vector<call-string>
;STRUCTURE

\ A description source; its records are from first to before end in the
\ store's sources. The store's origins hold one string for each `from`,
\ `table` and `unscoped` text.
STRUCTURE origin DERIVE addr
   FIELD from str
   FIELD table str  \ its `table`, else its `from`
   FIELD unscoped str  \ F's rows where c is true, for a source with `scope`; else empty
   FIELD rows str  \ its `rows` F, empty for a source without `rows`
   FIELD call n  \ F's place in the store's calls, -1 for no such call
   \ F's place in the store's heads, -1 for an F written where it is read;
   \ F the `rows` F where there is one, else `from`.
   FIELD head n
   FIELD where str  \ its `rows` c, empty for a source without `rows`
   FIELD scope str  \ its `rows` d, else empty
   FIELD implies ^VEC:vector<str>  \ its `rows`' `implies`, else empty
   FIELD follows ^VEC:vector<str>  \ its `rows`' `follows`, else empty
   FIELD scan str  \ its `rows` S, else empty
   FIELD graph str  \ empty for the default graph
   FIELD notnull n  \ bit k where slot k, 0 s to 2 o, is a `notnull` `cols`
   FIELD first n
   FIELD end n
;STRUCTURE

\ Whether two `from`, `table` or `unscoped` texts of one store's origins are
\ equal.
: ONE-SQL? ( str str -- bool ) {: a:str b:str :}
   a str> drop b str> drop =  a STR:LEN b STR:LEN = and ;

\ A record: one combination of its origin's slot alternatives, which the
\ store's arena holds once for each origin, or once for a run of
\ consecutive origins whose alternatives at one position are equal.
STRUCTURE source DERIVE addr
   FIELD s ^slot
   FIELD p ^slot
   FIELD o ^slot
   FIELD origin ^origin
;STRUCTURE

public

STRUCTURE store OPAQUE DERIVE addr
   FIELD limit n
   FIELD shapes ^VEC:vector<shape>
   FIELD keys ^VEC:vector<key-set>
   FIELD ordered ^VEC:vector<str>
   FIELD sources ^VEC:vector<source>
   \ Records whose `p` is a term, by its text, then record order: one
   \ IRI's records are a run.
   FIELD terms ^VEC:vector<n>
   \ Records whose `p` is a column, by their graph's text, then record
   \ order: one graph's records are a run.
   FIELD columns ^VEC:vector<n>
   FIELD graphs ^VEC:vector<n>  \ each named graph's first record, in order
   \ Each slot's term text and each named graph's text once, as members
   \ with empty keys sorted by name.
   FIELD texts ^VEC:vector<member>
   \ Per text of `texts`, the count of `terms` whose `p` text sorts before
   \ it, then `terms`' count: text m's run is runs[m] to before runs[m+1].
   FIELD runs ^VEC:vector<n>
   FIELD calls ^VEC:vector<rows-call>  \ each `rows` F that is one, once
   FIELD heads ^VEC:vector<str>  \ each FROM item the statement writes once at its head, once
   FIELD names bool  \ whether WRITES-NAME? holds of a SQL text of the description
;STRUCTURE

private

\ Each seen field below holds bit k for member k of its object read.

\ A shape's name and place, and for a part its `within`, kept until the
\ shapes' `}`.
STRUCTURE shape-item DERIVE addr
   FIELD seen n
   FIELD name str
   FIELD place JSON:place
   FIELD within str
   FIELD within-at JSON:place
   FIELD values-at JSON:place
;STRUCTURE

\ A slot or a column of `cols` while it is read; each -at field is the
\ place of its member's value.
STRUCTURE slot-read DERIVE addr
   FIELD seen n
   FIELD entry bool  \ a column of `cols`
   FIELD col str
   FIELD shape n
   FIELD text str  \ the `term`'s text
   FIELD uri bool  \ the `term` is a uri
   FIELD key nullable<key>
   FIELD only nullable<key>
   FIELD pair nullable<pair>
   FIELD unique bool
   FIELD indexed bool
   FIELD notnull bool
   FIELD digest str
   FIELD fragments str
   FIELD present str
   FIELD carries nullable<carry>
   FIELD guard str
   FIELD col-at JSON:place
   FIELD shape-at JSON:place
   FIELD term-at JSON:place
   FIELD cols-at JSON:place
   FIELD key-at JSON:place
   FIELD only-at JSON:place
   FIELD pair-at JSON:place
   FIELD unique-at JSON:place
   FIELD indexed-at JSON:place
   FIELD notnull-at JSON:place
   FIELD digest-at JSON:place
   FIELD present-at JSON:place
   FIELD carries-at JSON:place
   FIELD guard-at JSON:place
   FIELD fragments-at JSON:place
;STRUCTURE

\ A term while it is read; its `}`, where its type is known, checks
\ `datatype` and `xml:lang`. A -text field is false for a value not a string.
STRUCTURE term-read DERIVE addr
   FIELD seen n
   FIELD uri bool
   FIELD value str
   FIELD datatype str
   FIELD lang str
   FIELD datatype-text bool
   FIELD lang-text bool
   FIELD datatype-at JSON:place
   FIELD lang-at JSON:place
;STRUCTURE

STRUCTURE source-read DERIVE addr
   FIELD seen n
   FIELD from str
   FIELD table str
   FIELD unscoped str
   FIELD rows str
   FIELD where str
   FIELD scope str
   FIELD scan str
   FIELD graph str
   FIELD notnull n
;STRUCTURE

\ A description source's origin, first and end unset, and its records in
\ PLACE-ENTRY's order, origin unset.
STRUCTURE record-block DERIVE addr
   FIELD origin origin
   FIELD records ^VEC:vector<source>
;STRUCTURE

\ A `carries` read, checked once every source is: the place of its
\ `p`'s value, whether it names no graph, so its source's `}` gives it, and
\ the place of its `graph`'s value where it names one.
STRUCTURE carry-read DERIVE addr
   FIELD carry ^carry
   FIELD place JSON:place
   FIELD own bool
   FIELD graph-at JSON:place
;STRUCTURE

\ What only the read needs, in work but what the store keeps: work ends
\ after the read, and no record kept points in.
STRUCTURE reading DERIVE addr
   FIELD store ^store
   FIELD arena ^ARENA:arena
   FIELD work ^ARENA:arena
   FIELD seen n
   FIELD leaf n  \ members seen of a `key`, `only`, `pair` or `rows`
   FIELD lookup n  \ members seen of a `lookup`
   FIELD lookup-at JSON:place  \ the last `lookup` read
   FIELD carry n  \ members seen of a `carries`
   FIELD carries ^VEC:vector<carry-read>
   FIELD escapes n  \ bit k for a term's member k whose string held an escape
   FIELD text ^VEC:vector<u8>  \ a key or string decoded, until the next
   FIELD items ^VEC:vector<shape-item>  \ until the shapes' `}`
   FIELD types ^VEC:vector<datatype>  \ a shape's `holds`, until its `]`
   FIELD sets ^VEC:vector<key-set>
   \ A keys text set's members' fans in read order, in work, none until one
   \ gives them; until the set's `}`.
   FIELD fans nullable<VEC:vector<nullable<fan>>>
   \ Each key set's fans by its index, none until a set gives them.
   FIELD set-fans nullable<VEC:vector<nullable<VEC:vector<nullable<fan>>>>>
   FIELD ordered ^VEC:vector<str>
   FIELD parameterized ^VEC:vector<str>  \ the names `parameterized` lists
   FIELD parameterized-at ^VEC:vector<JSON:place>  \ each one's place
   FIELD implies ^VEC:vector<str>  \ the source's `rows`' `implies`, until its block
   FIELD follows ^VEC:vector<str>  \ the source's `rows`' `follows`, until its block
   FIELD follows-at ^VEC:vector<JSON:place>  \ each `follows` column's place
   FIELD places ^n  \ a MAP of each shape's name to its index in shapes
   FIELD named ^n  \ a MAP of each named graph's text to its first record
   FIELD graphs ^VEC:vector<n>  \ each named graph's first record, in order
   FIELD called ^n  \ a MAP of each call's text to its place in calls
   FIELD scans ^n  \ a MAP of each F a source reads to its first source's block
   FIELD calls ^VEC:vector<rows-call>
   FIELD headed ^n  \ a MAP of each written-once item's text to its place in heads
   FIELD heads ^VEC:vector<str>
   FIELD sql-places ^n  \ a MAP of each text in sql-texts to its place there
   FIELD sql-texts ^VEC:vector<str>  \ origins' `from`, `table` and `unscoped` texts
   FIELD blocks ^VEC:vector<record-block>  \ one for each source, in order
   FIELD records n  \ the records the blocks hold
   FIELD writer ^JSON:writer  \ Writes a term text with an escape.
   FIELD s ^VEC:vector<slot>  \ s, p and o: the source's slots' alternatives
   FIELD p ^VEC:vector<slot>
   FIELD o ^VEC:vector<slot>
   \ The previous source's s, p and o alternatives as the store keeps them,
   \ empty before the first source.
   FIELD kept-s ^VEC:vector<slot>
   FIELD kept-p ^VEC:vector<slot>
   FIELD kept-o ^VEC:vector<slot>
   FIELD slot ^slot-read
   FIELD entry ^slot-read
   FIELD term ^term-read
   FIELD source ^source-read
   FIELD terms n  \ records whose `p` is a term
   FIELD columns n  \ records whose `p` is a column
;STRUCTURE

\ A map at mp that takes n entries without growing.
: MAP-FOR ( ^^n n ^ARENA:arena -- )
   {: mp:^ k:n arena :}
   arena ARENA:ALLOCATOR k 1 max 2 * >COUNT MAP:IN mp ! ;

: SAVE$ ( str ^ARENA:arena -- str ) {: text:str arena :}
   text str> {: from:^ u:n :}
   arena u ARENA:ALLOC {: out:^ len:n :}
   from out u BYTE-COPY out len >str ;

: BIT ( n -- n ) 1 swap lshift ;

: BIT? ( n n -- bool ) BIT and 0<> ;

: REPEAT-REJECT ( JSON:place -- )
   s" each member once" s" remove the repeated member, keeping one"
   JSON:REJECT-PLACE ;

\ Marks member k in the mask at m, the reader on its key, rejected there
\ when k is marked; leaves the reader on the member's value.
: MARK ( JSON:reader ^n n -- JSON:reader ) {: m:^ k:n :}
   m @ k BIT? if JSON:READ-PLACE REPEAT-REJECT then
   m @ k BIT or m !
   JSON:READ-NEXT drop ;

\ At an object's `}`: rejects it unless member k is in mask m, want
\ naming the member.
: NEED ( JSON:reader n n str -- JSON:reader ) {: m:n k:n want:str :}
   m k BIT? if exit then
   want s" add the member to the object" JSON:READ-REJECT ;

: REQUIRE-OBJECT ( JSON:reader -- JSON:reader )
   JSON:READ-TOKEN JSON:T-OBJ = if exit then
   s" an object" s" write it as a JSON object" JSON:READ-REJECT ;

: STRING-REJECT ( JSON:place -- )
   s" a string" s" write the value as a JSON string" JSON:REJECT-PLACE ;

: REQUIRE-STRING ( JSON:reader -- JSON:reader )
   JSON:READ-TOKEN JSON:T-STR = if exit then
   JSON:READ-PLACE STRING-REJECT ;

\ The current key or string, decoded where it holds an escape, until the
\ reading's text next changes.
: SCRATCH$ ( JSON:reader ^reading -- JSON:reader str ) {: rd:^ :}
   JSON:READ-ESCAPED? if rd READING-TEXT @ JSON:READ-STR exit then
   JSON:READ-SPAN$ ;

\ The current key or string, borrowed from the description, or where it
\ holds an escape decoded into arena a.
: COPIED$ ( JSON:reader ^reading ^ARENA:arena -- JSON:reader str )
   {: rd:^ a :}
   JSON:READ-ESCAPED? 0= if JSON:READ-SPAN$ exit then
   rd READING-TEXT @ JSON:READ-STR a SAVE$ ;

\ A string the store keeps.
: SAVED$ ( JSON:reader ^reading -- JSON:reader str )
   dup READING-ARENA @ COPIED$ ;

\ A string only the read needs.
: WORK$ ( JSON:reader ^reading -- JSON:reader str )
   dup READING-WORK @ COPIED$ ;

: ZERO? ( str -- bool )
   0 STR:INDEX-OF MATCH option
     none OF false ENDOF
     some OF drop true ENDOF
   ;MATCH ;

\ A string that reaches SQL as text, which cannot hold U+0000.
: ZERO-REJECT ( JSON:place -- )
   s" a string without U+0000"
   s" remove U+0000 from the string: PostgreSQL text cannot hold it"
   JSON:REJECT-PLACE ;

\ A byte's class in SQL text; a byte of class SQL-DOLLAR or above may stand
\ in an unquoted identifier, and one of SQL-LETTER or above may start one.
0 constant SQL-NONE
1 constant SQL-QUOTE
2 constant SQL-DQUOTE
3 constant SQL-DASH
4 constant SQL-SLASH
5 constant SQL-DOLLAR
6 constant SQL-DIGIT
7 constant SQL-LETTER
8 constant SQL-E                 \ E or e, which may open an E'' text

create SQL-CLASSES
   0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c,   \ $00
   0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c,   \ $10
   0 c, 0 c, 2 c, 0 c, 5 c, 0 c, 0 c, 1 c, 0 c, 0 c, 0 c, 0 c, 0 c, 3 c, 0 c, 4 c,   \ $20
   6 c, 6 c, 6 c, 6 c, 6 c, 6 c, 6 c, 6 c, 6 c, 6 c, 0 c, 0 c, 0 c, 0 c, 0 c, 0 c,   \ $30
   0 c, 7 c, 7 c, 7 c, 7 c, 8 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $40
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 0 c, 0 c, 0 c, 0 c, 7 c,   \ $50
   0 c, 7 c, 7 c, 7 c, 7 c, 8 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $60
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 0 c, 0 c, 0 c, 0 c, 0 c,   \ $70
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $80
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $90
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $A0
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $B0
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $C0
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $D0
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $E0
   7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c, 7 c,   \ $F0

: SQL-CLASS ( n -- n ) SQL-CLASSES BYTE-VIEW + c@ ;

\ The bytes of the identifier token at the offset, 0 where none is there.
: TOKEN-LEN ( str n -- n )
   {: text:str at:n :}
   text STR:DATA {: d:^ :}  text STR:LEN {: len:n :}
   SQL-CLASSES BYTE-VIEW {: cls:^ :}
   at begin
      dup len < if d over + c@ cls + c@ SQL-DOLLAR >= else false then
   while 1+ repeat at - ;

\ Whether t holds s at the offset; false for offset -1.
: HOLDS-HERE? ( str n str -- bool )
   {: t:str at:n s:str :}
   at 0< if false exit then
   t at t STR:LEN at - STR:SLICE s STR:STARTS-WITH? ;

\ Whether the byte, -1 for none, may start an unquoted identifier.
: IDENT-START? ( n -- bool )
   {: b:n :} b 0< if false else b SQL-CLASS SQL-LETTER >= then ;

\ Past a name part here: an identifier or a non-empty closed "…"; else -1.
: PAST-PART ( str n -- n )
   {: t:str at:n :}
   t at BYTE-AT {: b:n :}
   b IDENT-START? if t at TOKEN-LEN at + exit then
   b [char] " <> if -1 exit then
   t at 1+ [char] " false PAST-QUOTED {: e:n :}
   e t STR:LEN > e at 2 + = or if -1 else e then ;

\ Past name parts at the offset joined by `.` alone; -1 where none.
: PAST-PARTS ( str n -- n )
   {: t:str at:n :}
   at begin
      t swap PAST-PART dup 0< if exit then
      t over BYTE-AT [char] . = while 1+
   repeat ;

\ Past the `--` comment at the offset, to its line's end; length + 1 where
\ no line break ends it.
: PAST-LINE ( str n -- n )
   {: t:str at:n :}
   at begin dup t STR:LEN < while
      {: p:n :} t p BYTE-AT {: b:n :}
      b 10 = b 13 = or if p exit then p 1+
   repeat drop t STR:LEN 1+ ;

\ Past the quote continuation from the offset, just past a closing `'`:
\ spaces and `--` comments holding a line break, no \v before it, then the
\ `'` that reopens the text; -1 where none is there.
: REOPENED ( str n -- n )
   {: t:str at:n :}
   at false begin
      {: p:n nl:bool :} t p BYTE-AT {: b:n :}
      b 10 = b 13 = or if p 1+ true
      else b 32 = b 9 = or b 12 = or b 11 = nl and or if p 1+ nl
      else b [char] - = t p 1+ BYTE-AT [char] - = and if t p PAST-LINE nl
      else b [char] ' = nl and if p 1+ else -1 then exit
      then then then
   again ;

\ Past the '' text whose body starts at the offset, and the texts its quote
\ continuations join to it; escapes as PAST-QUOTED takes it.
: PAST-TEXT ( str n bool -- n )
   {: t:str at:n escapes:bool :}
   at begin
      t swap [char] ' escapes PAST-QUOTED {: e:n :}
      t e REOPENED dup 0< if drop e exit then
   again ;

\ Past the identifier characters from the offset on, `$` not among them.
: PAST-TAG ( str n -- n )
   {: t:str at:n :}
   at begin dup t STR:LEN < while
      {: p:n :} t p BYTE-AT {: b:n :}
      b SQL-CLASS SQL-DIGIT < if p exit then p 1+
   repeat ;

\ The length of the dollar quote delimiter at the offset, `$` its tag `$`,
\ the tag empty or an identifier with no `$`; 0 where none is there.
: DOLLAR-TAG ( str n -- n )
   {: t:str at:n :}
   t at 1+ BYTE-AT IDENT-START? if t at 1+ PAST-TAG else at 1+ then
   {: e:n :}
   t e BYTE-AT [char] $ = if e 1+ at - else 0 then ;

\ Past the dollar quote whose delimiter, k bytes, is at the offset; length
\ + 1 if unclosed.
: PAST-DOLLARS ( str n n -- n )
   {: t:str at:n k:n :}
   t at k STR:SLICE {: tag:str :}
   at k + begin dup t STR:LEN < while
      {: p:n :} t p tag HOLDS-HERE? if p k + exit then p 1+
   repeat drop t STR:LEN 1+ ;

\ Past the `/*` comment at the offset and the ones nested in it; length + 1
\ if unclosed.
: PAST-COMMENT ( str n -- n )
   {: t:str at:n :}
   at 2 + 1 begin dup 0 > while
      {: p:n depth:n :}
      p t STR:LEN < 0= if t STR:LEN 1+ exit then
      t p s" /*" HOLDS-HERE? if p 2 + depth 1+ else
      t p s" */" HOLDS-HERE? if p 2 + depth 1- else
      p 1+ depth then then
   repeat drop ;

\ Past the digits from the offset on.
: PAST-DIGITS ( str n -- n )
   {: t:str at:n :}
   at begin dup t STR:LEN < while
      {: p:n :} t p BYTE-AT DIGIT? 0= if p exit then p 1+
   repeat ;

\ The number of the digits after the offset's byte, and the offset past
\ them.
: REFERENCE ( str n -- n n )
   {: t:str at:n :}
   t at 1+ PAST-DIGITS {: e:n :}
   0 e at 1+ ?do 10 * t i BYTE-AT [char] 0 - + loop e ;

\ The offset past the plain-state token at the offset: an identifier, a text,
\ a quoted identifier, `$` and digits, a dollar quote, a comment or a byte.
: PAST-SQL-TOKEN ( str n -- n )
   {: t:str p:n :}
   t p BYTE-AT SQL-CLASS {: c:n :}
   c SQL-LETTER >= if
      c SQL-E = if t p 1+ BYTE-AT [char] ' = else false then
      if t p 2 + true PAST-TEXT else t p TOKEN-LEN p + then
   else c SQL-QUOTE = if t p 1+ false PAST-TEXT
   else c SQL-DQUOTE = if t p 1+ [char] " false PAST-QUOTED
   else c SQL-DOLLAR = if
      t p 1+ BYTE-AT DIGIT? if t p REFERENCE nip
      else
         t p DOLLAR-TAG {: k:n :}
         k 0= if p 1+ else t p k PAST-DOLLARS then
      then
   else c SQL-DASH = t p 1+ BYTE-AT [char] - = and if t p PAST-LINE
   else c SQL-SLASH = t p 1+ BYTE-AT [char] * = and if t p PAST-COMMENT
   else p 1+
   then then then then then then ;

\ The offset, from the offset on, of the first plain-state `$` and digit,
\ `$0` too; else the text's length, + 1 where the text ends inside a token.
: REFERENCE-OR-END ( str n -- n )
   {: t:str at:n :}
   t STR:DATA {: d:^ :}  t STR:LEN {: len:n :}
   SQL-CLASSES BYTE-VIEW {: cls:^ :}
   at begin dup len < while
      {: p:n :} d p + c@ cls + c@ {: c:n :}
      c SQL-NONE = if p 1+
      else c SQL-DOLLAR = t p 1+ BYTE-AT DIGIT? and if p exit
      else t p PAST-SQL-TOKEN
      then then
   repeat ;

\ Rejects the SQL text at at, what naming it, for holding the parameter
\ reference ref.
: REFERENCE-REJECT ( JSON:place ^reading str str -- )
   {: at rd:^ what:str ref:str :}
   rd READING-WORK @ ARENA:ALLOCATOR {: al:^ :}
   al s" remove `" ref JOIN-IN$ {: head:str :}
   at al what s"  without a parameter reference" JOIN-IN$
   al head s" `: the compile numbers the statement's parameters" JOIN-IN$
   JSON:REJECT-PLACE ;

\ Rejects the SQL text at at, what naming it, for ending inside a quote or
\ comment.
: UNCLOSED-REJECT ( JSON:place ^reading str -- )
   {: at rd:^ what:str :}
   at rd READING-WORK @ ARENA:ALLOCATOR what
   s"  that closes each quote and comment it opens" JOIN-IN$
   s" close the quote or comment it leaves open: the statement continues after it"
   JSON:REJECT-PLACE ;

\ Whether the name, lower-cased where fold is true, is one the statement
\ gives its own relations: `t`, digits, then at most one of `p r s w`.
: OWN-NAME? ( str bool -- bool )
   {: name:str fold:bool :}
   name STR:LEN {: len:n :}
   name 0 BYTE-AT {: b:n :}
   fold b 0 >= and if b >U8 STR:ASCII-LOWER else b then
   [char] t <> if false exit then
   name 1 PAST-DIGITS {: e:n :}
   e 1 = if false exit then
   e len = if true exit then
   e 1+ len <> if false exit then
   name e BYTE-AT fold if >U8 STR:ASCII-LOWER then {: c:n :}
   c [char] p = c [char] r = or c [char] s = or c [char] w = or ;

\ Whether a byte, -1 for none, separates tokens as a space does.
: SQL-SPACE? ( n -- bool )
   dup WHITE? over 11 = or swap 12 = or ;

\ Whether a name at e, past the plain-state token at p, follows a `.`, where
\ dot tells whether one at p does: spaces and comments between keep it.
: DOT-PAST ( str n n bool -- bool )
   {: t:str p:n e:n dot:bool :}
   t p BYTE-AT {: b:n :}  b SQL-CLASS {: c:n :}
   b [char] . = if true exit then
   b SQL-SPACE? c SQL-DASH = c SQL-SLASH = or e p - 1 > and or if dot exit then
   false ;

\ In SQL text that closes its quotes and comments: the first unqualified name
\ the statement's own relations hide or `U&"` name, else empty.
: HIDDEN-NAME ( str -- str )
   {: t:str :}
   false 0 begin dup t STR:LEN < while
      {: after:bool p:n :} t p PAST-SQL-TOKEN {: e:n :}
      t p BYTE-AT {: b:n :}
      b IDENT-START? t p TOKEN-LEN e p - = and if
         e p - 1 = b >U8 STR:ASCII-LOWER [char] u = and
         t e s\" &\"" HOLDS-HERE? and if
            t p t e 1+ PAST-SQL-TOKEN p - STR:SLICE exit
         then
         after 0= t p e p - STR:SLICE true OWN-NAME? and if
            t p e p - STR:SLICE exit
         then
      else b SQL-CLASS SQL-DQUOTE = if
         after 0= t p 1+ e p - 2 - STR:SLICE false OWN-NAME? and if
            t p e p - STR:SLICE exit
         then
      then then
      t p e after DOT-PAST e
   repeat 2drop s" " ;

\ Rejects the SQL text at at, what naming it, for holding the name
\ HIDDEN-NAME finds.
: HIDDEN-REJECT ( JSON:place ^reading str str -- )
   {: at rd:^ what:str name:str :}
   rd READING-WORK @ ARENA:ALLOCATOR {: al:^ :}
   name 1 BYTE-AT [char] & = if
      at al what s"  without a U& quoted name" JOIN-IN$
      al s" write `" name JOIN-IN$ {: head:str :}
      al head s" ` as a quoted name without escapes: the read does not decode them" JOIN-IN$
   else
      at al what s"  that names no relation the statement names" JOIN-IN$
      al s" qualify `" name JOIN-IN$ {: head:str :}
      al head s" ` with its schema, as `public." JOIN-IN$ {: mid:str :}
      al mid name JOIN-IN$ {: tail:str :}
      al tail s" `, or rename it: the statement names its own relations `t`, a number and at most one of `p`, `r`, `s` and `w`" JOIN-IN$
   then
   JSON:REJECT-PLACE ;

\ Whether SQL text that closes its quotes and comments closes each
\ parenthesis it opens and no other.
: BALANCED? ( str -- bool )
   {: t:str :}
   0 0 begin dup t STR:LEN < while
      {: depth:n p:n :} t p BYTE-AT {: b:n :}
      depth b [char] ( = if 1+ then b [char] ) = if 1- then {: d:n :}
      d 0< if false exit then
      d t p PAST-SQL-TOKEN
   repeat drop 0= ;

\ Rejects the SQL text, what naming it, that ends inside a quote or comment,
\ holds a parameter reference or a HIDDEN-NAME, or fails BALANCED?.
: CHECK-SQL ( JSON:reader ^reading str str -- JSON:reader )
   {: rd:^ what:str sql:str :}
   sql 0 REFERENCE-OR-END {: p:n :}  sql STR:LEN {: len:n :}
   p len > if JSON:READ-PLACE rd what UNCLOSED-REJECT then
   p len < if
      sql p REFERENCE nip p - {: k:n :}
      JSON:READ-PLACE rd what sql p k STR:SLICE REFERENCE-REJECT
   then
   sql HIDDEN-NAME {: name:str :}
   name STR:LEN 0<> if JSON:READ-PLACE rd what name HIDDEN-REJECT then
   sql BALANCED? if exit then
   JSON:READ-PLACE rd READING-WORK @ ARENA:ALLOCATOR what
   s"  that closes each parenthesis it opens and no other" JOIN-IN$
   s" balance its parentheses: the statement continues after it"
   JSON:REJECT-PLACE ;

\ What a SQL text names.
ENUM host-text column function type item ;ENUM

\ Past a type name at the offset: parts, then optionally `(n)` or `(n,m)`, n
\ and m digits, then any number of `[]`; -1 where none.
: PAST-TYPE ( str n -- n )
   {: t:str at:n :}
   t at PAST-PARTS dup 0< if exit then
   t over BYTE-AT [char] ( = if
      1+ t over PAST-DIGITS {: open:n e:n :}
      e open = if -1 exit then
      t e BYTE-AT [char] , = if
         t e 1+ PAST-DIGITS dup e 1+ = if drop -1 exit then
      else e then
      t over BYTE-AT [char] ) <> if drop -1 exit then 1+
   then
   begin t over s" []" HOLDS-HERE? while 2 + repeat ;

\ A SQL name, which PostgreSQL would reject empty or holding U+0000 only
\ when the statement runs, in the form its kind takes.
: NAME$ ( JSON:reader ^reading str str host-text -- JSON:reader str )
   {: rd:^ what:str fix:str kind:host-text :}
   REQUIRE-STRING rd SAVED$ {: name:str :}
   name WRITES-NAME? if true rd READING-STORE @ STORE-NAMES ! then
   name ZERO? if JSON:READ-PLACE ZERO-REJECT then
   name STR:LEN 0= if JSON:READ-PLACE what fix JSON:REJECT-PLACE then
   kind MATCH host-text
      column OF name 0 PAST-PART
         s"  that is one name"
         s" name one column of the FROM item; give an expression as a column of the FROM item, as `(SELECT …, <expression> AS c FROM …)`"
      ENDOF
      function OF name 0 PAST-PARTS
         s"  that is a name, its parts joined by `.`"
         s" name the function alone, as `schema.f`: the statement writes the call"
      ENDOF
      type OF name 0 PAST-TYPE
         s"  that is a name, then optionally a size and any `[]`"
         s" write the type by its name, as `timestamptz`, `float8` or `numeric(10,2)`, with `[]` for an array"
      ENDOF
      item OF rd what name CHECK-SQL name STR:LEN s" " s" " ENDOF
   ;MATCH {: e:n tail:str fix2:str :}
   e name STR:LEN = if name exit then
   JSON:READ-PLACE rd READING-WORK @ ARENA:ALLOCATOR what tail JOIN-IN$ fix2
   JSON:REJECT-PLACE ;

\ The PAST- words from here on answer the offset past what they read at
\ the offset, -1 where it is not there or the offset is -1.
: PAST-SPACES ( str n -- n )
   {: t:str at:n :}
   at 0< if -1 exit then
   at begin
      dup t STR:LEN < if t STR:DATA over + c@ 33 < else false then
   while 1+ repeat ;

\ A quoted string that holds neither `''` nor `\`.
: PAST-STRING ( str n -- n )
   {: t:str at:n :}
   t STR:LEN at 1+ ?do
      t STR:DATA i + c@ {: b:n :}
      b [char] \ = if -1 unloop exit then
      b [char] ' = if i 1+ unloop exit then
   loop -1 ;

\ An argument's `name =>` and the spaces after it, if it has one.
: PAST-LABEL ( str n -- n )
   {: t:str at:n :}
   t t at PAST-PARTS PAST-SPACES {: e:n :}
   t e s" =>" HOLDS-HERE? if t e 2 + PAST-SPACES else at then ;

\ A value's `::type`, if it has one.
: PAST-CAST ( str n -- n )
   {: t:str at:n :}
   t at s" ::" HOLDS-HERE? if t at 2 + PAST-TYPE else at then ;

\ An argument and the spaces around it, its string literal added to ss: a
\ string or a token that starts with a digit, so no name.
: PAST-ARGUMENT ( str n ^VEC:vector<call-string> -- n )
   {: t:str at:n ss:^ :}
   t t at PAST-SPACES PAST-LABEL {: v:n :}
   t v s" '" HOLDS-HERE? if
      t v PAST-STRING {: e:n :}
      ss VEC:PUSH {: a:^ :} v a CALL-STRING-FROM ! e a CALL-STRING-END !
      e
   else t v BYTE-AT DIGIT? if v t v TOKEN-LEN + else -1 then then {: e:n :}
   t t e PAST-CAST PAST-SPACES ;

\ Whether F is `name(arguments)`; adds its string literals to ss. An
\ argument of a form not read here makes F no call.
: CALL-FORM? ( str ^VEC:vector<call-string> -- bool )
   {: f:str ss:^ :}
   f 0 PAST-PARTS {: open:n :}
   f open s" (" HOLDS-HERE? 0= if false exit then
   open begin 1+ f swap ss PAST-ARGUMENT f over s" ," HOLDS-HERE? while repeat
   {: close:n :}
   f close s" )" HOLDS-HERE? close 1+ f STR:LEN = and ;

\ Whether F is a call and an argument a string literal; adds its literals to
\ ss.
: ROWS-CALL? ( str ^VEC:vector<call-string> -- bool )
   {: f:str ss:^ :}
   f ss CALL-FORM? ss VEC:COUNT 0<> and ;

\ Whether F is a name or a call CALL-FORM? reads: such an F names no column or
\ relation of the statement's, so the statement writes it where it is read.
: IN-PLACE? ( str ^ALLOC:allocator -- bool )
   {: f:str al:^ :}
   f 0 PAST-PARTS f STR:LEN = if true exit then
   f al 0 [type] call-string VEC:NEW CALL-FORM? ;

\ F's place in the heads, added at its first ask; -1 where it is IN-PLACE?.
: HEAD-PLACE ( ^reading str -- n )
   {: rd:^ f:str :}
   rd READING-HEADED @ f MAP:GET MATCH option
      some OF exit ENDOF
      none OF ENDOF
   ;MATCH
   rd READING-WORK @ ARENA:ALLOCATOR {: work:^ :}
   f work IN-PLACE? if -1 exit then
   rd READING-HEADS @ {: heads:^ :}  heads VEC:COUNT {: k:n :}
   f heads VEC:PUSH !
   rd READING-HEADED work MAP:ROOM  k rd READING-HEADED @ f MAP:SET  k ;

\ The string, decoded into arena a where it holds an escape, rejected where
\ it holds U+0000, which only an escape can write.
: TERM-STRING$ ( JSON:reader ^reading ^ARENA:arena -- JSON:reader str )
   {: rd:^ a :}
   REQUIRE-STRING
   JSON:READ-ESCAPED? 0= if JSON:READ-SPAN$ exit then
   rd READING-TEXT @ JSON:READ-STR {: text:str :}
   text ZERO? if JSON:READ-PLACE ZERO-REJECT then
   text a SAVE$ ;

\ None for a token that is no integer a cell holds, which the caller rejects
\ as its format: JSON:READ-INT throws its own code there.
: READ-COUNT ( JSON:reader -- JSON:reader option<n> )
   JSON:READ-TOKEN JSON:T-INT <> if OPTION:NONE exit then
   JSON:READ-SPAN$ STR:>NUMBER? ;

: READ-BYTES ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   READ-COUNT MATCH option
     some OF dup 0 > if rd READING-STORE @ STORE-LIMIT ! exit then drop ENDOF
     none OF ENDOF
   ;MATCH
   s" a whole number of bytes above 0"
   s" give the largest answer in bytes" JSON:READ-REJECT ;

: HOLDS-REJECT ( JSON:reader -- )
   s" `uri` or an array of datatype IRIs"
   s\" write \"uri\" or list the datatypes the shape holds" JSON:READ-REJECT ;

\ Whether the string holds only bytes an IRI may hold.
: IRI-TEXT? ( str -- bool ) {: text:str :}
   text STR:LEN 0 ?do
      text STR:DATA i + c@ SPARQL-TERM:IRI-BYTE? 0= if false unloop exit then
   loop true ;

: IRI-REJECT ( JSON:place -- )
   s" a datatype IRI"
   s\" write the IRI without spaces, control bytes or any of \" \\ < > { } | ^ `"
   JSON:REJECT-PLACE ;

: READ-DATATYPES ( JSON:reader ^reading -- JSON:reader holds )
   {: rd:^ :}
   rd READING-TYPES @ {: list:^ :}
   list 0 VEC:RESIZE
   begin JSON:READ-NEXT dup JSON:T-ARR-END <> while
      JSON:T-STR <> if HOLDS-REJECT then
      rd SAVED$ {: d:str :}
      d IRI-TEXT? 0= if JSON:READ-PLACE IRI-REJECT then
      d list VEC:PUSH DATATYPE-IRI !
   repeat drop
   rd READING-ARENA @ ARENA:ALLOCATOR list VEC:COUNT [type] datatype VEC:NEW-N
   {: kept:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ kept i VEC:AT DATATYPE-IRI !
   loop
   kept HOLDS-LITERALS ;

: READ-HOLDS ( JSON:reader ^reading -- JSON:reader holds ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-ARR = if rd READ-DATATYPES exit then
   JSON:READ-TOKEN JSON:T-STR = if
      rd SCRATCH$ s" uri" STR:= if HOLDS-URIS exit then
   then
   HOLDS-REJECT ;

\ The text from at through the current token.
: SPAN-FROM$ ( JSON:reader ^u8 -- JSON:reader str ) {: at:^u8 :}
   JSON:READ-SPAN$ {: end:str :}
   at end STR:DATA end STR:LEN + at - >str ;

\ Whether member j's name sorts before member k's, or they are equal and j
\ was read first.
: NAME-BEFORE? ( n n ^VEC:vector<member> -- bool )
   {: j:n k:n read:^ :}
   read j VEC:AT MEMBER-NAME @ {: a:str :}
   read k VEC:AT MEMBER-NAME @ {: b:str :}
   a b STR:= if j k < else a b STR:< then ;

\ The places of read's members in NAME-BEFORE? order, in work.
: ORDER-OF ( ^reading ^VEC:vector<member> -- ^VEC:vector<n> )
   {: rd:^ read:^ :}
   read VEC:COUNT {: n:n :}
   rd READING-WORK @ ARENA:ALLOCATOR n [type] n VEC:NEW-N {: order:^ :}
   n 0 ?do i order i VEC:AT ! loop
   order 0 VEC:AT n [: read NAME-BEFORE? ;] SORT:SORT!
   order ;

: ORDER-NAME ( ^VEC:vector<member> ^VEC:vector<n> n -- str )
   {: read:^ order:^ k:n :}
   read order k VEC:AT @ VEC:AT MEMBER-NAME @ ;

\ The place of the first member whose name was read before, the count for
\ none: by the order, the second of two adjacent equal names.
: REPEAT-AT ( ^VEC:vector<member> ^VEC:vector<n> -- n )
   {: read:^ order:^ :}
   order VEC:COUNT dup 1 ?do
      read order i 1- ORDER-NAME read order i ORDER-NAME STR:=
      if order i VEC:AT @ min then
   loop ;

\ Members read in order, kept exact and sorted by name.
: KEEP-SORTED
   ( ^reading ^VEC:vector<member> ^VEC:vector<n> -- ^VEC:vector<member> )
   {: rd:^ read:^ order:^ :}
   rd READING-ARENA @ ARENA:ALLOCATOR order VEC:COUNT [type] member VEC:NEW-N
   {: to:^ :}
   order VEC:COUNT 0 ?do
      read order i VEC:AT @ VEC:AT {: a:^ :}  to i VEC:AT {: b:^ :}
      a MEMBER-NAME @ b MEMBER-NAME !  a MEMBER-KEYS @ b MEMBER-KEYS !
   loop
   to ;

\ The place of the member named name among a set's members, sorted by
\ name, their count when it lists none.
: FIND-MEMBER ( ^VEC:vector<member> str -- n )
   {: ms:^ name:str :}
   0 ms VEC:COUNT
   [: ms swap VEC:AT MEMBER-NAME @ name STR:< ;] SORT:PARTITION-POINT
   {: k:n :}
   k ms VEC:COUNT = if k exit then
   ms k VEC:AT MEMBER-NAME @ name STR:= if k else ms VEC:COUNT then ;

\ Whether a set's members list the constant named name.
: SET-LISTS? ( ^VEC:vector<member> str -- bool )
   {: ms:^ name:str :}
   ms name FIND-MEMBER ms VEC:COUNT < ;

\ Rejects entry k of the array of strings the reader just read, text its
\ span, at the entry, read again from the array's `[`.
: REJECT-ENTRY ( JSON:reader str n -- JSON:reader )
   {: span:str k:n :}
   span JSON:READ-REWIND
   k 1+ 0 ?do JSON:READ-NEXT drop loop
   JSON:READ-PLACE REPEAT-REJECT ;

: VALUES-REJECT ( JSON:place -- )
   s" a non-empty array of constants' texts"
   s" list the text of each IRI or string the part holds" JSON:REJECT-PLACE ;

\ An entry of `values` as a member with empty keys, its name in the
\ store's arena where it holds an escape.
: READ-VALUE ( JSON:reader ^reading ^VEC:vector<member> -- JSON:reader )
   {: rd:^ read:^ :}
   rd dup READING-ARENA @ TERM-STRING$ read VEC:PUSH {: m:^ :}
   m MEMBER-NAME !  s" " m MEMBER-KEYS ! ;

\ A part's `values`, kept exact and sorted, the second of two equal
\ entries rejected.
: READ-PART-VALUES ( JSON:reader ^reading -- JSON:reader ^VEC:vector<member> )
   {: rd:^ :}
   JSON:READ-PLACE {: at :}
   JSON:READ-TOKEN JSON:T-ARR <> if at VALUES-REJECT then
   JSON:READ-SPAN$ STR:DATA {: from:^u8 :}
   rd READING-WORK @ ARENA:ALLOCATOR 0 [type] member VEC:NEW {: read:^ :}
   begin JSON:READ-NEXT JSON:T-ARR-END <> while rd read READ-VALUE repeat
   read VEC:COUNT 0= if at VALUES-REJECT then
   rd read ORDER-OF {: order:^ :}
   read order REPEAT-AT {: k:n :}
   k read VEC:COUNT < if from SPAN-FROM$ k REJECT-ENTRY then
   rd read order KEEP-SORTED ;

: SHAPE-REJECT ( JSON:place -- )
   s" the name of a shape in `shapes`"
   s" declare the shape in `shapes` or name a declared one"
   JSON:REJECT-PLACE ;

: SHAPE-INDEX ( str -- n ) {: name:str :}
   name s" in" STR:= if 0 exit then
   name s" out" STR:= if 1 exit then
   name s" holds" STR:= if 2 exit then
   name s" type" STR:= if 3 exit then
   name s" day" STR:= if 4 exit then
   name s" within" STR:= if 5 exit then
   name s" values" STR:= if 6 exit then
   -1 ;

: PART? ( ^shape-item -- bool ) SHAPE-ITEM-SEEN @ 5 BIT? ;

: READ-WITHIN ( JSON:reader ^reading ^shape-item -- JSON:reader )
   {: rd:^ item:^ :}
   JSON:READ-PLACE item SHAPE-ITEM-WITHIN-AT !
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-PLACE SHAPE-REJECT then
   rd WORK$ item SHAPE-ITEM-WITHIN ! ;

: SHAPE-MEMBER ( JSON:reader ^reading ^shape-item ^shape -- JSON:reader )
   {: rd:^ item:^ shape:^ :}
   rd SCRATCH$ SHAPE-INDEX {: k:n :}
   k 0< if
      s" `in`, `out`, `holds`, `type`, `day`, `within` or `values`"
      s" remove the member: a shape has no other" JSON:READ-REJECT
   then
   item SHAPE-ITEM-SEEN k MARK
   k 0 = if
      rd s" a SQL function name"
      s" name the function from a term to the shape's value in `in`"
      HOST-TEXT-FUNCTION NAME$ shape SHAPE-IN ! exit
   then
   k 1 = if
      rd s" a SQL function name"
      s" name the function from the shape's value to a term in `out`"
      HOST-TEXT-FUNCTION NAME$ shape SHAPE-OUT ! exit
   then
   k 2 = if rd READ-HOLDS shape SHAPE-HOLDS ! exit then
   k 3 = if
      rd s" a SQL type name"
      s" name the SQL type of the shape's values in `type`, or remove `type`"
      HOST-TEXT-TYPE NAME$ shape SHAPE-TYPE ! exit
   then
   k 4 = if
      rd s" a SQL function name"
      s" name the function from the shape's value to a date in `day`, or remove `day`"
      HOST-TEXT-FUNCTION NAME$ shape SHAPE-DAY ! exit
   then
   k 5 = if rd item READ-WITHIN exit then
   JSON:READ-PLACE item SHAPE-ITEM-VALUES-AT !
   rd READ-PART-VALUES NULLABLE:SOME shape SHAPE-VALUES ! ;

\ `values` on a shape that is not a part.
: WITHIN-REJECT ( JSON:place -- )
   s" a `within` beside `values`"
   s" make the shape a part with `within`, or remove `values`"
   JSON:REJECT-PLACE ;

: LISTED$? ( ^VEC:vector<datatype> str -- bool )
   {: list:^ w:str :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ w STR:= if true unloop exit then
   loop false ;

\ Whether the datatypes are iri and other alone.
: ONLY$? ( ^VEC:vector<datatype> str str -- bool )
   {: list:^ iri:str other:str :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @ {: d:str :}
      d iri STR:= d other STR:= or 0= if false unloop exit then
   loop list iri LISTED$? list other LISTED$? and ;

\ Whether the shape has type t and holds iri and other literals alone.
: CLASS? ( ^shape str str str -- bool )
   {: y:^ t:str iri:str other:str :}
   y SHAPE-TYPE @ t STR:=CI 0= if false exit then
   y SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF false ENDOF
      literals OF iri other ONLY$? ENDOF
   ;MATCH ;

\ A float or double is no number here: its sum raises on overflow, and
\ its min and max tie -0 with 0.
: CLASS-OF ( ^shape -- class )
   {: y:^ :}
   y s" numeric" XSD-INTEGER$ XSD-DECIMAL$ CLASS?
   if CLASS-NUMBERS exit then
   y s" text" XSD-STRING$ XSD-STRING$ CLASS?
   if CLASS-STRINGS exit then
   y s" boolean" XSD-BOOLEAN$ XSD-BOOLEAN$ CLASS?
   if CLASS-BOOLEANS exit then
   y s" timestamptz" XSD-DATETIME$ XSD-DATETIME$ CLASS?
   if CLASS-INSTANTS exit then
   y s" time" XSD-TIME$ XSD-TIME$ CLASS?
   if CLASS-TIMES exit then
   CLASS-NONE ;

\ A part's root stays -1 until RESOLVE-PART follows its parents, its
\ parent until LINK-PART reads its `within`.
: SHAPE-END ( JSON:reader ^shape-item ^shape n -- JSON:reader )
   {: item:^ shape:^ k:n :}
   -1 shape SHAPE-PARENT !
   item SHAPE-ITEM-SEEN @ {: seen:n :}
   seen 6 BIT? 0= if NULLABLE:NONE shape SHAPE-VALUES ! then
   item PART? if -1 shape SHAPE-ROOT ! exit then
   seen 6 BIT? if item SHAPE-ITEM-VALUES-AT @ WITHIN-REJECT then
   seen 0 s" a member `in`" NEED
   seen 1 s" a member `out`" NEED
   k shape SHAPE-ROOT !
   seen 2 BIT? 0= if HOLDS-ANY shape SHAPE-HOLDS ! then
   seen 3 BIT? 0= if s" " shape SHAPE-TYPE ! then
   seen 4 BIT? 0= if s" " shape SHAPE-DAY ! then
   shape CLASS-OF shape SHAPE-CLASS ! ;

: READ-SHAPE ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   rd READING-ITEMS @ VEC:PUSH {: item:^ :}
   rd SAVED$ item SHAPE-ITEM-NAME !
   JSON:READ-PLACE item SHAPE-ITEM-PLACE !
   JSON:READ-NEXT JSON:T-OBJ <> if
      s" a shape"
      s" give the shape as an object with `in` and `out`, or `within`"
      JSON:READ-REJECT
   then
   rd READING-STORE @ STORE-SHAPES @ {: shapes:^ :}
   shapes VEC:PUSH {: shape:^ :}
   begin JSON:READ-NEXT JSON:T-KEY = while rd item shape SHAPE-MEMBER repeat
   item shape shapes VEC:COUNT 1- SHAPE-END ;

\ Maps each shape's name to its index, a repeated name rejected at its
\ second place.
: PLACE-SHAPES ( ^reading -- ) {: rd:^ :}
   rd READING-ITEMS @ {: items:^ :}
   rd READING-PLACES @ {: places:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT {: item:^ :}
      places item SHAPE-ITEM-NAME @ MAP:HAS? if
         item SHAPE-ITEM-PLACE @ REPEAT-REJECT
      then
      i places item SHAPE-ITEM-NAME @ MAP:SET
   loop ;

: LINK-PART ( ^reading n -- ) {: rd:^ k:n :}
   rd READING-ITEMS @ k VEC:AT {: item:^ :}
   item PART? 0= if exit then
   rd READING-PLACES @ item SHAPE-ITEM-WITHIN @ MAP:GET MATCH option
      none OF item SHAPE-ITEM-WITHIN-AT @ SHAPE-REJECT ENDOF
      some OF rd READING-STORE @ STORE-SHAPES @ k VEC:AT SHAPE-PARENT ! ENDOF
   ;MATCH ;

\ The root shape k's parents reach, rejected at w, k's `within`, when
\ they cycle: a chain of more parents than shapes repeats one.
: PART-ROOT ( JSON:place ^VEC:vector<shape> n -- n )
   {: w shapes:^ k:n :}
   k shapes VEC:COUNT 0 ?do
      shapes over VEC:AT SHAPE-PARENT @
      dup 0< if drop unloop exit then nip
   loop drop
   w s" the name of a shape whose chain of `within` ends"
   s" break the cycle of `within` the name leads into" JSON:REJECT-PLACE ;

\ The values of the first shape listing any on k's chain of parents, k
\ first.
: CHAIN-VALUES ( ^VEC:vector<shape> n -- nullable<VEC:vector<member>> )
   {: shapes:^ k:n :}
   k 0< if NULLABLE:NONE exit then
   shapes k VEC:AT {: shape:^ :}
   shape SHAPE-VALUES @ dup MATCH nullable
      none OF drop shapes shape SHAPE-PARENT @ RECURSE ENDOF
      some OF drop ENDOF
   ;MATCH ;

\ Rejects a part's list, at at, for naming text the list above it lacks.
: UNLISTED-REJECT ( JSON:place ^reading str -- ) {: at rd:^ text:str :}
   rd READING-WORK @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: fix:^ :}
   s" remove `" fix VEC:APPEND  text fix VEC:APPEND
   s" `: the nearest `values` up its `within` chain does not list it"
   fix VEC:APPEND
   at s" only texts the nearest `values` up its `within` chain lists"
   fix VEC:BYTES
   JSON:REJECT-PLACE ;

\ Rejects part k's own list where it names a text the nearest list above
\ it lacks: the part holds only terms of its parent.
: NARROWER-VALUES ( ^reading ^shape-item ^VEC:vector<shape> n -- )
   {: rd:^ item:^ shapes:^ k:n :}
   shapes k VEC:AT {: shape:^ :}
   shape SHAPE-VALUES @ MATCH nullable
      none OF ENDOF
      some OF {: own:^ :}
         shapes shape SHAPE-PARENT @ CHAIN-VALUES MATCH nullable
            none OF ENDOF
            some OF {: up:^ :}
               own VEC:COUNT 0 ?do
                  own i VEC:AT MEMBER-NAME @ {: text:str :}
                  up text SET-LISTS? 0= if
                     item SHAPE-ITEM-VALUES-AT @ rd text UNLISTED-REJECT
                  then
               loop
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ A part takes its root's in, out, holds, type, class, day and index:
\ every shape on its chain of parents shares them.
: RESOLVE-PART ( ^reading n -- ) {: rd:^ k:n :}
   rd READING-ITEMS @ k VEC:AT {: item:^ :}
   item PART? 0= if exit then
   rd READING-STORE @ STORE-SHAPES @ {: shapes:^ :}
   item SHAPE-ITEM-WITHIN-AT @ shapes k PART-ROOT {: r:n :}
   rd item shapes k NARROWER-VALUES
   shapes r VEC:AT {: root:^ :}
   shapes k VEC:AT {: shape:^ :}
   root SHAPE-IN @ shape SHAPE-IN !
   root SHAPE-OUT @ shape SHAPE-OUT !
   root SHAPE-HOLDS @ shape SHAPE-HOLDS !
   root SHAPE-TYPE @ shape SHAPE-TYPE !
   root SHAPE-CLASS @ shape SHAPE-CLASS !
   root SHAPE-DAY @ shape SHAPE-DAY !
   r shape SHAPE-ROOT !
   shapes k CHAIN-VALUES shape SHAPE-VALUES ! ;

\ The members of the object the reader is on, the reader left on its `{`.
: COUNT-MEMBERS ( JSON:reader -- JSON:reader n )
   JSON:READ-SPAN$ STR:DATA {: at:^u8 :}
   0 swap
   begin JSON:READ-NEXT JSON:T-KEY = while
      JSON:READ-NEXT drop JSON:READ-SKIP-VALUE swap 1+ swap
   repeat
   at SPAN-FROM$ JSON:READ-REWIND swap ;

\ The vectors only the shapes need, made after the mark READ-SHAPES cuts
\ work back to.
: SHAPE-VECTORS ( ^reading n -- ) {: rd:^ count:n :}
   rd READING-WORK @ ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW rd READING-TEXT !
   al 0 [type] shape-item VEC:NEW rd READING-ITEMS !
   rd READING-ITEMS @ count VEC:RESERVE-N
   al 0 [type] datatype VEC:NEW rd READING-TYPES ! ;

: READ-SHAPES ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-OBJ <> if
      s" an object of shapes" s" name each shape in `shapes`"
      JSON:READ-REJECT
   then
   COUNT-MEMBERS {: count:n :}
   rd READING-PLACES count rd READING-WORK @ MAP-FOR
   rd READING-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] shape VEC:NEW {: shapes:^ :}
   shapes count VEC:RESERVE-N
   shapes rd READING-STORE @ STORE-SHAPES !
   rd READING-TEXT @ {: text:^ :}
   rd READING-WORK @ ARENA:MARK {: mark:n :}
   rd count SHAPE-VECTORS
   begin JSON:READ-NEXT JSON:T-KEY = while rd READ-SHAPE repeat
   rd PLACE-SHAPES
   count 0 ?do rd i LINK-PART loop
   count 0 ?do rd i RESOLVE-PART loop
   rd READING-WORK @ mark ARENA:CUT
   text rd READING-TEXT ! ;

\ The index of the key set named name, -1 for none.
: SET-INDEX ( ^VEC:vector<key-set> str -- n ) {: sets:^ name:str :}
   sets VEC:COUNT 0 ?do
      sets i VEC:AT KEY-SET-NAME @ name STR:= if i unloop exit then
   loop -1 ;

: LISTED-AT ( JSON:place -- )
   s" the name of a key set in `keys`"
   s" declare the key set in `keys` or name a declared one"
   JSON:REJECT-PLACE ;

: LISTED-REJECT ( JSON:reader -- ) JSON:READ-PLACE LISTED-AT ;

\ The index of the key set the current string names.
: SET-AT ( JSON:reader ^reading -- JSON:reader n ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-STR = if
      rd SCRATCH$ {: name:str :}
      rd READING-SETS @ name SET-INDEX dup 0< 0= if exit then drop
   then
   LISTED-REJECT ;

\ By bit b, whether byte b below 64 is not bare.
$100500003E00 constant NOT-BARE-0-63
\ By bit b - 64, whether byte b from 64 to 127 is not bare.
$2800000010000000 constant NOT-BARE-64-127

\ Whether the byte may stand in an unquoted array element: none of `{}",\`
\ nor PostgreSQL's array whitespace, space and tab to CR.
: BARE-BYTE? ( n -- bool ) {: b:n :}
   b 64 < if NOT-BARE-0-63 b rshift 1 and 0= exit then
   b 128 < if NOT-BARE-64-127 b 64 - rshift 1 and 0= exit then
   true ;

\ The place after the array element at i in t, -1 for none: a `"`-quoted
\ string, `\` escaping the next byte, or a non-empty run of BARE-BYTE? bytes.
: ELEMENT-END ( str n -- n ) {: t:str i:n :}
   i t STR:LEN < 0= if -1 exit then
   t STR:DATA i + c@ [char] " = if
      i 1+ begin dup t STR:LEN < while
         t STR:DATA over + c@
         dup [char] " = if drop 1+ exit then
         [char] \ = if 1+ then 1+
      repeat drop -1 exit
   then
   i begin
      dup t STR:LEN < if dup t STR:DATA + c@ BARE-BYTE? else false then
   while 1+ repeat
   dup i = if drop -1 then ;

\ Whether t is a one-dimensional array literal as PostgreSQL writes one,
\ then, for one, whether it holds an unquoted NULL, which reads as no value.
: ARRAY? ( str -- bool bool ) {: t:str :}
   t s" {}" STR:= if true false exit then
   t s" {" STR:STARTS-WITH? 0= if false false exit then
   false 1 begin
      t over ELEMENT-END {: null:bool i:n e:n :}
      e 0< e t STR:LEN < 0= or if false false exit then
      null t i e i - STR:SLICE s" NULL" STR:=CI or  e
      t STR:DATA e + c@ [char] , =
   while 1+ repeat
   t STR:DATA over + c@ [char] } = swap 1+ t STR:LEN = and swap ;

\ Whether t, an ARRAY? literal, holds one element.
: ONE-ELEMENT? ( str -- bool ) {: t:str :}
   t 1 ELEMENT-END t STR:LEN 1- = ;

: ARRAY-REJECT ( JSON:place -- )
   s" a one-dimensional SQL array literal"
   s" write the keys as PostgreSQL writes an array, such as {1,2}"
   JSON:REJECT-PLACE ;

: NULL-REJECT ( JSON:place -- )
   s" keys without NULL"
   s" remove the NULL: a key set holds no NULL"
   JSON:REJECT-PLACE ;

: READ-ARRAY ( JSON:reader ^reading -- JSON:reader str ) {: rd:^ :}
   rd dup READING-ARENA @ TERM-STRING$ {: keys:str :}
   keys ARRAY? {: array:bool null:bool :}
   array 0= if JSON:READ-PLACE ARRAY-REJECT then
   null if JSON:READ-PLACE NULL-REJECT then
   keys ;

: FAN-REJECT ( JSON:reader -- )
   s" an array of two whole numbers from 0"
   s" write the constant's rows and distinct subjects as [r, s]"
   JSON:READ-REJECT ;

: READ-FAN-COUNT ( JSON:reader -- JSON:reader n )
   JSON:READ-NEXT drop READ-COUNT MATCH option
     some OF dup 0< 0= if exit then drop ENDOF
     none OF ENDOF
   ;MATCH FAN-REJECT ;

: READ-FAN ( JSON:reader ^fan -- JSON:reader ) {: e:^ :}
   JSON:READ-TOKEN JSON:T-ARR <> if FAN-REJECT then
   READ-FAN-COUNT e FAN-ROWS !  READ-FAN-COUNT e FAN-SUBJECTS !
   JSON:READ-NEXT JSON:T-ARR-END <> if FAN-REJECT then ;

: COUNTED-MEMBER ( JSON:reader ^reading ^member ^fan -- JSON:reader )
   {: rd:^ m:^ e:^ :}
   rd SCRATCH$ {: name:str :}
   name s" keys" STR:= if
      rd READING-SEEN 0 MARK  rd READ-ARRAY m MEMBER-KEYS ! exit
   then
   name s" ends" STR:= if rd READING-SEEN 1 MARK  e READ-FAN exit then
   s" `keys` or `ends`"
   s" remove the member: a constant's entry has no other" JSON:READ-REJECT ;

\ A constant's object, read to its `}`, its fan in arena.
: READ-COUNTED ( JSON:reader ^reading ^member -- JSON:reader ^fan )
   {: rd:^ m:^ :}
   rd READING-ARENA @ ARENA:ALLOCATOR [type] fan ALLOC:NEW {: e:^ :}
   0 rd READING-SEEN !
   begin JSON:READ-NEXT JSON:T-KEY = while rd m e COUNTED-MEMBER repeat
   rd READING-SEEN @ 0 s" a member `keys`" NEED
   rd READING-SEEN @ 1 s" a member `ends`" NEED
   e ;

\ Puts e at place k of the reading's fans, made at the first with n places
\ of none.
: +FAN ( ^fan ^reading n n -- ) {: e:^ rd:^ k:n n:n :}
   rd READING-FANS @ MATCH nullable
      none OF
         rd READING-WORK @ ARENA:ALLOCATOR n [type] nullable<fan> VEC:NEW-N
         dup NULLABLE:SOME rd READING-FANS !
      ENDOF
      some OF ENDOF
   ;MATCH
   k VEC:AT  e NULLABLE:SOME swap ! ;

\ Reads a member of a set of n into read.
: READ-CONSTANT ( JSON:reader ^reading ^VEC:vector<member> n -- JSON:reader )
   {: rd:^ read:^ n:n :}
   read VEC:PUSH {: m:^ :}
   rd SAVED$ m MEMBER-NAME !
   JSON:READ-NEXT JSON:T-OBJ = if
      rd m READ-COUNTED  rd read VEC:COUNT 1- n +FAN exit
   then
   rd READ-ARRAY m MEMBER-KEYS ! ;

\ The members of the object the reader is on, in read order, exact, in
\ work, and their fans in the reading's.
: READ-CONSTANTS ( JSON:reader ^reading -- JSON:reader ^VEC:vector<member> )
   {: rd:^ :}
   COUNT-MEMBERS {: n:n :}
   rd READING-WORK @ ARENA:ALLOCATOR 0 [type] member VEC:NEW {: read:^ :}
   read n VEC:RESERVE-N
   NULLABLE:NONE rd READING-FANS !
   begin JSON:READ-NEXT JSON:T-KEY = while rd read n READ-CONSTANT repeat
   read ;

\ Rejects member k of the object the reader just read, text its span, at
\ its key, read again from the object's `{`.
: REJECT-MEMBER ( JSON:reader str n -- JSON:reader )
   {: span:str k:n :}
   span JSON:READ-REWIND
   k 0 ?do JSON:READ-NEXT drop JSON:READ-NEXT drop JSON:READ-SKIP-VALUE loop
   JSON:READ-NEXT drop JSON:READ-PLACE REPEAT-REJECT ;

\ The reading's fans in the places of the order, in arena.
: KEEP-FANS ( ^reading ^VEC:vector<n> -- nullable<VEC:vector<nullable<fan>>> )
   {: rd:^ order:^ :}
   rd READING-FANS @ MATCH nullable
      none OF NULLABLE:NONE ENDOF
      some OF {: from:^ :}
         rd READING-ARENA @ ARENA:ALLOCATOR order VEC:COUNT
         [type] nullable<fan> VEC:NEW-N {: to:^ :}
         order VEC:COUNT 0 ?do from order i VEC:AT @ VEC:AT @ to i VEC:AT ! loop
         to NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ Reads a set's members and their fans, rejecting the second of two equal
\ names.
: KEEP-VALUES ( JSON:reader ^reading ^u8
      -- JSON:reader ^VEC:vector<member> nullable<VEC:vector<nullable<fan>>> )
   {: rd:^ at:^u8 :}
   rd READ-CONSTANTS {: read:^ :}
   rd read ORDER-OF {: order:^ :}
   read order REPEAT-AT {: k:n :}
   k read VEC:COUNT < if at SPAN-FROM$ k REJECT-MEMBER then
   rd read order KEEP-SORTED  rd order KEEP-FANS ;

\ The text vector is made after the mark: an escaped member grows it.
: READ-VALUES ( JSON:reader ^reading
      -- JSON:reader ^VEC:vector<member> nullable<VEC:vector<nullable<fan>>> )
   {: rd:^ :}
   JSON:READ-TOKEN JSON:T-OBJ <> if
      s" an object of constants and their keys"
      s" map each IRI or string to the SQL array literal of its keys"
      JSON:READ-REJECT
   then
   JSON:READ-SPAN$ STR:DATA {: at:^u8 :}
   rd READING-TEXT @ {: text:^ :}
   rd READING-WORK @ {: work :}
   work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR 0 [type] u8 VEC:NEW rd READING-TEXT !
   rd at KEEP-VALUES {: kept:^ kept-fans :}
   work mark ARENA:CUT
   text rd READING-TEXT !
   kept kept-fans ;

: READ-KEY-SET ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   rd SAVED$ {: name:str :}
   rd READING-SETS @ name SET-INDEX 0< 0= if
      JSON:READ-PLACE REPEAT-REJECT
   then
   JSON:READ-NEXT drop
   rd s" a SQL array type name"
   s" name the set's SQL array type in `keys`"
   HOST-TEXT-TYPE NAME$ {: type:str :}
   rd READING-SETS @ VEC:PUSH {: set:^ :}
   name set KEY-SET-NAME !  type set KEY-SET-TYPE !
   false set KEY-SET-PARAMETERIZED ! ;

: READ-KEYS ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-OBJ <> if
      s" an object of key sets" s" name each key set in `keys`"
      JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-KEY = while rd READ-KEY-SET repeat ;

: NEW-WRITER ( ^ARENA:arena -- ^JSON:writer )
   ARENA:ALLOCATOR {: al:^ :}
   al [type] JSON:writer ALLOC:NEW al 0 [type] u8 VEC:NEW JSON:OPEN ;

\ A term's text is its compact Results JSON object: TERM-START's members, then
\ `xml:lang` or `datatype` if any. Terms are one exactly when their texts match.
: TERM-START ( ^JSON:writer bool -- ^JSON:writer )
   {: writer uri:bool :}
   writer JSON:WRITE-OBJECT-START
   uri if s\" \"type\":\"uri\",\"value\":"
   else s\" \"type\":\"literal\",\"value\":" then JSON:WRITE-RAW ;

: +TERM-MEMBER ( ^JSON:writer str str -- ^JSON:writer )
   {: name:str value:str :}
   JSON:WRITE-COMMA name value JSON:WRITE-FIELD-S ;

: TERM-INDEX ( str -- n ) {: name:str :}
   name s" type" STR:= if 0 exit then
   name s" value" STR:= if 1 exit then
   name s" datatype" STR:= if 2 exit then
   name s" xml:lang" STR:= if 3 exit then
   -1 ;

: KIND-REJECT ( JSON:reader -- )
   s" `uri` or `literal`" s" write a uri or a literal term"
   JSON:READ-REJECT ;

: READ-KIND ( JSON:reader ^reading ^term-read -- JSON:reader )
   {: rd:^ t:^ :}
   JSON:READ-TOKEN JSON:T-STR <> if KIND-REJECT then
   rd SCRATCH$ {: kind:str :}
   kind s" uri" STR:= if true t TERM-READ-URI ! exit then
   kind s" literal" STR:= if false t TERM-READ-URI ! exit then
   KIND-REJECT ;

\ Notes in the reading's escapes that term member k's string held one.
: NOTE-ESCAPE ( JSON:reader ^reading n -- JSON:reader ) {: rd:^ k:n :}
   JSON:READ-ESCAPED? 0= if exit then
   rd READING-ESCAPES @ k BIT or rd READING-ESCAPES ! ;

\ Term member k's `datatype` or `xml:lang` value: a string and true, or for
\ another value, passed, an empty one and false.
: READ-LATER ( JSON:reader ^reading n -- JSON:reader str bool )
   {: rd:^ k:n :}
   JSON:READ-TOKEN JSON:T-STR = if rd k NOTE-ESCAPE rd WORK$ true exit then
   JSON:READ-SKIP-VALUE s" " false ;

: TERM-MEMBER ( JSON:reader ^reading ^term-read -- JSON:reader )
   {: rd:^ t:^ :}
   rd SCRATCH$ TERM-INDEX {: k:n :}
   k 0< if
      s" `type`, `value`, `datatype` or `xml:lang`"
      s" remove the member: a term has no other" JSON:READ-REJECT
   then
   t TERM-READ-SEEN k MARK
   k 0 = if rd t READ-KIND exit then
   k 1 = if
      rd dup READING-WORK @ TERM-STRING$ t TERM-READ-VALUE !
      rd 1 NOTE-ESCAPE exit
   then
   JSON:READ-PLACE {: at :}
   rd k READ-LATER {: text:bool :}
   k 2 = if
      t TERM-READ-DATATYPE !  text t TERM-READ-DATATYPE-TEXT !
      at t TERM-READ-DATATYPE-AT ! exit
   then
   t TERM-READ-LANG !  text t TERM-READ-LANG-TEXT !
   at t TERM-READ-LANG-AT ! ;

: URI-MEMBER ( JSON:place -- )
   s" no `datatype` or `xml:lang` on a uri"
   s" remove it: a literal has one, a uri none" JSON:REJECT-PLACE ;

: CHECK-URI ( ^term-read -- ) {: t:^ :}
   t TERM-READ-SEEN @ {: seen:n :}
   seen 2 BIT? if t TERM-READ-DATATYPE-AT @ URI-MEMBER then
   seen 3 BIT? if t TERM-READ-LANG-AT @ URI-MEMBER then ;

: CHECK-DATATYPE ( str bool JSON:place -- ) {: d:str text:bool at :}
   text 0= if at STRING-REJECT then
   d XSD-STRING$ STR:= if
      at s" a datatype other than xsd:string"
      s" remove `datatype`: a plain literal is an xsd:string"
      JSON:REJECT-PLACE
   then
   d s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" STR:= if
      at s" a datatype other than rdf:langString"
      s" replace `datatype` with `xml:lang`: a literal with a language has no datatype"
      JSON:REJECT-PLACE
   then
   d IRI-TEXT? 0= if at IRI-REJECT then ;

: LOWER? ( str -- bool ) {: tag:str :}
   tag STR:LEN 0 ?do
      tag STR:DATA i + c@ dup STR:ASCII-LOWER <> if
         false unloop exit
      then
   loop true ;

\ A letter, or in a later group than the first a digit.
: TAG-BYTE? ( n bool -- bool ) {: byte:n first:bool :}
   byte STR:ALNUM? byte STR:DIGIT? first and 0= and ;

\ Letters, then groups of letters or digits, each after a `-`.
: TAG? ( str -- bool ) {: tag:str :}
   true [char] - tag STR:LEN 0 ?do
      tag STR:DATA i + c@ {: first:bool last:n byte:n :}
      byte [char] - = if
         last [char] - = if false unloop exit then
         false
      else
         byte first TAG-BYTE? 0= if false unloop exit then
         first
      then byte
   loop nip [char] - <> ;

: CHECK-LANGUAGE ( str bool JSON:place -- ) {: tag:str text:bool at :}
   text 0= if at STRING-REJECT then
   tag TAG? 0= if
      at s" a language tag: letters, then letters or digits after each -"
      s" write a tag such as en or en-gb" JSON:REJECT-PLACE
   then
   tag LOWER? 0= if
      at s" a language tag in lower case" s" write it in lower case"
      JSON:REJECT-PLACE
   then ;

: CHECK-LITERAL ( ^term-read -- ) {: t:^ :}
   t TERM-READ-SEEN @ {: seen:n :}
   seen 2 BIT? if
      t TERM-READ-DATATYPE @ t TERM-READ-DATATYPE-TEXT @
      t TERM-READ-DATATYPE-AT @ CHECK-DATATYPE
   then
   seen 3 BIT? if
      t TERM-READ-LANG @ t TERM-READ-LANG-TEXT @ t TERM-READ-LANG-AT @
      CHECK-LANGUAGE
   then ;

\ At the term's `}`.
: CHECK-TERM ( JSON:reader ^term-read -- JSON:reader ) {: t:^ :}
   t TERM-READ-SEEN @ {: seen:n :}
   seen 0 s" a member `type`" NEED
   seen 1 s" a member `value`" NEED
   t TERM-READ-URI @ if t CHECK-URI exit then
   seen 2 BIT? seen 3 BIT? and if
      s" a literal with one of `datatype` and `xml:lang`"
      s" remove one of the two" JSON:READ-REJECT
   then
   t CHECK-LITERAL ;

\ The text of a checked term a string of which held an escape.
: WRITTEN-TERM$ ( ^reading ^term-read -- str ) {: rd:^ t:^ :}
   t TERM-READ-SEEN @ {: seen:n :}
   rd READING-WRITER @ JSON:RESET
   t TERM-READ-URI @ TERM-START t TERM-READ-VALUE @ JSON:WRITE-STRING
   seen 3 BIT? if s" xml:lang" t TERM-READ-LANG @ +TERM-MEMBER then
   seen 2 BIT? if s" datatype" t TERM-READ-DATATYPE @ +TERM-MEMBER then
   JSON:WRITE-OBJECT-END JSON:WRITTEN$ rd READING-ARENA @ SAVE$ ;

\ Copies text to at, answering the address after it.
: COPY-TEXT ( ^u8 str -- ^u8 ) {: at:^ text:str :}
   text str> {: from:^ u:n :}
   from at u BYTE-COPY  at u + ;

\ The `xml:lang` or `datatype` member as PLAIN-TERM$ writes it, from the
\ value before's closing quote, and its string; empty for neither.
: TERM-EXTRA ( ^term-read -- str str ) {: t:^ :}
   t TERM-READ-SEEN @ {: seen:n :}
   seen 3 BIT? if s\" \",\"xml:lang\":\"" t TERM-READ-LANG @ exit then
   seen 2 BIT? if s\" \",\"datatype\":\"" t TERM-READ-DATATYPE @ exit then
   s" " s" " ;

\ WRITTEN-TERM$'s bytes for a term whose strings hold no escape: the writer
\ widens only `"`, `\` and control bytes, which such a string cannot hold.
: PLAIN-TERM$ ( ^reading ^term-read -- str ) {: rd:^ t:^ :}
   t TERM-READ-URI @ if s" uri" else s" literal" then {: kind:str :}
   t TERM-READ-VALUE @ {: value:str :}
   t TERM-EXTRA {: lead:str more:str :}
   s\" {\"type\":\"" {: open:str :}
   s\" \",\"value\":\"" {: mid:str :}
   s\" \"}" {: close:str :}
   open STR:LEN kind STR:LEN + mid STR:LEN + value STR:LEN +
   lead STR:LEN + more STR:LEN + close STR:LEN + {: len:n :}
   rd READING-ARENA @ len ARENA:ALLOC {: out:^ u:n :}
   out open COPY-TEXT kind COPY-TEXT mid COPY-TEXT value COPY-TEXT
   lead COPY-TEXT more COPY-TEXT close COPY-TEXT drop
   out u >str ;

\ The checked term's text, in the store's arena.
: TERM-TEXT$ ( ^reading ^term-read -- str ) {: rd:^ t:^ :}
   rd READING-ESCAPES @ 0<> if rd t WRITTEN-TERM$ exit then
   rd t PLAIN-TERM$ ;

\ The text of the term the reader is on.
: READ-TERM$ ( JSON:reader ^reading -- JSON:reader str ) {: rd:^ :}
   rd READING-TERM @ {: t:^ :}
   0 t TERM-READ-SEEN !  0 rd READING-ESCAPES !
   begin JSON:READ-NEXT JSON:T-KEY = while rd t TERM-MEMBER repeat
   t CHECK-TERM
   rd t TERM-TEXT$ ;

: GRAPH-REJECT ( JSON:place -- )
   s" null or a term of type `uri`"
   s" write null for the default graph or a uri term" JSON:REJECT-PLACE ;

\ The graph's text, empty for the default graph.
: READ-GRAPH ( JSON:reader ^reading -- JSON:reader str ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-NULL = if s" " exit then
   JSON:READ-PLACE {: at :}
   JSON:READ-TOKEN JSON:T-OBJ <> if at GRAPH-REJECT then
   rd READ-TERM$
   rd READING-TERM @ TERM-READ-URI @ 0= if at GRAPH-REJECT then ;

\ The index of the shape the current string names.
: SHAPE-NAMED ( JSON:reader ^reading -- JSON:reader n ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-STR = if
      rd SCRATCH$ {: name:str :}
      rd READING-PLACES @ name MAP:GET MATCH option
         none OF ENDOF
         some OF exit ENDOF
      ;MATCH
   then
   JSON:READ-PLACE SHAPE-REJECT ;

: BESIDE-COLS ( JSON:place -- )
   s" no `col` or `term` beside `cols`"
   s" remove it: `cols` names each column" JSON:REJECT-PLACE ;

: REJECT-KEY ( JSON:place str -- ) {: at want:str :}
   at want s" remove `key`: a key belongs on a column slot"
   JSON:REJECT-PLACE ;

: TERM-ALONE ( JSON:place str -- ) {: at want:str :}
   at want s" remove it: a term slot holds its `term` alone"
   JSON:REJECT-PLACE ;

: REJECT-ONLY ( JSON:place str -- ) {: at want:str :}
   at want s" remove `only`: it belongs on a column of `cols`"
   JSON:REJECT-PLACE ;

: REJECT-PAIR ( JSON:place str -- ) {: at want:str :}
   at want s" remove `pair`: it belongs on a column of `cols`"
   JSON:REJECT-PLACE ;

: REJECT-GUARD ( JSON:place str -- ) {: at want:str :}
   at want s" remove `guard`: it belongs on a column of an `o` slot's `cols`"
   JSON:REJECT-PLACE ;

: ENTRY-REJECT ( JSON:reader -- )
   s" a column with `col` and `shape`"
   s\" write the column as {\"col\": c, \"shape\": name}" JSON:READ-REJECT ;

: LOOKUP-MEMBER ( JSON:reader ^reading ^key -- JSON:reader )
   {: rd:^ key:^ :}
   rd SCRATCH$ {: name:str :}
   name s" from" STR:= if
      rd READING-LOOKUP 0 MARK
      rd s" a SQL FROM item" s" name the lookup's FROM item in `from`"
      HOST-TEXT-ITEM NAME$ key KEY-FROM ! exit
   then
   name s" on" STR:= if
      rd READING-LOOKUP 1 MARK
      rd s" a SQL column name" s" name the lookup's column in `on`"
      HOST-TEXT-COLUMN NAME$ key KEY-ON ! exit
   then
   s" `from` or `on`" s" remove the member: a lookup has no other"
   JSON:READ-REJECT ;

\ A key's `lookup` into its from and on.
: READ-LOOKUP ( JSON:reader ^reading ^key -- JSON:reader )
   {: rd:^ key:^ :}
   REQUIRE-OBJECT
   0 rd READING-LOOKUP !
   begin JSON:READ-NEXT JSON:T-KEY = while rd key LOOKUP-MEMBER repeat
   rd READING-LOOKUP @ 0 s" a member `from`" NEED
   rd READING-LOOKUP @ 1 s" a member `on`" NEED
   rd key KEY-FROM @ HEAD-PLACE key KEY-LOOKUP-HEAD ! ;

\ A member of a `key`, where keyed, or of an `only`.
: KEY-MEMBER ( JSON:reader ^reading ^key bool -- JSON:reader )
   {: rd:^ key:^ keyed:bool :}
   rd SCRATCH$ {: name:str :}
   name s" col" STR:= if
      rd READING-LEAF 0 MARK
      rd s" a SQL column name" s" name the key's column of `from` in `col`"
      HOST-TEXT-COLUMN NAME$ key KEY-COL ! exit
   then
   name s" set" STR:= if
      rd READING-LEAF 1 MARK rd SET-AT key KEY-SET ! exit
   then
   keyed name s" lookup" STR:= and if
      rd READING-LEAF 2 MARK
      JSON:READ-PLACE rd READING-LOOKUP-AT !
      rd key READ-LOOKUP exit
   then
   keyed if s" `col`, `set` or `lookup`" else s" `col` or `set`" then
   s" remove the member: a key has no other" JSON:READ-REJECT ;

\ A `key`, where keyed, or an `only`.
: READ-KEY ( JSON:reader ^reading bool -- JSON:reader ^key )
   {: rd:^ keyed:bool :}
   REQUIRE-OBJECT
   rd READING-ARENA @ ARENA:ALLOCATOR [type] key ALLOC:NEW {: key:^ :}
   0 rd READING-LEAF !
   begin JSON:READ-NEXT JSON:T-KEY = while
      rd key keyed KEY-MEMBER
   repeat
   rd READING-LEAF @ 0 s" a member `col`" NEED
   rd READING-LEAF @ 1 s" a member `set`" NEED
   key ;

: PAIR-MEMBER ( JSON:reader ^reading ^pair -- JSON:reader )
   {: rd:^ pair:^ :}
   rd SCRATCH$ {: name:str :}
   name s" col" STR:= if
      rd READING-LEAF 0 MARK
      rd s" a SQL column name" s" name the pair's key column of `from` in `col`"
      HOST-TEXT-COLUMN NAME$ pair PAIR-COL ! exit
   then
   name s" call" STR:= if
      rd READING-LEAF 1 MARK
      rd s" a SQL function name" s" name the pair's function in `call`"
      HOST-TEXT-FUNCTION NAME$ pair PAIR-CALL ! exit
   then
   s" `col` or `call`" s" remove the member: a pair has no other"
   JSON:READ-REJECT ;

: READ-PAIR ( JSON:reader ^reading -- JSON:reader ^pair ) {: rd:^ :}
   REQUIRE-OBJECT
   rd READING-ARENA @ ARENA:ALLOCATOR [type] pair ALLOC:NEW {: pair:^ :}
   0 rd READING-LEAF !
   begin JSON:READ-NEXT JSON:T-KEY = while rd pair PAIR-MEMBER repeat
   rd READING-LEAF @ 0 s" a member `col`" NEED
   rd READING-LEAF @ 1 s" a member `call`" NEED
   pair ;

\ A member of a `carries`; its `p` is checked once every source is read.
: CARRIES-MEMBER ( JSON:reader ^reading ^carry-read -- JSON:reader )
   {: rd:^ e:^ :}
   e CARRY-READ-CARRY @ {: carry:^ :}
   rd SCRATCH$ {: name:str :}
   name s" p" STR:= if
      rd READING-CARRY 0 MARK
      JSON:READ-PLACE e CARRY-READ-PLACE !
      REQUIRE-OBJECT rd READ-TERM$ carry CARRY-P ! exit
   then
   name s" key" STR:= if
      rd READING-CARRY 1 MARK rd false READ-KEY carry CARRY-KEY ! exit
   then
   name s" graph" STR:= if
      rd READING-CARRY 2 MARK false e CARRY-READ-OWN !
      JSON:READ-PLACE e CARRY-READ-GRAPH-AT !
      rd READ-GRAPH carry CARRY-GRAPH ! exit
   then
   s" `p`, `key` or `graph`" s" remove the member: `carries` has no other"
   JSON:READ-REJECT ;

: READ-CARRIES ( JSON:reader ^reading -- JSON:reader ^carry ) {: rd:^ :}
   REQUIRE-OBJECT
   rd READING-ARENA @ ARENA:ALLOCATOR [type] carry ALLOC:NEW {: carry:^ :}
   rd READING-CARRIES @ VEC:PUSH {: e:^ :}
   carry e CARRY-READ-CARRY !  true e CARRY-READ-OWN !
   0 rd READING-CARRY !
   begin JSON:READ-NEXT JSON:T-KEY = while rd e CARRIES-MEMBER repeat
   rd READING-CARRY @ 0 s" a member `p`" NEED
   rd READING-CARRY @ 1 s" a member `key`" NEED
   carry ;

: FLAG ( JSON:reader -- JSON:reader bool )
   JSON:READ-TOKEN JSON:T-TRUE = if true exit then
   JSON:READ-TOKEN JSON:T-FALSE = if false exit then
   s" true or false" s" write the value as a JSON boolean"
   JSON:READ-REJECT ;

: SLOT-INDEX ( str -- n ) {: name:str :}
   name s" col" STR:= if 0 exit then
   name s" shape" STR:= if 1 exit then
   name s" term" STR:= if 2 exit then
   name s" cols" STR:= if 3 exit then
   name s" key" STR:= if 4 exit then
   name s" only" STR:= if 5 exit then
   name s" pair" STR:= if 6 exit then
   name s" unique" STR:= if 7 exit then
   name s" notnull" STR:= if 8 exit then
   name s" digest" STR:= if 9 exit then
   name s" present" STR:= if 10 exit then
   name s" carries" STR:= if 11 exit then
   name s" guard" STR:= if 12 exit then
   name s" fragments" STR:= if 13 exit then
   name s" indexed" STR:= if 14 exit then
   -1 ;

: AT! ( JSON:place ^slot-read n -- ) {: at r:^ k:n :}
   k 0 = if at r SLOT-READ-COL-AT ! exit then
   k 1 = if at r SLOT-READ-SHAPE-AT ! exit then
   k 2 = if at r SLOT-READ-TERM-AT ! exit then
   k 3 = if at r SLOT-READ-COLS-AT ! exit then
   k 4 = if at r SLOT-READ-KEY-AT ! exit then
   k 5 = if at r SLOT-READ-ONLY-AT ! exit then
   k 6 = if at r SLOT-READ-PAIR-AT ! exit then
   k 7 = if at r SLOT-READ-UNIQUE-AT ! exit then
   k 8 = if at r SLOT-READ-NOTNULL-AT ! exit then
   k 9 = if at r SLOT-READ-DIGEST-AT ! exit then
   k 10 = if at r SLOT-READ-PRESENT-AT ! exit then
   k 11 = if at r SLOT-READ-CARRIES-AT ! exit then
   k 12 = if at r SLOT-READ-GUARD-AT ! exit then
   k 13 = if at r SLOT-READ-FRAGMENTS-AT ! exit then
   k 14 = if at r SLOT-READ-INDEXED-AT ! then ;

: SLOT-UNKNOWN ( JSON:reader ^slot-read -- ) {: r:^ :}
   r SLOT-READ-ENTRY @ if
      s" `col`, `shape`, `key`, `only`, `pair`, `unique`, `indexed`, `digest`, `fragments`, `present` or `guard`"
      s" remove the member: a column of `cols` has no other"
      JSON:READ-REJECT
   then
   s" `col`, `shape`, `term`, `cols`, `key`, `only`, `pair`, `unique`, `indexed`, `notnull`, `digest`, `fragments`, `present`, `carries` or `guard`"
   s" remove the member: a slot has no other" JSON:READ-REJECT ;

\ A slot member's value, `cols` aside.
: MEMBER-VALUE ( JSON:reader ^reading ^slot-read n -- JSON:reader )
   {: rd:^ r:^ k:n :}
   k 0 = if
      rd s" a SQL column name" s" name the slot's column of `from` in `col`"
      HOST-TEXT-COLUMN NAME$ r SLOT-READ-COL ! exit
   then
   k 1 = if rd SHAPE-NAMED r SLOT-READ-SHAPE ! exit then
   k 2 = if
      REQUIRE-OBJECT rd READ-TERM$ r SLOT-READ-TEXT !
      rd READING-TERM @ TERM-READ-URI @ r SLOT-READ-URI ! exit
   then
   k 4 = if rd true READ-KEY NULLABLE:SOME r SLOT-READ-KEY ! exit then
   k 5 = if rd false READ-KEY NULLABLE:SOME r SLOT-READ-ONLY ! exit then
   k 6 = if rd READ-PAIR NULLABLE:SOME r SLOT-READ-PAIR ! exit then
   k 9 = if
      rd s" a SQL function name"
      s" name the function the column is indexed through"
      HOST-TEXT-FUNCTION NAME$ r SLOT-READ-DIGEST ! exit
   then
   k 13 = if
      rd s" a SQL function name"
      s" name the function the column's text is indexed through"
      HOST-TEXT-FUNCTION NAME$ r SLOT-READ-FRAGMENTS ! exit
   then
   k 10 = if
      rd s" a SQL column name"
      s" name the boolean column of `from` true where the slot's column holds a value"
      HOST-TEXT-COLUMN NAME$ r SLOT-READ-PRESENT ! exit
   then
   k 11 = if rd READ-CARRIES NULLABLE:SOME r SLOT-READ-CARRIES ! exit then
   k 12 = if
      rd s" a SQL column name"
      s" name the boolean column of `from` true where the entry holds the slot's value"
      HOST-TEXT-COLUMN NAME$ r SLOT-READ-GUARD ! exit
   then
   FLAG k 7 = if r SLOT-READ-UNIQUE ! exit then
   k 14 = if r SLOT-READ-INDEXED ! exit then
   r SLOT-READ-NOTNULL ! ;

\ The member the reader's key names, marked, the reader on its value.
: SLOT-MARK ( JSON:reader ^reading ^slot-read -- JSON:reader n )
   {: rd:^ r:^ :}
   rd SCRATCH$ SLOT-INDEX {: k:n :}
   k 0<  k 3 = r SLOT-READ-ENTRY @ and  or if r SLOT-UNKNOWN then
   r SLOT-READ-SEEN k MARK
   JSON:READ-PLACE r k AT!
   k ;

: ENTRY-MEMBER ( JSON:reader ^reading ^slot-read -- JSON:reader )
   {: rd:^ r:^ :}
   rd r SLOT-MARK {: k:n :}
   rd r k MEMBER-VALUE ;

: SLOT-START ( ^slot-read -- ) {: r:^ :}
   0 r SLOT-READ-SEEN !
   NULLABLE:NONE r SLOT-READ-KEY !
   NULLABLE:NONE r SLOT-READ-ONLY !
   NULLABLE:NONE r SLOT-READ-PAIR !
   false r SLOT-READ-UNIQUE !  false r SLOT-READ-INDEXED !
   false r SLOT-READ-NOTNULL !
   s" " r SLOT-READ-DIGEST !  s" " r SLOT-READ-FRAGMENTS !
   s" " r SLOT-READ-PRESENT !
   NULLABLE:NONE r SLOT-READ-CARRIES !
   s" " r SLOT-READ-GUARD ! ;

: SLOT-COLUMN! ( ^slot-read ^slot -- ) {: r:^ sl:^ :}
   r SLOT-READ-COL @ sl SLOT-COL !  r SLOT-READ-SHAPE @ sl SLOT-SHAPE !
   r SLOT-READ-KEY @ sl SLOT-KEY !  r SLOT-READ-ONLY @ sl SLOT-ONLY !
   r SLOT-READ-PAIR @ sl SLOT-PAIR !
   r SLOT-READ-UNIQUE @ sl SLOT-UNIQUE !
   r SLOT-READ-INDEXED @ sl SLOT-INDEXED !
   r SLOT-READ-NOTNULL @ sl SLOT-NOTNULL !
   r SLOT-READ-DIGEST @ sl SLOT-DIGEST !
   r SLOT-READ-FRAGMENTS @ sl SLOT-FRAGMENTS !
   r SLOT-READ-PRESENT @ sl SLOT-PRESENT !
   r SLOT-READ-CARRIES @ sl SLOT-CARRIES !
   r SLOT-READ-GUARD @ sl SLOT-GUARD !  s" " sl SLOT-TEXT ! ;

: SLOT-TERM! ( str ^slot -- ) {: t:str sl:^ :}
   s" " sl SLOT-COL !  0 sl SLOT-SHAPE !
   NULLABLE:NONE sl SLOT-KEY !  NULLABLE:NONE sl SLOT-ONLY !
   NULLABLE:NONE sl SLOT-PAIR !
   false sl SLOT-UNIQUE !  false sl SLOT-INDEXED !
   false sl SLOT-NOTNULL !
   s" " sl SLOT-DIGEST !  s" " sl SLOT-FRAGMENTS !  s" " sl SLOT-PRESENT !
   NULLABLE:NONE sl SLOT-CARRIES !
   s" " sl SLOT-GUARD !  t sl SLOT-TEXT ! ;

: STRING-TYPES? ( ^VEC:vector<datatype> -- bool ) {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT DATATYPE-IRI @
      XSD-STRING$ STR:= 0= if
         false unloop exit
      then
   loop true ;

\ Whether a shape's `values` limit its terms.
: LIMITED? ( nullable<VEC:vector<member>> -- bool )
   MATCH nullable none OF false ENDOF some OF drop true ENDOF ;MATCH ;

\ Rejects a `key` on a shape holding a term no key set lists, or IRIs and
\ strings both: a set's name x would mean the IRI x and the string x.
: CHECK-KEY-SHAPE ( ^reading ^slot-read -- ) {: rd:^ r:^ :}
   r SLOT-READ-SEEN @ 4 BIT? 0= if exit then
   rd READING-STORE @ STORE-SHAPES @ r SLOT-READ-SHAPE @ VEC:AT {: sh:^ :}
   sh SHAPE-HOLDS @ MATCH holds
      any OF false ENDOF
      uris OF true ENDOF
      literals OF STRING-TYPES? sh SHAPE-VALUES @ LIMITED? or ENDOF
   ;MATCH if exit then
   r SLOT-READ-SHAPE-AT @
   s" a shape holding only IRIs or only xsd:string literals beside `key`"
   s" give the slot a shape holding only IRIs or only xsd:string literals, or remove `key`: a key set lists only IRIs and strings"
   JSON:REJECT-PLACE ;

\ Whether the key has a `lookup`.
: KEY-LOOKUP? ( nullable<key> -- bool )
   MATCH nullable
      none OF false ENDOF
      some OF KEY-FROM @ STR:LEN 0<> ENDOF
   ;MATCH ;

: LOOKUP? ( ^slot-read -- bool ) SLOT-READ-KEY @ KEY-LOOKUP? ;

: SLOT-LOOKUP? ( ^slot -- bool ) SLOT-KEY @ KEY-LOOKUP? ;

\ `indexed` reaches rows through a digest, and a `lookup`'s column is outside `from`.
: BARE-INDEXED? ( ^slot -- bool ) {: sl:^ :}
   sl SLOT-INDEXED? sl SLOT-DIGEST @ STR:LEN 0= and sl SLOT-LOOKUP? 0= and ;

\ At a column of `cols`'s `}`; iri: the column holds an s or p.
: ENTRY-END ( JSON:reader ^reading ^slot-read ^VEC:vector<slot> bool
      -- JSON:reader )
   {: rd:^ r:^ alts:^ iri:bool :}
   r SLOT-READ-SEEN @ {: seen:n :}
   seen 0 BIT? seen 1 BIT? and seen 2 BIT? 0= and 0= if ENTRY-REJECT then
   iri seen 4 BIT? and if
      r SLOT-READ-KEY-AT @ s" no `key` in a column of an `s` or `p` slot"
      s" remove `key`: it belongs on a column slot or a column of an `o` slot's `cols`"
      JSON:REJECT-PLACE
   then
   r LOOKUP? if
      rd READING-LOOKUP-AT @ s" no `lookup` in a column of `cols`"
      s" remove `lookup`: a column of `cols` is a column of `from`"
      JSON:REJECT-PLACE
   then
   rd r CHECK-KEY-SHAPE
   seen 11 BIT? if
      r SLOT-READ-CARRIES-AT @ s" no `carries` in a column of `cols`"
      s" move `carries` beside `cols`: it holds for the slot's value, whichever column holds it"
      JSON:REJECT-PLACE
   then
   seen 8 BIT? if
      r SLOT-READ-NOTNULL-AT @ s" no `notnull` in a column of `cols`"
      s" move `notnull` beside `cols`: a column of `cols` is NULL where another holds the value"
      JSON:REJECT-PLACE
   then
   r alts VEC:PUSH SLOT-COLUMN! ;

\ Rejects a shape that lists a datatype in an s or p slot, or in a column
\ of its `cols`.
: CHECK-IRI-SHAPE ( ^reading ^slot-read -- ) {: rd:^ r:^ :}
   r SLOT-READ-SEEN @ 1 BIT? 0= if exit then
   rd READING-STORE @ STORE-SHAPES @ r SLOT-READ-SHAPE @ VEC:AT
   SHAPE-HOLDS @ MATCH holds
      any OF true ENDOF
      uris OF true ENDOF
      literals OF drop false ENDOF
   ;MATCH if exit then
   r SLOT-READ-SHAPE-AT @ s" a shape that lists no datatype in `holds`"
   s" name a shape whose `holds` is `uri`: an RDF subject or predicate is an IRI"
   JSON:REJECT-PLACE ;

: READ-ENTRY ( JSON:reader ^reading ^VEC:vector<slot> bool -- JSON:reader )
   {: rd:^ alts:^ iri:bool :}
   rd READING-ENTRY @ {: r:^ :}
   r SLOT-START
   begin JSON:READ-NEXT JSON:T-KEY = while rd r ENTRY-MEMBER repeat
   iri r SLOT-READ-SEEN @ 12 BIT? and if
      r SLOT-READ-GUARD-AT @ s" no `guard` in a column of an `s` or `p` slot"
      REJECT-GUARD
   then
   rd r alts iri ENTRY-END
   iri if rd r CHECK-IRI-SHAPE then ;

\ Pushes each column of `cols` onto alts; iri: they hold an s or p.
: READ-ENTRIES ( JSON:reader ^reading ^VEC:vector<slot> bool -- JSON:reader )
   {: rd:^ alts:^ iri:bool :}
   JSON:READ-TOKEN JSON:T-ARR <> if
      s" an array of columns"
      s" list the columns as objects with `col` and `shape`" JSON:READ-REJECT
   then
   begin JSON:READ-NEXT dup JSON:T-ARR-END <> while
      JSON:T-OBJ <> if ENTRY-REJECT then
      rd alts iri READ-ENTRY
   repeat drop ;

: SLOT-MEMBER ( JSON:reader ^reading ^slot-read ^VEC:vector<slot> bool
      -- JSON:reader )
   {: rd:^ r:^ alts:^ iri:bool :}
   rd r SLOT-MARK {: k:n :}
   k 3 = if rd alts iri READ-ENTRIES exit then
   rd r k MEMBER-VALUE ;

\ The members `cols` rejects beside it, at their values.
: BESIDE-CHECK ( ^slot-read -- ) {: r:^ :}
   r SLOT-READ-SEEN @ {: seen:n :}
   seen 0 BIT? if r SLOT-READ-COL-AT @ BESIDE-COLS then
   seen 1 BIT? if
      r SLOT-READ-SHAPE-AT @ s" no `shape` beside `cols`"
      s" remove it: each column of `cols` names its shape" JSON:REJECT-PLACE
   then
   seen 2 BIT? if r SLOT-READ-TERM-AT @ BESIDE-COLS then
   seen 4 BIT? if
      r SLOT-READ-KEY-AT @ s" no `key` beside `cols`" REJECT-KEY
   then
   seen 5 BIT? if
      r SLOT-READ-ONLY-AT @ s" no `only` beside `cols`" REJECT-ONLY
   then
   seen 6 BIT? if
      r SLOT-READ-PAIR-AT @ s" no `pair` beside `cols`" REJECT-PAIR
   then
   seen 12 BIT? if
      r SLOT-READ-GUARD-AT @ s" no `guard` beside `cols`" REJECT-GUARD
   then ;

\ At the `}` of a slot with `cols`, whose columns alts holds.
: COLS-END ( ^slot-read ^VEC:vector<slot> -- ) {: r:^ alts:^ :}
   r BESIDE-CHECK
   r SLOT-READ-SEEN @ {: seen:n :}
   seen 7 BIT? if
      r SLOT-READ-UNIQUE-AT @ s" no `unique` beside `cols`"
      s" remove `unique`: it belongs on a column slot or a column of `cols`"
      JSON:REJECT-PLACE
   then
   seen 14 BIT? if
      r SLOT-READ-INDEXED-AT @ s" no `indexed` beside `cols`"
      s" remove `indexed`: it belongs on a column slot or a column of `cols`"
      JSON:REJECT-PLACE
   then
   seen 9 BIT? if
      r SLOT-READ-DIGEST-AT @ s" no `digest` beside `cols`"
      s" remove `digest`: it belongs on a column slot or a column of `cols`"
      JSON:REJECT-PLACE
   then
   seen 13 BIT? if
      r SLOT-READ-FRAGMENTS-AT @ s" no `fragments` beside `cols`"
      s" remove `fragments`: it belongs on a column slot or a column of `cols`"
      JSON:REJECT-PLACE
   then
   seen 10 BIT? if
      r SLOT-READ-PRESENT-AT @ s" no `present` beside `cols`"
      s" move `present` into each column of `cols`: it tests that column's value"
      JSON:REJECT-PLACE
   then
   alts VEC:COUNT 2 < if
      r SLOT-READ-COLS-AT @ s" at least two columns"
      s" give one column as a slot with `col` and `shape`" JSON:REJECT-PLACE
   then
   r SLOT-READ-CARRIES @ {: ca :}
   alts VEC:COUNT 0 ?do
      ca alts i VEC:AT SLOT-CARRIES !
   loop ;

\ The members a term slot rejects beside `term`, at their values.
: TERM-CHECK ( ^slot-read -- ) {: r:^ :}
   r SLOT-READ-SEEN @ {: seen:n :}
   seen 1 BIT? if
      r SLOT-READ-SHAPE-AT @ s" no `shape` on a term slot" TERM-ALONE
   then
   seen 4 BIT? if
      r SLOT-READ-KEY-AT @ s" no `key` on a term slot" REJECT-KEY
   then
   seen 7 BIT? if
      r SLOT-READ-UNIQUE-AT @ s" no `unique` on a term slot" TERM-ALONE
   then
   seen 14 BIT? if
      r SLOT-READ-INDEXED-AT @ s" no `indexed` on a term slot" TERM-ALONE
   then
   seen 8 BIT? if
      r SLOT-READ-NOTNULL-AT @ s" no `notnull` on a term slot" TERM-ALONE
   then
   seen 9 BIT? if
      r SLOT-READ-DIGEST-AT @ s" no `digest` on a term slot" TERM-ALONE
   then
   seen 13 BIT? if
      r SLOT-READ-FRAGMENTS-AT @ s" no `fragments` on a term slot" TERM-ALONE
   then
   seen 10 BIT? if
      r SLOT-READ-PRESENT-AT @ s" no `present` on a term slot" TERM-ALONE
   then
   seen 11 BIT? if
      r SLOT-READ-CARRIES-AT @ s" no `carries` on a term slot" TERM-ALONE
   then ;

\ At the `}` of a column or term slot, which it pushes onto alts.
: ONE-END ( JSON:reader ^reading ^slot-read ^VEC:vector<slot>
      -- JSON:reader )
   {: rd:^ r:^ alts:^ :}
   r SLOT-READ-SEEN @ {: seen:n :}
   seen 0 BIT? {: col:bool :}  seen 2 BIT? {: term:bool :}
   col term and  col term or 0=  or if
      s" one of `col`, `term` and `cols`"
      s" give a column with `col` and `shape`, a constant `term`, or columns in `cols`"
      JSON:READ-REJECT
   then
   col seen 1 BIT? 0= and if
      s" a `shape` beside `col`" s" name the column's shape in `shape`"
      JSON:READ-REJECT
   then
   seen 5 BIT? if
      r SLOT-READ-ONLY-AT @ s" no `only` outside a column of `cols`"
      REJECT-ONLY
   then
   seen 6 BIT? if
      r SLOT-READ-PAIR-AT @ s" no `pair` outside a column of `cols`"
      REJECT-PAIR
   then
   seen 12 BIT? if
      r SLOT-READ-GUARD-AT @ s" no `guard` outside a column of `cols`"
      REJECT-GUARD
   then
   term if r TERM-CHECK r SLOT-READ-TEXT @ alts VEC:PUSH SLOT-TERM! exit then
   rd r CHECK-KEY-SHAPE
   r alts VEC:PUSH SLOT-COLUMN! ;

\ Rejects a `lookup` on a subject slot: rows, `unique` and subject tests
\ read a subject's `col` as a column of `from`.
: SUBJECT-LOOKUP ( ^reading ^slot-read -- ) {: rd:^ r:^ :}
   r LOOKUP? 0= if exit then
   rd READING-LOOKUP-AT @ s" no `lookup` on a subject slot"
   s" remove `lookup`: a subject's `col` is a column of `from`"
   JSON:REJECT-PLACE ;

\ Rejects a literal `term` in an s or p slot.
: CHECK-IRI-TERM ( ^slot-read -- ) {: r:^ :}
   r SLOT-READ-SEEN @ 2 BIT? 0= r SLOT-READ-URI @ or if exit then
   r SLOT-READ-TERM-AT @ s" a term of type `uri`"
   s" write a uri term: an RDF subject or predicate is an IRI"
   JSON:REJECT-PLACE ;

\ Records part k of the slot, and its col, in its key.
: PART-IN-KEY ( ^slot-read n -- ) {: r:^ k:n :}
   r SLOT-READ-KEY @ MATCH nullable
      none OF ENDOF
      some OF {: key:^ :}
         k key KEY-PART ! r SLOT-READ-COL @ key KEY-SLOT-COL !
      ENDOF
   ;MATCH ;

\ Pushes the slot's alternatives, its columns for `cols`, else itself;
\ k: the slot's part, 0 s, 1 p, 2 o.
: READ-SLOT ( JSON:reader ^reading ^VEC:vector<slot> n -- JSON:reader )
   {: rd:^ alts:^ k:n :}
   REQUIRE-OBJECT
   rd READING-SLOT @ {: r:^ :}
   r SLOT-START
   begin JSON:READ-NEXT JSON:T-KEY = while
      rd r alts k 2 < SLOT-MEMBER
   repeat
   r SLOT-READ-SEEN @ 3 BIT? if r alts COLS-END exit then
   rd r alts ONE-END
   k 2 < if r CHECK-IRI-TERM rd r CHECK-IRI-SHAPE then
   k 0= if rd r SUBJECT-LOOKUP exit then
   r k PART-IN-KEY ;

\ Points the record's slot pos at the slot: 0 s, 1 p, 2 o.
: SLOT! ( ^slot ^source n -- )
   {: sl r:^ pos:n :}
   pos 0= if sl r SOURCE-S ! exit then
   pos 1 = if sl r SOURCE-P ! exit then
   sl r SOURCE-O ! ;

\ Points slot pos of the records r of list whose (r / inner) mod w is e
\ at the slot, entry e of w.
: PLACE-ENTRY ( ^slot n n n n ^VEC:vector<source> -- )
   {: sl:^ pos:n e:n w:n inner:n list:^ :}
   list VEC:COUNT e inner * ?do
      i {: at:n :}
      inner 0 ?do sl list at i + VEC:AT pos SLOT! loop
   inner w * +loop ;

\ Points slot pos of list's records at alts, a slot's alternatives;
\ inner as PLACE-ENTRY takes it.
: PLACE-SLOT ( ^VEC:vector<slot> n n ^VEC:vector<source> -- )
   {: alts:^ pos:n inner:n list:^ :}
   alts VEC:COUNT {: w:n :}
   w 0 ?do alts i VEC:AT pos i w inner list PLACE-ENTRY loop ;

\ Whether the record reads a type, as `carries` names its source: its s a
\ `unique` column, its p a term and its o a column with a `key`.
: TYPE-RECORD? ( ^source -- bool )
   {: r:^ :}
   r SOURCE-S @ SLOT-UNIQUE?  r SOURCE-P @ SLOT-TERM? and
   r SOURCE-O @ SLOT-KEY @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH and ;

\ F's place in the calls, added at its first source; -1 where it is none.
: CALL-PLACE ( ^reading str -- n )
   {: rd:^ f:str :}
   rd READING-CALLED @ f MAP:GET MATCH option
      some OF exit ENDOF
      none OF ENDOF
   ;MATCH
   rd READING-WORK @ ARENA:ALLOCATOR {: work:^ :}
   work 0 [type] call-string VEC:NEW {: ss:^ :}
   f ss ROWS-CALL? 0= if -1 exit then
   rd READING-ARENA @ ARENA:ALLOCATOR ss VEC:COUNT [type] call-string VEC:NEW-N
   {: kept:^ :}
   ss VEC:COUNT 0 ?do ss i VEC:AT @ kept i VEC:AT ! loop
   rd READING-CALLS @ {: calls:^ :}  calls VEC:COUNT {: k:n :}
   calls VEC:PUSH {: c:^ :}
   f c ROWS-CALL-TEXT !  kept c ROWS-CALL-STRINGS !
   rd READING-CALLED work MAP:ROOM  k rd READING-CALLED @ f MAP:SET  k ;

\ The origins' string of t's text, t at its first ask.
: SQL-TEXT$ ( ^reading str -- str )
   {: rd:^ t:str :}
   rd READING-SQL-TEXTS @ {: ts:^ :}
   rd READING-SQL-PLACES @ t MAP:GET MATCH option
      some OF ts swap VEC:AT @ exit ENDOF
      none OF ENDOF
   ;MATCH
   ts VEC:COUNT {: k:n :}
   t ts VEC:PUSH !
   rd READING-SQL-PLACES rd READING-WORK @ ARENA:ALLOCATOR MAP:ROOM
   k rd READING-SQL-PLACES @ t MAP:SET  t ;

\ A copy of names in the store's arena.
: KEEP-NAMES ( ^reading ^VEC:vector<str> -- ^VEC:vector<str> )
   {: rd:^ from:^ :}
   rd READING-ARENA @ ARENA:ALLOCATOR from VEC:COUNT [type] str VEC:NEW-N
   {: to:^ :}
   from VEC:COUNT 0 ?do from i VEC:AT @ to i VEC:AT ! loop to ;

\ Adds the source's block, its count records in work with their slots
\ unset.
: ADD-BLOCK ( ^reading n -- ^VEC:vector<source> ) {: rd:^ count:n :}
   rd READING-SOURCE @ {: src:^ :}
   rd READING-BLOCKS @ VEC:PUSH {: b:^ :}
   rd READING-WORK @ ARENA:ALLOCATOR count [type] source VEC:NEW-N
   {: list:^ :}
   list b RECORD-BLOCK-RECORDS !
   b RECORD-BLOCK-ORIGIN {: org:^ :}
   rd src SOURCE-READ-FROM @ SQL-TEXT$ org ORIGIN-FROM !
   src SOURCE-READ-TABLE @ {: t:str :}
   t STR:LEN 0= if org ORIGIN-FROM @ else rd t SQL-TEXT$ then
   org ORIGIN-TABLE !
   rd src SOURCE-READ-UNSCOPED @ SQL-TEXT$ org ORIGIN-UNSCOPED !
   src SOURCE-READ-ROWS @ org ORIGIN-ROWS !
   rd src SOURCE-READ-ROWS @ CALL-PLACE org ORIGIN-CALL !
   src SOURCE-READ-ROWS @ {: rows:str :}
   org ORIGIN-CALL @ 0< if
      rd rows STR:LEN 0<> if rows else src SOURCE-READ-FROM @ then HEAD-PLACE
   else -1 then org ORIGIN-HEAD !
   src SOURCE-READ-WHERE @ org ORIGIN-WHERE !
   src SOURCE-READ-SCOPE @ org ORIGIN-SCOPE !
   src SOURCE-READ-SCAN @ org ORIGIN-SCAN !
   rd rd READING-IMPLIES @ KEEP-NAMES org ORIGIN-IMPLIES !
   rd rd READING-FOLLOWS @ KEEP-NAMES org ORIGIN-FOLLOWS !
   src SOURCE-READ-GRAPH @ org ORIGIN-GRAPH !
   src SOURCE-READ-NOTNULL @ org ORIGIN-NOTNULL !
   list ;

: KEY= ( nullable<key> nullable<key> -- bool )
   {: a b :}
   a MATCH nullable
      none OF
         b MATCH nullable none OF true ENDOF some OF drop false ENDOF ;MATCH
      ENDOF
      some OF {: x:^ :}
         b MATCH nullable
            none OF false ENDOF
            some OF {: y:^ :}
               x KEY-COL @ y KEY-COL @ STR:= x KEY-SET @ y KEY-SET @ = and
               x KEY-FROM @ y KEY-FROM @ STR:= and
               x KEY-ON @ y KEY-ON @ STR:= and
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: PAIR= ( nullable<pair> nullable<pair> -- bool )
   {: a b :}
   a MATCH nullable
      none OF
         b MATCH nullable none OF true ENDOF some OF drop false ENDOF ;MATCH
      ENDOF
      some OF {: x:^ :}
         b MATCH nullable
            none OF false ENDOF
            some OF {: y:^ :}
               x PAIR-COL @ y PAIR-COL @ STR:=
               x PAIR-CALL @ y PAIR-CALL @ STR:= and
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: CARRY= ( nullable<carry> nullable<carry> -- bool )
   {: a b :}
   a MATCH nullable
      none OF
         b MATCH nullable none OF true ENDOF some OF drop false ENDOF ;MATCH
      ENDOF
      some OF {: x:^ :}
         b MATCH nullable
            none OF false ENDOF
            some OF {: y:^ :}
               x CARRY-P @ y CARRY-P @ STR:=
               x CARRY-GRAPH @ y CARRY-GRAPH @ STR:= and
               x CARRY-KEY @ NULLABLE:SOME y CARRY-KEY @ NULLABLE:SOME KEY=
               and
            ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

: BOOL= ( bool bool -- bool ) bool>n swap bool>n = ;

\ Whether two slots are equal in every field, strings by their text.
: SLOT= ( ^slot ^slot -- bool )
   {: a:^ b:^ :}
   a SLOT-COL @ b SLOT-COL @ STR:=  a SLOT-SHAPE @ b SLOT-SHAPE @ = and
   a SLOT-KEY @ b SLOT-KEY @ KEY= and
   a SLOT-ONLY @ b SLOT-ONLY @ KEY= and
   a SLOT-PAIR @ b SLOT-PAIR @ PAIR= and
   a SLOT-UNIQUE @ b SLOT-UNIQUE @ BOOL= and
   a SLOT-INDEXED @ b SLOT-INDEXED @ BOOL= and
   a SLOT-NOTNULL @ b SLOT-NOTNULL @ BOOL= and
   a SLOT-DIGEST @ b SLOT-DIGEST @ STR:= and
   a SLOT-FRAGMENTS @ b SLOT-FRAGMENTS @ STR:= and
   a SLOT-PRESENT @ b SLOT-PRESENT @ STR:= and
   a SLOT-CARRIES @ b SLOT-CARRIES @ CARRY= and
   a SLOT-GUARD @ b SLOT-GUARD @ STR:= and
   a SLOT-TEXT @ b SLOT-TEXT @ STR:= and ;

: SAME-ALTS? ( ^VEC:vector<slot> ^VEC:vector<slot> -- bool )
   {: a:^ b:^ :}
   a VEC:COUNT b VEC:COUNT <> if false exit then
   a VEC:COUNT 0 ?do
      a i VEC:AT b i VEC:AT SLOT= 0= if false unloop exit then
   loop true ;

\ alts in the store's arena: last's vector where its slots equal alts',
\ else an exact copy, which last then holds.
: KEEP-ALTS ( ^reading ^VEC:vector<slot> ^^VEC:vector<slot>
      -- ^VEC:vector<slot> )
   {: rd:^ alts:^ last:^ :}
   last @ alts SAME-ALTS? if last @ exit then
   rd READING-ARENA @ ARENA:ALLOCATOR alts VEC:COUNT [type] slot VEC:NEW-N
   {: kept:^ :}
   alts VEC:COUNT 0 ?do alts i VEC:AT @ kept i VEC:AT ! loop
   kept last ! kept ;

\ Notes the source's graph, a named one new to the store at its first
\ record.
: INDEX-GRAPH ( ^reading -- ) {: rd:^ :}
   rd READING-SOURCE @ SOURCE-READ-GRAPH @ {: g:str :}
   g STR:LEN 0= if exit then
   rd READING-NAMED @ g MAP:HAS? if exit then
   rd READING-NAMED rd READING-WORK @ ARENA:ALLOCATOR MAP:ROOM
   rd READING-RECORDS @ {: first:n :}
   first rd READING-NAMED @ g MAP:SET
   first rd READING-GRAPHS @ VEC:PUSH ! ;

\ Places the source's records in its block in PLACE-ENTRY's order, s
\ outermost, o innermost.
: ADD-RECORDS ( ^reading -- ) {: rd:^ :}
   rd READING-P @ VEC:COUNT {: wp:n :}  rd READING-O @ VEC:COUNT {: wo:n :}
   rd READING-S @ VEC:COUNT wp * wo * {: count:n :}
   rd count ADD-BLOCK {: list:^ :}
   rd rd READING-S @ rd READING-KEPT-S KEEP-ALTS 0 wp wo * list PLACE-SLOT
   rd rd READING-P @ rd READING-KEPT-P KEEP-ALTS 1 wo list PLACE-SLOT
   rd rd READING-O @ rd READING-KEPT-O KEEP-ALTS 2 1 list PLACE-SLOT
   rd INDEX-GRAPH
   count rd READING-RECORDS +!
   rd READING-P @ 0 VEC:AT SLOT-TERM? if rd READING-TERMS else rd READING-COLUMNS then
   count swap +! ;

: ROWS-REJECT ( JSON:reader -- )
   s\" an object {\"from\": F, \"where\": c, \"scope\": d, \"implies\": [c1, ...], \"follows\": [k1, ...], \"scan\": S} of strings that are not empty, `scope`, `implies`, `follows` and `scan` optional"
   s" give `rows` a FROM item in `from`, its boolean column in `where` and, optionally, its scope column in `scope`, the columns its rows make true in `implies`, the columns that place a row in scope as its subject column does in `follows` and the FROM item of its rows where c is true in `scan`"
   JSON:READ-REJECT ;

: READ-IMPLIES ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-ARR <> if
      s" an array of SQL column names"
      s" list in an array the boolean columns of `rows` that its `where` and `scope` make true"
      JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-ARR-END <> while
      rd s" a SQL column name"
      s" name a boolean column of `rows` that its `where` and `scope` make true"
      HOST-TEXT-COLUMN NAME$ rd READING-IMPLIES @ VEC:PUSH !
   repeat ;

: READ-FOLLOWS ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-ARR <> if
      s" an array of SQL column names"
      s" list in an array the columns of `rows` that place a row in scope as its subject column does"
      JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-ARR-END <> while
      JSON:READ-PLACE rd READING-FOLLOWS-AT @ VEC:PUSH !
      rd s" a SQL column name"
      s" name a column of `rows` that places a row in scope as its subject column does"
      HOST-TEXT-COLUMN NAME$ rd READING-FOLLOWS @ VEC:PUSH !
   repeat ;

: ROWS-MEMBER ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   rd READING-SOURCE @ {: src:^ :}
   rd SCRATCH$ {: name:str :}
   name s" from" STR:= if
      rd READING-LEAF 0 MARK
      rd s" a SQL FROM item" s" name the FROM item `rows` reads in `from`"
      HOST-TEXT-ITEM NAME$ src SOURCE-READ-ROWS ! exit
   then
   name s" where" STR:= if
      rd READING-LEAF 1 MARK
      rd s" a SQL column name" s" name the boolean column of `rows` in `where`"
      HOST-TEXT-COLUMN NAME$ src SOURCE-READ-WHERE ! exit
   then
   name s" scope" STR:= if
      rd READING-LEAF 2 MARK
      rd s" a SQL column name"
      s" name the scope column of `rows` in `scope`, or remove `scope`"
      HOST-TEXT-COLUMN NAME$ src SOURCE-READ-SCOPE ! exit
   then
   name s" implies" STR:= if
      rd READING-LEAF 3 MARK rd READ-IMPLIES exit
   then
   name s" follows" STR:= if
      rd READING-LEAF 5 MARK rd READ-FOLLOWS exit
   then
   name s" scan" STR:= if
      rd READING-LEAF 4 MARK
      rd s" a SQL FROM item"
      s" name the FROM item of the rows of `from` where `where` is true in `scan`, or remove `scan`"
      HOST-TEXT-ITEM NAME$ src SOURCE-READ-SCAN ! exit
   then
   s" `from`, `where`, `scope`, `implies`, `follows` or `scan`"
   s" remove the member: `rows` has no other" JSON:READ-REJECT ;

: READ-ROWS ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-OBJ <> if
      s\" an object {\"from\": F, \"where\": c, \"scope\": d, \"implies\": [c1, ...], \"follows\": [k1, ...], \"scan\": S}"
      s" write `rows` as a JSON object" JSON:READ-REJECT
   then
   0 rd READING-LEAF !
   begin JSON:READ-NEXT JSON:T-KEY = while rd ROWS-MEMBER repeat
   rd READING-LEAF @ {: seen:n :}
   seen 0 BIT? seen 1 BIT? and 0= if ROWS-REJECT then ;

: SOURCE-INDEX ( str -- n ) {: name:str :}
   name s" from" STR:= if 0 exit then
   name s" rows" STR:= if 1 exit then
   name s" graph" STR:= if 2 exit then
   name s" s" STR:= if 3 exit then
   name s" p" STR:= if 4 exit then
   name s" o" STR:= if 5 exit then
   name s" table" STR:= if 6 exit then
   -1 ;

\ The alternatives of slot member k: 3 s, 4 p, 5 o.
: ALTS ( ^reading n -- ^VEC:vector<slot> ) {: rd:^ k:n :}
   k 3 = if rd READING-S @ exit then
   k 4 = if rd READING-P @ exit then
   rd READING-O @ ;

\ Sets bit k-3 of the source's notnull where slot member k, just read, is
\ a `cols` with `notnull`.
: +NOTNULL ( ^reading n -- ) {: rd:^ k:n :}
   rd READING-SLOT @ {: r:^ :}
   r SLOT-READ-SEEN @ 3 BIT? r SLOT-READ-NOTNULL @ and 0= if exit then
   rd READING-SOURCE @ SOURCE-READ-NOTNULL {: m:^ :}
   m @ k 3 - BIT or m ! ;

\ A source's `table`, a name no statement holds.
: READ-TABLE ( JSON:reader ^reading -- JSON:reader str ) {: rd:^ :}
   REQUIRE-STRING rd SAVED$ {: name:str :}
   name STR:LEN 0<> if name exit then
   JSON:READ-PLACE s" a table name that is not empty"
   s" name the table the source's rows come from in `table`, or remove `table`"
   JSON:REJECT-PLACE ;

\ Rejects member k, the reader on its key, where it is `from` or `rows` and
\ seen holds the other.
: FROM-AND-ROWS ( JSON:reader n n -- JSON:reader ) {: seen:n k:n :}
   k 2 < 0= if exit then
   seen 1 k - BIT? 0= if exit then
   s" `from` or `rows`, not both"
   s" remove `from`: `rows` gives the source's FROM item" JSON:READ-REJECT ;

: SOURCE-MEMBER ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   rd READING-SOURCE @ {: src:^ :}
   rd SCRATCH$ SOURCE-INDEX {: k:n :}
   k 0< if
      s" `from`, `rows`, `table`, `graph`, `s`, `p` or `o`"
      s" remove the member: a source has no other" JSON:READ-REJECT
   then
   src SOURCE-READ-SEEN @ k FROM-AND-ROWS
   src SOURCE-READ-SEEN k MARK
   k 0 = if
      rd s" a SQL FROM item" s" name the FROM item the source reads in `from`"
      HOST-TEXT-ITEM NAME$ src SOURCE-READ-FROM ! exit
   then
   k 1 = if rd READ-ROWS exit then
   k 2 = if rd READ-GRAPH src SOURCE-READ-GRAPH ! exit then
   k 6 = if rd READ-TABLE src SOURCE-READ-TABLE ! exit then
   rd rd k ALTS k 3 - READ-SLOT rd k +NOTNULL ;

: SOURCE-START ( ^reading -- ) {: rd:^ :}
   rd READING-SOURCE @ {: src:^ :}
   0 src SOURCE-READ-SEEN !
   0 src SOURCE-READ-NOTNULL !
   s" " src SOURCE-READ-FROM !
   s" " src SOURCE-READ-TABLE !
   s" " src SOURCE-READ-UNSCOPED !
   s" " src SOURCE-READ-ROWS !
   s" " src SOURCE-READ-WHERE !
   s" " src SOURCE-READ-SCOPE !
   s" " src SOURCE-READ-SCAN !
   rd READING-IMPLIES @ 0 VEC:RESIZE
   rd READING-FOLLOWS @ 0 VEC:RESIZE
   rd READING-FOLLOWS-AT @ 0 VEC:RESIZE
   rd READING-S @ 0 VEC:RESIZE
   rd READING-P @ 0 VEC:RESIZE
   rd READING-O @ 0 VEC:RESIZE ;

\ The FROM item of F's rows where c, and d unless empty, are true.
: ROWS-ITEM$ ( ^reading str str str -- str )
   {: rd:^ f:str c:str d:str :}
   rd READING-WORK @ ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: b:^ :}
   s" (SELECT * FROM " b VEC:APPEND  f b VEC:APPEND
   s"  AS u WHERE u." b VEC:APPEND  c b VEC:APPEND
   d STR:LEN 0<> if s"  AND u." b VEC:APPEND  d b VEC:APPEND then
   s" )" b VEC:APPEND
   b VEC:BYTES rd READING-ARENA @ SAVE$ ;

\ Sets a `rows` source's `from` and, with a scope, its `unscoped`.
: ROWS-FROM ( ^reading -- ) {: rd:^ :}
   rd READING-SOURCE @ {: src:^ :}
   src SOURCE-READ-ROWS @ {: f:str :}
   src SOURCE-READ-WHERE @ {: c:str :}
   src SOURCE-READ-SCOPE @ {: d:str :}
   rd f c d ROWS-ITEM$ src SOURCE-READ-FROM !
   d STR:LEN 0= if exit then
   rd f c s" " ROWS-ITEM$ src SOURCE-READ-UNSCOPED ! ;

\ At a source's `}`: rejects it unless seen holds `from` or `rows`.
: FROM-OR-ROWS ( JSON:reader ^reading n -- JSON:reader )
   {: rd:^ seen:n :}
   seen 0 BIT? if exit then
   seen 1 BIT? 0= if
      s" a member `from` or `rows`"
      s" give a source `from`, or `rows` for a source reading one SQL table"
      JSON:READ-REJECT
   then
   rd ROWS-FROM ;

\ At a source's `}`: rejects it where an earlier source reading its F, by
\ `from` or `rows`, names another `scan`, none counting as one.
: ONE-SCAN ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   rd READING-SOURCE @ {: src:^ :}
   src SOURCE-READ-ROWS @ {: rows:str :}
   rows STR:LEN 0= if src SOURCE-READ-FROM @ else rows then {: f:str :}
   rd READING-SCANS @ f MAP:GET MATCH option
      some OF {: k:n :}
         rd READING-BLOCKS @ k VEC:AT RECORD-BLOCK-ORIGIN ORIGIN-SCAN @
         src SOURCE-READ-SCAN @ STR:= if exit then
         s" one `scan`, or none, for every source reading one F"
         s" give each source reading this F, by `from` or `rows`, the same `scan`, or none"
         JSON:READ-REJECT ENDOF
      none OF ENDOF
   ;MATCH
   rd READING-SCANS rd READING-WORK @ ARENA:ALLOCATOR MAP:ROOM
   rd READING-BLOCKS @ VEC:COUNT rd READING-SCANS @ f MAP:SET ;

\ Whether a column slot of alts without a `lookup` reads column col of
\ `from`: a `lookup`'s col is its FROM item's.
: ALTS-READ? ( ^VEC:vector<slot> str -- bool )
   {: alts:^ col:str :}
   alts VEC:COUNT 0 ?do
      alts i VEC:AT {: sl:^ :}
      sl SLOT-COL @ col STR:= sl SLOT-LOOKUP? 0= and if
         true unloop exit
      then
   loop false ;

: SUBJECT-FOLLOWS ( JSON:place -- )
   s" a `follows` column other than the subject slot's"
   s" remove the column from `follows`: the subject column places its rows in scope already"
   JSON:REJECT-PLACE ;

: UNREAD-FOLLOWS ( JSON:place -- )
   s" a `follows` column that the source's `p` or `o` reads"
   s" remove the column from `follows`, or read it in the source's `p` or `o`"
   JSON:REJECT-PLACE ;

: UNSCOPED-FOLLOWS ( JSON:place -- )
   s" `follows` columns only in a `rows` with `scope`"
   s" name the scope column of `rows` in `scope`, or remove `follows`"
   JSON:REJECT-PLACE ;

\ At a source's `}`: rejects a `follows` column its subject slot reads, or
\ one no slot or `cols` entry of its `p` or `o` reads, or any on a source
\ without `scope`.
: CHECK-FOLLOWS ( ^reading -- ) {: rd:^ :}
   rd READING-FOLLOWS @ {: cols:^ :}
   cols VEC:COUNT 0<> rd READING-SOURCE @ SOURCE-READ-SCOPE @ STR:LEN 0= and if
      rd READING-FOLLOWS-AT @ 0 VEC:AT @ UNSCOPED-FOLLOWS
   then
   cols VEC:COUNT 0 ?do
      cols i VEC:AT @ {: col:str :}
      rd READING-FOLLOWS-AT @ i VEC:AT @ {: at :}
      rd READING-S @ col ALTS-READ? if at SUBJECT-FOLLOWS then
      rd READING-P @ col ALTS-READ? rd READING-O @ col ALTS-READ? or
      0= if at UNREAD-FOLLOWS then
   loop ;

\ Gives each `carries` read from the first on that names no graph the
\ source's, before ADD-RECORDS compares its slots with the last source's.
: OWN-CARRIES ( ^reading n -- ) {: rd:^ first:n :}
   rd READING-CARRIES @ {: list:^ :}
   list VEC:COUNT first ?do
      list i VEC:AT {: e:^ :}
      e CARRY-READ-OWN @ if
         rd READING-SOURCE @ SOURCE-READ-GRAPH @
         e CARRY-READ-CARRY @ CARRY-GRAPH !
      then
   loop ;

: READ-SOURCE ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   REQUIRE-OBJECT
   rd SOURCE-START
   rd READING-CARRIES @ VEC:COUNT {: first:n :}
   begin JSON:READ-NEXT JSON:T-KEY = while rd SOURCE-MEMBER repeat
   rd READING-SOURCE @ SOURCE-READ-SEEN @ {: seen:n :}
   rd seen FROM-OR-ROWS
   rd ONE-SCAN
   seen 2 s" a member `graph`" NEED
   seen 3 s" a member `s`" NEED
   seen 4 s" a member `p`" NEED
   seen 5 s" a member `o`" NEED
   rd CHECK-FOLLOWS
   rd first OWN-CARRIES
   rd ADD-RECORDS ;

\ The text of record k's `p` term, empty for a column.
: P-TEXT ( ^store n -- str )
   {: store:^ k:n :}
   store STORE-SOURCES @ k VEC:AT SOURCE-P @ SLOT-TEXT @ ;

\ Whether record j's `p` text sorts before record k's, or they are equal
\ and j is before k.
: TERM-BEFORE? ( n n ^store -- bool )
   {: j:n k:n store:^ :}
   store j P-TEXT {: a:str :}  store k P-TEXT {: b:str :}
   a b STR:= if j k < else a b STR:< then ;

: GRAPH-OF ( ^store n -- str )
   {: store:^ k:n :}
   store STORE-SOURCES @ k VEC:AT SOURCE-ORIGIN @ ORIGIN-GRAPH @ ;

: GRAPH-BEFORE? ( n n ^store -- bool )
   {: j:n k:n store:^ :}
   store j GRAPH-OF {: a:str :}  store k GRAPH-OF {: b:str :}
   a b STR:= if j k < else a b STR:< then ;

\ A column's or the default graph's text is empty and names no term.
: +TEXT-MEMBER ( ^VEC:vector<member> str -- )
   {: read:^ t:str :}
   t STR:LEN 0= if exit then
   read VEC:PUSH {: m:^ :}  t m MEMBER-NAME !  s" " m MEMBER-KEYS ! ;

\ Whether the order's k-th name differs from the one before it.
: NEW-NAME? ( ^VEC:vector<member> ^VEC:vector<n> n -- bool )
   {: read:^ order:^ k:n :}
   k 0= if true exit then
   read order k 1- ORDER-NAME read order k ORDER-NAME STR:= 0= ;

: KEEP-TEXTS ( ^reading -- ) {: rd:^ :}
   rd READING-STORE @ {: store:^ :}
   rd READING-WORK @ {: work :}  work ARENA:MARK {: mark:n :}
   work ARENA:ALLOCATOR 0 [type] member VEC:NEW {: read:^ :}
   store STORE-SOURCES @ {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT {: src:^ :}
      read src SOURCE-S @ SLOT-TEXT @ +TEXT-MEMBER
      read src SOURCE-P @ SLOT-TEXT @ +TEXT-MEMBER
      read src SOURCE-O @ SLOT-TEXT @ +TEXT-MEMBER
   loop
   store STORE-GRAPHS @ {: firsts:^ :}
   firsts VEC:COUNT 0 ?do
      read store firsts i VEC:AT @ GRAPH-OF +TEXT-MEMBER
   loop
   rd read ORDER-OF {: order:^ :}
   0 order VEC:COUNT 0 ?do
      read order i NEW-NAME? if
         order i VEC:AT @  over order swap VEC:AT !  1+
      then
   loop order swap VEC:RESIZE-N
   rd read order KEEP-SORTED store STORE-TEXTS !
   work mark ARENA:CUT ;

: KEEP-RUNS ( ^reading -- ) {: rd:^ :}
   rd READING-STORE @ {: store:^ :}
   store STORE-TERMS @ {: terms:^ :}  store STORE-TEXTS @ {: texts:^ :}
   terms VEC:COUNT {: k:n :}  texts VEC:COUNT {: c:n :}
   rd READING-ARENA @ ARENA:ALLOCATOR c 1+ [type] n VEC:NEW-N {: runs:^ :}
   0 c 0 ?do
      texts i VEC:AT MEMBER-NAME @ {: t:str :}
      k [: terms swap VEC:AT @ store swap P-TEXT t STR:< ;]
      SORT:PARTITION-POINT
      dup runs i VEC:AT !
   loop drop
   k runs c VEC:AT !  runs store STORE-RUNS ! ;

: INDEX-RECORDS ( ^reading -- ) {: rd:^ :}
   rd READING-STORE @ {: store:^ :}
   store STORE-TERMS @ {: terms:^ :}  store STORE-COLUMNS @ {: columns:^ :}
   store STORE-SOURCES @ {: list:^ :}
   list VEC:COUNT 0 ?do
      list i VEC:AT SOURCE-P @ SLOT-TERM? if terms else columns then
      VEC:PUSH i swap !
   loop
   terms VEC:COUNT {: k:n :}
   k 1 > if terms 0 VEC:AT k [: store TERM-BEFORE? ;] SORT:SORT! then
   columns VEC:COUNT {: c:n :}
   c 1 > if columns 0 VEC:AT c [: store GRAPH-BEFORE? ;] SORT:SORT! then
   rd KEEP-TEXTS rd KEEP-RUNS ;

\ Keeps the block's origin at org and its sources as the store's from
\ first on, which point at it; answers the record after them.
: KEEP-BLOCK ( ^store n ^record-block ^origin -- n )
   {: store:^ first:n b:^ org:^ :}
   b RECORD-BLOCK-RECORDS @ {: list:^ :}
   list VEC:COUNT {: count:n :}
   b RECORD-BLOCK-ORIGIN @ org !
   first org ORIGIN-FIRST !  first count + org ORIGIN-END !
   store STORE-SOURCES @ {: to:^ :}
   count 0 ?do
      to first i + VEC:AT {: r:^ :}
      list i VEC:AT @ r !  org r SOURCE-ORIGIN !
   loop
   first count + ;

\ Makes the store's vectors over its records, exact, the small ones first,
\ so they share a chunk, and the origins the records point at; INDEX-RECORDS
\ fills terms and columns.
: KEEP-RECORDS ( ^reading -- ) {: rd:^ :}
   rd READING-STORE @ {: store:^ :}
   rd READING-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   rd READING-BLOCKS @ {: blocks:^ :}
   rd READING-GRAPHS @ {: graphs:^ :}
   al rd READING-TERMS @ [type] n VEC:NEW-N store STORE-TERMS !
   al rd READING-COLUMNS @ [type] n VEC:NEW-N store STORE-COLUMNS !
   store STORE-TERMS @ 0 VEC:RESIZE  store STORE-COLUMNS @ 0 VEC:RESIZE
   al graphs VEC:COUNT [type] n VEC:NEW-N {: kept:^ :}
   graphs VEC:COUNT 0 ?do graphs i VEC:AT @ kept i VEC:AT ! loop
   kept store STORE-GRAPHS !
   rd READING-CALLS @ {: calls:^ :}
   al calls VEC:COUNT [type] rows-call VEC:NEW-N {: called:^ :}
   calls VEC:COUNT 0 ?do calls i VEC:AT @ called i VEC:AT ! loop
   called store STORE-CALLS !
   rd READING-HEADS @ {: heads:^ :}
   al heads VEC:COUNT [type] str VEC:NEW-N {: headed:^ :}
   heads VEC:COUNT 0 ?do heads i VEC:AT @ headed i VEC:AT ! loop
   headed store STORE-HEADS !
   al blocks VEC:COUNT [type] origin VEC:NEW-N {: origins:^ :}
   al rd READING-RECORDS @ [type] source VEC:NEW-N store STORE-SOURCES !
   0 blocks VEC:COUNT 0 ?do
      store swap blocks i VEC:AT origins i VEC:AT KEEP-BLOCK
   loop drop ;

\ Whether block b is one record that TYPE-RECORD? holds of, whose p term's
\ text is p; a source with `cols` has several.
: TYPE-BLOCK? ( ^record-block str -- bool )
   {: b:^ p:str :}
   b RECORD-BLOCK-RECORDS @ {: list:^ :}
   list VEC:COUNT 1 <> if false exit then
   list 0 VEC:AT {: r:^ :}
   r TYPE-RECORD? 0= if false exit then
   r SOURCE-P @ SLOT-TEXT @ p STR:= ;

\ Rejects a `carries` whose p is the p of no source of its graph that
\ TYPE-BLOCK? holds of: at its `graph` where it names one and such a source
\ of another graph has the p, else at p.
: CHECK-CARRY ( ^reading ^carry-read -- ) {: rd:^ e:^ :}
   rd READING-BLOCKS @ {: blocks:^ :}
   e CARRY-READ-CARRY @ {: carry:^ :}
   carry CARRY-P @ carry CARRY-GRAPH @ {: p:str g:str :}
   e CARRY-READ-PLACE @
   blocks VEC:COUNT 0 ?do
      blocks i VEC:AT {: b:^ :}
      b p TYPE-BLOCK? if
         b RECORD-BLOCK-ORIGIN ORIGIN-GRAPH @ g STR:= if drop unloop exit then
         e CARRY-READ-OWN @ 0= if drop e CARRY-READ-GRAPH-AT @ then
      then
   loop
   s" the p of a source of `carries`' graph whose s is a unique column, p a term and o a keyed column"
   s" name such a type source's predicate and graph, or remove `carries`"
   JSON:REJECT-PLACE ;

: CHECK-CARRIES ( ^reading -- ) {: rd:^ :}
   rd READING-CARRIES @ {: list:^ :}
   list VEC:COUNT 0 ?do rd list i VEC:AT CHECK-CARRY loop ;

: READ-SOURCES ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-ARR <> if
      s" an array of sources" s" list the triple sources in an array"
      JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-ARR-END <> while rd READ-SOURCE repeat
   rd CHECK-CARRIES
   rd KEEP-RECORDS
   rd INDEX-RECORDS ;

: READ-ORDERED ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-ARR <> if
      s" an array of SQL function names"
      s" list the digests that keep order in an array" JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-ARR-END <> while
      rd s" a SQL function name" s" name a digest that keeps order"
      HOST-TEXT-FUNCTION NAME$
      rd READING-ORDERED @ VEC:PUSH !
   repeat ;

\ `parameterized` names a key set it may precede, so its names are kept
\ with their places until every set is read.
: READ-PARAMETERIZED ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   JSON:READ-TOKEN JSON:T-ARR <> if
      s" an array of key set names"
      s" list the parameterized key sets in an array" JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-ARR-END <> while
      REQUIRE-STRING
      JSON:READ-PLACE rd READING-PARAMETERIZED-AT @ VEC:PUSH !
      rd WORK$ rd READING-PARAMETERIZED @ VEC:PUSH !
   repeat ;

\ Marks each key set `parameterized` names, rejecting a name at its place where
\ `keys` declares no such set.
: MARK-PARAMETERIZED ( ^reading -- ) {: rd:^ :}
   rd READING-SETS @ {: sets:^ :}  rd READING-PARAMETERIZED @ {: names:^ :}
   names VEC:COUNT 0 ?do
      sets names i VEC:AT @ SET-INDEX {: k:n :}
      k 0< if rd READING-PARAMETERIZED-AT @ i VEC:AT @ LISTED-AT
      else true sets k VEC:AT KEY-SET-PARAMETERIZED ! then
   loop ;

\ Copies the names `ordered` lists into the store's, exact.
: KEEP-ORDERED ( ^reading -- ) {: rd:^ :}
   rd READING-ORDERED @ {: from:^ :}
   rd READING-ARENA @ ARENA:ALLOCATOR from VEC:COUNT [type] str VEC:NEW-N
   {: to:^ :}
   from VEC:COUNT 0 ?do from i VEC:AT @ to i VEC:AT ! loop
   to rd READING-STORE @ STORE-ORDERED ! ;

: TOP-INDEX ( str -- n ) {: name:str :}
   name s" bytes" STR:= if 0 exit then
   name s" shapes" STR:= if 1 exit then
   name s" keys" STR:= if 2 exit then
   name s" sources" STR:= if 3 exit then
   name s" ordered" STR:= if 4 exit then
   name s" parameterized" STR:= if 5 exit then
   -1 ;

\ Rejects top-level member k at its key unless `shapes`, and `keys` where
\ given, come before `sources`, which names them.
: CHECK-ORDER ( JSON:reader n n -- JSON:reader ) {: seen:n k:n :}
   k 3 = seen 1 BIT? 0= and if
      s" `shapes` before `sources`"
      s" move `shapes` before `sources`: a source names its shapes"
      JSON:READ-REJECT
   then
   k 1 = k 2 = or seen 3 BIT? and if
      s" `keys` and `shapes` before `sources`"
      s" move the member before `sources`: a source names its shapes and key sets"
      JSON:READ-REJECT
   then ;

: TOP-MEMBER ( JSON:reader ^reading -- JSON:reader ) {: rd:^ :}
   rd SCRATCH$ TOP-INDEX {: k:n :}
   k 0< if
      s" `bytes`, `shapes`, `keys`, `ordered`, `parameterized` or `sources`"
      s" remove the member: a description has no other" JSON:READ-REJECT
   then
   rd READING-SEEN @ k CHECK-ORDER
   rd READING-SEEN k MARK
   k 0 = if rd READ-BYTES exit then
   k 1 = if rd READ-SHAPES exit then
   k 2 = if rd READ-KEYS exit then
   k 4 = if rd READ-ORDERED exit then
   k 5 = if rd READ-PARAMETERIZED exit then
   rd READ-SOURCES ;

\ Copies the key sets read into the store's, exact.
: KEEP-KEYS ( ^reading -- ) {: rd:^ :}
   rd READING-SETS @ {: from:^ :}
   rd READING-ARENA @ ARENA:ALLOCATOR from VEC:COUNT [type] key-set VEC:NEW-N
   {: to:^ :}
   from VEC:COUNT 0 ?do
      from i VEC:AT {: a:^ :}  to i VEC:AT {: b:^ :}
      a KEY-SET-NAME @ b KEY-SET-NAME !
      a KEY-SET-TYPE @ b KEY-SET-TYPE !
      a KEY-SET-PARAMETERIZED @ b KEY-SET-PARAMETERIZED !
   loop
   to rd READING-STORE @ STORE-KEYS ! ;

: READ-TOP ( JSON:reader ^reading -- ) {: rd:^ :}
   JSON:READ-NEXT JSON:T-OBJ <> if
      s" an object" s" write the description as a JSON object"
      JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-KEY = while rd TOP-MEMBER repeat
   rd READING-SEEN @ {: seen:n :}
   seen 0 s" a member `bytes`" NEED
   seen 1 s" a member `shapes`" NEED
   seen 3 s" a member `sources`" NEED
   JSON:READ-FINISH
   rd MARK-PARAMETERIZED rd KEEP-KEYS rd KEEP-ORDERED ;

\ Its vectors are made, exact, once their counts are known.
: NEW-STORE ( ^ARENA:arena -- ^store )
   ARENA:ALLOCATOR [type] store ALLOC:NEW ;

: NEW-RECORDS-OF ( ^reading -- ) {: rd:^ :}
   rd READING-WORK @ ARENA:ALLOCATOR {: al:^ :}
   al [type] slot-read ALLOC:NEW rd READING-SLOT !
   false rd READING-SLOT @ SLOT-READ-ENTRY !
   al [type] slot-read ALLOC:NEW rd READING-ENTRY !
   true rd READING-ENTRY @ SLOT-READ-ENTRY !
   al [type] term-read ALLOC:NEW rd READING-TERM !
   al [type] source-read ALLOC:NEW rd READING-SOURCE ! ;

: NEW-VECTORS-OF ( ^reading -- ) {: rd:^ :}
   rd READING-WORK @ ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW rd READING-TEXT !
   al 0 [type] key-set VEC:NEW rd READING-SETS !
   al 0 [type] str VEC:NEW rd READING-ORDERED !
   al 0 [type] str VEC:NEW rd READING-PARAMETERIZED !
   al 0 [type] JSON:place VEC:NEW rd READING-PARAMETERIZED-AT !
   al 0 [type] str VEC:NEW rd READING-IMPLIES !
   al 0 [type] str VEC:NEW rd READING-FOLLOWS !
   al 0 [type] JSON:place VEC:NEW rd READING-FOLLOWS-AT !
   al 0 [type] n VEC:NEW rd READING-GRAPHS !
   al 0 [type] rows-call VEC:NEW rd READING-CALLS !
   al 0 [type] str VEC:NEW rd READING-HEADS !
   al 0 [type] str VEC:NEW rd READING-SQL-TEXTS !
   al 0 [type] record-block VEC:NEW rd READING-BLOCKS !
   al 0 [type] carry-read VEC:NEW rd READING-CARRIES !
   al 0 [type] slot VEC:NEW rd READING-S !
   al 0 [type] slot VEC:NEW rd READING-P !
   al 0 [type] slot VEC:NEW rd READING-O !
   al 0 [type] slot VEC:NEW rd READING-KEPT-S !
   al 0 [type] slot VEC:NEW rd READING-KEPT-P !
   al 0 [type] slot VEC:NEW rd READING-KEPT-O ! ;

\ A reading in work of a store in arena.
: NEW-READING ( ^ARENA:arena ^ARENA:arena -- ^reading ) {: arena work :}
   work ARENA:ALLOCATOR [type] reading ALLOC:NEW {: rd:^ :}
   arena rd READING-ARENA !
   work rd READING-WORK !
   arena NEW-STORE rd READING-STORE !
   0 rd READING-SEEN !  0 rd READING-TERMS !  0 rd READING-COLUMNS !
   0 rd READING-RECORDS !
   rd NEW-VECTORS-OF
   rd READING-NAMED 8 work MAP-FOR  rd READING-CALLED 8 work MAP-FOR
   rd READING-SCANS 8 work MAP-FOR
   rd READING-HEADED 8 work MAP-FOR  rd READING-SQL-PLACES 8 work MAP-FOR
   work NEW-WRITER rd READING-WRITER !
   rd NEW-RECORDS-OF
   rd ;

: READ-CURSOR ( ^JSON:cursor str ^reading -- ) {: c:^ text:str rd:^ :}
   [: c text JSON:READ-INIT rd READ-TOP ;] [: c JSON:READ-DISPOSE ;] finally ;

: READ-WITH ( str ^ARENA:arena ^ARENA:arena -- ^store )
   {: text:str arena work :}
   arena work NEW-READING {: rd:^ :}
   [type] JSON:cursor [: text rd READ-CURSOR ;] MEM:WITH-RECORD
   rd READING-STORE @ ;

public

: READ-STORE ( str ^ARENA:arena -- ^store )
   {: text:str arena :}
   [: >r text arena r> READ-WITH ;] ARENA:WITH ;

private

\ Every key set's members, by its index in the store's, each the one empty
\ vector none until the keys text names the set.
: NEW-LISTS ( ^reading -- ^VEC:vector<^VEC:vector<member>> ^VEC:vector<member> )
   {: rd:^ :}
   rd READING-STORE @ STORE-KEYS @ VEC:COUNT {: n:n :}
   rd READING-ARENA @ ARENA:ALLOCATOR {: al:^ :}
   al n [type] ^VEC:vector<member> VEC:NEW-N {: lists:^ :}
   al 0 [type] member VEC:NEW {: none:^ :}
   n 0 ?do none lists i VEC:AT ! loop
   lists none ;

\ Puts set k's fans at its place in the reading's, made at the first with
\ a place of none for each set.
: +SET-FANS ( ^VEC:vector<nullable<fan>> ^reading n -- ) {: e:^ rd:^ k:n :}
   rd READING-SET-FANS @ MATCH nullable
      none OF
         rd READING-ARENA @ ARENA:ALLOCATOR
         rd READING-STORE @ STORE-KEYS @ VEC:COUNT
         [type] nullable<VEC:vector<nullable<fan>>> VEC:NEW-N
         dup NULLABLE:SOME rd READING-SET-FANS !
      ENDOF
      some OF ENDOF
   ;MATCH
   k VEC:AT  e NULLABLE:SOME swap ! ;

\ Reads the members of the set the current key names into its place, which
\ holds none until a key names the set, and their fans into the reading's.
: READ-LISTED ( JSON:reader ^reading ^VEC:vector<^VEC:vector<member>>
      ^VEC:vector<member> -- JSON:reader )
   {: rd:^ lists:^ none:^ :}
   rd SCRATCH$ {: name:str :}
   rd READING-STORE @ STORE-KEYS @ name SET-INDEX {: k:n :}
   k 0< if LISTED-REJECT then
   lists k VEC:AT @ none <> if JSON:READ-PLACE REPEAT-REJECT then
   JSON:READ-NEXT drop
   rd READ-VALUES {: got :} lists k VEC:AT !
   got MATCH nullable
      none OF ENDOF
      some OF rd k +SET-FANS ENDOF
   ;MATCH ;

: READ-LISTS ( JSON:reader ^reading ^VEC:vector<^VEC:vector<member>>
      ^VEC:vector<member> -- )
   {: rd:^ lists:^ none:^ :}
   JSON:READ-NEXT JSON:T-OBJ <> if
      s" an object of key sets" s" name each key set in an object"
      JSON:READ-REJECT
   then
   begin JSON:READ-NEXT JSON:T-KEY = while rd lists none READ-LISTED repeat
   JSON:READ-FINISH ;

: LISTS-CURSOR ( ^JSON:cursor str ^reading
      ^VEC:vector<^VEC:vector<member>> ^VEC:vector<member> -- )
   {: c:^ text:str rd:^ lists:^ none:^ :}
   [: c text JSON:READ-INIT rd lists none READ-LISTS ;]
   [: c JSON:READ-DISPOSE ;] finally ;

\ A reading of a keys text on the store, its members kept in arena.
: NEW-LISTING ( ^store ^ARENA:arena ^ARENA:arena -- ^reading )
   {: st:^ arena work :}
   work ARENA:ALLOCATOR {: al:^ :}
   al [type] reading ALLOC:NEW {: rd:^ :}
   st rd READING-STORE !  arena rd READING-ARENA !  work rd READING-WORK !
   al 0 [type] u8 VEC:NEW rd READING-TEXT !
   NULLABLE:NONE rd READING-SET-FANS !
   rd ;

\ Each key set's members by its index, sorted by name, then each set's fans
\ by member place, none where the text gives none: in arena, scratch in work.
: READ-MEMBERS ( str ^store ^ARENA:arena ^ARENA:arena
   -- ^VEC:vector<^VEC:vector<member>>
      nullable<VEC:vector<nullable<VEC:vector<nullable<fan>>>>> )
   {: text:str st:^ arena work :}
   st arena work NEW-LISTING {: rd:^ :}
   rd NEW-LISTS {: lists:^ none:^ :}
   [type] JSON:cursor [: text rd lists none LISTS-CURSOR ;] MEM:WITH-RECORD
   lists rd READING-SET-FANS @ ;

;package
