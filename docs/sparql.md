# SPARQL

`src/lib/sparql.f` compiles a read-only SPARQL query to one parameterized
PostgreSQL statement over the store a host describes. Habu parses the query
and builds the SQL; PostgreSQL evaluates it. The library owns no connection
and no copy of the data: the host runs the statement in its own transaction
over its own tables and views.

## Entry

A host parses the query first. PARSE gives the name of each constant the
query holds, so the host's request for the store description can list in
each key set only the members those names have. Then, in PARSE's body, the
host fetches that description and compiles the parsed query against it. A
query PARSE rejects costs the host no database round trip.

Their contract, what they append and what the host must provide, is the
header of [src/lib/sparql.f](../src/lib/sparql.f). The store description's
JSON format is the header of
[src/lib/sparql/store.f](../src/lib/sparql/store.f). The host loads
[src/lib/sparql/runtime.sql](../src/lib/sparql/runtime.sql) into schema
`sparql`; the statement calls its term functions.

### Parser without SQL

A native host can require [src/lib/sparql/parse.f](../src/lib/sparql/parse.f)
and use `SPARQL:PARSE-AST ( str [ ^read-ast -- ] -- )`. It uses the same
parser and normalization without the SQL compiler or a store description.
The quotation receives a read-only AST; node IDs and returned strings are
borrowed only until it returns. `E-AST-PARSE` rejects malformed input before
the quotation runs, and `E-AST-NODE` rejects invalid access. Consult the
public getters in the parser for node kinds and child roles. A backend
must reject patterns and modifiers it does not implement.

Node numbers are local to the active AST; strings returned by getters are
borrowed for the duration of its callback. Copy out any string the host
needs later. A nested parse owns a separate arena and does not invalidate
the outer callback's AST or its borrowed strings. An unknown but valid
node is `AST-OTHER`, not the absent child `AST-NONE`.

`AST-PLAIN-LITERAL$` reads an RDF string with no language tag (including
explicit `xsd:string`); it rejects all other kinds with `E-AST-NODE`.
`AST-DISTINCT-ON-VAR?` recognizes a single projected variable with set
semantics, including equivalent grouping on just that variable, and no
other solution modifiers or trailing VALUES.

## Queries

A query is a SELECT or an ASK. CONSTRUCT, DESCRIBE, updates, FROM and FROM
NAMED, SERVICE, BNODE() and SHA1 are rejected, each rejection naming the
rewrite.

GROUP_CONCAT takes `; ORDER BY` conditions after its SEPARATOR, as in
`GROUP_CONCAT(?label; SEPARATOR=" / "; ORDER BY DESC(?depth))`, and joins its
values in their order, DISTINCT keeping each value's first place; standard
SPARQL leaves the order undefined.
