# SPARQL

`src/lib/sparql.f` compiles a read-only SPARQL query to one parameterized
PostgreSQL statement over the store a host describes, or with COMPILE-SETS to
two: a sets statement that reads first the sets of rows the statement would
hold as materialized CTEs, and the main statement, which takes their rows as
array parameters, so PostgreSQL plans its joins on their actual row counts.
Habu parses the query and builds the SQL; PostgreSQL evaluates it. The
library owns no connection and no copy of the data: the host runs the
statements in its own transaction over its own tables and views.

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

## Queries

A query is a SELECT or an ASK. CONSTRUCT, DESCRIBE, updates, FROM and FROM
NAMED, SERVICE, BNODE() and SHA1 are rejected, each rejection naming the
rewrite.

GROUP_CONCAT takes `; ORDER BY` conditions after its SEPARATOR, as in
`GROUP_CONCAT(?label; SEPARATOR=" / "; ORDER BY DESC(?depth))`, and joins its
values in their order, DISTINCT keeping each value's first place; standard
SPARQL leaves the order undefined.
