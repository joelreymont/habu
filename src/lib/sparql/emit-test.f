\ A compile that would map more than 1 MiB, its parse and the arenas made in
\ its arena included, is rejected at the node being compiled and leaves sql
\ and the parameters as they were; its parse then compiles on a smaller store.
\ The queries below compile on test/sparql/wide-store.json,
\ on descriptions of 100 and of 400 sources of one table whose objects are
\ a column, on ones of 2 and of 400 each with `rows` and a shape of its own
\ for its subject and object, on one of 504 sources sharing one `rows` F
\ and c, each with a d of its own, their subjects and objects nullable,
\ for COUNT(STR(?o)), COUNT(UCASE(STR(?o))), COUNT(?s) of
\ `?s ?p <urn:x:1>` and COUNT(?o) of
\ `?s ?p ?s`, on ones of 400 sources whose objects are constants or `cols`
\ of seven columns, with and without a `guard` on each entry, on ones of
\ 292 sources of such `cols` with and without an `only` and a `pair` on each
\ entry, and on
\ ones whose keyed predicate's key set has 2,000 members or each name of
\ the longest IN list of short names, the latter also beside two more sets
\ that list the same, on DIGEST-ONE-STORE and TYPED-DIGEST-STORE, whose
\ columns a constant meets through their digest, on EQUAL-STORE, on
\ GRAPH-ROWS-STORE of 256 role graphs, and on wide-store.json with
\ OFFER-STORE's graph.
\ Each family below is the heaviest query shape found; each shape after
\ them fills the cap with one construct and is checked at its largest size.
\ Each family accepts at least the size stated with it; the peak of its
\ parse is checked at the largest size it parses and the largest that fits.
\ On that store with `pair` on its object columns, a constant predicate
\ and object compile to one pair match, as do a fact row's rdf:predicate
\ and rdf:object in either order.
\ On a store whose keyed sources have `scope`, a triple whose variable its
\ group's keyed IN list limits reads F where c is true with that list's key
\ match, once on the row of its subject it shares with other triples; each
\ branch of a rows union of such sources reads its F with it.
\ A VALUES or a BIND of a constant term narrows a triple's sources as
\ that constant written in the triple would, and so does a FILTER
\ conjunct `=` of the variable and a constant `=` finds equal to no other
\ term; on a column without `values` a FILTER `||`, `!=`, or `=` of a
\ literal of another datatype narrows nothing. A FILTER conjunct over one
\ variable and IRI or plain string constants kills each candidate on whose
\ constant, or each text its part's `values` lists, it is false or an error.
\ A one-row VALUES whose every cell the projection writes joins no table.
\ A UNION's branch that is a UNION, a path alternative or a GRAPH, alone in its
\ group or in nested groups, adds its branches to the chain in its place, a
\ GRAPH of a variable unless the chain is all the WHERE holds; one beside a
\ FILTER is a table of its own.
\ A union every source of which gives `rows` reads each `rows` FROM item
\ with no WHERE and no arms.
\ On a store whose `rows` sources name a `scan` S, a count no term of the
\ query narrows reads S in place of F, unpivoted, alone, per branch or
\ through a rows read; a narrowed or joined read and a probe read F.
\ A constant term meets a column whose shape holds its datatype, or for a
\ language tag rdf:langString, and no other.
\ A constant meets no column of a part whose `values` do not list it.
\ A variable over all the columns of a `cols` declared `notnull` tests none
\ of them set. A walk's node test and node CTE read a `cols`'s subject once,
\ testing one of its columns set, or none where it is `notnull`.
\ A constant a column with a `digest` d must equal is also compared through
\ d, outside a negated property set, and so is a term VALUES, BIND or a
\ filter's `=` or IN gives the column's variable, or a value a filter's `=`
\ computes from no variable it sees, read through a derived table too, and
\ through a union of sources only where each source binding the variable
\ reads it from a column with d. Two columns a variable meets are compared
\ through d too where both have d, and alone where their digests differ.
\ A column slot or `cols` entry stating `present` c is tested by c where
\ the same store without it tests the column IS NOT NULL on the slot's own
\ row, and otherwise compiles to the same text.
\ A FILTER on a BIND's copy of a guarded or a keyed value compiles to the text
\ it does on the value.
\ Where a fact source states `carries` on its subject and object, or beside
\ its object's `cols`, a type triple with a constant object on either reads
\ no type source: the fact row matches the type's keys; one with a variable
\ object reads it, and so does one in another graph than the `carries` is for,
\ in each graph of a GRAPH ?g apart, and one whose subject's own row, which the
\ type proves, the group reads, where no constant matches the fact row.
\ A subject's own row tests its c and d beside a type a source without `scope`
\ carries, whatever `implies` lists, and is untested beside a type triple of
\ its group whose reads of that F each prove c and d. A fact row of a source
\ with `scope` that carries a matched type at its subject column or a
\ `follows` column reads F where c is true, and so does a row of a source with
\ `scope` that an earlier triple of its run reads by the same subject; one
\ carrying it at another column tests d. A row whose subject slot carries
\ the type its run matches for that subject reads F where c is true; one
\ whose slot carries none tests d.
\ Inside a NOT EXISTS, two columns of different FROM items that read a
\ variable bound outside it, with no OPTIONAL, MINUS or BIND between them,
\ are equated with each other.
\ Inside an EXISTS, a variable bound outside it on every row is no variable
\ of the group: a MINUS sharing only it is dropped, and a union of groups
\ does not project it.
\ Inside an EXISTS, an OPTIONAL over two sources that shares with the group
\ only a variable bound outside it on every row is a LEFT JOIN.
\ Inside an EXISTS, a variable bound outside it on every row is bound by no
\ OPTIONAL joined branch by branch: no arm gives it NULL and no join tests
\ it IS NULL.
\ An OPTIONAL's FILTER, and each EXISTS in it, meets a variable the group
\ binds on every row with a strict `=`, and one only a nested OPTIONAL
\ binds also where it is NULL.
\ A statement sends only the parameters its text reads, numbered from $1
\ with no gap, as PostgreSQL's lexer finds them: none in a quoted text, a
\ dollar quote, a comment or an identifier of host SQL, which reaches the
\ statement as written.
\ A statement writes only the CTEs its text reads, directly or through a
\ CTE it writes, and sends no parameter only an unwritten one reads.
\ In a text of 0 to 17 bytes of $FE, $7F, $80 and $00, NEXT-PARAMETER finds a
\ PARAMETER-BYTE at each offset from each offset, and DOLLARS rewrites it alone.
\ The store read rejects host SQL naming a CTE an accepted heavy compile
\ writes.
\ SPARQL:PARSE runs its first quotation on each IRI's whole text and each
\ plain xsd:string literal's lexical form, a text at most twice, and on
\ nothing else: a PREFIX's or BASE's IRI only where a term is that IRI.
\ A query SPARQL:PARSE rejects runs neither quotation and leaves its
\ rejection text in the vector.
\ SPARQL-TERM:APPEND-LITERAL text, quotes, backslashes, escapes as text,
\ controls and 4-byte characters among it, reads back through PARSE as
\ exactly that text. SPARQL-TERM:APPEND-TYPED of those texts and xsd:string
\ reads back the same, and of a date and xsd:date as that literal.
\ SPARQL:COMPILE run twice on one parsed query appends the same statement
\ and parameters both times, with a property path, IN, or GROUP BY and COUNT.
\ SPARQL:COMPILE pushes a record of each parameter, $1 first, its pg_type
\ OID and its text, which outlives the compile.
\ A store read once compiles with each of several keys texts in turn as a
\ store read anew with that text does.
\ A compile leaves each node, extra cell and side text the parse made as it
\ was, on those queries, on one with a headed IRI and on one of more than a
\ segment of nodes whose literals' datatypes are prefixed names; it leaves the
\ query's arena at its position, and a second compile leaves its peak
\ unchanged.

require src/lib/test/assert.f
require src/lib/test/mapped.f
require src/lib/reason.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/fs.f
require src/lib/fmt.f
require src/lib/string.f
require src/lib/json/value.f
require src/lib/sparql/syntax.f
require src/lib/sparql/segs.f
require src/lib/sparql/parse.f
require src/lib/sparql/emit.f
require src/lib/sparql/store.f
require src/lib/sparql/write.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/emit-parameter.f
require src/lib/sparql/emit-expression.f
require src/lib/sparql/emit-plan.f
require src/lib/sparql/emit-filter.f
require src/lib/sparql/region.f
require src/lib/sparql/statement.f
require src/lib/pg-parameter.f

package SPARQL

1048576 constant HEAVY-MAP
: PARAMETERS ( ^VEC:vector<u8> -- ^VEC:vector<PG:parameter> )
   VEC:ALLOCATOR 0 [type] PG:parameter VEC:NEW ;

\ Whether the run threw nothing; an E-QUERY rejection is released.
: HEAVY-OK? ( n -- bool )
   {: rc:n :}
   rc 0<> if rc E-QUERY <> if rc throw then REASON:RELEASE then
   rc 0= ;

\ A store read once, outside the arenas compiles on it measure, and the
\ keys text each of them reads.
STRUCTURE scoped DERIVE addr FIELD store ^store FIELD keys str ;STRUCTURE

: SCOPED-READ ( str str ^ARENA:arena -- ^scoped )
   {: text:str keys:str arena:^ :}
   arena ARENA:ALLOCATOR [type] scoped ALLOC:NEW {: sc:^ :}
   text arena READ-STORE sc SCOPED-STORE !
   keys sc SCOPED-KEYS !  sc ;

\ Whether HIDDEN-NAME finds each CTE name the statement writes.
: CTES-HIDDEN? ( str -- bool )
   {: t:str :}
   0 begin dup t STR:LEN < while
      {: p:n :} t p PAST-SQL-TOKEN {: e:n :}
      t p BYTE-AT IDENT-START? if
         t e s"  AS (" HOLDS-HERE?  t e s"  AS MATERIALIZED (" HOLDS-HERE? or
         t e s"  AS NOT MATERIALIZED (" HOLDS-HERE? or
         t p e p - STR:SLICE HIDDEN-NAME STR:LEN 0= and if false exit then
      then e
   repeat drop true ;

global
\ Asserts CTES-HIDDEN? of the statement an accepted compile wrote; global
\ for SPARQL-EMIT-TEST's compiles too.
: EMIT-TEST-HIDDEN-CTES ( ^VEC:vector<u8> -- ) VEC:BYTES CTES-HIDDEN? TTRUE ;
private

: HEAVY-MEASURE ( str ^scoped ^VEC:vector<u8> ^ARENA:arena -- bool n )
   {: query:str sc:^ sql:^ arena:^ :}
   sql 0 VEC:RESIZE
   [: query arena PARSE-IN dup [: drop ;] TERM-NAMES
      sc SCOPED-STORE @ sc SCOPED-KEYS @ sql sql PARAMETERS COMPILE-IN ;]
   catch
   HEAVY-OK? dup if sql EMIT-TEST-HIDDEN-CTES then arena ARENA:PEAK ;

\ Whether the query was accepted, and the bytes its arena mapped at most.
\ sql holds the statement outside that arena, as COMPILE's caller does.
: HEAVY-COMPILE ( str ^scoped ^VEC:vector<u8> -- bool n )
   [: HEAVY-MEASURE ;] ARENA:WITH ;

: HEAVY-PARSE ( str ^ARENA:arena -- bool )
   {: query:str arena:^ :}
   [: query arena PARSE-IN drop ;] catch HEAVY-OK? ;

\ A query's constants are named in the order they first appear, each once.
: TEST-NAME-ORDER ( ^ARENA:arena -- )
   {: arena:^ :}
   s" names in order" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: got:^ :}
   s\" SELECT * WHERE { <urn:c> <urn:b> ?x . ?x <urn:a> \"d\" . ?x <urn:b> <urn:e> }"
   arena PARSE-IN [: got VEC:APPEND s"  " got VEC:APPEND ;] TERM-NAMES
   got VEC:BYTES s" urn:c urn:b urn:a http://www.w3.org/2001/XMLSchema#string d urn:e " T$= ;

\ The zen: predicates of the keys text's set, in its order: their bytes
\ in names, each one's end in ends.
: HEAVY-NAME ( JSON:value ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: name names:^ ends:^ :}
   name [: s" zen:" STR:STARTS-WITH? ;] JSON:WITH-STRING if
      name names JSON:APPEND-STRING
      names VEC:COUNT ends VEC:PUSH !
   then ;

: HEAVY-NAMES ( str ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: keys:str names:^ ends:^ :}
   keys JSON:PARSE s" predicates" JSON:GET
   [: drop names ends HEAVY-NAME ;] JSON:EACH-MEMBER ;

\ The predicate k, counted modulo their number.
: HEAVY-PREDICATE ( ^VEC:vector<u8> ^VEC:vector<n> n -- str )
   {: names:^ ends:^ k:n :}
   k ends VEC:COUNT mod {: j:n :}
   j 0= if 0 else ends j 1- VEC:AT @ then {: start:n :}
   names start VEC:AT  ends j VEC:AT @ start -  >str ;

: HEAVY-REPEAT ( ^VEC:vector<u8> str n -- )
   {: q:^ text:str k:n :}
   k 0 ?do text q VEC:APPEND loop ;

: HEAVY-PREFIXES ( ^VEC:vector<u8> -- ) {: q:^ :}
   s\" PREFIX zen: <zen:>\nPREFIX sized: <sized:>\n" q VEC:APPEND ;

: HEAVY-S ( ^VEC:vector<u8> -- ) {: q:^ :}
   q HEAVY-PREFIXES  s" SELECT * WHERE { ?s " q VEC:APPEND ;

: HEAVY-O ( ^VEC:vector<u8> -- ) {: q:^ :}
   s"  ?o }" q VEC:APPEND ;

\ k opening parentheses, the middle, then k closings.
: HEAVY-STAR ( ^VEC:vector<u8> n str str -- )
   {: q:^ k:n mid:str close:str :}
   q s" (" k HEAVY-REPEAT  mid q VEC:APPEND  q close k HEAVY-REPEAT ;

: HEAVY-NEG-S ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-S  q k s" !zen:of" s" )*" HEAVY-STAR  q HEAVY-O ;

: HEAVY-S-BOTH ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-PREFIXES  s" SELECT * WHERE { <urn:zen:1> " q VEC:APPEND
   q k s" zen:of" s" )*" HEAVY-STAR
   s"  <urn:zen:2> }" q VEC:APPEND ;

: HEAVY-SEQ-S ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-S  q k s" zen:of" s" /zen:has)*" HEAVY-STAR  q HEAVY-O ;

: HEAVY-ALT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-S  q s" (zen:has|" k HEAVY-REPEAT  s" zen:of" q VEC:APPEND
   k 0 ?do
      s" )" q VEC:APPEND
      s" +?*" STR:DATA i 3 mod + 1 >str q VEC:APPEND
   loop  q HEAVY-O ;

: HEAVY-SEGMENT ( ^VEC:vector<u8> n ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: q:^ k:n names:^ ends:^ :}
   s" (^" q VEC:APPEND  names ends k HEAVY-PREDICATE q VEC:APPEND
   s" |" q VEC:APPEND  names ends k 1+ HEAVY-PREDICATE q VEC:APPEND
   s" +)*/" q VEC:APPEND  names ends k 2 + HEAVY-PREDICATE q VEC:APPEND
   s" ?" q VEC:APPEND ;

: HEAVY-MIXED ( ^VEC:vector<u8> n ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: q:^ k:n names:^ ends:^ :}
   q HEAVY-S
   k 0 ?do
      i 0<> if s" /" q VEC:APPEND then
      q i names ends HEAVY-SEGMENT
   loop  q HEAVY-O ;

: HEAVY-LEVEL ( ^VEC:vector<u8> str n -- ) {: q:^ word:str k:n :}
   s"  " q VEC:APPEND  word q VEC:APPEND
   s"  { ?o" q VEC:APPEND  k FMT:INT$ q VEC:APPEND
   s"  zen:has ?o" q VEC:APPEND  k 1+ FMT:INT$ q VEC:APPEND ;

\ k groups, each inside the one before it after the word.
: HEAVY-NEST ( ^VEC:vector<u8> n str -- ) {: q:^ k:n word:str :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do q word i HEAVY-LEVEL loop
   q s"  }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ k EXISTS, each inside the one before, each filtering its new variable.
: HEAVY-FILTERED-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      q s" FILTER EXISTS" i HEAVY-LEVEL
      s"  FILTER(?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  != 1 && ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  != 2)" q VEC:APPEND
   loop
   q s"  }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ k EXISTS, each inside the one before, each but the first applied early
\ before a value its group builds.
: HEAVY-EARLY-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      q s" FILTER EXISTS" i HEAVY-LEVEL
      s"  BIND(UCASE(STR(?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s" )) AS ?u" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s" ) FILTER(?u" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s\"  != \"\")" q VEC:APPEND
   loop
   q s"  }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ k groups, each inside the one before, after FILTER EXISTS and MINUS in turn.
: HEAVY-MINUS-EXISTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      q i 2 mod 0<> if s" MINUS" else s" FILTER EXISTS" then i HEAVY-LEVEL
   loop
   q s"  }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ k EXISTS, each the first branch's FILTER of a UNION in the one before.
: HEAVY-UNION-EXISTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      s"  FILTER EXISTS { { ?o" q VEC:APPEND  n q VEC:APPEND
      s"  zen:has ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
   loop
   k 0 ?do
      k 1- i - FMT:INT$ {: n:str :}
      s"  } UNION { ?o" q VEC:APPEND  n q VEC:APPEND
      s"  zen:of ?x" q VEC:APPEND  n q VEC:APPEND  s"  } }" q VEC:APPEND
   loop
   s"  }" q VEC:APPEND ;

\ A group, opened by open, of 61 urn:b reads in a chain from ?o, the last of
\ "x", which no source holds: it has no solution.
: HEAVY-UNSOLVED ( ^VEC:vector<u8> str -- ) {: q:^ open:str :}
   open q VEC:APPEND  s"  ?o <urn:b> ?q0" q VEC:APPEND
   59 0 ?do
      s"  . ?q" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  <urn:b> ?q" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
   loop
   s\"  . ?q59 <urn:b> \"x\" }" q VEC:APPEND ;

\ What extra appends, k times, then two OPTIONALs, the second's ?m bound by
\ the first or unbound.
: HEAVY-OPTIONALS-AFTER ( ^VEC:vector<u8> n [ ^VEC:vector<u8> -- ] -- )
   {: q:^ k:n extra :}
   s" SELECT * WHERE { ?s <urn:a> ?o" q VEC:APPEND
   k 0 ?do q extra execute loop
   s"  OPTIONAL { ?s <urn:b> ?m } OPTIONAL { ?m <urn:a> ?n } }" q VEC:APPEND ;

\ A FILTER of an EXISTS of 60 urn:b reads of ?y and one of ?o whose object is
\ "x", || ?o = <urn:k>: the EXISTS splits, and its part of ?o has no solution.
: HEAVY-UNSOLVED-PARTS ( ^VEC:vector<u8> -- ) {: q:^ :}
   s"  FILTER(EXISTS {" q VEC:APPEND
   60 0 ?do
      s"  ?y <urn:b> ?q" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s"  ." q VEC:APPEND
   loop
   s\"  ?o <urn:b> \"x\" } || ?o = <urn:k>)" q VEC:APPEND ;

\ Three EXISTS, each inside the one before: the second holds what extra
\ appends, then the third, a chain of k+1 urn:a reads.
: HEAVY-CHAIN-NEST ( ^VEC:vector<u8> n [ ^VEC:vector<u8> -- ] -- )
   {: q:^ k:n extra :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:b> ?z1" q VEC:APPEND
   s"  FILTER EXISTS { ?z1 <urn:a> ?o ." q VEC:APPEND  q extra execute
   s"  FILTER EXISTS { ?o <urn:a> ?w0" q VEC:APPEND
   k 0 ?do
      s"  . ?w" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  <urn:a> ?w" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
   loop
   s"  } } } }" q VEC:APPEND ;

\ k EXISTS, each inside the one before, holding a looked-up OPTIONAL of a
\ UNION whose FILTER ORs the next with a test of the binding before.
: HEAVY-PINNED-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0" q VEC:APPEND
   k 0 ?do
      s"  FILTER (EXISTS { ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  <urn:a> ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  OPTIONAL { { ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  <urn:a> ?m" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  } UNION { ?m" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  <urn:b> ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND  s"  }" q VEC:APPEND
   loop
   k 0 ?do
      k 1- i - {: j:n :}
      j 0= if s"  } } || ?o0" else s"  } } || ?m" then q VEC:APPEND
      j 0<> if j FMT:INT$ q VEC:APPEND then
      s"  = <urn:n:1>)" q VEC:APPEND
   loop
   s"  }" q VEC:APPEND ;

\ One EXISTS of k triples, each filtering its new variable.
: HEAVY-FILTERS-IN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   s"  FILTER EXISTS {" q VEC:APPEND
   k 0 ?do
      s"  ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  zen:has ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  . FILTER(?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  != 1 && ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  != 2)" q VEC:APPEND
   loop
   s"  } }" q VEC:APPEND ;

\ k MINUS groups of nine FILTERs each, every group a clause of its own.
: HEAVY-MINUS-FILTERS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" PREFIX z: <urn:zen:> SELECT * WHERE{?s z:choice ?o " q VEC:APPEND
   k 0 ?do
      s" MINUS{?s z:choice ?o FILTER(?o!=0)FILTER(?o!=1)FILTER(?o!=2)"
      q VEC:APPEND
      s" FILTER(?o!=3)FILTER(?o!=4)FILTER(?o!=5)FILTER(?o!=6)FILTER(?o!=7)"
      q VEC:APPEND
      s" FILTER(?o!=8)}" q VEC:APPEND
   loop
   s" }" q VEC:APPEND ;

: HEAVY-X-HEAD ( ^VEC:vector<u8> -- ) {: q:^ :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   s"  OPTIONAL { ?o0 zen:of ?x }" q VEC:APPEND ;

\ k EXISTS, each inside the one before, each with an OPTIONAL ?x and a
\ FILTER on ?x.
: HEAVY-OPTIONAL-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-X-HEAD
   k 0 ?do
      q s" FILTER EXISTS" i HEAVY-LEVEL
      s"  OPTIONAL { ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  zen:of ?x } FILTER(?x!=1&&?x!=2)" q VEC:APPEND
   loop
   q s"  }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ k EXISTS, each the FILTER of an OPTIONAL in the one before.
: HEAVY-OPTIONAL-EXISTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      q s" FILTER EXISTS" i 2 * HEAVY-LEVEL
      q s" OPTIONAL" i 2 * 1+ HEAVY-LEVEL
   loop
   q s"  }" k 2 * HEAVY-REPEAT  s"  }" q VEC:APPEND ;

: HEAVY-TEN-FILTERS ( ^VEC:vector<u8> n -- ) {: q:^ v:n :}
   10 0 ?do
      s"  FILTER(?o" q VEC:APPEND  v FMT:INT$ q VEC:APPEND
      s" !=" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" )" q VEC:APPEND
   loop ;

\ k EXISTS, each after the ten FILTERs of an OPTIONAL in the one before.
: HEAVY-OPTIONAL-FILTERS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      q s" FILTER EXISTS" i 2 * HEAVY-LEVEL
      q s" OPTIONAL" i 2 * 1+ HEAVY-LEVEL
      q i 2 * 2 + HEAVY-TEN-FILTERS
   loop
   q s"  }" k 2 * HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ An OPTIONAL of k triples, each in a group inside the one before, around j
\ runs of five FILTERs.
: HEAVY-JOINS-FILTERS ( ^VEC:vector<u8> n n -- ) {: q:^ k:n j:n :}
   s" PREFIX z:<urn:zen:>PREFIX y:<zen:>" q VEC:APPEND
   s" SELECT * WHERE{?s z:base ?b OPTIONAL" q VEC:APPEND
   q s" {?s y:of ?o." k HEAVY-REPEAT  s" {" q VEC:APPEND
   q s" FILTER(?s!=5)FILTER(?s=5)FILTER(?b=5)FILTER(?b)FILTER(?o=5)" j
   HEAVY-REPEAT
   q s" }" k 2 + HEAVY-REPEAT ;

\ k EXISTS, each a lone group: triple, OPTIONAL of ten FILTERs, next.
: HEAVY-SOLE-EXISTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   k 0 ?do
      q s" FILTER EXISTS {" i 2 * HEAVY-LEVEL
      q s" OPTIONAL" i 2 * 1+ HEAVY-LEVEL
      q i 2 * 2 + HEAVY-TEN-FILTERS  s"  }" q VEC:APPEND
   loop
   q s"  } }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ One EXISTS whose OPTIONAL binds ?x as the outer one does, then k tests
\ of ?x.
: HEAVY-OPTIONAL-TESTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-X-HEAD
   s"  FILTER EXISTS { ?o0 zen:has ?y OPTIONAL { ?y zen:of ?x } FILTER("
   q VEC:APPEND
   k 0 ?do
      i 0<> if s" &&" q VEC:APPEND then
      s" ?x!=" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
   loop  s" ) } }" q VEC:APPEND ;

: HEAVY-V ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" ?v" q VEC:APPEND  k 1+ FMT:INT$ q VEC:APPEND ;

: HEAVY-V-SUM ( ^VEC:vector<u8> n -- ) {: q:^ m:n :}
   m 0 ?do
      i 0<> if s" +" q VEC:APPEND then
      q i HEAVY-V
   loop ;

: HEAVY-BOTH-OPTIONALS ( ^VEC:vector<u8> n -- ) {: q:^ m:n :}
   m 0 ?do
      s" OPTIONAL { ?s zen:has " q VEC:APPEND  q i HEAVY-V
      s"  . } " q VEC:APPEND
   loop ;

\ ?a and m OPTIONAL variables, bound outside one EXISTS and again inside.
: HEAVY-BOTH ( ^VEC:vector<u8> n -- ) {: q:^ m:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?a . " q VEC:APPEND
   q m HEAVY-BOTH-OPTIONALS
   s" FILTER EXISTS { ?s zen:has ?a . " q VEC:APPEND
   q m HEAVY-BOTH-OPTIONALS ;

\ k FILTERs in that EXISTS, each one test of one of 40 variables.
: HEAVY-BOTH-TESTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q 40 HEAVY-BOTH
   k 0 ?do
      s" FILTER(" q VEC:APPEND  q i 40 mod HEAVY-V
      s" !=1) " q VEC:APPEND
   loop  s" } }" q VEC:APPEND ;

\ k FILTERs in that EXISTS, each reading all m variables.
: HEAVY-BOTH-FILTERS ( ^VEC:vector<u8> n n -- ) {: q:^ k:n m:n :}
   q m HEAVY-BOTH
   k 0 ?do
      s" FILTER(" q VEC:APPEND  q m HEAVY-V-SUM
      s" >" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" ) " q VEC:APPEND
   loop  s" } }" q VEC:APPEND ;

\ k BINDs in that EXISTS, each reading all m variables.
: HEAVY-BOTH-BINDS ( ^VEC:vector<u8> n n -- ) {: q:^ k:n m:n :}
   q m HEAVY-BOTH
   k 0 ?do
      s" BIND(" q VEC:APPEND  q m HEAVY-V-SUM
      s"  AS ?b" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" ) " q VEC:APPEND
   loop  s" } }" q VEC:APPEND ;

\ ?s zen:of ?x and a VALUES row of 250 variables.
: HEAVY-VALUES-ROW ( ^VEC:vector<u8> -- ) {: q:^ :}
   q HEAVY-PREFIXES  s" SELECT * WHERE { ?s zen:of ?x VALUES (" q VEC:APPEND
   250 0 ?do s"  ?a" q VEC:APPEND  i FMT:INT$ q VEC:APPEND loop
   s" ) { (" q VEC:APPEND  q s"  1" 250 HEAVY-REPEAT  s" ) }" q VEC:APPEND ;

\ That row, then k OPTIONALs of a FILTER alone.
: HEAVY-VALUES-OPTIONALS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-VALUES-ROW
   q s"  OPTIONAL { FILTER(RAND() < 0.5) }" k HEAVY-REPEAT
   s"  }" q VEC:APPEND ;

\ That row, then k MINUS groups, each of a variable of its own.
: HEAVY-VALUES-MINUS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-VALUES-ROW
   k 0 ?do
      s"  MINUS { ?s zen:of " q VEC:APPEND  q i HEAVY-V  s"  }" q VEC:APPEND
   loop  s"  }" q VEC:APPEND ;

\ ?s zen:of ?x, then k OPTIONALs, each of a variable of its own and a
\ FILTER of it.
: HEAVY-OWN-OPTIONALS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-PREFIXES  s" SELECT * WHERE { ?s zen:of ?x" q VEC:APPEND
   k 0 ?do
      s"  OPTIONAL { ?s zen:has " q VEC:APPEND  q i HEAVY-V
      s"  FILTER(" q VEC:APPEND  q i HEAVY-V  s"  != 3) }" q VEC:APPEND
   loop  s"  }" q VEC:APPEND ;

\ ?s zen:of ?x, then k OPTIONALs of one variable and a FILTER of it.
: HEAVY-SHARED-OPTIONALS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-PREFIXES  s" SELECT * WHERE { ?s zen:of ?x" q VEC:APPEND
   q s"  OPTIONAL { ?s zen:has ?v FILTER(?v != 3) }" k HEAVY-REPEAT
   s"  }" q VEC:APPEND ;

: HEAVY-TRIPLES ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   k 0 ?do
      i 0<> if s" ." q VEC:APPEND then
      s" ?s?p?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
   loop ;

: HEAVY-JOIN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND  q k HEAVY-TRIPLES
   s" }" q VEC:APPEND ;

: HEAVY-DRIVEN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{?s<urn:zen:state>?x." q VEC:APPEND
   q k HEAVY-TRIPLES  s" }" q VEC:APPEND ;

\ A blank node labelled with k+1 b's, of every source.
: HEAVY-BLANK ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{_:b" q VEC:APPEND
   k 0 ?do s" b" q VEC:APPEND loop
   s"  ?p ?o}" q VEC:APPEND ;

: HEAVY-CHAIN ( ^VEC:vector<u8> n str -- ) {: q:^ k:n head:str :}
   head q VEC:APPEND
   k 0 ?do
      i 0<> if s" UNION" q VEC:APPEND then
      s" {?s?p?o}" q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

: HEAVY-UNION ( ^VEC:vector<u8> n -- ) s" SELECT * WHERE{" HEAVY-CHAIN ;

: HEAVY-COLUMN ( ^VEC:vector<u8> n -- ) drop {: d:^ :}
   s\" {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}" d VEC:APPEND ;

\ A `cols` of seven columns, o1 to o7, each entry's members after `col`
\ and `shape` in more.
: HEAVY-COLS-WITH ( ^VEC:vector<u8> str -- ) {: d:^ more:str :}
   s\" {\"cols\": [" d VEC:APPEND
   7 0 ?do
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"col\": \"o" d VEC:APPEND  i 1+ FMT:INT$ d VEC:APPEND
      s\" \", \"shape\": \"id\"" d VEC:APPEND  more d VEC:APPEND
      s\" , \"indexed\": true}" d VEC:APPEND
   loop  s" ]}" d VEC:APPEND ;

: HEAVY-COLS ( ^VEC:vector<u8> n -- ) drop s" " HEAVY-COLS-WITH ;

\ HEAVY-COLS, each entry with an `only` and a `pair` on column k.
: HEAVY-KEYED-COLS ( ^VEC:vector<u8> n -- ) drop
   s\" , \"only\": {\"col\": \"k\", \"set\": \"ks\"}, \"pair\": {\"col\": \"k\", \"call\": \"f\"}"
   HEAVY-COLS-WITH ;

\ HEAVY-COLS, each entry under guard g.
: HEAVY-GUARDED-COLS ( ^VEC:vector<u8> n -- ) drop
   s\" , \"guard\": \"g\"" HEAVY-COLS-WITH ;

: HEAVY-CONSTANT ( ^VEC:vector<u8> n -- ) {: d:^ k:n :}
   s\" {\"term\": {\"type\": \"uri\", \"value\": \"urn:c:" d VEC:APPEND
   k FMT:INT$ d VEC:APPEND  s\" \"}}" d VEC:APPEND ;

\ n sources of one table after the members in head: urn:seed, then
\ urn:p:1 up to urn:p:<n-1>, each object, and the members after it, made
\ by object.
: HEAVY-SOURCES-AFTER
      ( ^VEC:vector<u8> n [ ^VEC:vector<u8> n -- ] str -- str )
   {: d:^ k:n object head:str :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND
   s\" \"out\": \"t.term\", \"holds\": \"uri\"}}, " d VEC:APPEND
   head d VEC:APPEND  s\" \"sources\": [" d VEC:APPEND
   k 0 ?do
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": "
      d VEC:APPEND
      s\" \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": "
      d VEC:APPEND
      s\" \"uri\", \"value\": \"urn:" d VEC:APPEND
      i 0= if s" seed" d VEC:APPEND
      else s" p:" d VEC:APPEND  i FMT:INT$ d VEC:APPEND then
      s\" \"}}, \"o\": " d VEC:APPEND  d i object execute
      s" }" d VEC:APPEND
   loop  s" ]}" d VEC:APPEND  d VEC:BYTES ;

: HEAVY-SOURCES ( ^VEC:vector<u8> n [ ^VEC:vector<u8> n -- ] -- str )
   s" " HEAVY-SOURCES-AFTER ;

\ n sources, the i-th of predicate urn:p:<i>, `rows` t.rows_<i> where ok,
\ a unique subject column and an object column of its own shape s<i> over
\ t.id_<i>, t.term_<i>: a walk's step meets an object only with a subject
\ of its shape.
: HEAVY-OWN-ROWS ( ^VEC:vector<u8> n -- str )
   {: d:^ k:n :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND  s\" \"out\": \"t.term\", \"holds\": \"uri\"}" d VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      s\" , \"s" d VEC:APPEND  n d VEC:APPEND
      s\" \": {\"in\": \"t.id_" d VEC:APPEND  n d VEC:APPEND
      s\" \", \"out\": \"t.term_" d VEC:APPEND  n d VEC:APPEND
      s\" \", \"holds\": \"uri\"}" d VEC:APPEND
   loop  s\" }, \"sources\": [" d VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"rows\": {\"from\": \"t.rows_" d VEC:APPEND  n d VEC:APPEND
      s\" \", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"s\", "
      d VEC:APPEND  s\" \"shape\": \"s" d VEC:APPEND  n d VEC:APPEND
      s\" \", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", "
      d VEC:APPEND  s\" \"value\": \"urn:p:" d VEC:APPEND  n d VEC:APPEND
      s\" \"}}, \"o\": {\"col\": \"o\", \"shape\": \"s" d VEC:APPEND
      n d VEC:APPEND  s\" \", \"indexed\": true}}" d VEC:APPEND
   loop  s" ]}" d VEC:APPEND  d VEC:BYTES ;

\ n sources, the i-th of predicate urn:p:<i> and `rows` t.r, c c1 and d
\ d<i>, its subject and its object column object_value_<i> nullable.
: HEAVY-SHARED-ROWS ( ^VEC:vector<u8> n -- str )
   {: d:^ k:n :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND
   s\" \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": ["
   d VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\", \"scope\": \"d"
      d VEC:APPEND  n d VEC:APPEND  s\" \"}, " d VEC:APPEND
      s\" \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, "
      d VEC:APPEND
      s\" \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:"
      d VEC:APPEND  n d VEC:APPEND
      s\" \"}}, \"o\": {\"col\": \"object_value_" d VEC:APPEND
      n d VEC:APPEND  s\" \", \"shape\": \"id\", \"indexed\": true}}" d VEC:APPEND
   loop  s" ]}" d VEC:APPEND  d VEC:BYTES ;

: HEAVY-COUNT-STR ( ^VEC:vector<u8> n -- ) drop {: q:^ :}
   s" SELECT (COUNT(STR(?o)) AS ?n) WHERE { ?s ?p ?o }" q VEC:APPEND ;

: HEAVY-COUNT-UCASE ( ^VEC:vector<u8> n -- ) drop {: q:^ :}
   s" SELECT (COUNT(UCASE(STR(?o))) AS ?n) WHERE { ?s ?p ?o }" q VEC:APPEND ;

: HEAVY-COUNT-OBJECT ( ^VEC:vector<u8> n -- ) drop {: q:^ :}
   s" SELECT (COUNT(?s) AS ?n) WHERE { ?s ?p <urn:x:1> }" q VEC:APPEND ;

: HEAVY-COUNT-SELF ( ^VEC:vector<u8> n -- ) drop {: q:^ :}
   s" SELECT (COUNT(?o) AS ?n) WHERE { ?s ?p ?s }" q VEC:APPEND ;

\ n sources of one table, the i-th in graph urn:g<i> of predicate
\ urn:p:<i>, its object an id column oa or a text column oc.
: HEAVY-GRAPH-SOURCES ( ^VEC:vector<u8> n -- str )
   {: d:^ k:n :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND  s\" \"out\": \"t.term\", \"holds\": \"uri\"}, " d VEC:APPEND
   s\" \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": "
   d VEC:APPEND
   s\" [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": ["
   d VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"from\": \"t.facts\", \"graph\": {\"type\": \"uri\", "
      d VEC:APPEND  s\" \"value\": \"urn:g" d VEC:APPEND  n d VEC:APPEND
      s\" \"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, " d VEC:APPEND
      s\" \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:"
      d VEC:APPEND  n d VEC:APPEND
      s\" \"}}, \"o\": {\"cols\": [{\"col\": \"oa\", \"shape\": \"id\", \"indexed\": true}, "
      d VEC:APPEND
      s\" {\"col\": \"oc\", \"shape\": \"str\", \"indexed\": true}]}}" d VEC:APPEND
   loop  s" ]}" d VEC:APPEND  d VEC:BYTES ;

\ k triples <subject> ?p<i> ?o<i>.
: HEAVY-SUBJECT-OF ( ^VEC:vector<u8> n str -- )
   {: q:^ k:n subject:str :}
   s" SELECT * WHERE{" q VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      i 0<> if s"  . " q VEC:APPEND then
      subject q VEC:APPEND  s"  ?p" q VEC:APPEND  n q VEC:APPEND
      s"  ?o" q VEC:APPEND  n q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ k triples ?s ?p<i> ?o<i> on one subject.
: HEAVY-ONE-SUBJECT ( ^VEC:vector<u8> n -- ) s" ?s" HEAVY-SUBJECT-OF ;

\ k triples <urn:x> ?p<i> ?o<i>.
: HEAVY-CONST-SUBJECT ( ^VEC:vector<u8> n -- )
   s" <urn:x>" HEAVY-SUBJECT-OF ;

\ <urn:x> ?p ?o and k FILTERs STR(?o)!="<i>".
: HEAVY-SUBJECT-FILTERS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{<urn:x> ?p ?o" q VEC:APPEND
   k 0 ?do
      s\"  FILTER(STR(?o)!=\"" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s\" \")" q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ BIND(<urn:x> AS ?s), then k walks ?s <urn:p:i>* ?oi, the group open.
: HEAVY-WALK-LIST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{BIND(<urn:x> AS ?s)" q VEC:APPEND
   k 0 ?do
      i 1+ FMT:INT$ {: n:str :}
      s"  ?s <urn:p:" q VEC:APPEND  n q VEC:APPEND
      s" >* ?o" q VEC:APPEND  n q VEC:APPEND  s"  ." q VEC:APPEND
   loop ;

: HEAVY-WALKS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k HEAVY-WALK-LIST  s"  }" q VEC:APPEND ;

\ k triples ?s ?p ?o<i>, patterns every source matches.
: HEAVY-UNSTATED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND
   k 0 ?do
      s" ?s ?p ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" ." q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ k triples ?s <urn:p:<i+1>> ?o<i>.
: HEAVY-STATED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND
   k 0 ?do
      i 0<> if s"  . " q VEC:APPEND then
      s" ?s <urn:p:" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s" > ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ k triples <urn:c> !<urn:q>+ ?y<i>, each a negated path from one subject.
: HEAVY-NEGATED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND
   k 0 ?do
      i 0<> if s"  . " q VEC:APPEND then
      s" <urn:c> !<urn:q>+ ?y" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ The path from head, then ?v5 NOT IN k IRIs.
: HEAVY-NOT-IN ( ^VEC:vector<u8> n str -- ) {: q:^ k:n head:str :}
   s" SELECT * WHERE{" q VEC:APPEND  head q VEC:APPEND
   s"  FILTER(?v5 NOT IN (" q VEC:APPEND
   k 0 ?do
      i 0<> if s" ," q VEC:APPEND then
      s" <urn:x" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" >" q VEC:APPEND
   loop  s" ))}" q VEC:APPEND ;

\ A zero-length path from an unbound ?v0 seeds from every node.
: HEAVY-NODES ( ^VEC:vector<u8> n -- )
   s" ?v0 (!<urn:p:251>+)? ?v5" HEAVY-NOT-IN ;

\ A zero-length path from a BIND's ?v0 tests that it is a node.
: HEAVY-NODE-TEST ( ^VEC:vector<u8> n -- )
   s" BIND(<urn:x> AS ?v0) ?v0 (!<urn:p:251>)* ?v5" HEAVY-NOT-IN ;

\ A walk in each named graph seeded by an IRI k characters long.
: HEAVY-GRAPH-WALK ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { GRAPH ?g { ?x !<urn:z>+ <urn:c" q VEC:APPEND
   k 5 - 0 ?do s" x" q VEC:APPEND loop  s" > } }" q VEC:APPEND ;

\ Key set c<suffix>, declared in d, listed in v with k members, member i
\ the IRI iri appends, with keys {<i>}.
: HEAVY-SET
   ( ^VEC:vector<u8> ^VEC:vector<u8> n [ ^VEC:vector<u8> n -- ] str -- )
   {: d:^ v:^ k:n iri suffix:str :}
   s\" \"c" d VEC:APPEND  suffix d VEC:APPEND
   s\" \": \"bigint[]\"" d VEC:APPEND
   s\" \"c" v VEC:APPEND  suffix v VEC:APPEND  s\" \": {" v VEC:APPEND
   k 0 ?do
      i 0<> if s" , " v VEC:APPEND then
      s\" \"" v VEC:APPEND  v i iri execute
      s\" \": \"{" v VEC:APPEND  i FMT:INT$ v VEC:APPEND
      s\" }\"" v VEC:APPEND
   loop  s" }" v VEC:APPEND ;

\ One source whose predicate is keyed in set c, beside sets-1 more sets
\ c2, c3, ... that key no slot, each a HEAVY-SET of k members: the
\ description in d and the keys text in v.
: HEAVY-KEY-SET
   ( ^VEC:vector<u8> ^VEC:vector<u8> n n [ ^VEC:vector<u8> n -- ] -- str str )
   {: d:^ v:^ k:n sets:n iri :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND
   s\" \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {" d VEC:APPEND
   s" {" v VEC:APPEND
   d v k iri s" " HEAVY-SET
   sets 1 ?do
      s" , " d VEC:APPEND  s" , " v VEC:APPEND
      d v k iri i 1+ FMT:INT$ HEAVY-SET
   loop  s" }" v VEC:APPEND
   s\" }, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, "
   d VEC:APPEND
   s\" \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"p\", "
   d VEC:APPEND
   s\" \"shape\": \"id\", \"key\": {\"col\": \"k\", \"set\": \"c\"}}, "
   d VEC:APPEND
   s\" \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" d VEC:APPEND
   d VEC:BYTES v VEC:BYTES ;

\ The predicate one of urn:c:0 up to urn:c:<k>, matched through its keys.
: HEAVY-KEYED-IN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{?s ?p ?o FILTER(?p IN(<urn:c:0>" q VEC:APPEND
   k 0 ?do
      s" ,<urn:c:" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND  s" >" q VEC:APPEND
   loop  s" ))}" q VEC:APPEND ;

: HEAVY-URN-C ( ^VEC:vector<u8> n -- ) {: d:^ k:n :}
   s" urn:c:" d VEC:APPEND  k FMT:INT$ d VEC:APPEND ;

: HEAVY-FIRSTS ( -- str )
   s" abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_:" ;
: HEAVY-LASTS ( -- str )
   s" abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-:" ;

: HEAVY-CHAR ( ^VEC:vector<u8> str n -- ) {: q:^ chars:str k:n :}
   chars STR:DATA k + 1 >str q VEC:APPEND ;

\ Local name k, the shortest first: empty, a byte of HEAVY-FIRSTS, then
\ name k/65 and byte k mod 65 of HEAVY-LASTS.
: HEAVY-SHORT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   k 0= if exit then
   k 65 < if q HEAVY-FIRSTS k 1- HEAVY-CHAR exit then
   q k 65 / RECURSE  q HEAVY-LASTS k 65 mod HEAVY-CHAR ;

: HEAVY-U-NAME ( ^VEC:vector<u8> n -- ) {: d:^ k:n :}
   s" u:" d VEC:APPEND  d k HEAVY-SHORT ;

\ The predicate one of the first k local names of prefix u:.
: HEAVY-SHORT-IN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" PREFIX :<u:>SELECT*{?s ?p ?o FILTER(?p IN(" q VEC:APPEND
   k 0 ?do
      i 0<> if s" ," q VEC:APPEND then
      s" :" q VEC:APPEND  q i HEAVY-SHORT
   loop  s" ))}" q VEC:APPEND ;

\ A seed's subject in k triples of any predicate, each with an OPTIONAL.
: HEAVY-SEEDED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{?s<urn:seed>?x." q VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      s" ?s?p" q VEC:APPEND  n q VEC:APPEND
      s" ?o" q VEC:APPEND  n q VEC:APPEND
      s"  OPTIONAL{?s<urn:p:1>?u" q VEC:APPEND  n q VEC:APPEND
      s" }" q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ A seed's subject with k OPTIONALs, each of any predicate.
: HEAVY-OPTIONALS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{?s<urn:seed>?x" q VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      s"  OPTIONAL{?s?p" q VEC:APPEND  n q VEC:APPEND
      s" ?o" q VEC:APPEND  n q VEC:APPEND  s" }" q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

\ An OPTIONAL binding ?m, then an OPTIONAL union of k branches, each
\ binding its own ?aI and meeting ?m.
: HEAVY-OPTIONAL-UNION ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s <urn:p:1> ?o OPTIONAL { ?s <urn:p:398> ?m }"
   q VEC:APPEND  s"  OPTIONAL { " q VEC:APPEND
   k 0 ?do
      i 0<> if s"  UNION " q VEC:APPEND then
      s" { ?s <urn:p:" q VEC:APPEND  i 2 + FMT:INT$ q VEC:APPEND
      s" > ?a" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  . ?m <urn:p:399> ?z }" q VEC:APPEND
   loop  s"  } }" q VEC:APPEND ;

: HEAVY-GROUP ( ^VEC:vector<u8> n -- ) {: q:^ g:n :}
   g FMT:INT$ {: n:str :}
   s" {?s" q VEC:APPEND  n q VEC:APPEND
   s"  ?p" q VEC:APPEND  n q VEC:APPEND
   s"  ?o" q VEC:APPEND  n q VEC:APPEND  s" }" q VEC:APPEND ;

\ A count over a UNION chain of k groups.
: HEAVY-COUNT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT (COUNT(*) AS ?n) WHERE{" q VEC:APPEND
   k 0 ?do
      i 0<> if s" UNION" q VEC:APPEND then
      q i HEAVY-GROUP
   loop  s" }" q VEC:APPEND ;

\ k unions, each the last branch of the one around it, around a group that
\ binds 100 variables.
: HEAVY-LAST-BRANCH ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" PREFIX y:<zen:>SELECT * WHERE{" q VEC:APPEND
   q s" {?a y:of ?b}UNION{" k HEAVY-REPEAT  s" ?s y:of ?o " q VEC:APPEND
   100 0 ?do
      s" BIND(1 AS ?v" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop  q s" }" k HEAVY-REPEAT  s" }" q VEC:APPEND ;

\ A VALUES of 250 variables, then k UNIONs of two branches, each branch
\ binding a variable of its own.
: HEAVY-VALUES-UNIONS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?x <urn:p:0> ?s VALUES (" q VEC:APPEND
   250 0 ?do s"  ?a" q VEC:APPEND  i FMT:INT$ q VEC:APPEND loop
   s"  ) { (" q VEC:APPEND  q s"  1" 250 HEAVY-REPEAT  s"  ) }" q VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      s"  { ?x <urn:p:0> ?u" q VEC:APPEND  n q VEC:APPEND
      s"  } UNION { ?x <urn:p:0> ?w" q VEC:APPEND  n q VEC:APPEND
      s"  }" q VEC:APPEND
   loop  s"  }" q VEC:APPEND ;

\ k groups `FILTER(?A!=5){}UNION{`, each in the last branch of the one
\ around it, around a VALUES of 200 variables.
: HEAVY-AROUND-VALUES ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND
   q s" FILTER(?A!=5){}UNION{" k HEAVY-REPEAT  s" VALUES(" q VEC:APPEND
   200 0 ?do s" ?v" q VEC:APPEND  i FMT:INT$ q VEC:APPEND loop
   s" ){(" q VEC:APPEND  q s" 1 " 200 HEAVY-REPEAT  s" )}" q VEC:APPEND
   q s" }" k HEAVY-REPEAT  s" }" q VEC:APPEND ;

\ The query head, then a VALUES of v variables beside a UNION of k empty
\ branches.
: HEAVY-BRANCHES-AFTER ( ^VEC:vector<u8> n str n -- )
   {: q:^ k:n head:str v:n :}
   head q VEC:APPEND  s" VALUES(" q VEC:APPEND
   v 0 ?do s" ?v" q VEC:APPEND  i FMT:INT$ q VEC:APPEND loop
   s" ){(" q VEC:APPEND  q s" 1 " v HEAVY-REPEAT  s" )}" q VEC:APPEND
   k 0 ?do i 0<> if s" UNION" q VEC:APPEND then s" {}" q VEC:APPEND loop
   s" }" q VEC:APPEND ;

\ A VALUES of 480 variables beside a UNION of k empty branches.
: HEAVY-EMPTY-BRANCHES ( ^VEC:vector<u8> n -- )
   s" SELECT * WHERE{" 480 HEAVY-BRANCHES-AFTER ;

\ Name i of ?aaa, ?aab, ... ?a9z, ?baa: three letters or digits.
: HEAVY-VAR ( ^VEC:vector<u8> n -- ) {: q:^ i:n :}
   s" abcdefghijklmnopqrstuvwxyz0123456789" {: abc:str :}
   s" ?" q VEC:APPEND
   i 936 /  i 26 / 36 mod  i 26 mod
   rot abc STR:DATA + c@ >U8 q VEC:PUSH c!
   swap abc STR:DATA + c@ >U8 q VEC:PUSH c!
   abc STR:DATA + c@ >U8 q VEC:PUSH c! ;

\ A UNION whose second branch nests 100 GRAPHs, each beside a triple, then a
\ BIND of k distinct variables.
: HEAVY-GRAPH-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?s WHERE { ?s <urn:p> ?o { ?s <urn:p> ?o } UNION { " q VEC:APPEND
   q s" ?s <urn:p> ?o GRAPH <urn:g> {" 100 HEAVY-REPEAT
   s"  ?s <urn:p> ?o " q VEC:APPEND  q s" }" 100 HEAVY-REPEAT
   s"  } BIND (" q VEC:APPEND
   k 0 ?do q i HEAVY-VAR  s" +" q VEC:APPEND loop
   s" 1 AS ?z) }" q VEC:APPEND ;

\ HEAVY-BRANCHES-AFTER of 460 variables, after an OPTIONAL that binds ?shown
\ maybe and a gated OPTIONAL that meets it.
: HEAVY-GATED-BRANCHES ( ^VEC:vector<u8> n -- )
   s" SELECT * WHERE{?x <urn:p> ?m OPTIONAL{?x <urn:q> ?shown}OPTIONAL{?shown <urn:q> ?z}"
   460 HEAVY-BRANCHES-AFTER ;

\ A VALUES of 1,000 IRIs, then k UNIONs of two branches that each bind its
\ variable.
: HEAVY-LISTED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-PREFIXES  s" SELECT * WHERE { VALUES ?s {" q VEC:APPEND
   1000 0 ?do
      s" <a:" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" >" q VEC:APPEND
   loop  s" }" q VEC:APPEND
   k 0 ?do
      i FMT:INT$ {: n:str :}
      s"  {?s zen:has ?o" q VEC:APPEND  n q VEC:APPEND
      s" } UNION {?s zen:has ?o" q VEC:APPEND  n q VEC:APPEND
      s"  MINUS {?s zen:of ?o" q VEC:APPEND  n q VEC:APPEND
      s" }}" q VEC:APPEND
   loop  s"  }" q VEC:APPEND ;

\ A count over k unions, each the first branch of the one around it.
: HEAVY-NESTED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT (COUNT(*) AS ?n) WHERE{" q VEC:APPEND
   q s" {" k HEAVY-REPEAT  s" {?s?p?o}" q VEC:APPEND
   q s" UNION{?s?p?o}}" k HEAVY-REPEAT  s" }" q VEC:APPEND ;

: HEAVY-CONST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND
   k 0 ?do
      s" ?s ?p " q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s" ." q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

: HEAVY-LIST ( ^VEC:vector<u8> n str [ ^VEC:vector<u8> n -- ] -- )
   {: q:^ k:n sep:str item :}
   k 0 ?do
      i 0<> if sep q VEC:APPEND then
      q i item execute
   loop ;

: HEAVY-SUM ( ^VEC:vector<u8> n str -- ) {: q:^ k:n term:str :}
   k 0 ?do
      i 0<> if s" +" q VEC:APPEND then
      term q VEC:APPEND
   loop ;

: HEAVY-INT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   k FMT:INT$ q VEC:APPEND ;

\ FILTER(1&&2&&...&&k): no conjunct repeats another, so none is dropped
\ as a repeat.
: HEAVY-AND-CHAIN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s"  FILTER(" q VEC:APPEND
   q k s" &&" [: 1+ HEAVY-INT ;] HEAVY-LIST  s" )" q VEC:APPEND ;

: HEAVY-WALKS-CHAIN ( ^VEC:vector<u8> n n -- ) {: q:^ k:n j:n :}
   q k HEAVY-WALK-LIST
   j 0<> if q j HEAVY-AND-CHAIN then  s"  }" q VEC:APPEND ;

\ k as a bijective base-52 numeral: a, ..., z, A, ..., Z, aa, ab, ...
: HEAVY-LOCAL ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   k 52 >= if q k 52 / 1- RECURSE then
   s" abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
   STR:DATA k 52 mod + 1 >str q VEC:APPEND ;

: HEAVY-PREFIXED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" p:" q VEC:APPEND  q k HEAVY-LOCAL ;

: HEAVY-RELATIVE ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" <" q VEC:APPEND  q k HEAVY-LOCAL  s" >" q VEC:APPEND ;

\ ?s, ?p or ?o, cycling with k.
: HEAVY-SPO-VAR ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" ?s?p?o" STR:DATA k 3 mod 2 * + 2 >str q VEC:APPEND ;

: HEAVY-IRI ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" <urn:c:" q VEC:APPEND  k FMT:INT$ q VEC:APPEND  s" >" q VEC:APPEND ;

: HEAVY-IS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" ?t=" q VEC:APPEND  q k HEAVY-IRI ;

: HEAVY-IN-IRIS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s"  FILTER(?t IN(" q VEC:APPEND  q k s" ," [: HEAVY-IRI ;] HEAVY-LIST
   s" ))" q VEC:APPEND ;

: HEAVY-SEED-T ( ^VEC:vector<u8> -- ) {: q:^ :}
   s" SELECT * WHERE{?s<urn:seed>?t" q VEC:APPEND ;

: HEAVY-VALUES-IRI ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-SEED-T  s"  VALUES ?t{" q VEC:APPEND
   q k s"  " [: HEAVY-IRI ;] HEAVY-LIST  s" }}" q VEC:APPEND ;

: HEAVY-IN-IRI ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-SEED-T  q k HEAVY-IN-IRIS  s" }" q VEC:APPEND ;

: HEAVY-BRANCH ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" {?s<urn:p:" q VEC:APPEND  k 1+ FMT:INT$ q VEC:APPEND
   s" >?t}" q VEC:APPEND ;

: HEAVY-EXISTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s"  FILTER EXISTS{?s<urn:p:" q VEC:APPEND  k 1+ FMT:INT$ q VEC:APPEND
   s" >?u}" q VEC:APPEND ;

: HEAVY-BRANCHES ( ^VEC:vector<u8> -- ) {: q:^ :}
   s" SELECT * WHERE{" q VEC:APPEND
   q 250 s" UNION" [: HEAVY-BRANCH ;] HEAVY-LIST ;

: HEAVY-UNION-IN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-BRANCHES  q k HEAVY-IN-IRIS  s" }" q VEC:APPEND ;

: HEAVY-EXISTS-IN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-SEED-T  q 250 s" " [: HEAVY-EXISTS ;] HEAVY-LIST
   q k HEAVY-IN-IRIS  s" }" q VEC:APPEND ;

\ The seed's ?t and k EXISTS, each of one source, urn:p:1 to urn:p:399.
: HEAVY-EXISTS-PLAIN ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-SEED-T  q k s" " [: 399 mod HEAVY-EXISTS ;] HEAVY-LIST
   s" }" q VEC:APPEND ;

\ k triples of ?s and ?t, each of one source, urn:p:1 to urn:p:399.
: HEAVY-PATTERNS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE{" q VEC:APPEND
   k 0 ?do
      s" ?s<urn:p:" q VEC:APPEND  i 399 mod 1+ FMT:INT$ q VEC:APPEND
      s" >?t." q VEC:APPEND
   loop  s" }" q VEC:APPEND ;

: HEAVY-FILTERED-EXISTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s"  FILTER EXISTS{?s<urn:p:" q VEC:APPEND  k 1+ FMT:INT$ q VEC:APPEND
   s" >?u FILTER(?u)}" q VEC:APPEND ;

: HEAVY-EXISTS-FILTER ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-SEED-T  q k s" " [: HEAVY-FILTERED-EXISTS ;] HEAVY-LIST
   s" }" q VEC:APPEND ;

\ k filtered EXISTS side by side inside one EXISTS.
: HEAVY-EXISTS-SIBLINGS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-SEED-T  s"  FILTER EXISTS{?s<urn:p:1>?v" q VEC:APPEND
   k 0 ?do
      s"  FILTER EXISTS{?v<urn:p:" q VEC:APPEND  i 2 + FMT:INT$ q VEC:APPEND
      s" >?u FILTER(?u>1&&?u<9&&?u!=4&&?u!=5)}" q VEC:APPEND
   loop s" }}" q VEC:APPEND ;

\ k filtered groups, each inside the one before and begun by opener.
: HEAVY-GROUPS-NESTED ( ^VEC:vector<u8> n str -- ) {: q:^ k:n opener:str :}
   s" SELECT * WHERE{?s<urn:seed>?o0" q VEC:APPEND
   k 0 ?do
      opener q VEC:APPEND  s" ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" <urn:p:" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s" >?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s"  FILTER(?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop q s" }" k HEAVY-REPEAT  s" }" q VEC:APPEND ;

: HEAVY-UNION-OR ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-BRANCHES  s"  FILTER(" q VEC:APPEND
   q k s" ||" [: HEAVY-IS ;] HEAVY-LIST  s" )}" q VEC:APPEND ;

\ HEAVY-UNION-OR's chain bound by BIND, under a node, not a condition's root.
: HEAVY-BIND-OR ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-BRANCHES  s"  BIND((" q VEC:APPEND
   q k s" ||" [: HEAVY-IS ;] HEAVY-LIST  s" ) AS ?b)}" q VEC:APPEND ;

\ An IRI of 1,000 characters.
: HEAVY-LONG ( ^VEC:vector<u8> -- ) {: q:^ :}
   s" <http://example.org/" q VEC:APPEND  q s" x" 981 HEAVY-REPEAT
   s\" >\n" q VEC:APPEND ;

: HEAVY-OPT-VAR ( ^VEC:vector<u8> n n -- ) {: q:^ i:n pad:n :}
   s" ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
   s" _" q VEC:APPEND  q s" x" pad HEAVY-REPEAT ;

\ A stated predicate: `?s ?p` in each group matches every source, more
\ than a query may match.
: HEAVY-HAS-PATTERN ( ^VEC:vector<u8> n n -- ) {: q:^ i:n pad:n :}
   s" ?s <zen:has> " q VEC:APPEND  q i pad HEAVY-OPT-VAR ;

: HEAVY-OPT-BIND ( ^VEC:vector<u8> n n -- ) {: q:^ i:n pad:n :}
   q i pad HEAVY-HAS-PATTERN  s"  BIND(" q VEC:APPEND
   q i pad HEAVY-OPT-VAR  s"  AS ?b" q VEC:APPEND
   i FMT:INT$ q VEC:APPEND  s" )" q VEC:APPEND ;

\ k OPTIONALs, each inside the one before it: body appends group i's
\ pattern, tail what follows the outermost group.
: HEAVY-OPT-NEST
   ( ^VEC:vector<u8> n [ ^VEC:vector<u8> n -- ] [ ^VEC:vector<u8> -- ] -- )
   {: q:^ k:n body tail :}
   s" SELECT * WHERE { ?s ?p ?o" q VEC:APPEND
   k 1+ 1 ?do  s"  OPTIONAL { " q VEC:APPEND  q i body execute  loop
   q s"  }" k HEAVY-REPEAT  q tail execute  s"  }" q VEC:APPEND ;

: HEAVY-OPT-NESTED ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k [: 0 HEAVY-HAS-PATTERN ;] [: drop ;] HEAVY-OPT-NEST ;

: HEAVY-OPT-NESTED-BIND ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k [: 0 HEAVY-OPT-BIND ;] [: drop ;] HEAVY-OPT-NEST ;

\ `?s ?q<i> ?o<i>_`: ?q<i> is a constant where one source, of a constant
\ predicate, matches.
: HEAVY-OPT-CONSTANT ( ^VEC:vector<u8> n -- ) {: q:^ i:n :}
   s" ?s ?q" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s"  " q VEC:APPEND
   q i 0 HEAVY-OPT-VAR ;

: HEAVY-OPT-CONSTANTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k [: HEAVY-OPT-CONSTANT ;] [: drop ;] HEAVY-OPT-NEST ;

\ An OPTIONAL binds ?o<i>_ by predicate a, then group i binds it again and
\ ?w<i> by predicate b, read through several columns.
: HEAVY-OPT-SPREAD ( ^VEC:vector<u8> n str str -- )
   {: q:^ i:n a:str b:str :}
   s" ?s " q VEC:APPEND  a q VEC:APPEND  s"  " q VEC:APPEND
   q i 0 HEAVY-OPT-VAR  s"  } OPTIONAL { ?s " q VEC:APPEND
   b q VEC:APPEND  s"  " q VEC:APPEND  q i 0 HEAVY-OPT-VAR
   s"  . ?s " q VEC:APPEND  b q VEC:APPEND  s"  ?w" q VEC:APPEND
   i FMT:INT$ q VEC:APPEND ;

: HEAVY-OPT-SPREADS ( ^VEC:vector<u8> n str str -- )
   {: q:^ k:n a:str b:str :}
   q k [: a b HEAVY-OPT-SPREAD ;] [: drop ;] HEAVY-OPT-NEST ;

: HEAVY-FILTER-SUM ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s"  FILTER(" q VEC:APPEND  q k s" ?a" HEAVY-SUM
   s"  = 0)" q VEC:APPEND ;

: HEAVY-OPT-NESTED-SUM ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q 120 [: 0 HEAVY-HAS-PATTERN ;] [: k HEAVY-FILTER-SUM ;] HEAVY-OPT-NEST ;

: HEAVY-OPT-SIBLING ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s ?p ?o" q VEC:APPEND
   k 1+ 1 ?do
      s"  OPTIONAL { " q VEC:APPEND  q i 0 HEAVY-HAS-PATTERN
      s"  }" q VEC:APPEND
   loop  s"  }" q VEC:APPEND ;

: HEAVY-VALUES ( ^VEC:vector<u8> n [ ^VEC:vector<u8> n -- ] -- )
   {: q:^ k:n item :}
   s" SELECT * WHERE { ?s ?p ?o VALUES ?o { " q VEC:APPEND
   q k s"  " item HEAVY-LIST  s"  } }" q VEC:APPEND ;

: HEAVY-VALUES-INT ( ^VEC:vector<u8> n -- ) [: HEAVY-INT ;] HEAVY-VALUES ;

: HEAVY-IN-INT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s ?p ?o FILTER(?o IN (" q VEC:APPEND
   q k s" , " [: HEAVY-INT ;] HEAVY-LIST  s" )) }" q VEC:APPEND ;

\ 17 triples ?sI ?p ?o, then a FILTER of k+1 conjuncts ?o = "".
: HEAVY-EQUALS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE {" q VEC:APPEND
   17 0 ?do
      s"  ?s" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ?p ?o ." q VEC:APPEND
   loop
   s\" FILTER(?o=\"\"" q VEC:APPEND  q s\" &&?o=\"\"" k HEAVY-REPEAT
   s" ) }" q VEC:APPEND ;

: HEAVY-VAR-SUM ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?a ?p ?o" q VEC:APPEND  q k HEAVY-FILTER-SUM
   s"  }" q VEC:APPEND ;

: HEAVY-ONE-SUM ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s ?p ?o FILTER(?o = " q VEC:APPEND
   q k s" 1" HEAVY-SUM  s" ) }" q VEC:APPEND ;

: HEAVY-PREFIX-NAMES ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" PREFIX p: " q VEC:APPEND  q HEAVY-LONG
   q k [: HEAVY-PREFIXED ;] HEAVY-VALUES ;

: HEAVY-BASE-RELATIVE ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" BASE " q VEC:APPEND  q HEAVY-LONG
   q k [: HEAVY-RELATIVE ;] HEAVY-VALUES ;

: HEAVY-ORDER-BY ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s ?p ?o } ORDER BY " q VEC:APPEND
   q k s"  " [: HEAVY-SPO-VAR ;] HEAVY-LIST ;

: HEAVY-AGGREGATE ( ^VEC:vector<u8> n str -- ) {: q:^ i:n call:str :}
   s" (" q VEC:APPEND  call q VEC:APPEND  s" (?o) AS ?c" q VEC:APPEND
   i FMT:INT$ q VEC:APPEND  s" )" q VEC:APPEND ;

\ SELECT with k+1 calls of the aggregate over ?o: a SELECT names at least
\ one.
: HEAVY-SELECT ( ^VEC:vector<u8> n str -- ) {: q:^ k:n call:str :}
   s" SELECT " q VEC:APPEND
   q k 1+ s"  " [: call HEAVY-AGGREGATE ;] HEAVY-LIST ;

: HEAVY-COUNTS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k s" COUNT" HEAVY-SELECT  s"  WHERE { ?s ?p ?o }" q VEC:APPEND ;

: HEAVY-KEYS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?k0 WHERE { ?s ?p ?o } GROUP BY" q VEC:APPEND
   k 0 ?do
      s"  (?o AS ?k" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop ;

\ ORDER BY with k equal keys over one source.
: HEAVY-ORDERED ( ^VEC:vector<u8> n str str str -- )
   {: q:^ k:n head:str group:str key:str :}
   q HEAVY-PREFIXES  head q VEC:APPEND
   s"  WHERE { ?s zen:has ?o }" q VEC:APPEND  group q VEC:APPEND
   s"  ORDER BY" q VEC:APPEND  q key k HEAVY-REPEAT ;

: HEAVY-COUNT-KEYS ( ^VEC:vector<u8> n -- )
   s" SELECT (COUNT(?o) AS ?c)" s"  GROUP BY ?s" s"  COUNT(?o)"
   HEAVY-ORDERED ;

: HEAVY-STR-KEYS ( ^VEC:vector<u8> n -- )
   s" SELECT *" s" " s"  STR(?o)" HEAVY-ORDERED ;

\ GROUP_CONCAT of a sum of k terms.
: HEAVY-CONCAT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-PREFIXES  s" SELECT (GROUP_CONCAT(STR(" q VEC:APPEND
   q k s" ?o" HEAVY-SUM
   s" )) AS ?c) WHERE { ?s zen:has ?o }" q VEC:APPEND ;

\ GROUP_CONCAT DISTINCT of a sum of k/2 terms, ordered by another.
: HEAVY-CONCAT-DISTINCT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q HEAVY-PREFIXES
   s" SELECT (GROUP_CONCAT(DISTINCT STR(" q VEC:APPEND
   q k 2 / s" ?o" HEAVY-SUM  s" ); ORDER BY DESC(" q VEC:APPEND
   q k 2 / s" ?o" HEAVY-SUM
   s" )) AS ?c) WHERE { ?s zen:has ?o }" q VEC:APPEND ;

: HEAVY-SAMPLES ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k s" SAMPLE" HEAVY-SELECT
   s"  WHERE { ?s ?p ?o } GROUP BY ?s" q VEC:APPEND ;

\ MINs of the predicate.
: HEAVY-P-MINS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q k s" MIN" HEAVY-SELECT  s"  WHERE { ?s ?o ?v }" q VEC:APPEND ;

: HEAVY-ONE-COUNTS ( ^VEC:vector<u8> n ^VEC:vector<u8> ^VEC:vector<n> -- )
   {: q:^ k:n names:^ ends:^ :}
   q HEAVY-PREFIXES  q k s" COUNT" HEAVY-SELECT
   s"  WHERE { ?s " q VEC:APPEND  names ends 0 HEAVY-PREDICATE q VEC:APPEND
   q HEAVY-O ;

: HEAVY-TEXT ( n ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- str )
   {: k:n q:^ make :}
   q 0 VEC:RESIZE  q k make execute  q VEC:BYTES ;

: HEAVY-FITS? ( n ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- bool )
   HEAVY-TEXT STR:LEN MOST-CHARS <= ;

: HEAVY-ACCEPTS?
   ( n ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- bool )
   {: k:n store:^ q:^ sql:^ make :}
   k q make HEAVY-TEXT store sql HEAVY-COMPILE drop ;

: HEAVY-PARSES? ( n ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- bool )
   HEAVY-TEXT [: HEAVY-PARSE ;] ARENA:WITH ;

\ An n from lo below hi the quotation holds for and n+1 not, given it holds
\ for lo and not for hi: the largest such n where it falls once.
: HEAVY-LARGEST ( n n [ n -- bool ] -- n ) {: pred :}
   begin 2dup swap - 1 > while
      2dup + 2 / dup pred execute if rot drop swap else nip then
   repeat drop ;

\ hi when the quotation holds for it, else HEAVY-LARGEST from lo.
: HEAVY-UPTO ( n n [ n -- bool ] -- n )
   {: lo:n hi:n pred :}
   hi pred execute if hi exit then
   lo hi pred HEAVY-LARGEST ;

\ The largest size whose text fits.
: HEAVY-TOP ( ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- n )
   {: q:^ make :}
   1 begin dup q make HEAVY-FITS? while 2 * repeat
   0 swap [: q make HEAVY-FITS? ;] HEAVY-LARGEST ;

\ k walks, then the longest `&&` chain whose text fits.
: HEAVY-WALKS-AND ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q [: k swap HEAVY-WALKS-CHAIN ;] HEAVY-TOP {: j:n :}
   q 0 VEC:RESIZE  q k j HEAVY-WALKS-CHAIN ;

\ k triples in the OPTIONAL, then the most runs of FILTERs whose text fits.
: HEAVY-OPTIONAL-JOINS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   q [: k swap HEAVY-JOINS-FILTERS ;] HEAVY-TOP {: j:n :}
   q 0 VEC:RESIZE  q k j HEAVY-JOINS-FILTERS ;

: HEAVY-LABEL ( str n bool n ^VEC:vector<u8> -- str )
   {: name:str k:n ok:bool peak:n q:^ :}
   q 0 VEC:RESIZE  name q VEC:APPEND
   s"  k=" q VEC:APPEND  k FMT:INT$ q VEC:APPEND
   ok if s"  accepted" else s"  rejected" then q VEC:APPEND
   s"  peak=" q VEC:APPEND  peak FMT:INT$ q VEC:APPEND
   q VEC:BYTES ;

: HEAVY-CHECK
   ( n str ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- )
   {: k:n name:str store:^ q:^ sql:^ make :}
   k q make HEAVY-TEXT store sql HEAVY-COMPILE
   {: ok:bool peak:n :}
   name k ok peak q HEAVY-LABEL T-LABEL
   peak HEAVY-MAP <= TTRUE ;

: HEAVY-ACCEPTED
   ( n str ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- )
   {: k:n name:str store:^ q:^ sql:^ make :}
   k q make HEAVY-TEXT store sql HEAVY-COMPILE
   {: ok:bool peak:n :}
   name k ok peak q HEAVY-LABEL T-LABEL
   ok peak HEAVY-MAP <= and TTRUE ;

: HEAVY-REJECTED
   ( n str ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- )
   {: k:n name:str store:^ q:^ sql:^ make :}
   k q make HEAVY-TEXT store sql HEAVY-COMPILE
   {: ok:bool peak:n :}
   name k ok peak q HEAVY-LABEL T-LABEL
   ok TFALSE ;

\ Runs check once on each distinct size among k, k+1, p and top.
: HEAVY-SIZES ( n n n [ n -- ] -- )
   {: k:n p:n top:n check :}
   k check execute
   k top < if k 1+ check execute then
   top k 1+ > if top check execute then
   p k 1+ > p top < and if p check execute then ;

: HEAVY-FAMILY
   ( n str ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- )
   {: least:n name:str store:^ q:^ sql:^ make :}
   q make HEAVY-TOP {: top:n :}
   0 top [: store q sql make HEAVY-ACCEPTS? ;] HEAVY-UPTO {: k:n :}
   name T-LABEL  k least min least T=
   k  k top [: q make HEAVY-PARSES? ;] HEAVY-UPTO  top
   [: name store q sql make HEAVY-CHECK ;] HEAVY-SIZES ;

\ A count over sources of one FROM item scans it once, their counts one
\ sum per row.
: TEST-ONE-SCAN ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" one scan" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o }" store sql
   HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" knowledge.sparql_fact AS u" STR:COUNT-SUB 1 T=
   text s" sum(CASE WHEN " STR:COUNT-SUB 0 T<> ;

\ Sources of predicates urn:a and urn:b, both with `rows` F t.r, each its
\ own c.
: SHARED-ROWS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"c1\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c2\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ A count over sources of two FROM items and one `rows` F scans F once, its
\ WHERE the OR of each source's c.
: TEST-SHARED-ROWS ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" shared rows scan" T-LABEL
   SHARED-ROWS-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o }" store sql
   HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" t.r AS u WHERE (u.c1) OR (u.c2) HAVING" STR:COUNT-SUB 1 T=
   text s" t.r AS u" STR:COUNT-SUB 1 T= ;

\ Sources of urn:a f.a and f.q, whose p column holds any predicate, among
\ others, each s and o column `indexed`.
: REVIEW-STORE ( -- str )
   s\" {\"bytes\":16777216,\"shapes\":{\"id\":{\"in\":\"f.id\",\"out\":\"f.term\",\"holds\":\"uri\",\"type\":\"bigint\"},\"num\":{\"in\":\"f.number\",\"out\":\"f.number_term\",\"holds\":[\"http://www.w3.org/2001/XMLSchema#integer\",\"http://www.w3.org/2001/XMLSchema#decimal\"],\"type\":\"numeric\"}},\"keys\":{\"ks\":\"bigint[]\"},\"sources\":[{\"from\":\"f.a\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.b\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"unique\":true,\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.b\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"unique\":true,\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:v\"}},\"o\":{\"col\":\"n\",\"shape\":\"num\",\"indexed\":true}},{\"from\":\"f.e\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:e\"}},\"o\":{\"cols\":[{\"col\":\"oi\",\"shape\":\"id\",\"indexed\":true},{\"col\":\"onum\",\"shape\":\"num\",\"indexed\":true}]}},{\"from\":\"f.q\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"col\":\"p\",\"shape\":\"id\"},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.ga\",\"graph\":{\"type\":\"uri\",\"value\":\"urn:n:1\"},\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.gb\",\"graph\":{\"type\":\"uri\",\"value\":\"urn:n:1\"},\"s\":{\"col\":\"s\",\"shape\":\"id\",\"unique\":true,\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.ha\",\"graph\":{\"type\":\"uri\",\"value\":\"urn:n:2\"},\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:c\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true},\"from\":\"(SELECT * FROM f.c WHERE ok AND sc)\"},{\"graph\":{\"type\":\"uri\",\"value\":\"urn:n:2\"},\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:c\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true},\"from\":\"(SELECT * FROM f.hc WHERE ok AND sc)\"},{\"from\":\"(SELECT d.s, l.v FROM f.d d JOIN f.lk l USING (k))\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:d\"}},\"o\":{\"col\":\"v\",\"shape\":\"id\",\"indexed\":true}}]}" ;

\ A plain sub-SELECT whose column an earlier triple with a given end binds
\ joins LATERAL, that column met inside it, unfenced: its body holds no
\ sub-SELECT.
: TEST-SELECT-BOUND ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select bound" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?o ?z WHERE { <urn:n:1> <urn:a> ?o { SELECT ?o ?z WHERE { ?o <urn:b> ?z } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS t3 CROSS JOIN LATERAL (SELECT * FROM (SELECT t2.v1 AS v0, t2.v2 AS v3 FROM (" STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" ) AS t5 WHERE t3.v0 = t5.v0) AS t4" STR:COUNT-SUB 1 T= ;

\ A sub-SELECT whose variable only another sub-SELECT binds joins as a plain
\ derived table.
: TEST-SELECT-UNHELD ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select unheld" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?x ?z WHERE { { SELECT ?x ?y WHERE { ?x <urn:a> ?y } } { SELECT ?y ?z WHERE { ?y <urn:b> ?z } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" ) AS t6 WHERE t5.v3 = t6.v3) AS t7" STR:COUNT-SUB 1 T= ;

\ Each of its two predicates read from one table, by no union.
: TWO-TABLE-STORE ( -- str )
   s\" {\"bytes\":16777216,\"shapes\":{\"id\":{\"in\":\"f.id\",\"out\":\"f.term\",\"holds\":\"uri\",\"type\":\"bigint\"}},\"sources\":[{\"from\":\"f.a\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.b\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}}]}" ;

\ A sub-SELECT joins after the triple binding its variable ?a an index
\ reaches, met by it inside, though another binds its ?b first, each triple
\ restricted by a given end.
: TEST-SELECT-INDEXED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select indexed" T-LABEL
   TWO-TABLE-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?b <urn:a> <urn:n:1> . ?a <urn:a> <urn:n:2> . { SELECT ?a ?b WHERE { ?a <urn:b> ?z BIND(?z AS ?b) } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" FROM f.a AS t3 CROSS JOIN f.a AS t4 CROSS JOIN LATERAL (" STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" ) AS t6 WHERE t4.s = t6.v1) AS t5" STR:COUNT-SUB 1 T= ;

\ A sub-SELECT whose variable only a triple nothing restricts binds joins as a
\ plain derived table, not probed once per row of that triple.
: TEST-SELECT-UNRESTRICTED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select unrestricted" T-LABEL
   TWO-TABLE-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?a <urn:a> ?d { SELECT ?a ?z WHERE { ?a <urn:b> ?z } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" ) AS t3 CROSS JOIN f.a AS t4 WHERE t3.v0 = t4.s" STR:COUNT-SUB 1 T= ;

\ A sub-SELECT held LATERAL holds its own nested one on a variable a triple
\ with no given end binds, linked to a variable the outer one projects; the
\ outer, whose body holds the inner, is fenced, the inner not.
: TEST-SELECT-NESTED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select nested" T-LABEL
   TWO-TABLE-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { <urn:n:1> <urn:a> ?o { SELECT ?o ?m WHERE { ?o <urn:b> ?m { SELECT ?m ?z WHERE { ?m <urn:b> ?z } } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL" STR:COUNT-SUB 2 T=
   sql VEC:BYTES s" WHERE t7.o = t9.v0 OFFSET 0) AS t8" STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" ) AS t6 WHERE t4.o = t6.v2) AS t5" STR:COUNT-SUB 1 T= ;

\ A sub-SELECT whose variable only a union nothing restricts binds joins as a
\ plain derived table, before that union folds.
: TEST-SELECT-UNION-UNHELD ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select union unheld" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?a <urn:a> ?d { SELECT ?a ?z WHERE { ?a <urn:b> ?z } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" FROM t4 AS t5 CROSS JOIN f.a AS u WHERE t5.v0 = u.s" STR:COUNT-SUB 1 T= ;

\ In an EXISTS, a sub-SELECT whose variable the substitution binds always
\ meets it inside and is held on no item binding that variable too.
: TEST-SELECT-OUTER-UNHELD ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select outer unheld" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?s <urn:a> ?x FILTER EXISTS { ?v <urn:b> ?x { SELECT ?x ?z WHERE { ?x <urn:b> ?z } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL" STR:COUNT-SUB 0 T= ;

\ A sub-SELECT held on ?a, which a triple with a given end binds, joins
\ before the union binding its ?b and is met inside by ?a alone.
: TEST-SELECT-UNION-AFTER ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" select union after" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { <urn:n:1> <urn:a> ?a . ?b <urn:a> ?d . { SELECT ?a ?b WHERE { ?a <urn:b> ?b { SELECT ?b ?z WHERE { ?b <urn:b> ?z } } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WHERE t7.v0 = t9.v0 OFFSET 0) AS t8" STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" FROM t10 AS t11 CROSS JOIN f.a AS u WHERE t11.v1 = u.s" STR:COUNT-SUB 1 T= ;

\ Inside an EXISTS of two source unions, the second meets the variable the first
\ binds in each branch, joined LATERAL; outside an EXISTS, by no LATERAL.
: TEST-EXISTS-LATERAL ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists lateral" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 . ?o1 <urn:a> ?o2 } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" CROSS JOIN LATERAL (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS v2, u.o AS v3 FROM f.a AS u WHERE u.s = t2.v2 AND " STR:COUNT-SUB 1 T=
   text s" FROM f.q AS u WHERE u.s = t2.v2 AND " STR:COUNT-SUB 1 T=
   text s" t2.v2 = t3.v2" STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 . ?o0 <urn:a> ?o1 . ?o1 <urn:a> ?o2 }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: flat:str :}
   flat s" LATERAL" STR:COUNT-SUB 0 T=
   flat s" CROSS JOIN f.a AS u WHERE t3.v1 = u.s AND " STR:COUNT-SUB 1 T= ;

\ A walk over a sequence whose every read an index finds from its start is a
\ LATERAL per row, in an EXISTS or not, its second union met in its arms.
: TEST-WALK-PROBED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" walk probed" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?s <urn:a> ?o FILTER NOT EXISTS { VALUES ?m { <urn:n:5> <urn:n:1> } ?m (^<urn:a>/<urn:a>)+ ?o } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t" STR:COUNT-SUB 1 T=
   text s" CROSS JOIN LATERAL (SELECT u.s AS v" STR:COUNT-SUB 2 T=
   text s" FROM f.a AS u WHERE u.s = t" STR:COUNT-SUB 2 T=
   text s" FROM f.q AS u WHERE u.s = t" STR:COUNT-SUB 2 T=
   s" SELECT ?m ?z WHERE { VALUES ?m { <urn:n:5> <urn:n:1> <urn:n:2> } ?m (^<urn:a>/<urn:a>)+ ?z }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: walk:str :}
   walk s" AS MATERIALIZED" STR:COUNT-SUB 0 T=
   walk s" CROSS JOIN LATERAL (SELECT u.s AS v" STR:COUNT-SUB 2 T=
   walk s" FROM f.a AS u WHERE u.s = t" STR:COUNT-SUB 2 T=
   walk s" FROM f.q AS u WHERE u.s = t" STR:COUNT-SUB 2 T= ;

\ A nest of positive EXISTS, each of a triple and a FILTER, compiles as one
\ EXISTS of the same triples and FILTERs, the innermost level's an EXISTS
\ in it.
: TEST-EXISTS-FLATTENED ( ^scoped ^VEC:vector<u8> ^VEC:vector<u8> ^ARENA:arena
      -- )
   {: store:^ q:^ sql:^ arena:^ :}
   s" exists-filtered as one EXISTS" T-LABEL
   s" PREFIX zen: <zen:> SELECT * WHERE { ?s zen:has ?o0 FILTER EXISTS { ?o0 zen:has ?o1 . FILTER(?o1 != 1 && ?o1 != 2) ?o1 zen:has ?o2 . FILTER(?o2 != 1 && ?o2 != 2) ?o2 zen:has ?o3 . FILTER(?o3 != 1 && ?o3 != 2) FILTER EXISTS { ?o3 zen:has ?o4 FILTER(?o4 != 1 && ?o4 != 2) } } }"
   store sql HEAVY-COMPILE drop TTRUE
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: one:^ :}
   sql VEC:BYTES one VEC:APPEND
   4 q [: HEAVY-FILTERED-NEST ;] HEAVY-TEXT store sql HEAVY-COMPILE drop
   TTRUE
   sql VEC:BYTES one VEC:BYTES T$= ;

\ Labels the query and asserts that it compiles on store with n `EXISTS (`.
: EXISTS-COUNT ( str str n ^scoped ^VEC:vector<u8> -- )
   {: label:str query:str n:n store:^ sql:^ :}
   label T-LABEL
   query store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (" STR:COUNT-SUB n T= ;

\ An EXISTS in an EXISTS stays apart where its group's own EXISTS is a
\ leaf, a NOT EXISTS or under `||`, or where the group around it calls something
\ volatile. An EXISTS whose triples name a variable an OPTIONAL of the
\ group around it binds stays apart, though its group nests an EXISTS.
: TEST-EXISTS-APART ( ^scoped ^ARENA:arena ^VEC:vector<u8> -- )
   {: heavy:^ arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" exists apart: leaf"
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o FILTER(EXISTS { ?m <urn:v> ?v FILTER(?m != ?o) FILTER EXISTS { ?m <urn:e> ?v } } || ?o = <urn:n:1>) }"
   2 store sql EXISTS-COUNT
   s" exists apart: under or"
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 FILTER EXISTS { ?o2 <urn:a> ?o3 FILTER(EXISTS { ?o3 <urn:a> ?o4 } || ?o3 = <urn:n:1>) } } }"
   3 store sql EXISTS-COUNT
   s" exists apart: under not"
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 FILTER EXISTS { ?o2 <urn:a> ?o3 FILTER(!EXISTS { ?o3 <urn:a> ?o4 }) } } }"
   3 store sql EXISTS-COUNT
   s" exists apart: name kept"
   s" PREFIX zen: <zen:> SELECT * WHERE { ?s zen:has ?a FILTER EXISTS { OPTIONAL { ?a zen:has ?x } FILTER(!bound(?x)) FILTER EXISTS { ?a zen:of ?x FILTER EXISTS { ?x zen:has ?y } } } }"
   3 heavy sql EXISTS-COUNT
   s" exists apart: volatile"
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 FILTER(RAND() < 0.5) FILTER EXISTS { ?o2 <urn:a> ?o3 FILTER EXISTS { ?o3 <urn:a> ?o4 } } } }"
   3 store sql EXISTS-COUNT ;

\ An EXISTS merged after an OPTIONAL of the group around it compiles as
\ its flattened form: the innermost EXISTS meets the merged triple's ?o3,
\ and the OPTIONAL's source union is looked up by ?o2.
: TEST-EXISTS-MERGED-LATE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists merged after an OPTIONAL" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 OPTIONAL { ?o2 <urn:b> ?q } ?o2 <urn:a> ?o3 FILTER EXISTS { ?o3 <urn:a> ?o4 } } }"
   store sql HEAVY-COMPILE drop TTRUE
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: flat:^ :}
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 OPTIONAL { ?o2 <urn:b> ?q } FILTER EXISTS { ?o2 <urn:a> ?o3 FILTER EXISTS { ?o3 <urn:a> ?o4 } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS t7 WHERE t7.v4 = t6.v4 AND t7.ok)" STR:COUNT-SUB 1 T=
   sql VEC:BYTES flat VEC:BYTES T$=
   s" an OPTIONAL before a merged EXISTS is looked up per row" T-LABEL
   sql VEC:BYTES s" FROM f.b AS u WHERE u.s = t2.v2 AND u.o IS NOT NULL" STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" ) AS t5) AS t5) AS t4 OFFSET 0) AS t4 ON true" STR:COUNT-SUB 1 T= ;

\ `!` before an EXISTS or NOT EXISTS call compiles as the opposite call does:
\ PostgreSQL joins an EXISTS under at most one NOT.
: TEST-EXISTS-NEGATED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: flat:^ :}
   s" not before NOT EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER (EXISTS { { ?o <urn:a> ?m } UNION { ?o <urn:b> ?m } FILTER (!NOT EXISTS { ?m <urn:e> ?v }) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER (EXISTS { { ?o <urn:a> ?m } UNION { ?o <urn:b> ?m } FILTER (EXISTS { ?m <urn:e> ?v }) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" not before EXISTS" T-LABEL
   flat 0 VEC:RESIZE-N
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER (EXISTS { { ?o <urn:a> ?m } UNION { ?o <urn:b> ?m } FILTER (!EXISTS { ?m <urn:e> ?v }) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER (EXISTS { { ?o <urn:a> ?m } UNION { ?o <urn:b> ?m } FILTER (NOT EXISTS { ?m <urn:e> ?v }) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" a negated EXISTS of parts is the NOT of their EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(!EXISTS { ?o <urn:a> ?m . <urn:n:5> <urn:a> ?z } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: parts:str :}
   parts s" (NOT (" STR:COUNT-SUB 1 T=
   parts s" EXISTS (" STR:COUNT-SUB 2 T=
   parts s" NOT EXISTS" STR:COUNT-SUB 0 T=
   s" a negated EXISTS of a part with no solution is true" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(!EXISTS { \"x\" <urn:b> ?y . ?o <urn:b> ?z } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: none:str :}
   none s" WHERE (true OR " STR:COUNT-SUB 1 T=
   none s" false" STR:COUNT-SUB 0 T= ;

\ An EXISTS compared by `=` or `!=` with true or false compiles as the
\ EXISTS, or the opposite call, it equals.
: TEST-EXISTS-COMPARED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: flat:^ :}
   s" EXISTS = true under || is the bare EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m } = true || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" sparql.equal" STR:COUNT-SUB 0 T=
   text s" sparql.boolean" STR:COUNT-SUB 0 T=
   text s" WHERE (EXISTS (" STR:COUNT-SUB 1 T=
   s" EXISTS = true is EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m } = true) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m }) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" a written-out true is the literal true" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m } = \"true\"^^<http://www.w3.org/2001/XMLSchema#boolean>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" EXISTS != false is EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m } != false) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" EXISTS != true is NOT EXISTS" T-LABEL
   flat 0 VEC:RESIZE-N
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m } != true) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(NOT EXISTS { ?o <urn:a> ?m }) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" NOT EXISTS = false is EXISTS" T-LABEL
   flat 0 VEC:RESIZE-N
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(NOT EXISTS { ?o <urn:a> ?m } = false) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?o <urn:a> ?m }) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$=
   s" EXISTS = true merges as the EXISTS" T-LABEL
   flat 0 VEC:RESIZE-N
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a>+ <urn:n:1> FILTER(EXISTS { ?o1 <urn:b> ?x FILTER(EXISTS { ?x <urn:b> ?y } = true) } = true) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:APPEND
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a>+ <urn:n:1> FILTER EXISTS { ?o1 <urn:b> ?x FILTER EXISTS { ?x <urn:b> ?y } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES flat VEC:BYTES T$= ;

\ An EXISTS answered once, its group a walk to a constant end, merges the
\ EXISTS its group nests: one `EXISTS (` is left, the innermost's.
: TEST-EXISTS-MERGED-ONCE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists merged in an EXISTS answered once" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a>+ <urn:n:1> FILTER EXISTS { ?o1 <urn:b> ?x FILTER EXISTS { ?x <urn:b> ?y } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" EXISTS (" STR:COUNT-SUB 1 T=
   text s"  LEFT JOIN (WITH " STR:COUNT-SUB 1 T= ;

\ Labels a depth-3 nest of walks, the innermost's to a constant, and asserts
\ that it is answered once: every level merges into the group LEFT JOINed
\ on the key, so no `EXISTS (` is tested per outer row and each level's walk
\ recurses once.
: WALK-NEST-ONCE ( str str ^scoped ^VEC:vector<u8> -- )
   {: label:str query:str store:^ sql:^ :}
   label T-LABEL
   query store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" EXISTS (" STR:COUNT-SUB 0 T=
   text s"  LEFT JOIN (WITH " STR:COUNT-SUB 1 T=
   text s"  AS w CROSS JOIN LATERAL " STR:COUNT-SUB 3 T= ;

: TEST-WALK-NEST-ONCE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" walk nest answered once under EXISTS"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER EXISTS { ?o2 <urn:a>+ <urn:n:1> } } } }"
   store sql WALK-NEST-ONCE
   s" walk nest answered once under NOT EXISTS"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER NOT EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER EXISTS { ?o2 <urn:a>+ <urn:n:1> } } } }"
   store sql WALK-NEST-ONCE ;

\ A nest of walks under a substitution, its last walk's end the row's ?s,
\ stays an `EXISTS (` per level, each tested per row of the one around it.
: TEST-WALK-NEST-ROW ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" walk nest under a substitution" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER EXISTS { ?o2 <urn:a>+ ?s } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" EXISTS (" STR:COUNT-SUB 3 T=
   text s"  LEFT JOIN (WITH " STR:COUNT-SUB 0 T= ;

\ A `*` nest to a constant, each link with an end its EXISTS substitutes,
\ is answered once, its rest walks seeded with no node test.
: TEST-STAR-NEST-ONCE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" star walk nest answered once"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?o1 FILTER EXISTS { ?o1 <urn:a>* ?o2 FILTER EXISTS { ?o2 <urn:a>* <urn:n:1> } } } }"
   store sql WALK-NEST-ONCE ;

\ Labels a nest the once form does not take, and asserts that its levels
\ stay EXISTS tested per row.
: NEST-END-ROW ( str str ^scoped ^VEC:vector<u8> -- )
   {: label:str query:str store:^ sql:^ :}
   label T-LABEL
   query store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  LEFT JOIN (WITH " STR:COUNT-SUB 0 T=
   text s" EXISTS (WITH RECURSIVE" STR:COUNT-SUB 0<> TTRUE ;

\ Labels a query holding n nests that end at a NOT EXISTS's variable, and
\ asserts each is answered once with its walks bounded to its D nodes.
: NEST-END-BOUND ( str str n ^scoped ^VEC:vector<u8> -- )
   {: label:str query:str n:n store:^ sql:^ :}
   label T-LABEL
   query store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  LEFT JOIN (WITH " STR:COUNT-SUB n T=
   text s"  p.* FROM " STR:COUNT-SUB n 2 * T=
   text s" p.a AS k," STR:COUNT-SUB 0 T= ;

\ A `+` end only a NOT EXISTS names, or one link's end nothing names, is
\ answered once; a chain failing a condition for that end stays per row.
: TEST-WALK-NEST-END ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" walk nest ending at a NOT EXISTS's variable" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  LEFT JOIN (WITH " STR:COUNT-SUB 1 T=
   text s" EXISTS (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   \ D is one more materialized CTE beside the once group's own and its two
   \ walks' pairs, and no walk starts from every pair.
   text s"  AS MATERIALIZED (SELECT " STR:COUNT-SUB 4 T=
   text s" WITH RECURSIVE" STR:COUNT-SUB 1 T=
   text s" p.a AS k," STR:COUNT-SUB 0 T=
   \ Each of the group's two walks reads pairs probed once from each D node,
   \ their subject meeting D's column v6.
   text s"  p.* FROM " STR:COUNT-SUB 2 T=
   text s" .v6 OFFSET 0) AS p)" STR:COUNT-SUB 2 T=
   text s"  CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" walk nest end: two operands"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:b>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: a link at the key"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o1 <urn:a>+ ?o0 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: an operand holding a walk"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 (<urn:a>/<urn:b>*)+ ?o1 FILTER EXISTS { ?o1 (<urn:a>/<urn:b>*)+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: a sequence operand"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 (<urn:a>/<urn:b>)+ ?o1 FILTER EXISTS { ?o1 (<urn:a>/<urn:b>)+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: a sequence under an inverse"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 (^(<urn:a>/<urn:b>))+ ?o1 FILTER EXISTS { ?o1 (^(<urn:a>/<urn:b>))+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: a sequence in an alternative"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 ((<urn:a>/<urn:b>)|<urn:c>)+ ?o1 FILTER EXISTS { ?o1 ((<urn:a>/<urn:b>)|<urn:c>)+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: a volatile call"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 BIND(RAND() AS ?r) FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: a sliced sub-SELECT"
   s" SELECT ?s WHERE { { SELECT ?s ?o0 WHERE { ?s <urn:a> ?o0 } LIMIT 5 } FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } }"
   store sql NEST-END-ROW
   s" walk nest end: bound by the scope"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 OPTIONAL { ?o2 <urn:b> ?z } FILTER EXISTS { ?o0 <urn:a>+ ?o1 . ?o1 <urn:a>+ ?o2 } }"
   store sql NEST-END-ROW
   s" walk nest end: one link to an end nothing names" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  LEFT JOIN (WITH " STR:COUNT-SUB 1 T=
   s" walk nest end: in a UNION branch"
   s" SELECT ?s WHERE { { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } } UNION { ?s <urn:b> ?o0 } }"
   1 store sql NEST-END-BOUND
   s" walk nest end: in a GRAPH group"
   s" SELECT ?s WHERE { GRAPH <urn:n:1> { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } } }"
   1 store sql NEST-END-BOUND
   s" walk nest end: in both UNION branches"
   s" SELECT ?s WHERE { { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } } UNION { ?s <urn:b> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?o1 FILTER EXISTS { ?o1 <urn:a>+ ?o2 FILTER NOT EXISTS { ?o2 <urn:a> <urn:n:1> } } } } }"
   2 store sql NEST-END-BOUND ;

\ Labels a nest holding a `*` the once form does not take, and asserts that
\ n levels stay EXISTS tested per row.
: STAR-NEST-ROW ( str str n ^scoped ^VEC:vector<u8> -- )
   {: label:str query:str n:n store:^ sql:^ :}
   label T-LABEL
   query store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (WITH RECURSIVE " STR:COUNT-SUB n T= ;

: TEST-STAR-NEST-ROW ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" star walk with no substituted end in a merged group"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?o1 FILTER EXISTS { ?o1 <urn:a>* ?m . ?m <urn:a>* ?o2 FILTER EXISTS { ?o2 <urn:a>* <urn:n:1> } } } }"
   2 store sql STAR-NEST-ROW
   s" star walk away from the key"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>+ ?m . ?m <urn:a>* ?o1 FILTER EXISTS { ?o1 <urn:a>* ?o2 FILTER EXISTS { ?o2 <urn:a>* <urn:n:1> } } } }"
   1 store sql STAR-NEST-ROW
   s" star walk ending the chain at a variable"
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?o1 FILTER EXISTS { ?o1 <urn:a>* ?o2 } } }"
   2 store sql STAR-NEST-ROW ;

\ Two UNIONs sharing ?v6, which the row leaves unbound, a triple reading
\ ?s and a path reading ?o.
: PARTS-QUERY ( -- str )
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(EXISTS { { ?v6 <urn:a> <urn:n:1768> } UNION { <urn:n:1486> <urn:a> ?v6 } { ?v6 <urn:b> ?v9 FILTER(?v9 = <urn:n:1>) } UNION { ?v6 <urn:b> ?v6 } ?v11 <urn:a> ?s . ?o <urn:a>/<urn:b>+ ?v12 } || ?s = <urn:n:4>) }" ;

\ Query q compiles to SQL holding WHERE false and no EXISTS.
: NO-PART ( ^scoped ^VEC:vector<u8> str -- )
   {: store:^ sql:^ q:str :}
   q store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS t1 WHERE false)" STR:COUNT-SUB 1 T=
   text s" EXISTS" STR:COUNT-SUB 0 T= ;

\ An EXISTS of parts sharing no variable the row leaves unbound is an EXISTS
\ per part, the one reading no variable of the row first, also where the
\ group starts with a FILTER; it is false where a part has no solution.
: TEST-EXISTS-PARTS ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists parts" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   PARTS-QUERY store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" ((EXISTS (SELECT 1 FROM (SELECT t3.v2 AS v2 FROM " STR:COUNT-SUB 1 T=
   text s" WHERE t6.v2 = t5.v2) AS t7) AND EXISTS (" STR:COUNT-SUB 1 T=
   text s"  AND EXISTS (" STR:COUNT-SUB 2 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { FILTER(?v9 = <urn:a>) ?v6 <urn:b> ?v9 . ?v11 <urn:a> ?s } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: first:str :}
   first s" AS t2 WHERE t2.v3 = f.id($1)) AND EXISTS ("
   STR:COUNT-SUB 1 T=
   first s"  AND EXISTS (" STR:COUNT-SUB 1 T=
   store sql
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { \"x\" <urn:b> ?y . ?o <urn:b> ?z } }"
   NO-PART
   store sql
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { ?y <urn:b> ?z . ?o <urn:b> \"x\" } }"
   NO-PART ;

\ Query q compiles to SQL holding n EXISTS, none after an AND.
: ONE-PART ( ^scoped ^VEC:vector<u8> str n -- )
   {: store:^ sql:^ q:str n:n :}
   q store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" EXISTS (" STR:COUNT-SUB n T=
   text s"  AND EXISTS (" STR:COUNT-SUB 0 T= ;

\ One EXISTS holds the parts sharing a variable the row binds maybe or not,
\ a NOT EXISTS conjunct's, and parts each reading one bound outside.
: TEST-EXISTS-ONE-PART ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists one part" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { ?o <urn:a> ?y . ?y <urn:b> ?z } }"
   1 ONE-PART
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o OPTIONAL { ?o <urn:b> ?m } FILTER EXISTS { ?m <urn:a> ?x . ?y <urn:a> ?m } }"
   1 ONE-PART
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER NOT EXISTS { ?x <urn:a> ?y . ?o <urn:b> ?z } }"
   1 ONE-PART
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { ?s <urn:a> ?x . ?o <urn:b> ?y } }"
   1 ONE-PART
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { ?o <urn:b> ?w FILTER(EXISTS { ?s <urn:a> ?x . ?w <urn:b> ?y } || ?w = <urn:c>) } }"
   2 ONE-PART ;

\ A semi join's own source union's arms carry no WHERE, the join testing ok,
\ only where a column of it meets one outside it, by a FILTER's sameTerm too
\ but never its `!=`, and a constant or VALUES list binds the query's
\ solutions.
: TEST-EXISTS-SEMI-OK ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists semi ok" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?o0 WHERE { <urn:n:1> <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS ok FROM f.a AS u UNION ALL " STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" FROM f.q AS u) AS t2 WHERE t2.v0 = t1.v0 AND t2.ok)"
   STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { VALUES ?s { <urn:n:1> } ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS t6 WHERE t6.v1 = t5.v1 AND t6.ok)" STR:COUNT-SUB 1 T=
   s" SELECT ?o0 WHERE { <urn:n:1> <urn:a> ?o0 FILTER EXISTS { ?x <urn:a> ?y FILTER(sameTerm(?y, ?o0)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS ok " STR:COUNT-SUB 1 T=
   sql VEC:BYTES s" AS t2 WHERE t2.ok AND (t2.v2 = t1.v0))" STR:COUNT-SUB 1 T=
   s" SELECT ?o0 WHERE { <urn:n:1> <urn:a> ?o0 FILTER EXISTS { ?x <urn:a> ?y FILTER(?y != ?o0) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS ok " STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS ok " STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" AS t2 WHERE t2.v1 = t1.v1)" STR:COUNT-SUB 1 T= ;

\ Under a kept EXISTS whose patterns read no outer binding, a semi join's
\ union arms keep their WHERE through a sub-SELECT between them.
: TEST-EXISTS-SEMI-SUBSELECT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists semi subselect" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s ?o WHERE { ?s <urn:a> ?o FILTER(EXISTS { { SELECT ?m WHERE { ?m <urn:a> ?v FILTER EXISTS { ?m <urn:b> ?v } } } FILTER(?m != ?o) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS ok " STR:COUNT-SUB 0 T= ;

\ A MINUS's union arms keep their WHERE.
: TEST-MINUS-NO-OK ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" minus no ok" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:b> ?o MINUS { ?o <urn:a> ?z } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS ok " STR:COUNT-SUB 0 T= ;

\ Under a kept EXISTS whose patterns read no outer binding, a semi join's
\ union arms keep their WHERE; under one reading an outer binding, they test ok.
: TEST-EXISTS-SEMI-KEPT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists semi kept" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s ?o WHERE { ?s <urn:a> ?o FILTER(EXISTS { ?m <urn:a> ?v FILTER(?m != ?o) FILTER EXISTS { ?m <urn:b> ?v } } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: unbound:str :}
   unbound s" FROM f.b AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION"
   STR:COUNT-SUB 1 T=
   unbound s" AS ok " STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 . ?o2 <urn:a>+ ?w1 FILTER EXISTS { ?o2 <urn:b> ?o3 } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: bound:str :}
   bound s" AS ok FROM f.b AS u UNION ALL " STR:COUNT-SUB 1 T=
   bound s" WHERE t4.v2 = t2.v2 AND t4.ok)" STR:COUNT-SUB 1 T= ;

\ Under a split part's kept EXISTS whose patterns read an outer binding, a
\ semi join's union arms test ok.
: TEST-EXISTS-PART-KEPT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists part kept" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?y <urn:b> ?z . ?o1 <urn:a> ?o2 . ?o2 <urn:a>+ ?w1 FILTER EXISTS { ?o2 <urn:b> ?o3 } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS ok FROM f.b AS u UNION ALL " STR:COUNT-SUB 1 T=
   text s" WHERE t5.v4 = t3.v4 AND t5.ok)" STR:COUNT-SUB 1 T= ;

\ Under a kept EXISTS no conjunct places, whose patterns read an outer
\ binding, a split part's semi join's union arms test ok.
: TEST-EXISTS-UNPLACED-KEPT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists unplaced kept" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s ?o WHERE { ?s <urn:a> ?o FILTER(EXISTS { ?o <urn:a> ?v FILTER EXISTS { ?y <urn:b> ?z . ?v <urn:b> ?q } } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS ok FROM f.b AS u UNION ALL " STR:COUNT-SUB 1 T=
   text s" WHERE t4.v2 = t2.v2 AND t4.ok)" STR:COUNT-SUB 1 T= ;

\ The offset of t in the text, its length where it holds none.
: AT-OF ( str str -- n )
   {: text:str t:str :}
   text t STR:FIND-SUB MATCH option
      none OF text STR:LEN ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

\ Query q compiles to SQL holding kept once: the text of how an EXISTS's
\ union meets the enclosing row, in its arms or joined.
: KEPT-EXISTS ( ^scoped ^VEC:vector<u8> str str -- )
   {: store:^ sql:^ q:str kept:str :}
   q store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES kept STR:COUNT-SUB 1 T= ;

\ A whole-conjunct EXISTS of one union is kept wherever its level breaks one
\ condition of a pull-up, as each query does; the last ones pin its arms' link.
: TEST-EXISTS-KEPT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists kept" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" FROM f.a AS u WHERE u.s = t1.v1 AND u.o IS NOT NULL" {: met:str :}
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 OPTIONAL { ?o1 <urn:b> ?o2 } } }"
   met KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 BIND (?o0 = ?o1 AS ?o2) } }"
   met KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 { SELECT ?o0 ?o2 WHERE { ?o0 <urn:b> ?o2 } } } }"
   met KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 FILTER (RAND() < 0.5) } }"
   s" FROM f.a AS u WHERE u.s = t2.v1 AND u.o IS NOT NULL" KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:b> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o0 } } }"
   s" FROM f.a AS u WHERE u.s = t2.v2 AND u.o = t1.v1" KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?x <urn:a> ?y } }"
   s" ) AS t2)) AS t3" KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 OPTIONAL { ?o0 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 } } }"
   s" FROM f.a AS u WHERE u.s = t6.v2 AND u.o IS NOT NULL" KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { BIND (?o0 AS ?x) ?x <urn:a> ?y OPTIONAL { ?y <urn:b> ?z } } }"
   met KEPT-EXISTS
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ( ?x ) } }"
   s" FROM f.a AS u WHERE u.s = t1.v1 AND u.o = t2.s" KEPT-EXISTS
   store sql
   s" SELECT ?s ?b WHERE { { SELECT ?s (EXISTS { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 { SELECT ?v WHERE { ?v <urn:b> ?z } } } } AS ?b) WHERE { ?s <urn:a> ?o0 } VALUES ?v { <urn:n:5> } } }"
   s" FROM f.a AS u WHERE u.s = t4.v4 AND u.o IS NOT NULL" KEPT-EXISTS
   store sql
   s" SELECT ?s ?b WHERE { ?s <urn:a> ?o0 BIND(EXISTS { ?o0 <urn:a> ?w . { ?w <urn:a> ?x . ?x <urn:b> ?o1 } UNION { ?o1 <urn:a> ?w } } AS ?b) }"
   s" AS t5 WHERE t5.v3 = t4.v3) AS t6" KEPT-EXISTS
   s" SELECT ?s ?b WHERE { ?s <urn:a> ?o0 BIND(EXISTS { ?o0 <urn:a> ?w . { ?w <urn:a> ?o1 } UNION { ?o1 <urn:a> ?w } FILTER EXISTS { ?o1 <urn:a> ?o2 } } AS ?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" FROM f.a AS u WHERE u.s = t2.v3 AND" STR:COUNT-SUB 1 T=
   text s" FROM f.a AS u WHERE u.o = t2.v3 AND" STR:COUNT-SUB 1 T=
   text s" = t6.v3" STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { ?m1 <urn:a> ?o1 } UNION { ?o1 <urn:b> ?m1 } { ?o0 <urn:a> ?m1 } UNION { ?m1 <urn:b> ?o0 } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: st1:str :}
   st1 s" EXISTS (SELECT 1 FROM (SELECT t2.v2 AS v2 FROM (SELECT u.s AS v1, u.o AS v2 FROM f.a AS u WHERE u.s = t1.v1 AND" STR:COUNT-SUB 1 T=
   st1 s" AS t3) AS t4 CROSS JOIN LATERAL (SELECT t5.v2 AS v2, t5.v3 AS v3 FROM" STR:COUNT-SUB 1 T=
   st1 s" LATERAL" STR:COUNT-SUB 1 T=
   st1 s" FROM f.a AS u WHERE u.s = t4.v2 AND" STR:COUNT-SUB 1 T=
   st1 s" FROM f.b AS u WHERE u.o = t4.v2 AND" STR:COUNT-SUB 1 T=
   st1 s" = t7.v2" STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { ?m1 <urn:a> ?o1 } UNION { ?o1 <urn:b> ?m1 } { ?m1 <urn:b> ?z } UNION { ?o0 <urn:a> ?m1 } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL" STR:COUNT-SUB 1 T=
   s" SELECT ?s ?b WHERE { ?s <urn:a> ?o0 BIND(EXISTS { ?o0 <urn:a> ?w MINUS { ?w <urn:a> ?m . { ?m <urn:a> ?o1 } UNION { ?o1 <urn:a> ?m } } } AS ?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: minus:str :}
   \ The MINUS's union meets the ?m its group binds inside each branch.
   minus s" AS t3 CROSS JOIN LATERAL (SELECT t4.v4" STR:COUNT-SUB 1 T=
   minus s" AS t4 WHERE t4.v4 = t3.v4 UNION ALL " STR:COUNT-SUB 1 T=
   minus s" AS t5 WHERE t5.v4 = t3.v4) AS t6 WHERE t3.v3 = t2.v3 OFFSET 0)"
   STR:COUNT-SUB 1 T=
   minus s" LATERAL" STR:COUNT-SUB 1 T=
   s" SELECT ?s ?b WHERE { ?s <urn:a> ?o0 BIND(EXISTS { ?o0 <urn:a> ?w FILTER EXISTS { ?w <urn:a> ?m . { ?m <urn:a> ?o1 } UNION { ?o1 <urn:a> ?m } } } AS ?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: nest:str :}
   nest s" AS t3 CROSS JOIN LATERAL (SELECT t4.v4" STR:COUNT-SUB 1 T=
   nest s" FROM f.a AS u WHERE u.s = t3.v4 AND" STR:COUNT-SUB 1 T=
   nest s" LATERAL" STR:COUNT-SUB 1 T=
   s" SELECT ?s ?b WHERE { ?s <urn:a> ?o0 BIND(EXISTS { ?o0 <urn:a> ?w . { ?w <urn:a> ?o1 } UNION { ?o1 <urn:b> ?z } } AS ?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: bare:str :}
   \ The branch binding ?w meets the group's ?w in its own WHERE, the other
   \ leaving it unbound: the union joins LATERAL, no `IS NULL OR` outside.
   bare s" AS t3 WHERE t3.v3 = t2.v3 UNION ALL " STR:COUNT-SUB 1 T=
   bare s" IS NULL OR" STR:COUNT-SUB 0 T=
   bare s" LATERAL" STR:COUNT-SUB 1 T=
   s" SELECT ?s ?b WHERE { ?s <urn:a> ?o0 OPTIONAL { ?o0 <urn:b> ?x } BIND(EXISTS { ?o0 <urn:a> ?w . { ?w <urn:a> ?x } UNION { ?x <urn:a> ?w } } AS ?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: held:str :}
   \ ?w meets inside each branch, beside the held ?x's `IS NULL OR`.
   held s" AS t12 WHERE t12.v4 = t11.v4 UNION ALL " STR:COUNT-SUB 1 T=
   held s" AS t13 WHERE t13.v4 = t11.v4) AS t14)" STR:COUNT-SUB 1 T=
   held s" LATERAL" STR:COUNT-SUB 1 T= ;

\ A walk in a kept EXISTS is seeded per row of the item meeting the outer row
\ alone, a triple or a union whose arms meet it; the other item joins after.
: TEST-EXISTS-WALK-SEED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   \ ?s and ?o are the outer row's t1.v0 and t1.v1: the walk is seeded per
   \ row of ?s's triple alone, and ?o's item joins after it.
   s" exists walk seed triple" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER EXISTS { ?o <urn:a> ?m . ?z (<urn:a>|<urn:d>)* ?m . ?s <urn:a> ?z } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: seed:str :}
   seed s" LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   seed s" = t1.v0" AT-OF seed s" WITH RECURSIVE" AT-OF < TTRUE
   seed s" WITH RECURSIVE" AT-OF seed s" = t1.v1" AT-OF < TTRUE
   s" exists walk seed union" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER EXISTS { { ?o <urn:a> ?m } UNION { ?o <urn:d> ?m } ?z (<urn:a>|<urn:d>)* ?m . ?s <urn:a> ?z } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: arms:str :}
   arms s" LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   arms s" = t1.v0" AT-OF arms s" WITH RECURSIVE" AT-OF < TTRUE
   arms s" WITH RECURSIVE" AT-OF arms s" = t1.v1" AT-OF < TTRUE ;

\ Query q compiles to SQL testing a grouped sub-SELECT's keys by one hash
\ through a CTE, n times, and joining no table.
: HASHED-MEMBER ( ^scoped ^VEC:vector<u8> str n -- )
   {: store:^ sql:^ q:str n:n :}
   q store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" ) IN (WITH " STR:COUNT-SUB n T=
   text s" ) IS TRUE" STR:COUNT-SUB n T=
   text s" CROSS JOIN" STR:COUNT-SUB 0 T= ;

\ A grouped sub-SELECT reading no outer row is a hashed test of its keys in
\ a kept EXISTS or a MINUS; one meeting the outer row by a column joins.
: TEST-MEMBER-HASH ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" member hash" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER NOT EXISTS { ?s <urn:b> ?c { SELECT ?c (COUNT(*) AS ?n) WHERE { ?x <urn:b> ?c } GROUP BY ?c } } }"
   1 HASHED-MEMBER
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { SELECT ?m (COUNT(?x) AS ?c) WHERE { ?m <urn:a> ?x } GROUP BY ?m } FILTER (?c > 1) } || ?o0 = <urn:n:1>) }"
   1 HASHED-MEMBER
   sql VEC:BYTES s"  WHERE (t6.v6 > " STR:COUNT-SUB 1 T=
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { SELECT DISTINCT ?m WHERE { { ?m <urn:a> ?x FILTER EXISTS { ?x <urn:b> ?z } } UNION { ?x <urn:b> ?m } } } } || ?o0 = <urn:n:1>) }"
   1 HASHED-MEMBER
   s" SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER NOT EXISTS { { SELECT ?o0 (COUNT(?y) AS ?c) { ?o0 <urn:a> ?y FILTER NOT EXISTS { ?y <urn:a> ?w } } GROUP BY ?o0 } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  IS TRUE" STR:COUNT-SUB 0 T=
   text s"  WHERE t6.v1 = t1.v1) AS t7" STR:COUNT-SUB 1 T=
   store sql
   s" SELECT ?s WHERE { ?s <urn:a> ?o MINUS { ?s <urn:b> ?c { SELECT ?c (COUNT(*) AS ?n) WHERE { ?x <urn:b> ?c } GROUP BY ?c } } }"
   1 HASHED-MEMBER
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER NOT EXISTS { ?s <urn:b> ?c { SELECT ?c (COUNT(*) AS ?k) WHERE { ?x <urn:e> ?c } GROUP BY ?c } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: fall:str :}
   fall s"  IS TRUE" STR:COUNT-SUB 0 T=
   fall s"  WHERE t5.v2 = t7.v2_0) AS t6" STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { ?s <urn:b> ?c { SELECT ?c (COUNT(*) AS ?n) WHERE { ?x <urn:b> ?c } GROUP BY ?c } OPTIONAL { ?c <urn:v> ?q FILTER(?q > ?n) } FILTER(bound(?q)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  IS TRUE" STR:COUNT-SUB 0 T= ;

\ A HAVING EXISTS reading a GROUP BY alias meets the groups in its WHERE.
: TEST-EXISTS-HAVING ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists having" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?k (COUNT(DISTINCT ?s) AS ?n) WHERE { ?s <urn:a> ?l } GROUP BY (SUBSTR(STR(?l), 1, 1) AS ?k) HAVING (EXISTS { ?z <urn:a> ?k })"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS t3 WHERE t3.v2 = f.id(t2.v2)) ELSE EXISTS (" STR:COUNT-SUB 1 T=
   text s"  OFFSET 0) AS t" STR:COUNT-SUB 0 T= ;

\ A HAVING EXISTS reading a variable grouping hides, or a GROUP BY variable
\ WHERE leaves unbound, binds it itself and is kept.
: TEST-EXISTS-HAVING-HIDDEN ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists having hidden" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:a> ?l } GROUP BY ?s HAVING (EXISTS { ?l <urn:a> ?z })"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" ) AS t3)) AS t4" STR:COUNT-SUB 1 T=
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:a> ?l } GROUP BY ?s ?u HAVING (EXISTS { ?u <urn:a> ?z })"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" ) AS t3)) AS t4" STR:COUNT-SUB 1 T= ;

\ A whole-conjunct EXISTS a building BIND applies early, during the fold, is
\ joined: its union meets the enclosing row in its WHERE, never in its arms.
: TEST-EXISTS-EARLY ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists early" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?s <urn:a> ?o BIND(UCASE(STR(?o)) AS ?u) FILTER EXISTS { ?o <urn:a> ?w } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS t2 WHERE t2.v1 = t1.v1)" STR:COUNT-SUB 1 T=
   text s" u.s = t1.v1" STR:COUNT-SUB 0 T= ;

\ In a kept EXISTS, a source union folded before an unlinked union of groups
\ joins in the WHERE between them, and the union of groups meets it inside.
: TEST-EXISTS-UNION-EARLY ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists union early" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(EXISTS { { ?x <urn:e> <urn:n:21> } UNION { ?y <urn:a> ?x FILTER(?y != ?o) } ?z <urn:a> ?x { ?w <urn:e> ?z } UNION { { SELECT ?z WHERE { <urn:n:1> <urn:b> ?z } } } } = true) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" LATERAL" STR:COUNT-SUB 1 T=
   text s" AS t9 CROSS JOIN LATERAL (" STR:COUNT-SUB 1 T=
   text s" WHERE t7.v4 = t9.v4) AS t10 WHERE t8.v2 = t9.v2)" STR:COUNT-SUB 1 T= ;

\ In a kept EXISTS, a triple on a constant BIND's variable and the outer row
\ reads before a union of groups on that variable alone.
: TEST-EXISTS-BIND-ORDER ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists bind order" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER (EXISTS { BIND (<urn:n:7> AS ?o1) { ?o1 <urn:a> ?y } UNION { ?y <urn:b> ?o1 } ?o0 <urn:a> ?o1 . ?o0 <urn:e> ?f1 FILTER (?o1 = <urn:n:7>) } || ?o0 = <urn:n:0>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" UNION ALL SELECT t" STR:COUNT-SUB 1 T=
   text s" FROM f.a AS u WHERE u.s = t1.v1" AT-OF
   text s" UNION ALL SELECT t" AT-OF < TTRUE ;

\ On the corpus store, whose f.e indexes no object column, a kept EXISTS reads
\ f.e by subject from the constant-narrowed f.b, never first by the outer ?s.
: TEST-EXISTS-UNSERVED-LINK ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" an outer link no index serves does not lead a run" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   st VEC:BYTES s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { ?s <urn:a> ?o . FILTER EXISTS { ?v8 <urn:e> ?s . ?v8 <urn:b> <urn:n:1486> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" FROM f.e AS u WHERE u.oi =" STR:COUNT-SUB 0 T=
   text s" FROM f.e AS u WHERE u.s =" STR:COUNT-SUB 1 T= ;

\ A nest of EXISTS each of one union meets the enclosing level in its WHERE,
\ never inside a branch, so PostgreSQL joins each.
: TEST-EXISTS-NEST ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists nest" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" WHERE u.s = t" STR:COUNT-SUB 0 T=
   text s" LATERAL" STR:COUNT-SUB 0 T=
   text s" AS t2 WHERE t2.v1 = t1.v1 AND EXISTS" STR:COUNT-SUB 1 T=
   text s" AS t3 WHERE t3.v2 = t2.v2)" STR:COUNT-SUB 1 T=
   text s"  OFFSET 0) AS t" STR:COUNT-SUB 0 T= ;

\ A value an EXISTS merges from its substitution, read only in an EXISTS
\ nested in it, is named: the nested FILTER reads its column, or a sub-SELECT
\ in it names the value.
: TEST-EXISTS-NESTED-MERGE ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" exists nested merge" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } FILTER EXISTS { ?o0 zen:has ?o1 OPTIONAL { ?o1 zen:of ?x } FILTER EXISTS { ?o1 zen:has ?o2 FILTER(?x != 1) } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  AS v2 OFFSET 0) AS t5 " STR:COUNT-SUB 1 T=
   text s" (NOT sparql.equal(t5.v2,$1))" STR:COUNT-SUB 1 T=
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } FILTER EXISTS { ?o0 zen:has ?o1 OPTIONAL { ?o1 zen:of ?x } FILTER EXISTS { ?o1 zen:has ?o2 { SELECT ?x WHERE { ?o2 zen:of ?x } } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  AS v2 OFFSET 0) AS t5 " STR:COUNT-SUB 1 T= ;

\ A nest of EXISTS under OR, or of NOT EXISTS, screens each nested level's union
\ (the innermost as its arms read by index), with no OFFSET 0 around a union.
: TEST-EXISTS-KEPT-NEST ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists kept nest" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?o1 FILTER (EXISTS { ?o1 <urn:a> ?o2 FILTER (EXISTS { ?o2 <urn:a> ?o3 } || ?o2 = <urn:n:1>) } || ?o1 = <urn:n:1>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 3 T=
   s" exists not nest screened" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER NOT EXISTS { ?o0 <urn:a> ?o1 FILTER NOT EXISTS { ?o1 <urn:a> ?o2 FILTER NOT EXISTS { ?o2 <urn:a> ?o3 FILTER NOT EXISTS { ?o3 <urn:a> ?o4 } } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: nsp:str :}
   nsp s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 4 T=
   nsp s" OFFSET 0) AS t" STR:COUNT-SUB 0 T= ;

\ An inner EXISTS met by built terms, not native columns, screens its union once
\ its parent is kept, fenced or under a gate CASE; a MINUS body leaves the fence.
: TEST-EXISTS-TERM-MET ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" exists term met screened" T-LABEL
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o FILTER(EXISTS { ?m <urn:v> ?v FILTER(?m != ?o) FILTER EXISTS { ?m <urn:e> ?v } } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 1 T=
   s" exists native met bare" T-LABEL
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o FILTER(EXISTS { ?m <urn:v> ?v FILTER(?m != ?o) FILTER EXISTS { ?m <urn:a> ?w } } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 0 T=
   s" exists term met joined bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:v> ?v FILTER EXISTS { ?x <urn:e> ?v } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 0 T=
   s" exists minus screens apart" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?v MINUS { SELECT ?v WHERE { ?v <urn:v> ?z FILTER EXISTS { ?x <urn:e> ?z } } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  OFFSET 0)" STR:COUNT-SUB 3 T=
   text s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 2 T=
   s" exists term met past a full level screened" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p0> ?o0 . ?s <urn:p1> ?x1 . ?s <urn:p2> ?x2 . ?s <urn:p3> ?x3 . ?s <urn:p4> ?x4 . ?s <urn:p5> ?x5 . ?s <urn:p6> ?x6 . ?s <urn:p7> ?x7  FILTER EXISTS { ?o0 <urn:v> ?v FILTER EXISTS { ?x <urn:e> ?v } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: q1:str :}
   q1 s" AS t9) AS t9" STR:COUNT-SUB 1 T=
   q1 s"  OFFSET 0)" STR:COUNT-SUB 2 T=
   s" exists term met nested past a full level screened" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p0> ?o0 . ?s <urn:p1> ?x1 . ?s <urn:p2> ?x2 . ?s <urn:p3> ?x3 . ?s <urn:p4> ?x4 . ?s <urn:p5> ?x5 . ?s <urn:p6> ?x6 . ?s <urn:p7> ?x7  FILTER EXISTS { ?o0 <urn:b> ?g FILTER EXISTS { ?g <urn:v> ?v FILTER EXISTS { ?x <urn:e> ?v } } FILTER (!BOUND(?v)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: q3:str :}
   q3 s" AS t10) AS t10" STR:COUNT-SUB 1 T=
   q3 s"  OFFSET 0)" STR:COUNT-SUB 4 T=
   s" exists term met under a gate case screened" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?t OPTIONAL { ?s <urn:p1> ?o0 } FILTER EXISTS { ?o0 <urn:v> ?v FILTER EXISTS { ?x <urn:e> ?v } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: gc:str :}
   gc s" CASE WHEN" STR:COUNT-SUB 1 T=
   gc s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 2 T=
   s" exists term met pulled up under a gate case screened" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?t OPTIONAL { ?s <urn:p1> ?o0 } FILTER EXISTS { ?o0 <urn:b> ?g FILTER EXISTS { ?g <urn:v> ?v FILTER EXISTS { ?x <urn:e> ?v } } FILTER (!BOUND(?v)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: gp:str :}
   gp s" CASE WHEN" STR:COUNT-SUB 1 T=
   gp s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 2 T=
   gp s" AS t3) AS t3" STR:COUNT-SUB 0 T= ;

\ A gated maybe binding under a kept EXISTS: each gate's equality stays in its
\ branch; a nested test reading ?o1 alone screens ?o1's union, not ?m's.
: TEST-EXISTS-KEPT-GATED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists kept gated" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { OPTIONAL { ?o0 <urn:b> ?m } ?m <urn:a> ?o1 } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" IS NOT NULL) AS t5 WHERE t4.v2 = t5.v2 UNION ALL " STR:COUNT-SUB 1 T=
   text s" (t4.v2 IS NULL OR t4.v2 = t5.v2)) AS t5)" STR:COUNT-SUB 1 T=
   text s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 0 T=
   s" exists kept gated: screen the union of ?o1, not the OPTIONAL's" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { OPTIONAL { ?o0 <urn:b> ?m } ?m <urn:a> ?o1 FILTER (EXISTS { ?o1 <urn:b> ?z } || ?o1 = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: nested:str :}
   nested s" WITH t0 AS (SELECT 1) " STR:COUNT-SUB 2 T=
   nested s" CROSS JOIN LATERAL (WITH t0 AS (SELECT 1) SELECT * FROM (" STR:COUNT-SUB 1 T= ;

\ A kept EXISTS's source union meets a maybe outer value not in its arms but
\ in its gates, where an index serves a row that binds it.
: TEST-EXISTS-KEPT-HELD ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists kept held" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?p1 OPTIONAL { { ?p1 <urn:a> ?o1 } UNION { ?o1 <urn:b> ?z1 } } FILTER (EXISTS { ?o1 <urn:a> ?p2 OPTIONAL { { ?p2 <urn:a> ?o2 } UNION { ?o2 <urn:b> ?z2 } } } || ?o1 = <urn:n:1>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" IS NULL OR u." STR:COUNT-SUB 0 T=
   text s" AS t8 WHERE t6.v3 = t8.v3 UNION ALL " STR:COUNT-SUB 1 T=
   text s" AS t8 WHERE t6.v3 IS NULL AND (t6.v3 IS NULL OR t6.v3 = t8.v3)) AS t8 "
   STR:COUNT-SUB 1 T= ;

\ A kept EXISTS's union with an arm no read narrows is looked up in each arm
\ per row of ?o0's triple; one whose arms are all narrowed joins whole.
: TEST-EXISTS-KEPT-OPEN ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" a kept EXISTS holds a union with an open arm and reads a narrowed one once"
   T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { ?m <urn:b> ?x FILTER(?s = <urn:n:1>) } UNION { ?m <urn:b> ?y } ?o0 <urn:a> ?m } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: open:str :}
   open s" AS t2 WHERE t1.v0 = f.id($3) AND t2.v2 = t4.v2 UNION ALL " STR:COUNT-SUB 1 T=
   open s" AS t3 WHERE t3.v2 = t4.v2) AS t5" STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { ?m <urn:b> <urn:n:2> FILTER(?s = <urn:n:1>) } UNION { ?m <urn:b> <urn:n:3> } ?o0 <urn:a> ?m } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: shut:str :}
   shut s" t2.v2 = t4.v2" STR:COUNT-SUB 0 T=
   shut s" t3.v2 = t4.v2" STR:COUNT-SUB 0 T=
   shut s" AS t3) AS t4 CROSS JOIN LATERAL " STR:COUNT-SUB 1 T= ;

\ A kept EXISTS joins whole a union whose arm only a FILTER fixing an outer
\ variable narrows.
: TEST-EXISTS-KEPT-OUTER ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" a kept EXISTS reads once a union whose arm a FILTER on an outer variable fixes"
   T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { ?m <urn:b> ?x FILTER(?s = <urn:n:1>) } UNION { ?m <urn:b> <urn:n:3> } ?o0 <urn:a> ?m } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" t2.v2 = t4.v2" STR:COUNT-SUB 0 T=
   text s" t3.v2 = t4.v2" STR:COUNT-SUB 0 T=
   text s" AS t3) AS t4 CROSS JOIN LATERAL " STR:COUNT-SUB 1 T= ;

\ A sub-SELECT's variable is its own, never given though an outer one shares
\ its name: a kept EXISTS holds a union with such an arm, by FILTER or triple.
: TEST-EXISTS-KEPT-SELECT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" a kept EXISTS holds a union whose sub-SELECT arm names an outer variable"
   T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { SELECT ?m WHERE { ?m <urn:b> ?x OPTIONAL { ?x <urn:c> ?s } FILTER(?s = <urn:n:1>) } } UNION { ?m <urn:b> <urn:n:3> } ?o0 <urn:a> ?m } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: fixed:str :}
   fixed s" AS t14 WHERE t14.v5 = t16.v5 UNION ALL " STR:COUNT-SUB 1 T=
   fixed s" AS t15 WHERE t15.v5 = t16.v5) AS t17" STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { SELECT ?m WHERE { ?m <urn:b> ?s } } UNION { ?m <urn:b> <urn:n:3> } ?o0 <urn:a> ?m } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: bare:str :}
   bare s" AS t4 WHERE t4.v4 = t6.v4 UNION ALL " STR:COUNT-SUB 1 T=
   bare s" AS t5 WHERE t5.v4 = t6.v4) AS t7" STR:COUNT-SUB 1 T= ;

\ A union under a kept EXISTS of a fused VALUES arm and others joins bare.
: TEST-EXISTS-KEPT-FUSED ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists kept fused" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 ?p ?x } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" CROSS JOIN LATERAL (VALUES " STR:COUNT-SUB 1 T=
   text s" u.v IS NOT NULL) AS t5)" STR:COUNT-SUB 1 T= ;

\ A kept EXISTS's union leaves the group's FILTER on an indexed column to the
\ level's WHERE.
: TEST-EXISTS-KEPT-INSIDE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" exists kept inside" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER (EXISTS { ?x <urn:a> ?o1 . ?x <urn:e> ?f1 FILTER (?o1 = <urn:n:0>) } || ?o0 = <urn:n:0>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: inside:str :}
   inside s" AS t3 WHERE t2.v3 = f.id($4)) OR " STR:COUNT-SUB 1 T= ;

\ TESTS? finds a MINUS or an EXISTS call in nested groups and sub-SELECTs.
: TEST-TESTS ( ^ARENA:arena -- )
   {: arena:^ :}
   s" tests filter exists" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b FILTER EXISTS { ?b <urn:p> ?c } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests minus" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b MINUS { ?b <urn:p> ?c } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests optional" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b OPTIONAL { ?b <urn:p> ?c FILTER EXISTS { ?c <urn:p> ?d } } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests union" T-LABEL
   s" SELECT * WHERE { { ?a <urn:p> ?b } UNION { ?a <urn:q> ?b FILTER EXISTS { ?b <urn:p> ?c } } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests bind" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b BIND(EXISTS { ?b <urn:p> ?c } AS ?e) }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests sub-select where" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b { SELECT ?b WHERE { ?b <urn:p> ?c FILTER EXISTS { ?c <urn:p> ?d } } } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests sub-select projection" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b { SELECT ?b (EXISTS { ?b <urn:p> ?c } AS ?e) WHERE { ?b <urn:q> ?d } } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests graph" T-LABEL
   s" SELECT * WHERE { GRAPH ?g { ?a <urn:p> ?b FILTER EXISTS { ?b <urn:p> ?c } } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TTRUE
   s" tests none" T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?b FILTER(?b != <urn:x>) { ?a <urn:q> ?c } UNION { ?a <urn:r> ?c } OPTIONAL { ?a <urn:s> ?d } }"
   arena PARSE-IN dup dup SYNTAX-ROOT @ NODE-B@ TESTS? TFALSE ;

\ The text inside the parentheses the `(` ending opener opens at its first
\ place in text; empty where text holds no opener or leaves them open.
: PARENS-AFTER ( str str -- str )
   {: text:str opener:str :}
   text STR:LEN 0 ?do
      text i opener HOLDS-HERE? if
         i opener STR:LEN + {: start:n :}
         1 start begin {: depth:n p:n :}
            text p BYTE-AT {: b:n :}
            b 0< if s" " unloop exit then
            depth b [char] ( = if 1+ then b [char] ) = if 1- then {: d:n :}
            d 0= if text start p start - STR:SLICE unloop exit then
            d p 1+
         again
      then
   loop s" " ;

\ The text that opens a screened union's subquery.
: SCREEN-TEXT ( -- str ) s" WITH t0 AS (SELECT 1)" ;

\ How many screens the parentheses opener opens in text hold, -1 where
\ PARENS-AFTER finds none.
: SCREENS-IN ( str str -- n )
   PARENS-AFTER {: body:str :}
   body STR:LEN 0= if -1 exit then body SCREEN-TEXT STR:COUNT-SUB ;

\ An EXISTS whose group holds one is kept, not semi-joined, inside a kept one:
\ it ends OFFSET 0, and its arms meet the outer row.
: TEST-TESTED-EDGE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" tested edge" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER NOT EXISTS { ?o0 <urn:a> ?x . FILTER EXISTS { ?x <urn:a> ?y FILTER (EXISTS { ?y <urn:a> ?w FILTER (?w = <urn:n:7>) } || ?y = <urn:n:1>) } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" WHERE u.s = t2.v2 AND u.o IS NOT NULL UNION ALL " STR:COUNT-SUB 1 T=
   s" a tested EXISTS in a kept one ends OFFSET 0, its arms meet the outer row" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?o2 FILTER (EXISTS { ?o2 <urn:a> ?o3 } || ?o2 = <urn:n:1>) } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WHERE EXISTS (" PARENS-AFTER {: level:str :}
   level s"  OFFSET 0" STR:ENDS-WITH? TTRUE
   level s" SELECT 1 FROM (WITH t0 AS (SELECT 1) SELECT * FROM (" PARENS-AFTER
   s" WHERE u.s = t2.v2 AND " STR:COUNT-SUB 2 T= ;

\ A tested EXISTS one of whose screened unions meets only another is pulled up:
\ kept, each outer row would read all of that union.
: TEST-TESTED-UNMET ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" a tested EXISTS with a union meeting only another is pulled up" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?o1 . ?o1 <urn:a> ?o2 FILTER (EXISTS { ?o2 <urn:a> ?o3 } || ?o2 = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WHERE EXISTS (" PARENS-AFTER {: level:str :}
   level s"  OFFSET 0" STR:ENDS-WITH? TFALSE
   \ Its two unions are screened, apart from those of the EXISTS it nests.
   level SCREEN-TEXT STR:COUNT-SUB level s" WHERE (EXISTS (" SCREENS-IN -
   2 T= ;

\ A tested EXISTS whose screened union meets the row only through a variable
\ its arms bind, not a column, is kept: it ends OFFSET 0.
: TEST-TESTED-MET ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" a tested EXISTS whose union's arms meet the row is kept" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?o0 WHERE { <urn:n:5> <urn:a> ?o0 FILTER EXISTS { { ?o0 <urn:a> ?o1 } UNION { ?o1 <urn:b> ?o0 } FILTER (EXISTS { { ?o1 <urn:a> ?o2 } UNION { ?o2 <urn:b> ?o1 } } || ?o1 = <urn:n:1>) FILTER (EXISTS { ?o1 <urn:b> ?y1 } || ?o1 = <urn:n:2>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WHERE EXISTS (" PARENS-AFTER
   s"  OFFSET 0" STR:ENDS-WITH? TTRUE ;

\ A SubPlan FILTER leaves bare t11, a union of its EXISTS body it does not read;
\ an OPTIONAL's, reading only ?y from before the union t10 it looks up, sits in
\ the lookup's WHERE and screens no union.
: TEST-SCREEN-READS ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" a SubPlan FILTER screens only the unions it reads" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { VALUES ?s { <urn:n:1265> <urn:n:799> <urn:n:1637> <urn:n:754> } ?s <urn:a> ?o . FILTER(EXISTS { { SELECT (?v1 AS ?v5) ?v2 WHERE { ?v2 <urn:b> ?v1 { <urn:n:1898> <urn:a> ?v2 } UNION { ?v4 <urn:a> ?v2 } } } ?v6 <urn:b> ?v2 . FILTER(!EXISTS { { BIND(<urn:n:1486> AS ?v7) } UNION { ?v9 <urn:a> ?v2 . ?v9 <urn:b> ?v7 } { SELECT DISTINCT ?v7 WHERE { ?v10 <urn:e> ?v7 } } ?v2 <urn:b> ?v11 . } || ?v6 = <urn:n:361>) } && ?o IN (<urn:n:1486>, <urn:n:28>)) MINUS { ?s <urn:b> ?v14 . } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS t8) AS t8" STR:COUNT-SUB 1 T=
   text s" AS t11) AS t11" STR:COUNT-SUB 0 T=
   text s" AS t13) AS t13" STR:COUNT-SUB 1 T=
   text s" AS t14) AS t14" STR:COUNT-SUB 1 T=
   text s" AS t15) AS t15" STR:COUNT-SUB 1 T=
   text s" AS t19) AS t19" STR:COUNT-SUB 1 T=
   s" an OPTIONAL's SubPlan FILTER is in its lookup's WHERE, its union bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { { ?o0 <urn:a> ?y } UNION { ?y <urn:b> ?o0 } OPTIONAL { { ?y <urn:c> ?x } UNION { ?x <urn:d> ?y } FILTER (EXISTS { ?y <urn:e> ?w } || ?y = <urn:n:1>) } FILTER (!BOUND(?x)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: looked:str :}
   looked s" LEFT JOIN LATERAL (SELECT t10.* FROM (SELECT t13.v3 AS v3 FROM (SELECT t11.v3 AS v3 FROM (SELECT u.s AS v2, " STR:COUNT-SUB 1 T=
   looked s" ) AS t13) AS t10 WHERE (EXISTS (" STR:COUNT-SUB 1 T=
   \ A semi-joined EXISTS holds no SubPlan: ?x's t5 stays bare, ?y's t8 not.
   s" a row test screens only the unions its SubPlan reads" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?m . { ?m <urn:a> ?x } UNION { ?x <urn:b> ?m } { ?m <urn:a> ?y } UNION { ?y <urn:b> ?m } FILTER EXISTS { ?x <urn:a> ?z } FILTER (EXISTS { ?y <urn:a> ?w } || ?y = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS t5) AS t5" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" AS t8) AS t8" STR:COUNT-SUB 1 T=
   \ The group's union t8, compiled again with ?m pinned, keeps its screen.
   s" a looked-up group's tested union keeps its screen" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { { ?m <urn:a> ?x } UNION { ?x <urn:b> ?m } FILTER (?x != <urn:n:2>) } FILTER (EXISTS { ?x <urn:a> ?w } || ?x = <urn:n:3>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 3 T= ;

\ An ON's SubPlan screens the OPTIONAL union t6 it reads; t7 is read by index.
\ Only the ON applies the OPTIONAL's FILTER: no copy tests ?e as NULL::jsonb.
: TEST-SCREEN-ON ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" an ON's SubPlan screens the OPTIONAL union it reads" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (?e = ?d) OPTIONAL { ?d <urn:c> ?h . { ?h <urn:c> ?g } UNION { ?h <urn:d> ?g } FILTER (EXISTS { ?g <urn:a> ?w } || ?g = ?e) } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" AS t6) AS t6" STR:COUNT-SUB 1 T=
   text s" AS t7) AS t7" STR:COUNT-SUB 1 T=
   text s" NULL::jsonb" STR:COUNT-SUB 0 T= ;

\ A SubPlan condition whose reads cannot be told screens every union in reach.
: TEST-SCREEN-UNTOLD ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" an EXISTS that is a call's argument screens every union" T-LABEL
   s" SELECT * WHERE { VALUES ?s { <urn:n:1265> <urn:n:799> <urn:n:1637> <urn:n:754> } ?s <urn:a> ?o . FILTER(EXISTS { { SELECT (?v1 AS ?v5) ?v2 WHERE { ?v2 <urn:b> ?v1 { <urn:n:1898> <urn:a> ?v2 } UNION { ?v4 <urn:a> ?v2 } } } ?v6 <urn:b> ?v2 . FILTER(COALESCE(EXISTS { ?v2 <urn:b> ?v11 }, false) || ?v6 = <urn:n:361>) } && ?o IN (<urn:n:1486>, <urn:n:28>)) MINUS { ?s <urn:b> ?v14 . } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 4 T=
   s" a SubPlan FILTER reading only outer variables screens every union" T-LABEL
   s" SELECT * WHERE { VALUES ?s { <urn:n:1265> <urn:n:799> <urn:n:1637> <urn:n:754> } ?s <urn:a> ?o . FILTER(EXISTS { { SELECT (?v1 AS ?v5) ?v2 WHERE { ?v2 <urn:b> ?v1 { <urn:n:1898> <urn:a> ?v2 } UNION { ?v4 <urn:a> ?v2 } } } ?v6 <urn:b> ?v2 . FILTER(EXISTS { ?s <urn:b> ?w } || ?s = <urn:n:361>) } && ?o IN (<urn:n:1486>, <urn:n:28>)) MINUS { ?s <urn:b> ?v14 . } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 4 T=
   s" a FILTER reading a SubPlan BIND screens every union" T-LABEL
   s" SELECT * WHERE { VALUES ?s { <urn:n:1265> <urn:n:799> <urn:n:1637> <urn:n:754> } ?s <urn:a> ?o . FILTER(EXISTS { { SELECT (?v1 AS ?v5) ?v2 WHERE { ?v2 <urn:b> ?v1 { <urn:n:1898> <urn:a> ?v2 } UNION { ?v4 <urn:a> ?v2 } } } ?v6 <urn:b> ?v2 . BIND(EXISTS { ?v2 <urn:b> ?w } AS ?f) FILTER(?f || ?v6 = <urn:n:361>) } && ?o IN (<urn:n:1486>, <urn:n:28>)) MINUS { ?s <urn:b> ?v14 . } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 4 T= ;

\ A SubPlan condition reading only a kept table (a CTE read twice, a walk's
\ DISTINCT or OFFSET 0 seed, a fence, a grouped sub-SELECT) fills no screen.
: TEST-SCREEN-KEPT ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" a SubPlan reading only a walk read twice leaves t5 bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (?e = ?d) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: q1:str :}
   q1 SCREEN-TEXT STR:COUNT-SUB 1 T=
   q1 s" AS t5 CROSS JOIN LATERAL (WITH t0 AS (SELECT 1) SELECT * FROM (" STR:COUNT-SUB 1 T=
   s" a SubPlan reading only a walk's OFFSET 0 seed leaves t12 bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER EXISTS { { ?o <urn:a> ?x } UNION { ?o <urn:d> ?x } . ?m <urn:a>+ ?z . ?o <urn:b> ?z FILTER (EXISTS { ?m <urn:a> ?w } || ?m = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: q3:str :}
   q3 SCREEN-TEXT STR:COUNT-SUB 2 T=
   q3 s" AS t12) AS t12" STR:COUNT-SUB 0 T=
   s" a SubPlan reading only a walk's DISTINCT seed leaves its union t5 bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER EXISTS { { ?o <urn:a> ?z } UNION { ?o <urn:d> ?z } . ?m <urn:a>+ ?z FILTER (EXISTS { ?z <urn:a> ?w } || ?z = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: seed:str :}
   seed SCREEN-TEXT STR:COUNT-SUB 1 T=
   seed s" AS t5) AS t5" STR:COUNT-SUB 0 T=
   s" a union under a walk's wider solutions is screened where a test before the walk reads it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER EXISTS { { ?o <urn:a> ?z } UNION { ?o <urn:d> ?z } . ?z <urn:b> ?d . ?m <urn:a>+ ?z FILTER (?m != ?d) FILTER (EXISTS { ?z <urn:a> ?w } || ?z = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: wide:str :}
   wide s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT t2.v2 AS v2 FROM (SELECT u.s AS v1, u.o AS v2 FROM f.a AS u WHERE u.s = t1.v1"
   STR:COUNT-SUB 1 T=
   wide s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   s" a SubPlan reading only a fenced table leaves the UNION t6 bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?o1 . { ?o0 <urn:a> ?x } UNION { ?o0 <urn:d> ?x } FILTER (?o1 != <urn:n:0>) FILTER (EXISTS { ?o1 <urn:a> ?w } || ?o1 = <urn:n:2>) } || ?o0 = <urn:n:0>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: fence:str :}
   fence SCREEN-TEXT STR:COUNT-SUB 1 T=
   fence s" AS t6) AS t6" STR:COUNT-SUB 0 T=
   s" a SubPlan reading only a grouped sub-SELECT leaves the UNION t10 bare" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { { SELECT ?y (COUNT(*) AS ?n) WHERE { { ?y <urn:a> ?z } UNION { ?y <urn:b> ?z } } GROUP BY ?y } { ?o0 <urn:c> ?w } UNION { ?o0 <urn:d> ?w } FILTER (EXISTS { ?y <urn:e> ?q } || ?y = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: grouped:str :}
   grouped SCREEN-TEXT STR:COUNT-SUB 1 T=
   grouped s" AS t10) AS t10" STR:COUNT-SUB 0 T= ;

\ In an EXISTS or MINUS body, a union read by index, or pulled up into a WHERE
\ holding a SubPlan, is screened, but in a walk's steps, a node table or a
\ screened union's arms; a MINUS's meet stays outside.
: TEST-SCREENS ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" no screen in a walk's steps" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:b>/<urn:a>* ?o FILTER (EXISTS { ?o <urn:a> ?w } || ?o = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" w AS (" SCREENS-IN 0 T=
   s" no screen on a whole union with no nested test, but on one read by index" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:b>/<urn:a>* ?o } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: whole:str :}
   whole SCREEN-TEXT STR:COUNT-SUB 1 T=
   whole s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS v1, u.o AS v2 FROM f.b AS u WHERE u.s = "
   STR:COUNT-SUB 1 T=
   s" no screen on a looked-up union whose ON's nested test reads the row" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?y OPTIONAL { { ?y <urn:a> ?t } UNION { ?y <urn:b> ?u } FILTER (EXISTS { ?y <urn:a> ?w } || ?y = <urn:n:2>) } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" LEFT JOIN LATERAL (SELECT t6.* FROM (SELECT t9.v3 AS v3, t9.v4 AS v4 FROM (SELECT t7.v3 AS v3, NULL::bigint AS v4 FROM (SELECT u.s AS v2, " STR:COUNT-SUB 1 T=
   text s" ) AS t9) AS t6 WHERE (EXISTS (" STR:COUNT-SUB 1 T=
   s" no screen on a looked-up union with no nested test, but on the lead read by index" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?y OPTIONAL { { ?y <urn:a> ?t } UNION { ?y <urn:b> ?u } } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: table:str :}
   table SCREEN-TEXT STR:COUNT-SUB 1 T=
   table s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS v1, u.o AS v2 FROM f.a AS u WHERE u.s = "
   STR:COUNT-SUB 1 T=
   s" no screen on an OPTIONAL union its group's test settles past" T-LABEL
   s" SELECT ?s WHERE { FILTER (EXISTS { ?q <urn:a> ?w2 OPTIONAL { { ?w2 <urn:a> ?t } UNION { ?w2 <urn:b> ?u } } FILTER (EXISTS { ?w2 <urn:a> ?w } || ?w2 = <urn:n:2>) } || false) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" (WITH t0 AS (SELECT 1) SELECT FROM t" STR:COUNT-SUB 0 T=
   \ The same query: the lead is screened, and its test written once beside
   \ the outer FILTER's, in none of the OPTIONAL's branches.
   s" screen a lead union its group's test settles past the OPTIONAL" T-LABEL
   sql VEC:BYTES {: lead:str :}
   lead s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS v0, "
   STR:COUNT-SUB 1 T=
   lead s" WHERE (EXISTS (" STR:COUNT-SUB 2 T=
   s" no screen on a looked-up union with no nested test" T-LABEL
   s" SELECT ?s WHERE { FILTER (EXISTS { ?q <urn:a> ?w2 OPTIONAL { { ?w2 <urn:a> ?t } UNION { ?w2 <urn:b> ?u } } } || false) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1)" STR:COUNT-SUB 0 T=
   s" no screen in a node table" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?q <urn:a>* ?o FILTER (EXISTS { ?o <urn:a> ?w } || ?o = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS k FROM (" SCREENS-IN 0 T=
   s" no screen on a node table with no nested test" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?q <urn:a>* ?o } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1)" STR:COUNT-SUB 0 T=
   s" screen a walk's answer" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a>* ?o FILTER (EXISTS { ?o <urn:a> ?w } || ?o = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" SELECT 1 FROM (WITH t0 AS (SELECT 1) SELECT e AS " STR:COUNT-SUB 1 T=
   s" no screen on a walk's answer with no nested test" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a>* ?o } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WITH t0 AS (SELECT 1)" STR:COUNT-SUB 0 T=
   s" no screen on a walk's answer a hashed IN tests; its EXISTS stays kept" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?x . ?x <urn:a>* <urn:n:3> FILTER (EXISTS { ?x <urn:b> ?w } || ?x = <urn:n:2>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: tested:str :}
   tested s" ) IN (" SCREENS-IN 0 T=
   tested s" WHERE EXISTS (" PARENS-AFTER s"  OFFSET 0" STR:ENDS-WITH? TTRUE
   s" no screen on a walk's answer each solution joins by LATERAL" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (?e = ?d) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS t5 CROSS JOIN LATERAL (" SCREENS-IN 0 T=
   s" a walk whose answer a nested test reads walks from each solution" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (EXISTS { ?e <urn:a> ?w } || ?e = ?d) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   s" screen a semi answer its own nested test reaches" T-LABEL
   s" SELECT DISTINCT ?s WHERE { ?s <urn:a> ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (EXISTS { ?e <urn:a> ?w } || ?e = ?d) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" WHERE EXISTS (SELECT 1 FROM (" PARENS-AFTER
   SCREEN-TEXT STR:STARTS-WITH? TTRUE
   s" no screen in a walk's steps or its level union" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 (<urn:a>|<urn:d>)* ?m { ?m <urn:a> ?t } UNION { ?m <urn:b> ?t } FILTER (EXISTS { ?m <urn:a> ?w } || ?m = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" w AS (" SCREENS-IN 0 T=
   \ The test reads ?m from the walk's answer t10, not from the level union.
   text s" AS t10 CROSS JOIN LATERAL (" SCREENS-IN 0 T=
   s" screen the union a branch's test reads, not the union of branches" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?y { { ?y <urn:a> ?t } UNION { ?y <urn:d> ?t } FILTER (EXISTS { ?t <urn:b> ?u } || ?t = <urn:n:2>) } UNION { ?y <urn:d> ?t } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT t"
   STR:COUNT-SUB 1 T=
   s" screen a union in a sub-SELECT for the test around it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { SELECT ?o0 ?o1 WHERE { ?o0 <urn:a> ?o1 } } FILTER (EXISTS { { SELECT ?o1 ?o2 WHERE { ?o1 <urn:a> ?o2 } } FILTER (EXISTS { ?o2 <urn:a> ?o3 } || ?o2 = <urn:n:1>) } || ?o1 = <urn:n:1>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: around:str :}
   around SCREEN-TEXT STR:COUNT-SUB 3 T=
   around s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS "
   STR:COUNT-SUB 3 T=
   s" no screen on a sub-SELECT's union at the statement's top" T-LABEL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:a> ?o FILTER (EXISTS { ?o <urn:a> ?z } || ?o = <urn:n:1>) } } }"
   store sql HEAVY-COMPILE drop TTRUE
   \ The one screen is the EXISTS's union its index reads.
   sql VEC:BYTES s" (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS "
   STR:COUNT-SUB 1 T=
   s" screen a semi EXISTS's union holding a nested test" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?x FILTER (EXISTS { ?x <urn:a> ?y } || ?x = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES
   s" EXISTS (SELECT 1 FROM (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS "
   STR:COUNT-SUB 2 T=
   s" no screen on a semi EXISTS's union holding an uncorrelated test" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?x FILTER (EXISTS { ?z <urn:a> ?y } || ?x = <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 0 T=
   s" screen only the sub-SELECT union a nested test reads beside an OPTIONAL" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { OPTIONAL { ?o0 <urn:b> ?m1 } { SELECT ?m1 ?o1 WHERE { ?m1 <urn:a> ?o1 } } FILTER (EXISTS { OPTIONAL { ?o1 <urn:b> ?m2 } { SELECT ?m2 ?o2 WHERE { ?m2 <urn:a> ?o2 } } } || ?o1 = <urn:n:1>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   \ The test reads ?o1 from the outer sub-SELECT's union; no test reads the
   \ inner one's or either OPTIONAL's.
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 1 T=
   s" screen a looked-up OPTIONAL's union its nested test reaches" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?y OPTIONAL { ?y <urn:b> ?m { ?m <urn:a> ?t } UNION { ?m <urn:d> ?t } FILTER (EXISTS { ?t <urn:a> ?w } || ?t = <urn:n:2>) } } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: nested:str :}
   nested s" ) AS t9) AS t9 CROSS JOIN LATERAL ("
   PARENS-AFTER SCREEN-TEXT STR:STARTS-WITH? TTRUE
   nested s" ) AS t12) AS t12) AS t8 WHERE (EXISTS (" STR:COUNT-SUB 1 T=
   s" screen a sub-SELECT's union a projected test reaches" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { { SELECT ?o0 (EXISTS { ?t <urn:a> ?w } AS ?e) WHERE { { ?o0 <urn:a> ?t } UNION { ?o0 <urn:d> ?t } } } FILTER (?e || ?o0 = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS v6 FROM (" PARENS-AFTER
   SCREEN-TEXT STR:STARTS-WITH? TTRUE
   s" no screen on a walk's plain UNION" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a>? ?o FILTER (EXISTS { ?o <urn:a> ?w } || ?o = <urn:n:2>) } || ?o0 = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: plain:str :}
   plain s"  UNION SELECT k FROM " STR:COUNT-SUB 1 T=
   plain s" SELECT 1 FROM (SELECT e AS " STR:COUNT-SUB 1 T=
   s" G-3: a screen on each level but the innermost, none on the top union" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: g3:^ :}
   s" test/sparql/corpus/G-3.rq" g3 FS:READ-FILE+ TTRUE
   g3 VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: g:str :}
   g SCREEN-TEXT STR:COUNT-SUB 2 T=
   g s" WHERE (EXISTS (SELECT 1 FROM (WITH t0 AS (SELECT 1) SELECT * FROM ("
   STR:COUNT-SUB 2 T=
   g s"  AS t7 WHERE (EXISTS (" SCREENS-IN 0 T=
   g s" SELECT t1.v0 AS v0 FROM (SELECT u.s AS v0, " STR:COUNT-SUB 1 T=
   s" a screen on each MINUS level but the innermost, its meet outside" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 MINUS { ?o0 <urn:a> ?o1 MINUS { ?o1 <urn:a> ?o2 MINUS { ?o2 <urn:a> ?o3 } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: m:str :}
   m SCREEN-TEXT STR:COUNT-SUB 2 T=
   m s" ) AS t1 WHERE NOT EXISTS (SELECT 1 FROM (WITH t0 AS (SELECT 1) SELECT * FROM ("
   STR:COUNT-SUB 1 T=
   m s" ) AS t2) AS t2 WHERE t2.v1 = t1.v1 AND NOT EXISTS (SELECT 1 FROM (WITH t0 AS (SELECT 1) SELECT * FROM ("
   STR:COUNT-SUB 1 T=
   m s" ) AS t3) AS t3 WHERE t3.v2 = t2.v2 AND NOT EXISTS (" STR:COUNT-SUB 1 T=
   m s" WHERE t3.v2 = t2.v2 AND NOT EXISTS (" SCREENS-IN 0 T= ;

\ A kept union whose arms an index reads from the outer row is fenced by
\ OFFSET 0 against a FILTER of its group, else screened at any level.
: TEST-PROBED-FENCE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" a union its arms read by index is fenced, its FILTERs outside" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?o1 . ?o0 <urn:e> ?f1 FILTER (?o1 = <urn:n:0>) } || ?o0 = <urn:n:0>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (SELECT 1 FROM (" PARENS-AFTER {: fence:str :}
   fence s" SELECT * FROM (SELECT u.s AS v1, u.o AS v2 FROM f.a AS u "
   STR:STARTS-WITH? TTRUE
   fence s"  OFFSET 0" STR:ENDS-WITH? TTRUE
   fence s" SELECT * FROM (" PARENS-AFTER s" u.o = " STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" .v2 = f.id($4)) OR " STR:COUNT-SUB 1 T=
   s" a union its arms read by index is screened, untested" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o FILTER (EXISTS { ?o <urn:a> ?x } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (SELECT 1 FROM (" PARENS-AFTER {: screen:str :}
   screen SCREEN-TEXT STR:STARTS-WITH? TTRUE
   screen s"  OFFSET 0)" STR:COUNT-SUB 0 T=
   s" a union its arms read by index is fenced from a FILTER reading an outer variable" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:b> ?o FILTER(EXISTS { ?x <urn:a> ?k . ?x (<urn:a>|<urn:b>)/<urn:b> ?o . FILTER(STRLEN(CONCAT(STR(?k), STR(?o))) > 100) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT * FROM " PARENS-AFTER {: outer:str :}
   outer s"  FROM f.a AS u " STR:COUNT-SUB 1 T=
   outer s"  OFFSET 0" STR:ENDS-WITH? TTRUE
   outer s" sparql.strlen(" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" sparql.strlen(" STR:COUNT-SUB 1 T=
   s" a union its arms read by index is fenced from a FILTER reading an OPTIONAL's variable" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o OPTIONAL { ?s <urn:a> ?f } FILTER (EXISTS { ?o <urn:a> ?k FILTER (STRLEN(STR(?k)) > STRLEN(STR(?f))) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (SELECT 1 FROM (" PARENS-AFTER {: opt:str :}
   opt s"  OFFSET 0" STR:ENDS-WITH? TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 0 T=
   s" a union its arms read by index is fenced from an = of an OPTIONAL's variable" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o OPTIONAL { ?s <urn:a> ?f } FILTER (EXISTS { ?o <urn:a> ?k FILTER (?k = ?f) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (SELECT 1 FROM (" PARENS-AFTER {: eq:str :}
   eq s"  OFFSET 0" STR:ENDS-WITH? TTRUE
   sql VEC:BYTES SCREEN-TEXT STR:COUNT-SUB 0 T=
   s" a union its arms read by index stays screened from a FILTER reading a later item" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?o OPTIONAL { ?s <urn:a> ?f } FILTER (EXISTS { ?o <urn:a> ?k . ?k <urn:b> ?f FILTER (STRLEN(STR(?k)) > STRLEN(STR(?f))) } || ?o = <urn:n:1>) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" EXISTS (SELECT 1 FROM (" PARENS-AFTER {: later:str :}
   later SCREEN-TEXT STR:STARTS-WITH? TTRUE
   later s"  OFFSET 0" STR:ENDS-WITH? TFALSE ;

\ A screened MINUS level's union a sibling's column meets meets it in its arms;
\ the sibling's union meets the outer row outside its own arms.
: TEST-MINUS-SIBLING ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" a screened MINUS level's union meets its sibling in its arms" T-LABEL
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o MINUS { ?o <urn:a> ?m . ?m <urn:v> ?v FILTER EXISTS { ?x <urn:e> ?v } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" CROSS JOIN LATERAL (" PARENS-AFTER {: arms:str :}
   arms s" FROM f.b AS u WHERE u.s = " STR:COUNT-SUB 1 T=
   arms s" u.s = " STR:COUNT-SUB 2 T=
   text s" f.a AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM f.q AS u WHERE u.p = f.id("
   STR:COUNT-SUB 1 T=
   \ The meets between tables name their aliases' numbers.
   text s" t6.v2 = t7.v2" STR:COUNT-SUB 0 T=
   text s" ) AS t7 WHERE t6.v1 = t5.v1 AND EXISTS (" STR:COUNT-SUB 1 T= ;

\ An OPTIONAL two deep in a sibling after an OPTIONAL with a BIND: lower marks
\ carried to the sibling hold the outer BIND's read of ?x7: its scans keep it.
: TEST-SIBLING-NEST ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" sibling nest" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?x0 ?c1 WHERE { ?x0 <urn:a> ?x1 OPTIONAL { ?x1 <urn:a> ?x2 OPTIONAL { ?x2 <urn:a> ?x3 BIND(COALESCE(?x3, 0) AS ?b3) } OPTIONAL { ?x2 <urn:a> ?x4 OPTIONAL { ?x4 <urn:a> ?x5 OPTIONAL { ?x5 <urn:z> ?x7 . ?x5 <urn:a> ?x6 } } ?x4 <urn:a> ?x8 } BIND(COALESCE(?x7, 0) AS ?c1) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES
   s" WITH t3 AS NOT MATERIALIZED (SELECT t2.s AS v6, t2.o AS v7 FROM f.q AS t2 WHERE t2.p = f.id($2) AND t2.s IS NOT NULL AND t2.o IS NOT NULL),t9 AS MATERIALIZED (SELECT t8.v2 AS v2, t8.v5 AS v5, t6.v7 AS v7 FROM (SELECT u.s AS v2, u.o AS v5 FROM f.a AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM f.q AS u WHERE u.p = f.id($1) AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t8 LEFT JOIN ((SELECT u.s AS v5, u.o AS v6 FROM f.a AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM f.q AS u WHERE u.p = f.id($1) AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t7 LEFT JOIN (SELECT t4.* FROM t3 AS t4 CROSS JOIN f.a AS u WHERE t4.v6 = u.s AND u.o IS NOT NULL UNION ALL SELECT t5.* FROM t3 AS t5 CROSS JOIN f.q AS u WHERE u.p = f.id($1) AND t5.v6 = u.s AND u.o IS NOT NULL) AS t6 ON t7.v6 = t6.v6) ON t8.v5 = t7.v5) SELECT $4||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(54+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),16777216) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($5,f.term(t16.v0),$6,COALESCE(f.term(t16.v10_0),f.number_term(t16.v10_1))))::text AS b FROM (SELECT t15.v0 AS v0, t14.v10_0 AS v10_0, t14.v10_1 AS v10_1 FROM (SELECT u.s AS v0, u.o AS v1 FROM f.a AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM f.q AS u WHERE u.p = f.id($1) AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t15 LEFT JOIN ((SELECT u.s AS v1, u.o AS v2 FROM f.a AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM f.q AS u WHERE u.p = f.id($1) AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t13 LEFT JOIN (SELECT u.s AS v2, u.o AS v3 FROM f.a AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM f.q AS u WHERE u.p = f.id($1) AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t1 ON t13.v2 = t1.v2 LEFT JOIN (SELECT t10.* FROM t9 AS t10 CROSS JOIN f.a AS u WHERE t10.v5 = u.s AND u.o IS NOT NULL UNION ALL SELECT t11.* FROM t9 AS t11 CROSS JOIN f.q AS u WHERE u.p = f.id($1) AND t11.v5 = u.s AND u.o IS NOT NULL) AS t12 ON t13.v2 = t12.v2 CROSS JOIN LATERAL (SELECT (CASE WHEN (t12.v7 IS NOT NULL) THEN t12.v7 ELSE NULL END) AS v10_0, (CASE WHEN (t12.v7 IS NOT NULL) THEN NULL ELSE f.number($3) END) AS v10_1) AS t14) ON t15.v1 = t13.v1) AS t16 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

\ A MINUS group is never planned for its first row: its union meets an earlier
\ table's binding in WHERE, by no LATERAL.
: TEST-MINUS-MEET ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" minus meet" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 MINUS { GRAPH <urn:n:1> { ?o0 <urn:a> ?o1 } ?o1 <urn:a> <urn:n:5> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" LATERAL" STR:COUNT-SUB 0 T=
   text s"  AS t3 WHERE t2.o = t3.v2 AND " STR:COUNT-SUB 1 T= ;

\ A MINUS group's walk is seeded from the outer row it meets, inside the NOT
\ EXISTS, as an EXISTS's is, not from every row of the group's items.
: TEST-MINUS-WALK ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" minus walk" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 MINUS { ?o0 <urn:a> ?m . ?m <urn:a>+ ?o1 FILTER (?o1 != <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" NOT EXISTS (SELECT 1 FROM (SELECT t4.v2 AS v2, t7.v3 AS v3 FROM (SELECT DISTINCT t2.v2 AS v2 FROM " STR:COUNT-SUB 1 T=
   text s" u.s = t1.v1" STR:COUNT-SUB 0 T=
   text s"  AS t2 WHERE t2.v1 = t1.v1" STR:COUNT-SUB 1 T=
   text s" ) AS t4 CROSS JOIN LATERAL (WITH RECURSIVE t3w AS (" STR:COUNT-SUB 1 T=
   text s" OFFSET 0) AS t2 WHERE" STR:COUNT-SUB 0 T= ;

\ From a given value such a path answers that value, which no node need be.
: TEST-MINUS-ZERO ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" minus zero" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT ?o WHERE { VALUES ?o { <urn:zzz> <urn:n:1> } MINUS { ?o <urn:a>* ?m } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" t1.v0 AS k" STR:COUNT-SUB 0 T= ;

\ Sources of predicates urn:a, urn:b and urn:c, each with `rows` F t.r and
\ c c1, d d1 for urn:a and urn:b, d2 for urn:c; urn:c's o may be NULL.
: ONE-WHERE-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"c1\", \"scope\": \"d1\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\", \"scope\": \"d1\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\", \"scope\": \"d2\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A count over sources whose conditions start alike tests that condition
\ once, in the WHERE, and the rest of each in the sum per row.
: TEST-ONE-WHERE ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" one where scan" T-LABEL
   ONE-WHERE-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o }" store sql
   HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" u.c1" STR:COUNT-SUB 1 T=
   text s" sum(CASE WHEN u.d1 THEN 2 ELSE 0 END + " STR:COUNT-SUB 1 T=
   text s" WHERE (u.c1 AND (u.d1 OR " STR:COUNT-SUB 1 T=
   text s" FILTER" STR:COUNT-SUB 0 T=
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s ?p <urn:k> } GROUP BY ?s"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: rest:str :}
   rest s" u.c1" STR:COUNT-SUB 1 T=
   rest s" sum(CASE WHEN u.d1 AND u.o = t.id(" STR:COUNT-SUB 1 T=
   rest s" WHERE (u.c1 AND (u.d1 AND u.o = t.id(" STR:COUNT-SUB 1 T= ;

\ A count of a variable adds the sources that bind it always to a plain
\ count; an expression, and the others, keep the operand's null test.
: TEST-OPERAND-SCAN ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" operand scan" T-LABEL
   ONE-WHERE-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT (COUNT(?x) AS ?n) WHERE { { ?s ?p ?x } UNION { ?s ?q ?o } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" sum(CASE WHEN u.d1 THEN 2 ELSE 0 END + " STR:COUNT-SUB 1 T=
   text s" (t.id(NULL::jsonb)) IS NOT NULL THEN 2 " STR:COUNT-SUB 1 T=
   s" SELECT (COUNT(STR(?o)) AS ?n) WHERE { ?s ?p ?o }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" (sparql.str(t.term(u.o))) IS NOT NULL THEN 2 "
   STR:COUNT-SUB 1 T= ;

\ Sources of predicates urn:a and urn:b, both with `rows` F t.r where c1.
: ONE-FROM-ROWS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"c1\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ A count over sources of one `rows` FROM item scans it once; its sum tests
\ per row only what the WHERE does not hold.
: TEST-ONE-FROM-ROWS ( ^ARENA:arena ^VEC:vector<u8> -- )
   {: arena:^ sql:^ :}
   s" one from rows scan" T-LABEL
   ONE-FROM-ROWS-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o }" store sql
   HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" FROM t.r AS u WHERE (u.c1)" STR:COUNT-SUB 1 T=
   text s" t.r AS u" STR:COUNT-SUB 1 T=
   s" SELECT (COUNT(*) AS ?n) WHERE { <urn:k> ?p <urn:k> }" store sql
   HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: keyed:str :}
   keyed s" sum(2) AS a0 " STR:COUNT-SUB 1 T=
   keyed s" WHERE u.c1 AND u.s = t.id($2) AND u.o = t.id($2) OFFSET 0) AS u WHERE (u.s = t.id($2) AND (u.o = t.id($2)))"
   STR:COUNT-SUB 1 T=
   keyed s" CASE" STR:COUNT-SUB 0 T=
   s" SELECT (COUNT(STR(?o)) AS ?n) WHERE { ?s ?p ?o }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES
   s" sum(CASE WHEN (sparql.str(t.term(u.o))) IS NOT NULL THEN 2 ELSE 0 END)"
   STR:COUNT-SUB 1 T= ;

\ Keys read from one column under shapes of two roots never share a scan.
: TEST-ROOT-SCANS ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" root scans" T-LABEL
   s" SELECT ?x (COUNT(*) AS ?n) WHERE { { ?x ?p ?o } UNION { ?s ?q ?x } } GROUP BY ?x"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" knowledge.sparql_number_term(u.id)" STR:COUNT-SUB
   2 T= ;

\ A count per predicate, a constant in each source, scans each FROM item
\ once; a GROUP BY on a variable no pattern binds unpivots no source.
: TEST-CONSTANT-SCANS ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" constant scans" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" knowledge.sparql_fact AS u" STR:COUNT-SUB 1 T=
   text s" AS x(ok, " STR:COUNT-SUB 0 T<>
   s" unbound key scans" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" AS x(ok, " STR:COUNT-SUB 0 T= ;

\ A count per named graph counts each graph's sources by FROM item, one
\ scan each, never over a derived union of those sources.
: TEST-GRAPH-SCANS ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" graph scans" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" knowledge.sparql_fact_latest AS u" STR:COUNT-SUB 1 T=
   text s" knowledge.sparql_fact_history AS u" STR:COUNT-SUB 1 T= ;

\ A sum per named graph groups each graph's rows on their own, by the
\ graph's constant.
: TEST-GRAPH-SUMS ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" graph sums" T-LABEL
   s" SELECT ?g (SUM(?o) AS ?n) WHERE { GRAPH ?g { ?s <urn:zen:id> ?o } } GROUP BY ?g"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" GROUP BY " STR:COUNT-SUB 2 T=
   text s" GROUP BY E'" STR:COUNT-SUB 2 T= ;

\ SELECT ?g with SUM(?o+i) AS ?ai for each i below k, per named graph.
: GRAPH-SUMS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?g" q VEC:APPEND
   k 0 ?do
      s"  (SUM(?o+" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" ) AS ?a" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop  s"  WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g" q VEC:APPEND ;

\ Fourteen sums per named graph, whose sums by the graphs' sources
\ would pass MOST, still group each graph on its own.
: TEST-WIDE-SUMS ( ^scoped ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: store:^ q:^ sql:^ :}
   s" wide graph sums" T-LABEL
   q 0 VEC:RESIZE  q 14 GRAPH-SUMS
   q VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" GROUP BY E'" STR:COUNT-SUB 2 T= ;

\ A count per ?s over twelve unions of every source, too many sources
\ to count by FROM item, writes each branch's partial groups and their
\ regroup.
: TEST-BRANCH-COUNTS ( ^scoped ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: store:^ q:^ sql:^ :}
   s" branch counts" T-LABEL
   q 0 VEC:RESIZE  q 12 s" SELECT ?s (COUNT(*) AS ?n) WHERE{" HEAVY-CHAIN
   s"  GROUP BY ?s" q VEC:APPEND
   q VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" GROUP BY " STR:COUNT-SUB 13 T= ;

\ An OPTIONAL union meeting a variable the scope binds sometimes joins branch
\ by branch, each branch with its null tests, its FILTER once over the pairs.
: TEST-MET-BRANCHES ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" optional union by branch" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o OPTIONAL { ?s <urn:p:398> ?m } OPTIONAL { { ?s <urn:p:2> ?a0 . ?m <urn:p:399> ?z } UNION { ?s <urn:p:3> ?a1 . ?m <urn:p:399> ?z } FILTER(?z != <urn:x> && ?m != ?z && STRLEN(STR(?z)) > 3) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  AS rn" STR:COUNT-SUB 0 T<>
   text s" <> t.id(" STR:COUNT-SUB 1 T=
   text s" sparql.strlen(" STR:COUNT-SUB 1 T=
   text s"  OFFSET 0) AS t14 WHERE (CASE WHEN t14.v4 IS NOT NULL" STR:COUNT-SUB 1 T=
   text s" t3.o IS NOT NULL UNION ALL " STR:COUNT-SUB 1 T=
   text s" t5.o IS NOT NULL OFFSET 0)" STR:COUNT-SUB 1 T= ;

\ Sources: urn:p:1 to urn:p:5 in t.f1 to t.f5, whose objects are IRIs but
\ those of urn:p:3 and urn:p:4, plain strings.
: MIXED-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"t.text\", \"out\": \"t.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.f1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.f2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.f3\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:3\"}}, \"o\": {\"col\": \"o\", \"shape\": \"text\", \"indexed\": true}}, {\"from\": \"t.f4\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:4\"}}, \"o\": {\"col\": \"o\", \"shape\": \"text\", \"indexed\": true}}, {\"from\": \"t.f5\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:5\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A by-branch OPTIONAL union leaves out each branch whose shapes or constant
\ fail its FILTER, and with none left joins nothing.
: TEST-FAILED-BRANCHES ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" optional union without its IRI-only branch" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o OPTIONAL { ?s <urn:p:4> ?m } OPTIONAL { { ?s <urn:p:2> ?m } UNION { ?s <urn:p:3> ?m } FILTER(isLiteral(?m)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  AS rn" STR:COUNT-SUB 0 T<>
   sql VEC:BYTES s" t.f2" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" t.f3" STR:COUNT-SUB 0 T<>
   s" optional union without its BIND-constant branch" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o OPTIONAL { ?s <urn:p:4> ?m } OPTIONAL { { ?s <urn:p:3> ?m } UNION { ?s <urn:p:5> ?x BIND(<urn:c> AS ?m) } FILTER(isLiteral(?m)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  AS rn" STR:COUNT-SUB 0 T<>
   sql VEC:BYTES s" t.f5" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" t.f3" STR:COUNT-SUB 0 T<>
   s" optional union every branch of which its FILTER fails" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o OPTIONAL { ?s <urn:p:4> ?m } OPTIONAL { { ?s <urn:p:2> ?m } UNION { ?s <urn:p:5> ?m } FILTER(isLiteral(?m)) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  AS rn" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" t.f2" STR:COUNT-SUB 0 T=
   sql VEC:BYTES s" t.f5" STR:COUNT-SUB 0 T= ;

\ A constant subject's sources of one FROM item are one branch: their
\ common condition once, a VALUES row per source, with no ok where no
\ source has a condition of its own.
: TEST-FUSED ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" constant subject one branch" T-LABEL
   s" SELECT * WHERE { <urn:x> ?p ?o }" store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" CROSS JOIN LATERAL (VALUES " STR:COUNT-SUB 1 T=
   text s"  UNION ALL " STR:COUNT-SUB 0 T=
   text s" u.s = t.id($1)" STR:COUNT-SUB 1 T=
   text s" .ok" STR:COUNT-SUB 0 T=
   text s" (true, " STR:COUNT-SUB 0 T= ;

\ A need every such source has, of ?o's column, is tested once.
: TEST-FUSED-NEED ( ^scoped ^VEC:vector<u8> -- )
   {: store:^ sql:^ :}
   s" constant subject one need" T-LABEL
   s" SELECT * WHERE { <urn:x> ?p ?o FILTER(isIRI(?o)) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" u.o IS NOT NULL" STR:COUNT-SUB 1 T= ;

\ Three triples on one subject over HEAVY-OWN-ROWS of 100 sources read one
\ rows union, a branch per source.
: TEST-ROW-FOLD ( ^ARENA:arena ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: arena:^ q:^ sql:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW 100 HEAVY-OWN-ROWS
   s" {}" arena SCOPED-READ {: store:^ :}
   s" rows unions on one subject fold" T-LABEL
   q 0 VEC:RESIZE  q 3 HEAVY-ONE-SUBJECT
   q VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s"  UNION ALL " STR:COUNT-SUB 99 T=
   text s" t.rows_1 AS u" STR:COUNT-SUB 1 T= ;

\ A BIND read twice after two rest walks is one LATERAL: the second
\ walk's relabel still counts ?b's copies.
: TEST-REST-RELABEL ( ^scoped ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: store:^ q:^ sql:^ :}
   s" rest walks keep copy counts" T-LABEL
   q 0 VEC:RESIZE  s" SELECT * WHERE{?s <urn:p:0> ?z BIND(" q VEC:APPEND
   40 0 ?do s" STRLEN(STR(?z))+(" q VEC:APPEND loop
   s" 0" q VEC:APPEND  40 0 ?do s" )" q VEC:APPEND loop
   s"  AS ?b) ?s <urn:p:1>* ?o1 . ?s <urn:p:2>* ?o2 . " q VEC:APPEND
   s" BIND(?b+?b AS ?c) }" q VEC:APPEND
   q VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (SELECT sparql.arithmetic("
   STR:COUNT-SUB 1 T= ;

\ tag, a space and name, in buf.
: HEAVY-TAGGED ( str str ^VEC:vector<u8> -- str )
   {: tag:str name:str buf:^ :}
   buf 0 VEC:RESIZE  tag buf VEC:APPEND  s"  " buf VEC:APPEND
   name buf VEC:APPEND  buf VEC:BYTES ;

\ The families and shapes run on a description of 400 sources of one
\ table, labelled with tag.
: HEAVY-MANY ( str ^scoped ^VEC:vector<u8> ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: tag:str many:^ q:^ sql:^ buf:^ :}
   1 tag s" optional" buf HEAVY-TAGGED many q sql [: HEAVY-OPTIONALS ;]
   HEAVY-ACCEPTED
   82 tag s" optional union" buf HEAVY-TAGGED many q sql
   [: HEAVY-OPTIONAL-UNION ;] HEAVY-FAMILY
   1342 tag s" values-iri" buf HEAVY-TAGGED many q sql [: HEAVY-VALUES-IRI ;]
   HEAVY-ACCEPTED
   1342 tag s" in-iri" buf HEAVY-TAGGED many q sql [: HEAVY-IN-IRI ;]
   HEAVY-ACCEPTED
   923 tag s" union-in" buf HEAVY-TAGGED many q sql [: HEAVY-UNION-IN ;]
   HEAVY-ACCEPTED
   733 tag s" exists-in" buf HEAVY-TAGGED many q sql [: HEAVY-EXISTS-IN ;]
   HEAVY-ACCEPTED
   253 tag s" exists-plain" buf HEAVY-TAGGED many q sql
   [: HEAVY-EXISTS-PLAIN ;] HEAVY-FAMILY
   254 tag s" patterns" buf HEAVY-TAGGED many q sql [: HEAVY-PATTERNS ;]
   HEAVY-FAMILY
   253 tag s" exists-filter" buf HEAVY-TAGGED many q sql
   [: HEAVY-EXISTS-FILTER ;] HEAVY-FAMILY
   251 tag s" exists-siblings" buf HEAVY-TAGGED many q sql
   [: HEAVY-EXISTS-SIBLINGS ;] HEAVY-FAMILY
   169 tag s" exists-nested" buf HEAVY-TAGGED many q sql
   [: s"  FILTER EXISTS{" HEAVY-GROUPS-NESTED ;] HEAVY-FAMILY
   101 tag s" groups-nested" buf HEAVY-TAGGED many q sql
   [: s"  {" HEAVY-GROUPS-NESTED ;] HEAVY-FAMILY ;

\ A query of k + 27 characters: a literal of k U+1F600, four bytes each.
: HEAVY-WIDE ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" SELECT * WHERE { ?s ?p \"" q VEC:APPEND
   q s\" \xF0\x9F\x98\x80" k HEAVY-REPEAT  s\" \" }" q VEC:APPEND ;

\ Whether PARSE-IN rejects the query for its length.
: HEAVY-LONG? ( str ^ARENA:arena -- bool )
   {: query:str arena:^ :}
   [: query arena PARSE-IN drop ;] catch {: rc:n :}
   rc 0= if false exit then
   rc E-QUERY <> if rc throw then
   E-QUERY REASON:TEXT$ s" expected at most 16,384 characters"
   STR:CONTAINS?  REASON:RELEASE ;

\ The longest query of four-byte characters compiles within HEAVY-MAP;
\ one character more is rejected for its length.
: TEST-WIDE ( ^scoped ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: store:^ q:^ sql:^ :}
   MOST-CHARS 27 - {: k:n :}
   k s" four-byte" store q sql [: HEAVY-WIDE ;] HEAVY-ACCEPTED
   s" four-byte, one character more" T-LABEL
   k 1+ q [: HEAVY-WIDE ;] HEAVY-TEXT [: HEAVY-LONG? ;] ARENA:WITH TTRUE ;

\ Appends member x, column x of shape id, not null.
: NOTNULL-ID ( ^VEC:vector<u8> str -- ) {: d:^ x:str :}
   s\" \"" d VEC:APPEND  x d VEC:APPEND  s\" \": {\"col\": \"" d VEC:APPEND
   x d VEC:APPEND  s\" \", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}" d VEC:APPEND ;

\ Appends a source of t.facts in graph urn:g4 of predicate p.
: FACTS-IN-G4 ( ^VEC:vector<u8> str -- ) {: d:^ p:str :}
   s\" , {\"from\": \"t.facts\", \"graph\": {\"type\": \"uri\", "
   d VEC:APPEND  s\" \"value\": \"urn:g4\"}, " d VEC:APPEND
   d s" s" NOTNULL-ID
   s\" , \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"" d VEC:APPEND
   p d VEC:APPEND  s\" \"}}, " d VEC:APPEND  d s" o" NOTNULL-ID
   s" }" d VEC:APPEND ;

\ Sources of graphs urn:g0 to urn:g<n-1>, the i-th with `rows` F t.r and c
\ c<i>, columns not null; where g4, two of t.facts in urn:g4 follow.
: GRAPH-ROWS-STORE ( ^VEC:vector<u8> n bool -- str ) {: d:^ n:n g4:bool :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND
   s\" \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": ["
   d VEC:APPEND
   n 0 ?do
      i FMT:INT$ {: k:str :}
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"rows\": {\"from\": \"t.r\", \"where\": \"c" d VEC:APPEND
      k d VEC:APPEND
      s\" \"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g"
      d VEC:APPEND  k d VEC:APPEND  s\" \"}, " d VEC:APPEND
      d s" s" NOTNULL-ID  s" , " d VEC:APPEND  d s" p" NOTNULL-ID
      s" , " d VEC:APPEND  d s" o" NOTNULL-ID  s" }" d VEC:APPEND
   loop
   g4 if d s" urn:a" FACTS-IN-G4  d s" urn:b" FACTS-IN-G4 then
   s" ]}" d VEC:APPEND  d VEC:BYTES ;

\ A count per graph of k role graphs a VALUES names, grouped by graph.
: HEAVY-GRAPH-VALUES ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { VALUES ?g {" q VEC:APPEND
   k 0 ?do
      s"  <urn:g" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" >" q VEC:APPEND
   loop
   s"  } GRAPH ?g { ?s ?p ?o } } GROUP BY ?g" q VEC:APPEND ;

\ A GRAPH of a VALUES with no rows reads none of the store's graphs, so its
\ compile peaks no higher than one row's.
: TEST-NO-ROWS ( ^scoped ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: store:^ q:^ sql:^ :}
   s" no rows, no graphs" T-LABEL
   0 q [: HEAVY-GRAPH-VALUES ;] HEAVY-TEXT store sql HEAVY-COMPILE
   swap TTRUE {: none:n :}
   1 q [: HEAVY-GRAPH-VALUES ;] HEAVY-TEXT store sql HEAVY-COMPILE
   swap TTRUE {: one:n :}
   none one <= TTRUE ;

\ Lengths at d, 2d and 4d levels: the second step is at most three times
\ the first; linear gives 2, quadratic 4, a fixed step a little more than 2.
: LINEAR-GROWTH ( n n n -- ) {: low:n mid:n high:n :}
   high mid -  mid low - 3 *  <= TTRUE ;

\ The length of the statement make's query at size k compiles to.
: HEAVY-LEN
   ( n ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- n )
   {: k:n store:^ q:^ sql:^ make :}
   k q make HEAVY-TEXT store sql HEAVY-COMPILE drop TTRUE  sql VEC:COUNT ;

: HEAVY-LINEAR
   ( n str ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- )
   {: d:n label:str store:^ q:^ sql:^ make :}
   label T-LABEL
   d store q sql make HEAVY-LEN  d 2 * store q sql make HEAVY-LEN
   d 4 * store q sql make HEAVY-LEN  LINEAR-GROWTH ;

\ Sources: urn:p to a `cols` of a text and an integer entry.
: EQUAL-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}, \"num\": {\"in\": \"k.num\", \"out\": \"k.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\"]}}, \"sources\": [{\"from\": \"k.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_text\", \"shape\": \"text\", \"indexed\": true}, {\"col\": \"o_num\", \"shape\": \"num\", \"indexed\": true}]}}]}" ;

\ Sources: urn:p from t.held's s to its o_ref, urn:q from t.prod's id to
\ its z.
: SLOTS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.held\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.prod\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"z\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ Whether the query is accepted in an arena holding its parse, big bytes
\ and then n 64-byte blocks, and the laterals of its statement.
: PADDED-COMPILE ( n str ^scoped ^VEC:vector<u8> n ^ARENA:arena -- bool n )
   {: n:n query:str sc:^ sql:^ big:n arena:^ :}
   query arena PARSE-IN {: state:^ :}
   arena big ARENA:ALLOC 2drop
   n 0 ?do arena 64 ARENA:ALLOC 2drop loop
   sql 0 VEC:RESIZE
   [: state sc SCOPED-STORE @ sc SCOPED-KEYS @ sql sql PARAMETERS COMPILE-IN ;]
   catch HEAVY-OK?  sql VEC:BYTES s" LEFT JOIN LATERAL" STR:COUNT-SUB ;

\ A 64-byte step, in a 64 KiB chunk, at which the gated compile first passes
\ MOST-MAPPED compiles ungated, where the ungated one needs a step less.
: GATED-FALLBACK ( str ^scoped ^VEC:vector<u8> -- )
   {: query:str sc:^ sql:^ :}
   query sc sql HEAVY-COMPILE swap TTRUE MOST-MAPPED swap - {: big:n :}
   0 1024 [: query sc sql big [: PADDED-COMPILE ;] ARENA:WITH nip 0<> ;]
   HEAVY-LARGEST 1+ query sc sql big [: PADDED-COMPILE ;] ARENA:WITH
   0= TTRUE TTRUE ;

: TEST-HEAVY ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json read" T-LABEL
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   file VEC:BYTES keys arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   al 0 [type] u8 VEC:NEW {: names:^ :}
   al 0 [type] n VEC:NEW {: ends:^ :}
   keys names ends HEAVY-NAMES
   [: TEST-NAME-ORDER ;] ARENA:WITH
   store sql TEST-ONE-SCAN
   arena sql TEST-SHARED-ROWS
   arena sql TEST-EXISTS-LATERAL
   arena sql TEST-WALK-PROBED
   arena sql TEST-SELECT-BOUND
   arena sql TEST-SELECT-UNHELD
   arena sql TEST-SELECT-INDEXED
   arena sql TEST-SELECT-UNRESTRICTED
   arena sql TEST-SELECT-NESTED
   arena sql TEST-SELECT-UNION-UNHELD
   arena sql TEST-SELECT-UNION-AFTER
   arena sql TEST-SELECT-OUTER-UNHELD
   arena sql TEST-EXISTS-PARTS
   arena sql TEST-EXISTS-ONE-PART
   arena sql TEST-EXISTS-SEMI-OK
   arena sql TEST-EXISTS-SEMI-SUBSELECT
   arena sql TEST-MINUS-NO-OK
   arena sql TEST-EXISTS-SEMI-KEPT
   arena sql TEST-EXISTS-PART-KEPT
   arena sql TEST-EXISTS-UNPLACED-KEPT
   arena sql TEST-EXISTS-KEPT
   arena sql TEST-EXISTS-WALK-SEED
   arena sql TEST-MEMBER-HASH
   arena sql TEST-EXISTS-HAVING
   arena sql TEST-EXISTS-HAVING-HIDDEN
   arena sql TEST-EXISTS-EARLY
   arena sql TEST-EXISTS-UNION-EARLY
   arena sql TEST-EXISTS-BIND-ORDER
   arena sql TEST-EXISTS-UNSERVED-LINK
   arena sql TEST-EXISTS-NEST
   arena sql TEST-EXISTS-MERGED-LATE
   arena sql TEST-EXISTS-NEGATED
   arena sql TEST-EXISTS-COMPARED
   arena sql TEST-EXISTS-MERGED-ONCE
   arena sql TEST-WALK-NEST-ONCE
   arena sql TEST-WALK-NEST-ROW
   arena sql TEST-WALK-NEST-END
   arena sql TEST-STAR-NEST-ONCE
   arena sql TEST-STAR-NEST-ROW
   arena sql TEST-EXISTS-KEPT-NEST
   arena sql TEST-EXISTS-TERM-MET
   arena sql TEST-EXISTS-KEPT-GATED
   arena sql TEST-EXISTS-KEPT-HELD
   arena sql TEST-EXISTS-KEPT-OPEN
   arena sql TEST-EXISTS-KEPT-OUTER
   arena sql TEST-EXISTS-KEPT-SELECT
   arena sql TEST-EXISTS-KEPT-FUSED
   arena sql TEST-EXISTS-KEPT-INSIDE
   arena TEST-TESTS
   arena sql TEST-TESTED-EDGE
   arena sql TEST-TESTED-UNMET
   arena sql TEST-TESTED-MET
   arena sql TEST-SCREENS
   arena sql TEST-SCREEN-READS
   arena sql TEST-SCREEN-ON
   arena sql TEST-SCREEN-UNTOLD
   arena sql TEST-SCREEN-KEPT
   arena sql TEST-PROBED-FENCE
   arena sql TEST-MINUS-SIBLING
   arena sql TEST-SIBLING-NEST
   arena sql TEST-MINUS-MEET
   arena sql TEST-MINUS-WALK
   arena sql TEST-MINUS-ZERO
   arena sql TEST-ONE-WHERE
   arena sql TEST-OPERAND-SCAN
   arena sql TEST-ONE-FROM-ROWS
   store sql TEST-ROOT-SCANS
   store sql TEST-CONSTANT-SCANS
   store sql TEST-GRAPH-SCANS
   store sql TEST-GRAPH-SUMS
   store q sql TEST-WIDE-SUMS
   store q sql TEST-BRANCH-COUNTS
   store sql TEST-EXISTS-NESTED-MERGE
   store q sql TEST-WIDE
   14 s" join" store q sql [: HEAVY-JOIN ;] HEAVY-FAMILY
   18 s" driven" store q sql [: HEAVY-DRIVEN ;] HEAVY-FAMILY
   19 s" union" store q sql [: HEAVY-UNION ;] HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW 100 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: sources:^ :}
   4 s" seeded" sources q sql [: HEAVY-SEEDED ;] HEAVY-FAMILY
   4 s" sources join" sources q sql [: HEAVY-JOIN ;] HEAVY-FAMILY
   4 s" sources optional" sources q sql [: HEAVY-OPTIONALS ;] HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW {: buf:^ :}
   al 0 [type] u8 VEC:NEW 400 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: many:^ :}
   many sql TEST-MET-BRANCHES
   MIXED-STORE s" {}" arena SCOPED-READ sql TEST-FAILED-BRANCHES
   many sql TEST-FUSED
   many sql TEST-FUSED-NEED
   s" 400 sources" many q sql buf HEAVY-MANY
   16359 s" 400 sources blank" many q sql [: HEAVY-BLANK ;] HEAVY-FAMILY
   1 s" 400 sources constant subject" many q sql [: HEAVY-CONST-SUBJECT ;]
   HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW 400 HEAVY-OWN-ROWS
   s" {}" arena SCOPED-READ {: own:^ :}
   arena q sql TEST-ROW-FOLD
   own q sql TEST-REST-RELABEL
   1 s" 400 own rows" own q sql [: HEAVY-ONE-SUBJECT ;] HEAVY-FAMILY
   1452 s" 400 own rows nodes" own q sql [: HEAVY-NODES ;] HEAVY-FAMILY
   1451 s" 400 own rows node test" own q sql [: HEAVY-NODE-TEST ;] HEAVY-FAMILY
   56 s" 400 own rows walks" own q sql [: HEAVY-WALKS ;] HEAVY-FAMILY
   \ A FILTER's `&&` chain writes one condition, never one per conjunct.
   56 s" 400 own rows walks and" own q sql [: HEAVY-WALKS-AND ;] HEAVY-FAMILY
   105 s" 400 own rows mins" own q sql [: HEAVY-P-MINS ;] HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW 504 HEAVY-SHARED-ROWS
   s" {}" arena SCOPED-READ {: shared:^ :}
   \ The sources share one scan of F, a CASE per source counting its rows.
   1 s" 504 shared rows" shared q sql [: HEAVY-COUNT-STR ;] HEAVY-ACCEPTED
   sql VEC:BYTES {: text:str :}
   text s" t.r AS u" STR:COUNT-SUB 1 T=
   text s" THEN 1 ELSE 0 END" STR:COUNT-SUB 504 T=
   1 s" 504 shared rows ucase" shared q sql [: HEAVY-COUNT-UCASE ;]
   HEAVY-ACCEPTED
   1 s" 504 shared rows object" shared q sql [: HEAVY-COUNT-OBJECT ;]
   HEAVY-ACCEPTED
   1 s" 504 shared rows self" shared q sql [: HEAVY-COUNT-SELF ;]
   HEAVY-ACCEPTED
   al 0 [type] u8 VEC:NEW 400 [: HEAVY-COLS ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: cols:^ :}
   170 s" 400 cols" cols q sql [: HEAVY-STATED ;] HEAVY-FAMILY
   \ The pattern matches 2,800 sources.
   1 s" 400 cols unstated" cols q sql [: HEAVY-UNSTATED ;] HEAVY-ACCEPTED
   al 0 [type] u8 VEC:NEW 400 [: HEAVY-GUARDED-COLS ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: guarded:^ :}
   170 s" 400 guarded cols" guarded q sql [: HEAVY-STATED ;] HEAVY-FAMILY
   \ A negated path matches every source.
   al 0 [type] u8 VEC:NEW 292 [: HEAVY-COLS ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: fewer:^ :}
   71 s" 292 cols negated" fewer q sql [: HEAVY-NEGATED ;] HEAVY-FAMILY
   \ A walk's first steps and its further ones scan the sources' table once each.
   1 s" 292 cols negated scans" fewer q sql [: HEAVY-NEGATED ;] HEAVY-ACCEPTED
   sql VEC:BYTES s" t.facts AS " STR:COUNT-SUB 2 T=
   al 0 [type] u8 VEC:NEW 292 [: HEAVY-KEYED-COLS ;]
   s\" \"keys\": {\"ks\": \"text[]\"}, " HEAVY-SOURCES-AFTER
   s\" {\"ks\": {\"urn:a\": \"{a}\"}}" arena SCOPED-READ {: keyed:^ :}
   71 s" 292 keyed cols negated" keyed q sql [: HEAVY-NEGATED ;] HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW 2 HEAVY-OWN-ROWS
   s" {}" arena SCOPED-READ {: two:^ :}
   127 s" 2 own rows" two q sql [: HEAVY-ONE-SUBJECT ;] HEAVY-FAMILY
   23 s" 2 own rows values unions" two q sql [: HEAVY-VALUES-UNIONS ;]
   HEAVY-FAMILY
   18 s" around values" two q sql [: HEAVY-AROUND-VALUES ;] HEAVY-FAMILY
   \ MOST-MAPPED bounds the empty branches: 1756 of them map past 1 MiB.
   1755 s" empty branches" two q sql [: HEAVY-EMPTY-BRANCHES ;] HEAVY-FAMILY
   \ 1883 branches, the most whose text fits, compile gated; 1884 are too long.
   SLOTS-STORE s" {}" arena SCOPED-READ {: slots:^ :}
   1883 s" gated branches" slots q sql [: HEAVY-GATED-BRANCHES ;]
   HEAVY-ACCEPTED
   \ Their OPTIONAL meets ?shown in a lateral.
   sql VEC:BYTES s" LEFT JOIN LATERAL" STR:COUNT-SUB 0<> TTRUE
   1884 s" gated branches" slots q sql [: HEAVY-GATED-BRANCHES ;]
   HEAVY-REJECTED
   s" gated branches past 1 MiB compile ungated" T-LABEL
   400 q [: HEAVY-GATED-BRANCHES ;] HEAVY-TEXT slots sql GATED-FALLBACK
   2600 s" 100 GRAPHs deep beside a BIND" slots q sql [: HEAVY-GRAPH-NEST ;]
   HEAVY-ACCEPTED
   46 s" listed" store q sql [: HEAVY-LISTED ;] HEAVY-FAMILY
   20 s" nested" store q sql [: HEAVY-NESTED ;] HEAVY-FAMILY
   151 s" last branch" store q sql [: HEAVY-LAST-BRANCH ;] HEAVY-FAMILY
   19 s" count" store q sql [: HEAVY-COUNT ;] HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW 256 false GRAPH-ROWS-STORE
   s" {}" arena SCOPED-READ {: roles:^ :}
   roles q sql TEST-NO-ROWS
   251 s" 256 role graphs" roles q sql [: HEAVY-GRAPH-VALUES ;] HEAVY-FAMILY
   84 s" const" store q sql [: HEAVY-CONST ;] HEAVY-FAMILY
   254 s" negS" store q sql [: HEAVY-NEG-S ;] HEAVY-FAMILY
   254 s" Sboth" store q sql [: HEAVY-S-BOTH ;] HEAVY-FAMILY
   56 s" seqS" store q sql [: HEAVY-SEQ-S ;] HEAVY-FAMILY
   127 s" alt" store q sql [: HEAVY-ALT ;] HEAVY-FAMILY
   23 s" mixed" store q sql [: names ends HEAVY-MIXED ;] HEAVY-FAMILY
   169 s" exists" store q sql [: s" FILTER EXISTS" HEAVY-NEST ;] HEAVY-FAMILY
   169 s" exists-filtered" store q sql [: HEAVY-FILTERED-NEST ;] HEAVY-FAMILY
   72 s" exists-early" store q sql [: HEAVY-EARLY-NEST ;] HEAVY-FAMILY
   169 s" exists-filters" store q sql [: HEAVY-FILTERS-IN ;] HEAVY-FAMILY
   store q sql arena TEST-EXISTS-FLATTENED
   store arena sql TEST-EXISTS-APART
   83 s" exists-optional" store q sql [: HEAVY-OPTIONAL-NEST ;] HEAVY-FAMILY
   4 s" exists-optional grows linearly" store q sql
   [: HEAVY-OPTIONAL-NEST ;] HEAVY-LINEAR
   72 s" exists-optional-filter" store q sql [: HEAVY-OPTIONAL-EXISTS ;]
   HEAVY-FAMILY
   70 s" exists-optional-filters" store q sql [: HEAVY-OPTIONAL-FILTERS ;]
   HEAVY-FAMILY
   251 s" optional-joins" store q sql [: HEAVY-OPTIONAL-JOINS ;] HEAVY-FAMILY
   69 s" exists-sole" store q sql [: HEAVY-SOLE-EXISTS ;] HEAVY-FAMILY
   117 s" minus-filters" store q sql [: HEAVY-MINUS-FILTERS ;] HEAVY-FAMILY
   126 s" minus" store q sql [: s" MINUS" HEAVY-NEST ;] HEAVY-FAMILY
   51 s" values-minus" store q sql [: HEAVY-VALUES-MINUS ;] HEAVY-FAMILY
   126 s" opt" store q sql [: s" OPTIONAL" HEAVY-NEST ;] HEAVY-FAMILY
   128 s" values-optionals" store q sql [: HEAVY-VALUES-OPTIONALS ;]
   HEAVY-FAMILY
   126 s" own-optionals" store q sql [: HEAVY-OWN-OPTIONALS ;] HEAVY-FAMILY
   168 s" shared-optionals" store q sql [: HEAVY-SHARED-OPTIONALS ;]
   HEAVY-FAMILY
   480 s" counts" store q sql [: HEAVY-COUNTS ;] HEAVY-FAMILY
   480 s" samples" store q sql [: HEAVY-SAMPLES ;] HEAVY-FAMILY
   505 s" one-counts" store q sql [: names ends HEAVY-ONE-COUNTS ;]
   HEAVY-FAMILY
   481 s" keys" store q sql [: HEAVY-KEYS ;] HEAVY-FAMILY
   1627 s" count-keys" store q sql [: HEAVY-COUNT-KEYS ;] HEAVY-FAMILY
   2037 s" str-keys" store q sql [: HEAVY-STR-KEYS ;] HEAVY-FAMILY
   5428 s" concat" store q sql [: HEAVY-CONCAT ;] HEAVY-FAMILY
   120 s" opt-nested" store q sql [: HEAVY-OPT-NESTED ;] HEAVY-FAMILY
   \ 119 groups of a BIND each are rejected: a SQL list of more than 1,664
   \ columns.
   118 s" opt-nested-bind" store q sql [: HEAVY-OPT-NESTED-BIND ;] HEAVY-FAMILY
   4164 s" opt-nested-sum" store q sql [: HEAVY-OPT-NESTED-SUM ;]
   HEAVY-ACCEPTED
   EQUAL-STORE s" {}" arena SCOPED-READ {: equal:^ :}
   101 s" opt-nested-constant" equal q sql [: HEAVY-OPT-CONSTANTS ;]
   HEAVY-FAMILY
   10 s" opt-nested-constant grows linearly" equal q sql
   [: HEAVY-OPT-CONSTANTS ;] HEAVY-LINEAR
   48 s" opt-nested-spread" store q sql
   [: s" <zen:of>" s" <zen:has>" HEAVY-OPT-SPREADS ;] HEAVY-FAMILY
   10 s" opt-nested-spread grows linearly" equal q sql
   [: s" <urn:p>" s" <urn:p>" HEAVY-OPT-SPREADS ;] HEAVY-LINEAR
   120 s" opt-sibling" store q sql [: HEAVY-OPT-SIBLING ;] HEAVY-FAMILY
   3490 s" values-int" store q sql [: HEAVY-VALUES-INT ;] HEAVY-ACCEPTED
   2908 s" in-int" store q sql [: HEAVY-IN-INT ;] HEAVY-ACCEPTED
   2306 s" equals" store q sql [: HEAVY-EQUALS ;] HEAVY-ACCEPTED
   5448 s" var-sum" store q sql [: HEAVY-VAR-SUM ;] HEAVY-ACCEPTED
   8172 s" one-sum" store q sql [: HEAVY-ONE-SUM ;] HEAVY-ACCEPTED
   3023 s" prefix-names" store q sql [: HEAVY-PREFIX-NAMES ;] HEAVY-ACCEPTED
   3023 s" base-relative" store q sql [: HEAVY-BASE-RELATIVE ;] HEAVY-ACCEPTED
   5449 s" order-by" store q sql [: HEAVY-ORDER-BY ;] HEAVY-ACCEPTED
   5421 s" concat-distinct" store q sql [: HEAVY-CONCAT-DISTINCT ;]
   HEAVY-ACCEPTED
   1734 s" optional-tests" store q sql [: HEAVY-OPTIONAL-TESTS ;]
   HEAVY-ACCEPTED
   877 s" both-tests" store q sql [: HEAVY-BOTH-TESTS ;] HEAVY-ACCEPTED
   \ Of 80 tests of 40 variables in one clause, each is written once.
   80 s" both-tests repeated" store q sql [: HEAVY-BOTH-TESTS ;]
   HEAVY-ACCEPTED
   sql VEC:BYTES s" NOT sparql.equal(" STR:COUNT-SUB 40 T=
   147 s" both-filters 20" store q sql [: 20 HEAVY-BOTH-FILTERS ;]
   HEAVY-ACCEPTED
   68 s" both-filters 40" store q sql [: 40 HEAVY-BOTH-FILTERS ;]
   HEAVY-ACCEPTED
   143 s" both-binds 20" store q sql [: 20 HEAVY-BOTH-BINDS ;] HEAVY-ACCEPTED
   67 s" both-binds 40" store q sql [: 40 HEAVY-BOTH-BINDS ;] HEAVY-ACCEPTED
   al 0 [type] u8 VEC:NEW 400 [: HEAVY-CONSTANT ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: constants:^ :}
   692 s" 400 constants union-or" constants q sql [: HEAVY-UNION-OR ;]
   HEAVY-ACCEPTED
   692 s" 400 constants bind-or" constants q sql [: HEAVY-BIND-OR ;]
   HEAVY-ACCEPTED
   715 s" 400 constants subject filters" constants q sql
   [: HEAVY-SUBJECT-FILTERS ;] HEAVY-FAMILY
   al 0 [type] u8 VEC:NEW al 0 [type] u8 VEC:NEW
   2000 1 [: HEAVY-URN-C ;] HEAVY-KEY-SET arena SCOPED-READ {: keyed:^ :}
   1341 s" 2000 keys keyed-in" keyed q sql [: HEAVY-KEYED-IN ;] HEAVY-ACCEPTED
   q [: HEAVY-SHORT-IN ;] HEAVY-TOP {: most:n :}
   al 0 [type] u8 VEC:NEW al 0 [type] u8 VEC:NEW
   most 1 [: HEAVY-U-NAME ;] HEAVY-KEY-SET arena SCOPED-READ {: short:^ :}
   4101 s" short keys keyed-in" short q sql [: HEAVY-SHORT-IN ;] HEAVY-ACCEPTED
   al 0 [type] u8 VEC:NEW al 0 [type] u8 VEC:NEW
   most 3 [: HEAVY-U-NAME ;] HEAVY-KEY-SET arena SCOPED-READ {: three:^ :}
   4101 s" short keys in three sets" three q sql [: HEAVY-SHORT-IN ;]
   HEAVY-ACCEPTED
   al 0 [type] u8 VEC:NEW 40 HEAVY-GRAPH-SOURCES
   s" {}" arena SCOPED-READ {: graphs:^ :}
   \ A walk's seed under GRAPH ?g is kept once, never once per graph.
   15000 s" graph walk seed" graphs q sql [: HEAVY-GRAPH-WALK ;]
   HEAVY-ACCEPTED ;

\ SELECT * of n lines ` ?sK ?p ?vK .`, patterns every source matches.
: SCAN-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE  s" SELECT * WHERE {" q VEC:APPEND
   n 0 ?do
      s\" \n ?s" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ?p ?v" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop  s\" \n}" q VEC:APPEND  q VEC:BYTES ;

\ The query's rejection on the store into out, else its statement.
: REJECTION-IN ( str ^scoped ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str sc:^ out:^ arena:^ :}
   out 0 VEC:RESIZE  out PARAMETERS {: ps:^ :}
   [: query arena PARSE-IN dup [: drop ;] TERM-NAMES
      sc SCOPED-STORE @ sc SCOPED-KEYS @ out ps COMPILE-IN ;]
   catch
   {: rc:n :}
   rc 0= if out EMIT-TEST-HIDDEN-CTES exit then
   rc E-QUERY <> if rc throw then
   ps VEC:COUNT 0 T=
   out 0 VEC:RESIZE  E-QUERY REASON:TEXT$ out VEC:APPEND  REASON:RELEASE ;

\ SELECT * of `?s`, a path of n `<urn:p:1>` steps, one a line, and `?o`.
: PATH-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE  s\" SELECT * WHERE {\n ?s <urn:p:1>" q VEC:APPEND
   n 1 ?do s\" \n /<urn:p:1>" q VEC:APPEND loop
   s\"  ?o .\n}" q VEC:APPEND  q VEC:BYTES ;

\ SELECT * of `?s <urn:dead>` and an object list of n objects `?mK`, one a
\ line.
: OBJECT-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE  s\" SELECT * WHERE {\n ?s <urn:dead> ?m0" q VEC:APPEND
   n 1 ?do s\"  ,\n ?m" q VEC:APPEND  i FMT:INT$ q VEC:APPEND loop
   s\"  .\n}" q VEC:APPEND  q VEC:BYTES ;

\ SELECT of n lines ` (e AS ?xK)`, x the prefix, over `?s <urn:p:1> ?v`.
: EXPRESSION-LINES ( n str str ^VEC:vector<u8> -- str )
   {: n:n e:str x:str q:^ :}
   q 0 VEC:RESIZE  s" SELECT" q VEC:APPEND
   n 0 ?do
      s\" \n (" q VEC:APPEND  e q VEC:APPEND  s"  AS ?" q VEC:APPEND
      x q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s" )" q VEC:APPEND
   loop  s\" \nWHERE {\n ?s <urn:p:1> ?v .\n}" q VEC:APPEND  q VEC:BYTES ;

\ SELECT ?s over `?s <urn:p:1> ?v`, GROUP BY ?s and n lines ` (?v AS ?gK)`.
: GROUP-KEY-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE
   s" SELECT ?s WHERE { ?s <urn:p:1> ?v } GROUP BY ?s" q VEC:APPEND
   n 0 ?do
      s\" \n (?v AS ?g" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop  q VEC:BYTES ;

\ The projection, on the wide store, over a union of groups read as one CTE
\ and n lines ` ?f z:evidence z:K .`, two reads each, then the tail.
: ONCE-QUERY ( n str str ^VEC:vector<u8> -- str )
   {: n:n select:str tail:str q:^ :}
   q 0 VEC:RESIZE  s\" PREFIX z: <urn:zen:>\n" q VEC:APPEND
   select q VEC:APPEND
   s\"  WHERE {\n ?f z:base ?k .\n { ?f z:unit ?o FILTER NOT EXISTS { ?o z:evidence ?z } }\n UNION { ?f z:state ?o FILTER NOT EXISTS { ?f z:evidence ?z } }"
   q VEC:APPEND
   n 0 ?do
      s\" \n ?f z:evidence z:" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop  tail q VEC:APPEND  q VEC:BYTES ;

: ONCE-LINES ( n ^VEC:vector<u8> -- str )
   s" SELECT ?f ?o" s\" \n}" rot ONCE-QUERY ;

\ COUNT(?v) then SUM(?v) over `?s <urn:p:1> ?v` and n lines ` ?s <urn:p:1> ?vK .`.
: COUNT-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE
   s\" SELECT (COUNT(?v) AS ?c) (SUM(?v) AS ?d) WHERE {\n ?s <urn:p:1> ?v ."
   q VEC:APPEND
   n 0 ?do
      s\" \n ?s <urn:p:1> ?v" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop  s\" \n}" q VEC:APPEND  q VEC:BYTES ;

\ ONCE-QUERY's body under SELECT DISTINCT * and ORDER BY ?f: `*` keeps
\ DISTINCT from becoming GROUP BY, so DISTINCT-SQL reads.
: DISTINCT-LINES ( n ^VEC:vector<u8> -- str )
   s" SELECT DISTINCT *" s\" \n}\nORDER BY ?f" rot ONCE-QUERY ;

\ SELECT ?s over `?s <urn:p:1> ?v`, ORDER BY ?s and n lines
\ ` (COALESCE(?v, ?uK))`.
: ORDER-KEY-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE
   s" SELECT ?s WHERE { ?s <urn:p:1> ?v } ORDER BY ?s" q VEC:APPEND
   n 0 ?do
      s\" \n (COALESCE(?v, ?u" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" ))" q VEC:APPEND
   loop  q VEC:BYTES ;

: COMPILE-ON ( ^syntax ^scoped ^VEC:vector<u8> -- )
   {: state:^ sc:^ sql:^ :}
   state sc SCOPED-STORE @ sc SCOPED-KEYS @ sql sql PARAMETERS COMPILE-IN ;

\ Asserts the compile's rejection for its memory, found a text that starts
\ with found; which of several like constructs crosses is left open.
: MEMORY-REJECTED ( [ -- ] str ^VEC:vector<u8> -- )
   {: body found:str q:^ :}
   body E-QUERY TTHROWSQ
   q 0 VEC:RESIZE
   s" : expected a query that compiles in at most 1 MiB, found `" q VEC:APPEND
   found q VEC:APPEND
   E-QUERY REASON:TEXT$ q VEC:BYTES STR:CONTAINS? TTRUE  REASON:RELEASE ;

\ The query's compile on sc is rejected for its memory, sql as it was, its
\ arena within HEAVY-MAP; its parse then compiles on small.
: PAST-MAPPED ( str ^scoped ^scoped str ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str sc:^ small:^ found:str sql:^ arena:^ :}
   sql VEC:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   sql 0 VEC:RESIZE  s" sql" sql VEC:APPEND
   query arena PARSE-IN {: state:^ :}
   [: state sc sql COMPILE-ON ;] found buf MEMORY-REJECTED
   sql VEC:BYTES s" sql" T$=
   arena ARENA:PEAK HEAVY-MAP <= TTRUE
   state small sql COMPILE-ON
   sql VEC:BYTES s" sqlSELECT " STR:STARTS-WITH? TTRUE ;

\ Allocates in the arena until HEAVY-MAP stops it.
: FILL-MAPPED ( ^ARENA:arena -- )
   {: arena:^ :}
   arena HEAVY-MAP ARENA:LIMIT!
   [: begin arena 64 ARENA:ALLOC 2drop again ;] ARENA:E-LIMIT TTHROWSQ ;

\ The query's rejection maps nothing more in an arena full after its parse.
: FULL-REJECTED ( str ^scoped ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str sc:^ sql:^ arena:^ :}
   sql VEC:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   query arena PARSE-IN {: state:^ :}
   arena FILL-MAPPED  arena ARENA:PEAK {: peak:n :}
   [: state sc sql COMPILE-ON ;] s" SELECT`" buf MEMORY-REJECTED
   arena ARENA:PEAK peak T= ;

\ A VALUES of <urn:a>, then an IRI of 15000 four-byte characters, whose JSON
\ is first written once <urn:a>'s parameter is pushed.
: LATE-QUERY ( ^VEC:vector<u8> -- str )
   {: q:^ :}
   q 0 VEC:RESIZE
   s" SELECT * WHERE { VALUES ?x { <urn:a> <urn:" q VEC:APPEND
   15000 0 ?do s\" \xF0\x9F\x98\x80" q VEC:APPEND loop
   s" > } }" q VEC:APPEND  q VEC:BYTES ;

\ A compile that crosses the limit once it has pushed a parameter leaves sql
\ and the parameters as they were.
: LATE-LIMIT ( str ^scoped ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str sc:^ sql:^ arena:^ :}
   sql VEC:ALLOCATOR 0 [type] u8 VEC:NEW {: buf:^ :}
   query sc sql HEAVY-COMPILE swap TTRUE {: peak:n :}
   sql 0 VEC:RESIZE  s" sql" sql VEC:APPEND
   query arena PARSE-IN {: state:^ :}
   \ A block alone is whole granules, so the compile lacks its last one.
   arena MOST-MAPPED peak - 1+ ARENA:ALLOC 2drop
   sql PARAMETERS {: params:^ :}  s" x" TEXT-OID params PARAMETER+
   [: state sc SCOPED-STORE @ sc SCOPED-KEYS @ sql params COMPILE-IN ;]
   s" " buf MEMORY-REJECTED
   sql VEC:BYTES s" sql" T$=  params VEC:COUNT 1 T= ;

\ The query's rejection, off 64-byte blocks and pad bytes beside its parse, is
\ at one of its tokens, not its end.
: STEP-REJECTED ( str ^scoped n n ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str sc:^ off:n pad:n sql:^ arena:^ :}
   query arena PARSE-IN {: state:^ :}
   off 0 ?do arena 64 ARENA:ALLOC 2drop loop  arena pad ARENA:ALLOC 2drop
   [: state sc sql COMPILE-ON ;] catch {: rc:n :}
   rc 0= if exit then  rc E-QUERY <> if rc throw then
   E-QUERY REASON:TEXT$ s" found the end of the query" STR:CONTAINS? TFALSE
   REASON:RELEASE ;

\ Crosses the limit at each 64-byte block of the query's first granule.
: STEP-LIMIT ( str ^scoped ^VEC:vector<u8> -- )
   {: query:str sc:^ sql:^ :}
   query sc sql HEAVY-COMPILE swap TTRUE {: peak:n :}
   256 0 ?do
      query sc i MOST-MAPPED peak - 1+ sql [: STEP-REJECTED ;] ARENA:WITH
   loop ;

\ 200 patterns `?s <urn:a> ?xI` and `?s <urn:b> ?z` filtered by ?z IN
\ n ?z, beside a UNION.
: REPEAT-IN-QUERY ( ^VEC:vector<u8> n -- )
   {: q:^ k:n :}
   s" SELECT * WHERE { {" q VEC:APPEND
   201 1 ?do
      s"  ?s <urn:a> ?x" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop
   s"  ?s <urn:b> ?z FILTER (?z IN (?z" q VEC:APPEND
   k 1 ?do s" ,?z" q VEC:APPEND loop
   s" )) } UNION { ?s <urn:b> ?z } }" q VEC:APPEND ;

\ Whether the statement's first IN lists one member.
: ONE-IN-MEMBER? ( str -- bool )
   {: t:str :}
   t s"  IN (" STR:FIND-SUB MATCH option
      none OF false exit ENDOF
      some OF IDX>N 5 + ENDOF
   ;MATCH {: at:n :}
   t at t STR:LEN at - STR:SLICE {: rest:str :}
   rest s" )" STR:FIND-SUB MATCH option
      none OF false exit ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: end:n :}
   rest 0 end STR:SLICE s" ," STR:CONTAINS? 0= ;

\ The repeats of the largest REPEAT-IN-QUERY are read once, so it compiles
\ on the corpus store.
: REPEAT-IN ( ^VEC:vector<u8> ^VEC:vector<u8> ^ARENA:arena -- )
   {: q:^ sql:^ arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   st VEC:BYTES s" {}" arena SCOPED-READ {: sc:^ :}
   4205 q [: REPEAT-IN-QUERY ;] HEAVY-FITS? TTRUE
   4206 q [: REPEAT-IN-QUERY ;] HEAVY-FITS? TFALSE
   4205 q [: REPEAT-IN-QUERY ;] HEAVY-TEXT sc sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES ONE-IN-MEMBER? TTRUE ;

\ A compile past 1 MiB is rejected at the part of the query being compiled.
: TEST-MAPPED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: sql:^ :}
   al 0 [type] u8 VEC:NEW 2 HEAVY-OWN-ROWS
   s" {}" arena SCOPED-READ {: two:^ :}
   al 0 [type] u8 VEC:NEW 400 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: many:^ :}
   s" past 1 MiB at a pattern" T-LABEL
   160 q [: HEAVY-UNSTATED ;] HEAVY-TEXT many two s" ?s" sql
   [: PAST-MAPPED ;] ARENA:WITH
   s" past 1 MiB at a nested UNION's branch" T-LABEL
   120 q [: HEAVY-AROUND-VALUES ;] HEAVY-TEXT two sql [: REJECTION-IN ;] ARENA:WITH
   sql VEC:BYTES
   s\" : expected a query that compiles in at most 1 MiB, found `UNION`; split the query, or state predicates so that fewer sources match\n"
   STR:CONTAINS? TTRUE
   s" past 1 MiB at each 64-byte block of a path alternative's compile" T-LABEL
   s" SELECT * WHERE { ?s (<urn:p:0>|<urn:p:1>) ?o } LIMIT 5" two sql STEP-LIMIT
   s" past 1 MiB in an arena full after its parse" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o }" two sql
   [: FULL-REJECTED ;] ARENA:WITH
   s" past 1 MiB after the compile wrote parameters" T-LABEL
   q LATE-QUERY two sql [: LATE-LIMIT ;] ARENA:WITH
   s" a repeated IN member costs no memory" T-LABEL
   q sql arena REPEAT-IN ;

\ Nests k deep compile, and k+1 deep are rejected at the read past MOST.
: NEST-MOST
   ( n ^scoped ^VEC:vector<u8> ^VEC:vector<u8> [ ^VEC:vector<u8> n -- ] -- )
   {: k:n store:^ q:^ out:^ make :}
   k q make HEAVY-TEXT store out HEAVY-COMPILE drop TTRUE
   k 1+ q make HEAVY-TEXT store out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES
   s" : expected at most 512 patterns, sources they match and variables, found `"
   STR:CONTAINS? TTRUE ;

\ Four patterns of any predicate, each read from every source, beside two NOT
\ EXISTS, one in the other.
: NEST-BESIDE ( -- str )
   s" SELECT * WHERE { ?s ?p0 ?a0 . ?s ?p1 ?a1 . ?s ?p2 ?a2 . ?s ?p3 ?a3 . FILTER NOT EXISTS { ?s <urn:p:1> ?x FILTER NOT EXISTS { ?x <urn:p:2> ?y } } }" ;

\ The second OPTIONAL is gated: one branch where the first binds ?m, one
\ where it is NULL, and no join on `IS NULL OR`.
: OPTIONAL-GATED ( ^VEC:vector<u8> -- ) {: out:^ :}
   out VEC:BYTES s" AS t4 WHERE t1.o = t4.v2 UNION ALL SELECT" STR:COUNT-SUB 1 T=
   out VEC:BYTES s" AS t4 WHERE t1.o IS NULL AND (t1.o IS NULL OR t1.o = t4.v2))"
   STR:COUNT-SUB 1 T=
   out VEC:BYTES s" IS NULL OR t1.o = t2.s)" STR:COUNT-SUB 0 T= ;

\ A statement past MOST reads compiles where no EXISTS or MINUS group nests in
\ another; reads inside such a nest past MOST are rejected.
: TEST-MOST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES s" {}" arena SCOPED-READ {: wide:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: out:^ :}
   s" 15 patterns of every source compile" T-LABEL
   15 q SCAN-LINES wide out HEAVY-COMPILE drop TTRUE
   s" a union's CTE and 249 lines compile" T-LABEL
   249 q ONCE-LINES wide out HEAVY-COMPILE drop TTRUE
   s" SELECT DISTINCT * of a union's CTE and 248 lines compiles" T-LABEL
   248 q DISTINCT-LINES wide out HEAVY-COMPILE drop TTRUE
   s" SELECT DISTINCT ?f ?o of a union's CTE and 248 lines compiles" T-LABEL
   248 s" SELECT DISTINCT ?f ?o" s\" \n} ORDER BY ?f" q ONCE-QUERY wide out
   HEAVY-COMPILE drop TTRUE
   al 0 [type] u8 VEC:NEW 400 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ {: many:^ :}
   s" a path of 200 steps compiles" T-LABEL
   200 q PATH-LINES many out HEAVY-COMPILE drop TTRUE
   s" 510 and 511 objects of a pattern no source holds compile" T-LABEL
   511 q OBJECT-LINES many out HEAVY-COMPILE drop TTRUE
   510 q OBJECT-LINES many out HEAVY-COMPILE drop TTRUE
   s" 600 expressions SELECT names compile" T-LABEL
   600 s" ?v" s" x" q EXPRESSION-LINES many out HEAVY-COMPILE drop TTRUE
   s" 600 aggregates SELECT names compile" T-LABEL
   600 s" COUNT(?v)" s" c" q EXPRESSION-LINES many out HEAVY-COMPILE drop TTRUE
   s" 600 GROUP BY keys compile" T-LABEL
   600 q GROUP-KEY-LINES many out HEAVY-COMPILE drop TTRUE
   s" 507 GROUP BY keys compile" T-LABEL
   507 q GROUP-KEY-LINES many out HEAVY-COMPILE drop TTRUE
   s" two aggregates over 170 patterns compile" T-LABEL
   169 q COUNT-LINES many out HEAVY-COMPILE drop TTRUE
   s" 506 GROUP BY keys and a trailing VALUES compile" T-LABEL
   506 q GROUP-KEY-LINES drop
   s\" \nVALUES ?s { <urn:a> }" q VEC:APPEND
   q VEC:BYTES many out HEAVY-COMPILE drop TTRUE
   s" 506 GROUP BY keys and a volatile HAVING compile" T-LABEL
   506 q GROUP-KEY-LINES drop
   s\" \nHAVING (RAND() < 0.5)" q VEC:APPEND
   q VEC:BYTES many out HEAVY-COMPILE drop TTRUE
   s" 508 ORDER BY keys compile" T-LABEL
   508 q ORDER-KEY-LINES many out HEAVY-COMPILE drop TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES kf VEC:BYTES arena SCOPED-READ {: keyed:^ :}
   s" MINUS groups 129 deep compile" T-LABEL
   129 q [: s" MINUS" HEAVY-NEST ;] HEAVY-TEXT keyed out HEAVY-COMPILE drop
   TTRUE
   s" MINUS groups 130 deep are rejected at the read past MOST" T-LABEL
   130 q [: s" MINUS" HEAVY-NEST ;] HEAVY-TEXT keyed out
   [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES
   s\" 2:3435: expected at most 512 patterns, sources they match and variables, found `?o129`; nest fewer EXISTS and MINUS groups in each other, split the query, or state predicates so that fewer sources match\n2 | ...128 MINUS { ?o128 zen:has ?o129 MINUS { ?o129 zen:has ?o130 } } } } } } } } } } ...\n                                               ^"
   T$=
   s" exists-early nests 74 deep compile, 75 are rejected" T-LABEL
   74 keyed q out [: HEAVY-EARLY-NEST ;] NEST-MOST
   s" MINUS in EXISTS nests 147 deep compile, 148 are rejected" T-LABEL
   147 keyed q out [: HEAVY-MINUS-EXISTS ;] NEST-MOST
   s" EXISTS in UNION in EXISTS nests 65 deep compile, 66 are rejected" T-LABEL
   65 keyed q out [: HEAVY-UNION-EXISTS ;] NEST-MOST
   TWO-TABLE-STORE s" {}" arena SCOPED-READ {: two:^ :}
   s" a chain of 170 reads in a nest compiles, 171 are rejected" T-LABEL
   169 two q out [: [: drop ;] HEAVY-CHAIN-NEST ;] NEST-MOST
   s" so beside an EXISTS of no solution that splits" T-LABEL
   169 two q out [: [: HEAVY-UNSOLVED-PARTS ;] HEAVY-CHAIN-NEST ;] NEST-MOST
   s" so beside an EXISTS of no solution that does not split" T-LABEL
   169 two q out [: [: s"  FILTER EXISTS {" HEAVY-UNSOLVED ;] HEAVY-CHAIN-NEST ;]
   NEST-MOST
   \ A MINUS keeps the EXISTS holding it from merging into the one around it:
   \ that EXISTS's read then counts in the nest.
   s" so 169 beside a MINUS of no solution" T-LABEL
   168 two q out [: [: s"  MINUS {" HEAVY-UNSOLVED ;] HEAVY-CHAIN-NEST ;]
   NEST-MOST
   \ A looked-up OPTIONAL's pinned compile counts its reads once, where the
   \ OPTIONAL was first compiled.
   s" looked-up OPTIONALs in EXISTS nest 35 deep" T-LABEL
   al 0 [type] u8 VEC:NEW {: cf:^ :}
   s" test/sparql/corpus/store.json" cf FS:READ-FILE+ TTRUE
   cf VEC:BYTES s" {}" arena SCOPED-READ {: corpus:^ :}
   35 q [: HEAVY-PINNED-NEST ;] HEAVY-TEXT corpus out HEAVY-COMPILE drop TTRUE
   s" an OPTIONAL after 12 NOT EXISTS of no solution is gated" T-LABEL
   12 q [: [: s"  FILTER NOT EXISTS {" HEAVY-UNSOLVED ;] HEAVY-OPTIONALS-AFTER ;]
   HEAVY-TEXT two out HEAVY-COMPILE drop TTRUE  out OPTIONAL-GATED
   s" an OPTIONAL after 8 split EXISTS with a part of no solution is gated" T-LABEL
   8 q [: [: HEAVY-UNSOLVED-PARTS ;] HEAVY-OPTIONALS-AFTER ;]
   HEAVY-TEXT two out HEAVY-COMPILE drop TTRUE  out OPTIONAL-GATED
   s" a nest beside 4 patterns of every source compiles on 130 sources" T-LABEL
   NEST-BESIDE al 0 [type] u8 VEC:NEW 130 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   s" {}" arena SCOPED-READ out HEAVY-COMPILE drop TTRUE ;

\ A store of n shapes dK, each holding datatype urn:dt:K: urn:p:1's object
\ is a `cols` of one column of each, n parts; urn:seed's one column, of a
\ text shape holding xsd:string where text, else of id.
: SEEDED-STORE ( ^VEC:vector<u8> n bool -- str )
   {: d:^ n:n text:bool :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", "
   d VEC:APPEND  s\" \"out\": \"t.term\", \"holds\": \"uri\"}" d VEC:APPEND
   n 0 ?do
      i FMT:INT$ {: k:str :}
      s\" , \"d" d VEC:APPEND  k d VEC:APPEND
      s\" \": {\"in\": \"t.d\", \"out\": \"t.d_term\", \"holds\": "
      d VEC:APPEND
      s\" [\"urn:dt:" d VEC:APPEND  k d VEC:APPEND
      s\" \"], \"type\": \"text\"}" d VEC:APPEND
   loop
   text if
      s\" , \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": "
      d VEC:APPEND
      s\" [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}"
      d VEC:APPEND
   then
   s\" }, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": "
   d VEC:APPEND
   s\" {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, " d VEC:APPEND
   s\" \"p\": {\"term\": {\"type\": " d VEC:APPEND
   s\" \"uri\", \"value\": \"urn:seed\"}}, \"o\": {\"col\": \"o\", " d VEC:APPEND
   text if s\" \"shape\": \"str\", " else s\" \"shape\": \"id\", " then
   d VEC:APPEND  s\" \"indexed\": true}}"
   d VEC:APPEND
   s\" , {\"from\": \"t.f\", \"graph\": null, \"s\": " d VEC:APPEND
   s\" {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, " d VEC:APPEND
   s\" \"p\": {\"term\": {\"type\": " d VEC:APPEND
   s\" \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"cols\": [" d VEC:APPEND
   n 0 ?do
      i FMT:INT$ {: k:str :}
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"col\": \"o" d VEC:APPEND  k d VEC:APPEND
      s\" \", \"shape\": \"d" d VEC:APPEND  k d VEC:APPEND
      s\" \", \"indexed\": true}" d VEC:APPEND
   loop  s" ]}}]}" d VEC:APPEND  d VEC:BYTES ;

: PARTS-STORE ( ^VEC:vector<u8> n -- str ) false SEEDED-STORE ;

\ Appends `<head>K<tail>` for each K below n.
: +INDEXED ( n str str ^VEC:vector<u8> -- )
   {: n:n head:str tail:str q:^ :}
   n 0 ?do head q VEC:APPEND  i FMT:INT$ q VEC:APPEND  tail q VEC:APPEND loop ;

\ Appends n objects `?oK` of urn:p:1 of ?s, then m `?mK` of urn:seed.
: +STAR ( n n ^VEC:vector<u8> -- )
   {: n:n m:n q:^ :}
   n s"  ?s <urn:p:1> ?o" s"  ." q +INDEXED
   m s"  ?s <urn:seed> ?m" s"  ." q +INDEXED ;

\ SELECT * of +STAR's star.
: STAR-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   q 0 VEC:RESIZE  s" SELECT * WHERE {" q VEC:APPEND
   n m q +STAR  s"  }" q VEC:APPEND  q VEC:BYTES ;

\ SELECT ?s of +STAR's star, a union of ?a or ?c, and a FILTER that reads
\ every variable: each arm lists the star's CTE, then ?a and ?c.
: ARM-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   q 0 VEC:RESIZE  s" SELECT ?s WHERE {" q VEC:APPEND  n m q +STAR
   s"  { ?s <urn:p:1> ?a } UNION { ?s <urn:p:1> ?c }" q VEC:APPEND
   s"  FILTER(COALESCE(?a, ?c" q VEC:APPEND
   n s" , ?o" s" " q +INDEXED  m s" , ?m" s" " q +INDEXED
   s" ) != <urn:z>) }" q VEC:APPEND  q VEC:BYTES ;

\ PostgreSQL takes 1,664 entries in a SELECT list: a star whose widest list
\ holds them compiles, and one more variable is rejected at SELECT.
: TEST-WIDTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: out:^ :}
   al 0 [type] u8 VEC:NEW 16 PARTS-STORE s" {}" arena SCOPED-READ
   {: parts:^ :}
   s" a star of 1,664 columns compiles" T-LABEL
   \ ?s, 103 objects of 16 parts and 15 of one: 1 + 1,648 + 15.
   103 15 q STAR-LINES parts out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES s" SELECT " STR:STARTS-WITH? TTRUE
   s" a star of 1,665 columns is rejected at SELECT" T-LABEL
   103 16 q STAR-LINES parts out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES
   s\" 1:1: expected at most 1,664 columns in one SQL list, found `SELECT`; bind fewer variables in one group, or split the query\n1 | SELECT * WHERE { ?s <urn:p:1> ?o0 . ?s <...\n    ^"
   T$= ;

\ A union's arm lists its CTE's columns, which its own bindings may not
\ reach: an arm of a CTE of 1,662 columns and two of its own compiles, and
\ one of 1,663 and two is rejected.
: TEST-ARM-WIDTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: out:^ :}
   al 0 [type] u8 VEC:NEW 16 PARTS-STORE s" {}" arena SCOPED-READ
   {: parts:^ :}
   s" an arm of 1,664 columns compiles" T-LABEL
   \ ?s, 103 objects of 16 parts and 13 of one: 1 + 1,648 + 13, then 2.
   103 13 q ARM-LINES parts out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES s" WITH " STR:STARTS-WITH? TTRUE
   s" an arm of 1,665 columns is rejected" T-LABEL
   103 14 q ARM-LINES parts out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES
   s\" 1:2376: expected at most 1,664 columns in one SQL list, found `UNION`; bind fewer variables in one group, or split the query\n1 | ...s <urn:seed> ?m13 . { ?s <urn:p:1> ?a } UNION { ?s <urn:p:1> ?c } FILTER(COALESC...\n                                               ^"
   T$= ;

\ SELECT * of a sub-SELECT of +STAR's star sorted by STR(?m0), a key its
\ list holds as a hidden entry.
: SUB-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   q 0 VEC:RESIZE  s" SELECT * WHERE { { SELECT * WHERE {" q VEC:APPEND
   n m q +STAR  s"  } ORDER BY STR(?m0) LIMIT 10 } }" q VEC:APPEND
   q VEC:BYTES ;

\ SELECT DISTINCT ?s, n ?oK and m ?mK of +STAR's star with one ?m more, sorted
\ by that one: the window numbering the rows holds it as a hidden entry.
: DISTINCT-ORDER-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   q 0 VEC:RESIZE  s" SELECT DISTINCT ?s" q VEC:APPEND
   n s"  ?o" s" " q +INDEXED  m s"  ?m" s" " q +INDEXED
   s"  WHERE {" q VEC:APPEND  n m 1+ q +STAR
   s"  } ORDER BY ?m" q VEC:APPEND  m FMT:INT$ q VEC:APPEND  q VEC:BYTES ;

\ Appends ` (GROUP_CONCAT(DISTINCT STR(?vK)) AS ?gvK)` for each K below n.
: +FIRST-CALLS ( n str ^VEC:vector<u8> -- )
   {: n:n v:str q:^ :}
   n 0 ?do
      i FMT:INT$ {: k:str :}
      s"  (GROUP_CONCAT(DISTINCT STR(?" q VEC:APPEND  v q VEC:APPEND
      k q VEC:APPEND  s" )) AS ?g" q VEC:APPEND  v q VEC:APPEND
      k q VEC:APPEND  s" )" q VEC:APPEND
   loop ;

\ COUNT(*) of +STAR's star and the pattern, grouped by ?s, each ?oK and
\ ?mK, then keys.
: GROUP-LINES ( n n str str ^VEC:vector<u8> -- str )
   {: n:n m:n pattern:str keys:str q:^ :}
   q 0 VEC:RESIZE  s" SELECT (COUNT(*) AS ?c) WHERE {" q VEC:APPEND
   n m q +STAR  pattern q VEC:APPEND  s"  } GROUP BY ?s" q VEC:APPEND
   n s"  ?o" s" " q +INDEXED  m s"  ?m" s" " q +INDEXED
   keys q VEC:APPEND  q VEC:BYTES ;

\ GROUP-LINES by STR(?m0), a key no column writes.
: GROUP-STR-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   n m s" " s"  (STR(?m0))" q GROUP-LINES ;

\ GROUP-LINES by isIRI(?m0) and isIRI(?m1), tests the store decides alike:
\ both keys write one text, which PostgreSQL adds as one hidden entry.
: GROUP-DECIDED-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   n m s" " s"  (isIRI(?m0)) (isIRI(?m1))" q GROUP-LINES ;

\ GROUP-LINES by ?k, bound to STR(?m0), and by STR(?m0): ?k's column
\ writes that key in brackets, which PostgreSQL adds no entry for.
: GROUP-BIND-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   n m s"  BIND(STR(?m0) AS ?k)" s"  ?k (STR(?m0))" q GROUP-LINES ;

\ GROUP-LINES by UCASE(?k), ?k bound to STR(?m0), and by UCASE(STR(?m0)):
\ keys alike but for inner brackets, which PostgreSQL adds one entry for.
: GROUP-INNER-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   n m s"  BIND(STR(?m0) AS ?k)" s"  (UCASE(?k)) (UCASE(STR(?m0)))" q
   GROUP-LINES ;

\ SELECT * of a sub-SELECT of ?s, n ?oK and m ?mK of +STAR's star sorted by
\ ?k, bound to STR(?m0), and by STR(?m0), which PostgreSQL hides as one.
: SUB-INNER-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   q 0 VEC:RESIZE  s" SELECT * WHERE { { SELECT ?s" q VEC:APPEND
   n s"  ?o" s" " q +INDEXED  m s"  ?m" s" " q +INDEXED
   s"  WHERE {" q VEC:APPEND  n m q +STAR
   s"  BIND(STR(?m0) AS ?k) } ORDER BY ?k STR(?m0) LIMIT 10 } }" q
   VEC:APPEND  q VEC:BYTES ;

\ GROUP-STR-LINES grouped by (STR(?m0) AS ?k) too, after the key STR(?m0)
\ that ?k's column writes.
: GROUP-ALIAS-LINES ( n n ^VEC:vector<u8> -- str )
   {: n:n m:n q:^ :}
   n m q GROUP-STR-LINES drop
   s"  (STR(?m0) AS ?k)" q VEC:APPEND  q VEC:BYTES ;

\ +FIRST-CALLS of +STAR's objects, where x with a SAMPLE of one more; each
\ call's window partitions by sparql.normalize of its operand, a hidden entry.
: FIRST-LINES ( n n bool ^VEC:vector<u8> -- str )
   {: n:n m:n x:bool q:^ :}
   q 0 VEC:RESIZE  s" SELECT" q VEC:APPEND
   n s" o" q +FIRST-CALLS  m s" m" q +FIRST-CALLS
   x if s"  (SAMPLE(?x) AS ?y)" q VEC:APPEND then
   s"  WHERE {" q VEC:APPEND  n m q +STAR
   x if s"  ?s <urn:seed> ?x ." q VEC:APPEND then
   s"  }" q VEC:APPEND  q VEC:BYTES ;

\ The query compiles on store sc, its statement written to out.
: WIDTH-ACCEPTED ( str ^scoped ^VEC:vector<u8> -- )
   {: query:str sc:^ out:^ :}
   query sc out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES s" SELECT " STR:STARTS-WITH? TTRUE ;

\ The query is rejected on store sc with the text, written to out.
: WIDTH-REJECTED ( str ^scoped ^VEC:vector<u8> str -- )
   {: query:str sc:^ out:^ want:str :}
   query sc out [: REJECTION-IN ;] ARENA:WITH  out VEC:BYTES want T$= ;

\ PostgreSQL adds a hidden entry per sort, group or window key no entry or
\ earlier key writes: a widest list of 1,664 so counted compiles, 1,665 not.
: TEST-KEY-WIDTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: out:^ :}
   al 0 [type] u8 VEC:NEW 16 PARTS-STORE s" {}" arena SCOPED-READ
   {: sc:^ :}
   s" a sub-SELECT of 1,664 columns, its sort key one, compiles" T-LABEL
   \ ?s, 103 objects of 16 parts, 14 of one, STR(?m0): 1 + 1,648 + 14 + 1.
   103 14 q SUB-LINES sc out WIDTH-ACCEPTED
   s" a sub-SELECT of 1,665 columns, its sort key one, is rejected" T-LABEL
   103 15 q SUB-LINES sc out
   s\" 1:20: expected at most 1,664 columns in one SQL list, found `SELECT`; bind fewer variables in one group, or split the query\n1 | SELECT * WHERE { { SELECT * WHERE { ?s <urn:p:1> ?o0 . ?s <...\n                       ^" WIDTH-REJECTED
   s" a DISTINCT of 1,664 columns, its sort key one, compiles" T-LABEL
   \ ?s, 103 objects, 13 of one, i and the window's key: 1 + 1,648 + 13 + 2.
   103 13 q DISTINCT-ORDER-LINES sc out WIDTH-ACCEPTED
   s" a DISTINCT of 1,665 columns, its sort key one, is rejected" T-LABEL
   103 14 q DISTINCT-ORDER-LINES sc out
   s\" 1:1: expected at most 1,664 columns in one SQL list, found `SELECT`; bind fewer variables in one group, or split the query\n1 | SELECT DISTINCT ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?...\n    ^" WIDTH-REJECTED
   s" groups of 1,664 columns, a key among them, compile" T-LABEL
   \ ?s, 103 objects, 13 of one, the count and STR(?m0): 1 + 1,648 + 13 + 2.
   103 13 q GROUP-STR-LINES sc out WIDTH-ACCEPTED
   s" groups of 1,665 columns, a key among them, are rejected" T-LABEL
   103 14 q GROUP-STR-LINES sc out
   s\" 1:2372: expected at most 1,664 columns in one SQL list, found `GROUP`; bind fewer variables in one group, or split the query\n1 | ...urn:seed> ?m12 . ?s <urn:seed> ?m13 . } GROUP BY ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ...\n                                               ^" WIDTH-REJECTED
   s" groups of 1,664 columns, a key an alias's column writes, compile"
   T-LABEL
   \ ?s, 103 objects, 13 of one, the count and ?k: 1 + 1,648 + 13 + 2.
   103 13 q GROUP-ALIAS-LINES sc out WIDTH-ACCEPTED
   s" groups of 1,665 columns, a key an alias's column writes, are rejected"
   T-LABEL
   103 14 q GROUP-ALIAS-LINES sc out
   s\" 1:2372: expected at most 1,664 columns in one SQL list, found `GROUP`; bind fewer variables in one group, or split the query\n1 | ...urn:seed> ?m12 . ?s <urn:seed> ?m13 . } GROUP BY ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ...\n                                               ^" WIDTH-REJECTED
   s" groups of 1,664 columns, two keys of one text, compile" T-LABEL
   \ ?s, 103 objects, 13 of one, the count and the tests' text: 1 + 1,648 +
   \ 13 + 2.
   103 13 q GROUP-DECIDED-LINES sc out WIDTH-ACCEPTED
   s" groups of 1,665 columns, two keys of one text, are rejected" T-LABEL
   103 14 q GROUP-DECIDED-LINES sc out
   s\" 1:2372: expected at most 1,664 columns in one SQL list, found `GROUP`; bind fewer variables in one group, or split the query\n1 | ...urn:seed> ?m12 . ?s <urn:seed> ?m13 . } GROUP BY ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ...\n                                               ^" WIDTH-REJECTED
   s" groups of 1,664 columns, a key a column writes in brackets, compile"
   T-LABEL
   \ ?s, 103 objects, 13 of one, ?k and the count: 1 + 1,648 + 13 + 2.
   103 13 q GROUP-BIND-LINES sc out WIDTH-ACCEPTED
   s" groups of 1,665 columns, a key a column writes in brackets, are rejected"
   T-LABEL
   103 14 q GROUP-BIND-LINES sc out
   s\" 1:2393: expected at most 1,664 columns in one SQL list, found `GROUP`; bind fewer variables in one group, or split the query\n1 | ...urn:seed> ?m13 . BIND(STR(?m0) AS ?k) } GROUP BY ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ...\n                                               ^" WIDTH-REJECTED
   s" groups of 1,664 columns, two keys alike but for brackets, compile"
   T-LABEL
   \ ?s, 103 objects, 13 of one, the count and the keys' entry: 1 + 1,648 + 13 + 2.
   103 13 q GROUP-INNER-LINES sc out WIDTH-ACCEPTED
   s" groups of 1,665 columns, two keys alike but for brackets, are rejected"
   T-LABEL
   103 14 q GROUP-INNER-LINES sc out
   s\" 1:2393: expected at most 1,664 columns in one SQL list, found `GROUP`; bind fewer variables in one group, or split the query\n1 | ...urn:seed> ?m13 . BIND(STR(?m0) AS ?k) } GROUP BY ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ...\n                                               ^" WIDTH-REJECTED
   s" a sub-SELECT of 1,664 columns, two keys alike but for brackets, compiles"
   T-LABEL
   \ ?s, 103 objects, 14 of one and the keys' entry: 1 + 1,648 + 14 + 1.
   103 14 q SUB-INNER-LINES sc out WIDTH-ACCEPTED
   s" a sub-SELECT of 1,665 columns, two keys alike but for brackets, is rejected"
   T-LABEL
   103 15 q SUB-INNER-LINES sc out
   s\" 1:20: expected at most 1,664 columns in one SQL list, found `SELECT`; bind fewer variables in one group, or split the query\n1 | SELECT * WHERE { { SELECT ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ?o...\n                       ^" WIDTH-REJECTED
   al 0 [type] u8 VEC:NEW 16 true SEEDED-STORE s" {}" arena SCOPED-READ
   {: st:^ :}
   s" a sub-SELECT of 1,664 columns, two text keys alike but for brackets, compiles"
   T-LABEL
   103 14 q SUB-INNER-LINES st out WIDTH-ACCEPTED
   s" a sub-SELECT of 1,665 columns, two text keys alike but for brackets, is rejected"
   T-LABEL
   103 15 q SUB-INNER-LINES st out
   s\" 1:20: expected at most 1,664 columns in one SQL list, found `SELECT`; bind fewer variables in one group, or split the query\n1 | SELECT * WHERE { { SELECT ?s ?o0 ?o1 ?o2 ?o3 ?o4 ?o5 ?o6 ?o...\n                       ^" WIDTH-REJECTED
   s" first rows of 1,664 columns, window keys among them, compile" T-LABEL
   \ ?s, then per call of 85 of 16 parts and 12 of one its operand's
   \ columns, its own, its window's and that window's key: 1 + 85 * 19 + 12 * 4.
   85 12 false q FIRST-LINES sc out WIDTH-ACCEPTED
   s" first rows of 1,665 columns, window keys among them, are rejected"
   T-LABEL
   85 12 true q FIRST-LINES sc out
   s\" 1:9: expected at most 1,664 columns in one SQL list, found `GROUP_CONCAT`; bind fewer variables in one group, or split the query\n1 | SELECT (GROUP_CONCAT(DISTINCT STR(?o0)) AS ?go0)...\n            ^" WIDTH-REJECTED ;

\ text with each `from` replaced by `to`, appended to out.
: PAIR-REPLACE ( str str str ^VEC:vector<u8> -- )
   {: text:str from:str to:str out:^ :}
   0 begin dup text STR:LEN < while
      {: at:n :}
      text STR:DATA at + text STR:LEN at - >str {: rest:str :}
      rest from STR:STARTS-WITH? if
         to out VEC:APPEND at from STR:LEN +
      else rest STR:DATA c@ out VEC:PUSH c! at 1+ then
   repeat drop ;

: PAIR-COMPILE ( str str str ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str store:str keys:str sql:^ arena:^ :}
   store arena READ-STORE {: st:^ :}
   query arena PARSE-IN st keys sql sql PARAMETERS COMPILE-IN
   sql EMIT-TEST-HIDDEN-CTES ;

\ The statement the query compiles to on the store text and keys text.
: PAIR-KEYED-SQL ( str str str ^ALLOC:allocator -- str )
   {: query:str store:str keys:str al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   query store keys sql [: PAIR-COMPILE ;] ARENA:WITH sql VEC:BYTES ;

\ PAIR-KEYED-SQL on a store whose key sets list no constant.
: PAIR-SQL ( str str ^ALLOC:allocator -- str )
   s" {}" swap PAIR-KEYED-SQL ;

\ The store text with a `pair` on the key column p on o_number and o_ref.
: PAIR-STORE ( str ^ALLOC:allocator -- str ) {: store:str al:^ :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   store s\" {\"col\": \"o_number\", \"shape\": \"number\", \"indexed\": true}"
   s\" {\"col\": \"o_number\", \"shape\": \"number\", \"pair\": {\"col\": \"p\", \"call\": \"knowledge.pair_number\"}, \"indexed\": true}"
   half PAIR-REPLACE
   half VEC:BYTES s\" {\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}"
   s\" {\"col\": \"o_ref\", \"shape\": \"id\", \"pair\": {\"col\": \"p\", \"call\": \"knowledge.pair_ref\"}, \"indexed\": true}"
   out PAIR-REPLACE out VEC:BYTES ;

: TEST-PAIR ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES {: store:str :}
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   store al PAIR-STORE {: paired:str :}
   s" SELECT ?m WHERE { ?m <sized:weight> 100 }" {: q:str :}
   s" a paired predicate and object are one pair match" T-LABEL
   q paired keys al PAIR-KEYED-SQL {: got:str :}
   got s" knowledge.pair_number(t1.p, t1.o_number) = ANY(knowledge.pair_number(E'{412,415}'::bigint[], $1::numeric))"
   STR:COUNT-SUB 1 T=
   got s" .p = ANY(" STR:COUNT-SUB 0 T=
   got s" o_number =" STR:COUNT-SUB 0 T=
   s" without a pair they are a key match and an =" T-LABEL
   q store keys al PAIR-KEYED-SQL {: was:str :}
   was s" .p = ANY(" STR:COUNT-SUB 1 T=
   was s" o_number =" STR:COUNT-SUB 1 T=
   s" a paired predicate and IRI object are one pair match" T-LABEL
   s" SELECT ?m WHERE { ?m <zen:cites> <urn:zen:x> }" {: qr:str :}
   qr paired keys al PAIR-KEYED-SQL {: ref:str :}
   ref s" knowledge.pair_ref(t1.p, t1.o_ref) = ANY(knowledge.pair_ref(E'{4,139}'::bigint[], knowledge.sparql_id($1)))"
   STR:COUNT-SUB 1 T=
   ref s" .p = ANY(" STR:COUNT-SUB 0 T=
   ref s" o_ref =" STR:COUNT-SUB 0 T=
   s" without a pair an IRI object is a key match and an =" T-LABEL
   qr store keys al PAIR-KEYED-SQL {: wasr:str :}
   wasr s" .p = ANY(" STR:COUNT-SUB 1 T=
   wasr s" o_ref =" STR:COUNT-SUB 1 T=
   s" a variable object keeps its two clauses" T-LABEL
   s" SELECT ?m ?v WHERE { ?m <sized:weight> ?v }" {: qv:str :}
   qv paired keys al PAIR-KEYED-SQL qv store keys al PAIR-KEYED-SQL T$=
   s" a negated predicate keeps its clauses" T-LABEL
   s" SELECT ?m WHERE { ?m !<sized:weight> 100 }" {: qn:str :}
   qn paired keys al PAIR-KEYED-SQL qn store keys al PAIR-KEYED-SQL T$= ;

\ A read once per outer row keeps its key match and `=`: the EXISTS read's
\ subject, or another reader's object of its fact row, is the outer ?m.
: TEST-OUTER-PAIR ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES {: store:str :}
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   store al PAIR-STORE {: paired:str :}
   s" a read correlated to an outer row keeps its clauses" T-LABEL
   s" SELECT ?m WHERE { ?m <sized:weight> ?w FILTER EXISTS { ?m <sized:weight> 100 } }"
   {: q:str :}
   q paired keys al PAIR-KEYED-SQL {: got:str :}
   q store keys al PAIR-KEYED-SQL {: was:str :}
   got s" pair_number(" STR:COUNT-SUB 0 T=
   got s" .p = ANY(" STR:COUNT-SUB  was s" .p = ANY(" STR:COUNT-SUB T=
   got s" o_number =" STR:COUNT-SUB 1 T=
   s" a fact row correlated through another reader's object keeps its clauses"
   T-LABEL
   s" SELECT ?m WHERE { ?m <sized:weight> ?w FILTER EXISTS { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?m ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <sized:weight> ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#object> 100 } }"
   {: qf:str :}
   qf paired keys al PAIR-KEYED-SQL {: fact:str :}
   qf store keys al PAIR-KEYED-SQL {: wasf:str :}
   fact s" pair_number(" STR:COUNT-SUB 0 T=
   fact s" .p = ANY(" STR:COUNT-SUB  wasf s" .p = ANY(" STR:COUNT-SUB T=
   fact s" o_number =" STR:COUNT-SUB 1 T= ;

\ The paired fact row's statement has the pair match alone, no key match
\ and no `=` of the object.
: ONE-PAIR ( str -- )
   {: got:str :}
   got s" knowledge.pair_number(t1.p, t1.o_number) = ANY(knowledge.pair_number(E'{412,415}'::bigint[], $1::numeric))"
   STR:COUNT-SUB 1 T=
   got s" .p = ANY(" STR:COUNT-SUB 0 T=
   got s" o_number =" STR:COUNT-SUB 0 T= ;

: TEST-ROW-PAIR ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES al PAIR-STORE {: paired:str :}
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   s" a fact row's rdf:predicate and rdf:object are one pair match" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <sized:weight> ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#object> 100 }"
   {: q:str :}
   q paired keys al PAIR-KEYED-SQL ONE-PAIR
   s" with rdf:object first they are one pair match" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#object> 100 ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <sized:weight> }"
   paired keys al PAIR-KEYED-SQL ONE-PAIR
   s" keyed on another column they are a key match and an =" T-LABEL
   al 0 [type] u8 VEC:NEW {: apart:^ :}
   paired s\" {\"col\": \"predicate\", \"key\": {\"col\": \"p\","
   s\" {\"col\": \"predicate\", \"key\": {\"col\": \"q\","
   apart PAIR-REPLACE
   q apart VEC:BYTES keys al PAIR-KEYED-SQL {: other:str :}
   other s" pair_number" STR:COUNT-SUB 0 T=
   other s" t1.q = ANY(E'{412,415}'::bigint[])" STR:COUNT-SUB 1 T=
   other s" t1.o_number = $1::numeric" STR:COUNT-SUB 1 T=
   s" a union branch's lone triple pairs within itself" T-LABEL
   s" SELECT ?m WHERE { { ?m <sized:weight> 100 } UNION { ?m <sized:weight> 200 } }"
   paired keys al PAIR-KEYED-SQL {: union:str :}
   union s" .o_number) = ANY(knowledge.pair_number(E'{412,415}'::bigint[], $"
   STR:COUNT-SUB 2 T=
   union s" .p = ANY(" STR:COUNT-SUB 0 T=
   union s" o_number =" STR:COUNT-SUB 0 T= ;

\ t.f's unique s: urn:a's `cols` o_name under object_ok and o_measure under
\ measure_ok keyed on k in measures; urn:b's o_text paired on k, and o_ref.
: PAIR-GUARD-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"measures\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"cols\": [{\"col\": \"o_name\", \"shape\": \"str\", \"guard\": \"object_ok\", \"indexed\": true}, {\"col\": \"o_measure\", \"shape\": \"id\", \"guard\": \"measure_ok\", \"key\": {\"col\": \"k\", \"set\": \"measures\"}, \"indexed\": true}]}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"cols\": [{\"col\": \"o_text\", \"shape\": \"str\", \"pair\": {\"col\": \"k\", \"call\": \"t.pair_txt\"}, \"indexed\": true}, {\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}]}}]}" ;

: TEST-PAIR-GUARD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a guarded keyed entry paired with another reader's object keeps its guard"
   T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> <urn:m> ; <urn:b> \"v\" }"
   PAIR-GUARD-STORE s\" {\"measures\": {\"urn:m\": \"{7}\"}}" arena SCOPED-READ
   sql HEAVY-COMPILE drop TTRUE sql VEC:BYTES {: got:str :}
   got s" t.pair_txt(t1.k, t1.o_text) = ANY(t.pair_txt(E'{7}'::bigint[], "
   STR:COUNT-SUB 1 T=
   got s" t1.measure_ok" STR:COUNT-SUB 1 T=
   got s" t1.k = " STR:COUNT-SUB 0 T= ;

\ The store text with a `pair` on the key column p on o_text.
: TEXT-PAIR-STORE ( str ^ALLOC:allocator -- str ) {: store:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   store s\" {\"col\": \"o_text\", \"shape\": \"string\", \"indexed\": true}"
   s\" {\"col\": \"o_text\", \"shape\": \"string\", \"pair\": {\"col\": \"p\", \"call\": \"knowledge.pair_text\"}, \"indexed\": true}"
   out PAIR-REPLACE out VEC:BYTES ;

\ The statement has one pair match in list form, with the arrays of the
\ members given, and no key match, `=` or IN of o_text.
: LIST-PAIR ( str str -- )
   {: got:str ins:str :}
   got s" WHERE knowledge.pair_text(t1.p, t1.o_text) = ANY(" STR:COUNT-SUB 1 T=
   got ins STR:COUNT-SUB 1 T=
   got s" .p = ANY(" STR:COUNT-SUB 0 T=
   got s" o_text =" STR:COUNT-SUB 0 T=
   got s" o_text IN" STR:COUNT-SUB 0 T=
   got s" md5" STR:COUNT-SUB 0 T= ;

: TEST-LIST-PAIR ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES al TEXT-PAIR-STORE {: paired:str :}
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   s" knowledge.pair_text(E'{448,451}'::bigint[], $1::text) || knowledge.pair_text(E'{448,451}'::bigint[], $2::text))"
   {: two:str :}
   s" a FILTER IN of a paired object is one pair match in list form" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\")) }"
   {: q:str :}
   q paired keys al PAIR-KEYED-SQL two LIST-PAIR
   s" a FILTER = of a paired object is one pair match" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(?n = \"a\") }"
   paired keys al PAIR-KEYED-SQL
   s" knowledge.pair_text(E'{448,451}'::bigint[], $1::text)) AND" LIST-PAIR
   s" a FILTER sameTerm of a paired object is one pair match" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(sameTerm(?n, \"a\")) }"
   paired keys al PAIR-KEYED-SQL
   s" knowledge.pair_text(E'{448,451}'::bigint[], $1::text)) AND" LIST-PAIR
   s" a fact row's FILTER IN is one pair match in list form" T-LABEL
   s\" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <sized:note> ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#object> ?n FILTER(?n IN (\"a\", \"b\")) }"
   paired keys al PAIR-KEYED-SQL two LIST-PAIR
   s" a fact row's FILTER = is one pair match" T-LABEL
   s\" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#object> ?n ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <sized:note> FILTER(?n = \"a\") }"
   paired keys al PAIR-KEYED-SQL
   s" knowledge.pair_text(E'{448,451}'::bigint[], $1::text)) AND" LIST-PAIR
   s" a member the column cannot take drops out" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\"@en)) }"
   paired keys al PAIR-KEYED-SQL
   s" knowledge.pair_text(E'{448,451}'::bigint[], $1::text)) AND" LIST-PAIR
   s" a list the column takes no member of is false where narrowing keeps it"
   T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(IF(isLiteral(?n), ?n, \"z\") IN (\"x\"@en) && ?n IN (\"a\", \"b\")) }"
   paired keys al PAIR-KEYED-SQL {: kept:str :}
   kept s" WHERE false" STR:COUNT-SUB 1 T=
   kept s" = ANY()" STR:COUNT-SUB 0 T=
   s" a second FILTER on the paired object stays" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\")) FILTER(?n = \"a\") }"
   paired keys al PAIR-KEYED-SQL {: f1:str :}
   f1 s" o_text =" STR:COUNT-SUB 1 T=
   s" a second IN of the paired object stays" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\") && ?n IN (\"a\", \"c\")) }"
   paired keys al PAIR-KEYED-SQL {: f2:str :}
   f2 s" o_text IN (" STR:COUNT-SUB 1 T=
   s" an outer FILTER is not held by an OPTIONAL's pair" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:weight> ?w OPTIONAL { ?m <sized:note> ?n FILTER(?n = \"a\") } FILTER(?n = \"a\") }"
   paired keys al PAIR-KEYED-SQL {: f3:str :}
   f3 s" o_text =" STR:COUNT-SUB 1 T=
   s" a FILTER IN beside a VALUES the pair takes stays" T-LABEL
   s\" SELECT ?m WHERE { VALUES ?n { \"a\" \"c\" } ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\")) }"
   paired keys al PAIR-KEYED-SQL {: f4:str :}
   f4 s" o_text IN (" STR:COUNT-SUB 1 T=
   s" a union branch pairs its FILTER list, a source with no pair keeps it" T-LABEL
   al 0 [type] u8 VEC:NEW {: two-src:^ :}
   paired s\" \"sources\": ["
   s\" \"sources\": [{\"o\":{\"col\":\"note\",\"shape\":\"string\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"sized:note\"}},\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"from\":\"knowledge.sparql_note\",\"graph\":null}, "
   two-src PAIR-REPLACE
   s\" SELECT ?m WHERE { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\")) }"
   two-src VEC:BYTES keys al PAIR-KEYED-SQL {: u:str :}
   u s" knowledge.pair_text(u.p, u.o_text) = ANY(" STR:COUNT-SUB 1 T=
   u s" pair_text(t" STR:COUNT-SUB 0 T=
   u s" knowledge.sparql_note" STR:COUNT-SUB 1 T=
   u s" t1.v1 IN (" STR:COUNT-SUB 1 T=
   s" a branch's pair holds no other branch's FILTER list" T-LABEL
   al 0 [type] u8 VEC:NEW {: two-dig:^ :}
   two-src VEC:BYTES s\" {\"col\":\"note\",\"shape\":\"string\",\"indexed\":true}"
   s\" {\"col\":\"note\",\"shape\":\"string\",\"digest\":\"md5\",\"indexed\":true}"
   two-dig PAIR-REPLACE
   s\" SELECT ?m WHERE { ?m <sized:weight> ?w OPTIONAL { ?m <sized:code> ?n } OPTIONAL { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\")) } }"
   two-dig VEC:BYTES keys al PAIR-KEYED-SQL {: d:str :}
   d s" knowledge.pair_text(u.p, u.o_text) = ANY(" STR:COUNT-SUB 1 T=
   d s" md5(u.note) IN (" STR:COUNT-SUB 1 T=
   s" an arm under a union's FILTER cuts by its own IN" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:weight> ?w OPTIONAL { ?m <sized:code> ?n } OPTIONAL { ?m <sized:note> ?n FILTER(?n IN (\"a\", \"b\")) } }"
   two-src VEC:BYTES keys al PAIR-KEYED-SQL {: a:str :}
   a s" knowledge.pair_text(u.p, u.o_text) = ANY(" STR:COUNT-SUB 1 T=
   a s" u.note IN ($1::text,$2::text)" STR:COUNT-SUB 1 T=
   s" an arm under a union's FILTER cuts by its own =" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:weight> ?w OPTIONAL { ?m <sized:code> ?n } OPTIONAL { ?m <sized:note> ?n FILTER(?n = \"a\") } }"
   two-src VEC:BYTES keys al PAIR-KEYED-SQL {: e:str :}
   e s" knowledge.pair_text(u.p, u.o_text) = ANY(" STR:COUNT-SUB 1 T=
   e s" u.note = $1::text" STR:COUNT-SUB 1 T=
   s" a FILTER of a merged binding keeps its conjunct" T-LABEL
   s\" SELECT ?m WHERE { ?m <sized:code> ?c OPTIONAL { ?m <sized:note> ?n } OPTIONAL { ?m <sized:spec> ?n } FILTER(?n IN (\"a\", \"b\")) }"
   paired keys al PAIR-KEYED-SQL {: m:str :}
   m s" sparql.in(COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   m s" pair_text" STR:COUNT-SUB 0 T=
   s" without a pair the FILTER IN stays beside the key match" T-LABEL
   q file VEC:BYTES keys al PAIR-KEYED-SQL {: was:str :}
   was s" t1.p = ANY(E'{448,451}'::bigint[])" STR:COUNT-SUB 1 T=
   was s" t1.o_text IN (" STR:COUNT-SUB 1 T= ;

\ The statement the query compiles to on sc's store with the keys text,
\ in an arena of its own.
: ONCE-SQL ( str ^scoped str ^ALLOC:allocator -- str )
   {: q:str sc:^ keys:str al:^ :}
   keys sc SCOPED-KEYS !
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   q sc sql HEAVY-COMPILE drop TTRUE sql VEC:BYTES ;

: TEST-READ-ONCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES {: store:str :}
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   store keys arena SCOPED-READ {: sc:^ :}
   s" SELECT ?m WHERE { ?m <sized:weight> 100 }" {: q:str :}
   q store keys al PAIR-KEYED-SQL {: keyed:str :}
   s" a store read once compiles with keys text as one read anew" T-LABEL
   q sc keys al ONCE-SQL keyed T$=
   s" and then with other keys text" T-LABEL
   q sc s" {}" al ONCE-SQL {: none:str :}
   none q store s" {}" al PAIR-KEYED-SQL T$=
   none keyed T$<>
   s" and then with the first keys text again" T-LABEL
   q sc keys al ONCE-SQL keyed T$= ;

\ With one named graph, a count per graph still scans each FROM item once,
\ and an OPTIONAL over the graph is a plain LEFT JOIN, its rows unnumbered.
: TEST-ONE-GRAPH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: one:^ :}
   file VEC:BYTES s\" {\"type\": \"uri\", \"value\": \"urn:zen:latest\"}"
   s" null" one PAIR-REPLACE
   s" one graph scans" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   one VEC:BYTES kf VEC:BYTES al PAIR-KEYED-SQL
   s" knowledge.sparql_fact_history AS u" STR:COUNT-SUB 1 T=
   s" an OPTIONAL over one graph is a plain LEFT JOIN" T-LABEL
   s" SELECT ?s ?g WHERE { ?s ?p ?o OPTIONAL { GRAPH ?g { ?s ?q ?r } } }"
   one VEC:BYTES kf VEC:BYTES al PAIR-KEYED-SQL {: opt:str :}
   opt s"  LEFT JOIN " STR:COUNT-SUB 0 T<>  opt s"  AS rn" STR:COUNT-SUB 0 T= ;

\ A store whose sources keyed on their predicate or object have `scope`.
: IN-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"predicates\": \"bigint[]\", \"words\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate\"}}, \"o\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"k.direct_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.other_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"pred\", \"shape\": \"name\", \"key\": {\"col\": \"q\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"v\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.word_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:word\"}}, \"o\": {\"col\": \"word\", \"shape\": \"text\", \"key\": {\"col\": \"w\", \"set\": \"words\"}, \"indexed\": true}}]}" ;

\ IN-STORE's keys text.
: IN-KEYS ( -- str ) s\" {\"predicates\": {\"urn:a\": \"{1}\", \"urn:b\": \"{2,3}\"}, \"words\": {\"x\": \"{7}\"}}" ;

\ IN-STORE whose text shape has a type, so a compare of its keyed slot lowers.
: TYPED-IN-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   IN-STORE s\" \"out\": \"k.text_term\","
   s\" \"out\": \"k.text_term\", \"type\": \"text\"," out PAIR-REPLACE
   out VEC:BYTES ;

: TEST-KEYED-FILTER ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al TYPED-IN-STORE {: ts:str :}
   s" an = of a keyed slot and a constant is its key match alone" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:word> ?w FILTER(?w = \"x\") }"
   ts IN-KEYS al PAIR-KEYED-SQL {: eq:str :}
   eq s" = (E'{7}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   eq s" k.text(" STR:COUNT-SUB 0 T=
   s" so is a constant = a keyed slot" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:word> ?w FILTER(\"x\" = ?w) }"
   ts IN-KEYS al PAIR-KEYED-SQL {: qe:str :}
   qe s" = (E'{7}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   qe s" k.text(" STR:COUNT-SUB 0 T=
   s" an IN of a keyed slot and constants is its key match alone" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:word> ?w FILTER(?w IN (\"x\", \"y\")) }"
   ts IN-KEYS al PAIR-KEYED-SQL {: in:str :}
   in s" = (E'{7}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   in s" k.text(" STR:COUNT-SUB 0 T=
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   s" so is an IN of a keyed predicate and IRIs" T-LABEL
   s" SELECT ?s WHERE { ?s ?p ?o FILTER(?p IN (<zen:cites>, <zen:unit>)) }"
   file VEC:BYTES kf VEC:BYTES al PAIR-KEYED-SQL {: wide:str :}
   wide s" t1.p = ANY(E'{4,139,2,137}'::bigint[])" STR:COUNT-SUB 1 T=
   wide s" sparql_name(" STR:COUNT-SUB 0 T=
   s" a sameTerm of a keyed slot and a constant is its key match alone" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:word> ?w FILTER(sameTerm(?w, \"x\")) }"
   ts IN-KEYS al PAIR-KEYED-SQL {: same:str :}
   same s" = (E'{7}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   same s" k.text(" STR:COUNT-SUB 0 T=
   same s" sparql.sameterm" STR:COUNT-SUB 0 T=
   s" a sameTerm of a keyed predicate writes the key match = writes" T-LABEL
   s" SELECT ?s WHERE { ?s ?p ?o FILTER(?p = <urn:a>) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL {: peq:str :}
   s" SELECT ?s WHERE { ?s ?p ?o FILTER(sameTerm(?p, <urn:a>)) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL {: psame:str :}
   peq s" = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 2 T=
   psame s" = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 2 T=
   s" a sameTerm of a keyed predicate and an unlisted IRI is the =" T-LABEL
   s" SELECT ?s WHERE { ?s ?p ?o FILTER(sameTerm(?p, <urn:zz>)) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL
   s" SELECT ?s WHERE { ?s ?p ?o FILTER(?p = <urn:zz>) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL T$=
   s" an = of two keyed slots compares their columns" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:word> ?w . ?t <urn:word> ?v FILTER(?w = ?v) }"
   ts IN-KEYS al PAIR-KEYED-SQL
   s" (t1.c2 = t2.c2)" STR:COUNT-SUB 1 T= ;

\ The tables sql reads: each `FROM ` not opening a subquery.
: TABLE-READS ( str -- n ) {: sql:str :}
   sql s" FROM " STR:COUNT-SUB sql s" FROM (" STR:COUNT-SUB - ;

\ The `FROM name ` that opens text, empty for a subquery's `FROM (`.
: TABLE-READ ( str -- str ) {: text:str :}
   text 5 text STR:LEN 5 - STR:SLICE {: rest:str :}
   rest s" (" STR:STARTS-WITH? if s" " exit then
   rest 32 STR:CUT 2drop STR:LEN 6 + text STR:LEN min {: n:n :}
   text 0 n STR:SLICE ;

\ Whether other reads each table sql reads as often, and no other.
: SAME-TABLES? ( str str -- bool ) {: sql:str other:str :}
   sql TABLE-READS other TABLE-READS <> if false exit then
   sql STR:LEN 4 - 0 max 0 ?do
      sql i 5 STR:SLICE s" FROM " STR:= if
         sql i sql STR:LEN i - STR:SLICE TABLE-READ {: t:str :}
         t STR:LEN 0<> if
            sql t STR:COUNT-SUB other t STR:COUNT-SUB <>
            if false unloop exit then
         then
      then
   loop true ;

\ On wide-store.json an IN of plain strings reads the tables its first
\ member's = reads; a NOT IN or a computed member also reads IRI objects.
: TEST-IN-NARROWS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES kf VEC:BYTES {: store:str keys:str :}
   s\" SELECT ?s WHERE { ?s ?p ?o FILTER(?o = \"x\") }"
   store keys al PAIR-KEYED-SQL {: eq:str :}
   s" an IN of plain strings reads the tables its = reads" T-LABEL
   s\" SELECT ?s WHERE { ?s ?p ?o FILTER(?o IN (\"x\", \"y\")) }"
   store keys al PAIR-KEYED-SQL eq swap SAME-TABLES? TTRUE
   s" FROM knowledge.sparql_evidence " {: iris:str :}
   eq iris STR:COUNT-SUB 0 T=
   s" a NOT IN of plain strings reads every source" T-LABEL
   s\" SELECT ?s WHERE { ?s ?p ?o FILTER(?o NOT IN (\"x\", \"y\")) }"
   store keys al PAIR-KEYED-SQL iris STR:COUNT-SUB 1 T=
   s" so does an IN with a computed member" T-LABEL
   s\" SELECT ?s WHERE { ?s ?p ?o FILTER(?o IN (\"x\", STR(?s))) }"
   store keys al PAIR-KEYED-SQL iris STR:COUNT-SUB 1 T= ;

\ Sources of urn:a: fa's object a column whose shape holds xsd:integer and
\ rdf:langString, fb's one whose shape holds xsd:string.
: TAGGED-STORE ( -- str )
   s\" {\"bytes\": 1000, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}, \"n\": {\"in\": \"ni\", \"out\": \"no\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/1999/02/22-rdf-syntax-ns#langString\"]}, \"str\": {\"in\": \"si\", \"out\": \"so\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"fa\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"n\", \"indexed\": true}}, {\"from\": \"fb\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"str\", \"indexed\": true}}]}" ;

\ Each FILTER `=` and IN of a variable narrows, whichever comes first.
: TEST-EVERY-FIX ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an = after an IN reads the plain-string source alone" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o IN (\"p\", \"e\"@en) && ?o = \"p\") }"
   TAGGED-STORE al PAIR-SQL {: late:str :}
   late s" FROM fa " STR:COUNT-SUB 0 T=
   late s" FROM fb " STR:COUNT-SUB 1 T=
   s" so does an = before an IN" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = \"p\" && ?o IN (\"p\", \"e\"@en)) }"
   TAGGED-STORE al PAIR-SQL {: early:str :}
   early s" FROM fa " STR:COUNT-SUB 0 T=
   early s" FROM fb " STR:COUNT-SUB 1 T= ;

\ Two Fs by `rows`, each read by a keyed rdf:predicate and by rdf:subject.
: IN-JOIN-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"f1\": {\"within\": \"id\"}, \"f2\": {\"within\": \"id\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.f1_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"f1\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate\"}}, \"o\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"k.f1_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"f1\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.f2_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"f2\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate\"}}, \"o\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"k.f2_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"f2\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ k.fact's source of IN-STORE and one of the same `rows` and subject slot
\ for rdf:subject.
: IN-ROW-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate\"}}, \"o\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ IN-ROW-STORE's keys text.
: IN-ROW-KEYS ( -- str ) s\" {\"predicates\": {\"urn:a\": \"{1}\", \"urn:b\": \"{2,3}\"}}" ;

\ Sources on which a row opened past an unlinked driver keeps its key
\ match: k.fact keyed and for rdf:subject, two for urn:e, one for urn:t.
: IN-LATE-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"v\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.e1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:e\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.e2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:e\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.t\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:t\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ IN-LATE-STORE's and ROWS-STORE's keys text.
: IN-LATE-KEYS ( -- str ) s\" {\"predicates\": {\"urn:a\": \"{1}\"}}" ;

\ Two sources keyed on their predicate, the first with `scope`.
: IN-BRANCH-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.d1_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.d2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ IN-BRANCH-STORE's keys text.
: IN-BRANCH-KEYS ( -- str ) s\" {\"predicates\": {\"urn:a\": \"{1}\", \"urn:b\": \"{2,3}\", \"urn:anchor\": \"{4}\", \"urn:maybe\": \"{5}\"}}" ;

\ The text of s from offset i.
: TEXT-FROM ( n str -- str )
   {: i:n s:str :}
   s i s STR:LEN i - STR:SLICE ;

\ Byte c's change to the depth of parentheses.
: PAREN-STEP ( n -- n )
   {: c:n :}
   c [char] ( = if 1 exit then c [char] ) = if -1 exit then 0 ;

\ The length of the clause that opens text: up to its first ` UNION ALL `
\ outside parentheses, or the `)` that closes the query holding it.
: CLAUSE-LEN ( str -- n )
   {: text:str :}
   0 0 begin dup text STR:LEN < while
      over 0= if dup text TEXT-FROM s"  UNION ALL " STR:STARTS-WITH?
         if nip exit then then
      text STR:DATA over + c@ PAREN-STEP rot +
      dup 0< if drop exit then swap 1+
   repeat nip ;

\ The clause after the last at in sql: its last branch reading at's source.
: LAST-BRANCH ( str str -- str )
   {: sql:str at:str :}
   sql STR:LEN at STR:LEN - begin dup 0< 0= while
      dup sql TEXT-FROM at STR:STARTS-WITH? if
         at STR:LEN + sql TEXT-FROM dup CLAUSE-LEN 0 swap STR:SLICE exit
      then 1-
   repeat drop s" " ;

\ Two sources of k.fact_rows sharing its unique subject's row: one object
\ an unkeyed column, one keyed, both of shape name.
: IN-MIXED-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"predicates\": \"bigint[]\", \"words\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:alt\"}}, \"o\": {\"col\": \"alt\", \"shape\": \"name\"}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate\"}}, \"o\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}}}, {\"rows\": {\"from\": \"k.word_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\"}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:word\"}}, \"o\": {\"col\": \"word\", \"shape\": \"text\", \"key\": {\"col\": \"w\", \"set\": \"words\"}}}]}" ;

\ A group's keyed IN list or `=`, or a VALUES table's key column, puts its
\ key match on each triple it limits, over F where c is true for a source
\ with `scope`, or a rows union's F.
: TEST-IN-SCOPE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   IN-STORE {: store:str :}  IN-KEYS {: keys:str :}
   s" t1.c1 = ANY(E'{1,2,3}'::bigint[])" {: t1:str :}
   s" a VALUES list reads F where c is true with one key match" T-LABEL
   s" SELECT ?f WHERE { VALUES ?p { <urn:a> <urn:b> } ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   store keys al PAIR-KEYED-SQL {: a:str :}
   a s" (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t1 WHERE "
   STR:COUNT-SUB 1 T=
   a t1 STR:COUNT-SUB 1 T=  a s"  = ANY(" STR:COUNT-SUB 1 T=
   s" a FILTER IN list reads F where c is true with one key match" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER (?p IN (<urn:a>, <urn:b>)) }"
   store keys al PAIR-KEYED-SQL {: b:str :}
   b s" (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t1 WHERE "
   STR:COUNT-SUB 1 T=
   b t1 STR:COUNT-SUB 1 T=  b s"  = ANY(" STR:COUNT-SUB 1 T=
   s" two triples of the listed variable each write the key match" T-LABEL
   s" SELECT ?f ?g WHERE { VALUES ?p { <urn:a> <urn:b> } ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p . ?g <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   store keys al PAIR-KEYED-SQL {: c:str :}
   c s" (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t1 CROSS JOIN (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t2 "
   STR:COUNT-SUB 1 T=
   c t1 STR:COUNT-SUB 1 T=
   c s" t2.c1 = ANY(E'{1,2,3}'::bigint[])" STR:COUNT-SUB 1 T=
   c s"  = ANY(" STR:COUNT-SUB 2 T=
   s" a VALUES table keys each triple of its variable, read where c is true" T-LABEL
   s" SELECT ?f ?g WHERE { VALUES ?p { <urn:a> <urn:b> } { ?x <urn:word> ?w } ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p . ?g <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   store keys al PAIR-KEYED-SQL {: k:str :}
   k s" t2.c3 = ANY(t1.v0k0)" STR:COUNT-SUB 1 T=
   k s" t3.c3 = ANY(t1.v0k0)" STR:COUNT-SUB 1 T=
   k s" FROM k.fact_rows AS u WHERE u.ok) AS t" STR:COUNT-SUB 2 T=
   s" a keyed reader after an unkeyed one in its row keeps the row's d" T-LABEL
   s" SELECT ?f WHERE { VALUES ?p { <urn:a> <urn:b> } { ?x <urn:word> ?w } ?f <urn:alt> ?p . ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   IN-MIXED-STORE keys al PAIR-KEYED-SQL {: m:str :}
   m s" k.fact_rows AS u" STR:COUNT-SUB 1 T=
   m s" FROM k.fact_rows AS u WHERE u.ok) AS t" STR:COUNT-SUB 0 T=
   s" each keyed branch of a union of sources with scope tests c, d and the key match"
   T-LABEL
   s" SELECT ?f ?o WHERE { ?f ?p ?o FILTER (?p IN (<urn:a>, <urn:b>)) }"
   store keys al PAIR-KEYED-SQL {: d:str :}
   d s" (u.ok AND u.scope AND " STR:COUNT-SUB 2 T=
   d s" k.direct_rows AS u" STR:COUNT-SUB 1 T=
   d s" u.p = ANY(E'{1,2,3}'::bigint[])" STR:COUNT-SUB 1 T=
   d s" u.q = ANY(E'{1,2,3}'::bigint[])" STR:COUNT-SUB 1 T=
   d s"  = ANY(" STR:COUNT-SUB 2 T=
   s" the IN list kills each branch whose predicate it does not list" T-LABEL
   d s" k.fact_rows AS u " STR:COUNT-SUB 0 T=
   d s" k.word_rows AS u " STR:COUNT-SUB 0 T=
   s" a joined triple of a rows union writes the key match" T-LABEL
   s" SELECT ?f ?x WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?x . ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER (?p IN (<urn:a>, <urn:b>)) }"
   IN-JOIN-STORE IN-ROW-KEYS al PAIR-KEYED-SQL {: j:str :}
   j s" k.f1_rows AS u" STR:COUNT-SUB 1 T=  j s" k.f2_rows AS u" STR:COUNT-SUB 1 T=
   j s"  = ANY(" STR:COUNT-SUB 2 T=
   s" a FILTER outside the OPTIONAL keeps from" T-LABEL
   s" SELECT ?f WHERE { OPTIONAL { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p } FILTER (?p IN (<urn:a>, <urn:b>)) }"
   store keys al PAIR-KEYED-SQL {: e:str :}
   e s" (SELECT u.id AS c1, u.predicate AS c2, u.p AS c3 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 "
   STR:COUNT-SUB 1 T=
   e s" WHERE u.ok)" STR:COUNT-SUB 0 T=
   s" an IN list under || keeps from" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER (?p IN (<urn:a>) || ?p = <urn:b>) }"
   store keys al PAIR-KEYED-SQL {: f:str :}
   f s" (SELECT u.id AS c1, u.predicate AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 "
   STR:COUNT-SUB 1 T=
   f s" WHERE u.ok)" STR:COUNT-SUB 0 T=
   s" a plain string reads F where c is true" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:word> ?o FILTER (?o IN (\"x\")) }"
   store keys al PAIR-KEYED-SQL {: g:str :}
   g s" (SELECT u.w AS c1, u.word AS c2, u.id AS c3 FROM k.word_rows AS u WHERE u.ok) AS t1 WHERE t1.c1 = (E'{7}'::bigint[])[1]"
   STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { ?s <urn:word> ?o FILTER(?o IN (\"x\")) }" {: qin:str :}
   s\" SELECT ?s WHERE { ?s <urn:word> ?o FILTER(?o = \"x\") }" {: qeq:str :}
   s\" SELECT ?s WHERE { ?s <urn:word> ?o FILTER(\"x\" = ?o) }" {: qqe:str :}
   s" an = of a keyed slot whose shape has a type reads as its one-member IN"
   T-LABEL
   al TYPED-IN-STORE {: ts:str :}
   qeq ts keys al PAIR-KEYED-SQL  qin ts keys al PAIR-KEYED-SQL T$=
   qqe ts keys al PAIR-KEYED-SQL  qin ts keys al PAIR-KEYED-SQL T$=
   s" an IN list with a language-tagged string still reads F where c is true"
   T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:word> ?o FILTER (?o IN (\"x\", \"y\"@en)) }"
   store keys al PAIR-KEYED-SQL
   s" (SELECT u.w AS c1, u.word AS c2, u.id AS c3 FROM k.word_rows AS u WHERE u.ok) AS t1 WHERE t1.c1 = (E'{7}'::bigint[])[1]"
   STR:COUNT-SUB 1 T=
   s" each branch of an OPTIONAL's union writes its own key match" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o OPTIONAL { ?s <urn:maybe> ?v } OPTIONAL { ?o ?p ?v FILTER (?p IN (<urn:a>, <urn:b>)) } }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: i:str :}
   s" u.p = ANY(E'{1,2,3}'::bigint[])" {: um:str :}
   i s" k.d1_rows AS u WHERE " LAST-BRANCH {: d1:str :}
   i s" k.d2 AS u WHERE " LAST-BRANCH {: d2:str :}
   s" (u.predicate IN (" {: in:str :}
   d1 in STR:COUNT-SUB 0 T=  d1 um STR:COUNT-SUB 1 T=
   d1 s"  = ANY(" STR:COUNT-SUB 1 T=
   d2 in STR:COUNT-SUB 0 T=  d2 um STR:COUNT-SUB 1 T=
   d2 s"  = ANY(" STR:COUNT-SUB 1 T=
   i s" IN (k.name(" STR:COUNT-SUB 1 T=
   i s" OFFSET 0) AS t18 WHERE t18.v3 IN (k.name($1),k.name($2)))"
   STR:COUNT-SUB 1 T= ;

\ An IN of an IF whose test the column's shape settles to its variable
\ reads F where c is true with the variable's key match.
: TEST-IN-SETTLED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   IN-STORE {: store:str :}  IN-KEYS {: keys:str :}
   s" an IN of an IF its shape settles reads as its variable's IN" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER (IF(ISIRI(?p), ?p, <urn:z>) IN (<urn:a>, <urn:b>)) }"
   store keys al PAIR-KEYED-SQL {: a:str :}
   a s" (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t1 WHERE "
   STR:COUNT-SUB 1 T=
   a s" t1.c1 = ANY(E'{1,2,3}'::bigint[])" STR:COUNT-SUB 1 T=
   a s"  = ANY(" STR:COUNT-SUB 1 T=
   s" an IN of a nested IF its shape settles reads as its variable's IN" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER (IF(ISLITERAL(?p), <urn:z>, IF(ISIRI(?p), ?p, <urn:y>)) IN (<urn:a>, <urn:b>)) }"
   store keys al PAIR-KEYED-SQL {: b:str :}
   b s" (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t1 WHERE "
   STR:COUNT-SUB 1 T=
   b s" t1.c1 = ANY(E'{1,2,3}'::bigint[])" STR:COUNT-SUB 1 T=
   b s"  = ANY(" STR:COUNT-SUB 1 T= ;

\ The query testing ISLITERAL(Ed) on IN-STORE's urn:word source, E0 ?w and
\ Ed IF(ISLITERAL(E(d-1)), ?w, 0).
: SETTLED-NEST ( n ^VEC:vector<u8> -- str )
   {: d:n q:^ :}
   q 0 VEC:RESIZE
   s" SELECT ?f WHERE { ?f <urn:word> ?w FILTER (ISLITERAL(" q VEC:APPEND
   d 0 ?do s" IF(ISLITERAL(" q VEC:APPEND loop
   s" ?w" q VEC:APPEND
   d 0 ?do s" ), ?w, 0)" q VEC:APPEND loop
   s" )) }" q VEC:APPEND  q VEC:BYTES ;

\ IFs nested 32 deep in each other's tests settle as their variable; one
\ formed again by each parent would make 2^32 forms, and the test hang.
: TEST-SETTLED-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" IFs nested 32 deep in their tests settle as their variable" T-LABEL
   32 al 0 [type] u8 VEC:NEW SETTLED-NEST IN-STORE IN-KEYS al PAIR-KEYED-SQL
   0 al 0 [type] u8 VEC:NEW SETTLED-NEST IN-STORE IN-KEYS al PAIR-KEYED-SQL T$= ;

\ An IN list of IRIs on a binding with no key, a VALUES of one variable here,
\ writes each member once: its implied IN states the test.
: TEST-IN-ONCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" an IN list on a binding with no key is written once" T-LABEL
   s" SELECT ?s WHERE { VALUES ?o { <urn:a> <urn:b> <urn:c> } ?s <urn:p:1> ?o }"
   src al PAIR-SQL {: a:str :}
   a s" t.id($" STR:COUNT-SUB 3 T=  a s"  OR " STR:COUNT-SUB 0 T= ;

\ A VALUES column meets a keyed slot by its key column, `= ANY(` where a term
\ has two keys, `=` where each has one; by `in` where the shape lacks a term.
: TEST-VALUES-KEYS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   IN-LATE-STORE {: store:str :}  IN-ROW-KEYS {: keys:str :}
   s" a VALUES column meets a keyed slot by its array of keys" T-LABEL
   s" SELECT ?s ?p ?x WHERE { VALUES (?p ?x) { (<urn:a> 1) (<urn:b> 2) } ?s ?p ?o }"
   store keys al PAIR-KEYED-SQL {: a:str :}
   a s" t2.c4 = ANY(t1.v0k0)" STR:COUNT-SUB 1 T=
   a s" k.name(" STR:COUNT-SUB 0 T=
   s" a VALUES column of one key per term meets it by =" T-LABEL
   s" SELECT ?s ?p ?x WHERE { VALUES (?p ?x) { (<urn:a> 1) (<urn:a> 2) } ?s ?p ?o }"
   store keys al PAIR-KEYED-SQL {: b:str :}
   b s" t2.c4 = t1.v0k0" STR:COUNT-SUB 1 T=
   b s" (E'{1}'::bigint[])[1]" STR:COUNT-SUB 2 T=
   b s"  = ANY(" STR:COUNT-SUB 0 T=  b s" k.name(" STR:COUNT-SUB 0 T=
   s" a VALUES column with a term its slot's shape does not hold meets by in" T-LABEL
   s" SELECT ?s ?p ?x WHERE { VALUES (?p ?x) { (<urn:a> 1) ('urn:a' 2) } ?s ?p ?o }"
   store keys al PAIR-KEYED-SQL {: c:str :}
   c s" k.name(t1.v0)" STR:COUNT-SUB 1 T=  c s" t1.v0k0" STR:COUNT-SUB 0 T= ;

\ A union's branches rebuilt while another group folds take the key match
\ of their own group's FILTERs, and none of the folding group's.
: TEST-IN-REBUILD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL's union written later keeps its key match" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o FILTER EXISTS { ?o <urn:maybe> ?w OPTIONAL { ?w <urn:maybe> ?v } OPTIONAL { ?o ?p ?v FILTER (?p IN (<urn:a>, <urn:b>)) } } }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: a:str :}
   a s" k.d1_rows AS u WHERE " LAST-BRANCH
   s" u.ok AND u.p = ANY(E'{1,2,3}'::bigint[]) AND u.s = t1.v1 AND u.o IS NOT NULL"
   T$=
   a s" k.d2 AS u WHERE " LAST-BRANCH
   s" u.s = t1.v1 AND u.predicate IS NOT NULL AND u.o IS NOT NULL" T$=
   s" a rebuilt union takes no key match from an outer FILTER" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o OPTIONAL { ?s <urn:maybe> ?v } OPTIONAL { ?o ?p ?v } FILTER (?p IN (<urn:a>, <urn:b>)) }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: b:str :}
   b s" CROSS JOIN k.d1_rows AS u WHERE " LAST-BRANCH
   s" u.ok AND u.scope AND t13.v1 = u.s AND (t13.v2 IS NULL OR t13.v2 = u.o) AND u.predicate IS NOT NULL AND u.o IS NOT NULL"
   T$=
   b s" {1,2,3}" STR:COUNT-SUB 0 T= ;

\ An OPTIONAL union's kept branches, made in the region of the OPTIONAL
\ around it, under a MINUS's, are written while that region is open.
: TEST-OPTIONAL-FRAME ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: e:^ :}
   s" an OPTIONAL union in an OPTIONAL under MINUS" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o MINUS { ?o " q VEC:APPEND
   s" <urn:maybe> ?w OPTIONAL { ?w <urn:maybe> ?v OPTIONAL { { " q VEC:APPEND
   s" ?v <urn:a> ?x } UNION { ?v <urn:b> ?x } } } } }" q VEC:APPEND
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' " e VEC:APPEND
   s" FROM (SELECT " e VEC:APPEND
   s" q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER " e VEC:APPEND
   s" (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM " e VEC:APPEND
   s" (SELECT " e VEC:APPEND
   s" (jsonb_build_object($2,k.id_term(t15.v0),$3,k.id_term(t15.v1)))::text " e VEC:APPEND
   s" AS b FROM (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM " e VEC:APPEND
   s" (SELECT u.s AS v0, u.o AS v1 FROM k.d1_rows AS u " e VEC:APPEND
   s" WHERE u.ok AND u.p = (E'{4}'::bigint[])[1] AND u.s " e VEC:APPEND
   s" IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT " e VEC:APPEND
   s" u.s, u.o FROM k.d2 AS u WHERE u.p = " e VEC:APPEND
   s" (E'{4}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS " e VEC:APPEND
   s" NOT NULL) AS t1 WHERE NOT EXISTS (SELECT 1 FROM " e VEC:APPEND
   s" (SELECT u.s AS v1, u.o AS v2 FROM k.d1_rows AS u " e VEC:APPEND
   s" WHERE u.ok AND u.p = (E'{5}'::bigint[])[1] AND u.s " e VEC:APPEND
   s" IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT " e VEC:APPEND
   s" u.s, u.o FROM k.d2 AS u WHERE u.p = " e VEC:APPEND
   s" (E'{5}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS " e VEC:APPEND
   s" NOT NULL) AS t14 LEFT JOIN (WITH t3 AS MATERIALIZED " e VEC:APPEND
   s" (SELECT t2.v2 AS v2, t2.v3 AS v3, row_number() OVER " e VEC:APPEND
   s" () AS rn FROM (SELECT u.s AS v2, u.o AS v3 FROM " e VEC:APPEND
   s" k.d1_rows AS u WHERE u.ok AND u.p = " e VEC:APPEND
   s" (E'{5}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS " e VEC:APPEND
   s" NOT NULL UNION ALL SELECT u.s, u.o FROM k.d2 AS u " e VEC:APPEND
   s" WHERE u.p = (E'{5}'::bigint[])[1] AND u.s IS NOT " e VEC:APPEND
   s" NULL AND u.o IS NOT NULL) AS t2),t4 AS MATERIALIZED " e VEC:APPEND
   s" (SELECT t9.v2 AS v2, t9.rn AS rn FROM (SELECT t7.* " e VEC:APPEND
   s" FROM t3 AS t7 CROSS JOIN (SELECT u.s AS v3, u.o AS " e VEC:APPEND
   s" v4 FROM k.d1_rows AS u WHERE u.ok AND u.p = " e VEC:APPEND
   s" (E'{1}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS " e VEC:APPEND
   s" NOT NULL UNION ALL SELECT u.s, u.o FROM k.d2 AS u " e VEC:APPEND
   s" WHERE u.p = (E'{1}'::bigint[])[1] AND u.s IS NOT " e VEC:APPEND
   s" NULL AND u.o IS NOT NULL) AS t5 WHERE t7.v3 = t5.v3 " e VEC:APPEND
   s" UNION ALL SELECT t8.* FROM t3 AS t8 CROSS JOIN " e VEC:APPEND
   s" (SELECT u.s AS v3, u.o AS v4 FROM k.d1_rows AS u " e VEC:APPEND
   s" WHERE u.ok AND u.p = ANY(E'{2,3}'::bigint[]) AND u.s " e VEC:APPEND
   s" IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT " e VEC:APPEND
   s" u.s, u.o FROM k.d2 AS u WHERE u.p = " e VEC:APPEND
   s" ANY(E'{2,3}'::bigint[]) AND u.s IS NOT NULL AND u.o " e VEC:APPEND
   s" IS NOT NULL) AS t6 WHERE t8.v3 = t6.v3) AS t9) " e VEC:APPEND
   s" SELECT t12.v2 AS v2 FROM t4 AS t12 UNION ALL SELECT " e VEC:APPEND
   s" t10.v2 FROM (SELECT (w.r).* FROM (SELECT u.r, " e VEC:APPEND
   s" count(*) OVER (PARTITION BY u.rn) AS k FROM (SELECT " e VEC:APPEND
   s" n.*::record AS r, n.rn FROM t3 AS n UNION ALL SELECT " e VEC:APPEND
   s" NULL, t11.rn FROM t4 AS t11) AS u) AS w WHERE w.k = " e VEC:APPEND
   s" 1) AS t10) AS t13 ON t14.v2 = t13.v2 WHERE t14.v1 = " e VEC:APPEND
   s" t1.v1 OFFSET 0)) AS t15 OFFSET 0) AS q) AS r WHERE " e VEC:APPEND
   s" r.n IS NOT NULL" e VEC:APPEND
   q VEC:BYTES IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   e VEC:BYTES T$= ;

\ An OPTIONAL union in an OPTIONAL under an EXISTS is looked up by the outer
\ OPTIONAL's ?v with no kept branches, and the outer OPTIONAL by ?w.
: TEST-NESTED-OPTIONAL-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" an OPTIONAL union in an OPTIONAL under EXISTS is looked up per row"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o FILTER EXISTS { ?o " q VEC:APPEND
   s" <urn:maybe> ?w OPTIONAL { ?w <urn:maybe> ?v OPTIONAL { { " q VEC:APPEND
   s" ?v <urn:a> ?x } UNION { ?v <urn:b> ?x } } } } }" q VEC:APPEND
   q VEC:BYTES IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: sql:str :}
   sql s" MATERIALIZED" STR:COUNT-SUB 0 T=
   sql s" LEFT JOIN LATERAL (" PARENS-AFTER {: outer:str :}
   outer s" .v2 AND u.p = (E'{5}'::bigint[])[1] " STR:COUNT-SUB 2 T=
   outer s" LEFT JOIN LATERAL (" PARENS-AFTER {: inner:str :}
   inner s" .v3 AND u.p = (E'{1}'::bigint[])[1] " STR:COUNT-SUB 2 T=
   inner s" .v3 AND u.p = ANY(E'{2,3}'::bigint[]) " STR:COUNT-SUB 2 T= ;

\ The last OPTIONAL, which a kept EXISTS looks up by ?w, gates on the maybe
\ ?z and meets a side naming ?q's COALESCE: it is still looked up per row.
: TEST-GATING-SIDE-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" an OPTIONAL that gates and a side meets under EXISTS is looked up" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o FILTER EXISTS { ?o " q VEC:APPEND
   s" <urn:maybe> ?w OPTIONAL { ?w <urn:a> ?q } OPTIONAL { ?w " q VEC:APPEND
   s" <urn:b> ?q } OPTIONAL { ?w <urn:a> ?z } OPTIONAL { ?w " q VEC:APPEND
   s" <urn:maybe> ?v . ?v <urn:a> ?z . { ?v <urn:a> ?q } UNION " q VEC:APPEND
   s" { ?v <urn:b> ?x } FILTER (?q != <urn:n:1> && ?q != " q VEC:APPEND
   s" <urn:n:2>) } } }" q VEC:APPEND
   q VEC:BYTES IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: sql:str :}
   sql s" MATERIALIZED" STR:COUNT-SUB 0 T=
   sql s" .* FROM ((" PARENS-AFTER
   s" .v2 AND u.p = (E'{5}'::bigint[])[1] " STR:COUNT-SUB 2 T= ;

\ The last OPTIONAL, which a kept EXISTS looks up by ?w and which does not
\ gate, meets a side naming ?z: it names over the group pinned on ?w.
: TEST-SIDE-OPTIONAL-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" an OPTIONAL a side meets under EXISTS is looked up per row" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?o FILTER EXISTS { ?o " q VEC:APPEND
   s" <urn:maybe> ?w OPTIONAL { ?w <urn:a> ?z } OPTIONAL { ?w " q VEC:APPEND
   s" <urn:b> ?z } OPTIONAL { ?w <urn:maybe> ?v . ?v <urn:a> ?y " q VEC:APPEND
   s" OPTIONAL { ?y <urn:b> ?z } FILTER (?z != <urn:n:1> && ?z " q VEC:APPEND
   s" != <urn:n:2>) } } }" q VEC:APPEND
   q VEC:BYTES IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: sql:str :}
   sql s" MATERIALIZED" STR:COUNT-SUB 0 T=
   sql s" .* FROM ((" PARENS-AFTER
   s" .v2 AND u.p = (E'{5}'::bigint[])[1] " STR:COUNT-SUB 2 T= ;

\ The store text with each subject column slot of shape id indexed, so a
\ walk's further steps from its start are probed.
: S-INDEXED-STORE ( str ^ALLOC:allocator -- str ) {: store:str al:^ :}
   al 0 [type] u8 VEC:NEW {: v:^ :}
   store s\" \"s\": {\"col\": \"s\", \"shape\": \"id\"}"
   s\" \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}"
   v PAIR-REPLACE v VEC:BYTES ;

\ A walk joined to a union of two sources links the union by its ends.
: TEST-UNION-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk after a source union links it by its ends" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor>/<urn:a>* ?o }"
   IN-BRANCH-STORE al S-INDEXED-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   s" WITH RECURSIVE t2r AS (SELECT t1.v0 AS v0, t1.v1 AS v1 FROM (SELECT u.s AS v0, u.o AS v1 FROM k.d1_rows AS u WHERE u.ok AND u.p = (E'{4}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM k.d2 AS u WHERE u.p = (E'{4}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t1),t2s AS (SELECT DISTINCT t2r.v1 AS k FROM t2r),t2w AS (SELECT s.k AS k,p.b AS e FROM t2s AS s JOIN (SELECT u.s AS a,u.o AS b FROM k.d1_rows AS u WHERE u.ok AND u.p = (E'{1}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS NOT NULL) AS p ON p.a = s.k UNION ALL SELECT s.k AS k,p.b AS e FROM t2s AS s JOIN (SELECT u.s AS a,u.o AS b FROM k.d2 AS u WHERE u.p = (E'{1}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS NOT NULL) AS p ON p.a = s.k UNION SELECT w.k,p.b FROM t2w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t4.v3 AS a,t4.v4 AS b FROM (SELECT u.s AS v3, u.o AS v4 FROM k.d1_rows AS u WHERE u.ok AND u.p = (E'{1}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS NOT NULL UNION ALL SELECT u.s, u.o FROM k.d2 AS u WHERE u.p = (E'{1}'::bigint[])[1] AND u.s IS NOT NULL AND u.o IS NOT NULL) AS t4) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT (jsonb_build_object($2,k.id_term(t6.v0),$3,k.id_term(t6.v2)))::text AS b FROM (SELECT t3.v0 AS v0, t5.v2 AS v2 FROM t2r AS t3 CROSS JOIN (SELECT k AS v1,e AS v2 FROM t2w WHERE k <> e UNION ALL SELECT k,k FROM t2s) AS t5 WHERE t3.v1 = t5.v1) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

: TEST-STAR-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a star from no end starts from the pairs, its nodes after by UNION ALL"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:a>* ?o } LIMIT 10"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: u:str :}
   u s" (SELECT p.a AS k,p.b AS e FROM " STR:COUNT-SUB 1 T=
   u s"  WHERE k <> e UNION ALL SELECT k,k FROM " STR:COUNT-SUB 1 T= ;

\ A star from an end a constant or the outer row gives adds its seed by
\ UNION ALL beside the walk's ends that are not the seed.
: TEST-GIVEN-STAR ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an EXISTS over a star to a constant adds its seed by UNION ALL" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?y FILTER EXISTS { ?x <urn:a>* <urn:c> } }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   s"  WHERE (e = k.id($1)) IS NOT TRUE UNION ALL SELECT k FROM "
   STR:COUNT-SUB 1 T=
   s" an EXISTS over a star to the outer row adds its seed by UNION ALL" T-LABEL
   s" SELECT * WHERE { ?s <urn:anchor> ?y FILTER EXISTS { ?x <urn:a>* ?y } }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   s"  WHERE (e = t1.v1) IS NOT TRUE UNION ALL SELECT k FROM "
   STR:COUNT-SUB 1 T= ;

\ A walk from the solutions so far joins its seeds to each source of each
\ branch; later steps join plainly, or LATERAL where an index finds their start.
: TEST-BRANCH-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk over a union of source unions joins the seeds to each source"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:anchor> ?y . ?x (<urn:a>|<urn:b>)+ ?o }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: u:str :}
   u s"  AS s JOIN (" STR:COUNT-SUB 4 T=
   u s"  AS s JOIN (SELECT t" STR:COUNT-SUB 0 T=
   s" a walk steps plainly where no index finds its start, else by a LATERAL"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: unindexed:^ :}
   IN-BRANCH-STORE s\" , \"indexed\": true" s" " unindexed PAIR-REPLACE
   s" SELECT * WHERE { ?x <urn:anchor> ?y . ?x (<urn:a>/<urn:a>)+ ?o }"
   unindexed VEC:BYTES IN-BRANCH-KEYS al PAIR-KEYED-SQL {: q:str :}
   q s" s AS s JOIN (" STR:COUNT-SUB 1 T=
   q s" w AS w JOIN (" STR:COUNT-SUB 1 T=
   q s" CROSS JOIN LATERAL (SELECT * FROM" STR:COUNT-SUB 0 T=
   s" SELECT * WHERE { ?x <urn:anchor> ?y . ?x <urn:a>+ ?o }"
   IN-BRANCH-STORE al S-INDEXED-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   s" w AS w CROSS JOIN LATERAL (SELECT * FROM" STR:COUNT-SUB 1 T= ;

\ A probed walk step's alternative of triples joins per row and meets the
\ step's start in each arm's own WHERE, on indexed columns.
: TEST-ARM-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a probed step's alternative meets its start in each arm" T-LABEL
   s" SELECT ?m ?z WHERE { VALUES ?m { <urn:n:5> <urn:n:1> } ?m (^<urn:a>/(<urn:a>|<urn:b>))+ ?z }"
   REVIEW-STORE al PAIR-SQL {: q:str :}
   q s" CROSS JOIN LATERAL (SELECT t" STR:COUNT-SUB 2 T=
   q s" FROM f.a AS u WHERE u.s = t" STR:COUNT-SUB 2 T=
   q s" FROM f.b AS u WHERE u.s = t" STR:COUNT-SUB 2 T=
   q s" FROM f.q AS u WHERE u.s = t" STR:COUNT-SUB 4 T= ;

\ REVIEW-STORE with a source of urn:a from f.n whose object slot is o, a
\ slot's JSON text.
: A-STORE ( str ^ALLOC:allocator -- str )
   {: o:str al:^ :}
   REVIEW-STORE {: r:str :} al 0 [type] u8 VEC:NEW {: v:^ :}
   r 0 r STR:LEN 2 - STR:SLICE v VEC:APPEND
   s\" ,{\"from\":\"f.n\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":"
   v VEC:APPEND o v VEC:APPEND s" }]}" v VEC:APPEND v VEC:BYTES ;

\ REVIEW-STORE with a source of urn:a whose object is an indexed `num`.
: NUM-A-STORE ( ^ALLOC:allocator -- str )
   s\" {\"col\":\"n\",\"shape\":\"num\",\"indexed\":true}" swap A-STORE ;

\ The statement a walk of an inverse step then an alternative compiles to
\ on store text st.
: ARM-WALK-SQL ( str ^ALLOC:allocator -- str )
   {: st:str al:^ :}
   s" SELECT ?m ?z WHERE { VALUES ?m { <urn:n:5> <urn:n:1> } ?m (^<urn:a>/(<urn:a>|<urn:b>))+ ?z }"
   st al PAIR-SQL ;

\ Asserts statement q joins its walk's further steps plainly, not per row.
: UNPROBED ( str -- ) {: q:str :}
   q s" OFFSET 0) AS p" STR:COUNT-SUB 0 T=
   q s" AS p ON p.a = w.e" STR:COUNT-SUB 1 T= ;

\ A walk whose start sources hold in two shapes reads it generic, which no
\ index finds: its steps join plainly, not per row.
: TEST-GENERIC-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk from a start of two shapes is not probed" T-LABEL
   al NUM-A-STORE al ARM-WALK-SQL UNPROBED ;

\ REVIEW-STORE with no index on the objects of urn:b's sources, f.q's included,
\ whose p is a column.
: B-UNINDEXED-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: v:^ :}
   REVIEW-STORE
   s\" \"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}"
   s\" \"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\"}" v PAIR-REPLACE
   al 0 [type] u8 VEC:NEW {: w:^ :}
   v VEC:BYTES
   s\" \"p\":{\"col\":\"p\",\"shape\":\"id\"},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}"
   s\" \"p\":{\"col\":\"p\",\"shape\":\"id\"},\"o\":{\"col\":\"o\",\"shape\":\"id\"}" w PAIR-REPLACE
   w VEC:BYTES ;

\ A walk is probed only where every source its steps read meets their start
\ bare, and a term or an index finds it in one.
: TEST-WALK-START ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk whose start a literal term and columns hold is not probed" T-LABEL
   s\" {\"term\":{\"type\":\"literal\",\"value\":\"x\"}}" al A-STORE
   al ARM-WALK-SQL UNPROBED
   s" a walk whose start an IRI term and columns hold is not probed" T-LABEL
   s\" {\"term\":{\"type\":\"uri\",\"value\":\"urn:n:9\"}}" al A-STORE
   al ARM-WALK-SQL UNPROBED
   s" a walk whose start a source's `cols` hold is not probed" T-LABEL
   s\" {\"cols\":[{\"col\":\"o1\",\"shape\":\"id\",\"indexed\":true},{\"col\":\"o2\",\"shape\":\"id\",\"indexed\":true}]}"
   al A-STORE al ARM-WALK-SQL UNPROBED
   s" a walk whose start a `digest` column holds is not probed" T-LABEL
   s\" {\"col\":\"o\",\"shape\":\"id\",\"indexed\":true,\"digest\":\"md5\"}"
   al A-STORE al ARM-WALK-SQL UNPROBED
   s" a walk whose start a `lookup` column holds is not probed" T-LABEL
   s\" {\"col\":\"label\",\"shape\":\"id\",\"indexed\":true,\"key\":{\"col\":\"o_ref\",\"set\":\"ks\",\"lookup\":{\"from\":\"f.ol\",\"on\":\"id\"}}}"
   al A-STORE al ARM-WALK-SQL UNPROBED
   s" SELECT ?m ?z WHERE { VALUES ?m { <urn:n:5> <urn:n:1> } ?m (^<urn:a>)+ ?z }"
   {: inv:str :}
   s" an inverse walk whose start one source holds unindexed is probed" T-LABEL
   inv s\" {\"col\":\"o\",\"shape\":\"id\"}" al A-STORE al PAIR-SQL
   s" p.a = w.e OFFSET 0) AS p" STR:COUNT-SUB 1 T=
   s" an inverse walk whose start every source holds unindexed is not probed"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: u:^ :}
   s\" {\"col\":\"o\",\"shape\":\"id\"}" al A-STORE
   s\" \"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}"
   s\" \"o\":{\"col\":\"o\",\"shape\":\"id\"}" u PAIR-REPLACE
   inv u VEC:BYTES al PAIR-SQL UNPROBED
   s" an alternative walk whose start one arm's sources hold unindexed is probed"
   T-LABEL
   s" SELECT ?m ?z WHERE { VALUES ?m { <urn:n:5> <urn:n:1> } ?m (^<urn:a>|^<urn:b>)+ ?z }"
   al B-UNINDEXED-STORE al PAIR-SQL
   s" p.a = w.e OFFSET 0) AS p" STR:COUNT-SUB 1 T=
   s" an inverse walk whose start guarded `cols` entries hold is not probed" T-LABEL
   inv s\" {\"cols\":[{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true,\"guard\":\"g1\"},{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true,\"guard\":\"g2\"}]}"
   al A-STORE al PAIR-SQL UNPROBED
   s" an inverse walk whose start columns of two shapes hold is not probed" T-LABEL
   inv al NUM-A-STORE al PAIR-SQL {: g:str :}
   g s" OFFSET 0) AS p" STR:COUNT-SUB 0 T=
   g s" AS p ON p.a = w.n" STR:COUNT-SUB 1 T=
   s" a walk whose start columns of two shapes of one root hold is probed" T-LABEL
   s\" {\"col\":\"o\",\"shape\":\"idp\",\"indexed\":true}" al A-STORE {: r:str :}
   al 0 [type] u8 VEC:NEW {: v:^ :}
   r s\" \"shapes\":{" s\" \"shapes\":{\"idp\":{\"within\":\"id\"}," v PAIR-REPLACE
   v VEC:BYTES al ARM-WALK-SQL {: q:str :}
   q s" p.a = w.e OFFSET 0) AS p" STR:COUNT-SUB 1 T=
   q s" CROSS JOIN LATERAL (SELECT t" STR:COUNT-SUB 2 T= ;

\ The WHERE group's one walk seed CTE, or first of them, reads union t1 alone
\ and has the columns.
: SEEDED-FROM ( str str ^ALLOC:allocator -- )
   {: group:str cols:str al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { " q VEC:APPEND group q VEC:APPEND s"  }" q VEC:APPEND
   al 0 [type] u8 VEC:NEW {: want:^ :}
   s" WITH RECURSIVE t2r AS (SELECT " want VEC:APPEND
   cols want VEC:APPEND s"  FROM (" want VEC:APPEND
   q VEC:BYTES IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   want VEC:BYTES STR:COUNT-SUB 1 T= ;

: TEST-WALK-SEEDS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk's seeds hold no pattern only its far end connects" T-LABEL
   s" ?s <urn:anchor> ?k . ?o <urn:b> ?m . ?s <urn:a>+ ?o"
   s" t1.v0 AS v0, t1.v1 AS v1" al SEEDED-FROM
   s" a walk both sides bind is seeded from its subject" T-LABEL
   s" ?o <urn:b> ?m . ?s <urn:anchor> ?k . ?s <urn:a>* ?o"
   s" t1.v2 AS v2, t1.v3 AS v3" al SEEDED-FROM
   s" a walk is seeded from the side with a given end" T-LABEL
   s" ?s <urn:anchor> ?k . ?o <urn:b> <urn:c> . ?s <urn:a>? ?o"
   s" t1.v2 AS v2" al SEEDED-FROM
   s" a walk is seeded from the constant a BIND gives its subject alone" T-LABEL
   s" SELECT * WHERE { BIND (<urn:n:7> AS ?x) ?x <urn:a>+ ?y . ?y <urn:b> ?v }"
   REVIEW-STORE al PAIR-SQL
   s" WITH RECURSIVE t1r AS (SELECT ($1) AS v2)," STR:COUNT-SUB 1 T=
   s" a pattern unconnected to a walk joins after it" T-LABEL
   s" ?z <urn:b> <urn:c> . ?s <urn:anchor> ?k . ?s <urn:a>+ ?o"
   s" t1.v1 AS v1, t1.v2 AS v2" al SEEDED-FROM
   s" SELECT * WHERE { ?z <urn:b> <urn:c> . ?s <urn:anchor> ?k . ?s <urn:a>+ ?o }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL
   s" AS t5 CROSS JOIN (SELECT u.s AS v0 FROM" STR:COUNT-SUB 1 T=
   s" a chain of walks is seeded from its first subject" T-LABEL
   s" ?c <urn:b> ?w . ?b <urn:b> ?m . ?a <urn:anchor> ?k . ?b <urn:a>+ ?c . ?a <urn:a>+ ?b"
   s" t1.v4 AS v4, t1.v5 AS v5" al SEEDED-FROM
   s" a walk is seeded without an item binding its end only maybe" T-LABEL
   s" VALUES ?s { <urn:x> UNDEF } ?o <urn:b> ?m . ?s <urn:a>+ ?o"
   s" t1.v1 AS v1, t1.v2 AS v2" al SEEDED-FROM
   s" a walk is seeded without a union an earlier item links only maybe" T-LABEL
   s" ?o <urn:b> ?m . { ?o <urn:anchor> ?k } UNION { ?s <urn:anchor> ?z } ?s <urn:a>+ ?o"
   s" t1.v0 AS v0, t1.v1 AS v1" al SEEDED-FROM ;

\ urn:test:901 from a column subject and from the constant subject
\ urn:test:2, urn:test:902 from a column subject, all of one root.
: CONST-START-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"sparql_test.id\", \"out\": \"sparql_test.id_term\", \"type\": \"bigint\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"rv.e1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:901\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"rv.e2\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:2\"}}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:901\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"rv.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:test:902\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

: TEST-CONST-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk's first step over a source's constant start reads an through `in`"
   T-LABEL
   s" SELECT ?o WHERE { ?y <urn:test:902> ?x . ?x (<urn:test:901>|<urn:test:902>)+ ?o }"
   CONST-START-STORE al PAIR-SQL {: u:str :}
   u s" , AS an" STR:COUNT-SUB 0 T=
   u s\" sparql_test.id(E'{\"type\":\"uri\",\"value\":\"urn:test:2\"}'::jsonb) AS an"
   STR:COUNT-SUB 1 T= ;

: TEST-FILTERED-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" a FILTER on a walk's seeds is in their CTE alone" T-LABEL
   s" SELECT ?o WHERE { ?s <urn:p:1> ?v . ?s <urn:seed>+ ?o FILTER(?v = <urn:c>) }"
   src al PAIR-SQL {: u:str :}
   u s" t2r AS (SELECT t1.s AS v0 FROM t.facts AS t1 WHERE t1.o = t.id($1) AND t1.s IS NOT NULL)"
   STR:COUNT-SUB 1 T=
   u s" t.id(" STR:COUNT-SUB 1 T=
   s" a FILTER on the seeds of a walk in a GRAPH reads the group's graph" T-LABEL
   al 0 [type] u8 VEC:NEW {: graphed:^ :}
   src s\" null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\""
   s\" {\"type\": \"uri\", \"value\": \"urn:g\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\""
   graphed PAIR-REPLACE
   s" SELECT ?o WHERE { ?s <urn:p:1> ?v GRAPH <urn:g> { ?s <urn:seed>+ ?o } FILTER EXISTS { ?v <urn:p:1> ?s } }"
   graphed VEC:BYTES al PAIR-SQL
   s" WHERE EXISTS (SELECT 1 FROM t.facts AS " STR:COUNT-SUB 1 T= ;

\ A store whose urn:p:1 and urn:p:2 read tables f.t1 and f.t6, named as
\ the plan names aliases, and urn:seed reads t.facts.
: ALIAS-NAMED-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"f.t1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"f.t6\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A store whose urn:p:K reads table f.pK, K 1 to 3, and urn:seed reads
\ t.facts.
: TABLES-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"f.p1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"f.p2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"f.p3\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:3\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ Checks that u writes k each of nameR, nameS and nameW.
: WALK-SETS ( str n -- ) {: u:str k:n :}
   u s" r AS (SELECT " STR:COUNT-SUB k T=
   u s" s AS (SELECT DISTINCT " STR:COUNT-SUB k T=
   u s" w AS (SELECT " STR:COUNT-SUB k T= ;

\ Walks seeded from the solutions so far write one nameR, nameS and nameW
\ where their rests are one, and two where the rests or walks differ.
: TEST-SHARED-REST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" walks with one rest share their CTEs" T-LABEL
   s" SELECT * WHERE { { ?s <urn:p:1> <urn:c> . ?s <urn:seed>+ ?o } UNION { ?t <urn:p:1> <urn:c> . ?t <urn:seed>+ ?u } }"
   src al S-INDEXED-STORE al PAIR-SQL
   s" WITH RECURSIVE t2r AS (SELECT t1.s AS v0 FROM t.facts AS t1 WHERE t1.o = t.id($1) AND t1.s IS NOT NULL),t2s AS (SELECT DISTINCT t2r.v0 AS k FROM t2r),t2w AS (SELECT s.k AS k,p.b AS e FROM t2s AS s JOIN (SELECT t3.s AS a,t3.o AS b FROM t.facts AS t3 WHERE t3.s IS NOT NULL AND t3.o IS NOT NULL) AS p ON p.a = s.k UNION SELECT w.k,p.b FROM t2w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t3.s AS a,t3.o AS b FROM t.facts AS t3 WHERE t3.s IS NOT NULL AND t3.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p),t9 AS MATERIALIZED (SELECT t4.v0 AS v0, t5.v1 AS v1, t.id(NULL::jsonb) AS v4, t.id(NULL::jsonb) AS v5 FROM t2r AS t4 CROSS JOIN (SELECT k AS v0,e AS v1 FROM t2w) AS t5 WHERE t4.v0 = t5.v0 UNION ALL SELECT t.id(NULL::jsonb), t.id(NULL::jsonb), t7.v0, t8.v5 FROM t2r AS t7 CROSS JOIN (SELECT k AS v4,e AS v5 FROM t2w) AS t8 WHERE t7.v0 = t8.v4) SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(60+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t11.v0),$4,t.term(t11.v1),$5,t.term(t11.v4),$6,t.term(t11.v5)))::text AS b FROM (SELECT t10.v0 AS v0, t10.v1 AS v1, t10.v4 AS v4, t10.v5 AS v5 FROM t9 AS t10) AS t11 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" walks whose rests differ by a constant write their own CTEs" T-LABEL
   s" SELECT * WHERE { { ?s <urn:p:1> <urn:c> . ?s <urn:seed>+ ?o } UNION { ?t <urn:p:1> <urn:d> . ?t <urn:seed>+ ?u } }"
   src al PAIR-SQL 2 WALK-SETS
   s" walks whose rests hold gated copies, one but for names, share their CTEs" T-LABEL
   s" SELECT * WHERE { { ?x <urn:p> ?m OPTIONAL { ?x <urn:q> ?a } OPTIONAL { ?a <urn:q> ?z } ?x <urn:p>+ ?o } UNION { ?y <urn:p> ?n OPTIONAL { ?y <urn:q> ?b } OPTIONAL { ?b <urn:q> ?w } ?y <urn:p>+ ?u } }"
   SLOTS-STORE al PAIR-SQL {: gated:str :}
   gated s" (WITH t" STR:COUNT-SUB 1 T=  gated 1 WALK-SETS
   s" walks whose rests read tables named as aliases write their own CTEs" T-LABEL
   s" SELECT * WHERE { { ?s <urn:p:1> ?x . ?s <urn:seed>+ ?o } UNION { ?t <urn:p:2> ?y . ?t <urn:seed>+ ?u } }"
   ALIAS-NAMED-STORE al PAIR-SQL 2 WALK-SETS
   s" walks whose rests read the statement's CTEs apart write their own CTEs" T-LABEL
   s" SELECT * WHERE { { { { ?s <urn:p:1> ?x } UNION { ?s <urn:p:2> ?x } } ?s <urn:seed>+ ?o } UNION { { { ?t <urn:p:1> ?y } UNION { ?t <urn:p:3> ?y } } ?t <urn:seed>+ ?u } }"
   TABLES-STORE al PAIR-SQL 2 WALK-SETS
   s" walks whose rests bind a volatile call write their own CTEs" T-LABEL
   s" SELECT * WHERE { { ?s <urn:p:1> ?x . BIND(STRUUID() AS ?r) ?s <urn:seed>+ ?o } UNION { ?t <urn:p:1> ?y . BIND(STRUUID() AS ?r) ?t <urn:seed>+ ?u } }"
   src al PAIR-SQL 2 WALK-SETS
   s" walks seeded from a rest's subject and its object write their own CTEs" T-LABEL
   s" SELECT * WHERE { { ?s <urn:p:1> ?x . ?s <urn:seed>+ ?o } UNION { ?t <urn:p:1> ?y . ?y <urn:seed>+ ?u } }"
   src al PAIR-SQL 2 WALK-SETS
   s" star walks of one rest whose seeds only one tests as nodes write their own CTEs" T-LABEL
   s" SELECT ?s ?k ?o ?t ?y ?u WHERE { { ?s <urn:p:1> ?x . BIND(?x AS ?k) ?k <urn:seed>* ?o } UNION { ?t <urn:p:1> ?y . ?y <urn:seed>* ?u } }"
   src al PAIR-SQL 2 WALK-SETS ;

\ The query on IN-ROW-STORE reads k.fact_rows where ok once, as t1, its key
\ match once.
: ONE-WIDE-ROW ( str ^ALLOC:allocator -- )
   {: q:str al:^ :}
   q IN-ROW-STORE IN-ROW-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" (SELECT u.p AS c1, u.predicate AS c2, u.id AS c3, u.s AS c4 FROM k.fact_rows AS u WHERE u.ok) AS t1 WHERE "
   STR:COUNT-SUB 1 T=
   got s" WHERE u.ok)" STR:COUNT-SUB 1 T=
   got s" FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS"
   STR:COUNT-SUB 0 T=
   got s" t1.c1 = ANY(E'{1,2,3}'::bigint[])"
   STR:COUNT-SUB 1 T=
   got s"  = ANY(" STR:COUNT-SUB 1 T= ;

\ A later triple's keyed IN list limits a row to F where c is true, one key
\ match; one past a built or volatile BIND opens a row of its own.
: TEST-IN-ROW ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a row a later triple's IN list keys reads F where c is true once" T-LABEL
   s" SELECT ?f WHERE { VALUES ?p { <urn:a> <urn:b> } ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   al ONE-WIDE-ROW
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER (?p IN (<urn:a>, <urn:b>)) }"
   al ONE-WIDE-ROW
   s" a row a triple past a volatile BIND would key reads from" T-LABEL
   s\" SELECT ?f ?x WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s . BIND(CONCAT(STR(?s), STRUUID()) AS ?x) ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <urn:a> }"
   IN-ROW-STORE IN-ROW-KEYS al PAIR-KEYED-SQL {: b:str :}
   b s" (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 WHERE "
   STR:COUNT-SUB 1 T=
   b s" WHERE u.ok)" STR:COUNT-SUB 1 T=
   b s" (SELECT u.id AS c1, u.p AS c2 FROM k.fact_rows AS u WHERE u.ok) AS t4 " STR:COUNT-SUB 1 T=
   b s" t4.c2 = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   s" a triple past a built BIND keys a row of its own, the first row in a stand" T-LABEL
   s\" SELECT ?f ?x WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s . BIND(CONCAT(STR(?s), \"x\") AS ?x) ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <urn:a> }"
   IN-ROW-STORE IN-ROW-KEYS al PAIR-KEYED-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,k.id_term(t5.v0),$4,t5.v2))::text AS b FROM (SELECT t2.v0 AS v0, t3.v2 AS v2 FROM (SELECT t1.c1 AS v0, t1.c2 AS v1 FROM (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 WHERE t1.c1 IS NOT NULL AND t1.c2 IS NOT NULL OFFSET 0) AS t2 CROSS JOIN LATERAL (SELECT sparql.concat(1000000,ARRAY[sparql.str(k.id_term(t2.v1)),$1]::jsonb[],ARRAY[1,2]::int[]) AS v2 OFFSET 0) AS t3 CROSS JOIN (SELECT u.id AS c1, u.p AS c2 FROM k.fact_rows AS u WHERE u.ok) AS t4 WHERE t4.c2 = (E'{1}'::bigint[])[1] AND t2.v0 = t4.c1) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a row opened past an unlinked driver keeps its key match" T-LABEL
   s" SELECT * WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s . ?s <urn:e> ?o . ?o <urn:t> ?z . ?f <urn:a> ?v }"
   IN-LATE-STORE IN-LATE-KEYS al PAIR-KEYED-SQL {: c:str :}
   c s" (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 "
   STR:COUNT-SUB 1 T=
   c s" WHERE u.ok)" STR:COUNT-SUB 1 T=
   c s" (SELECT u.id AS c1, u.p AS c2, u.v AS c3 FROM k.fact_rows AS u WHERE u.ok) AS t7 " STR:COUNT-SUB 1 T=
   c s" t7.c2 = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 1 T= ;

\ Sources with `scope` whose subjects meet: rdf:type urn:T of the unique
\ k.fact_rows id, urn:label of the unique k.label_rows id, and k.direct_rows
\ keyed on its predicate; urn:plain of k.plain, without `scope`.
: JOIN-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:T\"}}}, {\"rows\": {\"from\": \"k.label_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.direct_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.plain\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:plain\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ JOIN-STORE's keys text.
: JOIN-KEYS ( -- str ) s\" {\"predicates\": {\"urn:p\": \"{1}\"}}" ;

\ The query on JOIN-STORE reads k.fact_rows where ok, d untested, and
\ k.direct_rows by key.
: FACT-WIDE ( str ^ALLOC:allocator -- )
   {: q:str al:^ :}
   q JOIN-STORE JOIN-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" (SELECT u.id AS c1 FROM k.fact_rows AS u WHERE u.ok) AS " STR:COUNT-SUB 1 T=
   got s" (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM k.direct_rows AS u WHERE u.ok) AS "
   STR:COUNT-SUB 1 T=
   got s" u.ok AND u.scope" STR:COUNT-SUB 0 T=
   got s" .c2 = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 1 T= ;

\ The query on JOIN-STORE tests k.fact_rows' scope.
: FACT-SCOPED ( str ^ALLOC:allocator -- )
   {: q:str al:^ :}
   q JOIN-STORE JOIN-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" (SELECT u.id AS c1 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS "
   STR:COUNT-SUB 1 T=
   got s" FROM k.fact_rows AS u WHERE u.ok) AS " STR:COUNT-SUB 0 T= ;

\ A read of a subject a keyed read of a source with `scope` binds in the
\ relation, in either order, reads F where c is true; so does the second
\ of two unkeyed reads of one subject. An OPTIONAL's read, a read of a
\ variable that read binds as an object, and one of a subject only a source
\ without `scope` binds test d.
: TEST-SCOPE-JOIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a subject a later keyed read binds is read without its scope" T-LABEL
   s" SELECT ?o WHERE { ?f a <urn:T> ; <urn:p> ?o }" al FACT-WIDE
   s" the same two triples reversed read the same" T-LABEL
   s" SELECT ?o WHERE { ?f <urn:p> ?o . ?f a <urn:T> }" al FACT-WIDE
   s" the second of two unkeyed reads of a subject tests no scope" T-LABEL
   s" SELECT ?l WHERE { ?f a <urn:T> ; <urn:label> ?l }"
   JOIN-STORE JOIN-KEYS al PAIR-KEYED-SQL {: c:str :}
   c s" u.ok AND u.scope) AS t1 " STR:COUNT-SUB 1 T=
   c s" WHERE u.ok) AS t2 " STR:COUNT-SUB 1 T=
   s" an OPTIONAL's read after a keyed one tests its scope" T-LABEL
   s" SELECT ?o WHERE { ?f <urn:p> ?o OPTIONAL { ?f a <urn:T> } }"
   al FACT-SCOPED
   s" a read of a keyed read's object tests its scope" T-LABEL
   s" SELECT ?x WHERE { ?x <urn:p> ?f . ?f a <urn:T> }" al FACT-SCOPED
   s" a source without scope anchors no subject" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:plain> <urn:x> . ?f a <urn:T> }"
   al FACT-SCOPED ;

\ One source k.quad, its predicate keyed on set predicates.
: FETCH-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"from\": \"k.quad\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ urn:a multi-valued, urn:f and urn:g single-valued, urn:o with no fan.
: FETCH-KEYS ( -- str )
   s\" {\"predicates\": {\"urn:k\": {\"keys\": \"{1}\", \"ends\": [50, 50]}, \"urn:a\": {\"keys\": \"{2}\", \"ends\": [1000, 10]}, \"urn:f\": {\"keys\": \"{3}\", \"ends\": [100, 100]}, \"urn:g\": {\"keys\": \"{4}\", \"ends\": [100, 100]}, \"urn:o\": \"{5}\"}}" ;

\ FETCH-KEYS with urn:f's rows twice its subjects and urn:g's one more.
: TWICE-KEYS ( -- str )
   s\" {\"predicates\": {\"urn:k\": {\"keys\": \"{1}\", \"ends\": [50, 50]}, \"urn:a\": {\"keys\": \"{2}\", \"ends\": [1000, 10]}, \"urn:f\": {\"keys\": \"{3}\", \"ends\": [200, 100]}, \"urn:g\": {\"keys\": \"{4}\", \"ends\": [201, 100]}, \"urn:o\": \"{5}\"}}" ;

: STRING-KEYS ( -- str )
   s\" {\"predicates\": {\"urn:k\": \"{1}\", \"urn:a\": \"{2}\", \"urn:f\": \"{3}\", \"urn:g\": \"{4}\", \"urn:o\": \"{5}\"}}" ;

\ The query compiled on FETCH-STORE with fans and with only strings.
: FETCH-SQL ( str ^ALLOC:allocator -- str str )
   {: q:str al:^ :}
   q FETCH-STORE FETCH-KEYS al PAIR-KEYED-SQL
   q FETCH-STORE STRING-KEYS al PAIR-KEYED-SQL ;

\ A single-valued read of a subject a fanned read binds, in a run with a
\ given end or under a LIMIT with no ORDER BY, follows the run in a fence of
\ its own, with the reads that hang only on its object; without either,
\ with a FILTER on its object alone or with no fans, it joins as before.
: TEST-FETCH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" two fetches each take a fence, the FILTER on both after them" T-LABEL
   s" SELECT ?f1 ?f2 WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?f1 . ?y <urn:g> ?f2 FILTER(?f1 != ?f2) }"
   al FETCH-SQL {: fans:str strings:str :}
   fans s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 2 T=
   strings s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 0 T=
   fans s" OFFSET 0) AS t6 WHERE t1.p = " STR:COUNT-SUB 1 T=
   fans s" AND (t4.v2 <> t6.v3) AND " STR:COUNT-SUB 1 T=
   s" a fetch's fence carries the read that hangs on its object" T-LABEL
   s" SELECT ?d WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?st . ?st <urn:o> ?d }"
   al FETCH-SQL {: cf:str cs:str :}
   cf s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 1 T=
   cs s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 0 T=
   cf s" (SELECT t4.o AS v3 FROM k.quad AS t3 CROSS JOIN k.quad AS t4 WHERE " STR:COUNT-SUB 1 T=
   s" a run with no restricted item has no fetch" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:a> ?y . ?y <urn:f> ?f }" al FETCH-SQL T$=
   s" a LIMIT with no ORDER BY makes a fetch without a restricted item" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:a> ?y . ?y <urn:f> ?f } LIMIT 10"
   al FETCH-SQL {: lf:str ls:str :}
   lf s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 1 T=
   ls s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 0 T=
   s" SELECT ?f WHERE { ?x <urn:a> ?y . ?y <urn:f> ?f } ORDER BY ?f LIMIT 10"
   al FETCH-SQL T$=
   s" a FILTER on the object alone makes no fetch" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?f FILTER(?f != <urn:z>) }"
   al FETCH-SQL T$=
   s" an object a later run joins on makes no fetch" T-LABEL
   s" SELECT ?w WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?f BIND(1 AS ?one) ?f <urn:o> ?w . ?w <urn:o> <urn:C> }"
   al FETCH-SQL T$=
   s" an object read by an item holding another shared variable makes no fetch" T-LABEL
   s" SELECT ?st WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?st . ?st <urn:o> ?x }"
   al FETCH-SQL T$=
   s" a subject bound only after the read makes no fetch" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:k> <urn:K> . ?y <urn:f> ?f . ?x <urn:a> ?y }"
   al FETCH-SQL T$=
   s" an object an OPTIONAL may bind makes no fetch" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:k> <urn:K> OPTIONAL { ?x <urn:o> ?f } ?x <urn:a> ?y . ?y <urn:f> ?f } LIMIT 10"
   al FETCH-SQL T$=
   s" an object a BIND after the run reads makes no fetch" T-LABEL
   s" SELECT ?w WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?f BIND(?f AS ?g) ?g <urn:o> ?w . ?w <urn:o> <urn:C> }"
   al FETCH-SQL T$=
   s" an object a pattern after its group joins on makes no fetch" T-LABEL
   s" SELECT ?w WHERE { ?x <urn:k> <urn:K> . { ?x <urn:a> ?y . ?y <urn:f> ?f FILTER(?y != <urn:z>) } ?f <urn:o> ?w . ?w <urn:o> <urn:C> }"
   al FETCH-SQL T$=
   s" a group a pattern before joins on fetches as its flat run" T-LABEL
   s" SELECT ?w WHERE { ?x <urn:k> <urn:K> . ?f <urn:o> ?w . { ?x <urn:a> ?y . ?y <urn:f> ?f FILTER(?y != <urn:z>) } }"
   al FETCH-SQL drop
   s" SELECT ?w WHERE { ?x <urn:k> <urn:K> . ?f <urn:o> ?w . ?x <urn:a> ?y . ?y <urn:f> ?f FILTER(?y != <urn:z>) }"
   al FETCH-SQL drop T$=
   s" a carried variable a later run joins on makes no fetch" T-LABEL
   s" SELECT ?w WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?f . ?f <urn:o> ?w BIND(1 AS ?one) ?w <urn:o> <urn:C> }"
   al FETCH-SQL T$=
   s" a carried variable an OPTIONAL may bind makes no fetch" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:k> <urn:K> OPTIONAL { ?x <urn:o> ?w } ?x <urn:a> ?y . ?y <urn:f> ?f . ?f <urn:o> ?w } LIMIT 10"
   al FETCH-SQL T$=
   s" a fan of twice its subjects makes a fetch, one more row none" T-LABEL
   s" SELECT ?f WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:f> ?f }"
   FETCH-STORE TWICE-KEYS al PAIR-KEYED-SQL
   s" CROSS JOIN LATERAL (SELECT" STR:COUNT-SUB 1 T=
   s" SELECT ?f WHERE { ?x <urn:k> <urn:K> . ?x <urn:a> ?y . ?y <urn:g> ?f }"
   {: q:str :}  q FETCH-STORE TWICE-KEYS al PAIR-KEYED-SQL
   q FETCH-STORE STRING-KEYS al PAIR-KEYED-SQL T$= ;

\ A nested group whose FILTER reads only variables its triples name joins
\ its parent; one that reads another, or calls EXISTS, stays a sub-SELECT.
: TEST-GROUP-FILTER-JOINED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a group whose FILTER reads its triples' variables joins" T-LABEL
   s" SELECT * WHERE { ?x <urn:k> ?y { ?y <urn:a> ?f FILTER(?f != <urn:z>) { ?f <urn:o> ?w } } }"
   FETCH-STORE STRING-KEYS al PAIR-KEYED-SQL
   s" (SELECT t" STR:COUNT-SUB 1 T=
   s" a group whose FILTER reads a variable outside it stays a sub-SELECT"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:k> ?y { ?y <urn:a> ?f FILTER(?f != ?x) } }"
   FETCH-STORE STRING-KEYS al PAIR-KEYED-SQL
   s" (SELECT t" STR:COUNT-SUB 2 T=
   s" a group whose FILTER calls EXISTS stays a sub-SELECT" T-LABEL
   s" SELECT * WHERE { ?x <urn:k> ?y { ?y <urn:a> ?f FILTER EXISTS { ?f <urn:o> ?y } } }"
   FETCH-STORE STRING-KEYS al PAIR-KEYED-SQL
   s" (SELECT t" STR:COUNT-SUB 2 T= ;

\ Sources with `scope`: urn:label of the unique k.node_rows id, and two of
\ one `rows` F, k.fact_rows: rdf:subject where ok, of the unique id, and
\ the direct triples where direct_ok, keyed on their predicate.
: HELD-UNION-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.node_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"direct_ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A branch of a union whose subject an in-scope read of the union's group
\ holds reads its rows without d; one whose subject no read of its group
\ holds, an OPTIONAL's included, tests d.
: TEST-SCOPE-UNION ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" (u.direct_ok AND u.s IS NOT NULL AND u.predicate IS NOT NULL AND u.o IS NOT NULL) FROM k.fact_rows AS u)"
   {: free:str :}
   s" (u.direct_ok AND u.scope AND u.s IS NOT NULL AND u.predicate IS NOT NULL AND u.o IS NOT NULL) FROM k.fact_rows AS u)"
   {: kept:str :}
   s" a union branch of a subject an in-scope read holds tests no scope"
   T-LABEL
   s" SELECT ?o WHERE { ?m <urn:label> ?l . ?m ?p ?o }"
   HELD-UNION-STORE JOIN-KEYS al PAIR-KEYED-SQL {: a:str :}
   a s" (SELECT u.id AS c1, u.label AS c2 FROM k.node_rows AS u WHERE u.ok AND u.scope) AS t1 "
   STR:COUNT-SUB 1 T=
   a free STR:COUNT-SUB 1 T=  a s" u.scope" STR:COUNT-SUB 1 T=
   s" a union branch of a subject no read holds tests its scope" T-LABEL
   s" SELECT ?o WHERE { ?m ?p ?o }"
   HELD-UNION-STORE JOIN-KEYS al PAIR-KEYED-SQL {: b:str :}
   b kept STR:COUNT-SUB 1 T=  b free STR:COUNT-SUB 0 T=
   s" an OPTIONAL's union branch of a subject read outside it tests its scope"
   T-LABEL
   s" SELECT ?o WHERE { ?m <urn:label> ?l OPTIONAL { ?m ?p ?o } }"
   HELD-UNION-STORE JOIN-KEYS al PAIR-KEYED-SQL {: c:str :}
   c s" WHERE u.direct_ok AND u.scope AND " STR:COUNT-SUB 1 T=
   c s" WHERE u.direct_ok AND " STR:COUNT-SUB 1 T= ;

\ Two sources with `scope`: urn:a of k.a_rows, its subject the constant urn:s,
\ and urn:b of k.b_rows, its subject column s.
: TERM-SUBJECT-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"k.a_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:s\"}}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.b_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ The query on TERM-SUBJECT-STORE tests both sources' scope.
: BOTH-SCOPED ( str ^ALLOC:allocator -- )
   {: q:str al:^ :}
   q TERM-SUBJECT-STORE s" {}" al PAIR-KEYED-SQL {: got:str :}
   got s" (SELECT u.o AS c1 FROM k.a_rows AS u WHERE u.ok AND u.scope) AS "
   STR:COUNT-SUB 1 T=
   got s" (SELECT u.s AS c1, u.o AS c2 FROM k.b_rows AS u WHERE u.ok AND u.scope) AS "
   STR:COUNT-SUB 1 T=
   got s" WHERE u.ok) AS " STR:COUNT-SUB 0 T= ;

\ A source's constant subject is in no subject column, so a read of it
\ neither proves another read's scope nor has its own proved, in either
\ order.
: TEST-SCOPE-TERM ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a constant subject proves no later read's scope" T-LABEL
   s" SELECT ?s ?x ?y WHERE { ?s <urn:a> ?x . ?s <urn:b> ?y }" al BOTH-SCOPED
   s" a read of a constant subject a column binds tests its scope" T-LABEL
   s" SELECT ?s ?x ?y WHERE { ?s <urn:b> ?y . ?s <urn:a> ?x }" al BOTH-SCOPED ;

\ urn:a of k.t, `rows` with `scope` d, and urn:b of its `from` written as
\ a FROM item, its object keyed; both on the unique subject column id.
: SHARED-ROW-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"keys\": {\"objects\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.t\", \"where\": \"ok\", \"scope\": \"d\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM k.t AS u WHERE u.ok AND u.d)\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"v\", \"shape\": \"id\", \"key\": {\"col\": \"kv\", \"set\": \"objects\"}, \"indexed\": true}}]}" ;

\ A row two sources' reads share keeps the scope test of the one with
\ `scope` where only the other's key holds a constant.
: TEST-SCOPE-SHARED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a key of a source without scope keeps a shared row's scope" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> <urn:y> . ?s <urn:b> <urn:x> }"
   SHARED-ROW-STORE s\" {\"objects\": {\"urn:x\": \"{1}\"}}" al PAIR-KEYED-SQL
   {: got:str :}
   got s" (SELECT u.id AS c1, u.o AS c2, u.kv AS c3 FROM k.t AS u WHERE u.ok AND u.d) AS " STR:COUNT-SUB 1 T=
   got s" WHERE u.ok) AS " STR:COUNT-SUB 0 T= ;

\ Sources with `scope`: rdf:type urn:T of k.node_rows, and two whose `follows`
\ lists their object column: rdf:subject of k.fact_rows, k.pair_rows in urn:g.
: FOLLOWS-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"k.node_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:T\"}}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\", \"follows\": [\"s\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.pair_rows\", \"where\": \"ok\", \"scope\": \"scope\", \"follows\": [\"a\"]}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g\"}, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"col\": \"b\", \"shape\": \"id\", \"indexed\": true}, \"o\": {\"col\": \"a\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ The query's statement on FOLLOWS-STORE.
: FOLLOWS-SQL ( str ^ALLOC:allocator -- str ) FOLLOWS-STORE swap PAIR-SQL ;

\ A read whose variable at a column its `follows` lists a read with `scope`
\ holds as a subject reads F where c is true; one of a variable no read
\ holds yet, or at a column `follows` does not list, tests d.
: TEST-SCOPE-FOLLOWS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a held variable at a follows column is read without its scope" T-LABEL
   s" SELECT ?st WHERE { ?m a <urn:T> . ?st <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?m }"
   al FOLLOWS-SQL {: a:str :}
   a s" (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok) AS t2 "
   STR:COUNT-SUB 1 T=
   a s" FROM k.node_rows AS u WHERE u.ok AND u.scope) AS t1 " STR:COUNT-SUB 1 T=
   s" a follows column no read holds tests its scope" T-LABEL
   s" SELECT ?st ?m WHERE { ?st <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?m }"
   al FOLLOWS-SQL
   s" (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 "
   STR:COUNT-SUB 1 T=
   s" a held object at a listed column is read without its scope" T-LABEL
   s" SELECT ?st WHERE { ?m a <urn:T> . GRAPH <urn:g> { ?st ?q ?m } }"
   al FOLLOWS-SQL
   s" (SELECT u.id AS c1, u.b AS c2, u.a AS c3 FROM k.pair_rows AS u WHERE u.ok) AS t2 "
   STR:COUNT-SUB 1 T=
   s" a held predicate at a column follows does not list tests its scope"
   T-LABEL
   s" SELECT ?st WHERE { ?m a <urn:T> . GRAPH <urn:g> { ?st ?m ?x } }"
   al FOLLOWS-SQL
   s" (SELECT u.id AS c1, u.b AS c2, u.a AS c3 FROM k.pair_rows AS u WHERE u.ok AND u.scope) AS t2 "
   STR:COUNT-SUB 1 T= ;

\ Sources with `scope`, each its subject the unique column id: rdf:type
\ urn:T of k.node_rows; rdf:subject of k.fact_rows, its object column s,
\ which its `follows` lists; and urn:link of k.link_rows, its object column
\ t, which no `follows` lists.
: FOLLOWS-UNION-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"k.node_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:T\"}}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\", \"follows\": [\"s\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.link_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:link\"}}, \"o\": {\"col\": \"t\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A union branch whose variable at a column its `follows` lists an
\ in-scope read of the union's group holds as a subject reads F where c is
\ true; a branch reading it at a column no `follows` lists, and an
\ OPTIONAL's branch, test d.
: TEST-SCOPE-FOLLOWS-UNION ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union branch of a held variable at a follows column tests no scope"
   T-LABEL
   s" SELECT ?st WHERE { ?m a <urn:T> . ?st ?p ?m }"
   FOLLOWS-UNION-STORE al PAIR-SQL {: a:str :}
   a s" (u.ok AND u.id IS NOT NULL AND u.s IS NOT NULL) FROM k.fact_rows AS u "
   STR:COUNT-SUB 1 T=
   s" a union branch at a column no follows lists tests its scope" T-LABEL
   a s" (u.ok AND u.scope AND u.id IS NOT NULL AND u.t IS NOT NULL) FROM k.link_rows AS u)"
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL's union branch at a follows column tests its scope" T-LABEL
   s" SELECT ?st WHERE { ?m a <urn:T> OPTIONAL { ?st ?p ?m } }"
   FOLLOWS-UNION-STORE al PAIR-SQL
   s" CROSS JOIN k.fact_rows AS u WHERE u.ok AND u.scope AND "
   STR:COUNT-SUB 1 T= ;


\ Source urn:label of `rows` k.node_rows, with `scope`, its subject the
\ unique column id keyed on id in set ks.
: KEYED-NODE-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"keys\": {\"ks\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.node_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true, \"key\": {\"col\": \"id\", \"set\": \"ks\"}}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ `rows` sources: k.fact_rows of rdf:subject, its object column s in
\ `follows`, and of urn:assertion, its object column the boolean assertion,
\ and k.link_rows of urn:link and k.choice_rows of urn:choice, each by its
\ indexed subject id.
: KEY-CHAIN-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}, \"flag\": {\"in\": \"k.flag\", \"out\": \"k.flag_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#boolean\"], \"type\": \"boolean\"}}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\", \"follows\": [\"s\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:assertion\"}}, \"o\": {\"col\": \"assertion\", \"shape\": \"flag\"}}, {\"rows\": {\"from\": \"k.choice_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:choice\"}}, \"o\": {\"col\": \"choice\", \"shape\": \"text\"}}, {\"rows\": {\"from\": \"k.link_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:link\"}}, \"o\": {\"col\": \"t\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A read of `rows` F whose indexed subject, or a column its `follows` lists,
\ the query gives by constants, through any reader of its row, reads F by
\ that comparison and c, in a fence, and tests d outside it, as a constant
\ subject's EXISTS does.
: TEST-KEY-FENCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" {\"ks\": {\"urn:x:1\": \"{1}\", \"urn:x:2\": \"{2}\"}}" {: ks:str :}
   s" a constant subject is read by its key and c in the fence" T-LABEL
   s" SELECT ?o WHERE { <urn:x:1> <urn:label> ?o }"
   KEYED-NODE-STORE ks al PAIR-KEYED-SQL
   s" LATERAL (SELECT u.id AS c1, u.label AS c2 FROM k.node_rows AS u WHERE u.ok AND u.id = (E'{1}'::bigint[])[1] OFFSET 0) AS t1 WHERE t1.c1 = "
   STR:COUNT-SUB 1 T=
   s" a VALUES list of ids is read by its key and c" T-LABEL
   s" SELECT ?o WHERE { VALUES ?s { <urn:x:1> <urn:x:2> } ?s <urn:label> ?o }"
   KEYED-NODE-STORE ks al PAIR-KEYED-SQL
   s" FROM k.node_rows AS u WHERE u.ok AND u.id = ANY(E'{1,2}'::bigint[]) OFFSET 0) AS t1 WHERE t1.c1 = "
   STR:COUNT-SUB 1 T=
   s" a constant at a follows column is read by it and c, d outside" T-LABEL
   s" SELECT ?st WHERE { ?st <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> }"
   al FOLLOWS-SQL
   s" LATERAL (SELECT u.scope AS c1, u.id AS c2, u.s AS c3 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) OFFSET 0) AS t1 WHERE t1.c1 AND "
   STR:COUNT-SUB 1 T=
   s" a FILTER giving an end is read by it and c and is kept" T-LABEL
   s" SELECT ?st WHERE { ?st <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?m FILTER(?m = <urn:x:1>) }"
   al FOLLOWS-SQL
   s" FROM k.fact_rows AS u WHERE u.ok AND u.s IN (k.id($1)) OFFSET 0) AS t1 WHERE t1.c1 AND t1.c3 = k.id($1) "
   STR:COUNT-SUB 1 T=
   s" a union arm of a constant subject reads F by it, its ok unchanged"
   T-LABEL
   s" SELECT ?p ?o WHERE { <urn:x:1> ?p ?o }" FOLLOWS-UNION-STORE al PAIR-SQL
   s" (u.ok AND u.scope AND u.id = k.id($1) AND u.s IS NOT NULL) FROM LATERAL (SELECT * FROM k.fact_rows AS u WHERE u.id = k.id($1) OFFSET 0) AS u "
   STR:COUNT-SUB 1 T=
   s" a row whose second reader holds the key reads F by it and the first's"
   T-LABEL
   s" SELECT ?f WHERE { ?f <urn:assertion> true ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" FROM LATERAL (SELECT u.scope AS c1, u.id AS c2, u.assertion AS c3, u.s AS c4 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) AND u.assertion = $2::boolean OFFSET 0) AS t1 WHERE t1.c1 AND t1.c3 = $2::boolean AND t1.c4 = k.id($1) AND "
   STR:COUNT-SUB 1 T=
   s" a constant subject's EXISTS reads F by it and c, d outside" T-LABEL
   s" SELECT ?t WHERE { <urn:x:1> <urn:link> ?t }" KEY-CHAIN-STORE al PAIR-SQL
   s" EXISTS (SELECT FROM (SELECT * FROM k.link_rows AS u WHERE u.ok AND u.id = k.id($1) OFFSET 0) AS x WHERE x.scope)"
   STR:COUNT-SUB 1 T= ;

\ `rows` k.fact_rows, by its indexed subject s, its predicate the label of
\ k.pred through its key p's `lookup`, and urn:link of k.link.
: LOOKUP-PROBE-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"keys\": {\"ps\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"label\", \"shape\": \"id\", \"indexed\": true, \"key\": {\"col\": \"p\", \"set\": \"ps\", \"lookup\": {\"from\": \"k.pred\", \"on\": \"id\"}}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.link\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:link\"}}, \"o\": {\"col\": \"t\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ `rows` k.fact_rows by its unique indexed subject id: rdf:subject, its
\ object column s in `follows`, and rdf:predicate, its object the label of
\ k.pred through its key p's `lookup`.
: LOOKUP-ROW-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"keys\": {\"ps\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\", \"follows\": [\"s\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"indexed\": true, \"key\": {\"col\": \"p\", \"set\": \"ps\", \"lookup\": {\"from\": \"k.pred\", \"on\": \"id\"}}}}]}" ;

\ A `lookup` joined to a read by key probes its FROM item per row, in a
\ fence: a union's arm, a row its own reader keys, a kept row another reader
\ keys, and an OPTIONAL's, whose value's test is inside the probe; one joined
\ to a read of the whole base joins it once.
: TEST-LOOKUP-PROBE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a lookup of a read by key probes its item by the key column" T-LABEL
   s" SELECT ?p ?o WHERE { <urn:x:1> ?p ?o }" LOOKUP-PROBE-STORE al PAIR-SQL
   s" FROM LATERAL (SELECT * FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) OFFSET 0) AS u LEFT JOIN LATERAL (SELECT * FROM k.pred AS up WHERE up.id = u.p OFFSET 0) AS up ON true WHERE "
   STR:COUNT-SUB 1 T=
   s" a lookup of a read of the whole base joins its item once" T-LABEL
   s" SELECT ?s ?p ?o WHERE { ?s ?p ?o }" LOOKUP-PROBE-STORE al PAIR-SQL
   s" FROM k.fact_rows AS u LEFT JOIN k.pred AS up ON up.id = u.p WHERE "
   STR:COUNT-SUB 1 T=
   s" a lookup of a row its own reader keys probes its item" T-LABEL
   s" SELECT ?p WHERE { <urn:x:1> <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   LOOKUP-ROW-STORE al PAIR-SQL
   s" FROM LATERAL (SELECT u.id AS c1, u.p AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.id = k.id($1) OFFSET 0) AS t1 LEFT JOIN LATERAL (SELECT * FROM k.pred AS t1o WHERE t1o.id = t1.c2 OFFSET 0) AS t1o ON true WHERE "
   STR:COUNT-SUB 1 T=
   s" a lookup of a row another reader keys probes, of a row read whole joins"
   T-LABEL
   s" SELECT ?f ?g WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p . ?g <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   LOOKUP-ROW-STORE al PAIR-SQL
   s" AS t1 LEFT JOIN LATERAL (SELECT * FROM k.pred AS t1o WHERE t1o.id = t1.c4 OFFSET 0) AS t1o ON true CROSS JOIN (SELECT u.id AS c1, u.p AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t2 LEFT JOIN k.pred AS t2o ON t2o.id = t2.c2 WHERE "
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL's lookup of a row read by key tests its value in the probe"
   T-LABEL
   s" SELECT ?f ?p WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> OPTIONAL { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p } }"
   LOOKUP-ROW-STORE al PAIR-SQL
   s" AS t1 LEFT JOIN LATERAL (SELECT * FROM k.pred AS t1o WHERE t1o.id = t1.c4 AND t1o.label IS NOT NULL OFFSET 0) AS t1o ON true WHERE "
   STR:COUNT-SUB 1 T= ;

\ A read of F by a VALUES list's key tests a reader's constant predicate in
\ the fence too.
: TEST-FENCE-PREDICATE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" {\"ps\": {\"urn:p:1\": \"{7}\"}}" {: ps:str :}
   s" a VALUES list's row reads its constant predicate in the fence" T-LABEL
   s" SELECT ?f WHERE { VALUES ?n { <urn:x:1> <urn:x:2> } ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?n ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <urn:p:1> }"
   LOOKUP-ROW-STORE ps al PAIR-KEYED-SQL
   s" FROM k.fact_rows AS u WHERE u.ok AND u.s IN (k.id($1),k.id($2)) AND u.p = (E'{7}'::bigint[])[1] OFFSET 0) AS t1 WHERE "
   STR:COUNT-SUB 1 T= ;

\ KEY-CHAIN-STORE but urn:assertion, with k.fact_rows and k.choice_rows read
\ by calls, each with a string of its own.
: KEY-CALL-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"rows\": {\"from\": \"k.fact_rows(bases => '{1}')\", \"where\": \"ok\", \"scope\": \"scope\", \"follows\": [\"s\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.choice_rows(sets => '{2}')\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:choice\"}}, \"o\": {\"col\": \"choice\", \"shape\": \"text\"}}, {\"rows\": {\"from\": \"k.link_rows\", \"where\": \"ok\", \"scope\": \"scope\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:link\"}}, \"o\": {\"col\": \"t\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ FETCH-STORE's k.quad as `rows` k.quad_rows.
: FETCH-ROWS-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"predicates\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"k.quad_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A read of `rows` F whose key slot meets a binding read by key, always
\ bound, reads F by that meeting and c in a LATERAL fence, the meeting kept
\ outside, an OPTIONAL's in its ON, under a slice too; a kept row's column
\ read past the fence that keeps it is by key. One meeting a binding read whole, a
\ sub-SELECT's body, an OPTIONAL in a chain OPTIONAL and one by a unique
\ subject read F whole.
: TEST-KEY-CHAIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a read joined to a read by key reads by the binding" T-LABEL
   s" SELECT ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . ?b <urn:choice> ?c }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" FROM LATERAL (SELECT u.scope AS c1, u.id AS c2, u.s AS c3 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) OFFSET 0) AS t1 CROSS JOIN LATERAL (SELECT u.id AS c1, u.choice AS c2 FROM k.choice_rows AS u WHERE u.ok AND t1.c2 = u.id OFFSET 0) AS t2 WHERE t1.c1 AND t1.c3 = k.id($1) AND t1.c2 = t2.c1 AND t2.c2 IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" each read of a chain reads by the read before it" T-LABEL
   s" SELECT ?l WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . ?b <urn:link> ?t . ?t <urn:choice> ?l }"
   KEY-CHAIN-STORE al PAIR-SQL {: chain:str :}
   chain s" FROM k.link_rows AS u WHERE u.ok AND t1.c2 = u.id OFFSET 0) AS t2 CROSS JOIN LATERAL (SELECT "
   STR:COUNT-SUB 1 T=
   chain s" FROM k.choice_rows AS u WHERE u.ok AND t2.c2 = u.id OFFSET 0) AS t3 WHERE "
   STR:COUNT-SUB 1 T=
   chain s"  AND t1.c2 = t2.c1 AND " STR:COUNT-SUB 1 T=
   chain s"  AND t2.c2 = t3.c2 AND " STR:COUNT-SUB 1 T=
   s" a read joined to a kept row of a constant subject reads by the row"
   T-LABEL
   s" SELECT ?l WHERE { <urn:x:1> <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?a . <urn:x:1> <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?o . ?o <urn:choice> ?l }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" FROM k.choice_rows AS u WHERE u.ok AND t1.c2 = u.id OFFSET 0) AS t2 WHERE "
   STR:COUNT-SUB 1 T=
   s" a fetch whose subject a read by key binds reads by it" T-LABEL
   s" SELECT ?f WHERE { <urn:X> <urn:a> ?y . ?y <urn:f> ?f }"
   FETCH-ROWS-STORE FETCH-KEYS al PAIR-KEYED-SQL
   s" CROSS JOIN LATERAL (SELECT t2.c3 AS v1 FROM LATERAL (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM k.quad_rows AS u WHERE u.ok AND t1.c3 = u.s AND u.p = (E'{3}'::bigint[])[1] OFFSET 0) AS t2 WHERE t2.c2 = (E'{3}'::bigint[])[1] AND t1.c3 = t2.c1 AND t2.c3 IS NOT NULL OFFSET 0) AS t3 "
   STR:COUNT-SUB 1 T=
   s" a read joined to a read of the whole base reads F whole" T-LABEL
   s" SELECT ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s . ?b <urn:choice> ?c }"
   KEY-CHAIN-STORE al PAIR-SQL {: whole:str :}
   whole s" OFFSET 0) AS t" STR:COUNT-SUB 0 T=
   whole s" FROM (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t1 CROSS JOIN (SELECT u.id AS c1, u.choice AS c2 FROM k.choice_rows AS u WHERE u.ok) AS t2 WHERE t1.c1 = t2.c1 "
   STR:COUNT-SUB 1 T=
   s" a GROUP_CONCAT sub-SELECT's body reads F whole" T-LABEL
   s" SELECT ?b ?cs WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . { SELECT ?b (GROUP_CONCAT(?c) AS ?cs) WHERE { ?b <urn:choice> ?c } GROUP BY ?b } }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" FROM (SELECT u.id AS c1, u.choice AS c2 FROM k.choice_rows AS u WHERE u.ok AND u.scope) AS t2 WHERE t2.c1 IS NOT NULL AND t2.c2 IS NOT NULL OFFSET 0) AS t3 GROUP BY t3.v1"
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL of a triple whose key a read by key binds reads by it" T-LABEL
   s" SELECT ?b ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . OPTIONAL { ?b <urn:choice> ?c } }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" LEFT JOIN LATERAL (SELECT u.scope AS c1, u.id AS c2, u.choice AS c3 FROM k.choice_rows AS u WHERE u.ok AND t2.c2 = u.id OFFSET 0) AS t1 ON t1.c1 AND t2.c2 = t1.c2 AND t1.c3 IS NOT NULL WHERE "
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL after a row its second reader keys reads by it" T-LABEL
   s" SELECT ?f ?c WHERE { ?f <urn:assertion> true ; <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . OPTIONAL { ?f <urn:choice> ?c } }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" FROM LATERAL (SELECT u.scope AS c1, u.id AS c2, u.assertion AS c3, u.s AS c4 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) AND u.assertion = $2::boolean OFFSET 0) AS t2 LEFT JOIN LATERAL (SELECT u.scope AS c1, u.id AS c2, u.choice AS c3 FROM k.choice_rows AS u WHERE u.ok AND t2.c2 = u.id OFFSET 0) AS t1 ON t1.c1 AND t2.c2 = t1.c2 AND t1.c3 IS NOT NULL WHERE "
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL by key under a slice joins before it" T-LABEL
   s" SELECT ?b ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . OPTIONAL { ?b <urn:choice> ?c } } ORDER BY ?b LIMIT 5"
   KEY-CHAIN-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,',' ORDER BY o0),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($4,k.id_term(t3.v0),$5,k.text_term(t3.v1)))::text AS b,t3.o0 FROM (SELECT t2.c2 AS v0, t1.c3 AS v1, ((k.id_term(t2.c2))->>'value') COLLATE \"C\" AS o0 FROM LATERAL (SELECT u.scope AS c1, u.id AS c2, u.s AS c3 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) OFFSET 0) AS t2 LEFT JOIN LATERAL (SELECT u.scope AS c1, u.id AS c2, u.choice AS c3 FROM k.choice_rows AS u WHERE u.ok AND t2.c2 = u.id OFFSET 0) AS t1 ON t1.c1 AND t2.c2 = t1.c2 AND t1.c3 IS NOT NULL WHERE t2.c1 AND t2.c3 = k.id($1) AND t2.c2 IS NOT NULL ORDER BY o0 LIMIT $3::bigint) AS t3 ORDER BY o0 OFFSET 0) AS q ORDER BY o0) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a kept row's column read past its fence keys the read it meets" T-LABEL
   s" SELECT * WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . ?b <urn:link> ?t1 . ?t1 <urn:link> ?t2 . ?t2 <urn:link> ?t3 . ?t3 <urn:link> ?t4 . ?t4 <urn:link> ?t5 . ?t5 <urn:link> ?t6 . ?t6 <urn:link> ?t7 . ?t7 <urn:link> ?t8 . ?y <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?t8 . BIND(1 AS ?one) ?y <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?m . ?m <urn:link> ?q }"
   KEY-CHAIN-STORE al PAIR-SQL {: kept:str :}
   kept s" FROM k.fact_rows AS u WHERE u.ok AND t10.c3 = u.s OFFSET 0) AS t11 "
   STR:COUNT-SUB 1 T=
   kept s" t12.c1 AS v10, " STR:COUNT-SUB 1 T=
   kept s" FROM k.link_rows AS u WHERE u.ok AND t12.c1 = u.id OFFSET 0) AS t13 "
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL whose key a read of the whole base binds joins whole"
   T-LABEL
   s" SELECT ?b ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s . OPTIONAL { ?b <urn:choice> ?c } }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,k.id_term(t3.v0),$3,k.text_term(t3.v2)))::text AS b FROM (SELECT t2.c1 AS v0, t1.c2 AS v2 FROM (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t2 LEFT JOIN (SELECT u.id AS c1, u.choice AS c2 FROM k.choice_rows AS u WHERE u.ok AND u.scope) AS t1 ON t2.c1 = t1.c1 AND t1.c2 IS NOT NULL WHERE t2.c1 IS NOT NULL AND t2.c2 IS NOT NULL) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an OPTIONAL in a chain OPTIONAL joins whole" T-LABEL
   s" SELECT ?t ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . OPTIONAL { ?b <urn:link> ?t OPTIONAL { ?t <urn:choice> ?c } } }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,k.id_term(t4.v1),$4,k.text_term(t4.v2)))::text AS b FROM (SELECT t2.c2 AS v1, t1.c2 AS v2 FROM LATERAL (SELECT u.scope AS c1, u.id AS c2, u.s AS c3 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) OFFSET 0) AS t3 LEFT JOIN (SELECT u.id AS c1, u.t AS c2 FROM k.link_rows AS u WHERE u.ok AND u.scope) AS t2 ON t3.c2 = t2.c1 AND t2.c2 IS NOT NULL LEFT JOIN (SELECT u.id AS c1, u.choice AS c2 FROM k.choice_rows AS u WHERE u.ok AND u.scope) AS t1 ON t2.c2 = t1.c1 AND t1.c2 IS NOT NULL WHERE t3.c1 AND t3.c3 = k.id($1) AND t3.c2 IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a held OPTIONAL over a rows call with no key joins whole" T-LABEL
   s" SELECT ?b ?c WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s . OPTIONAL { ?b <urn:choice> ?c } }"
   KEY-CALL-STORE al PAIR-SQL
   s" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($4,k.id_term(t3.v0),$5,k.text_term(t3.v2)))::text AS b FROM (SELECT t2.c1 AS v0, t1.c2 AS v2 FROM (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows(bases => $1) AS u WHERE u.ok AND u.scope) AS t2 LEFT JOIN (SELECT u.id AS c1, u.choice AS c2 FROM k.choice_rows(sets => $2) AS u WHERE u.ok AND u.scope) AS t1 ON t2.c1 = t1.c1 AND t1.c2 IS NOT NULL WHERE t2.c1 IS NOT NULL AND t2.c2 IS NOT NULL) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an OPTIONAL by a unique subject joins whole" T-LABEL
   s" SELECT ?t ?s WHERE { ?b <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:x:1> . ?b <urn:link> ?t . OPTIONAL { ?t <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?s } }"
   KEY-CHAIN-STORE al PAIR-SQL
   s" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1000000) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,k.id_term(t4.v1),$4,k.id_term(t4.v2)))::text AS b FROM (SELECT t2.c2 AS v1, t3.c2 AS v2 FROM LATERAL (SELECT u.scope AS c1, u.id AS c2, u.s AS c3 FROM k.fact_rows AS u WHERE u.ok AND u.s = k.id($1) OFFSET 0) AS t1 CROSS JOIN LATERAL (SELECT u.id AS c1, u.t AS c2 FROM k.link_rows AS u WHERE u.ok AND t1.c2 = u.id OFFSET 0) AS t2 LEFT JOIN (SELECT u.id AS c1, u.s AS c2 FROM k.fact_rows AS u WHERE u.ok AND u.scope) AS t3 ON t2.c2 = t3.c1 AND t3.c2 IS NOT NULL WHERE t1.c1 AND t1.c3 = k.id($1) AND t1.c2 = t2.c1 AND t2.c2 IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

\ urn:a of k.t, `rows`, its subject column id and its object column ID.
: TWO-SPELLINGS-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"k.t\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"ID\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A rows read lists each spelling its fields give a column, each by its place.
: TEST-TWO-SPELLINGS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a column named in two spellings is listed once per spelling" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:a> ?o }"
   TWO-SPELLINGS-STORE s" {}" al PAIR-KEYED-SQL {: got:str :}
   got s" (SELECT u.id AS c1, u.ID AS c2 FROM k.t AS u WHERE u.ok) AS t1 "
   STR:COUNT-SUB 1 T= ;

\ An IN list of two one-key constants matches both keys by `= ANY(`.
: TEST-ONE-KEYS-IN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an IN list of two one-key constants matches both keys by ANY" T-LABEL
   s" SELECT ?s ?o WHERE { ?s ?p ?o FILTER (?p IN (<urn:a>, <urn:anchor>)) }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL {: q:str :}
   q s" u.p = ANY(E'{1,4}'::bigint[])" STR:COUNT-SUB 1 T=
   q s" )[1]" STR:COUNT-SUB 0 T= ;

\ Sources: rdf:type to a keyed kind and to rdf:Statement, urn:label, urn:b
\ to a name, and a predicate column keyed on urn:a alone.
: FIXED-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"kinds\": \"bigint[]\", \"predicates\": \"bigint[]\"}, \"sources\": [{\"from\": \"k.type\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"name\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"from\": \"k.fact\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#Statement\"}}}, {\"from\": \"k.label\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"text\", \"indexed\": true}}, {\"from\": \"k.b\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.direct\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"key\": {\"col\": \"p\", \"set\": \"predicates\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ FIXED-STORE's keys text.
: FIXED-KEYS ( -- str ) s\" {\"kinds\": {\"urn:kind\": \"{1}\"}, \"predicates\": {\"urn:a\": \"{2}\"}}" ;

\ A lowered VALUES and 170 triples, which pass MOST only when the VALUES
\ counts no read.
: FIXED-WIDE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { VALUES ?k { <urn:kind> } ?x <urn:b> ?k ."
   q VEC:APPEND
   169 0 ?do
      s"  ?x <urn:label> ?l" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop  s"  }" q VEC:APPEND  q VEC:BYTES ;

\ A variable a VALUES or a BIND fixes reads only the sources whose slot
\ holds one of its terms, none making the group empty, as a constant; a
\ variable's site keeps only the classes each other site of it can meet.
: TEST-FIXED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   FIXED-STORE {: store:str :}  FIXED-KEYS {: keys:str :}
   s" a VALUES of a kind reads only the type source" T-LABEL
   s" SELECT ?s WHERE { VALUES ?k { <urn:kind> } ?s a ?k }"
   store keys al PAIR-KEYED-SQL {: a:str :}
   a s" UNION" STR:COUNT-SUB 0 T=  a s" k.type AS" STR:COUNT-SUB 1 T=
   s" a BIND of a kind reads only the type source" T-LABEL
   s" SELECT ?s WHERE { BIND(<urn:kind> AS ?k) ?s a ?k }"
   store keys al PAIR-KEYED-SQL {: b:str :}
   b s" UNION" STR:COUNT-SUB 0 T=  b s" k.type AS" STR:COUNT-SUB 1 T=
   s" a VALUES of a predicate reads only its source" T-LABEL
   s" SELECT ?s ?o WHERE { VALUES ?p { <urn:label> } ?s ?p ?o }"
   store keys al PAIR-KEYED-SQL {: c:str :}
   c s" UNION" STR:COUNT-SUB 0 T=  c s" k.label AS" STR:COUNT-SUB 1 T=
   c s" k.type" STR:COUNT-SUB 0 T=  c s" k.fact" STR:COUNT-SUB 0 T=
   c s" k.direct" STR:COUNT-SUB 0 T=
   s" a VALUES no source holds is empty, as its constant" T-LABEL
   s" SELECT ?s WHERE { VALUES ?k { <urn:none> } ?s a ?k }"
   store keys al PAIR-KEYED-SQL {: d:str :}
   d s" (SELECT WHERE false)" STR:COUNT-SUB 1 T=  d s" k." STR:COUNT-SUB 0 T=
   s" a VALUES lowered to IN reads only the type source" T-LABEL
   s" SELECT ?s ?x WHERE { VALUES ?k { <urn:kind> } ?x <urn:b> ?k . ?s a ?k }"
   store keys al PAIR-KEYED-SQL {: e:str :}
   e s" UNION" STR:COUNT-SUB 0 T=  e s" k.type AS" STR:COUNT-SUB 1 T=
   e s" k.fact" STR:COUNT-SUB 0 T=
   s" a VALUES narrows the OPTIONAL after it" T-LABEL
   s" SELECT ?s WHERE { VALUES ?k { <urn:kind> } OPTIONAL { ?s a ?k } }"
   store keys al PAIR-KEYED-SQL {: f:str :}
   f s" UNION" STR:COUNT-SUB 0 T=  f s" k.type AS" STR:COUNT-SUB 1 T=
   f s" k.fact" STR:COUNT-SUB 0 T=
   s" a VALUES in an OPTIONAL leaves its parent's union" T-LABEL
   s" SELECT ?s WHERE { ?s a ?k OPTIONAL { VALUES ?k { <urn:kind> } } }"
   store keys al PAIR-KEYED-SQL {: g:str :}
   g s" UNION" STR:COUNT-SUB 0 <> TTRUE  g s" k.fact AS" STR:COUNT-SUB 1 T=
   s" a VALUES's columns narrow each by its own terms" T-LABEL
   s" SELECT ?s ?t WHERE { VALUES (?a ?b) { (<urn:kind> <http://www.w3.org/1999/02/22-rdf-syntax-ns#Statement>) } ?s a ?a . ?t a ?b }"
   store keys al PAIR-KEYED-SQL {: h:str :}
   h s" k.type AS" STR:COUNT-SUB 1 T=  h s" k.fact AS" STR:COUNT-SUB 1 T=
   s" a lowered VALUES spends no read" T-LABEL
   al FIXED-WIDE store keys al PAIR-KEYED-SQL {: w:str :}
   w s" k.b AS" STR:COUNT-SUB 1 T=
   s" a clause tests each column it needs once" T-LABEL
   w s" IS NOT NULL" STR:COUNT-SUB 170 T=
   s" a site of several classes keeps only the supported ones" T-LABEL
   \ ?x twice kills ?p's urn:label and urn:b choices before pruning.
   s" SELECT * WHERE { ?x ?p ?x . ?p a ?c }" store keys al PAIR-KEYED-SQL
   {: m:str :}
   m s" k.direct" STR:COUNT-SUB 0 T=  m s" k.fact AS" STR:COUNT-SUB 2 T=
   m s" k.type AS" STR:COUNT-SUB 1 T= ;

: TEST-UNREAD-BIND ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   FIXED-STORE {: store:str :}  FIXED-KEYS {: keys:str :}
   s" an unread BIND value adds nothing to the SQL" T-LABEL
   s\" SELECT ?s ?l WHERE { ?s <urn:label> ?l BIND(STRLEN(?l) + 1 AS ?b) FILTER(?l != \"y\") }"
   store keys al PAIR-KEYED-SQL
   s\" SELECT ?s ?l WHERE { ?s <urn:label> ?l FILTER(?l != \"y\") }"
   store keys al PAIR-KEYED-SQL T$= ;

\ The query, labelled, reads only the text entry.
: READS-TEXT ( str str ^ALLOC:allocator -- )
   {: label:str q:str al:^ :}
   label T-LABEL
   q EQUAL-STORE al PAIR-SQL {: got:str :}
   got s" o_num" STR:COUNT-SUB 0 T=
   got s" .o_text = k.text(" STR:COUNT-SUB 1 T= ;

\ The query, labelled, reads either entry.
: READS-BOTH ( str str ^ALLOC:allocator -- )
   {: label:str q:str al:^ :}
   label T-LABEL
   q EQUAL-STORE al PAIR-SQL {: got:str :}
   got s" (t1.o_text IS NOT NULL OR t1.o_num IS NOT NULL)"
   STR:COUNT-SUB 1 T= ;

: TEST-FILTER-FIXED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a FILTER of ?o = text reads only the text entry"
   s\" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o = \"x\") }"
   al READS-TEXT
   s" a FILTER of ?o = text is its native equality alone" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o = \"x\") }"
   EQUAL-STORE al PAIR-SQL s" sparql.equal(" STR:COUNT-SUB 0 T=
   s" a FILTER of text = ?o reads only the text entry"
   s\" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(\"x\" = ?o) }"
   al READS-TEXT
   s" a FILTER conjunct ?o = text reads only the text entry"
   s\" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o = \"x\" && ?s != <urn:a>) }"
   al READS-TEXT
   s" a FILTER || of equalities reads either entry"
   s\" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o = \"x\" || ?o = \"y\") }"
   al READS-BOTH
   s" a FILTER != reads either entry"
   s\" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o != \"x\") }" al READS-BOTH
   s" a FILTER = of a number reads either entry"
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o = 5) }" al READS-BOTH
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o != 1) }"
   EQUAL-STORE al PAIR-SQL {: one:str :}
   s" a repeated conjunct is tested once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o != 1 && ?o != 1) }"
   EQUAL-STORE al PAIR-SQL one T$=
   s" a conjunct of an earlier FILTER is tested once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o != 1 && ?o != 2) }"
   EQUAL-STORE al PAIR-SQL {: two:str :}
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o!=1) FILTER(?o!=1 && ?o!=2) }"
   EQUAL-STORE al PAIR-SQL two T$= ;

\ A FILTER that ?o is a literal neither numeric nor boolean.
: KINDS-FILTER ( -- str )
   s" FILTER(isLiteral(?o) && !isNumeric(?o) && DATATYPE(?o) != <http://www.w3.org/2001/XMLSchema#boolean>)" ;

\ The query, labelled, reads ?o's columns in each test and writes its
\ term once, for the output.
: READS-COLUMNS ( str str ^ALLOC:allocator -- )
   {: label:str q:str al:^ :}
   label T-LABEL
   q EQUAL-STORE al PAIR-SQL {: got:str :}
   got s" COALESCE(k.text_term(" STR:COUNT-SUB 1 T=
   got s" sparql.isliteral(" STR:COUNT-SUB 0 T=
   got s" sparql.datatype(" STR:COUNT-SUB 0 T= ;

\ The query of head, KINDS-FILTER and tail.
: AROUND-KINDS ( str str ^ALLOC:allocator -- str )
   {: head:str tail:str al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   head q VEC:APPEND KINDS-FILTER q VEC:APPEND
   tail q VEC:APPEND q VEC:BYTES ;

: TEST-GENERIC-USE ( ^ALLOC:allocator -- ) {: al:^ :}
   s" ?o1 < 1, no column compared natively, is one sparql.relation, no CASE"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   s" PREFIX zen: <zen:> SELECT * WHERE { ?s zen:has ?o1 FILTER(?o1 < 1) }"
   file VEC:BYTES kf VEC:BYTES al PAIR-KEYED-SQL {: got:str :}
   got s" (CASE WHEN" STR:COUNT-SUB 0 T=
   got s" sparql.relation(" STR:COUNT-SUB 1 T= ;

: TEST-SPREAD-USES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a FILTER of ?o's kinds reads its columns"
   s" SELECT ?o WHERE { ?s <urn:p> ?o " s"  }" al AROUND-KINDS al READS-COLUMNS
   s" an OPTIONAL's FILTER of ?o's kinds reads its columns"
   s" SELECT ?s ?o WHERE { ?s <urn:p> ?x OPTIONAL { ?s <urn:p> ?o "
   s"  } }" al AROUND-KINDS al READS-COLUMNS
   s" BOUND(?o) in an OPTIONAL reads its columns" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p> ?x OPTIONAL { ?s <urn:p> ?o FILTER(BOUND(?o)) } }"
   EQUAL-STORE al PAIR-SQL {: b:str :}
   b s" (t1.o_text IS NOT NULL OR t1.o_num IS NOT NULL)" STR:COUNT-SUB 1 T=
   b s" COALESCE(" STR:COUNT-SUB 0 T=  al TEST-GENERIC-USE ;

\ Sources: urn:p from shape a to a and from b to c, urn:r from a and from b
\ to a, urn:q from a to a; no shape is within another.
: LOST-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"a\": {\"in\": \"k.a\", \"out\": \"k.a_term\", \"holds\": \"uri\"}, \"b\": {\"in\": \"k.b\", \"out\": \"k.b_term\", \"holds\": \"uri\"}, \"c\": {\"in\": \"k.c\", \"out\": \"k.c_term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"k.p1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"a\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"a\", \"indexed\": true}}, {\"from\": \"k.p2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"b\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"c\", \"indexed\": true}}, {\"from\": \"k.r1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"a\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:r\"}}, \"o\": {\"col\": \"o\", \"shape\": \"a\", \"indexed\": true}}, {\"from\": \"k.r2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"b\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:r\"}}, \"o\": {\"col\": \"o\", \"shape\": \"a\", \"indexed\": true}}, {\"from\": \"k.q1\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"a\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"o\", \"shape\": \"a\", \"indexed\": true}}]}" ;

\ Sources: rdf:type from an id to a kind name and from a fact to
\ rdf:Statement, urn:fp from a fact, and a predicate column from an id;
\ neither id nor fact is within the other.
: FACT-KIND-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"fact\": {\"in\": \"k.fact_id\", \"out\": \"k.fact_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"k.type\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.fact\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"fact\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#Statement\"}}}, {\"from\": \"k.fp\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"fact\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:fp\"}}, \"o\": {\"col\": \"o\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.direct\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"predicate\", \"shape\": \"name\", \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A FILTER on a kind's text kills the rdf:Statement candidate, so the
\ subject is no fact and no fact-keyed source is read.
: TEST-FILTER-KIND ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a STRSTARTS(STR(?kind)) FILTER drops the fact-keyed sources" T-LABEL
   s\" SELECT ?kind ?p WHERE { ?s a ?kind ; ?p ?o . FILTER(STRSTARTS(STR(?kind), \"urn:\")) }"
   FACT-KIND-STORE al PAIR-SQL {: got:str :}
   got s" k.fact AS" STR:COUNT-SUB 0 T=  got s" k.fp AS" STR:COUNT-SUB 0 T=
   got s" k.type AS" STR:COUNT-SUB 0 <> TTRUE
   got s" k.direct AS" STR:COUNT-SUB 0 <> TTRUE ;

\ A class a variable's site loses to another variable's pruning, after the
\ variable was pruned, is pruned again at the variable's other sites.
: TEST-LOST-CLASS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a class one site lost is pruned at the variable's other sites" T-LABEL
   \ ?y's c kills urn:p's b to c, leaving ?x's b at urn:r no partner.
   s" SELECT * WHERE { ?x <urn:p> ?y . ?x <urn:r> ?w . ?y <urn:q> ?z }"
   LOST-STORE al PAIR-SQL {: got:str :}
   got s" k.r2 AS" STR:COUNT-SUB 0 T=  got s" k.r1 AS" STR:COUNT-SUB 1 T= ;

\ The query compiles on the store into sql, no table under an alias empty.
: WRITTEN-CASE ( str ^scoped ^VEC:vector<u8> str -- )
   {: label:str store:^ sql:^ q:str :}
   label T-LABEL
   q store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"   AS " STR:COUNT-SUB 0 T= ;

: TEST-WRITTEN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   al 0 [type] u8 VEC:NEW {: one:^ :}
   src s\" \"graph\": null" s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g\"}"
   one PAIR-REPLACE one VEC:BYTES {: graphed:str :}
   src s" {}" arena SCOPED-READ {: srcs:^ :}
   graphed s" {}" arena SCOPED-READ {: graphs:^ :}
   s" an OPTIONAL not joined by branch writes its union" srcs sql
   s" SELECT * WHERE{OPTIONAL{?a?p?b}}" WRITTEN-CASE
   s" a walk's steps write their union" srcs sql
   s" SELECT * WHERE{?s !<urn:seed>+ ?o}" WRITTEN-CASE
   s" grouping a union whole writes it" srcs sql
   s" SELECT (SUM(?o) AS ?n) WHERE{?s?p?o}" WRITTEN-CASE
   s" grouping a member per branch writes its union" srcs sql
   s" SELECT ?s (MIN(?o) AS ?n) WHERE{{?s?p?o}UNION{?o?p?s}} GROUP BY ?s"
   WRITTEN-CASE
   s" a union beside another item writes its members' unions" srcs sql
   s" SELECT ?s (COUNT(*) AS ?n) WHERE{{?s?p?o}UNION{?o?p?s}.?s?q?z} GROUP BY ?s"
   WRITTEN-CASE
   s" a GRAPH of one graph writes its union" graphs sql
   s" SELECT ?g (COUNT(*) AS ?n) WHERE{GRAPH ?g{?s?p?o}} GROUP BY ?g"
   WRITTEN-CASE
   s" a FILTER beside a union writes its members' unions" srcs sql
   s" SELECT ?s (COUNT(*) AS ?n) WHERE{{?s?p?o}UNION{?s<urn:seed>?o}FILTER(?s!=?o)} GROUP BY ?s"
   WRITTEN-CASE
   s" nested groups beside a VALUES keep their columns" T-LABEL
   s" SELECT * WHERE { VALUES ?s { <urn:a> <urn:b> } { ?s <urn:p:1> ?o FILTER(?o != <urn:c>) } { ?s <urn:p:2> ?x FILTER(?x != <urn:c>) } }"
   src al PAIR-SQL
   s" SELECT $4||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(56+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($5,t.term(t4.v0),$6,t.term(t4.v1),$7,t.term(t4.v2)))::text AS b FROM (SELECT t2.s AS v0, t2.o AS v1, t3.o AS v2 FROM (SELECT * FROM (VALUES ($1),($2)) AS d(v0)) AS t1 CROSS JOIN t.facts AS t2 CROSS JOIN t.facts AS t3 WHERE t2.s = t.id(t1.v0) AND t2.s = t3.s AND coalesce(t2.o <> t.id($3),true) AND coalesce(t3.o <> t.id($3),true) AND t2.o IS NOT NULL AND t3.o IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a walk in an EXISTS writes its WITH in the EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?s <urn:seed>+ ?x FILTER(BOUND(?x)) } }"
   src al S-INDEXED-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t6.v0),$3,t.term(t6.v1)))::text AS b FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE EXISTS (WITH RECURSIVE t2w AS (SELECT p.b AS e FROM (SELECT t4.o AS b FROM t.facts AS t4 WHERE t4.s = t1.s AND t4.o IS NOT NULL) AS p UNION SELECT p.b FROM t2w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t3.s AS a,t3.o AS b FROM t.facts AS t3 WHERE t3.s IS NOT NULL AND t3.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT 1 FROM (SELECT e AS v5 FROM t2w) AS t5 WHERE (t5.v5 IS NOT NULL)) AND t1.s IS NOT NULL AND t1.o IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a walk in an EXISTS reading no outer binding writes its WITH at the statement's" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER NOT EXISTS { <urn:c> <urn:p:1>+ ?z . ?o <urn:p:2> ?z } }"
   src al S-INDEXED-STORE al PAIR-SQL
   s" WITH RECURSIVE t3w AS (SELECT p.b AS e FROM (SELECT t5.o AS b FROM t.facts AS t5 WHERE t5.s = t.id($1) AND t5.o IS NOT NULL) AS p UNION SELECT p.b FROM t3w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t4.s AS a,t4.o AS b FROM t.facts AS t4 WHERE t4.s IS NOT NULL AND t4.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($3,t.term(t7.v0),$4,t.term(t7.v1)))::text AS b FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE NOT EXISTS (SELECT 1 FROM t.facts AS t2 WHERE t2.s = t1.o AND (t2.o) IN (SELECT t6.v2 FROM (SELECT e AS v2 FROM t3w) AS t6) IS TRUE AND t2.o IS NOT NULL OFFSET 0) AND t1.s IS NOT NULL AND t1.o IS NOT NULL) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a rest walk in an EXISTS whose rest reads no outer row writes its WITH at the statement's" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?m <urn:p:2> ?n . ?n <urn:p:1>+ ?z FILTER(?z = ?o) } }"
   src al S-INDEXED-STORE al PAIR-SQL
   s" WITH RECURSIVE t3r AS (SELECT t2.o AS v3 FROM t.facts AS t2 WHERE t2.s IS NOT NULL AND t2.o IS NOT NULL),t3s AS (SELECT DISTINCT t3r.v3 AS k FROM t3r),t3w AS (SELECT p.b AS e FROM t3s AS s JOIN (SELECT t4.s AS a,t4.o AS b FROM t.facts AS t4 WHERE t4.s IS NOT NULL AND t4.o IS NOT NULL) AS p ON p.a = s.k UNION SELECT p.b FROM t3w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t4.s AS a,t4.o AS b FROM t.facts AS t4 WHERE t4.s IS NOT NULL AND t4.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t7.v0),$3,t.term(t7.v1)))::text AS b FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE EXISTS (SELECT 1 FROM (SELECT e AS v4 FROM t3w) AS t6 WHERE (t6.v4 = t1.o)) AND t1.s IS NOT NULL AND t1.o IS NOT NULL) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a rest walk in an EXISTS whose rest calls something volatile walks from each solution inside the EXISTS" T-LABEL
   s\" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?m <urn:p:2> ?n . BIND(STRUUID() AS ?r) ?n <urn:p:1>+ ?z FILTER(?z = ?o && ?r != \q\q) } }"
   src al S-INDEXED-STORE al PAIR-SQL
   s" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($3,t.term(t12.v0),$4,t.term(t12.v1)))::text AS b FROM (SELECT t2.v0 AS v0, t2.v1 AS v1 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE t1.s IS NOT NULL AND t1.o IS NOT NULL OFFSET 0) AS t2 WHERE EXISTS (SELECT 1 FROM (SELECT t7.v3 AS v3, t7.v4 AS v4, t10.v8 AS v8 FROM (SELECT t5.v3 AS v3, t5.v4 AS v4 FROM (WITH t4 AS MATERIALIZED (SELECT t3.o AS v3, sparql.struuid() AS v4 FROM t.facts AS t3 WHERE num_nulls(t2.*)>=0 AND t3.s IS NOT NULL AND t3.o IS NOT NULL) SELECT * FROM t4) AS t5) AS t7 CROSS JOIN LATERAL (WITH RECURSIVE t6w AS (SELECT p.b AS e FROM (SELECT t9.o AS b FROM t.facts AS t9 WHERE t9.s = t7.v3 AND t9.o IS NOT NULL) AS p UNION SELECT p.b FROM t6w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t8.s AS a,t8.o AS b FROM t.facts AS t8 WHERE t8.s IS NOT NULL AND t8.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT e AS v8 FROM t6w) AS t10 OFFSET 0) AS t11 WHERE (t11.v8 = t2.v1) AND (NOT sparql.equal(t11.v4,$1)))) AS t12 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a rest walk in an EXISTS starts from each distinct seed of a rest that meets the outer row" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?m <urn:p:2> ?n . ?n <urn:p:1>+ ?z . ?o <urn:p:2> ?z } }"
   src al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t10.v0),$3,t.term(t10.v1)))::text AS b FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE EXISTS (SELECT 1 FROM (SELECT t4.v4 AS v4, t7.v3 AS v3 FROM (SELECT DISTINCT t2.o AS v4 FROM t.facts AS t2 WHERE t2.s = t1.o AND t2.o IS NOT NULL) AS t4 CROSS JOIN LATERAL (WITH RECURSIVE t3w AS (SELECT p.b AS e FROM (SELECT t6.s AS b FROM t.facts AS t6 WHERE t6.o = t4.v4 AND t6.s IS NOT NULL) AS p UNION SELECT p.b FROM t3w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t5.o AS a,t5.s AS b FROM t.facts AS t5 WHERE t5.s IS NOT NULL AND t5.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT e AS v3 FROM t3w) AS t7 OFFSET 0) AS t8 CROSS JOIN t.facts AS t9 WHERE t8.v3 = t9.o AND t9.s IS NOT NULL) AND t1.s IS NOT NULL AND t1.o IS NOT NULL) AS t10 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" where another column of the rest is read after the walk, each solution walks" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o OPTIONAL { ?s <urn:p:2> ?q } FILTER EXISTS { ?m <urn:p:2> ?n . ?n <urn:p:1>+ ?z . ?n <urn:p:3> ?q FILTER(?z != ?m) } }"
   src al S-INDEXED-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(56+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t11.v0),$3,t.term(t11.v1),$4,t.term(t11.v2)))::text AS b FROM (SELECT t2.s AS v0, t2.o AS v1, t1.o AS v2 FROM t.facts AS t2 LEFT JOIN t.facts AS t1 ON t2.s = t1.s AND t1.o IS NOT NULL WHERE EXISTS (SELECT 1 FROM (SELECT t6.v3 AS v3, t6.v4 AS v4, t9.v5 AS v5 FROM (SELECT t3.s AS v3, t3.o AS v4 FROM t.facts AS t3 CROSS JOIN t.facts AS t4 WHERE (t1.o IS NULL OR t4.o = t1.o) AND t3.o = t4.s AND t3.s IS NOT NULL AND t4.o IS NOT NULL) AS t6 CROSS JOIN LATERAL (WITH RECURSIVE t5w AS (SELECT p.b AS e FROM (SELECT t8.o AS b FROM t.facts AS t8 WHERE t8.s = t6.v4 AND t8.o IS NOT NULL) AS p UNION SELECT p.b FROM t5w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t7.s AS a,t7.o AS b FROM t.facts AS t7 WHERE t7.s IS NOT NULL AND t7.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT e AS v5 FROM t5w) AS t9 OFFSET 0) AS t10 WHERE (t10.v5 <> t10.v3)) AND t2.s IS NOT NULL AND t2.o IS NOT NULL) AS t11 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS that reads only the seed and the outer row tests each distinct seed before its walk" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?o <urn:p:2> ?n . ?n <urn:p:1>+ ?z FILTER(?z != ?o) FILTER EXISTS { ?n <urn:p:3> ?o } } }"
   src al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t10.v0),$3,t.term(t10.v1)))::text AS b FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE EXISTS (SELECT 1 FROM (SELECT t4.v2 AS v2, t8.v3 AS v3 FROM (SELECT DISTINCT t2.o AS v2 FROM t.facts AS t2 WHERE t2.s = t1.o AND t2.o IS NOT NULL) AS t4 CROSS JOIN LATERAL (WITH RECURSIVE t3w AS (SELECT p.b AS e FROM (SELECT t7.o AS b FROM t.facts AS t7 WHERE t7.s = t4.v2 AND t7.o IS NOT NULL) AS p UNION SELECT p.b FROM t3w AS w CROSS JOIN LATERAL (SELECT * FROM (SELECT t6.s AS a,t6.o AS b FROM t.facts AS t6 WHERE t6.s IS NOT NULL AND t6.o IS NOT NULL) AS p WHERE p.a = w.e OFFSET 0) AS p) SELECT e AS v3 FROM t3w) AS t8 WHERE EXISTS (SELECT 1 FROM t.facts AS t5 WHERE t5.s = t4.v2 AND t5.o = t1.o) OFFSET 0) AS t9 WHERE (t9.v3 <> t1.o)) AND t1.s IS NOT NULL AND t1.o IS NOT NULL) AS t10 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

\ Over REVIEW-STORE, where urn:a is a union and urn:e's object has two
\ forms, a walk JOIN-EACH takes or leaves.
: TEST-WALK-EACH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" a walk from a VALUES is written once, outside the EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER NOT EXISTS { VALUES ?m { <urn:n:4> <urn:n:3> } ?o <urn:a> ?x . ?m <urn:a>+ ?z . ?o <urn:b> ?z } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: once:str :}
   once s" WITH RECURSIVE" STR:COUNT-SUB 1 T=
   once s" (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" that walk is tested by one IN, which takes its VALUES in" T-LABEL
   once s" ) IS TRUE" STR:COUNT-SUB 1 T=
   once s" (VALUES" STR:COUNT-SUB 1 T=
   s" a walk from a VALUES whose seed only a FILTER at its meet reads is a semi join" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER NOT EXISTS { VALUES ?m { <urn:n:4> <urn:n:3> } ?o <urn:a> ?x . ?m <urn:a>+ ?z . ?o <urn:b> ?z FILTER(?z != ?m) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: read:str :}
   read s"  IS TRUE" STR:COUNT-SUB 0 T=
   read s" (VALUES" STR:COUNT-SUB 1 T=
   read s" AND EXISTS (SELECT 1 FROM (SELECT k AS" STR:COUNT-SUB 1 T=
   s" a walk from a VALUES whose seed a FILTER reads beside a later variable is joined" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER NOT EXISTS { VALUES ?m { <urn:n:4> <urn:n:3> } ?o <urn:a> ?x . ?m <urn:a>+ ?z . ?o <urn:b> ?z OPTIONAL { ?z <urn:c> ?y } FILTER(?y != ?m) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: joined:str :}
   joined s"  IS TRUE" STR:COUNT-SUB 0 T=
   joined s" (VALUES" STR:COUNT-SUB 2 T=
   joined s" AND EXISTS (SELECT 1 FROM (SELECT k AS" STR:COUNT-SUB 0 T=
   s" a walk from each seed is fenced" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER NOT EXISTS { ?o <urn:a> ?x . ?m <urn:a>+ ?z . ?o <urn:b> ?z } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: fenced:str :}
   fenced s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   fenced s" FROM t4w) AS t8 OFFSET 0) AS t9 OFFSET 0)" STR:COUNT-SUB 1 T=
   s" a walk entering a column no index finds is the set walk" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: bare:^ :}
   REVIEW-STORE
   s\" \"p\":{\"col\":\"p\",\"shape\":\"id\"},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}"
   s\" \"p\":{\"col\":\"p\",\"shape\":\"id\"},\"o\":{\"col\":\"o\",\"shape\":\"id\"}"
   bare PAIR-REPLACE  bare VEC:BYTES s" {}" arena SCOPED-READ {: plain:^ :}
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER NOT EXISTS { ?o <urn:a> ?x . ?m <urn:a>+ ?z . ?o <urn:b> ?z } }"
   plain sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" a walk whose alternative's arm one source holds unindexed is probed, not walked per seed"
   T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: half:^ :}
   REVIEW-STORE
   s\" \"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}"
   s\" \"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\"}" half PAIR-REPLACE
   half VEC:BYTES s" {}" arena SCOPED-READ {: some:^ :}
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER NOT EXISTS { ?o <urn:a> ?x . ?m (<urn:a>|<urn:b>)+ ?z . ?o <urn:b> ?z } }"
   some sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: probed:str :}
   probed s" p.a = w.e OFFSET 0) AS p" STR:COUNT-SUB 1 T=
   probed s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" a FILTER on another of the rest's variables leaves it its seed alone" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:a> ?x . ?x <urn:a> ?o2 . ?o2 <urn:a>+ ?w1 FILTER (?x != <urn:n:1>) FILTER (?w1 != <urn:n:1>) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   s" a rest read after the walk joins its solutions as they come to a walk from each" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a>* ?x . ?x <urn:a> ?d . ?x <urn:b>* ?e FILTER (?e = ?d) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: each:str :}
   each s" (SELECT t5.v2 AS v2, t6.v3 AS v3 FROM" STR:COUNT-SUB 1 T=
   each s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 1 T=
   each s" SELECT k FROM t7s) AS t11 OFFSET 0)" STR:COUNT-SUB 1 T=
   each s" AS k FROM t" STR:COUNT-SUB 0 T=
   each s" (SELECT t5.v2 AS v2, t6.v3 AS v3 FROM" AT-OF {: from:n :}
   each from each s" CROSS JOIN LATERAL (WITH RECURSIVE" AT-OF from - 0 max STR:SLICE
   s" SELECT DISTINCT" STR:COUNT-SUB 0 T=
   s" a sub-SELECT's own variable of an outer name seeds no walk per row" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?o . BIND(EXISTS { { SELECT ?m WHERE { ?o <urn:b> ?m } } ?m <urn:b>* ?z FILTER(?m != <urn:n:5>) FILTER(?z = ?o) } AS ?t) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" a seed of two forms walks no step per seed" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o FILTER EXISTS { ?o <urn:a> ?y . ?y <urn:e> ?m . ?m ^<urn:e>+ ?z FILTER(?z != ?o) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" an EXISTS met only at a walk's end is one LEFT JOIN" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { ?x <urn:a>+ <urn:n:1> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: met:str :}
   met s"  LEFT JOIN " STR:COUNT-SUB 1 T=  met s" EXISTS" STR:COUNT-SUB 0 T=
   s" so is such a NOT EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER NOT EXISTS { ?x <urn:a>+ <urn:n:1> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: unmet:str :}
   unmet s"  LEFT JOIN " STR:COUNT-SUB 1 T=  unmet s" EXISTS" STR:COUNT-SUB 0 T=
   s" an EXISTS whose triple reads the outer row keeps its EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { ?x <urn:a> ?y . ?y <urn:a>+ <urn:n:1> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: probed:str :}
   probed s"  LEFT JOIN " STR:COUNT-SUB 0 T=  probed s" EXISTS (" STR:COUNT-SUB 0 T<>
   s" a walk whose far end is a VALUES variable keeps its EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { VALUES ?v { <urn:n:1> } ?x <urn:a>+ ?v } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: valued:str :}
   valued s"  LEFT JOIN " STR:COUNT-SUB 0 T=  valued s" EXISTS (" STR:COUNT-SUB 0 T<>
   s" walks met at two outer variables keep their EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { ?x <urn:a>+ <urn:n:1> . ?s <urn:a>+ <urn:n:2> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: paired:str :}
   paired s"  LEFT JOIN " STR:COUNT-SUB 0 T=  paired s" EXISTS (" STR:COUNT-SUB 0 T<>
   s" a walk beside a triple that reads no outer variable keeps its EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { ?x <urn:a>+ <urn:n:1> . ?p <urn:b> ?q } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: loose:str :}
   loose s"  LEFT JOIN " STR:COUNT-SUB 0 T=  loose s" EXISTS (" STR:COUNT-SUB 0 T<>
   s" a walk met at a variable an enclosing EXISTS binds keeps its EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { ?s <urn:b> ?z FILTER EXISTS { ?x <urn:a>+ <urn:n:1> } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: nested:str :}
   nested s"  LEFT JOIN " STR:COUNT-SUB 0 T=  nested s" EXISTS (" STR:COUNT-SUB 2 T=
   s" a walk met at a key an enclosing row binds too meets the inner level's" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: unindexed:^ :}
   TWO-TABLE-STORE s\" ,\"indexed\":true" s" " unindexed PAIR-REPLACE
   unindexed VEC:BYTES s" {}" arena SCOPED-READ {: undeclared:^ :}
   s" SELECT * WHERE { ?s <urn:b> ?x FILTER EXISTS { ?s <urn:b> ?z . ?z <urn:a>+ ?w . ?w <urn:b> ?v FILTER EXISTS { ?s <urn:a>+ <urn:n:1> } } }"
   undeclared sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: inner:str :}
   inner s"  ON t2.s = t10.v0 " STR:COUNT-SUB 1 T=
   s" such an EXISTS in an OPTIONAL's ON keeps its EXISTS" T-LABEL
   TWO-TABLE-STORE s" {}" arena SCOPED-READ {: plain:^ :}
   s" SELECT * WHERE { ?s <urn:b> ?x OPTIONAL { ?x <urn:b> ?y FILTER EXISTS { ?x <urn:a>+ <urn:n:1> } } }"
   plain sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: side:str :}
   side s"  LEFT JOIN " STR:COUNT-SUB 1 T=  side s" EXISTS (" STR:COUNT-SUB 1 T= ;

\ Over REVIEW-STORE, where urn:e's object column oi and urn:q's o make one
\ union column, which meets the outer binding again in the probed arm only
\ where an index serves both.
: TEST-MEET-INDEXED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   s" SELECT * WHERE { VALUES ?s { <urn:n:1616> <urn:n:1550> <urn:n:1929> <urn:n:963> } ?s <urn:a> ?o . FILTER(!EXISTS { { ?v1 <urn:b> ?o . ?v2 <urn:e> ?v1 } { VALUES ?v3 { <urn:n:911> <urn:n:28> } } UNION { ?v5 <urn:a> ?v2 . ?v5 <urn:a> ?v3 } } || ?s = <urn:n:1768>) }"
   {: q:str :}
   s" a union column an index serves in each branch meets the outer binding" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   q store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" t10.v2 = t11.v2" STR:COUNT-SUB 2 T=
   s" one whose store declares no index on a branch's column does not" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: bare:^ :}
   REVIEW-STORE
   s\" {\"col\":\"oi\",\"shape\":\"id\",\"indexed\":true}"
   s\" {\"col\":\"oi\",\"shape\":\"id\"}"
   bare PAIR-REPLACE  bare VEC:BYTES s" {}" arena SCOPED-READ {: plain:^ :}
   q plain sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" t10.v2 = t11.v2" STR:COUNT-SUB 0 T= ;

\ Over TWO-TABLE-STORE, the OPTIONAL's lateral gate, a FROM item's gate and
\ its stand for a maybe value appear only where the store declares an index.
: TEST-INDEX-GATES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   TWO-TABLE-STORE s" {}" arena SCOPED-READ {: store:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: unindexed:^ :}
   TWO-TABLE-STORE s\" ,\"indexed\":true" s" " unindexed PAIR-REPLACE
   unindexed VEC:BYTES s" {}" arena SCOPED-READ {: undeclared:^ :}
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?x <urn:b> ?v } ?v <urn:a> ?w }"
   {: gated:str :}
   s" an indexed column a FROM item meets a maybe value on is gated" T-LABEL
   gated store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" UNION ALL" STR:COUNT-SUB 1 T=
   s" one whose store declares no index is not" T-LABEL
   gated undeclared sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" UNION ALL" STR:COUNT-SUB 0 T=
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { { ?x <urn:b> ?v FILTER NOT EXISTS { ?v <urn:a> ?z } } UNION { ?y <urn:b> ?v FILTER NOT EXISTS { ?y <urn:a> ?z } } } }"
   {: lateral:str :}
   s" an OPTIONAL whose group binds maybe what the scope binds always, on an indexed column, is a lateral" T-LABEL
   lateral store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LEFT JOIN LATERAL" STR:COUNT-SUB 1 T=
   s" one doing so on a column no index serves is not" T-LABEL
   lateral undeclared sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LEFT JOIN LATERAL" STR:COUNT-SUB 0 T=
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?s <urn:b> ?v } OPTIONAL { ?x <urn:b> ?v } ?v <urn:a> ?w }"
   {: stood:str :}
   s" a FROM item reading a maybe value on an indexed column stands for it" T-LABEL
   stood store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (SELECT COALESCE" STR:COUNT-SUB 1 T=
   s" one reading it on a column no index serves does not" T-LABEL
   stood undeclared sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (SELECT COALESCE" STR:COUNT-SUB 0 T= ;

\ Over TWO-TABLE-STORE with urn:b's object a digest slot's or a `lookup`'s
\ column, which no index serves for a bare `=`, no gate.
: TEST-INDEX-ITSELF ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   s\" {\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}}]}" {: tail:str :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: dg:^ :}
   TWO-TABLE-STORE tail
   s\" {\"col\":\"o\",\"shape\":\"id\",\"indexed\":true,\"digest\":\"f.dg\"}}]}"
   dg PAIR-REPLACE  dg VEC:BYTES s" {}" arena SCOPED-READ {: digested:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: lk:^ :}
   TWO-TABLE-STORE tail
   s\" {\"col\":\"v\",\"shape\":\"id\",\"indexed\":true,\"key\":{\"col\":\"k\",\"set\":\"ks\",\"lookup\":{\"from\":\"f.lk\",\"on\":\"k\"}}}}]}"
   lk PAIR-REPLACE
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: keyed:^ :}
   lk VEC:BYTES s\" ,\"sources\":" s\" ,\"keys\":{\"ks\":\"bigint[]\"},\"sources\":"
   keyed PAIR-REPLACE  keyed VEC:BYTES s" {}" arena SCOPED-READ {: looked:^ :}
   s" a FROM item meeting a maybe value on a digested column is not gated" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?x <urn:a> ?v } ?w <urn:b> ?v }"
   digested sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" UNION ALL" STR:COUNT-SUB 0 T=
   s" an EXISTS meeting a maybe outer value on a digested column is not" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?y OPTIONAL { ?y <urn:a> ?x } FILTER EXISTS { ?w <urn:b> ?x } }"
   digested sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" an OPTIONAL meeting one on a lookup's column is not" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?x <urn:a> ?v } OPTIONAL { ?w <urn:b> ?v } }"
   looked sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" UNION ALL" STR:COUNT-SUB 0 T= ;

\ A maybe id value met where no gate can test it, by a number column `=`
\ cannot equal or a computed column no index serves, has no stand.
: TEST-UNTESTABLE-STAND ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   s\" {\"bytes\":16777216,\"shapes\":{\"id\":{\"in\":\"f.id\",\"out\":\"f.term\",\"holds\":\"uri\",\"type\":\"bigint\"},\"num\":{\"in\":\"f.number\",\"out\":\"f.number_term\",\"holds\":[\"http://www.w3.org/2001/XMLSchema#integer\",\"http://www.w3.org/2001/XMLSchema#decimal\"],\"type\":\"numeric\"}},\"sources\":[{\"from\":\"f.a\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:a\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.b\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"indexed\":true}},{\"from\":\"f.c\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:c\"}},\"o\":{\"col\":\"o\",\"shape\":\"num\",\"indexed\":true}}]}"
   s" {}" arena SCOPED-READ {: store:^ :}
   s" a maybe value meeting a column it cannot equal has no stand" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?s <urn:b> ?v } OPTIONAL { ?x <urn:b> ?v } ?w <urn:c> ?v }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" (SELECT COALESCE" STR:COUNT-SUB 0 T=
   s" a sub-SELECT's column doing so has none either" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?s <urn:b> ?v } OPTIONAL { ?x <urn:b> ?v } { SELECT ?w ?v WHERE { ?w <urn:c> ?v } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" (SELECT COALESCE" STR:COUNT-SUB 0 T=
   s" a sub-SELECT's computed column, which no gate tests, has none" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?x OPTIONAL { ?s <urn:b> ?v } OPTIONAL { ?x <urn:b> ?v } { SELECT ?w (?u AS ?v) WHERE { ?w <urn:b> ?u } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" (SELECT COALESCE" STR:COUNT-SUB 0 T= ;

\ Whether sql holds alias tN followed by no digit.
: NAMES-ALIAS? ( str n ^ALLOC:allocator -- bool )
   {: sql:str n:n al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   s" t" a VEC:APPEND n FMT:INT$ a VEC:APPEND a VEC:COUNT {: k:n :}
   sql a VEC:BYTES STR:COUNT-SUB
   10 0 ?do
      i FMT:INT$ a VEC:APPEND sql a VEC:BYTES STR:COUNT-SUB -
      a k VEC:RESIZE-N
   loop 0 > ;

\ Whether sql names every alias from t1 to the highest below t100 it names.
: ALIASES-NAMED? ( str ^ALLOC:allocator -- bool )
   {: sql:str al:^ :}
   0 0 100 1 ?do
      sql i al NAMES-ALIAS? if drop 1+ i then
   loop = ;

\ A source whose p slot is keyed on column pid, its value column label of
\ t.pl's row whose id is pid.
: LOOKUP-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

: TEST-EXISTS-FENCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" a nest of EXISTS under || fences all but the innermost" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER(false || EXISTS { ?a <urn:p:1> ?b FILTER(false || EXISTS { ?b <urn:p:1> ?c FILTER(false || EXISTS { ?c <urn:p:1> ?d }) }) }) }"
   src al PAIR-SQL {: nest:str :}
   nest s"  OFFSET 0))" STR:COUNT-SUB 2 T=
   nest s" t4.o IS NOT NULL))" STR:COUNT-SUB 1 T=
   s" one EXISTS under || takes no fence" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?x FILTER(?x = 1 || EXISTS { ?x <urn:p:1> ?y }) }"
   src al PAIR-SQL s" OFFSET 0" STR:COUNT-SUB 1 T=
   s" a nest of whole FILTER EXISTS takes no fence" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER EXISTS { ?a <urn:p:1> ?b FILTER EXISTS { ?b <urn:p:1> ?c FILTER EXISTS { ?c <urn:p:1> ?d } } } }"
   src al PAIR-SQL s" OFFSET 0" STR:COUNT-SUB 1 T=
   s" a whole FILTER(!EXISTS) over a nest under || is fenced" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER(!EXISTS { ?a <urn:p:1> ?b FILTER(false || EXISTS { ?b <urn:p:1> ?c FILTER(false || EXISTS { ?c <urn:p:1> ?d }) }) }) }"
   src al PAIR-SQL {: negated:str :}
   negated s" OFFSET 0" STR:COUNT-SUB 3 T=
   negated s" t4.o IS NOT NULL))" STR:COUNT-SUB 1 T=
   s" a whole FILTER NOT EXISTS is a subplan meeting the outer row" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER NOT EXISTS { ?a <urn:p:1> ?b } }"
   src al PAIR-SQL
   s" NOT EXISTS (SELECT 1 FROM t.facts AS t2 WHERE t2.s = t1.o AND t2.o IS NOT NULL OFFSET 0)"
   STR:COUNT-SUB 1 T=
   s" a union in a whole FILTER NOT EXISTS meets the outer row in each arm" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER NOT EXISTS { { ?a <urn:p:1> ?b } UNION { ?b <urn:p:1> ?a } } }"
   src al PAIR-SQL
   s" NOT EXISTS (SELECT 1 FROM (SELECT t2.o AS v2 FROM t.facts AS t2 WHERE t2.s = t1.o AND t2.o IS NOT NULL UNION ALL SELECT t3.s FROM t.facts AS t3 WHERE t3.o = t1.o AND t3.s IS NOT NULL) AS t4 OFFSET 0)"
   STR:COUNT-SUB 1 T=
   s" an EXISTS under || holding a whole FILTER NOT EXISTS takes no fence" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER(false || EXISTS { ?a <urn:p:1> ?b FILTER NOT EXISTS { ?b <urn:p:1> ?c } }) }"
   src al PAIR-SQL s" OFFSET 0" STR:COUNT-SUB 2 T=
   s" a NOT EXISTS and an || of EXISTS on one triple's row write one CASE, the || after WHEN" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER NOT EXISTS { ?a <urn:p:2> ?b } FILTER(?s = <urn:c> || EXISTS { ?a <urn:p:3> ?c }) }"
   src al PAIR-SQL
   s" WHERE CASE WHEN ((t1.s = t.id($1)) OR EXISTS (SELECT 1 FROM t.facts AS t3 WHERE t3.s = t1.o AND t3.o IS NOT NULL)) THEN NOT EXISTS (SELECT 1 FROM t.facts AS t2 WHERE t2.s = t1.o AND t2.o IS NOT NULL OFFSET 0) ELSE false END AND t1.s IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" a NOT EXISTS and an || of EXISTS each reading two triples' rows write no CASE" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a . ?a <urn:p:2> ?x FILTER NOT EXISTS { ?s <urn:p:2> ?x } FILTER(?s = <urn:c> || EXISTS { ?s <urn:p:3> ?x }) }"
   src al PAIR-SQL
   s" WHERE t1.o = t2.s AND NOT EXISTS (SELECT 1 FROM t.facts AS t3 WHERE t3.s = t1.s AND t3.o = t2.o OFFSET 0) AND ((t1.s = t.id($1)) OR EXISTS (SELECT 1 FROM t.facts AS t4 WHERE t4.s = t1.s AND t4.o = t2.o)) AND t1.s IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" a lone NOT EXISTS keeps its place among its FILTER's conjuncts" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER(?s != <urn:c> && NOT EXISTS { ?a <urn:p:2> ?b } && ?a != <urn:d>) }"
   src al PAIR-SQL
   s" WHERE coalesce(t1.s <> t.id($1),true) AND NOT EXISTS (SELECT 1 FROM t.facts AS t2 WHERE t2.s = t1.o AND t2.o IS NOT NULL OFFSET 0) AND coalesce(t1.o <> t.id($2),true) AND t1.s IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" a maybe-bound correlation is split by its gate in no row CASE" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a OPTIONAL { ?s <urn:p:2> ?m } FILTER NOT EXISTS { ?m <urn:p:3> ?b } FILTER(?m = <urn:c> || EXISTS { ?m <urn:p:3> ?c }) }"
   src al PAIR-SQL
   s" WHERE NOT (CASE WHEN t1.o IS NOT NULL THEN EXISTS (SELECT 1 FROM t.facts AS t3 WHERE t3.s = t1.o AND t3.o IS NOT NULL) ELSE EXISTS (SELECT 1 FROM t.facts AS t3 WHERE t3.s IS NOT NULL AND t3.o IS NOT NULL) END) AND ((t1.o = t.id($1)) OR (CASE WHEN t1.o IS NOT NULL THEN EXISTS (SELECT 1 FROM t.facts AS t4 WHERE t4.s = t1.o AND t4.o IS NOT NULL) ELSE EXISTS (SELECT 1 FROM t.facts AS t4 WHERE t4.s IS NOT NULL AND t4.o IS NOT NULL) END)) AND t2.s IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" a gate CASE's pieces each write their row's CASE and only their gate's meeting" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a OPTIONAL { ?s <urn:p:2> ?m } FILTER EXISTS { ?m <urn:p:3> ?b FILTER NOT EXISTS { ?b <urn:p:1> ?c } FILTER(?b = <urn:c> || EXISTS { ?b <urn:p:2> ?d }) } }"
   src al PAIR-SQL {: gated:str :}
   gated s" CASE WHEN ((t3.o = t.id($1)) OR EXISTS (SELECT 1 FROM t.facts AS t5 WHERE t5.s = t3.o AND t5.o IS NOT NULL)) THEN NOT EXISTS (SELECT 1 FROM t.facts AS t4 WHERE t4.s = t3.o AND t4.o IS NOT NULL OFFSET 0) ELSE false END"
   STR:COUNT-SUB 2 T=
   gated s" AS t3 WHERE t3.s = t1.o AND CASE WHEN " STR:COUNT-SUB 1 T=
   gated s" AS t3 WHERE CASE WHEN " STR:COUNT-SUB 1 T=
   s" an || of EXISTS reading a derived table's column beside a triple's writes no CASE" T-LABEL
   s" SELECT * WHERE { { SELECT ?a WHERE { ?s <urn:p:1> ?a } LIMIT 5 } ?b <urn:seed> ?z FILTER NOT EXISTS { ?z <urn:p:2> ?c } FILTER(?a = <urn:c> || EXISTS { ?z <urn:p:3> ?a }) }"
   src al PAIR-SQL s"  CASE WHEN " STR:COUNT-SUB 0 T=
   s" an || whose EXISTS has no source writes no CASE" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o FILTER NOT EXISTS { ?o <urn:p:2> ?c } FILTER(?s = <urn:a> || EXISTS { ?s <urn:none> ?o }) }"
   src al PAIR-SQL s"  CASE WHEN " STR:COUNT-SUB 0 T=
   s" a NOT EXISTS and an || of EXISTS reading a `lookup` column write no CASE" T-LABEL
   s" SELECT * WHERE { ?s ?p ?o FILTER NOT EXISTS { ?o ?p ?c } FILTER(?s = <urn:a> || EXISTS { ?s ?q ?o }) }"
   LOOKUP-STORE al PAIR-SQL {: looked:str :}
   looked s"  CASE WHEN " STR:COUNT-SUB 0 T=
   looked s" NOT EXISTS (" STR:COUNT-SUB 1 T=
   s" an || whose EXISTS has no source but a subquery inside writes no CASE" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o FILTER NOT EXISTS { ?o <urn:p:2> ?c } FILTER(?s = <urn:a> || EXISTS { { ?o <urn:p:3> ?d FILTER EXISTS { ?d <urn:p:1> ?e } } ?s <urn:none> ?o }) }"
   src al PAIR-SQL s"  CASE WHEN " STR:COUNT-SUB 0 T=
   s" an EXISTS under || written as false fences none around it" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?a FILTER(?a = <urn:a> || EXISTS { ?a <urn:p:1> ?b FILTER(?b = <urn:a> || EXISTS { { ?b <urn:p:2> ?c FILTER(?c = <urn:a> || EXISTS { ?c <urn:p:1> ?d }) } UNION { ?b <urn:p:3> ?c } ?b <urn:none> ?e }) }) }"
   src al PAIR-SQL {: dead:str :}
   dead s" OR false)" STR:COUNT-SUB 1 T=  dead s" OFFSET 0" STR:COUNT-SUB 1 T=
   s" two equal FILTERs of an || whose EXISTS has no source write one condition" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?o FILTER(?s = <urn:a> || EXISTS { ?s <urn:none> ?o }) FILTER(?s = <urn:a> || EXISTS { ?s <urn:none> ?o }) }"
   src al PAIR-SQL s" OR false)" STR:COUNT-SUB 1 T= ;

\ A walk in an EXISTS joins its table only where the outer layer binds
\ its column's variable.
: TEST-WALK-SUBSTITUTED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" a walk the outer layer does not meet takes no alias" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?s <urn:seed>+ ?x FILTER(BOUND(?x)) } }"
   src al PAIR-SQL al ALIASES-NAMED? TTRUE
   s" a walk to an outer variable meets it" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?o <urn:seed>+ ?s } }"
   src al PAIR-SQL s" WHERE t5.v0 = t1.s)" STR:COUNT-SUB 1 T= ;

\ Where only the set of solutions is read, a `+` whose object nothing else
\ names is one step; a read end, or a volatile call under a SELECT, walks.
: TEST-ONE-STEP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" a + in an EXISTS is one step" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?s <urn:p:1>+ ?y } }"
   src al PAIR-SQL {: ex:str :}
   ex s" WITH RECURSIVE" STR:COUNT-SUB 0 T=
   ex s" t.facts AS" STR:COUNT-SUB 2 T=
   s" a + in a NOT EXISTS is one step" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER NOT EXISTS { ?s <urn:p:1>+ ?y } }"
   src al PAIR-SQL {: ne:str :}
   ne s" WITH RECURSIVE" STR:COUNT-SUB 0 T=
   ne s" t.facts AS" STR:COUNT-SUB 2 T=
   s" a + in a MINUS is one step" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o MINUS { ?s <urn:p:1>+ ?y } }"
   src al PAIR-SQL {: mi:str :}
   mi s" WITH RECURSIVE" STR:COUNT-SUB 0 T=
   mi s" t.facts AS" STR:COUNT-SUB 2 T=
   s" a + in an EXISTS under || is one step" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p:1> ?o FILTER(?o = <urn:c> || EXISTS { ?s <urn:p:1>+ ?y }) }"
   src al PAIR-SQL s" WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" a + whose end a FILTER reads walks" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?s <urn:p:1>+ ?y FILTER(?y != <urn:c>) } }"
   src al PAIR-SQL s" WITH RECURSIVE" STR:COUNT-SUB 1 T=
   s" a + whose end is projected walks" T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?s <urn:p:1>+ ?y } }"
   src al PAIR-SQL s" WITH RECURSIVE" STR:COUNT-SUB 1 T=
   s" a + whose end is an outer variable walks" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?y FILTER EXISTS { ?s <urn:p:1>+ ?y } }"
   src al PAIR-SQL s" WITH RECURSIVE" STR:COUNT-SUB 1 T=
   s" a + under SELECT DISTINCT is one step" T-LABEL
   s" SELECT DISTINCT ?s WHERE { ?s <urn:p:1>+ ?free }"
   src al PAIR-SQL s" WITH RECURSIVE" STR:COUNT-SUB 0 T=
   s" a + under an ungrouped SELECT DISTINCT is one step" T-LABEL
   s" SELECT DISTINCT ?s (STR(?s) AS ?t) WHERE { ?s <urn:p:1>+ ?free }"
   src al PAIR-SQL {: ud:str :}
   ud s" WITH RECURSIVE" STR:COUNT-SUB 0 T=  ud s" t.facts AS" STR:COUNT-SUB 1 T=
   s" a + under a SELECT DISTINCT that calls STRUUID walks" T-LABEL
   s" SELECT DISTINCT ?s ?u WHERE { ?s <urn:p:1>+ ?free BIND(STRUUID() AS ?u) }"
   src al PAIR-SQL s" WITH RECURSIVE" STR:COUNT-SUB 1 T= ;

\ pd4-F2's walk is spent: its seeds are a sub-SELECT's ?m, which nothing
\ reads after it, so its CTE holds no k and its answer meets nothing on k.
: TEST-SPENT-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" test/sparql/corpus/pd4-F2.rq" q FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   s" a spent walk carries no seed" T-LABEL
   q VEC:BYTES st VEC:BYTES al PAIR-SQL {: sql:str :}
   sql s" w AS (SELECT p.b AS e FROM" STR:COUNT-SUB 1 T=
   sql s" SELECT k AS v" STR:COUNT-SUB 0 T= ;

: TEST-SEMI-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   s" a walk whose end only a FILTER at the meet reads is a semi join" T-LABEL
   s" SELECT DISTINCT ?s WHERE { ?s <urn:a> ?d . ?s <urn:b>+ ?e FILTER(?e = ?d) }"
   st VEC:BYTES al PAIR-SQL {: semi:str :}
   semi s" EXISTS (SELECT 1 FROM (SELECT k AS" STR:COUNT-SUB 1 T=
   semi s" CROSS JOIN (SELECT k AS" STR:COUNT-SUB 0 T=
   s" a walk whose end is projected joins" T-LABEL
   s" SELECT DISTINCT ?s ?e WHERE { ?s <urn:a> ?d . ?s <urn:b>+ ?e FILTER(?e = ?d) }"
   st VEC:BYTES al PAIR-SQL {: joined:str :}
   joined s" EXISTS (SELECT 1 FROM (SELECT k AS" STR:COUNT-SUB 0 T=
   joined s" CROSS JOIN (SELECT k AS" STR:COUNT-SUB 1 T= ;

\ On the corpus store, where $3 is <urn:n:7>, sameTerm of ?o and it, either
\ way round and in an OPTIONAL, writes ?o's compare once, as `=` does.
: TEST-SAME-ONCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   s" sameTerm of a variable and an IRI writes it once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o . ?s <urn:e> ?f FILTER(sameTerm(?o, <urn:n:7>)) }"
   st VEC:BYTES al PAIR-SQL s" = f.id($3)" STR:COUNT-SUB 1 T=
   s" sameTerm of an IRI and a variable writes it once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o . ?s <urn:e> ?f FILTER(sameTerm(<urn:n:7>, ?o)) }"
   st VEC:BYTES al PAIR-SQL s" = f.id($3)" STR:COUNT-SUB 1 T=
   s" sameTerm in an OPTIONAL writes it once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:e> ?f OPTIONAL { ?s <urn:a> ?o . ?s <urn:b> ?g FILTER(sameTerm(?o, <urn:n:7>)) } }"
   st VEC:BYTES al PAIR-SQL s" = f.id($3)" STR:COUNT-SUB 1 T= ;

\ After a union of walks, whatever its last arm, the next item at its level
\ drops its group's unread BIND: the reads kept for the arms end with it.
: TEST-UNION-READS-END ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   s" a union after a union of walks drops an unread BIND" T-LABEL
   s" SELECT ?s ?z WHERE { { ?s <urn:a> ?o . ?o <urn:a>+ ?x } UNION { ?s <urn:b> ?o . ?o <urn:b>+ ?x } { ?s <urn:e> ?m . ?m <urn:a>+ ?z BIND(RAND() AS ?r) } UNION { ?s <urn:e> ?z } }"
   st VEC:BYTES al PAIR-SQL s" sparql.rand()" STR:COUNT-SUB 0 T=
   s" an OPTIONAL after a union of walks drops an unread BIND" T-LABEL
   s" SELECT ?s ?z WHERE { { ?s <urn:a> ?o . ?o <urn:a>+ ?x } UNION { ?s <urn:b> ?o . ?o <urn:b>+ ?x } OPTIONAL { ?s <urn:e> ?m . ?m <urn:a>+ ?z BIND(RAND() AS ?r) } }"
   st VEC:BYTES al PAIR-SQL s" sparql.rand()" STR:COUNT-SUB 0 T=
   s" a union after a union whose last arm reads no graph drops an unread BIND" T-LABEL
   s" SELECT ?s ?z WHERE { { ?s <urn:a> ?o . ?o <urn:a>+ ?x } UNION { GRAPH <urn:none> { ?s <urn:b> ?o } } { ?s <urn:e> ?m . ?m <urn:a>+ ?z BIND(RAND() AS ?r) } UNION { ?s <urn:e> ?z } }"
   st VEC:BYTES al PAIR-SQL s" sparql.rand()" STR:COUNT-SUB 0 T= ;

\ A walk that takes the rest as a CTE, and the walk after the BIND, each
\ meet ?d on the column the rest gave it: the WHERE finds it, not freed.
: TEST-REST-MET ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk meets a column of the rest in its WHERE" T-LABEL
   s" SELECT * { ?d <urn:b>+ ?d . ?b <urn:b> ?d BIND(1 AS ?z) <urn:x1> <urn:b>? ?d }"
   ONE-FROM-ROWS-STORE al PAIR-SQL
   s" WHERE t4.v1 = t5.v1 AND t4.v1 = t.id(t9.v1)) AS t10 " STR:COUNT-SUB 1 T= ;

\ Sources each binding the GROUP BY variable to a constant of its own
\ group on their own by a SAMPLE; a count of them is one scan.
: TEST-APART-SPLIT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" a count per apart constant scans the sources once" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE{?s?p?o} GROUP BY ?p" src al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t3.v1,$3,t3.v3))::text AS b FROM (SELECT t2.v1 AS v1, (t2.a0) AS v3 FROM (SELECT t1.v1 AS v1, sparql.number(coalesce(sum(t1.a0),0),'integer') AS a0 FROM (SELECT x.v1, x.a0 FROM (SELECT count(*) FILTER (WHERE u.s IS NOT NULL AND u.o IS NOT NULL) AS c0, count(*) FILTER (WHERE u.s IS NOT NULL AND u.o IS NOT NULL) AS c2, count(*) FILTER (WHERE u.s IS NOT NULL AND u.o IS NOT NULL) AS c4, count(*) FILTER (WHERE u.s IS NOT NULL AND u.o IS NOT NULL) AS c6 FROM (SELECT * FROM t.facts AS u OFFSET 0) AS u WHERE (u.s IS NOT NULL AND u.o IS NOT NULL)) AS s CROSS JOIN LATERAL (VALUES (s.c0 > 0, E'{\"type\":\"uri\",\"value\":\"urn:seed\"}'::jsonb, s.c0), (s.c2 > 0, E'{\"type\":\"uri\",\"value\":\"urn:p:1\"}'::jsonb, s.c2), (s.c4 > 0, E'{\"type\":\"uri\",\"value\":\"urn:p:2\"}'::jsonb, s.c4), (s.c6 > 0, E'{\"type\":\"uri\",\"value\":\"urn:p:3\"}'::jsonb, s.c6)) AS x(ok, v1, a0) WHERE x.ok) AS t1 GROUP BY t1.v1) AS t2) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a sample per apart constant groups each source" T-LABEL
   s" SELECT ?p (SAMPLE(?o) AS ?n) WHERE{?s?p?o} GROUP BY ?p" src al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t2.v1,$3,t.term(t2.v3)))::text AS b FROM (SELECT t1.v1 AS v1, (t1.a0) AS v3 FROM (SELECT E'{\"type\":\"uri\",\"value\":\"urn:seed\"}'::jsonb AS v1, any_value(u.o) AS a0 FROM t.facts AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL GROUP BY E'{\"type\":\"uri\",\"value\":\"urn:seed\"}'::jsonb UNION ALL SELECT E'{\"type\":\"uri\",\"value\":\"urn:p:1\"}'::jsonb, any_value(u.o) FROM t.facts AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL GROUP BY E'{\"type\":\"uri\",\"value\":\"urn:p:1\"}'::jsonb UNION ALL SELECT E'{\"type\":\"uri\",\"value\":\"urn:p:2\"}'::jsonb, any_value(u.o) FROM t.facts AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL GROUP BY E'{\"type\":\"uri\",\"value\":\"urn:p:2\"}'::jsonb UNION ALL SELECT E'{\"type\":\"uri\",\"value\":\"urn:p:3\"}'::jsonb, any_value(u.o) FROM t.facts AS u WHERE u.s IS NOT NULL AND u.o IS NOT NULL GROUP BY E'{\"type\":\"uri\",\"value\":\"urn:p:3\"}'::jsonb) AS t1) AS t2 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a sample per shared column regroups the sources" T-LABEL
   s" SELECT ?s (SAMPLE(?o) AS ?n) WHERE{?s?p?o} GROUP BY ?s" src al PAIR-SQL
   s" GROUP BY " STR:COUNT-SUB 5 T= ;

\ src with a shape doc listed before id, through which the sources of
\ urn:g1 and urn:g3 read s.
: DOC-SUBJECTS ( str ^ALLOC:allocator -- str ) {: src:str al:^ :}
   al 0 [type] u8 VEC:NEW {: shaped:^ :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   src s\" \"shapes\": {\"id\": "
   s\" \"shapes\": {\"doc\": {\"in\": \"t.doc\", \"out\": \"t.doc_term\", \"holds\": \"uri\"}, \"id\": "
   shaped PAIR-REPLACE
   shaped VEC:BYTES s\" \"urn:g1\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\""
   s\" \"urn:g1\"}, \"s\": {\"col\": \"s\", \"shape\": \"doc\"" half PAIR-REPLACE
   half VEC:BYTES s\" \"urn:g3\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\""
   s\" \"urn:g3\"}, \"s\": {\"col\": \"s\", \"shape\": \"doc\"" out PAIR-REPLACE
   out VEC:BYTES ;

\ Role graphs urn:g0 and urn:g1 of `rows` F t.r: urn:g0's object a `cols`
\ of no `present`, urn:g1's read through its key's `lookup`.
: PRESENCE-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"c0\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g0\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"cols\": [{\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"unit\", \"shape\": \"id\", \"indexed\": true}]}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"o_ref\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}]}" ;

\ Role graphs of one source each, whose `from`s differ and whose `rows` F
\ is one: a count per graph reads F once where the graphs share its scan.
: TEST-GRAPH-ROWS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 false GRAPH-ROWS-STORE {: src:str :}
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> } GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   {: per:str :}
   s" a count per role graph scans their shared rows once, counting each once"
   T-LABEL per src al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t7.v3,$3,t7.v4))::text AS b FROM (SELECT t6.v3 AS v3, (t6.a0) AS v4 FROM (SELECT t5.v3 AS v3, sparql.number(coalesce(sum(t5.a0),0),'integer') AS a0 FROM (SELECT x.v3, x.a0 FROM (SELECT count(*) FILTER (WHERE u.c0) AS c0, count(*) FILTER (WHERE u.c1) AS c2, count(*) FILTER (WHERE u.c2) AS c4, count(*) FILTER (WHERE u.c3) AS c6 FROM (SELECT * FROM t.r AS u OFFSET 0) AS u WHERE (u.c0) OR (u.c1) OR (u.c2) OR (u.c3)) AS s CROSS JOIN LATERAL (VALUES (s.c0 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g0\"}'::jsonb, s.c0), (s.c2 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g1\"}'::jsonb, s.c2), (s.c4 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g2\"}'::jsonb, s.c4), (s.c6 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g3\"}'::jsonb, s.c6)) AS x(ok, v3, a0) WHERE x.ok) AS t5 GROUP BY t5.v3) AS t6) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a count per role graph of a constant subject reads t.r by its key"
   T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> } GRAPH ?g { <urn:x:1> ?p ?o } } GROUP BY ?g"
   src al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($3,t7.v2,$4,t7.v3))::text AS b FROM (SELECT t6.v2 AS v2, (t6.a0) AS v3 FROM (SELECT t5.v2 AS v2, sparql.number(coalesce(sum(t5.a0),0),'integer') AS a0 FROM (SELECT x.v2, x.a0 FROM (SELECT count(*) FILTER (WHERE u.c0 AND u.s = t.id($1)) AS c0, count(*) FILTER (WHERE u.c1 AND u.s = t.id($1)) AS c2, count(*) FILTER (WHERE u.c2 AND u.s = t.id($1)) AS c4, count(*) FILTER (WHERE u.c3 AND u.s = t.id($1)) AS c6 FROM LATERAL (SELECT * FROM t.r AS u WHERE u.s = t.id($1) OFFSET 0) AS u WHERE (u.c0 AND (u.s = t.id($1))) OR (u.c1 AND (u.s = t.id($1))) OR (u.c2 AND (u.s = t.id($1))) OR (u.c3 AND (u.s = t.id($1)))) AS s CROSS JOIN LATERAL (VALUES (s.c0 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g0\"}'::jsonb, s.c0), (s.c2 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g1\"}'::jsonb, s.c2), (s.c4 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g2\"}'::jsonb, s.c4), (s.c6 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g3\"}'::jsonb, s.c6)) AS x(ok, v2, a0) WHERE x.ok) AS t5 GROUP BY t5.v2) AS t6) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a count per role graph whose objects test presence reads t.r fenced"
   T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   PRESENCE-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t5.v3,$3,t5.v4))::text AS b FROM (SELECT t4.v3 AS v3, (t4.a0) AS v4 FROM (SELECT t3.v3 AS v3, sparql.number(coalesce(sum(t3.a0),0),'integer') AS a0 FROM (SELECT x.v3, x.a0 FROM (SELECT count(*) FILTER (WHERE u.c0 AND (u.o IS NOT NULL OR u.unit IS NOT NULL)) AS c0, count(*) FILTER (WHERE u.c1 AND (SELECT a.label FROM t.ol AS a WHERE a.id = u.o_ref) IS NOT NULL) AS c2 FROM (SELECT * FROM t.r AS u OFFSET 0) AS u WHERE (u.c0 AND ((u.o IS NOT NULL OR u.unit IS NOT NULL))) OR (u.c1 AND ((SELECT a.label FROM t.ol AS a WHERE a.id = u.o_ref) IS NOT NULL))) AS s CROSS JOIN LATERAL (VALUES (s.c0 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g0\"}'::jsonb, s.c0), (s.c2 > 0, E'{\"type\":\"uri\",\"value\":\"urn:g1\"}'::jsonb, s.c2)) AS x(ok, v3, a0) WHERE x.ok) AS t3 GROUP BY t3.v3) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a count of a variable bound always reads its graph's one count" T-LABEL
   s" SELECT ?g (COUNT(?s) AS ?n) WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> } GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   src al PAIR-SQL s" count(" STR:COUNT-SUB 4 T=
   s" role graphs with no aggregate each probe their own from" T-LABEL
   s" SELECT DISTINCT ?g WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> } GRAPH ?g { ?s ?p ?o } }"
   src al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t6.v3))::text AS b FROM (SELECT t5.v3 AS v3 FROM (SELECT E'{\"type\":\"uri\",\"value\":\"urn:g0\"}'::jsonb AS v3 WHERE EXISTS (SELECT FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c0) AS t1) UNION ALL SELECT E'{\"type\":\"uri\",\"value\":\"urn:g1\"}'::jsonb WHERE EXISTS (SELECT FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c1) AS t2) UNION ALL SELECT E'{\"type\":\"uri\",\"value\":\"urn:g2\"}'::jsonb WHERE EXISTS (SELECT FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c2) AS t3) UNION ALL SELECT E'{\"type\":\"uri\",\"value\":\"urn:g3\"}'::jsonb WHERE EXISTS (SELECT FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c3) AS t4)) AS t5) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a role graph whose rows no other gives reads its own from" T-LABEL
   al 0 [type] u8 VEC:NEW {: own:^ :}
   src s\" \"t.r\", \"where\": \"c3\"" s\" \"t.q\", \"where\": \"c3\""
   own PAIR-REPLACE
   per own VEC:BYTES al PAIR-SQL {: lone:str :}
   lone s" t.r AS u" STR:COUNT-SUB 1 T=  lone s" t.q" STR:COUNT-SUB 1 T=
   lone s" (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.q AS u WHERE u.c3) AS t" STR:COUNT-SUB 1 T=
   s" a role graph sharing no scan reads its own from" T-LABEL
   al 0 [type] u8 VEC:NEW 4 true GRAPH-ROWS-STORE {: more:str :}
   s" SELECT ?g ?s (COUNT(*) AS ?n) WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> <urn:g4> } GRAPH ?g { ?s ?p ?o } } GROUP BY ?g ?s"
   more al PAIR-SQL {: mixed:str :}
   mixed s" t.r AS u" STR:COUNT-SUB
   mixed s" (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c" STR:COUNT-SUB T=
   mixed s" t.facts AS" STR:COUNT-SUB 1 T=
   s" a graph its own pattern binds reads no shared rows" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?g ?p ?o } } GROUP BY ?g"
   src al PAIR-SQL {: bound:str :}
   bound s" t.r AS u" STR:COUNT-SUB
   bound s" (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c" STR:COUNT-SUB T=
   s" a group with a FILTER reads no shared rows" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o FILTER(?o != <urn:x>) } } GROUP BY ?g"
   src al PAIR-SQL {: kept:str :}
   kept s" t.r AS u" STR:COUNT-SUB
   kept s" (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c" STR:COUNT-SUB T=
   s" a repeated key shares scans as the key once does" T-LABEL
   src al DOC-SUBJECTS {: docs:str :}
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> } GRAPH ?g { ?s ?p ?o } } GROUP BY ?s ?s"
   docs al PAIR-SQL
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { VALUES ?g { <urn:g0> <urn:g1> <urn:g2> <urn:g3> } GRAPH ?g { ?s ?p ?o } } GROUP BY ?s"
   docs al PAIR-SQL T$= ;

\ Sources urn:p:0 and urn:p:1 of `rows` t.r, scan t.r_scan, and urn:p:2 of
\ t.q, scoped, scan t.q_scan.
: SCAN-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"c0\", \"scan\": \"t.r_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:0\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\", \"scan\": \"t.r_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.q\", \"where\": \"c2\", \"scope\": \"d\", \"scan\": \"t.q_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ Sources urn:p:1 of `rows` t.r, scan t.r_scan, and urn:p:2 of t.q, scan
\ t.q_scan: no two share F.
: SCAN-APART ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"ok\", \"scan\": \"t.r_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.q\", \"where\": \"ok\", \"scan\": \"t.q_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ Sources of graphs urn:g0 and urn:g1 of `rows` t.r, scan t.r_scan, and of
\ urn:g2 of t.q, scan t.q_scan, each reading its predicate from column p.
: SCAN-GRAPHS ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"c0\", \"scan\": \"t.r_scan\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g0\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c1\", \"scan\": \"t.r_scan\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.q\", \"where\": \"c2\", \"scan\": \"t.q_scan\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g2\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ Sources of graph urn:g0 of `rows` t.r, scan t.r_scan, and of urn:g1 of
\ t.q, scan t.q_scan, urn:g1's object read through its key's `lookup`.
: SCAN-LOOKUP ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"ok\", \"scan\": \"t.r_scan\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g0\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.q\", \"where\": \"ok\", \"scan\": \"t.q_scan\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"o_ref\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}]}" ;

\ SCAN-APART with urn:p:1's object a number, of native order.
: SCAN-NUMBERS ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\"}}, \"sources\": [{\"rows\": {\"from\": \"t.r\", \"where\": \"ok\", \"scan\": \"t.r_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"num\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.q\", \"where\": \"ok\", \"scan\": \"t.q_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ Source urn:p:2 of `rows` t.q, scoped, scan t.q_scan, its object keyed on k
\ in set ks.
: SCAN-KEYED ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"ks\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"t.q\", \"where\": \"c2\", \"scope\": \"d\", \"scan\": \"t.q_scan\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"key\": {\"col\": \"k\", \"set\": \"ks\"}, \"indexed\": true}}]}" ;

\ Checks that the query over store reads t.r_scan once and t.r nowhere.
: SCAN-ONLY ( str str ^ALLOC:allocator -- ) {: text:str store:str al:^ :}
   text store al PAIR-SQL {: sql:str :}
   sql s"  t.r_scan AS u" STR:COUNT-SUB 1 T=  sql s"  t.r AS" STR:COUNT-SUB 0 T= ;

\ Checks that the query over store reads t.r once and no scan.
: F-ONLY ( str str ^ALLOC:allocator -- ) {: text:str store:str al:^ :}
   text store al PAIR-SQL {: sql:str :}
   sql s"  t.r AS u" STR:COUNT-SUB 1 T=  sql s" _scan" STR:COUNT-SUB 0 T= ;

\ Checks that the query over SCAN-APART reads each scan once and no F.
: SCANS-ONLY ( str ^ALLOC:allocator -- ) {: text:str al:^ :}
   text SCAN-APART al PAIR-SQL {: sql:str :}
   sql s"  t.r_scan AS u" STR:COUNT-SUB 1 T=  sql s"  t.q_scan AS u" STR:COUNT-SUB 1 T=
   sql s"  t.r AS" STR:COUNT-SUB sql s"  t.q AS" STR:COUNT-SUB + 0 T= ;

: TEST-SCAN-READS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a count per graph unpivots F's scan and reads one alone through it"
   T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   SCAN-GRAPHS al PAIR-SQL {: per:str :}
   per s" FROM (SELECT * FROM t.r_scan AS u OFFSET 0) AS u WHERE (u.c0) OR (u.c1)"
   STR:COUNT-SUB 1 T=
   per s" FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.q_scan AS u WHERE u.c2) AS t3"
   STR:COUNT-SUB 1 T=
   per s"  t.r AS" STR:COUNT-SUB per s"  t.q AS" STR:COUNT-SUB + 0 T=
   s" a lone leaf counted alone reads its scan, tested as F" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p"
   SCAN-STORE al PAIR-SQL {: lone:str :}
   lone s" FROM t.q_scan AS u WHERE u.c2 AND u.d GROUP BY" STR:COUNT-SUB 1 T=
   lone s" u.c2" STR:COUNT-SUB 1 T=  lone s" u.d" STR:COUNT-SUB 1 T=
   s" a scoped read a key pins tests no d, so its match keeps it on F" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s <urn:p:2> <urn:x:1> }" SCAN-KEYED
   s\" {\"ks\": {\"urn:x:1\": \"{1}\"}}" al PAIR-KEYED-SQL {: pinned:str :}
   pinned s" FROM t.q AS u WHERE u.c2) AS t1 WHERE t1.c2 = " STR:COUNT-SUB 1 T=
   pinned s" _scan" STR:COUNT-SUB 0 T=
   s" each branch grouped alone reads its scan" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p"
   SCAN-APART al PAIR-SQL {: each:str :}
   each s" _scan AS u WHERE u.ok GROUP BY" STR:COUNT-SUB 2 T=
   each s"  t.r AS" STR:COUNT-SUB each s"  t.q AS" STR:COUNT-SUB + 0 T=
   s" a branch a term narrows reads F" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { { <urn:x:1> <urn:p:1> ?o BIND(<urn:p:1> AS ?p) } UNION { ?s <urn:p:2> ?o BIND(<urn:p:2> AS ?p) } } GROUP BY ?p"
   SCAN-APART al PAIR-SQL {: narrow:str :}
   narrow s" FROM t.r AS u WHERE u.ok AND u.s = t.id($1) OFFSET 0) AS t1 WHERE t1.c1 = t.id($1)"
   STR:COUNT-SUB 1 T=
   narrow s" FROM t.q_scan AS u WHERE u.ok) AS t2 GROUP BY" STR:COUNT-SUB 1 T=
   s" with no aggregate each leaf probes F, never its scan" T-LABEL
   s" SELECT ?p WHERE { ?s ?p ?o } GROUP BY ?p" SCAN-STORE al PAIR-SQL
   s" SELECT DISTINCT ?p WHERE { ?s ?p ?o }" SCAN-STORE al PAIR-SQL
   {: grouped:str distinct:str :}
   grouped s" EXISTS (SELECT FROM t.q AS u WHERE u.c2 AND u.d)" STR:COUNT-SUB 1 T=
   grouped s" EXISTS (SELECT FROM t.r AS u WHERE u.c0)" STR:COUNT-SUB 1 T=
   grouped s" EXISTS (SELECT FROM t.r AS u WHERE u.c1)" STR:COUNT-SUB 1 T=
   grouped s" _scan" STR:COUNT-SUB 0 T=
   distinct grouped T$=
   al 0 [type] u8 VEC:NEW {: one:^ :}
   SCAN-GRAPHS s\" \"where\": \"c1\"" s\" \"where\": \"c0\"" one PAIR-REPLACE
   s" SELECT ?g WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   one VEC:BYTES al PAIR-SQL {: graphs:str :}
   graphs s" EXISTS (SELECT FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.q AS u WHERE u.c2) AS t3)"
   STR:COUNT-SUB 1 T=
   graphs s" EXISTS (SELECT FROM (SELECT u.s AS c1, u.p AS c2, u.o AS c3 FROM t.r AS u WHERE u.c0)"
   STR:COUNT-SUB 2 T=
   graphs s" _scan" STR:COUNT-SUB 0 T=
   s" a branch joined to its key's lookup reads F" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g"
   SCAN-LOOKUP al PAIR-SQL {: joined:str :}
   joined s" FROM t.q AS u WHERE u.ok) AS t2 LEFT JOIN t.ol AS t2o ON t2o.id = t2.c3"
   STR:COUNT-SUB 1 T=
   joined s" FROM t.r_scan AS u WHERE u.ok) AS t1 GROUP BY" STR:COUNT-SUB 1 T=
   s" groups and distinct solutions read every row of F through its scan"
   T-LABEL
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?o" SCAN-APART al SCAN-ONLY
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(COUNT(?s) > 1)"
   SCAN-APART al SCAN-ONLY
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(?s = <urn:x:1> || COUNT(*) > 1)"
   SCAN-APART al SCAN-ONLY
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(COUNT(*) = 1)"
   SCAN-APART al SCAN-ONLY
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?o ORDER BY ?o LIMIT 3"
   SCAN-APART al SCAN-ONLY
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?o ORDER BY DESC(?n) LIMIT 3"
   SCAN-APART al SCAN-ONLY
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } LIMIT 1" SCAN-APART al SCAN-ONLY
   s" SELECT DISTINCT ?o WHERE { ?s <urn:p:1> ?o }" SCAN-APART al SCAN-ONLY
   s" SELECT ?o (GROUP_CONCAT(STR(?s)) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?o"
   SCAN-APART al SCAN-ONLY
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s <urn:p:1> ?o } UNION { ?s <urn:p:2> ?o } } GROUP BY ?o"
   al SCANS-ONLY
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s <urn:p:1> ?o } UNION { ?s <urn:p:2> ?o } } GROUP BY ?o ORDER BY DESC(?n) LIMIT 3"
   al SCANS-ONLY
   s" groups or distinct solutions below the query's own level read F"
   T-LABEL
   s" SELECT ?n WHERE { { SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s } FILTER(?s = <urn:x:1>) }"
   SCAN-APART al F-ONLY
   s" SELECT ?n WHERE { BIND(<urn:x:1> AS ?s) { SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s } }"
   SCAN-APART al F-ONLY
   s" SELECT ?n WHERE { VALUES ?s { <urn:x:1> } { SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s } }"
   SCAN-APART al F-ONLY
   s" SELECT ?s WHERE { { SELECT DISTINCT ?s WHERE { ?s <urn:p:1> ?o } } FILTER(?s = <urn:x:1>) }"
   SCAN-APART al F-ONLY
   s" SELECT ?s WHERE { ?s <urn:p:2> ?x FILTER EXISTS { SELECT ?y WHERE { ?y <urn:p:1> ?o } GROUP BY ?y } }"
   SCAN-APART al F-ONLY
   s" SELECT ?s WHERE { ?s <urn:p:2> ?x FILTER EXISTS { SELECT ?x (COUNT(*) AS ?n) WHERE { ?x <urn:p:1> ?o } GROUP BY ?x } }"
   SCAN-APART al F-ONLY
   s" SELECT ?s WHERE { ?s <urn:p:2> ?x MINUS { SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s } }"
   SCAN-APART al F-ONLY
   s" SELECT ?s WHERE { ?s <urn:p:2> ?x FILTER EXISTS { SELECT ?s WHERE { ?s <urn:p:1> ?o } GROUP BY ?s } }"
   SCAN-APART al F-ONLY
   s" SELECT ?n WHERE { { SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s <urn:p:1> ?o } UNION { ?s <urn:p:2> ?o } } GROUP BY ?o } }"
   SCAN-APART al F-ONLY
   s" groups a condition of the query narrows above read F" T-LABEL
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(?s = <urn:x:1>)"
   SCAN-APART al F-ONLY
   s" SELECT ?k (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY (?s AS ?k) HAVING(?k = <urn:x:1>)"
   SCAN-APART al F-ONLY
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(?s = <urn:x:1> && COUNT(*) > 1)"
   SCAN-APART al F-ONLY
   s" groups or distinct solutions trailing VALUES join read F" T-LABEL
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s VALUES ?s { <urn:x:1> }"
   SCAN-APART al F-ONLY
   s" SELECT DISTINCT ?s WHERE { ?s <urn:p:1> ?o } VALUES ?s { <urn:x:1> }" SCAN-APART al F-ONLY
   s" groups or distinct solutions read until a slice or ASK stops read F"
   T-LABEL
   s" SELECT DISTINCT ?o WHERE { ?s <urn:p:1> ?o } LIMIT 3" SCAN-APART al F-ONLY
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?o LIMIT 3" SCAN-APART al F-ONLY
   s" ASK { ?s <urn:p:1> ?o } GROUP BY ?o" SCAN-APART al F-ONLY
   s" ASK { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(COUNT(*) > 1)" SCAN-APART al F-ONLY
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { { ?s <urn:p:1> ?o } UNION { ?s <urn:p:2> ?o } } GROUP BY ?o LIMIT 3"
   SCAN-APART al F-ONLY
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?s ?p ?o } } GROUP BY ?g LIMIT 3"
   SCAN-GRAPHS al PAIR-SQL s" _scan" STR:COUNT-SUB 0 T=
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?o ORDER BY ?o LIMIT 3"
   SCAN-NUMBERS al F-ONLY
   s" SELECT DISTINCT ?o WHERE { ?s <urn:p:1> ?o } ORDER BY ?o LIMIT 3"
   SCAN-NUMBERS al F-ONLY
   s" one group read to its last row reads the scan" T-LABEL
   s" ASK { ?s <urn:p:1> ?o } HAVING(COUNT(*) > 5)" SCAN-APART al SCAN-ONLY
   s" SELECT (COUNT(*) AS ?n) (MAX(?o) AS ?m) WHERE { ?s <urn:p:1> ?o }"
   SCAN-NUMBERS al SCAN-ONLY
   s" one group of native MIN or MAX alone reads F, which ends at an index end"
   T-LABEL
   s" SELECT (MAX(?o) AS ?m) WHERE { ?s <urn:p:1> ?o }" SCAN-NUMBERS al F-ONLY
   s" SELECT (MIN(?o) AS ?m) WHERE { ?s <urn:p:1> ?o }" SCAN-NUMBERS al F-ONLY
   s" ASK { ?s <urn:p:1> ?o } HAVING(MAX(?o) > 1)" SCAN-NUMBERS al F-ONLY
   s" a union's one group of native MIN or MAX reads F, each partial uncounted"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: nums:^ :}
   SCAN-NUMBERS
   s\" \"o\": {\"col\": \"o\", \"shape\": \"id\"" s\" \"o\": {\"col\": \"o\", \"shape\": \"num\""
   nums PAIR-REPLACE
   s" SELECT (MAX(?o) AS ?m) WHERE { { ?s <urn:p:1> ?o } UNION { ?s <urn:p:2> ?o } }"
   {: um:str :}
   um nums VEC:BYTES al F-ONLY
   um nums VEC:BYTES al PAIR-SQL s"  HAVING count(*)>0" STR:COUNT-SUB 0 T=
   s" ASK { { ?s <urn:p:1> ?o } UNION { ?s <urn:p:2> ?o } } HAVING(MAX(?o) > 1)"
   {: ua:str :}
   ua nums VEC:BYTES al F-ONLY
   ua nums VEC:BYTES al PAIR-SQL s"  HAVING count(*)>0" STR:COUNT-SUB 0 T=
   s" one group of text MIN or MAX, of no index's collation, reads the scan"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: texts:^ :}
   SCAN-NUMBERS
   s\" [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\""
   s\" [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\""
   texts PAIR-REPLACE
   s" SELECT (MAX(?o) AS ?m) WHERE { ?s <urn:p:1> ?o }" texts VEC:BYTES al SCAN-ONLY
   s\" ASK { ?s <urn:p:1> ?o } HAVING(MAX(?o) > \"a\")" texts VEC:BYTES al SCAN-ONLY
   s" groups below groups that read the scan read F" T-LABEL
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { ?s <urn:p:1> ?o } GROUP BY ?s HAVING(COUNT(*) > 1 || EXISTS { SELECT ?y WHERE { ?y <urn:p:1> ?s } GROUP BY ?y })"
   SCAN-APART al PAIR-SQL {: below:str :}
   below s"  t.r_scan AS u" STR:COUNT-SUB 1 T=  below s"  t.r AS u" STR:COUNT-SUB 1 T= ;

\ src with the sources of urn:p:1 and urn:p:2 reading their predicate from
\ column p.
: COLUMN-PREDICATES ( str ^ALLOC:allocator -- str ) {: src:str al:^ :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   src s\" \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\"}}"
   s\" \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}" half PAIR-REPLACE
   half VEC:BYTES s\" \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:2\"}}"
   s\" \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}" out PAIR-REPLACE
   out VEC:BYTES ;

\ Sources of `rows` t.r, one per two digits p w of spec, of predicate
\ urn:p:<p> where c<w>.
: ROWS-LEAVES ( str ^ALLOC:allocator -- str ) {: spec:str al:^ :}
   al 0 [type] u8 VEC:NEW {: d:^ :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [" d VEC:APPEND
   spec STR:LEN 2 / 0 ?do
      i 0<> if s" , " d VEC:APPEND then
      s\" {\"rows\": {\"from\": \"t.r\", \"where\": \"c" d VEC:APPEND
      spec STR:DATA i 2 * 1+ + 1 >str d VEC:APPEND
      s\" \"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:" d VEC:APPEND
      spec STR:DATA i 2 * + 1 >str d VEC:APPEND
      s\" \"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}" d VEC:APPEND
   loop  s" ]}" d VEC:APPEND  d VEC:BYTES ;

\ A branch or source binding a DISTINCT variable to a constant probes for
\ one row, whether or not another reads its table.
: TEST-CONSTANT-PROBE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" distinct constants of one FROM item written alike share one probe"
   T-LABEL
   s" SELECT DISTINCT ?p WHERE{?s?p?o}" src al PAIR-SQL {: all:str :}
   all s" EXISTS (SELECT FROM t.facts AS u WHERE" STR:COUNT-SUB 1 T=
   all s" ) AS x(v1) WHERE EXISTS" STR:COUNT-SUB 1 T=
   all s" AS x(ok, " STR:COUNT-SUB 0 T=
   \ p2 c1, p1 c2, p1 c1: the third has the first's WHERE, the second's keys.
   s" ALIKE takes no leaf an unpivoted probe took" T-LABEL
   s" SELECT DISTINCT ?p WHERE{?s?p?o}" s" 211211" al ROWS-LEAVES al PAIR-SQL
   {: alike:str :}
   alike s" EXISTS (" STR:COUNT-SUB 2 T=
   alike s" EXISTS (SELECT FROM t.r AS u WHERE u.c2)" STR:COUNT-SUB 1 T=
   \ p1 c1, p2 c2, p1 c2: the third has the first's keys, the second's WHERE.
   s" UNPIVOTED takes no leaf ALIKE took" T-LABEL
   s" SELECT DISTINCT ?p WHERE{?s?p?o}" s" 112212" al ROWS-LEAVES al PAIR-SQL
   {: unpivoted:str :}
   unpivoted s" EXISTS (" STR:COUNT-SUB 2 T=
   unpivoted s" AS x(v1)" STR:COUNT-SUB 0 T=
   s" a constant branch sharing a table with a grouped one probes" T-LABEL
   s" SELECT DISTINCT ?p WHERE{{?s?p?o VALUES ?p{<urn:p:1>}}UNION{?p<urn:seed>?o}}"
   src al PAIR-SQL {: mixed:str :}
   mixed s" EXISTS (" STR:COUNT-SUB 1 T=
   mixed s"  GROUP BY t3.s)" STR:COUNT-SUB 1 T=
   s" a constant source sharing a table with a column source probes" T-LABEL
   al 0 [type] u8 VEC:NEW 2 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   al COLUMN-PREDICATES {: one:str :}
   s" SELECT DISTINCT ?p WHERE{?s?p?o}" one al PAIR-SQL {: column:str :}
   column s" EXISTS (SELECT FROM t.facts AS u WHERE" STR:COUNT-SUB 1 T=
   column s"  GROUP BY u.p" STR:COUNT-SUB 1 T=
   al 0 [type] u8 VEC:NEW 3 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   al COLUMN-PREDICATES {: two:str :}
   s" a constant source beside column sources sharing a scan probes" T-LABEL
   s" SELECT DISTINCT ?p WHERE{?s?p?o}" two al PAIR-SQL {: columns:str :}
   columns s" EXISTS (" STR:COUNT-SUB 1 T=
   columns s"  GROUP BY u.p" STR:COUNT-SUB 1 T=
   s" constant branches of one table each probe it" T-LABEL
   s" SELECT DISTINCT ?p WHERE{{?s?p?o FILTER(?p=<urn:p:1>)}UNION{?s?p?o FILTER(?p=<urn:p:2>)}}"
   {: branches:str :}
   branches src al PAIR-SQL s" EXISTS (SELECT FROM t.facts AS" STR:COUNT-SUB 2 T= ;

\ src with the subject column of urn:p:1's and urn:p:3's sources s2.
: SPLIT-SUBJECTS ( str ^ALLOC:allocator -- str ) {: src:str al:^ :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   src s\" \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\""
   s\" \"s2\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:1\""
   half PAIR-REPLACE
   half VEC:BYTES s\" \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:3\""
   s\" \"s2\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p:3\""
   out PAIR-REPLACE out VEC:BYTES ;

\ Source 1's object the constant urn:c:1, the others' column o.
: HEAVY-ONE-CONSTANT ( ^VEC:vector<u8> n -- )
   dup 1 = if HEAVY-CONSTANT else HEAVY-COLUMN then ;

\ A constant subject's sources of one FROM item whose subject columns
\ differ, sharing no other condition, are one read whose WHERE ORs each
\ distinct subject test once, which PostgreSQL may probe an index for.
\ Where a source has no test of its own, the WHERE has no OR.
: TEST-UNSHARED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES
   al SPLIT-SUBJECTS {: src:str :}
   s" a constant subject of other columns fuses with each column's test in the read's WHERE"
   T-LABEL
   s" SELECT * WHERE { <urn:x> ?p ?o }" src al PAIR-SQL {: text:str :}
   text s"  UNION ALL " STR:COUNT-SUB 0 T=
   text s" FROM t.facts AS u" STR:COUNT-SUB 1 T=
   text s" VALUES" STR:COUNT-SUB 1 T=
   text s" ) OR (" STR:COUNT-SUB 1 T=
   s" a source with no test of its own leaves the read's WHERE no OR" T-LABEL
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-ONE-CONSTANT ;] HEAVY-SOURCES
   {: mixed:str :}
   s" SELECT * WHERE { ?s ?p ?o }" mixed al PAIR-SQL {: some:str :}
   some s" VALUES" STR:COUNT-SUB 1 T=
   some s" ) OR (" STR:COUNT-SUB 0 T= ;

: HEAVY-OWN-COLUMN ( ^VEC:vector<u8> n -- ) {: d:^ k:n :}
   s\" {\"col\": \"o" d VEC:APPEND  k FMT:INT$ d VEC:APPEND
   s\" \", \"shape\": \"id\", \"indexed\": true}" d VEC:APPEND ;

\ Four sources, the k-th of object column o<k>: urn:seed's on t.other, the
\ others on `rows` t.facts_rows where ok, so their union is no rows union.
: OWN-COLUMN-ROWS ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-OWN-COLUMN ;] HEAVY-SOURCES
   {: src:str :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   src s\" \"from\": \"t.facts\""
   s\" \"rows\": {\"from\": \"t.facts_rows\", \"where\": \"ok\"}" half PAIR-REPLACE
   half VEC:BYTES
   s\" \"rows\": {\"from\": \"t.facts_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\""
   s\" \"from\": \"t.other\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\""
   out PAIR-REPLACE out VEC:BYTES ;

\ A source on t.other, then three of `rows` F t.r: one under the first tests,
\ one of urn:a under the given tests and one of urn:b under c2.
: WHERES-STORE ( str str ^ALLOC:allocator -- str )
   {: first:str tests:str al:^ :}
   al 0 [type] u8 VEC:NEW {: d:^ :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.other\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:seed\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", " d VEC:APPEND
   first d VEC:APPEND
   s\" }, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", " d VEC:APPEND
   tests d VEC:APPEND
   s\" }, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.r\", \"where\": \"c2\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" d VEC:APPEND
   d VEC:BYTES ;

\ Sources of one `rows` F under other tests are one read of F, but share one
\ only where all or none of them write the constant subject's EXISTS.
: TEST-WHERES-FUSED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" \"where\": \"c1\", \"scope\": \"d1\"" s\" \"where\": \"c3\""
   al WHERES-STORE {: apart:str :}
   s" sources of one rows FROM under three wheres are one read" T-LABEL
   s" SELECT * WHERE { ?s ?p ?o }" apart al PAIR-SQL {: all:str :}
   all s" FROM t.r AS u" STR:COUNT-SUB 1 T=
   s" sources of one rows FROM under three wheres are one arm" T-LABEL
   s" SELECT * WHERE { ?z <urn:seed> ?s . ?s ?p ?o }" apart al PAIR-SQL
   s"  CROSS JOIN t.r AS u" STR:COUNT-SUB 1 T=
   s\" \"where\": \"c1\", \"scope\": \"d1\"" dup al WHERES-STORE {: pair:str :}
   s" an EXISTS two sources of three share is written once" T-LABEL
   s" SELECT ?p ?o WHERE { <urn:x> ?p ?o }" pair al PAIR-SQL {: one:str :}
   one s" EXISTS (SELECT FROM (SELECT * FROM t.r AS u WHERE u.c1 AND u.s = "
   STR:COUNT-SUB 1 T=
   one s" FROM t.r AS u" STR:COUNT-SUB 3 T=
   s" an EXISTS two arms of three share is written once" T-LABEL
   s" SELECT * WHERE { ?o <urn:seed> ?z OPTIONAL { <urn:x> ?p ?o } }"
   pair al PAIR-SQL {: arms:str :}
   arms s" EXISTS (SELECT FROM (SELECT * FROM t.r AS u WHERE u.c1 AND u.s = "
   STR:COUNT-SUB 1 T=
   arms s"  CROSS JOIN LATERAL (SELECT * FROM t.r AS u WHERE u.c1 AND u.s = t.id($2) OFFSET 0) AS u "
   STR:COUNT-SUB 1 T=
   arms s"  CROSS JOIN LATERAL (SELECT * FROM t.r AS u WHERE u.c2 AND u.s = t.id($2) OFFSET 0) AS u "
   STR:COUNT-SUB 1 T=
   s\" \"where\": \"c2\"" s\" \"where\": \"c1\", \"scope\": \"d1\""
   al WHERES-STORE {: late:str :}
   s" an EXISTS a source after one without it brings is written once" T-LABEL
   s" SELECT ?p ?o WHERE { <urn:x> ?p ?o }" late al PAIR-SQL {: own:str :}
   own s" EXISTS (SELECT FROM (SELECT * FROM t.r AS u WHERE u.c1 AND u.s = "
   STR:COUNT-SUB 1 T=
   own s" FROM t.r AS u" STR:COUNT-SUB 4 T=
   s" an EXISTS an arm after one without it brings is written once" T-LABEL
   s" SELECT * WHERE { ?o <urn:seed> ?z OPTIONAL { <urn:x> ?p ?o } }"
   late al PAIR-SQL {: brings:str :}
   brings s" EXISTS (SELECT FROM (SELECT * FROM t.r AS u WHERE u.c1 AND u.s = "
   STR:COUNT-SUB 1 T=
   brings s"  CROSS JOIN LATERAL (SELECT * FROM t.r AS u WHERE u.c1 AND u.s = t.id($2) OFFSET 0) AS u "
   STR:COUNT-SUB 1 T=
   brings s"  CROSS JOIN LATERAL (SELECT * FROM t.r AS u WHERE u.c2 AND u.s = t.id($2) OFFSET 0) AS u "
   STR:COUNT-SUB 1 T= ;

\ Sources of one rows FROM, each testing its own object column, are one read;
\ a variable they all read at one column and the query joins is outside VALUES.
: TEST-ROWS-FUSED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al OWN-COLUMN-ROWS {: src:str :}
   s" sources of one rows FROM testing other columns are one read" T-LABEL
   s" SELECT * WHERE { ?s ?p ?o }" src al PAIR-SQL {: alone:str :}
   alone s" t.facts_rows" STR:COUNT-SUB 1 T=
   alone s"  UNION ALL " STR:COUNT-SUB 1 T=
   alone s" VALUES" STR:COUNT-SUB 1 T=
   alone s" ) OR (" STR:COUNT-SUB 2 T=
   alone s" , u.s, " STR:COUNT-SUB 3 T=
   s" a variable every source reads at one column is outside VALUES" T-LABEL
   s" SELECT * WHERE { ?s ?p ?o OPTIONAL { ?s <urn:p:1> ?z } }" src al PAIR-SQL
   {: joined:str :}
   joined s" VALUES" STR:COUNT-SUB 1 T=
   joined s" , u.s, " STR:COUNT-SUB 0 T=
   joined s" SELECT u.s, t2." STR:COUNT-SUB 1 T=
   s" a variable the items before a MINUS bind is outside VALUES" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?z MINUS { ?s ?p ?o } }" src al PAIR-SQL
   {: minus:str :}
   minus s" VALUES" STR:COUNT-SUB 1 T=
   minus s" , u.s, " STR:COUNT-SUB 0 T=
   minus s" SELECT u.s, t2." STR:COUNT-SUB 1 T=
   s" a variable a sub-SELECT projects is outside VALUES" T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?z . { SELECT ?s WHERE { ?s ?p ?o } } }"
   src al PAIR-SQL {: sub:str :}
   sub s" VALUES" STR:COUNT-SUB 1 T=
   sub s" , u.s, " STR:COUNT-SUB 0 T=
   sub s" SELECT u.s, t2." STR:COUNT-SUB 1 T=
   s" a variable a pattern after a nested group binds is outside VALUES"
   T-LABEL
   s" SELECT * WHERE { { ?s ?p ?o FILTER(?o != <urn:x>) } ?s <urn:p:1> ?z }"
   src al PAIR-SQL {: nested:str :}
   nested s" VALUES" STR:COUNT-SUB 1 T=
   nested s" , u.s, " STR:COUNT-SUB 0 T=
   nested s" (SELECT t1.c1 AS v0, t1.c2 AS v3 FROM" STR:COUNT-SUB 1 T=
   s" a variable a pattern after a UNION binds is outside VALUES" T-LABEL
   s" SELECT * WHERE { { { ?s ?p ?o } } UNION { ?s <urn:seed> ?w } ?s <urn:p:1> ?z }"
   src al PAIR-SQL {: after:str :}
   after s" VALUES" STR:COUNT-SUB 1 T=
   after s" , u.s, " STR:COUNT-SUB 0 T=
   s" a MINUS binds nothing the run must meet alike" T-LABEL
   s" SELECT * WHERE { ?s ?p ?o MINUS { ?o <urn:seed> ?m } }" src al PAIR-SQL
   s" VALUES" STR:COUNT-SUB 1 T=
   s" a variable a pattern after a filtered group's UNION binds is outside VALUES"
   T-LABEL
   s" SELECT * WHERE { { { ?s ?p ?o } UNION { ?s <urn:seed> ?w } FILTER(?s != <urn:x>) } ?s <urn:p:1> ?z }"
   src al PAIR-SQL {: filtered:str :}
   filtered s" VALUES" STR:COUNT-SUB 1 T=
   filtered s" , u.s, " STR:COUNT-SUB 0 T=
   s" a variable the patterns before an OPTIONAL's UNION bind is outside VALUES"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:p:1> ?z OPTIONAL { { ?s ?p ?o } UNION { ?s <urn:seed> ?w } } }"
   src al PAIR-SQL {: optional:str :}
   optional s" VALUES" STR:COUNT-SUB 1 T=
   optional s" , u.s, " STR:COUNT-SUB 0 T=
   s" a variable a pattern after a GRAPH binds is outside VALUES" T-LABEL
   \ The sources in graph urn:g, and one of urn:q in the default graph.
   al 0 [type] u8 VEC:NEW {: g:^ :}  al 0 [type] u8 VEC:NEW {: gq:^ :}
   src s\" \"graph\": null" s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g\"}"
   g PAIR-REPLACE
   g VEC:BYTES s" ]}"
   s\" , {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}"
   gq PAIR-REPLACE
   s" SELECT * WHERE { GRAPH <urn:g> { ?s ?p ?o FILTER(?o != <urn:x>) } ?s <urn:q> ?z }"
   gq VEC:BYTES al PAIR-SQL {: graph:str :}
   graph s" VALUES" STR:COUNT-SUB 1 T=
   graph s" , u.s, " STR:COUNT-SUB 0 T= ;

\ IN-LATE-STORE with `rows` in place of `from` on its two sources of urn:e.
: ROWS-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   IN-LATE-STORE s\" \"from\": \"k.e1\","
   s\" \"rows\": {\"from\": \"k.e1_rows\", \"where\": \"ok\"},"
   half PAIR-REPLACE
   half VEC:BYTES s\" \"from\": \"k.e2\","
   s\" \"rows\": {\"from\": \"k.e2_rows\", \"where\": \"ok\"},"
   out PAIR-REPLACE out VEC:BYTES ;

\ The text after the first at in text, empty where text holds no at.
: TEXT-AFTER ( str str -- str )
   {: text:str at:str :}
   0 begin dup text STR:LEN < while
      dup text TEXT-FROM at STR:STARTS-WITH? if
         at STR:LEN + text TEXT-FROM exit
      then 1+
   repeat drop s" " ;

\ The text after the first at in text up to the next space, empty where
\ text holds no at.
: WORD-AFTER ( str str -- str )
   TEXT-AFTER {: rest:str :}
   0 begin
      dup rest STR:LEN < if rest STR:DATA over + c@ STR:SPACE <> else false then
   while 1+ repeat
   rest 0 rot STR:SLICE ;

\ A met union is joined by arms; with `rows` it reads each F alone with no
\ WHERE, its conditions, `rows`' column first, a column ok its alias tests.
: TEST-ROWS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" SELECT * WHERE { ?x <urn:t> ?s . ?s <urn:e> ?o }" {: q:str :}
   s" without `rows` a met union is joined by arms" T-LABEL
   q IN-LATE-STORE IN-LATE-KEYS al PAIR-KEYED-SQL
   s" MATERIALIZED" STR:COUNT-SUB 0 T<>
   s" a rows union reads each F with no WHERE and its alias tests ok"
   T-LABEL
   q al ROWS-STORE IN-LATE-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" MATERIALIZED" STR:COUNT-SUB 0 T=
   got s" k.e1_rows AS u" STR:COUNT-SUB 1 T=
   got s" k.e2_rows AS u" STR:COUNT-SUB 1 T=
   got s" k.e1_rows AS u" LAST-BRANCH s" " T$=
   got s" k.e2_rows AS u" LAST-BRANCH s" " T$=
   got s" (u.ok AND " STR:COUNT-SUB 2 T=
   al 0 [type] u8 VEC:NEW {: ok:^ :}
   got s" k.e2_rows AS u) AS " WORD-AFTER ok VEC:APPEND  s" .ok" ok VEC:APPEND
   got ok VEC:BYTES STR:COUNT-SUB 1 T= ;

\ A rows union under a kept EXISTS tests ok in the level's WHERE, which
\ PostgreSQL pushes into each arm.
: TEST-ROWS-KEPT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a rows union under a kept EXISTS tests ok in its level's WHERE" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?s FILTER (EXISTS { ?s <urn:e> ?o } || ?x = <urn:n:1>) }"
   al ROWS-STORE IN-LATE-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" FROM k.e2_rows AS u) AS t2) AS t2 WHERE t2.ok)" STR:COUNT-SUB 1 T=
   got s" OFFSET 0) AS t2" STR:COUNT-SUB 0 T= ;

\ A rows union under a kept EXISTS whose column meets a maybe binding tests ok
\ once, in the level's WHERE after the gates' union.
: TEST-ROWS-KEPT-GATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a gated rows union under a kept EXISTS tests ok after its gates" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?s FILTER (EXISTS { OPTIONAL { ?s <urn:t> ?m } ?m <urn:e> ?o } || ?x = <urn:n:1>) }"
   al ROWS-STORE IN-LATE-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" WHERE t4.ok AND t2.o " STR:COUNT-SUB 0 T=
   got s" (t2.o IS NULL OR t2.o = t4.v2)) AS t4 WHERE t4.ok)" STR:COUNT-SUB 1 T=
   got s" t4.ok" STR:COUNT-SUB 1 T= ;

\ A gated union of one fused arm under a kept EXISTS: the gates' union, of two
\ branches, ends bare.
: TEST-FUSED-KEPT-GATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a gated union of one arm under a kept EXISTS ends bare" T-LABEL
   al 0 [type] u8 VEC:NEW {: store:^ :}
   ONE-FROM-ROWS-STORE s\" \"rows\": {\"from\": \"t.r\", \"where\": \"c1\"},"
   s\" \"from\": \"t.r\"," store PAIR-REPLACE
   s" SELECT * WHERE { ?x <urn:a> ?s FILTER (EXISTS { OPTIONAL { ?s <urn:a> ?m } ?m ?p ?o } || ?x = <urn:n:1>) }"
   store VEC:BYTES al PAIR-SQL {: got:str :}
   got s"  UNION ALL " STR:COUNT-SUB 1 T=
   got s" (t2.o IS NULL OR t2.o = t5.v2)) AS t5)" STR:COUNT-SUB 1 T= ;

\ A union joined as one table, met by the solutions so far, is in the seeds of
\ a walk that folds before an item sharing no variable with them.
: TEST-UNION-SEEDS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a rows union cuts the seeds of a walk" T-LABEL
   s" SELECT ?o ?u WHERE { ?x <urn:t> ?s . ?s <urn:e> ?v . ?s <urn:t>+ ?o . ?u <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> ?w }"
   al ROWS-STORE IN-LATE-KEYS al PAIR-KEYED-SQL
   s" t3r AS (SELECT t1.o AS v1 FROM k.t AS t1 CROSS JOIN (SELECT u.s AS v1, u.o AS v2, (u.ok AND u.s IS NOT NULL AND u.o IS NOT NULL) AS ok FROM k.e1_rows AS u UNION ALL "
   STR:COUNT-SUB 1 T= ;

\ rdf:type of node, fact and other, urn:label of node and fact, each by its rows
\ F, subjects unique; node, fact, other within id; other's subject two below it.
: ROW-JOIN-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"node\": {\"within\": \"id\"}, \"fact\": {\"within\": \"id\"}, \"other\": {\"within\": \"id\"}, \"mid\": {\"within\": \"other\"}, \"leaf\": {\"within\": \"mid\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"sources\": [{\"rows\": {\"from\": \"k.node_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"node\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"name\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"fact\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#Statement\"}}}, {\"rows\": {\"from\": \"k.node_rows\", \"where\": \"labelled\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"node\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"name\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.fact_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"fact\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"flabel\", \"shape\": \"name\", \"indexed\": true}}, {\"rows\": {\"from\": \"k.other_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"leaf\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:Other\"}}}]}" ;

\ The statement of the query on ROW-JOIN-STORE with each `from` replaced
\ by `to`.
: ROW-JOIN-SQL ( str str str ^ALLOC:allocator -- str )
   {: q:str from:str to:str al:^ :}
   al 0 [type] u8 VEC:NEW {: store:^ :}
   ROW-JOIN-STORE from to store PAIR-REPLACE
   q store VEC:BYTES al PAIR-SQL ;

\ Two rows unions on one subject fold to a branch per F; a loose subject, an F
\ twice or a subject shape within another of another F keeps them apart.
: TEST-ROW-JOIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" SELECT * WHERE { ?s <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> ?k . ?s <urn:label> ?l }"
   {: q:str :}
   s" two rows unions on one subject are one union, a branch per F" T-LABEL
   q s" ]}" s" ]}" al ROW-JOIN-SQL {: got:str :}
   got s"  UNION ALL " STR:COUNT-SUB 1 T=
   got s" k.node_rows AS u" STR:COUNT-SUB 1 T=
   got s" k.fact_rows AS u" STR:COUNT-SUB 1 T=
   got s" u.kind AS v1_0, NULL::jsonb AS v1_1, u.label AS v2, (u.ok AND u.labelled AND "
   STR:COUNT-SUB 1 T=
   got s" u.flabel, (u.ok AND " STR:COUNT-SUB 1 T=
   got s" ) AS t1 WHERE t1.ok)" STR:COUNT-SUB 1 T=
   s" a rows source no other union holds has no branch in the fold" T-LABEL
   got s" k.other_rows AS u" STR:COUNT-SUB 0 T=
   s" a subject slot that is not unique keeps two unions" T-LABEL
   q s\" \"node\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\""
   s\" \"node\"}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\""
   al ROW-JOIN-SQL {: loose:str :}
   loose s"  UNION ALL " STR:COUNT-SUB 2 T=
   loose s" k.node_rows AS u" STR:COUNT-SUB 2 T=
   s" two sources of one F in a union keep two unions" T-LABEL
   q s" ]}"
   s\" , {\"rows\": {\"from\": \"k.node_rows\", \"where\": \"aliased\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"node\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"alias\", \"shape\": \"name\", \"indexed\": true}}]}"
   al ROW-JOIN-SQL {: twice:str :}
   twice s"  UNION ALL " STR:COUNT-SUB 3 T=
   twice s" k.node_rows AS u" STR:COUNT-SUB 3 T=
   s" a label subject within a type's of another F keeps two unions" T-LABEL
   q s\" \"fact\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\""
   s\" \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\""
   al ROW-JOIN-SQL {: label:str :}
   label s" k.node_rows AS u" STR:COUNT-SUB 2 T=
   label s" k.fact_rows AS u" STR:COUNT-SUB 2 T=
   s" a type subject within a label's of another F keeps two unions" T-LABEL
   q s\" \"fact\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\""
   s\" \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\""
   al ROW-JOIN-SQL {: kind:str :}
   kind s" k.node_rows AS u" STR:COUNT-SUB 2 T=
   kind s" k.fact_rows AS u" STR:COUNT-SUB 2 T=
   s" a type subject two shapes below a label's of another F keeps two unions"
   T-LABEL
   q s\" \"fact\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\""
   s\" \"other\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\""
   al ROW-JOIN-SQL {: deep:str :}
   deep s" k.node_rows AS u" STR:COUNT-SUB 2 T= ;

\ A group binding ?m by a fact table and by an id table keeps fact, the
\ narrower, in either order: no node row can then join it.
: TEST-NARROW-GROUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   s" a group's column takes the fact shape when fact binds first" T-LABEL
   s" SELECT ?m ?l WHERE { { SELECT ?m WHERE { ?m <urn:zen:choice> ?c . ?f <urn:zen:evidence> ?m } } OPTIONAL { ?m <http://www.w3.org/2000/01/rdf-schema#label> ?l } }"
   file VEC:BYTES al PAIR-SQL s" knowledge.sparql_node" STR:COUNT-SUB 0 T=
   s" a group's column takes the fact shape when id binds first" T-LABEL
   s" SELECT ?m ?l WHERE { { SELECT ?m WHERE { ?f <urn:zen:evidence> ?m . ?m <urn:zen:choice> ?c } } OPTIONAL { ?m <http://www.w3.org/2000/01/rdf-schema#label> ?l } }"
   file VEC:BYTES al PAIR-SQL s" knowledge.sparql_node" STR:COUNT-SUB 0 T= ;

\ A nested group that is its parent's only pattern adds its items and
\ FILTERs to the parent's, unless the parent is an OPTIONAL's group.
: TEST-MERGED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" lone nested groups join their parent, FILTERs and all" T-LABEL
   s" SELECT * WHERE { { { { ?s <urn:p:1> ?o FILTER(?o != <urn:a>) } FILTER(?o != <urn:b>) } FILTER(?o != <urn:c>) } }"
   src al PAIR-SQL {: a:str :}
   a s"  AS v0" STR:COUNT-SUB 1 T=  a s"  <> t.id($" STR:COUNT-SUB 3 T=
   s" a lone nested group in an OPTIONAL's group is a derived table" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?x OPTIONAL { { { { ?s <urn:p:1> ?o FILTER(?o != <urn:a>) } FILTER(?o != <urn:b>) } FILTER(?o != <urn:c>) } } }"
   src al PAIR-SQL {: b:str :}
   b s" LEFT JOIN (SELECT " STR:COUNT-SUB 1 T=  b s"  AS v0" STR:COUNT-SUB 2 T=
   b s"  <> t.id($" STR:COUNT-SUB 3 T= ;

\ Sources of k.n by a unique subject: urn:t, urn:a and urn:b; urn:c of
\ k.m by a subject that is not unique; urn:d of k.d1 and of k.d2.
: LATE-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:t\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"a\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"b\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.m\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"o\": {\"col\": \"c\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.d1\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\"}}, \"o\": {\"col\": \"d\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.d2\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\"}}, \"o\": {\"col\": \"d\", \"shape\": \"name\", \"indexed\": true}}]}" ;

\ LATE-STORE with urn:a's source of k.a, so no row of k.n holds urn:a.
: SLICE-STORE ( ^ALLOC:allocator -- str )
   {: al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   LATE-STORE
   s\" \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\""
   s\" \"k.a\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\""
   out PAIR-REPLACE out VEC:BYTES ;

\ The query's statement on SLICE-STORE after its LIMIT.
: AFTER-LIMIT ( str ^ALLOC:allocator -- str )
   {: q:str al:^ :}
   q al SLICE-STORE al PAIR-SQL s" ::bigint)" TEXT-AFTER ;

\ How many OPTIONALs join after the query's LIMIT.
: LATE-JOINS ( str ^ALLOC:allocator -- n )
   AFTER-LIMIT s"  LEFT JOIN " STR:COUNT-SUB ;

\ Which OPTIONALs join after the slice: the first four cases do; each
\ later one breaks one condition.
: TEST-AFTER-SLICE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a one-row OPTIONAL joins after the slice" T-LABEL
   s" SELECT ?s ?a WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } } ORDER BY ?k LIMIT 5"
   al LATE-JOINS 1 T=
   s" its FILTER reads a variable carried past the slice" T-LABEL
   s" SELECT ?s ?a WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a FILTER(?a != ?k) } } LIMIT 5"
   al AFTER-LIMIT {: f:str :}
   f s"  LEFT JOIN " STR:COUNT-SUB 1 T=  f s"  <> " STR:COUNT-SUB 1 T=
   s" the slice carries what it reads, the projection does not" T-LABEL
   s" SELECT ?a (UUID() AS ?u) WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a FILTER(?a != ?k) } } LIMIT 5"
   al AFTER-LIMIT {: g:str :}
   g s" .v0 = " STR:COUNT-SUB 1 T=  g s" NULL::jsonb" STR:COUNT-SUB 0 T=
   s" the group without it inlines its one source" T-LABEL
   s" SELECT ?s ?a ?d WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } ?s <urn:d> ?d } LIMIT 5"
   al SLICE-STORE al PAIR-SQL s" NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   s" DISTINCT keeps it before the slice" T-LABEL
   s" SELECT DISTINCT ?s ?a WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } } LIMIT 5"
   al LATE-JOINS 0 T=
   s" GROUP BY keeps it before the slice" T-LABEL
   s" SELECT ?k WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } } GROUP BY ?k LIMIT 5"
   al LATE-JOINS 0 T=
   s" an OPTIONAL in a subquery stays in it" T-LABEL
   s" SELECT ?s ?a WHERE { { SELECT ?s ?a WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } } } } LIMIT 5"
   al LATE-JOINS 0 T=
   s" a union source keeps it before the slice" T-LABEL
   s" SELECT ?s ?d WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:d> ?d } } LIMIT 5"
   al LATE-JOINS 0 T=
   s" a maybe-bound subject keeps it before the slice" T-LABEL
   s" SELECT ?s ?a WHERE { ?x <urn:t> ?k OPTIONAL { ?x <urn:c> ?s } OPTIONAL { ?s <urn:a> ?a } } LIMIT 5"
   al LATE-JOINS 0 T=
   s" an ORDER BY reading its variable keeps it before the slice" T-LABEL
   s" SELECT ?s ?a WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } } ORDER BY ?a LIMIT 5"
   al LATE-JOINS 0 T=
   s" a later FILTER reading its variable keeps it before the slice" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a } FILTER(!BOUND(?a)) } LIMIT 5"
   al LATE-JOINS 0 T=
   s" its FILTER reading what a later triple binds keeps it before the slice"
   T-LABEL
   s" SELECT ?s ?a WHERE { ?s <urn:t> ?k OPTIONAL { ?s <urn:a> ?a FILTER(?a != ?b) } ?s <urn:b> ?b } LIMIT 5"
   al LATE-JOINS 0 T= ;

: TEST-SLICED-SUBQUERY ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a sliced subquery is read through a CTE" T-LABEL
   s" SELECT ?s ?a WHERE { ?s <urn:t> ?k { SELECT ?s ?a WHERE { ?s <urn:a> ?a } LIMIT 2 } }"
   LATE-STORE al PAIR-SQL s" WITH t3 AS MATERIALIZED (SELECT " STR:COUNT-SUB 1 T= ;

\ The statement after its WITH: from its first `) SELECT $`, else sql.
: AFTER-WITH ( str -- str )
   {: sql:str :}
   0 begin dup sql STR:LEN < while
      dup sql TEXT-FROM s" ) SELECT $" STR:STARTS-WITH?
      if sql TEXT-FROM exit then 1+
   repeat drop sql ;

\ sql reads the union as one table, the one materialized SELECT of its
\ WITH, which holds every branch; a VALUES may be another CTE.
: ONE-CTE ( str -- )
   {: sql:str :}
   sql s" AS MATERIALIZED (SELECT " STR:COUNT-SUB 1 T=
   sql s"  UNION ALL " STR:COUNT-SUB 0 <> TTRUE
   sql AFTER-WITH s"  UNION ALL " STR:COUNT-SUB 0 T= ;

\ sql reads the union as one derived table, no materialized SELECT; a
\ VALUES may be a CTE.
: ONE-TABLE ( str -- )
   {: sql:str :}
   sql s" AS MATERIALIZED (SELECT " STR:COUNT-SUB 0 T=
   sql s"  UNION ALL " STR:COUNT-SUB 0 <> TTRUE ;

\ Which unions of groups read as one table, joined or read whole, are a
\ materialized CTE and which stay a derived table; each label says why.
: TEST-UNION-ONCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union of groups with FILTER NOT EXISTS is one CTE" T-LABEL
   s" SELECT ?p ?o WHERE { ?p <urn:t> ?k . { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } }"
   LATE-STORE al PAIR-SQL ONE-CTE
   s" one whose column a BIND gives stays a derived table" T-LABEL
   s" SELECT ?p ?o WHERE { BIND(<urn:x> AS ?p) { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } }"
   LATE-STORE al PAIR-SQL ONE-TABLE
   s" one whose column a VALUES gives stays a derived table" T-LABEL
   s" SELECT ?p ?o WHERE { VALUES ?p { <urn:x> } ?p <urn:t> ?k . { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } }"
   LATE-STORE al PAIR-SQL ONE-TABLE
   s" one whose column a FILTER sets equal to a constant stays a derived table" T-LABEL
   s" SELECT ?p ?o WHERE { ?p <urn:t> ?k . { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } FILTER(?o = <urn:y>) }"
   LATE-STORE al PAIR-SQL ONE-TABLE
   s" so does one a FILTER sameTerm sets to an IRI, as that = writes" T-LABEL
   s" SELECT ?p ?o WHERE { ?p <urn:t> ?k . { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } FILTER(sameTerm(?o, <urn:y>)) }"
   LATE-STORE al PAIR-SQL ONE-TABLE
   s" one reading the row an EXISTS substitutes stays a derived table" T-LABEL
   s" SELECT ?p WHERE { ?p <urn:t> ?k FILTER EXISTS { { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } } }"
   LATE-STORE al PAIR-SQL ONE-TABLE
   s" one an OPTIONAL's group binds maybe is gated, its copy the one CTE" T-LABEL
   s" SELECT ?p ?o WHERE { ?p <urn:t> <urn:k> OPTIONAL { { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?q <urn:b> ?o FILTER NOT EXISTS { ?q <urn:c> ?z } } } }"
   LATE-STORE al PAIR-SQL {: gated:str :}
   gated s" AS MATERIALIZED (SELECT * FROM " STR:COUNT-SUB 1 T=
   gated s" LEFT JOIN LATERAL (" STR:COUNT-SUB 1 T=
   gated s" WHERE t4.id = t6.v0 UNION ALL " STR:COUNT-SUB 1 T=
   gated s" AS t6 WHERE t6.v0 IS NULL) SELECT * FROM t7) AS t6 WHERE t6.v0 IS NULL AND " STR:COUNT-SUB 1 T=
   s" one whose column a VALUES of two rows gives is one CTE" T-LABEL
   s" SELECT ?p ?o WHERE { VALUES (?p ?k) { (<urn:x> <urn:y>) (<urn:z> <urn:w>) } { ?p <urn:a> ?o FILTER NOT EXISTS { ?o <urn:c> ?z } } UNION { ?p <urn:b> ?o FILTER NOT EXISTS { ?p <urn:c> ?z } } }"
   LATE-STORE al PAIR-SQL ONE-CTE
   s" one in a walk's steps stays a derived table" T-LABEL
   s" SELECT ?s ?o WHERE { ?s ((<urn:c>/<urn:c>)|<urn:c>)+ ?o }"
   LATE-STORE al PAIR-SQL ONE-TABLE ;

\ A union of groups joins by arms, an arm per FROM item, only where the
\ bindings so far bind its shared variable always and its FILTERs read its own;
\ it never folds between triples that share a row, so they read the row once.
\ In an EXISTS body, a correlated EXISTS its group tests screens their union,
\ the last arms' alone where it reads a variable earlier arms bind.
: TEST-UNION-ARMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union of groups over the bindings so far is joined by arms" T-LABEL
   s" SELECT ?q ?o WHERE { ?p <urn:t> <urn:k> . { ?p ?q ?o } UNION { ?o ?q ?p } }"
   LATE-STORE al PAIR-SQL {: arms:str :}
   arms s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   arms s" .*, " STR:COUNT-SUB 5 T=
   arms s" CROSS JOIN k.d1 AS u" STR:COUNT-SUB 1 T=
   arms s" CROSS JOIN k.d2 AS u" STR:COUNT-SUB 1 T=
   s" screen the arms' union in a kept EXISTS that nests a test" T-LABEL
   s" SELECT ?s WHERE { FILTER (EXISTS { ?p <urn:t> <urn:k> . { ?p ?q ?o } UNION { ?o ?q ?p } FILTER (EXISTS { ?p <urn:t> ?w } || ?p = <urn:n:2>) } || false) }"
   LATE-STORE al PAIR-SQL
   s" (WITH t0 AS (SELECT 1) SELECT t5.* FROM t4 AS t5 CROSS JOIN " STR:COUNT-SUB 1 T=
   s" a test of the first arms' maybe variable screens the second arms' union alone" T-LABEL
   s" SELECT ?s WHERE { FILTER (EXISTS { ?p <urn:t> <urn:k> . { ?p ?q ?o } UNION { ?o ?q2 ?p } { ?p ?r ?o3 } UNION { ?o3 ?r ?p } FILTER (EXISTS { ?q <urn:t> ?w } || ?q = <urn:n:2>) } || false) }"
   LATE-STORE al PAIR-SQL {: second:str :}
   second s" (WITH t0 AS (SELECT 1) SELECT t13.* FROM t12 AS t13 CROSS JOIN " STR:COUNT-SUB 1 T=
   second s" WITH t0 AS (SELECT 1)" STR:COUNT-SUB 1 T=
   s" no screen on the arms' union with no nested test" T-LABEL
   s" SELECT ?s WHERE { FILTER (EXISTS { ?p <urn:t> <urn:k> . { ?p ?q ?o } UNION { ?o ?q ?p } } || false) }"
   LATE-STORE al PAIR-SQL s" WITH t0 AS (SELECT 1)" STR:COUNT-SUB 0 T=
   s" a FILTER of its group's own variables keeps the arms" T-LABEL
   s" SELECT ?q ?o WHERE { ?p <urn:t> <urn:k> . ?p <urn:a> ?k { ?p ?q ?o } UNION { ?o ?q ?p FILTER(?o != ?q) } }"
   LATE-STORE al PAIR-SQL s" AS MATERIALIZED" STR:COUNT-SUB 1 T=
   s" a FILTER of a variable its group leaves unbound keeps one table" T-LABEL
   s" SELECT ?q ?o WHERE { ?p <urn:t> <urn:k> . ?p <urn:a> ?k { ?p ?q ?o } UNION { ?o ?q ?p FILTER(?o != ?k) } }"
   LATE-STORE al PAIR-SQL ONE-CTE
   s" a BIND in each group keeps the arms" T-LABEL
   s" SELECT ?q ?b WHERE { ?p <urn:t> <urn:k> . { ?p ?q ?o BIND(1 AS ?b) } UNION { ?o ?q ?p BIND(STR(?o) AS ?b) } }"
   LATE-STORE al PAIR-SQL {: u:str :}
   u s" FROM t13 AS t14 CROSS JOIN " STR:COUNT-SUB 1 T=
   u s" FROM t13 AS t15 CROSS JOIN k.m " STR:COUNT-SUB 1 T=
   s" a shared variable bound always keeps the arms" T-LABEL
   s" SELECT ?q ?o WHERE { ?x <urn:t> <urn:k> . ?x <urn:c> ?p { ?p ?q ?o } UNION { ?o ?q ?p } }"
   LATE-STORE al PAIR-SQL s" AS MATERIALIZED" STR:COUNT-SUB 1 T=
   s" a shared variable bound maybe keeps one table" T-LABEL
   s" SELECT ?q ?o WHERE { ?x <urn:t> <urn:k> OPTIONAL { ?x <urn:c> ?p } { ?p ?q ?o } UNION { ?o ?q ?p } }"
   LATE-STORE al PAIR-SQL ONE-CTE
   s" a row a triple after the union keys is read once, keyed" T-LABEL
   s" SELECT * WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#subject> <urn:s1> . { ?f <urn:e> ?o } UNION { ?o <urn:e> ?f } . ?f <urn:a> ?v }"
   IN-LATE-STORE IN-LATE-KEYS al PAIR-KEYED-SQL {: row:str :}
   row s" (SELECT u.id AS c1, u.s AS c2, u.p AS c3, u.v AS c4 FROM k.fact_rows AS u WHERE u.ok) AS" STR:COUNT-SUB 1 T=
   row s" WHERE u.ok AND u.scope)" STR:COUNT-SUB 0 T=
   row s" .c3 = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   s" a union of groups joined as one table writes its groups' tables" T-LABEL
   s" SELECT * WHERE { { ?s <urn:d> ?o } UNION { ?s <urn:d> ?o } }"
   LATE-STORE al PAIR-SQL s" FROM  AS" STR:COUNT-SUB 0 T=
   s" grouped per source, it writes no table the groups do not read" T-LABEL
   \ A table written first numbers its terms first: <urn:x> would be $1.
   s" SELECT ?s (COUNT(*) AS ?n) WHERE { { ?s ?p <urn:x> } UNION { ?s <urn:zz> ?o } } GROUP BY ?s"
   LATE-STORE al PAIR-SQL {: leaf:str :}
   leaf s" FROM k.n AS u" STR:COUNT-SUB 1 T=
   leaf s" k.name($1)" STR:COUNT-SUB 0 T=
   s" a repeated conjunct stays where its FILTER applies" T-LABEL
   al 0 [type] u8 VEC:NEW {: rep:^ :}  al 0 [type] u8 VEC:NEW {: lone:^ :}
   s" SELECT ?q ?o WHERE { ?x <urn:t> <urn:k> . ?x <urn:c> ?p { ?p ?q ?o }"
   {: head:str :}  head rep VEC:APPEND  head lone VEC:APPEND
   s"  UNION { ?o ?q ?p } FILTER(?q != <urn:z> && ?p != <urn:y>)"
   rep VEC:APPEND
   s"  UNION { ?o ?q ?p } FILTER(?q != <urn:z>)" lone VEC:APPEND
   s"  FILTER(?p != <urn:y>) }" {: tail:str :}
   tail rep VEC:APPEND  tail lone VEC:APPEND
   rep VEC:BYTES LATE-STORE al PAIR-SQL
   lone VEC:BYTES LATE-STORE al PAIR-SQL T$=
   s" a conjunct of another chain is kept" T-LABEL
   s" SELECT ?q ?o WHERE { ?x <urn:t> <urn:k> . ?x <urn:c> ?p { ?p ?q ?o } UNION { ?o ?q ?p } FILTER(?q != <urn:z> && ?p != <urn:y>) FILTER(?p != <urn:y> && ?x != <urn:w>) }"
   LATE-STORE al PAIR-SQL
   s" t2.id = t3.id AND coalesce(t3.c <> k.id($2),true)" STR:COUNT-SUB 1 T= ;

\ A union under a NOT EXISTS meets the variable its group binds at an indexed
\ column in each branch, as a LATERAL; after a BIND of it, it joins plainly.
: TEST-UNION-LATERAL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union of groups after a binding meets it in each branch" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:t> ?k FILTER NOT EXISTS { ?s <urn:c> ?g . { ?g <urn:c> ?x . ?x <urn:a> ?y } UNION { ?g <urn:c> ?x . ?x <urn:b> ?y FILTER(?y != <urn:z>) } FILTER(?y != ?k) } }"
   LATE-STORE al PAIR-SQL {: u:str :}
   u s" .id = t6.c AND " STR:COUNT-SUB 2 T=
   u s" AS t7 WHERE t6.id = t1.id AND (t7.v4 <> t1.kind)" STR:COUNT-SUB 1 T=
   s" a branch's FILTER EXISTS of a variable of its own leaves the union joined by arms"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m1 . { ?m1 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:b> ?z1 } } UNION { ?o1 <urn:b> ?m1 } } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: own:str :}
   own s" .v2 = t4.v2" STR:COUNT-SUB 2 T=
   s" a variable such an EXISTS and the trailing VALUES name is its own" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m1 . { ?m1 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:b> ?z1 } } UNION { ?o1 <urn:b> ?m1 } } || ?o0 = <urn:n:1>) } VALUES ?z1 { <urn:n:1> }"
   REVIEW-STORE al PAIR-SQL s" .v2 = t4.v2" STR:COUNT-SUB 2 T=
   s" an EXISTS in the projection joins its union by arms as in the WHERE"
   T-LABEL
   s" SELECT ?s (EXISTS { ?s <urn:a> ?m1 . { ?m1 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:b> ?z1 } } UNION { ?o1 <urn:b> ?m1 } } AS ?b) WHERE { ?s <urn:a> ?o0 }"
   REVIEW-STORE al PAIR-SQL s" WHERE t5.v3 = t4.v3) AS t6" STR:COUNT-SUB 1 T=
   s" a branch's FILTER EXISTS never reads a variable named outside the branch"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m1 . ?m1 <urn:c> ?z1 . { ?m1 <urn:a> ?o1 FILTER EXISTS { ?o1 <urn:b> ?z1 } } UNION { ?o1 <urn:b> ?m1 } } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: named:str :}
   named s" u.s = t2.v4 AND u.o IS NOT NULL" STR:COUNT-SUB 1 T=
   named s" t7.v3" STR:COUNT-SUB 0 T=
   s" a triple after a held union's binder is looked up by it" T-LABEL
   named s" (SELECT u.s AS v2, u.o AS v3 FROM f.q AS u WHERE u.s = "
   STR:COUNT-SUB 1 T=
   named s" CROSS JOIN (" STR:COUNT-SUB 0 T=
   s" a union of groups after a bound term meets it in the group's WHERE" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:t> ?k FILTER NOT EXISTS { ?s <urn:c> ?w . BIND(<urn:g> AS ?g) { ?g <urn:c> ?x . ?x <urn:a> ?y } UNION { ?g <urn:c> ?x . ?x <urn:b> ?y FILTER(?y != <urn:z>) } FILTER(?y != ?k) } }"
   LATE-STORE al PAIR-SQL {: c:str :}
   c s" LATERAL" STR:COUNT-SUB 0 T=
   c s" t7.v3 = k.id(($2))" STR:COUNT-SUB 1 T= ;

\ A union's meet goes inside only where it probes an index in each branch:
\ not past a window's fence, and at a level PostgreSQL joins only where a
\ branch joins two or more FROM items, as one joined to its key's lookup does.
: TEST-UNION-PROBES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union whose branch binds its variable past the window joins plainly"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:t> ?k FILTER NOT EXISTS { ?s <urn:c> ?g . { ?x <urn:c> ?a1 . ?a1 <urn:c> ?a2 . ?a2 <urn:c> ?a3 . ?a3 <urn:c> ?a4 . ?a4 <urn:c> ?a5 . ?a5 <urn:c> ?a6 . ?a6 <urn:c> ?a7 . ?a7 <urn:c> ?a8 . ?a8 <urn:c> ?g } UNION { ?g <urn:c> ?x } } }"
   LATE-STORE al PAIR-SQL s" t14.c = t15.v2" STR:COUNT-SUB 1 T=
   s" a union of one-table branches at a joined level joins plainly" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER EXISTS { ?o0 <urn:a> ?w1 . { ?w1 <urn:a> ?o1 } UNION { ?o1 <urn:b> ?w1 } } }"
   REVIEW-STORE al PAIR-SQL s" LATERAL" STR:COUNT-SUB 0 T=
   s" a union of branches joined to a lookup meets its variable inside" T-LABEL
   s" SELECT ?s WHERE { GRAPH <urn:g0> { ?s <urn:t> ?k } FILTER NOT EXISTS { GRAPH <urn:g0> { ?s <urn:c> ?w } { GRAPH <urn:g0> { ?w <urn:a> ?x } } UNION { { GRAPH <urn:g0> { ?w <urn:a> ?f } } UNION { GRAPH <urn:g0> { ?w <urn:b> ?f } } { GRAPH <urn:g1> { ?f <urn:p> ?y } } UNION { GRAPH <urn:g1> { ?f <urn:q> ?y } } FILTER(?y != ?k) } } }"
   SCAN-LOOKUP al PAIR-SQL s" .c1 = t7.v4 AND " STR:COUNT-SUB 2 T= ;

\ In a kept EXISTS a group or sub-SELECT is looked up per row by the variable
\ a triple before it binds, an OPTIONAL too with no CTE arms.
: TEST-KEPT-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a group in a kept EXISTS is looked up after the triple binding ?m" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { { ?m <urn:a> ?x } UNION { ?x <urn:b> ?m } FILTER (?x != <urn:n:2>) } } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: group:str :}
   group s"  AS t5 CROSS JOIN LATERAL (SELECT t8.v3 AS v3 FROM (SELECT t6.v3 AS v3 FROM (SELECT u.s AS v2, u.o AS v3 FROM f.a AS u WHERE u.s = t5.v2 AND"
   STR:COUNT-SUB 1 T=
   group s" WHERE coalesce(t8.v3 <> f.id($3),true)) AS t9)" STR:COUNT-SUB 1 T=
   s" a looked-up group starts from the triple reading ?m" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { { ?k <urn:a> ?x . ?x <urn:b> ?m } UNION { ?m <urn:c> ?x } FILTER (?x != <urn:n:2>) } } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL
   s" SELECT t8.v4 AS v4, t9.v3 AS v3 FROM (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS v4, u.o AS v2 FROM f.b AS u WHERE u.o = t7.v2 AND"
   STR:COUNT-SUB 1 T=
   s" a sub-SELECT in a kept EXISTS is looked up by ?m" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { SELECT ?m ?x WHERE { ?m <urn:a> ?x . ?x <urn:b> ?y } } } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: sub:str :}
   sub s"  AS t5 CROSS JOIN LATERAL (SELECT * FROM (SELECT t3.v3 AS v2, "
   STR:COUNT-SUB 1 T=
   sub s" ) AS t7 WHERE t5.v2 = t7.v2 OFFSET 0) AS t6)" STR:COUNT-SUB 1 T=
   s" an OPTIONAL in a kept EXISTS is looked up by ?m with no CTE arms" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m OPTIONAL { { ?m <urn:a> ?k } UNION { ?k <urn:b> ?m } ?k <urn:b> ?z } FILTER (!bound(?z)) } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: opt:str :}
   opt s" ) AS t6 LEFT JOIN LATERAL (SELECT t7.* FROM (" STR:COUNT-SUB 1 T=
   opt s" FROM f.a AS u WHERE u.s = t6.v2 AND" STR:COUNT-SUB 1 T=
   opt s" ) AS t11) AS t7 OFFSET 0) AS t7 ON true" STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m OPTIONAL { { ?m <urn:a> ?k } UNION { ?k <urn:b> ?m } } FILTER (!bound(?k)) } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: union:str :}
   union s" ) AS t9) AS t6 OFFSET 0) AS t6 ON true" STR:COUNT-SUB 1 T=
   union s" MATERIALIZED" STR:COUNT-SUB 0 T=
   s" a looked-up OPTIONAL's arm reads first the table its pin keys" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m OPTIONAL { { ?k <urn:a> ?x . ?x <urn:b> ?m } UNION { ?m <urn:a> ?x } } FILTER (bound(?x)) } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: arm:str :}
   arm s" (SELECT t8.v4 AS v4, t9.v3 AS v3 FROM (WITH t0 AS (SELECT 1) SELECT * FROM (SELECT u.s AS v4, u.o AS v2 FROM f.b AS u WHERE u.o = t4.v2 AND"
   STR:COUNT-SUB 1 T=
   arm s" ) AS t11) AS t7 OFFSET 0) AS t7 ON true" STR:COUNT-SUB 1 T= ;

\ Under a MINUS or an EXISTS an OPTIONAL nesting one meets the rows before it
\ in no gate (` IS NULL AND (`): `=` reaches no MATERIALIZED nested left.
: TEST-NESTED-UNGATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL nesting one under a MINUS or an EXISTS is not gated" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o MINUS { ?s <urn:a> ?w OPTIONAL { ?w <urn:b> ?v } OPTIONAL { ?v <urn:a> ?z OPTIONAL { ?z <urn:b> ?y } } } }"
   REVIEW-STORE al PAIR-SQL {: minus:str :}
   minus s" LATERAL" STR:COUNT-SUB 0 T=
   minus s"  AS MATERIALIZED (" STR:COUNT-SUB 4 T=
   s" SELECT ?s WHERE { ?s <urn:a> ?o FILTER EXISTS { ?s <urn:a> ?w OPTIONAL { ?w <urn:b> ?v } OPTIONAL { ?v <urn:a> ?z OPTIONAL { ?z <urn:b> ?y } } } }"
   REVIEW-STORE al PAIR-SQL {: exists:str :}
   exists s"  IS NULL AND (" STR:COUNT-SUB 0 T=
   \ The first OPTIONAL's lookup by ?w, its one lateral, replaces two CTEs.
   exists s" LATERAL" STR:COUNT-SUB 1 T=
   exists s" ) AS t12 LEFT JOIN LATERAL (SELECT t14.* FROM (SELECT t15.v3 AS v3 FROM (SELECT u.s AS v2, u.o AS v3 FROM f.b AS u WHERE u.s = t12.v2 AND"
   STR:COUNT-SUB 1 T=
   exists s"  AS MATERIALIZED (" STR:COUNT-SUB 2 T= ;

\ In a kept EXISTS an OPTIONAL joins once where no index serves its lookup
\ column (f.e's oi) or the rows before it read no enclosing row.
: TEST-KEPT-JOIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: bare:^ :}
   REVIEW-STORE s\" {\"col\":\"oi\",\"shape\":\"id\",\"indexed\":true}"
   s\" {\"col\":\"oi\",\"shape\":\"id\"}" bare PAIR-REPLACE
   s" an OPTIONAL in a kept EXISTS no index looks up is joined once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m OPTIONAL { ?k <urn:e> ?m . ?k <urn:b> ?z } FILTER (!bound(?z)) } || ?o0 = <urn:n:1>) }"
   bare VEC:BYTES al PAIR-SQL {: unindexed:str :}
   unindexed s" LEFT JOIN LATERAL" STR:COUNT-SUB 0 T=
   unindexed s" ) AS t3) ON t4.v2 = t2.v2 WHERE (NOT (" STR:COUNT-SUB 1 T=
   s" an OPTIONAL in a group reading no enclosing row is joined once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o0 FILTER (EXISTS { ?o0 <urn:a> ?m . { ?k <urn:a> ?x OPTIONAL { ?k <urn:b> ?w } FILTER (bound(?w)) } } || ?o0 = <urn:n:1>) }"
   REVIEW-STORE al PAIR-SQL {: group:str :}
   group s" LATERAL" STR:COUNT-SUB 0 T=
   \ The group's EXISTS reads neither ?s (v0) nor ?o0 (v1), and tests ?w (v4)
   \ past the OPTIONAL.
   group s" WHERE ((EXISTS (" PARENS-AFTER {: inner:str :}
   inner s" .v0" STR:COUNT-SUB inner s" .v1" STR:COUNT-SUB + 0 T=
   inner s" .v4 IS NOT NULL)" STR:ENDS-WITH? TTRUE ;

\ In a kept EXISTS reading no enclosing row an OPTIONAL over two sources
\ joins branch by branch: PostgreSQL fills the CTE pair once.
: TEST-KEPT-PAIR ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: st:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   s" an OPTIONAL in a kept EXISTS reading no row joins branch by branch" T-LABEL
   s" SELECT * WHERE { ?s <urn:b> ?o . FILTER(EXISTS { ?v8 <urn:b> ?v9 OPTIONAL { ?v9 <urn:a> ?v10 } } = true) }"
   st VEC:BYTES al PAIR-SQL {: pair:str :}
   pair s"  AS MATERIALIZED (SELECT " STR:COUNT-SUB 2 T=
   pair s"  CROSS JOIN f.a AS u WHERE " STR:COUNT-SUB 1 T=
   pair s" LEFT JOIN" STR:COUNT-SUB 0 T= ;

\ In a star of source unions each later CTE reads `alias.*` of the arms table
\ before it, all under the first's alias, till its columns pass twice r's.
: TEST-STAR-ARMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a star of source unions writes each later CTE as alias.*" T-LABEL
   s" SELECT * WHERE { ?s <urn:t> ?k . ?s <urn:d> ?a . ?s <urn:d> ?b . ?s <urn:d> ?c }"
   LATE-STORE al PAIR-SQL {: star:str :}
   star s" AS MATERIALIZED (SELECT t5.* FROM (SELECT " STR:COUNT-SUB 2 T=
   star s" ) AS t5" STR:COUNT-SUB 3 T=
   s" a binding dropped between two unions keeps the CTE alias.*" T-LABEL
   s" SELECT ?s ?b ?d WHERE { ?s <urn:t> ?k . ?s <urn:c> ?a . ?a <urn:d> ?b . ?s <urn:c> ?c . ?c <urn:d> ?d }"
   LATE-STORE al PAIR-SQL {: dropped:str :}
   dropped s" AS MATERIALIZED (SELECT t7.* FROM (SELECT " STR:COUNT-SUB 1 T=
   dropped s"  AS v4" STR:COUNT-SUB 1 T=
   s" a column dead once its union folds leaves r before the next CTE" T-LABEL
   \ ?b dies as the fourth union folds: r's one SQL column is under half the
   \ arms table's three, so the fifth union's CTE names it.
   s" SELECT ?s WHERE { ?s <urn:d> ?a . ?s <urn:d> ?a . ?s <urn:d> ?b . ?s <urn:d> ?b . ?s <urn:d> ?c }"
   LATE-STORE al PAIR-SQL
   s" AS MATERIALIZED (SELECT t5.v0 AS v0 FROM (SELECT t10.* " STR:COUNT-SUB 1 T=
   s" a FILTER compiled between unions drops the columns only it read" T-LABEL
   \ The FILTER compiles before the third union, ?a and ?b dying with it: r
   \ keeps ?s alone, so that union's CTE names it.
   s" SELECT ?s WHERE { ?s <urn:d> ?a . ?s <urn:d> ?b . ?s <urn:d> ?c FILTER(?a != ?b) }"
   LATE-STORE al PAIR-SQL
   s" AS MATERIALIZED (SELECT t5.v0 AS v0 FROM (SELECT t3.*, " STR:COUNT-SUB 1 T=
   s" a sequence path's CTE past twice r's columns names them" T-LABEL
   \ r binds three columns; the arms tables of ten steps pass six twice.
   s" SELECT * WHERE { ?s <urn:t> ?k . ?s <urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e> ?o }"
   IN-LATE-STORE IN-LATE-KEYS al PAIR-KEYED-SQL
   s" AS MATERIALIZED (SELECT t5.v0 AS v0, t5.v1 AS v1, " STR:COUNT-SUB 2 T=
   s" so does one past twice r's SQL columns, a spread's parts counted" T-LABEL
   \ k.e2's object a constant: each path variable is native and term, r's SQL
   \ columns four, and the arms tables before the fifth and eighth CTEs ten.
   al 0 [type] u8 VEC:NEW {: parts:^ :}
   IN-LATE-STORE
   s\" \"k.e2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:e\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}"
   s\" \"k.e2\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:e\"}}, \"o\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:z\"}}"
   parts PAIR-REPLACE
   s" SELECT * WHERE { ?s <urn:t> ?k . ?s <urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e>/<urn:e> ?o }"
   parts VEC:BYTES IN-LATE-KEYS al PAIR-KEYED-SQL {: wide:str :}
   wide s" AS MATERIALIZED (SELECT t5.v0 AS v0, t5.v1 AS v1, t5.v5_0 AS v5_0, t5.v5_1 AS v5_1 FROM" STR:COUNT-SUB 1 T=
   wide s" AS MATERIALIZED (SELECT t5.v0 AS v0, t5.v1 AS v1, t5.v8_0 AS v8_0, t5.v8_1 AS v8_1 FROM" STR:COUNT-SUB 1 T= ;

\ A value no column holds that each arm of a source union meets is a stand
\ first, written once: urn:d's two sources, of k.d1 and k.d2, in LATE-STORE
\ with ids for objects.
: TEST-ARM-STANDS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: ids:^ :}
   LATE-STORE s\" \"o\": {\"col\": \"d\", \"shape\": \"name\", \"indexed\": true}"
   s\" \"o\": {\"col\": \"d\", \"shape\": \"id\", \"indexed\": true}" ids PAIR-REPLACE
   s" a value each arm of a source union meets is written once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:d> ?k FILTER EXISTS { ?k <urn:d> ?o BIND(COALESCE(EXISTS { ?o <urn:d> ?x }, true) AS ?b) ?o <urn:d> ?b } }"
   ids VEC:BYTES al PAIR-SQL {: arms:str :}
   arms s" EXISTS (" STR:COUNT-SUB 2 T= ;

\ A path alternative joins by arms as the written union of its triples does.
: TEST-PATH-ARMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a path alternative over the bindings so far is joined by arms" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . ?p (<urn:a>|<urn:d>) ?o }"
   LATE-STORE al PAIR-SQL {: path:str :}
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:d> ?o } }"
   LATE-STORE al PAIR-SQL {: written:str :}
   written s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   path written T$= ;

\ A chain of n `<urn:c>` triples from ?v0, then `?vn <urn:c>/<urn:c> ?o`
\ and `?o <urn:c> ?z`.
: FORGOTTEN-QUERY ( ^VEC:vector<u8> n -- str )
   {: q:^ n:n :}
   s" SELECT ?z WHERE {" q VEC:APPEND
   n 0 ?do
      s"  ?v" q VEC:APPEND i FMT:INT$ q VEC:APPEND s"  <urn:c> ?v" q VEC:APPEND
      i 1+ FMT:INT$ q VEC:APPEND s"  ." q VEC:APPEND
   loop
   s"  ?v" q VEC:APPEND n FMT:INT$ q VEC:APPEND
   s"  <urn:c>/<urn:c> ?o . ?o <urn:c> ?z }" q VEC:APPEND q VEC:BYTES ;

\ In a fold long enough for a finder, ?o moves down when the path's fresh
\ variable is forgotten, and the next triple still meets it there.
: TEST-FORGOTTEN-FOUND ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a variable moved down by a forgotten one is still met" T-LABEL
   WALK-MOST 2 + {: n:n :}
   al 0 [type] u8 VEC:NEW n FORGOTTEN-QUERY LATE-STORE al PAIR-SQL {: sql:str :}
   al 0 [type] u8 VEC:NEW {: m:^ :}
   s" t" m VEC:APPEND n 2 + FMT:INT$ m VEC:APPEND s" .c = t" m VEC:APPEND
   n 3 + FMT:INT$ m VEC:APPEND s" .id" m VEC:APPEND
   sql m VEC:BYTES STR:COUNT-SUB 1 T= ;

\ urn:p1's two sources read columns o1 and o2 of t.facts; urn:p2's and
\ urn:q's read tables of their own.
: PATH-FUSED-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o1\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o2\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.other\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p2\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.qs\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A path alternative's arm of sources sharing one FROM keeps outside VALUES
\ what a later pattern binds, as the written union of its triples does.
: TEST-PATH-FUSED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a path alternative before an OPTIONAL fuses as its written union" T-LABEL
   s" SELECT * WHERE { ?s (<urn:p1>|<urn:p2>) ?o OPTIONAL { ?s <urn:q> ?x } }"
   PATH-FUSED-STORE al PAIR-SQL {: path:str :}
   s" SELECT * WHERE { { ?s <urn:p1> ?o } UNION { ?s <urn:p2> ?o } OPTIONAL { ?s <urn:q> ?x } }"
   PATH-FUSED-STORE al PAIR-SQL {: written:str :}
   written s" CROSS JOIN LATERAL (VALUES " STR:COUNT-SUB 1 T=
   path written T$= ;

\ urn:p1's three sources read t.facts, their subjects column s, then the
\ constants urn:c and urn:d.
: MIXED-START-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\"}}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ urn:p1's two sources read t.facts, their subjects column s of shape id,
\ then column n of shape name, each its own root.
: TWO-ROOT-START-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"t.name\", \"out\": \"t.name_term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"n\", \"shape\": \"name\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p1\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ Steps fused over one FROM write the walk's start once, outside the VALUES
\ rows, so the join of a step to its start probes an index on it; a start
\ their union does not hold natively stays in the rows, one scan per step.
: TEST-WALK-FUSED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk's fused steps write its start outside the VALUES rows" T-LABEL
   s" SELECT ?o WHERE { <urn:x> !(<urn:q>)? ?o }" PATH-FUSED-STORE al PAIR-SQL
   {: sql:str :}
   sql s" (VALUES (u.o1 IS NOT NULL, u.o1), (u.o2 IS NOT NULL, u.o2))"
   STR:COUNT-SUB 1 T=
   sql s" WHERE u.s = t.id($1) AND ((u.o1 IS NOT NULL) OR (u.o2 IS NOT NULL))"
   STR:COUNT-SUB 1 T=
   s" a walk's fused steps from its seeds write its start as the scan's column"
   T-LABEL
   s" SELECT ?o WHERE { VALUES ?s { <urn:x> } ?s !(<urn:q>)? ?o }"
   PATH-FUSED-STORE al PAIR-SQL {: seeded:str :}
   seeded s" SELECT u.s AS " STR:COUNT-SUB 1 T=
   seeded s" FROM t.facts AS u CROSS JOIN LATERAL (VALUES (u.o1 IS NOT NULL, u.o1), (u.o2 IS NOT NULL, u.o2))"
   STR:COUNT-SUB 1 T=
   s" a walk's start its steps hold in several shapes keeps each step one scan"
   T-LABEL
   s" SELECT ?o WHERE { VALUES ?s { <urn:x> } ?s <urn:p1>* ?o }"
   MIXED-START-STORE al PAIR-SQL {: mixed:str :}
   mixed s" FROM t.facts AS u CROSS JOIN LATERAL (VALUES (u.s IS NOT NULL, u.s,"
   STR:COUNT-SUB 2 T=
   mixed s" FROM t.facts AS u WHERE u.s IS NOT NULL" STR:COUNT-SUB 0 T=
   s" a walk's start its steps' union holds in no native column stays fused"
   T-LABEL
   s" SELECT ?o WHERE { VALUES ?s { <urn:x> } ?s <urn:p1>* ?o }"
   TWO-ROOT-START-STORE al PAIR-SQL {: roots:str :}
   roots s" FROM t.facts AS u CROSS JOIN LATERAL (VALUES (u.s IS NOT NULL, t.term(u.s),"
   STR:COUNT-SUB 2 T=
   roots s" UNION ALL SELECT t.name_term(u.n)" STR:COUNT-SUB 0 T= ;

\ Objects: t.ids's an id column, t.strs's a string column, t.names's a name
\ column.
: STEP-SHAPES-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"t.name\", \"out\": \"t.name_term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.ids\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.strs\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:s\"}}, \"o\": {\"col\": \"o\", \"shape\": \"str\", \"indexed\": true}}, {\"from\": \"t.names\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:n\"}}, \"o\": {\"col\": \"o\", \"shape\": \"name\", \"indexed\": true}}]}" ;

\ A walk's first steps from a constant end meet it in each source's own
\ column and leave out a source whose column cannot hold it.
: TEST-STEP-SHAPES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk's first steps meet a constant end in each source's own column"
   T-LABEL
   s" SELECT ?s WHERE { ?s !(<urn:z>)? <urn:c> }" STEP-SHAPES-STORE al PAIR-SQL
   {: sql:str :}
   sql s" u.o = t.id($1) AND " STR:COUNT-SUB 1 T=
   sql s" u.o = t.name($1) AND " STR:COUNT-SUB 1 T=
   sql s" t.strs" STR:COUNT-SUB 0 T=
   sql s" p.a = s.k" STR:COUNT-SUB 0 T= ;

\ An arms join reads urn:p1's arm from its sources, so their union's table
\ is not written and takes no alias; through a carried path it is read.
: TEST-PATH-UNREAD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union joined by arms writes the tables its arms read alone" T-LABEL
   s" SELECT * WHERE { ?s (<urn:p1>|<urn:p2>) ?o . ?s <urn:q> ?x }"
   PATH-FUSED-STORE al PAIR-SQL {: path:str :}
   s" SELECT * WHERE { { ?s <urn:p1> ?o } UNION { ?s <urn:p2> ?o } ?s <urn:q> ?x }"
   PATH-FUSED-STORE al PAIR-SQL {: written:str :}
   written s" AS t8 OFFSET 0" STR:COUNT-SUB 1 T=
   path written T$=
   s" SELECT * WHERE { { ?s <urn:q> ?x } UNION { ?s (<urn:p1>|<urn:p2>) ?x } ?s <urn:q> ?o }"
   PATH-FUSED-STORE al PAIR-SQL
   s" CROSS JOIN LATERAL (VALUES " STR:COUNT-SUB 1 T=
   s" a carried path's union tables are written where an aggregate reads them" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { { ?s <urn:p1> ?x } UNION { ?s (<urn:p1>|<urn:q>) ?x } }"
   PATH-FUSED-STORE al PAIR-SQL {: carried:str :}
   s" SELECT (COUNT(*) AS ?n) WHERE { { ?s <urn:p1> ?x } UNION { { ?s <urn:p1> ?x } UNION { ?s <urn:q> ?x } } }"
   PATH-FUSED-STORE al PAIR-SQL {: spelled:str :}
   carried s" FROM  AS" STR:COUNT-SUB 0 T=
   carried spelled T$= ;

\ LATE-STORE with urn:d's source of k.d1 in graph urn:g1, of k.d2 in urn:g2.
: GRAPH-LATE-STORE ( ^ALLOC:allocator -- str )
   {: al:^ :}
   al 0 [type] u8 VEC:NEW {: half:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   LATE-STORE s\" \"k.d1\", \"graph\": null"
   s\" \"k.d1\", \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}"
   half PAIR-REPLACE
   half VEC:BYTES s\" \"k.d2\", \"graph\": null"
   s\" \"k.d2\", \"graph\": {\"type\": \"uri\", \"value\": \"urn:g2\"}"
   out PAIR-REPLACE out VEC:BYTES ;

\ LATE-STORE with urn:d's sources of k.d1 and k.d2 both in graph urn:g1.
: SHARED-GRAPH-STORE ( ^ALLOC:allocator -- str )
   {: al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   LATE-STORE s\" \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\""
   s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\""
   out PAIR-REPLACE out VEC:BYTES ;

\ A GRAPH joins by arms, one per graph and source, as a union of groups does.
: TEST-GRAPH-ARMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al GRAPH-LATE-STORE {: src:str :}
   s" a GRAPH over the bindings so far is joined by arms" T-LABEL
   s" SELECT ?g ?q ?o WHERE { ?p <urn:t> <urn:k> . GRAPH ?g { ?p ?q ?o } }"
   src al PAIR-SQL {: arms:str :}
   arms s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   arms s" CROSS JOIN k.d1 AS t" STR:COUNT-SUB 1 T=
   arms s" CROSS JOIN k.d2 AS t" STR:COUNT-SUB 1 T=
   s" a FILTER of a variable its group leaves unbound keeps one table" T-LABEL
   s" SELECT ?g ?q ?o WHERE { ?p <urn:t> <urn:k> ; <urn:a> ?k GRAPH ?g { ?p ?q ?o FILTER(!BOUND(?k)) } }"
   src al PAIR-SQL ONE-CTE
   s" a GRAPH whose group binds its graph meets it in each arm" T-LABEL
   s" SELECT ?g ?q WHERE { ?p <urn:t> <urn:k> . GRAPH ?g { ?p ?q ?g } }"
   src al PAIR-SQL {: met:str :}
   met s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   met s\" .d = k.name(E'{\"type\":\"uri\",\"value\":\"urn:g" STR:COUNT-SUB 2 T=
   s" a graph whose group reads two sources joins an arm per source" T-LABEL
   s" SELECT ?g ?q ?o WHERE { ?p <urn:t> <urn:k> . GRAPH ?g { ?p ?q ?o } }"
   al SHARED-GRAPH-STORE al PAIR-SQL {: two:str :}
   two s" CROSS JOIN (SELECT" STR:COUNT-SUB 0 T=
   two s" CROSS JOIN k.d1 AS u" STR:COUNT-SUB 1 T=
   two s" CROSS JOIN k.d2 AS u" STR:COUNT-SUB 1 T=
   s" a graph whose group reads two sources and binds the graph meets it in an arm per source" T-LABEL
   s" SELECT ?g ?q WHERE { ?p <urn:t> <urn:k> . GRAPH ?g { ?p ?q ?g } }"
   al SHARED-GRAPH-STORE al PAIR-SQL {: own:str :}
   own s" CROSS JOIN (SELECT" STR:COUNT-SUB 0 T=
   own s" CROSS JOIN k.d1 AS u" STR:COUNT-SUB 1 T=
   own s" CROSS JOIN k.d2 AS u" STR:COUNT-SUB 1 T=
   own s\" .d = k.name(E'{\"type\":\"uri\",\"value\":\"urn:g1" STR:COUNT-SUB 2 T=
   s" a lone graph whose group reads two sources and binds the graph, read whole, meets it after the join" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { ?p ?q ?g } } GROUP BY ?g"
   al SHARED-GRAPH-STORE al PAIR-SQL
   s\" AS t1 WHERE t1.v2 = k.name(E'{\"type\":\"uri\",\"value\":\"urn:g1\"}'::jsonb)"
   STR:COUNT-SUB 1 T= ;

\ A union joins by arms where a branch is a GRAPH, and a GRAPH where its group
\ is a union, as the other spelling does.
: TEST-GRAPH-BRANCH-ARMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al GRAPH-LATE-STORE {: src:str :}
   s" a union whose branch is a GRAPH of an IRI is joined by arms" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH <urn:g1> { ?p <urn:d> ?o } } UNION { GRAPH <urn:g1> { ?p <urn:d> ?x } } }"
   src al PAIR-SQL {: each:str :}
   each s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   each s" CROSS JOIN k.d1 AS t" STR:COUNT-SUB 2 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH <urn:g1> { { ?p <urn:d> ?o } UNION { ?p <urn:d> ?x } } } }"
   src al PAIR-SQL each T$=
   s" a GRAPH of a variable whose group is a union is joined by arms" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . GRAPH ?g { { ?p <urn:d> ?o } UNION { ?p <urn:d> ?x } } }"
   src al PAIR-SQL {: inner:str :}
   inner s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   inner s" CROSS JOIN k.d1 AS t" STR:COUNT-SUB 2 T=
   inner s" CROSS JOIN k.d2 AS t" STR:COUNT-SUB 2 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { GRAPH ?g { ?p <urn:d> ?o } } UNION { GRAPH ?g { ?p <urn:d> ?x } } }"
   src al PAIR-SQL {: outer:str :}
   outer s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   inner STR:LEN outer STR:LEN T=
   s" a FILTER of its GRAPH's own variables keeps the arms" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> ; <urn:b> ?k { ?p <urn:a> ?o } UNION { GRAPH <urn:g1> { ?p <urn:d> ?o FILTER(?o != <urn:z>) } } }"
   src al PAIR-SQL s" MATERIALIZED" STR:COUNT-SUB 1 T=
   s" a FILTER of a variable its GRAPH's group leaves unbound keeps one table"
   T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> ; <urn:b> ?k { ?p <urn:a> ?o } UNION { GRAPH <urn:g1> { ?p <urn:d> ?o FILTER(?o != ?k) } } }"
   src al PAIR-SQL ONE-CTE ;

\ A GRAPH in a union that joins adds the branches of its group in each graph it
\ reads, so a union under GRAPHs writes what it writes spelled out.
: TEST-GRAPH-CHAIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al GRAPH-LATE-STORE {: src:str :}
   s" a GRAPH of a union writes no arm the bindings so far cannot meet" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . GRAPH ?g { { ?p <urn:d> ?o } UNION { ?o <urn:d> ?p } } }"
   src al PAIR-SQL {: met:str :}
   met s" WHERE false" STR:COUNT-SUB 0 T=
   met s" UNION ALL" STR:COUNT-SUB 1 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { GRAPH ?g { ?p <urn:d> ?o } } UNION { GRAPH ?g { ?o <urn:d> ?p } } }"
   src al PAIR-SQL met T$=
   s" a branch that is a GRAPH the store lacks adds no branch" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH <urn:g9> { { ?p <urn:d> ?o } UNION { ?p <urn:d> ?x } } } UNION { ?p <urn:b> ?o } }"
   src al PAIR-SQL {: lacks:str :}
   lacks s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH <urn:g9> { ?p <urn:d> ?o } } UNION { GRAPH <urn:g9> { ?p <urn:d> ?x } } UNION { ?p <urn:b> ?o } }"
   src al PAIR-SQL lacks T$=
   s" a branch that is a GRAPH of a variable adds an arm per graph and branch"
   T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH ?g { { ?p <urn:d> ?o } UNION { ?p <urn:d> ?x } } } }"
   src al PAIR-SQL {: each:str :}
   each s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   each s" CROSS JOIN k.d1 AS t" STR:COUNT-SUB 2 T=
   each s" CROSS JOIN k.d2 AS t" STR:COUNT-SUB 2 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH ?g { ?p <urn:d> ?o } } UNION { GRAPH ?g { ?p <urn:d> ?x } } }"
   src al PAIR-SQL STR:LEN each STR:LEN T=
   s" a branch that is a GRAPH in GRAPHs adds the innermost's" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH <urn:g1> { GRAPH <urn:g1> { GRAPH <urn:g2> { ?p <urn:d> ?o } } } } }"
   src al PAIR-SQL {: nest:str :}
   nest s" AS NOT MATERIALIZED" STR:COUNT-SUB 1 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { GRAPH <urn:g2> { ?p <urn:d> ?o } } }"
   src al PAIR-SQL nest T$=
   s" a FILTER in GRAPHs of a variable its group leaves unbound keeps one table"
   T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> ; <urn:b> ?k { ?p <urn:a> ?o } UNION { GRAPH <urn:g1> { GRAPH <urn:g2> { ?p <urn:d> ?o FILTER(?o != ?k) } } } }"
   src al PAIR-SQL ONE-CTE
   s" each arm meets the variables of both GRAPHs around it" T-LABEL
   s" SELECT * WHERE { ?g <urn:t> <urn:k> . GRAPH ?g { GRAPH ?h { ?g ?q ?h } } }"
   al SHARED-GRAPH-STORE al PAIR-SQL {: two:str :}
   two s\" .id = k.id(E'{\"type\":\"uri\",\"value\":\"urn:g1" STR:COUNT-SUB 2 T=
   two s\" .d = k.name(E'{\"type\":\"uri\",\"value\":\"urn:g1" STR:COUNT-SUB 2 T=
   s" a GRAPH of a union that joins nothing is grouped a graph at a time" T-LABEL
   s" SELECT ?g (COUNT(*) AS ?n) WHERE { GRAPH ?g { { ?p <urn:d> ?o } UNION { ?p <urn:d> ?x } } } GROUP BY ?g"
   src al PAIR-SQL s\" GROUP BY E'{\"type\":\"uri\",\"value\":\"urn:g"
   STR:COUNT-SUB 2 T=
   s" a sub-SELECT's own variable of a GRAPH's name around it is not read"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:t> <urn:k> . GRAPH ?g { ?s ?p ?o { SELECT ?s WHERE { ?s <urn:d> ?z . {?s ?q ?g} UNION {?s ?r ?g} } } } }"
   src al PAIR-SQL
   s" SELECT * WHERE { ?x <urn:t> <urn:k> . GRAPH ?g { ?s ?p ?o { SELECT ?s WHERE { ?s <urn:d> ?z . {?s ?q ?h} UNION {?s ?r ?h} } } } }"
   src al PAIR-SQL T$=
   s" a GRAPH after a sub-SELECT in a group not whole binds its graph per arm"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:t> <urn:k> OPTIONAL { { { SELECT ?s WHERE { ?s <urn:d> ?o } } UNION { OPTIONAL { GRAPH ?h { { ?s <urn:d> ?z } UNION { ?s <urn:d> ?w } } } } } } }"
   src al PAIR-SQL s\" E'{\"type\":\"uri\",\"value\":\"urn:g1\"}'"
   STR:COUNT-SUB 2 T= ;

\ A union's branch whose GRAPH beside other members holds GRAPHs joins by arms
\ as the innermost GRAPHs do, alone or beside triples and FILTERs of their own.
: TEST-GRAPH-NEST-ARMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al GRAPH-LATE-STORE {: src:str :}
   s" a GRAPH nest beside other members joins by the innermost's arms" T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:b> ?k . GRAPH <urn:g1> { GRAPH <urn:g2> { ?p <urn:d> ?o } } } }"
   src al PAIR-SQL {: nest:str :}
   nest s" AS MATERIALIZED" STR:COUNT-SUB 0 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:b> ?k . GRAPH <urn:g2> { ?p <urn:d> ?o } } }"
   src al PAIR-SQL nest T$=
   s" a GRAPH nest whose innermost FILTER reads its own variables keeps the arms"
   T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:b> ?k . GRAPH <urn:g1> { GRAPH <urn:g2> { ?p <urn:d> ?o FILTER(?o != <urn:z>) } } } }"
   src al PAIR-SQL {: own:str :}
   own s" AS MATERIALIZED" STR:COUNT-SUB 0 T=
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:b> ?k . GRAPH <urn:g2> { ?p <urn:d> ?o FILTER(?o != <urn:z>) } } }"
   src al PAIR-SQL own T$=
   s" a GRAPH beside a member in a GRAPH joins by arms, one per outer graph"
   T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:b> ?k . GRAPH ?g { ?p <urn:d> ?x . GRAPH <urn:g2> { ?p <urn:d> ?o FILTER(?o != <urn:z>) } } } }"
   src al PAIR-SQL {: beside:str :}
   beside s" AS MATERIALIZED" STR:COUNT-SUB 0 T=
   beside s" CROSS JOIN k.d2 AS t" STR:COUNT-SUB 2 T=
   s" a GRAPH whose sibling in a GRAPH is a FILTER joins by the innermost's arms"
   T-LABEL
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . { ?p <urn:a> ?o } UNION { ?p <urn:b> ?k . GRAPH <urn:g1> { GRAPH <urn:g2> { ?p <urn:d> ?o } FILTER(?o != <urn:z>) } } }"
   src al PAIR-SQL {: sibling:str :}
   sibling s" AS MATERIALIZED" STR:COUNT-SUB 0 T=
   sibling s" CROSS JOIN k.d2 AS t" STR:COUNT-SUB 1 T= ;

\ before, the group and after as one query, on src.
: AROUND-SQL ( str str str str ^ALLOC:allocator -- str )
   {: before:str group:str after:str src:str al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   before q VEC:APPEND  group q VEC:APPEND  after q VEC:APPEND
   q VEC:BYTES src al PAIR-SQL ;

\ Whether two groups compile to the same text between before and after.
: FLAT-AROUND? ( str str str str str ^ALLOC:allocator -- bool )
   {: before:str after:str nested:str flat:str src:str al:^ :}
   before nested after src al AROUND-SQL
   before flat after src al AROUND-SQL STR:= ;

\ Two groups compile to the same text as the WHERE's only part, joined to a
\ triple, counted, and in an OPTIONAL and a NOT EXISTS.
: FLATTENS ( str str str ^ALLOC:allocator -- )
   {: nested:str flat:str src:str al:^ :}
   nested T-LABEL
   s" SELECT * WHERE { " s"  }" nested flat src al FLAT-AROUND? TTRUE
   s" SELECT * WHERE { ?p <urn:t> <urn:k> . " s"  }"
   nested flat src al FLAT-AROUND? TTRUE
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { " s"  } GROUP BY ?p"
   nested flat src al FLAT-AROUND? TTRUE
   s" SELECT * WHERE { ?p <urn:t> <urn:k> OPTIONAL { " s"  } }"
   nested flat src al FLAT-AROUND? TTRUE
   s" SELECT * WHERE { ?p <urn:t> <urn:k> FILTER NOT EXISTS { " s"  } }"
   nested flat src al FLAT-AROUND? TTRUE ;

\ A union that is a union's branch adds its branches to that union.
: TEST-UNION-FLAT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" { ?p <urn:t> ?o } UNION { ?p <urn:a> ?o } UNION { ?p <urn:d> ?o }"
   {: flat:str :}
   s" { ?p <urn:t> ?o } UNION { { ?p <urn:a> ?o } UNION { ?p <urn:d> ?o } }"
   flat LATE-STORE al FLATTENS
   s" { ?p <urn:t> ?o } UNION { { { ?p <urn:a> ?o } UNION { ?p <urn:d> ?o } } }"
   flat LATE-STORE al FLATTENS
   s" { { ?p <urn:t> ?o } UNION { ?p <urn:a> ?o } } UNION { ?p <urn:d> ?o }"
   flat LATE-STORE al FLATTENS
   s" { ?p <urn:t> ?o } UNION { ?p <urn:a>|<urn:d> ?o }"
   flat LATE-STORE al FLATTENS
   s" { ?p <urn:t> ?o } UNION { ?o ^(<urn:a>|<urn:d>) ?p }"
   flat LATE-STORE al FLATTENS
   s" ?p <urn:t>|!(<urn:t>|^<urn:a>) ?o"
   s" { ?p <urn:t> ?o } UNION { ?p !<urn:t> ?o } UNION { ?p !^<urn:a> ?o }"
   LATE-STORE al FLATTENS
   al GRAPH-LATE-STORE {: src:str :}
   s" GRAPH <urn:g1> { { ?p <urn:d> ?o } UNION { GRAPH <urn:g1> { { ?p ?o <urn:d> } UNION { ?o <urn:d> ?p } } } }"
   s" GRAPH <urn:g1> { { ?p <urn:d> ?o } UNION { ?p ?o <urn:d> } UNION { ?o <urn:d> ?p } }"
   src al FLATTENS
   s" SELECT * WHERE { { ?p <urn:t> ?o } UNION { GRAPH <urn:g1> { { ?p <urn:d> ?o } UNION { ?o <urn:d> ?p } } } }"
   T-LABEL
   s" SELECT * WHERE { { ?p <urn:t> ?o } UNION { GRAPH <urn:g1> { { ?p <urn:d> ?o } UNION { ?o <urn:d> ?p } } } }"
   src al PAIR-SQL
   s" SELECT * WHERE { { ?p <urn:t> ?o } UNION { GRAPH <urn:g1> { ?p <urn:d> ?o } } UNION { GRAPH <urn:g1> { ?o <urn:d> ?p } } }"
   src al PAIR-SQL T$=
   s" a union beside a FILTER is no branches of the union around it" T-LABEL
   s" SELECT * WHERE { " s"  }"
   s" { ?p <urn:t> ?o } UNION { { ?p <urn:a> ?o } UNION { ?p <urn:d> ?o } FILTER(?p != ?o) }"
   flat LATE-STORE al FLAT-AROUND? TFALSE ;

: TEST-LOOKUP-OPTIONAL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a one-triple OPTIONAL groups on its key, its value looked up once" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?x ?p2 ?y OPTIONAL { ?y ?p ?o } } GROUP BY ?p"
   LOOKUP-STORE al PAIR-SQL {: a:str :}
   a s" GROUP BY t1.pid)" STR:COUNT-SUB 1 T=
   a s" (SELECT a.label FROM t.pl AS a WHERE a.id = t1.pid)" STR:COUNT-SUB 1 T= ;

\ LOOKUP-STORE with its p slot `notnull`.
: LOOKUP-NOTNULL-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   LOOKUP-STORE s\" \"p\": {\"col\": \"label\", \"shape\": \"id\", \"key\""
   s\" \"p\": {\"col\": \"label\", \"shape\": \"id\", \"notnull\": true, \"key\""
   out PAIR-REPLACE out VEC:BYTES ;

\ With no aggregate, a lookup-keyed slot as the only key reads the lookup's
\ rows some solution keys, by EXISTS, where the slot is `notnull`; a slot
\ whose lookup can miss its key groups on the key.
: TEST-LOOKUP-SEMI ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a notnull lookup slot as the only key reads the lookup by EXISTS"
   T-LABEL
   s" SELECT DISTINCT ?p WHERE { ?s ?p ?o }" al LOOKUP-NOTNULL-STORE al PAIR-SQL
   {: semi:str :}
   semi s" (SELECT a.label AS v1 FROM t.pl AS a WHERE EXISTS (SELECT FROM t.f AS t1 "
   STR:COUNT-SUB 1 T=
   semi s"  WHERE t1.pid = a.id AND t1.s IS NOT NULL AND t1.o IS NOT NULL)) AS t2"
   STR:COUNT-SUB 1 T=
   semi s" GROUP BY t1.pid" STR:COUNT-SUB 0 T=
   s" a lookup slot that may miss its key groups on the key" T-LABEL
   s" SELECT DISTINCT ?p WHERE { ?s ?p ?o }" LOOKUP-STORE al PAIR-SQL
   {: grouped:str :}
   grouped s" GROUP BY t1.pid) AS t2" STR:COUNT-SUB 1 T=
   grouped s" EXISTS (" STR:COUNT-SUB 0 T= ;

\ The query, whose OPTIONAL's lookup no column reads, writes the OPTIONAL's
\ table in no parentheses and no lookup join.
: UNREAD-OPTIONAL ( str ^ALLOC:allocator -- ) {: q:str al:^ :}
   s" an OPTIONAL's unread lookup leaves no parentheses" T-LABEL
   q al LOOKUP-NOTNULL-STORE al PAIR-SQL {: a:str :}
   a s" LEFT JOIN (" STR:COUNT-SUB 0 T=  a s" t.pl" STR:COUNT-SUB 0 T= ;

\ A lookup slot's join is written only where the statement reads its alias.
: TEST-LOOKUP-UNREAD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a lookup slot no column reads writes no join" T-LABEL
   s" SELECT ?s WHERE { ?s ?p ?o }" al LOOKUP-NOTNULL-STORE al PAIR-SQL
   s" LEFT JOIN" STR:COUNT-SUB 0 T=
   s" a count grouped on a lookup slot writes no join" T-LABEL
   s" SELECT ?p (COUNT(*) AS ?n) WHERE { ?s ?p ?o } GROUP BY ?p"
   al LOOKUP-NOTNULL-STORE al PAIR-SQL s" LEFT JOIN" STR:COUNT-SUB 0 T=
   s" DISTINCT of a lookup slot writes no join" T-LABEL
   s" SELECT DISTINCT ?s ?p WHERE { ?s ?p ?o }"
   al LOOKUP-NOTNULL-STORE al PAIR-SQL s" LEFT JOIN" STR:COUNT-SUB 0 T=
   s" a lookup slot read by EXISTS writes no join" T-LABEL
   s" SELECT DISTINCT ?p WHERE { ?s ?p ?o }"
   al LOOKUP-NOTNULL-STORE al PAIR-SQL s" LEFT JOIN" STR:COUNT-SUB 0 T=
   s" a lookup slot a column reads writes its join" T-LABEL
   s" SELECT ?p WHERE { ?s ?p ?o }" al LOOKUP-NOTNULL-STORE al PAIR-SQL
   {: a:str :}
   a s" LEFT JOIN t.pl AS t1p ON t1p.id = t1.pid" STR:COUNT-SUB 1 T=
   a s" t1p.label AS v1" STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s ?p ?o OPTIONAL { ?o ?p2 ?o2 } }" al UNREAD-OPTIONAL
   s" SELECT ?s ?o2 WHERE { ?s ?p ?o OPTIONAL { ?o ?p2 ?o2 } }"
   al UNREAD-OPTIONAL
   s" SELECT ?s WHERE { ?s ?p ?o OPTIONAL { ?o ?p2 ?o2 FILTER(?o2 != ?s) } }"
   al UNREAD-OPTIONAL
   s" an OPTIONAL's lookup a column reads is joined in no parentheses" T-LABEL
   s" SELECT ?p2 WHERE { ?s ?p ?o OPTIONAL { ?o ?p2 ?o2 } }"
   al LOOKUP-NOTNULL-STORE al PAIR-SQL {: b:str :}
   b s" LEFT JOIN (" STR:COUNT-SUB 0 T=
   b s" LEFT JOIN t.f AS t1 LEFT JOIN t.pl AS t1p ON t1p.id = t1.pid ON t2.o"
   STR:COUNT-SUB 1 T= ;

\ LOOKUP-STORE with a unique subject and its o slot keyed on column oid,
\ its value column label of t.ol's row whose id is oid.
: LOOKUP-BOTH-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}, \"indexed\": true}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}]}" ;

\ Sources of t.f by a unique subject: urn:a's o the label of t.ol's row
\ whose id is oid, urn:b's o the label of t.ol2's row whose id is oid2.
: LOOKUP-TWO-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid2\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol2\", \"on\": \"id\"}}, \"indexed\": true}}]}" ;

\ Counted `lookup` joins: ?x's row's urn:b and four subjects' urn:a make the
\ fourth subject's join the ninth table, starting a fence; unread ones add none.
: TEST-LOOKUP-FENCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a level's ninth table, a lookup join, starts a fence" T-LABEL
   s" SELECT * WHERE { ?x <urn:a> ?a . ?y0 <urn:a> ?c0 . ?y1 <urn:a> ?c1 . ?y2 <urn:a> ?c2 . ?x <urn:b> ?b }"
   LOOKUP-TWO-STORE al PAIR-SQL {: a:str :}
   a s" CROSS JOIN LATERAL" STR:COUNT-SUB 1 T=
   a s" CROSS JOIN LATERAL (SELECT t5.s AS v6, t5o.label AS v7 FROM t.f AS t5 LEFT JOIN t.ol AS t5o ON t5o.id = t5.oid WHERE"
   STR:COUNT-SUB 1 T=
   s" lookup joins no column reads start no fence" T-LABEL
   s" SELECT ?s0 ?o0 ?s1 ?o1 ?s2 ?o2 ?s3 ?o3 ?s4 ?o4 WHERE { ?s0 ?p0 ?o0 . ?s1 ?p1 ?o1 . ?s2 ?p2 ?o2 . ?s3 ?p3 ?o3 . ?s4 ?p4 ?o4 }"
   al LOOKUP-NOTNULL-STORE al PAIR-SQL {: b:str :}
   b s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=  b s" t.pl" STR:COUNT-SUB 0 T= ;

\ A triple reading a kept row brings no table: seven subjects and ?x's row
\ make eight, and ?x's urn:b, read from that row, starts no fence.
: TEST-ROW-NINTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a kept row's reader as a level's ninth item starts no fence" T-LABEL
   s" SELECT * WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?y6 <urn:t> ?c6 . ?x <urn:a> ?a . ?x <urn:b> ?b }"
   LATE-STORE al PAIR-SQL {: a:str :}
   a s" LATERAL" STR:COUNT-SUB 0 T=  a s" t8.b IS NOT NULL" STR:COUNT-SUB 1 T= ;

\ One source of t.f whose subject is not unique, so each triple of a star
\ is a table of its own.
: STAR-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ The star `?x <urn:pK> ?oK` for K under n, selecting the projection.
: STAR-QUERY ( str n ^ALLOC:allocator -- str ) {: head:str n:n al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT " q VEC:APPEND  head q VEC:APPEND  s"  WHERE {" q VEC:APPEND
   n 0 ?do
      s"  ?x <urn:p" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" > ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s"  ." q VEC:APPEND
   loop  s"  }" q VEC:APPEND  q VEC:BYTES ;

\ An OPTIONAL in a chain is looked up with the chain's pins inside its table.
: TEST-CHAIN-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a chain's OPTIONAL is looked up with its pins inside" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER (EXISTS { ?o <urn:p> ?m OPTIONAL { ?m <urn:p> ?x OPTIONAL { ?x <urn:q> ?y . ?y <urn:r> ?m } } FILTER (bound(?y)) } || ?o = <urn:n:1>) }"
   STAR-STORE al PAIR-SQL
   s" WHERE t7.s = t4.o AND t7.p = t.id($2) AND t8.p = t.id($3) AND t8.o = t5.o AND t7.o = t8.s) AS t6 OFFSET 0) AS t6 ON true"
   STR:COUNT-SUB 1 T= ;

\ A level holds a star's first eight triples; the rest join fences of four,
\ side by side, each selecting only its own columns read after it.
: TEST-STAR-FENCES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a star of eight triples starts no fence" T-LABEL
   s" *" 8 al STAR-QUERY STAR-STORE al PAIR-SQL {: a:str :}
   a s" LATERAL" STR:COUNT-SUB 0 T=  a s" FROM t.f AS t1 " STR:COUNT-SUB 1 T=
   a s"  CROSS JOIN t.f AS t8 WHERE" STR:COUNT-SUB 1 T=
   s" a star's ninth triple is a fence of its own" T-LABEL
   s" *" 9 al STAR-QUERY STAR-STORE al PAIR-SQL {: b:str :}
   b s" LATERAL" STR:COUNT-SUB 1 T=
   b s" t1.s = t8.s) AS t9 CROSS JOIN LATERAL (SELECT t10.o AS v9 FROM t.f AS t10 WHERE t10.p = t.id($9) AND t9.v0 = t10.s AND t10.o IS NOT NULL OFFSET 0) AS t11 WHERE t9.v1 IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" a star of seventeen triples joins fences of 4, 4 and 1 side by side" T-LABEL
   s" ?x ?o8 ?o15 ?o16" 17 al STAR-QUERY STAR-STORE al PAIR-SQL {: c:str :}
   c s" LATERAL" STR:COUNT-SUB 3 T=
   c s" SELECT t9.v0 AS v0, t14.v9 AS v9, t19.v16 AS v16, t21.v17 AS v17 FROM"
   STR:COUNT-SUB 1 T=
   c s" ) AS t9 CROSS JOIN LATERAL (SELECT t10.o AS v9 FROM t.f AS t10 CROSS JOIN t.f AS t11 CROSS JOIN t.f AS t12 CROSS JOIN t.f AS t13 WHERE"
   STR:COUNT-SUB 1 T=
   c s" OFFSET 0) AS t14 CROSS JOIN LATERAL (SELECT t18.o AS v16 FROM t.f AS t15 CROSS JOIN t.f AS t16 CROSS JOIN t.f AS t17 CROSS JOIN t.f AS t18 WHERE"
   STR:COUNT-SUB 1 T=
   c s" OFFSET 0) AS t19 CROSS JOIN LATERAL (SELECT t20.o AS v17 FROM t.f AS t20 WHERE t20.p = t.id($17) AND t9.v0 = t20.s AND t20.o IS NOT NULL OFFSET 0) AS t21)"
   STR:COUNT-SUB 1 T= ;

\ A star's level holds its head of eight triples and seven fences of four;
\ the fence of its 37th triple, the level's ninth item, opens in a group,
\ which closes after eight fences, the 69th triple's opening a second.
: TEST-STAR-GROUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a star's 69th triple opens a second lateral group" T-LABEL
   s" *" 69 al STAR-QUERY STAR-STORE al PAIR-SQL {: a:str :}
   a s" OFFSET 0) AS t84 OFFSET 0) AS t85 CROSS JOIN LATERAL (SELECT t87.v69 AS v69 FROM (SELECT t86.o AS v69"
   STR:COUNT-SUB 1 T=
   s" the fence of a star's 37th triple opens in a lateral group" T-LABEL
   s" *" 37 al STAR-QUERY STAR-STORE al PAIR-SQL {: b:str :}
   b s" CROSS JOIN LATERAL" STR:COUNT-SUB 8 T=
   b s" OFFSET 0) AS t44 CROSS JOIN LATERAL (SELECT t46.v37 AS v37 FROM (SELECT t45.o AS v37 FROM t.f AS t45 WHERE t45.p = t.id($37) AND t9.v0 = t45.s AND t45.o IS NOT NULL OFFSET 0) AS t46 OFFSET 0) AS t47 WHERE"
   STR:COUNT-SUB 1 T= ;

\ A level's items from two runs: 24 triples of a star make its head and
\ four fences, the OPTIONAL its sixth item, and the 16 triples after it
\ four fences, two to its eighth item, the other two in a group.
: TEST-RUNS-GROUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a fence past a level's items of two runs opens in a lateral group" T-LABEL
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE {" q VEC:APPEND
   40 0 ?do
      i 24 = if s"  OPTIONAL { ?x <urn:q> ?a }" q VEC:APPEND then
      s"  ?x <urn:p" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" > ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s"  ." q VEC:APPEND
   loop  s"  }" q VEC:APPEND
   q VEC:BYTES STAR-STORE al PAIR-SQL {: a:str :}
   a s" OFFSET 0) AS t42 CROSS JOIN LATERAL (SELECT t47.v34 AS v34" STR:COUNT-SUB 1 T= ;

\ A VALUES kept as IN gives its variable's reader a given end: the run
\ starts at it, first in the level's head, where it otherwise starts at ?x's
\ constant object and the reader, bound through the ninth table, joins in
\ a fence the IN is written after.
: TEST-VALUES-RUN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a run starts at the reader of a VALUES kept as IN, in no fence" T-LABEL
   s" SELECT ?x WHERE { VALUES ?v { <urn:a> } ?z <urn:r> ?v . ?x <urn:q> <urn:c> . ?x <urn:p1> ?o1 . ?x <urn:p2> ?o2 . ?x <urn:p3> ?o3 . ?x <urn:p4> ?o4 . ?x <urn:p5> ?o5 . ?x <urn:p6> ?o6 . ?x <urn:p7> ?o7 . ?x <urn:p8> ?z }"
   STAR-STORE al PAIR-SQL {: a:str :}
   a s" FROM (SELECT t1.o AS v1, t2.s AS v2 FROM t.f AS t1 CROSS JOIN t.f AS t2 CROSS JOIN t.f AS t3 " STR:COUNT-SUB 1 T=
   a s" FROM (SELECT t1.o AS v1, " STR:COUNT-SUB 1 T=
   a s"  WHERE t9.v1 IN (t.id($12))) AS t13" STR:COUNT-SUB 1 T= ;

\ A FILTER IN of constants gives its variable's reader a given end as the
\ VALUES it spells does: the run starts at the reader, first in the level's
\ head and in no LATERAL, and the IN reads the head's column.
: TEST-FILTER-RUN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a run starts at the reader a FILTER IN fixes, in no fence" T-LABEL
   s" SELECT ?x WHERE { ?z <urn:r> ?v . FILTER(?v IN (<urn:a>)) ?x <urn:q> <urn:c> . ?x <urn:p1> ?o1 . ?x <urn:p2> ?o2 . ?x <urn:p3> ?o3 . ?x <urn:p4> ?o4 . ?x <urn:p5> ?o5 . ?x <urn:p6> ?o6 . ?x <urn:p7> ?o7 . ?x <urn:p8> ?z }"
   STAR-STORE al PAIR-SQL {: a:str :}
   a s" FROM (SELECT t1.o AS v1, " STR:COUNT-SUB 1 T=
   a s"  WHERE t9.v1 IN (t.id($12))) AS t13" STR:COUNT-SUB 1 T= ;

\ A constant BIND's variable gives a triple a given end: it reads first.
: TEST-BIND-GIVEN-END ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   s" bind given end" T-LABEL
   REVIEW-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" SELECT * WHERE { BIND (<urn:n:7> AS ?x) ?z <urn:b> ?w . ?x <urn:a> ?y }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" f.a AS u" AT-OF text s" f.b AS u" AT-OF < TTRUE ;

\ A level of seven tables holds an EXISTS conjunct reading its row beside
\ one reading none, which PostgreSQL runs apart and so is not counted.
: TEST-EXISTS-PARTS-WINDOW ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an EXISTS part reading no row takes no place in the window" T-LABEL
   s" SELECT ?x WHERE { ?x <urn:p0> ?o0 . ?x <urn:p1> ?o1 . ?x <urn:p2> ?o2 . ?x <urn:p3> ?o3 . ?x <urn:p4> ?o4 . ?x <urn:p5> ?o5 . ?x <urn:p6> ?o6 FILTER EXISTS { ?y <urn:q> ?z . ?x <urn:r> ?w } }"
   STAR-STORE al PAIR-SQL {: a:str :}
   a s" ) AND EXISTS (SELECT 1 FROM t.f AS t9 WHERE t9.s = t1.s AND t9.p = t.id($9) AND t9.o IS NOT NULL))" STR:COUNT-SUB 1 T=
   a s" OFFSET 0" STR:COUNT-SUB 1 T= ;

\ `?x <urn:p0> ?o0`, then an OPTIONAL `?x <urn:pK> ?oK` for K from 1 to n.
: OPTIONALS-QUERY ( n ^ALLOC:allocator -- str ) {: n:n al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { ?x <urn:p0> ?o0" q VEC:APPEND
   n 1+ 1 ?do
      s"  OPTIONAL { ?x <urn:p" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" > ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s"  }" q VEC:APPEND
   loop  s"  }" q VEC:APPEND  q VEC:BYTES ;

\ A level's first seven OPTIONALs join it; the rest join fences of four,
\ each an empty row they LEFT JOIN, one after another.
: TEST-OPTIONAL-FENCES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a level's first seven OPTIONALs start no fence" T-LABEL
   7 al OPTIONALS-QUERY STAR-STORE al PAIR-SQL {: a:str :}
   a s" LATERAL" STR:COUNT-SUB 0 T=
   s" OPTIONALs past a level's eighth table join fences of 4 and 2" T-LABEL
   13 al OPTIONALS-QUERY STAR-STORE al PAIR-SQL {: b:str :}
   b s" LATERAL" STR:COUNT-SUB 2 T=
   b s" t17.v12 AS v12, t19.v13 AS v13, t19.v14 AS v14 FROM (SELECT t14.s AS v0,"
   STR:COUNT-SUB 1 T=
   b s" t.id($14)) AS t15 CROSS JOIN LATERAL (SELECT t8.o AS v9, t9.o AS v10, t10.o AS v11, t11.o AS v12 FROM (SELECT) AS t16 LEFT JOIN t.f AS t8 ON t15.v0 = t8.s"
   STR:COUNT-SUB 1 T=
   b s" OFFSET 0) AS t17 CROSS JOIN LATERAL (SELECT t12.o AS v13, t13.o AS v14 FROM (SELECT) AS t18 LEFT JOIN t.f AS t12 ON t15.v0 = t12.s"
   STR:COUNT-SUB 1 T= ;

\ t.f by unique subject, urn:a's o the label of t.ol's row by oid; k.n by
\ unique id, urn:t's o its kind and urn:na's its a.
: FENCE-ROW-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}, {\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:t\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:na\"}}, \"o\": {\"col\": \"a\", \"shape\": \"name\", \"indexed\": true}}]}" ;

\ An item that brings no table joins r past WIDEST-WINDOW: six subjects,
\ ?x's row and its join make eight, the OPTIONAL's row and join a fence of
\ their own, and ?x's urn:a, read from the kept row and its join, starts no
\ fence.
: TEST-TABLELESS-PAST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an item that brings no table past a level's eighth joins the level" T-LABEL
   s" SELECT * WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?x <urn:a> ?a OPTIONAL { ?y0 <urn:a> ?b } ?x <urn:a> ?a2 }"
   FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" t.f AS" STR:COUNT-SUB 2 T=  a s" CROSS JOIN LATERAL" STR:COUNT-SUB 1 T=
   a s" t9.v13 AS v15 FROM" STR:COUNT-SUB 1 T= ;

\ A pulled-up EXISTS conjunct is a table of its level: ?x's row and seven
\ EXISTS make eight, the eighth and ninth EXISTS are written apart.
: TEST-EXISTS-PAST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an EXISTS conjunct past a level's eighth table is written apart" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?k FILTER EXISTS { ?x <urn:na> ?n0 } FILTER EXISTS { ?x <urn:na> ?n1 } FILTER EXISTS { ?x <urn:na> ?n2 } FILTER EXISTS { ?x <urn:na> ?n3 } FILTER EXISTS { ?x <urn:na> ?n4 } FILTER EXISTS { ?x <urn:na> ?n5 } FILTER EXISTS { ?x <urn:na> ?n6 } FILTER EXISTS { ?x <urn:na> ?n7 } FILTER EXISTS { ?x <urn:na> ?n8 } }"
   FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" EXISTS (" STR:COUNT-SUB 9 T=  a s" OFFSET 0)" STR:COUNT-SUB 3 T= ;

\ A kept row's reader joins the level while a fence is open: ?x's row and
\ seven subjects make eight, ?y7 starts a fence; ?x's urn:na adds no k.n join.
: TEST-FENCE-KEPT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a kept row's reader joins the level while a fence is open" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?k . ?y0 <urn:t> ?k . ?y1 <urn:t> ?k . ?y2 <urn:t> ?k . ?y3 <urn:t> ?k . ?y4 <urn:t> ?k . ?y5 <urn:t> ?k . ?y6 <urn:t> ?k . ?y7 <urn:t> ?k . ?x <urn:na> ?n }"
   FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" k.n AS" STR:COUNT-SUB 9 T=  a s" t9.c1 AS v10" STR:COUNT-SUB 1 T=
   a s" CROSS JOIN LATERAL (SELECT t10.id AS v9 FROM k.n AS t10 WHERE t9.v1 = t10.kind AND t10.id IS NOT NULL OFFSET 0) AS t11"
   STR:COUNT-SUB 1 T=
   s" a kept row's reader in a fence reads the row r keeps" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?k . ?y0 <urn:t> ?k . ?y1 <urn:t> ?k . ?y2 <urn:t> ?k . ?y3 <urn:t> ?k . ?y4 <urn:t> ?k . ?y5 <urn:t> ?k . ?y6 <urn:t> ?k . ?y7 <urn:t> ?k . ?x <urn:na> ?k }"
   FENCE-ROW-STORE al PAIR-SQL {: b:str :}
   b s" k.n AS" STR:COUNT-SUB 9 T= ;

\ A need the closed head writes on a kept row's column (?n) or a held
\ `lookup`'s (?a) is tested once past it, where ?m or ?a2 reads the column.
: TEST-HEAD-NEEDS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a closed head's needs are tested once past it" T-LABEL
   s" SELECT ?m WHERE { ?x <urn:t> ?k . ?x <urn:na> ?n . ?y0 <urn:t> ?k . ?y1 <urn:t> ?k . ?y2 <urn:t> ?k . ?y3 <urn:t> ?k . ?y4 <urn:t> ?k . ?y5 <urn:t> ?k . ?y6 <urn:t> ?k . ?y7 <urn:t> ?k . ?x <urn:na> ?m }"
   FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" t1.a IS NOT NULL" STR:COUNT-SUB 0 T=
   a s" t9.c1 IS NOT NULL" STR:COUNT-SUB 1 T=
   a s" t2.id IS NOT NULL" STR:COUNT-SUB 1 T=
   s" SELECT ?a2 WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?x <urn:a> ?a OPTIONAL { ?y0 <urn:a> ?b } ?x <urn:a> ?a2 }"
   FENCE-ROW-STORE al PAIR-SQL {: b:str :}
   b s" t1.kind IS NOT NULL" STR:COUNT-SUB 0 T=
   b s" t7o.label IS NOT NULL" STR:COUNT-SUB 0 T=
   b s" t9.c1 IS NOT NULL" STR:COUNT-SUB 1 T=
   b s" t9.c2 IS NOT NULL" STR:COUNT-SUB 1 T=
   b s" t2.kind IS NOT NULL" STR:COUNT-SUB 1 T=
   s" SELECT ?m ?a2 WHERE { ?x <urn:t> ?k . ?x <urn:na> ?n . ?y0 <urn:t> ?k . ?y1 <urn:t> ?k . ?y2 <urn:t> ?k . ?y3 <urn:t> ?k . ?y4 <urn:t> ?k . ?y5 <urn:t> ?k . ?y6 <urn:t> ?k . OPTIONAL { ?y0 <urn:a> ?b } ?x <urn:a> ?a2 . ?x <urn:na> ?m }"
   FENCE-ROW-STORE al PAIR-SQL {: c:str :}
   c s" t10.c1 IS NOT NULL" STR:COUNT-SUB 1 T= ;

\ A fence's kept row is read past it by the fence's alias: four subjects and
\ joins make eight, ?y3's k.n row starts a fence, the OPTIONAL reads its a.
: TEST-FENCE-ROW ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a row a fence keeps is read past the fence through its alias" T-LABEL
   s" SELECT * WHERE { ?y0 <urn:a> ?c0 . ?y1 <urn:a> ?c1 . ?y2 <urn:a> ?c2 . ?y3 <urn:a> ?c3 . ?y3 <urn:t> ?k OPTIONAL { ?y3 <urn:na> ?a } }"
   FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" k.n AS" STR:COUNT-SUB 1 T=
   a s" CROSS JOIN LATERAL (SELECT t6.kind AS v8, t6.a AS c1 FROM k.n AS t6 WHERE"
   STR:COUNT-SUB 1 T=
   a s" t7.c1 AS v9" STR:COUNT-SUB 1 T= ;

\ A row a fence in a group keeps is read past the group through its alias:
\ ?x's row and seven subjects make the head, 28 more seven fences, and
\ ?y35's k.n row the group's fence; the OPTIONAL reads its a.
: TEST-GROUP-ROW ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a row a grouped fence keeps is read past the group" T-LABEL
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { ?x <urn:t> ?k ." q VEC:APPEND
   36 0 ?do
      s"  ?y" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  <urn:t> ?k ." q VEC:APPEND
   loop  s"  OPTIONAL { ?y35 <urn:na> ?a } }" q VEC:APPEND
   q VEC:BYTES FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" CROSS JOIN LATERAL (SELECT t46.v37 AS v37, t46.c1 AS c1 FROM (SELECT t45.id AS v37, t45.a AS c1 FROM k.n AS t45 WHERE t9.v1 = t45.kind AND t45.id IS NOT NULL OFFSET 0) AS t46 OFFSET 0) AS t47"
   STR:COUNT-SUB 1 T=
   a s" t47.c1 AS v38" STR:COUNT-SUB 1 T= ;

\ A fence's `lookup` join is out of scope past it: ?x's urn:a read after the
\ OPTIONAL reads ?x's row through the fence's alias and joins that lookup
\ again, the FROM item of a fence of its own.
: TEST-FENCE-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a fence's lookup read past the fence is joined again" T-LABEL
   s" SELECT * WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?y6 <urn:t> ?c6 . ?x <urn:a> ?a OPTIONAL { ?y0 <urn:na> ?n } ?x <urn:a> ?a2 }"
   FENCE-ROW-STORE al PAIR-SQL {: a:str :}
   a s" t.f AS" STR:COUNT-SUB 1 T=
   a s" CROSS JOIN LATERAL (SELECT t9o.label AS v17 FROM t.ol AS t9o WHERE t9o.id = t10.c1 AND t9o.label IS NOT NULL OFFSET 0) AS t11"
   STR:COUNT-SUB 1 T= ;

\ An item of two tables at a level's seventh first closes its head: ?x's
\ urn:a row and its `lookup` join make the first fence, placed past it.
: TEST-HEAD-FIRST-FENCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" the first fence past the window closes the level's head" T-LABEL
   s" SELECT ?a2 WHERE { ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?y6 <urn:t> ?c6 . ?x <urn:a> ?a OPTIONAL { ?y0 <urn:na> ?b } ?y7 <urn:t> ?c7 . ?x <urn:a> ?a2 }"
   FENCE-ROW-STORE al PAIR-SQL
   s" ) AS t8 CROSS JOIN LATERAL (SELECT t9.s AS v14," STR:COUNT-SUB 1 T= ;

\ A union joined after a level's eight tables, four subjects and their
\ `lookup` joins, is its ninth and starts a fence.
: TEST-UNION-NINTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union as a level's ninth table starts a fence" T-LABEL
   s" SELECT * WHERE { ?x ?p ?o . ?y0 <urn:a> ?c0 . ?y1 <urn:a> ?c1 . ?y2 <urn:a> ?c2 . ?y3 <urn:a> ?c3 }"
   LOOKUP-TWO-STORE al PAIR-SQL {: a:str :}
   a s" CROSS JOIN LATERAL" STR:COUNT-SUB 1 T=
   a s" CROSS JOIN LATERAL (SELECT t6.v0 AS v0, t6.v1 AS v1, t6.v2 AS v2 FROM (SELECT u.s"
   STR:COUNT-SUB 1 T= ;

\ A `lookup` the kept row joined adds none: ?x's row and three subjects with
\ their joins make eight, and ?x's urn:a read again starts no fence.
: TEST-KEY-NINTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a kept row's joined lookup read again starts no fence" T-LABEL
   s" SELECT * WHERE { ?x <urn:a> ?a . ?y0 <urn:a> ?c0 . ?y1 <urn:a> ?c1 . ?y2 <urn:a> ?c2 . ?x <urn:a> ?a2 }"
   LOOKUP-TWO-STORE al PAIR-SQL {: a:str :}
   a s" LATERAL" STR:COUNT-SUB 0 T=  a s" LEFT JOIN t.ol AS" STR:COUNT-SUB 4 T= ;

\ Sources of urn:t and, with `rows`, of urn:e, whose o slot is keyed on
\ column oid with the label of t.ol's row whose id is oid.
: LOOKUP-ROWS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.t\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:t\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.e1_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:e\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.e2_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:e\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}]}" ;

\ A lookup slot is read through one LEFT JOIN per alias and key where a
\ variable or !(...) reads it, none for a key match, a scalar in a rows branch.
: TEST-LOOKUP-JOIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a variable predicate reads its lookup through a join" T-LABEL
   s" SELECT ?p WHERE { ?s ?p ?o }" LOOKUP-STORE al PAIR-SQL {: a:str :}
   a s" LEFT JOIN t.pl AS t1p ON t1p.id = t1.pid" STR:COUNT-SUB 1 T=
   a s" t1p.label AS v1" STR:COUNT-SUB 1 T=
   s" two patterns on one kept row write one join per part" T-LABEL
   s" SELECT * WHERE { ?s ?p ?o . ?s ?q ?o2 }" LOOKUP-BOTH-STORE al PAIR-SQL
   {: b:str :}
   b s" LEFT JOIN" STR:COUNT-SUB 2 T=
   b s" LEFT JOIN t.pl AS t1p ON t1p.id = t1.pid" STR:COUNT-SUB 1 T=
   b s" LEFT JOIN t.ol AS t1o ON t1o.id = t1.oid" STR:COUNT-SUB 1 T=
   s" a constant predicate in the key set writes no join" T-LABEL
   s" SELECT ?o WHERE { ?s <urn:x> ?o }" LOOKUP-BOTH-STORE
   s\" {\"k\": {\"urn:x\": \"{1}\"}}" al PAIR-KEYED-SQL {: c:str :}
   c s" t1.pid = (E'{1}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   c s" t1p" STR:COUNT-SUB 0 T=
   c s" LEFT JOIN t.ol AS t1o ON t1o.id = t1.oid" STR:COUNT-SUB 1 T=
   s" a negated property set reads its lookup through a join" T-LABEL
   s" SELECT ?s WHERE { ?s !(<urn:x>) ?o }" LOOKUP-STORE al PAIR-SQL
   {: d:str :}
   d s" LEFT JOIN t.pl AS t1p ON t1p.id = t1.pid" STR:COUNT-SUB 1 T=
   d s" (t1p.label IN (" STR:COUNT-SUB 1 T=
   s" a rows branch reads its lookup by a scalar subquery" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?s . ?s <urn:e> ?o }" LOOKUP-ROWS-STORE
   al PAIR-SQL {: e:str :}
   e s" t.e1_rows AS u" STR:COUNT-SUB 1 T=
   e s" , (SELECT a.label FROM t.ol AS a WHERE a.id = u.oid)"
   STR:COUNT-SUB 2 T=
   e s" LEFT JOIN" STR:COUNT-SUB 0 T=
   s" two keys of one part on a kept row write a join each" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?l . ?s <urn:b> ?m }" LOOKUP-TWO-STORE
   al PAIR-SQL {: f:str :}
   f s" LEFT JOIN t.ol AS t1o ON t1o.id = t1.oid" STR:COUNT-SUB 1 T=
   f s" LEFT JOIN t.ol2 AS t1o2 ON t1o2.id = t1.oid2" STR:COUNT-SUB 1 T=
   f s" t1o.label AS v1, t1o2.label AS v2" STR:COUNT-SUB 1 T= ;

\ Sources of t.node by a unique subject: urn:name to its column name,
\ urn:label to its column label, `present` labelled.
: ROW-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:name\"}}, \"o\": {\"col\": \"name\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"present\": \"labelled\", \"indexed\": true}}]}" ;

\ `?x <urn:p> ?o0`, then n OPTIONALs, each inside the one before it, the
\ Kth `?oK <urn:p> ?oK+1`.
: CHAIN-QUERY ( n ^ALLOC:allocator -- str ) {: n:n al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { ?x <urn:p> ?o0" q VEC:APPEND
   n 0 ?do
      s"  OPTIONAL { ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  <urn:p> ?o" q VEC:APPEND  i 1+ FMT:INT$ q VEC:APPEND
   loop
   n 0 ?do s"  }" q VEC:APPEND loop  s"  }" q VEC:APPEND  q VEC:BYTES ;

\ An OPTIONAL's group opens no fence where it folds; a chain's steps join
\ the level that joins it, fenced past the window.
: TEST-NESTED-FENCES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a chain of OPTIONALs past the window joins its steps through fences"
   T-LABEL
   20 al CHAIN-QUERY STAR-STORE al PAIR-SQL {: a:str :}
   a s" LATERAL" STR:COUNT-SUB 4 T=
   s" OPTIONALs past the window in an unfolded OPTIONAL's group open no fence"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:name> ?s OPTIONAL { ?s <urn:name> ?n OPTIONAL { ?n <urn:label> ?a1 . ?a1 <urn:name> ?b1 } OPTIONAL { ?n <urn:label> ?a2 . ?a2 <urn:name> ?b2 } OPTIONAL { ?n <urn:label> ?a3 . ?a3 <urn:name> ?b3 } OPTIONAL { ?n <urn:label> ?a4 . ?a4 <urn:name> ?b4 } OPTIONAL { ?n <urn:label> ?a5 . ?a5 <urn:name> ?b5 } } }"
   ROW-STORE al PAIR-SQL {: b:str :}
   b s" LATERAL" STR:COUNT-SUB 0 T=
   b s" t8.name IS NOT NULL LEFT JOIN (t.node AS t9 CROSS JOIN t.node AS t10) ON t12.name = t9.id"
   STR:COUNT-SUB 1 T=
   s" a chain whose head passes the window joins its level through one fence"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:p0> ?o0 OPTIONAL { ?x <urn:q> ?y . ?y <urn:p1> ?a1 . ?y <urn:p2> ?a2 . ?y <urn:p3> ?a3 . ?y <urn:p4> ?a4 . ?y <urn:p5> ?a5 . ?y <urn:p6> ?a6 . ?y <urn:p7> ?a7 . ?y <urn:p8> ?a8 OPTIONAL { ?y <urn:r> ?z } } }"
   STAR-STORE al PAIR-SQL {: c:str :}
   c s" FROM (SELECT) AS" STR:COUNT-SUB 1 T=
   s" an OPTIONAL in an OPTIONAL's trail past the window opens no fence"
   T-LABEL
   s" SELECT * WHERE { ?y0 <urn:name> ?c0 . ?y1 <urn:name> ?c1 . ?y2 <urn:name> ?c2 . ?y3 <urn:name> ?c3 . ?y4 <urn:name> ?c4 . ?y5 <urn:name> ?c5 . ?y6 <urn:name> ?c6 . ?x <urn:name> ?n OPTIONAL { ?x <urn:label> ?l OPTIONAL { ?l <urn:name> ?m } } }"
   ROW-STORE al PAIR-SQL {: d:str :}
   d s" LATERAL" STR:COUNT-SUB 0 T= ;

\ A group of triples then OPTIONALs joins as one level, each part ON its
\ head bound; the labels name the chains that stay nested.
: TEST-CHAIN-LEVEL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" OPTIONALs nested 8 deep join as one level, each ON the one before bound"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?o0 OPTIONAL { ?s <urn:p> ?o1 OPTIONAL { ?s <urn:p> ?o2 OPTIONAL { ?s <urn:p> ?o3 OPTIONAL { ?s <urn:p> ?o4 OPTIONAL { ?s <urn:p> ?o5 OPTIONAL { ?s <urn:p> ?o6 OPTIONAL { ?s <urn:p> ?o7 OPTIONAL { ?s <urn:p> ?o8 } } } } } } } } }"
   STAR-STORE al PAIR-SQL {: a:str :}
   a s" LEFT JOIN (" STR:COUNT-SUB 0 T=
   a s" AND (t8.o IS NOT NULL) AND t7.o IS NOT NULL" STR:COUNT-SUB 1 T=
   s" a part reading a variable bound before the chain stays nested" T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?a OPTIONAL { ?a <urn:p> ?b OPTIONAL { ?b <urn:p> ?s } } }"
   STAR-STORE al PAIR-SQL s" LEFT JOIN (" STR:COUNT-SUB 1 T=
   s" so does W3C nested-opt-1" T-LABEL
   s" SELECT * WHERE { <urn:x1> <urn:p> ?v . OPTIONAL { <urn:x3> <urn:p> ?w . OPTIONAL { <urn:x2> <urn:p> ?v } } }"
   STAR-STORE al PAIR-SQL s" LEFT JOIN (" STR:COUNT-SUB 1 T=
   s" so does a chain's group with a FILTER of its own" T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?a OPTIONAL { ?a <urn:p> ?b OPTIONAL { ?b <urn:p> ?c } FILTER(?c != ?a) } }"
   STAR-STORE al PAIR-SQL s" LEFT JOIN (" STR:COUNT-SUB 1 T=
   s" so does a chain whose head is a source union" T-LABEL
   s" SELECT * WHERE { ?x <urn:a> ?y OPTIONAL { ?y <urn:a> ?z OPTIONAL { ?z <urn:z> ?w } } }"
   REVIEW-STORE al PAIR-SQL s" LEFT JOIN ((SELECT" STR:COUNT-SUB 1 T=
   s" a part's ON guards on its head's column, not one bound before" T-LABEL
   s" SELECT * WHERE { ?x <urn:p> ?o0 OPTIONAL { ?x <urn:q> ?y . ?y <urn:p1> ?a1 OPTIONAL { ?x <urn:r> ?z } } }"
   STAR-STORE al PAIR-SQL s" AND (t2.o IS NOT NULL) AND t1.o IS NOT NULL"
   STR:COUNT-SUB 1 T=
   s" a second part meets a variable the first binds maybe" T-LABEL
   s" SELECT * WHERE { ?x <urn:p> ?o0 OPTIONAL { ?x <urn:q> ?y . ?y <urn:p1> ?a1 OPTIONAL { ?y <urn:r> ?u } OPTIONAL { ?y <urn:r2> ?u } } }"
   STAR-STORE al PAIR-SQL {: u:str :}
   u s" ON t3.o = t6.v2 AND (t1.o IS NULL OR t1.o = t6.v4)" STR:COUNT-SUB 1 T=
   u s" COALESCE(t1.o,t6.v4) AS v4" STR:COUNT-SUB 1 T=
   s" an OPTIONAL after a chain whose step outgrows the scope meets ?y maybe"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:p> ?o0 OPTIONAL { ?x <urn:q> ?y . ?y <urn:p1> ?a1 OPTIONAL { ?y <urn:r> ?b . ?b <urn:s> ?c . ?c <urn:t> ?d . ?d <urn:w> ?f OPTIONAL { ?d <urn:u> ?e } } } OPTIONAL { ?x <urn:v> ?y } }"
   STAR-STORE al PAIR-SQL {: w:str :}
   w s" ON t10.v0 = t12.v0 AND (t10.v2 IS NULL OR t10.v2 = t12.v2)" STR:COUNT-SUB 1 T=
   w s" COALESCE(t10.v2,t12.v2) AS v2" STR:COUNT-SUB 1 T=
   s" an EXISTS's chain whose head reads only substituted names stays nested"
   T-LABEL
   s" SELECT * WHERE { ?a <urn:p> ?x FILTER EXISTS { ?a <urn:q> ?o OPTIONAL { ?a <urn:r> ?x OPTIONAL { ?a <urn:s> ?y } } FILTER(!bound(?y)) } }"
   STAR-STORE al PAIR-SQL s" LEFT JOIN (" STR:COUNT-SUB 1 T= ;

\ An OPTIONAL holding a grouped sub-SELECT past the window joins its level:
\ a fence's lateral would group again for each row.
: TEST-SUBQUERY-OPTIONAL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a grouped sub-SELECT OPTIONAL past the window joins its level" T-LABEL
   s" SELECT * WHERE { ?x <urn:p0> ?o0 OPTIONAL { ?x <urn:p1> ?o1 } OPTIONAL { ?x <urn:p2> ?o2 } OPTIONAL { ?x <urn:p3> ?o3 } OPTIONAL { ?x <urn:p4> ?o4 } OPTIONAL { ?x <urn:p5> ?o5 } OPTIONAL { ?x <urn:p6> ?o6 } OPTIONAL { ?x <urn:p7> ?o7 } OPTIONAL { { SELECT ?x (COUNT(?y) AS ?n) WHERE { ?x <urn:q> ?y } GROUP BY ?x } } }"
   STAR-STORE al PAIR-SQL {: a:str :}
   a s" LATERAL" STR:COUNT-SUB 0 T=
   a s" t7.o IS NOT NULL LEFT JOIN (SELECT t10.v9 AS v0, (t10.a0) AS v12 FROM (SELECT t9.s AS v9,"
   STR:COUNT-SUB 1 T= ;

\ An OPTIONAL holding a VALUES list, a path whose CTE the statement holds or
\ a UNION, past the window, joins its level: a fence's lateral would scan it
\ whole, or run each branch, for each row.
: TEST-WHOLE-OPTIONAL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a VALUES OPTIONAL past the window joins its level" T-LABEL
   s" SELECT * WHERE { ?x <urn:p0> ?o0 OPTIONAL { ?x <urn:p1> ?o1 } OPTIONAL { ?x <urn:p2> ?o2 } OPTIONAL { ?x <urn:p3> ?o3 } OPTIONAL { ?x <urn:p4> ?o4 } OPTIONAL { ?x <urn:p5> ?o5 } OPTIONAL { ?x <urn:p6> ?o6 } OPTIONAL { ?x <urn:p7> ?o7 } OPTIONAL { VALUES (?x ?k) { (<urn:a> 1) (<urn:b> 2) } } }"
   STAR-STORE al PAIR-SQL {: a:str :}
   a s" FROM (SELECT) AS" STR:COUNT-SUB 0 T=
   a s" t7.o IS NOT NULL LEFT JOIN (SELECT * FROM (VALUES ($8,$9),($10,$11)) AS d(v0,v9)) AS t8 ON"
   STR:COUNT-SUB 1 T=
   s" a statement-level path OPTIONAL past the window joins its level" T-LABEL
   s" SELECT * WHERE { ?x <urn:p0> ?o0 OPTIONAL { ?x <urn:p1> ?o1 } OPTIONAL { ?x <urn:p2> ?o2 } OPTIONAL { ?x <urn:p3> ?o3 } OPTIONAL { ?x <urn:p4> ?o4 } OPTIONAL { ?x <urn:p5> ?o5 } OPTIONAL { ?x <urn:p6> ?o6 } OPTIONAL { ?x <urn:p7> ?o7 } OPTIONAL { ?x <urn:q>+ ?w } }"
   STAR-STORE al PAIR-SQL {: b:str :}
   b s" FROM (SELECT) AS" STR:COUNT-SUB 0 T=
   b s" t7.o IS NOT NULL LEFT JOIN (SELECT k AS v0,e AS v11 FROM t8w) AS t10 ON"
   STR:COUNT-SUB 1 T=
   s" an OPTIONAL holding a UNION beside a triple past the window joins its level" T-LABEL
   s" SELECT * WHERE { ?x <urn:b> ?y OPTIONAL { ?x <urn:a> ?a1 FILTER(?a1 = <urn:n:11>) } OPTIONAL { ?x <urn:a> ?a2 FILTER(?a2 = <urn:n:12>) } OPTIONAL { ?x <urn:a> ?a3 FILTER(?a3 = <urn:n:13>) } OPTIONAL { ?x <urn:a> ?a4 FILTER(?a4 = <urn:n:14>) } OPTIONAL { ?x <urn:a> ?a5 FILTER(?a5 = <urn:n:15>) } OPTIONAL { ?x <urn:a> ?a6 FILTER(?a6 = <urn:n:16>) } OPTIONAL { ?x <urn:a> ?a7 FILTER(?a7 = <urn:n:17>) }  OPTIONAL { ?x <urn:a> ?m { ?m <urn:a> ?u FILTER(?u != <urn:n:1>) } UNION { ?u <urn:a> ?m FILTER(?u != <urn:n:2>) } } }"
   STAR-STORE al PAIR-SQL {: c:str :}
   c s" FROM (SELECT) AS" STR:COUNT-SUB 0 T=
   s" an OPTIONAL holding a UNION after a fence opened joins its level, not the fence" T-LABEL
   s" SELECT * WHERE { ?x <urn:b> ?y OPTIONAL { ?x <urn:a> ?a1 FILTER(?a1 = <urn:n:11>) } OPTIONAL { ?x <urn:a> ?a2 FILTER(?a2 = <urn:n:12>) } OPTIONAL { ?x <urn:a> ?a3 FILTER(?a3 = <urn:n:13>) } OPTIONAL { ?x <urn:a> ?a4 FILTER(?a4 = <urn:n:14>) } OPTIONAL { ?x <urn:a> ?a5 FILTER(?a5 = <urn:n:15>) } OPTIONAL { ?x <urn:a> ?a6 FILTER(?a6 = <urn:n:16>) } OPTIONAL { ?x <urn:a> ?a7 FILTER(?a7 = <urn:n:17>) } OPTIONAL { ?x <urn:c> ?z } OPTIONAL { ?x <urn:a> ?m { ?m <urn:a> ?u FILTER(?u != <urn:n:1>) } UNION { ?u <urn:a> ?m FILTER(?u != <urn:n:2>) } } }"
   STAR-STORE al PAIR-SQL {: d:str :}
   d s" FROM (SELECT) AS t18 LEFT JOIN t.f AS t8 ON"
   STR:COUNT-SUB 1 T=
   d s" t8.o IS NOT NULL OFFSET 0) AS t19 LEFT JOIN (SELECT t13.*"
   STR:COUNT-SUB 1 T= ;

\ By a unique subject: urn:a of t.f, o t.ol's label by oid; urn:t and urn:na
\ of k.n, urn:na's o t.al's a by aid.
: KEPT-LOOKUP-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"name\": {\"in\": \"k.name\", \"out\": \"k.name_term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}, {\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:t\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"name\", \"indexed\": true}}, {\"from\": \"k.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:na\"}}, \"o\": {\"col\": \"a\", \"shape\": \"name\", \"key\": {\"col\": \"aid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.al\", \"on\": \"id\"}}, \"indexed\": true}}]}" ;

\ A `lookup` a fence joins on r's kept row is the fence's alone: <urn:x>'s
\ row and seven subjects make eight; past the OPTIONAL <urn:x>'s urn:na for
\ ?c1 opens a fence joining t.al, and for ?c0, which then brings no table to
\ the fence, joins the fence, not r.
: TEST-FENCE-KEYS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a lookup a fence joins on a kept row is read in the fence alone" T-LABEL
   s" SELECT * WHERE { <urn:x> <urn:t> ?k . ?y0 <urn:t> ?c0 . ?y1 <urn:t> ?c1 . ?y2 <urn:t> ?c2 . ?y3 <urn:t> ?c3 . ?y4 <urn:t> ?c4 . ?y5 <urn:t> ?c5 . ?y6 <urn:t> ?c6 OPTIONAL { ?y0 <urn:t> ?z } <urn:x> <urn:na> ?c1 . <urn:x> <urn:na> ?c0 }"
   KEPT-LOOKUP-STORE al PAIR-SQL {: a:str :}
   a s" t1o." STR:COUNT-SUB 3 T=
   a s" CROSS JOIN LATERAL (SELECT FROM t.al AS t1o WHERE t1o.id = t9.c1 AND t9.v4 = t1o.a AND t9.v2 = t1o.a OFFSET 0) AS t10 WHERE"
   STR:COUNT-SUB 1 T= ;

\ Which OPTIONALs of one triple read their object from the row the group
\ reads, and which join a copy of it.
: TEST-ROW-OPTIONAL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   \ The FILTER reads ?l's key from the lookup: the row's key may hold a key
   \ where the lookup has no value.
   s" an OPTIONAL of a keyed column reads the row and its lookup's own join"
   T-LABEL
   s" SELECT ?s ?l WHERE { ?s <urn:b> ?m OPTIONAL { ?s <urn:a> ?l } FILTER(?l != <urn:x>) }"
   LOOKUP-TWO-STORE s\" {\"k\":{\"urn:x\":\"{1}\"}}" al PAIR-KEYED-SQL
   {: k:str :}
   k s" t.f AS" STR:COUNT-SUB 1 T=
   k s"  LEFT JOIN t.ol AS t1o2 ON t1o2.id = t1.oid AND t1o2.label IS NOT NULL"
   STR:COUNT-SUB 1 T=
   k s" (NOT (t1o2.id = (E'{1}'::bigint[])[1]))" STR:COUNT-SUB 1 T=
   s" an OPTIONAL of a present column reads the row's column alone" T-LABEL
   s" SELECT ?s ?l WHERE { ?s <urn:name> ?n OPTIONAL { ?s <urn:label> ?l } }"
   ROW-STORE al PAIR-SQL {: p:str :}
   p s" t.node AS" STR:COUNT-SUB 1 T=  p s" labelled" STR:COUNT-SUB 0 T=
   s" an OPTIONAL whose object an outer EXISTS binds keeps its LEFT JOIN"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:label> ?l FILTER EXISTS { ?s <urn:name> ?n OPTIONAL { ?s <urn:label> ?l } } }"
   ROW-STORE al PAIR-SQL s" EXISTS (" TEXT-AFTER
   s"  LEFT JOIN " STR:COUNT-SUB 1 T=
   s" two OPTIONALs of one row share its LEFT JOIN, with one between them"
   T-LABEL
   s" SELECT ?s ?n ?l WHERE { ?x <urn:name> ?s OPTIONAL { ?s <urn:name> ?n } OPTIONAL { ?n <urn:name> ?m } OPTIONAL { ?s <urn:label> ?l } }"
   ROW-STORE al PAIR-SQL {: t:str :}
   t s"  LEFT JOIN " STR:COUNT-SUB 2 T=  t s" labelled" STR:COUNT-SUB 0 T=
   s" two OPTIONALs after the slice share it there" T-LABEL
   s" SELECT ?s ?n ?l WHERE { ?x <urn:name> ?s OPTIONAL { ?s <urn:name> ?n } OPTIONAL { ?s <urn:label> ?l } } LIMIT 5"
   ROW-STORE al PAIR-SQL {: u:str :}
   u s"  LEFT JOIN " STR:COUNT-SUB 1 T=
   u s"  LIMIT " TEXT-AFTER s"  LEFT JOIN " STR:COUNT-SUB 1 T=
   s" one whose variable an OPTIONAL between binds shares no row: the first joins after the slice with its value test"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:name> ?s OPTIONAL { ?s <urn:label> ?c } OPTIONAL { ?x <urn:label> ?a } OPTIONAL { ?s <urn:name> ?a } } LIMIT 5"
   ROW-STORE al PAIR-SQL s"  LIMIT " TEXT-AFTER
   s" labelled" STR:COUNT-SUB 1 T=
   s" one read before the slice brings the other's row with it" T-LABEL
   s" SELECT ?s ?n ?l WHERE { ?x <urn:name> ?s OPTIONAL { ?s <urn:name> ?n } OPTIONAL { ?s <urn:label> ?l } } ORDER BY ?l LIMIT 5"
   ROW-STORE al PAIR-SQL s"  LEFT JOIN " STR:COUNT-SUB 1 T=
   \ ?a's key outlives the region the inner OPTIONAL folds in.
   s" a FILTER after a nested OPTIONAL reads ?a's key from its lookup's join"
   T-LABEL
   s" SELECT * WHERE { ?y <urn:a> ?c OPTIONAL { ?y <urn:t> ?k OPTIONAL { ?y <urn:na> ?a } } FILTER(?a != <urn:x>) }"
   KEPT-LOOKUP-STORE s\" {\"k\":{\"urn:x\":\"{1}\"}}" al PAIR-KEYED-SQL
   s" (NOT (t1o.id = (E'{1}'::bigint[])[1]))" STR:COUNT-SUB 1 T=
   s" an OPTIONAL's own lookup join is written only where ?a is read" T-LABEL
   s" SELECT ?y WHERE { ?y <urn:t> ?k OPTIONAL { ?y <urn:na> ?a } }"
   KEPT-LOOKUP-STORE al PAIR-SQL s" t.al" STR:COUNT-SUB 0 T=
   s" SELECT ?y ?a WHERE { ?y <urn:t> ?k OPTIONAL { ?y <urn:na> ?a } }"
   KEPT-LOOKUP-STORE al PAIR-SQL s" t.al" STR:COUNT-SUB 1 T= ;

\ Two OPTIONALs share a row the bindings so far do not read: the first, of a
\ `lookup` slot, joins the row ON its subject, then the lookup's own join.
: TEST-ROW-STEP-LOOKUP ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL of an unread row's lookup slot joins the row, then the lookup"
   T-LABEL
   s" SELECT * WHERE { ?y <urn:a> ?c OPTIONAL { ?y <urn:na> ?a } OPTIONAL { ?y <urn:t> ?k } }"
   KEPT-LOOKUP-STORE al PAIR-SQL {: q:str :}
   q s"  LEFT JOIN k.n AS t2 ON t1.s = t2.id LEFT JOIN t.al AS t2o ON t2o.id = t2.aid AND t2o.a IS NOT NULL"
   STR:COUNT-SUB 1 T=
   q s" k.n AS" STR:COUNT-SUB 1 T= ;

\ ROW-STORE with label a text column.
: TEXT-ROW-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al 0 [type] u8 VEC:NEW {: b:^ :}
   ROW-STORE s\" {\"col\": \"label\", \"shape\": \"id\""
   s\" {\"col\": \"label\", \"shape\": \"str\""
   a PAIR-REPLACE
   a VEC:BYTES s\" \"holds\": \"uri\"}}"
   s\" \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}}"
   b PAIR-REPLACE b VEC:BYTES ;

\ Which FILTERs that test the present label by a pattern read it.
: TEST-ROW-PATTERN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a LIKE of the column reads it" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:label> ?l FILTER(CONTAINS(?l, \"4x4\")) }"
   al TEXT-ROW-STORE al PAIR-SQL {: a:str :}
   a s"  LIKE " STR:COUNT-SUB 1 T=  a s" labelled" STR:COUNT-SUB 0 T=
   s" an OR whose arms each test the column by a pattern reads it" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:label> ?l FILTER((CONTAINS(?l, \"a\") && ?s != <urn:x>) || (REGEX(?l, \"^b\") && ?s != <urn:y>)) }"
   al TEXT-ROW-STORE al PAIR-SQL {: b:str :}
   b s"  ~ " STR:COUNT-SUB 1 T=  b s" labelled" STR:COUNT-SUB 0 T=
   s" an OR with an arm that does not read the column tests it" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:label> ?l FILTER(CONTAINS(?l, \"a\") || ?s = <urn:x>) }"
   al TEXT-ROW-STORE al PAIR-SQL {: c:str :}
   c s"  LIKE " STR:COUNT-SUB 1 T=  c s" labelled" STR:COUNT-SUB 1 T=
   s" a LIKE of the column's LCASE tests it" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:label> ?l FILTER(CONTAINS(LCASE(?l), \"a\")) }"
   al TEXT-ROW-STORE al PAIR-SQL {: d:str :}
   d s" (upper(lower(" STR:COUNT-SUB 1 T=  d s" labelled" STR:COUNT-SUB 1 T=
   s" a strpos of the column and a native text variable reads it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:label> ?l BIND(STR(?s) AS ?m) FILTER(CONTAINS(?l, ?m)) }"
   al TEXT-ROW-STORE al PAIR-SQL {: e:str :}
   e s" (strpos(" STR:COUNT-SUB 1 T=  e s" labelled" STR:COUNT-SUB 0 T=
   s" an OPTIONAL's pattern test of an outer column keeps the outer test"
   T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:label> ?l OPTIONAL { ?s <urn:label> ?m FILTER(CONTAINS(?l, \"a\")) } }"
   al TEXT-ROW-STORE al PAIR-SQL {: g:str :}
   g s"  LIKE " STR:COUNT-SUB 1 T=
   g s"  WHERE " TEXT-AFTER s" labelled" STR:COUNT-SUB 1 T= ;

\ Sources of t.f: urn:a to its column label, urn:b to the label of t.ol's
\ row whose id is oid, and a predicate the label of t.pl's row by pid.
: LABEL-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.ol\", \"on\": \"id\"}}, \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"pid\", \"set\": \"k\", \"lookup\": {\"from\": \"t.pl\", \"on\": \"id\"}}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ LOOKUP-STORE with `present` has_p on its p slot.
: LOOKUP-PRESENT-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   LOOKUP-STORE s\" \"shape\": \"id\", \"key\": {\"col\": \"pid\""
   s\" \"shape\": \"id\", \"present\": \"has_p\", \"key\": {\"col\": \"pid\""
   a PAIR-REPLACE a VEC:BYTES ;

: TEST-LOOKUP-PRESENT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a lookup slot's present column tests that it holds a value" T-LABEL
   s" SELECT ?s ?p WHERE { ?s ?p ?o }" al LOOKUP-PRESENT-STORE
   al PAIR-SQL {: a:str :}
   a s" t1.has_p" STR:COUNT-SUB 1 T=
   a s" t1p.label IS NOT NULL" STR:COUNT-SUB 0 T= ;

\ A walk's node CTE keeps a lookup column apart from a column of `from` of
\ its name, in its reads and in their IS NOT NULL tests.
: TEST-LOOKUP-WALK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk's nodes read a lookup column and a column of its name" T-LABEL
   s" SELECT * WHERE { ?x <urn:a>* ?y }" LABEL-STORE al PAIR-SQL {: a:str :}
   a s" SELECT u.label " STR:COUNT-SUB 1 T=
   a s" SELECT uo.label " STR:COUNT-SUB 1 T=
   s" a walk's nodes keep the subjects of rows a lookup tests" T-LABEL
   a s" SELECT u.s " STR:COUNT-SUB 3 T= ;

\ Sources: urn:a from a head, urn:b of `rows` from a head, urn:c from the name
\ t.g with a lookup from a head, urn:d from a call of a string literal.
: HEADS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"k\": \"bigint[]\"}, \"sources\": [{\"from\": \"(SELECT * FROM t.f)\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"(SELECT * FROM t.r)\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.g\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"key\": {\"col\": \"oid\", \"set\": \"k\", \"lookup\": {\"from\": \"(SELECT id, label FROM t.l)\", \"on\": \"id\"}}, \"indexed\": true}}, {\"from\": \"t.fn('x')\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;


\ The offset of F's head `tK AS NOT MATERIALIZED (SELECT * FROM F)`, which
\ the statement holds once, and its name tK, after `WITH ` or `,`.
: HEAD-OF ( str str ^ALLOC:allocator -- n str )
   {: sql:str f:str al:^ :}
   al VEC:NEW-BYTES {: h:^ :}
   s"  AS NOT MATERIALIZED (SELECT * FROM " h VEC:APPEND  f h VEC:APPEND
   s" )" h VEC:APPEND
   sql h VEC:BYTES STR:COUNT-SUB 1 T=
   sql h VEC:BYTES AT-OF {: at:n :}
   at begin dup 0 > if sql over 1- BYTE-AT dup [char] , <> swap 32 <> and
   else false then while 1- repeat {: from:n :}
   from sql from at from - STR:SLICE ;

\ How many FROM items read the name: `FROM name AS ` or `JOIN name AS `.
: READS-OF ( str str ^ALLOC:allocator -- n )
   {: sql:str name:str al:^ :}
   al VEC:NEW-BYTES {: f:^ :}  al VEC:NEW-BYTES {: j:^ :}
   s" FROM " f VEC:APPEND name f VEC:APPEND s"  AS " f VEC:APPEND
   s" JOIN " j VEC:APPEND name j VEC:APPEND s"  AS " j VEC:APPEND
   sql f VEC:BYTES STR:COUNT-SUB sql j VEC:BYTES STR:COUNT-SUB + ;

: TEST-WRITTEN-ONCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" each read of a written-once FROM item names its head" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?x . ?x <urn:a> ?y . ?y <urn:b> ?z . ?z <urn:c> ?w . ?w <urn:d> ?v }"
   HEADS-STORE al PAIR-SQL {: sql:str :}
   sql s" (SELECT * FROM t.f)" al HEAD-OF nip sql swap al READS-OF 2 T=
   sql s" (SELECT * FROM t.r)" al HEAD-OF nip sql swap al READS-OF 1 T=
   sql s" (SELECT id, label FROM t.l)" al HEAD-OF nip sql swap al READS-OF
   1 T=
   s" a name and a call of literals are written where they are read" T-LABEL
   sql s" JOIN t.g AS " STR:COUNT-SUB 1 T=
   sql s" JOIN t.fn('x') AS " STR:COUNT-SUB 1 T=
   sql s" NOT MATERIALIZED (SELECT * FROM t." STR:COUNT-SUB 0 T=
   s" the heads come ahead of every other WITH entry" T-LABEL
   s" SELECT * WHERE { ?s <urn:d> ?n OPTIONAL { ?s ?p ?l } } LIMIT 3"
   HEADS-STORE al PAIR-SQL {: opt:str :}
   opt s" WITH " STR:STARTS-WITH? TTRUE
   opt s"  AS MATERIALIZED (" AT-OF {: other:n :}
   other opt STR:LEN < TTRUE
   opt s" (SELECT * FROM t.f)" al HEAD-OF drop other < TTRUE
   opt s" (SELECT * FROM t.r)" al HEAD-OF drop other < TTRUE
   opt s" (SELECT id, label FROM t.l)" al HEAD-OF drop other < TTRUE ;

: TEST-WALK-UNREAD-HEAD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk names no head for a lookup it does not read" T-LABEL
   al VEC:NEW-BYTES {: other:^ :}  al VEC:NEW-BYTES {: named:^ :}
   HEADS-STORE s\" \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}"
   s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}"
   other PAIR-REPLACE
   other VEC:BYTES s" (SELECT id, label FROM t.l)" s" t.l" named PAIR-REPLACE
   s" SELECT * WHERE { ?x <urn:d>* ?y }" {: q:str :}
   q named VEC:BYTES al PAIR-SQL  q other VEC:BYTES al PAIR-SQL  T$= ;

\ Sources: urn:a to column o, urn:b to `cols` o_text and o_name, all of
\ shape str, and predicate column p to column v.
: DIGEST-BASE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.one\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"str\", \"indexed\": true}}, {\"from\": \"t.many\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"cols\": [{\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}, {\"col\": \"o_name\", \"shape\": \"str\", \"indexed\": true}]}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}, \"o\": {\"col\": \"v\", \"shape\": \"str\", \"indexed\": true}}]}" ;

\ DIGEST-BASE with `digest` md5 on o, o_text and p.
: DIGEST-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al 0 [type] u8 VEC:NEW {: b:^ :}
   al 0 [type] u8 VEC:NEW {: c:^ :}
   DIGEST-BASE s\" {\"col\": \"o\", \"shape\": \"str\", \"indexed\": true}"
   s\" {\"col\": \"o\", \"shape\": \"str\", \"digest\": \"md5\", \"indexed\": true}" a PAIR-REPLACE
   a VEC:BYTES s\" {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}"
   s\" {\"col\": \"o_text\", \"shape\": \"str\", \"digest\": \"md5\", \"indexed\": true}" b PAIR-REPLACE
   b VEC:BYTES s\" {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}"
   s\" {\"col\": \"p\", \"shape\": \"id\", \"digest\": \"md5\", \"indexed\": true}" c PAIR-REPLACE c VEC:BYTES ;

: TEST-DIGEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al DIGEST-STORE {: dg:str :}
   s\" SELECT ?s WHERE { ?s <urn:a> \"x\" }" {: qa:str :}
   s\" SELECT ?s WHERE { ?s <urn:b> \"x\" }" {: qb:str :}
   s" a column with a digest compares the constant through it too" T-LABEL
   qa dg al PAIR-SQL
   s" u.o = t.txt($1) AND md5(u.o) = md5(t.txt($1)) AND " STR:COUNT-SUB 1 T=
   s" a column of cols compares through its own digest, if any" T-LABEL
   qb dg al PAIR-SQL
   s" ((u.o_text = t.txt($1) AND md5(u.o_text) = md5(t.txt($1))) OR (u.o_name = t.txt($1)))"
   STR:COUNT-SUB 1 T=
   s" without a digest a column compares the constant alone" T-LABEL
   qa DIGEST-BASE al PAIR-SQL s" md5(" STR:COUNT-SUB 0 T=
   qb DIGEST-BASE al PAIR-SQL s" md5(" STR:COUNT-SUB 0 T=
   s" a negated property set's column compares without its digest" T-LABEL
   s" SELECT ?s ?o WHERE { ?s !<urn:z> ?o }" {: qn:str :}
   qn dg al PAIR-SQL qn DIGEST-BASE al PAIR-SQL T$=
   s" an IN list a member's key fits compares no member through a digest"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: w:^ :}
   IN-STORE s\" \"key\": {\"col\": \"w\""
   s\" \"digest\": \"md5\", \"key\": {\"col\": \"w\"" w PAIR-REPLACE
   s\" SELECT ?s WHERE { ?s <urn:word> ?o FILTER(?o IN (\"x\", \"y\"@en)) }"
   w VEC:BYTES IN-KEYS al PAIR-KEYED-SQL s" md5(" STR:COUNT-SUB 0 T= ;

\ DIGEST-STORE with digest d on t.facts' column v, so urn:a's object reads
\ t.one's md5 column and v.
: UNION-DIGEST-STORE ( str ^ALLOC:allocator -- str ) {: d:str al:^ :}
   al 0 [type] u8 VEC:NEW {: to:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s\" {\"col\": \"v\", \"shape\": \"str\", \"digest\": \"" to VEC:APPEND
   d to VEC:APPEND s\" \", \"indexed\": true}" to VEC:APPEND
   al DIGEST-STORE s\" {\"col\": \"v\", \"shape\": \"str\", \"indexed\": true}" to VEC:BYTES
   out PAIR-REPLACE out VEC:BYTES ;

: TEST-UNION-DIGEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = \"x\") }" {: q:str :}
   s" a column of sources sharing a digest compares the constant through it"
   T-LABEL
   q s" md5" al UNION-DIGEST-STORE al PAIR-SQL
   s" WHERE t1.v1 = t.txt($2) AND md5(t1.v1) = md5(t.txt($2))) "
   STR:COUNT-SUB 1 T=
   s" a column of sources whose digests differ compares the constant alone"
   T-LABEL
   q s" sha256" al UNION-DIGEST-STORE al PAIR-SQL {: got:str :}
   got s" WHERE t1.v1 = t.txt($2)) " STR:COUNT-SUB 1 T=
   got s" md5(t1." STR:COUNT-SUB 0 T= ;

\ DIGEST-STORE with t.facts' predicate the term urn:f, so urn:a reads
\ t.one alone.
: DIGEST-ONE-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al DIGEST-STORE s\" {\"col\": \"p\", \"shape\": \"id\", \"digest\": \"md5\", \"indexed\": true}"
   s\" {\"term\": {\"type\": \"uri\", \"value\": \"urn:f\"}}" a PAIR-REPLACE
   a VEC:BYTES ;

\ DIGEST-ONE-STORE with shape str of type text, and urn:n to t.nums'
\ column n, with digest hash_numeric, of shape num, numbers of type numeric.
: TYPED-DIGEST-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al 0 [type] u8 VEC:NEW {: b:^ :}
   al 0 [type] u8 VEC:NEW {: c:^ :}
   al DIGEST-ONE-STORE s\" #string\"]}" s\" #string\"], \"type\": \"text\"}"
   a PAIR-REPLACE
   a VEC:BYTES s\" \"shapes\": {"
   s\" \"shapes\": {\"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\"}, "
   b PAIR-REPLACE
   b VEC:BYTES s\" \"sources\": ["
   s\" \"sources\": [{\"from\": \"t.nums\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:n\"}}, \"o\": {\"col\": \"n\", \"shape\": \"num\", \"digest\": \"hash_numeric\", \"indexed\": true}}, "
   c PAIR-REPLACE c VEC:BYTES ;

\ The corpus store with f.a's object column met through its md5 digest.
: DIGEST-CORPUS-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: st:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   st VEC:BYTES
   s\" \"from\": \"f.a\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}"
   s\" \"from\": \"f.a\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true, \"digest\": \"md5\"}"
   out PAIR-REPLACE out VEC:BYTES ;

\ An index on a digest serves a generic substitution's link through it: a NOT
\ EXISTS reads f.a by the outer ?x first, not f.b whole.
: TEST-DIGEST-SERVED-LINK ( ^ARENA:arena -- ) {: arena:^ :}
   s" a digest's index serves an outer link" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al DIGEST-CORPUS-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s\" SELECT * WHERE { { ?x <urn:b> ?y } UNION { VALUES ?x { \"lit\" } } FILTER NOT EXISTS { ?z <urn:b> ?w . ?z <urn:a> ?x . } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" FROM f.a AS u WHERE u.o = f.id(" STR:COUNT-SUB 1 T=
   text s" FROM f.b AS u WHERE u.s = " STR:COUNT-SUB 1 T= ;

\ The corpus store with f.e's object columns indexed.
: COLUMNS-CORPUS-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: st:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s" test/sparql/corpus/store.json" st FS:READ-FILE+ TTRUE
   st VEC:BYTES
   s\" \"o\": {\"cols\": [{\"col\": \"oi\", \"shape\": \"id\"}, {\"col\": \"onum\", \"shape\": \"num\"}]}"
   s\" \"o\": {\"cols\": [{\"col\": \"oi\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"onum\", \"shape\": \"num\", \"indexed\": true}]}"
   out PAIR-REPLACE out VEC:BYTES ;

\ Indexed columns serve no generic substitution's link, which meets them by
\ COALESCE: a kept EXISTS reads f.e by its subject, not first by the outer ?s.
: TEST-COLUMNS-UNSERVED-LINK ( ^ARENA:arena -- ) {: arena:^ :}
   s" indexed columns serve no generic outer link" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al COLUMNS-CORPUS-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s\" SELECT * WHERE { { ?s <urn:a> ?o } UNION { VALUES ?s { \"lit\" } } FILTER EXISTS { ?v8 <urn:e> ?s . ?v8 <urn:b> <urn:n:1486> } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" FROM f.e AS u WHERE u.s =" STR:COUNT-SUB 1 T=
   text s" FROM f.e AS u WHERE COALESCE(" STR:COUNT-SUB 0 T= ;

\ head, k repeats of item, then tail.
: HEAVY-REPEATED ( ^VEC:vector<u8> n str str str -- )
   {: q:^ k:n head:str item:str tail:str :}
   head q VEC:APPEND  q item k HEAVY-REPEAT  tail q VEC:APPEND ;

: HEAVY-IN-ONES ( ^VEC:vector<u8> n -- )
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n IN (1" s" ,1" s" )) }"
   HEAVY-REPEATED ;

: HEAVY-EQUAL-ONES ( ^VEC:vector<u8> n -- )
   s" SELECT ?s WHERE{?s<urn:n>?n FILTER(?n=1" s" &&?n=1" s" )}"
   HEAVY-REPEATED ;

: HEAVY-EQUAL-EMPTY ( ^VEC:vector<u8> n -- )
   s\" SELECT ?s WHERE{?s<urn:a>?o FILTER(?o=\"\"" s\" &&?o=\"\""
   s" )}" HEAVY-REPEATED ;

: HEAVY-IN-EMPTY ( ^VEC:vector<u8> n -- )
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o IN (\"\"" s\" ,\"\""
   s" )) }" HEAVY-REPEATED ;

\ An OPTIONAL's BIND of no copy is a column of a lateral table on the
\ group's FROM, so a FILTER after the OPTIONAL reads it strictly.
: TEST-OPTIONAL-BIND ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL's BIND is a lateral column" T-LABEL
   s\" SELECT ?s WHERE { ?t <urn:a> ?u OPTIONAL { ?s <urn:a> ?o BIND(STR(?o) AS ?k) } FILTER(?k = \"x\") }"
   al DIGEST-STORE al PAIR-SQL {: sql:str :}
   sql s" AS t1 CROSS JOIN LATERAL (SELECT (sparql.str(t.txt_term(t1.v3))) AS v4) AS t2) ON true WHERE sparql.equal(t2.v4,$2)"
   STR:COUNT-SUB 1 T=
   sql s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" an OPTIONAL's evaluated BIND is read where it is" T-LABEL
   s\" SELECT ?t ?r WHERE { ?t <urn:a> ?u OPTIONAL { ?s <urn:a> ?o BIND(REPLACE(?o, \"a\", \"b\") AS ?r) } }"
   al DIGEST-STORE al PAIR-SQL s" CROSS JOIN LATERAL" STR:COUNT-SUB 1 T= ;

\ A constant met through a column's digest, of each lowered and unlowered
\ form, IN and `=`.
: TEST-DIGEST-HEAVY ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al TYPED-DIGEST-STORE s" {}" arena SCOPED-READ {: typed:^ :}
   al DIGEST-ONE-STORE s" {}" arena SCOPED-READ {: one:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   8166 s" typed digest in" typed q sql [: HEAVY-IN-ONES ;] HEAVY-ACCEPTED
   2723 s" typed digest equals" typed q sql [: HEAVY-EQUAL-ONES ;]
   HEAVY-ACCEPTED
   2334 s" digest equals" one q sql [: HEAVY-EQUAL-EMPTY ;] HEAVY-ACCEPTED
   5444 s" digest in" one q sql [: HEAVY-IN-EMPTY ;] HEAVY-ACCEPTED ;

\ The store text with one more source, of graph urn:zen:offer, whose objects
\ are seven columns, each of a shape of its own.
: OFFER-STORE ( str ^ALLOC:allocator -- str ) {: store:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   store s\" \"sources\": ["
   s\" \"sources\": [{\"rows\": {\"from\": \"knowledge.sparql_said_rows('{1}'::integer[], '{2,3,4,5}'::bigint[])\", \"where\": \"offer_ok\", \"scope\": \"scope\"}, \"graph\": {\"type\": \"uri\", \"value\": \"urn:zen:offer\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"label\", \"shape\": \"name\", \"notnull\": true, \"key\": {\"col\": \"p\", \"set\": \"predicates\", \"lookup\": {\"on\": \"id\", \"from\": \"(SELECT id, label FROM knowledge.node WHERE base = ANY('{1}'::integer[]) AND kind IN ('zen:predicate','zen:label'))\"}}, \"indexed\": true}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"string\", \"indexed\": true}, {\"col\": \"o_number\", \"shape\": \"number\", \"indexed\": true}, {\"col\": \"o_bool\", \"shape\": \"boolean\", \"indexed\": true}, {\"col\": \"o_date\", \"shape\": \"date\", \"indexed\": true}, {\"col\": \"o_instant\", \"shape\": \"instant\", \"indexed\": true}, {\"col\": \"o_json\", \"shape\": \"json\", \"indexed\": true}], \"notnull\": true}}, "
   out PAIR-REPLACE out VEC:BYTES ;

: HEAVY-GRAPH-COUNT ( ^VEC:vector<u8> n -- )
   s" SELECT ?p(COUNT(?o)AS ?n)WHERE{{GRAPH<urn:zen:offer>{?s?p?o}}"
   s" UNION{GRAPH<urn:zen:offer>{?s?p?o}}" s" }GROUP BY ?p" HEAVY-REPEATED ;

\ After 41 branches, k unions, each in a nested group in the one before it.
: HEAVY-UNION-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" PREFIX y:<zen:>SELECT * WHERE{" q VEC:APPEND
   q s" {?s y:of ?o}UNION" 40 HEAVY-REPEAT
   q k s" {?s y:of ?o}" s" ?s y:of ?o.{{?s y:of ?o}UNION{" s" ?s y:of ?o"
   HEAVY-REPEATED
   q s" }FILTER(?s!=0)}" k HEAVY-REPEAT  s" }" q VEC:APPEND ;

\ A union in a nested group, whose frame lends its region to each branch.
: HEAVY-FRAMED-UNION ( ^VEC:vector<u8> n -- )
   s" SELECT * WHERE{?s<urn:zen:base>?b.{{?s<urn:zen:of>?o}"
   s" UNION{?s<urn:zen:of>?o}" s" FILTER(?s!=5)}}" HEAVY-REPEATED ;

\ A union branch costs a compile only what its relation keeps.
: TEST-UNION-HEAVY ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES al OFFER-STORE kf VEC:BYTES arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   251 s" graph count" store q sql [: HEAVY-GRAPH-COUNT ;] HEAVY-FAMILY
   47 s" union nest" store q sql [: HEAVY-UNION-NEST ;] HEAVY-FAMILY
   504 s" framed union" store q sql [: HEAVY-FRAMED-UNION ;] HEAVY-FAMILY ;

: TEST-BOUND-DIGEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al DIGEST-STORE {: dg:str :}
   s" a value VALUES or BIND binds meets a column through its digest" T-LABEL
   s\" SELECT ?s WHERE { VALUES ?o { \"x\" } ?s <urn:a> ?o }" dg al PAIR-SQL
   s" AND md5(u.o) = md5(t.txt(t" STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { BIND(\"x\" AS ?o) ?s <urn:a> ?o }" dg al PAIR-SQL
   s" AND md5(u.o) = md5(t.txt(t" STR:COUNT-SUB 1 T=
   al DIGEST-ONE-STORE {: one:str :}
   s" a filter's constant meets a column through its digest" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = \"x\") }" one al PAIR-SQL
   s" t1.o = t.txt($1) AND md5(t1.o) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s" a MINUS meets its item's column through its digest" T-LABEL
   s\" SELECT ?s WHERE { VALUES ?o {\"x\"} MINUS { ?s <urn:a> ?o } }"
   one al PAIR-SQL s" AND md5(t2.o) = md5(t.txt(t1.v0))" STR:COUNT-SUB 1 T=
   s" a column renamed through a derived table keeps its digest" T-LABEL
   s\" SELECT ?s WHERE { VALUES ?o {\"x\"} OPTIONAL { { SELECT ?s ?o WHERE { ?s <urn:a> ?o } } } }"
   one al PAIR-SQL s" AND md5(t3.v0) = md5(t.txt(t4.v0))" STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { ?t <urn:a> ?u OPTIONAL { { SELECT ?s ?o WHERE { ?s <urn:a> ?o } } FILTER(?o = \"x\") } }"
   one al PAIR-SQL s" AND md5(t3.v5) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { ?t <urn:a> ?u OPTIONAL { { SELECT ?s ?o WHERE { ?s <urn:a> ?o } } } FILTER(?o = \"x\") }"
   one al PAIR-SQL s" AND md5(t3.v5) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { { SELECT ?s ?o WHERE { ?s <urn:a> ?o } } FILTER(?o = \"x\") }"
   one al PAIR-SQL s" AND md5(t3.v3) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { { SELECT DISTINCT ?s ?o WHERE { ?s <urn:a> ?o } } FILTER(?o = \"x\") }"
   one al PAIR-SQL s" AND md5(t4.v3) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s" a group key keeps its column's digest" T-LABEL
   s\" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:a> ?o } GROUP BY ?o HAVING(?o = \"x\")"
   one al PAIR-SQL s" AND md5(t2.v1) = md5(t.txt($2))" STR:COUNT-SUB 1 T=
   s\" SELECT ?o WHERE { { SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:a> ?o } GROUP BY ?o } FILTER(?o = \"x\") }"
   one al PAIR-SQL s" AND md5(t4.v3) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s" a value merged over a source without a digest has none" T-LABEL
   s\" SELECT ?s WHERE { { ?s <urn:a> ?o } UNION { ?s <urn:c> ?o } FILTER(?o = \"x\") }"
   dg al PAIR-SQL s" = md5(t.txt(" STR:COUNT-SUB 0 T=
   s" an IN list or a VALUES of one slot meets a column through its digest"
   T-LABEL
   s" md5(t1.o) IN (md5(t.txt($1)),md5(t.txt($2)))" {: two:str :}
   s\" SELECT ?s WHERE { VALUES ?o { \"x\" \"y\" } ?s <urn:a> ?o }"
   one al PAIR-SQL two STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { ?s <urn:a> ?o VALUES ?o { \"x\" \"y\" } }"
   one al PAIR-SQL two STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o IN (\"x\")) }"
   one al PAIR-SQL s" md5(t1.o) IN (md5(t.txt($1)))" STR:COUNT-SUB 1 T=
   al TYPED-DIGEST-STORE {: typed:str :}
   s" a lowered `=` or IN of a string meets a column through its digest"
   T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = \"x\") }"
   typed al PAIR-SQL s" md5(t1.o) = md5(t.txt($1))" STR:COUNT-SUB 1 T=
   s\" SELECT ?s WHERE { VALUES ?o { \"x\" } ?s <urn:a> ?o }"
   typed al PAIR-SQL s" md5(t1.o) IN (md5($2::text))" STR:COUNT-SUB 1 T=
   s" a value computed from no variable meets a column through its digest"
   T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = LCASE(\"X\")) }"
   typed al PAIR-SQL {: right:str :}
   right
   s" WHERE (t1.o, md5(t1.o)) = (SELECT t2.v1, md5(t2.v1) FROM (SELECT sparql.lcase($1)"
   STR:COUNT-SUB 1 T=
   right s" AS v1 OFFSET 0) AS t2) AND " STR:COUNT-SUB 1 T=
   right s" CASE WHEN " STR:COUNT-SUB 0 T=  right s" t1.o" STR:COUNT-SUB 2 T=
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(LCASE(\"X\") = ?o) }"
   typed al PAIR-SQL right T$=
   s" so does one compared with a group key" T-LABEL
   s\" SELECT ?o WHERE { ?s <urn:a> ?o } GROUP BY ?o HAVING(?o = LCASE(\"X\"))"
   typed al PAIR-SQL {: key:str :}
   key s" .v1)) = (SELECT t3.v1, md5(t3.v1) FROM (SELECT sparql.lcase($2)"
   STR:COUNT-SUB 1 T=
   key s" CASE WHEN " STR:COUNT-SUB 0 T=
   s" one that reads a variable, an aggregate or a volatile call has one compare"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?o . ?s <urn:f> ?y FILTER(UCASE(?y) = ?o) }"
   typed al PAIR-SQL {: read:str :}
   read s" md5(" STR:COUNT-SUB 0 T=  read s"  END) = t1.o)" STR:COUNT-SUB 1 T=
   read s" CASE WHEN " STR:COUNT-SUB 1 T=
   s" SELECT ?o WHERE { ?s <urn:a> ?o . ?s <urn:f> ?y } GROUP BY ?o HAVING(?o = UCASE(MAX(?y)))"
   typed al PAIR-SQL {: most:str :}
   most s" md5(" STR:COUNT-SUB 0 T=  most s" .v1 = (CASE WHEN " STR:COUNT-SUB 1 T=
   al 0 [type] u8 VEC:NEW {: bools:^ :}
   typed s\" \"shapes\": {"
   s\" \"shapes\": {\"bool\": {\"in\": \"t.bool\", \"out\": \"t.bool_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#boolean\"], \"type\": \"boolean\"}, "
   bools PAIR-REPLACE
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = STR(STRUUID() = \"x\")) }"
   bools VEC:BYTES al PAIR-SQL {: drawn:str :}
   drawn s" md5(" STR:COUNT-SUB 0 T=  drawn s" (t2.v1 = (" STR:COUNT-SUB 1 T=
   drawn s" struuid()" STR:COUNT-SUB 1 T=
   s" a lowered `=` or IN of a number meets a column through its digest"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n = 5) }"
   typed al PAIR-SQL s" hash_numeric(t1.n) = hash_numeric(sparql.numeric($1))" STR:COUNT-SUB
   1 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n IN (5, 6)) }" typed al PAIR-SQL
   s" hash_numeric(t1.n) IN (hash_numeric(sparql.numeric($1)),hash_numeric(sparql.numeric($2)))"
   STR:COUNT-SUB 1 T=
   s" a settled IF's chosen variable meets a column through its digest" T-LABEL
   al 0 [type] u8 VEC:NEW {: held:^ :}
   typed s\" \"digest\": \"hash_numeric\", \"indexed\": true}"
   s\" \"digest\": \"hash_numeric\", \"notnull\": true, \"indexed\": true}" held PAIR-REPLACE
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(IF(ISLITERAL(?n), ?n, 0) = 5) }"
   held VEC:BYTES al PAIR-SQL
   s" hash_numeric(t1.n) = hash_numeric(sparql.numeric($1))" STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(IF(ISLITERAL(?n), ?n, 0) IN (5, 6)) }"
   held VEC:BYTES al PAIR-SQL
   s" hash_numeric(t1.n) IN (hash_numeric(sparql.numeric($1)),hash_numeric(sparql.numeric($2)))"
   STR:COUNT-SUB 1 T=
   s" a settled IF compares natively as the variable it chooses" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(IF(ISLITERAL(?o), ?o, 0) = \"a\") }"
   typed al PAIR-SQL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o = \"a\") }" typed al PAIR-SQL T$=
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER(IF(ISIRI(?p), ?p, <urn:z>) = <urn:a>) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER(?p = <urn:a>) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL T$=
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER(IF(ISIRI(?p), ?p, <urn:z>) IN (<urn:a>, <urn:b>)) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL {: got:str :}
   got s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER(?p IN (<urn:a>, <urn:b>)) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL T$=
   got s"  = ANY(E'{1,2,3}'::bigint[])" STR:COUNT-SUB 1 T=
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER(IF(ISIRI(?p), ?p, <urn:z>) != <urn:a>) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p FILTER(?p != <urn:a>) }"
   IN-STORE IN-KEYS al PAIR-KEYED-SQL T$=
   s" a double compares with a number natively, without the number's digest"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n = 1e0) }" typed al PAIR-SQL
   {: one:str :}
   one s" t1.n >= sparql.promoted_edge($1,'>=')" STR:COUNT-SUB 1 T=
   one s" hash_numeric(" STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n IN (5, 1e0)) }" typed al PAIR-SQL
   {: two:str :}
   two s" (t1.n = sparql.numeric($1)) OR" STR:COUNT-SUB 1 T=
   two s" hash_numeric(" STR:COUNT-SUB 0 T= ;

: TEST-MEET-DIGEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" two columns of one digest meet through it too" T-LABEL
   s" SELECT ?a ?b WHERE { ?a <urn:a> ?l . ?b <urn:a> ?l . ?c <urn:f> ?l }"
   al DIGEST-ONE-STORE al PAIR-SQL {: sql:str :}
   sql s" WHERE t1.o = t2.o AND md5(t1.o) = md5(t2.o) AND t1.o = t3.v AND "
   STR:COUNT-SUB 1 T=
   sql s" md5(" STR:COUNT-SUB 2 T= ;

\ TYPED-DIGEST-STORE with hash_numeric listed in `ordered`.
: ORDERED-DIGEST-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al TYPED-DIGEST-STORE s\" \"shapes\": {"
   s\" \"ordered\": [\"hash_numeric\"], \"shapes\": {" a PAIR-REPLACE
   a VEC:BYTES ;

: TEST-ORDERED-BOUND ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al ORDERED-DIGEST-STORE {: ord:str :}
   s" hash_numeric(t1.n) >= hash_numeric(sparql.numeric($1))" {: low:str :}
   s" hash_numeric(t1.n) <= hash_numeric(sparql.numeric($1))" {: high:str :}
   s" a range compare meets an ordered digest's column through its bound"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n > 5) }" ord al PAIR-SQL
   low STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n <= 5) }" ord al PAIR-SQL
   high STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(5 > ?n) }" ord al PAIR-SQL
   high STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(5 <= ?n) }" ord al PAIR-SQL
   low STR:COUNT-SUB 1 T=
   s" a settled IF's chosen variable meets a column through its bound" T-LABEL
   al 0 [type] u8 VEC:NEW {: held:^ :}
   ord s\" \"digest\": \"hash_numeric\", \"indexed\": true}"
   s\" \"digest\": \"hash_numeric\", \"notnull\": true, \"indexed\": true}" held PAIR-REPLACE
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(IF(ISLITERAL(?n), ?n, 0) > 5) }"
   held VEC:BYTES al PAIR-SQL low STR:COUNT-SUB 1 T=
   s" a double's bound is its edge, both edges' for `=`" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n = 2933137e0) }" ord al
   PAIR-SQL {: eq:str :}
   eq s" hash_numeric(t1.n) >= hash_numeric(sparql.promoted_edge($1,'>='))"
   STR:COUNT-SUB 1 T=
   eq s" hash_numeric(t1.n) <= hash_numeric(sparql.promoted_edge($1,'<='))"
   STR:COUNT-SUB 1 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(1e0 > ?n) }" ord al PAIR-SQL
   s" hash_numeric(t1.n) <= hash_numeric(sparql.promoted_edge($1,'<'))"
   STR:COUNT-SUB 1 T=
   s" no bound without `ordered`, nor for `!=`" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n > 5) }"
   al TYPED-DIGEST-STORE al PAIR-SQL s" hash_numeric(" STR:COUNT-SUB 0 T=
   s" SELECT ?s WHERE { ?s <urn:n> ?n FILTER(?n != 5) }" ord al PAIR-SQL
   s" hash_numeric(" STR:COUNT-SUB 0 T= ;

\ Sources: fa's object a column whose shape holds xsd:integer and
\ rdf:langString; fb's, fc's and fd's an integer, an @en and a plain literal.
: HELD-STORE ( -- str )
   s\" {\"bytes\": 1000, \"shapes\": {\"id\": {\"in\": \"i\", \"out\": \"o\", \"holds\": \"uri\"}, \"n\": {\"in\": \"ni\", \"out\": \"no\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/1999/02/22-rdf-syntax-ns#langString\"]}}, \"sources\": [{\"from\": \"fa\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"n\", \"indexed\": true}}, {\"from\": \"fb\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"term\": {\"type\": \"literal\", \"value\": \"1\", \"datatype\": \"http://www.w3.org/2001/XMLSchema#integer\"}}}, {\"from\": \"fc\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"term\": {\"type\": \"literal\", \"value\": \"x\", \"xml:lang\": \"en\"}}}, {\"from\": \"fd\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"term\": {\"type\": \"literal\", \"value\": \"y\"}}}]}" ;

: TEST-HELD-KNOWN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a constant term meets a column whose shape holds its datatype" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?o . ?t <urn:b> ?o }" HELD-STORE al PAIR-SQL
   {: got:str :}
   got s" FROM fb " STR:COUNT-SUB 1 T=
   got s" FROM fc " STR:COUNT-SUB 1 T=
   got s" FROM fd " STR:COUNT-SUB 0 T= ;

\ Objects: t.facts's, t.more's and t.other's an id or a text column, t.nat's
\ an id column; t.other holds urn:q, the others urn:p.
: ROOTED-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}]}}, {\"from\": \"t.other\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}]}}, {\"from\": \"t.more\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}]}}, {\"from\": \"t.nat\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A walk from a constant end meets it in each source's id column, and its
\ further steps join on that column.
: TEST-ROOTED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk to a constant over one source joins on its id column" T-LABEL
   s" SELECT * WHERE { ?x <urn:q>+ <urn:c> }" ROOTED-STORE al PAIR-SQL
   {: one:str :}
   one s" .o_ref = t.id($1) AND " STR:COUNT-SUB 1 T=
   one s" p.an = " STR:COUNT-SUB 1 T=
   one s" .o_ref AS an FROM t.other " STR:COUNT-SUB 1 T=
   s" a walk to a constant over a source union joins each on its id column"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:p>+ <urn:c> }" ROOTED-STORE al PAIR-SQL
   {: all:str :}
   all s" u.o_ref = t.id($1) AND " STR:COUNT-SUB 2 T=
   all s" u.o = t.id($1) AND " STR:COUNT-SUB 1 T=
   all s" p.an = " STR:COUNT-SUB 1 T=
   all s" u.o_ref AS an FROM t.facts " STR:COUNT-SUB 1 T=
   all s" ,u.o_ref FROM t.more " STR:COUNT-SUB 1 T=
   all s" ,u.o FROM t.nat " STR:COUNT-SUB 1 T= ;

\ A VALUES of 1,100 strings joined to a UNION of four branches.
: LISTED-BRANCHES ( ^ALLOC:allocator -- str )
   0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { VALUES ?o {" q VEC:APPEND
   1100 0 ?do
      s\" \"" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s\" \"" q VEC:APPEND
   loop
   s" } { ?s <urn:a> ?o } UNION { ?s <urn:a> ?o } UNION { ?s <urn:a> ?o } UNION { ?s <urn:a> ?o FILTER NOT EXISTS { ?s <urn:f> ?z } } }"
   q VEC:APPEND q VEC:BYTES ;

\ How many reads of a column under an alias test it against the set of a
\ VALUES column's strings, and its digest against theirs.
: SET-TESTS ( str str ^ALLOC:allocator -- n )
   PAIR-SQL {: sql:str :}
   sql s"  = ANY(ARRAY(SELECT t.txt(" STR:COUNT-SUB
   sql s" ) = ANY(ARRAY(SELECT md5(t.txt(" STR:COUNT-SUB over T= ;

\ Each branch of a union's table tests a joined VALUES column's set itself,
\ as PostgreSQL moves no join's test into a UNION ALL.
: TEST-VALUES-BRANCHES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al DIGEST-ONE-STORE {: one:str :}
   s" each branch of a UNION tests the VALUES' terms" T-LABEL
   s\" SELECT * WHERE { VALUES ?o { \"x\" \"y\" \"x\" <urn:i> 5 } { ?s <urn:a> ?o . ?s <urn:f> ?z } UNION { ?s <urn:a> ?o FILTER NOT EXISTS { ?s <urn:f> ?z } } }"
   one al SET-TESTS 2 T=
   s" so it does where the VALUES follows the UNION" T-LABEL
   s\" SELECT * WHERE { { ?s <urn:a> ?o . ?s <urn:f> ?z } UNION { ?s <urn:a> ?o FILTER NOT EXISTS { ?s <urn:f> ?z } } VALUES ?o { \"x\" \"y\" } }"
   one al SET-TESTS 2 T=
   s" every branch does for a long list, which no branch repeats" T-LABEL
   al LISTED-BRANCHES {: long:str :}
   long one al SET-TESTS 4 T=
   long one al PAIR-SQL s" ($1100)" STR:COUNT-SUB 2 T=
   s" md5" al UNION-DIGEST-STORE {: two:str :}
   s" each branch of a triple's table tests it in an EXISTS" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:b> ?z FILTER EXISTS { VALUES ?o { \"x\" \"y\" } ?s <urn:a> ?o } }"
   two al SET-TESTS 2 T=
   s" a branch tests it before an OPTIONAL of two sources reads its rows"
   T-LABEL
   s\" SELECT * WHERE { VALUES ?o { \"x\" \"y\" } { ?s <urn:c> ?o OPTIONAL { ?s <urn:a> ?z } } UNION { ?s <urn:d> ?o } }"
   two al PAIR-SQL
   s"  AND t1.v = ANY(ARRAY(SELECT t.txt(t2.column1) FROM t2)) AND md5(t1.v) = ANY(ARRAY(SELECT md5(t.txt(t2.column1)) FROM t2)) AND t1.s IS NOT NULL),t4 AS MATERIALIZED ("
   STR:COUNT-SUB 1 T=
   s" a variable of several columns is tested at each that takes a term"
   T-LABEL
   s\" SELECT * WHERE { VALUES ?o { \"x\" <urn:i> } { ?s <urn:q> ?o } UNION { ?o <urn:q> ?s } }"
   ROOTED-STORE al PAIR-SQL
   s" ((t1.o_ref = ANY(ARRAY(SELECT t.id(t2.column1) FROM t2))) OR (t1.o_text = ANY(ARRAY(SELECT t.txt(t2.column1) FROM t2))))"
   STR:COUNT-SUB 1 T= ;

\ A union arm tests a joined one-term VALUES column against its term, which
\ PostgreSQL merges with the term it derives from the join; two terms are a set.
: TEST-VALUES-ONE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an arm tests a one-term VALUES column against its term" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:q> ?o FILTER (EXISTS { VALUES ?v { <urn:c> } { ?o <urn:q> ?v } UNION { ?v <urn:q> ?o } } || ?o = <urn:z>) }"
   ROOTED-STORE al PAIR-SQL {: one:str :}
   one s"  AND t2.o_ref = t.id($1) UNION ALL " STR:COUNT-SUB 1 T=
   one s" ANY(ARRAY(" STR:COUNT-SUB 0 T=
   s" an arm tests a two-term VALUES column against their set" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:q> ?o FILTER (EXISTS { VALUES ?v { <urn:c> <urn:d> } { ?o <urn:q> ?v } UNION { ?v <urn:q> ?o } } || ?o = <urn:z>) }"
   ROOTED-STORE al PAIR-SQL
   s"  AND t2.o_ref = ANY(ARRAY(SELECT t.id(" STR:COUNT-SUB 1 T= ;

\ A group's IN list limits a variable of several columns only where it
\ limits the variable at each column's shape.
: TEST-SHAPE-LISTS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an IN that settles at one column's shape alone limits no column"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:q> ?o FILTER(IF(ISIRI(?o), ?o, <urn:z>) IN (<urn:i>, <urn:z>)) }"
   ROOTED-STORE al PAIR-SQL
   s" FROM t.other AS t1 WHERE (t1.o_ref IS NOT NULL OR t1.o_text IS NOT NULL) AND ((CASE "
   STR:COUNT-SUB 1 T= ;

\ The nested path, labelled by its rule, compiles to its folded form's
\ statement.
: FOLDS-TO ( str str str ^ALLOC:allocator -- )
   {: label:str nested:str folded:str al:^ :}
   label T-LABEL
   nested ROOTED-STORE al PAIR-SQL folded ROOTED-STORE al PAIR-SQL T$= ;

: TEST-WALK-FOLD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a walk of a walk folds"
   s" SELECT * WHERE { ?x (<urn:p>+)? <urn:c> }"
   s" SELECT * WHERE { ?x <urn:p>* <urn:c> }" al FOLDS-TO
   s" an inverse of a walk folds"
   s" SELECT * WHERE { ?x ^(<urn:p>+) <urn:c> }"
   s" SELECT * WHERE { ?x (^<urn:p>)+ <urn:c> }" al FOLDS-TO
   s" a walk of an alternative of a walk folds"
   s" SELECT * WHERE { ?x (<urn:q>|<urn:p>?)+ <urn:c> }"
   s" SELECT * WHERE { ?x (<urn:q>|<urn:p>)* <urn:c> }" al FOLDS-TO
   s" a walk of the same walk folds"
   s" SELECT * WHERE { ?x (<urn:p>+)+ <urn:c> }"
   s" SELECT * WHERE { ?x <urn:p>+ <urn:c> }" al FOLDS-TO
   s" a + of an alternative of a + folds"
   s" SELECT * WHERE { ?x (<urn:q>|<urn:p>+)+ <urn:c> }"
   s" SELECT * WHERE { ?x (<urn:q>|<urn:p>)+ <urn:c> }" al FOLDS-TO
   s" a + that can take no step is *"
   s" SELECT * WHERE { ?x (<urn:p>?/<urn:q>?)+ <urn:c> }"
   s" SELECT * WHERE { ?x (<urn:p>?/<urn:q>?)* <urn:c> }" al FOLDS-TO
   s" an inverse of an alternative folds"
   s" SELECT * WHERE { ?x (^(<urn:q>|<urn:p>*))* <urn:c> }"
   s" SELECT * WHERE { ?x (^<urn:q>|^<urn:p>)* <urn:c> }" al FOLDS-TO
   s" an inverse that can take no step is *"
   s" SELECT * WHERE { ?x (^(<urn:p>?/<urn:q>?))+ <urn:c> }"
   s" SELECT * WHERE { ?x (^(<urn:p>?/<urn:q>?))* <urn:c> }" al FOLDS-TO ;

\ Objects: t.w's a numeric column, t.n's a text column, t.i's an instant one.
: TYPED-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\"}, \"txt\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}, \"ts\": {\"in\": \"t.ts\", \"out\": \"t.ts_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#dateTime\"], \"type\": \"timestamptz\"}}, \"sources\": [{\"from\": \"t.w\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:w\"}}, \"o\": {\"col\": \"o\", \"shape\": \"num\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.n\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:n\"}}, \"o\": {\"col\": \"o\", \"shape\": \"txt\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.i\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:i\"}}, \"o\": {\"col\": \"o\", \"shape\": \"ts\", \"notnull\": true, \"indexed\": true}}]}" ;

\ ORDER BY a variable of a numeric, text or instant shape sorts its
\ column, one of IRIs its term's text; an unbound one sorts lowest.
: TEST-ORDER-NATIVE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a numeric variable orders by its column" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:w> ?x } ORDER BY DESC(?x) LIMIT 10"
   TYPED-STORE al PAIR-SQL {: num:str :}
   num s" sparql.order(" STR:COUNT-SUB 0 T=
   num s" t1.o AS o0" STR:COUNT-SUB 1 T=
   num s" ORDER BY o0 DESC LIMIT " STR:COUNT-SUB 1 T=
   s" a text variable orders by its column, collated once" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:n> ?x } ORDER BY ?x LIMIT 10"
   TYPED-STORE al PAIR-SQL {: txt:str :}
   txt s" sparql.order(" STR:COUNT-SUB 0 T=
   txt s\" (t1.o) COLLATE \"C\" AS o0" STR:COUNT-SUB 1 T=
   txt s" COLLATE" STR:COUNT-SUB 1 T=
   txt s" ORDER BY o0" STR:COUNT-SUB 4 T=
   s" an instant variable orders by its column" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:i> ?x } ORDER BY DESC(?x) LIMIT 10"
   TYPED-STORE al PAIR-SQL {: ts:str :}
   ts s" sparql.order(" STR:COUNT-SUB 0 T=
   ts s" t1.o AS o0" STR:COUNT-SUB 1 T=
   ts s" ORDER BY o0 DESC LIMIT " STR:COUNT-SUB 1 T=
   s" an IRI variable orders by its term's text, by code point" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> ?x } ORDER BY ?s LIMIT 10"
   TYPED-STORE al PAIR-SQL {: iri:str :}
   iri s" sparql.order(" STR:COUNT-SUB 0 T=
   iri s\" ((t.term(t1.s))->>'value') COLLATE \"C\" AS o0" STR:COUNT-SUB 1 T=
   iri s" ORDER BY o0 LIMIT " STR:COUNT-SUB 1 T=
   s" an IRI variable that may be unbound orders unbound first" T-LABEL
   s" SELECT ?s ?t WHERE { ?s <urn:w> ?x OPTIONAL { ?t <urn:n> ?y } } ORDER BY ?t LIMIT 10"
   TYPED-STORE al PAIR-SQL {: maybe:str :}
   maybe s\" ->>'value') COLLATE \"C\" AS o0" STR:COUNT-SUB 1 T=
   maybe s" ORDER BY o0 NULLS FIRST LIMIT " STR:COUNT-SUB 1 T=
   s" an expression key orders by its term" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:w> ?x } ORDER BY (?x + 1) LIMIT 10"
   TYPED-STORE al PAIR-SQL s" sparql.order(" STR:COUNT-SUB 1 T= ;

\ Each query from the sorted table to the document states the keys' order.
: TEST-DOCUMENT-ORDER ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a projected key is a column of its own" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:w> ?x } ORDER BY DESC(?x)"
   TYPED-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,',' ORDER BY o0 DESC),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t2.v0),$3,t.num_term(t2.v1)))::text AS b,t2.o0 FROM (SELECT t1.s AS v0, t1.o AS v1, t1.o AS o0 FROM t.w AS t1 WHERE t1.s IS NOT NULL ORDER BY o0 DESC) AS t2 ORDER BY o0 DESC OFFSET 0) AS q ORDER BY o0 DESC) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a sliced sort by a key not projected carries it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> ?x } ORDER BY ?x LIMIT 10"
   TYPED-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,',' ORDER BY o0),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($3,t.term(t2.v0)))::text AS b,t2.o0 FROM (SELECT t1.s AS v0, t1.o AS o0 FROM t.w AS t1 WHERE t1.s IS NOT NULL ORDER BY o0 LIMIT $2::bigint) AS t2 ORDER BY o0 OFFSET 0) AS q ORDER BY o0) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a constant key sorts nothing" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:w> ?x BIND(1 AS ?k) } ORDER BY ?k (2) ?x"
   TYPED-STORE al PAIR-SQL {: one:str :}
   one s"  AS o0" STR:COUNT-SUB 1 T=  one s" o1" STR:COUNT-SUB 0 T=
   one s" sparql.order(" STR:COUNT-SUB 0 T= ;

: TEST-SLICED-ORDER ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a sliced subquery sorts and carries no key" T-LABEL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:w> ?x } ORDER BY ?x LIMIT 10 } }"
   TYPED-STORE al PAIR-SQL {: sliced:str :}
   sliced s" o0" STR:COUNT-SUB 0 T=
   sliced s" ORDER BY t2.o LIMIT " STR:COUNT-SUB 1 T=
   s" a subquery with OFFSET and no LIMIT keeps its order" T-LABEL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:w> ?x } ORDER BY ?x OFFSET 1 } }"
   TYPED-STORE al PAIR-SQL s" ORDER BY t2.o OFFSET " STR:COUNT-SUB 1 T=
   s" a subquery's ORDER BY with no slice is not written" T-LABEL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:w> ?x BIND(UCASE(?x) AS ?k) } ORDER BY ?k } }"
   TYPED-STORE al PAIR-SQL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:w> ?x BIND(UCASE(?x) AS ?k) } } }"
   TYPED-STORE al PAIR-SQL T$=
   s" nor is the aggregate only it calls" T-LABEL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:w> ?x } GROUP BY ?s ORDER BY COUNT(?x) } }"
   TYPED-STORE al PAIR-SQL
   s" SELECT ?s WHERE { { SELECT ?s WHERE { ?s <urn:w> ?x } GROUP BY ?s } }"
   TYPED-STORE al PAIR-SQL T$=
   s" unless it alone makes the solutions one group" T-LABEL
   s" SELECT ?o WHERE { { SELECT (1 AS ?o) WHERE { ?s <urn:w> ?x } ORDER BY COUNT(?x) } }"
   TYPED-STORE al PAIR-SQL s" count(" STR:COUNT-SUB 1 T=
   s" a sliced DISTINCT ordered by a later name sorts by a top-N sort" T-LABEL
   s" SELECT DISTINCT ?s ?x WHERE { ?s <urn:w> ?x } ORDER BY ?x LIMIT 10"
   TYPED-STORE al PAIR-SQL s" SELECT x.* FROM" STR:COUNT-SUB 0 T=
   s" a sliced GROUP BY of a variable's alias slices above the sort" T-LABEL
   s" SELECT ?k (COUNT(?s) AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY (?x AS ?k) ORDER BY ?k LIMIT 10"
   TYPED-STORE al PAIR-SQL s" SELECT x.* FROM" STR:COUNT-SUB 1 T=
   s" a sliced GROUP BY with a term after its key sorts by a top-N sort" T-LABEL
   s" SELECT ?x (COUNT(?s) AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY ?x (STR(?s)) ORDER BY ?x LIMIT 10"
   TYPED-STORE al PAIR-SQL s" SELECT x.* FROM" STR:COUNT-SUB 0 T=
   s" a sliced GROUP BY naming its key twice slices above the sort" T-LABEL
   s" SELECT ?x ?y (COUNT(?s) AS ?c) WHERE { ?s <urn:w> ?x . ?s <urn:w> ?y } GROUP BY ?x ?x ?y ORDER BY ?x ?y LIMIT 10"
   TYPED-STORE al PAIR-SQL s" SELECT x.* FROM" STR:COUNT-SUB 1 T= ;

\ A DISTINCT groups once where it projects every key of the groups it reads.
: TEST-DISTINCT-GROUPED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a DISTINCT over a subquery's groups and keys groups once" T-LABEL
   s" SELECT DISTINCT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x <urn:w> ?y } GROUP BY ?x } }"
   TYPED-STORE al PAIR-SQL s" GROUP BY" STR:COUNT-SUB 1 T=
   s" a DISTINCT of groups and their keys groups once" T-LABEL
   s" SELECT DISTINCT ?x (COUNT(?y) AS ?c) WHERE { ?x <urn:w> ?y } GROUP BY ?x"
   TYPED-STORE al PAIR-SQL s" GROUP BY" STR:COUNT-SUB 1 T=
   s" a DISTINCT that projects no key groups again" T-LABEL
   s" SELECT DISTINCT ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x <urn:w> ?y } GROUP BY ?x } }"
   TYPED-STORE al PAIR-SQL s" GROUP BY" STR:COUNT-SUB 2 T=
   s" a DISTINCT over groups joined with a pattern groups again" T-LABEL
   s" SELECT DISTINCT ?x ?c WHERE { { SELECT ?x (COUNT(?y) AS ?c) WHERE { ?x <urn:w> ?y } GROUP BY ?x } ?x <urn:n> ?z }"
   TYPED-STORE al PAIR-SQL s" GROUP BY" STR:COUNT-SUB 2 T= ;

\ The query's keyless DISTINCT closes its rows' derived table; a sub-SELECT's
\ stays open.
: TEST-DISTINCT-CLOSED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" the query's DISTINCT alone closes its rows by OFFSET 0" T-LABEL
   s" SELECT DISTINCT * WHERE { ?x <urn:w> ?y { SELECT DISTINCT * WHERE { ?x <urn:n> ?z } } }"
   TYPED-STORE al PAIR-SQL {: got:str :}
   got s" t5.s OFFSET 0) AS p GROUP BY p.v0,p.v1,p.v4)" STR:COUNT-SUB 1 T=
   got s" t2.s IS NOT NULL) AS p GROUP BY p.v2,p.v3)" STR:COUNT-SUB 1 T= ;

\ Objects of t.b: a boolean column.
: BOOLEAN-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"flag\": {\"in\": \"t.flag\", \"out\": \"t.flag_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#boolean\"], \"type\": \"boolean\"}}, \"sources\": [{\"from\": \"t.b\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"flag\", \"indexed\": true}}]}" ;

\ A FILTER compares or tests a boolean variable's column; `=` of it and a
\ boolean literal written `1` stays generic.
: TEST-BOOLEAN-NATIVE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a boolean variable equal to true compares its column" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?b FILTER(?b = true) }"
   BOOLEAN-STORE al PAIR-SQL {: eq:str :}
   eq s" sparql.equal(" STR:COUNT-SUB 0 T=
   eq s" WHERE (t1.o = t.flag($1))" STR:COUNT-SUB 1 T=
   s" a boolean variable's test is its column" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?b FILTER(?b) }"
   BOOLEAN-STORE al PAIR-SQL {: ebv:str :}
   ebv s" sparql.ebv(" STR:COUNT-SUB 0 T=
   ebv s" WHERE t1.o AND" STR:COUNT-SUB 1 T=
   ebv s" t1.o IS NOT NULL" STR:COUNT-SUB 0 T=
   s" a boolean variable equal to a literal 1 stays generic" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> ?b FILTER(?b = '1'^^<http://www.w3.org/2001/XMLSchema#boolean>) }"
   BOOLEAN-STORE al PAIR-SQL s" sparql.equal(" STR:COUNT-SUB 1 T= ;

\ A constant a column's shape keeps, a plain string, a canonical integer,
\ `true` or `false`, meets the column as its text cast to the column's type.
: TEST-TYPED-CONSTANT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a kept integer meets a numeric column as its text cast" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> -5 }" TYPED-STORE al PAIR-SQL {: num:str :}
   num s" WHERE t1.o = $1::numeric" STR:COUNT-SUB 1 T=
   num s" t.num(" STR:COUNT-SUB 0 T=
   s" a kept string meets a text column as its text cast" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:n> \"a\" }" TYPED-STORE al PAIR-SQL
   {: txt:str :}
   txt s" WHERE t1.o = $1::text" STR:COUNT-SUB 1 T=
   txt s" t.txt(" STR:COUNT-SUB 0 T=
   s" a kept boolean meets a boolean column as its text cast" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:b> true }" BOOLEAN-STORE al PAIR-SQL
   {: flag:str :}
   flag s" WHERE t1.o = $1::boolean" STR:COUNT-SUB 1 T=
   flag s" t.flag(" STR:COUNT-SUB 0 T=
   s" a kept string IN list meets a column's digest as its text cast" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:a> ?o FILTER(?o IN (\"x\", \"y\")) }"
   al TYPED-DIGEST-STORE al PAIR-SQL {: dig:str :}
   dig s" md5(t1.o) IN (md5($" STR:COUNT-SUB 1 T=
   dig s" md5(t.txt(" STR:COUNT-SUB 0 T=
   s" a kept string IN list meets each column of an entry as its text cast"
   T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:b> ?o FILTER(?o IN (\"x\", \"y\")) }"
   al TYPED-DIGEST-STORE al PAIR-SQL {: cols:str :}
   cols s" t1.o_name IN ($1::text,$2::text)" STR:COUNT-SUB 1 T=
   cols s" md5(t1.o_text) IN (md5($1::text),md5($2::text))" STR:COUNT-SUB 1 T= ;

\ TYPED-STORE's id, num and txt shapes; urn:x's object is the plain string
\ `a`, urn:p's a text column or `a`.
: TERM-SLOT-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\"}, \"txt\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}}, \"sources\": [{\"from\": \"t.n\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:n\"}}, \"o\": {\"col\": \"o\", \"shape\": \"txt\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.w\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:w\"}}, \"o\": {\"col\": \"o\", \"shape\": \"num\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.x\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:x\"}}, \"o\": {\"term\": {\"type\": \"literal\", \"value\": \"a\"}}}, {\"from\": \"t.u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"txt\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.v\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"term\": {\"type\": \"literal\", \"value\": \"a\"}}}]}" ;

\ A description text a column's shape keeps meets the column and its digest,
\ or is in it, as its text cast to the column's type, adding no parameter.
: TEST-OWN-CONSTANT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a slot's kept string meets a text column as its text cast" T-LABEL
   s" SELECT ?s WHERE { ?t <urn:x> ?o . ?s <urn:n> ?o }"
   TERM-SLOT-STORE al PAIR-SQL {: met:str :}
   met s" .o = E'a'::text" STR:COUNT-SUB 1 T=
   met s" t.txt(" STR:COUNT-SUB 0 T=  met s" $3" STR:COUNT-SUB 0 T=
   s" a union's kept string is its text cast in the column" T-LABEL
   s" SELECT ?o WHERE { { ?s <urn:n> ?o } UNION { ?s <urn:x> ?o } }"
   TERM-SLOT-STORE al PAIR-SQL {: col:str :}
   col s" , E'a'::text FROM t.x" STR:COUNT-SUB 1 T=
   col s" t.txt(E'" STR:COUNT-SUB 0 T=
   s" a source union's kept string is its text cast in the column's part"
   T-LABEL
   s" SELECT ?o WHERE { ?s <urn:p> ?o }" TERM-SLOT-STORE al PAIR-SQL
   {: part:str :}
   part s" CASE WHEN E'a'::text IS NULL THEN" STR:COUNT-SUB 1 T=
   part s" t.txt(E'" STR:COUNT-SUB 0 T=
   s" a slot's kept string meets a text column's digest as its text cast"
   T-LABEL
   al 0 [type] u8 VEC:NEW {: dg:^ :}
   TERM-SLOT-STORE s\" \"shape\": \"txt\", \"notnull\": true, \"indexed\": true}"
   s\" \"shape\": \"txt\", \"notnull\": true, \"digest\": \"md5\", \"indexed\": true}"
   dg PAIR-REPLACE
   s" SELECT ?s WHERE { ?t <urn:x> ?o . ?s <urn:n> ?o }"
   dg VEC:BYTES al PAIR-SQL {: dig:str :}
   dig s" .o = E'a'::text AND md5(" STR:COUNT-SUB 1 T=
   dig s" ) = md5(E'a'::text)" STR:COUNT-SUB 1 T=
   dig s" t.txt(" STR:COUNT-SUB 0 T= ;

\ TERM-SLOT-STORE with urn:x's object the canonical integer of k digits.
: DIGITS-STORE ( n ^ALLOC:allocator -- str ) {: k:n al:^ :}
   al 0 [type] u8 VEC:NEW {: term:^ :}
   s\" {\"type\": \"literal\", \"value\": \"1" term VEC:APPEND
   term s" 0" k 1- HEAVY-REPEAT
   s\" \", \"datatype\": \"http://www.w3.org/2001/XMLSchema#integer\"}}}, {\"from\": \"t.u\""
   term VEC:APPEND
   al 0 [type] u8 VEC:NEW {: out:^ :}
   TERM-SLOT-STORE
   s\" {\"type\": \"literal\", \"value\": \"a\"}}}, {\"from\": \"t.u\""
   term VEC:BYTES out PAIR-REPLACE out VEC:BYTES ;

\ A description integer within numeric's 131,072 digits before the point
\ meets a numeric column as its text cast; a longer one goes through `in`.
: TEST-WIDE-CONSTANT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a slot's integer of 131,072 digits meets a numeric column as its cast"
   T-LABEL
   s" SELECT ?s WHERE { ?t <urn:x> ?o . ?s <urn:w> ?o }"
   131072 al DIGITS-STORE al PAIR-SQL {: fits:str :}
   fits s" .o = E'10" STR:COUNT-SUB 1 T=
   fits s" 0'::numeric" STR:COUNT-SUB 1 T=  fits s" t.num(" STR:COUNT-SUB 0 T=
   s" a slot's integer of 131,073 digits meets it through the shape's in"
   T-LABEL
   s" SELECT ?s WHERE { ?t <urn:x> ?o . ?s <urn:w> ?o }"
   131073 al DIGITS-STORE al PAIR-SQL {: wide:str :}
   wide s" .o = t.num(E'{" STR:COUNT-SUB 1 T=
   wide s" ::numeric" STR:COUNT-SUB 0 T= ;

: SPREAD-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\"}, \"txt\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}, \"ts\": {\"in\": \"t.ts\", \"out\": \"t.ts_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#dateTime\"], \"type\": \"timestamptz\"}, \"flag\": {\"in\": \"t.flag\", \"out\": \"t.flag_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#boolean\"], \"type\": \"boolean\"}, \"day\": {\"in\": \"t.day\", \"out\": \"t.day_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#date\"], \"day\": \"t.day_of\"}}, \"sources\": [{\"from\": \"t.w\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:w\"}}, \"o\": {\"col\": \"o\", \"shape\": \"num\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.n\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:n\"}}, \"o\": {\"col\": \"o\", \"shape\": \"txt\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.i\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:i\"}}, \"o\": {\"col\": \"o\", \"shape\": \"ts\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.b\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"flag\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.d\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\"}}, \"o\": {\"col\": \"o\", \"shape\": \"day\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.c\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"o\": {\"col\": \"o\", \"shape\": \"num\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.k\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"o\": {\"term\": {\"type\": \"literal\", \"value\": \"a\", \"xml:lang\": \"en\"}}}]}" ;

\ k comparisons, each the left operand of the one around it: inner, then
\ outer k-1 times.
: COMPARE-NEST ( str str n ^VEC:vector<u8> -- )
   {: inner:str outer:str k:n q:^ :}
   s" SELECT ?s WHERE { ?s <urn:w> ?x FILTER(" q VEC:APPEND
   q s" (" k 1- HEAVY-REPEAT  inner q VEC:APPEND
   q outer k 1- HEAVY-REPEAT  s" ) }" q VEC:APPEND ;

: EQUAL-NEST-SQL ( -- str )
   s" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.term(t2.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.w AS t1 WHERE ((((((((((((t1.o = sparql.numeric($1)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) = t.flag($2)) AND t1.s IS NOT NULL) AS t2 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" ;

: IN-NEST-SQL ( -- str )
   s" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.term(t2.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.w AS t1 WHERE ((((((((((((t1.o IN (sparql.numeric($1))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) IN (t.flag($2))) AND t1.s IS NOT NULL) AS t2 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" ;

: GENERIC-NEST-SQL ( -- str )
   s" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.term(t2.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.w AS t1 WHERE sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean(sparql.equal(sparql.boolean((t1.o = sparql.numeric($1))),$2)),$2)),$2)),$2)),$2)),$2)),$2)),$2)),$2)),$2)),$2) AND t1.s IS NOT NULL) AS t2 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" ;

\ 12 nested comparisons compile to want within a quarter of HEAVY-MAP: a
\ level that wrote its native operand twice would write the innermost 2^12
\ times.
: NEST-COMPILES ( str str str ^scoped ^ALLOC:allocator -- )
   {: inner:str outer:str want:str store:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   inner outer 12 q COMPARE-NEST
   q VEC:BYTES store sql HEAVY-COMPILE {: ok:bool peak:n :}
   ok TTRUE  sql VEC:BYTES want T$=  peak HEAVY-MAP 4 / <= TTRUE ;

\ 48 nested comparisons compile within a quarter of HEAVY-MAP: a level that
\ formed its operands again would map more with each level around it.
: NEST-BOUNDED ( str str ^scoped ^ALLOC:allocator -- )
   {: inner:str outer:str store:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   inner outer 48 q COMPARE-NEST
   q VEC:BYTES store sql HEAVY-COMPILE {: ok:bool peak:n :}
   ok TTRUE  peak HEAVY-MAP 4 / <= TTRUE ;

\ Nests of `=` and of IN on SPREAD-STORE, whose boolean root makes each
\ comparison a native operand of the one around it, and of `=` on
\ TYPED-STORE, which has none.
: TEST-COMPARE-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   SPREAD-STORE s" {}" arena SCOPED-READ {: store:^ :}
   s" a nest of = writes each level's native operand once" T-LABEL
   s" ?x = 1" s" ) = true" EQUAL-NEST-SQL store al NEST-COMPILES
   s" a nest of IN writes each level's native operand once" T-LABEL
   s" ?x IN (1)" s" ) IN (true)" IN-NEST-SQL store al NEST-COMPILES
   s" a nest of 48 = forms each level's operands once" T-LABEL
   s" ?x = 1" s" ) = true" store al NEST-BOUNDED
   s" a nest of 48 IN forms each level's operands once" T-LABEL
   s" ?x IN (1)" s" ) IN (true)" store al NEST-BOUNDED
   TYPED-STORE s" {}" arena SCOPED-READ {: typed:^ :}
   s" a nest of = with no boolean root compiles generically" T-LABEL
   s" ?x = 1" s" ) = true" GENERIC-NEST-SQL typed al NEST-COMPILES ;

: TEST-ORDER-SPREAD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a spread key builds its IRI, number, string, instant and boolean keys"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> ?a OPTIONAL { ?s <urn:n> ?b } OPTIONAL { ?s <urn:i> ?c } OPTIONAL { ?s <urn:b> ?d } } ORDER BY DESC(COALESCE(?b, ?a, ?c, ?d, ?s)) LIMIT 10"
   SPREAD-STORE al PAIR-SQL {: built:str :}
   built s" sparql.order(" STR:COUNT-SUB 0 T=
   built s" )::sparql.order_key END END) AS o0" STR:COUNT-SUB 1 T=
   built s" ORDER BY o0 DESC NULLS LAST LIMIT " STR:COUNT-SUB 1 T=
   s" a spread key's date part is sparql.order of its term" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> ?a OPTIONAL { ?s <urn:d> ?e } } ORDER BY COALESCE(?e, ?a) LIMIT 10"
   SPREAD-STORE al PAIR-SQL {: dated:str :}
   dated s" sparql.order(" STR:COUNT-SUB 1 T=
   dated s" THEN sparql.order(t.day_term(" STR:COUNT-SUB 1 T=
   s" a spread key's term part is sparql.order of its term" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:c> ?x } ORDER BY ?x LIMIT 10"
   SPREAD-STORE al PAIR-SQL {: termed:str :}
   termed s" sparql.order(" STR:COUNT-SUB 1 T=
   termed s" THEN sparql.order(t1.v1_1) END" STR:COUNT-SUB 1 T= ;

\ CONTAINS of a text column is LIKE, and REGEX of it with an ASCII pattern
\ `~`, of the expression a trigram index is declared on; CONTAINS of its
\ LCASE, and `=` of its LCASE or UCASE, test upper(lower()) of it, which
\ such an index is declared on, and its lower or upper.
: TEST-TEXT-NATIVE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a string test of a text column is a LIKE of it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(CONTAINS(?x, 'a')) }"
   TYPED-STORE al PAIR-SQL {: sql:str :}
   sql s\" (t1.o COLLATE \"pg_unicode_fast\" LIKE $" STR:COUNT-SUB 1 T=
   sql s" sparql.contains(" STR:COUNT-SUB 0 T=
   s" a string test of a text column's LCASE is a LIKE of its lower" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(CONTAINS(LCASE(?x), 'a')) }"
   TYPED-STORE al PAIR-SQL {: low:str :}
   low s\" (upper(lower(t1.o COLLATE \"pg_unicode_fast\")) LIKE upper(lower($1 COLLATE \"pg_unicode_fast\")) AND lower(t1.o COLLATE \"pg_unicode_fast\") LIKE $1)"
   STR:COUNT-SUB 1 T=
   low s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" a text column's LCASE compared by = is its lower" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(LCASE(?x) = 'a') }"
   TYPED-STORE al PAIR-SQL {: leq:str :}
   leq s\" (upper(lower(t1.o COLLATE \"pg_unicode_fast\")) = upper(lower(t.txt($1) COLLATE \"pg_unicode_fast\")) AND lower(t1.o COLLATE \"pg_unicode_fast\") = t.txt($1))"
   STR:COUNT-SUB 1 T=
   leq s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" a text column's LCASE compared by != is its lower" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER('a' != LCASE(?x)) }"
   TYPED-STORE al PAIR-SQL {: lne:str :}
   lne s\"  <> lower(t1.o COLLATE \"pg_unicode_fast\"))" STR:COUNT-SUB 1 T=
   lne s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" a text column's UCASE compared by = is its upper" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER('A' = UCASE(?x)) }"
   TYPED-STORE al PAIR-SQL {: ueq:str :}
   ueq s\" (upper(lower(t1.o COLLATE \"pg_unicode_fast\")) = upper(lower(t.txt($1) COLLATE \"pg_unicode_fast\")) AND upper(t1.o COLLATE \"pg_unicode_fast\") = t.txt($1))"
   STR:COUNT-SUB 1 T=
   ueq s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" a text column's UCASE compared by != is its upper" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(UCASE(?x) != 'A') }"
   TYPED-STORE al PAIR-SQL {: une:str :}
   une s\" (upper(t1.o COLLATE \"pg_unicode_fast\") <> " STR:COUNT-SUB 1 T=
   une s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" a text column's LCASE compared by = with a column keeps its bound"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x . ?t <urn:n> ?y FILTER(LCASE(?x) = ?y) }"
   TYPED-STORE al PAIR-SQL {: lcol:str :}
   lcol s" THEN sparql.lcase(t" STR:COUNT-SUB 1 T=
   lcol s" lower(" STR:COUNT-SUB 0 T=
   s" a text column's UCASE right of < keeps its bound" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER('A' < UCASE(?x)) }"
   TYPED-STORE al PAIR-SQL {: uord:str :}
   uord s" THEN sparql.ucase(t" STR:COUNT-SUB 1 T=
   uord s" upper(" STR:COUNT-SUB 0 T=
   s" REGEX of a text column and an ASCII pattern is `~` of it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(REGEX(?x, '^a.c', 'i')) }"
   TYPED-STORE al PAIR-SQL {: ascii:str :}
   ascii s\" COLLATE \"pg_unicode_fast\" ~ sparql.regex_operand(" STR:COUNT-SUB
   1 T=
   ascii s" sparql.regex(" STR:COUNT-SUB 0 T=
   s" REGEX of a text column and a non-ASCII pattern is the generic call"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(REGEX(?x, 'é', 'i')) }"
   TYPED-STORE al PAIR-SQL s" sparql.regex(" STR:COUNT-SUB 1 T= ;

\ TYPED-STORE with `fragments` f on t.n's text column.
: FRAGMENTS-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   TYPED-STORE s\" {\"col\": \"o\", \"shape\": \"txt\", \"notnull\": true, \"indexed\": true}"
   s\" {\"col\": \"o\", \"shape\": \"txt\", \"notnull\": true, \"fragments\": \"f\", \"indexed\": true}"
   out PAIR-REPLACE out VEC:BYTES ;

\ A text match of a column with `fragments` f and a literal with a byte above
\ 0x7F tests f of both beside the plain match; an ASCII literal, or a column
\ without `fragments`, has the plain match alone.
: TEST-TEXT-FRAGMENTS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al FRAGMENTS-STORE {: fs:str :}
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(CONTAINS(?x, '京都')) }"
   {: qc:str :}
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(STRSTARTS(?x, 'ab')) }"
   {: qs:str :}
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(LCASE(?x) = 'tür') }"
   {: ql:str :}
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(CONTAINS(LCASE(?x), 'tür')) }"
   {: qk:str :}
   s" CONTAINS of a non-ASCII literal tests the column's fragments" T-LABEL
   qc fs al PAIR-SQL
   s\" CASE WHEN f($1,true) IS NULL THEN (t1.o COLLATE \"pg_unicode_fast\" LIKE $2) ELSE (f(t1.o,false) @> f($1,true) AND t1.o COLLATE \"pg_unicode_fast\" LIKE $2) END"
   STR:COUNT-SUB 1 T=
   s" STRSTARTS of an ASCII literal is the plain LIKE" T-LABEL
   qs fs al PAIR-SQL qs TYPED-STORE al PAIR-SQL T$=
   s" LCASE = a non-ASCII literal tests the column's fragments" T-LABEL
   ql fs al PAIR-SQL
   s\" CASE WHEN f($1,true) IS NULL THEN (upper(lower(t1.o COLLATE \"pg_unicode_fast\")) = upper(lower(t.txt($2) COLLATE \"pg_unicode_fast\")) AND lower(t1.o COLLATE \"pg_unicode_fast\") = t.txt($2)) ELSE (f(t1.o,false) @> f($1,true) AND lower(t1.o COLLATE \"pg_unicode_fast\") = t.txt($2)) END"
   STR:COUNT-SUB 1 T=
   s" CONTAINS of LCASE and a non-ASCII literal tests the column's fragments"
   T-LABEL
   qk fs al PAIR-SQL
   s\" CASE WHEN f($1,true) IS NULL THEN (upper(lower(t1.o COLLATE \"pg_unicode_fast\")) LIKE upper(lower($2 COLLATE \"pg_unicode_fast\")) AND lower(t1.o COLLATE \"pg_unicode_fast\") LIKE $2) ELSE (f(t1.o,false) @> f($1,true) AND lower(t1.o COLLATE \"pg_unicode_fast\") LIKE $2) END"
   STR:COUNT-SUB 1 T=
   s" without fragments a text match is the plain one" T-LABEL
   qc TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($3,t.term(t2.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.n AS t1 WHERE (t1.o COLLATE \"pg_unicode_fast\" LIKE $1) AND t1.s IS NOT NULL) AS t2 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   qs TYPED-STORE al PAIR-SQL s" CASE WHEN" STR:COUNT-SUB 0 T=
   ql TYPED-STORE al PAIR-SQL s" CASE WHEN" STR:COUNT-SUB 0 T= ;

\ Objects of t.a: a column whose shape may hold any term.
: ANY-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"node\": {\"in\": \"t.node\", \"out\": \"t.node_term\"}}, \"sources\": [{\"from\": \"t.a\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"node\", \"notnull\": true, \"indexed\": true}}]}" ;

\ STR of a variable whose shape holds IRIs alone or literals alone is
\ native text: its term's `value`, or a text column itself.
: TEST-STR-NATIVE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a string test of an IRI's STR is a LIKE of its value" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(STRSTARTS(STR(?s), 'u')) }"
   TYPED-STORE al PAIR-SQL {: iri:str :}
   iri s\" ->>'value') COLLATE \"pg_unicode_fast\" LIKE $"
   STR:COUNT-SUB 1 T=
   iri s" sparql.str(" STR:COUNT-SUB 0 T=
   s" a bound of an IRI's STR is its value's bytes" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(STRSTARTS(?x, CONCAT(STR(?s), 'a'))) }"
   TYPED-STORE al PAIR-SQL s" octet_length(((" STR:COUNT-SUB 1 T=
   s" a string test of an IRI's STR's LCASE is a LIKE of its lower" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(CONTAINS(LCASE(STR(?s)), 'u')) }"
   TYPED-STORE al PAIR-SQL {: low:str :}
   low s\" ->>'value') COLLATE \"pg_unicode_fast\") LIKE $" STR:COUNT-SUB 1 T=
   low s" CASE WHEN" STR:COUNT-SUB 0 T=
   s" a string test of a text column's STR is a LIKE of it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(STRSTARTS(STR(?x), 'A')) }"
   TYPED-STORE al PAIR-SQL {: txt:str :}
   txt s\" (t1.o COLLATE \"pg_unicode_fast\" LIKE $" STR:COUNT-SUB 1 T=
   txt s" sparql.str(" STR:COUNT-SUB 0 T=
   s" a string test of STR of any term is the generic call" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:a> ?x FILTER(STRSTARTS(STR(?x), 'A')) }"
   ANY-STORE al PAIR-SQL {: any:str :}
   any s" sparql.str(" STR:COUNT-SUB 1 T=
   any s" LIKE" STR:COUNT-SUB 0 T=
   s" a string test of an IRI's STR is native with no string root" T-LABEL
   s\" ASK { ?s <urn:a> ?x FILTER(CONTAINS(STR(?s), \"x\")) }"
   ANY-STORE al PAIR-SQL
   s\" SELECT a.d FROM (SELECT $2||CASE WHEN EXISTS(SELECT FROM t.a AS t1 WHERE (((t.term(t1.s))->>'value') COLLATE \"pg_unicode_fast\" LIKE $1) AND t1.s IS NOT NULL) THEN 'true}' ELSE 'false}' END AS d) AS a WHERE sparql.within(octet_length(a.d),1048576) IS NOT NULL"
   T$=
   s" REGEX of an IRI's STR is `~` of its value" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(REGEX(STR(?s), '^u')) }"
   TYPED-STORE al PAIR-SQL {: re:str :}
   re s\" ->>'value') COLLATE \"pg_unicode_fast\" ~ sparql.regex_operand("
   STR:COUNT-SUB 1 T=
   re s" sparql.regex(" STR:COUNT-SUB 0 T= ;

: TEST-SCALAR-NATIVE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" SUBSTR of a text column is substring of it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(SUBSTR(?x, 2, 3) = 'bc') }"
   TYPED-STORE al PAIR-SQL {: sub:str :}
   sub s" WHERE (substring(t1.o FROM 2 FOR 3) = t.txt($1))" STR:COUNT-SUB
   1 T=
   sub s" sparql.substr(" STR:COUNT-SUB 0 T=
   s" a bound SUBSTR of a text column is a text column" T-LABEL
   s" SELECT ?s (SUBSTR(?x, 2) AS ?y) WHERE { ?s <urn:n> ?x }"
   TYPED-STORE al PAIR-SQL {: bound:str :}
   bound s" t.txt_term(t2.v2)" STR:COUNT-SUB 1 T=
   bound s" (substring(t1.o FROM 2)) AS v2" STR:COUNT-SUB 1 T=
   s" SUBSTR from 0 stays generic" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(SUBSTR(?x, 0, 3) = 'bc') }"
   TYPED-STORE al PAIR-SQL s" sparql.substr(" STR:COUNT-SUB 1 T=
   s" a GROUP BY key of SUBSTR groups by substring" T-LABEL
   s" SELECT ?z (COUNT(*) AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY (SUBSTR(STR(?s), 1, 3) AS ?z)"
   TYPED-STORE al PAIR-SQL
   s" GROUP BY substring(((t.term(t1.s))->>'value') FROM 1 FOR 3))"
   STR:COUNT-SUB 1 T=
   s" a GROUP BY key of a numeric variable groups by its column" T-LABEL
   s" SELECT ?y (COUNT(*) AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY (?x AS ?y)"
   TYPED-STORE al PAIR-SQL s" GROUP BY t1.o)" STR:COUNT-SUB 1 T=
   s" each branch of a union groups by its two expression keys" T-LABEL
   s" SELECT ?k ?j (COUNT(*) AS ?c) WHERE { { ?s <urn:w> ?x } UNION { ?s <urn:n> ?y } } GROUP BY (STR(?s) AS ?k) (COALESCE(?x, ?y) AS ?j)"
   TYPED-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(56+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.txt_term(t5.v3),$3,COALESCE(t.num_term(t5.v4_0),t.txt_term(t5.v4_1)),$4,t.num_term(t5.v5)))::text AS b FROM (SELECT t4.v3 AS v3, t4.v4_0 AS v4_0, t4.v4_1 AS v4_1, (t4.a0) AS v5 FROM (SELECT t3.v3 AS v3, t3.v4_0 AS v4_0, t3.v4_1 AS v4_1, coalesce(sum(t3.a0),0)::numeric AS a0 FROM (SELECT ((t.term(t1.s))->>'value') AS v3, (CASE WHEN (t1.o IS NOT NULL) THEN t1.o ELSE NULL END) AS v4_0, (CASE WHEN (t1.o IS NOT NULL) THEN NULL ELSE NULL::text END) AS v4_1, count(*) AS a0 FROM t.w AS t1 WHERE t1.s IS NOT NULL GROUP BY ((t.term(t1.s))->>'value'),(CASE WHEN (t1.o IS NOT NULL) THEN t1.o ELSE NULL END),(CASE WHEN (t1.o IS NOT NULL) THEN NULL ELSE NULL::text END) UNION ALL SELECT ((t.term(t2.s))->>'value'), (CASE WHEN (NULL::numeric IS NOT NULL) THEN NULL::numeric ELSE NULL END), (CASE WHEN (NULL::numeric IS NOT NULL) THEN NULL ELSE t2.o END), count(*) FROM t.n AS t2 WHERE t2.s IS NOT NULL GROUP BY ((t.term(t2.s))->>'value'),(CASE WHEN (NULL::numeric IS NOT NULL) THEN NULL::numeric ELSE NULL END),(CASE WHEN (NULL::numeric IS NOT NULL) THEN NULL ELSE t2.o END)) AS t3 GROUP BY t3.v3,t3.v4_0,t3.v4_1) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" xsd:integer of a text column reads its trimmed digits" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(<http://www.w3.org/2001/XMLSchema#integer>(?x) > 3) }"
   TYPED-STORE al PAIR-SQL {: cast:str :}
   cast s" WHERE (sparql.text_integer(t1.o) > sparql.numeric($1))"
   STR:COUNT-SUB 1 T=
   cast s" sparql.cast(" STR:COUNT-SUB 0 T=
   s" xsd:integer of a numeric column truncates it" T-LABEL
   s" SELECT ?s (<http://www.w3.org/2001/XMLSchema#integer>(?x) AS ?y) WHERE { ?s <urn:w> ?x }"
   TYPED-STORE al PAIR-SQL s" (trunc(t1.o)) AS v2" STR:COUNT-SUB 1 T= ;

: TEST-SELECT-NATIVE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" COALESCE of numeric columns is coalesce of them" T-LABEL
   s" SELECT ?z WHERE { ?s <urn:w> ?x OPTIONAL { ?t <urn:w> ?y } BIND(COALESCE(?y, ?x) AS ?z) }"
   TYPED-STORE al PAIR-SQL s" (coalesce(t1.o,t2.o)) AS v4" STR:COUNT-SUB 1 T=
   s" COALESCE of a numeric and a text column is a spread" T-LABEL
   s" SELECT ?z WHERE { ?s <urn:w> ?x OPTIONAL { ?s <urn:n> ?y } BIND(COALESCE(?y, ?x) AS ?z) }"
   TYPED-STORE al PAIR-SQL {: co:str :}
   co s" (CASE WHEN (t1.o IS NOT NULL) THEN NULL ELSE t2.o END) AS v3_0"
   STR:COUNT-SUB 1 T=
   co s" COALESCE(t.num_term(t3.v3_0),t.txt_term(t3.v3_1))" STR:COUNT-SUB 1 T=
   s" IF of a numeric and a text column is a spread" T-LABEL
   s" SELECT ?z WHERE { ?s <urn:w> ?x . ?s <urn:n> ?y BIND(IF(?x > 2, ?x, ?y) AS ?z) }"
   TYPED-STORE al PAIR-SQL
   s" (CASE (t1.o > sparql.numeric($1)) WHEN true THEN NULL WHEN false THEN t2.o END) AS v3_1"
   STR:COUNT-SUB 1 T=
   s" IF of a volatile test is one CASE, not a spread" T-LABEL
   s" SELECT ?z WHERE { ?s <urn:w> ?n . ?s <urn:n> ?t BIND(IF(RAND() < 0.5, ?n, ?t) AS ?z) }"
   TYPED-STORE al PAIR-SQL {: coin:str :}
   coin s" sparql.rand(" STR:COUNT-SUB 1 T=
   coin s" v3_0" STR:COUNT-SUB 0 T=
   s" IF whose test the holds settle is its branch" T-LABEL
   s" SELECT ?z WHERE { ?s <urn:w> ?x BIND(IF(ISNUMERIC(?x), ?s, ?x) AS ?z) }"
   TYPED-STORE al PAIR-SQL {: static:str :}
   static s" t1.s AS v2" STR:COUNT-SUB 1 T=
   static s" CASE" STR:COUNT-SUB 0 T=
   s" a term equal to an IRI compares JSONB" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> ?x FILTER(IRI(CONCAT('urn:', STR(?x))) = <urn:5>) }"
   TYPED-STORE al PAIR-SQL {: eq:str :}
   eq s" NULL::text) = $3)" STR:COUNT-SUB 1 T=
   eq s" sparql.equal(" STR:COUNT-SUB 0 T=
   s" a term IN IRIs is a JSONB IN" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:w> ?x FILTER(IRI(CONCAT('urn:', STR(?x))) IN (<urn:5>, <urn:6>)) }"
   TYPED-STORE al PAIR-SQL {: listed:str :}
   listed s" NULL::text) IN ($3,$4))" STR:COUNT-SUB 1 T=
   listed s" sparql.in(" STR:COUNT-SUB 0 T=
   s" DATATYPE of a numeric column reads its term's" T-LABEL
   s" SELECT ?s (DATATYPE(?x) AS ?d) WHERE { ?s <urn:w> ?x }"
   TYPED-STORE al PAIR-SQL
   s" (jsonb_build_object('type','uri','value',(t.num_term(t1.o))->>'datatype')) AS v2"
   STR:COUNT-SUB 1 T= ;

\ Objects: t.f's a `cols` of six roots, t.l's and t.p's an IRI column, t.u's
\ a text column.
: CHOICE-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\", \"http://www.w3.org/2001/XMLSchema#decimal\"], \"type\": \"numeric\"}, \"flag\": {\"in\": \"t.flag\", \"out\": \"t.flag_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#boolean\"], \"type\": \"boolean\"}, \"day\": {\"in\": \"t.day\", \"out\": \"t.day_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#date\"], \"day\": \"t.day_of\"}, \"ts\": {\"in\": \"t.ts\", \"out\": \"t.ts_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#dateTime\"], \"type\": \"timestamptz\"}}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:v\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}, {\"col\": \"o_num\", \"shape\": \"num\", \"indexed\": true}, {\"col\": \"o_bool\", \"shape\": \"flag\", \"indexed\": true}, {\"col\": \"o_day\", \"shape\": \"day\", \"indexed\": true}, {\"col\": \"o_ts\", \"shape\": \"ts\", \"indexed\": true}], \"notnull\": true}}, {\"from\": \"t.l\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:line\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:un\"}}, \"o\": {\"col\": \"o\", \"shape\": \"str\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.p\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ Each expression's form is decided once: the census's queries on which
\ the classifiers disagreed each write the one native form.
: TEST-CHOICE-FORMS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" COALESCE of STR of an IRI and a plain string is native text" T-LABEL
   s\" SELECT ?k WHERE { ?s <urn:line> ?line BIND(COALESCE(STR(?line), \"\") AS ?k) }"
   CHOICE-STORE al PAIR-SQL
   s" (coalesce(((t.term(t1.o))->>'value'),t.txt($1))) AS v2"
   STR:COUNT-SUB 1 T=
   s" STR of a spread through a BIND is compared as text" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:v> ?v BIND(STR(?v) AS ?x) FILTER(?x != \"a\") }"
   CHOICE-STORE al PAIR-SQL {: str:str :}
   str s" sparql.equal(" STR:COUNT-SUB 0 T=
   str s"  END)) <> t.txt($1))" STR:COUNT-SUB 1 T=
   s" CONCAT of SUBSTR of STR is native" T-LABEL
   s\" SELECT ?c WHERE { ?s <urn:line> ?line BIND(CONCAT(SUBSTR(STR(?line), 1, 2), \"x\") AS ?c) }"
   CHOICE-STORE al PAIR-SQL
   s" (''||substring(((t.term(t2.v1))->>'value') FROM 1 FOR 2)||$1)"
   STR:COUNT-SUB 1 T=
   s" CONCAT of an IF of two STRs is native" T-LABEL
   s\" SELECT ?c WHERE { ?s <urn:line> ?line . ?s <urn:p> ?p OPTIONAL { ?s <urn:un> ?un } BIND(CONCAT(IF(BOUND(?un), STR(?line), STR(?p)), \"x\") AS ?c) }"
   CHOICE-STORE al PAIR-SQL
   s" (''||(CASE (t4.v3 IS NOT NULL) WHEN true THEN ((t.term(t4.v1))->>'value') WHEN false THEN ((t.term(t4.v2))->>'value') END)||$1)"
   STR:COUNT-SUB 1 T=
   s" CONTAINS of SUBSTR of STR is a LIKE" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:line> ?line FILTER(CONTAINS(SUBSTR(STR(?line), 1, 2), \"x\")) }"
   CHOICE-STORE al PAIR-SQL {: sub:str :}
   sub s" sparql.contains(" STR:COUNT-SUB 0 T=
   sub s\" (substring(((t.term(t1.o))->>'value') FROM 1 FOR 2) COLLATE \"pg_unicode_fast\" LIKE $1)"
   STR:COUNT-SUB 1 T=
   s" CONTAINS of an IF of two STRs is a LIKE" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:line> ?line . ?s <urn:p> ?p OPTIONAL { ?s <urn:un> ?un } FILTER(CONTAINS(IF(BOUND(?un), STR(?line), STR(?p)), \"x\")) }"
   CHOICE-STORE al PAIR-SQL {: either:str :}
   either s" sparql.contains(" STR:COUNT-SUB 0 T=
   either s\" END) COLLATE \"pg_unicode_fast\" LIKE $1)"
   STR:COUNT-SUB 1 T=
   s" a nested IF keeps the spread as it does through a BIND" T-LABEL
   s\" SELECT ?a WHERE { ?s <urn:line> ?line . ?s <urn:p> ?p . ?s <urn:v> ?v OPTIONAL { ?s <urn:un> ?un } BIND(IF(BOUND(?un), IF(BOUND(?un), ?v, ?line), ?p) AS ?a) }"
   CHOICE-STORE al PAIR-SQL
   s" WHEN true THEN t4.o_ts WHEN false THEN NULL END) WHEN false THEN NULL END) AS v5_5"
   STR:COUNT-SUB 1 T=
   s\" SELECT ?a WHERE { ?s <urn:line> ?line . ?s <urn:p> ?p . ?s <urn:v> ?v OPTIONAL { ?s <urn:un> ?un } BIND(IF(BOUND(?un), ?v, ?line) AS ?i) BIND(IF(BOUND(?un), ?i, ?p) AS ?a) }"
   CHOICE-STORE al PAIR-SQL
   s" WHEN true THEN t4.o_ts WHEN false THEN NULL END) WHEN false THEN NULL END) AS v6_5"
   STR:COUNT-SUB 1 T=
   s" a nested COALESCE keeps the spread as it does through a BIND" T-LABEL
   s\" SELECT ?a WHERE { ?s <urn:line> ?line . ?s <urn:p> ?p . ?s <urn:v> ?v OPTIONAL { ?s <urn:un> ?un } BIND(COALESCE(?un, COALESCE(?un, ?v, ?line), ?p) AS ?a) }"
   CHOICE-STORE al PAIR-SQL
   s" THEN t4.o_ts WHEN (t2.o IS NOT NULL) THEN NULL ELSE NULL END) AS v5_5"
   STR:COUNT-SUB 1 T=
   s\" SELECT ?a WHERE { ?s <urn:line> ?line . ?s <urn:p> ?p . ?s <urn:v> ?v OPTIONAL { ?s <urn:un> ?un } BIND(COALESCE(?un, ?v, ?line) AS ?i) BIND(COALESCE(?un, ?i, ?p) AS ?a) }"
   CHOICE-STORE al PAIR-SQL
   s" THEN t4.o_ts ELSE NULL END) ELSE NULL END) AS v6_5"
   STR:COUNT-SUB 1 T=
   s" a comparison bound is a native boolean" T-LABEL
   s\" SELECT ?b WHERE { ?s <urn:line> ?line OPTIONAL { ?s <urn:un> ?un } BIND(?un < \"m\" AS ?b) }"
   CHOICE-STORE al PAIR-SQL {: less:str :}
   less s" sparql.boolean(" STR:COUNT-SUB 0 T=
   less s\" ((t1.o COLLATE \"C\" < t.txt($1))) AS v3" STR:COUNT-SUB 1 T= ;

: TEST-AGGREGATE-VALUES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" COUNT, MIN and SAMPLE of a numeric column are values" T-LABEL
   s" SELECT ?s (COUNT(?x) AS ?c) (COUNT(DISTINCT ?x) AS ?d) (MIN(?x) AS ?lo) (SAMPLE(?x) AS ?a) WHERE { ?s <urn:w> ?x } GROUP BY ?s"
   TYPED-STORE al PAIR-SQL
   s" SELECT t1.s AS v0, any_value(t1.o) AS a0, min(t1.o) AS a1, count(DISTINCT t1.o)::numeric AS a2, count(t1.o)::numeric AS a3 FROM"
   STR:COUNT-SUB 1 T=
   s" MAX of a text column is its max by code point" T-LABEL
   s" SELECT ?s (MAX(?x) AS ?hi) WHERE { ?s <urn:n> ?x } GROUP BY ?s"
   TYPED-STORE al PAIR-SQL
   s\" $3,t.txt_term(t3.v2)))::text AS b FROM (SELECT t2.v0 AS v0, (t2.a0) AS v2 FROM (SELECT t1.s AS v0, max(t1.o COLLATE \"C\") COLLATE \"default\" AS a0 FROM"
   STR:COUNT-SUB 1 T=
   s" MIN of an instant column is its min" T-LABEL
   s" SELECT ?s (MIN(?x) AS ?lo) WHERE { ?s <urn:i> ?x } GROUP BY ?s"
   TYPED-STORE al PAIR-SQL
   s" $3,t.ts_term(t3.v2)))::text AS b FROM (SELECT t2.v0 AS v0, (t2.a0) AS v2 FROM (SELECT t1.s AS v0, min(t1.o) AS a0 FROM"
   STR:COUNT-SUB 1 T=
   s" HAVING and ORDER BY read COUNT natively" T-LABEL
   s" SELECT ?s (COUNT(?x) AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY ?s HAVING(COUNT(?x) > 1) ORDER BY ?c"
   TYPED-STORE al PAIR-SQL {: read:str :}
   read s" WHERE (t2.a0 > sparql.numeric($2))" STR:COUNT-SUB 1 T=
   read s" (t2.a0) AS o0" STR:COUNT-SUB 1 T=
   s" COUNT read as a term is its out" T-LABEL
   s" SELECT ?s (COUNT(?x) + 1 AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY ?s"
   TYPED-STORE al PAIR-SQL s" sparql.arithmetic($2,t.num_term(t2.a0),$3)"
   STR:COUNT-SUB 1 T=
   s" GROUP_CONCAT of a numeric column is text of its terms' values"
   T-LABEL
   s" SELECT ?s (GROUP_CONCAT(?x) AS ?c) WHERE { ?s <urn:w> ?x } GROUP BY ?s"
   TYPED-STORE al PAIR-SQL
   s" CASE WHEN sparql.concat_bound(t.num_term(c5),$2,1048576) THEN coalesce(string_agg(t.num_term(c5)->>'value',$2 ORDER BY 1),'') END AS a0 FROM (SELECT t1.s AS v0, t1.o AS v1, t1.o AS c5 FROM"
   STR:COUNT-SUB 1 T=
   s" GROUP_CONCAT DISTINCT of a text column keeps its first by the column"
   T-LABEL
   s" SELECT ?s (GROUP_CONCAT(DISTINCT ?x; SEPARATOR=',') AS ?c) WHERE { ?s <urn:n> ?x } GROUP BY ?s"
   TYPED-STORE al PAIR-SQL {: first:str :}
   first s" sparql.normalize(" STR:COUNT-SUB 0 T=
   first s" row_number() OVER (PARTITION BY t2.v0,c5) AS f5" STR:COUNT-SUB
   1 T=
   first s" THEN coalesce(string_agg(CASE WHEN f5=1 THEN c5 END,$2 ORDER BY 1),'') END"
   STR:COUNT-SUB 1 T=
   s" a GROUP_CONCAT's group key holds its value" T-LABEL
   s" SELECT ?z (GROUP_CONCAT(?x) AS ?c) WHERE { ?s <urn:n> ?x } GROUP BY (SUBSTR(?x, 1, 2) AS ?z)"
   TYPED-STORE al PAIR-SQL {: key:str :}
   key s" substring(t1.o FROM 1 FOR 2) AS k17,t1.o AS c5" STR:COUNT-SUB 1 T=
   key s" jsonb_build_object($3,t.txt_term(t4.v2)," STR:COUNT-SUB 1 T= ;

\ How often sql calls a kind or datatype function or a TYPED-STORE
\ shape's `out`.
: KIND-CALLS ( str -- n )
   {: sql:str :}
   s" sparql.isiri( sparql.isliteral( sparql.isnumeric( sparql.isblank( sparql.datatype( sparql.lang( t.term( t.num_term( t.txt_term( t.ts_term("
   {: calls:str :}
   0 calls STR:SPACE 0 begin STR:SPLIT-NEXT while {: c:str next:n :}
      sql c STR:COUNT-SUB +
      calls STR:SPACE next
   repeat 2drop ;

\ The query, its xsd prefix declared, on TYPED-STORE.
: KIND-SQL ( str ^ALLOC:allocator -- str )
   {: q:str al:^ :}
   al 0 [type] u8 VEC:NEW {: text:^ :}
   s" PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> " text VEC:APPEND
   q text VEC:APPEND text VEC:BYTES TYPED-STORE al PAIR-SQL ;

\ A kind test, DATATYPE, LANG or DATATYPE = an IRI of a native variable
\ is answered from its shape's holds, building no term.
: TEST-KIND-HOLDS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a native variable's kind is its shape's" T-LABEL
   s" ASK { ?s <urn:w> ?x FILTER(isNumeric(?x) && isLiteral(?x) && !isIRI(?x) && !isURI(?x) && !isBlank(?x) && isIRI(?s) && !isLiteral(?s) && !isNumeric(?s)) }"
   al KIND-SQL KIND-CALLS 0 T=
   s" ASK { ?s <urn:n> ?x . ?s <urn:i> ?y FILTER(!isNumeric(?x) && !isNumeric(?y)) }"
   al KIND-SQL KIND-CALLS 0 T=
   s" a native variable's DATATYPE and LANG are its shape's" T-LABEL
   s" ASK { ?s <urn:i> ?x FILTER(sameTerm(DATATYPE(?x), LANG(?x)) || sameTerm(DATATYPE(?s), LANG(?s))) }"
   al KIND-SQL {: terms:str :}
   terms KIND-CALLS 0 T=
   terms s\" {\"type\":\"uri\",\"value\":\"http://www.w3.org/2001/XMLSchema#dateTime\"}"
   STR:COUNT-SUB 1 T=
   terms s\" {\"type\":\"literal\",\"value\":\"\"}" STR:COUNT-SUB 1 T=
   s" DATATYPE = an IRI of a native variable is its shape's" T-LABEL
   s" ASK { ?s <urn:n> ?x FILTER(DATATYPE(?x) = xsd:string && xsd:integer != DATATYPE(?x) && DATATYPE(?s) = xsd:string) }"
   al KIND-SQL {: equal:str :}
   equal KIND-CALLS 0 T=  equal s" sparql.equal(" STR:COUNT-SUB 0 T=
   s" an OPTIONAL variable's answer is NULL where it is unbound" T-LABEL
   s\" ASK { ?s <urn:w> ?y OPTIONAL { ?s <urn:n> ?x } FILTER(isLiteral(?x) && DATATYPE(?x) = xsd:string && sameTerm(LANG(?x), \"\")) }"
   al KIND-SQL {: maybe:str :}
   maybe KIND-CALLS 0 T=
   maybe s"  IS NOT NULL THEN true END)" STR:COUNT-SUB 2 T=
   maybe s\"  IS NOT NULL THEN E'{\"type\":\"literal\",\"value\":\"\"}'::jsonb END)"
   STR:COUNT-SUB 1 T= ;

: HEAVY-TEXT-CALL ( n -- str )
   3 mod {: j:n :}
   j 0= if s" LCASE(" exit then
   j 1 = if s" CONCAT('a'," exit then
   s" UCASE(" ;

\ CONTAINS of k calls of LCASE, CONCAT('a', …) and UCASE in turn, each
\ inside the one before, of a text column.
: HEAVY-TEXT-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" ASK { ?s <urn:n> ?x FILTER(CONTAINS(" q VEC:APPEND
   k 0 ?do i HEAVY-TEXT-CALL q VEC:APPEND loop
   s" ?x" q VEC:APPEND  q s" )" k HEAVY-REPEAT
   s" , 'q')) }" q VEC:APPEND ;

: TEST-TEXT-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   TYPED-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   253 s" text nest" store q sql [: HEAVY-TEXT-NEST ;] HEAVY-FAMILY ;

\ fn of k+1 calls of SUBSTR of a text column, no two beside each other alike.
: HEAVY-SUBSTRS ( ^VEC:vector<u8> n str -- ) {: q:^ k:n fn:str :}
   s" SELECT (" q VEC:APPEND  fn q VEC:APPEND
   k 1+ 0 ?do
      i 0= if s" (" else s" ," then q VEC:APPEND
      s" SUBSTR(?x," q VEC:APPEND  i 9 mod 1+ FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop
   s" ) AS ?z) WHERE { ?s <urn:n> ?x }" q VEC:APPEND ;

: TEST-SUBSTRS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   TYPED-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   1255 s" concat substrs" store q sql [: s" CONCAT" HEAVY-SUBSTRS ;]
   HEAVY-FAMILY
   1255 s" coalesce substrs" store q sql [: s" COALESCE" HEAVY-SUBSTRS ;]
   HEAVY-FAMILY ;

\ arg reads ?x, a text column.
: HEAVY-CONCAT-OF ( ^VEC:vector<u8> n str -- ) {: q:^ k:n arg:str :}
   s" SELECT (CONCAT(" q VEC:APPEND
   k 1+ 0 ?do i 0<> if s" ," q VEC:APPEND then arg q VEC:APPEND loop
   s" ) AS ?z) WHERE { ?s <urn:n> ?x }" q VEC:APPEND ;

: HEAVY-COALESCE-OF ( ^VEC:vector<u8> n str -- ) {: q:^ k:n arg:str :}
   s" SELECT (COALESCE(" q VEC:APPEND
   k 1+ 0 ?do i 0<> if s" ," q VEC:APPEND then arg q VEC:APPEND loop
   s" ) AS ?z) WHERE { ?s <urn:n> ?x }" q VEC:APPEND ;

\ arg reads ?x and ?w, text columns.
: HEAVY-COALESCE-W ( ^VEC:vector<u8> n str -- ) {: q:^ k:n arg:str :}
   s" SELECT (COALESCE(" q VEC:APPEND
   k 1+ 0 ?do i 0<> if s" ," q VEC:APPEND then arg q VEC:APPEND loop
   s" ) AS ?z) WHERE { ?s <urn:n> ?x . ?s <urn:n> ?w }" q VEC:APPEND ;

: TEST-CALL-ARGS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   TYPED-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   1255 s" concat coalesces" store q sql [: s" COALESCE(?x)" HEAVY-CONCAT-OF ;]
   HEAVY-FAMILY
   1255 s" concat strs of str" store q sql
   [: s" STR(STR(?x))" HEAVY-CONCAT-OF ;] HEAVY-FAMILY
   8167 s" coalesce constants" store q sql [: s" 1" HEAVY-COALESCE-OF ;]
   HEAVY-FAMILY
   5444 s" coalesce variables" store q sql [: s" ?x" HEAVY-COALESCE-OF ;]
   HEAVY-FAMILY
   1255 s" concat ifs" store q sql [: s" IF(?x,?x,?x)" HEAVY-CONCAT-OF ;]
   HEAVY-FAMILY
   1255 s" coalesce ifs" store q sql [: s" IF(?x,?x,?x)" HEAVY-COALESCE-OF ;]
   HEAVY-FAMILY
   603 s" coalesce ifs of a comparison" store q sql
   [: s" IF(?x>?w,CONCAT(?w,?x),?x)" HEAVY-COALESCE-W ;] HEAVY-FAMILY ;

\ STR of an EXISTS is written apart while the EXISTS's group builds in a
\ region of its own: the EXISTS's text comes out whole.
: TEST-APART-EXISTS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" STR of an EXISTS written apart keeps the EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = STR(EXISTS { ?s <urn:un> ?w })) }"
   CHOICE-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t3.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.u AS t1 WHERE (t1.o = ((t.flag_term(EXISTS (SELECT 1 FROM t.u AS t2 WHERE t2.s = t1.s)))->>'value')) AND t1.s IS NOT NULL) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a COALESCE of STR of an EXISTS keeps the EXISTS" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(CONTAINS(COALESCE(STR(EXISTS { ?s <urn:un> ?w }), ?o), \"b\")) }"
   CHOICE-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($3,t.term(t3.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.u AS t1 WHERE (coalesce(((t.flag_term(EXISTS (SELECT 1 FROM t.u AS t2 WHERE t2.s = t1.s)))->>'value'),t1.o) COLLATE \"pg_unicode_fast\" LIKE $1) AND t1.s IS NOT NULL) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

\ k STR calls, each inside the one before, of ?x, a text column: each call
\ is written in a region of its own while the ones around it are open.
: HEAVY-STR-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT (" q VEC:APPEND  q s" STR(" k HEAVY-REPEAT
   s" ?x" q VEC:APPEND  q s" )" k HEAVY-REPEAT
   s"  AS ?z) WHERE { ?s <urn:n> ?x }" q VEC:APPEND ;

: TEST-STR-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   TYPED-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   255 s" str nest" store q sql [: HEAVY-STR-NEST ;] HEAVY-FAMILY ;

\ ?y, a number, leaves no call native text, so each is the generic call.
: HEAVY-GENERIC-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?z WHERE { ?s <urn:w> ?y . ?s <urn:n> ?x BIND(" q VEC:APPEND
   k 0 ?do s" CONCAT(" q VEC:APPEND q s" ?x," 16 HEAVY-REPEAT loop
   s" ?y" q VEC:APPEND  q s" ,'a')" k HEAVY-REPEAT
   s"  AS ?z) }" q VEC:APPEND ;

: TEST-GENERIC-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   TYPED-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   254 s" generic text nest" store q sql [: HEAVY-GENERIC-NEST ;] HEAVY-FAMILY ;

\ A FILTER of k calls, each inside the one before, of a text column, then
\ tail; a call is open, its argument, then close.
: NEST-FILTER ( str str str n ^VEC:vector<u8> -- )
   {: open:str close:str tail:str k:n q:^ :}
   s" SELECT ?s WHERE { ?s <urn:n> ?x FILTER(" q VEC:APPEND
   q open k HEAVY-REPEAT  s" ?x" q VEC:APPEND  q close k HEAVY-REPEAT
   tail q VEC:APPEND  s" ) }" q VEC:APPEND ;

\ A chain of k BINDs, ?v1 the call of a text column and each ?vI after
\ it the call of the one before.
: NEST-CHAIN ( str str n ^VEC:vector<u8> -- )
   {: open:str close:str k:n q:^ :}
   s" SELECT ?v" q VEC:APPEND  k FMT:INT$ q VEC:APPEND
   s"  WHERE { ?s <urn:n> ?x" q VEC:APPEND
   k 0 ?do
      s"  BIND(" q VEC:APPEND  open q VEC:APPEND
      i 0= if s" ?x" q VEC:APPEND
      else s" ?v" q VEC:APPEND  i FMT:INT$ q VEC:APPEND then
      close q VEC:APPEND  s"  AS ?v" q VEC:APPEND
      i 1+ FMT:INT$ q VEC:APPEND  s" )" q VEC:APPEND
   loop s"  }" q VEC:APPEND ;

\ The length of the query's statement on TYPED-STORE, which calls
\ neither generic form.
: NATIVE-LEN ( ^VEC:vector<u8> ^ALLOC:allocator -- n ) {: q:^ al:^ :}
   q VEC:BYTES TYPED-STORE al PAIR-SQL {: sql:str :}
   sql s" sparql.cast(" STR:COUNT-SUB 0 T=
   sql s" sparql.substr(" STR:COUNT-SUB 0 T=
   sql STR:LEN ;

: FILTER-LEN ( str str str n ^ALLOC:allocator -- n )
   {: open:str close:str tail:str k:n al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   open close tail k q NEST-FILTER  q al NATIVE-LEN ;

: CHAIN-LEN ( str str n ^ALLOC:allocator -- n )
   {: open:str close:str k:n al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   open close k q NEST-CHAIN  q al NATIVE-LEN ;

\ Lengths at 6, 7 and 8 levels grow by the same amount at each.
: EVEN-GROWTH ( n n n -- ) {: six:n seven:n eight:n :}
   eight seven -  seven six -  T= ;

: FILTER-GROWTH ( str str str ^ALLOC:allocator -- )
   {: open:str close:str tail:str al:^ :}
   open close tail 6 al FILTER-LEN  open close tail 7 al FILTER-LEN
   open close tail 8 al FILTER-LEN  EVEN-GROWTH ;

: CHAIN-GROWTH ( str str ^ALLOC:allocator -- )
   {: open:str close:str al:^ :}
   open close 6 al CHAIN-LEN  open close 7 al CHAIN-LEN
   open close 8 al CHAIN-LEN  EVEN-GROWTH ;

\ The length of the statement of k FILTERs, each comparing a text column
\ with LCASE of STR of an EXISTS that holds the next.
: EXISTS-LEN ( n ^ALLOC:allocator -- n )
   {: k:n al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT ?s WHERE { " q VEC:APPEND
   q s" ?s <urn:un> ?o FILTER(?o = LCASE(STR(EXISTS { " k HEAVY-REPEAT
   s" ?s <urn:un> ?o" q VEC:APPEND  q s"  })))" k HEAVY-REPEAT
   s"  }" q VEC:APPEND
   q VEC:BYTES CHOICE-STORE al PAIR-SQL STR:LEN ;

: TEST-NATIVE-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" <http://www.w3.org/2001/XMLSchema#integer>(" {: cast:str :}
   s" a FILTER of nested xsd:integer grows linearly" T-LABEL
   cast s" )" s"  > 3" al FILTER-GROWTH
   s" a BIND chain of xsd:integer grows linearly" T-LABEL
   cast s" )" al CHAIN-GROWTH
   s" a FILTER of nested SUBSTR grows linearly" T-LABEL
   s" SUBSTR(" s" , 1)" s"  = 'a'" al FILTER-GROWTH
   s" a BIND chain of SUBSTR grows linearly" T-LABEL
   s" SUBSTR(" s" , 1)" al CHAIN-GROWTH
   s" nested CONCAT of IF grows linearly" T-LABEL
   s" CONCAT(IF(?x != 'b', " s" , 'c'), 'd')" s"  = 'a'" al FILTER-GROWTH
   s" nested LCASE of COALESCE of CONCAT of STR grows linearly" T-LABEL
   s" LCASE(COALESCE(CONCAT(STR(" s" ), 'c'), 'd'))" s"  = 'a'"
   al FILTER-GROWTH
   s" nested LCASE of SUBSTR grows linearly" T-LABEL
   s" LCASE(SUBSTR(" s" , 2))" s"  = 'a'" al FILTER-GROWTH
   s" LCASE of an IF whose test nests it grows linearly" T-LABEL
   s" LCASE(IF(CONTAINS(?x, " s" ), ?x, 'b'))" s"  = 'a'" al FILTER-GROWTH
   s" LCASE of a settled IF of SUBSTR grows linearly" T-LABEL
   s" LCASE(IF(isIRI(?s), SUBSTR(" s" , 1), 'b'))" s"  = 'a'" al FILTER-GROWTH
   s" LCASE of a settled IF of COALESCE of SUBSTR grows linearly" T-LABEL
   s" LCASE(IF(isIRI(?s), COALESCE(SUBSTR(" s" , 1), 'b'), 'c'))" s"  = 'a'"
   al FILTER-GROWTH
   s" a nest of a volatile text calls the generic form" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = LCASE(SUBSTR(LCASE(STR(RAND() < 0.5)), 1))) }"
   CHOICE-STORE al PAIR-SQL {: rand:str :}
   rand s" t2.v1 = ((sparql.lcase(1048576," STR:CONTAINS? TTRUE
   rand s" OFFSET 0) AS a)" STR:COUNT-SUB 0 T=
   s" a text of a volatile EXISTS holds it once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = LCASE(STR(EXISTS { <urn:x:1> <urn:un> ?m FILTER(RAND() < 0.5) }))) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 1 T=
   s" LCASE of STR of an EXISTS is built with no size" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = LCASE(STR(EXISTS { ?s <urn:line> ?m }))) }"
   CHOICE-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t3.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.u AS t1 WHERE (t1.o = sparql.lcase(((t.flag_term(EXISTS (SELECT 1 FROM t.l AS t2 WHERE t2.s = t1.s)))->>'value'))) AND t1.s IS NOT NULL) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" CONCAT of STR of an EXISTS sizes it as a number" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(STR(EXISTS { ?s <urn:line> ?m }), ?o)) }"
   CHOICE-STORE al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t4.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.u AS t1 WHERE (t1.o = (CASE WHEN (0::bigint+5+octet_length(t1.o))<=1048576 THEN (''||((t.flag_term(EXISTS (SELECT 1 FROM t.l AS t2 WHERE t2.s = t1.s)))->>'value')||t1.o) ELSE (sparql.concat(1048576,ARRAY[t.txt_term(((t.flag_term(EXISTS (SELECT 1 FROM t.l AS t3 WHERE t3.s = t1.s)))->>'value')),t.txt_term(t1.o)]::jsonb[],ARRAY[1,2]::int[]))->>'value' END)) AND t1.s IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an IF over EXISTS of one root is native, its EXISTS once" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = IF(EXISTS { ?s <urn:line> ?m }, \"a\", \"b\")) }"
   CHOICE-STORE al PAIR-SQL
   s" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.term(t3.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.u AS t1 WHERE (t1.o = (CASE EXISTS (SELECT 1 FROM t.l AS t2 WHERE t2.s = t1.s) WHEN true THEN t.txt($1) WHEN false THEN t.txt($2) END)) AND t1.s IS NOT NULL) AS t3 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an IF over EXISTS is sized by its larger branch, its EXISTS once" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(IF(EXISTS { ?s <urn:line> ?m }, ?o, \"\"), \"x\")) }"
   CHOICE-STORE al PAIR-SQL {: sized:str :}
   sized s" greatest(coalesce(octet_length(t1.o),0),0)" STR:COUNT-SUB 1 T=
   sized s" EXISTS" STR:COUNT-SUB 2 T=
   s" STR of an IF over EXISTS is sized by its choices' STRs" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(STR(IF(EXISTS { ?s <urn:line> ?m }, ?o, \"\")), \"x\")) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" a COALESCE with an EXISTS arm is sized by its arms" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(COALESCE(STR(EXISTS { ?s <urn:line> ?m }), ?o), \"x\")) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" an IF whose branch is an IF over EXISTS is sized by its branches" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(IF(?o = \"a\", IF(EXISTS { ?s <urn:line> ?m }, ?o, \"\"), ?o), \"x\")) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" STR of STR of an IF over EXISTS is sized by its choices" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(STR(STR(IF(EXISTS { ?s <urn:line> ?m }, ?o, \"\"))), \"x\")) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" a settled IF over an IF over EXISTS is sized by its branch" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(IF(isIRI(?s), IF(EXISTS { ?s <urn:line> ?m }, ?o, \"\"), ?o), \"x\")) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" STR of an IF over EXISTS of a built text sizes it once" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(STR(IF(EXISTS { ?s <urn:line> ?m }, CONCAT(?o,\"y\"), \"\")), \"x\")) }"
   CHOICE-STORE al PAIR-SQL s" sparql.concat(" STR:COUNT-SUB 2 T=
   s" SUBSTR of STR of an EXISTS is sized by its argument" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = CONCAT(SUBSTR(STR(EXISTS { ?s <urn:line> ?m }),1),\"x\")) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" STR of an integer cast of an IF over EXISTS is sized by its argument" T-LABEL
   s\" SELECT ?c WHERE { ?s <urn:un> ?o BIND(CONCAT(?o, STR(<http://www.w3.org/2001/XMLSchema#integer>(IF(EXISTS { ?s <urn:line> ?m }, \"1\", \"22\")))) AS ?c) }"
   CHOICE-STORE al PAIR-SQL s" EXISTS" STR:COUNT-SUB 2 T=
   s" a text of STR of a volatile test draws once" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = LCASE(STR(RAND() < 0.5))) }"
   CHOICE-STORE al PAIR-SQL s" sparql.rand(" STR:COUNT-SUB 1 T=
   s" a settled IF nests only through the arm it takes" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:un> ?o FILTER(?o = LCASE(IF(isIRI(?s), ?o, SUBSTR(LCASE(?o), 1)))) }"
   CHOICE-STORE al PAIR-SQL s" OFFSET 0) AS a)" STR:COUNT-SUB 0 T=
   s" LCASE of STR of an EXISTS that nests it grows linearly" T-LABEL
   2 al EXISTS-LEN  4 al EXISTS-LEN  8 al EXISTS-LEN
   {: two:n four:n eight:n :}
   eight four -  four two - 3 *  < TTRUE ;

\ `REPLACE(x, 'a', 'bI') AS ?rI`, x ?o, or with chain ?r(I-1) after ?r1.
: +REPLACE ( ^VEC:vector<u8> n bool -- ) {: q:^ i:n chain:bool :}
   s" REPLACE(" q VEC:APPEND
   chain i 1 > and if s" ?r" q VEC:APPEND  i 1- FMT:INT$ q VEC:APPEND
   else s" ?o" q VEC:APPEND then
   s" , 'a', 'b" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
   s" ') AS ?r" q VEC:APPEND  i FMT:INT$ q VEC:APPEND ;

\ k BINDs of +REPLACE over a text column.
: HEAVY-REPLACE-BINDS ( ^VEC:vector<u8> n bool -- ) {: q:^ k:n chain:bool :}
   s" SELECT * WHERE { ?s <urn:n> ?o" q VEC:APPEND
   k 1+ 1 ?do
      s"  BIND(" q VEC:APPEND  q i chain +REPLACE  s" )" q VEC:APPEND
   loop s"  }" q VEC:APPEND ;

\ k SELECT expressions of +REPLACE over a text column.
: HEAVY-REPLACE-SELECT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?s" q VEC:APPEND
   k 1+ 1 ?do
      s"  (" q VEC:APPEND  q i false +REPLACE  s" )" q VEC:APPEND
   loop s"  WHERE { ?s <urn:n> ?o }" q VEC:APPEND ;

: HEAVY-RAND-SELECT ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT ?s" q VEC:APPEND
   k 1+ 1 ?do
      s"  (RAND() AS ?x" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop s"  WHERE { ?s <urn:n> ?o }" q VEC:APPEND ;

: HEAVY-RAND-BINDS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s <urn:n> ?o" q VEC:APPEND
   k 1+ 1 ?do
      s"  BIND(RAND() AS ?x" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s" )" q VEC:APPEND
   loop s"  }" q VEC:APPEND ;

: TEST-VOLATILE-FILTERS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a volatile conjunct tests a stand of its group, the other the scan" T-LABEL
   s\" SELECT ?s ?t WHERE { { ?s <urn:n> ?o FILTER(?o = \"x\" && RAND() < 0.5) } ?s <urn:w> ?t }"
   TYPED-STORE al PAIR-SQL
   s" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.term(t7.v0),$5,t.num_term(t7.v2)))::text AS b FROM (SELECT t5.v0 AS v0, t6.o AS v2 FROM (SELECT t4.v0 AS v0, t4.v1 AS v1 FROM (WITH t3 AS MATERIALIZED (SELECT t2.v0 AS v0, t2.v1 AS v1 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE (t1.o = t.txt($1)) AND t1.s IS NOT NULL OFFSET 0) AS t2 WHERE sparql.relation('<',sparql.rand(),$2)) SELECT * FROM t3) AS t4) AS t5 CROSS JOIN t.w AS t6 WHERE t5.v0 = t6.s) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an OPTIONAL's volatile conjunct tests a stand of its pairs" T-LABEL
   s" SELECT ?s ?t WHERE { ?s <urn:n> ?o OPTIONAL { ?s <urn:w> ?t FILTER(?t > 3 && RAND() < 0.5) } }"
   TYPED-STORE al PAIR-SQL
   s" WITH t3 AS MATERIALIZED (SELECT t2.s AS v0, row_number() OVER () AS rn FROM t.n AS t2 WHERE t2.s IS NOT NULL),t4 AS MATERIALIZED (SELECT * FROM (SELECT t6.v0 AS v0, t6.v2 AS v2, t6.rn AS rn FROM (SELECT t5.*, t1.o AS v2 FROM t3 AS t5 CROSS JOIN t.w AS t1 WHERE t5.v0 = t1.s) AS t6 WHERE (t6.v2 > sparql.numeric($1)) OFFSET 0) AS t10 WHERE sparql.relation('<',sparql.rand(),$2)) SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($4,t.term(t12.v0),$5,t.num_term(t12.v2)))::text AS b FROM (SELECT t11.v0 AS v0, t11.v2 AS v2 FROM (SELECT t9.v0 AS v0, t9.v2 AS v2 FROM t4 AS t9 UNION ALL SELECT t7.v0, NULL::numeric FROM (SELECT (w.r).* FROM (SELECT u.r, count(*) OVER (PARTITION BY u.rn) AS k FROM (SELECT n.*::record AS r, n.rn FROM t3 AS n UNION ALL SELECT NULL, t8.rn FROM t4 AS t8) AS u) AS w WHERE w.k = 1) AS t7) AS t11) AS t12 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a by-branch OPTIONAL in a volatile FILTER's EXISTS keeps its CTEs, which read the row tested" T-LABEL
   s" SELECT * WHERE { FILTER(RAND() < 2 && EXISTS { ?s <urn:n> ?o OPTIONAL { { ?s <urn:w> ?t } UNION { ?s <urn:i> ?x } FILTER(RAND() < 2) } }) }"
   TYPED-STORE al PAIR-SQL {: fx:str :}
   fx s" EXISTS (SELECT 1 FROM (WITH " STR:COUNT-SUB 1 T=
   fx s" num_nulls(t1.*)>=0" STR:COUNT-SUB 1 T=
   s" a by-branch OPTIONAL in a volatile BIND's EXISTS keeps its CTEs, which read the row tested" T-LABEL
   s" SELECT ?x WHERE { BIND(IF(RAND() < 2 && EXISTS { ?s <urn:n> ?o OPTIONAL { { ?s <urn:w> ?t } UNION { ?s <urn:i> ?x } FILTER(RAND() < 2) } }, 1, 0) AS ?x) }"
   TYPED-STORE al PAIR-SQL {: bx:str :}
   bx s" EXISTS (SELECT 1 FROM (WITH " STR:COUNT-SUB 1 T=
   bx s" num_nulls(t1.*)>=0" STR:COUNT-SUB 1 T=
   s" a volatile conjunct its implied equality tests alone writes no other" T-LABEL
   al 0 [type] u8 VEC:NEW {: untyped:^ :}
   TYPED-STORE s\" , \"type\": \"text\"" s" " untyped PAIR-REPLACE
   s\" SELECT ?s WHERE { ?s <urn:n> ?o FILTER(IF(ISLITERAL(?o), ?o, STRUUID()) = \"x\") }"
   untyped VEC:BYTES al PAIR-SQL
   s"  WHERE t2.v1 = t.txt($1)) AS t3" STR:COUNT-SUB 1 T= ;

\ Values evaluated once in a lateral, a stand or a volatile run's CTE; k built
\ or volatile BINDs or SELECT expressions compile within HEAVY-MAP.
: TEST-EVALUATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a run of BINDs reads a stand through one lateral, and one reading it opens the next" T-LABEL
   s" SELECT * WHERE { ?s <urn:n> ?o BIND(REPLACE(?o,'a','b') AS ?r1) BIND(UCASE(?o) AS ?u) BIND(STR(?r1) AS ?c) BIND(REPLACE(?c,'a','c') AS ?r2) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $4||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(70+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($5,t.term(t6.v0),$6,t.txt_term(t6.v1),$7,t6.v2,$8,t.txt_term(t6.v3),$9,t6.v4,$10,t6.v5))::text AS b FROM (SELECT t2.v0 AS v0, t2.v1 AS v1, t3.v2 AS v2, t3.v3 AS v3, t4.v4 AS v4, t5.v5 AS v5 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE t1.s IS NOT NULL OFFSET 0) AS t2 CROSS JOIN LATERAL (SELECT sparql.replace(1048576,t.txt_term(t2.v1),$1,$2) AS v2, (CASE WHEN least(3::bigint*octet_length(t2.v1),1048577)<=1048576 THEN sparql.ucase(t2.v1) ELSE (sparql.ucase(1048576,t.txt_term(t2.v1)))->>'value' END) AS v3 OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT sparql.str(t3.v2) AS v4 OFFSET 0) AS t4 CROSS JOIN LATERAL (SELECT sparql.replace(1048576,t4.v4,$1,$3) AS v5 OFFSET 0) AS t5) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a run of three volatile SELECT expressions is read through one CTE" T-LABEL
   s" SELECT (RAND() AS ?a) (RAND() AS ?b) (RAND() AS ?c) WHERE { ?s <urn:n> ?o }"
   TYPED-STORE al PAIR-SQL {: run:str :}
   run s" AS MATERIALIZED" STR:COUNT-SUB 1 T=
   run s" sparql.rand(" STR:COUNT-SUB 3 T=
   s" a FILTER reads a volatile value from its CTE before the next is bound"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:n> ?o BIND(COALESCE(RAND(), 1) AS ?a) FILTER(?a != 7) BIND(RAND() AS ?b) }"
   TYPED-STORE al PAIR-SQL s" sparql.rand(" STR:COUNT-SUB 2 T=
   s" a built BIND past a join reads a stand holding the join" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o . ?s <urn:w> ?t BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t5.v0),$3,t.txt_term(t5.v3)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v3 AS v3 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 CROSS JOIN t.w AS t2 WHERE t1.s = t2.s OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v3 OFFSET 0) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a built BIND under a FILTER EXISTS reads a stand holding it" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o . FILTER EXISTS { ?s <urn:w> 5 } BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t5.v0),$4,t.txt_term(t5.v2)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v2 AS v2 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s AND t2.o = $1::numeric) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v2 OFFSET 0) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a SELECT expression over a FILTER EXISTS reads a stand holding it" T-LABEL
   s" SELECT ?s (UCASE(?o) AS ?u) WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> 5 } }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t5.v0),$4,t.txt_term(t5.v2)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v2 AS v2 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s AND t2.o = $1::numeric) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v2 OFFSET 0) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a FILTER EXISTS of unbound variables goes into the stand" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o . FILTER EXISTS { ?s <urn:w> ?t2 } BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t5.v0),$3,t.txt_term(t5.v2)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v2 AS v2 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v2 OFFSET 0) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a FILTER EXISTS of a blank node goes into the stand" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o . FILTER EXISTS { ?s <urn:w> [] } BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t5.v0),$3,t.txt_term(t5.v2)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v2 AS v2 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v2 OFFSET 0) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an OPTIONAL's EXISTS of unbound variables goes into the stand" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:i> ?x OPTIONAL { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } BIND(UCASE(?o) AS ?u) } }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t6.v0),$3,t.txt_term(t6.v3)))::text AS b FROM (SELECT t5.s AS v0, t4.v3 AS v3 FROM t.i AS t5 LEFT JOIN ((SELECT t1.s AS v0, t1.o AS v2 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v2),1048577)<=1048576 THEN sparql.ucase(t3.v2) ELSE (sparql.ucase(1048576,t.txt_term(t3.v2)))->>'value' END) AS v3 OFFSET 0) AS t4) ON t5.s = t3.v0 WHERE t5.s IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an OPTIONAL's EXISTS reading an outer variable stays in the ON" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:w> ?t2 OPTIONAL { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t2 } BIND(UCASE(?o) AS ?u) } }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t6.v0),$3,t.txt_term(t6.v3)))::text AS b FROM (SELECT t4.s AS v0, t3.v3 AS v3 FROM t.w AS t4 LEFT JOIN ((SELECT t1.s AS v0, t1.o AS v2 FROM t.n AS t1 WHERE t1.s IS NOT NULL OFFSET 0) AS t2 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t2.v2),1048577)<=1048576 THEN sparql.ucase(t2.v2) ELSE (sparql.ucase(1048576,t.txt_term(t2.v2)))->>'value' END) AS v3 OFFSET 0) AS t3) ON t4.s = t2.v0 AND EXISTS (SELECT 1 FROM t.w AS t5 WHERE t5.s = t4.s AND t5.o = t4.o) WHERE t4.s IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS reading a substituted variable its group binds goes into the stand" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:i> ?t FILTER EXISTS { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> 5 } BIND(UCASE(?o) AS ?u) FILTER(?u != \"\") } }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(48+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.term(t6.v0)))::text AS b FROM (SELECT t1.s AS v0 FROM t.i AS t1 WHERE EXISTS (SELECT 1 FROM (SELECT t2.o AS v2 FROM t.n AS t2 WHERE t2.s = t1.s AND EXISTS (SELECT 1 FROM t.w AS t3 WHERE t3.s = t1.s AND t3.o = $1::numeric) OFFSET 0) AS t4 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t4.v2),1048577)<=1048576 THEN sparql.ucase(t4.v2) ELSE (sparql.ucase(1048576,t.txt_term(t4.v2)))->>'value' END) AS v3 OFFSET 0) AS t5 WHERE (t5.v3 <> t.txt($2))) AND t1.s IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" of two FILTERs, only the early one goes into the stand" T-LABEL
   s\" SELECT ?s ?u WHERE { ?s <urn:n> ?o FILTER(?u != \"\") FILTER EXISTS { ?s <urn:w> ?t2 } BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t5.v0),$4,t.txt_term(t5.v2)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v2 AS v2 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v2 OFFSET 0) AS t4 WHERE (t4.v2 <> t.txt($1))) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS reading a variable bound later stays out of the stand" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } BIND(UCASE(?o) AS ?u) ?s <urn:w> ?t }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t6.v0),$3,t.txt_term(t6.v3)))::text AS b FROM (SELECT t2.v0 AS v0, t3.v3 AS v3 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE t1.s IS NOT NULL OFFSET 0) AS t2 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t2.v1),1048577)<=1048576 THEN sparql.ucase(t2.v1) ELSE (sparql.ucase(1048576,t.txt_term(t2.v1)))->>'value' END) AS v3 OFFSET 0) AS t3 CROSS JOIN t.w AS t4 WHERE t2.v0 = t4.s AND EXISTS (SELECT 1 FROM t.w AS t5 WHERE t5.s = t2.v0 AND t5.o = t4.o)) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS reading a variable an arm binds stays out of the CTE" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } { ?s <urn:w> ?t } UNION { ?s <urn:i> ?x } }"
   TYPED-STORE al PAIR-SQL
   s\" WITH t4 AS NOT MATERIALIZED (SELECT t3.s AS v0 FROM t.n AS t3 WHERE t3.s IS NOT NULL) SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t9.v0),$3,t.ts_term(t9.v3)))::text AS b FROM (SELECT t7.v0 AS v0, t7.v3 AS v3 FROM (SELECT t5.*, t1.o AS v2, NULL::timestamptz AS v3 FROM t4 AS t5 CROSS JOIN t.w AS t1 WHERE t5.v0 = t1.s UNION ALL SELECT t6.*, NULL::numeric, t2.o FROM t4 AS t6 CROSS JOIN t.i AS t2 WHERE t6.v0 = t2.s) AS t7 WHERE (CASE WHEN t7.v2 IS NOT NULL THEN EXISTS (SELECT 1 FROM t.w AS t8 WHERE t8.s = t7.v0 AND t8.o = t7.v2) ELSE EXISTS (SELECT 1 FROM t.w AS t8 WHERE t8.s = t7.v0) END)) AS t9 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS of variables no arm binds goes into the arms' CTE" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> ?t } { ?s <urn:w> ?y } UNION { ?s <urn:i> ?x } }"
   TYPED-STORE al PAIR-SQL
   s\" WITH t5 AS NOT MATERIALIZED (SELECT t3.s AS v0 FROM t.n AS t3 WHERE EXISTS (SELECT 1 FROM t.w AS t4 WHERE t4.s = t3.s) AND t3.s IS NOT NULL) SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t9.v0),$3,t.ts_term(t9.v3)))::text AS b FROM (SELECT t8.v0 AS v0, t8.v3 AS v3 FROM (SELECT t6.*, NULL::timestamptz AS v3 FROM t5 AS t6 CROSS JOIN t.w AS t1 WHERE t6.v0 = t1.s UNION ALL SELECT t7.*, t2.o FROM t5 AS t7 CROSS JOIN t.i AS t2 WHERE t7.v0 = t2.s) AS t8) AS t9 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS before a by-branch OPTIONAL goes into the CTE its branches join" T-LABEL
   s" SELECT ?s ?x WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> 5 } OPTIONAL { { ?s <urn:w> ?t } UNION { ?s <urn:i> ?x } } }"
   TYPED-STORE al PAIR-SQL
   s\" WITH t5 AS MATERIALIZED (SELECT t3.s AS v0, row_number() OVER () AS rn FROM t.n AS t3 WHERE EXISTS (SELECT 1 FROM t.w AS t4 WHERE t4.s = t3.s AND t4.o = $1::numeric) AND t3.s IS NOT NULL),t6 AS MATERIALIZED (SELECT t9.v0 AS v0, t9.v3 AS v3, t9.rn AS rn FROM (SELECT t7.*, NULL::timestamptz AS v3 FROM t5 AS t7 CROSS JOIN t.w AS t1 WHERE t7.v0 = t1.s UNION ALL SELECT t8.*, t2.o FROM t5 AS t8 CROSS JOIN t.i AS t2 WHERE t8.v0 = t2.s) AS t9) SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t14.v0),$4,t.ts_term(t14.v3)))::text AS b FROM (SELECT t13.v0 AS v0, t13.v3 AS v3 FROM (SELECT t12.v0 AS v0, t12.v3 AS v3 FROM t6 AS t12 UNION ALL SELECT t10.v0, NULL::timestamptz FROM (SELECT (w.r).* FROM (SELECT u.r, count(*) OVER (PARTITION BY u.rn) AS k FROM (SELECT n.*::record AS r, n.rn FROM t5 AS n UNION ALL SELECT NULL, t11.rn FROM t6 AS t11) AS u) AS w WHERE w.k = 1) AS t10) AS t13) AS t14 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an unread built BIND makes no stand and no column" T-LABEL
   s" SELECT ?s ?u WHERE { ?s <urn:n> ?o . FILTER EXISTS { ?s <urn:w> 5 } BIND(UCASE(?o) AS ?d) BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t5.v0),$4,t.txt_term(t5.v3)))::text AS b FROM (SELECT t3.v0 AS v0, t4.v3 AS v3 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s AND t2.o = $1::numeric) AND t1.s IS NOT NULL OFFSET 0) AS t3 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t3.v1),1048577)<=1048576 THEN sparql.ucase(t3.v1) ELSE (sparql.ucase(1048576,t.txt_term(t3.v1)))->>'value' END) AS v3 OFFSET 0) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a FILTER that holds early goes into a stand before the next built BIND" T-LABEL
   s\" SELECT ?s ?u WHERE { ?s <urn:n> ?o BIND(COALESCE(UCASE(?o), \"\") AS ?a) FILTER(?a != \"x\") BIND(UCASE(?a) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($4,t.term(t6.v0),$5,t.txt_term(t6.v3)))::text AS b FROM (SELECT t4.v0 AS v0, t5.v3 AS v3 FROM (SELECT t2.v0 AS v0, t3.v2 AS v2 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE t1.s IS NOT NULL OFFSET 0) AS t2 CROSS JOIN LATERAL (SELECT coalesce((CASE WHEN least(3::bigint*octet_length(t2.v1),1048577)<=1048576 THEN sparql.ucase(t2.v1) ELSE (sparql.ucase(1048576,t.txt_term(t2.v1)))->>'value' END),t.txt($1)) AS v2 OFFSET 0) AS t3 WHERE (t3.v2 <> t.txt($2)) OFFSET 0) AS t4 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t4.v2),1048577)<=1048576 THEN sparql.ucase(t4.v2) ELSE (sparql.ucase(1048576,t.txt_term(t4.v2)))->>'value' END) AS v3 OFFSET 0) AS t5) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a built BIND past a nested group with MINUS reads a stand holding it" T-LABEL
   s" SELECT ?s ?u WHERE { { ?s <urn:n> ?o MINUS { ?s <urn:w> 5 } } BIND(UCASE(?o) AS ?u) }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t6.v0),$4,t.txt_term(t6.v2)))::text AS b FROM (SELECT t4.v0 AS v0, t5.v2 AS v2 FROM (SELECT t3.v0 AS v0, t3.v1 AS v1 FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.n AS t1 WHERE NOT EXISTS (SELECT 1 FROM t.w AS t2 WHERE t2.s = t1.s AND t2.o = $1::numeric OFFSET 0) AND t1.s IS NOT NULL) AS t3 OFFSET 0) AS t4 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t4.v1),1048577)<=1048576 THEN sparql.ucase(t4.v1) ELSE (sparql.ucase(1048576,t.txt_term(t4.v1)))->>'value' END) AS v2 OFFSET 0) AS t5) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a SELECT expression over a sub-select reads a stand holding it" T-LABEL
   s" SELECT ?s (UCASE(?o) AS ?u) WHERE { { SELECT ?s ?o WHERE { ?s <urn:n> ?o FILTER EXISTS { ?s <urn:w> 5 } } } }"
   TYPED-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t7.v2),$4,t.txt_term(t7.v4)))::text AS b FROM (SELECT t5.v2 AS v2, t6.v4 AS v4 FROM (SELECT t4.v2 AS v2, t4.v3 AS v3 FROM (SELECT t2.s AS v2, t2.o AS v3 FROM t.n AS t2 WHERE EXISTS (SELECT 1 FROM t.w AS t3 WHERE t3.s = t2.s AND t3.o = $1::numeric) AND t2.s IS NOT NULL) AS t4 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t5.v3),1048577)<=1048576 THEN sparql.ucase(t5.v3) ELSE (sparql.ucase(1048576,t.txt_term(t5.v3)))->>'value' END) AS v4 OFFSET 0) AS t6) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a reader of copied EXISTS values reads them from one stand" T-LABEL
   s\" SELECT ?piece WHERE { ?c <urn:line> ?g . ?g <urn:p> ?t . ?t <urn:un> ?o BIND(NOT EXISTS { ?c <urn:line> ?g1 FILTER(STR(?g1) < STR(?g)) } AS ?fg) BIND(NOT EXISTS { ?g <urn:p> ?t3 FILTER(STR(?t3) < STR(?t)) } AS ?ft) BIND(NOT EXISTS { ?g <urn:p> ?t4 FILTER(STR(?t4) > STR(?t)) } AS ?lt) BIND(!(?ft && ?lt) AS ?many) BIND(CONCAT(IF(?ft, CONCAT(IF(?fg, \"\", \" and \"), IF(?many, \"(\", \"\")), \" or \"), ?o, IF(?lt && ?many, \")\", \"\")) AS ?piece) }"
   CHOICE-STORE al PAIR-SQL
   s\" SELECT $7||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($8,t.txt_term(t10.v11)))::text AS b FROM (SELECT t9.v11 AS v11 FROM (SELECT t3.o AS v3, (NOT EXISTS (SELECT 1 FROM t.l AS t4 WHERE t4.s = t1.s AND (((t.term(t4.o))->>'value') COLLATE \"C\" < ((t.term(t1.o))->>'value')))) AS v4, (NOT EXISTS (SELECT 1 FROM t.p AS t5 WHERE t5.s = t1.o AND (((t.term(t5.o))->>'value') COLLATE \"C\" < ((t.term(t2.o))->>'value')))) AS v6, (NOT EXISTS (SELECT 1 FROM t.p AS t6 WHERE t6.s = t1.o AND (((t.term(t6.o))->>'value') COLLATE \"C\" > ((t.term(t2.o))->>'value')))) AS v8 FROM t.l AS t1 CROSS JOIN t.p AS t2 CROSS JOIN t.u AS t3 WHERE t1.o = t2.s AND t2.o = t3.s AND t1.s IS NOT NULL OFFSET 0) AS t7 CROSS JOIN LATERAL (SELECT (NOT (t7.v6 AND t7.v8)) AS v10 OFFSET 0) AS t8 CROSS JOIN LATERAL (SELECT (CASE WHEN (0::bigint+6+octet_length(t7.v3)+1)<=1048576 THEN (''||(CASE t7.v6 WHEN true THEN (''||(CASE t7.v4 WHEN true THEN t.txt($1) WHEN false THEN t.txt($2) END)||(CASE t8.v10 WHEN true THEN t.txt($3) WHEN false THEN t.txt($1) END)) WHEN false THEN $4 END)||t7.v3||(CASE (t7.v8 AND t8.v10) WHEN true THEN t.txt($5) WHEN false THEN t.txt($1) END)) ELSE (sparql.concat(1048576,ARRAY[(CASE t7.v6 WHEN true THEN sparql.concat(1048576,ARRAY[t.txt_term((CASE t7.v4 WHEN true THEN t.txt($1) WHEN false THEN t.txt($2) END)),t.txt_term((CASE t8.v10 WHEN true THEN t.txt($3) WHEN false THEN t.txt($1) END))]::jsonb[],ARRAY[1,2]::int[]) WHEN false THEN $6 END),t.txt_term(t7.v3),t.txt_term((CASE (t7.v8 AND t8.v10) WHEN true THEN t.txt($5) WHEN false THEN t.txt($1) END))]::jsonb[],ARRAY[1,2,3]::int[]))->>'value' END) AS v11 OFFSET 0) AS t9) AS t10 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an IF of a copied EXISTS value reads it from a stand" T-LABEL
   s\" SELECT ?u ?x WHERE { ?s <urn:un> ?n . ?s <urn:line> ?k . ?k <urn:un> ?l BIND(UCASE(?n) AS ?u) BIND(EXISTS { ?s <urn:p> ?q } AS ?b) BIND(CONCAT(?n, IF(?b, ?l, \"\")) AS ?x) }"
   CHOICE-STORE al PAIR-SQL
   s\" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.txt_term(t9.v4),$4,t.txt_term(t9.v7)))::text AS b FROM (SELECT t7.v4 AS v4, t8.v7 AS v7 FROM (SELECT t4.v1 AS v1, t4.v3 AS v3, t5.v4 AS v4, (EXISTS (SELECT 1 FROM t.p AS t6 WHERE t6.s = t4.v0)) AS v5 FROM (SELECT t1.s AS v0, t1.o AS v1, t3.o AS v3 FROM t.u AS t1 CROSS JOIN t.l AS t2 CROSS JOIN t.u AS t3 WHERE t1.s = t2.s AND t2.o = t3.s OFFSET 0) AS t4 CROSS JOIN LATERAL (SELECT (CASE WHEN least(3::bigint*octet_length(t4.v1),1048577)<=1048576 THEN sparql.ucase(t4.v1) ELSE (sparql.ucase(1048576,t.txt_term(t4.v1)))->>'value' END) AS v4 OFFSET 0) AS t5 OFFSET 0) AS t7 CROSS JOIN LATERAL (SELECT (CASE WHEN (0::bigint+octet_length(t7.v1)+octet_length((CASE t7.v5 WHEN true THEN t7.v3 WHEN false THEN t.txt($1) END)))<=1048576 THEN (''||t7.v1||(CASE t7.v5 WHEN true THEN t7.v3 WHEN false THEN t.txt($1) END)) ELSE (sparql.concat(1048576,ARRAY[t.txt_term(t7.v1),t.txt_term((CASE t7.v5 WHEN true THEN t7.v3 WHEN false THEN t.txt($1) END))]::jsonb[],ARRAY[1,2]::int[]))->>'value' END) AS v7 OFFSET 0) AS t8) AS t9 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a copy reading a copied EXISTS value keeps the enclosing row" T-LABEL
   s\" SELECT ?d ?e WHERE { ?s <urn:un> ?o BIND(EXISTS { ?s <urn:p> ?q } AS ?b) BIND(IF(isIRI(?s), ?o, IF(?b, STR(EXISTS { ?s <urn:line> ?z FILTER(RAND() < 0.5) }), \"\")) AS ?c) BIND(STR(RAND()) AS ?r) BIND(CONCAT(?c, ?r) AS ?d) BIND(STR(RAND()) AS ?e) }"
   CHOICE-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t9.v6,$3,t9.v7))::text AS b FROM (SELECT t8.v6 AS v6, t8.v7 AS v7 FROM (WITH t7 AS MATERIALIZED (SELECT t6.v6 AS v6, sparql.str(sparql.rand()) AS v7 FROM (WITH t4 AS MATERIALIZED (SELECT t3.v1 AS v4, sparql.str(sparql.rand()) AS v5 FROM (SELECT t1.s AS v0, t1.o AS v1, (EXISTS (SELECT 1 FROM t.p AS t2 WHERE t2.s = t1.s)) AS v2 FROM t.u AS t1 WHERE t1.s IS NOT NULL OFFSET 0) AS t3) SELECT * FROM t4) AS t5 CROSS JOIN LATERAL (SELECT sparql.concat(1048576,ARRAY[t.txt_term(t5.v4),t5.v5]::jsonb[],ARRAY[1,2]::int[]) AS v6 OFFSET 0) AS t6) SELECT * FROM t7) AS t8) AS t9 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a copied EXISTS value read after a volatile run needs no stand" T-LABEL
   s\" SELECT ?r ?x WHERE { ?s <urn:un> ?o BIND(EXISTS { ?s <urn:p> ?q } AS ?b) BIND(RAND() AS ?r) BIND(IF(?b, \"y\", \"n\") AS ?x) }"
   CHOICE-STORE al PAIR-SQL
   s\" SELECT $3||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($4,t5.v4,$5,t.txt_term(t5.v5)))::text AS b FROM (SELECT t4.v4 AS v4, ((CASE t4.v2 WHEN true THEN t.txt($1) WHEN false THEN t.txt($2) END)) AS v5 FROM (WITH t3 AS MATERIALIZED (SELECT (EXISTS (SELECT 1 FROM t.p AS t2 WHERE t2.s = t1.s)) AS v2, sparql.rand() AS v4 FROM t.u AS t1 WHERE t1.s IS NOT NULL) SELECT * FROM t3) AS t4) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a copy of an aggregate that calls EXISTS reads no stand" T-LABEL
   s\" SELECT (COUNT(IF(EXISTS { ?s <urn:p> ?q }, 1, 0)) AS ?n) (STR(?n) AS ?m) WHERE { ?s <urn:un> ?o } GROUP BY ?s"
   CHOICE-STORE al PAIR-SQL
   s\" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($4,t.num_term(t4.v3),$5,t.txt_term(t4.v4)))::text AS b FROM (SELECT (t3.a0) AS v3, (((t.num_term((t3.a0)))->>'value')) AS v4 FROM (SELECT t1.s AS v0, count(t.num_term((CASE EXISTS (SELECT 1 FROM t.p AS t2 WHERE t2.s = t1.s) WHEN true THEN t.num($2) WHEN false THEN t.num($3) END)))::numeric AS a0 FROM t.u AS t1 WHERE t1.s IS NOT NULL GROUP BY t1.s) AS t3) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   TYPED-STORE s" {}" arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   252 s" replace binds" store q sql [: false HEAVY-REPLACE-BINDS ;]
   HEAVY-FAMILY
   168 s" replace chain" store q sql [: true HEAVY-REPLACE-BINDS ;]
   HEAVY-FAMILY
   460 s" replace select" store q sql [: HEAVY-REPLACE-SELECT ;] HEAVY-FAMILY
   506 s" rand select" store q sql [: HEAVY-RAND-SELECT ;] HEAVY-FAMILY
   253 s" rand binds" store q sql [: HEAVY-RAND-BINDS ;] HEAVY-FAMILY ;

\ ?v a spread of six roots, ?line an IRI column, ?un an optional text
\ column, on CHOICE-STORE.
: NEST-HEAD ( ^VEC:vector<u8> -- ) {: q:^ :}
   s"  WHERE { ?s <urn:line> ?line . ?s <urn:v> ?v OPTIONAL { ?s <urn:un> ?un }"
   q VEC:APPEND ;

: NEST-OF-V ( str str n ^VEC:vector<u8> -- )
   {: open:str close:str k:n q:^ :}
   q open k HEAVY-REPEAT  s" ?v" q VEC:APPEND  q close k HEAVY-REPEAT ;

: NEST-BIND ( str str n ^VEC:vector<u8> -- )
   {: open:str close:str k:n q:^ :}
   s" SELECT ?a" q VEC:APPEND  q NEST-HEAD  s"  BIND(" q VEC:APPEND
   open close k q NEST-OF-V  s"  AS ?a) }" q VEC:APPEND ;

: NEST-STR ( str str n ^VEC:vector<u8> -- )
   {: open:str close:str k:n q:^ :}
   s" SELECT ?s" q VEC:APPEND  q NEST-HEAD  s"  FILTER(STR(" q VEC:APPEND
   open close k q NEST-OF-V  s\" ) != \"a\") }" q VEC:APPEND ;

\ ?v at level 0, ?cI at level I.
: NEST-VAR ( n ^VEC:vector<u8> -- ) {: i:n q:^ :}
   i 0= if s" ?v" q VEC:APPEND exit then
   s" ?c" q VEC:APPEND  i FMT:INT$ q VEC:APPEND ;

\ A chain of k BINDs, each one level around the variable before it.
: NEST-BINDS ( str str n ^VEC:vector<u8> -- )
   {: open:str close:str k:n q:^ :}
   s" SELECT " q VEC:APPEND  k q NEST-VAR  q NEST-HEAD
   k 0 ?do
      s"  BIND(" q VEC:APPEND  open q VEC:APPEND  i q NEST-VAR
      close q VEC:APPEND  s"  AS " q VEC:APPEND  i 1+ q NEST-VAR
      s" )" q VEC:APPEND
   loop s"  }" q VEC:APPEND ;

: NEST-SQL
   ( str str n [ str str n ^VEC:vector<u8> -- ] ^ALLOC:allocator -- str )
   {: open:str close:str k:n place al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   open close k q place execute
   q VEC:BYTES CHOICE-STORE al PAIR-SQL ;

\ The statement at 16 levels, the lengths at 4, 8 and 16 growing linearly.
: NEST-GROWTH
   ( str str [ str str n ^VEC:vector<u8> -- ] ^ALLOC:allocator -- str )
   {: open:str close:str place al:^ :}
   open close 4 place al NEST-SQL STR:LEN
   open close 8 place al NEST-SQL STR:LEN
   open close 16 place al NEST-SQL {: top:str :}
   top STR:LEN LINEAR-GROWTH  top ;

: NEST-PLACES ( str str [ str -- ] ^ALLOC:allocator -- )
   {: open:str close:str check al:^ :}
   open close [: NEST-BIND ;] al NEST-GROWTH check execute
   open close [: NEST-BINDS ;] al NEST-GROWTH check execute
   open close [: NEST-STR ;] al NEST-GROWTH check execute ;

\ ?v made one term.
: ONE-TERM$ ( -- str )
   s" COALESCE(t.term(t3.o_ref),t.txt_term(t3.o_text),t.num_term(t3.o_num),t.flag_term(t3.o_bool),t.day_term(t3.o_day),t.ts_term(t3.o_ts))" ;

\ ?v's ts root is read as a column, and ?v never made one term.
: SPREAD-KEPT ( str -- ) {: sql:str :}
   sql s" t3.o_ts" STR:COUNT-SUB 0 T<>
   sql ONE-TERM$ STR:COUNT-SUB 0 T= ;

\ ?v is made one term, once.
: ONE-TERM ( str -- ) ONE-TERM$ STR:COUNT-SUB 1 T= ;

\ IF and COALESCE nests over ?v, ?line and ?un, in one BIND, as a BIND
\ chain and in FILTER(STR(nest)), grow linearly in the depth.
: TEST-CHOICE-NESTS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an IF nest grows linearly and keeps the spread" T-LABEL
   s" IF(BOUND(?un), " s" , ?line)" [: SPREAD-KEPT ;] al NEST-PLACES
   s" a COALESCE nest grows linearly and keeps the spread" T-LABEL
   s" COALESCE(?un, " s" , ?line)" [: SPREAD-KEPT ;] al NEST-PLACES
   s" a COALESCE over an IF grows linearly and is generic" T-LABEL
   s" COALESCE(IF(BOUND(?un), " s" , ?line), ?un)" [: ONE-TERM ;] al
   NEST-PLACES ;

\ The query on IN-STORE's urn:word source with Ed between head and tail, E0
\ ?w and Ed IF(CONTAINS(STR(E(d-1)), "x"), ?w, 0).
: IF-TEST-NEST ( str str n ^VEC:vector<u8> -- str )
   {: head:str tail:str d:n q:^ :}
   q 0 VEC:RESIZE  head q VEC:APPEND
   d 0 ?do s" IF(CONTAINS(STR(" q VEC:APPEND loop
   s" ?w" q VEC:APPEND
   d 0 ?do s\" ), \"x\"), ?w, 0)" q VEC:APPEND loop
   tail q VEC:APPEND  q VEC:BYTES ;

\ The nest's statement grows linearly at depths 16, 32 and 64, past the
\ depth where a BIND of it becomes a CTE's column, and compiles at 64 within
\ HEAVY-MAP.
: IF-TEST-GROWTH ( str str ^scoped ^ALLOC:allocator -- )
   {: head:str tail:str sc:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: sql:^ :}
   head tail 16 q IF-TEST-NEST sc sql HEAVY-COMPILE drop TTRUE
   sql VEC:COUNT {: low:n :}
   head tail 32 q IF-TEST-NEST sc sql HEAVY-COMPILE drop TTRUE
   sql VEC:COUNT {: mid:n :}
   head tail 64 q IF-TEST-NEST sc sql HEAVY-COMPILE {: ok:bool peak:n :}
   low mid sql VEC:COUNT LINEAR-GROWTH  ok peak HEAVY-MAP <= and TTRUE ;

\ Whether the query compiles on the store, and how often its statement
\ writes the text.
: COMPILED-COUNT ( str str ^scoped ^ALLOC:allocator -- bool n )
   {: query:str text:str sc:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   query sc sql HEAVY-COMPILE drop  sql VEC:BYTES text STR:COUNT-SUB ;

\ CONTAINS of STR of the text column: E1's test.
: LIKE-TEST$ ( -- str ) s\" COLLATE \"pg_unicode_fast\" LIKE $" ;

\ IFs nested in each other's tests grow linearly under STR; an IF's ORDER BY
\ key, and BOUND and STR of a copied BIND of one, write its test once.
: TEST-IF-TEST-NEST ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   IN-STORE IN-KEYS arena SCOPED-READ {: sc:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" a FILTER of STR of an IF nest grows linearly" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:word> ?w FILTER (CONTAINS(STR("
   s\" ), \"a\")) }" sc al IF-TEST-GROWTH
   s" the ORDER BY key of an IF writes its test once" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:word> ?w } ORDER BY " s" " 1 q IF-TEST-NEST
   LIKE-TEST$ sc al COMPILED-COUNT 1 T= TTRUE
   s" BOUND of a copied BIND of an IF writes its test once" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:word> ?w BIND("
   s"  AS ?e) FILTER(BOUND(?e)) }" 1 q IF-TEST-NEST
   LIKE-TEST$ sc al COMPILED-COUNT 1 T= TTRUE
   s" STR of a copied BIND of an IF writes its test once" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:word> ?w BIND("
   s"  AS ?e) FILTER(STR(?e)) }" 1 q IF-TEST-NEST
   LIKE-TEST$ sc al COMPILED-COUNT 1 T= TTRUE
   s" BOUND of a COALESCE of an IF an EXISTS copies writes its test once"
   T-LABEL
   s\" SELECT ?f WHERE { ?f <urn:word> ?z FILTER EXISTS { ?f <urn:word> ?w BIND(COALESCE(?q, IF(CONTAINS(?w, \"x\"), ?w, ?f)) AS ?e) FILTER(EXISTS { ?f <urn:word> ?w }) FILTER(BOUND(?e)) } }"
   s" sparql.contains(" sc al COMPILED-COUNT 1 T= TTRUE ;

\ Objects: t.c's a `cols` of an id and a text column, then the tail.
: COLS-STORE ( str ^ALLOC:allocator -- str ) {: tail:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.c\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}]"
   out VEC:APPEND tail out VEC:APPEND
   s" }}]}" out VEC:APPEND out VEC:BYTES ;

\ How often the query's statement on the store tests o_ref or o_text.
: EITHER-SET ( str str ^ALLOC:allocator -- n )
   PAIR-SQL s" .o_ref IS NOT NULL OR " STR:COUNT-SUB ;

\ Objects of t.u: urn:p's an id, a fact or a text column, urn:p2's an id,
\ a fact or a number column, each `cols` declared `notnull`.
: TWO-COLS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"fact\": {\"within\": \"id\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\"]}}, \"sources\": [{\"from\": \"t.u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_fact\", \"shape\": \"fact\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}], \"notnull\": true}}, {\"from\": \"t.u\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p2\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_fact\", \"shape\": \"fact\", \"indexed\": true}, {\"col\": \"o_num\", \"shape\": \"num\", \"indexed\": true}], \"notnull\": true}}]}" ;

: TEST-COLS-NOTNULL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" , \"notnull\": true" al COLS-STORE {: held:str :}
   s" " al COLS-STORE {: open:str :}
   s" a notnull cols tests none of its columns set" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s ?p ?o }" {: all:str :}
   s" SELECT ?o WHERE { ?s <urn:p> ?o }" {: one:str :}
   all held al EITHER-SET 0 T=  one held al EITHER-SET 0 T=
   s" a cols not declared notnull tests one set" T-LABEL
   all open al EITHER-SET 1 T=  one open al EITHER-SET 1 T=
   s" a variable over some columns of a notnull cols tests one set" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:p> ?o . ?s <urn:p2> ?o }"
   TWO-COLS-STORE al EITHER-SET 1 T= ;

\ The level reads a fenced variable's spread by the part columns the fence selects.
: TEST-FENCE-SPREAD ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL past a level's eighth table reads its spread's parts" T-LABEL
   s" SELECT * WHERE { ?x <urn:p> ?o0 . ?x <urn:p> ?o1 . ?x <urn:p> ?o2 . ?x <urn:p> ?o3 . ?x <urn:p> ?o4 . ?x <urn:p> ?o5 . ?x <urn:p> ?o6 . ?x <urn:p> ?o7 OPTIONAL { ?x <urn:p> ?o8 } }"
   s" " al COLS-STORE al PAIR-SQL
   s" COALESCE(t.term(t13.v9_0),t.txt_term(t13.v9_1))" STR:COUNT-SUB 1 T= ;

: TEST-NODE-COLS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" , \"notnull\": true" al COLS-STORE {: held:str :}
   s" " al COLS-STORE {: open:str :}
   s" SELECT * WHERE { BIND(<urn:x> AS ?s) ?s <urn:p>* ?o }" {: seeded:str :}
   s" SELECT * WHERE { ?a <urn:p>* ?b }" {: all:str :}
   s" (u.o_ref IS NOT NULL OR " {: either:str :}
   s" a node test reads a cols's subject once, one column set" T-LABEL
   seeded open al PAIR-SQL {: test:str :}
   test s" u.s = t.id(x.k)" STR:COUNT-SUB 1 T=
   test either STR:COUNT-SUB 1 T=
   s" a node CTE reads a cols's subject in one branch, one column set" T-LABEL
   all open al PAIR-SQL {: cte:str :}
   cte s" SELECT t.term(u.s) AS " STR:COUNT-SUB 1 T=
   cte either STR:COUNT-SUB 1 T=
   s" a notnull cols's subject read tests none set" T-LABEL
   seeded held al PAIR-SQL {: held-test:str :}
   held-test s" WHERE u.s = t.id(x.k))" STR:COUNT-SUB 1 T=
   held-test s" u.s = t.id(x.k)" STR:COUNT-SUB 1 T=
   all held al PAIR-SQL {: held-cte:str :}
   held-cte s" SELECT t.term(u.s) AS " STR:COUNT-SUB 1 T=
   held-cte s" FROM t.c AS u WHERE u.s IS NOT NULL UNION" STR:COUNT-SUB 1 T= ;

\ The query, labelled, on EQUAL-STORE: derived tables carry o's parts and
\ only the output, an argument of jsonb_build_object, writes its term.
: CARRIES ( str str ^ALLOC:allocator -- str )
   {: label:str q:str al:^ :}
   label T-LABEL
   q EQUAL-STORE al PAIR-SQL {: got:str :}
   got s" k.text_term(" STR:COUNT-SUB 1 T=
   got s" ,COALESCE(k.text_term(" STR:COUNT-SUB 1 T= got ;

: TEST-CARRIED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union carries a spread of the same roots"
   s" SELECT ?o WHERE { { ?s <urn:p> ?o } UNION { ?t <urn:p> ?o } FILTER(isLiteral(?o)) }"
   al CARRIES drop
   s" a subquery carries a spread"
   s" SELECT ?o WHERE { { SELECT ?o WHERE { ?s <urn:p> ?o } LIMIT 5 } FILTER(isLiteral(?o)) }"
   al CARRIES drop
   s" DISTINCT carries a spread"
   s" SELECT DISTINCT ?o WHERE { ?s <urn:p> ?o }" al CARRIES drop
   s" GROUP BY carries a spread and groups on its parts"
   s" SELECT ?o (COUNT(*) AS ?n) WHERE { ?s <urn:p> ?o } GROUP BY ?o"
   al CARRIES s" GROUP BY t1.o_text,t1.o_num)" STR:COUNT-SUB 1 T= ;

\ Appends a source of urn:p on table t, its subject an id and its object o.
: +OBJECT-SOURCE ( str str ^VEC:vector<u8> -- ) {: t:str o:str out:^ :}
   s\" {\"from\": \"" out VEC:APPEND t out VEC:APPEND
   s\" \", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": " out VEC:APPEND
   o out VEC:APPEND s" }" out VEC:APPEND ;

\ A store of two sources of urn:p, on k.f and k.e, their objects a and b.
: OBJECTS-STORE ( str str ^ALLOC:allocator -- str ) {: a:str b:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}, \"text\": {\"in\": \"k.text\", \"out\": \"k.text_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [" out VEC:APPEND
   s" k.f" a out +OBJECT-SOURCE s" , " out VEC:APPEND
   s" k.e" b out +OBJECT-SOURCE s" ]}" out VEC:APPEND out VEC:BYTES ;

: NATIVE-OBJECT ( -- str ) s\" {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}" ;

: IRI-OBJECT ( -- str )
   s\" {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}" ;

\ The statement of ?o over urn:p on OBJECTS-STORE of a and b.
: OBJECTS-SQL ( str str ^ALLOC:allocator -- str ) {: a:str b:str al:^ :}
   s" SELECT ?o WHERE { ?s <urn:p> ?o }" a b al OBJECTS-STORE al PAIR-SQL ;

\ Statement got carries ?o's native column and IRI-OBJECT's term part.
: CARRIES-CONSTANT ( str -- ) {: got:str :}
   got s" , u.o" STR:COUNT-SUB 1 T=
   got s" , NULL::jsonb" STR:COUNT-SUB 1 T=
   got s\" , k.id(E'{\"type\":\"uri\",\"value\":\"urn:c\"}'::jsonb)"
   STR:COUNT-SUB 1 T=
   got s\" , CASE WHEN k.id(E'{\"type\":\"uri\",\"value\":\"urn:c\"}'::jsonb) IS NULL THEN E'{\"type\":\"uri\",\"value\":\"urn:c\"}'::jsonb END"
   STR:COUNT-SUB 1 T=
   got s" COALESCE(k.id_term(t2.v1_0),t2.v1_1)" STR:COUNT-SUB 1 T= ;

: TEST-CARRIED-CONSTANT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union carries a constant beside a native column as a term part"
   T-LABEL
   NATIVE-OBJECT IRI-OBJECT al OBJECTS-SQL {: a:str :} a CARRIES-CONSTANT
   s" a constant first carries the same columns" T-LABEL
   IRI-OBJECT NATIVE-OBJECT al OBJECTS-SQL {: b:str :} b CARRIES-CONSTANT
   b STR:LEN a STR:LEN T=
   s" a constant the native shape cannot hold is its typed NULL and c"
   T-LABEL
   NATIVE-OBJECT s\" {\"term\": {\"type\": \"literal\", \"value\": \"a\"}}"
   al OBJECTS-SQL
   s\" k.id(NULL::jsonb), E'{\"type\":\"literal\",\"value\":\"a\"}'::jsonb"
   STR:COUNT-SUB 1 T=
   s" constants alone, or beside a spread, stay a term" T-LABEL
   IRI-OBJECT s\" {\"term\": {\"type\": \"uri\", \"value\": \"urn:d\"}}"
   al OBJECTS-SQL s" v1_" STR:COUNT-SUB 0 T=
   s\" {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"text\", \"indexed\": true}]}"
   IRI-OBJECT al OBJECTS-SQL s" v1_" STR:COUNT-SUB 0 T= ;

\ The statement of query q on OBJECTS-STORE of NATIVE-OBJECT and b.
: OBJECT-QUERY-SQL ( str str ^ALLOC:allocator -- str )
   {: q:str b:str al:^ :} q NATIVE-OBJECT b al OBJECTS-STORE al PAIR-SQL ;

: TEST-IRI-COMPARE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" != splits a spread: its id part native, its term part JSONB's"
   T-LABEL
   s" SELECT ?o WHERE { { SELECT DISTINCT ?o WHERE { ?s <urn:p> ?o } } FILTER(?o != <urn:a>) }"
   IRI-OBJECT al OBJECT-QUERY-SQL {: ne:str :}
   ne s" (t4.v2_0 IS NOT NULL AND coalesce(t4.v2_0 <> k.id($1),true))"
   STR:COUNT-SUB 1 T=
   ne s" (t4.v2_0 IS NULL AND (t4.v2_1 <> $1))" STR:COUNT-SUB 1 T=
   s" =, IN and sameTerm split a spread alike" T-LABEL
   s" SELECT ?o WHERE { { SELECT DISTINCT ?o WHERE { ?s <urn:p> ?o } } FILTER(?o = <urn:a> || ?o IN (<urn:b>, <urn:c>) || sameTerm(?o, <urn:d>)) }"
   IRI-OBJECT al OBJECT-QUERY-SQL {: got:str :}
   got s" ((t4.v2_0 IS NOT NULL AND (t4.v2_0 = k.id($1))) OR (t4.v2_0 IS NULL AND (t4.v2_1 = $1)))"
   STR:COUNT-SUB 1 T=
   got s" ((t4.v2_0 IS NOT NULL AND (t4.v2_0 IN (k.id($2),k.id($3)))) OR (t4.v2_0 IS NULL AND (t4.v2_1 IN ($2,$3))))"
   STR:COUNT-SUB 1 T=
   got s" ((t4.v2_0 IS NOT NULL AND (t4.v2_0 = k.id($4))) OR (t4.v2_0 IS NULL AND sparql.sameterm(t4.v2_1,$4)))"
   STR:COUNT-SUB 1 T=
   s" != of a native id column is native" T-LABEL
   s" SELECT ?o WHERE { ?s <urn:p> ?o FILTER(?o != <urn:a>) }"
   NATIVE-OBJECT al OBJECT-QUERY-SQL
   s" WHERE coalesce(t1.v1 <> k.id($1),true))" STR:COUNT-SUB 1 T=
   s" IN of an id column and a list holding a float is generic" T-LABEL
   s" SELECT ?o WHERE { ?s <urn:p> ?o FILTER(?o IN (<urn:a>, 1.5e0)) }"
   NATIVE-OBJECT al OBJECT-QUERY-SQL
   s" sparql.in(" STR:COUNT-SUB 1 T= ;

\ The query's statement on CHOICE-STORE holds want once and builds no term
\ where it compares.
: COMPARES-IRIS ( str str str ^ALLOC:allocator -- )
   {: label:str q:str want:str al:^ :}
   label T-LABEL
   q CHOICE-STORE al PAIR-SQL {: got:str :}
   got want STR:COUNT-SUB 1 T=
   got s"  WHERE " TEXT-AFTER s" t.term(" STR:COUNT-SUB 0 T= ;

: TEST-IRI-COLUMNS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" = of two IRI columns is the columns'"
   s" SELECT ?s WHERE { ?s <urn:line> ?a . ?s <urn:p> ?b FILTER(?a = ?b) }"
   s" (t1.o = t2.o)" al COMPARES-IRIS
   s" != of two IRI columns is the columns'"
   s" SELECT ?s WHERE { ?s <urn:line> ?a . ?s <urn:p> ?b FILTER(?a != ?b) }"
   s" (t1.o <> t2.o)" al COMPARES-IRIS
   s" sameTerm of two IRI columns is the columns'"
   s" SELECT ?s WHERE { ?s <urn:line> ?a . ?s <urn:p> ?b FILTER(sameTerm(?a, ?b)) }"
   s" (t1.o = t2.o)" al COMPARES-IRIS
   s" IN of IRI columns is the columns'"
   s" SELECT ?s WHERE { ?s <urn:line> ?a . ?s <urn:p> ?b FILTER(?a IN (?b, ?s)) }"
   s" (t1.o IN (t2.o,t1.s))" al COMPARES-IRIS
   s" = of an IRI column and a spread compares its IRI column" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:line> ?a . ?s <urn:v> ?b FILTER(?a = ?b) }"
   CHOICE-STORE al PAIR-SQL
   s" ((t2.o_ref IS NOT NULL AND (t1.o = t2.o_ref)) OR (t2.o_ref IS NULL AND sparql.equal("
   STR:COUNT-SUB 1 T=
   s" = of an IRI column and a term is generic" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:line> ?a BIND(IRI(CONCAT(STR(?s), 'x')) AS ?b) FILTER(?a = ?b) }"
   CHOICE-STORE al PAIR-SQL s" sparql.equal(" STR:COUNT-SUB 1 T=
   s" < of two IRI columns is generic" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:line> ?a . ?s <urn:p> ?b FILTER(?a < ?b) }"
   CHOICE-STORE al PAIR-SQL s" sparql.relation(" STR:COUNT-SUB 1 T= ;

\ Subjects: t.b's and t.r's, t.r's in shape id2, whose IRIs shape id holds
\ none of.
: DISJOINT-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"id2\": {\"in\": \"t.id2\", \"out\": \"t.term2\", \"holds\": \"uri\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\"], \"type\": \"numeric\"}}, \"sources\": [{\"from\": \"t.b\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.b\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:v\"}}, \"o\": {\"col\": \"n\", \"shape\": \"num\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.r\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id2\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:r\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ The query's statement on DISJOINT-STORE holds want once and calls no
\ sparql function to compare.
: DECIDES-DISJOINT ( str str str ^ALLOC:allocator -- )
   {: label:str q:str want:str al:^ :}
   label T-LABEL
   q DISJOINT-STORE al PAIR-SQL {: got:str :}
   got want STR:COUNT-SUB 1 T=
   got s" sparql.equal(" STR:COUNT-SUB 0 T=
   got s" sparql.sameterm(" STR:COUNT-SUB 0 T= ;

: TEST-DISJOINT-IRIS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" = of IRI columns of disjoint shapes is false"
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o FILTER(EXISTS { ?m <urn:v> ?v FILTER(?m != ?o) FILTER EXISTS { ?z <urn:r> ?x FILTER(?z = ?m) } } || ?o = <urn:n:1>) }"
   s" FROM t.r AS t3 WHERE false)" al DECIDES-DISJOINT
   s" sameTerm of columns of disjoint shapes is false"
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o FILTER(EXISTS { ?m <urn:v> ?v FILTER(?m != ?o) FILTER EXISTS { ?z <urn:r> ?x FILTER(sameTerm(?z, ?m)) } } || ?o = <urn:n:1>) }"
   s" FROM t.r AS t3 WHERE false)" al DECIDES-DISJOINT
   s" != of disjoint shapes in a condition is the operands' bound test"
   s" SELECT ?m WHERE { ?m <urn:v> ?v OPTIONAL { ?z <urn:r> ?x } FILTER(?z != ?m) }"
   s" WHERE (t1.s IS NOT NULL))" al DECIDES-DISJOINT
   s" = of disjoint shapes elsewhere is NULL where an operand is unbound"
   s" SELECT ?e WHERE { ?m <urn:v> ?v OPTIONAL { ?z <urn:r> ?x } BIND(?z = ?m AS ?e) }"
   s" (CASE WHEN (t1.s IS NOT NULL) THEN false END)" al DECIDES-DISJOINT ;

\ Subjects: f.b's, f.q's and f.r's, f.r's in shape id2, whose IRIs shape id
\ holds none of; more follows f.q's and f.r's subject columns' notnull.
: MEET-STORE ( str ^ALLOC:allocator -- str )
   {: more:str al:^ :}
   al 0 [type] u8 VEC:NEW {: d:^ :}
   s\" {\"bytes\":16777216,\"shapes\":{\"id\":{\"in\":\"f.id\",\"out\":\"f.term\",\"holds\":\"uri\",\"type\":\"bigint\"},\"num\":{\"in\":\"f.number\",\"out\":\"f.number_term\",\"holds\":[\"http://www.w3.org/2001/XMLSchema#integer\",\"http://www.w3.org/2001/XMLSchema#decimal\"],\"type\":\"numeric\"},\"id2\":{\"in\":\"f.id2\",\"out\":\"f.term2\",\"holds\":\"uri\",\"type\":\"bigint\"}},\"sources\":[{\"from\":\"f.b\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"unique\":true,\"notnull\":true,\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:b\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"notnull\":true,\"indexed\":true}},{\"from\":\"f.b\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"unique\":true,\"notnull\":true,\"indexed\":true},\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:v\"}},\"o\":{\"col\":\"n\",\"shape\":\"num\",\"notnull\":true}},{\"from\":\"f.q\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id\",\"notnull\":true"
   d VEC:APPEND  more d VEC:APPEND
   s\" },\"p\":{\"col\":\"p\",\"shape\":\"id\",\"notnull\":true},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"notnull\":true,\"indexed\":true}},{\"from\":\"f.r\",\"graph\":null,\"s\":{\"col\":\"s\",\"shape\":\"id2\",\"notnull\":true"
   d VEC:APPEND  more d VEC:APPEND
   s\" },\"p\":{\"term\":{\"type\":\"uri\",\"value\":\"urn:r\"}},\"o\":{\"col\":\"o\",\"shape\":\"id\",\"notnull\":true,\"indexed\":true}}]}"
   d VEC:APPEND  d VEC:BYTES ;

\ = of a union column and an outer IRI column is met inside each arm where
\ every arm indexes the column, else compared by sparql.equal.
: TEST-ARM-MEET ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" SELECT ?s ?o WHERE { VALUES ?s { <urn:n:1> <urn:n:2> } ?s <urn:b> ?o FILTER(EXISTS { ?m <urn:v> ?v FILTER(?m != ?o) FILTER EXISTS { ?z <urn:r> ?x FILTER(?z = ?m) } } || ?o = <urn:n:1>) }"
   {: q:str :}
   s" = met in indexed arms" T-LABEL
   q s\" ,\"indexed\":true" al MEET-STORE al PAIR-SQL {: got:str :}
   got s" FROM f.q AS u WHERE u.s = t6.v2 AND" STR:COUNT-SUB 1 T=
   got s" FROM f.r AS u WHERE false)" STR:COUNT-SUB 1 T=
   got s" sparql.equal(" STR:COUNT-SUB 0 T=
   s" = of unindexed arms is generic" T-LABEL
   q s" " al MEET-STORE al PAIR-SQL
   s" sparql.equal(" STR:COUNT-SUB 1 T= ;

: +CELL ( ^VEC:vector<n> n -- ) swap VEC:PUSH ! ;

\ Appends nodes 0 to k-1, each its packed cell, a and b.
: +NODE-CELLS ( ^syntax n ^VEC:vector<n> -- )
   {: state k:n out:^ :}
   k 0 ?do
      state i NODE {: node :}
      out node NODE-PACKED @ +CELL
      out node NODE-A @ +CELL  out node NODE-B @ +CELL
   loop ;

: +EXTRA-CELLS ( ^syntax n ^VEC:vector<n> -- )
   {: state k:n out:^ :}
   k 0 ?do out state SYNTAX-EXTRAS @ i [type] n SEG-AT @ +CELL loop ;

\ Appends side texts 0 to k-1, each its address, length and bytes.
: +SIDE-CELLS ( ^syntax n ^VEC:vector<n> -- )
   {: state k:n out:^ :}
   k 0 ?do
      state SYNTAX-SIDE @ i [type] str SEG-AT @ str> {: at len:n :}
      out at PTR>N +CELL  out len +CELL
      len 0 ?do out at i + c@ +CELL loop
   loop ;

\ The cells of the nodes, extra cells and side texts below the counts.
: PARSED-CELLS ( ^syntax n n n ^ALLOC:allocator -- ^VEC:vector<n> )
   {: state nodes:n extras:n sides:n al:^ :}
   al 0 [type] n VEC:NEW {: out:^ :}
   state nodes out +NODE-CELLS  state extras out +EXTRA-CELLS
   state sides out +SIDE-CELLS out ;

\ How many cells differ, each one past the shorter counted.
: CHANGED-CELLS ( ^VEC:vector<n> ^VEC:vector<n> -- n )
   {: a:^ b:^ :}
   a VEC:COUNT b VEC:COUNT {: na:n nb:n :}
   na nb - abs  na nb min 0 ?do
      a i VEC:AT @ b i VEC:AT @ <> if 1+ then
   loop ;

: COMPILE-INTO ( ^syntax ^scoped ^ALLOC:allocator -- )
   {: state:^ sc:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   state sc sql COMPILE-ON  sql EMIT-TEST-HIDDEN-CTES ;

\ The allocator is outside the query's arena, so only the compiles can
\ move that arena's position or peak.
: ARENA-KEPT ( ^syntax ^scoped ^ALLOC:allocator ^ARENA:arena -- )
   {: state:^ store:^ al:^ arena:^ :}
   arena ARENA:MARK {: mark:n :}
   state store al COMPILE-INTO
   arena ARENA:MARK mark T=
   arena ARENA:PEAK {: peak:n :}
   state store al COMPILE-INTO
   arena ARENA:PEAK peak T= ;

: KEPT-BY-COMPILE ( str str str ^ARENA:arena ^ARENA:arena -- )
   {: query:str text:str keys:str other:^ arena:^ :}
   other ARENA:ALLOCATOR {: al:^ :}
   text keys other SCOPED-READ {: store:^ :}
   query arena PARSE-IN {: state:^ :}
   state SYNTAX-NODES @ SEG-COUNT {: nodes:n :}
   state SYNTAX-EXTRAS @ SEG-COUNT {: extras:n :}
   state SYNTAX-SIDE @ SEG-COUNT {: sides:n :}
   state nodes extras sides al PARSED-CELLS {: was:^ :}
   state store al arena ARENA-KEPT
   state nodes extras sides al PARSED-CELLS was CHANGED-CELLS 0 T= ;

: KEPT ( str str str -- )
   [: [: KEPT-BY-COMPILE ;] ARENA:WITH ;] ARENA:WITH ;

: TEST-KEPT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES {: store:str :}  kf VEC:BYTES {: keys:str :}
   s" a compile leaves the parse's nodes as they were" T-LABEL
   s\" SELECT ?m ?n WHERE { ?m <sized:weight> 100 . ?m <zen:text> ?n FILTER(?n != \"a\") }"
   store keys KEPT
   s" a compile leaves them with a property path" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:p>/<urn:q>* ?o }" store keys KEPT
   s" a compile leaves them with IN" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <zen:text> ?o FILTER(?o IN (<urn:a>, <urn:b>)) }"
   store keys KEPT
   s" a compile leaves them with GROUP BY and COUNT" T-LABEL
   s" SELECT ?s (COUNT(?o) AS ?n) WHERE { ?s <zen:text> ?o } GROUP BY ?s"
   store keys KEPT
   s" a compile leaves them with a headed IRI" T-LABEL
   s" PREFIX :<u:> SELECT ?m WHERE { ?m <zen:text> :o }" store keys KEPT
   s" a compile leaves them with a headed IRI on a path" T-LABEL
   s" PREFIX :<u:> SELECT ?s WHERE { ?s (:p|^:q)+ :o }" store keys KEPT
   s" a compile leaves them past a node segment, with headed datatypes" T-LABEL
   s\" PREFIX x:<http://x/> PREFIX xsd:<http://www.w3.org/2001/XMLSchema#> SELECT ?a WHERE { FILTER(?a != xsd:integer) ?a <zen:text> \"5\"^^x:t . ?a <sized:weight> 100 . ?a <zen:of> ?b . ?b <zen:of> ?c . ?c <zen:of> ?d . ?d <zen:of> ?e . ?e <zen:of> ?f . ?f <zen:of> ?g . ?g <zen:of> ?h . ?h <zen:of> ?i . ?i <zen:of> ?j }"
   store keys KEPT
   s" a compile leaves them past a node segment, with DATATYPE = a headed IRI" T-LABEL
   s" PREFIX xsd:<http://www.w3.org/2001/XMLSchema#> SELECT ?a WHERE { FILTER(DATATYPE(?n) = xsd:dateTime) ?a <zen:text> ?n . ?a <sized:weight> 100 . ?a <zen:of> ?b . ?b <zen:of> ?c . ?c <zen:of> ?d . ?d <zen:of> ?e . ?e <zen:of> ?f . ?f <zen:of> ?g . ?g <zen:of> ?h . ?h <zen:of> ?i . ?i <zen:of> ?j }"
   store keys KEPT ;

: TEST-SEG-FORK ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a fork after a drop to a segment's end pushes into its own segment" T-LABEL
   al SEG-NEW {: s:^segs<n> :}
   33 0 do i s [type] n SEG-PUSH ! loop
   s [type] n SEG-DROP
   s al [type] n SEG-FORK {: f:^segs<n> :}
   32 f [type] n SEG-PUSH !
   f SEG-COUNT 33 T=
   f 31 [type] n SEG-AT @ 31 T=
   f 32 [type] n SEG-AT @ 32 T= ;

\ A region on the spare list that asks n bytes and ends.
: ASK-AND-END ( ^ALLOC:allocator ^nullable<block> n -- )
   {: al:^ spare:^ n:n :}
   al spare NEW-REGION {: rg:^ :}
   rg REGION-ALLOCATOR n ALLOC:BYTES 2drop rg END-REGION ;

\ A nest's level k copies out k columns of 104 bytes into a region that
\ ends before the next level's: a block per class and an exact one per
\ class outgrown map 64 KiB, a block per request about 674 KB.
: TEST-REGION-CLASSES ( ^ARENA:arena -- ) {: arena:^ :}
   s" regions asking more each time reuse the spares of a class" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al [type] nullable<block> ALLOC:NEW {: spare:^ :}
   121 40 ?do al spare i 104 * ASK-AND-END loop
   arena ARENA:PEAK 65536 <= TTRUE ;

\ The arena's position: a 4,096-byte request moves it inside a mapped chunk.
\ Each record and region after the first region takes its block from a spare.
: TEST-REGION-SPLIT ( ^ARENA:arena -- ) {: arena:^ :}
   s" a lasting record is carved from a spare more than twice it" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al [type] nullable<block> ALLOC:NEW {: spare:^ :}
   al spare REUSING-ALLOCATOR {: lasting:^ :}
   al spare CHUNK-BYTES 4 * ASK-AND-END
   arena ARENA:MARK {: mark:n :}
   lasting CHUNK-BYTES ALLOC:BYTES 2drop
   al spare CHUNK-BYTES 2 * ASK-AND-END
   arena ARENA:MARK mark T=
   s" a region's fill block takes a spare more than twice it whole" T-LABEL
   al spare CHUNK-BYTES 2 / ASK-AND-END
   arena ARENA:MARK mark T= ;

\ A region's block of MEM-64K or more goes back to the arena, which unmaps
\ it, once the region ends.
: TEST-REGION-UNMAPS ( ^ARENA:arena -- ) {: arena:^ :}
   s" a region's block of 64 KiB or more is unmapped when it ends" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al [type] nullable<block> ALLOC:NEW {: spare:^ :}
   al spare NEW-REGION {: rg:^ :}
   rg REGION-ALLOCATOR MEM-64K ALLOC:BYTES drop {: p:^ :}
   p MAPPED:LIVE? TTRUE
   rg END-REGION
   p MAPPED:LIVE? TFALSE ;

\ 32,768 bytes are two granules where a page is 16 KiB at most: the block's
\ record is not mapped with them.
: TEST-REGION-GRANULES ( ^ARENA:arena -- ) {: arena:^ :}
   s" a region's record of whole granules maps just those" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al [type] nullable<block> ALLOC:NEW {: spare:^ :}
   al spare NEW-REGION {: rg:^ :}
   arena ARENA:PEAK {: peak:n :}
   rg REGION-ALLOCATOR 32768 ALLOC:BYTES 2drop
   arena ARENA:PEAK peak - 32768 T= ;

\ u's MEM-64K block, and one u takes once into adopts it, stay mapped until
\ into ends, then are unmapped.
: TEST-REGION-ADOPTS ( ^ARENA:arena -- ) {: arena:^ :}
   s" an adopted region's 64 KiB block lasts until the adopter ends" T-LABEL
   arena ARENA:ALLOCATOR {: al:^ :}
   al [type] nullable<block> ALLOC:NEW {: spare:^ :}
   al spare NEW-REGION {: into:^ :} al spare NEW-REGION {: u:^ :}
   u REGION-ALLOCATOR MEM-64K ALLOC:BYTES drop {: p:^ :}
   u into ADOPT-REGION
   u REGION-ALLOCATOR MEM-64K ALLOC:BYTES drop {: q:^ :}
   p MAPPED:LIVE? TTRUE q MAPPED:LIVE? TTRUE
   into END-REGION
   p MAPPED:LIVE? TFALSE
   s" what an adopted region takes after ends with the adopter" T-LABEL
   q MAPPED:LIVE? TFALSE ;

\ A region and a record of 600 bytes in its fill block, one of CHUNK-BYTES
\ since its first block holds less.
: LENDER-REGION ( ^ARENA:arena -- ^region ^u8 )
   ARENA:ALLOCATOR {: al:^ :}
   al [type] nullable<block> ALLOC:NEW {: spare:^ :}
   al spare NEW-REGION {: lender:^ :}
   lender lender REGION-ALLOCATOR 600 ALLOC:BYTES drop ;

\ The lender's request of the rest fits where the lent block was, zeroed.
: TAKES-REST ( ^region ^u8 -- ) {: lender:^ p:^ :}
   lender REGION-ALLOCATOR CHUNK-BYTES 600 - ALLOC:BYTES drop
   p 600 + = TTRUE
   s" the block a lent region gives back is zeroed" T-LABEL
   true CHUNK-BYTES 600 - 0 ?do p 600 + i + c@ 0= and loop TTRUE ;

: TEST-REGION-LENT-ENDS ( ^ARENA:arena -- ) {: arena:^ :}
   s" a lent region ended gives its block back whole to the lender" T-LABEL
   arena LENDER-REGION {: lender:^ p:^ :}
   lender LENT-REGION {: lent:^ :}
   lent REGION-ALLOCATOR 64 ALLOC:BYTES 2drop lent END-REGION
   lender p TAKES-REST ;

\ The lent block holds the 3,000 bytes, not the 1,024 after them.
: TEST-REGION-OUTGROWN-ENDS ( ^ARENA:arena -- ) {: arena:^ :}
   s" a lent region that outgrew its block gives it back whole" T-LABEL
   arena LENDER-REGION {: lender:^ p:^ :}
   lender LENT-REGION {: lent:^ :}
   lent REGION-ALLOCATOR 3000 ALLOC:BYTES drop {: a:^ :}
   $FF a 3000 SPAN:MAKE SPAN:FILL
   lent REGION-ALLOCATOR 1024 ALLOC:BYTES 2drop lent END-REGION
   lender p TAKES-REST ;

\ The adopter's request past u's takes no block from the arena.
: TEST-REGION-LENT-ADOPTS ( ^ARENA:arena -- ) {: arena:^ :}
   s" an adopter of a lent region goes on filling where it stopped" T-LABEL
   arena LENDER-REGION drop {: lender:^ :}
   lender LENT-REGION {: u:^ :}
   u REGION-ALLOCATOR 64 ALLOC:BYTES drop {: a:^ :}
   arena ARENA:MARK {: mark:n :}
   u lender ADOPT-REGION
   lender REGION-ALLOCATOR 64 ALLOC:BYTES drop {: q:^ :}
   q a > TTRUE arena ARENA:MARK mark T=
   s" a lent region adopted takes from its adopter after" T-LABEL
   u REGION-ALLOCATOR 64 ALLOC:BYTES drop q 64 + = TTRUE ;

\ The lent block holds u's 3,000 bytes, not the 1,024 after them.
: TEST-REGION-OUTGROWN-ADOPTS ( ^ARENA:arena -- ) {: arena:^ :}
   s" an adopter of a lent region that outgrew its block fills after it"
   T-LABEL
   arena LENDER-REGION drop {: lender:^ :}
   lender LENT-REGION {: u:^ :}
   u REGION-ALLOCATOR 3000 ALLOC:BYTES 2drop
   u REGION-ALLOCATOR 1024 ALLOC:BYTES drop {: r:^ :}
   arena ARENA:MARK {: mark:n :}
   u lender ADOPT-REGION
   lender REGION-ALLOCATOR 64 ALLOC:BYTES drop {: q:^ :}
   q r 1024 + >= q r CHUNK-BYTES + < and TTRUE arena ARENA:MARK mark T= ;

\ Objects of t.f: urn:state's a column of the part state of str, which
\ lists "known", "unknown" and `a"b`; urn:text's a column of str;
\ urn:link's a column of the part link of id, which lists urn:y.
: VALUES-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}, \"state\": {\"within\": \"str\", \"values\": [\"known\", \"unknown\", \"a\\\"b\"]}, \"link\": {\"within\": \"id\", \"values\": [\"urn:y\"]}}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:state\"}}, \"o\": {\"col\": \"st\", \"shape\": \"state\", \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:text\"}}, \"o\": {\"col\": \"tx\", \"shape\": \"str\", \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:link\"}}, \"o\": {\"col\": \"ln\", \"shape\": \"link\", \"indexed\": true}}]}" ;

\ VALUES-STORE with a source of t.g whose urn:fixed object is term t.
: TERM-VALUES-STORE ( str ^ALLOC:allocator -- str ) {: t:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   VALUES-STORE {: store:str :}
   store 0 store STR:LEN 2 - STR:SLICE out VEC:APPEND
   s\" , {\"from\": \"t.g\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:fixed\"}}, \"o\": {\"term\": "
   out VEC:APPEND  t out VEC:APPEND  s" }}]}" out VEC:APPEND
   out VEC:BYTES ;

\ The SQL of a state triple joined on a store term t.
: TERM-JOIN-SQL ( str ^ALLOC:allocator -- str ) {: t:str al:^ :}
   s" SELECT ?s ?t WHERE { ?s <urn:fixed> ?o . ?t <urn:state> ?o }"
   t al TERM-VALUES-STORE al PAIR-SQL ;

: TEST-TERM-VALUES ( ^ALLOC:allocator -- ) {: al:^ :}
   s" a store term the values list meets the part's column" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"known\"}" al TERM-JOIN-SQL
   s" .st = " STR:COUNT-SUB 1 T=
   s" an escaped store term the values list meets the part's column" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"a\\\"b\"}" al TERM-JOIN-SQL
   s" .st = " STR:COUNT-SUB 1 T=
   s" a store term the values do not list leaves the query empty" T-LABEL
   s\" {\"type\": \"literal\", \"value\": \"C-100\"}" al TERM-JOIN-SQL
   s" (SELECT WHERE false)" STR:COUNT-SUB 1 T= ;

: TEST-TESTED-VALUES ( ^ALLOC:allocator -- ) {: al:^ :}
   s" a FILTER a listed text passes keeps the part's candidate" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:state> ?o FILTER(STRSTARTS(?o, \"un\")) }"
   VALUES-STORE al PAIR-SQL s" t.f" STR:COUNT-SUB 1 T=
   s" a FILTER no listed text passes kills it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:state> ?o FILTER(isIRI(?o)) }"
   VALUES-STORE al PAIR-SQL s" (SELECT WHERE false)" STR:COUNT-SUB 1 T=
   s" a FILTER a listed IRI passes keeps the part's candidate" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:link> ?o FILTER(isIRI(?o)) }"
   VALUES-STORE al PAIR-SQL s" t.f" STR:COUNT-SUB 1 T=
   s" a FILTER no listed IRI passes kills it" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:link> ?o FILTER(?o != <urn:y>) }"
   VALUES-STORE al PAIR-SQL s" (SELECT WHERE false)" STR:COUNT-SUB 1 T=
   s" a FILTER is judged per shape of a candidate's column" T-LABEL
   s" SELECT ?s ?p WHERE { ?s ?p ?o FILTER(isIRI(?o)) }"
   VALUES-STORE al PAIR-SQL {: h:str :}
   h s" urn:state" STR:COUNT-SUB 0 T=  h s" urn:link" STR:COUNT-SUB 1 T= ;

: TEST-EXISTS-SLOTS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an outer variable's slots in a NOT EXISTS meet each other" T-LABEL
   s" SELECT ?n WHERE { VALUES ?n { <urn:x> <urn:y> } FILTER NOT EXISTS { ?h <urn:p> ?n . ?n <urn:q> ?z } }"
   SLOTS-STORE al PAIR-SQL s" NOT EXISTS (" TEXT-AFTER
   s" t2.o_ref = t3.id" STR:COUNT-SUB 1 T= ;

: TEST-EXISTS-CONSTANT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union in an EXISTS projects no outer variable" T-LABEL
   s" SELECT ?n WHERE { VALUES ?n { <urn:x> <urn:y> } FILTER EXISTS { { ?h <urn:p> ?n } UNION { ?n <urn:q> ?h } } }"
   SLOTS-STORE al PAIR-SQL s" EXISTS (" TEXT-AFTER
   s"  AS v0" STR:COUNT-SUB 0 T= ;

\ Sources of urn:p: t.a in graph urn:g1, t.b in graph urn:g2.
: TWO-GRAPHS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.a\", \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.b\", \"graph\": {\"type\": \"uri\", \"value\": \"urn:g2\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ One constant triple in two named graphs reads in each the sources it
\ reads there alone.
: TEST-TWO-GRAPHS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a constant triple alone in urn:g1 reads t.a" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { GRAPH <urn:g1> { <urn:x> <urn:p> <urn:y> } }"
   TWO-GRAPHS-STORE al PAIR-SQL {: one:str :}
   one s" t.a AS " STR:COUNT-SUB 1 T=  one s" t.b AS " STR:COUNT-SUB 0 T=
   s" a constant triple in urn:g1 and urn:g2 reads t.a and t.b" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { GRAPH <urn:g1> { <urn:x> <urn:p> <urn:y> } GRAPH <urn:g2> { <urn:x> <urn:p> <urn:y> } }"
   TWO-GRAPHS-STORE al PAIR-SQL {: both:str :}
   both s" t.a AS " STR:COUNT-SUB 1 T=  both s" t.b AS " STR:COUNT-SUB 1 T= ;

\ Sources of urn:p: t.a of any subject and a number, t.b of urn:z and an IRI.
: SUBJECT-OBJECT-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"num\": {\"in\": \"t.num\", \"out\": \"t.num_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#integer\"]}}, \"sources\": [{\"from\": \"t.a\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"num\", \"indexed\": true}}, {\"from\": \"t.b\", \"graph\": null, \"s\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:z\"}}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ Two triples of one predicate whose constants differ only in the object, or
\ only in the subject, each read the sources they fit.
: TEST-SUBJECT-OBJECT-FITS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" ?s <urn:p> 5 reads t.a, ?t <urn:p> <urn:y> reads t.b" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { ?s <urn:p> 5 . ?t <urn:p> <urn:y> }"
   SUBJECT-OBJECT-STORE al PAIR-SQL {: objects:str :}
   objects s" t.a AS " STR:COUNT-SUB 1 T=  objects s" t.b AS " STR:COUNT-SUB 1 T=
   s" <urn:x> <urn:p> ?o reads t.a, ?t <urn:p> ?u reads t.a and t.b" T-LABEL
   s" SELECT (COUNT(*) AS ?n) WHERE { <urn:x> <urn:p> ?o . ?t <urn:p> ?u }"
   SUBJECT-OBJECT-STORE al PAIR-SQL {: subjects:str :}
   subjects s" t.a AS " STR:COUNT-SUB 2 T=  subjects s" t.b AS " STR:COUNT-SUB 1 T= ;

\ A MINUS sharing no variable with the patterns before it removes nothing:
\ it compiles as the query without it, taking no alias.
: TEST-MINUS-UNSHARED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a MINUS sharing no variable compiles as the query without it" T-LABEL
   s" SELECT * WHERE { MINUS { ?h <urn:p> ?n } ?s <urn:q> ?z }"
   SLOTS-STORE al PAIR-SQL {: m:str :}
   m s" SELECT * WHERE { ?s <urn:q> ?z }" SLOTS-STORE al PAIR-SQL T$=
   m al ALIASES-NAMED? TTRUE
   s" a MINUS sharing only an outer variable compiles as the query without it"
   T-LABEL
   s" SELECT ?n WHERE { VALUES ?n { <urn:x> <urn:y> } FILTER NOT EXISTS { ?h <urn:p> ?n MINUS { ?n <urn:q> ?z } } }"
   SLOTS-STORE al PAIR-SQL {: e:str :}
   e s" SELECT ?n WHERE { VALUES ?n { <urn:x> <urn:y> } FILTER NOT EXISTS { ?h <urn:p> ?n } }"
   SLOTS-STORE al PAIR-SQL T$=
   e al ALIASES-NAMED? TTRUE
   s" a MINUS sharing a sub-select's own ?n is kept" T-LABEL
   s" SELECT ?n WHERE { VALUES ?n { <urn:x> <urn:y> } FILTER EXISTS { { SELECT ?h WHERE { ?h <urn:p> ?n MINUS { ?n <urn:q> ?z } } } } }"
   SLOTS-STORE al PAIR-SQL s" NOT EXISTS (" STR:COUNT-SUB 1 T= ;

\ A MINUS of plain triples writes their FROM items and WHERE in its NOT
\ EXISTS's own SELECT, at every level.
: TEST-MINUS-PLAIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a MINUS of plain triples writes one SELECT under its NOT EXISTS" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:q> ?m MINUS { ?s <urn:p> ?y MINUS { ?y <urn:p> ?z } } }"
   SLOTS-STORE al PAIR-SQL s" NOT EXISTS (" TEXT-AFTER
   s" SELECT 1 FROM t.held AS t2 WHERE t2.s = t1.id AND NOT EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.s = t2.o_ref AND t3.o_ref IS NOT NULL OFFSET 0) AND t2.o_ref IS NOT NULL OFFSET 0) AND t1.id IS NOT NULL AND t1.z IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$= ;

: TEST-EXISTS-OPTIONAL ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL over two sources in an EXISTS is a LEFT JOIN" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:anchor> ?m FILTER EXISTS { ?s <urn:maybe> ?x OPTIONAL { ?s <urn:a> ?l } } }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL s" EXISTS (" TEXT-AFTER
   {: e:str :}
   e s"  LEFT JOIN (" STR:COUNT-SUB 1 T=
   e s" row_number()" STR:COUNT-SUB 0 T=
   s" an OPTIONAL in an EXISTS joined branch by branch binds no variable bound outside on every row"
   T-LABEL
   s" SELECT ?s WHERE { ?s <urn:anchor> ?m FILTER EXISTS { ?x <urn:maybe> ?s OPTIONAL { ?x <urn:a> ?s } ?s <urn:b> ?w } }"
   IN-BRANCH-STORE IN-BRANCH-KEYS al PAIR-KEYED-SQL s" EXISTS (" TEXT-AFTER
   {: b:str :}
   b s" IS NULL OR" STR:COUNT-SUB 0 T=
   b s" NULL::jsonb" STR:COUNT-SUB 0 T= ;

\ An EXISTS level holding an EXISTS names in a lateral only a value it
\ merges with the substitution's that its FILTERs read.
: TEST-MERGE-NAMES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW 4 [: HEAVY-COLUMN ;] HEAVY-SOURCES {: src:str :}
   s" a merged ?x no FILTER of its EXISTS level reads takes no lateral" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o OPTIONAL { ?o <urn:p:1> ?x } FILTER EXISTS { ?o <urn:p:2> ?y OPTIONAL { ?y <urn:p:1> ?x } FILTER EXISTS { ?y <urn:p:3> ?z } } }"
   src al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(56+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t6.v0),$3,t.term(t6.v1),$4,t.term(t6.v2)))::text AS b FROM (SELECT t2.s AS v0, t2.o AS v1, t1.o AS v2 FROM t.facts AS t2 LEFT JOIN t.facts AS t1 ON t2.o = t1.s AND t1.o IS NOT NULL WHERE EXISTS (SELECT 1 FROM t.facts AS t4 LEFT JOIN t.facts AS t3 ON t4.o = t3.s AND (t1.o IS NULL OR t3.o = t1.o) AND t3.o IS NOT NULL WHERE t4.s = t2.o AND EXISTS (SELECT 1 FROM t.facts AS t5 WHERE t5.s = t4.o AND t5.o IS NOT NULL) AND t4.o IS NOT NULL) AND t2.s IS NOT NULL AND t2.o IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" an EXISTS level's ?x the substitution does not bind takes no lateral" T-LABEL
   s" SELECT * WHERE { ?s <urn:seed> ?o FILTER EXISTS { ?o <urn:p:2> ?y OPTIONAL { ?y <urn:p:1> ?x } FILTER EXISTS { ?y <urn:p:3> ?x } } }"
   src al PAIR-SQL
   s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT (jsonb_build_object($2,t.term(t5.v0),$3,t.term(t5.v1)))::text AS b FROM (SELECT t1.s AS v0, t1.o AS v1 FROM t.facts AS t1 WHERE EXISTS (SELECT 1 FROM t.facts AS t3 LEFT JOIN t.facts AS t2 ON t3.o = t2.s AND t2.o IS NOT NULL WHERE t3.s = t1.o AND (CASE WHEN t2.o IS NOT NULL THEN EXISTS (SELECT 1 FROM t.facts AS t4 WHERE t4.s = t3.o AND t4.o = t2.o) ELSE EXISTS (SELECT 1 FROM t.facts AS t4 WHERE t4.s = t3.o AND t4.o IS NOT NULL) END) AND t3.o IS NOT NULL) AND t1.s IS NOT NULL AND t1.o IS NOT NULL) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

\ k OPTIONALs of ?v beside one triple.
: HEAVY-MET ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s <zen:of> ?x" q VEC:APPEND
   q s"  OPTIONAL { ?s <zen:has> ?v }" k HEAVY-REPEAT  s"  }" q VEC:APPEND ;

\ k joined groups, each binding ?v in an OPTIONAL.
: HEAVY-MET-GROUPS ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE {" q VEC:APPEND
   q s"  { ?s <zen:of> ?x OPTIONAL { ?s <zen:has> ?v } }" k HEAVY-REPEAT
   s"  }" q VEC:APPEND ;

\ k OPTIONALs, each after an OPTIONAL of ?v in the one before.
: HEAVY-MET-NEST ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE { ?s <zen:of> ?x" q VEC:APPEND
   q s"  OPTIONAL { ?s <zen:has> ?v } OPTIONAL { ?s <zen:of> ?x" k HEAVY-REPEAT
   q s"  }" k 1+ HEAVY-REPEAT ;

\ A variable k OPTIONALs bind is written k times; a merged value FILTERs, a
\ BIND or the projection read twice is written once, by a lateral or a stand.
: TEST-MET-AGAIN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES kf VEC:BYTES arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: text:^ :}
   file VEC:BYTES s\" \"col\": \"o_"
   s\" \"guard\": \"is_set\", \"col\": \"o_" text PAIR-REPLACE
   text VEC:BYTES kf VEC:BYTES arena SCOPED-READ {: guarded:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a merged value a FILTER reads twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } FILTER EXISTS { ?o0 zen:has ?y OPTIONAL { ?y zen:of ?x } FILTER(?x != 1 && ?x != 2) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: two:str :}
   two s" CROSS JOIN LATERAL (SELECT COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   two s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   two s" NOT sparql.equal(t5.v2,$" STR:COUNT-SUB 2 T=
   s" and one it reads once, though repeated, stays as it is" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } FILTER EXISTS { ?o0 zen:has ?y OPTIONAL { ?y zen:of ?x } FILTER(?x != 1 && ?x != 1) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: one:str :}
   one s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=
   one s" NOT sparql.equal(COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a merged value an OPTIONAL's FILTER reads twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } OPTIONAL { ?s zen:has ?z FILTER(?x != 1 && ?x != 2) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a value an OPTIONAL's meeting merges and its FILTER reads twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:has ?o1 OPTIONAL { ?o1 zen:of ?x } FILTER(?x != 1 && ?x != 2) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (SELECT COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a value an OPTIONAL's group merges and its FILTER reads twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0 OPTIONAL { ?s zen:has ?o1 OPTIONAL { ?o1 zen:of ?x } OPTIONAL { ?s zen:of ?x } FILTER(?x != 1 && ?x != 2) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: own:str :}
   own s" CROSS JOIN LATERAL (SELECT COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   own s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a merged value a BIND reads twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } BIND(?x + ?x AS ?y) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" but not one, its REGEX able to raise, only IF branches read" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y ?z WHERE { ?s zen:has ?o0 BIND(REGEX(\qa\q, STR(?o0)) AS ?x) OPTIONAL { ?s zen:of ?x } BIND(IF(?s = ?o0, ?x, 2) AS ?y) BIND(IF(?s = ?o0, ?x, 3) AS ?z) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" THEN COALESCE((sparql.boolean(sparql.regex(" STR:COUNT-SUB 2 T=
   s" nor one, able to raise, a FILTER's IF branch and the projection read" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?x WHERE { ?s zen:has ?o0 BIND(REGEX(\qa\q, STR(?o0)) AS ?x) OPTIONAL { ?s zen:of ?x } FILTER(IF(?s = ?o0, ?x, false)) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT COALESCE(" STR:COUNT-SUB 0 T=
   s" a merged value a FILTER and the projection read is written once" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?x WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } FILTER(?x > 1) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" and one an OPTIONAL's FILTER and the projection read" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?x WHERE { ?s zen:has ?o0 OPTIONAL { ?s zen:has ?o1 OPTIONAL { ?o1 zen:of ?x } OPTIONAL { ?s zen:of ?x } FILTER(?x != 1) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" and one a settled IF's branch reads twice" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } FILTER(IF(isIRI(?s), ?x > 1 && ?x < 5, false)) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" and one a sub-SELECT's expression and its projection, unread outside, read" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?w WHERE { ?r zen:has ?s { SELECT ?s ?x (?x + 1 AS ?w) WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } } } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" but one HAVING alone reads, once, is no lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } } HAVING(?x > 1)"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT COALESCE(" STR:COUNT-SUB 0 T=
   s" a merged value a SELECT expression reads twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s (?x + ?x AS ?y) WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a merged value two ORDER BY keys read is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } } ORDER BY (?x + 1) (?x + 2)"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a merged value the projection and an ORDER BY key read is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?x WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } } ORDER BY (?x + 1)"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a read of a merged value's copy reads the value's lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } BIND(?x AS ?a) BIND(?x + ?a AS ?y) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s" a merged value a stand writes once is no lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } BIND(CONCAT(STR(?x), STR(?x)) AS ?y) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: bound:str :}
   bound s" CROSS JOIN LATERAL (SELECT COALESCE(" STR:COUNT-SUB 0 T=
   bound s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   s\" PREFIX zen: <zen:>\nSELECT ?s (CONCAT(STR(?x), STR(?x)) AS ?y) WHERE { ?s zen:has ?o0 OPTIONAL { ?o0 zen:of ?x } OPTIONAL { ?s zen:of ?x } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: selected:str :}
   selected s" CROSS JOIN LATERAL (SELECT COALESCE(" STR:COUNT-SUB 0 T=
   selected s" COALESCE(COALESCE(" STR:COUNT-SUB 1 T=
   168 s" met again guarded" guarded q sql [: HEAVY-MET ;] HEAVY-FAMILY
   8 s" siblings grow linearly" store q sql [: HEAVY-MET ;] HEAVY-LINEAR
   8 s" guarded siblings grow linearly" guarded q sql [: HEAVY-MET ;]
   HEAVY-LINEAR
   8 s" joined groups grow linearly" store q sql [: HEAVY-MET-GROUPS ;]
   HEAVY-LINEAR
   8 s" nested OPTIONALs grow linearly" store q sql [: HEAVY-MET-NEST ;]
   HEAVY-LINEAR ;

: HEAVY-NUMBERED ( ^VEC:vector<u8> str n -- ) {: q:^ text:str k:n :}
   text q VEC:APPEND  k FMT:INT$ q VEC:APPEND ;

\ For each of k variables, the text, the variable and the end.
: HEAVY-EACH ( ^VEC:vector<u8> str str n -- )
   {: q:^ text:str end:str k:n :}
   k 0 ?do q text i HEAVY-NUMBERED  end q VEC:APPEND loop ;

\ k variables, each bound by an OPTIONAL and by one in an EXISTS whose
\ FILTER reads each in turn, the last twice.
: HEAVY-MET-MANY ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s\" PREFIX zen: <zen:>\nSELECT * WHERE { ?s zen:has ?o0" q VEC:APPEND
   q s"  OPTIONAL { ?o0 zen:of ?x" s"  }" k HEAVY-EACH
   s"  FILTER EXISTS { ?o0 zen:has ?y" q VEC:APPEND
   q s"  OPTIONAL { ?y zen:of ?x" s"  }" k HEAVY-EACH
   s"  FILTER(" q VEC:APPEND  q s" ?x" s"  != 1 && " k HEAVY-EACH
   q s" ?x" k 1- HEAVY-NUMBERED  s"  != 2) } }" q VEC:APPEND ;

\ A merged value read again among many merges, which their index finds, is
\ written once.
: TEST-MERGE-INDEXED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES kf VEC:BYTES arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a merged value read again among many merges is written once" T-LABEL
   q 33 HEAVY-MET-MANY
   q VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" COALESCE(COALESCE(" STR:COUNT-SUB 33 T= ;

\ ?o0 + (1000000 + (... + (1000069))): a value copied into each read, but
\ two summed are too wide to copy.
: BIND-ONCE-SUM ( ^VEC:vector<u8> -- ) {: q:^ :}
   s" ?o0" q VEC:APPEND
   70 0 ?do s"  + (" q VEC:APPEND  1000000 i + FMT:INT$ q VEC:APPEND loop
   70 0 ?do s" )" q VEC:APPEND loop ;

\ A BIND read twice or more after it that can raise no error is written once.
: TEST-BIND-ONCE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   file VEC:BYTES kf VEC:BYTES arena SCOPED-READ {: store:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" NOT EXISTS values a FILTER, ORDER BY and the projection read are written once" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?a ?b ?c ?d WHERE { ?s zen:has ?o BIND(NOT EXISTS { ?s zen:of ?x1 } AS ?a) BIND(NOT EXISTS { ?o zen:of ?x2 } AS ?b) BIND(NOT EXISTS { ?s zen:cites ?x3 } AS ?c) BIND(NOT EXISTS { ?o zen:about ?x4 } AS ?d) FILTER(?a || ?c) } ORDER BY ?b ?d"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" NOT EXISTS (" STR:COUNT-SUB 4 T=
   s" a quiet value two FILTERs read is written once" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s WHERE { ?s zen:has ?o0 BIND(?o0 + 1 AS ?y) FILTER(?y > 1) FILTER(?y < 5) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" but one settled to a constant, a test's answer, or that no solution binds, is no lateral" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?k (COUNT(*) AS ?n) WHERE { { ?s zen:has ?l BIND(isIRI(?s) AS ?k) } UNION { ?s zen:has ?l BIND(isLiteral(?s) AS ?k) } UNION { ?s zen:has ?l } } GROUP BY ?k"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o BIND(IF(isIRI(?s), true, false) AS ?b) FILTER(?b || ?s = ?o) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o BIND(?zz AS ?b) FILTER(!BOUND(?b) || ?b = 1) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=
   s" nor one whose REGEX can raise, written at each read" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?x WHERE { ?s zen:has ?o0 BIND(REGEX(\qa\q, STR(?o0)) AS ?x) FILTER(?x || ?s = ?o0) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.regex(" STR:COUNT-SUB 2 T=
   s" an EXISTS value read once makes no stand" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?x } AS ?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" OFFSET 0) AS t" STR:COUNT-SUB 0 T=
   s" nor one a FILTER's whole conjunct reads too, which stays a semi join" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?x } AS ?b) FILTER(?b) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: semi:str :}
   semi s" OFFSET 0) AS t" STR:COUNT-SUB 0 T=
   semi s" EXISTS (" STR:COUNT-SUB 2 T=
   s" one such a conjunct and two more read is a stand's column, the conjunct a semi join before it" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?x } AS ?b) FILTER(?b) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: before:str :}
   before s" EXISTS (" STR:COUNT-SUB 2 T=
   before s" AND sparql.ebv((sparql.boolean(EXISTS (" STR:COUNT-SUB 1 T=
   before s" sparql.ebv(t" STR:COUNT-SUB 0 T=
   s" but no stand at the run's end evaluates a copy that can raise" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o0 BIND(REGEX(\qa\q, STR(?o0)) AS ?x) BIND(EXISTS { ?s zen:of ?y } AS ?b) FILTER(?x || ?b) } ORDER BY ?b ?x"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: raising:str :}
   raising s" OFFSET 0) AS t" STR:COUNT-SUB 0 T=
   raising s" sparql.regex(" STR:COUNT-SUB 2 T=
   s" a copy's reads are its value's" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y WHERE { ?s zen:has ?o0 BIND(?o0 + 1 AS ?x) BIND(?x AS ?y) FILTER(?y > 1) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" a nested group's value read twice outside it is its derived table's column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y WHERE { ?s zen:has ?o0 { ?s zen:of ?o1 BIND(?o1 + 1 AS ?y) } FILTER(?y > 1) FILTER(?y < 5) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: nested:str :}
   nested s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=
   nested s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" so is a value a walk's rest reads" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?y ?z WHERE { ?s zen:has ?o0 BIND(?o0 + 1 AS ?y) ?s zen:of+ ?z FILTER(?y > 1) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: rest:str :}
   rest s" CROSS JOIN LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 0 T=
   rest s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and a sure value a triple meets is read through its column after" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT DISTINCT ?s ?k WHERE { ?s zen:has ?o0 OPTIONAL { ?s zen:of ?d } BIND(COALESCE(?d, ?s) AS ?k) ?k zen:cites ?m }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: met:str :}
   met s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T=
   met s" coalesce(" STR:COUNT-SUB 1 T=
   s" a value a later building value's stand writes once is no lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?z ?c WHERE { ?s zen:has ?o BIND(?o + 1 AS ?y) BIND(CONCAT(STR(?s), \qx\q) AS ?c) BIND(?y * 2 AS ?z) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 0 T=
   s" nor one a walk's rest reads, its end bound by a triple before it" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?t WHERE { ?s zen:has ?o BIND(?o + 1 AS ?y) ?s zen:typed ?k . ?k zen:of+ ?t } ORDER BY ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 0 T=
   s" a run's stand of an EXISTS value read twice joins the run's triples first" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b WHERE { ?s zen:has ?o BIND(EXISTS { ?s zen:of ?x } AS ?b) ?s zen:text \qk1\q } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" t3.o_text = $1::text AND t1.s = t3.s OFFSET 0) AS t" STR:COUNT-SUB 1 T=
   s" a value read after that stand is its column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?b WHERE { ?s zen:has ?o BIND(EXISTS { ?s zen:of ?x } AS ?b) BIND(?o + 1 AS ?y) ?s zen:text \qk1\q } ORDER BY ?b ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT sparql.arithmetic" STR:COUNT-SUB 0 T=
   s" and so is one read after that stand at the group's end" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?b WHERE { ?s zen:has ?o BIND(EXISTS { ?s zen:of ?x } AS ?b) BIND(?o + 1 AS ?y) } ORDER BY ?b ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT sparql.arithmetic" STR:COUNT-SUB 0 T=
   s" as is a SELECT value after the SELECT's stand" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s (EXISTS { ?s zen:of ?x } AS ?b) ((?o + 1) AS ?y) WHERE { ?s zen:has ?o } ORDER BY ?b ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: projected:str :}
   projected s" LATERAL (SELECT sparql.arithmetic" STR:COUNT-SUB 0 T=
   projected s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" a value an OPTIONAL joined branch by branch reads is the column of its CTE" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?z WHERE { ?s zen:has ?o BIND(?o + 1 AS ?y) OPTIONAL { { ?s zen:of ?z } UNION { ?s zen:cites ?z } } } ORDER BY ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT sparql.arithmetic" STR:COUNT-SUB 0 T=
   s" a value a union's arms read is the column of their CTE" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?z WHERE { ?s zen:has ?o BIND(?o + 1 AS ?y) { ?s zen:of ?z } UNION { ?s zen:cites ?z } } ORDER BY ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT sparql.arithmetic" STR:COUNT-SUB 0 T=
   s" an EXISTS value read twice after that CTE makes no stand" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ?b ?z WHERE { ?s zen:has ?o BIND(EXISTS { ?s zen:of ?x } AS ?b) { ?s zen:of ?z } UNION { ?s zen:cites ?z } } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" OFFSET 0)" STR:COUNT-SUB 1 T=
   s" so is one a source union met after it reads" T-LABEL
   s" SELECT ?y ?o WHERE { ?x <urn:t> ?s BIND(?s + 1 AS ?y) ?s <urn:e> ?o } ORDER BY ?y"
   IN-LATE-STORE IN-LATE-KEYS al PAIR-KEYED-SQL {: late:str :}
   late s" LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 0 T=
   s" and one a union probing what a later triple binds reads" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?y ?z WHERE { ?s zen:has ?o BIND(?o + 1 AS ?y) ?s zen:cites ?t { ?t zen:of ?z } UNION { ?t zen:about ?z } } ORDER BY ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 0 T=
   s" a SELECT value before an EXISTS value read twice is a lateral column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ((?o + 1) AS ?y) (EXISTS { ?s zen:of ?x } AS ?b) WHERE { ?s zen:has ?o } ORDER BY ?b ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: ahead:str :}
   ahead s" LATERAL (SELECT sparql.arithmetic" STR:COUNT-SUB 1 T=
   ahead s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and a BIND before one read once is written once" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?b WHERE { ?s zen:has ?o0 BIND(?o0 + 1 AS ?z) BIND(EXISTS { ?s zen:of ?y } AS ?b) } ORDER BY ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and a SELECT value ordered alone before one" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ((?o + 1) AS ?y) (EXISTS { ?s zen:of ?x } AS ?b) WHERE { ?s zen:has ?o } ORDER BY ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" but a value after an EXISTS value read twice is one where a copy can raise, so no stand comes" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?x ?b ?z WHERE { ?s zen:has ?o0 BIND(REGEX(\qa\q, STR(?o0)) AS ?x) BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) } ORDER BY ?b ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: unstood:str :}
   unstood s" LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 1 T=
   unstood s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" as is one before a later value that can raise" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?w ?b ?z WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) BIND(REGEX(\qa\q, STR(?o0)) AS ?w) } ORDER BY ?b ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: later:str :}
   later s" CROSS JOIN LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 1 T=
   later s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and a SELECT value before a later one that can raise" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s ((?o + 1) AS ?y) (EXISTS { ?s zen:of ?x } AS ?b) (REGEX(\qa\q, STR(?o)) AS ?w) WHERE { ?s zen:has ?o } ORDER BY ?b ?y"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: selected:str :}
   selected s" CROSS JOIN LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 1 T=
   selected s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and a value before a union joined at the run's end whose column can raise" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z ?w WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) { ?a zen:of ?v BIND(REGEX(\qa\q, STR(?v)) AS ?w) } UNION { ?a zen:cites ?w } } ORDER BY ?b ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one a join after the run meets where it may be unbound" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z ?t WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) ?z zen:cites ?t } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one the run's volatile table at its joins holds, with no lateral" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z ?t ?r WHERE { ?s zen:has ?o0 BIND(RAND() AS ?r) BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) ?z zen:cites ?t } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: tabled:str :}
   tabled s" LATERAL (SELECT sparql.arithmetic(" STR:COUNT-SUB 0 T=
   tabled s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" but not one reading a volatile value, which closes that table first" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z WHERE { ?s zen:has ?o0 BIND(RAND() AS ?r) BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?r + 1 AS ?z) } ORDER BY ?b ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and a copy only a later copy reads, which the volatile table drops" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?r ?z ?t WHERE { ?s zen:has ?o0 BIND(RAND() AS ?r) BIND(?o0 + 1 AS ?a) BIND(?a * 2 AS ?z) ?z zen:cites ?t } ORDER BY ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 2 T=
   s" and one too wide to copy over a pending volatile table, which closes it first" T-LABEL
   al 0 [type] u8 VEC:NEW {: wide:^ :}
   s\" PREFIX zen: <zen:>\nSELECT ?r ?z ?t WHERE { ?s zen:has ?o0 BIND(RAND() AS ?r) BIND(" wide VEC:APPEND
   wide BIND-ONCE-SUM  s"  AS ?a) BIND(" wide VEC:APPEND
   wide BIND-ONCE-SUM
   s"  AS ?c) BIND(?a + ?c AS ?z) ?z zen:cites ?t } ORDER BY ?z" wide VEC:APPEND
   wide VEC:BYTES store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 141 T=
   s" and one a FILTER applied before the stand reads" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(COALESCE(?o0 + 1, 0) AS ?z) FILTER(?z > 3) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one that FILTER reads beside a later BIND bound always" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z ?w WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(COALESCE(?o0 + 1, 0) AS ?z) BIND(COALESCE(?o0, 0) AS ?w) FILTER(?z > ?w) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and beside a later BIND bound always by the one before it" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?x ?w WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(COALESCE(?o0 + 1, 0) AS ?x) BIND(COALESCE(?o0, 0) AS ?z) BIND(?z AS ?w) FILTER(?x > ?w) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one a FILTER applied before the stand reads through a copy" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?w WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(COALESCE(?o0 + 1, 0) AS ?z) BIND(?z AS ?w) FILTER(?w > 3) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one that FILTER reads beside a walk's end" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z ?t WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(COALESCE(?o0 + 1, 0) AS ?z) ?u zen:of+ ?t FILTER(?z > 3 && ?t != zen:x) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and beside a BIND whose IF tests a variable bound always" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(COALESCE(?o0 + 1, 0) AS ?z) BIND(IF(BOUND(?o0), ?o0, ?o0 + 1) AS ?w) FILTER(?z > ?w) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" LATERAL (SELECT coalesce(sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one a FILTER applied before a later building value's stand reads" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?n WHERE { ?s zen:has ?o0 BIND(COALESCE(?o0 + 1, 0) AS ?z) FILTER(?z > 3) BIND(CONCAT(STR(?s), \qx\q) AS ?n) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one a FILTER applied before a walk's rest reads" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?t WHERE { ?s zen:has ?o BIND(COALESCE(?o + 1, 0) AS ?z) FILTER(?z > 3) ?s zen:of+ ?t } ORDER BY ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one beside a triple its run joins before that walk" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?t ?c WHERE { ?s zen:has ?o BIND(COALESCE(?o + 1, 0) AS ?z) ?s zen:of+ ?t . ?s zen:cites ?c FILTER(?z > ?c) } ORDER BY ?z"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one beside a BIND of a variable a later triple binds" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?n WHERE { ?s zen:has ?o0 BIND(COALESCE(?o0 + 1, 0) AS ?z) ?s zen:cites ?c BIND(?c AS ?w) FILTER(?z > ?w) BIND(CONCAT(STR(?s), \qx\q) AS ?n) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one beside a BIND of a walk's end" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?n WHERE { ?s zen:has ?o0 BIND(COALESCE(?o0 + 1, 0) AS ?z) ?u zen:of+ ?t BIND(?t AS ?w) FILTER(?z > 3 && ?w != zen:x) BIND(CONCAT(STR(?s), \qx\q) AS ?n) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one beside a BIND of an IF the store settles" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?z ?n WHERE { ?s zen:has ?o0 BIND(COALESCE(?o0 + 1, 0) AS ?z) ?s zen:cites ?c BIND(IF(isIRI(?s), ?c, 0) AS ?w) FILTER(?z > ?w) BIND(CONCAT(STR(?s), \qx\q) AS ?n) }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" and one beside a BIND of a variable the substitution binds" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?s WHERE { ?s zen:of ?t FILTER EXISTS { ?u zen:has ?o0 BIND(COALESCE(?o0 + 1, 0) AS ?z) BIND(?s AS ?w) FILTER(?z > 3 && ?w != zen:x) BIND(CONCAT(STR(?u), \qx\q) AS ?n) FILTER(?n != \qy\q || ?z < 2) } }"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" sparql.arithmetic(" STR:COUNT-SUB 1 T=
   s" but one a FILTER applied after the stand reads is the stand's column" T-LABEL
   s\" PREFIX zen: <zen:>\nSELECT ?b ?z WHERE { ?s zen:has ?o0 BIND(EXISTS { ?s zen:of ?y } AS ?b) BIND(?o0 + 1 AS ?z) FILTER(?z > 3) } ORDER BY ?b"
   store sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" CROSS JOIN LATERAL" STR:COUNT-SUB 0 T= ;

\ SLOTS-STORE's sources beside `rows` facts, one row of which, by its unique
\ subject, urn:live, urn:of, urn:kind and urn:value read.
: GATE-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.held\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"t.prod\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"z\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.fact_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:live\"}}, \"o\": {\"col\": \"live\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.fact_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:of\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.fact_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:kind\"}}, \"o\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}}, {\"rows\": {\"from\": \"t.fact_rows\", \"where\": \"ok\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:value\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ GATE-STORE's sources of urn:p and urn:q, urn:q's FROM item a head.
: GATE-HEAD-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"t.held\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o_ref\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"(SELECT * FROM t.prod)\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"z\", \"shape\": \"id\", \"indexed\": true}}]}" ;

\ A query joining the pattern to ?x and the maybe ?shown and ?other.
: GATE-QUERY ( str ^ALLOC:allocator -- str )
   {: pattern:str al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { { SELECT ?x (COUNT(?n) AS ?nn) (SAMPLE(?n) AS ?n1) WHERE { ?x <urn:p> ?n } GROUP BY ?x } BIND(IF(?nn = 1, ?n1, ?x) AS ?shown) BIND(IF(?nn = 2, ?n1, ?x) AS ?other) "
   q VEC:APPEND  pattern q VEC:APPEND  s"  }" q VEC:APPEND  q VEC:BYTES ;

\ What GATE-QUERY of GATE-STORE writes after the table that binds ?x, the
\ values of ?shown and ?other as K1 and K2.
: GATE-TEXT ( str ^ALLOC:allocator -- str )
   {: pattern:str al:^ :}
   al 0 [type] u8 VEC:NEW {: one:^ :}  al 0 [type] u8 VEC:NEW {: two:^ :}
   pattern al GATE-QUERY GATE-STORE al PAIR-SQL s"  AS t4" TEXT-AFTER
   s" (CASE sparql.equal(t4.v5,$1) WHEN true THEN t4.v6 WHEN false THEN t4.v4 END)"
   s" K1" one PAIR-REPLACE
   one VEC:BYTES
   s" (CASE sparql.equal(t4.v5,$2) WHEN true THEN t4.v6 WHEN false THEN t4.v4 END)"
   s" K2" two PAIR-REPLACE
   two VEC:BYTES ;

\ GATE-TEXT up to its outer table, t7: the pattern's own text.
: GATE-SQL ( str ^ALLOC:allocator -- str )
   GATE-TEXT {: text:str :}
   s" ) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" {: end:str :}
   text end STR:ENDS-WITH? TTRUE
   text 0 text STR:LEN end STR:LEN - STR:SLICE ;

\ How many materialized copies GATE-TEXT of the pattern reads.
: GATE-COPIES ( str ^ALLOC:allocator -- n )
   GATE-TEXT s" AS MATERIALIZED" STR:COUNT-SUB ;

\ A triple that meets a maybe variable tests it in its own FROM item, the rows
\ that bind it by `=` alone, for each triple that reads the item's row.
: TEST-GATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a triple's maybe subject meets in its FROM item" T-LABEL
   s" ?shown <urn:q> ?z" al GATE-SQL
   s"  CROSS JOIN LATERAL (SELECT K1 AS v7 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM t.prod AS t6 WHERE t5.v7 = t6.id UNION ALL SELECT * FROM t.prod AS t6 WHERE t5.v7 IS NULL AND (t5.v7 IS NULL OR t5.v7 = t6.id)) AS t6 WHERE t6.id IS NOT NULL AND t6.z IS NOT NULL"
   T$=
   s" a maybe variable a later triple of the row meets is tested at its open" T-LABEL
   s" ?st <urn:live> <urn:yes> ; <urn:of> ?shown ; <urn:kind> <urn:k> ; <urn:value> ?v"
   al GATE-SQL
   s"  CROSS JOIN LATERAL (SELECT K1 AS v8 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM (SELECT u.id AS c1, u.s AS c2, u.o AS c3, u.live AS c4, u.p AS c5 FROM t.fact_rows AS u WHERE u.ok) AS t6 WHERE t5.v8 = t6.c2 UNION ALL SELECT * FROM (SELECT u.id AS c1, u.s AS c2, u.o AS c3, u.live AS c4, u.p AS c5 FROM t.fact_rows AS u WHERE u.ok) AS t6 WHERE t5.v8 IS NULL AND (t5.v8 IS NULL OR t5.v8 = t6.c2)) AS t6 WHERE t6.c4 = t.id($3) AND t6.c5 = t.id($4) AND t6.c1 IS NOT NULL AND t6.c2 IS NOT NULL AND t6.c3 IS NOT NULL"
   T$=
   s" each of two maybe variables of a triple meets in its own branch" T-LABEL
   s" ?shown <urn:q> ?other" al GATE-SQL
   s"  CROSS JOIN LATERAL (SELECT K1 AS v7, K2 AS v8 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM t.prod AS t6 WHERE t5.v7 = t6.id AND (t5.v8 IS NULL OR t5.v8 = t6.z) UNION ALL SELECT * FROM t.prod AS t6 WHERE t5.v7 IS NULL AND t5.v8 = t6.z UNION ALL SELECT * FROM t.prod AS t6 WHERE t5.v7 IS NULL AND t5.v8 IS NULL AND (t5.v7 IS NULL OR t5.v7 = t6.id) AND (t5.v8 IS NULL OR t5.v8 = t6.z)) AS t6 WHERE t6.id IS NOT NULL AND t6.z IS NOT NULL"
   T$=
   s" a meeting with a variable bound always joins the maybe one's branches" T-LABEL
   s" ?x <urn:q> ?shown" al GATE-SQL
   s"  CROSS JOIN LATERAL (SELECT K1 AS v7 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM t.prod AS t6 WHERE t4.v4 = t6.id AND t5.v7 = t6.z UNION ALL SELECT * FROM t.prod AS t6 WHERE t4.v4 = t6.id AND t5.v7 IS NULL AND (t5.v7 IS NULL OR t5.v7 = t6.z)) AS t6 WHERE t6.z IS NOT NULL"
   T$=
   s" a group FILTER on what it binds always cuts the last branch's copy" T-LABEL
   s" ?shown <urn:q> ?z FILTER(?z != <urn:a>)" al GATE-TEXT
   s"  CROSS JOIN LATERAL (SELECT K1 AS v7 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM t.prod AS t6 WHERE t5.v7 = t6.id UNION ALL SELECT * FROM (WITH t7 AS MATERIALIZED (SELECT * FROM t.prod AS t6 WHERE coalesce(t6.z <> t.id($3),true) AND t6.id IS NOT NULL AND t6.z IS NOT NULL) SELECT * FROM t7) AS t6 WHERE t5.v7 IS NULL AND (t5.v7 IS NULL OR t5.v7 = t6.id)) AS t6 WHERE coalesce(t6.z <> t.id($3),true) AND t6.id IS NOT NULL AND t6.z IS NOT NULL) AS t8 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" a kind test the shape settles makes no copy" T-LABEL
   s" ?shown <urn:q> ?z FILTER(isIRI(?z))" al GATE-COPIES 0 T=
   s" nor does BOUND of what the group binds always" T-LABEL
   s" ?shown <urn:q> ?z FILTER(BOUND(?z))" al GATE-COPIES 0 T=
   s" nor a variable equal to itself" T-LABEL
   s" ?shown <urn:q> ?z FILTER(?z = ?z)" al GATE-COPIES 0 T=
   s" nor a test that reads no variable" T-LABEL
   s" ?shown <urn:q> ?z FILTER(true)" al GATE-COPIES 0 T=
   s" nor a conjunction of such tests" T-LABEL
   s" ?shown <urn:q> ?z FILTER(isIRI(?z) && BOUND(?z))" al GATE-COPIES 0 T=
   s" a FILTER its own tests already hold makes no copy" T-LABEL
   s" ?st <urn:live> <urn:yes> ; <urn:of> ?shown ; <urn:live> ?l FILTER(?l = <urn:yes>)"
   al GATE-SQL
   s"  CROSS JOIN LATERAL (SELECT K1 AS v8 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM (SELECT u.id AS c1, u.live AS c2, u.s AS c3 FROM t.fact_rows AS u WHERE u.ok) AS t6 WHERE t5.v8 = t6.c3 UNION ALL SELECT * FROM (SELECT u.id AS c1, u.live AS c2, u.s AS c3 FROM t.fact_rows AS u WHERE u.ok) AS t6 WHERE t5.v8 IS NULL AND (t5.v8 IS NULL OR t5.v8 = t6.c3)) AS t6 WHERE t6.c2 = t.id($3) AND t6.c1 IS NOT NULL AND t6.c3 IS NOT NULL"
   T$=
   s" nor does a FILTER that calls EXISTS" T-LABEL
   s" ?shown <urn:q> ?z FILTER EXISTS { ?z <urn:q> ?shown }" al GATE-TEXT
   s"  CROSS JOIN LATERAL (SELECT K1 AS v7 OFFSET 0) AS t5 CROSS JOIN LATERAL (SELECT * FROM t.prod AS t6 WHERE t5.v7 = t6.id UNION ALL SELECT * FROM t.prod AS t6 WHERE t5.v7 IS NULL AND (t5.v7 IS NULL OR t5.v7 = t6.id)) AS t6 WHERE EXISTS (SELECT 1 FROM t.prod AS t7 WHERE t7.id = t6.z AND t7.z = t6.id) AND t6.id IS NOT NULL AND t6.z IS NOT NULL) AS t8 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$= ;

\ What GATE-QUERY on the store writes past the grouped table binding ?x, the
\ reads k1, k2 of ?shown's and ?other's lateral as K1, K2; k2 empty if unread.
: STORE-GATE-SQL ( str str str str ^ALLOC:allocator -- str )
   {: store:str pattern:str k1:str k2:str al:^ :}
   al 0 [type] u8 VEC:NEW {: one:^ :}  al 0 [type] u8 VEC:NEW {: two:^ :}
   pattern al GATE-QUERY store al PAIR-SQL s" ) AS t3)" TEXT-AFTER
   k1 s" K1" one PAIR-REPLACE  one VEC:BYTES
   k2 STR:LEN 0<> if k2 s" K2" two PAIR-REPLACE  two VEC:BYTES then {: text:str :}
   s"  OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" {: end:str :}
   text end STR:ENDS-WITH? TTRUE
   text 0 text STR:LEN end STR:LEN - STR:SLICE ;

: TABLE-GATE-SQL ( str str str ^ALLOC:allocator -- str )
   {: pattern:str k1:str k2:str al:^ :} GATE-STORE pattern k1 k2 al STORE-GATE-SQL ;

\ GATE-QUERY of the pattern joins its table after the grouped one by a plain
\ CROSS JOIN, its one lateral the BIND's.
: UNGATED ( str ^ALLOC:allocator -- )
   {: pattern:str al:^ :}
   pattern al GATE-QUERY GATE-STORE al PAIR-SQL s" ) AS t3)" TEXT-AFTER
   s" CROSS JOIN LATERAL" STR:COUNT-SUB 1 T= ;

\ n lines ` ?x <urn:q> ?mK .`, then a union meeting ?shown.
: GATE-UNION-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE
   n 0 ?do
      s\" \n ?x <urn:q> ?m" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop
   s\" \n { ?shown <urn:q> ?z } UNION { ?shown <urn:p> ?z }" q VEC:APPEND
   q VEC:BYTES ;

\ A union's or a grouped or DISTINCT sub-SELECT's maybe variable meets in its
\ FROM item; a table whose rows depend on read order joins with no lateral.
: TEST-TABLE-GATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a union's maybe variable meets in its FROM item" T-LABEL
   s" { ?shown <urn:q> ?z } UNION { ?shown <urn:p> ?z }" s" t7.v7" s" " al TABLE-GATE-SQL
   s"  AS t6 CROSS JOIN LATERAL (SELECT (CASE sparql.equal(t6.v5,$1) WHEN true THEN t6.v6 WHEN false THEN t6.v4 END) AS v7 OFFSET 0) AS t7 CROSS JOIN LATERAL (SELECT * FROM (SELECT t4.id AS v7, t4.z AS v8 FROM t.prod AS t4 WHERE t4.id IS NOT NULL AND t4.z IS NOT NULL UNION ALL SELECT t5.s, t5.o_ref FROM t.held AS t5 WHERE t5.s IS NOT NULL AND t5.o_ref IS NOT NULL) AS t9 WHERE K1 = t9.v7 UNION ALL SELECT * FROM (WITH t10 AS MATERIALIZED (SELECT t4.id AS v7, t4.z AS v8 FROM t.prod AS t4 WHERE t4.id IS NOT NULL AND t4.z IS NOT NULL UNION ALL SELECT t5.s, t5.o_ref FROM t.held AS t5 WHERE t5.s IS NOT NULL AND t5.o_ref IS NOT NULL) SELECT * FROM t10) AS t9 WHERE K1 IS NULL AND (K1 IS NULL OR K1 = t9.v7)) AS t9) AS t11"
   T$=
   s" so does a grouped sub-SELECT's key" T-LABEL
   s" { SELECT ?shown (COUNT(?z) AS ?c) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   s" t8.v10" s" " al TABLE-GATE-SQL
   s"  AS t7 CROSS JOIN LATERAL (SELECT (CASE sparql.equal(t7.v5,$1) WHEN true THEN t7.v6 WHEN false THEN t7.v4 END) AS v10 OFFSET 0) AS t8 CROSS JOIN LATERAL (SELECT * FROM (SELECT t6.v7 AS v10, (t6.a0) AS v11 FROM (SELECT t5.id AS v7, sparql.number(count(t5.z),'integer') AS a0 FROM t.prod AS t5 WHERE t5.id IS NOT NULL AND t5.z IS NOT NULL GROUP BY t5.id) AS t6) AS t9 WHERE K1 = t9.v10 UNION ALL SELECT * FROM (WITH t10 AS MATERIALIZED (SELECT t6.v7 AS v10, (t6.a0) AS v11 FROM (SELECT t5.id AS v7, sparql.number(count(t5.z),'integer') AS a0 FROM t.prod AS t5 WHERE t5.id IS NOT NULL AND t5.z IS NOT NULL GROUP BY t5.id) AS t6) SELECT * FROM t10) AS t9 WHERE K1 IS NULL AND (K1 IS NULL OR K1 = t9.v10)) AS t9) AS t11"
   T$=
   s" and one whose fold makes the statement's first head request" T-LABEL
   GATE-HEAD-STORE
   s" { SELECT ?shown (COUNT(?z) AS ?c) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }" s" t9.v10" s" " al STORE-GATE-SQL
   s"  AS t8 CROSS JOIN LATERAL (SELECT (CASE sparql.equal(t8.v5,$1) WHEN true THEN t8.v6 WHEN false THEN t8.v4 END) AS v10 OFFSET 0) AS t9 CROSS JOIN LATERAL (SELECT * FROM (SELECT t7.v7 AS v10, (t7.a0) AS v11 FROM (SELECT t5.id AS v7, sparql.number(count(t5.z),'integer') AS a0 FROM t6 AS t5 WHERE t5.id IS NOT NULL AND t5.z IS NOT NULL GROUP BY t5.id) AS t7) AS t10 WHERE K1 = t10.v10 UNION ALL SELECT * FROM (WITH t11 AS MATERIALIZED (SELECT t7.v7 AS v10, (t7.a0) AS v11 FROM (SELECT t5.id AS v7, sparql.number(count(t5.z),'integer') AS a0 FROM t6 AS t5 WHERE t5.id IS NOT NULL AND t5.z IS NOT NULL GROUP BY t5.id) AS t7) SELECT * FROM t11) AS t10 WHERE K1 IS NULL AND (K1 IS NULL OR K1 = t10.v10)) AS t10) AS t12"
   T$=
   s" and a DISTINCT sub-SELECT's column" T-LABEL
   s" { SELECT DISTINCT ?shown ?z WHERE { ?shown <urn:q> ?z } }" s" t8.v9" s" "
   al TABLE-GATE-SQL
   s"  AS t7 CROSS JOIN LATERAL (SELECT (CASE sparql.equal(t7.v5,$1) WHEN true THEN t7.v6 WHEN false THEN t7.v4 END) AS v9 OFFSET 0) AS t8 CROSS JOIN LATERAL (SELECT * FROM (SELECT t6.v7 AS v9, t6.v8 AS v10 FROM (SELECT t5.id AS v7, t5.z AS v8 FROM t.prod AS t5 WHERE t5.id IS NOT NULL AND t5.z IS NOT NULL GROUP BY t5.id,t5.z) AS t6) AS t9 WHERE K1 = t9.v9 UNION ALL SELECT * FROM (WITH t10 AS MATERIALIZED (SELECT t6.v7 AS v9, t6.v8 AS v10 FROM (SELECT t5.id AS v7, t5.z AS v8 FROM t.prod AS t5 WHERE t5.id IS NOT NULL AND t5.z IS NOT NULL GROUP BY t5.id,t5.z) AS t6) SELECT * FROM t10) AS t9 WHERE K1 IS NULL AND (K1 IS NULL OR K1 = t9.v9)) AS t9) AS t11"
   T$=
   s" each of two maybe variables of a union meets in its own branch" T-LABEL
   s" { ?shown <urn:q> ?other } UNION { ?shown <urn:p> ?other }" s" t7.v7" s" t7.v8"
   al TABLE-GATE-SQL
   s"  AS t6 CROSS JOIN LATERAL (SELECT (CASE sparql.equal(t6.v5,$1) WHEN true THEN t6.v6 WHEN false THEN t6.v4 END) AS v7, (CASE sparql.equal(t6.v5,$2) WHEN true THEN t6.v6 WHEN false THEN t6.v4 END) AS v8 OFFSET 0) AS t7 CROSS JOIN LATERAL (SELECT * FROM (SELECT t4.id AS v7, t4.z AS v8 FROM t.prod AS t4 WHERE t4.id IS NOT NULL AND t4.z IS NOT NULL UNION ALL SELECT t5.s, t5.o_ref FROM t.held AS t5 WHERE t5.s IS NOT NULL AND t5.o_ref IS NOT NULL) AS t9 WHERE K1 = t9.v7 AND (K2 IS NULL OR K2 = t9.v8) UNION ALL SELECT * FROM (SELECT t4.id AS v7, t4.z AS v8 FROM t.prod AS t4 WHERE t4.id IS NOT NULL AND t4.z IS NOT NULL UNION ALL SELECT t5.s, t5.o_ref FROM t.held AS t5 WHERE t5.s IS NOT NULL AND t5.o_ref IS NOT NULL) AS t9 WHERE K1 IS NULL AND K2 = t9.v8 UNION ALL SELECT * FROM (WITH t10 AS MATERIALIZED (SELECT t4.id AS v7, t4.z AS v8 FROM t.prod AS t4 WHERE t4.id IS NOT NULL AND t4.z IS NOT NULL UNION ALL SELECT t5.s, t5.o_ref FROM t.held AS t5 WHERE t5.s IS NOT NULL AND t5.o_ref IS NOT NULL) SELECT * FROM t10) AS t9 WHERE K1 IS NULL AND K2 IS NULL AND (K1 IS NULL OR K1 = t9.v7) AND (K2 IS NULL OR K2 = t9.v8)) AS t9) AS t11"
   T$=
   s" a sliced, a concatenating or a sampled table joins as it did" T-LABEL
   s" { SELECT ?shown ?z WHERE { ?shown <urn:q> ?z } LIMIT 5 }" al UNGATED
   s" { SELECT ?shown (GROUP_CONCAT(?z) AS ?c) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   al UNGATED
   s" { SELECT ?shown (SAMPLE(?z) AS ?c) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   al UNGATED
   s" and so does a summing or least one" T-LABEL
   s" { SELECT ?shown (SUM(?z) AS ?c) (MIN(?z) AS ?lo) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   al UNGATED
   s" and one whose FILTER's EXISTS holds a sliced sub-SELECT" T-LABEL
   s" { ?shown <urn:q> ?z FILTER EXISTS { SELECT ?z WHERE { ?z <urn:p> ?y } LIMIT 3 } } UNION { ?shown <urn:p> ?z }"
   al UNGATED
   s" and so does one grouped by a volatile key" T-LABEL
   s" { SELECT ?shown (COUNT(?z) AS ?c) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown (RAND() AS ?r) }"
   al UNGATED
   s" a union whose copies would pass MOST keeps its CTE" T-LABEL
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: out:^ :}
   GATE-STORE s" {}" arena SCOPED-READ {: sc:^ :}
   \ At 161 lines the union's reads fit MOST and one copy of them would not.
   161 q GATE-UNION-LINES al GATE-QUERY sc out [: REJECTION-IN ;] ARENA:WITH
   out VEC:BYTES {: text:str :}
   \ The CTE is written once and read in one FROM item; the union's arms
   \ once, in it: a gate copy would write them again.
   text s" WITH t" STR:STARTS-WITH? TTRUE
   text s"  AS MATERIALIZED" STR:COUNT-SUB 1 T=
   text s" UNION ALL" STR:COUNT-SUB 1 T=
   text 5 text s"  AS MATERIALIZED" AT-OF 5 - STR:SLICE {: name:str :}
   al VEC:NEW-BYTES {: k:^ :}
   s"  " k VEC:APPEND  name k VEC:APPEND  s"  AS " k VEC:APPEND
   text k VEC:BYTES STR:COUNT-SUB 2 T=
   \ The BIND read twice is written once, in its own FROM item.
   text s" (CASE sparql.equal(t6.v5,$1) " STR:COUNT-SUB 1 T= ;

\ The statement of a query of SLOTS-STORE, the pattern following an OPTIONAL
\ that binds ?shown maybe.
: MAYBE-STATEMENT ( str ^ALLOC:allocator -- str )
   {: pattern:str al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT * WHERE { ?x <urn:p> ?m OPTIONAL { ?x <urn:q> ?shown } " q VEC:APPEND
   pattern q VEC:APPEND  s"  }" q VEC:APPEND
   q VEC:BYTES SLOTS-STORE al PAIR-SQL ;

\ What MAYBE-STATEMENT writes after its first LEFT JOIN.
: MAYBE-SQL ( str ^ALLOC:allocator -- str )
   MAYBE-STATEMENT s"  LEFT JOIN " TEXT-AFTER ;

\ MAYBE-STATEMENT of the pattern joins no OPTIONAL by a lateral, which
\ a BIND's value or a walk's step may still read.
: OPTIONAL-UNGATED ( str ^ALLOC:allocator -- )
   MAYBE-STATEMENT s" LEFT JOIN LATERAL" STR:COUNT-SUB 0 T= ;

\ An OPTIONAL binding always a maybe variable of the rows before, or maybe an
\ always one, meets it in a lateral by `=`, unless something in its group
\ stops the gate.
: TEST-OPTIONAL-GATED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL's one triple meets a maybe variable in a lateral" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z }" al MAYBE-SQL
   s" t.prod AS t1 ON t3.s = t1.id AND t1.z IS NOT NULL LEFT JOIN LATERAL (SELECT * FROM (SELECT t2.id AS v2, t2.z AS v3 FROM t.prod AS t2 WHERE t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 WHERE t1.z = t4.v2 UNION ALL SELECT * FROM (WITH t5 AS MATERIALIZED (SELECT t2.id AS v2, t2.z AS v3 FROM t.prod AS t2 WHERE t2.id IS NOT NULL AND t2.z IS NOT NULL) SELECT * FROM t5) AS t4 WHERE t1.z IS NULL AND (t1.z IS NULL OR t1.z = t4.v2)) AS t4 ON (t1.z IS NULL OR t1.z = t4.v2) WHERE t3.s IS NOT NULL AND t3.o_ref IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" and so do its two triples" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z . ?z <urn:p> ?y }" al MAYBE-SQL
   s" t.prod AS t1 ON t4.s = t1.id AND t1.z IS NOT NULL LEFT JOIN LATERAL (SELECT * FROM (SELECT t2.id AS v2, t2.z AS v3, t3.o_ref AS v4 FROM (t.prod AS t2 CROSS JOIN t.held AS t3) WHERE t2.z = t3.s AND t2.id IS NOT NULL AND t3.o_ref IS NOT NULL) AS t5 WHERE t1.z = t5.v2 UNION ALL SELECT * FROM (WITH t6 AS MATERIALIZED (SELECT t2.id AS v2, t2.z AS v3, t3.o_ref AS v4 FROM (t.prod AS t2 CROSS JOIN t.held AS t3) WHERE t2.z = t3.s AND t2.id IS NOT NULL AND t3.o_ref IS NOT NULL) SELECT * FROM t6) AS t5 WHERE t1.z IS NULL AND (t1.z IS NULL OR t1.z = t5.v2)) AS t5 ON (t1.z IS NULL OR t1.z = t5.v2) WHERE t4.s IS NOT NULL AND t4.o_ref IS NOT NULL) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" and its FILTER reading an outer variable stays in the ON" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z FILTER(?z != ?m) }" al MAYBE-SQL
   s" t.prod AS t1 ON t3.s = t1.id AND t1.z IS NOT NULL LEFT JOIN LATERAL (SELECT * FROM (SELECT t2.id AS v2, t2.z AS v3 FROM t.prod AS t2 WHERE t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 WHERE t1.z = t4.v2 UNION ALL SELECT * FROM (WITH t5 AS MATERIALIZED (SELECT t2.id AS v2, t2.z AS v3 FROM t.prod AS t2 WHERE t2.id IS NOT NULL AND t2.z IS NOT NULL) SELECT * FROM t5) AS t4 WHERE t1.z IS NULL AND (t1.z IS NULL OR t1.z = t4.v2)) AS t4 ON (t1.z IS NULL OR t1.z = t4.v2) AND (t4.v3 <> t3.o_ref) WHERE t3.s IS NOT NULL AND t3.o_ref IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" and its FILTER on its own variable cuts the copy" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z FILTER(?z != <urn:a>) }" al MAYBE-SQL
   s" t.prod AS t1 ON t3.s = t1.id AND t1.z IS NOT NULL LEFT JOIN LATERAL (SELECT * FROM (SELECT t2.id AS v2, t2.z AS v3 FROM t.prod AS t2 WHERE t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 WHERE t1.z = t4.v2 UNION ALL SELECT * FROM (WITH t5 AS MATERIALIZED (SELECT * FROM (SELECT t2.id AS v2, t2.z AS v3 FROM t.prod AS t2 WHERE t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 WHERE coalesce(t4.v3 <> t.id($1),true)) SELECT * FROM t5) AS t4 WHERE t1.z IS NULL AND (t1.z IS NULL OR t1.z = t4.v2)) AS t4 ON (t1.z IS NULL OR t1.z = t4.v2) AND coalesce(t4.v3 <> t.id($1),true) WHERE t3.s IS NOT NULL AND t3.o_ref IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" and so does an OPTIONAL nested in it" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z OPTIONAL { ?z <urn:p> ?y } }" al MAYBE-SQL
   s" t.prod AS t1 ON t4.s = t1.id AND t1.z IS NOT NULL LEFT JOIN LATERAL (SELECT * FROM (SELECT t3.id AS v2, t3.z AS v3, t2.o_ref AS v4 FROM (t.prod AS t3 LEFT JOIN t.held AS t2 ON t3.z = t2.s AND t2.o_ref IS NOT NULL) WHERE t3.id IS NOT NULL AND t3.z IS NOT NULL) AS t5 WHERE t1.z = t5.v2 UNION ALL SELECT * FROM (WITH t6 AS MATERIALIZED (SELECT t3.id AS v2, t3.z AS v3, t2.o_ref AS v4 FROM (t.prod AS t3 LEFT JOIN t.held AS t2 ON t3.z = t2.s AND t2.o_ref IS NOT NULL) WHERE t3.id IS NOT NULL AND t3.z IS NOT NULL) SELECT * FROM t6) AS t5 WHERE t1.z IS NULL AND (t1.z IS NULL OR t1.z = t5.v2)) AS t5 ON (t1.z IS NULL OR t1.z = t5.v2) WHERE t4.s IS NOT NULL AND t4.o_ref IS NOT NULL) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" each of two maybe variables meets in its own branch" T-LABEL
   s" OPTIONAL { ?x <urn:p> ?other } OPTIONAL { ?shown <urn:q> ?other }" al MAYBE-SQL
   s" t.prod AS t1 ON t4.s = t1.id AND t1.z IS NOT NULL LEFT JOIN t.held AS t2 ON t4.s = t2.s AND t2.o_ref IS NOT NULL LEFT JOIN LATERAL (SELECT * FROM (SELECT t3.id AS v2, t3.z AS v3 FROM t.prod AS t3 WHERE t3.id IS NOT NULL AND t3.z IS NOT NULL) AS t5 WHERE t1.z = t5.v2 AND (t2.o_ref IS NULL OR t2.o_ref = t5.v3) UNION ALL SELECT * FROM (SELECT t3.id AS v2, t3.z AS v3 FROM t.prod AS t3 WHERE t3.id IS NOT NULL AND t3.z IS NOT NULL) AS t5 WHERE t1.z IS NULL AND t2.o_ref = t5.v3 UNION ALL SELECT * FROM (WITH t6 AS MATERIALIZED (SELECT t3.id AS v2, t3.z AS v3 FROM t.prod AS t3 WHERE t3.id IS NOT NULL AND t3.z IS NOT NULL) SELECT * FROM t6) AS t5 WHERE t1.z IS NULL AND t2.o_ref IS NULL AND (t1.z IS NULL OR t1.z = t5.v2) AND (t2.o_ref IS NULL OR t2.o_ref = t5.v3)) AS t5 ON (t1.z IS NULL OR t1.z = t5.v2) AND (t2.o_ref IS NULL OR t2.o_ref = t5.v3) WHERE t4.s IS NOT NULL AND t4.o_ref IS NOT NULL) AS t7 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL"
   T$=
   s" two OPTIONALs in turn each meet the maybe variable, the second through a stand" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z } OPTIONAL { ?shown <urn:p> ?y }" al MAYBE-SQL
   {: turn:str :}
   turn s" LEFT JOIN LATERAL (" STR:COUNT-SUB 2 T=
   turn s" COALESCE(t1.z,t5.v2)" STR:COUNT-SUB 1 T=
   turn s" WHERE t8.v2 = t7.v2 UNION ALL" STR:COUNT-SUB 1 T=
   s" a group union's branches meet it in one lateral" T-LABEL
   s" OPTIONAL { { ?shown <urn:q> ?z } UNION { ?shown <urn:p> ?z } }" al MAYBE-SQL
   {: union:str :}
   union s" LEFT JOIN LATERAL (" STR:COUNT-SUB 1 T=
   union s" WHERE t1.z = t6.v2 UNION ALL" STR:COUNT-SUB 1 T=
   \ The last branch's copy is the one CTE: the union is none.
   union s" MATERIALIZED" STR:COUNT-SUB 1 T=
   s" a union with a branch leaving a variable of the rows before unbound meets it on its column" T-LABEL
   s" OPTIONAL { { ?x <urn:q> ?z } UNION { ?z <urn:p> ?w } }" al MAYBE-SQL
   {: side:str :}
   side s" LEFT JOIN LATERAL (" STR:COUNT-SUB 1 T=
   side s" AS t6 WHERE t4.s = t6.v0 UNION ALL " STR:COUNT-SUB 1 T=
   \ The last branch reads a copy of the rows that leave it unbound alone.
   side s" AS t6 WHERE t6.v0 IS NULL) SELECT * FROM t7) AS t6 WHERE t6.v0 IS NULL AND (t6.v0 IS NULL OR t4.s = t6.v0))" STR:COUNT-SUB 1 T=
   s" one whose other branch BINDs it keeps the meeting in the ON" T-LABEL
   s" OPTIONAL { { ?x <urn:q> ?z } UNION { ?z <urn:p> ?w BIND(?w AS ?x) } }" al OPTIONAL-UNGATED
   s" a grouped sub-SELECT meets it by its key" T-LABEL
   s" OPTIONAL { SELECT ?shown (COUNT(?z) AS ?k) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   al MAYBE-SQL {: sub:str :}
   sub s" LEFT JOIN LATERAL (" STR:COUNT-SUB 1 T=
   sub s" WHERE t1.z = t7.v2 UNION ALL" STR:COUNT-SUB 1 T=
   s" a sliced sub-SELECT keeps its CTE and meets it in the ON" T-LABEL
   s" OPTIONAL { SELECT ?shown WHERE { ?shown <urn:q> ?z } LIMIT 1 }" al MAYBE-SQL
   {: sliced:str :}
   sliced s" LATERAL" STR:COUNT-SUB 0 T=
   sliced s" AS t5 ON (t1.z IS NULL OR t1.z = t5.v2) WHERE" STR:COUNT-SUB 1 T=
   s" so does a sampling, summing or least sub-SELECT, HAVING too" T-LABEL
   s" OPTIONAL { SELECT ?shown (SAMPLE(?z) AS ?k) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   al OPTIONAL-UNGATED
   s" OPTIONAL { SELECT ?shown (SUM(?z) AS ?c) (MIN(?z) AS ?lo) WHERE { ?shown <urn:q> ?z } GROUP BY ?shown }"
   al OPTIONAL-UNGATED
   s" OPTIONAL { SELECT ?shown WHERE { ?shown <urn:q> ?z } GROUP BY ?shown HAVING(SAMPLE(?z) != <urn:a>) }"
   al OPTIONAL-UNGATED
   s" and a sampled or sliced one at any depth of the group" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z { SELECT ?z (SAMPLE(?y) AS ?k) WHERE { ?z <urn:p> ?y } GROUP BY ?z } }"
   al OPTIONAL-UNGATED
   s" OPTIONAL { ?shown <urn:q> ?z { SELECT ?z WHERE { ?z <urn:p> ?y } LIMIT 3 } }"
   al OPTIONAL-UNGATED
   s" OPTIONAL { ?shown <urn:q> ?z OPTIONAL { ?z <urn:p> ?y { SELECT ?y WHERE { ?y <urn:q> ?w } LIMIT 3 } } }"
   al OPTIONAL-UNGATED
   s" OPTIONAL { ?shown <urn:q> ?z { SELECT ?z WHERE { ?z <urn:p> ?y { SELECT ?y (SAMPLE(?w) AS ?k) WHERE { ?y <urn:q> ?w } GROUP BY ?y } } } }"
   al OPTIONAL-UNGATED
   s" and one under an EXISTS in a nested group's FILTER" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z { ?z <urn:p> ?y FILTER NOT EXISTS { SELECT ?y WHERE { ?y <urn:q> ?w } LIMIT 3 } } }"
   al OPTIONAL-UNGATED
   s" a volatile call in its group keeps today's text" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z BIND(RAND() AS ?r) }" al OPTIONAL-UNGATED
   s" and so does a building call in a nested group's FILTER" T-LABEL
   s\" OPTIONAL { ?shown <urn:q> ?z { ?z <urn:p> ?y FILTER(CONCAT(STR(?y), \"a\") != \"b\") } }" al OPTIONAL-UNGATED
   s" and an EXISTS in a BIND" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z BIND(EXISTS { ?z <urn:p> ?y } AS ?e) }" al OPTIONAL-UNGATED
   s" and a nested OPTIONAL under an EXISTS that substitutes a binding" T-LABEL
   s" FILTER EXISTS { ?m <urn:q> ?w OPTIONAL { ?w <urn:p> ?v } OPTIONAL { ?v <urn:q> ?z OPTIONAL { ?z <urn:p> ?y } } }" al OPTIONAL-UNGATED
   s" and a CTE its group's fold appends" T-LABEL
   s" OPTIONAL { ?shown <urn:q> ?z . ?z <urn:p>+ ?w }" al OPTIONAL-UNGATED ;

: TEST-OPTIONAL-OWN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an OPTIONAL's FILTER meets the group's own variable with a strict =" T-LABEL
   s" SELECT ?s ?f WHERE { ?s <urn:q> ?m OPTIONAL { ?f <urn:p> ?s . ?f <urn:q> ?z FILTER NOT EXISTS { ?b <urn:q> ?f } } }"
   SLOTS-STORE al PAIR-SQL s"  LEFT JOIN " TEXT-AFTER {: a:str :}
   a s" NOT EXISTS (" STR:COUNT-SUB 1 T=
   a s" IS NULL OR" STR:COUNT-SUB 0 T=
   s" and so does an EXISTS nested in it" T-LABEL
   s" SELECT ?s ?f WHERE { ?s <urn:q> ?m OPTIONAL { ?f <urn:p> ?s FILTER NOT EXISTS { ?g <urn:p> ?s FILTER NOT EXISTS { ?b <urn:q> ?f } } } }"
   SLOTS-STORE al PAIR-SQL s"  LEFT JOIN " TEXT-AFTER {: b:str :}
   b s" NOT EXISTS (" STR:COUNT-SUB 2 T=
   b s" IS NULL OR" STR:COUNT-SUB 0 T=
   s" a variable only a nested OPTIONAL binds meets where it is NULL" T-LABEL
   s" SELECT ?s ?f WHERE { ?s <urn:q> ?m OPTIONAL { ?f <urn:p> ?s OPTIONAL { ?f <urn:q> ?x } FILTER NOT EXISTS { ?b <urn:p> ?x } } }"
   SLOTS-STORE al PAIR-SQL {: c:str :}
   c s" NOT (CASE WHEN t1.z IS NOT NULL THEN EXISTS (" STR:COUNT-SUB 1 T=
   c s" ELSE EXISTS (SELECT 1 FROM t.held AS t4 WHERE t4.s IS NOT NULL AND t4.o_ref IS NOT NULL) END)"
   STR:COUNT-SUB 1 T= ;

\ SELECT ?s of `?s <urn:q> ?m`, an OPTIONAL `?s <urn:p> ?y` and an EXISTS of
\ `?w <urn:p> ?y` and n lines ` ?w <urn:q> ?aK .`.
: SPLIT-LINES ( n ^VEC:vector<u8> -- str )
   {: n:n q:^ :}
   q 0 VEC:RESIZE
   s\" SELECT ?s WHERE {\n ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y }\n FILTER EXISTS { ?w <urn:p> ?y ."
   q VEC:APPEND
   n 0 ?do
      s\" \n ?w <urn:q> ?a" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  ." q VEC:APPEND
   loop  s\" \n }\n}" q VEC:APPEND  q VEC:BYTES ;

\ An EXISTS or NOT EXISTS meeting a value an OPTIONAL binds splits by whether
\ the row binds it, unless the pieces' reads would pass MOST.
: TEST-EXISTS-SPLIT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" an EXISTS meeting a value an OPTIONAL binds splits by whether it is bound"
   T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } FILTER EXISTS { ?w <urn:p> ?y } }"
   SLOTS-STORE al PAIR-SQL s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t4.v0),$3,t.term(t4.v2)))::text AS b FROM (SELECT t2.id AS v0, t1.o_ref AS v2 FROM t.prod AS t2 LEFT JOIN t.held AS t1 ON t2.id = t1.s AND t1.o_ref IS NOT NULL WHERE (CASE WHEN t1.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.o_ref = t1.o_ref AND t3.s IS NOT NULL) ELSE EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.s IS NOT NULL AND t3.o_ref IS NOT NULL) END) AND t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$=
   s" and a NOT EXISTS is the NOT of the split" T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } FILTER NOT EXISTS { ?w <urn:p> ?y } }"
   SLOTS-STORE al PAIR-SQL s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t4.v0),$3,t.term(t4.v2)))::text AS b FROM (SELECT t2.id AS v0, t1.o_ref AS v2 FROM t.prod AS t2 LEFT JOIN t.held AS t1 ON t2.id = t1.s AND t1.o_ref IS NOT NULL WHERE NOT (CASE WHEN t1.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.o_ref = t1.o_ref AND t3.s IS NOT NULL) ELSE EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.s IS NOT NULL AND t3.o_ref IS NOT NULL) END) AND t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$=
   al 0 [type] u8 VEC:NEW {: q:^ :}
   s" an EXISTS whose pieces would read past MOST is written as ungated" T-LABEL
   \ The body is read once more in the split: 82 lines fit MOST, 83 do not.
   82 q SPLIT-LINES SLOTS-STORE al PAIR-SQL {: fits:str :}
   fits s" (CASE WHEN " STR:COUNT-SUB 1 T=
   fits s" IS NULL OR" STR:COUNT-SUB 0 T=
   83 q SPLIT-LINES SLOTS-STORE al PAIR-SQL {: past:str :}
   past s" (CASE WHEN " STR:COUNT-SUB 0 T=
   past s" WHERE EXISTS (SELECT 1 FROM t.held AS t3" STR:COUNT-SUB 1 T=
   past s" (t1.o_ref IS NULL OR t3.o_ref = t1.o_ref)" STR:COUNT-SUB 1 T=
   s" an EXISTS over a variable predicate's source union splits too" T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } FILTER EXISTS { ?w ?p ?y } }"
   SLOTS-STORE al PAIR-SQL {: arms:str :}
   arms s" IS NOT NULL THEN EXISTS (" STR:COUNT-SUB 1 T=
   arms s" ELSE EXISTS (" STR:COUNT-SUB 1 T=
   arms s" IS NULL OR" STR:COUNT-SUB 0 T= ;

\ A MINUS meeting a value an OPTIONAL binds splits by whether the row binds
\ it, unless its group's fold adds a CTE.
: TEST-MINUS-SPLIT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a MINUS sharing only a value an OPTIONAL binds meets it by =" T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } MINUS { ?w <urn:p> ?y } }"
   SLOTS-STORE al PAIR-SQL s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t4.v0),$3,t.term(t4.v2)))::text AS b FROM (SELECT t2.id AS v0, t1.o_ref AS v2 FROM t.prod AS t2 LEFT JOIN t.held AS t1 ON t2.id = t1.s AND t1.o_ref IS NOT NULL WHERE NOT EXISTS (SELECT 1 FROM t.held AS t3 WHERE t1.o_ref = t3.o_ref AND t3.s IS NOT NULL OFFSET 0) AND t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$=
   s" a MINUS sharing two such values splits in a CASE" T-LABEL
   s" SELECT ?s ?y ?z WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } OPTIONAL { ?m <urn:p> ?z } MINUS { ?y <urn:p> ?z } }"
   SLOTS-STORE al PAIR-SQL s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(56+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t5.v0),$3,t.term(t5.v2),$4,t.term(t5.v3)))::text AS b FROM (SELECT t3.id AS v0, t1.o_ref AS v2, t2.o_ref AS v3 FROM t.prod AS t3 LEFT JOIN t.held AS t1 ON t3.id = t1.s AND t1.o_ref IS NOT NULL LEFT JOIN t.held AS t2 ON t3.z = t2.s AND t2.o_ref IS NOT NULL WHERE NOT (CASE WHEN t1.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t4 WHERE t1.o_ref = t4.s AND (t2.o_ref IS NULL OR t2.o_ref = t4.o_ref) AND t4.o_ref IS NOT NULL) WHEN t2.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t4 WHERE t2.o_ref = t4.o_ref AND t4.s IS NOT NULL) ELSE false END) AND t3.id IS NOT NULL AND t3.z IS NOT NULL) AS t5 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$=
   s" a MINUS sharing a value bound always too has a read ELSE" T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } MINUS { ?s <urn:p> ?y } }"
   SLOTS-STORE al PAIR-SQL s" SELECT $1||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(52+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($2,t.term(t4.v0),$3,t.term(t4.v2)))::text AS b FROM (SELECT t2.id AS v0, t1.o_ref AS v2 FROM t.prod AS t2 LEFT JOIN t.held AS t1 ON t2.id = t1.s AND t1.o_ref IS NOT NULL WHERE NOT (CASE WHEN t1.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.s = t2.id AND t1.o_ref = t3.o_ref) ELSE EXISTS (SELECT 1 FROM t.held AS t3 WHERE t3.s = t2.id AND t3.o_ref IS NOT NULL) END) AND t2.id IS NOT NULL AND t2.z IS NOT NULL) AS t4 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$=
   s" a CASE piece holding an EXISTS PostgreSQL plans twice ends in OFFSET 0"
   T-LABEL
   s" SELECT ?s ?y ?z WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } OPTIONAL { ?m <urn:p> ?z } MINUS { ?y <urn:p> ?z FILTER(?z = <urn:a> || EXISTS { ?z <urn:q> ?w }) } }"
   SLOTS-STORE al PAIR-SQL s" SELECT $2||coalesce(string_agg(r.b,','),'')||']}}' FROM (SELECT q.*,sparql.within(56+sum(octet_length(q.b)+1) OVER (ROWS UNBOUNDED PRECEDING),1048576) AS n FROM (SELECT jsonb_strip_nulls(jsonb_build_object($3,t.term(t6.v0),$4,t.term(t6.v2),$5,t.term(t6.v3)))::text AS b FROM (SELECT t3.id AS v0, t1.o_ref AS v2, t2.o_ref AS v3 FROM t.prod AS t3 LEFT JOIN t.held AS t1 ON t3.id = t1.s AND t1.o_ref IS NOT NULL LEFT JOIN t.held AS t2 ON t3.z = t2.s AND t2.o_ref IS NOT NULL WHERE NOT (CASE WHEN t1.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t4 WHERE ((t4.o_ref = t.id($1)) OR EXISTS (SELECT 1 FROM t.prod AS t5 WHERE t5.id = t4.o_ref AND t5.z IS NOT NULL)) AND t1.o_ref = t4.s AND (t2.o_ref IS NULL OR t2.o_ref = t4.o_ref) AND t4.o_ref IS NOT NULL OFFSET 0) WHEN t2.o_ref IS NOT NULL THEN EXISTS (SELECT 1 FROM t.held AS t4 WHERE ((t4.o_ref = t.id($1)) OR EXISTS (SELECT 1 FROM t.prod AS t5 WHERE t5.id = t4.o_ref AND t5.z IS NOT NULL)) AND t2.o_ref = t4.o_ref AND t4.s IS NOT NULL OFFSET 0) ELSE false END) AND t3.id IS NOT NULL AND t3.z IS NOT NULL) AS t6 OFFSET 0) AS q) AS r WHERE r.n IS NOT NULL" T$=
   s" and one holding none does not" T-LABEL
   s" SELECT ?s ?y ?z WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } OPTIONAL { ?m <urn:p> ?z } MINUS { ?y <urn:p> ?z FILTER(?z = <urn:a> || ?z = <urn:b>) } }"
   SLOTS-STORE al PAIR-SQL {: none:str :}
   none s" (CASE WHEN " STR:COUNT-SUB 1 T=
   \ The one OFFSET 0 is the result's.
   none s" OFFSET 0)" STR:COUNT-SUB 1 T=
   s" a MINUS whose group's fold adds a CTE takes no gate" T-LABEL
   s" SELECT ?s ?y WHERE { ?s <urn:q> ?m OPTIONAL { ?s <urn:p> ?y } MINUS { { ?s <urn:p> ?y } UNION { ?y <urn:q> ?s } } }"
   SLOTS-STORE al PAIR-SQL {: cte:str :}
   cte s" CASE WHEN" STR:COUNT-SUB 0 T=
   cte s" IS NULL OR" STR:COUNT-SUB 1 T= ;

\ A fenced group's reach, read by its by-branch or arms CTE and by a deeper
\ reach's body, also of a key a sub-SELECT binds, whose one CTE the reach
\ and the enclosing group read; five groups that join none.
: TEST-REACH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a by-branch OPTIONAL's numbered CTE reads its group's reach" T-LABEL
   s" SELECT * WHERE { ?s <urn:t> <urn:k> OPTIONAL { ?s <urn:a> ?a OPTIONAL { ?s <urn:d> ?d } } }"
   LATE-STORE al PAIR-SQL {: a:str :}
   a s" AS MATERIALIZED (SELECT DISTINCT * FROM " STR:COUNT-SUB 1 T=
   a s" AS rn FROM t2 AS t3 CROSS JOIN k.n AS t4 " STR:COUNT-SUB 1 T=
   s" a by-branch OPTIONAL's numbered CTE reads the reach of a sub-SELECT's key"
   T-LABEL
   s" SELECT * WHERE { { SELECT ?s WHERE { ?s <urn:t> <urn:k> } } OPTIONAL { ?s <urn:a> ?a OPTIONAL { ?s <urn:d> ?d } } }"
   LATE-STORE al PAIR-SQL {: e:str :}
   e s" WITH t3 AS MATERIALIZED (SELECT t2.id AS v1 FROM k.n AS t2 " STR:STARTS-WITH? TTRUE
   e s" t5 AS MATERIALIZED (SELECT DISTINCT * FROM (SELECT t4.v1 AS v1 FROM t3 AS t4) AS p)"
   STR:COUNT-SUB 1 T=
   e s" AS rn FROM t5 AS t6 CROSS JOIN k.n AS t7 " STR:COUNT-SUB 1 T=
   e s" FROM t3 AS t" STR:COUNT-SUB 2 T=
   s" two fenced OPTIONALs read one CTE of a sub-SELECT's key" T-LABEL
   s" SELECT * WHERE { { SELECT ?s WHERE { ?s <urn:t> <urn:k> } } OPTIONAL { ?s <urn:a> ?a OPTIONAL { ?s <urn:d> ?d } } OPTIONAL { ?s <urn:b> ?b OPTIONAL { ?s <urn:d> ?e } } }"
   LATE-STORE al PAIR-SQL {: f:str :}
   f s" (SELECT t2.id AS v1 FROM k.n AS t2 " STR:COUNT-SUB 1 T=
   f s" AS MATERIALIZED t" STR:COUNT-SUB 0 T=
   s" a union's arms CTE reads its group's reach" T-LABEL
   s" SELECT * WHERE { ?s <urn:t> <urn:k> OPTIONAL { ?s <urn:a> ?a . ?s <urn:d> ?d } }"
   LATE-STORE al PAIR-SQL {: b:str :}
   b s" AS MATERIALIZED (SELECT DISTINCT * FROM " STR:COUNT-SUB 1 T=
   b s" t5 AS MATERIALIZED (SELECT t3.v0 AS v0, t4.a AS v1 FROM t2 AS t3 "
   STR:COUNT-SUB 1 T=
   s" a deeper reach's body reads the reach around it" T-LABEL
   s" SELECT * WHERE { ?s <urn:t> <urn:k> OPTIONAL { ?s <urn:a> ?a OPTIONAL { ?s <urn:b> ?b OPTIONAL { ?s <urn:d> ?d } } } }"
   LATE-STORE al PAIR-SQL {: c:str :}
   c s" AS MATERIALIZED (SELECT DISTINCT * FROM " STR:COUNT-SUB 2 T=
   c s" (SELECT DISTINCT * FROM (SELECT t3.v0 AS v0 FROM t2 AS t3 "
   STR:COUNT-SUB 1 T=
   s" a flat OPTIONAL joins no reach" T-LABEL
   s" SELECT * WHERE { ?s <urn:t> <urn:k> OPTIONAL { ?s <urn:a> ?a . ?s <urn:b> ?b } }"
   LATE-STORE al PAIR-SQL s" DISTINCT" STR:COUNT-SUB 0 T=
   s" a lone-union OPTIONAL joins no reach and stays by branch" T-LABEL
   s" SELECT * WHERE { ?s <urn:t> <urn:k> OPTIONAL { ?s <urn:d> ?d } }"
   LATE-STORE al PAIR-SQL {: d:str :}
   d s" DISTINCT" STR:COUNT-SUB 0 T=  d s" row_number()" STR:COUNT-SUB 1 T=
   s" an OPTIONAL in an EXISTS joins no reach" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:t> <urn:k> FILTER EXISTS { ?s <urn:a> ?a OPTIONAL { ?s <urn:b> ?b . ?s <urn:d> ?d } } }"
   LATE-STORE al PAIR-SQL s" DISTINCT" STR:COUNT-SUB 0 T=
   s" a group sharing only a variable bound after its nested OPTIONAL joins no reach"
   T-LABEL
   s" SELECT * WHERE { ?x <urn:t> <urn:k> OPTIONAL { ?s <urn:a> ?a OPTIONAL { ?s <urn:d> ?d } ?s <urn:c> ?x } }"
   LATE-STORE al PAIR-SQL s" DISTINCT" STR:COUNT-SUB 0 T=
   s" a group with a triple no source holds joins no reach" T-LABEL
   s" SELECT * WHERE { ?x <urn:t> ?w . OPTIONAL { ?x <urn:a> ?v . ?x <urn:d> ?u . ?x <urn:none> ?n } }"
   LATE-STORE al PAIR-SQL s" MATERIALIZED" STR:COUNT-SUB 0 T= ;

\ A group, or an EXISTS group, no source can match compiles none of its FILTERs.
: TEST-DEAD-FILTERS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a group with a triple no source holds compiles no FILTER EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:none> ?o FILTER EXISTS { ?o <urn:a> ?x FILTER EXISTS { ?x <urn:a> ?y } } }"
   LATE-STORE al PAIR-SQL
   s" SELECT * WHERE { ?s <urn:none> ?o }" LATE-STORE al PAIR-SQL T$=
   s" an EXISTS group no source can match compiles no FILTER EXISTS" T-LABEL
   s" SELECT * WHERE { ?s <urn:a> ?o FILTER EXISTS { ?o <urn:none> ?x FILTER EXISTS { ?x <urn:a> ?y } } }"
   LATE-STORE al PAIR-SQL
   s" SELECT * WHERE { ?s <urn:a> ?o FILTER EXISTS { ?o <urn:none> ?x } }"
   LATE-STORE al PAIR-SQL T$= ;

: TEST-PART-VALUES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a constant a part's values do not list meets none of its columns"
   T-LABEL
   s\" SELECT ?s WHERE { ?s ?p \"C-100\" }" VALUES-STORE al PAIR-SQL
   {: a:str :}
   a s" .st = " STR:COUNT-SUB 0 T=  a s" .tx = " STR:COUNT-SUB 1 T=
   s" a constant the values list meets the part's column" T-LABEL
   s\" SELECT ?s WHERE { ?s ?p \"known\" }" VALUES-STORE al PAIR-SQL
   {: b:str :}
   \ Each test is its source's VALUES row's ok and a term of the read's OR.
   b s" .st = " STR:COUNT-SUB 2 T=  b s" .tx = " STR:COUNT-SUB 2 T=
   s" a triple of only such a column is the query's empty form" T-LABEL
   s\" SELECT ?s WHERE { ?s <urn:state> \"C-100\" }" VALUES-STORE al PAIR-SQL
   {: c:str :}
   c s" (SELECT WHERE false)" STR:COUNT-SUB 1 T=
   c s" t.f" STR:COUNT-SUB 0 T=
   s" a VALUES binds the part's column only to what it lists" T-LABEL
   s\" SELECT ?s ?o WHERE { VALUES ?o { \"known\" \"C-100\" } ?s <urn:state> ?o }"
   VALUES-STORE al PAIR-SQL {: d:str :}
   d s" .st IN (t.txt($1))" STR:COUNT-SUB 1 T=
   d s" t.txt($2)" STR:COUNT-SUB 0 T=
   s" a VALUES of only an unlisted text writes its clause as false alone"
   T-LABEL
   s\" SELECT ?s ?o WHERE { VALUES ?o { \"C-100\" } ?s <urn:state> ?o }"
   VALUES-STORE al PAIR-SQL {: e:str :}
   e s" t.f" STR:COUNT-SUB 0 T=
   e s" (SELECT WHERE false)" STR:COUNT-SUB 1 T=
   e s" sparql.in" STR:COUNT-SUB 0 T=
   s" a FILTER IN of only unlisted texts kills the part's candidate" T-LABEL
   s\" SELECT ?s ?o WHERE { ?s <urn:state> ?o FILTER(?o IN (\"C-100\", \"zz\")) }"
   VALUES-STORE al PAIR-SQL {: f:str :}
   f s" t.f" STR:COUNT-SUB 0 T=
   f s" (SELECT WHERE false)" STR:COUNT-SUB 1 T=
   s" an undecided FILTER IN of unlisted texts writes false alone" T-LABEL
   \ No triple reads ?p, a BIND of ?o, so narrowing leaves the IN undecided.
   s\" SELECT ?s ?p WHERE { ?s <urn:state> ?o BIND(?o AS ?p) FILTER(?p IN (\"C-100\", \"zz\")) }"
   VALUES-STORE al PAIR-SQL {: g:str :}
   g s" t.f AS t1 WHERE false)" STR:COUNT-SUB 1 T=
   g s" sparql.in" STR:COUNT-SUB 0 T=
   al TEST-TESTED-VALUES al TEST-TERM-VALUES ;

\ A one-row VALUES whose every cell the projection writes is one empty
\ solution and joins no table.
: TEST-ONE-ROW-VALUES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a one-row VALUES of cells written inline writes no table" T-LABEL
   s" SELECT ?s ?x WHERE { VALUES (?x) { (1) } ?s <urn:state> ?o }"
   VALUES-STORE al PAIR-SQL {: a:str :}
   a s" generate_series" STR:COUNT-SUB 0 T=  a s" $2 AS v0" STR:COUNT-SUB 1 T= ;

\ Labels in t.node, read by urn:label and urn:name, maybe NULL; t.facts
\ by its predicate column p; urn:b in t.many's `cols`; t.pairs by its
\ predicate `cols`.
: PRESENT-BASE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"str\", \"indexed\": true}}, {\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:name\"}}, \"o\": {\"col\": \"label\", \"shape\": \"str\", \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.many\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:b\"}}, \"o\": {\"cols\": [{\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}, {\"col\": \"o_name\", \"shape\": \"str\", \"indexed\": true}]}}, {\"from\": \"t.pairs\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"cols\": [{\"col\": \"p1\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"p2\", \"shape\": \"id\", \"indexed\": true}]}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ PRESENT-BASE with `present` labelled on label, has_p on p, has_text on
\ o_text and has_p1 on p1.
: PRESENT-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al 0 [type] u8 VEC:NEW {: b:^ :}
   al 0 [type] u8 VEC:NEW {: c:^ :}
   al 0 [type] u8 VEC:NEW {: d:^ :}
   PRESENT-BASE s\" {\"col\": \"label\", \"shape\": \"str\", \"indexed\": true}"
   s\" {\"col\": \"label\", \"shape\": \"str\", \"present\": \"labelled\", \"indexed\": true}"
   a PAIR-REPLACE
   a VEC:BYTES s\" {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}"
   s\" {\"col\": \"p\", \"shape\": \"id\", \"present\": \"has_p\", \"indexed\": true}"
   b PAIR-REPLACE
   b VEC:BYTES s\" {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}"
   s\" {\"col\": \"o_text\", \"shape\": \"str\", \"present\": \"has_text\", \"indexed\": true}"
   c PAIR-REPLACE
   c VEC:BYTES s\" {\"col\": \"p1\", \"shape\": \"id\", \"indexed\": true}"
   s\" {\"col\": \"p1\", \"shape\": \"id\", \"present\": \"has_p1\", \"indexed\": true}"
   d PAIR-REPLACE d VEC:BYTES ;

\ text with each null test of a column PRESENT-STORE gives `present`
\ replaced by that test.
: PRESENT-TESTS ( str ^ALLOC:allocator -- str ) {: text:str al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}
   al 0 [type] u8 VEC:NEW {: b:^ :}
   al 0 [type] u8 VEC:NEW {: c:^ :}
   al 0 [type] u8 VEC:NEW {: d:^ :}
   text s" .label IS NOT NULL" s" .labelled" a PAIR-REPLACE
   a VEC:BYTES s" .p IS NOT NULL" s" .has_p" b PAIR-REPLACE
   b VEC:BYTES s" .o_text IS NOT NULL" s" .has_text" c PAIR-REPLACE
   c VEC:BYTES s" .p1 IS NOT NULL" s" .has_p1" d PAIR-REPLACE
   d VEC:BYTES ;

\ The query on PRESENT-STORE writes what it writes on PRESENT-BASE with
\ PRESENT-TESTS, where that text tests `col` n times.
: PRESENT-SAME ( str str n ^ALLOC:allocator -- )
   {: q:str col:str n:n al:^ :}
   q PRESENT-BASE al PAIR-SQL {: before:str :}
   before col STR:COUNT-SUB n T=
   before al PRESENT-TESTS q al PRESENT-STORE al PAIR-SQL T$= ;

: TEST-PRESENT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a variable at a present slot tests its present column" T-LABEL
   s" SELECT ?s ?l WHERE { ?s <urn:label> ?l }"
   s" u.label IS NOT NULL" 1 al PRESENT-SAME
   s" a negated set at a present slot tests its present column" T-LABEL
   s" SELECT ?s ?o WHERE { ?s !(<urn:x>) ?o }"
   s" IS NOT TRUE AND u.p IS NOT NULL" 1 al PRESENT-SAME
   s" a negated set at a present cols entry tests its present column"
   T-LABEL
   s" SELECT ?s ?o WHERE { ?s !(<urn:x>) ?o }"
   s" (u.p1 IS NOT NULL AND (u.p1 IN " 1 al PRESENT-SAME
   s" a cols entry's present column tests it among the others" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:b> ?o }"
   s" (u.o_text IS NOT NULL OR " 1 al PRESENT-SAME
   s" a need one FROM item's sources share tests the present column" T-LABEL
   s" SELECT * WHERE { <urn:x> ?p ?o }"
   s" AS t1(v0_0, v0_1, v1) WHERE u.id = t.id($1) AND u.label IS NOT NULL" 1
   al PRESENT-SAME
   s" a joined group's need tests the present column" T-LABEL
   s" SELECT ?s ?l ?m WHERE { ?s <urn:label> ?l . ?s <urn:name> ?m }"
   s" u.label IS NOT NULL" 2 al PRESENT-SAME
   s" an OPTIONAL's need tests the present column in its ON" T-LABEL
   s" SELECT ?s ?l WHERE { ?s <urn:x> ?o OPTIONAL { ?s <urn:label> ?l } }"
   s" u.label IS NOT NULL" 1 al PRESENT-SAME ;

\ urn:p's object in t.f, a `cols` of o_ref under object_ok and o_name under
\ measure_ok; for kind 1, also o in t.g.
: GUARD-STORE ( n -- str )
   {: kind:n :}
   kind 0= if
      s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"guard\": \"object_ok\", \"indexed\": true}, {\"col\": \"o_name\", \"shape\": \"str\", \"guard\": \"measure_ok\", \"indexed\": true}]}}]}" exit
   then
      s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"guard\": \"object_ok\", \"indexed\": true}, {\"col\": \"o_name\", \"shape\": \"str\", \"guard\": \"measure_ok\", \"indexed\": true}]}}, {\"from\": \"t.g\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}]}" ;

: GUARD-TRIPLES ( ^VEC:vector<u8> n -- ) {: q:^ k:n :}
   s" SELECT * WHERE {" q VEC:APPEND
   k 0 ?do
      s"  ?s" q VEC:APPEND  i FMT:INT$ q VEC:APPEND
      s"  <urn:p> ?o" q VEC:APPEND  i FMT:INT$ q VEC:APPEND  s"  ." q VEC:APPEND
   loop s"  }" q VEC:APPEND ;

\ A guarded `cols` is read in its one source, each entry under its guard.
: TEST-GUARDED ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}  al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a guarded cols reads its entries under their guards in one FROM item"
   T-LABEL
   1 q [: GUARD-TRIPLES ;] HEAVY-TEXT
   0 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES {: text:str :}
   text s" UNION" STR:COUNT-SUB 0 T=
   text s" CASE WHEN t1.object_ok THEN t1.o_ref END" STR:CONTAINS? TTRUE
   text s" CASE WHEN t1.measure_ok THEN t1.o_name END" STR:CONTAINS? TTRUE
   s" a meet on a guarded value compares its bare column"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?o . ?o <urn:p> ?x }"
   0 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  WHERE t1.object_ok AND " STR:CONTAINS? TTRUE
   sql VEC:BYTES s"  AND t1.o_ref = t2.s" STR:CONTAINS? TTRUE
   s" a FILTER = or IN on a guarded value tests its bare column" T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?o . ?o <urn:p> ?x FILTER(?o = <urn:a>) }"
   0 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  WHERE t1.object_ok AND " STR:CONTAINS? TTRUE
   sql VEC:BYTES s"  AND t1.o_ref = t.id(" STR:CONTAINS? TTRUE
   s" SELECT * WHERE {?s <urn:p> ?o.?o <urn:p> ?x FILTER(?o IN (<urn:a>,<urn:b>))}"
   0 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  WHERE t1.object_ok AND " STR:CONTAINS? TTRUE
   sql VEC:BYTES s"  AND t1.o_ref IN (t.id(" STR:CONTAINS? TTRUE
   s" SELECT * WHERE { ?s <urn:p> ?o . ?o <urn:p> ?x FILTER(?s = ?o) }"
   0 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s"  AND (t1.s = t1.o_ref)" STR:CONTAINS? TTRUE
   s" a walk from a guarded value's end steps by its guard and bare column"
   T-LABEL
   s" SELECT ?s WHERE { ?x <urn:p> ?z . ?x ^<urn:p>+ ?s }"
   0 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" p.ag AND p.an = " STR:COUNT-SUB 2 T=
   sql VEC:BYTES s" END AS an" STR:COUNT-SUB 0 T=
   s" a walk over a guarded value and another source steps by its guard"
   T-LABEL
   s" SELECT ?s WHERE { ?x <urn:p> ?z . ?x ^<urn:p>+ ?s }"
   1 GUARD-STORE s" {}" arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" p.ag AND p.an = " STR:COUNT-SUB 3 T=
   sql VEC:BYTES s" END AS an" STR:COUNT-SUB 0 T= ;

\ urn:p's object in t.f, a `cols` of o_name, or o_ref with named false,
\ under object_ok, and o_measure under measure_ok, keyed on o_key in set
\ measures where keyed; out holds the text.
: GUARD-KEYED ( bool bool ^VEC:vector<u8> -- str )
   {: named:bool keyed:bool out:^ :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"measures\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": "
   out VEC:APPEND
   named if s\" \"o_name\", \"shape\": \"str\"" else s\" \"o_ref\", \"shape\": \"id\"" then
   out VEC:APPEND
   s\" , \"guard\": \"object_ok\", \"indexed\": true}, {\"col\": \"o_measure\", \"shape\": \"id\", \"guard\": \"measure_ok\""
   out VEC:APPEND
   keyed if s\" , \"key\": {\"col\": \"o_key\", \"set\": \"measures\"}" out VEC:APPEND then
   s\" , \"indexed\": true}]}}]}" out VEC:APPEND out VEC:BYTES ;

\ The query's statement on GUARD-KEYED's store, urn:m's key 7 in measures.
: GUARD-KEYED-SQL ( str bool bool ^ARENA:arena -- str )
   {: q:str named:bool keyed:bool arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: text:^ :}  al 0 [type] u8 VEC:NEW {: sql:^ :}
   named keyed text GUARD-KEYED
   s\" {\"measures\": {\"urn:m\": \"{7}\"}}" arena SCOPED-READ {: sc:^ :}
   q sc sql HEAVY-COMPILE drop TTRUE sql VEC:BYTES ;

\ A guarded entry's key matches a constant its set lists under its guard,
\ and leaves its variable read as an unkeyed entry's.
: TEST-GUARD-KEYED ( ^ARENA:arena -- ) {: arena:^ :}
   s" a keyed entry matches a listed constant by its key under its guard"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:p> <urn:m> }" false true arena GUARD-KEYED-SQL
   {: listed:str :}
   listed s" (t1.measure_ok AND t1.o_key = (E'{7}'::bigint[])[1])" STR:CONTAINS?
   TTRUE
   listed s" (t1.object_ok AND t1.o_ref = t.id(" STR:CONTAINS? TTRUE
   listed s" o_measure" STR:COUNT-SUB 0 T=
   s" a keyed entry has no arm for a constant its set does not list" T-LABEL
   s" SELECT * WHERE { ?s <urn:p> <urn:x> }" false true arena GUARD-KEYED-SQL
   {: unlisted:str :}
   unlisted s" measure_ok" STR:COUNT-SUB 0 T=
   unlisted s" t1.object_ok AND t1.o_ref = t.id(" STR:CONTAINS? TTRUE
   s" a keyed entry's variable reads as an unkeyed entry's" T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?o }" {: spread:str :}
   spread false true arena GUARD-KEYED-SQL
   spread false false arena GUARD-KEYED-SQL T$=
   s" SELECT * WHERE { ?s <urn:p> ?o FILTER(?o = <urn:m>) }" {: lone:str :}
   lone true true arena GUARD-KEYED-SQL {: text:str :}
   text s" t1.o_measure AS v1" STR:CONTAINS? TTRUE
   text s" o_name" STR:COUNT-SUB 0 T=
   text lone true false arena GUARD-KEYED-SQL T$= ;

\ t.f's unique s, its urn:pred keyed on p, its urn:obj a `cols` of o_ref under
\ valued for urn:cites and o_name for urn:names; t.n's unique id, its urn:label.
: GUARD-ROW-SQL ( str ^ARENA:arena -- str )
   {: q:str arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   q s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"P\": \"bigint[]\", \"refs\": \"bigint[]\", \"names\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:pred\"}}, \"o\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"P\"}, \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:obj\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"guard\": \"valued\", \"only\": {\"col\": \"p\", \"set\": \"refs\"}, \"indexed\": true}, {\"col\": \"o_name\", \"shape\": \"str\", \"only\": {\"col\": \"p\", \"set\": \"names\"}, \"indexed\": true}]}}, {\"from\": \"t.n\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"str\", \"indexed\": true}}]}"
   s\" {\"P\": {\"urn:cites\": \"{7}\", \"urn:names\": \"{8}\"}, \"refs\": {\"urn:cites\": \"{7}\"}, \"names\": {\"urn:names\": \"{8}\"}}"
   arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE sql VEC:BYTES ;

: TEST-GUARD-BARE ( ^ARENA:arena -- ) {: arena:^ :}
   s" a guarded value whose WHERE tests its guard is its bare column" T-LABEL
   s" SELECT DISTINCT ?o WHERE { ?f <urn:pred> <urn:cites> ; <urn:obj> ?o }"
   arena GUARD-ROW-SQL {: bare:str :}
   bare s"  AND t1.valued AND " STR:CONTAINS? TTRUE
   bare s"  GROUP BY t1.o_ref" STR:CONTAINS? TTRUE
   bare s" CASE" STR:COUNT-SUB 0 T=
   s" a constant and a variable at one guarded entry test its guard once" T-LABEL
   s" SELECT * WHERE { ?f <urn:pred> <urn:cites> ; <urn:obj> <urn:a> ; <urn:obj> ?o }"
   arena GUARD-ROW-SQL {: both:str :}
   both s" t1.valued" STR:COUNT-SUB 1 T=
   both s" o_ref IS NOT NULL" STR:COUNT-SUB 0 T=
   s" an OPTIONAL's guarded value read from a kept row keeps its guard" T-LABEL
   s" SELECT * WHERE { ?f <urn:pred> <urn:cites> OPTIONAL { ?f <urn:obj> ?o } }"
   arena GUARD-ROW-SQL {: kept:str :}
   kept s" CASE WHEN t1.valued THEN t1.o_ref END" STR:CONTAINS? TTRUE
   kept s"  AND t1.valued" STR:COUNT-SUB 0 T=
   s" a FILTER on it compares its bare column under its guard" T-LABEL
   s" SELECT * WHERE { ?f <urn:pred> <urn:cites> OPTIONAL { ?f <urn:obj> ?o } FILTER(?o = <urn:a>) }"
   arena GUARD-ROW-SQL s" (t1.valued AND t1.o_ref = t.id(" STR:CONTAINS? TTRUE ;

: TEST-TRAIL-ROW ( ^ARENA:arena -- ) {: arena:^ :}
   s" an OPTIONAL's two-record object before a nested OPTIONAL is read from the kept row" T-LABEL
   s" SELECT * WHERE { ?f <urn:pred> ?p OPTIONAL { ?f <urn:obj> ?o OPTIONAL { ?o <urn:label> ?l } } }"
   arena GUARD-ROW-SQL {: trail:str :}
   trail s" t.f AS" STR:COUNT-SUB 1 T=
   trail s" t.n AS" STR:COUNT-SUB 1 T= ;

: TEST-COPIED ( ^ARENA:arena -- ) {: arena:^ :}
   s" a copy of a guarded value compares as the value" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:pred> <urn:cites> OPTIONAL { ?f <urn:obj> ?o } BIND(?o AS ?y) FILTER(?y = <urn:a>) }"
   arena GUARD-ROW-SQL {: guarded:str :}
   guarded s" (t1.valued AND t1.o_ref = t.id(" STR:CONTAINS? TTRUE
   guarded
   s" SELECT ?f WHERE { ?f <urn:pred> <urn:cites> OPTIONAL { ?f <urn:obj> ?o } BIND(?o AS ?y) FILTER(?o = <urn:a>) }"
   arena GUARD-ROW-SQL T$=
   s" a copy of a keyed value matches by its key" T-LABEL
   s" SELECT ?f WHERE { ?f <urn:pred> ?o BIND(?o AS ?y) FILTER(?y IN (<urn:cites>, <urn:names>)) }"
   arena GUARD-ROW-SQL {: keyed:str :}
   keyed s" t1.p = ANY(E'{7,8}'::bigint[])" STR:CONTAINS? TTRUE
   keyed
   s" SELECT ?f WHERE { ?f <urn:pred> ?o BIND(?o AS ?y) FILTER(?o IN (<urn:cites>, <urn:names>)) }"
   arena GUARD-ROW-SQL T$= ;

\ t.latest's urn:pred keyed on p; t.all's urn:obj, o_ref for urn:cites, o_name
\ for urn:names; s unique in t.latest, in t.all where uniq; of t.q where table.
: TABLE-PIN-SQL ( str bool bool ^ARENA:arena -- str )
   {: q:str table:bool uniq:bool arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: d:^ :}
   table if s\" \"table\": \"t.q\", " else s" " then {: t:str :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"P\": \"bigint[]\", \"refs\": \"bigint[]\", \"names\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"t.latest\", \"where\": \"ok\"}, "
   d VEC:APPEND  t d VEC:APPEND
   s\" \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:pred\"}}, \"o\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"P\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.all\", \"where\": \"ok\"}, "
   d VEC:APPEND  t d VEC:APPEND
   s\" \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\"" d VEC:APPEND
   uniq if s\" , \"unique\": true" d VEC:APPEND then
   s\" , \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:obj\"}}, \"o\": {\"cols\": [{\"col\": \"o_ref\", \"shape\": \"id\", \"only\": {\"col\": \"p\", \"set\": \"refs\"}, \"indexed\": true}, {\"col\": \"o_name\", \"shape\": \"str\", \"only\": {\"col\": \"p\", \"set\": \"names\"}, \"indexed\": true}]}}]}"
   d VEC:APPEND
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   q d VEC:BYTES
   s\" {\"P\": {\"urn:cites\": \"{7}\", \"urn:names\": \"{8}\"}, \"refs\": {\"urn:cites\": \"{7}\"}, \"names\": {\"urn:names\": \"{8}\"}}"
   arena SCOPED-READ sql HEAVY-COMPILE drop TTRUE sql VEC:BYTES ;

: TEST-TABLE-PIN ( ^ARENA:arena -- ) {: arena:^ :}
   s" SELECT ?o WHERE { ?f <urn:pred> <urn:cites> ; <urn:obj> ?o }"
   {: q:str :}
   s" a pin holds across sources of one table" T-LABEL
   q true true arena TABLE-PIN-SQL {: one:str :}
   one s" o_ref" STR:CONTAINS? TTRUE
   one s" o_name" STR:COUNT-SUB 0 T=
   s" a pin holds only within a source's own table" T-LABEL
   q false true arena TABLE-PIN-SQL {: own:str :}
   own s" o_ref" STR:CONTAINS? TTRUE
   own s" o_name" STR:CONTAINS? TTRUE
   s" a pin holds across sources only by an s unique in both" T-LABEL
   q true false arena TABLE-PIN-SQL {: loose:str :}
   loose s" o_ref" STR:CONTAINS? TTRUE
   loose s" o_name" STR:CONTAINS? TTRUE ;

\ t.f's unique s, keyed urn:pred on p, urn:n's title and urn:g's `cols`, its
\ text entry under a guard, both names longer than a text piece; t.n's urn:m.
: LONG-GUARD-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"], \"type\": \"text\"}}, \"keys\": {\"P\": \"bigint[]\", \"refs\": \"bigint[]\", \"names\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:pred\"}}, \"o\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"P\"}, \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:n\"}}, \"o\": {\"col\": \"title\", \"shape\": \"str\", \"indexed\": true}}, {\"from\": \"t.f\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"unique\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:g\"}}, \"o\": {\"cols\": [{\"col\": \"the_name_of_the_object_this_row_states\", \"shape\": \"str\", \"guard\": \"whether_the_object_of_this_row_is_a_name\", \"only\": {\"col\": \"p\", \"set\": \"names\"}, \"indexed\": true}, {\"col\": \"o_iri\", \"shape\": \"id\", \"only\": {\"col\": \"p\", \"set\": \"refs\"}, \"indexed\": true}]}}, {\"from\": \"t.n\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:m\"}}, \"o\": {\"col\": \"o\", \"shape\": \"str\", \"indexed\": true}}]}" ;

\ ?s whose urn:n ?t upper-cased, else its OPTIONAL urn:g ?g, upper-cased is
\ longer than 2, after k triples ?s <urn:m> ?xK.
: LONG-GUARD-QUERY ( n ^ARENA:arena -- str )
   {: k:n arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: q:^ :}
   s" SELECT ?s WHERE { ?s <urn:pred> <urn:names> ; <urn:n> ?t ." q VEC:APPEND
   k 0 ?do
      s"  ?s <urn:m> ?x" q VEC:APPEND i FMT:INT$ q VEC:APPEND s"  ." q VEC:APPEND
   loop
   s"  OPTIONAL { ?s <urn:g> ?g } FILTER(STRLEN(UCASE(COALESCE(UCASE(?t), ?g))) > 2) }"
   q VEC:APPEND q VEC:BYTES ;

\ A guarded value is a column wherever its text falls: at 140 sizes, across
\ two text chunks, STRLEN of UCASE of its COALESCE is sized as at size 0.
: TEST-GUARD-CHUNK ( ^ARENA:arena -- ) {: arena:^ :}
   s" a guarded value across a text chunk is sized as a short one" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   LONG-GUARD-STORE
   s\" {\"P\": {\"urn:names\": \"{8}\"}, \"refs\": {\"urn:cites\": \"{7}\"}, \"names\": {\"urn:names\": \"{8}\"}}"
   arena SCOPED-READ {: sc:^ :}
   0 arena LONG-GUARD-QUERY sc sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" octet_length" STR:COUNT-SUB {: short:n :}
   0 140 1 ?do
      i arena LONG-GUARD-QUERY sc sql HEAVY-COMPILE drop 0=
      sql VEC:BYTES s" octet_length" STR:COUNT-SUB short <> or if 1+ then
   loop 0 T= ;

\ urn:a of k.a, any predicate of k.q, urn:c of k.hc in graph urn:n:2.
: ARMED-GRAPH-STORE ( -- str )
   s\" {\"bytes\": 1000000, \"shapes\": {\"id\": {\"in\": \"k.id\", \"out\": \"k.id_term\", \"holds\": \"uri\"}}, \"sources\": [{\"from\": \"k.a\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:a\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"from\": \"k.q\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, {\"graph\": {\"type\": \"uri\", \"value\": \"urn:n:2\"}, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:c\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}, \"from\": \"k.hc\"}]}" ;

\ A GRAPH, or a union, joined by arms before a later driver is joined once.
: TEST-GRAPH-ARMED-EARLY ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a GRAPH folded by arms early is no driver" T-LABEL
   s" SELECT * WHERE { <urn:n:2> <urn:e> ?v5 . ?v3 <urn:a> ?v0 . ?v3 <urn:v> <urn:n:5> . ?v0 <urn:n:6> ?v4 . ?v5 <urn:c> ?v4 . GRAPH <urn:n:2> { ?v3 <urn:c> ?x . FILTER(BOUND(?v3)) } }"
   ARMED-GRAPH-STORE al PAIR-SQL s" CROSS JOIN k.hc AS t" STR:COUNT-SUB 1 T=
   s" a union folded by arms early is no driver" T-LABEL
   s" SELECT * { ?d <urn:m> ?a . { ?c <urn:n> ?a . } UNION { ?s <urn:g> <urn:x> . { <urn:x1> <urn:n> ?c . } UNION { ?s <urn:pred> <urn:x1> . } ?b ?s ?d . } }"
   LONG-GUARD-STORE
   s\" {\"P\": {\"urn:x1\": \"{9}\"}, \"refs\": {}, \"names\": {}}"
   al PAIR-KEYED-SQL s" .p = (E'{9}'::bigint[])[1]" STR:COUNT-SUB 1 T= ;

\ urn:p's object in t.f's rows where c, scope d: a `cols` of a, a part
\ holding urn:a and urn:b, under ga, and m under g keyed on mk in set M;
\ and t.h's o keyed on ok in M.
: GUARD-IN-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"ab\": {\"within\": \"id\", \"values\": [\"urn:a\", \"urn:b\"]}}, \"keys\": {\"M\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"t.f\", \"where\": \"c\", \"scope\": \"d\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"cols\": [{\"col\": \"a\", \"shape\": \"ab\", \"guard\": \"ga\", \"indexed\": true}, {\"col\": \"m\", \"shape\": \"id\", \"guard\": \"g\", \"key\": {\"col\": \"mk\", \"set\": \"M\"}, \"indexed\": true}]}}, {\"rows\": {\"from\": \"t.h\", \"where\": \"c\", \"scope\": \"d\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"key\": {\"col\": \"ok\", \"set\": \"M\"}, \"indexed\": true}}]}" ;

\ A keyed IN list narrows a lone keyed entry's rows under its guard.
: TEST-GUARD-IN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a keyed IN list narrows a lone keyed entry under its guard" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:p> ?o FILTER(?o IN (<urn:m>, <urn:n>)) }"
   GUARD-IN-STORE s\" {\"M\": {\"urn:m\": \"{7}\", \"urn:n\": \"{8}\"}}" arena SCOPED-READ
   sql HEAVY-COMPILE drop TTRUE
   sql VEC:BYTES s" u.g AND u.mk = ANY(E'{7,8}'::bigint[])" STR:CONTAINS? TTRUE ;

\ A FILTER's or a one-variable VALUES's IN list over a `cols` spread matches
\ each entry taking a member under its guard, by key or column; else `false`.
: TEST-SPREAD-IN ( ^ARENA:arena -- ) {: arena:^ :}
   s" a VALUES over a spread matches each entry taking a member" T-LABEL
   s" SELECT ?s WHERE { VALUES ?o { <urn:m> <urn:a> } ?s <urn:p> ?o }"
   false true arena GUARD-KEYED-SQL {: both:str :}
   both s" ((t1.object_ok AND t1.o_ref IN (t.id(" STR:CONTAINS? TTRUE
   both s" OR (t1.measure_ok AND t1.o_key = (E'{7}'::bigint[])[1]))"
   STR:CONTAINS? TTRUE
   s" an IN list narrows a spread to the entries taking a member" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o IN (<urn:a>, <urn:b>)) }"
   false true arena GUARD-KEYED-SQL {: one:str :}
   one s" t1.object_ok AND t1.o_ref IN (t.id(" STR:CONTAINS? TTRUE
   one s" measure_ok" STR:COUNT-SUB 0 T=
   s" an IN list over a spread has no arm for an entry taking no member"
   T-LABEL
   \ The IN reads an IF, no variable, so narrowing keeps the o_measure entry.
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(IF(isIRI(?o), ?o, <urn:z>) IN (<urn:a>, <urn:b>)) }"
   false true arena GUARD-KEYED-SQL {: arm:str :}
   arm s" ((t1.object_ok AND t1.o_ref IN (t.id($1),t.id($2))))" STR:CONTAINS? TTRUE
   s" an IN list over a spread no entry takes is false" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:p> ?o FILTER(?o IN (<urn:b>)) }"
   true true arena GUARD-KEYED-SQL s" WHERE false" STR:CONTAINS? TTRUE ;

\ t.node's kinds by rdf:type through key set kinds; t.facts keyed on p
\ through preds, stating `carries` rdf:type on s by s_kind, on o by o_kind.
: KIND-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\", \"preds\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"preds\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}]}" ;

\ KIND-STORE with a second type source t.node2 of rdf:type, keyed by kinds.
: KIND-TWO-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\", \"preds\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"from\": \"t.node2\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"preds\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}]}" ;

\ KIND-STORE's keys text, listing urn:p in preds.
: KIND-KEYS ( -- str )
   s\" {\"kinds\": {\"urn:k\": \"{10}\"}, \"preds\": {\"urn:p\": \"{5}\"}}" ;

\ KIND-KEYS with urn:o keyed too
: KIND-O-KEYS ( -- str )
   s\" {\"kinds\": {\"urn:k\": \"{10}\"}, \"preds\": {\"urn:p\": \"{5}\", \"urn:o\": \"{7}\"}}" ;

\ KIND-STORE whose t.facts states `carries` rdf:type by o_kind beside its o,
\ a `cols` of a node column o and a text column o_text.
: KIND-COLS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}, \"str\": {\"in\": \"t.txt\", \"out\": \"t.txt_term\", \"holds\": [\"http://www.w3.org/2001/XMLSchema#string\"]}}, \"keys\": {\"kinds\": \"bigint[]\", \"preds\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"preds\"}, \"indexed\": true}, \"o\": {\"cols\": [{\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}, {\"col\": \"o_text\", \"shape\": \"str\", \"indexed\": true}], \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}}}]}" ;

\ The statement reads t.facts f times and t.node t times, and matches s_kind
\ s times and o_kind o times to urn:k's keys and neither otherwise.
: KIND-COUNTS ( str n n n n -- ) {: sql:str f:n t:n s:n o:n :}
   sql s" t.facts AS" STR:COUNT-SUB f T=
   sql s" t.node AS" STR:COUNT-SUB t T=
   sql s" .s_kind = (E'{10}'::bigint[])[1]" STR:COUNT-SUB s T=
   sql s" .o_kind = (E'{10}'::bigint[])[1]" STR:COUNT-SUB o T=
   sql s" _kind" STR:COUNT-SUB s o + T= ;

\ KIND-COUNTS of the query's statement on KIND-STORE with the keys text.
: KIND-READS ( str str n n n n ^ALLOC:allocator -- )
   {: q:str keys:str f:n t:n s:n o:n al:^ :}
   q KIND-STORE keys al PAIR-KEYED-SQL f t s o KIND-COUNTS ;

\ KIND-COUNTS of the query's statement on KIND-TWO-STORE with KIND-KEYS,
\ which reads t.node2 u times.
: KIND-TWO-READS ( str n n n n n ^ALLOC:allocator -- )
   {: q:str f:n t:n u:n s:n o:n al:^ :}
   q KIND-TWO-STORE KIND-KEYS al PAIR-KEYED-SQL {: sql:str :}
   sql s" t.node2 AS" STR:COUNT-SUB u T=
   sql f t s o KIND-COUNTS ;

\ Appends the table's rdf:type source in the graph, keyed by kinds, to out.
: +GRAPH-KINDS ( str str ^VEC:vector<u8> -- ) {: table:str graph:str out:^ :}
   s\" {\"from\": \"" out VEC:APPEND  table out VEC:APPEND
   s\" \", \"graph\": " out VEC:APPEND  graph out VEC:APPEND
   s\" , \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, " out VEC:APPEND ;

\ Appends t.facts in the graph to out, its s and o stating `carries` of
\ rdf:type after the member given.
: +GRAPH-FACTS ( str str ^VEC:vector<u8> -- ) {: graph:str member:str out:^ :}
   s\" {\"from\": \"t.facts\", \"graph\": " out VEC:APPEND  graph out VEC:APPEND
   s\" , \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {" out VEC:APPEND
   member out VEC:APPEND
   s\" \"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"preds\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"carries\": {" out VEC:APPEND
   member out VEC:APPEND
   s\" \"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}" out VEC:APPEND ;

: G1 ( -- str ) s\" {\"type\": \"uri\", \"value\": \"urn:g1\"}" ;
: G2 ( -- str ) s\" {\"type\": \"uri\", \"value\": \"urn:g2\"}" ;

\ Types in t.node of the default graph, t.node1 of urn:g1 and t.node2 of
\ urn:g2, and t.facts in urn:g1 and urn:g2, each with its `carries` member.
: GRAPHS-STORE ( str str ^ALLOC:allocator -- str ) {: one:str two:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\", \"preds\": \"bigint[]\"}, \"sources\": [" out VEC:APPEND
   s" t.node" s" null" out +GRAPH-KINDS
   s" t.node1" G1 out +GRAPH-KINDS  s" t.node2" G2 out +GRAPH-KINDS
   G1 one out +GRAPH-FACTS  s" , " out VEC:APPEND  G2 two out +GRAPH-FACTS
   s" ]}" out VEC:APPEND  out VEC:BYTES ;

\ KIND-COUNTS f t s o of the query's statement on GRAPHS-STORE of one and
\ two, which reads t.node1 and t.node2 a and b times.
: GRAPHS-READS ( str str str n n n n n n ^ALLOC:allocator -- )
   {: q:str one:str two:str f:n t:n a:n b:n s:n o:n al:^ :}
   q one two al GRAPHS-STORE KIND-KEYS al PAIR-KEYED-SQL {: sql:str :}
   sql s" t.node1 AS" STR:COUNT-SUB a T=
   sql s" t.node2 AS" STR:COUNT-SUB b T=
   sql f t s o KIND-COUNTS ;

: TEST-GRAPH-CARRIES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" \"graph\": null, " {: default:str :}
   s" types of the graph a named graph's row carries are its key matches"
   T-LABEL
   s" SELECT * WHERE { GRAPH <urn:g1> { ?s <urn:p> ?o } ?s a <urn:k> . ?o a <urn:k> }"
   default default 1 0 0 0 1 1 al GRAPHS-READS
   s" a type of the row's graph reads its source where the row carries another"
   T-LABEL
   s" SELECT * WHERE { GRAPH <urn:g1> { ?s <urn:p> ?o . ?s a <urn:k> } }"
   default default 1 0 1 0 0 0 al GRAPHS-READS
   s" SELECT * WHERE { GRAPH ?g { ?s <urn:p> ?o . ?s a <urn:k> } }"
   default default 2 0 1 1 0 0 al GRAPHS-READS
   s" a type of another graph reads its source where the row carries its own"
   T-LABEL
   s" SELECT * WHERE { GRAPH <urn:g1> { ?s <urn:p> ?o } ?s a <urn:k> }"
   s" " s" " 1 1 0 0 0 0 al GRAPHS-READS
   s" each graph of GRAPH ?g matches the type its row carries or reads it"
   T-LABEL
   s" SELECT * WHERE { GRAPH ?g { ?s <urn:p> ?o . ?s a <urn:k> } }"
   s" " s\" \"graph\": {\"type\": \"uri\", \"value\": \"urn:g1\"}, "
   2 0 0 1 1 0 al GRAPHS-READS
   s" SELECT * WHERE { GRAPH ?g { ?s <urn:p> ?o . GRAPH <urn:g1> { ?s a <urn:k> } } }"
   s" " s" " 2 0 1 0 1 0 al GRAPHS-READS
   s" SELECT * WHERE { GRAPH ?g { ?s a <urn:k> . GRAPH <urn:g1> { ?s <urn:p> ?o } } }"
   s" " s" " 2 0 0 1 1 0 al GRAPHS-READS ;

: TEST-TYPE-CARRIES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a subject's type a fact row carries is its key match" T-LABEL
   s" SELECT ?s ?o WHERE { ?s a <urn:k> . ?s <urn:p> ?o }" KIND-KEYS 1 0 1 0
   al KIND-READS
   s" an object's type a fact row carries is its key match" T-LABEL
   s" SELECT ?s ?o WHERE { ?o a <urn:k> . ?s <urn:p> ?o }" KIND-KEYS 1 0 0 1
   al KIND-READS
   s" a variable type reads the type source" T-LABEL
   s" SELECT ?s ?o ?k WHERE { ?s a ?k . ?s <urn:p> ?o }" KIND-KEYS 1 1 0 0
   al KIND-READS
   s" a carried type covers every type source of its predicate" T-LABEL
   s" SELECT ?s ?o WHERE { ?s a <urn:k> . ?s <urn:p> ?o }" 1 0 0 1 0
   al KIND-TWO-READS
   s" a variable type reads every type source" T-LABEL
   s" SELECT ?s ?o ?k WHERE { ?s a ?k . ?s <urn:p> ?o }" 1 1 1 0 0
   al KIND-TWO-READS
   s" a type another source may hold reads the type source" T-LABEL
   s" SELECT ?s ?o WHERE { ?s a <urn:k> . ?s <urn:p> ?o }"
   s\" {\"kinds\": {\"urn:k\": \"{10}\"}, \"preds\": {\"urn:p\": \"{5}\", \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\": \"{6}\"}}"
   2 1 0 0 al KIND-READS
   s" an object's type a `cols` slot carries is its key match" T-LABEL
   s" SELECT ?x ?o WHERE { ?x <urn:p> ?o . ?o a <urn:k> }"
   KIND-COLS-STORE KIND-KEYS al PAIR-KEYED-SQL 1 0 0 1 KIND-COUNTS
   s" a variable type of a `cols` slot reads the type source" T-LABEL
   s" SELECT ?x ?o ?k WHERE { ?x <urn:p> ?o . ?o a ?k }"
   KIND-COLS-STORE KIND-KEYS al PAIR-KEYED-SQL 1 1 0 0 KIND-COUNTS
   s" a type carried past an OPTIONAL reads the type source" T-LABEL
   s" SELECT * WHERE { ?x a <urn:k> . OPTIONAL { ?x <urn:o> ?z } ?x <urn:p> ?y }"
   KIND-O-KEYS 2 1 0 0 al KIND-READS
   s" a type carried past a MINUS reads the type source" T-LABEL
   s" SELECT * WHERE { ?x a <urn:k> . MINUS { ?x <urn:o> ?z } ?x <urn:p> ?y }"
   KIND-O-KEYS 2 1 0 0 al KIND-READS
   s" a type carried after an earlier carried type is its key match" T-LABEL
   s" SELECT * WHERE { ?a a <urn:k> . ?x <urn:p> ?z . ?a <urn:p> ?z . ?x a <urn:k> }"
   KIND-KEYS 2 0 2 0 al KIND-READS ;

\ Appends an rdf:type source on `rows` rows, keyed by kinds, to out.
: +TYPE-SOURCE ( str ^VEC:vector<u8> -- ) {: rows:str out:^ :}
   s\" {\"rows\": " out VEC:APPEND  rows out VEC:APPEND
   s\" , \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, " out VEC:APPEND ;

\ Type sources on `rows` rows and on more unless empty, urn:label on `rows`
\ node, and t.facts, whose s carries the type; urn:object, which carries it by
\ o_kind, and urn:predicate read a fact's o and p by its id.
: IMPLIES-STORE ( str str str ^ALLOC:allocator -- str )
   {: rows:str more:str node:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\", \"preds\": \"bigint[]\"}, \"sources\": ["
   out VEC:APPEND  rows out +TYPE-SOURCE
   more STR:LEN 0<> if more out +TYPE-SOURCE then
   s\" {\"rows\": " out VEC:APPEND  node out VEC:APPEND
   s\" , \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"preds\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"indexed\": true}}, "
   out VEC:APPEND
   s\" {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:object\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}, {\"from\": \"t.facts\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:predicate\"}}, \"o\": {\"col\": \"p\", \"shape\": \"id\", \"indexed\": true}}]}"
   out VEC:APPEND out VEC:BYTES ;

\ The query's statement on IMPLIES-STORE of rows and more, urn:label on t.n's
\ node_ok and scope.
: IMPLIES-SQL ( str str str ^ALLOC:allocator -- str )
   {: q:str rows:str more:str al:^ :}
   q rows more
   s\" {\"from\": \"t.n\", \"where\": \"node_ok\", \"scope\": \"scope\"}"
   al IMPLIES-STORE KIND-KEYS al PAIR-KEYED-SQL ;

\ A type source on t.n whose `implies` lists node_ok and scope.
: COVERING-ROWS ( -- str )
   s\" {\"from\": \"t.n\", \"where\": \"type_ok\", \"implies\": [\"node_ok\", \"scope\"]}" ;

\ The query's statement on IMPLIES-STORE of COVERING-ROWS alone.
: COVERED-SQL ( str ^ALLOC:allocator -- str ) {: q:str al:^ :}
   q COVERING-ROWS s" " al IMPLIES-SQL ;

\ A label read of a subject whose type the statement reads.
: LABEL-QUERY ( -- str )
   s" SELECT ?s ?l WHERE { ?s a <urn:k> . ?s <urn:label> ?l }" ;

\ The statement tests node_ok and scope together n times, neither elsewhere,
\ and type_ok t times.
: ROW-TESTED ( str n n -- ) {: sql:str n:n t:n :}
   sql s" FROM t.n AS u WHERE u.node_ok AND u.scope" STR:COUNT-SUB n T=
   sql s" node_ok" STR:COUNT-SUB n T=  sql s" scope" STR:COUNT-SUB n T=
   sql s" u.type_ok" STR:COUNT-SUB t T= ;

: TEST-TYPE-IMPLIES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a label read beside a carried type tests c and d" T-LABEL
   s" SELECT ?s ?o ?l WHERE { ?s a <urn:k> . ?s <urn:p> ?o . ?s <urn:label> ?l }"
   al COVERED-SQL {: a:str :}
   a 1 0 ROW-TESTED
   a s" .s_kind = (E'{10}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   s" a label read beside a type that implies c and d reads F untested" T-LABEL
   LABEL-QUERY al COVERED-SQL {: b:str :}
   b 0 1 ROW-TESTED  b s" t.n AS " STR:COUNT-SUB 2 T=
   s" a label read before its type reads F untested" T-LABEL
   s" SELECT ?s ?l WHERE { ?s <urn:label> ?l . ?s a ?k }" al COVERED-SQL
   0 1 ROW-TESTED
   s" a label read beside a type of two sources that imply c and d is untested"
   T-LABEL
   LABEL-QUERY COVERING-ROWS
   s\" {\"from\": \"t.n\", \"where\": \"type2_ok\", \"implies\": [\"scope\", \"node_ok\"]}"
   al IMPLIES-SQL {: c:str :}
   c 0 1 ROW-TESTED  c s" u.type2_ok" STR:COUNT-SUB 1 T= ;

\ The statement tests node_ok and scope n times and type_ok t times, as
\ ROW-TESTED, and matches o_kind to urn:k's keys o times.
: OBJECT-TYPED ( str n n n -- ) {: sql:str n:n t:n o:n :}
   sql n t ROW-TESTED
   sql s" .o_kind = (E'{10}'::bigint[])[1]" STR:COUNT-SUB o T=
   sql s" o_kind" STR:COUNT-SUB o T= ;

: TEST-TYPE-STAYS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" SELECT * WHERE { ?o a <urn:k> ; <urn:label> ?l . ?f <urn:object> ?o }"
   {: q:str :}
   s" a type beside its label stays from a row no constant matches" T-LABEL
   q al COVERED-SQL 0 1 0 OBJECT-TYPED
   s" a type beside its label moves to a row a constant matches" T-LABEL
   s" SELECT * WHERE { ?o a <urn:k> ; <urn:label> ?l . ?f <urn:object> ?o ; <urn:predicate> <urn:p> }"
   al COVERED-SQL 1 0 1 OBJECT-TYPED
   s" a type whose subject's own row nothing else reads moves" T-LABEL
   s" SELECT * WHERE { ?o a <urn:k> . ?f <urn:object> ?o }"
   al COVERED-SQL 0 0 1 OBJECT-TYPED
   s" a type that does not prove its label's row moves" T-LABEL
   q s\" {\"from\": \"t.n\", \"where\": \"type_ok\", \"implies\": [\"node_ok\"]}"
   s" " al IMPLIES-SQL 1 0 1 OBJECT-TYPED ;

\ t.n under m1, which implies m2, with rdf:type and urn:name, and under m2,
\ which implies m1, with the keyed urn:status and urn:label.
: MUTUAL-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\"}, \"sources\": [{\"rows\": {\"from\": \"t.n\", \"where\": \"m1\", \"implies\": [\"m2\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.n\", \"where\": \"m1\", \"implies\": [\"m2\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:name\"}}, \"o\": {\"col\": \"name\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.n\", \"where\": \"m2\", \"implies\": [\"m1\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:status\"}}, \"o\": {\"col\": \"status\", \"shape\": \"id\", \"key\": {\"col\": \"status\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.n\", \"where\": \"m2\", \"implies\": [\"m1\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:label\"}}, \"o\": {\"col\": \"label\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

: TEST-TYPE-UNPROVEN ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a type of two sources, one not implying c and d, leaves them tested"
   T-LABEL
   LABEL-QUERY COVERING-ROWS s\" {\"from\": \"t.n\", \"where\": \"type2_ok\"}"
   al IMPLIES-SQL 1 1 ROW-TESTED
   s" a type of another F leaves c and d tested" T-LABEL
   LABEL-QUERY
   s\" {\"from\": \"t.m\", \"where\": \"type_ok\", \"implies\": [\"node_ok\", \"scope\"]}"
   s" " al IMPLIES-SQL 1 1 ROW-TESTED
   s" a type that implies c but not d leaves them tested" T-LABEL
   LABEL-QUERY
   s\" {\"from\": \"t.n\", \"where\": \"type_ok\", \"implies\": [\"node_ok\"]}"
   s" " al IMPLIES-SQL 1 1 ROW-TESTED
   s" a type outside an OPTIONAL leaves its label read tested" T-LABEL
   s" SELECT * WHERE { ?s a <urn:k> OPTIONAL { ?s <urn:label> ?l } }"
   al COVERED-SQL 1 1 ROW-TESTED
   s" a type outside a sliced subquery leaves its label read tested" T-LABEL
   s" SELECT * WHERE { ?s a <urn:k> { SELECT ?s ?l WHERE { ?s <urn:label> ?l } LIMIT 1 } }"
   al COVERED-SQL 1 1 ROW-TESTED
   s" a type source's scope that a label read proves is tested there" T-LABEL
   s" SELECT ?s ?l ?k WHERE { ?s <urn:label> ?l . ?s a ?k }"
   s\" {\"from\": \"t.n\", \"where\": \"type_ok\", \"scope\": \"scope\", \"implies\": [\"node_ok\"]}"
   s" " al IMPLIES-SQL 1 1 ROW-TESTED
   s" a row a label and its type both read is tested" T-LABEL
   s" SELECT ?s ?l ?k WHERE { ?s <urn:label> ?l . ?s a ?k }"
   s\" {\"from\": \"t.n\", \"where\": \"type_ok\"}" s" "
   s\" {\"from\": \"t.n\", \"where\": \"type_ok\"}"
   al IMPLIES-STORE KIND-KEYS al PAIR-KEYED-SQL {: sql:str :}
   sql 0 1 ROW-TESTED  sql s" t.n AS " STR:COUNT-SUB 1 T=
   s" of two types that prove each other's label reads, both stay tested"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:label> ?l . ?s <urn:name> ?m . ?s a ?k . ?s <urn:status> ?x }"
   MUTUAL-STORE s" {}" al PAIR-KEYED-SQL {: both:str :}
   both s" u.m1" STR:COUNT-SUB 1 T=  both s" u.m2" STR:COUNT-SUB 1 T= ;

\ t.node's kinds by rdf:type through kinds, and `rows` with `scope` d: t.d of
\ urn:p, its s carrying rdf:type by s_kind; on t.f, whose `follows` lists s
\ for urn:subject, urn:subject's o carrying it by s_kind and urn:object's by
\ o_kind; t.e of urn:q, with `scope` d, its s carrying none.
: CARRY-SCOPE-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.d\", \"where\": \"ok\", \"scope\": \"d\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:p\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}, {\"rows\": {\"from\": \"t.f\", \"where\": \"ok\", \"scope\": \"d\", \"follows\": [\"s\"]}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:subject\"}}, \"o\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.f\", \"where\": \"ok\", \"scope\": \"d\"}, \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:object\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}, {\"rows\": {\"from\": \"t.e\", \"where\": \"ok\", \"scope\": \"d\"}, \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"urn:q\"}}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"notnull\": true, \"indexed\": true}}]}" ;

\ The query's statement on CARRY-SCOPE-STORE, urn:k's kinds {10}.
: CARRY-SCOPE-SQL ( str ^ALLOC:allocator -- str )
   {: q:str al:^ :}
   q CARRY-SCOPE-STORE s\" {\"kinds\": {\"urn:k\": \"{10}\"}}" al PAIR-KEYED-SQL ;

: TEST-TYPE-SCOPE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a type carried at the subject column reads F where c is true" T-LABEL
   s" SELECT ?s ?o WHERE { ?s a <urn:k> . ?s <urn:p> ?o }" al CARRY-SCOPE-SQL
   {: a:str :}
   a s" FROM t.d AS u WHERE u.ok) AS t1 " STR:COUNT-SUB 1 T=
   a s" u.d" STR:COUNT-SUB 0 T=
   a s" .c3 = (E'{10}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   s" a type carried at a follows column reads F where c is true" T-LABEL
   s" SELECT ?f WHERE { ?s a <urn:k> . ?f <urn:subject> ?s }" al CARRY-SCOPE-SQL
   {: b:str :}
   b s" (SELECT u.id AS c1, u.s AS c2, u.s_kind AS c3 FROM t.f AS u WHERE u.ok) AS t1 "
   STR:COUNT-SUB 1 T=
   b s" u.d" STR:COUNT-SUB 0 T=
   s" a type carried at a column follows does not list tests d" T-LABEL
   s" SELECT ?f WHERE { ?o a <urn:k> . ?f <urn:object> ?o }" al CARRY-SCOPE-SQL
   {: c:str :}
   c s" (SELECT u.id AS c1, u.o AS c2, u.o_kind AS c3 FROM t.f AS u WHERE u.ok AND u.d) AS t1 "
   STR:COUNT-SUB 1 T=
   c s" .c3 = (E'{10}'::bigint[])[1]" STR:COUNT-SUB 1 T=
   s" a subject read before a later read carrying its type reads F where c is true"
   T-LABEL
   s" SELECT ?o ?x WHERE { ?s a <urn:k> . ?s <urn:object> ?x . ?s <urn:p> ?o }"
   al CARRY-SCOPE-SQL {: d:str :}
   d s" (SELECT u.id AS c1, u.o AS c2 FROM t.f AS u WHERE u.ok) AS t1 "
   STR:COUNT-SUB 1 T=
   d s" u.d" STR:COUNT-SUB 0 T=
   s" a subject a follows column holds typed reads F where c is true" T-LABEL
   s" SELECT ?o WHERE { ?f <urn:subject> ?s . ?s a <urn:k> . ?s <urn:p> ?o }"
   al CARRY-SCOPE-SQL {: e:str :}
   e s" (SELECT u.s AS c1, u.o AS c2 FROM t.d AS u WHERE u.ok) AS t2 "
   STR:COUNT-SUB 1 T=
   e s" u.d" STR:COUNT-SUB 0 T=
   s" a subject typed only under an OPTIONAL tests d" T-LABEL
   s" SELECT * WHERE { ?s <urn:p> ?o OPTIONAL { ?f <urn:subject> ?s . ?s a <urn:k> } }"
   al CARRY-SCOPE-SQL {: h:str :}
   h s" FROM t.d AS u WHERE u.ok AND u.d)" STR:COUNT-SUB 1 T=
   s" a subject typed elsewhere tests d where its slot carries no type" T-LABEL
   s" SELECT ?o WHERE { ?f <urn:subject> ?s . ?s a <urn:k> . ?s <urn:q> ?o }"
   al CARRY-SCOPE-SQL {: f:str :}
   f s" FROM t.e AS u WHERE u.ok AND u.d) AS t2 " STR:COUNT-SUB 1 T= ;

\ Compiles the query on the store into sql, each parameter's text and `|`
\ onto sent.
: SENT-COMPILE ( str str ^VEC:vector<u8> ^VEC:vector<u8> ^ARENA:arena -- )
   {: query:str store:str sql:^ sent:^ arena:^ :}
   store arena READ-STORE {: st:^ :}
   sql PARAMETERS {: ps:^ :}
   query arena PARSE-IN st KIND-KEYS sql ps COMPILE-IN sql EMIT-TEST-HIDDEN-CTES
   ps VEC:COUNT 0 ?do
      ps i VEC:AT @ PG-PARAMETER:UNMAKE {: value:option<str> :} drop
      value MATCH option
         none OF false TTRUE ENDOF
         some OF sent VEC:APPEND s" |" sent VEC:APPEND ENDOF
      ;MATCH
   loop ;

\ A clause settled false over a constant's condition sends no parameter
\ of the constant: the statement reads $1 and $2, its only two.
: TEST-READ-PARAMETERS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al VEC:NEW-BYTES {: sql:^ :}  al VEC:NEW-BYTES {: sent:^ :}
   s" a clause settled false sends only the parameters it reads" T-LABEL
   s" SELECT ?k WHERE { <urn:x> a ?k FILTER(isLiteral(?k)) }" KIND-STORE
   sql sent [: SENT-COMPILE ;] ARENA:WITH
   sent VEC:BYTES s\" {\"head\":{\"vars\":[\"k\"]},\"results\":{\"bindings\":[|k|"
   T$=
   sql VEC:BYTES {: got:str :}
   got s" SELECT $1||" STR:STARTS-WITH? TTRUE
   got s" jsonb_build_object($2," STR:CONTAINS? TTRUE
   got s" $3" STR:COUNT-SUB 0 T= ;

\ An OPTIONAL group no source matches makes two reaches, t2 and one reading
\ <urn:gone>; only $1 to $3 are sent.
: TEST-READ-CTES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a dropped group's CTEs are not written nor their parameters sent"
   T-LABEL
   s" SELECT * WHERE { ?s <urn:t> <urn:k> OPTIONAL { ?s <urn:a> <urn:gone> OPTIONAL { ?s <urn:b> ?b OPTIONAL { ?s <urn:d> ?d } } ?s <urn:none> ?n } }"
   LATE-STORE al PAIR-SQL {: got:str :}
   got s" SELECT $2||" STR:STARTS-WITH? TTRUE
   got s" k.name($1)" STR:CONTAINS? TTRUE  got s" $4" STR:COUNT-SUB 0 T=
   got s" MATERIALIZED" STR:COUNT-SUB 0 T= ;

\ KIND-STORE whose t.facts is a FROM item holding `$1`, `$2` and `$3` where
\ PostgreSQL's lexer reads no reference.
: FORMS-STORE ( -- str )
   s\" {\"bytes\": 1048576, \"shapes\": {\"id\": {\"in\": \"t.id\", \"out\": \"t.term\", \"holds\": \"uri\"}}, \"keys\": {\"kinds\": \"bigint[]\", \"preds\": \"bigint[]\"}, \"sources\": [{\"from\": \"t.node\", \"graph\": null, \"s\": {\"col\": \"id\", \"shape\": \"id\", \"unique\": true, \"notnull\": true, \"indexed\": true}, \"p\": {\"term\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}}, \"o\": {\"col\": \"kind\", \"shape\": \"id\", \"key\": {\"col\": \"kind\", \"set\": \"kinds\"}, \"indexed\": true}}, {\"from\": \"(SELECT *, $$a$$x$1, $q$ $1 $q$y$2, E'a'\\n'\\\\'$3' AS e, X'$1', U&'$2', 0 AS \\\"$3\\\" /* /* $1 */ $2 */ FROM t.facts -- $3\\r)\", \"graph\": null, \"s\": {\"col\": \"s\", \"shape\": \"id\", \"notnull\": true, \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"s_kind\", \"set\": \"kinds\"}}, \"indexed\": true}, \"p\": {\"col\": \"p\", \"shape\": \"id\", \"key\": {\"col\": \"p\", \"set\": \"preds\"}, \"indexed\": true}, \"o\": {\"col\": \"o\", \"shape\": \"id\", \"carries\": {\"p\": {\"type\": \"uri\", \"value\": \"http://www.w3.org/1999/02/22-rdf-syntax-ns#type\"}, \"key\": {\"col\": \"o_kind\", \"set\": \"kinds\"}}, \"indexed\": true}}]}" ;

\ FORMS-STORE's t.facts FROM item.
: FORMS-SQL ( -- str )
   s\" (SELECT *, $$a$$x$1, $q$ $1 $q$y$2, E'a'\n'\\'$3' AS e, X'$1', U&'$2', 0 AS \"$3\" /* /* $1 */ $2 */ FROM t.facts -- $3\r)" ;

\ Appends the text to out with its first from replaced by to.
: +SWAPPED ( str str str ^VEC:vector<u8> -- )
   {: text:str from:str to:str out:^ :}
   text from STR:FIND-SUB MATCH option
      none OF 0 ENDOF
      some OF IDX>N ENDOF
   ;MATCH {: at:n :}
   text 0 at STR:SLICE out VEC:APPEND  to out VEC:APPEND
   text at from STR:LEN + text STR:LEN at - from STR:LEN - STR:SLICE
   out VEC:APPEND ;

\ FORMS-STORE's statement and parameters are KIND-STORE's with t.facts
\ `(SELECT * FROM t.facts)`, FORMS-SQL in its place; none is urn:x's.
: TEST-REFERENCES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" host SQL's quoted, commented and identifier `$k` reach the statement"
   T-LABEL
   s" SELECT * WHERE { { <urn:x> a ?k FILTER(isLiteral(?k)) } UNION { ?s <urn:p> ?o } }"
   {: q:str :}
   al VEC:NEW-BYTES {: sql:^ :}  al VEC:NEW-BYTES {: sent:^ :}
   al VEC:NEW-BYTES {: plain:^ :}  al VEC:NEW-BYTES {: own:^ :}
   q FORMS-STORE sql sent [: SENT-COMPILE ;] ARENA:WITH
   al VEC:NEW-BYTES {: kinds:^ :}
   KIND-STORE s\" \"from\": \"t.facts\""
   s\" \"from\": \"(SELECT * FROM t.facts)\"" kinds PAIR-REPLACE
   q kinds VEC:BYTES plain own [: SENT-COMPILE ;] ARENA:WITH
   own VEC:BYTES
   s\" {\"head\":{\"vars\":[\"k\",\"s\",\"o\"]},\"results\":{\"bindings\":[|k|s|o|"
   T$=
   sent VEC:BYTES own VEC:BYTES T$=
   al VEC:NEW-BYTES {: want:^ :}
   plain VEC:BYTES s" (SELECT * FROM t.facts)" FORMS-SQL want +SWAPPED
   sql VEC:BYTES want VEC:BYTES T$= ;

\ IN-STORE with its set `predicates` parameterized.
: PARAMETERIZED-STORE ( ^ALLOC:allocator -- str ) {: al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   IN-STORE s\" \"keys\": {" s\" \"parameterized\": [\"predicates\"], \"keys\": {" out
   PAIR-REPLACE out VEC:BYTES ;

: PARAMETERIZED-COMPILE
   ( str str str ^VEC:vector<u8> ^VEC:vector<PG:parameter> ^ARENA:arena -- )
   {: query:str store:str keys:str sql:^ params:^ arena:^ :}
   store arena READ-STORE {: st:^ :}
   query arena PARSE-IN st keys sql params COMPILE-IN ;

\ The statement the query compiles to on PARAMETERIZED-STORE and the keys
\ text, and its untyped parameters' texts, each as `|text|`.
: PARAMETERIZED-SQL ( str str ^ALLOC:allocator -- str str )
   {: query:str keys:str al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}  sql PARAMETERS {: params:^ :}
   query al PARAMETERIZED-STORE keys sql params [: PARAMETERIZED-COMPILE ;] ARENA:WITH
   al 0 [type] u8 VEC:NEW {: out:^ :}
   params VEC:COUNT 0 ?do
      params i VEC:AT @ PG-PARAMETER:UNMAKE {: oid:u32 value:option<str> :}
      value MATCH option
         none OF ENDOF
         some OF {: t:str :}
            oid UNKNOWN-OID = if
               s" |" out VEC:APPEND  t out VEC:APPEND  s" |" out VEC:APPEND
            then
         ENDOF
      ;MATCH
   loop
   sql VEC:BYTES out VEC:BYTES ;

\ A parameterized set's keyed slot or VALUES key cell takes its keys as an
\ untyped parameter per array text, so keys texts with as many keys give one
\ statement.
: TEST-PARAMETERIZED-KEYS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s\" {\"predicates\": {\"urn:a\": \"{4}\", \"urn:b\": \"{5,6}\"}, \"words\": {\"x\": \"{7}\"}}"
   {: other:str :}
   s" a parameterized set's keyed IN list is a parameter, one text for both keys texts" T-LABEL
   s" SELECT ?f WHERE { VALUES ?p { <urn:a> <urn:b> } ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> ?p }"
   {: q:str :}
   q IN-KEYS al PARAMETERIZED-SQL {: a:str an:str :}
   q other al PARAMETERIZED-SQL {: b:str bn:str :}
   a b T$=  a s" E'{" STR:COUNT-SUB 0 T=
   a s" t1.c1 = ANY($1::bigint[])" STR:COUNT-SUB 1 T=  a s" ANY(" STR:COUNT-SUB 1 T=
   an s" |{1,2,3}|" T$=  bn s" |{4,5,6}|" T$=
   s" a parameterized set's one key matched is a parameter's first element" T-LABEL
   s" SELECT ?f WHERE { ?f <http://www.w3.org/1999/02/22-rdf-syntax-ns#predicate> <urn:a> }"
   {: one:str :}
   one IN-KEYS al PARAMETERIZED-SQL {: c:str cn:str :}
   one other al PARAMETERIZED-SQL {: d:str dn:str :}
   c d T$=  c s" ::bigint[])[1]" STR:COUNT-SUB 1 T=  c s" E'{" STR:COUNT-SUB 0 T=
   cn s" |{1}|" T$=  dn s" |{4}|" T$=
   s" a set the store does not parameterize keeps its literal" T-LABEL
   s\" SELECT ?f WHERE { ?f <urn:word> \"x\" }" IN-KEYS al PARAMETERIZED-SQL
   {: e:str en:str :}
   e s" = (E'{7}'::bigint[])[1]" STR:COUNT-SUB 1 T=  en s" " T$=
   s" a parameterized set's VALUES key cells are parameters, one text for both keys texts" T-LABEL
   s" SELECT ?s ?p ?x WHERE { VALUES (?p ?x) { (<urn:a> 1) (<urn:b> 2) } ?s ?p ?o }"
   {: rows:str :}
   rows IN-KEYS al PARAMETERIZED-SQL {: f:str fn:str :}
   rows other al PARAMETERIZED-SQL {: g:str gn:str :}
   f g T$=  f s" E'{" STR:COUNT-SUB 0 T=
   f s" ::bigint[]),(" STR:COUNT-SUB 1 T=  f s" ::bigint[])) AS d(" STR:COUNT-SUB 1 T=
   fn s" |{1}||{2,3}|" T$=  gn s" |{4}||{5,6}|" T$= ;

\ The text's byte i where it holds no PARAMETER-BYTE: $FE, $7F, $80 and $00 in
\ turn.
: FILLER ( n -- n ) 3 and 8 * $00807FFE swap rshift $FF and ;

\ v as a text of len bytes with PARAMETER-BYTE at offset o alone, none where o
\ is len.
: FILLED ( ^VEC:vector<u8> n n -- str )
   {: v:^ len:n o:n :}
   v len VEC:RESIZE-N
   len 0 ?do
      i o = if PARAMETER-BYTE else i FILLER then >U8  v i VEC:AT c!
   loop v VEC:BYTES ;

: CHECK-FILLED ( ^VEC:vector<u8> n n -- )
   {: v:^ len:n o:n :}
   v len o FILLED {: t:str :}
   len 1+ 0 ?do t i NEXT-PARAMETER  i o > if len else o then T= loop
   t DOLLARS
   len 0 ?do
      t STR:DATA i + c@  i o = if [char] $ else i FILLER then T=
   loop ;

: TEST-PARAMETER-BYTES ( ^ARENA:arena -- ) {: arena:^ :}
   s" NEXT-PARAMETER and DOLLARS find and rewrite each PARAMETER-BYTE" T-LABEL
   arena ARENA:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   18 0 ?do i {: len:n :} len 1+ 0 ?do v len i CHECK-FILLED loop loop ;

: TEST-EMIT ( -- )
   [: TEST-HEAVY ;] ARENA:WITH [: TEST-MAPPED ;] ARENA:WITH
   [: TEST-MOST ;] ARENA:WITH [: TEST-WIDTH ;] ARENA:WITH
   [: TEST-ARM-WIDTH ;] ARENA:WITH [: TEST-KEY-WIDTH ;] ARENA:WITH
   [: TEST-LIST-PAIR ;] ARENA:WITH
   [: TEST-PAIR ;] ARENA:WITH [: TEST-ROW-PAIR ;] ARENA:WITH
   [: TEST-OUTER-PAIR ;] ARENA:WITH
   [: TEST-PAIR-GUARD ;] ARENA:WITH
   [: TEST-KEYED-FILTER ;] ARENA:WITH
   [: TEST-IN-NARROWS ;] ARENA:WITH [: TEST-EVERY-FIX ;] ARENA:WITH
   [: TEST-READ-ONCE ;] ARENA:WITH [: TEST-ONE-GRAPH ;] ARENA:WITH
   [: TEST-IN-SCOPE ;] ARENA:WITH [: TEST-IN-REBUILD ;] ARENA:WITH
   [: TEST-PARAMETERIZED-KEYS ;] ARENA:WITH
   [: TEST-OPTIONAL-FRAME ;] ARENA:WITH
   [: TEST-NESTED-OPTIONAL-LOOKUP ;] ARENA:WITH
   [: TEST-GATING-SIDE-LOOKUP ;] ARENA:WITH
   [: TEST-SIDE-OPTIONAL-LOOKUP ;] ARENA:WITH
   [: TEST-IN-SETTLED ;] ARENA:WITH [: TEST-SETTLED-NEST ;] ARENA:WITH
   [: TEST-IN-ONCE ;] ARENA:WITH [: TEST-VALUES-KEYS ;] ARENA:WITH
   [: TEST-VALUES-BRANCHES ;] ARENA:WITH [: TEST-VALUES-ONE ;] ARENA:WITH
   [: TEST-SHAPE-LISTS ;] ARENA:WITH
   [: TEST-UNION-WALK ;] ARENA:WITH [: TEST-STAR-WALK ;] ARENA:WITH
   [: TEST-GIVEN-STAR ;] ARENA:WITH
   [: TEST-BRANCH-WALK ;] ARENA:WITH [: TEST-WALK-SEEDS ;] ARENA:WITH
   [: TEST-ARM-WALK ;] ARENA:WITH [: TEST-GENERIC-WALK ;] ARENA:WITH
   [: TEST-WALK-START ;] ARENA:WITH
   [: TEST-CONST-WALK ;] ARENA:WITH [: TEST-FILTERED-WALK ;] ARENA:WITH
   [: TEST-SHARED-REST ;] ARENA:WITH
   [: TEST-IN-ROW ;] ARENA:WITH
   [: TEST-SCOPE-JOIN ;] ARENA:WITH [: TEST-SCOPE-TERM ;] ARENA:WITH
   [: TEST-FETCH ;] ARENA:WITH
   [: TEST-GROUP-FILTER-JOINED ;] ARENA:WITH
   [: TEST-SCOPE-UNION ;] ARENA:WITH
   [: TEST-SCOPE-SHARED ;] ARENA:WITH [: TEST-TWO-SPELLINGS ;] ARENA:WITH
   [: TEST-SCOPE-FOLLOWS ;] ARENA:WITH
   [: TEST-SCOPE-FOLLOWS-UNION ;] ARENA:WITH [: TEST-KEY-FENCE ;] ARENA:WITH
   [: TEST-LOOKUP-PROBE ;] ARENA:WITH [: TEST-FENCE-PREDICATE ;] ARENA:WITH
   [: TEST-KEY-CHAIN ;] ARENA:WITH
   [: TEST-ONE-KEYS-IN ;] ARENA:WITH
   [: TEST-WRITTEN ;] ARENA:WITH [: TEST-WALK-EACH ;] ARENA:WITH
   [: TEST-MEET-INDEXED ;] ARENA:WITH [: TEST-INDEX-GATES ;] ARENA:WITH
   [: TEST-INDEX-ITSELF ;] ARENA:WITH
   [: TEST-UNTESTABLE-STAND ;] ARENA:WITH
   [: TEST-WALK-SUBSTITUTED ;] ARENA:WITH
   [: TEST-ONE-STEP ;] ARENA:WITH [: TEST-SPENT-WALK ;] ARENA:WITH
   [: TEST-SEMI-WALK ;] ARENA:WITH
   [: TEST-SAME-ONCE ;] ARENA:WITH
   [: TEST-UNION-READS-END ;] ARENA:WITH
   [: TEST-EXISTS-FENCE ;] ARENA:WITH
   [: TEST-REST-MET ;] ARENA:WITH
   [: TEST-FIXED ;] ARENA:WITH
   [: TEST-FILTER-KIND ;] ARENA:WITH
   [: TEST-FILTER-FIXED ;] ARENA:WITH [: TEST-SPREAD-USES ;] ARENA:WITH
   [: TEST-LOST-CLASS ;] ARENA:WITH [: TEST-APART-SPLIT ;] ARENA:WITH
   [: TEST-GRAPH-ROWS ;] ARENA:WITH [: TEST-SCAN-READS ;] ARENA:WITH
   [: TEST-CONSTANT-PROBE ;] ARENA:WITH
   [: TEST-UNSHARED ;] ARENA:WITH [: TEST-ROWS-FUSED ;] ARENA:WITH
   [: TEST-WHERES-FUSED ;] ARENA:WITH
   [: TEST-MERGED ;] ARENA:WITH [: TEST-ROWS ;] ARENA:WITH
   [: TEST-ROWS-KEPT ;] ARENA:WITH [: TEST-ROWS-KEPT-GATED ;] ARENA:WITH
   [: TEST-FUSED-KEPT-GATED ;] ARENA:WITH
   [: TEST-UNION-SEEDS ;] ARENA:WITH
   [: TEST-ROW-JOIN ;] ARENA:WITH [: TEST-NARROW-GROUP ;] ARENA:WITH
   [: TEST-HELD-KNOWN ;] ARENA:WITH
   [: TEST-ROOTED ;] ARENA:WITH [: TEST-WALK-FOLD ;] ARENA:WITH
   [: TEST-ORDER-NATIVE ;] ARENA:WITH
   [: TEST-BOOLEAN-NATIVE ;] ARENA:WITH [: TEST-ORDER-SPREAD ;] ARENA:WITH
   [: TEST-TYPED-CONSTANT ;] ARENA:WITH [: TEST-OWN-CONSTANT ;] ARENA:WITH
   [: TEST-WIDE-CONSTANT ;] ARENA:WITH
   [: TEST-COMPARE-NEST ;] ARENA:WITH
   [: TEST-TEXT-NATIVE ;] ARENA:WITH [: TEST-TEXT-NEST ;] ARENA:WITH
   [: TEST-TEXT-FRAGMENTS ;] ARENA:WITH
   [: TEST-SUBSTRS ;] ARENA:WITH [: TEST-CALL-ARGS ;] ARENA:WITH
   [: TEST-APART-EXISTS ;] ARENA:WITH
   [: TEST-STR-NEST ;] ARENA:WITH
   [: TEST-GENERIC-NEST ;] ARENA:WITH [: TEST-NATIVE-NEST ;] ARENA:WITH
   [: TEST-EVALUATED ;] ARENA:WITH [: TEST-VOLATILE-FILTERS ;] ARENA:WITH
   [: TEST-STR-NATIVE ;] ARENA:WITH
   [: TEST-SCALAR-NATIVE ;] ARENA:WITH [: TEST-SELECT-NATIVE ;] ARENA:WITH
   [: TEST-CHOICE-FORMS ;] ARENA:WITH
   [: TEST-CHOICE-NESTS ;] ARENA:WITH [: TEST-IF-TEST-NEST ;] ARENA:WITH
   [: TEST-AGGREGATE-VALUES ;] ARENA:WITH
   [: TEST-KIND-HOLDS ;] ARENA:WITH
   [: TEST-COLS-NOTNULL ;] ARENA:WITH [: TEST-NODE-COLS ;] ARENA:WITH
   [: TEST-CARRIED ;] ARENA:WITH [: TEST-CARRIED-CONSTANT ;] ARENA:WITH
   [: TEST-IRI-COMPARE ;] ARENA:WITH [: TEST-IRI-COLUMNS ;] ARENA:WITH
   [: TEST-DISJOINT-IRIS ;] ARENA:WITH [: TEST-ARM-MEET ;] ARENA:WITH
   [: TEST-DIGEST ;] ARENA:WITH [: TEST-UNION-DIGEST ;] ARENA:WITH
   [: TEST-BOUND-DIGEST ;] ARENA:WITH [: TEST-MEET-DIGEST ;] ARENA:WITH
   [: TEST-DIGEST-HEAVY ;] ARENA:WITH
   [: TEST-DIGEST-SERVED-LINK ;] ARENA:WITH
   [: TEST-COLUMNS-UNSERVED-LINK ;] ARENA:WITH
   [: TEST-UNION-HEAVY ;] ARENA:WITH
   [: TEST-OPTIONAL-BIND ;] ARENA:WITH
   [: TEST-PRESENT ;] ARENA:WITH [: TEST-UNREAD-BIND ;] ARENA:WITH
   [: TEST-GUARDED ;] ARENA:WITH [: TEST-GUARD-KEYED ;] ARENA:WITH
   [: TEST-GUARD-BARE ;] ARENA:WITH [: TEST-COPIED ;] ARENA:WITH
   [: TEST-TRAIL-ROW ;] ARENA:WITH
   [: TEST-TABLE-PIN ;] ARENA:WITH
   [: TEST-GUARD-CHUNK ;] ARENA:WITH
   [: TEST-GUARD-IN ;] ARENA:WITH [: TEST-SPREAD-IN ;] ARENA:WITH
   [: TEST-TYPE-CARRIES ;] ARENA:WITH [: TEST-GRAPH-CARRIES ;] ARENA:WITH
   [: TEST-TYPE-IMPLIES ;] ARENA:WITH
   [: TEST-TYPE-STAYS ;] ARENA:WITH [: TEST-TYPE-UNPROVEN ;] ARENA:WITH
   [: TEST-TYPE-SCOPE ;] ARENA:WITH
   [: TEST-ORDERED-BOUND ;] ARENA:WITH
   [: TEST-AFTER-SLICE ;] ARENA:WITH [: TEST-SLICED-SUBQUERY ;] ARENA:WITH
   [: TEST-DOCUMENT-ORDER ;] ARENA:WITH [: TEST-SLICED-ORDER ;] ARENA:WITH
   [: TEST-DISTINCT-GROUPED ;] ARENA:WITH
   [: TEST-DISTINCT-CLOSED ;] ARENA:WITH
   [: TEST-UNION-ARMS ;] ARENA:WITH [: TEST-UNION-LATERAL ;] ARENA:WITH
   [: TEST-UNION-PROBES ;] ARENA:WITH
   [: TEST-KEPT-LOOKUP ;] ARENA:WITH
   [: TEST-KEPT-JOIN ;] ARENA:WITH [: TEST-NESTED-UNGATED ;] ARENA:WITH
   [: TEST-KEPT-PAIR ;] ARENA:WITH
   [: TEST-GRAPH-ARMS ;] ARENA:WITH
   [: TEST-GRAPH-ARMED-EARLY ;] ARENA:WITH
   [: TEST-GRAPH-BRANCH-ARMS ;] ARENA:WITH [: TEST-UNION-ONCE ;] ARENA:WITH
   [: TEST-GRAPH-CHAIN ;] ARENA:WITH [: TEST-GRAPH-NEST-ARMS ;] ARENA:WITH
   [: TEST-STAR-ARMS ;] ARENA:WITH [: TEST-ARM-STANDS ;] ARENA:WITH
   [: TEST-PATH-ARMS ;] ARENA:WITH [: TEST-PATH-FUSED ;] ARENA:WITH
   [: TEST-FORGOTTEN-FOUND ;] ARENA:WITH
   [: TEST-WALK-FUSED ;] ARENA:WITH [: TEST-STEP-SHAPES ;] ARENA:WITH
   [: TEST-PATH-UNREAD ;] ARENA:WITH [: TEST-UNION-FLAT ;] ARENA:WITH
   [: TEST-LOOKUP-OPTIONAL ;] ARENA:WITH [: TEST-LOOKUP-JOIN ;] ARENA:WITH
   [: TEST-LOOKUP-SEMI ;] ARENA:WITH [: TEST-LOOKUP-UNREAD ;] ARENA:WITH
   [: TEST-LOOKUP-FENCE ;] ARENA:WITH [: TEST-ROW-NINTH ;] ARENA:WITH
   [: TEST-TABLELESS-PAST ;] ARENA:WITH [: TEST-EXISTS-PAST ;] ARENA:WITH
   [: TEST-STAR-FENCES ;] ARENA:WITH [: TEST-EXISTS-PARTS-WINDOW ;] ARENA:WITH
   [: TEST-CHAIN-LOOKUP ;] ARENA:WITH
   [: TEST-STAR-GROUP ;] ARENA:WITH [: TEST-GROUP-ROW ;] ARENA:WITH
   [: TEST-RUNS-GROUP ;] ARENA:WITH [: TEST-VALUES-RUN ;] ARENA:WITH
   [: TEST-FILTER-RUN ;] ARENA:WITH [: TEST-BIND-GIVEN-END ;] ARENA:WITH
   [: TEST-OPTIONAL-FENCES ;] ARENA:WITH [: TEST-NESTED-FENCES ;] ARENA:WITH
   [: TEST-FENCE-SPREAD ;] ARENA:WITH [: TEST-CHAIN-LEVEL ;] ARENA:WITH
   [: TEST-SUBQUERY-OPTIONAL ;] ARENA:WITH [: TEST-WHOLE-OPTIONAL ;] ARENA:WITH
   [: TEST-FENCE-ROW ;] ARENA:WITH [: TEST-FENCE-KEPT ;] ARENA:WITH
   [: TEST-HEAD-NEEDS ;] ARENA:WITH
   [: TEST-FENCE-LOOKUP ;] ARENA:WITH [: TEST-FENCE-KEYS ;] ARENA:WITH
   [: TEST-HEAD-FIRST-FENCE ;] ARENA:WITH
   [: TEST-UNION-NINTH ;] ARENA:WITH [: TEST-KEY-NINTH ;] ARENA:WITH
   [: TEST-ROW-OPTIONAL ;] ARENA:WITH [: TEST-ROW-STEP-LOOKUP ;] ARENA:WITH
   [: TEST-ROW-PATTERN ;] ARENA:WITH
   [: TEST-LOOKUP-PRESENT ;] ARENA:WITH [: TEST-LOOKUP-WALK ;] ARENA:WITH
   [: TEST-WRITTEN-ONCE ;] ARENA:WITH [: TEST-WALK-UNREAD-HEAD ;] ARENA:WITH
   [: TEST-KEPT ;] ARENA:WITH [: TEST-SEG-FORK ;] ARENA:WITH
   [: TEST-REGION-CLASSES ;] ARENA:WITH
   [: TEST-REGION-SPLIT ;] ARENA:WITH [: TEST-REGION-UNMAPS ;] ARENA:WITH
   [: TEST-REGION-GRANULES ;] ARENA:WITH
   [: TEST-REGION-ADOPTS ;] ARENA:WITH [: TEST-REGION-LENT-ENDS ;] ARENA:WITH
   [: TEST-REGION-LENT-ADOPTS ;] ARENA:WITH
   [: TEST-REGION-OUTGROWN-ENDS ;] ARENA:WITH
   [: TEST-REGION-OUTGROWN-ADOPTS ;] ARENA:WITH
   [: TEST-PART-VALUES ;] ARENA:WITH [: TEST-ONE-ROW-VALUES ;] ARENA:WITH
   [: TEST-EXISTS-SLOTS ;] ARENA:WITH
   [: TEST-EXISTS-CONSTANT ;] ARENA:WITH [: TEST-MINUS-UNSHARED ;] ARENA:WITH
   [: TEST-MINUS-PLAIN ;] ARENA:WITH
   [: TEST-EXISTS-OPTIONAL ;] ARENA:WITH [: TEST-MERGE-NAMES ;] ARENA:WITH
   [: TEST-MET-AGAIN ;] ARENA:WITH [: TEST-MERGE-INDEXED ;] ARENA:WITH
   [: TEST-BIND-ONCE ;] ARENA:WITH
   [: TEST-GATED ;] ARENA:WITH [: TEST-TABLE-GATED ;] ARENA:WITH
   [: TEST-OPTIONAL-GATED ;] ARENA:WITH
   [: TEST-OPTIONAL-OWN ;] ARENA:WITH [: TEST-EXISTS-SPLIT ;] ARENA:WITH
   [: TEST-MINUS-SPLIT ;] ARENA:WITH
   [: TEST-REACH ;] ARENA:WITH
   [: TEST-DEAD-FILTERS ;] ARENA:WITH [: TEST-TWO-GRAPHS ;] ARENA:WITH
   [: TEST-SUBJECT-OBJECT-FITS ;] ARENA:WITH
   [: TEST-READ-PARAMETERS ;] ARENA:WITH [: TEST-REFERENCES ;] ARENA:WITH
   [: TEST-READ-CTES ;] ARENA:WITH [: TEST-PARAMETER-BYTES ;] ARENA:WITH ;

TEST-EMIT

;package

require src/lib/sparql.f
require src/lib/fs-list.f
require src/lib/sparql-term.f
require src/lib/property.f
require src/lib/utf8-scalar.f
require src/lib/test/eval.f
require src/lib/string-option.f
require test/sparql/iri-cases.f

package SPARQL-EMIT-TEST

: PARAMETERS ( ^VEC:vector<u8> -- ^VEC:vector<PG:parameter> )
   VEC:ALLOCATOR 0 [type] PG:parameter VEC:NEW ;

\ The record's text; a NULL one fails.
: RECORD-TEXT ( ^PG:parameter -- str )
   @ PG-PARAMETER:UNMAKE {: value:option<str> :} drop
   value MATCH option
      none OF false TTRUE s" " ENDOF
      some OF ENDOF
   ;MATCH ;

: RECORD-OID ( ^PG:parameter -- u32 )
   @ PG-PARAMETER:UNMAKE drop ;

\ Appends `|text|`.
: NAME+ ( str ^VEC:vector<u8> -- ) {: text:str out:^ :}
   s" |" out VEC:APPEND  text out VEC:APPEND  s" |" out VEC:APPEND ;

\ Each record's text as `|text|`, $1 first.
: RECORD-TEXTS ( ^VEC:vector<PG:parameter> ^ALLOC:allocator -- str )
   {: params:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   params VEC:COUNT 0 ?do params i VEC:AT RECORD-TEXT out NAME+ loop
   out VEC:BYTES ;

\ How often the text is among the names, asserted once or twice.
: NAMED ( str str ^ALLOC:allocator -- n ) {: names:str text:str al:^ :}
   al 0 [type] u8 VEC:NEW {: key:^ :}
   text key NAME+
   names key VEC:BYTES STR:COUNT-SUB {: n:n :}
   n 1 >= n 2 <= and TTRUE n ;

: TEST-NAMES ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: names:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" PARSE names each IRI and plain xsd:string literal, and only those" T-LABEL
   s\" PREFIX ex: <urn:ex:> PREFIX xsd: <http://www.w3.org/2001/XMLSchema#> SELECT * WHERE { <urn:full> ex:p \"x\", \"y\"^^xsd:string, \"z\"@en, 1 }"
   sql [: names NAME+ ;] [: drop ;] SPARQL:PARSE TTRUE
   names VEC:BYTES {: got:str :}
   got s" urn:full" al NAMED
   got s" urn:ex:p" al NAMED +
   got s" http://www.w3.org/2001/XMLSchema#string" al NAMED +
   got s" http://www.w3.org/2001/XMLSchema#integer" al NAMED +
   got s" http://www.w3.org/1999/02/22-rdf-syntax-ns#langString" al NAMED +
   got s" x" al NAMED +
   got s" y" al NAMED +
   got s" |" STR:COUNT-SUB 2 / T= ;

\ Appends `SELECT * WHERE { ?s ?p "…" }` with the text as its literal.
: LITERAL-QUERY ( str ^VEC:vector<u8> -- ) {: text:str out:^ :}
   s" SELECT * WHERE { ?s ?p " out VEC:APPEND
   text out SPARQL-TERM:APPEND-LITERAL  s"  }" out VEC:APPEND ;

\ Whether the names are the text's, once or twice.
: ONLY-NAME? ( str str ^ALLOC:allocator -- bool )
   {: names:str text:str al:^ :}
   al 0 [type] u8 VEC:NEW {: key:^ :}
   text key NAME+  names key VEC:BYTES STR:= if true exit then
   text key NAME+  names key VEC:BYTES STR:= ;

\ The names PARSE hands for the query.
: NAMES-OF ( str ^ALLOC:allocator -- str ) {: query:str al:^ :}
   al 0 [type] u8 VEC:NEW {: names:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   query sql [: names NAME+ ;] [: drop ;] SPARQL:PARSE TTRUE
   names VEC:BYTES ;

: TEST-HEADS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" PARSE names a PREFIX's or BASE's IRI only where a term is it" T-LABEL
   s" PREFIX ex: <urn:ex:> SELECT * WHERE { ?s ex:p ?o }" al NAMES-OF
   s" urn:ex:p" al ONLY-NAME? TTRUE
   s" BASE <http://x/> SELECT * WHERE { ?s <p> ?o }" al NAMES-OF
   s" http://x/p" al ONLY-NAME? TTRUE
   s" PREFIX ex: <urn:ex:> SELECT * WHERE { ?s ex:p <urn:ex:>, ex: }"
   al NAMES-OF {: got:str :}
   got s" urn:ex:p" al NAMED
   got s" urn:ex:" al NAMED +
   got s" |" STR:COUNT-SUB 2 / T= ;

\ Appends `|name|` unless the name is xsd:string, which a plain literal
\ also names.
: LEXICAL+ ( str ^VEC:vector<u8> -- ) {: name:str out:^ :}
   name s" http://www.w3.org/2001/XMLSchema#string" STR:= if exit then
   name out NAME+ ;

\ Appends `SELECT * WHERE { ?s ?p "…"^^<…#string> }` with the text as
\ its literal.
: STRING-QUERY ( str ^VEC:vector<u8> -- ) {: text:str out:^ :}
   s" SELECT * WHERE { ?s ?p " out VEC:APPEND
   text s" http://www.w3.org/2001/XMLSchema#string" out
   SPARQL-TERM:APPEND-TYPED  s"  }" out VEC:APPEND ;

\ Whether PARSE accepts the query the quotation writes for the text and
\ gets exactly the text as its only plain literal.
: BACK-WITH? ( str [ str ^VEC:vector<u8> -- ] ^ARENA:arena -- bool )
   {: text:str write arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: query:^ :}
   al 0 [type] u8 VEC:NEW {: names:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   text query write execute
   query VEC:BYTES sql [: names LEXICAL+ ;] [: drop ;] SPARQL:PARSE
   0= if false exit then
   names VEC:BYTES text al ONLY-NAME? ;

: BACK? ( str ^ARENA:arena -- bool ) {: text:str arena:^ :}
   text [: LITERAL-QUERY ;] arena BACK-WITH? ;

: STRING-BACK? ( str ^ARENA:arena -- bool ) {: text:str arena:^ :}
   text [: STRING-QUERY ;] arena BACK-WITH? ;

\ Asserts the read-back of texts with quotes, backslashes, escapes as
\ text, controls and a 4-byte character.
: TEXTS-BACK ( ^ARENA:arena [ str ^ARENA:arena -- bool ] -- )
   {: arena:^ back :}
   s" " arena back execute TTRUE  s\" \"" arena back execute TTRUE
   s\" \\" arena back execute TTRUE  s\" a\\" arena back execute TTRUE
   s\" \n\r\t" arena back execute TTRUE
   s\" \\U00000022" arena back execute TTRUE
   s\" \\\\u0022" arena back execute TTRUE
   s" '''" arena back execute TTRUE
   s\" \"\"\"" arena back execute TTRUE
   s\" \xF0\x9F\x98\x80" arena back execute TTRUE ;

: TEST-LITERAL ( ^ARENA:arena -- ) {: arena:^ :}
   s" APPEND-LITERAL text reads back through PARSE as itself" T-LABEL
   arena [: BACK? ;] TEXTS-BACK ;

\ Appends a query binding the date 2024-01-02.
: DATE-QUERY ( ^VEC:vector<u8> -- ) {: out:^ :}
   s" SELECT ?x WHERE { BIND(" out VEC:APPEND
   s" 2024-01-02" s" http://www.w3.org/2001/XMLSchema#date" out
   SPARQL-TERM:APPEND-TYPED  s"  AS ?x) }" out VEC:APPEND ;

\ The records COMPILE pushes for the query text on the wide store.
: WIDE-RECORDS ( str ^ARENA:arena -- ^VEC:vector<PG:parameter> )
   {: query:str arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES arena SPARQL:READ-STORE {: store:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   sql PARAMETERS {: params:^ :}
   query sql [: drop ;]
   [: store s" {}" sql params SPARQL:COMPILE TTRUE sql EMIT-TEST-HIDDEN-CTES ;]
   SPARQL:PARSE TTRUE  params ;

\ The parameters, each `|text|`, COMPILE gives for the query text on the
\ wide store.
: WIDE-PARAMETERS ( str ^ARENA:arena -- str ) {: query:str arena:^ :}
   query arena WIDE-RECORDS arena ARENA:ALLOCATOR RECORD-TEXTS ;

\ Record k has the OID and the text.
: RECORD= ( ^VEC:vector<PG:parameter> n n str -- )
   {: ps:^ k:n oid:n text:str :}
   ps k VEC:AT RECORD-OID oid T=  ps k VEC:AT RECORD-TEXT text T$= ;

\ The texts are read after PARSE released the arena the compile wrote in.
: TEST-RECORDS ( ^ARENA:arena -- ) {: arena:^ :}
   s" COMPILE pushes each parameter's OID and text, $1 first" T-LABEL
   s\" SELECT ?s ?x WHERE { ?s <urn:zen:choice> ?o BIND(CONCAT(STR(?s), \"x\") AS ?x) }"
   arena WIDE-RECORDS {: ps:^ :}
   ps VEC:COUNT 4 T=
   ps 0 25 s" x" RECORD=
   ps 1 3802 s\" {\"type\":\"literal\",\"value\":\"x\"}" RECORD=
   ps 2 25 s\" {\"head\":{\"vars\":[\"s\",\"x\"]},\"results\":{\"bindings\":[" RECORD=
   ps 3 25 s" s" RECORD= ;

: TEST-WIDE-SLICE ( ^ARENA:arena -- ) {: arena:^ :}
   s" LIMIT and OFFSET past 32 bits reach their parameters whole" T-LABEL
   s" SELECT ?s WHERE { ?s <urn:t> ?k } LIMIT 4294967297 OFFSET 8589934594"
   arena WIDE-PARAMETERS {: got:str :}
   got s" |4294967297|" STR:COUNT-SUB 1 T=
   got s" |8589934594|" STR:COUNT-SUB 1 T= ;

: TEST-TYPED-LITERAL ( ^ARENA:arena -- ) {: arena:^ :}
   s" APPEND-TYPED text of xsd:string reads back as itself" T-LABEL
   arena [: STRING-BACK? ;] TEXTS-BACK
   s" APPEND-TYPED of a date reads back as that date" T-LABEL
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: query:^ :}
   query DATE-QUERY
   query VEC:BYTES arena WIDE-PARAMETERS
   s\" |{\"type\":\"literal\",\"value\":\"2024-01-02\",\"datatype\":\"http://www.w3.org/2001/XMLSchema#date\"}|"
   STR:COUNT-SUB 1 T= ;

\ A scalar of one byte: `"`, `\`, `u`, `U`, a control other than NUL or a
\ printable.
: DRAW-ASCII ( -- n )
   6 PROP:RND% {: kind:n :}
   kind 0= if 34 exit then
   kind 1 = if 92 exit then
   kind 2 = if 117 exit then
   kind 3 = if 85 exit then
   kind 4 = if 31 PROP:RND% 1+ exit then
   95 PROP:RND% 32 + ;

\ A scalar of two, three or four bytes, never a surrogate.
: DRAW-WIDE ( -- n )
   3 PROP:RND% {: kind:n :}
   kind 0= if $780 PROP:RND% $80 + exit then
   kind 1 = if $D000 PROP:RND% $800 + exit then
   $100000 PROP:RND% $10000 + ;

: DRAW-TEXT ( ^VEC:vector<u8> -- ) {: out:^ :}
   begin 24 PROP:MORE? while
      4 PROP:RND% 0= if DRAW-WIDE else DRAW-ASCII then
      out UTF8:APPEND-SCALAR
   repeat ;

: DRAWN-BACK? ( ^ARENA:arena -- bool ) {: arena:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: text:^ :}
   text DRAW-TEXT
   s" text: " PROP:NOTE  text VEC:BYTES PROP:NOTE
   text VEC:BYTES arena BACK? ;

TYPED-VARIABLE LITERAL-RUN PROP:config

: TEST-LITERAL-PROPERTY ( -- )
   500 LITERAL-RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED LITERAL-RUN PROP-CONFIG:SEED !
   s" drawn UTF-8 text reads back through PARSE as itself" T-LABEL
   LITERAL-RUN [: [: DRAWN-BACK? ;] ARENA:WITH ;] PROP:CHECK TTRUE ;

\ A comment line of n bytes, then a query of 27 characters.
: PADDED ( n ^VEC:vector<u8> -- str ) {: n:n q:^ :}
   n 0 ?do s" #" q VEC:APPEND loop
   s\" \nSELECT * WHERE { ?s ?p ?o }" q VEC:APPEND  q VEC:BYTES ;

\ A query of 18,016 bytes and 9,016 characters: 9,000 `é` in a literal.
: ACCENTED ( ^VEC:vector<u8> -- str ) {: q:^ :}
   s\" ASK { ?s ?p \"" q VEC:APPEND
   9000 0 ?do s" é" q VEC:APPEND loop
   s\" \" }" q VEC:APPEND  q VEC:BYTES ;

\ A query of 16,384 characters parses, and one of more bytes in fewer
\ characters; one of 16,385 is rejected at the last.
: TEST-LENGTH ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a query of 16,384 characters parses" T-LABEL
   16356 al 0 [type] u8 VEC:NEW PADDED sql [: drop ;] [: drop ;]
   SPARQL:PARSE TTRUE
   s" a query of 16,385 characters is rejected" T-LABEL
   16357 al 0 [type] u8 VEC:NEW PADDED sql [: drop ;] [: drop ;]
   SPARQL:PARSE TFALSE
   sql VEC:BYTES
   s\" 2:27: expected at most 16,384 characters, found `}`; shorten the query\n2 | SELECT * WHERE { ?s ?p ?o }\n                              ^"
   T$=
   s" a query of 18,016 bytes and 9,016 characters parses" T-LABEL
   al 0 [type] u8 VEC:NEW ACCENTED al 0 [type] u8 VEC:NEW
   [: drop ;] [: drop ;] SPARQL:PARSE TTRUE ;

\ PARSE rejects head, k copies of item and tail, leaving the text.
: CUT-REJECTS ( n str str str str ^ALLOC:allocator -- )
   {: k:n head:str item:str tail:str want:str al:^ :}
   al 0 [type] u8 VEC:NEW {: q:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   head q VEC:APPEND  k 0 ?do item q VEC:APPEND loop  tail q VEC:APPEND
   q VEC:BYTES sql [: drop ;] [: drop ;] SPARQL:PARSE TFALSE
   sql VEC:BYTES want T$= ;

\ The rejection of a variable as a VALUES value.
: CUT-VALUES ( -- str )
   s\" 1:30: expected a value or }, found `?y`; write } here\n1 | SELECT * WHERE { VALUES ?x { ?y <urn:p> }\n                                 ^" ;

\ A query past 16,384 characters is rejected for its first problem: one
\ before the 16,385th character, else its length there.
: TEST-CUT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a parser rejection before the cut wins" T-LABEL
   16400 s\" SELECT * WHERE { ?s <urn:p> }\n" s" #" s" "
   s\" 1:29: expected a variable, IRI, prefixed name, literal or blank node, found `}`; write a term such as ?x or <iri> here\n1 | SELECT * WHERE { ?s <urn:p> }\n                                ^"
   al CUT-REJECTS
   s" a byte not in UTF-8 before the cut wins" T-LABEL
   16400 s\" SELECT * WHERE { ?s ?p \"a\xFFb\" }\n" s" #" s" "
   s\" 1:26: expected UTF-8 text, found `\\xFF`; write the query in UTF-8\n1 | SELECT * WHERE { ?s ?p \"a\\xFFb\" }\n                             ^"
   al CUT-REJECTS
   s" a variable across the cut is rejected for length" T-LABEL
   16357 s" " s" #" s\" \nSELECT * WHERE { ?s ?p ?object }"
   s\" 2:27: expected at most 16,384 characters, found `j`; shorten the query\n2 | SELECT * WHERE { ?s ?p ?object }\n                              ^"
   al CUT-REJECTS
   s" a keyword across the cut is rejected for length" T-LABEL
   16381 s" " s\" \n" s" SELECT * WHERE { ?s ?p ?o }"
   s\" 16382:4: expected at most 16,384 characters, found `E`; shorten the query\n16382 | SELECT * WHERE { ?s ?p ?o }\n           ^"
   al CUT-REJECTS
   s" a keyword after a whole query across the cut is rejected for length" T-LABEL
   16354 s" SELECT * WHERE { ?s ?p ?o }" s\" \n" s" LIMIT 1"
   s\" 16355:4: expected at most 16,384 characters, found `I`; shorten the query\n16355 | LIMIT 1\n           ^"
   al CUT-REJECTS
   s" a word no keyword begins across the cut is rejected for length"
      T-LABEL
   16366 s" ASK { ?s ?p ?o }" s\" \n" s" ZZZZ"
   s\" 16367:3: expected at most 16,384 characters, found `Z`; shorten the query\n16367 | ZZZZ\n          ^"
   al CUT-REJECTS
   s" a variable across the cut after an object is rejected for length"
      T-LABEL
   16365 s" " s" #" s\" \nASK { ?s ?p ?o ?object }"
   s\" 2:19: expected at most 16,384 characters, found `j`; shorten the query\n2 | ASK { ?s ?p ?o ?object }\n                      ^"
   al CUT-REJECTS
   s" EXISTS across the cut after NOT is rejected for length" T-LABEL
   16350 s" " s" #"
   s\" \nASK { ?s ?p ?o FILTER(?o) NOT EXISTS { ?s ?p ?o } }"
   s\" 2:34: expected at most 16,384 characters, found `S`; shorten the query\n2 | ASK { ?s ?p ?o FILTER(?o) NOT EXISTS { ?s ?p ?o } }\n                                     ^"
   al CUT-REJECTS
   s" a number across the cut after a sign is rejected for length" T-LABEL
   16352 s" " s" #" s\" \nSELECT * WHERE { VALUES ?x { +123 } }"
   s\" 2:32: expected at most 16,384 characters, found `2`; shorten the query\n2 | SELECT * WHERE { VALUES ?x { +123 } }\n                                   ^"
   al CUT-REJECTS
   s" an operator across the cut is rejected for length" T-LABEL
   16368 s" " s" #" s\" \nASK { BIND(?a || ?b AS ?c) }"
   s\" 2:16: expected at most 16,384 characters, found `|`; shorten the query\n2 | ASK { BIND(?a || ?b AS ?c) }\n                   ^"
   al CUT-REJECTS
   s" a word that ends at the cut is rejected for length" T-LABEL
   16374 s" " s" #" s\" \nCONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }"
   s\" 2:10: expected at most 16,384 characters, found ` `; shorten the query\n2 | CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }\n             ^"
   al CUT-REJECTS
   s" an escape across the cut is rejected for length" T-LABEL
   16356 s" " s" #" s\" \nSELECT * WHERE { ?s ?p \"\\u00E9\" }"
   s\" 2:28: expected at most 16,384 characters, found `0`; shorten the query\n2 | SELECT * WHERE { ?s ?p \"\\u00E9\" }\n                               ^"
   al CUT-REJECTS
   s" an escape cut at its backslash is rejected for length" T-LABEL
   16370 s" " s" #" s\" \nASK { ?s ?p \\u003Fo }"
   s\" 2:14: expected at most 16,384 characters, found `u`; shorten the query\n2 | ASK { ?s ?p \\u003Fo }\n                 ^"
   al CUT-REJECTS
   s" an IRI across the cut is rejected for length" T-LABEL
   16357 s" " s" #" s\" \nSELECT * WHERE { ?s ?p <urn:object> }"
   s\" 2:27: expected at most 16,384 characters, found `n`; shorten the query\n2 | SELECT * WHERE { ?s ?p <urn:object> }\n                              ^"
   al CUT-REJECTS
   s" a bad escape before the cut wins" T-LABEL
   16400 s\" SELECT * WHERE { ?s ?p \"\\u12\" }\n" s" #" s" "
   s\" 1:25: expected a hex digit (\\u takes 4, \\U 8), found `\\u12`; write \\u with 4 hex digits, as in \\u00E9\n1 | SELECT * WHERE { ?s ?p \"\\u12\" }\n                            ^"
   al CUT-REJECTS
   s" an IRI across the cut after a condition is rejected for length"
      T-LABEL
   16356 s" " s" #" s\" \nASK { ?s ?p ?o FILTER(?o) <urn:s> ?p ?o }"
   s\" 2:28: expected at most 16,384 characters, found `u`; shorten the query\n2 | ASK { ?s ?p ?o FILTER(?o) <urn:s> ?p ?o }\n                               ^"
   al CUT-REJECTS
   s" SEPARATOR across the cut is rejected for length" T-LABEL
   16352 s" " s" #"
   s\" \nSELECT (GROUP_CONCAT(?x ; SEPARATOR=\", \") AS ?n) WHERE { ?s ?p ?x }"
   s\" 2:32: expected at most 16,384 characters, found `A`; shorten the query\n2 | SELECT (GROUP_CONCAT(?x ; SEPARATOR=\", \") AS ?n) WHERE { ?s ?p ?x }\n                                   ^"
   al CUT-REJECTS
   s" an undeclared prefix wins over its name's escape at the cut" T-LABEL
   16365 s" " s" #" s\" \nASK { ?s ?p ex:a\\qx }"
   s\" 2:13: expected a declared prefix, found `ex:a\\q`; declare it with PREFIX ex: <...>\n2 | ASK { ?s ?p ex:a\\qx }\n                ^"
   al CUT-REJECTS
   s" a problem before the cut is fixed as if the query ended there" T-LABEL
   16364 s" " s" #" s\" \nASK { ?s ?p ?o ?x .5 }"
   s\" 2:16: expected . or } after a triple, found `?x`; write , before it\n2 | ASK { ?s ?p ?o ?x .5 }\n                   ^"
   al CUT-REJECTS
   s" a variable as a VALUES value is rejected" T-LABEL
   0 s\" SELECT * WHERE { VALUES ?x { ?y <urn:p> }\n" s" #" s" "
   CUT-VALUES al CUT-REJECTS
   s" and so with a comment across the cut after it" T-LABEL
   16400 s\" SELECT * WHERE { VALUES ?x { ?y <urn:p> }\n" s" #" s" "
   CUT-VALUES al CUT-REJECTS ;

: TEST-PARSE-REJECTS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: ran:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" a query PARSE rejects runs neither quotation" T-LABEL
   s" SELECT" sql [: ran NAME+ ;] [: drop s" query" ran NAME+ ;]
   SPARQL:PARSE TFALSE
   ran VEC:COUNT 0 T=
   sql VEC:BYTES
   s\" 1:7: expected *, a variable or (expression AS ?name), found the end of the query; write * or the variables to select\n1 | SELECT\n          ^"
   T$= ;

\ The view tests write a parsed query as the view shows it: a term as
\ <iri>, "text"^^datatype@language, ?name#ordinal, _:label#serial or
\ UNDEF; a pattern, path, expression and query in SPARQL's own words,
\ each operation in parentheses and every field of an aggregate.

\ The walk rejects at the REJECT-LEFT-th part of kind REJECT-KIND, none
\ for 0: 1 query, 2 pattern, 3 term, 4 path, 5 expression, 6 variable,
\ 7 alias, 8 order key, 9 modifier, 10 VALUES row.
variable REJECT-KIND
0 REJECT-KIND !
variable REJECT-LEFT

: REJECT-AT ( SPARQL:query-part<k> n -- SPARQL:query-part<k> )
   REJECT-KIND @ <> if exit then
   -1 REJECT-LEFT +!  REJECT-LEFT @ 0= if
      dup s" a part this engine runs" s" remove it" SPARQL:REJECT-PART
   then ;

: TEXT-N+ ( str n ^VEC:vector<u8> -- )
   {: t:str k:n out:^ :}
   t out VEC:APPEND  k FMT:INT$ out VEC:APPEND ;

: IRI+ ( str str ^VEC:vector<u8> -- )
   {: p:str x:str out:^ :}
   s" <" out VEC:APPEND  p out VEC:APPEND  x out VEC:APPEND
   s" >" out VEC:APPEND ;

: LITERAL+ ( str str str ^VEC:vector<u8> -- )
   {: x:str d:str l:str out:^ :}
   s\" \"" out VEC:APPEND  x out VEC:APPEND  s\" \"^^" out VEC:APPEND
   d out VEC:APPEND  s" @" out VEC:APPEND  l out VEC:APPEND ;

\ The mark, the name and #number.
: NAMED+ ( str n str ^VEC:vector<u8> -- )
   {: mark:str k:n x:str out:^ :}
   mark out VEC:APPEND  x out VEC:APPEND  s" #" k out TEXT-N+ ;

: TERM+ ( SPARQL:query-part<SPARQL:rdf-term> ^VEC:vector<u8> -- )
   {: t out:^ :}
   t 3 REJECT-AT SPARQL:RDF-TERM-VIEW MATCH SPARQL:rdf-term-view
      iri OF out IRI+ ENDOF
      literal OF out LITERAL+ ENDOF
      var-ref OF {: k:n x:str :} s" ?" k x out NAMED+ ENDOF
      blank OF {: k:n x:str :} s" _:" k x out NAMED+ ENDOF
      undef OF s" UNDEF" out VEC:APPEND ENDOF
   ;MATCH ;

\ The parts of a list, a space before each.
: TERMS+ ( SPARQL:cursor<SPARQL:rdf-term> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: t rest :}
         s"  " out VEC:APPEND  t out TERM+  rest out RECURSE ENDOF
   ;MATCH ;

: VAR+ ( SPARQL:query-part<SPARQL:var> ^VEC:vector<u8> -- )
   {: v out:^ :}
   v 6 REJECT-AT SPARQL:VAR-VIEW {: k:n x:str :} s" ?" k x out NAMED+ ;

: VARS+ ( SPARQL:cursor<SPARQL:var> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: v rest :}
         s"  " out VEC:APPEND  v out VAR+  rest out RECURSE ENDOF
   ;MATCH ;

: ROWS+ ( SPARQL:cursor<SPARQL:row> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: r rest :}
         s"  (" out VEC:APPEND  r 10 REJECT-AT SPARQL:ROW-VIEW out TERMS+
         s"  )" out VEC:APPEND  rest out RECURSE ENDOF
   ;MATCH ;

defer PATH+ ( SPARQL:query-part<SPARQL:path> ^VEC:vector<u8> -- )

: PATHS+ ( SPARQL:cursor<SPARQL:path> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: p rest :}
         s"  " out VEC:APPEND  p out PATH+  rest out RECURSE ENDOF
   ;MATCH ;

\ (left op right)
: BINARY-PATH+ ( SPARQL:query-part<SPARQL:path>
      SPARQL:query-part<SPARQL:path> str ^VEC:vector<u8> -- )
   {: l r op:str out:^ :}
   s" (" out VEC:APPEND  l out PATH+  op out VEC:APPEND  r out PATH+
   s" )" out VEC:APPEND ;

\ (path)op
: POSTFIX-PATH+ ( SPARQL:query-part<SPARQL:path> str ^VEC:vector<u8> -- )
   {: p op:str out:^ :}
   s" (" out VEC:APPEND  p out PATH+  s" )" out VEC:APPEND
   op out VEC:APPEND ;

: PATH-OF+ ( SPARQL:query-part<SPARQL:path> ^VEC:vector<u8> -- )
   {: p out:^ :}
   p 4 REJECT-AT SPARQL:PATH-VIEW MATCH SPARQL:path-view
      iri OF out IRI+ ENDOF
      var-ref OF {: k:n x:str :} s" ?" k x out NAMED+ ENDOF
      inverse OF s" ^" out VEC:APPEND out PATH+ ENDOF
      sequence OF s" /" out BINARY-PATH+ ENDOF
      alternative OF s" |" out BINARY-PATH+ ENDOF
      zero-or-more OF s" *" out POSTFIX-PATH+ ENDOF
      one-or-more OF s" +" out POSTFIX-PATH+ ENDOF
      zero-or-one OF s" ?" out POSTFIX-PATH+ ENDOF
      negated OF
         s" !(" out VEC:APPEND  out PATHS+  s"  )" out VEC:APPEND ENDOF
   ;MATCH ;

defer PATTERN+ ( SPARQL:query-part<SPARQL:pattern> ^VEC:vector<u8> -- )

: PATTERNS+ ( SPARQL:cursor<SPARQL:pattern> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: p rest :}
         s"  " out VEC:APPEND  p out PATTERN+  rest out RECURSE ENDOF
   ;MATCH ;

\ (subject verb object), each further object after it.
: TRIPLE+ ( SPARQL:query-part<SPARQL:rdf-term>
      SPARQL:query-part<SPARQL:path> SPARQL:query-part<SPARQL:rdf-term>
      SPARQL:cursor<SPARQL:rdf-term> ^VEC:vector<u8> -- )
   {: s v o more out:^ :}
   s" (" out VEC:APPEND  s out TERM+  s"  " out VEC:APPEND  v out PATH+
   s"  " out VEC:APPEND  o out TERM+  more out TERMS+
   s" )" out VEC:APPEND ;

: COLLECTION+ ( n SPARQL:cursor<SPARQL:rdf-term> n ^VEC:vector<u8> -- )
   {: head:n members tail:n out:^ :}
   s" LIST#" head out TEXT-N+  members out TERMS+
   s"  TAIL#" tail out TEXT-N+ ;

\ (variables) { (row) ... }
: VALUES+ ( SPARQL:cursor<SPARQL:var> SPARQL:cursor<SPARQL:row>
      ^VEC:vector<u8> -- )
   {: vs rs out:^ :}
   s" VALUES (" out VEC:APPEND  vs out VARS+  s"  ) {" out VEC:APPEND
   rs out ROWS+  s"  }" out VEC:APPEND ;

\ The keyword, a space and the part.
: KEYWORD+ ( str SPARQL:query-part<SPARQL:pattern> ^VEC:vector<u8> -- )
   {: k:str p out:^ :}
   k out VEC:APPEND  s"  " out VEC:APPEND  p out PATTERN+ ;

defer EXPRESSION+ ( SPARQL:query-part<SPARQL:expression> ^VEC:vector<u8> -- )

: EXPRESSIONS+ ( SPARQL:cursor<SPARQL:expression> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: e rest :}
         s"  " out VEC:APPEND  e out EXPRESSION+  rest out RECURSE ENDOF
   ;MATCH ;

: ARGUMENTS+ ( SPARQL:cursor<SPARQL:expression> ^VEC:vector<u8> -- )
   {: c out:^ :}
   s" (" out VEC:APPEND  c out EXPRESSIONS+  s"  )" out VEC:APPEND ;

: ORDER+ ( SPARQL:query-part<SPARQL:order> ^VEC:vector<u8> -- )
   {: k out:^ :}
   k 8 REJECT-AT SPARQL:ORDER-VIEW {: e desc:bool :}
   desc if s" DESC(" else s" ASC(" then out VEC:APPEND
   e out EXPRESSION+  s" )" out VEC:APPEND ;

: ORDERS+ ( SPARQL:cursor<SPARQL:order> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: k rest :}
         s"  " out VEC:APPEND  k out ORDER+  rest out RECURSE ENDOF
   ;MATCH ;

\ (expression AS ?name), or the expression written alone.
: ALIAS+ ( SPARQL:query-part<SPARQL:alias> ^VEC:vector<u8> -- )
   {: a out:^ :}
   a 7 REJECT-AT SPARQL:ALIAS-VIEW MATCH option
      none OF out EXPRESSION+ ENDOF
      some OF {: e v :}
         s" (" out VEC:APPEND  e out EXPRESSION+  s"  AS " out VEC:APPEND
         v out VAR+  s" )" out VEC:APPEND ENDOF
   ;MATCH ;

: ALIASES+ ( SPARQL:cursor<SPARQL:alias> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: a rest :}
         s"  " out VEC:APPEND  a out ALIAS+  rest out RECURSE ENDOF
   ;MATCH ;

: UNARY$ ( SPARQL:unary-op -- str )
   MATCH SPARQL:unary-op
      not OF s" !" ENDOF
      plus OF s" +" ENDOF
      minus OF s" -" ENDOF
   ;MATCH ;

: BINARY$ ( SPARQL:binary-op -- str )
   MATCH SPARQL:binary-op
      or OF s" ||" ENDOF
      and OF s" &&" ENDOF
      equal OF s" =" ENDOF
      not-equal OF s" !=" ENDOF
      less OF s" <" ENDOF
      less-equal OF s" <=" ENDOF
      greater OF s" >" ENDOF
      greater-equal OF s" >=" ENDOF
      add OF s" +" ENDOF
      subtract OF s" -" ENDOF
      multiply OF s" *" ENDOF
      divide OF s" /" ENDOF
   ;MATCH ;

\ NAME( DISTINCT arguments ;SEPARATOR="text" ORDER BY keys )
: AGGREGATE+ ( str bool SPARQL:cursor<SPARQL:expression> str
      SPARQL:cursor<SPARQL:order> ^VEC:vector<u8> -- )
   {: x:str d:bool as sep:str keys out:^ :}
   x out VEC:APPEND  s" (" out VEC:APPEND
   d if s"  DISTINCT" out VEC:APPEND then
   as out EXPRESSIONS+  s\"  ;SEPARATOR=\"" out VEC:APPEND
   sep out VEC:APPEND  s\" \" ORDER BY" out VEC:APPEND  keys out ORDERS+
   s"  )" out VEC:APPEND ;

: EXPRESSION-OF+ ( SPARQL:query-part<SPARQL:expression> ^VEC:vector<u8> -- )
   {: e out:^ :}
   e 5 REJECT-AT SPARQL:EXPRESSION-VIEW MATCH SPARQL:expression-view
      var-ref OF {: k:n x:str :} s" ?" k x out NAMED+ ENDOF
      term OF out TERM+ ENDOF
      call OF {: x:str as :} x out VEC:APPEND  as out ARGUMENTS+ ENDOF
      function OF {: x:str as :}
         s" " x out IRI+  as out ARGUMENTS+ ENDOF
      aggregate OF out AGGREGATE+ ENDOF
      exists OF {: negated:bool g :}
         negated if s" NOT " out VEC:APPEND then
         s" EXISTS" g out KEYWORD+ ENDOF
      unary OF {: op v :} op UNARY$ out VEC:APPEND  v out EXPRESSION+ ENDOF
      binary OF {: op l r :}
         s" (" out VEC:APPEND  l out EXPRESSION+  s"  " out VEC:APPEND
         op BINARY$ out VEC:APPEND  s"  " out VEC:APPEND  r out EXPRESSION+
         s" )" out VEC:APPEND ENDOF
      in OF {: negated:bool v ms :}
         s" (" out VEC:APPEND  v out EXPRESSION+
         negated if s"  NOT" out VEC:APPEND then
         s"  IN " out VEC:APPEND  ms out ARGUMENTS+  s" )" out VEC:APPEND ENDOF
   ;MATCH ;

: MODIFIER+ ( SPARQL:query-part<SPARQL:modifier> ^VEC:vector<u8> -- )
   {: m out:^ :}
   m 9 REJECT-AT SPARQL:MODIFIER-VIEW MATCH SPARQL:modifier-view
      group-by OF s" GROUP BY" out VEC:APPEND  out ALIASES+ ENDOF
      having OF s" HAVING" out VEC:APPEND  out EXPRESSIONS+ ENDOF
      order-by OF s" ORDER BY " out VEC:APPEND  out ORDER+ ENDOF
      limit OF s" LIMIT " swap out TEXT-N+ ENDOF
      offset OF s" OFFSET " swap out TEXT-N+ ENDOF
   ;MATCH ;

: MODIFIERS+ ( SPARQL:cursor<SPARQL:modifier> ^VEC:vector<u8> -- )
   {: c out:^ :}
   c SPARQL:NEXT MATCH SPARQL:step
      end OF ENDOF
      more OF {: m rest :}
         s"  " out VEC:APPEND  m out MODIFIER+  rest out RECURSE ENDOF
   ;MATCH ;

: FLAGS+ ( bool bool ^VEC:vector<u8> -- )
   {: d:bool g:bool out:^ :}
   d if s"  DISTINCT" out VEC:APPEND then
   g if s"  GROUPED" out VEC:APPEND then ;

\ WHERE, the modifiers and a trailing VALUES.
: BODY+ ( SPARQL:query-part<SPARQL:pattern> SPARQL:cursor<SPARQL:modifier>
      option<SPARQL:query-part<SPARQL:pattern>> ^VEC:vector<u8> -- )
   {: w ms vs out:^ :}
   s"  WHERE" w out KEYWORD+  ms out MODIFIERS+
   vs MATCH option
      none OF ENDOF
      some OF s"  TRAILING" swap out KEYWORD+ ENDOF
   ;MATCH ;

: QUERY+ ( SPARQL:query-part<SPARQL:query> ^VEC:vector<u8> -- )
   {: q out:^ :}
   q 1 REJECT-AT SPARQL:QUERY-VIEW MATCH SPARQL:query-view
      select OF {: d:bool g:bool ns ps w ms vs :}
         s" SELECT" out VEC:APPEND  d g out FLAGS+  ns out VARS+
         s"  AS" out VEC:APPEND  ps out ALIASES+  w ms vs out BODY+ ENDOF
      ask OF {: g:bool w ms vs :}
         s" ASK" out VEC:APPEND  false g out FLAGS+  w ms vs out BODY+
      ENDOF
   ;MATCH ;

: PATTERN-OF+ ( SPARQL:query-part<SPARQL:pattern> ^VEC:vector<u8> -- )
   {: p out:^ :}
   p 2 REJECT-AT SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      group OF
         s" {" out VEC:APPEND  out PATTERNS+  s"  }" out VEC:APPEND ENDOF
      triple OF out TRIPLE+ ENDOF
      collection OF out COLLECTION+ ENDOF
      optional OF s" OPTIONAL" swap out KEYWORD+ ENDOF
      union OF {: l r :}
         l out PATTERN+  s"  UNION" r out KEYWORD+ ENDOF
      minus OF s" MINUS" swap out KEYWORD+ ENDOF
      graph OF {: g x :}
         s" GRAPH " out VEC:APPEND  g out TERM+  s" " x out KEYWORD+ ENDOF
      filter OF s" FILTER " out VEC:APPEND  out EXPRESSION+ ENDOF
      bind OF {: v x :}
         s" BIND(" out VEC:APPEND  v out EXPRESSION+  s"  AS " out VEC:APPEND
         x out VAR+  s" )" out VEC:APPEND ENDOF
      values OF out VALUES+ ENDOF
      subquery OF
         s" (" out VEC:APPEND  out QUERY+  s" )" out VEC:APPEND ENDOF
   ;MATCH ;

: VIEW-INSTALL ( -- )
   [: PATH-OF+ ;] is PATH+  [: PATTERN-OF+ ;] is PATTERN+
   [: EXPRESSION-OF+ ;] is EXPRESSION+ ;

VIEW-INSTALL

\ Writes the query as the view shows it, then # and its highest variable
\ ordinal; the walk maps no byte.
: WALK ( ^SPARQL:query ^VEC:vector<u8> -- )
   {: q:^ out:^ :}
   q SPARQL:PEAK {: was:n :}
   q SPARQL:QUERY-ROOT {: root n:n :}
   root out QUERY+  s"  #" n out TEXT-N+
   q SPARQL:PEAK was T= ;

\ The query's walk.
: VIEW-OF ( str ^ALLOC:allocator -- str )
   {: text:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   text sql [: drop ;] [: out WALK ;] SPARQL:PARSE TTRUE
   out VEC:BYTES ;

\ The label, then whether the query's walk is the text.
: VIEWS ( str str str ^ALLOC:allocator -- )
   {: label:str query:str want:str al:^ :}
   label T-LABEL  query al VIEW-OF want T$= ;

\ Whether the program stops with the rejection status, its record naming
\ the code.
: REJECTED? ( str str -- bool )
   {: text:str code:str :}
   REJECTION:CAPTURE
   text TEST-EVAL:RC 70 =  REJECTION:BUFFER$ code STR:CONTAINS? and
   REJECTION:BUFFER-OFF ;

: TEST-VIEW-TYPES ( -- )
   s" a term part given to PATH-VIEW is rejected" T-LABEL
   s" : VIEW-BAD-PATH ( SPARQL:query-part<SPARQL:rdf-term> -- SPARQL:path-view ) SPARQL:PATH-VIEW ;"
   s" E-MISMATCH" REJECTED? TTRUE
   s" a MATCH on a pattern's view missing an arm is rejected" T-LABEL
   s" : VIEW-BAD-ARMS ( SPARQL:pattern-view -- ) MATCH SPARQL:pattern-view group OF drop ENDOF ;MATCH ;"
   s" E-MATCH-NONEXHAUSTIVE" REJECTED? TTRUE ;

: TEST-VIEW ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" the view holds a triple's further objects"
   s" SELECT ?s WHERE { ?s <urn:p> <urn:a>, <urn:b> }"
   s" SELECT ?s#1 AS ?s#1 WHERE { (?s#1 <urn:p> <urn:a> <urn:b>) } #1"
   al VIEWS
   s" the view holds a collection; SELECT * names the expansion"
   s" SELECT * WHERE { ( ?x ) <urn:p> ?z }"
   s" SELECT ?x#1 ?z#2 AS WHERE { LIST#1 ?x#1 TAIL#0 (_:#1 <urn:p> ?z#2) } #2"
   al VIEWS
   s" a collection split by a described member continues from its tail"
   s" SELECT * WHERE { ( ?x [ <urn:q> <urn:a> ] ?y ) <urn:p> ?z }"
   s" SELECT ?x#1 ?y#2 ?z#3 AS WHERE { LIST#1 ?x#1 TAIL#2 (_:#3 <urn:q> <urn:a>) LIST#2 _:#3 ?y#2 TAIL#0 (_:#1 <urn:p> ?z#3) } #3"
   al VIEWS
   s" VALUES () { () () } holds two empty rows"
   s" SELECT * WHERE { VALUES () { () () } }"
   s" SELECT AS WHERE { VALUES ( ) { ( ) ( ) } } #0" al VIEWS
   s" a literal's language is lower case and a plain one has no datatype"
   s\" SELECT * WHERE { ?s <urn:p> \"Hi\"@EN, \"5\"^^<urn:dt>, \"plain\" }"
   s\" SELECT ?s#1 AS WHERE { (?s#1 <urn:p> \"Hi\"^^http://www.w3.org/1999/02/22-rdf-syntax-ns#langString@en \"5\"^^urn:dt@ \"plain\"^^@) } #1"
   al VIEWS
   s" an IRI's prefix and suffix join to its whole text"
   s" BASE <http://x/> PREFIX e: <q/> SELECT * WHERE { ?s <p> e:r }"
   s" SELECT ?s#1 AS WHERE { (?s#1 <http://x/p> <http://x/q/r>) } #1"
   al VIEWS
   s" a written blank node has serial 0 and [] one of 1 or more"
   s" SELECT * WHERE { _:b1 <urn:p> [] }"
   s" SELECT AS WHERE { (_:b1#0 <urn:p> _:#1) } #0" al VIEWS
   s" a variable's ordinal counts from its first use"
   s" SELECT ?b ?a WHERE { ?a <urn:p> ?b }"
   s" SELECT ?b#1 ?a#2 AS ?b#1 ?a#2 WHERE { (?a#2 <urn:p> ?b#1) } #2"
   al VIEWS
   s" the view holds each path operator"
   s" SELECT * WHERE { ?s ^<urn:a>/(<urn:b>|<urn:c>)*/<urn:d>+/<urn:e>?/!(<urn:f>|^<urn:g>) ?o }"
   s" SELECT ?s#1 ?o#2 AS WHERE { (?s#1 ((((^<urn:a>/((<urn:b>|<urn:c>))*)/(<urn:d>)+)/(<urn:e>)?)/!( <urn:f> ^<urn:g> )) ?o#2) } #2"
   al VIEWS
   s" the view holds a subquery"
   s" SELECT * WHERE { ?s <urn:p> ?o { SELECT ?s WHERE { ?s <urn:q> <urn:a> } } }"
   s" SELECT ?s#1 ?o#2 AS WHERE { (?s#1 <urn:p> ?o#2) { (SELECT ?s#1 AS ?s#1 WHERE { (?s#1 <urn:q> <urn:a>) }) } } #2"
   al VIEWS
   s" SELECT DISTINCT of a variable arrives grouped by it"
   s" SELECT DISTINCT ?a WHERE { ?a <urn:p> ?b }"
   s" SELECT GROUPED ?a#1 AS ?a#1 WHERE { (?a#1 <urn:p> ?b#2) } GROUP BY ?a#1 #2"
   al VIEWS
   s" a subquery's dropped ORDER BY COUNT keeps it grouped"
   s" SELECT ?o WHERE { { SELECT (1 AS ?o) WHERE { ?s <urn:w> ?x } ORDER BY COUNT(?x) } }"
   s\" SELECT ?o#1 AS ?o#1 WHERE { { (SELECT GROUPED ?o#1 AS (\"1\"^^http://www.w3.org/2001/XMLSchema#integer@ AS ?o#1) WHERE { (?s#2 <urn:w> ?x#3) }) } } #3"
   al VIEWS
   s" the view holds every other pattern and a trailing VALUES"
   s" ASK { ?s <urn:p> ?o OPTIONAL { ?o <urn:q> ?z } MINUS { ?s <urn:r> <urn:a> } FILTER(?o != 2) BIND(1 AS ?w) GRAPH ?g { ?s ?v ?o } { ?s <urn:a> <urn:b> } UNION { ?s <urn:b> <urn:c> } } VALUES ?s { <urn:x> UNDEF }"
   s\" ASK WHERE { (?s#1 <urn:p> ?o#2) OPTIONAL { (?o#2 <urn:q> ?z#3) } MINUS { (?s#1 <urn:r> <urn:a>) } FILTER (?o#2 != \"2\"^^http://www.w3.org/2001/XMLSchema#integer@) BIND(\"1\"^^http://www.w3.org/2001/XMLSchema#integer@ AS ?w#4) GRAPH ?g#5 { (?s#1 ?v#6 ?o#2) } { (?s#1 <urn:a> <urn:b>) } UNION { (?s#1 <urn:b> <urn:c>) } } TRAILING VALUES ( ?s#1 ) { ( <urn:x> ) ( UNDEF ) } #6"
   al VIEWS
   s" the view holds each operator of an expression"
   s" SELECT ?o WHERE { ?s <urn:p> ?o FILTER(!(?o = 1) || ?o != 2 && ?o < 3) FILTER(?o <= 4 && ?o > 5 && ?o >= 6) FILTER(-?o + +?o - ?o * ?o / 2 = 0) }"
   s\" SELECT ?o#1 AS ?o#1 WHERE { (?s#2 <urn:p> ?o#1) FILTER (!(?o#1 = \"1\"^^http://www.w3.org/2001/XMLSchema#integer@) || ((?o#1 != \"2\"^^http://www.w3.org/2001/XMLSchema#integer@) && (?o#1 < \"3\"^^http://www.w3.org/2001/XMLSchema#integer@))) FILTER (((?o#1 <= \"4\"^^http://www.w3.org/2001/XMLSchema#integer@) && (?o#1 > \"5\"^^http://www.w3.org/2001/XMLSchema#integer@)) && (?o#1 >= \"6\"^^http://www.w3.org/2001/XMLSchema#integer@)) FILTER (((-?o#1 + +?o#1) - ((?o#1 * ?o#1) / \"2\"^^http://www.w3.org/2001/XMLSchema#integer@)) = \"0\"^^http://www.w3.org/2001/XMLSchema#integer@) } #2"
   al VIEWS
   s" the view holds IN, a call, a function and EXISTS"
   s" SELECT ?o WHERE { ?s <urn:p> ?o FILTER(?o IN (1, 2) && ?o NOT IN (3)) FILTER(STRLEN(STR(?o)) > 0 && <urn:f>(?o)) FILTER(EXISTS { ?o <urn:q> ?z } && !EXISTS { ?o <urn:r> ?z }) }"
   s\" SELECT ?o#1 AS ?o#1 WHERE { (?s#2 <urn:p> ?o#1) FILTER ((?o#1 IN ( \"1\"^^http://www.w3.org/2001/XMLSchema#integer@ \"2\"^^http://www.w3.org/2001/XMLSchema#integer@ )) && (?o#1 NOT IN ( \"3\"^^http://www.w3.org/2001/XMLSchema#integer@ ))) FILTER ((STRLEN( STR( ?o#1 ) ) > \"0\"^^http://www.w3.org/2001/XMLSchema#integer@) && <urn:f>( ?o#1 )) FILTER (EXISTS { (?o#1 <urn:q> ?z#3) } && NOT EXISTS { (?o#1 <urn:r> ?z#3) }) } #3"
   al VIEWS
   s" the view holds aggregates, grouping keys and every modifier"
   s\" SELECT ?s (COUNT(DISTINCT ?o) AS ?n) (GROUP_CONCAT(?o ; SEPARATOR=\"|\" ; ORDER BY DESC(?o)) AS ?g) (COUNT(*) AS ?c) WHERE { ?s <urn:p> ?o } GROUP BY ?s (STR(?s) AS ?k) HAVING (COUNT(?o) > 1) ORDER BY DESC(?n) ?s LIMIT 5 OFFSET 2"
   s\" SELECT GROUPED ?s#1 ?n#3 ?g#4 ?c#5 AS ?s#1 (COUNT( DISTINCT ?o#2 ;SEPARATOR=\" \" ORDER BY ) AS ?n#3) (GROUP_CONCAT( ?o#2 ;SEPARATOR=\"|\" ORDER BY DESC(?o#2) ) AS ?g#4) (COUNT( ;SEPARATOR=\" \" ORDER BY ) AS ?c#5) WHERE { (?s#1 <urn:p> ?o#2) } GROUP BY ?s#1 (STR( ?s#1 ) AS ?k#6) HAVING (COUNT( ?o#2 ;SEPARATOR=\" \" ORDER BY ) > \"1\"^^http://www.w3.org/2001/XMLSchema#integer@) ORDER BY DESC(?n#3) ORDER BY ASC(?s#1) LIMIT 5 OFFSET 2 #6"
   al VIEWS ;

: RESOLVES ( ^SPARQL:query ^ALLOC:allocator str str -- )
   {: q:^ al:^ ref:str want:str :}
   q ref al SPARQL:RESOLVE-IRI TTRUE want T$= ;

: UNRESOLVED ( ^SPARQL:query ^ALLOC:allocator str -- )
   {: q:^ al:^ ref:str :}
   q ref al SPARQL:RESOLVE-IRI TFALSE drop ;

: CASE-RESOLVES ( str str bool ^SPARQL:query ^ALLOC:allocator -- )
   {: ref:str want:str ok:bool q:^ al:^ :}
   ok if q al ref want RESOLVES exit then  q al ref UNRESOLVED ;

\ The cases under the query's BASE; the parse's arena is not touched.
: BASED-RESOLVES ( ^SPARQL:query ^ALLOC:allocator -- )
   {: q:^ al:^ :}
   q SPARQL:PEAK {: was:n :}
   [: q al CASE-RESOLVES ;] IRI-CASES:BASED
   q SPARQL:PEAK was T= ;

: UNBASED-RESOLVES ( ^SPARQL:query ^ALLOC:allocator -- )
   {: q:^ al:^ :} [: q al CASE-RESOLVES ;] IRI-CASES:UNBASED ;

\ The text after BASE <base>, or alone when the base is empty.
: BASED-TEXT ( str str ^ALLOC:allocator -- str )
   {: base:str text:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   base STR:LEN 0<> if
      s" BASE <" out VEC:APPEND  base out VEC:APPEND
      s" > " out VEC:APPEND
   then
   text out VEC:APPEND out VEC:BYTES ;

: TEST-RESOLVE ( ^ARENA:arena -- )
   {: arena:^ :}  arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" RESOLVE-IRI answers each case of test/sparql/iri-cases.f" T-LABEL
   IRI-CASES:RFC-BASE s" ASK {}" al BASED-TEXT sql [: drop ;]
   [: al BASED-RESOLVES ;] SPARQL:PARSE TTRUE
   s" ASK {}" sql [: drop ;] [: al UNBASED-RESOLVES ;] SPARQL:PARSE TTRUE ;

\ The query asking for the reference written as <ref> under the base.
: WRITTEN ( str str ^ALLOC:allocator -- str )
   {: base:str ref:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s" ASK { ?s ?p <" out VEC:APPEND  ref out VEC:APPEND
   s" > }" out VEC:APPEND  base out VEC:BYTES al BASED-TEXT ;

\ The view of WRITTEN's query whose IRI resolves to the text.
: ASKED ( str ^ALLOC:allocator -- str )
   {: iri:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   s" ASK WHERE { (?s#1 ?p#2 <" out VEC:APPEND  iri out VEC:APPEND
   s" >) } #2" out VEC:APPEND out VEC:BYTES ;

\ Whether the parser's rejection is one of a written IRI's.
: IRI-REJECTION? ( str -- bool )
   {: text:str :}
   text s" expected an IRI reference," STR:CONTAINS?
   text s" expected a character an IRI holds" STR:CONTAINS? or
   text s" expected an absolute IRI," STR:CONTAINS? or ;

\ The reference written under the base parses to the case's answer, or
\ is rejected when the case has none.
: CASE-PARSES ( str str bool str ^ALLOC:allocator -- )
   {: ref:str want:str ok:bool base:str al:^ :}
   base ref al WRITTEN {: query:str :}  query T-LABEL
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   query sql [: drop ;] [: out WALK ;] SPARQL:PARSE {: parsed:bool :}
   ok if parsed TTRUE out VEC:BYTES want al ASKED T$= exit then
   parsed TFALSE sql VEC:BYTES IRI-REJECTION? TTRUE ;

: TEST-WRITTEN ( ^ARENA:arena -- )
   {: arena:^ :}  arena ARENA:ALLOCATOR {: al:^ :}
   [: IRI-CASES:RFC-BASE al CASE-PARSES ;] IRI-CASES:BASED
   [: s" " al CASE-PARSES ;] IRI-CASES:UNBASED ;

\ PARSE's answer and text when the walk rejects at the nth part of kind k.
: REJECTING ( str n n ^ALLOC:allocator -- str bool )
   {: text:str k:n nth:n al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   k REJECT-KIND !  nth REJECT-LEFT !
   text sql [: drop ;] [: out WALK ;] SPARQL:PARSE
   0 REJECT-KIND !  sql VEC:BYTES swap ;

\ PARSE's text when the walk rejects at the nth part of kind k.
: REJECTED-AT ( str n n ^ALLOC:allocator -- str ) REJECTING TFALSE ;

: THROWS-THROUGH ( ^ALLOC:allocator -- )
   {: al:^ :} al 0 [type] u8 VEC:NEW {: sql:^ :}
   s" ASK {}" sql [: drop ;] [: drop 99 throw ;] SPARQL:PARSE drop ;

: TEST-REJECT-PART ( ^ARENA:arena -- )
   {: arena:^ :}  arena ARENA:ALLOCATOR {: al:^ :}
   s" REJECT-PART at the query rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   1 1 al REJECTED-AT
   s\" 1:1: expected a part this engine runs, found `SELECT`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o ...\n    ^" T$=
   s" REJECT-PART at a pattern rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   2 1 al REJECTED-AT
   s\" 1:25: expected a part this engine runs, found `{`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS...\n                            ^" T$=
   s" REJECT-PART at a term rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   3 1 al REJECTED-AT
   s\" 1:27: expected a part this engine runs, found `?s`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?...\n                              ^" T$=
   s" REJECT-PART at a path rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   4 1 al REJECTED-AT
   s\" 1:30: expected a part this engine runs, found `<urn:p>`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) ...\n                                 ^" T$=
   s" REJECT-PART at an expression rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   5 1 al REJECTED-AT
   s\" 1:9: expected a part this engine runs, found `?o`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?...\n            ^" T$=
   s" REJECT-PART at a variable rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   6 1 al REJECTED-AT
   s\" 1:15: expected a part this engine runs, found `?x`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1)...\n                  ^" T$=
   s" REJECT-PART at an alias rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   7 1 al REJECTED-AT
   s\" 1:8: expected a part this engine runs, found `(`; remove it\n1 | SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(...\n           ^" T$=
   s" REJECT-PART at an order key rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   8 1 al REJECTED-AT
   s\" 1:97: expected a part this engine runs, found `?x`; remove it\n1 | ...IND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x\n                                               ^" T$=
   s" REJECT-PART at a modifier rejects at its place" T-LABEL
   s" SELECT (?o AS ?x) WHERE { ?s <urn:p> ?o FILTER(?o > 1) BIND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x"
   9 1 al REJECTED-AT
   s\" 1:97: expected a part this engine runs, found `?x`; remove it\n1 | ...IND(2 AS ?b) VALUES ?v { 3 } } ORDER BY ?x\n                                               ^" T$=
   s" REJECT-PART at a GROUP BY rejects at GROUP" T-LABEL
   s" SELECT ?s WHERE { ?s ?p ?o } GROUP BY ?s HAVING (COUNT(?o) > 1)"
   9 1 al REJECTED-AT
   s\" 1:30: expected a part this engine runs, found `GROUP`; remove it\n1 | SELECT ?s WHERE { ?s ?p ?o } GROUP BY ?s HAVING (COUNT(?o) > 1)\n                                 ^" T$=
   s" REJECT-PART at a HAVING rejects at HAVING" T-LABEL
   s" SELECT ?s WHERE { ?s ?p ?o } GROUP BY ?s HAVING (COUNT(?o) > 1)"
   9 2 al REJECTED-AT
   s\" 1:42: expected a part this engine runs, found `HAVING`; remove it\n1 | SELECT ?s WHERE { ?s ?p ?o } GROUP BY ?s HAVING (COUNT(?o) > 1)\n                                             ^" T$=
   s" a throw from PARSE's second quotation passes through" T-LABEL
   [: al THROWS-THROUGH ;] catch 99 T= ;

\ Compiles the query on the store and keys text into a and b, each
\ parameter onto pa and pb, walking it between where walk says.
: TWICE ( ^SPARQL:query ^SPARQL:store str bool ^VEC:vector<u8>
      ^VEC:vector<PG:parameter> ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      -- )
   {: q:^ store:^ keys:str walk:bool a:^ pa:^ b:^ pb:^ :}
   q store keys a pa SPARQL:COMPILE TTRUE a EMIT-TEST-HIDDEN-CTES
   walk if q a VEC:ALLOCATOR 0 [type] u8 VEC:NEW WALK then
   q store keys b pb SPARQL:COMPILE TTRUE b EMIT-TEST-HIDDEN-CTES ;

\ The query, parsed once and compiled twice on the store, a walk between
\ where walk says, appends the same statement and parameters both times.
: SAME-TWICE ( str ^SPARQL:store str bool ^ALLOC:allocator -- )
   {: query:str store:^ keys:str walk:bool al:^ :}
   al 0 [type] u8 VEC:NEW {: sql:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}  a PARAMETERS {: pa:^ :}
   al 0 [type] u8 VEC:NEW {: b:^ :}  b PARAMETERS {: pb:^ :}
   query sql [: drop ;]
   [: store keys walk a pa b pb TWICE ;] SPARQL:PARSE TTRUE
   a VEC:COUNT 0 > TTRUE  pa VEC:COUNT 0 > TTRUE
   a VEC:BYTES b VEC:BYTES T$=  pa al RECORD-TEXTS pb al RECORD-TEXTS T$= ;

: TEST-TWICE ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/wide-store.json" file FS:READ-FILE+ TTRUE
   al 0 [type] u8 VEC:NEW {: kf:^ :}
   s" test/sparql/wide-keys.json" kf FS:READ-FILE+ TTRUE
   kf VEC:BYTES {: keys:str :}
   file VEC:BYTES arena SPARQL:READ-STORE {: store:^ :}
   s" COMPILE twice on one parsed query appends the same both times" T-LABEL
   s\" SELECT ?m ?n WHERE { ?m <sized:weight> 100 . ?m <zen:text> ?n FILTER(?n != \"a\") }"
   store keys false al SAME-TWICE
   s" COMPILE twice appends the same with a property path" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:p>/<urn:q>* ?o }" store keys false al SAME-TWICE
   s" COMPILE twice appends the same with IN" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <zen:text> ?o FILTER(?o IN (<urn:a>, <urn:b>)) }"
   store keys false al SAME-TWICE
   s" COMPILE twice appends the same with GROUP BY and COUNT" T-LABEL
   s" SELECT ?s (COUNT(?o) AS ?n) WHERE { ?s <zen:text> ?o } GROUP BY ?s"
   store keys false al SAME-TWICE
   s" COMPILE after a walk appends what it appends before it" T-LABEL
   s" SELECT ?s ?o WHERE { ?s <urn:p>/<urn:q>* ?o OPTIONAL { ?o <urn:r> ?z } }"
   store keys true al SAME-TWICE ;

\ The walk's rejection at the nth part of kind k is at place, found token.
: PLACED ( str n n str str ^ALLOC:allocator -- )
   {: text:str k:n nth:n place:str token:str al:^ :}
   al 0 [type] u8 VEC:NEW {: want:^ :}
   place want VEC:APPEND
   s" : expected a part this engine runs, found `" want VEC:APPEND
   token want VEC:APPEND  s" `" want VEC:APPEND
   text k nth al REJECTED-AT [char] ; STR:CUT drop drop
   want VEC:BYTES T$= ;

\ Each kind of part rejects at the token that makes it: a term at its
\ first, an operator at its symbol, a keyword form at its keyword and a
\ bracketed form at its opening bracket.
: TEST-REJECT-PLACES ( ^ARENA:arena -- )
   {: arena:^ :}  arena ARENA:ALLOCATOR {: al:^ :}
   s\" SELECT * WHERE { ?s <urn:p> ?o , 2 ; <urn:q>/<urn:r>|^<urn:t> ?w . ?s !(<urn:a>|^<urn:b>) ?n . ?s <urn:p>* ?m . ( ?l [ ] ) <urn:q> ?r . [ <urn:p> ?y ] <urn:q> ?z OPTIONAL { ?a ?b ?c } { ?x1 ?y1 ?z1 } UNION { ?x2 ?y2 ?z2 } MINUS { ?m1 ?n1 ?q1 } GRAPH ?g { ?d ?e ?f } FILTER(?o) BIND(1 AS ?k) VALUES (?v ?u) { (3 UNDEF) (<urn:x> \"t\"@en) } VALUES () { () } VALUES ?t { 4 } { SELECT ?w2 WHERE { ?w2 ?p3 _:b } } }"
   {: shapes:str :}
   s\" ASK { ?s ?p ?o FILTER(?o + 1 > -?w && !BOUND(?z) || ?o IN (1, 2) || ?o NOT IN (3)) FILTER NOT EXISTS { ?s ?p2 ?o2 } FILTER(<urn:fn>(?o, \"a\"@en)) FILTER(CONCAT(?o, \"b\")) }"
   {: exprs:str :}
   s\" SELECT ?s (COUNT(DISTINCT ?o) AS ?c) (GROUP_CONCAT(?o ; SEPARATOR=\"|\") AS ?g) WHERE { ?s ?p ?o } GROUP BY ?s (STR(?p) AS ?gk) HAVING (COUNT(?o) > 1) ORDER BY DESC(?c) ?s ASC(STR(?s)) LIMIT 5 OFFSET 2"
   {: mods:str :}
   s\" SELECT ?a WHERE { ?a <urn:p> \"x\"^^<urn:t> , true , -1.5 , 'y' , ?b . ?a !<urn:a> ?f . ?a <urn:r>+ ?c . ?a <urn:r>? ?d . ?a ^<urn:s> ?e FILTER(!EXISTS { ?a ?p ?o }) FILTER EXISTS { ?a ?p ?o } { ?a ?b ?c } UNION { ?a ?b ?c } UNION { ?a ?b ?c } FILTER((?a)) FILTER(+?a) } ORDER BY (?a + 1) LIMIT 1"
   {: more:str :}
   s" a pattern rejects at the token that makes it" T-LABEL
   shapes 2 6 s" 1:113" s" (" al PLACED
   shapes 2 9 s" 1:137" s" [" al PLACED
   shapes 2 13 s" 1:201" s" UNION" al PLACED
   more 2 13 s" 1:224" s" UNION" al PLACED
   shapes 2 24 s" 1:267" s" FILTER" al PLACED
   shapes 2 30 s" 1:373" s" SELECT" al PLACED
   s" a term rejects at its first token" T-LABEL
   shapes 3 3 s" 1:34" s" 2" al PLACED
   shapes 3 11 s" 1:118" s" [" al PLACED
   shapes 3 12 s" 1:113" s" (" al PLACED
   shapes 3 31 s" 1:312" s" UNDEF" al PLACED
   shapes 3 32 s" 1:320" s" <urn:x>" al PLACED
   shapes 3 33 s" 1:328" s\" \"t\"" al PLACED
   shapes 3 36 s" 1:400" s" _:b" al PLACED
   more 3 2 s" 1:30" s\" \"x\"" al PLACED
   more 3 3 s" 1:45" s" true" al PLACED
   more 3 4 s" 1:52" s" -" al PLACED
   s" a path rejects at its operator" T-LABEL
   shapes 4 2 s" 1:53" s" |" al PLACED
   shapes 4 3 s" 1:45" s" /" al PLACED
   shapes 4 6 s" 1:54" s" ^" al PLACED
   shapes 4 8 s" 1:71" s" !" al PLACED
   shapes 4 10 s" 1:81" s" ^" al PLACED
   shapes 4 12 s" 1:106" s" *" al PLACED
   more 4 6 s" 1:114" s" ?" al PLACED
   shapes 4 17 s" 1:177" s" ?b" al PLACED
   s" an expression rejects at its operator or name" T-LABEL
   exprs 5 1 s" 1:66" s" ||" al PLACED
   exprs 5 7 s" 1:28" s" 1" al PLACED
   exprs 5 8 s" 1:32" s" -" al PLACED
   exprs 5 11 s" 1:40" s" BOUND" al PLACED
   exprs 5 13 s" 1:56" s" IN" al PLACED
   exprs 5 17 s" 1:72" s" NOT" al PLACED
   exprs 5 20 s" 1:91" s" NOT" al PLACED
   exprs 5 21 s" 1:124" s" <urn:fn>" al PLACED
   mods 5 2 s" 1:12" s" COUNT" al PLACED
   more 5 2 s" 1:143" s" !" al PLACED
   more 5 3 s" 1:172" s" EXISTS" al PLACED
   s" a query, order key, modifier or row rejects at its keyword or bracket" T-LABEL
   exprs 1 1 s" 1:1" s" ASK" al PLACED
   mods 8 1 s" 1:159" s" DESC" al PLACED
   more 8 1 s" 1:279" s" (" al PLACED
   mods 9 6 s" 1:184" s" LIMIT" al PLACED
   mods 9 7 s" 1:192" s" OFFSET" al PLACED
   shapes 10 1 s" 1:309" s" (" al PLACED
   shapes 10 3 s" 1:350" s" (" al PLACED
   shapes 10 4 s" 1:367" s" 4" al PLACED ;

\ The reprint tests write each query back as SPARQL from the view alone,
\ then check that PARSE and COMPILE treat it as they treat the query.

defer PRINT-PATH ( SPARQL:query-part<SPARQL:path> ^VEC:vector<u8> -- )
defer PRINT-EXPRESSION
   ( SPARQL:query-part<SPARQL:expression> ^VEC:vector<u8> -- )
defer PRINT-PATTERN ( SPARQL:query-part<SPARQL:pattern> ^VEC:vector<u8> -- )
defer PRINT-QUERY ( SPARQL:query-part<SPARQL:query> ^VEC:vector<u8> -- )
defer PRINT-NODE ( SPARQL:query-part<SPARQL:rdf-term>
   SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )

: EACH-PART ( SPARQL:cursor<k> [ SPARQL:query-part<k> -- ] -- )
   {: c run :}
   c begin dup SPARQL:NEXT MATCH SPARQL:step
      end OF false ENDOF
      more OF {: p rest :} drop p run execute rest true ENDOF
   ;MATCH while repeat drop ;

: ESCAPE$ ( u8 -- str )
   {: b :}
   b 34 = if s\" \\\"" exit then
   b 92 = if s\" \\\\" exit then
   b 10 = if s\" \\n" exit then
   b 13 = if s\" \\r" exit then
   s" " ;

: QUOTED+ ( str ^VEC:vector<u8> -- )
   {: x:str out:^ :}
   s\" \"" out VEC:APPEND
   x STR:LEN 0 ?do
      x STR:DATA i + c@ {: b :}  b ESCAPE$ {: e:str :}
      e STR:LEN 0<> if e out VEC:APPEND else b out VEC:PUSH c! then
   loop
   s\" \"" out VEC:APPEND ;

: TYPED+ ( str str str ^VEC:vector<u8> -- )
   {: x:str d:str l:str out:^ :}
   x out QUOTED+
   l STR:LEN 0<> if s" @" out VEC:APPEND  l out VEC:APPEND exit then
   d STR:LEN 0= if exit then
   s" ^^" out VEC:APPEND  s" " d out IRI+ ;

: VAR-NAME+ ( str ^VEC:vector<u8> -- )
   {: x:str out:^ :}
   s" ?" out VEC:APPEND  x out VEC:APPEND ;

\ A term outside a triple; a blank made for [ ] cannot stand there.
: PRINT-TERM ( SPARQL:query-part<SPARQL:rdf-term> ^VEC:vector<u8> -- )
   {: t out:^ :}
   t SPARQL:RDF-TERM-VIEW MATCH SPARQL:rdf-term-view
      iri OF out IRI+ ENDOF
      literal OF out TYPED+ ENDOF
      var-ref OF {: k:n x:str :} x out VAR-NAME+ ENDOF
      blank OF {: k:n x:str :} s" _:" out VEC:APPEND  x out VEC:APPEND ENDOF
      undef OF s" UNDEF" out VEC:APPEND ENDOF
   ;MATCH ;

: PRINT-VAR ( SPARQL:query-part<SPARQL:var> ^VEC:vector<u8> -- )
   {: v out:^ :}
   v SPARQL:VAR-VIEW {: k:n x:str :} x out VAR-NAME+ ;

\ (left op right)
: PATH-PAIR+ ( SPARQL:query-part<SPARQL:path>
      SPARQL:query-part<SPARQL:path> str ^VEC:vector<u8> -- )
   {: l r op:str out:^ :}
   s" (" out VEC:APPEND  l out PRINT-PATH  op out VEC:APPEND
   r out PRINT-PATH  s" )" out VEC:APPEND ;

\ (path)op
: PATH-AFTER+ ( SPARQL:query-part<SPARQL:path> str ^VEC:vector<u8> -- )
   {: p op:str out:^ :}
   s" (" out VEC:APPEND  p out PRINT-PATH  s" )" out VEC:APPEND
   op out VEC:APPEND ;

\ A member of !( ), where an inverse takes no parentheses.
: NEGATED+ ( SPARQL:query-part<SPARQL:path> ^VEC:vector<u8> -- )
   {: p out:^ :}
   p SPARQL:PATH-VIEW MATCH SPARQL:path-view
      iri OF out IRI+ ENDOF
      inverse OF s" ^" out VEC:APPEND  out PRINT-PATH ENDOF
      var-ref OF drop drop p out PRINT-PATH ENDOF
      sequence OF drop drop p out PRINT-PATH ENDOF
      alternative OF drop drop p out PRINT-PATH ENDOF
      zero-or-more OF drop p out PRINT-PATH ENDOF
      one-or-more OF drop p out PRINT-PATH ENDOF
      zero-or-one OF drop p out PRINT-PATH ENDOF
      negated OF drop p out PRINT-PATH ENDOF
   ;MATCH ;

: PATH-PRINT ( SPARQL:query-part<SPARQL:path> ^VEC:vector<u8> -- )
   {: p out:^ :}
   p SPARQL:PATH-VIEW MATCH SPARQL:path-view
      iri OF out IRI+ ENDOF
      var-ref OF {: k:n x:str :} x out VAR-NAME+ ENDOF
      inverse OF s" ^" out VEC:APPEND  s" " out PATH-AFTER+ ENDOF
      sequence OF s" /" out PATH-PAIR+ ENDOF
      alternative OF s" |" out PATH-PAIR+ ENDOF
      zero-or-more OF s" *" out PATH-AFTER+ ENDOF
      one-or-more OF s" +" out PATH-AFTER+ ENDOF
      zero-or-one OF s" ?" out PATH-AFTER+ ENDOF
      negated OF {: ms :}
         out VEC:COUNT {: start:n :}  s" !(" out VEC:APPEND
         ms [: out VEC:COUNT start 2 + > if s" |" out VEC:APPEND then
            out NEGATED+ ;] EACH-PART
         s" )" out VEC:APPEND ENDOF
   ;MATCH ;

: COMMAS+ ( SPARQL:cursor<SPARQL:expression> ^VEC:vector<u8> -- )
   {: c out:^ :}
   out VEC:COUNT {: start:n :}
   c [: out VEC:COUNT start > if s" , " out VEC:APPEND then
      out PRINT-EXPRESSION ;] EACH-PART ;

: ARGS+ ( SPARQL:cursor<SPARQL:expression> ^VEC:vector<u8> -- )
   {: c out:^ :}
   s" (" out VEC:APPEND  c out COMMAS+  s" )" out VEC:APPEND ;

: PRINT-ORDER ( SPARQL:query-part<SPARQL:order> ^VEC:vector<u8> -- )
   {: k out:^ :}
   k SPARQL:ORDER-VIEW {: e desc:bool :}
   desc if s" DESC(" else s" ASC(" then out VEC:APPEND
   e out PRINT-EXPRESSION  s" )" out VEC:APPEND ;

\ ; ORDER BY keys, or nothing for no keys.
: ORDER-KEYS+ ( SPARQL:cursor<SPARQL:order> ^VEC:vector<u8> -- )
   {: keys out:^ :}
   out VEC:COUNT {: before:n :}
   s"  ; ORDER BY" out VEC:APPEND  out VEC:COUNT {: after:n :}
   keys [: s"  " out VEC:APPEND  out PRINT-ORDER ;] EACH-PART
   out VEC:COUNT after = if out before VEC:RESIZE-N then ;

\ * stands for no arguments; only GROUP_CONCAT takes a SEPARATOR.
: AGGREGATE-OF ( str bool SPARQL:cursor<SPARQL:expression> str
      SPARQL:cursor<SPARQL:order> ^VEC:vector<u8> -- )
   {: x:str d:bool as sep:str keys out:^ :}
   x out VEC:APPEND  s" (" out VEC:APPEND
   d if s" DISTINCT " out VEC:APPEND then
   out VEC:COUNT {: start:n :}  as out COMMAS+
   out VEC:COUNT start = if s" *" out VEC:APPEND then
   x s" GROUP_CONCAT" STR:=CI if
      s"  ; SEPARATOR=" out VEC:APPEND  sep out QUOTED+ then
   keys out ORDER-KEYS+  s" )" out VEC:APPEND ;

: EXPRESSION-PRINT
      ( SPARQL:query-part<SPARQL:expression> ^VEC:vector<u8> -- )
   {: e out:^ :}
   e SPARQL:EXPRESSION-VIEW MATCH SPARQL:expression-view
      var-ref OF {: k:n x:str :} x out VAR-NAME+ ENDOF
      term OF out PRINT-TERM ENDOF
      call OF {: x:str as :} x out VEC:APPEND  as out ARGS+ ENDOF
      function OF {: x:str as :} s" " x out IRI+  as out ARGS+ ENDOF
      aggregate OF out AGGREGATE-OF ENDOF
      exists OF {: negated:bool g :}
         negated if s" NOT " out VEC:APPEND then
         s" EXISTS " out VEC:APPEND  g out PRINT-PATTERN ENDOF
      unary OF {: op v :}
         s" (" out VEC:APPEND  op UNARY$ out VEC:APPEND  s"  " out VEC:APPEND
         v out PRINT-EXPRESSION  s" )" out VEC:APPEND ENDOF
      binary OF {: op l r :}
         s" (" out VEC:APPEND  l out PRINT-EXPRESSION  s"  " out VEC:APPEND
         op BINARY$ out VEC:APPEND  s"  " out VEC:APPEND
         r out PRINT-EXPRESSION  s" )" out VEC:APPEND ENDOF
      in OF {: negated:bool v ms :}
         s" (" out VEC:APPEND  v out PRINT-EXPRESSION
         negated if s"  NOT" out VEC:APPEND then
         s"  IN " out VEC:APPEND  ms out ARGS+  s" )" out VEC:APPEND ENDOF
   ;MATCH ;

\ A group's blanks made for [ ] or ( ), by serial: written as an object
\ or a list member, a triple's subject, a list's head, a list that
\ continues another, already written.
1 constant B-USED  2 constant B-SUBJECT  4 constant B-HEAD
8 constant B-REST  16 constant B-DONE

: FLAGS-AT ( ^VEC:vector<n> n -- ^n )
   {: fs:^ k:n :}
   fs VEC:COUNT k <= if fs k 1+ VEC:RESIZE-N then
   fs k VEC:AT ;

: FLAG? ( ^VEC:vector<n> n n -- bool )
   {: fs:^ k:n f:n :} fs k FLAGS-AT @ f and 0<> ;

: FLAG! ( ^VEC:vector<n> n n -- )
   {: fs:^ k:n f:n :} fs k FLAGS-AT {: at:^ :} at @ f or at ! ;

\ A blank's serial when it was made for [ ] or ( ), else 0.
: SERIAL ( SPARQL:query-part<SPARQL:rdf-term> -- n )
   SPARQL:RDF-TERM-VIEW MATCH SPARQL:rdf-term-view
      iri OF drop drop 0 ENDOF
      literal OF drop drop drop 0 ENDOF
      var-ref OF drop drop 0 ENDOF
      blank OF drop ENDOF
      undef OF 0 ENDOF
   ;MATCH ;

: MARK-USED ( SPARQL:query-part<SPARQL:rdf-term> ^VEC:vector<n> -- )
   {: t fs:^ :}
   t SERIAL {: k:n :}  k 0<> if fs k B-USED FLAG! then ;

: MARK-MEMBER ( SPARQL:query-part<SPARQL:pattern> ^VEC:vector<n> -- )
   {: p fs:^ :}
   p SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      triple OF {: s v o more :}
         s SERIAL {: k:n :}  k 0<> if fs k B-SUBJECT FLAG! then
         o fs MARK-USED  more [: fs MARK-USED ;] EACH-PART ENDOF
      collection OF {: head:n ms tail:n :}
         fs head B-HEAD FLAG!  tail 0<> if fs tail B-REST FLAG! then
         ms [: fs MARK-USED ;] EACH-PART ENDOF
      group OF drop ENDOF  optional OF drop ENDOF
      union OF drop drop ENDOF  minus OF drop ENDOF
      graph OF drop drop ENDOF  filter OF drop ENDOF
      bind OF drop drop ENDOF  values OF drop drop ENDOF
      subquery OF drop ENDOF
   ;MATCH ;

: OBJECTS+ ( SPARQL:query-part<SPARQL:path>
      SPARQL:query-part<SPARQL:rdf-term> SPARQL:cursor<SPARQL:rdf-term>
      SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: v o more g fs:^ out:^ :}
   s"  " out VEC:APPEND  v out PRINT-PATH  s"  " out VEC:APPEND
   o g fs out PRINT-NODE
   more [: s" , " out VEC:APPEND  g fs out PRINT-NODE ;] EACH-PART ;

\ The verb and objects of the part when it is a triple whose subject is
\ blank k, after a semicolon unless out has not grown past start.
: PROPERTY+ ( SPARQL:query-part<SPARQL:pattern> n n
      SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: p k:n start:n g fs:^ out:^ :}
   p SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      triple OF {: s v o more :}
         s SERIAL k = if
            out VEC:COUNT start > if s"  ;" out VEC:APPEND then
            v o more g fs out OBJECTS+
         then ENDOF
      collection OF drop drop drop ENDOF
      group OF drop ENDOF  optional OF drop ENDOF
      union OF drop drop ENDOF  minus OF drop ENDOF
      graph OF drop drop ENDOF  filter OF drop ENDOF
      bind OF drop drop ENDOF  values OF drop drop ENDOF
      subquery OF drop ENDOF
   ;MATCH ;

: PROPERTIES+ ( n SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n>
      ^VEC:vector<u8> -- )
   {: k:n g fs:^ out:^ :}
   out VEC:COUNT {: start:n :}
   g [: k start g fs out PROPERTY+ ;] EACH-PART ;

\ The members of the part when it is the list from head at, which then
\ moves to the list continuing it.
: LIST-PART ( SPARQL:query-part<SPARQL:pattern> ^n
      SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: p at:^ g fs:^ out:^ :}
   p SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      collection OF {: head:n ms tail:n :}
         head at @ = if
            ms [: s"  " out VEC:APPEND  g fs out PRINT-NODE ;] EACH-PART
            tail at !
         then ENDOF
      triple OF drop drop drop drop ENDOF
      group OF drop ENDOF  optional OF drop ENDOF
      union OF drop drop ENDOF  minus OF drop ENDOF
      graph OF drop drop ENDOF  filter OF drop ENDOF
      bind OF drop drop ENDOF  values OF drop drop ENDOF
      subquery OF drop ENDOF
   ;MATCH ;

\ ( members ) of the list from head k and of the lists continuing it.
: PRINT-LIST ( n SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n>
      ^VEC:vector<u8> -- )
   {: k:n g fs:^ out:^ :}
   out VEC:ALLOCATOR [type] n ALLOC:NEW {: at:^ :}  k at !
   s" (" out VEC:APPEND
   g [: at g fs out LIST-PART ;] EACH-PART
   s"  )" out VEC:APPEND ;

\ A blank made for ( ) or [ ] is written out where it stands.
: NODE-PRINT ( SPARQL:query-part<SPARQL:rdf-term>
      SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: t g fs:^ out:^ :}
   t SERIAL {: k:n :}
   k 0= if t out PRINT-TERM exit then
   fs k B-HEAD FLAG? if k g fs out PRINT-LIST exit then
   fs k B-SUBJECT FLAG? 0= if s" []" out VEC:APPEND exit then
   s" [" out VEC:APPEND  k g fs out PROPERTIES+  s"  ]" out VEC:APPEND ;

\ A triple whose subject is a blank made for [ ] or ( ) is written with
\ the others of that subject, where the blank stands.
: TRIPLE-MEMBER ( SPARQL:query-part<SPARQL:rdf-term>
      SPARQL:query-part<SPARQL:path> SPARQL:query-part<SPARQL:rdf-term>
      SPARQL:cursor<SPARQL:rdf-term> SPARQL:cursor<SPARQL:pattern>
      ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: s v o more g fs:^ out:^ :}
   s SERIAL {: k:n :}
   k 0= if
      s"  " out VEC:APPEND  s out PRINT-TERM  v o more g fs out OBJECTS+
      s"  ." out VEC:APPEND exit
   then
   fs k B-USED B-DONE or FLAG? if exit then
   fs k B-DONE FLAG!  s"  " out VEC:APPEND
   fs k B-HEAD FLAG? if k g fs out PRINT-LIST else s" []" out VEC:APPEND then
   k g fs out PROPERTIES+  s"  ." out VEC:APPEND ;

\ A list alone, unless a term or triple writes it or it continues one.
: LIST-MEMBER ( n SPARQL:cursor<SPARQL:rdf-term> n
      SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: head:n ms tail:n g fs:^ out:^ :}
   fs head B-USED B-SUBJECT or B-REST or FLAG? if exit then
   s"  " out VEC:APPEND  head g fs out PRINT-LIST  s"  ." out VEC:APPEND ;

: OTHER+ ( SPARQL:query-part<SPARQL:pattern> ^VEC:vector<u8> -- )
   {: p out:^ :}
   s"  " out VEC:APPEND  p out PRINT-PATTERN ;

: PRINT-MEMBER ( SPARQL:query-part<SPARQL:pattern>
      SPARQL:cursor<SPARQL:pattern> ^VEC:vector<n> ^VEC:vector<u8> -- )
   {: p g fs:^ out:^ :}
   p SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      triple OF g fs out TRIPLE-MEMBER ENDOF
      collection OF g fs out LIST-MEMBER ENDOF
      group OF drop p out OTHER+ ENDOF
      optional OF drop p out OTHER+ ENDOF
      union OF drop drop p out OTHER+ ENDOF
      minus OF drop p out OTHER+ ENDOF
      graph OF drop drop p out OTHER+ ENDOF
      filter OF drop p out OTHER+ ENDOF
      bind OF drop drop p out OTHER+ ENDOF
      values OF drop drop p out OTHER+ ENDOF
      subquery OF drop p out OTHER+ ENDOF
   ;MATCH ;

: GROUP-OF ( SPARQL:cursor<SPARQL:pattern> ^VEC:vector<u8> -- )
   {: g out:^ :}
   out VEC:ALLOCATOR 0 [type] n VEC:NEW {: fs:^ :}
   g [: fs MARK-MEMBER ;] EACH-PART
   s" {" out VEC:APPEND  g [: g fs out PRINT-MEMBER ;] EACH-PART
   s"  }" out VEC:APPEND ;

: ROW+ ( SPARQL:query-part<SPARQL:row> ^VEC:vector<u8> -- )
   {: r out:^ :}
   s"  (" out VEC:APPEND
   r SPARQL:ROW-VIEW [: s"  " out VEC:APPEND  out PRINT-TERM ;] EACH-PART
   s"  )" out VEC:APPEND ;

: VALUES-OF ( SPARQL:cursor<SPARQL:var> SPARQL:cursor<SPARQL:row>
      ^VEC:vector<u8> -- )
   {: vs rs out:^ :}
   s" VALUES (" out VEC:APPEND
   vs [: s"  " out VEC:APPEND  out PRINT-VAR ;] EACH-PART
   s"  ) {" out VEC:APPEND  rs [: out ROW+ ;] EACH-PART
   s"  }" out VEC:APPEND ;

\ A triple or list stands only in a group, which writes it.
: PATTERN-PRINT ( SPARQL:query-part<SPARQL:pattern> ^VEC:vector<u8> -- )
   {: p out:^ :}
   p SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      group OF out GROUP-OF ENDOF
      triple OF drop drop drop drop ENDOF
      collection OF drop drop drop ENDOF
      optional OF s" OPTIONAL " out VEC:APPEND  out PRINT-PATTERN ENDOF
      union OF {: l r :}
         l out PRINT-PATTERN  s"  UNION " out VEC:APPEND
         r out PRINT-PATTERN ENDOF
      minus OF s" MINUS " out VEC:APPEND  out PRINT-PATTERN ENDOF
      graph OF {: x g :}
         s" GRAPH " out VEC:APPEND  x out PRINT-TERM  s"  " out VEC:APPEND
         g out PRINT-PATTERN ENDOF
      filter OF
         s" FILTER(" out VEC:APPEND  out PRINT-EXPRESSION
         s" )" out VEC:APPEND ENDOF
      bind OF {: v x :}
         s" BIND(" out VEC:APPEND  v out PRINT-EXPRESSION
         s"  AS " out VEC:APPEND  x out PRINT-VAR  s" )" out VEC:APPEND ENDOF
      values OF out VALUES-OF ENDOF
      subquery OF out PRINT-QUERY ENDOF
   ;MATCH ;

: PRINT-ALIAS ( SPARQL:query-part<SPARQL:alias> ^VEC:vector<u8> -- )
   {: a out:^ :}
   a SPARQL:ALIAS-VIEW MATCH option
      none OF out PRINT-EXPRESSION ENDOF
      some OF {: e v :}
         s" (" out VEC:APPEND  e out PRINT-EXPRESSION  s"  AS " out VEC:APPEND
         v out PRINT-VAR  s" )" out VEC:APPEND ENDOF
   ;MATCH ;

\ The aliases, * for none.
: PROJECTION+ ( SPARQL:cursor<SPARQL:alias> ^VEC:vector<u8> -- )
   {: ps out:^ :}
   out VEC:COUNT {: start:n :}
   ps [: s"  " out VEC:APPEND  out PRINT-ALIAS ;] EACH-PART
   out VEC:COUNT start = if s"  *" out VEC:APPEND then ;

\ The modifier, with one ORDER BY before a run of order keys; ordered
\ says whether the one before was an order key.
: MODIFIER-OF ( SPARQL:query-part<SPARQL:modifier> ^bool ^VEC:vector<u8>
      -- )
   {: m ordered:^ out:^ :}
   m SPARQL:MODIFIER-VIEW MATCH SPARQL:modifier-view
      group-by OF s"  GROUP BY" out VEC:APPEND
         [: s"  " out VEC:APPEND  out PRINT-ALIAS ;] EACH-PART false ENDOF
      having OF s"  HAVING" out VEC:APPEND
         [: s"  (" out VEC:APPEND  out PRINT-EXPRESSION
            s" )" out VEC:APPEND ;] EACH-PART false ENDOF
      order-by OF
         ordered @ 0= if s"  ORDER BY" out VEC:APPEND then
         s"  " out VEC:APPEND  out PRINT-ORDER true ENDOF
      limit OF s"  LIMIT " out VEC:APPEND  FMT:INT$ out VEC:APPEND
         false ENDOF
      offset OF s"  OFFSET " out VEC:APPEND  FMT:INT$ out VEC:APPEND
         false ENDOF
   ;MATCH ordered ! ;

\ WHERE, the modifiers and a trailing VALUES.
: WHERE+ ( SPARQL:query-part<SPARQL:pattern> SPARQL:cursor<SPARQL:modifier>
      option<SPARQL:query-part<SPARQL:pattern>> ^VEC:vector<u8> -- )
   {: w ms vs out:^ :}
   s"  WHERE " out VEC:APPEND  w out PRINT-PATTERN
   out VEC:ALLOCATOR [type] bool ALLOC:NEW {: ordered:^ :}  false ordered !
   ms [: ordered out MODIFIER-OF ;] EACH-PART
   vs MATCH option
      none OF ENDOF
      some OF s"  " out VEC:APPEND  out PRINT-PATTERN ENDOF
   ;MATCH ;

: QUERY-PRINT ( SPARQL:query-part<SPARQL:query> ^VEC:vector<u8> -- )
   {: q out:^ :}
   q SPARQL:QUERY-VIEW MATCH SPARQL:query-view
      select OF {: d:bool g:bool ns ps w ms vs :}
         s" SELECT" out VEC:APPEND  d if s"  DISTINCT" out VEC:APPEND then
         ps out PROJECTION+  w ms vs out WHERE+ ENDOF
      ask OF {: g:bool w ms vs :}
         s" ASK" out VEC:APPEND  w ms vs out WHERE+ ENDOF
   ;MATCH ;

: PRINT-INSTALL ( -- )
   [: PATH-PRINT ;] is PRINT-PATH
   [: EXPRESSION-PRINT ;] is PRINT-EXPRESSION
   [: PATTERN-PRINT ;] is PRINT-PATTERN  [: QUERY-PRINT ;] is PRINT-QUERY
   [: NODE-PRINT ;] is PRINT-NODE ;

PRINT-INSTALL

\ The empty reference resolves to the query's base.
: BASE+ ( ^SPARQL:query ^VEC:vector<u8> -- )
   {: q:^ out:^ :}
   q s" " out VEC:ALLOCATOR SPARQL:RESOLVE-IRI {: base:str ok:bool :}
   ok 0= if exit then
   s" BASE " out VEC:APPEND  s" " base out IRI+  s"  " out VEC:APPEND ;

\ Whether PARSE accepted the text: then COMPILE's SQL or rejection in
\ sql, its parameters in pa and the text written back from the view in
\ re, with whether COMPILE accepted it.
: ACCEPTS ( str ^SPARQL:store ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      ^VEC:vector<u8> -- bool bool )
   {: text:str store:^ sql:^ pa:^ re:^ :}
   sql VEC:ALLOCATOR [type] bool ALLOC:NEW {: ok:^ :}  false ok !
   text sql [: drop ;]
   [: dup re BASE+  dup SPARQL:QUERY-ROOT drop re PRINT-QUERY
      store s" {}" sql pa SPARQL:COMPILE ok ! ;] SPARQL:PARSE
   ok @ ;

: DIGIT? ( u8 -- bool ) {: b :} b [char] 0 >= b [char] 9 <= and ;

: NAME-BYTE? ( u8 -- bool )
   {: b :}
   b DIGIT?  b [char] _ = or
   b [char] a >= b [char] z <= and or  b [char] A >= b [char] Z <= and or ;

: DIGITS-END ( str n -- n )
   {: t:str p:n :}
   p begin
      dup t STR:LEN < if dup t STR:DATA + c@ DIGIT? else false then
   while 1+ repeat ;

: DIGITS-VALUE ( str n n -- n )
   {: t:str p:n q:n :}
   0  q p ?do 10 * t STR:DATA i + c@ [char] 0 - + loop ;

\ Whether COMPILE writes a node's number after the letter in a name.
: NUMBERED? ( u8 -- bool )
   {: b :}
   b [char] c =  b [char] f = or  b [char] k = or  b [char] o = or ;

\ The end of a name of such a letter and digits starting at p, else p.
: NUMBERED-END ( str n -- n )
   {: t:str p:n :}
   p 0 > if t STR:DATA p + 1- c@ NAME-BYTE? if p exit then then
   t STR:DATA p + c@ {: b :}
   b NUMBERED? 0= if p exit then
   t p 1+ DIGITS-END {: q:n :}
   q p 1+ = if p exit then
   q t STR:LEN < if t STR:DATA q + c@ NAME-BYTE? if p exit then then
   q ;

\ k's place in seen, counting from 1, appended when new.
: SEEN-AT ( ^VEC:vector<n> n -- n )
   {: seen:^ k:n :}
   seen VEC:COUNT 0 ?do
      seen i VEC:AT @ k = if i 1+ unloop exit then
   loop
   k seen VEC:PUSH !  seen VEC:COUNT ;

\ The statement with each such name numbered by first appearance: the
\ view hides node numbers, which a PREFIX or BASE shifts.
: RENUMBERED ( str ^ALLOC:allocator -- str )
   {: t:str al:^ :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   al 0 [type] n VEC:NEW {: seen:^ :}
   0 begin dup t STR:LEN < while
      {: p:n :} t p NUMBERED-END {: q:n :}
      q p = if t STR:DATA p + c@ out VEC:PUSH c! p 1+
      else
         t STR:DATA p + c@ {: b :}  b out VEC:PUSH c!
         s" #" out VEC:APPEND
         seen t p 1+ q DIGITS-VALUE 256 * b + SEEN-AT
         FMT:INT$ out VEC:APPEND  q
      then
   repeat drop
   out VEC:BYTES ;

\ The offset of t in s, s's length where it holds none.
: OFFSET-OF ( str str -- n )
   {: s:str t:str :}
   s t STR:FIND-SUB MATCH option
      none OF s STR:LEN ENDOF
      some OF IDX>N ENDOF
   ;MATCH ;

: SUFFIX ( str n -- str ) {: s:str i:n :} s i s STR:LEN i - STR:SLICE ;

\ The length of the found token opening s, up to its `; `: a quoted
\ token ends at a backtick.
: FOUND-LEN ( str -- n )
   {: s:str :}
   s s" `" STR:STARTS-WITH? 0= if s s" ; " OFFSET-OF exit then
   s 1 SUFFIX s" `; " OFFSET-OF 2 + ;

\ A rejection's `expected X; FIX`: its first line without the place and
\ the found token, which a reprint's layout moves.
: EXPECTED-FIX ( str ^ALLOC:allocator -- str )
   {: text:str al:^ :}
   text 10 STR:CUT drop drop {: line:str :}
   line s" : " OFFSET-OF 2 + {: x:n :}
   line s" , found " OFFSET-OF {: f:n :}
   line f 8 + SUFFIX FOUND-LEN f 8 + + {: k:n :}
   al 0 [type] u8 VEC:NEW {: out:^ :}
   line x f x - STR:SLICE out VEC:APPEND  line k SUFFIX out VEC:APPEND
   out VEC:BYTES ;

\ A query PARSE accepts, written back from its view, compiles on the
\ store to the same statement and parameters, or both are rejected with
\ the same expected and fix texts.
: REPRINTS ( str str ^SPARQL:store ^ALLOC:allocator -- )
   {: name:str text:str store:^ al:^ :}
   al 0 [type] u8 VEC:NEW {: a:^ :}  a PARAMETERS {: pa:^ :}
   al 0 [type] u8 VEC:NEW {: re:^ :}
   text store a pa re ACCEPTS {: parsed:bool ok:bool :}
   parsed 0= if exit then
   al 0 [type] u8 VEC:NEW {: label:^ :}
   name label VEC:APPEND  10 label VEC:PUSH c!  re VEC:BYTES label VEC:APPEND
   label VEC:BYTES T-LABEL
   al 0 [type] u8 VEC:NEW {: b:^ :}  b PARAMETERS {: pb:^ :}
   re VEC:BYTES store b pb al 0 [type] u8 VEC:NEW ACCEPTS
   {: again:bool ok2:bool :}
   again TTRUE  ok if ok2 TTRUE else ok2 TFALSE then
   ok ok2 and if
      a VEC:BYTES al RENUMBERED b VEC:BYTES al RENUMBERED T$=
      pa al RECORD-TEXTS pb al RECORD-TEXTS T$=
   then
   ok 0= ok2 0= and if
      a VEC:BYTES al EXPECTED-FIX b VEC:BYTES al EXPECTED-FIX T$=
   then ;

: FILE-REPRINTS ( str str ^SPARQL:store ^ARENA:arena -- )
   {: path:str head:str store:^ arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: text:^ :}  head text VEC:APPEND
   path text FS:READ-FILE+ TTRUE
   path text VEC:BYTES store al REPRINTS ;

: DIR-FILE ( ^ARENA:arena str str ^SPARQL:store -- )
   {: arena:^ dir:str name:str store:^ :}
   arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: path:^ :}
   dir path VEC:APPEND  name path VEC:APPEND
   path VEC:BYTES s" " store arena FILE-REPRINTS ;

: DIR-ENTRY ( str str ^SPARQL:store -- )
   {: dir:str name:str store:^ :}
   name s" .rq" STR:ENDS-WITH? 0= if exit then
   [: dir name store DIR-FILE ;] ARENA:WITH ;

: DIR-REPRINTS ( str ^SPARQL:store -- )
   {: dir:str store:^ :}
   dir [: dir swap store DIR-ENTRY ;] FS-LIST:EACH ;

\ The suite reads a W3C query below a BASE of its URL.
: W3C-FILE ( str ^SPARQL:store ^ARENA:arena -- )
   {: name:str store:^ arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: path:^ :}
   s" test/sparql/w3c/" path VEC:APPEND  name path VEC:APPEND
   s" .rq" path VEC:APPEND
   al 0 [type] u8 VEC:NEW {: head:^ :}
   s" BASE <https://w3c.github.io/rdf-tests/sparql/" head VEC:APPEND
   name head VEC:APPEND  s\" .rq>\n" head VEC:APPEND
   path VEC:BYTES head VEC:BYTES store arena FILE-REPRINTS ;

\ A manifest line is a kind, a space and the query's name.
: W3C-ENTRY ( str ^SPARQL:store -- )
   {: line:str store:^ :}
   line 32 STR:CUT {: kind:str name:str ok:bool :}
   ok if [: name store rot W3C-FILE ;] ARENA:WITH then ;

: TEST-REPRINT ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   al 0 [type] u8 VEC:NEW {: file:^ :}
   s" test/sparql/corpus/store.json" file FS:READ-FILE+ TTRUE
   file VEC:BYTES arena SPARQL:READ-STORE {: store:^ :}
   s" test/sparql/corpus/" store DIR-REPRINTS
   s" test/sparql/view/" store DIR-REPRINTS
   al 0 [type] u8 VEC:NEW {: list:^ :}
   s" test/sparql/w3c/manifest.txt" list FS:READ-FILE+ TTRUE
   list VEC:BYTES 10 [: store W3C-ENTRY ;] STR:EACH-SPLIT ;

\ The arms of a left-leaning UNION chain, counted by a loop on left.
: UNION-ARMS ( SPARQL:query-part<SPARQL:pattern> -- n )
   1 swap begin dup SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      union OF {: l r :} drop l swap 1+ swap true ENDOF
      group OF drop false ENDOF  triple OF drop drop drop drop false ENDOF
      collection OF drop drop drop false ENDOF
      optional OF drop false ENDOF  minus OF drop false ENDOF
      graph OF drop drop false ENDOF  filter OF drop false ENDOF
      bind OF drop drop false ENDOF  values OF drop drop false ENDOF
      subquery OF drop false ENDOF
   ;MATCH while repeat drop ;

\ The operands of a left-leaning operator chain, counted by a loop on
\ left.
: OPERANDS ( SPARQL:query-part<SPARQL:expression> -- n )
   1 swap begin dup SPARQL:EXPRESSION-VIEW MATCH SPARQL:expression-view
      binary OF {: op l r :} drop l swap 1+ swap true ENDOF
      var-ref OF drop drop false ENDOF  term OF drop false ENDOF
      call OF drop drop false ENDOF  function OF drop drop false ENDOF
      aggregate OF drop drop drop drop drop false ENDOF
      exists OF drop drop false ENDOF  unary OF drop drop false ENDOF
      in OF drop drop drop false ENDOF
   ;MATCH while repeat drop ;

\ The arms of each UNION chain of the group into got.
: GROUP-ARMS ( SPARQL:query-part<SPARQL:pattern> ^n -- )
   {: p got:^ :}
   p SPARQL:PATTERN-VIEW MATCH SPARQL:pattern-view
      group OF [: UNION-ARMS got ! ;] EACH-PART ENDOF
      triple OF drop drop drop drop ENDOF  collection OF drop drop drop ENDOF
      optional OF drop ENDOF  union OF drop drop ENDOF  minus OF drop ENDOF
      graph OF drop drop ENDOF  filter OF drop ENDOF
      bind OF drop drop ENDOF  values OF drop drop ENDOF
      subquery OF drop ENDOF
   ;MATCH ;

\ Into got, the arms of the UNION chain in WHERE, else the operands of
\ the chain each alias names.
: CHAIN-ARMS ( ^SPARQL:query ^n -- )
   {: q:^ got:^ :}
   q SPARQL:QUERY-ROOT drop SPARQL:QUERY-VIEW MATCH SPARQL:query-view
      select OF {: d:bool g:bool ns ps w ms vs :}
         w got GROUP-ARMS
         ps [: SPARQL:ALIAS-VIEW drop OPERANDS got ! ;] EACH-PART ENDOF
      ask OF {: g:bool w ms vs :} w got GROUP-ARMS ENDOF
   ;MATCH ;

\ The query's chain has k arms.
: CHAIN-HAS ( str n ^ALLOC:allocator -- )
   {: text:str k:n al:^ :}
   al [type] n ALLOC:NEW {: got:^ :}  0 got !
   text al 0 [type] u8 VEC:NEW [: drop ;] [: got CHAIN-ARMS ;]
   SPARQL:PARSE TTRUE
   got @ k T= ;

: TEST-CHAINS ( ^ARENA:arena -- ) {: arena:^ :}
   arena ARENA:ALLOCATOR {: al:^ :}
   s" a 16,356-character UNION chain is walked by a loop on left" T-LABEL
   al 0 [type] u8 VEC:NEW {: u:^ :}
   s" SELECT * WHERE { { ?s <urn:p> ?o }" u VEC:APPEND
   680 0 do s"  UNION { ?s <urn:p> ?o }" u VEC:APPEND loop
   s"  }" u VEC:APPEND
   u VEC:BYTES 681 al CHAIN-HAS
   s" a 16,383-character + chain is walked by a loop on left" T-LABEL
   al 0 [type] u8 VEC:NEW {: e:^ :}
   s" SELECT ((?o" e VEC:APPEND  4086 0 do s"  + 1" e VEC:APPEND loop
   s" ) AS ?x) WHERE { ?s ?p ?o }" e VEC:APPEND
   e VEC:BYTES 4087 al CHAIN-HAS ;

: TEST-API ( -- )
   [: TEST-NAMES ;] ARENA:WITH [: TEST-HEADS ;] ARENA:WITH
   [: TEST-PARSE-REJECTS ;] ARENA:WITH [: TEST-LENGTH ;] ARENA:WITH
   [: TEST-CUT ;] ARENA:WITH
   [: TEST-TWICE ;] ARENA:WITH
   [: TEST-LITERAL ;] ARENA:WITH
   [: TEST-TYPED-LITERAL ;] ARENA:WITH [: TEST-WIDE-SLICE ;] ARENA:WITH
   [: TEST-RECORDS ;] ARENA:WITH [: TEST-VIEW ;] ARENA:WITH
   TEST-VIEW-TYPES  [: TEST-RESOLVE ;] ARENA:WITH
   [: TEST-WRITTEN ;] ARENA:WITH
   [: TEST-REJECT-PART ;] ARENA:WITH
   [: TEST-REJECT-PLACES ;] ARENA:WITH
   [: TEST-REPRINT ;] ARENA:WITH [: TEST-CHAINS ;] ARENA:WITH
   TEST-LITERAL-PROPERTY ;

TEST-API

;package

T-REPORT
