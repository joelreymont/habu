\ SPARQL:READ-STORE reads the description of a host's store into a
\ SPARQL:store in the arena it is given, which holds the store until the
\ host releases it; its scratch lies in an arena of its own, released
\ before it returns. Both are src/lib/sparql/store.f's, which states the
\ description's format and which a host calling READ-STORE or naming
\ SPARQL:store requires. The store borrows spans of the description,
\ which outlives it, and serves any number of compiles.
\ SPARQL:PARSE parses a read-only SPARQL query; SPARQL:COMPILE compiles
\ the parsed query to one PostgreSQL statement on a store. PARSE takes
\ the query text, a vector and two quotations, and rejects a query past
\ 16,384 characters, or whose parse would map more than 1 MiB, at the
\ term being parsed. True: the first quotation is run on each constant's
\ name, an IRI's whole text or a plain xsd:string literal's lexical
\ form, a text perhaps twice, then the second on the parsed query, which
\ lasts until it returns. COMPILE takes the parsed query, a store, the
\ keys text (store.f), which lists each key set's members for this
\ compile, a vector and a vector of PG:parameter. True: the statement is
\ appended to the first and a record of each of its parameters, its text
\ and PostgreSQL type (a pg_type OID), is pushed to the second, $1's
\ first, each text a block of that vector's allocator, not freed with the
\ vector. A string of a `rows` call is of type unknown, 705, which the
\ call's argument decides as it does a literal's. COMPILE rejects a query
\ whose arena, its parse included, would map more than 1 MiB while it
\ compiles, at the part being compiled. False from either: the
\ query is rejected, the byte vector holds the text `L:C: expected X,
\ found Y; FIX`, the query's line L and a caret under column C, and no
\ quotation is run or record pushed. A description or keys text not in its
\ format throws JSON:E-MEMBER.
\ CONTRACT. The statement takes its parameters as text, of the types their
\ records hold, and answers one row of one text, the SPARQL Results
\ JSON document; once the document passes the description's `bytes` it
\ raises SQLSTATE 54000, and so does a value the statement builds once it
\ passes its share of them: all of them in a query with at most 16 calls
\ of CONCAT, REPLACE, UCASE, LCASE, ENCODE_FOR_URI, IRI, URI and
\ GROUP_CONCAT, else 16 times them over the calls, rounded down. The
\ statement raises SQLSTATE 0A000 with the fix for a pattern, flags or
\ replacement it cannot take, and 54000 for a value built from constants
\ past its share: while planning where PostgreSQL treats the arguments as
\ constants, wherever the call stands, and otherwise at a row that
\ evaluates the call. An LCASE or UCASE that CONTAINS, STRSTARTS or
\ STRENDS tests against a literal may pass its share and not raise. The
\ host runs it on PostgreSQL 18 or later, in a transaction where the
\ sources are scoped and schema sparql holds src/lib/sparql/runtime.sql
\ from this tree, planned for its parameters at each run: sent unnamed, as
\ PG:SEND does, or under plan_cache_mode force_custom_plan. A generic plan
\ treats no argument as constant. Each source row whose slot columns are
\ non-null, for a `cols` slot the entry holding its value, is one triple of
\ its graph, none twice within a graph.
\ A shape's `in` and `day` are strict and immutable, `in` NULL for every
\ term outside its `holds`, its `out` canonical, the two inverse, native
\ `=` term identity; a shape `within` another is a part of it, and
\ different shapes hold disjoint terms unless one is within the other, so
\ parts of one parent are disjoint. A term is a SPARQL Results JSON
\ object, its language tag lowercase, with no datatype for xsd:string. A
\ column slot with a `key` holds a constant, an IRI or a plain xsd:string
\ literal by its lexical form, exactly in the rows whose key column is one
\ of its keys in the key set, and a constant the set does not list in none.
\ The keys text lists in each key set at least the members whose constant
\ PARSE named. At most one of a `cols` slot's entries holds a value in a
\ row, its column non-null and, for a `guard`ed entry, its guard true, and
\ it holds the slot's value. `from`, `in`, `out`, `day`, every `col`, a
\ `guard` and a key set's `type` are host SQL, written for
\ standard_conforming_strings on and emitted as written; query text
\ reaches SQL only inside parameters.
\ STORAGE CLASS. CALLER-OWNED: the host owns the store's arena; PARSE
\ releases all it and COMPILE allocate, the records' texts aside, when its
\ second quotation returns.

require src/lib/sparql/emit-expression.f
require src/lib/sparql/expression.f
require src/lib/sparql/segs.f
require src/lib/sparql/syntax.f
require src/lib/reason.f
require src/lib/sparql/emit.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/parse.f
require src/lib/sparql/lex.f
require src/lib/sparql/store.f
require src/lib/sparql/results.f
require src/lib/vector.f
require src/lib/pg-parameter.f

package SPARQL
public

STRUCTURE query OPAQUE FIELD syntax ^syntax ;STRUCTURE

private

: PARSE-WITH ( str ^VEC:vector<u8> [ str -- ] [ ^query -- ] ^ARENA:arena -- bool )
   {: text:str sql:^ named body arena:^ :}
   arena ARENA:ALLOCATOR [type] query ALLOC:NEW {: q:^ :}
   [: text arena PARSE-MAPPED QUERY-MAKE q ! ;] catch
   {: rc:n :}
   rc 0<> if
      rc E-QUERY <> if rc throw then
      E-QUERY REASON:TEXT$ sql VEC:APPEND false exit
   then
   q @ QUERY-UNMAKE named TERM-NAMES
   q body execute true ;

public

private
2048 constant SHAPE-NODE-CAP

: SHAPE-KIND ( ^syntax n n [ str n -- ] str -- )
   {: st:^ count:n kind:n report tag:str :}
   0 count 1 ?do st i NODE-K kind = if 1+ then loop
   dup 0= if drop else tag swap report execute then ;

: SHAPE-EXISTS ( ^syntax n [ str n -- ] -- )
   {: st:^ count:n report :}
   0 count 1 ?do
      st i NODE-K N-CALL = if
         st i NODE-OP@ dup OP-EXISTS = swap OP-NOT-EXISTS = or if 1+ then
      then
   loop dup 0= if drop else s" exists" swap report execute then ;

public
\ Counts normalized allocated nodes in the already validated parse, not
\ the user's spelling and not a query execution or optimizer profile.
\ Never passes SQL, literals, identifiers, positions, token lengths, or
\ input-dependent keys. At most the first 2048 nodes contribute to counts.
: OPERATOR-COUNTS ( ^query [ str n -- ] -- )
   {: q:^ report :}
   q @ QUERY-UNMAKE {: st:^ :}
   st SYNTAX-NODES @ SEG-COUNT {: used:n :}
   used SHAPE-NODE-CAP 1+ min {: count:n :}
   used count > if s" truncated" 1 report execute then
   st st SYNTAX-ROOT @ NODE-K N-ASK = if s" form_ask" else s" form_select" then
   1 report execute
   st count N-SELECT report s" select" SHAPE-KIND
   st count N-TRIPLE report s" triple" SHAPE-KIND
   st count N-GROUP report s" group" SHAPE-KIND
   st count N-VALUES report s" values" SHAPE-KIND
   st count N-OPTIONAL report s" optional" SHAPE-KIND
   st count N-UNION report s" union" SHAPE-KIND
   st count N-MINUS report s" minus" SHAPE-KIND
   st count N-GRAPH report s" graph" SHAPE-KIND
   st count N-FILTER report s" filter" SHAPE-KIND
   st count N-BIND report s" bind" SHAPE-KIND
   st count N-PATH report s" path" SHAPE-KIND
   st count N-ORDER report s" order" SHAPE-KIND
   st count N-GROUPBY report s" groupby" SHAPE-KIND
   st count N-HAVING report s" having" SHAPE-KIND
   st count N-LIMIT report s" limit" SHAPE-KIND
   st count N-OFFSET report s" offset" SHAPE-KIND
   st count report SHAPE-EXISTS ;

: PARSE ( str ^VEC:vector<u8> [ str -- ] [ ^query -- ] -- bool )
   [: PARSE-WITH ;] ARENA:WITH ;

: COMPILE ( ^query ^store str ^VEC:vector<u8> ^VEC:vector<PG:parameter>
      -- bool )
   {: q:^ store:^ keys:str sql:^ params :}
   q @ QUERY-UNMAKE {: state:^ :}
   [: state store keys sql params COMPILE-IN ;] catch
   {: rc:n :}
   rc 0= if true exit then
   rc E-QUERY <> if rc throw then
   E-QUERY REASON:TEXT$ sql VEC:APPEND false ;

\ The most bytes the query's arena and its children have mapped since
\ PARSE began; read inside PARSE's body, while the query lasts.
: PEAK ( ^query -- n )
   @ QUERY-UNMAKE SYNTAX-ARENA @ ARENA:PEAK ;

seal-package
;package
