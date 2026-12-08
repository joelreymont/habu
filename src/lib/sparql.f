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
\ 16,384 characters. True: the first quotation is run on each constant's
\ name, an IRI's whole text or a plain xsd:string literal's lexical
\ form, a text perhaps twice, then the second on the parsed query, which
\ lasts until it returns. COMPILE takes the parsed query, a store, the
\ keys text (store.f), which lists each key set's members for this
\ compile, a vector and a quotation. True: the statement is appended to
\ the vector and the quotation is run on each of its parameters' text
\ and PostgreSQL type (a pg_type OID), $1's first; a text is valid until
\ the quotation returns. A string of a `rows` call is of type unknown, 705,
\ which the call's argument decides as it does a literal's, or text where
\ the statement does not read the call. False from
\ either: the query is rejected, the vector holds the text `L:C: expected
\ X, found Y; FIX`, the query's line L and a caret under column C, and no
\ quotation is run. A description or keys text not in its format throws
\ JSON:E-MEMBER.
\ SPARQL:COMPILE-SETS takes what COMPILE takes and a second vector before
\ it, and answers as COMPILE does, a rejection's text in the second
\ vector. True: the first vector gets the sets statement and the second
\ the main statement. A set is a CTE the compile hoists AS MATERIALIZED,
\ its columns typed by the description, whose body reads no other CTE but
\ one of a VALUES column's terms, which each statement that reads it holds
\ (src/lib/sparql/emit-sets.f); nothing is appended to the first vector
\ where the query has none, and the main statement is then COMPILE's but
\ that it writes each `rows` call's strings as literals.
\ The sets statement holds the sets as CTEs and answers one row: for each
\ set in order, one array per column, of the column's type, `{}` for no
\ row, a set's arrays aligned by one scan of it. The main statement reads
\ each set as `unnest($k::type[], ...)` of its arrays: its parameters are
\ the ones the quotation is run on, $1 to $n, which the sets statement
\ also takes, then each answered array in the row's order from $n+1, as
\ text, its type given by the statement. The host runs both in one
\ transaction that sees one state, REPEATABLE READ, sets statement first,
\ so PostgreSQL plans the main statement's joins on each set's actual
\ count of rows, which it cannot estimate for a materialized CTE.
\ SPARQL:LITERAL+ appends UTF-8 text as a string literal that reads back
\ as exactly that text, and SPARQL:TYPED-LITERAL+ as a literal of the
\ datatype whose IRI it is given. Each throws SPARQL:E-LITERAL, appending
\ nothing, for text that is not UTF-8 or holds U+0000, which PARSE
\ rejects in any string; TYPED-LITERAL+ also for an IRI that is empty,
\ not UTF-8 or holds a byte an IRIREF cannot.
\ CONTRACT. The statement takes its parameters as text, of the types the
\ quotation is given, and answers one row of one text, the SPARQL Results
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
\ `guard` and a key set's `type` are host SQL, emitted as written; query
\ text reaches SQL only inside parameters.
\ STORAGE CLASS. CALLER-OWNED: the host owns the store's arena; PARSE
\ releases all it and COMPILE allocate when its second quotation returns.

require src/lib/sparql/emit-expression.f
require src/lib/sparql/syntax.f
require src/lib/reason.f
require src/lib/sparql/emit.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/parse.f
require src/lib/sparql/lex.f
require src/lib/sparql/store.f
require src/lib/sparql/results.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package SPARQL
public

STRUCTURE query OPAQUE FIELD syntax ^syntax ;STRUCTURE

private

: PARSE-WITH ( str ^VEC:vector<u8> [ str -- ] [ ^query -- ] ^ARENA:arena -- bool )
   {: text:str sql:^ named body arena:^ :}
   arena ARENA:ALLOCATOR [type] query ALLOC:NEW {: q:^ :}
   [: text arena PARSE-IN QUERY-MAKE q ! ;] catch
   {: rc:n :}
   rc 0<> if
      rc E-QUERY <> if rc throw then
      E-QUERY REASON:TEXT$ sql VEC:APPEND false exit
   then
   q @ QUERY-UNMAKE named TERM-NAMES
   q body execute true ;

public

: PARSE ( str ^VEC:vector<u8> [ str -- ] [ ^query -- ] -- bool )
   [: PARSE-WITH ;] ARENA:WITH ;

private

\ COMPILE-SETS, one statement where sets is NULL-PTR.
: COMPILE-WITH ( ^query ^store str ^VEC:vector<u8> ^VEC:vector<u8>
      [ str n -- ] -- bool )
   {: q:^ store:^ keys:str sets:^ sql:^ params :}
   q @ QUERY-UNMAKE {: state:^ :}
   [: state store keys sets sql params COMPILE-SETS-IN ;] catch
   {: rc:n :}
   rc 0= if true exit then
   rc E-QUERY <> if rc throw then
   E-QUERY REASON:TEXT$ sql VEC:APPEND false ;

public

: COMPILE ( ^query ^store str ^VEC:vector<u8> [ str n -- ] -- bool )
   {: q:^ store:^ keys:str sql:^ params :}
   q store keys NULL-PTR sql params COMPILE-WITH ;

\ Compiles as COMPILE does into two statements the host runs in that
\ order in one snapshot: the sets statement, appended to the first vector,
\ nothing where the query has no set, and the main statement, to the
\ second. The quotation is run on the parameters of both, $1 to $n; the
\ sets statement answers one row of arrays, which the main statement
\ takes, after them, as $n+1 on in that row's order.
: COMPILE-SETS ( ^query ^store str ^VEC:vector<u8> ^VEC:vector<u8>
      [ str n -- ] -- bool )
   COMPILE-WITH ;

private

\ The ECHAR escape of the byte, empty for one written as it is.
: ECHAR ( n -- str )
   {: byte:n :}
   byte 34 = if s\" \\\"" exit then
   byte 92 = if s\" \\\\" exit then
   byte 10 = if s\" \\n" exit then
   byte 13 = if s\" \\r" exit then
   byte 9 = if s\" \\t" exit then
   s" " ;

\ The escape of the byte at the offset.
: ESCAPE ( str n -- str )
   {: text:str at:n :}
   text STR:DATA at + c@ {: byte:n :}
   text at JOINED-U? 0= if byte ECHAR exit then
   byte 117 = if s\" \\u0075" exit then
   s\" \\u0055" ;

\ The bytes LITERAL+ appends for the text, quotes included.
: LITERAL-LEN ( str -- n )
   {: text:str :}
   2 text STR:LEN 0 ?do text i ESCAPE STR:LEN 1 max + loop ;

\ Writes the byte at the offset at the position; answers the position
\ after it.
: PUT ( n str n SPAN:span<u8> -- n )
   {: pos:n text:str at:n out :}
   text at ESCAPE {: esc:str :}
   esc STR:LEN 0= if
      text STR:DATA at + c@ out pos SPAN:U8! pos 1+ exit
   then
   esc out pos SPAN:SKIP SPAN:COPY pos esc STR:LEN + ;

\ Whether the IRI is not empty and, between `<` and `>`, an IRIREF PARSE
\ reads.
: IRIREF? ( str -- bool )
   {: iri:str :}
   iri STR:LEN 0= if false exit then
   iri UTF8:VALID? iri IRI-TEXT? and ;

public

\ Appends the text as a SPARQL string literal, `"…"`: `"`, `\`, LF, CR
\ and tab written as ECHAR escapes. Rejects text that is not UTF-8 or
\ holds U+0000.
: LITERAL+ ( str ^VEC:vector<u8> -- )
   {: text:str out:^ :}
   text UTF8:VALID? 0= text s\" \x00" STR:CONTAINS? or if E-LITERAL throw then
   out text LITERAL-LEN VEC:EXTEND {: span :}
   34 span 0 SPAN:U8!
   1 text STR:LEN 0 ?do text i span PUT loop
   {: last:n :} 34 span last SPAN:U8! ;

\ Appends the text as a SPARQL literal of the datatype, `"…"^^<IRI>`, the
\ text as LITERAL+ writes it. Rejects what LITERAL+ rejects and an IRI
\ that is empty, not UTF-8 or holds a byte an IRIREF cannot.
: TYPED-LITERAL+ ( str str ^VEC:vector<u8> -- )
   {: text:str iri:str out:^ :}
   iri IRIREF? 0= if E-LITERAL throw then
   text out LITERAL+
   s" ^^<" out VEC:APPEND  iri out VEC:APPEND  s" >" out VEC:APPEND ;

seal-package
;package
