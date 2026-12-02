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
\ the quotation returns. False from either: the query is rejected, the
\ vector holds the text `L:C: expected X, found Y; FIX`, the query's
\ line L and a caret under column C, and no quotation is run. A
\ description or keys text not in its format throws JSON:E-MEMBER.
\ SPARQL:LITERAL+ appends UTF-8 text as a string
\ literal that reads back as exactly that text; it throws
\ SPARQL:E-LITERAL, appending nothing, for text that is not UTF-8 or holds
\ U+0000, which PARSE rejects in any string.
\ CONTRACT. The statement takes its parameters as text, of the types the
\ quotation is given, and answers one row of one text, the SPARQL Results
\ JSON document; once the document passes the description's `bytes` it
\ raises SQLSTATE 54000, and so does a value the statement builds once it
\ passes its share of them: all of them in a query with at most 16 calls
\ of CONCAT, REPLACE, UCASE, LCASE, ENCODE_FOR_URI, IRI, URI and
\ GROUP_CONCAT, else 16 times them over the calls, rounded down. The host
\ runs it on PostgreSQL 18 or later, in a transaction where the sources
\ are scoped, schema sparql holds src/lib/sparql/runtime.sql from this
\ tree and enable_hashagg is off: HashAggregate checks work_mem only when
\ it makes a group, so the GROUP_CONCAT texts of many groups grow together
\ unchecked. Each source row whose slot columns are non-null, for a `cols`
\ slot the one holding its value, is one triple of its graph, none twice
\ within a graph.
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
\ PARSE named. At most one of a `cols` slot's columns is non-null in a
\ row, and it holds the slot's value. `from`, `in`, `out`, `day`, every
\ `col` and a key set's `type` are host SQL, emitted as written; query
\ text reaches SQL only inside parameters.
\ STORAGE CLASS. CALLER-OWNED: the host owns the store's arena; PARSE
\ releases all it and COMPILE allocate when its second quotation returns.

require src/lib/sparql/emit-expression.f
require src/lib/sparql/syntax.f
require src/lib/reason.f
require src/lib/sparql/emit.f
require src/lib/sparql/emit-candidate.f
require src/lib/sparql/parse.f
require src/lib/sparql/store.f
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

: COMPILE ( ^query ^store str ^VEC:vector<u8> [ str n -- ] -- bool )
   {: q:^ store:^ keys:str sql:^ params :}
   q @ QUERY-UNMAKE {: state:^ :}
   [: state store keys sql params COMPILE-IN ;] catch
   {: rc:n :}
   rc 0= if true exit then
   rc E-QUERY <> if rc throw then
   E-QUERY REASON:TEXT$ sql VEC:APPEND false ;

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

\ The escape of the byte at the offset. A u or U after a backslash is
\ written as its \u escape, or \u decoding would join it to the written \\.
: ESCAPE ( str n -- str )
   {: text:str at:n :}
   text STR:DATA at + c@ {: byte:n :}
   at 0= if byte ECHAR exit then
   text STR:DATA at + 1- c@ 92 <> if byte ECHAR exit then
   byte 117 = if s\" \\u0075" exit then
   byte 85 = if s\" \\u0055" exit then
   byte ECHAR ;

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

seal-package
;package
