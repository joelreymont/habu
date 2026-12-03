\ SPARQL:VALUE$ on a results document's bindings: a bound uri, a literal
\ with an escape and a variable the binding leaves unbound.

require src/lib/test/assert.f
require src/lib/sparql/results.f
require src/lib/json/value.f
require src/lib/arena.f
require src/lib/vector.f

package SPARQL-RESULTS-TEST

: RS-DOC ( -- str )
   s\" {\"head\":{\"vars\":[\"s\",\"o\"]},\"results\":{\"bindings\":[{\"s\":{\"type\":\"uri\",\"value\":\"urn:test:1\"},\"o\":{\"type\":\"literal\",\"value\":\"it\\u0027s\"}},{\"s\":{\"type\":\"uri\",\"value\":\"urn:test:2\"}}]}}" ;

\ Appends `s|o|` for the binding.
: RS-ROW ( ^ARENA:arena ^VEC:vector<u8> JSON:value -- ^ARENA:arena ^VEC:vector<u8> )
   {: a:^ out:^ b :}
   b s" s" a SPARQL:VALUE$ out VEC:APPEND  s" |" out VEC:APPEND
   b s" o" a SPARQL:VALUE$ out VEC:APPEND  s" |" out VEC:APPEND
   a out ;

: TEST-RESULTS-VALUE ( ^ARENA:arena -- ) {: a:^ :}
   s" VALUE$ reads a uri, an escaped literal and an unbound variable" T-LABEL
   a ARENA:ALLOCATOR 0 [type] u8 VEC:NEW {: out:^ :}
   a out RS-DOC JSON:PARSE s" results" JSON:GET s" bindings" JSON:GET
   [: RS-ROW ;] JSON:EACH 2drop
   out VEC:BYTES s" urn:test:1|it's|urn:test:2||" T$= ;

: TEST-RESULTS ( -- ) [: TEST-RESULTS-VALUE ;] ARENA:WITH ;

TEST-RESULTS

;package

T-REPORT
