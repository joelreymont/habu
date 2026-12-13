require src/lib/sparql.f
require src/lib/arena.f
require src/lib/vector.f
require src/lib/string.f
require src/lib/test/assert.f

package SPARQL-SHAPE-TEST
private
variable SAW-TRIPLES
variable SAW-FILTER
variable SAW-UNION
variable SAW-PATH
variable SAW-ASK
variable SAW-ORDER
variable SAW-VALUES
: REPORT ( str n -- ) {: key:str n:n :}
   key s" triple" STR:= if n SAW-TRIPLES +! exit then
   key s" filter" STR:= if n SAW-FILTER +! exit then
   key s" union" STR:= if n SAW-UNION +! exit then
   key s" path" STR:= if n SAW-PATH +! exit then
   key s" form_ask" STR:= if n SAW-ASK +! exit then
   key s" order" STR:= if n SAW-ORDER +! exit then
   key s" values" STR:= if n SAW-VALUES +! exit then
   key s" secret" STR:CONTAINS? 0= TTRUE ;

: ACTUAL ( str ^ARENA:arena -- ) {: input:str arena:^ :}
   input arena ARENA:ALLOCATOR 0 [type] u8 VEC:NEW
   [: drop ;] [: ['] REPORT SPARQL:OPERATOR-COUNTS ;] SPARQL:PARSE TTRUE ;
public
: RUN ( -- )
   T-RESET
   s" ASK { { ?secret <urn:secret:p> ?o } UNION { ?secret <urn:secret:p> ?o . FILTER EXISTS { ?secret <urn:secret:q> ?o } } }"
   ['] ACTUAL ARENA:WITH
   SAW-TRIPLES @ 3 T= SAW-FILTER @ 1 T= SAW-UNION @ 1 T= SAW-ASK @ 1 T=
   s" SELECT ?secret WHERE { VALUES ?secret { <urn:secret:a> } ?secret <urn:secret:p>+ ?o } ORDER BY ?secret"
   ['] ACTUAL ARENA:WITH
   SAW-VALUES @ 1 T= SAW-PATH @ 1 T= SAW-ORDER @ 1 T=
   s" checked SPARQL shape keys and counts" TYPE CR ;
;package
SPARQL-SHAPE-TEST:RUN
