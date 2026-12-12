\ sparql-term-test.f - the module's rejections, loaded without the SPARQL
\ compiler: text that is not UTF-8 or holds NUL, and for APPEND-TYPED an IRI
\ with `>`, a space or a byte not in UTF-8, or an empty IRI, throw E-LITERAL
\ and append nothing. What the module writes reads back through SPARQL's
\ parser in src/lib/sparql/emit-test.f.
\ Run: bin/hb --load src/lib/sparql-term-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/sparql-term.f

package SPARQL-TERM-TEST

\ APPEND-LITERAL throws E-LITERAL for the text and leaves the vector as it
\ was.
: REJECTED ( str -- ) {: text:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" x" out VEC:APPEND
   [: text out SPARQL-TERM:APPEND-LITERAL ;] SPARQL-TERM:E-LITERAL TTHROWSQ
   out VEC:BYTES s" x" T$=
   out VEC:DELETE ;

\ APPEND-TYPED throws E-LITERAL for the text and IRI and leaves the vector
\ as it was.
: TYPED-REJECTED ( str str -- ) {: text:str iri:str :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: out:^ :}
   s" x" out VEC:APPEND
   [: text iri out SPARQL-TERM:APPEND-TYPED ;] SPARQL-TERM:E-LITERAL TTHROWSQ
   out VEC:BYTES s" x" T$=
   out VEC:DELETE ;

: LITERAL-REJECTS ( -- )
   s" APPEND-LITERAL rejects text that is not UTF-8 or holds NUL" T-LABEL
   s\" \xFF" REJECTED  s\" a\x80" REJECTED  s\" a\x00b" REJECTED ;

: TYPED-REJECTS ( -- )
   s" APPEND-TYPED rejects an IRI no IRIREF holds, and bad text" T-LABEL
   s" a" s" urn:a>b" TYPED-REJECTED  s" a" s" urn:a b" TYPED-REJECTED
   s" a" s" " TYPED-REJECTED  s" a" s\" urn:\xFF" TYPED-REJECTED
   s\" a\x00b" s" urn:a" TYPED-REJECTED ;

public

: RUN ( -- )
   T-RESET
   LITERAL-REJECTS TYPED-REJECTS ;

;package

SPARQL-TERM-TEST:RUN
T-REPORT
