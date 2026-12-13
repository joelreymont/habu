\ A host uses only the supported read-only parser view, with no SQL package.
require src/lib/sparql/parse.f
require src/lib/string.f
require src/lib/test/assert.f

package SPARQL-AST-TEST

variable VISITS

: ACCESS ( ^SPARQL:read-ast -- )
   {: ast:^ :}
   ast SPARQL:AST-ROOT {: sel:n :}
   ast sel SPARQL:AST-KIND SPARQL:AST-SELECT T=
   ast sel SPARQL:AST-PLAIN-SELECT? TTRUE
   ast sel 0 SPARQL:AST-CHILD {: vars:n :}
   ast vars SPARQL:AST-KIND SPARQL:AST-LIST T=
   ast ast vars 0 SPARQL:AST-CHILD SPARQL:AST-VARIABLE$ s" x" T$=
   ast ast vars 1 SPARQL:AST-CHILD SPARQL:AST-KIND SPARQL:AST-NONE T=
   ast sel 1 SPARQL:AST-CHILD {: body:n :}
   ast body SPARQL:AST-KIND SPARQL:AST-GROUP T=
   ast ast body 0 SPARQL:AST-CHILD 0 SPARQL:AST-CHILD {: tr:n :}
   ast tr SPARQL:AST-KIND SPARQL:AST-TRIPLE T=
   ast ast tr 1 SPARQL:AST-CHILD SPARQL:AST-IRI$ s" https://example.org/p" T$=
   ast ast tr 2 SPARQL:AST-CHILD SPARQL:AST-IRI$ s" https://example.org/o" T$=
   ast sel 2 SPARQL:AST-CHILD {: mods:n :}
   ast mods 0 SPARQL:AST-CHILD {: order:n :}
   ast order SPARQL:AST-KIND SPARQL:AST-ORDER T=
   ast order SPARQL:AST-DESCENDING? TTRUE
   ast ast ast mods 1 SPARQL:AST-CHILD 0 SPARQL:AST-CHILD SPARQL:AST-LIMIT@ 2 T=
   [: ast 0 0 SPARQL:AST-CHILD drop ;] catch SPARQL:E-AST-NODE T=
   [: ast 1000000 SPARQL:AST-KIND drop ;] catch SPARQL:E-AST-NODE T=
   [: ast tr SPARQL:AST-LIMIT@ drop ;] catch SPARQL:E-AST-NODE T=
   [: ast tr 3 SPARQL:AST-CHILD drop ;] catch SPARQL:E-AST-NODE T= ;

: COUNT-VISIT ( ^SPARQL:read-ast -- ) drop 1 VISITS +! ;
: NONPLAIN-VIEW ( ^SPARQL:read-ast -- ) {: ast:^ :}
   ast ast SPARQL:AST-ROOT SPARQL:AST-PLAIN-SELECT? 0= TTRUE ;
: UNKNOWN-VIEW ( ^SPARQL:read-ast -- ) {: ast:^ :}
   ast ast SPARQL:AST-ROOT SPARQL:AST-KIND SPARQL:AST-OTHER T= ;

\ All reads below use only public handles and accessors.
: FIRST-OBJECT ( ^SPARQL:read-ast -- n ) {: ast:^ :}
   ast ast ast ast ast SPARQL:AST-ROOT 1 SPARQL:AST-CHILD
   0 SPARQL:AST-CHILD 0 SPARQL:AST-CHILD 2 SPARQL:AST-CHILD ;

: SET-STRING ( ^SPARQL:read-ast -- ) {: ast:^ :}
   ast ast SPARQL:AST-ROOT SPARQL:AST-DISTINCT-ON-VAR? TTRUE
   ast FIRST-OBJECT {: obj:n :}
   ast obj SPARQL:AST-KIND SPARQL:AST-PLAIN-LITERAL T=
   ast obj SPARQL:AST-PLAIN-LITERAL$ s" combust" T$= ;

: UNSUPPORTED-LITERAL ( ^SPARQL:read-ast -- ) {: ast:^ :}
   ast FIRST-OBJECT {: obj:n :}
   ast obj SPARQL:AST-KIND SPARQL:AST-OTHER T=
   [: ast obj SPARQL:AST-PLAIN-LITERAL$ drop ;]
   catch SPARQL:E-AST-NODE T= ;

: NOT-EXACT-SET ( ^SPARQL:read-ast -- ) {: ast:^ :}
   ast ast SPARQL:AST-ROOT SPARQL:AST-DISTINCT-ON-VAR? 0= TTRUE ;

: VERIFY-REENTRANT ( ^SPARQL:read-ast -- ) {: outer:^ :}
   outer FIRST-OBJECT {: obj:n :}
   outer obj SPARQL:AST-PLAIN-LITERAL$ {: borrowed:str :}
   S\" SELECT DISTINCT ?x WHERE { ?x <urn:p> \qcombust\q }"
   [: SET-STRING ;] SPARQL:PARSE-AST
   borrowed s" outer" T$=
   outer obj SPARQL:AST-PLAIN-LITERAL$ s" outer" T$= ;

public
: RUN ( -- )
   T-RESET
   s" public AST reads resolved IRIs and validated children" T-LABEL
   s" BASE <https://example.org/> PREFIX ex: <https://example.org/> SELECT ?x WHERE { ?x ex:p <o> } ORDER BY DESC(?x) LIMIT 2"
   [: ACCESS ;] SPARQL:PARSE-AST
   s" a parsed but unsupported root is explicit" T-LABEL
   s" ASK WHERE { ?x <urn:p> <urn:o> }" [: UNKNOWN-VIEW ;] SPARQL:PARSE-AST
   s" unsafe SELECT modifiers cannot be mistaken for plain SELECT" T-LABEL
   s" SELECT DISTINCT ?x WHERE { ?x <urn:p> <urn:o> }" [: NONPLAIN-VIEW ;] SPARQL:PARSE-AST
   s" wildcard projection is not plain for this view" T-LABEL
   s" SELECT * WHERE { ?x <urn:p> <urn:o> }" [: NONPLAIN-VIEW ;] SPARQL:PARSE-AST
   s" trailing VALUES is not plain" T-LABEL
   s" SELECT ?x WHERE { ?x <urn:p> <urn:o> } VALUES ?x { <urn:x> }"
   [: NONPLAIN-VIEW ;] SPARQL:PARSE-AST
   s" normalization preserves plain literal and set projection" T-LABEL
   S\" SELECT DISTINCT ?x WHERE { ?x <urn:p> \qcombust\q }"
   [: SET-STRING ;] SPARQL:PARSE-AST
   S\" SELECT DISTINCT ?x WHERE { ?x <urn:p> \qcombust\q^^<http://www.w3.org/2001/XMLSchema#string> }"
   [: SET-STRING ;] SPARQL:PARSE-AST
   s" language and numeric literals are not plain strings" T-LABEL
   S\" SELECT ?x WHERE { ?x <urn:p> \qcombust\q@en }"
   [: UNSUPPORTED-LITERAL ;] SPARQL:PARSE-AST
   s" SELECT ?x WHERE { ?x <urn:p> 1 }"
   [: UNSUPPORTED-LITERAL ;] SPARQL:PARSE-AST
   s" set-view rejects bag, slicing and multiple keys" T-LABEL
   s" SELECT ?x WHERE { ?x <urn:p> ?y }"
   [: NOT-EXACT-SET ;] SPARQL:PARSE-AST
   s" SELECT DISTINCT ?x WHERE { ?x <urn:p> ?y } LIMIT 1"
   [: NOT-EXACT-SET ;] SPARQL:PARSE-AST
   s" SELECT DISTINCT ?x ?y WHERE { ?x <urn:p> ?y }"
   [: NOT-EXACT-SET ;] SPARQL:PARSE-AST
   s" nested parses keep the outer borrowed AST and string alive" T-LABEL
   S\" SELECT ?x WHERE { ?x <urn:p> \qouter\q }"
   [: VERIFY-REENTRANT ;] SPARQL:PARSE-AST
   s" malformed input never enters the callback" T-LABEL
   0 VISITS !
   [: s" SELECT ?x WHERE {" [: COUNT-VISIT ;] SPARQL:PARSE-AST ;] catch SPARQL:E-AST-PARSE T=
   VISITS @ 0 T=
   s" a host exception propagates; a subsequent parse still works" T-LABEL
   [: s" ASK {}" [: drop -23333 throw ;] SPARQL:PARSE-AST ;] catch -23333 T=
   s" ASK {}" [: COUNT-VISIT ;] SPARQL:PARSE-AST
   VISITS @ 1 T=
   T-REPORT ;
;package

SPARQL-AST-TEST:RUN
