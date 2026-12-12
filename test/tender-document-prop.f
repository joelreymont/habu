\ Native property checks for Word and Excel document case generation.
\ Semantic cases only; OOXML materialization and Zen roundtrips are separate.
require src/lib/property.f
require test/tender-document-case.f

package TENDER-DOC-PROP
private
TYPED-VARIABLE RUN PROP:config

: MAIN ( -- )
   1000 RUN PROP-CONFIG:COUNT !
   PROP:DEFAULT-SEED RUN PROP-CONFIG:SEED !
   RUN [: TENDER-CASE:CASE-VALID? ;] PROP:CHECK
   if s" tender-document-prop: 1000 cases passed" type cr
   else s" tender-document-prop: failed" type cr then ;
MAIN
;package
