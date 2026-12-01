\ type-lit.f - definers whose own text names type.f's types and word.f's
\ word, which their user's source does not spell.
require test/fixtures/require-check/type.f
require test/fixtures/require-check/word.f
package RQC-TYPE-LIT
private
: MAKE ( str EFFECT:type -- ) {: t :}
   EFFECT:EMPTY t EFFECT:IN  t EFFECT:OUT  define-word
   postpone ; ;
public
: KIND ( -- ) parse-name s" RQC-TYPE:kind" EFFECT:NAMED MAKE ;
: REC ( -- ) parse-name s" ^RQC-TYPE:rec" EFFECT:READ-TYPE MAKE ;
: LIN ( -- ) parse-name s" rqc-type-lin" EFFECT:NAMED MAKE ;
: SEVEN ( -- )
   parse-name EFFECT:EMPTY EFFECT:N EFFECT:OUT define-word
   s" RQC-WORD:SEVEN" EFFECT:CALL  postpone ; ;
;package
