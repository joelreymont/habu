\ type-pay.f - names type.f's family in a SUMTYPE payload, which only
\ type-sib.f's require loaded.
require test/fixtures/require-check/type-sib.f
SUMTYPE rqc-type-wrap
   VARIANT aa RQC-TYPE:kind ;VARIANT
   VARIANT bb ;VARIANT
;SUMTYPE
