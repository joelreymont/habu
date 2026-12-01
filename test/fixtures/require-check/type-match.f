\ type-match.f - names type.f's family in a MATCH.
require test/fixtures/require-check/type-sib.f
: RQC-TYPE-MATCH ( -- n )
   RQC-TYPE-SIB:GET MATCH RQC-TYPE:kind plain OF 1 ENDOF fancy OF 2 ENDOF ;MATCH ;
