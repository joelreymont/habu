\ type-good.f - the type fixtures' names with type.f required.
require test/fixtures/require-check/type-sib.f
require test/fixtures/require-check/type-definer.f
require test/fixtures/require-check/type.f
: RQC-TYPE-GOOD-SIG ( RQC-TYPE:kind -- ) drop ;
STRUCTURE rqc-type-good DERIVE addr FIELD k RQC-TYPE:kind ;STRUCTURE
: RQC-TYPE-GOOD-LOCAL ( -- ) RQC-TYPE-SIB:GET {: k:RQC-TYPE:kind :} ;
: RQC-TYPE-GOOD ( -- n )
   RQC-TYPE-SIB:GET MATCH RQC-TYPE:kind plain OF 1 ENDOF fancy OF 2 ENDOF ;MATCH ;
: RQC-TYPE-GOOD-LIN ( rqc-type-lin -- rqc-type-lin ) ;
: RQC-TYPE-GOOD-REC ( rqc-type-rec -- rqc-type-rec ) ;
: RQC-TYPE-GOOD-CON ( -- ) construct rqc-type-gk aa drop ;
package RQC-TYPE
: GOOD-CON ( -- ) construct kind plain drop ;
;package
RQC-TYPE-DEF:ID RQC-TYPE-GOOD-NAMED RQC-TYPE:kind
