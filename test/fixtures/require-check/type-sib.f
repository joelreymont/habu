\ type-sib.f - requires type.f and hands out a value of its family.
require test/fixtures/require-check/type.f
package RQC-TYPE-SIB
public
: GET ( -- RQC-TYPE:kind ) RQC--TYPE-KIND:PLAIN ;
;package
