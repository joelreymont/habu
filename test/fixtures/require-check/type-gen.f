\ type-gen.f - a definer whose generates: declaration names type.f's structure.
require test/fixtures/require-check/type.f
package RQC-TYPE-GEN
public
: MAKE ( -- ) create 0 , ;
generates: MAKE ( -- ^RQC-TYPE:rec )
;package
