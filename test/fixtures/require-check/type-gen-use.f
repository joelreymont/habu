\ type-gen-use.f - runs type-gen.f's definer without requiring type.f.
require test/fixtures/require-check/type-gen.f
RQC-TYPE-GEN:MAKE RQC-TYPE-GEN-CELL
: RQC-TYPE-GEN-USE ( -- ) RQC-TYPE-GEN-CELL drop ;
