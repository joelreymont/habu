\ nip-bad.f - calls nip.f's word, which only its sibling requires.
require test/fixtures/require-check/nip-sibling.f
: RQC-NIP-CALL ( n -- n ) {: x:n :} x 2 nip ;
