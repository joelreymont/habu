\ nip-own.f - a local and a package's own word named as nip.f's word.
require test/fixtures/require-check/nip-sibling.f
: RQC-NIP-LOCAL ( n -- n ) {: nip:n :} nip 1 + ;
package RQC-NIP
: nip ( n n -- n ) * ;
public
: TWICE ( n -- n ) 2 nip ;
;package
