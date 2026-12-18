\ Calls require-a.f's word: E-UNREQUIRED where the require check gives
\ require-a.f's records another file's id.
require test/fixtures/memory-profile/require-a.f

package MEMORY-PROFILE-REQUIRE-B
public
: FOURTEEN ( -- n ) MEMORY-PROFILE-REQUIRE-A:SEVEN 2 * ;
;package
