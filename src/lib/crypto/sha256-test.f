\ sha256-test.f - SHA256:HEX+ against a FIPS 180 vector, appended after the
\ bytes a vector already holds.
\ Run: bin/hb --load src/lib/crypto/sha256-test.f

require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/crypto/sha256.f

package SHA256-TEST

: APPENDS ( str str -- ) {: s:str want:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v:^ :}
   s" x" v VEC:APPEND
   s v SHA256:HEX+
   v VEC:BYTES want T$=
   v VEC:DELETE ;

: FIPS ( -- )
   s" FIPS 180: abc" T-LABEL
   s" abc" s" xba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" APPENDS ;

public

: RUN ( -- )
   T-RESET FIPS ;

;package

SHA256-TEST:RUN
T-REPORT
