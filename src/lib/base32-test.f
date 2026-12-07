\ base32-test.f - RFC 4648 base32: the section 10 vectors as written there and
\ as an authenticator app shows a secret (lower case, in spaced groups, no
\ padding), and a byte outside the alphabet.
\ Run: bin/hb --load src/lib/base32-test.f

require src/lib/string.f
require src/lib/test/assert.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/base32.f

package BASE32-TEST

: NEW-VEC ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR VEC:NEW-BYTES ;

: DECODES ( str str -- ) {: s:str want:str :}
   s T-LABEL
   NEW-VEC {: v:^ :}
   s v BASE32:DECODE+
   v VEC:BYTES want T$=
   v VEC:DELETE ;

\ RFC 4648 section 10.
: VECTORS ( -- )
   s" " s" " DECODES
   s" MY======" s" f" DECODES
   s" MZXQ====" s" fo" DECODES
   s" MZXW6===" s" foo" DECODES
   s" MZXW6YQ=" s" foob" DECODES
   s" MZXW6YTB" s" fooba" DECODES
   s" MZXW6YTBOI======" s" foobar" DECODES ;

: SECRETS ( -- )
   s" my" s" f" DECODES
   s" mzxq" s" fo" DECODES
   s" mzxw 6" s" foo" DECODES
   s" mzxw 6yq" s" foob" DECODES
   s" mzxw 6ytb" s" fooba" DECODES
   s" mzxw 6ytb oi" s" foobar" DECODES ;

: REJECTION ( -- )
   s" a byte outside the alphabet" T-LABEL
   NEW-VEC {: v:^ :}
   [: s" MZXW1===" v BASE32:DECODE+ ;] BASE32:E-CHAR TTHROWSQ
   s" leaves the vector as it was" T-LABEL
   v VEC:COUNT 0 T=
   v VEC:DELETE ;

public

: RUN ( -- )
   T-RESET
   VECTORS SECRETS REJECTION ;

;package

BASE32-TEST:RUN
T-REPORT
