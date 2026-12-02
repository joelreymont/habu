\ jws-test.f - JWS:RS256+ and JWS:KEY-SET with JWS-FIXTURE's key: a token
\ verified under the fixture's n and e, its header and claims decoded exactly
\ and the bytes before it kept; a kid holding `"` and `\` decoded from the
\ header as that kid; a PEM that is no key thrown with the vector's count
\ unchanged; and the exact text of a key set.
\ Run: bin/hb --load src/lib/crypto/jws-test.f

require src/lib/test/assert.f
require src/lib/string.f
require src/lib/heap.f
require src/lib/vector.f
require src/lib/base64.f
require src/lib/json/value.f
require src/lib/json/write.f
require src/lib/crypto/evp.f
require src/lib/crypto/jws-fixture.f
require src/lib/crypto/jws.f

package JWS-TEST
private

TYPED-VARIABLE TOKEN-V ^VEC:vector<u8>
TYPED-VARIABLE TEXT-V ^VEC:vector<u8>
TYPED-VARIABLE MODULUS-V ^VEC:vector<u8>
TYPED-VARIABLE EXPONENT-V ^VEC:vector<u8>
TYPED-VARIABLE SIG-V ^VEC:vector<u8>
TYPED-VARIABLE WRITER JSON:writer

: NEW-VEC ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

: VECS-NEW ( -- )
   NEW-VEC TOKEN-V !  NEW-VEC TEXT-V !  NEW-VEC MODULUS-V !
   NEW-VEC EXPONENT-V !  NEW-VEC SIG-V ! ;

: VECS-DELETE ( -- )
   TOKEN-V @ VEC:DELETE  TEXT-V @ VEC:DELETE
   MODULUS-V @ VEC:DELETE  EXPONENT-V @ VEC:DELETE
   SIG-V @ VEC:DELETE ;

: CLAIMS$ ( -- str ) S\" {\"sub\":\"jws-test\"}" ;
: PREFIX$ ( -- str ) s" ab" ;

\ The base64url text decoded into the vector, emptied first.
: DECODED ( str ^VEC:vector<u8> -- str )
   {: s:str out:^ :}
   out 0 VEC:RESIZE
   s out BASE64:DECODE-URL+
   out VEC:BYTES ;

\ The first '.' at or after from, else the text's length.
: DOT ( str n -- n )
   {: s:str from:n :}
   s STR:LEN from ?do
      s STR:DATA i + c@ [char] . = if i unloop exit then
   loop s STR:LEN ;

: PART ( str n n -- str )
   {: s:str a:n b:n :}
   s STR:DATA a + b a - >str ;

\ The token after the prefix, signed under kid k1.
: SIGNED$ ( -- str )
   TOKEN-V @ {: v:^ :}
   v 0 VEC:RESIZE  PREFIX$ v VEC:APPEND
   CLAIMS$ s" k1" JWS-FIXTURE:PEM$ v JWS:RS256+
   v VEC:BYTES {: all:str :}
   all PREFIX$ STR:LEN all STR:LEN PART ;

: VERIFIES ( str n n -- )
   {: t:str d2:n e:n :}
   JWS-FIXTURE:MODULUS$ MODULUS-V @ DECODED
   JWS-FIXTURE:EXPONENT$ EXPONENT-V @ DECODED
   t STR:DATA d2 >str
   t d2 1+ e PART SIG-V @ DECODED
   CRYPTO:RS256-VERIFY? TTRUE ;

: HEADER-WANT$ ( -- str )
   S\" {\"alg\":\"RS256\",\"kid\":\"k1\",\"typ\":\"JWT\"}" ;

: TOKEN-CASE ( -- )
   SIGNED$ {: t:str :}
   t 0 DOT {: d1:n :}
   t d1 1+ DOT {: d2:n :}
   s" RS256+ keeps the bytes before it" T-LABEL
   TOKEN-V @ VEC:BYTES 0 PREFIX$ STR:LEN PART PREFIX$ T$=
   s" RS256+ verifies under the fixture's n and e" T-LABEL
   t d2 t STR:LEN VERIFIES
   s" RS256+'s header is alg, kid and typ" T-LABEL
   t 0 d1 PART TEXT-V @ DECODED HEADER-WANT$ T$=
   s" RS256+'s claims are the claims given" T-LABEL
   t d1 1+ d2 PART TEXT-V @ DECODED CLAIMS$ T$= ;

: KID$ ( -- str ) S\" a\"b\\c" ;

\ The header's kid member decoded into SIG-V.
: HEADER-KID$ ( str -- str )
   JSON:PARSE s" kid" JSON:FIND MATCH option
      none OF s" " ENDOF
      some OF
         dup JSON:STRING? TTRUE
         SIG-V @ 0 VEC:RESIZE
         SIG-V @ JSON:APPEND-STRING SIG-V @ VEC:BYTES
      ENDOF
   ;MATCH ;

: ESCAPE-CASE ( -- )
   s" RS256+ escapes a kid's quote and backslash" T-LABEL
   TOKEN-V @ {: v:^ :}
   v 0 VEC:RESIZE
   CLAIMS$ KID$ JWS-FIXTURE:PEM$ v JWS:RS256+
   v VEC:BYTES {: t:str :}
   t 0 t 0 DOT PART TEXT-V @ DECODED HEADER-KID$ KID$ T$= ;

: REJECT-CASE ( -- )
   s" RS256+ throws for no key, keeping the count" T-LABEL
   TOKEN-V @ {: v:^ :}
   v 0 VEC:RESIZE  PREFIX$ v VEC:APPEND
   [: CLAIMS$ s" k1" s" not a key" v JWS:RS256+ ;]
   CRYPTO:E-KEY TTHROWSQ
   v VEC:COUNT PREFIX$ STR:LEN T= ;

\ KEY-SET's text for kid k1, n AQ and e AQAB, in SIG-V.
: KEY-SET-WANT$ ( -- str )
   SIG-V @ {: w:^ :}
   w 0 VEC:RESIZE
   S\" {\"keys\":[{\"kty\":\"RSA\"," w VEC:APPEND
   S\" \"use\":\"sig\"," w VEC:APPEND
   S\" \"alg\":\"RS256\",\"kid\":\"k1\"," w VEC:APPEND
   S\" \"n\":\"AQ\",\"e\":\"AQAB\"}]}" w VEC:APPEND
   w VEC:BYTES ;

: KEY-SET-CASE ( -- )
   s" KEY-SET writes one RSA signing key's set" T-LABEL
   WRITER TEXT-V @ JSON:OPEN
   s" k1" s" AQ" s" AQAB" JWS:KEY-SET JSON:WRITTEN$
   KEY-SET-WANT$ T$=
   WRITER JSON:CLOSE ;

: RUN ( -- )
   VECS-NEW
   TOKEN-CASE
   ESCAPE-CASE
   REJECT-CASE
   KEY-SET-CASE
   VECS-DELETE ;

T-RESET
RUN
T-REPORT

;package
