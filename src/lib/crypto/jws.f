\ crypto/jws.f - RS256 compact JWS (RFC 7515) and the JWK Set (RFC 7517) a
\ verifier reads its key from. RS256+'s protected header is
\ {"alg":"RS256","kid":<kid>,"typ":"JWT"}, its signature over the first two
\ segments; on a throw the vector's count is what it was. A key's rotation,
\ storage and selection belong to the caller.
\ STORAGE CLASS. CALLER-OWNED: no state is kept. RS256+'s scratch, the
\ header then the signature, lies in a vector each call makes on the heap
\ allocator and deletes, and the header's writer in a HEADER-W record.

require src/lib/heap.f
require src/lib/vector.f
require src/lib/base64.f
require src/lib/json/write.f
require src/lib/crypto/evp.f

package JWS
private

: NEW-BYTES ( -- ^VEC:vector<u8> )
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

HEAP HEADER-W JSON:writer

: HEADER-OBJECT ( ^JSON:writer str -- ^JSON:writer )
   {: kid:str :}
   JSON:WRITE-OBJECT-START
   s" alg" s" RS256" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" kid" kid JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" typ" s" JWT" JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

\ The header's JSON text in the scratch vector, written before the token's
\ vector grows, so the kid may lie in that vector.
: HEADER! ( str ^VEC:vector<u8> -- )
   {: kid:str buf:^ :}
   HEADER-W-NEW {: w:^ :}
   [: w buf JSON:OPEN kid HEADER-OBJECT JSON:CLOSE ;]
   [: w HEADER-W-RELEASE ;] finally ;

: SIGNING-INPUT+ ( str str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: claims:str kid:str v:^ buf:^ :}
   kid buf HEADER!
   buf VEC:BYTES v BASE64:ENCODE-URL+
   [char] . v VEC:PUSH c!
   claims v BASE64:ENCODE-URL+ ;

\ The signature over the vector's bytes from at on, appended as the third
\ segment.
: SIGNATURE+ ( str n ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: pem:str at:n v:^ buf:^ :}
   buf 0 VEC:RESIZE
   v at VEC:AT v VEC:COUNT at - >str {: msg:str :}
   pem msg buf CRYPTO:RS256-SIGN
   [char] . v VEC:PUSH c!
   buf VEC:BYTES v BASE64:ENCODE-URL+ ;

public

\ The claims signed under the kid with the PEM, unencrypted PKCS#8, appended
\ as a compact JWS; claims and PEM lie outside the vector, which may move.
: RS256+ ( str str str ^VEC:vector<u8> -- )
   {: claims:str kid:str pem:str v:^ :}
   v VEC:COUNT {: old:n :}
   NEW-BYTES {: buf:^ :}
   [: claims kid v buf SIGNING-INPUT+
      pem old v buf SIGNATURE+ ;]
   catch {: rc:n :}
   buf VEC:DELETE
   rc 0<> if v old VEC:RESIZE-N rc throw then ;

\ The JWK Set of one RSA signing key: its kid, then n and e as base64url text.
: KEY-SET ( ^JSON:writer str str str -- ^JSON:writer )
   {: kid:str modulus:str exponent:str :}
   JSON:WRITE-OBJECT-START
   s" keys" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START JSON:WRITE-OBJECT-START
   s" kty" s" RSA" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" use" s" sig" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" alg" s" RS256" JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" kid" kid JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" n" modulus JSON:WRITE-FIELD-S JSON:WRITE-COMMA
   s" e" exponent JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END JSON:WRITE-ARRAY-END
   JSON:WRITE-OBJECT-END ;

;package
