\ sha256.f - SHA-256 digests as text, over the engine's SHA-256
\ (src/core/sha256.f). STORAGE CLASS. CALLER-OWNED: each call takes its context
\ from MEM and releases it before it returns, so tasks hash at once.

require src/lib/memory.f
require src/lib/span.f
require src/lib/vector.f

package SHA256

$20 constant DIGEST-BYTES
$40 constant HEX-BYTES

\ The scratch bytes hold the context, then the digest; the vector grows only
\ once the digest is done, so the string may lie in it.
: HEXED ( str ^VEC:vector<u8> ^u8 NUMBER:alloc-byte-len -- )
   drop {: s:str v:^ ctx:^ :}
   ctx SHA256-CTX-BYTES + {: dg:^ :}
   ctx s dg SHA256-IN
   v HEX-BYTES VEC:EXTEND SPAN:$ STR:DATA {: hex:^ :}
   dg hex SHA256>HEX ;

public

\ The string and the vector its SHA-256 is appended to, as 64 lowercase hex
\ digits.
: HEX+ ( str ^VEC:vector<u8> -- )
   SHA256-CTX-BYTES DIGEST-BYTES + MEM:BYTES-ALLOC-LEN
   [: HEXED ;] MEM:WITH-BYTES ;

;package
