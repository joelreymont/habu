\ content-key.f - package CONTENT-KEY: manifest-hashed content cache keys, built
\ in one WITH-FOLD scope through a linear fold naming the scope's own storage,
\ so keys folded at overlapping times cannot mix bytes. Each fold owns a SHA-256
\ context (native bin/hb carries src/core/sha256.f) and retains no preimage; no
\ environment variable enters a key. STORAGE CLASS. SCOPE-OWNED: WITH-FOLD maps
\ the fold's state and releases it when the body returns or throws.

require src/lib/error.f
require src/lib/string.f
require src/lib/memory.f

package CONTENT-KEY

$54 constant CK-TEXT-TAG
$46 constant CK-FILE-TAG
$44 constant CK-DIGEST-TAG
$FFFF constant CK-FRAG-MAX       \ the two length bytes a text or file fragment carries

public

-6920 constant E-CK-FIRST
-6929 constant E-CK-LAST
-6920 s" a WITH-FOLD body returned with its own fold unfinalized: it finalized another scope's or handed its own out"
   ERROR:CODE E-CK-HANDLE

DEFLINEAR CONTENT-KEY:fold

private

\ A fold's scope bytes, by byte offset: the digest context at 0, the
\ file-digest context after it, then the binary digest FINAL-HEX renders, the
\ file digest FILE-NAMED+ folds, the one byte a tag or length is folded through
\ and the byte FINAL sets once it has finalized the fold.
32 constant DIGEST-LEN
SHA256-CTX-BYTES constant FILE-CTX-OFF
FILE-CTX-OFF SHA256-FILE-CTX-BYTES + constant DG-OFF
DG-OFF DIGEST-LEN + constant FILE-DG-OFF
FILE-DG-OFF DIGEST-LEN + constant BYTE-OFF
BYTE-OFF 1+ constant DONE-OFF
DONE-OFF 1+ constant SCOPE-LEN

\ A fold token is its scope's base; only these declarations cross it.
LINEAR: MINT ( ^u8 -- CONTENT-KEY:fold )
LINEAR: ERASE ( CONTENT-KEY:fold -- ^u8 )

: STATE ( CONTENT-KEY:fold -- CONTENT-KEY:fold ^u8 )
   ERASE dup MINT swap ;

: U8+ ( ^u8 n -- ) {: st:^ c:n :}
   c 0 < if E-STR-BOUNDS throw then
   c STR:BYTE-MAX > if E-STR-BOUNDS throw then
   c st BYTE-OFF + c!
   st st BYTE-OFF + 1 >str SHA256-FEED ;

: BYTES+ ( ^u8 str -- ) {: st:^ s:str :}
   st s SHA256-FEED ;

\ A fragment is its tag, its length in two little-endian bytes and its bytes:
\ FILE+ folds the file's name, and a path of PATH-CAP bytes has to fold whole.
: FRAG+ ( ^u8 n str -- ) {: st:^ tag:n s:str :}
   s STR:LEN 0 < if E-STR-BOUNDS throw then
   s STR:LEN CK-FRAG-MAX > if E-STR-BOUNDS throw then
   st tag U8+
   st s STR:LEN STR:BYTE-MAX and U8+
   st s STR:LEN 8 rshift U8+
   st s BYTES+ ;

: DIGEST-FRAG+ ( ^u8 ^u8 -- ) {: st:^ dg:^ :}
   st CK-DIGEST-TAG U8+
   st DIGEST-LEN U8+
   st dg DIGEST-LEN >str BYTES+ ;

: FILE-DIGEST! ( ^u8 str -- ) {: st:^ s:str :}
   st FILE-CTX-OFF + s st FILE-DG-OFF + SHA256-FILE-IN
   dup 0 <> if throw then drop ;

\ FINAL consumes whichever fold it is handed, and a nested body holds its outer
\ scope's fold as well as its own, so conservation alone admits a body that
\ finalizes the outer fold and hands its own back out. The mark tells the two
\ apart: a body that returns with its own scope unfinalized is rejected before
\ the scope releases the storage the escaped token names.
: FINAL! ( ^u8 -- )
   DONE-OFF + 1 swap c! ;

: FOLD-RUN ( R [ R CONTENT-KEY:fold -- S ] ^u8 NUM:alloc-byte-len -- S )
   drop {: body st:^ :}
   st SHA256-BEGIN
   0 st DONE-OFF + c!
   st MINT body execute
   st DONE-OFF + c@ 0= if E-CK-HANDLE throw then ;

public

\ The body finalizes the fold; the storage is released when the body returns or
\ throws. The checker rejects a body that drops its fold unfinalized or copies
\ it; a body that hands its own fold back out unfinalized is E-CK-HANDLE here.
: WITH-FOLD ( R [ R CONTENT-KEY:fold -- S ] -- S )
   SCOPE-LEN MEM:BYTES-ALLOC-LEN [: FOLD-RUN ;] MEM:WITH-BYTES ;

: TEXT+ ( CONTENT-KEY:fold str -- CONTENT-KEY:fold ) {: s:str :}
   STATE CK-TEXT-TAG s FRAG+ ;

: DIGEST+ ( CONTENT-KEY:fold ^u8 -- CONTENT-KEY:fold ) {: dg:^ :}
   STATE dg DIGEST-FRAG+ ;

\ Reads the physical path but folds the logical name, so a build naming sources
\ root-relative shares its key across identical trees in different workspaces.
: FILE-NAMED+ ( CONTENT-KEY:fold str str -- CONTENT-KEY:fold )
   {: s:str name:str :}
   STATE {: st:^ :}
   st CK-FILE-TAG name FRAG+
   st s FILE-DIGEST!
   st st FILE-DG-OFF + DIGEST-FRAG+ ;

\ Digests the file's current bytes on every call.
: FILE+ ( CONTENT-KEY:fold str -- CONTENT-KEY:fold ) {: s:str :}
   s s FILE-NAMED+ ;

: FINAL ( CONTENT-KEY:fold ^u8 -- ) {: dst:^ :}
   ERASE {: st:^ :}
   st dst SHA256-END
   st FINAL! ;

\ 64 lower-case hex digits.
: FINAL-HEX ( CONTENT-KEY:fold ^u8 -- ) {: hex:^ :}
   ERASE {: st:^ :}
   st st DG-OFF + SHA256-END
   st DG-OFF + hex SHA256>HEX
   st FINAL! ;

;package
