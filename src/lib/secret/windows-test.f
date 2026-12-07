\ E2E against the user's Credential Manager via the public SECRET words, dummy
\ items only, every target `habu-secret-test-` and a per-run nonce, erased
\ even when a case fails. A windows-x86-64 program: build it and run its MAIN
\ by hand; it writes the user's credentials, so it runs in no suite. Fails on:
\ a lost, truncated or stale value; an erase that leaves or misreports; an item
\ stored under another target, type, UserName or persistence; a value past
\ 2560 bytes stored; another pair's credential read, replaced or erased; an
\ identifier past Credential Manager's limit not E-CONFIG.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/secret.f
require src/lib/test/assert.f
require src/lib/codegen.f
require src/lib/time.f
require src/lib/string.f
require src/lib/vector.f
require src/lib/heap.f
require src/lib/le.f
require src/lib/ffi-abi.f
require src/lib/utf16.f

package SECRET-WINDOWS-E2E
private

LIBRARY ADVAPI32.dll
FUNCTION: CRED-READ CredReadW ( ^u8 n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: CRED-WRITE CredWriteW ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: CRED-DELETE CredDeleteW ( ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: CRED-FREE CredFree ( n -- ) ;FUNCTION

1168 constant ERROR-NOT-FOUND
\ CREDENTIALW's x64 layout: byte offsets of the fields set or read, and its size.
4 constant CRED-TYPE
8 constant CRED-TARGET
32 constant CRED-BLOB-SIZE
40 constant CRED-BLOB
48 constant CRED-PERSIST
72 constant CRED-USER
80 constant CRED-BYTES

CAST: >BYTES ( n -- ^u8 )

CODEGEN:BUFFER TEST-SERVICE
CODEGEN:BUFFER TEST-UPPER
CODEGEN:BUFFER TEST-LOWER
CODEGEN:BUFFER TEST-SLASH
CODEGEN:BUFFER TEST-ESCAPED
CODEGEN:BUFFER TEST-LONG
TYPED-VARIABLE TEST-OUT ^VEC:vector<u8>
TYPED-VARIABLE TEST-WIDE ^VEC:vector<u8>
TYPED-VARIABLE TEST-USER ^VEC:vector<u8>
CRED-BYTES BUFFER: RAW
variable RAW-FOUND
2561 BUFFER: BIG

: SERVICE$ ( -- str ) TEST-SERVICE CODEGEN:CONTENTS ;
: UPPER$ ( -- str ) TEST-UPPER CODEGEN:CONTENTS ;
: LOWER$ ( -- str ) TEST-LOWER CODEGEN:CONTENTS ;
: SLASH$ ( -- str ) TEST-SLASH CODEGEN:CONTENTS ;
: ESCAPED$ ( -- str ) TEST-ESCAPED CODEGEN:CONTENTS ;
\ 32765 bytes: with `/` and a one-byte account, a 32767-unit TargetName.
: LONG-SERVICE$ ( -- str ) TEST-LONG CODEGEN:CONTENTS ;
: LONG-ACCOUNT$ ( -- str ) LONG-SERVICE$ STR:DATA 513 >str ;
: MAX-ACCOUNT$ ( -- str ) LONG-SERVICE$ STR:DATA 512 >str ;
: MAX-SERVICE$ ( -- str ) LONG-SERVICE$ STR:DATA 32764 >str ;
: OUT ( -- ^VEC:vector<u8> ) TEST-OUT @ ;
: OUT$ ( -- str ) OUT VEC:BYTES ;
: WIDE ( -- ^VEC:vector<u8> ) TEST-WIDE @ ;
: USER ( -- ^VEC:vector<u8> ) TEST-USER @ ;
: CLEAR-OUT ( -- ) OUT 0 VEC:RESIZE ;

: TEST-NAMES ( -- )
   TEST-SERVICE CODEGEN:RESET
   s" habu-secret-test-" TEST-SERVICE CODEGEN:APPEND-STRING
   getpid TEST-SERVICE CODEGEN:APPEND-DECIMAL
   s" -" TEST-SERVICE CODEGEN:APPEND-STRING
   TIME:MONO-NS TEST-SERVICE CODEGEN:APPEND-DECIMAL ;

: SERVICE+ ( str ^n -- )
   {: suffix:str buf:^ :}
   buf CODEGEN:RESET
   SERVICE$ buf CODEGEN:APPEND-STRING suffix buf CODEGEN:APPEND-STRING ;

: TEST-VARIANTS ( -- )
   s" -A" TEST-UPPER SERVICE+
   s" -a" TEST-LOWER SERVICE+
   s" /q%2F" TEST-SLASH SERVICE+
   s" %2Fq%252F" TEST-ESCAPED SERVICE+
   s" -" TEST-LONG SERVICE+
   begin TEST-LONG CODEGEN:CONTENTS STR:LEN 32765 < while
      [char] a TEST-LONG CODEGEN:APPEND-BYTE
   repeat ;

\ The text as NUL-terminated UTF-16 in the vector, replacing what it held.
: WIDE! ( str ^VEC:vector<u8> -- )
   {: text:str v:^ :}
   v 0 VEC:RESIZE
   text v UTF16:APPEND-UTF8>LE
   s\" \x00\x00" v VEC:APPEND ;

: TARGET! ( str str -- )
   {: service:str account:str :}
   WIDE 0 VEC:RESIZE
   service WIDE UTF16:APPEND-UTF8>LE
   s" /" WIDE UTF16:APPEND-UTF8>LE
   account WIDE UTF16:APPEND-UTF8>LE
   s\" \x00\x00" WIDE VEC:APPEND ;

: WIDE-AT ( ^VEC:vector<u8> -- n ) VEC:BYTES STR:DATA FFI:>CELL ;

\ The generic credential at `service/account`, whatever its UserName, into
\ RAW-FOUND, which RAW-FREE frees; false when there is none.
: RAW-READ ( str str -- bool )
   TARGET! WIDE VEC:BYTES STR:DATA 1 0 RAW-FOUND BYTE-VIEW CRED-READ 0 <> ;

: RAW-FREE ( -- ) RAW-FOUND @ CRED-FREE 0 RAW-FOUND ! ;

: RAW-AT ( n -- ^u8 ) RAW-FOUND @ >BYTES + ;

: RAW-VALUE$ ( -- str )
   CRED-BLOB RAW-AT CELL-VIEW @ >BYTES CRED-BLOB-SIZE RAW-AT LE:U32@ >str ;

\ The found credential's UserName as UTF-8 in OUT, replacing what it held, or an
\ empty string, OUT untouched, when it has none.
: RAW-USER$ ( -- str )
   CRED-USER RAW-AT CELL-VIEW @ dup 0= if drop s" " exit then >BYTES {: name:^ :}
   0 begin name over + LE:U16@ 0<> while 2 + repeat {: len:n :}
   CLEAR-OUT name len >str OUT UTF16:APPEND-LE>UTF8 OUT$ ;

\ Deletes a generic credential at `service/account` whatever its UserName: 0
\ when it is deleted or missing, else GetLastError's code.
: RAW-ERASE ( str str -- n )
   TARGET! WIDE VEC:BYTES STR:DATA 1 0 CRED-DELETE 0 <> if 0 exit then
   FFI:ERRNO dup ERROR-NOT-FOUND = if drop 0 then ;

\ A credential at the account's target whose UserName is `intruder`.
: FOREIGN-WRITE ( str -- )
   SERVICE$ swap TARGET!
   s" intruder" USER WIDE!
   1 RAW CRED-TYPE + LE:U32!
   WIDE WIDE-AT RAW CRED-TARGET + CELL-VIEW !
   s" foreign" {: value:str :}
   value STR:LEN RAW CRED-BLOB-SIZE + LE:U32!
   value STR:DATA FFI:>CELL RAW CRED-BLOB + CELL-VIEW !
   2 RAW CRED-PERSIST + LE:U32!
   USER WIDE-AT RAW CRED-USER + CELL-VIEW !
   s" a raw CredWriteW makes another account's credential" T-LABEL
   RAW 0 CRED-WRITE 0 <> TTRUE ;

: KEEP ( n n -- n ) over 0 <> if drop else nip then ;

\ Every account the cases write is erased and OUT cleared even when an erase
\ fails; a failure is reported.
: TEST-CLEANUP ( -- )
   SERVICE$ s" round" RAW-ERASE
   SERVICE$ s" empty" RAW-ERASE KEEP
   SERVICE$ s" nul" RAW-ERASE KEEP
   SERVICE$ s" max" RAW-ERASE KEEP
   SERVICE$ s" over" RAW-ERASE KEEP
   SERVICE$ s" taken" RAW-ERASE KEEP
   UPPER$ s" case" RAW-ERASE KEEP
   LOWER$ s" case" RAW-ERASE KEEP
   ESCAPED$ s" c" RAW-ERASE KEEP
   SERVICE$ MAX-ACCOUNT$ RAW-ERASE KEEP
   MAX-SERVICE$ s" x" RAW-ERASE KEEP
   SERVICE$ s" q%2F/c" RAW-ERASE KEEP {: first:n :}
   CLEAR-OUT
   s" every test credential is erased" T-LABEL first 0 T= ;

: TEST-FOUND ( str str str -- )
   {: service:str account:str expected:str :}
   service account OUT SECRET:READ TTRUE
   OUT VEC:COUNT expected STR:LEN T=
   OUT$ expected STR:= TTRUE
   CLEAR-OUT ;

: TEST-MISSING ( str str -- )
   OUT SECRET:READ TFALSE OUT VEC:COUNT 0 T= ;

: TEST-SHAPE ( -- )
   s" the item is a generic credential at service/account" T-LABEL
   SERVICE$ s" round" RAW-READ dup TTRUE 0= if exit then
   s" its UserName is the account" T-LABEL
   RAW-USER$ s" round" T$=
   s" it persists on the local machine" T-LABEL
   CRED-PERSIST RAW-AT LE:U32@ 2 T=
   s" its blob is the value" T-LABEL
   RAW-VALUE$ s" first" T$=
   RAW-FREE CLEAR-OUT ;

: TEST-ROUND ( -- )
   s" a write then read gives the value back" T-LABEL
   SERVICE$ s" round" s" first" SECRET:WRITE
   SERVICE$ s" round" s" first" TEST-FOUND
   TEST-SHAPE
   s" an overwrite replaces the value" T-LABEL
   SERVICE$ s" round" s" second value" SECRET:WRITE
   SERVICE$ s" round" s" second value" TEST-FOUND
   s" an erase removes the item and answers true" T-LABEL
   SERVICE$ s" round" SECRET:ERASE TTRUE
   SERVICE$ s" round" TEST-MISSING
   s" a second erase answers false" T-LABEL
   SERVICE$ s" round" SECRET:ERASE TFALSE ;

: TEST-BYTES ( -- )
   s" an empty value is found and appends no byte" T-LABEL
   SERVICE$ s" empty" s" " SECRET:WRITE
   SERVICE$ s" empty" s" " TEST-FOUND
   s" a value holding NULs keeps every byte" T-LABEL
   SERVICE$ s" nul" s\" \x00a\x00\x00b\x00" SECRET:WRITE
   SERVICE$ s" nul" s\" \x00a\x00\x00b\x00" TEST-FOUND ;

: TEST-SIZE ( -- )
   2561 0 ?do i 251 mod >U8 BIG i + c! loop
   s" a 2560-byte value round-trips" T-LABEL
   SERVICE$ s" max" BIG 2560 >str SECRET:WRITE
   SERVICE$ s" max" BIG 2560 >str TEST-FOUND
   s" a 2561-byte value is E-CONFIG and stores nothing" T-LABEL
   [: SERVICE$ s" over" BIG 2561 >str SECRET:WRITE ;] SECRET:E-CONFIG TTHROWSQ
   SERVICE$ s" over" TEST-MISSING ;

: TEST-FOREIGN ( -- )
   s" taken" FOREIGN-WRITE
   s" a read does not find another account's credential" T-LABEL
   SERVICE$ s" taken" TEST-MISSING
   s" a write over another account's credential is E-ACCESS" T-LABEL
   [: SERVICE$ s" taken" s" mine" SECRET:WRITE ;] SECRET:E-ACCESS TTHROWSQ
   s" an erase of another account's credential is E-ACCESS" T-LABEL
   [: SERVICE$ s" taken" SECRET:ERASE drop ;] SECRET:E-ACCESS TTHROWSQ
   s" another account's credential stays as it was" T-LABEL
   SERVICE$ s" taken" RAW-READ dup TTRUE 0= if exit then
   RAW-USER$ s" intruder" T$=
   RAW-VALUE$ s" foreign" T$=
   RAW-FREE CLEAR-OUT ;

: TEST-CASE ( -- )
   UPPER$ s" case" s" upper" SECRET:WRITE
   s" a read of a service differing only in case does not find" T-LABEL
   LOWER$ s" case" TEST-MISSING
   s" a write to a service differing only in case is E-ACCESS" T-LABEL
   [: LOWER$ s" case" s" lower" SECRET:WRITE ;] SECRET:E-ACCESS TTHROWSQ
   s" an erase of a service differing only in case is E-ACCESS" T-LABEL
   [: LOWER$ s" case" SECRET:ERASE drop ;] SECRET:E-ACCESS TTHROWSQ
   s" the other case's item stays as it was" T-LABEL
   UPPER$ s" case" RAW-READ dup TTRUE 0= if exit then
   RAW-USER$ s" case" T$=
   RAW-VALUE$ s" upper" T$=
   RAW-FREE CLEAR-OUT ;

: TEST-LIMITS ( -- )
   s" a 513-unit account is E-CONFIG on READ, WRITE and ERASE" T-LABEL
   [: SERVICE$ LONG-ACCOUNT$ OUT SECRET:READ drop ;] SECRET:E-CONFIG TTHROWSQ
   [: SERVICE$ LONG-ACCOUNT$ s" v" SECRET:WRITE ;] SECRET:E-CONFIG TTHROWSQ
   [: SERVICE$ LONG-ACCOUNT$ SECRET:ERASE drop ;] SECRET:E-CONFIG TTHROWSQ
   s" a 32767-unit TargetName is E-CONFIG on READ, WRITE and ERASE" T-LABEL
   [: LONG-SERVICE$ s" x" OUT SECRET:READ drop ;] SECRET:E-CONFIG TTHROWSQ
   [: LONG-SERVICE$ s" x" s" v" SECRET:WRITE ;] SECRET:E-CONFIG TTHROWSQ
   [: LONG-SERVICE$ s" x" SECRET:ERASE drop ;] SECRET:E-CONFIG TTHROWSQ
   s" a 512-unit account round-trips" T-LABEL
   SERVICE$ MAX-ACCOUNT$ s" v" SECRET:WRITE
   SERVICE$ MAX-ACCOUNT$ s" v" TEST-FOUND
   SERVICE$ MAX-ACCOUNT$ SECRET:ERASE TTRUE
   s" a 32766-unit TargetName round-trips" T-LABEL
   MAX-SERVICE$ s" x" s" v" SECRET:WRITE
   MAX-SERVICE$ s" x" s" v" TEST-FOUND
   MAX-SERVICE$ s" x" SECRET:ERASE TTRUE
   CLEAR-OUT ;

\ SLASH$ and `c` unescaped name the pair SERVICE$ and `q%2F/c`.
: TEST-ESCAPE ( -- )
   SERVICE$ s" q%2F/c" s" plain" SECRET:WRITE
   s" a service holding / and % round-trips" T-LABEL
   SLASH$ s" c" s" escaped" SECRET:WRITE
   SLASH$ s" c" s" escaped" TEST-FOUND
   s" its TargetName holds them as %2F and %25" T-LABEL
   ESCAPED$ s" c" RAW-READ dup TTRUE if
      RAW-VALUE$ s" escaped" T$= RAW-FREE CLEAR-OUT
   then
   s" the pair its unescaped form names keeps its item" T-LABEL
   SLASH$ s" c" SECRET:ERASE TTRUE
   SLASH$ s" c" TEST-MISSING
   SERVICE$ s" q%2F/c" s" plain" TEST-FOUND
   SERVICE$ s" q%2F/c" SECRET:ERASE TTRUE ;

: TEST-RUN ( -- )
   TEST-ROUND TEST-BYTES TEST-SIZE TEST-FOREIGN TEST-CASE TEST-LIMITS
   TEST-ESCAPE ;

: NEW-BYTES ( -- ^VEC:vector<u8> ) HEAP:ALLOCATOR 0 [type] u8 VEC:NEW ;

global
: MAIN ( -- )
   NEW-BYTES TEST-OUT ! NEW-BYTES TEST-WIDE ! NEW-BYTES TEST-USER !
   T-RESET TEST-NAMES TEST-VARIANTS
   [: TEST-RUN ;] [: TEST-CLEANUP ;] finally
   OUT VEC:DELETE WIDE VEC:DELETE USER VEC:DELETE
   T-REPORT ;
private
;package
