\ secret/windows.f - SECRET:READ, WRITE and ERASE through Credential Manager,
\ loaded by src/lib/secret.f on Windows. An item is the CRED_TYPE_GENERIC
\ credential whose TargetName is `service/account`, the service's `%` and `/`
\ written `%25` and `%2F`, and whose UserName is the account, persisted
\ CRED_PERSIST_LOCAL_MACHINE; its value is the CredentialBlob. CredReadW and
\ CredDeleteW match a TargetName ignoring case, so a credential whose TargetName
\ or UserName is not exactly the pair's is another pair's: READ does not find
\ it, WRITE and ERASE throw E-ACCESS. WRITE reads before it writes: a pair whose
\ TargetName differs only in case and writes between the two hides this item.
\ Contract: src/lib/secret.f.
HB-TARGET-WINDOWS? ?TARGET
require src/lib/secret.f
require src/lib/ffi-abi.f
require src/lib/le.f
require src/lib/memory.f
require src/lib/span.f
require src/lib/os-file.f

package SECRET
private

LIBRARY ADVAPI32.dll
FUNCTION: CRED-READ CredReadW ( ^u8 n n ^u8 -- i32 ) ;FUNCTION
FUNCTION: CRED-WRITE CredWriteW ( ^u8 n -- i32 ) ;FUNCTION
FUNCTION: CRED-DELETE CredDeleteW ( ^u8 n n -- i32 ) ;FUNCTION
FUNCTION: CRED-FREE CredFree ( n -- ) ;FUNCTION

1 constant CRED-GENERIC                \ CRED_TYPE_GENERIC
2 constant CRED-LOCAL-MACHINE          \ CRED_PERSIST_LOCAL_MACHINE
2560 constant CRED-BLOB-MAX            \ CRED_MAX_CREDENTIAL_BLOB_SIZE, bytes
1168 constant ERROR-NOT-FOUND
1312 constant ERROR-NO-SESSION  \ ERROR_NO_SUCH_LOGON_SESSION: no credential set
\ Credential Manager's limits in UTF-16 units, each NUL included.
32767 constant TARGET-UNITS   \ CRED_MAX_GENERIC_TARGET_NAME_LENGTH
513 constant USER-UNITS       \ CRED_MAX_USERNAME_LENGTH

\ CREDENTIALW's x64 layout: byte offsets of the fields set or read, and its size.
4 constant CRED-TYPE
8 constant CRED-TARGET
32 constant CRED-BLOB-SIZE
40 constant CRED-BLOB
48 constant CRED-PERSIST
72 constant CRED-USER
80 constant CRED-BYTES

: ESCAPED? ( n -- bool ) dup [char] % = swap [char] / = or ;

\ The service's bytes in the TargetName, where an escaped byte takes three.
: SERVICE-BYTES ( ^request -- n )
   {: req:^ :}
   req REQUEST-SERVICE-LEN @
   req REQUEST-SERVICE-LEN @ 0 ?do
      req REQUEST-SERVICE @ i + c@ ESCAPED? if 2 + then
   loop ;

\ REQUEST-QUERY's record, zeroed when mapped: the CREDENTIALW, TargetName and
\ UserName in UTF-16 at a unit per byte, then the TargetName in UTF-8.
: TEXT-BYTES ( ^request -- n )
   dup SERVICE-BYTES swap REQUEST-ACCOUNT-LEN @ + 2 + ;

: USER-BYTES ( ^request -- n ) REQUEST-ACCOUNT-LEN @ 1+ ;

: RECORD-BYTES ( ^request -- n )
   {: req:^ :}
   CRED-BYTES req TEXT-BYTES 3 * + req USER-BYTES 2 * + ;

: TARGET-AT ( ^request -- ^u8 ) REQUEST-QUERY @ >BYTES CRED-BYTES + ;

: USER-AT ( ^request -- ^u8 )
   {: req:^ :}
   req TARGET-AT req TEXT-BYTES 2 * + ;

: TEXT-AT ( ^request -- ^u8 )
   {: req:^ :}
   req USER-AT req USER-BYTES 2 * + ;

\ A failed conversion is an identifier past Credential Manager's limit.
: CONVERTED ( n -- )
   0 <> if E-CONFIG throw then ;

\ `%2` and the digit at p; the address past them.
: PUT-ESCAPE ( ^u8 u8 -- ^u8 )
   {: p:^ digit:u8 :}
   [char] % p c! [char] 2 p 1+ c! digit p 2 + c! p 3 + ;

\ The byte at p, escaped; the address past it.
: PUT-ESCAPED ( ^u8 u8 -- ^u8 )
   {: p:^ c:u8 :}
   c [char] % = if p [char] 5 PUT-ESCAPE exit then
   c [char] / = if p [char] F PUT-ESCAPE exit then
   c p c! p 1+ ;

: WIN-OPEN ( ^request -- )
   {: req:^ :}
   req RECORD-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN SPAN:$ STR:DATA FFI:>CELL
      req REQUEST-QUERY !
   req TEXT-AT
   req REQUEST-SERVICE-LEN @ 0 ?do req REQUEST-SERVICE @ i + c@ PUT-ESCAPED loop
   [char] / over c! 1+ {: user:^ :}
   req REQUEST-ACCOUNT @ user req REQUEST-ACCOUNT-LEN @ BYTE-COPY
   req TEXT-AT req TARGET-AT req TEXT-BYTES TARGET-UNITS min
      OS-FILE:>WIDE-CAP CONVERTED
   user req USER-AT req USER-BYTES USER-UNITS min OS-FILE:>WIDE-CAP CONVERTED ;

\ CredReadW's credential goes to REQUEST-VALUE, which WIN-CLOSE frees.
: CRED-FOUND? ( ^request -- bool )
   {: req:^ :}
   req TARGET-AT CRED-GENERIC 0 req REQUEST-VALUE BYTE-VIEW CRED-READ 0 <> if
      true exit
   then
   FFI:ERRNO {: err:n :}
   err ERROR-NO-SESSION = if E-CONFIG throw then
   err ERROR-NOT-FOUND <> if E-ACCESS throw then
   false ;

: CRED-AT ( ^request n -- ^u8 )
   swap REQUEST-VALUE @ >BYTES + ;

\ The units at index i of the two strings.
: UNITS@ ( ^u8 ^u8 n -- n n )
   {: a:^ b:^ i:n :}
   a i 2 * + LE:U16@ b i 2 * + LE:U16@ ;

\ Whether the NUL-terminated UTF-16 strings are equal; reads neither past its NUL.
: SAME-WIDE? ( ^u8 ^u8 -- bool )
   {: have:^ want:^ :}
   0 begin
      dup have want rot UNITS@
      2dup <> if 2drop drop false exit then
      nip 0= if drop true exit then
      1+
   again ;

: OWNER? ( ^request -- bool )
   {: req:^ :}
   req CRED-TARGET CRED-AT CELL-VIEW @ >BYTES req TARGET-AT SAME-WIDE?
   0= if false exit then
   req CRED-USER CRED-AT CELL-VIEW @ {: name:n :}
   name 0= if false exit then
   name >BYTES req USER-AT SAME-WIDE? ;

: WIN-READ ( ^request -- )
   {: req:^ :}
   req WIN-OPEN
   req CRED-FOUND? 0= if exit then
   req OWNER? 0= if exit then
   req CRED-BLOB-SIZE CRED-AT LE:U32@ {: size:n :}
   \ An empty blob's pointer may be null.
   size 0= if s" " req COPY-VALUE exit then
   req CRED-BLOB CRED-AT CELL-VIEW @ >BYTES size >str req COPY-VALUE ;

: WIN-WRITE ( ^request -- )
   {: req:^ :}
   req REQUEST-LEN @ CRED-BLOB-MAX > if E-CONFIG throw then
   req WIN-OPEN
   req CRED-FOUND? if req OWNER? 0= if E-ACCESS throw then then
   req REQUEST-QUERY @ >BYTES {: rec:^ :}
   CRED-GENERIC rec CRED-TYPE + LE:U32!
   req TARGET-AT FFI:>CELL rec CRED-TARGET + CELL-VIEW !
   req REQUEST-LEN @ rec CRED-BLOB-SIZE + LE:U32!
   req REQUEST-DATA @ FFI:>CELL rec CRED-BLOB + CELL-VIEW !
   CRED-LOCAL-MACHINE rec CRED-PERSIST + LE:U32!
   req USER-AT FFI:>CELL rec CRED-USER + CELL-VIEW !
   rec 0 CRED-WRITE 0= if E-ACCESS throw then ;

\ A credential deleted after the read is missing, as one never written.
: WIN-ERASE ( ^request -- )
   {: req:^ :}
   req WIN-OPEN
   req CRED-FOUND? 0= if exit then
   req OWNER? 0= if E-ACCESS throw then
   req TARGET-AT CRED-GENERIC 0 CRED-DELETE 0 <> if true req REQUEST-FOUND ! exit then
   FFI:ERRNO ERROR-NOT-FOUND <> if E-ACCESS throw then ;

: WIN-CLOSE ( ^request -- )
   {: req:^ :}
   req REQUEST-VALUE @ dup 0 <> if CRED-FREE else drop then
   req REQUEST-QUERY @ dup 0 <> if
      >BYTES req RECORD-BYTES SPAN:MAKE MEM:FREE-SPAN
   else drop then ;

: INSTALL-WINDOWS ( -- )
   ['] WIN-READ is NATIVE-READ
   ['] WIN-WRITE is NATIVE-WRITE
   ['] WIN-ERASE is NATIVE-ERASE
   ['] WIN-CLOSE is NATIVE-CLOSE ;
INSTALL-WINDOWS
;package
