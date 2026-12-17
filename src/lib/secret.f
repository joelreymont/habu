\ secret.f - credential storage, package SECRET: the native desktop store
\ (src/lib/secret/macos.f, src/lib/secret/windows.f; src/lib/secret/linux.f
\ reads and writes, its ERASE throws E-CONFIG) unless the host binds its own
\ with STORE!. No plaintext fallback, and no key material enters a
\ diagnostic; calls are synchronous and may block on the store.
\ Every word throws E-CONFIG for an identifier that is empty, holds a NUL or is
\ malformed UTF-8, before the store is called. A found item is appended to the
\ caller's vector, which the caller makes over HEAP:WIPING.
\ STORAGE CLASS. PROCESS-WIDE: the store binding, written before use and only
\ read afterwards. CALLER-OWNED: each native call's request record.
require src/lib/error.f
require src/lib/span.f
require src/lib/memory.f
require src/lib/ffi-abi.f
require src/lib/utf8-scalar.f
require src/lib/vector.f

package SECRET
public

-9500 constant E-FIRST
-9509 constant E-LAST
-9500 s" an identifier was rejected, or no store is bound or able to do the operation: a person must fix it"
   ERROR:CODE E-CONFIG
-9501 s" the store failed or rejected an access" ERROR:CODE E-ACCESS
-9503 s" a bound store did not answer: it may answer later" ERROR:FAULT E-UNAVAILABLE

private

\ This mapping exists for one call. Opaque native handles are never dereferenced.
\ dest is READ's vector and data/len WRITE's value, borrowed from the caller.
STRUCTURE request DERIVE addr
   FIELD service ^u8
   FIELD service-len n
   FIELD account ^u8
   FIELD account-len n
   FIELD dest ^VEC:vector<u8>
   FIELD data ^u8
   FIELD len n
   FIELD query n
   FIELD attrs n
   FIELD list n
   FIELD service-obj n
   FIELD account-obj n
   FIELD value n
   FIELD error n
   FIELD size n
   FIELD found bool
   FIELD library n
   FIELD library2 n
;STRUCTURE

CAST: >REQUEST ( ^u8 -- ^request )
CAST: REQUEST>BYTES ( ^request -- ^u8 )
CAST: >BYTES ( n -- ^u8 )

: INPUT ( str -- )
   {: s:str :}
   s STR:LEN 0 <= s STR:DATA 0= or if E-CONFIG throw then
   s STR:LEN 0 ?do s STR:DATA i + c@ 0= if E-CONFIG throw then loop
   s UTF8:VALID? 0= if E-CONFIG throw then ;

: COPY-VALUE ( str ^request -- )
   {: s:str req:^ :}
   s STR:LEN 0 < if E-ACCESS throw then
   s req REQUEST-DEST @ VEC:APPEND
   true req REQUEST-FOUND ! ;

defer NATIVE-READ ( ^request -- )
defer NATIVE-WRITE ( ^request -- )
defer NATIVE-ERASE ( ^request -- )
defer NATIVE-CLOSE ( ^request -- )

: NO-STORE ( ^request -- )
   drop E-CONFIG throw ;
: NO-CLOSE ( ^request -- ) drop ;
\ Throws a native failure n, a missing library as E-CONFIG; 0 throws nothing.
: NATIVE-FAIL ( n -- ) {: code:n :}
   code 0= if exit then
   code E-FFI-DLSYM = code E-FFI-DLOPEN = or if E-CONFIG throw then
   code throw ;
: INSTALL-DEFAULT ( -- )
   ['] NO-STORE is NATIVE-READ
   ['] NO-STORE is NATIVE-WRITE
   ['] NO-STORE is NATIVE-ERASE
   ['] NO-CLOSE is NATIVE-CLOSE ;
INSTALL-DEFAULT


\ A zeroed request for checked identifiers; REQ-FREE releases it.
: REQ-OPEN ( str str -- ^request )
   {: service:str account:str :}
   REQUEST-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-SPAN SPAN:$ STR:DATA >REQUEST {: req:^ :}
   service STR:DATA req REQUEST-SERVICE ! service STR:LEN req REQUEST-SERVICE-LEN !
   account STR:DATA req REQUEST-ACCOUNT ! account STR:LEN req REQUEST-ACCOUNT-LEN !
   req ;


: REQ-FREE ( ^request -- )
   REQUEST>BYTES REQUEST-BYTES SPAN:MAKE MEM:FREE-SPAN ;

\ Closes the native handles and frees the request after an operation that
\ ended with code n, then throws the operation's failure, else the close's.
: REQ-CLOSE ( ^request n -- )
   {: req:^ code:n :}
   req [: dup NATIVE-CLOSE ;] catch {: close-code:n :}
   drop
   req REQ-FREE
   code NATIVE-FAIL
   close-code NATIVE-FAIL ;

\ A value's copies inside the native store or its framework are not Habu's.
: OS-READ ( str str ^VEC:vector<u8> -- bool )
   {: service:str account:str dest:^ :}
   service account REQ-OPEN {: req:^ :}
   dest req REQUEST-DEST !
   req [: dup NATIVE-READ ;] catch {: code:n :}
   drop
   req REQUEST-FOUND @
   req code REQ-CLOSE ;


: OS-WRITE ( str str str -- )
   {: service:str account:str value:str :}
   service account REQ-OPEN {: req:^ :}
   value STR:DATA req REQUEST-DATA ! value STR:LEN req REQUEST-LEN !
   req [: dup NATIVE-WRITE ;] catch {: code:n :}
   drop
   req code REQ-CLOSE ;


: OS-ERASE ( str str -- bool )
   REQ-OPEN {: req:^ :}
   req [: dup NATIVE-ERASE ;] catch {: code:n :}
   drop
   req REQUEST-FOUND @
   req code REQ-CLOSE ;

TYPED-VARIABLE STORE-READ [ &str &str &^VEC:vector<u8> -- bool ]
TYPED-VARIABLE STORE-WRITE [ &str &str &str -- ]
TYPED-VARIABLE STORE-ERASE [ &str &str -- bool ]
: INSTALL-OS ( -- )
   ['] OS-READ STORE-READ ! ['] OS-WRITE STORE-WRITE ! ['] OS-ERASE STORE-ERASE ! ;
INSTALL-OS

public

\ Binds a host store, once, before any task uses SECRET: one global cell. Each
\ xt owes its word's contract, copies bytes it keeps and logs no key material.
: STORE! ( [ &str &str &^VEC:vector<u8> -- bool ] [ &str &str &str -- ] [ &str &str -- bool ] -- )
   STORE-ERASE ! STORE-WRITE ! STORE-READ ! ;


\ The store bound now, as STORE! takes it: a host that binds another keeps it
\ to use beside that one. Run directly, its xts skip the checks READ, WRITE
\ and ERASE make first.
: STORE@ ( -- [ &str &str &^VEC:vector<u8> -- bool ] [ &str &str &str -- ] [ &str &str -- bool ] )
   STORE-READ @ STORE-WRITE @ STORE-ERASE @ ;


\ Appends a found item, its room reserved before its first byte lands. A miss or
\ a throw leaves the elements as they were. Neither identifier may lie in dest.
: READ ( str str ^VEC:vector<u8> -- bool )
   {: service:str account:str dest:^ :}
   service INPUT account INPUT
   dest VEC:COUNT {: held:n :}
   [: service account dest STORE-READ @ execute ;] catch
   {: found code:n :}
   code 0= if found if true exit then then
   dest held VEC:RESIZE-N
   code 0<> if code throw then
   false ;


\ Creates the item or replaces an existing item's value in place, without a
\ duplicate (on macOS its access control stays). The value may be empty or hold
\ NULs; a negative length or a null address throws E-CONFIG. The caller keeps the bytes.
: WRITE ( str str str -- )
   {: service:str account:str value:str :}
   value STR:LEN 0 < value STR:DATA 0= or if E-CONFIG throw then
   service INPUT account INPUT
   service account value STORE-WRITE @ execute ;


\ Removes the item; a missing item returns false.
: ERASE ( str str -- bool )
   {: service:str account:str :}
   service INPUT account INPUT
   service account STORE-ERASE @ execute ;

;package

HB-TARGET-MACOS? [if] require src/lib/secret/macos.f [then]
HB-TARGET-LINUX? [if] require src/lib/secret/linux.f [then]
HB-TARGET-WINDOWS? [if] require src/lib/secret/windows.f [then]
