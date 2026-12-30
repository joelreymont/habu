\ secret/azure.f - SECRET:AZURE-BIND, a store over an Azure Key Vault's REST
\ API under the host's managed identity. Which store SECRET reads is the
\ host's choice (STORE!); this one serves each service it was bound for from
\ that service's own vault, an item being the vault secret the account names,
\ reads and writes, throws E-CONFIG for a service it was not bound for and
\ throws E-ACCESS for ERASE. An account that is not 1 to 127 letters, digits
\ or hyphens, Key Vault's secret names, is E-CONFIG before any request, and
\ so is a value to write that is not UTF-8, which a vault secret cannot hold.
\ A value read is held and served from memory for AZURE-HOLD-MS. The first
\ read after that asks the vault again, while others are served the held
\ value, so a secret rotated in the vault takes effect without a restart: a
\ found value takes the held one's place, a miss drops it, and a failure,
\ logged, leaves it served as long again. For an item not held, a miss or a
\ failure holds nothing, so the next read asks again. Each request takes
\ BEARER:IDENTITY-TOKEN's token for the vault from the metadata service at
\ the bound origin and sends it as Bearer on a handle of its own. A read
\ GETs <vault>/secrets/<account>?api-version=7.4: a 200's "value" string is
\ appended unless it holds a lone surrogate escape, a 404 is a miss. A write
\ PUTs there {"value":"<value>"} as application/json: a 200 holds the value
\ written in place of a held one, and the answer to a read begun before then
\ never replaces it; any other answer leaves the held value, though the vault
\ may have stored a write whose answer was lost. Two writes of one item at
\ once leave either's value held. For either, a lost transfer or a status a
\ retry may change is E-UNAVAILABLE, and anything else E-ACCESS, each logged
\ once tagged secret. The token's E-TRANSFER and E-UNAVAILABLE are
\ E-UNAVAILABLE, its E-REJECTED and E-RESPONSE E-ACCESS, which BEARER logged.
\ Contract: src/lib/secret.f. The vault URL is an origin alone, https or http
\ to a loopback IP literal, one trailing `/` allowed; the metadata origin is
\ an origin alone.
\ STORAGE CLASS. PROCESS-WIDE, held for the process's life: each bound
\ service's vault, its URL, service and metadata origin written by AZURE-BIND
\ before use; under AZURE-LOCK, the table of them and each one's held items,
\ a found or written item's account, value and the time its hold runs from;
\ AZURE-TIMEOUT-MS and AZURE-HOLD-MS, set at load and changed only by tests.
\ CALLER-OWNED: each request's staging vector, holding the token's line, the
\ URL and the answer, a read's fetched copy and a write's body, each over
\ HEAP:WIPING and deleted whatever the request does, its CURL handle, a
\ read's cursor and a write's JSON writer.
require src/lib/secret.f
require src/lib/net/bearer.f
require src/lib/net/curl.f
require src/lib/reason.f
require src/lib/uri.f
require src/lib/json.f
require src/lib/log.f
require src/lib/heap.f
require src/lib/string.f
require src/lib/task.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/json/read.f
require src/lib/json/write.f
require src/lib/utf8-scalar.f

package SECRET
private

127 constant AZURE-NAME-MAX         \ Key Vault's longest secret name
variable AZURE-TIMEOUT-MS           \ protective: the bound on one vault answer
10000 AZURE-TIMEOUT-MS !
variable AZURE-HOLD-MS              \ how long a value is served before the vault is asked again
300000 AZURE-HOLD-MS !
$40000 constant AZURE-ANSWER-CAP    \ protective: a 25 KB value as \u00XX escapes fits
HEAP AZURE-CURSOR JSON:cursor
HEAP AZURE-WRITER JSON:writer

\ A held item, each vector its own, and the TIME:MONO-NS its hold runs from:
\ when its value was held or, if later, when a read last asked for it again.
STRUCTURE azure-item DERIVE addr
   FIELD account ^VEC:vector<u8>
   FIELD value ^VEC:vector<u8>
   FIELD asked n
;STRUCTURE

\ What a read finds of an item: a value in its time, which it is given, none,
\ or one past its time, which this read marked at the instant and asks again.
ENUM azure-found
   VARIANT served ;VARIANT
   VARIANT absent ;VARIANT
   VARIANT due FIELD at n ;VARIANT
;ENUM

\ A bound service's vault; its items are searched in order, as a store serves
\ a handful.
STRUCTURE azure-vault DERIVE addr
   FIELD url ^VEC:vector<u8>
   FIELD service ^VEC:vector<u8>
   FIELD imds ^VEC:vector<u8>
   FIELD items ^VEC:vector<azure-item>
;STRUCTURE

HEAP AZURE-RECORD azure-vault

\ Null until the first bind; each record stays where it is as the table grows.
TYPED-VARIABLE AZURE-VAULTS ^VEC:vector<^azure-vault>
TASK:FACILITY AZURE-LOCK
AZURE-LOCK TASK:FACILITY-INIT

: AZURE-LOCKED ( R [ R -- S ] -- S )
   AZURE-LOCK TASK:GET [: AZURE-LOCK TASK:RELEASE ;] finally ;


\ A secret name Key Vault holds, which a URL path reads as one segment.
: AZURE-NAME? ( str -- bool )
   {: name:str :}
   name STR:LEN 1 < name STR:LEN AZURE-NAME-MAX > or if false exit then
   name STR:LEN 0 ?do
      name STR:DATA i + c@
      dup STR:ALNUM? swap [char] - = or
      0= if unloop false exit then
   loop
   true ;


\ Opens a failed request's ERROR line up to its reason; act is read or write.
: AZURE-LINE ( str str -- )
   {: act:str name:str :}
   LOG:ERROR s" secret" LOG:LINE
   s" cannot " LOG:TEXT+ act LOG:TEXT+ s"  the vault's secret " LOG:TEXT+
   name LOG:TEXT+ s" : " LOG:TEXT+ ;


: AZURE-CURL-FAULT ( str str CURL:code -- )
   {: act:str name:str rc:CURL:code :}
   act name AZURE-LINE
   s" curl " LOG:TEXT+ rc CURL:CODE>N LOG:INT+
   s" : " LOG:TEXT+ rc CURL:ERROR$ LOG:TEXT+ LOG:;LINE
   rc CURL:LOST? if E-UNAVAILABLE throw then
   E-ACCESS throw ;


: AZURE-SET ( str str CURL:status -- )
   {: act:str name:str st:CURL:status :}
   st MATCH CURL:status
      ok OF ENDOF
      failed OF {: rc:CURL:code :} act name rc AZURE-CURL-FAULT ENDOF
   ;MATCH ;


: AZURE-AUTH ( ^azure-vault ^VEC:vector<u8> -- )
   {: vault:^ buf:^ :}
   s" Authorization: Bearer " buf VEC:APPEND
   [: vault AZURE-VAULT-IMDS @ VEC:BYTES s" https://vault.azure.net" buf BEARER:IDENTITY-TOKEN ;]
   catch {: code:n :}
   code REASON:TEXT$ {: why:str :}
   code BEARER:E-TRANSFER = code BEARER:E-UNAVAILABLE = or
   if why E-UNAVAILABLE REASON:THROW then
   code BEARER:E-REJECTED = code BEARER:E-RESPONSE = or
   if why E-ACCESS REASON:THROW then
   code 0<> if code throw then ;


: AZURE-URL ( ^azure-vault str ^VEC:vector<u8> -- )
   {: vault:^ name:str buf:^ :}
   vault AZURE-VAULT-URL @ VEC:BYTES buf VEC:APPEND  s" /secrets/" buf VEC:APPEND
   name buf VEC:APPEND  s" ?api-version=7.4" buf VEC:APPEND ;


\ The handle copies each text, so the vector is emptied after each.
: AZURE-ASK ( CURL:handle ^azure-vault str str ^VEC:vector<u8> -- )
   {: h:CURL:handle vault:^ act:str name:str buf:^ :}
   act name  h buf VEC:BYTES CURL:HEADER+  AZURE-SET
   buf 0 VEC:RESIZE
   vault name buf AZURE-URL
   act name  h buf VEC:BYTES CURL:URL!  AZURE-SET
   buf 0 VEC:RESIZE
   act name  h AZURE-TIMEOUT-MS @ >MS CURL:TIMEOUT!  AZURE-SET ;


: AZURE-DECODE ( ^JSON:cursor ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: c:^ dest:^ buf:^ :}
   c buf VEC:BYTES JSON:READ-INIT
   JSON:READ-NEXT JSON:T-OBJ <> if JSON:READ-CLOSE false exit then
   s" value" JSON:READ-FIND-KEY 0= if JSON:READ-CLOSE false exit then
   JSON:READ-TOKEN JSON:T-STR <> if JSON:READ-CLOSE false exit then
   \ A lone surrogate escape cannot be a secret's exact bytes.
   JSON:READ-REPLACED? if JSON:READ-CLOSE false exit then
   dest JSON:READ-STR-APPEND
   JSON:READ-CLOSE true ;


: AZURE-PARSED? ( ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: dest:^ buf:^ :}
   AZURE-CURSOR-NEW {: c:^ :}
   [: [: c dest buf AZURE-DECODE ;] REASON:HIDDEN ;]
   [: c JSON:READ-DISPOSE c AZURE-CURSOR-RELEASE ;] finally ;


: AZURE-VALUE ( str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: name:str dest:^ buf:^ :}
   [: dest buf AZURE-PARSED? ;] catch {: found code:n :}
   code REASON:TEXT$ {: why:str :}
   code 0= if found if exit then then
   code 0<> code JSON:INPUT-FAULT? 0= and if code throw then
   s" read" name AZURE-LINE
   s" its 200 answer is not JSON holding a value string" LOG:TEXT+ LOG:;LINE
   why E-ACCESS REASON:THROW ;


\ A status the request fails on, logged; a 2xx answer's text is never
\ logged: it may hold the secret.
: AZURE-REFUSED ( CURL:http-status str str ^VEC:vector<u8> -- )
   {: st:CURL:http-status act:str name:str buf:^ :}
   st CURL:HTTP-STATUS>N {: code:n :}
   act name AZURE-LINE s" status " LOG:TEXT+ code LOG:INT+
   code 200 < code 299 > or if
      s" : " LOG:TEXT+ buf VEC:BYTES LOG:TEXT+
   then
   LOG:;LINE
   st CURL:UNAVAILABLE? if E-UNAVAILABLE throw then
   E-ACCESS throw ;


: AZURE-ANSWERED ( CURL:http-status str ^VEC:vector<u8> ^VEC:vector<u8>
   -- bool )
   {: st:CURL:http-status name:str dest:^ buf:^ :}
   st CURL:HTTP-STATUS>N {: code:n :}
   code 200 = if name dest buf AZURE-VALUE true exit then
   code 404 = if false exit then
   st s" read" name buf AZURE-REFUSED ;


: AZURE-PAST-CAP ( str -- )
   {: name:str :}
   s" read" name AZURE-LINE
   s" status 200 answered past " LOG:TEXT+ AZURE-ANSWER-CAP LOG:INT+
   s"  bytes" LOG:TEXT+ LOG:;LINE
   E-ACCESS throw ;


: AZURE-GET ( CURL:handle ^azure-vault str ^VEC:vector<u8>
   ^VEC:vector<u8> -- bool )
   {: h:CURL:handle vault:^ name:str dest:^ buf:^ :}
   h vault s" read" name buf AZURE-ASK
   h AZURE-ANSWER-CAP >LEN buf CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop name dest buf AZURE-ANSWERED ENDOF
      truncated OF drop {: st:CURL:http-status :}
         st CURL:HTTP-STATUS>N 200 = if name AZURE-PAST-CAP then
         st name dest buf AZURE-ANSWERED ENDOF
      failed OF {: rc:CURL:code :} s" read" name rc AZURE-CURL-FAULT ENDOF
   ;MATCH ;


: AZURE-FETCH ( ^azure-vault str ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: vault:^ name:str dest:^ buf:^ :}
   vault buf AZURE-AUTH
   CURL:INIT MATCH CURL:init-result
      ready OF {: h:CURL:handle :}
         [: h vault name dest buf AZURE-GET ;] [: h CURL:CLEANUP ;] finally ENDOF
      failed OF {: rc:CURL:code :} s" read" name rc AZURE-CURL-FAULT ENDOF
   ;MATCH ;


: AZURE-STAGED ( ^azure-vault str ^VEC:vector<u8> -- bool )
   {: vault:^ name:str got:^ :}
   HEAP:WIPING 0 [type] u8 VEC:NEW {: buf:^ :}
   [: vault name got buf AZURE-FETCH ;] [: buf VEC:DELETE ;] finally ;


: AZURE-COPY ( str ^ALLOC:allocator -- ^VEC:vector<u8> )
   {: text:str al:^ :}
   al 0 [type] u8 VEC:NEW {: v:^ :}
   text v VEC:APPEND v ;


\ The index of the held item whose account is the name, or -1.
: AZURE-FIND ( ^azure-vault str -- n )
   {: vault:^ name:str :}
   vault AZURE-VAULT-ITEMS @ {: items:^ :}
   items VEC:COUNT 0 ?do
      items i VEC:AT AZURE-ITEM-ACCOUNT @ VEC:BYTES name STR:=
      if i unloop exit then
   loop
   -1 ;


\ Appends the held item's value to dest; false when none is held.
: AZURE-SERVED? ( ^azure-vault str ^VEC:vector<u8> -- bool )
   {: vault:^ name:str dest:^ :}
   vault name AZURE-FIND {: k:n :}
   k 0 < if false exit then
   vault AZURE-VAULT-ITEMS @ k VEC:AT AZURE-ITEM-VALUE @ VEC:BYTES dest VEC:APPEND
   true ;


\ The table's room comes first, so the push cannot fail once the copies exist.
: AZURE-HOLD ( ^azure-vault str str -- )
   {: vault:^ name:str value:str :}
   vault AZURE-VAULT-ITEMS @ {: items:^ :}
   items  items VEC:COUNT 1+  VEC:RESERVE-N
   name HEAP:ALLOCATOR AZURE-COPY {: account:^ :}
   [: value HEAP:WIPING AZURE-COPY ;] catch {: code:n :}
   code 0<> if account VEC:DELETE code throw then
   {: copy:^ :}
   items VEC:PUSH {: item:^ :}
   account item AZURE-ITEM-ACCOUNT !
   copy item AZURE-ITEM-VALUE !
   TIME:MONO-NS item AZURE-ITEM-ASKED ! ;


\ Holds the fetched value unless another task held the item meanwhile;
\ dest gets the held value either way.
: AZURE-KEEP ( ^azure-vault str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: vault:^ name:str got:^ dest:^ :}
   vault name dest AZURE-SERVED? if exit then
   vault name got VEC:BYTES AZURE-HOLD
   got VEC:BYTES dest VEC:APPEND ;


\ The vault is asked with the lock not held, so reads of other items run
\ at once.
: AZURE-ASKED ( ^azure-vault str ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: vault:^ name:str got:^ dest:^ :}
   vault name got AZURE-STAGED 0= if false exit then
   [: vault name got dest AZURE-KEEP ;] AZURE-LOCKED
   true ;


\ What the read finds of the item, its held value appended to dest unless it
\ is due.
: AZURE-LOOK ( ^azure-vault str ^VEC:vector<u8> -- azure-found )
   {: vault:^ name:str dest:^ :}
   vault name AZURE-FIND {: k:n :}
   k 0 < if construct azure-found absent exit then
   vault AZURE-VAULT-ITEMS @ k VEC:AT AZURE-ITEM-ASKED {: asked:^ :}
   asked @ TIME:ELAPSED-MS AZURE-HOLD-MS @ < if
      vault name dest AZURE-SERVED? drop construct azure-found served exit
   then
   TIME:MONO-NS dup asked !  construct azure-found due ;


\ Holds the value for the item, in place of a held one; the copy comes first,
\ so a failed one leaves the held value.
: AZURE-REPLACE ( ^azure-vault str str -- )
   {: vault:^ name:str value:str :}
   vault name AZURE-FIND {: k:n :}
   k 0 < if vault name value AZURE-HOLD exit then
   value HEAP:WIPING AZURE-COPY {: copy:^ :}
   vault AZURE-VAULT-ITEMS @ k VEC:AT {: item:^ :}
   item AZURE-ITEM-VALUE @ VEC:DELETE  copy item AZURE-ITEM-VALUE !
   TIME:MONO-NS item AZURE-ITEM-ASKED ! ;


\ The held item at the index let go, the last one taking its place.
: AZURE-DROP ( ^azure-vault n -- )
   {: vault:^ k:n :}
   vault AZURE-VAULT-ITEMS @ {: items:^ :}
   items k VEC:AT {: item:^ :}
   item AZURE-ITEM-ACCOUNT @ VEC:DELETE  item AZURE-ITEM-VALUE @ VEC:DELETE
   items VEC:COUNT 1- {: end:n :}
   items end VEC:AT {: last:^ :}
   last AZURE-ITEM-ACCOUNT @ item AZURE-ITEM-ACCOUNT !
   last AZURE-ITEM-VALUE @ item AZURE-ITEM-VALUE !
   last AZURE-ITEM-ASKED @ item AZURE-ITEM-ASKED !
   items end VEC:RESIZE-N ;


\ Takes the vault's answer for the item asked for again at the instant, found
\ with the value or a miss, unless it was written or asked for again since.
: AZURE-RENEW ( ^azure-vault str n bool str -- )
   {: vault:^ name:str at:n found:bool value:str :}
   vault name AZURE-FIND {: k:n :}
   k 0 < if exit then
   vault AZURE-VAULT-ITEMS @ k VEC:AT AZURE-ITEM-ASKED @ at <> if exit then
   found if vault name value AZURE-REPLACE else vault k AZURE-DROP then ;


\ Whether the code is the request's failure, which its thrower logged and
\ which leaves a held value served.
: AZURE-FAILED? ( n -- bool ) dup E-UNAVAILABLE = swap E-ACCESS = or ;


\ Asks the vault again for the item marked at the instant, and appends the
\ value held then; the request's failure is thrown only when none is.
: AZURE-ASK-AGAIN ( ^azure-vault str n ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: vault:^ name:str at:n got:^ dest:^ :}
   [: vault name got AZURE-STAGED ;] catch {: found code:n :}
   code 0= if found {: hit:bool :}
      [: vault name at hit got VEC:BYTES AZURE-RENEW ;] AZURE-LOCKED
   else
      code AZURE-FAILED? 0= if code throw then
   then
   [: vault name dest AZURE-SERVED? ;] AZURE-LOCKED
   dup code 0= or 0= if code throw then ;


\ Appends the item's value to dest, held or asked of the vault, got staging
\ its answer; false for a miss.
: AZURE-SERVE ( ^azure-vault str ^VEC:vector<u8> ^VEC:vector<u8> -- bool )
   {: vault:^ name:str got:^ dest:^ :}
   [: vault name dest AZURE-LOOK ;] AZURE-LOCKED MATCH azure-found
      served OF true ENDOF
      absent OF vault name got dest AZURE-ASKED ENDOF
      due OF {: at:n :} vault name at got dest AZURE-ASK-AGAIN ENDOF
   ;MATCH ;


\ The index of the vault bound for the service, or -1.
: AZURE-INDEX ( str -- n )
   {: svc:str :}
   AZURE-VAULTS @ {: all:^ :}
   all VEC:COUNT 0 ?do
      all i VEC:AT @ AZURE-VAULT-SERVICE @ VEC:BYTES svc STR:=
      if i unloop exit then
   loop
   -1 ;


\ The vault bound for the service, E-CONFIG for none.
: AZURE-BOUND ( str -- ^azure-vault )
   AZURE-INDEX {: k:n :}
   k 0 < if E-CONFIG throw then
   AZURE-VAULTS @ k VEC:AT @ ;


\ The service's vault, for an account it can hold.
: AZURE-SERVING ( str str -- ^azure-vault )
   {: svc:str name:str :}
   [: svc AZURE-BOUND ;] AZURE-LOCKED
   name AZURE-NAME? 0= if E-CONFIG throw then ;


: AZURE-READ ( str str ^VEC:vector<u8> -- bool )
   {: svc:str name:str dest:^ :}
   svc name AZURE-SERVING {: vault:^ :}
   HEAP:WIPING 0 [type] u8 VEC:NEW {: got:^ :}
   [: vault name got dest AZURE-SERVE ;] [: got VEC:DELETE ;] finally ;


\ Key Vault's set-secret body, the value escaped.
: AZURE-BODY ( str ^VEC:vector<u8> -- )
   {: value:str body:^ :}
   AZURE-WRITER-NEW {: w:^ :}
   [: w body JSON:OPEN JSON:WRITE-OBJECT-START
      s" value" value JSON:WRITE-FIELD-S
      JSON:WRITE-OBJECT-END JSON:CLOSE ;]
   [: w AZURE-WRITER-RELEASE ;] finally ;


: AZURE-PUT-SET ( str CURL:status -- )
   {: name:str st:CURL:status :}
   s" write" name st AZURE-SET ;


\ The handle reads the body in place, so it lives past the transfer.
: AZURE-PUT-ASK ( CURL:handle ^azure-vault str ^VEC:vector<u8>
   ^VEC:vector<u8> -- )
   {: h:CURL:handle vault:^ name:str body:^ buf:^ :}
   h vault s" write" name buf AZURE-ASK
   name  h s" Content-Type: application/json" CURL:HEADER+
   AZURE-PUT-SET
   name  h s" PUT" dup STR:DATA swap STR:LEN CURL:METHOD!
   AZURE-PUT-SET
   name  h body VEC:BYTES CURL:BORROW-BODY!  AZURE-PUT-SET ;


\ Key Vault answers a write with the secret it holds, value included.
: AZURE-STORED ( CURL:http-status str ^VEC:vector<u8> -- )
   {: st:CURL:http-status name:str buf:^ :}
   st CURL:HTTP-STATUS>N 200 = if exit then
   st s" write" name buf AZURE-REFUSED ;


\ A 200 past the cap was still stored.
: AZURE-PUT ( CURL:handle ^azure-vault str ^VEC:vector<u8>
   ^VEC:vector<u8> -- )
   {: h:CURL:handle vault:^ name:str body:^ buf:^ :}
   h vault name body buf AZURE-PUT-ASK
   h AZURE-ANSWER-CAP >LEN buf CURL:PERFORM
   MATCH CURL:fetch-result
      response OF drop name buf AZURE-STORED ENDOF
      truncated OF drop name buf AZURE-STORED ENDOF
      failed OF {: rc:CURL:code :} s" write" name rc AZURE-CURL-FAULT ENDOF
   ;MATCH ;


: AZURE-SEND ( ^azure-vault str ^VEC:vector<u8> ^VEC:vector<u8> -- )
   {: vault:^ name:str body:^ buf:^ :}
   vault buf AZURE-AUTH
   CURL:INIT MATCH CURL:init-result
      ready OF {: h:CURL:handle :}
         [: h vault name body buf AZURE-PUT ;] [: h CURL:CLEANUP ;] finally ENDOF
      failed OF {: rc:CURL:code :} s" write" name rc AZURE-CURL-FAULT ENDOF
   ;MATCH ;


: AZURE-STAGED-PUT ( ^azure-vault str ^VEC:vector<u8> -- )
   {: vault:^ name:str body:^ :}
   HEAP:WIPING 0 [type] u8 VEC:NEW {: buf:^ :}
   [: vault name body buf AZURE-SEND ;] [: buf VEC:DELETE ;] finally ;


: AZURE-PUT-VALUE ( ^azure-vault str str -- )
   {: vault:^ name:str value:str :}
   HEAP:WIPING 0 [type] u8 VEC:NEW {: body:^ :}
   [: value body AZURE-BODY  vault name body AZURE-STAGED-PUT ;]
   [: body VEC:DELETE ;] finally ;


: AZURE-HOLD-WRITTEN ( ^azure-vault str str -- )
   {: vault:^ name:str value:str :}
   [: vault name value AZURE-REPLACE ;] AZURE-LOCKED ;


: AZURE-WRITE ( str str str -- )
   {: svc:str name:str value:str :}
   svc name AZURE-SERVING {: vault:^ :}
   value UTF8:VALID? 0= if E-CONFIG throw then
   vault name value AZURE-PUT-VALUE
   vault name value AZURE-HOLD-WRITTEN ;


: AZURE-ERASE ( str str -- bool )
   drop drop E-ACCESS throw ;


: AZURE-TRIMMED ( str -- str )
   {: url:str :}
   url STR:LEN 0 > if
      url STR:DATA url STR:LEN 1- + c@ [char] / = if
         url STR:DATA url STR:LEN 1- >str exit
      then
   then
   url ;


\ Opens a rejected bind's ERROR line up to its reason, which AZURE-REJECTED ends.
: AZURE-REJECTING ( str -- )
   {: url:str :}
   LOG:ERROR s" secret" LOG:LINE
   s" cannot bind the Azure Key Vault store at " LOG:TEXT+ url LOG:TEXT+
   s" : " LOG:TEXT+ ;


: AZURE-REJECTED ( str -- ) LOG:TEXT+ LOG:;LINE E-CONFIG throw ;


: AZURE-CHECK ( str str str -- )
   {: url:str svc:str origin:str :}
   url AZURE-TRIMMED URI:ORIGIN? 0= if
      url AZURE-REJECTING s" the vault URL is not an origin alone" AZURE-REJECTED
   then
   url AZURE-TRIMMED URI:SECURE? 0= if
      url AZURE-REJECTING
      s" the vault URL is not https, nor http to a loopback IP literal"
      AZURE-REJECTED
   then
   origin URI:ORIGIN? 0= if
      url AZURE-REJECTING s" the metadata origin is not an origin alone"
      AZURE-REJECTED
   then
   [: svc INPUT ;] catch {: code:n :}
   code E-CONFIG = if
      url AZURE-REJECTING s" the service is empty or not text" AZURE-REJECTED
   then
   code 0<> if code throw then ;


\ The vault's record, its texts copied and no item held.
: AZURE-NEW ( str str str -- ^azure-vault )
   {: url:str svc:str origin:str :}
   AZURE-RECORD-NEW {: vault:^ :}
   url HEAP:ALLOCATOR AZURE-COPY vault AZURE-VAULT-URL !
   svc HEAP:ALLOCATOR AZURE-COPY vault AZURE-VAULT-SERVICE !
   origin HEAP:ALLOCATOR AZURE-COPY vault AZURE-VAULT-IMDS !
   HEAP:ALLOCATOR 0 [type] azure-item VEC:NEW vault AZURE-VAULT-ITEMS !
   vault ;


\ Adds the service's vault and binds the store with STORE! for the first, so a
\ later bind leaves any store the host bound since; false, adding nothing, when
\ the service has a vault.
: AZURE-ADD ( str str str -- bool )
   {: url:str svc:str origin:str :}
   AZURE-VAULTS @ NULL-PTR = if
      HEAP:ALLOCATOR 0 [type] ^azure-vault VEC:NEW AZURE-VAULTS !
   then
   AZURE-VAULTS @ {: all:^ :}
   svc AZURE-INDEX 0 >= if false exit then
   url svc origin AZURE-NEW all VEC:PUSH !
   all VEC:COUNT 1 = if
      [: AZURE-READ ;] [: AZURE-WRITE ;] [: AZURE-ERASE ;] STORE!
   then
   true ;


public

\ Binds with STORE! the store over the vault for the service on its first
\ call; a later call adds its service's vault and leaves SECRET's store as it
\ is. Each service is bound once, before its first read, and the services
\ bound before keep their vaults. A rejection, a service bound already
\ included, binds nothing: E-CONFIG, one ERROR line tagged secret.
: AZURE-BIND ( str str str -- )
   {: url:str svc:str origin:str :}
   url svc origin AZURE-CHECK
   [: url AZURE-TRIMMED svc origin AZURE-ADD ;] AZURE-LOCKED 0= if
      url AZURE-REJECTING s" it already serves the service " LOG:TEXT+
      svc AZURE-REJECTED
   then ;

;package
